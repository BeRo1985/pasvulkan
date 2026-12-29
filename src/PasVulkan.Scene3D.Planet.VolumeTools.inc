// The blur kernel depends only on the canonical stroke and the grid. Evaluate exp(-x) on [0,54]
// by its series on [0,54/64], followed by six squarings. All intermediate terms are Q30.
procedure VCSmoothKernel(const aOwner:TpvScene3DPlanetVolumeStrokes;var aBrush:TVCBrush);
const One=1 shl 30;
var Radius,Root,Radial,Turn,u,v,t,x,y,Spacing,Height,i,j:TpvInt32;
    ExponentXY,ExponentZ,Term,Weight,Argument:TpvInt64;

 function Coefficient(const aStep:TpvInt32):TpvInt64;
 var Factor:TpvInt64;
 begin
  Factor:=VCMulDiv(2*aStep,One,Max(aBrush.Radius,2*aStep));
  result:=TpvVolumeArithmetic.ShiftRightRound(Factor*Factor,30);
 end;

begin
 Radius:=VCLength(aBrush.Center);
 Root:=TpvInt32(TpvVolumeArithmetic.ISqrt64(TpvUInt64(Radius)*TpvUInt64(Radius+abs(aBrush.Center.z))));
 Radial:=Min(One,VCMulDiv(VCLength(VCVector(aBrush.Center.x,aBrush.Center.y,0)),One,Root));
 Turn:=VCWallTurn(abs(aBrush.Center.x),abs(aBrush.Center.y));
 v:=VCMulDiv(Radial,Turn,One);
 u:=Radial-v;
 if aBrush.Center.z<0 then begin
  t:=u;
  u:=One-v;
  v:=One-t;
 end;
 if aBrush.Center.x<0 then begin
  u:=-u;
 end;
 if aBrush.Center.y<0 then begin
  v:=-v;
 end;
 x:=TpvVolumeArithmetic.ShiftRightRound((TpvInt64(One)+u)*aOwner.fData.ColumnResolution,31);
 y:=TpvVolumeArithmetic.ShiftRightRound((TpvInt64(One)+v)*aOwner.fData.ColumnResolution,31);
 TpvScene3DPlanetVolumeData.WrapColumn(x,y,aOwner.fData.ColumnResolution,u,v);
 Spacing:=Max(10000,VCMulDiv(VCLength(VCSub(aOwner.VCDirection(u+1,v),aOwner.VCDirection(u,v))),Radius,One));
 Height:=aOwner.VCLevel(1)-aOwner.VCLevel(0);
 aBrush.ReachXY:=Min(Max(VCMulDiv(aBrush.Radius,1,2*Spacing),1),3);
 aBrush.ReachZ:=Min(Max(VCMulDiv(aBrush.Radius,1,2*Height),1),3);
 ExponentXY:=Coefficient(Spacing);
 ExponentZ:=Coefficient(Height);
 for i:=0 to 75 do begin
  Argument:=TpvVolumeArithmetic.ShiftRightRound(((i mod 19)*ExponentXY)+(sqr(i div 19)*ExponentZ),5);
  Term:=One;
  Weight:=One;
  for j:=1 to 14 do begin
   Term:=TpvVolumeArithmetic.DivRound(-Term*Argument,TpvInt64(One)*j);
   inc(Weight,Term);
  end;
  for j:=1 to 6 do begin
   Weight:=TpvVolumeArithmetic.ShiftRightRound(Weight*Weight,30);
  end;
  aBrush.Weights[i]:=TpvVolumeArithmetic.ShiftRightRound(Weight*1000000,30);
 end;
end;

// Snapshot and target are associated with a page and a press. Store the complete page the first time
// it is reached, including its values outside the brush, exactly as the first pass does on the GPU.
procedure TpvScene3DPlanetVolumeStrokes.ApplySmooth(const aStroke:TpvScene3DPlanetVolumeStroke);
const Limit=600000;
      Margin=4;
      NoTarget=High(TpvInt32);
type TChange=record
      X,Y,Level,Amount:TpvInt32;
     end;
var Columns:TColumns;
    Changes:array of TChange;
    ColumnIndex,Count,Index:TpvSizeInt;
    Center:TpvVector3D;
    HalfLength:TpvDouble;
    Direction,Closest:TVCVector;
    ColumnX,ColumnY,FirstLevel,LastLevel,LowAlong,HighAlong,Lateral,Cap,Level,Distance,Value,Weight,Ratio:TpvInt32;
    MaskDistance,Coverage,OffsetX,OffsetY,OffsetLevel,At,Delta,w,Total,Snapshot,Local:TpvInt32;
    Sum:TpvInt64;
    Thin:Boolean;
    Before,After:TpvScene3DPlanetVolumeData.TSample;

 function Current(const aX,aY,aLevel:TpvInt32):TpvInt32;
 begin
  result:=Min(Max(VCValue(aX,aY,aLevel),-Limit),Limit);
 end;

 function LocalIndex(const aX,aY,aLevel:TpvInt32):TpvInt32;
 begin
  result:=((aLevel and 7) shl 6)+((aY and 7) shl 3)+(aX and 7);
 end;

 function Capture(const aPageZ:TpvInt32):TpvInt32;
 var Key:TpvUInt32;
     i:TpvInt32;
 begin
  Key:=fData.PageKey(ColumnX shr 3,ColumnY shr 3,aPageZ);
  result:=fSmoothTable.Find(Key);
  if result<0 then begin
   result:=fCountSmoothColumns;
   if length(fSmoothColumns)<=result then begin
    SetLength(fSmoothColumns,(result*2)+16);
   end;
   inc(fCountSmoothColumns);
   SetLength(fSmoothColumns[result].Before,TpvScene3DPlanetVolumeData.PageSamples);
   SetLength(fSmoothColumns[result].Target,TpvScene3DPlanetVolumeData.PageSamples);
   for i:=0 to TpvScene3DPlanetVolumeData.PageSamples-1 do begin
    fSmoothColumns[result].Before[i]:=Current((ColumnX and not 7)+(i and 7),(ColumnY and not 7)+((i shr 3) and 7),(aPageZ shl 3)+(i shr 6));
    fSmoothColumns[result].Target[i]:=NoTarget;
   end;
   fSmoothTable.Add(Key,result);
  end;
 end;

 function BeforeOf(const aX,aY,aLevel:TpvInt32):TpvInt32;
 var x,y,Slot:TpvInt32;
 begin
  TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,x,y);
  Slot:=fSmoothTable.Find(fData.PageKey(x shr 3,y shr 3,aLevel shr 3));
  if Slot>=0 then begin
   result:=fSmoothColumns[Slot].Before[LocalIndex(x,y,aLevel)];
  end else begin
   result:=Current(x,y,aLevel);
  end;
 end;

 function IsThin(const aLevel:TpvInt32):Boolean;
 var First,Last:TpvInt32;
 begin
  First:=aLevel;
  if Current(ColumnX,ColumnY,First)>=0 then begin
   if Current(ColumnX,ColumnY,First-1)<0 then begin
    dec(First);
   end else if Current(ColumnX,ColumnY,First+1)<0 then begin
    inc(First);
   end else begin
    result:=false;
    exit;
   end;
  end;
  Last:=First;
  while (First>0) and ((Last-First)<5) and (Current(ColumnX,ColumnY,First-1)<0) do begin
   dec(First);
  end;
  while (Last<(fData.CountLevels-1)) and ((Last-First)<5) and (Current(ColumnX,ColumnY,Last+1)<0) do begin
   inc(Last);
  end;
  result:=((Last-First)<5) and (First>1);
 end;

begin
 if ((aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagRestart)<>0) and not fPlanning then begin
  fSmoothTable.Clear;
  fSmoothColumns:=nil;
  fCountSmoothColumns:=0;
 end;
 VCSmoothKernel(self,fVC);
 fPlan.SmoothBlur:=TpvVector4D.Create(fVC.ReachXY,fVC.ReachZ,0.0,0.0);
 Changes:=nil;
 Count:=0;
 WayBounds(aStroke,Center,HalfLength);
 Columns:=CollectColumns(Center,aStroke.Radius+HalfLength+PlanningMargin);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  ColumnX:=Columns[ColumnIndex].ColumnX;
  ColumnY:=Columns[ColumnIndex].ColumnY;
  Direction:=VCDirection(ColumnX,ColumnY);
  Lateral:=VCColumnWay(self,aStroke,Direction,Closest,LowAlong,HighAlong);
  if (Lateral>=(fVC.Radius+1000)) or (HighAlong<=0) then begin
   continue;
  end;
  Cap:=VCColumnCap(fVC.Radius+1000,Lateral);
  FirstLevel:=Max(Margin,VCColumnLevel(self,LowAlong-Cap,false));
  LastLevel:=Min(fData.CountLevels-1-Margin,VCColumnLevel(self,HighAlong+Cap,true));
  if FirstLevel>LastLevel then begin
   continue;
  end;
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;
  VCMask(aStroke,ColumnX,ColumnY,MaskDistance,Coverage);
  for Level:=FirstLevel to LastLevel do begin
   Snapshot:=Capture(Level shr 3);
   Distance:=VCWayDistance(aStroke,VCPosition(ColumnX,ColumnY,Level));
   if (Distance>=fVC.Radius) or (Coverage>=1000000) then begin
    continue;
   end;
   Value:=Current(ColumnX,ColumnY,Level);
   if abs(Value)>=Limit then begin
    continue;
   end;
   Ratio:=VCRatio(Distance,fVC.Radius);
   Weight:=1000000-VCMul(Ratio,Ratio);
   if Weight<=0 then begin
    continue;
   end;
   Local:=LocalIndex(ColumnX,ColumnY,Level);
   if fSmoothColumns[Snapshot].Target[Local]=NoTarget then begin
    Thin:=IsThin(Level);
    Sum:=0;
    Total:=0;
    for OffsetLevel:=-fVC.ReachZ to fVC.ReachZ do begin
     if Thin and (OffsetLevel<>0) then begin
      continue;
     end;
     At:=Level+OffsetLevel;
     for OffsetY:=-fVC.ReachXY to fVC.ReachXY do begin
      for OffsetX:=-fVC.ReachXY to fVC.ReachXY do begin
       w:=fVC.Weights[(abs(OffsetLevel)*19)+sqr(OffsetX)+sqr(OffsetY)];
       Sum:=Sum+(TpvInt64(BeforeOf(ColumnX+OffsetX,ColumnY+OffsetY,At))*w);
       inc(Total,w);
      end;
     end;
    end;
    fSmoothColumns[Snapshot].Target[Local]:=TpvVolumeArithmetic.DivRound(Sum,Total);
   end;
   Weight:=Min(VCMul(VCMul(Min(Weight*2,1000000),fVC.Amount),1000000-Coverage),1000000);
   Delta:=VCMul(fSmoothColumns[Snapshot].Target[Local]-Value,Weight);
   if Delta<>0 then begin
    if length(Changes)<=Count then begin
     SetLength(Changes,(Count*2)+16);
    end;
    Changes[Count].X:=ColumnX;
    Changes[Count].Y:=ColumnY;
    Changes[Count].Level:=Level;
    Changes[Count].Amount:=Delta;
    inc(Count);
   end;
  end;
 end;
 for Index:=0 to Count-1 do begin
  ColumnX:=Changes[Index].X;
  ColumnY:=Changes[Index].Y;
  Level:=Changes[Index].Level;
  Delta:=Changes[Index].Amount;
  if (abs(Delta)<=100) and ColumnUntouched(ColumnX,ColumnY,Level,Level) then begin
   continue;
  end;
  fData.GetSample(ColumnX,ColumnY,Level,Before);
  After:=Before;
  After.Delta:=VCEncode((Before.Delta*250)+Delta);
  WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
 end;
 FinishChanged;
end;

// Six face neighbors propagate a foot by one grid edge per step. In an octant of the equal-area
// map the signed coordinates are r*(1-t), r*t, with r=sqrt(1-cos(theta)), t=2*longitude/pi and
// theta the distance to the nearer pole. The larger gradient of their sum and difference bounds
// the sum of absolute coordinate changes per radian. Its square is at most
// (1+cos(theta))/4+16/(pi*pi*(1+cos(theta))) < (11/8)^2. The map has Resolution/2 columns
// per signed unit. Combine this lateral bound at the bottom of the read band and the radial
// steps in Q10, allowing two steps for endpoints and rounding, at most 32 and even for the GPU.
function VCPushBandSteps(const aResolution,aRadius,aStepZ:TpvInt32):TpvInt32;
const Limit=600000;
var Along,Across,Denominator,Square,Root:TpvInt64;
begin
 Denominator:=Max(aStepZ,1);
 Along:=Min(((TpvInt64(Limit)*1024)+Denominator-1) div Denominator,TpvInt64(32768));
 Denominator:=TpvInt64(Max(aRadius,1))*16;
 Across:=Min(((TpvInt64(Limit)*1024*11*aResolution)+Denominator-1) div Denominator,TpvInt64(32768));
 Square:=(Along*Along)+(Across*Across);
 Root:=TpvInt64(TpvVolumeArithmetic.ISqrt64(TpvUInt64(Square)));
 if (Root*Root)<Square then begin
  inc(Root);
 end;
 result:=TpvInt32(Min((Root+1023) div 1024,TpvInt64(30)))+2;
 result:=(result+1) and not 1;
end;

// The foot point of a sample of a push stroke (see ApplyPush), packed into two words: its offset from the sample in
// micrometers (no further than the limit), 21 bits along each axis, x in the low bits, then y over both words, then z;
// none with the highest bit of the high word set (which no foot has)
type TVCPushFoot=record
      Lo:TpvUInt32;
      Hi:TpvUInt32;
     end;
     TVCPushFeet=array of TVCPushFoot;
     TVCPushSix=array[0..5] of TpvInt32;
     TVCPushSixVectors=array[0..5] of TVCVector;

const VCPushFootNone=TpvUInt32($ffffffff);
      VCPushFootReach=1048575;

// The offset of a foot from its sample packed, each component clamped to the reach
function VCPushFootPack(const aOffset:TVCVector):TVCPushFoot;
var x,y,z:TpvInt32;
begin
 x:=Min(Max(aOffset.x,-VCPushFootReach),VCPushFootReach);
 y:=Min(Max(aOffset.y,-VCPushFootReach),VCPushFootReach);
 z:=Min(Max(aOffset.z,-VCPushFootReach),VCPushFootReach);
 result.Lo:=(TpvUInt32(x) and $1fffff) or ((TpvUInt32(y) and $7ff) shl 21);
 result.Hi:=((TpvUInt32(y) shr 11) and $3ff) or ((TpvUInt32(z) and $1fffff) shl 10);
end;

// The offset of a packed foot from its sample in micrometers
function VCPushFootOffset(const aFoot:TVCPushFoot):TVCVector;
var x,y,z:TpvInt32;
begin
 x:=TpvInt32(aFoot.Lo and $1fffff);
 y:=TpvInt32((aFoot.Lo shr 21) or ((aFoot.Hi and $3ff) shl 11));
 z:=TpvInt32((aFoot.Hi shr 10) and $1fffff);
 if x>=$100000 then begin
  dec(x,$200000);
 end;
 if y>=$100000 then begin
  dec(y,$200000);
 end;
 if z>=$100000 then begin
  dec(z,$200000);
 end;
 result:=VCVector(x,y,z);
end;

// A vector in micrometers in units of 32 micrometers, each component at most 20000 of them
function VCPushCoarse(const aVector:TVCVector):TVCVector;
begin
 result:=VCVector(Min(Max(VCMulDiv(aVector.x,1,32),-20000),20000),
                  Min(Max(VCMulDiv(aVector.y,1,32),-20000),20000),
                  Min(Max(VCMulDiv(aVector.z,1,32),-20000),20000));
end;

// The cross product of two vectors of VCPushCoarse, unscaled
function VCPushCross(const aA,aB:TVCVector):TVCVector;
begin
 result:=VCVector(TpvInt32((TpvInt64(aA.y)*aB.z)-(TpvInt64(aA.z)*aB.y)),
                  TpvInt32((TpvInt64(aA.z)*aB.x)-(TpvInt64(aA.x)*aB.z)),
                  TpvInt32((TpvInt64(aA.x)*aB.y)-(TpvInt64(aA.y)*aB.x)));
end;

// The foot of a sample on the surface where it passes between the sample and its six neighbors: the levels below and
// above, the columns before and after along x, then along y, their values and positions in this order, the positions
// in micrometers, so that the real lengths and angles of the grid count (over the folds of the map and at the poles
// as well). On each axis the crossing nearer to the sample (at the zero of the line between the two values), then the
// plane through the crossings of the axes with one, parallel to the other two axes with one crossing and to the third
// axis with two (across the neighbors on that axis), and the foot of the sample on it; false where no neighbor lies on
// the other side. The plane passes through the nearest crossing, so that the foot lies no further than it.
function VCPushInitialFoot(const aPosition:TVCVector;const aValue:TpvInt32;const aValues:TVCPushSix;const aPositions:TVCPushSixVectors;
                           out aFoot:TVCVector):Boolean;
var Axis,Side,Other,Count,Nearest,First,Second,Third:TpvInt32;
    Crossings:array[0..2] of TVCVector;
    Squares:array[0..2] of TpvInt64;
    Has:array[0..2] of Boolean;
    Crossing,A,B,Normal,Direction:TVCVector;
    Square:TpvInt64;
    Size,Signed:TpvInt32;
begin
 result:=false;
 aFoot:=aPosition;
 Count:=0;
 Nearest:=-1;
 for Axis:=0 to 2 do begin
  Has[Axis]:=false;
  Squares[Axis]:=0;
  for Side:=0 to 1 do begin
   Other:=aValues[(Axis*2)+Side];
   if (Other<0)<>(aValue<0) then begin
    Crossing:=VCScale(VCSub(aPositions[(Axis*2)+Side],aPosition),abs(aValue),abs(aValue)+abs(Other));
    Square:=VCDot64(Crossing,Crossing);
    if (not Has[Axis]) or (Square<Squares[Axis]) then begin
     Has[Axis]:=true;
     Squares[Axis]:=Square;
     Crossings[Axis]:=Crossing;
    end;
   end;
  end;
  if Has[Axis] then begin
   inc(Count);
   if (Nearest<0) or (Squares[Axis]<Squares[Nearest]) then begin
    Nearest:=Axis;
   end;
  end;
 end;
 if Count=0 then begin
  exit;
 end;
 result:=true;
 case Count of
  3:begin
   A:=VCPushCoarse(VCSub(Crossings[1],Crossings[0]));
   B:=VCPushCoarse(VCSub(Crossings[2],Crossings[0]));
  end;
  2:begin
   // The two axes with a crossing in order, then the one without
   First:=-1;
   Second:=-1;
   Third:=-1;
   for Axis:=0 to 2 do begin
    if Has[Axis] then begin
     if First<0 then begin
      First:=Axis;
     end else begin
      Second:=Axis;
     end;
    end else begin
     Third:=Axis;
    end;
   end;
   A:=VCPushCoarse(VCSub(Crossings[Second],Crossings[First]));
   B:=VCPushCoarse(VCSub(aPositions[(Third*2)+1],aPositions[Third*2]));
  end;
  else begin
   // The two axes without a crossing in order
   First:=(Nearest+1) mod 3;
   Second:=(Nearest+2) mod 3;
   if First>Second then begin
    Third:=First;
    First:=Second;
    Second:=Third;
   end;
   A:=VCPushCoarse(VCSub(aPositions[(First*2)+1],aPositions[First*2]));
   B:=VCPushCoarse(VCSub(aPositions[(Second*2)+1],aPositions[Second*2]));
  end;
 end;
 Normal:=VCPushCross(A,B);
 Size:=VCLength(Normal);
 if Size=0 then begin
  aFoot:=VCAdd(aPosition,Crossings[Nearest]);
  exit;
 end;
 Signed:=TpvVolumeArithmetic.Saturate32(TpvVolumeArithmetic.DivRound(VCDot64(Crossings[Nearest],Normal),Size));
 Direction:=VCScale(Normal,1 shl 30,Size);
 aFoot:=VCAdd(aPosition,VCScale(Direction,Signed,1 shl 30));
end;

// Read all neighbors before moving any sample. The distance and the movement use the same units.
// A sample whose value lies beyond the limit still moves where its distance (see below) lies within it: the values
// away from the surfaces are the distances to the ground of the height map, not to a
// surface dug or heaped up since, so that just beyond a floor pushed down (or a top pushed up) the field jumps from the
// band to the distance to that ground, and the surface could never move further than the limit from that ground. Keep
// the order of the operations in pushValue of planet_volume_stroke_pages.comp.
// Before that the values around the surface are made distances to it again, from the surface as it is, so that a
// sample is pulled towards how far it really lies from the surface and not towards what its own neighbors fit. The
// distances are those to foot points on the surface in micrometers (in world space, so that the lengths and angles of
// the grid count, also over the folds of the map and at the poles): on every sample of the region of the stroke the
// foot on the plane through where the surface crosses the lines to its six neighbors (VCPushInitialFoot), then steps
// in which every sample takes the nearest of its own foot and the feet of its six neighbors (each step from the feet
// of the step before, so that the GPU takes the same steps page by page; a page whose feet and those of the pages
// beside it stayed the same in the step before keeps its feet), as many as PushIterations. The region are the pages
// the plan writes (PlanLevels) and the pages around them up to the limit (only read, see NoteBand), so that a surface
// just beyond the written pages counts as well; a sample beyond the region has no foot. A sample without a foot
// within the limit is not moved. A lone solid sample in the air (or one of air in the earth) lies close to the
// surface all around it, so that it goes with the stroke instead of staying behind as the field moves past it. Keep
// the operations as in the push phases of planet_volume_stroke_pages.comp.
procedure TpvScene3DPlanetVolumeStrokes.ApplyPush(const aStroke:TpvScene3DPlanetVolumeStroke);
const Limit=600000;
      // The limit the fit is asked with for its distance, far beyond every value a sample holds, so that the fitted
      // distance of a sample beyond the limit comes unclamped; and the bound the distance is clamped to then, the one
      // the fit clamps to with the limit itself
      FitLimit=1000000000;
      Bound=599400;
      PageSamples=TpvScene3DPlanetVolumeData.PageSamples;
type TChange=record
      X,Y,Level,Wanted:TpvInt32;
     end;
     TDistances=array of TpvInt32;
var Columns:TColumns;
    Changes:array of TChange;
    ColumnIndex,Count,Index:TpvSizeInt;
    Center:TpvVector3D;
    HalfLength:TpvDouble;
    Direction,Closest,Position:TVCVector;
    Pieces:TVCColumnPieces;
    ColumnX,ColumnY,FirstLevel,LastLevel,LowAlong,HighAlong,Lateral,Cap,Level,Value,Weight,MoveBy:TpvInt32;
    MaskDistance,Coverage,Distance,CapsuleDistance:TpvInt32;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
    LowestLevel,Iterations,Iteration,PageX,PageY,PageZ,LocalX,LocalY,LocalZ,SampleIndex,LastPage:TpvInt32;
    Side,Neighbor,Place:TpvInt32;
    PageIndex,CountPages,CountColumns:TpvSizeInt;
    ReadReach:TpvInt32;
    Pages:TColumnTable;
    PageKeys:TPageKeys;
    LastKey:TpvUInt32;
    Values:TDistances;
    Feet,NextFeet,SwapFeet:TVCPushFeet;
    Foot:TVCPushFoot;
    Neighbors:TVCPushSix;
    NeighborPositions:TVCPushSixVectors;
    Point:TVCVector;
    Square,BestSquare:TpvInt64;
    Directions:array of TVCVector;
    PageNeighbors:array of TpvInt32;
    Changed,NextChanged:array of Boolean;
    Active,Crossed,PageChanged,AnyChanged:Boolean;

 // Whether one of the six neighbors of a sample lies within the limit
 function NeighborWithinLimit(const aX,aY,aLevel:TpvInt32):Boolean;
 begin
  result:=(abs(VCValue(aX,aY,aLevel-1))<Limit) or
          (abs(VCValue(aX,aY,aLevel+1))<Limit) or
          (abs(VCValue(aX-1,aY,aLevel))<Limit) or
          (abs(VCValue(aX+1,aY,aLevel))<Limit) or
          (abs(VCValue(aX,aY-1,aLevel))<Limit) or
          (abs(VCValue(aX,aY+1,aLevel))<Limit);
 end;

 // The pages of a column between two levels, as PlanLevels notes them in the plan, each once
 procedure NotePages(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32);
 var x,y,z:TpvInt32;
     Key:TpvUInt32;
 begin
  TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,fData.ColumnResolution,x,y);
  for z:=Max(aFirstLevel,0) shr TpvScene3DPlanetVolumeData.PageShift to
         Min(aLastLevel,fData.CountLevels-1) shr TpvScene3DPlanetVolumeData.PageShift do begin
   if (z<0) or (z>=fData.PageLayers) then begin
    continue;
   end;
   Key:=fData.PageKey(x shr TpvScene3DPlanetVolumeData.PageShift,y shr TpvScene3DPlanetVolumeData.PageShift,z);
   if Pages.Find(Key)<0 then begin
    if length(PageKeys)<=CountPages then begin
     SetLength(PageKeys,(CountPages*2)+16);
    end;
    PageKeys[CountPages]:=Key;
    Pages.Add(Key,CountPages);
    inc(CountPages);
   end;
  end;
 end;

 // The place of a sample in the arrays of the pages of the stroke, -1 for a sample of no page of it
 function SampleOf(const aX,aY,aLevel:TpvInt32):TpvInt32;
 var x,y:TpvInt32;
     Key:TpvUInt32;
 begin
  if (aLevel<0) or (aLevel>=(fData.PageLayers shl TpvScene3DPlanetVolumeData.PageShift)) then begin
   result:=-1;
   exit;
  end;
  TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,x,y);
  Key:=fData.PageKey(x shr TpvScene3DPlanetVolumeData.PageShift,y shr TpvScene3DPlanetVolumeData.PageShift,aLevel shr TpvScene3DPlanetVolumeData.PageShift);
  if (LastPage<0) or (Key<>LastKey) then begin
   LastKey:=Key;
   LastPage:=Pages.Find(Key);
   if LastPage<0 then begin
    result:=-1;
    exit;
   end;
  end;
  result:=(LastPage*PageSamples)+
          TpvScene3DPlanetVolumeData.SampleIndex(x and TpvScene3DPlanetVolumeData.PageMask,
                                                 y and TpvScene3DPlanetVolumeData.PageMask,
                                                 aLevel and TpvScene3DPlanetVolumeData.PageMask);
 end;

 // The value of a sample before the stroke, from the arrays where it is a sample of a page of the stroke
 function ValueOf(const aX,aY,aLevel:TpvInt32):TpvInt32;
 var Place:TpvInt32;
 begin
  Place:=SampleOf(aX,aY,aLevel);
  if Place>=0 then begin
   result:=Values[Place];
  end else begin
   result:=VCValue(aX,aY,aLevel);
  end;
 end;

 // The distance of a sample from its foot, the limit for a sample without one (or of no page of the region) or one at
 // the limit or beyond
 function DistanceOf(const aX,aY,aLevel:TpvInt32):TpvInt32;
 var Place:TpvInt32;
     Square:TpvInt64;
     Offset:TVCVector;
 begin
  result:=Limit;
  Place:=SampleOf(aX,aY,aLevel);
  if (Place>=0) and (Feet[Place].Hi<>VCPushFootNone) then begin
   Offset:=VCPushFootOffset(Feet[Place]);
   Square:=VCDot64(Offset,Offset);
   if Square<(TpvInt64(Limit)*Limit) then begin
    result:=TpvInt32(TpvVolumeArithmetic.ISqrt64(TpvUInt64(Square)));
   end;
  end;
 end;

 // The place of a neighbor of a sample at a place in the arrays: within the page of the sample straight from its
 // place, else by SampleOf
 function NeighborOf(const aPlace,aX,aY,aLevel,aOffsetX,aOffsetY,aOffsetZ:TpvInt32):TpvInt32;
 var x,y,z:TpvInt32;
 begin
  x:=(aX and TpvScene3DPlanetVolumeData.PageMask)+aOffsetX;
  y:=(aY and TpvScene3DPlanetVolumeData.PageMask)+aOffsetY;
  z:=(aLevel and TpvScene3DPlanetVolumeData.PageMask)+aOffsetZ;
  if (x>=0) and (x<=TpvScene3DPlanetVolumeData.PageMask) and
     (y>=0) and (y<=TpvScene3DPlanetVolumeData.PageMask) and
     (z>=0) and (z<=TpvScene3DPlanetVolumeData.PageMask) then begin
   result:=aPlace+aOffsetX+(aOffsetY shl TpvScene3DPlanetVolumeData.PageShift)+(aOffsetZ shl (TpvScene3DPlanetVolumeData.PageShift*2));
  end else begin
   result:=SampleOf(aX+aOffsetX,aY+aOffsetY,aLevel+aOffsetZ);
  end;
 end;

 // The value of a neighbor of a sample at a place before the stroke; that of the sample itself for a neighbor beyond
 // the region (no surface towards it, so that no ground beyond the region is read)
 function NeighborValue(const aPlace,aX,aY,aLevel,aOffsetX,aOffsetY,aOffsetZ:TpvInt32):TpvInt32;
 var Place:TpvInt32;
 begin
  Place:=NeighborOf(aPlace,aX,aY,aLevel,aOffsetX,aOffsetY,aOffsetZ);
  if Place>=0 then begin
   result:=Values[Place];
  end else begin
   //result:=VCValue(aX+aOffsetX,aY+aOffsetY,aLevel+aOffsetZ);
   result:=Values[aPlace];
  end;
 end;

 // The band about the way in world space. On the octahedron a diagonal of nine columns can be
 // shorter than eight steps along one axis. Include the neighbors of the band for the crossings,
 // even across a fold. A column away from a page edge already has its neighbors on the same page.
 procedure NoteBand(const aX,aY,aLateral,aLow,aHigh:TpvInt32);
 const Mask=TpvScene3DPlanetVolumeData.PageMask;
 var Extent,Bottom,Top:TpvInt32;
 begin
  Extent:=VCColumnCap(ReadReach,aLateral);
  Bottom:=Max(0,VCColumnLevel(self,TpvInt32(Max(TpvInt64(aLow)-Extent,TpvInt64(0))),false));
  Top:=Min(fData.CountLevels-1,VCColumnLevel(self,TpvInt32(Min(TpvInt64(aHigh)+Extent,TpvInt64($7fffffff))),true));
  LowestLevel:=Min(LowestLevel,Max(0,Bottom-1));
  NotePages(aX,aY,Bottom-1,Top+1);
  if (aX and Mask)=0 then begin
   NotePages(aX-1,aY,Bottom,Top);
  end else if (aX and Mask)=Mask then begin
   NotePages(aX+1,aY,Bottom,Top);
  end;
  if (aY and Mask)=0 then begin
   NotePages(aX,aY-1,Bottom,Top);
  end else if (aY and Mask)=Mask then begin
   NotePages(aX,aY+1,Bottom,Top);
  end;
 end;

 // The page of the region beside a page across one of its six faces (the levels below and above, the columns before
 // and after along x, then along y), -1 for none
 function PageBeside(const aPageIndex:TpvSizeInt;const aSide:TpvInt32):TpvInt32;
 const OffsetsX:array[0..5] of TpvInt32=(0,0,-1,8,0,0);
       OffsetsY:array[0..5] of TpvInt32=(0,0,0,0,-1,8);
       OffsetsZ:array[0..5] of TpvInt32=(-1,8,0,0,0,0);
 var x,y,z,Place:TpvInt32;
 begin
  fData.KeyToPage(PageKeys[aPageIndex],x,y,z);
  Place:=SampleOf((x shl TpvScene3DPlanetVolumeData.PageShift)+OffsetsX[aSide],
                  (y shl TpvScene3DPlanetVolumeData.PageShift)+OffsetsY[aSide],
                  (z shl TpvScene3DPlanetVolumeData.PageShift)+OffsetsZ[aSide]);
  if Place>=0 then begin
   result:=Place div PageSamples;
  end else begin
   result:=-1;
  end;
 end;

 // The position of a sample of a page of the region by the directions of its columns
 function PositionOf(const aPageIndex:TpvSizeInt;const aSampleIndex,aLevel:TpvInt32):TVCVector;
 begin
  result:=VCScale(Directions[(aPageIndex*TpvScene3DPlanetVolumeData.PageColumns)+(aSampleIndex and (TpvScene3DPlanetVolumeData.PageColumns-1))],
                  VCLevel(aLevel),1 shl 30);
 end;

 // The position of a neighbor of a sample at a place: by the directions of the columns of the region where it lies in
 // it (over the folds of the map), else worked out
 function NeighborPosition(const aPlace,aX,aY,aLevel,aOffsetX,aOffsetY,aOffsetZ:TpvInt32):TVCVector;
 var Place:TpvInt32;
 begin
  Place:=NeighborOf(aPlace,aX,aY,aLevel,aOffsetX,aOffsetY,aOffsetZ);
  if Place>=0 then begin
   result:=PositionOf(Place div PageSamples,Place mod PageSamples,aLevel+aOffsetZ);
  end else begin
   result:=VCPosition(aX+aOffsetX,aY+aOffsetY,aLevel+aOffsetZ);
  end;
 end;

begin
 Changes:=nil;
 Count:=0;
 WayBounds(aStroke,Center,HalfLength);
 ReadReach:=TpvInt32(Min(TpvInt64(fVC.ShapeReach)+Limit+1000,TpvInt64($7fffffff)));
 Columns:=CollectColumns(Center,(ReadReach*0.000001)+HalfLength+PlanningMargin);
 LowestLevel:=fData.CountLevels-1;
 Values:=nil;
 Feet:=nil;
 NextFeet:=nil;
 PageKeys:=nil;
 CountPages:=0;
 LastPage:=-1;
 LastKey:=0;
 Pages:=fPushPageTable;
 Pages.Clear;
 // One projection per column for both the read band and the unchanged write plan. Keep the
 // columns of the stroke in order for the CPU pass. Only PlanLevels reserves write pages.
 CountColumns:=0;
 VCColumnPiecesOf(self,aStroke,Pieces);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  ColumnX:=Columns[ColumnIndex].ColumnX;
  ColumnY:=Columns[ColumnIndex].ColumnY;
  Direction:=VCDirection(ColumnX,ColumnY);
  if VCColumnBeyond(Pieces,Direction,ReadReach) then begin
   continue;
  end;
//Lateral:=VCColumnWay(self,aStroke,Direction,Closest,LowAlong,HighAlong);
  Lateral:=VCColumnWayOf(Pieces,Direction,Closest,LowAlong,HighAlong);
  if (Lateral>=ReadReach) or (HighAlong<=0) then begin
   continue;
  end;
  NoteBand(ColumnX,ColumnY,Lateral,LowAlong,HighAlong);
  if Lateral<(fVC.ShapeReach+1000) then begin
   if fPlanning then begin
    Cap:=VCColumnCap(fVC.ShapeReach+1000,Lateral);
    FirstLevel:=Max(1,VCColumnLevel(self,LowAlong-Cap,false));
    LastLevel:=Min(fData.CountLevels-2,VCColumnLevel(self,HighAlong+Cap,true));
    PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   end else begin
    Columns[CountColumns]:=Columns[ColumnIndex];
    inc(CountColumns);
   end;
  end;
 end;
 Iterations:=VCPushBandSteps(fData.ColumnResolution,VCLevel(LowestLevel),TpvInt32(fData.SpanMicrometers div (fData.CountLevels-1)));
 if fPlanning then begin
  fPlan.PushIterations:=Iterations;
  SetLength(fPlan.PushHalo,CountPages);
  for PageIndex:=0 to CountPages-1 do begin
   if fPlanPageTable.Find(PageKeys[PageIndex])<0 then begin
    fPlan.PushHalo[fPlan.CountPushHalo]:=PageKeys[PageIndex];
    inc(fPlan.CountPushHalo);
   end;
  end;
  SetLength(fPlan.PushHalo,fPlan.CountPushHalo);
 end else begin
  // The values before the stroke, the directions of the columns and the pages beside each page
  SetLength(Values,CountPages*PageSamples);
  SetLength(Feet,CountPages*PageSamples);
  SetLength(NextFeet,CountPages*PageSamples);
  Directions:=nil;
  SetLength(Directions,CountPages*TpvScene3DPlanetVolumeData.PageColumns);
  PageNeighbors:=nil;
  SetLength(PageNeighbors,CountPages*6);
  Changed:=nil;
  SetLength(Changed,CountPages);
  NextChanged:=nil;
  SetLength(NextChanged,CountPages);
  for PageIndex:=0 to CountPages-1 do begin
   fData.KeyToPage(PageKeys[PageIndex],PageX,PageY,PageZ);
   for SampleIndex:=0 to PageSamples-1 do begin
    LocalX:=SampleIndex and TpvScene3DPlanetVolumeData.PageMask;
    LocalY:=(SampleIndex shr TpvScene3DPlanetVolumeData.PageShift) and TpvScene3DPlanetVolumeData.PageMask;
    LocalZ:=SampleIndex shr (TpvScene3DPlanetVolumeData.PageShift*2);
    Values[(PageIndex*PageSamples)+SampleIndex]:=VCValue((PageX shl TpvScene3DPlanetVolumeData.PageShift)+LocalX,
                                                         (PageY shl TpvScene3DPlanetVolumeData.PageShift)+LocalY,
                                                         (PageZ shl TpvScene3DPlanetVolumeData.PageShift)+LocalZ);
   end;
   for SampleIndex:=0 to TpvScene3DPlanetVolumeData.PageColumns-1 do begin
    Directions[(PageIndex*TpvScene3DPlanetVolumeData.PageColumns)+SampleIndex]:=
     VCDirection((PageX shl TpvScene3DPlanetVolumeData.PageShift)+(SampleIndex and TpvScene3DPlanetVolumeData.PageMask),
                 (PageY shl TpvScene3DPlanetVolumeData.PageShift)+(SampleIndex shr TpvScene3DPlanetVolumeData.PageShift));
   end;
   for Side:=0 to 5 do begin
    PageNeighbors[(PageIndex*6)+Side]:=PageBeside(PageIndex,Side);
   end;
  end;
  // The feet where the surface passes; a page with one has changed
  for PageIndex:=0 to CountPages-1 do begin
   fData.KeyToPage(PageKeys[PageIndex],PageX,PageY,PageZ);
   PageChanged:=false;
   for SampleIndex:=0 to PageSamples-1 do begin
    ColumnX:=(PageX shl TpvScene3DPlanetVolumeData.PageShift)+(SampleIndex and TpvScene3DPlanetVolumeData.PageMask);
    ColumnY:=(PageY shl TpvScene3DPlanetVolumeData.PageShift)+((SampleIndex shr TpvScene3DPlanetVolumeData.PageShift) and TpvScene3DPlanetVolumeData.PageMask);
    Level:=(PageZ shl TpvScene3DPlanetVolumeData.PageShift)+(SampleIndex shr (TpvScene3DPlanetVolumeData.PageShift*2));
    Index:=(PageIndex*PageSamples)+SampleIndex;
    Value:=Values[Index];
    Neighbors[0]:=NeighborValue(Index,ColumnX,ColumnY,Level,0,0,-1);
    Neighbors[1]:=NeighborValue(Index,ColumnX,ColumnY,Level,0,0,1);
    Neighbors[2]:=NeighborValue(Index,ColumnX,ColumnY,Level,-1,0,0);
    Neighbors[3]:=NeighborValue(Index,ColumnX,ColumnY,Level,1,0,0);
    Neighbors[4]:=NeighborValue(Index,ColumnX,ColumnY,Level,0,-1,0);
    Neighbors[5]:=NeighborValue(Index,ColumnX,ColumnY,Level,0,1,0);
    Crossed:=false;
    for Side:=0 to 5 do begin
     if (Neighbors[Side]<0)<>(Value<0) then begin
      Crossed:=true;
     end;
    end;
    Feet[Index].Lo:=VCPushFootNone;
    Feet[Index].Hi:=VCPushFootNone;
    if Crossed then begin
     Position:=PositionOf(PageIndex,SampleIndex,Level);
     NeighborPositions[0]:=NeighborPosition(Index,ColumnX,ColumnY,Level,0,0,-1);
     NeighborPositions[1]:=NeighborPosition(Index,ColumnX,ColumnY,Level,0,0,1);
     NeighborPositions[2]:=NeighborPosition(Index,ColumnX,ColumnY,Level,-1,0,0);
     NeighborPositions[3]:=NeighborPosition(Index,ColumnX,ColumnY,Level,1,0,0);
     NeighborPositions[4]:=NeighborPosition(Index,ColumnX,ColumnY,Level,0,-1,0);
     NeighborPositions[5]:=NeighborPosition(Index,ColumnX,ColumnY,Level,0,1,0);
     if VCPushInitialFoot(Position,Value,Neighbors,NeighborPositions,Point) then begin
      Feet[Index]:=VCPushFootPack(VCSub(Point,Position));
      PageChanged:=true;
     end;
    end;
   end;
   Changed[PageIndex]:=PageChanged;
  end;
  // The steps: every sample takes the nearest foot within the limit of its own and those of its six neighbors (the
  // first of equally near ones, its own first), each step from the feet of the step before; a page whose feet and
  // those of the pages beside it stayed the same in the step before keeps its feet
  for Iteration:=1 to Iterations do begin
   AnyChanged:=false;
   for PageIndex:=0 to CountPages-1 do begin
    Active:=Changed[PageIndex];
    for Side:=0 to 5 do begin
     Neighbor:=PageNeighbors[(PageIndex*6)+Side];
     if (Neighbor>=0) and Changed[Neighbor] then begin
      Active:=true;
     end;
    end;
    PageChanged:=false;
    if not Active then begin
     // After the first step a page that did not change already agrees in both buffers.
     if Iteration=1 then begin
      Move(Feet[PageIndex*PageSamples],NextFeet[PageIndex*PageSamples],PageSamples*SizeOf(TVCPushFoot));
     end;
    end else begin
     fData.KeyToPage(PageKeys[PageIndex],PageX,PageY,PageZ);
     for SampleIndex:=0 to PageSamples-1 do begin
      ColumnX:=(PageX shl TpvScene3DPlanetVolumeData.PageShift)+(SampleIndex and TpvScene3DPlanetVolumeData.PageMask);
      ColumnY:=(PageY shl TpvScene3DPlanetVolumeData.PageShift)+((SampleIndex shr TpvScene3DPlanetVolumeData.PageShift) and TpvScene3DPlanetVolumeData.PageMask);
      Level:=(PageZ shl TpvScene3DPlanetVolumeData.PageShift)+(SampleIndex shr (TpvScene3DPlanetVolumeData.PageShift*2));
      Index:=(PageIndex*PageSamples)+SampleIndex;
      Position:=PositionOf(PageIndex,SampleIndex,Level);
      Foot:=Feet[Index];
      BestSquare:=0;
      if Foot.Hi<>VCPushFootNone then begin
       Point:=VCPushFootOffset(Foot);
       BestSquare:=VCDot64(Point,Point);
      end;
      for Side:=0 to 5 do begin
       case Side of
        0:begin
         Place:=NeighborOf(Index,ColumnX,ColumnY,Level,0,0,-1);
         Neighbor:=Level-1;
        end;
        1:begin
         Place:=NeighborOf(Index,ColumnX,ColumnY,Level,0,0,1);
         Neighbor:=Level+1;
        end;
        2:begin
         Place:=NeighborOf(Index,ColumnX,ColumnY,Level,-1,0,0);
         Neighbor:=Level;
        end;
        3:begin
         Place:=NeighborOf(Index,ColumnX,ColumnY,Level,1,0,0);
         Neighbor:=Level;
        end;
        4:begin
         Place:=NeighborOf(Index,ColumnX,ColumnY,Level,0,-1,0);
         Neighbor:=Level;
        end;
        else begin
         Place:=NeighborOf(Index,ColumnX,ColumnY,Level,0,1,0);
         Neighbor:=Level;
        end;
       end;
       if (Place>=0) and (Feet[Place].Hi<>VCPushFootNone) then begin
        // The foot of the neighbor from this sample: its offset from the neighbor and the way to the neighbor
        Point:=VCAdd(VCPushFootOffset(Feet[Place]),VCSub(PositionOf(Place div PageSamples,Place mod PageSamples,Neighbor),Position));
        Square:=VCDot64(Point,Point);
        if (Square<(TpvInt64(Limit)*Limit)) and ((Foot.Hi=VCPushFootNone) or (Square<BestSquare)) then begin
         Foot:=VCPushFootPack(Point);
         BestSquare:=Square;
        end;
       end;
      end;
      NextFeet[Index]:=Foot;
      if (Foot.Lo<>Feet[Index].Lo) or (Foot.Hi<>Feet[Index].Hi) then begin
       PageChanged:=true;
      end;
     end;
    end;
    NextChanged[PageIndex]:=PageChanged;
    AnyChanged:=AnyChanged or PageChanged;
   end;
   if not AnyChanged then begin
    break;
   end;
   SwapFeet:=Feet;
   Feet:=NextFeet;
   NextFeet:=SwapFeet;
   for PageIndex:=0 to CountPages-1 do begin
    Changed[PageIndex]:=NextChanged[PageIndex];
   end;
  end;
 end;
 for ColumnIndex:=0 to CountColumns-1 do begin
  ColumnX:=Columns[ColumnIndex].ColumnX;
  ColumnY:=Columns[ColumnIndex].ColumnY;
  Direction:=VCDirection(ColumnX,ColumnY);
//Lateral:=VCColumnWay(self,aStroke,Direction,Closest,LowAlong,HighAlong);
  Lateral:=VCColumnWayOf(Pieces,Direction,Closest,LowAlong,HighAlong);
  if (Lateral>=(fVC.ShapeReach+1000)) or (HighAlong<=0) then begin
   continue;
  end;
  Cap:=VCColumnCap(fVC.ShapeReach+1000,Lateral);
  FirstLevel:=Max(1,VCColumnLevel(self,LowAlong-Cap,false));
  LastLevel:=Min(fData.CountLevels-2,VCColumnLevel(self,HighAlong+Cap,true));
  VCMask(aStroke,ColumnX,ColumnY,MaskDistance,Coverage);
  for Level:=FirstLevel to LastLevel do begin
   Position:=VCPosition(ColumnX,ColumnY,Level);
// CapsuleDistance:=VCWayDistance(aStroke,Position);
   CapsuleDistance:=VCWayDistanceOf(Pieces,Position);
   if CapsuleDistance>=fVC.ShapeReach then begin
    continue;
   end;
   if aStroke.Shape>0 then begin
    Weight:=VCShapeWeight(aStroke,Position);
   end else begin
    Weight:=VCFalloffWeight(aStroke,CapsuleDistance);
   end;
   Weight:=VCMul(Weight,1000000-Coverage);
   MoveBy:=VCMul(Weight,fVC.Amount);
   if MoveBy<=10 then begin
    continue;
   end;
   //Value:=VCValue(ColumnX,ColumnY,Level);
   Value:=ValueOf(ColumnX,ColumnY,Level);
   {if (abs(Value)>=Limit) or not VCPushDistance(ColumnX,ColumnY,Level,Value,Limit,Distance) then begin
    continue;
   end;}
   {if ((abs(Value)>=Limit) and not NeighborWithinLimit(ColumnX,ColumnY,Level)) or
      not VCPushDistance(ColumnX,ColumnY,Level,Value,FitLimit,Distance) or
      ((abs(Value)>=Limit) and (abs(Distance)>=Limit)) then begin
    continue;
   end;
   Distance:=Min(Max(Distance,-Bound),Bound);
   // The way towards the true distance never against the stroke: a lone sample whose neighbors are all on the other
   // side has hardly any gradient, its distance would pull it back to the limit on every stroke, so that it would stay
   // behind as the surface moves past it
   if (aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0 then begin
    Distance:=Min(Distance,Value);
   end else begin
    Distance:=Max(Distance,Value);
   end;}
   // The distance to the surface as it is, signed as the value; none within the limit, no move (the values beyond
   // it are what they were, also where they are the distances to the ground of the height map and not to a surface
   // pushed since: a surface coming near makes them distances again)
   Distance:=DistanceOf(ColumnX,ColumnY,Level);
   if Distance>=Limit then begin
    continue;
   end;
   if Value<0 then begin
    Distance:=-Distance;
   end;
   inc(Value,VCMul(Distance-Value,Min(Weight*4,1000000)));
   if (aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0 then begin
    dec(Value,MoveBy);
   end else begin
    inc(Value,MoveBy);
   end;
   if length(Changes)<=Count then begin
    SetLength(Changes,(Count*2)+16);
   end;
   Changes[Count].X:=ColumnX;
   Changes[Count].Y:=ColumnY;
   Changes[Count].Level:=Level;
   Changes[Count].Wanted:=Value;
   inc(Count);
  end;
 end;
 for Index:=0 to Count-1 do begin
  ColumnX:=Changes[Index].X;
  ColumnY:=Changes[Index].Y;
  Level:=Changes[Index].Level;
  fData.GetSample(ColumnX,ColumnY,Level,Before);
  After:=VCColumnDelta(self,ColumnX,ColumnY,Level,Changes[Index].Wanted,Before);
  WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
 end;
 FinishChanged;
end;
