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

// Read all neighbors before moving any sample. The fitted distance and the movement use the same units.
// A sample whose value lies beyond the limit still moves where one of its six neighbors lies within it and its fitted
// distance does too: the values away from the surfaces are the distances to the ground of the height map, not to a
// surface dug or heaped up since, so that just beyond a floor pushed down (or a top pushed up) the field jumps from the
// band to the distance to that ground, and the surface could never move further than the limit from that ground. Keep
// the order of the operations in pushValue of planet_volume_stroke_pages.comp.
procedure TpvScene3DPlanetVolumeStrokes.ApplyPush(const aStroke:TpvScene3DPlanetVolumeStroke);
const Limit=600000;
      // The limit the fit is asked with for its distance, far beyond every value a sample holds, so that the fitted
      // distance of a sample beyond the limit comes unclamped; and the bound the distance is clamped to then, the one
      // the fit clamps to with the limit itself
      FitLimit=1000000000;
      Bound=599400;
type TChange=record
      X,Y,Level,Wanted:TpvInt32;
     end;
var Columns:TColumns;
    Changes:array of TChange;
    ColumnIndex,Count,Index:TpvSizeInt;
    Center:TpvVector3D;
    HalfLength:TpvDouble;
    Direction,Closest,Position:TVCVector;
    ColumnX,ColumnY,FirstLevel,LastLevel,LowAlong,HighAlong,Lateral,Cap,Level,Value,Weight,MoveBy:TpvInt32;
    MaskDistance,Coverage,Distance,CapsuleDistance:TpvInt32;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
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
begin
 Changes:=nil;
 Count:=0;
 WayBounds(aStroke,Center,HalfLength);
 Columns:=CollectColumns(Center,(fVC.ShapeReach*0.000001)+HalfLength+PlanningMargin);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  ColumnX:=Columns[ColumnIndex].ColumnX;
  ColumnY:=Columns[ColumnIndex].ColumnY;
  Direction:=VCDirection(ColumnX,ColumnY);
  Lateral:=VCColumnWay(self,aStroke,Direction,Closest,LowAlong,HighAlong);
  if (Lateral>=(fVC.ShapeReach+1000)) or (HighAlong<=0) then begin
   continue;
  end;
  Cap:=VCColumnCap(fVC.ShapeReach+1000,Lateral);
  FirstLevel:=Max(1,VCColumnLevel(self,LowAlong-Cap,false));
  LastLevel:=Min(fData.CountLevels-2,VCColumnLevel(self,HighAlong+Cap,true));
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;
  VCMask(aStroke,ColumnX,ColumnY,MaskDistance,Coverage);
  for Level:=FirstLevel to LastLevel do begin
   Position:=VCPosition(ColumnX,ColumnY,Level);
   CapsuleDistance:=VCWayDistance(aStroke,Position);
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
   Value:=VCValue(ColumnX,ColumnY,Level);
   {if (abs(Value)>=Limit) or not VCPushDistance(ColumnX,ColumnY,Level,Value,Limit,Distance) then begin
    continue;
   end;}
   if ((abs(Value)>=Limit) and not NeighborWithinLimit(ColumnX,ColumnY,Level)) or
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
