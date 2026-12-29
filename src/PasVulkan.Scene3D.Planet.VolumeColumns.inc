// The distance from a column ray to one piece of the way. Project both ends
// before finding the clamped parameter. The original segment supplies the
// position at the same parameter, including for a vertical piece.
const VCColumnOne=1 shl 30;

function VCColumnRay(const aDirection,aFrom,aTo:TVCVector;out aClosest:TVCVector):TpvInt32;
var Start,Stop,Segment:TVCVector;
    Parameter:TpvInt32;
begin
 Start:=VCSub(aFrom,VCScale(aDirection,VCDot(aFrom,aDirection,VCColumnOne),VCColumnOne));
 Stop:=VCSub(aTo,VCScale(aDirection,VCDot(aTo,aDirection,VCColumnOne),VCColumnOne));
 Segment:=VCSub(Stop,Start);
 Parameter:=TpvVolumeArithmetic.ClampedQ30(-VCDot64(Start,Segment),VCDot64(Segment,Segment));
 aClosest:=VCAdd(aFrom,VCScale(VCSub(aTo,aFrom),Parameter,VCColumnOne));
 result:=VCLength(VCAdd(Start,VCScale(Segment,Parameter,VCColumnOne)));
end;

// Keep the first piece on ties. The interval along the ray includes every
// endpoint, even when the nearest piece alone would cover fewer levels.
type TVCColumnPieces=record
      Count:TpvInt32;
      PieceFrom:array[0..TpvScene3DPlanetVolumeStroke.MaximumWay+1] of TVCVector;
      PieceTo:array[0..TpvScene3DPlanetVolumeStroke.MaximumWay+1] of TVCVector;
      // A sphere around all ends, in micrometers
      CenterX:TpvDouble;
      CenterY:TpvDouble;
      CenterZ:TpvDouble;
      Radius:TpvDouble;
     end;

// The pieces of the way of a stroke once, for many columns
procedure VCColumnPiecesOf(const aOwner:TpvScene3DPlanetVolumeStrokes;const aStroke:TpvScene3DPlanetVolumeStroke;out aPieces:TVCColumnPieces);
var Piece:TpvInt32;
    LowX,LowY,LowZ,HighX,HighY,HighZ:TpvDouble;
 procedure Extend(const aPoint:TVCVector);
 begin
  LowX:=Min(LowX,aPoint.x);
  LowY:=Min(LowY,aPoint.y);
  LowZ:=Min(LowZ,aPoint.z);
  HighX:=Max(HighX,aPoint.x);
  HighY:=Max(HighY,aPoint.y);
  HighZ:=Max(HighZ,aPoint.z);
 end;
 procedure Cover(const aPoint:TVCVector);
 begin
  aPieces.Radius:=Max(aPieces.Radius,sqrt(sqr(aPoint.x-aPieces.CenterX)+sqr(aPoint.y-aPieces.CenterY)+sqr(aPoint.z-aPieces.CenterZ)));
 end;
begin
 aPieces.Count:=Min(aOwner.VCWayPieces(aStroke),TpvScene3DPlanetVolumeStroke.MaximumWay+2);
 LowX:=Infinity;
 LowY:=Infinity;
 LowZ:=Infinity;
 HighX:=NegInfinity;
 HighY:=NegInfinity;
 HighZ:=NegInfinity;
 for Piece:=0 to aPieces.Count-1 do begin
  aOwner.VCWayPiece(aStroke,Piece,aPieces.PieceFrom[Piece],aPieces.PieceTo[Piece]);
  Extend(aPieces.PieceFrom[Piece]);
  Extend(aPieces.PieceTo[Piece]);
 end;
 aPieces.CenterX:=(LowX+HighX)*0.5;
 aPieces.CenterY:=(LowY+HighY)*0.5;
 aPieces.CenterZ:=(LowZ+HighZ)*0.5;
 aPieces.Radius:=0.0;
 for Piece:=0 to aPieces.Count-1 do begin
  Cover(aPieces.PieceFrom[Piece]);
  Cover(aPieces.PieceTo[Piece]);
 end;
end;

// The same as VCColumnWay by the pieces taken once
function VCColumnWayOf(const aPieces:TVCColumnPieces;const aDirection:TVCVector;out aClosest:TVCVector;out aLow,aHigh:TpvInt32):TpvInt32;
var Piece,Distance,AlongFrom,AlongTo:TpvInt32;
    Closest:TVCVector;
begin
 result:=High(TpvInt32);
 aLow:=High(TpvInt32);
 aHigh:=-High(TpvInt32);
 for Piece:=0 to aPieces.Count-1 do begin
  Distance:=VCColumnRay(aDirection,aPieces.PieceFrom[Piece],aPieces.PieceTo[Piece],Closest);
  if Distance<result then begin
   result:=Distance;
   aClosest:=Closest;
  end;
  AlongFrom:=VCDot(aPieces.PieceFrom[Piece],aDirection,VCColumnOne);
  AlongTo:=VCDot(aPieces.PieceTo[Piece],aDirection,VCColumnOne);
  aLow:=Min(aLow,Min(AlongFrom,AlongTo));
  aHigh:=Max(aHigh,Max(AlongFrom,AlongTo));
 end;
end;

// Whether a column ray surely lies at least a reach away from every piece of the way: the distance of VCColumnRay in
// double precision, with a margin of 5 mm for its rounding, so that a column it turns away would have been turned
// away by VCColumnWayOf as well (the integer ends and the Q30 direction are exact as doubles)
function VCColumnBeyond(const aPieces:TVCColumnPieces;const aDirection:TVCVector;const aReach:TpvInt32):Boolean;
const Margin=5000.0;
var Piece:TpvInt32;
    DirectionX,DirectionY,DirectionZ,Along,StartX,StartY,StartZ,StopX,StopY,StopZ,SegmentX,SegmentY,SegmentZ,
    SegmentSquare,Parameter,X,Y,Z,Limit:TpvDouble;
begin
 DirectionX:=aDirection.x/VCColumnOne;
 DirectionY:=aDirection.y/VCColumnOne;
 DirectionZ:=aDirection.z/VCColumnOne;
 // First the sphere around all ends: the way lies within it, and the distance to the ray changes by no more than
 // the distance moved
 Along:=(aPieces.CenterX*DirectionX)+(aPieces.CenterY*DirectionY)+(aPieces.CenterZ*DirectionZ);
 X:=aPieces.CenterX-(DirectionX*Along);
 Y:=aPieces.CenterY-(DirectionY*Along);
 Z:=aPieces.CenterZ-(DirectionZ*Along);
 if ((X*X)+(Y*Y)+(Z*Z))>=sqr(aReach+Margin+aPieces.Radius) then begin
  result:=true;
  exit;
 end;
 Limit:=sqr(aReach+Margin);
 for Piece:=0 to aPieces.Count-1 do begin
  Along:=(aPieces.PieceFrom[Piece].x*DirectionX)+(aPieces.PieceFrom[Piece].y*DirectionY)+(aPieces.PieceFrom[Piece].z*DirectionZ);
  StartX:=aPieces.PieceFrom[Piece].x-(DirectionX*Along);
  StartY:=aPieces.PieceFrom[Piece].y-(DirectionY*Along);
  StartZ:=aPieces.PieceFrom[Piece].z-(DirectionZ*Along);
  Along:=(aPieces.PieceTo[Piece].x*DirectionX)+(aPieces.PieceTo[Piece].y*DirectionY)+(aPieces.PieceTo[Piece].z*DirectionZ);
  StopX:=aPieces.PieceTo[Piece].x-(DirectionX*Along);
  StopY:=aPieces.PieceTo[Piece].y-(DirectionY*Along);
  StopZ:=aPieces.PieceTo[Piece].z-(DirectionZ*Along);
  SegmentX:=StopX-StartX;
  SegmentY:=StopY-StartY;
  SegmentZ:=StopZ-StartZ;
  SegmentSquare:=(SegmentX*SegmentX)+(SegmentY*SegmentY)+(SegmentZ*SegmentZ);
  if SegmentSquare>0.0 then begin
   Parameter:=Min(Max(-((StartX*SegmentX)+(StartY*SegmentY)+(StartZ*SegmentZ))/SegmentSquare,0.0),1.0);
  end else begin
   Parameter:=0.0;
  end;
  X:=StartX+(SegmentX*Parameter);
  Y:=StartY+(SegmentY*Parameter);
  Z:=StartZ+(SegmentZ*Parameter);
  if ((X*X)+(Y*Y)+(Z*Z))<Limit then begin
   result:=false;
   exit;
  end;
 end;
 result:=true;
end;

// The same as TpvScene3DPlanetVolumeStrokes.VCWayDistance by the pieces taken once
function VCWayDistanceOf(const aPieces:TVCColumnPieces;const aPosition:TVCVector):TpvInt32;
var Piece:TpvInt32;
    Offset:TVCVector;
    Nearest:TpvInt64;
begin
 Nearest:=High(TpvInt64);
 for Piece:=0 to aPieces.Count-1 do begin
  Offset:=VCSub(aPosition,VCClosest(aPosition,aPieces.PieceFrom[Piece],aPieces.PieceTo[Piece]));
  Nearest:=Min(Nearest,VCDot64(Offset,Offset));
 end;
 result:=TpvVolumeArithmetic.Saturate32(TpvInt64(TpvVolumeArithmetic.ISqrt64(TpvUInt64(Nearest))));
end;

function VCColumnWay(const aOwner:TpvScene3DPlanetVolumeStrokes;const aStroke:TpvScene3DPlanetVolumeStroke;
                     const aDirection:TVCVector;out aClosest:TVCVector;out aLow,aHigh:TpvInt32):TpvInt32;
var Piece,Distance,AlongFrom,AlongTo:TpvInt32;
    PieceFrom,PieceTo,Closest:TVCVector;
begin
 result:=High(TpvInt32);
 aLow:=High(TpvInt32);
 aHigh:=-High(TpvInt32);
 for Piece:=0 to aOwner.VCWayPieces(aStroke)-1 do begin
  aOwner.VCWayPiece(aStroke,Piece,PieceFrom,PieceTo);
  Distance:=VCColumnRay(aDirection,PieceFrom,PieceTo,Closest);
  if Distance<result then begin
   result:=Distance;
   aClosest:=Closest;
  end;
  AlongFrom:=VCDot(PieceFrom,aDirection,VCColumnOne);
  AlongTo:=VCDot(PieceTo,aDirection,VCColumnOne);
  aLow:=Min(aLow,Min(AlongFrom,AlongTo));
  aHigh:=Max(aHigh,Max(AlongFrom,AlongTo));
 end;
end;

function VCColumnCap(const aRadius,aDistance:TpvInt32):TpvInt32;
begin
 if aDistance>=aRadius then begin
  result:=0;
 end else begin
  result:=TpvVolumeArithmetic.ISqrt64(TpvUInt64((TpvInt64(aRadius)*aRadius)-(TpvInt64(aDistance)*aDistance)));
 end;
end;

// Locate an integer radius on the actual grid. Its level spacing can vary
// by one micrometer, so division by a rounded step would drift near a tie.
function VCColumnLevel(const aOwner:TpvScene3DPlanetVolumeStrokes;const aRadius:TpvInt32;const aCeil:Boolean):TpvInt32;
var Left,Right,Middle,Radius:TpvInt32;
begin
 Left:=0;
 Right:=aOwner.fData.CountLevels;
 while Left<Right do begin
  Middle:=Left+((Right-Left) shr 1);
  Radius:=aOwner.VCLevel(Middle);
  if (Radius<aRadius) or ((Radius=aRadius) and not aCeil) then begin
   Left:=Middle+1;
  end else begin
   Right:=Middle;
  end;
 end;
 if aCeil then begin
  result:=Left;
 end else begin
  result:=Left-1;
 end;
end;

function VCColumnDelta(const aOwner:TpvScene3DPlanetVolumeStrokes;const aX,aY,aLevel,aWanted:TpvInt32;
                       const aBefore:TpvScene3DPlanetVolumeData.TSample):TpvScene3DPlanetVolumeData.TSample;
begin
 result:=aBefore;
 result.Delta:=0;
 result.Delta:=VCEncode(aWanted-VCComposeRaw(aOwner.VCLevel(aLevel),aOwner.VCHeight(aX,aY,aLevel),result));
end;

// The deepest piece starts the column. Each level uses only the pieces
// that reach it, including a weak rim beyond the falloff.
procedure TpvScene3DPlanetVolumeStrokes.ApplyMelt(const aStroke:TpvScene3DPlanetVolumeStroke);
var Columns:TColumns;
    ColumnIndex:TpvSizeInt;
    Center,ClosestFloat:TpvVector3D;
    HalfLength:TpvDouble;
    Direction,PieceFrom,PieceTo,Closest:TVCVector;
    x,y,Level,FirstLevel,Piece,CountPieces,Lateral,Along,Height,Weight,Plain,Old,Wanted,MaskDistance,Coverage:TpvInt32;
    EmptyPage:Boolean;
    PieceFirst,PieceWeights:array[0..TpvScene3DPlanetVolumeStroke.MaximumWay+1] of TpvInt32;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
begin
 WayBounds(aStroke,Center,HalfLength);
 Columns:=CollectColumns(Center,aStroke.Radius+HalfLength+PlanningMargin);
 CountPieces:=VCWayPieces(aStroke);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  x:=Columns[ColumnIndex].ColumnX;
  y:=Columns[ColumnIndex].ColumnY;
  if WayRayDistance(aStroke,fData.ColumnDirection(x,y),ClosestFloat)>=(aStroke.Radius+PlanningMargin) then begin
   continue;
  end;
  if fPlanning then begin
   PlanColumn(x,y);
   PlanLevels(x,y,0,fData.CountLevels-1,true);
   continue;
  end;
  Direction:=VCDirection(x,y);
  Height:=VCColumnHeight(x,y);
  VCMask(aStroke,x,y,MaskDistance,Coverage);
  FirstLevel:=fData.CountLevels;
  for Piece:=0 to CountPieces-1 do begin
   VCWayPiece(aStroke,Piece,PieceFrom,PieceTo);
   Lateral:=VCColumnRay(Direction,PieceFrom,PieceTo,Closest);
   Along:=VCDot(Closest,Direction,VCColumnOne);
   PieceFirst[Piece]:=fData.CountLevels;
   PieceWeights[Piece]:=0;
   if (Lateral<fVC.Radius) and (Along>0) then begin
    Weight:=VCMul(VCMul(Max(VCFalloffWeight(aStroke,Lateral),150000),fVC.Amount),1000000-Coverage);
    if Weight>0 then begin
     PieceFirst[Piece]:=Max(0,VCColumnLevel(self,Min(Height,Along)-fVC.Radius,false));
     PieceWeights[Piece]:=Weight;
     FirstLevel:=Min(FirstLevel,PieceFirst[Piece]);
    end;
   end;
  end;
  EmptyPage:=false;
  for Level:=FirstLevel to fData.CountLevels-1 do begin
   // An absent page supplies the same untouched value at every level.
   if (Level=FirstLevel) or ((Level and TpvScene3DPlanetVolumeData.PageMask)=0) then begin
    EmptyPage:=fData.GetEntry(x shr TpvScene3DPlanetVolumeData.PageShift,y shr TpvScene3DPlanetVolumeData.PageShift,
                              Level shr TpvScene3DPlanetVolumeData.PageShift)=TpvScene3DPlanetVolumeData.EntryUntouched;
   end;
   if EmptyPage then begin
    continue;
   end;
   fData.GetSample(x,y,Level,Before);
   // A basis retained by another level does not make an untouched sample
   // editable merely because its page happened to have been allocated.
   if (Before.Carve=TpvVolumeArithmetic.SampleNever) and (Before.Fill=TpvVolumeArithmetic.SampleNever) and
      (Before.Delta=0) then begin
    continue;
   end;
   Weight:=0;
   for Piece:=0 to CountPieces-1 do begin
    if PieceFirst[Piece]<=Level then begin
     Weight:=Max(Weight,PieceWeights[Piece]);
    end;
   end;
   Plain:=Min(Max(VCLevel(Level)-Height,-1000000),1000000);
   Old:=Min(Max(VCValue(x,y,Level),-1000000),1000000);
   if (abs(Plain-Old)>10000) and (Level>0) and (Level<(fData.CountLevels-1)) then begin
    Wanted:=Old+Min(Max(Plain-Old,-Weight),Weight);
    After:=VCColumnDelta(self,x,y,Level,Wanted,Before);
   end else begin
    After.Carve:=TpvVolumeArithmetic.SampleNever;
    After.Fill:=TpvVolumeArithmetic.SampleNever;
    After.Delta:=0;
   end;
   WriteSample(aStroke,x,y,Level,Before,After);
  end;
 end;
 FinishChanged;
end;

// The wall frame and the probe positions are independent of the field.

// Invert the equal-area mapping by finding the first-quarter angle whose
// cross product is closest to zero. This uses the same fixed polynomials
// as the forward mapping and never calls a floating point angle function.
function VCWallTurn(const aX,aY:TpvInt32):TpvInt32;
var Low,High,Middle:TpvInt32;
    LowError,HighError,Error,Sine,Cosine:TpvInt64;
begin
 if aY=0 then begin
  result:=0;
  exit;
 end;
 if aX=0 then begin
  result:=VCColumnOne;
  exit;
 end;
 Low:=0;
 High:=VCColumnOne;
 LowError:=TpvInt64(aY)*VCColumnOne;
 HighError:=TpvInt64(aX)*VCColumnOne;
 while (High-Low)>1 do begin
  Middle:=Low+((High-Low) shr 1);
  TpvVolumeArithmetic.SinCosQ30(Middle,Sine,Cosine);
  Error:=(aY*Cosine)-(aX*Sine);
  if Error>0 then begin
   Low:=Middle;
   LowError:=Error;
  end else begin
   High:=Middle;
   HighError:=-Error;
  end;
 end;
 if LowError<HighError then begin
  result:=Low;
 end else begin
  result:=High;
 end;
end;

function VCWallInterpolate(const aLeft,aRight,aFraction:TpvInt32):TpvInt32;
begin
 result:=TpvVolumeArithmetic.ShiftRightRound((TpvInt64(aLeft)*(VCColumnOne-aFraction))+
                                            (TpvInt64(aRight)*aFraction),30);
end;

procedure TpvScene3DPlanetVolumeStrokes.ApplyWall(const aStroke:TpvScene3DPlanetVolumeStroke);
const CellSize=150000;
var Columns:TColumns;
    ColumnIndex:TpvSizeInt;
    Center:TpvVector3D;
    HalfLength:TpvDouble;
    PlaneCenter,Side,Up,Place,Offset,Direction,Closest,Position:TVCVector;
    Reach,Outer,Cells,CellX,CellY,x,y,Level,FirstLevel,LastLevel,LowAlong,HighAlong,Lateral,Cap,Distance:TpvInt32;
    MaskDistance,Coverage,Weight,Old,Wanted,Piece:TpvInt32;
    Near:array of Boolean;
    Before,After:TpvScene3DPlanetVolumeData.TSample;

 procedure Coordinate(const aSigned:TpvInt32;out aBase,aFraction:TpvInt32);
 var Product:TpvInt64;
 begin
  Product:=(TpvInt64(VCColumnOne)+aSigned)*fData.ColumnResolution;
  aBase:=Product shr 31;
  aFraction:=((Product and $7fffffff)+1) shr 1;
 end;

 // Capture each input block of the probes even where no page is written.
 // The value pass reads only, in the order x, y, z with one rounding per axis.
 function Probe(const aPlace:TVCVector):TpvInt32;
 var Radius,Radial,Turn,u,v,t,BaseX,BaseY,BaseZ,FractionX,FractionY,FractionZ,i,j,k,WrappedX,WrappedY:TpvInt32;
     Root,Key:TpvInt64;
     Samples:array[0..1,0..1,0..1] of TpvInt32;
     Rows,Layers:array[0..1] of TpvInt32;
 begin
  result:=0;
  Radius:=VCLength(aPlace);
  // sqrt(1-|z|/r) as the planar length divided by sqrt(r*(r+|z|)).
  // This form retains precision near a pole.
  Root:=TpvVolumeArithmetic.ISqrt64(TpvUInt64(Radius)*(TpvUInt64(Radius)+TpvUInt64(abs(aPlace.z))));
  Radial:=Min(VCColumnOne,TpvInt32(TpvVolumeArithmetic.DivRound(TpvInt64(VCLength(VCVector(aPlace.x,aPlace.y,0)))*VCColumnOne,Root)));
  Turn:=VCWallTurn(abs(aPlace.x),abs(aPlace.y));
  v:=VCMulDiv(Radial,Turn,VCColumnOne);
  u:=Radial-v;
  if aPlace.z<0 then begin
   t:=u;
   u:=VCColumnOne-v;
   v:=VCColumnOne-t;
  end;
  if aPlace.x<0 then begin
   u:=-u;
  end;
  if aPlace.y<0 then begin
   v:=-v;
  end;
  Coordinate(u,BaseX,FractionX);
  Coordinate(v,BaseY,FractionY);
  if not fPlanning then begin
   Radius:=Min(Max(Radius,VCLevel(1)),VCLevel(fData.CountLevels-2));
   BaseZ:=VCColumnLevel(self,Radius,false);
   FractionZ:=VCMulDiv(Radius-VCLevel(BaseZ),VCColumnOne,VCLevel(BaseZ+1)-VCLevel(BaseZ));
  end;
  for j:=0 to 1 do begin
   for i:=0 to 1 do begin
    TpvScene3DPlanetVolumeData.WrapColumn(BaseX+i,BaseY+j,fData.ColumnResolution,WrappedX,WrappedY);
    if fPlanning then begin
     Key:=(TpvInt64(1) shl 32) or fData.PageKey(WrappedX shr TpvScene3DPlanetVolumeData.PageShift,
                                                WrappedY shr TpvScene3DPlanetVolumeData.PageShift,0);
     if fPlanPageTable.Find(Key)<0 then begin
      fPlanPageTable.Add(Key,fPlan.CountColumns);
      PlanColumn(WrappedX,WrappedY);
     end;
    end else begin
     for k:=0 to 1 do begin
      Samples[k,j,i]:=VCValue(WrappedX,WrappedY,BaseZ+k);
     end;
    end;
   end;
  end;
  if not fPlanning then begin
   for k:=0 to 1 do begin
    for j:=0 to 1 do begin
     Rows[j]:=VCWallInterpolate(Samples[k,j,0],Samples[k,j,1],FractionX);
    end;
    Layers[k]:=VCWallInterpolate(Rows[0],Rows[1],FractionY);
   end;
   result:=TpvVolumeArithmetic.ZeroRule(VCWallInterpolate(Layers[0],Layers[1],FractionZ));
  end;
 end;

begin
 WayBounds(aStroke,Center,HalfLength);
 Reach:=Min(Max(VCMul(fVC.Radius,600000),500000),1200000);
 PlaneCenter:=VCSub(fVC.Center,VCScale(fVC.Normal,VCDot(fVC.Normal,fVC.Center,VCColumnOne)-fVC.Value,VCColumnOne));
 Side:=VCNormalize(VCCross(VCNormalize(PlaneCenter),fVC.Normal));
 Up:=VCNormalize(VCCross(fVC.Normal,Side));
 Offset:=VCScale(fVC.Normal,Reach,VCColumnOne);
 Outer:=0;
 for Piece:=0 to WayCount(aStroke)-1 do begin
  Outer:=Max(Outer,VCLength(VCSub(VCWayPlace(aStroke,Piece),fVC.Center)));
 end;
 Outer:=Outer+fVC.ShapeReach;
 Cells:=((Outer+CellSize-1) div CellSize)+1;
 fPlan.WallCells:=Cells;
 Near:=nil;
 if not fPlanning then begin
  SetLength(Near,sqr((Cells*2)+1));
 end;
 for CellY:=-Cells to Cells do begin
  for CellX:=-Cells to Cells do begin
   Place:=VCAdd(VCAdd(PlaneCenter,VCScale(Side,CellX*CellSize,VCColumnOne)),VCScale(Up,CellY*CellSize,VCColumnOne));
   if fPlanning then begin
    Probe(VCSub(Place,Offset));
    Probe(VCAdd(Place,Offset));
   end else begin
    Near[((CellY+Cells)*((Cells*2)+1))+(CellX+Cells)]:=(Probe(VCSub(Place,Offset))<0) and (Probe(VCAdd(Place,Offset))>0);
   end;
  end;
 end;
 Columns:=CollectColumns(Center,(fVC.ShapeReach*Double(1e-6))+HalfLength+PlanningMargin);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  x:=Columns[ColumnIndex].ColumnX;
  y:=Columns[ColumnIndex].ColumnY;
  Direction:=VCDirection(x,y);
  Lateral:=VCColumnWay(self,aStroke,Direction,Closest,LowAlong,HighAlong);
  if (VCDot(Closest,Direction,VCColumnOne)<=0) or (Lateral>=fVC.ShapeReach) then begin
   continue;
  end;
  Cap:=VCColumnCap(fVC.ShapeReach,Lateral);
  FirstLevel:=Max(2,VCColumnLevel(self,LowAlong-Cap,true));
  LastLevel:=Min(fData.CountLevels-3,VCColumnLevel(self,HighAlong+Cap,false));
  if FirstLevel>LastLevel then begin
   continue;
  end;
  if fPlanning then begin
   PlanLevels(x,y,FirstLevel,LastLevel,false);
   continue;
  end;
  VCMask(aStroke,x,y,MaskDistance,Coverage);
  for Level:=FirstLevel to LastLevel do begin
   Position:=VCPosition(x,y,Level);
   Distance:=VCDot(fVC.Normal,Position,VCColumnOne)-fVC.Value;
   if abs(Distance)>Reach then begin
    continue;
   end;
   Place:=VCSub(Position,PlaneCenter);
   CellX:=VCMulDiv(VCDot(Place,Side,VCColumnOne),1,CellSize);
   CellY:=VCMulDiv(VCDot(Place,Up,VCColumnOne),1,CellSize);
   if (abs(CellX)>Cells) or (abs(CellY)>Cells) or not Near[((CellY+Cells)*((Cells*2)+1))+(CellX+Cells)] then begin
    continue;
   end;
   if aStroke.Shape>0 then begin
    Weight:=VCShapeWeight(aStroke,Position);
   end else begin
    Weight:=VCFalloffWeight(aStroke,VCWayDistance(aStroke,Position));
   end;
   Weight:=VCMul(VCMul(Weight,fVC.Amount),1000000-Coverage);
   if Weight<1000 then begin
    continue;
   end;
   Old:=Min(Max(VCValue(x,y,Level),-1000000),1000000);
   Wanted:=Old+VCMul(Min(Max(Distance,-1000000),1000000)-Old,Weight);
   if abs(Wanted-Old)>3000 then begin
    fData.GetSample(x,y,Level,Before);
    After:=VCColumnDelta(self,x,y,Level,Wanted,Before);
    WriteSample(aStroke,x,y,Level,Before,After);
   end;
  end;
 end;
 FinishChanged;
end;

// Column search and shaping for flattening.

procedure TpvScene3DPlanetVolumeStrokes.ApplyFlatten(const aStroke:TpvScene3DPlanetVolumeStroke);
var Columns:TColumns;
    ColumnIndex:TpvSizeInt;
    Center:TpvVector3D;
    HalfLength:TpvDouble;
    Direction,Closest,PieceFrom,PieceTo,PieceClosest:TVCVector;
    Way,x,y,Level,TargetLevel,FloorLevel,PlateFloor,FirstChanged,LastChanged,FirstLevel,LastLevel,LimitLevel:TpvInt32;
    Target,TargetRadius,Cosine,Top,Depth,Step,Rim,Outer,Side,Distance,LowAlong,HighAlong,Piece,Weight,FreeShare:TpvInt32;
    MaskDistance,Coverage,KeepIndex,p,u,Old,Wanted:TpvInt32;
    Deep,RoundBody,Earth,Fill,Again,Plate,Changed,Any:Boolean;
    ColumnKey:TpvInt64;
    Keep:PFlattenColumn;
    Changes:array of TpvInt32;
    Used:array of Boolean;
    Before,After:TpvScene3DPlanetVolumeData.TSample;

 function Inside(const aLevel:TpvInt32):Boolean;
 begin
  result:=(aLevel>=2) and (aLevel<=(fData.CountLevels-3));
 end;

begin
 if (aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagCeiling)<>0 then begin
  Way:=-1;
 end else begin
  Way:=1;
 end;
 Deep:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagDeep)<>0;
 RoundBody:=((fVC.Plate>0) or Deep) and (aStroke.Shape=0) and (fVC.Amount>990000) and (Way>0);
 Rim:=Max(VCMulDiv(fVC.Radius+fVC.Inner,1,2),fVC.Radius-300000);
 Outer:=fVC.ShapeReach;
 if RoundBody then begin
  inc(Outer,250000);
 end;
 WayBounds(aStroke,Center,HalfLength);
 Used:=nil;
 Changes:=nil;
 if not fPlanning then begin
  SetLength(Used,fData.CountLevels);
  SetLength(Changes,fData.CountLevels);
 end;

 Columns:=CollectColumns(Center,(Outer*Double(1e-6))+HalfLength+PlanningMargin);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  x:=Columns[ColumnIndex].ColumnX;
  y:=Columns[ColumnIndex].ColumnY;
  Direction:=VCDirection(x,y);
  Distance:=VCColumnWay(self,aStroke,Direction,Closest,LowAlong,HighAlong);
  if (Distance>=Outer) or (VCDot(Closest,Direction,VCColumnOne)<=0) then begin
   continue;
  end;
  Side:=Distance-Rim;
  Target:=fVC.Value;
  if VCDot(fVC.Normal,fVC.Normal,VCColumnOne)>(VCColumnOne shr 1) then begin
   Cosine:=VCDot(fVC.Normal,Direction,VCColumnOne);
   if Cosine<(VCColumnOne shr 1) then begin
    continue;
   end;
   Target:=VCMulDiv(Target,VCColumnOne,Cosine);
  end;
  TargetLevel:=VCColumnLevel(self,Target,Way<0);
  if not (Inside(TargetLevel) and Inside(TargetLevel+Way)) then begin
   continue;
  end;
  TargetRadius:=VCLevel(TargetLevel);
  Step:=abs(VCLevel(TargetLevel+Way)-TargetRadius);
  Top:=Max((fVC.Start-Target)*Way,0)+VCColumnCap(fVC.Radius,Distance);
  if fVC.Opposite>0 then begin
   Top:=Min(Top,((fVC.Opposite-Target)*Way)-100000);
  end;
  PlateFloor:=TargetLevel;
  if fVC.Plate>0 then begin
   Depth:=fVC.Plate;
   PlateFloor:=Max(VCColumnLevel(self,TargetRadius-fVC.Plate,false)-2,2);
  end else if Deep then begin
   Depth:=1000000000;
  end else begin
   Depth:=1200000+Max(abs(fVC.Start-Target),(Target-VCLength(Closest))*Way*2);
   for Piece:=0 to VCWayPieces(aStroke)-1 do begin
    VCWayPiece(aStroke,Piece,PieceFrom,PieceTo);
    if (VCColumnRay(Direction,PieceFrom,PieceTo,PieceClosest)<Outer) and
       (VCDot(PieceClosest,Direction,VCColumnOne)>0) then begin
     Depth:=Max(Depth,1200000+Max(abs(fVC.Start-Target),(Target-VCLength(PieceClosest))*Way*2));
    end;
   end;
  end;

  // Reserve the entire geometric search interval without consulting the
  // ground or the gesture. A deep fill can resume from any previous floor.
  if fPlanning then begin
   if Deep then begin
    FirstLevel:=2;
    LastLevel:=fData.CountLevels-3;
   end else begin
    LimitLevel:=VCColumnLevel(self,Target+(Way*Max(Top+300000,Step)),Way>0);
    FloorLevel:=VCColumnLevel(self,TargetRadius-(Way*Depth),Way<0)-Way;
    FirstLevel:=Max(2,Min(PlateFloor,Min(FloorLevel,LimitLevel)));
    LastLevel:=Min(fData.CountLevels-3,Max(TargetLevel,Max(FloorLevel,LimitLevel)));
   end;
   PlanColumn(x,y);
   PlanLevels(x,y,FirstLevel,LastLevel,false);
   continue;
  end;

  VCMask(aStroke,x,y,MaskDistance,Coverage);
  FreeShare:=1000000-Coverage;
  if FreeShare<=0 then begin
   continue;
  end;
  if aStroke.Shape>0 then begin
   Weight:=VCMul(VCMul(VCShapeWeight(aStroke,VCScale(Direction,VCLength(Closest),VCColumnOne)),fVC.Amount),FreeShare);
   if Weight<1000 then begin
    continue;
   end;
  end else begin
   Weight:=VCMul(VCMul(VCFalloffWeight(aStroke,Distance),fVC.Amount),FreeShare);
  end;

  Earth:=VCValue(x,y,TargetLevel)<0;
  FloorLevel:=TargetLevel;
  Fill:=false;
  if not Earth then begin
   while Inside(FloorLevel) and (VCValue(x,y,FloorLevel)>=0) and (abs(VCLevel(FloorLevel)-TargetRadius)<=Depth) do begin
    dec(FloorLevel,Way);
   end;
   Fill:=Inside(FloorLevel) and (VCValue(x,y,FloorLevel)<0);
  end;
  ColumnKey:=(TpvInt64(y)*fData.ColumnResolution)+x;
  KeepIndex:=fFlattenTable.Find(ColumnKey);
  if KeepIndex>=0 then begin
   Keep:=@fFlattenColumns[KeepIndex];
  end else begin
   Keep:=nil;
  end;
  Again:=Earth and (aStroke.StrokeID<>0) and assigned(Keep) and (Keep^.StrokeID=aStroke.StrokeID);
  // Only an anonymous stroke has to infer a plate from its shape. An identified one continues
  // its own fill or plate only when the selected player's column remembers the same stroke.
  //if Earth and (fVC.Plate>0) and (Way>0) and not Again then begin
  if Earth and (fVC.Plate>0) and (Way>0) and (aStroke.StrokeID=0) then begin
   Level:=TargetLevel;
   while Inside(Level) and (VCValue(x,y,Level)<0) and ((TargetRadius-VCLevel(Level))<=fVC.Plate) do begin
    dec(Level);
   end;
   Again:=Inside(Level) and (VCValue(x,y,Level)>=0) and ((TargetRadius-VCLevel(Level))<(fVC.Plate-VCMulDiv(Step,1,2)));
  end;
  Plate:=(fVC.Plate>0) and (Again or not (Earth or Fill));
  if Again and Deep and not Plate then begin
   if assigned(Keep) and (Keep^.StrokeID=aStroke.StrokeID) and (Keep^.FloorLevel>=0) then begin
    FloorLevel:=Keep^.FloorLevel;
    Fill:=true;
   end else begin
    FloorLevel:=TargetLevel;
   end;
  end;
  if Plate then begin
   FloorLevel:=PlateFloor;
  end;

  // Compute the whole column before changing any sample or gesture state.
  Any:=false;
  FirstChanged:=fData.CountLevels;
  LastChanged:=-1;
  Level:=FloorLevel;
  while Inside(Level) do begin
   p:=(VCLevel(Level)-Target)*Way;
   if p>Max(Top+300000,Step) then begin
    break;
   end;
   u:=VCValue(x,y,Level);
   Old:=Min(Max(u,-1000000),1000000);
   Wanted:=u;
   Changed:=false;
   if RoundBody and (Fill or Plate) and ((not Earth) or Again) and ((p<=0) or (Level=(TargetLevel+1))) and
      not ((Side<(-100000)) and ((Level=TargetLevel) or (Level=(TargetLevel+1)))) then begin
    Wanted:=Max(p,Side);
    if Plate then begin
     Wanted:=Max(Wanted,-(p+fVC.Plate));
    end;
    Wanted:=Old+VCMul(Min(Max(Min(u,Wanted),-1000000),1000000)-Old,FreeShare);
    Changed:=abs(Wanted-Old)>3000;
   end else begin
    if ((Level=TargetLevel) or (Level=(TargetLevel+Way))) and (Earth or Fill or Plate) then begin
     Wanted:=p;
     Changed:=true;
    end else if p<=0 then begin
     if Fill then begin
      Wanted:=Min(u,p);
     end else if Plate then begin
      Wanted:=Min(u,Max(p,-(p+fVC.Plate)));
     end;
     Changed:=Wanted<>u;
    end else if Top>0 then begin
     Wanted:=Max(u,Min(p,Top-p));
     Changed:=Wanted<>u;
    end;
    if Changed then begin
     Wanted:=Old+VCMul(Min(Max(Wanted,-1000000),1000000)-Old,Weight);
    end;
   end;
   Used[Level]:=Changed;
   if Changed then begin
    Changes[Level]:=Wanted;
    FirstChanged:=Min(FirstChanged,Level);
    LastChanged:=Max(LastChanged,Level);
    Any:=Any or (abs(Wanted-Old)>3000);
   end;
   inc(Level,Way);
  end;
  if not Any then begin
   continue;
  end;
  if (aStroke.StrokeID<>0) and (Plate or Fill) then begin
   if KeepIndex<0 then begin
    KeepIndex:=fCountFlattenColumns;
    if length(fFlattenColumns)<=fCountFlattenColumns then begin
     SetLength(fFlattenColumns,(fCountFlattenColumns*2)+16);
    end;
    inc(fCountFlattenColumns);
    fFlattenTable.Add(ColumnKey,KeepIndex);
    Keep:=@fFlattenColumns[KeepIndex];
    Keep^.StrokeID:=0;
    Keep^.FloorLevel:=-1;
   end;
   if Keep^.StrokeID<>aStroke.StrokeID then begin
    Keep^.StrokeID:=aStroke.StrokeID;
    if Fill and not Plate then begin
     Keep^.FloorLevel:=FloorLevel;
    end else begin
     Keep^.FloorLevel:=-1;
    end;
   end;
  end;
  for Level:=FirstChanged to LastChanged do begin
   if Used[Level] then begin
    fData.GetSample(x,y,Level,Before);
    After:=VCColumnDelta(self,x,y,Level,Changes[Level],Before);
    WriteSample(aStroke,x,y,Level,Before,After);
   end;
  end;
 end;
 FinishChanged;
end;
