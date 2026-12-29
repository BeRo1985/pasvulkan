// The same units and rounding are used for both shader translations. A brush weight of one is
// 1000000. Directions are Q2.30. Products are widened before either rounding or saturation.
function VCVector(const aX,aY,aZ:TpvInt32):TVCVector; inline;
begin
 result.x:=aX;
 result.y:=aY;
 result.z:=aZ;
end;

function VCSub(const aA,aB:TVCVector):TVCVector; inline;
begin
 result:=VCVector(aA.x-aB.x,aA.y-aB.y,aA.z-aB.z);
end;

function VCAdd(const aA,aB:TVCVector):TVCVector; inline;
begin
 result:=VCVector(aA.x+aB.x,aA.y+aB.y,aA.z+aB.z);
end;

function VCMulDiv(const aA,aB,aD:TpvInt32):TpvInt32; inline;
begin
 result:=TpvVolumeArithmetic.Saturate32(TpvVolumeArithmetic.DivRound(TpvInt64(aA)*aB,aD));
end;

function VCRatio(const aA,aB:TpvInt32):TpvInt32; inline;
begin
 result:=VCMulDiv(aA,1000000,aB);
end;

function VCMul(const aA,aB:TpvInt32):TpvInt32; inline;
begin
 result:=VCMulDiv(aA,aB,1000000);
end;

function VCScale(const aV:TVCVector;const aFactor,aD:TpvInt32):TVCVector; inline;
begin
 result:=VCVector(VCMulDiv(aV.x,aFactor,aD),VCMulDiv(aV.y,aFactor,aD),VCMulDiv(aV.z,aFactor,aD));
end;

function VCDot64(const aA,aB:TVCVector):TpvInt64; inline;
begin
 result:=(TpvInt64(aA.x)*aB.x)+(TpvInt64(aA.y)*aB.y)+(TpvInt64(aA.z)*aB.z);
end;

function VCDot(const aA,aB:TVCVector;const aD:TpvInt32):TpvInt32; inline;
begin
 result:=TpvVolumeArithmetic.Saturate32(TpvVolumeArithmetic.DivRound(VCDot64(aA,aB),aD));
end;

function VCLength(const aV:TVCVector):TpvInt32; inline;
begin
 result:=TpvVolumeArithmetic.Saturate32(TpvInt64(TpvVolumeArithmetic.ISqrt64(TpvUInt64(VCDot64(aV,aV)))));
end;

function VCNormalize(const aV:TVCVector):TVCVector;
var Magnitude:TpvInt32;
begin
 Magnitude:=VCLength(aV);
 if Magnitude=0 then begin
  result:=VCVector(0,0,1 shl 30);
 end else begin
  result:=VCScale(aV,1 shl 30,Magnitude);
 end;
end;

function VCCross(const aA,aB:TVCVector):TVCVector;
begin
 result.x:=TpvVolumeArithmetic.ShiftRightRound((TpvInt64(aA.y)*aB.z)-(TpvInt64(aA.z)*aB.y),30);
 result.y:=TpvVolumeArithmetic.ShiftRightRound((TpvInt64(aA.z)*aB.x)-(TpvInt64(aA.x)*aB.z),30);
 result.z:=TpvVolumeArithmetic.ShiftRightRound((TpvInt64(aA.x)*aB.y)-(TpvInt64(aA.y)*aB.x),30);
end;

function VCClosest(const aPoint,aFrom,aTo:TVCVector):TVCVector;
var Segment:TVCVector;
    Parameter:TpvInt32;
begin
 Segment:=VCSub(aTo,aFrom);
 Parameter:=TpvVolumeArithmetic.ClampedQ30(VCDot64(VCSub(aPoint,aFrom),Segment),VCDot64(Segment,Segment));
 result:=VCAdd(aFrom,VCScale(Segment,Parameter,1 shl 30));
end;

function VCSmoothstep(const aValue:TpvInt32):TpvInt32;
var u:TpvInt32;
begin
 u:=Min(Max(aValue,0),1000000);
 result:=VCMul(VCMul(u,u),3000000-(2*u));
end;

function VCEncode(const aValue:TpvInt32):TpvInt32; inline;
begin
 result:=TpvVolumeArithmetic.EncodeSample(aValue);
end;

function VCSmoothMaximum(const aA,aB:TpvInt32):TpvInt32;
var h:TpvInt32;
begin
 h:=200000-abs(aA-aB);
 result:=Max(aA,aB);
 if h>0 then begin
  inc(result,VCMulDiv(h,h,800000));
 end;
end;

function VCComposeRaw(const aRadius,aHeight:TpvInt32;const aFields:TpvScene3DPlanetVolumeData.TSample):TpvInt32;
begin
 result:=Min(Max(aRadius-aHeight,-4000000),4000000);
 if aFields.Carve<>TpvScene3DPlanetVolumeData.SampleNever then begin
  result:=VCSmoothMaximum(result,aFields.Carve*250);
 end;
 if aFields.Fill<>TpvScene3DPlanetVolumeData.SampleNever then begin
  result:=-VCSmoothMaximum(-result,aFields.Fill*250);
 end;
 inc(result,aFields.Delta*250);
end;

function VCCompose(const aRadius,aHeight:TpvInt32;const aFields:TpvScene3DPlanetVolumeData.TSample):TpvInt32;
begin
 result:=TpvVolumeArithmetic.ZeroRule(VCComposeRaw(aRadius,aHeight,aFields));
end;

function TpvScene3DPlanetVolumeStrokes.VCLevel(const aLevel:TpvInt32):TpvInt32;
begin
 result:=TpvVolumeArithmetic.LevelRadiusMicrometers(aLevel,fData.BottomMicrometers,fData.SpanMicrometers,fData.CountLevels-1);
end;

// The direction of a column, kept for the next time in a table of 256 by 256 columns by the low bits of their
// coordinates (a window of a stroke fits without two columns on one entry)
function TpvScene3DPlanetVolumeStrokes.VCDirection(const aX,aY:TpvInt32):TVCVector;
const CacheBits=8;
      CacheMask=(1 shl CacheBits)-1;
var x,y:TpvInt32;
    dx,dy,dz:TpvInt64;
    Entry:TpvSizeInt;
    Key:TpvUInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,x,y);
 if length(fDirectionCacheKeys)=0 then begin
  SetLength(fDirectionCacheKeys,1 shl (CacheBits*2));
  SetLength(fDirectionCacheValues,1 shl (CacheBits*2));
  FillChar(fDirectionCacheKeys[0],length(fDirectionCacheKeys)*SizeOf(TpvUInt32),#0);
 end;
 Entry:=(x and CacheMask) or ((y and CacheMask) shl CacheBits);
 Key:=(TpvUInt32(y)*TpvUInt32(fData.ColumnResolution))+TpvUInt32(x)+1;
 if fDirectionCacheKeys[Entry]=Key then begin
  result:=fDirectionCacheValues[Entry];
 end else begin
  TpvVolumeArithmetic.ColumnDirectionQ30(x,y,fData.ColumnResolution,dx,dy,dz);
  result:=VCVector(dx,dy,dz);
  fDirectionCacheKeys[Entry]:=Key;
  fDirectionCacheValues[Entry]:=result;
 end;
end;

function TpvScene3DPlanetVolumeStrokes.VCPosition(const aX,aY,aLevel:TpvInt32):TVCVector;
begin
 result:=VCScale(VCDirection(aX,aY),VCLevel(aLevel),1 shl 30);
end;

function TpvScene3DPlanetVolumeStrokes.VCHeight(const aX,aY,aLevel:TpvInt32):TpvInt32;
begin
 result:=Micrometers(fData.GetComposeHeight(aX,aY,aLevel));
end;

function TpvScene3DPlanetVolumeStrokes.VCColumnHeight(const aX,aY:TpvInt32):TpvInt32;
var x,y:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,x,y);
 result:=Micrometers(fData.ColumnHeight(x,y));
end;

function TpvScene3DPlanetVolumeStrokes.VCValue(const aX,aY,aLevel:TpvInt32):TpvInt32;
var Fields:TpvScene3DPlanetVolumeData.TSample;
begin
 if aLevel<=0 then begin
  result:=-1000000;
 end else if aLevel>=(fData.CountLevels-1) then begin
  result:=1000000;
 end else begin
  fData.GetSample(aX,aY,aLevel,Fields);
  result:=VCCompose(VCLevel(aLevel),VCHeight(aX,aY,aLevel),Fields);
 end;
end;

function TpvScene3DPlanetVolumeStrokes.VCWayPlace(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32):TVCVector;
var P:TpvVector3D;
begin
 P:=WayPlace(aStroke,aIndex);
 result:=VCVector(Micrometers(P.x),Micrometers(P.y),Micrometers(P.z));
end;

function TpvScene3DPlanetVolumeStrokes.VCWayPieces(const aStroke:TpvScene3DPlanetVolumeStroke):TpvInt32;
begin
 result:=WayPieces(aStroke);
end;

procedure TpvScene3DPlanetVolumeStrokes.VCWayPiece(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32;out aFrom,aTo:TVCVector);
begin
 aFrom:=VCWayPlace(aStroke,aIndex);
 if (aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagStamps)<>0 then begin
  aTo:=aFrom;
 end else begin
  aTo:=VCWayPlace(aStroke,aIndex+1);
 end;
end;

function TpvScene3DPlanetVolumeStrokes.VCWayDistance(const aStroke:TpvScene3DPlanetVolumeStroke;const aPosition:TVCVector):TpvInt32;
var Index:TpvInt32;
    A,B,Offset:TVCVector;
    Nearest:TpvInt64;
begin
 Nearest:=High(TpvInt64);
 for Index:=0 to VCWayPieces(aStroke)-1 do begin
  VCWayPiece(aStroke,Index,A,B);
  Offset:=VCSub(aPosition,VCClosest(aPosition,A,B));
  Nearest:=Min(Nearest,VCDot64(Offset,Offset));
 end;
 result:=TpvVolumeArithmetic.Saturate32(TpvInt64(TpvVolumeArithmetic.ISqrt64(TpvUInt64(Nearest))));
end;

function TpvScene3DPlanetVolumeStrokes.VCFalloffWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aDistance:TpvInt32):TpvInt32;
begin
 result:=VCSmoothstep(VCRatio(fVC.Radius-aDistance,Max(fVC.Radius-fVC.Inner,1000)));
end;

procedure TpvScene3DPlanetVolumeStrokes.VCMask(const aStroke:TpvScene3DPlanetVolumeStroke;const aX,aY:TpvInt32;out aDistance,aCoverage:TpvInt32);
var Distance,Coverage:TpvDouble;
begin
 MaskAt(aStroke,aX,aY,Distance,Coverage);
 aDistance:=TpvVolumeArithmetic.Saturate32(Micrometers(Distance));
 aCoverage:=Min(Max(Micrometers(Coverage),0),1000000);
end;

procedure TpvScene3DPlanetVolumeStrokes.PrepareVC(const aStroke:TpvScene3DPlanetVolumeStroke);
const One=1 shl 30;
      // The first Q30 values at or above StableFrameTangent and StableFrameAntiparallel.
      MinimumTangent=(One+999) div 1000;
      MinimumFacing=(One+9999) div 10000;
      Diagonal=759250125; // sqrt(0.5) in Q30
var Canonical:TpvScene3DPlanetVolumeCanonicalStroke;
    LowPoint,HighPoint,Point,Up,Normal,X,Y:TVCVector;
    SinValue,CosValue,Facing:TpvInt64;
    Index,Sine,Cosine:TpvInt32;

 function PlaneAxis(const aAxis,aNormal:TVCVector):TVCVector;
 begin
  result:=VCNormalize(VCSub(aAxis,VCScale(aNormal,VCDot(aAxis,aNormal,One),One)));
 end;

 // Turn from the tangent frame onto the surface without dividing by the sine of the tilt.
 function Tilt(const aAxis:TVCVector):TVCVector;
 var Amount:TpvInt32;

  function Component(const aValue,aUp,aNormal:TpvInt32):TpvInt32;
  var Shift:TpvInt64;
  begin
   // The two large terms nearly cancel at a ceiling. Add before scaling, round once and
   // narrow only after the subtraction. Even two parallel unit components fit in the sum.
   Shift:=TpvVolumeArithmetic.DivRound((TpvInt64(aUp)+aNormal)*Amount,Facing);
   result:=TpvVolumeArithmetic.Saturate32(TpvInt64(aValue)-Shift);
  end;

 begin
  //Amount:=VCDot(aAxis,Normal,One);
  //result:=VCNormalize(VCSub(VCSub(aAxis,VCScale(Up,Amount,Facing)),VCScale(Normal,Amount,Facing)));
  if Facing>=MinimumFacing then begin
   Amount:=VCDot(aAxis,Normal,One);
   result.x:=Component(aAxis.x,Up.x,Normal.x);
   result.y:=Component(aAxis.y,Up.y,Normal.y);
   result.z:=Component(aAxis.z,Up.z,Normal.z);
  end else begin
   // Half turn about the rotated x axis.
   result:=aAxis;
  end;
  // Remove the normal component left by rounding, or by the small tilt away from the half turn.
  result:=PlaneAxis(result,Normal);
 end;

begin
 FillChar(fVC,SizeOf(TVCBrush),#0);
 Canonical:=StrokeToCanonical(aStroke);
 fVC.Position:=VCVector(TpvVolumeArithmetic.Saturate32(Canonical.Position[0]),TpvVolumeArithmetic.Saturate32(Canonical.Position[1]),TpvVolumeArithmetic.Saturate32(Canonical.Position[2]));
 fVC.Previous:=VCVector(TpvVolumeArithmetic.Saturate32(Canonical.PreviousPosition[0]),TpvVolumeArithmetic.Saturate32(Canonical.PreviousPosition[1]),TpvVolumeArithmetic.Saturate32(Canonical.PreviousPosition[2]));
 fVC.Normal:=VCVector(Canonical.Normal[0],Canonical.Normal[1],Canonical.Normal[2]);
 fVC.AxisX:=VCVector(Canonical.AxisX[0],Canonical.AxisX[1],Canonical.AxisX[2]);
 fVC.AxisY:=VCVector(Canonical.AxisY[0],Canonical.AxisY[1],Canonical.AxisY[2]);
 fVC.AxisZ:=VCVector(Canonical.AxisZ[0],Canonical.AxisZ[1],Canonical.AxisZ[2]);
 fVC.FormSize:=VCVector(TpvVolumeArithmetic.Saturate32(Canonical.FormSize[0]),TpvVolumeArithmetic.Saturate32(Canonical.FormSize[1]),TpvVolumeArithmetic.Saturate32(Canonical.FormSize[2]));
 if aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Form then begin
  fVC.FormLayout:=VCFormLayout(aStroke.Form,fVC.FormSize,Canonical.FormSteps);
 end;
 fVC.Radius:=TpvVolumeArithmetic.Saturate32(Canonical.Radius);
 fVC.Inner:=TpvVolumeArithmetic.Saturate32(Canonical.Inner);
 fVC.Value:=TpvVolumeArithmetic.Saturate32(Canonical.Value);
 fVC.Amount:=TpvVolumeArithmetic.Saturate32(Canonical.Amount);
 fVC.Start:=TpvVolumeArithmetic.Saturate32(Canonical.Start);
 fVC.Opposite:=TpvVolumeArithmetic.Saturate32(Canonical.Opposite);
 fVC.Plate:=TpvVolumeArithmetic.Saturate32(Canonical.Plate);
 fVC.ShapeSoft:=TpvVolumeArithmetic.Saturate32(Canonical.ShapeSoft);
 LowPoint:=fVC.Previous;
 HighPoint:=LowPoint;
 for Index:=1 to WayCount(aStroke)-1 do begin
  Point:=VCWayPlace(aStroke,Index);
  LowPoint:=VCVector(Min(LowPoint.x,Point.x),Min(LowPoint.y,Point.y),Min(LowPoint.z,Point.z));
  HighPoint:=VCVector(Max(HighPoint.x,Point.x),Max(HighPoint.y,Point.y),Max(HighPoint.z,Point.z));
 end;
 fVC.Center:=VCAdd(LowPoint,VCScale(VCSub(HighPoint,LowPoint),1,2));
 fVC.ShapeReach:=fVC.Radius;
 if aStroke.Shape<=0 then begin
  exit;
 end;
 fVC.ShapeReach:=VCMulDiv(fVC.Radius,14,10);
 //Up:=VCNormalize(fVC.Center);
 if VCLength(fVC.Center)=0 then begin
  Up:=VCVector(0,One,0);
 end else begin
  // Refine the length in Q30 after the first normalization from whole micrometers.
  Up:=VCNormalize(VCNormalize(fVC.Center));
 end;
 Normal:=fVC.Normal;
 if (aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Flatten) or (VCLength(Normal)=0) then begin
  Normal:=Up;
 end else begin
  Normal:=VCNormalize(Normal);
 end;
 X:=VCVector(Up.y-Up.z,Up.z-Up.x,Up.x-Up.y);
 {if VCLength(X)<1073742 then begin
  X:=VCCross(Up,VCVector(0,0,One));
 end;
 X:=VCNormalize(X);}
 if VCLength(X)>=MinimumTangent then begin
  X:=VCNormalize(X);
 end else begin
  X:=PlaneAxis(VCVector(Diagonal,-Diagonal,0),Up);
 end;
 Y:=VCNormalize(VCCross(Up,X));
 TpvVolumeArithmetic.SinCosQ30(Canonical.ShapeRotation and $3fffffff,SinValue,CosValue);
 case Canonical.ShapeRotation shr 30 of
  1:begin
   Sine:=CosValue;
   Cosine:=-SinValue;
  end;
  2:begin
   Sine:=-SinValue;
   Cosine:=-CosValue;
  end;
  3:begin
   Sine:=-CosValue;
   Cosine:=SinValue;
  end;
  else begin
   Sine:=SinValue;
   Cosine:=CosValue;
  end;
 end;
 //Facing:=TpvInt32(Min(Max(TpvInt64(One)+VCDot(Up,Normal,One),TpvInt64(10737418)),TpvInt64(High(TpvInt32))));
 Facing:=TpvInt64(One)+VCDot(Up,Normal,One);
 fVC.ShapeX:=Tilt(VCSub(VCScale(X,Cosine,One),VCScale(Y,Sine,One)));
 //fVC.ShapeY:=Tilt(VCAdd(VCScale(X,Sine,One),VCScale(Y,Cosine,One)));
 fVC.ShapeZ:=Normal;
 fVC.ShapeY:=VCNormalize(VCCross(fVC.ShapeZ,fVC.ShapeX));
end;

function TpvScene3DPlanetVolumeStrokes.VCShapeWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aPosition:TVCVector):TpvInt32;
var A,B,P,Segment,Offset:TVCVector;
    Piece,Steps,Index,u,v,Depth,Soft,Level,x0,y0,x1,y1,Weight:TpvInt32;

 function Texel(const aLevel,aX,aY:TpvInt32):TpvInt32;
 begin
  // Recover the source byte before interpolation. UNORM conversion can differ by one float ulp.
  result:=((TpvInt32(Trunc((fOnShape(aStroke.Shape,aLevel,aX,aY)*255.0)+0.5))*1000000)+127) div 255;
 end;

 function Bilinear(const aLevel:TpvInt32):TpvInt32;
 var A,B:TpvInt32;
 begin
  A:=Texel(aLevel,x0,y0);
  B:=Texel(aLevel,x0,y1);
  A:=A+VCMul(Texel(aLevel,x1,y0)-A,u);
  B:=B+VCMul(Texel(aLevel,x1,y1)-B,u);
  result:=A+VCMul(B-A,v);
 end;

begin
 result:=0;
 if (not assigned(fOnShape)) or (fVC.Radius<=0) then begin
  exit;
 end;
 Soft:=Min(Max(fVC.ShapeSoft,0),1000000)*(ShapeLevels-1);
 Level:=Soft div 1000000;
 Soft:=Soft mod 1000000;
 for Piece:=0 to VCWayPieces(aStroke)-1 do begin
  VCWayPiece(aStroke,Piece,A,B);
  Segment:=VCSub(B,A);
  Steps:=Max(0,TpvInt32(((TpvInt64(VCLength(Segment))*1600)+(TpvInt64(99)*fVC.Radius)-1) div (TpvInt64(100)*fVC.Radius)));
  for Index:=0 to Steps do begin
   if Steps>0 then begin
    P:=VCAdd(A,VCScale(Segment,Index,Steps));
   end else begin
    P:=B;
   end;
   Offset:=VCSub(aPosition,P);
   u:=VCRatio(VCDot(Offset,fVC.ShapeX,1 shl 30),fVC.Radius);
   v:=VCRatio(VCDot(Offset,fVC.ShapeY,1 shl 30),fVC.Radius);
   Depth:=abs(VCRatio(VCDot(Offset,fVC.ShapeZ,1 shl 30),fVC.Radius));
   if (abs(u)<1000000) and (abs(v)<1000000) and (Depth<1200000) then begin
    u:=Max(((u+1000000)*(ShapeSize div 2))-500000,0);
    v:=Max(((v+1000000)*(ShapeSize div 2))-500000,0);
    x0:=Min(u div 1000000,ShapeSize-1);
    y0:=Min(v div 1000000,ShapeSize-1);
    x1:=Min(x0+1,ShapeSize-1);
    y1:=Min(y0+1,ShapeSize-1);
    u:=u mod 1000000;
    v:=v mod 1000000;
    Weight:=Bilinear(Level);
    Weight:=Weight+VCMul(Bilinear(Min(Level+1,ShapeLevels-1))-Weight,Soft);
    result:=Max(result,VCMul(Weight,VCSmoothstep(VCRatio(1200000-Depth,400000))));
   end;
  end;
 end;
end;
