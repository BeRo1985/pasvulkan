// The volume samples the mask at known columns. Work in half columns to preserve the inset of the
// last row and column, then in Q11 within a texel. The weights on both volume grids are exact.
procedure TpvScene3DPlanet.GetVolumeMask(const aColumnX,aColumnY,aResolution:TpvInt32;const aRadius:TpvFloat;
                                         const aMaskBits:TpvUInt32;out aDistance,aCoverage:TpvDouble);
const One=2048;
      Area=One*One;
      SphereSideQ29=1903157831; // sqrt(4*pi) times 2^29, rounded
var ColumnX,ColumnY,BaseX,BaseY,FractionX,FractionY,WrappedX,WrappedY,Corner,Layer,Shift:TpvInt32;
    Words:array[0..3] of TpvUInt32;
    Values:array[0..3] of TpvInt32;
    Lower,Upper,Best,Radius:TpvInt32;
    Product:TpvVolumeUInt128;
    Distance,Coverage:TpvInt64;

 procedure Coordinate(const aColumn:TpvInt32;out aBase,aFraction:TpvInt32);
 var Numerator,Denominator:TpvInt32;
 begin
  // Add a whole texel before division so that even the coordinate -0.5 has a positive remainder.
  Numerator:=((((aColumn*2)-Ord(aColumn=(aResolution-1)))*fMaskMapResolution)+aResolution);
  Denominator:=aResolution*2;
  aBase:=(Numerator div Denominator)-1;
  aFraction:=((Numerator mod Denominator)*One) div Denominator;
 end;

begin
 aDistance:=-2147483647*Double(0.000001);
 aCoverage:=0.0;
 if ((aMaskBits and MaskMapAllLayers)=0) or (fMaskMapResolution<=0) or (aResolution<=0) then begin
  exit;
 end;
 TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,aResolution,ColumnX,ColumnY);
 Coordinate(ColumnX,BaseX,FractionX);
 Coordinate(ColumnY,BaseY,FractionY);
 fMaskMapDataLock.Acquire;
 try
  if length(fMaskMapData)<>(fMaskMapResolution*fMaskMapResolution) then begin
   exit;
  end;
  for Corner:=0 to 3 do begin
   WrapOctahedralTexelCoordinatesEx(BaseX+(Corner and 1),BaseY+(Corner shr 1),
                                    fMaskMapResolution,fMaskMapResolution,WrappedX,WrappedY);
   Words[Corner]:=fMaskMapData[(WrappedY*fMaskMapResolution)+WrappedX];
  end;
 finally
  fMaskMapDataLock.Release;
 end;
 // Both outputs increase with the interpolated distance. Take the maximum after interpolation,
 // never the maximum of the layers at each corner. Keep both factors of One until the end.
 Best:=-MaskMapDistanceBias*Area;
 for Layer:=0 to CountMaskMapLayers-1 do begin
  if (aMaskBits and (TpvUInt32(1) shl Layer))<>0 then begin
   Shift:=Layer shl 3;
   for Corner:=0 to 3 do begin
    Values[Corner]:=TpvInt32((Words[Corner] shr Shift) and $ff)-MaskMapDistanceBias;
   end;
   Lower:=(Values[0]*(One-FractionX))+(Values[1]*FractionX);
   Upper:=(Values[2]*(One-FractionX))+(Values[3]*FractionX);
   Best:=Max(Best,(Lower*(One-FractionY))+(Upper*FractionY));
  end;
 end;
 // Eight distance units across the edge. Include the half-width before rounding to millionths.
 Coverage:=TpvVolumeArithmetic.DivRound(TpvInt64(Min(Max(Best+(4*Area),0),8*Area))*125000,Area);
 // One distance unit is 1/32 of a texel. The mask size is a power of two, so the 22+29+5
 // fractional bits and the map resolution can all be divided out with one rounded shift.
 Radius:=TpvVolumeArithmetic.Saturate32(TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aRadius));
 Product:=TpvVolumeArithmetic.U128Mul64(Abs(Best),TpvUInt64(Abs(Radius))*SphereSideQ29);
 Shift:=55+TpvVolumeArithmetic.U128BitLength(TpvVolumeArithmetic.U128(0,fMaskMapResolution));
 Distance:=TpvInt64(TpvVolumeArithmetic.U128ShiftRight(Product,Shift).Lo)+TpvVolumeArithmetic.U128Bit(Product,Shift-1);
 if (Best<0)<>(Radius<0) then begin
  Distance:=-Distance;
 end;
 aDistance:=Distance*Double(0.000001);
 aCoverage:=Coverage*Double(0.000001);
end;
