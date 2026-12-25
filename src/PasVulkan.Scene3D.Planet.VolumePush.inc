// The weighted quadratic fit for Push. Keep the order of the operations in planet_volume_push.glsl.
// Distances and the right hand side are in micrometers. The three groups of basis functions are the
// linear terms G, the half squares S and the mixed products M, as in FitGradient.
function TpvScene3DPlanetVolumeStrokes.VCPushDistance(const aX,aY,aLevel,aValue,aLimit:TpvInt32;out aDistance:TpvInt32):Boolean;
type TArithmetic=TpvVolumeArithmetic;
     TNumber=TpvVolumeMantissa;
     TWide=TpvVolumeUInt128;
var Offsets:array[0..74] of TVCVector;
    Squares:array[0..74] of TpvInt64;
    Origin,Direction,Delta:TVCVector;
    Radii:array[0..2] of TpvInt32;
    Hn,Hd,SMin,Square,Maximum,Scale,Weight,Weighted,Component,Bound:TpvInt64;
    Basis:array[0..9] of TpvInt64;
    Accumulators:array[0..62] of TWide;
    Matrix:array[0..62] of TNumber;
    Adjugate:array[0..2,0..2] of TNumber;
    ByBlock,Gradient:array[0..2] of TNumber;
    Threshold,K,Determinant,Factor,Sum,Term,Magnitude,LevelHeight:TNumber;
    Product,Total,Numerator,Divisor,Quotient,Remainder:TWide;
    Index,Row,Column,Item,Axis,Layer,Power,Pivot,Stage,R1,R2,C1,C2,Exponent,CommonExponent:TpvInt32;
    Negative,HaveNeighbor:Boolean;

 // Each row holds the entire diagonal block, the blocks to its right and the right hand side.
 // The three row strides are 10, 7 and 4. Both halves of a diagonal block are needed after rounding.
 function MatrixIndex(const aRow,aColumn:TpvInt32):TpvInt32;
 begin
  if aRow<3 then begin
   result:=(aRow*10)+aColumn;
  end else if aRow<6 then begin
   result:=(aRow*7)+6+aColumn;
  end else begin
   result:=(aRow*4)+21+aColumn;
  end;
 end;

begin
 result:=false;
 aDistance:=0;
 Hn:=fData.SpanMicrometers;
 Hd:=fData.CountLevels-1;
 if (Hn<=0) or (Hd<=0) or (Hd>65536) then begin
  exit;
 end;
 // Factor VCPosition into 25 directions and three radii. Its final scaling rounds separately
 // at every level, including the origin at (2,2,1) of the stencil.
 for Layer:=0 to 2 do begin
  Radii[Layer]:=VCLevel(aLevel+Layer-1);
 end;
 for Index:=0 to 24 do begin
  Direction:=VCDirection(aX+(Index mod 5)-2,aY+(Index div 5)-2);
  for Layer:=0 to 2 do begin
   Offsets[Index+(Layer*25)]:=VCScale(Direction,Radii[Layer],1 shl 30);
  end;
 end;
 Origin:=Offsets[37];
 HaveNeighbor:=false;
 SMin:=0;
 Maximum:=0;
 // Test aliases before quantizing the offsets, including at a pole or across a fold.
 for Index:=0 to 74 do begin
  Delta:=VCSub(Offsets[Index],Origin);
  Square:=(TpvInt64(Delta.x)*Delta.x)+(TpvInt64(Delta.y)*Delta.y)+(TpvInt64(Delta.z)*Delta.z);
  if TArithmetic.NeighborIsAlias(Square,Hn,Hd) then begin
   Squares[Index]:=0;
   continue;
  end;
  Squares[Index]:=Square;
  Offsets[Index]:=Delta;
  if (not HaveNeighbor) or (Square<SMin) then begin
   SMin:=Square;
  end;
  HaveNeighbor:=true;
  Maximum:=Max(Maximum,TpvInt64(Max(Abs(Delta.x),Max(Abs(Delta.y),Abs(Delta.z)))));
 end;
 if not HaveNeighbor then begin
  exit;
 end;
 // One exponent for the whole fit, the least e with max(|delta|)/h < 2^e.
 Maximum:=Maximum*Hd;
 Scale:=Hn;
 Power:=0;
 while Maximum>=Scale do begin
  Scale:=Scale*2;
  inc(Power);
 end;
 while (Maximum*2)<Scale do begin
  Maximum:=Maximum*2;
  Hd:=Hd*2;
  dec(Power);
 end;
 // Divide once for all components. For d=abs(delta)<2^31, multiplying d by floor(Hd*2^62/Scale)
 // gives a product below 2^62. After division by 2^32 the error is less than half a unit from
 // below. Truncating therefore leaves a remainder in [0,1.5*Scale), so a single half-step test
 // yields exactly round(d*Hd*2^30/Scale).
 Numerator:=TArithmetic.U128ShiftLeft(TArithmetic.U128(0,Hd),62);
 TArithmetic.U128DivMod(Numerator,TArithmetic.U128(0,Scale),Quotient,Remainder);
 FillChar(Accumulators,SizeOf(Accumulators),#0);
 for Index:=0 to 74 do begin
  if Squares[Index]=0 then begin
   continue;
  end;
  Weight:=TArithmetic.NormalizedWeight(SMin,Squares[Index]);
  if Weight=0 then begin
   continue;
  end;
  Delta:=Offsets[Index];
  Basis[0]:=Delta.x;
  Basis[1]:=Delta.y;
  Basis[2]:=Delta.z;
  for Axis:=0 to 2 do begin
   Component:=(TpvUInt64(Abs(Basis[Axis]))*Quotient.Lo) shr 32;
   Numerator:=TArithmetic.U128ShiftLeft(TArithmetic.U128(0,Abs(Basis[Axis])*Hd),30);
   Remainder:=TArithmetic.U128Sub(Numerator,TArithmetic.U128Mul64(Component,Scale));
   if (Remainder.Lo*2)>=TpvUInt64(Scale) then begin
    inc(Component);
   end;
   if Basis[Axis]<0 then begin
    Component:=-Component;
   end;
   Basis[Axis]:=Component;
  end;
  for Axis:=0 to 2 do begin
   Basis[3+Axis]:=TArithmetic.ShiftRightRound(Basis[Axis]*Basis[Axis],31);
   Basis[6+Axis]:=TArithmetic.ShiftRightRound(Basis[Axis]*Basis[(Axis+1) mod 3],30);
  end;
  Basis[9]:=TpvInt64(VCValue(aX+(Index mod 5)-2,aY+((Index div 5) mod 5)-2,aLevel+(Index div 25)-1))-aValue;
  // No per-neighbor rounding of the 90 fractional bits (60 on the right). Each signed sum of
  // at most 74 products takes fewer than 100 bits. U128Add/Sub carry the two's complement sign.
  for Row:=0 to 8 do begin
   Weighted:=Weight*Basis[Row];
   for Column:=Row to 9 do begin
    Item:=MatrixIndex(Row,Column);
    Product:=TArithmetic.U128Mul64(Abs(Weighted),Abs(Basis[Column]));
    if (Weighted<0)<>(Basis[Column]<0) then begin
     Accumulators[Item]:=TArithmetic.U128Sub(Accumulators[Item],Product);
    end else begin
     Accumulators[Item]:=TArithmetic.U128Add(Accumulators[Item],Product);
    end;
   end;
  end;
 end;
 Hd:=fData.CountLevels-1;
 for Row:=0 to 8 do begin
  for Column:=Row to 9 do begin
   Item:=MatrixIndex(Row,Column);
   Total:=Accumulators[Item];
   Negative:=(Total.Hi shr 63)<>0;
   if Negative then begin
    Total:=TArithmetic.U128Sub(TArithmetic.U128(0,0),Total);
   end;
   if Column=9 then begin
    Exponent:=-60;
   end else begin
    Exponent:=-90;
   end;
   Matrix[Item]:=TArithmetic.MantissaFromU128(Total,Negative,Exponent);
   // Before elimination both triangles are identical, including the rounding.
   if (Column>Row) and ((Column div 3)=(Row div 3)) then begin
    Matrix[MatrixIndex(Column,Row)]:=Matrix[Item];
   end;
  end;
 end;
 // The rank threshold is 10^-12 times the cube of the weight factor k=(Smin/h^2)^2.
 K:=TArithmetic.MantissaDiv(TArithmetic.MantissaFromU128(TArithmetic.U128Mul64(SMin,Hd*Hd),false,0),
                            TArithmetic.MantissaFromU128(TArithmetic.U128Mul64(Hn,Hn),false,0));
 K:=TArithmetic.MantissaMul(K,K);
 Threshold.M:=$232f33025bd42233;
 Threshold.E:=-101;
 Threshold:=TArithmetic.MantissaMul(Threshold,TArithmetic.MantissaMul(TArithmetic.MantissaMul(K,K),K));
 // Eliminate M, then S, then solve for G. Every dot product proceeds from component 0 to 2.
 for Stage:=2 downto 0 do begin
  Pivot:=Stage*3;
  for Row:=0 to 2 do begin
   C1:=Pivot+((Row+1) mod 3);
   C2:=Pivot+((Row+2) mod 3);
   for Column:=0 to 2 do begin
    R1:=Pivot+((Column+1) mod 3);
    R2:=Pivot+((Column+2) mod 3);
    Adjugate[Row,Column]:=TArithmetic.MantissaSub(TArithmetic.MantissaMul(Matrix[MatrixIndex(R1,C1)],Matrix[MatrixIndex(R2,C2)]),
                                                TArithmetic.MantissaMul(Matrix[MatrixIndex(R1,C2)],Matrix[MatrixIndex(R2,C1)]));
   end;
  end;
  Determinant:=TArithmetic.MantissaZero;
  for Axis:=0 to 2 do begin
   Term:=TArithmetic.MantissaMul(Matrix[MatrixIndex(Pivot,Pivot+Axis)],Adjugate[Axis,0]);
   Determinant:=TArithmetic.MantissaAdd(Determinant,Term);
  end;
  Factor:=Threshold;
  if Pivot=0 then begin
   dec(Factor.E,6*Power);
  end else begin
   dec(Factor.E,12*Power);
  end;
  if TArithmetic.MantissaCompare(Determinant,Factor)<0 then begin
   exit;
  end;
  Factor:=TArithmetic.MantissaDiv(TArithmetic.MantissaFromInt64(1,0),Determinant);
  for Row:=0 to 2 do begin
   for Column:=0 to 2 do begin
    Adjugate[Row,Column]:=TArithmetic.MantissaMul(Adjugate[Row,Column],Factor);
   end;
  end;
  if Pivot>0 then begin
   for Row:=0 to Pivot-1 do begin
    for Column:=0 to 2 do begin
     Sum:=TArithmetic.MantissaZero;
     for Axis:=0 to 2 do begin
      Term:=TArithmetic.MantissaMul(Matrix[MatrixIndex(Row,Pivot+Axis)],Adjugate[Axis,Column]);
      Sum:=TArithmetic.MantissaAdd(Sum,Term);
     end;
     ByBlock[Column]:=Sum;
    end;
    for Column:=(Row div 3)*3 to Pivot do begin
     Sum:=TArithmetic.MantissaZero;
     for Axis:=0 to 2 do begin
      if Column=Pivot then begin
       Term:=Matrix[MatrixIndex(Pivot+Axis,9)];
      end else begin
       Term:=Matrix[MatrixIndex(Column,Pivot+Axis)];
      end;
      Sum:=TArithmetic.MantissaAdd(Sum,TArithmetic.MantissaMul(ByBlock[Axis],Term));
     end;
     if Column=Pivot then begin
      Item:=MatrixIndex(Row,9);
     end else begin
      Item:=MatrixIndex(Row,Column);
     end;
     Matrix[Item]:=TArithmetic.MantissaSub(Matrix[Item],Sum);
    end;
   end;
  end;
 end;
 // The solved coefficients in micrometers have 30 fractional bits. A coefficient with a larger
 // exponent already lies on that grid, however large the integral part.
 CommonExponent:=-1024;
 for Row:=0 to 2 do begin
  Sum:=TArithmetic.MantissaZero;
  for Axis:=0 to 2 do begin
   Term:=TArithmetic.MantissaMul(Adjugate[Row,Axis],Matrix[MatrixIndex(Axis,9)]);
   Sum:=TArithmetic.MantissaAdd(Sum,Term);
  end;
  if Sum.E<-30 then begin
   Sum:=TArithmetic.MantissaFromInt64(TArithmetic.ShiftRightRound(Sum.M,-30-Sum.E),-30);
  end;
  Gradient[Row]:=Sum;
  if Sum.M<>0 then begin
   CommonExponent:=Max(CommonExponent,Sum.E);
  end;
 end;
 if CommonExponent=-1024 then begin
  exit;
 end;
 Total:=TArithmetic.U128(0,0);
 for Axis:=0 to 2 do begin
  Component:=TArithmetic.ShiftRightRound(Gradient[Axis].M,CommonExponent-Gradient[Axis].E);
  Total:=TArithmetic.U128Add(Total,TArithmetic.U128Mul64(Abs(Component),Abs(Component)));
 end;
 // The norm has exponent CommonExponent. Undo the common scaling and divide by the exact level
 // spacing once. The threshold is 10^-6 in the same 62-bit representation.
 Magnitude:=TArithmetic.MantissaFromInt64(TArithmetic.ISqrt128(Total),CommonExponent-Power);
 LevelHeight:=TArithmetic.MantissaDiv(TArithmetic.MantissaFromInt64(Hn,0),TArithmetic.MantissaFromInt64(Hd,0));
 Magnitude:=TArithmetic.MantissaDiv(Magnitude,LevelHeight);
 Threshold.M:=$218def416bdb1a6d;
 Threshold.E:=-81;
 if TArithmetic.MantissaCompare(Magnitude,Threshold)<0 then begin
  exit;
 end;
 // The threshold bounds the numerator shift by 81. Round the distance once, directly to micrometers.
 if Magnitude.E<=0 then begin
  Numerator:=TArithmetic.U128ShiftLeft(TArithmetic.U128(0,Abs(TpvInt64(aValue))),-Magnitude.E);
  Divisor:=TArithmetic.U128(0,Magnitude.M);
  TArithmetic.U128DivMod(Numerator,Divisor,Quotient,Remainder);
  if TArithmetic.U128Compare(Remainder,TArithmetic.U128Sub(Divisor,Remainder))>=0 then begin
   inc(Quotient.Lo);
  end;
  Bound:=TArithmetic.DivRound(TpvInt64(aLimit)*999,1000);
  aDistance:=Min(TpvInt64(Quotient.Lo),Bound);
  if aValue<0 then begin
   aDistance:=-aDistance;
  end;
 end;
 result:=true;
end;
