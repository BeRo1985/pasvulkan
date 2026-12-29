(******************************************************************************
 *                                 PasVulkan                                  *
 ******************************************************************************
 *                       Version see PasVulkan.Framework.pas                  *
 ******************************************************************************
 *                                zlib license                                *
 *============================================================================*
 *                                                                            *
 * Copyright (C) 2016-2026, Benjamin Rosseaux (benjamin@rosseaux.de)          *
 *                                                                            *
 * This software is provided 'as-is', without any express or implied          *
 * warranty. In no event will the authors be held liable for any damages      *
 * arising from the use of this software.                                     *
 *                                                                            *
 * Permission is granted to anyone to use this software for any purpose,      *
 * including commercial applications, and to alter it and redistribute it     *
 * freely, subject to the following restrictions:                             *
 *                                                                            *
 * 1. The origin of this software must not be misrepresented; you must not    *
 *    claim that you wrote the original software. If you use this software    *
 *    in a product, an acknowledgement in the product documentation would be  *
 *    appreciated but is not required.                                        *
 * 2. Altered source versions must be plainly marked as such, and must not be *
 *    misrepresented as being the original software.                          *
 * 3. This notice may not be removed or altered from any source distribution. *
 *                                                                            *
 ******************************************************************************
 *                  General guidelines for code contributors                  *
 *============================================================================*
 *                                                                            *
 * 1. Make sure you are legally allowed to make a contribution under the zlib *
 *    license.                                                                *
 * 2. The zlib license header goes at the top of each source file, with       *
 *    appropriate copyright notice.                                           *
 * 3. This PasVulkan wrapper may be used only with the PasVulkan-own Vulkan   *
 *    Pascal header.                                                          *
 * 4. After a pull request, check the status of your pull request on          *
      http://github.com/BeRo1985/pasvulkan                                    *
 * 5. Write code which's compatible with Delphi >= 2009 and FreePascal >=     *
 *    3.1.1                                                                   *
 * 6. Don't use Delphi-only, FreePascal-only or Lazarus-only libraries/units, *
 *    but if needed, make it out-ifdef-able.                                  *
 * 7. No use of third-party libraries/units as possible, but if needed, make  *
 *    it out-ifdef-able.                                                      *
 * 8. Try to use const when possible.                                         *
 * 9. Make sure to comment out writeln, used while debugging.                 *
 * 10. Make sure the code compiles on 32-bit and 64-bit platforms (x86-32,    *
 *     x86-64, ARM, ARM64, etc.).                                             *
 * 11. Make sure the code runs on all platforms with Vulkan support           *
 *                                                                            *
 ******************************************************************************)
unit PasVulkan.Scene3D.Planet.VolumeArithmetic;
{$i PasVulkan.inc}
// (words of 128 bits are added and subtracted modulo 2^64 each, by intent)
{$overflowchecks off}
{$rangechecks off}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The integer arithmetic of the volume every machine computes alike (the contract VC1): lengths in micrometers, the
// rounding of divisions and shifts half away from zero through sign and magnitude, unsigned 128 bit values, the long
// division with the bit of the numerator flowing in at each step (never needing a 129th bit), the quotient as Q30, the
// mantissa of 62 significant bits with an exponent (products rounded once, divisions by a variable shift with exactly
// one rounding), floor square roots of 64 and 128 bits, the rule of the smallest magnitude of a composed value and the
// encoding of a sample in steps of 250 micrometers. Each function here is the reference the shaders compute in both
// of their variants (native 64 bit integers, or two 32 bit words), step by step in the same order.

interface

uses SysUtils,
     PasVulkan.Types;

type // An unsigned value of 128 bits
     TpvVolumeUInt128=record
      Lo:TpvUInt64;
      Hi:TpvUInt64;
     end;

     // A value M*2^E with |M| < 2^62 and, unless zero, the leading one of |M| at bit 61 (zero is M=0, E=0)
     TpvVolumeMantissa=record
      M:TpvInt64;
      E:TpvInt32;
     end;

     // A record of the check of this arithmetic against the shaders (planet_volume_vc1_check.comp): an operation and its
     // operands, as the shader reads them (a value of 64 bits as two words, the lower one first)
     TpvVolumeArithmeticCheckRecord=packed record
      Operation:TpvUInt32;
      Parameter0:TpvInt32;
      Parameter1:TpvInt32;
      Unused0:TpvUInt32;
      A:TpvUInt64;
      B:TpvUInt64;
      C:TpvUInt64;
      D:TpvUInt64;
     end;
     PpvVolumeArithmeticCheckRecord=^TpvVolumeArithmeticCheckRecord;

     TpvVolumeArithmeticCheckRecords=array of TpvVolumeArithmeticCheckRecord;

     // The eight words of results of a record, as the shader writes them
     TpvVolumeArithmeticCheckResult=array[0..7] of TpvUInt32;
     PpvVolumeArithmeticCheckResult=^TpvVolumeArithmeticCheckResult;

     TpvVolumeArithmeticCheckResults=array of TpvVolumeArithmeticCheckResult;

     { TpvVolumeArithmetic }

     TpvVolumeArithmetic=class
      public
       // A sample step in micrometers, the smallest magnitude of a composed value, the value of a field never written
       const SampleStep=250;
             ZeroRuleMicrometers=10;
             SampleNever=-32768;
             SampleMinimum=-32767;
             SampleMaximum=32767;
       // Saturation of the inputs: never the smallest signed value
       class function Saturate32(const aValue:TpvInt64):TpvInt32; static;
       class function Saturate64(const aValue:TpvInt64):TpvInt64; static;
       // aValue/aDivisor rounded half away from zero (aDivisor>0); a zero divisor gives zero
       class function DivRound(const aValue,aDivisor:TpvInt64):TpvInt64; static;
       // aValue*2^-aShift rounded half away from zero, through sign and magnitude (aShift 0..63; 64 and more give 0)
       class function ShiftRightRound(const aValue:TpvInt64;const aShift:TpvInt32):TpvInt64; static;
       // 128 bits
       class function U128(const aHi,aLo:TpvUInt64):TpvVolumeUInt128; static;
       class function U128Compare(const aA,aB:TpvVolumeUInt128):TpvInt32; static;
       class function U128Add(const aA,aB:TpvVolumeUInt128):TpvVolumeUInt128; static;
       class function U128Sub(const aA,aB:TpvVolumeUInt128):TpvVolumeUInt128; static;
       class function U128Mul64(const aA,aB:TpvUInt64):TpvVolumeUInt128; static;
       class function U128ShiftLeft(const aA:TpvVolumeUInt128;const aShift:TpvInt32):TpvVolumeUInt128; static;
       class function U128ShiftRight(const aA:TpvVolumeUInt128;const aShift:TpvInt32):TpvVolumeUInt128; static;
       class function U128Bit(const aA:TpvVolumeUInt128;const aBit:TpvInt32):TpvUInt32; static;
       class function U128IsZero(const aA:TpvVolumeUInt128):Boolean; static;
       class function U128BitLength(const aA:TpvVolumeUInt128):TpvInt32; static;
       // The long division of aNumerator by aDivisor (aDivisor<>0) over the bits of the numerator from the top, each step
       // with the bit b flowing in: D=(N-r)-b; r>=D gives a one and r:=r-D, else a zero and r:=r+r+b (r<N always, so
       // no step needs a 129th bit); the quotient and the remainder
       class procedure U128DivMod(const aNumerator,aDivisor:TpvVolumeUInt128;out aQuotient,aRemainder:TpvVolumeUInt128); static;
       // aRemainder/aDivisor for 0<=aRemainder<aDivisor as aBits more bits (the fraction bits, b=0 at each step), rounded
       // half up by the same test r>=N-r at the end
       class function U128FractionBits(const aRemainder,aDivisor:TpvVolumeUInt128;const aBits:TpvInt32):TpvUInt64; static;
       // The parameter of a capsule: Z/N clamped to [0,1] as Q30 (N=0 or Z<=0 gives 0, Z>=N gives 2^30)
       class function ClampedQ30(const aZ,aN:TpvInt64):TpvInt64; static;
       // Mantissas
       class function MantissaZero:TpvVolumeMantissa; static;
       class function MantissaFromInt64(const aValue:TpvInt64;const aExponent:TpvInt32):TpvVolumeMantissa; static;
       class function MantissaFromU128(const aValue:TpvVolumeUInt128;const aNegative:Boolean;const aExponent:TpvInt32):TpvVolumeMantissa; static;
       class function MantissaMul(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa; static;
       class function MantissaAdd(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa; static;
       class function MantissaNegate(const aA:TpvVolumeMantissa):TpvVolumeMantissa; static;
       class function MantissaSub(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa; static;
       class function MantissaDiv(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa; static;
       class function MantissaCompare(const aA,aB:TpvVolumeMantissa):TpvInt32; static;
       class function MantissaToDouble(const aA:TpvVolumeMantissa):TpvDouble; static;
       // Floor square roots, bit by bit (the same on every machine)
       class function ISqrt64(const aValue:TpvUInt64):TpvUInt64; static;
       class function ISqrt128(const aValue:TpvVolumeUInt128):TpvUInt64; static;
       // The rule of the smallest magnitude: a composed value of less than 10 um in magnitude is always +10 um
       class function ZeroRule(const aMicrometers:TpvInt64):TpvInt64; static;
       // A value in micrometers as a stored sample: divided by 250 with the rounding above, saturated to +-32767
       class function EncodeSample(const aMicrometers:TpvInt64):TpvInt16; static;
       // The alias test of a neighbor of the fit: 100*S < H^2 with H as Hn/Hd (Hd<=2^16), in 128 bits
       class function NeighborIsAlias(const aSquare:TpvInt64;const aHn,aHd:TpvInt64):Boolean; static;
       // The normalized weight of a neighbor of the fit: q=Smin/Si as Q30 (rounded half up), then round(q*q*2^-30)
       class function NormalizedWeight(const aSMin,aSi:TpvInt64):TpvInt64; static;
       // Sine and cosine of an angle in [0, a quarter turn] (a quarter turn is 2^30) as Q30: the angle mirrored into
       // the first eighth, there fixed Taylor polynomials in Q30 (Horner, each step rounded), mirrored back
       class procedure SinCosQ30(const aTurn:TpvInt64;out aSin,aCos:TpvInt64); static;
       // The direction of a column as Q30: the unsigned octahedral equal-area mapping of the volume, the last column and
       // row half a column inwards, normalized by the floor square root and a rounded division
       class procedure ColumnDirectionQ30(const aColumnX,aColumnY,aResolution:TpvInt64;out aX,aY,aZ:TpvInt64); static;
       // The radius of a level in micrometers: aBottom+round(aLevel*aSpan/aIntervals)
       class function LevelRadiusMicrometers(const aLevel,aBottom,aSpan,aIntervals:TpvInt64):TpvInt64; static;
       // A component of a direction in Q30 times a length in micrometers, rounded: micrometers
       class function ScaleQ30(const aDirection,aMicrometers:TpvInt64):TpvInt64; static;
       // The squared distance (square micrometers) of a point from a segment (all in micrometers), through the point of
       // the segment at the parameter ClampedQ30 of the projection, each component rounded
       class function SegmentDistanceSquared(const aPX,aPY,aPZ,aAX,aAY,aAZ,aBX,aBY,aBZ:TpvInt64):TpvInt64; static;
      public
       // The operations of the check against the shaders (the numbers planet_volume_vc1_check.comp switches on)
       const CheckDivRound=0;
             CheckShiftRightRound=1;
             CheckU128DivMod=2;
             CheckU128FractionBits=3;
             CheckClampedQ30=4;
             CheckMantissaMul=5;
             CheckMantissaAdd=6;
             CheckMantissaDiv=7;
             CheckMantissaFromU128=8;
             CheckISqrt64=9;
             CheckISqrt128=10;
             CheckZeroRuleEncode=11;
             CheckNeighborIsAlias=12;
             CheckNormalizedWeight=13;
             CheckU128Mul64=14;
             CheckMantissaCompare=15;
             CheckSaturate=16;
             CheckMantissaSub=17;
             CheckSinCos=18;
             CheckColumnDirection=19;
             CheckSegmentDistance=20;
             CheckLevelRadius=21;
             CountCheckOperations=22;
       // The results of a record as the shader computes them, here by the functions above
       class procedure EvaluateCheckRecord(const aRecord:TpvVolumeArithmeticCheckRecord;out aResult:TpvVolumeArithmeticCheckResult); static;
       // Records of every operation: the edge values of each (the shifts by 0, 31, 32, 33, 63 and 64, the smallest signed
       // value, carries, divisors near 2^64, 2^127 and 2^128-1, ties of the rounding, the values of the rule of the
       // smallest magnitude, saturations) and aCountRandom random ones each from aSeed, the same for the same seed
       class function BuildCheckRecords(const aSeed:TpvUInt64;const aCountRandom:TpvSizeInt):TpvVolumeArithmeticCheckRecords; static;
     end;

implementation

class function TpvVolumeArithmetic.Saturate32(const aValue:TpvInt64):TpvInt32;
begin
 if aValue>2147483647 then begin
  result:=2147483647;
 end else if aValue<-2147483647 then begin
  result:=-2147483647;
 end else begin
  result:=aValue;
 end;
end;

class function TpvVolumeArithmetic.Saturate64(const aValue:TpvInt64):TpvInt64;
begin
 if aValue<-TpvInt64($7fffffffffffffff) then begin
  result:=-TpvInt64($7fffffffffffffff);
 end else begin
  result:=aValue;
 end;
end;

class function TpvVolumeArithmetic.DivRound(const aValue,aDivisor:TpvInt64):TpvInt64;
var Magnitude,Quotient,Remainder:TpvUInt64;
begin
 if aDivisor<=0 then begin
  result:=0;
  exit;
 end;
 if aValue<0 then begin
  Magnitude:=TpvUInt64(-Saturate64(aValue));
 end else begin
  Magnitude:=TpvUInt64(aValue);
 end;
 Quotient:=Magnitude div TpvUInt64(aDivisor);
 Remainder:=Magnitude-(Quotient*TpvUInt64(aDivisor));
 if Remainder>=(TpvUInt64(aDivisor)-Remainder) then begin
  inc(Quotient);
 end;
 if aValue<0 then begin
  result:=-TpvInt64(Quotient);
 end else begin
  result:=TpvInt64(Quotient);
 end;
end;

class function TpvVolumeArithmetic.ShiftRightRound(const aValue:TpvInt64;const aShift:TpvInt32):TpvInt64;
var Magnitude,Quotient,Remainder,Half:TpvUInt64;
begin
 if aShift<=0 then begin
  result:=aValue;
  exit;
 end;
 if aValue<0 then begin
  Magnitude:=TpvUInt64(-Saturate64(aValue));
 end else begin
  Magnitude:=TpvUInt64(aValue);
 end;
 if aShift>=64 then begin
  result:=0;
  exit;
 end;
 Quotient:=Magnitude shr aShift;
 Remainder:=Magnitude-(Quotient shl aShift);
 Half:=TpvUInt64(1) shl (aShift-1);
 if Remainder>=Half then begin
  inc(Quotient);
 end;
 if aValue<0 then begin
  result:=-TpvInt64(Quotient);
 end else begin
  result:=TpvInt64(Quotient);
 end;
end;

class function TpvVolumeArithmetic.U128(const aHi,aLo:TpvUInt64):TpvVolumeUInt128;
begin
 result.Hi:=aHi;
 result.Lo:=aLo;
end;

class function TpvVolumeArithmetic.U128Compare(const aA,aB:TpvVolumeUInt128):TpvInt32;
begin
 if aA.Hi<aB.Hi then begin
  result:=-1;
 end else if aA.Hi>aB.Hi then begin
  result:=1;
 end else if aA.Lo<aB.Lo then begin
  result:=-1;
 end else if aA.Lo>aB.Lo then begin
  result:=1;
 end else begin
  result:=0;
 end;
end;

class function TpvVolumeArithmetic.U128Add(const aA,aB:TpvVolumeUInt128):TpvVolumeUInt128;
begin
 result.Lo:=aA.Lo+aB.Lo;
 result.Hi:=aA.Hi+aB.Hi;
 if result.Lo<aA.Lo then begin
  inc(result.Hi);
 end;
end;

class function TpvVolumeArithmetic.U128Sub(const aA,aB:TpvVolumeUInt128):TpvVolumeUInt128;
begin
 result.Lo:=aA.Lo-aB.Lo;
 result.Hi:=aA.Hi-aB.Hi;
 if aA.Lo<aB.Lo then begin
  dec(result.Hi);
 end;
end;

// 64x64 to 128 bits from four products of 32 bits (as the variant of two 32 bit words computes it)
class function TpvVolumeArithmetic.U128Mul64(const aA,aB:TpvUInt64):TpvVolumeUInt128;
var A0,A1,B0,B1,P00,P01,P10,P11,Middle:TpvUInt64;
begin
 A0:=aA and TpvUInt64($ffffffff);
 A1:=aA shr 32;
 B0:=aB and TpvUInt64($ffffffff);
 B1:=aB shr 32;
 P00:=A0*B0;
 P01:=A0*B1;
 P10:=A1*B0;
 P11:=A1*B1;
 Middle:=(P00 shr 32)+(P01 and TpvUInt64($ffffffff))+(P10 and TpvUInt64($ffffffff));
 result.Lo:=(P00 and TpvUInt64($ffffffff)) or (Middle shl 32);
 result.Hi:=P11+(P01 shr 32)+(P10 shr 32)+(Middle shr 32);
end;

class function TpvVolumeArithmetic.U128ShiftLeft(const aA:TpvVolumeUInt128;const aShift:TpvInt32):TpvVolumeUInt128;
begin
 if aShift<=0 then begin
  result:=aA;
 end else if aShift>=128 then begin
  result.Hi:=0;
  result.Lo:=0;
 end else if aShift>=64 then begin
  result.Hi:=aA.Lo shl (aShift-64);
  result.Lo:=0;
 end else begin
  result.Hi:=(aA.Hi shl aShift) or (aA.Lo shr (64-aShift));
  result.Lo:=aA.Lo shl aShift;
 end;
end;

class function TpvVolumeArithmetic.U128ShiftRight(const aA:TpvVolumeUInt128;const aShift:TpvInt32):TpvVolumeUInt128;
begin
 if aShift<=0 then begin
  result:=aA;
 end else if aShift>=128 then begin
  result.Hi:=0;
  result.Lo:=0;
 end else if aShift>=64 then begin
  result.Lo:=aA.Hi shr (aShift-64);
  result.Hi:=0;
 end else begin
  result.Lo:=(aA.Lo shr aShift) or (aA.Hi shl (64-aShift));
  result.Hi:=aA.Hi shr aShift;
 end;
end;

class function TpvVolumeArithmetic.U128Bit(const aA:TpvVolumeUInt128;const aBit:TpvInt32):TpvUInt32;
begin
 if aBit>=64 then begin
  result:=(aA.Hi shr (aBit-64)) and 1;
 end else begin
  result:=(aA.Lo shr aBit) and 1;
 end;
end;

class function TpvVolumeArithmetic.U128IsZero(const aA:TpvVolumeUInt128):Boolean;
begin
 result:=(aA.Hi=0) and (aA.Lo=0);
end;

class function TpvVolumeArithmetic.U128BitLength(const aA:TpvVolumeUInt128):TpvInt32;
var Value:TpvUInt64;
begin
 if aA.Hi<>0 then begin
  result:=64;
  Value:=aA.Hi;
 end else begin
  result:=0;
  Value:=aA.Lo;
 end;
 while Value<>0 do begin
  inc(result);
  Value:=Value shr 1;
 end;
end;

class procedure TpvVolumeArithmetic.U128DivMod(const aNumerator,aDivisor:TpvVolumeUInt128;out aQuotient,aRemainder:TpvVolumeUInt128);
var Bit:TpvInt32;
    B:TpvUInt32;
    D,R,Q:TpvVolumeUInt128;
begin
 R.Hi:=0;
 R.Lo:=0;
 Q.Hi:=0;
 Q.Lo:=0;
 if U128IsZero(aDivisor) then begin
  aQuotient:=Q;
  aRemainder:=R;
  exit;
 end;
 for Bit:=127 downto 0 do begin
  B:=U128Bit(aNumerator,Bit);
  // D=(N-r)-b, never negative as r<=N-1
  D:=U128Sub(aDivisor,R);
  if B<>0 then begin
   D:=U128Sub(D,U128(0,1));
  end;
  Q:=U128ShiftLeft(Q,1);
  if U128Compare(R,D)>=0 then begin
   R:=U128Sub(R,D);
   Q.Lo:=Q.Lo or 1;
  end else begin
   R:=U128Add(R,R);
   if B<>0 then begin
    R:=U128Add(R,U128(0,1));
   end;
  end;
 end;
 aQuotient:=Q;
 aRemainder:=R;
end;

class function TpvVolumeArithmetic.U128FractionBits(const aRemainder,aDivisor:TpvVolumeUInt128;const aBits:TpvInt32):TpvUInt64;
var Index:TpvInt32;
    R,D:TpvVolumeUInt128;
begin
 result:=0;
 R:=aRemainder;
 for Index:=1 to aBits do begin
  D:=U128Sub(aDivisor,R);
  result:=result shl 1;
  if U128Compare(R,D)>=0 then begin
   R:=U128Sub(R,D);
   result:=result or 1;
  end else begin
   R:=U128Add(R,R);
  end;
 end;
 // Half up: r>=N-r
 if U128Compare(R,U128Sub(aDivisor,R))>=0 then begin
  inc(result);
 end;
end;

class function TpvVolumeArithmetic.ClampedQ30(const aZ,aN:TpvInt64):TpvInt64;
begin
 if (aN<=0) or (aZ<=0) then begin
  result:=0;
 end else if aZ>=aN then begin
  result:=TpvInt64(1) shl 30;
 end else begin
  result:=TpvInt64(U128FractionBits(U128(0,TpvUInt64(aZ)),U128(0,TpvUInt64(aN)),30));
 end;
end;

class function TpvVolumeArithmetic.MantissaZero:TpvVolumeMantissa;
begin
 result.M:=0;
 result.E:=0;
end;

// A magnitude of up to 128 bits normalized to the leading one at bit 61, rounded half away from zero once where bits go
// (a carry to 2^62 halves it again, exact)
class function TpvVolumeArithmetic.MantissaFromU128(const aValue:TpvVolumeUInt128;const aNegative:Boolean;const aExponent:TpvInt32):TpvVolumeMantissa;
var Length,Shift:TpvInt32;
    Value,Remainder,Half:TpvVolumeUInt128;
    Magnitude:TpvUInt64;
begin
 if U128IsZero(aValue) then begin
  result:=MantissaZero;
  exit;
 end;
 Length:=U128BitLength(aValue);
 Shift:=Length-62;
 if Shift>0 then begin
  Value:=U128ShiftRight(aValue,Shift);
  Remainder:=U128Sub(aValue,U128ShiftLeft(Value,Shift));
  Half:=U128ShiftLeft(U128(0,1),Shift-1);
  Magnitude:=Value.Lo;
  if U128Compare(Remainder,Half)>=0 then begin
   inc(Magnitude);
  end;
  if Magnitude=(TpvUInt64(1) shl 62) then begin
   Magnitude:=TpvUInt64(1) shl 61;
   inc(Shift);
  end;
 end else begin
  Magnitude:=U128ShiftLeft(aValue,-Shift).Lo;
 end;
 if aNegative then begin
  result.M:=-TpvInt64(Magnitude);
 end else begin
  result.M:=TpvInt64(Magnitude);
 end;
 result.E:=aExponent+Shift;
end;

class function TpvVolumeArithmetic.MantissaFromInt64(const aValue:TpvInt64;const aExponent:TpvInt32):TpvVolumeMantissa;
begin
 if aValue<0 then begin
  result:=MantissaFromU128(U128(0,TpvUInt64(-Saturate64(aValue))),true,aExponent);
 end else begin
  result:=MantissaFromU128(U128(0,TpvUInt64(aValue)),false,aExponent);
 end;
end;

// The exact product of 124 bits rounded once to 62
class function TpvVolumeArithmetic.MantissaMul(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa;
var Product:TpvVolumeUInt128;
begin
 if (aA.M=0) or (aB.M=0) then begin
  result:=MantissaZero;
  exit;
 end;
 Product:=U128Mul64(TpvUInt64(Abs(aA.M)),TpvUInt64(Abs(aB.M)));
 result:=MantissaFromU128(Product,(aA.M<0)<>(aB.M<0),aA.E+aB.E);
end;

class function TpvVolumeArithmetic.MantissaNegate(const aA:TpvVolumeMantissa):TpvVolumeMantissa;
begin
 result.M:=-aA.M;
 result.E:=aA.E;
end;

// The sum after aligning the exponents: the smaller one shifted right with rounding (half away from zero) where it lies
// within 64 bits, the sum in 64 bits (each below 2^62), then normalized (left without rounding, right with rounding)
class function TpvVolumeArithmetic.MantissaAdd(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa;
var Big,Small:TpvVolumeMantissa;
    Shift:TpvInt32;
    Aligned,Sum:TpvInt64;
begin
 if aA.M=0 then begin
  result:=aB;
  exit;
 end;
 if aB.M=0 then begin
  result:=aA;
  exit;
 end;
 if aA.E>=aB.E then begin
  Big:=aA;
  Small:=aB;
 end else begin
  Big:=aB;
  Small:=aA;
 end;
 Shift:=Big.E-Small.E;
 // Two guard bits: both moved one place left of their 62 bits first is not needed, the sum of two values below 2^62
 // stays below 2^63
 Aligned:=ShiftRightRound(Small.M,Shift);
 Sum:=Big.M+Aligned;
 if Sum<0 then begin
  result:=MantissaFromU128(U128(0,TpvUInt64(-Sum)),true,Big.E);
 end else begin
  result:=MantissaFromU128(U128(0,TpvUInt64(Sum)),false,Big.E);
 end;
end;

class function TpvVolumeArithmetic.MantissaSub(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa;
begin
 result:=MantissaAdd(aA,MantissaNegate(aB));
end;

// Division of normalized mantissas by a variable shift with exactly one rounding: s=61 where Z>=N, else 62;
// q,r=divmod(Z<<s,N); M=q+[r>=N-r]; E=Ez-En-s; a carry to 2^62 halves it again
class function TpvVolumeArithmetic.MantissaDiv(const aA,aB:TpvVolumeMantissa):TpvVolumeMantissa;
var Z,N,Q,R:TpvVolumeUInt128;
    S:TpvInt32;
    Magnitude:TpvUInt64;
    E:TpvInt32;
begin
 if (aA.M=0) or (aB.M=0) then begin
  result:=MantissaZero;
  exit;
 end;
 Z:=U128(0,TpvUInt64(Abs(aA.M)));
 N:=U128(0,TpvUInt64(Abs(aB.M)));
 if U128Compare(Z,N)>=0 then begin
  S:=61;
 end else begin
  S:=62;
 end;
 U128DivMod(U128ShiftLeft(Z,S),N,Q,R);
 Magnitude:=Q.Lo;
 if U128Compare(R,U128Sub(N,R))>=0 then begin
  inc(Magnitude);
 end;
 E:=aA.E-aB.E-S;
 if Magnitude=(TpvUInt64(1) shl 62) then begin
  Magnitude:=TpvUInt64(1) shl 61;
  inc(E);
 end;
 if (aA.M<0)<>(aB.M<0) then begin
  result.M:=-TpvInt64(Magnitude);
 end else begin
  result.M:=TpvInt64(Magnitude);
 end;
 result.E:=E;
end;

class function TpvVolumeArithmetic.MantissaCompare(const aA,aB:TpvVolumeMantissa):TpvInt32;
var Difference:TpvVolumeMantissa;
begin
 Difference:=MantissaSub(aA,aB);
 if Difference.M<0 then begin
  result:=-1;
 end else if Difference.M>0 then begin
  result:=1;
 end else begin
  result:=0;
 end;
end;

class function TpvVolumeArithmetic.MantissaToDouble(const aA:TpvVolumeMantissa):TpvDouble;
var Index:TpvInt32;
begin
 result:=aA.M;
 if aA.E>0 then begin
  for Index:=1 to aA.E do begin
   result:=result*2.0;
  end;
 end else begin
  for Index:=1 to -aA.E do begin
   result:=result*0.5;
  end;
 end;
end;

// The floor of the square root: an estimate in double precision, then corrected by whole steps until its square is
// at most the value and the square of the next one beyond it, so that the result is exact on every machine (the
// estimate is off by less than one, whatever the rounding)
class function TpvVolumeArithmetic.ISqrt64(const aValue:TpvUInt64):TpvUInt64;
{var Bit,Remainder,Root:TpvUInt64;
begin
 Remainder:=aValue;
 Root:=0;
 Bit:=TpvUInt64(1) shl 62;
 while Bit>aValue do begin
  Bit:=Bit shr 2;
 end;
 while Bit<>0 do begin
  if Remainder>=(Root+Bit) then begin
   Remainder:=Remainder-(Root+Bit);
   Root:=(Root shr 1)+Bit;
  end else begin
   Root:=Root shr 1;
  end;
  Bit:=Bit shr 2;
 end;
 result:=Root;
end;}
const Largest=TpvUInt64($ffffffff);
var Root:TpvUInt64;
    Estimate:TpvDouble;
begin
 if aValue<2 then begin
  result:=aValue;
  exit;
 end;
 Estimate:=Sqrt(TpvDouble(aValue));
 if Estimate>=4294967295.0 then begin
  Root:=Largest;
 end else begin
  Root:=TpvUInt64(Trunc(Estimate));
 end;
 while (Root*Root)>aValue do begin
  dec(Root);
 end;
 while (Root<Largest) and (((Root+1)*(Root+1))<=aValue) do begin
  inc(Root);
 end;
 result:=Root;
end;

class function TpvVolumeArithmetic.ISqrt128(const aValue:TpvVolumeUInt128):TpvUInt64;
var Bit,Remainder,Root,Sum:TpvVolumeUInt128;
begin
 Remainder:=aValue;
 Root:=U128(0,0);
 Bit:=U128ShiftLeft(U128(0,1),126);
 while U128Compare(Bit,aValue)>0 do begin
  Bit:=U128ShiftRight(Bit,2);
 end;
 while not U128IsZero(Bit) do begin
  Sum:=U128Add(Root,Bit);
  if U128Compare(Remainder,Sum)>=0 then begin
   Remainder:=U128Sub(Remainder,Sum);
   Root:=U128Add(U128ShiftRight(Root,1),Bit);
  end else begin
   Root:=U128ShiftRight(Root,1);
  end;
  Bit:=U128ShiftRight(Bit,2);
 end;
 result:=Root.Lo;
end;

class function TpvVolumeArithmetic.ZeroRule(const aMicrometers:TpvInt64):TpvInt64;
begin
 if (aMicrometers>-ZeroRuleMicrometers) and (aMicrometers<ZeroRuleMicrometers) then begin
  result:=ZeroRuleMicrometers;
 end else begin
  result:=aMicrometers;
 end;
end;

class function TpvVolumeArithmetic.EncodeSample(const aMicrometers:TpvInt64):TpvInt16;
var Value:TpvInt64;
begin
 Value:=DivRound(aMicrometers,SampleStep);
 if Value>SampleMaximum then begin
  result:=SampleMaximum;
 end else if Value<SampleMinimum then begin
  result:=SampleMinimum;
 end else begin
  result:=Value;
 end;
end;

class function TpvVolumeArithmetic.NeighborIsAlias(const aSquare:TpvInt64;const aHn,aHd:TpvInt64):Boolean;
var Left,Right:TpvVolumeUInt128;
begin
 // 100*S*Hd^2 < Hn^2 in 128 bits
 Left:=U128Mul64(TpvUInt64(aSquare)*100,TpvUInt64(aHd)*TpvUInt64(aHd));
 Right:=U128Mul64(TpvUInt64(aHn),TpvUInt64(aHn));
 result:=U128Compare(Left,Right)<0;
end;

class function TpvVolumeArithmetic.NormalizedWeight(const aSMin,aSi:TpvInt64):TpvInt64;
var Q:TpvInt64;
begin
 if aSi<=0 then begin
  result:=0;
  exit;
 end;
 if aSMin>=aSi then begin
  Q:=TpvInt64(1) shl 30;
 end else begin
  Q:=TpvInt64(U128FractionBits(U128(0,TpvUInt64(aSMin)),U128(0,TpvUInt64(aSi)),30));
 end;
 result:=ShiftRightRound(Q*Q,30);
end;

class procedure TpvVolumeArithmetic.SinCosQ30(const aTurn:TpvInt64;out aSin,aCos:TpvInt64);
const SinCoefficients:array[0..5] of TpvInt64=(1073741824,-178956971,8947849,-213044,2959,-27);
      CosCoefficients:array[0..6] of TpvInt64=(1073741824,-536870912,44739243,-1491308,26631,-296,2);
      HalfPiQ30=TpvInt64(1686629713);
var Turn,Angle,Square,SinValue,CosValue:TpvInt64;
    Index:TpvInt32;
    Mirrored:Boolean;
begin
 if aTurn<0 then begin
  Turn:=0;
 end else if aTurn>(TpvInt64(1) shl 30) then begin
  Turn:=TpvInt64(1) shl 30;
 end else begin
  Turn:=aTurn;
 end;
 Mirrored:=Turn>(TpvInt64(1) shl 29);
 if Mirrored then begin
  Turn:=(TpvInt64(1) shl 30)-Turn;
 end;
 Angle:=ShiftRightRound(Turn*HalfPiQ30,30);
 Square:=ShiftRightRound(Angle*Angle,30);
 SinValue:=SinCoefficients[5];
 for Index:=4 downto 0 do begin
  SinValue:=SinCoefficients[Index]+ShiftRightRound(SinValue*Square,30);
 end;
 SinValue:=ShiftRightRound(SinValue*Angle,30);
 CosValue:=CosCoefficients[6];
 for Index:=5 downto 0 do begin
  CosValue:=CosCoefficients[Index]+ShiftRightRound(CosValue*Square,30);
 end;
 if Mirrored then begin
  aSin:=CosValue;
  aCos:=SinValue;
 end else begin
  aSin:=SinValue;
  aCos:=CosValue;
 end;
end;

class procedure TpvVolumeArithmetic.ColumnDirectionQ30(const aColumnX,aColumnY,aResolution:TpvInt64;out aX,aY,aZ:TpvInt64);
var U2,V2,Denominator,SignedU,SignedV,AbsU,AbsV,D,R,Turn,RQ,R2,Root,F,SinValue,CosValue,X,Y,Z,Length:TpvInt64;
begin
 // In halves of a column: the last column and row half a column inwards
 U2:=aColumnX*2;
 V2:=aColumnY*2;
 if aColumnX=(aResolution-1) then begin
  dec(U2);
 end;
 if aColumnY=(aResolution-1) then begin
  dec(V2);
 end;
 // Everything over the denominator 2*resolution
 Denominator:=aResolution*2;
 SignedU:=(U2*2)-Denominator;
 SignedV:=(V2*2)-Denominator;
 AbsU:=Abs(SignedU);
 AbsV:=Abs(SignedV);
 D:=Denominator-(AbsU+AbsV);
 R:=Denominator-Abs(D);
 // The angle (a quarter turn 2^30): ((|v|-|u|)/r+1)/2 of a quarter turn, never negative as r>=||v|-|u||
 if R=0 then begin
  Turn:=0;
 end else begin
  Turn:=DivRound(((AbsV-AbsU)+R)*(TpvInt64(1) shl 29),R);
 end;
 SinCosQ30(Turn,SinValue,CosValue);
 RQ:=DivRound(R*(TpvInt64(1) shl 30),Denominator);
 R2:=ShiftRightRound(RQ*RQ,30);
 Root:=TpvInt64(ISqrt64(TpvUInt64(((TpvInt64(2) shl 30)-R2) shl 30)));
 F:=ShiftRightRound(RQ*Root,30);
 X:=ShiftRightRound(CosValue*F,30);
 Y:=ShiftRightRound(SinValue*F,30);
 Z:=(TpvInt64(1) shl 30)-R2;
 if SignedU<0 then begin
  X:=-X;
 end;
 if SignedV<0 then begin
  Y:=-Y;
 end;
 if D<0 then begin
  Z:=-Z;
 end;
 Length:=TpvInt64(ISqrt64(TpvUInt64((X*X)+(Y*Y)+(Z*Z))));
 if Length=0 then begin
  aX:=0;
  aY:=0;
  aZ:=TpvInt64(1) shl 30;
 end else begin
  aX:=DivRound(X*(TpvInt64(1) shl 30),Length);
  aY:=DivRound(Y*(TpvInt64(1) shl 30),Length);
  aZ:=DivRound(Z*(TpvInt64(1) shl 30),Length);
 end;
end;

class function TpvVolumeArithmetic.LevelRadiusMicrometers(const aLevel,aBottom,aSpan,aIntervals:TpvInt64):TpvInt64;
begin
 result:=aBottom+DivRound(aLevel*aSpan,aIntervals);
end;

class function TpvVolumeArithmetic.ScaleQ30(const aDirection,aMicrometers:TpvInt64):TpvInt64;
begin
 result:=ShiftRightRound(aDirection*aMicrometers,30);
end;

class function TpvVolumeArithmetic.SegmentDistanceSquared(const aPX,aPY,aPZ,aAX,aAY,aAZ,aBX,aBY,aBZ:TpvInt64):TpvInt64;
var EX,EY,EZ,T,CX,CY,CZ:TpvInt64;
begin
 EX:=aBX-aAX;
 EY:=aBY-aAY;
 EZ:=aBZ-aAZ;
 T:=ClampedQ30(((aPX-aAX)*EX)+((aPY-aAY)*EY)+((aPZ-aAZ)*EZ),(EX*EX)+(EY*EY)+(EZ*EZ));
 CX:=aAX+ShiftRightRound(EX*T,30);
 CY:=aAY+ShiftRightRound(EY*T,30);
 CZ:=aAZ+ShiftRightRound(EZ*T,30);
 result:=(sqr(aPX-CX)+sqr(aPY-CY))+sqr(aPZ-CZ);
end;

class procedure TpvVolumeArithmetic.EvaluateCheckRecord(const aRecord:TpvVolumeArithmeticCheckRecord;out aResult:TpvVolumeArithmeticCheckResult);
var Index:TpvInt32;
    X,Y,Z:TpvInt64;
    Quotient,Remainder,Wide:TpvVolumeUInt128;
    MantissaA,MantissaB,Mantissa:TpvVolumeMantissa;
 procedure PutValue(const aValue:TpvUInt64);
 begin
  aResult[0]:=TpvUInt32(aValue and TpvUInt64($ffffffff));
  aResult[1]:=TpvUInt32(aValue shr 32);
 end;
 procedure PutMantissa(const aMantissa:TpvVolumeMantissa);
 begin
  PutValue(TpvUInt64(aMantissa.M));
  aResult[2]:=TpvUInt32(aMantissa.E);
 end;
 procedure PutWide(const aLow,aHigh:TpvVolumeUInt128);
 begin
  aResult[0]:=TpvUInt32(aLow.Lo and TpvUInt64($ffffffff));
  aResult[1]:=TpvUInt32(aLow.Lo shr 32);
  aResult[2]:=TpvUInt32(aLow.Hi and TpvUInt64($ffffffff));
  aResult[3]:=TpvUInt32(aLow.Hi shr 32);
  aResult[4]:=TpvUInt32(aHigh.Lo and TpvUInt64($ffffffff));
  aResult[5]:=TpvUInt32(aHigh.Lo shr 32);
  aResult[6]:=TpvUInt32(aHigh.Hi and TpvUInt64($ffffffff));
  aResult[7]:=TpvUInt32(aHigh.Hi shr 32);
 end;
begin
 for Index:=0 to 7 do begin
  aResult[Index]:=0;
 end;
 MantissaA.M:=TpvInt64(aRecord.A);
 MantissaA.E:=aRecord.Parameter0;
 MantissaB.M:=TpvInt64(aRecord.B);
 MantissaB.E:=aRecord.Parameter1;
 case aRecord.Operation of
  CheckDivRound:begin
   PutValue(TpvUInt64(DivRound(TpvInt64(aRecord.A),TpvInt64(aRecord.B))));
  end;
  CheckShiftRightRound:begin
   PutValue(TpvUInt64(ShiftRightRound(TpvInt64(aRecord.A),aRecord.Parameter0)));
  end;
  CheckU128DivMod:begin
   U128DivMod(U128(aRecord.B,aRecord.A),U128(aRecord.D,aRecord.C),Quotient,Remainder);
   PutWide(Quotient,Remainder);
  end;
  CheckU128FractionBits:begin
   PutValue(U128FractionBits(U128(aRecord.B,aRecord.A),U128(aRecord.D,aRecord.C),aRecord.Parameter0));
  end;
  CheckClampedQ30:begin
   PutValue(TpvUInt64(ClampedQ30(TpvInt64(aRecord.A),TpvInt64(aRecord.B))));
  end;
  CheckMantissaMul:begin
   PutMantissa(MantissaMul(MantissaA,MantissaB));
  end;
  CheckMantissaAdd:begin
   PutMantissa(MantissaAdd(MantissaA,MantissaB));
  end;
  CheckMantissaDiv:begin
   PutMantissa(MantissaDiv(MantissaA,MantissaB));
  end;
  CheckMantissaFromU128:begin
   PutMantissa(MantissaFromU128(U128(aRecord.B,aRecord.A),aRecord.Parameter0<>0,aRecord.Parameter1));
  end;
  CheckISqrt64:begin
   PutValue(ISqrt64(aRecord.A));
  end;
  CheckISqrt128:begin
   PutValue(ISqrt128(U128(aRecord.B,aRecord.A)));
  end;
  CheckZeroRuleEncode:begin
   PutValue(TpvUInt64(ZeroRule(TpvInt64(aRecord.A))));
   aResult[2]:=TpvUInt32(TpvInt32(EncodeSample(TpvInt64(aRecord.A))));
  end;
  CheckNeighborIsAlias:begin
   if NeighborIsAlias(TpvInt64(aRecord.A),TpvInt64(aRecord.B),TpvInt64(aRecord.C)) then begin
    aResult[2]:=1;
   end;
  end;
  CheckNormalizedWeight:begin
   PutValue(TpvUInt64(NormalizedWeight(TpvInt64(aRecord.A),TpvInt64(aRecord.B))));
  end;
  CheckU128Mul64:begin
   Wide:=U128Mul64(aRecord.A,aRecord.B);
   Remainder:=U128(0,0);
   PutWide(Wide,Remainder);
  end;
  CheckMantissaCompare:begin
   aResult[2]:=TpvUInt32(MantissaCompare(MantissaA,MantissaB));
  end;
  CheckSaturate:begin
   PutValue(TpvUInt64(Saturate64(TpvInt64(aRecord.A))));
   aResult[2]:=TpvUInt32(Saturate32(TpvInt64(aRecord.A)));
  end;
  CheckMantissaSub:begin
   Mantissa:=MantissaSub(MantissaA,MantissaB);
   PutMantissa(Mantissa);
  end;
  CheckSinCos:begin
   SinCosQ30(TpvInt64(aRecord.A),X,Y);
   PutValue(TpvUInt64(X));
   aResult[2]:=TpvUInt32(TpvUInt64(Y) and TpvUInt64($ffffffff));
   aResult[3]:=TpvUInt32(TpvUInt64(Y) shr 32);
  end;
  CheckColumnDirection:begin
   ColumnDirectionQ30(TpvInt64(aRecord.A),TpvInt64(aRecord.B),TpvInt64(aRecord.C),X,Y,Z);
   PutValue(TpvUInt64(X));
   aResult[2]:=TpvUInt32(TpvUInt64(Y) and TpvUInt64($ffffffff));
   aResult[3]:=TpvUInt32(TpvUInt64(Y) shr 32);
   aResult[4]:=TpvUInt32(TpvUInt64(Z) and TpvUInt64($ffffffff));
   aResult[5]:=TpvUInt32(TpvUInt64(Z) shr 32);
  end;
  CheckSegmentDistance:begin
   // Nine coordinates as words of 32 bits: the low and the high word of A, B, C and D, then the first parameter
   PutValue(TpvUInt64(SegmentDistanceSquared(TpvInt32(aRecord.A and $ffffffff),TpvInt32(aRecord.A shr 32),
                                             TpvInt32(aRecord.B and $ffffffff),TpvInt32(aRecord.B shr 32),
                                             TpvInt32(aRecord.C and $ffffffff),TpvInt32(aRecord.C shr 32),
                                             TpvInt32(aRecord.D and $ffffffff),TpvInt32(aRecord.D shr 32),
                                             aRecord.Parameter0)));
  end;
  CheckLevelRadius:begin
   PutValue(TpvUInt64(LevelRadiusMicrometers(TpvInt64(aRecord.A),TpvInt64(aRecord.B),TpvInt64(aRecord.C),TpvInt64(aRecord.D))));
  end;
  else begin
  end;
 end;
end;

class function TpvVolumeArithmetic.BuildCheckRecords(const aSeed:TpvUInt64;const aCountRandom:TpvSizeInt):TpvVolumeArithmeticCheckRecords;
const EdgeValues:array[0..37] of TpvUInt64=
       (
        TpvUInt64(0),TpvUInt64(1),TpvUInt64(2),TpvUInt64(3),
        TpvUInt64($7fffffff),TpvUInt64($80000000),TpvUInt64($ffffffff),TpvUInt64($100000000),TpvUInt64($100000001),
        TpvUInt64($3fffffffffffffff),TpvUInt64($4000000000000000),TpvUInt64($7fffffffffffffff),TpvUInt64($8000000000000000),
        TpvUInt64($8000000000000001),TpvUInt64($ffffffffffffffff),TpvUInt64($fffffffffffffffe),
        TpvUInt64($fffffffffffffff7),TpvUInt64($fffffffffffffff6),TpvUInt64($fffffffffffffff5), // -9, -10, -11
        TpvUInt64(9),TpvUInt64(10),TpvUInt64(11),TpvUInt64(124),TpvUInt64(125),TpvUInt64(126),TpvUInt64(249),
        TpvUInt64(250),TpvUInt64(251),TpvUInt64(375),
        TpvUInt64($ffffffffffffff83),TpvUInt64($fffffffffffffe89), // -125, -375
        TpvUInt64(10000000000000000),TpvUInt64(13000000000000000),
        TpvUInt64(8191750),TpvUInt64(8191875),TpvUInt64($ffffffffff83007d), // 32767*250, 32767.5*250, -32767.5*250
        TpvUInt64(39062500),TpvUInt64(6400000000000)
       );
      Shifts:array[0..10] of TpvInt32=(-1,0,1,30,31,32,33,62,63,64,65);
var State:TpvUInt64;
    Count:TpvSizeInt;
    Index,OtherIndex:TpvSizeInt;
    Operation:TpvUInt32;
    Quotient,Remainder:TpvVolumeUInt128;
    Mantissa:TpvVolumeMantissa;
    Resolution,PX,PY,PZ,AX,AY,AZ,BX,BY,BZ:TpvInt64;
 function Next:TpvUInt64;
 var Z:TpvUInt64;
 begin
  // SplitMix64
  State:=State+TpvUInt64($9e3779b97f4a7c15);
  Z:=State;
  Z:=(Z xor (Z shr 30))*TpvUInt64($bf58476d1ce4e5b9);
  Z:=(Z xor (Z shr 27))*TpvUInt64($94d049bb133111eb);
  result:=Z xor (Z shr 31);
 end;
 // A random value of a random bit length (so that small and large values both come often), negated at times
 function NextValue:TpvUInt64;
 begin
  result:=Next shr (Next and 63);
  if (Next and 3)=0 then begin
   result:=TpvUInt64(-TpvInt64(result));
  end;
 end;
 function NextPositive(const aMaximumBits:TpvInt32):TpvUInt64;
 begin
  result:=(Next shr (64-aMaximumBits)) shr (Next mod TpvUInt64(aMaximumBits));
 end;
 function NextMantissa:TpvVolumeMantissa;
 begin
  if (Next and 15)=0 then begin
   result:=MantissaZero;
  end else begin
   result:=MantissaFromInt64(TpvInt64(NextValue),TpvInt32(Next mod 401)-200);
  end;
 end;
 procedure Add(const aOperation:TpvUInt32;const aParameter0,aParameter1:TpvInt32;const aA,aB,aC,aD:TpvUInt64);
 var CheckRecord:PpvVolumeArithmeticCheckRecord;
 begin
  if Count>=length(result) then begin
   SetLength(result,(Count*2)+256);
  end;
  CheckRecord:=@result[Count];
  CheckRecord^.Operation:=aOperation;
  CheckRecord^.Parameter0:=aParameter0;
  CheckRecord^.Parameter1:=aParameter1;
  CheckRecord^.Unused0:=0;
  CheckRecord^.A:=aA;
  CheckRecord^.B:=aB;
  CheckRecord^.C:=aC;
  CheckRecord^.D:=aD;
  inc(Count);
 end;
 procedure AddMantissas(const aOperation:TpvUInt32;const aA,aB:TpvVolumeMantissa);
 begin
  Add(aOperation,aA.E,aB.E,TpvUInt64(aA.M),TpvUInt64(aB.M),0,0);
 end;
 // Nine coordinates of 32 bits each into the words of A, B, C, D and the first parameter
 function Pair(const aLow,aHigh:TpvInt64):TpvUInt64;
 begin
  result:=(TpvUInt64(TpvUInt32(TpvInt32(aLow))) or (TpvUInt64(TpvUInt32(TpvInt32(aHigh))) shl 32));
 end;
 procedure AddSegment(const aPX,aPY,aPZ,aAX,aAY,aAZ,aBX,aBY,aBZ:TpvInt64);
 begin
  Add(CheckSegmentDistance,aBZ,0,Pair(aPX,aPY),Pair(aPZ,aAX),Pair(aAY,aAZ),Pair(aBX,aBY));
 end;
 // A divisor of 128 bits and a numerator, the divisor near the given bit length
 procedure AddDivision(const aDivisorBits:TpvInt32);
 var DivisorLo,DivisorHi,NumeratorLo,NumeratorHi:TpvUInt64;
 begin
  if aDivisorBits>64 then begin
   DivisorHi:=NextPositive(aDivisorBits-64) or (TpvUInt64(1) shl (aDivisorBits-65));
   DivisorLo:=Next;
  end else begin
   DivisorHi:=0;
   DivisorLo:=NextPositive(aDivisorBits) or (TpvUInt64(1) shl (aDivisorBits-1));
  end;
  NumeratorLo:=Next;
  NumeratorHi:=NextValue;
  Add(CheckU128DivMod,0,0,NumeratorLo,NumeratorHi,DivisorLo,DivisorHi);
  // The remainder below the divisor for the fraction bits
  U128DivMod(U128(NumeratorHi,NumeratorLo),U128(DivisorHi,DivisorLo),Quotient,Remainder);
  Add(CheckU128FractionBits,Shifts[Next mod 9],0,Remainder.Lo,Remainder.Hi,DivisorLo,DivisorHi);
 end;
begin
 result:=nil;
 Count:=0;
 State:=aSeed;

 // The edge values, alone and in pairs
 for Index:=0 to length(EdgeValues)-1 do begin
  for OtherIndex:=0 to length(Shifts)-1 do begin
   Add(CheckShiftRightRound,Shifts[OtherIndex],0,EdgeValues[Index],0,0,0);
  end;
  Add(CheckISqrt64,0,0,EdgeValues[Index],0,0,0);
  Add(CheckISqrt128,0,0,EdgeValues[Index],EdgeValues[length(EdgeValues)-1-Index],0,0);
  Add(CheckZeroRuleEncode,0,0,EdgeValues[Index],0,0,0);
  Add(CheckSaturate,0,0,EdgeValues[Index],0,0,0);
  Add(CheckMantissaFromU128,0,-7,EdgeValues[Index],0,0,0);
  Add(CheckMantissaFromU128,1,3,EdgeValues[Index],EdgeValues[Index],0,0);
  for OtherIndex:=0 to length(EdgeValues)-1 do begin
   Add(CheckDivRound,0,0,EdgeValues[Index],EdgeValues[OtherIndex],0,0);
   Add(CheckClampedQ30,0,0,EdgeValues[Index],EdgeValues[OtherIndex],0,0);
   Add(CheckU128Mul64,0,0,EdgeValues[Index],EdgeValues[OtherIndex],0,0);
   Add(CheckNormalizedWeight,0,0,EdgeValues[Index],EdgeValues[OtherIndex],0,0);
   Add(CheckU128DivMod,0,0,EdgeValues[Index],EdgeValues[OtherIndex],EdgeValues[OtherIndex],EdgeValues[Index]);
  end;
 end;
 // The rule of the smallest magnitude from -12 to +12 um and the ties of the encoding
 for Index:=-12 to 12 do begin
  Add(CheckZeroRuleEncode,0,0,TpvUInt64(TpvInt64(Index)),0,0,0);
  Add(CheckZeroRuleEncode,0,0,TpvUInt64(TpvInt64(Index)+(TpvInt64(Index)*250)+125),0,0,0);
  Add(CheckZeroRuleEncode,0,0,TpvUInt64(TpvInt64(Index)-(TpvInt64(Index)*250)-125),0,0,0);
 end;
 // Divisors near 2^64, 2^127 and 2^128-1, numerators N-1 and N/2+-1
 Add(CheckU128DivMod,0,0,TpvUInt64($fffffffffffffffe),TpvUInt64($ffffffffffffffff),TpvUInt64($ffffffffffffffff),TpvUInt64($ffffffffffffffff));
 Add(CheckU128DivMod,0,0,TpvUInt64($ffffffffffffffff),TpvUInt64($7fffffffffffffff),TpvUInt64(0),TpvUInt64($8000000000000000));
 Add(CheckU128DivMod,0,0,TpvUInt64(0),TpvUInt64($4000000000000000),TpvUInt64(0),TpvUInt64($8000000000000000));
 Add(CheckU128DivMod,0,0,TpvUInt64(1),TpvUInt64($4000000000000000),TpvUInt64(0),TpvUInt64($8000000000000000));
 Add(CheckU128DivMod,0,0,TpvUInt64($ffffffffffffffff),TpvUInt64($ffffffffffffffff),TpvUInt64($ffffffffffffffff),TpvUInt64(0));
 Add(CheckU128DivMod,0,0,TpvUInt64($fffffffffffffffe),TpvUInt64(0),TpvUInt64($ffffffffffffffff),TpvUInt64(0));
 Add(CheckU128DivMod,0,0,TpvUInt64(3),TpvUInt64(0),TpvUInt64(3),TpvUInt64(0));
 Add(CheckU128FractionBits,30,0,TpvUInt64(1),TpvUInt64(0),TpvUInt64(3),TpvUInt64(0));
 Add(CheckU128FractionBits,62,0,TpvUInt64($fffffffffffffffe),TpvUInt64($ffffffffffffffff),TpvUInt64($ffffffffffffffff),TpvUInt64($ffffffffffffffff));
 // The alias test at the edge (h = 62500 um: 100*6249^2 < 62500^2 is an alias, 100*6250^2 = 62500^2 is not), a
 // fraction of a micrometer as Hn/Hd, and the coarse grid
 Add(CheckNeighborIsAlias,0,0,TpvUInt64(6249)*6249,62500,1,0);
 Add(CheckNeighborIsAlias,0,0,TpvUInt64(6250)*6250,62500,1,0);
 Add(CheckNeighborIsAlias,0,0,TpvUInt64(12500)*12500,125000,1,0);
 Add(CheckNeighborIsAlias,0,0,TpvUInt64(12499)*12499,125000,1,0);
 Add(CheckNeighborIsAlias,0,0,TpvUInt64(13000000000000000),TpvUInt64(1) shl 62,65536,0);
 // A weight that rounds to zero, and equal distances
 Add(CheckNormalizedWeight,0,0,39062500,6400000000000,0,0);
 Add(CheckNormalizedWeight,0,0,6400000000000,6400000000000,0,0);
 Add(CheckNormalizedWeight,0,0,1,0,0,0);
 // Mantissas: zero, the carry of the rounding to 2^62, cancellation
 Mantissa:=MantissaFromInt64(TpvInt64($3fffffffffffffff),0);
 AddMantissas(CheckMantissaAdd,Mantissa,MantissaFromInt64(1,0));
 AddMantissas(CheckMantissaSub,Mantissa,Mantissa);
 AddMantissas(CheckMantissaSub,Mantissa,MantissaFromInt64(TpvInt64($3ffffffffffffffe),0));
 AddMantissas(CheckMantissaMul,Mantissa,Mantissa);
 AddMantissas(CheckMantissaDiv,Mantissa,MantissaFromInt64(3,0));
 AddMantissas(CheckMantissaDiv,MantissaFromInt64(TpvInt64(4401521604101088487),0),MantissaFromInt64(TpvInt64(3681566700207629280),0));
 AddMantissas(CheckMantissaDiv,MantissaZero,Mantissa);
 AddMantissas(CheckMantissaCompare,Mantissa,MantissaNegate(Mantissa));
 AddMantissas(CheckMantissaCompare,Mantissa,Mantissa);
 // Angles at the ends and at the mirror of the eighth; the columns at the corners, the middles and the last ones of
 // each grid; segments of no length and points on their ends; the first and the last level
 for Index:=-2 to 2 do begin
  Add(CheckSinCos,0,0,TpvUInt64(TpvInt64(Index)),0,0,0);
  Add(CheckSinCos,0,0,TpvUInt64((TpvInt64(1) shl 29)+Index),0,0,0);
  Add(CheckSinCos,0,0,TpvUInt64((TpvInt64(1) shl 30)+Index),0,0,0);
 end;
 for OtherIndex:=0 to 2 do begin
  Resolution:=TpvInt64(1024) shl OtherIndex;
  for Index:=0 to 15 do begin
   case Index and 3 of
    0:begin
     PX:=0;
    end;
    1:begin
     PX:=Resolution-1;
    end;
    2:begin
     PX:=Resolution shr 1;
    end;
    else begin
     PX:=(Resolution shr 1)-1;
    end;
   end;
   case Index shr 2 of
    0:begin
     PY:=0;
    end;
    1:begin
     PY:=Resolution-1;
    end;
    2:begin
     PY:=Resolution shr 1;
    end;
    else begin
     PY:=(Resolution shr 2)+1;
    end;
   end;
   Add(CheckColumnDirection,0,0,TpvUInt64(PX),TpvUInt64(PY),TpvUInt64(Resolution),0);
  end;
 end;
 AddSegment(5,6,7,5,6,7,5,6,7);
 AddSegment(100,0,0,0,0,0,0,0,0);
 AddSegment(0,0,0,0,0,0,1000,0,0);
 AddSegment(1000,0,0,0,0,0,1000,0,0);
 AddSegment(500,1,0,0,0,0,1000,0,0);
 AddSegment(-100000000,100000000,-100000000,-70000000,70000000,-70000000,-130000000,130000000,-130000000);
 Add(CheckLevelRadius,0,0,0,70000000,30000000,480);
 Add(CheckLevelRadius,0,0,480,70000000,30000000,480);
 Add(CheckLevelRadius,0,0,1,70000000,30000000,480);
 Add(CheckLevelRadius,0,0,7,77777777,31234567,240);

 // Random ones of each operation
 for Index:=1 to aCountRandom do begin
  for Operation:=0 to CountCheckOperations-1 do begin
   case Operation of
    CheckDivRound:begin
     Add(Operation,0,0,NextValue,NextValue,0,0);
    end;
    CheckShiftRightRound:begin
     Add(Operation,TpvInt32(Next mod 67)-1,0,NextValue,0,0,0);
    end;
    CheckU128DivMod:begin
     AddDivision(TpvInt32(Next mod 128)+1);
    end;
    CheckU128FractionBits:begin
     // (with the division above)
    end;
    CheckClampedQ30:begin
     Add(Operation,0,0,TpvUInt64(TpvInt64(NextPositive(55))-(TpvInt64(1) shl 52)),NextPositive(55),0,0);
    end;
    CheckMantissaMul,CheckMantissaAdd,CheckMantissaDiv,CheckMantissaCompare,CheckMantissaSub:begin
     AddMantissas(Operation,NextMantissa,NextMantissa);
    end;
    CheckMantissaFromU128:begin
     Add(Operation,TpvInt32(Next and 1),TpvInt32(Next mod 401)-200,Next shr (Next and 63),NextPositive(64),0,0);
    end;
    CheckISqrt64:begin
     Add(Operation,0,0,Next shr (Next and 63),0,0,0);
    end;
    CheckISqrt128:begin
     Add(Operation,0,0,Next,Next shr (Next and 63),0,0);
    end;
    CheckZeroRuleEncode,CheckSaturate:begin
     Add(Operation,0,0,NextValue,0,0,0);
    end;
    CheckNeighborIsAlias:begin
     Add(Operation,0,0,NextPositive(54),NextPositive(48),NextPositive(16)+1,0);
    end;
    CheckNormalizedWeight:begin
     Add(Operation,0,0,NextPositive(54),NextPositive(54),0,0);
    end;
    CheckU128Mul64:begin
     Add(Operation,0,0,Next shr (Next and 63),Next shr (Next and 63),0,0);
    end;
    CheckSinCos:begin
     Add(Operation,0,0,Next mod ((TpvUInt64(1) shl 30)+1),0,0,0);
    end;
    CheckColumnDirection:begin
     Resolution:=TpvInt64(1024) shl (Next mod 3);
     Add(Operation,0,0,TpvUInt64(Next mod TpvUInt64(Resolution)),TpvUInt64(Next mod TpvUInt64(Resolution)),TpvUInt64(Resolution),0);
    end;
    CheckSegmentDistance:begin
     PX:=TpvInt64(Next mod 200000001)-100000000;
     PY:=TpvInt64(Next mod 200000001)-100000000;
     PZ:=TpvInt64(Next mod 200000001)-100000000;
     AX:=PX+(TpvInt64(Next mod 60000001)-30000000);
     AY:=PY+(TpvInt64(Next mod 60000001)-30000000);
     AZ:=PZ+(TpvInt64(Next mod 60000001)-30000000);
     if (Next and 7)=0 then begin
      BX:=AX;
      BY:=AY;
      BZ:=AZ;
     end else begin
      BX:=PX+(TpvInt64(Next mod 60000001)-30000000);
      BY:=PY+(TpvInt64(Next mod 60000001)-30000000);
      BZ:=PZ+(TpvInt64(Next mod 60000001)-30000000);
     end;
     AddSegment(PX,PY,PZ,AX,AY,AZ,BX,BY,BZ);
    end;
    CheckLevelRadius:begin
     Add(Operation,0,0,Next mod 481,TpvUInt64(60000000+TpvInt64(Next mod 20000000)),TpvUInt64(20000000+TpvInt64(Next mod 20000000)),480);
    end;
    else begin
    end;
   end;
  end;
 end;
 SetLength(result,Count);
end;

end.
