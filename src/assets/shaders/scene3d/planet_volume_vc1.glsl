#ifndef PLANET_VOLUME_VC1_GLSL
#define PLANET_VOLUME_VC1_GLSL

#extension GL_EXT_control_flow_attributes : enable

// The integer arithmetic of the volume every machine computes alike (the contract VC1), the same functions step by step
// as TpvVolumeArithmetic on the CPU (PasVulkan.Scene3D.Planet.VolumeArithmetic.pas): lengths in micrometers, divisions
// and shifts rounded half away from zero through sign and magnitude, unsigned values of 128 bits, the long division
// with the bit of the numerator flowing in at each step, mantissas of 62 significant bits with an exponent, floor square
// roots, the rule of the smallest magnitude and the encoding of a sample.
//
// One source, two translations: with VOLUME_INT64_NATIVE defined, a value of 64 bits is a native uint64_t; without it,
// two words of 32 bits (uvec2(lo, hi)) with carries and extended products, and no 64 bit type anywhere in the module.
// Only the primitives below differ between both; every function after them is written once on top of them. A signed
// value of 64 bits is the same type in two's complement. Values shared through buffers are uvec2(lo, hi) in both.

#ifdef VOLUME_INT64_NATIVE

#extension GL_EXT_shader_explicit_arithmetic_types_int64 : enable

#define VC1U64 uint64_t

VC1U64 vc1Make(const in uint lo, const in uint hi){
  return (uint64_t(hi) << 32) | uint64_t(lo);
}

uint vc1Lo(const in VC1U64 a){
  return uint(a & uint64_t(0xffffffffu));
}

uint vc1Hi(const in VC1U64 a){
  return uint(a >> 32);
}

VC1U64 vc1Add(const in VC1U64 a, const in VC1U64 b){
  return a + b;
}

VC1U64 vc1Sub(const in VC1U64 a, const in VC1U64 b){
  return a - b;
}

// Unsigned a < b
bool vc1Less(const in VC1U64 a, const in VC1U64 b){
  return a < b;
}

// a << s for s in 0..63, 64 and more give 0
VC1U64 vc1ShiftLeft(const in VC1U64 a, const in int s){
  return (s <= 0) ? a : ((s >= 64) ? uint64_t(0) : (a << uint(s)));
}

// a >> s (logical) for s in 0..63, 64 and more give 0
VC1U64 vc1ShiftRight(const in VC1U64 a, const in int s){
  return (s <= 0) ? a : ((s >= 64) ? uint64_t(0) : (a >> uint(s)));
}

// The full product of two words of 32 bits
VC1U64 vc1MulU32(const in uint a, const in uint b){
  return uint64_t(a) * uint64_t(b);
}

// The lower 64 bits of a product
VC1U64 vc1MulLow(const in VC1U64 a, const in VC1U64 b){
  return a * b;
}

// The unsigned quotient and remainder (b not zero)
void vc1DivMod(const in VC1U64 a, const in VC1U64 b, out VC1U64 q, out VC1U64 r){
  q = a / b;
  r = a - (q * b);
}

#else

#define VC1U64 uvec2

VC1U64 vc1Make(const in uint lo, const in uint hi){
  return uvec2(lo, hi);
}

uint vc1Lo(const in VC1U64 a){
  return a.x;
}

uint vc1Hi(const in VC1U64 a){
  return a.y;
}

VC1U64 vc1Add(const in VC1U64 a, const in VC1U64 b){
  uint carry;
  uint lo = uaddCarry(a.x, b.x, carry);
  return uvec2(lo, (a.y + b.y) + carry);
}

VC1U64 vc1Sub(const in VC1U64 a, const in VC1U64 b){
  uint borrow;
  uint lo = usubBorrow(a.x, b.x, borrow);
  return uvec2(lo, (a.y - b.y) - borrow);
}

bool vc1Less(const in VC1U64 a, const in VC1U64 b){
  return (a.y < b.y) || ((a.y == b.y) && (a.x < b.x));
}

VC1U64 vc1ShiftLeft(const in VC1U64 a, const in int s){
  if(s <= 0){
    return a;
  }else if(s >= 64){
    return uvec2(0u);
  }else if(s >= 32){
    return uvec2(0u, a.x << uint(s - 32));
  }else{
    return uvec2(a.x << uint(s), (a.y << uint(s)) | (a.x >> uint(32 - s)));
  }
}

VC1U64 vc1ShiftRight(const in VC1U64 a, const in int s){
  if(s <= 0){
    return a;
  }else if(s >= 64){
    return uvec2(0u);
  }else if(s >= 32){
    return uvec2(a.y >> uint(s - 32), 0u);
  }else{
    return uvec2((a.x >> uint(s)) | (a.y << uint(32 - s)), a.y >> uint(s));
  }
}

VC1U64 vc1MulU32(const in uint a, const in uint b){
  uint hi, lo;
  umulExtended(a, b, hi, lo);
  return uvec2(lo, hi);
}

VC1U64 vc1MulLow(const in VC1U64 a, const in VC1U64 b){
  VC1U64 product = vc1MulU32(a.x, b.x);
  product.y += (a.x * b.y) + (a.y * b.x);
  return product;
}

// Bit by bit from the top, each step with the bit of the numerator flowing in (D=(b-r)-bit; r>=D gives a one and
// r:=r-D, else r:=r+r+bit), so that no step needs a 65th bit
void vc1DivMod(const in VC1U64 a, const in VC1U64 b, out VC1U64 q, out VC1U64 r){
  q = uvec2(0u);
  r = uvec2(0u);
  [[dont_unroll]] for(int bitIndex = 63; bitIndex >= 0; bitIndex--){
    uint numeratorBit = (bitIndex >= 32) ? ((a.y >> uint(bitIndex - 32)) & 1u) : ((a.x >> uint(bitIndex)) & 1u);
    VC1U64 d = vc1Sub(vc1Sub(b, r), uvec2(numeratorBit, 0u));
    q = vc1ShiftLeft(q, 1);
    if(!vc1Less(r, d)){
      r = vc1Sub(r, d);
      q.x |= 1u;
    }else{
      r = vc1Add(vc1Add(r, r), uvec2(numeratorBit, 0u));
    }
  }
}

#endif

// Common to both translations

struct VC1U128 {
  VC1U64 lo;
  VC1U64 hi;
};

// M*2^E with |M| < 2^62 and, unless zero, the leading one of |M| at bit 61 (zero is M=0, E=0); M signed
struct VC1Mantissa {
  VC1U64 m;
  int e;
};

VC1U64 vc1Zero(){
  return vc1Make(0u, 0u);
}

VC1U64 vc1FromUint(const in uint value){
  return vc1Make(value, 0u);
}

VC1U64 vc1FromInt(const in int value){
  return vc1Make(uint(value), (value < 0) ? 0xffffffffu : 0u);
}

bool vc1IsZero(const in VC1U64 a){
  return (vc1Lo(a) | vc1Hi(a)) == 0u;
}

bool vc1Equal(const in VC1U64 a, const in VC1U64 b){
  return (vc1Lo(a) == vc1Lo(b)) && (vc1Hi(a) == vc1Hi(b));
}

bool vc1IsNegative(const in VC1U64 a){
  return (vc1Hi(a) & 0x80000000u) != 0u;
}

VC1U64 vc1Negate(const in VC1U64 a){
  return vc1Sub(vc1Zero(), a);
}

VC1U64 vc1Or(const in VC1U64 a, const in VC1U64 b){
  return vc1Make(vc1Lo(a) | vc1Lo(b), vc1Hi(a) | vc1Hi(b));
}

// Signed a < b
bool vc1LessSigned(const in VC1U64 a, const in VC1U64 b){
  bool negativeA = vc1IsNegative(a);
  bool negativeB = vc1IsNegative(b);
  return (negativeA != negativeB) ? negativeA : vc1Less(a, b);
}

// Saturation: never the smallest signed value of 64 bits (it becomes -(2^63-1))
VC1U64 vc1Saturate64(const in VC1U64 a){
  return ((vc1Lo(a) == 0u) && (vc1Hi(a) == 0x80000000u)) ? vc1Make(1u, 0x80000000u) : a;
}

// The magnitude of a signed value after the saturation above
VC1U64 vc1Magnitude(const in VC1U64 a){
  return vc1IsNegative(a) ? vc1Negate(vc1Saturate64(a)) : a;
}

// A signed value of 64 bits saturated to +-(2^31-1)
int vc1Saturate32(const in VC1U64 a){
  VC1U64 magnitude = vc1Magnitude(a);
  bool beyond = (vc1Hi(magnitude) != 0u) || (vc1Lo(magnitude) > 2147483647u);
  if(vc1IsNegative(a)){
    return beyond ? -2147483647 : -int(vc1Lo(magnitude));
  }else{
    return beyond ? 2147483647 : int(vc1Lo(magnitude));
  }
}

// The bit length of an unsigned value (0 for zero)
int vc1BitLength(const in VC1U64 a){
  return (vc1Hi(a) != 0u) ? (findMSB(vc1Hi(a)) + 33) : (findMSB(vc1Lo(a)) + 1);
}

// value/divisor rounded half away from zero (divisor > 0 signed, else zero)
VC1U64 vc1DivRound(const in VC1U64 value, const in VC1U64 divisor){
  if(vc1IsNegative(divisor) || vc1IsZero(divisor)){
    return vc1Zero();
  }
  VC1U64 quotient, remainder;
  vc1DivMod(vc1Magnitude(value), divisor, quotient, remainder);
  if(!vc1Less(remainder, vc1Sub(divisor, remainder))){
    quotient = vc1Add(quotient, vc1FromUint(1u));
  }
  return vc1IsNegative(value) ? vc1Negate(quotient) : quotient;
}

// value*2^-shift rounded half away from zero, through sign and magnitude (shift 0..63; 64 and more give 0)
VC1U64 vc1ShiftRightRound(const in VC1U64 value, const in int shift){
  if(shift <= 0){
    return value;
  }
  if(shift >= 64){
    return vc1Zero();
  }
  VC1U64 magnitude = vc1Magnitude(value);
  VC1U64 quotient = vc1ShiftRight(magnitude, shift);
  VC1U64 remainder = vc1Sub(magnitude, vc1ShiftLeft(quotient, shift));
  if(!vc1Less(remainder, vc1ShiftLeft(vc1FromUint(1u), shift - 1))){
    quotient = vc1Add(quotient, vc1FromUint(1u));
  }
  return vc1IsNegative(value) ? vc1Negate(quotient) : quotient;
}

// 128 bits

VC1U128 vc1U128(const in VC1U64 hi, const in VC1U64 lo){
  return VC1U128(lo, hi);
}

int vc1U128Compare(const in VC1U128 a, const in VC1U128 b){
  if(vc1Less(a.hi, b.hi)){
    return -1;
  }else if(vc1Less(b.hi, a.hi)){
    return 1;
  }else if(vc1Less(a.lo, b.lo)){
    return -1;
  }else if(vc1Less(b.lo, a.lo)){
    return 1;
  }else{
    return 0;
  }
}

VC1U128 vc1U128Add(const in VC1U128 a, const in VC1U128 b){
  VC1U128 result;
  result.lo = vc1Add(a.lo, b.lo);
  result.hi = vc1Add(a.hi, b.hi);
  if(vc1Less(result.lo, a.lo)){
    result.hi = vc1Add(result.hi, vc1FromUint(1u));
  }
  return result;
}

VC1U128 vc1U128Sub(const in VC1U128 a, const in VC1U128 b){
  VC1U128 result;
  result.lo = vc1Sub(a.lo, b.lo);
  result.hi = vc1Sub(a.hi, b.hi);
  if(vc1Less(a.lo, b.lo)){
    result.hi = vc1Sub(result.hi, vc1FromUint(1u));
  }
  return result;
}

// 64x64 to 128 bits from four products of 32 bits
VC1U128 vc1U128Mul64(const in VC1U64 a, const in VC1U64 b){
  VC1U64 p00 = vc1MulU32(vc1Lo(a), vc1Lo(b));
  VC1U64 p01 = vc1MulU32(vc1Lo(a), vc1Hi(b));
  VC1U64 p10 = vc1MulU32(vc1Hi(a), vc1Lo(b));
  VC1U64 p11 = vc1MulU32(vc1Hi(a), vc1Hi(b));
  VC1U64 middle = vc1Add(vc1Add(vc1FromUint(vc1Hi(p00)), vc1FromUint(vc1Lo(p01))), vc1FromUint(vc1Lo(p10)));
  VC1U128 result;
  result.lo = vc1Make(vc1Lo(p00), vc1Lo(middle));
  result.hi = vc1Add(vc1Add(vc1Add(p11, vc1FromUint(vc1Hi(p01))), vc1FromUint(vc1Hi(p10))), vc1FromUint(vc1Hi(middle)));
  return result;
}

VC1U128 vc1U128ShiftLeft(const in VC1U128 a, const in int shift){
  if(shift <= 0){
    return a;
  }else if(shift >= 128){
    return VC1U128(vc1Zero(), vc1Zero());
  }else if(shift >= 64){
    return VC1U128(vc1Zero(), vc1ShiftLeft(a.lo, shift - 64));
  }else{
    return VC1U128(vc1ShiftLeft(a.lo, shift), vc1Or(vc1ShiftLeft(a.hi, shift), vc1ShiftRight(a.lo, 64 - shift)));
  }
}

VC1U128 vc1U128ShiftRight(const in VC1U128 a, const in int shift){
  if(shift <= 0){
    return a;
  }else if(shift >= 128){
    return VC1U128(vc1Zero(), vc1Zero());
  }else if(shift >= 64){
    return VC1U128(vc1ShiftRight(a.hi, shift - 64), vc1Zero());
  }else{
    return VC1U128(vc1Or(vc1ShiftRight(a.lo, shift), vc1ShiftLeft(a.hi, 64 - shift)), vc1ShiftRight(a.hi, shift));
  }
}

uint vc1U128Bit(const in VC1U128 a, const in int bitIndex){
  if(bitIndex >= 96){
    return (vc1Hi(a.hi) >> uint(bitIndex - 96)) & 1u;
  }else if(bitIndex >= 64){
    return (vc1Lo(a.hi) >> uint(bitIndex - 64)) & 1u;
  }else if(bitIndex >= 32){
    return (vc1Hi(a.lo) >> uint(bitIndex - 32)) & 1u;
  }else{
    return (vc1Lo(a.lo) >> uint(bitIndex)) & 1u;
  }
}

bool vc1U128IsZero(const in VC1U128 a){
  return vc1IsZero(a.hi) && vc1IsZero(a.lo);
}

int vc1U128BitLength(const in VC1U128 a){
  return vc1IsZero(a.hi) ? vc1BitLength(a.lo) : (vc1BitLength(a.hi) + 64);
}

VC1U128 vc1U128FromUint(const in uint value){
  return VC1U128(vc1FromUint(value), vc1Zero());
}

// The long division of numerator by divisor (divisor not zero, else both zero) over the bits of the numerator from the
// top, each step with the bit b flowing in: D=(N-r)-b; r>=D gives a one and r:=r-D, else r:=r+r+b
void vc1U128DivMod(const in VC1U128 numerator, const in VC1U128 divisor, out VC1U128 quotient, out VC1U128 remainder){
  VC1U128 r = VC1U128(vc1Zero(), vc1Zero());
  VC1U128 q = VC1U128(vc1Zero(), vc1Zero());
  if(!vc1U128IsZero(divisor)){
    [[dont_unroll]] for(int bitIndex = 127; bitIndex >= 0; bitIndex--){
      uint numeratorBit = vc1U128Bit(numerator, bitIndex);
      VC1U128 d = vc1U128Sub(vc1U128Sub(divisor, r), vc1U128FromUint(numeratorBit));
      q = vc1U128ShiftLeft(q, 1);
      if(vc1U128Compare(r, d) >= 0){
        r = vc1U128Sub(r, d);
        q.lo = vc1Or(q.lo, vc1FromUint(1u));
      }else{
        r = vc1U128Add(vc1U128Add(r, r), vc1U128FromUint(numeratorBit));
      }
    }
  }
  quotient = q;
  remainder = r;
}

// remainder/divisor for 0<=remainder<divisor as bits more bits (b=0 at each step), rounded half up by r>=N-r at the end
VC1U64 vc1U128FractionBits(const in VC1U128 remainder, const in VC1U128 divisor, const in int bits){
  VC1U64 result = vc1Zero();
  VC1U128 r = remainder;
  [[dont_unroll]] for(int index = 1; index <= bits; index++){
    VC1U128 d = vc1U128Sub(divisor, r);
    result = vc1ShiftLeft(result, 1);
    if(vc1U128Compare(r, d) >= 0){
      r = vc1U128Sub(r, d);
      result = vc1Or(result, vc1FromUint(1u));
    }else{
      r = vc1U128Add(r, r);
    }
  }
  if(vc1U128Compare(r, vc1U128Sub(divisor, r)) >= 0){
    result = vc1Add(result, vc1FromUint(1u));
  }
  return result;
}

// The parameter of a capsule: z/n clamped to [0,1] as Q30 (n<=0 or z<=0 gives 0, z>=n gives 2^30), both signed
VC1U64 vc1ClampedQ30(const in VC1U64 z, const in VC1U64 n){
  if(vc1IsNegative(n) || vc1IsZero(n) || vc1IsNegative(z) || vc1IsZero(z)){
    return vc1Zero();
  }else if(!vc1Less(z, n)){
    return vc1FromUint(1u << 30);
  }else{
    return vc1U128FractionBits(VC1U128(z, vc1Zero()), VC1U128(n, vc1Zero()), 30);
  }
}

// Mantissas

VC1Mantissa vc1MantissaZero(){
  return VC1Mantissa(vc1Zero(), 0);
}

// A magnitude of up to 128 bits normalized to the leading one at bit 61, rounded half away from zero once where bits go
// (a carry to 2^62 halves it again, exact)
VC1Mantissa vc1MantissaFromU128(const in VC1U128 value, const in bool negative, const in int exponent){
  if(vc1U128IsZero(value)){
    return vc1MantissaZero();
  }
  int shift = vc1U128BitLength(value) - 62;
  VC1U64 magnitude;
  if(shift > 0){
    VC1U128 shifted = vc1U128ShiftRight(value, shift);
    VC1U128 remainder = vc1U128Sub(value, vc1U128ShiftLeft(shifted, shift));
    VC1U128 halfStep = vc1U128ShiftLeft(vc1U128FromUint(1u), shift - 1);
    magnitude = shifted.lo;
    if(vc1U128Compare(remainder, halfStep) >= 0){
      magnitude = vc1Add(magnitude, vc1FromUint(1u));
    }
    if(vc1Equal(magnitude, vc1Make(0u, 0x40000000u))){
      magnitude = vc1Make(0u, 0x20000000u);
      shift++;
    }
  }else{
    magnitude = vc1U128ShiftLeft(value, -shift).lo;
  }
  return VC1Mantissa(negative ? vc1Negate(magnitude) : magnitude, exponent + shift);
}

VC1Mantissa vc1MantissaFromInt64(const in VC1U64 value, const in int exponent){
  return vc1MantissaFromU128(VC1U128(vc1Magnitude(value), vc1Zero()), vc1IsNegative(value), exponent);
}

// The exact product of 124 bits rounded once to 62
VC1Mantissa vc1MantissaMul(const in VC1Mantissa a, const in VC1Mantissa b){
  if(vc1IsZero(a.m) || vc1IsZero(b.m)){
    return vc1MantissaZero();
  }
  VC1U128 product = vc1U128Mul64(vc1Magnitude(a.m), vc1Magnitude(b.m));
  return vc1MantissaFromU128(product, vc1IsNegative(a.m) != vc1IsNegative(b.m), a.e + b.e);
}

VC1Mantissa vc1MantissaNegate(const in VC1Mantissa a){
  return VC1Mantissa(vc1Negate(a.m), a.e);
}

// The sum after aligning the exponents: the smaller one shifted right with rounding, the sum in 64 bits (each below
// 2^62), then normalized
VC1Mantissa vc1MantissaAdd(const in VC1Mantissa a, const in VC1Mantissa b){
  if(vc1IsZero(a.m)){
    return b;
  }
  if(vc1IsZero(b.m)){
    return a;
  }
  VC1Mantissa larger = (a.e >= b.e) ? a : b;
  VC1Mantissa smaller = (a.e >= b.e) ? b : a;
  VC1U64 sum = vc1Add(larger.m, vc1ShiftRightRound(smaller.m, larger.e - smaller.e));
  if(vc1IsNegative(sum)){
    return vc1MantissaFromU128(VC1U128(vc1Negate(sum), vc1Zero()), true, larger.e);
  }else{
    return vc1MantissaFromU128(VC1U128(sum, vc1Zero()), false, larger.e);
  }
}

VC1Mantissa vc1MantissaSub(const in VC1Mantissa a, const in VC1Mantissa b){
  return vc1MantissaAdd(a, vc1MantissaNegate(b));
}

// Division of normalized mantissas by a variable shift with exactly one rounding: s=61 where Z>=N, else 62;
// q,r=divmod(Z<<s,N); M=q+[r>=N-r]; E=Ez-En-s; a carry to 2^62 halves it again
VC1Mantissa vc1MantissaDiv(const in VC1Mantissa a, const in VC1Mantissa b){
  if(vc1IsZero(a.m) || vc1IsZero(b.m)){
    return vc1MantissaZero();
  }
  VC1U128 z = VC1U128(vc1Magnitude(a.m), vc1Zero());
  VC1U128 n = VC1U128(vc1Magnitude(b.m), vc1Zero());
  int s = (vc1U128Compare(z, n) >= 0) ? 61 : 62;
  VC1U128 q, r;
  vc1U128DivMod(vc1U128ShiftLeft(z, s), n, q, r);
  VC1U64 magnitude = q.lo;
  if(vc1U128Compare(r, vc1U128Sub(n, r)) >= 0){
    magnitude = vc1Add(magnitude, vc1FromUint(1u));
  }
  int e = (a.e - b.e) - s;
  if(vc1Equal(magnitude, vc1Make(0u, 0x40000000u))){
    magnitude = vc1Make(0u, 0x20000000u);
    e++;
  }
  return VC1Mantissa((vc1IsNegative(a.m) != vc1IsNegative(b.m)) ? vc1Negate(magnitude) : magnitude, e);
}

int vc1MantissaCompare(const in VC1Mantissa a, const in VC1Mantissa b){
  VC1Mantissa difference = vc1MantissaSub(a, b);
  return vc1IsNegative(difference.m) ? -1 : (vc1IsZero(difference.m) ? 0 : 1);
}

// Floor square roots, bit by bit

VC1U64 vc1ISqrt64(const in VC1U64 value){
  VC1U64 remainder = value;
  VC1U64 root = vc1Zero();
  VC1U64 bitValue = vc1Make(0u, 0x40000000u);
  while(vc1Less(value, bitValue)){
    bitValue = vc1ShiftRight(bitValue, 2);
  }
  while(!vc1IsZero(bitValue)){
    VC1U64 sum = vc1Add(root, bitValue);
    if(!vc1Less(remainder, sum)){
      remainder = vc1Sub(remainder, sum);
      root = vc1Add(vc1ShiftRight(root, 1), bitValue);
    }else{
      root = vc1ShiftRight(root, 1);
    }
    bitValue = vc1ShiftRight(bitValue, 2);
  }
  return root;
}

VC1U64 vc1ISqrt128(const in VC1U128 value){
  VC1U128 remainder = value;
  VC1U128 root = VC1U128(vc1Zero(), vc1Zero());
  VC1U128 bitValue = VC1U128(vc1Zero(), vc1Make(0u, 0x40000000u));
  while(vc1U128Compare(bitValue, value) > 0){
    bitValue = vc1U128ShiftRight(bitValue, 2);
  }
  while(!vc1U128IsZero(bitValue)){
    VC1U128 sum = vc1U128Add(root, bitValue);
    if(vc1U128Compare(remainder, sum) >= 0){
      remainder = vc1U128Sub(remainder, sum);
      root = vc1U128Add(vc1U128ShiftRight(root, 1), bitValue);
    }else{
      root = vc1U128ShiftRight(root, 1);
    }
    bitValue = vc1U128ShiftRight(bitValue, 2);
  }
  return root.lo;
}

// The rule of the smallest magnitude: a composed value of less than 10 um in magnitude is always +10 um
VC1U64 vc1ZeroRule(const in VC1U64 micrometers){
  return vc1Less(vc1Magnitude(micrometers), vc1FromUint(10u)) ? vc1FromUint(10u) : micrometers;
}

// A value in micrometers as a stored sample: divided by 250 with the rounding above, saturated to +-32767
int vc1EncodeSample(const in VC1U64 micrometers){
  VC1U64 value = vc1DivRound(micrometers, vc1FromUint(250u));
  if(vc1LessSigned(vc1FromInt(32767), value)){
    return 32767;
  }else if(vc1LessSigned(value, vc1FromInt(-32767))){
    return -32767;
  }else{
    return int(vc1Lo(value));
  }
}

// The alias test of a neighbor of the fit: 100*S*Hd^2 < Hn^2 in 128 bits
bool vc1NeighborIsAlias(const in VC1U64 square, const in VC1U64 hn, const in VC1U64 hd){
  VC1U128 left = vc1U128Mul64(vc1MulLow(square, vc1FromUint(100u)), vc1MulLow(hd, hd));
  VC1U128 right = vc1U128Mul64(hn, hn);
  return vc1U128Compare(left, right) < 0;
}

// The normalized weight of a neighbor of the fit: q=Smin/Si as Q30 (rounded half up), then round(q*q*2^-30)
VC1U64 vc1NormalizedWeight(const in VC1U64 sMin, const in VC1U64 si){
  if(vc1IsNegative(si) || vc1IsZero(si)){
    return vc1Zero();
  }
  VC1U64 q;
  if(!vc1LessSigned(sMin, si)){
    q = vc1FromUint(1u << 30);
  }else{
    q = vc1U128FractionBits(VC1U128(sMin, vc1Zero()), VC1U128(si, vc1Zero()), 30);
  }
  return vc1ShiftRightRound(vc1MulLow(q, q), 30);
}

// Sine and cosine of an angle in [0, a quarter turn] (a quarter turn is 2^30) as Q30: mirrored into the first eighth,
// fixed Taylor polynomials in Q30 (Horner, each step rounded), mirrored back
void vc1SinCosQ30(const in VC1U64 turnValue, out VC1U64 sinValue, out VC1U64 cosValue){
  const int sinCoefficients[6] = int[6](1073741824, -178956971, 8947849, -213044, 2959, -27);
  const int cosCoefficients[7] = int[7](1073741824, -536870912, 44739243, -1491308, 26631, -296, 2);
  VC1U64 quarter = vc1FromUint(1u << 30);
  VC1U64 eighth = vc1FromUint(1u << 29);
  VC1U64 turn = vc1IsNegative(turnValue) ? vc1Zero() : (vc1LessSigned(quarter, turnValue) ? quarter : turnValue);
  bool mirrored = vc1LessSigned(eighth, turn);
  if(mirrored){
    turn = vc1Sub(quarter, turn);
  }
  VC1U64 angle = vc1ShiftRightRound(vc1MulLow(turn, vc1FromUint(1686629713u)), 30);
  VC1U64 square = vc1ShiftRightRound(vc1MulLow(angle, angle), 30);
  VC1U64 s = vc1FromInt(sinCoefficients[5]);
  [[dont_unroll]] for(int index = 4; index >= 0; index--){
    s = vc1Add(vc1FromInt(sinCoefficients[index]), vc1ShiftRightRound(vc1MulLow(s, square), 30));
  }
  s = vc1ShiftRightRound(vc1MulLow(s, angle), 30);
  VC1U64 c = vc1FromInt(cosCoefficients[6]);
  [[dont_unroll]] for(int index = 5; index >= 0; index--){
    c = vc1Add(vc1FromInt(cosCoefficients[index]), vc1ShiftRightRound(vc1MulLow(c, square), 30));
  }
  if(mirrored){
    sinValue = c;
    cosValue = s;
  }else{
    sinValue = s;
    cosValue = c;
  }
}

// The magnitude of a signed value (not the smallest one)
VC1U64 vc1Abs(const in VC1U64 a){
  return vc1IsNegative(a) ? vc1Negate(a) : a;
}

// The direction of a column as Q30: the unsigned octahedral equal-area mapping of the volume, the last column and row
// half a column inwards, normalized by the floor square root and a rounded division
void vc1ColumnDirectionQ30(const in int columnX, const in int columnY, const in int resolution, out VC1U64 x, out VC1U64 y, out VC1U64 z){
  int u2 = (columnX * 2) - ((columnX == (resolution - 1)) ? 1 : 0);
  int v2 = (columnY * 2) - ((columnY == (resolution - 1)) ? 1 : 0);
  int denominator = resolution * 2;
  int signedU = (u2 * 2) - denominator;
  int signedV = (v2 * 2) - denominator;
  int absU = abs(signedU);
  int absV = abs(signedV);
  int d = denominator - (absU + absV);
  int r = denominator - abs(d);
  VC1U64 turn = vc1Zero();
  if(r != 0){
    turn = vc1DivRound(vc1MulLow(vc1FromInt((absV - absU) + r), vc1FromUint(1u << 29)), vc1FromInt(r));
  }
  VC1U64 sinValue, cosValue;
  vc1SinCosQ30(turn, sinValue, cosValue);
  VC1U64 one = vc1FromUint(1u << 30);
  VC1U64 rq = vc1DivRound(vc1MulLow(vc1FromInt(r), one), vc1FromInt(denominator));
  VC1U64 r2 = vc1ShiftRightRound(vc1MulLow(rq, rq), 30);
  VC1U64 root = vc1ISqrt64(vc1ShiftLeft(vc1Sub(vc1FromUint(2u << 30), r2), 30));
  VC1U64 f = vc1ShiftRightRound(vc1MulLow(rq, root), 30);
  VC1U64 vx = vc1ShiftRightRound(vc1MulLow(cosValue, f), 30);
  VC1U64 vy = vc1ShiftRightRound(vc1MulLow(sinValue, f), 30);
  VC1U64 vz = vc1Sub(one, r2);
  if(signedU < 0){
    vx = vc1Negate(vx);
  }
  if(signedV < 0){
    vy = vc1Negate(vy);
  }
  if(d < 0){
    vz = vc1Negate(vz);
  }
  VC1U64 lengthValue = vc1ISqrt64(vc1Add(vc1Add(vc1MulLow(vx, vx), vc1MulLow(vy, vy)), vc1MulLow(vz, vz)));
  if(vc1IsZero(lengthValue)){
    x = vc1Zero();
    y = vc1Zero();
    z = one;
  }else{
    x = vc1DivRound(vc1ShiftLeft(vx, 30), lengthValue);
    y = vc1DivRound(vc1ShiftLeft(vy, 30), lengthValue);
    z = vc1DivRound(vc1ShiftLeft(vz, 30), lengthValue);
  }
}

// The radius of a level in micrometers: bottom+round(level*span/intervals)
VC1U64 vc1LevelRadiusMicrometers(const in VC1U64 level, const in VC1U64 bottom, const in VC1U64 span, const in VC1U64 intervals){
  return vc1Add(bottom, vc1DivRound(vc1MulLow(level, span), intervals));
}

// A component of a direction in Q30 times a length in micrometers, rounded: micrometers
VC1U64 vc1ScaleQ30(const in VC1U64 direction, const in VC1U64 micrometers){
  return vc1ShiftRightRound(vc1MulLow(direction, micrometers), 30);
}

// The squared distance (square micrometers) of a point from a segment (all in micrometers), through the point of the
// segment at the parameter vc1ClampedQ30 of the projection, each component rounded
VC1U64 vc1SegmentDistanceSquared(const in VC1U64 px, const in VC1U64 py, const in VC1U64 pz,
                                 const in VC1U64 ax, const in VC1U64 ay, const in VC1U64 az,
                                 const in VC1U64 bx, const in VC1U64 by, const in VC1U64 bz){
  VC1U64 ex = vc1Sub(bx, ax);
  VC1U64 ey = vc1Sub(by, ay);
  VC1U64 ez = vc1Sub(bz, az);
  VC1U64 t = vc1ClampedQ30(vc1Add(vc1Add(vc1MulLow(vc1Sub(px, ax), ex), vc1MulLow(vc1Sub(py, ay), ey)), vc1MulLow(vc1Sub(pz, az), ez)),
                           vc1Add(vc1Add(vc1MulLow(ex, ex), vc1MulLow(ey, ey)), vc1MulLow(ez, ez)));
  VC1U64 dx = vc1Sub(px, vc1Add(ax, vc1ShiftRightRound(vc1MulLow(ex, t), 30)));
  VC1U64 dy = vc1Sub(py, vc1Add(ay, vc1ShiftRightRound(vc1MulLow(ey, t), 30)));
  VC1U64 dz = vc1Sub(pz, vc1Add(az, vc1ShiftRightRound(vc1MulLow(ez, t), 30)));
  return vc1Add(vc1Add(vc1MulLow(dx, dx), vc1MulLow(dy, dy)), vc1MulLow(dz, dz));
}

#endif // PLANET_VOLUME_VC1_GLSL
