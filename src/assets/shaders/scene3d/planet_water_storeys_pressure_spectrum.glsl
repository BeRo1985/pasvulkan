#ifndef PLANET_WATER_STOREYS_PRESSURE_SPECTRUM_GLSL
#define PLANET_WATER_STOREYS_PRESSURE_SPECTRUM_GLSL

// The spectrum and coefficient recurrence use 46 fractional bits throughout.
// All their ratios here lie in [0,1]. Each digit shifts a remainder of at
// most 59 bits. Rounding is directed outwards for the spectral bounds.
#define WP_UNIT vc1Make(0u, 16384u)
#define WP_HALF vc1Make(0u, 8192u)

VC1U64 wpRatio(VC1U64 n, VC1U64 d, int rounding){
  if(vc1Equal(n, d)){
    return WP_UNIT;
  }
  // Place the quotient bits directly. A shift followed by an add-with-carry
  // here can acquire a spurious carry in the high word on the emulated path.
  uint high = 0u;
  uint low = 0u;
  [[dont_unroll]] for(int bitIndex = 45; bitIndex >= 0; bitIndex--){
    n = vc1ShiftLeft(n, 1);
    if(!vc1Less(n, d)){
      n = vc1Sub(n, d);
      uint digit = 1u << uint(bitIndex & 31);
      if(bitIndex >= 32){
        high |= digit;
      }else{
        low |= digit;
      }
    }
  }
  VC1U64 result = vc1Make(low, high);
  if(((rounding > 0) && !vc1IsZero(n)) || ((rounding == 0) && !vc1Less(n, vc1Sub(d, n)))){
    result = vc1Add(result, vc1FromUint(1u));
  }
  return result;
}

VC1U64 wpProduct(VC1U64 a, VC1U64 b, VC1U64 bias){
  VC1U128 product = vc1U128Add(vc1U128Mul64(a, b), vc1U128(vc1Zero(), bias));
  return vc1Or(vc1ShiftLeft(product.hi, 18), vc1ShiftRight(product.lo, 46));
}

// Smallest cycle length for which twice the upper bound on the error is at
// most one thousandth. The two roots are rounded in opposite directions.
uint wpCycleLength(VC1U64 lower, VC1U64 upper){
  if(vc1Equal(lower, upper)){
    return 1u;
  }
  VC1U64 l = vc1ISqrt128(vc1U128ShiftLeft(vc1U128(vc1Zero(), lower), 46));
  VC1U128 square = vc1U128ShiftLeft(vc1U128(vc1Zero(), upper), 46);
  VC1U64 h = vc1ISqrt128(square);
  if(vc1U128Compare(vc1U128Mul64(h, h), square) < 0){
    h = vc1Add(h, vc1FromUint(1u));
  }
  VC1U64 rate = wpRatio(vc1Sub(h, l), vc1Add(h, l), 1);
  VC1U64 power = rate;
  uint count = 1u;
  [[dont_unroll]] while((count < 1024u) && vc1Less(WP_UNIT, vc1MulLow(vc1FromUint(2000u), power))){
    power = wpProduct(power, rate, vc1Sub(WP_UNIT, vc1FromUint(1u)));
    count++;
  }
  return count;
}

#endif
