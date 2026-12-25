#ifndef PLANET_VOLUME_PUSH_GLSL
#define PLANET_VOLUME_PUSH_GLSL

#extension GL_EXT_control_flow_attributes : enable

// The weighted quadratic fit for Push, matching VCPushDistance. Keep the matrix loops dynamic:
// unrolling them duplicates the multiword arithmetic for every element and for every stage.
int vcPushIndex(const in int row, const in int column){
  return ((row < 3) ? (row * 10) : ((row < 6) ? ((row * 7) + 6) : ((row * 4) + 21))) + column;
}

ivec3 vcPushNeighbor(const in ivec3 s, const in int index){
  return s + ivec3((index % 5) - 2, ((index / 5) % 5) - 2, (index / 25) - 1);
}

VC1U64 vcPushSquare(const in ivec3 offset){
  uvec3 d = uvec3(abs(offset));
  return vc1Add(vc1Add(vc1MulU32(d.x, d.x), vc1MulU32(d.y, d.y)), vc1MulU32(d.z, d.z));
}

bool vcPushDistance(const in ivec3 s, const in int value, const in int limit, out int distanceToSurface){
  distanceToSurface = 0;
  if((stroke.micrometers.w <= 0) || (stroke.micrometerLevels.x <= 0) || (stroke.micrometerLevels.x > 65536)){
    return false;
  }
  VC1U64 hn = vc1FromInt(stroke.micrometers.w);
  VC1U64 hd = vc1FromInt(stroke.micrometerLevels.x);
  // Factor vcPosition into 25 directions and three radii. Round the final scaling at each level.
  ivec3 radii;
  [[dont_unroll]] for(int layer = 0; layer < 3; layer++){
    radii[layer] = vcLevel(stroke, s.z + layer - 1);
  }
  ivec3 offsets[75];
  [[dont_unroll]] for(int i = 0; i < 25; i++){
    ivec3 direction = vcDirection(stroke, vcPushNeighbor(s, i).xy);
    [[dont_unroll]] for(int layer = 0; layer < 3; layer++){
      offsets[i + (layer * 25)] = vcScale(direction, radii[layer], 1073741824);
    }
  }
  ivec3 origin = offsets[37];
  bool haveNeighbor = false;
  VC1U64 sMin = vc1Zero();
  int maxOffset = 0;
  [[dont_unroll]] for(int i = 0; i < 75; i++){
    ivec3 delta = offsets[i] - origin;
    VC1U64 square = vcPushSquare(delta);
    if(vc1NeighborIsAlias(square, hn, hd)){
      offsets[i] = ivec3(0);
      continue;
    }
    offsets[i] = delta;
    if(!haveNeighbor || vc1Less(square, sMin)){
      sMin = square;
    }
    haveNeighbor = true;
    ivec3 d = abs(delta);
    maxOffset = max(maxOffset, max(d.x, max(d.y, d.z)));
  }
  if(!haveNeighbor){
    return false;
  }

  // The least e with max(|delta|)/h < 2^e, without rounding h to whole micrometers.
  VC1U64 maximum = vc1MulU32(uint(maxOffset), uint(stroke.micrometerLevels.x));
  VC1U64 scale = hn;
  int power = 0;
  while(!vc1Less(maximum, scale)){
    scale = vc1Add(scale, scale);
    power++;
  }
  while(vc1Less(vc1Add(maximum, maximum), scale)){
    maximum = vc1Add(maximum, maximum);
    hd = vc1Add(hd, hd);
    power--;
  }

  // Share the quotient across the fit. With 32 guard bits and d < 2^31, truncation leaves
  // a remainder below 1.5 * scale (see VCPushDistance). Only its low 64 bits are needed.
  VC1U128 reciprocal, unusedRemainder;
  vc1U128DivMod(vc1U128ShiftLeft(VC1U128(hd, vc1Zero()), 62), VC1U128(scale, vc1Zero()), reciprocal, unusedRemainder);

  // G, S, M and the right hand side. Each row stores its full diagonal block and all blocks
  // to the right of that block. The row strides are 10, 7 and 4. Start with the upper triangle.
  VC1U128 accumulators[63];
  [[dont_unroll]] for(int i = 0; i < 63; i++){
    accumulators[i] = vc1U128FromUint(0u);
  }
  [[dont_unroll]] for(int i = 0; i < 75; i++){
    ivec3 delta = offsets[i];
    if(all(equal(delta, ivec3(0)))){
      continue;
    }
    VC1U64 weight = vc1NormalizedWeight(sMin, vcPushSquare(delta));
    if(vc1IsZero(weight)){
      continue;
    }
    VC1U64 basis[10];
    [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
      VC1U64 d = vc1FromInt(abs(delta[axis]));
      VC1U64 component = vc1FromUint(vc1Hi(vc1MulLow(d, reciprocal.lo)));
      VC1U64 remainder = vc1Sub(vc1ShiftLeft(vc1MulLow(d, hd), 30), vc1MulLow(component, scale));
      if(!vc1Less(vc1Add(remainder, remainder), scale)){
        component = vc1Add(component, vc1FromUint(1u));
      }
      basis[axis] = (delta[axis] < 0) ? vc1Negate(component) : component;
    }
    [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
      basis[3 + axis] = vc1ShiftRightRound(vc1MulLow(basis[axis], basis[axis]), 31);
      basis[6 + axis] = vc1ShiftRightRound(vc1MulLow(basis[axis], basis[(axis + 1) % 3]), 30);
    }
    basis[9] = vc1Sub(vc1FromInt(vcValue(stroke, vcPushNeighbor(s, i))), vc1FromInt(value));
    // Keep all 90 fractional bits (60 on the right) until the last neighbor has contributed.
    [[dont_unroll]] for(int row = 0; row < 9; row++){
      VC1U64 weighted = vc1MulLow(weight, basis[row]);
      [[dont_unroll]] for(int column = row; column <= 9; column++){
        int item = vcPushIndex(row, column);
        // Even the difference of two signed 32-bit samples fits in 32 bits of magnitude.
        VC1U128 product = vc1U128Mul64(vc1Magnitude(weighted), vc1FromUint(vc1Lo(vc1Magnitude(basis[column]))));
        if(vc1IsNegative(weighted) != vc1IsNegative(basis[column])){
          accumulators[item] = vc1U128Sub(accumulators[item], product);
        }else{
          accumulators[item] = vc1U128Add(accumulators[item], product);
        }
      }
    }
  }
  hd = vc1FromInt(stroke.micrometerLevels.x);
  VC1Mantissa normalMatrix[63];
  [[dont_unroll]] for(int row = 0; row < 9; row++){
    [[dont_unroll]] for(int column = row; column <= 9; column++){
      int item = vcPushIndex(row, column);
      VC1U128 total = accumulators[item];
      bool negative = vc1IsNegative(total.hi);
      if(negative){
        total = vc1U128Sub(vc1U128FromUint(0u), total);
      }
      normalMatrix[item] = vc1MantissaFromU128(total, negative, (column == 9) ? -60 : -90);
      if((column > row) && ((column / 3) == (row / 3))){
        normalMatrix[vcPushIndex(column, row)] = normalMatrix[item];
      }
    }
  }

  // The rank threshold is 10^-12 times the cube of the weight factor k = (Smin / h^2)^2.
  VC1Mantissa k = vc1MantissaDiv(vc1MantissaFromU128(vc1U128Mul64(sMin, vc1MulLow(hd, hd)), false, 0),
                                  vc1MantissaFromU128(vc1U128Mul64(hn, hn), false, 0));
  k = vc1MantissaMul(k, k);
  VC1Mantissa threshold = VC1Mantissa(vc1Make(0x5bd42233u, 0x232f3302u), -101);
  threshold = vc1MantissaMul(threshold, vc1MantissaMul(vc1MantissaMul(k, k), k));

  // Eliminate M, then S, then solve for G. The inverse uses the same cyclic cofactors and
  // first-row expansion of the determinant as the CPU. Every dot product proceeds from 0 to 2.
  VC1Mantissa adjugate[9];
  [[dont_unroll]] for(int stage = 2; stage >= 0; stage--){
    int pivot = stage * 3;
    [[dont_unroll]] for(int row = 0; row < 3; row++){
      int c1 = pivot + ((row + 1) % 3);
      int c2 = pivot + ((row + 2) % 3);
      [[dont_unroll]] for(int column = 0; column < 3; column++){
        int r1 = pivot + ((column + 1) % 3);
        int r2 = pivot + ((column + 2) % 3);
        adjugate[(row * 3) + column] = vc1MantissaSub(
          vc1MantissaMul(normalMatrix[vcPushIndex(r1, c1)], normalMatrix[vcPushIndex(r2, c2)]),
          vc1MantissaMul(normalMatrix[vcPushIndex(r1, c2)], normalMatrix[vcPushIndex(r2, c1)]));
      }
    }
    VC1Mantissa det = vc1MantissaZero();
    [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
      det = vc1MantissaAdd(det, vc1MantissaMul(normalMatrix[vcPushIndex(pivot, pivot + axis)], adjugate[axis * 3]));
    }
    VC1Mantissa factor = threshold;
    factor.e -= ((pivot == 0) ? 6 : 12) * power;
    if(vc1MantissaCompare(det, factor) < 0){
      return false;
    }
    factor = vc1MantissaDiv(VC1Mantissa(vc1Make(0u, 0x20000000u), -61), det);
    [[dont_unroll]] for(int i = 0; i < 9; i++){
      adjugate[i] = vc1MantissaMul(adjugate[i], factor);
    }
    [[dont_unroll]] for(int row = 0; row < pivot; row++){
      VC1Mantissa byBlock[3];
      [[dont_unroll]] for(int column = 0; column < 3; column++){
        VC1Mantissa sum = vc1MantissaZero();
        [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
          VC1Mantissa term = vc1MantissaMul(normalMatrix[vcPushIndex(row, pivot + axis)], adjugate[(axis * 3) + column]);
          sum = vc1MantissaAdd(sum, term);
        }
        byBlock[column] = sum;
      }
      [[dont_unroll]] for(int column = (row / 3) * 3; column <= pivot; column++){
        VC1Mantissa sum = vc1MantissaZero();
        [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
          int src = (column == pivot) ? vcPushIndex(pivot + axis, 9) : vcPushIndex(column, pivot + axis);
          sum = vc1MantissaAdd(sum, vc1MantissaMul(byBlock[axis], normalMatrix[src]));
        }
        int dst = vcPushIndex(row, (column == pivot) ? 9 : column);
        normalMatrix[dst] = vc1MantissaSub(normalMatrix[dst], sum);
      }
    }
  }

  // Quantize the solved coefficients in micrometers to 30 fractional bits, with no saturation
  // of a large integral part. Align all nonzero mantissas before the 128-bit sum of squares.
  VC1Mantissa gradient[3];
  int commonExponent = -1024;
  [[dont_unroll]] for(int row = 0; row < 3; row++){
    VC1Mantissa sum = vc1MantissaZero();
    [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
      VC1Mantissa term = vc1MantissaMul(adjugate[(row * 3) + axis], normalMatrix[vcPushIndex(axis, 9)]);
      sum = vc1MantissaAdd(sum, term);
    }
    if(sum.e < -30){
      sum = vc1MantissaFromInt64(vc1ShiftRightRound(sum.m, -30 - sum.e), -30);
    }
    gradient[row] = sum;
    if(!vc1IsZero(sum.m)){
      commonExponent = max(commonExponent, sum.e);
    }
  }
  if(commonExponent == -1024){
    return false;
  }
  VC1U128 total = vc1U128FromUint(0u);
  [[dont_unroll]] for(int axis = 0; axis < 3; axis++){
    VC1U64 component = vc1Magnitude(vc1ShiftRightRound(gradient[axis].m, commonExponent - gradient[axis].e));
    total = vc1U128Add(total, vc1U128Mul64(component, component));
  }
  VC1Mantissa magnitude = vc1MantissaFromInt64(vc1ISqrt128(total), commonExponent - power);
  VC1Mantissa levelHeight = vc1MantissaDiv(vc1MantissaFromInt64(hn, 0), vc1MantissaFromInt64(hd, 0));
  magnitude = vc1MantissaDiv(magnitude, levelHeight);
  threshold = VC1Mantissa(vc1Make(0x6bdb1a6du, 0x218def41u), -81);
  if(vc1MantissaCompare(magnitude, threshold) < 0){
    return false;
  }

  // The threshold 10^-6 bounds the numerator shift by 81. Round once to whole micrometers.
  if(magnitude.e <= 0){
    VC1U128 numerator = vc1U128ShiftLeft(vc1U128FromUint(uint(abs(value))), -magnitude.e);
    VC1U128 divisor = VC1U128(magnitude.m, vc1Zero());
    VC1U128 quotient, remainder;
    vc1U128DivMod(numerator, divisor, quotient, remainder);
    if(vc1U128Compare(remainder, vc1U128Sub(divisor, remainder)) >= 0){
      quotient.lo = vc1Add(quotient.lo, vc1FromUint(1u));
    }
    VC1U64 bound = vc1DivRound(vc1MulU32(uint(limit), 999u), vc1FromUint(1000u));
    distanceToSurface = int(vc1Lo(vc1Less(quotient.lo, bound) ? quotient.lo : bound));
    if(value < 0){
      distanceToSurface = -distanceToSurface;
    }
  }
  return true;
}

#endif
