#ifndef PLANET_VOLUME_MASK_GLSL
#define PLANET_VOLUME_MASK_GLSL

// The integer twin of GetVolumeMask. Use the original column index, including the inset of
// the last row and column, without a round trip through a direction. The weights on both
// volume grids are exact with 11 fractional bits per axis.
void vcMask(const in VolumeStroke stroke, const in ivec2 column, out int distanceMicrometers, out int coverage){
  const int one = 2048;
  const int area = one * one;
  const uint sphereSideQ29 = 1903157831u; // sqrt(4*pi) times 2^29, rounded
  distanceMicrometers = -2147483647;
  coverage = 0;
  uint maskBits = stroke.kindFlagsMaskShape.z & 15u;
  if(maskBits == 0u){
    return;
  }
  ivec2 size = textureSize(uMaskMap, 0);
  if(size.x < 16){
    return;
  }
  ivec2 c = volumeWrapColumn(column);
  int resolution = volume.columnResolution;
  ivec2 last = ivec2(equal(c, ivec2(resolution - 1)));
  // Add a whole texel before division so that even -0.5 has a positive remainder.
  ivec2 numerator = (((c * 2) - last) * size) + ivec2(resolution);
  int denominator = resolution * 2;
  ivec2 base = (numerator / denominator) - ivec2(1);
  ivec2 f = ((numerator % denominator) * one) / denominator;

  ivec4 values[4];
  for(int corner = 0; corner < 4; corner++){
    ivec2 texel = wrapOctahedralTexelCoordinates(base + ivec2(corner & 1, corner >> 1), size);
    values[corner] = ivec4(texelFetch(uMaskMap, texel, 0)) - ivec4(128);
  }
  ivec4 lower = (values[0] * (one - f.x)) + (values[1] * f.x);
  ivec4 upper = (values[2] * (one - f.x)) + (values[3] * f.x);
  ivec4 distances = (lower * (one - f.y)) + (upper * f.y);
  int best = -128 * area;
  for(int layer = 0; layer < 4; layer++){
    if((maskBits & (1u << layer)) != 0u){
      best = max(best, distances[layer]);
    }
  }

  // The maximum interpolated distance determines both outputs. Include the half-width of
  // the edge before rounding coverage. One distance unit is 1/32 of a texel.
  coverage = vcMulDiv(clamp(best + (4 * area), 0, 8 * area), 125000, area);
  int radius = vcColumnHeight(stroke, c);
  VC1U128 product = vc1U128Mul64(vc1FromInt(abs(best)), vc1MulU32(uint(abs(radius)), sphereSideQ29));
  int shift = 56 + findMSB(uint(size.x));
  distanceMicrometers = int(vc1Lo(vc1U128ShiftRight(product, shift).lo) + vc1U128Bit(product, shift - 1));
  if((best < 0) != (radius < 0)){
    distanceMicrometers = -distanceMicrometers;
  }
}

#endif
