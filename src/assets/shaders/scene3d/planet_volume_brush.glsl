#ifndef PLANET_VOLUME_BRUSH_GLSL
#define PLANET_VOLUME_BRUSH_GLSL

// One micrometer for lengths and one millionth for weights. Directions use Q2.30.
int vcMicrometers(float meters){
  uint bits = floatBitsToUint(meters);
  int exponent = int((bits >> 23u) & 255u);
  VC1U64 scaled = vc1MulU32((bits & 0x7fffffu) | 0x800000u, 1000000u);
  VC1U64 magnitude = vc1ShiftRightRound(scaled, 150 - exponent);
  return vc1Saturate32(((bits & 0x80000000u) != 0u) ? vc1Negate(magnitude) : magnitude);
}

ivec3 vcVector(int x, int y, int z){
  return ivec3(x, y, z);
}

ivec3 vcAdd(ivec3 a, ivec3 b){
  return a + b;
}

ivec3 vcSub(ivec3 a, ivec3 b){
  return a - b;
}

VC1U64 vcProduct(int a, int b){
  VC1U64 product = vc1MulU32(uint(abs(a)), uint(abs(b)));
  return ((a ^ b) < 0) ? vc1Negate(product) : product;
}

int vcDivide(VC1U64 numerator, int denominator){
  if(denominator == 1073741824){
    return vc1Saturate32(vc1ShiftRightRound(numerator, 30));
  }
#ifdef VOLUME_INT64_NATIVE
  return vc1Saturate32(vc1DivRound(numerator, vc1FromInt(denominator)));
#else
  // The divisor fits in 31 bits. The remainder and its next bit therefore fit in a single
  // word. A nonzero high quotient already saturates the result.
  if(denominator <= 0){
    return 0;
  }
  uvec2 n = vc1Magnitude(numerator);
  uint d = uint(denominator);
  uint q = 0u;
  uint r = n.y;
  if(r >= d){
    return vc1IsNegative(numerator) ? -2147483647 : 2147483647;
  }
  [[dont_unroll]] for(int i = 31; i >= 0; i--){
    r = (r << 1u) | ((n.x >> uint(i)) & 1u);
    uint bit = uint(r >= d);
    q = (q << 1u) | bit;
    r -= bit * d;
  }
  q = min(2147483647u, min(q, 2147483647u) + uint(r >= (d - r)));
  return vc1IsNegative(numerator) ? -int(q) : int(q);
#endif
}

int vcMulDiv(int a, int b, int d){
  return vcDivide(vcProduct(a, b), d);
}

int vcRatio(int a, int b){
  return vcMulDiv(a, 1000000, b);
}

int vcMul(int a, int b){
  return vcMulDiv(a, b, 1000000);
}

ivec3 vcScale(ivec3 v, int factor, int d){
  return ivec3(vcMulDiv(v.x, factor, d), vcMulDiv(v.y, factor, d), vcMulDiv(v.z, factor, d));
}

VC1U64 vcDot64(ivec3 a, ivec3 b){
  return vc1Add(vc1Add(vcProduct(a.x, b.x), vcProduct(a.y, b.y)), vcProduct(a.z, b.z));
}

int vcDot(ivec3 a, ivec3 b, int d){
  return vcDivide(vcDot64(a, b), d);
}

int vcLength(ivec3 v){
  return vc1Saturate32(vc1ISqrt64(vcDot64(v, v)));
}

ivec3 vcNormalize(ivec3 v){
  int magnitude = vcLength(v);
  return (magnitude == 0) ? ivec3(0, 0, 1073741824) : vcScale(v, 1073741824, magnitude);
}

ivec3 vcCross(ivec3 a, ivec3 b){
  ivec3 c;
  for(int i = 0; i < 3; i++){
    int j = (i + 1) % 3, k = (i + 2) % 3;
    c[i] = vcDivide(vc1Sub(vcProduct(a[j], b[k]), vcProduct(a[k], b[j])), 1073741824);
  }
  return c;
}

ivec3 vcClosest(ivec3 p, ivec3 a, ivec3 b){
  ivec3 segment = b - a;
  int t = int(vc1Lo(vc1ClampedQ30(vcDot64(p - a, segment), vcDot64(segment, segment))));
  return a + vcScale(segment, t, 1073741824);
}

int vcSmoothstep(int value){
  int u = clamp(value, 0, 1000000);
  return vcMul(vcMul(u, u), 3000000 - (2 * u));
}

int vcEncode(int value){
  return vc1EncodeSample(vc1FromInt(value));
}

int vcSmoothMaximum(int a, int b){
  int h = 200000 - abs(a - b);
  return max(a, b) + ((h > 0) ? vcMulDiv(h, h, 800000) : 0);
}

int vcComposeRaw(int radius, int height, ivec3 fields){
  int value = clamp(radius - height, -4000000, 4000000);
  if(fields.x != VOLUME_SAMPLE_NEVER){
    value = vcSmoothMaximum(value, fields.x * 250);
  }
  if(fields.y != VOLUME_SAMPLE_NEVER){
    value = -vcSmoothMaximum(-value, fields.y * 250);
  }
  return value + (fields.z * 250);
}

int vcCompose(int radius, int height, ivec3 fields){
  int value = vcComposeRaw(radius, height, fields);
  return (abs(value) < 10) ? 10 : value;
}

int vcLevel(VolumeStroke stroke, int level){
  return stroke.micrometers.z + vcMulDiv(level, stroke.micrometers.w, stroke.micrometerLevels.x);
}

ivec3 vcDirection(VolumeStroke stroke, ivec2 column){
  ivec2 c = volumeWrapColumn(column);
  VC1U64 x, y, z;
  vc1ColumnDirectionQ30(c.x, c.y, volume.columnResolution, x, y, z);
  return ivec3(vc1Saturate32(x), vc1Saturate32(y), vc1Saturate32(z));
}

ivec3 vcPosition(VolumeStroke stroke, ivec3 s){
  return vcScale(vcDirection(stroke, s.xy), vcLevel(stroke, s.z), 1073741824);
}

int vcHeight(VolumeStroke stroke, ivec3 s){
  return vcMicrometers(volumeComposeHeight(uTextureHeightMap, s));
}

int vcColumnHeight(VolumeStroke stroke, ivec2 c){
  return vcMicrometers(volumeHeightMapColumnHeight(uTextureHeightMap, c));
}

int vcValue(VolumeStroke stroke, ivec3 s){
  if(s.z <= 0){
    return -1000000;
  }
  if(s.z >= (volume.countLevels - 1)){
    return 1000000;
  }
  return vcCompose(vcLevel(stroke, s.z), vcHeight(stroke, s), volumeGetSample(s));
}

ivec3 vcWayPlace(VolumeStroke stroke, int index){
  return stroke.placesMicrometers[index].xyz;
}

int vcWayPieces(VolumeStroke stroke){
  return volumeWayPieces(stroke);
}

void vcWayPiece(VolumeStroke stroke, int index, out ivec3 a, out ivec3 b){
  a = vcWayPlace(stroke, index);
  b = ((stroke.kindFlagsMaskShape.y & VOLUME_STROKE_FLAG_STAMPS) != 0u) ? a : vcWayPlace(stroke, index + 1);
}

int vcWayDistance(VolumeStroke stroke, ivec3 p){
  VC1U64 nearest = vc1Make(0xffffffffu, 0x7fffffffu);
  for(int index = 0; index < vcWayPieces(stroke); index++){
    ivec3 a, b;
    vcWayPiece(stroke, index, a, b);
    ivec3 offset = p - vcClosest(p, a, b);
    VC1U64 square = vcDot64(offset, offset);
    if((index == 0) || vc1Less(square, nearest)){
      nearest = square;
    }
  }
  return vc1Saturate32(vc1ISqrt64(nearest));
}

int vcFalloffWeight(VolumeStroke stroke, int distanceToWay){
  return vcSmoothstep(vcRatio(stroke.vc.radius - distanceToWay, max(stroke.vc.radius - stroke.vc.inner, 1000)));
}

int vcBrushTexel(uint shape, int level, ivec2 t){
  int source = int((volumeShapeTexel(shape, level, t) * 255.0) + 0.5);
  return ((source * 1000000) + 127) / 255;
}

int vcBrushSample(uint shape, int level, ivec2 t, ivec2 delta){
  ivec2 next = min(t + 1, ivec2(VOLUME_SHAPE_SIZE - 1));
  int a = vcBrushTexel(shape, level, t);
  int b = vcBrushTexel(shape, level, ivec2(t.x, next.y));
  a += vcMul(vcBrushTexel(shape, level, ivec2(next.x, t.y)) - a, delta.x);
  b += vcMul(vcBrushTexel(shape, level, next) - b, delta.x);
  return a + vcMul(b - a, delta.y);
}

int vcShapeWeight(VolumeStroke stroke, ivec3 position){
  int radius = stroke.vc.radius;
  if(radius <= 0){
    return 0;
  }
  int soft = clamp(stroke.vc.shapeSoft, 0, 1000000) * (VOLUME_SHAPE_LEVELS - 1);
  int level = soft / 1000000;
  soft %= 1000000;
  int result = 0;
  for(int piece = 0; piece < vcWayPieces(stroke); piece++){
    ivec3 a, b;
    vcWayPiece(stroke, piece, a, b);
    ivec3 segment = b - a;
    VC1U64 numerator = vc1Sub(vc1Add(vcProduct(vcLength(segment), 1600), vcProduct(radius, 99)), vc1FromInt(1));
    VC1U64 quotient, remainder;
    vc1DivMod(numerator, vcProduct(radius, 100), quotient, remainder);
    int steps = vc1Saturate32(quotient);
    for(int index = 0; index <= steps; index++){
      ivec3 p = (steps > 0) ? (a + vcScale(segment, index, steps)) : b;
      ivec3 offset = position - p;
      ivec2 uv = ivec2(vcRatio(vcDot(offset, stroke.vc.shapeX, 1073741824), radius),
                       vcRatio(vcDot(offset, stroke.vc.shapeY, 1073741824), radius));
      int depth = abs(vcRatio(vcDot(offset, stroke.vc.shapeZ, 1073741824), radius));
      if(all(lessThan(abs(uv), ivec2(1000000))) && (depth < 1200000)){
        uv = max(((uv + 1000000) * (VOLUME_SHAPE_SIZE / 2)) - 500000, ivec2(0));
        ivec2 t = min(uv / 1000000, ivec2(VOLUME_SHAPE_SIZE - 1));
        ivec2 delta = uv % 1000000;
        int w = vcBrushSample(stroke.kindFlagsMaskShape.w, level, t, delta);
        w += vcMul(vcBrushSample(stroke.kindFlagsMaskShape.w, min(level + 1, VOLUME_SHAPE_LEVELS - 1), t, delta) - w, soft);
        result = max(result, vcMul(w, vcSmoothstep(vcRatio(1200000 - depth, 400000))));
      }
    }
  }
  return result;
}

#include "planet_volume_mask.glsl"
#endif
