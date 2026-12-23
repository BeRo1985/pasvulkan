#ifndef PLANET_VOLUME_CARVE_GLSL
#define PLANET_VOLUME_CARVE_GLSL

// The integer counterpart of ApplyCarveFill. Lengths are in micrometers, directions in Q30.
const int carveOne = 1073741824;

// Rounded product of two nonnegative Q30 factors. All products fit in 64 bits.
int carveQ30(int a, int b){
  VC1U64 p = vc1Add(vc1MulU32(uint(a), uint(b)), vc1FromUint(536870912u));
  return int((vc1Hi(p) << 2u) | (vc1Lo(p) >> 30u));
}

// atan2(z,x) as a fraction of a turn in Q30. Reduce the octant once more at slope 1/2, so the omitted
// term of the odd atan series is at most (1/2)^27/27 radians. The origin belongs to the first sector.
int carveAngle(int x, int z){
  int small = min(abs(x), abs(z));
  int large = max(abs(x), abs(z));
  if(large == 0){
    return 0;
  }
  bool reduced = (small * 2) > large;
  int t = vcMulDiv(reduced ? (large - small) : small, carveOne, reduced ? (large + small) : large);
  int square = carveQ30(t, t);
  int polynomial = 0;
  for(int i = 12; i >= 0; --i){
    polynomial = ((carveOne + i) / ((2 * i) + 1)) - carveQ30(polynomial, square);
  }
  int angle = carveQ30(carveQ30(polynomial, t), 170891319);
  if(reduced){
    angle = (carveOne >> 3) - angle;
  }
  if(abs(z) > abs(x)){
    angle = (carveOne >> 2) - angle;
  }
  if(x < 0){
    angle = (carveOne >> 1) - angle;
  }
  if((z < 0) && (angle != 0)){
    angle = carveOne - angle;
  }
  return angle;
}

// Split the full turn before rounding, then measure the arc to the nearer boundary.
void carveSector(ivec3 place, int count, int radius, out int index, out int arc){
  VC1U64 product = vc1MulU32(uint(carveAngle(place.x, place.z)), uint(count));
  index = int((vc1Hi(product) << 2u) | (vc1Lo(product) >> 30u));
  int fraction = int(vc1Lo(product) & 0x3fffffffu);
  fraction = (min(fraction, carveOne - fraction) + (count >> 1)) / count;
  arc = carveQ30(max(radius, 100000), carveQ30(fraction * 4, 1686629713));
}

// Partition a length without a long division. A wall has at most 93 segments, a spiral at most 47 steps.
int carvePart(int extent, int index, int count){
  uint m = uint(abs(extent));
  uint q = m / uint(count);
  uint r = m - (q * uint(count));
  int partitionValue = int((q * uint(index)) + (((r * uint(index)) + uint(count >> 1)) / uint(count)));
  return (extent < 0) ? -partitionValue : partitionValue;
}

int carveStairPart(int extent, int index, int count){
  if(count > 65535){
    return vcMulDiv(extent, index, count);
  }
  return carvePart(extent, index, count);
}

int carveFormValue(ivec3 place){
  int form = int(stroke.strokeFormSteps.y);
  ivec3 size = stroke.vc.formSize;
  ivec4 parts = stroke.vc.formLayout;
  int count = parts.x;
  int body = parts.y;
  int width = size.x - abs(place.x);
  int depth = size.z - abs(place.z);
  int side = size.x - max(abs(place.x), abs(place.z));
  int radius = 0;
  int sectorIndex = 0, arc = 0;
  if((form == VOLUME_FORM_CYLINDER) || (form == VOLUME_FORM_TOWER) || (form == VOLUME_FORM_SPIRAL)){
    radius = vcLength(ivec3(place.x, 0, place.z));
    if((form != VOLUME_FORM_CYLINDER) && (count > 0)){
      carveSector(place, (form == VOLUME_FORM_TOWER) ? (2 * count) : parts.w, radius, sectorIndex, arc);
    }
  }
  switch(form){
    case VOLUME_FORM_CUBE:{
      return min(side, min(place.y + ((size.x + 1) / 2), (size.x * 2) - place.y));
    }
    case VOLUME_FORM_PYRAMID:{
      return min(min(side, place.y + ((size.x + 1) / 2)), vcMulDiv((5 * side) - (4 * place.y), 167690300, carveOne));
    }
    case VOLUME_FORM_BLOCK:{
      return min(min(width, depth), min(place.y, size.y - place.y));
    }
    case VOLUME_FORM_CYLINDER:{
      return min(size.x - radius, min(place.y, size.y - place.y));
    }
    case VOLUME_FORM_STAIRS:{
      // The optimum is at one of the two steps where the horizontal and vertical distances cross.
      int x = place.x + size.x;
      int y = place.y - 500000;
      int low = 0, high = (size.y < 500000) ? 0 : (count - 1);
      int value = -2147483647;
      for(;;){
        int i = low + ((high - low) >> 1);
        int a = x - carveStairPart(size.x * 2, i, count);
        int b = carveStairPart(size.y - 500000, i + 1, count) - y;
        value = max(value, min(a, b));
        if(low >= high){
          break;
        }
        if(a > b){
          low = i + 1;
        }else{
          high = i;
        }
      }
      return min(min(value, width), min(depth, place.y));
    }
    case VOLUME_FORM_TOWER:{
      int top = ((3 * size.x) + 2) / 4;
      int outer = size.x - vcMulDiv(size.x - top, clamp(place.y, 0, max(body, 100000)), max(body, 100000));
      int value = min(outer - radius, min(place.y, body - place.y));
      if(count > 0){
        if((sectorIndex & 1) != 0){
          arc = -arc;
        }
        int merlon = min(min(min(top - radius, radius - (top - parts.z)), arc), min(place.y, size.y - place.y));
        value = max(value, merlon);
      }
      return value;
    }
    case VOLUME_FORM_WALL:{
      int value = min(min(width, depth), min(place.y, body - place.y));
      if(count > 0){
        int x = place.x + size.x;
        int low = clamp(vcMulDiv(x, (2 * count) - 1, max(size.x * 4, 1)), 0, count - 1);
        for(int i = max(0, low - 1); i <= low; ++i){
          int left = carvePart(size.x * 2, i * 2, (2 * count) - 1);
          int right = carvePart(size.x * 2, (i * 2) + 1, (2 * count) - 1);
          int merlon = min(min(min(x - left, right - x), depth), min(place.y, size.y - place.y));
          value = max(value, merlon);
        }
      }
      return value;
    }
    case VOLUME_FORM_SPIRAL:{
      int value = min(parts.z - radius, min(place.y, size.y - place.y));
      int slab = clamp(carvePart(body, 3, count * 2), 400000, 600000);
      for(int i = sectorIndex; i < count; i += parts.w){
        int top = 500000 + carvePart(body, i + 1, count);
        value = max(value, min(min(min(size.x - radius, radius - (parts.z - 100000)), arc + 30000),
                               min(place.y - max(top - slab, 0), top - place.y)));
      }
      return value;
    }
    default:{
      return size.x - vcLength(place);
    }
  }
}

bool carveFillBuild(){
  uint kind = stroke.kindFlagsMaskShape.x;
  return (kind == VOLUME_STROKE_FILL) || (kind == VOLUME_STROKE_FORM) ||
         ((kind == VOLUME_STROKE_BORE) && ((stroke.kindFlagsMaskShape.y & VOLUME_STROKE_FLAG_BUILD) != 0u));
}

int carveFillValue(ivec3 s, int maskDistance){
  uint kind = stroke.kindFlagsMaskShape.x;
  ivec3 position = vcPosition(stroke, s);
  int value;
  if((kind == VOLUME_STROKE_DIG) || (kind == VOLUME_STROKE_FILL)){
    value = stroke.vc.radius - vcWayDistance(stroke, position);
  }else{
    ivec3 offset = vcSub(position, stroke.vc.position);
    if(kind == VOLUME_STROKE_BORE){
      if(stroke.vc.inner > 0){
        int axial = vcDot(offset, stroke.vc.normal, carveOne);
        value = min(stroke.vc.radius - vcLength(vcSub(offset, vcScale(stroke.vc.normal, axial, carveOne))),
                    stroke.vc.inner - abs(axial));
      }else{
        value = stroke.vc.radius - vcLength(offset);
      }
      if(stroke.vc.value > 0){
        value = min(value, vcLevel(stroke, s.z) - stroke.vc.value);
      }
    }else{
      ivec3 place = ivec3(vcDot(offset, stroke.vc.axisX, carveOne), vcDot(offset, stroke.vc.axisY, carveOne),
                          vcDot(offset, stroke.vc.axisZ, carveOne));
      value = carveFormValue(place);
    }
  }
  return (stroke.kindFlagsMaskShape.z != 0u) ? min(value, -maskDistance) : value;
}

// No work group writes the field in this phase. Test both the previous fields and the actual composition
// heights over the same interval on every page of the column.
bool carveFillColumn(ivec2 column, uint levels){
  bool build = carveFillBuild();
  int band = stroke.micrometers.y;
  int maskDistance, maskCoverage;
  vcMask(stroke, column, maskDistance, maskCoverage);
  for(int level = int(levels & 0xffffu); level <= int(levels >> 16u); ++level){
    ivec3 s = ivec3(column, level);
    if(any(notEqual(volumeGetSample(s), ivec3(VOLUME_SAMPLE_NEVER, VOLUME_SAMPLE_NEVER, 0)))){
      return true;
    }
    int value = carveFillValue(s, maskDistance);
    if(value > -band){
      int stored = vcEncode(min(value, band));
      int plain = clamp(vcLevel(stroke, level) - vcHeight(stroke, s), -4000000, 4000000);
      if((stored * 250) > ((build ? -plain : plain) - 200000)){
        return true;
      }
    }
  }
  return false;
}

ivec3 carveFillSample(ivec3 s, ivec3 before){
  int maskDistance, maskCoverage;
  vcMask(stroke, s.xy, maskDistance, maskCoverage);
  int value = carveFillValue(s, maskDistance);
  int band = stroke.micrometers.y;
  if(value <= -band){
    return before;
  }
  bool build = carveFillBuild();
  int stored = vcEncode(min(value, band));
  ivec3 after = before;
  if(build){
    after.y = max(before.y, stored);
  }else{
    after.x = max(before.x, stored);
    if(before.y != VOLUME_SAMPLE_NEVER){
      after.y = min(before.y, vcEncode(max(-value, -band)));
    }
  }
  if(before.z != 0){
    int radius = vcLevel(stroke, s.z);
    int height = vcHeight(stroke, s);
    int old = vcCompose(radius, height, before);
    int wanted = build ? min(old, -value) : max(old, value);
    after.z = 0;
    after.z = vcEncode(wanted - vcComposeRaw(radius, height, after));
  }
  return after;
}

#endif
