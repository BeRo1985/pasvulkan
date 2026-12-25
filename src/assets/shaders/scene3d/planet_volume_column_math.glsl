#ifndef PLANET_VOLUME_COLUMN_MATH_GLSL
#define PLANET_VOLUME_COLUMN_MATH_GLSL

const int vcColumnOne = 1 << 30;
const int vcWallCellSize = 150000;

// Project both ends across the column ray, then use the same clamped
// parameter on the projected and the original segment.
int vcColumnRay(const in ivec3 direction, const in ivec3 a, const in ivec3 b, out ivec3 closest){
  ivec3 first = a - vcScale(direction, vcDot(a, direction, vcColumnOne), vcColumnOne);
  ivec3 last = b - vcScale(direction, vcDot(b, direction, vcColumnOne), vcColumnOne);
  ivec3 segment = last - first;
  int t = int(vc1Lo(vc1ClampedQ30(vc1Negate(vcDot64(first, segment)), vcDot64(segment, segment))));
  closest = a + vcScale(b - a, t, vcColumnOne);
  return vcLength(first + vcScale(segment, t, vcColumnOne));
}

int vcColumnWay(const in VolumeStroke brush, const in ivec3 direction, out ivec3 closest, out int low, out int high){
  int nearest = 2147483647;
  low = 2147483647;
  high = -2147483647;
  int pieces = vcWayPieces(brush);
  for(int piece = 0; piece < pieces; piece++){
    ivec3 a, b, point;
    vcWayPiece(brush, piece, a, b);
    int lateral = vcColumnRay(direction, a, b, point);
    if(lateral < nearest){
      nearest = lateral;
      closest = point;
    }
    int alongA = vcDot(a, direction, vcColumnOne);
    int alongB = vcDot(b, direction, vcColumnOne);
    low = min(low, min(alongA, alongB));
    high = max(high, max(alongA, alongB));
  }
  return nearest;
}

int vcColumnCap(const in int radius, const in int lateral){
  if(lateral >= radius){
    return 0;
  }
  return int(vc1Lo(vc1ISqrt64(vc1Sub(vc1MulU32(uint(radius), uint(radius)), vc1MulU32(uint(lateral), uint(lateral))))));
}

// The last level at or below the radius, or the first at or above it.
// A rounded step alone does not determine the grid at a tie.
int vcColumnLevel(const in VolumeStroke brush, const in int radius, const in bool roundUp){
  int left = 0;
  int right = volume.countLevels;
  while(left < right){
    int middle = left + ((right - left) >> 1);
    int levelRadius = vcLevel(brush, middle);
    if((levelRadius < radius) || ((levelRadius == radius) && !roundUp)){
      left = middle + 1;
    }else{
      right = middle;
    }
  }
  return roundUp ? left : (left - 1);
}

int vcColumnDelta(const in VolumeStroke brush, const in ivec3 s, const in int wanted, const in ivec3 fields){
  return vcEncode(wanted - vcComposeRaw(vcLevel(brush, s.z), vcHeight(brush, s), ivec3(fields.xy, 0)));
}

void vcWallFrame(const in VolumeStroke brush, out ivec3 center, out ivec3 side, out ivec3 up){
  ivec3 normal = brush.vc.normal;
  center = brush.vc.center - vcScale(normal, vcDot(normal, brush.vc.center, vcColumnOne) - brush.vc.value, vcColumnOne);
  side = vcNormalize(vcCross(vcNormalize(center), normal));
  up = vcNormalize(vcCross(normal, side));
}

#endif
