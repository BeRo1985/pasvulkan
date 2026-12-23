#include "planet_volume_column_math.glsl"

// Test one sample against the wall cells computed from the unchanged field.
ivec3 wallSample(const in ivec3 s, const in ivec3 before){
  if((s.z < 2) || (s.z > (volume.countLevels - 3))){
    return before;
  }
  ivec3 direction = vcDirection(stroke, s.xy);
  ivec3 closest;
  int low, high;
  int lateral = vcColumnWay(stroke, direction, closest, low, high);
  if((vcDot(closest, direction, vcColumnOne) <= 0) || (lateral >= stroke.vc.shapeReach)){
    return before;
  }
  int cap = vcColumnCap(stroke.vc.shapeReach, lateral);
  int radius = vcLevel(stroke, s.z);
  if((radius < (low - cap)) || (radius > (high + cap))){
    return before;
  }
  ivec3 position = vcScale(direction, radius, vcColumnOne);
  int distanceToPlane = vcDot(stroke.vc.normal, position, vcColumnOne) - stroke.vc.value;
  int reach = clamp(vcMul(stroke.vc.radius, 600000), 500000, 1200000);
  if(abs(distanceToPlane) > reach){
    return before;
  }
  ivec3 center, side, up;
  vcWallFrame(stroke, center, side, up);
  ivec3 place = position - center;
  int cellX = vcMulDiv(vcDot(place, side, vcColumnOne), 1, vcWallCellSize);
  int cellY = vcMulDiv(vcDot(place, up, vcColumnOne), 1, vcWallCellSize);
  int cells = pushConstants.wallCellCount;
  if((abs(cellX) > cells) || (abs(cellY) > cells) ||
     (VolumeWallCells(pushConstants.wallCells).cells[((cellY + cells) * ((cells * 2) + 1)) + (cellX + cells)] == 0u)){
    return before;
  }
  int maskDistance, coverage;
  vcMask(stroke, s.xy, maskDistance, coverage);
  int weight = (stroke.kindFlagsMaskShape.w > 0u) ? vcShapeWeight(stroke, position)
                                                 : vcFalloffWeight(stroke, vcWayDistance(stroke, position));
  weight = vcMul(vcMul(weight, stroke.vc.amount), 1000000 - coverage);
  if(weight < 1000){
    return before;
  }
  int old = clamp(vcCompose(radius, vcHeight(stroke, s), before), -1000000, 1000000);
  int wanted = old + vcMul(clamp(distanceToPlane, -1000000, 1000000) - old, weight);
  if(abs(wanted - old) <= 3000){
    return before;
  }
  return ivec3(before.xy, vcColumnDelta(stroke, s, wanted, before));
}
