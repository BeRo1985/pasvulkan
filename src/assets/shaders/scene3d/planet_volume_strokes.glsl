#ifndef PLANET_VOLUME_STROKES_GLSL
#define PLANET_VOLUME_STROKES_GLSL

// The strokes on the volume of a planet, the twin of PasVulkan.Scene3D.Planet.VolumeStrokes.pas: the stroke as the
// CPU hands it over, the capsule, the falloff, the brush shapes swept along the capsule, the earth forms, the mask
// at a column and the field at any position.
//
// Requires planet_volume.glsl and planet_maskmap.glsl to be included before, and the pass to declare
//  uTextureHeightMap  texture2D (the height map the surface is made of)
//  uMaskMap           usampler2D (the mask map)
//  uBrushes[4]        texture2DArray (the smoothing levels 0, 5, 10 and 15 of the brush shapes)

#define VOLUME_STROKE_DIG 0u
#define VOLUME_STROKE_FILL 1u
#define VOLUME_STROKE_BORE 2u
#define VOLUME_STROKE_FORM 3u
#define VOLUME_STROKE_MELT 4u
#define VOLUME_STROKE_WALL 5u
#define VOLUME_STROKE_FLATTEN 6u
#define VOLUME_STROKE_SMOOTH 7u
#define VOLUME_STROKE_PUSH 8u

#define VOLUME_STROKE_FLAG_BUILD 1u
#define VOLUME_STROKE_FLAG_CEILING 2u
#define VOLUME_STROKE_FLAG_DEEP 4u
#define VOLUME_STROKE_FLAG_RESTART 8u
#define VOLUME_STROKE_FLAG_STAMPS 16u

#define VOLUME_STROKE_MAXIMUM_WAY 8

#define VOLUME_FORM_DOME 1
#define VOLUME_FORM_CUBE 2
#define VOLUME_FORM_PYRAMID 3
#define VOLUME_FORM_BLOCK 4
#define VOLUME_FORM_CYLINDER 5
#define VOLUME_FORM_STAIRS 6
#define VOLUME_FORM_TOWER 7
#define VOLUME_FORM_WALL 8
#define VOLUME_FORM_SPIRAL 9

#define VOLUME_FORM_FOOT 0.5
#define VOLUME_FORM_CUBE_HEIGHT 2.0
#define VOLUME_FORM_PYRAMID_HEIGHT 1.25
#define VOLUME_FORM_TOWER_TOP 0.75
#define VOLUME_FORM_STAIRS_FOOT 0.5
#define VOLUME_FORM_MAXIMUM_PIECES 48
#define VOLUME_FORM_TOWER_SLICES 6

#define VOLUME_SHAPE_SIZE 256
#define VOLUME_SHAPE_LEVELS 4
#define VOLUME_CREATION_TOLERANCE 0.3

#define VOLUME_TWO_PI 6.283185307179586
#define VOLUME_PI 3.141592653589793

// The prepared frame and brush parameters shared with the host.
struct VolumeBrush {
  ivec3 position; int radius;
  ivec3 previous; int inner;
  ivec3 normal; int value;
  ivec3 center; int amount;
  ivec3 axisX; int start;
  ivec3 axisY; int opposite;
  ivec3 axisZ; int plate;
  ivec3 formSize; int shapeReach;
  ivec3 shapeX; int shapeSoft;
  ivec3 shapeY; int reachXY;
  ivec3 shapeZ; int reachZ;
  int weights[76];
  ivec4 formLayout;
};

// One stroke as the CPU hands it over (TpvScene3DPlanet.TVolumeUpdate.TStroke)
struct VolumeStroke {
  vec4 positionRadius;          // xyz the current position (the foot of a form), w the radius
  vec4 previousInner;           // xyz the previous position, w the inner radius
  vec4 normalValue;             // xyz the normal (zero for a flattening onto a radius), w the value
  vec4 amountStartOppositePlate;
  vec4 shapeX;                  // xyz the x axis of the brush shape, w its softness
  vec4 shapeY;                  // xyz the y axis of the brush shape, w its reach (1.4 times the radius with a shape)
  vec4 shapeZ;                  // xyz the z axis of the brush shape
  vec4 axisX;                   // the x axis of an earth form
  vec4 axisY;                   // the y axis (up) of an earth form
  vec4 axisZ;                   // the z axis of an earth form
  vec4 formSize;                // xyz the size of an earth form, w the resolved steps per spiral turn
  vec4 centerReach;             // xyz the center of the hull, w its reach
  uvec4 kindFlagsMaskShape;     // the kind, the flags, the mask bits, the brush shape (zero for round)
  uvec4 strokeFormSteps;        // the stroke id, the form, its resolved count, the count of places of the way
  vec4 smoothBlur;              // the smoothing: reach in columns, reach in levels, sigma in columns, sigma in levels
  vec4 way[VOLUME_STROKE_MAXIMUM_WAY]; // xyz the places of the way between the previous and the current position
  ivec4 micrometers;            // for the integer arithmetic: the radius, the band, the bottom radius of the grid, its span to the top radius
  ivec4 micrometerLevels;       // x the intervals between the levels
  ivec4 placesMicrometers[VOLUME_STROKE_MAXIMUM_WAY + 2]; // xyz every place of the way from the previous to the current position
  uvec4 eventInputs;           // address and count of the sorted map inputs during replay
  VolumeBrush vc;
};

layout(buffer_reference, std430, buffer_reference_align = 4) readonly buffer VolumeEventInputs {
  uint words[];
};

uvec4 volumeEventInputs;

// For replay, map reads (including the mask radius and the depth of a melt) use the event's input,
// independently of the stored basis used to compose a sample.
bool volumeColumnHeightHook(const in ivec2 column, out float height){
  uint key = (uint(column.x) >> 3u) | ((uint(column.y) >> 3u) << 12u);
  uint low = 0u, high = volumeEventInputs.z;
  while(low < high){
    uint middle = (low + high) >> 1u;
    uint offset = middle * 195u;
    uint candidate = VolumeEventInputs(volumeEventInputs.xy).words[offset] & 0xffffffu;
    if(candidate == key){
      uint i = uint(((column.y & 7) << 3) + (column.x & 7));
      height = uintBitsToFloat(VolumeEventInputs(volumeEventInputs.xy).words[offset + 3u + i]);
      return true;
    }else if(candidate < key){
      low = middle + 1u;
    }else{
      high = middle;
    }
  }
  return false;
}

layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer VolumeStrokes {
  VolumeStroke strokes[];
};

// t*t*(3-2t) of the value clamped to [0, 1]
float volumeSmoothstep(const in float value){
  float t = clamp(value, 0.0, 1.0);
  return t * t * (3.0 - (2.0 * t));
}

// The point of the segment from a to b nearest to p
vec3 volumeClosestOnSegment(const in vec3 p, const in vec3 a, const in vec3 b){
  vec3 segment = b - a;
  float lengthSquared = dot(segment, segment);
  if(lengthSquared < 1e-20){
    return a;
  }
  return a + (segment * clamp(dot(p - a, segment) / lengthSquared, 0.0, 1.0));
}

// The distance of the segment from a to b from the line through the planet center along the unit direction d, and
// the point of the segment nearest to it
float volumeRaySegmentDistance(const in vec3 d, const in vec3 a, const in vec3 b, out vec3 closest){
  vec3 aLateral = a - (d * dot(a, d));
  vec3 bLateral = b - (d * dot(b, d));
  vec3 segment = bLateral - aLateral;
  float lengthSquared = dot(segment, segment);
  float t = (lengthSquared < 1e-20) ? 0.0 : clamp(-dot(aLateral, segment) / lengthSquared, 0.0, 1.0);
  closest = a + ((b - a) * t);
  return length(aLateral + (segment * t));
}

// The way of a stroke, the twin of WayCount, WayPlace, WayPieces, WayPiece, WayRayDistance, WayClosest and WayAlong of
// TpvScene3DPlanetVolumeStrokes: its places in order (the previous position, the way, the current position), its
// pieces (a capsule from a place to the next, or a stamp at each place), the distance of the way from the line along
// the unit direction d with the point of the nearest piece nearest to it (the first of equally near ones), the point of
// the way nearest to p, and the least and the most of its places along d
int volumeWayCount(const in VolumeStroke stroke){
  return int(min(stroke.strokeFormSteps.w, uint(VOLUME_STROKE_MAXIMUM_WAY))) + 2;
}

vec3 volumeWayPlace(const in VolumeStroke stroke, const in int index){
  int count = volumeWayCount(stroke);
  if(index <= 0){
    return stroke.previousInner.xyz;
  }else if(index >= (count - 1)){
    return stroke.positionRadius.xyz;
  }else{
    return stroke.way[index - 1].xyz;
  }
}

int volumeWayPieces(const in VolumeStroke stroke){
  return ((stroke.kindFlagsMaskShape.y & VOLUME_STROKE_FLAG_STAMPS) != 0u) ? volumeWayCount(stroke) : (volumeWayCount(stroke) - 1);
}

void volumeWayPiece(const in VolumeStroke stroke, const in int index, out vec3 from, out vec3 to){
  from = volumeWayPlace(stroke, index);
  to = ((stroke.kindFlagsMaskShape.y & VOLUME_STROKE_FLAG_STAMPS) != 0u) ? from : volumeWayPlace(stroke, index + 1);
}

float volumeWayRayDistance(const in VolumeStroke stroke, const in vec3 d, out vec3 closest){
  vec3 from, to, pieceClosest;
  volumeWayPiece(stroke, 0, from, to);
  float result = volumeRaySegmentDistance(d, from, to, closest);
  int pieces = volumeWayPieces(stroke);
  for(int index = 1; index < pieces; index++){
    volumeWayPiece(stroke, index, from, to);
    float pieceDistance = volumeRaySegmentDistance(d, from, to, pieceClosest);
    if(pieceDistance < result){
      result = pieceDistance;
      closest = pieceClosest;
    }
  }
  return result;
}

vec3 volumeWayClosest(const in VolumeStroke stroke, const in vec3 p){
  vec3 from, to;
  volumeWayPiece(stroke, 0, from, to);
  vec3 result = volumeClosestOnSegment(p, from, to);
  float nearest = dot(p - result, p - result);
  int pieces = volumeWayPieces(stroke);
  for(int index = 1; index < pieces; index++){
    volumeWayPiece(stroke, index, from, to);
    vec3 pieceClosest = volumeClosestOnSegment(p, from, to);
    float pieceDistance = dot(p - pieceClosest, p - pieceClosest);
    if(pieceDistance < nearest){
      nearest = pieceDistance;
      result = pieceClosest;
    }
  }
  return result;
}

void volumeWayAlong(const in VolumeStroke stroke, const in vec3 d, out float low, out float high){
  low = dot(stroke.previousInner.xyz, d);
  high = low;
  int count = volumeWayCount(stroke);
  for(int index = 1; index < count; index++){
    float along = dot(volumeWayPlace(stroke, index), d);
    low = min(low, along);
    high = max(high, along);
  }
}

// The round falloff at a distance from the capsule
float volumeFalloffWeight(const in VolumeStroke stroke, const in float distanceToCapsule){
  return volumeSmoothstep((stroke.positionRadius.w - distanceToCapsule) / max(stroke.positionRadius.w - stroke.previousInner.w, 1e-3));
}

// A texel of a smoothing level of the brush shapes in [0, 1]
float volumeShapeTexel(const in uint shape, const in int level, const in ivec2 texel){
  float value;
  switch(level){
    case 0:{
      value = texelFetch(uBrushes[0], ivec3(texel, int(shape)), 0).x;
      break;
    }
    case 1:{
      value = texelFetch(uBrushes[1], ivec3(texel, int(shape)), 0).x;
      break;
    }
    case 2:{
      value = texelFetch(uBrushes[2], ivec3(texel, int(shape)), 0).x;
      break;
    }
    default:{
      value = texelFetch(uBrushes[3], ivec3(texel, int(shape)), 0).x;
      break;
    }
  }
  return value;
}

// The weight of the brush shape at an offset from its center: the square of half side the radius, bilinear, the
// smoothing levels blended by the softness, falling off along the normal from 0.8 to 1.2 times the radius
float volumeShapeWeightAt(const in VolumeStroke stroke, const in vec3 offset){
  float radius = stroke.positionRadius.w;
  float u = dot(offset, stroke.shapeX.xyz) / radius;
  float v = dot(offset, stroke.shapeY.xyz) / radius;
  float depth = abs(dot(offset, stroke.shapeZ.xyz)) / radius;
  if((abs(u) >= 1.0) || (abs(v) >= 1.0) || (depth >= 1.2)){
    return 0.0;
  }
  u = max((((u * 0.5) + 0.5) * float(VOLUME_SHAPE_SIZE)) - 0.5, 0.0);
  v = max((((v * 0.5) + 0.5) * float(VOLUME_SHAPE_SIZE)) - 0.5, 0.0);
  int x0 = min(int(u), VOLUME_SHAPE_SIZE - 1);
  int y0 = min(int(v), VOLUME_SHAPE_SIZE - 1);
  int x1 = min(x0 + 1, VOLUME_SHAPE_SIZE - 1);
  int y1 = min(y0 + 1, VOLUME_SHAPE_SIZE - 1);
  u -= float(x0);
  v -= float(y0);
  float soft = clamp(stroke.shapeX.w, 0.0, 1.0) * float(VOLUME_SHAPE_LEVELS - 1);
  int level = min(int(soft), VOLUME_SHAPE_LEVELS - 1);
  int nextLevel = min(level + 1, VOLUME_SHAPE_LEVELS - 1);
  soft -= float(level);
  uint shape = stroke.kindFlagsMaskShape.w;
  float a = mix(mix(volumeShapeTexel(shape, level, ivec2(x0, y0)), volumeShapeTexel(shape, level, ivec2(x1, y0)), u),
                mix(volumeShapeTexel(shape, level, ivec2(x0, y1)), volumeShapeTexel(shape, level, ivec2(x1, y1)), u), v);
  float b = mix(mix(volumeShapeTexel(shape, nextLevel, ivec2(x0, y0)), volumeShapeTexel(shape, nextLevel, ivec2(x1, y0)), u),
                mix(volumeShapeTexel(shape, nextLevel, ivec2(x0, y1)), volumeShapeTexel(shape, nextLevel, ivec2(x1, y1)), u), v);
  return mix(a, b, soft) * volumeSmoothstep((1.2 - depth) / 0.4);
}

// The weight of the brush shape swept along the capsule: the largest weight of the shape placed along the capsule at
// steps of a sixteenth of its radius
float volumeShapeWeight(const in VolumeStroke stroke, const in vec3 position){
  // Along each piece of the way, the largest of all: the count of steps with a hundredth of a step of slack, the same
  // as the CPU reference gets in double precision
  float result = 0.0;
  int pieces = volumeWayPieces(stroke);
  for(int piece = 0; piece < pieces; piece++){
    vec3 from, to;
    volumeWayPiece(stroke, piece, from, to);
    vec3 segment = to - from;
    int steps = max(0, int(ceil((length(segment) / (stroke.positionRadius.w * (1.0 / 16.0))) - 0.01)));
    if(steps > 0){
      for(int step = 0; step <= steps; step++){
        result = max(result, volumeShapeWeightAt(stroke, position - (from + (segment * (float(step) / float(steps))))));
      }
    }else{
      result = max(result, volumeShapeWeightAt(stroke, position - to));
    }
  }
  /*
  vec3 segment = stroke.positionRadius.xyz - stroke.previousInner.xyz;
  int steps = max(0, int(ceil((length(segment) / (stroke.positionRadius.w * (1.0 / 16.0))) - 0.01)));
  float result = 0.0;
  if(steps > 0){
    for(int step = 0; step <= steps; step++){
      result = max(result, volumeShapeWeightAt(stroke, position - (stroke.previousInner.xyz + (segment * (float(step) / float(steps))))));
    }
  }else{
    result = volumeShapeWeightAt(stroke, position - stroke.positionRadius.xyz);
  }
  */
  return result;
}

// The radius of the narrowing body of a tower at a height
float volumeFormTowerRadius(const in vec3 size, const in float body, const in float y){
  return size.x * (1.0 - ((1.0 - VOLUME_FORM_TOWER_TOP) * clamp(y / max(body, 0.1), 0.0, 1.0)));
}

// The signed distance into an earth form at a place in its own frame, positive inside
// Resolve the discrete layout before converting the dimensions to floats. Zero merlons means body only.
float volumeFormDistance(const in int form, const in vec3 p, const in vec3 size, const in int steps, const in int stepsPerTurn){
  float side = size.x - max(abs(p.x), abs(p.z));
  float result;
  switch(form){
    case VOLUME_FORM_CUBE:{
      result = min(side, min(p.y + (size.x * VOLUME_FORM_FOOT), (size.x * VOLUME_FORM_CUBE_HEIGHT) - p.y));
      break;
    }
    case VOLUME_FORM_PYRAMID:{
      result = min(min(side, p.y + (size.x * VOLUME_FORM_FOOT)), ((side * VOLUME_FORM_PYRAMID_HEIGHT) - p.y) / sqrt(1.0 + (VOLUME_FORM_PYRAMID_HEIGHT * VOLUME_FORM_PYRAMID_HEIGHT)));
      break;
    }
    case VOLUME_FORM_BLOCK:{
      result = min(min(size.x - abs(p.x), size.z - abs(p.z)), min(p.y, size.y - p.y));
      break;
    }
    case VOLUME_FORM_CYLINDER:{
      result = min(size.x - length(p.xz), min(p.y, size.y - p.y));
      break;
    }
    case VOLUME_FORM_STAIRS:{
      //int count = max(steps, 1);
      int count = steps;
      float run = (size.x * 2.0) / float(count);
      float rise = (size.y - VOLUME_FORM_STAIRS_FOOT) / float(count);
      float x = p.x + size.x;
      float y = p.y - VOLUME_FORM_STAIRS_FOOT;
      int first = int(floor(((x + y) - rise) / (run + rise)));
      result = -1e6;
      for(int index = clamp(first, 0, count - 1); index <= clamp(first + 1, 0, count - 1); index++){
        result = max(result, min(x - (float(index) * run), (float(index + 1) * rise) - y));
      }
      result = min(min(result, size.x - p.x), min(size.z - abs(p.z), p.y));
      break;
    }
    case VOLUME_FORM_TOWER:{
      float top = size.x * VOLUME_FORM_TOWER_TOP;
      float ring = min(max(top * 0.35, 0.25), min(1.0, top * 0.5));
      float battlement = min(max(ring * 1.2, 0.3), 0.7);
      /*
      float body;
      int count;
      if((size.y < (battlement + VOLUME_FORM_FOOT + 0.3)) || (top < 0.3)){
        body = size.y;
        count = 0;
      }else{
        body = size.y - battlement;
        if(steps > 0){
          count = steps;
        }else{
          float width = min(max(ring * 1.4, 0.35), 1.2);
          count = int(round((VOLUME_TWO_PI * (top - (ring * 0.5))) / (2.0 * width)));
        }
        count = clamp(count, 3, VOLUME_FORM_MAXIMUM_PIECES - VOLUME_FORM_TOWER_SLICES);
      }
      */
      int count = steps;
      float body = (count == 0) ? size.y : (size.y - battlement);
      float radius = length(p.xz);
      top = volumeFormTowerRadius(size, body, body);
      result = min(volumeFormTowerRadius(size, body, p.y) - radius, min(p.y, body - p.y));
      if(count > 0){
        float segment = VOLUME_PI / float(count);
        float angle = atan(p.z, p.x);
        if(angle < 0.0){
          angle += VOLUME_TWO_PI;
        }
        int index = int(floor(angle / segment));
        float local = angle - (float(index) * segment);
        float merlon = min(local, segment - local) * max(radius, 0.1);
        if((index & 1) != 0){
          merlon = -merlon;
        }
        merlon = min(min(min(top - radius, radius - (top - ring)), merlon), min(p.y, size.y - p.y));
        result = max(result, merlon);
      }
      break;
    }
    case VOLUME_FORM_WALL:{
      float battlement = min(max(size.z * 2.4, 0.3), 0.7);
      /*
      float body, width;
      int count;
      if(size.y < (battlement + VOLUME_FORM_FOOT + 0.3)){
        body = size.y;
        width = 0.0;
        count = 0;
      }else{
        body = size.y - battlement;
        if(steps > 0){
          count = steps;
        }else{
          count = int(round((((2.0 * size.x) / min(max(size.z * 2.0, 0.5), 1.2)) + 1.0) * 0.5));
        }
        count = clamp(count, 1, min(VOLUME_FORM_MAXIMUM_PIECES - 1, max(1, int(floor((((2.0 * size.x) / 0.3) + 1.0) * 0.5)))));
        width = (2.0 * size.x) / float((2 * count) - 1);
      }
      */
      int count = steps;
      float body = (count == 0) ? size.y : (size.y - battlement);
      result = min(min(size.x - abs(p.x), size.z - abs(p.z)), min(p.y, body - p.y));
      if(count > 0){
        float width = (2.0 * size.x) / float((2 * count) - 1);
        int index = clamp(int(round((((p.x + size.x) / width) - 0.5) * 0.5)), 0, count - 1);
        float x = p.x - ((-size.x) + (width * (float(2 * index) + 0.5)));
        float merlon = min(min((width * 0.5) - abs(x), size.z - abs(p.z)), min(p.y, size.y - p.y));
        result = max(result, merlon);
      }
      break;
    }
    case VOLUME_FORM_SPIRAL:{
      float height = max(size.y - VOLUME_FORM_FOOT, 0.3);
      float column = min(max(size.x * 0.18, 0.25), 0.6);
      //int count = (steps > 0) ? steps : int(round(height / 0.3));
      //count = clamp(count, 3, VOLUME_FORM_MAXIMUM_PIECES - 1);
      int count = steps;
      float rise = height / float(count);
      //float middle = (column + size.x) * 0.5;
      //float segment = VOLUME_TWO_PI / float(max(8, int(round((VOLUME_TWO_PI * middle) / 0.55))));
      float segment = VOLUME_TWO_PI / float(stepsPerTurn);
      float slab = min(max(rise * 1.5, 0.4), 0.6);
      float radius = length(p.xz);
      result = min(column - radius, min(p.y, size.y - p.y));
      float angle = atan(p.z, p.x);
      if(angle < 0.0){
        angle += VOLUME_TWO_PI;
      }
      int index = int(floor(angle / segment));
      float local = angle - (float(index) * segment);
      float stepWidth = (min(local, segment - local) * max(radius, 0.1)) + 0.03;
      //int turn = int(round(VOLUME_TWO_PI / segment));
      int turn = stepsPerTurn;
      while(index < count){
        float top = VOLUME_FORM_FOOT + (float(index + 1) * rise);
        result = max(result, min(min(min(size.x - radius, radius - (column - 0.1)), stepWidth), min(p.y - max(top - slab, 0.0), top - p.y)));
        index += turn;
      }
      break;
    }
    default:{
      result = size.x - length(p);
      break;
    }
  }
  return result;
}

// The mask at a column for the layers of the stroke: the largest signed distance to their edge in meters (positive
// inside) in x, the largest covered share in y; nothing masked without mask bits
vec2 volumeMaskAt(const in VolumeStroke stroke, const in ivec2 column){
  uint maskBits = stroke.kindFlagsMaskShape.z & 15u;
  if(maskBits == 0u){
    return vec2(-1e6, 0.0);
  }
  ivec2 c = volumeWrapColumn(column);
  int last = volume.columnResolution - 1;
  vec2 uv = vec2(c);
  if(c.x == last){
    uv.x -= 0.5;
    if(c.y == last){
      uv.y -= 0.5;
    }
  }else if(c.y == last){
    uv.y -= 0.5;
  }
  uv /= float(volume.columnResolution);
  vec4 distances = planetMaskMapDistances(uMaskMap, uv);
  float texelMeters = (sqrt(4.0 * VOLUME_PI) / float(textureSize(uMaskMap, 0).x)) * volumeHeightMapColumnHeight(uTextureHeightMap, c);
  vec4 selected = vec4(notEqual(uvec4(maskBits) & uvec4(1u, 2u, 4u, 8u), uvec4(0u)));
  vec4 meters = mix(vec4(-1e6), (distances / float(PLANET_MASKMAP_DISTANCE_UNITS)) * texelMeters, selected);
  return vec2(max(max(meters.x, meters.y), max(meters.z, meters.w)), planetMaskMapLayerCoverage(distances, maskBits));
}

#include "planet_volume_brush.glsl"

// The composed field at any planet-local position: bilinear over the four columns around it, linear between the two
// levels around it
float volumeSampleAt(const in vec3 position){
  vec2 uv = octPlanetUnsignedEncode(normalize(position));
  vec2 columnAt = uv * float(volume.columnResolution);
  ivec2 column = ivec2(floor(columnAt));
  vec2 fraction = columnAt - vec2(column);
  float levelAt = clamp((length(position) - volume.bottomRadius) / volume.levelHeight, 1.0, float(volume.countLevels) - 2.0);
  int level = int(floor(levelAt));
  float levelFraction = levelAt - float(level);
  float v00 = mix(volumeGetValue(uTextureHeightMap, ivec3(column, level)), volumeGetValue(uTextureHeightMap, ivec3(column, level + 1)), levelFraction);
  float v10 = mix(volumeGetValue(uTextureHeightMap, ivec3(column + ivec2(1, 0), level)), volumeGetValue(uTextureHeightMap, ivec3(column + ivec2(1, 0), level + 1)), levelFraction);
  float v01 = mix(volumeGetValue(uTextureHeightMap, ivec3(column + ivec2(0, 1), level)), volumeGetValue(uTextureHeightMap, ivec3(column + ivec2(0, 1), level + 1)), levelFraction);
  float v11 = mix(volumeGetValue(uTextureHeightMap, ivec3(column + ivec2(1, 1), level)), volumeGetValue(uTextureHeightMap, ivec3(column + ivec2(1, 1), level + 1)), levelFraction);
  return mix(mix(v00, v10, fraction.x), mix(v01, v11, fraction.x), fraction.y);
}

#endif
