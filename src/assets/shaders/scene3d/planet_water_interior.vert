#version 460 core
#pragma shader_stage(vertex)
#extension GL_EXT_multiview : enable
#extension GL_ARB_separate_shader_objects : enable
#extension GL_ARB_shading_language_420pack : enable
#extension GL_EXT_nonuniform_qualifier : enable
#extension GL_EXT_control_flow_attributes : enable
#extension GL_GOOGLE_include_directive : enable

#include "bufferreference_definitions.glsl"

layout(constant_id = 47) const bool CAVE_WATER = false;

layout(location = 0) out OutBlock {
  vec3 localPosition;
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  vec3 cameraRelativePosition;
  float mapValue;
  float waterOverSurface;
  float drawnColumn;
  float runSpeed;
  vec3 pointNormal;
  float underWater;
  flat uint meshletID;
} outBlock;

out gl_PerVertex {
  vec4 gl_Position;
  float gl_PointSize;
  float gl_ClipDistance[];
};

struct View {
  mat4 viewMatrix;
  mat4 projectionMatrix;
  mat4 inverseViewMatrix;
  mat4 inverseProjectionMatrix;
};

#define PLANETS
#include "globaldescriptorset.glsl"
#undef PLANETS

layout(set = 1, binding = 0, std140) uniform uboViews {
  View views[256];
} uView;
layout(set = 2, binding = 0) uniform sampler2D uPlanetTextures[];
layout(set = 2, binding = 0) uniform sampler2DArray uPlanetArrayTextures[];

#define PLANET_WATER
#include "planet_renderpass.glsl"
#include "planet_textures.glsl"
#include "octahedral.glsl"
#include "octahedralmap.glsl"

uint viewIndex = pushConstants.viewBaseIndex + uint(gl_ViewIndex);
mat4 viewMatrix = uView.views[viewIndex].viewMatrix;
mat4 projectionMatrix = uView.views[viewIndex].projectionMatrix;
mat4 inverseViewMatrix = uView.views[viewIndex].inverseViewMatrix;
vec3 planetCenter = vec3(0.0);
float planetBottomRadius = planetData.bottomRadiusTopRadiusHeightMapScale.x;
float planetTopRadius = planetData.bottomRadiusTopRadiusHeightMapScale.y;
mat4 planetModelMatrix = planetData.modelMatrix;
mat4 planetInverseModelMatrix = inverse(planetModelMatrix);

#define WATER_INTERIOR_VERTEX
#include "planet_water.glsl"
#undef WATER_INTERIOR_VERTEX

#define WATER_GRID_SET 3
#define WATER_GRID_NODES_BINDING 3
#define WATER_GRID_STATE_BINDING 4
#include "planet_water_grid.glsl"

vec2 wiCorner(uint corner){
  return vec2(corner & 1u, corner >> 1u);
}

// Estimate the projected sky area at an open point below the original
// ground. For a circular opening of radius r and rise h the cosine
// weighted fraction of the hemisphere is r^2 / (r^2 + h^2). Locate
// the lip in four tangent directions, independently of the camera.
float wiSkyArea(vec3 up, float radius, float rise, float spacing, uint width){
  vec3 axis = normalize(cross(up, (abs(up.y) < 0.9) ? vec3(0, 1, 0) : vec3(1, 0, 0)));
  vec3 across = cross(up, axis);
  vec3 point = up * radius;
  float area = 0.0;
  [[dont_unroll]] for(int i = 0; i < 4; i++){
    vec3 along = ((i < 2) ? axis : across) * (((i & 1) == 0) ? 1.0 : -1.0);
    float lower = 0.0;
    float upper = rise * 2.0;
    float obstruction = 0.0;
    // Start near the point so a further opening cannot erase a
    // nearer rim. Refine the first obstruction in the same loop.
    float distanceAlong = max(spacing, rise * 0.125);
    [[dont_unroll]] for(int j = 0; j < 8; j++){
      vec2 uv = octPlanetUnsignedEncode(normalize(point + along * distanceAlong));
      ivec2 q = wrapOctahedralTexelCoordinates(ivec2(floor(uv * float(width) + 0.5)), ivec2(width));
      float ground = mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], q, 0).x);
      wiOpenBottom(q, planetBottomRadius, ground);
      if(ground > radius + max(spacing, rise * 0.5)){
        upper = distanceAlong;
        obstruction = ground - radius;
      }else{
        lower = distanceAlong;
      }
      if(obstruction > 0.0){
        if(upper - lower <= 0.5 * spacing){
          break;
        }
        distanceAlong = 0.5 * (lower + upper);
      }else{
        if(distanceAlong >= upper){
          break;
        }
        distanceAlong = min(upper, distanceAlong * 2.0);
      }
    }
    float r = 0.5 * (lower + upper);
    area += (r * r) / (r * r + obstruction * obstruction);
  }
  return mix(1.0, 0.25 * area, smoothstep(0.0, spacing, rise));
}

// Only an open layer below the uncut terrain needs a local horizon.
// Trace the reflected direction up to the original ground shell. A
// shaft can admit vertical light and still hide the sky at grazing
// angles. Test the actual floor of the open interval at each tap.
//float wiSkyOcclusion(vec2 uv, float radius, uint width){
float wiSkyOcclusion(vec2 uv, inout float radius, uint width, out float skyArea){
  skyArea = 1.0;
  ivec2 size = ivec2(width);
  ivec2 p = wrapOctahedralTexelCoordinates(ivec2(round(uv * float(width))), size);
  float shell = mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], p, 0).x);
  float rise = shell - radius;
  if((rise <= 0.0) || !(radius > 1e-6)){
    return 0.0;
  }
  WaterInteriorData state = wiRead(pushConstants.storeysInfo);
  //if(!wiManaged(state, wiFind(state, uvec2(p)))){
  uint t = wiFind(state, uvec2(p));
  if(!wiManaged(state, t)){
    return 0.0;
  }
  vec3 up = octPlanetUnsignedDecode(uv);
  uint room = wiRoom(state, wiTop(state, t));
  float depth = texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERMAP], p, 0).x;
  if(!(depth > 0.0)){
    return 0.0;
  }
  // The same still-water support as the enclosed draw. A sheltered
  // opening has little wind fetch. Taper only the visual displacement,
  // leaving the full outdoor swell once half the sky is visible.
  float still = planetBottomRadius + (float(int(state.w[room + 1u])) + depth * wiUnits) / wiUnits;
  rise = shell - still;
  if(!(rise > 0.0)){
    return 0.0;
  }
  float spacing = (still * 3.5449077) / float(width);
  skyArea = wiSkyArea(up, still, rise, spacing, width);
  if(skyArea < 0.5){
    radius = mix(still, radius, smoothstep(0.0, 0.5, skyArea));
  }
  rise = shell - radius;
  vec3 point = up * radius;
  vec3 eye = (planetInverseModelMatrix * vec4(inverseViewMatrix[3].xyz, 1.0)).xyz;
  vec3 ray = point - eye;
  if(dot(ray, ray) <= 1e-20){
    return 0.0;
  }
  ray = reflect(normalize(ray), up);
  float radial = max(0.0, dot(ray, point));
  float delta = rise * (radius + shell);
  float distanceToShell = delta / (sqrt(radial * radial + delta) + radial);
  //float spacing = (radius * 3.5449077) / float(width);
  float blocked = 0.0;
  [[dont_unroll]] for(int i = 1; i <= 4; i++){
    vec3 probe = point + ray * (distanceToShell * (float(i) * 0.2));
    float height = length(probe);
    vec2 sampleUV = octPlanetUnsignedEncode(probe / height);
    ivec2 q = wrapOctahedralTexelCoordinates(ivec2(floor(sampleUV * float(width) + 0.5)), size);
    float ground = mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], q, 0).x);
    wiOpenBottom(q, planetBottomRadius, ground);
    blocked = max(blocked, smoothstep(-spacing, spacing, ground - height));
    if(blocked >= 1.0){
      break;
    }
  }
  return smoothstep(0.0, spacing, rise) * blocked;
}

void main(){
  WaterInteriorData data = WaterInteriorData(pushConstants.interiorInfo);
  uint width = data.w[30];
  uint axis = width >> 4u;
  uint instance = uint(gl_InstanceIndex) + (CAVE_WATER ? data.w[26] : 0u);
  uint record = wiHeader + 6u * axis * axis + 8u * instance;
  uint key = data.w[record];
  uint mode = data.w[record + 1u];
  vec2 origin = vec2(key % width, key / width);
  uint vertex = uint(gl_VertexIndex);
  uint source = ((mode & 4u) == 0u) ? vertex : (mode & 3u);
  uint side = vertex ^ source;
  vec2 uv = (origin + 0.5 * (wiCorner(source) + wiCorner(vertex))) / float(width);
  uint mask = 1u << source;
  bool midpoint = ((side == 1u) && ((mode & 4096u) != 0u)) ||
                  ((side == 2u) && ((mode & 8192u) != 0u));
  if(midpoint){
    mask |= 1u << vertex;
  }else if(side == 3u){
    mask = (mode >> 4u) & 15u;
    //uv = (origin + wiShoreCenter(mask)) / float(width);
    uv = (origin + wiShoreCenter(mode, mask)) / float(width);
  }else if(side != 0u){
    uv = (origin + wiBankPoint(mode, source, side)) / float(width);
  }

  // On a connected edge the midpoint is on the straight segment of the
  // adjacent triangle, even when that triangle belongs to a whole quad.
  // At a bank continue the source level into the wall instead.
  vec3 localPosition = vec3(0.0);
  vec2 drawData = vec2(0.0);
  vec2 surface = vec2(0.0);
  float skyCover = 0.0;
  float diffuseSky = 0.0;
  float windAccess = 0.0;
  // Visit just the contributing corners in ascending order. Keep
  // a single copy of the full surface stencil in the open variant.
  //[[dont_unroll]] for(uint i = 0u; i < 4u; i++){
  //  if((mask & (1u << i)) == 0u){
  //    continue;
  //  }
  [[dont_unroll]] for(uint remaining = mask; remaining != 0u; remaining &= remaining - 1u){
    uint i = uint(findLSB(remaining));
    vec2 sampleUV = (origin + wiCorner(i)) / float(width);
    vec2 values;
    vec2 draw;
    //if((mode & (256u << i)) == 0u){
    //if((mode & (16384u << i)) == 0u){
    if(!CAVE_WATER && ((mode & (16384u << i)) == 0u)){
      values = waterGridPointSurface(sampleUV, 0.0, draw);
      values.x = (values.x > 1e-6) ? clamp(values.x, planetBottomRadius * 0.5, planetTopRadius) : 1e-6;
    }else{
      float depth = unpackHalf2x16(data.w[record + 6u + (i >> 1u)])[i & 1u];
      //values = vec2(planetBottomRadius + uintBitsToFloat(data.w[record + 2u + i]), depth);
      values = vec2(uintBitsToFloat(data.w[record + 2u + i]), depth);
      //draw = vec2(depth, 0.0);
      draw = ((mode & (256u << i)) != 0u) ? vec2(depth, 0.0) :
             vec2(depth, getWaterDrawData(octPlanetUnsignedDecode(sampleUV), depth).y);
    }
    // Average the same values at shared straight-edge midpoints.
    float cover = ((mode & (16384u << i)) != 0u) ? 1.0 : (((mode & (262144u << i)) != 0u) ? 0.5 : 0.0);
    //if(!CAVE_WATER && (cover < 1.0) && (values.y > 0.0)){
    //  cover = max(cover, wiSkyOcclusion(sampleUV, values.x, width));
    //}
    float skyArea = 1.0;
    float shelter = cover;
    if(!CAVE_WATER && (shelter < 1.0) && (values.y > 0.0)){
      cover = max(cover, wiSkyOcclusion(sampleUV, values.x, width, skyArea));
    }
    skyCover += cover;
    diffuseSky += (1.0 - shelter) * skyArea;
    windAccess += (1.0 - shelter) * smoothstep(0.0, 0.5, skyArea);
    localPosition += octPlanetUnsignedDecode(sampleUV) * values.x;
    surface += values;
    drawData += draw;
  }
  float weight = 1.0 / float(bitCount(mask));
  surface *= weight;
  drawData *= weight;
  vec3 sphereNormal = octPlanetUnsignedDecode(uv);
  localPosition = midpoint ? (localPosition * 0.5) : (sphereNormal * surface.x);
  mat4 viewProjectionMatrix = projectionMatrix * viewMatrix;
  vec3 position = (planetModelMatrix * vec4(localPosition, 1.0)).xyz;
  vec4 viewSpacePosition = viewMatrix * vec4(position, 1.0);

  outBlock.localPosition = localPosition;
  outBlock.position = position;
  outBlock.sphereNormal = sphereNormal;
  outBlock.normal = normalize((planetData.normalMatrix * vec4(sphereNormal, 0.0)).xyz);
  // Only interior records consume this channel as sky occlusion.
  outBlock.normal.x = skyCover * weight;
  outBlock.normal.yz = vec2(diffuseSky, windAccess) * weight;
  outBlock.worldSpacePosition = position;
  outBlock.viewSpacePosition = viewSpacePosition.xyz / viewSpacePosition.w;
  outBlock.cameraRelativePosition = position - inverseViewMatrix[3].xyz;
  // A shared corner must have the same shading on both draws. Only
  // interior records use this varying for the sheltered fraction.
  //outBlock.mapValue = mapHeight(localPosition, surface.x);
  float covered = float(bitCount(mask & (mode >> 14u)));
  float fringe = float(bitCount(mask & (mode >> 18u)));
  outBlock.mapValue = (covered + 0.5 * fringe) * weight;
  outBlock.waterOverSurface = (surface.y > 1e-6) ? 1.0 : 0.0;
  outBlock.drawnColumn = drawData.x;
  outBlock.runSpeed = drawData.y;
  outBlock.pointNormal = CAVE_WATER ? sphereNormal : getWaterPointNormal(uv, 1);
  outBlock.underWater = float((wiCameraFlags(viewIndex) & wiSubmerged) != 0u);
  //outBlock.meshletID = 0u;
  outBlock.meshletID = 0x10000000u;
  gl_Position = viewProjectionMatrix * vec4(position, 1.0);
}
