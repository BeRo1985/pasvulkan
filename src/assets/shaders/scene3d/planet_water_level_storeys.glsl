#ifndef PLANET_WATER_LEVEL_STOREYS_GLSL
#define PLANET_WATER_LEVEL_STOREYS_GLSL

// The simulation and the bake use the same sparse lookup. Both maps have
// the same resolution, with a shorter field name in the bake's push block.
#define waterHeightMapResolution resolution
#include "planet_water_simulation_storeys.glsl"
#undef waterHeightMapResolution

const float waterLevelUnits = 1048576.0;

// Test the whole stencil once per workgroup. A block outside the sparse
// domain then does no per-texel lookups, even for a widely spaced stencil.
bool waterLevelNearStoreys(ivec2 origin, int radius){
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  uint count = state.w[4];
  if(count == 0u){
    return false;
  }
  int width = int(pushConstants.resolution);
  if(radius >= width){
    return true;
  }
  ivec2 first = origin - ivec2(radius);
  ivec2 last = origin + ivec2((WORKGROUP_SIZE - 1) + radius);
  uvec2 directory = uvec2(state.w[36], state.w[37]);
  if((directory.x | directory.y) == 0u){
    // Imported geometry may have only the sorted columns. Reject whole
    // strips of rows away from the folds, where their order is unchanged.
    if(any(lessThan(first, ivec2(0))) || any(greaterThanEqual(last, ivec2(width)))){
      return true;
    }
    uint firstRow = state.w[state.w[16]] / uint(width);
    uint lastRow = state.w[state.w[16] + ((count - 1u) * 12u)] / uint(width);
    return (uint(first.y) <= lastRow) && (uint(last.y) >= firstRow);
  }
  WaterStoreysState tiles = WaterStoreysState(directory);
  first >>= 3;
  last >>= 3;
  for(int y = first.y; y <= last.y; y++){
    for(int x = first.x; x <= last.x; x++){
      uvec2 group = uvec2(wrapOctahedralTexelCoordinates(ivec2(x, y), ivec2(width >> 3)));
      uint tile = tiles.w[4u + (group.y >> 3u) * ((uint(width) + 63u) >> 6u) + (group.x >> 3u)];
      if((tile != 0u) && (tile <= tiles.w[0])){
        uint local = ((group.y & 7u) << 3u) | (group.x & 7u);
        uint head = 4u + tiles.w[2] + ((tile - 1u) << 8u) + (local * 4u);
        if(tiles.w[head] != 0u){
          return true;
        }
      }
    }
  }
  return false;
}

uint waterLevelOpenRoom(WaterStoreysState state, uint texel){
  return state.w[texel + 1u] + state.w[texel + 2u] - 1u;
}

float getTerrainRadiusAt(ivec2 texel, uint slot){
  if((slot != 0u) && waterStoreysVolume(waterStoreysFlags(slot))){
    WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
    uint room = state.w[17] + waterLevelOpenRoom(state, slot) * 10u;
    return waterStoreysBottom(room);
  }
  return getTerrainRadiusAt(texel);
}

// The last completed step lists its falls in ascending edge order.
bool waterLevelFalling(WaterStoreysState state, uint edge){
  uint low = 0u;
  uint high = state.w[9];
  while(low < high){
    uint mid = low + ((high - low) >> 1u);
    uint index = state.w[state.w[21] + (mid * 7u)];
    if(index < edge){
      low = mid + 1u;
    }else if(index > edge){
      high = mid;
    }else{
      return true;
    }
  }
  return false;
}

// A pair of open intervals overlaps above any roof. Only a wet opening
// shared by the two actual free surfaces joins their rendered levels.
bool waterLevelJoined(ivec2 a, uint ta, ivec2 b, uint tb){
  if(!waterStoreysVolume(waterStoreysFlags(ta)) && !waterStoreysVolume(waterStoreysFlags(tb))){
    return true;
  }
  if((ta == 0u) || (tb == 0u)){
    return false;
  }
  if(ta == tb){
    return true;
  }
  float da = texelFetch(uTextureWaterMap, a, 0).x;
  float db = texelFetch(uTextureWaterMap, b, 0).x;
  if((da <= 1e-7) || (db <= 1e-7)){
    return false;
  }
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  uint ia = waterLevelOpenRoom(state, ta);
  uint ib = waterLevelOpenRoom(state, tb);
  uint ra = state.w[17] + ia * 10u;
  uint rb = state.w[17] + ib * 10u;
  if(((state.w[ra + 5u] | state.w[rb + 5u]) & 1u) != 0u){
    return false;
  }
  uint first = state.w[22] + state.w[ra + 8u];
  uint end = first + state.w[ra + 9u];
  for(uint j = first; j < end; j++){
    uint index = state.w[j];
    uint edge = state.w[18] + (index * 18u);
    uint other = (state.w[edge] == ia) ? state.w[edge + 1u] : state.w[edge];
    if(other == ib){
      uint lip = state.w[edge + 3u];
      return (da * waterLevelUnits > float(lip - state.w[ra + 1u])) &&
             (db * waterLevelUnits > float(lip - state.w[rb + 1u])) &&
             !waterLevelFalling(state, index);
    }
  }
  return false;
}

// Walk in the unfolded grid and wrap each point separately. A diagonal
// needs both routes around the corner, and a long stride needs every link.
bool waterLevelConnected(ivec2 texel, uint center, ivec2 direction, int stride, out uint neighbor){
  ivec2 size = ivec2(pushConstants.resolution);
  ivec2 a = texel;
  uint ta = center;
  neighbor = center;
  [[dont_unroll]] for(int i = 0; i < stride; i++){
    ivec2 b = wrapOctahedralTexelCoordinates(texel + direction, size);
    neighbor = waterStoreysTexel(uvec2(b));
    if((direction.x != 0) && (direction.y != 0)){
      for(int axis = 0; axis < 2; axis++){
        ivec2 side = (axis == 0) ? ivec2(direction.x, 0) : ivec2(0, direction.y);
        ivec2 corner = wrapOctahedralTexelCoordinates(texel + side, size);
        uint tc = waterStoreysTexel(uvec2(corner));
        if(!waterLevelJoined(a, ta, corner, tc) || !waterLevelJoined(corner, tc, b, neighbor)){
          return false;
        }
      }
    }else if(!waterLevelJoined(a, ta, b, neighbor)){
      return false;
    }
    texel += direction;
    a = b;
    ta = neighbor;
  }
  return true;
}

// Express outgoing graph transfers in the same units as the four surface
// pipes. At a fold the reverse direction has the same local side number.
vec4 waterLevelOutflow(ivec2 texel, uint slot){
  uint flags = waterStoreysFlags(slot);
  vec4 flow = waterStoreysVolume(flags) ? vec4(0.0) : vec4(inWaterFlowMap.values[getFlowMapIndex(texel)]);
  if((slot == 0u) || (pushConstants.flowStepTime <= 0.0)){
    return flow;
  }
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  uint index = waterLevelOpenRoom(state, slot);
  uint room = state.w[17] + (index * 10u);
  uint first = state.w[22] + state.w[room + 8u];
  uint end = first + state.w[room + 9u];
  float scale = 65536.0 / (float(state.w[slot + 3u]) * pushConstants.flowStepTime);
  for(uint j = first; j < end; j++){
    uint edge = state.w[18] + (state.w[j] * 18u);
    bool forward = state.w[edge] == index;
    uint amount = edge + (forward ? 10u : 12u);
    uint side = waterStoreysSide(state, edge, index);
    flow[side] += waterStoreysAmount(state, amount) * scale;
  }
  return flow;
}

#endif
