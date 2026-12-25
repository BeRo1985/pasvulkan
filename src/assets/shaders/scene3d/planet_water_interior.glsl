#ifndef PLANET_WATER_INTERIOR_GLSL
#define PLANET_WATER_INTERIOR_GLSL

// All offsets refer to 32-bit words. Storey and texel references inside the
// geometry are array indices, with no addresses retained across generations.
layout(buffer_reference, std430, buffer_reference_align = 4) readonly buffer WaterInteriorData {
  uint w[];
};

const uint wiNone = 0xffffffffu;
const uint wiOpen = 0x7fffffffu;
const float wiUnits = 1048576.0;
const uint wiHeader = 1056u;
const uint wiReserved = 1u;
const uint wiSplit = 2u;
const uint wiSubmerged = 1u;
const uint wiVolume = 2u;
const uint wiEnclosed = 4u;
const uint wiFull = 8u;

// The shoreline joins the midpoints of the two edges separating wet
// from dry. One wet corner has just one triangle, so repeat an endpoint
// for the other triangle. Three connected corners share the midpoint
// of that shoreline. No edge passes through the dry sample.
vec2 wiShoreCenter(uint present){
  int count = bitCount(present);
  if(count == 1){
    return vec2(0.5, float(uint(findLSB(present)) >> 1u));
  }
  if(count == 3){
    uint missing = uint(findLSB(15u ^ present));
    return vec2(0.25) + vec2(missing & 1u, missing >> 1u) * 0.5;
  }
  return vec2(0.5);
}

// A dry crossing is shared by the two cells on that edge. Two bits
// per edge in the quad record select the crossing along the wet side.
// The two horizontal edges precede the two vertical ones.
vec2 wiBankPoint(uint mode, uint source, uint side){
  uint edge = (side == 1u) ? (source >> 1u) : (2u + (source & 1u));
  uint code = (mode >> (22u + edge * 2u)) & 3u;
  float fraction = (code == 0u) ? 0.5 : ((code == 1u) ? 0.25 : 0.75);
  uint other = source ^ side;
  return mix(vec2(source & 1u, source >> 1u), vec2(other & 1u, other >> 1u), fraction);
}

vec2 wiShoreCenter(uint mode, uint present){
  if((mode & 0x3fc00000u) == 0u){
    return wiShoreCenter(present);
  }
  int count = bitCount(present);
  uint first = uint(findLSB(present));
  if(count == 1){
    return wiBankPoint(mode, first, 1u);
  }
  if(count == 3){
    uint missing = uint(findLSB(15u ^ present));
    return (wiBankPoint(mode, missing ^ 1u, 1u) + wiBankPoint(mode, missing ^ 2u, 2u)) * 0.5;
  }
  // With two connected samples the contour crosses parallel edges.
  uint along = ((present == 3u) || (present == 12u)) ? 1u : 2u;
  return (wiBankPoint(mode, first, along ^ 3u) + wiBankPoint(mode, first ^ along, along ^ 3u)) * 0.5;
}

WaterInteriorData wiRead(uvec2 address){
#ifdef USE_INT64
  return WaterInteriorData(packUint2x32(address));
#else
  return WaterInteriorData(address);
#endif
}

bool wiHasState(){
  return (pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) != 0u;
}

bool wiHasGeometry(){
  return (pushConstants.interiorInfo.x | pushConstants.interiorInfo.y) != 0u;
}

uint wiTexel(WaterInteriorData state, uint slot){
  return state.w[16] + (slot * 12u);
}

uint wiRoom(WaterInteriorData state, uint index){
  return state.w[17] + (index * 10u);
}

uint wiTop(WaterInteriorData state, uint texel){
  return state.w[texel + 1u] + state.w[texel + 2u] - 1u;
}

bool wiManaged(WaterInteriorData state, uint texel){
  return (texel != 0u) && ((state.w[texel + 8u] & 2u) == 0u);
}

// Until the bake has checked connectivity there is no safe way to
// average across a possible wall. Include the bicubic support around
// the stencil and wrap whole tiles in the same way as their texels.
bool wiStencilTouchesStoreys(vec2 uv, float stepSize){
  if(!wiHasState()){
    return false;
  }
  WaterInteriorData state = wiRead(pushConstants.storeysInfo);
  uint count = state.w[4];
  if(count == 0u){
    return false;
  }
  int width = int(state.w[1]);
  if((stepSize >= 64.0) || ((width & 63) != 0)){
    return true;
  }
  ivec2 center = ivec2(floor(uv * float(width)));
  int radius = int(ceil(stepSize)) + 2;
  ivec2 first = center - ivec2(radius);
  ivec2 last = center + ivec2(radius);
  uvec2 directory = uvec2(state.w[36], state.w[37]);
  if((directory.x | directory.y) == 0u){
    // A mirror can have just a sorted list. Away from the folds it
    // still bounds the affected rows.
    if(any(lessThan(first, ivec2(0))) || any(greaterThanEqual(last, ivec2(width)))){
      return true;
    }
    return (uint(first.y) <= state.w[wiTexel(state, count - 1u)] / uint(width)) &&
           (uint(last.y) >= state.w[wiTexel(state, 0u)] / uint(width));
  }
  WaterInteriorData tiles = wiRead(directory);
  first >>= 6;
  last >>= 6;
  int axis = width >> 6;
  for(int y = first.y; y <= last.y; y++){
    for(int x = first.x; x <= last.x; x++){
      ivec2 tile = wrapOctahedralTexelCoordinates(ivec2(x, y), ivec2(axis));
      uint entry = tiles.w[4 + tile.y * axis + tile.x];
      if((entry != 0u) && (entry <= tiles.w[0])){
        return true;
      }
    }
  }
  return false;
}

// The directory rejects most queries without searching the sparse array.
// Imported graphs can consist of the sorted array alone.
uint wiFind(WaterInteriorData state, uvec2 p){
  uint width = state.w[1];
  uvec2 directory = uvec2(state.w[36], state.w[37]);
  if((directory.x | directory.y) != 0u){
    WaterInteriorData tiles = wiRead(directory);
    uint tile = tiles.w[4u + (p.y >> 6u) * ((width + 63u) >> 6u) + (p.x >> 6u)];
    if((tile == 0u) || (tile > tiles.w[0])){
      return 0u;
    }
    uint group = (p.y & 56u) | ((p.x >> 3u) & 7u);
    if(tiles.w[4u + tiles.w[2] + ((tile - 1u) << 8u) + (group * 4u)] == 0u){
      return 0u;
    }
  }
  uint key = p.y * width + p.x;
  uint low = 0u;
  uint high = state.w[4];
  while(low < high){
    uint mid = low + ((high - low) >> 1u);
    uint t = wiTexel(state, mid);
    if(state.w[t] < key){
      low = mid + 1u;
    }else if(state.w[t] > key){
      high = mid;
    }else{
      return t;
    }
  }
  return 0u;
}

float wiDepth(WaterInteriorData state, uint texel, uint room){
  float amount = (float(state.w[room + 4u]) * 4294967296.0) + float(state.w[room + 3u]);
  return amount * (65536.0 / (float(state.w[texel + 3u]) * wiUnits));
}

// Compare the integral amount to the clearance times the area before
// converting to metres. A primed siphon stays full under suction.
bool wiRoomFull(WaterInteriorData state, uint texel, uint room){
  if((state.w[room + 5u] & 1u) != 0u){
    return true;
  }
  uint capacityHigh;
  uint capacityLow;
  umulExtended(state.w[room + 2u] - state.w[room + 1u], state.w[texel + 3u], capacityHigh, capacityLow);
  uint lo = state.w[room + 3u];
  uint hi = state.w[room + 4u];
  uint scaledHigh = (hi << 16u) | (lo >> 16u);
  return ((hi >> 16u) != 0u) || (scaledHigh > capacityHigh) ||
         ((scaledHigh == capacityHigh) && ((lo << 16u) >= capacityLow));
}

bool wiOpenBottom(ivec2 position, float bottomRadius, inout float radius){
  if(wiHasState()){
    WaterInteriorData state = wiRead(pushConstants.storeysInfo);
    uint t = wiFind(state, uvec2(position));
    if(wiManaged(state, t)){
      radius = bottomRadius + float(int(state.w[wiRoom(state, wiTop(state, t)) + 1u])) / wiUnits;
      return true;
    }
  }
  return false;
}

// Query the room containing this radius. The air intervals are sorted and
// half-open. A ray through solid rock is never in the lake above the roof.
struct WaterInteriorSample {
  uint flags;
  uint key;
  uint index;
  float bottom;
  float depth;
  float surface;
};

WaterInteriorSample wiSample(vec3 position, float bottomRadius){
  WaterInteriorSample sampleData = WaterInteriorSample(0u, wiNone, wiNone, 0.0, 0.0, 0.0);
  if(!wiHasState()){
    return sampleData;
  }
  WaterInteriorData state = wiRead(pushConstants.storeysInfo);
  float radius = length(position);
  if(!(radius > 0.0) || isinf(radius) || (state.w[4] == 0u)){
    return sampleData;
  }
  uint width = state.w[1];
  vec2 uv = octPlanetUnsignedEncode(position / radius);
  uvec2 p = uvec2(wrapOctahedralTexelCoordinates(ivec2(floor(uv * float(width) + 0.5)), ivec2(width)));
  sampleData.key = p.y * width + p.x;
  uint t = wiFind(state, p);
  if(!wiManaged(state, t)){
    return sampleData;
  }
  sampleData.flags = wiVolume;
  float height = (radius - bottomRadius) * wiUnits;
  uint first = state.w[t + 1u];
  uint end = first + state.w[t + 2u];
  for(uint i = first; i < end; i++){
    uint room = wiRoom(state, i);
    int floorLevel = int(state.w[room + 1u]);
    if(height < float(floorLevel)){
      break;
    }
    bool enclosed = state.w[room + 2u] != wiOpen;
    if(enclosed && (height >= float(int(state.w[room + 2u])))){
      continue;
    }
    sampleData.index = i;
    sampleData.bottom = bottomRadius + float(floorLevel) / wiUnits;
    sampleData.depth = wiDepth(state, t, room);
    if(enclosed){
      sampleData.flags |= wiEnclosed;
      float clearance = float(state.w[room + 2u] - state.w[room + 1u]) / wiUnits;
      if(wiRoomFull(state, t, room)){
        sampleData.flags |= wiFull;
        sampleData.depth = clearance;
      }
    }
    sampleData.surface = sampleData.bottom + sampleData.depth;
    if(((sampleData.flags & wiFull) != 0u) || ((height - float(floorLevel)) < (sampleData.depth * wiUnits))){
      sampleData.flags |= wiSubmerged;
    }
    break;
  }
  return sampleData;
}

uint wiCameraFlags(uint viewIndex){
  return wiHasGeometry() ? wiRead(pushConstants.interiorInfo).w[32u + (viewIndex * 4u)] : 0u;
}

uint wiTreeIndex(uint depth, uvec2 xy){
  uint width = 8u << depth;
  return ((width * width - 64u) / 3u) + xy.y * width + xy.x;
}

uint wiNode(uint depth, uvec2 xy){
  return wiRead(pushConstants.interiorInfo).w[wiHeader + wiTreeIndex(depth, xy)];
}

#endif
