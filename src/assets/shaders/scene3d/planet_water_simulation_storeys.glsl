#ifndef PLANET_WATER_SIMULATION_STOREYS_GLSL
#define PLANET_WATER_SIMULATION_STOREYS_GLSL

// The state used by the storey passes, read between their dispatches. Offsets are in words.
layout(buffer_reference, std430, buffer_reference_align = 4) readonly buffer WaterStoreysState {
  uint w[];
};

// A coupled tick can take several dispatch batches. Start the surface outflow only once,
// then advance the surface and its drivers only after the storeys have committed the tick.
bool waterStoreysPaused(const in bool afterStep){
  if((pushConstants.frameIndex == 0u) || ((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) == 0u)){
    return false;
  }
  const uint stage = WaterStoreysState(pushConstants.storeysInfo).w[48];
  return (stage != 4u) && (afterStep || (stage != 0u));
}

// Look up a texel inside the map. A zero offset means that the surface simulation owns the whole column.
uint waterStoreysTexel(const in uvec2 position){
  if((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) == 0u){
    return 0u;
  }
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  const uvec2 directory = uvec2(state.w[36], state.w[37]);
  const uint width = pushConstants.waterHeightMapResolution;
  // The sparse directory has one entry per 64 by 64 tile and four words per 8 by 8 group.
  // Imported states can have just the sorted texel array.
  if((directory.x | directory.y) != 0u){
    WaterStoreysState tiles = WaterStoreysState(directory);
    const uint tile = tiles.w[4u + ((position.y >> 6u) * ((width + 63u) >> 6u)) + (position.x >> 6u)];
    if((tile == 0u) || (tile > tiles.w[0])){
      return 0u;
    }
    const uint groupIndex = (position.y & 56u) | ((position.x >> 3u) & 7u);
    const uint header = 4u + tiles.w[2] + ((tile - 1u) << 8u) + (groupIndex * 4u);
    if(tiles.w[header] == 0u){
      return 0u;
    }
  }
  const uint key = (position.y * width) + position.x;
  uint low = 0u;
  uint high = state.w[4];
  while(low < high){
    const uint mid = low + ((high - low) >> 1u);
    const uint offset = state.w[16] + (mid * 12u);
    const uint index = state.w[offset];
    if(index < key){
      low = mid + 1u;
    }else if(index > key){
      high = mid;
    }else{
      return offset;
    }
  }
  return 0u;
}

// Bit 1 distinguishes a smooth column. Bits 2 to 5 mark sides owned by the graph in
// the same order as the four flow components (+x, +y, -x, -y). A volume owns every side.
uint waterStoreysFlags(const in uint texel){
  if(texel == 0u){
    return 2u;
  }
  return WaterStoreysState(pushConstants.storeysInfo).w[texel + 8u];
}

bool waterStoreysVolume(const in uint flags){
  return (flags & 2u) == 0u;
}

// Storeys use signed heights relative to bottomRadius, in units of 2^-20 metres.
// The open upper interval also contains points beyond the largest finite height.
int waterStoreysHeight(const in float radius){
  return int(clamp(roundEven((radius - pushConstants.bottomRadius) * 1048576.0), -2147483648.0, 2147483520.0));
}

uint waterStoreysRoom(const in uint texel, const in float radius){
  if(texel == 0u){
    return 0u;
  }
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  const int height = waterStoreysHeight(radius);
  uint room = state.w[17] + (state.w[texel + 1u] * 10u);
  const uint end = room + (state.w[texel + 2u] * 10u);
  while(room < end){
    if(height < int(state.w[room + 1u])){
      break;
    }
    if(height < int(state.w[room + 2u])){
      return room;
    }
    room += 10u;
  }
  return 0u;
}

float waterStoreysAmount(const in WaterStoreysState state, const in uint offset){
  return (float(state.w[offset + 1u]) * 4294967296.0 + float(state.w[offset])) / 1048576.0;
}

// Compressibility changes the pressure head of a full room, never its visible water level.
float waterStoreysColumn(const in uint texel, const in uint room){
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  float height = waterStoreysAmount(state, room + 3u) * (65536.0 / float(state.w[texel + 3u]));
  if(state.w[room + 2u] != 0x7fffffffu){
    // height = min(height, float(state.w[room + 2u] - state.w[room + 1u]) / 1048576.0);
    float clearance = float(state.w[room + 2u] - state.w[room + 1u]) / 1048576.0;
    height = ((state.w[room + 5u] & 1u) != 0u) ? clearance : min(height, clearance);
  }
  return height;
}

float waterStoreysBottom(const in uint room){
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  return pushConstants.bottomRadius + (float(int(state.w[room + 1u])) / 1048576.0);
}

// Edge sides belong to the first endpoint. Across a fold the opposite endpoint has
// the same local side, since both axes of the map reverse there.
uint waterStoreysSide(const in WaterStoreysState state, const in uint edge, const in uint roomIndex){
  uint side = state.w[edge + 2u];
  if(state.w[edge] != roomIndex){
    uint owner = state.w[17] + (state.w[edge] * 10u);
    uint key = state.w[state.w[16] + (state.w[owner] * 12u)];
    uint width = state.w[1];
    uint coordinate = ((side & 1u) == 0u) ? (key % width) : (key / width);
    if(coordinate != ((side < 2u) ? width - 1u : 0u)){
      side ^= 2u;
    }
  }
  return side;
}

uint waterStoreysSides(const in uint flags){
  return waterStoreysVolume(flags) ? 15u : ((flags >> 2u) & 15u);
}

vec4 waterStoreysMaskFlow(const in vec4 flow, const in uint sides){
  return mix(flow, vec4(0.0), bvec4(uvec4(sides) & uvec4(1u, 2u, 4u, 8u)));
}

// Metres of water above the open floor of a volume, or the signed change in metres of a smooth
// column from the transfers the graph actually made, already integrated over the step and area.
float waterStoreysDepth(const in uint texel){
  return uintBitsToFloat(WaterStoreysState(pushConstants.storeysInfo).w[texel + 11u]);
}

// The high 24 bits carry the activity in metres. A pressure change or an active fall keeps
// the tile awake even when the height of the open water did not change.
float waterStoreysActivity(const in uint flags){
  const float movement = uintBitsToFloat(flags & 0xffffff00u);
  return ((flags & 64u) != 0u) ? max(movement, 1.0) : movement;
}

#endif
