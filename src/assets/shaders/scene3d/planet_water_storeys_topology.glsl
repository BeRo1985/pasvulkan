#ifndef PLANET_WATER_STOREYS_TOPOLOGY_GLSL
#define PLANET_WATER_STOREYS_TOPOLOGY_GLSL

// The two states never alias. The old one may be a provisional predecessor while
// preparing the geometry. Only the application reads its amounts and edge memory.
const uint wtNone = 0xffffffffu;
const uint wtMixed = 0xfffffffeu;
const uint wtOpen = 0x7fffffffu;

uint wtGroup(){
  return gl_WorkGroupID.x + (gl_NumWorkGroups.x * gl_WorkGroupID.y);
}

uint wtIndex(){
  return (wtGroup() << 6u) + gl_LocalInvocationIndex;
}

// Read status once per workgroup, including in passes that can signal a failure.
// Either all lanes enter a scan or none do.
shared uint wtStatus;

bool wtReady(){
  WSBuffer s = WSBuffer(ws.state);
  if(gl_LocalInvocationIndex == 0u){
    wtStatus = atomicOr(s.w[0], 0u);
  }
  barrier();
  return wtStatus == 0u;
}

uint wtFindTexel(WSBuffer s, uint key){
  uint left = 0u;
  uint right = s.w[4];
  while(left < right){
    uint mid = left + ((right - left) >> 1u);
    uint index = s.w[wsTexel(s, mid)];
    if(index < key){
      left = mid + 1u;
    }else if(index > key){
      right = mid;
    }else{
      return mid;
    }
  }
  return wtNone;
}

// Side order +x,+y,-x,-y. A single step across an octahedral fold
// mirrors both coordinates after wrapping.
uint wtNeighbor(uint key, uint side, uint width){
  uint x = key % width;
  uint y = key / width;
  if(side == 0u){
    x++;
  }else if(side == 1u){
    y++;
  }else if(side == 2u){
    x--;
  }else{
    y--;
  }
  if((x >= width) || (y >= width)){
    x = (width - 1u) - ((x == wtNone) ? (width - 1u) : ((x == width) ? 0u : x));
    y = (width - 1u) - ((y == wtNone) ? (width - 1u) : ((y == width) ? 0u : y));
  }
  return (y * width) + x;
}

// Scratch: dispatch commands, local scans, block sums, old and new storey data.
// All offsets use capacities, so no CPU readback is needed to size any pass.
uint wtScanCapacity(){
  WSBuffer s = WSBuffer(ws.state);
  WSBuffer prev = WSBuffer(ws.previous);
  return max(max(ws.countTexels, s.w[11]), prev.w[11] + prev.w[13]);
}

uint wtBlockSums(){
  return 128u + (wtScanCapacity() * 2u);
}

uint wtOld(uint i){
  return wtBlockSums() + (((wtScanCapacity() + 63u) >> 6u) * 2u) + (i * 8u);
}

uint wtNew(uint i){
  WSBuffer prev = WSBuffer(ws.previous);
  return wtOld(prev.w[11]) + (i * 3u);
}

shared uvec2 wtScanData[64];

uvec2 wtInclusive(uvec2 value){
  uint lane = gl_LocalInvocationIndex;
  wtScanData[lane] = value;
  barrier();
  for(uint stepSize = 1u; stepSize < 64u; stepSize <<= 1u){
    uvec2 addend = (lane >= stepSize) ? wtScanData[lane - stepSize] : uvec2(0u);
    barrier();
    value += addend;
    wtScanData[lane] = value;
    barrier();
  }
  return value;
}

// A workgroup scans its own block, a second dispatch scans the block
// sums, and consumers add the two exclusive prefixes as they read them.
void wtLocalScan(uint count, uvec2 value){
  if((wtGroup() << 6u) < count){
    WSBuffer tmp = WSBuffer(ws.scratch);
    uint index = wtIndex();
    uvec2 inclusive = wtInclusive(value);
    if(index < count){
      uint dest = 128u + (index * 2u);
      tmp.w[dest] = inclusive.x - value.x;
      tmp.w[dest + 1u] = inclusive.y - value.y;
    }
    if(gl_LocalInvocationIndex == 63u){
      uint dest = wtBlockSums() + (wtGroup() * 2u);
      tmp.w[dest] = inclusive.x;
      tmp.w[dest + 1u] = inclusive.y;
    }
  }
}

uvec2 wtScanBlocks(uint count){
  WSBuffer tmp = WSBuffer(ws.scratch);
  uint blocks = (count + 63u) >> 6u;
  uvec2 total = uvec2(0u);
  for(uint start = 0u; start < blocks; start += 64u){
    uint blockIndex = start + gl_LocalInvocationIndex;
    uint offset = wtBlockSums() + (blockIndex * 2u);
    uvec2 value = uvec2(0u);
    if(blockIndex < blocks){
      value = uvec2(tmp.w[offset], tmp.w[offset + 1u]);
    }
    uvec2 prefix = (total + wtInclusive(value)) - value;
    if(blockIndex < blocks){
      tmp.w[offset] = prefix.x;
      tmp.w[offset + 1u] = prefix.y;
    }
    total += wtScanData[63];
    barrier();
  }
  return total;
}

uvec2 wtPrefix(uint i){
  WSBuffer tmp = WSBuffer(ws.scratch);
  uint offset = 128u + (i * 2u);
  uint base = wtBlockSums() + ((i >> 6u) * 2u);
  return uvec2(tmp.w[offset] + tmp.w[base], tmp.w[offset + 1u] + tmp.w[base + 1u]);
}

// Two-word addition with carry. No consumer reads either part until all
// writers have finished. The full sum therefore needs no 64-bit atomics.
void wtAdd64(WSBuffer s, uint offset, VC1U64 amount){
  uint lo = vc1Lo(amount);
  uint old = atomicAdd(s.w[offset], lo);
  atomicAdd(s.w[offset + 1u], vc1Hi(amount) + uint((old + lo) < old));
}

VC1U64 wtDiv(VC1U64 value, uint d){
  if(vc1Hi(value) == 0u){
    return vc1FromUint(vc1Lo(value) / d);
  }
  VC1U64 q, r;
  vc1DivMod(value, vc1FromUint(d), q, r);
  return q;
}

#endif
