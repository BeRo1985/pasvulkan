#ifndef PLANET_WATER_STOREYS_GLSL
#define PLANET_WATER_STOREYS_GLSL

#define USE_BUFFER_REFERENCE
#include "bufferreference_definitions.glsl"
#include "planet_volume_vc1.glsl"

// All addresses are pairs of words even with shaderInt64. Array offsets and capacities
// belong to the state, so that a previous and a provisional state may have different sizes.
layout(buffer_reference, std430, buffer_reference_align = 4) coherent buffer WSBuffer {
  uint w[];
};

#ifndef WS_EXTERNAL_PUSH
layout(push_constant) uniform WSPush {
  uvec2 state;
  uvec2 previous;
  uvec2 scratch;
  uvec2 texels;
  uvec2 extraction;
  uvec2 pool;
  uvec2 marks;
  uvec2 auxiliary;
  uint phase;
  uint countTexels;
  uint scratchWords;
  uint poolWords;
  uint unitsPerBound;
  uint iteration;
  uint flags;
  uint reserved;
} ws;
#endif

// Header in words (see TpvScene3DPlanetWaterState):
// 0 fault bits, 1 map width, 2..3 revision, 4..9 counts, 10..15 capacities,
// 16..22 array offsets, 23 solver, 24..35 parameters, 36..47 topology, 48..63 step.
// In the adjacency array the edge indices of each storey are in ascending order.
uint wsTexel(WSBuffer s, uint i){
  return s.w[16] + (i * 12u);
}

uint wsStorey(WSBuffer s, uint i){
  return s.w[17] + (i * 10u);
}

uint wsEdge(WSBuffer s, uint i){
  return s.w[18] + (i * 18u);
}

uint wsBound(WSBuffer s, uint i){
  return s.w[19] + (i * 5u);
}

uint wsPump(WSBuffer s, uint i){
  return s.w[20] + (i * 9u);
}

uint wsFall(WSBuffer s, uint i){
  return s.w[21] + (i * 7u);
}

uint wsAdjacency(WSBuffer s, uint i){
  return s.w[22] + i;
}

VC1U64 wsRead64(WSBuffer s, uint offset){
  return vc1Make(s.w[offset], s.w[offset + 1u]);
}

void wsWrite64(WSBuffer s, uint offset, VC1U64 x){
  s.w[offset] = vc1Lo(x);
  s.w[offset + 1u] = vc1Hi(x);
}

#endif
