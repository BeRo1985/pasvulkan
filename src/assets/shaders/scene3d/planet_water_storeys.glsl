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

// Rest of a coupled simulation, in words 42..45 of its private working state only (never committed,
// never compared): a tick may be left out when the tick before it changed nothing, no column of the
// graph lay in a computed surface tile in either tick, no pump holds water and the host reported no
// event. A tick is a function of the state and of these inputs alone, so the left out tick would
// have produced the very same state and surface values. WS_REST_SERIAL counts the commits that
// changed anything, for the copies of the committed state.
const uint WS_REST_AWAKE = 42u;
const uint WS_REST_STATE = 43u;
const uint WS_REST_CHANGED = 44u;
const uint WS_REST_SERIAL = 45u;
const uint WS_REST_ACTIVE = 1u;
const uint WS_REST_ELIGIBLE = 2u;
// Indirect commands in the step workspace (words of its header) for the commit and for the passes
// over the columns that couple the graph with the surface, written by the host for every tick and
// replaced by the gate of the tick when it rests
const uint WS_REST_COMMIT_COMMAND = 46u;
const uint WS_REST_COUPLE_COMMAND = 49u;
// Whether the last tick rested, copied with the pressure report to the host
const uint WS_REST_REPORT = 52u;
// The flag of the push constants with which the host reports an event before a tick
const uint WS_REST_WAKE_FLAG = 0x10000000u;

// The fault of a loop that follows links of the device (parents of a union find, the next blocks of a
// chain) and did not reach its end within the length any consistent data allows. The loop is left at
// once instead of running on, so that broken links end in a reported fault and not in a hang of the queue.
const uint WS_GUARD_FAULT = 0x20000000u;
// The flag of the push constants of a step with which a debug build links the first two storeys into a
// cycle of parents before the basins are joined, see wsSetup
const uint WS_GUARD_TEST_FLAG = 0x04000000u;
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
