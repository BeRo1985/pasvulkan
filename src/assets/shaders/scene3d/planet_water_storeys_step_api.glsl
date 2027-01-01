#ifndef PLANET_WATER_STOREYS_STEP_API_GLSL
#define PLANET_WATER_STOREYS_STEP_API_GLSL

// Word offsets in ws.scratch. The first 64 words contain the indirect commands and pressure control.
uint wsStepRoom(uint i){
  return 64u + 15u * i;
}

uint wsStepSolve(uint j){
  return wsStepRoom(WSBuffer(ws.state).w[5]) + j;
}

uint wsStepEdge(uint i){
  return 64u + 16u * WSBuffer(ws.state).w[5] + 14u * i;
}

// Edge scratch word 3 also holds the active set's relaxation flag (0 or 1).
// A wall is fixed for the whole tick, even if a pressure branch changes.
const uint WS_STEP_WALL = 2u;

bool wsStepWall(WSBuffer t, uint e){
  return t.w[e + 3u] == WS_STEP_WALL;
}

bool wsStepCoupled(){
  return (ws.flags & 0x80000000u) != 0u;
}

bool wsStepAwake(WSBuffer s, uint texel){
  return !wsStepCoupled() || ((s.w[texel + 8u] & 128u) != 0u);
}

//uint wsPressureOffset(){
//  return 64u + 16u * (WSBuffer(ws.state).w[5] + WSBuffer(ws.state).w[6]);
//}

// The wide sweeps of a round visit only the live storeys and the edges between two of
// them, in ascending order (see wsWideMarkRooms). The lists follow the step workspace:
// the storeys, the edges, then two bit sets over the storeys, the active and the live
// ones. The scratch header holds both lengths and two indirect commands of the rebuild.
const uint WS_LIST_ROOMS = 35u;
const uint WS_LIST_EDGES = 36u;
const uint WS_LIST_SWEEP = 37u;
const uint WS_LIST_CONTROL = 40u;

uint wsListRoomOffset(){
  return 64u + 16u * (WSBuffer(ws.state).w[5] + WSBuffer(ws.state).w[6]);
}

uint wsListEdgeOffset(){
  return wsListRoomOffset() + WSBuffer(ws.state).w[5];
}

uint wsListBitWords(){
  return (WSBuffer(ws.state).w[5] + 31u) >> 5u;
}

uint wsActiveBits(){
  return wsListEdgeOffset() + WSBuffer(ws.state).w[6];
}

uint wsLiveBits(){
  return wsActiveBits() + wsListBitWords();
}

// The bits of each texel which decide the walls (smooth 2, awake 128) as the last setup of the
// basins saw them, see WS_BASINS
uint wsWallTexels(){
  return wsLiveBits() + wsListBitWords();
}

uint wsPressureOffset(){
  //return wsLiveBits() + wsListBitWords();
  return wsWallTexels() + WSBuffer(ws.state).w[4];
}

// The pressure workspace follows the lists and holds a number of solve rows
// which the host chooses and grows on demand. The step dispatches carry that number in
// the last word of the push constants, which only the topology passes use otherwise.
// Each row brings room for eight arcs, so a row takes 24 + 240 + 8 * (48 + 1) = 656
// words (see the pressure layout). The workspace has at least WS_PRESSURE_MINIMUM_WORDS
// for the partial results of the wide sweeps stored at the same offset.
const uint WS_PRESSURE_ROW_WORDS = 656u;
const uint WS_PRESSURE_ARCS_PER_ROW = 8u;
const uint WS_PRESSURE_MINIMUM_WORDS = 8194u;
// Two words of the scratch header with the largest rows and arcs a tick asked for,
// reset when a tick starts and copied to the host after the step (see RecordStep).
const uint WS_PRESSURE_REPORT = 32u;
// The third word holds the largest number of falls a tick asked for. The host grows the
// capacity of the falls from it, see TpvScene3DPlanetWaterGPU.GrowLive.
const uint WS_FALLS_REPORT = 34u;
// The pressure chunks of the wide sweeps a tick has gone through, reset when a tick starts.
// The host records as many chunks for the next steps (with one to spare).
const uint WS_CHUNKS_USED = 43u;
// The passes of all rounds of a tick so far, reset when a tick starts. At the limit book the last fully
// limited transfers without another solve or round, see TpvScene3DPlanetWaterStoreys.Step.
const uint WS_TICK_PASSES = 56u;
const uint WS_TICK_PASS_LIMIT = 512u;
// Marks the order of the lips in the step workspace as complete, written by the setup after it
// has sorted them and cleared by the host for a new workspace, see TRevision.LipOrder.
const uint WS_LIP_ORDER = 44u;
const uint WS_LIP_ORDER_READY = 0x4c69704fu;
// Marks the basins, the walls and the cleared free wishes in the step workspace as those of the
// current walls. The vote of the tick clears it when a texel changes its bits for the walls, the
// host for a new workspace or an adoption. The wide setup keeps them otherwise, see wsWideSetupRooms.
const uint WS_BASINS = 45u;
const uint WS_BASINS_READY = 0x42617331u;

uint wsPressureRows(){
  uint offset = wsPressureOffset();
  return (ws.scratchWords > offset) ? min(ws.reserved, (ws.scratchWords - offset) / WS_PRESSURE_ROW_WORDS) : 0u;
}

uint wsPressureArcs(){
  return WS_PRESSURE_ARCS_PER_ROW * wsPressureRows();
}

#endif
