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

uint wsPressureOffset(){
  return 64u + 16u * (WSBuffer(ws.state).w[5] + WSBuffer(ws.state).w[6]);
}

#endif
