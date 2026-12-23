#ifndef PLANET_WATER_STOREYS_STEP_FINISH_GLSL
#define PLANET_WATER_STOREYS_STEP_FINISH_GLSL

// The first sweep publishes amounts and water levels. The pressure test then sees
// the new level and the last round's pressure classification of every neighbor.
void wsFinishRooms(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
    uint room = wsStorey(s, i);
    uint r = wsStepRoom(i);
    VC1U64 amount = wsRead64(t, r + 8u);
    if(vc1IsNegative(amount)){
      atomicOr(s.w[0], 1u << 21u);
    }
    wsWrite64(s, room + 3u, amount);
    VC1U64 column = wsColumn(amount, wsArea(s, room));
    wsWrite64(t, r + 8u, column);
    VC1U64 depth = (s.w[room + 2u] == WS_OPEN) ? column : wsUMin(wsClearance(s, room), column);
    wsWrite64(t, r + 6u, vc1Add(vc1FromInt(int(s.w[room + 1u])), depth));
  }
  wsSync();
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
    uint room = wsStorey(s, i);
    uint r = wsStepRoom(i);
    bool pressure = false;
    bool warm = (s.w[room + 5u] & 2u) != 0u;
    if(s.w[room + 2u] != WS_OPEN){
      VC1U64 column = wsRead64(t, r + 8u);
      VC1U64 height = wsClearance(s, room);
      if(!vc1Less(column, height)){
        pressure = true;
        if(t.w[r + 5u] == 0u){
          warm = false;
        }
      }else if((t.w[r + 5u] != 0u) && !vc1IsZero(column)){
        VC1U64 gap = vc1Sub(height, column);
        if(!vc1Less(height, vc1ShiftLeft(gap, 1)) &&
           !vc1Less(vc1FromUint(s.w[33]), vc1MulLow(gap, vc1FromUint(s.w[24])))){
          pressure = true;
          uint first = s.w[room + 8u];
          uint end = first + s.w[room + 9u];
          for(uint k = first; k < end; k++){
            uint edge = wsEdge(s, s.w[wsAdjacency(s, k)]);
            uint neighbor = wsStepRoom((s.w[edge] == i) ? s.w[edge + 1u] : s.w[edge]);
            if((t.w[neighbor + 2u] == 0u) &&
               vc1LessSigned(wsRead64(t, neighbor + 6u), vc1FromInt(int(s.w[edge + 4u])))){
              pressure = false;
              break;
            }
          }
        }
      }
    }
    if(t.w[r + 2u] != 0u){
      warm = pressure;
      if(warm){
        wsWrite64(s, room + 6u, vc1Add(wsRead64(t, r), vc1Make(0u, 64u)));
      }
    }
    s.w[room + 5u] = (pressure ? 1u : 0u) | (warm ? 2u : 0u);
  }
  wsSync();
}

// Emit falls in edge order. Each lane owns a contiguous range in both arrays.
void wsFinishEdges(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  uint begin = wsBegin(s.w[6], lane);
  uint end = wsBegin(s.w[6], lane + 1u);
  uint count = 0u;
  for(uint i = begin; i < end; i++){
    uint edge = wsEdge(s, i);
    uint kind = s.w[edge + 14u];
    VC1U64 moved = wsTransfer(s, edge);
    if((kind == WS_FREE) || (kind == WS_PRESSURE)){
      if((kind == WS_PRESSURE) && vc1Less(vc1FromUint(WS_FLOW_LIMIT), vc1Magnitude(moved))){
        atomicOr(s.w[0], 1u << 22u);
      }
      wsWrite64(s, edge + 6u, wsRead64(s, edge + 10u));
      wsWrite64(s, edge + 8u, wsRead64(s, edge + 12u));
    }else{
      wsWrite64(s, edge + 6u, vc1Zero());
      wsWrite64(s, edge + 8u, vc1Zero());
    }
    uint drop = 0u;
    uint falling = 0u;
    if(!vc1IsZero(moved)){
      uint receiver = s.w[edge + (vc1IsNegative(moved) ? 0u : 1u)];
      VC1U64 level = wsRead64(t, wsStepRoom(receiver) + 6u);
      VC1U64 diff = vc1Sub(vc1FromInt(int(s.w[edge + 3u])), level);
      if(vc1LessSigned(vc1FromInt(int(s.w[34])), diff)){
        drop = vc1Lo(diff);
        falling = 1u;
        count++;
      }
    }
    t.w[wsStepEdge(i) + 12u] = drop;
    t.w[wsStepEdge(i) + 13u] = falling;
  }
  uint total;
  uint index = wsOffsets(count, total);
  if(lane == 0u){
    if(total > s.w[15]){
      atomicOr(s.w[0], 1u << 23u);
    }else{
      s.w[9] = total;
    }
  }
  if(total <= s.w[15]){
    for(uint i = begin; i < end; i++){
      uint drop = t.w[wsStepEdge(i) + 12u];
      if(t.w[wsStepEdge(i) + 13u] != 0u){
        uint edge = wsEdge(s, i);
        VC1U64 moved = wsTransfer(s, edge);
        uint fall = wsFall(s, index++);
        s.w[fall] = i;
        s.w[fall + 1u] = s.w[edge + (vc1IsNegative(moved) ? 1u : 0u)];
        s.w[fall + 2u] = s.w[edge + (vc1IsNegative(moved) ? 0u : 1u)];
        s.w[fall + 3u] = s.w[edge + 3u];
        s.w[fall + 4u] = drop;
        wsWrite64(s, fall + 5u, vc1Magnitude(moved));
      }
    }
  }
  wsSync();
}

#endif
