#ifndef PLANET_WATER_STOREYS_STEP_ACTIVE_GLSL
#define PLANET_WATER_STOREYS_STEP_ACTIVE_GLSL

VC1U64 wsRest(WSBuffer t, uint e, VC1U64 moved){
  VC1U64 result = vc1Sub(moved, wsRead64(t, e));
  return (t.w[e + 2u] != 0u) ? result : vc1Sub(result, wsRead64(t, e + 6u));
}

void wsRelax(WSBuffer t, uint e){
  t.w[e + 3u] = 1u;
  t.w[e + 2u] = 0u;
  wsWrite64(t, e, vc1Zero());
}

// Violation keys are immutable until the next workgroup barrier. A failed compare and
// swap can only have replaced the current choice with a stronger candidate.
void wsPropose(WSBuffer t, uint slot, uint i, VC1U64 violation){
  uint old = atomicOr(t.w[slot], 0u);
  for(;;){
    if(old != WS_NONE){
      VC1U64 previous = wsRead64(t, wsStepEdge(old) + 12u);
      if(vc1Less(violation, previous) || (vc1Equal(violation, previous) && (old <= i))){
        return;
      }
    }
    uint found = atomicCompSwap(t.w[slot], old, i);
    if(found == old){
      return;
    }
    old = found;
  }
}

#ifdef WS_WIDE
// Dispatch barriers separate writing the violation keys, competing for the
// strongest key in each basin and applying the single winner per basin.
bool wsWideCheckEdges(WSBuffer s, WSBuffer t){
#else
bool wsActiveSet(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
#endif
  uint pass = s.w[50];
  bool added = false;
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_EDGES]; p += wsWideStride()){
    uint i = wsListEdge(t, p);
#else
  for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
#endif
    uint edge = wsEdge(s, i);
    uint e = wsStepEdge(i);
    wsWrite64(t, e + 12u, vc1Zero());
    //if(s.w[edge + 14u] == WS_FREE){
    if((s.w[edge + 14u] == WS_FREE) || wsStepWall(t, e)){
      continue;
    }
    VC1U64 moved = wsTransfer(s, edge);
    VC1U64 difference = wsRest(t, e, moved);
    VC1U64 violation = vc1Magnitude(difference);
    bool large = vc1Less(vc1FromUint(1u), violation);
    bool limited = !vc1Equal(moved, wsRead64(t, e + 6u));
    bool held = t.w[e + 2u] != 0u;
    if(t.w[e + 3u] != 0u){
      VC1U64 delta = vc1Zero();
      if(large){
        VC1U64 previous = wsRead64(t, e + 4u);
        VC1U64 correction = wsRead64(t, e);
        VC1U64 magnitude = vc1Magnitude(previous);
        VC1U64 limit = vc1FromUint(WS_FLOW_LIMIT);
        delta = wsRoundShift(vc1MulLow(vc1FromUint(3u), difference), 2);
        // The momentum of 7/8 stays for all passes, see TpvScene3DPlanetWaterStoreys.Step
        //if((pass <= 256u) && vc1Less(vc1FromUint(4u), violation) &&
        if(vc1Less(vc1FromUint(4u), violation) &&
           (vc1IsNegative(difference) == vc1IsNegative(previous)) &&
           !vc1LessSigned(vc1ShiftLeft(violation, 4), magnitude) &&
           !vc1Less(limit, vc1Magnitude(correction)) && !vc1Less(limit, magnitude)){
          //delta = vc1Add(delta, wsRoundShift(vc1MulLow(vc1FromUint(15u), previous), 4));
          delta = vc1Add(delta, wsRoundShift(vc1MulLow(vc1FromUint(7u), previous), 3));
        }
        wsWrite64(t, e, vc1Add(correction, delta));
        added = true;
      }
      wsWrite64(t, e + 4u, delta);
    }else if(large || ((limited != held) && !vc1IsZero(violation))){
      if(pass >= 64u){
        wsRelax(t, e);
        added = true;
      }else{
        wsWrite64(t, e + 12u, violation);
      }
    }
  }
#ifdef WS_WIDE
  return wsAny(added);
}

void wsWidePropose(WSBuffer s, WSBuffer t){
  //for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_EDGES]; p += wsWideStride()){
    uint i = wsListEdge(t, p);
#else
  wsSync();
  if(pass < 64u){
    for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
#endif
      VC1U64 violation = wsRead64(t, wsStepEdge(i) + 12u);
      if(!vc1IsZero(violation)){
        uint a = s.w[wsEdge(s, i)];
        uint root = t.w[wsStepRoom(a) + 10u];
        wsPropose(t, wsStepRoom(root) + 11u, i, violation);
      }
#ifdef WS_WIDE
  }
}

bool wsWideSelect(WSBuffer s, WSBuffer t){
  bool added = false;
  //for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_ROOMS]; p += wsWideStride()){
    uint i = wsListRoom(t, p);
#else
    }
    wsSync();
    for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
#endif
      uint candidate = t.w[wsStepRoom(i) + 11u];
      if(candidate != WS_NONE){
        uint e = wsStepEdge(candidate);
        if(t.w[e + 2u] != 0u){
          wsRelax(t, e);
        }else{
          t.w[e + 2u] = 1u;
          wsWrite64(t, e, wsTransfer(s, wsEdge(s, candidate)));
        }
        added = true;
      }
#ifndef WS_WIDE
    }
    wsSync();
#endif
  }
  return wsAny(added);
}

// The first failed check asks for a more accurate solve of the affected component.
// On a later failure each end can request the remaining units of a pipe. Whichever
// end would be visited first, taking these units once makes the residual zero.
#ifdef WS_WIDE
uint wsWideErrors(WSBuffer s, WSBuffer t){
#else
bool wsRefine(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
#endif
  VC1U64 maximum = vc1Zero();
  bool outside = false;
  bool added = false;
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_ROOMS]; p += wsWideStride()){
    uint i = wsListRoom(t, p);
#else
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
#endif
    uint r = wsStepRoom(i);
    VC1U64 request = vc1Zero();
    if(t.w[r + 2u] != 0u){
      uint room = wsStorey(s, i);
      uint area = wsArea(s, room);
      VC1U64 column = wsColumn(wsRead64(t, r + 8u), area);
      VC1U64 difference = vc1Sub(wsHead(s, room, column, true), wsFloorShift(wsRead64(t, r), 8));
      VC1U64 mismatch = vc1Magnitude(difference);
      // Only pipes that can transfer water contribute a unit of rounding error.
      uint degree = s.w[room + 9u];
      if(wsStepCoupled()){
        uint first = s.w[room + 8u];
        uint end = first + degree;
        for(uint k = first; k < end; k++){
          if(wsStepWall(t, wsStepEdge(s.w[wsAdjacency(s, k)]))){
            degree--;
          }
        }
      }
      //VC1U64 scale = vc1MulU32(s.w[room + 9u] + 1u, 1u + 65535u / area);
      VC1U64 scale = vc1MulU32(degree + 1u, 1u + 65535u / area);
      VC1U64 allowed = vc1Add(vc1FromUint(s.w[32]), vc1MulLow(vc1FromUint(s.w[24]), vc1Add(scale, vc1FromUint(2u))));
      if(vc1Less(maximum, mismatch)){
        maximum = mismatch;
      }
      if(vc1Less(allowed, mismatch)){
        outside = true;
        if(t.w[r + 3u] == 0u){
          t.w[r + 3u] = 1u;
          added = true;
        }else{
          request = difference;
        }
      }
    }
    wsWrite64(t, r + 12u, request);
  }
#ifdef WS_WIDE
  maximum = wsReduce64(maximum, false);
  if(gl_LocalInvocationIndex == 0u){
    wsWrite64(t, wsWidePartial(), maximum);
  }
  bool groupOutside = wsAny(outside);
  bool groupAdded = wsAny(added);
  return uint(groupOutside) | (uint(groupAdded) << 1u);
}

// Each edge observes both requests after the dispatch barrier and applies
// any remaining correction once, even when both ends have requested it.
bool wsWideCorrect(WSBuffer s, WSBuffer t){
  bool added = false;
  //for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_EDGES]; p += wsWideStride()){
    uint i = wsListEdge(t, p);
#else
  wsSync();
  if(wsAny(outside)){
    if(lane == 0u){
      s.w[54] = 1u;
    }
    for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
#endif
      uint edge = wsEdge(s, i);
      if(wsStepWall(t, wsStepEdge(i))){
        continue;
      }
      VC1U64 a = wsRead64(t, wsStepRoom(s.w[edge]) + 12u);
      VC1U64 b = wsRead64(t, wsStepRoom(s.w[edge + 1u]) + 12u);
      uint e = wsStepEdge(i);
      VC1U64 rest = wsRest(t, e, wsTransfer(s, edge));
      if(!vc1IsZero(rest) && ((!vc1IsZero(a) && (vc1IsNegative(a) != vc1IsNegative(rest))) ||
                             (!vc1IsZero(b) && (vc1IsNegative(b) == vc1IsNegative(rest))))){
        wsWrite64(t, e, vc1Add(wsRead64(t, e), rest));
        added = true;
      }
#ifdef WS_WIDE
  }
  return wsAny(added);
#else
    }
    wsSync();
    if(wsAny(added)){
      return true;
    }
    if(lane == 0u){
      atomicOr(s.w[0], 1u << 20u);
    }
  }
  maximum = wsReduce64(maximum, false);
  if((lane == 0u) && vc1Less(wsRead64(s, 58u), maximum)){
    wsWrite64(s, 58u, maximum);
  }
  wsSync();
  return false;
#endif
}

bool wsCrossed(WSBuffer s, WSBuffer t){
  bool crossed = false;
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_ROOMS]; p += wsWideStride()){
    uint i = wsListRoom(t, p);
#else
  for(uint i = gl_LocalInvocationIndex; i < s.w[5]; i += WS_WIDTH){
#endif
    uint room = wsStorey(s, i);
    uint r = wsStepRoom(i);
    //if((t.w[r + 2u] == 0u) && (s.w[room + 2u] != WS_OPEN)){
    if((t.w[r + 5u] != WS_NONE) && (t.w[r + 2u] == 0u) && (s.w[room + 2u] != WS_OPEN)){
      VC1U64 column = wsColumn(wsRead64(t, r + 8u), wsArea(s, room));
      if(vc1Less(wsClearance(s, room), column)){
        t.w[r + 2u] = 1u;
        crossed = true;
      }
    }
  }
  wsSync();
  return wsAny(crossed);
}

#endif
