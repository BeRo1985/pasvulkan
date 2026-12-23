#ifndef PLANET_WATER_STOREYS_STEP_START_GLSL
#define PLANET_WATER_STOREYS_STEP_START_GLSL

// The live directory is sorted. An explicit state may also be in the insertion order of its texels.
uint wsFindTexel(WSBuffer s, uint key){
  uint left = 0u;
  uint right = s.w[4];
  while(left < right){
    uint middle = left + ((right - left) >> 1u);
    uint slot = wsTexel(s, middle);
    uint found = s.w[slot];
    if(found == key){
      return slot;
    }
    if(found < key){
      left = middle + 1u;
    }else{
      right = middle;
    }
  }
  for(uint i = 0u; i < s.w[4]; i++){
    uint slot = wsTexel(s, i);
    if(s.w[slot] == key){
      return slot;
    }
  }
  return WS_NONE;
}

uint wsFindRoom(WSBuffer s, uint key, int bottom, int ceiling){
  uint slot = wsFindTexel(s, key);
  uint best = 0u;
  uint target = WS_NONE;
  if(slot != WS_NONE){
    uint first = s.w[slot + 1u];
    uint end = first + s.w[slot + 2u];
    for(uint i = first; i < end; i++){
      uint room = wsStorey(s, i);
      int lower = max(bottom, int(s.w[room + 1u]));
      int upper = min(ceiling, int(s.w[room + 2u]));
      uint overlap = uint(upper) - uint(lower);
      if((upper > lower) && (overlap > best)){
        best = overlap;
        target = room;
      }
    }
  }
  return target;
}

// Return what stays in transit or bound.
VC1U64 wsDeliver(WSBuffer s, uint room, VC1U64 supply){
  if(room == WS_NONE){
    return supply;
  }
  VC1U64 water = wsRead64(s, room + 3u);
  VC1U64 accepted = wsUMin(supply, wsPositiveDiff(wsCapacity(s, room), water));
  wsWrite64(s, room + 3u, vc1Add(water, accepted));
  return vc1Sub(supply, accepted);
}

// Pumps may share a source or feed the next intake. Release uses swap-removal and the resulting
// order also determines which of several bound amounts fills a room first.
void wsSources(WSBuffer s){
  for(uint i = 0u; i < s.w[8]; i++){
    uint pump = wsPump(s, i);
    if(s.w[pump] == 0u){
      continue;
    }
    VC1U64 supply = wsRead64(s, pump + 7u);
    if(!vc1IsZero(supply)){
      int height = int(s.w[pump + 4u]);
      uint outlet = wsFindRoom(s, s.w[pump + 3u], height, int(uint(height) + 1u));
      supply = wsDeliver(s, outlet, supply);
    }
    if(vc1IsZero(supply)){
      int height = int(s.w[pump + 2u]);
      uint intake = wsFindRoom(s, s.w[pump + 1u], height, int(uint(height) + 1u));
      if(intake != WS_NONE){
        VC1U64 available = wsRead64(s, intake + 3u);
        supply = wsUMin(wsRead64(s, pump + 5u), available);
        wsWrite64(s, intake + 3u, vc1Sub(available, supply));
      }
    }
    wsWrite64(s, pump + 7u, supply);
  }
  uint count = s.w[7];
  uint i = 0u;
  while(i < count){
    uint entry = wsBound(s, i);
    uint target = wsFindRoom(s, s.w[entry], int(s.w[entry + 1u]), int(s.w[entry + 2u]));
    VC1U64 left = wsDeliver(s, target, wsRead64(s, entry + 3u));
    if(vc1IsZero(left)){
      uint last = wsBound(s, --count);
      for(uint k = 0u; k < 5u; k++){
        s.w[entry + k] = s.w[last + k];
      }
    }else{
      wsWrite64(s, entry + 3u, left);
      i++;
    }
  }
  s.w[7] = count;
}

uint wsBasin(WSBuffer t, uint i){
  for(;;){
    uint parent = atomicOr(t.w[wsStepRoom(i) + 10u], 0u);
    if(parent == i){
      return i;
    }
    i = parent;
  }
}

// The smallest storey of each basin names it. Parents only decrease. A losing merge
// follows the new parent and never waits on the lane that won.
void wsSetup(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  if(lane == 0u){
    wsSources(s);
  }
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
    uint room = wsStorey(s, i);
    t.w[wsStepRoom(i) + 10u] = i;
    uint first = s.w[room + 8u];
    uint count = s.w[room + 9u];
    uint order = wsLipOrder(s, first);
    for(uint k = 0u; k < count; k++){
      uint e = s.w[wsAdjacency(s, first + k)];
      int low = int(s.w[wsEdge(s, e) + 3u]);
      uint pos = k;
      while(pos > 0u){
        uint prev = t.w[order + pos - 1u];
        if(int(s.w[wsEdge(s, prev) + 3u]) >= low){
          break;
        }
        t.w[order + pos] = prev;
        pos--;
      }
      t.w[order + pos] = e;
    }
  }
  wsSync();
  for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
    uint edge = wsEdge(s, i);
    uint a = s.w[edge];
    uint b = s.w[edge + 1u];
    for(;;){
      a = wsBasin(t, a);
      b = wsBasin(t, b);
      if(a == b){
        break;
      }
      uint hi = max(a, b);
      if(atomicCompSwap(t.w[wsStepRoom(hi) + 10u], hi, min(a, b)) == hi){
        break;
      }
    }
  }
  wsSync();
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
    uint room = wsStorey(s, i);
    uint r = wsStepRoom(i);
    uint root = wsBasin(t, i);
    atomicExchange(t.w[r + 10u], root);
    uint flags = s.w[room + 5u];
    if(((flags & 1u) == 0u) && (s.w[room + 2u] != WS_OPEN)){
      VC1U64 column = wsColumn(wsRead64(s, room + 3u), wsArea(s, room));
      if(!vc1Less(column, wsClearance(s, room))){
        flags = 1u;
        s.w[room + 5u] = flags;
      }
    }
    t.w[r + 2u] = flags & 1u;
    t.w[r + 5u] = flags & 1u;
  }
  wsSync();
}

void wsRoundStart(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  uint begin = wsBegin(s.w[5], lane);
  uint end = wsBegin(s.w[5], lane + 1u);
  uint count = 0u;
  for(uint i = begin; i < end; i++){
    uint r = wsStepRoom(i);
    uint room = wsStorey(s, i);
    VC1U64 column = wsColumn(wsRead64(s, room + 3u), wsArea(s, room));
    bool underPressure = t.w[r + 2u] != 0u;
    VC1U64 head = wsHead(s, room, column, underPressure);
    wsWrite64(t, r + 6u, head);
    t.w[r + 3u] = 0u;
    t.w[r + 4u] = WS_NONE;
    if(underPressure){
      count++;
      bool was = t.w[r + 5u] != 0u;
      VC1U64 start = ((s.w[room + 5u] & 2u) != 0u) && was ?
                     vc1Sub(wsRead64(s, room + 6u), vc1Make(0u, 64u)) :
                     vc1ShiftLeft(was ? head : wsHead(s, room, column, false), 8);
      wsWrite64(t, r, start);
    }
  }
  uint total;
  uint row = wsOffsets(count, total);
  if(lane == 0u){
    s.w[49]++;
    if(s.w[49] > s.w[5] + 1u){
      atomicOr(s.w[0], 1u << 17u);
    }
    s.w[50] = 0u;
    s.w[53] = total;
    s.w[54] = 0u;
  }
  for(uint i = begin; i < end; i++){
    uint r = wsStepRoom(i);
    if(t.w[r + 2u] != 0u){
      t.w[r + 4u] = row;
      t.w[wsStepSolve(row)] = i;
      row++;
    }
  }
  wsSync();
  for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
    uint edge = wsEdge(s, i);
    uint a = wsStepRoom(s.w[edge]);
    uint b = wsStepRoom(s.w[edge + 1u]);
    bool pa = t.w[a + 2u] != 0u;
    bool pb = t.w[b + 2u] != 0u;
    uint e = wsStepEdge(i);
    wsWrite64(t, e, vc1Zero());
    t.w[e + 2u] = 0u;
    t.w[e + 3u] = 0u;
    wsWrite64(t, e + 4u, vc1Zero());
    if(!pa && !pb){
      s.w[edge + 14u] = WS_FREE;
      VC1U64 ha = wsRead64(t, a + 6u);
      VC1U64 hb = wsRead64(t, b + 6u);
      VC1U64 lip = vc1FromInt(int(s.w[edge + 3u]));
      uint g = s.w[edge + 5u];
      wsWrite64(t, e + 8u, wsFlow(s, ha, hb, lip, g, wsRead64(s, edge + 6u)));
      wsWrite64(t, e + 10u, wsFlow(s, hb, ha, lip, g, wsRead64(s, edge + 8u)));
    }else{
      s.w[edge + 14u] = (pa && pb) ? WS_PRESSURE : WS_CLOSED;
    }
  }
  wsSync();
}

// Re-evaluate the mixed edges, including previously constrained ones.
bool wsBranches(WSBuffer s, WSBuffer t){
  bool changed = false;
  for(uint i = gl_LocalInvocationIndex; i < s.w[6]; i += WS_WIDTH){
    uint edge = wsEdge(s, i);
    uint old = s.w[edge + 14u];
    if((old == WS_FREE) || (old == WS_PRESSURE)){
      continue;
    }
    uint a = wsStepRoom(s.w[edge]);
    uint b = wsStepRoom(s.w[edge + 1u]);
    bool pa = t.w[a + 2u] != 0u;
    VC1U64 pressure = wsFloorShift(wsRead64(t, pa ? a : b), 8);
    VC1U64 water = wsRead64(t, (pa ? b : a) + 6u);
    VC1U64 low = vc1FromInt(int(s.w[edge + 3u]));
    VC1U64 high = vc1FromInt(int(s.w[edge + 4u]));
    uint kind;
    VC1U64 reference;
    if(!vc1LessSigned(water, high)){
      kind = WS_FIXED;
      reference = water;
    }else if(!vc1LessSigned(pressure, low)){
      kind = WS_FIXED;
      reference = vc1LessSigned(water, low) ? low : water;
    }else if(vc1LessSigned(low, water)){
      kind = WS_INFLOW;
      reference = water;
    }else{
      kind = WS_CLOSED;
      reference = vc1Zero();
    }
    changed = changed || (kind != old);
    s.w[edge + 14u] = kind;
    s.w[edge + 15u] = pa ? 1u : 0u;
    wsWrite64(s, edge + 16u, reference);
  }
  wsSync();
  return wsAny(changed);
}

#endif
