#ifndef PLANET_WATER_STOREYS_STEP_START_GLSL
#define PLANET_WATER_STOREYS_STEP_START_GLSL

// The live directory is sorted. An explicit state may also be in the insertion order of its texels.
// All lanes check the order, so that a key absent from a sorted directory needs no linear search.
bool wsSorted(WSBuffer s){
  bool unordered = false;
  for(uint i = gl_LocalInvocationIndex + 1u; i < s.w[4]; i += WS_WIDTH){
    if(s.w[wsTexel(s, i - 1u)] >= s.w[wsTexel(s, i)]){
      unordered = true;
      break;
    }
  }
  return !wsAny(unordered);
}

//uint wsFindTexel(WSBuffer s, uint key){
uint wsFindTexel(WSBuffer s, uint key, bool sorted){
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
  //for(uint i = 0u; i < s.w[4]; i++){
  for(uint i = 0u; (!sorted) && (i < s.w[4]); i++){
    uint slot = wsTexel(s, i);
    if(s.w[slot] == key){
      return slot;
    }
  }
  return WS_NONE;
}

//uint wsFindRoom(WSBuffer s, uint key, int bottom, int ceiling){
//  uint slot = wsFindTexel(s, key);
uint wsFindRoom(WSBuffer s, uint key, int bottom, int ceiling, bool sorted){
  uint slot = wsFindTexel(s, key, sorted);
  uint best = 0u;
  uint target = WS_NONE;
  // A sleeping destination keeps its water in the pump or the bound entry.
  //if(slot != WS_NONE){
  if((slot != WS_NONE) && wsStepAwake(s, slot)){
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
//void wsSources(WSBuffer s){
//void wsSources(WSBuffer s, bool sleeping){
void wsSources(WSBuffer s, bool sleeping, bool sorted){
  // No room can supply or accept water while asleep. Still remove empty entries
  // in the usual order, without looking up potentially absent destinations.
  uint pumps = sleeping ? 0u : s.w[8];
  //for(uint i = 0u; i < s.w[8]; i++){
  for(uint i = 0u; i < pumps; i++){
    uint pump = wsPump(s, i);
    if(s.w[pump] == 0u){
      continue;
    }
    VC1U64 supply = wsRead64(s, pump + 7u);
    if(!vc1IsZero(supply)){
      int height = int(s.w[pump + 4u]);
      uint outlet = wsFindRoom(s, s.w[pump + 3u], height, int(uint(height) + 1u), sorted);
      supply = wsDeliver(s, outlet, supply);
    }
    if(vc1IsZero(supply)){
      int height = int(s.w[pump + 2u]);
      uint intake = wsFindRoom(s, s.w[pump + 1u], height, int(uint(height) + 1u), sorted);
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
    //uint target = wsFindRoom(s, s.w[entry], int(s.w[entry + 1u]), int(s.w[entry + 2u]));
    //uint target = sleeping ? WS_NONE : wsFindRoom(s, s.w[entry], int(s.w[entry + 1u]), int(s.w[entry + 2u]));
    uint target = sleeping ? WS_NONE : wsFindRoom(s, s.w[entry], int(s.w[entry + 1u]), int(s.w[entry + 2u]), sorted);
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

// Use this tick's mask, including all smooth endpoints, even on the first tick
// after adoption. A single newly computed tile can accept water again.
bool wsSleeping(WSBuffer s){
  bool awake = false;
  for(uint i = gl_LocalInvocationIndex; i < s.w[4]; i += WS_WIDTH){
    if(wsStepAwake(s, wsTexel(s, i))){
      awake = true;
      break;
    }
  }
  return !wsAny(awake);
}

// Called only after imports, the pump and bound deliveries have become visible.
// A dry free surface rests at its bottom, at or below every lip. Neither the old
// flow nor the wheel can drive it. Do not elide pressure transitions or drivers.
//bool wsDry(WSBuffer s){
bool wsDry(WSBuffer s, uint first, uint stride){
  bool busy = false;
  //for(uint i = gl_LocalInvocationIndex; i < s.w[5]; i += WS_WIDTH){
  for(uint i = first; i < s.w[5]; i += stride){
    uint room = wsStorey(s, i);
    if((((s.w[room + 3u] | s.w[room + 4u] | s.w[room + 5u]) != 0u) ||
        (int(s.w[room + 2u]) <= int(s.w[room + 1u]))) && wsStepAwake(s, wsTexel(s, s.w[room]))){
      busy = true;
      break;
    }
  }
  return !wsAny(busy);
}

// Even a sleeping volume may have awake rim tiles with nonzero surface loans.
// No edge between two smooth columns is part of this solver. Preserve the loan
// and its reference verbatim, falling back for any capacity or driver work.
//bool wsSurfaceOnly(WSBuffer s){
bool wsSurfaceOnly(WSBuffer s, uint first, uint stride){
  bool busy = false;
  //for(uint i = gl_LocalInvocationIndex; i < s.w[4]; i += WS_WIDTH){
  for(uint i = first; i < s.w[4]; i += stride){
    uint texel = wsTexel(s, i);
    if(wsStepAwake(s, texel)){
      if(((s.w[texel + 8u] & 2u) == 0u) || (s.w[texel + 2u] != 1u)){
        busy = true;
        break;
      }
      uint room = wsStorey(s, s.w[texel + 1u]);
      if((s.w[room + 2u] != WS_OPEN) || (s.w[room + 5u] != 0u) ||
         vc1Less(wsCapacity(s, room), wsRead64(s, room + 3u))){
        busy = true;
        break;
      }
    }
  }
  return !wsAny(busy);
}

void wsClearFlows(WSBuffer s, uint edge){
  wsWrite64(s, edge + 6u, vc1Zero());
  wsWrite64(s, edge + 8u, vc1Zero());
  wsWrite64(s, edge + 10u, vc1Zero());
  wsWrite64(s, edge + 12u, vc1Zero());
}

void wsCloseEdge(WSBuffer s, uint edge){
  // Most walls are closed already. Leave their words alone instead of writing them again.
  uint used = s.w[edge + 15u] | s.w[edge + 16u] | s.w[edge + 17u];
  for(uint k = 6u; k < 14u; k++){
    used |= s.w[edge + k];
  }
  if((used == 0u) && (s.w[edge + 14u] == WS_CLOSED)){
    return;
  }
  wsClearFlows(s, edge);
  s.w[edge + 14u] = WS_CLOSED;
  s.w[edge + 15u] = 0u;
  wsWrite64(s, edge + 16u, vc1Zero());
}

void wsIdleEdge(WSBuffer s, uint edge, bool wallsOnly){
  if(!wallsOnly){
    uint ta = wsTexel(s, s.w[wsStorey(s, s.w[edge])]);
    uint tb = wsTexel(s, s.w[wsStorey(s, s.w[edge + 1u])]);
    if(wsStepAwake(s, ta) && wsStepAwake(s, tb) && ((s.w[ta + 8u] & s.w[tb + 8u] & 2u) == 0u)){
      // The free branch preserves the old mixed-edge reference words.
      //wsClearFlows(s, edge);
      //s.w[edge + 14u] = WS_FREE;
      uint used = s.w[edge + 14u];
      for(uint k = 6u; k < 14u; k++){
        used |= s.w[edge + k];
      }
      if(used != 0u){
        wsClearFlows(s, edge);
        s.w[edge + 14u] = WS_FREE;
      }
      return;
    }
  }
  wsCloseEdge(s, edge);
}

// The parent of storey i in the union find of the basins. A debug build can link the first two
// storeys into a cycle for one step, see WS_GUARD_TEST_FLAG.
uint wsBasinParent(WSBuffer s, WSBuffer t, uint i){
  uint parent = atomicOr(t.w[wsStepRoom(i) + 10u], 0u);
  if(((ws.flags & WS_GUARD_TEST_FLAG) != 0u) && (i < 2u) && (s.w[5] >= 2u)){
    parent = 1u - i;
  }
  return parent;
}

/*
uint wsBasin(WSBuffer t, uint i){
  for(;;){
    uint parent = atomicOr(t.w[wsStepRoom(i) + 10u], 0u);
    if(parent == i){
      return i;
    }
#ifdef WS_WIDE
    // Both links can change while another group joins the same basin.
    // A shorter path must never replace a link to a smaller ancestor.
    uint ancestor = atomicOr(t.w[wsStepRoom(parent) + 10u], 0u);
    if(ancestor == parent){
      return parent;
    }
    atomicMin(t.w[wsStepRoom(i) + 10u], ancestor);
    i = ancestor;
#else
    i = parent;
#endif
  }
}
*/

// Parents only decrease, so a consistent path visits each storey at most once. A parent out of
// range or a longer path is a broken link: the fault is raised and the walk stops, see WS_GUARD_FAULT.
uint wsBasin(WSBuffer s, WSBuffer t, uint i){
  uint count = s.w[5];
  if(i >= count){
    atomicOr(s.w[0], WS_GUARD_FAULT);
    return 0xffffffffu;
  }
  //for(uint steps = 0u; steps <= count; steps++){
  for(uint steps = 0u; steps < count; steps++){
    uint parent = wsBasinParent(s, t, i);
    if(parent == i){
      return i;
    }
    //if(parent >= count){
    if(parent > i){
      break;
    }
#ifdef WS_WIDE
    // Both links can change while another group joins the same basin.
    // A shorter path must never replace a link to a smaller ancestor.
    uint ancestor = wsBasinParent(s, t, parent);
    if(ancestor == parent){
      return parent;
    }
    //if(ancestor >= count){
    if(ancestor > parent){
      break;
    }
    atomicMin(t.w[wsStepRoom(i) + 10u], ancestor);
    i = ancestor;
#else
    i = parent;
#endif
  }
  atomicOr(s.w[0], WS_GUARD_FAULT);
  //return i;
  return 0xffffffffu;
}

// The smallest storey of each basin names it. Parents only decrease. A losing merge
// follows the new parent and never waits on the lane that won.
#ifdef WS_WIDE
void wsWideSetupRooms(WSBuffer s, WSBuffer t){
  for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
#else
void wsSetup(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  //if(lane == 0u){
  //  wsSources(s);
  //}
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
#endif
    uint room = wsStorey(s, i);
#ifdef WS_WIDE
    // With unchanged walls the basins and the sleeping storeys of the last setup still hold
    if(t.w[WS_BASINS] != WS_BASINS_READY){
#endif
    t.w[wsStepRoom(i) + 10u] = i;
    // Reserve the impossible previous pressure flag for a sleeping room. Cache the tile state
    // before any storey in this texel can signal a pressure change in the same word.
    t.w[wsStepRoom(i) + 5u] = wsStepAwake(s, wsTexel(s, s.w[room])) ? 0u : WS_NONE;
#ifdef WS_WIDE
    }
#endif
    uint first = s.w[room + 8u];
    //uint count = s.w[room + 9u];
    // The order of the lips depends on the topology alone. It stays in the workspace until the host
    // clears the mark, for a new workspace or a new revision, see WS_LIP_ORDER.
    uint count = (t.w[WS_LIP_ORDER] != WS_LIP_ORDER_READY) ? s.w[room + 9u] : 0u;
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
#ifdef WS_WIDE
}

void wsWideSetupEdges(WSBuffer s, WSBuffer t){
  // Every storey has its order of the lips after the dispatch of the storeys
  if(gl_GlobalInvocationID.x == 0u){
    t.w[WS_LIP_ORDER] = WS_LIP_ORDER_READY;
  }
  for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
#else
  wsSync();
  // Every storey has its order of the lips, and every lane has read the mark
  if(lane == 0u){
    t.w[WS_LIP_ORDER] = WS_LIP_ORDER_READY;
  }
  for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
#endif
    uint edge = wsEdge(s, i);
    uint a = s.w[edge];
    uint b = s.w[edge + 1u];
    uint e = wsStepEdge(i);
#ifdef WS_WIDE
    // With unchanged walls an edge keeps its wall, its basin and its free wishes, which the
    // last tick cleared after it used them (see wsWideFinishEdges). Only the marks are new.
    bool keep = t.w[WS_BASINS] == WS_BASINS_READY;
    if(keep && wsStepWall(t, e)){
      continue;
    }
    // No edge is relaxed from a tick before, since a further round keeps the relaxed edges of
    // the round before it, see wsWideRoundEdges
    if(keep){
      t.w[e + 3u] = 0u;
    }
    if(!keep){
#endif
    t.w[e + 3u] = 0u;
#ifdef WS_WIDE
    // A later round of a coupled tick keeps the free wishes of the first round. An edge
    // which joins the live list only then had two quiet storeys, whose wishes are zero.
    wsWrite64(t, e + 8u, vc1Zero());
    wsWrite64(t, e + 10u, vc1Zero());
#endif
    if(wsStepCoupled()){
      uint ta = wsTexel(s, s.w[wsStorey(s, a)]);
      uint tb = wsTexel(s, s.w[wsStorey(s, b)]);
      // The surface pass already handles a pair of smooth columns. Neither such a pair
      // nor a wall at either end connects two basins or retains any previous impulse.
      if((t.w[wsStepRoom(a) + 5u] == WS_NONE) || (t.w[wsStepRoom(b) + 5u] == WS_NONE) ||
         ((s.w[ta + 8u] & s.w[tb + 8u] & 2u) != 0u)){
        t.w[e + 3u] = WS_STEP_WALL;
        //wsWrite64(s, edge + 6u, vc1Zero());
        //wsWrite64(s, edge + 8u, vc1Zero());
        //wsWrite64(s, edge + 10u, vc1Zero());
        //wsWrite64(s, edge + 12u, vc1Zero());
        //s.w[edge + 14u] = WS_CLOSED;
        //s.w[edge + 15u] = 0u;
        //wsWrite64(s, edge + 16u, vc1Zero());
        wsCloseEdge(s, edge);
        continue;
      }
    }
#ifdef WS_WIDE
    }
    // An edge with memory, a transfer, a kind other than free or a lip below a floor
    // activates both storeys for the lists of the first round (see wsWideMarkRooms).
    {
      int lip = int(s.w[edge + 3u]);
      bool busy = (s.w[edge + 14u] != WS_FREE) || (lip < int(s.w[wsStorey(s, a) + 1u])) ||
                  (lip < int(s.w[wsStorey(s, b) + 1u]));
      for(uint k = 6u; k < 14u; k++){
        busy = busy || (s.w[edge + k] != 0u);
      }
      if(busy){
        wsActivate(t, a);
        wsActivate(t, b);
      }
    }
    if(keep){
      continue;
    }
#endif
    //for(;;){
    //  a = wsBasin(t, a);
    //  b = wsBasin(t, b);
    //  if(a == b){
    //    break;
    //  }
    //  uint hi = max(a, b);
    //  if(atomicCompSwap(t.w[wsStepRoom(hi) + 10u], hi, min(a, b)) == hi){
    //    break;
    //  }
    //}
    // A lost compare and swap means another lane lowered that root, which happens at most once per
    // storey; more attempts are a broken link, see wsBasin.
    for(uint attempt = 0u; attempt <= s.w[5]; attempt++){
      a = wsBasin(s, t, a);
      b = wsBasin(s, t, b);
      //if((a == b) || ((s.w[0] & WS_GUARD_FAULT) != 0u)){
      if((a == b) || (a == 0xffffffffu) || (b == 0xffffffffu)){
        break;
      }
      uint hi = max(a, b);
      if(atomicCompSwap(t.w[wsStepRoom(hi) + 10u], hi, min(a, b)) == hi){
        break;
      }
      if(attempt == s.w[5]){
        atomicOr(s.w[0], WS_GUARD_FAULT);
      }
    }
  }
#ifdef WS_WIDE
}

void wsWideSetupRoots(WSBuffer s, WSBuffer t){
  for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
#else
  wsSync();
  for(uint i = lane; i < s.w[5]; i += WS_WIDTH){
#endif
    uint room = wsStorey(s, i);
    uint r = wsStepRoom(i);
    //uint root = wsBasin(t, i);
    //atomicExchange(t.w[r + 10u], root);
#ifdef WS_WIDE
    // The roots of kept basins are already compressed
    if(t.w[WS_BASINS] != WS_BASINS_READY){
#endif
    uint root = wsBasin(s, t, i);
    //atomicExchange(t.w[r + 10u], root);
    atomicExchange(t.w[r + 10u], min(root, i));
#ifdef WS_WIDE
    }
#endif
    if(t.w[r + 5u] == WS_NONE){
      t.w[r + 2u] = 0u;
      continue;
    }
    uint flags = s.w[room + 5u];
    if(((flags & 1u) == 0u) && (s.w[room + 2u] != WS_OPEN)){
      VC1U64 column = wsColumn(wsRead64(s, room + 3u), wsArea(s, room));
      if(!vc1Less(column, wsClearance(s, room))){
        //flags = 1u;
        flags = (flags & ~3u) | 1u;
        if(wsStepCoupled()){
          atomicOr(s.w[wsTexel(s, s.w[room]) + 8u], 64u);
        }
        s.w[room + 5u] = flags;
      }
    }
    t.w[r + 2u] = flags & 1u;
    t.w[r + 5u] = flags & 1u;
#ifdef WS_WIDE
    // Water, pressure, warmth, displacement or no clearance activate a storey for the
    // lists of the first round (see wsWideMarkRooms).
    if(((flags | s.w[room + 3u] | s.w[room + 4u]) != 0u) ||
       ((s.w[room + 2u] != WS_OPEN) && (int(s.w[room + 2u]) <= int(s.w[room + 1u])))){
      wsActivate(t, i);
    }
#endif
  }
#ifndef WS_WIDE
  wsSync();
#endif
}

#ifdef WS_WIDE
void wsWideHeads(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  //uint begin = wsWideBegin(s.w[5], lane);
  //uint end = wsWideBegin(s.w[5], lane + 1u);
  uint begin = wsWideBegin(t.w[WS_LIST_ROOMS], lane);
  uint end = wsWideBegin(t.w[WS_LIST_ROOMS], lane + 1u);
#else
void wsRoundStart(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  uint begin = wsBegin(s.w[5], lane);
  uint end = wsBegin(s.w[5], lane + 1u);
#endif
  uint count = 0u;
  //for(uint i = begin; i < end; i++){
  for(uint p = begin; p < end; p++){
#ifdef WS_WIDE
    uint i = wsListRoom(t, p);
#else
    uint i = p;
#endif
    uint r = wsStepRoom(i);
    uint room = wsStorey(s, i);
    VC1U64 column = wsColumn(wsRead64(s, room + 3u), wsArea(s, room));
    bool underPressure = t.w[r + 2u] != 0u;
    VC1U64 head = wsHead(s, room, column, underPressure);
    // An imported test state can supply a driving head without surface coupling.
    //if(wsStepCoupled() && !underPressure){
    if(!underPressure){
      // Displacing a free surface changes only its driving head, never its inventory.
      head = vc1Add(head, vc1FromUint(s.w[room + 5u] >> 2u));
    }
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
#ifdef WS_WIDE
    t.w[wsWidePartial()] = total;
  }
}

// Each group owns a contiguous range. Add the exclusive group offset to
// the lane offset so pressure rows retain the original storey order.
void wsWideRows(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  //uint begin = wsWideBegin(s.w[5], lane);
  //uint end = wsWideBegin(s.w[5], lane + 1u);
  uint begin = wsWideBegin(t.w[WS_LIST_ROOMS], lane);
  uint end = wsWideBegin(t.w[WS_LIST_ROOMS], lane + 1u);
  uint count = 0u;
  for(uint p = begin; p < end; p++){
    if(t.w[wsStepRoom(wsListRoom(t, p)) + 2u] != 0u){
      count++;
    }
  }
  uint total;
  uint row = t.w[wsWidePartial()] + wsOffsets(count, total);
#else
    s.w[49]++;
    if(s.w[49] > s.w[5] + 1u){
      atomicOr(s.w[0], 1u << 17u);
    }
    // A further round goes on with the relaxed edges it kept, see wsWideRoundEdges
    //s.w[50] = 0u;
    s.w[50] = (s.w[49] > 1u) ? 64u : 0u;
    s.w[53] = total;
    s.w[54] = 0u;
  }
#endif
  //for(uint i = begin; i < end; i++){
  for(uint p = begin; p < end; p++){
#ifdef WS_WIDE
    uint i = wsListRoom(t, p);
#else
    uint i = p;
#endif
    uint r = wsStepRoom(i);
    if(t.w[r + 2u] != 0u){
      t.w[r + 4u] = row;
      t.w[wsStepSolve(row)] = i;
      row++;
    }
  }
#ifdef WS_WIDE
}

void wsWideRoundEdges(WSBuffer s, WSBuffer t){
  //for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_EDGES]; p += wsWideStride()){
    uint i = wsListEdge(t, p);
#else
  wsSync();
  for(uint i = lane; i < s.w[6]; i += WS_WIDTH){
#endif
    uint edge = wsEdge(s, i);
    uint a = wsStepRoom(s.w[edge]);
    uint b = wsStepRoom(s.w[edge + 1u]);
    bool pa = t.w[a + 2u] != 0u;
    bool pb = t.w[b + 2u] != 0u;
    uint e = wsStepEdge(i);
    // A further round keeps the correction of a relaxed edge that still ends at a pressurized
    // storey, see TpvScene3DPlanetWaterStoreys.Step
    bool keep = (s.w[49] > 1u) && (t.w[e + 3u] == 1u) && (pa || pb);
    //wsWrite64(t, e, vc1Zero());
    if(!keep){
      wsWrite64(t, e, vc1Zero());
    }
    t.w[e + 2u] = 0u;
    if(wsStepWall(t, e)){
      continue;
    }
    //t.w[e + 3u] = 0u;
    if(!keep){
      t.w[e + 3u] = 0u;
    }
    wsWrite64(t, e + 4u, vc1Zero());
    if(!pa && !pb){
      // During this tick a free endpoint can only become pressurized. If both are still
      // free their original wishes (including any wheel impulse) have not changed.
      if(wsStepCoupled() && (s.w[49] > 1u)){
        continue;
      }
      bool wheel = wsStepCoupled() && (s.w[edge + 14u] == 0x80000000u);
      s.w[edge + 14u] = WS_FREE;
      VC1U64 ha = wsRead64(t, a + 6u);
      VC1U64 hb = wsRead64(t, b + 6u);
      VC1U64 lip = vc1FromInt(int(s.w[edge + 3u]));
      uint g = s.w[edge + 5u];
      wsWrite64(t, e + 8u, wsFlow(s, ha, hb, lip, g, wsRead64(s, edge + 6u)));
      wsWrite64(t, e + 10u, wsFlow(s, hb, ha, lip, g, wsRead64(s, edge + 8u)));
      if(wheel){
        if(vc1LessSigned(lip, ha)){
          wsWrite64(t, e + 8u, vc1Add(wsRead64(t, e + 8u), wsRead64(s, edge + 10u)));
        }
        if(vc1LessSigned(lip, hb)){
          wsWrite64(t, e + 10u, vc1Add(wsRead64(t, e + 10u), wsRead64(s, edge + 12u)));
        }
      }
    }else{
      s.w[edge + 14u] = (pa && pb) ? WS_PRESSURE : WS_CLOSED;
    }
  }
#ifndef WS_WIDE
  wsSync();
#endif
}

// Re-evaluate the mixed edges, including previously constrained ones.
bool wsBranches(WSBuffer s, WSBuffer t){
  bool changed = false;
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_EDGES]; p += wsWideStride()){
    uint i = wsListEdge(t, p);
#else
  for(uint i = gl_LocalInvocationIndex; i < s.w[6]; i += WS_WIDTH){
#endif
    uint edge = wsEdge(s, i);
    uint old = s.w[edge + 14u];
    //if((old == WS_FREE) || (old == WS_PRESSURE)){
    if((old == WS_FREE) || (old == WS_PRESSURE) || wsStepWall(t, wsStepEdge(i))){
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
