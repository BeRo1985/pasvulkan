#ifndef PLANET_WATER_STOREYS_STEP_LIMIT_GLSL
#define PLANET_WATER_STOREYS_STEP_LIMIT_GLSL

// Always recover the unconstrained wish, even for an edge that was fixed by the previous pass.
void wsWishes(WSBuffer s, WSBuffer t){
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[6]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_EDGES]; p += wsWideStride()){
    uint i = wsListEdge(t, p);
#else
  for(uint i = gl_LocalInvocationIndex; i < s.w[6]; i += WS_WIDTH){
#endif
    uint edge = wsEdge(s, i);
    uint e = wsStepEdge(i);
    if(wsStepWall(t, e)){
      // Setup already cleared both transfers. There is no unconstrained wish at a wall.
      wsWrite64(t, e + 6u, vc1Zero());
      continue;
    }
    uint kind = s.w[edge + 14u];
    if(kind == WS_FREE){
      VC1U64 ab = wsRead64(t, e + 8u);
      VC1U64 ba = wsRead64(t, e + 10u);
      wsWrite64(s, edge + 10u, ab);
      wsWrite64(s, edge + 12u, ba);
      wsWrite64(t, e + 6u, vc1Sub(ab, ba));
      continue;
    }
    VC1U64 flow = vc1Zero();
    uint a = wsStepRoom(s.w[edge]);
    uint b = wsStepRoom(s.w[edge + 1u]);
    uint g = s.w[edge + 5u];
    if(kind == WS_PRESSURE){
      VC1U64 head = vc1Sub(wsRead64(t, a), wsRead64(t, b));
      VC1U64 memory = vc1Sub(wsRead64(s, edge + 6u), wsRead64(s, edge + 8u));
      VC1U64 impulse = vc1MulLow(vc1FromUint(s.w[29]), memory);
      flow = wsTruncShift(vc1Add(vc1MulLow(vc1MulU32(g, s.w[28]), head), vc1ShiftLeft(impulse, 8)), 24);
    }else if((kind == WS_FIXED) || (kind == WS_INFLOW)){
      bool pa = s.w[edge + 15u] != 0u;
      VC1U64 reference = wsRead64(s, edge + 16u);
      if(kind == WS_FIXED){
        VC1U64 head = vc1Sub(wsRead64(t, pa ? a : b), vc1ShiftLeft(reference, 8));
        flow = wsTruncShift(vc1MulLow(vc1FromUint(g), head), 24);
      }else{
        VC1U64 head = vc1Sub(vc1FromInt(int(s.w[edge + 3u])), reference);
        flow = wsTruncShift(vc1MulLow(vc1FromUint(g), head), 16);
      }
      if(!pa){
        flow = vc1Negate(flow);
      }
    }
    wsWrite64(t, e + 6u, flow);
    wsWrite64(s, edge + 10u, vc1IsNegative(flow) ? vc1Zero() : flow);
    wsWrite64(s, edge + 12u, vc1IsNegative(flow) ? vc1Negate(flow) : vc1Zero());
  }
  wsSync();
}

// Each storey owns its outgoing direction of each pipe. The other end can limit its own
// direction independently. Equal lips share the same remaining budget, rounded down per pipe.
void wsLips(WSBuffer s, WSBuffer t){
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_ROOMS]; p += wsWideStride()){
    uint i = wsListRoom(t, p);
#else
  for(uint i = gl_LocalInvocationIndex; i < s.w[5]; i += WS_WIDTH){
#endif
    if(t.w[wsStepRoom(i) + 5u] == WS_NONE){
      continue;
    }
    uint room = wsStorey(s, i);
    uint first = wsLipOrder(s, s.w[room + 8u]);
    uint end = first + s.w[room + 9u];
    int bottom = int(s.w[room + 1u]);
    uint area = wsArea(s, room);
    VC1U64 water = wsRead64(s, room + 3u);
    VC1U64 used = vc1Zero();
    while(first < end){
      int lip = int(s.w[wsEdge(s, t.w[first]) + 3u]);
      VC1U64 below = (lip > bottom) ? wsAmount(vc1FromUint(uint(lip) - uint(bottom)), area) : vc1Zero();
      VC1U64 available = wsPositiveDiff(wsPositiveDiff(water, below), used);
      VC1U64 sum = vc1Zero();
      uint next = first;
      while(next < end){
        uint edge = wsEdge(s, t.w[next]);
        if(int(s.w[edge + 3u]) != lip){
          break;
        }
        sum = vc1Add(sum, wsRead64(s, edge + ((s.w[edge] == i) ? 10u : 12u)));
        next++;
      }
      if(vc1Less(available, sum)){
        for(uint k = first; k < next; k++){
          uint edge = wsEdge(s, t.w[k]);
          uint dst = edge + ((s.w[edge] == i) ? 10u : 12u);
          VC1U64 share = wsShare(wsRead64(s, dst), available, sum);
          wsWrite64(s, dst, share);
          used = vc1Add(used, share);
        }
      }else{
        used = vc1Add(used, sum);
      }
      first = next;
    }
  }
  wsSync();
}

bool wsBook(WSBuffer s, WSBuffer t){
  bool overflow = false;
#ifdef WS_WIDE
  //for(uint i = wsWideIndex(); i < s.w[5]; i += wsWideStride()){
  for(uint p = wsWideIndex(); p < t.w[WS_LIST_ROOMS]; p += wsWideStride()){
    uint i = wsListRoom(t, p);
#else
  for(uint i = gl_LocalInvocationIndex; i < s.w[5]; i += WS_WIDTH){
#endif
    uint room = wsStorey(s, i);
    uint first = s.w[room + 8u];
    uint end = first + s.w[room + 9u];
    VC1U64 amount = wsRead64(s, room + 3u);
    for(uint k = first; k < end; k++){
      uint edge = wsEdge(s, s.w[wsAdjacency(s, k)]);
      VC1U64 flow = wsTransfer(s, edge);
      amount = (s.w[edge] == i) ? vc1Sub(amount, flow) : vc1Add(amount, flow);
    }
    uint r = wsStepRoom(i);
    wsWrite64(t, r + 8u, amount);
    t.w[r + 11u] = WS_NONE;
    t.w[r + 14u] = 0u;
    //overflow = overflow || vc1LessSigned(wsCapacity(s, room), amount);
    overflow = overflow || ((t.w[r + 5u] != WS_NONE) && vc1LessSigned(wsCapacity(s, room), amount));
  }
  wsSync();
  return wsAny(overflow);
}

// Clip in the exact cyclic order of the storeys. Outflow in this very pass makes room
// for incoming water. Its rejection can overfill an earlier storey, so the cursor wraps.
// The row selection, sum and shares are parallel. Only the scatter is ordered, since
// more than one edge can return water to the same neighbor.
bool wsReceipts(WSBuffer s, WSBuffer t){
  uint lane = gl_LocalInvocationIndex;
  uint n = s.w[5];
  uint cursorSlot = wsStepRoom(0u) + 14u;
#ifdef WS_WIDE
  // Only a live storey can overflow. Visit the live list in the same cyclic order,
  // from the first live storey at or after the cursor.
  uint m = t.w[WS_LIST_ROOMS];
#endif
  [[dont_unroll]] for(uint pass = 0u; pass < 16u; pass++){
    uint cursor = t.w[cursorSlot];
#ifdef WS_WIDE
    uint left = 0u;
    uint right = m;
    while(left < right){
      uint middle = left + ((right - left) >> 1u);
      if(wsListRoom(t, middle) < cursor){
        left = middle + 1u;
      }else{
        right = middle;
      }
    }
    uint start = (left < m) ? left : 0u;
#endif
    if(lane == 0u){
      wsVote = WS_NONE;
    }
    barrier();
#ifdef WS_WIDE
    for(uint j = lane; j < m; j += WS_WIDTH){
      uint q = start + j;
      if(q >= m){
        q -= m;
      }
      uint i = wsListRoom(t, q);
#else
    for(uint j = lane; j < n; j += WS_WIDTH){
      uint i = cursor + j;
      if(i >= n){
        i -= n;
      }
#endif
      //if(vc1LessSigned(wsCapacity(s, wsStorey(s, i)), wsRead64(t, wsStepRoom(i) + 8u))){
      if((t.w[wsStepRoom(i) + 5u] != WS_NONE) &&
         vc1LessSigned(wsCapacity(s, wsStorey(s, i)), wsRead64(t, wsStepRoom(i) + 8u))){
        atomicMin(wsVote, j);
        break;
      }
    }
    barrier();
    uint distance = wsVote;
    barrier();
    if(distance == WS_NONE){
      return true;
    }
#ifdef WS_WIDE
    uint q = start + distance;
    if(q >= m){
      q -= m;
    }
    uint i = wsListRoom(t, q);
#else
    uint i = cursor + distance;
    if(i >= n){
      i -= n;
    }
#endif
    uint room = wsStorey(s, i);
    uint first = s.w[room + 8u];
    uint end = first + s.w[room + 9u];
    uint dst = wsStepRoom(i) + 8u;
    VC1U64 excess = vc1Sub(wsRead64(t, dst), wsCapacity(s, room));
    VC1U64 sum = vc1Zero();
    for(uint k = first + lane; k < end; k += WS_WIDTH){
      uint edge = wsEdge(s, s.w[wsAdjacency(s, k)]);
      sum = vc1Add(sum, wsRead64(s, edge + ((s.w[edge] == i) ? 12u : 10u)));
    }
    sum = wsReduce64(sum, true);
    if(vc1Less(sum, excess)){
      if(lane == 0u){
        atomicOr(s.w[0], 1u << 19u);
      }
      return true;
    }
    VC1U64 available = vc1Sub(sum, excess);
    for(uint k = first + lane; k < end; k += WS_WIDTH){
      uint id = s.w[wsAdjacency(s, k)];
      uint edge = wsEdge(s, id);
      uint src = edge + ((s.w[edge] == i) ? 12u : 10u);
      VC1U64 old = wsRead64(s, src);
      VC1U64 share = wsShare(old, available, sum);
      wsWrite64(s, src, share);
      wsWrite64(t, wsStepEdge(id) + 12u, vc1Sub(old, share));
    }
    wsSync();
    if(lane == 0u){
      VC1U64 amount = wsRead64(t, dst);
      for(uint k = first; k < end; k++){
        uint id = s.w[wsAdjacency(s, k)];
        uint edge = wsEdge(s, id);
        uint other = (s.w[edge] == i) ? s.w[edge + 1u] : s.w[edge];
        uint src = wsStepRoom(other) + 8u;
        VC1U64 returned = wsRead64(t, wsStepEdge(id) + 12u);
        amount = vc1Sub(amount, returned);
        wsWrite64(t, src, vc1Add(wsRead64(t, src), returned));
      }
      wsWrite64(t, dst, amount);
      t.w[cursorSlot] = ((i + 1u) == n) ? 0u : (i + 1u);
    }
    wsSync();
  }
  return false;
}

#endif
