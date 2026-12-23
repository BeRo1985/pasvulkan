#ifndef PLANET_WATER_STOREYS_STEP_MATH_GLSL
#define PLANET_WATER_STOREYS_STEP_MATH_GLSL

// One workgroup owns a tick, including the global branch and booking decisions.
// All workgroup barriers below are reached by every lane.
const uint WS_WIDTH = 64u;
const uint WS_NONE = 0xffffffffu;
const uint WS_OPEN = 0x7fffffffu;
const uint WS_FREE = 0u;
const uint WS_PRESSURE = 1u;
const uint WS_FIXED = 2u;
const uint WS_INFLOW = 3u;
const uint WS_CLOSED = 4u;
const uint WS_FLOW_LIMIT = 268435456u;

shared uint wsVote;
shared uint wsPrefix[65];
shared uvec2 wsPartial[64];

void wsSync(){
  memoryBarrierBuffer();
  barrier();
}

bool wsAny(bool value){
  if(gl_LocalInvocationIndex == 0u){
    wsVote = 0u;
  }
  barrier();
  if(value){
    atomicOr(wsVote, 1u);
  }
  barrier();
  bool result = wsVote != 0u;
  barrier();
  return result;
}

// Compact contiguous runs without relying on the subgroup size or on the order of atomics.
uint wsBegin(uint n, uint lane){
  return (n >> 6u) * lane + min(n & 63u, lane);
}

#ifdef WS_WIDE
// Separate dispatches own the room and edge sweeps. Pressure rows and
// falls use contiguous ranges so the scan keeps the global input order.
uint wsWideIndex(){
  return gl_GlobalInvocationID.x;
}

uint wsWideStride(){
  return gl_NumWorkGroups.x * WS_WIDTH;
}

uint wsWideBegin(uint n, uint lane){
  uint width = n / gl_NumWorkGroups.x;
  uint extra = n % gl_NumWorkGroups.x;
  return gl_WorkGroupID.x * width + min(gl_WorkGroupID.x, extra) +
         wsBegin(width + uint(gl_WorkGroupID.x < extra), lane);
}

// The live storeys and edges of the round in ascending order, see wsWideMarkRooms.
uint wsListRoom(WSBuffer t, uint p){
  return t.w[wsListRoomOffset() + p];
}

uint wsListEdge(WSBuffer t, uint p){
  return t.w[wsListEdgeOffset() + p];
}

bool wsBit(WSBuffer t, uint base, uint i){
  return (t.w[base + (i >> 5u)] & (1u << (i & 31u))) != 0u;
}

void wsSetBit(WSBuffer t, uint base, uint i){
  atomicOr(t.w[base + (i >> 5u)], 1u << (i & 31u));
}

void wsActivate(WSBuffer t, uint i){
  wsSetBit(t, wsActiveBits(), i);
  wsSetBit(t, wsLiveBits(), i);
}

// Partial sums and maxima reuse the pressure workspace only between
// solves. No pressure level is live when those sweeps are selected.
uint wsWidePartial(){
  return wsPressureOffset() + 2u * gl_WorkGroupID.x;
}
#endif

uint wsOffsets(uint count, out uint total){
  uint lane = gl_LocalInvocationIndex;
  wsPrefix[lane + 1u] = count;
  barrier();
  if(lane == 0u){
    wsPrefix[0] = 0u;
    [[dont_unroll]] for(uint i = 1u; i <= WS_WIDTH; i++){
      wsPrefix[i] += wsPrefix[i - 1u];
    }
  }
  barrier();
  total = wsPrefix[64];
  uint result = wsPrefix[lane];
  barrier();
  return result;
}

VC1U64 wsReduce64(VC1U64 value, bool sum){
  uint lane = gl_LocalInvocationIndex;
  wsPartial[lane] = uvec2(vc1Lo(value), vc1Hi(value));
  barrier();
  [[dont_unroll]] for(uint span = 32u; span != 0u; span >>= 1u){
    if(lane < span){
      uvec2 pair = wsPartial[lane + span];
      VC1U64 other = vc1Make(pair.x, pair.y);
      value = sum ? vc1Add(value, other) : (vc1Less(value, other) ? other : value);
      wsPartial[lane] = uvec2(vc1Lo(value), vc1Hi(value));
    }
    barrier();
  }
  uvec2 result = wsPartial[0];
  barrier();
  return vc1Make(result.x, result.y);
}

VC1U64 wsUMin(VC1U64 a, VC1U64 b){
  return vc1Less(a, b) ? a : b;
}

VC1U64 wsPositiveDiff(VC1U64 a, VC1U64 b){
  return vc1LessSigned(b, a) ? vc1Sub(a, b) : vc1Zero();
}

// Floor and truncation have different meanings for a negative pressure head and a signed transfer.
VC1U64 wsFloorShift(VC1U64 value, int bits){
  return vc1Make((vc1Lo(value) >> bits) | (vc1Hi(value) << (32 - bits)), uint(int(vc1Hi(value)) >> bits));
}

VC1U64 wsTruncShift(VC1U64 value, int bits){
  return vc1IsNegative(value) ? vc1Negate(vc1ShiftRight(vc1Negate(value), bits)) : vc1ShiftRight(value, bits);
}

// Nearest integer with ties towards positive infinity, also for the negative correction of a pipe.
VC1U64 wsRoundShift(VC1U64 value, int bits){
  return wsFloorShift(vc1Add(value, vc1FromUint(1u << (bits - 1))), bits);
}

VC1U64 wsDiv(VC1U64 value, VC1U64 divisor){
  if((vc1Hi(value) | vc1Hi(divisor)) == 0u){
    return vc1FromUint(vc1Lo(value) / vc1Lo(divisor));
  }
  VC1U64 q, r;
  vc1DivMod(value, divisor, q, r);
  return q;
}

// Floor(wish * budget / sum), with 0 <= budget < sum and 0 <= wish <= sum.
// For a wide product, bring down its low word one bit at a time. The high word is already below sum.
VC1U64 wsShare(VC1U64 wish, VC1U64 budget, VC1U64 sum){
  if(vc1IsZero(wish) || vc1IsZero(budget)){
    return vc1Zero();
  }
  if(vc1Equal(wish, sum)){
    return budget;
  }
  VC1U128 product = vc1U128Mul64(wish, budget);
  if(vc1IsZero(product.hi)){
    return wsDiv(product.lo, sum);
  }
  VC1U64 r = product.hi;
  VC1U64 q = product.lo;
  [[dont_unroll]] for(int i = 0; i < 64; i++){
    // Both low bits are vacant after the shift. Insert digits without an add-with-carry.
    r = vc1Or(vc1ShiftLeft(r, 1), vc1FromUint(vc1Hi(q) >> 31u));
    q = vc1ShiftLeft(q, 1);
    if(!vc1Less(r, sum)){
      r = vc1Sub(r, sum);
      q = vc1Or(q, vc1FromUint(1u));
    }
  }
  return q;
}

uint wsArea(WSBuffer s, uint room){
  return s.w[wsTexel(s, s.w[room]) + 3u];
}

VC1U64 wsColumn(VC1U64 amount, uint area){
  return (area == 65536u) ? amount : wsDiv(vc1ShiftLeft(amount, 16), vc1FromUint(area));
}

VC1U64 wsAmount(VC1U64 column, uint area){
  return vc1ShiftRight(vc1MulLow(column, vc1FromUint(area)), 16);
}

VC1U64 wsClearance(WSBuffer s, uint room){
  return vc1FromUint(s.w[room + 2u] - s.w[room + 1u]);
}

VC1U64 wsCapacity(WSBuffer s, uint room){
  VC1U64 limit = (s.w[room + 2u] == WS_OPEN) ? vc1FromUint(536870912u) :
                 vc1Add(wsClearance(s, room), vc1FromUint(4194304u));
  return wsAmount(limit, wsArea(s, room));
}

VC1U64 wsHead(WSBuffer s, uint room, VC1U64 column, bool pressurized){
  VC1U64 bottom = vc1FromInt(int(s.w[room + 1u]));
  if(s.w[room + 2u] == WS_OPEN){
    return vc1Add(bottom, wsUMin(column, vc1FromUint(536870912u)));
  }
  VC1U64 height = wsClearance(s, room);
  if(pressurized || !vc1Less(column, height)){
    return vc1Add(vc1FromInt(int(s.w[room + 2u])), vc1MulLow(vc1Sub(column, height), vc1FromUint(s.w[24])));
  }
  return vc1Add(bottom, column);
}

VC1U64 wsFlow(WSBuffer s, VC1U64 fromHead, VC1U64 toHead, VC1U64 lip, uint conductance, VC1U64 oldFlow){
  if(!vc1LessSigned(lip, fromHead)){
    return vc1Zero();
  }
  VC1U64 diff = wsPositiveDiff(fromHead, vc1LessSigned(toHead, lip) ? lip : toHead);
  VC1U64 impulse = vc1ShiftRight(vc1MulLow(diff, vc1FromUint(conductance)), 16);
  return vc1Add(vc1ShiftRight(vc1MulLow(impulse, vc1FromUint(s.w[26])), 16),
                vc1ShiftRight(vc1MulLow(oldFlow, vc1FromUint(s.w[27])), 16));
}

VC1U64 wsTransfer(WSBuffer s, uint edge){
  return vc1Sub(wsRead64(s, edge + 10u), wsRead64(s, edge + 12u));
}

uint wsLipOrder(WSBuffer s, uint adjacencyIndex){
  return wsStepEdge(s.w[6]) + adjacencyIndex;
}

#endif
