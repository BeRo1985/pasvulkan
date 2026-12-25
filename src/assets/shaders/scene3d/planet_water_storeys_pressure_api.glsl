#ifndef PLANET_WATER_STOREYS_PRESSURE_API_GLSL
#define PLANET_WATER_STOREYS_PRESSURE_API_GLSL

// One pressure system per step pass. Components have disjoint slices of the storage even
// when a correction joins or splits them on the next pass. Offsets in words in ws.scratch.
#define WP_INVALID 0xffffffffu
#define WP_SIZE_FAULT 0x01000000u
#define WP_PARAMETER_FAULT 0x02000000u
#define WP_ROW_FAULT 0x04000000u
#define WP_GRAPH_FAULT 0x08000000u
#define WP_CONVERGENCE_FAULT 0x10000000u
#define WP_LANE gl_LocalInvocationIndex

// The first eleven words are indexed by solve index, except 4 (solve index at packed position).
//   0 parent, 1 component, 2 local node, 3 first reserved arc within component, 4 sorted row,
//   5 storage without pressure couplings, 7 diagonal, 9 constant (each a pair of words).
// The other words are indexed by component.
//   11 first packed row, 12 count, 13 first arc, 14 arc capacity per level, 15 tolerance,
//   16 levels, 17 iterations, 18 prediction, 19 done, 20 previous error (two words).
uint wpTable(uint index){
  return wsPressureOffset() + 24u * index;
}

// A level has at most nine tenths the nodes of the previous level. Ten times the size of
// each component thus suffices for all its levels, including the finest. A node contains
//   0 storey or first child, 1 next sibling, 2 parent, 3 first arc, 4 count of arcs,
//   5 storage, 7 diagonal, 9 right hand side, 11 value, 13 direction, 15 previous input
//   (each a pair of words). 15 and 16 hold best neighbour and root during aggregation.
// The first node also carries 17 node count, 18 shift, 19 spectrum center and 21 squared
// relative half width (pairs), and 23 smoothing or cycle length.
// The tables and nodes are sized by the solve rows of the workspace, see wsPressureRows.
//uint wpNode(uint index){
//  return wpTable(WSBuffer(ws.state).w[5] + index);
//}
uint wpNode(uint index){
  return wpTable(wsPressureRows() + index);
}

// There are at most 2E arcs per level. Each has a target and a weight. The high word of
// a sum of weights is needed only until the entire level has been scaled.
// A component reserves the sum of its row degrees on each of 24 levels. The arcs of
// all components together are bounded by wsPressureArcs (a size fault otherwise).
//uint wpArc(uint index){
//  return wpNode(10u * WSBuffer(ws.state).w[5]) + 2u * index;
//}
//
//uint wpHigh(uint index){
//  return wpArc(48u * WSBuffer(ws.state).w[6]) + index;
//}
uint wpArc(uint index){
  return wpNode(10u * wsPressureRows()) + 2u * index;
}

uint wpHigh(uint index){
  return wpArc(24u * wsPressureArcs()) + index;
}

void wpSync(){
  memoryBarrierBuffer();
  barrier();
}

void wpDispatch(WSBuffer t, uint command, uint groups){
  t.w[command] = min(groups, 65535u);
  t.w[command + 1u] = max(1u, (groups + 65534u) / 65535u);
  t.w[command + 2u] = 1u;
}

void wpStop(WSBuffer s, WSBuffer t){
  s.w[48] = 5u;
  t.w[0] = 0u;
  t.w[3] = 0u;
  t.w[6] = 0u;
  t.w[9] = 0u;
  t.w[12] = 0u;
}

// Wide row sums are two's complement until the final saturation to [-2^62, 2^62).
VC1U128 wpWide(VC1U64 term){
  return vc1U128(vc1IsNegative(term) ? vc1Make(0xffffffffu, 0xffffffffu) : vc1Zero(), term);
}

VC1U64 wpWideValue(VC1U128 total){
  if(vc1IsNegative(total.hi)){
    return !vc1Equal(total.hi, vc1Make(0xffffffffu, 0xffffffffu)) || (vc1Hi(total.lo) < 0xc0000000u)
             ? vc1Make(0u, 0xc0000000u) : total.lo;
  }
  return !vc1IsZero(total.hi) || (vc1Hi(total.lo) >= 0x40000000u)
           ? vc1Make(0xffffffffu, 0x3fffffffu) : total.lo;
}

VC1U64 wpMaximum(VC1U64 a, VC1U64 b){
  return vc1Less(a, b) ? b : a;
}

VC1U64 wpMinimum(VC1U64 a, VC1U64 b){
  return vc1Less(a, b) ? a : b;
}

VC1U64 wpFloor(VC1U64 value, VC1U64 divisor){
  VC1U64 q, r;
  vc1DivMod(vc1Magnitude(value), divisor, q, r);
  if(vc1IsNegative(value)){
    return vc1Negate(vc1Add(q, vc1FromUint(vc1IsZero(r) ? 0u : 1u)));
  }
  return q;
}

// Halfway cases round towards positive infinity also for negative values.
VC1U64 wpRoundShift(VC1U64 value, int shift){
  if(shift == 0){
    return value;
  }
  VC1U64 bias = vc1ShiftLeft(vc1FromUint(1u), shift - 1);
  if(vc1IsNegative(value)){
    return vc1Negate(vc1ShiftRight(vc1Add(vc1Negate(value), vc1Sub(bias, vc1FromUint(1u))), shift));
  }
  return vc1ShiftRight(vc1Add(value, bias), shift);
}

shared VC1U64 wpPartial[64];

VC1U64 wpReduce(VC1U64 val, bool upper){
  wpPartial[WP_LANE] = val;
  barrier();
  [[dont_unroll]] for(uint span = 32u; span != 0u; span >>= 1u){
    if(WP_LANE < span){
      VC1U64 other = wpPartial[WP_LANE + span];
      wpPartial[WP_LANE] = upper ? wpMaximum(wpPartial[WP_LANE], other) : wpMinimum(wpPartial[WP_LANE], other);
    }
    barrier();
  }
  VC1U64 total = wpPartial[0];
  barrier();
  return total;
}

#endif
