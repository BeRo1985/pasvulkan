#ifndef PLANET_WATER_STOREYS_DRIVERS_GLSL
#define PLANET_WATER_STOREYS_DRIVERS_GLSL

// Each endpoint writes its own provisional wish. The owner marks the pair so
// the step can never mistake a transfer from an earlier tick for a wheel push.
void wcStoreyDrivers(WSBuffer s, uint t, ivec2 p){
  uint bodies = min(pushConstants.countBodies, uint(WATER_BODIES_MAX));
  if((bodies == 0u) && (waterDrivers.header.y == 0u)){
    return;
  }
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  vec3 direction = normalize(octPlanetUnsignedDecode((vec2(p) + vec2(0.5)) / float(s.w[1])));
  uint first = s.w[t + 1u];
  uint end = first + s.w[t + 2u];
  for(uint i = first; i < end; i++){
    uint room = wsStorey(s, i);
    if(bodies != 0u){
      float obstacle = 0.0;
      for(uint j = 0u; j < bodies; j++){
        vec4 body = waterBodies.bodyPositionRadius[j];
        if((body.w > 0.0) && (waterStoreysRoom(t, length(body.xyz)) == room)){
          obstacle = max(obstacle, getWaterBodyObstacle(j, direction, waterStoreysBottom(room)));
        }
      }
      uint rise = uint(roundEven(min(512.0, obstacle) * wcUnits));
      s.w[room + 5u] = (s.w[room + 5u] & 3u) | (rise << 2u);
    }
    if(waterDrivers.header.y != 0u){
      uint start = s.w[room + 8u];
      uint stop = start + s.w[room + 9u];
      vec4 previous = vec4(0.0);
      vec4 conductance = vec4(0.0);
      // Several openings on the same side share the same wheel flux.
      for(uint j = start; j < stop; j++){
        uint edge = wsEdge(s, s.w[wsAdjacency(s, j)]);
        uint side = waterStoreysSide(state, edge, i);
        previous[side] += wcDepth(wsRead64(s, edge + ((s.w[edge] == i) ? 6u : 8u)), 1.0);
        conductance[side] += float(s.w[edge + 5u]);
      }
      float stepScale = pushConstants.deltaTime / pushConstants.pipeLengthSquared;
      previous = (stepScale > 0.0) ? (previous / stepScale) : vec4(0.0);
      vec4 flow = applyWaterDriversPush(p, waterStoreysColumn(t, room), previous, t, room);
      vec4 push = max(vec4(0.0), flow - previous) * stepScale;
      for(uint j = start; j < stop; j++){
        uint edge = wsEdge(s, s.w[wsAdjacency(s, j)]);
        bool owner = s.w[edge] == i;
        uint side = waterStoreysSide(state, edge, i);
        float amount = push[side] * (float(s.w[edge + 5u]) / max(1.0, conductance[side]));
        wsWrite64(s, edge + (owner ? 10u : 12u), wcAmount(min(256.0, amount), 1.0, false));
        if(owner){
          s.w[edge + 14u] = 0x80000000u;
        }
      }
    }
  }
}

// The pump workgroup processes slots in order. Without a barrier between slots,
// two intakes could remove the same water or a downstream pump could miss a delivery.
shared uvec2 wcParts[65];

void wcPumpSync(){
  memoryBarrierBuffer();
  barrier();
}

VC1U64 wcPrefix(VC1U64 value, out VC1U64 total){
  uint lane = gl_LocalInvocationIndex;
  wcParts[lane + 1u] = uvec2(vc1Lo(value), vc1Hi(value));
  barrier();
  if(lane == 0u){
    wcParts[0] = uvec2(0u);
    VC1U64 sum = vc1Zero();
    for(uint i = 1u; i <= 64u; i++){
      sum = vc1Add(sum, vc1Make(wcParts[i].x, wcParts[i].y));
      wcParts[i] = uvec2(vc1Lo(sum), vc1Hi(sum));
    }
  }
  barrier();
  total = vc1Make(wcParts[64].x, wcParts[64].y);
  VC1U64 result = vc1Make(wcParts[lane].x, wcParts[lane].y);
  barrier();
  return result;
}

// Shares are differences of cumulative floors. With an unobstructed outlet even
// the last unit is accounted for, independently of workgroup scheduling.
VC1U64 wcShare(VC1U64 quantity, VC1U64 weight, VC1U64 total){
  if(vc1IsZero(weight)){
    return vc1Zero();
  }
  if(vc1Equal(weight, total)){
    return quantity;
  }
  VC1U128 product = vc1U128Mul64(quantity, weight);
  if(vc1IsZero(product.hi)){
    VC1U64 quotient, remainder;
    vc1DivMod(product.lo, total, quotient, remainder);
    return quotient;
  }
  VC1U128 quotient, remainder;
  vc1U128DivMod(product, VC1U128(total, vc1Zero()), quotient, remainder);
  return quotient.lo;
}

struct WCPort {
  vec4 center;
  float radius;
  ivec2 cell;
  ivec2 origin;
  int width;
};

WCPort wcPort(vec4 center){
  int n = int(pushConstants.waterHeightMapResolution);
  float radius = length(center.xyz);
  vec3 direction = (radius > 0.0) ? (center.xyz / radius) : vec3(0.0, 0.0, 1.0);
  ivec2 cell = clamp(ivec2(octPlanetUnsignedEncode(direction) * float(n)), ivec2(0), ivec2(n - 1));
  // Bound the footprint in the unfolded chart. The projected angular distance
  // is bounded by twice the chord in units of the sphere radius.
  int extent = 2 + int(ceil(float(n) * min(1.0, 2.0 * center.w / max(radius, 1e-6))));
  int width = (extent * 2) + 1;
  return WCPort(center, radius, cell, (width < n) ? (cell - extent) : ivec2(0), min(n, width));
}

bool wcInWindow(WCPort port, ivec2 p){
  return all(lessThan(uvec2(p - port.origin), uvec2(port.width)));
}

// A footprint crossing a fold can contain several images of a texel. Choose
// the first chart containing it, in the order interior, x, y, then both folds.
bool wcPortCell(WCPort port, uint i, out ivec2 p){
  int n = int(pushConstants.waterHeightMapResolution);
  ivec2 q = port.origin + ivec2(i % uint(port.width), i / uint(port.width));
  bvec2 outside = greaterThanEqual(uvec2(q), uvec2(n));
  p = wrapOctahedralTexelCoordinates(q, ivec2(n));
  if(!any(outside)){
    return true;
  }
  if(wcInWindow(port, p)){
    return false;
  }
  ivec2 mirror = ivec2(n - 1) - p;
  ivec2 shift = ivec2((port.origin.x < 0) ? -n : n, (port.origin.y < 0) ? -n : n);
  if(outside.y && wcInWindow(port, mirror + ivec2(shift.x, 0))){
    return false;
  }
  if(all(outside) && wcInWindow(port, mirror + ivec2(0, shift.y))){
    return false;
  }
  return true;
}

struct WCTap {
  uint key;
  uint texel;
  uint room;
  float area;
};

// room == 0 denotes a smooth column outside the graph. A smooth endpoint
// inside it already holds its unspent balance after all edge transfers.
bool wcTap(WSBuffer s, WCPort port, ivec2 p, out WCTap tap){
  if((pushConstants.tileMode != 0u) && !waterTileComputedAt(p)){
    return false;
  }
  tap.key = (uint(p.y) * s.w[1]) + uint(p.x);
  tap.texel = waterStoreysTexel(uvec2(p));
  tap.room = 0u;
  if(tap.texel != 0u){
    if((s.w[tap.texel + 8u] & wcAwake) == 0u){
      return false;
    }
    tap.room = waterStoreysRoom(tap.texel, port.radius);
    if(tap.room == 0u){
      return false;
    }
    tap.area = waterStoreysVolume(s.w[tap.texel + 8u]) ? float(s.w[tap.texel + 3u]) / wcOne : wcMapArea(tap.key);
  }else{
    if(port.radius < readWaterSimulationTerrainRadius(p, tap.key)){
      return false;
    }
    tap.area = wcMapArea(tap.key);
  }
  return tap.area > 0.0;
}

bool wcTapProfile(WSBuffer s, WCPort port, uint i, out WCTap tap, out float profile){
  ivec2 p;
  if(!wcPortCell(port, i, p)){
    return false;
  }
  vec3 direction = normalize(octPlanetUnsignedDecode((vec2(p) + vec2(0.5)) / float(s.w[1])));
  profile = getWaterDriverProfile(port.center, direction);
  return (profile > 0.0) && wcTap(s, port, p, tap);
}

float wcSurfaceBalance(WSBuffer s, WCTap tap){
  ivec2 p = ivec2(tap.key % s.w[1], tap.key / s.w[1]);
  vec4 flow = vec4(waterFlowMap.values[getFlowMapIndex(p)]);
  precise float spent = (dot(flow, vec4(1.0)) * pushConstants.deltaTime) / (pushConstants.pipeLengthSquared * tap.area);
  return max(0.0, inWaterHeightMap.values[tap.key] - spent);
}

VC1U64 wcTankBalance(WSBuffer s, WCTap tap){
  if(tap.room == 0u){
    return wcAmount(wcSurfaceBalance(s, tap), tap.area, false);
  }
  return wsRead64(s, tap.room + 3u);
}

// Use the very same upper bound as the pressure step, including the limited
// compressed storage above a finite ceiling.
VC1U64 wcTankSpace(WSBuffer s, WCTap tap){
  if(tap.room == 0u){
    return vc1Make(0xffffffffu, 0x7fffffffu);
  }
  uint high = s.w[tap.room + 2u];
  uint limit = (high == 0x7fffffffu) ? 536870912u : (high - s.w[tap.room + 1u]) + 4194304u;
  VC1U64 capacity = vc1ShiftRight(vc1MulU32(limit, s.w[tap.texel + 3u]), 16);
  VC1U64 balance = wsRead64(s, tap.room + 3u);
  return vc1Less(balance, capacity) ? vc1Sub(capacity, balance) : vc1Zero();
}

VC1U64 wcTankChange(WSBuffer s, WCTap tap, VC1U64 amount, bool deliver){
  if(vc1IsZero(amount)){
    return amount;
  }
  if(tap.room == 0u){
    float before = inWaterHeightMap.values[tap.key];
    float delta = wcDepth(amount, tap.area);
    float after = deliver ? before + delta : before - delta;
    if((after == before) || (after < 0.0)){
      return vc1Zero();
    }
    inWaterHeightMap.values[tap.key] = _float(after);
  }else{
    VC1U64 before = wsRead64(s, tap.room + 3u);
    VC1U64 after = deliver ? vc1Add(before, amount) : vc1Sub(before, amount);
    wsWrite64(s, tap.room + 3u, after);
    uint high = s.w[tap.room + 2u];
    if(high != 0x7fffffffu){
      // Pumping changes the storage after the solve. Its old warm start is
      // no longer a pressure solution for this room.
      uint height = high - s.w[tap.room + 1u];
      VC1U64 full = vc1MulU32(height, s.w[tap.texel + 3u]);
      s.w[tap.room + 5u] = vc1Less(vc1ShiftLeft(after, 16), full) ? 0u : 1u;
    }
  }
  if(tap.texel != 0u){
    s.w[tap.texel + 8u] |= wcPressureOrFall;
  }
  return amount;
}

VC1U64 wcOutletWeight(WSBuffer s, WCPort port, uint i, out WCTap tap){
  float profile;
  if(!wcTapProfile(s, port, i, tap, profile) || vc1IsZero(wcTankSpace(s, tap))){
    return vc1Zero();
  }
  return vc1FromUint(uint(max(1.0, floor(profile * tap.area * WATER_DRIVERS_WEIGHT_SCALE))));
}

VC1U64 wcDischarge(WSBuffer s, WCPort port, VC1U64 tank){
  WCTap center;
  // Even an open rim must not pump through a closed or sleeping outlet at the center.
  if((port.radius <= 0.0) || (port.center.w <= 0.0) || !wcTap(s, port, port.cell, center)){
    return tank;
  }
  uint lane = gl_LocalInvocationIndex;
  uint count = uint(port.width) * uint(port.width);
  VC1U64 own = vc1Zero();
  for(uint i = lane; i < count; i += 64u){
    WCTap tap;
    own = vc1Add(own, wcOutletWeight(s, port, i, tap));
  }
  // All readers of the outlet center and its neighbors must finish before
  // the first delivery changes either the capacity or the activity flags.
  wcPumpSync();
  VC1U64 total;
  VC1U64 prefix = wcPrefix(own, total);
  if(vc1IsZero(total)){
    return tank;
  }
  VC1U64 delivered = vc1Zero();
  VC1U64 previous = wcShare(tank, prefix, total);
  for(uint i = lane; i < count; i += 64u){
    WCTap tap;
    VC1U64 weight = wcOutletWeight(s, port, i, tap);
    if(!vc1IsZero(weight)){
      prefix = vc1Add(prefix, weight);
      VC1U64 next = wcShare(tank, prefix, total);
      VC1U64 share = vc1Sub(next, previous);
      previous = next;
      VC1U64 space = wcTankSpace(s, tap);
      delivered = vc1Add(delivered, wcTankChange(s, tap, vc1Less(space, share) ? space : share, true));
    }
  }
  wcPumpSync();
  wcPrefix(delivered, total);
  return vc1Sub(tank, total);
}

VC1U64 wcSuction(WSBuffer s, WCPort port, float rate){
  WCTap center;
  if((port.radius <= 0.0) || (port.center.w <= 0.0) || (rate <= 0.0) ||
     !wcTap(s, port, port.cell, center)){
    return vc1Zero();
  }
  float depth = (center.room == 0u) ? wcSurfaceBalance(s, center) :
                wcDepth(wsRead64(s, center.room + 3u), center.area);
  // All lanes sample the running condition before the intake can change the center.
  wcPumpSync();
  if(depth <= 0.03){
    return vc1Zero();
  }
  VC1U64 taken = vc1Zero();
  uint count = uint(port.width) * uint(port.width);
  for(uint i = gl_LocalInvocationIndex; i < count; i += 64u){
    WCTap tap;
    float profile;
    if(wcTapProfile(s, port, i, tap, profile)){
      VC1U64 request = wcAmount(min(65536.0, rate * profile), tap.area, false);
      VC1U64 available = wcTankBalance(s, tap);
      taken = vc1Add(taken, wcTankChange(s, tap, vc1Less(available, request) ? available : request, false));
    }
  }
  wcPumpSync();
  VC1U64 total;
  wcPrefix(taken, total);
  return total;
}

void wcReservePumps(WSBuffer s){
  uint lane = gl_LocalInvocationIndex;
  uint oldCount = s.w[8];
  wcPumpSync();
  if((s.w[14] < uint(WATER_PUMPS_MAX)) || (oldCount > uint(WATER_PUMPS_MAX))){
    return;
  }
  if(lane < uint(WATER_PUMPS_MAX)){
    uint pump = wsPump(s, lane);
    if(lane >= oldCount){
      for(uint k = 0u; k < 9u; k++){
        s.w[pump + k] = 0u;
      }
      // Migrate the last completed surface step once. The coupled tank then
      // survives topology transfers, inactive slots and pauses between batches.
      uint readHalf = ((pushConstants.frameIndex + 1u) & 1u) * uint(WATER_PUMPS_MAX);
      uint prior = waterDrivers.pumpTaken[readHalf + lane];
      // If the provisional graph is superseded before its first commit, the
      // replacement can recover the same legacy tank at either frame parity.
      waterDrivers.pumpTaken[(readHalf ^ uint(WATER_PUMPS_MAX)) + lane] = prior;
      if(prior != 0u){
        VC1U64 scaled = vc1Add(vc1MulU32(prior, 1048576u), vc1FromUint(500000u));
        wsWrite64(s, pump + 7u, wcDivide(scaled, 1000000u));
        // A legacy balance has no stored port. Capture its current outlet
        // now, before another frame can replace the driver during a solve.
        if((lane < waterDrivers.header.x) && (waterDrivers.pumpIntake[lane].w > 0.0)){
          WCPort source = wcPort(waterDrivers.pumpIntake[lane]);
          WCPort target = wcPort(waterDrivers.pumpOutlet[lane]);
          s.w[pump + 1u] = uint(source.cell.y) * s.w[1] + uint(source.cell.x);
          s.w[pump + 2u] = uint(waterStoreysHeight(source.radius));
          s.w[pump + 3u] = uint(target.cell.y) * s.w[1] + uint(target.cell.x);
          s.w[pump + 4u] = uint(waterStoreysHeight(target.radius));
        }else{
          // There is no safe destination for a disconnected legacy tank.
          // An open ceiling cannot be produced by waterStoreysHeight.
          s.w[pump + 4u] = 0x7fffffffu;
        }
      }
    }
    // The pressure step also supports independent pumps. These slots are
    // exclusively driven here and must never be processed a second time.
    s.w[pump] = 0u;
  }
  if(lane == 0u){
    s.w[8] = uint(WATER_PUMPS_MAX);
  }
}

// A slot can be reused by an unrelated pump. Complete the old transfer at
// its saved outlet cell only, even when the new outlet is in another basin.
// The old footprint is not stored, so never spread it across a closed wall.
VC1U64 wcPreviousOutlet(WSBuffer s, uint pump, VC1U64 tank){
  uint key = s.w[pump + 3u];
  int height = int(s.w[pump + 4u]);
  if((height == 0x7fffffff) || (key >= s.w[1] * s.w[1])){
    return tank;
  }
  ivec2 cell = ivec2(key % s.w[1], key / s.w[1]);
  float radius = pushConstants.bottomRadius + float(height) / wcUnits;
  WCPort previous = WCPort(vec4(0.0), radius, cell, cell, 1);
  WCTap tap;
  if(!wcTap(s, previous, cell, tap)){
    return tank;
  }
  if((tap.room != 0u) && ((height < int(s.w[tap.room + 1u])) || (height >= int(s.w[tap.room + 2u])))){
    return tank;
  }
  VC1U64 freeAmount = wcTankSpace(s, tap);
  VC1U64 accepted = wcTankChange(s, tap, vc1Less(tank, freeAmount) ? tank : freeAmount, true);
  return vc1Sub(tank, accepted);
}

void wcPumps(WSBuffer s){
  uint lane = gl_LocalInvocationIndex;
  uint count = min(waterDrivers.header.x, uint(WATER_PUMPS_MAX));
  if((s.w[14] < uint(WATER_PUMPS_MAX)) || (s.w[8] != uint(WATER_PUMPS_MAX))){
    wcPumpSync();
    if(lane == 0u){
      atomicOr(s.w[0], 512u);
    }
    return;
  }
  if(lane < uint(WATER_PUMPS_MAX)){
    for(uint halfIndex = 0u; halfIndex < 2u; halfIndex++){
      uint slot = (halfIndex * uint(WATER_PUMPS_MAX)) + lane;
      waterDrivers.pumpTaken[slot] = 0u;
      waterDrivers.pumpOutletWeight[slot] = 0u;
    }
  }
  //for(uint index = 0u; index < count; index++){
  for(uint index = 0u; index < uint(WATER_PUMPS_MAX); index++){
    vec4 intake = waterDrivers.pumpIntake[index];
    uint pump = wsPump(s, index);
    VC1U64 tank = wsRead64(s, pump + 7u);
    bool connected = (index < count) && (intake.w > 0.0);
    //if(intake.w <= 0.0){
    if(!connected && vc1IsZero(tank)){
      continue;
    }
    //uint pump = wsPump(s, index);
    WCPort source = wcPort(intake);
    WCPort target = wcPort(waterDrivers.pumpOutlet[index]);
    float rate = waterDrivers.pumpRate[index].x * pushConstants.deltaTime;
    //VC1U64 tank = wsRead64(s, pump + 7u);
    bool previous = !vc1IsZero(tank) &&
                    (!connected || (s.w[pump + 3u] != uint(target.cell.y) * s.w[1] + uint(target.cell.x)) ||
                     (s.w[pump + 4u] != uint(waterStoreysHeight(target.radius))));
    wcPumpSync();
    if(previous){
      if(lane == 0u){
        wsWrite64(s, pump + 7u, wcPreviousOutlet(s, pump, tank));
      }
      wcPumpSync();
      tank = wsRead64(s, pump + 7u);
      wcPumpSync();
      if(!connected || !vc1IsZero(tank)){
        continue;
      }
    }
    if(!vc1IsZero(tank)){
      tank = wcDischarge(s, target, tank);
    }
    VC1U64 taken = vc1Zero();
    // A transfer can outlive the last cave. Empty the remaining tanks at
    // their saved ports without creating another loan while the empty graph
    // waits for retirement. Sealed balances do not own any active columns.
    //if(vc1IsZero(tank)){
    if((s.w[5] != 0u) && vc1IsZero(tank)){
      taken = wcSuction(s, source, rate);
      tank = taken;
    }
    if(lane == 0u){
      s.w[pump + 1u] = (uint(source.cell.y) * s.w[1]) + uint(source.cell.x);
      s.w[pump + 2u] = uint(waterStoreysHeight(source.radius));
      s.w[pump + 3u] = (uint(target.cell.y) * s.w[1]) + uint(target.cell.x);
      s.w[pump + 4u] = uint(waterStoreysHeight(target.radius));
      wsWrite64(s, pump + 5u, wcAmount(min(65536.0, rate), 1.0, false));
      wsWrite64(s, pump + 7u, tank);
      waterDrivers.pumpFrameTaken[index] += uint(roundEven(wcDepth(taken, 1.0) * WATER_DRIVERS_TAKEN_SCALE));
    }
    wcPumpSync();
  }
  // An empty tank does not own any water and need not keep an otherwise
  // empty graph alive. Both legacy halves were cleared above. If a new
  // coupled step starts, wcReservePumps reconstructs the slots from zero.
  // Inspect inactive slots too, as a stopped pump can still hold water.
  wcPumpSync();
  if(lane == 0u){
    bool empty = true;
    for(uint i = 0u; i < uint(WATER_PUMPS_MAX); i++){
      if(!vc1IsZero(wsRead64(s, wsPump(s, i) + 7u))){
        empty = false;
        break;
      }
    }
    if(empty){
      s.w[8] = 0u;
    }
  }
}

#endif
