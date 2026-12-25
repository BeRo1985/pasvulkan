#ifndef PLANET_WATER_DRIVERS_GLSL
#define PLANET_WATER_DRIVERS_GLSL

// Things that drive or sample the water: pumps, driven wheels and probes for wheels that turn freely.
//
// - A pump takes water away at its intake and gives the same amount out at its outlet, in the water height pass.
//   The intake takes at most what is there, so a pump on nearly dry ground moves less. The outlet gives what the
//   intake really took in the previous step, spread by the outlet's own profile, so no water is made or lost: the
//   intake sums what it took and the outlet sums its profile weights, both in fixed point with integer atomics, and
//   the next step divides the one by the other. The two halves of those sums alternate with the step.
//   A pump only runs while there are more than 3 cm of water at the centre of its intake.
// - A driven wheel adds the flux of water of its speed to the flows under it in the outflow pass, before the K
//   factor, which keeps it from moving more than there is. With a head given it is a wheel with a limited force: it
//   only speeds the water up to its own speed and raises it by no more than that head. With a reach given the flows
//   around it die away much slower than elsewhere, so that the stream it drives carries on along a river.
// - A probe sums the velocity of the water under it, weighted by the water there, in the water height pass. The CPU
//   reads the sums back to turn a free wheel or to measure a current.
//
// All of them have a round footprint of a radius in metres with a soft rim: full up to 30 % of the radius, nothing
// beyond it. The equal area octahedral map gives every cell the same area, 4 pi r^2 / N^2, so a column times the cell
// area is a volume everywhere.
//
// Requires octahedral.glsl and the push constants of planet_water_simulation.glsl.

#define WATER_PUMPS_MAX 16 // Must match TWaterDrivers.MaxPumps on the Pascal side
#define WATER_PUSHES_MAX 16 // Must match TWaterDrivers.MaxPushes
#define WATER_PROBES_MAX 16 // Must match TWaterDrivers.MaxProbes

#define WATER_DRIVERS_TAKEN_SCALE 1e6 // Fixed point of the column sums of the pumps, units per metre
#define WATER_DRIVERS_WEIGHT_SCALE 1e4 // Fixed point of the profile weights of the pump outlets
#define WATER_DRIVERS_PROBE_SCALE 1e3 // Fixed point of the probe sums

layout(set = 0, binding = 10, std430) buffer WaterDrivers {
  // x = pump slots in use, y = driven wheel slots in use, z = probe slots in use, w unused
  uvec4 header;
  // xyz = centre of the intake in planet space (metres), w = its radius in metres, 0 = slot unused
  vec4 pumpIntake[WATER_PUMPS_MAX];
  // xyz = centre of the outlet in planet space, w = its radius in metres
  vec4 pumpOutlet[WATER_PUMPS_MAX];
  // x = column the intake takes per second at full profile, in metres
  vec4 pumpRate[WATER_PUMPS_MAX];
  // xyz = centre in planet space, w = radius in metres, 0 = slot unused
  vec4 pushPositionRadius[WATER_PUSHES_MAX];
  // xyz = velocity in planet space in metres per second
  vec4 pushVelocity[WATER_PUSHES_MAX];
  // x = the most it raises the water by in meters, 0 = no limit, y = reach of its stream in meters, 0 = none
  vec4 pushParameters[WATER_PUSHES_MAX];
  // xyz = centre in planet space, w = radius in metres, 0 = slot unused
  vec4 probePositionRadius[WATER_PROBES_MAX];
  // Zeroed by the CPU once per frame, summed over all steps of the frame, read back: the column the intake of each
  // pump took (WATER_DRIVERS_TAKEN_SCALE) ...
  uint pumpFrameTaken[WATER_PUMPS_MAX];
  // ... and per probe, the velocity times the water (xyz) and the water (w), each times its profile
  // (WATER_DRIVERS_PROBE_SCALE)
  ivec4 probeSums[WATER_PROBES_MAX];
  // Kept on the GPU only, two halves alternating with the step: the column the intake took and the profile weights
  // of the outlet (WATER_DRIVERS_WEIGHT_SCALE)
  uint pumpTaken[WATER_PUMPS_MAX * 2];
  uint pumpOutletWeight[WATER_PUMPS_MAX * 2];
} waterDrivers;

// The footprint of a driver centred at center with the given radius, at the cell in the unit direction
float getWaterDriverProfile(const in vec4 centerRadius, const in vec3 direction){
  if(centerRadius.w <= 0.0){
    return 0.0;
  }
  const float distanceToCenter = length((direction * length(centerRadius.xyz)) - centerRadius.xyz);
  return 1.0 - smoothstep(centerRadius.w * 0.3, centerRadius.w, distanceToCenter);
}

// Edge length of a cell at the radius of the given point, from the equal area of all cells
float getWaterDriverCellSize(const in vec3 position){
  return (3.5449077018 * length(position)) / float(pushConstants.waterHeightMapResolution); // sqrt(4 pi) r / N
}

// World directions of the map's +x and +y at a cell, from its neighbours, each wrapped on its own, so that a cell
// outside the map (a border cell of the flow map) gets the axes of its own mirrored orientation
void getWaterDriverMapAxes(const in ivec2 p, out vec3 axisX, out vec3 axisY){
  const ivec2 size = ivec2(int(pushConstants.waterHeightMapResolution));
  const vec2 inverseSize = vec2(1.0) / vec2(size);
  const vec3 east = normalize(octPlanetUnsignedDecode((vec2(wrapOctahedralTexelCoordinates(p + ivec2(1, 0), size)) + vec2(0.5)) * inverseSize));
  const vec3 west = normalize(octPlanetUnsignedDecode((vec2(wrapOctahedralTexelCoordinates(p - ivec2(1, 0), size)) + vec2(0.5)) * inverseSize));
  const vec3 south = normalize(octPlanetUnsignedDecode((vec2(wrapOctahedralTexelCoordinates(p + ivec2(0, 1), size)) + vec2(0.5)) * inverseSize));
  const vec3 north = normalize(octPlanetUnsignedDecode((vec2(wrapOctahedralTexelCoordinates(p - ivec2(0, 1), size)) + vec2(0.5)) * inverseSize));
  axisX = east - west;
  axisY = south - north;
  const float lengthX = length(axisX);
  const float lengthY = length(axisY);
  axisX = (lengthX > 1e-12) ? (axisX / lengthX) : vec3(0.0);
  axisY = (lengthY > 1e-12) ? (axisY / lengthY) : vec3(0.0);
}

// The four outflows (east, south, west, north) of the cell at p, which holds the given column, as the driven wheels
// over it make them: every step the flux of water of the wheel's speed is added along its direction, v times the
// column per cell width in the units of the flow map (where a flow f lowers the column by f dt / pipeLengthSquared),
// fully at the centre and less towards the rim. Added to the flow kept from the step before, it builds up until the
// K factor of the outflow pass limits it. It only pushes towards the neighbours whose ground lies below the water
// surface of the cell (open, 1 per direction east, south, west, north): a wheel close to a steep bank otherwise
// pressed the water up into the bank, from where it ran down again as a waterfall, and its stream kept doing so.
//vec4 applyWaterDriversPush(const in ivec2 p, const in float column, vec4 outFlow){
//vec4 applyWaterDriversPush(const in ivec2 p, const in float column, vec4 outFlow, const in uint texel, const in uint room){
vec4 applyWaterDriversPush(const in ivec2 p, const in float column, vec4 outFlow, const in uint texel, const in uint room, const in vec4 open){
  const uint countPushes = min(waterDrivers.header.y, uint(WATER_PUSHES_MAX));
  if((countPushes == 0u) || (column <= 0.0)){
    return outFlow;
  }
  const ivec2 size = ivec2(int(pushConstants.waterHeightMapResolution));
  const ivec2 wrapped = wrapOctahedralTexelCoordinates(p, size);
  const vec3 direction = normalize(octPlanetUnsignedDecode((vec2(wrapped) + vec2(0.5)) / vec2(size)));
  bool axesKnown = false;
  vec3 axisX = vec3(0.0), axisY = vec3(0.0);
  for(uint index = 0u; index < countPushes; index++){
    const vec4 centerRadius = waterDrivers.pushPositionRadius[index];
    const float profile = getWaterDriverProfile(centerRadius, direction);
    if(profile > 0.0){
      if((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) != 0u){
        float radius = length(centerRadius.xyz);
        if(room != 0u){
          if(waterStoreysRoom(texel, radius) != room){
            continue;
          }
        }else if(radius < readWaterSimulationTerrainRadius(wrapped, (uint(wrapped.y) * uint(size.x)) + uint(wrapped.x))){
          continue;
        }
      }
      if(!axesKnown){
        // From the cell's own neighbours, before wrapping: a border cell of the flow map is a virtual copy of the
        // cell across the seam, mirrored, and its four flows run along its own neighbours, not along those of the
        // real cell it copies, which point the other way across the seam
        getWaterDriverMapAxes(p, axisX, axisY);
        axesKnown = true;
      }
      const vec3 velocity = waterDrivers.pushVelocity[index].xyz;
      const vec2 mapFlux = vec2(dot(axisX, velocity), dot(axisY, velocity)) * (column * pushConstants.pipeLengthSquared / getWaterDriverCellSize(centerRadius.xyz));
      const float head = waterDrivers.pushParameters[index].x;
      if(head > 0.0){
        // As the pressure of a slope of the water that adds up to the head across the footprint, whose profile
        // integrates to 1.3 times the radius, and only as far as the water is slower than the wheel
        const float fluxLength = length(mapFlux);
        if(fluxLength > 1e-9){
          const vec2 fluxDirection = mapFlux / fluxLength;
          const float missing = fluxLength - dot(vec2(outFlow.x - outFlow.z, outFlow.y - outFlow.w), fluxDirection);
          const float slopeFlux = (head / (1.3 * centerRadius.w)) * getWaterDriverCellSize(centerRadius.xyz) *
                                  pushConstants.crossSectionalPipeArea * pushConstants.gravity * pushConstants.compensationFactor * pushConstants.deltaTime * pushConstants.strength *
                                  ((waterDrivers.pushParameters[index].y > 0.0) ? 2.0 : 1.0);
          const vec2 push = fluxDirection * (clamp(missing, 0.0, slopeFlux) * profile);
          //outFlow += max(vec4(0.0), vec4(push.x, push.y, -push.x, -push.y));
          outFlow += max(vec4(0.0), vec4(push.x, push.y, -push.x, -push.y)) * open;
        }
      }else{
        //outFlow += max(vec4(0.0), vec4(mapFlux.x, mapFlux.y, -mapFlux.x, -mapFlux.y)) * profile;
        outFlow += max(vec4(0.0), vec4(mapFlux.x, mapFlux.y, -mapFlux.x, -mapFlux.y)) * (profile * open);
      }
    }
  }
  return outFlow;
}

// Open towards every neighbour, as for the rooms of the storeys
vec4 applyWaterDriversPush(const in ivec2 p, const in float column, const in vec4 outFlow, const in uint texel, const in uint room){
  return applyWaterDriversPush(p, column, outFlow, texel, room, vec4(1.0));
}

vec4 applyWaterDriversPush(const in ivec2 p, const in float column, const in vec4 outFlow, const in vec4 open){
  return applyWaterDriversPush(p, column, outFlow, 0u, 0u, open);
}

vec4 applyWaterDriversPush(const in ivec2 p, const in float column, const in vec4 outFlow){
  return applyWaterDriversPush(p, column, outFlow, 0u, 0u, vec4(1.0));
}

// How the flow at the cell at p answers to a slope of the water (x, times the usual) and the share of the flow of the
// step before that is kept (y). Within the reach of the stream of a running wheel a small slope is enough to carry the
// water on over a long way: it answers stronger, twice as much being well within what the step size keeps stable, and
// nearly all of the flow is kept. Without wheels with a reach it is exactly (1, attenuation).
vec2 getWaterDriversStream(const in ivec2 p){
  const uint countPushes = min(waterDrivers.header.y, uint(WATER_PUSHES_MAX));
  float stream = 0.0;
  bool directionKnown = false;
  vec3 direction = vec3(0.0);
  for(uint index = 0u; index < countPushes; index++){
    const vec4 centerRadius = waterDrivers.pushPositionRadius[index];
    const float reach = waterDrivers.pushParameters[index].y;
    if((centerRadius.w > 0.0) && (reach > 0.0)){
      if((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) != 0u){
        const ivec2 wrapped = wrapOctahedralTexelCoordinates(p, ivec2(pushConstants.waterHeightMapResolution));
        if(length(centerRadius.xyz) < readWaterSimulationTerrainRadius(wrapped, (uint(wrapped.y) * pushConstants.waterHeightMapResolution) + uint(wrapped.x))){
          continue;
        }
      }
      if(!directionKnown){
        const ivec2 size = ivec2(int(pushConstants.waterHeightMapResolution));
        direction = normalize(octPlanetUnsignedDecode((vec2(wrapOctahedralTexelCoordinates(p, size)) + vec2(0.5)) / vec2(size)));
        directionKnown = true;
      }
      stream = max(stream, 1.0 - smoothstep(reach * 0.7, reach, length((direction * length(centerRadius.xyz)) - centerRadius.xyz)));
    }
  }
  return (stream > 0.0) ? vec2(1.0 + stream, pow(pushConstants.attenuation, mix(1.0, 0.012, stream))) : vec2(1.0, pushConstants.attenuation);
}

// The pumps' share of the new column of the cell at p (inside the map), from the column after the flows. The step's
// half of the sums is frameIndex & 1, the previous step's the other one.
float applyWaterDriversPumps(const in uvec2 p, float column){
  if((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) != 0u){
    // Both endpoints already ran against one common tank after the graph solve.
    return column;
  }
  const uint countPumps = min(waterDrivers.header.x, uint(WATER_PUMPS_MAX));
  if(countPumps == 0u){
    return column;
  }
  const uint writeHalf = (uint(pushConstants.frameIndex) & 1u) * uint(WATER_PUMPS_MAX);
  const uint readHalf = ((uint(pushConstants.frameIndex) + 1u) & 1u) * uint(WATER_PUMPS_MAX);
  const vec3 direction = normalize(octPlanetUnsignedDecode((vec2(p) + vec2(0.5)) / vec2(pushConstants.waterHeightMapResolution)));
  for(uint index = 0u; index < countPumps; index++){
    const vec4 intake = waterDrivers.pumpIntake[index];
    if(intake.w <= 0.0){
      continue;
    }
    const float intakeProfile = getWaterDriverProfile(intake, direction);
    // A pump whose intake runs dry stops taking: it needs more than 3 cm of water at the centre of its intake. Its
    // outlet still gives out what it took in the step before.
    bool running = false;
    if(intakeProfile > 0.0){
      const int resolution = int(pushConstants.waterHeightMapResolution);
      const ivec2 intakeTexel = clamp(ivec2(octPlanetUnsignedEncode(normalize(intake.xyz)) * float(resolution)), ivec2(0), ivec2(resolution - 1));
      running = float(inWaterHeightMap.values[(uint(intakeTexel.y) * uint(resolution)) + uint(intakeTexel.x)]) > 0.03;
    }
    if(running){
      const uint taken = uint(min(column, waterDrivers.pumpRate[index].x * pushConstants.deltaTime * intakeProfile) * WATER_DRIVERS_TAKEN_SCALE);
      if(taken > 0u){
        // Taken by the rounded amount, so that the outlet gives out exactly that
        column = max(0.0, column - (float(taken) / WATER_DRIVERS_TAKEN_SCALE));
        atomicAdd(waterDrivers.pumpTaken[writeHalf + index], taken);
        atomicAdd(waterDrivers.pumpFrameTaken[index], taken);
      }
    }
    const uint outletWeight = uint(getWaterDriverProfile(waterDrivers.pumpOutlet[index], direction) * WATER_DRIVERS_WEIGHT_SCALE);
    if(outletWeight > 0u){
      atomicAdd(waterDrivers.pumpOutletWeight[writeHalf + index], outletWeight);
      const uint previousWeights = waterDrivers.pumpOutletWeight[readHalf + index];
      if(previousWeights > 0u){
        column += (float(waterDrivers.pumpTaken[readHalf + index]) / WATER_DRIVERS_TAKEN_SCALE) * (float(outletWeight) / float(previousWeights));
      }
    }
  }
  return column;
}

// Convert the outgoing amounts actually booked by the storey limiter back to the
// four flow units used by the wheel probes. The reverse transfer belongs to the neighbor.
vec4 getWaterStoreysProbeFlow(const in uint room){
  WaterStoreysState state = WaterStoreysState(pushConstants.storeysInfo);
  uint roomIndex = (room - state.w[17]) / 10u;
  uint first = state.w[22] + state.w[room + 8u];
  uint end = first + state.w[room + 9u];
  vec4 flow = vec4(0.0);
  for(uint j = first; j < end; j++){
    uint edge = state.w[18] + (state.w[j] * 18u);
    uint side = waterStoreysSide(state, edge, roomIndex);
    flow[side] += waterStoreysAmount(state, edge + ((state.w[edge] == roomIndex) ? 10u : 12u));
  }
  return (pushConstants.deltaTime > 0.0) ? (flow * (pushConstants.pipeLengthSquared / pushConstants.deltaTime)) : vec4(0.0);
}

// Adds the cell at p (inside the map), with its column and its four outflows, to the probes over it
void addWaterDriversProbes(const in uvec2 p, const in float column, const in vec4 outFlow){
  const uint countProbes = min(waterDrivers.header.z, uint(WATER_PROBES_MAX));
  //if((countProbes == 0u) || (column <= 1e-4)){
  if(countProbes == 0u){
    return;
  }
  const uint texel = waterStoreysTexel(p);
  const bool volume = waterStoreysVolume(waterStoreysFlags(texel));
  if(!volume && (column <= 1e-4)){
    return;
  }
  const vec3 direction = normalize(octPlanetUnsignedDecode((vec2(p) + vec2(0.5)) / vec2(pushConstants.waterHeightMapResolution)));
  bool axesKnown = false;
  vec3 axisX = vec3(0.0), axisY = vec3(0.0);
  for(uint index = 0u; index < countProbes; index++){
    const vec4 centerRadius = waterDrivers.probePositionRadius[index];
    const float profile = getWaterDriverProfile(centerRadius, direction);
    if(profile > 0.0){
      float depth = column;
      vec4 localFlow = outFlow;
      if((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) != 0u){
        float radius = length(centerRadius.xyz);
        if(volume){
          uint room = waterStoreysRoom(texel, radius);
          if(room == 0u){
            continue;
          }
          depth = waterStoreysColumn(texel, room);
          if(depth <= 1e-4){
            continue;
          }
          localFlow = getWaterStoreysProbeFlow(room);
        }else{
          uint key = (p.y * pushConstants.waterHeightMapResolution) + p.x;
          if(radius < readWaterSimulationTerrainRadius(ivec2(p), key)){
            continue;
          }
          if(texel != 0u){
            uint room = waterStoreysRoom(texel, radius);
            if(room != 0u){
              localFlow += getWaterStoreysProbeFlow(room);
            }
          }
        }
      }
      if(!axesKnown){
        getWaterDriverMapAxes(ivec2(p), axisX, axisY);
        axesKnown = true;
      }
      // v = f L / (column pipeLengthSquared), so v times the column is f L / pipeLengthSquared
      //const vec3 flux = ((axisX * (outFlow.x - outFlow.z)) + (axisY * (outFlow.y - outFlow.w))) * (getWaterDriverCellSize(centerRadius.xyz) / pushConstants.pipeLengthSquared);
      //const ivec4 value = ivec4(round(vec4(flux, column) * (profile * WATER_DRIVERS_PROBE_SCALE)));
      const vec3 flux = ((axisX * (localFlow.x - localFlow.z)) + (axisY * (localFlow.y - localFlow.w))) * (getWaterDriverCellSize(centerRadius.xyz) / pushConstants.pipeLengthSquared);
      const ivec4 value = ivec4(round(vec4(flux, depth) * (profile * WATER_DRIVERS_PROBE_SCALE)));
      atomicAdd(waterDrivers.probeSums[index].x, value.x);
      atomicAdd(waterDrivers.probeSums[index].y, value.y);
      atomicAdd(waterDrivers.probeSums[index].z, value.z);
      atomicAdd(waterDrivers.probeSums[index].w, value.w);
    }
  }
}

// Zeroes the half of the pump sums the water height pass of this step writes. Called by the first invocations of the
// outflow pass of the step: the water height pass of the previous step, which read this half, is done by then, and
// the barrier between the outflow and the water height pass orders it before the writes.
void clearWaterDriversStepHalf(const in uint invocationIndex){
  if((pushConstants.storeysInfo.x | pushConstants.storeysInfo.y) != 0u){
    return;
  }
  const uint countPumps = min(waterDrivers.header.x, uint(WATER_PUMPS_MAX));
  if(invocationIndex < countPumps){
    const uint writeHalf = (uint(pushConstants.frameIndex) & 1u) * uint(WATER_PUMPS_MAX);
    waterDrivers.pumpTaken[writeHalf + invocationIndex] = 0u;
    waterDrivers.pumpOutletWeight[writeHalf + invocationIndex] = 0u;
  }
}

#endif
