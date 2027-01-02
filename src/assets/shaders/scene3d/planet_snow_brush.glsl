#ifndef PLANET_SNOW_BRUSH_GLSL
#define PLANET_SNOW_BRUSH_GLSL

// The arithmetic of a brush of the snow and sand maps, integers only, so that the brush pass and its CPU twin
// (TpvScene3DPlanet.TSnowSandMaps.ApplyBrushTexel) give the same bits on every machine: no floating point, no
// transcendental functions, every shift and every product within 32 bits. Keep both in step.
//
// Requires planet_snow.glsl and the push constants of planet_snow_brush.comp (pushConstants).

// An integer hash of a texel and a seed
uint planetSnowBrushHash(const in ivec2 aTexel, const in uint aSeed){
  uint h = (uint(aTexel.x) * 0x8da6b343u) ^ (uint(aTexel.y) * 0xd8163841u) ^ (aSeed * 0xcb1ab31fu);
  h ^= h >> 16u;
  h *= 0x7feb352du;
  h ^= h >> 15u;
  h *= 0x846ca68bu;
  h ^= h >> 16u;
  return h;
}

// Value noise on a lattice of (1 << aShift) texels, -32768 .. 32767
int planetSnowBrushValueNoise(const in ivec2 aTexel, const in int aShift, const in uint aSeed){
  const ivec2 cell = aTexel >> aShift;
  const int size = 1 << aShift;
  const ivec2 fraction = aTexel - (cell << aShift);
  const int v00 = int(planetSnowBrushHash(cell + ivec2(0, 0), aSeed) >> 16u) - 32768;
  const int v10 = int(planetSnowBrushHash(cell + ivec2(1, 0), aSeed) >> 16u) - 32768;
  const int v01 = int(planetSnowBrushHash(cell + ivec2(0, 1), aSeed) >> 16u) - 32768;
  const int v11 = int(planetSnowBrushHash(cell + ivec2(1, 1), aSeed) >> 16u) - 32768;
  const int a = (v00 * (size - fraction.x)) + (v10 * fraction.x);
  const int b = (v01 * (size - fraction.x)) + (v11 * fraction.x);
  return ((a * (size - fraction.y)) + (b * fraction.y)) >> (aShift + aShift);
}

// The weight of the brush at an unwrapped texel (0 .. 32768, Q15), the target texel only for the ragged edge
uint planetSnowBrushWeight(const in ivec2 aUnwrapped, const in ivec2 aTarget){

  int innerRadius = int(pushConstants.innerRadius);
  int outerRadius = int(pushConstants.outerRadius);
  if((pushConstants.operation & PLANET_SNOW_BRUSH_FLAG_RAGGED) != 0u){
    // Two octaves as in the prototype: 16 texels (about 1 m) at 0.7 and 4 texels at 0.3
    const int noise = ((planetSnowBrushValueNoise(aTarget, 4, pushConstants.seed) * 22938) +
                       (planetSnowBrushValueNoise(aTarget, 2, pushConstants.seed ^ 0x9e3779b9u) * 9830)) >> 15;
    const int offset = (noise * int(pushConstants.raggedAmplitude)) >> 15;
    innerRadius = max(innerRadius + offset, 0);
    outerRadius = max(outerRadius + offset, innerRadius + 1);
  }

  // Isotropic offset from the center in 1/16 texels of the nominal texel size
  const int dx = (aUnwrapped.x << 4) - pushConstants.centerX;
  const int dy = (aUnwrapped.y << 4) - pushConstants.centerY;
  const int ix = ((pushConstants.metric00 * dx) + (pushConstants.metric01 * dy)) >> 14;
  const int iy = ((pushConstants.metric10 * dx) + (pushConstants.metric11 * dy)) >> 14;
  const uint distanceSquared = uint(ix * ix) + uint(iy * iy);

  const uint innerSquared = uint(innerRadius * innerRadius);
  const uint outerSquared = uint(outerRadius * outerRadius);
  if(distanceSquared >= outerSquared){
    return 0u;
  }else if(distanceSquared <= innerSquared){
    return 32768u;
  }else{
    // Smoothstep over the squared distance, Q15
    const uint range = outerSquared - innerSquared;
    const int shift = max(findMSB(range) - 14, 0);
    const uint n = (distanceSquared - innerSquared) >> uint(shift);
    const uint d = range >> uint(shift);
    const uint t = min((n << 15u) / d, 32767u);
    const uint t2 = (t * t) >> 15u;
    const uint s = (t2 * (98304u - (t << 1u))) >> 15u;
    return 32768u - min(s, 32768u);
  }

}

// The new value of a texel, aMinimum and aMaximum the range of the map
//int planetSnowBrushApply(const in ivec2 aTarget, const in int aOld, const in int aMinimum, const in int aMaximum){
int planetSnowBrushApply(const in ivec2 aTarget, const in int aOld, const in int aMinimum, const in int aMaximum, const in int aWeight){

  const uint operation = pushConstants.operation & PLANET_SNOW_BRUSH_OPERATION_MASK;
  const int amount = pushConstants.amount;
  const int target = pushConstants.target;

  int value = aOld;

  if(operation == PLANET_SNOW_BRUSH_OPERATION_GLOBAL_ADD_CAPPED){

    // Weighted per place (aWeight 0..255): its share of the amount, rounded, none at weight 0
    const int share = ((pushConstants.operation & PLANET_SNOW_BRUSH_FLAG_WEIGHTED) != 0u) ? (((amount * clamp(aWeight, 0, 255)) + 127) / 255) : amount;
    //value = min(aOld + amount, max(aOld, target));
    value = min(aOld + share, max(aOld, target));

  }else if(operation == PLANET_SNOW_BRUSH_OPERATION_GLOBAL_SET){

    value = target;

  }else{

    // The unwrapped texel of this target texel in the window of this dispatch: the window lies in one tile of the
    // mirrored tiling of the octahedral map, mirrored on both axes or not
    const ivec2 unwrapped = (pushConstants.mirror != 0) ? (ivec2(pushConstants.imageOffsetX, pushConstants.imageOffsetY) - aTarget)
                                                        : (aTarget + ivec2(pushConstants.imageOffsetX, pushConstants.imageOffsetY));

    int weight = int(planetSnowBrushWeight(unwrapped, aTarget));
    if(pushConstants.mirror == 2){
      weight = max(weight, int(planetSnowBrushWeight(aTarget, aTarget)));
    }

    if(weight > 0){
      if(operation == PLANET_SNOW_BRUSH_OPERATION_ADD){
        value = aOld + ((amount * weight) >> 15);
        if(amount > 0){
          // The border also stays lower, so that the snow tapers off
          value = min(value, max(aOld, (target * weight) >> 15));
        }
      }else if(operation == PLANET_SNOW_BRUSH_OPERATION_PRESS_TO){
        value = aOld + (((min(aOld, target) - aOld) * weight) >> 15);
      }else if(operation == PLANET_SNOW_BRUSH_OPERATION_RELAX_TO_ZERO){
        value = aOld - ((aOld * ((amount * weight) >> 15)) >> 15);
      }
    }

  }

  return clamp(value, aMinimum, aMaximum);

}

#endif
