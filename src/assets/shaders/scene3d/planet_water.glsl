#ifndef PLANET_WATER_GLSL
#define PLANET_WATER_GLSL

// One stencil may itself sample several other stencils. Keep their
// loop bodies shared in the grid, interior and surface shader stages.
#if defined(WATER_INTERIOR_VERTEX) || defined(TESSELLATION) || defined(WATER_GRID_SURFACE)
  #define WATER_COMPACT_STENCIL
#endif

// DEBUG: 1 = disable ALL procedural water height additions (GPU ripples, rain splashes, UV chop waves,
// Gerstner swell), so the rendered water geometry is purely the simulated/interpolated water height map.
// For isolating the "jelly wobble on still water" issue. Set back to 0 for normal operation.
#define PLANET_WATER_DISABLE_PROCEDURAL_HEIGHT 0

// 1 = sample the water column map with the SAME bilinear basis as the terrain height map instead of bicubic.
#define PLANET_WATER_BILINEAR_WATERMAP 0

// Second, coarser gate against water beyond the terrain silhouette. The water sphere is convex, so it reaches
// past the terrain horizon, and the vertex stages already know whether there is any water over the ground at
// that sphere direction, which they hand over as waterOverSurface (see planet_water.tese / planet_water.mesh).
// 1 = use it where no opaque geometry stands behind the fragment, 0 = rely on the simulated water column
// there alone. Only the tessellation and mesh shader paths have that value, the ray marching one does not.
#define PLANET_WATER_OVER_SURFACE_GATE 1

// The water flags of planetData.flagsResolutions.x (PLANET_WATER_FLAG_*) are defined in planet_flags.glsl, the one
// source of the flag bits; the definitions below are kept for reference only.
#include "planet_flags.glsl"

// Water surface normal handling toggles, driven by planetData.flagsResolutions.x (per-planet render state). The
// pipe simulation cannot reach an exact constant-radius equilibrium on the distorted octahedral grid, so still
// water keeps a static high-frequency wobble in the simulated column that shows up on the specular surface.
//#define PLANET_WATER_FLAG_COARSE_SIM_NORMAL (1u << 3u) // Sample the simulated height with a wider stencil so the high-frequency wobble averages out
//#define PLANET_WATER_FLAG_CALM_SURFACE_NORMAL (1u << 4u) // Blend the surface normal toward the radial normal where the water is calm (uses the activity map)

// Bit 5 is PLANET_FLAG_GRASS_UNDER_LAYERS, not a water flag.
// Apply the Lambertian OneOverPI of pbr.glsl to the direct downwelling irradiance accumulated in
// planet_water.frag's processLight, so it meets waterDiffuseAmbient in the same "ready to multiply by
// albedo" convention. Off reproduces the historical unnormalized sum, where the direct part outweighed
// the ambient one by a factor of PI. Affects the deep-water color, the shore foam and the whitecaps.
//#define PLANET_WATER_FLAG_NORMALIZED_DOWNWELLING (1u << 6u)

// The surface levelling average is available precomputed in PLANET_TEXTURE_WATERLEVELMAP, so one sample can
// replace the inline stencil. The Pascal side only sets this once the bake has actually run and while its
// preconditions hold (see planet_water_level_bake.comp); when it is clear the inline path is used instead, so
// the two always produce a result, never a missing one.
//#define PLANET_WATER_FLAG_BAKED_SURFACE_LEVEL (1u << 7u)

// Render the water surface as the dielectric it physically is, which overrides the configured metalness with
// zero, so that the reflection runs through the dielectric branch of the image based lighting and the Fresnel
// term of the configured index of refraction, instead of through the metal branch whose F0 is the base color.
// Exists next to the metalness value itself so that the two looks can be compared without editing the value.
//#define PLANET_WATER_FLAG_DIELECTRIC_SURFACE (1u << 8u)

// Show the own radiance fraction which the water surface hands to the aerial perspective pass as grey on the
// water itself, instead of the water color. Near one means that the surface is almost purely its own light,
// which is what it should be at the limb, where it is a mirror; lower means that background light shines or
// refracts through it, which is what shallow water should show.
//#define PLANET_WATER_FLAG_DEBUG_OWN_RADIANCE_WEIGHT (1u << 9u)

// The rendered surface comes from the level of the wet neighbours (getWaterNeighbourLevelColumn) instead of the
// levelling over a wide stencil (getWaterLevelledColumn): a wet point shows its own level, a dry point beside water
// takes the level of its wet neighbours but never more than its own ground, so the surface runs level into a spike of
// the ground instead of climbing it.
//#define PLANET_WATER_FLAG_NEIGHBOUR_LEVEL (1u << 10u)

// Stencil widening factor for the coarse simulated-normal step (tuning knob, overridable at compile time).
#ifndef PLANET_WATER_COARSE_SIM_NORMAL_STEP
#define PLANET_WATER_COARSE_SIM_NORMAL_STEP 4.0
#endif

// Activity thresholds (per-step height change in meters) that map to the calm factor for the calm-surface normal.
// At or below LOW the water counts as fully at rest (the normal goes fully radial), at or above HIGH as fully
// active (the simulated normal is kept). The residual pump noise (~0.001-0.002 m/step) should sit below HIGH so
// that settled water reads as calm. Tuning knobs, overridable at compile time.
#ifndef PLANET_WATER_CALM_ACTIVITY_LOW
#define PLANET_WATER_CALM_ACTIVITY_LOW 0.001
#endif
#ifndef PLANET_WATER_CALM_ACTIVITY_HIGH
#define PLANET_WATER_CALM_ACTIVITY_HIGH 0.01
#endif

#include "octahedral.glsl"

#include "octahedralmap.glsl"

#ifdef USE_BUFFER_REFERENCE
#include "planet_water_interior.glsl"
#endif

#if 1
// This solveQuadraticRoots function offers a significant improvement over the old solveQuadraticRoots
// function in terms of numerical stability and accuracy. In computing, especially for floating-point
// numbers, the representation and precision of real numbers are limited, which can lead to issues
// like loss of significance and catastrophic cancellation. This problem is particularly acute when
// dealing with values that are very close in magnitude but have opposite signs.
// The old solveQuadraticRoots function uses a direct approach to calculate the roots of the quadratic
// equation, which suffers from these numerical stability issues. Specifically, when 'b' and the
// square root of the discriminant ('d') in the quadratic formula have values close to each other
// but opposite in sign, it can lead to significant errors due to rounding and cancellation.
// This solveQuadraticRoots function addresses this by using an alternative formulation:
// q = -0.5 * (b + sign(b) * sqrt(b^2 - 4ac))
// t0 = q / a
// t1 = c / q
// This approach ensures that the terms added to compute 'q' always have the same sign, thus avoiding
// the catastrophic cancellation that can occur in the OldSolveQuadraticRoots function. By doing so,
// this solveQuadraticRoots provides more reliable and accurate results, particularly in edge cases
// where precision is crucial.
bool solveQuadraticRoots(float a, float b, float c, out vec2 t){
  float discriminant = (b * b) - ((a * c) * 4.0);
  if(discriminant < 0.0){
    t = vec2(0.0);
    return false;
  }else{
    if(discriminant == 0.0){
      t = vec2(((-0.5 * b) / a));
    }else{
      float q = (b + (sqrt(discriminant) * (b > 0.0 ? 1.0 : -1.0))) * (-0.5);
      t = vec2(q / a, c / q);
      if(t.x > t.y){
        t = t.yx;
      }
    }
    return true;
  }
}
#else
bool solveQuadraticRoots(float a, float b, float c, out vec2 t){
  float discriminant = (b * b) - ((a * c) * 4.0);
  if(discriminant < 0.0){
    t = vec2(0.0);
    return false;
  }else{
    float a2 = a * 2.0;
    if(abs(a2) < 1e-7){
      t = vec2(0.0);
      return false;
    }else{
      float inverseDenominator = 1.0 / a2;
      if(abs(discriminant) < 1e-7){
        t = vec2((-b) * inverseDenominator);
      }else{
        t = fma(vec2(sqrt(discriminant)), vec2(-1.0, 1.0), vec2(-b)) * inverseDenominator;
        if(t.x > t.y){
          t = t.yx;
        }
      }
      return true;
    }
  }
}
#endif

bool intersectRaySphere(vec4 sphere, vec3 rayOrigin, vec3 rayDirection, out float time){
  vec3 sphereCenterToRayOrigin = rayOrigin - sphere.xyz;
  vec2 t;
  bool result = solveQuadraticRoots(dot(rayDirection, rayDirection),
                                    dot(rayDirection, sphereCenterToRayOrigin) * 2.0,
                                    dot(sphereCenterToRayOrigin, sphereCenterToRayOrigin) - (sphere.w * sphere.w),
                                    t);
  if(result){
    if(t.x > t.y){
      t = t.yx;
    }
    if(t.x < 0.0){
      t.x = t.y;
      if(t.x < 0.0){
        result = false;
      }
    }
    time = t.x;
  }
  return result;
}

bool intersectRaySphere(vec4 sphere, vec3 rayOrigin, vec3 rayDirection, out vec2 times){
  vec3 sphereCenterToRayOrigin = rayOrigin - sphere.xyz;
  vec2 t;
  bool result = solveQuadraticRoots(dot(rayDirection, rayDirection),
                                    dot(rayDirection, sphereCenterToRayOrigin) * 2.0,
                                    dot(sphereCenterToRayOrigin, sphereCenterToRayOrigin) - (sphere.w * sphere.w),
                                    t);
  if(result){
    if(t.x > t.y){
      t = t.yx;
    }
    if(t.x < 0.0){
      t.x = t.y;
      if(t.x < 0.0){
        result = false;
      }
    }
    times = t;
  }
  return result;
}

float getWaves(vec2 position, int iterations){
  vec2 frequencyTimeMultiplier = vec2(1.0, 2.0);
  float weight = 1.0;
  vec2 result = vec2(0.0);
  float time = pushConstants.time;
  float r = 0.0;
  for(int i = 0; i < iterations; i++){
    vec2 p = sin(vec2(r) + vec2(0.0, 1.5707963267948966));
    vec2 sinCosX = sin((vec2(dot(p, position) * frequencyTimeMultiplier.x) + (time * frequencyTimeMultiplier.y)) + vec2(0.0, 1.5707963267948966));
    vec2 res = exp(sinCosX.x - 1.0) * vec2(1.0, -sinCosX.y);
    position += p * res.y * weight * 0.38;
    result += vec2(res.x, 1.0) * weight;
    weight = mix(weight, 0.0, 0.2);
    frequencyTimeMultiplier *= vec2(1.18, 1.07);
    r += 1232.399963;
  }
  return result.x / result.y;
}

float getWaterRippleHeight(vec2 uv){
  // Samples the current water ripple ping-pong image (red channel = ripple height
  // in world-space units). Returns 0.0 when the ripple subsystem is disabled
  // (waterRippleMapResolution == 0) so callers can unconditionally add this value.
  // Only available when planet_data.glsl is included by the caller; otherwise the
  // ripple contribution is silently zero (e.g. in prepass shaders that do not bind
  // the planet data SSBO).
#ifdef PLANET_DATA_GLSL
  if(planetData.waterRippleMapResolution == 0u){
    return 0.0;
  }
  uint rippleTextureIndex = PLANET_TEXTURE_WATERRIPPLEMAP_PING + (planetData.waterRippleReadIndex & 1u);
  return texture(uPlanetTextures[rippleTextureIndex], uv).x;
#else
  return 0.0;
#endif
}

float getWaterRippleHeight(vec3 n){
#ifdef PLANET_DATA_GLSL
  if(planetData.waterRippleMapResolution == 0u){
    return 0.0;
  }
  uint rippleTextureIndex = PLANET_TEXTURE_WATERRIPPLEMAP_PING + (planetData.waterRippleReadIndex & 1u);
  vec2 uv = octPlanetUnsignedEncode(n) + (vec2(0.5) / vec2(textureSize(uPlanetTextures[rippleTextureIndex], 0).xy));
  return texture(uPlanetTextures[rippleTextureIndex], uv).x;
#else
  return 0.0;
#endif
}

// PCG-style 2D integer hash — returns a pseudo-random uint for a grid cell.
uint rainDropCellHash(int cx, int cy){
  uint h = uint((cx * 1664525) + (cy * 22695477) + 12345678);
  h ^= (h >> 16u);
  h *= 0x45d9f3bu;
  h ^= (h >> 16u);
  return h;
}

// Procedural rain splash ring-wave height contribution (Voronoi, UV-space).
// Returns 0 when rain is disabled (amplitude = 0 or no precipitation).
// Parameters packed in planetData.waterRainSplashParams as 8×float16:
//   .xy → cellSize, amplitude, ringFreq, envSharp
//   .zw → crownSharp, crownAmp, lifetime, waveSpeed
float getWaterRainSplashHeight(vec2 uv, float time){
#ifdef PLANET_DATA_GLSL
  const float oneOver65535 = 1.0 / 65535.0;

  // Early-out: skip all work if splash is disabled (amplitude = 0).
  vec2 cellAmp = unpackHalf2x16(planetData.waterRainSplashParams.x); // cellSize, amplitude
  float cellSize = cellAmp.x;
  float amplitude = cellAmp.y;
  if(abs(amplitude) <= 1e-6){
    return 0.0;
  }

  // Per-pixel weather wetness from precipitation × atmosphere maps (already 0..1).
  float precipitation = clamp(texture(uPlanetTextures[PLANET_TEXTURE_PRECIPITATIONMAP], uv).x, 0.0, 1.0);
  float atmosphere    = clamp(texture(uPlanetTextures[PLANET_TEXTURE_ATMOSPHEREMAP],    uv).x, 0.0, 1.0);
  float wetness = precipitation * atmosphere;
  if(wetness <= 0.0){
    return 0.0;
  }
  // Global spawn-density multiplier (0..1) from the rain splash JSON setting.
  float spawnGate = wetness * pushConstants.splashDensity;

  // Unpack remaining tuning parameters.
  vec2 freqSharp  = unpackHalf2x16(planetData.waterRainSplashParams.y); // ringFreq, envSharp
  vec2 crownParam = unpackHalf2x16(planetData.waterRainSplashParams.z); // crownSharp, crownAmp
  vec2 timeParam  = unpackHalf2x16(planetData.waterRainSplashParams.w); // lifetime, waveSpeed
  float ringFreq   = freqSharp.x;
  float envSharp   = freqSharp.y;
  float crownSharp = crownParam.x;
  float crownAmp   = crownParam.y;
  float lifetime   = max(timeParam.x, 1e-3);
  float waveSpeed  = timeParam.y;

  // Decompose UV into Voronoi cell coordinates.
  vec2 cellUV   = uv / cellSize;
  vec2 cellBase = floor(cellUV);
  vec2 cellFrac = fract(cellUV);

  float h = 0.0;

  // Accumulate contributions from the 3×3 neighbourhood of cells.
#ifdef WATER_COMPACT_STENCIL
  [[dont_unroll]]
#endif
  for(int dy = -1; dy <= 1; dy++){
#ifdef WATER_COMPACT_STENCIL
    [[dont_unroll]]
#endif
    for(int dx = -1; dx <= 1; dx++){

      // Hash 1: drop position within cell (jitter, 0..1 range).
      uint h1 = rainDropCellHash(int(cellBase.x) + dx, int(cellBase.y) + dy);
      vec2 dropPos = vec2(float(h1 & 0xffffu), float((h1 >> 16u) & 0xffffu)) * oneOver65535;

      // Hash 2: phase offset so drops don't all spawn simultaneously.
      uint h2 = h1 ^ 0xdeadbeafu;
      h2 ^= (h2 >> 13u);
      h2 *= 0xb5297a4du;
      h2 ^= (h2 >> 13u);
      float birthPhase = float(h2 & 0xffffu) * oneOver65535; // 0..1

      // Hash 3: spawn gate — skip this cell if its density roll exceeds the rain level.
      uint h3 = h2 ^ 0xc0ffee00u;
      h3 ^= (h3 >> 15u);
      h3 *= 0x1b873593u;
      h3 ^= (h3 >> 15u);
      if((float(h3 & 0xffffu) * oneOver65535) > spawnGate){
        continue;
      }

      // Age in [0, 1] cycling every lifetime seconds.
      float t0  = birthPhase * lifetime;
      float age  = fract((time - t0) / lifetime);
      float front = age * waveSpeed; // wavefront radius in UV-space

      // Distance from current pixel to drop centre.
      vec2 delta = (cellFrac - vec2(float(dx), float(dy))) - dropPos;
      float r    = length(delta);
      float dist = r - front; // signed: negative inside ring, positive outside

      // Concentric ring wave: sinusoid × Gaussian envelope × fade-in/out.
      float env  = exp(-(dist * envSharp) * (dist * envSharp));
      float fade = (1.0 - age) * smoothstep(0.0, 0.1, age);
      h += sin(dist * ringFreq) * env * fade;

      // Initial crown plume: radial Gaussian that decays in the first ~8 % of lifetime.
      h += exp(-r * crownSharp) * crownAmp * (1.0 - smoothstep(0.0, 0.08, age));
    }
  }

  return h * amplitude * wetness * pushConstants.rainIntensity;
#else
  return 0.0;
#endif
}

float getWaterRainSplashHeight(vec3 n, float time){
#ifdef PLANET_DATA_GLSL
  vec2 uv = octPlanetUnsignedEncode(n) + (vec2(0.5) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy));
  return getWaterRainSplashHeight(uv, time);
#else
  return 0.0;
#endif
}

// Finite-difference slope of the rain splash height field in UV space.
// Returns vec2(dH/dU, dH/dV) using a fine step (cellSize/16) to capture the
// high-frequency ring-wave detail that the coarse 1/4096 normal stencil misses.
vec2 getWaterRainSplashSlope(vec2 uv, float time){
#ifdef PLANET_DATA_GLSL
  vec2 cellAmp = unpackHalf2x16(planetData.waterRainSplashParams.x);
  if(abs(cellAmp.y) <= 1e-6){
    return vec2(0.0);
  }
  float eps = max(cellAmp.x * (1.0 / 16.0), 1e-5);
#ifdef WATER_COMPACT_STENCIL
  const vec2 offsets[4] = vec2[4](vec2(-1.0, 0.0), vec2(1.0, 0.0), vec2(0.0, -1.0), vec2(0.0, 1.0));
  vec4 heights;
  [[dont_unroll]] for(int i = 0; i < 4; i++){
    heights[i] = getWaterRainSplashHeight(wrapOctahedralCoordinates(uv + offsets[i] * eps), time);
  }
  return (heights.yw - heights.xz) * (0.5 / eps);
#else
  float hu0 = getWaterRainSplashHeight(wrapOctahedralCoordinates(uv - vec2(eps, 0.0)), time);
  float hu1 = getWaterRainSplashHeight(wrapOctahedralCoordinates(uv + vec2(eps, 0.0)), time);
  float hv0 = getWaterRainSplashHeight(wrapOctahedralCoordinates(uv - vec2(0.0, eps)), time);
  float hv1 = getWaterRainSplashHeight(wrapOctahedralCoordinates(uv + vec2(0.0, eps)), time);
  return vec2(hu1 - hu0, hv1 - hv0) * (0.5 / eps);
#endif
#else
  return vec2(0.0);
#endif
}

// The procedural part of the water height at a point with the water column h: GPU ripples and rain splashes,
// faded out on shallow water via the JSON depth thresholds
float getWaterProceduralHeight(vec2 uv, float h){
#if PLANET_WATER_DISABLE_PROCEDURAL_HEIGHT
  return 0.0; // DEBUG: no ripple / rain splash height additions
#else
#ifdef PLANET_DATA_GLSL
  vec2 splashDepthThresh = unpackHalf2x16(planetData.waterRainSplashParams2.y); // depthThresholdLow, depthThresholdHigh
  float splashFade = smoothstep(splashDepthThresh.x, max(splashDepthThresh.y, splashDepthThresh.x + 1e-6), h);
#else
  float splashFade = smoothstep(1e-4, 1e-3, h); // Fallback: fade out ripple/splash contribution on shallow water based on fixed depth thresholds when planet data is not available (e.g. in prepass shaders that don't bind the planet data SSBO)
#endif
  return (splashFade > 1e-5) ? ((getWaterRippleHeight(uv) + (getWaterRainSplashHeight(uv, pushConstants.time) * splashFade))) : 0.0;
#endif
}

float getWaterHeightData(vec2 uv){
#if PLANET_WATER_BILINEAR_WATERMAP
  float h = texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_WATERMAP], uv).x; // Linear, matching the terrain height reconstruction basis
#else
  float h = textureBicubicPlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_WATERMAP], uv).x; // Bicubic, for smoother water surface reconstruction
#endif
  return h + getWaterProceduralHeight(uv, h);
}

float getWaterHeightData(vec3 n){
  return getWaterHeightData(octPlanetUnsignedEncode(n) + (vec2(0.5) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy)));
}

float getTerrainRadius(vec2 uv){
#ifdef PLANET_WATER_INTERIOR_GLSL
  if(wiHasState()){
    ivec2 size = textureSize(uPlanetTextures[PLANET_TEXTURE_WATERMAP], 0).xy;
    ivec2 p = wrapOctahedralTexelCoordinates(ivec2(floor(uv * vec2(size))), size);
    float bottom = 0.0;
    if(wiOpenBottom(p, planetBottomRadius, bottom)){
      return bottom;
    }
  }
#endif
  return mix(
           planetBottomRadius,
           planetTopRadius,
           texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], uv).x  // Linear interpolation of the heightmap for to match the vertex-based rendering
         );
}

// Ring of the eight neighbours of a 3x3 stencil, in octahedral UV units before the step width is applied.
const vec2 waterLevelStencilOffsets[8] = vec2[8](
  vec2(-1.0, -1.0), vec2(0.0, -1.0), vec2(1.0, -1.0),
  vec2(-1.0,  0.0),                  vec2(1.0,  0.0),
  vec2(-1.0,  1.0), vec2(0.0,  1.0), vec2(1.0,  1.0)
);

// Levelled water column for the RENDERED surface.
//
// Still water is an equipotential surface, so the surface of a body of water should sit at a constant radius.
// The pipe solver's equilibrium on the distorted octahedral grid is not that constant radius though, which
// leaves standing bumps in the column that follow the terrain underneath. Widening the normal stencil hides
// them in the shading, but the geometry still carries them and a flat viewing angle shows them.
//
// So the rendered surface radius is averaged over a wide stencil and the column is rebuilt from it. This is the
// height domain twin of PLANET_WATER_FLAG_COARSE_SIM_NORMAL, and like that one it does not touch the simulation:
// the physics keeps reading the raw column through getWaterHeightData.
//
// Only wet neighbours contribute, otherwise a shoreline would drag the level down towards the dry land next to
// it and the water would visibly sink away from its own bank. The result is clamped against the terrain, so
// where the levelled surface would fall below the ground the column simply goes to zero and the existing shore
// handling takes over from there.
// The rendered surface radius of one texel of the water map, by the rule of PLANET_WATER_FLAG_NEIGHBOUR_LEVEL:
//
// - A wet texel, with more than 5 mm of water, shows its own level, ground plus column.
// - A dry texel beside water takes the mean level of its wet neighbours, but never more than its own ground, so that
//   where the level lies below the ground the surface goes into the ground.
// - A film thinner than 5 mm is not a body of water: the simulation step leaves such residue on the walls of spikes,
//   and counted as wet it would pull a triangle of the surface up the wall. Without wet neighbours it is drawn
//   where it is, and a dry texel without wet neighbours lies at its ground.
//
// The interpolation pass writes -1 for dry cells, so a column is never mistaken for water there. This inline version
// stands in until the first bake has run (planet_water_level_bake.comp), which also knows the flows.
float getWaterTexelSurfaceRadius(ivec2 texel, ivec2 size){
  texel = wrapOctahedralTexelCoordinates(texel, size);
  float column = texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERMAP], texel, 0).x;
  float ground = mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], texel, 0).x);
#ifdef PLANET_WATER_INTERIOR_GLSL
  // There is no shore interpolation across a wall while awaiting a bake.
  if(wiOpenBottom(texel, planetBottomRadius, ground)){
    return ground + max(column, 0.0);
  }
#endif
  if(column > 0.005){
    return ground + column;
  }
  float levelSum = 0.0;
  float levelCount = 0.0;
//#ifdef WATER_INTERIOR_VERTEX
#ifdef WATER_COMPACT_STENCIL
  [[dont_unroll]]
#endif
  for(int index = 0; index < 8; index++){
    ivec2 neighbour = wrapOctahedralTexelCoordinates(texel + ivec2(waterLevelStencilOffsets[index]), size);
    float neighbourColumn = texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERMAP], neighbour, 0).x;
    if(neighbourColumn > 0.005){
#ifdef PLANET_WATER_INTERIOR_GLSL
      float neighbourGround = 0.0;
      if(wiOpenBottom(neighbour, planetBottomRadius, neighbourGround)){
        continue;
      }
#endif
      levelSum += mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], neighbour, 0).x) + neighbourColumn;
      levelCount += 1.0;
    }
  }
  if(levelCount > 0.0){
    return min(ground, levelSum / levelCount);
  }
  return (column > 1e-7) ? (ground + column) : ground;
}

#ifdef PLANET_DATA_GLSL
// The drawing values of the drawn point at uv, which the vertex stages pass on to the fragment shader interpolated
// over the triangle: x = the visibility value (its own column where it has water, 4 mm for a dry point beside water,
// the most negative half float for a dry point without wet neighbours, see planet_water_level_bake.comp), y = the
// speed of its running water in metres per second. Taken from the bake, which knows both; until the first bake has
// run, dry points are hidden and no water counts as running. surfaceColumn is the drawn column at uv.
vec2 getWaterDrawData(vec2 uv, float surfaceColumn){
  const uint flags = PLANET_WATER_FLAG_NEIGHBOUR_LEVEL | PLANET_WATER_FLAG_BAKED_SURFACE_LEVEL;
  if((planetData.flagsResolutions.x & flags) == flags){
    return texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_WATERDRAWMAP], uv).xy;
  }
  return vec2((surfaceColumn > 1e-7) ? surfaceColumn : -65504.0, 0.0);
}

vec2 getWaterDrawData(vec3 sphereNormal, float surfaceColumn){
  return getWaterDrawData(octPlanetUnsignedEncode(sphereNormal) + (vec2(0.5) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy)), surfaceColumn);
}
#endif

// The place of the map point t for the normal of a drawn point: its ground plus its water, dry points at their ground.
// Clamped to the map, not wrapped, at its edges.
vec3 getWaterNormalStencilPoint(ivec2 t, ivec2 size){
  const ivec2 c = clamp(t, ivec2(0), size);
  const ivec2 texel = wrapOctahedralTexelCoordinates(c, size);
  //const float ground = mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], texel, 0).x);
  float ground = mix(planetBottomRadius, planetTopRadius, texelFetch(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], texel, 0).x);
#ifdef PLANET_WATER_INTERIOR_GLSL
  wiOpenBottom(texel, planetBottomRadius, ground);
#endif
  return octPlanetUnsignedDecode(vec2(c) / vec2(size)) * (ground + max(0.0, texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERMAP], texel, 0).x));
}

// The normal of the drawn point at the map point t, from the points stride texels to each side, so that a coarser
// level of detail takes it from its own coarser triangles. Ground plus water, not the levelled surface: beside the
// shore the normal follows the ground the water meets there.
vec3 getWaterPointNormal(ivec2 t, int stride){
  const ivec2 size = textureSize(uPlanetTextures[PLANET_TEXTURE_WATERMAP], 0).xy;
  vec3 normal = normalize(cross(getWaterNormalStencilPoint(t + ivec2(stride, 0), size) - getWaterNormalStencilPoint(t - ivec2(stride, 0), size),
                                getWaterNormalStencilPoint(t + ivec2(0, stride), size) - getWaterNormalStencilPoint(t - ivec2(0, stride), size)));
  return (dot(normal, octPlanetUnsignedDecode(vec2(t) / vec2(size))) < 0.0) ? -normal : normal;
}

vec3 getWaterPointNormal(vec2 uv, int stride){
  return getWaterPointNormal(ivec2(round(uv * vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_WATERMAP], 0).xy))), stride);
}

// The rendered water column at a point, by the rule of PLANET_WATER_FLAG_NEIGHBOUR_LEVEL: the surface radii of the
// four texels around the point, bilinearly, minus the ground there. Negative where the surface lies below the
// ground, which hides it there, as it should be beside a spike. Ripples and rain splashes come on top where there is
// water.
float getWaterNeighbourLevelColumn(vec2 uv, float terrainRadius){
#ifdef PLANET_DATA_GLSL
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_BAKED_SURFACE_LEVEL) != 0u){
    // The surface radii of the texels are baked (planet_water_level_bake.comp), from the simulated columns alone,
    // so one bilinear sample replaces the four texels below. The bake also knows the flows and draws a running
    // thin film where it is, which this inline path cannot; it only stands in until the first bake has run.
    float bakedColumn = texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_WATERLEVELMAP], uv).x - terrainRadius;
    if(bakedColumn > 0.0){
      bakedColumn += getWaterProceduralHeight(uv, bakedColumn);
    }
    return bakedColumn;
  }
#endif
  ivec2 size = textureSize(uPlanetTextures[PLANET_TEXTURE_WATERMAP], 0).xy;
  vec2 texelPosition = (uv * vec2(size)) - vec2(0.5);
  vec2 baseTexel = floor(texelPosition);
  vec2 fraction = texelPosition - baseTexel;
  ivec2 base = ivec2(baseTexel);
//#ifdef WATER_INTERIOR_VERTEX
#ifdef WATER_COMPACT_STENCIL
  // Each inline shore tap can search the sparse volume for all eight
  // neighbours. Keep one copy of the search inside the sampling loop.
  vec4 radii;
  [[dont_unroll]] for(int i = 0; i < 4; i++){
    radii[i] = getWaterTexelSurfaceRadius(base + ivec2(i & 1, i >> 1), size);
  }
  float surface = mix(mix(radii.x, radii.y, fraction.x), mix(radii.z, radii.w, fraction.x), fraction.y);
#else
  float surface = mix(mix(getWaterTexelSurfaceRadius(base, size), getWaterTexelSurfaceRadius(base + ivec2(1, 0), size), fraction.x),
                      mix(getWaterTexelSurfaceRadius(base + ivec2(0, 1), size), getWaterTexelSurfaceRadius(base + ivec2(1, 1), size), fraction.x),
                      fraction.y);
#endif
  float column = surface - terrainRadius;
  if(column > 0.0){
    column += getWaterProceduralHeight(uv, column);
  }
  return column;
}

float getWaterLevelledColumn(vec2 uv, float terrainRadius, float rawColumn){
#ifdef PLANET_DATA_GLSL
  // Both callers have already selected the neighbour-level path.
  //if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_NEIGHBOUR_LEVEL) != 0u){
  //  return getWaterNeighbourLevelColumn(uv, terrainRadius);
  //}
  vec4 detail3 = vec4(unpackHalf2x16(planetData.waterDetailParams2.z), unpackHalf2x16(planetData.waterDetailParams2.w));
  float levelAmount = clamp(unpackHalf2x16(planetData.waterDetailParams2.y).y, 0.0, 1.0);
  if((levelAmount <= 0.0) || (rawColumn <= 1e-7)){
    return rawColumn;
  }
  float levelStep = detail3.x;
  if(levelStep <= 0.0){
    return rawColumn;
  }
  float rawSurface = terrainRadius + rawColumn;
  float averagedSurface;
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_BAKED_SURFACE_LEVEL) != 0u){
    // One sample of the precomputed average instead of the stencil below. Not an approximation of it: the
    // stencil offsets are whole texels, Catmull-Rom weights depend only on the fractional part of the texel
    // coordinate, so summing and filtering commute and this reads back the very value the loop would form.
    // See planet_water_level_bake.comp for the derivation and for the two preconditions the Pascal side checks.
    averagedSurface = textureBicubicPlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_WATERLEVELMAP], uv).x;
  }else{
#ifdef PLANET_WATER_INTERIOR_GLSL
    if(wiStencilTouchesStoreys(uv, levelStep)){
      return rawColumn;
    }
#endif
    vec2 texelStep = vec2(levelStep) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy);
    float surfaceSum = rawSurface;
    float surfaceCount = 1.0;
//#ifdef WATER_INTERIOR_VERTEX
#ifdef WATER_COMPACT_STENCIL
    [[dont_unroll]]
#endif
    for(int index = 0; index < 8; index++){
      vec2 neighbourUV = wrapOctahedralCoordinates(uv + (waterLevelStencilOffsets[index] * texelStep));
      float neighbourColumn = getWaterHeightData(neighbourUV);
      if(neighbourColumn > 1e-7){
        surfaceSum += getTerrainRadius(neighbourUV) + neighbourColumn;
        surfaceCount += 1.0;
      }
    }
    averagedSurface = surfaceSum / surfaceCount;
  }
  float levelledSurface = mix(rawSurface, averagedSurface, levelAmount);
  return max(0.0, levelledSurface - terrainRadius);
#else
  return rawColumn;
#endif
}

vec2 getSphereHeightData(vec2 uv){
  float terrainRadius = getTerrainRadius(uv);
#ifdef PLANET_DATA_GLSL
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_NEIGHBOUR_LEVEL) != 0u){
    return vec2(terrainRadius, getWaterNeighbourLevelColumn(uv, terrainRadius));
  }
#endif
  return vec2(
    terrainRadius,
    getWaterLevelledColumn(uv, terrainRadius, getWaterHeightData(uv)) // Bicubic water height plus the ripple contribution, levelled for the rendered surface
  );
}

vec2 getSphereHeightData(vec3 n){
  return getSphereHeightData(octPlanetUnsignedEncode(n) + (vec2(0.5) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy)));
}

float getSphereHeight(vec3 n, int i){
  vec2 heightData = getSphereHeightData(n);
  return heightData.x + heightData.y;
}

float getSphereHeight(vec2 uv){
  vec2 heightData = getSphereHeightData(uv);
  return heightData.x + heightData.y;
}

float getSphereHeight(vec3 n){
  return getSphereHeight(n, 12);
}

float getSphereHeightEx(vec2 uv){
#ifdef PLANET_DATA_GLSL
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_NEIGHBOUR_LEVEL) != 0u){
    // Where the surface lies below the ground there is no surface, as for a dry cell otherwise
    float neighbourTerrainRadius = getTerrainRadius(uv);
    float neighbourColumn = getWaterNeighbourLevelColumn(uv, neighbourTerrainRadius);
    return (neighbourColumn > 1e-7) ? (neighbourTerrainRadius + neighbourColumn) : -1.0;
  }
#endif
  float h = getWaterHeightData(uv); // Bicubic water height + additive GPU ripple contribution
  if(h <= 1e-7){
    return -1.0; // The gate stays on the RAW column, so whether a cell counts as wet is unaffected by the levelling
  }
  float terrainRadius = getTerrainRadius(uv);
  return terrainRadius + getWaterLevelledColumn(uv, terrainRadius, h);
}

// A receiver always belongs to its own air interval. Sampling the column
// at the top of a roof would project its caustics through solid ground.
float waterReceiverSurface(vec3 position, vec3 sphereNormal, out bool volume){
  volume = false;
#ifdef PLANET_WATER_INTERIOR_GLSL
  WaterInteriorSample water = wiSample(position, planetBottomRadius);
  volume = (water.flags & wiVolume) != 0u;
  if(volume){
    return ((water.flags & wiSubmerged) != 0u) ? water.surface : -1.0;
  }
#endif
  return getSphereHeightEx(octPlanetUnsignedEncode(sphereNormal));
}

float mapHeight(vec3 p, float h){
  return length(planetCenter - p) - clamp(h, max(0.0, planetBottomRadius - 0.01), planetTopRadius);
}

float mapEx(vec3 p, int i){
#ifdef PLANET_WATER_INTERIOR_GLSL
  WaterInteriorSample water = wiSample(p - planetCenter, planetBottomRadius);
  if((water.flags & wiVolume) != 0u){
    if((water.index == wiNone) || (water.depth <= 0.0)){
      return 1.0;
    }
    float distanceToSurface = length(p - planetCenter) - water.surface;
    return ((water.flags & wiSubmerged) != 0u) ? min(-1e-6, distanceToSurface) : max(1e-6, distanceToSurface);
  }
#endif
  return length(planetCenter - p) - clamp(getSphereHeight(normalize(p - planetCenter), i), max(0.0, planetBottomRadius - 0.01), planetTopRadius);
}

float map(vec3 p){
  return mapEx(p, 12);
}

// Width of the coarse normal stencil. The per-planet water settings can override the compile-time
// default; a value of zero means "not configured" and keeps the default, so existing content is
// unaffected. Widening this past the default only makes sense once something else supplies the fine
// surface structure (the procedural detail normal), because the wider stencil averages that away too.
float getWaterCoarseSimNormalStep(){
#ifdef PLANET_DATA_GLSL
  float configuredStep = unpackHalf2x16(planetData.waterDetailParams.w).y;
  return (configuredStep > 0.0) ? configuredStep : PLANET_WATER_COARSE_SIM_NORMAL_STEP;
#else
  return PLANET_WATER_COARSE_SIM_NORMAL_STEP;
#endif
}

vec3 mapNormal(vec3 p){
  float eps = 1e-2; // 0.01 meters base epsilon for the normal calculation
#ifdef PLANET_DATA_GLSL
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_COARSE_SIM_NORMAL) != 0u){
    eps *= getWaterCoarseSimNormalStep(); // Wider stencil averages out the high-frequency simulation wobble
  }
#endif
  vec2 e = vec2(eps, 0.0);
  const int i = 37;
  return normalize(
    vec3(
      mapEx(p + e.xyy, i) - mapEx(p - e.xyy, i),
      mapEx(p + e.yxy, i) - mapEx(p - e.yxy, i),
      mapEx(p + e.yyx, i) - mapEx(p - e.yyx, i)
    )
  );
}

const int MAX_MARCHING_STEPS = 256;

const float PRECISION = 1e-2;

float INFINITY = uintBitsToFloat(0x7f800000u);

int countSteps = 0;

// Accelerated ray marching based on https://www.researchgate.net/publication/329152815_Accelerating_Sphere_Tracing
bool acceleratedRayMarching(vec3 rayOrigin, vec3 rayDirection, float startTime, float maxTime, float w, float q, out float hitTime){
  float previousR = 0.0;
  float currentR = 0.0;
  float nextR = INFINITY;
  float stepDistance = 0.0;
  float time = startTime;
#if 0
  vec2 closest = vec2(INFINITY, 0.0);
#endif
  float raySign = (map(rayOrigin) < 0.0) ? -1.0 : 1.0;
  for(int i = 0; (i < MAX_MARCHING_STEPS) && (nextR >= PRECISION) && (time < maxTime); i++){
    float currentSignedDistance = map(fma(rayDirection, vec3(time + stepDistance), rayOrigin)) * raySign;
#if 0
    if(closest.x > abs(currentSignedDistance)){
      closest = vec2(abs(currentSignedDistance), time);
    }
#endif
    nextR = currentSignedDistance;
    if(stepDistance > (currentR + nextR)){
      stepDistance = currentR;
      currentSignedDistance = map(fma(rayDirection, vec3(time + stepDistance), rayOrigin)) * raySign;
      nextR = currentSignedDistance;
    }
    time += stepDistance;
    previousR = currentR;
    currentR = nextR * q;
    stepDistance = currentR + ((w * currentR) * (((stepDistance - previousR) + currentR) / ((stepDistance + previousR) - currentR)));
    countSteps++;
  }
  bool hit = false;
  if((time <= maxTime) && (nextR < PRECISION)){
    hit = true;
    hitTime = min(time, maxTime);
#if 0
  }else if((closest.x < 1e-2) && (closest.y <= maxTime)){
    hit = true;
    hitTime = closest.y;
#endif
  }
  return hit;
}

bool standardRayMarching(vec3 rayOrigin, vec3 rayDirection, float startTime, float maxTime, out float hitTime){

  bool hit = false;

  float t = startTime;

  float timeStep = max(1.0, maxTime) / (float(MAX_MARCHING_STEPS) * 0.125);

  float closest = INFINITY;
  float closestT = 0.0;

  float secondClosest = INFINITY;
  float secondClosestT = 0.0;
  float previousDT = 0.0;

  float raySign = (map(rayOrigin) < 0.0) ? -1.0 : 1.0;

  for(int i = 0; (i < MAX_MARCHING_STEPS) && (t < maxTime); i++){

    vec3 rayPosition = fma(rayDirection, vec3(t), rayOrigin);

    float dt = map(rayPosition) * raySign;
    if(dt < closest){
      closest = dt;
      closestT = t;
    }

    if((secondClosest > dt) && (previousDT < dt)){
        secondClosest = dt;
        secondClosestT = t;
    }

    if(dt < PRECISION){
      hit = true;
      hitTime = t;
      break;
    }

    t += (clamp(abs(dt) * 0.1, 1e-6, timeStep) * ((dt < 0.0) ? -1.0 : 1.0));

    previousDT = dt;

    countSteps++;

  }

#if 0
  if((!hit) && (closest < 1e-2)){
    hit = true;
    hitTime = closestT;
  }
#endif

  return hit;

}

vec3 getRaySphereIntersections(vec4 sphere, vec3 rayOrigin, vec3 rayDirection){
#if 1
  vec3 sphereCenterToRayOrigin = rayOrigin - sphere.xyz;
  vec2 t;
  bool result = solveQuadraticRoots(dot(rayDirection, rayDirection),
                                    dot(rayDirection, sphereCenterToRayOrigin) * 2.0,
                                    dot(sphereCenterToRayOrigin, sphereCenterToRayOrigin) - (sphere.w * sphere.w),
                                    t);
  return result ? vec3(t, 10) : vec3(0.0);
#else
  vec3 p = rayOrigin - sphere.xyz;
  float b = 2.0 * dot(p, rayDirection);
  float discriminant = (b * b) - (4.0 * (dot(p, p) - (sphere.w * sphere.w)));
  return (discriminant >= 0.0) : vec3((vec2(-b) + (vec2(sqrt(discriminant)) * vec2(-1.0, 1.0))) * 0.5, 1.0) : vec3(0.0);
#endif
}

bool planetRayMarching(vec3 rayOrigin, vec3 rayDirection, float maxTime, out float hitTime){

  vec3 outer = getRaySphereIntersections(vec4(planetCenter, planetTopRadius), rayOrigin, rayDirection);

  if((outer.z > 0.0) && (outer.y >= 0.0)){

    vec3 inner = getRaySphereIntersections(vec4(planetCenter, planetBottomRadius), rayOrigin, rayDirection);

    float start = max(0.0, outer.x);
    float end = outer.y;

    if (inner.z > 0.0){
      if((inner.x < 0.0) && (inner.y > 0.0)){
        return false;
      } else if(inner.x > 0.0){
        end = inner.x;
      }
    }

    vec3 startPoint = rayOrigin + (rayDirection * start) - planetCenter;
    vec3 offset = rayDirection * (end - start);

    const int maxSteps = 1024;

    const float rayMarchStride = 1e-3;

    float stride = rayMarchStride * (planetTopRadius * 2.0) / (end - start);

    for(int t = 0; t < maxSteps; t++){

      if((float(t) * stride) > 1.0){
        break;
      }

      vec3 point = startPoint + (offset * float(t) * stride);

      float radius = length(point);
      vec3 unit = point / radius;

      float rayHeight = (radius - planetBottomRadius) / (planetTopRadius - planetBottomRadius);

      float height = clamp((getSphereHeight(unit) - planetBottomRadius) / (planetTopRadius - planetBottomRadius), 0.0, 1.0);

      if(height >= rayHeight){

        if(float(t) < 0.5){
          return (hitTime = start) < maxTime;
        }

        float lower = float(t - 1) * stride;
        float upper = float(t) * stride;
        float midpoint = (lower + upper) * 0.5;

        for(int i = 0; i < 8; i++){

          point = startPoint + (offset * midpoint);
          unit = point / (radius = length(point));
          rayHeight = (radius - planetBottomRadius) / (planetTopRadius - planetBottomRadius);
          height = clamp((getSphereHeight(unit) - planetBottomRadius) / (planetTopRadius - planetBottomRadius), 0.0, 1.0);

          if(height >= rayHeight){
            upper = midpoint;
          } else {
            lower = midpoint;
          }

          midpoint = (lower + upper) * 0.5;

        }

        return (hitTime = (start + (midpoint * (end - start)))) <= maxTime;

      }

    }

   if((inner.z > 0.0) && (inner.y >= 0.0)){
      return (hitTime = end) <= maxTime;
    }

  }

  return false;

}

// Compute Gerstner-style swell displacement height using global wind direction in sphere space.
// Spatial variation comes from dot(windDir, spherePos); scale in rad is freq * sphereRadius.
// windDir: planet-local swell direction (need not be pre-normalised);
// freq: wave number in rad/m; speed: animation speed (rad/s); steepness: wave-shape factor.
// Returns unnormalized height sum; caller multiplies by waveAmplitude.
float computeGerstnerDisplacement(vec3 spherePos, vec3 windDir, float freq, float speed, float steepness, float time){
  float wdLen = length(windDir);
  if(wdLen < 1e-3){ return 0.0; }
  vec3 wd = windDir / wdLen;
  vec3 sn = normalize(spherePos);
  vec3 wdBraw = cross(sn, wd);
  float wdBLen = length(wdBraw);
  if(wdBLen < 1e-3){ return 0.0; } // windDir collinear with sphere normal — no tangential variation
  vec3 wdB = wdBraw / wdBLen;
  float t = time * speed;
  float h  = sin(freq       * dot(wd,                               spherePos) - t);
  h +=       sin(freq * 0.7 * dot((0.866025 * wd) + (0.5     * wdB), spherePos) - t * 1.1) * 0.5;
  h +=       sin(freq * 1.3 * dot((0.707107 * wd) - (0.707107 * wdB), spherePos) - t * 0.8) * 0.35;
  h +=       sin(freq * 2.1 * dot((0.5      * wd) + (0.866025 * wdB), spherePos) - t * 1.3) * 0.2;
  return h * steepness;
}

// Compute UV-wave displacement height at a given oct-UV coordinate.
// Uses the same 4 wave trains as accumulateUVWaveNormal for normal/displacement consistency.
// Returns unnormalized height sum; caller multiplies by displacement amplitude.
// freq: uvWaveFrequency, speed: uvWaveSpeed, scale: uvWaveScale
float computeWaveDisplacement(vec2 uv, float time, float freq, float speed, float scale){
  vec2 scaledUV = wrapOctahedralCoordinates(uv * scale);
  float t = time * speed;
  float h  = sin(freq        * dot(vec2(1.0, 0.0),            scaledUV) - t);
  h +=       sin(freq * 0.73 * dot(vec2(0.0, 1.0),            scaledUV) - t * 1.1) * 0.6;
  h +=       sin(freq * 1.4  * dot(vec2(0.707107,  0.707107), scaledUV) - t * 0.8) * 0.35;
  h +=       sin(freq * 2.1  * dot(vec2(0.707107, -0.707107), scaledUV) - t * 1.3) * 0.2;
  return h;
}

#ifdef PLANET_DATA_GLSL

// waterGridWaveHeight and waterGridSurfaceRadius moved here from planet_water_grid.glsl, since the underwater pass
// and the water line through the lens need them as well.

// The height of the procedural waves (the wind swell and the small chop) at a point with the surface radius
// sphereHeight, faded in by the water column, which is the own column of a wet point and the mean column of the
// wet points beside it for a shore point.
float waterGridWaveHeight(const in vec3 sphereNormal, const in float sphereHeight, const in float column){
  float waveHeight = 0.0;
  vec4 dp0 = vec4(unpackHalf2x16(planetData.waterDisplaceParams.x), unpackHalf2x16(planetData.waterDisplaceParams.y));
  float displaceAmplitude = dp0.x;
  vec4 wvp0 = vec4(unpackHalf2x16(planetData.waterWaveParams.x), unpackHalf2x16(planetData.waterWaveParams.y));
  vec4 wvp1 = vec4(unpackHalf2x16(planetData.waterWaveParams.z), unpackHalf2x16(planetData.waterWaveParams.w));
  float gerstnerAmplitude = wvp0.w;
  if((displaceAmplitude > 0.0) || (gerstnerAmplitude > 0.0)){
    float displacementFactor = smoothstep(dp0.y, dp0.z, column) * dp0.w;
    if(displacementFactor > 0.0){
      if(displaceAmplitude > 0.0){
        vec4 uvwp0 = vec4(unpackHalf2x16(planetData.waterUVWaveParams.x), unpackHalf2x16(planetData.waterUVWaveParams.y));
        vec4 uvwp1 = vec4(unpackHalf2x16(planetData.waterUVWaveParams.z), unpackHalf2x16(planetData.waterUVWaveParams.w));
        waveHeight += computeWaveDisplacement(octPlanetUnsignedEncode(sphereNormal), pushConstants.time, uvwp0.y, uvwp0.z, uvwp1.z) * displaceAmplitude * displacementFactor;
      }
      if(gerstnerAmplitude > 0.0){
        vec3 windDirection = wvp0.xyz;
        float windDirectionLength = length(windDirection);
        if(windDirectionLength > 1e-3){
          windDirection /= windDirectionLength;
        }
        waveHeight += computeGerstnerDisplacement(sphereNormal * sphereHeight, windDirection, wvp1.x, wvp1.z, wvp1.y, pushConstants.time) * gerstnerAmplitude * displacementFactor;
      }
    }
  }
  return waveHeight;
}

// The rendered surface radius in a direction: water level from the simulation plus the procedural waves, as the
// tessellation evaluation shader computes it. x = surface radius, y = water column (0 = dry).
vec2 waterGridSurfaceRadius(const in vec3 sphereNormal){

  vec2 sphereHeightData = getSphereHeightData(sphereNormal);

  float sphereHeight = dot(sphereHeightData, vec2(1.0));

#if !PLANET_WATER_DISABLE_PROCEDURAL_HEIGHT
  if(sphereHeightData.y > 1e-6){
    float waveHeight = waterGridWaveHeight(sphereNormal, sphereHeight, sphereHeightData.y);
    if(waveHeight != 0.0){
      sphereHeight = clamp(sphereHeight + waveHeight, planetData.bottomRadiusTopRadiusHeightMapScale.x * 0.5, planetData.bottomRadiusTopRadiusHeightMapScale.y);
    }
  }
#endif

  return vec2(sphereHeight, sphereHeightData.y);

}

// The camera's side of the rendered surface, waves included, so that the decision agrees with the surface which is
// actually drawn. The simulated level alone lies below a wave crest and above a trough, and with the camera in
// between, the surface was seen from below while the underwater look was left out, a bright bare bottom. Returns the
// signed distance of p above the rendered surface in metres, where there is water, and otherwise a value of the old
// test (map, which also knows the water volumes of the interior): -1 below, +1 above.
float waterSurfaceSignedDistance(const in vec3 p){
  vec3 sphereNormal = normalize(p - planetCenter);
  vec2 surface = waterGridSurfaceRadius(sphereNormal);
  if(surface.y > 1e-3){
    return length(p - planetCenter) - surface.x;
  }
  return (map(p) <= 0.0) ? -1.0 : 1.0;
}

// How close to the surface the camera may be for the lens to be partly under water: the near plane is a few
// centimetres away, so this only has to cover that, and it keeps the per pixel test off everywhere else.
#define WATER_LINE_CAMERA_BAND 0.5

#endif

#endif // PLANET_WATER_GLSL
