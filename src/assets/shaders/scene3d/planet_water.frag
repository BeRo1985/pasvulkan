#version 460 core

#pragma shader_stage(fragment)

#extension GL_EXT_multiview : enable
#extension GL_ARB_separate_shader_objects : enable
#extension GL_ARB_shading_language_420pack : enable
#extension GL_GOOGLE_include_directive : enable
#extension GL_EXT_nonuniform_qualifier : enable
#extension GL_EXT_control_flow_attributes : enable
#if defined(USEDEMOTE)
  #extension GL_EXT_demote_to_helper_invocation : enable
#endif
#ifdef WIREFRAME
  #extension GL_EXT_fragment_shader_barycentric : enable
  #define HAVE_PERVERTEX
#endif

#if defined(TESSELLATION)
layout(early_fragment_tests) in;
#endif
      
// MSAA_FAST = MSAA input but not MSAA output, so that the water isn't multisampled then.

#define LIGHTCLUSTERS
#define FRUSTUMCLUSTERGRID

#define LIGHTS 
#define SHADOWS

#include "bufferreference_definitions.glsl"

layout(constant_id = 47) const bool CAVE_WATER = false;

#if defined(TESSELLATION)
layout(location = 0) in InBlock {
  vec3 localPosition;
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  vec3 cameraRelativePosition;
//vec4 jitter;
  float mapValue;
  float waterOverSurface;
  float drawnColumn; // see getWaterDrawData in planet_water.glsl
  float runSpeed; // likewise
  vec3 pointNormal; // see getWaterPointNormal in planet_water.glsl, in planet space
  float underWater;
  flat uint meshletID;
} inBlock;
#elif defined(UNDERWATER) || defined(WATER_CAUSTICS)
layout(location = 0) in InBlock {
  vec2 texCoord;
  float underWater;
} inBlock;
#else
layout(location = 0) in vec2 inTexCoord;
#endif

layout(location = 0) out vec4 outFragColor;

#if defined(VELOCITY)
  layout(location = 1) out vec2 outVelocity;
#elif defined(REFLECTIVESHADOWMAPOUTPUT)
  layout(location = 1) out vec4 outFragNormalUsed; // xyz = normal, w = 1.0 if normal was used, 0.0 otherwise (by clearing the normal buffer to vec4(0.0))
#elif !(defined(UNDERWATER) || defined(WATER_CAUSTICS))
  // The fraction of the written radiance which is the water's own, so its reflection, its volume scattering
  // and its foam, as opposed to the background light which shines or refracts through the surface and which
  // already carries the atmosphere of its own, far longer path. The aerial perspective of the short path
  // from the camera to the water surface may only be applied to this fraction, otherwise the background part
  // would end up fogged twice. The underwater and the caustics variants deliberately do not write it: the
  // first one is background light throughout and the second one only adds on top of what already stands
  // there, so both leave the cleared zero of their pixels alone through a zero write mask on their side.
#ifdef MSAA
  // Multisampled configurations hand the water surface depth over in a second channel as well, because the
  // pass which applies the aerial perspective works on the resolved colour while the only depth buffer that
  // holds this surface is the multisampled one. Resolving along with the weight costs a channel; resolving
  // the depth separately would cost a pass.
  layout(location = 1) out vec2 outFragWaterOwnRadianceWeight;
#else
  layout(location = 1) out float outFragWaterOwnRadianceWeight;
#endif
#endif

#if !(defined(TESSELLATION) || defined(UNDERWATER) || defined(WATER_CAUSTICS))
#ifdef MSAA
#ifndef MSAA_FAST
layout(input_attachment_index = 0, set = 1, binding = 9) uniform subpassInputMS uOITImgDepth; // Ignored/Unused in the MSAA_FAST case 
#endif
#else
layout(input_attachment_index = 0, set = 1, binding = 9) uniform subpassInput uOITImgDepth;
#endif
#endif // !(defined(TESSELLATION) || defined(UNDERWATER) || defined(WATER_CAUSTICS))

#if defined(TESSELLATION)
#define inViewSpacePosition inBlock.viewSpacePosition
#define inWorldSpacePosition inBlock.worldSpacePosition
#define inCameraRelativePosition inBlock.cameraRelativePosition
#define inLocalPosition inBlock.localPosition
#else
vec3 viewSpacePosition;
vec3 worldSpacePosition;
vec3 cameraRelativePosition;
vec3 localPosition;

#define inViewSpacePosition viewSpacePosition
#define inWorldSpacePosition worldSpacePosition
#define inCameraRelativePosition cameraRelativePosition
#define inLocalPosition localPosition
#endif

// Global descriptor set

#define PLANETS
#ifdef RAYTRACING
  #define USE_MATERIAL_BUFFER_REFERENCE // needed for raytracing
#endif
#include "globaldescriptorset.glsl"
#undef PLANETS

// Pass descriptor set

#include "mesh_rendering_pass_descriptorset.glsl"
  
/*layout(set = 1, binding = 6, std430) readonly buffer ImageBasedSphericalHarmonicsMetaData {
  vec4 dominantLightDirection;
  vec4 dominantLightColor;
  vec4 ambientLightColor;
} imageBasedSphericalHarmonicsMetaData;*/

#ifdef FRUSTUMCLUSTERGRID
layout (set = 1, binding = 6, std140) readonly uniform FrustumClusterGridGlobals {
  uvec4 tileSizeZNearZFar; 
  vec4 viewRect;
  uvec4 countLightsViewIndexSizeOffsetedViewIndex;
  uvec4 clusterSize;
  vec4 scaleBiasMax;
} uFrustumClusterGridGlobals;

layout (set = 1, binding = 7, std430) readonly buffer FrustumClusterGridIndexList {
   uint frustumClusterGridIndexList[];
};

layout (set = 1, binding = 8, std430) readonly buffer FrustumClusterGridData {
  uvec4 frustumClusterGridData[]; // x = start light index, y = count lights, z = start decal index, w = count decals
};
#endif

// Per planet descriptor set

layout(set = 2, binding = 0) uniform sampler2D uPlanetTextures[]; // 0 = height map, 1 = normal map, 2 = tangent bitangent map
layout(set = 2, binding = 0) uniform sampler2DArray uPlanetArrayTextures[]; // 0 = height map, 1 = normal map, 2 = tangent bitangent map

// Per water render pass descriptor set

#if !(defined(TESSELLATION) || defined(UNDERWATER) || defined(WATER_CAUSTICS))
layout(set = 3, binding = 2) uniform sampler2DArray uTextureWaterAcceleration;
#endif

#define globalRaytracingFlags pushConstants.flags

#define PLANET_WATER
#include "planet_renderpass.glsl"

#include "global_illumination_globals.glsl"

#include "global_illumination_debug.glsl"

#define FRAGMENT_SHADER

#define WATER_FRAGMENT_SHADER

#define TRANSMISSION
#define TRANSMISSION_FORCED
#define VOLUMEATTENUTATION_FORCED

#include "math.glsl"

#ifdef RAYTRACING
  #include "raytracing.glsl"
#endif

#include "octahedral.glsl"
#include "octahedralmap.glsl"
#include "tangentspacebasis.glsl" 
#include "planet_noise.glsl"

float transmissionFactor = 1.0;
float volumeThickness = 0.005;
float volumeAttenuationDistance = 1.0 / 0.0; // +INF
vec3 volumeAttenuationColor = vec3(1.0); 
float volumeDispersion = 0.0;

float airIOR = 1.0;
float waterIOR = 1.3325;

#define IOR_TO_F0(ior) ((ior - 1.0) * (ior - 1.0)) / ((ior + 1.0) * (ior + 1.0))

float waterF0 = IOR_TO_F0(waterIOR) * IOR_TO_F0(waterIOR);

const vec3 inModelScale = vec3(1.0); 

float ior = waterIOR / airIOR;
 
int inViewIndex = int(gl_ViewIndex);

#define LIGHTING_GLOBALS
#include "lighting.glsl"
#undef LIGHTING_GLOBALS

#define UseEnvMap
#define UseEnvMapGGX
#undef UseEnvMapCharlie
#undef UseEnvMapLambertian

#include "roughness.glsl"

#include "meshlet.glsl"

vec3 imageLightBasedLightDirection = vec3(0.0, 1.0, 0.0);// imageBasedSphericalHarmonicsMetaData.dominantLightDirection.xyz;

vec3 viewDirection;

vec3 workNormal;
// Shared vertices on either side of a cave mouth have the same weight.
// It is zero on the ordinary grid, including all non-surface passes.
float waterCover = 0.0;
// Sky visibility is distinct from wave and depth interpolation.
float waterSkyCover = 0.0;
// Projected aperture for diffuse lighting, independent of the mirror ray.
float waterDiffuseSky = 1.0;

// The geometric normal of the water surface, which is the radial sphere normal of the planet, without any of
// the simulated, procedural or wave perturbations that workNormal carries. It is what tells the difference
// between the curvature of the sphere itself and the structure on its surface, so the horizon occlusion and
// the specular antialiasing kernel below can use it to stay out of each other's way.
vec3 workGeometricNormal;

uint viewIndex = pushConstants.viewBaseIndex + uint(gl_ViewIndex);
mat4 viewMatrix = uView.views[viewIndex].viewMatrix;
mat4 inverseViewMatrix = uView.views[viewIndex].inverseViewMatrix;
mat4 projectionMatrix = uView.views[viewIndex].projectionMatrix;
mat4 inverseProjectionMatrix = uView.views[viewIndex].inverseProjectionMatrix;

#if !(defined(TESSELLATION) || defined(UNDERWATER) || defined(WATER_CAUSTICS))
mat4 viewProjectionMatrix = projectionMatrix * viewMatrix;
mat4 inverseViewProjectionMatrix = inverseViewMatrix * inverseProjectionMatrix;

float linearizeDepth(float z){
#if 1
  vec2 v = (inverseProjectionMatrix * vec4(vec3(fma(inTexCoord, vec2(2.0), vec2(-1.0)), z), 1.0)).zw;
#else
  vec2 v = fma(inverseProjectionMatrix[2].zw, vec2(z), inverseProjectionMatrix[3].zw);
#endif
  return v.x / v.y;
}

float delinearizeDepth(float z){
#if 1
  vec2 v = (projectionMatrix * vec4(vec3(fma(inTexCoord, vec2(2.0), vec2(-1.0)), z), 1.0)).zw;
#else
  vec2 v = fma(projectionMatrix[2].zw, vec2(z), projectionMatrix[3].zw);
#endif
  return v.x / v.y;
}
#endif

#define NOTEXCOORDS
#define inFrameIndex pushConstants.frameIndex
#include "shadows.glsl"

#undef ENABLE_ANISOTROPIC
#define SCREEN_SPACE_REFLECTIONS
#include "pbr.glsl"

const vec3 planetCenter = vec3(0.0); // The planet is at the origin in planet space
float planetBottomRadius = planetData.bottomRadiusTopRadiusHeightMapScale.x;
float planetTopRadius = planetData.bottomRadiusTopRadiusHeightMapScale.y;

mat4 planetModelMatrix = planetData.modelMatrix;
mat4 planetInverseModelMatrix = inverse(planetModelMatrix);

#include "planet_textures.glsl"

#include "planet_water.glsl"

#ifdef WATER_CAUSTICS
#include "planet_caustics.glsl"
#endif

// DUGI probe field for ray-tracing-based global illumination, gated to RT GI modes — never
// CRH/VCT. Wired into the main water surface AND the underwater fullscreen pass (shore-foam ambient); WATER_CAUSTICS is
// excluded because that pass is purely additive refracted-sun light with no diffuse/ambient term for DUGI to feed. GI
// lives at the fixed dedicated set 4 (the water pipelines use sets 0..3), mirroring planet_renderpass.frag / planet_grass.frag.
#if defined(GLOBAL_ILLUMINATION_DUGI) && !defined(WATER_CAUSTICS)
  #define DUGI_DESCRIPTOR_SET 4
  #include "global_illumination_dugi_sampling.glsl"
  #define WATER_DUGI 1
#endif
#if defined(GLOBAL_ILLUMINATION_CASCADED_RADIANCE_HINTS) && !defined(WATER_CAUSTICS)
  // Cascaded radiance hints SH volume at the same dedicated set 4 (mirrors planet_renderpass.frag / planet_grass.frag); the
  // ambient diffuse and the reflection are sourced from it (the environment cubemap carries no scene radiance in this mode).
  #define GLOBAL_ILLUMINATION_VOLUME_UNIFORM_SET 4
  #define GLOBAL_ILLUMINATION_VOLUME_UNIFORM_BINDING 0
  layout(set = GLOBAL_ILLUMINATION_VOLUME_UNIFORM_SET, binding = 1) uniform sampler3D uTexGlobalIlluminationCascadedRadianceHintsSHVolumes[];
  #define GLOBAL_ILLUMINATION_VOLUME_MESH_FRAGMENT
  #include "global_illumination_cascaded_radiance_hints.glsl"
  #define WATER_CRH 1
#endif
#if defined(GLOBAL_ILLUMINATION_CASCADED_VOXEL_CONE_TRACING) && !defined(WATER_CAUSTICS)
  // Cascaded voxel cone tracing grid at the same dedicated set 4 (mirrors planet_renderpass.frag / planet_grass.frag); the
  // ambient diffuse and the reflection are cone-traced from it.
  layout(set = 4, binding = 0, std140) readonly uniform VoxelGridData {
    #include "voxelgriddata_uniforms.glsl"
  } voxelGridData;
  layout(set = 4, binding = 1) uniform sampler3D uVoxelGridOcclusion[];
  layout(set = 4, binding = 2) uniform sampler3D uVoxelGridRadiance[];
  #include "global_illumination_voxel_cone_tracing.glsl"
  #define WATER_CVCT 1
#endif

// Diffuse ambient irradiance for the water surface at a given world position, in getIBLDiffuse()'s "ready to multiply by
// albedo" convention. Under the DUGI build variant it comes from the probe field (replacing the environment IBL diffuse);
// otherwise it is the environment IBL diffuse (which ignores the position). The specular reflection path stays IBL either
// way (water reflections are wanted). An explicit world position is taken because the underwater fullscreen pass has no
// per-fragment surface position (the file-scope inWorldSpacePosition is only valid on the tessellated surface) — the
// underwater shore-foam caller reconstructs the world position from the depth buffer instead. viewDirection is file-scope.
#if defined(WATER_DUGI)
vec3 waterDiffuseAmbient(const in vec3 worldPosition, const in vec3 n, out float skyVisibility){
  return dugiSampleIrradiance(worldPosition, n, viewDirection, skyVisibility) * OneOverPI;
}
#elif defined(WATER_CRH)
vec3 waterDiffuseAmbient(const in vec3 worldPosition, const in vec3 n, out float skyVisibility){
  skyVisibility = 1.0;
  vec3 sphericalHarmonics[9];
  globalIlluminationVolumeLookUp(sphericalHarmonics, worldPosition, vec3(0.0), n);
  return max(vec3(0.0), globalIlluminationDecodeColor(globalIlluminationCompressedSphericalHarmonicsDecodeWithCosineLobe(n, sphericalHarmonics)));
}
#elif defined(WATER_CVCT)
vec3 waterDiffuseAmbient(const in vec3 worldPosition, const in vec3 n, out float skyVisibility){
  skyVisibility = 1.0;
  return cvctIndirectDiffuseLight(worldPosition, n).xyz * OneOverPI;
}
#else
vec3 waterDiffuseAmbient(const in vec3 worldPosition, const in vec3 n, out float skyVisibility){
  skyVisibility = 1.0;
  //return getIBLDiffuse(n);
  //return CAVE_WATER ? vec3(0.0) : getIBLDiffuse(n);
  //return CAVE_WATER ? vec3(0.0) : (getIBLDiffuse(n) * (1.0 - waterCover));
  //return CAVE_WATER ? vec3(0.0) : (getIBLDiffuse(n) * (1.0 - waterSkyCover));
  return CAVE_WATER ? vec3(0.0) : (getIBLDiffuse(n) * waterDiffuseSky);
}
#endif
vec3 waterDiffuseAmbient(const in vec3 worldPosition, const in vec3 n){
  float skyVisibility;
  return waterDiffuseAmbient(worldPosition, n, skyVisibility);
}

vec3 safeNormalize(vec3 v){
  return (length(v) > 0.0) ? normalize(v) : vec3(0.0);
}

// Accumulate a single Gerstner-style wave's normal gradient onto normalOffset.
// d3: 3D wave direction (unit vector in sphere tangent plane), k: wavenumber (rad/m),
// A: visual amplitude (normal-space, dimensionless), pos: planet-local position (meters).
// waveSpeed (global) controls the animation rate.
vec3 waveWindDir = vec3(1.0, 0.0, 0.0);
float waveAmplitude = 0.0;
float waveFrequency = 0.05;
float waveSteepness = 0.5;
float waveSpeed = 0.5;
float waveWhitecapFactor = 1.0;
float uvWaveFrequency    = 5.0; // spatial wave cycles per octahedral UV unit [0,1]
float uvWaveSpeed        = 0.3; // UV wave animation speed (UV units/s)
float uvWaveScale        = 10.0; // UV coordinate scale applied to octUV before wave phases (higher = finer ripples)
float waveDisplaceAmplitude          = 0.0; // per-vertex height displacement amplitude in meters (0=disabled)
float displaceHeightLowThreshold     = 0.0; // water depth below which displacement fades to 0
float displaceHeightHighThreshold    = 0.5; // water depth above which displacement is at full strength
float displaceHeightFactor           = 1.0; // overall multiplier on depth-based displacement fade
vec3  whitecapColor          = vec3(1.0);  // whitecap foam color (linear RGB)
float whitecapPatternScale   = 24.0;  // FBM breakup pattern scale
float whitecapSlopeThreshLow  = 0.05; // heightmap slope where whitecaps begin
float whitecapSlopeThreshHigh = 0.20; // heightmap slope where whitecaps are full
float whitecapBreakupLow     = 0.35;  // FBM breakup smoothstep low threshold
float whitecapBreakupHigh    = 0.75;  // FBM breakup smoothstep high threshold
float shoreFoamBreakupLow    = 0.35;  // shore foam FBM breakup smoothstep low threshold
float shoreFoamBreakupHigh   = 0.75;  // shore foam FBM breakup smoothstep high threshold
float shoreFoamPuddleMinHeight = 0.0005; // puddle suppression: foam fully off below this regional water height
float shoreFoamPuddleMaxHeight = 0.005;  // puddle suppression: foam fully on above this regional water height

// Fragment-local UV displacement wrapper using global uvWave* uniforms.
float computeWaveDisplacement(vec2 uv, float time){
  return computeWaveDisplacement(uv, time, uvWaveFrequency, uvWaveSpeed, uvWaveScale);
}

// Fragment-local Gerstner displacement wrapper using global wave* uniforms.
float computeGerstnerDisplacement(vec3 spherePos, float time){
  return computeGerstnerDisplacement(spherePos, waveWindDir, waveFrequency, waveSpeed, waveSteepness, time);
}

// Rain, detail and whitecaps all query the same unshifted centre.
// The drawn surface normal uses a separate half-texel shift.
vec2 waterDetailCentre = vec2(0.0);

// Adds rain splash normal perturbation on top of a precomputed water normal.
// Uses analytic finite-difference slope at fine UV step (cellSize/16) and applies as
// tangent-space perturbation. Masked by local water depth so dry areas stay flat.
vec3 applyWaterRainSplashNormal(vec3 n, vec3 baseNormal){
#ifdef PLANET_DATA_GLSL
  float strength = unpackHalf2x16(planetData.waterRainSplashParams2.x).x;
  if(strength <= 0.0){
    return baseNormal;
  }
  vec2 euv = octPlanetUnsignedEncode(n);
  //float waterDepth = getSphereHeightData(euv).y;
  float waterDepth = waterDetailCentre.y;
  vec2 splashDepthThresh = unpackHalf2x16(planetData.waterRainSplashParams2.y); // depthThresholdLow, depthThresholdHigh
  float fade = smoothstep(splashDepthThresh.x, max(splashDepthThresh.y, splashDepthThresh.x + 1e-6), waterDepth);
  if(fade <= 0.0){
    return baseNormal;
  }
  vec2 slope = getWaterRainSplashSlope(euv, pushConstants.time) * strength * fade;
  if(dot(slope, slope) <= 1e-12){
    return baseNormal;
  }
  // Build local sphere-tangent basis from neighbouring octahedral UV samples so it
  // follows the planet curvature instead of assuming flat-earth Y=up.
  vec2 duv = vec2(1.0) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy);
  vec3 pu = octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv + vec2(duv.x, 0.0))) -
            octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv - vec2(duv.x, 0.0)));
  vec3 pv = octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv + vec2(0.0, duv.y))) -
            octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv - vec2(0.0, duv.y)));
  vec3 tangent = normalize(pu - (n * dot(n, pu)));
  vec3 bitangent = normalize(pv - (n * dot(n, pv)) - (tangent * dot(tangent, pv)));
  return normalize(baseNormal - (tangent * slope.x) - (bitangent * slope.y));
#else
  return baseNormal;
#endif
}

// Procedural small-scale ripple height for the surface detail normal. Three gradient-noise octaves, each
// drifting in its own direction and at its own rate, so they interfere and the pattern reads as moving
// water instead of a static bumpy field. The domain is planet-local meters, which keeps it seam-free on
// the sphere and locked to the surface rather than to the screen.
float waterDetailHeight(vec3 p, float t){
  float h = planetGradientNoise(p + (vec3(1.00, 0.31, -0.57) * t));
  h += planetGradientNoise((p * 2.17) + (vec3(-0.63, 0.88, 0.24) * (t * 1.37))) * 0.5;
  h += planetGradientNoise((p * 4.63) + (vec3(0.29, -0.47, 0.84) * (t * 0.79))) * 0.25;
  return h;
}

// Slope of waterDetailHeight along the two given sphere-tangent directions, by forward differences in
// the noise domain. Deliberately NOT sampled through the height map stencil: that stencil is one texel
// wide at best and four with PLANET_WATER_FLAG_COARSE_SIM_NORMAL, far too coarse for this scale, so
// routing the detail through it would alias instead of ripple.
vec2 getWaterDetailSlope(vec3 position, vec3 tangent, vec3 bitangent, float scale, float t){
  const float eps = 0.1; // in noise-domain units, small against the unit period of planetGradientNoise
  vec3 p = position * scale;
  float h0 = waterDetailHeight(p, t);
  float hu = waterDetailHeight(p + (tangent * eps), t);
  float hv = waterDetailHeight(p + (bitangent * eps), t);
  return vec2(hu - h0, hv - h0) * (1.0 / eps);
}

#ifdef PLANET_DATA_GLSL
// The velocity of the water at a point in metres per second, along the two axes of the octahedral map, see
// planet_water_flow_downsample.comp. Zero where the flow image holds no number.
vec2 getWaterFlowVelocity(vec2 euv){
  vec2 velocity = textureLod(uPlanetTextures[PLANET_TEXTURE_WATERFLOWMAP], euv, 0.0).xy;
  // A NaN fails the comparison
  return all(lessThan(abs(velocity), vec2(1e3))) ? velocity : vec2(0.0);
}

// The sphere-tangent directions of the two axes of the octahedral map at the sphere direction n, from neighbouring
// map positions, so that they follow the planet curvature. The flow velocity is given along exactly these.
void getWaterMapTangents(vec3 n, vec2 euv, out vec3 tangent, out vec3 bitangent){
  vec2 duv = vec2(1.0) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy);
  vec3 pu = octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv + vec2(duv.x, 0.0))) -
            octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv - vec2(duv.x, 0.0)));
  vec3 pv = octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv + vec2(0.0, duv.y))) -
            octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv - vec2(0.0, duv.y)));
  tangent = normalize(pu - (n * dot(n, pu)));
  bitangent = normalize(pv - (n * dot(n, pv)) - (tangent * dot(tangent, pv)));
}

// A pattern carried along with the current. Carried by a plain offset of velocity times time it would smear further
// and further wherever the speed differs from place to place, so it is carried as two layers instead, each one
// travelling with the water for one period and then starting again where it began, the one fading in while the
// other fades out, half a period apart. Gives the phases of both layers and their weights, normalized so that the
// overlap of two layers does not look flatter than one.
void getWaterFlowLayers(float period, out float phase0, out float phase1, out float weight0, out float weight1){
  phase0 = fract(pushConstants.time / period);
  phase1 = fract(phase0 + 0.5);
  weight1 = abs((2.0 * phase0) - 1.0);
  weight0 = 1.0 - weight1;
  float normalization = inversesqrt(max((weight0 * weight0) + (weight1 * weight1), 1e-6));
  weight0 *= normalization;
  weight1 *= normalization;
}
#endif

// Adds the procedural ripple detail on top of an already computed water normal. Mirrors
// applyWaterRainSplashNormal: same sphere-tangent basis, same tangent-space perturbation, masked by the
// local water depth so shores and puddles stay calm, and additionally faded out with camera distance so
// the detail does not turn into shimmer where a pixel covers many ripples. On moving water the pattern travels
// with the current, and there it shows however thin the water is: a strong stream down a slope is only a
// millimetre thick.
vec3 applyWaterDetailNormal(vec3 n, vec3 baseNormal, vec3 position){
#ifdef PLANET_DATA_GLSL
  vec4 detail0 = vec4(unpackHalf2x16(planetData.waterDetailParams.x), unpackHalf2x16(planetData.waterDetailParams.y));
  vec4 detail1 = vec4(unpackHalf2x16(planetData.waterDetailParams.z), unpackHalf2x16(planetData.waterDetailParams.w));
  float strength = detail0.x;
  if(strength <= 0.0){
    return baseNormal;
  }
  float scale = max(detail0.y, 1e-6);
  float fadeStart = detail0.w;
  float fadeEnd = max(detail1.x, fadeStart + 1e-6);
  float distanceFade = 1.0 - smoothstep(fadeStart, fadeEnd, length(inCameraRelativePosition));
  if(distanceFade <= 0.0){
    return baseNormal;
  }
  vec2 euv = octPlanetUnsignedEncode(n);
  // Same sphere-tangent basis as applyWaterRainSplashNormal, so both perturbations live in one frame and follow
  // the planet curvature instead of assuming a flat world.
  vec3 tangent, bitangent;
  getWaterMapTangents(n, euv, tangent, bitangent);
  // Flow coupling. The flow velocity is given along the two axes of this very octahedral UV frame, so its two
  // components map straight onto the tangent and the bitangent, with no conversion.
  vec4 detail2 = vec4(unpackHalf2x16(planetData.waterDetailParams2.x), unpackHalf2x16(planetData.waterDetailParams2.y));
  vec4 detail3 = vec4(unpackHalf2x16(planetData.waterDetailParams2.z), unpackHalf2x16(planetData.waterDetailParams2.w));
  float flowFactor = detail2.x;
  float flowAdvection = detail2.y;
  float flowAmount = 0.0;
  vec3 flowVelocity = vec3(0.0);
  if((flowFactor > 0.0) || (flowAdvection > 0.0)){
    vec2 flow = getWaterFlowVelocity(euv);
    flowAmount = clamp(length(flow) / max(detail2.z, 1e-6), 0.0, 1.0);
    flowVelocity = ((tangent * flow.x) + (bitangent * flow.y)) * flowAdvection;
  }
  //float waterDepth = getSphereHeightData(euv).y;
  float waterDepth = waterDetailCentre.y;
  float depthFade = max(smoothstep(detail1.y, max(detail1.z, detail1.y + 1e-6), waterDepth), flowAmount);
  if(depthFade <= 0.0){
    return baseNormal;
  }
  // A still surface keeps the base strength, moving water gets more of it. With flowFactor at 1 the ripples are
  // purely flow driven, which leaves a settled lake as the smooth mirror it should be.
  float flowStrength = mix(1.0, flowAmount, clamp(flowFactor, 0.0, 1.0));
  float patternTime = pushConstants.time * detail0.z;
  vec2 slope;
  if(dot(flowVelocity, flowVelocity) > 1e-8){
    float period = max(detail3.w, 0.1);
    float phase0, phase1, weight0, weight1;
    getWaterFlowLayers(period, phase0, phase1, weight0, weight1);
    // The second layer sits elsewhere in the noise, so that the two do not show the same pattern twice
    slope = (getWaterDetailSlope(position - (flowVelocity * (phase0 * period)), tangent, bitangent, scale, patternTime) * weight0) +
            (getWaterDetailSlope(position - (flowVelocity * (phase1 * period)) + (vec3(0.43, 0.29, 0.61) / scale), tangent, bitangent, scale, patternTime) * weight1);
  }else{
    slope = getWaterDetailSlope(position, tangent, bitangent, scale, patternTime);
  }
  slope *= strength * flowStrength * distanceFade * depthFade;
  if(dot(slope, slope) <= 1e-12){
    return baseNormal;
  }
  return normalize(baseNormal - (tangent * slope.x) - (bitangent * slope.y));
#else
  return baseNormal;
#endif
}

vec3 getWaterNormal(vec3 position){

  vec3 n = normalize(position);
#ifdef PLANET_DATA_GLSL
  if((unpackHalf2x16(planetData.waterRainSplashParams2.x).x > 0.0) ||
     (unpackHalf2x16(planetData.waterDetailParams.x).x > 0.0) ||
     (waveWhitecapFactor > 0.0)){
    waterDetailCentre = getSphereHeightData(octPlanetUnsignedEncode(n));
  }
#else
  waterDetailCentre = getSphereHeightData(octPlanetUnsignedEncode(n));
#endif

#if 1
  // One texel of the water map, and the half texel by which the geometry samples it (getSphereHeightData(vec3)), so
  // that the normal is taken from the same surface the geometry shows and not from one half a texel beside it
  const vec2 texelSize = vec2(1.0) / vec2(textureSize(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], 0).xy);
  float texScale = texelSize.x;
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_COARSE_SIM_NORMAL) != 0u){
    texScale *= getWaterCoarseSimNormalStep(); // Wider stencil averages out the high-frequency simulation wobble
  }

  vec3 normal;

  // With the surface from the level of the wet neighbours, the normal is that of the drawn points, interpolated over
  // the triangle (getWaterPointNormal): from ground plus water around each of them, so that beside the shore it
  // follows the ground the water meets. Not where the geometry is displaced by waves or a wider stencil is asked for,
  // which only the stencil below takes into account.
#if defined(TESSELLATION) && defined(PLANET_DATA_GLSL)
  const bool useDrawnPointNormal = ((planetData.flagsResolutions.x & (PLANET_WATER_FLAG_NEIGHBOUR_LEVEL | PLANET_WATER_FLAG_COARSE_SIM_NORMAL)) == PLANET_WATER_FLAG_NEIGHBOUR_LEVEL) &&
                                   (waveDisplaceAmplitude <= 0.0) &&
                                   (waveAmplitude <= 0.0);
#else
  const bool useDrawnPointNormal = false;
#endif

  if(useDrawnPointNormal){

#if defined(TESSELLATION) && defined(PLANET_DATA_GLSL)
    normal = safeNormalize(inBlock.pointNormal);
#endif

  }else{

    // Calculate the normal as the average of the normals of some temporary virtual triangles
    
    // a(-1, -1) b( 0, -1) c( 1, -1)
    // d(-1,  0) e( 0,  0) f( 1,  0)
    // g(-1,  1) h( 0,  1) i( 1,  1)

    vec2 euv = octPlanetUnsignedEncode(n) + (texelSize * 0.5);

    vec2 auv = wrapOctahedralCoordinates(euv + (vec2(-1.0, -1.0) * texScale)); // -1, -1
    vec2 buv = wrapOctahedralCoordinates(euv + (vec2(0.0, -1.0) * texScale)); //  0, -1
    vec2 cuv = wrapOctahedralCoordinates(euv + (vec2(1.0, -1.0) * texScale)); //  1, -1
    vec2 duv = wrapOctahedralCoordinates(euv + (vec2(-1.0, 0.0) * texScale)); // -1,  0
    vec2 fuv = wrapOctahedralCoordinates(euv + (vec2(1.0, 0.0) * texScale)); //  1,  0
    vec2 guv = wrapOctahedralCoordinates(euv + (vec2(-1.0, 1.0) * texScale)); // -1,  1
    vec2 huv = wrapOctahedralCoordinates(euv + (vec2(0.0, 1.0) * texScale)); //  0,  1
    vec2 iuv = wrapOctahedralCoordinates(euv + (vec2(1.0, 1.0) * texScale)); //  1,  1

#if 0
    float eh = getSphereHeight(euv);

    float ah = getSphereHeightEx(auv);
    float bh = getSphereHeightEx(buv);
    float ch = getSphereHeightEx(cuv);
    float dh = getSphereHeightEx(duv);
    float fh = getSphereHeightEx(fuv);
    float gh = getSphereHeightEx(guv);
    float hh = getSphereHeightEx(huv);
    float ih = getSphereHeightEx(iuv);
#else
    vec2 centre = getSphereHeightData(euv);
    float eh = centre.x + centre.y;
    // Keep the perimeter in row order, including both samples of the
    // middle row. getSphereHeightEx still tests each raw column.
    vec2 perimeterUV[8] = vec2[8](auv, buv, cuv, duv, fuv, guv, huv, iuv);
    float perimeter[8];
    [[dont_unroll]] for(int i = 0; i < 8; i++){
      perimeter[i] = getSphereHeightEx(perimeterUV[i]);
    }
    float ah = perimeter[0];
    float bh = perimeter[1];
    float ch = perimeter[2];
    float dh = perimeter[3];
    float fh = perimeter[4];
    float gh = perimeter[5];
    float hh = perimeter[6];
    float ih = perimeter[7];
#endif

    // Correct height samples for wave displacement so normals match displaced geometry.
    // Combines UV chop (computeWaveDisplacement) and Gerstner swell (computeGerstnerDisplacement).
    // Uses center water depth for smoothstep (approximation; avoids 8 extra texture reads).
    if((waveDisplaceAmplitude > 0.0) || (waveAmplitude > 0.0)){
      //float centerWaterDepth = getSphereHeightData(euv).y;
      float centerWaterDepth = centre.y;
      float displacementFactor = smoothstep(displaceHeightLowThreshold, displaceHeightHighThreshold, centerWaterDepth) * displaceHeightFactor;
      if(displacementFactor > 0.0){
        float disT = pushConstants.time;
        float uvAmpl = waveDisplaceAmplitude * displacementFactor;
        float gAmpl  = waveAmplitude         * displacementFactor;
        eh += computeWaveDisplacement(euv, disT) * uvAmpl + computeGerstnerDisplacement(n * eh, disT) * gAmpl;
        if(ah > 0.0){ ah += computeWaveDisplacement(auv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(auv) * ah, disT) * gAmpl; }
        if(bh > 0.0){ bh += computeWaveDisplacement(buv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(buv) * bh, disT) * gAmpl; }
        if(ch > 0.0){ ch += computeWaveDisplacement(cuv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(cuv) * ch, disT) * gAmpl; }
        if(dh > 0.0){ dh += computeWaveDisplacement(duv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(duv) * dh, disT) * gAmpl; }
        if(fh > 0.0){ fh += computeWaveDisplacement(fuv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(fuv) * fh, disT) * gAmpl; }
        if(gh > 0.0){ gh += computeWaveDisplacement(guv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(guv) * gh, disT) * gAmpl; }
        if(hh > 0.0){ hh += computeWaveDisplacement(huv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(huv) * hh, disT) * gAmpl; }
        if(ih > 0.0){ ih += computeWaveDisplacement(iuv, disT) * uvAmpl + computeGerstnerDisplacement(octPlanetUnsignedDecode(iuv) * ih, disT) * gAmpl; }
      }
    }

    vec3 a = octPlanetUnsignedDecode(auv) * ((ah > 0.0) ? ah : eh);
    vec3 b = octPlanetUnsignedDecode(buv) * ((bh > 0.0) ? bh : eh);
    vec3 c = octPlanetUnsignedDecode(cuv) * ((ch > 0.0) ? ch : eh);
    vec3 d = octPlanetUnsignedDecode(duv) * ((dh > 0.0) ? dh : eh);
    vec3 e = octPlanetUnsignedDecode(wrapOctahedralCoordinates(euv)) * eh; // the same shifted point the eight neighbours are placed around
    vec3 f = octPlanetUnsignedDecode(fuv) * ((fh > 0.0) ? fh : eh);
    vec3 g = octPlanetUnsignedDecode(guv) * ((gh > 0.0) ? gh : eh);
    vec3 h = octPlanetUnsignedDecode(huv) * ((hh > 0.0) ? hh : eh);
    vec3 i = octPlanetUnsignedDecode(iuv) * ((ih > 0.0) ? ih : eh);

    // Calculate the smoothed normal at point e as the average of the normals of the surrounding triangles in triangle fan order:
    normal = safeNormalize(
      safeNormalize(cross(a - e, b - e)) + // Triangle EAB
      safeNormalize(cross(b - e, c - e)) + // Triangle EBC          
      safeNormalize(cross(c - e, f - e)) + // Triangle EDA
      safeNormalize(cross(f - e, i - e)) + // Triangle EFI
      safeNormalize(cross(i - e, h - e)) + // Triangle EIH
      safeNormalize(cross(h - e, g - e)) + // Triangle EHG
      safeNormalize(cross(g - e, d - e)) + // Triangle EGD
      safeNormalize(cross(d - e, a - e))   // Triangle EDA
    );

  }

  {

    // Blend the simulated base normal toward the radial normal where the water is calm, so still water renders as
    // the smooth equipotential surface it physically is. The procedural detail (rain splash) is applied afterward,
    // and active water keeps its full simulated normal because its activity stays above the threshold.
    if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_CALM_SURFACE_NORMAL) != 0u){
      float activity = texture(uPlanetTextures[PLANET_TEXTURE_WATERACTIVITYMAP], octPlanetUnsignedEncode(n) + (texelSize * 0.5)).x;
      float calm = 1.0 - smoothstep(PLANET_WATER_CALM_ACTIVITY_LOW, PLANET_WATER_CALM_ACTIVITY_HIGH, activity);
      normal = safeNormalize(mix(normal, n, calm));
    }

  }

  return applyWaterDetailNormal(n, applyWaterRainSplashNormal(n, normal), position);
#else

  const vec2 uvOfs = vec2(1.0 / 4096.0, 0.0);

  vec2 uv = octPlanetUnsignedEncode(n);
  vec2 uv00 = wrapOctahedralCoordinates(uv - uvOfs.xy);
  vec2 uv01 = wrapOctahedralCoordinates(uv + uvOfs.xy);
  vec2 uv10 = wrapOctahedralCoordinates(uv - uvOfs.yx);
  vec2 uv11 = wrapOctahedralCoordinates(uv + uvOfs.yx);

  float h = getSphereHeight(uv); 
  float h00 = getSphereHeightEx(uv00);
  float h01 = getSphereHeightEx(uv01);
  float h10 = getSphereHeightEx(uv10);
  float h11 = getSphereHeightEx(uv11);

  vec3 p = n * h; 
  vec3 p00 = octPlanetUnsignedDecode(uv00) * ((h00 > 0.0) ? h00 : h);
  vec3 p01 = octPlanetUnsignedDecode(uv01) * ((h01 > 0.0) ? h01 : h);
  vec3 p10 = octPlanetUnsignedDecode(uv10) * ((h10 > 0.0) ? h10 : h);
  vec3 p11 = octPlanetUnsignedDecode(uv11) * ((h11 > 0.0) ? h11 : h);
  
  vec3 tangent = (distance(p00, p01) > 0.0)
                    ? normalize(p01 - p00) 
                    : ((distance(p10, p11) > 0.0) 
                        ? normalize(cross(normalize(p11 - p10), p)) 
                        : normalize(p - p00));

  vec3 bitangent = (distance(p10, p11) > 0.0) 
                      ? normalize(p11 - p10) 
                      : ((distance(p01, p00) > 0.0)
                          ? normalize(cross(normalize(p01 - p00), p)) 
                          : normalize(p - p10));

  return applyWaterDetailNormal(n, applyWaterRainSplashNormal(n, normalize(cross(tangent, bitangent))), position);
#endif
}

float fresnelGet(float costheta, float ior){
  float r0 = (1.0f - ior) / (1.0f + ior);
  r0 *= r0;
  float x = 1.0 - costheta;
  return r0 + ((1.0 - r0) * (x * x * x));
}

float fresnelDielectric(vec3 Incoming, vec3 Normal, float eta){
  // compute fresnel reflectance without explicitly computing the refracted direction 
  float c = abs(dot(Incoming, Normal));
  float g = ((eta * eta) - 1.0) + (c * c);
  float result;
  if(g > 0.0){
    g = sqrt(g);
    float A = (g - c) / (g + c);
    float B = ((c * (g + c)) - 1.0) / ((c * (g - c)) + 1.0);
    result = (0.5 * A * A) * (1.0 + (B * B));
  }else{
    result = 1.0;  /* TIR (no refracted component) */
  }
  return result;
}

float getFresnel(vec3 incident, vec3 normal, float iorIn, float iorOut){
  vec2 cosit = vec2(clamp(dot(incident, normal), -1.0, 1.0), 0.0);
  vec2 etait = (cosit.x > 0.0) ? vec2(iorIn, iorOut) : vec2(iorOut, iorIn);
  float sint = (etait.x / etait.y) * sqrt(max(0.0, 1.0 - (cosit.x * cosit.x)));
  if(sint >= 1.0){
    return 1.0;
  }else{
    cosit = vec2(abs(cosit.x), sqrt(max(0.0, 1.0 - (sint * sint))));
    return length(vec2((etait.y * cosit.x) - (etait.x * cosit.y), (etait.x * cosit.x) - (etait.y * cosit.y)) / vec2((etait.y * cosit.x) + (etait.x * cosit.y), (etait.x * cosit.x) + (etait.y * cosit.y))) * 0.5;
  }
}

float HenyeyGreenstein(float mu, float inG){
  return (1.0 - (inG * inG)) / (pow((1.0 + (inG * inG)) - (2.0 * inG * mu), 1.5) * 12.5663706144);
}

#define PROCESSLIGHT processLight 

vec3 waterBaseColor = pow(vec3(0.555555, 0.777777, 1.0), vec3(2.5));//vec3(0.5, 0.7, 0.9); // default; overridden from planetData.waterBaseColorIORsReflection in main()

vec3 waterDiffuseColor = vec3(0.0);
vec3 waterSpecularColor = vec3(0.0);

vec3 waterSubscattering = vec3(0.0);

// Downwelling irradiance reaching the water surface from direct (shadow-attenuated) lights.
// Accumulated in processLight and combined with IBL diffuse to modulate the deep-water
// scattering color so the volume stays dark at night / in shadow and bright at day.
vec3 waterDownwellingIrradiance = vec3(0.0);

// Scale applied to the direct downwelling irradiance in processLight, set in main() from
// PLANET_WATER_FLAG_NORMALIZED_DOWNWELLING: OneOverPI when the flag is set, 1.0 otherwise.
float waterDownwellingNormalization = 1.0;

// Perceptual roughness of the water surface, unpacked in main() from the per-planet water settings.
// 0.0 is the historical hard-wired value and renders the surface as a perfect mirror.
float waterSurfaceRoughness = 0.0;

// Metalness of the water surface, unpacked in main() from the per-planet water settings as well. 0.9 is the
// historical hard-wired value, which lets the metal branch of the image based lighting dominate, and since
// its F0 is the base color of 1.0 there, the environment radiance comes back almost undamped. 0.0 is the
// physically correct value for water, which routes the reflection through the dielectric branch and the
// Fresnel term of the configured index of refraction instead.
float waterSurfaceMetallic = 0.9;

vec3 waterColor; //vec3(0.090195, 0.115685, 0.12745);

float waterDepth;

// The fraction of the color written by doShade which is the water's own radiance, see the declaration of
// outFragWaterOwnRadianceWeight above. Carried as a global for the same reason as waterDepth is.
float waterOwnRadianceWeight = 0.0;

// True when there is no opaque geometry behind the water fragment at all, so that the depth buffer still
// holds its clear value there and the linearized distance to it is infinite. Set in main() for the paths
// which read that depth buffer directly; the ray marching path clamps its distance against the water shell
// itself and therefore never sees an infinite one.
bool noOpaqueBehindWater = false;

// Direct specular reflection of the lights on the surface, the bright sun spot that blooms. The water takes its
// lights through processLight instead of the shared doSingleLight path, and only for the scattering and the
// downwelling, so it had no highlight from the sun at all, only the sky reflection. Set in doShade before the
// lights are processed: the roughness of the surface there, and off under water.
float waterSpecularAlphaRoughness = 0.0;
bool waterSpecularActive = false;
vec3 waterSpecular = vec3(0.0);

void processLight(const in vec3 lightColor,
                  const in vec3 lightLit, 
                  const in vec3 lightDirection){

  float mu = dot(lightDirection, -viewDirection);

  waterSubscattering += HenyeyGreenstein(mu, 0.5) * waterColor * lightColor * lightLit * (1.0 - clamp(exp(-waterDepth * 0.01), 0.0, 1.0));  

  // Downwelling irradiance onto the water surface from above (shadow/visibility-aware via
  // lightLit from the caller, which carries the per-light lightAttenuation including shadows).
  // Above/below water sign flipping is already handled by the caller via workNormal.
  // waterDownwellingNormalization carries the Lambertian BRDF factor of pbr.glsl:220 when the
  // per-planet flag asks for it, so that this meets waterDiffuseAmbient in one convention instead
  // of outweighing it by PI. It is 1.0 by default, which is the historical behaviour.
  waterDownwellingIrradiance += lightColor * lightLit * max(0.0, dot(workNormal, lightDirection)) * waterDownwellingNormalization;

  if(waterSpecularActive){
    float NdotL = clamp(dot(workNormal, lightDirection), 0.0, 1.0);
    float NdotV = clamp(dot(workNormal, viewDirection), 1e-4, 1.0);
    if(NdotL > 0.0){
      vec3 halfVector = normalize(lightDirection + viewDirection);
      float NdotH = clamp(dot(workNormal, halfVector), 0.0, 1.0);
      float VdotH = clamp(dot(viewDirection, halfVector), 0.0, 1.0);
      // The lobe is capped: the sun is a disc and not a point, and an unbounded peak on a near mirror only makes
      // single pixels flicker
      float lobe = min(D_GGX(NdotH, waterSpecularAlphaRoughness) * V_GGX(NdotL, NdotV, waterSpecularAlphaRoughness), 256.0);
      waterSpecular += lightColor * lightLit * (F_Schlick(waterF0, 1.0, VdotH) * lobe * NdotL);
    }
  }

//waterSubscattering += HenyeyGreenstein(mu, 0.5) * waterColor * lightColor * max(0.0, waterDepth * 0.01);

} 

// --- Shore foam helpers ----------------------------------------------------
// Uses the shared gradient-noise FBM from planet_noise.glsl so the foam pattern
// stays stable on the sphere surface while avoiding axis-aligned grid artefacts
// of naive value-noise.

#define SHORE_FOAM_LEGACY_VALUE_NOISE

#ifdef SHORE_FOAM_LEGACY_VALUE_NOISE
// Small, self-contained 3D value-noise FBM sampled in local-planet space so
// the foam pattern stays stable on the sphere surface while being cheap.
float shoreFoamHash(vec3 p){
  return hash44ChaCha20(vec4(p, 0.0)).x;
}

float shoreFoamNoise(vec3 p){
  vec3 i = floor(p);
  vec3 f = fract(p);
  vec3 u = f * f * (3.0 - (2.0 * f));
  float n000 = shoreFoamHash(i + vec3(0.0, 0.0, 0.0));
  float n100 = shoreFoamHash(i + vec3(1.0, 0.0, 0.0));
  float n010 = shoreFoamHash(i + vec3(0.0, 1.0, 0.0));
  float n110 = shoreFoamHash(i + vec3(1.0, 1.0, 0.0));
  float n001 = shoreFoamHash(i + vec3(0.0, 0.0, 1.0));
  float n101 = shoreFoamHash(i + vec3(1.0, 0.0, 1.0));
  float n011 = shoreFoamHash(i + vec3(0.0, 1.0, 1.0));
  float n111 = shoreFoamHash(i + vec3(1.0, 1.0, 1.0));
  return mix(mix(mix(n000, n100, u.x), mix(n010, n110, u.x), u.y),
             mix(mix(n001, n101, u.x), mix(n011, n111, u.x), u.y),
             u.z);
}

float shoreFoamFBM(vec3 p){
  float f = 0.0;
  float a = 0.5;
  for(int i = 0; i < 4; i++){
    f += shoreFoamNoise(p) * a;
    p = (p * 2.03) + vec3(17.13, 23.71, 29.17);
    a *= 0.5;
  }
  return f;
}
#endif

// Shared shore-foam overlay. Returns aBaseColor unchanged for waterDepth values above the foam
// range or when the foam is disabled; otherwise blends the configured foam color on top, using
// aPlanetSpacePos as the pattern domain so the foam stays locked to the planet surface.
// Foam is suppressed in small isolated water bodies (puddles) by sampling the downsampled
// water minimap to check the regional average water height.
vec3 applyShoreFoam(vec3 aBaseColor, vec3 aPlanetSpacePos, float aShoreDepth){
  vec3 result = aBaseColor;
  vec4 waterShoreFoam0 = vec4(unpackHalf2x16(planetData.waterShoreFoam.x), unpackHalf2x16(planetData.waterShoreFoam.y));
  vec4 waterShoreFoam1 = vec4(unpackHalf2x16(planetData.waterShoreFoam.z), unpackHalf2x16(planetData.waterShoreFoam.w));
  if(waterShoreFoam1.w > 0.0){
    float shoreMask = 1.0 - smoothstep(waterShoreFoam1.x, waterShoreFoam0.w, aShoreDepth);
    if(shoreMask > 0.0){
      // Suppress foam in puddles: sample the downsampled water minimap to get regional average
      // water height. Puddles have near-zero regional depth everywhere, so shoreMask would
      // otherwise equal 1.0 across the whole puddle. Scale down to ~0 when the regional
      // water height is below the puddle threshold.
      vec2 miniMapUV = octPlanetUnsignedEncode(normalize(aPlanetSpacePos));
      float regionalWaterHeight = texture(uPlanetTextures[PLANET_TEXTURE_WATERMAP_MINIMAP], miniMapUV).r;
      float puddleFactor = smoothstep(shoreFoamPuddleMinHeight, shoreFoamPuddleMaxHeight, regionalWaterHeight);
#if defined(TESSELLATION)
      // The surface minimap cannot see a pool under a roof.
      //if(CAVE_WATER){
        //puddleFactor = smoothstep(shoreFoamPuddleMinHeight, shoreFoamPuddleMaxHeight, max(inBlock.drawnColumn, 0.0));
      //}
      if(waterCover > 0.0){
        float localFactor = smoothstep(shoreFoamPuddleMinHeight, shoreFoamPuddleMaxHeight, max(inBlock.drawnColumn, 0.0));
        puddleFactor = mix(puddleFactor, localFactor, waterCover);
      }
      if(inBlock.meshletID == 0x20000000u){
        puddleFactor = 1.0;
      }
#endif
      shoreMask *= puddleFactor;
    }
    if(shoreMask > 0.0){
      vec3 foamUV = aPlanetSpacePos * waterShoreFoam1.y;
      float foamPhase = pushConstants.time * waterShoreFoam1.z;
#ifdef SHORE_FOAM_LEGACY_VALUE_NOISE
      float foamA = shoreFoamFBM(foamUV + vec3(0.0, 0.0, foamPhase));
      float foamB = shoreFoamFBM((foamUV * 1.73) + vec3(foamPhase * 0.7, -foamPhase * 0.5, 0.0));
      float foamPattern = clamp((foamA * 1.4) - (foamB * 0.6) - 0.25, 0.0, 1.0);
#else
      // Domain-warp via a cheap low-frequency offset noise to break up any
      // residual lattice regularity, then sample two decorrelated FBMs and
      // combine them with a soft smoothstep for an organic foam shape.
      vec3 warp = vec3(planetGradientNoise(foamUV * 0.5 + vec3(foamPhase, 0.0, 0.0)),
                       planetGradientNoise(foamUV * 0.5 + vec3(0.0, foamPhase, 0.0)),
                       planetGradientNoise(foamUV * 0.5 + vec3(0.0, 0.0, foamPhase))) * 0.35;
      float foamA = planetNoiseFBM((foamUV + warp) + vec3(0.0, 0.0, foamPhase));
      float foamB = planetNoiseFBM(((foamUV * 1.73) + warp) + vec3(foamPhase * 0.7, -foamPhase * 0.5, 0.0));
      float foamPattern = smoothstep(shoreFoamBreakupLow, shoreFoamBreakupHigh, foamA - (foamB * 0.4));
#endif
      float foamAmount = clamp(shoreMask * foamPattern * waterShoreFoam1.w, 0.0, 1.0);
      // Modulate the (typically white) foam color by ambient IBL + shadow-attenuated direct
      // downwelling irradiance so foam darkens at night / in shadow instead of glowing white.
      vec3 foamIrradiance = waterDiffuseAmbient((planetModelMatrix * vec4(aPlanetSpacePos, 1.0)).xyz, workNormal) + waterDownwellingIrradiance;
      vec3 foamLit = waterShoreFoam0.xyz * foamIrradiance;
      result = mix(result, foamLit, foamAmount);
    }
  }
  return result;
}

// Whitecap (breaking wave crest) mask: combines Gerstner wave-crest phase
// detection with an FBM breakup to produce ragged, animated foam patches at
// wave crests. Returns 0 when amplitude*steepness is below threshold.
float computeWhitecapMask(vec3 position){
  float globalCoverage = max(0.0, waveWhitecapFactor);
  if(globalCoverage <= 0.0){
    return 0.0;
  }
  // Whitecap is driven purely by the gradient of the water simulation heightmap in
  // sphere-correct (round-planet) tangent space — no wave-phase re-computation.
  // High water surface slope (steep wave face) => whitecap.
  vec3 n = normalize(position);
  vec2 octUV = octPlanetUnsignedEncode(n);
  const vec2 uvOfs = vec2(1.0 / 4096.0, 0.0);
  vec2 uv00 = wrapOctahedralCoordinates(octUV - uvOfs.xy);
  vec2 uv01 = wrapOctahedralCoordinates(octUV + uvOfs.xy);
  vec2 uv10 = wrapOctahedralCoordinates(octUV - uvOfs.yx);
  vec2 uv11 = wrapOctahedralCoordinates(octUV + uvOfs.yx);
#if 0
  // Water simulation heights at neighbours (pure water height, no terrain offset needed for gradient).
  float wh00 = getWaterHeightData(uv00);
  float wh01 = getWaterHeightData(uv01);
  float wh10 = getWaterHeightData(uv10);
  float wh11 = getWaterHeightData(uv11);
  // Total surface heights for sphere-correct 3D distances (terrain + water).
  float h   = getSphereHeight(octUV);
  float h00 = getSphereHeightEx(uv00);
  float h01 = getSphereHeightEx(uv01);
  float h10 = getSphereHeightEx(uv10);
  float h11 = getSphereHeightEx(uv11);
#else
  // Preserve the separate raw gradient and levelled radii. The
  // neighbour rule for a dry sample is not the raw gradient rule.
  vec2 slopeUV[4] = vec2[4](uv00, uv01, uv10, uv11);
  vec4 rawHeights;
  vec4 radii;
  [[dont_unroll]] for(int i = 0; i < 4; i++){
    rawHeights[i] = getWaterHeightData(slopeUV[i]);
    radii[i] = getSphereHeightEx(slopeUV[i]);
  }
  float wh00 = rawHeights.x;
  float wh01 = rawHeights.y;
  float wh10 = rawHeights.z;
  float wh11 = rawHeights.w;
  float h = waterDetailCentre.x + waterDetailCentre.y;
  float h00 = radii.x;
  float h01 = radii.y;
  float h10 = radii.z;
  float h11 = radii.w;
#endif
  vec3 p    = n * h;
  vec3 p00  = octPlanetUnsignedDecode(uv00) * ((h00 > 0.0) ? h00 : h);
  vec3 p01  = octPlanetUnsignedDecode(uv01) * ((h01 > 0.0) ? h01 : h);
  vec3 p10  = octPlanetUnsignedDecode(uv10) * ((h10 > 0.0) ? h10 : h);
  vec3 p11  = octPlanetUnsignedDecode(uv11) * ((h11 > 0.0) ? h11 : h);
  // Sphere-correct 3D surface distances for gradient normalisation.
  float distU = max(1e-6, length(p01 - p00));
  float distV = max(1e-6, length(p11 - p10));
  // Water height gradient in heightmap tangent space (dimensionless, m/m).
  float gradU = (wh01 - wh00) / distU;
  float gradV = (wh11 - wh10) / distV;
  float gradMag = sqrt((gradU * gradU) + (gradV * gradV));
  // Threshold: scale steepness thresholds with wave amplitude so the whitecap
  // coverage adapts automatically when wave settings change.
  float slopeThreshLow  = whitecapSlopeThreshLow;
  float slopeThreshHigh = whitecapSlopeThreshHigh;
  float crest = smoothstep(slopeThreshLow, slopeThreshHigh, gradMag);
  // FBM breakup pattern: use own whitecap patternscale.
  vec3 foamUV    = position * whitecapPatternScale;
  float foamPhase = pushConstants.time * waveSpeed * 0.25;
  vec3 warp      = vec3(planetGradientNoise(foamUV * 0.5 + vec3(foamPhase,        0.0,          0.0        )),
                        planetGradientNoise(foamUV * 0.5 + vec3(0.0,              foamPhase,    0.0        )),
                        planetGradientNoise(foamUV * 0.5 + vec3(0.0,              0.0,          foamPhase  ))) * 0.35;
  float foamA    = planetNoiseFBM((foamUV + warp) + vec3(0.0, 0.0, foamPhase));
  float foamB    = planetNoiseFBM(((foamUV * 1.73) + warp) + vec3(foamPhase * 0.7, -foamPhase * 0.5, 0.0));
  float foamBreakup = smoothstep(whitecapBreakupLow, whitecapBreakupHigh, foamA - (foamB * 0.4));
  return clamp(globalCoverage * crest * foamBreakup, 0.0, 1.0);
}

// Apply whitecap foam to aBaseColor, lit by the same sky+sun irradiance as
// shore foam so whitecaps darken at night rather than glowing white.
// Guard uses waveWhitecapFactor (not waveAmplitude) so geometry displacement
// amplitude changes don't accidentally disable whitecaps.
vec3 applyWhitecaps(vec3 aBaseColor, vec3 aPlanetSpacePos){
  if(waveWhitecapFactor <= 0.0){
    return aBaseColor;
  }
  float mask = computeWhitecapMask(aPlanetSpacePos);
  if(mask <= 0.0){
    return aBaseColor;
  }
  vec3 foamIrradiance  = waterDiffuseAmbient((planetModelMatrix * vec4(aPlanetSpacePos, 1.0)).xyz, workNormal) + waterDownwellingIrradiance;
  vec3 foamLit         = whitecapColor * foamIrradiance;
  return mix(aBaseColor, foamLit, mask);
}

// Fast water turns white: from the low foam speed on a foam pattern travelling with the current comes in, and towards
// the high one and beyond it covers more and more of the water. Lit like the whitecaps. Only where the simulation
// computes the water, since the flow image fades out where it sleeps.
vec3 applyFlowFoam(vec3 aBaseColor, vec3 aPlanetSpacePos){
#ifdef PLANET_DATA_GLSL
  vec4 detail3 = vec4(unpackHalf2x16(planetData.waterDetailParams2.z), unpackHalf2x16(planetData.waterDetailParams2.w));
  float speedLow = detail3.y;
  float speedHigh = detail3.z;
  if(speedHigh <= 0.0){
    return aBaseColor;
  }
  vec3 n = normalize(aPlanetSpacePos);
  vec2 euv = octPlanetUnsignedEncode(n);
  vec2 flow = getWaterFlowVelocity(euv);
  float amount = smoothstep(speedLow, max(speedHigh, speedLow + 1e-3), length(flow));
  if(amount <= 0.0){
    return aBaseColor;
  }
  vec3 tangent, bitangent;
  getWaterMapTangents(n, euv, tangent, bitangent);
  vec3 velocity = (tangent * flow.x) + (bitangent * flow.y);
  float period = max(detail3.w, 0.1);
  float phase0, phase1, weight0, weight1;
  getWaterFlowLayers(period, phase0, phase1, weight0, weight1);
  // About 40 cm large flecks, in planet space so that they stay on the surface
  const float foamScale = 2.5;
  float foam0 = planetNoiseFBM((aPlanetSpacePos - (velocity * (phase0 * period))) * foamScale);
  float foam1 = planetNoiseFBM(((aPlanetSpacePos - (velocity * (phase1 * period))) * foamScale) + vec3(0.37, 0.71, 0.19));
  float pattern = clamp(((foam0 * weight0) + (foam1 * weight1)) / max(weight0 + weight1, 1e-6), 0.0, 1.0);
  // The faster, the more of the water the flecks cover, until it is white throughout (the pattern lies around 0.5)
  float mask = amount * smoothstep(0.6 - (0.6 * amount), 0.7 - (0.3 * amount), pattern);
  if(mask <= 0.0){
    return aBaseColor;
  }
  vec3 foamIrradiance = waterDiffuseAmbient((planetModelMatrix * vec4(aPlanetSpacePos, 1.0)).xyz, workNormal) + waterDownwellingIrradiance;
  return mix(aBaseColor, whitecapColor * foamIrradiance, mask);
#else
  return aBaseColor;
#endif
}

#if defined(TESSELLATION)
#include "planet_waterfall.glsl"
#endif

#if defined(TESSELLATION) && !defined(WATER_DUGI) && !defined(WATER_CRH) && !defined(WATER_CVCT)
// An environment map has no radiance for a wall that masks the sky.
// Search only the nearby opaque scene in the reflected direction.
// The first estimate is the distance to the opaque depth behind the
// water. Refine in view space and discard disocclusions and clear sky.
vec3 waterWallReflection(vec3 normal, float opaqueDepth, float surfaceDepth){
  vec3 direction = mat3(viewMatrix) * reflect(-viewDirection, normal);
  if(noOpaqueBehindWater || (opaqueDepth <= surfaceDepth) || (direction.z >= -0.02)){
    return vec3(0.0);
  }
  float nearT = 0.0;
  float farT = planetTopRadius;
  float t = (opaqueDepth - surfaceDepth) / -direction.z;
  vec2 uv = vec2(0.0);
  float error = farT;
  ivec2 size = textureSize(uPassTextures[2], 0).xy;
  [[dont_unroll]] for(int i = 0; i < 8; i++){
    if(!((t > 0.0) && (t < planetTopRadius))){
      return vec3(0.0);
    }
    vec3 point = inViewSpacePosition + direction * t;
    vec4 clip = projectionMatrix * vec4(point, 1.0);
    if(!(clip.w > 0.0)){
      return vec3(0.0);
    }
    uv = (clip.xy / clip.w) * 0.5 + 0.5;
    if(any(lessThanEqual(uv, vec2(0.0))) || any(greaterThanEqual(uv, vec2(1.0)))){
      return vec3(0.0);
    }
    float depth = texelFetch(uPassTextures[2], ivec3(ivec2(uv * vec2(size)), gl_ViewIndex), 0).x;
    if((projectionMatrix[2][3] < -1e-7) ? (depth <= 0.0) : (depth >= 1.0)){
      return vec3(0.0);
    }
    vec2 z = fma(inverseProjectionMatrix[2].zw, vec2(depth), inverseProjectionMatrix[3].zw);
    if(!(abs(z.y) > 0.0)){
      return vec3(0.0);
    }
    error = z.x / z.y - point.z;
    if(abs(error) < 0.005){
      break;
    }
    if(error > 0.0){
      farT = t;
    }else{
      nearT = t;
    }
    float estimate = t - error / -direction.z;
    t = ((estimate > nearT) && (estimate < farT)) ? estimate : 0.5 * (nearT + farT);
  }
  vec2 margin = min(uv, 1.0 - uv);
  float confidence = smoothstep(0.0, 0.05, min(margin.x, margin.y)) *
                     (1.0 - smoothstep(0.01, 0.05, abs(error)));
  return textureLod(uPassTextures[1], vec3(uv, gl_ViewIndex), 0.0).xyz * confidence;
}
#endif

// Screen space reflections: what is on screen around the water, the shore, plants, rocks and characters, is
// mirrored in it, instead of the sky alone. The water is drawn after all opaque geometry, so its color and depth
// are at hand as pass textures. A short ray march with growing steps and a few refining steps; where the ray
// leaves the screen, points back at the camera or finds nothing, the sky reflection stays. Strength from the water
// settings ("screenspacereflections", waterBaseColorIORsReflection.y high half), 0 = off. Returns the
// color and its confidence.
float waterScreenSpaceReflectionStrength = 0.0;

float waterSSRViewZ(const in vec2 uv){
  float rawDepth = textureLod(uPassTextures[2], vec3(uv, float(gl_ViewIndex)), 0.0).x;
  vec2 v = fma(inverseProjectionMatrix[2].zw, vec2(rawDepth), inverseProjectionMatrix[3].zw);
  return v.x / v.y; // view space z, negative in front of the camera, -infinity on the cleared background
}

vec4 waterScreenSpaceReflection(const in vec3 worldSpacePosition, const in vec3 worldSpaceNormal, const in vec3 worldSpaceViewDirection){
  const int countSteps = 20;
  const int countRefineSteps = 5;
  vec3 rayOrigin = (viewMatrix * vec4(worldSpacePosition, 1.0)).xyz;
  vec3 rayDirection = normalize((viewMatrix * vec4(reflect(-worldSpaceViewDirection, worldSpaceNormal), 0.0)).xyz);
  // Rays towards the camera would need what is behind it, which the screen does not hold
  float facing = 1.0 - smoothstep(-0.1, 0.4, rayDirection.z);
  if(facing <= 0.0){
    return vec4(0.0);
  }
  float stepLength = max(0.03, length(rayOrigin) * 0.015);
  float t = 0.0, previousT = 0.0;
  for(int stepIndex = 0; stepIndex < countSteps; stepIndex++){
    previousT = t;
    t += stepLength;
    stepLength *= 1.35;
    vec3 rayPosition = rayOrigin + (rayDirection * t);
    vec4 clipPosition = projectionMatrix * vec4(rayPosition, 1.0);
    if(clipPosition.w <= 1e-6){
      break;
    }
    vec2 uv = fma(clipPosition.xy / clipPosition.w, vec2(0.5), vec2(0.5));
    if(any(lessThan(uv, vec2(0.0))) || any(greaterThan(uv, vec2(1.0)))){
      break;
    }
    float behind = waterSSRViewZ(uv) - rayPosition.z; // > 0: the ray has passed behind what is drawn there
    if(behind > 0.0){
      if(behind > max(stepLength * 2.0, 0.25)){
        continue; // far behind a thin object, the ray goes on past it
      }
      // Refine between the last two steps
      float t0 = previousT, t1 = t;
      for(int refineIndex = 0; refineIndex < countRefineSteps; refineIndex++){
        float tm = (t0 + t1) * 0.5;
        vec3 p = rayOrigin + (rayDirection * tm);
        vec4 c = projectionMatrix * vec4(p, 1.0);
        vec2 u = fma(c.xy / c.w, vec2(0.5), vec2(0.5));
        if((waterSSRViewZ(u) - p.z) > 0.0){
          t1 = tm;
        }else{
          t0 = tm;
        }
      }
      vec3 hitPosition = rayOrigin + (rayDirection * t1);
      vec4 hitClip = projectionMatrix * vec4(hitPosition, 1.0);
      vec2 hitUV = clamp(fma(hitClip.xy / hitClip.w, vec2(0.5), vec2(0.5)), vec2(0.0), vec2(1.0));
      vec2 edge = min(hitUV, vec2(1.0) - hitUV);
      float confidence = facing * smoothstep(0.0, 0.08, min(edge.x, edge.y)) * (1.0 - (float(stepIndex) / float(countSteps)));
      return vec4(textureLod(uPassTextures[1], vec3(hitUV, float(gl_ViewIndex)), 0.0).xyz, confidence);
    }
  }
  return vec4(0.0);
}

vec4 doShade(float opaqueDepth, float surfaceDepth, bool underWater){

  waterDepth = opaqueDepth - surfaceDepth;
#if defined(TESSELLATION)
  // In the absence of an opaque hit, the column of this layer is still
  // finite. Do not absorb light through the rock below the pool.
  //if(CAVE_WATER){
    //float incidence = max(0.01, abs(dot(viewDirection, workGeometricNormal)));
    //waterDepth = clamp(waterDepth, 0.0, max(0.0, inBlock.drawnColumn) / incidence);
  //}
  if(waterCover > 0.0){
    float incidence = max(0.01, abs(dot(viewDirection, workGeometricNormal)));
    float layerDepth = clamp(waterDepth, 0.0, max(0.0, inBlock.drawnColumn) / incidence);
    waterDepth = (noOpaqueBehindWater || (waterCover == 1.0)) ? layerDepth : mix(waterDepth, layerDepth, waterCover);
  }
#endif

  vec4 albedo = vec4(1.0);  
  vec3 baseColor = vec3(1.0);
  // y is the perceptual roughness of the water surface. It used to be hard-wired to 0.0, which the
  // clamp below lifts to 1e-3, so the surface was a perfect mirror with no sun glitter at all.
  // z is the metalness, which used to be hard-wired to 0.9 and is configurable per planet now as well.
  vec4 occlusionRoughnessMetallic = vec4(1.0, waterSurfaceRoughness, waterSurfaceMetallic, 0.0);

  // The blade normal is rotated slightly to the left or right depending on the x texture coordinate for
  // to fake roundness of the blade without real more complex geometry
  vec3 normal = workNormal;
 
  float NdotV;
  normal = getViewClampedNormal(normal, viewDirection, NdotV);
  NdotV = clamp(NdotV, 0.0, 1.0);

  float occlusion = clamp(occlusionRoughnessMetallic.x, 0.0, 1.0);
    
  vec2 metallicRoughness = clamp(occlusionRoughnessMetallic.zy, vec2(0.0, 1e-3), vec2(1.0));

  float metallic = metallicRoughness.x;

  vec4 diffuseColorAlpha = vec4(max(vec3(0.0), albedo.xyz * (1.0 - metallicRoughness.x)), albedo.w);

  //vec3 F0Dielectric = mix(vec3(waterF0), albedo.xyz, metallicRoughness.x);
  vec3 F0Dielectric = vec3(0.04);

  vec3 F90 = vec3(1.0);
  vec3 F90Dielectric = vec3(1.0);

  float transparency = 0.0;

  float refractiveAngle = 0.0;

  float perceptualRoughness = metallicRoughness.y;

  float kernelRoughness;
  {
    const float SIGMA2 = 0.15915494, KAPPA = 0.18;
    // The specular antialiasing kernel widens the lobe where the normal varies quickly within one pixel, so
    // that sub-pixel structure does not alias into a sparkling mess. The curvature of the planet itself
    // varies the normal as well though, and it does so fastest exactly at the limb, where a pixel covers the
    // most of the sphere turning away. That is geometry, not sub-pixel structure, and widening the lobe for
    // it pulls in the average brightness of the whole environment instead of reflecting the sky which is
    // actually there, as a bright band along the limb. Measuring the detail against the geometric normal
    // leaves the antialiasing for real surface structure intact and takes the curvature back out of it.
    vec3 detailNormal = workNormal - workGeometricNormal;
    vec3 dx = dFdx(detailNormal), dy = dFdy(detailNormal);
    kernelRoughness = min(KAPPA, (2.0 * SIGMA2) * (dot(dx, dx) + dot(dy, dy)));
    perceptualRoughness = sqrt(clamp((perceptualRoughness * perceptualRoughness) + kernelRoughness, 0.0, 1.0));
  }

  float alphaRoughness = perceptualRoughness * perceptualRoughness;

  diffuseOcclusion = occlusion * ambientOcclusion;
  specularOcclusion = getSpecularOcclusion(clamp(dot(normal, viewDirection), 0.0, 1.0), diffuseOcclusion, alphaRoughness);

  // Horizon specular occlusion, which damps reflections whose direction points below the real surface, where
  // there is nothing to reflect. It has to be measured against the geometric normal: against the shading
  // normal the dot product is identical to NdotV, which getViewClampedNormal has already clamped to be
  // non-negative above, so the whole term collapsed to exactly one and did nothing at all.
  {
    vec3 reflectedVector = reflect(-viewDirection, normal);
    float horizon = min(1.0 + dot(reflectedVector, workGeometricNormal), 1.0);
    specularOcclusion *= horizon * horizon;
  }

  const vec3 sheenColor = vec3(0.0);
  const float sheenRoughness = 0.0;

  const vec3 clearcoatF0 = vec3(0.04);
  const vec3 clearcoatF90 = vec3(0.0);
  vec3 clearcoatNormal = normal;
  const float clearcoatFactor = 1.0;
  const float clearcoatRoughness = 1.0;

  float litIntensity = 1.0;

  const float specularWeight = 1.0;//0.255;

  const float iblWeight = 1.0;

  vec3 triangleNormal = normal;

#if 0

  float ior = underWater ? 0.66 : 1.33;
  float eta = max(ior, 1e-5);
  
  float fresnel = clamp(fresnelDielectric(-viewDirection, normal, eta), 0.0, 1.0);
  //float fresnel = pow(1.0 - max(dot(normal, -viewDirection), 0.0), 3.0) * 1.0;

  vec4 color = vec2(0.0, 1.0).xxxy; 		

  vec3 reflection = vec3(0.1); 		
  
  vec3 refraction = getIBLVolumeRefraction(normal.xyz, 
                                           viewDirection,
                                                 clamp(waterDepth * 0.1, 0.0, 0.25),//perceptualRoughness,
                                                 vec3(1.0), //diffuseColorAlpha.xyz, 
                                                 //vec3(0.04), //F0, 
                                                 //vec3(1.0), //F90,
                                                 inWorldSpacePosition,
/*                                          perceptualRoughness,
                                           diffuseColorAlpha.xyz, F0, F90,
                                           inWorldSpacePosition,*/
                                           ior, 
                                           volumeThickness, 
                                           volumeAttenuationColor, 
                                           volumeAttenuationDistance,
                                           volumeDispersion);      

  color.xyz = mix(refraction, reflection, fresnel) * waterBaseColor;  

  return color;

#else

  //diffuseOutput = vec3(0.0);

  //vec3(0.015625) * edgeFactor() * fma(clamp(dot(normal, vec3(0.0, 1.0, 0.0)), 0.0, 1.0), 1.0, 0.0), 1.0);
  vec4 color = vec4(0.0, 0.0, 0.0, 1.0);
  
  float fresnel = clamp(fresnelDielectric(-viewDirection, normal, underWater ? airIOR / waterIOR : waterIOR / airIOR), 0.0, 1.0);
  //float fresnel = pow(1.0 - max(dot(normal, viewDirection), 0.0), 3.0) * 1.0;

  //float fresnel = clamp(fresnelGet(max(0.0, dot(viewDirection, normal)), underWater ? airIOR / waterIOR : waterIOR / airIOR), 0.0, 1.0);
 /*float fresnel;
  {
    float ior = underWater ? airIOR / waterIOR : waterIOR / airIOR;
    float r0 = (1.0 - ior) / (1.0 + ior);
    float x = 1.0 - max(0.0, dot(viewDirection, normal));
    fresnel = mix(x * x * x, 1.0, r0 * r0);
  }*/
  //float fresnel = clamp(getFresnel(-viewDirection, normal, underWater ? airIOR : waterIOR, underWater ? waterIOR : airIOR), 0.0, 1.0);
  
/*if(underWater){
    
    vec3 r = textureLod(uPassTextures[1], vec3(inTexCoord, gl_ViewIndex), 1.0).xyz;
    color = vec4(r, 1.0);

  }else*/{

   /*vec4 hitPosition = vec4(viewDirection * hitTime, 1.0);
    hitPosition = inverseViewMatrix * hitPosition;
    hitPosition /= hitPosition.w;

    hitWaterDepth = underWater ? hitTime : distance(hitPosition.xyz, inWorldSpacePosition);

    waterDepth = getWaterHeightData(octPlanetUnsignedEncode(normalize(inWorldSpacePosition)));*/
    
    // The water column map is indexed by the planet space sphere direction, so the planet space position has
    // to be used here and not the world space one, which only agrees with it as long as the planet's model
    // matrix is the identity.
#if defined(TESSELLATION)
    //float waterHeight = CAVE_WATER ? max(0.0, inBlock.drawnColumn) : getWaterHeightData(octPlanetUnsignedEncode(normalize(inLocalPosition)));
    float layerHeight = max(0.0, inBlock.drawnColumn);
    float waterHeight = CAVE_WATER ? layerHeight : mix(getWaterHeightData(octPlanetUnsignedEncode(normalize(inLocalPosition))), layerHeight, waterCover);
#else
    float waterHeight = getWaterHeightData(octPlanetUnsignedEncode(normalize(inLocalPosition)));
#endif

// waterColor = pow(vec3(0.6862, 0.8823, 0.9411), vec3(2.2));//pow(waterBaseColor, vec3(mix(1.0, 2.0, clamp(waterDepth * 0.1, 0.0, 1.0))));
    waterColor = waterBaseColor;//pow(waterBaseColor, vec3(mix(1.0, 2.0, clamp(waterDepth * 0.1, 0.0, 1.0))));
    
#define LIGHTING_INITIALIZATION
#include "lighting.glsl"
#undef LIGHTING_INITIALIZATION

   const bool receiveShadows = true;

    waterSpecularAlphaRoughness = max(alphaRoughness, 1e-3);
    waterSpecularActive = !underWater;
    waterSpecular = vec3(0.0);

#define LIGHTING_IMPLEMENTATION
#include "lighting.glsl"
#undef LIGHTING_IMPLEMENTATION

    // GI / IBL / direct-light debug channel isolation (renderer-instance CycleGlobalIlluminationDebugMode -> Ctrl+Shift+F): the
    // selected channel index sits in the spare bits of the planet flags word. colorOutput holds only the analytic direct
    // lighting here. Water's indirect terms are approximate (its lighting is a reflection / refraction blend), but the channels
    // still isolate the ambient diffuse and the (probe-blended) specular reflection. 0 = off (normal shading).
    uint giDebugDisplay = (pushConstants.flags >> GI_DEBUG_DISPLAY_PLANETFLAGS_SHIFT) & GI_DEBUG_DISPLAY_VALUE_MASK;
    vec3 giDebugIndirectDiffuse = vec3(0.0);
    vec3 giDebugIndirectSpecular = vec3(0.0);
    vec3 giDebugProbeInfluence = vec3(0.0);
    vec3 giDebugDirectLight = colorOutput;

    vec3 iblDiffuse = waterDiffuseAmbient(inWorldSpacePosition, normal) * baseColor.xyz;
    //vec3 iblSpecularMetal = getIBLRadianceGGX(normal, viewDirection, perceptualRoughness);
    vec3 iblSpecularMetal = CAVE_WATER ? vec3(0.0) : getIBLRadianceGGX(normal, viewDirection, perceptualRoughness);
#if !defined(WATER_DUGI) && !defined(WATER_CRH) && !defined(WATER_CVCT)
    //iblSpecularMetal *= 1.0 - waterCover;
    iblSpecularMetal *= 1.0 - waterSkyCover;
#if defined(TESSELLATION)
    if((waterSkyCover > 0.0) && (inBlock.meshletID == 0x10000000u)){
      iblSpecularMetal += waterWallReflection(normal, opaqueDepth, surfaceDepth) * waterSkyCover;
    }
#endif
#endif
#if defined(WATER_DUGI) && !defined(GI_DUGI_GLOSSY_RESIDUAL)
    //if(CAVE_WATER){
      //iblSpecularMetal = waterDiffuseAmbient(inWorldSpacePosition, normalize(reflect(-viewDirection, normal)));
    //}
    //if(waterCover > 0.0){
    if(waterSkyCover > 0.0){
      vec3 localReflection = waterDiffuseAmbient(inWorldSpacePosition, normalize(reflect(-viewDirection, normal)));
      //iblSpecularMetal = mix(iblSpecularMetal, localReflection, waterCover);
      iblSpecularMetal = mix(iblSpecularMetal, localReflection, waterSkyCover);
    }
#endif
#if defined(WATER_CRH)
    // Cascaded radiance hints: roughness crossfade (matches mesh.frag / planet_renderpass) — sharp water keeps the environment
    // reflection (getIBLRadianceGGX above; water is near-mirror), rough / foamy water takes the low-frequency SH reflection.
    float giResidualIBLSpecularWeight = smoothstep(GI_GLOSSY_ROUGHNESS_HI, GI_GLOSSY_ROUGHNESS_LO, perceptualRoughness); // 1 = sharp (env), 0 = rough (SH)
    //if(CAVE_WATER){
      //giResidualIBLSpecularWeight = 0.0;
    //}
    //giResidualIBLSpecularWeight *= 1.0 - waterCover;
    giResidualIBLSpecularWeight *= 1.0 - waterSkyCover;
    iblSpecularMetal = mix(max(vec3(0.0), globalIlluminationGetSpecularColor(inWorldSpacePosition, viewDirection, normal, perceptualRoughness)), iblSpecularMetal, giResidualIBLSpecularWeight);
#endif
#if defined(WATER_CVCT)
    // Cascaded voxel cone tracing: the water reflection is cone-traced from the voxel grid along the reflection vector.
    iblSpecularMetal = cvctIndirectSpecularLight(inWorldSpacePosition, normal, viewDirection, cvctRoughnessToVoxelConeTracingApertureAngle(perceptualRoughness), 1e+24).xyz;
#endif
#if defined(WATER_DUGI) && defined(GI_DUGI_GLOSSY_RESIDUAL)
    // Probe-derived glossy, sky-visibility-gated (matches the DUGI mesh/oct model): where the sky is visible along the
    // reflection vector, open water reflects the environment sky (getIBLRadianceGGX above); where it is occluded (cave /
    // overhang), the local probe glossy reflection is used instead, so occluded water no longer reflects the sky. No roughness
    // gate — water is near-mirror and the env is its sharp reflection. Storage-agnostic via dugiSampleIrradiance (E(R)/pi).
    {
      float dugiSkyVisibilitySpecular;
      vec3 dugiReflectionVector = normalize(reflect(-viewDirection, normal));
      vec3 dugiGlossyRadiance = dugiSampleIrradiance(inWorldSpacePosition, dugiReflectionVector, viewDirection, dugiSkyVisibilitySpecular) * OneOverPI; // broad reflection + sky-visibility along R
#if defined(GI_DUGI_GLOSSY_RADIANCE)
      // Sharp prefiltered-radiance atlas for low roughness, fading to the broad source toward HI.
      vec3 dugiSharpGlossy = dugiSampleGlossyRadiance(inWorldSpacePosition, normal, dugiReflectionVector, viewDirection);
      dugiGlossyRadiance = mix(dugiSharpGlossy, dugiGlossyRadiance, smoothstep(GI_GLOSSY_ROUGHNESS_LO, GI_GLOSSY_ROUGHNESS_HI, perceptualRoughness));
#endif
      //iblSpecularMetal = mix(dugiGlossyRadiance, iblSpecularMetal, dugiSkyVisibilitySpecular);
      //iblSpecularMetal = CAVE_WATER ? dugiGlossyRadiance : mix(dugiGlossyRadiance, iblSpecularMetal, dugiSkyVisibilitySpecular);
      //iblSpecularMetal = mix(dugiGlossyRadiance, iblSpecularMetal, dugiSkyVisibilitySpecular * (1.0 - waterCover));
      iblSpecularMetal = mix(dugiGlossyRadiance, iblSpecularMetal, dugiSkyVisibilitySpecular * (1.0 - waterSkyCover));
    }
#endif
    // Screen space reflections in place of the sky where they find something, only where the surface reflects
    // enough to show it: looking steeply down, the water is seen into, not as a mirror
    if((waterScreenSpaceReflectionStrength > 0.0) && !underWater && (fresnel > 0.03)){
      vec4 ssr = waterScreenSpaceReflection(inWorldSpacePosition, normal, viewDirection);
      iblSpecularMetal = mix(iblSpecularMetal, ssr.xyz, clamp(ssr.w * waterScreenSpaceReflectionStrength, 0.0, 1.0) * smoothstep(0.03, 0.06, fresnel));
    }
    vec3 iblSpecularDielectric = iblSpecularMetal;
    vec3 iblMetalFresnel = getIBLGGXFresnel(normal, viewDirection, perceptualRoughness, baseColor.xyz, 1.0);
    vec3 iblMetalBRDF = iblMetalFresnel * iblSpecularMetal;
    vec3 iblDielectricFresnel = getIBLGGXFresnel(normal, viewDirection, perceptualRoughness, F0Dielectric, specularWeight);    
    vec3 iblDielectricBRDF = mix(iblDiffuse * diffuseOcclusion, iblSpecularDielectric * specularOcclusion, iblDielectricFresnel);
    vec3 iblResultColor = mix(iblDielectricBRDF, iblMetalBRDF * specularOcclusion, metallic); // Dielectric/metallic mix
    vec3 iblSpecular = iblResultColor;
    if(giDebugDisplay != 0u){
      // Combined indirect diffuse / specular for the debug channels (see mesh.frag). Water's diffuse ambient
      // (waterDiffuseAmbient) carries the GI-volume probe / sky irradiance, the specular reflection is the environment - so for
      // the brightness-weighted probe-influence heatmap the diffuse counts as probe and the specular as environment.
      vec3 iblDiffusePart = (iblDiffuse * diffuseOcclusion) * (vec3(1.0) - iblDielectricFresnel) * (1.0 - metallic);
      vec3 iblSpecularPart = iblResultColor - iblDiffusePart;
      giDebugIndirectDiffuse += iblDiffusePart;
      giDebugIndirectSpecular += iblSpecularPart;
      const vec3 giDebugLuminance = vec3(0.2126, 0.7152, 0.0722);
      float waterDiffuseLuminance = dot(iblDiffusePart, giDebugLuminance);
      float waterSpecularLuminance = dot(iblSpecularPart, giDebugLuminance);
      giDebugProbeInfluence += vec3(waterDiffuseLuminance, waterDiffuseLuminance + waterSpecularLuminance, 0.0); // diffuse = probe, specular = environment
    }

//    vec3 iblSpecular = getIBLRadianceGGX(normal, perceptualRoughness, F0Dielectric, specularWeight, viewDirection, litIntensity, imageLightBasedLightDirection) * iblWeight;

    vec3 transmissionOutput = vec3(0.0);

#if defined(TRANSMISSION)

    transmissionOutput = getIBLVolumeRefraction(normal.xyz, 
                                                 viewDirection,
                                                 clamp(waterDepth * 0.01, 0.0, 1.0), //perceptualRoughness,
                                                 vec3(1.0), //diffuseColorAlpha.xyz, 
                                                 //vec3(waterF0), //F0Dielectric, 
                                                 //vec3(1.0), //F90,
                                                 inWorldSpacePosition,
                                                 waterIOR, 
                                                 volumeThickness, 
                                                 volumeAttenuationColor, 
                                                 volumeAttenuationDistance,
                                                 volumeDispersion);        

#endif

    vec4 screenSpaceReflection = underWater 
                                   ? vec4(0.0) 
                                   : vec4(iblSpecular, 1.0); //getScreenSpaceReflection(worldSpacePosition, normal, -viewDirection, 0.0, vec4(iblSpecular, 1.0));

    vec3 reflection = mix(screenSpaceReflection.xyz, screenSpaceReflection.xyz * albedo.xyz, screenSpaceReflection.w) + colorOutput;
 
  // reflection = vec3(0.1);

#if defined(TRANSMISSION) 
    vec3 refraction = transmissionOutput;
#else
    vec3 refraction = vec3(0.0);
#endif

    // Beer-Lambert per-channel absorption attenuating refraction across the vertical water column,
    // with the deep-water scattering color as the asymptotic floor for fully-attenuated light.
    // The deep-water color represents multiple-scattered downwelling irradiance, so it is
    // modulated by the sum of IBL diffuse (sky) and per-light shadow-attenuated downwelling
    // irradiance (waterDownwellingIrradiance accumulated in processLight) so the volume stays
    // lighting-consistent (dark at night / in shadow, bright at day).
    // waterAbsorption.w (IOR-based fade amount) blends the Beer-Lambert result toward the PBR-correct
    // mix(refraction, waterF0, 1-exp(-depth)) IOR-based water volume appearance.
    vec4 waterAbsorption = vec4(unpackHalf2x16(planetData.waterAbsorptionDeepColor.x), unpackHalf2x16(planetData.waterAbsorptionDeepColor.y));
    vec4 waterDeepColor = vec4(unpackHalf2x16(planetData.waterAbsorptionDeepColor.z), unpackHalf2x16(planetData.waterAbsorptionDeepColor.w));
    vec3 waterDeepIrradiance = waterDiffuseAmbient(inWorldSpacePosition, underWater ? -normal : normal) + waterDownwellingIrradiance;
    vec3 waterDeepLit = waterDeepColor.xyz * waterDeepIrradiance;
    refraction = mix(mix(refraction, waterDeepLit, clamp(vec3(1.0) - exp(-waterDepth * waterAbsorption.xyz), vec3(0.0), vec3(1.0))),
                     mix(refraction, vec3(waterF0), clamp(1.0 - exp(-waterDepth * 1.0), 0.0, 1.0)),
                     clamp(waterAbsorption.w, 0.0, 1.0));

    // How much of the refraction above is the water's own light rather than the background's. The two mixes
    // fade the background transmission toward the deep water scattering color and toward the volume look of
    // the index of refraction, and both of those targets are light of the water itself, so their combined
    // weight is exactly the own share. The per channel Beer-Lambert weight is averaged down to one number,
    // because a single channel is all that the aerial perspective pass can be told.
    float refractionOwnShare = mix(dot(clamp(vec3(1.0) - exp(-waterDepth * waterAbsorption.xyz), vec3(0.0), vec3(1.0)), vec3(1.0 / 3.0)),
                                   clamp(1.0 - exp(-waterDepth * 1.0), 0.0, 1.0),
                                   clamp(waterAbsorption.w, 0.0, 1.0));

    //vec3 waterShade = mix(refraction * waterColor, reflection * waterColor, fresnel) + waterSubscattering;
    vec3 waterShade = mix(refraction * waterColor, reflection * waterColor, fresnel) + waterSubscattering + waterSpecular;
#if defined(TESSELLATION)
    if(inBlock.meshletID == 0x20000000u){
      return shadeWaterFall(waterShade, waterColor, waterDeepIrradiance);
    }
#endif

    // The same sum, but carrying only the own part: the reflection branch is own light throughout, of the
    // refraction branch only the share computed above is, and the subscattering is own by definition.
    //vec3 waterOwnShade = mix(refraction * waterColor * refractionOwnShare, reflection * waterColor, fresnel) + waterSubscattering;
    vec3 waterOwnShade = mix(refraction * waterColor * refractionOwnShare, reflection * waterColor, fresnel) + waterSubscattering + waterSpecular;
#if defined(TESSELLATION)
    // Shore foam overlay: fades in where the water becomes shallow and saturates near the
    // waterline. Pattern is a cheap 3D FBM sampled in planet-space (see applyShoreFoam).
    vec3 waterShadeBeforeFoam = waterShade;
    // All three in planet space, inBlock.localPosition, which is what the water maps are indexed by: the world space
    // position only agrees with it while the planet's model matrix is the identity, and the floating origin moves it.
    waterShade = applyShoreFoam(waterShade, inBlock.localPosition, waterDepth);
    if(!CAVE_WATER){
      // Whitecap foam on wave crests, driven by waveAmplitude*waveSteepness threshold.
      vec3 sheltered = waterShade;
      waterShade = applyWhitecaps(waterShade, inBlock.localPosition);
      // Foam on fast water, travelling with the current
      waterShade = applyFlowFoam(waterShade, inBlock.localPosition);
      waterShade = mix(waterShade, sheltered, waterCover);
    }
    // Foam is lit by sky and sun and is therefore own light as well. Rather than running both of the foam
    // patterns a second time on the own sum, which would mean evaluating their noise twice, whatever the
    // foam added is credited to the own side. That is exact where the foam only brightens, and slightly
    // under-credits it where it replaces darker water, which costs a little haze on foam and nothing else.
    waterOwnShade += max(waterShade - waterShadeBeforeFoam, vec3(0.0));
#endif

    // Thickness which decides how much of the water is painted over the background behind it. With opaque
    // geometry behind the fragment the distance to it is the longer path through the water at grazing angles,
    // hence the maximum of the two. Without any geometry behind it there is no such path at all, and the
    // infinite distance from the cleared depth buffer would pin this to one, which paints water over the
    // planet limb, where the water sphere reaches past the terrain silhouette because it is convex, although
    // the water column map says that there is no water there. The simulated column alone is the right
    // measure in that case.
    // Except where something stands in the water close behind the surface, well above the ground the column is
    // measured to: a floating lily pad over the deep pond lies under a film of water only, and covered by the
    // depth of the pond it vanished under opaque water. There the path to it decides. Along the shore both are
    // about the same and the maximum stays, which keeps the edge of the water as it was.
    //float waterGateThickness = noOpaqueBehindWater ? waterHeight : max(waterHeight, waterDepth);
    float waterGateThickness = noOpaqueBehindWater ? waterHeight : ((waterDepth < (waterHeight - 0.05)) ? waterDepth : max(waterHeight, waterDepth));
#if defined(TESSELLATION) && PLANET_WATER_OVER_SURFACE_GATE
    // Coarser second gate from the vertex stage, which already knows whether there is any water over the
    // ground at that sphere direction. Only applied where nothing stands behind the fragment, so that shore
    // lines over real ground keep their unchanged blend.
    if(noOpaqueBehindWater){
      waterGateThickness *= clamp(inBlock.waterOverSurface, 0.0, 1.0);
    }
#endif

    float waterGate = clamp(1.0 - exp(-waterGateThickness * 6.0), 0.0, 1.0);
#if defined(TESSELLATION) && defined(PLANET_DATA_GLSL)
    // The visibility value and the running speed of the drawn points (getWaterDrawData), interpolated over the
    // triangle, decide. Nothing is drawn where it says dry, and water thinner than 2 mm only where it runs at 0.4 m/s
    // or more; water that runs that fast stays visible however thin it is. On a steep slope a strong current is only
    // a millimetre thick, and hidden or drawn at a hundredth of its cover the water vanished at the rim of a crater
    // and came back at its foot. Taken from the drawn points and not from the column sampled here, whose filter
    // mixes the -1 of dry texels into the shore and tore holes into it.
    // Only the open terrain mesh includes dry shore vertices. The cave
    // mesh already excludes dry and filled intervals before emitting.
    //if((inBlock.drawnColumn <= 1e-5) || ((inBlock.drawnColumn < 0.002) && (inBlock.runSpeed < 0.4))){
    if(!CAVE_WATER && ((inBlock.drawnColumn <= 1e-5) || ((inBlock.drawnColumn < 0.002) && (inBlock.runSpeed < 0.4)))){
      discard;
    }
    waterGate = max(waterGate, 0.55 * smoothstep(0.4, 1.5, inBlock.runSpeed));
#endif

    color.xyz = mix(
      texelFetch(uPassTextures[1], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).xyz,
      waterShade,
      waterGate
      //clamp(1.0 - exp(-mix(waterHeight, waterDepth, max(0.0, dot(normal, viewDirection))) * 6.0), 0.0, 1.0)
    );

    // Everything that the blend above let through from the background is background light as well, so the
    // own share of the written color is the own part of the water shade, weighted by the same gate, over the
    // whole of what was written. Measured as luminance, since the aerial perspective pass can only be given
    // a single number and the haze does not care about the hue of what it is applied to.
    {
      const vec3 luminanceWeights = vec3(0.2125, 0.7154, 0.0721);
      float ownLuminance = dot(max(waterOwnShade * waterGate, vec3(0.0)), luminanceWeights);
      float totalLuminance = dot(max(color.xyz, vec3(0.0)), luminanceWeights);
      waterOwnRadianceWeight = clamp(ownLuminance / max(totalLuminance, 1e-6), 0.0, 1.0);
    }

    // GI debug cycle (Ctrl+Shift+F): replace the blended water colour with the single selected indirect / direct channel.
    if(giDebugDisplay != 0u){
      switch(giDebugDisplay){
        case GI_DEBUG_DISPLAY_DIRECT_LIGHT: {
          color.xyz = giDebugDirectLight;
          break;
        }
        case GI_DEBUG_DISPLAY_INDIRECT_DIFFUSE: {
          color.xyz = giDebugIndirectDiffuse;
          break;
        }
        case GI_DEBUG_DISPLAY_INDIRECT_SPECULAR: {
          color.xyz = giDebugIndirectSpecular;
          break;
        }
        case GI_DEBUG_DISPLAY_PROBE_INFLUENCE: {
          color.xyz = vec3(giDebugProbeInfluence.x / max(1e-6, giDebugProbeInfluence.y)); // brightness-weighted probe share (0 = env/sky, 1 = probe)
          break;
        }
        default: {
          break;
        }
      }
    }

  //  color.xyz = vec3(waterDepth * 0.01);
    
   //color.xyz = max(vec3(0.0), refraction);

//    color.xyz = texelFetch(uPassTextures[1], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).xyz;

//  color.xyz = mix(refraction, mix(refraction, reflection + diffuse + specularOutput, fresnel), clamp(hitTime * 0.1, 0.0, 1.0));

  }

  //color.xyz = reflection;

  //color.xyz = waterBaseColor * max(0.0, dot(normal, vec3(0.0, 0.0, 1.0)));

  return color;
#endif

}


// The water line through the lens: with the camera right at the surface (inBlock.underWater 0.5), each pixel asks
// on which side of the rendered surface its point on the near plane lies. Signed distance above the surface in metres.
float waterLensSurfaceDistance(const in vec2 uv){
  vec4 lensPoint = (inverseViewMatrix * inverseProjectionMatrix) * vec4(fma(uv, vec2(2.0), vec2(-1.0)), (projectionMatrix[2][3] < -1e-7) ? 1.0 : 0.0, 1.0);
  lensPoint /= lensPoint.w;
  return waterSurfaceSignedDistance((planetInverseModelMatrix * vec4(lensPoint.xyz, 1.0)).xyz);
}

void main(){
  {
    // Unpack configurable water IORs, base color and (re-)derive waterF0 from waterIOR so the
    // whole shader picks up the per-planet values configured via TpvScene3DPlanet.
    vec4 baseColor4 = vec4(unpackHalf2x16(planetData.waterBaseColorIORsReflection.x), unpackHalf2x16(planetData.waterBaseColorIORsReflection.y));
    vec4 iors4 = vec4(unpackHalf2x16(planetData.waterBaseColorIORsReflection.z), unpackHalf2x16(planetData.waterBaseColorIORsReflection.w));
    waterBaseColor = baseColor4.xyz;
    waterScreenSpaceReflectionStrength = max(baseColor4.w, 0.0);
    waterIOR = (iors4.x > 0.0) ? iors4.x : 1.3325;
    airIOR = (iors4.y > 0.0) ? iors4.y : 1.0;
    waterSurfaceRoughness = clamp(iors4.z, 0.0, 1.0);
    // The dielectric surface flag overrides the configured metalness with the physically correct zero, so the
    // two can be compared against each other without having to edit the value itself.
    waterSurfaceMetallic = ((planetData.flagsResolutions.x & PLANET_WATER_FLAG_DIELECTRIC_SURFACE) != 0u) ? 0.0 : clamp(iors4.w, 0.0, 1.0);
    float f0 = IOR_TO_F0(waterIOR);
    waterF0 = f0 * f0;
    ior = waterIOR / airIOR;
    waterDownwellingNormalization = ((planetData.flagsResolutions.x & PLANET_WATER_FLAG_NORMALIZED_DOWNWELLING) != 0u) ? OneOverPI : 1.0;
  }
  {
    // Unpack wave parameters for Gerstner swell displacement (tese/mesh + frag normal correction).
    // wp0: (windDirX, windDirY, windDirZ, waveAmplitude)
    // wp1: (waveFrequency, waveSteepness, waveSpeed, unused)
    vec4 wp0 = vec4(unpackHalf2x16(planetData.waterWaveParams.x), unpackHalf2x16(planetData.waterWaveParams.y));
    vec4 wp1 = vec4(unpackHalf2x16(planetData.waterWaveParams.z), unpackHalf2x16(planetData.waterWaveParams.w));
    float wdLen = length(wp0.xyz);
    waveWindDir = (wdLen > 1e-3) ? (wp0.xyz / wdLen) : vec3(1.0, 0.0, 0.0);
    waveAmplitude = wp0.w;
    waveFrequency = wp1.x;
    waveSteepness = wp1.y;
    waveSpeed = wp1.z;
    {
      // wp2: (unused, uvWaveFrequency, uvWaveSpeed, unused) — only freq/speed/scale used for UV chop
      // wp3: (unused, unused, uvWaveScale, unused)
      vec4 wp2 = vec4(unpackHalf2x16(planetData.waterUVWaveParams.x), unpackHalf2x16(planetData.waterUVWaveParams.y));
      vec4 wp3 = vec4(unpackHalf2x16(planetData.waterUVWaveParams.z), unpackHalf2x16(planetData.waterUVWaveParams.w));
      uvWaveFrequency = wp2.y;
      uvWaveSpeed = wp2.z;
      uvWaveScale = wp3.z;
      // dp0: (waveDisplaceAmplitude, displaceHeightLowThreshold, displaceHeightHighThreshold, displaceHeightFactor)
      vec4 dp0 = vec4(unpackHalf2x16(planetData.waterDisplaceParams.x), unpackHalf2x16(planetData.waterDisplaceParams.y));
      waveDisplaceAmplitude       = dp0.x;
      displaceHeightLowThreshold  = dp0.y;
      displaceHeightHighThreshold = dp0.z;
      displaceHeightFactor        = dp0.w;
    }
  }
  {
    // Unpack whitecap-specific parameters.
    // wcp0: (colorR, colorG, colorB, patternScale)
    // wcp1: (slopeThreshLow, slopeThreshHigh, breakupLow, breakupHigh)
    vec4 wcp0 = vec4(unpackHalf2x16(planetData.waterWhitecapParams.x), unpackHalf2x16(planetData.waterWhitecapParams.y));
    vec4 wcp1 = vec4(unpackHalf2x16(planetData.waterWhitecapParams.z), unpackHalf2x16(planetData.waterWhitecapParams.w));
    whitecapColor = wcp0.xyz;
    whitecapPatternScale = wcp0.w;
    whitecapSlopeThreshLow = wcp1.x;
    whitecapSlopeThreshHigh = wcp1.y;
    whitecapBreakupLow = wcp1.z;
    whitecapBreakupHigh = wcp1.w;
    waveWhitecapFactor = unpackHalf2x16(planetData.waterWhitecapParams2.x).x;
  }
  {
    // Unpack shore foam breakup thresholds.
  //vec2 sfb = unpackHalf2x16(planetData.waterShoreFoamExtra.x);
    vec2 sfb = unpackHalf2x16(planetData.waterShoreFoamExtra.x);
    shoreFoamBreakupLow = sfb.x;
    shoreFoamBreakupHigh = sfb.y;
  }
  {
    // Unpack puddle foam suppression thresholds.
  //vec2 sfp = unpackHalf2x16(planetData.waterShoreFoamExtra.y);
    vec2 sfp = unpackHalf2x16(planetData.waterShoreFoamExtra.y);
    shoreFoamPuddleMinHeight = sfp.x;
    shoreFoamPuddleMaxHeight = sfp.y;
  }

#if defined(TESSELLATION)

  // From the planet space position, which the water maps are indexed by, see the foam above
  //workNormal = normalize((planetModelMatrix * vec4(getWaterNormal(inBlock.localPosition), 0.0)).xyz) * ((inBlock.underWater > 0.0) ? -1.0 : 1.0);
  //vec3 surfaceNormal;
  //if(CAVE_WATER){
    //vec3 face = cross(dFdx(inBlock.localPosition), dFdy(inBlock.localPosition));
    //if(dot(face, inBlock.sphereNormal) < 0.0){
      //face = -face;
    //}
    //surfaceNormal = (dot(face, face) > 1e-20) ? normalize(face) : inBlock.sphereNormal;
  //}else{
    //surfaceNormal = getWaterNormal(inBlock.localPosition);
  //}
  waterCover = CAVE_WATER ? 1.0 : ((inBlock.meshletID == 0x10000000u) ? smoothstep(0.0, 1.0, inBlock.mapValue) : 0.0);
  waterSkyCover = CAVE_WATER ? 1.0 : ((inBlock.meshletID == 0x10000000u) ? smoothstep(0.0, 1.0, inBlock.normal.x) : 0.0);
  waterDiffuseSky = (inBlock.meshletID == 0x10000000u) ? clamp(inBlock.normal.y, 0.0, 1.0) : 1.0;
  vec3 face = cross(dFdx(inBlock.localPosition), dFdy(inBlock.localPosition));
  if(dot(face, inBlock.sphereNormal) < 0.0){
    face = -face;
  }
  face = (dot(face, face) > 1e-20) ? normalize(face) : inBlock.sphereNormal;
  vec3 surfaceNormal = face;
  if(!CAVE_WATER){
    vec3 openNormal = getWaterNormal(inBlock.localPosition);
    //if(waterCover < 1.0){
    //  surfaceNormal = (waterCover > 0.0) ? safeNormalize(mix(openNormal, face, waterCover)) : openNormal;
    //}
    // A wide exterior normal stencil can reach the lake above the
    // roof. Follow the actual triangles in narrow recessed openings.
    float exterior = (inBlock.meshletID == 0x10000000u) ? smoothstep(0.0, 1.0, inBlock.normal.z) : 1.0;
    if(exterior > 0.0){
      surfaceNormal = (exterior < 1.0) ? safeNormalize(mix(face, openNormal, exterior)) : openNormal;
    }
  }
  // inBlock.underWater: 1 = under, 0.5 = water line through the lens (shaded as from above), 0 = above
  //workNormal = normalize((planetModelMatrix * vec4(surfaceNormal, 0.0)).xyz) * ((inBlock.underWater > 0.0) ? -1.0 : 1.0);
  workNormal = normalize((planetModelMatrix * vec4(surfaceNormal, 0.0)).xyz) * ((inBlock.underWater > 0.75) ? -1.0 : 1.0);

  //workGeometricNormal = normalize((planetModelMatrix * vec4(inBlock.sphereNormal, 0.0)).xyz) * ((inBlock.underWater > 0.0) ? -1.0 : 1.0);
  workGeometricNormal = normalize((planetModelMatrix * vec4(inBlock.sphereNormal, 0.0)).xyz) * ((inBlock.underWater > 0.75) ? -1.0 : 1.0);
//workNormal = normalize((planetModelMatrix * vec4(mapNormal(inBlock.localPosition), 0.0)).xyz) * ((inBlock.underWater > 0.0) ? -1.0 : 1.0);

  viewDirection = normalize(-inCameraRelativePosition);

  float opaqueDepth = texelFetch(uPassTextures[2], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).x;

  // A depth value which is still the clear value of the depth buffer means that nothing opaque was drawn
  // behind this water fragment, so the linearization below turns it into an infinite distance. The clear
  // value depends on the projection, since a reversed Z projection clears to zero instead of to one, which
  // is detected here in the same way as the caustics path below and as atmosphere_common.glsl does.
  noOpaqueBehindWater = (projectionMatrix[2][3] < -1e-7) ? (opaqueDepth <= 0.0) : (opaqueDepth >= 1.0);

  {
#if 0
    vec2 uv = (vec2(gl_FragCoord.xy) + vec2(0.5)) / vec2(textureSize(uPassTextures[2], 0).xy);
    vec4 opaqueViewSpace = inverseProjectionMatrix * vec4(fma(uv, vec2(2.0), vec2(-1.0)), opaqueDepth, 1.0);
    opaqueViewSpace /= opaqueViewSpace.w;
    opaqueDepth = -opaqueViewSpace.z; 
#else
    vec2 v = fma(inverseProjectionMatrix[2].zw, vec2(opaqueDepth), inverseProjectionMatrix[3].zw);
    opaqueDepth = -(v.x / v.y);
#endif
  }

  float surfaceDepth = -inBlock.viewSpacePosition.z;

  // Camera at the surface: the pixels whose lens point is under the water belong to the underwater pass
  if((inBlock.underWater > 0.25) && (inBlock.underWater < 0.75) && (inBlock.meshletID != 0x20000000u)){
    if(waterLensSurfaceDistance((vec2(gl_FragCoord.xy) + vec2(0.5)) / vec2(float(uint(pushConstants.resolutionXY & 0xffffu)), float(uint(pushConstants.resolutionXY >> 16u)))) < 0.0){
      discard;
    }
  }

  if(inBlock.meshletID == 0x20000000u){
    prepareWaterFall(opaqueDepth, surfaceDepth);
  }

  vec4 finalColor = vec4(0.0, 0.0, 0.0, 1.0);//doShade(abs(inBlock.viewSpacePosition.z), inBlock.underWater > 0.0);

  //if((inBlock.underWater > 0.0) /*&& (inBlock.mapValue < 0.0)*/){
  if((inBlock.underWater > 0.75) /*&& (inBlock.mapValue < 0.0)*/){
    finalColor = vec4(textureLod(uPassTextures[1], vec3((vec2(gl_FragCoord.xy) + vec2(0.5)) / vec2(float(uint(pushConstants.resolutionXY & 0xffffu)), float(uint(pushConstants.resolutionXY >> 16u))), gl_ViewIndex), 1.0).xyz * waterBaseColor * waterBaseColor, 1.0);
  }else{
    //finalColor = doShade(opaqueDepth, surfaceDepth, inBlock.underWater > 0.0);
    finalColor = doShade(opaqueDepth, surfaceDepth, inBlock.underWater > 0.75);
  }

  //if(CAVE_WATER){
    //waterOwnRadianceWeight = 0.0;
  //}
  //waterOwnRadianceWeight *= 1.0 - waterCover;
  waterOwnRadianceWeight *= 1.0 - waterSkyCover;
  outFragColor = vec4(clamp(finalColor.xyz * finalColor.w, vec3(-65504.0), vec3(65504.0)), finalColor.w);

#ifdef MSAA
  outFragWaterOwnRadianceWeight = vec2(waterOwnRadianceWeight, gl_FragCoord.z);
#else
  outFragWaterOwnRadianceWeight = waterOwnRadianceWeight;
#endif

  // Debug view of that weight, as grey on the water itself, so it can be judged where it matters without a
  // second render target to look at. It should sit near one at the limb, where the surface is almost purely
  // a mirror, and fall off in shallow and in strongly refracting water.
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_DEBUG_OWN_RADIANCE_WEIGHT) != 0u){
    outFragColor = vec4(vec3(waterOwnRadianceWeight), 1.0);
  }

  if((inBlock.meshletID & 0x80000000u) != 0u) {
    outFragColor = vec4(meshletDebugColor(inBlock.meshletID & 0x7fffffffu), 1.0);
  }

#elif defined(UNDERWATER)

  vec4 finalColor = vec4(textureLod(uPassTextures[1], vec3(inBlock.texCoord, gl_ViewIndex), 1.0).xyz * waterBaseColor * waterBaseColor, 1.0);

  // Camera at the surface: only the part of the lens under the water, with a dark wet edge of a few pixels along
  // the line, which moves with the waves
  if(inBlock.underWater < 0.75){
    float lensDistance = waterLensSurfaceDistance(inBlock.texCoord);
    if(lensDistance >= 0.0){
      discard;
    }
    float pixels = -lensDistance / max(fwidth(lensDistance), 1e-7);
    finalColor.xyz *= mix(0.25, 1.0, smoothstep(1.0, 6.0, pixels));
  }

  // Shore-foam overlay for the underwater fullscreen pass: reconstruct the ground geometry's
  // planet-space position from the opaque depth buffer and compare against the water surface
  // height at that sphere direction. Where the two are close, we are at a shallow shore spot and
  // applyShoreFoam tints the foam color on top of the underwater look.
  {
    float rawDepth = texelFetch(uPassTextures[2], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).x;
    vec4 clipPos = vec4(fma(inBlock.texCoord, vec2(2.0), vec2(-1.0)), rawDepth, 1.0);
    vec4 viewPos = inverseProjectionMatrix * clipPos;
    viewPos /= viewPos.w;
    vec3 worldPos = (inverseViewMatrix * viewPos).xyz;
    vec3 planetPos = (planetInverseModelMatrix * vec4(worldPos, 1.0)).xyz;
    float groundRadius = length(planetPos);
    vec3 receiverNormal = safeNormalize(cross(dFdx(planetPos), dFdy(planetPos)));
    if(groundRadius > 1e-3){
      vec3 sphereNormal = planetPos / groundRadius;
      //float waterRadius = getSphereHeightEx(octPlanetUnsignedEncode(sphereNormal));
      //bool volume;
      //float waterRadius = waterReceiverSurface(planetPos, sphereNormal, volume);
      float waterRadius;
      float foamCoverage = 1.0;
#ifdef PLANET_WATER_INTERIOR_GLSL
      WaterInteriorSample receiver = wiSample(planetPos, planetBottomRadius);
      if((receiver.flags & wiVolume) != 0u){
        // A full interval has no free surface. The projected area of
        // shore foam on a vertical wall vanishes at grazing incidence.
        waterRadius = ((receiver.flags & (wiSubmerged | wiFull)) == wiSubmerged) ? receiver.surface : -1.0;
        waterSkyCover = ((receiver.flags & wiEnclosed) != 0u) ? 1.0 : 0.0;
        waterDiffuseSky = 1.0 - waterSkyCover;
        foamCoverage = abs(dot(receiverNormal, sphereNormal));
      }else
#endif
      {
        waterRadius = getSphereHeightEx(octPlanetUnsignedEncode(sphereNormal));
      }
      if(waterRadius > 0.0){
        float shoreDepth = max(0.0, waterRadius - groundRadius);
        // The global workNormal/viewDirection are only set on the tessellated surface, not in this fullscreen pass, but
        // applyShoreFoam's ambient lookup (waterDiffuseAmbient -> IBL or DUGI) reads them. Use the world-space surface
        // up-normal at the shore point and the direction toward the camera so the DUGI/IBL diffuse stays well-defined.
        workNormal = normalize((planetModelMatrix * vec4(sphereNormal, 0.0)).xyz);
        viewDirection = normalize(inverseViewMatrix[3].xyz - worldPos);
        //finalColor.xyz = applyShoreFoam(finalColor.xyz, planetPos, shoreDepth);
        vec3 foam = applyShoreFoam(finalColor.xyz, planetPos, shoreDepth);
        finalColor.xyz = mix(finalColor.xyz, foam, min(foamCoverage, 1.0));
      }
    }
  }

  outFragColor = vec4(clamp(finalColor.xyz * finalColor.w, vec3(-65504.0), vec3(65504.0)), finalColor.w);

#elif defined(WATER_CAUSTICS)

  // Reconstruct the world-space terrain position from the opaque depth buffer.
  float rawDepth = texelFetch(uPassTextures[2], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).x;
  vec4 clipPos = vec4(fma(inBlock.texCoord, vec2(2.0), vec2(-1.0)), rawDepth, 1.0);
  vec4 viewPos = inverseProjectionMatrix * clipPos;
  viewPos /= viewPos.w;
  vec3 worldPos = (inverseViewMatrix * viewPos).xyz;
  vec3 planetPos = (planetInverseModelMatrix * vec4(worldPos, 1.0)).xyz;
  float groundRadius = length(planetPos);

  if(groundRadius > 1e-3){
    vec3 sphereNormal = planetPos / groundRadius;
    //float waterRadius = getSphereHeightEx(octPlanetUnsignedEncode(sphereNormal));
    bool volume;
    float waterRadius = waterReceiverSurface(planetPos, sphereNormal, volume);
    if(waterRadius > groundRadius){
      float waterDepth = waterRadius - groundRadius;
      vec2 cp0 = unpackHalf2x16(planetData.waterCausticParams.x);
      float causticIntensity = cp0.x;
      if(causticIntensity > 0.0){
        vec2 cp1 = unpackHalf2x16(planetData.waterCausticParams.y);
        vec2 cp2 = unpackHalf2x16(planetData.waterCausticParams.z);
        float causticScale = cp0.y;
        float causticFadeDepth = cp1.x;
        float causticSpeed = cp1.y;
        float time = pushConstants.time;
        float caustic = getCausticIntensity(planetPos, time, causticScale, causticSpeed, causticFadeDepth, waterDepth, cp2.x, cp2.y);
        // Additive caustic light; alpha=0 so we don't disturb the composite alpha.
        outFragColor = vec4(causticIntensity * caustic * vec3(unpackHalf2x16(planetData.waterCausticParams2.x), unpackHalf2x16(planetData.waterCausticParams2.y).x), 0.0); // caustic tint color
      } else {
        discard;
      }
    } else {
      discard;
    }
  } else {
    discard;
  }

#else
#ifdef MULTIVIEW
  vec3 texCoord = vec3(inTexCoord, float(gl_ViewIndex));
#else
  vec2 texCoord = inTexCoord;
#endif

#if defined(MSAA) && !defined(MSAA_FAST) 
  
  // With MSAA, this fullscreen water rendering pass per ray marching will be become SSAA actually effectively,
  // where each sample is processed separately.

  vec2 resolution = vec2(textureSize(uPassTextures[2], 0).xy);

  texCoord.xy += vec2(gl_SamplePosition.xy) / resolution;

#endif
  
  bool reversedZ = projectionMatrix[2][3] < -1e-7;
  
  //bool infiniteFarPlane = reversedZ && ((abs(projectionMatrix[2][2]) < 1e-7) && (abs(projectionMatrix[3][2]) > 1e-7));

  vec4 nearPlane = vec4(fma(texCoord.xy, vec2(2.0), vec2(-1.0)), reversedZ ? 1.0 : 0.0, 1.0);

  vec4 cameraPosition = vec4((inverseProjectionMatrix * nearPlane).xyz, 1.0); 
  cameraPosition /= cameraPosition.w;

  vec4 cameraDirection = vec4((inverseProjectionMatrix * nearPlane).xyz, 0.0); 
      
/*vec4 primaryRayOrigin = inverseViewProjectionMatrix * vec4(fma(texCoord.xy, vec2(2.0), vec2(-1.0)), reversedZ ? 1.0 : 0.0, 1.0);
  primaryRayOrigin /= primaryRayOrigin.w;*/

  vec3 rayOrigin = inverseViewMatrix[3].xyz;

  vec3 rayDirection = normalize((inverseViewMatrix * cameraDirection).xyz);
  
  // Transform world space ray origin and direction to planet space for simplicity, so that the planet is at the origin and 
  // correctly oriented. This is not strictly necessary, but it simplifies the math. 
  rayOrigin = (planetInverseModelMatrix * vec4(rayOrigin, 1.0)).xyz;
  rayDirection = (planetInverseModelMatrix * vec4(rayDirection, 0.0)).xyz;

  viewDirection = -rayDirection;

  float hitRayTime;
   
  bool hit = false;

  float hitDepth = 0.0;
  
  vec4 finalColor = vec4(0.0);

  // Pre-check if the ray intersects the planet's bounding sphere
  if(intersectRaySphere(vec4(planetCenter, planetTopRadius * 1.0), 
                        rayOrigin,
                        rayDirection,     
                        hitRayTime)){

    // Get the hit time from the lower resolution water prepass, so that the ray does not need to be traced if the ray does not hit the planet
    // and so that we can skip empty space as much as possible for faster ray marching. 
    float prepassTime = 0.0;//textureLod(uTextureWaterAcceleration, vec3(inTexCoord, gl_ViewIndex), 0.0).x;

    if(prepassTime > 0.0){ 
      hitRayTime = max(hitRayTime, prepassTime);
    }

#ifdef PLANET_WATER_INTERIOR_GLSL
    bool underWater = wiHasGeometry() ? ((wiCameraFlags(viewIndex) & wiSubmerged) != 0u) : (map(rayOrigin) <= 0.0);
#else
    bool underWater = map(rayOrigin) <= 0.0;
#endif

#ifdef MSAA 
#if defined(MSAA_FAST)
    // In the MSAA_FAST case, the depth is fetched from the pre-resolved MSAA depth buffer, not from the actual MSAA depth buffer, since
    // the water is not multisampled here, even if the input is multisampled but also pre-resolved. 
    float opaqueDepth = texelFetch(uPassTextures[2], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).x;
#else
    // In the MSAA case, the depth is fetched from the actual MSAA depth buffer, since the water is multisampled here, or better said,
    // supersampled, since all fragment samples are processed separately, not just the geometric edges as like at MSAA otherwise with
    // geometry triangles.
    float opaqueDepth = subpassLoad(uOITImgDepth, gl_SampleID).x; 
#endif
#else
    // And without MSAA at all, the depth is just fetched from the non-MSAA depth buffer, since we are not multisampled here at all anyway.
    float opaqueDepth = subpassLoad(uOITImgDepth).x; 
#endif 

    float opaqueLinearDepth = -linearizeDepth(opaqueDepth);

    bool inside = length(rayOrigin - planetCenter) <= planetTopRadius;

    rayOrigin += (inside ? vec3(0.0) : (rayDirection * hitRayTime));

    float maxTime = min(
      opaqueLinearDepth,
      max(
        length((planetCenter - (rayDirection * planetBottomRadius)) - rayOrigin),
        length((planetCenter - (rayDirection * planetTopRadius)) - rayOrigin)
      )
    );

#ifndef ONLY_UNDERWATER
    float hitTime;

    vec3 hitPoint;

#if 0
    if((prepassTime >= 0.0) &&
      //acceleratedRayMarching(rayOrigin, rayDirection, 0.0, maxTime, 0.6, underWater ? 0.9 : 1.0, hitTime)
      standardRayMarching(rayOrigin, rayDirection, 0.0, maxTime, hitTime)
      )
#else
    if(planetRayMarching(rayOrigin, rayDirection, maxTime, hitTime))
#endif
    {

      hitPoint = rayOrigin + (rayDirection * hitTime); // in planet space

      localPosition = hitPoint;

      worldSpacePosition = (planetModelMatrix * vec4(hitPoint, 1.0)).xyz;

      viewSpacePosition = (viewMatrix * vec4(worldSpacePosition, 1.0)).xyz;

      hit = opaqueLinearDepth >= -viewSpacePosition.z;    
      
    }

    if(hit){

      hitDepth = delinearizeDepth(viewSpacePosition.z);

      vec3 waterNormal = mapNormal(hitPoint);
      // Blend the simulated normal toward the radial normal where the water is calm (same rationale as getWaterNormal).
      if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_CALM_SURFACE_NORMAL) != 0u){
        vec3 radialNormal = normalize(hitPoint);
        float activity = texture(uPlanetTextures[PLANET_TEXTURE_WATERACTIVITYMAP], octPlanetUnsignedEncode(radialNormal)).x;
        float calm = 1.0 - smoothstep(PLANET_WATER_CALM_ACTIVITY_LOW, PLANET_WATER_CALM_ACTIVITY_HIGH, activity);
        waterNormal = normalize(mix(waterNormal, radialNormal, calm));
      }
      workNormal = normalize((planetModelMatrix * vec4(waterNormal, 0.0)).xyz) * (underWater ? -1.0 : 1.0);

      workGeometricNormal = normalize((planetModelMatrix * vec4(normalize(hitPoint), 0.0)).xyz) * (underWater ? -1.0 : 1.0);

      cameraRelativePosition = worldSpacePosition - cameraPosition.xyz;

      finalColor = doShade(maxTime, hitTime, underWater);

//    finalColor = vec4(workNormal.xyz * 0.1, 1.0);//doShade();
  
    }else 
#endif
    if(underWater){

      vec3 r = textureLod(uPassTextures[1], vec3(inTexCoord, gl_ViewIndex), 1.0).xyz;
      finalColor = vec4(r * waterBaseColor * waterBaseColor, 1.0);

      hitDepth = opaqueDepth;

      hit = true;

    }     
    
  }  

  if(!hit){
    // If the ray does not hit the planet, discard the fragment, since it is not visible. Use demote if available. 
#if defined(USEDEMOTE)
    demote;
#else 
    discard;
#endif
  }

  outFragColor = vec4(clamp(finalColor.xyz * finalColor.w, vec3(-65504.0), vec3(65504.0)), finalColor.w);

#ifdef MSAA
  outFragWaterOwnRadianceWeight = vec2(waterOwnRadianceWeight, gl_FragCoord.z);
#else
  outFragWaterOwnRadianceWeight = waterOwnRadianceWeight;
#endif

  // Debug view of that weight, see the tessellation path above.
  if((planetData.flagsResolutions.x & PLANET_WATER_FLAG_DEBUG_OWN_RADIANCE_WEIGHT) != 0u){
    outFragColor = vec4(vec3(waterOwnRadianceWeight), 1.0);
  }
#endif
}
