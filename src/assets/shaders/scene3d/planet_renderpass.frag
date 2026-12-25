#version 460 core

#pragma shader_stage(fragment)

#extension GL_EXT_multiview : enable
#extension GL_ARB_separate_shader_objects : enable
#extension GL_ARB_shading_language_420pack : enable
#extension GL_GOOGLE_include_directive : enable
#extension GL_EXT_nonuniform_qualifier : enable
#extension GL_EXT_control_flow_attributes : enable
#ifdef WIREFRAME
  #extension GL_EXT_fragment_shader_barycentric : enable
  #define HAVE_PERVERTEX
#endif
#ifdef VOLUME
  // The pages of the volume are addressed by uvec2 device addresses, with the 64 bit integers of raytracing as well
  #extension GL_EXT_buffer_reference2 : enable
  #extension GL_EXT_buffer_reference_uvec2 : enable
#endif

#define PLANET_RENDERPASS

#define PLANET_RENDERPASS_FRAGMENT_SHADER

#define LIGHTS
#define SHADOWS

#define LIGHTCLUSTERS
#define FRUSTUMCLUSTERGRID

#include "bufferreference_definitions.glsl"

#if defined(RAYTRACING)

#define MSAA_RAYOFFSET_WORKAROUND

#if defined(WIREFRAME)
layout(location = 0) pervertexEXT in vec3 inWorldSpacePositionPerVertex[];
#else
layout(location = 0) in vec3 inWorldSpacePosition;
#endif

layout(location = 1) flat in vec3 inCameraPosition;

layout(location = 2) in InBlock {
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 triplanarNormal;
  vec3 triplanarPosition;
//vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  flat uint meshletID;
//vec3 cameraRelativePosition;
#ifdef VELOCITY
  vec4 previousClipSpace;
  vec4 currentClipSpace;
#endif
} inBlock;

#define inViewSpacePosition inBlock.viewSpacePosition

#define inTriplanarPosition inBlock.triplanarPosition

//#define inWorldSpacePosition inBlock.worldSpacePosition

#if defined(WIREFRAME)
vec3 inWorldSpacePosition = (inWorldSpacePositionPerVertex[0] * gl_BaryCoordEXT.x) + (inWorldSpacePositionPerVertex[1] * gl_BaryCoordEXT.y) + (inWorldSpacePositionPerVertex[2] * gl_BaryCoordEXT.z);
#endif

vec3 inCameraRelativePosition = inWorldSpacePosition - inCameraPosition;

#else

layout(location = 0) in InBlock {
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 triplanarNormal;
  vec3 triplanarPosition;
  vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  vec3 cameraRelativePosition;
  flat uint meshletID;
#ifdef VELOCITY
  vec4 previousClipSpace;
  vec4 currentClipSpace;
#endif
} inBlock;

#define inViewSpacePosition inBlock.viewSpacePosition
#define inTriplanarPosition inBlock.triplanarPosition
#define inWorldSpacePosition inBlock.worldSpacePosition
#define inCameraRelativePosition inBlock.cameraRelativePosition

#endif

#ifdef VOXELIZATION
// Extra per-fragment inputs from planet_renderpass_voxelization.geom (the planet vertex block occupies locations 0..8).
layout(location = 10) flat in uint inCascadeIndex;
layout(location = 11) in vec3 inVoxelPosition;
#endif

layout(location = 0) out vec4 outFragColor;
#if defined(VELOCITY)
  layout(location = 1) out vec2 outVelocity;
#elif defined(REFLECTIVESHADOWMAPOUTPUT)
  layout(location = 1) out vec4 outFragNormalUsed; // xyz = normal, w = 1.0 if normal was used, 0.0 otherwise (by clearing the normal buffer to vec4(0.0))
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

layout(set = 1, binding = 6, std430) readonly buffer ImageBasedSphericalHarmonicsMetaData {
  vec4 dominantLightDirection;
  vec4 dominantLightColor;
  vec4 ambientLightColor;
} imageBasedSphericalHarmonicsMetaData;

#ifdef FRUSTUMCLUSTERGRID
layout (set = 1, binding = 8, std140) readonly uniform FrustumClusterGridGlobals {
  uvec4 tileSizeZNearZFar;
  vec4 viewRect;
  uvec4 countLightsViewIndexSizeOffsetedViewIndex;
  uvec4 clusterSize;
  vec4 scaleBiasMax;
} uFrustumClusterGridGlobals;

layout (set = 1, binding = 9, std430) readonly buffer FrustumClusterGridIndexList {
   uint frustumClusterGridIndexList[];
};

layout (set = 1, binding = 10, std430) readonly buffer FrustumClusterGridData {
  uvec4 frustumClusterGridData[]; // x = start light index, y = count lights, z = start decal index, w = count decals
};
#endif

// Per planet descriptor set

// Aliased textures, because some are array textures and some are not
layout(set = 2, binding = 0) uniform sampler2D uPlanetTextures[]; // 0 = height map, 1 = normal map, 2 = blend map, 3 = grass map, 4 = water map, 5 = brushes, 6 = rain map, 7 = atmosphere map
layout(set = 2, binding = 0) uniform sampler2DArray uPlanetArrayTextures[]; // 0 = height map, 1 = normal map, 2 = blend map, 3 = grass map, 4 = water map, 5 = brushes, 6 = rain map, 7 = atmosphere map

// Mask map (R32_UINT, nearest), for the mask map overlays
layout(set = 2, binding = 3) uniform usampler2D uPlanetMaskMap;

#define globalRaytracingFlags pushConstants.flags

#include "planet_textures.glsl"
#include "planet_footprints.glsl"

#if !defined(EXTERNAL_VERTICES)
// The lift of the drawn surface by snow and sand, as the vertex or mesh stage applied it, interpolated like the
// position itself: x = snow depth, y = sand displacement in meters (planet_snow_render.glsl)
layout(location = 12) in vec2 inSnowSand;
#define PLANET_SNOW_SAND_VERTEX(aPixelValues) (inSnowSand)
#else
#define PLANET_SNOW_SAND_VERTEX(aPixelValues) (aPixelValues)
#endif

float snowHash3(const in vec3 p){
  return fract(sin(dot(p, vec3(127.1, 311.7, 74.7))) * 43758.5453123);
}

#define RainTexture uPlanetTextures[PLANET_TEXTURE_RAINTEXTURE]
#define RainNormalTexture uPlanetTextures[PLANET_TEXTURE_RAINNORMALTEXTURE]
#define RainStreaksNormalTexture uPlanetTextures[PLANET_TEXTURE_RAINSTREAKSNORMALTEXTURE]

#include "planet_wetness.glsl"
#include "planet_renderpass.glsl"
#include "planet_snow_render.glsl"

#include "global_illumination_globals.glsl"

#include "global_illumination_debug.glsl"

#include "pbr_wetness.glsl"

#define FRAGMENT_SHADER

const vec3 inModelScale = vec3(1.0);

#include "math.glsl"

#ifdef RAYTRACING
  #include "raytracing.glsl"
#endif

#include "octahedral.glsl"
#include "octahedralmap.glsl"
#include "planet_maskmap.glsl"
#include "tangentspacebasis.glsl"

#ifdef VOLUME
// The volume of the planet (planet_volume_render.glsl), its page mirror and the grid of its fine columns by the device
// addresses of the planet data
#define VOLUME_HEIGHT_MAP_TYPE sampler2D
#include "planet_volume.glsl"
#include "planet_volume_mesh.glsl"
#define VOLUME_FINE_HEIGHT_MAP uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP]
#include "planet_volume_fine.glsl"
#define VOLUME_RENDER_BLEND_MAP uPlanetArrayTextures[PLANET_TEXTURE_BLENDMAP]
#include "planet_volume_render.glsl"
#endif

#ifdef VOXELIZATION
// Cascaded voxel cone tracing: the planet surface is injected into the voxel volume at its own dedicated descriptor set 4
// (sets 0..3 are already used: global, mesh-rendering-pass, planet textures, terrain-mesh SSBO in the mesh-shader path).
#include "rgb9e5.glsl"
#define VOXELIZATION_DESCRIPTOR_SET 4
#include "voxelization_globals.glsl"
#endif

#ifndef VOXELIZATION
// Lighting / IBL globals are skipped for voxelization: the pass descriptor set (uPassTextures, shadow maps, env maps) is not
// declared under VOXELIZATION (see mesh_rendering_pass_descriptorset.glsl), and voxelization only stores albedo + normal.
#define LIGHTING_GLOBALS
#include "lighting.glsl"
#undef LIGHTING_GLOBALS

#define UseEnvMap
#define UseEnvMapGGX
#undef UseEnvMapCharlie
#undef UseEnvMapLambertian

#include "roughness.glsl"
#endif

#if defined(GLOBAL_ILLUMINATION_DUGI)
  // DUGI probe field. The planet passes already use sets 0..2 (global, mesh-rendering-pass, planet textures) and set 3 may
  // hold path-specific data (terrain-mesh SSBO in the mesh-shader path, empty placeholder in the vertex path), so every GI
  // volume mode lives at a fixed dedicated set 4 across all planet pipelines, mirroring mesh.frag's dedicated GI set.
  #define DUGI_DESCRIPTOR_SET 4
  #include "global_illumination_dugi_sampling.glsl"
#endif
#if defined(GLOBAL_ILLUMINATION_CASCADED_RADIANCE_HINTS)
  // Cascaded radiance hints SH volume at the same dedicated set 4 (mirroring the DUGI probe field above and mesh.frag's CRH
  // descriptor). binding 0 = the cascade uniform (declared inside the include), binding 1 = the SH cascade 3D textures.
  #define GLOBAL_ILLUMINATION_VOLUME_UNIFORM_SET 4
  #define GLOBAL_ILLUMINATION_VOLUME_UNIFORM_BINDING 0
  layout(set = GLOBAL_ILLUMINATION_VOLUME_UNIFORM_SET, binding = 1) uniform sampler3D uTexGlobalIlluminationCascadedRadianceHintsSHVolumes[];
  #define GLOBAL_ILLUMINATION_VOLUME_MESH_FRAGMENT
  #include "global_illumination_cascaded_radiance_hints.glsl"
#endif
#if defined(GLOBAL_ILLUMINATION_CASCADED_VOXEL_CONE_TRACING)
  // Cascaded voxel cone tracing grid at the same dedicated set 4 (mirroring mesh.frag's CVCT descriptor): binding 0 = the
  // voxel grid uniform, binding 1 = the per-cascade occlusion 3D textures, binding 2 = the per-cascade radiance 3D textures.
  layout(set = 4, binding = 0, std140) readonly uniform VoxelGridData {
    #include "voxelgriddata_uniforms.glsl"
  } voxelGridData;
  layout(set = 4, binding = 1) uniform sampler3D uVoxelGridOcclusion[];
  layout(set = 4, binding = 2) uniform sampler3D uVoxelGridRadiance[];
  #include "global_illumination_voxel_cone_tracing.glsl"
#endif

vec3 imageLightBasedLightDirection = vec3(0.0, 0.0, -1.0); // imageBasedSphericalHarmonicsMetaData.dominantLightDirection.xyz;

vec3 sphereNormal = normalize(inBlock.sphereNormal.xyz); // re-normalize, because of vertex interpolation

vec3 viewDirection = normalize(-inCameraRelativePosition);

mat3 tangentSpaceBasis; // tangent, bitangent, normal
vec3 tangentSpaceViewDirection;
vec2 tangentSpaceViewDirectionXYOverZ;

#ifdef WIREFRAME
float edgeFactor(){
  const float sqrt0d5Mul0d5 = 0.3535533905932738; // sqrt(0.5) * 0.5 - Half of the length of the diagonal of a square with a side length of 1.0
  const vec3 edge = gl_BaryCoordEXT,
             edgeDX = dFdxFine(edge),
             edgeDY = dFdyFine(edge),
             edgeDXY = sqrt((edgeDX * edgeDX) + (edgeDY * edgeDY)),
             edgeRemapped = smoothstep(vec3(0.0), edgeDXY * sqrt0d5Mul0d5, fma(edgeDXY, vec3(-sqrt0d5Mul0d5), edge));
  return 1.0 - min(min(edgeRemapped.x, edgeRemapped.y), edgeRemapped.z);
}
#endif

void parallaxMapping(){

  // Not the common known parallax mapping, since it doesn't work in tangent space but in world space, due to the fact that
  // layered multiplanar (bi-/triplanar) mapping is used, which would be very difficult to implement in tangent space.
  // Therefore it is a bit more like raymarching than parallax mapping in the common sense.

  const float OFFSET_SCALE = 1.0;
  const float PARALLAX_SCALE = 0.5;
  const float OFFSET_BIAS = 0.0;
  const int COUNT_FIRST_ITERATIONS = 12;
  const int COUNT_SECOND_ITERATIONS = 4;

  vec3 rayDirection = normalize(inCameraRelativePosition);

#if 1
  vec3 displacementVector = rayDirection - (tangentSpaceBasis[2] * dot(tangentSpaceBasis[2], rayDirection));
  displacementVector /= (abs(dot(displacementVector, rayDirection))) + OFFSET_SCALE;
#else
  vec3 displacementVector = rayDirection; // just the ray direction because bi-/triplanar mapping uses the position in world space for the texture lookup
#endif

  vec4 offsetVector = vec4(displacementVector * PARALLAX_SCALE, -1.0) / float(COUNT_FIRST_ITERATIONS);
  vec4 offsetBest = vec4(multiplanarP - (offsetVector.xyz * OFFSET_BIAS), 1.0);

  float height = 1.0;

  vec4 lastOffsetBest = offsetBest;

  // First do a linear search to find a good starting point
  [[unroll]] for(int iterationIndex = 0; iterationIndex < COUNT_FIRST_ITERATIONS; iterationIndex++){
    multiplanarP = offsetBest.xyz;
    if((height = getLayeredMultiplanarHeight()) < offsetBest.w){
      lastOffsetBest = offsetBest;
      offsetBest += offsetVector;
    }else{
      break;
    }
  }

#if 0

  offsetBest -= offsetVector;

  // Now do a binary search to find the best offset
  [[unroll]] for(int iterationIndex = 0; iterationIndex < COUNT_SECOND_ITERATIONS; iterationIndex++){
    multiplanarP = (lastOffsetBest = (offsetBest += (offsetVector *= 0.5))).xyz;
    offsetBest -= ((offsetBest.w < (height = getLayeredMultiplanarHeight())) ? 1.0 : 0.0) * offsetVector;
  }

#else

  // Now do a binary search to find the best offset
  [[unroll]] for(int iterationIndex = 0; iterationIndex < COUNT_SECOND_ITERATIONS; iterationIndex++, offsetVector *= 0.5){
    multiplanarP = (lastOffsetBest = offsetBest).xyz;
    offsetBest += offsetVector * (step(height = getLayeredMultiplanarHeight(), offsetBest.w) - 0.5);
  }

#endif

  // Mix the last and the best offset to get a smooth transition between the two
  offsetBest = mix(lastOffsetBest, offsetBest, clamp((height - lastOffsetBest.w) / max(1e-7, offsetBest.w - lastOffsetBest.w), 0.0, 1.0));

  multiplanarP = offsetBest.xyz;

}

vec3 workNormal;

#ifndef VOXELIZATION
#define NOTEXCOORDS
#define inFrameIndex pushConstants.frameIndex
#include "shadows.glsl"

#undef ENABLE_ANISOTROPIC
#include "pbr.glsl"
#endif
#include "blendnormals.glsl"
#define DECAL_TEXTURE_LOD_BIAS pushConstants.textureLodBias
#include "decals.glsl"
#include "meshlet.glsl"

// One brush on the ground at sphereNormal: its shape (a circle or one of the brush textures) tinted in its color where
// it covers the point, and its overlay glowing on top. The selected brush and those of others working on the planet at
// the same time (planetData.additionalBrushes) alike, see main: aSelected xyz = middle, w = radius;
// aColorBrushIndexBrushRotation as planetData.selectedColorBrushIndexBrushRotation; aInnerRadius as
// planetData.selectedInnerRadius; aOverlay and aOverlayShape as planetData.brushOverlay and planetData.brushOverlayShape.
void applyPlanetBrush(const in vec4 aSelected,
                      const in uvec4 aColorBrushIndexBrushRotation,
                      const in float aInnerRadius,
                      const in uvec4 aOverlay,
                      const in uvec4 aOverlayShape,
                      inout vec4 c){

  const vec4 selectedColor = vec4(unpackHalf2x16(aColorBrushIndexBrushRotation.x), unpackHalf2x16(aColorBrushIndexBrushRotation.y));

  const uint brushIndex = aColorBrushIndexBrushRotation.z;

  // How much of the brush covers this point, for the brush overlay below.
  float brushCoverage = 0.0;

  if(brushIndex == 0u){

    // Circle brush

    const float d = length(sphereNormal - normalize(aSelected.xyz)) - aSelected.w;

#if 0
    float t = fwidth(d);
    float l = max(1e-6, aSelected.w * 0.25);
    if((d < l) && ((t < (l * 2.0)) && !(isnan(t) || isinf(t)))){ // to prevent artifacts at normal discontinuities and edges
      t = clamp(t * 1.41421356237, 1e-3, 1e-2); // minimize the possibility of artifacts at normal discontinuities and edges even more, by limiting the range of t to a reasonable value range
//    c.xyz = mix(c.xyz, mix(vec3(1.0) - clamp(c.zxy, vec3(1.0), vec3(1.0)), selectedColor.xyz, selectedColor.w), smoothstep(t, -t, d) * 0.5);
      c.xyz = mix(c.xyz, selectedColor.xyz, selectedColor.w * smoothstep(t, -t, d));
    }
#else
    float t = aInnerRadius;
//  c.xyz = mix(c.xyz, mix(vec3(1.0) - clamp(c.zxy, vec3(1.0), vec3(1.0)), selectedColor.xyz, selectedColor.w), smoothstep(0.0, -t, d) * 0.5);
    brushCoverage = smoothstep(0.0, -t, d);
    c.xyz = mix(c.xyz, selectedColor.xyz, selectedColor.w * brushCoverage);
#endif

  }else if(brushIndex <= 255u){

    // Brush texture

    const float brushRotation = uintBitsToFloat(aColorBrushIndexBrushRotation.w);

    const vec3 n = normalize(aSelected.xyz),
               p = sphereNormal;

    vec3 t = n.yzx - n.zxy,
         b = normalize(cross(n, t = normalize(t - dot(t, n)))),
         o = p - n;

    if(brushRotation != 0.0){
      const vec2 rotationSinCos = sin(vec2(brushRotation) + vec2(0.0, 1.57079632679));
      const vec3 ot = t, ob = b;
      t = (ot * rotationSinCos.y) - (ob * rotationSinCos.x);
      b = (ot * rotationSinCos.x) + (ob * rotationSinCos.y);
    }

    vec2 uv = vec2(dot(o, t), dot(o, b)) / aSelected.w;

    float d = smoothstep(1.0, 1.0 - (1.0 / length(vec2(textureSize(uPlanetArrayTextures[PLANET_TEXTURE_SMOOTHEDBRUSHES], 0).xy))), max(abs(uv.x), abs(uv.y)));

    d *= smoothstep(-1e-4, 1e-4, dot(p, n)); // When we are on the back side of the planet, we need to clear the brush, but smoothly.

    if(d > 0.0){

      // Smooth level interpolation between the 16 brush textures
      float smoothLevel = clamp(aInnerRadius * 15.0, 0.0, 15.0); // Scale from [0.0, 1.0] to [0.0, 15.0]
      float smoothLevelFract = fract(smoothLevel);
      uint smoothLevelInt = uint(smoothLevel);
      uint smoothLevelIntNext = min(smoothLevelInt + 1u, 15u);

      vec2 uvCoords = fma(uv, vec2(0.5), vec2(0.5));

      // Sample both levels
      float value0 = textureLod(uPlanetArrayTextures[PLANET_TEXTURE_SMOOTHEDBRUSHES + smoothLevelInt], vec3(uvCoords, float(brushIndex)), 0.0).x;
      float value1 = textureLod(uPlanetArrayTextures[PLANET_TEXTURE_SMOOTHEDBRUSHES + smoothLevelIntNext], vec3(uvCoords, float(brushIndex)), 0.0).x;

      // Interpolate between levels
      d *= mix(value0, value1, smoothLevelFract);

    }

//  c.xyz = mix(c.xyz, mix(vec3(1.0) - clamp(c.zxy, vec3(1.0), vec3(1.0)), selectedColor.xyz, selectedColor.w), d);
    brushCoverage = d;
    c.xyz = mix(c.xyz, selectedColor.xyz, selectedColor.w * d);

  }

#if !defined(RSMALBEDO)
  // The brush overlay: a texture in polar coordinates round the brush's middle, flowing outwards and glowing on top of
  // the ground where the brush covers it, optionally fading out towards the rim and brighter in the middle.
  const uint brushOverlayTextureID = aOverlay.x;
  if(brushOverlayTextureID != 0u){
    const vec3 brushOverlayNormal = normalize(aSelected.xyz);
    vec3 brushOverlayTangent = brushOverlayNormal.yzx - brushOverlayNormal.zxy;
    brushOverlayTangent = normalize(brushOverlayTangent - (dot(brushOverlayTangent, brushOverlayNormal) * brushOverlayNormal));
    const vec3 brushOverlayBitangent = normalize(cross(brushOverlayNormal, brushOverlayTangent));
    const vec3 brushOverlayOffset = sphereNormal - brushOverlayNormal;
    const vec2 brushOverlayPosition = vec2(dot(brushOverlayOffset, brushOverlayTangent), dot(brushOverlayOffset, brushOverlayBitangent)) / max(aSelected.w, 1e-6);
    const float brushOverlayRadius = length(brushOverlayPosition);
    const int brushOverlayTextureIndex = ((int(brushOverlayTextureID - 1u) & 0x3fff) << 1) | 1;
    // The level of detail from how fast the distance from the middle changes on the screen (the angle wraps).
    const float brushOverlayLOD = max(0.0, log2(max(fwidth(brushOverlayRadius) * float(textureSize(u2DTextures[nonuniformEXT(brushOverlayTextureIndex)], 0).y), 1e-6)));
    if((brushOverlayRadius < 1.0) && (brushCoverage > 0.0) && (dot(sphereNormal, brushOverlayNormal) > 0.0)){
      // x = angular repeats, y = radial fade exponent, z = core boost, w = core radius
      const vec4 brushOverlayShape = uintBitsToFloat(aOverlayShape);
      const vec2 brushOverlayUV = vec2(atan(brushOverlayPosition.y, brushOverlayPosition.x) * (brushOverlayShape.x * 0.15915494309), brushOverlayRadius - uintBitsToFloat(aOverlay.y));
      const vec4 brushOverlayTexel = textureLod(u2DTextures[nonuniformEXT(brushOverlayTextureIndex)], brushOverlayUV, brushOverlayLOD);
      // A tint (RGBA8) for a texture whose pattern lies in its alpha, white in color: drawn in the tint with its
      // alpha. None (0): the texture's color as it is.
      const uint brushOverlayTint = aOverlay.w;
      const vec3 brushOverlayColor = (brushOverlayTint != 0u) ? (brushOverlayTexel.xyz * (brushOverlayTexel.w * unpackUnorm4x8(brushOverlayTint).xyz)) : brushOverlayTexel.xyz;
      // Radius below 1 here, so the base of pow stays positive, and an exponent of 0 gives 1, no fade.
      const float brushOverlayFade = pow(1.0 - brushOverlayRadius, brushOverlayShape.y) * (1.0 + (brushOverlayShape.z * (1.0 - smoothstep(0.0, max(brushOverlayShape.w, 1e-6), brushOverlayRadius))));
      c.xyz += brushOverlayColor * (uintBitsToFloat(aOverlay.z) * brushOverlayFade * brushCoverage);
    }
  }
#endif

}

// How much of a brush shows on this fragment, by the height of its hit (planet-local radius, 0 for on the surface of
// the height map): where it hit the surface of the height map (within the band around that surface at its middle),
// on that surface and on the volume within the band around it (aAtSurface); where it hit the volume, on the volume
// within the band around the height of its hit, widened by the distance from its middle (for slopes up to 45
// degrees), and not on the surface of the height map, which lies above or below that ground
float planetBrushShare(const in vec4 aSelected, const in float aHeight, const in float aBand, const in float aRadius, const in float aAtSurface){
  const vec3 middle = normalize(aSelected.xyz);
  bool onSurface = true;
  if(aHeight > 0.0){
    const float middleSurfaceRadius = mix(planetData.bottomRadiusTopRadiusHeightMapScale.x,
                                          planetData.bottomRadiusTopRadiusHeightMapScale.y,
                                          texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], middle).x);
    onSurface = abs(aHeight - middleSurfaceRadius) <= aBand;
  }
#ifdef VOLUME
  if(onSurface){
    return aAtSurface;
  }else{
    const float lateral = acos(clamp(dot(sphereNormal, middle), -1.0, 1.0)) * aHeight;
    return planetVolumeBand(aRadius - aHeight, aBand + lateral);
  }
#else
  return onSurface ? 1.0 : 0.0;
#endif
}

#if defined(VOXELIZATION) || defined(REFLECTIVESHADOWMAPOUTPUT)
#include "planet_water_interior_material.glsl"
#endif

void main(){

#ifdef VOLUME
  // The volume: its page mirror and the grid of its fine columns; the planet-local position of the fragment, the size
  // of a pixel there (in uniform control flow, for the normal mode by the size on the screen), the normal and the
  // blend weights there, and where the fragment lies to the surface of the height map at its direction: within the
  // band around it (where the grass, the masks, the arcs and the brushes of that surface show on the volume as well),
  // and above it or within the band below it (out in the weather, else dry)
  volume = VolumeInfo(planetData.volumeInfoMeshInfo.xy);
  mesh = MeshInfo(planetData.volumeInfoMeshInfo.zw);
  meshSelectGrid(false);
  const vec3 volumePosition = inverse(mat3(planetData.modelMatrix)) * (inBlock.position - planetData.modelMatrix[3].xyz);
  const float volumePixelSize = max(length(dFdx(volumePosition)), length(dFdy(volumePosition)));
  const float volumeRadius = length(volumePosition);
  const float volumeBand = uintBitsToFloat(planetData.volumeParameters.z);
  const float volumePixelNormalShare = planetVolumePixelNormalShare(planetData.volumeParameters.y, volumePixelSize);
  vec3 volumeNormal;
  mat2x4 volumeWeights;
  planetVolumeShade(volumePosition, volumePixelNormalShare > 0.0, volumeNormal, volumeWeights);
  const float volumeSurfaceRadius = mix(planetData.bottomRadiusTopRadiusHeightMapScale.x,
                                        planetData.bottomRadiusTopRadiusHeightMapScale.y,
                                        texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], sphereNormal).x);
  const float volumeAtSurface = planetVolumeBand(volumeRadius - volumeSurfaceRadius, volumeBand);
  const float volumeExposed = 1.0 - smoothstep(volumeBand * 0.5, volumeBand, volumeSurfaceRadius - volumeRadius);
  const float surfaceOverlayShare = volumeAtSurface;
#else
  // The surface of the height map: the band only for whether a brush hit it (planetBrushShare)
  const float volumeRadius = 0.0;
  const float volumeBand = uintBitsToFloat(planetData.volumeParameters.z);
  const float surfaceOverlayShare = 1.0;
#endif

  layerMaterialSetup(sphereNormal);

#ifdef VOLUME
  layerMaterialWeights = volumeWeights;
  layerMaterialGrass = clamp(texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_GRASSMAP], sphereNormal).x, 0.0, 1.0) * volumeAtSurface;
  vec4 wetness = getWetness(sphereNormal);
  wetness.x *= volumeExposed;
#else
  layerMaterialWeights = mat2x4(
    texturePlanetOctahedralMapArray(uPlanetArrayTextures[PLANET_TEXTURE_BLENDMAP], sphereNormal, 0),
    texturePlanetOctahedralMapArray(uPlanetArrayTextures[PLANET_TEXTURE_BLENDMAP], sphereNormal, 1)
  );

  layerMaterialGrass = clamp(texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_GRASSMAP], sphereNormal).x, 0.0, 1.0);

  vec4 wetness = getWetness(sphereNormal);
#endif

#if defined(VOLUME)
  // The normal of the vertex over the triangle, the normal per pixel by its share (see the normal modes)
  workNormal = normalize(inBlock.normal.xyz);
  vec3 triplanarNormal = normalize(inBlock.triplanarNormal.xyz);
  if(volumePixelNormalShare > 0.0){
    workNormal = normalize(mix(workNormal, normalize((planetData.normalMatrix * vec4(volumeNormal, 0.0)).xyz), volumePixelNormalShare));
    triplanarNormal = normalize(mix(triplanarNormal, normalize((planetData.triplanarNormalMatrix * vec4(volumeNormal, 0.0)).xyz), volumePixelNormalShare));
  }
  // Where the volume is the surface of the height map (within the band around it and facing about as it does), it is
  // shaded as that surface, with the normal of its normal map: the normals of the field come from the columns of the
  // volume, those of the surface from its finer normal map, and the two would otherwise meet in an edge of light along
  // the cut, clearly seen in low sun
  {
    const vec3 surfaceLocalNormal = normalize(fma(texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_NORMALMAP], sphereNormal).xyz, vec3(2.0), vec3(-1.0)));
    const vec3 surfaceWorkNormal = normalize((planetData.normalMatrix * vec4(surfaceLocalNormal, 0.0)).xyz);
    const float surfaceNormalShare = volumeAtSurface * smoothstep(0.9, 0.98, dot(workNormal, surfaceWorkNormal));
    if(surfaceNormalShare > 0.0){
      workNormal = normalize(mix(workNormal, surfaceWorkNormal, surfaceNormalShare));
      triplanarNormal = normalize(mix(triplanarNormal, normalize((planetData.triplanarNormalMatrix * vec4(surfaceLocalNormal, 0.0)).xyz), surfaceNormalShare));
    }
  }
#elif defined(EXTERNAL_VERTICES)
  workNormal = inBlock.normal.xyz;
  vec3 triplanarNormal = inBlock.triplanarNormal.xyz;
#else
  workNormal = normalize((planetData.normalMatrix * vec4(normalize(fma(texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_NORMALMAP], sphereNormal).xyz, vec3(2.0), vec3(-1.0))), 0.0)).xyz);
  vec3 triplanarNormal = normalize((planetData.triplanarNormalMatrix * vec4(normalize(fma(texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_NORMALMAP], sphereNormal).xyz, vec3(2.0), vec3(-1.0))), 0.0)).xyz);
#endif
#ifndef VOXELIZATION
  // Footprints (planet_footprints.glsl): the ground textures are shifted along the view ray as if the print were
  // really pressed in, the normal follows its walls, and pressed ground gets a bit darker. Only where the map holds
  // a print made on this very ground, so that bridges, roofs and caves above or below do not show it. While the
  // footprints are off the state texel is zero and nothing more is read.
  vec3 footprintOffset = vec3(0.0); // planet-local
  float footprintHeight = 0.0;
#ifndef VOLUME
  // On the surface of the height map alone
  {
    const vec4 footprintState = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(3, 0), 0);
    if(footprintState.x > 0.5){
      const vec4 footprintAnchor = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(0, 0), 0);
      const vec4 footprintTangent = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(1, 0), 0);
      const vec4 footprintBitangent = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(2, 0), 0);
      const float footprintWindow = max(footprintTangent.w, 1e-3);
      const vec2 footprintUV = footprintDirectionToUV(sphereNormal, footprintAnchor.xyz, footprintTangent.xyz, footprintBitangent.xyz, footprintAnchor.w / footprintWindow);
      if(all(greaterThan(footprintUV, vec2(0.01))) && all(lessThan(footprintUV, vec2(0.99)))){
        const vec4 footprintTexel = textureLod(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTMAP], footprintUV, 0.0);
        if((footprintTexel.y > 0.0) && (abs(distance(inBlock.position, planetData.modelMatrix[3].xyz) - footprintTexel.w) < 0.35)){

          // How soft the ground is here, blended like the ground textures: painted layers, the default ground under
          // what they leave free, and the grass on top
          float footprintSoftness;
          {
            const vec4 softness0 = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(4, 0), 0);
            const vec4 softness1 = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(5, 0), 0);
            const vec4 softness3 = texelFetch(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(7, 0), 0);
            const float layerWeightSum = dot(layerMaterialWeights[0], vec4(1.0)) + dot(layerMaterialWeights[1], vec4(1.0));
            const float defaultWeight = clamp(1.0 - layerWeightSum, 0.0, 1.0);
            footprintSoftness = (dot(layerMaterialWeights[0], softness0) + dot(layerMaterialWeights[1], softness1) + (defaultWeight * softness3.w)) / max(layerWeightSum + defaultWeight, 1e-4);
            footprintSoftness = mix(footprintSoftness, softness3.z, clamp(layerMaterialGrass, 0.0, 1.0));
          }
#define FOOTPRINT_HEIGHT(uv) (textureLod(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTMAP], (uv), 0.0).z * footprintSoftness)

          // Camera to surface, planet-local, and how far the ray moves on the map per meter it sinks
          const vec3 footprintRay = normalize(transpose(mat3(planetData.modelMatrix)) * normalize(inCameraRelativePosition));
          const float footprintDown = max(-dot(footprintRay, sphereNormal), 0.2);
          const vec2 footprintRayUV = (vec2(dot(footprintRay, footprintTangent.xyz), dot(footprintRay, footprintBitangent.xyz)) / footprintDown) / footprintWindow;

          // March from above the highest rim down to below the deepest print, then refine linearly
          const float topHeight = 0.04;
          const float bottomHeight = -0.1;
          const int countSteps = 14;
          const float stepHeight = (topHeight - bottomHeight) / float(countSteps);
          float lastHeight = topHeight;
          float lastDifference = topHeight - FOOTPRINT_HEIGHT(footprintUV - (footprintRayUV * topHeight));
          float hitHeight = bottomHeight;
          for(int stepIndex = 1; stepIndex <= countSteps; stepIndex++){
            const float rayHeight = topHeight - (stepHeight * float(stepIndex));
            const float difference = rayHeight - FOOTPRINT_HEIGHT(footprintUV - (footprintRayUV * rayHeight));
            if(difference <= 0.0){
              hitHeight = mix(lastHeight, rayHeight, lastDifference / max(lastDifference - difference, 1e-6));
              break;
            }
            lastHeight = rayHeight;
            lastDifference = difference;
          }
          const vec2 hitUV = footprintUV - (footprintRayUV * hitHeight);

          footprintHeight = FOOTPRINT_HEIGHT(hitUV);

          // Slope of the print by central differences
          const float texelUV = 1.0 / float(textureSize(uPlanetTextures[PLANET_TEXTURE_FOOTPRINTMAP], 0).x);
          const vec2 slope = clamp(vec2(FOOTPRINT_HEIGHT(hitUV + vec2(texelUV, 0.0)) - FOOTPRINT_HEIGHT(hitUV - vec2(texelUV, 0.0)),
                                        FOOTPRINT_HEIGHT(hitUV + vec2(0.0, texelUV)) - FOOTPRINT_HEIGHT(hitUV - vec2(0.0, texelUV))) / (2.0 * texelUV * footprintWindow),
                                   vec2(-3.0),
                                   vec2(3.0));

          footprintOffset = (((footprintTangent.xyz * (hitUV.x - footprintUV.x)) + (footprintBitangent.xyz * (hitUV.y - footprintUV.y))) * footprintWindow) + (sphereNormal * hitHeight);

          workNormal = normalize(workNormal - (mat3(planetData.modelMatrix) * ((footprintTangent.xyz * slope.x) + (footprintBitangent.xyz * slope.y))));
#undef FOOTPRINT_HEIGHT

        }
      }
    }
  }
#endif // !VOLUME
#endif

  // Snow and sand (planet_snow.glsl): x = snow depth, y = displacement of the sand surface at the shaded point. The
  // vertices are already lifted by them (on the volume by the share of the band around the height map surface). The
  // terrain vertices are only about 12 cm apart, the maps hold 6 cm texels: near the camera the view ray is marched
  // through the maps from just above the drawn surface downwards, so lanes and prints show at the resolution of the
  // maps (parallax, as with the footprints). The ground textures are moved to where the ray meets the true surface,
  // and the normal follows its slope.
  vec2 snowSand = vec2(0.0);
#ifdef VOLUME
  const float snowSandShare = volumeAtSurface;
#else
  const float snowSandShare = 1.0;
#endif
#ifndef VOXELIZATION
  vec3 snowOffset = vec3(0.0); // planet-local
#endif
  if(planetSnowSandActive() && (snowSandShare > 0.0)){
    snowSand = planetSnowSandValues(sphereNormal) * snowSandShare;
#ifndef VOXELIZATION
    const vec2 snowSandVertex = PLANET_SNOW_SAND_VERTEX(snowSand);
    const float snowSandVertexHeight = snowSandVertex.x + snowSandVertex.y;
    const bool sandGround = (planetData.flagsResolutions.x & (PLANET_FLAG_SAND | PLANET_FLAG_SAND_BY_SOFTNESS)) != 0u;
    if((snowSand.x > 0.0) || (snowSandVertex.x > 0.0) || (sandGround && ((snowSand.y != 0.0) || (snowSandVertex.y != 0.0)))){
      const float snowPlanetRadius = max(planetData.bottomRadiusTopRadiusHeightMapScale.x, 1.0);
      vec3 snowDirection = sphereNormal;
      if(length(inCameraRelativePosition) < 30.0){
        const vec3 snowRay = normalize(transpose(mat3(planetData.modelMatrix)) * normalize(inCameraRelativePosition));
        const float snowDown = max(-dot(snowRay, sphereNormal), 0.15);
#define SNOW_DIRECTION_AT(y) normalize(sphereNormal + ((snowRay * (-(y) / snowDown)) / snowPlanetRadius))
#define SNOW_HEIGHT_AT(y) ((dot(planetSnowSandValues(SNOW_DIRECTION_AT(y)), vec2(1.0)) * snowSandShare) - snowSandVertexHeight)
        const float topHeight = 0.08;
        const float bottomHeight = -0.4;
        const int countSteps = 20;
        const float stepHeight = (topHeight - bottomHeight) / float(countSteps);
        float lastHeight = topHeight;
        float lastDifference = topHeight - SNOW_HEIGHT_AT(topHeight);
        float hitHeight = 0.0;
        if(lastDifference > 0.0){
          hitHeight = bottomHeight;
          for(int stepIndex = 1; stepIndex <= countSteps; stepIndex++){
            const float rayHeight = topHeight - (stepHeight * float(stepIndex));
            const float difference = rayHeight - SNOW_HEIGHT_AT(rayHeight);
            if(difference <= 0.0){
              hitHeight = mix(lastHeight, rayHeight, lastDifference / max(lastDifference - difference, 1e-6));
              break;
            }
            lastHeight = rayHeight;
            lastDifference = difference;
          }
        }
        snowDirection = SNOW_DIRECTION_AT(hitHeight);
        snowOffset = snowRay * (-hitHeight / snowDown);
        snowSand = planetSnowSandValues(snowDirection) * snowSandShare;
#undef SNOW_HEIGHT_AT
#undef SNOW_DIRECTION_AT
      }
      const bool sandOnly = sandGround && (snowSand.x <= 0.0); // bare sand, no snow on it here
      if((snowSand.x > 0.0) || (sandOnly && (length(inCameraRelativePosition) < 60.0))){
        const vec3 snowTangentLocal = normalize(cross((abs(snowDirection.y) < 0.999) ? vec3(0.0, 1.0, 0.0) : vec3(0.0, 0.0, 1.0), snowDirection));
        const vec3 snowBitangentLocal = cross(snowDirection, snowTangentLocal);
        const float snowStep = 0.06; // meters, about one texel of the maps
        const float snowAngle = snowStep / snowPlanetRadius;
        const vec2 snowSlope = vec2(dot(planetSnowSandValues(normalize(snowDirection + (snowTangentLocal * snowAngle))), vec2(1.0)) -
                                    dot(planetSnowSandValues(normalize(snowDirection - (snowTangentLocal * snowAngle))), vec2(1.0)),
                                    dot(planetSnowSandValues(normalize(snowDirection + (snowBitangentLocal * snowAngle))), vec2(1.0)) -
                                    dot(planetSnowSandValues(normalize(snowDirection - (snowBitangentLocal * snowAngle))), vec2(1.0))) * (snowSandShare / (2.0 * snowStep));
        const vec3 sphereNormalWorld = normalize((planetData.normalMatrix * vec4(snowDirection, 0.0)).xyz);
        const vec3 snowGroundNormal = sandOnly ? workNormal : normalize(mix(workNormal, sphereNormalWorld, clamp(snowSand.x / 0.3, 0.0, 0.6)));
        const vec3 snowNormal = normalize(snowGroundNormal - (mat3(planetData.modelMatrix) * ((snowTangentLocal * snowSlope.x) + (snowBitangentLocal * snowSlope.y))));
        workNormal = normalize(mix(workNormal, snowNormal, sandOnly ? 1.0 : clamp(snowSand.x / 0.02, 0.0, 1.0)));
      }
    }
#endif
  }

  vec3 workTangent = normalize(cross((abs(workNormal.y) < 0.999999) ? vec3(0.0, 1.0, 0.0) : vec3(0.0, 0.0, 1.0), workNormal));
  vec3 workBitangent = normalize(cross(workNormal, workTangent));

#ifdef RAYTRACING
  // The geometric normal is needed for raytracing ray offseting
#ifdef WIREFRAME
  vec3 triangleNormal = normalize(
                          cross(
                            inWorldSpacePositionPerVertex[1] - inWorldSpacePositionPerVertex[0],
                            inWorldSpacePositionPerVertex[2] - inWorldSpacePositionPerVertex[0]
                          )
                        );
#else
  vec3 triangleNormal = normalize(cross(dFdyFine(inCameraRelativePosition), dFdxFine(inCameraRelativePosition)));
#endif
#endif

  tangentSpaceBasis = mat3(workTangent, workBitangent, workNormal);

  tangentSpaceViewDirection = normalize(tangentSpaceBasis * viewDirection);
  tangentSpaceViewDirectionXYOverZ = tangentSpaceViewDirection.xy / tangentSpaceViewDirection.z;

  // The gradients scaled by the texture LOD bias of a temporal upscaler, so the terrain keeps the detail of
  // the output resolution rather than that of the smaller render resolution. The bias is 0.0 otherwise, and
  // the factor so exactly 1.0.
  float textureLodBiasScale = exp2(pushConstants.textureLodBias);
  multiplanarSetup(inBlock.triplanarPosition, dFdx(inBlock.triplanarPosition) * textureLodBiasScale, dFdy(inBlock.triplanarPosition) * textureLodBiasScale, triplanarNormal);

//if((planetData.flagsResolutions.x & (1u << 2u)) != 0){
  if((planetData.flagsResolutions.x & PLANET_FLAG_PARALLAX_MAPPING) != 0u){
    parallaxMapping();
  }

#ifndef VOXELIZATION
//multiplanarP += mat3(planetData.triplanarMatrix) * footprintOffset;
  multiplanarP += mat3(planetData.triplanarMatrix) * (footprintOffset + snowOffset);
#endif

  vec4 albedo = vec4(0.0);
  vec4 normalHeight = vec4(0.0);
  vec4 occlusionRoughnessMetallic = vec4(0.0);

  {

    float weightSum = 0.0;
    float maxWeight = 0.0;
    [[unroll]] for(int layerTopLevelIndex = 0; layerTopLevelIndex < 2; layerTopLevelIndex++){
      const vec4 weights = layerMaterialWeights[layerTopLevelIndex];
      if(any(greaterThan(weights, vec4(0.0)))){
        [[unroll]] for(int layerBottomLevelIndex = 0; layerBottomLevelIndex < 4; layerBottomLevelIndex++){
          const float weight = weights[layerBottomLevelIndex];
          if(weight > 0.0){
            const int layerIndex = (layerTopLevelIndex << 2) | layerBottomLevelIndex;
            const PlanetMaterial layerMaterial = layerMaterials[layerIndex];
            albedo += multiplanarTexture(u2DTextures[(GetPlanetMaterialAlbedoTextureIndex(layerMaterial) << 1) | 1], GetPlanetMaterialScale(layerMaterial)) * weight;
            normalHeight += multiplanarTexture(u2DTextures[(GetPlanetMaterialNormalHeightTextureIndex(layerMaterial) << 1) | 0], GetPlanetMaterialScale(layerMaterial)) * weight;
            occlusionRoughnessMetallic += multiplanarTexture(u2DTextures[(GetPlanetMaterialOcclusionRoughnessMetallicTextureIndex(layerMaterial) << 1) | 0], GetPlanetMaterialScale(layerMaterial)) * weight;
            weightSum += weight;
            maxWeight = max(maxWeight, weight);
          }
        }
      }
    }

    const bool grassUnderLayers = isGrassUnderLayers();

    float grass = layerMaterialGrass;

    // Process the default ground texture if the weight sum is less than fadeEnd
    {

      // Define the range for the soft transition
      const float fadeStart = 0.0; // Begin of fading
      const float fadeEnd = 1.0; // Full fading

      // Calculate the factor for the default weight
      const float defaultWeightFactor = clamp((fadeEnd - weightSum) / (fadeEnd - fadeStart), 0.0, 1.0);

      // Calculate the weight of the default ground texture
      const float defaultWeight = defaultWeightFactor;

      if(defaultWeight > 0.0){

        const PlanetMaterial defaultMaterial = layerMaterials[15];
        vec4 defaultAlbedo = multiplanarTexture(u2DTextures[(GetPlanetMaterialAlbedoTextureIndex(defaultMaterial) << 1) | 1], GetPlanetMaterialScale(defaultMaterial));
        vec4 defaultNormalHeight = multiplanarTexture(u2DTextures[(GetPlanetMaterialNormalHeightTextureIndex(defaultMaterial) << 1) | 0], GetPlanetMaterialScale(defaultMaterial));
        vec4 defaultOcclusionRoughnessMetallic = multiplanarTexture(u2DTextures[(GetPlanetMaterialOcclusionRoughnessMetallicTextureIndex(defaultMaterial) << 1) | 0], GetPlanetMaterialScale(defaultMaterial));

        // Grass under the painted layers: it goes onto the default ground here, and the block further down
        // is skipped, so that a painted layer covers the grass rather than the other way round. Nothing is
        // fetched where the painted layers already cover everything, since the default ground and with it
        // the grass would be invisible there anyway.
        if(grassUnderLayers && (grass > 0.0)){
          const float f = getGrassUnderlyingFactor(grass);
          const float factor = 1.0 / max(1e-7, f + grass);
          const PlanetMaterial grassMaterial = layerMaterials[14];
          defaultAlbedo = ((defaultAlbedo * f) + (multiplanarTexture(u2DTextures[(GetPlanetMaterialAlbedoTextureIndex(grassMaterial) << 1) | 1], GetPlanetMaterialScale(grassMaterial)) * grass)) * factor;
          defaultNormalHeight = ((defaultNormalHeight * f) + (multiplanarTexture(u2DTextures[(GetPlanetMaterialNormalHeightTextureIndex(grassMaterial) << 1) | 0], GetPlanetMaterialScale(grassMaterial)) * grass)) * factor;
          defaultOcclusionRoughnessMetallic = ((defaultOcclusionRoughnessMetallic * f) + (multiplanarTexture(u2DTextures[(GetPlanetMaterialOcclusionRoughnessMetallicTextureIndex(grassMaterial) << 1) | 0], GetPlanetMaterialScale(grassMaterial)) * grass)) * factor;
        }

        albedo += defaultAlbedo * defaultWeight;
        normalHeight += defaultNormalHeight * defaultWeight;
        occlusionRoughnessMetallic += defaultOcclusionRoughnessMetallic * defaultWeight;
        weightSum += defaultWeight;

      }

    }

    // Process the grass texture on top of everything if the grass value is greater than 0.0
    if((!grassUnderLayers) && (grass > 0.0)){

      // Normalize the weights before adding the grass texture
      if(weightSum > 0.0){
        float factor = 1.0 / max(1e-7, weightSum);
        albedo *= factor;
        normalHeight *= factor;
        occlusionRoughnessMetallic *= factor;
        weightSum *= factor;
      }

      // Optional attenuation of the current textures based on the grass value
      float f = getGrassUnderlyingFactor(grass);
      albedo *= f;
      normalHeight *= f;
      occlusionRoughnessMetallic *= f;
      weightSum *= f;

      // Add the grass texture
      const float weight = grass;
      const PlanetMaterial grassMaterial = layerMaterials[14];
      albedo += multiplanarTexture(u2DTextures[(GetPlanetMaterialAlbedoTextureIndex(grassMaterial) << 1) | 1], GetPlanetMaterialScale(grassMaterial)) * weight;
      normalHeight += multiplanarTexture(u2DTextures[(GetPlanetMaterialNormalHeightTextureIndex(grassMaterial) << 1) | 0], GetPlanetMaterialScale(grassMaterial)) * weight;
      occlusionRoughnessMetallic += multiplanarTexture(u2DTextures[(GetPlanetMaterialOcclusionRoughnessMetallicTextureIndex(grassMaterial) << 1) | 0], GetPlanetMaterialScale(grassMaterial)) * weight;
      weightSum += weight;

    }

    // Normalize the weights
    if(weightSum > 0.0){
      float factor = 1.0 / max(1e-7, weightSum);
      albedo *= factor;
      normalHeight *= factor;
      occlusionRoughnessMetallic *= factor;
    }

  }

#ifdef VOLUME
  // The height of the fragment itself, between the radii as the height map holds its heights
  float surfaceHeight = clamp((volumeRadius - planetData.bottomRadiusTopRadiusHeightMapScale.x) /
                              max(planetData.bottomRadiusTopRadiusHeightMapScale.y - planetData.bottomRadiusTopRadiusHeightMapScale.x, 1e-6), 0.0, 1.0);
#else
  float surfaceHeight = texturePlanetOctahedralMap(uPlanetTextures[PLANET_TEXTURE_HEIGHTMAP], sphereNormal).x;
#endif

  albedo.xyz *= mix(planetData.minMaxHeightFactor.y, planetData.minMaxHeightFactor.w, pow(clamp((surfaceHeight - planetData.minMaxHeightFactor.x) / (planetData.minMaxHeightFactor.z - planetData.minMaxHeightFactor.x), 0.0, 1.0), planetData.heightFactorExponent));

#ifndef VOXELIZATION
  // Pressed ground is denser and a bit darker; the look of each sole comes from its decal
  albedo.xyz *= 1.0 - (0.3 * clamp(-footprintHeight / 0.06, 0.0, 1.0));
#endif

  // Pressed sand is a bit darker (bare sand only)
  if((snowSand.y < 0.0) && (snowSand.x <= 0.0)){
    albedo.xyz *= 1.0 - (0.25 * clamp(-snowSand.y / 0.06, 0.0, 1.0));
  }

  // Snow material over the ground (planet material 13, PBR textures): thin snow at the fringe lets the ground show
  // through in patches along the snow's own relief, and a few tiny crystals per square centimeter are smooth mirrors
  // with a random tilt, which makes the sun glitter in it
  if(snowSand.x > 0.0){
    const PlanetMaterial snowMaterial = layerMaterials[13];
    const vec4 snowNormalHeight = multiplanarTexture(u2DTextures[(GetPlanetMaterialNormalHeightTextureIndex(snowMaterial) << 1) | 0], GetPlanetMaterialScale(snowMaterial));
    const float snowCover = smoothstep(0.004, 0.035, snowSand.x + (0.02 * (snowNormalHeight.w - 0.5)));
    if(snowCover > 0.0){
      const vec4 snowAlbedo = multiplanarTexture(u2DTextures[(GetPlanetMaterialAlbedoTextureIndex(snowMaterial) << 1) | 1], GetPlanetMaterialScale(snowMaterial));
      const vec4 snowOcclusionRoughnessMetallic = multiplanarTexture(u2DTextures[(GetPlanetMaterialOcclusionRoughnessMetallicTextureIndex(snowMaterial) << 1) | 0], GetPlanetMaterialScale(snowMaterial));
      const vec3 snowCell = floor(inBlock.triplanarPosition * 140.0);
      const float snowCrystal = step(0.975, snowHash3(snowCell));
      const vec2 snowCrystalTilt = (vec2(snowHash3(snowCell + vec3(17.0)), snowHash3(snowCell + vec3(31.0))) - vec2(0.5)) * 0.9 * snowCrystal;
      vec3 snowTangentNormal = normalize(fma(snowNormalHeight.xyz, vec3(2.0), vec3(-1.0)));
      snowTangentNormal = normalize(vec3(snowTangentNormal.xy + snowCrystalTilt, snowTangentNormal.z));
      albedo = mix(albedo, vec4(snowAlbedo.xyz, 1.0), snowCover);
      normalHeight = mix(normalHeight, vec4(fma(snowTangentNormal, vec3(0.5), vec3(0.5)), snowNormalHeight.w), snowCover);
      occlusionRoughnessMetallic = mix(occlusionRoughnessMetallic, vec4(snowOcclusionRoughnessMetallic.x, mix(snowOcclusionRoughnessMetallic.y, 0.06, snowCrystal), 0.0, snowOcclusionRoughnessMetallic.w), snowCover);
      wetness.x *= 1.0 - snowCover;
    }
  }

#ifdef VOXELIZATION
  // Voxelization injects albedo + macro surface normal (no lighting; the voxel radiance transfer pass lights the voxels
  // later from the cascaded shadow map + light BVH). The planet terrain has no emissive channel, so emission is zero.
  {
    vec4 baseColor = vec4(max(albedo.xyz, vec3(0.0)), 1.0);
    vec4 emissionColor = vec4(0.0);
    vec3 normal = normalize(workNormal);
    bool voxelDoubleSided = false;
    if(pushConstants.unused0 == 1.0){
      baseColor.xyz = waterGIAlbedo(planetData.waterBaseColorIORsReflection, planetData.waterAbsorptionDeepColor);
      normal = normalize(inBlock.normal);
      voxelDoubleSided = true;
    }
#include "voxelization_fragment.glsl"
  }
#else

  //vec3 F0Dielectric = mix(vec3(0.04), albedo.xyz, metallicRoughness.x);
  vec3 F0Dielectric = vec3(0.04);
  vec3 F90 = vec3(1.0);
  vec3 F90Dielectric = vec3(1.0);
  float specularWeight = 1.0;

  // Apply decals BEFORE wetness
  vec3 decalNormal = vec3(0.0, 0.0, 1.0);
  float decalNormalBlend = 0.0;
  // The planet terrain has no emissive channel (see above), so a decal's emissive is collected and
  // dropped here rather than silently changing what the terrain shading means.
  vec3 decalEmissive = vec3(0.0);

  applyDecals(
    albedo,
    decalEmissive,
    planetData.flagsResolutions.w, // The planet's own decal group mask
    occlusionRoughnessMetallic.z,
    occlusionRoughnessMetallic.y,
    occlusionRoughnessMetallic.x,
    F0Dielectric,
    F90Dielectric,
    specularWeight,
    decalNormal,
    decalNormalBlend,
    inWorldSpacePosition,
    workNormal,
    inViewSpacePosition,
    vec3(0.04)  // Base IOR F0 for dielectrics
  );

  vec4 wetnessNormal = vec4(0.0);
  const float rainTime = float(uint(pushConstants.timeSeconds & 4095u)) + pushConstants.timeFractionalSecond;
  applyPBRWetness(
    wetness,
    inWorldSpacePosition,
    mat3(workTangent, workBitangent, workNormal),
    albedo.xyz,
    wetnessNormal,
    occlusionRoughnessMetallic.z, // metallic
    occlusionRoughnessMetallic.y, // roughness
    occlusionRoughnessMetallic.x, // occlusion
    RainTexture,
    RainNormalTexture,
    RainStreaksNormalTexture,
    rainTime,
    1.0,
    true // Extended effect, which includes the rain streaks and puddles
  );

  vec3 normal = normalize(fma(normalHeight.xyz, vec3(2.0), vec3(-1.0)));
  if(decalNormalBlend > 0.0){
    normal = blendNormals(normal, decalNormal, decalNormalBlend);
  }
  normal = normalize(mat3(workTangent, workBitangent, workNormal) * blendNormals(normal, wetnessNormal.xyz, wetnessNormal.w));

#if defined(REFLECTIVESHADOWMAPOUTPUT)
  if(pushConstants.unused0 == 1.0){
    albedo = vec4(waterGIAlbedo(planetData.waterBaseColorIORsReflection, planetData.waterAbsorptionDeepColor), 1.0);
    workNormal = normalize(inBlock.normal);
    normal = workNormal;
    occlusionRoughnessMetallic = vec4(1.0, unpackHalf2x16(planetData.waterBaseColorIORsReflection.w).x, 0.0, 0.0);
  }
#endif

  float NdotV;
  normal = getViewClampedNormal(normal, viewDirection, NdotV);
  NdotV = clamp(NdotV, 0.0, 1.0);

  vec3 baseColor = albedo.xyz;

  float occlusion = clamp(occlusionRoughnessMetallic.x, 0.0, 1.0);

  vec2 metallicRoughness = clamp(occlusionRoughnessMetallic.zy, vec2(0.0, 1e-3), vec2(1.0));

  float metallic = metallicRoughness.x;

  vec4 diffuseColorAlpha = vec4(max(vec3(0.0), albedo.xyz * (1.0 - metallicRoughness.x)), albedo.w);

  float transparency = 0.0;

  float refractiveAngle = 0.0;

  float perceptualRoughness = metallicRoughness.y;

  float kernelRoughness;
  {
    const float SIGMA2 = 0.15915494, KAPPA = 0.18;
    vec3 dx = dFdx(workNormal), dy = dFdy(workNormal);
    kernelRoughness = min(KAPPA, (2.0 * SIGMA2) * (dot(dx, dx) + dot(dy, dy)));
    perceptualRoughness = sqrt(clamp((perceptualRoughness * perceptualRoughness) + kernelRoughness, 0.0, 1.0));
  }

  float alphaRoughness = perceptualRoughness * perceptualRoughness;

  diffuseOcclusion = occlusion * ambientOcclusion;
  specularOcclusion = getSpecularOcclusion(clamp(dot(normal, viewDirection), 0.0, 1.0), diffuseOcclusion, alphaRoughness);

  // Horizon specular occlusion
  {
    vec3 reflectedVector = reflect(-viewDirection, normal);
    float horizon = min(1.0 + dot(reflectedVector, normal), 1.0);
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

  const float iblWeight = 1.0;

#define LIGHTING_INITIALIZATION
#include "lighting.glsl"
#undef LIGHTING_INITIALIZATION

  const bool receiveShadows = true;

  // The RSM albedo output variant writes the raw albedo and lets the GI producer re-light it, so all lighting (the direct
  // light loop + the IBL/GI block below) is unnecessary work — skip it entirely.
#if !defined(RSMALBEDO)
#define LIGHTING_IMPLEMENTATION
#include "lighting.glsl"
#undef LIGHTING_IMPLEMENTATION

  // GI / IBL / direct-light debug channel isolation (renderer-instance CycleGlobalIlluminationDebugMode -> Ctrl+Shift+F): the
  // selected channel index sits in the spare bits of the planet flags word (below the soft-shadow sample count). colorOutput
  // currently holds only the analytic direct lighting (the GI volume and the environment IBL are added below), so snapshot it
  // here for the direct-light-only channel. 0 = off (normal shading).
  uint giDebugDisplay = (pushConstants.flags >> GI_DEBUG_DISPLAY_PLANETFLAGS_SHIFT) & GI_DEBUG_DISPLAY_VALUE_MASK;
  vec3 giDebugIndirectDiffuse = vec3(0.0);
  vec3 giDebugIndirectSpecular = vec3(0.0);
  vec3 giDebugProbeInfluence = vec3(0.0);
  vec3 giDebugDirectLight = colorOutput;

#if defined(REFLECTIVESHADOWMAPOUTPUT)
  if(pushConstants.unused0 == 1.0){
    // The map stores reflected flux from direct light, without any
    // environment lookup or terrain overlays from the regular pass.
    outFragColor = vec4(clamp(colorOutput, vec3(0.0), vec3(65504.0)), 1.0);
#if defined(VELOCITY)
    outVelocity = vec2(0.0);
#else
    outFragNormalUsed = vec4(fma(workNormal, vec3(0.5), vec3(0.5)), 1.0);
#endif
    return;
  }
#endif

  // ---- GI / IBL indirect lighting: bind canonical inputs, then include the shared shading (global_illumination_surface_shading.glsl) ----
  vec3 giWorldPosition = inWorldSpacePosition;
  vec3 giNormal = normal;
  vec3 giViewDirection = viewDirection;
  vec3 giBaseColor = baseColor.xyz;
  vec3 giF0Dielectric = F0Dielectric;
  float giMetallic = metallic;
  float giRoughness = perceptualRoughness;
  float giSpecularWeight = specularWeight;
  float giDiffuseOcclusion = diffuseOcclusion;
  float giSpecularOcclusion = specularOcclusion;
  // doSingleLight (dominant-light) inputs for the CRH / DUGI-SH paths. Planet terrain has no sheen / clearcoat material, so
  // those lobe inputs are neutral; the env-IBL lobe blocks stay MESH_FRAGMENT-only and do not compile here.
  vec3 giF90 = F90;
  vec3 giF90Dielectric = F90Dielectric;
  float giRefractiveAngle = refractiveAngle;
  float giTransparency = transparency;
  float giAlphaRoughness = alphaRoughness;
  vec3 giSheenColor = vec3(0.0);
  float giSheenRoughness = 0.0;
  vec3 giClearcoatNormal = giNormal;
  vec3 giClearcoatFresnel = vec3(0.0);
  float giClearcoatFactor = 0.0;
  float giClearcoatRoughness = 1.0;
#define PLANET_FRAGMENT
#include "global_illumination_surface_shading.glsl"
#undef PLANET_FRAGMENT
  if(giDebugDisplay != 0u){
    // GI debug cycle (Ctrl+Shift+F): replace the shaded colour with the single selected indirect / direct lighting channel.
    switch(giDebugDisplay){
      case GI_DEBUG_DISPLAY_DIRECT_LIGHT: {
        colorOutput = giDebugDirectLight;
        break;
      }
      case GI_DEBUG_DISPLAY_INDIRECT_DIFFUSE: {
        colorOutput = giDebugIndirectDiffuse;
        break;
      }
      case GI_DEBUG_DISPLAY_INDIRECT_SPECULAR: {
        colorOutput = giDebugIndirectSpecular;
        break;
      }
      case GI_DEBUG_DISPLAY_PROBE_INFLUENCE: {
        colorOutput = vec3(giDebugProbeInfluence.x / max(1e-6, giDebugProbeInfluence.y)); // brightness-weighted probe share (0 = env/sky, 1 = probe)
        break;
      }
      default: {
        break;
      }
    }
  }
#endif // !RSMALBEDO

  //vec3(0.015625) * edgeFactor() * fma(clamp(dot(normal, vec3(0.0, 1.0, 0.0)), 0.0, 1.0), 1.0, 0.0), 1.0);
#if defined(RSMALBEDO)
  // RSM albedo output: write the raw diffuse albedo (already metallic-demoted) instead of the shaded flux; the GI producer
  // applies the lighting itself, so the probe field is not double-lit.
  vec4 c = vec4(diffuseColorAlpha.xyz, 1.0);
#if defined(REFLECTIVESHADOWMAPOUTPUT) && !defined(VELOCITY)
  if(pushConstants.unused0 == 1.0){
    outFragColor = c;
    outFragNormalUsed = vec4(fma(workNormal, vec3(0.5), vec3(0.5)), 1.0);
    return;
  }
#endif
#else
  vec4 c = vec4(colorOutput, 1.0);
#endif

  // The selected brush, then those of others working on the planet at the same time, each the same way (see
  // applyPlanetBrush), each by how much of it shows here (planetBrushShare, outside of any branch that differs
  // between pixels, as the brush takes derivatives); none of the latter, and the loop does not run.
  if(planetData.selected.w > 1e-6){
    vec4 brushed = c;
    applyPlanetBrush(planetData.selected,
                     planetData.selectedColorBrushIndexBrushRotation,
                     planetData.selectedInnerRadius,
                     planetData.brushOverlay,
                     planetData.brushOverlayShape,
                     brushed);
    c = mix(c, brushed, planetBrushShare(planetData.selected, uintBitsToFloat(planetData.volumeParameters.w), volumeBand, volumeRadius, surfaceOverlayShare));
  }
  {
//  const uint countAdditionalBrushes = min(planetData.additionalBrushCount.x, uint(PLANET_MAX_ADDITIONAL_BRUSHES));
    const uint countAdditionalBrushes = min(planetData.additionalBrushCountWetCapsules.x, uint(PLANET_MAX_ADDITIONAL_BRUSHES));
    for(uint additionalBrushIndex = 0u; additionalBrushIndex < countAdditionalBrushes; additionalBrushIndex++){
      const uint additionalBrushBase = additionalBrushIndex * 5u;
      const vec4 additionalBrushSelected = uintBitsToFloat(planetData.additionalBrushes[additionalBrushBase + 0u]);
      if(additionalBrushSelected.w > 1e-6){
        const uvec4 additionalBrush2 = planetData.additionalBrushes[additionalBrushBase + 2u];
        const uvec4 additionalBrush3 = planetData.additionalBrushes[additionalBrushBase + 3u];
        const uvec4 additionalBrush4 = planetData.additionalBrushes[additionalBrushBase + 4u];
        vec4 brushed = c;
        applyPlanetBrush(additionalBrushSelected,
                         planetData.additionalBrushes[additionalBrushBase + 1u],
                         uintBitsToFloat(additionalBrush2.x),
                         uvec4(additionalBrush2.yzw, additionalBrush3.x),
                         uvec4(additionalBrush3.yzw, additionalBrush4.x),
                         brushed);
        c = mix(c, brushed, planetBrushShare(additionalBrushSelected, uintBitsToFloat(additionalBrush4.y), volumeBand, volumeRadius, surfaceOverlayShare));
      }
    }
  }

  // Mask map overlays: tint the ground where any of the layers of an overlay covers it, with the same soft edge the
  // height map passes see.
  if(any(notEqual(uvec4(planetData.maskMapOverlays[0].x, planetData.maskMapOverlays[1].x, planetData.maskMapOverlays[2].x, planetData.maskMapOverlays[3].x), uvec4(0u)))){
    const vec4 maskDistances = planetMaskMapDistances(uPlanetMaskMap, octPlanetUnsignedEncode(sphereNormal));
    for(int overlayIndex = 0; overlayIndex < 4; overlayIndex++){
      const uvec4 overlay = planetData.maskMapOverlays[overlayIndex];
      if(overlay.x != 0u){
        const vec4 overlayColor = vec4(unpackHalf2x16(overlay.z), unpackHalf2x16(overlay.w));
        c.xyz = mix(c.xyz, overlayColor.xyz, overlayColor.w * planetMaskMapLayerCoverage(maskDistances, overlay.x) * surfaceOverlayShare);
      }
    }
  }

  // Application defined great circle arcs on the ground, later ones over earlier ones. The distance to an arc is the
  // angle to its great circle, its span is cut by the planes through the planet centre at its two ends. The pixel
  // footprint comes from the derivatives outside the loop, so it stays valid in the non-uniform branches below, and
  // keeps distant lines at least about one pixel wide.
  {
    const uint countSurfaceArcs = min(planetData.surfaceArcCount.x, uint(PLANET_MAX_SURFACE_ARCS));
    if(countSurfaceArcs > 0u){
      const float arcPixelFootprint = max(length(fwidth(sphereNormal)), 1e-7);
      for(uint arcIndex = 0u; arcIndex < countSurfaceArcs; arcIndex++){
        const uvec4 arcNormalWidth = planetData.surfaceArcs[(arcIndex * 3u) + 0u];
        const float arcDistance = abs(dot(uintBitsToFloat(arcNormalWidth.xyz), sphereNormal));
        const float arcHalfWidth = max(uintBitsToFloat(arcNormalWidth.w), arcPixelFootprint * 0.75);
        if(arcDistance < (arcHalfWidth + arcPixelFootprint)){
          const uvec4 arcStart = planetData.surfaceArcs[(arcIndex * 3u) + 1u];
          const uvec4 arcEnd = planetData.surfaceArcs[(arcIndex * 3u) + 2u];
          if((dot(uintBitsToFloat(arcStart.xyz), sphereNormal) >= 0.0) && (dot(uintBitsToFloat(arcEnd.xyz), sphereNormal) >= 0.0)){
            const vec4 arcColor = vec4(unpackHalf2x16(arcStart.w), unpackHalf2x16(arcEnd.w));
            c.xyz = mix(c.xyz, arcColor.xyz, arcColor.w * (1.0 - smoothstep(arcHalfWidth - (arcPixelFootprint * 0.5), arcHalfWidth + (arcPixelFootprint * 0.5), arcDistance)) * surfaceOverlayShare);
          }
        }
      }
    }
  }

#ifdef WIREFRAME
//if((planetData.flagsResolutions.x & (1u << 0u)) != 0){
  if((planetData.flagsResolutions.x & PLANET_FLAG_WIREFRAME) != 0u){
    c.xyz = mix(c.xyz, mix(vec3(1.0) - clamp(c.zxy, vec3(1.0), vec3(1.0)), vec3(0.0, 1.0, 1.0), 0.5), edgeFactor());
  }
#endif


#if defined(SHADOWS) && 0
  {
    vec4 d = shadowCascadeVisualizationColor();
    c = mix(c, d, d.w * 0.25);
  }
#endif

  if((inBlock.meshletID & 0x80000000u) != 0u){
    c.xyz = meshletDebugColor(inBlock.meshletID & 0x7fffffffu);
  }

  outFragColor = vec4(clamp(c.xyz, vec3(-65504.0), vec3(65504.0)), c.w);

#if defined(VELOCITY)
  outVelocity = (((inBlock.currentClipSpace.xy / inBlock.currentClipSpace.w) - pushConstants.jitter.xy) - ((inBlock.previousClipSpace.xy / inBlock.previousClipSpace.w) - pushConstants.jitter.zw)) * 0.5;
#elif defined(REFLECTIVESHADOWMAPOUTPUT)
  outFragNormalUsed = vec4(vec3(fma(normalize(workNormal), vec3(0.5), vec3(0.5))), 1.0);
#endif

#endif // !VOXELIZATION (the lighting + output path)

}
