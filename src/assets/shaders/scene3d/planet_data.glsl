#ifndef PLANET_DATA_GLSL
#define PLANET_DATA_GLSL

// The bits of flagsResolutions.x
#include "planet_flags.glsl"

// Kept in step with TpvScene3DPlanet.MaxSurfaceArcs
#define PLANET_MAX_SURFACE_ARCS 512

// Kept in step with TpvScene3DPlanet.MaxAdditionalBrushes
#define PLANET_MAX_ADDITIONAL_BRUSHES 8

#if 0
struct PlanetMaterial {
  uint albedo;
  uint normalHeight;
  uint occlusionRoughnessMetallic;
  float scale;
}; 
#define GetRaytracingPlanetMaterialAlbedoTextureIndex(m) (m).albedo
#define GetRaytracingPlanetMaterialNormalHeightTextureIndex(m) (m).normalHeight
#define GetRaytracingPlanetMaterialOcclusionRoughnessMetallicTextureIndex(m) (m).occlusionRoughnessMetallic
#define GetRaytracingPlanetMaterialScale(m) (m).scale
#else
#define PlanetMaterial uvec4  // x = albedo, y = normalHeight, z = occlusionRoughnessMetallic, w = scale (float)
#define GetPlanetMaterialAlbedoTextureIndex(m) (m).x
#define GetPlanetMaterialNormalHeightTextureIndex(m) (m).y
#define GetPlanetMaterialOcclusionRoughnessMetallicTextureIndex(m) (m).z
#define GetPlanetMaterialScale(m) (uintBitsToFloat((m).w))
#endif

#if defined(USE_PLANET_BUFFER_REFERENCE)
layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer PlanetData 
#else
layout(set = 2, binding = 1, std430) readonly buffer PlanetData 
#endif
{

  mat4 modelMatrix;

  mat4 triplanarMatrix;

  mat4 normalMatrix; // normalMatrix = mat4(adjugate(modelMatrix))) for to save computation in the shader, and mat4 instead of mat3 for alignment/padding rules of std430

  mat4 triplanarNormalMatrix;

  // Takes a point of the planet from this frame's render space to where it was in the previous frame's render space,
  // which is the space of the previous views, for the motion vectors (a pure translation after a floating origin step)
  mat4 reprojectionMatrix;

  vec4 bottomRadiusTopRadiusHeightMapScale; // x = bottomRadius, y = topRadius, z = heightMapScale, w = unused

  uvec4 flagsResolutions; // x = flags, y = resolution (2x 16-bit: tile map resolution, tile resolution), z = WaterMapResolution, w = decal group mask

  uvec4 verticesIndices; // xy = vertices device address, zw = indices device address

  vec4 selected; // xyz = octahedral map coordinates, w = radius   

  uvec4 selectedColorBrushIndexBrushRotation; // xy = selected color (16-bit half float vec4), z = brush index, w = brush rotation

  vec4 minMaxHeightFactor; // x = min height, y = min factor, z = max height, w = max factor

  float selectedInnerRadius;
  float heightFactorExponent;
  uint waterRippleMapResolution; // The resolution of the water ripple ping-pong image
  uint waterRippleReadIndex; // 0 or 1, selects which of PLANET_TEXTURE_WATERRIPPLEMAP_PING/PONG is the current read target
  
  uvec4 waterAbsorptionDeepColor; // xy = 4x16-bit half float vec4 (xyz = Beer-Lambert absorption 1/m, w = legacy-fade amount 0..1), zw = 4x16-bit half float vec4 (xyz = deep water scattering color linear, w = unused)

  uvec4 waterBaseColorIORsReflection; // xy = 4x16-bit half float vec4 (xyz = water base color linear, w = screen space reflection strength), zw = 4x16-bit half float vec4 (x = waterIOR, y = airIOR, z = water surface perceptual roughness, w = water surface metalness)

  uvec4 waterShoreFoam; // xy = 4x16-bit half float vec4 (xyz = foam color linear, w = foam depth start meters), zw = 4x16-bit half float vec4 (x = foam depth end meters, y = pattern scale, z = scroll speed, w = foam intensity 0..1)

//uvec4 waterShoreFoamExtra; // x = half2(breakupLow, breakupHigh), yzw = unused
  uvec4 waterShoreFoamExtra; // x = half2(breakupLow, breakupHigh), y = half2(puddleFoamMinHeight, puddleFoamMaxHeight), zw = padding

  uvec4 waterWaveParams; // xy = half4(windDirX, windDirY, windDirZ, waveAmplitude), zw = half4(waveFrequency, waveSteepness, waveSpeed, whitecapFactor)

  uvec4 waterUVWaveParams; // xy = half4(uvWaveAmplitude, uvWaveFrequency, uvWaveSpeed, uvWaveSteepness), zw = half4(uvWaveFactor, waveWindFactor, uvWaveScale, unused)

  uvec4 waterDisplaceParams; // xy = half4(waveDisplaceAmplitude, displaceHeightLowThreshold, displaceHeightHighThreshold, displaceHeightFactor), zw = padding

  uvec4 waterCausticParams; // xy = half4(causticIntensity, causticScale, causticFadeDepth, causticSpeed), zw = half4(causticDepthThresholdLow, causticDepthThresholdHigh, unused, unused)

  uvec4 waterCausticParams2; // xy = half4(tintR, tintG, tintB, unused), zw = padding

  uvec4 waterWhitecapParams; // xy = half4(colorR, colorG, colorB, patternScale), zw = half4(slopeThreshLow, slopeThreshHigh, breakupLow, breakupHigh)

  uvec4 waterWhitecapParams2; // x = half2(whitecapFactor, unused), yzw = unused

  uvec4 waterRainSplashParams; // xy = half4(cellSize, amplitude, ringFreq, envSharp), zw = half4(crownSharp, crownAmp, lifetime, waveSpeed)
  uvec4 waterRainSplashParams2; // xy = half4(normalStrength, depthThresholdLow, depthThresholdHigh, unused), zw = unused/padding

  uvec4 waterDetailParams; // xy = half4(detailStrength, detailScale, detailSpeed, detailFadeStart), zw = half4(detailFadeEnd, detailDepthThresholdLow, detailDepthThresholdHigh, coarseSimNormalStep override, 0 = keep the shader default)

  uvec4 waterDetailParams2; // xy = half4(detailFlowFactor, detailFlowAdvection, detailFlowReference in m/s, surfaceLevelAmount), zw = half4(surfaceLevelStep, flowFoamSpeedLow, flowFoamSpeedHigh (0 = off), flowPeriod in seconds)

  // Grass appearance, all of it linear color and plain factors, fed from the planet's grass settings.
  // The fragment stage takes the two color blocks, the mesh stage the blade block plus the leaning
  // factor that shares the first block's tail.
  uvec4 grassColorParams; // xy = half4(baseColorR, baseColorG, baseColorB, selfShadowFloor), zw = half4(roughness, occlusion, bladeRoundAngleDegrees, leaning)

  uvec4 grassStateParams; // xy = half4(burnedTintR, burnedTintG, burnedTintB, burnedStrength), zw = half4(frozenTintR, frozenTintG, frozenTintB, frozenStrength)

  uvec4 grassBladeParams; // xy = half4(windStrength, windSpeed, heightRandomMinimum, mowedHeightFactor), zw = half4(trampleStrength (0 = trample map off), trampledHeightFactor, trampleWindFactor, unused)

  // Mask map overlays: each tints the ground where any of its mask bits is set, later ones over earlier ones.
  uvec4 maskMapOverlays[4]; // x = mask bits (0 = overlay off), y = unused, zw = half4(red, green, blue, strength), color linear

  // Brush overlay: a texture in polar coordinates round the brush's middle, flowing outwards and glowing on top of the ground
  // where the brush covers it (planet_renderpass.frag).
  uvec4 brushOverlay; // x = texture ID plus one (0 = off), y = flow in texture lengths (float bits), z = intensity (float bits), w = tint (RGBA8, 0 = none: the texture's color as it is, else color * alpha * tint)
  uvec4 brushOverlayShape; // all float bits: x = angular repeats, y = radial fade exponent (0 = no fade), z = core boost (0 = none), w = core radius

  // Brushes besides the selected one, those of others working on the planet at the same time (TpvScene3DPlanet.TData.AddBrush),
  // five uvec4 each, with the same meaning as the selected brush's values above:
  //  [0] float bits: xyz = middle, w = radius (as selected)
  //  [1] xy = half4 color, z = brush index, w = brush rotation in radians (float bits) (as selectedColorBrushIndexBrushRotation)
  //  [2] x = inner radius (float bits, as selectedInnerRadius), y = overlay texture ID plus one (0 = none), z = overlay flow,
  //      w = overlay intensity (float bits) (as brushOverlay)
  //  [3] x = overlay tint (RGBA8), yzw = overlay angular repeats, radial fade exponent, core boost (float bits)
  //  [4] x = overlay core radius (float bits), y = height of the hit as planet-local radius (float bits, 0 = on the
  //      height map surface, as volumeParameters.w), zw = unused
//uvec4 additionalBrushCount; // x = count of brushes
  uvec4 additionalBrushCountWetCapsules; // x = count of brushes, y = unused, zw = device address of the wet capsules of this frame (PlanetWetCapsules, 0 = none)
  uvec4 additionalBrushes[PLANET_MAX_ADDITIONAL_BRUSHES * 5];

  // The cut of the surface by the volume (the render data of TpvScene3DPlanet.TVolumeRender), all zero without volume
  uvec4 volumeCut; // xy = cut mask device address (one bit per square of the fine columns), zw = cut fine squares of each tile device address
  uvec4 volumeCutParameters; // x = fine columns per axis of the cut mask, y = fine columns per square of the meshing grid and axis, zw = ray tracing generations of the cave tiles device address (per generation slot the index ranges and the meshlet pool, see RaytracingPlanetCaveGenerations; 0 without ray tracing)

  // The volume as the frames draw it (the render data of TpvScene3DPlanet.TVolumeRender), all zero without volume
  uvec4 volumeInfoMeshInfo; // xy = volume info of the page mirror device address, zw = mesh info device address (for the grid of the fine columns)
  uvec4 volumePoolLive; // xy = meshlet pool device address, zw = live bits device address (one bit per meshlet of the pool)
  uvec4 volumeParameters; // x = meshlets of the pool, y = normal mode (planet_volume_render.glsl), z = band around a radius in meters (float bits), w = height of the hit of the selected brush as planet-local radius (float bits, 0 = on the height map surface)

  PlanetMaterial materials[16];

  // Great circle arcs drawn on the ground (TpvScene3DPlanet.SetSurfaceArcs), three uvec4 per arc:
  //  [0] xyz = normal of the great circle, w = half width as angle in radians (float bits)
  //  [1] xyz = start plane, the arc begins where dot(start plane, direction) gets positive, w = half2(red, green)
  //  [2] xyz = end plane, the arc ends where dot(end plane, direction) gets negative, w = half2(blue, alpha)
  // Kept at the end, the CPU uploads only the first surfaceArcCount.x arcs.
  uvec4 surfaceArcCount; // x = count of arcs, yzw = unused
  uvec4 surfaceArcs[PLANET_MAX_SURFACE_ARCS * 3];

}
#if defined(USE_PLANET_BUFFER_REFERENCE)
;
#else
planetData;
#endif

#endif