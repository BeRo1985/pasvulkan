#ifndef PLANET_RENDERPASS_GLSL
#define PLANET_RENDERPASS_GLSL

#if !defined(USE_BUFFER_REFERENCE) 
#undef USE_PLANET_BUFFER_REFERENCE
#include "planet_data.glsl"
#endif

#if defined(PLANET_WATER)
layout(push_constant) uniform PushConstants {

  // First uvec4
  uint viewBaseIndex;
  uint countViews;
  uint countAllViews;
  uint countQuadPointsInOneDirection; 
  
  // Second uvec4
  uint resolutionXY;  
  float tessellationFactor; // = factor / referenceMinEdgeSize, for to avoid at least one division in the shader 
  uint tileMapResolution;
  uint flags; // General flags (raytracing, debug, etc.)

  // Third uvec4
  int frameIndex; 
  float time;
#if defined(USE_BUFFER_REFERENCE) 
  PlanetData planetData;
#else
  uvec2 unusedPlanetData; // Ignored in this case  
#endif

  // Fourth uvec4 
  vec4 jitter;

  // Fifth uvec4
  float splashDensity;
  float rainIntensity;
  float gridLODFactor; // Water grid: range of a level in node sizes, see planet_water_grid.glsl
  uint gridMaximumDepth; // Water grid: depth of the finest level
  uvec2 storeysInfo; // Published state of the water intervals
  uvec2 interiorInfo; // Per-view geometry and camera results
  uint interiorStage;
  uint interiorCapacity; // Quad records
  uvec2 waterFalls; // Per-view draw arguments, audio summary and sheets
  float waterFallStep;
  float waterFallGravity;
  
} pushConstants;

#else
layout(push_constant) uniform PushConstants {

  // First uvec4
  uint viewBaseIndex;
  uint countViews;
  uint countQuadPointsInOneDirection; 
  uint countAllViews;
  
  // Second uvec4
  uint resolutionXY;  
  float tessellationFactor; // = factor / referenceMinEdgeSize, for to avoid at least one division in the shader 
  uint timeSeconds; // The current time in seconds
  float timeFractionalSecond; // The current time in fractional seconds

  // Third uvec4 
  int frameIndex; 
  uint flags; // General flags (raytracing, debug, etc.)
#if defined(USE_BUFFER_REFERENCE) 
  PlanetData planetData;
#else
  uvec2 unusedPlanetData; // Ignored in this case  
#endif

  // Fourth uvec4
  vec4 jitter;

  // Fifth uvec4
  vec4 raytracingOffsetConstants; // x: origin, y: floatScale, z: intScale, w: directionScale

  // Sixth uvec4
  float textureLodBias; // log2 bias of the material texture sampling, non-zero only with a temporal upscaler
  float unused0;
  float unused1;
  float unused2;

  // Seventh uvec4: the meshlets of the volume the draw takes (planet_volume_draw.glsl)
  uvec2 volumeList; // the lists of the visible meshlets of the view (planet_volume_cull.comp)
  uint volumeListWhich; // 0 = the main list, 1 = the disocclusion list, 2 = every live meshlet of the pool
  uint volumeCapacity; // the meshlets of the pool, the room of each list

} pushConstants;
#endif // defined(PLANET_WATER)

//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

#if defined(USE_BUFFER_REFERENCE) 
PlanetData planetData = pushConstants.planetData; // For to avoid changing the code below
#endif

#if !defined(PLANET_WATER)
#include "planet_displacement.glsl"
#endif // !defined(PLANET_WATER)

#endif
