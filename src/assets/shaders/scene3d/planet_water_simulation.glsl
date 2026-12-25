#ifndef PLANET_WATER_SIMULATION_GLSL
#define PLANET_WATER_SIMULATION_GLSL

#extension GL_GOOGLE_include_directive : enable

#define USE_BUFFER_REFERENCE
#include "bufferreference_definitions.glsl"

#undef USE_COMPACT_FLOW // don't work correctly yet, so disabled for now

layout(push_constant) uniform PushConstants {

  float attenuation; // The attenuation factor for the water flow, used to scale the water flow based on the height difference
  float strength; // The strength of the water flow, used to scale the water flow based on the height difference
  float minTotalFlow; // The minimum total flow, used to prevent the water flow from being too low
  float initialWaterLevel; // The initial water level, used to set the initial water height in the simulation     

  float pipeLengthSquared; // The squared length of the pipe, used to calculate the water flow based on the height difference
  float crossSectionalPipeArea; // The cross-sectional area of the pipe, used to calculate the water flow based on the height difference
  float gravity; // The gravitational acceleration, used to calculate the water flow based on the height difference
  float evaporation; // The evaporation rate, used to calculate the evaporation based on the water height   
  
  float evaporationHeightCoefficient; // The coefficient for the evaporation height, used to calculate the evaporation based on the water height (not in the original paper, but added for more controllable evaporation in game-related scenarios)
  float compensationFactor; // The compensation factor for the
  float bottomRadius; // The radius of the bottom of the planet height map
  float topRadius; // The radius of the top of the planet height map
  
  float deltaTime; // The time step in seconds, used to scale the simulation time
  float rainIntensity; // The rain intensity, used to scale the rain map values
  float scale; // The scale of the noise, used to scale the noise values for the rain fall noise 
  float timeScale; // The time scale for the rain fall simulation, used to scale the time step
  
  uint planetHeightMapResolution; // The resolution of the planet height map, used to calculate the indices for the height map  
  uint waterHeightMapResolution; // The resolution of the water height map, used to calculate the indices for the water height map
  uint waterHeightMapBorder; // The border size for the water height map, so that the solver does not need to handle the border cases of a octahedral map
  uint precipitationAtmosphereMapResolution; // The resolution of the precipitation atmosphere map

  uint precipitationAtmosphereMapShift; // The shift for the precipitation atmosphere map relative to the water height map
  uint frameIndex; // The current frame index, used for random number generation
  uint metricCompensationEnabled; // Non-zero enables the metric aware octahedral compensation via the baked WaterMetricMap
  uint tileMode; // 0 = whole map, 1 = the blocks of the tiles in the compute list (indirect dispatch), 2 = the border cells of the flow map alone (outflow pass), see planet_water_tiles.glsl
  uint tileResolution; // Tiles per axis

  float tileFlowActivity; // Weight of the net flow in the activity measure of the tiled mode, 0 = the height change alone
  uint countBodies; // Body slots in use, 0 = no bodies in the water, see planet_water_bodies.glsl
  uint levelStage; // Stage of the levelling of standing water, see planet_water_simulation_level.comp
  float flowActivity; // Activity given to visibly running water, so that it keeps its tile awake, 0 = off (water height pass)
  float cellSize; // Mean edge length of a cell in metres
  uvec2 storeysInfo; // Address of the current water state, zero on a map without storeys

} pushConstants;

#include "planet_water_simulation_storeys.glsl"

uint waterHeightMapResolutionWithBorder = pushConstants.waterHeightMapResolution + (pushConstants.waterHeightMapBorder * 2);

#ifdef USE_HEIGHTMAP_BUFFER
// For Non-NVIDIA GPUs where VK_SHARING_MODE_CONCURRENT on images costs performance, where the planet height map is hold in an additional buffer
// and the height map is read from the buffer instead of the image. Costs more memory, but is faster on those GPUs. It must be a complete copy of the
// planet height map, because the actual height map is also used  at the rendering pass for the planet at the same time, so we need to have a copy of 
// it in form of a buffer for the simulation pass for to be able to work it in parallel with the rendering pass. 
layout(set = 0, binding = 0) readonly buffer InPlanetHeightMap {
  float values[];
} inPlanetHeightMap;
#else
// For NVIDIA GPUs where VK_SHARING_MODE_CONCURRENT on images is practically free. And we can save the ownershiip transfer overhead by using
// the image directly.
layout(set = 0, binding = 0) uniform sampler2D uPlanetHeightmap;
#endif

#if 0
#define _float float16_t
#define _vec4 f16vec4
#else
#define _float float
#ifdef USE_FP16
#define _vec4 f16vec4
#else
#define _vec4 vec4
#endif
#endif

#ifdef WATER_STOREYS_COUPLE
// The storey pass mirrors its open columns into both maps, including the input of the next surface step.
layout(set = 0, binding = 1, std430) coherent buffer InWaterHeightMap {
#else
layout(set = 0, binding = 1, std430) readonly buffer InWaterHeightMap {
#endif
  _float values[];
} inWaterHeightMap;

layout(set = 0, binding = 2, std430) writeonly buffer OutWaterHeightMap {
  _float values[];
} outWaterHeightMap;

#ifdef READONLY_WATERFLOW
layout(set = 0, binding = 3, std430) readonly buffer WaterFlowMap {
  _vec4 values[];
} waterFlowMap;
#else
layout(set = 0, binding = 3, std430) coherent buffer WaterFlowMap {
  _vec4 values[];
} waterFlowMap;
#endif

layout(set = 0, binding = 4, std430) coherent buffer WaterMaxHeightDifference {
  uint values[]; // one slot per workgroup: planet_water_simulation_waterheight.comp writes its per workgroup height difference maximum here without any atomic; planet_water_maxabsdiff_reduce.comp reduces the whole array to the single global maximum afterwards
} waterMaxHeightDifference;

layout(set = 0, binding = 5, std430) buffer PrecipitationAtmosphereMap {
  _float values[];
} precipitationAtmosphereMap;

// Static octahedral metric field for the metric aware compensation, baked once per resolution by
// planet_water_metric_bake.comp. Flat float array with a stride of five values per texel, same resolution and
// octahedral addressing as the water height map. Only read when pushConstants.metricCompensationEnabled is set.
layout(set = 0, binding = 6, std430) readonly buffer WaterMetricMap {
  float values[]; // Five factors per texel: areaScale, kEast, kSouth, kWest, kNorth
} waterMetricMap;

// Tile state and tile lists of the tiled mode, see planet_water_tiles.glsl. Only read when pushConstants.tileMode
// is not zero.
layout(set = 0, binding = 7, std430) readonly buffer WaterTileStates {
  uint values[]; // countTiles awake/calm words, then countTiles computed flags
} waterTileStates;

layout(set = 0, binding = 8, std430) readonly buffer WaterTileLists {
  uint values[]; // Header of four counters, then the compute, leave and update lists
} waterTileLists;

#define OCTAHEDRAL_WRAP_INSIDE_FAST_PATH // see wrapOctahedralTexelCoordinates in octahedral.glsl
#include "pcg.glsl"

#include "octahedral.glsl"
#include "octahedralmap.glsl"
#include "planet_water_tiles.glsl"

// Whether the tile of a texel, which may lie outside the map, is computed in the current frame. A cell next to a
// tile that is not computed treats the edge towards it as a wall.
bool waterTileComputedAt(const in ivec2 realPosition){
  const uint countTiles = pushConstants.tileResolution * pushConstants.tileResolution;
  return waterTileStates.values[countTiles + waterTileIndexOfTexel(realPosition, int(pushConstants.waterHeightMapResolution), pushConstants.tileResolution)] != 0u;
}

// Whether a workgroup of the tiled mode has a block of the compute list at all: the dispatch runs in rows of tiles
// (see WATER_TILE_GROUP), and the last row can have workgroups beyond the listed blocks
bool waterTileComputeGroupListed(){
  return WATER_TILE_GROUP < (waterTileLists.values[WATER_TILE_LIST_COMPUTE] * WATER_TILE_BLOCKS);
}

// Origin of the block a workgroup of the tiled mode works on, from the compute list
ivec2 waterTileComputeBlockOrigin(){
  const uint countTiles = pushConstants.tileResolution * pushConstants.tileResolution;
  const uint tileIndex = waterTileLists.values[waterTileListOffset(WATER_TILE_LIST_COMPUTE, countTiles) + (WATER_TILE_GROUP / WATER_TILE_BLOCKS)];
  return waterTileBlockOrigin(tileIndex, WATER_TILE_GROUP % WATER_TILE_BLOCKS, pushConstants.tileResolution);
}

vec2 texelSize = 1.0 / vec2(pushConstants.waterHeightMapResolution);

// Radius of the terrain at a texel of the water map, which must lie inside the map, index being its linear index
float readWaterSimulationTerrainRadius(const in ivec2 p, const in uint index){
  return mix(
    pushConstants.bottomRadius,
    pushConstants.topRadius,
#ifdef USE_HEIGHTMAP_BUFFER
    // When using the height map buffer, we can just use the index directly, since in this case the height map has the same resolution as
    // the water height map as fixed constraint for to avoid the need for interpolation.
    inPlanetHeightMap.values[index]
#else
    (pushConstants.planetHeightMapResolution == pushConstants.waterHeightMapResolution)
      ? texelFetch(uPlanetHeightmap, p, 0).x // When the planet height map resolution is the same as the water height map resolution, we can just use texelFetch.
      : texturePlanetOctahedralMap(uPlanetHeightmap, (vec2(p) + vec2(0.5)) * texelSize).x // Otherwise we need to use interpolation.
#endif
  );
}

#include "planet_water_bodies.glsl"
#include "planet_water_drivers.glsl"

uint getIndex(ivec2 position){
  const ivec2 intPosition = wrapOctahedralTexelCoordinates(ivec2(position), ivec2(pushConstants.waterHeightMapResolution));  
  return (intPosition.y * pushConstants.waterHeightMapResolution) + intPosition.x;
}

uint getFlowMapIndex(ivec2 position){
  position = (((position + ivec2(int(pushConstants.waterHeightMapBorder))) % ivec2(int(waterHeightMapResolutionWithBorder))) + ivec2(int(waterHeightMapResolutionWithBorder))) % ivec2(int(waterHeightMapResolutionWithBorder));
  return (position.y * waterHeightMapResolutionWithBorder) + position.x;
}

// Baked octahedral metric factors for a texel, used by the metric aware compensation.
struct WaterMetric {
  float areaScale; // Relative cell area, used as an extra divisor in the water height update
  vec4 conductance; // Relative edge conductance per direction, order East, South, West, North
};

WaterMetric getWaterMetric(ivec2 position){
  const uint base = getIndex(position) * 5u;
  WaterMetric metric;
  metric.areaScale = waterMetricMap.values[base + 0u];
  metric.conductance = vec4(waterMetricMap.values[base + 1u],
                            waterMetricMap.values[base + 2u],
                            waterMetricMap.values[base + 3u],
                            waterMetricMap.values[base + 4u]);
  return metric;
}

#endif
