#ifndef PLANET_WATER_GRID_GLSL
#define PLANET_WATER_GRID_GLSL

// Water surface geometry without tessellation. A quadtree over the octahedral map is chosen anew every frame on the GPU
// (planet_water_grid_select.comp), and each chosen node is drawn with a fixed grid of WATER_GRID_SIZE x WATER_GRID_SIZE
// cells, by the vertex path (planet_water_grid.vert, one instance per node) or the mesh path (planet_water.mesh, four
// meshlets per node). Both compute their vertices here, so they give the same surface.
//
// Level of detail as in CDLOD: a node at a level whose cells are 2^lod of the finest cells is used up to the distance
// lodRange0 * 2^lod, and towards the end of that range its odd grid points glide onto the grid of the next coarser level.
// The glide depends only on where a point is, so two nodes meet without cracks: the finer one has glided fully where
// the coarser one begins. Grid points are counted in whole cells of the finest level, so that the points two nodes
// share come out bit for bit the same.
//
// The outer edges of the octahedral map are folds: the point (0, v) is the point (0, 1 - v), and so on. Gliding along
// such an edge would go the opposite way on its two sides, so there an odd point keeps its place and takes the height
// of the coarser grid instead, the mean of its two neighbours along the edge.
//
// Requires octahedral.glsl, and before including this file:
//   WATER_GRID_SET, WATER_GRID_NODES_BINDING, WATER_GRID_STATE_BINDING: where the two buffers are bound
//   WATER_GRID_WRITABLE: defined in the shader that writes them (the selection), left undefined everywhere else

#define WATER_GRID_SIZE 16u // Cells per node side; must match TpvScene3DPlanet.WaterGridSize
#define WATER_GRID_ROOT_NODES 8u // Root nodes per side of the map; must match TpvScene3DPlanet.WaterGridRootNodes
//#define WATER_GRID_MAX_NODES (wiHasGeometry() ? 65536u : 32768u)
#define WATER_GRID_MAX_NODES waterGridMaxNodes()
#define WATER_GRID_MORPH_START 0.75 // Share of a level's range where its points begin to glide
#define WATER_GRID_MORPH_END 0.95 // Share of a level's range where they have glided fully

#ifdef WATER_GRID_WRITABLE
  #define WATER_GRID_ACCESS coherent
#else
  #define WATER_GRID_ACCESS readonly
#endif

uint waterGridMaxNodes(){
#ifdef PLANET_WATER_INTERIOR_GLSL
  if(wiHasGeometry()){
    uint axis = WATER_GRID_ROOT_NODES << pushConstants.gridMaximumDepth;
    return max(65536u, axis * axis);
  }
#endif
  return 32768u;
}

// The chosen nodes, followed by the two work lists of the selection
layout(set = WATER_GRID_SET, binding = WATER_GRID_NODES_BINDING, std430) WATER_GRID_ACCESS buffer WaterGridNodes {
  uint nodes[]; // Depth in bits 24..31, y in bits 12..23, x in bits 0..11
} waterGridNodes;

// Keep the ordinary descriptor unchanged. Only planets with a second
// surface can force a complete refinement and need the extra capacity.
#ifdef PLANET_WATER_INTERIOR_GLSL
layout(buffer_reference, std430, buffer_reference_align = 4) WATER_GRID_ACCESS buffer WaterGridInterior {
  uint words[];
};

uint waterGridListOffset(){
  uint axis = WATER_GRID_ROOT_NODES << pushConstants.gridMaximumDepth;
  return wiHeader + 6u * axis * axis + 8u * pushConstants.interiorCapacity;
}

WaterGridInterior waterGridInteriorLists(){
#ifdef USE_INT64
  return WaterGridInterior(packUint2x32(pushConstants.interiorInfo));
#else
  return WaterGridInterior(pushConstants.interiorInfo);
#endif
}
#endif

uint waterGridRead(uint index){
#ifdef PLANET_WATER_INTERIOR_GLSL
  if(wiHasGeometry()){
    return waterGridInteriorLists().words[waterGridListOffset() + index];
  }
#endif
  return waterGridNodes.nodes[index];
}

#ifdef WATER_GRID_WRITABLE
void waterGridWrite(uint index, uint node){
  if(wiHasGeometry()){
    WaterGridInterior lists = waterGridInteriorLists();
    lists.words[waterGridListOffset() + index] = node;
  }else{
    waterGridNodes.nodes[index] = node;
  }
}
#endif

// The indirect arguments of both paths, followed by what the selection measured for the drawing
layout(set = WATER_GRID_SET, binding = WATER_GRID_STATE_BINDING, std430) WATER_GRID_ACCESS buffer WaterGridState {
  // VkDrawIndexedIndirectCommand of the vertex path
  uint indexCount;
  uint instanceCount;
  uint firstIndex;
  int vertexOffset;
  uint firstInstance;
  uint unused0;
  uint unused1;
  uint unused2;
  // VkDrawMeshTasksIndirectCommandEXT of the mesh path
  uint taskCountX;
  uint taskCountY;
  uint taskCountZ;
  uint unused3;
  vec4 cameraPositionReferenceRadius; // xyz = camera in planet space, w = radius at which distances are measured
  vec4 lodParameters; // x = range of the finest level, y = morph start share, z = morph end share, w = unused
  uint maximumDepth; // Depth of the finest level, where a cell is a cell of the water map
  uint underWater; // 1 = the camera is under the water surface, nothing is drawn then; 2 = at the surface, the water line cuts the lens
  uint countNodes;
  uint overflow; // 1 = the node list or a work list was full
} waterGridState;

uint waterGridEncodeNode(const in uint depth, const in uvec2 xy){
  return (depth << 24u) | (xy.y << 12u) | xy.x;
}

uint waterGridNodeDepth(const in uint node){
  return node >> 24u;
}

uvec2 waterGridNodeXY(const in uint node){
  return uvec2(node & 0xfffu, (node >> 12u) & 0xfffu);
}

// A grid point of a node, as the map coordinate it ends up at after gliding
struct WaterGridVertex {
  vec2 uv;
  float morph; // 0 = at its own place, 1 = fully on the grid of the next coarser level
  bool heightMorph; // An odd point on a fold of the map, which keeps its place and blends its height instead
  vec2 neighbourUV0; // Its two neighbours along the fold, for the blended height
  vec2 neighbourUV1;
  uint cellStep; // Finest cells, which are texels of the water map, per cell of its level of detail
};

#ifdef PLANET_WATER_INTERIOR_GLSL
// A point may stay on its fine lattice only when all parent patches that
// touch it split. On the outside of that ring the ordinary glide still
// joins the coarser node, with the same decision on both sides of a fold.
bool waterGridPinned(uint depth, uvec2 coord, uint shift){
  if((depth == 0u) || !wiHasGeometry()){
    return false;
  }
  ivec2 first = (ivec2(coord) - 1) >> int(shift + 5u);
  ivec2 last = ivec2(coord) >> int(shift + 5u);
  ivec2 size = ivec2(WATER_GRID_ROOT_NODES << (depth - 1u));
  for(int y = first.y; y <= last.y; y++){
    for(int x = first.x; x <= last.x; x++){
      uvec2 parent = uvec2(wrapOctahedralTexelCoordinates(ivec2(x, y), size));
      if((wiNode(depth - 1u, parent) & wiSplit) == 0u){
        return false;
      }
    }
  }
  return true;
}
#endif

WaterGridVertex waterGridGetVertex(const in uint node, const in uvec2 gridPoint){

  WaterGridVertex vertex;

  uint depth = waterGridNodeDepth(node);
  uint maximumDepth = waterGridState.maximumDepth;
  uint shift = maximumDepth - min(depth, maximumDepth); // The level of detail: a cell is 2^shift finest cells
  uint cellStep = 1u << shift;
  uint totalCells = (WATER_GRID_ROOT_NODES * WATER_GRID_SIZE) << maximumDepth;
  float inverseTotalCells = 1.0 / float(totalCells);

  uvec2 coord = ((waterGridNodeXY(node) * WATER_GRID_SIZE) + gridPoint) << shift;
  vec2 uv = vec2(coord) * inverseTotalCells;

  // The glide, from the distance of the point at its own place
  vec3 cameraPosition = waterGridState.cameraPositionReferenceRadius.xyz;
  float referenceRadius = waterGridState.cameraPositionReferenceRadius.w;
  float pointDistance = distance(octPlanetUnsignedDecode(uv) * referenceRadius, cameraPosition);
  float range = waterGridState.lodParameters.x * float(cellStep);
  float morphStart = range * waterGridState.lodParameters.y;
  float morphEnd = range * waterGridState.lodParameters.z;
  vertex.morph = (depth > 0u) ? clamp((pointDistance - morphStart) / max(morphEnd - morphStart, 1e-6), 0.0, 1.0) : 0.0;
#ifdef PLANET_WATER_INTERIOR_GLSL
  if((vertex.morph > 0.0) && waterGridPinned(depth, coord, shift)){
    vertex.morph = 0.0;
  }
#endif

  uvec2 odd = gridPoint & uvec2(1u);
  bvec2 onFold = bvec2((coord.x == 0u) || (coord.x == totalCells), (coord.y == 0u) || (coord.y == totalCells));

  vertex.heightMorph = false;
  vertex.neighbourUV0 = uv;
  vertex.neighbourUV1 = uv;
  vertex.cellStep = cellStep;

  if(vertex.morph > 0.0){
    if(onFold.x && (odd.y != 0u)){
      // On a fold running along v: the point stays, its neighbours along v give the height
      vertex.heightMorph = true;
      vertex.neighbourUV0 = vec2(coord.x, coord.y - cellStep) * inverseTotalCells;
      vertex.neighbourUV1 = vec2(coord.x, coord.y + cellStep) * inverseTotalCells;
    }else if(onFold.y && (odd.x != 0u)){
      vertex.heightMorph = true;
      vertex.neighbourUV0 = vec2(coord.x - cellStep, coord.y) * inverseTotalCells;
      vertex.neighbourUV1 = vec2(coord.x + cellStep, coord.y) * inverseTotalCells;
    }else{
      // Inside the map: odd points glide to the even point below them, in whole finest cells
      uv = (vec2(coord) - (vec2(odd) * (vertex.morph * float(cellStep)))) * inverseTotalCells;
    }
  }

  vertex.uv = uv;

  return vertex;

}

#ifdef PLANET_WATER_GLSL

// waterGridWaveHeight and waterGridSurfaceRadius live in planet_water.glsl, since the underwater pass needs them as well
/*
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
*/

// The search radius in texels of the water map for the shore rule of waterGridPointSurface. It grows with the glide,
// so that a finer node, where it has glided fully onto the coarser grid, searches as far as the coarser node beside it
// where that one begins: cellStep * 2 - 1 on both sides, and the two give the same heights for the points they share.
// Zero at the finest level without glide, which then keeps the plain values of its texels.
float waterGridSearchRadius(const in WaterGridVertex vertex){
  return (float(vertex.cellStep) * (1.0 + vertex.morph)) - 1.0;
}

// The surface and the drawing values (see getWaterDrawData in planet_water.glsl) of the point at uv. x = surface
// radius, y = water column (0 = dry).
//
// The bake gives a dry texel beside water the shore value and a dry texel without wet neighbours the value that hides
// every triangle it belongs to, which is right for triangles of one texel. A cell of a coarser level spans several
// texels, its points mostly miss the shore band of one texel, and so a coarse triangle that lay half in a lake was
// hidden as a whole, which tore triangle holes into the shore from some distance on. A dry point without wet
// neighbours therefore looks around within the search radius, and where there is water there, it becomes a shore
// point by the rule of the bake, only over its cell instead of over the eight neighbours of a texel: the shore value,
// and the mean level of the wet texels found, but never above its own ground, so that the surface runs on level
// under the shore, where the ground hides it.
//
// The procedural waves move the wet points, but a shore point is dry, and so it stayed at the level without waves.
// Where the water is deep right up to the shore, the wet point sank or rose with the waves while the shore point
// beside it did not, and every shore triangle became a wedge, which tore the shore into triangle teeth again. A shore
// point, of the bake or of the search, therefore gets the waves as well, faded in by the mean column of the wet
// points around it, so that it moves with its wet neighbours.
vec2 waterGridPointSurface(const in vec2 uv, const in float searchRadius, out vec2 drawData){
  vec3 sphereNormal = octPlanetUnsignedDecode(uv);
  vec2 surface = waterGridSurfaceRadius(sphereNormal);
  drawData = getWaterDrawData(sphereNormal, surface.y);
  const uint flags = PLANET_WATER_FLAG_NEIGHBOUR_LEVEL | PLANET_WATER_FLAG_BAKED_SURFACE_LEVEL;
  if((planetData.flagsResolutions.x & flags) == flags){
    const ivec2 size = textureSize(uPlanetTextures[PLANET_TEXTURE_WATERDRAWMAP], 0).xy;
    const ivec2 centerTexel = ivec2(floor((uv * vec2(size)) + vec2(0.5)));
    float shoreColumn = 0.0; // The mean column of the wet points around a shore point, 0 for any other point
    if((searchRadius >= 0.5) && (drawData.x < 0.0)){
      const float sampleSpacing = searchRadius * 0.5; // 5 x 5 samples over -searchRadius .. +searchRadius
      float levelSum = 0.0;
      float columnSum = 0.0;
      float levelCount = 0.0;
#ifdef WATER_COMPACT_STENCIL
      [[dont_unroll]] for(int sampleY = -2; sampleY <= 2; sampleY++){
        [[dont_unroll]] for(int sampleX = -2; sampleX <= 2; sampleX++){
#else
      [[unroll]] for(int sampleY = -2; sampleY <= 2; sampleY++){
        [[unroll]] for(int sampleX = -2; sampleX <= 2; sampleX++){
#endif
          const ivec2 texel = wrapOctahedralTexelCoordinates(clamp(centerTexel + ivec2(round(vec2(sampleX, sampleY) * sampleSpacing)), ivec2(0), size), size);
          const float sampleColumn = texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERDRAWMAP], texel, 0).x;
          if(sampleColumn > 0.005){ // Wet, as the bake counts it
            levelSum += texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERLEVELMAP], texel, 0).x;
            columnSum += sampleColumn;
            levelCount += 1.0;
          }
        }
      }
      if(levelCount > 0.0){
        surface.x = min(surface.x, levelSum / levelCount);
        drawData = vec2(0.004, 0.0);
        shoreColumn = columnSum / levelCount;
      }
    }else if((drawData.x >= 0.0) && (surface.y <= 1e-6)){
      // A shore point of the bake: a dry texel beside water, whose drawing value is the shore value, and whose
      // eight neighbours hold the wet points it takes its level from
      float columnSum = 0.0;
      float columnCount = 0.0;
#ifdef WATER_COMPACT_STENCIL
      [[dont_unroll]] for(int sampleY = -1; sampleY <= 1; sampleY++){
        [[dont_unroll]] for(int sampleX = -1; sampleX <= 1; sampleX++){
#else
      [[unroll]] for(int sampleY = -1; sampleY <= 1; sampleY++){
        [[unroll]] for(int sampleX = -1; sampleX <= 1; sampleX++){
#endif
          const ivec2 texel = wrapOctahedralTexelCoordinates(clamp(centerTexel + ivec2(sampleX, sampleY), ivec2(0), size), size);
          const float sampleColumn = texelFetch(uPlanetTextures[PLANET_TEXTURE_WATERDRAWMAP], texel, 0).x;
          if(sampleColumn > 0.005){ // Wet, as the bake counts it
            columnSum += sampleColumn;
            columnCount += 1.0;
          }
        }
      }
      if(columnCount > 0.0){
        shoreColumn = columnSum / columnCount;
      }
    }
#if !PLANET_WATER_DISABLE_PROCEDURAL_HEIGHT
    if(shoreColumn > 0.0){
      float waveHeight = waterGridWaveHeight(sphereNormal, surface.x, shoreColumn);
      if(waveHeight != 0.0){
        surface.x = clamp(surface.x + waveHeight, planetData.bottomRadiusTopRadiusHeightMapScale.x * 0.5, planetData.bottomRadiusTopRadiusHeightMapScale.y);
      }
    }
#endif
  }
  return surface;
}

// Where a grid point ends up: its direction from the planet centre, its surface radius, with the blended height of a
// point on a fold, and its drawing values. x = surface radius, y = water column (0 = dry).
vec2 waterGridVertexSurface(const in WaterGridVertex vertex, out vec3 sphereNormal, out vec2 drawData){
  sphereNormal = octPlanetUnsignedDecode(vertex.uv);
  const float searchRadius = waterGridSearchRadius(vertex);
#ifdef WATER_COMPACT_STENCIL
  // A morph needs both coarse radii. All three positions use exactly
  // the same search and wave rules, so keep one copy of that stencil.
  vec2 surface = vec2(0.0);
  float firstRadius = 0.0;
  [[dont_unroll]] for(int i = 0; i < (vertex.heightMorph ? 3 : 1); i++){
    vec2 uv = (i == 0) ? vertex.uv : ((i == 1) ? vertex.neighbourUV0 : vertex.neighbourUV1);
    vec2 draw;
    vec2 point = waterGridPointSurface(uv, searchRadius, draw);
    if(i == 0){
      surface = point;
      drawData = draw;
    }else if(i == 1){
      firstRadius = point.x;
    }else{
      surface.x = mix(surface.x, (firstRadius + point.x) * 0.5, vertex.morph);
    }
  }
#else
  vec2 surface = waterGridPointSurface(vertex.uv, searchRadius, drawData);
  if(vertex.heightMorph){
    vec2 neighbourDrawData;
    float coarseRadius = (waterGridPointSurface(vertex.neighbourUV0, searchRadius, neighbourDrawData).x +
                          waterGridPointSurface(vertex.neighbourUV1, searchRadius, neighbourDrawData).x) * 0.5;
    surface.x = mix(surface.x, coarseRadius, vertex.morph);
  }
#endif
  return surface;
}

#endif

#endif
