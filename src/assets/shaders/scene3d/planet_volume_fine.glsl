#ifndef PLANET_VOLUME_FINE_GLSL
#define PLANET_VOLUME_FINE_GLSL

// The fine field of the volume of a planet at a point, for the meshing (planet_volume_cells.glsl) and for the render
// pass of the planet alike: the fine cell a point lies in on the grid of the fine columns, the normal of a fine sample
// (the stored one of its page, else from the field around it), and the trilinear interpolation over the corners of a
// cell. Both thus take the same fine cell and the same normals for a point.
//
// Requires planet_volume.glsl and planet_volume_mesh.glsl to be included before, and VOLUME_FINE_HEIGHT_MAP defined as
// the height map of the planet (of the type VOLUME_HEIGHT_MAP_TYPE of planet_volume.glsl).

#ifndef CELL_CORNERS
  #define CELL_CORNERS 8
#endif

// A unit normal from its 16 bits (DecodeNormal)
vec3 volumeDecodeNormal(const in uint value){
  vec2 uv = ((vec2(float(value & 0xffu), float((value >> 8u) & 0xffu)) / 255.0) * 2.0) - vec2(1.0);
  vec3 normal = vec3(uv, 1.0 - (abs(uv.x) + abs(uv.y)));
  if(normal.z < 0.0){
    float t = normal.x;
    normal.x = (t >= 0.0) ? (1.0 - abs(normal.y)) : (abs(normal.y) - 1.0);
    normal.y = (normal.y >= 0.0) ? (1.0 - abs(t)) : (abs(t) - 1.0);
  }
  return normalize(normal);
}

// The planet-local gradient of the field at a sample (GetGradient): the differences along the three grid directions
// solved against the planet-local distances to the neighbors; its six neighbors in one loop
vec3 meshSampleGradient(const in ivec3 sampleCoordinate){
  vec3 positions[6];
  float values[6];
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  for(int neighbor = 0; neighbor < 6; neighbor++){
    ivec3 offset = ivec3(0);
    offset[neighbor >> 1] = ((neighbor & 1) == 0) ? 1 : -1;
    positions[neighbor] = volumeSamplePosition(sampleCoordinate + offset);
    values[neighbor] = volumeGetValueCached(VOLUME_FINE_HEIGHT_MAP, sampleCoordinate + offset, cachedPage, cachedEntry);
  }
  vec3 axisX = positions[0] - positions[1];
  vec3 axisY = positions[2] - positions[3];
  vec3 axisZ = positions[4] - positions[5];
  vec3 cross12 = cross(axisY, axisZ);
  vec3 cross20 = cross(axisZ, axisX);
  vec3 cross01 = cross(axisX, axisY);
  float determinant = dot(axisX, cross12);
  return (abs(determinant) < 1e-30) ?
           vec3(0.0) :
           (((cross12 * (values[0] - values[1])) + (cross20 * (values[2] - values[3])) + (cross01 * (values[4] - values[5]))) / determinant);
}

// The normal at a fine sample (SampleNormal): the stored one of its page, else the direction of the gradient of the
// field there, else the direction of its column; with the entry of the page of the last sample kept between the
// calls of a caller (as volumeGetValueCached)
vec3 meshSampleNormal(const in ivec2 columnIn, const in int levelIn, inout ivec3 cachedPage, inout uint cachedEntry){
  ivec2 column = meshCanonicalFineColumn(columnIn);
  int level = clamp(levelIn, 0, volume.countLevels - 1);
  ivec3 page = ivec3(column >> ivec2(VOLUME_PAGE_SHIFT), level >> VOLUME_PAGE_SHIFT);
  if(any(notEqual(page, cachedPage))){
    cachedPage = page;
    cachedEntry = volumeEntry(page);
  }
  uint entry = cachedEntry;
  if(entry >= VOLUME_ENTRY_FIRST_PAGE){
    VolumePage page = VolumePage(volumePageAddress(entry - VOLUME_ENTRY_FIRST_PAGE));
    int index = volumeSampleIndex(ivec3(column & ivec2(VOLUME_PAGE_MASK), level & VOLUME_PAGE_MASK));
    uint word = page.words[VOLUME_PAGE_NORMALS + (index >> 1)];
    return volumeDecodeNormal(((index & 1) == 0) ? (word & 0xffffu) : (word >> 16u));
  }
  vec3 gradient = meshSampleGradient(ivec3(column, level));
  return (length(gradient) > 1e-12) ? normalize(gradient) : volumeColumnDirection(column);
}

// Trilinear between the eight values of a cell at weights within it
float cellTrilinear(const in float values[CELL_CORNERS], const in vec3 weight){
  return (((((values[0] * (1.0 - weight.x)) + (values[1] * weight.x)) * (1.0 - weight.y)) +
           (((values[2] * (1.0 - weight.x)) + (values[3] * weight.x)) * weight.y)) * (1.0 - weight.z)) +
         (((((values[4] * (1.0 - weight.x)) + (values[5] * weight.x)) * (1.0 - weight.y)) +
           (((values[6] * (1.0 - weight.x)) + (values[7] * weight.x)) * weight.y)) * weight.z);
}

// The same for vectors
vec3 cellTrilinearVector(const in vec3 values[CELL_CORNERS], const in vec3 weight){
  return (((((values[0] * (1.0 - weight.x)) + (values[1] * weight.x)) * (1.0 - weight.y)) +
           (((values[2] * (1.0 - weight.x)) + (values[3] * weight.x)) * weight.y)) * (1.0 - weight.z)) +
         (((((values[4] * (1.0 - weight.x)) + (values[5] * weight.x)) * (1.0 - weight.y)) +
           (((values[6] * (1.0 - weight.x)) + (values[7] * weight.x)) * weight.y)) * weight.z);
}

// Tries a square of the fine grid for a direction, keeping the one it lies the least outside of
void meshTryFineSquare(const in MeshSquare candidate, const in vec3 direction, const in vec2 map,
                       inout float bestOutside, inout MeshSquare best, inout vec2 bestUV, inout bool found){
  if(!candidate.valid){
    return;
  }
  vec2 start = candidate.merged ? vec2(0.5) : clamp(map - vec2(candidate.coordinates), vec2(0.0), vec2(1.0));
  vec3 directions[MESH_SQUARE_CORNERS];
  meshSquareDirections(candidate, directions);
  vec2 uv;
  if(!meshInverseBilinear(directions, direction, start, uv)){
    return;
  }
  float outside = max(max(-uv.x, uv.x - 1.0), max(max(-uv.y, uv.y - 1.0), 0.0));
  if(outside < bestOutside){
    bestOutside = outside;
    best = candidate;
    bestUV = clamp(uv, vec2(0.0), vec2(1.0));
    found = true;
  }
}

// The fine cell a point lies in on the grid of the fine columns (LocateFine): the columns of the corners of its
// square, the coordinates within it, the fine level under it with the share towards the next, and the directions of
// the corners of its square. First the square the coordinates of the map put the point in (one of the squares around
// the fine corner nearest in those coordinates, with which the CPU begins); where the point does not lie within it,
// the search of the CPU: the squares around that corner, then those around the corners within two columns of it.
bool meshLocateFine(const in vec3 position, out ivec2 columns[MESH_SQUARE_CORNERS], out vec2 uv, out int level, out float w,
                    out vec3 directions[MESH_SQUARE_CORNERS]){
  // Within the square up to rounding: the CPU takes 1e-9 in double; in float the coordinates within a square are
  // only good to about 1e-6, so a point on an edge between two squares would lie just outside of both and run the
  // whole search for every sample of the fine field
  const float inside = 1e-5;
  vec3 direction = normalize(position);
  meshSelectGrid(true);
  vec2 map = octPlanetUnsignedEncode(direction) * float(meshGridResolution);
  ivec2 lowest = clamp(ivec2(floor(map)), ivec2(0), ivec2(meshGridResolution - 1));
  ivec2 nearest = ivec2(roundEven(map)); // Round of the CPU rounds halves to even
  bool found = false;
  float bestOutside = 1e30;
  MeshSquare best = meshInvalidSquare(ivec2(0));
  uv = vec2(0.0);

  // The rounds of candidates in one loop with one place that tries a square: round -1 the square the coordinates lie
  // in, round 0 the squares around the nearest corner, rounds 1 to 24 those around the corners within two columns of
  // it, in the order of the CPU, while the point lies outside of all so far. The squares around a corner are those
  // with their lowest corner one step down and left of an alias of it, each tried as it comes (one tried twice where
  // aliases share it changes nothing). After round 0 a square the point lies outside of by no more than nearlyInside is
  // the square it lies in but for the rounding of float: a direction at the radius of the planet is good to a few
  // micrometers, a fine square some centimeters wide, so that the coordinates within it are good to about 1e-4 and a
  // point on an edge between squares can lie just outside of all of them; the rounds after that are for points the
  // coordinates of the map put far off (at the folds), and would otherwise run through all of them for such a point.
  const float nearlyInside = 1e-3;
  for(int round = -1; (round < 25) && (bestOutside > inside) && ((round < 1) || (bestOutside > nearlyInside)); round++){
    ivec2 aliases[MESH_MAXIMUM_ALIASES];
    int countCandidates;
    if(round < 0){
      aliases[0] = lowest;
      countCandidates = 1;
    }else{
      int window = (round == 0) ? 12 : ((round <= 12) ? (round - 1) : round);
      countCandidates = meshCornerAliases(meshCornerKey(nearest + ivec2((window % 5) - 2, (window / 5) - 2)), aliases) * 4;
    }
    for(int candidate = 0; candidate < countCandidates; candidate++){
      ivec2 coordinates = (round < 0) ? aliases[0] : (aliases[candidate >> 2] - ivec2(candidate & 1, (candidate >> 1) & 1));
      meshTryFineSquare(meshSquareAt(coordinates), direction, map, bestOutside, best, uv, found);
    }
  }

  for(int corner = 0; corner < MESH_SQUARE_CORNERS; corner++){
    columns[corner] = found ? meshCornerCoordinates(best.corners[corner]) : ivec2(0);
  }
  if(found){
    meshSquareDirections(best, directions);
  }else{
    for(int corner = 0; corner < MESH_SQUARE_CORNERS; corner++){
      directions[corner] = direction;
    }
  }
  meshSelectGrid(false);
  float height = (length(position) - volume.bottomRadius) / volume.levelHeight;
  level = clamp(int(floor(height)), 0, volume.countLevels - 2);
  w = clamp(height - float(level), 0.0, 1.0);
  return found;
}

#endif
