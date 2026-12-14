#ifndef PLANET_VOLUME_CELLS_GLSL
#define PLANET_VOLUME_CELLS_GLSL

// The cells of the meshing of the volume of a planet on the GPU and their vertices, the twin of the cells of
// PasVulkan.Scene3D.Planet.VolumeMesh.pas: a cell of a square between two levels of the grid with the values of the
// field at its corners, its crossed edges grouped into the sheets of the surface within it (keeping or joining the
// earth corners of a face crossed four times, see JoinedFace), the crossings along its edges, and per group the point
// of least quadratic error over the crossings and the gradients there, bounded to the cell and moved onto the surface
// of the fine field where the CPU does so. A cell of a physically sampled square takes the fine field at the points
// of its own map, located on the grid of the fine columns.
//
// Computed in float where the CPU computes in double. The derivative of the map of a cell, which the CPU takes by
// central differences over a thousandth of the cell, is taken in closed form here (for the spread of the gradients in
// planet-local space and for the gradient of a physically sampled cell), as that difference loses a few percent in
// float a hundred meters from the center of the planet; the map is smooth, so both agree. The gradient of the fine
// field is taken by the central differences of the CPU over a fiftieth of a level (whose step float keeps to a few
// thousandths), as a closed form takes the slope of one fine cell where the differences of the CPU straddle two.
//
// The driver inlines every function at every call, so that a heavy function called at several places multiplies the
// code (and with it the registers, the spills to scratch memory and the time to compile). Every heavy function is
// therefore called at one place per pass: what the CPU does at several places runs as a loop over one call here (the
// values along an edge with the gradient at its crossing, the samples of a gradient, the double faces of a cell and
// of its neighbor, the samples of the fine field while moving a vertex onto the fine surface together with its
// normal), with the same results.
//
// Requires planet_volume.glsl and planet_volume_mesh.glsl to be included before, and the height map of the planet as
// uTextureHeightMap. Works on the grid of the meshing (meshSelectGrid(false)); the location on the grid of the fine
// columns selects that grid itself and the grid of the meshing again afterwards.

#define CELL_CORNERS 8
#define CELL_EDGES 12
#define CELL_FACES 6
#define CELL_FACE_CORNERS 4
#define CELL_NEWTON_STEPS 4
#define CELL_EIGENVALUE_CUT 0.1
#define CELL_MAXIMUM_INCIDENT 32
#define CELL_MAXIMUM_VERTICES 4
#define CELL_NO_VERTEX 15

// The corners of each edge (corner = x + 2y + 4z) and the edges of each face (face = 2 * axis + side)
const ivec2 cellEdgeCorners[CELL_EDGES] = ivec2[CELL_EDGES](ivec2(0, 1), ivec2(2, 3), ivec2(4, 5), ivec2(6, 7),
                                                            ivec2(0, 2), ivec2(1, 3), ivec2(4, 6), ivec2(5, 7),
                                                            ivec2(0, 4), ivec2(1, 5), ivec2(2, 6), ivec2(3, 7));
const int cellFaceEdges[CELL_FACES * 4] = int[CELL_FACES * 4](4, 6, 8, 10,
                                                              5, 7, 9, 11,
                                                              0, 2, 8, 9,
                                                              1, 3, 10, 11,
                                                              0, 1, 4, 5,
                                                              2, 3, 6, 7);

// A cell: its square, its level of cells, whether it is sampled physically, the values of the field at its corners,
// the directions of the corners of its square and the radii of its bottom and its top
struct MeshCell {
  MeshSquare square;
  int z;
  bool physical;
  float values[CELL_CORNERS];
  vec3 directions[MESH_SQUARE_CORNERS];
  float radiusBelow;
  float radiusAbove;
};

// The vertices of a cell: per group of crossed edges its point of least error in cell coordinates, whether it is to
// be moved onto the surface of the fine field, and the lowest edge of the group (the component of its key), and per
// edge the index of the vertex of its group (CELL_NO_VERTEX for an edge not crossed). Its position and its normal
// follow from these (meshFinishCellVertex), in a pass of their own.
struct MeshCellVertices {
  int count;
  vec3 solutions[CELL_MAXIMUM_VERTICES];
  bool project[CELL_MAXIMUM_VERTICES];
  int components[CELL_MAXIMUM_VERTICES];
  int edgeVertices[CELL_EDGES];
  uint crossedEdges; // a bit per crossed edge
  int joinedFace;    // -1 for none
};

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
    values[neighbor] = volumeGetValueCached(uTextureHeightMap, sampleCoordinate + offset, cachedPage, cachedEntry);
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

// Whether a face of a cell holds a corner of it, and whether an edge touches a corner
bool cellFaceHolds(const in int face, const in int corner){
  return ((corner >> (face >> 1)) & 1) == (face & 1);
}
bool cellEdgeTouches(const in int edge, const in int corner){
  return (cellEdgeCorners[edge].x == corner) || (cellEdgeCorners[edge].y == corner);
}

// The cell of a square at a level of cells (CellAt), with the values of the field at its corners (CornerValue: the
// fine sample of the corner, the same for every cell that has it)
MeshCell meshCellAt(const in MeshSquare square, const in int z){
  MeshCell cell;
  cell.square = square;
  cell.z = z;
  cell.physical = square.physical && ((mesh.flags & MESH_FLAG_PHYSICAL_SAMPLING) != 0u);
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  for(int corner = 0; corner < CELL_CORNERS; corner++){
    uint cornerKey = square.corners[corner & 3];
    ivec2 cornerCoordinates = ivec2(int(cornerKey % uint(mesh.resolution)), int(cornerKey / uint(mesh.resolution)));
    cell.values[corner] = volumeGetValueCached(uTextureHeightMap, ivec3(cornerCoordinates * mesh.step, (z + (corner >> 2)) * mesh.step),
                                               cachedPage, cachedEntry);
  }
  meshSquareDirections(square, cell.directions);
  cell.radiusBelow = volumeLevelRadius(z * mesh.step);
  cell.radiusAbove = volumeLevelRadius((z + 1) * mesh.step);
  return cell;
}

// The cell of a square at a level of cells with the values of its corners already known (worked out by meshCellAt
// before and kept in the work buffer)
MeshCell meshCellWithValues(const in MeshSquare square, const in int z, const in vec4 valuesLow, const in vec4 valuesHigh){
  MeshCell cell;
  cell.square = square;
  cell.z = z;
  cell.physical = square.physical && ((mesh.flags & MESH_FLAG_PHYSICAL_SAMPLING) != 0u);
  cell.values = float[CELL_CORNERS](valuesLow.x, valuesLow.y, valuesLow.z, valuesLow.w,
                                    valuesHigh.x, valuesHigh.y, valuesHigh.z, valuesHigh.w);
  meshSquareDirections(square, cell.directions);
  cell.radiusBelow = volumeLevelRadius(z * mesh.step);
  cell.radiusAbove = volumeLevelRadius((z + 1) * mesh.step);
  return cell;
}

// The sample of a corner of a cell as its corner key and its level of the grid (SampleKey)
uvec2 cellSample(const in MeshCell cell, const in int corner){
  return uvec2(cell.square.corners[corner & 3], uint(cell.z + (corner >> 2)));
}

// The key of a cell as its square key and its level of cells (CellKey); ordered as the CPU orders them
uvec2 cellKey(const in MeshCell cell){
  return uvec2(cell.square.key, uint(cell.z));
}
bool cellKeyLess(const in uvec2 a, const in uvec2 b){
  return (a.x < b.x) || ((a.x == b.x) && (a.y < b.y));
}

// The root of the group of an edge
int cellFindGroup(const in int groups[CELL_EDGES], const in int edge){
  int root = edge;
  for(int guard = 0; (guard < CELL_EDGES) && (groups[root] != root); guard++){
    root = groups[root];
  }
  return root;
}

// The crossed edges of a cell by the values of its corners, grouped into the sheets of the surface within the cell
// (GroupCrossedEdges)
void cellGroupCrossedEdges(const in float values[CELL_CORNERS], const in int joinedFace, out bool crossed[CELL_EDGES], out int groups[CELL_EDGES]){
  for(int edge = 0; edge < CELL_EDGES; edge++){
    groups[edge] = edge;
    crossed[edge] = (values[cellEdgeCorners[edge].x] < 0.0) != (values[cellEdgeCorners[edge].y] < 0.0);
  }
  for(int face = 0; face < CELL_FACES; face++){
    int countPoints = 0;
    for(int side = 0; side < 4; side++){
      if(crossed[cellFaceEdges[(face * 4) + side]]){
        countPoints++;
      }
    }
    // A face crossed twice unites its two crossed edges; of a face crossed four times the two crossed edges at each
    // earth corner (to keep the earth corners apart) or, on the joined face, at each air corner (to join them)
    bool earth = face != joinedFace;
    for(int corner = -1; corner < CELL_CORNERS; corner++){
      if(corner < 0){
        if(countPoints != 2){
          continue;
        }
      }else if((countPoints != 4) || (!cellFaceHolds(face, corner)) || ((values[corner] < 0.0) != earth)){
        continue;
      }
      int root = -1;
      for(int side = 0; side < 4; side++){
        int edge = cellFaceEdges[(face * 4) + side];
        if((corner < 0) ? crossed[edge] : cellEdgeTouches(edge, corner)){
          if(root < 0){
            root = edge;
          }else{
            int rootA = cellFindGroup(groups, root);
            int rootB = cellFindGroup(groups, edge);
            if(rootA != rootB){
              groups[max(rootA, rootB)] = min(rootA, rootB);
            }
          }
        }
      }
    }
  }
  int roots[CELL_EDGES];
  for(int edge = 0; edge < CELL_EDGES; edge++){
    roots[edge] = cellFindGroup(groups, edge);
  }
  groups = roots;
}

// The face of a cell that one group of its crossed edges passes twice when every face keeps its earth corners apart,
// or -1 for none (DoubleFaceOf)
int cellDoubleFace(const in float values[CELL_CORNERS]){
  bool crossed[CELL_EDGES];
  int groups[CELL_EDGES];
  cellGroupCrossedEdges(values, -1, crossed, groups);
  for(int face = 0; face < CELL_FACES; face++){
    int countPoints = 0;
    for(int side = 0; side < 4; side++){
      if(crossed[cellFaceEdges[(face * 4) + side]]){
        countPoints++;
      }
    }
    if(countPoints != 4){
      continue;
    }
    int firstGroup = -1;
    bool twice = false;
    for(int corner = 0; corner < CELL_CORNERS; corner++){
      if((!cellFaceHolds(face, corner)) || (values[corner] >= 0.0)){
        continue;
      }
      for(int side = 0; side < 4; side++){
        int edge = cellFaceEdges[(face * 4) + side];
        if(cellEdgeTouches(edge, corner)){
          if(firstGroup < 0){
            firstGroup = groups[edge];
          }else{
            twice = groups[edge] == firstGroup;
          }
          break;
        }
      }
    }
    if(twice){
      return face;
    }
  }
  return -1;
}

// The cells around an edge between two samples (IncidentCells), as keys; their count. The squares around the corner
// of the first sample are those with their lowest corner one step down and left of an alias of it; a square met more
// than once leaves the cells each once.
int meshIncidentCells(const in uvec2 sampleA, const in uvec2 sampleB, out uvec2 cells[CELL_MAXIMUM_INCIDENT]){
  uint cornerA = sampleA.x;
  uint cornerB = sampleB.x;
  int levelA = int(sampleA.y);
  int levelB = int(sampleB.y);
  ivec2 aliases[MESH_MAXIMUM_ALIASES];
  int countCandidates = meshCornerAliases(cornerA, aliases) * 4;
  int count = 0;
  for(int candidate = 0; candidate < countCandidates; candidate++){
    MeshSquare square = meshSquareAt(aliases[candidate >> 2] - ivec2(candidate & 1, (candidate >> 1) & 1));
    if(!square.valid){
      continue;
    }
    if(cornerA != cornerB){
      int indexA = -1;
      int indexB = -1;
      for(int corner = 0; corner < MESH_SQUARE_CORNERS; corner++){
        if(square.corners[corner] == cornerA){
          indexA = corner;
        }
        if(square.corners[corner] == cornerB){
          indexB = corner;
        }
      }
      if((indexA < 0) || (indexB < 0) || (((indexA ^ indexB) != 1) && ((indexA ^ indexB) != 2))){
        continue;
      }
    }
    for(int layer = 0; layer <= 1; layer++){
      int other;
      if(cornerA == cornerB){
        if(layer == 1){
          break;
        }
        other = min(levelA, levelB);
      }else{
        other = levelA - layer;
      }
      if((other < 0) || (other >= mesh.countCells)){
        continue;
      }
      uvec2 key = uvec2(square.key, uint(other));
      bool known = false;
      for(int index = 0; index < count; index++){
        if(all(equal(cells[index], key))){
          known = true;
          break;
        }
      }
      if((!known) && (count < CELL_MAXIMUM_INCIDENT)){
        cells[count] = key;
        count++;
      }
    }
  }
  return count;
}

// The cell on the other side of a face of a cell and the face of it that is shared, -1 where there is none
// (CellAcrossFace)
int cellAcrossFace(const in MeshCell cell, const in int face, out MeshCell neighbor){
  uvec2 samples[CELL_FACE_CORNERS];
  int countSamples = 0;
  for(int corner = 0; corner < CELL_CORNERS; corner++){
    if(cellFaceHolds(face, corner)){
      samples[countSamples] = cellSample(cell, corner);
      countSamples++;
    }
  }
  uvec2 cells[CELL_MAXIMUM_INCIDENT];
  int countCells = meshIncidentCells(samples[0], samples[1], cells);
  uvec2 ownKey = cellKey(cell);
  int found = -1;
  int foundFace = -1;
  MeshSquare foundSquare = meshInvalidSquare(ivec2(0));
  for(int cellIndex = 0; (cellIndex < countCells) && (found < 0); cellIndex++){
    if(all(equal(cells[cellIndex], ownKey))){
      continue;
    }
    MeshSquare square = meshSquareOfKey(cells[cellIndex].x);
    foundSquare = square;
    int z = int(cells[cellIndex].y);
    for(int faceIndex = 0; (faceIndex < CELL_FACES) && (found < 0); faceIndex++){
      int matches = 0;
      for(int corner = 0; corner < CELL_CORNERS; corner++){
        if(!cellFaceHolds(faceIndex, corner)){
          continue;
        }
        uvec2 candidateSample = uvec2(square.corners[corner & 3], uint(z + (corner >> 2)));
        for(int other = 0; other < CELL_FACE_CORNERS; other++){
          if(all(equal(samples[other], candidateSample))){
            matches++;
            break;
          }
        }
      }
      if(matches == CELL_FACE_CORNERS){
        found = cellIndex;
        foundFace = faceIndex;
      }
    }
  }
  if(found >= 0){
    neighbor = meshCellAt(foundSquare, int(cells[found].y));
  }
  return foundFace;
}

// The face of a cell on which its earth corners are joined, -1 for none (JoinedFace): the double face of the cell
// and that of its neighbor across it, worked out in one loop
int cellJoinedFace(const in MeshCell cell){
  float values[CELL_CORNERS] = cell.values;
  int doubleFace = -1;
  int neighborFace = -1;
  for(int round = 0; round < 2; round++){
    int face = cellDoubleFace(values);
    if(round == 0){
      if(face < 0){
        return -1;
      }
      doubleFace = face;
      MeshCell neighbor;
      neighborFace = cellAcrossFace(cell, face, neighbor);
      if(neighborFace < 0){
        return -1;
      }
      values = neighbor.values;
    }else{
      return (face == neighborFace) ? doubleFace : -1;
    }
  }
  return -1;
}

// The point of a cell at cell coordinates (CellMap)
vec3 cellMap(const in MeshCell cell, const in vec3 point){
  vec3 direction = (((cell.directions[0] * (1.0 - point.x)) + (cell.directions[1] * point.x)) * (1.0 - point.y)) +
                   (((cell.directions[2] * (1.0 - point.x)) + (cell.directions[3] * point.x)) * point.y);
  return normalize(direction) * ((cell.radiusBelow * (1.0 - point.z)) + (cell.radiusAbove * point.z));
}

// The derivatives of the map of a cell along its three coordinates at cell coordinates, in closed form
void cellMapDerivatives(const in MeshCell cell, const in vec3 point, out vec3 alongX, out vec3 alongY, out vec3 alongZ){
  vec3 direction = (((cell.directions[0] * (1.0 - point.x)) + (cell.directions[1] * point.x)) * (1.0 - point.y)) +
                   (((cell.directions[2] * (1.0 - point.x)) + (cell.directions[3] * point.x)) * point.y);
  float directionLength = length(direction);
  vec3 normal = direction / directionLength;
  float radius = (cell.radiusBelow * (1.0 - point.z)) + (cell.radiusAbove * point.z);
  vec3 directionX = ((cell.directions[1] - cell.directions[0]) * (1.0 - point.y)) + ((cell.directions[3] - cell.directions[2]) * point.y);
  vec3 directionY = ((cell.directions[2] - cell.directions[0]) * (1.0 - point.x)) + ((cell.directions[3] - cell.directions[1]) * point.x);
  alongX = (directionX - (normal * dot(normal, directionX))) * (radius / directionLength);
  alongY = (directionY - (normal * dot(normal, directionY))) * (radius / directionLength);
  alongZ = normal * (cell.radiusAbove - cell.radiusBelow);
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

// A fine cell a point was located in, kept for the points sampled after it: the directions of the corners of its
// square, its fine level, the values of the field at its corners and the coordinates of the point within it
struct MeshFineCell {
  bool valid;
  vec3 directions[MESH_SQUARE_CORNERS];
  int level;
  float values[CELL_CORNERS];
  vec2 uv;
};

// The fine field at a point within a fine cell located before, where the point lies within it as meshLocateFine would
// take it (its coordinates within the square of the cell up to the same rounding, and the same fine level); false
// where it does not, and the point is to be located itself
bool meshFineValueInCell(const in MeshFineCell fine, const in vec3 position, out float value){
  value = 0.0;
  if(!fine.valid){
    return false;
  }
  float height = (length(position) - volume.bottomRadius) / volume.levelHeight;
  int level = clamp(int(floor(height)), 0, volume.countLevels - 2);
  if(level != fine.level){
    return false;
  }
  vec2 uv;
  if(!meshInverseBilinear(fine.directions, normalize(position), fine.uv, uv)){
    return false;
  }
  float outside = max(max(-uv.x, uv.x - 1.0), max(max(-uv.y, uv.y - 1.0), 0.0));
  if(outside > 1e-5){
    return false;
  }
  value = cellTrilinear(fine.values, vec3(clamp(uv, vec2(0.0), vec2(1.0)), clamp(height - float(level), 0.0, 1.0)));
  return true;
}

// The fine field at a point and, where asked for, the normal there, both from the fine cell the point lies in: the
// field trilinear over it (FieldAt), the normal the stored normals trilinear over it (NormalAt); zero (and the
// direction of the point for the normal) where the point lies in no fine cell. The fine cell is kept for the points
// sampled after it (meshFineValueInCell).
void meshFineSample(const in vec3 position, const in bool withNormal, out float value, out vec3 normal, out MeshFineCell fine){
  ivec2 columns[MESH_SQUARE_CORNERS];
  vec3 directions[MESH_SQUARE_CORNERS];
  vec2 uv;
  int level;
  float w;
  value = 0.0;
  normal = normalize(position);
  fine.valid = false;
  fine.level = 0;
  fine.uv = vec2(0.0);
  if(!meshLocateFine(position, columns, uv, level, w, directions)){
    return;
  }
  float values[CELL_CORNERS];
  vec3 normals[CELL_CORNERS];
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  for(int corner = 0; corner < CELL_CORNERS; corner++){
    values[corner] = volumeGetValueCached(uTextureHeightMap, ivec3(columns[corner & 3], level + (corner >> 2)), cachedPage, cachedEntry);
    normals[corner] = withNormal ? meshSampleNormal(columns[corner & 3], level + (corner >> 2), cachedPage, cachedEntry) : vec3(0.0);
  }
  value = cellTrilinear(values, vec3(uv, w));
  if(withNormal){
    vec3 trilinearNormal = cellTrilinearVector(normals, vec3(uv, w));
    if(length(trilinearNormal) > 1e-12){
      normal = normalize(trilinearNormal);
    }
  }
  fine.valid = true;
  fine.directions = directions;
  fine.level = level;
  fine.values = values;
  fine.uv = uv;
}

// The fine field at a point (FieldAt), from the fine cell located last where the point lies within it, else located
// itself (and kept as the fine cell located last)
float meshFineValue(const in vec3 position, inout MeshFineCell fine){
  float value;
  if(!meshFineValueInCell(fine, position, value)){
    vec3 normal;
    meshFineSample(position, false, value, normal, fine);
  }
  return value;
}

// The offset of one of the six samples of the gradient of the fine field (FieldGradientAt: central differences a
// fiftieth of a level to each side along each planet-local axis)
vec3 meshFineGradientOffset(const in int side){
  vec3 offset = vec3(0.0);
  offset[side >> 1] = (((side & 1) == 0) ? 1.0 : -1.0) * (volume.levelHeight * 0.02);
  return offset;
}

// One sample of the gradient of the fine field added to the gradient being gathered
void meshFineGradientAdd(inout vec3 gradient, const in int side, const in float value){
  gradient[side >> 1] += (((side & 1) == 0) ? value : -value) * (0.5 / (volume.levelHeight * 0.02));
}

// The normal at a point of a cell that is not sampled physically (CellNormal): the stored normals trilinear in the
// fine cell around the point, or over the corners of the cell where those fine samples would cross a fold of the
// map, and for a square along a fold or a merged one
vec3 cellNormalOfSamples(const in MeshCell cell, const in vec3 point){
  ivec3 origin = ivec3(cell.square.coordinates * mesh.step, cell.z * mesh.step);
  vec3 fine = point * float(mesh.step);
  ivec3 fineCell = clamp(ivec3(floor(fine)), ivec3(0), ivec3(mesh.step - 1));
  fine -= vec3(fineCell);
  bool inside = (!cell.square.physical) &&
                ((mesh.step == 1) || (((origin.x + fineCell.x + 1) < mesh.fineResolution) && ((origin.y + fineCell.y + 1) < mesh.fineResolution)));
  bool fineSamples = inside && (mesh.step > 1);
  vec3 normals[CELL_CORNERS];
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  for(int corner = 0; corner < CELL_CORNERS; corner++){
    ivec2 column;
    int level;
    if(fineSamples){
      column = origin.xy + fineCell.xy + ivec2(corner & 1, (corner >> 1) & 1);
      level = origin.z + fineCell.z + (corner >> 2);
    }else{
      uint cornerKey = cell.square.corners[corner & 3];
      column = ivec2(int(cornerKey % uint(mesh.resolution)), int(cornerKey / uint(mesh.resolution))) * mesh.step;
      level = (cell.z + (corner >> 2)) * mesh.step;
    }
    normals[corner] = meshSampleNormal(column, level, cachedPage, cachedEntry);
  }
  vec3 normal = cellTrilinearVector(normals, fineSamples ? fine : point);
  return (length(normal) > 1e-12) ? normalize(normal) : normalize(cellMap(cell, point));
}

// The field at a point of a cell that is not sampled physically (CellField); the fine cell of the point is worked
// out from the integer origin of the cell and the point within it apart, so that float keeps the share within it
float cellField(const in MeshCell cell, const in vec3 point){
  ivec3 origin = ivec3(cell.square.coordinates * mesh.step, cell.z * mesh.step);
  vec3 local = point * float(mesh.step);
  ivec3 offset = ivec3(floor(local));
  ivec3 fineCell = origin + offset;
  float values[CELL_CORNERS];
  vec3 weight;
  if((!cell.square.physical) &&
     (fineCell.x >= 0) && (fineCell.y >= 0) && ((fineCell.x + 1) < mesh.fineResolution) && ((fineCell.y + 1) < mesh.fineResolution) &&
     ((mesh.step > 1) || (((cell.square.coordinates.x + 1) < mesh.resolution) && ((cell.square.coordinates.y + 1) < mesh.resolution)))){
    weight = local - vec3(offset);
    ivec3 cachedPage = ivec3(-1);
    uint cachedEntry = 0u;
    for(int corner = 0; corner < CELL_CORNERS; corner++){
      ivec2 column = meshCanonicalFineColumn(fineCell.xy + ivec2(corner & 1, (corner >> 1) & 1));
      values[corner] = volumeGetValueCached(uTextureHeightMap, ivec3(column, fineCell.z + (corner >> 2)), cachedPage, cachedEntry);
    }
  }else{
    weight = clamp(point, vec3(0.0), vec3(1.0));
    values = cell.values;
  }
  return cellTrilinear(values, weight);
}

// The crossing on the cubic of a stretch along an edge (the first with a change of sign) from its two values and the
// one before and after it: Newton on the cubic from the linear estimate, kept where it does not get closer to zero;
// in steps of the edge from its first corner
float cellCubicCrossing(const in float before, const in float first, const in float second, const in float after,
                        const in int stretch, const in int count){
  float tangentFirst;
  float tangentSecond;
  if((mesh.flags & MESH_FLAG_CROSSING_CATMULL_ROM) != 0u){
    tangentFirst = ((first - before) + (second - first)) * 0.5;
    tangentSecond = ((second - first) + (after - second)) * 0.5;
  }else if((mesh.flags & MESH_FLAG_CROSSING_MONOTONE) != 0u){
    float slopeBefore = first - before;
    float slopeMiddle = second - first;
    float slopeAfter = after - second;
    tangentFirst = ((slopeBefore * slopeMiddle) > 0.0) ? ((2.0 * slopeBefore * slopeMiddle) / (slopeBefore + slopeMiddle)) : 0.0;
    tangentSecond = ((slopeMiddle * slopeAfter) > 0.0) ? ((2.0 * slopeMiddle * slopeAfter) / (slopeMiddle + slopeAfter)) : 0.0;
  }else{
    tangentFirst = second - first;
    tangentSecond = second - first;
  }
  float linear = (abs(first - second) > 1e-30) ? clamp(first / (first - second), 0.0, 1.0) : 0.5;
  float fraction = linear;
  float atLinear = 0.0;
  float best = 0.0;
  // The Newton steps, then the cubic at the result and at the linear estimate, in one loop over the cubic
  for(int iteration = 0; iteration < (CELL_NEWTON_STEPS + 2); iteration++){
    float t = (iteration == (CELL_NEWTON_STEPS + 1)) ? linear : fraction;
    float t2 = t * t;
    float t3 = t2 * t;
    float value = (first * (((2.0 * t3) - (3.0 * t2)) + 1.0)) + (tangentFirst * ((t3 - (2.0 * t2)) + t)) +
                  (second * ((3.0 * t2) - (2.0 * t3))) + (tangentSecond * (t3 - t2));
    if(iteration == CELL_NEWTON_STEPS){
      best = abs(value);
    }else if(iteration == (CELL_NEWTON_STEPS + 1)){
      atLinear = abs(value);
    }else{
      float slope = (first * ((6.0 * t2) - (6.0 * t))) + (tangentFirst * (((3.0 * t2) - (4.0 * t)) + 1.0)) +
                    (second * ((6.0 * t) - (6.0 * t2))) + (tangentSecond * ((3.0 * t2) - (2.0 * t)));
      if(abs(slope) < 1e-12){
        // Newton stops here; what is left is the cubic at the result and at the linear estimate
        iteration = CELL_NEWTON_STEPS - 1;
        continue;
      }
      fraction = clamp(fraction - (value / slope), 0.0, 1.0);
    }
  }
  if(best > atLinear){
    fraction = linear;
  }
  return (float(stretch) + fraction) / float(count);
}

// The crossing of the field along an edge of a cell, from its first corner (0) to its second (1) (EdgeCrossing), and
// the gradient of the field at it in cell coordinates (CellGradient). The values along the line of the edge from one
// step before its first corner to one step after its second: for a physically sampled cell the fine field at points
// along the edge of the cell itself (sampled in one loop, whose last round samples the gradient at the crossing),
// else the fine samples along the edge, or only its two corners (read in one loop, each value beyond a corner a fine
// sample on the line where it stays within the volume and the map, else extrapolated from the two nearest). The
// values run through a window of the last four, which once the first stretch with a change of sign is found (or the
// last, where there is none) holds the value before it, its two values and the value after it; no array of them, so
// that nothing of it goes to scratch memory.
float cellCrossing(const in MeshCell cell, const in int edge, out vec3 gradient){
  int cornerA = cellEdgeCorners[edge].x;
  int cornerB = cellEdgeCorners[edge].y;
  ivec3 delta = ivec3(cornerB & 1, (cornerB >> 1) & 1, cornerB >> 2) - ivec3(cornerA & 1, (cornerA >> 1) & 1, cornerA >> 2);
  vec3 from = vec3(float(cornerA & 1), float((cornerA >> 1) & 1), float(cornerA >> 2));
  vec3 along = vec3(delta);
  ivec3 start = ivec3((cell.square.coordinates.x + (cornerA & 1)) * mesh.step,
                      (cell.square.coordinates.y + ((cornerA >> 1) & 1)) * mesh.step,
                      (cell.z + (cornerA >> 2)) * mesh.step);
  bool fine = (!cell.square.physical) &&
              ((mesh.step == 1) ||
               (((start.x + ((mesh.step - 1) * delta.x)) < mesh.fineResolution) && ((start.y + ((mesh.step - 1) * delta.y)) < mesh.fineResolution) &&
                (start.x < mesh.fineResolution) && (start.y < mesh.fineResolution)));
  int count = cell.physical ? ((delta.z != 0) ? mesh.step : (mesh.step * 2)) : (fine ? mesh.step : 1);
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  float window0 = 0.0;
  float window1 = 0.0;
  float window2 = 0.0;
  float window3 = 0.0;
  bool sampledBefore = true;
  bool sampledAfter = true;
  int stretch = -1;
  bool crossingKnown = false;
  int gradientSide = 0;
  vec3 fineGradient = vec3(0.0);
  MeshFineCell fineCell;
  fineCell.valid = false;
  float result = 0.0;
  gradient = vec3(0.0);
  for(int index = -1; index <= (count + 1 + 6); index++){
    float value = 0.0;
    if(cell.physical){

      // The fine field at a point along the edge (at the corners their values), or once the crossing is known in six
      // rounds the samples of the gradient of the fine field around it (FieldGradientAt), which the derivative of the
      // map of the cell then turns into cell coordinates
      vec3 point = crossingKnown ? (from + (along * result)) : (from + (along * (float(index) / float(count))));
      if((!crossingKnown) && (index == 0)){
        value = cell.values[cornerA];
      }else if((!crossingKnown) && (index == count)){
        value = cell.values[cornerB];
      }else{
        value = meshFineValue(cellMap(cell, point) + (crossingKnown ? meshFineGradientOffset(gradientSide) : vec3(0.0)), fineCell);
        if(crossingKnown){
          meshFineGradientAdd(fineGradient, gradientSide, value);
          gradientSide++;
          if(gradientSide == 6){
            vec3 alongX;
            vec3 alongY;
            vec3 alongZ;
            cellMapDerivatives(cell, point, alongX, alongY, alongZ);
            gradient = vec3(dot(fineGradient, alongX), dot(fineGradient, alongY), dot(fineGradient, alongZ));
            break;
          }
          continue;
        }
      }

    }else{

      // A fine sample along the line of the edge
      ivec2 column;
      int level;
      bool sampled = true;
      if(index == 0){
        column = meshCornerCoordinates(cell.square.corners[cornerA & 3]) * mesh.step;
        level = start.z;
      }else if(index == count){
        column = meshCornerCoordinates(cell.square.corners[cornerB & 3]) * mesh.step;
        level = (cell.z + (cornerB >> 2)) * mesh.step;
      }else if((index > 0) && (index < count)){
        column = meshCanonicalFineColumn(start.xy + (delta.xy * index));
        level = start.z + (delta.z * index);
      }else{
        ivec3 beyond = start + (delta * index);
        sampled = fine && (beyond.z >= 0) && (beyond.z < volume.countLevels) &&
                  ((mesh.step == 1) || ((beyond.x >= 0) && (beyond.x < mesh.fineResolution) && (beyond.y >= 0) && (beyond.y < mesh.fineResolution)));
        column = meshCanonicalFineColumn(beyond.xy);
        level = beyond.z;
        if(index < 0){
          sampledBefore = sampled;
        }else{
          sampledAfter = sampled;
        }
      }
      if(sampled){
        value = volumeGetValueCached(uTextureHeightMap, ivec3(column, level), cachedPage, cachedEntry);
      }

    }

    // Into the window; the first stretch with a change of sign, and the crossing once the window holds the value
    // after it (or the last stretch, at the end of the values)
    window0 = window1;
    window1 = window2;
    window2 = window3;
    window3 = value;
    if((stretch < 0) && (index >= 1) && (index <= count) && ((window2 < 0.0) != (window3 < 0.0))){
      stretch = index - 1;
    }
    if(((stretch >= 0) && (index == (stretch + 2))) || (index == (count + 1))){
      if(stretch < 0){
        stretch = count - 1;
      }
      if((stretch == 0) && !sampledBefore){
        window0 = (2.0 * window1) - window2;
      }
      if((stretch == (count - 1)) && !sampledAfter){
        window3 = (2.0 * window2) - window1;
      }
      result = cellCubicCrossing(window0, window1, window2, window3, stretch, count);
      crossingKnown = true;
      if(!cell.physical){
        break;
      }
    }
  }

  if(!cell.physical){

    // The gradient: the local slope of the trilinear field at the crossing, central differences a fiftieth of a fine
    // cell to each side, in one loop
    vec3 point = from + (along * result);
    float deltaStep = 0.02 / float(mesh.step);
    float differences[6];
    for(int side = 0; side < 6; side++){
      vec3 offset = vec3(0.0);
      offset[side >> 1] = ((side & 1) == 0) ? deltaStep : -deltaStep;
      differences[side] = cellField(cell, point + offset);
    }
    gradient = vec3(differences[0] - differences[1], differences[2] - differences[3], differences[4] - differences[5]) * (0.5 / deltaStep);

  }
  return result;
}

// The crossings of the edges of a cell as the edge pass keeps them in the work buffer: per edge the gradient there in
// cell coordinates and the fraction along the edge
layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer MeshCellCrossings {
  vec4 crossings[CELL_EDGES];
};

// The point of a crossed edge of a cell in cell coordinates, and the unit gradient there in cell coordinates and in
// planet-local space (by the dual basis of the derivative of the map of the cell there)
void cellCrossingPoint(const in MeshCell cell, const in MeshCellCrossings crossings, const in int edge,
                       out vec3 point, out vec3 normal, out vec3 worldNormal){
  vec4 crossing = crossings.crossings[edge];
  int cornerFrom = cellEdgeCorners[edge].x;
  int cornerTo = cellEdgeCorners[edge].y;
  point = (vec3(float(cornerFrom & 1), float((cornerFrom >> 1) & 1), float(cornerFrom >> 2)) * (1.0 - crossing.w)) +
          (vec3(float(cornerTo & 1), float((cornerTo >> 1) & 1), float(cornerTo >> 2)) * crossing.w);
  normal = crossing.xyz;
  if(length(normal) > 1e-30){
    normal = normalize(normal);
  }
  vec3 alongX;
  vec3 alongY;
  vec3 alongZ;
  cellMapDerivatives(cell, point, alongX, alongY, alongZ);
  worldNormal = (cross(alongY, alongZ) * normal.x) + (cross(alongZ, alongX) * normal.y) + (cross(alongX, alongY) * normal.z);
  if(length(worldNormal) > 1e-30){
    worldNormal = normalize(worldNormal);
  }
}

// One Jacobi rotation of a symmetric matrix (held by columns, matrix[column][row]) and of the matrix of its eigen
// vectors (one per column) for the pair of axes p and q, as the CPU rotates its rows and columns; called with constant
// axes, so that everything stays in registers
void cellJacobiRotate(inout mat3 matrix, inout mat3 vectors, const in int p, const in int q){
  if(abs(matrix[q][p]) < 1e-30){
    return;
  }
  float theta = (matrix[q][q] - matrix[p][p]) / (2.0 * matrix[q][p]);
  float tangent = (theta >= 0.0) ? (1.0 / (theta + sqrt((theta * theta) + 1.0))) : (-1.0 / ((-theta) + sqrt((theta * theta) + 1.0)));
  float cosinePart = 1.0 / sqrt((tangent * tangent) + 1.0);
  float sinePart = tangent * cosinePart;
  // The columns p and q (Matrix[Axis][P] and Matrix[Axis][Q] of the CPU, its rows by axis)
  vec3 columnP = matrix[p];
  vec3 columnQ = matrix[q];
  matrix[p] = (columnP * cosinePart) - (columnQ * sinePart);
  matrix[q] = (columnP * sinePart) + (columnQ * cosinePart);
  // The rows p and q (Matrix[P][Axis] and Matrix[Q][Axis] of the CPU)
  for(int axis = 0; axis < 3; axis++){
    float shift = matrix[axis][p];
    matrix[axis][p] = (cosinePart * shift) - (sinePart * matrix[axis][q]);
    matrix[axis][q] = (sinePart * shift) + (cosinePart * matrix[axis][q]);
  }
  // The eigen vectors p and q
  vec3 vectorP = vectors[p];
  vec3 vectorQ = vectors[q];
  vectors[p] = (vectorP * cosinePart) - (vectorQ * sinePart);
  vectors[q] = (vectorP * sinePart) + (vectorQ * cosinePart);
}

// The vertices of a cell (ComputeCellVertices), without their final positions and normals (meshFinishCellVertex),
// from its joined face (JoinedFace) and the crossings of its crossed edges with the gradients there in cell
// coordinates (cellCrossing), each worked out in a pass of its own and read from the work buffer
void meshComputeCellVertices(const in MeshCell cell, const in int joinedFace, const in MeshCellCrossings crossings,
                             out MeshCellVertices result){
  result.count = 0;
  result.crossedEdges = 0u;
  result.joinedFace = -1;
  for(int edge = 0; edge < CELL_EDGES; edge++){
    result.edgeVertices[edge] = CELL_NO_VERTEX;
  }

  // The crossed edges and their groups
  int countCrossed = 0;
  for(int edge = 0; edge < CELL_EDGES; edge++){
    if((cell.values[cellEdgeCorners[edge].x] < 0.0) != (cell.values[cellEdgeCorners[edge].y] < 0.0)){
      countCrossed++;
    }
  }
  if(countCrossed == 0){
    return;
  }
  bool crossed[CELL_EDGES];
  int groups[CELL_EDGES];
  result.joinedFace = joinedFace;
  cellGroupCrossedEdges(cell.values, joinedFace, crossed, groups);
  for(int edge = 0; edge < CELL_EDGES; edge++){
    result.crossedEdges |= crossed[edge] ? (1u << uint(edge)) : 0u;
  }

  // One vertex per group
  for(int component = 0; component < CELL_EDGES; component++){
    if((!crossed[component]) || (groups[component] != component) || (result.count >= CELL_MAXIMUM_VERTICES)){
      continue;
    }

    // The error function of the group around the mean of its crossings
    vec3 mass = vec3(0.0);
    int countPoints = 0;
    for(int other = 0; other < CELL_EDGES; other++){
      if(crossed[other] && (groups[other] == component)){
        vec3 point;
        vec3 normal;
        vec3 worldNormal;
        cellCrossingPoint(cell, crossings, other, point, normal, worldNormal);
        mass += point;
        countPoints++;
      }
    }
    mass *= 1.0 / float(countPoints);
    mat3 matrix = mat3(0.0);
    vec3 right = vec3(0.0);
    for(int other = 0; other < CELL_EDGES; other++){
      if(crossed[other] && (groups[other] == component)){
        vec3 point;
        vec3 normal;
        vec3 worldNormal;
        cellCrossingPoint(cell, crossings, other, point, normal, worldNormal);
        right += normal * dot(normal, point - mass);
        matrix += outerProduct(normal, normal);
      }
    }

    // Its eigen decomposition by Jacobi rotations, the pairs of axes in the order of the CPU
    mat3 vectors = mat3(1.0);
    for(int sweep = 0; sweep < 16; sweep++){
      if(((matrix[1][0] * matrix[1][0]) + (matrix[2][0] * matrix[2][0]) + (matrix[2][1] * matrix[2][1])) < 1e-30){
        break;
      }
      cellJacobiRotate(matrix, vectors, 0, 1);
      cellJacobiRotate(matrix, vectors, 0, 2);
      cellJacobiRotate(matrix, vectors, 1, 2);
    }

    // The solution with the weak directions left at the mean, bounded to the cell
    vec3 eigenValues = vec3(matrix[0][0], matrix[1][1], matrix[2][2]);
    float largest = max(max(eigenValues.x, eigenValues.y), eigenValues.z);
    vec3 solution = mass;
    if(((mesh.flags & MESH_FLAG_SHARP_FEATURES) != 0u) && (largest > 1e-12)){
      for(int axis = 0; axis < 3; axis++){
        if(eigenValues[axis] > (CELL_EIGENVALUE_CUT * largest)){
          solution += vectors[axis] * (dot(vectors[axis], right) / eigenValues[axis]);
        }
      }
    }
    solution = clamp(solution, vec3(0.0), vec3(1.0));

    // The spread of the gradients at the crossings in planet-local space: the smallest cosine between two of them
    float spread = 1.0;
    for(int other = 0; other < CELL_EDGES; other++){
      if(crossed[other] && (groups[other] == component)){
        vec3 point;
        vec3 normal;
        vec3 worldNormal;
        cellCrossingPoint(cell, crossings, other, point, normal, worldNormal);
        for(int second = other + 1; second < CELL_EDGES; second++){
          if(crossed[second] && (groups[second] == component)){
            vec3 secondPoint;
            vec3 secondNormal;
            vec3 secondWorldNormal;
            cellCrossingPoint(cell, crossings, second, secondPoint, secondNormal, secondWorldNormal);
            spread = min(spread, dot(worldNormal, secondWorldNormal));
          }
        }
      }
    }

    // The vertex, to be moved onto the surface of the fine field where the CPU moves it
    int vertexIndex = result.count;
    result.solutions[vertexIndex] = solution;
    result.project[vertexIndex] = ((mesh.flags & MESH_FLAG_SURFACE_PROJECTION) != 0u) &&
                                  ((mesh.step > 1) || cell.square.merged || (spread >= mesh.smoothSheetCosine));
    result.components[vertexIndex] = component;
    result.count++;
    for(int other = 0; other < CELL_EDGES; other++){
      if(crossed[other] && (groups[other] == component)){
        result.edgeVertices[other] = vertexIndex;
      }
    }
  }
}

// The position and the normal of a vertex of a cell from its point of least error: the point mapped into the cell,
// moved onto the surface of the fine field where it is to be (ProjectOntoFineSurface: Newton steps along the
// gradient, each at most a fine level long and halved until the field gets closer to zero, all together at most as
// far as the longest diagonal of the cell; up to twelve steps of up to seven tries each), and the normal at the point
// (CellNormal). The fine field is sampled at one place: first at the start, then at each try, whose gradient is that
// of the next step where the try is taken, and for a physically sampled cell last at the point for its normal. Either
// part alone (the position, or with aForNormal the normal), so that both can be worked out at once by two invocations.
void meshFinishCellVertex(const in MeshCell cell, const in vec3 solution, const in bool project, const in bool forNormal,
                          out vec3 position, out vec3 normal){
  vec3 start = cellMap(cell, solution);
  float limit = max(max(length(cellMap(cell, vec3(1.0, 1.0, 1.0)) - cellMap(cell, vec3(0.0, 0.0, 0.0))),
                        length(cellMap(cell, vec3(0.0, 1.0, 1.0)) - cellMap(cell, vec3(1.0, 0.0, 0.0)))),
                    max(length(cellMap(cell, vec3(1.0, 0.0, 1.0)) - cellMap(cell, vec3(0.0, 1.0, 0.0))),
                        length(cellMap(cell, vec3(1.0, 1.0, 0.0)) - cellMap(cell, vec3(0.0, 0.0, 1.0)))));
  vec3 result = start;
  float value = 0.0;
  vec3 gradient = vec3(0.0);
  vec3 candidate = start;
  vec3 shift = vec3(0.0);
  bool projecting = project && !forNormal;
  bool started = false;
  int steps = 0;
  int halving = 0;
  int gradientSide = -1; // the sample of the gradient at the result being taken, -1 while a try is sampled
  MeshFineCell fineCell;
  fineCell.valid = false;
  normal = vec3(0.0);
  for(int iteration = 0; iteration < (2 + (12 * (6 + 7))); iteration++){
    if((!projecting) && ((!forNormal) || (!cell.physical))){
      break;
    }
    // The fine field at the point from the fine cell sampled last where the point lies within it (not for the
    // normal, which takes the stored normals of the fine cell)
    float sampleValue;
    vec3 sampleNormal = vec3(0.0);
    vec3 samplePoint = (!projecting) ? start : ((gradientSide >= 0) ? (result + meshFineGradientOffset(gradientSide)) : candidate);
    if(!(projecting && meshFineValueInCell(fineCell, samplePoint, sampleValue))){
      meshFineSample(samplePoint, !projecting, sampleValue, sampleNormal, fineCell);
    }
    if(!projecting){
      // The normal of a physically sampled cell at its point
      normal = sampleNormal;
      break;
    }

    if(gradientSide >= 0){

      // A sample of the gradient at the result (FieldGradientAt); after the sixth the next Newton step, at most a
      // fine level long
      meshFineGradientAdd(gradient, gradientSide, sampleValue);
      gradientSide++;
      if(gradientSide == 6){
        gradientSide = -1;
        float gradientSquared = dot(gradient, gradient);
        if(gradientSquared < 1e-20){
          projecting = false;
          continue;
        }
        shift = gradient * (-(value / gradientSquared));
        float shiftLength = length(shift);
        if(shiftLength > volume.levelHeight){
          shift *= volume.levelHeight / shiftLength;
        }
        halving = 0;
        candidate = result + shift;
      }
      continue;
    }

    if(!started){
      started = true;
      value = sampleValue;
    }else if((abs(sampleValue) < abs(value)) && (length(candidate - start) <= limit)){
      // The try is taken
      result = candidate;
      value = sampleValue;
      steps++;
    }else{
      // Halved, at most six times
      halving++;
      if(halving > 6){
        projecting = false;
        continue;
      }
      shift *= 0.5;
      candidate = result + shift;
      continue;
    }

    // The next step, unless twelve are done or the result is on the surface: first the gradient at the result
    if((steps >= 12) || (abs(value) < 1e-7)){
      projecting = false;
      continue;
    }
    gradient = vec3(0.0);
    gradientSide = 0;
  }
  position = result;
  if(forNormal && !cell.physical){
    normal = cellNormalOfSamples(cell, solution);
  }
}

// Whether the vertex of a cell for an edge comes from the ring of its square (or there is none) instead of from the
// cell itself (CellVertexForEdge): within the band of a square that is not worked on
bool meshCellTakesRing(const in MeshSquare square, const in int z){
  uint state = meshSquareState(square);
  int bandLow = int(state & MESH_SQUARE_BAND_MASK);
  int bandHigh = int((state >> MESH_SQUARE_BAND_BITS) & MESH_SQUARE_BAND_MASK);
  int low = clamp(((bandLow + (mesh.step - 1)) / mesh.step) - 1, 0, mesh.countCells - 1);
  int high = clamp(bandHigh / mesh.step, 0, mesh.countCells - 1);
  return (low <= high) && (z >= low) && (z <= high) && ((state & MESH_SQUARE_SPECIAL) == 0u);
}

#endif
