#ifndef PLANET_VOLUME_MESH_GLSL
#define PLANET_VOLUME_MESH_GLSL

// The meshing of the volume of a planet on the GPU, the twin of PasVulkan.Scene3D.Planet.VolumeMesh.pas: the grid of
// corners every step columns and levels with its canonical corners and squares along the folds of the octahedral
// map, the merged squares where only two squares meet in a corner, the directions of the corners where their fine
// samples lie, and the inverse of the map of a square. Everything about the grid comes from the mesh info, which the
// CPU fills from its own mesher, so that both work on the same grid.
//
// Requires planet_volume.glsl to be included before.

#define MESH_SQUARE_CORNERS 4
#define MESH_MAXIMUM_MERGED_PAIRS 4
#define MESH_MAXIMUM_LEVELS 3
#define MESH_MAXIMUM_ALIASES 16
#define MESH_MAXIMUM_SQUARES_AROUND 16

#define MESH_FLAG_PHYSICAL_SAMPLING 1u
#define MESH_FLAG_SURFACE_PROJECTION 2u
#define MESH_FLAG_SHARP_FEATURES 4u
#define MESH_FLAG_CROSSING_CATMULL_ROM 8u   // crossings on Catmull-Rom tangents (a comparison mode), else linear
#define MESH_FLAG_CROSSING_MONOTONE 16u     // crossings on monotone tangents (a comparison mode), else linear
#define MESH_FLAG_FIELD_OF_PARTS 32u        // the field between samples composed from their parts mixed (FieldOfParts)
#define MESH_FLAG_CELL_GRADIENT_NORMALS 64u // the normal of a vertex of a cell from the gradient of the field of its fine cell (CellGradientNormals)
#define MESH_FLAG_PHYSICS_SURFACE 128u      // the vertices of the surface on the physics mesh of the surface (the physics grid)

// The square states in the square tables: the band in fine levels, whether the square is worked on (special),
// whether it is cut, and whether the band and the cut are known
#define MESH_SQUARE_BAND_BITS 11u
#define MESH_SQUARE_BAND_MASK 0x7ffu
#define MESH_SQUARE_SPECIAL (1u << 22u)
#define MESH_SQUARE_CUT (1u << 23u)
#define MESH_SQUARE_BAND_KNOWN (1u << 24u)
#define MESH_SQUARE_CUT_KNOWN (1u << 25u)

// The grid of the meshing and the addresses of its tables, written by the CPU
layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer MeshInfo {
  ivec4 mergedPairs[MESH_MAXIMUM_MERGED_PAIRS]; // the coordinates of both squares of each merged pair
  ivec4 fineMergedPairs[MESH_MAXIMUM_MERGED_PAIRS]; // the same on the grid of the fine columns
  uvec2 squareDirectory;                        // one square table address per tile, zero for a tile without one
  uvec2 cutMask;                                // one bit per square of the fine columns
  uvec2 tileCutCounts;                          // the cut squares of each tile
  uvec2 meshletPool;                            // the meshlets of the pool, MESH_MESHLET_BYTES each
  int step;                                     // columns and levels per corner
  int resolution;                               // corners per axis of the map, without the last one
  int fineResolution;                           // columns per axis
  int surfaceResolution;                        // vertices per axis of the surface the volume meets
  int surfaceSub;                               // squares of the surface per square of the volume and axis
  int countCells;                               // cells over the levels
  int countMergedPairs;
  uint flags;
  int squaresPerTileAxis;                       // squares of the grid per height map tile and axis
  int tileColumns;                              // fine columns per height map tile and axis
  float smoothSheetCosine;
  float editThreshold;
  int countFineMergedPairs;
  int blocksPerTileAxis;                        // blocks of the meshing per height map tile and axis
  int blockLayers;                              // blocks of the meshing over the levels
  uint meshletCapacity;                         // the meshlets the pool holds
  uvec2 meshletControl;                         // the counts and the free list of the pool (MeshMeshletControl)
  uvec2 blockDirectory;                         // one block table address per tile, zero for a tile without one
  uvec2 meshletLive;                            // one bit per meshlet of the pool, set for the meshlets of blocks
  uvec2 meshletRetired;                         // the retired chains of meshlets (MeshMeshletRetired)
  uvec2 physicsOutput;                          // the output of the physics pass (MeshPhysicsOutput), zero for none
  int physicsResolution;                        // vertices per axis of the physics mesh of the surface
  int physicsTileResolution;                    // vertices per axis of a tile of the physics mesh
  uint physicsCapacity;                         // the triangles the output of the physics pass holds
  int physicsTileMapResolution;                 // tiles per axis of the physics mesh
  uvec2 physicsVertices;                        // the vertices of the physics mesh of the surface (16 bytes each, by tiles)
  uint physicsBlockTriangleLimit;               // a test limit of the triangles of a block in the physics pass, which counts as overflowed beyond it (zero for none)
  uint physicsPadding;
  uvec2 cellOverflow;                           // the keys of the blocks whose cell tables overflowed (MeshCellOverflow), zero for none
  int meshMode;                                 // MESH_MODE_*
  int countLevels;                              // the levels of the grids a cell is split over (one without a split, see meshSelectLevelGrid)
};

// The meshes of the cells of a split (TpvScene3DPlanetVolumeMesher.TMeshMode): every cell at the step of the grid, cells
// split where they change the topology of the fine samples, every cell that may be split split
#define MESH_MODE_RIGID 0
#define MESH_MODE_ADAPTIVE 1
#define MESH_MODE_FINE 2

// The keys of the blocks whose cell tables overflowed in a batch, so that they are meshed again in more parts (their
// count, also those beyond the list, and the keys)
//#define MESH_CELL_OVERFLOW_KEYS 64u
#define MESH_CELL_OVERFLOW_KEYS 65536u // CellOverflowKeys of TpvScene3DPlanet.TVolumeUpdate, as many as a batch has parts of blocks
layout(buffer_reference, std430, buffer_reference_align = 4) buffer MeshCellOverflow {
  uint count;
  uint keys[MESH_CELL_OVERFLOW_KEYS];
};

layout(buffer_reference, std430, buffer_reference_align = 4) buffer MeshWords {
  uint words[];
};

// The mesh info of the pass, set by its main function from its push constants
MeshInfo mesh;

// The grid the functions on corners and squares below work on: the grid of the meshing, or the grid of the fine
// columns (the fine mesher of the CPU), on which a point is located for the physical sampling; selected by
// meshSelectGrid, the grid of the meshing unless asked otherwise. The square tables belong to the grid of the
// meshing alone.
int meshGridResolution;
int meshGridStep;
int meshGridCountMergedPairs;
bool meshGridFine;

// The grid of the level of a split the cells are worked on (meshSelectLevelGrid; the grid of the meshing at level 0,
// then half and a quarter of its step): its level, step, corners per axis and cells over the levels. The merged pairs
// of a finer grid are those of the grid of the fine columns for step 1 and none else (no cell of a finer grid lies next
// to the edges of the map, where the merged squares are, see RootSplittable of the mesher).
int meshLevel = 0;
int meshLevelStep;
int meshLevelResolution;
int meshLevelCountCells;

// Selects the grid of the meshing at the selected level (false) or the grid of the fine columns (true)
void meshSelectGrid(const in bool fine){
  if(fine){
    meshGridFine = true;
    meshGridResolution = mesh.fineResolution;
    meshGridStep = 1;
    meshGridCountMergedPairs = mesh.countFineMergedPairs;
  }else{
    meshLevelStep = mesh.step >> meshLevel;
    meshLevelResolution = mesh.resolution << meshLevel;
    meshLevelCountCells = (meshLevel == 0) ? mesh.countCells : ((volume.countLevels - 1) / meshLevelStep);
    meshGridFine = (meshLevel > 0) && (meshLevelStep == 1);
    meshGridResolution = meshLevelResolution;
    meshGridStep = meshLevelStep;
    meshGridCountMergedPairs = (meshLevel == 0) ? mesh.countMergedPairs : (meshGridFine ? mesh.countFineMergedPairs : 0);
  }
}

// Selects the grid of a level of a split (0 the grid of the meshing)
void meshSelectLevelGrid(const in int level){
  meshLevel = level;
  meshSelectGrid(false);
}

// A merged pair of the selected grid
ivec4 meshGridMergedPair(const in int index){
  return meshGridFine ? mesh.fineMergedPairs[index] : mesh.mergedPairs[index];
}

// A square of the grid: its key (the canonical lowest corner), its coordinates, its corners in the order (0, 0),
// (1, 0), (0, 1), (1, 1) as seen from its first part, whether it is merged and whether it is sampled physically, and
// its parts (one, or two where merged) with the index of each of its corners among the corners of each part
struct MeshSquare {
  bool valid;
  bool merged;
  bool physical;
  ivec2 coordinates;
  uint key;
  uint corners[MESH_SQUARE_CORNERS];
  int countParts;
  ivec2 parts[2];
  int partCorners[2][MESH_SQUARE_CORNERS];
};

// The canonical coordinates of a corner at coordinates that may lie outside of the map, and its key: wrapped across
// the folds, and of the two corners the fold along u = 0 and v = 0 brings together the one with the smaller coordinate
uint meshCanonicalCorner(const in ivec2 coordinates, out ivec2 canonical){
  canonical = wrapOctahedralTexelCoordinates(coordinates, ivec2(meshGridResolution));
  if((canonical.x == 0) && (canonical.y > (meshGridResolution - canonical.y))){
    canonical.y = meshGridResolution - canonical.y;
  }else if((canonical.y == 0) && (canonical.x > (meshGridResolution - canonical.x))){
    canonical.x = meshGridResolution - canonical.x;
  }
  return (uint(canonical.y) * uint(meshGridResolution)) + uint(canonical.x);
}

// The key of a corner at coordinates that may lie outside of the map
uint meshCornerKey(const in ivec2 coordinates){
  ivec2 canonical;
  return meshCanonicalCorner(coordinates, canonical);
}

// The coordinates of a corner key
ivec2 meshCornerCoordinates(const in uint key){
  return ivec2(int(key % uint(meshGridResolution)), int(key / uint(meshGridResolution)));
}

// The canonical coordinates of a fine column at coordinates that may lie outside of the map
ivec2 meshCanonicalFineColumn(const in ivec2 coordinates){
  ivec2 column = wrapOctahedralTexelCoordinates(coordinates, ivec2(mesh.fineResolution));
  if((column.x == 0) && (column.y > (mesh.fineResolution - column.y))){
    column.y = mesh.fineResolution - column.y;
  }else if((column.y == 0) && (column.x > (mesh.fineResolution - column.x))){
    column.x = mesh.fineResolution - column.x;
  }
  return column;
}

// The four corner keys of the square of the grid with its lowest corner at coordinates within the map
void meshCornersOf(const in ivec2 coordinates, out uint corners[MESH_SQUARE_CORNERS]){
  corners[0] = meshCornerKey(coordinates);
  corners[1] = meshCornerKey(coordinates + ivec2(1, 0));
  corners[2] = meshCornerKey(coordinates + ivec2(0, 1));
  corners[3] = meshCornerKey(coordinates + ivec2(1, 1));
}

// Whether two squares have the same corners, in any order
bool meshSameCorners(const in uint a[MESH_SQUARE_CORNERS], const in uint b[MESH_SQUARE_CORNERS]){
  for(int index = 0; index < MESH_SQUARE_CORNERS; index++){
    bool found = false;
    for(int other = 0; other < MESH_SQUARE_CORNERS; other++){
      if(a[index] == b[other]){
        found = true;
      }
    }
    if(!found){
      return false;
    }
  }
  return true;
}

// An invalid square
MeshSquare meshInvalidSquare(const in ivec2 coordinates){
  MeshSquare square;
  square.valid = false;
  square.merged = false;
  square.physical = false;
  square.coordinates = coordinates;
  square.key = 0u;
  square.countParts = 0;
  for(int index = 0; index < MESH_SQUARE_CORNERS; index++){
    square.corners[index] = 0u;
    square.partCorners[0][index] = -1;
    square.partCorners[1][index] = -1;
  }
  square.parts[0] = coordinates;
  square.parts[1] = coordinates;
  return square;
}

// The square of the grid with its lowest corner at coordinates within the map: invalid where its corners fall
// together (the middle of a folded edge of the map), and of the two coordinates of a square that exists twice along a
// folded edge the one with the smaller row (or column) as the canonical one; on a coarser grid sampled physically
// where it has a corner on the last column or row
MeshSquare meshPlainSquareAt(const in ivec2 coordinatesIn){
  ivec2 coordinates = coordinatesIn;
  if(any(lessThan(coordinates, ivec2(0))) || any(greaterThanEqual(coordinates, ivec2(meshGridResolution)))){
    return meshInvalidSquare(coordinatesIn);
  }
  uint corners[MESH_SQUARE_CORNERS];
  meshCornersOf(coordinates, corners);

  // Degenerate where two corners fall together
  for(int index = 0; index < 3; index++){
    for(int other = index + 1; other < 4; other++){
      if(corners[index] == corners[other]){
        return meshInvalidSquare(coordinatesIn);
      }
    }
  }

  // The partner along a folded edge, if it has the same corners and is the canonical one (a partner is never folded
  // again, so one step resolves it)
  uint partnerCorners[MESH_SQUARE_CORNERS];
  if(coordinates.x == (meshGridResolution - 1)){
    ivec2 partner = ivec2(meshGridResolution - 1, meshGridResolution - 2 - coordinates.y);
    if((partner.y >= 0) && (partner.y < coordinates.y)){
      meshCornersOf(partner, partnerCorners);
      if(meshSameCorners(corners, partnerCorners)){
        coordinates = partner;
        corners = partnerCorners;
      }
    }
  }
  if(coordinates.y == (meshGridResolution - 1)){
    ivec2 partner = ivec2(meshGridResolution - 2 - coordinates.x, meshGridResolution - 1);
    if((partner.x >= 0) && (partner.x < coordinates.x)){
      meshCornersOf(partner, partnerCorners);
      if(meshSameCorners(corners, partnerCorners)){
        coordinates = partner;
        corners = partnerCorners;
      }
    }
  }

  // A single part
  MeshSquare square = meshInvalidSquare(coordinates);
  square.valid = true;
  square.key = (uint(coordinates.y) * uint(meshGridResolution)) + uint(coordinates.x);
  square.countParts = 1;
  square.parts[0] = coordinates;
  for(int index = 0; index < MESH_SQUARE_CORNERS; index++){
    square.corners[index] = corners[index];
    square.partCorners[0][index] = index;
    ivec2 corner = meshCornerCoordinates(corners[index]);
    if((meshGridStep > 1) && ((corner.x == (meshGridResolution - 1)) || (corner.y == (meshGridResolution - 1)))){
      square.physical = true;
    }
  }
  return square;
}

// The square two squares of the grid are merged into: its corners are the corner of the first that is not shared,
// the two shared corners next to it, and the corner of the second that is not shared, ordered so that the square
// keeps the orientation of the first; from both squares of the pair, worked out by the caller
MeshSquare meshMergedSquare(const in MeshSquare first, const in MeshSquare second){

  // The corner of the first that the second does not have, and the two next to it
  int lone = 0;
  for(int index = MESH_SQUARE_CORNERS - 1; index >= 0; index--){
    bool found = false;
    for(int other = 0; other < MESH_SQUARE_CORNERS; other++){
      if(first.corners[index] == second.corners[other]){
        found = true;
      }
    }
    if(!found){
      lone = index;
    }
  }
  int cornerA = ((lone == 0) || (lone == 3)) ? (lone ^ 1) : (lone ^ 2);
  int cornerB = ((lone == 0) || (lone == 3)) ? (lone ^ 2) : (lone ^ 1);
  MeshSquare square = first;
  square.corners[0] = first.corners[lone];
  square.corners[1] = first.corners[cornerA];
  square.corners[2] = first.corners[cornerB];

  // The corner of the second that the first does not have
  for(int index = MESH_SQUARE_CORNERS - 1; index >= 0; index--){
    bool found = false;
    for(int other = 0; other < MESH_SQUARE_CORNERS; other++){
      if(second.corners[index] == first.corners[other]){
        found = true;
      }
    }
    if(!found){
      square.corners[3] = second.corners[index];
    }
  }

  // Both squares as its parts, with the indices of its corners among theirs
  square.merged = true;
  square.physical = true;
  square.countParts = 2;
  square.parts[0] = first.coordinates;
  square.parts[1] = second.coordinates;
  for(int index = 0; index < MESH_SQUARE_CORNERS; index++){
    square.partCorners[0][index] = -1;
    square.partCorners[1][index] = -1;
    for(int other = MESH_SQUARE_CORNERS - 1; other >= 0; other--){
      if(first.corners[other] == square.corners[index]){
        square.partCorners[0][index] = other;
      }
      if(second.corners[other] == square.corners[index]){
        square.partCorners[1][index] = other;
      }
    }
  }
  return square;
}

// The square with its lowest corner at coordinates within the map: the square two squares of the grid are merged
// into for either of them, else the square of the grid itself
MeshSquare meshSquareAt(const in ivec2 coordinates){
  MeshSquare square = meshPlainSquareAt(coordinates);
  if(square.valid){
    // The square of the pair it belongs to, with the other square of the pair worked out once (the code stays small,
    // as the driver inlines every function at every call)
    int pairIndex = -1;
    for(int index = 0; index < meshGridCountMergedPairs; index++){
      ivec4 pair = meshGridMergedPair(index);
      if(all(equal(pair.xy, square.coordinates)) || all(equal(pair.zw, square.coordinates))){
        pairIndex = index;
        break;
      }
    }
    if(pairIndex >= 0){
      ivec4 pair = meshGridMergedPair(pairIndex);
      bool isFirst = all(equal(pair.xy, square.coordinates));
      MeshSquare other = meshPlainSquareAt(isFirst ? pair.zw : pair.xy);
      MeshSquare first = isFirst ? square : other;
      MeshSquare second = isFirst ? other : square;
      return meshMergedSquare(first, second);
    }
  }
  return square;
}

// The coordinates within [0, resolution] on both axes under which a corner can be reached, as a lowest corner of a
// square or as one of its other corners; their count
int meshCornerAliases(const in uint key, out ivec2 aliases[MESH_MAXIMUM_ALIASES]){
  ivec2 corner = meshCornerCoordinates(key);
  int candidatesX[6] = int[6](corner.x, meshGridResolution - corner.x, meshGridResolution - 1 - corner.x, meshGridResolution, 0, meshGridResolution - 1);
  int candidatesY[6] = int[6](corner.y, meshGridResolution - corner.y, meshGridResolution - 1 - corner.y, meshGridResolution, 0, meshGridResolution - 1);
  int count = 0;
  for(int indexY = 0; indexY < 6; indexY++){
    int y = candidatesY[indexY];
    if((y < 0) || (y > meshGridResolution)){
      continue;
    }
    for(int indexX = 0; indexX < 6; indexX++){
      int x = candidatesX[indexX];
      if((x < 0) || (x > meshGridResolution) || (meshCornerKey(ivec2(x, y)) != key)){
        continue;
      }
      bool known = false;
      for(int other = 0; other < count; other++){
        if(all(equal(aliases[other], ivec2(x, y)))){
          known = true;
        }
      }
      if((!known) && (count < MESH_MAXIMUM_ALIASES)){
        aliases[count] = ivec2(x, y);
        count++;
      }
    }
  }
  return count;
}

// The keys of the squares that have a corner, each once, in the order the aliases and offsets find them; their count
int meshSquaresAroundCorner(const in uint key, out uint squares[MESH_MAXIMUM_SQUARES_AROUND]){
  ivec2 aliases[MESH_MAXIMUM_ALIASES];
  int countAliases = meshCornerAliases(key, aliases);
  int count = 0;
  for(int aliasIndex = 0; aliasIndex < countAliases; aliasIndex++){
    for(int offsetY = 0; offsetY <= 1; offsetY++){
      for(int offsetX = 0; offsetX <= 1; offsetX++){
        MeshSquare square = meshSquareAt(aliases[aliasIndex] - ivec2(offsetX, offsetY));
        if(!square.valid){
          continue;
        }
        bool known = false;
        for(int other = 0; other < count; other++){
          if(squares[other] == square.key){
            known = true;
          }
        }
        if((!known) && (count < MESH_MAXIMUM_SQUARES_AROUND)){
          squares[count] = square.key;
          count++;
        }
      }
    }
  }
  return count;
}

// The square of a key
MeshSquare meshSquareOfKey(const in uint key){
  return meshSquareAt(ivec2(int(key % uint(meshGridResolution)), int(key / uint(meshGridResolution))));
}

// The sine of an angle from 0 to pi / 2 by its Taylor series up to the 13th power (below half a unit in the last
// place of a float), accurate relative to the result also for small angles, as the sine of a GPU need not be (whose
// error may be absolute and differ from GPU to GPU)
float meshQuarterSine(const in float angle){
  float squared = angle * angle;
  float series = (-1.0 / 39916800.0) + (squared * (1.0 / 6227020800.0));
  series = (1.0 / 362880.0) + (squared * series);
  series = (-1.0 / 5040.0) + (squared * series);
  series = (1.0 / 120.0) + (squared * series);
  series = (-1.0 / 6.0) + (squared * series);
  series = 1.0 + (squared * series);
  return angle * series;
}

// The direction of a point of the octahedral map of the planet (octPlanetUnsignedDecode, equal area, the base axis z)
// without the sine of the GPU and without differences of nearly equal values, so that each component is exact to a few
// units in its last place, also the small ones: the coordinates of the grid are exact in a float (multiples of a power
// of two), and so are the distance d from the equator of the octahedron and r = 1 - |d|; the quarter turn is split
// into its two shares (1 + t and 1 - t of t = (|v| - |u|) / r) worked out from the coordinates directly, its cosine
// the sine of the other share; the height 1 - r^2 as |d| * (2 - |d|). The directions of the corners span a cell of the
// grid by differences of a few millionths, which the cells turn into the derivatives of their map, so that an absolute
// error of the sine there would tilt the normals of the crossings by far more.
vec3 meshOctPlanetUnsignedDecode(const in vec2 coordinates){
  vec2 uv = (coordinates * 2.0) - vec2(1.0);
  vec2 absUV = abs(uv);
  float d = (1.0 - max(absUV.x, absUV.y)) - min(absUV.x, absUV.y);
  float absD = abs(d);
  float r = 1.0 - absD;
  float towardsX = (d >= 0.0) ? absUV.x : (1.0 - absUV.y);
  float towardsY = (d >= 0.0) ? absUV.y : (1.0 - absUV.x);
  float scale = (r > 0.0) ? (1.5707963267948966 / r) : 0.0;
  float height = absD * (2.0 - absD);
  float across = r * sqrt(1.0 + height);
  return vec3(meshQuarterSine(towardsX * scale) * across * ((uv.x >= 0.0) ? 1.0 : -1.0),
              meshQuarterSine(towardsY * scale) * across * ((uv.y >= 0.0) ? 1.0 : -1.0),
              height * ((d >= 0.0) ? 1.0 : -1.0));
}

// The direction of a corner by its canonical coordinates: where its fine sample lies; with the sampling from the
// corners alone (for comparisons) the direction a grid of this resolution of its own would give it
vec3 meshCornerDirectionAt(const in ivec2 canonical){
  vec2 uv;
  int resolution;
  ivec2 column;
  if((meshGridStep > 1) && ((mesh.flags & MESH_FLAG_PHYSICAL_SAMPLING) != 0u)){
    column = canonical * meshGridStep;
    resolution = mesh.fineResolution;
  }else{
    column = canonical;
    resolution = meshGridResolution;
  }
  uv = vec2(column);
  int last = resolution - 1;
  if(column.x == last){
    uv.x -= 0.5;
    if(column.y == last){
      uv.y -= 0.5;
    }
  }else if(column.y == last){
    uv.y -= 0.5;
  }
#if defined(CELL_PASS) && (CELL_PASS == 7)
  // For the spread of the gradients at the crossings of the vertices of a cell (the derivatives of its map from the
  // differences of these directions), where an error of the sine of the GPU would decide otherwise than the CPU
  return meshOctPlanetUnsignedDecode(uv / vec2(float(resolution)));
#else
  return octPlanetUnsignedDecode(uv / vec2(float(resolution)));
#endif
}

// The direction of a corner by its key
vec3 meshCornerDirection(const in uint key){
  return meshCornerDirectionAt(meshCornerCoordinates(key));
}

// The coordinates within a square of a direction: the point where the bilinear blend of the directions of its corners
// points the same way, by Newton steps on its two components across the direction from a start near it; false where
// they do not converge or the point lies on the far side
bool meshInverseBilinear(const in vec3 directions[MESH_SQUARE_CORNERS], const in vec3 direction, const in vec2 start, out vec2 uv){
  vec3 axisA = normalize(cross(direction, (abs(direction.x) < 0.9) ? vec3(1.0, 0.0, 0.0) : vec3(0.0, 1.0, 0.0)));
  vec3 axisB = cross(direction, axisA);
  uv = start;
  for(int iteration = 0; iteration < 16; iteration++){
    vec3 blend = mix(mix(directions[0], directions[1], uv.x), mix(directions[2], directions[3], uv.x), uv.y);
    vec3 alongU = mix(directions[1] - directions[0], directions[3] - directions[2], uv.y);
    vec3 alongV = mix(directions[2] - directions[0], directions[3] - directions[1], uv.x);
    float valueA = dot(blend, axisA);
    float valueB = dot(blend, axisB);
    float ua = dot(alongU, axisA);
    float va = dot(alongV, axisA);
    float ub = dot(alongU, axisB);
    float vb = dot(alongV, axisB);
    float determinant = (ua * vb) - (va * ub);
    if(abs(determinant) < 1e-30){
      return false;
    }
    vec2 stepUV = vec2((valueA * vb) - (va * valueB), (ua * valueB) - (valueA * ub)) / determinant;
    uv -= stepUV;
    // Converged once a step moves the point by less than a millionth of the square: the coordinates are good to
    // about 6e-8 in float, so that steps below that only round (the CPU stops below 1e-12 in double)
    if(all(lessThan(abs(stepUV), vec2(1e-6)))){
      break;
    }
  }
  vec3 blend = mix(mix(directions[0], directions[1], uv.x), mix(directions[2], directions[3], uv.x), uv.y);
  float across = dot(blend, axisA);
  float acrossB = dot(blend, axisB);
  return (dot(blend, direction) > 0.0) && (((across * across) + (acrossB * acrossB)) <= (dot(blend, blend) * 1e-10));
}

// The directions of the corners of a square
void meshSquareDirections(const in MeshSquare square, out vec3 directions[MESH_SQUARE_CORNERS]){
  for(int index = 0; index < MESH_SQUARE_CORNERS; index++){
    directions[index] = meshCornerDirection(square.corners[index]);
  }
}

// The square table entry of a square, as the index of its word, or -1 where its tile has no table
int meshSquareTableWord(const in MeshSquare square, out uvec2 table){
  ivec2 fineColumn = square.coordinates * mesh.step;
  ivec2 tile = fineColumn / ivec2(mesh.tileColumns);
  int tileIndex = (tile.y * volume.tileMapResolution) + tile.x;
  table = VolumeAddresses(mesh.squareDirectory).addresses[tileIndex];
  if(all(equal(table, uvec2(0u)))){
    return -1;
  }
  ivec2 local = square.coordinates - (tile * ivec2(mesh.squaresPerTileAxis));
  return (local.y * mesh.squaresPerTileAxis) + local.x;
}

// The state of a square from its table, zero where its tile has none
uint meshSquareState(const in MeshSquare square){
  uvec2 table;
  int word = meshSquareTableWord(square, table);
  return (word < 0) ? 0u : MeshWords(table).words[word];
}

// The meshlets of the volume in a pool of meshlets of a fixed size. A meshlet: its block key (MESH_MESHLET_FREE for a
// free one), its counts of vertices and triangles with its sub-block, the next meshlet of its block, its bounds and
// its bounding sphere; per vertex its position and its octahedral normal (as the vertices of the surface of the planet)
// and its source (the reference of the cell table it came from, its kind in the two highest bits: a vertex of a cell,
// a ring vertex, a center vertex, or with MESH_MESHLET_SOURCE_SURFACE a vertex of the surface by its index, which the
// seam fills from the drawn surface); per triangle its three local vertex indices as 16 bits each (so that the pool
// is the index buffer of the vertex path as well, see planet_volume_meshlet.glsl); and the list of its
// border vertices (those of the surface, by their local index in a byte each), which the border pass fills every frame
// from the vertices of the surface the frame draws, so that the seam is the surface itself
#include "planet_volume_meshlet.glsl"
#define MESH_MESHLET_SOURCE_SURFACE 3u // the kind of a source in its two highest bits
#define MESH_MESHLET_SOURCE_INDEX_MASK 0x3fffffffu
#define MESH_BLOCK_ENTRY_WORDS 8

layout(buffer_reference, std430, buffer_reference_align = 16) coherent buffer MeshMeshlet {
  uint blockKey;
  uint counts;          // vertices | triangles << 8 | sub-block << 20
  uint next;            // the next meshlet of the block, MESH_MESHLET_NONE at the end
  uint countBorder;     // the border vertices in border
  vec4 boundsMin;       // and the radius of the sphere in .w
  vec4 boundsMax;
  vec4 sphereCenter;
  uvec4 vertices[MESH_MESHLET_VERTICES];
  uint sources[MESH_MESHLET_VERTICES];
  uint indices[MESH_MESHLET_INDEX_WORDS]; // three local indices per triangle as 16 bits each, two to a word, the lower first
  uint border[MESH_MESHLET_VERTICES / 4]; // four local indices per word, the lowest byte first
};

// The counts and the free list of the pool: its capacity, how many meshlets were ever handed out (the high-water mark,
// the free ones among them on the free list), how many are free, how many belong to blocks, what overflowed (1 the
// pool, 2 a cell table) since the CPU last looked, and how many are retired (no longer of a block, but perhaps still
// drawn by a frame, see MeshMeshletRetired), and which faults the guards of the chains and lists of the pool met
// (MESH_FAULT_*, sticky; each a broken invariant, cut short instead of looping on or writing beyond the buffers)
layout(buffer_reference, std430, buffer_reference_align = 16) coherent buffer MeshMeshletControl {
  uint capacity;
  uint highWater;
  uint countFree;
  uint countLive;
  uint overflow;
  uint countRetired;
  uint faults;
  uint unused2;
  uint freeList[];
};

#define MESH_FAULT_CHAIN 1u         // a chain of meshlets said to be longer than the pool, or leading out of it
#define MESH_FAULT_FREE_LIST 2u     // the free list would have grown beyond the pool (a meshlet freed twice)
#define MESH_FAULT_RETIRED_LIST 4u  // the retired chains would have grown beyond the pool
#define MESH_FAULT_FREE_COUNT 8u    // the free list found holding more meshlets than the pool
#define MESH_FAULT_CAPACITY 16u     // the capacity in the counts differs from the one the CPU gave the pool
#define MESH_FAULT_FREE_ENTRY 32u   // an entry of the free list outside of the meshlets handed out, or not free
#define MESH_FAULT_DOUBLE_FREE 64u  // a meshlet given back that was free already (or two chains with a common end)

// The retired chains of meshlets: per chain its first meshlet, its count and the number of the first snapshot of the
// render data it is no longer in; given back to the pool by the release pass once the render data of that snapshot or
// a later one is published and no frame draws an older one any more
layout(buffer_reference, std430, buffer_reference_align = 16) coherent buffer MeshMeshletRetired {
  uint count;
  uint unused0;
  uint unused1;
  uint unused2;
  uvec4 entries[];
};

#define MESH_OVERFLOW_POOL 1u
#define MESH_OVERFLOW_CELLS 2u

// A meshlet of the pool by its index
MeshMeshlet meshMeshlet(const in uint index){
  return MeshMeshlet(volumeAddressOffset(mesh.meshletPool, index * MESH_MESHLET_BYTES));
}

// The bounds of a meshlet from its vertices, and its bounding sphere (around the middle of its bounds, as on the CPU);
// the w of the upper bound kept (the number of the snapshot a head of a chain is first in, see pass 13 of the cells,
// which the border pass must not touch on published meshlets)
void meshMeshletBounds(const in MeshMeshlet meshlet, const in uint countVertices){
  vec3 boundsMin = vec3(uintBitsToFloat(0x7f800000u));
  vec3 boundsMax = vec3(-uintBitsToFloat(0x7f800000u));
  for(uint vertexIndex = 0u; vertexIndex < countVertices; vertexIndex++){
    vec3 position = uintBitsToFloat(meshlet.vertices[vertexIndex].xyz);
    boundsMin = min(boundsMin, position);
    boundsMax = max(boundsMax, position);
  }
  vec3 center = (boundsMin + boundsMax) * 0.5;
  float radius = 0.0;
  for(uint vertexIndex = 0u; vertexIndex < countVertices; vertexIndex++){
    radius = max(radius, length(uintBitsToFloat(meshlet.vertices[vertexIndex].xyz) - center));
  }
  meshlet.boundsMin = vec4(boundsMin, radius);
  meshlet.boundsMax.xyz = boundsMax;
//meshlet.boundsMax = vec4(boundsMax, 0.0);
  meshlet.sphereCenter = vec4(center, 0.0);
}

// The capacity of the pool as the CPU gave it (the mesh info), the fault noted where the counts of the pool hold
// another one (the bound of every index into the pool and its lists, whatever the counts say)
uint meshPoolCapacity(const in MeshMeshletControl control){
  uint capacity = mesh.meshletCapacity;
  if(control.capacity != capacity){
    atomicOr(control.faults, MESH_FAULT_CAPACITY);
  }
  return capacity;
}

// Gives a chain of meshlets back to the pool
void freeMeshletChain(const in MeshMeshletControl control, const in uint head, const in uint count){
  uint capacity = meshPoolCapacity(control);
  // No chain is longer than the pool (else it loops on a cycle)
  if(count > capacity){
    atomicOr(control.faults, MESH_FAULT_CHAIN);
  }
  uint index = head;
  uint step = 0u;
  bool broken = false;
  for(; (step < min(count, capacity)) && (index != MESH_MESHLET_NONE); step++){
    // Never out of the pool
    if(index >= capacity){
      atomicOr(control.faults, MESH_FAULT_CHAIN);
      broken = true;
      break;
    }
    MeshMeshlet meshlet = meshMeshlet(index);
    // Taken over once: a meshlet free already (given back twice, or two chains with a common end) is not given back
    // again, nor is the chain followed on from it
    if(atomicExchange(meshlet.blockKey, MESH_MESHLET_FREE) == MESH_MESHLET_FREE){
      atomicOr(control.faults, MESH_FAULT_DOUBLE_FREE);
      broken = true;
      break;
    }
    uint next = meshlet.next;
    // meshlet.blockKey = MESH_MESHLET_FREE;
    meshlet.next = MESH_MESHLET_NONE;
    // Never beyond the free list (a meshlet freed twice): the slot taken back and the fault noted
    uint slot = atomicAdd(control.countFree, 1u);
    if(slot < capacity){
      control.freeList[slot] = index;
    }else{
      atomicAdd(control.countFree, 0xffffffffu);
      atomicOr(control.faults, MESH_FAULT_FREE_LIST);
    }
    index = next;
  }
  // As many meshlets as the chain says, and its end after the last: a chain that ends early (or goes on) is broken
  if((!broken) && (count > 0u) && ((step != count) || (index != MESH_MESHLET_NONE))){
    atomicOr(control.faults, MESH_FAULT_CHAIN);
  }
}

// The entry of a block of the meshing in the block table of its tile (the first meshlet of its chain, their count, and
// its bounds), as the index of its first word, or -1 where its tile has no table
int meshBlockEntryWord(const in ivec3 block, out uvec2 table){
  ivec2 tile = block.xy / ivec2(mesh.blocksPerTileAxis);
  table = VolumeAddresses(mesh.blockDirectory).addresses[(tile.y * volume.tileMapResolution) + tile.x];
  if(all(equal(table, uvec2(0u)))){
    return -1;
  }
  ivec2 local = block.xy - (tile * ivec2(mesh.blocksPerTileAxis));
  return (((((block.z * mesh.blocksPerTileAxis) + local.y) * mesh.blocksPerTileAxis) + local.x)) * MESH_BLOCK_ENTRY_WORDS;
}

#endif
