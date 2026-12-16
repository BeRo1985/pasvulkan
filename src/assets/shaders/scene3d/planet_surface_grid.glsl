#ifndef PLANET_SURFACE_GRID_GLSL
#define PLANET_SURFACE_GRID_GLSL

// The triangles of the surface of a planet over its octahedral map, the one rule that every path which draws the
// surface follows; the twin of TpvScene3DPlanetSurfaceGrid (PasVulkan.Scene3D.Planet.SurfaceGrid.pas), whose comment
// describes it. All of it is decided on grid coordinates alone, so that the CPU and the GPU agree exactly.

// The vertex of a corner at unwrapped grid coordinates within [0, R] on both axes, wrapped in the grid of the stride
// (R / aStride per axis): mirrored on both axes where it went over an odd number of folds, then scaled back
uvec2 planetSurfaceGridWrapVertex(const in uvec2 aXY, const in uint aStride, const in uint aResolution){
  uint lodResolution = aResolution / aStride;
  uvec2 lodXY = aXY / aStride;
  bvec2 folds = greaterThanEqual(lodXY, uvec2(lodResolution));
  lodXY -= uvec2(folds) * lodResolution;
  if(folds.x != folds.y){
    lodXY = uvec2(lodResolution - 1u) - lodXY;
  }
  return lodXY * aStride;
}

// The index of the vertex at coordinates within the map in the vertex buffer of the tiles
uint planetSurfaceGridVertexIndex(const in uvec2 aXY, const in uint aTileResolution, const in uint aTileMapResolution){
  uvec2 tile = aXY / aTileResolution;
  uvec2 local = aXY - (tile * aTileResolution);
  return (((tile.y * aTileMapResolution) + tile.x) * (aTileResolution * aTileResolution)) + ((local.y * aTileResolution) + local.x);
}

// Whether the square at its lowest corner is drawn: not the second place of a square of the band, nor the one in the
// middle of the fold
bool planetSurfaceGridSquareDrawn(const in uvec2 aXY, const in uint aStride, const in uint aResolution){
  uint last = aResolution - aStride;
  return !(((aXY.x == last) && (aXY.y < last) && ((aXY.y * 2u) >= (last - aStride))) ||
           ((aXY.y == last) && (aXY.x < last) && ((aXY.x * 2u) >= (last - aStride))));
}

// Whether the diagonal of the square runs from its lowest to its highest corner (else from its corner (s, 0) to its
// corner (0, s))
bool planetSurfaceGridSquareDiagonal(const in uvec2 aXY, const in uint aStride, const in uint aResolution){
  uint middle = aResolution >> 1u;
  uint last = aResolution - aStride;
  return ((aXY.x == last) && (aXY.y == last)) || ((aXY.x < middle) != (aXY.y < middle));
}

// The most vertices and triangles of a meshlet, the squares per side of a block of squares, the squares of the band
// per meshlet (TpvScene3DPlanetSurfaceGrid)
#define PLANET_SURFACE_GRID_MESHLET_VERTICES 81
#define PLANET_SURFACE_GRID_MESHLET_TRIANGLES 128
#define PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE 8
#define PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET 32

// A fan of triangles from the vertex at from to the vertex at to in steps equal steps around the apex (TFan)
struct PlanetSurfaceGridFan {
  ivec2 from;
  ivec2 to;
  ivec2 apex;
  int steps;
};

// The vertex of a step of a fan
ivec2 planetSurfaceGridFanVertex(const in PlanetSurfaceGridFan aFan, const in int aStep){
  ivec2 delta = aFan.to - aFan.from;
  return aFan.from + (sign(delta) * ((abs(delta) * aStep) / aFan.steps));
}

// The triangles of the square of the stride at aSquare (in squares of the stride) within a tile above the finest step
// as fans, their count (TileSquareFans)
int planetSurfaceGridTileSquareFans(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution,
                                    const in ivec2 aSquare, out PlanetSurfaceGridFan aFans[3]){
  int resolution = aTileResolution * aTileMapResolution;
  ivec2 lowest = aTile * aTileResolution;
  ivec2 highest = min(lowest + ivec2(aTileResolution), ivec2(resolution - 1));
  int count = aTileResolution / aStride;
  ivec2 c00 = lowest + (aSquare * aStride);
  ivec2 c11 = min(c00 + ivec2(aStride), highest);
  ivec2 c10 = ivec2(c11.x, c00.y);
  ivec2 c01 = ivec2(c00.x, c11.y);
  int fans = 0;
  for(int index = 0; index < 3; index++){
    aFans[index].from = ivec2(0);
    aFans[index].to = ivec2(0);
    aFans[index].apex = ivec2(0);
    aFans[index].steps = 1;
  }
  if((aStride == 2) && (((c00.x == (resolution - 2)) && (c00.y == 0)) || ((c00.x == 0) && (c00.y == (resolution - 2))))){
    // The shortened square at the corner of the map next to the pole: the pentagon by its other diagonal
    if(c00.y == 0){
      aFans[0].from = ivec2(resolution - 2, 0); aFans[0].to = ivec2(resolution - 1, 0); aFans[0].apex = ivec2(resolution - 1, 1);
      aFans[1].from = ivec2(resolution - 2, 0); aFans[1].to = ivec2(resolution - 1, 1); aFans[1].apex = ivec2(resolution - 2, 2);
      aFans[2].from = ivec2(resolution - 1, 1); aFans[2].to = ivec2(resolution - 1, 2); aFans[2].apex = ivec2(resolution - 2, 2);
    }else{
      aFans[0].from = ivec2(0, resolution - 2); aFans[0].to = ivec2(1, resolution - 1); aFans[0].apex = ivec2(0, resolution - 1);
      aFans[1].from = ivec2(0, resolution - 2); aFans[1].to = ivec2(2, resolution - 2); aFans[1].apex = ivec2(1, resolution - 1);
      aFans[2].from = ivec2(1, resolution - 1); aFans[2].to = ivec2(2, resolution - 2); aFans[2].apex = ivec2(2, resolution - 1);
    }
    return 3;
  }
  bool ring = (aSquare.x == 0) || (aSquare.y == 0) || (aSquare.x == (count - 1)) || (aSquare.y == (count - 1));
  bool diagonal;
  if(ring && ((aSquare.x == 0) || (aSquare.x == (count - 1))) && ((aSquare.y == 0) || (aSquare.y == (count - 1)))){
    // A corner of the ring: the diagonal through the corner of the tile
    diagonal = (aSquare.x == 0) == (aSquare.y == 0);
  }else{
    diagonal = planetSurfaceGridSquareDiagonal(uvec2(c00), uint(aStride), uint(resolution));
  }
  ivec2 triangles[6];
  if(diagonal){
    triangles[0] = c00; triangles[1] = c10; triangles[2] = c11;
    triangles[3] = c00; triangles[4] = c11; triangles[5] = c01;
  }else{
    triangles[0] = c00; triangles[1] = c10; triangles[2] = c01;
    triangles[3] = c10; triangles[4] = c11; triangles[5] = c01;
  }
  for(int triangle = 0; triangle < 2; triangle++){
    ivec2 a = triangles[(triangle * 3) + 0];
    ivec2 b = triangles[(triangle * 3) + 1];
    ivec2 c = triangles[(triangle * 3) + 2];
    // On the ring the side on the border of the tile (if any) as the fan over the vertices of the border, else single;
    // the sides in the order (a, b), (b, c), (c, a), each time the corners turned on by one
    bool onBorder = false;
    for(int side = 0; side < 3; side++){
      onBorder = ring && (((a.x == b.x) && ((a.x == lowest.x) || (a.x == highest.x))) || ((a.y == b.y) && ((a.y == lowest.y) || (a.y == highest.y))));
      if(onBorder){
        break;
      }
      ivec2 t = a; a = b; b = c; c = t;
    }
    aFans[fans].from = a;
    aFans[fans].to = b;
    aFans[fans].apex = c;
    aFans[fans].steps = onBorder ? max(abs(b.x - a.x), abs(b.y - a.y)) : 1;
    fans++;
  }
  return fans;
}

// The squares of the ring of a tile at a stride above the finest step (TileRingSquares)
int planetSurfaceGridTileRingSquares(const in int aTileResolution, const in int aStride){
  return (4 * (aTileResolution / aStride)) - 4;
}

// The square of the ring of a tile by its index in the order around it (TileRingSquare)
ivec2 planetSurfaceGridTileRingSquare(const in int aTileResolution, const in int aStride, const in int aIndex){
  int count = aTileResolution / aStride;
  if(aIndex < count){
    return ivec2(aIndex, 0);
  }else if(aIndex < ((2 * count) - 1)){
    return ivec2(count - 1, (aIndex - count) + 1);
  }else if(aIndex < ((3 * count) - 2)){
    return ivec2((count - 2) - (aIndex - ((2 * count) - 1)), count - 1);
  }else{
    return ivec2(0, (count - 2) - (aIndex - ((3 * count) - 2)));
  }
}

// The squares of the ring per meshlet at a stride (TileRingSquaresPerMeshlet)
int planetSurfaceGridTileRingSquaresPerMeshlet(const in int aStride){
  return max(1, min(PLANET_SURFACE_GRID_MESHLET_VERTICES / ((2 * aStride) + 4), PLANET_SURFACE_GRID_MESHLET_TRIANGLES / (2 * aStride)));
}

// The meshlets of a tile at a stride (TileMeshletCounts): x those of the squares within the ring (at the finest step
// all), y those of the ring, z those of the band beyond the last column, w those of the band beyond the last row
ivec4 planetSurfaceGridTileMeshletCounts(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution){
  int perSide = ((aTileResolution / aStride) + (PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE - 1)) / PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE;
  ivec4 counts = ivec4(perSide * perSide, 0, 0, 0);
  if(aStride > 1){
    int perMeshlet = planetSurfaceGridTileRingSquaresPerMeshlet(aStride);
    counts.y = (planetSurfaceGridTileRingSquares(aTileResolution, aStride) + (perMeshlet - 1)) / perMeshlet;
    int resolution = aTileResolution * aTileMapResolution;
    if(aTile.x == (aTileMapResolution - 1)){
      counts.z = (aTileResolution + (PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET - 1)) / PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET;
    }
    if(aTile.y == (aTileMapResolution - 1)){
      int rowSquares = min((aTile.x + 1) * aTileResolution, resolution - 1) - (aTile.x * aTileResolution);
      counts.w = (rowSquares + (PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET - 1)) / PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET;
    }
  }
  return counts;
}

// The chunks of aChunkTriangles triangles that a meshlet of each kind needs at most at a stride: x a block of squares
// (128 triangles), y a meshlet of the ring (two fans of the stride per square), z a meshlet of the band (two
// triangles per square)
uvec3 planetSurfaceGridMeshletChunks(const in uint aStride, const in uint aChunkTriangles){
  uint ringTriangles = min(uint(PLANET_SURFACE_GRID_MESHLET_TRIANGLES),
                           uint(planetSurfaceGridTileRingSquaresPerMeshlet(int(aStride))) * (2u * aStride));
  return (uvec3(uint(PLANET_SURFACE_GRID_MESHLET_TRIANGLES), ringTriangles, 2u * uint(PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET)) +
          uvec3(aChunkTriangles - 1u)) / uvec3(aChunkTriangles);
}

// A meshlet of the ring of a tile: its vertices and triangles, with every fan of its squares its own vertices (the
// vertices of the steps, then the apex)
void planetSurfaceGridRingMeshletCounts(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution,
                                        const in int aMeshlet, out int aVertices, out int aTriangles){
  int perMeshlet = planetSurfaceGridTileRingSquaresPerMeshlet(aStride);
  int first = aMeshlet * perMeshlet;
  int last = min(first + perMeshlet, planetSurfaceGridTileRingSquares(aTileResolution, aStride));
  aVertices = 0;
  aTriangles = 0;
  for(int index = first; index < last; index++){
    PlanetSurfaceGridFan fans[3];
    int count = planetSurfaceGridTileSquareFans(aTile, aStride, aTileResolution, aTileMapResolution,
                                                planetSurfaceGridTileRingSquare(aTileResolution, aStride, index), fans);
    for(int fan = 0; fan < count; fan++){
      aVertices += fans[fan].steps + 2;
      aTriangles += fans[fan].steps;
    }
  }
}

// The vertex of a meshlet of the ring at its index (its map coordinates), and the local vertices of a triangle of it
// at its index; false where the index lies beyond the meshlet
bool planetSurfaceGridRingMeshletElement(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution,
                                         const in int aMeshlet, const in int aVertex, const in int aTriangle,
                                         out ivec2 aVertexCoordinates, out uvec3 aTriangleVertices){
  int perMeshlet = planetSurfaceGridTileRingSquaresPerMeshlet(aStride);
  int first = aMeshlet * perMeshlet;
  int last = min(first + perMeshlet, planetSurfaceGridTileRingSquares(aTileResolution, aStride));
  int vertexBase = 0;
  int triangleBase = 0;
  bool foundVertex = false;
  bool foundTriangle = false;
  aVertexCoordinates = ivec2(0);
  aTriangleVertices = uvec3(0u);
  for(int index = first; index < last; index++){
    PlanetSurfaceGridFan fans[3];
    int count = planetSurfaceGridTileSquareFans(aTile, aStride, aTileResolution, aTileMapResolution,
                                                planetSurfaceGridTileRingSquare(aTileResolution, aStride, index), fans);
    for(int fan = 0; fan < count; fan++){
      int steps = fans[fan].steps;
      if((!foundVertex) && (aVertex >= vertexBase) && (aVertex < (vertexBase + steps + 2))){
        int local = aVertex - vertexBase;
        aVertexCoordinates = (local <= steps) ? planetSurfaceGridFanVertex(fans[fan], local) : fans[fan].apex;
        foundVertex = true;
      }
      if((!foundTriangle) && (aTriangle >= triangleBase) && (aTriangle < (triangleBase + steps))){
        int local = aTriangle - triangleBase;
        aTriangleVertices = uvec3(uint(vertexBase + local), uint(vertexBase + local + 1), uint(vertexBase + steps + 1));
        foundTriangle = true;
      }
      vertexBase += steps + 2;
      triangleBase += steps;
    }
  }
  return foundVertex || foundTriangle;
}

// The corners of a triangle of a square as offsets of its corners in units of the stride (x, y), the first or the
// second triangle, in the order that faces outwards
void planetSurfaceGridTriangleCorners(const in bool aDiagonal, const in bool aSecond, out uvec2 aCorner0, out uvec2 aCorner1, out uvec2 aCorner2);

// The kind of a meshlet of a tile by its index (0 a block of squares, 1 the ring, 2 the band beyond the last column,
// 3 the band beyond the last row) and its index within its kind, from the counts of the kinds
void planetSurfaceGridMeshletKind(const in ivec4 aCounts, const in uint aMeshlet, out uint aKind, out uint aInKind){
  uint meshlet = aMeshlet;
  aKind = 0u;
  for(uint kind = 0u; kind < 3u; kind++){
    if(meshlet < uint(aCounts[kind])){
      break;
    }
    meshlet -= uint(aCounts[kind]);
    aKind = kind + 1u;
  }
  aInKind = meshlet;
}

// The vertices (x) and triangles (y) of a meshlet of a tile at a stride
uvec2 planetSurfaceGridMeshletSize(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution,
                                   const in uint aKind, const in uint aInKind){
  if(aKind == 0u){
    return uvec2((uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE) + 1u) * (uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE) + 1u),
                 uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE * PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE) * 2u);
  }else if(aKind == 1u){
    int countVertices, countTriangles;
    planetSurfaceGridRingMeshletCounts(aTile, aStride, aTileResolution, aTileMapResolution, int(aInKind), countVertices, countTriangles);
    return uvec2(uint(countVertices), uint(countTriangles));
  }else{
    int resolution = aTileResolution * aTileMapResolution;
    int first = ((aKind == 2u) ? (aTile.y * aTileResolution) : (aTile.x * aTileResolution)) + (int(aInKind) * PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET);
    int limit = (aKind == 2u) ? ((aTile.y + 1) * aTileResolution) : min((aTile.x + 1) * aTileResolution, resolution - 1);
    uint squares = uint(min(PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET, limit - first));
    return uvec2((squares + 1u) * 2u, squares * 2u);
  }
}

// A vertex of a meshlet: its unwrapped map coordinates and the stride of the grid they wrap in. A block of squares has
// the (K + 1)^2 corners of its squares of the stride; the ring the vertices of each fan of its squares (those of the
// steps, then the apex); the band the vertices of the last column (row) within the map, then those beyond the fold
uvec2 planetSurfaceGridMeshletVertex(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution,
                                     const in uint aKind, const in uint aInKind, const in uint aVertex, out uint aWrapStride){
  int resolution = aTileResolution * aTileMapResolution;
  if(aKind == 0u){
    uint perSide = uint(aTileResolution / (PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE * aStride));
    uvec2 base = (uvec2(aInKind % perSide, aInKind / perSide) * uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE)) +
                 uvec2(aVertex % (uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE) + 1u), aVertex / (uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE) + 1u));
    aWrapStride = uint(aStride);
    return (uvec2(aTile) * uint(aTileResolution)) + (base * uint(aStride));
  }else if(aKind == 1u){
    ivec2 vertexCoordinates;
    uvec3 unused;
    planetSurfaceGridRingMeshletElement(aTile, aStride, aTileResolution, aTileMapResolution, int(aInKind), int(aVertex), -1, vertexCoordinates, unused);
    aWrapStride = 1u;
    return uvec2(vertexCoordinates);
  }else{
    uvec2 size = planetSurfaceGridMeshletSize(aTile, aStride, aTileResolution, aTileMapResolution, aKind, aInKind);
    uint squares = size.y >> 1u;
    uint first = ((aKind == 2u) ? (uint(aTile.y) * uint(aTileResolution)) : (uint(aTile.x) * uint(aTileResolution))) +
                 (aInKind * uint(PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET));
    uint along = first + ((aVertex <= squares) ? aVertex : (aVertex - (squares + 1u)));
    uint across = (aVertex <= squares) ? uint(resolution - 1) : uint(resolution);
    aWrapStride = 1u;
    return (aKind == 2u) ? uvec2(across, along) : uvec2(along, across);
  }
}

// A triangle of a meshlet: the vertices of the meshlet at its corners, the square it belongs to (in map coordinates,
// its lowest corner) and whether it is the second of that square (for the cut of a block of squares); false where the
// rule of the surface grid does not draw it there (the second place of a square of the band, the squares of the ring
// within a block above the finest step, which the meshlets of the ring draw)
bool planetSurfaceGridMeshletTriangle(const in ivec2 aTile, const in int aStride, const in int aTileResolution, const in int aTileMapResolution,
                                      const in uint aKind, const in uint aInKind, const in uint aTriangle,
                                      out uvec3 aVertices, out uvec2 aSquare, out bool aSecond){
  uint resolution = uint(aTileResolution * aTileMapResolution);
  aVertices = uvec3(0u);
  aSquare = uvec2(0u);
  aSecond = (aTriangle & 1u) != 0u;
  if(aKind == 0u){
    const uint k = uint(PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE);
    uint perSide = uint(aTileResolution / (PLANET_SURFACE_GRID_MESHLET_SQUARES_PER_SIDE * aStride));
    uint quad = aTriangle >> 1u;
    uvec2 q = uvec2(quad % k, quad / k);
    uvec2 squareIJ = (uvec2(aInKind % perSide, aInKind / perSide) * k) + q;
    aSquare = (uvec2(aTile) * uint(aTileResolution)) + (squareIJ * uint(aStride));
    uvec2 corners[3];
    planetSurfaceGridTriangleCorners(planetSurfaceGridSquareDiagonal(aSquare, uint(aStride), resolution), aSecond, corners[0], corners[1], corners[2]);
    aVertices = uvec3(((q.y + corners[0].y) * (k + 1u)) + (q.x + corners[0].x),
                      ((q.y + corners[1].y) * (k + 1u)) + (q.x + corners[1].x),
                      ((q.y + corners[2].y) * (k + 1u)) + (q.x + corners[2].x));
    uint squaresPerSide = uint(aTileResolution / aStride);
    bool ring = (aStride > 1) && ((squareIJ.x == 0u) || (squareIJ.y == 0u) || (squareIJ.x == (squaresPerSide - 1u)) || (squareIJ.y == (squaresPerSide - 1u)));
    return (!ring) && planetSurfaceGridSquareDrawn(aSquare, uint(aStride), resolution);
  }else if(aKind == 1u){
    ivec2 unused;
    planetSurfaceGridRingMeshletElement(aTile, aStride, aTileResolution, aTileMapResolution, int(aInKind), -1, int(aTriangle), unused, aVertices);
    return true;
  }else{
    uvec2 size = planetSurfaceGridMeshletSize(aTile, aStride, aTileResolution, aTileMapResolution, aKind, aInKind);
    uint squares = size.y >> 1u;
    uint square = aTriangle >> 1u;
    uint first = ((aKind == 2u) ? (uint(aTile.y) * uint(aTileResolution)) : (uint(aTile.x) * uint(aTileResolution))) +
                 (aInKind * uint(PLANET_SURFACE_GRID_BAND_SQUARES_PER_MESHLET));
    aSquare = (aKind == 2u) ? uvec2(resolution - 1u, first + square) : uvec2(first + square, resolution - 1u);
    uvec2 corners[3];
    planetSurfaceGridTriangleCorners(planetSurfaceGridSquareDiagonal(aSquare, 1u, resolution), aSecond, corners[0], corners[1], corners[2]);
    // A corner (x, y) of the square: along the band its offset, over the fold the vertices beyond
    aVertices = (aKind == 2u) ? uvec3(square + corners[0].y + (corners[0].x * (squares + 1u)),
                                      square + corners[1].y + (corners[1].x * (squares + 1u)),
                                      square + corners[2].y + (corners[2].x * (squares + 1u)))
                              : uvec3(square + corners[0].x + (corners[0].y * (squares + 1u)),
                                      square + corners[1].x + (corners[1].y * (squares + 1u)),
                                      square + corners[2].x + (corners[2].y * (squares + 1u)));
    return planetSurfaceGridSquareDrawn(aSquare, 1u, resolution);
  }
}

// The corners of a triangle of a square (declared above)
void planetSurfaceGridTriangleCorners(const in bool aDiagonal, const in bool aSecond, out uvec2 aCorner0, out uvec2 aCorner1, out uvec2 aCorner2){
  if(aDiagonal){
    aCorner0 = uvec2(0u, 0u);
    aCorner1 = aSecond ? uvec2(1u, 1u) : uvec2(1u, 0u);
    aCorner2 = aSecond ? uvec2(0u, 1u) : uvec2(1u, 1u);
  }else{
    aCorner0 = aSecond ? uvec2(1u, 0u) : uvec2(0u, 0u);
    aCorner1 = aSecond ? uvec2(1u, 1u) : uvec2(1u, 0u);
    aCorner2 = uvec2(0u, 1u);
  }
}

#endif
