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

// The corners of a triangle of a square as offsets of its corners in units of the stride (x, y), the first or the
// second triangle, in the order that faces outwards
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
