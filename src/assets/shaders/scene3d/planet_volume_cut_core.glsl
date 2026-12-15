#ifndef PLANET_VOLUME_CUT_CORE_GLSL
#define PLANET_VOLUME_CUT_CORE_GLSL

// The cut of the surface of a planet by its volume, independent of where its parameters come from: the cut mask (one
// bit per square of the fine columns, a cut square of the meshing grid sets all of its fine squares), the fine columns
// per axis, the fine columns per square of the meshing grid (step) and the vertices of the surface per axis. The twin
// of SquareCut, SurfaceSquareCut and SurfaceTriangleCut of TpvScene3DPlanetVolumeMesher. planet_volume_cut.glsl reads
// the parameters from planetData, the pass of the cut lists from its push constants.
//
// Requires GL_EXT_buffer_reference2 and GL_EXT_buffer_reference_uvec2.

#include "planet_surface_grid.glsl"

layout(buffer_reference, std430, buffer_reference_align = 4) readonly buffer PlanetVolumeCutMaskWords {
  uint words[];
};

struct PlanetVolumeCutContext {
  uvec2 mask;                // the address of the cut mask
  uint fineResolution;       // fine columns per axis
  uint step;                 // fine columns per square of the meshing grid and axis
  uint surfaceResolution;    // vertices of the surface per axis
};

// Whether a fine square is set in the cut mask, by its coordinates within the map; the fine squares of the square of
// the meshing grid that falls together in the middle of a folded edge (no area, never set) stand for the square next
// to it within the map, whose side towards it runs over the fold (VolumeSquareCutForSurface of the mesher)
bool planetVolumeCutFine(const in PlanetVolumeCutContext context, in uvec2 fine){
  uint resolution = context.fineResolution / context.step;
  uvec2 square = fine / context.step;
  if((square.x == (resolution - 1u)) && ((square.y * 2u) == (resolution - 2u))){
    fine.x -= context.step;
  }else if((square.y == (resolution - 1u)) && ((square.x * 2u) == (resolution - 2u))){
    fine.y -= context.step;
  }
  uint index = (fine.y * context.fineResolution) + fine.x;
  return (PlanetVolumeCutMaskWords(context.mask).words[index >> 5u] & (1u << (index & 31u))) != 0u;
}

// Whether a square of the surface is cut, by its lowest corner within the map (SurfaceSquareCut of the mesher): the
// fine square at its lowest corner (the meshing cuts whole squares of the surface, as a square of the surface covers a
// whole number of fine squares, or a fine square a whole number of squares of the surface); a square of the surface in
// the last column (or row) of the map is there twice with the same corners, the second at the row mirrored over the
// fold, and lies over the fold between two squares of the meshing grid where both grids differ in parity, so it is cut
// where the fine square of either of its coordinates is
bool planetVolumeCutSquare(const in PlanetVolumeCutContext context, const in uvec2 aSquare){
  uint last = context.surfaceResolution - 1u;
  bool cut = planetVolumeCutFine(context, (aSquare * context.fineResolution) / context.surfaceResolution);
  if((!cut) && (aSquare.x == last) && (aSquare.y != last)){
    cut = planetVolumeCutFine(context, (uvec2(last, (last - 1u) - aSquare.y) * context.fineResolution) / context.surfaceResolution);
  }
  if((!cut) && (aSquare.y == last) && (aSquare.x != last)){
    cut = planetVolumeCutFine(context, (uvec2((last - 1u) - aSquare.x, last) * context.fineResolution) / context.surfaceResolution);
  }
  return cut;
}

// The triangles of the surface whose cut the ways of the sides over the folds change against the cut of whole squares
// (FoldFlips of the mesher): per entry the square at along columns towards the fold from the column of the inside corner
// of the side and across rows from its row, the corner of the square at the right angle of the triangle (along,
// across), and the kind (0 the side with its square below, in the rows of the square; 1 the same side beyond the fold,
// in the rows of the square mirrored there; 2 the side with its square above, in the rows of the square); the entries
// for two squares of the surface per square of the grid first, those for four after them (none for one)
const ivec4 PLANET_VOLUME_FOLD_FLIPS[34] = ivec4[34](
  // Two squares of the surface per square of the grid: along, across, corner along + 2 * corner across, kind
  ivec4(0, 0, 1, 0), ivec4(1, 1, 1, 0), ivec4(0, -1, 3, 1), ivec4(1, 0, 1, 2),
  // Four squares of the surface per square of the grid
  ivec4(0, 0, 1, 0), ivec4(0, 0, 2, 0), ivec4(0, 1, 1, 0), ivec4(1, 0, 1, 0), ivec4(1, 0, 2, 0), ivec4(1, 1, 1, 0),
  ivec4(1, 1, 2, 0), ivec4(1, 2, 1, 0), ivec4(2, 0, 1, 0), ivec4(2, 0, 2, 0), ivec4(2, 1, 1, 0), ivec4(2, 1, 2, 0),
  ivec4(2, 2, 1, 0), ivec4(2, 2, 2, 0), ivec4(2, 3, 1, 0), ivec4(3, 3, 1, 0), ivec4(3, 3, 2, 0), ivec4(3, 4, 1, 0),
  ivec4(0, -1, 3, 1), ivec4(1, -2, 3, 1), ivec4(1, -1, 0, 1), ivec4(1, -1, 3, 1), ivec4(2, -2, 0, 1), ivec4(2, -2, 3, 1),
  ivec4(2, -1, 0, 1), ivec4(2, -1, 3, 1),
  ivec4(2, 0, 1, 2), ivec4(3, 0, 1, 2), ivec4(3, 0, 2, 2), ivec4(3, 1, 1, 2)
);

// The squares of the surface per square of the meshing grid and axis
int planetVolumeCutSurfaceSub(const in PlanetVolumeCutContext context){
  return max(1, int(context.surfaceResolution / (context.fineResolution / context.step)));
}

// Whether the square of the band of the last column (transposed: row) of the meshing grid at its row (column) is cut
bool planetVolumeCutBand(const in PlanetVolumeCutContext context, const in int aSquare, const in bool aTransposed){
  uint last = context.fineResolution - context.step;
  uint at = uint(aSquare) * context.step;
  return planetVolumeCutFine(context, aTransposed ? uvec2(at, last) : uvec2(last, at));
}

// Whether the sides over the fold of the last column (transposed: row) change the cut of the triangle of the surface in
// the square at k along and j across that fold with its right angle at the corner (cornerK, cornerJ) of its square, an
// odd number of times (FoldFlipped of the mesher)
bool planetVolumeCutFoldFlipped(const in PlanetVolumeCutContext context, const in int k, const in int j, const in int cornerK,
                                const in int cornerJ, const in bool aTransposed){
  int surfaceSub = planetVolumeCutSurfaceSub(context);
  int inside = int(context.surfaceResolution) - surfaceSub;
  int along = k - inside;
  int resolution = int(context.fineResolution / context.step);
  bool flipped = false;
  // The side through the middle of the folded edge runs straight along the line of its inside corner: the squares of the
  // surface between that line and the fold in the rows before the middle lie on the side of the last square of the band
  // before the middle, and take its cut alone rather than the cut of the square next to the middle within the map, those
  // of the band (cut by either of their coordinates) included
  int middle = int(context.surfaceResolution >> 1u);
  if((along >= 0) && (j >= (middle - surfaceSub)) && (j < middle)){
    bool lastCut = planetVolumeCutBand(context, (resolution >> 1) - 2, aTransposed);
    bool middleCut = planetVolumeCutBand(context, (resolution >> 1) - 1, aTransposed);
    flipped = (along <= (surfaceSub - 2)) ? (lastCut != middleCut) : (middleCut && !lastCut);
  }
  if((along >= 0) && (surfaceSub > 1)){
    int first = (surfaceSub == 2) ? 0 : 4;
    int count = (surfaceSub == 2) ? 4 : 30;
    int corner = cornerK + (cornerJ * 2);
    for(int index = first; index < (first + count); index++){
      ivec4 flip = PLANET_VOLUME_FOLD_FLIPS[index];
      if((flip.x != along) || (flip.z != corner)){
        continue;
      }
      int row = (flip.w == 0) ? (j - flip.y) : ((flip.w == 1) ? ((inside + flip.y) - j) : ((j - flip.y) + surfaceSub));
      if((row < surfaceSub) || ((row % surfaceSub) != 0)){
        continue;
      }
      int square = (row / surfaceSub) - 1;
      int neighbor = (flip.w == 2) ? (square - 1) : (square + 1);
      if((neighbor < 0) || ((square * 2) >= (resolution - 2)) || ((flip.w != 2) && ((square * 2) == (resolution - 4)))){
        continue;
      }
      if(planetVolumeCutBand(context, square, aTransposed) && !planetVolumeCutBand(context, neighbor, aTransposed)){
        flipped = !flipped;
      }
    }
  }
  return flipped;
}

// Whether a triangle of the surface is cut (SurfaceTriangleCut of the mesher): the square at its lowest corner within the
// map cut, unless the ways of the sides over the folds run through it on its other side; aSecond its second triangle
// (planet_surface_grid.glsl)
bool planetVolumeCutTriangle(const in PlanetVolumeCutContext context, const in uvec2 aSquare, const in bool aSecond){
  ivec2 corner;
  if(planetSurfaceGridSquareDiagonal(aSquare, 1u, context.surfaceResolution)){
    corner = aSecond ? ivec2(0, 1) : ivec2(1, 0);
  }else{
    corner = aSecond ? ivec2(1, 1) : ivec2(0, 0);
  }
  bool cut = planetVolumeCutSquare(context, aSquare);
  if(planetVolumeCutFoldFlipped(context, int(aSquare.x), int(aSquare.y), corner.x, corner.y, false)){
    cut = !cut;
  }
  if(planetVolumeCutFoldFlipped(context, int(aSquare.y), int(aSquare.x), corner.y, corner.x, true)){
    cut = !cut;
  }
  return cut;
}

// Whether a tile (of the tile map of the surface, aTileResolution squares per axis and tile, aTileMapResolution tiles
// per axis) has a cut at all, from the count of the cut fine squares of each tile (aTileCutCounts): a cut fine square
// of its own; or, without one, in the last column (or row) of tiles a triangle of the surface cut from another tile:
// the squares of the band in the rows of the tile and in the rows mirrored over the fold, two squares of the meshing
// grid beyond them on both sides (the ways of the sides over the fold reach that far), and the square of the meshing
// grid that falls together in the middle of a folded edge, read from the square next to it within the map
bool planetVolumeCutTile(const in PlanetVolumeCutContext context, const in uvec2 aTileCutCounts, const in uint aTileIndex,
                         const in uint aTileResolution, const in uint aTileMapResolution){
  if(all(equal(aTileCutCounts, uvec2(0u)))){
    return false;
  }
  if(PlanetVolumeCutMaskWords(aTileCutCounts).words[aTileIndex] != 0u){
    return true;
  }
  uvec2 tile = uvec2(aTileIndex % aTileMapResolution, aTileIndex / aTileMapResolution);
  int resolution = int(context.fineResolution / context.step);
  int surfaceSub = planetVolumeCutSurfaceSub(context);
  int surfaceResolution = int(context.surfaceResolution);
  for(int axis = 0; axis < 2; axis++){
    uint along = (axis == 0) ? tile.x : tile.y;
    uint across = (axis == 0) ? tile.y : tile.x;
    if(along != (aTileMapResolution - 1u)){
      continue;
    }
    // The rows of the tile in rows of the meshing grid, widened by two squares on both sides, and the same mirrored
    int low = ((int(across * aTileResolution) / surfaceSub) - 2);
    int high = ((int((across + 1u) * aTileResolution) - 1) / surfaceSub) + 2;
    for(int square = max(low, 0); square <= min(high, resolution - 1); square++){
      int mirrored = (resolution - 2) - square;
      if(planetVolumeCutBand(context, square, axis != 0) || ((mirrored >= 0) && planetVolumeCutBand(context, mirrored, axis != 0))){
        return true;
      }
    }
  }
  return false;
}

#endif
