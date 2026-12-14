#ifndef PLANET_VOLUME_CUT_GLSL
#define PLANET_VOLUME_CUT_GLSL

// The cut of the surface of a planet by its volume, as the shaders that draw the surface read it: where the volume
// replaces the surface, the surface is not drawn. The render data of the volume (TpvScene3DPlanet.TVolumeRender) holds
// a cut mask (one bit per square of the fine columns, a cut square of the meshing sets all of its fine squares) and the
// cut fine squares of each tile; planetData.volumeCut has their addresses, zero without volume, so that a tile without
// a cut costs one test of the address and of the count of its tile.
//
// Requires planet_data.glsl (planetData) to be included before.

#extension GL_EXT_buffer_reference2 : enable
#extension GL_EXT_buffer_reference_uvec2 : enable

layout(buffer_reference, std430, buffer_reference_align = 4) readonly buffer PlanetVolumeCutWords {
  uint words[];
};

// Whether a fine square is set in the cut mask, by its coordinates within the map; the fine squares of the square of
// the meshing grid that falls together in the middle of a folded edge (no area, never set) stand for the square next
// to it within the map, whose side towards it runs over the fold (VolumeSquareCutForSurface of the mesher)
bool planetVolumeFineCut(in uvec2 fine){
  uint fineResolution = planetData.volumeCutParameters.x;
  uint step = planetData.volumeCutParameters.y;
  uint resolution = fineResolution / step;
  uvec2 square = fine / step;
  if((square.x == (resolution - 1u)) && ((square.y * 2u) == (resolution - 2u))){
    fine.x -= step;
  }else if((square.y == (resolution - 1u)) && ((square.x * 2u) == (resolution - 2u))){
    fine.y -= step;
  }
  uint index = (fine.y * fineResolution) + fine.x;
  return (PlanetVolumeCutWords(planetData.volumeCut.xy).words[index >> 5u] & (1u << (index & 31u))) != 0u;
}

// Whether a square of the surface is cut, by its lowest corner within the map (aSurfaceResolution squares per axis),
// as SurfaceSquareCut of the mesher: the fine square at its lowest corner (the meshing cuts whole squares of the
// surface, as a square of the surface covers a whole number of fine squares, or a fine square a whole number of squares
// of the surface); a square of the surface in the last column (or row) of the map is there twice with the same
// corners, the second at the row mirrored over the fold, and lies over the fold between two squares of the meshing grid
// where both grids differ in parity, so it is cut where the fine square of either of its coordinates is
bool planetVolumeSquareCut(const in uvec2 aSquare, const in uint aSurfaceResolution){
  uint fineResolution = planetData.volumeCutParameters.x;
  uint last = aSurfaceResolution - 1u;
  bool cut = planetVolumeFineCut((aSquare * fineResolution) / aSurfaceResolution);
  if((!cut) && (aSquare.x == last) && (aSquare.y != last)){
    cut = planetVolumeFineCut((uvec2(last, (last - 1u) - aSquare.y) * fineResolution) / aSurfaceResolution);
  }
  if((!cut) && (aSquare.y == last) && (aSquare.x != last)){
    cut = planetVolumeFineCut((uvec2((last - 1u) - aSquare.x, last) * fineResolution) / aSurfaceResolution);
  }
  return cut;
}

// Whether a tile (of the tile map of the surface, aTileResolution squares per axis and tile, aTileMapResolution tiles
// per axis) has a cut at all: a cut fine square of its own; or, without one, a square of the surface cut by a fine
// square in another tile. That is in the last column (or row) of the map the first square of the tile, whose second
// coordinates belong to the square of the meshing grid before the one of the tile (the second coordinates of every
// other square of the surface there lie in the tile of the second coordinates of its own square of the meshing grid,
// which the cut sets with it); and a square of the surface of the square of the meshing grid that falls together in
// the middle of a folded edge, read from the square next to it within the map.
bool planetVolumeTileCut(const in uint aTileIndex, const in uint aTileResolution, const in uint aTileMapResolution){
  uvec2 tileCutCounts = planetData.volumeCut.zw;
  if(all(equal(tileCutCounts, uvec2(0u)))){
    return false;
  }
  if(PlanetVolumeCutWords(tileCutCounts).words[aTileIndex] != 0u){
    return true;
  }
  uvec2 tile = uvec2(aTileIndex % aTileMapResolution, aTileIndex / aTileMapResolution);
  uint surfaceResolution = aTileResolution * aTileMapResolution;
  uint last = surfaceResolution - 1u;
  uint resolution = planetData.volumeCutParameters.x / planetData.volumeCutParameters.y;
  uint middle = (((resolution - 2u) / 2u) * surfaceResolution) / resolution;
  bool cut = false;
  if(tile.x == (aTileMapResolution - 1u)){
    cut = planetVolumeSquareCut(uvec2(last, tile.y * aTileResolution), surfaceResolution) ||
          (((middle / aTileResolution) == tile.y) && planetVolumeSquareCut(uvec2(last - 1u, middle), surfaceResolution));
  }
  if((!cut) && (tile.y == (aTileMapResolution - 1u))){
    cut = planetVolumeSquareCut(uvec2(tile.x * aTileResolution, last), surfaceResolution) ||
          (((middle / aTileResolution) == tile.x) && planetVolumeSquareCut(uvec2(middle, last - 1u), surfaceResolution));
  }
  return cut;
}

#endif
