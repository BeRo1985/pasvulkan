#ifndef PLANET_VOLUME_CUT_GLSL
#define PLANET_VOLUME_CUT_GLSL

// The cut of the surface of a planet by its volume, as the shaders that draw the surface read it: where the volume
// replaces the surface, the surface is not drawn. The render data of the volume (TpvScene3DPlanet.TVolumeRender) holds
// a cut mask (one bit per square of the fine columns, a cut square of the meshing sets all of its fine squares) and the
// cut fine squares of each tile; planetData.volumeCut has their addresses, zero without volume, so that a tile without
// a cut costs one test of the address and of the count of its tile. The rules are those of planet_volume_cut_core.glsl.
//
// Requires planet_data.glsl (planetData) to be included before.

#extension GL_EXT_buffer_reference2 : enable
#extension GL_EXT_buffer_reference_uvec2 : enable

#include "planet_volume_cut_core.glsl"

// The parameters of the cut from planetData, for a surface of aSurfaceResolution vertices per axis
PlanetVolumeCutContext planetVolumeCutContext(const in uint aSurfaceResolution){
  PlanetVolumeCutContext context;
  context.mask = planetData.volumeCut.xy;
  context.fineResolution = planetData.volumeCutParameters.x;
  context.step = planetData.volumeCutParameters.y;
  context.surfaceResolution = aSurfaceResolution;
  return context;
}

// Whether a triangle of the surface is cut, by the lowest corner of its square within the map (aSurfaceResolution
// squares per axis) and whether it is the second of its square (planetVolumeCutTriangle)
bool planetVolumeTriangleCut(const in uvec2 aSquare, const in bool aSecond, const in uint aSurfaceResolution){
  return planetVolumeCutTriangle(planetVolumeCutContext(aSurfaceResolution), aSquare, aSecond);
}

// Whether a tile (of the tile map of the surface, aTileResolution squares per axis and tile, aTileMapResolution tiles
// per axis) has a cut at all (planetVolumeCutTile)
bool planetVolumeTileCut(const in uint aTileIndex, const in uint aTileResolution, const in uint aTileMapResolution){
  return planetVolumeCutTile(planetVolumeCutContext(aTileResolution * aTileMapResolution), planetData.volumeCut.zw, aTileIndex,
                             aTileResolution, aTileMapResolution);
}

#endif
