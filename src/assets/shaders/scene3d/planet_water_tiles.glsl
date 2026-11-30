#ifndef PLANET_WATER_TILES_GLSL
#define PLANET_WATER_TILES_GLSL

// Tiled water simulation, shared layout.
//
// The water map is cut into tiles of WATER_TILE_SIZE x WATER_TILE_SIZE texels. A tile is awake while the water in
// it moves by more than the settle threshold, and falls asleep after the settle step count of calm steps. Computed
// in a frame are the awake tiles and the ring of tiles around them, so that water arriving in the ring is seen and
// wakes it in turn. Towards a tile that is not computed the edge is a wall: no flow goes into it and none comes out
// of it, so no water is lost or made at the border of the computed region.
//
// Everything about it stays on the GPU: planet_water_tiles_update.comp decides which tiles are awake from the per
// workgroup maxima the water height pass writes anyway, planet_water_tiles_list.comp builds the lists of tiles,
// and planet_water_tiles_args.comp turns their lengths into the indirect dispatch commands of the passes that
// work on them. The CPU only ever uploads wake requests and never reads anything back to steer it.
//
// A tile is processed as WATER_TILE_BLOCKS blocks of WATER_TILE_BLOCK_SIZE x WATER_TILE_BLOCK_SIZE texels, one
// workgroup each, which is the same block grid the full map passes use, so the per workgroup maxima keep their
// layout in either mode.
//
// octahedral.glsl has to be included before this file.

#define WATER_TILE_SIZE 64
#define WATER_TILE_SHIFT 6
#define WATER_TILE_BLOCK_SIZE 16
#define WATER_TILE_BLOCKS_PER_SIDE 4
#define WATER_TILE_BLOCKS 16

// The tile state buffer holds two arrays of countTiles words each. The first one is written only by the update
// pass and carries the awake bit and the count of calm steps, the second one is written only by the list pass and
// carries whether the tile is computed in the current frame. Kept apart so that neither pass reads a word another
// invocation of it writes at the same time.
#define WATER_TILE_STATE_AWAKE 1u
#define WATER_TILE_STATE_CALM_SHIFT 16u

// Layout of the tile list buffer: a header of four counters, then three lists of countTiles tile indices each.
#define WATER_TILE_LIST_COMPUTE 0u // Tiles computed in the current frame: the awake ones and the ring around them
#define WATER_TILE_LIST_LEAVE 1u // Tiles computed in the previous frame but not in the current one
#define WATER_TILE_LIST_UPDATE 2u // Both of the above: the tiles whose derived maps have to be refreshed
#define WATER_TILE_LIST_HEADER 4u

// Layout of the indirect dispatch buffer, three VkDispatchIndirectCommand of three words each, one workgroup per
// block of the listed tiles.
#define WATER_TILE_ARGS_COMPUTE 0u
#define WATER_TILE_ARGS_LEAVE 3u
#define WATER_TILE_ARGS_UPDATE 6u

// The indirect dispatches of the listed tiles run in rows of at most this many tiles, so that no dimension ever
// exceeds the 65535 workgroups every Vulkan device must support: with every tile of a 4096 map awake that are 65536
// blocks. The workgroup of a block is then WATER_TILE_GROUP, and a shader leaves the workgroups beyond the blocks of
// its list alone, which the last row can have.
#define WATER_TILE_DISPATCH_ROW_TILES 4095u
#define WATER_TILE_GROUP ((gl_WorkGroupID.y * gl_NumWorkGroups.x) + gl_WorkGroupID.x)

uint waterTileListOffset(const in uint list, const in uint countTiles){
  return WATER_TILE_LIST_HEADER + (list * countTiles);
}

// Texel origin of the given block of the given tile
ivec2 waterTileBlockOrigin(const in uint tileIndex, const in uint blockIndex, const in uint tileResolution){
  return (ivec2(int(tileIndex % tileResolution), int(tileIndex / tileResolution)) * WATER_TILE_SIZE) +
         (ivec2(int(blockIndex & 3u), int(blockIndex >> 2u)) * WATER_TILE_BLOCK_SIZE);
}

// Tile index of a texel, which may lie outside the map and is wrapped the octahedral way first
uint waterTileIndexOfTexel(const in ivec2 texel, const in int resolution, const in uint tileResolution){
  const ivec2 wrappedTexel = wrapOctahedralTexelCoordinates(texel, ivec2(resolution));
  return (uint(wrappedTexel.y >> WATER_TILE_SHIFT) * tileResolution) + uint(wrappedTexel.x >> WATER_TILE_SHIFT);
}

#endif
