#ifndef PLANET_WATER_STOREYS_TOPOLOGY_POOL_GLSL
#define PLANET_WATER_STOREYS_TOPOLOGY_POOL_GLSL

// One directory per version, 64 group headers per allocated tile. Addresses
// in the directory are one-based tile slots. A header holds the first block,
// flags/class/texel count, number of storeys and number of owned edges.
uint wtTile(uint key, uint width){
  return 4u + (((key / width) >> 6u) * ((width + 63u) >> 6u)) + ((key % width) >> 6u);
}

uint wtHeader(WSBuffer dir, uint key, uint width){
  uint tile = dir.w[wtTile(key, width)];
  if((tile == 0u) || (tile > dir.w[0])){
    return 0u;
  }
  uint groupIndex = (((key / width) & 56u) | (((key % width) >> 3u) & 7u));
  return 4u + dir.w[2] + ((tile - 1u) << 8u) + (groupIndex * 4u);
}

uint wtGroupKey(WSBuffer dir, uint i){
  return 4u + dir.w[2] + (dir.w[0] << 8u) + i;
}

uint wtColumnTable(uint key, uint width){
  return 4u + (((((key / width) & 7u) << 3u) | (key % width & 7u)) * 2u);
}

// A block ID is one plus the KiB offset in the virtual address space of
// the pool. Consecutive superblocks need not be adjacent in device memory.
uvec2 wtAddress(uint slot){
  WSBuffer pool = WSBuffer(ws.pool);
  uint table = pool.w[19] + (((slot - 1u) >> 10u) * 2u);
  uint carry;
  uint lo = uaddCarry(pool.w[table], ((slot - 1u) & 1023u) << 10u, carry);
  return uvec2(lo, pool.w[table + 1u] + carry);
}

// The last word of a 32 KiB block links to its continuation. A cursor only
// walks the chain once, even for an entire group of many small intervals.
struct WTBlockCursor {
  uvec2 address;
  uint offset;
};

void wtSeek(inout WTBlockCursor cursor){
  while(cursor.offset >= 8191u){
    WSBuffer block = WSBuffer(cursor.address);
    cursor.address = wtAddress(block.w[8191]);
    cursor.offset -= 8191u;
  }
}

uint wtRead(inout WTBlockCursor cursor){
  wtSeek(cursor);
  WSBuffer block = WSBuffer(cursor.address);
  uint value = block.w[cursor.offset];
  cursor.offset++;
  return value;
}

void wtWrite(inout WTBlockCursor cursor, uint value){
  wtSeek(cursor);
  WSBuffer block = WSBuffer(cursor.address);
  block.w[cursor.offset] = value;
  cursor.offset++;
}

#endif
