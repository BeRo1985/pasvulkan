#ifndef PLANET_VOLUME_GLSL
#define PLANET_VOLUME_GLSL

// The volume of a planet on the GPU, the twin of PasVulkan.Scene3D.Planet.Volume.pas: pages of 8 x 8 columns x 8
// levels in blocks addressed through buffer device addresses, found through a directory of one table per height map
// tile. Every value of the grid comes from the volume info, nothing is fixed here, so the fine and the coarse grid
// share these shaders.
//
// Page layout in 32 bit words (4880 bytes), samples in the order column x, column y, level:
//    0.. 255  Carve, two signed 16 bit samples per word, the even sample in the low half
//  256.. 511  Fill
//  512.. 767  Delta
//  768..1023  normals, two 16 bit octahedral normals per word
// 1024..1087  ground heights of the 64 columns (float)
// 1088..1215  materials of the 64 columns (eight blend weights, two words per column)
// 1216        color page slot plus one, zero for none (owned by the CPU)
// 1217..1219  reserved
//
// Requires bufferreference_definitions.glsl with USE_BUFFER_REFERENCE and octahedral.glsl to be included before. The
// height map is passed as a texture2D (the passes of the volume), or as what VOLUME_HEIGHT_MAP_TYPE says (a sampler2D
// in the render pass of the planet).

#ifndef VOLUME_HEIGHT_MAP_TYPE
  #define VOLUME_HEIGHT_MAP_TYPE texture2D
#endif

#define VOLUME_PAGE_SHIFT 3
#define VOLUME_PAGE_SIZE 8
#define VOLUME_PAGE_MASK 7
#define VOLUME_PAGE_SAMPLES 512
#define VOLUME_PAGE_WORDS 1220
#define VOLUME_PAGE_CARVE 0
#define VOLUME_PAGE_FILL 256
#define VOLUME_PAGE_DELTA 512
#define VOLUME_PAGE_NORMALS 768
#define VOLUME_PAGE_HEIGHTS 1024
#define VOLUME_PAGE_MATERIALS 1088
#define VOLUME_PAGE_COLORPAGE 1216
#define VOLUME_SLOTS_PER_BLOCK 1024u

#define VOLUME_ENTRY_UNTOUCHED 0u
#define VOLUME_ENTRY_AIR 1u
#define VOLUME_ENTRY_EARTH 2u
#define VOLUME_ENTRY_FIRST_PAGE 16u
#define VOLUME_ENTRY_PAGE_MASK 0x0fffffffu

#define VOLUME_SAMPLE_SCALE 4000.0
#define VOLUME_SAMPLE_NEVER (-32768)
#define VOLUME_SAMPLE_MINIMUM (-32767)
#define VOLUME_SAMPLE_MAXIMUM 32767
#define VOLUME_BLEND 0.2
#define VOLUME_GROUND_RANGE 4.0
#define VOLUME_MINIMUM_VALUE 1e-5

// The grid and the addresses of its tables, written by the CPU when the volume is set up or grows
layout(buffer_reference, std430, buffer_reference_align = 8) readonly buffer VolumeInfo {
  uvec2 directory;          // one table address per height map tile, zero for a tile without volume
  uvec2 pageBlocks;         // one address per page block
  uvec2 colorPageBlocks;    // one address per color page block
  int columnResolution;
  int countLevels;
  int pagesPerTileAxis;
  int pageLayers;
  int tileMapResolution;
  int entriesPerTile;
  int bandSample;           // the band in stored units
  int heightMapResolution;
  int blendMapResolution;
  int unused0;
  float bottomRadius;
  float topRadius;
  float levelHeight;
  float band;
};

layout(buffer_reference, std430, buffer_reference_align = 8) readonly buffer VolumeAddresses {
  uvec2 addresses[];
};

layout(buffer_reference, std430, buffer_reference_align = 4) buffer VolumeTable {
  uint entries[];
};

layout(buffer_reference, std430, buffer_reference_align = 4) buffer VolumePage {
  uint words[];
};

// The volume info of the pass, set by its main function from its push constants
VolumeInfo volume;

// The address plus a byte offset
uvec2 volumeAddressOffset(const in uvec2 address, const in uint offset){
  uint low = address.x + offset;
  return uvec2(low, address.y + ((low < address.x) ? 1u : 0u));
}

// The column a column coordinate outside of the grid stands for, across the folds of the octahedral map
ivec2 volumeWrapColumn(const in ivec2 column){
  return wrapOctahedralTexelCoordinates(column, ivec2(volume.columnResolution));
}

// The direction of a column as the planet places the vertex of that height map texel, the corrected last row and
// column included (correctedOctPlanetUnsignedDecode of planet_map.glsl)
vec3 volumeColumnDirection(const in ivec2 column){
  ivec2 c = volumeWrapColumn(column);
  int last = volume.columnResolution - 1;
  vec2 uv = vec2(c);
  if(c.x == last){
    uv.x -= 0.5;
    if(c.y == last){
      uv.y -= 0.5;
    }
  }else if(c.y == last){
    uv.y -= 0.5;
  }
  return octPlanetUnsignedDecode(uv / vec2(float(volume.columnResolution)));
}

// The radius of a level
float volumeLevelRadius(const in int level){
  return volume.bottomRadius + (float(level) * volume.levelHeight);
}

// The planet-local position of a sample
vec3 volumeSamplePosition(const in ivec3 sampleCoordinate){
  return volumeColumnDirection(sampleCoordinate.xy) * volumeLevelRadius(sampleCoordinate.z);
}

// The table of the tile a page lies in, zero where the tile has none
uvec2 volumeTableAddress(const in ivec2 page){
  int tile = ((page.y / volume.pagesPerTileAxis) * volume.tileMapResolution) + (page.x / volume.pagesPerTileAxis);
  return VolumeAddresses(volume.directory).addresses[tile];
}

// The index of the entry of a page in the table of its tile
uint volumeEntryIndex(const in ivec3 page){
  ivec2 local = page.xy % ivec2(volume.pagesPerTileAxis);
  return uint((((page.z * volume.pagesPerTileAxis) + local.y) * volume.pagesPerTileAxis) + local.x);
}

// The entry of a page; untouched outside of the grid and where its tile has no table
uint volumeEntry(const in ivec3 page){
  int pagesPerAxis = volume.columnResolution >> VOLUME_PAGE_SHIFT;
  if(any(lessThan(page, ivec3(0))) || any(greaterThanEqual(page, ivec3(pagesPerAxis, pagesPerAxis, volume.pageLayers)))){
    return VOLUME_ENTRY_UNTOUCHED;
  }
  uvec2 table = volumeTableAddress(page.xy);
  if(all(equal(table, uvec2(0u)))){
    return VOLUME_ENTRY_UNTOUCHED;
  }
  return VolumeTable(table).entries[volumeEntryIndex(page)] & VOLUME_ENTRY_PAGE_MASK;
}

// The address of a stored page by its slot
uvec2 volumePageAddress(const in uint slot){
  uvec2 block = VolumeAddresses(volume.pageBlocks).addresses[slot / VOLUME_SLOTS_PER_BLOCK];
  return volumeAddressOffset(block, (slot % VOLUME_SLOTS_PER_BLOCK) * uint(VOLUME_PAGE_WORDS * 4));
}

// The index of a sample within its page
int volumeSampleIndex(const in ivec3 local){
  return (((local.z << VOLUME_PAGE_SHIFT) + local.y) << VOLUME_PAGE_SHIFT) + local.x;
}

// A signed 16 bit half of a word
int volumeLowHalf(const in uint word){
  return int(word << 16u) >> 16;
}
int volumeHighHalf(const in uint word){
  return int(word) >> 16;
}

// The signed 16 bit value of a field of a page at a sample
int volumePageField(const in VolumePage page, const in int field, const in int sampleIndex){
  uint word = page.words[field + (sampleIndex >> 1)];
  return ((sampleIndex & 1) == 0) ? volumeLowHalf(word) : volumeHighHalf(word);
}

// Two signed 16 bit values packed into a word, the first in the low half
uint volumePackHalves(const in int low, const in int high){
  return (uint(low) & 0xffffu) | (uint(high) << 16u);
}

// The fields (carve, fill, delta) an entry without page stands for
ivec3 volumeUniformSample(const in uint entry){
  if(entry == VOLUME_ENTRY_AIR){
    return ivec3(volume.bandSample, VOLUME_SAMPLE_NEVER, 0);
  }else if(entry == VOLUME_ENTRY_EARTH){
    return ivec3(VOLUME_SAMPLE_NEVER, volume.bandSample, 0);
  }else{
    return ivec3(VOLUME_SAMPLE_NEVER, VOLUME_SAMPLE_NEVER, 0);
  }
}

// The fields of a sample; levels clamped to the grid
ivec3 volumeGetSample(const in ivec3 sampleCoordinate){
  ivec2 column = volumeWrapColumn(sampleCoordinate.xy);
  int level = clamp(sampleCoordinate.z, 0, volume.countLevels - 1);
  ivec3 page = ivec3(column >> ivec2(VOLUME_PAGE_SHIFT), level >> VOLUME_PAGE_SHIFT);
  uint entry = volumeEntry(page);
  if(entry >= VOLUME_ENTRY_FIRST_PAGE){
    VolumePage pageData = VolumePage(volumePageAddress(entry - VOLUME_ENTRY_FIRST_PAGE));
    int index = volumeSampleIndex(ivec3(column & ivec2(VOLUME_PAGE_MASK), level & VOLUME_PAGE_MASK));
    return ivec3(volumePageField(pageData, VOLUME_PAGE_CARVE, index),
                 volumePageField(pageData, VOLUME_PAGE_FILL, index),
                 volumePageField(pageData, VOLUME_PAGE_DELTA, index));
  }else{
    return volumeUniformSample(entry);
  }
}

// The ground height of the height map at a column in meters from the center
float volumeHeightMapColumnHeight(const in VOLUME_HEIGHT_MAP_TYPE heightMap, const in ivec2 column){
  ivec2 c = volumeWrapColumn(column);
  ivec2 texel = (c * volume.heightMapResolution) / volume.columnResolution;
  return mix(volume.bottomRadius, volume.topRadius, texelFetch(heightMap, texel, 0).x);
}

// The ground height a sample is composed with: the one its page holds, the current height map where it has none
float volumeComposeHeight(const in VOLUME_HEIGHT_MAP_TYPE heightMap, const in ivec3 sampleCoordinate){
  ivec2 column = volumeWrapColumn(sampleCoordinate.xy);
  int level = clamp(sampleCoordinate.z, 0, volume.countLevels - 1);
  uint entry = volumeEntry(ivec3(column >> ivec2(VOLUME_PAGE_SHIFT), level >> VOLUME_PAGE_SHIFT));
  if(entry >= VOLUME_ENTRY_FIRST_PAGE){
    VolumePage pageData = VolumePage(volumePageAddress(entry - VOLUME_ENTRY_FIRST_PAGE));
    ivec2 local = column & ivec2(VOLUME_PAGE_MASK);
    return uintBitsToFloat(pageData.words[VOLUME_PAGE_HEIGHTS + ((local.y << VOLUME_PAGE_SHIFT) + local.x)]);
  }else{
    return volumeHeightMapColumnHeight(heightMap, column);
  }
}

// A stored sample in meters, and meters as a stored sample
float volumeDecodeSample(const in int value){
  return float(value) * (1.0 / VOLUME_SAMPLE_SCALE);
}
int volumeEncodeSample(const in float meters){
  return clamp(int(round(meters * VOLUME_SAMPLE_SCALE)), VOLUME_SAMPLE_MINIMUM, VOLUME_SAMPLE_MAXIMUM);
}

// The larger of both, rounded off where they are less than k apart
float volumeSmoothMaximum(const in float a, const in float b, const in float k){
  float h = k - abs(a - b);
  return max(a, b) + ((h > 0.0) ? ((h * h) / (k * 4.0)) : 0.0);
}

// The composed value at a radius with the ground at a height and the fields, greater than zero in air
float volumeComposeValue(const in float radius, const in float height, const in ivec3 fields){
  float value = clamp(radius - height, -VOLUME_GROUND_RANGE, VOLUME_GROUND_RANGE);
  if(fields.x != VOLUME_SAMPLE_NEVER){
    value = volumeSmoothMaximum(value, volumeDecodeSample(fields.x), VOLUME_BLEND);
  }
  if(fields.y != VOLUME_SAMPLE_NEVER){
    value = -volumeSmoothMaximum(-value, volumeDecodeSample(fields.y), VOLUME_BLEND);
  }
  return value + volumeDecodeSample(fields.z);
}

// The composed value of a sample as volumeGetValue, with the entry of the page of the last sample kept between the
// calls of a caller (a page coordinate of -1 for none yet), so that samples of one page look their entry up once
float volumeGetValueCached(const in VOLUME_HEIGHT_MAP_TYPE heightMap, const in ivec3 sampleCoordinate, inout ivec3 cachedPage, inout uint cachedEntry){
  if(sampleCoordinate.z <= 0){
    return -1.0;
  }else if(sampleCoordinate.z >= (volume.countLevels - 1)){
    return 1.0;
  }else{
    // The ground height and the fields from the one entry of the page of the sample (as volumeComposeHeight and
    // volumeGetSample find it each)
    ivec2 column = volumeWrapColumn(sampleCoordinate.xy);
    int level = clamp(sampleCoordinate.z, 0, volume.countLevels - 1);
    ivec3 page = ivec3(column >> ivec2(VOLUME_PAGE_SHIFT), level >> VOLUME_PAGE_SHIFT);
    if(any(notEqual(page, cachedPage))){
      cachedPage = page;
      cachedEntry = volumeEntry(page);
    }
    uint entry = cachedEntry;
    float height;
    ivec3 fields;
    if(entry >= VOLUME_ENTRY_FIRST_PAGE){
      VolumePage pageData = VolumePage(volumePageAddress(entry - VOLUME_ENTRY_FIRST_PAGE));
      ivec2 local = column & ivec2(VOLUME_PAGE_MASK);
      height = uintBitsToFloat(pageData.words[VOLUME_PAGE_HEIGHTS + ((local.y << VOLUME_PAGE_SHIFT) + local.x)]);
      int index = volumeSampleIndex(ivec3(local, level & VOLUME_PAGE_MASK));
      fields = ivec3(volumePageField(pageData, VOLUME_PAGE_CARVE, index),
                     volumePageField(pageData, VOLUME_PAGE_FILL, index),
                     volumePageField(pageData, VOLUME_PAGE_DELTA, index));
    }else{
      height = volumeHeightMapColumnHeight(heightMap, column);
      fields = volumeUniformSample(entry);
    }
    float value = volumeComposeValue(volumeLevelRadius(sampleCoordinate.z), height, fields);
    return (abs(value) < VOLUME_MINIMUM_VALUE) ? VOLUME_MINIMUM_VALUE : value;
  }
}

// The composed value of a sample: the lowest level earth, the highest air, never exactly zero
float volumeGetValue(const in VOLUME_HEIGHT_MAP_TYPE heightMap, const in ivec3 sampleCoordinate){
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  return volumeGetValueCached(heightMap, sampleCoordinate, cachedPage, cachedEntry);
}

// The planet-local gradient of the composed field at a sample, from the differences along the three grid directions
// solved against the planet-local distances to the neighbors; it points into the air
vec3 volumeGradient(const in VOLUME_HEIGHT_MAP_TYPE heightMap, const in ivec3 s){
  vec3 axisX = volumeSamplePosition(s + ivec3(1, 0, 0)) - volumeSamplePosition(s - ivec3(1, 0, 0));
  vec3 axisY = volumeSamplePosition(s + ivec3(0, 1, 0)) - volumeSamplePosition(s - ivec3(0, 1, 0));
  vec3 axisZ = volumeSamplePosition(s + ivec3(0, 0, 1)) - volumeSamplePosition(s - ivec3(0, 0, 1));
  float differenceX = volumeGetValue(heightMap, s + ivec3(1, 0, 0)) - volumeGetValue(heightMap, s - ivec3(1, 0, 0));
  float differenceY = volumeGetValue(heightMap, s + ivec3(0, 1, 0)) - volumeGetValue(heightMap, s - ivec3(0, 1, 0));
  float differenceZ = volumeGetValue(heightMap, s + ivec3(0, 0, 1)) - volumeGetValue(heightMap, s - ivec3(0, 0, 1));
  vec3 cross12 = cross(axisY, axisZ);
  vec3 cross20 = cross(axisZ, axisX);
  vec3 cross01 = cross(axisX, axisY);
  float determinant = dot(axisX, cross12);
  return (abs(determinant) < 1e-30) ? vec3(0.0) : (((cross12 * differenceX) + (cross20 * differenceY) + (cross01 * differenceZ)) / determinant);
}

// A unit normal in 16 bits: octahedral, 8 bits per coordinate; the zero vector as the center
uint volumeEncodeNormal(const in vec3 normal){
  float sum = abs(normal.x) + abs(normal.y) + abs(normal.z);
  if(sum < 1e-12){
    return 0x8080u;
  }
  vec2 uv = normal.xy / sum;
  if(normal.z < 0.0){
    uv = vec2((uv.x >= 0.0) ? (1.0 - abs(uv.y)) : (abs(uv.y) - 1.0),
              (uv.y >= 0.0) ? (1.0 - abs(uv.x)) : (abs(uv.x) - 1.0));
  }
  uvec2 q = uvec2(clamp(ivec2(round(((uv * 0.5) + vec2(0.5)) * 255.0)), ivec2(0), ivec2(255)));
  return q.x | (q.y << 8u);
}

#endif
