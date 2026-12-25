#ifndef PLANET_VOLUME_RENDER_GLSL
#define PLANET_VOLUME_RENDER_GLSL

// The volume of a planet as the fragment shader of the render pass of the planet shades it (planet_renderpass.frag
// with VOLUME): the fine cell a point lies in on the grid of the fine columns (as the meshing locates it), the stored
// normals of its eight corners trilinear for the normal at the point, and the blend weights of its eight corners
// trilinear for the material there: those of the column of a page as the height map had them where the page was
// made (Base), the blend map at the column where there is no page. The pages are those of the page mirror of the
// frames (TpvScene3DPlanet.TVolumeRender), found through the volume info and the mesh info of the planet data.
//
// The normal modes (planetData.volumeNormalMode): per pixel always, per vertex (the normal of the vertex over the
// triangle), or by the size on the screen (per pixel while a fine level spans more than about two pixels, per vertex
// below about one pixel, blended between).
//
// Requires planet_volume.glsl, planet_volume_mesh.glsl and planet_volume_fine.glsl to be included before, and
// VOLUME_RENDER_BLEND_MAP defined as the blend map of the planet (a sampler2DArray of two layers of four weights).

#define PLANET_VOLUME_NORMALS_PIXEL 0u
#define PLANET_VOLUME_NORMALS_VERTEX 1u
#define PLANET_VOLUME_NORMALS_SCREEN 2u

// The blend weights of a fine sample: Base of its page, the blend map at its column where it has none (as the page
// would take it when made, see planet_volume_init.comp); with the entry of the page of the last sample kept between
// the calls of a caller (as volumeGetValueCached)
mat2x4 planetVolumeSampleWeights(const in ivec2 columnIn, const in int levelIn, inout ivec3 cachedPage, inout uint cachedEntry){
  ivec2 column = meshCanonicalFineColumn(columnIn);
  int level = clamp(levelIn, 0, volume.countLevels - 1);
  ivec3 page = ivec3(column >> ivec2(VOLUME_PAGE_SHIFT), level >> VOLUME_PAGE_SHIFT);
  if(any(notEqual(page, cachedPage))){
    cachedPage = page;
    cachedEntry = volumeEntry(page);
  }
  //uint entry = cachedEntry;
  uint entry = volumeBaseEntry(column, cachedEntry);
  if(entry >= VOLUME_ENTRY_FIRST_PAGE){
    VolumePage pageData = VolumePage(volumePageAddress(entry - VOLUME_ENTRY_FIRST_PAGE));
    ivec2 local = column & ivec2(VOLUME_PAGE_MASK);
    int index = VOLUME_PAGE_MATERIALS + (((local.y << VOLUME_PAGE_SHIFT) + local.x) << 1);
    return mat2x4(unpackUnorm4x8(pageData.words[index]), unpackUnorm4x8(pageData.words[index + 1]));
  }else{
    ivec2 texel = (volumeWrapColumn(column) * volume.blendMapResolution) / volume.columnResolution;
    return mat2x4(texelFetch(VOLUME_RENDER_BLEND_MAP, ivec3(texel, 0), 0),
                  texelFetch(VOLUME_RENDER_BLEND_MAP, ivec3(texel, 1), 0));
  }
}

// The normal (planet-local) and the blend weights at a planet-local point of the volume: over the eight corners of
// the fine cell it lies in, the normal only where asked for (zero otherwise); false where the point lies in no fine
// cell (the normal is then the direction of the point and the weights those of the blend map there)
bool planetVolumeShade(const in vec3 position, const in bool withNormal, out vec3 normal, out mat2x4 weights){
  ivec2 columns[MESH_SQUARE_CORNERS];
  vec3 directions[MESH_SQUARE_CORNERS];
  vec2 uv;
  int level;
  float w;
  normal = withNormal ? normalize(position) : vec3(0.0);
  weights = mat2x4(vec4(0.0), vec4(0.0));
  if(!meshLocateFine(position, columns, uv, level, w, directions)){
    ivec3 cachedPage = ivec3(-1);
    uint cachedEntry = 0u;
    ivec2 column = ivec2(octPlanetUnsignedEncode(normalize(position)) * float(volume.columnResolution));
    weights = planetVolumeSampleWeights(column, 0, cachedPage, cachedEntry);
    return false;
  }
  vec3 weight = vec3(uv, w);
  vec3 normals[CELL_CORNERS];
  vec4 weightsA[CELL_CORNERS];
  vec4 weightsB[CELL_CORNERS];
  ivec3 cachedPage = ivec3(-1);
  uint cachedEntry = 0u;
  for(int corner = 0; corner < CELL_CORNERS; corner++){
    ivec2 column = columns[corner & 3];
    int cornerLevel = level + (corner >> 2);
    mat2x4 cornerWeights = planetVolumeSampleWeights(column, cornerLevel, cachedPage, cachedEntry);
    weightsA[corner] = cornerWeights[0];
    weightsB[corner] = cornerWeights[1];
    normals[corner] = withNormal ? meshSampleNormal(column, cornerLevel, cachedPage, cachedEntry) : vec3(0.0);
  }
  // Each weight trilinear, four at a time
  weights[0] = (((((weightsA[0] * (1.0 - weight.x)) + (weightsA[1] * weight.x)) * (1.0 - weight.y)) +
                 (((weightsA[2] * (1.0 - weight.x)) + (weightsA[3] * weight.x)) * weight.y)) * (1.0 - weight.z)) +
               (((((weightsA[4] * (1.0 - weight.x)) + (weightsA[5] * weight.x)) * (1.0 - weight.y)) +
                 (((weightsA[6] * (1.0 - weight.x)) + (weightsA[7] * weight.x)) * weight.y)) * weight.z);
  weights[1] = (((((weightsB[0] * (1.0 - weight.x)) + (weightsB[1] * weight.x)) * (1.0 - weight.y)) +
                 (((weightsB[2] * (1.0 - weight.x)) + (weightsB[3] * weight.x)) * weight.y)) * (1.0 - weight.z)) +
               (((((weightsB[4] * (1.0 - weight.x)) + (weightsB[5] * weight.x)) * (1.0 - weight.y)) +
                 (((weightsB[6] * (1.0 - weight.x)) + (weightsB[7] * weight.x)) * weight.y)) * weight.z);
  if(withNormal){
    vec3 trilinearNormal = cellTrilinearVector(normals, weight);
    if(length(trilinearNormal) > 1e-12){
      normal = normalize(trilinearNormal);
    }
  }
  return true;
}

// The share of the normal per pixel by the normal mode: one for per pixel always, zero for per vertex, by the size
// of a fine level on the screen otherwise (per pixel above two pixels, per vertex below one, smoothly between); the
// size of a pixel in planet-local units from the derivatives of the planet-local position, taken by the caller in
// uniform control flow
float planetVolumePixelNormalShare(const in uint mode, const in float pixelSize){
  if(mode == PLANET_VOLUME_NORMALS_PIXEL){
    return 1.0;
  }else if(mode == PLANET_VOLUME_NORMALS_VERTEX){
    return 0.0;
  }else{
    return smoothstep(1.0, 2.0, volume.levelHeight / max(pixelSize, 1e-9));
  }
}

// One within the band around a radius, zero outside, with a soft edge in its outer half
float planetVolumeBand(const in float difference, const in float band){
  return 1.0 - smoothstep(band * 0.5, band, abs(difference));
}

#endif
