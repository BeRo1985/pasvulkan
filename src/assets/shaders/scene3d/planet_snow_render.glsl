#ifndef PLANET_SNOW_RENDER_GLSL
#define PLANET_SNOW_RENDER_GLSL

// Reading the snow and sand maps (planet_snow.glsl) where the ground is drawn. Every stage that lifts the ground (the
// vertex and mesh stages of the surface and of the volume, the grass, the voxelization) calls the same functions with
// the same arguments, so that the lift is the same bits everywhere: the depth prepass, the shadows and the main pass
// draw the same surface, and the seam between the surface and the volume stays closed.
//
// Requires planet_data.glsl (planetData), octahedralmap.glsl and the planet textures as PLANET_SNOW_TEXTURES (the
// array of binding 0 of the planet descriptor set, uPlanetTextures unless defined otherwise before) and as
// PLANET_SNOW_ARRAY_TEXTURES (the same binding as array textures, for the blend map; uPlanetArrayTextures unless
// defined otherwise before), so that every stage weighs the sand by the softness of the ground the same.

#include "planet_snow.glsl"

#ifndef PLANET_SNOW_TEXTURES
#define PLANET_SNOW_TEXTURES uPlanetTextures
#endif

#ifndef PLANET_SNOW_ARRAY_TEXTURES
#define PLANET_SNOW_ARRAY_TEXTURES uPlanetArrayTextures
#endif

// The share of sand at a planet-local unit direction where the sand lies by the softness of the ground
// (PLANET_FLAG_SAND_BY_SOFTNESS): the softness of the ground materials there (PLANET_TEXTURE_FOOTPRINTPARAMETERS texels
// 4..7, as the footprints of planet_renderpass.frag weigh them), blended by the blend map, the default material taking
// the rest, the grass material over the grass
float planetSandSoftnessShare(const in vec3 aSphereNormal){
  const vec4 weights0 = texturePlanetOctahedralMapArray(PLANET_SNOW_ARRAY_TEXTURES[PLANET_TEXTURE_BLENDMAP], aSphereNormal, 0, 0);
  const vec4 weights1 = texturePlanetOctahedralMapArray(PLANET_SNOW_ARRAY_TEXTURES[PLANET_TEXTURE_BLENDMAP], aSphereNormal, 1, 0);
  const vec4 softness0 = texelFetch(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(4, 0), 0);
  const vec4 softness1 = texelFetch(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(5, 0), 0);
  const vec4 softness3 = texelFetch(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_FOOTPRINTPARAMETERS], ivec2(7, 0), 0);
  const float weightSum = dot(weights0, vec4(1.0)) + dot(weights1, vec4(1.0));
  const float defaultWeight = clamp(1.0 - weightSum, 0.0, 1.0);
  const float softness = ((dot(weights0, softness0) + dot(weights1, softness1)) + (defaultWeight * softness3.w)) / max(weightSum + defaultWeight, 1e-4);
  const float grass = clamp(texturePlanetOctahedralMap(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_GRASSMAP], aSphereNormal, 0).x, 0.0, 1.0);
  return clamp(mix(softness, softness3.z, grass), 0.0, 1.0);
}

// x = snow depth, y = displacement of the sand surface (meters), at a planet-local unit direction; zero where the maps
// are not read. Level 0 explicitly, so that every stage filters the same.
vec2 planetSnowSandValues(const in vec3 aSphereNormal){
  vec2 result = vec2(0.0);
  if((planetData.flagsResolutions.x & PLANET_FLAG_SNOW) != 0u){
    result.x = texturePlanetOctahedralMap(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_SNOWMAP], aSphereNormal, 0).x * PLANET_SNOW_NORMALIZED_SCALE;
  }
  if((planetData.flagsResolutions.x & PLANET_FLAG_SAND) != 0u){
    // Sand everywhere
    result.y = texturePlanetOctahedralMap(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_SANDMAP], aSphereNormal, 0).x * PLANET_SAND_NORMALIZED_SCALE;
  }else if((planetData.flagsResolutions.x & PLANET_FLAG_SAND_BY_SOFTNESS) != 0u){
    // Sand as far as the ground is soft
    result.y = texturePlanetOctahedralMap(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_SANDMAP], aSphereNormal, 0).x * PLANET_SAND_NORMALIZED_SCALE * planetSandSoftnessShare(aSphereNormal);
  }
  return result;
}

// How much of the lift a vertex of the volume takes: 1 within half the band around the height
// map surface (where the border vertices of the volume lie, which are copies of the vertices of the surface, so that
// the seam stays closed), falling to 0 at the band, 0 for the walls and floors of caves. The band function of
// planet_volume_render.glsl (planetVolumeBand), the band of the volume (TpvScene3DPlanet.VolumeBand).
float planetSnowSandVolumeShare(const in vec3 aPlanetLocalPosition, const in vec3 aSphereNormal){
  const float band = uintBitsToFloat(planetData.volumeParameters.z);
  const float surfaceRadius = mix(planetData.bottomRadiusTopRadiusHeightMapScale.x,
                                  planetData.bottomRadiusTopRadiusHeightMapScale.y,
                                  texturePlanetOctahedralMap(PLANET_SNOW_TEXTURES[PLANET_TEXTURE_HEIGHTMAP], aSphereNormal, 0).x);
  return 1.0 - smoothstep(band * 0.5, band, abs(length(aPlanetLocalPosition) - surfaceRadius));
}

// Whether the maps are read at all
bool planetSnowSandActive(){
  return (planetData.flagsResolutions.x & (PLANET_FLAG_SNOW | PLANET_FLAG_SAND | PLANET_FLAG_SAND_BY_SOFTNESS)) != 0u;
}

#endif
