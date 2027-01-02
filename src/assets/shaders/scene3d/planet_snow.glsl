#ifndef PLANET_SNOW_GLSL
#define PLANET_SNOW_GLSL

// Snow and sand on the ground: two planet-wide maps in the octahedral layout of the height map (texel t lies at the
// direction octPlanetUnsignedDecode(t / resolution), read with texturePlanetOctahedralMap), each one image with two
// views. The brush pass (planet_snow_brush.comp) writes the integer view with exact fixed point arithmetic, the same as
// its CPU twin (TpvScene3DPlanet.TSnowSandMaps), so that both give the same bits on every machine; everything else
// reads the normalized view, filtered by the hardware.
//
// Snow map: R16_UINT / R16_UNORM, the depth of the snow above the ground in units of PLANET_SNOW_UNIT meters
// (0 .. 65535, that is 0 .. 6.5535 m).
// Sand map: R16_SINT / R16_SNORM, the displacement of the sand surface against the untouched ground in units of
// PLANET_SAND_UNIT meters (0 = untouched, below zero a dent, above zero a heap). Whether sand lies at a place at all
// does not come from the map but from PLANET_FLAG_SAND (everywhere) or from the softness of the ground materials.
//
// The same values as the constants of TpvScene3DPlanet (compared by an automatic test).

#include "planet_flags.glsl"
#include "planet_textures.glsl" // PLANET_TEXTURE_SNOWMAP and PLANET_TEXTURE_SANDMAP

#define PLANET_SNOW_UNIT 0.0001
#define PLANET_SAND_UNIT 0.0001

// Meters of the full normalized range of the views: 65535 and 32767 units
#define PLANET_SNOW_NORMALIZED_SCALE 6.5535
#define PLANET_SAND_NORMALIZED_SCALE 3.2767

// The operations of a brush (bits 0..3 of the operation word of the push constants)
#define PLANET_SNOW_BRUSH_OPERATION_ADD 0u
#define PLANET_SNOW_BRUSH_OPERATION_PRESS_TO 1u
#define PLANET_SNOW_BRUSH_OPERATION_RELAX_TO_ZERO 2u
#define PLANET_SNOW_BRUSH_OPERATION_GLOBAL_ADD_CAPPED 3u
#define PLANET_SNOW_BRUSH_OPERATION_GLOBAL_SET 4u
#define PLANET_SNOW_BRUSH_OPERATION_MASK 0xfu
#define PLANET_SNOW_BRUSH_FLAG_RAGGED (1u << 8u)
#define PLANET_SNOW_BRUSH_FLAG_SIGNED (1u << 9u) // the sand map: signed values
#define PLANET_SNOW_BRUSH_FLAG_WEIGHTED (1u << 10u) // a planet-wide add weighted per place, see the weights of the brush pass
#define PLANET_SNOW_ATMOSPHERE_WEIGHT_RESOLUTION 256 // TpvScene3DPlanet.TSnowSandMaps.AtmosphereWeightResolution

#endif
