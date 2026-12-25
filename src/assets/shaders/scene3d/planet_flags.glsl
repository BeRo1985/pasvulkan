#ifndef PLANET_FLAGS_GLSL
#define PLANET_FLAGS_GLSL

// The bits of planetData.flagsResolutions.x (TpvScene3DPlanet.TPlanetData.Flags). The one source of these values for
// the shaders: the Pascal side has a constant of the same name for each (TpvScene3DPlanet.PlanetFlag*), and an
// automatic test compares the two. Flags of other words, such as the PLANET_TERRAIN_FLAG_* bits of the push constants
// in planet_terrain.glsl, do not belong here.

// Wireframe overlay of the terrain
#define PLANET_FLAG_WIREFRAME (1u << 0u)

// Displacement mapping of the terrain vertices by the layered material height
#define PLANET_FLAG_DISPLACEMENT_MAPPING (1u << 1u)

// Parallax mapping of the terrain materials
#define PLANET_FLAG_PARALLAX_MAPPING (1u << 2u)

// Water surface normal handling toggles. The pipe simulation cannot reach an exact constant-radius equilibrium on the
// distorted octahedral grid, so still water keeps a static high-frequency wobble in the simulated column that shows up
// on the specular surface.
#define PLANET_WATER_FLAG_COARSE_SIM_NORMAL (1u << 3u) // Sample the simulated height with a wider stencil so the high-frequency wobble averages out
#define PLANET_WATER_FLAG_CALM_SURFACE_NORMAL (1u << 4u) // Blend the surface normal toward the radial normal where the water is calm (uses the activity map)

// Where the grass ground texture sits in the layer order. Cleared, it goes on top of everything, which is
// what it always did. Set, it goes over the default ground texture but under the painted layers, so that a
// painted layer covers the grass instead of the other way round. The default ground already lies beneath the
// painted layers through its complement weight, so the whole reordering amounts to blending the grass into
// the default ground material and leaving the on-top step out.
#define PLANET_FLAG_GRASS_UNDER_LAYERS (1u << 5u)

// Apply the Lambertian OneOverPI of pbr.glsl to the direct downwelling irradiance accumulated in
// planet_water.frag's processLight, so it meets waterDiffuseAmbient in the same "ready to multiply by
// albedo" convention. Off reproduces the historical unnormalized sum, where the direct part outweighed
// the ambient one by a factor of PI. Affects the deep-water color, the shore foam and the whitecaps.
#define PLANET_WATER_FLAG_NORMALIZED_DOWNWELLING (1u << 6u)

// The surface levelling average is available precomputed in PLANET_TEXTURE_WATERLEVELMAP, so one sample can
// replace the inline stencil. The Pascal side only sets this once the bake has actually run and while its
// preconditions hold (see planet_water_level_bake.comp); when it is clear the inline path is used instead, so
// the two always produce a result, never a missing one.
#define PLANET_WATER_FLAG_BAKED_SURFACE_LEVEL (1u << 7u)

// Render the water surface as the dielectric it physically is, which overrides the configured metalness with
// zero, so that the reflection runs through the dielectric branch of the image based lighting and the Fresnel
// term of the configured index of refraction, instead of through the metal branch whose F0 is the base color.
// Exists next to the metalness value itself so that the two looks can be compared without editing the value.
#define PLANET_WATER_FLAG_DIELECTRIC_SURFACE (1u << 8u)

// Show the own radiance fraction which the water surface hands to the aerial perspective pass as grey on the
// water itself, instead of the water color. Near one means that the surface is almost purely its own light,
// which is what it should be at the limb, where it is a mirror; lower means that background light shines or
// refracts through it, which is what shallow water should show.
#define PLANET_WATER_FLAG_DEBUG_OWN_RADIANCE_WEIGHT (1u << 9u)

// The rendered surface comes from the level of the wet neighbours (getWaterNeighbourLevelColumn) instead of the
// levelling over a wide stencil (getWaterLevelledColumn): a wet point shows its own level, a dry point beside water
// takes the level of its wet neighbours but never more than its own ground, so the surface runs level into a spike of
// the ground instead of climbing it.
#define PLANET_WATER_FLAG_NEIGHBOUR_LEVEL (1u << 10u)

// Snow lies somewhere on the planet: the snow map (PLANET_TEXTURE_SNOWMAP) is read, see planet_snow.glsl
#define PLANET_FLAG_SNOW (1u << 11u)

// Sand is pressed somewhere on the planet: the sand map (PLANET_TEXTURE_SANDMAP) is read, see planet_snow.glsl
#define PLANET_FLAG_SAND (1u << 12u)

// Sand lies where the ground is soft: the share of sand at a place is the softness of the ground materials there (the
// footprint softness, PLANET_TEXTURE_FOOTPRINTPARAMETERS texels 4..7), instead of everywhere (PLANET_FLAG_SAND)
#define PLANET_FLAG_SAND_BY_SOFTNESS (1u << 13u)

#endif
