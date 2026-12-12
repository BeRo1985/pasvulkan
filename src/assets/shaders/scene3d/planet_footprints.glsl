#ifndef PLANET_FOOTPRINTS_GLSL
#define PLANET_FOOTPRINTS_GLSL

// Footprint map: a small square map of the ground around a moving anchor point, into which feet press real
// looking prints. It lies on the tangent plane at the anchor (gnomonic projection, so straight lines on the
// sphere stay straight), and is resampled into a new tangent plane when the anchor moves on.
//
// Map texel (RGBA32F, a half float cannot count a minute down in frame steps):
//   x = height of the print in meters, unfaded (negative = pressed in, positive = pushed up rim)
//   y = life, 1 = fresh, falls to 0 over the fade time, 0 = nothing there
//   z = height as it is drawn, x faded by the life
//   w = planet radius of the ground the print was made on, so that bridges, roofs and caves do not show it
//
// Parameter texels (RGBA32F, 8x1, PLANET_TEXTURE_FOOTPRINTPARAMETERS):
//   [0] xyz = anchor direction, w = reference radius in meters
//   [1] xyz = tangent, w = window size in meters
//   [2] xyz = bitangent, w = unused
//   [3] x = 1.0 while the map holds anything, yzw = unused; 0.0 also while the footprints were never switched on,
//       then PLANET_TEXTURE_FOOTPRINTMAP is only a stand-in and must not be read
//   [4..7] how deep prints go into each of the 16 planet materials (0 = not at all, 1 = fully), 4 per texel

// Direction to map coordinates (0 .. 1 inside the window), scale = reference radius / window size
vec2 footprintDirectionToUV(const in vec3 direction, const in vec3 anchor, const in vec3 tangent, const in vec3 bitangent, const in float scale){
  const float c = dot(direction, anchor);
  return (c > 1e-3) ? fma(vec2(dot(direction, tangent), dot(direction, bitangent)) / c, vec2(scale), vec2(0.5)) : vec2(-1.0);
}

// Map coordinates to direction, the inverse of footprintDirectionToUV
vec3 footprintUVToDirection(const in vec2 uv, const in vec3 anchor, const in vec3 tangent, const in vec3 bitangent, const in float scale){
  const vec2 q = (uv - vec2(0.5)) / scale;
  return normalize(anchor + (tangent * q.x) + (bitangent * q.y));
}

#endif
