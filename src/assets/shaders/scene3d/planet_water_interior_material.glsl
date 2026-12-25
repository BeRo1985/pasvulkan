#ifndef PLANET_WATER_INTERIOR_MATERIAL_GLSL
#define PLANET_WATER_INTERIOR_MATERIAL_GLSL

// The diffuse approximation used by the indirect light passes scatters
// the deep water colour. The specular share remains in the surface pass.
vec3 waterGIAlbedo(uvec4 baseColorIORs, uvec4 absorptionDeepColor){
  vec3 colour = vec3(unpackHalf2x16(baseColorIORs.x), unpackHalf2x16(baseColorIORs.y).x);
  vec3 scatter = vec3(unpackHalf2x16(absorptionDeepColor.z), unpackHalf2x16(absorptionDeepColor.w).x);
  vec2 ior = unpackHalf2x16(baseColorIORs.z);
  float f = (ior.x - ior.y) / max(1e-5, ior.x + ior.y);
  return clamp(colour * scatter * (1.0 - f * f), vec3(0.0), vec3(1.0));
}

#endif
