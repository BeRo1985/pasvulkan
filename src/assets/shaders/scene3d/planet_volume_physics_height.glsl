#ifndef PLANET_VOLUME_PHYSICS_HEIGHT_GLSL
#define PLANET_VOLUME_PHYSICS_HEIGHT_GLSL

// The vertices of the physics mesh of the surface for the physics pass of the volume (a mesh info with
// MESH_FLAG_PHYSICS_SURFACE): read from the vertices the GPU made for the physics mesh of the surface, of which the CPU
// has its copy (TpvScene3DPlanet.GetPhysicsVertex), so that the vertices of the surface and the ground heights of the
// columns without a page come out as on the CPU (TpvScene3DPlanetVolumePhysicsTileBuilder). Included after
// planet_volume.glsl and planet_volume_mesh.glsl by a shader that defines VOLUME_COLUMN_HEIGHT_HOOK.

layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer MeshPhysicsVertices {
  uvec4 vertices[]; // xyz = the position (planet-local), w = the octahedral normal; by tiles
};

// A vertex of the physics mesh of the surface at its grid coordinates, which may lie outside of the map (wrapped as
// GetPhysicsVertex wraps them)
vec3 meshPhysicsVertex(const in ivec2 coordinates){
  int resolution = mesh.physicsResolution;
  int tileResolution = mesh.physicsTileResolution;
  ivec2 c = wrapOctahedralTexelCoordinates(coordinates, ivec2(resolution));
  ivec2 tile = c / ivec2(tileResolution);
  ivec2 local = c - (tile * tileResolution);
  uint index = (uint((tile.y * mesh.physicsTileMapResolution) + tile.x) * uint(tileResolution * tileResolution)) +
               uint((local.y * tileResolution) + local.x);
  return uintBitsToFloat(MeshPhysicsVertices(mesh.physicsVertices).vertices[index].xyz);
}

// x - c * c of a positive float c and x, worked out without a fused operation (whose rounding a GPU need not keep): c
// split into two halves of 12 bits (Veltkamp), whose products are exact, so that only the last two steps round, the
// same on the CPU (TpvScene3DPlanetVolumePhysicsTileBuilder.SquareRootResidual)
float meshSquareRootResidual(const in float c, const in float x){
  precise float t = c * 4097.0;
  precise float high = t - (t - c);
  precise float low = c - high;
  precise float residual = ((x - (high * high)) - ((high * low) * 2.0)) - (low * low);
  return residual;
}

// The square root of a float rounded the same on every GPU and on the CPU (sqrt need not be exact on a GPU): of the
// floats around the approximate root the one whose square lies nearest to x by meshSquareRootResidual, the smaller one
// on a tie, as TpvScene3DPlanetVolumePhysicsTileBuilder.ExactSquareRoot
float meshExactSquareRoot(const in float x){
  if(x <= 0.0){
    return 0.0;
  }
  uint approximate = floatBitsToUint(sqrt(x));
  float best = uintBitsToFloat(approximate - 2u);
  float bestResidual = abs(meshSquareRootResidual(best, x));
  for(uint offset = 1u; offset <= 4u; offset++){
    float candidate = uintBitsToFloat((approximate - 2u) + offset);
    float residual = abs(meshSquareRootResidual(candidate, x));
    if(residual < bestResidual){
      best = candidate;
      bestResidual = residual;
    }
  }
  return best;
}

// The length of a vertex of the physics mesh of the surface, the same on every GPU and on the CPU (the sum of the
// squares in this order, nothing contracted, and the exact square root)
float meshPhysicsVertexHeight(const in ivec2 coordinates){
  vec3 v = meshPhysicsVertex(coordinates);
  precise float squared = ((v.x * v.x) + (v.y * v.y)) + (v.z * v.z);
  return meshExactSquareRoot(squared);
}

// The ground height of a column (wrapped) for the physics pass: bilinear over the lengths of the four vertices of the
// physics around its direction, as TpvScene3DPlanetVolumePhysicsTileBuilder.ColumnHeight (and GetHeight of the
// planet); the height map elsewhere. Both grids are the same octahedral map, so that the place of the column on the
// grid of the physics is its place on the map of the columns (the last row and column moved by half a column) times
// the ratio of both resolutions, a power of two, exactly; not over the sphere, whose functions a GPU need not work out
// as the CPU does (a hair on the weights moves the height, and a field that close to a decision of the cells moves
// a vertex of the physics by millimeters). Every step the same on every GPU and on the CPU.
bool volumeColumnHeightHook(const in ivec2 column, out float height){
  if(((mesh.flags & MESH_FLAG_PHYSICS_SURFACE) == 0u) || all(equal(mesh.physicsVertices, uvec2(0u)))){
    height = 0.0;
    return false;
  }
  int last = volume.columnResolution - 1;
  vec2 uv = vec2(column);
  if(column.x == last){
    uv.x -= 0.5;
    if(column.y == last){
      uv.y -= 0.5;
    }
  }else if(column.y == last){
    uv.y -= 0.5;
  }
  //vec3 direction = octPlanetUnsignedDecode(uv / vec2(float(volume.columnResolution)));
  //vec2 p = octPlanetUnsignedEncode(direction) * float(mesh.physicsResolution);
  precise vec2 p = uv * (float(mesh.physicsResolution) / float(volume.columnResolution));
  ivec2 i = ivec2(floor(p));
  precise vec2 f = p - vec2(i);
  float h00 = meshPhysicsVertexHeight(i);
  float h10 = meshPhysicsVertexHeight(i + ivec2(1, 0));
  float h01 = meshPhysicsVertexHeight(i + ivec2(0, 1));
  float h11 = meshPhysicsVertexHeight(i + ivec2(1, 1));
  precise float oneMinusX = 1.0 - f.x;
  precise float oneMinusY = 1.0 - f.y;
  precise float lower = (h00 * oneMinusX) + (h10 * f.x);
  precise float upper = (h01 * oneMinusX) + (h11 * f.x);
  precise float result = (lower * oneMinusY) + (upper * f.y);
  height = result;
  return true;
}

#endif
