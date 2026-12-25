#ifndef PLANET_VOLUME_MESHLET_GLSL
#define PLANET_VOLUME_MESHLET_GLSL

// The layout of a meshlet of the volume of a planet in its pool (see MeshMeshlet in planet_volume_mesh.glsl), for the
// shaders that mesh the volume and those that cull and draw it. A meshlet: a header of 64 bytes (its block key, its
// counts, the next meshlet of its block, the count of its border vertices, its bounds with the radius of its sphere in
// boundsMin.w, and the center of its sphere), its vertices (16 bytes each as the vertices of the surface: position and
// octahedral normal), their sources, its triangles as three local indices of 16 bits each (two to a word, the lower
// first), and its border list. The size of a meshlet and the offset of its vertices are multiples of 16 bytes and the
// offset of its indices a multiple of 2, so that the pool is the vertex buffer and the index buffer (16 bit indices)
// of the vertex path as well, with a vertex offset and a first index per meshlet.

#define MESH_MESHLET_VERTICES 128
#define MESH_MESHLET_TRIANGLES 256
#define MESH_MESHLET_INDEX_WORDS ((MESH_MESHLET_TRIANGLES * 3) / 2)
#define MESH_MESHLET_BYTES 4288u
#define MESH_MESHLET_VERTICES_OFFSET 64u   // bytes from the start of a meshlet
#define MESH_MESHLET_SOURCES_OFFSET (MESH_MESHLET_VERTICES_OFFSET + (16u * uint(MESH_MESHLET_VERTICES)))
#define MESH_MESHLET_INDICES_OFFSET 2624u  // bytes from the start of a meshlet (after the vertices and their sources)
#define MESH_MESHLET_FREE 0xffffffffu
#define MESH_MESHLET_NONE 0xffffffffu

// The header of a meshlet, what the cull pass reads
struct MeshMeshletHeader {
  uint blockKey;
  uint counts;          // vertices | triangles << 8 | sub-block << 20
  uint next;
  uint countBorder;
  vec4 boundsMin;       // and the radius of the sphere in .w
  vec4 boundsMax;
  vec4 sphereCenter;
};

#endif
