#ifndef PLANET_VOLUME_DRAW_GLSL
#define PLANET_VOLUME_DRAW_GLSL

// The meshlets of the volume of a planet as the render pass of the planet draws them from the pool of the published
// render data (TpvScene3DPlanet.TVolumeRender): the visible meshlets of the view from the lists of the cull pass
// (planet_volume_cull.comp, the main or the disocclusion list), or every live meshlet of the pool where the view has
// no cull in this frame; their headers, vertices (16 bytes as those of the surface) and 16 bit local indices (see
// planet_volume_meshlet.glsl).
//
// Requires planet_volume_meshlet.glsl and the planet data (planetData) and the push constants of the render pass of
// the planet (volumeList, volumeListWhich, volumeCapacity) to be declared before, with uvec2 buffer references.

#define VOLUME_DRAW_TASK_MESHLETS 32u      // the meshlets of a workgroup of the task shader (VOLUME_CULL_TASK_MESHLETS)
#define VOLUME_DRAW_LIST_HEADER_WORDS 8u   // the dispatch arguments of both lists (VOLUME_CULL_LIST_HEADER_WORDS)
#define VOLUME_DRAW_LIST_MAIN 0u
#define VOLUME_DRAW_LIST_DISOCCLUSION 1u
#define VOLUME_DRAW_LIST_ALL 2u            // every live meshlet of the pool
#define VOLUME_DRAW_MAXIMUM_CASCADES 8u
#define VOLUME_DRAW_CHUNK_TRIANGLES 42u    // the triangles of a mesh workgroup of the voxelization (126 vertices, each its own)
#define VOLUME_DRAW_CHUNKS 7u              // the most of them per meshlet (MESH_MESHLET_TRIANGLES / 42, rounded up)
#define VOLUME_DRAW_NONE 0xffffffffu

layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer VolumeDrawMeshletHeader {
  MeshMeshletHeader header;
};

layout(buffer_reference, std430, buffer_reference_align = 16) readonly buffer VolumeDrawVertices {
  uvec4 vertices[];
};

layout(buffer_reference, std430, buffer_reference_align = 4) readonly buffer VolumeDrawWords {
  uint words[];
};

// The address plus a byte offset
uvec2 volumeDrawAddressOffset(const in uvec2 address, const in uint offset){
  uint low = address.x + offset;
  return uvec2(low, address.y + ((low < address.x) ? 1u : 0u));
}

// The address of a meshlet of the pool
uvec2 volumeDrawMeshletAddress(const in uint meshletIndex){
  return volumeDrawAddressOffset(planetData.volumePoolLive.xy, meshletIndex * MESH_MESHLET_BYTES);
}

// The counts of a meshlet: its vertices and its triangles
uvec2 volumeDrawMeshletCounts(const in uint meshletIndex){
  uint counts = VolumeDrawMeshletHeader(volumeDrawMeshletAddress(meshletIndex)).header.counts;
  return uvec2(counts & 0xffu, (counts >> 8u) & 0xfffu);
}

// A vertex of a meshlet: its planet-local position and its normal (octahedral, two signed 16 bit halves)
uvec4 volumeDrawMeshletVertex(const in uint meshletIndex, const in uint vertexIndex){
  return VolumeDrawVertices(volumeDrawAddressOffset(volumeDrawMeshletAddress(meshletIndex), MESH_MESHLET_VERTICES_OFFSET)).vertices[vertexIndex];
}

// Source kind 3 is CELL_REFERENCE_SURFACE. The border pass copied this vertex
// from the visual surface, which can be higher than the fine height map.
bool volumeDrawSurfaceVertex(const in uint meshletIndex, const in uint vertexIndex){
  VolumeDrawWords sources = VolumeDrawWords(volumeDrawAddressOffset(volumeDrawMeshletAddress(meshletIndex), MESH_MESHLET_SOURCES_OFFSET));
  return (sources.words[vertexIndex] >> 30u) == 3u;
}

// The local indices of the three corners of a triangle of a meshlet
uvec3 volumeDrawMeshletTriangle(const in uint meshletIndex, const in uint triangleIndex){
  VolumeDrawWords indices = VolumeDrawWords(volumeDrawAddressOffset(volumeDrawMeshletAddress(meshletIndex), MESH_MESHLET_INDICES_OFFSET));
  uvec3 result;
  for(uint corner = 0u; corner < 3u; corner++){
    uint index = (triangleIndex * 3u) + corner;
    uint word = indices.words[index >> 1u];
    result[corner] = ((index & 1u) == 0u) ? (word & 0xffffu) : (word >> 16u);
  }
  return result;
}

// Whether a meshlet of the pool belongs to a block in the published render data
bool volumeDrawMeshletLive(const in uint meshletIndex){
  return (meshletIndex < planetData.volumeParameters.x) &&
         ((VolumeDrawWords(planetData.volumePoolLive.zw).words[meshletIndex >> 5u] & (1u << (meshletIndex & 31u))) != 0u);
}

// The meshlet at a place of the list the draw takes (VOLUME_DRAW_NONE beyond its end): of the main or the
// disocclusion list of the view, or every live meshlet of the pool
uint volumeDrawListMeshlet(const in uint at){
  uint which = pushConstants.volumeListWhich;
  if(which == VOLUME_DRAW_LIST_ALL){
    return volumeDrawMeshletLive(at) ? at : VOLUME_DRAW_NONE;
  }else{
    VolumeDrawWords list = VolumeDrawWords(pushConstants.volumeList);
    return (at < list.words[(which * 4u) + 3u]) ? list.words[VOLUME_DRAW_LIST_HEADER_WORDS + (which * pushConstants.volumeCapacity) + at] : VOLUME_DRAW_NONE;
  }
}

#endif
