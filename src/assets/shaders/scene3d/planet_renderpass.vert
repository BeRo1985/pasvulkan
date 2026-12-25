#version 450 core

#pragma shader_stage(vertex)

#extension GL_EXT_multiview : enable
#extension GL_ARB_separate_shader_objects : enable
#extension GL_ARB_shading_language_420pack : enable
#extension GL_GOOGLE_include_directive : enable
#extension GL_EXT_nonuniform_qualifier : enable
#extension GL_EXT_control_flow_attributes : enable

#if defined(VOLUME_ALL)
  // Every live meshlet of the volume, pulled from its pool by device address (planet_volume_draw.glsl)
  #extension GL_EXT_buffer_reference2 : enable
  #extension GL_EXT_buffer_reference_uvec2 : enable
#endif

#include "bufferreference_definitions.glsl"

#if !defined(VOLUME_ALL)
layout(location = 0) in vec3 inVector;
layout(location = 1) in vec2 inOctahedralEncodedNormal;
#endif

#if defined(RAYTRACING)

layout(location = 0) out vec3 outWorldSpacePosition;

layout(location = 1) flat out vec3 outCameraPosition;

layout(location = 2) out OutBlock {
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 triplanarNormal;
  vec3 triplanarPosition;
//vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  flat uint meshletID;
//vec3 cameraRelativePosition;
#ifdef VELOCITY
  vec4 previousClipSpace;
  vec4 currentClipSpace;
#endif  
} outBlock;

#else

layout(location = 0) out OutBlock {
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 triplanarNormal;
  vec3 triplanarPosition;
  vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  vec3 cameraRelativePosition;
  flat uint meshletID;
#ifdef VELOCITY
  vec4 previousClipSpace;
  vec4 currentClipSpace;
#endif  
} outBlock;
#endif

struct View {
  mat4 viewMatrix;
  mat4 projectionMatrix;
  mat4 inverseViewMatrix;
  mat4 inverseProjectionMatrix;
};

layout(set = 1, binding = 0, std140) uniform uboViews {
  View views[256];
} uView;

// Global descriptor set

#define PLANETS
#include "globaldescriptorset.glsl"
#undef PLANETS

#include "planet_renderpass.glsl"

layout(set = 2, binding = 0) uniform sampler2D uTextures[]; // 0 = height map, 1 = normal map, 2 = tangent bitangent map

#include "octahedralmap.glsl"
#include "tangentspacebasis.glsl"

#if defined(VOLUME_ALL)
#include "planet_volume_meshlet.glsl"
#include "planet_volume_draw.glsl"
#endif

uint viewIndex = pushConstants.viewBaseIndex + uint(gl_ViewIndex);
mat4 viewMatrix = uView.views[viewIndex].viewMatrix;
mat4 projectionMatrix = uView.views[viewIndex].projectionMatrix;
mat4 inverseViewMatrix = uView.views[viewIndex].inverseViewMatrix;

void main(){

#if defined(VOLUME_ALL)
  // Three vertices for each triangle a meshlet of the pool can hold: those of a triangle beyond the count of its
  // meshlet, or of a meshlet that is not live, all at the same place outside of the clip volume (dropped as degenerate)
  uint meshletIndex = uint(gl_VertexIndex) / (MESH_MESHLET_TRIANGLES * 3u);
  uint triangleIndex = (uint(gl_VertexIndex) % (MESH_MESHLET_TRIANGLES * 3u)) / 3u;
  if((!volumeDrawMeshletLive(meshletIndex)) || (triangleIndex >= volumeDrawMeshletCounts(meshletIndex).y)){
    outBlock.position = vec3(0.0);
    outBlock.sphereNormal = vec3(0.0, 0.0, 1.0);
    outBlock.normal = vec3(0.0, 0.0, 1.0);
    outBlock.triplanarNormal = vec3(0.0, 0.0, 1.0);
    outBlock.triplanarPosition = vec3(0.0);
#if !defined(RAYTRACING)
    outBlock.worldSpacePosition = vec3(0.0);
    outBlock.cameraRelativePosition = vec3(0.0);
#endif
    outBlock.viewSpacePosition = vec3(0.0);
    outBlock.meshletID = 0u;
#ifdef VELOCITY
    outBlock.currentClipSpace = vec4(0.0, 0.0, 0.0, 1.0);
    outBlock.previousClipSpace = vec4(0.0, 0.0, 0.0, 1.0);
#endif
#if defined(RAYTRACING)
    outWorldSpacePosition = vec3(0.0);
    outCameraPosition = vec3(0.0);
#endif
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    return;
  }
  uvec4 vertexData = volumeDrawMeshletVertex(meshletIndex, volumeDrawMeshletTriangle(meshletIndex, triangleIndex)[uint(gl_VertexIndex) % 3u]);
  vec3 inVector = uintBitsToFloat(vertexData.xyz);
  vec2 inOctahedralEncodedNormal = unpackSnorm2x16(vertexData.w);
#endif

  vec3 sphereNormal = normalize(inVector);

  mat4 viewProjectionMatrix = projectionMatrix * viewMatrix;

#if 1
  // The actual standard approach
  vec3 cameraPosition = inverseViewMatrix[3].xyz;
#else
  // This approach assumes that the view matrix has no scaling or skewing, but only rotation and translation.
  vec3 cameraPosition = (-viewMatrix[3].xyz) * mat3(viewMatrix);
#endif   

  vec3 position = (planetData.modelMatrix * vec4(inVector, 1.0)).xyz;

  vec3 triplanarPosition = (planetData.triplanarMatrix * vec4(inVector, 1.0)).xyz;
 
  vec3 worldSpacePosition = position;

  vec3 normal = octSignedDecode(inOctahedralEncodedNormal);

  // The indirect lighting draw of the pools already supplies the exact
  // surface. Only terrain vertices receive the rock displacement.
  //if((planetData.flagsResolutions.x & (1u << 1u)) != 0){
  if((pushConstants.unused0 == 0.0) && ((planetData.flagsResolutions.x & (1u << 1u)) != 0)){

    layerMaterialSetup(sphereNormal);

    multiplanarSetup(position, vec3(1e-6), vec3(1e-6), normal);

    float displacement = 1.0 - clamp(getLayeredMultiplanarHeight(), 0.0, 1.0);

    position -= normal * displacement * 0.25;

  }

  vec4 viewSpacePosition = viewMatrix * vec4(position, 1.0);
  viewSpacePosition.xyz /= viewSpacePosition.w;

  outBlock.position = position;         
  outBlock.sphereNormal = sphereNormal;
  outBlock.normal = normalize((planetData.normalMatrix * vec4(normal, 0.0)).xyz);
  outBlock.triplanarNormal = normalize((planetData.triplanarNormalMatrix * vec4(normal, 0.0)).xyz);
  outBlock.triplanarPosition = triplanarPosition;
#if !defined(RAYTRACING)
  outBlock.worldSpacePosition = worldSpacePosition;
#endif
  outBlock.viewSpacePosition = viewSpacePosition.xyz;
  outBlock.meshletID = 0u; // No meshlet ID in vertex shader path
#if !defined(RAYTRACING)
  outBlock.cameraRelativePosition = worldSpacePosition - cameraPosition;
#endif
#ifdef VELOCITY
  outBlock.currentClipSpace = (projectionMatrix * viewMatrix) * vec4(position, 1.0);
  outBlock.previousClipSpace = (uView.views[viewIndex + pushConstants.countAllViews].projectionMatrix * uView.views[viewIndex + pushConstants.countAllViews].viewMatrix) * (planetData.reprojectionMatrix * vec4(position, 1.0));
#endif

#if defined(RAYTRACING)
  outWorldSpacePosition = worldSpacePosition;
  outCameraPosition = cameraPosition;
#endif

  gl_Position = viewProjectionMatrix * vec4(position, 1.0);

}
