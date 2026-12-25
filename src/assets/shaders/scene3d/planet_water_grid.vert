#version 450 core

#pragma shader_stage(vertex)

// The vertex path of the water grid, see planet_water_grid.glsl: one instance per node chosen by
// planet_water_grid_select.comp, drawn with a fixed index buffer of WATER_GRID_SIZE x WATER_GRID_SIZE cells. Hands the
// fragment shader the same block as the tessellation evaluation shader does.

#extension GL_EXT_multiview : enable
#extension GL_ARB_separate_shader_objects : enable
#extension GL_ARB_shading_language_420pack : enable
#extension GL_EXT_nonuniform_qualifier : enable
#extension GL_EXT_control_flow_attributes : enable
#extension GL_GOOGLE_include_directive : enable

#include "bufferreference_definitions.glsl"

layout(location = 0) out OutBlock {
  vec3 localPosition;
  vec3 position;
  vec3 sphereNormal;
  vec3 normal;
  vec3 worldSpacePosition;
  vec3 viewSpacePosition;
  vec3 cameraRelativePosition;
  float mapValue;
  float waterOverSurface;
  float drawnColumn; // see getWaterDrawData in planet_water.glsl
  float runSpeed; // likewise
  vec3 pointNormal; // see getWaterPointNormal in planet_water.glsl, in planet space
  float underWater;
  flat uint meshletID;
} outBlock;

out gl_PerVertex {
  vec4 gl_Position;
  float gl_PointSize;
  float gl_ClipDistance[];
};

struct View {
  mat4 viewMatrix;
  mat4 projectionMatrix;
  mat4 inverseViewMatrix;
  mat4 inverseProjectionMatrix;
};

// Global descriptor set

#define PLANETS
#include "globaldescriptorset.glsl"
#undef PLANETS

// Global planet descriptor set

layout(set = 1, binding = 0, std140) uniform uboViews {
  View views[256];
} uView;

// Per planet descriptor set

layout(set = 2, binding = 0) uniform sampler2D uPlanetTextures[];
layout(set = 2, binding = 0) uniform sampler2DArray uPlanetArrayTextures[];

#define PLANET_WATER
#include "planet_renderpass.glsl"

#include "planet_textures.glsl"

#include "octahedral.glsl"
#include "octahedralmap.glsl"

uint viewIndex = pushConstants.viewBaseIndex + uint(gl_ViewIndex);
mat4 viewMatrix = uView.views[viewIndex].viewMatrix;
mat4 projectionMatrix = uView.views[viewIndex].projectionMatrix;
mat4 inverseViewMatrix = uView.views[viewIndex].inverseViewMatrix;

vec3 planetCenter = vec3(0.0);
float planetBottomRadius = planetData.bottomRadiusTopRadiusHeightMapScale.x;
float planetTopRadius = planetData.bottomRadiusTopRadiusHeightMapScale.y;

mat4 planetModelMatrix = planetData.modelMatrix;
mat4 planetInverseModelMatrix = inverse(planetModelMatrix);

#define WATER_GRID_SURFACE
#include "planet_water.glsl"
#undef WATER_GRID_SURFACE

// Per water render pass descriptor set

#define WATER_GRID_SET 3
#define WATER_GRID_NODES_BINDING 3
#define WATER_GRID_STATE_BINDING 4
#include "planet_water_grid.glsl"

void main(){

  mat4 viewProjectionMatrix = projectionMatrix * viewMatrix;

  vec3 cameraPosition = inverseViewMatrix[3].xyz;

  //uint node = waterGridNodes.nodes[gl_InstanceIndex];
  uint node = waterGridRead(uint(gl_InstanceIndex));

  uint vertexIndex = uint(gl_VertexIndex);
  uvec2 gridPoint = uvec2(vertexIndex % (WATER_GRID_SIZE + 1u), vertexIndex / (WATER_GRID_SIZE + 1u));

  WaterGridVertex gridVertex = waterGridGetVertex(node, gridPoint);

  vec3 sphereNormal;
  vec2 drawData;
  vec2 surface = waterGridVertexSurface(gridVertex, sphereNormal, drawData);
  float sphereHeight = surface.x;

  vec3 localPosition = sphereNormal * ((sphereHeight > 1e-6) ? clamp(sphereHeight, planetBottomRadius * 0.5, planetTopRadius) : 1e-6);

  vec3 position = (planetModelMatrix * vec4(localPosition, 1.0)).xyz;

  vec4 viewSpacePosition = viewMatrix * vec4(position, 1.0);
  viewSpacePosition.xyz /= viewSpacePosition.w;

  outBlock.localPosition = localPosition;
  outBlock.position = position;
  outBlock.sphereNormal = sphereNormal;
  outBlock.normal = normalize((planetData.normalMatrix * vec4(sphereNormal, 0.0)).xyz);
  outBlock.worldSpacePosition = position;
  outBlock.viewSpacePosition = viewSpacePosition.xyz;
  outBlock.cameraRelativePosition = position - cameraPosition;
  outBlock.mapValue = mapHeight(localPosition, sphereHeight);
  outBlock.waterOverSurface = (surface.y > 1e-6) ? 1.0 : 0.0;
  outBlock.drawnColumn = drawData.x;
  outBlock.runSpeed = drawData.y;
  outBlock.pointNormal = getWaterPointNormal(gridVertex.uv, int(gridVertex.cellStep));
  //outBlock.underWater = (waterGridState.underWater != 0u) ? 1.0 : 0.0;
  outBlock.underWater = (waterGridState.underWater == 1u) ? 1.0 : ((waterGridState.underWater == 2u) ? 0.5 : 0.0); // 0.5 = water line through the lens
#ifdef PLANET_WATER_INTERIOR_GLSL
  // Inside a water volume of the interior its own camera test decides, per view, see planet_water_grid_select.comp
  //if(wiHasGeometry()){
  if(wiHasGeometry() && ((wiCameraFlags(viewIndex) & wiVolume) != 0u)){
    outBlock.underWater = float((wiCameraFlags(viewIndex) & wiSubmerged) != 0u);
  }
#endif
  outBlock.meshletID = ((pushConstants.flags & (1u << 3u)) != 0u) ? ((uint(gl_InstanceIndex) * 2654435761u) | 0x80000000u) : 0u; // Debug colours per node

  gl_Position = viewProjectionMatrix * vec4(position, 1.0);

}
