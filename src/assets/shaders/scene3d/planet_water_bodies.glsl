#ifndef PLANET_WATER_BODIES_GLSL
#define PLANET_WATER_BODIES_GLSL

// Bodies in the water: figures, vehicles and objects which displace water.
//
// For the water a body counts as raised ground, by the part of it that lies under the water surface, and that is
// all. The outflow pass then pushes the water out by itself (the splash and the ring when something falls in, the
// bow wave and the wake when something moves through) and lets it back in behind, without a wave field of its own
// and without adding or removing any water.
//
// The CPU side keeps a fixed slot per body and uploads the position and shape of all slots once per frame. The body
// pass (planet_water_simulation_bodies.comp) then measures the water level beside each body and ramps the body's
// displacement in and out, and the outflow pass evaluates the bodies analytically for every cell it reads, so there
// is no obstacle map to keep up to date.
//
// Requires octahedral.glsl and the push constants of planet_water_simulation.glsl.

#define WATER_BODIES_MAX 64 // Must match TWaterBodies.MaxBodies on the Pascal side

layout(set = 0, binding = 9, std430) buffer WaterBodies {
  // x = seconds since the previous body pass, y = ramp in rate and z = ramp out rate of the displacement (both per
  // second), w = distance of the level probe beside a body, in body radii
  vec4 header;
  // xyz = centre in planet space (metres), w = horizontal radius in metres, 0 = slot unused
  vec4 bodyPositionRadius[WATER_BODIES_MAX];
  // x = vertical half extent in metres, y = 1 for a standing figure (an upright cylinder from its feet up to its
  // head) plus its draught limit in metres (1 = none), 0 for an ellipsoid, z = 1 starts the slot's state afresh (a
  // new body in it), w = 1 while the body fades out
  vec4 bodyShape[WATER_BODIES_MAX];
  // Written by the body pass only: x = water level beside the body (radius in metres, 0 = no water seen yet),
  // y = displacement weight from 0 to 1
  vec4 bodyState[WATER_BODIES_MAX];
} waterBodies;

// Height in metres by which a body raises the ground for the water in the cell in the given unit direction, whose
// ground lies at groundRadius: the vertical section of the body through the cell's column, cut off below by the
// ground and above by the water level beside the body. A standing figure is an upright cylinder with a soft rim
// from its feet up to its head, where its feet are its centre minus the half extent: standing on the ground that
// fills the column from the ground up, on a slope as well, and in a jump or above the water it starts at the feet.
// An ellipsoid lies between its lower and its upper surface.
float getWaterBodyObstacle(const in uint bodyIndex, const in vec3 direction, const in float groundRadius){
  const vec4 positionRadius = waterBodies.bodyPositionRadius[bodyIndex];
  const vec4 state = waterBodies.bodyState[bodyIndex];
  const float radius = positionRadius.w;
  if((radius <= 0.0) || (state.x <= 0.0) || (state.y <= 0.0)){
    return 0.0;
  }
  const float along = dot(positionRadius.xyz, direction);
  const float distanceToAxis = length(positionRadius.xyz - (direction * along));
  if((along <= 0.0) || (distanceToAxis >= radius)){
    return 0.0;
  }
  const vec4 shape = waterBodies.bodyShape[bodyIndex];
  float bottom, top, rim;
  if(shape.y > 0.5){
    bottom = max(along - shape.x, groundRadius);
    // The draught limit, what shape.y carries above 1: the figure displaces only down to that many metres below the
    // water level beside it, which the body pass measures exactly. A wading figure is no boat; as a pillar over the
    // whole depth it pushed the water up in front of it as high as itself. Taken from the level here and not from
    // the coarse water map on the CPU side, which lies decimetres off near a bank and in a bend of a channel.
    if(shape.y > 1.0){
      bottom = max(bottom, state.x - (shape.y - 1.0));
    }
    top = along + shape.x;
    rim = 1.0 - smoothstep(radius * 0.7, radius, distanceToAxis);
  }else{
    const float halfSection = sqrt((radius * radius) - (distanceToAxis * distanceToAxis)) * (shape.x / radius);
    bottom = max(along - halfSection, groundRadius);
    top = along + halfSection;
    rim = 1.0;
  }
  return max(0.0, min(top, state.x) - bottom) * rim * state.y;
}

#endif
