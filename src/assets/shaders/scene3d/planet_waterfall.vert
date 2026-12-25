#version 460 core
#pragma shader_stage(vertex)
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
  float drawnColumn;
  float runSpeed;
  vec3 pointNormal;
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

#define PLANETS
#include "globaldescriptorset.glsl"
#undef PLANETS

layout(set = 1, binding = 0, std140) uniform uboViews {
  View views[256];
} uView;

#define PLANET_WATER
#include "planet_renderpass.glsl"
#include "octahedral.glsl"
#include "planet_water_interior.glsl"

float wfRandom(uint key){
  uint x = key * 747796405u + 2891336453u;
  x = ((x >> ((x >> 28u) + 4u)) ^ x) * 277803737u;
  return float((x >> 22u) ^ x) * (1.0 / 4294967296.0);
}

#if 0
// Ballistic fall with a radial height constraint so the end of the band
// meets the destination level even on a small planet.
vec3 wfPosition(vec3 up, vec3 outward, float lip, float speed, float time, float gravity){
  return normalize(up * lip + outward * (speed * time)) * (lip - 0.5 * gravity * time * time);
}
#endif
// The simulation transfers to the next column, not to an arbitrary point
// across the basin. Turn the stream over the edge and solve for the low
// trajectory that reaches that column at the measured downstream level.
// In a downward-positive frame, x = vx*t, h = vy*t + g*t*t/2. Solve the
// quadratic in t*t with |v| fixed, using the conjugate to avoid cancellation.
vec3 wfLaunch(float distanceToTarget, float height, float speed, float gravity){
  float gDistance = gravity * distanceToTarget;
  float speed2 = speed * speed;
  float radicand = speed2 * (speed2 + 2.0 * gravity * height) - gDistance * gDistance;
  float time = sqrt((2.0 * (height * height + distanceToTarget * distanceToTarget)) /
                    (speed2 + gravity * height + sqrt(max(0.0, radicand))));
  return vec3(distanceToTarget / time, max(0.0, height / time - 0.5 * gravity * time), time);
}

void main(){
  uint viewIndex = pushConstants.viewBaseIndex + uint(gl_ViewIndex);
  mat4 inverseView = uView.views[viewIndex].inverseViewMatrix;
  uint piece = uint(gl_InstanceIndex) >> 2u;
  uint layer = uint(gl_InstanceIndex) & 3u;
  uint quad = uint(gl_VertexIndex) / 6u;
  const vec2 corners[6] = vec2[6](vec2(0, 0), vec2(1, 0), vec2(0, 1), vec2(0, 1), vec2(1, 0), vec2(1, 1));
  vec2 corner = corners[uint(gl_VertexIndex) % 6u];
  vec2 place = corner * 2.0 - 1.0;
  WaterInteriorData data = wiRead(pushConstants.waterFalls);
  uint row = 520u + piece * 8u;
  float lip = uintBitsToFloat(data.w[row + 2u]);
  float speed = uintBitsToFloat(data.w[row + 3u]);
  float drop = uintBitsToFloat(data.w[row + 4u]);
  float flow = uintBitsToFloat(data.w[row + 5u]);
  //vec3 up = octPlanetUnsignedDecode(unpackUnorm2x16(data.w[row + 6u]));
  const vec2 steps[4] = vec2[4](vec2(0.5, 0), vec2(0, 0.5), vec2(-0.5, 0), vec2(0, -0.5));
  uint side = data.w[row + 1u] >> 16u;
  vec2 stepUV = steps[side & 3u];
  float resolution = float(wiRead(pushConstants.storeysInfo).w[1]);
  vec2 middle = unpackUnorm2x16(data.w[row + 6u]);
  if((side & 8u) != 0u){
    middle = vec2(1.0) - middle;
  }
  vec2 owner = mod(round(middle * resolution - stepUV), vec2(resolution));
#if 0
  vec3 source = octPlanetUnsignedDecode(owner / resolution);
  vec3 up = octPlanetUnsignedDecode(wrapOctahedralCoordinates((owner + stepUV) / resolution));
  vec2 dimensions = unpackHalf2x16(data.w[row + 7u]);
  float width = dimensions.x;
  vec3 right = normalize(cross(up, (abs(up.y) < 0.8) ? vec3(0, 1, 0) : vec3(1, 0, 0)));
  //vec3 outward = right * cos(dimensions.y) + cross(up, right) * sin(dimensions.y);
  vec3 tangent = (up * dot(source, up) - source) * (((side & 4u) != 0u) ? -1.0 : 1.0);
  vec3 outward = (dot(tangent, tangent) > 1e-16) ? normalize(tangent) : right;
  vec3 along = cross(up, outward);
  float strength = clamp(sqrt(flow / max(0.0001, width * 0.12)), 0.0, 1.0);
  float gravity = max(0.001, pushConstants.waterFallGravity);
  float duration = sqrt(2.0 * drop / gravity);
#endif
  bool reverse = (side & 4u) != 0u;
  ivec2 recipient = reverse ? ivec2(owner) :
    wrapOctahedralTexelCoordinates(ivec2(owner + 2.0 * stepUV), ivec2(resolution));
  vec3 target = octPlanetUnsignedDecode(vec2(recipient) / resolution);
  vec3 up = octPlanetUnsignedDecode(wrapOctahedralCoordinates((owner + stepUV) / resolution));
  vec2 dimensions = unpackHalf2x16(data.w[row + 7u]);
  float width = dimensions.x;
  vec3 right = normalize(cross(up, (abs(up.y) < 0.8) ? vec3(0, 1, 0) : vec3(1, 0, 0)));
  float cosine = clamp(dot(target, up), 0.5, 1.0);
  vec3 tangent = cross(up, cross(target, up));
  float sine = length(tangent);
  vec3 outward = (sine > 1e-8) ? tangent / sine : right;
  vec3 along = cross(up, outward);
  float strength = clamp(sqrt(flow / max(0.0001, width * 0.12)), 0.0, 1.0);
  float gravity = max(0.001, pushConstants.waterFallGravity);

  // The target centre on the tangent plane at the lip. Reserve the first
  // part of this half-cell for the curved transition from the upper pool.
  float reach = max(1e-5, lip * sine / cosine);
  float rise = dimensions.y;
  float bend = min(reach * 0.78, (drop + rise) * 0.3);
  float height = drop + rise - bend;
  float travel = min(0.52 * reach, speed * sqrt(2.0 * height / gravity));
  vec3 launch = wfLaunch(travel, height, speed, gravity);
  float duration = launch.z;
  float exitX = reach - travel;
  uint key = data.w[row + 6u] ^ (data.w[row + 1u] & 0xff000000u);
  float seedPhase = wfRandom(key);
  vec3 localPosition;
  outBlock.sphereNormal = up;
  outBlock.waterOverSurface = strength;
  outBlock.runSpeed = float(layer);
  outBlock.mapValue = 0.0;
  if(layer < 3u){
#if 0
    // Reserve the first quad for the inlet from the upper surface down
    // to the sill. The ballistic part still ends at the lower surface.
    //float fraction = (float(quad) + corner.y) / 16.0;
    float fraction = max(0.0, float(quad) + corner.y - 1.0) / 15.0;
    float time = fraction * duration;
    vec3 normal = normalize(up * speed + outward * (gravity * time));
    float departure = pushConstants.time - time;
    float phase = dot(up * lip, along) * 11.0 + float(layer);
    float wobble = 0.6 * sin(phase + departure * 5.0) + 0.36 * sin(phase * 2.1 - departure * 9.0);
    float spread = (float(layer) - 1.0) * (0.015 + 0.06 * strength) + wobble * (0.01 + 0.03 * strength);
    vec3 span = along * (place.x * width * 0.59);
    localPosition = wfPosition(up, outward, lip, speed, time, gravity) + span;
    localPosition += normal * spread * smoothstep(0.0, 0.5, fraction) * min(1.0, width * 5.0);
    localPosition += along * (wobble * 0.02 * fraction);
    //if(fraction == 0.0){
    //  localPosition -= outward * min(width * 0.4, 0.08);
    if(quad == 0u){
      float reach = min(width * 0.4, 0.08);
      localPosition += ((up * dimensions.y) - (outward * reach)) * (1.0 - corner.y);
      normal = normalize(up * reach + outward * dimensions.y);
    }
    outBlock.normal = up * lip + span;
    outBlock.mapValue = time;
    outBlock.drawnColumn = fraction;
    outBlock.pointNormal = normal;
#endif
    // Four curved rows share a tangent with the free jet. At the inlet
    // both the height and the travel direction match the upper surface.
    float rowIndex = float(quad) + corner.y;
    float fraction = max(0.0, rowIndex - 4.0) / 12.0;
    float inlet = max(0.0, 1.0 - rowIndex * 0.25);
    float time = fraction * duration;
    vec2 velocity = launch.xy + vec2(0.0, gravity * time);
    vec2 path = vec2(exitX + launch.x * time, bend + time * (launch.y + 0.5 * gravity * time));
    if(inlet > 0.0){
      float u = 1.0 - inlet;
      vec2 p0 = vec2(-0.74 * reach, -0.002);
      vec2 p1 = vec2( 0.11 * reach, -0.002);
      vec2 p3 = vec2(exitX, bend);
      vec2 p2 = p3 - (launch.xy / speed) * min(0.52 * bend, 0.32 * reach);
      vec2 a = mix(mix(p0, p1, u), mix(p1, p2, u), u);
      vec2 b = mix(mix(p1, p2, u), mix(p2, p3, u), u);
      path = mix(a, b, u);
      velocity = normalize(b - a) * speed;
      time = -inlet * (1.1 * reach + bend) / speed;
    }

    // Shared departure time in the vertex and fragment stages keeps the
    // streaks attached to the falling strands as the stream accelerates.
    float departure = pushConstants.time - time;
    float phase = seedPhase * 6.2831853 + float(layer) * 1.97;
    float wobble = 0.6 * sin(phase + departure * 8.0) + 0.36 * sin(phase * 2.1 - departure * 15.0);
    float breakup = smoothstep(0.0, 0.56, fraction);
    float core = 1.0 - abs(float(layer) - 1.0);
    float wander = breakup * (1.0 - smoothstep(0.82, 1.0, fraction));
    float spread = ((float(layer) - 1.0) * 0.19 + wobble * 0.12) * reach * wander;
    float radius = lip + rise - path.y;
    float halfWidth = width * (0.61 + breakup * (0.085 * wobble + 0.11 * (1.0 - core)));
    float across = place.x * halfWidth + wobble * width * 0.13 * wander;
    vec3 stream = up * lip + outward * (path.x + spread) + along * across;
    localPosition = normalize(stream) * radius;
    vec3 normal = normalize(up * velocity.x + outward * velocity.y);

    // Keep the optical thickness in metres for the shared water shader.
    // The fall uses the normal varying for its private strand coordinates.
    float thickness = flow / max(1e-6, width * length(velocity));
    outBlock.normal = vec3(place.x, fraction - inlet, seedPhase);
    outBlock.mapValue = time;
    outBlock.drawnColumn = min(thickness, reach * 1.7) * mix(0.18, 0.64, core);
    outBlock.pointNormal = normal;
  }else{
    // A group of impacts stays attached to its edge when other sheets vanish.
    uint seed = (data.w[row] ^ data.w[row + 1u] ^ data.w[row + 6u]) * 16u + quad;
#if 0
    vec3 impact = wfPosition(up, outward, lip, speed, duration, gravity);
    if(quad == 0u){
      float extent = max(width * 0.6, mix(0.05, 0.28, strength));
      vec3 plane = along * (place.x * extent) + outward * (place.y * extent * 0.8);
      localPosition = normalize(impact + plane) * (lip - drop + min(drop * 0.04, 0.006));
      outBlock.runSpeed = 4.0;
      outBlock.normal = vec3(place, 0.0);
      outBlock.drawnColumn = strength;
      outBlock.pointNormal = up;
    }else{
      bool mist = (quad & 3u) == 0u;
      float life = mix(mist ? 0.6 : 0.25, mist ? 1.1 : 0.55, wfRandom(seed + 1u));
      float clock = pushConstants.time / life + wfRandom(seed + 2u);
      float phase = fract(clock);
      seed = seed * 131u + uint(floor(clock));
      float velocity = gravity * duration;
      float age = phase * life;
      float angle = wfRandom(seed + 37u) * 6.2831853;
      vec3 lateral = outward * (cos(angle) + 0.3) + along * sin(angle);
      localPosition = impact + along * (width * (wfRandom(seed + 11u) - 0.5));
      float size;
      if(mist){
        localPosition += lateral * (age * 0.35) + up * (0.03 + age * mix(0.1, 0.06 * velocity, wfRandom(seed + 53u)));
        size = mix(0.06, 0.22, phase) * mix(0.6, 1.2, strength);
        outBlock.drawnColumn = 0.12 * sin(phase * 3.1415927) * strength;
      }else{
        float upwards = velocity * mix(0.12, 0.32, wfRandom(seed + 53u));
        localPosition += lateral * (age * velocity * mix(0.04, 0.16, wfRandom(seed + 67u)));
        localPosition += up * (upwards * age - 0.5 * gravity * age * age + 0.01);
        size = mix(0.006, 0.018, wfRandom(seed + 71u)) * (1.0 - phase * 0.5);
        outBlock.drawnColumn = 0.8 * strength;
      }
#endif
    vec3 impact = target * (lip - drop);
    float impactSpeed = length(launch.xy + vec2(0.0, gravity * duration));
    if(quad == 0u){
      // A broken elliptical foam patch, just above the receiving surface.
      float extent = width * mix(0.59, 0.92, strength);
      vec3 plane = along * (place.x * extent) + outward * (place.y * reach * 0.96);
      localPosition = normalize(impact + plane) * (lip - drop + min(drop * 0.04, 0.006));
      outBlock.runSpeed = 4.0;
      outBlock.normal = vec3(place, seedPhase);
      outBlock.drawnColumn = min(0.008, width * 0.12);
      outBlock.pointNormal = target;
    }else{
      bool mist = (quad & 3u) == 0u;
      float upwards = impactSpeed * mix(0.12, 0.32, wfRandom(seed + 53u));
      // End each droplet at its return to the water, not below the pool.
      float life = mist ? mix(0.48, 0.92, wfRandom(seed + 1u)) : (2.0 * upwards / gravity);
      float clock = pushConstants.time / max(0.001, life) + wfRandom(seed + 2u);
      float phase = fract(clock);
      seed = seed * 131u + uint(floor(clock));
      float age = phase * life;
      float angle = wfRandom(seed + 37u) * 6.2831853;
      vec3 lateral = outward * (0.58 * cos(angle) + 0.42) + along * sin(angle);
      localPosition = impact + along * (width * (wfRandom(seed + 11u) - 0.5));
      float size;
      if(mist){
        localPosition += lateral * (age * 0.24) + target * (0.015 + age * mix(0.1, 0.06 * impactSpeed, wfRandom(seed + 53u)));
        size = mix(0.04, 0.17, phase) * mix(0.6, 1.2, strength);
      }else{
        localPosition += lateral * (age * impactSpeed * mix(0.04, 0.13, wfRandom(seed + 67u)));
        localPosition += target * (upwards * age - 0.5 * gravity * age * age + 0.006);
        size = mix(0.004, 0.013, wfRandom(seed + 71u)) * (1.0 - phase * 0.5);
      }
      outBlock.mapValue = phase;
      outBlock.drawnColumn = mist ? 0.002 : size;
      if(wfRandom(seed + 23u) > (0.15 + 0.85 * strength)){
        size = 0.0;
      }
      mat3 camera = mat3(inverse(planetData.modelMatrix) * inverseView);
      localPosition += (camera[0] * place.x + camera[1] * place.y) * size;
      outBlock.normal = vec3(place, mist ? 1.0 : 0.0);
      outBlock.pointNormal = normalize(camera[2] + up * 0.7);
    }
  }
  vec3 position = (planetData.modelMatrix * vec4(localPosition, 1.0)).xyz;
  vec4 viewSpace = uView.views[viewIndex].viewMatrix * vec4(position, 1.0);
  outBlock.localPosition = localPosition;
  outBlock.position = position;
  outBlock.worldSpacePosition = position;
  outBlock.viewSpacePosition = viewSpace.xyz / viewSpace.w;
  outBlock.cameraRelativePosition = position - inverseView[3].xyz;
  outBlock.underWater = 0.0;
  outBlock.meshletID = 0x20000000u;
  gl_Position = uView.views[viewIndex].projectionMatrix * viewSpace;
}
