#ifndef PLANET_WATERFALL_GLSL
#define PLANET_WATERFALL_GLSL

// The sheet and spray use the lighting and refraction of the water surface.
// Their opacity and impact foam replace the ordinary depth gate.
float waterFallAlpha = 0.0;
float waterFallFoam = 0.0;
float waterFallImpact = 0.0;

float waterFallHash(ivec3 p){
  uint x = (uint(p.x) * 73856093u) ^ (uint(p.y) * 19349663u) ^ (uint(p.z) * 83492791u);
  x = x * 747796405u + 2891336453u;
  x = ((x >> ((x >> 28u) + 4u)) ^ x) * 277803737u;
  return float((x >> 22u) ^ x) * (1.0 / 4294967296.0);
}

float waterFallNoise(vec3 p){
  ivec3 i = ivec3(floor(p));
  vec3 f = fract(p);
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(mix(waterFallHash(i), waterFallHash(i + ivec3(1, 0, 0)), f.x),
                 mix(waterFallHash(i + ivec3(0, 1, 0)), waterFallHash(i + ivec3(1, 1, 0)), f.x), f.y),
             mix(mix(waterFallHash(i + ivec3(0, 0, 1)), waterFallHash(i + ivec3(1, 0, 1)), f.x),
                 mix(waterFallHash(i + ivec3(0, 1, 1)), waterFallHash(i + ivec3(1, 1, 1)), f.x), f.y), f.z);
}

float waterFallPattern(vec3 p){
  return 0.55 * waterFallNoise(p) + 0.30 * waterFallNoise(p * vec3(2.3, 1.7, 1.0) + 17.1)
                                 + 0.15 * waterFallNoise(p * vec3(5.1, 2.9, 1.0) + 43.7);
}

void prepareWaterFall(float opaqueDepth, float surfaceDepth){
  vec3 up = normalize(inBlock.sphereNormal);
  vec3 normal = normalize(inBlock.pointNormal);
  float strength = inBlock.waterOverSurface;
#if 0
  if(inBlock.runSpeed > 3.5){
    float radius = length(inBlock.normal.xy);
    waterFallImpact = 1.0 - smoothstep(0.35, 1.0, radius);
    waterFallAlpha = strength * waterFallImpact;
    waterFallFoam = 0.6;
  }else if(inBlock.runSpeed > 2.5){
    float r = length(inBlock.normal.xy);
    bool mist = inBlock.normal.z > 0.5;
    waterFallAlpha = inBlock.drawnColumn * (mist ? pow(clamp(1.0 - r, 0.0, 1.0), 1.5) : 1.0 - smoothstep(0.5, 1.0, r));
    waterFallFoam = mist ? 0.8 : 0.4;
  }else{
    // Time of departure instead of time of arrival stretches the streaks as
    // gravity accelerates the water. Use a fixed anchor at the lip.
    float fallTime = inBlock.mapValue;
    float fraction = inBlock.drawnColumn;
    vec3 p = vec3(dot(inBlock.normal, vec3(1.0, 0.61, 0.37)) * 9.0,
                  (pushConstants.time - fallTime) * 4.5,
                  inBlock.runSpeed * 13.0 + dot(inBlock.normal, vec3(-0.37, 1.0, 0.61)) * 9.0);
    float value = waterFallPattern(p);
    vec2 slope = vec2(waterFallPattern(p + vec3(0.12, 0, 0)), waterFallPattern(p + vec3(0, 0.12, 0))) - value;
    vec3 along = cross(up, normal);
    along *= inversesqrt(max(dot(along, along), 1e-10));
    normal = normalize(normal + along * (slope.x * 3.0) + up * (slope.y * 1.5));
    float threshold = mix(-0.2, mix(mix(0.40, 0.60, fraction), mix(0.02, 0.36, fraction), strength), smoothstep(0.05, 0.2, fraction));
    float core = 1.0 - abs(inBlock.runSpeed - 1.0);
    waterFallAlpha = smoothstep(threshold - 0.05, threshold + 0.13, value - (1.0 - core) * 0.12);
    waterFallAlpha *= mix(0.2, 0.6, core) * mix(0.6, 1.0, strength) * smoothstep(0.0, 0.04, strength);
    waterFallImpact = smoothstep(0.85, 1.0, fraction);
    waterFallFoam = clamp(smoothstep(0.55, 0.8, value) * mix(0.1, 0.5, smoothstep(0.0, 0.5, fallTime)) + waterFallImpact * 0.3, 0.0, 1.0);
  }
#endif
  if(inBlock.runSpeed > 3.5){
    // Broken rings travel away from the contact point on the lower pool.
    vec2 uv = inBlock.normal.xy;
    float noise = waterFallNoise(vec3(uv * 3.5, inBlock.normal.z * 13.0 + pushConstants.time * 2.8));
    float radius = length(uv) * (0.90 + noise * 0.26);
    float wave = 0.5 + 0.5 * cos(radius * 15.0 - pushConstants.time * 11.0 + noise * 1.8);
    float ring = smoothstep(0.42, 0.94, wave) * smoothstep(0.12, 0.56, radius);
    waterFallImpact = 1.0 - smoothstep(0.54, 1.0, radius);
    waterFallAlpha = strength * waterFallImpact * (0.88 - smoothstep(0.23, 0.66, radius) * (0.59 - 0.53 * ring));
    waterFallFoam = min(1.0, 0.56 + 0.4 * noise + 0.28 * ring);
  }else if(inBlock.runSpeed > 2.5){
    float r = length(inBlock.normal.xy);
    float age = clamp(inBlock.mapValue, 0.0, 1.0);
    bool mist = inBlock.normal.z > 0.5;
    float envelope = smoothstep(0.0, 0.12, age) * (1.0 - smoothstep(0.72, 1.0, age));
    waterFallAlpha = strength * (mist ? 0.22 * sin(age * 3.14159265) * pow(max(0.0, 1.0 - r), 1.5)
                                      : 0.83 * envelope * (1.0 - smoothstep(0.48, 1.0, r)));
    waterFallFoam = mist ? 0.85 : 0.94;
  }else{
    // The departure time advects the pattern along the whole arc. The
    // transverse coordinate spans this edge even at the octahedral seams.
    float across = inBlock.normal.x;
    float fraction = max(0.0, inBlock.normal.y);
    float inlet = max(0.0, -inBlock.normal.y);
    float seed = inBlock.normal.z;
    float core = clamp(1.0 - abs(inBlock.runSpeed - 1.0), 0.0, 1.0);
    vec3 p = vec3(across * 3.25 + seed * 3.4, (pushConstants.time - inBlock.mapValue) * 6.5 + seed,
                  inBlock.runSpeed * 13.0 + seed * 31.0);
    float value = waterFallPattern(p);
    vec2 slope = vec2(waterFallPattern(p + vec3(0.12, 0, 0)), waterFallPattern(p + vec3(0, 0.12, 0))) - value;
    vec3 along = cross(up, normal);
    along *= inversesqrt(max(dot(along, along), 1e-10));
    normal = normalize(normal + along * (slope.x * 3.0) + up * (slope.y * 1.5));

    // Only the core joins the pool. Let air into the accelerating sheet
    // and break its edges up before the jet entrains foam at the bottom.
    float breakup = smoothstep(0.0, 0.64, fraction);
    float veil = mix(smoothstep(0.0, 0.22, fraction), 1.0, core);
    float edge = 1.0 - smoothstep(mix(0.56, 0.78, core) + 0.22 * (value - 0.5), 1.0, abs(across));
    float threshold = mix(0.14, 0.34, breakup) + 0.13 * (1.0 - core) + 0.18 * (1.0 - strength);
    float strands = smoothstep(threshold - 0.1, threshold + 0.16, value);
    float streak = smoothstep(0.40, 0.76, value);
    waterFallAlpha = edge * veil * strands * (1.0 - smoothstep(0.50, 1.0, inlet));
    waterFallAlpha *= mix(0.21, 0.56, core) * mix(0.48, 1.0, strength) * smoothstep(0.0, 0.04, strength);
    waterFallImpact = smoothstep(0.85, 1.0, fraction);
    waterFallFoam = min(1.0, streak * mix(0.36, 0.79, breakup) + 0.16 * (1.0 - core) + waterFallImpact * 0.46);
  }
  waterFallAlpha *= clamp((opaqueDepth - surfaceDepth) * 25.0, 0.0, 1.0);
  if(waterFallAlpha < 0.01){
    discard;
  }
  if(dot((planetModelMatrix * vec4(normal, 0.0)).xyz, viewDirection) < 0.0){
    normal = -normal;
  }
  workNormal = normalize((planetModelMatrix * vec4(normal + up * 0.3, 0.0)).xyz);
  workGeometricNormal = workNormal;
}

vec4 shadeWaterFall(vec3 shade, vec3 waterColor, vec3 light){
#if 0
  vec3 tint = waterColor / max(max(waterColor.x, max(waterColor.y, waterColor.z)), 1e-3);
  vec3 body = mix(shade, tint * light * 0.3, mix(0.4, 0.2, inBlock.waterOverSurface));
  vec3 color = mix(body, mix(tint, vec3(1.0), 0.5) * light * 0.5, waterFallFoam * 0.5);
  if(waterFallImpact > 0.0){
    color = mix(color, applyShoreFoam(color, inBlock.localPosition, 0.0), waterFallImpact);
  }
#endif
  // A thin sheet still transmits the scene where the refraction ray misses.
  // Use the luminance of the lit background to estimate diffuse light for
  // aerated strands in enclosed spaces. A dark scene stays dark.
  vec3 tint = waterColor / max(max(waterColor.x, max(waterColor.y, waterColor.z)), 1e-3);
  vec3 behind = max(shade, vec3(0.0));
  if(!noOpaqueBehindWater){
    behind = max(vec3(0.0), texelFetch(uPassTextures[1], ivec3(gl_FragCoord.xy, gl_ViewIndex), 0).xyz);
  }
  float luminance = dot(behind, vec3(0.2126, 0.7152, 0.0722));
  vec3 foamLight = max(light, vec3(luminance * 3.0));
  vec3 body = mix(behind * mix(vec3(1.0), tint, 0.28), shade, 0.47);
  vec3 color = mix(body, mix(tint, vec3(1.0), 0.80) * foamLight * 0.85, waterFallFoam);
  if(waterFallImpact > 0.0){
    color = mix(color, applyShoreFoam(color, inBlock.localPosition, 0.0), waterFallImpact * 0.55);
  }
  return vec4(color, waterFallAlpha);
}
#endif
