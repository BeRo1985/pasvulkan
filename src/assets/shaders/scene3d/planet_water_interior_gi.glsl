#ifndef PLANET_WATER_INTERIOR_GI_GLSL
#define PLANET_WATER_INTERIOR_GI_GLSL

// Keep the conventional vertex layout for both the planet GI passes and
// the triangle acceleration structure. Each group of six indices addresses
// exactly four consecutive vertices following the inactive sentinel.
void wiEmitGI(uint key, uint mode, uint present, WIPoint points[4]){
  WISurface vertices = WISurface(pushConstants.interiorInfo);
  WISurface indices = WISurface(pushConstants.indices);
  uint slot = atomicAdd(indices.w[13], 1u);
  if(slot >= pushConstants.capacity){
    atomicOr(indices.w[12], 1u);
    return;
  }
  vec2 origin = vec2(key % width, key / width);
  vec3 position[4];
  float radius[4];
  float mean = 0.0;
  for(uint i = 0u; i < 4u; i++){
    if((present & (1u << i)) != 0u){
      vec2 p = origin + vec2(i & 1u, i >> 1u);
#if 0
      if(points[i].index == wiNone){
        // A smooth diagonal can lie beyond the stored border.
        ivec2 texel = wrapOctahedralTexelCoordinates(ivec2(p), ivec2(width));
        float height;
        if((pushConstants.heightSource.x | pushConstants.heightSource.y) != 0u){
          uint index = uint(texel.y) * width + uint(texel.x);
          height = uintBitsToFloat(wiRead(pushConstants.heightSource).w[index]);
        }else{
          height = texelFetch(uTerrainMap, texel, 0).x;
        }
        radius[i] = mix(pushConstants.bottomRadius, pushConstants.topRadius, height) + points[i].depth;
      }else{
        radius[i] = pushConstants.bottomRadius + points[i].level / wiUnits;
      }
#endif
      radius[i] = wiSurfaceRadius(ivec2(p), points[i]);
      position[i] = octPlanetUnsignedDecode(p / float(width)) * radius[i];
      mean += radius[i];
    }
  }
  if((mode & 4u) != 0u){
    uint source = mode & 3u;
    //vec2 p = origin + vec2(source & 1u, source >> 1u);
    for(uint side = 1u; side <= 2u; side++){
      uint i = source ^ side;
      if((mode & (4096u * side)) != 0u){
        position[i] = (position[i] + position[source]) * 0.5;
      }else{
        //vec2 q = origin + vec2(i & 1u, i >> 1u);
        //position[i] = octPlanetUnsignedDecode((p + q) * (0.5 / float(width))) * radius[source];
        position[i] = octPlanetUnsignedDecode((origin + wiBankPoint(mode, source, side)) / float(width)) * radius[source];
      }
    }
    //position[source ^ 3u] = octPlanetUnsignedDecode((origin + 0.5) / float(width)) * (mean / float(bitCount(present)));
    float weight = 1.0 / float(bitCount(present));
    //position[source ^ 3u] = octPlanetUnsignedDecode((origin + 0.5) / float(width)) * (mean * weight);
    //position[source ^ 3u] = octPlanetUnsignedDecode((origin + wiShoreCenter(present)) / float(width)) * (mean * weight);
    position[source ^ 3u] = octPlanetUnsignedDecode((origin + wiShoreCenter(mode, present)) / float(width)) * (mean * weight);
  }

  vec3 normal = cross(position[3] - position[0], position[2] - position[1]);
  if(dot(normal, position[0]) < 0.0){
    normal = -normal;
  }
  normal = normalize((dot(normal, normal) > 1e-20) ? normal : position[0]);
  uint encodedNormal = packSnorm2x16(octSignedEncode(normal));
  uint base = 1u + 4u * slot;
  for(uint i = 0u; i < 4u; i++){
    uint v = 4u * (base + i);
    vertices.w[v] = floatBitsToUint(position[i].x);
    vertices.w[v + 1u] = floatBitsToUint(position[i].y);
    vertices.w[v + 2u] = floatBitsToUint(position[i].z);
    vertices.w[v + 3u] = encodedNormal;
  }
  uint first = 16u + slot * 6u;
  indices.w[first] = base;
  indices.w[first + 1u] = base + 1u;
  indices.w[first + 2u] = base + 2u;
  indices.w[first + 3u] = base + 1u;
  indices.w[first + 4u] = base + 3u;
  indices.w[first + 5u] = base + 2u;
  atomicAdd(indices.w[0], 6u);
  atomicAdd(indices.w[8], 2u);
}

#endif
