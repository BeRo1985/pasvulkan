(******************************************************************************
 *                                 PasVulkan                                  *
 ******************************************************************************
 *                       Version see PasVulkan.Framework.pas                  *
 ******************************************************************************
 *                                zlib license                                *
 *============================================================================*
 *                                                                            *
 * Copyright (C) 2016-2024, Benjamin Rosseaux (benjamin@rosseaux.de)          *
 *                                                                            *
 * This software is provided 'as-is', without any express or implied          *
 * warranty. In no event will the authors be held liable for any damages      *
 * arising from the use of this software.                                     *
 *                                                                            *
 * Permission is granted to anyone to use this software for any purpose,      *
 * including commercial applications, and to alter it and redistribute it     *
 * freely, subject to the following restrictions:                             *
 *                                                                            *
 * 1. The origin of this software must not be misrepresented; you must not    *
 *    claim that you wrote the original software. If you use this software    *
 *    in a product, an acknowledgement in the product documentation would be  *
 *    appreciated but is not required.                                        *
 * 2. Altered source versions must be plainly marked as such, and must not be *
 *    misrepresented as being the original software.                          *
 * 3. This notice may not be removed or altered from any source distribution. *
 *                                                                            *
 ******************************************************************************
 *                  General guidelines for code contributors                  *
 *============================================================================*
 *                                                                            *
 * 1. Make sure you are legally allowed to make a contribution under the zlib *
 *    license.                                                                *
 * 2. The zlib license header goes at the top of each source file, with       *
 *    appropriate copyright notice.                                           *
 * 3. This PasVulkan wrapper may be used only with the PasVulkan-own Vulkan   *
 *    Pascal header.                                                          *
 * 4. After a pull request, check the status of your pull request on          *
      http://github.com/BeRo1985/pasvulkan                                    *
 * 5. Write code which's compatible with Delphi >= 2009 and FreePascal >=     *
 *    3.1.1                                                                   *
 * 6. Don't use Delphi-only, FreePascal-only or Lazarus-only libraries/units, *
 *    but if needed, make it out-ifdef-able.                                  *
 * 7. No use of third-party libraries/units as possible, but if needed, make  *
 *    it out-ifdef-able.                                                      *
 * 8. Try to use const when possible.                                         *
 * 9. Make sure to comment out writeln, used while debugging.                 *
 * 10. Make sure the code compiles on 32-bit and 64-bit platforms (x86-32,    *
 *     x86-64, ARM, ARM64, etc.).                                             *
 * 11. Make sure the code runs on all platforms with Vulkan support           *
 *                                                                            *
 ******************************************************************************)
unit PasVulkan.Scene3D.Renderer.Globals;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}
{$m+}

interface

uses SysUtils,
     Classes,
     Math,
     Vulkan,
     PasJSON,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Framework,
     PasVulkan.Application,
     PasVulkan.VirtualReality,
     PasVulkan.VirtualFileSystem;

type TpvScene3DRendererAntialiasingMode=
      (
       Auto=0,
       None,
       DSAA,
       FXAA,
       SMAA,
       SMAAT2x,
       MSAA,
       MSAASMAA,
       TAA
      );

     PpvScene3DRendererAntialiasingMode=^TpvScene3DRendererAntialiasingMode;

     TpvScene3DRendererShadowMode=
      (
       Auto=0,
       None=1,
       PCF=2,
       DPCF=3,
       PCSS=4,
       MSM=5
      );

     PpvScene3DRendererShadowMode=^TpvScene3DRendererShadowMode;

     // How the water layer, which is composited separately and which the atmosphere pass over the scene
     // therefore never reaches, gets its aerial perspective. Off leaves it as it was before this existed,
     // with unhazed water standing next to fully hazed terrain. CameraVolume takes the precomputed volume,
     // which is nearly free but coarser than what the terrain next to it gets. Full runs the same ray
     // marching as the terrain, which is the only one that matches it exactly, and the most expensive by far.
     TpvScene3DRendererWaterAerialPerspectiveMode=
      (
       Off=0,
       CameraVolume=1,
       Full=2
      );

     PpvScene3DRendererWaterAerialPerspectiveMode=^TpvScene3DRendererWaterAerialPerspectiveMode;

     TpvScene3DRendererTransparencyMode=
      (
       Auto=0,
       Direct,
       SPINLOCKOIT,
       INTERLOCKOIT,
       LOOPOIT,
       WBOIT,
       MBOIT,
       SPINLOCKDFAOIT,
       INTERLOCKDFAOIT
      );

     PpvScene3DRendererTransparencyMode=^TpvScene3DRendererTransparencyMode;

     TpvScene3DRendererDepthOfFieldMode=
      (
       Auto=0,
       None,
       HalfResSeparateNearFar,
       HalfResBruteforce,
       FullResHexagon,
       FullResBruteforce
      );

     PpvScene3DRendererDepthOfFieldMode=^TpvScene3DRendererDepthOfFieldMode;

     TpvScene3DRendererLensMode=
      (
       Auto=0,
       None,
       DownUpsample
      );

     PpvScene3DRendererLensMode=^TpvScene3DRendererLensMode;

     TpvScene3DRendererResamplingMode=
      (
       Lanczos,
       EASU
      );

     PpvScene3DRendererResamplingMode=^TpvScene3DRendererResamplingMode;

     { TpvScene3DRendererResamplingModeHelper }

     TpvScene3DRendererResamplingModeHelper=record helper for TpvScene3DRendererResamplingMode
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     TpvScene3DRendererAIUpscaleMode=
      (
       None,
       Factor2X,
       Factor4X
      );

     PpvScene3DRendererAIUpscaleMode=^TpvScene3DRendererAIUpscaleMode;

     TpvScene3DRendererAIUpscaleQuality=
      (
       Low,
       Mid,
       High
      );

     PpvScene3DRendererAIUpscaleQuality=^TpvScene3DRendererAIUpscaleQuality;

     { TpvScene3DRendererAIUpscaleModeHelper }

     TpvScene3DRendererAIUpscaleModeHelper=record helper for TpvScene3DRendererAIUpscaleMode
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     { TpvScene3DRendererAIUpscaleQualityHelper }

     TpvScene3DRendererAIUpscaleQualityHelper=record helper for TpvScene3DRendererAIUpscaleQuality
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     // Temporal reconstruction through a vendor technique, which replaces the antialiasing and the resampling
     // of the frame graph at once: it takes the jittered picture at render resolution together with depth and
     // motion vectors, and puts out the picture at output resolution. None leaves the frame graph exactly as it
     // is without this setting. What is asked for and what a device actually gets can differ, see
     // TpvScene3DRenderer.ActiveTemporalUpscaler.
     //
     // TAA is no vendor technique but the renderer's own temporal antialiasing at render resolution with EASU
     // for the way up to the output size, as the antialiasing and resampling settings would give them: chosen
     // here, it sets both itself, and the quality preset decides the render size as for the others. Since
     // nothing of a vendor runs for it, ActiveTemporalUpscaler stays None with it, see
     // TpvScene3DRenderer.ActiveTemporalUpscalingByTAA.
     TpvScene3DRendererTemporalUpscaler=
      (
       None,
       TAA,
       FSR,
       DLSS,
       DLSSRayReconstruction,
       XeSS
      );

     PpvScene3DRendererTemporalUpscaler=^TpvScene3DRendererTemporalUpscaler;

     { TpvScene3DRendererTemporalUpscalerHelper }

     TpvScene3DRendererTemporalUpscalerHelper=record helper for TpvScene3DRendererTemporalUpscaler
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     // How much smaller than the output the picture is rendered with a temporal upscaler, per axis. NativeAA
     // renders at output resolution and uses the upscaler for its antialiasing alone, the way DLAA does; Custom
     // keeps the size factor the renderer instance was given.
     TpvScene3DRendererTemporalUpscalerQuality=
      (
       NativeAA,
       Quality,
       Balanced,
       Performance,
       UltraPerformance,
       Custom
      );

     PpvScene3DRendererTemporalUpscalerQuality=^TpvScene3DRendererTemporalUpscalerQuality;

     { TpvScene3DRendererTemporalUpscalerQualityHelper }

     TpvScene3DRendererTemporalUpscalerQualityHelper=record helper for TpvScene3DRendererTemporalUpscalerQuality
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
      // The render size per axis as a fraction of the output size, that is the inverse of the upscaling ratio.
      // Zero for Custom, which has no fraction of its own.
      function SizeFactor:TpvDouble;
     end;

     // Frames generated between the rendered ones and presented in between them. Independent of the temporal
     // upscaler: it works on top of any of them and on top of none at all, at native resolution as much as with
     // multisampling. What is asked for and what a device actually gets can differ, see
     // TpvScene3DRenderer.ActiveFrameGeneration. Blend is a plain cross-fade of the two rendered frames
     // around the generated one, for testing the presentation of generated frames on its own.
     TpvScene3DRendererFrameGeneration=
      (
       None,
       FSR,
       DLSS,
       Blend
      );

     PpvScene3DRendererFrameGeneration=^TpvScene3DRendererFrameGeneration;

     { TpvScene3DRendererFrameGenerationHelper }

     TpvScene3DRendererFrameGenerationHelper=record helper for TpvScene3DRendererFrameGeneration
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     TpvScene3DRendererGlobalIlluminationMode=
      (
       Auto=0,
       
       // No global illumination. Here in this case, it is just EnvironmentMap but with a empty black environment map, for to minimize the count
       // of the shader variants, and a cubemap lookup costs almost nothing these days.
       //None,
       
       // The simplest and fastest way to add global illumination to a scene is to use a static IBL environment map, for example from the sky. 
       EnvironmentMap,

       // A camera reflection probe is a cubemap that is updated every frame to reflect the scene around it. Nintendo seems to use this technique in some 
       // of their Nintendo Switch games. It may seem like the wrong approach at first glance, but apparently it still seems to work well, at least when 
       // used well in a targeted way.
       CameraReflectionProbe,

       // The idea of "Radiance hints" is based on reflective shadow maps (RSMs), where but instead of depth, the albedo color is stored in the RSMs. And
       // with cascaded radiance hints, the scene is split into multiple cascades, where each cascade has its own voxel-grid-like state. This technique is
       // very similar to cascaded shadow maps (CSMs), only that it is used for global illumination instead of shadows.
       CascadedRadianceHints,

       // At Voxel cone tracing, the scene is voxelized and then cone traced in an approximated way with help of mipmaps of the 3D voxel texture. This is 
       // a rather good technique, but it has some drawbacks, for example light leaking artifacts at thin walls. And with cascaded voxel cone tracing, the
       // scene is split into multiple cascades, where each cascade has its own voxel grid map. This technique is very similar to cascaded shadow maps (CSMs),
       // only that it is used for global illumination instead of shadows.
       CascadedVoxelConeTracing,

       // Dynamic Unified Global Illumination (DUGI — extends Majercik et al. 2019's DDGI). A cascaded grid of light probes that are updated each frame by tracing rays
       // against the hardware ray tracing acceleration structure (TLAS). Each probe stores irradiance (either as spherical harmonics or as an octahedral
       // atlas, switchable via a shader define) plus an octahedral mean/mean-squared distance term for the Chebyshev visibility test, which is what
       // prevents the light leaking that cascaded radiance hints suffer from. The probe grid placement reuses the cascaded radiance hints snapping
       // infrastructure. Requires hardware ray tracing support (RaytracingActive).
       DynamicUnifiedGlobalIllumination

{
       // Possible further options on my todo list for the future:

       // And finally, the most accurate and most expensive way to add global illumination to a scene is to use hardware ray tracing for 1SPP path tracing
       // together with temporal denoising. This technique is extremely accurate, but also extremely expensive. But it is also the only way to get the most 
       // accurate global illumination. But sadly it needs hardware support for ray tracing, and this is currently only available on Nvidia RTX graphics cards,
       // newer AMD GPUs and Intel graphics cards. But maybe in the future, ray tracing will be more common and available on all graphics cards, and then it
       // will be the best way to add global illumination to a scene. But until then, it is only a nice to have feature for the future.
       PathTracingWithTemporalDenoising
      
       // I'll avoid Light Propagation Volumes (LPVs) because I do think that it is no more worth to implement it, because it is no real alternative to
       // radiance hints in my own opinion, when radiance hints is really good implemented once. And I'll also avoid Screen Space Global Illumination 
       // (SSGI) because it misses out-of-screen information.

      }
      );

     PpvScene3DRendererGlobalIlluminatonMode=^TpvScene3DRendererGlobalIlluminationMode;

     TpvScene3DRendererToneMappingMode=
      (
       Auto=0,
       Linear=1,
       Reinhard=2,
       Hejl=3,
       Hejl2015=4,
       ACESFilm=5,
       ACESFilm2=6,
       Uncharted2=7,
       Uchimura=8,
       Lottes=9,
       AMD=10,
       AGXRec709=11,
       AGXRec709Golden=12,
       AGXRec709Punchy=13,
       AGXRec2020=14,
       AGXRec2020Golden=15,
       AGXRec2020Punchy=16,
       KhronosPBRNeutral=17
      );
     PpvScene3DRendererToneMappingMode=^TpvScene3DRendererToneMappingMode;

     { TpvScene3DRendererHDRDisplayMapping }

     TpvScene3DRendererHDRDisplayMapping=
      (
       Faithful=1, // native per-operator faithful HDR (white-point / ODT retarget)
       BT2390=2    // operator look + BT.2390-style display mapping
      );
     PpvScene3DRendererHDRDisplayMapping=^TpvScene3DRendererHDRDisplayMapping;

     { TpvScene3DRendererHDRDisplayMappingHelper }

     TpvScene3DRendererHDRDisplayMappingHelper=record helper for TpvScene3DRendererHDRDisplayMapping
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     { TpvScene3DRendererToneMappingModeHelper }

     TpvScene3DRendererToneMappingModeHelper=record helper for TpvScene3DRendererToneMappingMode
      function ToString:TpvUTF8String;
      procedure FromString(const aValue:TpvUTF8String);
     end;

     TpvScene3DRendererCullRenderPass=
      (
       None=0,
       FinalView=1,
       CascadedShadowMap=2,
       Voxelization=3,
       ReflectionProbe=4,
       TopDownSkyOcclusionMap=5,
       ReflectiveShadowMap=6,
       First=1,
       Last=6
      );
     PpvScene3DRendererCullRenderPass=^TpvScene3DRendererCullRenderPass;

     TpvScene3DRendererCullRenderPasses=set of TpvScene3DRendererCullRenderPass;

     TpvScene3DRendererRenderPass=
      (
       None=0,
       View=1,
       CascadedShadowMap=2,
       ReflectionProbe=3,
       TopDownSkyOcclusionMap=4,
       ReflectiveShadowMap=5,
       Voxelization=6
      );
     PpvScene3DRendererRenderPass=^TpvScene3DRendererRenderPass;

     TpvScene3DRendererRenderPasses=set of TpvScene3DRendererRenderPass;

const TpvScene3DRendererRenderPassFirst=TpvScene3DRendererRenderPass.View;

      TpvScene3DRendererRenderPassLast=TpvScene3DRendererRenderPass.Voxelization;

      TpvScene3DRendererAllRenderPasses:TpvScene3DRendererRenderPasses=
       [
        TpvScene3DRendererRenderPass.View,
        TpvScene3DRendererRenderPass.CascadedShadowMap,
        TpvScene3DRendererRenderPass.ReflectionProbe,
        TpvScene3DRendererRenderPass.TopDownSkyOcclusionMap,
        TpvScene3DRendererRenderPass.ReflectiveShadowMap,
        TpvScene3DRendererRenderPass.Voxelization
       ];

function pvScene3DRendererRenderPassesToMask(const aPasses:TpvScene3DRendererRenderPasses):TpvUInt32;

var pvScene3DShaderVirtualFileSystem:TpvVirtualFileSystem=nil;

    // The shader package file the environment variable PASVULKAN_SCENE3D_SHADER_PACKAGE names, empty where it is not
    // set (see LogScene3DShaderPackage)
    pvScene3DShaderPackageRequested:string='';

// Tells the log which shader package is used (the file and the hash of its bytes, or the embedded one), and an error
// where PASVULKAN_SCENE3D_SHADER_PACKAGE names a file that was not read when the package was loaded (the embedded
// package is used then)
procedure LogScene3DShaderPackage;

// Where pvScene3DShaderVirtualFileSystem read the shader package from: the file (marked where
// PASVULKAN_SCENE3D_SHADER_PACKAGE named it) or "built-in", with the file asked for and not read named
function pvScene3DShaderPackageSource:string;

// Whether PASVULKAN_SCENE3D_SHADER_PACKAGE names a file that was not read (the built-in package is used then)
function pvScene3DShaderPackageRequestFailed:boolean;

// A shader file system of only the shader package built into the binary (pvScene3DShaderVirtualFileSystem reads the
// package from its file in the source tree instead where that exists), to compare against; the caller frees it
function pvCreateBuiltInScene3DShaderVirtualFileSystem:TpvVirtualFileSystem;

implementation

uses PasVulkan.Scene3D.Assets;

{ TpvScene3DRendererToneMappingModeHelper }

function TpvScene3DRendererToneMappingModeHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererToneMappingMode.Auto:begin
   result:='auto';
  end;
  TpvScene3DRendererToneMappingMode.Linear:begin
   result:='linear';
  end;
  TpvScene3DRendererToneMappingMode.Reinhard:begin
   result:='reinhard';
  end;
  TpvScene3DRendererToneMappingMode.Hejl:begin
   result:='hejl';
  end;
  TpvScene3DRendererToneMappingMode.Hejl2015:begin
   result:='hejl2015';
  end;
  TpvScene3DRendererToneMappingMode.ACESFilm:begin
   result:='acesfilm';
  end;
  TpvScene3DRendererToneMappingMode.ACESFilm2:begin
   result:='acesfilm2';
  end;
  TpvScene3DRendererToneMappingMode.Uncharted2:begin
   result:='uncharted2';
  end;
  TpvScene3DRendererToneMappingMode.Uchimura:begin
   result:='uchimura';
  end;
  TpvScene3DRendererToneMappingMode.Lottes:begin
   result:='lottes';
  end;
  TpvScene3DRendererToneMappingMode.AMD:begin
   result:='amd';
  end;
  TpvScene3DRendererToneMappingMode.AGXRec709:begin
   result:='agxrec709';
  end;
  TpvScene3DRendererToneMappingMode.AGXRec709Golden:begin
   result:='agxrec709golden';
  end;
  TpvScene3DRendererToneMappingMode.AGXRec709Punchy:begin
   result:='agxrec709punchy';
  end;
  TpvScene3DRendererToneMappingMode.AGXRec2020:begin
   result:='agxrec2020';
  end;
  TpvScene3DRendererToneMappingMode.AGXRec2020Golden:begin
   result:='agxrec2020golden';
  end;
  TpvScene3DRendererToneMappingMode.AGXRec2020Punchy:begin
   result:='agxrec2020punchy';
  end;
  TpvScene3DRendererToneMappingMode.KhronosPBRNeutral:begin
   result:='khronospbrneutral';
  end;
  else begin
   result:='auto';
  end;
 end;
end;

procedure TpvScene3DRendererToneMappingModeHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if Value='auto' then begin
  self:=TpvScene3DRendererToneMappingMode.Auto;
 end else if Value='linear' then begin
  self:=TpvScene3DRendererToneMappingMode.Linear;
 end else if Value='reinhard' then begin
  self:=TpvScene3DRendererToneMappingMode.Reinhard;
 end else if Value='hejl' then begin
  self:=TpvScene3DRendererToneMappingMode.Hejl;
 end else if Value='hejl2015' then begin
  self:=TpvScene3DRendererToneMappingMode.Hejl2015;
 end else if Value='acesfilm' then begin
  self:=TpvScene3DRendererToneMappingMode.ACESFilm;
 end else if Value='acesfilm2' then begin
  self:=TpvScene3DRendererToneMappingMode.ACESFilm2;
 end else if Value='uncharted2' then begin
  self:=TpvScene3DRendererToneMappingMode.Uncharted2;
 end else if Value='uchimura' then begin
  self:=TpvScene3DRendererToneMappingMode.Uchimura;
 end else if Value='lottes' then begin
  self:=TpvScene3DRendererToneMappingMode.Lottes;
 end else if Value='amd' then begin
  self:=TpvScene3DRendererToneMappingMode.AMD;
 end else if Value='agxrec709' then begin
  self:=TpvScene3DRendererToneMappingMode.AGXRec709;
 end else if Value='agxrec709golden' then begin
  self:=TpvScene3DRendererToneMappingMode.AGXRec709Golden;
 end else if Value='agxrec709punchy' then begin
  self:=TpvScene3DRendererToneMappingMode.AGXRec709Punchy;
 end else if Value='agxrec2020' then begin
  self:=TpvScene3DRendererToneMappingMode.AGXRec2020;
 end else if Value='agxrec2020golden' then begin
  self:=TpvScene3DRendererToneMappingMode.AGXRec2020Golden;
 end else if Value='agxrec2020punchy' then begin
  self:=TpvScene3DRendererToneMappingMode.AGXRec2020Punchy;
 end else if Value='khronospbrneutral' then begin
  self:=TpvScene3DRendererToneMappingMode.KhronosPBRNeutral;
 end else begin
  self:=TpvScene3DRendererToneMappingMode.Auto;
 end;
end;

{ TpvScene3DRendererHDRDisplayMappingHelper }

function TpvScene3DRendererHDRDisplayMappingHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererHDRDisplayMapping.BT2390:begin
   result:='bt2390';
  end;
  else begin
   result:='faithful';
  end;
 end;
end;

procedure TpvScene3DRendererHDRDisplayMappingHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if Value='bt2390' then begin
  self:=TpvScene3DRendererHDRDisplayMapping.BT2390;
 end else begin
  self:=TpvScene3DRendererHDRDisplayMapping.Faithful;
 end;
end;

{ TpvScene3DRendererResamplingModeHelper }

function TpvScene3DRendererResamplingModeHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererResamplingMode.Lanczos:begin
   result:='lanczos';
  end;
  TpvScene3DRendererResamplingMode.EASU:begin
   result:='easu';
  end;
  else begin
   result:='lanczos';
  end;
 end;
end;

procedure TpvScene3DRendererResamplingModeHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if (Value='lanczos') or (Value='default') then begin
  self:=TpvScene3DRendererResamplingMode.Lanczos;
 end else if (Value='easu') or (Value='fsr1') or (Value='fsr') then begin
  self:=TpvScene3DRendererResamplingMode.EASU;
 end else begin
  self:=TpvScene3DRendererResamplingMode.Lanczos;
 end;
end;

{ TpvScene3DRendererAIUpscaleModeHelper }

function TpvScene3DRendererAIUpscaleModeHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererAIUpscaleMode.None:begin
   result:='none';
  end;
  TpvScene3DRendererAIUpscaleMode.Factor2X:begin
   result:='factor2x';
  end;
  TpvScene3DRendererAIUpscaleMode.Factor4X:begin
   result:='factor4x';
  end;
  else begin
   result:='none';
  end;
 end;
end;

procedure TpvScene3DRendererAIUpscaleModeHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if (Value='none') or (Value='off') or (Value='disabled') then begin
  self:=TpvScene3DRendererAIUpscaleMode.None;
 end else if (Value='factor2x') or (Value='2x') then begin
  self:=TpvScene3DRendererAIUpscaleMode.Factor2X;
 end else if (Value='factor4x') or (Value='4x') then begin
  self:=TpvScene3DRendererAIUpscaleMode.Factor4X;
 end else begin
  self:=TpvScene3DRendererAIUpscaleMode.None;
 end;
end;

{ TpvScene3DRendererAIUpscaleQualityHelper }

function TpvScene3DRendererAIUpscaleQualityHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererAIUpscaleQuality.Low:begin
   result:='low';
  end;
  TpvScene3DRendererAIUpscaleQuality.Mid:begin
   result:='mid';
  end;
  TpvScene3DRendererAIUpscaleQuality.High:begin
   result:='high';
  end;
  else begin
   result:='low';
  end;
 end;
end;

procedure TpvScene3DRendererAIUpscaleQualityHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if (Value='low') or (Value='lo') then begin
  self:=TpvScene3DRendererAIUpscaleQuality.Low;
 end else if (Value='mid') or (Value='medium') then begin
  self:=TpvScene3DRendererAIUpscaleQuality.Mid;
 end else if (Value='high') or (Value='hi') then begin
  self:=TpvScene3DRendererAIUpscaleQuality.High;
 end else begin
  self:=TpvScene3DRendererAIUpscaleQuality.Low;
 end;
end;

{ TpvScene3DRendererTemporalUpscalerHelper }

function TpvScene3DRendererTemporalUpscalerHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererTemporalUpscaler.None:begin
   result:='none';
  end;
  TpvScene3DRendererTemporalUpscaler.TAA:begin
   result:='taa';
  end;
  TpvScene3DRendererTemporalUpscaler.FSR:begin
   result:='fsr';
  end;
  TpvScene3DRendererTemporalUpscaler.DLSS:begin
   result:='dlss';
  end;
  TpvScene3DRendererTemporalUpscaler.DLSSRayReconstruction:begin
   result:='dlssrr';
  end;
  TpvScene3DRendererTemporalUpscaler.XeSS:begin
   result:='xess';
  end;
  else begin
   result:='none';
  end;
 end;
end;

procedure TpvScene3DRendererTemporalUpscalerHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if (Value='none') or (Value='off') or (Value='disabled') then begin
  self:=TpvScene3DRendererTemporalUpscaler.None;
 end else if (Value='taa') or (Value='taaeasu') or (Value='taa+easu') or (Value='taa-easu') then begin
  self:=TpvScene3DRendererTemporalUpscaler.TAA;
 end else if (Value='fsr') or (Value='fsr3') or (Value='fsr4') then begin
  self:=TpvScene3DRendererTemporalUpscaler.FSR;
 end else if (Value='dlss') or (Value='dlsssr') then begin
  self:=TpvScene3DRendererTemporalUpscaler.DLSS;
 end else if (Value='dlssrr') or (Value='dlss-rr') or (Value='dlssrayreconstruction') or (Value='rayreconstruction') then begin
  self:=TpvScene3DRendererTemporalUpscaler.DLSSRayReconstruction;
 end else if Value='xess' then begin
  self:=TpvScene3DRendererTemporalUpscaler.XeSS;
 end else begin
  self:=TpvScene3DRendererTemporalUpscaler.None;
 end;
end;

{ TpvScene3DRendererTemporalUpscalerQualityHelper }

function TpvScene3DRendererTemporalUpscalerQualityHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererTemporalUpscalerQuality.NativeAA:begin
   result:='nativeaa';
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Quality:begin
   result:='quality';
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Balanced:begin
   result:='balanced';
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Performance:begin
   result:='performance';
  end;
  TpvScene3DRendererTemporalUpscalerQuality.UltraPerformance:begin
   result:='ultraperformance';
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Custom:begin
   result:='custom';
  end;
  else begin
   result:='quality';
  end;
 end;
end;

procedure TpvScene3DRendererTemporalUpscalerQualityHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if (Value='nativeaa') or (Value='native') or (Value='dlaa') then begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.NativeAA;
 end else if Value='quality' then begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.Quality;
 end else if Value='balanced' then begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.Balanced;
 end else if Value='performance' then begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.Performance;
 end else if (Value='ultraperformance') or (Value='ultra-performance') or (Value='ultra') then begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.UltraPerformance;
 end else if Value='custom' then begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.Custom;
 end else begin
  self:=TpvScene3DRendererTemporalUpscalerQuality.Quality;
 end;
end;

function TpvScene3DRendererTemporalUpscalerQualityHelper.SizeFactor:TpvDouble;
begin
 // The ratios the vendors agree on: 1.0, 1.5, 1.7, 2.0 and 3.0 times the render size per axis.
 case self of
  TpvScene3DRendererTemporalUpscalerQuality.NativeAA:begin
   result:=1.0;
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Quality:begin
   result:=1.0/1.5;
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Balanced:begin
   result:=1.0/1.7;
  end;
  TpvScene3DRendererTemporalUpscalerQuality.Performance:begin
   result:=1.0/2.0;
  end;
  TpvScene3DRendererTemporalUpscalerQuality.UltraPerformance:begin
   result:=1.0/3.0;
  end;
  else {TpvScene3DRendererTemporalUpscalerQuality.Custom:}begin
   result:=0.0;
  end;
 end;
end;

{ TpvScene3DRendererFrameGenerationHelper }

function TpvScene3DRendererFrameGenerationHelper.ToString:TpvUTF8String;
begin
 case self of
  TpvScene3DRendererFrameGeneration.None:begin
   result:='none';
  end;
  TpvScene3DRendererFrameGeneration.FSR:begin
   result:='fsr';
  end;
  TpvScene3DRendererFrameGeneration.DLSS:begin
   result:='dlss';
  end;
  TpvScene3DRendererFrameGeneration.Blend:begin
   result:='blend';
  end;
  else begin
   result:='none';
  end;
 end;
end;

procedure TpvScene3DRendererFrameGenerationHelper.FromString(const aValue:TpvUTF8String);
var Value:TpvUTF8String;
begin
 Value:=LowerCase(Trim(aValue));
 if (Value='none') or (Value='off') or (Value='disabled') then begin
  self:=TpvScene3DRendererFrameGeneration.None;
 end else if (Value='fsr') or (Value='fsr3') then begin
  self:=TpvScene3DRendererFrameGeneration.FSR;
 end else if (Value='dlss') or (Value='dlssg') or (Value='dlss-g') then begin
  self:=TpvScene3DRendererFrameGeneration.DLSS;
 end else if Value='blend' then begin
  self:=TpvScene3DRendererFrameGeneration.Blend;
 end else begin
  self:=TpvScene3DRendererFrameGeneration.None;
 end;
end;

function pvScene3DRendererRenderPassesToMask(const aPasses:TpvScene3DRendererRenderPasses):TpvUInt32;
//var RenderPass:TpvScene3DRendererRenderPass;
begin
{result:=0;
 for RenderPass:=Low(TpvScene3DRendererRenderPass) to High(TpvScene3DRendererRenderPass) do begin
  if RenderPass in aPasses then begin
   result:=result or (TpvUInt32(1) shl TpvUInt32(ord(RenderPass)));
  end;
 end;}
 result:=TpvUInt32(ord(TpvScene3DRendererRenderPass.View in aPasses) and 1) shl TpvUInt32(ord(TpvScene3DRendererRenderPass.View)) or
         TpvUInt32(ord(TpvScene3DRendererRenderPass.CascadedShadowMap in aPasses) and 1) shl TpvUInt32(ord(TpvScene3DRendererRenderPass.CascadedShadowMap)) or
         TpvUInt32(ord(TpvScene3DRendererRenderPass.ReflectionProbe in aPasses) and 1) shl TpvUInt32(ord(TpvScene3DRendererRenderPass.ReflectionProbe)) or
         TpvUInt32(ord(TpvScene3DRendererRenderPass.TopDownSkyOcclusionMap in aPasses) and 1) shl TpvUInt32(ord(TpvScene3DRendererRenderPass.TopDownSkyOcclusionMap)) or
         TpvUInt32(ord(TpvScene3DRendererRenderPass.ReflectiveShadowMap in aPasses) and 1) shl TpvUInt32(ord(TpvScene3DRendererRenderPass.ReflectiveShadowMap)) or
         TpvUInt32(ord(TpvScene3DRendererRenderPass.Voxelization in aPasses) and 1) shl TpvUInt32(ord(TpvScene3DRendererRenderPass.Voxelization));
end;

function pvScene3DShaderPackageRequestFailed:boolean;
begin
 result:=(length(pvScene3DShaderPackageRequested)>0) and
         ((not assigned(pvScene3DShaderVirtualFileSystem)) or (length(pvScene3DShaderVirtualFileSystem.SourceFileName)=0));
end;

function pvScene3DShaderPackageSource:string;
begin
 if assigned(pvScene3DShaderVirtualFileSystem) and (length(pvScene3DShaderVirtualFileSystem.SourceFileName)>0) then begin
  result:=pvScene3DShaderVirtualFileSystem.SourceFileName;
  if length(pvScene3DShaderPackageRequested)>0 then begin
   result:=result+' (PASVULKAN_SCENE3D_SHADER_PACKAGE)';
  end;
 end else begin
  result:='built-in';
  if length(pvScene3DShaderPackageRequested)>0 then begin
   result:=result+' (PASVULKAN_SCENE3D_SHADER_PACKAGE "'+pvScene3DShaderPackageRequested+'" not read)';
  end;
 end;
end;

function pvCreateBuiltInScene3DShaderVirtualFileSystem:TpvVirtualFileSystem;
begin
{$if declared(get_pasvulkan_scene3dshaders_spk_data) and declared(get_pasvulkan_scene3dshaders_spk_size)}
 result:=TpvVirtualFileSystem.Create(get_pasvulkan_scene3dshaders_spk_data,get_pasvulkan_scene3dshaders_spk_size,'',true);
{$elseif declared(get_pasvulkan_scene3dshaders_zip_data) and declared(get_pasvulkan_scene3dshaders_zip_size)}
 result:=TpvVirtualFileSystem.Create(get_pasvulkan_scene3dshaders_zip_data,get_pasvulkan_scene3dshaders_zip_size,'',true);
{$else}
 result:=TpvVirtualFileSystem.Create(@PasVulkan.Scene3D.Assets.Scene3DSPIRVShadersData[0],PasVulkan.Scene3D.Assets.Scene3DSPIRVShadersDataSize,'');
{$ifend}
end;

// The shader package file that takes the place of the embedded one where it exists: the one the environment variable
// PASVULKAN_SCENE3D_SHADER_PACKAGE names, else aDefault (a tree other than the default one runs with its own shaders
// that way)
function Scene3DShaderPackageFileName(const aDefault:string):string;
begin
 pvScene3DShaderPackageRequested:=GetEnvironmentVariable('PASVULKAN_SCENE3D_SHADER_PACKAGE');
 result:=pvScene3DShaderPackageRequested;
 if length(result)=0 then begin
  result:=aDefault;
 end;
end;

procedure LogScene3DShaderPackage;
var Name:string;
begin
 if not (assigned(pvApplication) and assigned(pvScene3DShaderVirtualFileSystem)) then begin
  exit;
 end;
 // A file asked for but not read when the package was loaded (whatever the file system says now)
 //if (length(pvScene3DShaderPackageRequested)>0) and not FileExists(pvScene3DShaderPackageRequested) then begin
 if (length(pvScene3DShaderPackageRequested)>0) and (length(pvScene3DShaderVirtualFileSystem.SourceFileName)=0) then begin
  pvApplication.Log(LOG_ERROR,'Scene3D','PASVULKAN_SCENE3D_SHADER_PACKAGE names "'+pvScene3DShaderPackageRequested+'", which could not be read; the embedded shader package is used');
 end;
 Name:=pvScene3DShaderVirtualFileSystem.SourceFileName;
 if length(Name)=0 then begin
  Name:='(embedded)';
 end;
 pvApplication.Log(LOG_INFO,'Scene3D','Shader package: '+Name+', xxHash64 '+IntToHex(pvScene3DShaderVirtualFileSystem.SourceHash,16));
end;

initialization
{$if declared(get_pasvulkan_scene3dshaders_spk_data) and declared(get_pasvulkan_scene3dshaders_spk_size)}
 pvScene3DShaderVirtualFileSystem:=TpvVirtualFileSystem.Create(get_pasvulkan_scene3dshaders_spk_data,get_pasvulkan_scene3dshaders_spk_size,Scene3DShaderPackageFileName({$ifdef Windows}'d:\GitHub\pasvulkan\src\assets\shaders\scene3d\scene3dshaders.spk'{$else}'/home/bero/Projects/GitHub/pasvulkan/src/assets/shaders/scene3d/scene3dshaders.spk'{$endif}),true);
 //pvScene3DShaderVirtualFileSystem:=TpvVirtualFileSystem.Create(get_pasvulkan_scene3dshaders_spk_data,get_pasvulkan_scene3dshaders_spk_size,{$ifdef Windows}'d:\GitHub\pasvulkan\src\assets\shaders\scene3d\scene3dshaders.spk'{$else}'/home/bero/Projects/GitHub/pasvulkan/src/assets/shaders/scene3d/scene3dshaders.spk'{$endif},true);
{$elseif declared(get_pasvulkan_scene3dshaders_zip_data) and declared(get_pasvulkan_scene3dshaders_zip_size)}
 pvScene3DShaderVirtualFileSystem:=TpvVirtualFileSystem.Create(get_pasvulkan_scene3dshaders_zip_data,get_pasvulkan_scene3dshaders_zip_size,{$ifdef Windows}'d:\GitHub\pasvulkan\src\assets\shaders\scene3d\scene3dshaders.zip'{$else}'/home/bero/Projects/GitHub/pasvulkan/src/assets/shaders/scene3d/scene3dshaders.zip'{$endif},true);
{$else}
 pvScene3DShaderVirtualFileSystem:=TpvVirtualFileSystem.Create(@PasVulkan.Scene3D.Assets.Scene3DSPIRVShadersData[0],PasVulkan.Scene3D.Assets.Scene3DSPIRVShadersDataSize,{$ifdef Windows}'d:\GitHub\pasvulkan\src\assets\shaders\scene3d\scene3dshaders.zip'{$else}'/home/bero/Projects/GitHub/pasvulkan/src/assets/shaders/scene3d/scene3dshaders.zip'{$endif});
{$ifend}
finalization
 FreeAndNil(pvScene3DShaderVirtualFileSystem);
end.
