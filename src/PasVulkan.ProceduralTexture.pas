(******************************************************************************
 *                                 PasVulkan                                  *
 ******************************************************************************
 *                       Version see PasVulkan.Framework.pas                  *
 ******************************************************************************
 *                                zlib license                                *
 *============================================================================*
 *                                                                            *
 * Copyright (C) 2016-2026, Benjamin Rosseaux (benjamin@rosseaux.de)          *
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
unit PasVulkan.ProceduralTexture;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// Procedural textures: textures which a GUSL compute shader fills on the GPU, once or animated.
//
// The author of such a texture writes a GUSL module with params and a function, see src/assets/gusl/pasvulkan_texture.gusl:
//
//   import pasvulkan_texture;
//   import proctex;
//   param color vec3 tint = vec3(0.6, 0.5, 0.4);
//   void generate(const TextureContext ctx, inout TextureOutput result){ ... }
//
// The manager writes the compute entry point around it for the kind (2D, 2D array, cube or 3D) and the outputs of the
// texture, compiles both with the embedded GUSL compiler and records the dispatch, the mip chain and the barriers. Each
// output is an image of its own, wrapped in a TpvVulkanTexture which can be sampled like any other texture. The params of
// the module are host editable: their storage (push constants or a uniform buffer) follows the reflection of GUSL, and
// their values are kept by their names when the shader is compiled anew, so that a reloaded shader keeps its settings.
//
// A texture is generated either immediately, with a command buffer and a fence of the manager, or deferred, recorded into
// the command buffer the host passes to Update before its frame. Animated textures are recorded there as well, at their
// rate, and only while they are in use when the host reports their use with MarkUsed.

interface

uses SysUtils,
     Classes,
     Math,
     Vulkan,
     PasMP,
     PasJSON,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Collections,
     PasVulkan.HighResolutionTimer,
     PasVulkan.Framework,
     PasVulkan.Application,
     GUSL.Types,
     GUSL.ShaderLanguage,
     GUSL.ShaderLanguage.Types,
     GUSL.ShaderLanguage.SPIRV;

type EpvProceduralTexture=class(Exception);

     TpvProceduralTextureManager=class;

     TpvProceduralTextureKind=
      (
       Texture2D,
       Texture2DArray,
       TextureCube,
       Texture3D
      );

     TpvProceduralTextureFormat=
      (
       RGBA8,
       RGBA8SRGB,
       RGBA16F,
       RGBA32F,
       R8,
       RG8,
       R16F,
       R32F
      );

     TpvProceduralTextureUpdateMode=
      (
       Once,     // Generated once, and again after a change of its params, its seed or its shader
       Animated  // Generated again at its update rate
      );

     TpvProceduralTextureGenerationMode=
      (
       Default,   // What the manager says (TpvProceduralTextureManager.DefaultGenerationMode)
       Immediate, // At once, with a command buffer and a fence of the manager
       Deferred   // In the command buffer passed to the next TpvProceduralTextureManager.Update
      );

     TpvProceduralTextureSourceLines=array of TpvRawByteString;

     { TpvProceduralTextureOutputDescription }

     TpvProceduralTextureOutputDescription=record
      Name:TpvUTF8String;
      Format:TpvProceduralTextureFormat;
      Normal:boolean; // A packed normal map, renormalized in its mip chain
     end;

     TpvProceduralTextureOutputDescriptions=array of TpvProceduralTextureOutputDescription;

     { TpvProceduralTextureParamValue }

     TpvProceduralTextureParamValue=record
      Name:TpvUTF8String;
      Values:array[0..3] of TpvDouble;
      Count:TpvInt32;
     end;

     TpvProceduralTextureParamValues=array of TpvProceduralTextureParamValue;

     { TpvProceduralTextureDescription }

     TpvProceduralTextureDescription=record
      public
       Name:TpvUTF8String;          // The name of the texture, under which it can be registered and found
       Source:TpvUTF8String;        // The shader: a path of an asset below gusl/, with or without the .gusl extension
       Kind:TpvProceduralTextureKind;
       Width:TpvInt32;
       Height:TpvInt32;
       Layers:TpvInt32;             // The array layers of a 2D array, the depth of a 3D texture, ignored otherwise
       Outputs:TpvProceduralTextureOutputDescriptions;
       MipMaps:boolean;
       UpdateMode:TpvProceduralTextureUpdateMode;
       UpdateRate:TpvDouble;        // Updates of an animated texture per second, nought for every frame
       OnlyWhenVisible:boolean;     // An animated texture is only updated while it is in use (see MarkUsed)
       GenerationMode:TpvProceduralTextureGenerationMode;
       Seed:TpvUInt32;
       Params:TpvProceduralTextureParamValues;
       LinearFilter:boolean;
       RepeatMode:boolean;
       class function CreateDefault(const aName,aSource:TpvUTF8String):TpvProceduralTextureDescription; static;
       procedure AddOutput(const aName:TpvUTF8String;const aFormat:TpvProceduralTextureFormat;const aNormal:boolean=false);
       procedure SetParam(const aName:TpvUTF8String;const aValues:array of TpvDouble);
       // Reads a description as glTF extras or the PASVULKAN_texture_procedural extension spell it, on top of the
       // current values: shader, kind, size or width/height, layers, outputs, mipmaps, animated, rate, onlyWhenVisible,
       // generation, seed, params, filter, wrap
       procedure LoadFromJSON(const aJSON:TPasJSONItem);
       // The description as LoadFromJSON reads it
       function SaveToJSON:TPasJSONItemObject;
       // A key which is equal for descriptions which give the same texture, for sharing
       function GetKey:TpvUTF8String;
     end;

     PpvProceduralTextureDescription=^TpvProceduralTextureDescription;

     { TpvProceduralTexture }

     TpvProceduralTexture=class
      public
       type TParamKind=
             (
              Float,
              Int,
              UInt,
              Bool
             );
            { TParam }
            TParam=record
             Name:TpvUTF8String;
             TypeName:TpvUTF8String;
             Kind:TParamKind;
             Components:TpvInt32;
             Minimum:TpvDouble;
             Maximum:TpvDouble;
             Color:boolean;
             Defaults:array[0..3] of TpvDouble;
             Values:array[0..3] of TpvDouble;
             InPushConstants:boolean;
             Offset:TpvInt32;
            end;
            PParam=^TParam;
            TParams=array of TParam;
            { TOutput }
            TOutput=record
             Description:TpvProceduralTextureOutputDescription;
             Format:TVkFormat;
             SRGBFormat:TVkFormat;
             Image:TpvVulkanImage;
             MemoryBlock:TpvVulkanDeviceMemoryBlock;
             SampledView:TpvVulkanImageView;
             SRGBView:TpvVulkanImageView;
             StorageViews:array of TpvVulkanImageView;
             MipDescriptorSets:array of TpvVulkanDescriptorSet;
             MipPipeline:TObject;
             Texture:TpvVulkanTexture;
            end;
            POutput=^TOutput;
            TOutputs=array of TOutput;
      private
       fManager:TpvProceduralTextureManager;
       fDescription:TpvProceduralTextureDescription;
       fKey:TpvUTF8String;
       fReferenceCounter:TpvInt32;
       fRegisteredNames:array of TpvUTF8String;
       fWidth:TpvInt32;
       fHeight:TpvInt32;
       fLayers:TpvInt32;
       fCountMipMaps:TpvInt32;
       fOutputs:TOutputs;
       fParams:TParams;
       fFailed:boolean;
       fErrorMessage:TpvUTF8String;
       fDependencies:array of TpvUTF8String;
       fDependencyHashes:array of TpvUInt64;
       fPushConstantSize:TpvInt32;
       fPushData:array of TpvUInt8;
       fPushOffsetWidth:TpvInt32;
       fPushOffsetHeight:TpvInt32;
       fPushOffsetLayers:TpvInt32;
       fPushOffsetTime:TpvInt32;
       fPushOffsetFrame:TpvInt32;
       fPushOffsetSeed:TpvInt32;
       fUniformBinding:TpvInt32;
       fUniformSize:TpvInt32;
       fUniformData:array of TpvUInt8;
       fUniformBuffer:TpvVulkanBuffer;
       fShaderModule:TpvVulkanShaderModule;
       fShaderStage:TpvVulkanPipelineShaderStage;
       fDescriptorSetLayout:TpvVulkanDescriptorSetLayout;
       fDescriptorPool:TpvVulkanDescriptorPool;
       fDescriptorSet:TpvVulkanDescriptorSet;
       fPipelineLayout:TpvVulkanPipelineLayout;
       fPipeline:TpvVulkanComputePipeline;
       fMemorySize:TVkDeviceSize;
       fResourcesCreated:boolean;
       fLayoutsInitialized:boolean;
       fNeedsGeneration:boolean;
       fGenerated:boolean;
       fLastGenerationTime:TpvDouble;
       fLastUsedFrameIndex:TpvInt64;
       fUsageTracked:boolean;
       fGenerationCount:TpvUInt64;
       procedure Compile(const aRequestGeneration:boolean);
       procedure CreatePipeline(const aWords:TGUSLWords;const aReflection:TGUSLReflection);
       procedure DestroyPipeline(const aDeferred:boolean);
       procedure CreateImages;
       procedure DestroyImages;
       procedure WriteParamValues;
       function GetOutputTexture(const aIndex:TpvSizeInt):TpvVulkanTexture;
       function GetCountOutputs:TpvSizeInt;
       function GetCountParams:TpvSizeInt;
       function GetParam(const aIndex:TpvSizeInt):PParam;
      public
       constructor Create(const aManager:TpvProceduralTextureManager;const aDescription:TpvProceduralTextureDescription); reintroduce;
       destructor Destroy; override;
       // Records the generation into a command buffer outside of a render pass: the dispatch of the shader, the mip chain
       // and the transitions, after which every output can be sampled by any shader stage
       procedure RecordGeneration(const aCommandBuffer:TpvVulkanCommandBuffer;const aTime:TpvDouble;const aFrame:TpvUInt64);
       // Asks for a generation, at once or deferred by the generation mode of the texture
       procedure Regenerate;
       function IndexOfParam(const aName:TpvUTF8String):TpvSizeInt;
       // Sets a param by its name and asks for a generation; false where the shader has no such param
       function SetParam(const aName:TpvUTF8String;const aValues:array of TpvDouble):boolean;
       procedure SetSeed(const aSeed:TpvUInt32);
       // Marks the texture as used in a frame, for OnlyWhenVisible
       procedure MarkUsed(const aFrameIndex:TpvInt64);
       // Says that its users report their use with MarkUsed from now on, so that an animated texture with OnlyWhenVisible
       // rests until the first report and whenever the reports stop; without it, a texture counts as used until its first
       // MarkUsed
       procedure EnableUsageTracking;
       function IndexOfOutput(const aName:TpvUTF8String):TpvSizeInt;
       property Manager:TpvProceduralTextureManager read fManager;
       property Description:TpvProceduralTextureDescription read fDescription;
       property Key:TpvUTF8String read fKey;
       property Width:TpvInt32 read fWidth;
       property Height:TpvInt32 read fHeight;
       property Layers:TpvInt32 read fLayers;
       property CountMipMaps:TpvInt32 read fCountMipMaps;
       property CountOutputs:TpvSizeInt read GetCountOutputs;
       property OutputTextures[const aIndex:TpvSizeInt]:TpvVulkanTexture read GetOutputTexture;
       property CountParams:TpvSizeInt read GetCountParams;
       property Params[const aIndex:TpvSizeInt]:PParam read GetParam;
       property Failed:boolean read fFailed;
       property ErrorMessage:TpvUTF8String read fErrorMessage;
       property Generated:boolean read fGenerated;
       property GenerationCount:TpvUInt64 read fGenerationCount;
       property UsageTracked:boolean read fUsageTracked;
       property LastUsedFrameIndex:TpvInt64 read fLastUsedFrameIndex;
       property MemorySize:TVkDeviceSize read fMemorySize;
     end;

     TpvProceduralTextures=TpvObjectGenericList<TpvProceduralTexture>;

     TpvProceduralTextureStringHashMap=TpvStringHashMap<TpvProceduralTexture>;

     { TpvProceduralTextureManager }

     TpvProceduralTextureManager=class
      public
       // Loads the source of a shader or a module by its name (a path below gusl/ without extension); false where there is none
       type TLoadSource=function(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean of object;
            TLogEvent=procedure(const aMessage:TpvUTF8String) of object;
      private
       fDevice:TpvVulkanDevice;
       fQueue:TpvVulkanQueue;
       fCommandPool:TpvVulkanCommandPool;
       fCommandBuffer:TpvVulkanCommandBuffer;
       fFence:TpvVulkanFence;
       fLock:TPasMPCriticalSection;
       fQueueLock:TPasMPCriticalSection;
       fCompilerLock:TPasMPCriticalSection;
       fCompiler:TGUSLCompiler;
       fCompileUserSource:TpvUTF8String;
       fCompileDependencies:TStringList;
       fTextures:TpvProceduralTextures;
       fTexturesByKey:TpvProceduralTextureStringHashMap;
       fTexturesByName:TpvProceduralTextureStringHashMap;
       fMipPipelines:TList;
       fSamplers:array[boolean,boolean] of TpvVulkanSampler;
       fQualityShift:TpvInt32;
       fMemoryBudget:TVkDeviceSize;
       fMemoryUsed:TVkDeviceSize;
       fDefaultGenerationMode:TpvProceduralTextureGenerationMode;
       fHotReload:boolean;
       fHotReloadInterval:TpvDouble;
       fLastHotReloadCheckTime:TpvDouble;
       fUsageWindow:TpvInt64;
       fMaxPushConstantsSize:TpvUInt32;
       fStartTime:TpvHighResolutionTime;
       fFrameCounter:TpvInt64;
       fGarbage:array of TObject;
       fGarbageFrames:array of TpvInt64;
       fCountGarbage:TpvSizeInt;
       fOnLoadSource:TLoadSource;
       fOnLog:TLogEvent;
       procedure DeferFree(const aObject:TObject);
       procedure CollectGarbage(const aAll:boolean);
       function ResolveModule(const aName:TGUSLUTF8String;out aSource:TGUSLUTF8String):boolean;
       function LoadSourceByName(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean;
       function DefaultLoadSource(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean;
       function GetMipPipeline(const aKind:TpvProceduralTextureKind;const aFormat:TpvProceduralTextureFormat;const aNormal:boolean):TObject;
       function GetSampler(const aLinearFilter,aRepeatMode:boolean):TpvVulkanSampler;
       procedure Log(const aMessage:TpvUTF8String);
       procedure CheckForChangedSources;
       procedure GenerateNow(const aTexture:TpvProceduralTexture);
       procedure GenerateNowLocked(const aTexture:TpvProceduralTexture);
      public
       constructor Create(const aDevice:TpvVulkanDevice); reintroduce;
       destructor Destroy; override;
       // A texture for a description, shared with every other acquirer of an equal description; release it with Release
       function Acquire(const aDescription:TpvProceduralTextureDescription):TpvProceduralTexture;
       // One more reference of a texture someone else acquired, released with Release as well
       procedure AddReference(const aTexture:TpvProceduralTexture);
       procedure Release(var aTexture:TpvProceduralTexture);
       // Names a texture, so that it can be found by its name, for instance by glTF images named proctex:<name>
       procedure RegisterTexture(const aName:TpvUTF8String;const aTexture:TpvProceduralTexture);
       procedure UnregisterTexture(const aName:TpvUTF8String);
       function FindTexture(const aName:TpvUTF8String):TpvProceduralTexture;
       // Records the deferred generations and the due animated textures into a command buffer outside of a render pass,
       // once a frame before anything samples them; a negative frame index counts the calls instead, a negative time takes
       // the seconds since the creation of the manager
       procedure Update(const aCommandBuffer:TpvVulkanCommandBuffer;const aFrameIndex:TpvInt64;const aTime:TpvDouble);
       // The seconds since the creation of the manager
       function GetTime:TpvDouble;
       // Compiles every texture whose shader or one of whose modules has changed, and generates it anew; Update calls it
       // at HotReloadInterval while HotReload is on
       procedure ReloadChangedSources;
       // The source of one of the modules the engine brings along, by its name
       class function GetEngineModuleSource(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean; static;
       // Holds off Update and the other threads, for instance while a tool walks through Textures
       procedure Lock;
       procedure Unlock;
       property Device:TpvVulkanDevice read fDevice;
       property Queue:TpvVulkanQueue read fQueue write fQueue;
       // Halves the size of every texture created from now on this many times, for lower quality levels
       property QualityShift:TpvInt32 read fQualityShift write fQualityShift;
       // The bytes of device memory all textures may take together, nought for no limit; a texture which would exceed it
       // is made smaller until it fits
       property MemoryBudget:TVkDeviceSize read fMemoryBudget write fMemoryBudget;
       property MemoryUsed:TVkDeviceSize read fMemoryUsed;
       property DefaultGenerationMode:TpvProceduralTextureGenerationMode read fDefaultGenerationMode write fDefaultGenerationMode;
       property HotReload:boolean read fHotReload write fHotReload;
       property HotReloadInterval:TpvDouble read fHotReloadInterval write fHotReloadInterval;
       // How many frames a texture counts as used after its last MarkUsed
       property UsageWindow:TpvInt64 read fUsageWindow write fUsageWindow;
       // The calls of Update so far, the frame index for MarkUsed when Update counts the frames itself
       property FrameCounter:TpvInt64 read fFrameCounter;
       property OnLoadSource:TLoadSource read fOnLoadSource write fOnLoadSource;
       property OnLog:TLogEvent read fOnLog write fOnLog;
       property Textures:TpvProceduralTextures read fTextures;
     end;

function ProceduralTextureKindName(const aKind:TpvProceduralTextureKind):TpvUTF8String;
function ProceduralTextureFormatName(const aFormat:TpvProceduralTextureFormat):TpvUTF8String;
function ProceduralTextureFormatFromName(const aName:TpvUTF8String;const aDefault:TpvProceduralTextureFormat):TpvProceduralTextureFormat;

implementation

uses PasVulkan.Hash.xxHash64;

{$i PasVulkan.ProceduralTexture.Modules.inc}

const ProceduralTextureUserModuleName='pasvulkan_texture_user';
      ProceduralTextureErrorModuleName='pasvulkan_texture_error';
      ProceduralTextureMaxOutputs=4;
      ProceduralTextureWorkgroupSize=8;
      // The descriptor sets of the generation a texture can hold at once: the current one and those of shaders compiled
      // anew which are not freed yet; the garbage of the manager frees them within a few frames
      ProceduralTextureMaxGenerationSets=16;
      // The calls of TpvProceduralTextureManager.Update an object waits for before it is freed, more than the frames
      // which can be in flight
      ProceduralTextureGarbageDelay=8;

      ProceduralTextureFormatVulkanFormats:array[TpvProceduralTextureFormat] of TVkFormat=
       (
        VK_FORMAT_R8G8B8A8_UNORM,
        VK_FORMAT_R8G8B8A8_UNORM,
        VK_FORMAT_R16G16B16A16_SFLOAT,
        VK_FORMAT_R32G32B32A32_SFLOAT,
        VK_FORMAT_R8_UNORM,
        VK_FORMAT_R8G8_UNORM,
        VK_FORMAT_R16_SFLOAT,
        VK_FORMAT_R32_SFLOAT
       );

      ProceduralTextureFormatGUSLNames:array[TpvProceduralTextureFormat] of TpvRawByteString=
       (
        'rgba8',
        'rgba8',
        'rgba16f',
        'rgba32f',
        'r8',
        'rg8',
        'r16f',
        'r32f'
       );

      ProceduralTextureFormatNames:array[TpvProceduralTextureFormat] of TpvRawByteString=
       (
        'rgba8',
        'rgba8_srgb',
        'rgba16f',
        'rgba32f',
        'r8',
        'rg8',
        'r16f',
        'r32f'
       );

      // The bytes of a texel, for the estimate against the memory budget
      ProceduralTextureFormatTexelSizes:array[TpvProceduralTextureFormat] of TpvInt32=(4,4,8,16,1,2,2,4);

      ProceduralTextureKindNames:array[TpvProceduralTextureKind] of TpvRawByteString=('2d','2darray','cube','3d');

type { TpvProceduralTextureMipPipeline }

     // The compute pipeline which makes a mip level of an output from the level above it: the average of the two by two
     // (by two, for 3D) texels, decoded from sRGB and encoded again where the output is sRGB, and renormalized where
     // the output is a packed normal map
     TpvProceduralTextureMipPipeline=class
      private
       fManager:TpvProceduralTextureManager;
       fKey:TpvUTF8String;
       fShaderModule:TpvVulkanShaderModule;
       fShaderStage:TpvVulkanPipelineShaderStage;
       fDescriptorSetLayout:TpvVulkanDescriptorSetLayout;
       fPipelineLayout:TpvVulkanPipelineLayout;
       fPipeline:TpvVulkanComputePipeline;
      public
       constructor Create(const aManager:TpvProceduralTextureManager;const aKind:TpvProceduralTextureKind;const aFormat:TpvProceduralTextureFormat;const aNormal:boolean); reintroduce;
       destructor Destroy; override;
     end;

type { TpvProceduralTexturePipelineGarbage }

     // The pipeline objects of a texture whose shader was compiled anew, kept until no frame in flight uses them
     TpvProceduralTexturePipelineGarbage=class
      public
       ShaderModule:TpvVulkanShaderModule;
       ShaderStage:TpvVulkanPipelineShaderStage;
       DescriptorSetLayout:TpvVulkanDescriptorSetLayout;
       DescriptorSet:TpvVulkanDescriptorSet;
       PipelineLayout:TpvVulkanPipelineLayout;
       Pipeline:TpvVulkanComputePipeline;
       UniformBuffer:TpvVulkanBuffer;
       destructor Destroy; override;
     end;

destructor TpvProceduralTexturePipelineGarbage.Destroy;
begin
 FreeAndNil(DescriptorSet);
 FreeAndNil(Pipeline);
 FreeAndNil(PipelineLayout);
 FreeAndNil(DescriptorSetLayout);
 FreeAndNil(UniformBuffer);
 FreeAndNil(ShaderStage);
 FreeAndNil(ShaderModule);
 inherited Destroy;
end;

function ProceduralTextureKindName(const aKind:TpvProceduralTextureKind):TpvUTF8String;
begin
 result:=ProceduralTextureKindNames[aKind];
end;

function ProceduralTextureFormatName(const aFormat:TpvProceduralTextureFormat):TpvUTF8String;
begin
 result:=ProceduralTextureFormatNames[aFormat];
end;

function ProceduralTextureFormatFromName(const aName:TpvUTF8String;const aDefault:TpvProceduralTextureFormat):TpvProceduralTextureFormat;
var Format:TpvProceduralTextureFormat;
    Name:TpvUTF8String;
begin
 Name:=TpvUTF8String(LowerCase(Trim(String(aName))));
 if (Name='srgb') or (Name='rgba8srgb') then begin
  Name:='rgba8_srgb';
 end;
 for Format:=Low(TpvProceduralTextureFormat) to High(TpvProceduralTextureFormat) do begin
  if ProceduralTextureFormatNames[Format]=Name then begin
   result:=Format;
   exit;
  end;
 end;
 result:=aDefault;
end;

function ProceduralTextureHashString(const aString:TpvUTF8String):TpvUInt64;
begin
 if length(aString)>0 then begin
  result:=TpvHashXXHash64.Process(@aString[1],length(aString));
 end else begin
  result:=0;
 end;
end;

function ProceduralTextureFloatToString(const aValue:TpvDouble):TpvUTF8String;
var FormatSettings:TFormatSettings;
begin
 FormatSettings:=TFormatSettings.Create;
 FormatSettings.DecimalSeparator:='.';
 result:=TpvUTF8String(FloatToStr(aValue,FormatSettings));
end;

{ TpvProceduralTextureDescription }

class function TpvProceduralTextureDescription.CreateDefault(const aName,aSource:TpvUTF8String):TpvProceduralTextureDescription;
begin
 result.Name:=aName;
 result.Source:=aSource;
 result.Kind:=TpvProceduralTextureKind.Texture2D;
 result.Width:=256;
 result.Height:=256;
 result.Layers:=1;
 result.Outputs:=nil;
 result.MipMaps:=true;
 result.UpdateMode:=TpvProceduralTextureUpdateMode.Once;
 result.UpdateRate:=0.0;
 result.OnlyWhenVisible:=true;
 result.GenerationMode:=TpvProceduralTextureGenerationMode.Default;
 result.Seed:=0;
 result.Params:=nil;
 result.LinearFilter:=true;
 result.RepeatMode:=true;
end;

procedure TpvProceduralTextureDescription.AddOutput(const aName:TpvUTF8String;const aFormat:TpvProceduralTextureFormat;const aNormal:boolean);
var Index:TpvSizeInt;
begin
 Index:=length(Outputs);
 SetLength(Outputs,Index+1);
 Outputs[Index].Name:=aName;
 Outputs[Index].Format:=aFormat;
 Outputs[Index].Normal:=aNormal;
end;

procedure TpvProceduralTextureDescription.SetParam(const aName:TpvUTF8String;const aValues:array of TpvDouble);
var Index,ValueIndex:TpvSizeInt;
begin
 Index:=0;
 while (Index<length(Params)) and (Params[Index].Name<>aName) do begin
  inc(Index);
 end;
 if Index>=length(Params) then begin
  SetLength(Params,Index+1);
  Params[Index].Name:=aName;
 end;
 Params[Index].Count:=Min(length(aValues),4);
 for ValueIndex:=0 to 3 do begin
  if ValueIndex<length(aValues) then begin
   Params[Index].Values[ValueIndex]:=aValues[ValueIndex];
  end else begin
   Params[Index].Values[ValueIndex]:=0.0;
  end;
 end;
end;

procedure TpvProceduralTextureDescription.LoadFromJSON(const aJSON:TPasJSONItem);
var JSONObject,OutputObject,ParamsObject:TPasJSONItemObject;
    JSONItem,OutputItem,ValueItem:TPasJSONItem;
    Index,ValueIndex:TpvSizeInt;
    KindName,Name:TpvUTF8String;
    Values:array of TpvDouble;
begin
 if not (assigned(aJSON) and (aJSON is TPasJSONItemObject)) then begin
  exit;
 end;
 JSONObject:=TPasJSONItemObject(aJSON);

 Source:=TPasJSON.GetString(JSONObject.Properties['shader'],Source);
 Name:=TPasJSON.GetString(JSONObject.Properties['name'],'');
 if length(Name)>0 then begin
  self.Name:=Name;
 end;

 KindName:=TpvUTF8String(LowerCase(String(TPasJSON.GetString(JSONObject.Properties['kind'],ProceduralTextureKindNames[Kind]))));
 if (KindName='2d') or (KindName='texture2d') then begin
  Kind:=TpvProceduralTextureKind.Texture2D;
 end else if (KindName='2darray') or (KindName='array') or (KindName='texture2darray') then begin
  Kind:=TpvProceduralTextureKind.Texture2DArray;
 end else if (KindName='cube') or (KindName='cubemap') or (KindName='texturecube') then begin
  Kind:=TpvProceduralTextureKind.TextureCube;
 end else if (KindName='3d') or (KindName='texture3d') then begin
  Kind:=TpvProceduralTextureKind.Texture3D;
 end;

 JSONItem:=JSONObject.Properties['size'];
 if assigned(JSONItem) then begin
  if JSONItem is TPasJSONItemArray then begin
   if TPasJSONItemArray(JSONItem).Count>0 then begin
    Width:=TPasJSON.GetInt64(TPasJSONItemArray(JSONItem).Items[0],Width);
    Height:=Width;
   end;
   if TPasJSONItemArray(JSONItem).Count>1 then begin
    Height:=TPasJSON.GetInt64(TPasJSONItemArray(JSONItem).Items[1],Height);
   end;
   if TPasJSONItemArray(JSONItem).Count>2 then begin
    Layers:=TPasJSON.GetInt64(TPasJSONItemArray(JSONItem).Items[2],Layers);
   end;
  end else begin
   Width:=TPasJSON.GetInt64(JSONItem,Width);
   Height:=Width;
  end;
 end;
 Width:=TPasJSON.GetInt64(JSONObject.Properties['width'],Width);
 Height:=TPasJSON.GetInt64(JSONObject.Properties['height'],Height);
 Layers:=TPasJSON.GetInt64(JSONObject.Properties['layers'],Layers);
 Layers:=TPasJSON.GetInt64(JSONObject.Properties['depth'],Layers);

 // outputs: an array of names or of objects with name, format and normal, or an object of names to formats
 JSONItem:=JSONObject.Properties['outputs'];
 if assigned(JSONItem) then begin
  Outputs:=nil;
  if JSONItem is TPasJSONItemArray then begin
   for Index:=0 to TPasJSONItemArray(JSONItem).Count-1 do begin
    OutputItem:=TPasJSONItemArray(JSONItem).Items[Index];
    if OutputItem is TPasJSONItemObject then begin
     OutputObject:=TPasJSONItemObject(OutputItem);
     AddOutput(TPasJSON.GetString(OutputObject.Properties['name'],'output'+TpvUTF8String(IntToStr(Index))),
               ProceduralTextureFormatFromName(TPasJSON.GetString(OutputObject.Properties['format'],''),TpvProceduralTextureFormat.RGBA8SRGB),
               TPasJSON.GetBoolean(OutputObject.Properties['normal'],false));
    end else begin
     Name:=TPasJSON.GetString(OutputItem,'output'+TpvUTF8String(IntToStr(Index)));
     if Name='normal' then begin
      AddOutput(Name,TpvProceduralTextureFormat.RGBA8,true);
     end else begin
      AddOutput(Name,TpvProceduralTextureFormat.RGBA8SRGB,false);
     end;
    end;
   end;
  end else if JSONItem is TPasJSONItemObject then begin
   for Index:=0 to TPasJSONItemObject(JSONItem).Count-1 do begin
    Name:=TPasJSONItemObject(JSONItem).Keys[Index];
    OutputItem:=TPasJSONItemObject(JSONItem).Values[Index];
    if OutputItem is TPasJSONItemObject then begin
     OutputObject:=TPasJSONItemObject(OutputItem);
     AddOutput(Name,
               ProceduralTextureFormatFromName(TPasJSON.GetString(OutputObject.Properties['format'],''),TpvProceduralTextureFormat.RGBA8SRGB),
               TPasJSON.GetBoolean(OutputObject.Properties['normal'],Name='normal'));
    end else begin
     AddOutput(Name,
               ProceduralTextureFormatFromName(TPasJSON.GetString(OutputItem,''),TpvProceduralTextureFormat.RGBA8SRGB),
               Name='normal');
    end;
   end;
  end;
 end;

 MipMaps:=TPasJSON.GetBoolean(JSONObject.Properties['mipmaps'],MipMaps);
 if TPasJSON.GetBoolean(JSONObject.Properties['animated'],UpdateMode=TpvProceduralTextureUpdateMode.Animated) then begin
  UpdateMode:=TpvProceduralTextureUpdateMode.Animated;
 end else begin
  UpdateMode:=TpvProceduralTextureUpdateMode.Once;
 end;
 UpdateRate:=TPasJSON.GetNumber(JSONObject.Properties['rate'],UpdateRate);
 OnlyWhenVisible:=TPasJSON.GetBoolean(JSONObject.Properties['onlyWhenVisible'],OnlyWhenVisible);

 Name:=TpvUTF8String(LowerCase(String(TPasJSON.GetString(JSONObject.Properties['generation'],''))));
 if Name='immediate' then begin
  GenerationMode:=TpvProceduralTextureGenerationMode.Immediate;
 end else if Name='deferred' then begin
  GenerationMode:=TpvProceduralTextureGenerationMode.Deferred;
 end;

 Seed:=TPasJSON.GetInt64(JSONObject.Properties['seed'],Seed);

 Name:=TpvUTF8String(LowerCase(String(TPasJSON.GetString(JSONObject.Properties['filter'],''))));
 if Name='nearest' then begin
  LinearFilter:=false;
 end else if Name='linear' then begin
  LinearFilter:=true;
 end;
 Name:=TpvUTF8String(LowerCase(String(TPasJSON.GetString(JSONObject.Properties['wrap'],''))));
 if Name='clamp' then begin
  RepeatMode:=false;
 end else if Name='repeat' then begin
  RepeatMode:=true;
 end;

 // params: names to a number, a boolean or an array of up to four numbers
 JSONItem:=JSONObject.Properties['params'];
 if assigned(JSONItem) and (JSONItem is TPasJSONItemObject) then begin
  ParamsObject:=TPasJSONItemObject(JSONItem);
  for Index:=0 to ParamsObject.Count-1 do begin
   ValueItem:=ParamsObject.Values[Index];
   Values:=nil;
   if ValueItem is TPasJSONItemArray then begin
    SetLength(Values,Min(TPasJSONItemArray(ValueItem).Count,4));
    for ValueIndex:=0 to length(Values)-1 do begin
     Values[ValueIndex]:=TPasJSON.GetNumber(TPasJSONItemArray(ValueItem).Items[ValueIndex],0.0);
    end;
   end else if ValueItem is TPasJSONItemBoolean then begin
    SetLength(Values,1);
    if TPasJSONItemBoolean(ValueItem).Value then begin
     Values[0]:=1.0;
    end else begin
     Values[0]:=0.0;
    end;
   end else begin
    SetLength(Values,1);
    Values[0]:=TPasJSON.GetNumber(ValueItem,0.0);
   end;
   SetParam(ParamsObject.Keys[Index],Values);
  end;
 end;
end;

function TpvProceduralTextureDescription.SaveToJSON:TPasJSONItemObject;
var Index,ValueIndex:TpvSizeInt;
    OutputsArray,ValuesArray:TPasJSONItemArray;
    OutputObject,ParamsObject:TPasJSONItemObject;
begin
 result:=TPasJSONItemObject.Create;
 result.Add('name',TPasJSONItemString.Create(Name));
 result.Add('shader',TPasJSONItemString.Create(Source));
 result.Add('kind',TPasJSONItemString.Create(ProceduralTextureKindNames[Kind]));
 result.Add('width',TPasJSONItemNumber.Create(Width));
 result.Add('height',TPasJSONItemNumber.Create(Height));
 result.Add('layers',TPasJSONItemNumber.Create(Layers));
 OutputsArray:=TPasJSONItemArray.Create;
 for Index:=0 to length(Outputs)-1 do begin
  OutputObject:=TPasJSONItemObject.Create;
  OutputObject.Add('name',TPasJSONItemString.Create(Outputs[Index].Name));
  OutputObject.Add('format',TPasJSONItemString.Create(ProceduralTextureFormatNames[Outputs[Index].Format]));
  OutputObject.Add('normal',TPasJSONItemBoolean.Create(Outputs[Index].Normal));
  OutputsArray.Add(OutputObject);
 end;
 result.Add('outputs',OutputsArray);
 result.Add('mipmaps',TPasJSONItemBoolean.Create(MipMaps));
 result.Add('animated',TPasJSONItemBoolean.Create(UpdateMode=TpvProceduralTextureUpdateMode.Animated));
 result.Add('rate',TPasJSONItemNumber.Create(UpdateRate));
 result.Add('onlyWhenVisible',TPasJSONItemBoolean.Create(OnlyWhenVisible));
 case GenerationMode of
  TpvProceduralTextureGenerationMode.Immediate:begin
   result.Add('generation',TPasJSONItemString.Create('immediate'));
  end;
  TpvProceduralTextureGenerationMode.Deferred:begin
   result.Add('generation',TPasJSONItemString.Create('deferred'));
  end;
  else begin
  end;
 end;
 result.Add('seed',TPasJSONItemNumber.Create(Seed));
 if LinearFilter then begin
  result.Add('filter',TPasJSONItemString.Create('linear'));
 end else begin
  result.Add('filter',TPasJSONItemString.Create('nearest'));
 end;
 if RepeatMode then begin
  result.Add('wrap',TPasJSONItemString.Create('repeat'));
 end else begin
  result.Add('wrap',TPasJSONItemString.Create('clamp'));
 end;
 ParamsObject:=TPasJSONItemObject.Create;
 for Index:=0 to length(Params)-1 do begin
  ValuesArray:=TPasJSONItemArray.Create;
  for ValueIndex:=0 to Params[Index].Count-1 do begin
   ValuesArray.Add(TPasJSONItemNumber.Create(Params[Index].Values[ValueIndex]));
  end;
  ParamsObject.Add(Params[Index].Name,ValuesArray);
 end;
 result.Add('params',ParamsObject);
end;

function TpvProceduralTextureDescription.GetKey:TpvUTF8String;
var Index,ValueIndex:TpvSizeInt;
begin
 result:=Source+'|'+ProceduralTextureKindNames[Kind]+'|'+TpvUTF8String(IntToStr(Width))+'x'+TpvUTF8String(IntToStr(Height))+'x'+TpvUTF8String(IntToStr(Layers))+
         '|'+TpvUTF8String(IntToStr(ord(MipMaps)))+'|'+TpvUTF8String(IntToStr(ord(UpdateMode)))+'|'+ProceduralTextureFloatToString(UpdateRate)+
         '|'+TpvUTF8String(IntToStr(ord(OnlyWhenVisible)))+'|'+TpvUTF8String(IntToStr(Seed))+'|'+TpvUTF8String(IntToStr(ord(LinearFilter)))+
         '|'+TpvUTF8String(IntToStr(ord(RepeatMode)));
 for Index:=0 to length(Outputs)-1 do begin
  result:=result+'|o:'+Outputs[Index].Name+':'+ProceduralTextureFormatNames[Outputs[Index].Format]+':'+TpvUTF8String(IntToStr(ord(Outputs[Index].Normal)));
 end;
 for Index:=0 to length(Params)-1 do begin
  result:=result+'|p:'+Params[Index].Name;
  for ValueIndex:=0 to Params[Index].Count-1 do begin
   result:=result+':'+ProceduralTextureFloatToString(Params[Index].Values[ValueIndex]);
  end;
 end;
end;

{ TpvProceduralTextureMipPipeline }

constructor TpvProceduralTextureMipPipeline.Create(const aManager:TpvProceduralTextureManager;const aKind:TpvProceduralTextureKind;const aFormat:TpvProceduralTextureFormat;const aNormal:boolean);
var Source,ImageType,FormatName:TpvUTF8String;
    Words:TGUSLWords;
    SRGB,Is3D:boolean;
begin
 inherited Create;
 fManager:=aManager;

 SRGB:=aFormat=TpvProceduralTextureFormat.RGBA8SRGB;
 Is3D:=aKind=TpvProceduralTextureKind.Texture3D;
 FormatName:=ProceduralTextureFormatGUSLNames[aFormat];
 if Is3D then begin
  ImageType:='image3D';
 end else begin
  ImageType:='image2DArray';
 end;

 Source:='// The mip pipeline of PasVulkan.ProceduralTexture'#10+
         ImageType+'(0,0) readonly '+FormatName+' source;'#10+
         ImageType+'(0,1) writeonly '+FormatName+' destination;'#10+
         'push uint width;'#10+
         'push uint height;'#10+
         'push uint depth;'#10+
         'vec4 decode(vec4 c){'#10;
 if SRGB then begin
  Source:=Source+'  return vec4(mix(c.xyz / 12.92, pow((c.xyz + vec3(0.055)) / 1.055, vec3(2.4)), step(vec3(0.04045), c.xyz)), c.w);'#10;
 end else begin
  Source:=Source+'  return c;'#10;
 end;
 Source:=Source+'}'#10+
                'vec4 encode(vec4 c){'#10;
 if aNormal then begin
  Source:=Source+'  vec3 n = (c.xyz * 2.0) - vec3(1.0);'#10+
                 '  float l = length(n);'#10+
                 '  c.xyz = (l > 1e-6) ? (((n / l) * 0.5) + vec3(0.5)) : vec3(0.5, 0.5, 1.0);'#10;
 end;
 if SRGB then begin
  Source:=Source+'  c.xyz = clamp(c.xyz, vec3(0.0), vec3(1.0));'#10+
                 '  return vec4(mix(c.xyz * 12.92, (pow(c.xyz, vec3(1.0 / 2.4)) * 1.055) - vec3(0.055), step(vec3(0.0031308), c.xyz)), c.w);'#10;
 end else begin
  Source:=Source+'  return c;'#10;
 end;
 Source:=Source+'}'#10;
 if Is3D then begin
  Source:=Source+'vec4 fetch(ivec3 p, ivec3 size){'#10+
                 '  return decode(imageLoad(source, min(p, size - ivec3(1))));'#10+
                 '}'#10+
                 'kernel(4, 4, 4) void main(){'#10+
                 '  if((globalID.x >= width) || (globalID.y >= height) || (globalID.z >= depth)){'#10+
                 '    return;'#10+
                 '  }'#10+
                 '  ivec3 size = imageSize(source);'#10+
                 '  ivec3 p = ivec3(globalID) * 2;'#10+
                 '  vec4 sum = fetch(p, size) + fetch(p + ivec3(1, 0, 0), size) + fetch(p + ivec3(0, 1, 0), size) + fetch(p + ivec3(1, 1, 0), size) +'#10+
                 '             fetch(p + ivec3(0, 0, 1), size) + fetch(p + ivec3(1, 0, 1), size) + fetch(p + ivec3(0, 1, 1), size) + fetch(p + ivec3(1, 1, 1), size);'#10+
                 '  imageStore(destination, ivec3(globalID), encode(sum * 0.125));'#10+
                 '}'#10;
 end else begin
  Source:=Source+'vec4 fetch(ivec2 p, int layer, ivec2 size){'#10+
                 '  return decode(imageLoad(source, ivec3(min(p, size - ivec2(1)), layer)));'#10+
                 '}'#10+
                 'kernel(8, 8, 1) void main(){'#10+
                 '  if((globalID.x >= width) || (globalID.y >= height) || (globalID.z >= depth)){'#10+
                 '    return;'#10+
                 '  }'#10+
                 '  ivec2 size = imageSize(source).xy;'#10+
                 '  ivec2 p = ivec2(globalID.xy) * 2;'#10+
                 '  int layer = int(globalID.z);'#10+
                 '  vec4 sum = fetch(p, layer, size) + fetch(p + ivec2(1, 0), layer, size) + fetch(p + ivec2(0, 1), layer, size) + fetch(p + ivec2(1, 1), layer, size);'#10+
                 '  imageStore(destination, ivec3(ivec2(globalID.xy), layer), encode(sum * 0.25));'#10+
                 '}'#10;
 end;

 aManager.fCompilerLock.Acquire;
 try
  aManager.fCompiler.AutoParamPushLimit:=0;
  if not aManager.fCompiler.Compile(Source) then begin
   raise EpvProceduralTexture.Create('Mip pipeline: '+String(aManager.fCompiler.ErrorMessage));
  end;
  Words:=Copy(aManager.fCompiler.Words);
 finally
  aManager.fCompilerLock.Release;
 end;

 fShaderModule:=TpvVulkanShaderModule.Create(aManager.fDevice,Words[0],length(Words)*SizeOf(TpvUInt32));
 fShaderStage:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,fShaderModule,'main');

 fDescriptorSetLayout:=TpvVulkanDescriptorSetLayout.Create(aManager.fDevice);
 fDescriptorSetLayout.AddBinding(0,VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,1,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),[]);
 fDescriptorSetLayout.AddBinding(1,VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,1,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),[]);
 fDescriptorSetLayout.Initialize;

 fPipelineLayout:=TpvVulkanPipelineLayout.Create(aManager.fDevice);
 fPipelineLayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,3*SizeOf(TpvUInt32));
 fPipelineLayout.AddDescriptorSetLayout(fDescriptorSetLayout);
 fPipelineLayout.Initialize;

 fPipeline:=TpvVulkanComputePipeline.Create(aManager.fDevice,nil,0,fShaderStage,fPipelineLayout,nil,0);

end;

destructor TpvProceduralTextureMipPipeline.Destroy;
begin
 FreeAndNil(fPipeline);
 FreeAndNil(fPipelineLayout);
 FreeAndNil(fDescriptorSetLayout);
 FreeAndNil(fShaderStage);
 FreeAndNil(fShaderModule);
 inherited Destroy;
end;

{ TpvProceduralTexture }

constructor TpvProceduralTexture.Create(const aManager:TpvProceduralTextureManager;const aDescription:TpvProceduralTextureDescription);
begin
 inherited Create;
 fManager:=aManager;
 fDescription:=aDescription;
 fDescription.Outputs:=Copy(aDescription.Outputs);
 fDescription.Params:=Copy(aDescription.Params);
 if length(fDescription.Outputs)=0 then begin
  fDescription.AddOutput('color',TpvProceduralTextureFormat.RGBA8SRGB,false);
 end;
 if length(fDescription.Outputs)>ProceduralTextureMaxOutputs then begin
  SetLength(fDescription.Outputs,ProceduralTextureMaxOutputs);
 end;
 fKey:=fDescription.GetKey;
 fReferenceCounter:=0;
 fRegisteredNames:=nil;
 fOutputs:=nil;
 fParams:=nil;
 fFailed:=false;
 fErrorMessage:='';
 fUniformBuffer:=nil;
 fShaderModule:=nil;
 fShaderStage:=nil;
 fDescriptorSetLayout:=nil;
 fDescriptorPool:=nil;
 fDescriptorSet:=nil;
 fPipelineLayout:=nil;
 fPipeline:=nil;
 fMemorySize:=0;
 fResourcesCreated:=false;
 fLayoutsInitialized:=false;
 fNeedsGeneration:=false; // The first generation is asked for by the manager, at once or deferred, see Acquire
 fGenerated:=false;
 fLastGenerationTime:=-1e30;
 fLastUsedFrameIndex:=0;
 fUsageTracked:=false;
 fGenerationCount:=0;
 CreateImages;
 Compile(false);
end;

destructor TpvProceduralTexture.Destroy;
begin
 DestroyPipeline(false);
 DestroyImages;
 inherited Destroy;
end;

function TpvProceduralTexture.GetOutputTexture(const aIndex:TpvSizeInt):TpvVulkanTexture;
begin
 if (aIndex>=0) and (aIndex<length(fOutputs)) then begin
  result:=fOutputs[aIndex].Texture;
 end else begin
  result:=nil;
 end;
end;

function TpvProceduralTexture.GetCountOutputs:TpvSizeInt;
begin
 result:=length(fOutputs);
end;

function TpvProceduralTexture.GetCountParams:TpvSizeInt;
begin
 result:=length(fParams);
end;

function TpvProceduralTexture.GetParam(const aIndex:TpvSizeInt):PParam;
begin
 if (aIndex>=0) and (aIndex<length(fParams)) then begin
  result:=@fParams[aIndex];
 end else begin
  result:=nil;
 end;
end;

function TpvProceduralTexture.IndexOfOutput(const aName:TpvUTF8String):TpvSizeInt;
var Index:TpvSizeInt;
begin
 for Index:=0 to length(fOutputs)-1 do begin
  if fOutputs[Index].Description.Name=aName then begin
   result:=Index;
   exit;
  end;
 end;
 result:=-1;
end;

function TpvProceduralTexture.IndexOfParam(const aName:TpvUTF8String):TpvSizeInt;
var Index:TpvSizeInt;
begin
 for Index:=0 to length(fParams)-1 do begin
  if fParams[Index].Name=aName then begin
   result:=Index;
   exit;
  end;
 end;
 result:=-1;
end;

procedure TpvProceduralTexture.CreateImages;
var OutputIndex,LevelIndex,Shift:TpvSizeInt;
    Output:POutput;
    ImageType:TVkImageType;
    SampledViewType:TVkImageViewType;
    StorageViewType:TVkImageViewType;
    ImageFlags:TVkImageCreateFlags;
    ArrayLayers,Depth,TotalLayers:TpvInt32;
    MemoryRequirements:TVkMemoryRequirements;
    RequiresDedicatedAllocation,PrefersDedicatedAllocation:boolean;
    MemoryBlockFlags:TpvVulkanDeviceMemoryBlockFlags;
    Estimate:TVkDeviceSize;

 function EstimateSize(const aShift:TpvSizeInt):TVkDeviceSize;
 var Index:TpvSizeInt;
     w,h,l:TVkDeviceSize;
 begin
  w:=Max(1,fDescription.Width shr aShift);
  h:=Max(1,fDescription.Height shr aShift);
  case fDescription.Kind of
   TpvProceduralTextureKind.TextureCube:begin
    l:=6;
   end;
   TpvProceduralTextureKind.Texture3D:begin
    l:=Max(1,fDescription.Layers shr aShift);
   end;
   else begin
    l:=Max(1,fDescription.Layers);
   end;
  end;
  result:=0;
  for Index:=0 to length(fDescription.Outputs)-1 do begin
   inc(result,w*h*l*TVkDeviceSize(ProceduralTextureFormatTexelSizes[fDescription.Outputs[Index].Format]));
  end;
  if fDescription.MipMaps then begin
   result:=(result*4) div 3;
  end;
 end;

begin

 // The size: halved by the quality shift of the manager, and further until the texture fits into the memory budget
 Shift:=Max(0,fManager.fQualityShift);
 if fManager.fMemoryBudget>0 then begin
  repeat
   Estimate:=EstimateSize(Shift);
   if ((fManager.fMemoryUsed+Estimate)<=fManager.fMemoryBudget) or
      (((fDescription.Width shr Shift)<=1) and ((fDescription.Height shr Shift)<=1)) then begin
    break;
   end;
   inc(Shift);
  until false;
  if Shift>Max(0,fManager.fQualityShift) then begin
   fManager.Log('Procedural texture "'+fDescription.Name+'" made smaller by '+TpvUTF8String(IntToStr(Shift))+' halvings to fit into the memory budget');
  end;
 end;

 fWidth:=Max(1,fDescription.Width shr Shift);
 fHeight:=Max(1,fDescription.Height shr Shift);

 case fDescription.Kind of
  TpvProceduralTextureKind.Texture2D:begin
   ImageType:=VK_IMAGE_TYPE_2D;
   SampledViewType:=VK_IMAGE_VIEW_TYPE_2D;
   StorageViewType:=VK_IMAGE_VIEW_TYPE_2D_ARRAY;
   ImageFlags:=0;
   ArrayLayers:=1;
   Depth:=1;
   fLayers:=1;
  end;
  TpvProceduralTextureKind.Texture2DArray:begin
   ImageType:=VK_IMAGE_TYPE_2D;
   SampledViewType:=VK_IMAGE_VIEW_TYPE_2D_ARRAY;
   StorageViewType:=VK_IMAGE_VIEW_TYPE_2D_ARRAY;
   ImageFlags:=0;
   ArrayLayers:=Max(1,fDescription.Layers);
   Depth:=1;
   fLayers:=ArrayLayers;
  end;
  TpvProceduralTextureKind.TextureCube:begin
   ImageType:=VK_IMAGE_TYPE_2D;
   SampledViewType:=VK_IMAGE_VIEW_TYPE_CUBE;
   StorageViewType:=VK_IMAGE_VIEW_TYPE_2D_ARRAY;
   ImageFlags:=TVkImageCreateFlags(VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT);
   fHeight:=fWidth; // Cube faces are square
   ArrayLayers:=6;
   Depth:=1;
   fLayers:=6;
  end;
  else {TpvProceduralTextureKind.Texture3D:}begin
   ImageType:=VK_IMAGE_TYPE_3D;
   SampledViewType:=VK_IMAGE_VIEW_TYPE_3D;
   StorageViewType:=VK_IMAGE_VIEW_TYPE_3D;
   ImageFlags:=0;
   ArrayLayers:=1;
   Depth:=Max(1,fDescription.Layers shr Shift);
   fLayers:=Depth;
  end;
 end;

 if fDescription.MipMaps then begin
  if fDescription.Kind=TpvProceduralTextureKind.Texture3D then begin
   fCountMipMaps:=TpvInt32(IntLog2(TpvUInt32(Max(1,Max(Max(fWidth,fHeight),Depth)))))+1;
  end else begin
   fCountMipMaps:=TpvInt32(IntLog2(TpvUInt32(Max(1,Max(fWidth,fHeight)))))+1;
  end;
 end else begin
  fCountMipMaps:=1;
 end;

 TotalLayers:=ArrayLayers;

 SetLength(fOutputs,length(fDescription.Outputs));
 fMemorySize:=0;

 for OutputIndex:=0 to length(fOutputs)-1 do begin

  Output:=@fOutputs[OutputIndex];
  Output^.Description:=fDescription.Outputs[OutputIndex];
  Output^.Format:=ProceduralTextureFormatVulkanFormats[Output^.Description.Format];
  if Output^.Description.Format=TpvProceduralTextureFormat.RGBA8SRGB then begin
   Output^.SRGBFormat:=VK_FORMAT_R8G8B8A8_SRGB;
  end else begin
   Output^.SRGBFormat:=VK_FORMAT_UNDEFINED;
  end;

  // Written through storage views of the plain format and sampled, for an sRGB output, through a view of the sRGB
  // format, which the mutable format allows
  Output^.Image:=TpvVulkanImage.Create(fManager.fDevice,
                                       ImageFlags or TVkImageCreateFlags(IfThen(Output^.SRGBFormat<>VK_FORMAT_UNDEFINED,TpvInt32(VK_IMAGE_CREATE_MUTABLE_FORMAT_BIT),0)),
                                       ImageType,
                                       Output^.Format,
                                       fWidth,
                                       fHeight,
                                       Depth,
                                       fCountMipMaps,
                                       ArrayLayers,
                                       VK_SAMPLE_COUNT_1_BIT,
                                       VK_IMAGE_TILING_OPTIMAL,
                                       TVkImageUsageFlags(VK_IMAGE_USAGE_STORAGE_BIT) or TVkImageUsageFlags(VK_IMAGE_USAGE_SAMPLED_BIT) or
                                       TVkImageUsageFlags(VK_IMAGE_USAGE_TRANSFER_SRC_BIT) or TVkImageUsageFlags(VK_IMAGE_USAGE_TRANSFER_DST_BIT),
                                       VK_SHARING_MODE_EXCLUSIVE,
                                       0,
                                       nil,
                                       VK_IMAGE_LAYOUT_UNDEFINED,
                                       Output^.SRGBFormat);
  fManager.fDevice.DebugUtils.SetObjectName(Output^.Image.Handle,VK_OBJECT_TYPE_IMAGE,'TpvProceduralTexture["'+fDescription.Name+'"].'+Output^.Description.Name);

  MemoryRequirements:=fManager.fDevice.MemoryManager.GetImageMemoryRequirements(Output^.Image.Handle,RequiresDedicatedAllocation,PrefersDedicatedAllocation);
  MemoryBlockFlags:=[];
  if RequiresDedicatedAllocation or PrefersDedicatedAllocation then begin
   Include(MemoryBlockFlags,TpvVulkanDeviceMemoryBlockFlag.DedicatedAllocation);
  end;
  Output^.MemoryBlock:=fManager.fDevice.MemoryManager.AllocateMemoryBlock(MemoryBlockFlags,
                                                                         MemoryRequirements.size,
                                                                         MemoryRequirements.alignment,
                                                                         MemoryRequirements.memoryTypeBits,
                                                                         TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT),
                                                                         0,
                                                                         0,
                                                                         0,
                                                                         0,
                                                                         0,
                                                                         0,
                                                                         0,
                                                                         TpvVulkanDeviceMemoryAllocationType.ImageOptimal,
                                                                         @Output^.Image.Handle,
                                                                         pvAllocationGroupIDScene3DTexture,
                                                                         'TpvProceduralTexture["'+fDescription.Name+'"].'+Output^.Description.Name);
  if not assigned(Output^.MemoryBlock) then begin
   raise EpvVulkanMemoryAllocationException.Create('Memory for a procedural texture couldn''t be allocated!');
  end;
  inc(fMemorySize,MemoryRequirements.size);

  VulkanCheckResult(fManager.fDevice.Commands.BindImageMemory(fManager.fDevice.Handle,
                                                              Output^.Image.Handle,
                                                              Output^.MemoryBlock.MemoryChunk.Handle,
                                                              Output^.MemoryBlock.Offset));

  Output^.SampledView:=TpvVulkanImageView.Create(fManager.fDevice,
                                                 Output^.Image,
                                                 SampledViewType,
                                                 Output^.Format,
                                                 VK_COMPONENT_SWIZZLE_IDENTITY,
                                                 VK_COMPONENT_SWIZZLE_IDENTITY,
                                                 VK_COMPONENT_SWIZZLE_IDENTITY,
                                                 VK_COMPONENT_SWIZZLE_IDENTITY,
                                                 TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT),
                                                 0,
                                                 fCountMipMaps,
                                                 0,
                                                 TotalLayers);

  if Output^.SRGBFormat<>VK_FORMAT_UNDEFINED then begin
   Output^.SRGBView:=TpvVulkanImageView.Create(fManager.fDevice,
                                               Output^.Image,
                                               SampledViewType,
                                               Output^.SRGBFormat,
                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                               TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT),
                                               0,
                                               fCountMipMaps,
                                               0,
                                               TotalLayers,
                                               true, // No storage on the sRGB view, which no sRGB format supports
                                               TVkImageUsageFlags(VK_IMAGE_USAGE_SAMPLED_BIT) or TVkImageUsageFlags(VK_IMAGE_USAGE_TRANSFER_SRC_BIT) or TVkImageUsageFlags(VK_IMAGE_USAGE_TRANSFER_DST_BIT));
  end else begin
   Output^.SRGBView:=nil;
  end;

  SetLength(Output^.StorageViews,fCountMipMaps);
  for LevelIndex:=0 to fCountMipMaps-1 do begin
   Output^.StorageViews[LevelIndex]:=TpvVulkanImageView.Create(fManager.fDevice,
                                                               Output^.Image,
                                                               StorageViewType,
                                                               Output^.Format,
                                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                                               VK_COMPONENT_SWIZZLE_IDENTITY,
                                                               TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT),
                                                               LevelIndex,
                                                               1,
                                                               0,
                                                               TotalLayers);
  end;

  // The texture as the rest of the engine sees it; the images and views stay owned by this object, which holds a
  // reference of its own, so that the texture outlives whoever else refers to it and releases it before
  Output^.Texture:=TpvVulkanTexture.Create(fManager.fDevice,true);
  Output^.Texture.IncRef;
  Output^.Texture.Name:='TpvProceduralTexture["'+fDescription.Name+'"].'+Output^.Description.Name;
  Output^.Texture.Image:=Output^.Image;
  Output^.Texture.ImageView:=Output^.SampledView;
  Output^.Texture.SRGBImageView:=Output^.SRGBView;
  Output^.Texture.Format:=Output^.Format;
  Output^.Texture.SRGBFormat:=Output^.SRGBFormat;
  Output^.Texture.ImageLayout:=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
  Output^.Texture.Width:=fWidth;
  Output^.Texture.Height:=fHeight;
  Output^.Texture.Depth:=Depth;
  if fDescription.Kind=TpvProceduralTextureKind.TextureCube then begin
   Output^.Texture.CountFaces:=6;
   Output^.Texture.CountArrayLayers:=1;
  end else begin
   Output^.Texture.CountFaces:=1;
   Output^.Texture.CountArrayLayers:=ArrayLayers;
  end;
  Output^.Texture.TotalCountArrayLayers:=TotalLayers;
  Output^.Texture.CountMipMaps:=fCountMipMaps;
  Output^.Texture.ExternalSampler:=true;
  Output^.Texture.Sampler:=fManager.GetSampler(fDescription.LinearFilter,fDescription.RepeatMode);
  Output^.Texture.UpdateDescriptorImageInfo;

  if fDescription.MipMaps and (fCountMipMaps>1) then begin
   Output^.MipPipeline:=fManager.GetMipPipeline(fDescription.Kind,Output^.Description.Format,Output^.Description.Normal);
  end else begin
   Output^.MipPipeline:=nil;
  end;

 end;

 inc(fManager.fMemoryUsed,fMemorySize);

 // The descriptor sets of the mip chain, one for every level below the first of every output, and those of the
 // generation itself: the current one and a few of shaders compiled anew which frames in flight may still use
 fDescriptorPool:=TpvVulkanDescriptorPool.Create(fManager.fDevice,
                                                 TVkDescriptorPoolCreateFlags(VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT),
                                                 (length(fOutputs)*(fCountMipMaps-1))+ProceduralTextureMaxGenerationSets);
 fDescriptorPool.AddDescriptorPoolSize(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,(length(fOutputs)*(fCountMipMaps-1)*2)+(ProceduralTextureMaxOutputs*ProceduralTextureMaxGenerationSets));
 fDescriptorPool.AddDescriptorPoolSize(VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,ProceduralTextureMaxGenerationSets);
 fDescriptorPool.Initialize;

 for OutputIndex:=0 to length(fOutputs)-1 do begin
  Output:=@fOutputs[OutputIndex];
  if assigned(Output^.MipPipeline) then begin
   SetLength(Output^.MipDescriptorSets,fCountMipMaps-1);
   for LevelIndex:=1 to fCountMipMaps-1 do begin
    Output^.MipDescriptorSets[LevelIndex-1]:=TpvVulkanDescriptorSet.Create(fDescriptorPool,TpvProceduralTextureMipPipeline(Output^.MipPipeline).fDescriptorSetLayout);
    Output^.MipDescriptorSets[LevelIndex-1].WriteToDescriptorSet(0,0,1,TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE),
                                                                 [TVkDescriptorImageInfo.Create(VK_NULL_HANDLE,Output^.StorageViews[LevelIndex-1].Handle,VK_IMAGE_LAYOUT_GENERAL)],[],[],false);
    Output^.MipDescriptorSets[LevelIndex-1].WriteToDescriptorSet(1,0,1,TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE),
                                                                 [TVkDescriptorImageInfo.Create(VK_NULL_HANDLE,Output^.StorageViews[LevelIndex].Handle,VK_IMAGE_LAYOUT_GENERAL)],[],[],false);
    Output^.MipDescriptorSets[LevelIndex-1].Flush;
   end;
  end else begin
   Output^.MipDescriptorSets:=nil;
  end;
 end;

 fResourcesCreated:=true;
 fLayoutsInitialized:=false;

end;

procedure TpvProceduralTexture.DestroyImages;
var OutputIndex,LevelIndex:TpvSizeInt;
    Output:POutput;
begin
 for OutputIndex:=0 to length(fOutputs)-1 do begin
  Output:=@fOutputs[OutputIndex];
  for LevelIndex:=0 to length(Output^.MipDescriptorSets)-1 do begin
   FreeAndNil(Output^.MipDescriptorSets[LevelIndex]);
  end;
  Output^.MipDescriptorSets:=nil;
  if assigned(Output^.Texture) then begin
   // The texture does not own the images and views, which go below
   Output^.Texture.Image:=nil;
   Output^.Texture.ImageView:=nil;
   Output^.Texture.SRGBImageView:=nil;
   Output^.Texture.Sampler:=nil;
   TpvReferenceCountedObject.DecRefOrFreeAndNil(Output^.Texture);
  end;
  for LevelIndex:=0 to length(Output^.StorageViews)-1 do begin
   FreeAndNil(Output^.StorageViews[LevelIndex]);
  end;
  Output^.StorageViews:=nil;
  FreeAndNil(Output^.SRGBView);
  FreeAndNil(Output^.SampledView);
  FreeAndNil(Output^.Image);
  if assigned(Output^.MemoryBlock) then begin
   fManager.fDevice.MemoryManager.FreeMemoryBlock(Output^.MemoryBlock);
   Output^.MemoryBlock:=nil;
  end;
 end;
 fOutputs:=nil;
 FreeAndNil(fDescriptorSet);
 FreeAndNil(fDescriptorPool);
 if fManager.fMemoryUsed>=fMemorySize then begin
  dec(fManager.fMemoryUsed,fMemorySize);
 end else begin
  fManager.fMemoryUsed:=0;
 end;
 fMemorySize:=0;
 fResourcesCreated:=false;
end;

procedure TpvProceduralTexture.Compile(const aRequestGeneration:boolean);
var Source,UserSource,Line:TpvUTF8String;
    ImageType:TpvUTF8String;
    OutputIndex,Index,DependencyIndex,OldIndex,ValueIndex:TpvSizeInt;
    Is3D,OK:boolean;
    Words:TGUSLWords;
    Reflection:TGUSLReflection;
    OldParams:TParams;
    Param:PParam;
    Info:TGUSLParamInfo;
    TypeName:TpvUTF8String;
begin

 Is3D:=fDescription.Kind=TpvProceduralTextureKind.Texture3D;
 if Is3D then begin
  ImageType:='image3D';
 end else begin
  ImageType:='image2DArray';
 end;

 // The entry point around the generate function of the shader, for the kind and the outputs of this texture
 Source:='// The entry point of a procedural texture of PasVulkan.ProceduralTexture'#10+
         'import pasvulkan_texture;'#10+
         'import '+ProceduralTextureUserModuleName+';'#10;
 for OutputIndex:=0 to length(fOutputs)-1 do begin
  Source:=Source+ImageType+'(0,'+TpvUTF8String(IntToStr(OutputIndex))+') writeonly '+ProceduralTextureFormatGUSLNames[fOutputs[OutputIndex].Description.Format]+' pasvulkanTextureOutput'+TpvUTF8String(IntToStr(OutputIndex))+';'#10;
 end;
 Source:=Source+
         'push uint pasvulkanTextureWidth;'#10+
         'push uint pasvulkanTextureHeight;'#10+
         'push uint pasvulkanTextureLayers;'#10+
         'push float pasvulkanTextureTime;'#10+
         'push uint pasvulkanTextureFrame;'#10+
         'push uint pasvulkanTextureSeed;'#10+
         'vec3 pasvulkanTextureEncodeSRGB(vec3 c){'#10+
         '  c = clamp(c, vec3(0.0), vec3(1.0));'#10+
         '  return mix(c * 12.92, (pow(c, vec3(1.0 / 2.4)) * 1.055) - vec3(0.055), step(vec3(0.0031308), c));'#10+
         '}'#10+
         'kernel(8, 8, 1) void main(){'#10+
         '  if((globalID.x >= pasvulkanTextureWidth) || (globalID.y >= pasvulkanTextureHeight) || (globalID.z >= pasvulkanTextureLayers)){'#10+
         '    return;'#10+
         '  }'#10+
         '  TextureContext ctx;'#10+
         '  ctx.texel = ivec2(globalID.xy);'#10+
         '  ctx.size = ivec2(int(pasvulkanTextureWidth), int(pasvulkanTextureHeight));'#10+
         '  ctx.texelSize = vec2(1.0) / vec2(float(pasvulkanTextureWidth), float(pasvulkanTextureHeight));'#10+
         '  ctx.uv = (vec2(globalID.xy) + vec2(0.5)) * ctx.texelSize;'#10+
         '  ctx.layer = globalID.z;'#10+
         '  ctx.layerCount = pasvulkanTextureLayers;'#10;
 if fDescription.Kind=TpvProceduralTextureKind.TextureCube then begin
  // The direction of the texel in the cube map, by the face order and orientation of Vulkan
  Source:=Source+
          '  vec2 st = (ctx.uv * 2.0) - vec2(1.0);'#10+
          '  vec3 direction;'#10+
          '  if(globalID.z == 0u){'#10+
          '    direction = vec3(1.0, -st.y, -st.x);'#10+
          '  }else if(globalID.z == 1u){'#10+
          '    direction = vec3(-1.0, -st.y, st.x);'#10+
          '  }else if(globalID.z == 2u){'#10+
          '    direction = vec3(st.x, 1.0, st.y);'#10+
          '  }else if(globalID.z == 3u){'#10+
          '    direction = vec3(st.x, -1.0, -st.y);'#10+
          '  }else if(globalID.z == 4u){'#10+
          '    direction = vec3(st.x, -st.y, 1.0);'#10+
          '  }else{'#10+
          '    direction = vec3(-st.x, -st.y, -1.0);'#10+
          '  }'#10+
          '  ctx.position = normalize(direction);'#10;
 end else begin
  Source:=Source+
          '  ctx.position = vec3(ctx.uv, (float(globalID.z) + 0.5) / float(pasvulkanTextureLayers));'#10;
 end;
 Source:=Source+
         '  ctx.seed = pasvulkanTextureSeed;'#10+
         '  ctx.time = pasvulkanTextureTime;'#10+
         '  ctx.frame = pasvulkanTextureFrame;'#10+
         '  TextureOutput result;'#10+
         '  result.values[0] = vec4(0.0);'#10+
         '  result.values[1] = vec4(0.0);'#10+
         '  result.values[2] = vec4(0.0);'#10+
         '  result.values[3] = vec4(0.0);'#10+
         '  generate(ctx, result);'#10;
 for OutputIndex:=0 to length(fOutputs)-1 do begin
  if Is3D then begin
   Line:='ivec3(globalID)';
  end else begin
   Line:='ivec3(ctx.texel, int(globalID.z))';
  end;
  if fOutputs[OutputIndex].Description.Format=TpvProceduralTextureFormat.RGBA8SRGB then begin
   Source:=Source+'  imageStore(pasvulkanTextureOutput'+TpvUTF8String(IntToStr(OutputIndex))+', '+Line+', vec4(pasvulkanTextureEncodeSRGB(result.values['+TpvUTF8String(IntToStr(OutputIndex))+'].xyz), result.values['+TpvUTF8String(IntToStr(OutputIndex))+'].w));'#10;
  end else begin
   Source:=Source+'  imageStore(pasvulkanTextureOutput'+TpvUTF8String(IntToStr(OutputIndex))+', '+Line+', result.values['+TpvUTF8String(IntToStr(OutputIndex))+']);'#10;
  end;
 end;
 Source:=Source+'}'#10;

 // The shader of the description, or the checkerboard of the error module where it cannot be loaded or compiled
 fFailed:=false;
 fErrorMessage:='';
 if not fManager.LoadSourceByName(fDescription.Source,UserSource) then begin
  fFailed:=true;
  fErrorMessage:='The shader "'+fDescription.Source+'" was not found';
 end;

 OK:=false;
 Words:=nil;
 Reflection:=nil;
 fManager.fCompilerLock.Acquire;
 try
  fManager.fCompiler.AutoParamPushLimit:=fManager.fMaxPushConstantsSize;
  if not fFailed then begin
   fManager.fCompileUserSource:=UserSource;
   fManager.fCompileDependencies.Clear;
   fManager.fCompileDependencies.Add(String(fDescription.Source));
   OK:=fManager.fCompiler.Compile(Source);
   if not OK then begin
    fFailed:=true;
    fErrorMessage:=TpvUTF8String(fManager.fCompiler.ErrorModule)+':'+TpvUTF8String(IntToStr(fManager.fCompiler.ErrorLine))+':'+TpvUTF8String(IntToStr(fManager.fCompiler.ErrorColumn))+': '+TpvUTF8String(fManager.fCompiler.ErrorMessage);
   end;
  end;
  // What the shader depended on, for the hot reload; also for a failed shader, so that its correction is noticed
  SetLength(fDependencies,fManager.fCompileDependencies.Count);
  SetLength(fDependencyHashes,fManager.fCompileDependencies.Count);
  for DependencyIndex:=0 to fManager.fCompileDependencies.Count-1 do begin
   fDependencies[DependencyIndex]:=TpvUTF8String(fManager.fCompileDependencies[DependencyIndex]);
   if fManager.LoadSourceByName(fDependencies[DependencyIndex],Line) then begin
    fDependencyHashes[DependencyIndex]:=ProceduralTextureHashString(Line);
   end else begin
    fDependencyHashes[DependencyIndex]:=0;
   end;
  end;
  if fFailed then begin
   fManager.Log('Procedural texture "'+fDescription.Name+'": '+fErrorMessage);
   TpvProceduralTextureManager.GetEngineModuleSource(ProceduralTextureErrorModuleName,UserSource);
   fManager.fCompileUserSource:=UserSource;
   OK:=fManager.fCompiler.Compile(Source);
   if not OK then begin
    raise EpvProceduralTexture.Create('Procedural texture error shader: '+String(fManager.fCompiler.ErrorMessage));
   end;
  end;
  Words:=Copy(fManager.fCompiler.Words);
  Reflection:=fManager.fCompiler.Reflection;

  // The params of the shader, keeping the values of the params of the same name from before, which a reloaded shader
  // thus keeps, then the values of the description on top
  OldParams:=fParams;
  fParams:=nil;
  SetLength(fParams,length(Reflection.Params));
  for Index:=0 to length(Reflection.Params)-1 do begin
   Info:=Reflection.Params[Index];
   Param:=@fParams[Index];
   Param^.Name:=TpvUTF8String(Info.Name);
   Param^.TypeName:=TpvUTF8String(Info.TypeName);
   TypeName:=Param^.TypeName;
   if (TypeName='bool') or (copy(TypeName,1,4)='bvec') then begin
    Param^.Kind:=TParamKind.Bool;
   end else if (TypeName='uint') or (copy(TypeName,1,4)='uvec') then begin
    Param^.Kind:=TParamKind.UInt;
   end else if (TypeName='int') or (copy(TypeName,1,4)='ivec') then begin
    Param^.Kind:=TParamKind.Int;
   end else begin
    Param^.Kind:=TParamKind.Float;
   end;
   Param^.Components:=Max(1,Min(4,Info.Components));
   Param^.Minimum:=Info.Minimum;
   Param^.Maximum:=Info.Maximum;
   Param^.Color:=Info.Color;
   for ValueIndex:=0 to 3 do begin
    Param^.Defaults[ValueIndex]:=Info.Defaults[ValueIndex];
    Param^.Values[ValueIndex]:=Info.Defaults[ValueIndex];
   end;
   Param^.InPushConstants:=Info.PushConstantIndex>=0;
   Param^.Offset:=Info.Offset;
   for OldIndex:=0 to length(OldParams)-1 do begin
    if (OldParams[OldIndex].Name=Param^.Name) and (OldParams[OldIndex].TypeName=Param^.TypeName) then begin
     for ValueIndex:=0 to 3 do begin
      Param^.Values[ValueIndex]:=OldParams[OldIndex].Values[ValueIndex];
     end;
     break;
    end;
   end;
   if length(OldParams)=0 then begin
    for OldIndex:=0 to length(fDescription.Params)-1 do begin
     if fDescription.Params[OldIndex].Name=Param^.Name then begin
      for ValueIndex:=0 to Min(fDescription.Params[OldIndex].Count,Param^.Components)-1 do begin
       Param^.Values[ValueIndex]:=fDescription.Params[OldIndex].Values[ValueIndex];
      end;
      break;
     end;
    end;
   end;
  end;

  // The pipeline of a texture which has been generated before may still be in use by a frame in flight
  DestroyPipeline(fGenerated);
  CreatePipeline(Words,Reflection);

 finally
  fManager.fCompilerLock.Release;
 end;

 WriteParamValues;
 if aRequestGeneration then begin
  fNeedsGeneration:=true;
 end;

end;

procedure TpvProceduralTexture.CreatePipeline(const aWords:TGUSLWords;const aReflection:TGUSLReflection);
var Index,OutputIndex:TpvSizeInt;
    Binding:TGUSLBindingInfo;
begin

 fPushConstantSize:=Max(0,aReflection.PushConstantSize);
 SetLength(fPushData,fPushConstantSize);
 if fPushConstantSize>0 then begin
  FillChar(fPushData[0],fPushConstantSize,#0);
 end;
 fPushOffsetWidth:=-1;
 fPushOffsetHeight:=-1;
 fPushOffsetLayers:=-1;
 fPushOffsetTime:=-1;
 fPushOffsetFrame:=-1;
 fPushOffsetSeed:=-1;
 for Index:=0 to length(aReflection.PushConstants)-1 do begin
  if aReflection.PushConstants[Index].Name='pasvulkanTextureWidth' then begin
   fPushOffsetWidth:=aReflection.PushConstants[Index].Offset;
  end else if aReflection.PushConstants[Index].Name='pasvulkanTextureHeight' then begin
   fPushOffsetHeight:=aReflection.PushConstants[Index].Offset;
  end else if aReflection.PushConstants[Index].Name='pasvulkanTextureLayers' then begin
   fPushOffsetLayers:=aReflection.PushConstants[Index].Offset;
  end else if aReflection.PushConstants[Index].Name='pasvulkanTextureTime' then begin
   fPushOffsetTime:=aReflection.PushConstants[Index].Offset;
  end else if aReflection.PushConstants[Index].Name='pasvulkanTextureFrame' then begin
   fPushOffsetFrame:=aReflection.PushConstants[Index].Offset;
  end else if aReflection.PushConstants[Index].Name='pasvulkanTextureSeed' then begin
   fPushOffsetSeed:=aReflection.PushConstants[Index].Offset;
  end;
 end;

 fShaderModule:=TpvVulkanShaderModule.Create(fManager.fDevice,aWords[0],length(aWords)*SizeOf(TpvUInt32));
 fShaderStage:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,fShaderModule,'main');

 // The outputs at the bindings the entry point gives them, and the uniform buffer of the params where GUSL put the params
 // there instead of into the push constants
 fUniformBinding:=-1;
 fUniformSize:=0;
 fDescriptorSetLayout:=TpvVulkanDescriptorSetLayout.Create(fManager.fDevice);
 for Index:=0 to length(aReflection.Bindings)-1 do begin
  Binding:=aReflection.Bindings[Index];
  case Binding.Kind of
   TGUSLBindingKind.StorageImage:begin
    fDescriptorSetLayout.AddBinding(Binding.Binding,VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,1,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),[]);
   end;
   TGUSLBindingKind.UniformBuffer:begin
    fDescriptorSetLayout.AddBinding(Binding.Binding,VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,1,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),[]);
    fUniformBinding:=Binding.Binding;
    fUniformSize:=Binding.Block.Size;
   end;
   else begin
    raise EpvProceduralTexture.Create('Procedural texture "'+String(fDescription.Name)+'": the resource "'+String(Binding.Name)+'" is not supported; a texture shader has no resources of its own');
   end;
  end;
 end;
 fDescriptorSetLayout.Initialize;

 if fUniformBinding>=0 then begin
  fUniformSize:=Max(16,(fUniformSize+15) and not 15);
  SetLength(fUniformData,fUniformSize);
  FillChar(fUniformData[0],fUniformSize,#0);
  fUniformBuffer:=TpvVulkanBuffer.Create(fManager.fDevice,
                                         fUniformSize,
                                         TVkBufferUsageFlags(VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT) or TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_DST_BIT),
                                         TVkSharingMode(VK_SHARING_MODE_EXCLUSIVE),
                                         [],
                                         TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT),
                                         0,
                                         0,
                                         0,
                                         0,
                                         0,
                                         0,
                                         0,
                                         [],
                                         0,
                                         pvAllocationGroupIDScene3DTexture,
                                         'TpvProceduralTexture["'+fDescription.Name+'"].Params');
 end else begin
  fUniformData:=nil;
 end;

 fPipelineLayout:=TpvVulkanPipelineLayout.Create(fManager.fDevice);
 if fPushConstantSize>0 then begin
  fPipelineLayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,fPushConstantSize);
 end;
 fPipelineLayout.AddDescriptorSetLayout(fDescriptorSetLayout);
 fPipelineLayout.Initialize;

 fPipeline:=TpvVulkanComputePipeline.Create(fManager.fDevice,nil,0,fShaderStage,fPipelineLayout,nil,0);

 fDescriptorSet:=TpvVulkanDescriptorSet.Create(fDescriptorPool,fDescriptorSetLayout);
 for OutputIndex:=0 to length(fOutputs)-1 do begin
  fDescriptorSet.WriteToDescriptorSet(OutputIndex,0,1,TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE),
                                      [TVkDescriptorImageInfo.Create(VK_NULL_HANDLE,fOutputs[OutputIndex].StorageViews[0].Handle,VK_IMAGE_LAYOUT_GENERAL)],[],[],false);
 end;
 if fUniformBinding>=0 then begin
  fDescriptorSet.WriteToDescriptorSet(fUniformBinding,0,1,TVkDescriptorType(VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER),[],[fUniformBuffer.DescriptorBufferInfo],[],false);
 end;
 fDescriptorSet.Flush;

end;

procedure TpvProceduralTexture.DestroyPipeline(const aDeferred:boolean);
var Garbage:TpvProceduralTexturePipelineGarbage;
begin
 if aDeferred and assigned(fPipeline) then begin
  Garbage:=TpvProceduralTexturePipelineGarbage.Create;
  Garbage.ShaderModule:=fShaderModule;
  Garbage.ShaderStage:=fShaderStage;
  Garbage.DescriptorSetLayout:=fDescriptorSetLayout;
  Garbage.DescriptorSet:=fDescriptorSet;
  Garbage.PipelineLayout:=fPipelineLayout;
  Garbage.Pipeline:=fPipeline;
  Garbage.UniformBuffer:=fUniformBuffer;
  fShaderModule:=nil;
  fShaderStage:=nil;
  fDescriptorSetLayout:=nil;
  fDescriptorSet:=nil;
  fPipelineLayout:=nil;
  fPipeline:=nil;
  fUniformBuffer:=nil;
  fManager.DeferFree(Garbage);
 end else begin
  FreeAndNil(fDescriptorSet);
  FreeAndNil(fPipeline);
  FreeAndNil(fPipelineLayout);
  FreeAndNil(fDescriptorSetLayout);
  FreeAndNil(fUniformBuffer);
  FreeAndNil(fShaderStage);
  FreeAndNil(fShaderModule);
 end;
end;

procedure TpvProceduralTexture.WriteParamValues;
var Index,ValueIndex:TpvSizeInt;
    Param:PParam;
    Target:PpvUInt8;
    Size:TpvSizeInt;
    FloatValue:TpvFloat;
    IntValue:TpvInt32;
    UIntValue:TpvUInt32;
begin
 for Index:=0 to length(fParams)-1 do begin
  Param:=@fParams[Index];
  if Param^.InPushConstants then begin
   Size:=length(fPushData);
   if Size<=0 then begin
    continue;
   end;
   Target:=@fPushData[0];
  end else begin
   Size:=length(fUniformData);
   if Size<=0 then begin
    continue;
   end;
   Target:=@fUniformData[0];
  end;
  for ValueIndex:=0 to Param^.Components-1 do begin
   if (Param^.Offset+((ValueIndex+1)*4))>Size then begin
    break;
   end;
   case Param^.Kind of
    TParamKind.Float:begin
     FloatValue:=Param^.Values[ValueIndex];
     Move(FloatValue,PpvUInt8Array(Target)^[Param^.Offset+(ValueIndex*4)],4);
    end;
    TParamKind.Int:begin
     IntValue:=round(Param^.Values[ValueIndex]);
     Move(IntValue,PpvUInt8Array(Target)^[Param^.Offset+(ValueIndex*4)],4);
    end;
    else {TParamKind.UInt,TParamKind.Bool:}begin
     if Param^.Kind=TParamKind.Bool then begin
      UIntValue:=ord(Param^.Values[ValueIndex]<>0.0);
     end else begin
      UIntValue:=TpvUInt32(Max(0,round(Param^.Values[ValueIndex])));
     end;
     Move(UIntValue,PpvUInt8Array(Target)^[Param^.Offset+(ValueIndex*4)],4);
    end;
   end;
  end;
 end;
end;

function TpvProceduralTexture.SetParam(const aName:TpvUTF8String;const aValues:array of TpvDouble):boolean;
var Index,ValueIndex:TpvSizeInt;
begin
 // Under the lock of the manager, since Update may just copy the values into a command buffer on another thread
 fManager.fLock.Acquire;
 try
  Index:=IndexOfParam(aName);
  result:=Index>=0;
  if result then begin
   for ValueIndex:=0 to Min(length(aValues),fParams[Index].Components)-1 do begin
    fParams[Index].Values[ValueIndex]:=aValues[ValueIndex];
   end;
   WriteParamValues;
  end;
 finally
  fManager.fLock.Release;
 end;
 if result then begin
  Regenerate;
 end;
end;

procedure TpvProceduralTexture.SetSeed(const aSeed:TpvUInt32);
begin
 if fDescription.Seed<>aSeed then begin
  fDescription.Seed:=aSeed;
  Regenerate;
 end;
end;

procedure TpvProceduralTexture.MarkUsed(const aFrameIndex:TpvInt64);
begin
 fUsageTracked:=true;
 if fLastUsedFrameIndex<aFrameIndex then begin
  fLastUsedFrameIndex:=aFrameIndex;
 end;
end;

procedure TpvProceduralTexture.EnableUsageTracking;
begin
 if not fUsageTracked then begin
  // The frames until the first report still count, so that a texture which is shown right away does not wait a frame
  fLastUsedFrameIndex:=fManager.fFrameCounter;
  fUsageTracked:=true;
 end;
end;

procedure TpvProceduralTexture.Regenerate;
var Mode:TpvProceduralTextureGenerationMode;
begin
 fNeedsGeneration:=true;
 Mode:=fDescription.GenerationMode;
 if Mode=TpvProceduralTextureGenerationMode.Default then begin
  Mode:=fManager.fDefaultGenerationMode;
 end;
 if Mode=TpvProceduralTextureGenerationMode.Immediate then begin
  fManager.GenerateNow(self);
 end;
end;

procedure TpvProceduralTexture.RecordGeneration(const aCommandBuffer:TpvVulkanCommandBuffer;const aTime:TpvDouble;const aFrame:TpvUInt64);
var OutputIndex,LevelIndex:TpvSizeInt;
    ImageMemoryBarriers:array[0..ProceduralTextureMaxOutputs-1] of TVkImageMemoryBarrier;
    BufferMemoryBarrier:TVkBufferMemoryBarrier;
    FloatValue:TpvFloat;
    UIntValue:TpvUInt32;
    MipPipeline:TpvProceduralTextureMipPipeline;
    MipWidth,MipHeight,MipDepth:TpvUInt32;
    MipPush:array[0..2] of TpvUInt32;
    DescriptorSetHandle:TVkDescriptorSet;
    Is3D:boolean;

 procedure SetPush(const aOffset:TpvInt32;const aValue;const aSize:TpvInt32);
 begin
  if (aOffset>=0) and ((aOffset+aSize)<=length(fPushData)) then begin
   Move(aValue,fPushData[aOffset],aSize);
  end;
 end;

 procedure SetBarrier(const aIndex:TpvSizeInt;const aImage:TVkImage;const aOldLayout,aNewLayout:TVkImageLayout;const aSrcAccess,aDstAccess:TVkAccessFlags;const aBaseLevel,aCountLevels:TpvUInt32);
 begin
  FillChar(ImageMemoryBarriers[aIndex],SizeOf(TVkImageMemoryBarrier),#0);
  ImageMemoryBarriers[aIndex].sType:=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
  ImageMemoryBarriers[aIndex].srcAccessMask:=aSrcAccess;
  ImageMemoryBarriers[aIndex].dstAccessMask:=aDstAccess;
  ImageMemoryBarriers[aIndex].oldLayout:=aOldLayout;
  ImageMemoryBarriers[aIndex].newLayout:=aNewLayout;
  ImageMemoryBarriers[aIndex].srcQueueFamilyIndex:=VK_QUEUE_FAMILY_IGNORED;
  ImageMemoryBarriers[aIndex].dstQueueFamilyIndex:=VK_QUEUE_FAMILY_IGNORED;
  ImageMemoryBarriers[aIndex].image:=aImage;
  ImageMemoryBarriers[aIndex].subresourceRange.aspectMask:=TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT);
  ImageMemoryBarriers[aIndex].subresourceRange.baseMipLevel:=aBaseLevel;
  ImageMemoryBarriers[aIndex].subresourceRange.levelCount:=aCountLevels;
  ImageMemoryBarriers[aIndex].subresourceRange.baseArrayLayer:=0;
  ImageMemoryBarriers[aIndex].subresourceRange.layerCount:=VK_REMAINING_ARRAY_LAYERS;
 end;

begin

 if not (fResourcesCreated and assigned(fPipeline)) then begin
  exit;
 end;

 Is3D:=fDescription.Kind=TpvProceduralTextureKind.Texture3D;

 fManager.fDevice.DebugUtils.CmdBufLabelBegin(aCommandBuffer,'ProceduralTexture '+fDescription.Name,[0.5,0.75,1.0,1.0]);
 try

  // The params in the uniform buffer, written inline into the command buffer, so that no frame in flight sees a half
  // written buffer and an animated texture needs no buffer per frame
  if assigned(fUniformBuffer) and (length(fUniformData)>0) then begin
   aCommandBuffer.CmdUpdateBuffer(fUniformBuffer.Handle,0,length(fUniformData),@fUniformData[0]);
   FillChar(BufferMemoryBarrier,SizeOf(TVkBufferMemoryBarrier),#0);
   BufferMemoryBarrier.sType:=VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
   BufferMemoryBarrier.srcAccessMask:=TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT);
   BufferMemoryBarrier.dstAccessMask:=TVkAccessFlags(VK_ACCESS_UNIFORM_READ_BIT);
   BufferMemoryBarrier.srcQueueFamilyIndex:=VK_QUEUE_FAMILY_IGNORED;
   BufferMemoryBarrier.dstQueueFamilyIndex:=VK_QUEUE_FAMILY_IGNORED;
   BufferMemoryBarrier.buffer:=fUniformBuffer.Handle;
   BufferMemoryBarrier.offset:=0;
   BufferMemoryBarrier.size:=VK_WHOLE_SIZE;
   aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),
                                     TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                                     0,
                                     0,nil,
                                     1,@BufferMemoryBarrier,
                                     0,nil);
  end;

  // Every level of every output into the general layout for the writes; the reads of the frames before, in any shader
  // stage, come first
  for OutputIndex:=0 to length(fOutputs)-1 do begin
   if fLayoutsInitialized then begin
    SetBarrier(OutputIndex,fOutputs[OutputIndex].Image.Handle,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,VK_IMAGE_LAYOUT_GENERAL,
               TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT),TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT),0,fCountMipMaps);
   end else begin
    SetBarrier(OutputIndex,fOutputs[OutputIndex].Image.Handle,VK_IMAGE_LAYOUT_UNDEFINED,VK_IMAGE_LAYOUT_GENERAL,
               0,TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT),0,fCountMipMaps);
   end;
  end;
  aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),
                                    TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                                    0,
                                    0,nil,
                                    0,nil,
                                    length(fOutputs),@ImageMemoryBarriers[0]);

  // The texels of the first level
  UIntValue:=fWidth;
  SetPush(fPushOffsetWidth,UIntValue,4);
  UIntValue:=fHeight;
  SetPush(fPushOffsetHeight,UIntValue,4);
  UIntValue:=fLayers;
  SetPush(fPushOffsetLayers,UIntValue,4);
  FloatValue:=aTime;
  SetPush(fPushOffsetTime,FloatValue,4);
  UIntValue:=TpvUInt32(aFrame and $ffffffff);
  SetPush(fPushOffsetFrame,UIntValue,4);
  UIntValue:=fDescription.Seed;
  SetPush(fPushOffsetSeed,UIntValue,4);

  aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fPipeline.Handle);
  DescriptorSetHandle:=fDescriptorSet.Handle;
  aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,fPipelineLayout.Handle,0,1,@DescriptorSetHandle,0,nil);
  if fPushConstantSize>0 then begin
   aCommandBuffer.CmdPushConstants(fPipelineLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,fPushConstantSize,@fPushData[0]);
  end;
  aCommandBuffer.CmdDispatch((fWidth+ProceduralTextureWorkgroupSize-1) div ProceduralTextureWorkgroupSize,
                             (fHeight+ProceduralTextureWorkgroupSize-1) div ProceduralTextureWorkgroupSize,
                             fLayers);

  // The mip chain, level by level, each from the one above it
  for LevelIndex:=1 to fCountMipMaps-1 do begin
   for OutputIndex:=0 to length(fOutputs)-1 do begin
    SetBarrier(OutputIndex,fOutputs[OutputIndex].Image.Handle,VK_IMAGE_LAYOUT_GENERAL,VK_IMAGE_LAYOUT_GENERAL,
               TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT),TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT),LevelIndex-1,1);
   end;
   aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                                     TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                                     0,
                                     0,nil,
                                     0,nil,
                                     length(fOutputs),@ImageMemoryBarriers[0]);
   MipWidth:=Max(1,fWidth shr LevelIndex);
   MipHeight:=Max(1,fHeight shr LevelIndex);
   if Is3D then begin
    MipDepth:=Max(1,fLayers shr LevelIndex);
   end else begin
    MipDepth:=fLayers;
   end;
   MipPush[0]:=MipWidth;
   MipPush[1]:=MipHeight;
   MipPush[2]:=MipDepth;
   for OutputIndex:=0 to length(fOutputs)-1 do begin
    MipPipeline:=TpvProceduralTextureMipPipeline(fOutputs[OutputIndex].MipPipeline);
    if assigned(MipPipeline) then begin
     aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,MipPipeline.fPipeline.Handle);
     DescriptorSetHandle:=fOutputs[OutputIndex].MipDescriptorSets[LevelIndex-1].Handle;
     aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,MipPipeline.fPipelineLayout.Handle,0,1,@DescriptorSetHandle,0,nil);
     aCommandBuffer.CmdPushConstants(MipPipeline.fPipelineLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(MipPush),@MipPush[0]);
     if Is3D then begin
      aCommandBuffer.CmdDispatch((MipWidth+3) div 4,(MipHeight+3) div 4,(MipDepth+3) div 4);
     end else begin
      aCommandBuffer.CmdDispatch((MipWidth+7) div 8,(MipHeight+7) div 8,MipDepth);
     end;
    end;
   end;
  end;

  // Every level for sampling, by any shader stage of whatever comes after
  for OutputIndex:=0 to length(fOutputs)-1 do begin
   SetBarrier(OutputIndex,fOutputs[OutputIndex].Image.Handle,VK_IMAGE_LAYOUT_GENERAL,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,
              TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT) or TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT),TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT),0,fCountMipMaps);
  end;
  aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                                    TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),
                                    0,
                                    0,nil,
                                    0,nil,
                                    length(fOutputs),@ImageMemoryBarriers[0]);

 finally
  fManager.fDevice.DebugUtils.CmdBufLabelEnd(aCommandBuffer);
 end;

 fLayoutsInitialized:=true;
 fNeedsGeneration:=false;
 fGenerated:=true;
 fLastGenerationTime:=aTime;
 inc(fGenerationCount);

end;

{ TpvProceduralTextureManager }

constructor TpvProceduralTextureManager.Create(const aDevice:TpvVulkanDevice);
begin
 inherited Create;
 fDevice:=aDevice;
 fQueue:=fDevice.UniversalQueue;
 fLock:=TPasMPCriticalSection.Create;
 fQueueLock:=TPasMPCriticalSection.Create;
 fCompilerLock:=TPasMPCriticalSection.Create;
 fCommandPool:=TpvVulkanCommandPool.Create(fDevice,fQueue.QueueFamilyIndex,TVkCommandPoolCreateFlags(VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT));
 fCommandBuffer:=TpvVulkanCommandBuffer.Create(fCommandPool,VK_COMMAND_BUFFER_LEVEL_PRIMARY);
 fFence:=TpvVulkanFence.Create(fDevice);
 fCompiler:=TGUSLCompiler.Create;
 fCompiler.Version:=TGUSLSPIRVVersion.SPIRV13;
 fCompiler.ModuleSource:=ResolveModule;
 fCompiler.DebugNames:=false;
 fCompileUserSource:='';
 fCompileDependencies:=TStringList.Create;
 fTextures:=TpvProceduralTextures.Create;
 fTextures.OwnsObjects:=false;
 fTexturesByKey:=TpvProceduralTextureStringHashMap.Create(nil);
 fTexturesByName:=TpvProceduralTextureStringHashMap.Create(nil);
 fMipPipelines:=TList.Create;
 FillChar(fSamplers,SizeOf(fSamplers),#0);
 fQualityShift:=0;
 fMemoryBudget:=0;
 fMemoryUsed:=0;
 fDefaultGenerationMode:=TpvProceduralTextureGenerationMode.Immediate;
 fHotReload:=false;
 fHotReloadInterval:=1.0;
 fLastHotReloadCheckTime:=-1e30;
 fUsageWindow:=4;
 // The parameters go into the push constants after the fixed values while they fit into the 128 bytes every device has
 fMaxPushConstantsSize:=Min(128,fDevice.PhysicalDevice.Properties.limits.maxPushConstantsSize);
 fOnLoadSource:=nil;
 fOnLog:=nil;
 if assigned(pvApplication) then begin
  fStartTime:=pvApplication.HighResolutionTimer.GetTime;
 end else begin
  fStartTime:=0;
 end;
 fFrameCounter:=0;
 fGarbage:=nil;
 fGarbageFrames:=nil;
 fCountGarbage:=0;
end;

function TpvProceduralTextureManager.GetTime:TpvDouble;
begin
 if assigned(pvApplication) then begin
  result:=pvApplication.HighResolutionTimer.ToFloatSeconds(pvApplication.HighResolutionTimer.GetTime-fStartTime);
 end else begin
  result:=0.0;
 end;
end;

destructor TpvProceduralTextureManager.Destroy;
var Index:TpvSizeInt;
    Sampler:TpvVulkanSampler;
    LinearFilter,RepeatMode:boolean;
begin
 // The device is idle by now, so that whatever waits for frames in flight can go at once
 CollectGarbage(true);
 for Index:=fTextures.Count-1 downto 0 do begin
  fTextures[Index].Free;
 end;
 FreeAndNil(fTextures);
 FreeAndNil(fTexturesByKey);
 FreeAndNil(fTexturesByName);
 for Index:=0 to fMipPipelines.Count-1 do begin
  TObject(fMipPipelines[Index]).Free;
 end;
 FreeAndNil(fMipPipelines);
 for LinearFilter:=false to true do begin
  for RepeatMode:=false to true do begin
   Sampler:=fSamplers[LinearFilter,RepeatMode];
   FreeAndNil(Sampler);
  end;
 end;
 FreeAndNil(fCompileDependencies);
 FreeAndNil(fCompiler);
 FreeAndNil(fFence);
 FreeAndNil(fCommandBuffer);
 FreeAndNil(fCommandPool);
 FreeAndNil(fCompilerLock);
 FreeAndNil(fQueueLock);
 FreeAndNil(fLock);
 inherited Destroy;
end;

procedure TpvProceduralTextureManager.Log(const aMessage:TpvUTF8String);
begin
 if assigned(fOnLog) then begin
  fOnLog(aMessage);
 end else if assigned(pvApplication) then begin
  pvApplication.Log(LOG_INFO,'TpvProceduralTextureManager',aMessage);
 end;
end;

class function TpvProceduralTextureManager.GetEngineModuleSource(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean;
var Index,LineIndex:TpvSizeInt;
    Lines:TpvProceduralTextureSourceLines;
begin
 for Index:=0 to ProceduralTextureModuleCount-1 do begin
  if ProceduralTextureModuleNames[Index]=aName then begin
   result:=ProceduralTextureModuleLines(Index,Lines);
   aSource:='';
   for LineIndex:=0 to length(Lines)-1 do begin
    aSource:=aSource+TpvUTF8String(Lines[LineIndex])+#10;
   end;
   exit;
  end;
 end;
 aSource:='';
 result:=false;
end;

function TpvProceduralTextureManager.DefaultLoadSource(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean;
var FileName:TpvUTF8String;
    Stream:TStream;
begin
 result:=false;
 aSource:='';
 if not assigned(pvApplication) then begin
  exit;
 end;
 FileName:='gusl/'+aName;
 if LowerCase(ExtractFileExt(String(FileName)))<>'.gusl' then begin
  FileName:=FileName+'.gusl';
 end;
 if pvApplication.Assets.ExistAsset(FileName) then begin
  Stream:=pvApplication.Assets.GetAssetStream(FileName);
  if assigned(Stream) then begin
   try
    SetLength(aSource,Stream.Size);
    if Stream.Size>0 then begin
     Stream.Seek(0,soBeginning);
     Stream.ReadBuffer(aSource[1],Stream.Size);
    end;
    result:=true;
   finally
    Stream.Free;
   end;
  end;
 end;
end;

function TpvProceduralTextureManager.LoadSourceByName(const aName:TpvUTF8String;out aSource:TpvUTF8String):boolean;
begin
 if assigned(fOnLoadSource) and fOnLoadSource(aName,aSource) then begin
  result:=true;
 end else if DefaultLoadSource(aName,aSource) then begin
  result:=true;
 end else begin
  // The modules of the engine, unless the host or the assets bring their own version of one
  result:=GetEngineModuleSource(aName,aSource);
 end;
end;

function TpvProceduralTextureManager.ResolveModule(const aName:TGUSLUTF8String;out aSource:TGUSLUTF8String):boolean;
var Source:TpvUTF8String;
begin
 if aName=ProceduralTextureUserModuleName then begin
  aSource:=fCompileUserSource;
  result:=true;
 end else begin
  result:=LoadSourceByName(TpvUTF8String(aName),Source);
  if result then begin
   aSource:=Source;
   if fCompileDependencies.IndexOf(String(aName))<0 then begin
    fCompileDependencies.Add(String(aName));
   end;
  end;
 end;
end;

function TpvProceduralTextureManager.GetMipPipeline(const aKind:TpvProceduralTextureKind;const aFormat:TpvProceduralTextureFormat;const aNormal:boolean):TObject;
var Index:TpvSizeInt;
    Key:TpvUTF8String;
    MipPipeline:TpvProceduralTextureMipPipeline;
begin
 if aKind=TpvProceduralTextureKind.Texture3D then begin
  Key:='3d';
 end else begin
  Key:='2d';
 end;
 Key:=Key+':'+ProceduralTextureFormatNames[aFormat]+':'+TpvUTF8String(IntToStr(ord(aNormal)));
 for Index:=0 to fMipPipelines.Count-1 do begin
  if TpvProceduralTextureMipPipeline(fMipPipelines[Index]).fKey=Key then begin
   result:=TpvProceduralTextureMipPipeline(fMipPipelines[Index]);
   exit;
  end;
 end;
 MipPipeline:=TpvProceduralTextureMipPipeline.Create(self,aKind,aFormat,aNormal);
 MipPipeline.fKey:=Key;
 fMipPipelines.Add(MipPipeline);
 result:=MipPipeline;
end;

function TpvProceduralTextureManager.GetSampler(const aLinearFilter,aRepeatMode:boolean):TpvVulkanSampler;
var Filter:TVkFilter;
    MipmapMode:TVkSamplerMipmapMode;
    AddressMode:TVkSamplerAddressMode;
begin
 result:=fSamplers[aLinearFilter,aRepeatMode];
 if not assigned(result) then begin
  if aLinearFilter then begin
   Filter:=VK_FILTER_LINEAR;
   MipmapMode:=VK_SAMPLER_MIPMAP_MODE_LINEAR;
  end else begin
   Filter:=VK_FILTER_NEAREST;
   MipmapMode:=VK_SAMPLER_MIPMAP_MODE_NEAREST;
  end;
  if aRepeatMode then begin
   AddressMode:=VK_SAMPLER_ADDRESS_MODE_REPEAT;
  end else begin
   AddressMode:=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
  end;
  result:=TpvVulkanSampler.Create(fDevice,
                                  Filter,
                                  Filter,
                                  MipmapMode,
                                  AddressMode,
                                  AddressMode,
                                  AddressMode,
                                  0.0,
                                  false,
                                  1.0,
                                  false,
                                  VK_COMPARE_OP_NEVER,
                                  0.0,
                                  1000.0,
                                  VK_BORDER_COLOR_FLOAT_TRANSPARENT_BLACK,
                                  false);
  fSamplers[aLinearFilter,aRepeatMode]:=result;
 end;
end;

function TpvProceduralTextureManager.Acquire(const aDescription:TpvProceduralTextureDescription):TpvProceduralTexture;
var Key:TpvUTF8String;
    Description:TpvProceduralTextureDescription;
begin
 fLock.Acquire;
 try
  Description:=aDescription;
  if length(Description.Outputs)=0 then begin
   Description.AddOutput('color',TpvProceduralTextureFormat.RGBA8SRGB,false);
  end;
  Key:=Description.GetKey;
  result:=fTexturesByKey[Key];
  if not assigned(result) then begin
   result:=TpvProceduralTexture.Create(self,Description);
   fTextures.Add(result);
   fTexturesByKey[result.fKey]:=result;
  end;
  inc(result.fReferenceCounter);
 finally
  fLock.Release;
 end;
 if not result.fGenerated then begin
  result.Regenerate;
 end;
end;

procedure TpvProceduralTextureManager.Lock;
begin
 fLock.Acquire;
end;

procedure TpvProceduralTextureManager.Unlock;
begin
 fLock.Release;
end;

procedure TpvProceduralTextureManager.AddReference(const aTexture:TpvProceduralTexture);
begin
 if assigned(aTexture) then begin
  fLock.Acquire;
  try
   inc(aTexture.fReferenceCounter);
  finally
   fLock.Release;
  end;
 end;
end;

procedure TpvProceduralTextureManager.Release(var aTexture:TpvProceduralTexture);
var Index:TpvSizeInt;
begin
 if assigned(aTexture) then begin
  fLock.Acquire;
  try
   dec(aTexture.fReferenceCounter);
   if aTexture.fReferenceCounter<=0 then begin
    fTexturesByKey.Delete(aTexture.fKey);
    for Index:=0 to length(aTexture.fRegisteredNames)-1 do begin
     if fTexturesByName[aTexture.fRegisteredNames[Index]]=aTexture then begin
      fTexturesByName.Delete(aTexture.fRegisteredNames[Index]);
     end;
    end;
    fTextures.Remove(aTexture);
    // Frames in flight may still sample its images or record its generation
    DeferFree(aTexture);
   end;
  finally
   fLock.Release;
  end;
  aTexture:=nil;
 end;
end;

procedure TpvProceduralTextureManager.RegisterTexture(const aName:TpvUTF8String;const aTexture:TpvProceduralTexture);
var Index:TpvSizeInt;
begin
 fLock.Acquire;
 try
  fTexturesByName[aName]:=aTexture;
  if assigned(aTexture) then begin
   Index:=length(aTexture.fRegisteredNames);
   SetLength(aTexture.fRegisteredNames,Index+1);
   aTexture.fRegisteredNames[Index]:=aName;
  end;
 finally
  fLock.Release;
 end;
end;

procedure TpvProceduralTextureManager.UnregisterTexture(const aName:TpvUTF8String);
begin
 fLock.Acquire;
 try
  fTexturesByName.Delete(aName);
 finally
  fLock.Release;
 end;
end;

function TpvProceduralTextureManager.FindTexture(const aName:TpvUTF8String):TpvProceduralTexture;
begin
 fLock.Acquire;
 try
  result:=fTexturesByName[aName];
 finally
  fLock.Release;
 end;
end;

procedure TpvProceduralTextureManager.DeferFree(const aObject:TObject);
begin
 if assigned(aObject) then begin
  if fCountGarbage>=length(fGarbage) then begin
   SetLength(fGarbage,(fCountGarbage+1)*2);
   SetLength(fGarbageFrames,(fCountGarbage+1)*2);
  end;
  fGarbage[fCountGarbage]:=aObject;
  fGarbageFrames[fCountGarbage]:=fFrameCounter+ProceduralTextureGarbageDelay;
  inc(fCountGarbage);
 end;
end;

procedure TpvProceduralTextureManager.CollectGarbage(const aAll:boolean);
var Index,Count:TpvSizeInt;
begin
 Count:=0;
 for Index:=0 to fCountGarbage-1 do begin
  if aAll or (fGarbageFrames[Index]<=fFrameCounter) then begin
   fGarbage[Index].Free;
  end else begin
   fGarbage[Count]:=fGarbage[Index];
   fGarbageFrames[Count]:=fGarbageFrames[Index];
   inc(Count);
  end;
 end;
 fCountGarbage:=Count;
end;

procedure TpvProceduralTextureManager.GenerateNow(const aTexture:TpvProceduralTexture);
begin
 // Under the lock of the manager, so that the generation never runs together with its recording in Update
 fLock.Acquire;
 try
  GenerateNowLocked(aTexture);
 finally
  fLock.Release;
 end;
end;

procedure TpvProceduralTextureManager.GenerateNowLocked(const aTexture:TpvProceduralTexture);
begin
 fQueueLock.Acquire;
 try
  fCommandBuffer.Reset(TVkCommandBufferResetFlags(VK_COMMAND_BUFFER_RESET_RELEASE_RESOURCES_BIT));
  fCommandBuffer.BeginRecording(TVkCommandBufferUsageFlags(VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT));
  aTexture.RecordGeneration(fCommandBuffer,GetTime,TpvUInt64(Max(0,fFrameCounter)));
  fCommandBuffer.EndRecording;
  fCommandBuffer.Execute(fQueue,TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),nil,nil,fFence,true);
 finally
  fQueueLock.Release;
 end;
end;

procedure TpvProceduralTextureManager.CheckForChangedSources;
var Index,DependencyIndex:TpvSizeInt;
    Texture:TpvProceduralTexture;
    Source:TpvUTF8String;
    Changed:boolean;
begin
 for Index:=0 to fTextures.Count-1 do begin
  Texture:=fTextures[Index];
  Changed:=false;
  for DependencyIndex:=0 to length(Texture.fDependencies)-1 do begin
   if LoadSourceByName(Texture.fDependencies[DependencyIndex],Source) then begin
    if ProceduralTextureHashString(Source)<>Texture.fDependencyHashes[DependencyIndex] then begin
     Changed:=true;
     break;
    end;
   end else if Texture.fDependencyHashes[DependencyIndex]<>0 then begin
    Changed:=true;
    break;
   end;
  end;
  if Changed then begin
   Log('Procedural texture "'+Texture.fDescription.Name+'": shader changed, compiling anew');
   try
    Texture.Compile(true);
   except
    on E:Exception do begin
     Log('Procedural texture "'+Texture.fDescription.Name+'": '+TpvUTF8String(E.Message));
    end;
   end;
   Texture.fNeedsGeneration:=true;
  end;
 end;
end;

procedure TpvProceduralTextureManager.ReloadChangedSources;
begin
 fLock.Acquire;
 try
  CheckForChangedSources;
 finally
  fLock.Release;
 end;
end;

procedure TpvProceduralTextureManager.Update(const aCommandBuffer:TpvVulkanCommandBuffer;const aFrameIndex:TpvInt64;const aTime:TpvDouble);
var Index:TpvSizeInt;
    Texture:TpvProceduralTexture;
    Due:boolean;
    FrameIndex:TpvInt64;
    Time:TpvDouble;
begin
 inc(fFrameCounter);
 if aFrameIndex<0 then begin
  FrameIndex:=fFrameCounter;
 end else begin
  FrameIndex:=aFrameIndex;
 end;
 if aTime<0.0 then begin
  Time:=GetTime;
 end else begin
  Time:=aTime;
 end;
 fLock.Acquire;
 try

  CollectGarbage(false);

  if fHotReload and ((Time-fLastHotReloadCheckTime)>=fHotReloadInterval) then begin
   fLastHotReloadCheckTime:=Time;
   CheckForChangedSources;
  end;

  for Index:=0 to fTextures.Count-1 do begin
   Texture:=fTextures[Index];
   Due:=Texture.fNeedsGeneration;
   if (not Due) and (Texture.fDescription.UpdateMode=TpvProceduralTextureUpdateMode.Animated) then begin
    // An animated texture at its rate, while it is in use, which counts for every texture whose use nobody reports
    Due:=((Texture.fDescription.UpdateRate<=0.0) or ((Time-Texture.fLastGenerationTime)>=(1.0/Texture.fDescription.UpdateRate))) and
         ((not Texture.fDescription.OnlyWhenVisible) or (not Texture.fUsageTracked) or ((FrameIndex-Texture.fLastUsedFrameIndex)<=fUsageWindow));
   end;
   if Due then begin
    Texture.RecordGeneration(aCommandBuffer,Time,TpvUInt64(FrameIndex));
   end;
  end;

 finally
  fLock.Release;
 end;
end;

end.
