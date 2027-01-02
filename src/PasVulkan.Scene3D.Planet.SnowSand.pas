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
unit PasVulkan.Scene3D.Planet.SnowSand;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// Snow and sand on the ground of a planet (planet_snow.glsl): two planet-wide maps in the octahedral layout of the
// height map, each one image with an integer view, which the brush pass (planet_snow_brush.comp) writes with exact
// fixed point arithmetic, and a normalized view, which everything else reads filtered.
//
// Every change of a map is a command with a running number (its seq): a brush, a tile (from a save game or the
// network) or a clear. The GPU runs every command in exactly this order, in both modes; what exceeds the budget of a
// frame waits for the next one, nothing is dropped and nothing is turned into something else. The CPU side holds the
// maps in tiles of TileSize² texels:
//
//  CPUTwin (the default): every command acts on the CPU tiles at once as well, with the same integer arithmetic as the
//                         shader, so that both give the same bits; queries, save games and the network read the CPU
//                         tiles directly.
//  GPUTruth:              the brushes act on the images. The CPU tiles are a cache, each tile with the seq up to
//                         which it knows the state of the GPU, filled by reading back asynchronously the tiles around
//                         the points of interest (the characters) and, for a snapshot, every tile. During a snapshot
//                         only, brushes newer than each tile read back catch the cache up at the end.
//
// Without a Vulkan device a software image takes the place of the images, with the same order, budget and reading
// back, for the automatic tests of both modes.

interface

uses SysUtils,
     Classes,
     Math,
     Vulkan,
     PasMP,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Framework,
     PasVulkan.HighResolutionTimer,
     PasVulkan.Application,
     PasVulkan.Scene3D.Renderer.Image2D;

type { TpvScene3DPlanetSnowSand }
     TpvScene3DPlanetSnowSand=class
      public
       const MaxInFlightFrames=PasVulkan.Application.MaxInFlightFrames;
             MaxWindows=16; // four source rectangles, split where a fold covers the same texels twice
             TileSize=64; // texels per side of a tile of the CPU side, of the save games, of the network, of the uploads and of the read backs
             MaxBrushWindowsPerFrame=256; // brush dispatches per frame, both maps together
             MaxUploadTilesPerFrame=256; // tiles copied into the images per frame, both maps together
             MaxReadbackTilesPerFrame=256; // tiles read back per frame, both maps together
             SnowMaximum=65535; // range of the snow map in units
             SandMinimum=-32768; // range of the sand map in units
             SandMaximum=32767;
             UnitsPerMeter=10000.0; // both maps, PLANET_SNOW_UNIT and PLANET_SAND_UNIT
             OperationAdd=0; // PLANET_SNOW_BRUSH_OPERATION_*
             OperationPressTo=1;
             OperationRelaxToZero=2;
             OperationGlobalAddCapped=3;
             OperationGlobalSet=4;
             OperationMask=$f;
             FlagRagged=TpvUInt32(1) shl 8; // PLANET_SNOW_BRUSH_FLAG_*
             FlagSigned=TpvUInt32(1) shl 9;
             // A planet-wide add weighted per place by the atmosphere (AddEverywhereByWeights): the weights of
             // the command, 0..255 on a grid of AtmosphereWeightResolution texels per side in the layout of the map
             FlagWeighted=TpvUInt32(1) shl 10;
             AtmosphereWeightResolution=256;
       type TMapKind=
             (
              Snow=0,
              Sand=1
             );
            TMode=
             (
              CPUTwin=0,
              GPUTruth=1
             );
            // How far a value or a tile of the CPU side is the state of the maps
            TValueState=
             (
              Exact=0, // the state after every command enqueued
              Stale=1, // the state of the GPU after an earlier command (GPUTruth), commands enqueued since act on it
              Unknown=2 // not read back yet (GPUTruth), the value is zero
             );
            // planet_snow_brush.comp, one dispatch per window
            TBrushPushConstants=packed record
             WindowOriginX:TpvUInt32; // first target texel of the window
             WindowOriginY:TpvUInt32;
             WindowSizeX:TpvUInt32; // texels of the window
             WindowSizeY:TpvUInt32;
             Mirror:TpvInt32; // 0 = target + offset, 1 = offset - target, 2 = stronger of target and offset - target
             ImageOffsetX:TpvInt32;
             ImageOffsetY:TpvInt32;
             Operation:TpvUInt32; // Operation* and Flag*
             CenterX:TpvInt32; // center, unwrapped, in 1/16 texels
             CenterY:TpvInt32;
             InnerRadius:TpvUInt32; // in 1/16 nominal texels
             OuterRadius:TpvUInt32;
             Metric00:TpvInt32; // isotropic offset = metric * texel offset, 2.14 fixed point
             Metric01:TpvInt32;
             Metric10:TpvInt32;
             Metric11:TpvInt32;
             Amount:TpvInt32; // map units, for the relaxing the rate in Q15
             Target:TpvInt32; // map units
             RaggedAmplitude:TpvUInt32; // in 1/16 nominal texels
             Seed:TpvUInt32;
             WeightsAddressLow:TpvUInt32; // device address of the weights of a FlagWeighted add, one uint per weight
             WeightsAddressHigh:TpvUInt32;
            end;
            PBrushPushConstants=^TBrushPushConstants;
            TBrushWindows=array[0..MaxWindows-1] of TBrushPushConstants;
            // Raw 16 bits per texel (the sand map as two's complement)
            TCPUValues=array of TpvUInt16;
            // A brush as it is enqueued, all of it already in the integers of the push constants except the windows
            TBrush=record
             Operation:TpvUInt32;
             Direction:TpvVector3; // planet-local, normalized
             PlanetRadius:TpvFloat; // meters
             Radius:TpvFloat; // meters of full effect
             BorderRadius:TpvFloat; // meters over which it fades out
             Amount:TpvInt32;
             Target:TpvInt32;
             Seed:TpvUInt32;
             Weights:TCPUValues; // FlagWeighted: AtmosphereWeightResolution squared weights 0..255, else empty
            end;
            PBrush=^TBrush;
            // Raw 16 bits per texel (the sand map as two's complement)
            //TCPUValues=array of TpvUInt16;
            TDirtyTiles=array of Boolean;
            TCommandKind=
             (
              Brush=0,
              SetTile=1,
              Clear=2
             );
            TCommand=record
             Kind:TCommandKind;
             Map:TMapKind;
             Seq:TpvUInt64;
             Brush:TBrush;
             TileIndex:TpvInt32;
             Values:TCPUValues; // SetTile: TileSize² values
             Value:TpvInt32; // Clear: the value of every texel
            end;
            PCommand=^TCommand;
            TCommands=array of TCommand;
            // A tile of the CPU side: its values (nil = every texel Uniform), how far it knows the state of the maps,
            // and a count of the changes of its values
            TTile=record
             Values:TCPUValues;
             Uniform:TpvUInt16;
             State:TValueState;
             ReplayAfter:TpvUInt64; // the tile already includes brushes up to this seq
             KnownSeq:TpvUInt64; // the seq whose state its values are
             LastSeq:TpvUInt64; // the seq of the last command that reached it
             ReadbackSeq:TpvUInt64; // the seq of the reading back on its way, 0 for none
             Generation:TpvUInt32;
            end;
            PTile=^TTile;
            TTiles=array of TTile;
            TMapTiles=array[TMapKind] of TTiles;
            TReadback=record
             Map:TMapKind;
             TileIndex:TpvInt32;
             Seq:TpvUInt64;
            end;
            PReadback=^TReadback;
            TReadbacks=array of TReadback;
            TMapImages=array[TMapKind] of TpvScene3DRendererImage2D;
            TMapDescriptorSets=array[TMapKind] of TpvVulkanDescriptorSet;
            TMapPipelines=array[TMapKind] of TpvVulkanComputePipeline;
            TMapShaderModules=array[TMapKind] of TpvVulkanShaderModule;
            TMapShaderStages=array[TMapKind] of TpvVulkanPipelineShaderStage;
            TMapFlags=array[TMapKind] of Boolean;
            TMapCPUValues=array[TMapKind] of TCPUValues;
            TInFlightFrameBuffers=array[0..MaxInFlightFrames-1] of TpvVulkanBuffer;
            TInFlightFrameReadbacks=array[0..MaxInFlightFrames-1] of TReadbacks;
            TInFlightFrameCounts=array[0..MaxInFlightFrames-1] of TpvInt32;
            TInFlightFrameSeqs=array[0..MaxInFlightFrames-1] of TpvUInt64;
            TInFlightFrameCPUValues=array[0..MaxInFlightFrames-1] of TCPUValues;
      private
       fVulkanDevice:TpvVulkanDevice;
       fResolution:TpvInt32;
       fTilesPerSide:TpvInt32;
       fCountInFlightFrames:TpvSizeInt;
       fLock:TPasMPCriticalSection; // everything of the CPU side and the commands
       fMode:TMode;
       fSwitchToCPUTwin:Boolean; // GPUTruth to CPUTwin asked for, done once every tile is read back
       fSeq:TpvUInt64; // the last command enqueued
       fRecordedSeq:TpvUInt64; // the last command recorded for the GPU (or run on the software image)
       fSubmittedSeq:TpvUInt64; // the universal queue accepted this prefix
       fCompletedSeq:TpvUInt64; // the last command the GPU has done for sure
       fSlotSeqs:TInFlightFrameSeqs; // per in-flight frame the last command recorded with it
       fCommands:TCommands; // the commands not recorded yet, from fCommandHead on
       fCommandHead:TpvSizeInt;
       fCountCommands:TpvSizeInt;
       fTiles:TMapTiles;
       fHasData:TMapFlags; // any texel may differ from zero since the last clear
       fInterestTiles:TDirtyTiles; // the tiles around the points of interest (both maps)
       fInterestList:array of TpvInt32;
       fCountInterest:TpvSizeInt;
       fSnapshotPending:Boolean;
       fSnapshotSeq:TpvUInt64;
       fReplay:TCommands; // only brushes issued while the bounded readback is in progress
       fReplayCount:TpvSizeInt;
       fSeed:TpvUInt32;
       fGeneration:TpvUInt64; // counts every change of the CPU side of either map
       // The device side
       fImages:TMapImages;
       fShaderModules:TMapShaderModules;
       fShaderStages:TMapShaderStages;
       fDescriptorSetLayout:TpvVulkanDescriptorSetLayout;
       fPipelineLayout:TpvVulkanPipelineLayout;
       fPipelines:TMapPipelines;
       fDescriptorPool:TpvVulkanDescriptorPool;
       fDescriptorSets:TMapDescriptorSets;
       fStagingBuffers:TInFlightFrameBuffers; // host visible, MaxUploadTilesPerFrame tiles each
       fReadbackBuffers:TInFlightFrameBuffers; // host visible, MaxReadbackTilesPerFrame tiles each
       fWeightBuffers:TInFlightFrameBuffers; // host visible, the weights of one FlagWeighted add per frame, one uint each
       fReadbacks:TInFlightFrameReadbacks; // the tiles recorded for reading back per in-flight frame
       fCountReadbacks:TInFlightFrameCounts;
       // The software image without a device (the automatic tests), and what each in-flight frame read back of it
       fSoftwareValues:TMapCPUValues;
       fSoftwareReadbackValues:TInFlightFrameCPUValues;
       // The changes of the images as they are recorded, for the lifted vertices of the ray tracing, per tile, both
       // maps together: the units of the planet-wide brushes since the tile was taken last, whether a local brush, a
       // tile or a clear changed it
       fRaytracingChanges:array of TpvUInt32;
       fRaytracingImmediate:TDirtyTiles;
       fRaytracingAll:Boolean;
       // The CPU time of the planet-wide brushes on the CPU tiles (snowfall), logged every ten seconds
       fCPUCostTime:TpvHighResolutionTime;
       fCPUCostMaximumTime:TpvHighResolutionTime;
       fCPUCostCount:TpvInt32;
       fCPUCostLogTime:TpvHighResolutionTime;
       procedure CreateDevice(const aCountInFlightFrames:TpvSizeInt;
                              const aImageSharingMode:TVkSharingMode;
                              const aImageQueueFamilyIndices:TpvVulkanQueueFamilyIndices;
                              const aBufferSharingMode:TVkSharingMode;
                              const aBufferQueueFamilyIndices:TpvVulkanQueueFamilyIndices);
       function TileOf(const aX,aY:TpvInt32):TpvInt32; inline;
       function GetTexel(const aMap:TMapKind;const aX,aY:TpvInt32;var aState:TValueState):TpvInt32;
       procedure MaterializeTile(var aTile:TTile);
       procedure CompactTile(var aTile:TTile);
       procedure ApplyBrushOnTiles(const aMap:TMapKind;const aBrush:TBrush;const aSeq:TpvUInt64);
       procedure MarkBrushOnTiles(const aMap:TMapKind;const aBrush:TBrush;const aSeq:TpvUInt64);
       procedure PushCommand(const aCommand:TCommand);
       procedure EnqueueBrush(const aMap:TMapKind;const aBrush:TBrush);
       procedure MarkRaytracingBrush(const aBrush:TBrush);
       procedure StoreTile(const aMap:TMapKind;const aTileIndex:TpvInt32;const aSource:Pointer;const aSeq:TpvUInt64;const aFromReadback:Boolean);
       procedure ConsumeReadbacks(const aInFlightFrameIndex:TpvSizeInt);
       procedure ChooseReadbacks(const aInFlightFrameIndex:TpvSizeInt);
       procedure LockSnapshot;
       procedure StartReadback;
       procedure FinishReadback;
       procedure LogCPUCost(const aTime:TpvHighResolutionTime);
       procedure RunOnSoftwareImage(const aCommand:TCommand);
       // The weights of a FlagWeighted add into a host visible buffer at aOffset, and its device address into the
       // push constants of its windows
       procedure WriteWeights(const aBuffer:TpvVulkanBuffer;const aOffset:TVkDeviceSize;const aBrush:TBrush;var aWindows:TBrushWindows;const aCountWindows:TpvInt32);
       procedure SetMode(const aMode:TMode);
      public
       constructor Create(const aVulkanDevice:TpvVulkanDevice;
                          const aResolution:TpvInt32;
                          const aCountInFlightFrames:TpvSizeInt;
                          const aImageSharingMode:TVkSharingMode;
                          const aImageQueueFamilyIndices:TpvVulkanQueueFamilyIndices;
                          const aBufferSharingMode:TVkSharingMode;
                          const aBufferQueueFamilyIndices:TpvVulkanQueueFamilyIndices); reintroduce;
       destructor Destroy; override;
       // The windows of a brush on a map of aResolution texels per side, returns their count (0 = no effect)
       class function BuildBrushWindows(const aBrush:TBrush;const aResolution:TpvInt32;out aWindows:TBrushWindows):TpvInt32; static;
       // One texel of a window of a brush, the same integer arithmetic as planet_snow_brush.glsl
       //class function ApplyBrushTexel(const aPushConstants:TBrushPushConstants;const aTargetX,aTargetY,aOld,aMinimum,aMaximum:TpvInt32):TpvInt32; static;
       class function ApplyBrushTexel(const aPushConstants:TBrushPushConstants;const aTargetX,aTargetY,aOld,aMinimum,aMaximum:TpvInt32;const aWeight:TpvInt32=255):TpvInt32; static;
       // The weight 0..255 of a FlagWeighted add at a texel of a map of aResolution texels per side, 255 without weights
       class function AtmosphereWeightAt(const aWeights:TCPUValues;const aResolution,aX,aY:TpvInt32):TpvInt32; static;
       // One window of a brush on a whole map in one array (the software image, the tests)
       //class procedure ApplyWindow(var aValues:TCPUValues;const aResolution:TpvInt32;const aSigned:Boolean;const aPushConstants:TBrushPushConstants); static;
       class procedure ApplyWindow(var aValues:TCPUValues;const aResolution:TpvInt32;const aSigned:Boolean;const aPushConstants:TBrushPushConstants;const aWeights:TCPUValues=nil); static;
       // Brushes in meters, aPosition planet-local
       procedure Add(const aMap:TMapKind;const aPosition:TpvVector3;const aRadius,aBorderRadius,aAmount,aMaxDepth:TpvFloat;const aRagged:Boolean);
       procedure PressTo(const aMap:TMapKind;const aPosition:TpvVector3;const aRadius,aBorderRadius,aDepth:TpvFloat);
       procedure RelaxToZero(const aMap:TMapKind;const aPosition:TpvVector3;const aRadius,aRate:TpvFloat);
       procedure AddEverywhere(const aMap:TMapKind;const aAmount,aCap:TpvFloat);
       // As AddEverywhere, with the share of each place given by aWeights (AtmosphereWeightResolution squared values
       // 0..255 in the layout of the map, nearest weight per texel), none where the weight is 0. The CPU side and the
       // GPU work with the same weights of the command, so both stay the same.
       procedure AddEverywhereByWeights(const aMap:TMapKind;const aAmount,aCap:TpvFloat;const aWeights:TCPUValues);
       procedure Clear(const aMap:TMapKind;const aValue:TpvFloat=0.0);
       // The value of a map at a planet-local position (its direction counts) in meters, bilinear from the CPU side,
       // and how far it is the state of the map
       function GetValue(const aMap:TMapKind;const aPosition:TpvVector3;out aState:TValueState):TpvFloat; overload;
       function GetValue(const aMap:TMapKind;const aPosition:TpvVector3):TpvFloat; overload;
       // The points the characters stand at (xyz planet-local, w radius in meters), whose tiles are read back first
       // with the GPU as the truth; set every frame or whenever they move
       procedure SetInterest(const aPoints:array of TpvVector4);
       // Raw tiles of the CPU side, TileSize² values row by row, for save games and the network
       procedure GetTile(const aMap:TMapKind;const aTileIndex:TpvInt32;out aValues:TCPUValues;out aState:TValueState); overload;
       procedure GetTile(const aMap:TMapKind;const aTileIndex:TpvInt32;out aValues:TCPUValues); overload;
       procedure SetTile(const aMap:TMapKind;const aTileIndex:TpvInt32;const aValues:TCPUValues);
       // Whether all texels of a tile hold the same value, and which
       function IsTileUniform(const aMap:TMapKind;const aTileIndex:TpvInt32;out aValue:TpvUInt16):Boolean;
       // The change count of a tile of the CPU side (0 outside the map), for comparing tiles without hashing them
       function GetTileGeneration(const aMap:TMapKind;const aTileIndex:TpvInt32):TpvUInt32;
       // A map as a chunk of the save games: a header (resolution, tile size, aFlags, count of tiles), then per tile
       // that is not zero everywhere its index, its kind (1 = uniform, one value; 2 = raw, all values) and the values.
       // LoadFromStream clears the map first and returns false for a chunk it cannot read.
       procedure SaveToStream(const aMap:TMapKind;const aStream:TStream;const aFlags:TpvUInt32);
       function LoadFromStream(const aMap:TMapKind;const aStream:TStream;out aFlags:TpvUInt32):Boolean;
       // Every tile read back (GPUTruth; at once with CPUTwin): BeginSnapshot asks, SnapshotReady tells when it is done
       procedure BeginSnapshot;
       function SnapshotReady:Boolean;
       // Acknowledge the submit, then allow the save to copy both images on that queue.
       procedure FrameSubmitted(const aInFlightFrameIndex:TpvSizeInt);
       procedure SaveMaps(const aQueue:TpvVulkanQueue;const aCommandBuffer:TpvVulkanCommandBuffer;const aFence:TpvVulkanFence;
                          const aSnow,aSand:TStream;const aSandFlags:TpvUInt32);
       // Every tile of the GPU state at once, blocking (GPUTruth; nothing to do with CPUTwin), for the save games: the
       // commands not recorded yet and a copy of both images in one submission on aQueue
       procedure SnapshotNow(const aQueue:TpvVulkanQueue;const aCommandBuffer:TpvVulkanCommandBuffer;const aFence:TpvVulkanFence);
       // The frame: the read backs of this in-flight frame done before, the commands up to the budget, the read backs
       // (on the software image without a device, aCommandBuffer nil then)
       procedure Execute(const aCommandBuffer:TpvVulkanCommandBuffer;const aInFlightFrameIndex:TpvSizeInt);
       function HasData(const aMap:TMapKind):Boolean;
       // The tiles whose content in the images changed by at least aThreshold units from planet-wide brushes, or at all
       // from local brushes, tiles and clears, since they were taken last: set in aTiles (TilesPerSide² entries, not
       // cleared before), reset here; returns true when everything changed (aTiles untouched then)
       function TakeRaytracingChanges(const aThreshold:TpvUInt32;var aTiles:TDirtyTiles):Boolean;
       // The count of commands not recorded yet
       function CountPendingCommands:TpvSizeInt;
       // The seed of the ragged edges of the brushes, so that two instances given the same brushes give the same bits
       procedure ResetSeed(const aSeed:TpvUInt32=$5eed1234);
       // The self test on the device: in each mode the same fixed brushes here and on a CPU twin without a device,
       // then both images read back whole and compared texel for texel with it; the world's snow and sand are gone
       // afterwards (cleared). Blocking, with aQueue, aCommandBuffer and aFence; returns the count of differing texels
       // (0 = passed) and a report
       function SelfTest(const aQueue:TpvVulkanQueue;const aCommandBuffer:TpvVulkanCommandBuffer;const aFence:TpvVulkanFence;const aPlanetRadius:TpvFloat;out aReport:string):TpvInt64;
      public
       property Resolution:TpvInt32 read fResolution;
       property TilesPerSide:TpvInt32 read fTilesPerSide;
       property Images:TMapImages read fImages;
       property Generation:TpvUInt64 read fGeneration;
       // CPUTwin (the default) or GPUTruth; GPUTruth to CPUTwin takes effect once every tile is read back
       property Mode:TMode read fMode write SetMode;
       property SwitchingToCPUTwin:Boolean read fSwitchToCPUTwin;
     end;

implementation

uses PasVulkan.Math.Utils,
     PasVulkan.Scene3D.Renderer.Globals,
     PasVulkan.Scene3D.Planet;

// The highest set bit of a value above zero, as findMSB of GLSL
function SnowSandMostSignificantBit(const aValue:TpvUInt32):TpvInt32;
var Value:TpvUInt32;
begin
 result:=-1;
 Value:=aValue;
 while Value<>0 do begin
  inc(result);
  Value:=Value shr 1;
 end;
end;

// planetSnowBrushHash of planet_snow_brush.glsl
function SnowSandBrushHash(const aX,aY:TpvInt32;const aSeed:TpvUInt32):TpvUInt32;
var h:TpvUInt32;
begin
 h:=(TpvUInt32(aX)*TpvUInt32($8da6b343)) xor (TpvUInt32(aY)*TpvUInt32($d8163841)) xor (aSeed*TpvUInt32($cb1ab31f));
 h:=h xor (h shr 16);
 h:=h*TpvUInt32($7feb352d);
 h:=h xor (h shr 15);
 h:=h*TpvUInt32($846ca68b);
 h:=h xor (h shr 16);
 result:=h;
end;

// planetSnowBrushValueNoise of planet_snow_brush.glsl
function SnowSandBrushValueNoise(const aX,aY,aShift:TpvInt32;const aSeed:TpvUInt32):TpvInt32;
var CellX,CellY,Size,FractionX,FractionY,v00,v10,v01,v11,a,b:TpvInt32;
begin
 CellX:=SARLongint(aX,aShift);
 CellY:=SARLongint(aY,aShift);
 Size:=1 shl aShift;
 FractionX:=aX-(CellX shl aShift);
 FractionY:=aY-(CellY shl aShift);
 v00:=TpvInt32(SnowSandBrushHash(CellX,CellY,aSeed) shr 16)-32768;
 v10:=TpvInt32(SnowSandBrushHash(CellX+1,CellY,aSeed) shr 16)-32768;
 v01:=TpvInt32(SnowSandBrushHash(CellX,CellY+1,aSeed) shr 16)-32768;
 v11:=TpvInt32(SnowSandBrushHash(CellX+1,CellY+1,aSeed) shr 16)-32768;
 a:=(v00*(Size-FractionX))+(v10*FractionX);
 b:=(v01*(Size-FractionX))+(v11*FractionX);
 result:=SARLongint((a*(Size-FractionY))+(b*FractionY),aShift+aShift);
end;

// The unwrapped position nearest to aCenter of a position aPosition inside the map, in the mirrored tiling of the
// octahedral map (positions in texels, texel t at position t)
function SnowSandUnwrapNear(const aPosition,aCenter:TpvVector2D;const aResolution:TpvDouble):TpvVector2D;
var TileX,TileY:TpvInt32;
    Candidate:TpvVector2D;
    BestDistance,Distance:TpvDouble;
begin
 result:=aPosition;
 BestDistance:=Infinity;
 for TileY:=-1 to 1 do begin
  for TileX:=-1 to 1 do begin
   if ((TileX+TileY) and 1)=0 then begin
    Candidate.x:=(TileX*aResolution)+aPosition.x;
    Candidate.y:=(TileY*aResolution)+aPosition.y;
   end else begin
    Candidate.x:=(((TileX+1)*aResolution)-1.0)-aPosition.x;
    Candidate.y:=(((TileY+1)*aResolution)-1.0)-aPosition.y;
   end;
   Distance:=sqr(Candidate.x-aCenter.x)+sqr(Candidate.y-aCenter.y);
   if Distance<BestDistance then begin
    BestDistance:=Distance;
    result:=Candidate;
   end;
  end;
 end;
end;

type TSnowSandGlobalParallelForData=record
      Instance:TpvScene3DPlanetSnowSand;
      Tiles:Pointer; // first tile of the map
      Minimum:TpvInt32;
      Maximum:TpvInt32;
      Signed:Boolean;
      Seq:TpvUInt64;
      PushConstants:TpvScene3DPlanetSnowSand.TBrushPushConstants;
      Weights:TpvScene3DPlanetSnowSand.TCPUValues; // of a FlagWeighted add, else empty
      Resolution:TpvInt32; // texels of the map per side
      TilesPerSide:TpvInt32;
     end;
     PSnowSandGlobalParallelForData=^TSnowSandGlobalParallelForData;

// A planet-wide brush over the tiles aFromIndex..aToIndex of the CPU side: a uniform tile stays uniform (a planet-wide
// brush does not depend on the place), so that untouched ground costs one texel
procedure TpvScene3DPlanetSnowSandGlobalParallelForMethod(const aJob:PPasMPJob;const aThreadIndex:TPasMPInt32;const aData:pointer;const aFromIndex,aToIndex:TPasMPNativeInt);
var Data:PSnowSandGlobalParallelForData;
    TileIndex,Index,Old,New,Weight,TileX,TileY,CellX0,CellY0,CellX1,CellY1,CellX,CellY:TpvInt32;
    Tile:TpvScene3DPlanetSnowSand.PTile;
    Changed,Weighted,UniformWeight:Boolean;
begin
 Data:=aData;
 Weighted:=length(Data^.Weights)>0;
 for TileIndex:=aFromIndex to aToIndex do begin
  Tile:=Pointer(TpvPtrUInt(Data^.Tiles)+(TpvPtrUInt(TileIndex)*SizeOf(TpvScene3DPlanetSnowSand.TTile)));
  if Data^.Seq<=Tile^.ReplayAfter then begin
   continue;
  end;
  Changed:=false;
  TileX:=TileIndex mod Data^.TilesPerSide;
  TileY:=TileIndex div Data^.TilesPerSide;
  // A weighted add keeps a uniform tile uniform only where all weights over it are the same
  Weight:=255;
  UniformWeight:=true;
  if Weighted then begin
   Weight:=TpvScene3DPlanetSnowSand.AtmosphereWeightAt(Data^.Weights,Data^.Resolution,TileX*TpvScene3DPlanetSnowSand.TileSize,TileY*TpvScene3DPlanetSnowSand.TileSize);
   CellX0:=((TileX*TpvScene3DPlanetSnowSand.TileSize)*TpvScene3DPlanetSnowSand.AtmosphereWeightResolution) div Data^.Resolution;
   CellY0:=((TileY*TpvScene3DPlanetSnowSand.TileSize)*TpvScene3DPlanetSnowSand.AtmosphereWeightResolution) div Data^.Resolution;
   CellX1:=((((TileX+1)*TpvScene3DPlanetSnowSand.TileSize)-1)*TpvScene3DPlanetSnowSand.AtmosphereWeightResolution) div Data^.Resolution;
   CellY1:=((((TileY+1)*TpvScene3DPlanetSnowSand.TileSize)-1)*TpvScene3DPlanetSnowSand.AtmosphereWeightResolution) div Data^.Resolution;
   for CellY:=CellY0 to CellY1 do begin
    for CellX:=CellX0 to CellX1 do begin
     if Min(TpvInt32(Data^.Weights[(CellY*TpvScene3DPlanetSnowSand.AtmosphereWeightResolution)+CellX]),255)<>Weight then begin
      UniformWeight:=false;
     end;
    end;
   end;
   if (not UniformWeight) and (length(Tile^.Values)=0) then begin
    Data^.Instance.MaterializeTile(Tile^);
   end;
  end;
  if length(Tile^.Values)=0 then begin
   if Data^.Signed then begin
    Old:=TpvInt16(Tile^.Uniform);
   end else begin
    Old:=Tile^.Uniform;
   end;
   //New:=TpvScene3DPlanetSnowSand.ApplyBrushTexel(Data^.PushConstants,0,0,Old,Data^.Minimum,Data^.Maximum);
   New:=TpvScene3DPlanetSnowSand.ApplyBrushTexel(Data^.PushConstants,0,0,Old,Data^.Minimum,Data^.Maximum,Weight);
   if New<>Old then begin
    Tile^.Uniform:=TpvUInt16(New and $ffff);
    Changed:=true;
   end;
  end else begin
   for Index:=0 to length(Tile^.Values)-1 do begin
    if Data^.Signed then begin
     Old:=TpvInt16(Tile^.Values[Index]);
    end else begin
     Old:=Tile^.Values[Index];
    end;
    if Weighted and not UniformWeight then begin
     Weight:=TpvScene3DPlanetSnowSand.AtmosphereWeightAt(Data^.Weights,
                                                         Data^.Resolution,
                                                         (TileX*TpvScene3DPlanetSnowSand.TileSize)+(Index mod TpvScene3DPlanetSnowSand.TileSize),
                                                         (TileY*TpvScene3DPlanetSnowSand.TileSize)+(Index div TpvScene3DPlanetSnowSand.TileSize));
    end;
    //New:=TpvScene3DPlanetSnowSand.ApplyBrushTexel(Data^.PushConstants,0,0,Old,Data^.Minimum,Data^.Maximum);
    New:=TpvScene3DPlanetSnowSand.ApplyBrushTexel(Data^.PushConstants,0,0,Old,Data^.Minimum,Data^.Maximum,Weight);
    if New<>Old then begin
     Tile^.Values[Index]:=TpvUInt16(New and $ffff);
     Changed:=true;
    end;
   end;
  end;
  if Changed then begin
   inc(Tile^.Generation);
  end;
  Tile^.KnownSeq:=Data^.Seq;
  Tile^.LastSeq:=Data^.Seq;
 end;
end;

{ TpvScene3DPlanetSnowSand }

constructor TpvScene3DPlanetSnowSand.Create(const aVulkanDevice:TpvVulkanDevice;
                                            const aResolution:TpvInt32;
                                            const aCountInFlightFrames:TpvSizeInt;
                                            const aImageSharingMode:TVkSharingMode;
                                            const aImageQueueFamilyIndices:TpvVulkanQueueFamilyIndices;
                                            const aBufferSharingMode:TVkSharingMode;
                                            const aBufferQueueFamilyIndices:TpvVulkanQueueFamilyIndices);
var Map:TMapKind;
    Index:TpvSizeInt;
    Command:TCommand;
begin

 inherited Create;

 fVulkanDevice:=aVulkanDevice;

 // A power of two, so that the tiles divide it
 fResolution:=Min(Max(RoundUpToPowerOfTwo(Max(aResolution,TileSize)),TileSize),8192);

 fTilesPerSide:=fResolution div TileSize;

 fCountInFlightFrames:=Min(Max(aCountInFlightFrames,1),MaxInFlightFrames);

 fLock:=TPasMPCriticalSection.Create;

 fMode:=TMode.CPUTwin;
 fSwitchToCPUTwin:=false;

 fSeq:=0;
 fRecordedSeq:=0;
 fCompletedSeq:=0;
 for Index:=0 to MaxInFlightFrames-1 do begin
  fSlotSeqs[Index]:=0;
  fStagingBuffers[Index]:=nil;
  fReadbackBuffers[Index]:=nil;
  fReadbacks[Index]:=nil;
  SetLength(fReadbacks[Index],MaxReadbackTilesPerFrame);
  fCountReadbacks[Index]:=0;
  fSoftwareReadbackValues[Index]:=nil;
 end;

 fCommands:=nil;
 fCommandHead:=0;
 fCountCommands:=0;

 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  fTiles[Map]:=nil;
  SetLength(fTiles[Map],fTilesPerSide*fTilesPerSide);
  for Index:=0 to length(fTiles[Map])-1 do begin
   fTiles[Map][Index].Values:=nil;
   fTiles[Map][Index].Uniform:=0;
   fTiles[Map][Index].State:=TValueState.Exact;
   fTiles[Map][Index].KnownSeq:=0;
   fTiles[Map][Index].LastSeq:=0;
   fTiles[Map][Index].ReadbackSeq:=0;
   fTiles[Map][Index].Generation:=0;
  end;
  fHasData[Map]:=false;
  fImages[Map]:=nil;
  fShaderModules[Map]:=nil;
  fShaderStages[Map]:=nil;
  fPipelines[Map]:=nil;
  fDescriptorSets[Map]:=nil;
  fSoftwareValues[Map]:=nil;
 end;

 fInterestTiles:=nil;
 SetLength(fInterestTiles,fTilesPerSide*fTilesPerSide);
 FillChar(fInterestTiles[0],length(fInterestTiles)*SizeOf(Boolean),#0);
 fInterestList:=nil;
 fCountInterest:=0;

 fSnapshotPending:=false;
 fSnapshotSeq:=0;

 fSeed:=$5eed1234;

 fGeneration:=0;

 fDescriptorSetLayout:=nil;
 fPipelineLayout:=nil;
 fDescriptorPool:=nil;

 fRaytracingChanges:=nil;
 SetLength(fRaytracingChanges,fTilesPerSide*fTilesPerSide);
 FillChar(fRaytracingChanges[0],length(fRaytracingChanges)*SizeOf(TpvUInt32),#0);
 fRaytracingImmediate:=nil;
 SetLength(fRaytracingImmediate,fTilesPerSide*fTilesPerSide);
 FillChar(fRaytracingImmediate[0],length(fRaytracingImmediate)*SizeOf(Boolean),#0);
 fRaytracingAll:=true;

 fCPUCostTime:=0;
 fCPUCostMaximumTime:=0;
 fCPUCostCount:=0;
 fCPUCostLogTime:=0;

 if assigned(fVulkanDevice) then begin
  CreateDevice(fCountInFlightFrames,aImageSharingMode,aImageQueueFamilyIndices,aBufferSharingMode,aBufferQueueFamilyIndices);
 end else begin
  for Map:=TMapKind.Snow to TMapKind.Sand do begin
   SetLength(fSoftwareValues[Map],fResolution*fResolution);
   // Undefined at first, as the content of a new image
   FillChar(fSoftwareValues[Map][0],length(fSoftwareValues[Map])*SizeOf(TpvUInt16),#$a5);
  end;
  for Index:=0 to MaxInFlightFrames-1 do begin
   SetLength(fSoftwareReadbackValues[Index],MaxReadbackTilesPerFrame*TileSize*TileSize);
  end;
 end;

 // The content of a new image is undefined: both cleared first, in the order of every other command
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  inc(fSeq);
  Command.Kind:=TCommandKind.Clear;
  Command.Map:=Map;
  Command.Seq:=fSeq;
  FillChar(Command.Brush,SizeOf(TBrush),#0);
  Command.TileIndex:=-1;
  Command.Values:=nil;
  Command.Value:=0;
  PushCommand(Command);
 end;
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  for Index:=0 to length(fTiles[Map])-1 do begin
   fTiles[Map][Index].KnownSeq:=fSeq;
   fTiles[Map][Index].LastSeq:=fSeq;
  end;
 end;

end;

procedure TpvScene3DPlanetSnowSand.CreateDevice(const aCountInFlightFrames:TpvSizeInt;
                                                const aImageSharingMode:TVkSharingMode;
                                                const aImageQueueFamilyIndices:TpvVulkanQueueFamilyIndices;
                                                const aBufferSharingMode:TVkSharingMode;
                                                const aBufferQueueFamilyIndices:TpvVulkanQueueFamilyIndices);
const ImageFormats:array[TMapKind] of TVkFormat=(VK_FORMAT_R16_UINT,VK_FORMAT_R16_SINT);
      ViewFormats:array[TMapKind] of TVkFormat=(VK_FORMAT_R16_UNORM,VK_FORMAT_R16_SNORM);
      ShaderNames:array[TMapKind] of TpvUTF8String=('planet_snow_brush_comp.spv','planet_snow_brush_signed_comp.spv');
      Names:array[TMapKind] of TpvUTF8String=('Snow','Sand');
var Map:TMapKind;
    Index:TpvSizeInt;
    Stream:TStream;
    FormatProperties:TVkFormatProperties;
begin

 for Map:=TMapKind.Snow to TMapKind.Sand do begin

  // Read filtered through the normalized view, which is not a mandatory format feature
  FormatProperties:=fVulkanDevice.PhysicalDevice.GetFormatProperties(ViewFormats[Map]);
  if (FormatProperties.optimalTilingFeatures and TVkFormatFeatureFlags(VK_FORMAT_FEATURE_SAMPLED_IMAGE_FILTER_LINEAR_BIT))=0 then begin
   pvApplication.Log(LOG_ERROR,'TpvScene3DPlanetSnowSand.Create','The '+Names[Map]+' map view format cannot be filtered linearly on this device');
  end;

  fImages[Map]:=TpvScene3DRendererImage2D.Create(fVulkanDevice,
                                                 fResolution,
                                                 fResolution,
                                                 ImageFormats[Map],
                                                 true,
                                                 VK_SAMPLE_COUNT_1_BIT,
                                                 VK_IMAGE_LAYOUT_GENERAL,
                                                 aImageSharingMode,
                                                 aImageQueueFamilyIndices,
                                                 pvAllocationGroupIDScene3DPlanetStatic,
                                                 'TpvScene3DPlanetSnowSand.fImages['+Names[Map]+']',
                                                 true,
                                                 ViewFormats[Map]);
  fVulkanDevice.DebugUtils.SetObjectName(fImages[Map].VulkanImage.Handle,VK_OBJECT_TYPE_IMAGE,'TpvScene3DPlanetSnowSand.fImages['+Names[Map]+'].Image');
  fVulkanDevice.DebugUtils.SetObjectName(fImages[Map].VulkanImageView.Handle,VK_OBJECT_TYPE_IMAGE_VIEW,'TpvScene3DPlanetSnowSand.fImages['+Names[Map]+'].ImageView');
  fVulkanDevice.DebugUtils.SetObjectName(fImages[Map].AlternativeVulkanImageView.Handle,VK_OBJECT_TYPE_IMAGE_VIEW,'TpvScene3DPlanetSnowSand.fImages['+Names[Map]+'].AlternativeImageView');

  Stream:=pvScene3DShaderVirtualFileSystem.GetFile(ShaderNames[Map]);
  try
   fShaderModules[Map]:=TpvVulkanShaderModule.Create(fVulkanDevice,Stream);
  finally
   FreeAndNil(Stream);
  end;
  fVulkanDevice.DebugUtils.SetObjectName(fShaderModules[Map].Handle,VK_OBJECT_TYPE_SHADER_MODULE,'TpvScene3DPlanetSnowSand.fShaderModules['+Names[Map]+']');

  fShaderStages[Map]:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,fShaderModules[Map],'main');

 end;

 for Index:=0 to aCountInFlightFrames-1 do begin
  fStagingBuffers[Index]:=TpvVulkanBuffer.Create(fVulkanDevice,
                                                 MaxUploadTilesPerFrame*TileSize*TileSize*SizeOf(TpvUInt16),
                                                 TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_SRC_BIT),
                                                 aBufferSharingMode,
                                                 aBufferQueueFamilyIndices,
                                                 TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT),
                                                 0,
                                                 0,
                                                 0,
                                                 0,
                                                 0,
                                                 0,
                                                 0,
                                                 [TpvVulkanBufferFlag.PersistentMappedIfPossible],
                                                 0,
                                                 pvAllocationGroupIDScene3DPlanetStatic,
                                                 'TpvScene3DPlanetSnowSand.fStagingBuffers['+IntToStr(Index)+']');
  fVulkanDevice.DebugUtils.SetObjectName(fStagingBuffers[Index].Handle,VK_OBJECT_TYPE_BUFFER,'TpvScene3DPlanetSnowSand.fStagingBuffers['+IntToStr(Index)+']');
  fReadbackBuffers[Index]:=TpvVulkanBuffer.Create(fVulkanDevice,
                                                  MaxReadbackTilesPerFrame*TileSize*TileSize*SizeOf(TpvUInt16),
                                                  TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_DST_BIT),
                                                  aBufferSharingMode,
                                                  aBufferQueueFamilyIndices,
                                                  TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT),
                                                  TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT),
                                                  0,
                                                  0,
                                                  0,
                                                  0,
                                                  0,
                                                  0,
                                                  [TpvVulkanBufferFlag.PersistentMappedIfPossible],
                                                  0,
                                                  pvAllocationGroupIDScene3DPlanetStatic,
                                                  'TpvScene3DPlanetSnowSand.fReadbackBuffers['+IntToStr(Index)+']');
  fVulkanDevice.DebugUtils.SetObjectName(fReadbackBuffers[Index].Handle,VK_OBJECT_TYPE_BUFFER,'TpvScene3DPlanetSnowSand.fReadbackBuffers['+IntToStr(Index)+']');
  fWeightBuffers[Index]:=TpvVulkanBuffer.Create(fVulkanDevice,
                                                AtmosphereWeightResolution*AtmosphereWeightResolution*SizeOf(TpvUInt32),
                                                TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR),
                                                aBufferSharingMode,
                                                aBufferQueueFamilyIndices,
                                                TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT),
                                                0,
                                                0,
                                                0,
                                                0,
                                                0,
                                                0,
                                                0,
                                                [TpvVulkanBufferFlag.PersistentMappedIfPossible],
                                                0,
                                                pvAllocationGroupIDScene3DPlanetStatic,
                                                'TpvScene3DPlanetSnowSand.fWeightBuffers['+IntToStr(Index)+']');
  fVulkanDevice.DebugUtils.SetObjectName(fWeightBuffers[Index].Handle,VK_OBJECT_TYPE_BUFFER,'TpvScene3DPlanetSnowSand.fWeightBuffers['+IntToStr(Index)+']');
 end;

 // Binding 0: the integer view of the map a brush works on
 fDescriptorSetLayout:=TpvVulkanDescriptorSetLayout.Create(fVulkanDevice);
 fDescriptorSetLayout.AddBinding(0,
                                 TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE),
                                 1,
                                 TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),
                                 [],
                                 0);
 fDescriptorSetLayout.Initialize;
 fVulkanDevice.DebugUtils.SetObjectName(fDescriptorSetLayout.Handle,VK_OBJECT_TYPE_DESCRIPTOR_SET_LAYOUT,'TpvScene3DPlanetSnowSand.fDescriptorSetLayout');

 fPipelineLayout:=TpvVulkanPipelineLayout.Create(fVulkanDevice);
 fPipelineLayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TBrushPushConstants));
 fPipelineLayout.AddDescriptorSetLayout(fDescriptorSetLayout);
 fPipelineLayout.Initialize;
 fVulkanDevice.DebugUtils.SetObjectName(fPipelineLayout.Handle,VK_OBJECT_TYPE_PIPELINE_LAYOUT,'TpvScene3DPlanetSnowSand.fPipelineLayout');

 fDescriptorPool:=TpvVulkanDescriptorPool.Create(fVulkanDevice,
                                                 TVkDescriptorPoolCreateFlags(VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT),
                                                 2);
 fDescriptorPool.AddDescriptorPoolSize(TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE),2);
 fDescriptorPool.Initialize;
 fVulkanDevice.DebugUtils.SetObjectName(fDescriptorPool.Handle,VK_OBJECT_TYPE_DESCRIPTOR_POOL,'TpvScene3DPlanetSnowSand.fDescriptorPool');

 for Map:=TMapKind.Snow to TMapKind.Sand do begin

  fPipelines[Map]:=TpvVulkanComputePipeline.Create(fVulkanDevice,
                                                   pvApplication.VulkanPipelineCache,
                                                   TVkPipelineCreateFlags(0),
                                                   fShaderStages[Map],
                                                   fPipelineLayout,
                                                   nil,
                                                   0);
  fVulkanDevice.DebugUtils.SetObjectName(fPipelines[Map].Handle,VK_OBJECT_TYPE_PIPELINE,'TpvScene3DPlanetSnowSand.fPipelines['+Names[Map]+']');

  fDescriptorSets[Map]:=TpvVulkanDescriptorSet.Create(fDescriptorPool,fDescriptorSetLayout);
  fDescriptorSets[Map].WriteToDescriptorSet(0,
                                            0,
                                            1,
                                            TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_IMAGE),
                                            [TVkDescriptorImageInfo.Create(VK_NULL_HANDLE,
                                                                           fImages[Map].VulkanImageView.Handle,
                                                                           VK_IMAGE_LAYOUT_GENERAL)],
                                            [],
                                            [],
                                            false);
  fDescriptorSets[Map].Flush;
  fVulkanDevice.DebugUtils.SetObjectName(fDescriptorSets[Map].Handle,VK_OBJECT_TYPE_DESCRIPTOR_SET,'TpvScene3DPlanetSnowSand.fDescriptorSets['+Names[Map]+']');

 end;

end;

destructor TpvScene3DPlanetSnowSand.Destroy;
var Map:TMapKind;
    Index:TpvSizeInt;
begin
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  FreeAndNil(fDescriptorSets[Map]);
  FreeAndNil(fPipelines[Map]);
  FreeAndNil(fShaderStages[Map]);
  FreeAndNil(fShaderModules[Map]);
  FreeAndNil(fImages[Map]);
  fTiles[Map]:=nil;
  fSoftwareValues[Map]:=nil;
 end;
 for Index:=0 to MaxInFlightFrames-1 do begin
  FreeAndNil(fStagingBuffers[Index]);
  FreeAndNil(fReadbackBuffers[Index]);
  FreeAndNil(fWeightBuffers[Index]);
  fReadbacks[Index]:=nil;
  fSoftwareReadbackValues[Index]:=nil;
 end;
 fCommands:=nil;
 fInterestTiles:=nil;
 fInterestList:=nil;
 fRaytracingChanges:=nil;
 fRaytracingImmediate:=nil;
 FreeAndNil(fDescriptorPool);
 FreeAndNil(fPipelineLayout);
 FreeAndNil(fDescriptorSetLayout);
 FreeAndNil(fLock);
 inherited Destroy;
end;

class function TpvScene3DPlanetSnowSand.BuildBrushWindows(const aBrush:TBrush;const aResolution:TpvInt32;out aWindows:TBrushWindows):TpvInt32;
var Operation:TpvUInt32;
    Center,Plus,Minus,ColumnT,ColumnB:TpvVector2D;
    Tangent,Bitangent,Direction:TpvVector3;
    NominalTexelSize,Epsilon,Determinant,Stretch,InnerTexels,OuterTexels,RaggedTexels:TpvDouble;
    Inverse:array[0..1,0..1] of TpvDouble;
    Metric:array[0..1,0..1] of TpvInt32;
    Inner16,Outer16,Ragged16,Extent,CenterTexelX,CenterTexelY,BoxX0,BoxY0,BoxX1,BoxY1,TileX,TileY,
    TileX0,TileY0,TileX1,TileY1,X0,Y0,X1,Y1,Row,Column:TpvInt32;
    PushConstants:PBrushPushConstants;
    CountWindows,Primary,Mirrored,Left,Top,Right,Bottom:TpvInt32;

 // Only the central copy and a reflection can overlap. A translated copy is a
 // full map away in at least one axis, beyond the diameter of the window.
 procedure Append(const aX0,aY0,aX1,aY1:TpvInt32;const aSource:TBrushPushConstants);
 begin
  if (aX0<aX1) and (aY0<aY1) then begin
   Assert(CountWindows<MaxWindows);
   aWindows[CountWindows]:=aSource;
   aWindows[CountWindows].WindowOriginX:=aX0;
   aWindows[CountWindows].WindowOriginY:=aY0;
   aWindows[CountWindows].WindowSizeX:=aX1-aX0;
   aWindows[CountWindows].WindowSizeY:=aY1-aY0;
   inc(CountWindows);
  end;
 end;

 procedure Outside(const aSource:TBrushPushConstants);
 var X,Y,U,V:TpvInt32;
 begin
  X:=aSource.WindowOriginX;
  Y:=aSource.WindowOriginY;
  U:=X+TpvInt32(aSource.WindowSizeX);
  V:=Y+TpvInt32(aSource.WindowSizeY);
  Append(X,Y,U,Top,aSource);
  Append(X,Bottom,U,V,aSource);
  Append(X,Top,Left,Bottom,aSource);
  Append(Right,Top,U,Bottom,aSource);
 end;

 function Overlap(const aA,aB:TBrushPushConstants):Boolean;
 begin
  Left:=Max(TpvInt32(aA.WindowOriginX),TpvInt32(aB.WindowOriginX));
  Top:=Max(TpvInt32(aA.WindowOriginY),TpvInt32(aB.WindowOriginY));
  Right:=Min(TpvInt32(aA.WindowOriginX+aA.WindowSizeX),TpvInt32(aB.WindowOriginX+aB.WindowSizeX));
  Bottom:=Min(TpvInt32(aA.WindowOriginY+aA.WindowSizeY),TpvInt32(aB.WindowOriginY+aB.WindowSizeY));
  result:=(Left<Right) and (Top<Bottom);
 end;

 function Encode(const aDirection:TpvVector3):TpvVector2D;
 var UV:TpvVector2;
 begin
  UV:=OctEqualAreaUnsignedEncode(aDirection.Normalize);
  result.x:=UV.x*aResolution;
  result.y:=UV.y*aResolution;
 end;
begin

 result:=0;

 FillChar(aWindows,SizeOf(TBrushWindows),#0);

 Operation:=aBrush.Operation and OperationMask;

 if (Operation=OperationGlobalAddCapped) or (Operation=OperationGlobalSet) then begin
  PushConstants:=@aWindows[0];
  PushConstants^.WindowOriginX:=0;
  PushConstants^.WindowOriginY:=0;
  PushConstants^.WindowSizeX:=aResolution;
  PushConstants^.WindowSizeY:=aResolution;
  PushConstants^.Operation:=aBrush.Operation;
  PushConstants^.Amount:=aBrush.Amount;
  PushConstants^.Target:=aBrush.Target;
  PushConstants^.Seed:=aBrush.Seed;
  result:=1;
  exit;
 end;

 if (aBrush.PlanetRadius<=1e-3) or ((aBrush.Radius+aBrush.BorderRadius)<=0.0) then begin
  exit;
 end;

 Direction:=aBrush.Direction.Normalize;

 // The nominal texel size: the map is equal-area, so every texel covers the same area of the sphere
 NominalTexelSize:=(sqrt(4.0*PI)*aBrush.PlanetRadius)/aResolution;

 // The local metric of the map at the center: how many texels one nominal texel along a tangent direction is,
 // measured by central differences over two nominal texels on each side, unwrapped across the folds of the map
 Tangent:=Direction.Cross(TpvVector3.InlineableCreate(0.0,1.0,0.0));
 if Tangent.Length<0.1 then begin
  Tangent:=Direction.Cross(TpvVector3.InlineableCreate(1.0,0.0,0.0));
 end;
 Tangent:=Tangent.Normalize;
 Bitangent:=Direction.Cross(Tangent).Normalize;
 Epsilon:=(2.0*NominalTexelSize)/aBrush.PlanetRadius; // radians
 Center:=Encode(Direction);
 Plus:=SnowSandUnwrapNear(Encode(Direction+(Tangent*Epsilon)),Center,aResolution);
 Minus:=SnowSandUnwrapNear(Encode(Direction-(Tangent*Epsilon)),Center,aResolution);
 ColumnT.x:=(Plus.x-Minus.x)*0.25; // per nominal texel (the difference spans four)
 ColumnT.y:=(Plus.y-Minus.y)*0.25;
 Plus:=SnowSandUnwrapNear(Encode(Direction+(Bitangent*Epsilon)),Center,aResolution);
 Minus:=SnowSandUnwrapNear(Encode(Direction-(Bitangent*Epsilon)),Center,aResolution);
 ColumnB.x:=(Plus.x-Minus.x)*0.25;
 ColumnB.y:=(Plus.y-Minus.y)*0.25;
 Determinant:=(ColumnT.x*ColumnB.y)-(ColumnB.x*ColumnT.y);
 if abs(Determinant)<1e-6 then begin
  exit;
 end;
 // Inverse of [ColumnT ColumnB]: texel offset to nominal texels
 Inverse[0,0]:=ColumnB.y/Determinant;
 Inverse[0,1]:=-ColumnB.x/Determinant;
 Inverse[1,0]:=-ColumnT.y/Determinant;
 Inverse[1,1]:=ColumnT.x/Determinant;
 for Row:=0 to 1 do begin
  for Column:=0 to 1 do begin
   Metric[Row,Column]:=Min(Max(round(Inverse[Row,Column]*16384.0),-32767),32767);
  end;
 end;
 Stretch:=sqrt(sqr(ColumnT.x)+sqr(ColumnT.y)+sqr(ColumnB.x)+sqr(ColumnB.y)); // bounds the texels per nominal texel

 // Radii in 1/16 nominal texels, at most 512 texels, so that every product of the brush stays within 32 bits
 InnerTexels:=Max(aBrush.Radius,0.0)/NominalTexelSize;
 OuterTexels:=(Max(aBrush.Radius,0.0)+Max(aBrush.BorderRadius,0.0))/NominalTexelSize;
 Inner16:=Min(round(InnerTexels*16.0),8192);
 Outer16:=Min(round(OuterTexels*16.0),8192);
 if Outer16<=Inner16 then begin
  Outer16:=Inner16+1;
 end;
 if (aBrush.Operation and FlagRagged)<>0 then begin
  Ragged16:=(Outer16-Inner16) shr 1;
 end else begin
  Ragged16:=0;
 end;
 RaggedTexels:=Ragged16/16.0;

 // The box of unwrapped texels the brush can reach
 CenterTexelX:=floor(Center.x);
 CenterTexelY:=floor(Center.y);
 Extent:=Min(ceil(((Outer16/16.0)+RaggedTexels)*Stretch)+2,(aResolution shr 1)-1);
 BoxX0:=CenterTexelX-Extent;
 BoxY0:=CenterTexelY-Extent;
 BoxX1:=CenterTexelX+Extent;
 BoxY1:=CenterTexelY+Extent;

 // One window per tile of the mirrored tiling the box reaches into
 CountWindows:=0;
 for TileY:=-1 to 1 do begin
  TileY0:=Max(BoxY0,TileY*aResolution);
  TileY1:=Min(BoxY1,((TileY+1)*aResolution)-1);
  if TileY0>TileY1 then begin
   continue;
  end;
  for TileX:=-1 to 1 do begin
   TileX0:=Max(BoxX0,TileX*aResolution);
   TileX1:=Min(BoxX1,((TileX+1)*aResolution)-1);
   if (TileX0>TileX1) or (CountWindows>=MaxWindows) then begin
    continue;
   end;
   PushConstants:=@aWindows[CountWindows];
   if ((TileX+TileY) and 1)=0 then begin
    PushConstants^.Mirror:=0;
    PushConstants^.ImageOffsetX:=TileX*aResolution;
    PushConstants^.ImageOffsetY:=TileY*aResolution;
    X0:=TileX0-PushConstants^.ImageOffsetX;
    Y0:=TileY0-PushConstants^.ImageOffsetY;
   end else begin
    PushConstants^.Mirror:=1;
    PushConstants^.ImageOffsetX:=((TileX+1)*aResolution)-1;
    PushConstants^.ImageOffsetY:=((TileY+1)*aResolution)-1;
    X0:=PushConstants^.ImageOffsetX-TileX1;
    Y0:=PushConstants^.ImageOffsetY-TileY1;
   end;
   X1:=X0+(TileX1-TileX0);
   Y1:=Y0+(TileY1-TileY0);
   PushConstants^.WindowOriginX:=X0;
   PushConstants^.WindowOriginY:=Y0;
   PushConstants^.WindowSizeX:=(X1-X0)+1;
   PushConstants^.WindowSizeY:=(Y1-Y0)+1;
   PushConstants^.Operation:=aBrush.Operation;
   PushConstants^.CenterX:=round(Center.x*16.0);
   PushConstants^.CenterY:=round(Center.y*16.0);
   PushConstants^.InnerRadius:=Inner16;
   PushConstants^.OuterRadius:=Outer16;
   PushConstants^.Metric00:=Metric[0,0];
   PushConstants^.Metric01:=Metric[0,1];
   PushConstants^.Metric10:=Metric[1,0];
   PushConstants^.Metric11:=Metric[1,1];
   PushConstants^.Amount:=aBrush.Amount;
   PushConstants^.Target:=aBrush.Target;
   PushConstants^.RaggedAmplitude:=Ragged16;
   PushConstants^.Seed:=aBrush.Seed;
   inc(CountWindows);
  end;
 end;

 // At a fold point two images can reach the same texel. Keep the two
 // differences and one intersection (Mirror 2, the stronger of the two weights).
 Primary:=0;
 while Primary<CountWindows do begin
  if (aWindows[Primary].Mirror=0) and (aWindows[Primary].ImageOffsetX=0) and (aWindows[Primary].ImageOffsetY=0) then begin
   for Mirrored:=0 to CountWindows-1 do begin
    if (aWindows[Mirrored].Mirror=1) and Overlap(aWindows[Primary],aWindows[Mirrored]) then begin
     Outside(aWindows[Primary]);
     Outside(aWindows[Mirrored]);
     aWindows[Mirrored].Mirror:=2;
     aWindows[Mirrored].WindowOriginX:=Left;
     aWindows[Mirrored].WindowOriginY:=Top;
     aWindows[Mirrored].WindowSizeX:=Right-Left;
     aWindows[Mirrored].WindowSizeY:=Bottom-Top;
     dec(CountWindows);
     aWindows[Primary]:=aWindows[CountWindows];
     dec(Primary);
     break;
    end;
   end;
  end;
  inc(Primary);
 end;

 result:=CountWindows;

end;

class function TpvScene3DPlanetSnowSand.AtmosphereWeightAt(const aWeights:TCPUValues;const aResolution,aX,aY:TpvInt32):TpvInt32;
begin
 // The nearest weight, the same integer arithmetic as planet_snow_brush.comp
 if length(aWeights)<(AtmosphereWeightResolution*AtmosphereWeightResolution) then begin
  result:=255;
 end else begin
  result:=Min(TpvInt32(aWeights[(((aY*AtmosphereWeightResolution) div aResolution)*AtmosphereWeightResolution)+
                                ((aX*AtmosphereWeightResolution) div aResolution)]),255);
 end;
end;

//class function TpvScene3DPlanetSnowSand.ApplyBrushTexel(const aPushConstants:TBrushPushConstants;const aTargetX,aTargetY,aOld,aMinimum,aMaximum:TpvInt32):TpvInt32;
class function TpvScene3DPlanetSnowSand.ApplyBrushTexel(const aPushConstants:TBrushPushConstants;const aTargetX,aTargetY,aOld,aMinimum,aMaximum:TpvInt32;const aWeight:TpvInt32):TpvInt32;
var Operation,Range,n,d,t,t2,s,DistanceSquared,InnerSquared,OuterSquared:TpvUInt32;
    UnwrappedX,UnwrappedY,Weight,InnerRadius,OuterRadius,Noise,Offset,dx,dy,ix,iy,Shift:TpvInt32;
    Amount:TpvInt32;

 function WeightAt(const aX,aY:TpvInt32):TpvInt32;
 begin
  // planetSnowBrushWeight
  InnerRadius:=aPushConstants.InnerRadius;
  OuterRadius:=aPushConstants.OuterRadius;
  if (aPushConstants.Operation and FlagRagged)<>0 then begin
   Noise:=SARLongint((SnowSandBrushValueNoise(aTargetX,aTargetY,4,aPushConstants.Seed)*22938)+
                     (SnowSandBrushValueNoise(aTargetX,aTargetY,2,aPushConstants.Seed xor TpvUInt32($9e3779b9))*9830),15);
   Offset:=SARLongint(Noise*TpvInt32(aPushConstants.RaggedAmplitude),15);
   InnerRadius:=Max(InnerRadius+Offset,0);
   OuterRadius:=Max(OuterRadius+Offset,InnerRadius+1);
  end;
  dx:=(aX shl 4)-aPushConstants.CenterX;
  dy:=(aY shl 4)-aPushConstants.CenterY;
  ix:=SARLongint((aPushConstants.Metric00*dx)+(aPushConstants.Metric01*dy),14);
  iy:=SARLongint((aPushConstants.Metric10*dx)+(aPushConstants.Metric11*dy),14);
  DistanceSquared:=TpvUInt32(TpvInt32(ix*ix))+TpvUInt32(TpvInt32(iy*iy));
  InnerSquared:=TpvUInt32(TpvInt32(InnerRadius*InnerRadius));
  OuterSquared:=TpvUInt32(TpvInt32(OuterRadius*OuterRadius));
  if DistanceSquared>=OuterSquared then begin
   result:=0;
  end else if DistanceSquared<=InnerSquared then begin
   result:=32768;
  end else begin
   Range:=OuterSquared-InnerSquared;
   Shift:=Max(SnowSandMostSignificantBit(Range)-14,0);
   n:=(DistanceSquared-InnerSquared) shr Shift;
   d:=Range shr Shift;
   t:=Min((n shl 15) div d,TpvUInt32(32767));
   t2:=(t*t) shr 15;
   s:=(t2*(TpvUInt32(98304)-(t shl 1))) shr 15;
   result:=TpvInt32(TpvUInt32(32768)-Min(s,TpvUInt32(32768)));
  end;

 end;

begin

 Operation:=aPushConstants.Operation and OperationMask;

 result:=aOld;

 if Operation=OperationGlobalAddCapped then begin

  // Weighted per place: its share of the amount, rounded, none at weight 0
  if (aPushConstants.Operation and FlagWeighted)<>0 then begin
   Amount:=((aPushConstants.Amount*Min(Max(aWeight,0),255))+127) div 255;
  end else begin
   Amount:=aPushConstants.Amount;
  end;
  //result:=Min(aOld+aPushConstants.Amount,Max(aOld,aPushConstants.Target));
  result:=Min(aOld+Amount,Max(aOld,aPushConstants.Target));

 end else if Operation=OperationGlobalSet then begin

  result:=aPushConstants.Target;

 end else begin

  if aPushConstants.Mirror<>0 then begin
   UnwrappedX:=aPushConstants.ImageOffsetX-aTargetX;
   UnwrappedY:=aPushConstants.ImageOffsetY-aTargetY;
  end else begin
   UnwrappedX:=aTargetX+aPushConstants.ImageOffsetX;
   UnwrappedY:=aTargetY+aPushConstants.ImageOffsetY;
  end;

  Weight:=WeightAt(UnwrappedX,UnwrappedY);
  if aPushConstants.Mirror=2 then begin
   Weight:=Max(Weight,WeightAt(aTargetX,aTargetY));
  end;
  if Weight>0 then begin
   case Operation of
    OperationAdd:begin
     result:=aOld+SARLongint(aPushConstants.Amount*Weight,15);
     if aPushConstants.Amount>0 then begin
      result:=Min(result,Max(aOld,SARLongint(aPushConstants.Target*Weight,15)));
     end;
    end;
    OperationPressTo:begin
     result:=aOld+SARLongint((Min(aOld,aPushConstants.Target)-aOld)*Weight,15);
    end;
    OperationRelaxToZero:begin
     result:=aOld-SARLongint(aOld*SARLongint(aPushConstants.Amount*Weight,15),15);
    end;
    else begin
    end;
   end;
  end;

 end;

 result:=Min(Max(result,aMinimum),aMaximum);

end;

//class procedure TpvScene3DPlanetSnowSand.ApplyWindow(var aValues:TCPUValues;const aResolution:TpvInt32;const aSigned:Boolean;const aPushConstants:TBrushPushConstants);
class procedure TpvScene3DPlanetSnowSand.ApplyWindow(var aValues:TCPUValues;const aResolution:TpvInt32;const aSigned:Boolean;const aPushConstants:TBrushPushConstants;const aWeights:TCPUValues);
var x,y,TargetX,TargetY,Old,New,Minimum,Maximum:TpvInt32;
    Value:PpvUInt16;
begin
 if aSigned then begin
  Minimum:=SandMinimum;
  Maximum:=SandMaximum;
 end else begin
  Minimum:=0;
  Maximum:=SnowMaximum;
 end;
 for y:=0 to TpvInt32(aPushConstants.WindowSizeY)-1 do begin
  TargetY:=TpvInt32(aPushConstants.WindowOriginY)+y;
  if (TargetY<0) or (TargetY>=aResolution) then begin
   continue;
  end;
  for x:=0 to TpvInt32(aPushConstants.WindowSizeX)-1 do begin
   TargetX:=TpvInt32(aPushConstants.WindowOriginX)+x;
   if (TargetX<0) or (TargetX>=aResolution) then begin
    continue;
   end;
   Value:=@aValues[(TargetY*aResolution)+TargetX];
   if aSigned then begin
    Old:=TpvInt16(Value^);
   end else begin
    Old:=Value^;
   end;
   //New:=ApplyBrushTexel(aPushConstants,TargetX,TargetY,Old,Minimum,Maximum);
   New:=ApplyBrushTexel(aPushConstants,TargetX,TargetY,Old,Minimum,Maximum,AtmosphereWeightAt(aWeights,aResolution,TargetX,TargetY));
   Value^:=TpvUInt16(New and $ffff);
  end;
 end;
end;

function TpvScene3DPlanetSnowSand.TileOf(const aX,aY:TpvInt32):TpvInt32;
begin
 result:=((aY div TileSize)*fTilesPerSide)+(aX div TileSize);
end;

// A texel of the CPU side (signed for the sand map), its state joined into aState (under fLock)
function TpvScene3DPlanetSnowSand.GetTexel(const aMap:TMapKind;const aX,aY:TpvInt32;var aState:TValueState):TpvInt32;
var Tile:PTile;
    Raw:TpvUInt16;
    State:TValueState;
begin
 Tile:=@fTiles[aMap][TileOf(aX,aY)];
 if length(Tile^.Values)=0 then begin
  Raw:=Tile^.Uniform;
 end else begin
  Raw:=Tile^.Values[((aY mod TileSize)*TileSize)+(aX mod TileSize)];
 end;
 State:=Tile^.State;
 if (State=TValueState.Exact) and (Tile^.LastSeq>Tile^.KnownSeq) then begin
  State:=TValueState.Stale;
 end;
 if ord(State)>ord(aState) then begin
  aState:=State;
 end;
 if State=TValueState.Unknown then begin
  result:=0;
 end else if aMap=TMapKind.Sand then begin
  result:=TpvInt16(Raw);
 end else begin
  result:=Raw;
 end;
end;

procedure TpvScene3DPlanetSnowSand.MaterializeTile(var aTile:TTile);
var Index:TpvSizeInt;
begin
 if length(aTile.Values)=0 then begin
  SetLength(aTile.Values,TileSize*TileSize);
  for Index:=0 to length(aTile.Values)-1 do begin
   aTile.Values[Index]:=aTile.Uniform;
  end;
 end;
end;

// A tile whose texels all hold the same value back to one value
procedure TpvScene3DPlanetSnowSand.CompactTile(var aTile:TTile);
var Index:TpvSizeInt;
    Value:TpvUInt16;
begin
 if length(aTile.Values)>0 then begin
  Value:=aTile.Values[0];
  for Index:=1 to length(aTile.Values)-1 do begin
   if aTile.Values[Index]<>Value then begin
    exit;
   end;
  end;
  aTile.Values:=nil;
  aTile.Uniform:=Value;
 end;
end;

// A brush on the CPU tiles (CPUTwin, under fLock): the planet-wide ones in parallel over the tiles, the local ones
// over the texels of their windows
procedure TpvScene3DPlanetSnowSand.ApplyBrushOnTiles(const aMap:TMapKind;const aBrush:TBrush;const aSeq:TpvUInt64);
var Windows:TBrushWindows;
    CountWindows,WindowIndex,x,y,TargetX,TargetY,TileIndex,Old,New,Minimum,Maximum:TpvInt32;
    Operation:TpvUInt32;
    Data:TSnowSandGlobalParallelForData;
    Window:PBrushPushConstants;
    Tile:PTile;
    Value:PpvUInt16;
    StartTime:TpvHighResolutionTime;
begin
 CountWindows:=BuildBrushWindows(aBrush,fResolution,Windows);
 if CountWindows=0 then begin
  exit;
 end;
 if aMap=TMapKind.Sand then begin
  Minimum:=SandMinimum;
  Maximum:=SandMaximum;
 end else begin
  Minimum:=0;
  Maximum:=SnowMaximum;
 end;
 Operation:=aBrush.Operation and OperationMask;
 if (Operation=OperationGlobalAddCapped) or (Operation=OperationGlobalSet) then begin
  if assigned(pvApplication) then begin
   StartTime:=pvApplication.HighResolutionTimer.GetTime;
  end else begin
   StartTime:=0;
  end;
  Data.Instance:=self;
  Data.Tiles:=@fTiles[aMap][0];
  Data.Minimum:=Minimum;
  Data.Maximum:=Maximum;
  Data.Signed:=aMap=TMapKind.Sand;
  Data.Seq:=aSeq;
  Data.PushConstants:=Windows[0];
  if (aBrush.Operation and FlagWeighted)<>0 then begin
   Data.Weights:=aBrush.Weights;
  end else begin
   Data.Weights:=nil;
  end;
  Data.Resolution:=fResolution;
  Data.TilesPerSide:=fTilesPerSide;
  if (not fSnapshotPending) and assigned(pvApplication) and assigned(pvApplication.PasMPInstance) then begin
   pvApplication.PasMPInstance.Invoke(pvApplication.PasMPInstance.ParallelFor(@Data,
                                                                              0,
                                                                              length(fTiles[aMap])-1,
                                                                              TpvScene3DPlanetSnowSandGlobalParallelForMethod,
                                                                              64,
                                                                              PasMPDefaultDepth,
                                                                              nil,
                                                                              0,
                                                                              0,
                                                                              0,
                                                                              false,
                                                                              PasMPAffinityMaskAll,
                                                                              PasMPAffinityMaskNone));
  end else begin
   TpvScene3DPlanetSnowSandGlobalParallelForMethod(nil,0,@Data,0,length(fTiles[aMap])-1);
  end;
  inc(fGeneration);
  if assigned(pvApplication) then begin
   LogCPUCost(pvApplication.HighResolutionTimer.GetTime-StartTime);
  end;
 end else begin
  for WindowIndex:=0 to CountWindows-1 do begin
   Window:=@Windows[WindowIndex];
   for y:=0 to TpvInt32(Window^.WindowSizeY)-1 do begin
    TargetY:=TpvInt32(Window^.WindowOriginY)+y;
    if (TargetY<0) or (TargetY>=fResolution) then begin
     continue;
    end;
    for x:=0 to TpvInt32(Window^.WindowSizeX)-1 do begin
     TargetX:=TpvInt32(Window^.WindowOriginX)+x;
     if (TargetX<0) or (TargetX>=fResolution) then begin
      continue;
     end;
     TileIndex:=TileOf(TargetX,TargetY);
     Tile:=@fTiles[aMap][TileIndex];
     if aSeq<=Tile^.ReplayAfter then begin
      continue;
     end;
     if Tile^.LastSeq<>aSeq then begin
      // The first texel of this brush in the tile
      MaterializeTile(Tile^);
      Tile^.LastSeq:=aSeq;
      Tile^.KnownSeq:=aSeq;
      inc(Tile^.Generation);
     end;
     Value:=@Tile^.Values[((TargetY mod TileSize)*TileSize)+(TargetX mod TileSize)];
     if aMap=TMapKind.Sand then begin
      Old:=TpvInt16(Value^);
     end else begin
      Old:=Value^;
     end;
     New:=ApplyBrushTexel(Window^,TargetX,TargetY,Old,Minimum,Maximum);
     Value^:=TpvUInt16(New and $ffff);
    end;
   end;
  end;
  inc(fGeneration);
 end;
end;

// A brush the CPU tiles do not follow at once (GPUTruth, under fLock): the tiles it reaches are stale from now on
procedure TpvScene3DPlanetSnowSand.MarkBrushOnTiles(const aMap:TMapKind;const aBrush:TBrush;const aSeq:TpvUInt64);
var Windows:TBrushWindows;
    CountWindows,WindowIndex,TileX,TileY,TileIndex:TpvInt32;
    Operation:TpvUInt32;
    Window:PBrushPushConstants;
begin
 Operation:=aBrush.Operation and OperationMask;
 if (Operation=OperationGlobalAddCapped) or (Operation=OperationGlobalSet) then begin
  for TileIndex:=0 to length(fTiles[aMap])-1 do begin
   fTiles[aMap][TileIndex].LastSeq:=aSeq;
  end;
 end else begin
  CountWindows:=BuildBrushWindows(aBrush,fResolution,Windows);
  for WindowIndex:=0 to CountWindows-1 do begin
   Window:=@Windows[WindowIndex];
   for TileY:=TpvInt32(Window^.WindowOriginY) div TileSize to (TpvInt32(Window^.WindowOriginY+Window^.WindowSizeY)-1) div TileSize do begin
    for TileX:=TpvInt32(Window^.WindowOriginX) div TileSize to (TpvInt32(Window^.WindowOriginX+Window^.WindowSizeX)-1) div TileSize do begin
     if (TileX>=0) and (TileX<fTilesPerSide) and (TileY>=0) and (TileY<fTilesPerSide) then begin
      fTiles[aMap][(TileY*fTilesPerSide)+TileX].LastSeq:=aSeq;
     end;
    end;
   end;
  end;
 end;
end;

// A command at the end of the list (under fLock, or in the constructor)
procedure TpvScene3DPlanetSnowSand.PushCommand(const aCommand:TCommand);
var Index:TpvSizeInt;
begin
 // The recorded commands at the front given back once they are half of the list
 if (fCommandHead>0) and ((fCommandHead*2)>=(fCommandHead+fCountCommands)) then begin
  for Index:=0 to fCountCommands-1 do begin
   fCommands[Index]:=fCommands[fCommandHead+Index];
  end;
  for Index:=fCountCommands to (fCommandHead+fCountCommands)-1 do begin
   fCommands[Index].Values:=nil;
   fCommands[Index].Brush.Weights:=nil;
  end;
  fCommandHead:=0;
 end;
 if length(fCommands)<=(fCommandHead+fCountCommands) then begin
  SetLength(fCommands,Max(16,(fCommandHead+fCountCommands+1)*2));
 end;
 fCommands[fCommandHead+fCountCommands]:=aCommand;
 inc(fCountCommands);
end;

procedure TpvScene3DPlanetSnowSand.EnqueueBrush(const aMap:TMapKind;const aBrush:TBrush);
var Windows:TBrushWindows;
    Command:TCommand;
begin
 if BuildBrushWindows(aBrush,fResolution,Windows)=0 then begin
  exit;
 end;
 fLock.Acquire;
 try
  inc(fSeq);
  if fMode=TMode.CPUTwin then begin
   ApplyBrushOnTiles(aMap,aBrush,fSeq);
  end else begin
   MarkBrushOnTiles(aMap,aBrush,fSeq);
   if fSnapshotPending then begin
    if length(fReplay)<=fReplayCount then begin
     SetLength(fReplay,(fReplayCount+1)*2);
    end;
    fReplay[fReplayCount].Map:=aMap;
    fReplay[fReplayCount].Seq:=fSeq;
    fReplay[fReplayCount].Brush:=aBrush;
    inc(fReplayCount);
   end;
  end;
  Command.Kind:=TCommandKind.Brush;
  Command.Map:=aMap;
  Command.Seq:=fSeq;
  Command.Brush:=aBrush;
  Command.TileIndex:=-1;
  Command.Values:=nil;
  Command.Value:=0;
  PushCommand(Command);
  fHasData[aMap]:=true;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetSnowSand.Add(const aMap:TMapKind;const aPosition:TpvVector3;const aRadius,aBorderRadius,aAmount,aMaxDepth:TpvFloat;const aRagged:Boolean);
var Brush:TBrush;
    Radius:TpvFloat;
begin
 Radius:=aPosition.Length;
 if (Radius<1e-3) or (aRadius<0.0) or ((aRadius+aBorderRadius)<=0.0) or (aAmount=0.0) then begin
  exit;
 end;
 Brush.Operation:=OperationAdd;
 if aRagged then begin
  Brush.Operation:=Brush.Operation or FlagRagged;
 end;
 if aMap=TMapKind.Sand then begin
  Brush.Operation:=Brush.Operation or FlagSigned;
 end;
 Brush.Direction:=aPosition/Radius;
 Brush.PlanetRadius:=Radius;
 Brush.Radius:=aRadius;
 Brush.BorderRadius:=Max(aBorderRadius,0.0);
 Brush.Amount:=Min(Max(round(aAmount*UnitsPerMeter),-65535),65535);
 Brush.Target:=Min(Max(round(Max(aMaxDepth,0.0)*UnitsPerMeter),0),65535);
 fLock.Acquire;
 try
  fSeed:=(fSeed*1664525)+1013904223;
  Brush.Seed:=fSeed;
 finally
  fLock.Release;
 end;
 EnqueueBrush(aMap,Brush);
end;

procedure TpvScene3DPlanetSnowSand.PressTo(const aMap:TMapKind;const aPosition:TpvVector3;const aRadius,aBorderRadius,aDepth:TpvFloat);
var Brush:TBrush;
    Radius:TpvFloat;
begin
 Radius:=aPosition.Length;
 // Nothing to press while the map is empty and the press would not go below zero, so feet cost nothing then
 if (Radius<1e-3) or (aRadius<0.0) or ((aRadius+aBorderRadius)<=0.0) or ((not fHasData[aMap]) and (aDepth>=0.0)) then begin
  exit;
 end;
 Brush.Operation:=OperationPressTo;
 if aMap=TMapKind.Sand then begin
  Brush.Operation:=Brush.Operation or FlagSigned;
 end;
 Brush.Direction:=aPosition/Radius;
 Brush.PlanetRadius:=Radius;
 Brush.Radius:=aRadius;
 Brush.BorderRadius:=Max(aBorderRadius,0.0);
 Brush.Amount:=0;
 if aMap=TMapKind.Sand then begin
  Brush.Target:=Min(Max(round(aDepth*UnitsPerMeter),SandMinimum),SandMaximum);
 end else begin
  Brush.Target:=Min(Max(round(aDepth*UnitsPerMeter),0),SnowMaximum);
 end;
 Brush.Seed:=0;
 EnqueueBrush(aMap,Brush);
end;

procedure TpvScene3DPlanetSnowSand.RelaxToZero(const aMap:TMapKind;const aPosition:TpvVector3;const aRadius,aRate:TpvFloat);
var Brush:TBrush;
    Radius:TpvFloat;
begin
 Radius:=aPosition.Length;
 if (Radius<1e-3) or (aRadius<=0.0) or (aRate<=0.0) or not fHasData[aMap] then begin
  exit;
 end;
 Brush.Operation:=OperationRelaxToZero;
 if aMap=TMapKind.Sand then begin
  Brush.Operation:=Brush.Operation or FlagSigned;
 end;
 Brush.Direction:=aPosition/Radius;
 Brush.PlanetRadius:=Radius;
 Brush.Radius:=aRadius*0.8;
 Brush.BorderRadius:=aRadius*0.2;
 Brush.Amount:=Min(Max(round(aRate*32768.0),0),32768);
 Brush.Target:=0;
 Brush.Seed:=0;
 EnqueueBrush(aMap,Brush);
end;

procedure TpvScene3DPlanetSnowSand.AddEverywhere(const aMap:TMapKind;const aAmount,aCap:TpvFloat);
var Brush:TBrush;
begin
 if aAmount<=0.0 then begin
  exit;
 end;
 FillChar(Brush,SizeOf(TBrush),#0);
 Brush.Operation:=OperationGlobalAddCapped;
 if aMap=TMapKind.Sand then begin
  Brush.Operation:=Brush.Operation or FlagSigned;
  Brush.Target:=Min(Max(round(aCap*UnitsPerMeter),SandMinimum),SandMaximum);
 end else begin
  Brush.Target:=Min(Max(round(aCap*UnitsPerMeter),0),SnowMaximum);
 end;
 Brush.Amount:=Min(Max(round(aAmount*UnitsPerMeter),0),65535);
 EnqueueBrush(aMap,Brush);
end;

procedure TpvScene3DPlanetSnowSand.AddEverywhereByWeights(const aMap:TMapKind;const aAmount,aCap:TpvFloat;const aWeights:TCPUValues);
var Brush:TBrush;
    Index:TpvSizeInt;
    Any:Boolean;
begin
 if (aAmount<=0.0) or (length(aWeights)<>(AtmosphereWeightResolution*AtmosphereWeightResolution)) then begin
  exit;
 end;
 // Nothing to do where every weight is zero
 Any:=false;
 for Index:=0 to length(aWeights)-1 do begin
  if aWeights[Index]<>0 then begin
   Any:=true;
   break;
  end;
 end;
 if not Any then begin
  exit;
 end;
 FillChar(Brush,SizeOf(TBrush),#0);
 Brush.Operation:=OperationGlobalAddCapped or FlagWeighted;
 if aMap=TMapKind.Sand then begin
  Brush.Operation:=Brush.Operation or FlagSigned;
  Brush.Target:=Min(Max(round(aCap*UnitsPerMeter),SandMinimum),SandMaximum);
 end else begin
  Brush.Target:=Min(Max(round(aCap*UnitsPerMeter),0),SnowMaximum);
 end;
 Brush.Amount:=Min(Max(round(aAmount*UnitsPerMeter),0),65535);
 // A copy of its own, the caller may reuse its array
 Brush.Weights:=Copy(aWeights);
 EnqueueBrush(aMap,Brush);
end;

procedure TpvScene3DPlanetSnowSand.Clear(const aMap:TMapKind;const aValue:TpvFloat);
var Value:TpvInt32;
    Index:TpvSizeInt;
    Command:TCommand;
    Tile:PTile;
begin
 if aMap=TMapKind.Sand then begin
  Value:=Min(Max(round(aValue*UnitsPerMeter),SandMinimum),SandMaximum);
 end else begin
  Value:=Min(Max(round(aValue*UnitsPerMeter),0),SnowMaximum);
 end;
 fLock.Acquire;
 try
  inc(fSeq);
  // Every tile known at once in both modes
  for Index:=0 to length(fTiles[aMap])-1 do begin
   Tile:=@fTiles[aMap][Index];
   Tile^.Values:=nil;
   Tile^.Uniform:=TpvUInt16(Value and $ffff);
   Tile^.State:=TValueState.Exact;
   Tile^.KnownSeq:=fSeq;
   Tile^.LastSeq:=fSeq;
   inc(Tile^.Generation);
  end;
  fHasData[aMap]:=Value<>0;
  Command.Kind:=TCommandKind.Clear;
  Command.Map:=aMap;
  Command.Seq:=fSeq;
  FillChar(Command.Brush,SizeOf(TBrush),#0);
  Command.TileIndex:=-1;
  Command.Values:=nil;
  Command.Value:=Value;
  PushCommand(Command);
  inc(fGeneration);
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetSnowSand.GetValue(const aMap:TMapKind;const aPosition:TpvVector3;out aState:TValueState):TpvFloat;
var UV:TpvVector2;
    fx,fy,v00,v10,v01,v11:TpvDouble;
    ix,iy,ix1,iy1:TpvInt32;

 function Sample(const aX,aY:TpvInt32):TpvInt32;
 var X,Y:TpvInt32;
 begin
  WrapOctahedralTexelCoordinatesEx(aX,aY,fResolution,fResolution,X,Y);
  result:=GetTexel(aMap,X,Y,aState);
 end;

begin
 aState:=TValueState.Exact;
 result:=0.0;
 if aPosition.Length<1e-6 then begin
  exit;
 end;
 UV:=OctEqualAreaUnsignedEncode(aPosition.Normalize);
 fx:=UV.x*fResolution;
 fy:=UV.y*fResolution;
 ix:=trunc(fx);
 iy:=trunc(fy);
 ix1:=ix+1;
 iy1:=iy+1;
 fx:=fx-ix;
 fy:=fy-iy;
 fLock.Acquire;
 try
  if not fHasData[aMap] then begin
   exit;
  end;
  v00:=Sample(ix,iy);
  v10:=Sample(ix1,iy);
  v01:=Sample(ix,iy1);
  v11:=Sample(ix1,iy1);
 finally
  fLock.Release;
 end;
 result:=((((v00*(1.0-fx))+(v10*fx))*(1.0-fy))+(((v01*(1.0-fx))+(v11*fx))*fy))/UnitsPerMeter;
end;

function TpvScene3DPlanetSnowSand.GetValue(const aMap:TMapKind;const aPosition:TpvVector3):TpvFloat;
var State:TValueState;
begin
 result:=GetValue(aMap,aPosition,State);
end;

procedure TpvScene3DPlanetSnowSand.SetInterest(const aPoints:array of TpvVector4);
var PointIndex,Index:TpvSizeInt;
    Position:TpvVector3;
    UV:TpvVector2;
    PlanetRadius,NominalTexelSize:TpvDouble;
    CenterX,CenterY,Extent,TileX,TileY,TileIndex,X,Y:TpvInt32;
begin
 fLock.Acquire;
 try
  for Index:=0 to fCountInterest-1 do begin
   fInterestTiles[fInterestList[Index]]:=false;
  end;
  fCountInterest:=0;
  for PointIndex:=0 to length(aPoints)-1 do begin
   Position:=aPoints[PointIndex].xyz;
   PlanetRadius:=Position.Length;
   if PlanetRadius<1e-3 then begin
    continue;
   end;
   UV:=OctEqualAreaUnsignedEncode(Position/PlanetRadius);
   CenterX:=Min(Max(trunc(UV.x*fResolution),0),fResolution-1);
   CenterY:=Min(Max(trunc(UV.y*fResolution),0),fResolution-1);
   // The map is equal-area, its texels at most about twice as long in one direction as their nominal size
   NominalTexelSize:=(sqrt(4.0*PI)*PlanetRadius)/fResolution;
   Extent:=ceil(((Max(aPoints[PointIndex].w,0.0)/NominalTexelSize)*2.0)/TileSize)+1;
   Extent:=Min(Extent,fTilesPerSide);
   for TileY:=(CenterY div TileSize)-Extent to (CenterY div TileSize)+Extent do begin
    for TileX:=(CenterX div TileSize)-Extent to (CenterX div TileSize)+Extent do begin
     WrapOctahedralTexelCoordinatesEx(TileX*TileSize+(TileSize div 2),TileY*TileSize+(TileSize div 2),fResolution,fResolution,X,Y);
     TileIndex:=TileOf(X,Y);
     if not fInterestTiles[TileIndex] then begin
      fInterestTiles[TileIndex]:=true;
      if length(fInterestList)<=fCountInterest then begin
       SetLength(fInterestList,(fCountInterest+1)*2);
      end;
      fInterestList[fCountInterest]:=TileIndex;
      inc(fCountInterest);
     end;
    end;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetSnowSand.GetTile(const aMap:TMapKind;const aTileIndex:TpvInt32;out aValues:TCPUValues;out aState:TValueState);
var Index:TpvSizeInt;
    Tile:PTile;
begin
 aValues:=nil;
 SetLength(aValues,TileSize*TileSize);
 aState:=TValueState.Exact;
 if (aTileIndex<0) or (aTileIndex>=(fTilesPerSide*fTilesPerSide)) then begin
  FillChar(aValues[0],length(aValues)*SizeOf(TpvUInt16),#0);
  exit;
 end;
 fLock.Acquire;
 try
  Tile:=@fTiles[aMap][aTileIndex];
  if length(Tile^.Values)=0 then begin
   for Index:=0 to length(aValues)-1 do begin
    aValues[Index]:=Tile^.Uniform;
   end;
  end else begin
   Move(Tile^.Values[0],aValues[0],length(aValues)*SizeOf(TpvUInt16));
  end;
  aState:=Tile^.State;
  if (aState=TValueState.Exact) and (Tile^.LastSeq>Tile^.KnownSeq) then begin
   aState:=TValueState.Stale;
  end;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetSnowSand.GetTile(const aMap:TMapKind;const aTileIndex:TpvInt32;out aValues:TCPUValues);
var State:TValueState;
begin
 GetTile(aMap,aTileIndex,aValues,State);
end;

// A tile of the CPU side from aSource (TileSize² raw values), as the state of aSeq (under fLock)
procedure TpvScene3DPlanetSnowSand.StoreTile(const aMap:TMapKind;const aTileIndex:TpvInt32;const aSource:Pointer;const aSeq:TpvUInt64;const aFromReadback:Boolean);
var Tile:PTile;
    Changed:Boolean;
    Index:TpvSizeInt;
    Source:PpvUInt16Array;
begin
 Tile:=@fTiles[aMap][aTileIndex];
 Source:=aSource;
 // What it holds already compared, so that its change count only moves for a change
 Changed:=Tile^.State=TValueState.Unknown;
 if not Changed then begin
  if length(Tile^.Values)=0 then begin
   for Index:=0 to (TileSize*TileSize)-1 do begin
    if Source^[Index]<>Tile^.Uniform then begin
     Changed:=true;
     break;
    end;
   end;
  end else begin
   Changed:=not CompareMem(@Tile^.Values[0],Source,TileSize*TileSize*SizeOf(TpvUInt16));
  end;
 end;
 if Changed then begin
  SetLength(Tile^.Values,TileSize*TileSize);
  Move(Source^,Tile^.Values[0],TileSize*TileSize*SizeOf(TpvUInt16));
  CompactTile(Tile^);
  inc(Tile^.Generation);
  inc(fGeneration);
  if (length(Tile^.Values)>0) or (Tile^.Uniform<>0) then begin
   fHasData[aMap]:=true;
  end;
 end;
 Tile^.KnownSeq:=aSeq;
 if aFromReadback then begin
  if Tile^.LastSeq<=aSeq then begin
   Tile^.State:=TValueState.Exact;
  end else begin
   Tile^.State:=TValueState.Stale;
  end;
 end else begin
  Tile^.LastSeq:=aSeq;
  Tile^.State:=TValueState.Exact;
 end;
end;

procedure TpvScene3DPlanetSnowSand.SetTile(const aMap:TMapKind;const aTileIndex:TpvInt32;const aValues:TCPUValues);
var Command:TCommand;
begin
 if (aTileIndex<0) or (aTileIndex>=(fTilesPerSide*fTilesPerSide)) or (length(aValues)<(TileSize*TileSize)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  inc(fSeq);
  StoreTile(aMap,aTileIndex,@aValues[0],fSeq,false);
  Command.Kind:=TCommandKind.SetTile;
  Command.Map:=aMap;
  Command.Seq:=fSeq;
  FillChar(Command.Brush,SizeOf(TBrush),#0);
  Command.TileIndex:=aTileIndex;
  Command.Values:=Copy(aValues,0,TileSize*TileSize);
  Command.Value:=0;
  PushCommand(Command);
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetSnowSand.IsTileUniform(const aMap:TMapKind;const aTileIndex:TpvInt32;out aValue:TpvUInt16):Boolean;
var Index:TpvSizeInt;
    Tile:PTile;
begin
 aValue:=0;
 result:=false;
 if (aTileIndex<0) or (aTileIndex>=(fTilesPerSide*fTilesPerSide)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  Tile:=@fTiles[aMap][aTileIndex];
  if length(Tile^.Values)=0 then begin
   aValue:=Tile^.Uniform;
   result:=true;
  end else begin
   aValue:=Tile^.Values[0];
   for Index:=1 to length(Tile^.Values)-1 do begin
    if Tile^.Values[Index]<>aValue then begin
     exit;
    end;
   end;
   result:=true;
  end;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetSnowSand.GetTileGeneration(const aMap:TMapKind;const aTileIndex:TpvInt32):TpvUInt32;
begin
 if (aTileIndex>=0) and (aTileIndex<(fTilesPerSide*fTilesPerSide)) then begin
  fLock.Acquire;
  try
   result:=fTiles[aMap][aTileIndex].Generation;
  finally
   fLock.Release;
  end;
 end else begin
  result:=0;
 end;
end;

function TpvScene3DPlanetSnowSand.HasData(const aMap:TMapKind):Boolean;
begin
 result:=fHasData[aMap];
end;

function TpvScene3DPlanetSnowSand.CountPendingCommands:TpvSizeInt;
begin
 fLock.Acquire;
 try
  result:=fCountCommands;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetSnowSand.ResetSeed(const aSeed:TpvUInt32);
begin
 fLock.Acquire;
 try
  fSeed:=aSeed;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetSnowSand.SelfTest(const aQueue:TpvVulkanQueue;const aCommandBuffer:TpvVulkanCommandBuffer;const aFence:TpvVulkanFence;const aPlanetRadius:TpvFloat;out aReport:string):TpvInt64;
var Reference:TpvScene3DPlanetSnowSand;
    ModeIndex,Step,MapIndex:TpvSizeInt;
    Map:TMapKind;
    TileIndex:TpvInt32;
    Index:TpvSizeInt;
    Values,ReferenceValues:TCPUValues;
    Differences:TpvInt64;
    Instances:array[0..1] of TpvScene3DPlanetSnowSand;
    p:TpvVector3;
    OldMode:TMode;
    Weights:TCPUValues;
    WeightX,WeightY:TpvInt32;
const ModeNames:array[TMode] of string=('CPU twin','GPU truth');
begin
 result:=0;
 aReport:='';
 if not assigned(fVulkanDevice) then begin
  aReport:='no device';
  result:=-1;
  exit;
 end;
 OldMode:=fMode;
 Values:=nil;
 ReferenceValues:=nil;
 // The weights of the weighted planet-wide adds: none on one half, full and graded stripes on the other
 Weights:=nil;
 SetLength(Weights,AtmosphereWeightResolution*AtmosphereWeightResolution);
 for WeightY:=0 to AtmosphereWeightResolution-1 do begin
  for WeightX:=0 to AtmosphereWeightResolution-1 do begin
   if WeightX<(AtmosphereWeightResolution div 2) then begin
    Weights[(WeightY*AtmosphereWeightResolution)+WeightX]:=0;
   end else if ((WeightY shr 3) and 1)=0 then begin
    Weights[(WeightY*AtmosphereWeightResolution)+WeightX]:=255;
   end else begin
    Weights[(WeightY*AtmosphereWeightResolution)+WeightX]:=((WeightX*7)+(WeightY*3)) and 255;
   end;
  end;
 end;
 for ModeIndex:=0 to 1 do begin
  Reference:=TpvScene3DPlanetSnowSand.Create(nil,fResolution,1,TVkSharingMode(VK_SHARING_MODE_EXCLUSIVE),nil,TVkSharingMode(VK_SHARING_MODE_EXCLUSIVE),nil);
  try
   // Both from nothing, the same seed, the mode of this round
   fLock.Acquire;
   try
    fMode:=TMode(ModeIndex);
    fSwitchToCPUTwin:=false;
   finally
    fLock.Release;
   end;
   Instances[0]:=self;
   Instances[1]:=Reference;
   for MapIndex:=0 to 1 do begin
    Instances[MapIndex].Clear(TMapKind.Snow);
    Instances[MapIndex].Clear(TMapKind.Sand);
    Instances[MapIndex].ResetSeed($5eed1234+TpvUInt32(ModeIndex));
   end;
   // The brushes: local ones of every kind (ragged too), across the folds of the octahedral map, planet-wide ones
   for Step:=0 to 255 do begin
    for MapIndex:=0 to 1 do begin
     p:=TpvVector3.InlineableCreate(sin(Step*0.37),cos(Step*0.91),sin(Step*1.3)+0.2).Normalize*aPlanetRadius;
     case Step mod 8 of
      0:begin
       Instances[MapIndex].Add(TMapKind.Snow,p,2.0,1.5,0.2,1.0,true);
      end;
      1:begin
       Instances[MapIndex].PressTo(TMapKind.Snow,p,1.0,0.5,0.05);
      end;
      2:begin
       Instances[MapIndex].PressTo(TMapKind.Sand,p,1.0,0.5,-0.04);
      end;
      3:begin
       Instances[MapIndex].RelaxToZero(TMapKind.Sand,p,2.0,0.3);
      end;
      4:begin
       //Instances[MapIndex].AddEverywhere(TMapKind.Snow,0.002,0.5);
       if ((Step shr 3) and 1)=0 then begin
        Instances[MapIndex].AddEverywhere(TMapKind.Snow,0.002,0.5);
       end else begin
        Instances[MapIndex].AddEverywhereByWeights(TMapKind.Snow,0.002,0.5,Weights);
       end;
      end;
      5:begin
       Instances[MapIndex].Add(TMapKind.Snow,TpvVector3.InlineableCreate(0.0,0.3,-0.95).Normalize*aPlanetRadius,3.0,1.0,0.1,1.0,false);
      end;
      6:begin
       Instances[MapIndex].Add(TMapKind.Snow,TpvVector3.InlineableCreate(0.7,0.0,0.7).Normalize*aPlanetRadius,3.0,1.0,0.1,1.0,true);
      end;
      else begin
       Instances[MapIndex].Add(TMapKind.Sand,p,1.5,1.0,0.03,0.5,false);
      end;
     end;
    end;
   end;
   // The images whole: with the CPU twin the GPU truth just for reading back (the CPU side is complete)
   fLock.Acquire;
   try
    fMode:=TMode.GPUTruth;
   finally
    fLock.Release;
   end;
   // The CPU side of the CPU twin round kept, the read back may not change it
   Differences:=0;
   if ModeIndex=0 then begin
    for Map:=TMapKind.Snow to TMapKind.Sand do begin
     for TileIndex:=0 to (fTilesPerSide*fTilesPerSide)-1 do begin
      GetTile(Map,TileIndex,Values);
      Reference.GetTile(Map,TileIndex,ReferenceValues);
      for Index:=0 to length(Values)-1 do begin
       if Values[Index]<>ReferenceValues[Index] then begin
        inc(Differences);
       end;
      end;
     end;
    end;
    aReport:=aReport+ModeNames[TMode(ModeIndex)]+': '+IntToStr(Differences)+' texels of the CPU side differ from the reference; ';
    inc(result,Differences);
    Differences:=0;
   end;
   SnapshotNow(aQueue,aCommandBuffer,aFence);
   for Map:=TMapKind.Snow to TMapKind.Sand do begin
    for TileIndex:=0 to (fTilesPerSide*fTilesPerSide)-1 do begin
     GetTile(Map,TileIndex,Values);
     Reference.GetTile(Map,TileIndex,ReferenceValues);
     for Index:=0 to length(Values)-1 do begin
      if Values[Index]<>ReferenceValues[Index] then begin
       inc(Differences);
      end;
     end;
    end;
   end;
   aReport:=aReport+ModeNames[TMode(ModeIndex)]+': '+IntToStr(Differences)+' texels of the images differ from the reference; ';
   inc(result,Differences);
  finally
   FreeAndNil(Reference);
  end;
 end;
 Values:=nil;
 ReferenceValues:=nil;
 // The world without snow and sand again, in the mode it had
 Clear(TMapKind.Snow);
 Clear(TMapKind.Sand);
 fLock.Acquire;
 try
  fMode:=OldMode;
  fSwitchToCPUTwin:=false;
 finally
  fLock.Release;
 end;
 if result=0 then begin
  aReport:='passed: '+aReport;
 end else begin
  aReport:='FAILED: '+aReport;
 end;
end;

procedure TpvScene3DPlanetSnowSand.SaveToStream(const aMap:TMapKind;const aStream:TStream;const aFlags:TpvUInt32);
var Header:array[0..3] of TpvUInt32;
    TileIndex,CountTiles:TpvInt32;
    CountPosition,EndPosition:TpvInt64;
    UniformValue:TpvUInt16;
    Kind:TpvUInt8;
    Values:TCPUValues;
begin
 Header[0]:=fResolution;
 Header[1]:=TileSize;
 Header[2]:=aFlags;
 Header[3]:=0;
 CountPosition:=aStream.Position;
 aStream.WriteBuffer(Header,SizeOf(Header));
 CountTiles:=0;
 Values:=nil;
 for TileIndex:=0 to (fTilesPerSide*fTilesPerSide)-1 do begin
  if IsTileUniform(aMap,TileIndex,UniformValue) then begin
   if UniformValue=0 then begin
    continue;
   end;
   Kind:=1;
   aStream.WriteBuffer(TileIndex,SizeOf(TpvInt32));
   aStream.WriteBuffer(Kind,SizeOf(TpvUInt8));
   aStream.WriteBuffer(UniformValue,SizeOf(TpvUInt16));
  end else begin
   Kind:=2;
   GetTile(aMap,TileIndex,Values);
   aStream.WriteBuffer(TileIndex,SizeOf(TpvInt32));
   aStream.WriteBuffer(Kind,SizeOf(TpvUInt8));
   aStream.WriteBuffer(Values[0],TileSize*TileSize*SizeOf(TpvUInt16));
  end;
  inc(CountTiles);
 end;
 Values:=nil;
 EndPosition:=aStream.Position;
 Header[3]:=CountTiles;
 aStream.Position:=CountPosition;
 aStream.WriteBuffer(Header,SizeOf(Header));
 aStream.Position:=EndPosition;
end;

function TpvScene3DPlanetSnowSand.LoadFromStream(const aMap:TMapKind;const aStream:TStream;out aFlags:TpvUInt32):Boolean;
var Header:array[0..3] of TpvUInt32;
    TileIndex,Index:TpvInt32;
    CountTiles,TileCounter:TpvUInt32;
    Seen:TDirtyTiles;
    UniformValue:TpvUInt16;
    Kind:TpvUInt8;
    Values:TCPUValues;
begin
 result:=false;
 aFlags:=0;
 Clear(aMap);
 if aStream.Read(Header,SizeOf(Header))<>SizeOf(Header) then begin
  exit;
 end;
 if (Header[0]<>TpvUInt32(fResolution)) or (Header[1]<>TileSize) then begin
  // Another resolution, from a world made with another one: not taken (no resampling of the maps yet)
  if assigned(pvApplication) then begin
   pvApplication.Log(LOG_INFO,'TpvScene3DPlanetSnowSand.LoadFromStream','Snow or sand map of resolution '+IntToStr(Header[0])+' instead of '+IntToStr(fResolution)+' left out');
  end;
  exit;
 end;
 try
  CountTiles:=Header[3];
  if CountTiles>TpvUInt32(length(fTiles[aMap])) then begin
   exit;
  end;
  SetLength(Seen,length(fTiles[aMap]));
  Values:=nil;
  SetLength(Values,TileSize*TileSize);
  TileCounter:=0;
  while TileCounter<CountTiles do begin
   if (aStream.Read(TileIndex,SizeOf(TpvInt32))<>SizeOf(TpvInt32)) or
      (aStream.Read(Kind,SizeOf(TpvUInt8))<>SizeOf(TpvUInt8)) then begin
    exit;
   end;
   if (TileIndex<0) or (TileIndex>=length(Seen)) or Seen[TileIndex] then begin
    exit;
   end;
   Seen[TileIndex]:=true;
   case Kind of
    1:begin
     if aStream.Read(UniformValue,SizeOf(TpvUInt16))<>SizeOf(TpvUInt16) then begin
      exit;
     end;
     for Index:=0 to length(Values)-1 do begin
      Values[Index]:=UniformValue;
     end;
    end;
    2:begin
     if aStream.Read(Values[0],TileSize*TileSize*SizeOf(TpvUInt16))<>(TileSize*TileSize*SizeOf(TpvUInt16)) then begin
      exit;
     end;
    end;
    else begin
     exit;
    end;
   end;
   SetTile(aMap,TileIndex,Values);
   inc(TileCounter);
  end;
  Values:=nil;
  aFlags:=Header[2];
  result:=true;
 finally
  if not result then begin
   Clear(aMap);
  end;
 end;
end;

// Fix a lower bound once. A tile already exact needs no copy. Later Clear and
// SetTile replace its complete state. Only the later brushes need to be retained.
procedure TpvScene3DPlanetSnowSand.StartReadback;
var Map:TMapKind;
    Index:TpvSizeInt;
    Tile:PTile;
begin
 if fSnapshotPending then begin
  exit;
 end;
 fSnapshotPending:=true;
 fSnapshotSeq:=fSeq;
 fReplayCount:=0;
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  for Index:=0 to length(fTiles[Map])-1 do begin
   Tile:=@fTiles[Map][Index];
   if (Tile^.State=TValueState.Exact) and (Tile^.KnownSeq>=Tile^.LastSeq) then begin
    Tile^.KnownSeq:=fSnapshotSeq;
   end;
  end;
 end;
end;

// A moving footprint must not postpone the snapshot or the return to the CPU
// forever. Bring the tiles to the same seq under the lock, without stopping the GPU.
procedure TpvScene3DPlanetSnowSand.FinishReadback;
var Map:TMapKind;
    Index:TpvSizeInt;
    Tile:PTile;
begin
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  for Index:=0 to length(fTiles[Map])-1 do begin
   if fTiles[Map][Index].KnownSeq<fSnapshotSeq then begin
    exit;
   end;
  end;
 end;
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  for Index:=0 to length(fTiles[Map])-1 do begin
   Tile:=@fTiles[Map][Index];
   Tile^.ReplayAfter:=Tile^.KnownSeq;
   Tile^.LastSeq:=Tile^.KnownSeq;
   Tile^.State:=TValueState.Exact;
  end;
 end;
 for Index:=0 to fReplayCount-1 do begin
  ApplyBrushOnTiles(fReplay[Index].Map,fReplay[Index].Brush,fReplay[Index].Seq);
 end;
 fReplayCount:=0;
 fReplay:=nil;
 fSnapshotPending:=false;
 if fSwitchToCPUTwin then begin
  fSwitchToCPUTwin:=false;
  fMode:=TMode.CPUTwin;
 end;
end;

procedure TpvScene3DPlanetSnowSand.SetMode(const aMode:TMode);
begin
 fLock.Acquire;
 try
  if aMode=TMode.GPUTruth then begin
   // At once: the CPU side is complete, every tile known
   fSwitchToCPUTwin:=false;
   fMode:=TMode.GPUTruth;
  end else if fMode=TMode.GPUTruth then begin
   // Once every tile behind is read back (see ChooseReadbacks and Execute)
   fSwitchToCPUTwin:=true;
   StartReadback;
  end;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetSnowSand.BeginSnapshot;
begin
 fLock.Acquire;
 try
  if fMode=TMode.GPUTruth then begin
   StartReadback;
  end;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetSnowSand.SnapshotReady:Boolean;
begin
 fLock.Acquire;
 try
  result:=not fSnapshotPending;
 finally
  fLock.Release;
 end;
end;

// The read backs recorded when this in-flight frame was recorded last, done now, into the CPU side (under fLock)
procedure TpvScene3DPlanetSnowSand.ConsumeReadbacks(const aInFlightFrameIndex:TpvSizeInt);
var Index:TpvSizeInt;
    Readback:PReadback;
    MappedPointer,Source:Pointer;
begin
 if fCountReadbacks[aInFlightFrameIndex]=0 then begin
  exit;
 end;
 MappedPointer:=nil;
 if assigned(fReadbackBuffers[aInFlightFrameIndex]) then begin
  MappedPointer:=fReadbackBuffers[aInFlightFrameIndex].Memory.MapMemory(0,fReadbackBuffers[aInFlightFrameIndex].Size);
 end;
 try
  if assigned(MappedPointer) then begin
   fReadbackBuffers[aInFlightFrameIndex].Invalidate(MappedPointer,0,fReadbackBuffers[aInFlightFrameIndex].Size);
  end;
  for Index:=0 to fCountReadbacks[aInFlightFrameIndex]-1 do begin
   Readback:=@fReadbacks[aInFlightFrameIndex][Index];
   if assigned(MappedPointer) then begin
    Source:=Pointer(TpvPtrUInt(MappedPointer)+(TpvPtrUInt(Index)*TileSize*TileSize*SizeOf(TpvUInt16)));
   end else begin
    Source:=@fSoftwareReadbackValues[aInFlightFrameIndex][Index*TileSize*TileSize];
   end;
   // Unless the tile knows a later state already (a tile or a clear since, or a later read back)
   if fTiles[Readback^.Map][Readback^.TileIndex].KnownSeq<=Readback^.Seq then begin
    StoreTile(Readback^.Map,Readback^.TileIndex,Source,Readback^.Seq,true);
   end;
   if fTiles[Readback^.Map][Readback^.TileIndex].ReadbackSeq=Readback^.Seq then begin
    fTiles[Readback^.Map][Readback^.TileIndex].ReadbackSeq:=0;
   end;
  end;
 finally
  if assigned(MappedPointer) then begin
   fReadbackBuffers[aInFlightFrameIndex].Memory.UnmapMemory;
  end;
 end;
 fCountReadbacks[aInFlightFrameIndex]:=0;
end;

// The tiles read back with this frame (under fLock, after the commands of the frame are taken): first those of the
// points of interest that are behind, then, for a snapshot or the switch back to the CPU side, every tile behind; only
// tiles the commands recorded so far bring up to date, none with a read back of that state on its way
procedure TpvScene3DPlanetSnowSand.ChooseReadbacks(const aInFlightFrameIndex:TpvSizeInt);
var Pass,Count:TpvSizeInt;
    Map:TMapKind;
    Index,TileIndex:TpvSizeInt;
    Tile:PTile;
 function Wanted(const aTile:PTile):Boolean;
 begin
  if fSnapshotPending then begin
   result:=(aTile^.KnownSeq<fSnapshotSeq) and (fRecordedSeq>=fSnapshotSeq) and (aTile^.ReadbackSeq<fSnapshotSeq);
  end else begin
   result:=((aTile^.State<>TValueState.Exact) or (aTile^.LastSeq>aTile^.KnownSeq)) and
           (aTile^.LastSeq<=fRecordedSeq) and
           ((aTile^.ReadbackSeq=0) or (aTile^.ReadbackSeq<aTile^.LastSeq));
  end;
 end;
 procedure Take(const aMap:TMapKind;const aTileIndex:TpvSizeInt);
 begin
  fReadbacks[aInFlightFrameIndex][Count].Map:=aMap;
  fReadbacks[aInFlightFrameIndex][Count].TileIndex:=aTileIndex;
  fReadbacks[aInFlightFrameIndex][Count].Seq:=fRecordedSeq;
  fTiles[aMap][aTileIndex].ReadbackSeq:=fRecordedSeq;
  inc(Count);
 end;
begin
 Count:=0;
 if (fMode=TMode.GPUTruth) or fSwitchToCPUTwin or fSnapshotPending then begin
  for Pass:=0 to 1 do begin
   if (Pass=1) and not (fSwitchToCPUTwin or fSnapshotPending) then begin
    break;
   end;
   for Map:=TMapKind.Snow to TMapKind.Sand do begin
    if Pass=0 then begin
     for Index:=0 to fCountInterest-1 do begin
      if Count>=MaxReadbackTilesPerFrame then begin
       break;
      end;
      TileIndex:=fInterestList[Index];
      Tile:=@fTiles[Map][TileIndex];
      if Wanted(Tile) then begin
       Take(Map,TileIndex);
      end;
     end;
    end else begin
     for TileIndex:=0 to length(fTiles[Map])-1 do begin
      if Count>=MaxReadbackTilesPerFrame then begin
       break;
      end;
      Tile:=@fTiles[Map][TileIndex];
      if Wanted(Tile) then begin
       Take(Map,TileIndex);
      end;
     end;
    end;
   end;
  end;
 end;
 fCountReadbacks[aInFlightFrameIndex]:=Count;
end;

// A brush as it is recorded, for the lifted vertices of the ray tracing (under fLock)
procedure TpvScene3DPlanetSnowSand.MarkRaytracingBrush(const aBrush:TBrush);
var Windows:TBrushWindows;
    CountWindows,WindowIndex,TileX,TileY,TileIndex:TpvInt32;
    Operation,Amount:TpvUInt32;
    Window:PBrushPushConstants;
begin
 Operation:=aBrush.Operation and OperationMask;
 if Operation=OperationGlobalSet then begin
  fRaytracingAll:=true;
 end else if Operation=OperationGlobalAddCapped then begin
  Amount:=Min(abs(aBrush.Amount),65535);
  for TileIndex:=0 to length(fRaytracingChanges)-1 do begin
   if fRaytracingChanges[TileIndex]<TpvUInt32($7fff0000) then begin
    inc(fRaytracingChanges[TileIndex],Amount);
   end;
  end;
 end else begin
  CountWindows:=BuildBrushWindows(aBrush,fResolution,Windows);
  for WindowIndex:=0 to CountWindows-1 do begin
   Window:=@Windows[WindowIndex];
   for TileY:=TpvInt32(Window^.WindowOriginY) div TileSize to (TpvInt32(Window^.WindowOriginY+Window^.WindowSizeY)-1) div TileSize do begin
    for TileX:=TpvInt32(Window^.WindowOriginX) div TileSize to (TpvInt32(Window^.WindowOriginX+Window^.WindowSizeX)-1) div TileSize do begin
     if (TileX>=0) and (TileX<fTilesPerSide) and (TileY>=0) and (TileY<fTilesPerSide) then begin
      fRaytracingImmediate[(TileY*fTilesPerSide)+TileX]:=true;
     end;
    end;
   end;
  end;
 end;
end;

function TpvScene3DPlanetSnowSand.TakeRaytracingChanges(const aThreshold:TpvUInt32;var aTiles:TDirtyTiles):Boolean;
var TileIndex:TpvSizeInt;
begin
 fLock.Acquire;
 try
  result:=fRaytracingAll;
  if result then begin
   fRaytracingAll:=false;
   FillChar(fRaytracingChanges[0],length(fRaytracingChanges)*SizeOf(TpvUInt32),#0);
   FillChar(fRaytracingImmediate[0],length(fRaytracingImmediate)*SizeOf(Boolean),#0);
  end else begin
   for TileIndex:=0 to Min(length(fRaytracingChanges),length(aTiles))-1 do begin
    if fRaytracingImmediate[TileIndex] or (fRaytracingChanges[TileIndex]>=aThreshold) then begin
     aTiles[TileIndex]:=true;
     fRaytracingImmediate[TileIndex]:=false;
     fRaytracingChanges[TileIndex]:=0;
    end;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// The time of a planet-wide brush on the CPU tiles, logged every ten seconds as the count, the mean and the maximum
// (under fLock)
procedure TpvScene3DPlanetSnowSand.LogCPUCost(const aTime:TpvHighResolutionTime);
var Now_:TpvHighResolutionTime;
begin
 inc(fCPUCostTime,aTime);
 if fCPUCostMaximumTime<aTime then begin
  fCPUCostMaximumTime:=aTime;
 end;
 inc(fCPUCostCount);
 Now_:=pvApplication.HighResolutionTimer.GetTime;
 if fCPUCostLogTime=0 then begin
  fCPUCostLogTime:=Now_;
 end else if (Now_-fCPUCostLogTime)>=(pvApplication.HighResolutionTimer.SecondInterval*10) then begin
  pvApplication.Log(LOG_INFO,
                    'TpvScene3DPlanetSnowSand',
                    'CPU side: '+IntToStr(fCPUCostCount)+' planet-wide brushes in '+
                    FormatFloat('0.0',pvApplication.HighResolutionTimer.ToFloatSeconds(Now_-fCPUCostLogTime))+' s, mean '+
                    FormatFloat('0.000',(pvApplication.HighResolutionTimer.ToFloatSeconds(fCPUCostTime)*1000.0)/Max(fCPUCostCount,1))+' ms, maximum '+
                    FormatFloat('0.000',pvApplication.HighResolutionTimer.ToFloatSeconds(fCPUCostMaximumTime)*1000.0)+' ms');
  fCPUCostLogTime:=Now_;
  fCPUCostTime:=0;
  fCPUCostMaximumTime:=0;
  fCPUCostCount:=0;
 end;
end;

// See the declaration
procedure TpvScene3DPlanetSnowSand.WriteWeights(const aBuffer:TpvVulkanBuffer;const aOffset:TVkDeviceSize;const aBrush:TBrush;var aWindows:TBrushWindows;const aCountWindows:TpvInt32);
var MappedPointer:Pointer;
    Values:PpvUInt32;
    Index:TpvSizeInt;
    WindowIndex:TpvInt32;
    Address:TVkDeviceAddress;
begin
 if ((aBrush.Operation and FlagWeighted)=0) or (length(aBrush.Weights)<>(AtmosphereWeightResolution*AtmosphereWeightResolution)) then begin
  exit;
 end;
 MappedPointer:=aBuffer.Memory.MapMemory(aOffset,AtmosphereWeightResolution*AtmosphereWeightResolution*SizeOf(TpvUInt32));
 try
  Values:=MappedPointer;
  for Index:=0 to length(aBrush.Weights)-1 do begin
   Values^:=Min(TpvUInt32(aBrush.Weights[Index]),255);
   inc(Values);
  end;
 finally
  aBuffer.Memory.UnmapMemory;
 end;
 Address:=aBuffer.DeviceAddress+aOffset;
 for WindowIndex:=0 to aCountWindows-1 do begin
  aWindows[WindowIndex].WeightsAddressLow:=TpvUInt32(TpvUInt64(Address) and $ffffffff);
  aWindows[WindowIndex].WeightsAddressHigh:=TpvUInt32(TpvUInt64(Address) shr 32);
 end;
end;

// A command on the software image (no device)
procedure TpvScene3DPlanetSnowSand.RunOnSoftwareImage(const aCommand:TCommand);
var Windows:TBrushWindows;
    CountWindows,WindowIndex,Row,TileX,TileY:TpvInt32;
    Index:TpvSizeInt;
begin
 case aCommand.Kind of
  TCommandKind.Brush:begin
   CountWindows:=BuildBrushWindows(aCommand.Brush,fResolution,Windows);
   for WindowIndex:=0 to CountWindows-1 do begin
    //ApplyWindow(fSoftwareValues[aCommand.Map],fResolution,aCommand.Map=TMapKind.Sand,Windows[WindowIndex]);
    ApplyWindow(fSoftwareValues[aCommand.Map],fResolution,aCommand.Map=TMapKind.Sand,Windows[WindowIndex],aCommand.Brush.Weights);
   end;
  end;
  TCommandKind.SetTile:begin
   TileX:=aCommand.TileIndex mod fTilesPerSide;
   TileY:=aCommand.TileIndex div fTilesPerSide;
   for Row:=0 to TileSize-1 do begin
    Move(aCommand.Values[Row*TileSize],fSoftwareValues[aCommand.Map][(((TileY*TileSize)+Row)*fResolution)+(TileX*TileSize)],TileSize*SizeOf(TpvUInt16));
   end;
  end;
  TCommandKind.Clear:begin
   for Index:=0 to length(fSoftwareValues[aCommand.Map])-1 do begin
    fSoftwareValues[aCommand.Map][Index]:=TpvUInt16(aCommand.Value and $ffff);
   end;
  end;
  else begin
  end;
 end;
end;

procedure TpvScene3DPlanetSnowSand.Execute(const aCommandBuffer:TpvVulkanCommandBuffer;const aInFlightFrameIndex:TpvSizeInt);
type TRegions=array of TVkBufferImageCopy;
var Taken:TCommands;
    CountTaken,TakenIndex,WindowIndex,CountWindows,Row,TileX,TileY:TpvInt32;
    Index,BrushWindows,Uploads,ReadbackIndex:TpvSizeInt;
    Command:PCommand;
    Windows:TBrushWindows;
    UploadSlots:array of TpvInt32;
    MappedPointer:Pointer;
    ImageMemoryBarrier:TVkImageMemoryBarrier;
    BufferMemoryBarrier:TVkBufferMemoryBarrier;
    ClearColor:TVkClearColorValue;
    SubresourceRange:TVkImageSubresourceRange;
    Region:TVkBufferImageCopy;
    Readback:PReadback;
    Map:TMapKind;
    CountReadbacks:TpvSizeInt;
    Software:Boolean;
    WeightedTaken:Boolean;
 procedure Barrier(const aMap:TMapKind;const aDestinationStage:TVkPipelineStageFlags;const aDestinationAccess:TVkAccessFlags);
 begin
  ImageMemoryBarrier:=TVkImageMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT) or TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT) or
                                                   TVkAccessFlags(VK_ACCESS_TRANSFER_READ_BIT) or TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT),
                                                   aDestinationAccess,
                                                   VK_IMAGE_LAYOUT_GENERAL,
                                                   VK_IMAGE_LAYOUT_GENERAL,
                                                   VK_QUEUE_FAMILY_IGNORED,
                                                   VK_QUEUE_FAMILY_IGNORED,
                                                   fImages[aMap].VulkanImage.Handle,
                                                   SubresourceRange);
  aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),
                                    aDestinationStage,
                                    0,
                                    0,nil,
                                    0,nil,
                                    1,@ImageMemoryBarrier);
 end;
begin

 if (aInFlightFrameIndex<0) or (aInFlightFrameIndex>=fCountInFlightFrames) then begin
  exit;
 end;

 Software:=not assigned(fVulkanDevice);
 if (not Software) and not assigned(aCommandBuffer) then begin
  exit;
 end;

 Taken:=nil;
 CountTaken:=0;
 UploadSlots:=nil;

 fLock.Acquire;
 try

  // This in-flight frame is done: its commands and its read backs
  fCompletedSeq:=Max(fCompletedSeq,fSlotSeqs[aInFlightFrameIndex]);
  ConsumeReadbacks(aInFlightFrameIndex);

  // The switch back to the CPU side and the snapshot once every tile is read back
  if fSnapshotPending then begin
   FinishReadback;
  end;

  // The commands of this frame, in their order, up to the budget (the first one over it waits with all after it)
  BrushWindows:=0;
  WeightedTaken:=false;
  Uploads:=0;
  SetLength(Taken,Min(fCountCommands,MaxBrushWindowsPerFrame+MaxUploadTilesPerFrame+16));
  SetLength(UploadSlots,length(Taken));
  MappedPointer:=nil;
  try
   while (fCountCommands>0) and (CountTaken<length(Taken)) do begin
    Command:=@fCommands[fCommandHead];
    case Command^.Kind of
     TCommandKind.Brush:begin
      CountWindows:=BuildBrushWindows(Command^.Brush,fResolution,Windows);
      if (BrushWindows+CountWindows)>MaxBrushWindowsPerFrame then begin
       break;
      end;
      // One weighted add per frame, its weights have one buffer per in-flight frame
      if (Command^.Brush.Operation and FlagWeighted)<>0 then begin
       if WeightedTaken then begin
        break;
       end;
       WeightedTaken:=true;
      end;
      inc(BrushWindows,CountWindows);
      UploadSlots[CountTaken]:=-1;
     end;
     TCommandKind.SetTile:begin
      if Uploads>=MaxUploadTilesPerFrame then begin
       break;
      end;
      if not Software then begin
       if not assigned(MappedPointer) then begin
        MappedPointer:=fStagingBuffers[aInFlightFrameIndex].Memory.MapMemory(0,fStagingBuffers[aInFlightFrameIndex].Size);
       end;
       Move(Command^.Values[0],
            Pointer(TpvPtrUInt(MappedPointer)+(TpvPtrUInt(Uploads)*TileSize*TileSize*SizeOf(TpvUInt16)))^,
            TileSize*TileSize*SizeOf(TpvUInt16));
      end;
      UploadSlots[CountTaken]:=Uploads;
      inc(Uploads);
     end;
     else begin
      UploadSlots[CountTaken]:=-1;
     end;
    end;
    Taken[CountTaken]:=Command^;
    Command^.Values:=nil;
    Command^.Brush.Weights:=nil;
    inc(CountTaken);
    inc(fCommandHead);
    dec(fCountCommands);
    // What the images get, for the lifted vertices of the ray tracing
    case Taken[CountTaken-1].Kind of
     TCommandKind.Brush:begin
      MarkRaytracingBrush(Taken[CountTaken-1].Brush);
     end;
     TCommandKind.SetTile:begin
      fRaytracingImmediate[Taken[CountTaken-1].TileIndex]:=true;
     end;
     TCommandKind.Clear:begin
      fRaytracingAll:=true;
     end;
     else begin
     end;
    end;
    fRecordedSeq:=Taken[CountTaken-1].Seq;
   end;
  finally
   if assigned(MappedPointer) then begin
    fStagingBuffers[aInFlightFrameIndex].Memory.UnmapMemory;
   end;
  end;
  if fCountCommands=0 then begin
   fCommandHead:=0;
  end;
  fSlotSeqs[aInFlightFrameIndex]:=fRecordedSeq;

  // The tiles to read back with this frame
  ChooseReadbacks(aInFlightFrameIndex);
  CountReadbacks:=fCountReadbacks[aInFlightFrameIndex];

  // Without a device: everything on the software image at once, and what is read back taken from it now, as the
  // GPU would copy it after the commands of the frame
  if Software then begin
   for TakenIndex:=0 to CountTaken-1 do begin
    RunOnSoftwareImage(Taken[TakenIndex]);
   end;
   for ReadbackIndex:=0 to CountReadbacks-1 do begin
    Readback:=@fReadbacks[aInFlightFrameIndex][ReadbackIndex];
    TileX:=Readback^.TileIndex mod fTilesPerSide;
    TileY:=Readback^.TileIndex div fTilesPerSide;
    for Row:=0 to TileSize-1 do begin
     Move(fSoftwareValues[Readback^.Map][(((TileY*TileSize)+Row)*fResolution)+(TileX*TileSize)],
          fSoftwareReadbackValues[aInFlightFrameIndex][((ReadbackIndex*TileSize)+Row)*TileSize],
          TileSize*SizeOf(TpvUInt16));
    end;
   end;
  end;

 finally
  fLock.Release;
 end;

 if Software or ((CountTaken=0) and (CountReadbacks=0)) then begin
  Taken:=nil;
  exit;
 end;

 fVulkanDevice.DebugUtils.CmdBufLabelBegin(aCommandBuffer,'Planet SnowSand',[0.9,0.9,1.0,1.0]);

 SubresourceRange:=TVkImageSubresourceRange.Create(TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT),0,1,0,1);

 // The commands in their order, each after everything before on its map
 for TakenIndex:=0 to CountTaken-1 do begin
  Command:=@Taken[TakenIndex];
  case Command^.Kind of
   TCommandKind.Clear:begin
    Barrier(Command^.Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT));
    FillChar(ClearColor,SizeOf(TVkClearColorValue),#0);
    if Command^.Map=TMapKind.Sand then begin
     ClearColor.int32[0]:=Command^.Value;
    end else begin
     ClearColor.uint32[0]:=Command^.Value;
    end;
    aCommandBuffer.CmdClearColorImage(fImages[Command^.Map].VulkanImage.Handle,VK_IMAGE_LAYOUT_GENERAL,@ClearColor,1,@SubresourceRange);
   end;
   TCommandKind.SetTile:begin
    Barrier(Command^.Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT));
    FillChar(Region,SizeOf(TVkBufferImageCopy),#0);
    Region.bufferOffset:=TVkDeviceSize(UploadSlots[TakenIndex])*TileSize*TileSize*SizeOf(TpvUInt16);
    Region.bufferRowLength:=TileSize;
    Region.bufferImageHeight:=TileSize;
    Region.imageSubresource.aspectMask:=TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT);
    Region.imageSubresource.mipLevel:=0;
    Region.imageSubresource.baseArrayLayer:=0;
    Region.imageSubresource.layerCount:=1;
    Region.imageOffset.x:=(Command^.TileIndex mod fTilesPerSide)*TileSize;
    Region.imageOffset.y:=(Command^.TileIndex div fTilesPerSide)*TileSize;
    Region.imageOffset.z:=0;
    Region.imageExtent.width:=TileSize;
    Region.imageExtent.height:=TileSize;
    Region.imageExtent.depth:=1;
    aCommandBuffer.CmdCopyBufferToImage(fStagingBuffers[aInFlightFrameIndex].Handle,
                                        fImages[Command^.Map].VulkanImage.Handle,
                                        VK_IMAGE_LAYOUT_GENERAL,
                                        1,
                                        @Region);
   end;
   TCommandKind.Brush:begin
    CountWindows:=BuildBrushWindows(Command^.Brush,fResolution,Windows);
    if CountWindows>0 then begin
     aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fPipelines[Command^.Map].Handle);
     aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,
                                          fPipelineLayout.Handle,
                                          0,
                                          1,
                                          @fDescriptorSets[Command^.Map].Handle,
                                          0,
                                          nil);
     // At most one weighted add in the commands of a frame, see the taking of them above
     WriteWeights(fWeightBuffers[aInFlightFrameIndex],0,Command^.Brush,Windows,CountWindows);
     for WindowIndex:=0 to CountWindows-1 do begin
      Barrier(Command^.Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT) or TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT));
      aCommandBuffer.CmdPushConstants(fPipelineLayout.Handle,
                                      TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),
                                      0,
                                      SizeOf(TBrushPushConstants),
                                      @Windows[WindowIndex]);
      aCommandBuffer.CmdDispatch((Windows[WindowIndex].WindowSizeX+15) shr 4,(Windows[WindowIndex].WindowSizeY+15) shr 4,1);
     end;
    end;
   end;
   else begin
   end;
  end;
 end;

 // The read backs after all of it, into this frame's read back buffer
 if CountReadbacks>0 then begin
  for Map:=TMapKind.Snow to TMapKind.Sand do begin
   Barrier(Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_READ_BIT));
  end;
  for ReadbackIndex:=0 to CountReadbacks-1 do begin
   Readback:=@fReadbacks[aInFlightFrameIndex][ReadbackIndex];
   FillChar(Region,SizeOf(TVkBufferImageCopy),#0);
   Region.bufferOffset:=TVkDeviceSize(ReadbackIndex)*TileSize*TileSize*SizeOf(TpvUInt16);
   Region.bufferRowLength:=TileSize;
   Region.bufferImageHeight:=TileSize;
   Region.imageSubresource.aspectMask:=TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT);
   Region.imageSubresource.mipLevel:=0;
   Region.imageSubresource.baseArrayLayer:=0;
   Region.imageSubresource.layerCount:=1;
   Region.imageOffset.x:=(Readback^.TileIndex mod fTilesPerSide)*TileSize;
   Region.imageOffset.y:=(Readback^.TileIndex div fTilesPerSide)*TileSize;
   Region.imageOffset.z:=0;
   Region.imageExtent.width:=TileSize;
   Region.imageExtent.height:=TileSize;
   Region.imageExtent.depth:=1;
   aCommandBuffer.CmdCopyImageToBuffer(fImages[Readback^.Map].VulkanImage.Handle,
                                       VK_IMAGE_LAYOUT_GENERAL,
                                       fReadbackBuffers[aInFlightFrameIndex].Handle,
                                       1,
                                       @Region);
  end;
  BufferMemoryBarrier:=TVkBufferMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT),
                                                     TVkAccessFlags(VK_ACCESS_HOST_READ_BIT),
                                                     VK_QUEUE_FAMILY_IGNORED,
                                                     VK_QUEUE_FAMILY_IGNORED,
                                                     fReadbackBuffers[aInFlightFrameIndex].Handle,
                                                     0,
                                                     VK_WHOLE_SIZE);
  aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),
                                    TVkPipelineStageFlags(VK_PIPELINE_STAGE_HOST_BIT),
                                    0,
                                    0,nil,
                                    1,@BufferMemoryBarrier,
                                    0,nil);
 end;

 // For everything that reads the maps from here on
 for Map:=TMapKind.Snow to TMapKind.Sand do begin
  Barrier(Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT));
 end;

 fVulkanDevice.DebugUtils.CmdBufLabelEnd(aCommandBuffer);

 for Index:=0 to CountTaken-1 do begin
  Taken[Index].Values:=nil;
 end;
 Taken:=nil;

end;

procedure TpvScene3DPlanetSnowSand.FrameSubmitted(const aInFlightFrameIndex:TpvSizeInt);
begin
 if (aInFlightFrameIndex>=0) and (aInFlightFrameIndex<fCountInFlightFrames) then begin
  fLock.Acquire;
  try
   fSubmittedSeq:=Max(fSubmittedSeq,fSlotSeqs[aInFlightFrameIndex]);
  finally
   fLock.Release;
  end;
 end;
end;

// On the universal queue the barriers of the copy order it after earlier submissions.
// A command recorded into a frame that has not been submitted is not such a prefix.
procedure TpvScene3DPlanetSnowSand.LockSnapshot;
var WaitCount:TpvInt32;
begin
 for WaitCount:=0 to 200 do begin
  fLock.Acquire;
  if (fMode<>TMode.GPUTruth) or not assigned(fVulkanDevice) or (fSubmittedSeq>=fRecordedSeq) then begin
   exit;
  end;
  fLock.Release;
  Sleep(10);
 end;
 raise Exception.Create('Cannot save a snow or sand map before its frame has been submitted');
end;

// The critical section is recursive. Keep one cut for both streams including the
// checks for empty maps and the consumption of commands by SnapshotNow.
procedure TpvScene3DPlanetSnowSand.SaveMaps(const aQueue:TpvVulkanQueue;const aCommandBuffer:TpvVulkanCommandBuffer;const aFence:TpvVulkanFence;
                                           const aSnow,aSand:TStream;const aSandFlags:TpvUInt32);
begin
 LockSnapshot;
 try
  SnapshotNow(aQueue,aCommandBuffer,aFence);
  if HasData(TMapKind.Snow) then begin
   SaveToStream(TMapKind.Snow,aSnow,0);
  end;
  if (aSandFlags<>0) or HasData(TMapKind.Sand) then begin
   SaveToStream(TMapKind.Sand,aSand,aSandFlags);
  end;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetSnowSand.SnapshotNow(const aQueue:TpvVulkanQueue;const aCommandBuffer:TpvVulkanCommandBuffer;const aFence:TpvVulkanFence);
var Map:TMapKind;
    Index,TakenIndex:TpvSizeInt;
    TileIndex,Row,TileX,TileY,WindowIndex,CountWindows:TpvInt32;
    Command:PCommand;
    Windows:TBrushWindows;
    HostBuffer,UploadBuffer:TpvVulkanBuffer;
    MappedPointer:Pointer;
    ImageMemoryBarrier:TVkImageMemoryBarrier;
    BufferMemoryBarrier:TVkBufferMemoryBarrier;
    ClearColor:TVkClearColorValue;
    SubresourceRange:TVkImageSubresourceRange;
    Region:TVkBufferImageCopy;
    Values:TCPUValues;
    Uploads,CountUploads:TpvSizeInt;
    WeightBuffer:TpvVulkanBuffer;
    Weighted,CountWeighted:TpvSizeInt;
 procedure Barrier(const aMap:TMapKind;const aDestinationStage:TVkPipelineStageFlags;const aDestinationAccess:TVkAccessFlags);
 begin
  ImageMemoryBarrier:=TVkImageMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT) or TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT) or
                                                   TVkAccessFlags(VK_ACCESS_TRANSFER_READ_BIT) or TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT),
                                                   aDestinationAccess,
                                                   VK_IMAGE_LAYOUT_GENERAL,
                                                   VK_IMAGE_LAYOUT_GENERAL,
                                                   VK_QUEUE_FAMILY_IGNORED,
                                                   VK_QUEUE_FAMILY_IGNORED,
                                                   fImages[aMap].VulkanImage.Handle,
                                                   SubresourceRange);
  aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),
                                    aDestinationStage,
                                    0,
                                    0,nil,
                                    0,nil,
                                    1,@ImageMemoryBarrier);
 end;
begin

 WeightBuffer:=nil;

 if fMode<>TMode.GPUTruth then begin
  exit;
 end;

 // Without a device: the software image holds every command recorded so far; the rest run on it now, then every
 // tile taken from it
 if not assigned(fVulkanDevice) then begin
  fLock.Acquire;
  try
   if fCountCommands>0 then begin
    fRaytracingAll:=true;
   end;
   while fCountCommands>0 do begin
    RunOnSoftwareImage(fCommands[fCommandHead]);
    fRecordedSeq:=fCommands[fCommandHead].Seq;
    fCommands[fCommandHead].Values:=nil;
    fCommands[fCommandHead].Brush.Weights:=nil;
    inc(fCommandHead);
    dec(fCountCommands);
   end;
   fCommandHead:=0;
   fSubmittedSeq:=fRecordedSeq;
   Values:=nil;
   SetLength(Values,TileSize*TileSize);
   for Map:=TMapKind.Snow to TMapKind.Sand do begin
    for TileIndex:=0 to length(fTiles[Map])-1 do begin
     TileX:=TileIndex mod fTilesPerSide;
     TileY:=TileIndex div fTilesPerSide;
     for Row:=0 to TileSize-1 do begin
      Move(fSoftwareValues[Map][(((TileY*TileSize)+Row)*fResolution)+(TileX*TileSize)],Values[Row*TileSize],TileSize*SizeOf(TpvUInt16));
     end;
     StoreTile(Map,TileIndex,@Values[0],fRecordedSeq,true);
    end;
   end;
   Values:=nil;
  finally
   fLock.Release;
  end;
  exit;
 end;

 LockSnapshot;
 try
  if fMode<>TMode.GPUTruth then begin
   exit;
  end;

  SubresourceRange:=TVkImageSubresourceRange.Create(TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT),0,1,0,1);

  HostBuffer:=TpvVulkanBuffer.Create(fVulkanDevice,
                                     TVkDeviceSize(fResolution)*TVkDeviceSize(fResolution)*SizeOf(TpvUInt16)*2,
                                     TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_DST_BIT),
                                     TVkSharingMode(VK_SHARING_MODE_EXCLUSIVE),
                                     [],
                                     TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT),
                                     TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT),
                                     0,
                                     0,
                                     0,
                                     0,
                                     0,
                                     0,
                                     [],
                                     0,
                                     pvAllocationGroupIDScene3DPlanetStatic,
                                     'TpvScene3DPlanetSnowSand.SnapshotNow.HostBuffer');
  try

   // The tiles among the commands not recorded yet
   CountUploads:=0;
   for Index:=0 to fCountCommands-1 do begin
    if fCommands[fCommandHead+Index].Kind=TCommandKind.SetTile then begin
     inc(CountUploads);
    end;
   end;
   UploadBuffer:=nil;
   if CountUploads>0 then begin
    UploadBuffer:=TpvVulkanBuffer.Create(fVulkanDevice,
                                         TVkDeviceSize(CountUploads)*TileSize*TileSize*SizeOf(TpvUInt16),
                                         TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_SRC_BIT),
                                         TVkSharingMode(VK_SHARING_MODE_EXCLUSIVE),
                                         [],
                                         TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT),
                                         0,
                                         0,
                                         0,
                                         0,
                                         0,
                                         0,
                                         0,
                                         [],
                                         0,
                                         pvAllocationGroupIDScene3DPlanetStatic,
                                         'TpvScene3DPlanetSnowSand.SnapshotNow.UploadBuffer');
   end;
   try
    // The weights of the weighted adds among them, each in its own part of one buffer
    CountWeighted:=0;
    for Index:=0 to fCountCommands-1 do begin
     if (fCommands[fCommandHead+Index].Kind=TCommandKind.Brush) and ((fCommands[fCommandHead+Index].Brush.Operation and FlagWeighted)<>0) then begin
      inc(CountWeighted);
     end;
    end;
    Weighted:=0;
    if CountWeighted>0 then begin
     WeightBuffer:=TpvVulkanBuffer.Create(fVulkanDevice,
                                          TVkDeviceSize(CountWeighted)*AtmosphereWeightResolution*AtmosphereWeightResolution*SizeOf(TpvUInt32),
                                          TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR),
                                          TVkSharingMode(VK_SHARING_MODE_EXCLUSIVE),
                                          [],
                                          TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT),
                                          0,
                                          0,
                                          0,
                                          0,
                                          0,
                                          0,
                                          0,
                                          [],
                                          0,
                                          pvAllocationGroupIDScene3DPlanetStatic,
                                          'TpvScene3DPlanetSnowSand.SnapshotNow.WeightBuffer');
    end;

    if assigned(UploadBuffer) then begin
     MappedPointer:=UploadBuffer.Memory.MapMemory(0,UploadBuffer.Size);
     try
      Uploads:=0;
      for Index:=0 to fCountCommands-1 do begin
       Command:=@fCommands[fCommandHead+Index];
       if Command^.Kind=TCommandKind.SetTile then begin
        Move(Command^.Values[0],Pointer(TpvPtrUInt(MappedPointer)+(TpvPtrUInt(Uploads)*TileSize*TileSize*SizeOf(TpvUInt16)))^,TileSize*TileSize*SizeOf(TpvUInt16));
        inc(Uploads);
       end;
      end;
     finally
      UploadBuffer.Memory.UnmapMemory;
     end;
    end;

    aCommandBuffer.Reset(TVkCommandBufferResetFlags(VK_COMMAND_BUFFER_RESET_RELEASE_RESOURCES_BIT));
    aCommandBuffer.BeginRecording(TVkCommandBufferUsageFlags(VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT));

    // The commands not recorded yet, in their order
    Uploads:=0;
    for TakenIndex:=0 to fCountCommands-1 do begin
     Command:=@fCommands[fCommandHead+TakenIndex];
     case Command^.Kind of
      TCommandKind.Clear:begin
       Barrier(Command^.Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT));
       FillChar(ClearColor,SizeOf(TVkClearColorValue),#0);
       if Command^.Map=TMapKind.Sand then begin
        ClearColor.int32[0]:=Command^.Value;
       end else begin
        ClearColor.uint32[0]:=Command^.Value;
       end;
       aCommandBuffer.CmdClearColorImage(fImages[Command^.Map].VulkanImage.Handle,VK_IMAGE_LAYOUT_GENERAL,@ClearColor,1,@SubresourceRange);
      end;
      TCommandKind.SetTile:begin
       Barrier(Command^.Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT));
       FillChar(Region,SizeOf(TVkBufferImageCopy),#0);
       Region.bufferOffset:=TVkDeviceSize(Uploads)*TileSize*TileSize*SizeOf(TpvUInt16);
       Region.bufferRowLength:=TileSize;
       Region.bufferImageHeight:=TileSize;
       Region.imageSubresource.aspectMask:=TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT);
       Region.imageSubresource.layerCount:=1;
       Region.imageOffset.x:=(Command^.TileIndex mod fTilesPerSide)*TileSize;
       Region.imageOffset.y:=(Command^.TileIndex div fTilesPerSide)*TileSize;
       Region.imageExtent.width:=TileSize;
       Region.imageExtent.height:=TileSize;
       Region.imageExtent.depth:=1;
       aCommandBuffer.CmdCopyBufferToImage(UploadBuffer.Handle,fImages[Command^.Map].VulkanImage.Handle,VK_IMAGE_LAYOUT_GENERAL,1,@Region);
       inc(Uploads);
      end;
      TCommandKind.Brush:begin
       CountWindows:=BuildBrushWindows(Command^.Brush,fResolution,Windows);
       if CountWindows>0 then begin
        aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fPipelines[Command^.Map].Handle);
        aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,fPipelineLayout.Handle,0,1,@fDescriptorSets[Command^.Map].Handle,0,nil);
        if assigned(WeightBuffer) and ((Command^.Brush.Operation and FlagWeighted)<>0) then begin
         WriteWeights(WeightBuffer,TVkDeviceSize(Weighted)*AtmosphereWeightResolution*AtmosphereWeightResolution*SizeOf(TpvUInt32),Command^.Brush,Windows,CountWindows);
         inc(Weighted);
        end;
        for WindowIndex:=0 to CountWindows-1 do begin
         Barrier(Command^.Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT) or TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT));
         aCommandBuffer.CmdPushConstants(fPipelineLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TBrushPushConstants),@Windows[WindowIndex]);
         aCommandBuffer.CmdDispatch((Windows[WindowIndex].WindowSizeX+15) shr 4,(Windows[WindowIndex].WindowSizeY+15) shr 4,1);
        end;
       end;
      end;
      else begin
      end;
     end;
    end;

    // Both images whole into the host buffer
    for Map:=TMapKind.Snow to TMapKind.Sand do begin
     Barrier(Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_READ_BIT));
     FillChar(Region,SizeOf(TVkBufferImageCopy),#0);
     Region.bufferOffset:=TVkDeviceSize(ord(Map))*TVkDeviceSize(fResolution)*TVkDeviceSize(fResolution)*SizeOf(TpvUInt16);
     Region.imageSubresource.aspectMask:=TVkImageAspectFlags(VK_IMAGE_ASPECT_COLOR_BIT);
     Region.imageSubresource.layerCount:=1;
     Region.imageExtent.width:=fResolution;
     Region.imageExtent.height:=fResolution;
     Region.imageExtent.depth:=1;
     aCommandBuffer.CmdCopyImageToBuffer(fImages[Map].VulkanImage.Handle,VK_IMAGE_LAYOUT_GENERAL,HostBuffer.Handle,1,@Region);
     Barrier(Map,TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT));
    end;
    BufferMemoryBarrier:=TVkBufferMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT),
                                                       TVkAccessFlags(VK_ACCESS_HOST_READ_BIT),
                                                       VK_QUEUE_FAMILY_IGNORED,
                                                       VK_QUEUE_FAMILY_IGNORED,
                                                       HostBuffer.Handle,
                                                       0,
                                                       VK_WHOLE_SIZE);
    aCommandBuffer.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),
                                      TVkPipelineStageFlags(VK_PIPELINE_STAGE_HOST_BIT),
                                      0,
                                      0,nil,
                                      1,@BufferMemoryBarrier,
                                      0,nil);

    aCommandBuffer.EndRecording;
    aCommandBuffer.Execute(aQueue,TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT),nil,nil,aFence,true);

    // Every command is on the images now
    // Advance the submitted prefix only after the blocking transfer succeeded.
    fRecordedSeq:=fSeq;
    if fCountCommands>0 then begin
     fRaytracingAll:=true;
    end;
    for Index:=0 to fCountCommands-1 do begin
     fCommands[fCommandHead+Index].Values:=nil;
     fCommands[fCommandHead+Index].Brush.Weights:=nil;
    end;
    fCommandHead:=0;
    fCountCommands:=0;
    fSubmittedSeq:=fRecordedSeq;
    fCompletedSeq:=fRecordedSeq;

    // Every tile of both images into the CPU side as the state of the last command
    MappedPointer:=HostBuffer.Memory.MapMemory(0,HostBuffer.Size);
    try
     HostBuffer.Invalidate(MappedPointer,0,HostBuffer.Size);
     Values:=nil;
     SetLength(Values,TileSize*TileSize);
     for Map:=TMapKind.Snow to TMapKind.Sand do begin
      for TileIndex:=0 to length(fTiles[Map])-1 do begin
       TileX:=TileIndex mod fTilesPerSide;
       TileY:=TileIndex div fTilesPerSide;
       for Row:=0 to TileSize-1 do begin
        Move(Pointer(TpvPtrUInt(MappedPointer)+
                     (((TpvPtrUInt(ord(Map))*TpvPtrUInt(fResolution)*TpvPtrUInt(fResolution))+
                       (TpvPtrUInt((TileY*TileSize)+Row)*TpvPtrUInt(fResolution))+
                       TpvPtrUInt(TileX*TileSize))*SizeOf(TpvUInt16)))^,
             Values[Row*TileSize],
             TileSize*SizeOf(TpvUInt16));
       end;
       StoreTile(Map,TileIndex,@Values[0],fRecordedSeq,true);
      end;
     end;
     Values:=nil;
    finally
     HostBuffer.Memory.UnmapMemory;
    end;

   finally
    FreeAndNil(UploadBuffer);
    FreeAndNil(WeightBuffer);
   end;

  finally
   FreeAndNil(HostBuffer);
  end;

 finally
  fLock.Release;
 end;

end;

end.
