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
unit PasVulkan.Scene3D.Planet.WaterGPU;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

interface

uses SysUtils,
     Classes,
     Vulkan,
     PasVulkan.Types,
     PasVulkan.Framework,
     PasVulkan.Scene3D.Planet.WaterStoreys,
     PasVulkan.Scene3D.Planet.WaterState;

type // A provisional set of intervals and its own working set. Queue submissions keep
     // their predecessors alive until the timeline has passed the last reader.
     TpvScene3DPlanetWaterGPU=class
      public
       type TState=TpvScene3DPlanetWaterState;
            TWords=TpvScene3DPlanetWaterWords;
            TWater=TpvScene3DPlanetWaterStoreys;
            TShader=(Topology,Pool,Search,Transfer,Step,PreparePressure,BuildPressure,Pressure,FinishPressure);
            TPush=packed record
             State,Previous,Scratch,Texels,Extraction,Pool,Marks,Auxiliary:TVkDeviceAddress;
             Phase,CountTexels,ScratchWords,PoolWords,UnitsPerBound,Iteration,Flags,TileCapacity:TpvUInt32;
            end;
            TCounts=array[0..5] of TpvUInt32;
            TRevision=class
             public
              Layout:TState;
              Push:TPush;
              Data,Directory,Scratch,Texels,Marks,Extraction,Status:TpvVulkanBuffer;
              ExtractionSizes:TpvVulkanBuffer;
              Command:TpvVulkanCommandBuffer;
              Blocks,BlockUpper,ChangedBlocks:TCounts;
//            BoundLimit:TpvUInt32;
              BoundLimit,TransferredStoreys:TpvUInt32;
              NeedsState:Boolean;
              PendingLimits:TState.TLimits;
              PendingMirror:TWords;
              Groups,DirectoryWords:TpvUInt32;
              Number,Publication,LastReader:TpvUInt64;
              Prepared,Applying,Dry,Retried:Boolean;
              // Last revision covered by a mesh publication observed by Advance.
              PublicationEnd,TransferChecked:Boolean;
              Next:TRevision;
              destructor Destroy; override;
              procedure ReleaseInputs;
              procedure PlanState(const aLimits:TState.TLimits);
            end;
      private
       fDevice:TpvVulkanDevice;
       fQueue:TpvVulkanQueue;
       fSharing:TVkSharingMode;
       fFamilies:TpvVulkanQueueFamilyIndices;
       fNative:Boolean;
       fLayout:TpvVulkanPipelineLayout;
       fPipelines:array[TShader] of TpvVulkanComputePipeline;
       fModules:array[TShader] of TpvVulkanShaderModule;
       fStages:array[TShader] of TpvVulkanPipelineShaderStage;
       fPool:TpvVulkanBuffer;
       fBlocks:array of TpvVulkanBuffer;
       fCapacity:TCounts;
       fPoolWords:TpvUInt32;
       fTimeline:TpvVulkanTimelineSemaphore;
       fSubmitted:TpvUInt64;
       fCommandPool:TpvVulkanCommandPool;
       fLive,fFirst,fLast,fRetired:TRevision;
       fFailures:TpvUInt32;
//     procedure PrepareMirror(const aRevision:TRevision;const aWords:TWords);
       procedure PrepareMirror(const aPrevious,aRevision:TRevision;const aWords:TWords);
       function TryStartGeometry(const aPrevious,aRevision:TRevision;const aMirror:TWords):Boolean;
       procedure ReleaseRetired;
       procedure SubmitGeometry(const aPrevious,aRevision:TRevision);
       function Buffer(const aWords:TpvUInt64;const aName:TpvUTF8String;const aHost:Boolean=false;
                       const aIndirect:Boolean=false):TpvVulkanBuffer;
       function Upload(const aWords:TWords;const aName:TpvUTF8String):TpvVulkanBuffer;
       procedure Bind(const aCommand:TpvVulkanCommandBuffer;const aShader:TShader;const aPush:TPush);
       procedure Dispatch(const aCommand:TpvVulkanCommandBuffer;const aShader:TShader;var aPush:TPush;
                          const aPhase,aCount:TpvUInt32;const aIndirect:TpvVulkanBuffer=nil); reintroduce;
       procedure CheckPoolCapacity(const aBlocks:TCounts);
       procedure ReservePool(const aCommand:TpvVulkanCommandBuffer;const aBlocks:TCounts);
       procedure RecordCopy(const aCommand:TpvVulkanCommandBuffer;const aSource,aTarget:TpvVulkanBuffer);
      public
       constructor Create(const aDevice:TpvVulkanDevice;const aQueue:TpvVulkanQueue;const aSharing:TVkSharingMode;
                          const aFamilies:TpvVulkanQueueFamilyIndices;const aNative:Boolean); reintroduce;
       destructor Destroy; override;
       class procedure Barrier(const aCommand:TpvVulkanCommandBuffer); static;
       class procedure Read(const aBuffer:TpvVulkanBuffer;out aWords:TWords); static;
       function Import(const aWater:TWater):TRevision;
       function BeginExtraction(const aPrevious:TRevision;const aTexels,aMarks:TWords;
                                const aCapacity,aUnitsPerBound,aTiles:TpvUInt32;const aExplicit,aMirror:Boolean):TRevision;
       procedure ReserveState(const aPrevious,aRevision:TRevision;const aLimits:TState.TLimits;const aMirror:Boolean);
       function Allocate(const aPrevious:TRevision;const aTexels,aMarks:TWords;const aLimits:TState.TLimits;
                         const aUnitsPerBound,aTiles:TpvUInt32;const aExplicit:Boolean):TRevision;
       procedure RecordPrepare(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision;
                               const aBlocks:TCounts;const aInjectFailure:Boolean=false);
//       procedure RecordApply(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision);
       procedure RecordApply(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision;const aFirstSeed:TpvUInt32=0);
       procedure RecordRelease(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
       procedure RecordStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
       procedure RecordStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                            const aStart:Boolean;const aChunks:TpvUInt32);
       function BeginCommands:TpvVulkanCommandBuffer;
       function Submit(const aCommand:TpvVulkanCommandBuffer):TpvUInt64;
       function Completed:TpvUInt64;
       procedure Wait(const aValue:TpvUInt64);
       function Predecessor(const aResolution:TpvInt32):TRevision;
       procedure Confirm(var aRevision:TRevision;const aMirror:TWords);
       procedure PublishWith(const aNumber:TpvUInt64);
       procedure Advance(const aPublished:TpvUInt64;const aCleared:Boolean=false);
       function Idle:Boolean;
//       function DownloadLive(out aWords:TWords):Boolean;
       function DownloadLive(out aWords:TWords{$ifdef DEBUG};const aWhileHeld:Boolean=false{$endif}):Boolean;
       property FailureCount:TpvUInt32 read fFailures;
       property Live:TRevision read fLive;
       {$ifdef DEBUG}
       property FirstPending:TRevision read fFirst;
       {$endif}
       procedure CheckStep(const aWater:TWater;const aSteps:TpvInt32);
       procedure CheckPublication(const aPrevious,aFirst,aSecond:TWater;const aCPU:Boolean);
       procedure CheckTopology(const aPrevious,aCurrent:TWater;const aInjectFailure:Boolean;
//                               const aPacked:TWords=nil;const aUnitsPerBound:TpvUInt32=0);
                               const aPacked:TWords=nil;const aUnitsPerBound:TpvUInt32=0;const aFirstSeed:TpvUInt32=0);
       property LastSubmitted:TpvUInt64 read fSubmitted;
       property Native:Boolean read fNative;
     end;

implementation

uses Math,
     PasVulkan.Application,
     PasVulkan.Scene3D.Renderer.Globals;

const ShaderNames:array[TpvScene3DPlanetWaterGPU.TShader] of TpvUTF8String=(
       'topology','topology_pool','topology_bfs','topology_transfer','step',
       'pressure_prepare','pressure_build','pressure','pressure_finish');
      // One entry per possible KiB block and two words per superblock address.
      // Only the directory is reserved. Superblocks are allocated on demand.
      SuperblockWords=262144;
      MaximumSuperblocks=4096;

type // Appending to the free stacks is part of the command that initializes
     // them. Roll back the host allocation if that command never reaches the queue.
     TWaterCommand=class(TpvVulkanCommandBuffer)
      private
       fOwner:TpvScene3DPlanetWaterGPU;
       fOldCapacity:TpvScene3DPlanetWaterGPU.TCounts;
       fOldCount:TpvSizeInt;
       fOldPool:Boolean;
      public
       destructor Destroy; override;
     end;

destructor TWaterCommand.Destroy;
var Index:TpvSizeInt;
begin
 if assigned(fOwner) then begin
  for Index:=fOldCount to length(fOwner.fBlocks)-1 do begin
   FreeAndNil(fOwner.fBlocks[Index]);
  end;
  SetLength(fOwner.fBlocks,fOldCount);
  fOwner.fCapacity:=fOldCapacity;
  if not fOldPool then begin
   FreeAndNil(fOwner.fPool);
   fOwner.fPoolWords:=0;
  end;
 end;
 inherited Destroy;
end;

destructor TpvScene3DPlanetWaterGPU.TRevision.Destroy;
begin
 FreeAndNil(Command);
 ReleaseInputs;
 FreeAndNil(Status);
 FreeAndNil(Scratch);
 FreeAndNil(Directory);
 FreeAndNil(Data);
 inherited Destroy;
end;

// Only captured geometry is known at this point. Do not copy a
// predecessor's provisional storage capacity into the next revision.
procedure TpvScene3DPlanetWaterGPU.TRevision.PlanState(const aLimits:TState.TLimits);
begin
 PendingLimits:=aLimits;
 Layout.Header[11]:=aLimits.Storeys;
 Layout.Header[14]:=aLimits.Pumps;
 NeedsState:=true;
end;

procedure TpvScene3DPlanetWaterGPU.TRevision.ReleaseInputs;
begin
 FreeAndNil(ExtractionSizes);
 FreeAndNil(Extraction);
 FreeAndNil(Marks);
 FreeAndNil(Texels);
end;

constructor TpvScene3DPlanetWaterGPU.Create(const aDevice:TpvVulkanDevice;const aQueue:TpvVulkanQueue;
                                         const aSharing:TVkSharingMode;const aFamilies:TpvVulkanQueueFamilyIndices;
                                         const aNative:Boolean);
begin
 inherited Create;
 fDevice:=aDevice;
 fQueue:=aQueue;
 fSharing:=aSharing;
 fFamilies:=Copy(aFamilies);
 fNative:=aNative;
 if fNative and ((not assigned(fDevice.EnabledFeatures)) or (fDevice.EnabledFeatures^.shaderInt64=VK_FALSE)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Device has no native 64 bit arithmetic for water');
 end;
 fLayout:=TpvVulkanPipelineLayout.Create(fDevice);
 fLayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TPush));
 fLayout.Initialize;
 fTimeline:=TpvVulkanTimelineSemaphore.Create(fDevice,0);
 fCommandPool:=TpvVulkanCommandPool.Create(fDevice,fQueue.QueueFamilyIndex,
                                           TVkCommandPoolCreateFlags(VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT));
end;

destructor TpvScene3DPlanetWaterGPU.Destroy;
var Shader:TShader;
    Index:TpvSizeInt;
    Item:TRevision;
begin
 if assigned(fTimeline) and (fSubmitted>0) then begin
  Wait(fSubmitted);
 end;
 while assigned(fFirst) do begin
  Item:=fFirst;
  fFirst:=Item.Next;
  FreeAndNil(Item);
 end;
 FreeAndNil(fLive);
 ReleaseRetired;
 FreeAndNil(fCommandPool);
 FreeAndNil(fTimeline);
 for Index:=0 to length(fBlocks)-1 do begin
  FreeAndNil(fBlocks[Index]);
 end;
 fBlocks:=nil;
 FreeAndNil(fPool);
 for Shader:=Low(TShader) to High(TShader) do begin
  FreeAndNil(fPipelines[Shader]);
  FreeAndNil(fStages[Shader]);
  FreeAndNil(fModules[Shader]);
 end;
 FreeAndNil(fLayout);
 inherited Destroy;
end;

function TpvScene3DPlanetWaterGPU.Buffer(const aWords:TpvUInt64;const aName:TpvUTF8String;
                                         const aHost,aIndirect:Boolean):TpvVulkanBuffer;
var Required,Preferred:TVkMemoryPropertyFlags;
    Size,Limit:TVkDeviceSize;
    Usage:TVkBufferUsageFlags;
begin
 Limit:=fDevice.PhysicalDevice.Vulkan11Properties.maxMemoryAllocationSize;
 Size:=Max(TpvUInt64(4),aWords)*SizeOf(TpvUInt32);
 if (aWords>High(TpvUInt32)) or ((Limit>0) and (Size>Limit)) then begin
//raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water buffer %s exceeds device range',[aName]);
  raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water buffer %s exceeds device range, bytes %d, limit %d',
                                               [aName,Size,Limit]);
 end;
 Usage:=TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_SRC_BIT) or
        TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_DST_BIT) or TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR);
 if aIndirect then begin
  Usage:=Usage or TVkBufferUsageFlags(VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT);
 end;
 if aHost then begin
  Required:=TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT);
  Preferred:=TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT) or TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT);
 end else begin
  Required:=0;
  Preferred:=TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
 end;
 result:=TpvVulkanBuffer.Create(fDevice,Size,Usage,fSharing,fFamilies,Required,Preferred,0,0,0,0,0,0,[],0,
                                pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.'+aName);
end;

function TpvScene3DPlanetWaterGPU.Upload(const aWords:TWords;const aName:TpvUTF8String):TpvVulkanBuffer;
var Mapped:Pointer;
begin
 result:=Buffer(length(aWords),aName,true);
 try
  if length(aWords)>0 then begin
   Mapped:=result.Memory.MapMemory;
   try
    Move(aWords[0],Mapped^,length(aWords)*SizeOf(TpvUInt32));
    result.Flush(Mapped,0,length(aWords)*SizeOf(TpvUInt32));
   finally
    result.Memory.UnmapMemory;
   end;
  end;
 except
  FreeAndNil(result);
  raise;
 end;
end;

class procedure TpvScene3DPlanetWaterGPU.Read(const aBuffer:TpvVulkanBuffer;out aWords:TWords);
var Mapped:Pointer;
begin
 SetLength(aWords,aBuffer.Size div SizeOf(TpvUInt32));
 Mapped:=aBuffer.Memory.MapMemory;
 try
  aBuffer.Invalidate(Mapped,0,aBuffer.Size);
  Move(Mapped^,aWords[0],aBuffer.Size);
 finally
  aBuffer.Memory.UnmapMemory;
 end;
end;

class procedure TpvScene3DPlanetWaterGPU.Barrier(const aCommand:TpvVulkanCommandBuffer);
const Stages=TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT) or TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT) or
             TVkPipelineStageFlags(VK_PIPELINE_STAGE_DRAW_INDIRECT_BIT);
var MemoryBarrier:TVkMemoryBarrier;
begin
 MemoryBarrier:=TVkMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT) or TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT) or
                                        TVkAccessFlags(VK_ACCESS_HOST_WRITE_BIT),
                                        TVkAccessFlags(VK_ACCESS_INDIRECT_COMMAND_READ_BIT) or TVkAccessFlags(VK_ACCESS_SHADER_READ_BIT) or
                                        TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT) or TVkAccessFlags(VK_ACCESS_TRANSFER_READ_BIT) or
                                        TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT) or TVkAccessFlags(VK_ACCESS_HOST_READ_BIT));
 aCommand.CmdPipelineBarrier(Stages or TVkPipelineStageFlags(VK_PIPELINE_STAGE_HOST_BIT),
                             Stages or TVkPipelineStageFlags(VK_PIPELINE_STAGE_HOST_BIT),0,1,@MemoryBarrier,0,nil,0,nil);
end;

procedure TpvScene3DPlanetWaterGPU.Bind(const aCommand:TpvVulkanCommandBuffer;const aShader:TShader;const aPush:TPush);
var Name:TpvUTF8String;
    Stream:TStream;
begin
 if not assigned(fPipelines[aShader]) then begin
  Name:='planet_water_storeys_'+ShaderNames[aShader];
  if fNative then begin
   Name:=Name+'_int64_native_comp.spv';
  end else begin
   Name:=Name+'_int64_emulated_comp.spv';
  end;
  Stream:=pvScene3DShaderVirtualFileSystem.GetFile(Name);
  try
   fModules[aShader]:=TpvVulkanShaderModule.Create(fDevice,Stream);
  finally
   FreeAndNil(Stream);
  end;
  fDevice.DebugUtils.SetObjectName(fModules[aShader].Handle,VK_OBJECT_TYPE_SHADER_MODULE,Name);
  fStages[aShader]:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,fModules[aShader],'main');
  fPipelines[aShader]:=TpvVulkanComputePipeline.Create(fDevice,pvApplication.VulkanPipelineCache,
                                                       TVkPipelineCreateFlags(0),fStages[aShader],fLayout,nil,0);
 end;
 aCommand.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fPipelines[aShader].Handle);
 aCommand.CmdPushConstants(fLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TPush),@aPush);
end;

procedure TpvScene3DPlanetWaterGPU.Dispatch(const aCommand:TpvVulkanCommandBuffer;const aShader:TShader;var aPush:TPush;
                                           const aPhase,aCount:TpvUInt32;const aIndirect:TpvVulkanBuffer);
var X,Y:TpvUInt32;
begin
 if (aCount=0) and not assigned(aIndirect) then begin
  exit;
 end;
 aPush.Phase:=aPhase;
 Bind(aCommand,aShader,aPush);
 if assigned(aIndirect) then begin
  aCommand.CmdDispatchIndirect(aIndirect.Handle,TVkDeviceSize(aCount)*4);
 end else begin
  X:=((aCount-1) shr 6)+1;
  Y:=((X-1) div 65535)+1;
  X:=(X+Y-1) div Y;
  aCommand.CmdDispatch(X,Y,1);
 end;
 Barrier(aCommand);
end;

procedure TpvScene3DPlanetWaterGPU.RecordCopy(const aCommand:TpvVulkanCommandBuffer;const aSource,aTarget:TpvVulkanBuffer);
var Region:TVkBufferCopy;
begin
 Region.srcOffset:=0;
 Region.dstOffset:=0;
 Region.size:=Min(aSource.Size,aTarget.Size);
 Barrier(aCommand);
 aCommand.CmdCopyBuffer(aSource.Handle,aTarget.Handle,1,@Region);
 Barrier(aCommand);
end;

// Reject impossible requests before allocating the first additional
// superblock or recording any updates to the free stacks.
procedure TpvScene3DPlanetWaterGPU.CheckPoolCapacity(const aBlocks:TCounts);
var Index:TpvInt32;
    Count,Total,Needed:TpvUInt32;
begin
 Total:=length(fBlocks);
 for Index:=0 to 5 do begin
  Count:=1024 shr Index;
  Needed:=aBlocks[Index];
  if Needed>((MaximumSuperblocks div 4)*Count) then begin
   raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water block stack exhausted, class %d, requested %d, limit %d',
                                                 [Index,Needed,(MaximumSuperblocks div 4)*Count]);
  end;
  if Needed>fCapacity[Index] then begin
   inc(Total,((Needed-fCapacity[Index])+(Count-1)) div Count);
  end;
 end;
 if Total>MaximumSuperblocks then begin
  raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water superblock table exhausted, requested %d, limit %d',
                                                [Total,MaximumSuperblocks]);
 end;
end;

// Counts and stacks live on the device. Growth appends addresses and free slots
// without copying the data of any group and without disturbing the live stack tops.
procedure TpvScene3DPlanetWaterGPU.ReservePool(const aCommand:TpvVulkanCommandBuffer;const aBlocks:TCounts);
const TableOffset=20;
var Header:array[0..19] of TpvUInt32;
    Free:array[0..1023] of TpvUInt32;
    Index,Slot:TpvInt32;
    Base,Count,Block,Needed:TpvUInt32;
    Address:TVkDeviceAddress;
    Changed:Boolean;
    Command:TWaterCommand;
begin
 CheckPoolCapacity(aBlocks);
 Command:=aCommand as TWaterCommand;
 if not assigned(Command.fOwner) then begin
  Command.fOldCapacity:=fCapacity;
  Command.fOldCount:=length(fBlocks);
  Command.fOldPool:=assigned(fPool);
  Command.fOwner:=self;
 end;
 Base:=TableOffset+(MaximumSuperblocks*2);
 FillChar(Header,SizeOf(Header),#0);
 for Index:=0 to 5 do begin
  Header[12+Index]:=Base;
  inc(Base,(MaximumSuperblocks div 4)*(1024 shr Index));
 end;
 Changed:=not assigned(fPool);
 if Changed then begin
  fPoolWords:=Base;
  fPool:=Buffer(fPoolWords,'Block directory');
  aCommand.CmdFillBuffer(fPool.Handle,0,6*SizeOf(TpvUInt32),0);
 end;
 Header[19]:=TableOffset;
 for Index:=0 to 5 do begin
  Count:=1024 shr Index;
  Needed:=aBlocks[Index];
  // (both limits checked before anything is recorded, see CheckPoolCapacity)
{ if Needed>((MaximumSuperblocks div 4)*Count) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water block stack exhausted');
  end;}
  while fCapacity[Index]<Needed do begin
   Block:=length(fBlocks);
{  if Block>=MaximumSuperblocks then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Water superblock table exhausted');
   end;}
   SetLength(fBlocks,Block+1);
   fBlocks[Block]:=Buffer(SuperblockWords,'Group blocks');
   Address:=fBlocks[Block].DeviceAddress;
   aCommand.CmdUpdateBuffer(fPool.Handle,(TableOffset+(Block*2))*4,8,@Address);
   for Slot:=0 to TpvInt32(Count)-1 do begin
    Free[Slot]:=1+(Block shl 10)+(TpvUInt32(Slot) shl Index);
   end;
   aCommand.CmdUpdateBuffer(fPool.Handle,(Header[12+Index]+fCapacity[Index])*4,Count*4,@Free[0]);
   inc(fCapacity[Index],Count);
   Changed:=true;
  end;
  Header[6+Index]:=fCapacity[Index];
 end;
 if Changed then begin
  Header[18]:=length(fBlocks);
  aCommand.CmdUpdateBuffer(fPool.Handle,24,14*SizeOf(TpvUInt32),@Header[6]);
  Barrier(aCommand);
 end;
end;

function TpvScene3DPlanetWaterGPU.Import(const aWater:TWater):TRevision;
var Words:TWords;
begin
 result:=TRevision.Create;
 try
  Words:=TState.Pack(aWater);
  result.Number:=aWater.TopologyRevision;
  result.Dry:=(aWater.CountStoreys=0) and (aWater.CountBoundAmounts=0) and (aWater.CountPumps=0);
  result.BoundLimit:=aWater.CountBoundAmounts;
  result.TransferredStoreys:=aWater.CountStoreys;
  result.TransferChecked:=true;
  result.Layout.Size:=length(Words);
  Move(Words[0],result.Layout.Header[0],SizeOf(result.Layout.Header));
  result.Data:=Upload(Words,'Imported state');
  result.Push.State:=result.Data.DeviceAddress;
  result.Push.CountTexels:=aWater.CountTexels;
  result.Status:=Buffer(TState.HeaderWords,'Status',true);
 except
  FreeAndNil(result);
  raise;
 end;
end;

function TpvScene3DPlanetWaterGPU.Allocate(const aPrevious:TRevision;const aTexels,aMarks:TWords;const aLimits:TState.TLimits;
                                           const aUnitsPerBound,aTiles:TpvUInt32;const aExplicit:Boolean):TRevision;
begin
 result:=BeginExtraction(aPrevious,aTexels,aMarks,aLimits.Storeys,aUnitsPerBound,aTiles,aExplicit,false);
 try
  // Explicit geometry and test submissions already know the final capacities.
  FreeAndNil(result.ExtractionSizes);
  ReserveState(aPrevious,result,aLimits,false);
 except
  FreeAndNil(result);
  raise;
 end;
end;

// Keep the conservative page bound confined to the packed interval buffer.
// The volume producer can size the graph from the counts after its own fence.
function TpvScene3DPlanetWaterGPU.BeginExtraction(const aPrevious:TRevision;const aTexels,aMarks:TWords;
                                                 const aCapacity,aUnitsPerBound,aTiles:TpvUInt32;const aExplicit,aMirror:Boolean):TRevision;
var N,D:TpvUInt64;
    Resolution:TpvUInt32;
begin
 result:=TRevision.Create;
 try
  N:=length(aTexels);
  if (N*2)<>TpvUInt64(length(aMarks)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water texel list and marks have different sizes');
  end;
  Resolution:=aPrevious.Layout.Header[1];
  result.Number:=aPrevious.Number+1;
  result.Dry:=aPrevious.Dry;
  result.Layout.Header[1]:=Resolution;
  result.Layout.Header[11]:=aCapacity;
  result.Push.CountTexels:=N;
  result.Push.TileCapacity:=aTiles;
  result.Push.UnitsPerBound:=aUnitsPerBound;
  if aMirror then begin
   exit;
  end;
  D:=(Resolution+63) shr 6;
  D:=D*D;
  result.Groups:=Min(N,TpvUInt64(aTiles)*64);
  result.DirectoryWords:=4+D+(TpvUInt64(aTiles)*256)+result.Groups;
  result.Directory:=Buffer(result.DirectoryWords,'Tile heads');
  if (N>0) and not aExplicit then begin
   result.ExtractionSizes:=Buffer(4+N,'Interval counts',true);
  end;
  result.Texels:=Upload(aTexels,'Texel indices');
  result.Marks:=Upload(aMarks,'Texel marks');
  result.Extraction:=Buffer(4+(2*N)+(TpvUInt64(aCapacity)*(1+Ord(aExplicit))),'Intervals',aExplicit);
  result.Push.Texels:=result.Texels.DeviceAddress;
  result.Push.Marks:=result.Marks.DeviceAddress;
  result.Push.Extraction:=result.Extraction.DeviceAddress;
  result.Push.Auxiliary:=result.Directory.DeviceAddress;
 except
  FreeAndNil(result);
  raise;
 end;
end;

procedure TpvScene3DPlanetWaterGPU.ReserveState(const aPrevious,aRevision:TRevision;const aLimits:TState.TLimits;const aMirror:Boolean);
var N,S0,S1,M,ScratchWords:TpvUInt64;
begin
 N:=aRevision.Push.CountTexels;
 aRevision.Layout.Initialize(aPrevious.Layout.Header[1],aRevision.Number,TWater.DefaultParameters,aLimits);
 aRevision.BoundLimit:=aLimits.BoundAmounts;
 Move(aPrevious.Layout.Header[23],aRevision.Layout.Header[23],13*SizeOf(TpvUInt32));
 if not aMirror then begin
  aRevision.Data:=Buffer(aRevision.Layout.Size,'Storeys');
  aRevision.Push.State:=aRevision.Data.DeviceAddress;
 end;
 aRevision.Push.Previous:=aPrevious.Data.DeviceAddress;
 aRevision.Status:=Buffer(TState.HeaderWords,'Status',true);
 // The transfer also visits removed and bound rooms of the previous revision.
 S0:=aPrevious.Layout.Header[11];
 S1:=aLimits.Storeys;
 M:=Max(N,Max(S1,S0+aPrevious.Layout.Header[13]));
 ScratchWords:=128+(2*M)+(2*((M+63) shr 6))+(8*S0)+(3*S1);
 aRevision.Scratch:=Buffer(ScratchWords,'Topology scratch',false,true);
 aRevision.Push.Scratch:=aRevision.Scratch.DeviceAddress;
 aRevision.Push.ScratchWords:=ScratchWords;
end;

(* The allocation of a revision in one, with the storeys bounded by the pages (now BeginExtraction, ReserveState)
function TpvScene3DPlanetWaterGPU.Allocate(const aPrevious:TRevision;const aTexels,aMarks:TWords;const aLimits:TState.TLimits;
                                           const aUnitsPerBound,aTiles:TpvUInt32;const aExplicit:Boolean):TRevision;
var N,S0,S1,M,D,ScratchWords:TpvUInt64;
    Resolution:TpvUInt32;
begin
 result:=TRevision.Create;
 try
  N:=length(aTexels);
  if (N*2)<>TpvUInt64(length(aMarks)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water texel list and marks have different sizes');
  end;
  Resolution:=aPrevious.Layout.Header[1];
  result.Number:=aPrevious.Number+1;
  result.Dry:=aPrevious.Dry;
  result.Layout.Initialize(Resolution,result.Number,TWater.DefaultParameters,aLimits);
  result.BoundLimit:=aLimits.BoundAmounts;
  Move(aPrevious.Layout.Header[23],result.Layout.Header[23],13*SizeOf(TpvUInt32));
  D:=(Resolution+63) shr 6;
  D:=D*D;
  result.Groups:=Min(N,TpvUInt64(aTiles)*64);
  result.DirectoryWords:=4+D+(TpvUInt64(aTiles)*256)+result.Groups;
  result.Directory:=Buffer(result.DirectoryWords,'Tile heads');
  S0:=aPrevious.Layout.Header[11];
  S1:=aLimits.Storeys;
  M:=Max(N,Max(S1,S0+aPrevious.Layout.Header[13]));
  ScratchWords:=128+(2*M)+(2*((M+63) shr 6))+(8*S0)+(3*S1);
  result.Scratch:=Buffer(ScratchWords,'Topology scratch',false,true);
  result.Data:=Buffer(result.Layout.Size,'Storeys');
  result.Status:=Buffer(TState.HeaderWords,'Status',true);
  result.Texels:=Upload(aTexels,'Texel indices');
  result.Marks:=Upload(aMarks,'Texel marks');
  result.Extraction:=Buffer(4+(2*N)+(S1*(1+Ord(aExplicit))),'Intervals',aExplicit);
  result.Push.State:=result.Data.DeviceAddress;
  result.Push.Previous:=aPrevious.Data.DeviceAddress;
  result.Push.Scratch:=result.Scratch.DeviceAddress;
  result.Push.Texels:=result.Texels.DeviceAddress;
  result.Push.Marks:=result.Marks.DeviceAddress;
  result.Push.Extraction:=result.Extraction.DeviceAddress;
  result.Push.Auxiliary:=result.Directory.DeviceAddress;
  result.Push.CountTexels:=N;
  result.Push.ScratchWords:=ScratchWords;
  result.Push.TileCapacity:=aTiles;
  result.Push.UnitsPerBound:=aUnitsPerBound;
 except
  FreeAndNil(result);
  raise;
 end;
end;
*)

procedure TpvScene3DPlanetWaterGPU.RecordPrepare(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision;
                                                 const aBlocks:TCounts;const aInjectFailure:Boolean);
var P:TPush;
    N,G,S,E:TpvUInt32;
begin
 Barrier(aCommand);
 ReservePool(aCommand,aBlocks);
 aRevision.Push.Pool:=fPool.DeviceAddress;
 aRevision.Push.PoolWords:=fPoolWords;
 P:=aRevision.Push;
 P.Previous:=aPrevious.Data.DeviceAddress;
 N:=P.CountTexels;
 G:=aRevision.Groups;
 S:=aRevision.Layout.Header[11];
 E:=aRevision.Layout.Header[12];
 aCommand.CmdUpdateBuffer(aRevision.Data.Handle,0,SizeOf(aRevision.Layout.Header),@aRevision.Layout.Header[0]);
 if aInjectFailure then begin
  if aRevision.Layout.Header[11]>=1600 then begin
   // Let smaller groups succeed before the continuation chain fails.
   aCommand.CmdFillBuffer(fPool.Handle,44,4,0);
  end else begin
   aCommand.CmdFillBuffer(fPool.Handle,24,24,0);
  end;
 end;
 Barrier(aCommand);
 Dispatch(aCommand,TShader.Pool,P,0,aRevision.DirectoryWords);
 Dispatch(aCommand,TShader.Topology,P,1,N);
 Dispatch(aCommand,TShader.Topology,P,2,1);
 Dispatch(aCommand,TShader.Topology,P,3,N);
 Dispatch(aCommand,TShader.Topology,P,4,N);
 Dispatch(aCommand,TShader.Topology,P,5,1);
 Dispatch(aCommand,TShader.Pool,P,6,N);
 Dispatch(aCommand,TShader.Pool,P,7,N);
 Dispatch(aCommand,TShader.Pool,P,8,N);
 Dispatch(aCommand,TShader.Pool,P,9,G);
 Dispatch(aCommand,TShader.Topology,P,10,N);
 Dispatch(aCommand,TShader.Topology,P,11,N);
 Dispatch(aCommand,TShader.Topology,P,12,S);
 Dispatch(aCommand,TShader.Topology,P,13,1);
 Dispatch(aCommand,TShader.Topology,P,14,S);
 Dispatch(aCommand,TShader.Topology,P,15,E);
 Dispatch(aCommand,TShader.Topology,P,16,S);
 Dispatch(aCommand,TShader.Pool,P,17,G);
 Dispatch(aCommand,TShader.Pool,P,18,1);
 if aInjectFailure then begin
  aCommand.CmdUpdateBuffer(fPool.Handle,24,24,@fCapacity[0]);
  Barrier(aCommand);
 end;
 RecordStatus(aCommand,aRevision);
end;

//procedure TpvScene3DPlanetWaterGPU.RecordApply(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision);
procedure TpvScene3DPlanetWaterGPU.RecordApply(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision;
                                               const aFirstSeed:TpvUInt32);
var P:TPush;
    S0,S1,B0,E0,P0,Index,FirstGroup,FirstWave:TpvUInt32;
begin
 P:=aRevision.Push;
 P.Previous:=aPrevious.Data.DeviceAddress;
 S0:=aPrevious.Layout.Header[11];
 E0:=aPrevious.Layout.Header[12];
 B0:=aPrevious.Layout.Header[13];
 P0:=aPrevious.Layout.Header[14];
 S1:=aRevision.Layout.Header[11];
 Barrier(aCommand);
 Dispatch(aCommand,TShader.Transfer,P,20,Max(TpvUInt32(128),S1));
 Dispatch(aCommand,TShader.Transfer,P,21,S0);
// Dispatch(aCommand,TShader.Search,P,22,S0);
// for Index:=0 to 15 do begin
 if aFirstSeed=0 then begin
  Dispatch(aCommand,TShader.Search,P,22,S0);
  FirstWave:=0;
 end else begin
  // Exercise an adverse workgroup order in the topology check. Seed the selected
  // group, then the remaining suffix and finally the prefix of the old rooms.
  if aFirstSeed>=S0 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water search seed outside the old storeys');
  end;
  if S0>(65535 shl 6) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Split search check needs a single grid of old storeys');
  end;
  FirstGroup:=aFirstSeed and not TpvUInt32(63);
  P.Flags:=FirstGroup;
  Dispatch(aCommand,TShader.Search,P,22,64);
  if (FirstGroup+64)<S0 then begin
   P.Flags:=FirstGroup+64;
   Dispatch(aCommand,TShader.Search,P,22,S0-P.Flags);
  end;
  P.Flags:=0;
  Dispatch(aCommand,TShader.Search,P,22,FirstGroup);
  // The first group completes before the rest of the same wave. Keep the
  // original queue, indirect command and distance for the second slice.
  P.Iteration:=0;
  Dispatch(aCommand,TShader.Search,P,23,64);
  P.Flags:=64;
  Dispatch(aCommand,TShader.Search,P,23,16,aRevision.Scratch);
  P.Flags:=0;
  FirstWave:=1;
 end;
 for Index:=FirstWave to 15 do begin
  P.Iteration:=Index;
  Dispatch(aCommand,TShader.Search,P,23,16+(4*Index),aRevision.Scratch);
 end;
 P.Iteration:=0;
 Dispatch(aCommand,TShader.Search,P,24,80,aRevision.Scratch);
 Dispatch(aCommand,TShader.Transfer,P,25,B0+S0);
 Dispatch(aCommand,TShader.Transfer,P,26,1);
 Dispatch(aCommand,TShader.Transfer,P,27,B0+S0);
 Dispatch(aCommand,TShader.Transfer,P,28,S1);
 Dispatch(aCommand,TShader.Transfer,P,29,1);
 Dispatch(aCommand,TShader.Transfer,P,30,S1);
 Dispatch(aCommand,TShader.Transfer,P,31,Max(E0,P0));
 Dispatch(aCommand,TShader.Transfer,P,32,1);
 Dispatch(aCommand,TShader.Pool,P,33,aRevision.Groups);
 Dispatch(aCommand,TShader.Pool,P,34,1);
 RecordStatus(aCommand,aRevision);
end;

procedure TpvScene3DPlanetWaterGPU.RecordRelease(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
var P:TPush;
begin
 if assigned(aRevision.Directory) then begin
  P:=aRevision.Push;
  Barrier(aCommand);
  Dispatch(aCommand,TShader.Pool,P,35,aRevision.Groups);
  Dispatch(aCommand,TShader.Pool,P,36,1);
 end;
end;

procedure TpvScene3DPlanetWaterGPU.RecordStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
begin
 RecordCopy(aCommand,aRevision.Data,aRevision.Status);
end;

procedure TpvScene3DPlanetWaterGPU.RecordStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                              const aStart:Boolean;const aChunks:TpvUInt32);
var P:TPush;
    Index:TpvInt32;
    Words:TpvUInt64;
begin
 P:=aRevision.Push;
 Words:=64+(TpvUInt64(280)*aRevision.Layout.Header[11])+(TpvUInt64(114)*aRevision.Layout.Header[12]);
 if aStart then begin
  aRevision.Dry:=false;
  if (not assigned(aRevision.Scratch)) or (aRevision.Scratch.Size<(Words*4)) then begin
   FreeAndNil(aRevision.Scratch);
   aRevision.Scratch:=Buffer(Words,'Pressure scratch',false,true);
  end;
 end;
 P.Scratch:=aRevision.Scratch.DeviceAddress;
 P.ScratchWords:=aRevision.Scratch.Size shr 2;
 Barrier(aCommand);
 if aStart then begin
  Dispatch(aCommand,TShader.Step,P,0,1);
 end;
 for Index:=0 to TpvInt32(aChunks)-1 do begin
  Dispatch(aCommand,TShader.PreparePressure,P,1,3,aRevision.Scratch);
  Dispatch(aCommand,TShader.BuildPressure,P,1,6,aRevision.Scratch);
  Dispatch(aCommand,TShader.Pressure,P,1,9,aRevision.Scratch);
  Dispatch(aCommand,TShader.FinishPressure,P,1,12,aRevision.Scratch);
  Dispatch(aCommand,TShader.Step,P,1,0,aRevision.Scratch);
 end;
 RecordStatus(aCommand,aRevision);
end;

function TpvScene3DPlanetWaterGPU.BeginCommands:TpvVulkanCommandBuffer;
begin
 result:=TWaterCommand.Create(fCommandPool);
 try
  result.BeginRecording(TVkCommandBufferUsageFlags(VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT));
 except
  FreeAndNil(result);
  raise;
 end;
end;

// The owner serializes the queue submissions. Keep the candidate value private
// until the submit succeeds, including when a device error interrupts recording.
function TpvScene3DPlanetWaterGPU.Submit(const aCommand:TpvVulkanCommandBuffer):TpvUInt64;
var Info:TVkSubmitInfo;
    TimelineInfo:TVkTimelineSemaphoreSubmitInfo;
    Signal:TVkSemaphore;
    Command:TVkCommandBuffer;
    Stage:TVkPipelineStageFlags;
    Previous:TpvUInt64;
begin
 aCommand.EndRecording;
 Command:=aCommand.Handle;
 Signal:=fTimeline.Handle;
 Previous:=fSubmitted;
 result:=Previous+1;
 Stage:=TVkPipelineStageFlags(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT);
 FillChar(TimelineInfo,SizeOf(TVkTimelineSemaphoreSubmitInfo),#0);
 TimelineInfo.sType:=VK_STRUCTURE_TYPE_TIMELINE_SEMAPHORE_SUBMIT_INFO;
 TimelineInfo.waitSemaphoreValueCount:=1;
 TimelineInfo.pWaitSemaphoreValues:=@Previous;
 TimelineInfo.signalSemaphoreValueCount:=1;
 TimelineInfo.pSignalSemaphoreValues:=@result;
 FillChar(Info,SizeOf(TVkSubmitInfo),#0);
 Info.sType:=VK_STRUCTURE_TYPE_SUBMIT_INFO;
 Info.pNext:=@TimelineInfo;
 Info.waitSemaphoreCount:=1;
 Info.pWaitSemaphores:=@Signal;
 Info.pWaitDstStageMask:=@Stage;
 Info.commandBufferCount:=1;
 Info.pCommandBuffers:=@Command;
 Info.signalSemaphoreCount:=1;
 Info.pSignalSemaphores:=@Signal;
 fQueue.Submit(1,@Info,nil);
 if aCommand is TWaterCommand then begin
  TWaterCommand(aCommand).fOwner:=nil;
 end;
 fSubmitted:=result;
end;

function TpvScene3DPlanetWaterGPU.Completed:TpvUInt64;
begin
{$ifndef PasVulkanNoThreadSafeQueue}
 // With DebugPrintf, querying a completed timeline can start retiring
 // timestamps in the validation layer. A concurrent submit on the same
 // queue can then take the queue and command buffer locks in reverse
 // order. Serialize only the native query, never a wait or emulation.
 if fTimeline.NativeTimelineSemaphore and fDevice.Instance.ShaderPrintfDebugging then begin
  fQueue.Lock.Acquire;
  try
   result:=fTimeline.GetCounterValue;
  finally
   fQueue.Lock.Release;
  end;
  exit;
 end;
{$endif}
 result:=fTimeline.GetCounterValue;
end;

procedure TpvScene3DPlanetWaterGPU.Wait(const aValue:TpvUInt64);
var WaitResult:TVkResult;
begin
 WaitResult:=fTimeline.WaitFor(aValue);
 if WaitResult<>VK_SUCCESS then begin
  raise EpvVulkanResultException.Create(WaitResult);
 end;
end;

// The checks alone read back complete states. Normal recording consumes the
// indirect dispatches on the device and keeps the scratch across submissions.
procedure TpvScene3DPlanetWaterGPU.CheckStep(const aWater:TWater;const aSteps:TpvInt32);
var Current:TRevision;
    Command:TpvVulkanCommandBuffer;
    Host:TpvVulkanBuffer;
    Words:TWords;
    Tick,Chunks,Count:TpvInt32;
    Value:TpvUInt64;
begin
 Host:=nil;
 Current:=Import(aWater);
 try
  Host:=Current.Data;
  Current.Data:=nil;
  Current.Data:=Buffer(Current.Layout.Size,'Step check');
  Current.Push.State:=Current.Data.DeviceAddress;
  for Tick:=0 to aSteps-1 do begin
   Chunks:=0;
   Count:=8;
   repeat
    Command:=BeginCommands;
    try
     if (Tick=0) and (Chunks=0) then begin
      RecordCopy(Command,Host,Current.Data);
     end;
     RecordStep(Command,Current,Chunks=0,Count);
     Value:=Submit(Command);
     try
      if Chunks=0 then begin
       aWater.Step;
      end;
     finally
      Wait(Value);
     end;
    finally
     FreeAndNil(Command);
    end;
    inc(Chunks,Count);
    Count:=Min(Count*2,256);
    Read(Current.Status,Words);
    if (Words[0]<>0) or (Words[48]=5) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water solve fault %.8x tick %d pass %d branch %d',
                                                  [Words[0],Tick+1,Words[50],Words[52]]);
    end;
    if (Words[48]<>4) and (Chunks>1048576) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Incomplete water tick %d stage %d pass %d',[Tick+1,Words[48],Words[50]]);
    end;
   until Words[48]=4;
   Command:=BeginCommands;
   try
    RecordCopy(Command,Current.Data,Host);
    Wait(Submit(Command));
   finally
    FreeAndNil(Command);
   end;
   Read(Host,Words);
   TState.Compare(aWater,Words,false);
   if (Words[51]<>TpvUInt32(aWater.LastPasses)) or (Words[63]<>TpvUInt32(aWater.LastLevels)) then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water solve pass/levels GPU %d/%d CPU %d/%d',
                                                 [Words[51],Words[63],aWater.LastPasses,aWater.LastLevels]);
   end;
   if ((TpvUInt64(Words[55]) or (TpvUInt64(Words[56]) shl 32))<>TpvUInt64(aWater.LastResidual)) or
      (Words[57]<>TpvUInt32(aWater.LastIterations)) or
      ((TpvUInt64(Words[60]) or (TpvUInt64(Words[61]) shl 32))<>TpvUInt64(aWater.LastWork)) or
      (Words[62]<>TpvUInt32(aWater.LastSweeps)) then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water residual/cycles/work/sweeps GPU %d/%d/%d/%d CPU %d/%d/%d/%d',
                                                 [Words[55],Words[57],Words[60],Words[62],aWater.LastResidual,
                                                  aWater.LastIterations,aWater.LastWork,aWater.LastSweeps]);
   end;
  end;
 finally
  FreeAndNil(Host);
  FreeAndNil(Current);
 end;
end;

// Check the reservation failure before the successful transaction on the same
// predecessor. An imported state has no directory, so no geometry is shared.
procedure TpvScene3DPlanetWaterGPU.CheckTopology(const aPrevious,aCurrent:TWater;const aInjectFailure:Boolean;
//                                                const aPacked:TWords;const aUnitsPerBound:TpvUInt32);
                                                const aPacked:TWords;const aUnitsPerBound,aFirstSeed:TpvUInt32);
var Previous,Current:TRevision;
    Texels,Marks,Extract,Words,LastRow:TWords;
    Limits:TState.TLimits;
    Command:TpvVulkanCommandBuffer;
    Host,Occupancy:TpvVulkanBuffer;
    Blocks:TCounts;
    Index,Attempt:TpvInt32;
    Tiles,Column,Row,Groups:TpvUInt32;
    GroupWords:TpvUInt64;
    OldSequence:TpvUInt64;
    OldCount:TpvSizeInt;
begin
 TState.ExplicitLayers(aPrevious,aCurrent,Texels,Marks,Extract);
 if length(aPacked)>0 then begin
  if length(aPacked)<(4+(2*length(Texels))+aCurrent.CountStoreys) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Incomplete packed interval list');
  end;
  Extract:=aPacked;
  for Index:=0 to length(Texels)-1 do begin
   Marks[Index]:=Marks[Index] and not TpvUInt32(4);
  end;
 end;
 Limits.Texels:=aCurrent.CountTexels;
 Limits.Storeys:=aCurrent.CountStoreys;
 Limits.Edges:=aCurrent.CountEdges;
 Limits.BoundAmounts:=aPrevious.CountBoundAmounts+aPrevious.CountStoreys+aCurrent.CountStoreys;
 Limits.Pumps:=aPrevious.CountPumps;
 Limits.Falls:=aCurrent.CountEdges;
 Tiles:=(aCurrent.Resolution+63) shr 6;
 Tiles:=Min(TpvUInt32(length(Texels)),Tiles*Tiles);
 Previous:=nil;
 Current:=nil;
 Host:=nil;
 Occupancy:=nil;
 try
  Previous:=Import(aPrevious);
  Current:=Allocate(Previous,Texels,Marks,Limits,aUnitsPerBound,Tiles,length(aPacked)=0);
  FreeAndNil(Current.Extraction);
  Current.Extraction:=Upload(Extract,'Topology check intervals');
  Current.Push.Extraction:=Current.Extraction.DeviceAddress;
  Host:=Buffer(Current.Layout.Size,'Topology check download',true);
  Occupancy:=Buffer(6,'Block counts',true);
  // Count occupied groups of the sorted reference once. Any group may use
  // any class, with further full blocks only for the largest class.
  SetLength(LastRow,(aCurrent.Resolution+7) shr 3);
  Groups:=0;
  for Index:=0 to aCurrent.CountTexels-1 do begin
   Column:=aCurrent.Texels[Index].X shr 3;
   Row:=(aCurrent.Texels[Index].Y shr 3)+1;
   if LastRow[Column]<>Row then begin
    LastRow[Column]:=Row;
    inc(Groups);
   end;
  end;
  GroupWords:=(TpvUInt64(132)*Groups)+(TpvUInt64(2)*Limits.Texels)+
              (TpvUInt64(2)*Limits.Storeys)+(TpvUInt64(5)*Limits.Edges);
  for Index:=0 to 5 do begin
   Blocks[Index]:=Max(TpvUInt32(1),Groups);
  end;
  inc(Blocks[5],GroupWords div 8191);
  if aInjectFailure then begin
   // Drop both an unfinished and a fully recorded command before submission.
   // Neither the private timeline nor any stack may retain the new capacity.
   OldSequence:=fSubmitted;
   OldCount:=length(fBlocks);
   for Attempt:=0 to 1 do begin
    Command:=BeginCommands;
    try
     Blocks[5]:=Max(Blocks[5],fCapacity[5]+1);
     RecordPrepare(Command,Previous,Current,Blocks);
     if Attempt<>0 then begin
      Command.EndRecording;
     end;
    finally
     FreeAndNil(Command);
    end;
    if (fSubmitted<>OldSequence) or (length(fBlocks)<>OldCount) or (fCapacity[5]>=Blocks[5]) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Unsubmitted water growth reached the live pool');
    end;
   end;
  end;
  for Attempt:=Ord(aInjectFailure) downto 0 do begin
   Command:=BeginCommands;
   try
    RecordPrepare(Command,Previous,Current,Blocks,Attempt<>0);
    if Attempt<>0 then begin
     RecordCopy(Command,fPool,Occupancy);
    end;
    Wait(Submit(Command));
   finally
    FreeAndNil(Command);
   end;
   Read(Current.Status,Words);
   if Attempt<>0 then begin
    if ((Words[0] and 32)=0) or (Words[47]<>0) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water reservation did not roll back, fault %.8x',[Words[0]]);
    end;
    Read(Occupancy,Words);
    for Index:=0 to 5 do begin
     if Words[Index]<>0 then begin
      raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water rollback retained %d blocks of class %d',[Words[Index],Index]);
     end;
    end;
    Read(Previous.Data,Words);
    TState.Compare(aPrevious,Words,false);
   end else if (Words[0]<>0) or (Words[47]<>1) then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water topology preparation fault %.8x, stage %d',[Words[0],Words[47]]);
   end;
  end;
  Command:=BeginCommands;
  try
//   RecordApply(Command,Previous,Current);
   RecordApply(Command,Previous,Current,aFirstSeed);
   RecordCopy(Command,Current.Data,Host);
   RecordRelease(Command,Current);
   RecordCopy(Command,fPool,Occupancy);
   Wait(Submit(Command));
  finally
   FreeAndNil(Command);
  end;
  Read(Host,Words);
  TState.Compare(aCurrent,Words,true);
  if Words[47]<>2 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water topology was not applied');
  end;
  Read(Previous.Data,Words);
  TState.Compare(aPrevious,Words,false);
  Read(Occupancy,Words);
  for Index:=0 to 5 do begin
   if Words[Index]<>0 then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water release retained %d blocks of class %d',[Words[Index],Index]);
   end;
  end;
 finally
  FreeAndNil(Occupancy);
  FreeAndNil(Host);
  FreeAndNil(Current);
  FreeAndNil(Previous);
 end;
end;

// Two changes may reach the queue before either mesh is published. Exercise
// that order with wet geometry, then repeat with the host geometry provider.
procedure TpvScene3DPlanetWaterGPU.CheckPublication(const aPrevious,aFirst,aSecond:TWater;const aCPU:Boolean);
var Words:TWords;
    InitialFailures:TpvUInt32;

 procedure SetPoolAvailable(const aAvailable:Boolean);
 var Command:TpvVulkanCommandBuffer;
 begin
  Command:=BeginCommands;
  try
   if aAvailable then begin
    Command.CmdUpdateBuffer(fPool.Handle,24,24,@fCapacity[0]);
   end else begin
    Command.CmdFillBuffer(fPool.Handle,24,24,0);
   end;
   Barrier(Command);
   Wait(Submit(Command));
  finally
   FreeAndNil(Command);
  end;
 end;

 procedure ReleaseLive;
 var Command:TpvVulkanCommandBuffer;
 begin
  Command:=BeginCommands;
  try
   RecordRelease(Command,fLive);
   Wait(Submit(Command));
  finally
   FreeAndNil(Command);
  end;
  FreeAndNil(fLive);
 end;

 procedure Stage(const aBefore,aAfter:TWater;const aNumber:TpvUInt64);
 var Texels,Marks,Extract,Mirror:TWords;
     Limits:TState.TLimits;
     Prior,Item:TRevision;
     Index,Slot:TpvInt32;
     Offset:TpvUInt32;
 begin
  TState.ExplicitLayers(aBefore,aAfter,Texels,Marks,Extract);
  Prior:=Predecessor(aBefore.Resolution);
  Limits.Texels:=aAfter.CountTexels;
  Limits.Storeys:=aAfter.CountStoreys;
  Limits.Edges:=aAfter.CountEdges;
  Limits.BoundAmounts:=aBefore.CountStoreys+aBefore.CountBoundAmounts+aAfter.CountStoreys;
  Limits.Pumps:=aBefore.CountPumps;
  Limits.Falls:=aAfter.CountEdges;
  Item:=Allocate(Prior,Texels,Marks,Limits,0,4,true);
  try
   Mirror:=nil;
   if aCPU then begin
    // Only the geometry, never the expected amounts, goes into the transaction.
    Mirror:=TState.Pack(aAfter);
    for Index:=0 to aAfter.CountStoreys-1 do begin
     Offset:=Mirror[17]+(TpvUInt32(Index)*TState.Strides[1]);
     for Slot:=3 to 7 do begin
      Mirror[Offset+Slot]:=0;
     end;
    end;
    for Index:=0 to aAfter.CountEdges-1 do begin
     Offset:=Mirror[18]+(TpvUInt32(Index)*TState.Strides[2]);
     for Slot:=6 to 17 do begin
      Mirror[Offset+Slot]:=0;
     end;
    end;
    Mirror[7]:=0;
    Mirror[8]:=0;
    Mirror[9]:=0;
   end else begin
    FreeAndNil(Item.Extraction);
    Item.Extraction:=Upload(Extract,'Publish check intervals');
    Item.Push.Extraction:=Item.Extraction.DeviceAddress;
    for Index:=0 to 5 do begin
     Item.Blocks[Index]:=Item.Groups*2;
    end;
   end;
   Confirm(Item,Mirror);
   if aNumber<>0 then begin
    PublishWith(aNumber);
   end;
  finally
   FreeAndNil(Item);
  end;
 end;

 procedure UntilRevision(const aNumber:TpvUInt64;const aExpected:TWater);
 var Index:TpvInt32;
     Host:TpvVulkanBuffer;
     Command:TpvVulkanCommandBuffer;
 begin
  for Index:=1 to 8 do begin
   Wait(fSubmitted);
   Advance(aNumber);
  end;
  if fLive.Number<>aExpected.TopologyRevision then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water did not follow its published mesh');
  end;
  Host:=Buffer(fLive.Layout.Size,'Publish check download',true);
  try
   Command:=BeginCommands;
   try
    RecordCopy(Command,fLive.Data,Host);
    Wait(Submit(Command));
   finally
    FreeAndNil(Command);
   end;
   Read(Host,Words);
   TState.Compare(aExpected,Words,true);
  finally
   FreeAndNil(Host);
  end;
 end;

begin
 if assigned(fLive) or not Idle then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Publication check needs a separate water queue');
 end;
 InitialFailures:=fFailures;
 fLive:=Import(aPrevious);
 Stage(aPrevious,aFirst,17);
 Stage(aFirst,aSecond,18);
 UntilRevision(16,aPrevious);
 UntilRevision(17,aFirst);
 UntilRevision(18,aSecond);
 if (fFailures<>InitialFailures) or not Idle then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water publication check needed a retry');
 end;
 ReleaseLive;
 if not aCPU then begin
  // The first allocation fails. Both revisions are captured before it
  // can be retried, then one mesh publication covers the whole sequence.
  fLive:=Import(aPrevious);
  SetPoolAvailable(false);
  try
   Stage(aPrevious,aFirst,0);
   Stage(aFirst,aSecond,20);
  finally
   SetPoolAvailable(true);
  end;
  UntilRevision(19,aPrevious);
  UntilRevision(20,aSecond);
  if (fFailures<>(InitialFailures+2)) or not Idle then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water did not retry the failed reservation and its successor');
  end;
  ReleaseLive;
 end;
end;

// The volume producer owns this queue. A mesh snapshot labels all preceding
// confirmed changes, including changes in earlier batches of the same frame.
function TpvScene3DPlanetWaterGPU.Predecessor(const aResolution:TpvInt32):TRevision;
var Empty:TWater;
begin
 if not assigned(fLive) then begin
  Empty:=TWater.Create(aResolution);
  try
   fLive:=Import(Empty);
  finally
   FreeAndNil(Empty);
  end;
 end;
 if assigned(fLast) then begin
  result:=fLast;
 end else begin
  result:=fLive;
 end;
end;

// A CPU-built topology is another producer of the same immutable geometry.
// Leave space for the bound amounts and pumps of the eventual live predecessor.
//procedure TpvScene3DPlanetWaterGPU.PrepareMirror(const aRevision:TRevision;const aWords:TWords);
procedure TpvScene3DPlanetWaterGPU.PrepareMirror(const aPrevious,aRevision:TRevision;const aWords:TWords);
var Words:TWords;
    Kind,Count:TpvInt32;
//  Prior:TRevision;
begin
//Prior:=Predecessor(aRevision.Layout.Header[1]);
 SetLength(Words,aRevision.Layout.Size);
 Move(aRevision.Layout.Header[0],Words[0],SizeOf(aRevision.Layout.Header));
 for Kind:=0 to 6 do begin
  if Kind=6 then begin
   Count:=aWords[6]*2;
  end else begin
   if aWords[4+Kind]>Words[10+Kind] then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Mirror exceeds the provisional water state');
   end;
   Count:=aWords[4+Kind];
   Words[4+Kind]:=Count;
  end;
  if Count>0 then begin
   Move(aWords[aWords[16+Kind]],Words[Words[16+Kind]],Count*TState.Strides[Kind]*SizeOf(TpvUInt32));
  end;
 end;
//Words[38]:=Prior.Layout.Header[2];
//Words[39]:=Prior.Layout.Header[3];
 Words[38]:=aPrevious.Layout.Header[2];
 Words[39]:=aPrevious.Layout.Header[3];
 Words[47]:=1;
 FreeAndNil(aRevision.Data);
 FreeAndNil(aRevision.Directory);
 aRevision.ReleaseInputs;
 aRevision.Data:=Upload(Words,'Mirror geometry');
 aRevision.Push.State:=aRevision.Data.DeviceAddress;
 aRevision.Push.Auxiliary:=0;
 aRevision.Groups:=0;
 aRevision.Prepared:=true;
end;

procedure TpvScene3DPlanetWaterGPU.SubmitGeometry(const aPrevious,aRevision:TRevision);
begin
 aRevision.Command:=BeginCommands;
 try
  RecordPrepare(aRevision.Command,aPrevious,aRevision,aRevision.Blocks);
  aRevision.LastReader:=Submit(aRevision.Command);
 except
  FreeAndNil(aRevision.Command);
  raise;
 end;
end;

// A transfer can keep all previously bound entries, trap one remainder
// per old room and produce one excess per new room (phases 25..30).
// Use the checked counts of the direct predecessor. It need not be live
// yet when several transfers belong to one mesh publication.
function TpvScene3DPlanetWaterGPU.TryStartGeometry(const aPrevious,aRevision:TRevision;const aMirror:TWords):Boolean;
var Pending:TRevision;
    Index:TpvInt32;
    Required:TpvUInt64;
    Limits:TState.TLimits;
begin
 result:=false;
 if aRevision.NeedsState then begin
  Limits:=aRevision.PendingLimits;
  if aPrevious.Dry then begin
   Limits.BoundAmounts:=0;
  end else begin
   if not aPrevious.TransferChecked then begin
    exit;
   end;
   Required:=TpvUInt64(aPrevious.BoundLimit)+aPrevious.TransferredStoreys+Limits.Storeys;
   if Required>High(TpvUInt32) then begin
    raise EpvScene3DPlanetWaterCapacity.Create('Bound water exceeds the address space');
   end;
   Limits.BoundAmounts:=TpvUInt32(Required);
  end;
  Limits.Pumps:=aPrevious.Layout.Header[14];
 end;
 if length(aMirror)=0 then begin
  // Only older revisions may hold blocks. A deferred revision is
  // already linked and must not count itself or any later revision.
  for Index:=0 to 5 do begin
   Required:=TpvUInt64(fLive.BlockUpper[Index])+aRevision.ChangedBlocks[Index];
   Pending:=fFirst;
   while assigned(Pending) and (Pending<>aRevision) do begin
    inc(Required,Pending.ChangedBlocks[Index]);
    Pending:=Pending.Next;
   end;
   if Required>High(TpvUInt32) then begin
//  raise EpvScene3DPlanetWaterStoreys.Create('Pending water groups exceed the pool address space');
    raise EpvScene3DPlanetWaterCapacity.Create('Pending water groups exceed the pool address space');
   end;
   aRevision.Blocks[Index]:=Max(aRevision.Blocks[Index],TpvUInt32(Required));
  end;
  CheckPoolCapacity(aRevision.Blocks);
 end;
 try
  if aRevision.NeedsState then begin
   ReserveState(aPrevious,aRevision,Limits,length(aMirror)>0);
  end;
  if length(aMirror)>0 then begin
   PrepareMirror(aPrevious,aRevision,aMirror);
  end else begin
   SubmitGeometry(aPrevious,aRevision);
  end;
 except
  if aRevision.NeedsState then begin
   FreeAndNil(aRevision.Data);
   FreeAndNil(aRevision.Status);
   FreeAndNil(aRevision.Scratch);
  end;
  raise;
 end;
 aRevision.NeedsState:=false;
 result:=true;
end;

procedure TpvScene3DPlanetWaterGPU.Confirm(var aRevision:TRevision;const aMirror:TWords);
var Previous:TRevision;
begin
 Previous:=Predecessor(aRevision.Layout.Header[1]);
 aRevision.Publication:=High(TpvUInt64);
 // (the state is sized here only where the predecessor's transfer is checked, else later in Advance)
 if not TryStartGeometry(Previous,aRevision,aMirror) then begin
  aRevision.PendingMirror:=aMirror;
 end;
(* The geometry started at once, with the bound amounts of the predecessor's provisional capacity
 if length(aMirror)>0 then begin
  PrepareMirror(aRevision,aMirror);
 end else begin
  // Several provisional successors may still hold replaced groups. Shared
  // blocks are counted once, changed groups of each queued batch separately.
  for Index:=0 to 5 do begin
   Required:=TpvUInt64(fLive.BlockUpper[Index])+aRevision.ChangedBlocks[Index];
   Pending:=fFirst;
   while assigned(Pending) do begin
    inc(Required,Pending.ChangedBlocks[Index]);
    Pending:=Pending.Next;
   end;
   if Required>High(TpvUInt32) then begin
//  raise EpvScene3DPlanetWaterStoreys.Create('Pending water groups exceed the pool address space');
    raise EpvScene3DPlanetWaterCapacity.Create('Pending water groups exceed the pool address space');
   end;
   aRevision.Blocks[Index]:=Max(aRevision.Blocks[Index],TpvUInt32(Required));
  end;
  SubmitGeometry(Previous,aRevision);
 end;
*)
 if assigned(fLast) then begin
  fLast.Next:=aRevision;
 end else begin
  fFirst:=aRevision;
 end;
 fLast:=aRevision;
 aRevision:=nil;
end;

procedure TpvScene3DPlanetWaterGPU.PublishWith(const aNumber:TpvUInt64);
var Item:TRevision;
begin
 Item:=fFirst;
 while assigned(Item) do begin
  if Item.Publication=High(TpvUInt64) then begin
   Item.Publication:=aNumber;
  end;
  Item:=Item.Next;
 end;
end;

procedure TpvScene3DPlanetWaterGPU.ReleaseRetired;
var Item:TRevision;
    Finished:TpvUInt64;
begin
 if assigned(fRetired) then begin
  Finished:=Completed;
  while assigned(fRetired) and (Finished>=fRetired.LastReader) do begin
   Item:=fRetired;
   fRetired:=Item.Next;
   FreeAndNil(Item);
  end;
 end;
end;

function TpvScene3DPlanetWaterGPU.Idle:Boolean;
begin
 result:=(not assigned(fFirst)) and (not assigned(fRetired)) and (Completed>=fSubmitted);
end;

// For diagnostics after all changes of the requested mesh have been applied.
//function TpvScene3DPlanetWaterGPU.DownloadLive(out aWords:TWords):Boolean;
function TpvScene3DPlanetWaterGPU.DownloadLive(out aWords:TWords{$ifdef DEBUG};const aWhileHeld:Boolean{$endif}):Boolean;
var Host:TpvVulkanBuffer;
    Command:TpvVulkanCommandBuffer;
begin
 aWords:=nil;
 result:=assigned(fLive) and Idle;
 {$ifdef DEBUG}
 // The queue owner can also inspect the predecessor while the next mesh is
 // held. Wait for a quiet queue and require that no transfer has started.
 if aWhileHeld and assigned(fFirst) then begin
  result:=assigned(fLive) and fFirst.Prepared and (not fFirst.Applying) and (Completed>=fSubmitted);
 end;
 {$endif}
 if result then begin
  Host:=Buffer(fLive.Layout.Size,'Live water download',true);
  try
   Command:=BeginCommands;
   try
    RecordCopy(Command,fLive.Data,Host);
    Wait(Submit(Command));
   finally
    FreeAndNil(Command);
   end;
   Read(Host,aWords);
  finally
   FreeAndNil(Host);
  end;
 end;
end;

// Never wait for the queue in a frame. Only the small transaction status is
// inspected after its timeline value. A failed reservation keeps the extraction,
// so a larger pool can retry this exact revision, even after another stroke.
procedure TpvScene3DPlanetWaterGPU.Advance(const aPublished:TpvUInt64;const aCleared:Boolean);
var Item,Prior:TRevision;
    Status:TWords;
    Index:TpvInt32;
    NewSize,Finished:TpvUInt64;

 // A mesh can cover several transfers. Until the last one has completed, keep the old live state and
 // continue queuing the rest. Remember an observed end even when a later frame overtakes the queue.
 procedure PublishCompleted;
 var Current,Previous,Through:TRevision;
     ReleaseCommand:TpvVulkanCommandBuffer;
     ReleaseAt:TpvUInt64;
     Ready:Boolean;
 begin
  Through:=nil;
  Ready:=true;
  Previous:=fLive;
  Current:=fFirst;
  while assigned(Current) and (aCleared or ((Current.Publication<>High(TpvUInt64)) and (Current.Publication<=aPublished))) do begin
   if (not assigned(Current.Next)) or ((not aCleared) and
      ((Current.Next.Publication=High(TpvUInt64)) or (Current.Next.Publication>aPublished))) then begin
    Current.PublicationEnd:=true;
   end;
   Ready:=Ready and Current.Applying and (Current.LastReader<=Finished);
   if Ready and not Current.TransferChecked then begin
    Read(Current.Status,Status);
    if Status[0]<>0 then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water transfer %d fault %.8x',[Current.Number,Status[0]]);
    end;
    if (Status[47]<>2) or (Status[38]<>Previous.Layout.Header[2]) or (Status[39]<>Previous.Layout.Header[3]) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Water revision applied out of order');
    end;
    Current.TransferredStoreys:=Status[5];
    Current.BoundLimit:=Status[7];
    Current.TransferChecked:=true;
   end;
   if Ready and Current.PublicationEnd then begin
    Through:=Current;
   end;
   Previous:=Current;
   Current:=Current.Next;
  end;
  if not assigned(Through) then begin
   exit;
  end;

  // Enqueue all predecessor releases together before changing any link. A failed
  // submission leaves the whole chain available for a retry without repeating a transfer.
  Previous:=fLive;
  Current:=fFirst;
  ReleaseCommand:=nil;
  ReleaseAt:=0;
  try
   repeat
    if assigned(Previous.Directory) then begin
     if not assigned(ReleaseCommand) then begin
      ReleaseCommand:=BeginCommands;
     end;
     RecordRelease(ReleaseCommand,Previous);
    end;
    Previous:=Current;
    Current:=Current.Next;
   until Previous=Through;
   if assigned(ReleaseCommand) then begin
    ReleaseAt:=Submit(ReleaseCommand);
   end;
  except
   FreeAndNil(ReleaseCommand);
   raise;
  end;

  Previous:=fLive;
  Previous.Next:=fFirst;
  fFirst:=Through.Next;
  if not assigned(fFirst) then begin
   fLast:=nil;
  end;
  Through.Next:=nil;
  fLive:=Through;
  FreeAndNil(fLive.Command);
  FreeAndNil(fLive.Scratch);
  while Previous<>Through do begin
   Current:=Previous;
   Previous:=Current.Next;
   if assigned(Current.Directory) then begin
    FreeAndNil(Current.Command);
    Current.Command:=ReleaseCommand;
    ReleaseCommand:=nil;
    Current.LastReader:=ReleaseAt;
    Current.Next:=fRetired;
    fRetired:=Current;
   end else begin
    Current.Free;
   end;
  end;
 end;

begin
 ReleaseRetired;
 if not assigned(fFirst) then begin
  exit;
 end;
 if aCleared then begin
  PublishWith(0);
 end;
 Finished:=Completed;
 PublishCompleted;
 Prior:=fLive;
 Item:=fFirst;
 // Each submission waits for its predecessor on the same timeline.
 while assigned(Item) do begin
  if Item.Applying then begin
   Prior:=Item;
   Item:=Item.Next;
   continue;
  end;
  {// A whole run of published revisions may be queued in one frame. Each
  // submission waits for its predecessor on the same timeline. The live
  // pointer only advances through the completed prefix of that run.
  if Item.Applying then begin
   if Item.LastReader>Finished then begin
    Prior:=Item;
    Item:=Item.Next;
    continue;
   end;
   Read(Item.Status,Status);
   if Status[0]<>0 then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water transfer %d fault %.8x',[Item.Number,Status[0]]);
   end;
   if (Item<>fFirst) or (Status[47]<>2) or (Status[38]<>fLive.Layout.Header[2]) or (Status[39]<>fLive.Layout.Header[3]) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Water revision applied out of order');
   end;
   // Do not unlink the predecessor until its release is on the queue.
   // If submission fails, resume here without repeating the transfer.
   if assigned(fLive.Directory) then begin
    fLive.Command:=BeginCommands;
    try
     RecordRelease(fLive.Command,fLive);
     fLive.LastReader:=Submit(fLive.Command);
    except
     FreeAndNil(fLive.Command);
     raise;
    end;
    fLive.Next:=fRetired;
    fRetired:=fLive;
   end else begin
    FreeAndNil(fLive);
   end;
   FreeAndNil(Item.Command);
   FreeAndNil(Item.Scratch);
   Item.BoundLimit:=Status[7];
   fLive:=Item;
   fFirst:=Item.Next;
   Item.Next:=nil;
   if not assigned(fFirst) then begin
    fLast:=nil;
   end;
   Prior:=fLive;
   Item:=fFirst;
   continue;
  end;}
  if Item.NeedsState then begin
   if not TryStartGeometry(Prior,Item,Item.PendingMirror) then begin
    exit;
   end;
   Item.PendingMirror:=nil;
  end;
  if not Item.Prepared then begin
   if not assigned(Item.Command) then begin
    SubmitGeometry(Prior,Item);
    exit;
   end;
   if Item.LastReader>Finished then begin
    exit;
   end;
   Read(Item.Status,Status);
   if Status[0]<>0 then begin
    inc(fFailures);
    if Status[0]=32 then begin
     for Index:=0 to 5 do begin
      NewSize:=TpvUInt64(fCapacity[Index])+Status[40+Index];
      if NewSize>High(TpvUInt32) then begin
//     raise EpvScene3DPlanetWaterStoreys.Create('Water block request exceeds the address space');
       raise EpvScene3DPlanetWaterCapacity.Create('Water block request exceeds the address space');
      end;
      Item.Blocks[Index]:=NewSize;
     end;
    end else if (Status[0]<>128) or not Prior.Retried or Item.Retried then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water revision %d fault %.8x',[Item.Number,Status[0]]);
    end;
    // Keep the captured intervals for this exact revision, including when
    // the provisional predecessor has since been replaced after a rollback.
    Item.Retried:=true;
    FreeAndNil(Item.Command);
    SubmitGeometry(Prior,Item);
    exit;
   end;
   if Status[47]<>1 then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Incomplete provisional water topology');
   end;
   FreeAndNil(Item.Command);
   Item.Prepared:=true;
   Item.ReleaseInputs;
  end;
  if (not aCleared) and ((Item.Publication=High(TpvUInt64)) or (Item.Publication>aPublished)) then begin
   exit;
  end;
  Item.Command:=BeginCommands;
  try
   RecordApply(Item.Command,Prior,Item);
   Item.LastReader:=Submit(Item.Command);
   Item.Applying:=true;
  except
   FreeAndNil(Item.Command);
   raise;
  end;
  Prior:=Item;
  Item:=Item.Next;
 end;
end;

end.
