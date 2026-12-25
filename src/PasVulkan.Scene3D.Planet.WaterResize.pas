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
unit PasVulkan.Scene3D.Planet.WaterResize;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

interface

uses Classes,
     PasVulkan.Types,
     PasVulkan.Framework;

// Each map is square. An empty area array denotes the unit-area convention.
// The input stream contains decoded surface columns only, with the managed
// source texels already removed by the writer.
procedure RedistributeWaterDepths(const aData:TMemoryStream;const aSourceResolution,aTargetResolution:TpvUInt32;
                                  const aSourceAreas,aTargetAreas:TpvFloatDynamicArray);
procedure ResizeWaterDepths(const aData:TMemoryStream;const aSourceResolution,aTargetResolution:TpvUInt32;
                            const aSourceMetric,aTargetMetric:Boolean;const aDevice:TpvVulkanDevice;const aQueue:TpvVulkanQueue);

implementation

uses SysUtils,
     Vulkan,
     PasVulkan.Scene3D.Renderer.Globals,
     PasVulkan.Scene3D.Planet.WaterStoreys;

function WaterMapCount(const aResolution:TpvUInt32):TpvSizeInt;
begin
 if (aResolution<2) or (aResolution>46340) or
    ((TpvUInt64(aResolution)*aResolution)>TpvUInt64(High(TpvSizeInt) div SizeOf(TpvFloat))) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Invalid surface water resolution');
 end;
 result:=TpvSizeInt(aResolution)*aResolution;
end;

procedure CheckWaterData(const aData:TMemoryStream;const aSourceResolution,aTargetResolution:TpvUInt32);
var SourceCount:TpvSizeInt;
begin
 SourceCount:=WaterMapCount(aSourceResolution);
 WaterMapCount(aTargetResolution);
 if not assigned(aData) or (aData.Size<>(SourceCount*SizeOf(TpvFloat))) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Invalid surface water map size');
 end;
end;

procedure CheckAreas(const aAreas:TpvFloatDynamicArray;const aResolution:TpvUInt32);
var Index:TpvSizeInt;
    Bits:TpvUInt32;
begin
 if length(aAreas)>0 then begin
  if length(aAreas)<>WaterMapCount(aResolution) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Invalid water area map size');
  end;
  for Index:=0 to length(aAreas)-1 do begin
   Move(aAreas[Index],Bits,SizeOf(Bits));
   if (Bits=0) or (Bits>=$7f800000) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Invalid surface water area');
   end;
  end;
 end;
end;

procedure RedistributeWaterDepths(const aData:TMemoryStream;const aSourceResolution,aTargetResolution:TpvUInt32;
                                  const aSourceAreas,aTargetAreas:TpvFloatDynamicArray);
const LargestDepth:TpvDouble=3.40282346638528859811704183484516925440e38;
type TSpan=record
      First,Last,FirstWidth,LastWidth:TpvSizeInt;
     end;
var SourceWidth,TargetWidth,SX,SY,TX,TY,Left,Right,Index,Base:TpvSizeInt;
    Spans:array of TSpan;
    Columns,Row:TpvDoubleDynamicArray;
    Target:TpvFloatDynamicArray;
    Source:PpvFloat;
    XSpan,YSpan:TSpan;
    Amount,Area,Height,Value,UnitWeight:TpvDouble;
    Bits:TpvUInt32;
    SourceMetric,TargetMetric:Boolean;

 function Overlap(const aSpan:TSpan;const aIndex:TpvSizeInt):TpvSizeInt; inline;
 begin
  if aIndex=aSpan.First then begin
   result:=aSpan.FirstWidth;
  end else if aIndex=aSpan.Last then begin
   result:=aSpan.LastWidth;
  end else begin
   result:=SourceWidth;
  end;
 end;

begin
 CheckWaterData(aData,aSourceResolution,aTargetResolution);
 CheckAreas(aSourceAreas,aSourceResolution);
 CheckAreas(aTargetAreas,aTargetResolution);
 SourceWidth:=aSourceResolution;
 TargetWidth:=aTargetResolution;
 SourceMetric:=length(aSourceAreas)>0;
 TargetMetric:=length(aTargetAreas)>0;
 Source:=aData.Memory;
 SetLength(Target,TargetWidth*TargetWidth);
 SetLength(Columns,SourceWidth);
 SetLength(Row,TargetWidth);
 SetLength(Spans,SourceWidth);

 // Use a common integer lattice. Every interval lies in [0,S*T) and
 // even the final endpoint fits a signed 32-bit index.
 for SX:=0 to SourceWidth-1 do begin
  Left:=SX*TargetWidth;
  Right:=Left+TargetWidth;
  XSpan.First:=Left div SourceWidth;
  XSpan.Last:=(Right-1) div SourceWidth;
  if XSpan.First=XSpan.Last then begin
   XSpan.FirstWidth:=TargetWidth;
   XSpan.LastWidth:=TargetWidth;
  end else begin
   XSpan.FirstWidth:=((XSpan.First+1)*SourceWidth)-Left;
   XSpan.LastWidth:=Right-(XSpan.Last*SourceWidth);
  end;
  Spans[SX]:=XSpan;
 end;

 // A source amount is depth times its own relative area. Its destination
 // shares are proportional to overlap times destination area. Dividing by
 // that same destination area to obtain a depth cancels the last factor.
 UnitWeight:=TargetWidth*TargetWidth;
 Index:=0;
 for SY:=0 to SourceWidth-1 do begin
  YSpan:=Spans[SY];
  for SX:=0 to SourceWidth-1 do begin
   Move(Source^,Bits,SizeOf(Bits));
   if (Bits>=$7f800000) and (Bits<>$80000000) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Invalid saved surface water depth');
   end;
   Amount:=Source^;
   inc(Source);
   if Amount>0.0 then begin
    if SourceMetric then begin
     Amount:=Amount*aSourceAreas[Index];
    end;
    if TargetMetric then begin
     Area:=0.0;
     XSpan:=Spans[SX];
     for TY:=YSpan.First to YSpan.Last do begin
      Base:=TY*TargetWidth;
      Height:=Overlap(YSpan,TY);
      for TX:=XSpan.First to XSpan.Last do begin
       Area:=Area+((Height*Overlap(XSpan,TX))*aTargetAreas[Base+TX]);
      end;
     end;
    end else begin
     Area:=UnitWeight;
    end;
    Columns[SX]:=Amount/Area;
   end else begin
    Columns[SX]:=0.0;
   end;
   inc(Index);
  end;

  // A monotonically advancing sweep needs a single accumulator row.
  // Emit each depth once, after all its source rows have contributed.
  for TY:=YSpan.First to YSpan.Last do begin
   Height:=Overlap(YSpan,TY);
   for SX:=0 to SourceWidth-1 do begin
    if Columns[SX]>0.0 then begin
     XSpan:=Spans[SX];
     Value:=Columns[SX]*Height;
     for TX:=XSpan.First to XSpan.Last do begin
      Row[TX]:=Row[TX]+(Value*Overlap(XSpan,TX));
     end;
    end;
   end;
   if ((TY+1)*SourceWidth)<=((SY+1)*TargetWidth) then begin
    Base:=TY*TargetWidth;
    for TX:=0 to TargetWidth-1 do begin
     if Row[TX]>LargestDepth then begin
      raise EpvScene3DPlanetWaterStoreys.Create('Surface water depth exceeds the target range');
     end;
     Target[Base+TX]:=Row[TX];
     Row[TX]:=0.0;
    end;
   end;
  end;
 end;
 aData.Size:=length(Target)*SizeOf(TpvFloat);
 Move(Target[0],aData.Memory^,length(Target)*SizeOf(TpvFloat));
 aData.Position:=0;
end;

// The source grid may no longer be present on the device. Run the same
// projection and metric calculation as the simulation for each grid.
// A small host-visible strip avoids allocating a second five-channel map.
procedure BakeWaterAreas(const aResolution:TpvUInt32;const aDevice:TpvVulkanDevice;const aQueue:TpvVulkanQueue;
                         out aAreas:TpvFloatDynamicArray);
const StripWords=2*1024*1024;
type TPush=packed record
      Resolution,FirstRow:TpvUInt32;
     end;
var Push:TPush;
    Shader:TpvVulkanShaderModule;
    Stage:TpvVulkanPipelineShaderStage;
    SetLayout:TpvVulkanDescriptorSetLayout;
    Layout:TpvVulkanPipelineLayout;
    Pool:TpvVulkanDescriptorPool;
    Descriptor:TpvVulkanDescriptorSet;
    Pipeline:TpvVulkanComputePipeline;
    Buffer:TpvVulkanBuffer;
    CommandPool:TpvVulkanCommandPool;
    Command:TpvVulkanCommandBuffer;
    Fence:TpvVulkanFence;
    Barrier:TVkMemoryBarrier;
    Stream:TStream;
    Rows,Count:TpvUInt32;
    Bytes:TpvSizeInt;
    Mapped:Pointer;
begin
 if not (assigned(aDevice) and assigned(aQueue)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Missing device for the water area conversion');
 end;
 SetLength(aAreas,WaterMapCount(aResolution));
 Rows:=((StripWords div aResolution) shr 4) shl 4;
 if Rows>aResolution then begin
  Rows:=aResolution;
 end;
 Shader:=nil;
 Stage:=nil;
 SetLayout:=nil;
 Layout:=nil;
 Pool:=nil;
 Descriptor:=nil;
 Pipeline:=nil;
 Buffer:=nil;
 CommandPool:=nil;
 Command:=nil;
 Fence:=nil;
 try
  Stream:=pvScene3DShaderVirtualFileSystem.GetFile('planet_water_resize_metric_comp.spv');
  try
   Shader:=TpvVulkanShaderModule.Create(aDevice,Stream);
  finally
   FreeAndNil(Stream);
  end;
  Stage:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,Shader,'main');
  SetLayout:=TpvVulkanDescriptorSetLayout.Create(aDevice);
  SetLayout.AddBinding(0,TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_BUFFER),1,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),[],0);
  SetLayout.Initialize;
  Layout:=TpvVulkanPipelineLayout.Create(aDevice);
  Layout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TPush));
  Layout.AddDescriptorSetLayout(SetLayout);
  Layout.Initialize;
  Pipeline:=TpvVulkanComputePipeline.Create(aDevice,nil,0,Stage,Layout,nil,0);
  Buffer:=TpvVulkanBuffer.Create(aDevice,Rows*aResolution*SizeOf(TpvFloat),
                                TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT),VK_SHARING_MODE_EXCLUSIVE,[],
                                TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT),
                                TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT) or
                                TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT),
                                0,0,0,0,0,0,[],0,pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.ResizeAreas');
  Pool:=TpvVulkanDescriptorPool.Create(aDevice,TVkDescriptorPoolCreateFlags(VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT),1);
  Pool.AddDescriptorPoolSize(TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_BUFFER),1);
  Pool.Initialize;
  Descriptor:=TpvVulkanDescriptorSet.Create(Pool,SetLayout);
  Descriptor.WriteToDescriptorSet(0,0,1,TVkDescriptorType(VK_DESCRIPTOR_TYPE_STORAGE_BUFFER),[],[Buffer.DescriptorBufferInfo],[],false);
  Descriptor.Flush;
  CommandPool:=TpvVulkanCommandPool.Create(aDevice,aQueue.QueueFamilyIndex,
                                          TVkCommandPoolCreateFlags(VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT));
  Command:=TpvVulkanCommandBuffer.Create(CommandPool,VK_COMMAND_BUFFER_LEVEL_PRIMARY);
  Fence:=TpvVulkanFence.Create(aDevice);
  Barrier:=TVkMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT),TVkAccessFlags(VK_ACCESS_HOST_READ_BIT));
  Push.Resolution:=aResolution;
  Push.FirstRow:=0;
  Mapped:=Buffer.Memory.MapMemory;
  try
   while Push.FirstRow<aResolution do begin
    Count:=aResolution-Push.FirstRow;
    if Count>Rows then begin
     Count:=Rows;
    end;
    if Push.FirstRow>0 then begin
     Command.Reset(TVkCommandBufferResetFlags(0));
    end;
    Command.BeginRecording(TVkCommandBufferUsageFlags(VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT));
    Command.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,Pipeline.Handle);
    Command.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,Layout.Handle,0,1,@Descriptor.Handle,0,nil);
    Command.CmdPushConstants(Layout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TPush),@Push);
    Command.CmdDispatch((aResolution+15) shr 4,(Count+15) shr 4,1);
    Command.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                               TVkPipelineStageFlags(VK_PIPELINE_STAGE_HOST_BIT),0,1,@Barrier,0,nil,0,nil);
    Command.EndRecording;
    Command.Execute(aQueue,TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),nil,nil,Fence,true);
    Bytes:=Count*aResolution*SizeOf(TpvFloat);
    Buffer.Invalidate(Mapped,0,Bytes);
    Move(Mapped^,aAreas[Push.FirstRow*aResolution],Bytes);
    inc(Push.FirstRow,Count);
   end;
  finally
   Buffer.Memory.UnmapMemory;
  end;
 finally
  FreeAndNil(Fence);
  FreeAndNil(Command);
  FreeAndNil(CommandPool);
  FreeAndNil(Descriptor);
  FreeAndNil(Pool);
  FreeAndNil(Buffer);
  FreeAndNil(Pipeline);
  FreeAndNil(Layout);
  FreeAndNil(SetLayout);
  FreeAndNil(Stage);
  FreeAndNil(Shader);
 end;
end;

procedure ResizeWaterDepths(const aData:TMemoryStream;const aSourceResolution,aTargetResolution:TpvUInt32;
                            const aSourceMetric,aTargetMetric:Boolean;const aDevice:TpvVulkanDevice;const aQueue:TpvVulkanQueue);
var SourceAreas,TargetAreas:TpvFloatDynamicArray;
begin
 CheckWaterData(aData,aSourceResolution,aTargetResolution);
 if (aSourceResolution=aTargetResolution) and (aSourceMetric=aTargetMetric) then begin
  aData.Position:=0;
  exit;
 end;
 SourceAreas:=nil;
 TargetAreas:=nil;
 if aSourceMetric then begin
  BakeWaterAreas(aSourceResolution,aDevice,aQueue,SourceAreas);
 end;
 if aTargetMetric then begin
  BakeWaterAreas(aTargetResolution,aDevice,aQueue,TargetAreas);
 end;
 RedistributeWaterDepths(aData,aSourceResolution,aTargetResolution,SourceAreas,TargetAreas);
end;

end.
