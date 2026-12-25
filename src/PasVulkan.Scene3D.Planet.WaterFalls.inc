function TpvScene3DPlanet.GetWaterFallSounds(out aSounds:TWaterFallSounds;out aOverflow:TpvUInt32):Boolean;
begin
 aSounds:=nil;
 aOverflow:=0;
 fWaterProbeLock.Acquire;
 try
  result:=(fWaterProbeAddress<>0) and (fWaterFallAccepted<>0) and (fWaterFallGeneration=fWaterProbeGeneration);
  if result then begin
   aSounds:=copy(fWaterFallSounds,0,length(fWaterFallSounds));
   aOverflow:=fWaterFallOverflow;
  end;
 finally
  fWaterProbeLock.Release;
 end;
end;

// Only the summary passes back to the CPU, after the frame fence protecting
// this view slot. Ignore stale slots even on a reload of the same revision.
procedure TpvScene3DPlanet.ReadWaterFalls(const aSlot:TWaterFallSlot);
var Summary:PWaterFallSummary;
    Mapped:Pointer;
    Index:TpvInt32;
begin
 if (aSlot.Serial=0) or not assigned(aSlot.Download) then begin
  exit;
 end;
 Mapped:=aSlot.Download.Memory.MapMemory;
 try
  aSlot.Download.Invalidate(Mapped,0,SizeOf(TWaterFallSummary));
  Summary:=PWaterFallSummary(Mapped);
  fWaterProbeLock.Acquire;
  try
   if (aSlot.Generation<>fWaterProbeGeneration) or (aSlot.Serial<=fWaterFallAccepted) or
      (Summary^.Topology<>fWaterProbeMap.Number) or (Summary^.Count>length(Summary^.Rows)) then begin
    exit;
   end;
   fWaterFallGeneration:=aSlot.Generation;
   fWaterFallAccepted:=aSlot.Serial;
   fWaterFallOverflow:=Summary^.Overflow;
   SetLength(fWaterFallSounds,Summary^.Count);
   for Index:=0 to length(fWaterFallSounds)-1 do begin
    fWaterFallSounds[Index].Position:=TpvVector3.Create(Summary^.Rows[Index].X,Summary^.Rows[Index].Y,Summary^.Rows[Index].Z);
    fWaterFallSounds[Index].Flow:=Summary^.Rows[Index].Flow;
    fWaterFallSounds[Index].Drop:=Summary^.Rows[Index].Drop;
   end;
  finally
   fWaterProbeLock.Release;
  end;
 finally
  aSlot.Download.Memory.UnmapMemory;
 end;
end;

procedure TpvScene3DPlanet.TWaterGridSelectPass.CollectWaterFalls(const aCommand:TpvVulkanCommandBuffer;
                                                                 const aPlanet:TpvScene3DPlanet;
                                                                 var aSlot:TWaterFallSlot);
const Bytes=SizeOf(TWaterFallSummary)+(16384*32);
var Region:TVkBufferCopy;
    MemoryBarrier:TVkMemoryBarrier;
begin
 if fPushConstants.StoreysInfo=0 then begin
  aSlot.Serial:=0;
  FreeAndNil(aSlot.Download);
  FreeAndNil(aSlot.Draw);
  exit;
 end;
 aPlanet.ReadWaterFalls(aSlot);
 if not assigned(aSlot.Draw) then begin
  aSlot.Draw:=TpvVulkanBuffer.Create(fVulkanDevice,Bytes,
                                     TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or
                                     TVkBufferUsageFlags(VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT) or
                                     TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_SRC_BIT) or
                                     TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR),
                                     aPlanet.fGlobalBufferSharingMode,aPlanet.fGlobalBufferQueueFamilyIndices,
                                     0,TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT),0,0,0,0,0,0,[],0,
                                     pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.Falls');
 end;
 if not assigned(aSlot.Download) then begin
  aSlot.Download:=TpvVulkanBuffer.Create(fVulkanDevice,SizeOf(TWaterFallSummary),
                                         TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_DST_BIT),
                                         aPlanet.fGlobalBufferSharingMode,aPlanet.fGlobalBufferQueueFamilyIndices,
                                         TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT),
                                         TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT) or
                                         TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT),
                                         0,0,0,0,0,0,[],0,pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.FallSummary');
 end;
 aPlanet.fWaterProbeLock.Acquire;
 try
  inc(aPlanet.fWaterFallSerial);
  aSlot.Serial:=aPlanet.fWaterFallSerial;
  aSlot.Generation:=aPlanet.fWaterProbeGeneration;
 finally
  aPlanet.fWaterProbeLock.Release;
 end;
 fPushConstants.WaterFalls:=aSlot.Draw.DeviceAddress;
 fPushConstants.WaterFallStep:=aPlanet.fWaterRainSettings.fTimeStep;
 fPushConstants.WaterFallGravity:=aPlanet.fWaterRainSettings.fGravity;
 aCommand.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fInteriorPipelines[2].Handle);
 aCommand.CmdPushConstants(fPipelineLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),
                           0,SizeOf(TWaterRenderPassPushConstants),@fPushConstants);
 aCommand.CmdDispatch(1,1,1);
 MemoryBarrier:=TVkMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_SHADER_WRITE_BIT),TVkAccessFlags(VK_ACCESS_TRANSFER_READ_BIT));
 aCommand.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT),
                             TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),0,1,@MemoryBarrier,0,nil,0,nil);
 Region.srcOffset:=0;
 Region.dstOffset:=0;
 Region.size:=SizeOf(TWaterFallSummary);
 aCommand.CmdCopyBuffer(aSlot.Draw.Handle,aSlot.Download.Handle,1,@Region);
 MemoryBarrier:=TVkMemoryBarrier.Create(TVkAccessFlags(VK_ACCESS_TRANSFER_WRITE_BIT),TVkAccessFlags(VK_ACCESS_HOST_READ_BIT));
 aCommand.CmdPipelineBarrier(TVkPipelineStageFlags(VK_PIPELINE_STAGE_TRANSFER_BIT),
                             TVkPipelineStageFlags(VK_PIPELINE_STAGE_HOST_BIT),0,1,@MemoryBarrier,0,nil,0,nil);
 aCommand.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fPipeline.Handle);
end;

procedure TpvScene3DPlanet.TWaterRenderPass.CreateWaterFallPipeline(const aRenderPass:TpvVulkanRenderPass);
var Stream:TStream;
    Module:TpvVulkanShaderModule;
    Vertex,Fragment:TpvVulkanPipelineShaderStage;
    Cave:TVkBool32;
begin
 Stream:=pvScene3DShaderVirtualFileSystem.GetFile('planet_waterfall_vert.spv');
 try
  Module:=TpvVulkanShaderModule.Create(fVulkanDevice,Stream);
  try
   Vertex:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_VERTEX_BIT,Module,'main');
   try
    Fragment:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_FRAGMENT_BIT,fWaterFragmentShaderModule,'main');
    try
     Cave:=TVkBool32(1);
     Fragment.AddSpecializationMapEntry(47,0,SizeOf(Cave));
     Fragment.AddSpecializationDataFromMemory(@Cave,SizeOf(Cave),true);
     fInteriorPipelines[2]:=TpvVulkanGraphicsPipeline.Create(fVulkanDevice,TpvScene3DRenderer(fRenderer).VulkanPipelineCache,
                                                            0,[],fPipelineLayout,aRenderPass,0,nil,0);
     fInteriorPipelines[2].Assign(fWaterGridPipeline);
     fInteriorPipelines[2].DepthStencilState.DepthWriteEnable:=false;
     // Premultiplied sheets over the completed surface, without touching its depth or atmospheric weight.
     fInteriorPipelines[2].ColorBlendState.AddColorBlendAttachmentState(true,
                                                                         VK_BLEND_FACTOR_ONE,VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,VK_BLEND_OP_ADD,
                                                                         VK_BLEND_FACTOR_ONE,VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA,VK_BLEND_OP_ADD,
                                                                         TVkColorComponentFlags(VK_COLOR_COMPONENT_R_BIT) or
                                                                         TVkColorComponentFlags(VK_COLOR_COMPONENT_G_BIT) or
                                                                         TVkColorComponentFlags(VK_COLOR_COMPONENT_B_BIT) or
                                                                         TVkColorComponentFlags(VK_COLOR_COMPONENT_A_BIT));
     fInteriorPipelines[2].ColorBlendState.AddColorBlendAttachmentState(false,
                                                                         VK_BLEND_FACTOR_ONE,VK_BLEND_FACTOR_ZERO,VK_BLEND_OP_ADD,
                                                                         VK_BLEND_FACTOR_ONE,VK_BLEND_FACTOR_ZERO,VK_BLEND_OP_ADD,
                                                                         TVkColorComponentFlags(0));
     fInteriorPipelines[2].AddStage(Vertex);
     fInteriorPipelines[2].AddStage(Fragment);
     fInteriorPipelines[2].Initialize;
     fVulkanDevice.DebugUtils.SetObjectName(fInteriorPipelines[2].Handle,VK_OBJECT_TYPE_PIPELINE,'Planet.Water.Falls');
    finally
     FreeAndNil(Fragment);
    end;
   finally
    FreeAndNil(Vertex);
   end;
  finally
   FreeAndNil(Module);
  end;
 finally
  FreeAndNil(Stream);
 end;
end;

procedure TpvScene3DPlanet.TWaterRenderPass.DrawWaterFalls(const aCommand:TpvVulkanCommandBuffer;
                                                           const aPlanet:TpvScene3DPlanet;
                                                           const aSlot:TWaterFallSlot);
begin
 if assigned(aSlot.Draw) then begin
  fPushConstants.WaterFalls:=aSlot.Draw.DeviceAddress;
  fPushConstants.WaterFallStep:=aPlanet.fWaterRainSettings.fTimeStep;
  fPushConstants.WaterFallGravity:=aPlanet.fWaterRainSettings.fGravity;
  aCommand.CmdBindPipeline(VK_PIPELINE_BIND_POINT_GRAPHICS,fInteriorPipelines[2].Handle);
  aCommand.CmdPushConstants(fPipelineLayout.Handle,
                            TVkShaderStageFlags(VK_SHADER_STAGE_VERTEX_BIT) or
                            TVkShaderStageFlags(VK_SHADER_STAGE_TESSELLATION_CONTROL_BIT) or
                            TVkShaderStageFlags(VK_SHADER_STAGE_TESSELLATION_EVALUATION_BIT) or
                            TVkShaderStageFlags(VK_SHADER_STAGE_FRAGMENT_BIT),
                            0,SizeOf(TWaterRenderPassPushConstants),@fPushConstants);
  aCommand.CmdDrawIndirect(aSlot.Draw.Handle,0,1,SizeOf(TVkDrawIndirectCommand));
 end;
end;
