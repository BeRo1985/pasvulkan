// The vertex and index buffers are shared by all GI views of one frame.
// The frame fence protects both the geometry and its acceleration structure.
procedure TpvScene3DPlanet.TWaterSimulation.ReleaseWaterGISlot(const aSlot:PWaterGISlot);
begin
 if assigned(aSlot^.BLAS) then begin
  FreeAndNil(aSlot^.BLAS);
  fWaterGIMetadataChanged:=true;
 end;
 FreeAndNil(aSlot^.Vertices);
 FreeAndNil(aSlot^.Indices);
 aSlot^.Capacity:=0;
 aSlot^.Ready:=false;
end;

procedure TpvScene3DPlanet.TWaterSimulation.ReleaseWaterGI;
var Index:TpvSizeInt;
begin
 for Index:=0 to MaxInFlightFrames-1 do begin
  ReleaseWaterGISlot(@fWaterGISlots[Index]);
 end;
 FreeAndNil(fWaterGIPipeline);
 FreeAndNil(fWaterGIStage);
 FreeAndNil(fWaterGIModule);
 FreeAndNil(fWaterGILayout);
end;

procedure TpvScene3DPlanet.TWaterSimulation.ExecuteWaterGI(const aCommandBuffer:TpvVulkanCommandBuffer;const aInFlightFrameIndex:TpvSizeInt);
type TPush=packed record
      State,Vertices,Indices,HeightSource:TVkDeviceAddress;
      Capacity:TpvUInt32;
      BottomRadius,TopRadius:TpvFloat;
     end;
var Slot:PWaterGISlot;
    Scene:TpvScene3D;
    Stream:TStream;
    Push:TPush;
    Needed:Boolean;
    Index:TpvSizeInt;
    Texels,Rooms,Groups,Rows:TpvUInt32;
    Capacity,RoomBound:TpvUInt64;
    Commands:array[0..15] of TpvUInt32;
 function Buffer(const aBytes:TVkDeviceSize;const aFlags:TVkBufferUsageFlags;const aName:TpvUTF8String):TpvVulkanBuffer;
 var Usage:TVkBufferUsageFlags;
     Limit:TVkDeviceSize;
 begin
  Limit:=fVulkanDevice.PhysicalDevice.Vulkan11Properties.maxMemoryAllocationSize;
  if (Limit>0) and (aBytes>Limit) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water GI geometry exceeds the device allocation limit');
  end;
  Usage:=aFlags or TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or
         TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_DST_BIT) or
         TVkBufferUsageFlags(VK_BUFFER_USAGE_TRANSFER_SRC_BIT) or
         TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR) or Scene.AccelerationStructureInputBufferUsageFlags;
  result:=TpvVulkanBuffer.Create(fVulkanDevice,aBytes,Usage,fPlanet.fGlobalBufferSharingMode,fPlanet.fGlobalBufferQueueFamilyIndices,
                                 0,TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT),0,0,0,0,0,0,[],0,
                                 pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.GI.'+aName);
 end;
begin
 Slot:=@fWaterGISlots[aInFlightFrameIndex];
 Slot^.Ready:=false;
 Scene:=TpvScene3D(fPlanet.fScene3D);
 Texels:=fStoreysCapacity[aInFlightFrameIndex];
 Rooms:=fStoreysRoomCount[aInFlightFrameIndex];
 if not assigned(fStoreysViews[aInFlightFrameIndex]) or (Rooms<=Texels) or (Texels=0) then begin
  ReleaseWaterGISlot(Slot);
  exit;
 end;
 Needed:=Scene.RaytracingActive;
 if not Needed then begin
  Scene.RendererInstanceLock.Acquire;
  try
   for Index:=0 to Scene.RendererInstanceList.Count-1 do begin
    if PlanetGIActive(Scene.RendererInstanceList.Items[Index]) then begin
     Needed:=true;
     break;
    end;
   end;
  finally
   Scene.RendererInstanceLock.Release;
  end;
 end;
 if not Needed then begin
  ReleaseWaterGISlot(Slot);
  exit;
 end;

 // At most six cells touch a column, including the two extra preimages
 // at a fold. A closed corner can participate along the two paths of
 // length one, two or three around each cell, or as the source itself.
 // The other bound counts all rooms and up to three smooth neighbors.
 Capacity:=TpvUInt64(42)*(Rooms-Texels);
 RoomBound:=(TpvUInt64(6)*Rooms)+(TpvUInt64(18)*Texels);
 if Capacity>RoomBound then begin
  Capacity:=RoomBound;
 end;
 if (Capacity>((High(TpvUInt32)-4) div 16)) or
    (Scene.RaytracingActive and ((Capacity*2)>fVulkanDevice.PhysicalDevice.AccelerationStructurePropertiesKHR.maxPrimitiveCount)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water GI surface exceeds the device index range');
 end;
 if not assigned(fWaterGIPipeline) then begin
  try
   fWaterGILayout:=TpvVulkanPipelineLayout.Create(fVulkanDevice);
   fWaterGILayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TPush));
   fWaterGILayout.AddDescriptorSetLayout(fLevelBakeDescriptorSetLayout);
   fWaterGILayout.Initialize;
   Stream:=pvScene3DShaderVirtualFileSystem.GetFile('planet_water_interior_gi_comp.spv');
   try
    fWaterGIModule:=TpvVulkanShaderModule.Create(fVulkanDevice,Stream);
   finally
    FreeAndNil(Stream);
   end;
   fWaterGIStage:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,fWaterGIModule,'main');
   fWaterGIPipeline:=TpvVulkanComputePipeline.Create(fVulkanDevice,pvApplication.VulkanPipelineCache,
                                                     TVkPipelineCreateFlags(0),fWaterGIStage,fWaterGILayout,nil,0);
  except
   ReleaseWaterGI;
   raise;
  end;
 end;
 if Slot^.Capacity<Capacity then begin
  ReleaseWaterGISlot(Slot);
  try
   Slot^.Vertices:=Buffer(((Capacity*4)+1)*SizeOf(TMeshVertex),TVkBufferUsageFlags(VK_BUFFER_USAGE_VERTEX_BUFFER_BIT),'Vertices');
   Slot^.Indices:=Buffer(((Capacity*6)+16)*SizeOf(TpvUInt32),TVkBufferUsageFlags(VK_BUFFER_USAGE_INDEX_BUFFER_BIT) or
                         TVkBufferUsageFlags(VK_BUFFER_USAGE_INDIRECT_BUFFER_BIT),'Indices');
   Slot^.Capacity:=TpvUInt32(Capacity);
  except
   ReleaseWaterGISlot(Slot);
   raise;
  end;
 end;

 // No host readback of live triangle counts. The direct build sees an
 // inactive triangle through the NaN sentinel for every unused slot.
 FillChar(Commands,SizeOf(Commands),#0);
 Commands[1]:=1;
 Commands[9]:=SizeOf(Commands);
 aCommandBuffer.CmdUpdateBuffer(Slot^.Indices.Handle,0,SizeOf(Commands),@Commands[0]);
 if Scene.RaytracingActive and not Scene.RaytracingIndirectBuild then begin
  aCommandBuffer.CmdFillBuffer(Slot^.Vertices.Handle,0,SizeOf(TMeshVertex),$7fc00000);
  aCommandBuffer.CmdFillBuffer(Slot^.Indices.Handle,SizeOf(Commands),Slot^.Indices.Size-SizeOf(Commands),0);
 end;
 Push.State:=fStoreysViews[aInFlightFrameIndex].DeviceAddress;
 Push.Vertices:=Slot^.Vertices.DeviceAddress;
 Push.Indices:=Slot^.Indices.DeviceAddress;
 Push.HeightSource:=0;
 if fPlanet.fUsePlanetHeightMapBuffer then begin
  Push.HeightSource:=fPlanet.fData.fHeightMapBuffer.DeviceAddress;
 end;
 Push.Capacity:=Slot^.Capacity;
 Push.BottomRadius:=fPlanet.fBottomRadius;
 Push.TopRadius:=fPlanet.fTopRadius;
 Groups:=(Texels+255) shr 8;
 Rows:=(Groups+65534) div 65535;
 TpvScene3DPlanetWaterGPU.Barrier(aCommandBuffer);
 aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fWaterGIPipeline.Handle);
 aCommandBuffer.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,fWaterGILayout.Handle,0,1,
                                      @fLevelBakeDescriptorSets[aInFlightFrameIndex].Handle,0,nil);
 aCommandBuffer.CmdPushConstants(fWaterGILayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(Push),@Push);
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommandBuffer,TpvWaterPass.GI);
 aCommandBuffer.CmdDispatch((Groups+Rows-1) div Rows,Rows,1);
 TpvScene3DPlanetWaterGPU.Barrier(aCommandBuffer);
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommandBuffer);
 Slot^.Ready:=true;
end;

function TpvScene3DPlanet.WaterGIAvailable(const aInFlightFrameIndex:TpvSizeInt):Boolean;
begin
 result:=assigned(fWaterSimulation) and TpvScene3D(fScene3D).EnableWater and
         fWaterSimulation.fWaterGISlots[aInFlightFrameIndex].Ready;
end;

function TpvScene3DPlanet.UpdateWaterRaytracing(const aInFlightFrameIndex:TpvSizeInt):Boolean;
const TypePlanetWater=5;
      WaterMask=TpvRaytracingCullMask.CameraView or TpvRaytracingCullMask.Reflection;
var Scene:TpvScene3D;
    Slot:TWaterSimulation.PWaterGISlot;
    BLAS:TpvRaytracing.TBottomLevelAccelerationStructure;
    Instance:TpvRaytracing.TBottomLevelAccelerationStructure.TInstance;
    Item:TpvRaytracingBLASGeometryInfoBufferItem;
    Info:PpvRaytracingBLASGeometryInfoBufferItem;
    Index:TpvSizeInt;
    Active:Boolean;
    Matrix:TpvMatrix4x4;
begin
 result:=false;
 if not assigned(fWaterSimulation) then begin
  exit;
 end;
 Scene:=TpvScene3D(fScene3D);
 result:=fWaterSimulation.fWaterGIMetadataChanged;
 fWaterSimulation.fWaterGIMetadataChanged:=false;
 for Index:=0 to Scene.CountInFlightFrames-1 do begin
  Slot:=@fWaterSimulation.fWaterGISlots[Index];
  Active:=(Index=aInFlightFrameIndex) and WaterGIAvailable(Index);
  BLAS:=Slot^.BLAS;
  if not Active then begin
   // Preserve the address and metadata for frames still tracing this
   // geometry. The new TLAS includes only this frame's water.
   if assigned(BLAS) and (BLAS.BottomLevelAccelerationStructureInstanceList.Count>0) then begin
    Instance:=BLAS.BottomLevelAccelerationStructureInstanceList.RawItems[0];
    if Instance.AccelerationStructureInstance.Mask<>0 then begin
     Instance.AccelerationStructureInstance.Mask:=0;
     Instance.NewGeneration;
     Scene.RaytracingBLASManager.MarkTopLevelAccelerationStructureAsDirty;
    end;
   end;
   continue;
  end;
  Matrix:=Scene.TransformOrigin(fData.ModelMatrix,aInFlightFrameIndex,false);
  Item:=TpvRaytracingBLASGeometryInfoBufferItem.Create(TypePlanetWater,fIndex,TpvUInt32(Slot^.Vertices.DeviceAddress),
                                                       TpvUInt32(Slot^.Vertices.DeviceAddress shr 32));
  if not assigned(BLAS) then begin
   BLAS:=Scene.RaytracingBLASManager.AcquireBottomLevelAccelerationStructure(
          TVkBuildAccelerationStructureFlagsKHR(VK_BUILD_ACCELERATION_STRUCTURE_PREFER_FAST_BUILD_BIT_KHR),
          true,false,pvAllocationGroupIDScene3DRaytracing,'PlanetWater');
   try
    BLAS.AccelerationStructureGeometry.AddTriangles(Slot^.Vertices,0,Slot^.Capacity*4,SizeOf(TMeshVertex),
                                                    Slot^.Indices,64,Slot^.Capacity*6,true,nil,0);
    BLAS.Initialize;
    if Scene.RaytracingIndirectBuild and assigned(BLAS.AccelerationStructure) then begin
     BLAS.AccelerationStructure.SetIndirectBuild(Slot^.Indices.DeviceAddress+32,SizeOf(TVkAccelerationStructureBuildRangeInfoKHR));
    end;
    BLAS.GeometryInfoBufferItemList.Add(Item);
    BLAS.AcquireInstance(Matrix,-1,WaterMask,0,0);
    Slot^.BLAS:=BLAS;
   except
    FreeAndNil(BLAS);
    raise;
   end;
   result:=true;
  end;
  Info:=BLAS.GetGeometryInfo(0);
  if assigned(Info) and (result or (Info^.ObjectIndex<>TpvUInt32(fIndex))) then begin
   Info^:=Item;
   BLAS.GeometryInfoBufferItemList.ItemArray[0]:=Item;
   Scene.RaytracingBLASManager.GeometryInfoManager.Dirty:=true;
   result:=true;
  end;
  Instance:=BLAS.BottomLevelAccelerationStructureInstanceList.RawItems[0];
  Instance.AccelerationStructureInstance.Transform:=Matrix;
  Instance.AccelerationStructureInstance.Mask:=WaterMask;
  Instance.NewGeneration;
  // The number and identity of active primitives can change each frame.
  BLAS.Enqueue(false);
  Scene.RaytracingBLASManager.MarkTopLevelAccelerationStructureAsDirty;
 end;
end;
