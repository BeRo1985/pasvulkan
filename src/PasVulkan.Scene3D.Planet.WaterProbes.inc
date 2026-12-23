const WaterProbeCapacity=2048;
      WaterProbeSearchCount=64;
      WaterProbeReady=1;
      WaterProbeManaged=2;
      WaterProbeSolid=4;
      WaterProbeFull=8;
      WaterProbeHabitat=16;
      WaterProbeOrdinal=32;

function TpvScene3DPlanet.TWaterProbeRow.Covers(const aTexel:TpvUInt32;const aHeight:TpvInt32;const aRevision:TpvUInt64):Boolean;
begin
 result:=((Flags and WaterProbeReady)<>0) and (TopologyRevision=aRevision) and (Texel=aTexel) and
         (((Flags and WaterProbeManaged)=0) or
          (((Flags and WaterProbeSolid)<>0) and (Height=aHeight)) or
          (((Flags and WaterProbeSolid)=0) and (Height>=Bottom) and (Height<Ceiling) and
           (aHeight>=Bottom) and (aHeight<Ceiling)));
end;

procedure TpvScene3DPlanet.TWaterProbeRow.Decode(const aBottomRadius:TpvFloat;out aWater:TWaterSample);
const Scale=1.0/1048576.0;
begin
 FillChar(aWater,SizeOf(aWater),#0);
 aWater.Storey:=-1;
 aWater.Valid:=(Flags and WaterProbeReady)<>0;
 aWater.Managed:=(Flags and WaterProbeManaged)<>0;
 aWater.Solid:=(Flags and WaterProbeSolid)<>0;
 aWater.TopologyRevision:=TopologyRevision;
 aWater.WaterRevision:=WaterRevision;
 if aWater.Valid and aWater.Managed and not aWater.Solid then begin
  aWater.Storey:=Storey;
  aWater.FloorRadius:=aBottomRadius+(Bottom*Scale);
  if Ceiling<>High(TpvInt32) then begin
   aWater.CeilingRadius:=aBottomRadius+(Ceiling*Scale);
   aWater.Full:=(Flags and WaterProbeFull)<>0;
  end;
  if aWater.Full then begin
   aWater.Depth:=(TpvInt64(Ceiling)-Bottom)*Scale;
   aWater.SurfaceRadius:=aWater.CeilingRadius;
  end else begin
   aWater.Depth:=Depth;
   aWater.SurfaceRadius:=aWater.FloorRadius+Depth;
  end;
  aWater.Flow:=TpvVector3.InlineableCreate(VelocityX,VelocityY,VelocityZ);
 end;
end;

// Capture the exact conservative key list for this revision, including its
// smooth neighbors. Later revisions may be prepared before this one is visible.
procedure TpvScene3DPlanet.CaptureWaterProbeMap(const aNumber:TpvUInt64;const aTexels:TpvScene3DPlanetWaterWords);
var Index:TpvSizeInt;
begin
 fWaterProbeLock.Acquire;
 try
  Index:=length(fWaterProbeMaps);
  while (Index>0) and (fWaterProbeMaps[Index-1].Number>=aNumber) do begin
   dec(Index);
  end;
  SetLength(fWaterProbeMaps,Index+1);
  fWaterProbeMaps[Index].Number:=aNumber;
  fWaterProbeMaps[Index].Texels:=aTexels;
 finally
  fWaterProbeLock.Release;
 end;
end;

// Called under fWaterProbeLock. An old frame can finish after a replacement
// with identical revision numbers and even identical device addresses.
procedure TpvScene3DPlanet.InvalidateWaterProbes;
begin
 inc(fWaterProbeGeneration);
 fWaterProbeCount:=0;
 fWaterProbeRequests:=nil;
 fWaterProbeAnswers:=nil;
 fWaterProbeRequestHeads:=nil;
 fWaterProbeAnswerHeads:=nil;
 fWaterProbeHabitats:=nil;
 fWaterProbeHabitatCount:=0;
 fWaterProbeHabitatCursor:=0;
 fWaterProbeSearch:=false;
end;

procedure TpvScene3DPlanet.ResetWaterProbeMap;
begin
 if assigned(fWaterProbeLock) then begin
  fWaterProbeLock.Acquire;
  try
   InvalidateWaterProbes;
   fWaterProbeAddress:=0;
   fWaterProbeMaps:=nil;
   fWaterProbeMap.Texels:=nil;
   fWaterProbeMap.Number:=0;
  finally
   fWaterProbeLock.Release;
  end;
 end;
end;

// Only the publisher calls this routine, with the volume lock already held.
// Game queries never acquire the volume lock and never retain the live graph.
procedure TpvScene3DPlanet.RefreshWaterProbeMap;
var State:TpvScene3DPlanetWaterGPU.TRevision;
    Address:TVkDeviceAddress;
    Number:TpvUInt64;
    Index,First:TpvSizeInt;
begin
 Address:=0;
 Number:=0;
 if assigned(fWaterGraph) and fWaterGraph.Coupled then begin
  State:=fWaterGraph.Live;
  if assigned(State) then begin
   Number:=State.Number;
   if (State.Layout.Header[5]>0) and assigned(State.Data) then begin
    Address:=State.Data.DeviceAddress;
   end;
  end;
 end;
 fWaterProbeLock.Acquire;
 try
  if (fWaterProbeAddress<>Address) or (fWaterProbeMap.Number<>Number) then begin
   InvalidateWaterProbes;
   if (fWaterProbeMap.Number<>Number) or (Address=0) then begin
    fWaterProbeMap.Texels:=nil;
   end;
   fWaterProbeMap.Number:=Number;
   fWaterProbeAddress:=Address;
   First:=0;
   while (First<length(fWaterProbeMaps)) and (fWaterProbeMaps[First].Number<=Number) do begin
    if (fWaterProbeMaps[First].Number=Number) and (Address<>0) then begin
     fWaterProbeMap.Texels:=fWaterProbeMaps[First].Texels;
    end;
    inc(First);
   end;
   if First>0 then begin
    for Index:=First to length(fWaterProbeMaps)-1 do begin
     fWaterProbeMaps[Index-First]:=fWaterProbeMaps[Index];
    end;
    SetLength(fWaterProbeMaps,length(fWaterProbeMaps)-First);
   end;
  end;
 finally
  fWaterProbeLock.Release;
 end;
end;

function TpvScene3DPlanet.WaterProbeCandidate(const aTexel:TpvUInt32):Boolean;
var First,Last,Middle:TpvSizeInt;
begin
 // An imported graph can lack a host directory. Only the GPU can reject a key then.
 result:=true;
 First:=0;
 Last:=length(fWaterProbeMap.Texels);
 if Last>0 then begin
  while First<Last do begin
   Middle:=First+((Last-First) shr 1);
   if fWaterProbeMap.Texels[Middle]=aTexel then begin
    exit;
   end else if fWaterProbeMap.Texels[Middle]<aTexel then begin
    First:=Middle+1;
   end else begin
    Last:=Middle;
   end;
  end;
  result:=false;
 end;
end;

function WaterProbeBucket(const aTexel:TpvUInt32):TpvInt32;
begin
 result:=(aTexel xor (aTexel shr 11) xor (aTexel shr 22)) and (WaterProbeCapacity-1);
end;

// Hash links are one-based so an empty array of heads can be cleared to zero.
procedure TpvScene3DPlanet.QueueWaterProbe(const aTexel:TpvUInt32;const aHeight:TpvInt32;const aBucket:TpvInt32);
var Link:TpvInt32;
    Row:PWaterProbeRow;
begin
 if fWaterProbeCount>=WaterProbeCapacity then begin
  exit;
 end;
 if length(fWaterProbeRequests)=0 then begin
  SetLength(fWaterProbeRequests,WaterProbeCapacity);
  SetLength(fWaterProbeRequestHeads,WaterProbeCapacity);
 end;
 Link:=fWaterProbeRequestHeads[aBucket];
 while Link<>0 do begin
  Row:=@fWaterProbeRequests[Link-1];
  if (Row^.Texel=aTexel) and (Row^.Height=aHeight) then begin
   exit;
  end;
  Link:=Row^.Next;
 end;
 Row:=@fWaterProbeRequests[fWaterProbeCount];
 Row^.Texel:=aTexel;
 Row^.Height:=aHeight;
 Row^.Flags:=0;
 Row^.Next:=fWaterProbeRequestHeads[aBucket];
 inc(fWaterProbeCount);
 fWaterProbeRequestHeads[aBucket]:=fWaterProbeCount;
end;

function TpvScene3DPlanet.GetWaterAt(const aPosition:TpvVector3;out aWater:TWaterSample):Boolean;
var X,Y,Height,Bucket,Link:TpvInt32;
    Texel:TpvUInt32;
    Radius:TpvScalar;
    Row:PWaterProbeRow;
begin
 FillChar(aWater,SizeOf(aWater),#0);
 aWater.Storey:=-1;
 result:=true;
 aWater.Valid:=true;
 if (fWaterMapResolution<=0) or not assigned(fWaterProbeLock) then begin
  exit;
 end;
 fWaterProbeLock.Acquire;
 try
  if fWaterProbeAddress=0 then begin
   exit;
  end;
  Radius:=aPosition.Length;
  if not (Radius>0.0) then begin
   result:=false;
   aWater.Valid:=false;
   aWater.Managed:=true;
   exit;
  end;
  GetWaterMapTexel(aPosition/Radius,X,Y);
  Texel:=(TpvUInt32(Y)*TpvUInt32(fWaterMapResolution))+TpvUInt32(X);
  if not WaterProbeCandidate(Texel) then begin
   exit;
  end;
  Height:=Round(Min(TpvDouble(High(TpvInt32)-1),Max(TpvDouble(Low(TpvInt32)),(TpvDouble(Radius)-fBottomRadius)*1048576.0)));
  Bucket:=WaterProbeBucket(Texel);
  QueueWaterProbe(Texel,Height,Bucket);
  if length(fWaterProbeAnswerHeads)>0 then begin
   Link:=fWaterProbeAnswerHeads[Bucket];
   while Link<>0 do begin
    Row:=@fWaterProbeAnswers[Link-1];
    if Row^.Covers(Texel,Height,fWaterProbeMap.Number) then begin
     Row^.Decode(fBottomRadius,aWater);
     exit;
    end;
    Link:=Row^.Next;
   end;
  end;
  // Until the radius is resolved, do not substitute the water above a ceiling.
  aWater.Managed:=true;
  aWater.Valid:=false;
  result:=false;
 finally
  fWaterProbeLock.Release;
 end;
end;

function TpvScene3DPlanet.GetWaterFlowAt(const aPosition:TpvVector3;out aFlow:TpvVector3):Boolean;
var Water:TWaterSample;
begin
 result:=GetWaterAt(aPosition,Water) and Water.Managed and not Water.Solid;
 aFlow:=Water.Flow;
end;

function TpvScene3DPlanet.GetWaterHabitat(const aIndex:TpvUInt32;out aPosition:TpvVector3;out aWater:TWaterSample):Boolean;
var Row:PWaterProbeRow;
    X,Y:TpvUInt32;
    Direction:TpvVector3;
begin
 result:=false;
 aPosition:=TpvVector3.InlineableCreate(0.0,0.0,0.0);
 FillChar(aWater,SizeOf(aWater),#0);
 aWater.Storey:=-1;
 if (fWaterMapResolution<=0) or not assigned(fWaterProbeLock) then begin
  exit;
 end;
 fWaterProbeLock.Acquire;
 try
  if fWaterProbeAddress<>0 then begin
   fWaterProbeSearch:=true;
   if fWaterProbeHabitatCount>0 then begin
    Row:=@fWaterProbeHabitats[aIndex mod TpvUInt32(fWaterProbeHabitatCount)];
    Row^.Decode(fBottomRadius,aWater);
    X:=Row^.Texel mod TpvUInt32(fWaterMapResolution);
    Y:=Row^.Texel div TpvUInt32(fWaterMapResolution);
    Direction:=OctEqualAreaUnsignedDecode(TpvVector2.InlineableCreate((X+0.5)/fWaterMapResolution,(Y+0.5)/fWaterMapResolution));
    aPosition:=Direction*(aWater.FloorRadius+(0.5*aWater.Depth));
    result:=true;
   end;
  end;
 finally
  fWaterProbeLock.Release;
 end;
end;

procedure TpvScene3DPlanet.TWaterSimulation.ReleaseWaterProbes;
var Index:TpvSizeInt;
begin
 for Index:=0 to MaxInFlightFrames-1 do begin
  FreeAndNil(fWaterProbeSlots[Index].Buffer);
 end;
 FreeAndNil(fWaterProbePipeline);
 FreeAndNil(fWaterProbeStage);
 FreeAndNil(fWaterProbeModule);
 FreeAndNil(fWaterProbeLayout);
end;

// The frame fence protects this slot. A newer slot may already have returned
// or the committed topology may have been replaced while this frame ran.
procedure TpvScene3DPlanet.TWaterSimulation.PrepareWaterProbes(const aInFlightFrameIndex:TpvSizeInt);
var Slot:TWaterProbeSlot;
    Mapped:Pointer;
    Row:PWaterProbeRow;
    Index,Bucket,Search:TpvInt32;
    Duplicate:Boolean;
begin
 Slot:=fWaterProbeSlots[aInFlightFrameIndex];
 if (Slot.Points+Slot.Searches)<=0 then begin
  exit;
 end;
 fWaterProbeSlots[aInFlightFrameIndex].Points:=0;
 fWaterProbeSlots[aInFlightFrameIndex].Searches:=0;
 Mapped:=Slot.Buffer.Memory.MapMemory;
 try
  Slot.Buffer.Invalidate(Mapped,0,(Slot.Points+Slot.Searches)*SizeOf(TWaterProbeRow));
  fPlanet.fWaterProbeLock.Acquire;
  try
   if (Slot.Generation<>fPlanet.fWaterProbeGeneration) or (Slot.Serial<=fPlanet.fWaterProbeAccepted) then begin
    exit;
   end;
   fPlanet.fWaterProbeAccepted:=Slot.Serial;
   Row:=PWaterProbeRow(Mapped);
   if Slot.Points>0 then begin
    if length(fPlanet.fWaterProbeAnswerHeads)=0 then begin
     SetLength(fPlanet.fWaterProbeAnswerHeads,WaterProbeCapacity);
     SetLength(fPlanet.fWaterProbeAnswers,WaterProbeCapacity);
    end;
    FillChar(fPlanet.fWaterProbeAnswerHeads[0],WaterProbeCapacity*SizeOf(TpvInt32),#0);
    for Index:=0 to Slot.Points-1 do begin
     if ((Row^.Flags and WaterProbeReady)<>0) and (Row^.TopologyRevision=fPlanet.fWaterProbeMap.Number) then begin
      Bucket:=WaterProbeBucket(Row^.Texel);
      fPlanet.fWaterProbeAnswers[Index]:=Row^;
      fPlanet.fWaterProbeAnswers[Index].Next:=fPlanet.fWaterProbeAnswerHeads[Bucket];
      fPlanet.fWaterProbeAnswerHeads[Bucket]:=Index+1;
     end;
     inc(Row);
    end;
   end;
   if Slot.Searches>0 then begin
    fPlanet.fWaterProbeHabitatCount:=0;
    if length(fPlanet.fWaterProbeHabitats)=0 then begin
     SetLength(fPlanet.fWaterProbeHabitats,WaterProbeSearchCount);
    end;
    for Index:=0 to Slot.Searches-1 do begin
     if ((Row^.Flags and (WaterProbeReady or WaterProbeHabitat))=(WaterProbeReady or WaterProbeHabitat)) and
        (Row^.TopologyRevision=fPlanet.fWaterProbeMap.Number) and (Row^.Depth>0.0) then begin
      Duplicate:=false;
      for Search:=0 to fPlanet.fWaterProbeHabitatCount-1 do begin
       if fPlanet.fWaterProbeHabitats[Search].Texel=Row^.Texel then begin
        Duplicate:=true;
        break;
       end;
      end;
      if not Duplicate then begin
       fPlanet.fWaterProbeHabitats[fPlanet.fWaterProbeHabitatCount]:=Row^;
       inc(fPlanet.fWaterProbeHabitatCount);
      end;
     end;
     inc(Row);
    end;
   end;
  finally
   fPlanet.fWaterProbeLock.Release;
  end;
 finally
  Slot.Buffer.Memory.UnmapMemory;
 end;
end;

procedure TpvScene3DPlanet.TWaterSimulation.ExecuteWaterProbes(const aCommandBuffer:TpvVulkanCommandBuffer;
                                                               const aInFlightFrameIndex:TpvSizeInt;
                                                               const aState:TpvScene3DPlanetWaterGPU.TRevision);
var Slot:TWaterProbeSlot;
    Push:TWaterProbePush;
    Stream:TStream;
    Mapped:Pointer;
    Index,Keep,Count,Cursor:TpvInt32;
    Row:PWaterProbeRow;
begin
 if not assigned(aState) or not assigned(aState.Data) or (aState.Layout.Header[5]=0) then begin
  exit;
 end;
 fPlanet.fWaterProbeLock.Acquire;
 try
  if ((fPlanet.fWaterProbeCount=0) and not fPlanet.fWaterProbeSearch) or
     (aState.Number<>fPlanet.fWaterProbeMap.Number) or (aState.Data.DeviceAddress<>fPlanet.fWaterProbeAddress) then begin
   exit;
  end;
  Slot.Generation:=fPlanet.fWaterProbeGeneration;
 finally
  fPlanet.fWaterProbeLock.Release;
 end;
 if not assigned(fWaterProbePipeline) then begin
  try
   fWaterProbeLayout:=TpvVulkanPipelineLayout.Create(fVulkanDevice);
   fWaterProbeLayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TWaterProbePush));
   fWaterProbeLayout.Initialize;
   Stream:=pvScene3DShaderVirtualFileSystem.GetFile('planet_water_storeys_probes_comp.spv');
   try
    fWaterProbeModule:=TpvVulkanShaderModule.Create(fVulkanDevice,Stream);
   finally
    FreeAndNil(Stream);
   end;
   fWaterProbeStage:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,fWaterProbeModule,'main');
   fWaterProbePipeline:=TpvVulkanComputePipeline.Create(fVulkanDevice,pvApplication.VulkanPipelineCache,
                                                        TVkPipelineCreateFlags(0),fWaterProbeStage,fWaterProbeLayout,nil,0);
  except
   ReleaseWaterProbes;
   raise;
  end;
 end;
 Slot.Buffer:=fWaterProbeSlots[aInFlightFrameIndex].Buffer;
 if not assigned(Slot.Buffer) then begin
  Slot.Buffer:=TpvVulkanBuffer.Create(fVulkanDevice,(WaterProbeCapacity+WaterProbeSearchCount)*SizeOf(TWaterProbeRow),
                                      TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or
                                      TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR),
                                      fPlanet.fGlobalBufferSharingMode,fPlanet.fGlobalBufferQueueFamilyIndices,
                                      TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT),
                                      TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT) or
                                      TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT),
                                      0,0,0,0,0,0,[],0,pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.Probes');
  fWaterProbeSlots[aInFlightFrameIndex].Buffer:=Slot.Buffer;
 end;
 Mapped:=Slot.Buffer.Memory.MapMemory;
 try
  fPlanet.fWaterProbeLock.Acquire;
  try
   if Slot.Generation<>fPlanet.fWaterProbeGeneration then begin
    exit;
   end;
   inc(fPlanet.fWaterProbeSerial);
   Slot.Serial:=fPlanet.fWaterProbeSerial;
   Slot.Points:=fPlanet.fWaterProbeCount;
   Slot.Searches:=0;
   if Slot.Points>0 then begin
    Move(fPlanet.fWaterProbeRequests[0],Mapped^,Slot.Points*SizeOf(TWaterProbeRow));
    FillChar(fPlanet.fWaterProbeRequestHeads[0],WaterProbeCapacity*SizeOf(TpvInt32),#0);
    fPlanet.fWaterProbeCount:=0;
   end;
   if fPlanet.fWaterProbeSearch then begin
    // Refresh known wet cells as well as trying new ones. A dry answer
    // removes the old candidate immediately, even on a sleeping frame.
    Row:=PWaterProbeRow(Mapped);
    inc(Row,Slot.Points);
    Keep:=Min(fPlanet.fWaterProbeHabitatCount,WaterProbeSearchCount div 2);
    Count:=length(fPlanet.fWaterProbeMap.Texels);
    Cursor:=fPlanet.fWaterProbeHabitatCursor;
    Slot.Searches:=WaterProbeSearchCount;
    if Count>0 then begin
     Slot.Searches:=Min(Slot.Searches,Keep+Count);
    end;
    for Index:=0 to Slot.Searches-1 do begin
     FillChar(Row^,SizeOf(TWaterProbeRow),#0);
     Row^.Flags:=WaterProbeHabitat;
     if Index<Keep then begin
      Row^.Texel:=fPlanet.fWaterProbeHabitats[Index].Texel;
     end else if Count>0 then begin
      Row^.Texel:=fPlanet.fWaterProbeMap.Texels[Cursor];
      Cursor:=(Cursor+1) mod Count;
     end else begin
      Row^.Flags:=Row^.Flags or WaterProbeOrdinal;
      Row^.Texel:=Cursor;
      Cursor:=(Cursor+1) and $3fffffff;
     end;
     inc(Row);
    end;
    fPlanet.fWaterProbeHabitatCursor:=Cursor;
    fPlanet.fWaterProbeSearch:=false;
   end;
  finally
   fPlanet.fWaterProbeLock.Release;
  end;
  Slot.Buffer.Flush(Mapped,0,(Slot.Points+Slot.Searches)*SizeOf(TWaterProbeRow));
 finally
  Slot.Buffer.Memory.UnmapMemory;
 end;
 Push.State:=aState.Data.DeviceAddress;
 Push.Rows:=Slot.Buffer.DeviceAddress;
 Push.Resolution:=fPlanet.fWaterMapResolution;
 Push.FrameIndex:=fPushConstants.FrameIndex;
 Push.BottomRadius:=fPlanet.fBottomRadius;
 Push.CellSize:=fPushConstants.CellSize;
 Push.DeltaTime:=fTimeStep;
 Push.Count:=Slot.Points+Slot.Searches;
 Push.Topology:=aState.Number;
 TpvScene3DPlanetWaterGPU.Barrier(aCommandBuffer);
 aCommandBuffer.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fWaterProbePipeline.Handle);
 aCommandBuffer.CmdPushConstants(fWaterProbeLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(Push),@Push);
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommandBuffer,TpvWaterPass.Probes);
 aCommandBuffer.CmdDispatch((Push.Count+63) shr 6,1,1);
 TpvScene3DPlanetWaterGPU.Barrier(aCommandBuffer);
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommandBuffer);
 fWaterProbeSlots[aInFlightFrameIndex]:=Slot;
end;
