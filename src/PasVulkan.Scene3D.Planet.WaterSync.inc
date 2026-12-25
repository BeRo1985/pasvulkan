const WaterSyncStride=7;
      WaterSyncRowBytes=WaterSyncStride*SizeOf(TpvUInt32);
      WaterSyncBoundWords=5;
      WaterSyncPumpWords=9;

function WaterSyncBytes(const aCount,aBounds,aPumps:TpvUInt32):TVkDeviceSize;
begin
 result:=SizeOf(TpvScene3DPlanet.TWaterSyncHeader)+
         ((TVkDeviceSize(aCount)*WaterSyncStride)+(TVkDeviceSize(aBounds)*WaterSyncBoundWords)+
          (TVkDeviceSize(aPumps)*WaterSyncPumpWords))*SizeOf(TpvUInt32);
end;

procedure TpvScene3DPlanet.InvalidateWaterSyncCapture;
begin
 fWaterProbeLock.Acquire;
 try
  // Ignore even a completed transfer if it predates the queued edits.
  fWaterSyncAccepted:=fWaterSyncSerial;
  fWaterSyncReady:=false;
  fWaterSyncRequest:=false;
  fWaterSyncRecords:=nil;
  fWaterSyncBound:=nil;
  fWaterSyncPumps:=nil;
 finally
  fWaterProbeLock.Release;
 end;
end;

procedure TpvScene3DPlanet.InvalidateWaterSyncDrivers;
begin
 fWaterProbeLock.Acquire;
 try
  // A tank's saved outlet survives a change of slot owner. Do not label
  // an earlier capture with the new owner's identity or apply a stale map.
  fWaterSyncAccepted:=fWaterSyncSerial;
  fWaterSyncReady:=false;
  fWaterSyncRequest:=false;
  fWaterSyncRecords:=nil;
  fWaterSyncBound:=nil;
  fWaterSyncPumps:=nil;
  fWaterSyncReceipt:=0;
  fWaterSyncPendingReceipt:=0;
  fWaterSyncSubmittedReceipt:=0;
  inc(fWaterSyncReceiptGeneration);
  if fWaterSyncReplace then begin
   fWaterSyncPending:=nil;
   fWaterSyncPendingBound:=nil;
   fWaterSyncPendingPumps:=nil;
   fWaterSyncReplace:=false;
  end;
 finally
  fWaterProbeLock.Release;
 end;
end;

procedure TpvScene3DPlanet.RequestWaterSync;
var State:TpvScene3DPlanetWaterGPU.TRevision;
    Address:TVkDeviceAddress;
    Number:TpvUInt64;
begin
 Address:=0;
 Number:=0;
 // A closed last chamber can leave just trapped amounts or pump tanks.
 // The probe map only has an address while there are air intervals.
 fVolumeLock.Acquire;
 try
  if assigned(fWaterGraph) and fWaterGraph.Coupled then begin
   State:=fWaterGraph.Live;
   if assigned(State) and assigned(State.Data) then begin
    Number:=State.Number;
    if (State.Layout.Header[5]<>0) or (State.Layout.Header[7]<>0) or (State.Layout.Header[8]<>0) then begin
     Address:=State.Data.DeviceAddress;
    end;
   end;
  end;
 finally
  fVolumeLock.Release;
 end;
 fWaterProbeLock.Acquire;
 try
  if Number<>fWaterProbeMap.Number then begin
   exit;
  end;
  //fWaterSyncRequest:=fWaterProbeAddress<>0;
  fWaterSyncAddress:=Address;
  fWaterSyncRequest:=Address<>0;
  if not fWaterSyncRequest then begin
   // A final empty snapshot retires the previously advertised groups.
   // No renderer slot or GPU submission is needed in an empty world.
   fWaterSyncGeneration:=fWaterProbeGeneration;
   fWaterSyncAccepted:=fWaterSyncSerial;
   fWaterSyncTick:=0;
   fWaterSyncRecords:=nil;
   fWaterSyncBound:=nil;
   fWaterSyncPumps:=nil;
   fWaterSyncReady:=fWaterMapResolution>0;
  end;
 finally
  fWaterProbeLock.Release;
 end;
end;

function TpvScene3DPlanet.TakeWaterSync(out aTopology,aTick:TpvUInt64;out aResolution:TpvUInt32;
                                       out aRecords:TpvScene3DPlanetWaterWords):Boolean;
var Bound,Pumps:TpvScene3DPlanetWaterWords;
begin
 result:=TakeWaterSyncState(aTopology,aTick,aResolution,aRecords,Bound,Pumps);
end;

function TpvScene3DPlanet.TakeWaterSyncState(out aTopology,aTick:TpvUInt64;out aResolution:TpvUInt32;
                                            out aRooms,aBound,aPumps:TpvScene3DPlanetWaterWords):Boolean;
begin
 aTopology:=0;
 aTick:=0;
 aResolution:=0;
 aRooms:=nil;
 aBound:=nil;
 aPumps:=nil;
 fWaterProbeLock.Acquire;
 try
  //result:=fWaterSyncReady and (fWaterProbeAddress<>0) and (fWaterSyncGeneration=fWaterProbeGeneration);
  result:=fWaterSyncReady and (fWaterSyncGeneration=fWaterProbeGeneration);
  if result then begin
   aTopology:=fWaterProbeMap.Number;
   aTick:=fWaterSyncTick;
   aResolution:=fWaterMapResolution;
   aRooms:=fWaterSyncRecords;
   aBound:=fWaterSyncBound;
   aPumps:=fWaterSyncPumps;
  end;
  fWaterSyncRecords:=nil;
  fWaterSyncBound:=nil;
  fWaterSyncPumps:=nil;
  fWaterSyncReady:=false;
 finally
  fWaterProbeLock.Release;
 end;
end;

// A slot is local to one topology. The CPU checks the structure here. The
// solver queue checks every slot, interval and capacity before any write.
function TpvScene3DPlanet.QueueWaterSync(const aTopology:TpvUInt64;const aRecords:TpvScene3DPlanetWaterWords):Boolean;
begin
 //result:=QueueWaterSyncData(aTopology,aRecords,nil,nil,false);
 result:=QueueWaterSyncData(aTopology,aRecords,nil,nil,false,0);
end;

function TpvScene3DPlanet.TakeWaterSyncReceipt(out aReceipt:TpvUInt64):Boolean;
begin
 fWaterProbeLock.Acquire;
 try
  aReceipt:=fWaterSyncReceipt;
  fWaterSyncReceipt:=0;
  result:=aReceipt<>0;
 finally
  fWaterProbeLock.Release;
 end;
end;

//function TpvScene3DPlanet.QueueWaterSyncState(const aTopology:TpvUInt64;const aRooms,aBound,aPumps:TpvScene3DPlanetWaterWords):Boolean;
function TpvScene3DPlanet.QueueWaterSyncState(const aTopology:TpvUInt64;const aRooms,aBound,aPumps:TpvScene3DPlanetWaterWords;const aReceipt:TpvUInt64):Boolean;
begin
 //result:=QueueWaterSyncData(aTopology,aRooms,aBound,aPumps,true);
 result:=QueueWaterSyncData(aTopology,aRooms,aBound,aPumps,true,aReceipt);
end;

//function TpvScene3DPlanet.QueueWaterSyncData(const aTopology:TpvUInt64;const aRecords,aBound,aPumps:TpvScene3DPlanetWaterWords;const aReplace:Boolean):Boolean;
function TpvScene3DPlanet.QueueWaterSyncData(const aTopology:TpvUInt64;const aRecords,aBound,aPumps:TpvScene3DPlanetWaterWords;const aReplace:Boolean;const aReceipt:TpvUInt64):Boolean;
var Index,OldIndex,NewIndex,Count:TpvSizeInt;
    Combined:TpvScene3DPlanetWaterWords;
    Height,AreaLimit,Limit:TpvInt64;
    Amount,Total,Cells:TpvUInt64;
    Bounds,Pumps:TpvUInt32;
begin
 result:=false;
 //if (length(aRecords)=0) or ((length(aRecords) mod WaterSyncStride)<>0) then begin
 if ((length(aRecords)=0) and not aReplace) or ((length(aRecords) mod WaterSyncStride)<>0) or
    ((length(aBound) mod WaterSyncBoundWords)<>0) or
    ((length(aPumps)<>0) and (length(aPumps)<>(TWaterSimulation.TWaterDrivers.MaxPumps*WaterSyncPumpWords))) then begin
  exit;
 end;
 Cells:=TpvUInt64(fWaterMapResolution)*TpvUInt64(fWaterMapResolution);
 Total:=0;
 Bounds:=length(aBound) div WaterSyncBoundWords;
 Pumps:=length(aPumps) div WaterSyncPumpWords;
 Index:=0;
 while Index<length(aBound) do begin
  Amount:=TpvUInt64(aBound[Index+3]) or (TpvUInt64(aBound[Index+4]) shl 32);
  if (aBound[Index]>=Cells) or (TpvInt32(aBound[Index+1])>=TpvInt32(aBound[Index+2])) or
     (Amount=0) or (Amount>(TpvUInt64(High(TpvInt64))-Total)) then begin
   exit;
  end;
  inc(Total,Amount);
  inc(Index,WaterSyncBoundWords);
 end;
 Index:=0;
 while Index<length(aPumps) do begin
  Amount:=TpvUInt64(aPumps[Index+7]) or (TpvUInt64(aPumps[Index+8]) shl 32);
  if (aPumps[Index]<>0) or (aPumps[Index+1]>=Cells) or (aPumps[Index+3]>=Cells) or
     (aPumps[Index+6]>$7fffffff) or (Amount>(TpvUInt64(High(TpvInt64))-Total)) then begin
   exit;
  end;
  inc(Total,Amount);
  inc(Index,WaterSyncPumpWords);
 end;
 Index:=0;
 AreaLimit:=TpvScene3DPlanetWaterStoreys.SolveAreaLimit;
 while Index<length(aRecords) do begin
  if ((Index>0) and (aRecords[Index-WaterSyncStride]>=aRecords[Index])) or
     (aRecords[Index]>=High(TpvUInt32) div 10) or (aRecords[Index+6]>1) then begin
   exit;
  end;
  Height:=TpvInt64(TpvInt32(aRecords[Index+3]))-TpvInt64(TpvInt32(aRecords[Index+2]));
  if Height<=0 then begin
   exit;
  end;
  if aRecords[Index+3]=$7fffffff then begin
   if aRecords[Index+6]<>0 then begin
    exit;
   end;
   Height:=TpvScene3DPlanetWaterStoreys.OpenColumnLimit;
  end else begin
   inc(Height,TpvScene3DPlanetWaterStoreys.SlotLimit);
  end;
  Limit:=TpvScene3DPlanetWaterStoreys.AmountOfColumn(Height,AreaLimit);
  Amount:=TpvUInt64(aRecords[Index+4]) or (TpvUInt64(aRecords[Index+5]) shl 32);
  if (Amount>TpvUInt64(Limit)) or ((Amount=0) and (aRecords[Index+6]<>0)) or
     (Amount>(TpvUInt64(High(TpvInt64))-Total)) or (aRecords[Index+1]>=Cells) then begin
   exit;
  end;
  inc(Total,Amount);
  inc(Index,WaterSyncStride);
 end;
 if aReplace then begin
  if (aTopology=0) and (Bounds=0) and (Pumps=0) and (length(aRecords)=0) then begin
   fVolumeLock.Acquire;
   try
    if not assigned(fWaterGraph) or not assigned(fWaterGraph.Live) then begin
     if aReceipt<>0 then begin
      fWaterProbeLock.Acquire;
      try
       fWaterSyncReceipt:=aReceipt;
      finally
       fWaterProbeLock.Release;
      end;
     end;
     exit(true);
    end;
   finally
    fVolumeLock.Release;
   end;
  end;
  if not EnsureWaterSyncCapacity(aTopology,Bounds,Pumps) then begin
   exit;
  end;
 end;
 fWaterProbeLock.Acquire;
 try
  if ((fWaterProbeAddress=0) and (length(aRecords)>0)) or (fWaterProbeMap.Number<>aTopology) then begin
   exit;
  end;
  Index:=0;
  while Index<length(aRecords) do begin
   if TpvUInt64(aRecords[Index+1])>=(TpvUInt64(fWaterMapResolution)*TpvUInt64(fWaterMapResolution)) then begin
    exit;
   end;
   inc(Index,WaterSyncStride);
  end;
  if fWaterSyncPendingGeneration<>fWaterProbeGeneration then begin
   fWaterSyncPending:=nil;
   fWaterSyncPendingBound:=nil;
   fWaterSyncPendingPumps:=nil;
   fWaterSyncReplace:=false;
   fWaterSyncPendingReceipt:=0;
   fWaterSyncSubmittedReceipt:=0;
   inc(fWaterSyncReceiptGeneration);
   fWaterSyncPendingGeneration:=fWaterProbeGeneration;
  end;
  //if aReplace and fWaterSyncReplace then begin
  if aReplace and (fWaterSyncReplace or ((aReceipt<>0) and
     ((fWaterSyncSubmittedReceipt<>0) or (fWaterSyncReceipt<>0)))) then begin
   exit;
  end;
  // Multiple disjoint groups can arrive before a simulation frame. Keep
  // their sorted union, taking the most recent correction per slot.
  if length(fWaterSyncPending)=0 then begin
   fWaterSyncPending:=copy(aRecords,0,length(aRecords));
  end else begin
   SetLength(Combined,length(fWaterSyncPending)+length(aRecords));
   OldIndex:=0;
   NewIndex:=0;
   Count:=0;
   while (OldIndex<length(fWaterSyncPending)) or (NewIndex<length(aRecords)) do begin
    if (NewIndex>=length(aRecords)) or
       ((OldIndex<length(fWaterSyncPending)) and (fWaterSyncPending[OldIndex]<aRecords[NewIndex])) then begin
     Move(fWaterSyncPending[OldIndex],Combined[Count],WaterSyncRowBytes);
     inc(OldIndex,WaterSyncStride);
    end else begin
     if (OldIndex<length(fWaterSyncPending)) and (fWaterSyncPending[OldIndex]=aRecords[NewIndex]) then begin
      inc(OldIndex,WaterSyncStride);
     end;
     Move(aRecords[NewIndex],Combined[Count],WaterSyncRowBytes);
     inc(NewIndex,WaterSyncStride);
    end;
    inc(Count,WaterSyncStride);
   end;
   SetLength(Combined,Count);
   fWaterSyncPending:=Combined;
  end;
  if aReplace then begin
   fWaterSyncPendingBound:=copy(aBound,0,length(aBound));
   fWaterSyncPendingPumps:=copy(aPumps,0,length(aPumps));
   fWaterSyncPendingReceipt:=aReceipt;
   fWaterSyncReplace:=true;
  end;
  result:=true;
 finally
  fWaterProbeLock.Release;
 end;
end;

procedure TpvScene3DPlanet.TWaterSimulation.ReleaseWaterSync;
var Index:TpvSizeInt;
begin
 for Index:=0 to MaxInFlightFrames-1 do begin
  FreeAndNil(fWaterSyncSlots[Index].Upload);
  FreeAndNil(fWaterSyncSlots[Index].Download);
  fWaterSyncSlots[Index].Pending:=nil;
  fWaterSyncSlots[Index].PendingBound:=nil;
  fWaterSyncSlots[Index].PendingPumps:=nil;
  fWaterSyncSlots[Index].Replace:=false;
  fWaterSyncSlots[Index].Receipt:=0;
 end;
 FreeAndNil(fWaterSyncPipeline);
 FreeAndNil(fWaterSyncLayout);
end;

// Called after this in-flight slot's fence, using only host-visible buffers.
// The network consumer never waits for a submission.
procedure TpvScene3DPlanet.TWaterSimulation.PrepareWaterSync(const aInFlightFrameIndex:TpvSizeInt);
var Slot:TWaterSyncSlot;
    Header:PWaterSyncHeader;
    Mapped:Pointer;
    Row:PpvUInt32;
    Words,Bound,Pumps:TpvScene3DPlanetWaterWords;
    Index,Count:TpvSizeInt;
    Topology,Tick:TpvUInt64;
    Failed:Boolean;
begin
 Slot:=fWaterSyncSlots[aInFlightFrameIndex];
 if (length(Slot.Pending)>0) or Slot.Replace then begin
  fWaterSyncSlots[aInFlightFrameIndex].Pending:=nil;
  fWaterSyncSlots[aInFlightFrameIndex].PendingBound:=nil;
  fWaterSyncSlots[aInFlightFrameIndex].PendingPumps:=nil;
  fWaterSyncSlots[aInFlightFrameIndex].Replace:=false;
  fWaterSyncSlots[aInFlightFrameIndex].Receipt:=0;
  Mapped:=Slot.Upload.Memory.MapMemory;
  try
   Slot.Upload.Invalidate(Mapped,0,SizeOf(TWaterSyncHeader));
   Failed:=PWaterSyncHeader(Mapped)^.Status<>0;
  finally
   Slot.Upload.Memory.UnmapMemory;
  end;
  // The slot fence has signaled. Only successful, still-current uploads
  // may release a remote owner, regardless of any newer download request.
  if Slot.Replace and (Slot.Receipt<>0) then begin
   fPlanet.fWaterProbeLock.Acquire;
   try
    if (Slot.ReceiptGeneration=fPlanet.fWaterSyncReceiptGeneration) and
       (Slot.Receipt=fPlanet.fWaterSyncSubmittedReceipt) then begin
     fPlanet.fWaterSyncSubmittedReceipt:=0;
     if not Failed and (Slot.Generation=fPlanet.fWaterProbeGeneration) then begin
      fPlanet.fWaterSyncReceipt:=Slot.Receipt;
     end;
    end;
   finally
    fPlanet.fWaterProbeLock.Release;
   end;
  end;
  if Failed then begin
   fPlanet.RequestWaterSync;
  end;
 end;
 if Slot.Serial=0 then begin
  exit;
 end;
 fWaterSyncSlots[aInFlightFrameIndex].Serial:=0;
 Mapped:=Slot.Download.Memory.MapMemory;
 try
  Slot.Download.Invalidate(Mapped,0,WaterSyncBytes(Slot.Count,Slot.Bounds,Slot.Pumps));
  Header:=PWaterSyncHeader(Mapped);
  if (Header^.Status<>0) or (Header^.Count<>Slot.Count) or (Header^.Resolution<>TpvUInt32(fPlanet.fWaterMapResolution)) or
     (Header^.Bounds>Slot.Bounds) or (Header^.Pumps>Slot.Pumps) then begin
   exit;
  end;
  Topology:=TpvUInt64(Header^.TopologyLo) or (TpvUInt64(Header^.TopologyHi) shl 32);
  Tick:=TpvUInt64(Header^.TickLo) or (TpvUInt64(Header^.TickHi) shl 32);
  SetLength(Words,TpvSizeInt(Slot.Count)*WaterSyncStride);
  Row:=PpvUInt32(TpvPtrUInt(Mapped)+SizeOf(TWaterSyncHeader));
  Count:=0;
  for Index:=0 to TpvSizeInt(Slot.Count)-1 do begin
   if Row^<>High(TpvUInt32) then begin
    Move(Row^,Words[Count],WaterSyncRowBytes);
    inc(Count,WaterSyncStride);
   end;
   inc(Row,WaterSyncStride);
  end;
  SetLength(Words,Count);
  SetLength(Bound,TpvSizeInt(Header^.Bounds)*WaterSyncBoundWords);
  if length(Bound)>0 then begin
   Move(Row^,Bound[0],length(Bound)*SizeOf(TpvUInt32));
   inc(Row,length(Bound));
  end;
  SetLength(Pumps,TpvSizeInt(Header^.Pumps)*WaterSyncPumpWords);
  if length(Pumps)>0 then begin
   Move(Row^,Pumps[0],length(Pumps)*SizeOf(TpvUInt32));
  end;
 finally
  Slot.Download.Memory.UnmapMemory;
 end;
 fPlanet.fWaterProbeLock.Acquire;
 try
  if (Slot.Generation=fPlanet.fWaterProbeGeneration) and (Topology=fPlanet.fWaterProbeMap.Number) and
     (Slot.Serial>fPlanet.fWaterSyncAccepted) then begin
   fPlanet.fWaterSyncAccepted:=Slot.Serial;
   fPlanet.fWaterSyncGeneration:=Slot.Generation;
   fPlanet.fWaterSyncRecords:=Words;
   fPlanet.fWaterSyncBound:=Bound;
   fPlanet.fWaterSyncPumps:=Pumps;
   fPlanet.fWaterSyncTick:=Tick;
   fPlanet.fWaterSyncReady:=true;
  end;
 finally
  fPlanet.fWaterProbeLock.Release;
 end;
end;

function TpvScene3DPlanet.TWaterSimulation.StartWaterSync(const aInFlightFrameIndex:TpvSizeInt;
                                                         const aState:TpvScene3DPlanetWaterGPU.TRevision):Boolean;
begin
 result:=false;
 if not assigned(aState) or not assigned(aState.Data) or not assigned(aState.Working) or
    (aInFlightFrameIndex<0) or (aInFlightFrameIndex>=MaxInFlightFrames) then begin
  exit;
 end;
 fPlanet.fVolumeLock.Acquire;
 fPlanet.fWaterProbeLock.Acquire;
 try
  if (length(fPlanet.fWaterSyncPending)=0) and not fPlanet.fWaterSyncReplace then begin
   exit;
  end;
  if fPlanet.fWaterSyncPendingGeneration<>fPlanet.fWaterProbeGeneration then begin
   fPlanet.fWaterSyncPending:=nil;
   fPlanet.fWaterSyncPendingBound:=nil;
   fPlanet.fWaterSyncPendingPumps:=nil;
   fPlanet.fWaterSyncPendingReceipt:=0;
   fPlanet.fWaterSyncReplace:=false;
   exit;
  end;
  if (aState.Number<>fPlanet.fWaterProbeMap.Number) or
     ((length(fPlanet.fWaterSyncPending)>0) and (aState.Data.DeviceAddress<>fPlanet.fWaterProbeAddress)) then begin
   exit;
  end;
  fWaterSyncSlots[aInFlightFrameIndex].Pending:=fPlanet.fWaterSyncPending;
  fWaterSyncSlots[aInFlightFrameIndex].Generation:=fPlanet.fWaterProbeGeneration;
  fWaterSyncSlots[aInFlightFrameIndex].PendingBound:=fPlanet.fWaterSyncPendingBound;
  fWaterSyncSlots[aInFlightFrameIndex].PendingPumps:=fPlanet.fWaterSyncPendingPumps;
  fWaterSyncSlots[aInFlightFrameIndex].Replace:=fPlanet.fWaterSyncReplace;
  fWaterSyncSlots[aInFlightFrameIndex].Receipt:=fPlanet.fWaterSyncPendingReceipt;
  fWaterSyncSlots[aInFlightFrameIndex].ReceiptGeneration:=fPlanet.fWaterSyncReceiptGeneration;
  if fPlanet.fWaterSyncPendingReceipt<>0 then begin
   fPlanet.fWaterSyncSubmittedReceipt:=fPlanet.fWaterSyncPendingReceipt;
   fPlanet.fWaterSyncPendingReceipt:=0;
  end;
  if fPlanet.fWaterSyncReplace then begin
   // Keep capacity conservative until the next publication. The committed
   // GPU counts may be zero, even when either list was previously nonempty.
   aState.Layout.Header[7]:=Max(aState.Layout.Header[7],TpvUInt32(length(fPlanet.fWaterSyncPendingBound) div WaterSyncBoundWords));
   aState.Layout.Header[8]:=Max(aState.Layout.Header[8],TpvUInt32(length(fPlanet.fWaterSyncPendingPumps) div WaterSyncPumpWords));
   aState.BoundLimit:=Max(aState.BoundLimit,aState.Layout.Header[7]);
   aState.Dry:=false;
  end;
  fPlanet.fWaterSyncPending:=nil;
  fPlanet.fWaterSyncPendingBound:=nil;
  fPlanet.fWaterSyncPendingPumps:=nil;
  fPlanet.fWaterSyncReplace:=false;
  // Suppress captures from before this correction, including late arrivals.
  fPlanet.fWaterSyncAccepted:=fPlanet.fWaterSyncSerial;
  fPlanet.fWaterSyncRecords:=nil;
  fPlanet.fWaterSyncBound:=nil;
  fPlanet.fWaterSyncPumps:=nil;
  fPlanet.fWaterSyncReady:=false;
  result:=true;
 finally
  fPlanet.fWaterProbeLock.Release;
  fPlanet.fVolumeLock.Release;
 end;
end;

procedure TpvScene3DPlanet.TWaterSimulation.EnsureWaterSync(var aBuffer:TpvVulkanBuffer;const aCount,aBounds,aPumps:TpvUInt32);
var Stream:TStream;
    Module:TpvVulkanShaderModule;
    Stage:TpvVulkanPipelineShaderStage;
    Bytes:TVkDeviceSize;
begin
 if not assigned(fWaterSyncPipeline) then begin
  try
   fWaterSyncLayout:=TpvVulkanPipelineLayout.Create(fVulkanDevice);
   fWaterSyncLayout.AddPushConstantRange(TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(TWaterSyncPush));
   fWaterSyncLayout.AddDescriptorSetLayout(fWaterDescriptorSetLayout);
   fWaterSyncLayout.Initialize;
   Stream:=pvScene3DShaderVirtualFileSystem.GetFile('planet_water_storeys_sync_comp.spv');
   try
    Module:=TpvVulkanShaderModule.Create(fVulkanDevice,Stream);
    try
     Stage:=TpvVulkanPipelineShaderStage.Create(VK_SHADER_STAGE_COMPUTE_BIT,Module,'main');
     try
      fWaterSyncPipeline:=TpvVulkanComputePipeline.Create(fVulkanDevice,pvApplication.VulkanPipelineCache,
                                                         TVkPipelineCreateFlags(0),Stage,fWaterSyncLayout,nil,0);
     finally
      FreeAndNil(Stage);
     end;
    finally
     FreeAndNil(Module);
    end;
   finally
    FreeAndNil(Stream);
   end;
  except
   FreeAndNil(fWaterSyncLayout);
   raise;
  end;
 end;
 Bytes:=WaterSyncBytes(aCount,aBounds,aPumps);
 if (Bytes>(TVkDeviceSize(High(TpvSizeInt)))) or ((Bytes shr 2)>High(TpvUInt32)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water synchronization data exceeds the address space');
 end;
 if not assigned(aBuffer) or (aBuffer.Size<Bytes) then begin
  FreeAndNil(aBuffer);
  aBuffer:=TpvVulkanBuffer.Create(fVulkanDevice,Bytes,
                                  TVkBufferUsageFlags(VK_BUFFER_USAGE_STORAGE_BUFFER_BIT) or
                                  TVkBufferUsageFlags(VK_BUFFER_USAGE_SHADER_DEVICE_ADDRESS_BIT_KHR),
                                  fPlanet.fGlobalBufferSharingMode,fPlanet.fGlobalBufferQueueFamilyIndices,
                                  TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT),
                                  TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_COHERENT_BIT) or
                                  TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_CACHED_BIT),
                                  0,0,0,0,0,0,[],0,pvAllocationGroupIDScene3DPlanetStatic,'Planet.Water.Sync');
 end;
end;

procedure TpvScene3DPlanet.TWaterSimulation.DispatchWaterSync(const aCommand:TpvVulkanCommandBuffer;
                                                            const aState:TpvScene3DPlanetWaterGPU.TRevision;
                                                            const aBuffer:TpvVulkanBuffer;
                                                            const aPhase,aCount,aItems,aBounds,aPumps:TpvUInt32;
                                                            const aReplace:Boolean);
var Push:TWaterSyncPush;
    X,Y:TpvUInt32;
begin
 Push.State:=aState.Data.DeviceAddress;
 Push.Working:=aState.Working.DeviceAddress;
 Push.Rows:=aBuffer.DeviceAddress;
 Push.Topology:=aState.Number;
 Push.Resolution:=fPlanet.fWaterMapResolution;
 Push.Count:=aCount;
 Push.Phase:=aPhase;
 Push.Words:=aState.Data.Size shr 2;
 Push.Bounds:=aBounds;
 Push.Pumps:=aPumps;
 Push.Replace:=Ord(aReplace);
 X:=((Max(aItems,TpvUInt32(1))-1) shr 6)+1;
 Y:=((X-1) div 65535)+1;
 X:=(X+Y-1) div Y;
 TpvScene3DPlanetWaterGPU.Barrier(aCommand);
 aCommand.CmdBindDescriptorSets(VK_PIPELINE_BIND_POINT_COMPUTE,fWaterSyncLayout.Handle,0,1,@fWaterDescriptorSets[0].Handle,0,nil);
 aCommand.CmdPushConstants(fWaterSyncLayout.Handle,TVkShaderStageFlags(VK_SHADER_STAGE_COMPUTE_BIT),0,SizeOf(Push),@Push);
 aCommand.CmdBindPipeline(VK_PIPELINE_BIND_POINT_COMPUTE,fWaterSyncPipeline.Handle);
 aCommand.CmdDispatch(X,Y,1);
 TpvScene3DPlanetWaterGPU.Barrier(aCommand);
end;

procedure TpvScene3DPlanet.TWaterSimulation.ApplyWaterSync(const aCommand:TpvVulkanCommandBuffer;
                                                         const aInFlightFrameIndex:TpvSizeInt;
                                                         const aState:TpvScene3DPlanetWaterGPU.TRevision);
var Rows,Bound,Pumps:TpvScene3DPlanetWaterWords;
    Count,Bounds,PumpCount,Items:TpvUInt32;
    Replace:Boolean;
    Row:PpvUInt32;
    Mapped:Pointer;
    Buffer:TpvVulkanBuffer;
begin
 Rows:=fWaterSyncSlots[aInFlightFrameIndex].Pending;
 Bound:=fWaterSyncSlots[aInFlightFrameIndex].PendingBound;
 Pumps:=fWaterSyncSlots[aInFlightFrameIndex].PendingPumps;
 Replace:=fWaterSyncSlots[aInFlightFrameIndex].Replace;
 Count:=length(Rows) div WaterSyncStride;
 Bounds:=length(Bound) div WaterSyncBoundWords;
 PumpCount:=length(Pumps) div WaterSyncPumpWords;
 EnsureWaterSync(fWaterSyncSlots[aInFlightFrameIndex].Upload,Count,Bounds,PumpCount);
 Buffer:=fWaterSyncSlots[aInFlightFrameIndex].Upload;
 Mapped:=Buffer.Memory.MapMemory;
 try
  FillChar(Mapped^,SizeOf(TWaterSyncHeader),#0);
  Row:=PpvUInt32(TpvPtrUInt(Mapped)+SizeOf(TWaterSyncHeader));
  if length(Rows)>0 then begin
   Move(Rows[0],Row^,length(Rows)*SizeOf(TpvUInt32));
   inc(Row,length(Rows));
  end;
  if length(Bound)>0 then begin
   Move(Bound[0],Row^,length(Bound)*SizeOf(TpvUInt32));
   inc(Row,length(Bound));
  end;
  if length(Pumps)>0 then begin
   Move(Pumps[0],Row^,length(Pumps)*SizeOf(TpvUInt32));
  end;
  Buffer.Flush(Mapped,0,WaterSyncBytes(Count,Bounds,PumpCount));
 finally
  Buffer.Memory.UnmapMemory;
 end;
 Items:=Max(Count,Max(Bounds,PumpCount));
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommand,TpvWaterPass.SyncApply);
 DispatchWaterSync(aCommand,aState,Buffer,1,Count,Items,Bounds,PumpCount,Replace);
 DispatchWaterSync(aCommand,aState,Buffer,2,Count,Max(Items,aState.Layout.Header[6]),Bounds,PumpCount,Replace);
 DispatchWaterSync(aCommand,aState,Buffer,3,Count,64,Bounds,PumpCount,Replace);
 DispatchWaterSync(aCommand,aState,Buffer,4,Count,aState.Data.Size shr 2,Bounds,PumpCount,Replace);
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommand);
end;

procedure TpvScene3DPlanet.TWaterSimulation.CaptureWaterSync(const aCommand:TpvVulkanCommandBuffer;
                                                           const aInFlightFrameIndex:TpvSizeInt;
                                                           const aState:TpvScene3DPlanetWaterGPU.TRevision);
var Count,Bounds,Pumps:TpvUInt32;
begin
 if not assigned(aState) or not assigned(aState.Data) or not assigned(aState.Working) then begin
  exit;
 end;
 fPlanet.fWaterProbeLock.Acquire;
 try
  if not fPlanet.fWaterSyncRequest or (aState.Number<>fPlanet.fWaterProbeMap.Number) or
     (aState.Data.DeviceAddress<>fPlanet.fWaterSyncAddress) then begin
   exit;
  end;
  fPlanet.fWaterSyncRequest:=false;
  inc(fPlanet.fWaterSyncSerial);
  fWaterSyncSlots[aInFlightFrameIndex].Serial:=fPlanet.fWaterSyncSerial;
  fWaterSyncSlots[aInFlightFrameIndex].Generation:=fPlanet.fWaterProbeGeneration;
 finally
  fPlanet.fWaterProbeLock.Release;
 end;
 Count:=aState.Layout.Header[5];
 Bounds:=aState.BoundLimit;
 Pumps:=aState.Layout.Header[14];
 EnsureWaterSync(fWaterSyncSlots[aInFlightFrameIndex].Download,Count,Bounds,Pumps);
 fWaterSyncSlots[aInFlightFrameIndex].Count:=Count;
 fWaterSyncSlots[aInFlightFrameIndex].Bounds:=Bounds;
 fWaterSyncSlots[aInFlightFrameIndex].Pumps:=Pumps;
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommand,TpvWaterPass.SyncCapture);
 DispatchWaterSync(aCommand,aState,fWaterSyncSlots[aInFlightFrameIndex].Download,0,Count,Max(Count,Max(Bounds,Pumps)),Bounds,Pumps,false);
 WaterMark(fStoreysTimers[aInFlightFrameIndex],aCommand);
end;
