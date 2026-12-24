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
unit PasVulkan.Scene3D.Planet.WaterMetrics;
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
     Vulkan,
     PasMP,
     PasVulkan.Types,
     PasVulkan.Framework,
     PasVulkan.Scene3D.Planet.WaterState;

type TpvWaterPass=(None,Extract,Reserve,Grow,Pool,AllocateGroups,Topology,Remap,Search,Publish,Release,
                   Adopt,Edit,Mask,Import,Step,PreparePressure,BuildPressure,Pressure,FinishPressure,
                   Pumps,ExportDepth,Commit,SyncApply,SyncCapture,Probes,ViewCopy,GI,
                   //Camera,Interior,Falls,Surface,Cave,Sheets,IdleEdges,Sources,Activity);
                   //Camera,Interior,Falls,Surface,Cave,Sheets,IdleEdges,Sources,Activity,Setup,Lists);
                   Camera,Interior,Falls,Surface,Cave,Sheets,IdleEdges,Sources,Activity,Setup,Lists,Gate);

     // The owner retains the pool for exactly the lifetime of the existing
     // frame slot or topology revision. No timer owns the planet.
     TpvWaterTimestamps=class
      private
       const Capacity=256;
      private
       fDevice:TpvVulkanDevice;
       fPool:TVkQueryPool;
       fTick:TpvDouble;
       fMask:TpvUInt64;
       fPasses:array[0..Capacity-1] of TpvWaterPass;
       fCount,fSkipped:TpvInt32;
       fOpen:Boolean;
      public
       destructor Destroy; override;
     end;

     TpvScene3DPlanetWaterMetrics=class
      private
       type TStats=record
             Count:TpvUInt64;
             Sum,Peak:TpvDouble;
            end;
            TTimings=array[TpvWaterPass] of TStats;
      private
       fLock:TPasMPCriticalSection;
       fEnabled:TPasMPInt32;
       fTimes:TTimings;
       fMissed,fSampleMisses,fSamples:TpvUInt64;
       fSnapshot:TpvUTF8String;
       function GetEnabled:Boolean;
       procedure SetEnabled(const aValue:Boolean);
      public
       constructor Create; reintroduce;
       destructor Destroy; override;
       procedure Miss(const aCount:TpvUInt32);
       // Both calls require an already completed slot. In particular a
       // not-ready or abandoned command is never waited for here.
       procedure Prepare(var aSlot:TpvWaterTimestamps;const aCommand:TpvVulkanCommandBuffer);
       procedure Collect(const aSlot:TpvWaterTimestamps);
       procedure Snapshot(const aWords:TpvScene3DPlanetWaterWords);
       function Take:TpvUTF8String;
       property Enabled:Boolean read GetEnabled write SetEnabled;
     end;

// Adjacent passes share a call site, each making its own query pair. None
// closes the last interval before unrelated work in the command buffer.
procedure WaterMark(const aSlot:TpvWaterTimestamps;const aCommand:TpvVulkanCommandBuffer;
                    const aPass:TpvWaterPass=TpvWaterPass.None); inline;

implementation

destructor TpvWaterTimestamps.Destroy;
begin
 if fPool<>VK_NULL_HANDLE then begin
  fDevice.Commands.DestroyQueryPool(fDevice.Handle,fPool,fDevice.AllocationCallbacks);
 end;
 inherited Destroy;
end;

constructor TpvScene3DPlanetWaterMetrics.Create;
begin
 inherited Create;
 fLock:=TPasMPCriticalSection.Create;
end;

destructor TpvScene3DPlanetWaterMetrics.Destroy;
begin
 FreeAndNil(fLock);
 inherited Destroy;
end;

function TpvScene3DPlanetWaterMetrics.GetEnabled:Boolean;
begin
 result:=TPasMPInterlocked.Read(fEnabled)<>0;
end;

procedure TpvScene3DPlanetWaterMetrics.SetEnabled(const aValue:Boolean);
begin
 TPasMPInterlocked.Exchange(fEnabled,TPasMPInt32(Ord(aValue)));
end;

procedure TpvScene3DPlanetWaterMetrics.Miss(const aCount:TpvUInt32);
begin
 fLock.Acquire;
 try
  inc(fMissed,aCount);
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetWaterMetrics.Prepare(var aSlot:TpvWaterTimestamps;const aCommand:TpvVulkanCommandBuffer);
var Device:TpvVulkanDevice;
    Info:TVkQueryPoolCreateInfo;
    Bits:TpvUInt32;
begin
 if assigned(aSlot) then begin
  Collect(aSlot);
 end;
 if not Enabled then begin
  FreeAndNil(aSlot);
  exit;
 end;
 if not assigned(aCommand.CommandPool) then begin
  FreeAndNil(aSlot);
  Miss(1);
  exit;
 end;
 Device:=aCommand.Device;
 Bits:=Device.PhysicalDevice.QueueFamilyProperties[aCommand.CommandPool.QueueFamilyIndex].timestampValidBits;
 // A host reset also makes an unsubmitted recording unambiguously unavailable.
 if (Bits=0) or (Device.PhysicalDevice.HostQueryResetFeaturesEXT.hostQueryReset=VK_FALSE) or
    not assigned(Device.Commands.Commands.CreateQueryPool) or not assigned(Device.Commands.Commands.DestroyQueryPool) or
    not assigned(Device.Commands.Commands.GetQueryPoolResults) or
    not (assigned(Device.Commands.Commands.ResetQueryPool) or assigned(Device.Commands.Commands.ResetQueryPoolEXT)) then begin
  FreeAndNil(aSlot);
  Miss(1);
  exit;
 end;
 if not assigned(aSlot) then begin
  aSlot:=TpvWaterTimestamps.Create;
  aSlot.fDevice:=Device;
  Info:=TVkQueryPoolCreateInfo.Create(0,TVkQueryType(VK_QUERY_TYPE_TIMESTAMP),TpvWaterTimestamps.Capacity*2,0);
  if Device.Commands.CreateQueryPool(Device.Handle,@Info,Device.AllocationCallbacks,@aSlot.fPool)<>VK_SUCCESS then begin
   aSlot.fPool:=VK_NULL_HANDLE;
   FreeAndNil(aSlot);
   Miss(1);
   exit;
  end;
  aSlot.fTick:=Device.PhysicalDevice.Properties.limits.timestampPeriod*1e-6;
 end;
 aSlot.fMask:=High(TpvUInt64) shr (64-Bits);
 if assigned(Device.Commands.Commands.ResetQueryPool) then begin
  Device.Commands.ResetQueryPool(Device.Handle,aSlot.fPool,0,TpvWaterTimestamps.Capacity*2);
 end else begin
  Device.Commands.ResetQueryPoolEXT(Device.Handle,aSlot.fPool,0,TpvWaterTimestamps.Capacity*2);
 end;
end;

procedure WaterMark(const aSlot:TpvWaterTimestamps;const aCommand:TpvVulkanCommandBuffer;const aPass:TpvWaterPass);
const Stage=TVkPipelineStageFlagBits(VK_PIPELINE_STAGE_ALL_COMMANDS_BIT);
begin
 if assigned(aSlot) then begin
  if aSlot.fOpen then begin
   aCommand.CmdWriteTimestamp(Stage,aSlot.fPool,(aSlot.fCount*2)+1);
   inc(aSlot.fCount);
   aSlot.fOpen:=false;
  end;
  if aPass<>TpvWaterPass.None then begin
   if aSlot.fCount<length(aSlot.fPasses) then begin
    aCommand.CmdWriteTimestamp(Stage,aSlot.fPool,aSlot.fCount*2);
    aSlot.fPasses[aSlot.fCount]:=aPass;
    aSlot.fOpen:=true;
   end else begin
    inc(aSlot.fSkipped);
   end;
  end;
 end;
end;

procedure TpvScene3DPlanetWaterMetrics.Collect(const aSlot:TpvWaterTimestamps);
var Values:array[0..(2*TpvWaterTimestamps.Capacity)-1] of TpvUInt64;
    I,N:TpvInt32;
    Value:TpvDouble;
    Pass:TpvWaterPass;
    Device:TpvVulkanDevice;
begin
 if not assigned(aSlot) then begin
  exit;
 end;
 N:=aSlot.fCount;
 aSlot.fCount:=0;
 if aSlot.fOpen or (aSlot.fSkipped>0) then begin
  Miss(aSlot.fSkipped+Ord(aSlot.fOpen));
  aSlot.fOpen:=false;
  aSlot.fSkipped:=0;
 end;
 if N=0 then begin
  exit;
 end;
 Device:=aSlot.fDevice;
 if Device.Commands.GetQueryPoolResults(Device.Handle,aSlot.fPool,0,N*2,N*2*SizeOf(TpvUInt64),
                                         @Values[0],SizeOf(TpvUInt64),TVkQueryResultFlags(VK_QUERY_RESULT_64_BIT))<>VK_SUCCESS then begin
  Miss(N);
  exit;
 end;
 fLock.Acquire;
 try
  for I:=0 to N-1 do begin
   Value:=((Values[(I*2)+1]-Values[I*2]) and aSlot.fMask)*aSlot.fTick;
   Pass:=aSlot.fPasses[I];
   inc(fTimes[Pass].Count);
   fTimes[Pass].Sum:=fTimes[Pass].Sum+Value;
   if fTimes[Pass].Peak<Value then begin
    fTimes[Pass].Peak:=Value;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// The sampled working state is the same one just committed by the
// simulation. A pressure continuation is still private to the solver.
procedure TpvScene3DPlanetWaterMetrics.Snapshot(const aWords:TpvScene3DPlanetWaterWords);
type TGroup=record
      Managed,Wet,Awake:TpvUInt32;
      Words:TpvUInt64;
     end;
     TBins=array[0..64] of TpvUInt32;
var Row:array of TGroup;
    WetBins,AwakeBins:TBins;
    N,I,T,J,R,X,Y,GroupY,Groups,Wet,Awake:TpvUInt32;
    Split,MaxWords:TpvUInt64;
    IsWet:Boolean;
    Line:TpvUTF8String;

 procedure FlushRow;
 var Index:TpvInt32;
 begin
  for Index:=0 to length(Row)-1 do begin
   if Row[Index].Words<>0 then begin
    // Include the block header and all 64 pairs of column offsets.
    inc(Row[Index].Words,132);
    inc(Split,Ord(Row[Index].Words>8191));
    if MaxWords<Row[Index].Words then begin
     MaxWords:=Row[Index].Words;
    end;
   end;
   if Row[Index].Managed<>0 then begin
    inc(Groups);
    inc(WetBins[Row[Index].Wet]);
    inc(AwakeBins[Row[Index].Awake]);
    inc(Wet,Ord(Row[Index].Wet<>0));
    inc(Awake,Ord(Row[Index].Awake<>0));
   end;
   FillChar(Row[Index],SizeOf(TGroup),#0);
  end;
 end;

 function Bins(const aBins:TBins):TpvUTF8String;
 var Index:TpvInt32;
 begin
  result:='';
  for Index:=0 to high(aBins) do begin
   if aBins[Index]>0 then begin
    result:=result+' '+IntToStr(Index)+'='+IntToStr(aBins[Index]);
   end;
  end;
 end;

 procedure MissSample;
 begin
  fLock.Acquire;
  try
   inc(fSampleMisses);
  finally
   fLock.Release;
  end;
 end;

begin
 if (length(aWords)<=TpvScene3DPlanetWaterState.HeaderWords) or (aWords[48]<>4) or (aWords[0]<>0) then begin
  MissSample;
  exit;
 end;
 N:=aWords[1];
 if (N=0) or (N>46340) or (aWords[16]<TpvScene3DPlanetWaterState.HeaderWords) or
    ((aWords[16]+TpvUInt64(aWords[4])*TpvScene3DPlanetWaterState.Strides[0])>aWords[17]) or
    ((aWords[17]+TpvUInt64(aWords[5])*TpvScene3DPlanetWaterState.Strides[1])>TpvUInt64(length(aWords))) then begin
  MissSample;
  exit;
 end;
 SetLength(Row,(N+7) shr 3);
 FillChar(WetBins,SizeOf(WetBins),#0);
 FillChar(AwakeBins,SizeOf(AwakeBins),#0);
 GroupY:=0;
 Groups:=0;
 Wet:=0;
 Awake:=0;
 Split:=0;
 MaxWords:=0;
 T:=aWords[16];
 I:=0;
 while I<aWords[4] do begin
  if (aWords[T]>=(N*N)) or
     ((I>0) and (aWords[T]<=aWords[T-TpvScene3DPlanetWaterState.Strides[0]])) or
     ((TpvUInt64(aWords[T+1])+aWords[T+2])>aWords[5]) then begin
   MissSample;
   exit;
  end;
  X:=(aWords[T] mod N) shr 3;
  Y:=(aWords[T] div N) shr 3;
  if Y<>GroupY then begin
   FlushRow;
   GroupY:=Y;
  end;
  inc(Row[X].Words,2+(TpvUInt64(aWords[T+2])*2)+(TpvUInt64(aWords[T+10])*5));
  // Smooth cells only borrow a room during the solve.
  if (aWords[T+8] and 2)=0 then begin
   inc(Row[X].Managed);
   inc(Row[X].Awake,Ord((aWords[T+8] and 128)<>0));
   R:=aWords[17]+(aWords[T+1]*TpvScene3DPlanetWaterState.Strides[1]);
   J:=0;
   IsWet:=false;
   while J<aWords[T+2] do begin
    if (aWords[R+3] or aWords[R+4])<>0 then begin
     IsWet:=true;
     break;
    end;
    inc(R,TpvScene3DPlanetWaterState.Strides[1]);
    inc(J);
   end;
   inc(Row[X].Wet,Ord(IsWet));
  end;
  inc(T,TpvScene3DPlanetWaterState.Strides[0]);
  inc(I);
 end;
 FlushRow;
 Line:='topology='+IntToStr(TpvUInt64(aWords[2]) or (TpvUInt64(aWords[3]) shl 32))+
       ' groups8x8='+IntToStr(Groups)+' wet='+IntToStr(Wet)+' awake='+IntToStr(Awake)+
       ' splitGroups='+IntToStr(Split)+' maxGroupWords='+IntToStr(MaxWords)+
       ' wetCellsPerGroup'+Bins(WetBins)+' awakeCellsPerGroup'+Bins(AwakeBins);
 fLock.Acquire;
 try
  inc(fSamples);
  fSnapshot:=Line;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetWaterMetrics.Take:TpvUTF8String;
const Names:array[TpvWaterPass] of TpvUTF8String=(
       'none','extract','reserve','grow','pool','allocateGroups','topology','remap','search','publish','release',
       'adopt','edit','mask','import','step','preparePressure','buildPressure','pressure','finishPressure',
       'pumps','exportDepth','commit','syncApply','syncCapture','probes','viewCopy','gi',
       'camera','interior','falls','surface','cave','sheets','idleEdges','sources','activity','setup','lists','gate');
var Times:TTimings;
    Missed,SampleMisses,Samples:TpvUInt64;
    SnapshotText:TpvUTF8String;
    Pass:TpvWaterPass;
begin
 fLock.Acquire;
 try
  Times:=fTimes;
  FillChar(fTimes,SizeOf(fTimes),#0);
  Missed:=fMissed;
  fMissed:=0;
  SampleMisses:=fSampleMisses;
  fSampleMisses:=0;
  Samples:=fSamples;
  fSamples:=0;
  SnapshotText:=fSnapshot;
  fSnapshot:='';
 finally
  fLock.Release;
 end;
 result:='water GPU ms (count/mean/peak)';
 for Pass:=low(TpvWaterPass) to high(TpvWaterPass) do begin
  if Times[Pass].Count>0 then begin
   result:=result+' '+Names[Pass]+'='+IntToStr(Times[Pass].Count)+'/'+
           FloatToStrF(Times[Pass].Sum/Times[Pass].Count,ffFixed,12,6)+'/'+
           FloatToStrF(Times[Pass].Peak,ffFixed,12,6);
  end;
 end;
 result:=result+' skipped='+IntToStr(Missed)+' samples='+IntToStr(Samples)+' skippedSamples='+IntToStr(SampleMisses);
 if length(SnapshotText)>0 then begin
  result:=result+' latest '+SnapshotText;
 end;
end;

end.
