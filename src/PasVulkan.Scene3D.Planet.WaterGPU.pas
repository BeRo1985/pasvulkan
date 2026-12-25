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
     PasVulkan.Scene3D.Planet.WaterMetrics,
     PasVulkan.Scene3D.Planet.WaterState;

type // A provisional set of intervals and its own working set. Queue submissions keep
     // their predecessors alive until the timeline has passed the last reader.
     TpvScene3DPlanetWaterGPU=class
      public
       type TState=TpvScene3DPlanetWaterState;
            TWords=TpvScene3DPlanetWaterWords;
            TWater=TpvScene3DPlanetWaterStoreys;
            //TShader=(Topology,Pool,Search,Transfer,Step,PreparePressure,BuildPressure,Pressure,FinishPressure,Commit);
            TShader=(Topology,Pool,Search,Transfer,Step,PreparePressure,BuildPressure,Pressure,FinishPressure,Commit,Wide);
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
              Working:TpvVulkanBuffer;
              Command:TpvVulkanCommandBuffer;
              Blocks,BlockUpper,ChangedBlocks:TCounts;
{             BoundLimit,TransferredStoreys:TpvUInt32;
              NeedsState:Boolean;
              PendingLimits:TState.TLimits;
              PendingMirror:TWords;
              Groups,DirectoryWords:TpvUInt32;
              Number,Publication,LastReader:TpvUInt64;
              Prepared,Applying,Dry,Retried:Boolean;
              // Last revision covered by a mesh publication observed by Advance.
              PublicationEnd,TransferChecked:Boolean;}
              BoundLimit:TpvUInt32;
              SurfaceCapacity:TpvUInt32;
              Groups,DirectoryWords:TpvUInt32;
              Number,Publication,LastReader:TpvUInt64;
              Prepared,Applying,Dry,Retried:Boolean;
              Adopt:Boolean;
              Geometry:TpvVulkanBuffer;
              ImportedFloors:TpvVulkanBuffer;
              Timestamps:TpvWaterTimestamps;
              // Solve rows of the pressure workspace behind the step workspace, zero until the first
              // step. Outgrown workspaces stay with the revision, since frames in flight may still
              // read them, and go with it.
              PressureRows:TpvUInt32;
              PressureScratch:Boolean;
              // The largest rows and arcs the last recorded ticks asked for, see WS_PRESSURE_REPORT
              PressureReport:TpvVulkanBuffer;
              RetiredScratches:array of TpvVulkanBuffer;
              // The tick in progress is dropped and repeated from the committed state, since the
              // pressure workspace has been replaced.
              Restart:Boolean;
              // The directory comes from the topology on the device, sorted by texel. The sources of
              // a step then look a texel up without the linear search for an unsorted directory.
              Sorted:Boolean;
              // The marks of the order of the lips and of the basins in the step workspace have been
              // cleared for its current buffer and since the last adoption, see WS_LIP_ORDER and
              // WS_BASINS. The setup builds them once after that.
              LipOrder:Boolean;
              // The bound amounts and the rooms of this revision are the counts of its checked
              // transfer (or of its import or its load), not only the capacities reserved for them.
              // BoundLimit stays an upper bound of the bound amounts afterwards, since a step only
              // releases them and a synchronization raises it, see ApplyWaterSync.
              TransferChecked:Boolean;
              // Last revision covered by a mesh publication actually observed by Advance.
              PublicationEnd:Boolean;
              // The state is planned with the limits of the captured geometry but not reserved
              // yet. Its bound amounts are reserved once the transfer of the predecessor has been
              // checked, from its counts, see TryStartGeometry. The geometry of the host for it.
              NeedsState:Boolean;
              PendingLimits:TState.TLimits;
              PendingMirror:TWords;
              // The most bound amounts this revision can hold, also before its state is reserved,
              // for the capacity check of its successors, see CheckStateCapacity
              BoundUpper:TpvUInt64;
              // The ticks of this revision pass the gate of RecordRestGate, so that the commit and the
              // passes over the columns read their indirect commands from the step workspace. An event
              // of the host before the next tick, which leaves no rest to that tick.
              Gated:Boolean;
              RestWake:Boolean;
              Next:TRevision;
              destructor Destroy; override;
              procedure ReleaseInputs;
              procedure PlanState(const aLimits:TState.TLimits);
            end;
            // A fixed topology used for consecutive full-state comparisons.
            TStepCheck=class
             private
              fSource:TWater;
              fCurrent:TRevision;
              fHost:TpvVulkanBuffer;
              fStart:TpvVulkanBuffer;
              fRepeat:TpvVulkanCommandBuffer;
             public
              destructor Destroy; override;
            end;
      private
       fDevice:TpvVulkanDevice;
       fQueue:TpvVulkanQueue;
       fSharing:TVkSharingMode;
       fFamilies:TpvVulkanQueueFamilyIndices;
       fNative:Boolean;
       fParameters:TWater.TParameters;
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
       // A wet intermediate needs the surface before the next transfer, but neither its
       // topology nor its writes to the surface may be published on their own.
       fAdopting:TRevision;
       fAdoptionMap:TpvVulkanBuffer;
       fStaged,fStageRecorded:Boolean;
       fCoupled,fRecording:Boolean;
       fMetricMap:TpvVulkanBuffer;
       fMetricPending:Boolean;
       fCaptureGeometry:Boolean;
       fMetrics:TpvScene3DPlanetWaterMetrics;
       fFailures:TpvUInt32;
       fInitialPressureRows:TpvUInt32;
       fExactPressureGrowth:Boolean;
       fPressureRestarts:TpvUInt32;
       fInitialFalls:TpvUInt32;
       fGuardTest:Boolean;
       fCapacityLimit:TpvUInt64;
       {$ifdef DEBUG}
       fRejectTestSubmit:Boolean;
       {$endif}
       //procedure PrepareMirror(const aRevision:TRevision;const aWords:TWords);
       procedure PrepareMirror(const aPrevious,aRevision:TRevision;const aWords:TWords);
       function AllocationLimit:TpvUInt64;
       function WetTransfer(const aPrevious:TRevision):Boolean;
       procedure CheckStateCapacity(const aPrevious,aRevision:TRevision);
       procedure CountBlocks(const aRevision:TRevision);
       function TryStartGeometry(const aPrevious,aRevision:TRevision;const aMirror:TWords):Boolean;
       //procedure ReleaseRetired;
       procedure ReleaseRetired(const aCheckGuard:Boolean=false);
       procedure SubmitGeometry(const aPrevious,aRevision:TRevision);
       function SubmitRecorded(const aCommand:TpvVulkanCommandBuffer):TpvUInt64;
       function Buffer(const aWords:TpvUInt64;const aName:TpvUTF8String;const aHost:Boolean=false;
                       const aIndirect:Boolean=false):TpvVulkanBuffer;
       function Upload(const aWords:TWords;const aName:TpvUTF8String):TpvVulkanBuffer;
       function UploadState(const aWords:TWords;const aName:TpvUTF8String):TpvVulkanBuffer;
       procedure Bind(const aCommand:TpvVulkanCommandBuffer;const aShader:TShader;const aPush:TPush);
       procedure Dispatch(const aCommand:TpvVulkanCommandBuffer;const aShader:TShader;var aPush:TPush;
                          const aPhase,aCount:TpvUInt32;const aIndirect:TpvVulkanBuffer=nil); reintroduce;
       procedure CheckPoolCapacity(const aBlocks:TCounts);
       function PrepareStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;const aStart:Boolean):TPush;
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
       procedure SetImportedFloors(const aRevision:TRevision;const aKeys,aMarks,aGround:TWords);
       function Allocate(const aPrevious:TRevision;const aTexels,aMarks:TWords;const aLimits:TState.TLimits;
                         const aUnitsPerBound,aTiles:TpvUInt32;const aExplicit:Boolean):TRevision;
       procedure RecordPrepare(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision;
                               const aBlocks:TCounts;const aInjectFailure:Boolean=false);
//       procedure RecordApply(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision);
       procedure RecordApply(const aCommand:TpvVulkanCommandBuffer;const aPrevious,aRevision:TRevision;const aFirstSeed:TpvUInt32=0);
       procedure RecordRelease(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
       procedure RecordStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
       //procedure RecordStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
       //                     const aStart:Boolean;const aChunks:TpvUInt32);
       procedure RecordStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                            const aStart:Boolean;const aChunks:TpvUInt32;const aTimer:TpvWaterTimestamps=nil);
       procedure RecordRestGate(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                const aWake:Boolean;const aCoupleX,aCoupleY:TpvUInt32);
       //procedure BeginFrame(const aPublished:TpvUInt64);
       procedure BeginFrame(const aPublished:TpvUInt64;const aRestoring:Boolean=false);
       //function BeginSimulation(out aWaiting:Boolean):TRevision;
       function BeginSimulation(out aWaiting:Boolean;const aSync:Boolean=false):TRevision;
       function BeginStaging(const aCommand:TpvVulkanCommandBuffer):TRevision;
       property AdoptionMap:TpvVulkanBuffer read fAdoptionMap;
       property Staged:Boolean read fStaged;
       //procedure GrowLive(const aBound,aPumps:TpvUInt32);
       procedure GrowLive(const aBound,aPumps:TpvUInt32;const aFalls:TpvUInt32=0);
       function FallLimit(const aPrior:TRevision;const aEdges:TpvUInt32):TpvUInt32;
       procedure RetireDry;
       procedure RecordAdoption(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
       procedure RecordCommit(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
       //procedure RecordStepStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;var aHost:TpvVulkanBuffer);
       procedure RecordStepStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;var aHost:TpvVulkanBuffer;
                                  const aSample:Boolean=false);
       //procedure RecordView(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;var aView:TpvVulkanBuffer);
       procedure RecordView(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;var aView,aArgs:TpvVulkanBuffer;
                            const aForce:Boolean);
       procedure RecordGate(const aCommand:TpvVulkanCommandBuffer;const aSource,aStored:TVkDeviceAddress;
                            const aStoredIndex:TpvUInt32;const aArgs:TpvVulkanBuffer;
                            const aTriples,aTemplate:TpvUInt32;const aForce:Boolean);
       procedure RestoreLive(const aWords:TWords);
       class function PressureRowLimit(const aRevision:TRevision):TpvUInt32; static;
       procedure InitializePressure(const aRevision:TRevision);
       function GrowPressure(const aRevision:TRevision;const aRows,aArcs:TpvUInt32;const aFault:Boolean):Boolean;
       property Coupled:Boolean read fCoupled write fCoupled;
       // Solve rows a revision starts with in the simulation of the game and in the step
       // comparisons. More are added on demand, see GrowPressure. Exact growth adds only what
       // the tick asked for and nothing in advance, so that every larger demand repeats a tick.
       // Defaults for new instances, for an application which tests the growth from a small start.
       class var DefaultInitialPressureRows:TpvUInt32;
       class var DefaultExactPressureGrowth:Boolean;
       // Falls a live revision starts with, at most one per edge. More are added on demand
       // from the largest number a tick asked for, see GrowLive and WS_FALLS_REPORT.
       class var DefaultInitialFalls:TpvUInt32;
       property InitialFalls:TpvUInt32 read fInitialFalls write fInitialFalls;
       property InitialPressureRows:TpvUInt32 read fInitialPressureRows write fInitialPressureRows;
       property ExactPressureGrowth:Boolean read fExactPressureGrowth write fExactPressureGrowth;
       property PressureRestarts:TpvUInt32 read fPressureRestarts;
       // Every step links the first two storeys into a cycle of the union find, see WS_GUARD_TEST_FLAG
       property GuardTest:Boolean read fGuardTest write fGuardTest;
       property Parameters:TWater.TParameters read fParameters write fParameters;
       // The surface owns the map. Only a previously submitted bake may
       // supply the area used by a terrain transfer or a snapshot restore.
       property MetricMap:TpvVulkanBuffer read fMetricMap write fMetricMap;
       property MetricPending:Boolean read fMetricPending write fMetricPending;
       property Metrics:TpvScene3DPlanetWaterMetrics read fMetrics write fMetrics;
       property CaptureGeometry:Boolean read fCaptureGeometry write fCaptureGeometry;
       // Bytes a single buffer of the water may have at most, below the limit of the device;
       // zero for the limit of the device alone. For the tests of a capacity that does not fit.
       property CapacityLimit:TpvUInt64 read fCapacityLimit write fCapacityLimit;
       function BeginCommands:TpvVulkanCommandBuffer;
       function Submit(const aCommand:TpvVulkanCommandBuffer):TpvUInt64;
       function Completed:TpvUInt64;
       procedure Wait(const aValue:TpvUInt64);
       function Predecessor(const aResolution:TpvInt32):TRevision;
       procedure Confirm(var aRevision:TRevision;const aMirror:TWords);
       procedure FinishSurfaceTransfer;
       procedure DropPending;
       procedure PublishWith(const aNumber:TpvUInt64);
       procedure Advance(const aPublished:TpvUInt64;const aCleared:Boolean=false);
       function Idle:Boolean;
//       function DownloadLive(out aWords:TWords):Boolean;
       function DownloadLive(out aWords:TWords{$ifdef DEBUG};const aWhileHeld:Boolean=false{$endif}):Boolean;
       property FailureCount:TpvUInt32 read fFailures;
       property Live:TRevision read fLive;
       //{$ifdef DEBUG}
       // Also outside of debug builds, see TpvScene3DPlanet.WaterCapacityFailure
       property FirstPending:TRevision read fFirst;
       //{$endif}
       //procedure CheckStep(const aWater:TWater;const aSteps:TpvInt32);
       procedure CheckStep(const aWater:TWater;const aSteps:TpvInt32;const aSeries:TStepCheck=nil);
       procedure CheckPublication(const aPrevious,aFirst,aSecond:TWater;const aCPU:Boolean);
       function CheckRest(const aWater:TWater;const aTicks:TpvInt32;const aRestBy:TpvInt32):TpvInt32;
       function CheckGuard(const aWater:TWater;const aWide:Boolean):TpvUInt32;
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

const // Words of one solve row of the pressure workspace with its eight arcs on every level, the
      // fewest rows and the fewest words of a workspace (the partial results of the wide sweeps
      // share its start), see WS_PRESSURE_ROW_WORDS in the step shaders.
      PressureRowWords=656;
      PressureArcsPerRow=8;
      //MinimumPressureRows=16;
      MinimumPressureRows=1;
      MinimumPressureWords=8194;
      // The fault bit of a tick which did not fit into the pressure workspace, WP_SIZE_FAULT
      PressureSizeFault=TpvUInt32($01000000);
      // The push flag of a step that links the first two storeys into a cycle, WS_GUARD_TEST_FLAG
      GuardTestFlag=TpvUInt32($04000000);
      // The fault bit of a loop over links of the device that met a broken link, WS_GUARD_FAULT
      GuardFault=TpvUInt32($20000000);

const ShaderNames:array[TpvScene3DPlanetWaterGPU.TShader] of TpvUTF8String=(
       'topology','topology_pool','topology_bfs','topology_transfer','step',
       //'pressure_prepare','pressure_build','pressure','pressure_finish','commit');
       'pressure_prepare','pressure_build','pressure','pressure_finish','commit','wide');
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
     {$ifdef DEBUG}
     EWaterTestSubmit=class(Exception);
     {$endif}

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

destructor TpvScene3DPlanetWaterGPU.TStepCheck.Destroy;
begin
 FreeAndNil(fRepeat);
 FreeAndNil(fStart);
 FreeAndNil(fHost);
 FreeAndNil(fCurrent);
 inherited Destroy;
end;

destructor TpvScene3DPlanetWaterGPU.TRevision.Destroy;
var Index:TpvSizeInt;
begin
 FreeAndNil(Command);
 FreeAndNil(Timestamps);
 ReleaseInputs;
 FreeAndNil(Status);
 FreeAndNil(Scratch);
 FreeAndNil(PressureReport);
 for Index:=0 to length(RetiredScratches)-1 do begin
  FreeAndNil(RetiredScratches[Index]);
 end;
 RetiredScratches:=nil;
 FreeAndNil(Working);
 FreeAndNil(Geometry);
 FreeAndNil(ImportedFloors);
 FreeAndNil(Directory);
 FreeAndNil(Data);
 inherited Destroy;
end;

procedure TpvScene3DPlanetWaterGPU.TRevision.ReleaseInputs;
begin
 FreeAndNil(ExtractionSizes);
 FreeAndNil(Extraction);
 FreeAndNil(Marks);
 FreeAndNil(Texels);
end;

// Only the captured geometry is known here. The bound amounts are reserved later, from the
// checked counts of the predecessor, so that no reserve of one pending revision is carried
// into the next one, see TryStartGeometry.
procedure TpvScene3DPlanetWaterGPU.TRevision.PlanState(const aLimits:TState.TLimits);
begin
 PendingLimits:=aLimits;
 Layout.Header[11]:=aLimits.Storeys;
 Layout.Header[14]:=aLimits.Pumps;
 Layout.Header[15]:=aLimits.Falls;
 NeedsState:=true;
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
 fParameters:=TWater.DefaultParameters;
 //fInitialPressureRows:=1024;
 //fExactPressureGrowth:=false;
 if DefaultInitialPressureRows>0 then begin
  fInitialPressureRows:=DefaultInitialPressureRows;
 end else begin
  fInitialPressureRows:=1024;
 end;
 fExactPressureGrowth:=DefaultExactPressureGrowth;
 fPressureRestarts:=0;
 if DefaultInitialFalls>0 then begin
  fInitialFalls:=DefaultInitialFalls;
 end else begin
  fInitialFalls:=4096;
 end;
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
 FreeAndNil(fAdoptionMap);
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
 //Limit:=fDevice.PhysicalDevice.Vulkan11Properties.maxMemoryAllocationSize;
 Limit:=AllocationLimit;
 Size:=Max(TpvUInt64(4),aWords)*SizeOf(TpvUInt32);
 if (aWords>High(TpvUInt32)) or ((Limit>0) and (Size>Limit)) then begin
//raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water buffer %s exceeds device range',[aName]);
  raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water buffer %s exceeds device range, bytes %d, limit %d',
                                                [aName,TpvUInt64(Size),TpvUInt64(Limit)]);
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

// The committed state is written by the solver and read by every view.
// Prefer the same memory as for a graph built on the device. Only the
// initial upload needs to be visible to the host.
function TpvScene3DPlanetWaterGPU.UploadState(const aWords:TWords;const aName:TpvUTF8String):TpvVulkanBuffer;
var Staging:TRevision;
begin
 result:=Buffer(length(aWords),aName);
 try
  if length(aWords)>0 then begin
   if (result.MemoryPropertyFlags and TVkMemoryPropertyFlags(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT))<>0 then begin
    result.UpdateData(aWords[0],0,TVkDeviceSize(length(aWords))*SizeOf(TpvUInt32));
   end else begin
    // A provisional successor can already read this geometry before
    // publication. Order the upload before it on the same water queue.
    Staging:=TRevision.Create;
    try
     Staging.Data:=Upload(aWords,aName+' upload');
     Staging.Command:=BeginCommands;
     RecordCopy(Staging.Command,Staging.Data,result);
     Staging.LastReader:=Submit(Staging.Command);
     Staging.Next:=fRetired;
     fRetired:=Staging;
     Staging:=nil;
    finally
     FreeAndNil(Staging);
    end;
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

// Rejects a request that cannot fit before the first additional superblock is allocated or
// any update of the free stacks is recorded
procedure TpvScene3DPlanetWaterGPU.CheckPoolCapacity(const aBlocks:TCounts);
var Index:TpvInt32;
    Count,Needed:TpvUInt32;
    Total:TpvUInt64;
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
                                                [Total,TpvUInt64(MaximumSuperblocks)]);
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
  // Both limits are checked before anything is recorded, see CheckPoolCapacity
  if Needed>((MaximumSuperblocks div 4)*Count) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water block stack exhausted');
  end;
  while fCapacity[Index]<Needed do begin
   Block:=length(fBlocks);
   if Block>=MaximumSuperblocks then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Water superblock table exhausted');
   end;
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
  result.BoundUpper:=Max(aWater.CountBoundAmounts,TpvUInt32(Words[13]));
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

{function TpvScene3DPlanetWaterGPU.Allocate(const aPrevious:TRevision;const aTexels,aMarks:TWords;const aLimits:TState.TLimits;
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
  result.Sorted:=not (aExplicit or aMirror);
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
end;}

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
  result.Sorted:=not (aExplicit or aMirror);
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

procedure TpvScene3DPlanetWaterGPU.SetImportedFloors(const aRevision:TRevision;const aKeys,aMarks,aGround:TWords);
var Values:TWords;
    Index,Count:TpvSizeInt;
begin
 Values:=nil;
 SetLength(Values,length(aKeys));
 Count:=0;
 for Index:=0 to length(aKeys)-1 do begin
  if aMarks[Index]<>3 then begin
   if aKeys[Index]>=TpvUInt32(length(aGround)) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Imported water floor outside the map');
   end;
   Values[Count]:=aGround[aKeys[Index]];
   inc(Count);
  end;
 end;
 if Count>0 then begin
  SetLength(Values,Count);
  aRevision.ImportedFloors:=Upload(Values,'Imported floors');
 end;
end;

procedure TpvScene3DPlanetWaterGPU.ReserveState(const aPrevious,aRevision:TRevision;const aLimits:TState.TLimits;const aMirror:Boolean);
var N,S0,S1,M,ScratchWords:TpvUInt64;
begin
 N:=aRevision.Push.CountTexels;
 //aRevision.Layout.Initialize(aPrevious.Layout.Header[1],aRevision.Number,TWater.DefaultParameters,aLimits);
 aRevision.Layout.Initialize(aPrevious.Layout.Header[1],aRevision.Number,fParameters,aLimits);
 aRevision.BoundLimit:=aLimits.BoundAmounts;
 aRevision.BoundUpper:=aLimits.BoundAmounts;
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
    I:TpvInt32;
    ReservePass:TpvWaterPass;
begin
 if assigned(aRevision.Timestamps) then begin
  ReservePass:=TpvWaterPass.Reserve;
  for I:=0 to high(aBlocks) do begin
   if aBlocks[I]>fCapacity[I] then begin
    ReservePass:=TpvWaterPass.Grow;
   end;
  end;
  WaterMark(aRevision.Timestamps,aCommand,ReservePass);
 end;
 Barrier(aCommand);
 ReservePool(aCommand,aBlocks);
 WaterMark(aRevision.Timestamps,aCommand);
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
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Pool);
 Dispatch(aCommand,TShader.Pool,P,0,aRevision.DirectoryWords);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Topology);
 Dispatch(aCommand,TShader.Topology,P,1,N);
 Dispatch(aCommand,TShader.Topology,P,2,1);
 Dispatch(aCommand,TShader.Topology,P,3,N);
 Dispatch(aCommand,TShader.Topology,P,4,N);
 Dispatch(aCommand,TShader.Topology,P,5,1);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Pool);
 Dispatch(aCommand,TShader.Pool,P,6,N);
 Dispatch(aCommand,TShader.Pool,P,7,N);
 Dispatch(aCommand,TShader.Pool,P,8,N);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.AllocateGroups);
 Dispatch(aCommand,TShader.Pool,P,9,G);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Topology);
 Dispatch(aCommand,TShader.Topology,P,10,N);
 Dispatch(aCommand,TShader.Topology,P,11,N);
 Dispatch(aCommand,TShader.Topology,P,12,S);
 Dispatch(aCommand,TShader.Topology,P,13,1);
 Dispatch(aCommand,TShader.Topology,P,14,S);
 Dispatch(aCommand,TShader.Topology,P,15,E);
 Dispatch(aCommand,TShader.Topology,P,16,S);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Pool);
 Dispatch(aCommand,TShader.Pool,P,17,G);
 Dispatch(aCommand,TShader.Pool,P,18,1);
 WaterMark(aRevision.Timestamps,aCommand);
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
 if fCaptureGeometry then begin
  if not assigned(aRevision.Geometry) then begin
   aRevision.Geometry:=Buffer(aRevision.Layout.Size,'Extracted geometry check',true);
  end;
  RecordCopy(aCommand,aRevision.Data,aRevision.Geometry);
 end;
 Barrier(aCommand);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Remap);
 if assigned(fMetricMap) then begin
  P.Extraction:=fMetricMap.DeviceAddress;
  Dispatch(aCommand,TShader.Commit,P,2,aRevision.Layout.Header[10]);
  P.Extraction:=aRevision.Push.Extraction;
 end;
 Dispatch(aCommand,TShader.Transfer,P,20,Max(TpvUInt32(128),S1));
 Dispatch(aCommand,TShader.Transfer,P,21,S0);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Search);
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
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Remap);
 Dispatch(aCommand,TShader.Transfer,P,25,B0+S0);
 Dispatch(aCommand,TShader.Transfer,P,26,1);
 Dispatch(aCommand,TShader.Transfer,P,27,B0+S0);
 Dispatch(aCommand,TShader.Transfer,P,28,S1);
 Dispatch(aCommand,TShader.Transfer,P,29,1);
 Dispatch(aCommand,TShader.Transfer,P,30,S1);
 Dispatch(aCommand,TShader.Transfer,P,31,Max(E0,P0));
 Dispatch(aCommand,TShader.Transfer,P,32,1);
 WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Pool);
 Dispatch(aCommand,TShader.Pool,P,33,aRevision.Groups);
 Dispatch(aCommand,TShader.Pool,P,34,1);
 if fCoupled then begin
  WaterMark(aRevision.Timestamps,aCommand,TpvWaterPass.Publish);
  P.Extraction:=0;
  if assigned(aRevision.ImportedFloors) then begin
   P.Extraction:=aRevision.ImportedFloors.DeviceAddress;
  end;
  Dispatch(aCommand,TShader.Commit,P,0,Max(TpvUInt32(1),aRevision.Layout.Header[10]));
 end;
 WaterMark(aRevision.Timestamps,aCommand);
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

// Recording and submission can run on a different CPU thread from the
// volume producer. The next frame is prepared only after submission of the
// preceding one. Any transfer recorded from here on follows the tick on the
// same queue. Its completion in turn fences the old state and its scratch.
//procedure TpvScene3DPlanetWaterGPU.BeginFrame(const aPublished:TpvUInt64);
procedure TpvScene3DPlanetWaterGPU.BeginFrame(const aPublished:TpvUInt64;const aRestoring:Boolean);
var Reader:TRevision;
begin
 // This is the first point after submission of the preceding simulation on the same queue.
 // Include its private reads in the timeline, also for DropPending and the final dry clear.
 if fStageRecorded then begin
  Reader:=TRevision.Create;
  try
   Reader.Command:=BeginCommands;
   Barrier(Reader.Command);
   Reader.LastReader:=Submit(Reader.Command);
   if not fStaged then begin
    Reader.Data:=fAdoptionMap;
    fAdoptionMap:=nil;
   end;
   Reader.Next:=fRetired;
   fRetired:=Reader;
   Reader:=nil;
   fStageRecorded:=false;
  finally
   FreeAndNil(Reader);
  end;
 end;
 fRecording:=false;
 // Initial geometry may arrive in several publications. Before a restore
 // the intermediate graphs are dry. Only the last one may take the saved
 // surface, otherwise an adoption and its successor wait for each other.
 if aRestoring and assigned(fFirst) and assigned(fLive) then begin
  fLive.Adopt:=false;
  if assigned(fAdopting) and not fStaged then begin
   FreeAndNil(fAdoptionMap);
  end;
  fAdopting:=nil;
 end;
 Advance(aPublished);
end;

// Grow a live reservoir on its own queue. All offsets are in words. The
// pressure solve can be partway through a tick, so preserve both images.
//procedure TpvScene3DPlanetWaterGPU.GrowLive(const aBound,aPumps:TpvUInt32);
procedure TpvScene3DPlanetWaterGPU.GrowLive(const aBound,aPumps,aFalls:TpvUInt32);
var Prior,Replacement:TRevision;
    Limits:TState.TLimits;

 procedure CopyState(const aSource:TpvVulkanBuffer;var aTarget:TpvVulkanBuffer;const aHost:Boolean);
 var Regions:array[0..3] of TVkBufferCopy;
     Count,Kind:TpvInt32;
     Offset,Last:TpvUInt32;
 begin
  if not assigned(aSource) then begin
   exit;
  end;
  aTarget:=Buffer(Replacement.Layout.Size,'Expanded water',aHost);
  Regions[0].srcOffset:=0;
  Regions[0].dstOffset:=0;
  Regions[0].size:=TVkDeviceSize(fLive.Layout.Header[20])*4;
  Count:=1;
  for Kind:=20 to 22 do begin
   Offset:=fLive.Layout.Header[Kind];
   if Kind<22 then begin
    Last:=fLive.Layout.Header[Kind+1];
   end else begin
    Last:=fLive.Layout.Size;
   end;
   if Last>Offset then begin
    Regions[Count].srcOffset:=TVkDeviceSize(Offset)*4;
    Regions[Count].dstOffset:=TVkDeviceSize(Replacement.Layout.Header[Kind])*4;
    Regions[Count].size:=TVkDeviceSize(Last-Offset)*4;
    inc(Count);
   end;
  end;
  Prior.Command.CmdCopyBuffer(aSource.Handle,aTarget.Handle,Count,@Regions[0]);
  Barrier(Prior.Command);
  Prior.Command.CmdUpdateBuffer(aTarget.Handle,13*SizeOf(TpvUInt32),10*SizeOf(TpvUInt32),@Replacement.Layout.Header[13]);
 end;

begin
 if fRecording or not Idle or not assigned(fLive) or fLive.Adopt then begin
  exit;
 end;
 //if (fLive.Layout.Header[13]>=aBound) and (fLive.Layout.Header[14]>=aPumps) then begin
 if (fLive.Layout.Header[13]>=aBound) and (fLive.Layout.Header[14]>=aPumps) and
    (fLive.Layout.Header[15]>=Min(aFalls,fLive.Layout.Header[12])) then begin
  exit;
 end;
 Limits.Texels:=fLive.Layout.Header[10];
 Limits.Storeys:=fLive.Layout.Header[11];
 Limits.Edges:=fLive.Layout.Header[12];
 Limits.BoundAmounts:=Max(aBound,fLive.Layout.Header[13]);
 Limits.Pumps:=Max(aPumps,fLive.Layout.Header[14]);
 //Limits.Falls:=fLive.Layout.Header[15];
 Limits.Falls:=Max(Min(aFalls,fLive.Layout.Header[12]),fLive.Layout.Header[15]);
 Prior:=TRevision.Create;
 try
  Replacement:=TRevision.Create;
  try
   //Replacement.Layout.Initialize(fLive.Layout.Header[1],fLive.Number,TWater.DefaultParameters,Limits);
   Replacement.Layout.Initialize(fLive.Layout.Header[1],fLive.Number,fParameters,Limits);
   Prior.Command:=BeginCommands;
   Barrier(Prior.Command);
   CopyState(fLive.Data,Replacement.Data,false);
   CopyState(fLive.Working,Replacement.Working,false);
   CopyState(fLive.Geometry,Replacement.Geometry,true);
   Barrier(Prior.Command);
   Prior.LastReader:=Submit(Prior.Command);
   Prior.Data:=fLive.Data;
   Prior.Working:=fLive.Working;
   Prior.Geometry:=fLive.Geometry;
   fLive.Data:=Replacement.Data;
   fLive.Working:=Replacement.Working;
   fLive.Geometry:=Replacement.Geometry;
   Replacement.Data:=nil;
   Replacement.Working:=nil;
   Replacement.Geometry:=nil;
   fLive.Push.State:=fLive.Data.DeviceAddress;
   Move(Replacement.Layout.Header[13],fLive.Layout.Header[13],10*SizeOf(TpvUInt32));
   fLive.Layout.Size:=Replacement.Layout.Size;
   Prior.Next:=fRetired;
   fRetired:=Prior;
   Prior:=nil;
  finally
   FreeAndNil(Replacement);
  end;
 finally
  FreeAndNil(Prior);
 end;
end;

// The falls of a new live revision: the capacity its predecessor has grown to, at least the
// initial one, and never more than one per edge.
function TpvScene3DPlanetWaterGPU.FallLimit(const aPrior:TRevision;const aEdges:TpvUInt32):TpvUInt32;
begin
 result:=fInitialFalls;
 if assigned(aPrior) then begin
  result:=Max(result,aPrior.Layout.Header[15]);
 end;
 result:=Min(result,aEdges);
end;

// A frame slot can report the last pump empty while newer simulations
// still use this state. Fence those reads before releasing the buffers.
procedure TpvScene3DPlanetWaterGPU.RetireDry;
begin
 if not assigned(fLive) or not Idle or fRecording or fLive.Adopt or
    (fLive.Layout.Header[5]<>0) or assigned(fLive.Directory) then begin
  exit;
 end;
 fLive.Command:=BeginCommands;
 try
  Barrier(fLive.Command);
  fLive.LastReader:=Submit(fLive.Command);
 except
  FreeAndNil(fLive.Command);
  raise;
 end;
 fLive.Next:=fRetired;
 fRetired:=fLive;
 fLive:=nil;
end;

// Only the adoption pass sees this revision. Drawing, probes and synchronization keep fLive.
function TpvScene3DPlanetWaterGPU.BeginStaging(const aCommand:TpvVulkanCommandBuffer):TRevision;
begin
 result:=fAdopting;
 if assigned(result) then begin
  if not fStaged then begin
   Barrier(aCommand);
   aCommand.CmdFillBuffer(fAdoptionMap.Handle,0,fAdoptionMap.Size,TpvUInt32($ffffffff));
   Barrier(aCommand);
  end;
  fRecording:=true;
  fStageRecorded:=true;
  fStaged:=true;
  fAdopting:=nil;
 end;
end;

//function TpvScene3DPlanetWaterGPU.BeginSimulation(out aWaiting:Boolean):TRevision;
function TpvScene3DPlanetWaterGPU.BeginSimulation(out aWaiting:Boolean;const aSync:Boolean):TRevision;
begin
 result:=nil;
 //aWaiting:=assigned(fFirst) and fFirst.Applying;
 // An empty final revision may still have the private surface to publish. Do not
 // step it as a graph or replace its state with a sync in that frame.
 aWaiting:=(assigned(fFirst) and fFirst.Applying) or (assigned(fLive) and fLive.Dry and fLive.Adopt);
 // While the successor is being applied, drawing and queries still need
 // the last completed state. The caller suppresses stepping in this case.
 {if assigned(fLive) and
    (aSync or (fLive.Layout.Header[5]>0) or (fLive.Layout.Header[8]>0) or (fLive.Layout.Header[7]>0)) then begin}
 if assigned(fLive) and
    (aSync or fLive.Adopt or (fLive.Layout.Header[5]>0) or (fLive.Layout.Header[8]>0) or (fLive.Layout.Header[7]>0)) then begin
  if not assigned(fLive.Working) then begin
   fLive.Working:=Buffer(fLive.Layout.Size,'Unconfirmed water tick');
   {$ifdef DEBUG}
   if assigned(fMetrics) and fMetrics.Enabled then begin
    pvApplication.Log(LOG_INFO,'TpvScene3DPlanetWaterGPU.BeginSimulation',
                      'Water topology '+IntToStr(fLive.Number)+' bytes='+IntToStr(fLive.Data.Size)+
                      ' committedFlags=0x'+IntToHex(fLive.Data.MemoryPropertyFlags,2)+
                      ' workingFlags=0x'+IntToHex(fLive.Working.MemoryPropertyFlags,2));
   end;
   {$endif}
  end;
  fRecording:=true;
  result:=fLive;
 end;
end;

procedure TpvScene3DPlanetWaterGPU.RecordAdoption(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
begin
 RecordCopy(aCommand,aRevision.Data,aRevision.Working);
 if aRevision.Adopt and fStaged then begin
  fStageRecorded:=true;
  fStaged:=false;
 end;
 aRevision.Adopt:=false;
 // A tick dropped on the way may have left the setup of the step workspace incomplete
 aRevision.LipOrder:=false;
end;

procedure TpvScene3DPlanetWaterGPU.RecordCommit(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision);
var P:TPush;
    Count:TpvUInt32;
    Index:TpvInt32;
begin
 P:=aRevision.Push;
 P.State:=aRevision.Working.DeviceAddress;
 P.Previous:=aRevision.Data.DeviceAddress;
 Count:=1;
 for Index:=10 to 15 do begin
  Count:=Max(Count,aRevision.Layout.Header[Index]);
 end;
 // The copy strides over the words of each array, so that a bound capacity of millions of
 // entries does not dispatch as many invocations; the first 64 still copy the header.
 Count:=Min(Count,TpvUInt32(262144));
 Barrier(aCommand);
 //Dispatch(aCommand,TShader.Commit,P,1,Count);
 if aRevision.Gated and assigned(aRevision.Working) and assigned(aRevision.Scratch) then begin
  // The gate of the tick has left the same grid, or a single workgroup for the clock of a resting
  // tick, see RecordRestGate
  Dispatch(aCommand,TShader.Commit,P,1,46,aRevision.Scratch);
 end else begin
  Dispatch(aCommand,TShader.Commit,P,1,Count);
 end;
end;

//procedure TpvScene3DPlanetWaterGPU.RecordStepStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
//                                                    var aHost:TpvVulkanBuffer);
procedure TpvScene3DPlanetWaterGPU.RecordStepStatus(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                                    var aHost:TpvVulkanBuffer;const aSample:Boolean);
const MaxSampleWords=4*1024*1024;
var Words:TpvUInt64;
begin
 // A sampled status extends to the end of the actual rooms. The caller
 // reads it only after the usual slot fence and only uses a committed tick.
 Words:=TState.HeaderWords;
 if aSample and (aRevision.Layout.Header[5]>0) then begin
  Words:=aRevision.Layout.Header[17]+(TpvUInt64(aRevision.Layout.Header[5])*TState.Strides[1]);
  if Words>MaxSampleWords then begin
   Words:=TState.HeaderWords;
  end;
 end;
 if assigned(aHost) and (aHost.Size<>(Words*4)) then begin
  FreeAndNil(aHost);
 end;
 if not assigned(aHost) then begin
  //aHost:=Buffer(TState.HeaderWords,'Step status',true);
  aHost:=Buffer(Words,'Step status',true);
 end;
 RecordCopy(aCommand,aRevision.Working,aHost);
end;

// The frame owns this immutable copy. The directory is copied too, so no
// graphics reader retains an address into a retired simulation revision.
// The gate of RecordView and of what is built from such a copy, see phase 3 of the commit shader:
// aTriples indirect commands at the start of aArgs become those of the template aTemplate words on,
// when the serial of the changes in the state at aSource differs from the one stored in word
// aStoredIndex at aStored or aForce, otherwise none
procedure TpvScene3DPlanetWaterGPU.RecordGate(const aCommand:TpvVulkanCommandBuffer;const aSource,aStored:TVkDeviceAddress;
                                              const aStoredIndex:TpvUInt32;const aArgs:TpvVulkanBuffer;
                                              const aTriples,aTemplate:TpvUInt32;const aForce:Boolean);
var P:TPush;
begin
 FillChar(P,SizeOf(P),#0);
 P.State:=aSource;
 P.Previous:=aStored;
 P.Scratch:=aArgs.DeviceAddress;
 P.CountTexels:=aTriples;
 P.Iteration:=aStoredIndex;
 P.UnitsPerBound:=aTemplate;
 if aForce then begin
  P.Flags:=1;
 end;
 Barrier(aCommand);
 Dispatch(aCommand,TShader.Commit,P,3,1);
end;

//procedure TpvScene3DPlanetWaterGPU.RecordView(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
//                                              var aView:TpvVulkanBuffer);
procedure TpvScene3DPlanetWaterGPU.RecordView(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                              var aView,aArgs:TpvVulkanBuffer;const aForce:Boolean);
var Bytes,Offset:TVkDeviceSize;
    Region:TVkBufferCopy;
    Address:TVkDeviceAddress;
    Force:Boolean;
    Words,Groups:TpvUInt32;
    Template:array[0..2] of TpvUInt32;
    P:TPush;
begin
 Offset:=(aRevision.Data.Size+15) and not TVkDeviceSize(15);
 Bytes:=Offset;
 if assigned(aRevision.Directory) then begin
  inc(Bytes,aRevision.Directory.Size);
 end;
 Force:=aForce or not (aRevision.Gated and assigned(aRevision.Working));
 if not assigned(aView) or (aView.Size<Bytes) then begin
  FreeAndNil(aView);
  aView:=Buffer(Bytes shr 2,'Visible water');
  Force:=true;
 end;
 if not Force then begin
  // Copied again only when a commit changed the state since the last copy into this view, see
  // WS_REST_SERIAL. The directory and its address in the copy stay.
  if not assigned(aArgs) then begin
   aArgs:=Buffer(6,'Visible water gate',false,true);
  end;
  Words:=aRevision.Data.Size shr 2;
  Groups:=Min(TpvUInt32(4096),((Words+63) shr 6));
  Template[0]:=Groups;
  Template[1]:=1;
  Template[2]:=1;
  Barrier(aCommand);
  aCommand.CmdUpdateBuffer(aArgs.Handle,3*SizeOf(TpvUInt32),SizeOf(Template),@Template[0]);
  RecordGate(aCommand,aRevision.Working.DeviceAddress,aView.DeviceAddress,45,aArgs,1,3,false);
  FillChar(P,SizeOf(P),#0);
  P.State:=aRevision.Data.DeviceAddress;
  P.Previous:=aView.DeviceAddress;
  P.CountTexels:=Words;
  Dispatch(aCommand,TShader.Commit,P,4,0,aArgs);
  exit;
 end;
 RecordCopy(aCommand,aRevision.Data,aView);
 if aRevision.Gated and assigned(aRevision.Working) then begin
  // The serial of the changes this copy holds, see the gate above
  Barrier(aCommand);
  Region.srcOffset:=45*SizeOf(TpvUInt32);
  Region.dstOffset:=45*SizeOf(TpvUInt32);
  Region.size:=SizeOf(TpvUInt32);
  aCommand.CmdCopyBuffer(aRevision.Working.Handle,aView.Handle,1,@Region);
 end;
 if assigned(aRevision.Directory) then begin
  Region.srcOffset:=0;
  Region.dstOffset:=Offset;
  Region.size:=aRevision.Directory.Size;
  aCommand.CmdCopyBuffer(aRevision.Directory.Handle,aView.Handle,1,@Region);
  Address:=aView.DeviceAddress+Offset;
 end else begin
  Address:=0;
 end;
 aCommand.CmdUpdateBuffer(aView.Handle,36*SizeOf(TpvUInt32),SizeOf(Address),@Address);
 Barrier(aCommand);
end;

// A load can need more bound or pump slots than the dry extraction.
// Install all offsets together and preserve the directory of this grid.
procedure TpvScene3DPlanetWaterGPU.RestoreLive(const aWords:TWords);
var NewData:TpvVulkanBuffer;
begin
 if (not Idle) or (not assigned(fLive)) or
    (length(aWords)<TState.HeaderWords) or (aWords[0]<>0) or
    (aWords[1]<>fLive.Layout.Header[1]) or (aWords[2]<>fLive.Layout.Header[2]) or
    (aWords[3]<>fLive.Layout.Header[3]) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Stale water geometry on load');
 end;
 //NewData:=Upload(aWords,'Loaded water state');
 NewData:=UploadState(aWords,'Loaded water state');
 // DownloadLive has fenced the preceding ticks on this queue. The next
 // adoption will make its private copy from the restored state.
 FreeAndNil(fLive.Working);
 FreeAndNil(fLive.Data);
 fLive.Data:=NewData;
 fLive.Push.State:=NewData.DeviceAddress;
 Move(aWords[0],fLive.Layout.Header[0],SizeOf(fLive.Layout.Header));
 fLive.Layout.Size:=length(aWords);
 fLive.BoundLimit:=aWords[7];
 fLive.BoundUpper:=Max(aWords[7],aWords[13]);
 fLive.TransferChecked:=true;
 fLive.Adopt:=true;
 fLive.Dry:=false;
end;

// Every room of the capacity in one pressure system with arcs for both ends of every edge,
// which is the reservation by maxima the workspace never needs to exceed.
class function TpvScene3DPlanetWaterGPU.PressureRowLimit(const aRevision:TRevision):TpvUInt32;
var Rows:TpvUInt64;
begin
 Rows:=Max(TpvUInt64(aRevision.Layout.Header[11]),
           ((TpvUInt64(2)*aRevision.Layout.Header[12])+(PressureArcsPerRow-1)) div PressureArcsPerRow);
 result:=TpvUInt32(Max(TpvUInt64(MinimumPressureRows),Rows));
end;

procedure TpvScene3DPlanetWaterGPU.InitializePressure(const aRevision:TRevision);
begin
 if assigned(aRevision) and (aRevision.PressureRows=0) then begin
  aRevision.PressureRows:=Min(Max(fInitialPressureRows,TpvUInt32(MinimumPressureRows)),PressureRowLimit(aRevision));
 end;
end;

// aRows and aArcs are the largest demands the step reported for the current workspace, see
// the pressure preparation. Grows ahead of the demand unless exact growth is asked for, and
// at once after a tick which did not fit. True when the caller must repeat the tick in
// progress from the committed state, since the next step records a new workspace.
function TpvScene3DPlanetWaterGPU.GrowPressure(const aRevision:TRevision;const aRows,aArcs:TpvUInt32;const aFault:Boolean):Boolean;
var Need,Rows,Limit:TpvUInt64;
begin
 result:=false;
 if not assigned(aRevision) then begin
  exit;
 end;
 InitializePressure(aRevision);
 Limit:=PressureRowLimit(aRevision);
 Need:=Max(TpvUInt64(aRows),(TpvUInt64(aArcs)+(PressureArcsPerRow-1)) div PressureArcsPerRow);
 if fExactPressureGrowth then begin
  if Need<=aRevision.PressureRows then begin
   exit;
  end;
  Rows:=Need;
 end else begin
  if (not aFault) and ((Need*4)<=(TpvUInt64(aRevision.PressureRows)*3)) then begin
   exit;
  end;
  Rows:=Max(TpvUInt64(aRevision.PressureRows)*2,Need+(Need shr 1));
 end;
 Rows:=Min(Limit,Max(TpvUInt64(MinimumPressureRows),Rows));
 if Rows<=aRevision.PressureRows then begin
  exit;
 end;
 aRevision.PressureRows:=TpvUInt32(Rows);
 inc(fPressureRestarts);
 result:=true;
end;

function WaterStepWords(const aTexels,aStoreys,aEdges,aRows:TpvUInt32):TpvUInt64;
begin
 // The lists of the live storeys and edges with two bit sets over the storeys follow the
 // step workspace, see wsListRoomOffset.
 result:=64+(TpvUInt64(16)*(TpvUInt64(aStoreys)+aEdges))+
         (TpvUInt64(aStoreys)+aEdges)+
         (TpvUInt64(2)*((TpvUInt64(aStoreys)+31) shr 5))+
         aTexels+
         Max(TpvUInt64(MinimumPressureWords),TpvUInt64(PressureRowWords)*aRows);
end;

// The push constants of the passes of a tick, with the step workspace in its size, see RecordStep
function TpvScene3DPlanetWaterGPU.PrepareStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                              const aStart:Boolean):TPush;
var Words:TpvUInt64;
    Wide:Boolean;
begin
 result:=aRevision.Push;
 Wide:=assigned(aRevision.Working) and (aRevision.Layout.Header[11]>=16384);
{$ifdef DEBUG}
 // Exercise both dispatch schedules with the same small test graph.
 Wide:=Wide or ((result.Flags and $40000000)<>0);
{$endif}
 if Wide then begin
  result.Flags:=result.Flags or $40000000;
 end;
 if assigned(aRevision.Working) then begin
  result.State:=aRevision.Working.DeviceAddress;
  result.Flags:=result.Flags or $80000000;
 end;
 // A sorted directory needs no check of its order in the sources, see wsSorted
 if aRevision.Sorted then begin
  result.Flags:=result.Flags or $20000000;
 end;
 // A broken link of the union find for the guard comparison, see CheckGuard
 if fGuardTest then begin
  result.Flags:=result.Flags or GuardTestFlag;
 end;
 // The complete step workspace and the solve rows chosen so far, see wsPressureRows. A
 // revision without a choice (the comparisons of single passes) reserves every row.
 if aRevision.PressureRows=0 then begin
  aRevision.PressureRows:=PressureRowLimit(aRevision);
 end;
 //// The lists of the live storeys and edges with two bit sets over the storeys follow the
 //// step workspace, see wsListRoomOffset.
 //Words:=64+(TpvUInt64(16)*(TpvUInt64(aRevision.Layout.Header[11])+aRevision.Layout.Header[12]))+
 //       (TpvUInt64(aRevision.Layout.Header[11])+aRevision.Layout.Header[12])+
 //       (TpvUInt64(2)*((TpvUInt64(aRevision.Layout.Header[11])+31) shr 5))+
 //       aRevision.Layout.Header[10]+
 //       Max(TpvUInt64(MinimumPressureWords),TpvUInt64(PressureRowWords)*aRevision.PressureRows);
 Words:=WaterStepWords(aRevision.Layout.Header[10],aRevision.Layout.Header[11],aRevision.Layout.Header[12],aRevision.PressureRows);
 // The step shaders read the last word as their solve rows, see wsPressureRows. Only the
 // topology passes use it for the tile capacity.
 result.TileCapacity:=aRevision.PressureRows;
 if aStart then begin
  aRevision.Dry:=false;
  if (not assigned(aRevision.Scratch)) or (aRevision.Scratch.Size<(Words*4)) then begin
   // A new workspace holds no rest of the tick before, see RecordRestGate
   aRevision.RestWake:=true;
   if assigned(aRevision.Scratch) and aRevision.PressureScratch then begin
    // Frames in flight may still read the outgrown workspace
    SetLength(aRevision.RetiredScratches,length(aRevision.RetiredScratches)+1);
    aRevision.RetiredScratches[length(aRevision.RetiredScratches)-1]:=aRevision.Scratch;
    aRevision.Scratch:=nil;
   end else begin
    FreeAndNil(aRevision.Scratch);
   end;
   aRevision.Scratch:=Buffer(Words,'Pressure scratch',false,true);
   aRevision.PressureScratch:=true;
   aRevision.LipOrder:=false;
  end;
 end;
 result.Scratch:=aRevision.Scratch.DeviceAddress;
 result.ScratchWords:=aRevision.Scratch.Size shr 2;
 // A new workspace, or one the topology passes have used before, holds no order of the lips and
 // no basins yet, see WS_LIP_ORDER and WS_BASINS
 if not aRevision.LipOrder then begin
  Barrier(aCommand);
  aCommand.CmdFillBuffer(aRevision.Scratch.Handle,44*SizeOf(TpvUInt32),2*SizeOf(TpvUInt32),0);
  aRevision.LipOrder:=true;
 end;
 Barrier(aCommand);
end;

// The gate of a tick of the coupled simulation, recorded before its first pass over the columns:
// the indirect commands of the commit and of those passes (aCoupleX by aCoupleY workgroups) for a
// full tick, which the gate replaces when the tick rests, see WS_REST_STATE. aWake reports an event
// of the host that the tick has to follow (an edit, an adoption, a synchronization, a repeated tick).
procedure TpvScene3DPlanetWaterGPU.RecordRestGate(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                                  const aWake:Boolean;const aCoupleX,aCoupleY:TpvUInt32);
var P:TPush;
    Commands:array[0..5] of TpvUInt32;
    Count,X,Y:TpvUInt32;
    Index:TpvInt32;
begin
 if not assigned(aRevision.Working) then begin
  aRevision.Gated:=false;
  exit;
 end;
 P:=PrepareStep(aCommand,aRevision,true);
 if aWake or aRevision.RestWake then begin
  P.Flags:=P.Flags or $10000000;
 end;
 aRevision.RestWake:=false;
 // The grid of RecordCommit
 Count:=1;
 for Index:=10 to 15 do begin
  Count:=Max(Count,aRevision.Layout.Header[Index]);
 end;
 Count:=Min(Count,TpvUInt32(262144));
 X:=((Count-1) shr 6)+1;
 Y:=((X-1) div 65535)+1;
 X:=(X+Y-1) div Y;
 Commands[0]:=X;
 Commands[1]:=Y;
 Commands[2]:=1;
 Commands[3]:=aCoupleX;
 Commands[4]:=aCoupleY;
 Commands[5]:=1;
 aCommand.CmdUpdateBuffer(aRevision.Scratch.Handle,46*SizeOf(TpvUInt32),SizeOf(Commands),@Commands[0]);
 Barrier(aCommand);
 Dispatch(aCommand,TShader.Step,P,5,1);
 aRevision.Gated:=true;
end;

//procedure TpvScene3DPlanetWaterGPU.RecordStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
//                                              const aStart:Boolean;const aChunks:TpvUInt32);
procedure TpvScene3DPlanetWaterGPU.RecordStep(const aCommand:TpvVulkanCommandBuffer;const aRevision:TRevision;
                                              const aStart:Boolean;const aChunks:TpvUInt32;const aTimer:TpvWaterTimestamps);
var P:TPush;
    Index:TpvInt32;
    Words:TpvUInt64;
    Wide:Boolean;
    Region:TVkBufferCopy;
 procedure Sweep(const aFirst:Boolean);
 var Phase:TpvUInt32;
  procedure RunPhase(const aPhase:TpvUInt32);
  begin
   case aPhase of
    1,2,3,5,7,8,10,12,13,14,18,22,24,26,28,29,30,32:begin
     Dispatch(aCommand,TShader.Wide,P,aPhase,22,aRevision.Scratch);
    end;
    16,19,20:begin
     Dispatch(aCommand,TShader.Wide,P,aPhase,28,aRevision.Scratch);
    end;
    35,36,37,39,40,42:begin
     Dispatch(aCommand,TShader.Wide,P,aPhase,37,aRevision.Scratch);
    end;
    38,41,43:begin
     Dispatch(aCommand,TShader.Wide,P,aPhase,40,aRevision.Scratch);
    end;
    else begin
     Dispatch(aCommand,TShader.Wide,P,aPhase,25,aRevision.Scratch);
    end;
   end;
  end;
  // A new round rebuilds the lists of the live storeys and edges, which the
  // sweeps of the round visit. Otherwise the indirect commands are empty.
  procedure RunLists;
  var ListPhase:TpvUInt32;
  begin
   WaterMark(aTimer,aCommand,TpvWaterPass.Lists);
   for ListPhase:=35 to 43 do begin
    RunPhase(ListPhase);
   end;
   WaterMark(aTimer,aCommand,TpvWaterPass.Step);
  end;
 begin
  if aFirst then begin
   Dispatch(aCommand,TShader.Wide,P,0,1);
   WaterMark(aTimer,aCommand,TpvWaterPass.Setup);
   for Phase:=1 to 3 do begin
    RunPhase(Phase);
   end;
   WaterMark(aTimer,aCommand,TpvWaterPass.Step);
  end else begin
   Dispatch(aCommand,TShader.Wide,P,34,1);
  end;
  //for Phase:=4 to 33 do begin
  // RunPhase(Phase);
  //end;
  for Phase:=4 to 33 do begin
   RunPhase(Phase);
   if Phase=4 then begin
    RunLists;
   end;
  end;
  // An active set change or a new full room always starts a pressure
  // solve. Reach that boundary within the same chunk as the local path.
  //for Phase:=4 to 11 do begin
  // RunPhase(Phase);
  //end;
  for Phase:=4 to 11 do begin
   RunPhase(Phase);
   if Phase=4 then begin
    RunLists;
   end;
  end;
 end;
begin
 P:=PrepareStep(aCommand,aRevision,aStart);
 Wide:=(P.Flags and $40000000)<>0;
 (*
 P:=aRevision.Push;
 Wide:=assigned(aRevision.Working) and (aRevision.Layout.Header[11]>=16384);
{$ifdef DEBUG}
 // Exercise both dispatch schedules with the same small test graph.
 Wide:=Wide or ((P.Flags and $40000000)<>0);
{$endif}
 if Wide then begin
  P.Flags:=P.Flags or $40000000;
 end;
 if assigned(aRevision.Working) then begin
  P.State:=aRevision.Working.DeviceAddress;
  P.Flags:=P.Flags or $80000000;
 end;
 // A sorted directory needs no check of its order in the sources, see wsSorted
 if aRevision.Sorted then begin
  P.Flags:=P.Flags or $20000000;
 end;
 //Words:=64+(TpvUInt64(280)*aRevision.Layout.Header[11])+(TpvUInt64(114)*aRevision.Layout.Header[12]);
 // The complete step workspace and the solve rows chosen so far, see wsPressureRows. A
 // revision without a choice (the comparisons of single passes) reserves every row.
 if aRevision.PressureRows=0 then begin
  aRevision.PressureRows:=PressureRowLimit(aRevision);
 end;
 // The lists of the live storeys and edges with two bit sets over the storeys follow the
 // step workspace, see wsListRoomOffset.
 Words:=64+(TpvUInt64(16)*(TpvUInt64(aRevision.Layout.Header[11])+aRevision.Layout.Header[12]))+
        (TpvUInt64(aRevision.Layout.Header[11])+aRevision.Layout.Header[12])+
        (TpvUInt64(2)*((TpvUInt64(aRevision.Layout.Header[11])+31) shr 5))+
        aRevision.Layout.Header[10]+
        Max(TpvUInt64(MinimumPressureWords),TpvUInt64(PressureRowWords)*aRevision.PressureRows);
 // The step shaders read the last word as their solve rows, see wsPressureRows. Only the
 // topology passes use it for the tile capacity.
 P.TileCapacity:=aRevision.PressureRows;
 if aStart then begin
  aRevision.Dry:=false;
  if (not assigned(aRevision.Scratch)) or (aRevision.Scratch.Size<(Words*4)) then begin
   // A new workspace holds no rest of the tick before, see RecordRestGate
   aRevision.RestWake:=true;
   //FreeAndNil(aRevision.Scratch);
   if assigned(aRevision.Scratch) and aRevision.PressureScratch then begin
    // Frames in flight may still read the outgrown workspace
    SetLength(aRevision.RetiredScratches,length(aRevision.RetiredScratches)+1);
    aRevision.RetiredScratches[length(aRevision.RetiredScratches)-1]:=aRevision.Scratch;
    aRevision.Scratch:=nil;
   end else begin
    FreeAndNil(aRevision.Scratch);
   end;
   aRevision.Scratch:=Buffer(Words,'Pressure scratch',false,true);
   aRevision.PressureScratch:=true;
   aRevision.LipOrder:=false;
  end;
 end;
 P.Scratch:=aRevision.Scratch.DeviceAddress;
 P.ScratchWords:=aRevision.Scratch.Size shr 2;
 // A new workspace, or one the topology passes have used before, holds no order of the lips and
 // no basins yet, see WS_LIP_ORDER and WS_BASINS
 if not aRevision.LipOrder then begin
  Barrier(aCommand);
  //aCommand.CmdFillBuffer(aRevision.Scratch.Handle,44*SizeOf(TpvUInt32),SizeOf(TpvUInt32),0);
  aCommand.CmdFillBuffer(aRevision.Scratch.Handle,44*SizeOf(TpvUInt32),2*SizeOf(TpvUInt32),0);
  aRevision.LipOrder:=true;
 end;
 Barrier(aCommand);
 *)
 if aStart then begin
  if assigned(aRevision.Working) then begin
   WaterMark(aTimer,aCommand,TpvWaterPass.Sources);
  end else begin
   WaterMark(aTimer,aCommand,TpvWaterPass.Step);
  end;
  Dispatch(aCommand,TShader.Step,P,0,1);
  if assigned(aRevision.Working) then begin
   WaterMark(aTimer,aCommand,TpvWaterPass.Activity);
   Dispatch(aCommand,TShader.Step,P,3,Max(TpvUInt32(1),aRevision.Layout.Header[10]));
   WaterMark(aTimer,aCommand,TpvWaterPass.Step);
   Dispatch(aCommand,TShader.Step,P,4,1);
   WaterMark(aTimer,aCommand,TpvWaterPass.IdleEdges);
   Dispatch(aCommand,TShader.Step,P,2,17,aRevision.Scratch);
   if Wide then begin
    WaterMark(aTimer,aCommand,TpvWaterPass.Step);
    Sweep(true);
   end;
  end;
 end;
 for Index:=0 to TpvInt32(aChunks)-1 do begin
  WaterMark(aTimer,aCommand,TpvWaterPass.PreparePressure);
  Dispatch(aCommand,TShader.PreparePressure,P,1,3,aRevision.Scratch);
  WaterMark(aTimer,aCommand,TpvWaterPass.BuildPressure);
  Dispatch(aCommand,TShader.BuildPressure,P,1,6,aRevision.Scratch);
  WaterMark(aTimer,aCommand,TpvWaterPass.Pressure);
  Dispatch(aCommand,TShader.Pressure,P,1,9,aRevision.Scratch);
  WaterMark(aTimer,aCommand,TpvWaterPass.FinishPressure);
  Dispatch(aCommand,TShader.FinishPressure,P,1,12,aRevision.Scratch);
  WaterMark(aTimer,aCommand,TpvWaterPass.Step);
  if Wide then begin
   Sweep(false);
  end else begin
   Dispatch(aCommand,TShader.Step,P,1,0,aRevision.Scratch);
  end;
 end;
 WaterMark(aTimer,aCommand);
 if not assigned(aRevision.Working) then begin
  RecordStatus(aCommand,aRevision);
 end;
 // The demand of the pressure workspace for GrowPressure, see WS_PRESSURE_REPORT
 // and of the falls for GrowLive, see WS_FALLS_REPORT, with the lengths of the lists of
 // the last round of the wide sweeps for the metrics, see WS_LIST_ROOMS
 //if not assigned(aRevision.PressureReport) then begin
 // aRevision.PressureReport:=Buffer(2,'Pressure report',true);
 //end;
 // and the chunks the tick has needed, see WS_CHUNKS_USED (word 11)
 //if not assigned(aRevision.PressureReport) then begin
 // aRevision.PressureReport:=Buffer(12,'Pressure report',true);
 //end;
 // and whether the tick rested (word 20) and what kept it from resting (word 21), see WS_REST_REPORT
 if (not assigned(aRevision.PressureReport)) or (aRevision.PressureReport.Size<(22*SizeOf(TpvUInt32))) then begin
  FreeAndNil(aRevision.PressureReport);
  aRevision.PressureReport:=Buffer(22,'Pressure report',true);
 end;
 Region.srcOffset:=32*SizeOf(TpvUInt32);
 Region.dstOffset:=0;
 //Region.size:=2*SizeOf(TpvUInt32);
 //Region.size:=12*SizeOf(TpvUInt32);
 Region.size:=22*SizeOf(TpvUInt32);
 aCommand.CmdCopyBuffer(aRevision.Scratch.Handle,aRevision.PressureReport.Handle,1,@Region);
 Barrier(aCommand);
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
begin
 aCommand.EndRecording;
 result:=SubmitRecorded(aCommand);
end;

function TpvScene3DPlanetWaterGPU.SubmitRecorded(const aCommand:TpvVulkanCommandBuffer):TpvUInt64;
var Info:TVkSubmitInfo;
    TimelineInfo:TVkTimelineSemaphoreSubmitInfo;
    Signal:TVkSemaphore;
    Command:TVkCommandBuffer;
    Stage:TVkPipelineStageFlags;
    Previous:TpvUInt64;
begin
 //aCommand.EndRecording;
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
 {$ifdef DEBUG}
 // Exercise the caller's normal exception path after recording, without
 // ever submitting a bad command or a signal to the device.
 if fRejectTestSubmit then begin
  fRejectTestSubmit:=false;
  raise EWaterTestSubmit.Create('Simulated water submit rejection');
 end;
 {$endif}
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
//procedure TpvScene3DPlanetWaterGPU.CheckStep(const aWater:TWater;const aSteps:TpvInt32);
procedure TpvScene3DPlanetWaterGPU.CheckStep(const aWater:TWater;const aSteps:TpvInt32;const aSeries:TStepCheck);
var Current:TRevision;
    Command:TpvVulkanCommandBuffer;
    Host:TpvVulkanBuffer;
    Series:TStepCheck;
    First,Stepped,Retrying,Repeated:Boolean;
    Words,Report:TWords;
    Tick,Chunks,Count:TpvInt32;
    Value:TpvUInt64;
begin
 //Host:=nil;
 //Current:=Import(aWater);
 Series:=aSeries;
 if not assigned(Series) then begin
  Series:=TStepCheck.Create;
 end;
 try
  First:=not assigned(Series.fCurrent);
  if First then begin
   Series.fSource:=aWater;
   Series.fCurrent:=Import(aWater);
   Current:=Series.fCurrent;
   Series.fHost:=Current.Data;
   Current.Data:=nil;
   Current.Data:=Buffer(Current.Layout.Size,'Step check');
   Current.Push.State:=Current.Data.DeviceAddress;
   // The state at the start of a tick, for its repetition with a grown pressure workspace
   Series.fStart:=Buffer(Current.Layout.Size,'Step check start');
   InitializePressure(Current);
  end else begin
   Current:=Series.fCurrent;
   if (Series.fSource<>aWater) or (Current.Number<>aWater.TopologyRevision) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Changed water topology inside a step comparison');
   end;
  end;
  Host:=Series.fHost;
  for Tick:=0 to aSteps-1 do begin
   Stepped:=false;
   Retrying:=false;
   repeat
    Repeated:=false;
    Chunks:=0;
    Count:=8;
    repeat
     // Consecutive ticks start on the actual device result of the previous
     // tick. Reuse the fixed dispatches only after their timeline wait.
     Command:=nil;
     try
      if not First and (Chunks=0) then begin
       if not assigned(Series.fRepeat) then begin
        Series.fRepeat:=TWaterCommand.Create(fCommandPool);
        Series.fRepeat.BeginRecording;
        RecordCopy(Series.fRepeat,Current.Data,Series.fStart);
        RecordStep(Series.fRepeat,Current,true,Count);
        RecordCopy(Series.fRepeat,Current.Data,Host);
        Series.fRepeat.EndRecording;
       end;
       Value:=SubmitRecorded(Series.fRepeat);
      end else begin
       Command:=BeginCommands;
       //if (Tick=0) and (Chunks=0) then begin
       //if First and (Chunks=0) then begin
       if First and (Chunks=0) and not Retrying then begin
        RecordCopy(Command,Host,Current.Data);
       end;
       if Chunks=0 then begin
        RecordCopy(Command,Current.Data,Series.fStart);
       end;
       RecordStep(Command,Current,Chunks=0,Count);
       RecordCopy(Command,Current.Data,Host);
       Value:=Submit(Command);
      end;
      try
       //if Chunks=0 then begin
       if not Stepped then begin
        Stepped:=true;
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
     Read(Current.PressureReport,Report);
     if (Words[0]=PressureSizeFault) and GrowPressure(Current,Report[0],Report[1],true) then begin
      // The tick did not fit into the pressure workspace: repeat it from its start with
      // the grown one. The CPU twin has computed this tick already.
      Command:=BeginCommands;
      try
       RecordCopy(Command,Series.fStart,Current.Data);
       Wait(Submit(Command));
      finally
       FreeAndNil(Command);
      end;
      FreeAndNil(Series.fRepeat);
      pvApplication.Log(LOG_INFO,'TpvScene3DPlanetWaterGPU.CheckStep',
                        'Water pressure workspace grown to '+IntToStr(Current.PressureRows)+' rows for '+IntToStr(Report[0])+
                        ' rows and '+IntToStr(Report[1])+' arcs, repeating tick '+IntToStr(Tick+1));
      Retrying:=true;
      Repeated:=true;
      break;
     end;
     if (Words[0]<>0) or (Words[48]=5) then begin
      raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water solve fault %.8x tick %d pass %d branch %d',
                                                   [Words[0],Tick+1,Words[50],Words[52]]);
     end;
     if (Words[48]<>4) and (Chunks>1048576) then begin
      raise EpvScene3DPlanetWaterStoreys.CreateFmt('Incomplete water tick %d stage %d pass %d',[Tick+1,Words[48],Words[50]]);
     end;
    until Words[48]=4;
   until not Repeated;
   //Command:=BeginCommands;
   //try
   // RecordCopy(Command,Current.Data,Host);
   // Wait(Submit(Command));
   //finally
   // FreeAndNil(Command);
   //end;
   First:=false;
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
  //FreeAndNil(Host);
  //FreeAndNil(Current);
  if not assigned(aSeries) then begin
   FreeAndNil(Series);
  end;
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

// The rest of the coupled simulation, see RecordRestGate: aTicks ticks of aWater behind the gate, beside
// the same ticks without it. The committed state of both is the same after every tick, bit for bit, and
// so is the working state but for its words of the rest. The host reports an event before the first
// tick and before the tick aTicks/2, a column in a computed surface tile is simulated before the tick
// aTicks/2+4; none of these ticks may rest. With aRestBy>0 a tick before aRestBy has to rest, and one
// again before aRestBy ticks after each of the two. The result is the number of ticks that rested.
function TpvScene3DPlanetWaterGPU.CheckRest(const aWater:TWater;const aTicks:TpvInt32;const aRestBy:TpvInt32):TpvInt32;
var Words,Gated,Reference:TWords;
    Revisions:array[0..1] of TRevision;
    Index,Tick,WakeTick,AwakeTick,LastBusy:TpvInt32;
    Command:TpvVulkanCommandBuffer;
    Rest,Wake:Boolean;
    One:TpvUInt32;

 function Ticked(const aRevision:TRevision;const aGate,aWake,aAwake:Boolean):Boolean;
 var Report:TWords;
 begin
  Command:=BeginCommands;
  try
   if aGate then begin
    if aAwake then begin
     // What the pass over the columns records for a column in a computed tile, see WS_REST_AWAKE
     One:=1;
     Barrier(Command);
     Command.CmdUpdateBuffer(aRevision.Working.Handle,42*SizeOf(TpvUInt32),SizeOf(One),@One);
    end;
    RecordRestGate(Command,aRevision,aWake,1,1);
   end;
   RecordStep(Command,aRevision,true,1);
   RecordCommit(Command,aRevision);
   Barrier(Command);
   Wait(Submit(Command));
  finally
   FreeAndNil(Command);
  end;
  result:=false;
  if aGate then begin
   Read(aRevision.PressureReport,Report);
   result:=(length(Report)>=21) and (Report[20]<>0);
  end;
 end;

begin
 result:=0;
 Words:=TState.Pack(aWater);
 Revisions[0]:=nil;
 Revisions[1]:=nil;
 try
  for Index:=0 to 1 do begin
   Revisions[Index]:=TRevision.Create;
   Move(Words[0],Revisions[Index].Layout.Header[0],SizeOf(Revisions[Index].Layout.Header));
   Revisions[Index].Layout.Size:=length(Words);
   Revisions[Index].Push.CountTexels:=Words[4];
   Revisions[Index].Data:=Upload(Words,'Rest check');
   Revisions[Index].Working:=Upload(Words,'Rest check working');
   Revisions[Index].Push.State:=Revisions[Index].Data.DeviceAddress;
   Revisions[Index].Status:=Buffer(TState.HeaderWords,'Rest check status',true);
  end;
  WakeTick:=aTicks div 2;
  AwakeTick:=WakeTick+4;
  LastBusy:=0;
  for Tick:=1 to aTicks do begin
   Wake:=(Tick=1) or (Tick=WakeTick);
   Rest:=Ticked(Revisions[0],true,Wake,Tick=AwakeTick);
   Ticked(Revisions[1],false,false,false);
   if (Tick=1) or (Tick=WakeTick) or (Tick=AwakeTick) then begin
    LastBusy:=Tick;
    if Rest then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water tick %d rested after an event',[Tick]);
    end;
   end;
   if Rest then begin
    inc(result);
   end else if (aRestBy>0) and (Tick>=(LastBusy+aRestBy)) then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water tick %d did not rest',[Tick]);
   end;
   Read(Revisions[0].Data,Gated);
   Read(Revisions[1].Data,Reference);
   if (Gated[0]<>0) or (length(Gated)<>length(Reference)) then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water rest check fault %.8x at tick %d',[Gated[0],Tick]);
   end;
   for Index:=0 to length(Gated)-1 do begin
    if Gated[Index]<>Reference[Index] then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Resting water tick %d, committed word %d: %.8x expected %.8x',
                                                  [Tick,Index,Gated[Index],Reference[Index]]);
    end;
   end;
   Read(Revisions[0].Working,Gated);
   Read(Revisions[1].Working,Reference);
   for Index:=0 to length(Gated)-1 do begin
    if ((Index<42) or (Index>45)) and (Gated[Index]<>Reference[Index]) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Resting water tick %d, working word %d: %.8x expected %.8x',
                                                  [Tick,Index,Gated[Index],Reference[Index]]);
    end;
   end;
  end;
 finally
  FreeAndNil(Revisions[1]);
  FreeAndNil(Revisions[0]);
 end;
end;

// One tick of the coupled step on aWater with the first two storeys linked into a cycle of the union find
// of the basins (see WS_GUARD_TEST_FLAG), in the dispatch schedule of a small or (aWide, debug builds only)
// of a large graph: the guard of the walk has to end the tick with its fault instead of hanging the queue.
// Returns the fault word of the working state.
function TpvScene3DPlanetWaterGPU.CheckGuard(const aWater:TWater;const aWide:Boolean):TpvUInt32;
var Words:TWords;
    Revision:TRevision;
    Command:TpvVulkanCommandBuffer;
    Attempt:TpvInt32;
begin
 result:=0;
 Words:=TState.Pack(aWater);
 if Words[5]<2 then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water guard check needs two storeys');
 end;
 Revision:=TRevision.Create;
 try
  Move(Words[0],Revision.Layout.Header[0],SizeOf(Revision.Layout.Header));
  Revision.Layout.Size:=length(Words);
  Revision.Push.CountTexels:=Words[4];
  if aWide then begin
   Revision.Push.Flags:=$40000000;
  end;
  Revision.Data:=Upload(Words,'Guard check');
  //Revision.Working:=Upload(Words,'Guard check working');
  // Uncoupled, so that the tick joins its basins whether or not its texels are awake
  Revision.Push.State:=Revision.Data.DeviceAddress;
  Revision.Status:=Buffer(TState.HeaderWords,'Guard check status',true);
  fGuardTest:=true;
  try
   for Attempt:=1 to 64 do begin
    Command:=BeginCommands;
    try
     RecordStep(Command,Revision,Attempt=1,8);
     Barrier(Command);
     Wait(Submit(Command));
    finally
     FreeAndNil(Command);
    end;
    //Read(Revision.Working,Words);
    Read(Revision.Status,Words);
    if (Words[0]<>0) or (Words[48]=4) then begin
     break;
    end;
   end;
  finally
   fGuardTest:=false;
  end;
  result:=Words[0];
  if (result and GuardFault)=0 then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water guard missed the broken link (fault %.8x, stage %d, wide %d)',
                                                [result,Words[48],Ord(aWide)]);
  end;
  if Words[48]=4 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Water tick with a broken link completed');
  end;
 finally
  FreeAndNil(Revision);
 end;
end;

// Two changes may reach the queue before either mesh is published. Exercise
// that order with wet geometry, then repeat with the host geometry provider.
procedure TpvScene3DPlanetWaterGPU.CheckPublication(const aPrevious,aFirst,aSecond:TWater;const aCPU:Boolean);
var Words:TWords;
    InitialFailures:TpvUInt32;
    Submitted,Expected:TpvUInt64;
    Caught:Boolean;
    Attempt:TpvInt32;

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

 //procedure Stage(const aBefore,aAfter:TWater;const aNumber:TpvUInt64);
 //procedure Stage(const aBefore,aAfter:TWater;const aNumber:TpvUInt64;const aDiscard:Boolean=false);
 // A planned revision reserves its state as the volume producer does, see PlanState. A limit
 // narrows the bytes of a single buffer while it is confirmed.
 procedure Stage(const aBefore,aAfter:TWater;const aNumber:TpvUInt64;const aDiscard:Boolean=false;
                 const aPlanned:Boolean=false;const aLimit:TpvUInt64=0);
 var Texels,Marks,Extract,Mirror:TWords;
     Limits:TState.TLimits;
     Prior,Item:TRevision;
     Index,Slot:TpvInt32;
     Offset:TpvUInt32;
     Command:TpvVulkanCommandBuffer;
     Status:TWords;
 begin
  TState.ExplicitLayers(aBefore,aAfter,Texels,Marks,Extract);
  Prior:=Predecessor(aBefore.Resolution);
  Limits.Texels:=aAfter.CountTexels;
  Limits.Storeys:=aAfter.CountStoreys;
  Limits.Edges:=aAfter.CountEdges;
  Limits.BoundAmounts:=aBefore.CountStoreys+aBefore.CountBoundAmounts+aAfter.CountStoreys;
  Limits.Pumps:=aBefore.CountPumps;
  Limits.Falls:=aAfter.CountEdges;
  //Item:=Allocate(Prior,Texels,Marks,Limits,0,4,true);
  if aPlanned then begin
   Limits.BoundAmounts:=0;
   Item:=BeginExtraction(Prior,Texels,Marks,Limits.Storeys,0,4,true,aCPU and not aDiscard);
   Item.PlanState(Limits);
  end else begin
   Item:=Allocate(Prior,Texels,Marks,Limits,0,4,true);
  end;
  try
   Mirror:=nil;
   //if aCPU then begin
   if aCPU and not aDiscard then begin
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
   if aDiscard then begin
    // The device finished the provisional geometry but the producer
    // cannot confirm the batch. Retire its blocks before dropping it.
    SubmitGeometry(Prior,Item);
    Wait(Item.LastReader);
    Read(Item.Status,Status);
    if (Status[0]<>0) or (Status[47]<>1) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Unconfirmed water geometry did not reach the provisional stage');
    end;
    FreeAndNil(Item.Command);
    Command:=BeginCommands;
    try
     RecordRelease(Command,Item);
     RecordStatus(Command,Item);
     Wait(Submit(Command));
    finally
     FreeAndNil(Command);
    end;
    Read(Item.Status,Status);
    if (Status[0]<>0) or (Status[47]<>3) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Unconfirmed water geometry did not retire');
    end;
    exit;
   end;
   //Confirm(Item,Mirror);
   fCapacityLimit:=aLimit;
   try
    Confirm(Item,Mirror);
   finally
    fCapacityLimit:=0;
   end;
   if aNumber<>0 then begin
    PublishWith(aNumber);
   end;
  finally
   FreeAndNil(Item);
  end;
 end;

 {$ifdef DEBUG}
 procedure RejectSubmission(const aTransfer:Boolean);
 var Before:TpvUInt64;
     Caught:Boolean;
 begin
  Before:=fSubmitted;
  Caught:=false;
  fRejectTestSubmit:=true;
  try
   try
    if aTransfer then begin
     Advance(17);
    end else begin
     Stage(aPrevious,aFirst,17);
    end;
   except
    on E:EWaterTestSubmit do begin
     Caught:=true;
    end;
   end;
  finally
   fRejectTestSubmit:=false;
  end;
  if not Caught or (fSubmitted<>Before) or (Completed<>Before) or
     (fLive.Number<>aPrevious.TopologyRevision) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Rejected water submit changed the timeline or live revision');
  end;
  if aTransfer then begin
   if not assigned(fFirst) or not fFirst.Prepared or fFirst.Applying or assigned(fFirst.Command) or
      not assigned(fFirst.Next) or fFirst.Next.Applying then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Rejected transfer cannot retry in order');
   end;
  end else if not Idle or assigned(fLast) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Rejected water geometry reached the publication queue');
  end;
 end;
 {$endif}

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

 procedure CheckIdleStep;
 var Water:TWater;
     Layer:TWater.TLayer;
     Seed,Actual:TWords;
     X,Offset,Outlet,Probe,ProbeAmount:TpvInt32;

  function Column(const aX,aY:TpvInt32):TpvInt32;
  begin
   result:=Seed[16]+(Water.Storeys[Water.StoreyOf(aX,aY,0)].Texel*TState.Strides[0]);
  end;

  procedure SeedHistory;
  var I,J,Edge:TpvInt32;
  begin
   Seed[9]:=1;
   for I:=49 to 63 do begin
    Seed[I]:=I;
   end;
   for I:=0 to TpvInt32(Seed[6])-1 do begin
    Edge:=Seed[18]+(I*TState.Strides[2]);
    for J:=6 to 17 do begin
     Seed[Edge+J]:=J;
    end;
    Seed[Edge+14]:=$80000000;
    Seed[Edge+15]:=1;
   end;
  end;

  procedure Run(const aInput:TWords;out aResult:TWords);
  var Item:TRevision;
      Command:TpvVulkanCommandBuffer;
      Scratch:TWords;
      Index:TpvInt32;
  begin
   Item:=TRevision.Create;
   try
    Move(aInput[0],Item.Layout.Header[0],SizeOf(Item.Layout.Header));
    Item.Layout.Size:=length(aInput);
    Item.Push.CountTexels:=aInput[4];
    Item.Working:=Upload(aInput,'Coupled step check');
    //Item.Status:=Buffer(15,'Coupled command check',true);
    Item.Status:=Buffer(22,'Coupled command check',true);
    Command:=BeginCommands;
    try
     // No indirect commands are valid in a newly allocated continuation fixture.
     RecordStep(Command,Item,true,0);
     //if aInput[48]<>2 then begin
     RecordCopy(Command,Item.Scratch,Item.Status);
     //end;
     Wait(Submit(Command));
     Read(Item.Working,aResult);
     Read(Item.Status,Scratch);
     if (aInput[48]=2) and ((Scratch[17] or Scratch[18] or Scratch[19])<>0) then begin
      raise EpvScene3DPlanetWaterStoreys.Create('Pending pressure requested an idle edge dispatch');
     end;
     if aInput[48]<>2 then begin
      //Read(Item.Status,Scratch);
      for Index:=0 to 14 do begin
       if Scratch[Index]<>0 then begin
        raise EpvScene3DPlanetWaterStoreys.Create('An idle water step requested a continuation');
       end;
      end;
     end;
    finally
     FreeAndNil(Command);
    end;
   finally
    FreeAndNil(Item);
   end;
  end;

  procedure CompareStep;
  var Reference:TWords;
      Index:TpvInt32;
  begin
   Run(Seed,Actual);
   // A wet, isolated open room forces an ordinary solve without changing
   // any of the other rooms, transfers, source decisions or diagnostics.
   Seed[Probe+8]:=Seed[Probe+8] or 128;
   Seed[ProbeAmount]:=1;
   Run(Seed,Reference);
   Seed[Probe+8]:=Seed[Probe+8] and (not TpvUInt32(128));
   Seed[ProbeAmount]:=0;
   Reference[Probe+8]:=Seed[Probe+8];
   Reference[ProbeAmount]:=0;
   if (Actual[0]<>0) or (Actual[48]<>4) or (Actual[9]<>0) or (Actual[51]<>1) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Unexpected idle water step status');
   end;
   for Index:=0 to length(Actual)-1 do begin
    if Actual[Index]<>Reference[Index] then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Idle step word %d: %.8x expected %.8x',
                                                  [Index,Actual[Index],Reference[Index]]);
    end;
   end;
  end;

  procedure CheckBoundaryTransfer(const aStacked:Boolean);
  var Field:TWater;
      Lower,Upper:TWater.TLayer;
      Input,Output:TWords;
      I,Receiver,Donor,Managed,Smooth:TpvInt32;
  begin
   Field:=TWater.Create(128);
   try
    // Alternate disjoint intervals so the CPU sees exactly the one active
    // edge. With two layers in the first 64 texels the wet room is the
    // first room beyond the two workgroups dispatched for the texels.
    for I:=1 to 68+Ord(aStacked) do begin
     Lower.Bottom:=(I and 1)*2048;
     Lower.Ceiling:=Lower.Bottom+1024;
     Upper.Bottom:=Lower.Bottom+4096;
     Upper.Ceiling:=Upper.Bottom+1024;
     if (I=64) or (I=65) then begin
      Upper.Bottom:=8192;
      if I=64 then begin
       Upper.Ceiling:=Upper.Bottom+1024;
      end else begin
       Upper.Ceiling:=TWater.HeightOpen;
      end;
     end;
     if aStacked and (I<=64) then begin
      Field.MarkTexel(I,24,[Lower,Upper],2);
     end else begin
      Field.MarkTexel(I,24,[Upper],1);
     end;
    end;
    Field.ApplyTopology;
    Receiver:=Field.StoreyOf(64,24,Ord(aStacked));
    Donor:=Field.StoreyOf(65,24,0);
    if (Field.CountEdges<>1) or (Donor<>(64+(64*Ord(aStacked)))) or
       (Field.Edges[0].StoreyA<>Receiver) or (Field.Edges[0].StoreyB<>Donor) or
       (Field.Edges[0].Conductance<>41) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Invalid cross-group water edge');
    end;
    Field.SetAmount(Donor,100);
    Field.Storeys[Donor].Warm:=100;
    Field.Edges[0].FlowBA:=32;
    Input:=TState.Pack(Field);
    Managed:=Input[16]+(Field.TexelSlot(64,24)*TState.Strides[0])+8;
    Smooth:=Input[16]+(Field.TexelSlot(65,24)*TState.Strides[0])+8;
    Input[Managed]:=Input[Managed] or 128;
    Input[Smooth]:=Input[Smooth] or 130;
    Run(Input,Output);
    Field.Step;
    if (Output[48]<>4) or (Output[Managed]<>Input[Managed]) or (Output[Smooth]<>Input[Smooth]) or
       (Field.Storeys[Receiver].Amount<>31) or (Field.Storeys[Donor].Amount<>69) or
       (Field.Edges[0].TransferBA<>31) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Invalid surface loan transfer from room %d',[Donor]);
    end;
    TState.Compare(Field,Output,false);
   finally
    FreeAndNil(Field);
   end;
  end;

  //procedure CheckLargeStep(const aPressure:Boolean);
  // With aQuiet the field holds as many dry pairs far from the wet ones, which the wide
  // sweeps leave out of their lists of live storeys and edges. With aRound (and aPressure)
  // it holds rows of three storeys apart from them: a flooded one under pressure beside two
  // dry low ones. The first dry storey fills up and turns pressurized within the tick, so
  // that a new round rebuilds the lists with the second one, the neighbor of the first.
  procedure CheckLargeStep(const aPressure,aQuiet:Boolean;const aRound:Boolean=false);
  const Pairs=194;
        Rows=16;
  var Field:TWater;
      Left,Right,Shallow:TWater.TLayer;
      Filled:Boolean;
      RoundLists:TpvUInt32;
      Input,Local,Parallel,Paused:TWords;
      Items:array[0..1] of TRevision;
      I,J,TX,TY,Source,Target:TpvInt32;
      Lists:TWords;

   // The scratch header of the wide variant with the lengths of its lists in words 35 and 36
   procedure ReadLists;
   var Host:TpvVulkanBuffer;
       Command:TpvVulkanCommandBuffer;
       Region:TVkBufferCopy;
   begin
    Host:=Buffer(64,'Water sweep lists',true);
    try
     Command:=BeginCommands;
     try
      Region.srcOffset:=0;
      Region.dstOffset:=0;
      Region.size:=64*SizeOf(TpvUInt32);
      Command.CmdCopyBuffer(Items[1].Scratch.Handle,Host.Handle,1,@Region);
      Barrier(Command);
      Wait(Submit(Command));
     finally
      FreeAndNil(Command);
     end;
     Read(Host,Lists);
    finally
     FreeAndNil(Host);
    end;
   end;

   procedure CompareChunk(const aCount:TpvUInt32);
   var Command:TpvVulkanCommandBuffer;
       Variant,WordIndex:TpvInt32;
   begin
    Command:=BeginCommands;
    try
     for Variant:=0 to 1 do begin
      RecordStep(Command,Items[Variant],true,aCount);
     end;
     Wait(Submit(Command));
     Read(Items[0].Working,Local);
     Read(Items[1].Working,Parallel);
     if (Local[0]<>0) or (Parallel[0]<>0) then begin
      raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water sweep faults %.8x and %.8x',[Local[0],Parallel[0]]);
     end;
     for WordIndex:=0 to length(Local)-1 do begin
      if Local[WordIndex]<>Parallel[WordIndex] then begin
       //raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water sweep word %d: %.8x expected %.8x',
       //                                             [WordIndex,Parallel[WordIndex],Local[WordIndex]]);
       ReadLists;
       raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water sweep word %d: %.8x expected %.8x (lists of %d storeys and %d edges of %d and %d, chunk %d)',
                                                    [WordIndex,Parallel[WordIndex],Local[WordIndex],Lists[35],Lists[36],
                                                     Local[5],Local[6],aCount]);
      end;
     end;
    finally
     FreeAndNil(Command);
    end;
   end;

  begin
   Items[0]:=nil;
   Items[1]:=nil;
   Field:=TWater.Create(128);
   try
    Left.Bottom:=0;
    Right.Bottom:=0;
    if aPressure then begin
     Left.Ceiling:=1024;
     Right.Ceiling:=1024;
    end else begin
     Left.Bottom:=TWater.UnitsPerMeter;
     Left.Ceiling:=TWater.HeightOpen;
     Right.Ceiling:=TWater.HeightOpen;
    end;
    for I:=0 to Pairs-1 do begin
     TX:=4+((I mod 32)*3);
     TY:=4+((I div 32)*2);
     Field.MarkTexel(TX,TY,[Left],1);
     Field.MarkTexel(TX+1,TY,[Right],1);
     if aQuiet then begin
      Field.MarkTexel(TX,TY+64,[Left],1);
      Field.MarkTexel(TX+1,TY+64,[Right],1);
     end;
    end;
    if aRound then begin
     Shallow.Bottom:=0;
     Shallow.Ceiling:=64;
     for I:=0 to Rows-1 do begin
      TX:=4+(I*6);
      Field.MarkTexel(TX,100,[Left],1);
      Field.MarkTexel(TX+1,100,[Shallow],1);
      Field.MarkTexel(TX+2,100,[Shallow],1);
     end;
    end;
    Field.ApplyTopology;
    if aRound then begin
     for I:=0 to Rows-1 do begin
      Source:=Field.StoreyOf(4+(I*6),100,0);
      Field.SetAmount(Source,200000);
      Field.SetPressurized(Source,true);
     end;
    end;
    for I:=0 to Pairs-1 do begin
     TX:=4+((I mod 32)*3);
     TY:=4+((I div 32)*2);
     Source:=Field.StoreyOf(TX,TY,0);
     Target:=Field.StoreyOf(TX+1,TY,0);
     if aPressure then begin
      Field.SetAmount(Source,2000);
      Field.SetAmount(Target,1100);
      Field.SetPressurized(Source,true);
      Field.SetPressurized(Target,true);
     end else if (I and 1)=0 then begin
      // The first sixteen rejections must leave the cursor in this tick.
      Field.SetAmount(Source,Field.StoreyCapacity(Source));
      Field.SetAmount(Target,Field.StoreyCapacity(Target));
     end else begin
      // These falls must retain edge order across workgroup boundaries.
      Field.SetAmount(Source,TWater.UnitsPerMeter div 4);
     end;
    end;
    Input:=TState.Pack(Field);
    for I:=0 to Field.CountTexels-1 do begin
     J:=Input[16]+(I*TState.Strides[0])+8;
     Input[J]:=Input[J] or 128;
    end;
    for I:=0 to 1 do begin
     Items[I]:=TRevision.Create;
     Move(Input[0],Items[I].Layout.Header[0],SizeOf(Items[I].Layout.Header));
     Items[I].Layout.Size:=length(Input);
     Items[I].Push.CountTexels:=Input[4];
     Items[I].Push.Flags:=TpvUInt32(I) shl 30;
     Items[I].Working:=Upload(Input,'Water sweep comparison');
    end;
    CompareChunk(0);
    if Local[48]<>(1+Ord(aPressure)) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Missing water continuation at stage %d',[Local[48]]);
    end;
    // The lists of the first round
    ReadLists;
    RoundLists:=Lists[35];
    if aQuiet then begin
     // The dry pairs and their edges stay out of the lists (all but storey zero and its edge)
     if ((Lists[35]+(Pairs-1))>Local[5]) or ((Lists[36]+(Pairs-1))>Local[6]) or (Lists[35]=0) or (Lists[36]=0) then begin
      raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water sweep lists of %d storeys and %d edges of %d and %d',
                                                   [Lists[35],Lists[36],Local[5],Local[6]]);
     end;
    end;
    Paused:=Copy(Local,0,length(Local));
    CompareChunk(0);
    if not CompareMem(@Paused[0],@Local[0],length(Local)*SizeOf(TpvUInt32)) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('An empty pressure budget advanced the water step');
    end;
    CompareChunk(1);
    if Local[48]<>4 then begin
     CompareChunk(8);
    end;
    if (Local[48]<>4) or ((not aPressure) and (Local[9]<>(Pairs div 2))) then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Incomplete water sweep at stage %d with %d falls',[Local[48],Local[9]]);
    end;
    Field.Step;
    TState.Compare(Field,Parallel,false);
    if aRound then begin
     // The tick took a second round, whose lists hold the second dry storey of each row in
     // addition. It receives no water in this tick, since the first one had none to pass on.
     ReadLists;
     Filled:=true;
     for I:=0 to Rows-1 do begin
      Target:=Field.StoreyOf(4+(I*6)+2,100,0);
      if Field.Storeys[Target].Amount<>0 then begin
       Filled:=false;
      end;
     end;
     if (Local[49]<2) or (Lists[35]<(RoundLists+Rows)) or not Filled then begin
      raise EpvScene3DPlanetWaterStoreys.CreateFmt('No water sweep round within the tick (%d rounds, lists of %d storeys after %d, dry beyond: %s)',
                                                   [Local[49],Lists[35],RoundLists,BoolToStr(Filled,true)]);
     end;
    end;
    if aQuiet then begin
     // Further ticks of one chunk each, which resume the tick in progress like the game
     // does, against the local sweeps after every chunk and the CPU twin after every tick
     for I:=1 to 3 do begin
      J:=0;
      repeat
       CompareChunk(1);
       inc(J);
      until (Local[48]=4) or (J>=64);
      if Local[48]<>4 then begin
       raise EpvScene3DPlanetWaterStoreys.CreateFmt('Incomplete water sweep at stage %d in tick %d',[Local[48],I+1]);
      end;
      Field.Step;
      TState.Compare(Field,Parallel,false);
     end;
    end;
   finally
    FreeAndNil(Items[1]);
    FreeAndNil(Items[0]);
    FreeAndNil(Field);
   end;
  end;

  procedure CheckPressureContinuation;
  const Chunks=8;
  var Field:TWater;
      Room:TWater.TLayer;
      Input,Split,Whole:TWords;
      Pump:TpvInt32;

   procedure Play(const aSplit:Boolean;out aOutput:TWords);
   var Item:TRevision;
       Scratch,Paused:TWords;
       Address:TVkDeviceAddress;

    procedure AdvanceStep(const aWake:Boolean;const aChunks:TpvUInt32);
    var Command:TpvVulkanCommandBuffer;
        I,At,Flags:TpvUInt32;
    begin
     Command:=BeginCommands;
     try
      if aWake then begin
       for I:=0 to 1 do begin
        At:=Input[16]+(I*TState.Strides[0])+8;
        Flags:=Input[At] or 128;
        Command.CmdUpdateBuffer(Item.Working.Handle,At*SizeOf(TpvUInt32),SizeOf(Flags),@Flags);
       end;
      end;
      // The coupled caller enters phase zero even on a continuation.
      RecordStep(Command,Item,true,aChunks);
      RecordCopy(Command,Item.Scratch,Item.Status);
      Wait(Submit(Command));
      Read(Item.Working,aOutput);
      Read(Item.Status,Scratch);
      if aOutput[0]<>0 then begin
       raise EpvScene3DPlanetWaterStoreys.CreateFmt('Coupled pressure fault %.8x',[aOutput[0]]);
      end;
     finally
      FreeAndNil(Command);
     end;
    end;

   begin
    Item:=TRevision.Create;
    try
     Move(Input[0],Item.Layout.Header[0],SizeOf(Item.Layout.Header));
     Item.Layout.Size:=length(Input);
     Item.Push.CountTexels:=Input[4];
     Item.Working:=Upload(Input,'Pressure continuation check');
     Item.Status:=Buffer(22,'Pressure command check',true);
     if aSplit then begin
      AdvanceStep(false,0);
      Address:=Item.Scratch.DeviceAddress;
      if (aOutput[48]<>4) or (aOutput[Input[20]+7]<>17) or
         (Scratch[17]<>1) or (Scratch[18]<>1) or (Scratch[19]<>1) or (Scratch[21]<>0) then begin
       raise EpvScene3DPlanetWaterStoreys.Create('Missing sleeping edge dispatch before pressure');
      end;
      AdvanceStep(true,0);
      if (aOutput[48]<>2) or (aOutput[53]<>2) or (aOutput[Input[20]+7]<>3) or
         (aOutput[Input[17]+3]<>1997) or (aOutput[Input[17]+TState.Strides[1]+3]<>1117) or
         (Scratch[3]<>1) or (Scratch[4]<>1) or (Scratch[5]<>1) or (Scratch[21]<>3) or
         ((Scratch[17] or Scratch[18] or Scratch[19])<>0) then begin
       raise EpvScene3DPlanetWaterStoreys.Create('Woken pressure did not replace the idle dispatch');
      end;
      Paused:=Copy(aOutput,0,length(aOutput));
      AdvanceStep(false,0);
      if not CompareMem(@Paused[0],@aOutput[0],length(Paused)*SizeOf(TpvUInt32)) or
         (Scratch[3]<>1) or (Scratch[4]<>1) or (Scratch[5]<>1) or
         ((Scratch[17] or Scratch[18] or Scratch[19])<>0) then begin
       raise EpvScene3DPlanetWaterStoreys.Create('Pressure continuation repeated its sources or lost its dispatch');
      end;
      AdvanceStep(false,Chunks);
      if Item.Scratch.DeviceAddress<>Address then begin
       raise EpvScene3DPlanetWaterStoreys.Create('Pressure continuation replaced its scratch');
      end;
     end else begin
      AdvanceStep(true,Chunks);
     end;
     if (aOutput[48]<>4) or (aOutput[Input[20]+7]<>3) or
        ((Scratch[17] or Scratch[18] or Scratch[19])<>0) then begin
      raise EpvScene3DPlanetWaterStoreys.Create('Incomplete coupled pressure tick');
     end;
    finally
     FreeAndNil(Item);
    end;
   end;

  begin
   Field:=TWater.Create(128);
   try
    Room.Bottom:=0;
    Room.Ceiling:=1024;
    Field.MarkTexel(64,24,[Room],1);
    Field.MarkTexel(65,24,[Room],1);
    Field.ApplyTopology;
    Field.SetAmount(0,2000);
    Field.SetAmount(1,1100);
    Field.SetPressurized(0,true);
    Field.SetPressurized(1,true);
    Pump:=Field.AddPump(64,24,0,65,24,0,3);
    Field.Pumps[Pump].InTransit:=17;
    Input:=TState.Pack(Field);
    Play(true,Split);
    Play(false,Whole);
    if not CompareMem(@Split[0],@Whole[0],length(Whole)*SizeOf(TpvUInt32)) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Coupled pressure changed across submissions');
    end;
    Field.Step;
    if (Field.Edges[0].Kind<>TWater.TEdgeKind.Pressure) or (Field.Edges[0].TransferAB<=0) or
       (Field.Pumps[Pump].InTransit<>3) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Missing pressure flow or pump intake in the reference tick');
    end;
    TState.Compare(Field,Split,false);
   finally
    FreeAndNil(Field);
   end;
  end;

 begin
  Water:=TWater.Create(128);
  try
   Layer.Bottom:=0;
   Layer.Ceiling:=1024;
   for X:=1 to 68 do begin
    Water.MarkTexel(X,24,[Layer],1);
   end;
   Layer.Ceiling:=TWater.HeightOpen;
   for X:=1 to 3 do begin
    Water.MarkTexel(X*10,80,[Layer],1);
   end;
   Water.ApplyTopology;
   for X:=1 to 2 do begin
    Water.SetAmount(Water.StoreyOf(X*10,80,0),100);
    Water.RemoveTexel(X*10,80);
   end;
   Water.ApplyTopology;
   Water.AddPump(1,24,0,67,24,0,3);
   Seed:=TState.Pack(Water);
   if (Seed[7]<>2) or (Seed[6]<65) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Invalid idle water fixture');
   end;
   Probe:=Column(30,80);
   ProbeAmount:=Seed[17]+(Water.StoreyOf(30,80,0)*TState.Strides[1])+3;
   Outlet:=Seed[17]+(Water.StoreyOf(67,24,0)*TState.Strides[1]);
   Offset:=Seed[17]+(Water.StoreyOf(1,24,0)*TState.Strides[1]);
   Seed[Offset+3]:=1024;
   Seed[Offset+5]:=3;
   Seed[Offset+6]:=123;
   Seed[Seed[19]+3]:=0;
   Seed[Seed[19]+5]:=Seed[Column(67,24)];
   Seed[Seed[20]+7]:=17;
   SeedHistory;
   Seed[48]:=2;
   Run(Seed,Actual);
   if not CompareMem(@Seed[0],@Actual[0],length(Seed)*SizeOf(TpvUInt32)) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Sleeping mask disturbed a pending pressure solve');
   end;
   Seed[48]:=4;
   Seed[0]:=1;
   Run(Seed,Actual);
   if (Actual[48]<>5) or (Actual[0]<>1) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Sleeping mask concealed an input fault');
   end;
   Seed[0]:=0;
   CompareStep;
   if (Actual[7]<>1) or (Actual[Actual[20]+7]<>17) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Sleeping graph lost bound water or a pump delivery');
   end;
   Seed:=Copy(Actual,0,length(Actual));
   CompareStep;
   Seed[Column(67,24)+8]:=128;
   CompareStep;
   if (Actual[Outlet+3]<>117) or (Actual[7]<>0) or (Actual[Actual[20]+7]<>0) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Woken room did not receive pump and bound water');
   end;
   // Dry free edges must keep their reference even next to smooth pairs or walls.
   Seed:=TState.Pack(Water);
   Seed[7]:=0;
   SeedHistory;
   for X:=1 to 68 do begin
    Seed[Column(X,24)+8]:=128;
   end;
   CompareStep;
   Seed[Column(64,24)+8]:=130;
   Seed[Column(65,24)+8]:=130;
   Seed[Column(66,24)+8]:=0;
   CompareStep;
   // An imposed driving head must be consumed by the ordinary finish pass.
   Seed[Outlet+5]:=64;
   CompareStep;
   if Actual[Outlet+5]<>0 then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Dry room retained its displacement');
   end;
   // Nonzero surface loans still need source processing near a sleeping volume.
   Seed:=TState.Pack(Water);
   Seed[7]:=0;
   SeedHistory;
   for X:=67 to 68 do begin
    Seed[Column(X,24)+8]:=130;
    Offset:=Seed[17]+(Water.StoreyOf(X,24,0)*TState.Strides[1]);
    Seed[Offset+2]:=TWater.HeightOpen;
    Seed[Offset+3]:=100;
    Seed[Offset+6]:=100;
   end;
   Seed[Seed[20]+7]:=17;
   CompareStep;
   if (Actual[Outlet+3]<>117) or (Actual[Outlet+6]<>100) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Surface loan or pump changed beside a sleeping volume');
   end;
   // The dry managed pair and the wet surface pair vote from different
   // workgroups. The managed edge must stay free even when both pairs rest.
   Seed[Column(1,24)+8]:=128;
   Seed[Column(2,24)+8]:=128;
   CompareStep;
   Offset:=Actual[17]+(Water.StoreyOf(1,24,0)*TState.Strides[1]);
   Offset:=Actual[18]+(Actual[Actual[22]+Actual[Offset+8]]*TState.Strides[2]);
   if Actual[Offset+14]<>0 then begin
    raise EpvScene3DPlanetWaterStoreys.Create('A surface loan closed a distant free edge');
   end;
   CheckBoundaryTransfer(false);
   CheckBoundaryTransfer(true);
   CheckPressureContinuation;
   //CheckLargeStep(false);
   //CheckLargeStep(true);
   CheckLargeStep(false,false);
   CheckLargeStep(true,false);
   CheckLargeStep(false,true);
   CheckLargeStep(true,true);
   CheckLargeStep(true,false,true);
  finally
   FreeAndNil(Water);
  end;
 end;

 procedure CheckBakedArea;
 const Resolution=32;
       Key=(11*Resolution)+8;
 var Before,Extracted,Expected:TWater;
     Metric:TWords;

  procedure Fill(const aWater:TWater;const aArea:TpvUInt32;const aLower:Boolean);
  var Layer:TWater.TLayer;
  begin
   Layer.Bottom:=0;
   Layer.Ceiling:=256;
   aWater.MarkTexel(8,11,[Layer],1);
   aWater.ApplyTopology;
   aWater.SetAmount(0,100);
   if aLower then begin
    Layer.Ceiling:=160;
    aWater.MarkTexel(8,11,[Layer],1,aArea);
    aWater.ApplyTopology;
   end;
  end;

 begin
  Before:=TWater.Create(Resolution);
  Extracted:=nil;
  Expected:=nil;
  try
   Extracted:=TWater.Create(Resolution);
   Expected:=TWater.Create(Resolution);
   Fill(Before,TWater.AreaOne,false);
   Fill(Extracted,TWater.AreaOne,true);
   Fill(Expected,TWater.AreaOne div 2,true);
   if Extracted.Storeys[0].Pressurized or not Expected.Storeys[0].Pressurized then begin
    raise EpvScene3DPlanetWaterStoreys.Create('The baked area must change the pressure decision');
   end;
   fLive:=Import(Before);
   fMetricPending:=true;
   Stage(Before,Extracted,21);
   Wait(fSubmitted);
   Advance(21);
   if not assigned(fFirst) or fFirst.Applying then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Water transfer used an unsubmitted metric');
   end;
   Metric:=nil;
   SetLength(Metric,Resolution*Resolution*5);
   Metric[Key*5]:=$3f000000; // 0.5 in the baked field
   fMetricMap:=Upload(Metric,'Water area check');
   fMetricPending:=false;
   UntilRevision(21,Expected);
   ReleaseLive;
  finally
   fMetricPending:=false;
   FreeAndNil(fMetricMap);
   FreeAndNil(Expected);
   FreeAndNil(Extracted);
   FreeAndNil(Before);
  end;
 end;

begin
 if assigned(fLive) or not Idle then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Publication check needs a separate water queue');
 end;
 InitialFailures:=fFailures;
 fLive:=Import(aPrevious);
 {$ifdef DEBUG}
 if aCPU then begin
  // The replacement is built from the host mirror, still against the
  // same last confirmed state, even after a completed GPU preparation.
  Stage(aPrevious,aFirst,0,true);
 end else begin
  RejectSubmission(false);
 end;
 if not Idle or not DownloadLive(Words) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Discarded water geometry left a pending transaction');
 end;
 TState.Compare(aPrevious,Words,false);
 {$endif}
 Stage(aPrevious,aFirst,17);
 Stage(aFirst,aSecond,18);
 UntilRevision(16,aPrevious);
 {$ifdef DEBUG}
 if not aCPU then begin
  RejectSubmission(true);
  UntilRevision(16,aPrevious);
 end;
 {$endif}
 if aCPU then begin
  // Both meshes are ready. Simulate an incomplete first transfer even on
  // devices that normally finish it before the next poll. The second may
  // only consume the first after its surface water has been adopted.
  Advance(17);
  if not assigned(fFirst) or not fFirst.Applying or not assigned(fFirst.Next) or fFirst.Next.Applying then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Unexpected initial publication order');
  end;
  fCoupled:=true;
  try
   fFirst.LastReader:=High(TpvUInt64);
   Advance(18);
   if fFirst.Next.Applying then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Water transfer passed an unconfirmed surface adoption');
   end;
  finally
   fFirst.LastReader:=fSubmitted;
   fCoupled:=false;
  end;
 end;
 UntilRevision(17,aFirst);
 UntilRevision(18,aSecond);
 if (fFailures<>InitialFailures) or not Idle then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water publication check needed a retry');
 end;
 // Force relocation of the pump, fall and adjacency arrays without
 // changing the mesh marker, the revision, or one bit of live water.
 GrowLive(fLive.Layout.Header[13]+3,fLive.Layout.Header[14]+2);
 UntilRevision(18,aSecond);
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
 // Planned states as the volume producer reserves them. Both revisions reach the queue before
 // either mesh is published. The second waits for the checked transfer of the first and then
 // reserves the bound amounts of that one transfer, not the reserve of the first again.
 fLive:=Import(aPrevious);
 Stage(aPrevious,aFirst,0,false,true);
 Stage(aFirst,aSecond,0,false,true);
 if (not assigned(fFirst)) or fFirst.NeedsState or (not assigned(fFirst.Next)) or (not fFirst.Next.NeedsState) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('A planned water state did not wait for the transfer of its wet predecessor');
 end;
 PublishWith(21);
 UntilRevision(21,aSecond);
 Expected:=TpvUInt64(aFirst.CountBoundAmounts)+aFirst.CountStoreys+aSecond.CountStoreys;
 if fLive.Layout.Header[13]<>Expected then begin
  raise EpvScene3DPlanetWaterStoreys.CreateFmt('Planned water state reserved %d bound amounts, %d expected',
                                               [fLive.Layout.Header[13],Expected]);
 end;
 ReleaseLive;
 // A planned state which does not fit is not queued, and nothing of it reaches the device or
 // the live water. The next revision is sized from the live state again and fits.
 fLive:=Import(aPrevious);
 Submitted:=fSubmitted;
 Caught:=false;
 try
  Stage(aPrevious,aFirst,22,false,true,TState.HeaderWords*SizeOf(TpvUInt32));
 except
  on E:EpvScene3DPlanetWaterCapacity do begin
   Caught:=true;
  end;
 end;
 if (not Caught) or (not Idle) or assigned(fLast) or (fSubmitted<>Submitted) or (fLive.Number<>aPrevious.TopologyRevision) or
    (not DownloadLive(Words)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('A water state which did not fit reached the queue or the live water');
 end;
 TState.Compare(aPrevious,Words,false);
 Stage(aPrevious,aFirst,22,false,true);
 UntilRevision(22,aFirst);
 // A queued planned state which cannot be reserved any more, once its wet predecessor has been
 // checked, is given up with all after it. The live water stays exactly as transferred.
 Stage(aFirst,aSecond,23,false,true);
 Stage(aSecond,aFirst,0,false,true);
 if (not assigned(fLast)) or (not fLast.NeedsState) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('A planned water state did not wait for the transfer of its wet predecessor');
 end;
 Caught:=false;
 fCapacityLimit:=TState.HeaderWords*SizeOf(TpvUInt32);
 try
  try
   for Attempt:=1 to 8 do begin
    Wait(fSubmitted);
    Advance(23);
   end;
  except
   on E:EpvScene3DPlanetWaterCapacity do begin
    Caught:=true;
   end;
  end;
 finally
  fCapacityLimit:=0;
 end;
 if Caught then begin
  DropPending;
 end;
 if (not Caught) or (not Idle) or assigned(fFirst) or (fLive.Number<>aSecond.TopologyRevision) or
    (not DownloadLive(Words)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('A queued water state which could not be reserved was not given up cleanly');
 end;
 TState.Compare(aSecond,Words,true);
 ReleaseLive;
 CheckBakedArea;
 if not aCPU then begin
  CheckIdleStep;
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
    Prior:TRevision;
begin
 //Prior:=Predecessor(aRevision.Layout.Header[1]);
 // The direct predecessor, also when the state of this revision is reserved only after
 // further revisions have been queued behind it
 Prior:=aPrevious;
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
{Words[38]:=aPrevious.Layout.Header[2];
 Words[39]:=aPrevious.Layout.Header[3];}
 Words[38]:=Prior.Layout.Header[2];
 Words[39]:=Prior.Layout.Header[3];
 Words[47]:=1;
 FreeAndNil(aRevision.Data);
 FreeAndNil(aRevision.Directory);
 aRevision.ReleaseInputs;
 //aRevision.Data:=Upload(Words,'Mirror geometry');
 aRevision.Data:=UploadState(Words,'Mirror geometry');
 aRevision.Push.State:=aRevision.Data.DeviceAddress;
 aRevision.Push.Auxiliary:=0;
 aRevision.Groups:=0;
 aRevision.Prepared:=true;
end;

procedure TpvScene3DPlanetWaterGPU.SubmitGeometry(const aPrevious,aRevision:TRevision);
begin
 aRevision.Command:=BeginCommands;
 try
  if assigned(fMetrics) then begin
   fMetrics.Prepare(aRevision.Timestamps,aRevision.Command);
  end;
  RecordPrepare(aRevision.Command,aPrevious,aRevision,aRevision.Blocks);
  aRevision.LastReader:=Submit(aRevision.Command);
 except
  FreeAndNil(aRevision.Command);
  raise;
 end;
end;

{// A transfer can keep all previously bound entries, trap one remainder
// per old room and produce one excess per new room (phases 25..30).
// Use the checked counts of the direct predecessor. It need not be live
// yet when several transfers belong to one mesh publication.
function TpvScene3DPlanetWaterGPU.TryStartGeometry(const aPrevious,aRevision:TRevision;const aMirror:TWords):Boolean;}
// The bytes a single buffer of the water may have, see CapacityLimit
function TpvScene3DPlanetWaterGPU.AllocationLimit:TpvUInt64;
begin
 result:=fDevice.PhysicalDevice.Vulkan11Properties.maxMemoryAllocationSize;
 if (fCapacityLimit>0) and ((result=0) or (fCapacityLimit<result)) then begin
  result:=fCapacityLimit;
 end;
end;

// A transfer from a predecessor without water binds nothing. Coupled to the surface, the rooms
// of a predecessor which looked dry when it was captured can receive water before the transfer.
function TpvScene3DPlanetWaterGPU.WetTransfer(const aPrevious:TRevision):Boolean;
begin
 //result:=(not aPrevious.Dry) or (fCoupled and (aPrevious.Layout.Header[11]>0));
 // A queued empty domain may still inherit trapped amounts from the surface beds.
 // Its Dry flag was captured before their adoption. Wait for the actual transfer.
 result:=(not aPrevious.Dry) or
         (fCoupled and ((aPrevious.Layout.Header[11]>0) or
                        ((not aPrevious.TransferChecked) and (aPrevious.BoundUpper>0))));
end;

// Rejects a planned state that cannot be reserved, before the revision is queued. A transfer
// keeps the bound amounts of its predecessor, binds at most one remainder per old room and one
// excess per new room (phases 25 to 30 of the transfer). The counts of a checked predecessor are
// used as they are, the capacities of one which is still pending as the most it can hold. The
// state reserved later from the checked counts is never larger than the one checked here.
procedure TpvScene3DPlanetWaterGPU.CheckStateCapacity(const aPrevious,aRevision:TRevision);
var Limits:TState.TLimits;
    Bound,OldBound,OldStoreys,Words,N,S0,S1,M,ScratchWords,Limit:TpvUInt64;
    Rows,ViewWords,StepWords:TpvUInt64;
    Index:TpvInt32;
begin
 Limits:=aRevision.PendingLimits;
 if aPrevious.NeedsState then begin
  OldBound:=aPrevious.BoundUpper;
 end else begin
  OldBound:=Max(aPrevious.BoundUpper,TpvUInt64(aPrevious.Layout.Header[13]));
 end;
 if WetTransfer(aPrevious) then begin
  if aPrevious.TransferChecked and not aPrevious.NeedsState then begin
   Bound:=TpvUInt64(aPrevious.BoundLimit)+aPrevious.Layout.Header[5];
  end else begin
   Bound:=OldBound+aPrevious.Layout.Header[11];
  end;
  inc(Bound,Limits.Storeys);
 end else begin
  Bound:=0;
 end;
 aRevision.BoundUpper:=Bound;
 Limit:=AllocationLimit;
 Words:=TState.HeaderWords;
 for Index:=0 to 6 do begin
  case Index of
   0:begin
    N:=Limits.Texels;
   end;
   1:begin
    N:=Limits.Storeys;
   end;
   2:begin
    N:=Limits.Edges;
   end;
   3:begin
    N:=Bound;
   end;
   4:begin
    N:=Max(Limits.Pumps,aPrevious.Layout.Header[14]);
   end;
   5:begin
    N:=Limits.Falls;
   end;
   else begin
    N:=TpvUInt64(Limits.Edges)*2;
   end;
  end;
  inc(Words,N*TState.Strides[Index]);
 end;
 N:=aRevision.Push.CountTexels;
 S0:=aPrevious.Layout.Header[11];
 S1:=Limits.Storeys;
 M:=Max(N,Max(S1,S0+OldBound));
 ScratchWords:=128+(2*M)+(2*((M+63) shr 6))+(8*S0)+(3*S1);
 if (Bound>High(TpvUInt32)) or (Words>High(TpvUInt32)) or ((Limit>0) and ((Words*SizeOf(TpvUInt32))>Limit)) then begin
  raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water state of revision %d exceeds device range, bytes %d, bound amounts %d, limit %d',
                                                [aRevision.Number,Words*SizeOf(TpvUInt32),Bound,Limit]);
 end;
 if (ScratchWords>High(TpvUInt32)) or ((Limit>0) and ((ScratchWords*SizeOf(TpvUInt32))>Limit)) then begin
  raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water topology scratch of revision %d exceeds device range, bytes %d, limit %d',
                                                [aRevision.Number,ScratchWords*SizeOf(TpvUInt32),Limit]);
 end;
 if fCoupled and ((S1>0) or (Bound>0) or (Limits.Pumps>0)) then begin
  // The first step and the immutable view must also fit before this state can become live.
  Rows:=Max(S1,((TpvUInt64(2)*Limits.Edges)+(PressureArcsPerRow-1)) div PressureArcsPerRow);
  Rows:=Max(TpvUInt64(MinimumPressureRows),Min(TpvUInt64(fInitialPressureRows),Rows));
  StepWords:=WaterStepWords(Limits.Texels,Limits.Storeys,Limits.Edges,TpvUInt32(Rows));
  if (StepWords>High(TpvUInt32)) or ((Limit>0) and ((StepWords*SizeOf(TpvUInt32))>Limit)) then begin
   raise EpvScene3DPlanetWaterCapacity.Create('Water step workspace exceeds device range');
  end;
  ViewWords:=((Words+3) and not TpvUInt64(3))+aRevision.DirectoryWords;
  if (S1>0) and ((ViewWords>High(TpvUInt32)) or ((Limit>0) and ((ViewWords*SizeOf(TpvUInt32))>Limit))) then begin
   raise EpvScene3DPlanetWaterCapacity.Create('Visible water exceeds device range');
  end;
 end;
end;

// Several provisional successors may still hold replaced groups. Shared blocks are counted
// once, changed groups of each queued batch separately, only those queued before this one.
procedure TpvScene3DPlanetWaterGPU.CountBlocks(const aRevision:TRevision);
var Pending:TRevision;
    Index:TpvInt32;
    Required:TpvUInt64;
begin
 for Index:=0 to 5 do begin
  Required:=TpvUInt64(fLive.BlockUpper[Index])+aRevision.ChangedBlocks[Index];
  Pending:=fFirst;
  while assigned(Pending) and (Pending<>aRevision) do begin
   inc(Required,Pending.ChangedBlocks[Index]);
   Pending:=Pending.Next;
  end;
  if Required>High(TpvUInt32) then begin
   //raise EpvScene3DPlanetWaterStoreys.Create('Pending water groups exceed the pool address space');
   raise EpvScene3DPlanetWaterCapacity.Create('Pending water groups exceed the pool address space');
  end;
  aRevision.Blocks[Index]:=Max(aRevision.Blocks[Index],TpvUInt32(Required));
 end;
end;

// Reserves a planned state and starts the geometry of the revision. A transfer from a wet
// predecessor is sized only once that predecessor has been checked, from its counts, so that
// every reserve covers a single transfer: the bound amounts kept, one remainder per old room and
// one excess per new room. False while it has to wait for that.
function TpvScene3DPlanetWaterGPU.TryStartGeometry(const aPrevious,aRevision:TRevision;const aMirror:TWords):Boolean;
var Limits:TState.TLimits;
    Required:TpvUInt64;
begin
 result:=false;
 if aRevision.NeedsState then begin
  if aPrevious.NeedsState then begin
   exit;
  end;
  Limits:=aRevision.PendingLimits;
  if WetTransfer(aPrevious) then begin
   if not aPrevious.TransferChecked then begin
    exit;
   end;
   Required:=TpvUInt64(aPrevious.BoundLimit)+aPrevious.Layout.Header[5]+Limits.Storeys;
   if Required>High(TpvUInt32) then begin
    raise EpvScene3DPlanetWaterCapacity.Create('Bound water exceeds the address space');
   end;
   Limits.BoundAmounts:=TpvUInt32(Required);
  end else begin
   Limits.BoundAmounts:=0;
  end;
{ Limits.Pumps:=aPrevious.Layout.Header[14];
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
  CheckPoolCapacity(aRevision.Blocks);}
  Limits.Pumps:=Max(Limits.Pumps,aPrevious.Layout.Header[14]);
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
 aRevision.PendingMirror:=nil;
 result:=true;
end;

procedure TpvScene3DPlanetWaterGPU.Confirm(var aRevision:TRevision;const aMirror:TWords);
var Previous:TRevision;
begin
 Previous:=Predecessor(aRevision.Layout.Header[1]);
 aRevision.Publication:=High(TpvUInt64);
 //if length(aMirror)>0 then begin
 // PrepareMirror(aRevision,aMirror);
 //end else begin
 // ...
 // SubmitGeometry(Previous,aRevision);
 //end;
 // Everything that cannot fit is rejected here, before the revision is queued, so that a
 // revision which waits for the transfer of its predecessor cannot fail later for a limit.
 if aRevision.NeedsState then begin
  CheckStateCapacity(Previous,aRevision);
 end;
 if length(aMirror)=0 then begin
  CountBlocks(aRevision);
  CheckPoolCapacity(aRevision.Blocks);
 end;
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

// The final extraction includes the surface beds of the last managed
// columns. Queue an empty domain behind their adoption on the same queue.
// The normal transfer keeps sealed amounts and pump contents, and retires
// the surface directory only after its last reader has passed.
procedure TpvScene3DPlanetWaterGPU.FinishSurfaceTransfer;
var Item,Prior:TRevision;
    Limits:TState.TLimits;
    Empty:TWords;
begin
 if not fCoupled or not assigned(fLast) or (fLast.Layout.Header[11]=0) then begin
  exit;
 end;
 Prior:=fLast;
 FillChar(Limits,SizeOf(Limits),#0);
 //if Prior.BoundLimit>(High(TpvUInt32)-Prior.Layout.Header[11]) then begin
 // raise EpvScene3DPlanetWaterStoreys.Create('Final water transfer exceeds the address space');
 //end;
 //Limits.BoundAmounts:=Prior.BoundLimit+Prior.Layout.Header[11];
 // The bound amounts follow from the checked counts of the predecessor, see TryStartGeometry
 Limits.Pumps:=Prior.Layout.Header[14];
 Empty:=nil;
 SetLength(Empty,TState.HeaderWords);
 Item:=BeginExtraction(Prior,nil,nil,0,Prior.Push.UnitsPerBound,0,false,true);
 try
  //ReserveState(Prior,Item,Limits,true);
  Item.PlanState(Limits);
  Confirm(Item,Empty);
 finally
  FreeAndNil(Item);
 end;
end;

// Gives up the revisions which have not reached their transfer yet, after the device has passed
// everything submitted for them. Only complete, observed publication groups can stay. The
// provisional blocks of the dropped revisions stay with the pool until it is destroyed. Only for
// a capacity which cannot be met any more, after which no further revision is captured.
procedure TpvScene3DPlanetWaterGPU.DropPending;
var Item,Next,Kept:TRevision;
begin
 if fSubmitted>0 then begin
  Wait(fSubmitted);
 end;
 // Predecessors already replaced on the device are done with as well
 ReleaseRetired;
 Kept:=nil;
 Item:=fFirst;
 while assigned(Item) and Item.Applying do begin
  //Kept:=Item;
  if Item.PublicationEnd then begin
   Kept:=Item;
  end;
  Item:=Item.Next;
 end;
 // Discard the whole incomplete group, including private surface writes of its checked prefix.
 fAdopting:=nil;
 // In coupled mode only one group can be applying. A retained end still needs
 // its staged surface, as does a newly live end awaiting its public adoption.
 if fStaged and not assigned(Kept) and not (assigned(fLive) and fLive.Adopt) then begin
  fStaged:=false;
  FreeAndNil(fAdoptionMap);
 end;
 Item:=fFirst;
 if assigned(Kept) then begin
  Item:=Kept.Next;
  Kept.Next:=nil;
 end else begin
  fFirst:=nil;
 end;
 fLast:=Kept;
 while assigned(Item) do begin
  Next:=Item.Next;
  FreeAndNil(Item);
  Item:=Next;
 end;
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

//procedure TpvScene3DPlanetWaterGPU.ReleaseRetired;
procedure TpvScene3DPlanetWaterGPU.ReleaseRetired(const aCheckGuard:Boolean);
var Item:TRevision;
    Finished:TpvUInt64;
    Status:TWords;
    Fault:Boolean;
begin
 Fault:=false;
 if assigned(fRetired) then begin
  Finished:=Completed;
  while assigned(fRetired) and (Finished>=fRetired.LastReader) do begin
   Item:=fRetired;
   // Only the retirement of a topology with a directory ran the pool release.
   if aCheckGuard and assigned(Item.Directory) then begin
    Read(Item.Status,Status);
    Fault:=Fault or ((Status[0] and GuardFault)<>0);
   end;
   fRetired:=Item.Next;
   if assigned(fMetrics) then begin
    fMetrics.Collect(Item.Timestamps);
   end;
   FreeAndNil(Item);
  end;
 end;
 if Fault then begin
  raise EpvScene3DPlanetWaterCapacity.Create('Water block release met a broken link');
 end;
end;

function TpvScene3DPlanetWaterGPU.Idle:Boolean;
begin
 //result:=(not assigned(fFirst)) and (not assigned(fRetired)) and (Completed>=fSubmitted);
 result:=(not fStageRecorded) and (not fStaged) and (not assigned(fFirst)) and (not assigned(fRetired)) and (Completed>=fSubmitted);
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

 // Submit a single release for the complete group. Do not change any link until submission
 // succeeds. A retry sees the checked transfers again and never books them twice.
 procedure PublishCompleted(const aThrough:TRevision);
 var Current,Next:TRevision;
     Command:TpvVulkanCommandBuffer;
     ReleaseAt:TpvUInt64;
 begin
  Command:=nil;
  ReleaseAt:=0;
  try
   Current:=fLive;
   while Current<>aThrough do begin
    if assigned(Current.Directory) or (fCoupled and assigned(Current.Working)) then begin
     if not assigned(Command) then begin
      Command:=BeginCommands;
     end;
     if assigned(Current.Directory) then begin
      if assigned(fMetrics) then begin
       fMetrics.Prepare(Current.Timestamps,Command);
      end;
      WaterMark(Current.Timestamps,Command,TpvWaterPass.Release);
      RecordRelease(Command,Current);
      RecordStatus(Command,Current);
      WaterMark(Current.Timestamps,Command);
     end else begin
      Barrier(Command);
     end;
    end;
    if Current=fLive then begin
     Current:=fFirst;
    end else begin
     Current:=Current.Next;
    end;
   end;
   if assigned(Command) then begin
    ReleaseAt:=Submit(Command);
   end;
  except
   FreeAndNil(Command);
   raise;
  end;
  Current:=fLive;
  Current.Next:=fFirst;
  fFirst:=aThrough.Next;
  if not assigned(fFirst) then begin
   fLast:=nil;
  end;
  aThrough.Next:=nil;
  fLive:=aThrough;
  while Current<>aThrough do begin
   Next:=Current.Next;
   if ReleaseAt<>0 then begin
    Current.Command:=Command;
    Command:=nil;
    Current.LastReader:=ReleaseAt;
    Current.Next:=fRetired;
    fRetired:=Current;
   end else begin
    Current.Free;
   end;
   Current:=Next;
  end;
 end;

(* // A mesh can cover several transfers. Until the last one has completed, keep the old live state and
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
 end;*)

begin
 {//ReleaseRetired;
 ReleaseRetired(true);
 if fRecording or not assigned(fFirst) or (assigned(fLive) and fLive.Adopt) then begin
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
  end;}
 // Remember the observed boundary even if an adoption or a recording holds the queue.
 // An older boundary remains valid when a later frame overtakes the transfer.
 if aCleared then begin
  PublishWith(0);
 end;
 Item:=fFirst;
 while assigned(Item) and (aCleared or ((Item.Publication<>High(TpvUInt64)) and (Item.Publication<=aPublished))) do begin
  if (not assigned(Item.Next)) or ((not aCleared) and
     ((Item.Next.Publication=High(TpvUInt64)) or (Item.Next.Publication>aPublished))) then begin
   Item.PublicationEnd:=true;
  end;
  Item:=Item.Next;
 end;
 if fRecording then begin
  exit;
 end;
 ReleaseRetired(true);
 if not assigned(fFirst) or assigned(fAdopting) or (assigned(fLive) and fLive.Adopt) then begin
  exit;
 end;
 Finished:=Completed;
 Prior:=fLive;
 Item:=fFirst;
 while assigned(Item) do begin
  if Item.Applying then begin
   if Item.LastReader>Finished then begin
    if fCoupled then begin
     exit;
    end;
    Prior:=Item;
    Item:=Item.Next;
    continue;
   end;
   if not Item.TransferChecked then begin
    if assigned(fMetrics) then begin
     fMetrics.Collect(Item.Timestamps);
    end;
    Read(Item.Status,Status);
    if (Status[0] and GuardFault)<>0 then begin
     Item.Applying:=false;
     raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water transfer %d met a broken link, fault %.8x',[Item.Number,Status[0]]);
    end;
    if Status[0]<>0 then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water transfer %d fault %.8x',[Item.Number,Status[0]]);
    end;
    if (Status[47]<>2) or (Status[38]<>Prior.Layout.Header[2]) or (Status[39]<>Prior.Layout.Header[3]) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Water revision applied out of order');
    end;
    FreeAndNil(Item.Command);
    FreeAndNil(Item.Scratch);
    FreeAndNil(Item.ImportedFloors);
    Item.BoundLimit:=Status[7];
    Move(Status[4],Item.Layout.Header[4],6*SizeOf(TpvUInt32));
    Item.Dry:=(Status[5]=0) and (Status[7]=0) and (Status[8]=0);
    Item.TransferChecked:=true;
    if fCoupled and not Item.Dry and not Item.PublicationEnd then begin
     if not assigned(fAdoptionMap) then begin
      fAdoptionMap:=Buffer(TpvUInt64(Item.Layout.Header[1])*Item.Layout.Header[1],'Provisional surface');
     end;
     fAdopting:=Item;
     exit;
    end;
   end;
   if Item.PublicationEnd then begin
    PublishCompleted(Item);
    if fCoupled and (fStaged or not fLive.Dry) then begin
     fLive.Adopt:=true;
     exit;
    end;
    Prior:=fLive;
    Item:=fFirst;
   end else begin
    Prior:=Item;
    Item:=Item.Next;
   end;
   continue;
  end;
  {// A whole run of published revisions may be queued in one frame. Each
  // submission waits for its predecessor on the same timeline. The live
  // pointer only advances through the completed prefix of that run.
  if Item.Applying then begin
   if Item.LastReader>Finished then begin
    if fCoupled then begin
     // Even a ready successor must wait for the intervening adoption.
     // Submitting it now would copy the predecessor before its map input
     // and leave both the simulation and the transfer waiting for it.
     exit;
    end;
    Prior:=Item;
    Item:=Item.Next;
    continue;
   end;
   if assigned(fMetrics) then begin
    fMetrics.Collect(Item.Timestamps);
   end;
   Read(Item.Status,Status);
   // A broken link of the device drops the queued revisions like a capacity failure, the live state goes on
   if (Status[0] and GuardFault)<>0 then begin
    // Its timeline has passed and the transfer failed. DropPending must
    // discard this revision and its dependents, even in uncoupled mode.
    Item.Applying:=false;
    raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water transfer %d met a broken link, fault %.8x',[Item.Number,Status[0]]);
   end;
   if Status[0]<>0 then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water transfer %d fault %.8x',[Item.Number,Status[0]]);
   end;
   if (Item<>fFirst) or (Status[47]<>2) or (Status[38]<>fLive.Layout.Header[2]) or (Status[39]<>fLive.Layout.Header[3]) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Water revision applied out of order');
   end;
   // Do not unlink the predecessor until its release is on the queue.
   // If submission fails, resume here without repeating the transfer.
   // A frame waiting for this transfer can still copy the predecessor
   // into a view after the transfer was submitted. Even a host-supplied
   // graph without pool blocks needs a final queue marker for that read.
   //if assigned(fLive.Directory) then begin
   if assigned(fLive.Directory) or (fCoupled and assigned(fLive.Working)) then begin
    fLive.Command:=BeginCommands;
    try
     if assigned(fLive.Directory) then begin
      if assigned(fMetrics) then begin
       fMetrics.Prepare(fLive.Timestamps,fLive.Command);
      end;
      WaterMark(fLive.Timestamps,fLive.Command,TpvWaterPass.Release);
      RecordRelease(fLive.Command,fLive);
      RecordStatus(fLive.Command,fLive);
      WaterMark(fLive.Timestamps,fLive.Command);
     end else begin
      Barrier(fLive.Command);
     end;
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
   FreeAndNil(Item.ImportedFloors);
   Item.BoundLimit:=Status[7];
   fLive:=Item;
   fFirst:=Item.Next;
   Item.Next:=nil;
   if not assigned(fFirst) then begin
    fLast:=nil;
   end;
   Move(Status[4],Item.Layout.Header[4],6*SizeOf(TpvUInt32));
   Item.Dry:=(Status[5]=0) and (Status[7]=0) and (Status[8]=0);
   if fCoupled and ((Status[5]>0) or (Status[7]>0) or (Status[8]>0)) then begin
    // The following revision must include the amounts of newly managed
    // columns, even when both edits share one mesh publication.
    fLive.Adopt:=true;
    fLive.Dry:=false;
    exit;
   end;
   Prior:=fLive;
   Item:=fFirst;
   continue;
  end;}
  if Item.NeedsState then begin
   // Its state is reserved once its predecessor is checked, see TryStartGeometry
   if not TryStartGeometry(Prior,Item,Item.PendingMirror) then begin
    exit;
   end;
  end;
  if not Item.Prepared then begin
   if not assigned(Item.Command) then begin
    SubmitGeometry(Prior,Item);
    exit;
   end;
   if Item.LastReader>Finished then begin
    exit;
   end;
   if assigned(fMetrics) then begin
    fMetrics.Collect(Item.Timestamps);
   end;
   Read(Item.Status,Status);
   // A broken link of the device drops the queued revisions like a capacity failure, the live state goes on
   if (Status[0] and GuardFault)<>0 then begin
    raise EpvScene3DPlanetWaterCapacity.CreateFmt('Water revision %d met a broken link, fault %.8x',[Item.Number,Status[0]]);
   end;
   if Status[0]<>0 then begin
    inc(fFailures);
    if Status[0]=32 then begin
     for Index:=0 to 5 do begin
      NewSize:=TpvUInt64(fCapacity[Index])+Status[40+Index];
      if NewSize>High(TpvUInt32) then begin
       //raise EpvScene3DPlanetWaterStoreys.Create('Water block request exceeds the address space');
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
  if fMetricPending then begin
   exit;
  end;
  Item.Command:=BeginCommands;
  try
   if assigned(fMetrics) then begin
    fMetrics.Prepare(Item.Timestamps,Item.Command);
   end;
   RecordApply(Item.Command,Prior,Item);
   Item.LastReader:=Submit(Item.Command);
   Item.Applying:=true;
   if fCoupled then begin
    exit;
   end;
  except
   FreeAndNil(Item.Command);
   raise;
  end;
  Prior:=Item;
  Item:=Item.Next;
 end;
end;

end.
