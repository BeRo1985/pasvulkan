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
unit PasVulkan.Scene3D.Planet.VolumeQueries;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The questions asked about the ground of a planet with a volume: what is air and what is earth along a column or a
// ray, where the floor and the ceiling are, which columns were edited, the normal of a surface and the first surface
// a ray meets. It knows nothing of Vulkan, so that it can be tested on its own.
//
// Field. All answers come from one field, fixed for the game and independent of the options of the meshing: the
// composed values of the samples (TpvScene3DPlanetVolumeData.GetValue) trilinear over the fine cell a point lies in,
// located as the physical sampling of the mesher locates it (across the folds of the map as well). Along a column the
// field is so linear between two levels, and the air and the earth of a column are exact intervals. Where no page of
// the volume is near, the field is the height map itself, the distance of a point over the ground of the height map
// along its direction (the same surface, as the volume composes its untouched places from the same height map). Where
// a point lies in no fine cell, it has no value at all (the answers then say so rather than taking zero).
//
// View. The volume is changed on the update thread by the readback of the GPU, and the answers to one gesture must all
// come from the same state. A view is taken once before the first question and given back after the last one
// (BeginView, EndView); it holds the lock of the volume, which every change of it takes too, so that no change can come
// in between from another thread, and nothing waits for the GPU or a job while it is held. Every change taken over
// raises the revision (NoteChange, Synchronize), which the answers carry, so that an answer of an older state is
// known. Nothing is created by asking: the questions only read existing tables and pages.

interface

uses SysUtils,
     Classes,
     Math,
     PasMP,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.VolumeMesh;

type { TpvScene3DPlanetVolumeQueries }

     // The questions about the ground of a planet, see the unit comment
     TpvScene3DPlanetVolumeQueries=class
      public

       // The surface a ray hit: the height map where the volume does not replace it, else the volume
       const SourceHeightMap=0;
             SourceVolume=1;

       // The least height of the air between a floor and a ceiling for a storey, in meters
       const MinimumStoreyAir=1.4;

       // The least change of a composed value against the plain ground for a sample to count as edited, in meters
       const EditedTolerance=0.01;

       // The step of the wide normal: the radius times the factor, within both bounds, in meters
       const WideNormalRadiusFactor=0.4;
             WideNormalMinimumStep=0.15;
             WideNormalMaximumStep=0.6;

       // The earth a floor or a ceiling may still be inside of before the opposite side is looked for, in levels
       const OppositeEarthLevels=12;

       // The march of a ray: within reach of the volume the field is a distance within its band (and clamped beyond
       // it), so that a step of the value over this bound, within both limits in meters, passes no surface; over the
       // height map the slopes of the ground are taken into account by a larger bound
       // Within reach of the volume the least step is a 64th of a level (with the bound of 2 no earth deeper than a
       // 64th of a level is passed, also a floor of millimeters between two rooms; a quarter of a level passed over
       // such a floor where both ends of the step and its middle lay in the air)
       const RayVolumeLipschitz=2.0;
             RayVolumeMinimumStepLevels=1.0/64.0;
             RayVolumeMaximumStep=0.25;
             RayHeightMapLipschitz=4.0;
             RayHeightMapMinimumStep=0.02;
             RayHeightMapMaximumStep=2.0;
             RayMaximumSteps=262144;

       // The number of entries of the cache of the edited columns of the page columns
       const EditedCacheSize=4096;

       // A sample near a surface for IsVolumeAround: within this distance of a surface, and composed other than the
       // plain ground by more than the difference, in meters
       const VolumeAroundSurfaceReach=0.4;
             VolumeAroundDifference=0.05;

       // The number of entries of the cache of the columns of the pages with such samples (see PageSurfaceColumns)
       const SurfaceCacheSize=65536;

       type // The state of the volume the answers are about: none (the height map alone), saved data of another grid
            // waiting to be converted (no answers then, as the volume is not known yet), ready
            TState=
             (
              None,
              LoadPending,
              Ready
             );

            // A stretch of a column from its bottom to its top radius, air or earth
            TInterval=record
             Bottom:TpvDouble;
             Top:TpvDouble;
             Air:Boolean;
            end;
            PInterval=^TInterval;
            TIntervals=array of TInterval;
            // The intervals of many columns at once (see GetIntervalsOfDirections)
            TIntervalLists=array of TIntervals;
            TDirections=array of TpvVector3D;
            TIntervalCounts=array of TpvSizeInt;

            // A storey of a column: the radius of its floor and of its ceiling, open where its air reaches the top
            // radius of the volume (its ceiling is then the top radius)
            TStorey=record
             Floor:TpvDouble;
             Ceiling:TpvDouble;
             Open:Boolean;
            end;
            PStorey=^TStorey;
            TStoreys=array of TStorey;

            // The first surface a ray meets: the distance along the ray, the point on the ray there, the normal of the
            // surface out of the earth into the air, the surface (SourceHeightMap or SourceVolume) and the revision of
            // the state it was found in
            TRayHit=record
             Distance:TpvDouble;
             Position:TpvVector3D;
             Normal:TpvVector3D;
             Source:TpvUInt32;
             Revision:TpvUInt64;
            end;
            PRayHit=^TRayHit;

            // The radius of the ground of the height map in a direction
            THeightEvent=function(const aDirection:TpvVector3D):TpvDouble of object;

            // The layers of the terrain mask that cover a direction
            TMaskEvent=function(const aDirection:TpvVector3D):TpvUInt32 of object;

            // The edited columns of a page column (bit y*8+x of its columns), for the revision they were found in
            TEditedEntry=record
             Key:TpvUInt32;
             Revision:TpvUInt64;
             Mask:TpvUInt64;
            end;
            PEditedEntry=^TEditedEntry;
            TEditedEntries=array of TEditedEntry;

            // The columns of a page with a sample near a surface (bit y*8+x of its columns, see PageSurfaceColumns),
            // for the revision they were found in
            TSurfaceEntry=record
             Key:TpvUInt64;
             Revision:TpvUInt64;
             Mask:TpvUInt64;
            end;
            PSurfaceEntry=^TSurfaceEntry;
            TSurfaceEntries=array of TSurfaceEntry;

            // A bit per column of the page, in the same order as the samples of one level.
            TColumnChange=record
             PageX,PageY:TpvInt32;
             Mask:TpvUInt64;
            end;
            TColumnChanges=array of TColumnChange;

            TCornerHeights=array[0..3] of TpvDouble;
            TCornerFlags=array[0..3] of Boolean;
            TLevelValues=array of TpvDouble;
            TLevelStamps=array of TpvUInt32;

      private
       fLock:TPasMPCriticalSection;
       fOwnLock:Boolean;
       fBottomRadius:TpvDouble;
       fTopRadius:TpvDouble;
       fVolume:TpvScene3DPlanetVolumeData;
       fMesher:TpvScene3DPlanetVolumeMesher;
       fRevision:TpvUInt64;
       // The revision of what the volume itself holds: raised with fRevision by every change but one of the stamp
       // alone (the height map and the mask around the volume, see Synchronize). The caches that read only the samples
       // and the stored heights of the volume go by it (see NoteHeightChange).
       fContentRevision:TpvUInt64;
       fState:TState;
       fStamp:TpvUInt64;
       fViewDepth:TpvInt32;
       fViewThread:TThreadID;
       fOnHeight:THeightEvent;
       fOnMask:TMaskEvent;
       fEditedEntries:TEditedEntries;
       fSurfaceEntries:TSurfaceEntries;
       // Whether the volume has any change of the ground in it, for the revision found
       fHasContent:Boolean;
       fHasContentRevision:TpvUInt64;
       // The page near the last point asked (see NearVolume)
       fNearKey:TpvUInt64;
       fNearRevision:TpvUInt64;
       fNearResult:Boolean;
       // The column opened last (see OpenColumn): from the volume or from the height map, its fine cell, the ground
       // heights of the corners where asked, its values per level where asked
       fColumnVolume:Boolean;
       fColumnValid:Boolean;
       fColumnCorners:TpvScene3DPlanetVolumeMesher.TSquareCorners;
       fColumnU:TpvDouble;
       fColumnV:TpvDouble;
       fColumnHeights:TCornerHeights;
       fColumnHeightKnown:TCornerFlags;
       fColumnHeightMap:TpvDouble;
       fColumnValues:TLevelValues;
       fColumnStamps:TLevelStamps;
       fColumnChanges:TColumnChanges;
       fCountColumnChanges:TpvSizeInt;
       // The serial of the first column change kept (each change noted has the next serial); every consumer keeps the
       // serial it read up to (see TakeColumnChanges), so that no consumer takes the changes away from another one
       fFirstColumnChange:TpvUInt64;
       // The serial read up to by the consumer of TakeColumnChanges without a serial of its own
       fDefaultColumnCursor:TpvUInt64;
//     fAllColumnsChanged:Boolean;
       fColumnStamp:TpvUInt32;
       // The page layers of the open column of the volume whose four corner columns are all untouched (their values
       // the plain ground of the height map), and the lowest and highest ground height of the four corners: the walks
       // along the column pass such a layer at once where the plain ground cannot change sign in it
       fColumnLayerPlain:array of Boolean;
       fColumnPlainMinimum:TpvDouble;
       fColumnPlainMaximum:TpvDouble;
       function SampleValue(const aColumnX,aColumnY,aLevel:TpvInt32;var aHeight:TpvDouble;var aHeightKnown:Boolean):TpvDouble;
       function PlainValue(const aRadius,aHeight:TpvDouble):TpvDouble;
       function PageEditedColumns(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt64;
       function PageColumnEditedColumns(const aPageX,aPageY:TpvInt32):TpvUInt64;
       function IsSurfaceSample(const aColumnX,aColumnY,aLevel:TpvInt32;var aHeight:TpvDouble;var aHeightKnown:Boolean):Boolean;
       function PageSurfaceColumns(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt64;
       function NearVolume(const aPosition:TpvVector3D):Boolean;
       function NearVolumeColumn(const aDirection:TpvVector3D):Boolean;
       function VolumeFieldAt(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
       function HeightFieldAt(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
       function OpenColumn(const aDirection:TpvVector3D):Boolean;
       function ColumnLevelValue(const aLevel:TpvInt32):TpvDouble;
       function ColumnValueAt(const aRadius:TpvDouble):TpvDouble;
       function ColumnNextCrossing(const aRadius:TpvDouble;const aUp:Boolean;out aCrossing:TpvDouble):Boolean;
       function ColumnSpacing(const aRadius:TpvDouble):TpvDouble;
       function FieldGradientAt(const aPosition:TpvVector3D;const aStep:TpvDouble;out aGradient:TpvVector3D):Boolean;
       function FirstCrossingOnRay(const aOrigin,aDirection:TpvVector3D;const aFromTime,aFromValue,aToTime:TpvDouble;
                                   out aTime:TpvDouble):Boolean;
       function GetHasVolume:Boolean;
      public
       constructor Create(const aLock:TPasMPCriticalSection;const aBottomRadius,aTopRadius:TpvDouble); reintroduce;
       destructor Destroy; override;
       procedure Synchronize(const aVolume:TpvScene3DPlanetVolumeData;const aLoadPending:Boolean;const aStamp:TpvUInt64);
       procedure NoteChange;
       // A change of the height map or the mask alone (the stamp of Synchronize): a new revision for every answer that
       // reads them, while the edited and surface columns, the pages near a point and whether the volume has content
       // stay as they are, as they read only the samples and the stored heights of the volume (a column without a
       // stored height is unedited, its samples compose as the plain ground whatever height it has)
       procedure NoteHeightChange;
       // Under the volume lock. Any number of consumers, each with the serial it read up to (aCursor, 0 at first): the
       // changes since then, and the serial up to them; a false return (the changes since then no longer all kept)
       // requests a full rescan from that consumer.
       procedure NoteColumnChanges(const aPageX,aPageY:TpvInt32;const aMask:TpvUInt64);
       procedure ComparePageColumns(const aPageX,aPageY:TpvInt32;const aBefore,aAfter:TpvScene3DPlanetVolumeData.TPage);
       function TakeColumnChanges(var aCursor:TpvUInt64;out aChanges:TColumnChanges):Boolean; overload;
       // The same for a single consumer without a serial of its own
       function TakeColumnChanges(out aChanges:TColumnChanges):Boolean; overload;
       // The serial after the last column change noted, for a consumer that starts reading now
       function ColumnChangeSerial:TpvUInt64;
       procedure SeedRevision(const aSeed:TpvUInt64);
       procedure SetRadii(const aBottomRadius,aTopRadius:TpvDouble);
       function BeginView:Boolean;
       procedure EndView;
       function ViewActive:Boolean;
       function ViewActiveOnThisThread:Boolean;
       function FieldAt(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
       function GetVolumeValue(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
       function GetIntervals(const aDirection:TpvVector3D;out aIntervals:TIntervals):TpvSizeInt;
       function ColumnFromVolume(const aDirection:TpvVector3D):Boolean;
       procedure GetIntervalsOfDirections(const aDirections:TDirections;const aCount:TpvSizeInt;var aLists:TIntervalLists;
                                          var aCounts:TIntervalCounts);
       function HasVolumeInRegion(const aU0,aV0,aU1,aV1:TpvDouble):Boolean;
       function GetFloorRadius(const aDirection:TpvVector3D;const aStartRadius:TpvDouble;out aRadius:TpvDouble):Boolean;
       function GetCeilingRadius(const aDirection:TpvVector3D;const aStartRadius:TpvDouble;out aRadius:TpvDouble):Boolean;
       function GetStoreys(const aDirection:TpvVector3D;out aStoreys:TStoreys):TpvSizeInt;
       function GetSurface(const aPosition:TpvVector3D;out aSurface,aNormal:TpvVector3D):Boolean;
       function IsEditedAround(const aPosition:TpvVector3D;const aRadius:TpvDouble):Boolean;
       function IsVolumeAround(const aPosition:TpvVector3D;const aRadius:TpvDouble):Boolean;
       function GetWideNormal(const aPosition:TpvVector3D;const aRadius:TpvDouble;out aNormal:TpvVector3D):Boolean;
       function GetOpposite(const aPosition:TpvVector3D;const aCeiling:Boolean):TpvDouble;
       function HasOpenBelow(const aPosition:TpvVector3D):Boolean;
       function GetThickness(const aPosition:TpvVector3D):TpvDouble;
       function HasEarthAbove(const aPosition:TpvVector3D):Boolean;
       function ProjectOntoSurface(const aPosition,aNormal:TpvVector3D;const aMaximumDistance:TpvDouble;out aSurface:TpvVector3D):Boolean;
       function HeightMapRadius(const aDirection:TpvVector3D):TpvDouble;
       function MaskBitsAt(const aDirection:TpvVector3D):TpvUInt32;
       function RayCast(const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble;out aHit:TRayHit):Boolean;
      public
       property Lock:TPasMPCriticalSection read fLock;
       property BottomRadius:TpvDouble read fBottomRadius;
       property TopRadius:TpvDouble read fTopRadius;
       // The volume the answers are about (nil without one); read under a view only
       property Volume:TpvScene3DPlanetVolumeData read fVolume;
       property Revision:TpvUInt64 read fRevision;
       // See fContentRevision
       property ContentRevision:TpvUInt64 read fContentRevision;
       property State:TState read fState;
       // Whether the volume has any change of the ground in it; without it every question about the volume says no
       property HasVolume:Boolean read GetHasVolume;
       property OnHeight:THeightEvent read fOnHeight write fOnHeight;
       property OnMask:TMaskEvent read fOnMask write fOnMask;
     end;

     { TpvScene3DPlanetVolumeRayRequests }
     // The rays asked of the GPU and their answers, per consumer (a key of the caller; every consumer has one ray in
     // its turn, the last one it asked for): a ray is handed out to be recorded one at a time in turn over the
     // consumers that wait, with the revision of the queries at the time it is recorded (the state it is cast
     // against), and its answer goes back to its consumer only. An answer counts only for the very ray it was cast
     // for (origin, direction and reach within the tolerances below) and only where the revision at the time it was
     // asked and at the time it was recorded is the revision of the view that asks; else it is pending (nothing yet
     // for this ray) or stale (for this ray, but of another state), and Cast takes the answer of the queries of the
     // same view instead, so that no caller acts on the answer of another ray or of another state.
     TpvScene3DPlanetVolumeRayRequests=class
      public
       // The revision of a ray recorded where the revision could not be read at the time (it never counts)
       const UnknownRevision=TpvUInt64($ffffffffffffffff);
             // The consumer of the rays of the self test (TpvScene3DPlanet.RequestVolumeRayCastGPU); zero is no consumer
             SelfTestConsumer=TpvUInt64($fffffffffffffffe);
             // How near an answer has to be to the ray asked for: its origin in meters, its direction as one minus the
             // cosine, its reach in meters
             OriginTolerance=1e-4;
             DirectionTolerance=1e-9;
             DistanceTolerance=1e-6;
       type // A ray: its consumer, an id of the caller, where from, where to (of unit length), how far, the revision
            // of the view it was asked from and the revision at the time it was recorded
            TRequest=record
             Valid:Boolean;
             Consumer:TpvUInt64;
             ID:TpvUInt64;
             Origin:TpvVector3D;
             Direction:TpvVector3D;
             MaximumDistance:TpvDouble;
             Revision:TpvUInt64;
             BoundRevision:TpvUInt64;
            end;
            // The answer of the GPU for a ray: nothing yet for this ray, one for this ray of another state, a hit,
            // nothing along the ray
            TAnswer=
             (
              Pending,
              Stale,
              Hit,
              Miss
             );
            TConsumer=record
             Key:TpvUInt64;
             Pending:TRequest;
             Latest:TRequest;
             LatestFound:Boolean;
             LatestHit:TpvScene3DPlanetVolumeQueries.TRayHit;
            end;
            PConsumer=^TConsumer;
            TConsumers=array of TConsumer;
      private
       fLock:TPasMPCriticalSection;
       fConsumers:TConsumers;
       fCountConsumers:TpvSizeInt;
       fNextConsumer:TpvSizeInt;
       function SlotOf(const aConsumer:TpvUInt64;const aCreate:Boolean):TpvSizeInt;
      public
       constructor Create; reintroduce;
       destructor Destroy; override;
       class function SameRay(const aRequest:TRequest;const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble):Boolean; static;
       procedure Request(const aConsumer,aID:TpvUInt64;const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble;
                         const aRevision:TpvUInt64);
       function TakeNext(const aBoundRevision:TpvUInt64;out aRequest:TRequest):Boolean;
       procedure Deliver(const aRequest:TRequest;const aFound:Boolean;const aHit:TpvScene3DPlanetVolumeQueries.TRayHit);
       procedure Abandon(const aRequest:TRequest);
       function Latest(const aConsumer:TpvUInt64;out aRequest:TRequest;out aFound:Boolean;
                       out aHit:TpvScene3DPlanetVolumeQueries.TRayHit):Boolean;
       function Answer(const aConsumer:TpvUInt64;const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble;
                       const aViewRevision:TpvUInt64;out aHit:TpvScene3DPlanetVolumeQueries.TRayHit):TAnswer;
       function Cast(const aQueries:TpvScene3DPlanetVolumeQueries;const aViewRevision,aConsumer:TpvUInt64;
                     const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble;
                     out aHit:TpvScene3DPlanetVolumeQueries.TRayHit;out aAnswer:TAnswer):Boolean;
     end;

implementation

// The floor of a column coordinate divided by the page size, also for coordinates left of the grid
function PageOfColumn(const aColumn:TpvInt32):TpvInt32; inline;
begin
 if aColumn>=0 then begin
  result:=aColumn div TpvScene3DPlanetVolumeData.PageSize;
 end else begin
  result:=-(((-aColumn)+(TpvScene3DPlanetVolumeData.PageSize-1)) div TpvScene3DPlanetVolumeData.PageSize);
 end;
end;

{ TpvScene3DPlanetVolumeQueries }

// The questions about a planet between both radii; aLock the lock that every change of the volume takes, or nil for a
// lock of its own
constructor TpvScene3DPlanetVolumeQueries.Create(const aLock:TPasMPCriticalSection;const aBottomRadius,aTopRadius:TpvDouble);
var Index:TpvSizeInt;
begin
 inherited Create;
 if assigned(aLock) then begin
  fLock:=aLock;
  fOwnLock:=false;
 end else begin
  fLock:=TPasMPCriticalSection.Create;
  fOwnLock:=true;
 end;
 fBottomRadius:=aBottomRadius;
 fTopRadius:=aTopRadius;
 fVolume:=nil;
 fMesher:=nil;
 fRevision:=1;
 fContentRevision:=1;
 fState:=TState.None;
 fStamp:=0;
 fViewDepth:=0;
 fViewThread:=TThreadID(0);
 fOnHeight:=nil;
 fOnMask:=nil;
 fEditedEntries:=nil;
 SetLength(fEditedEntries,EditedCacheSize);
 for Index:=0 to EditedCacheSize-1 do begin
  fEditedEntries[Index].Key:=0;
  fEditedEntries[Index].Revision:=0;
  fEditedEntries[Index].Mask:=0;
 end;
 fSurfaceEntries:=nil;
 SetLength(fSurfaceEntries,SurfaceCacheSize);
 for Index:=0 to SurfaceCacheSize-1 do begin
  fSurfaceEntries[Index].Key:=0;
  fSurfaceEntries[Index].Revision:=0;
  fSurfaceEntries[Index].Mask:=0;
 end;
 fHasContent:=false;
 fHasContentRevision:=0;
 fNearKey:=High(TpvUInt64);
 fNearRevision:=0;
 fNearResult:=false;
 fColumnChanges:=nil;
 fCountColumnChanges:=0;
 fFirstColumnChange:=0;
 fDefaultColumnCursor:=0;
 fColumnVolume:=false;
 fColumnValid:=false;
 fColumnValues:=nil;
 fColumnStamps:=nil;
 fColumnStamp:=0;
end;

destructor TpvScene3DPlanetVolumeQueries.Destroy;
begin
 FreeAndNil(fMesher);
 fEditedEntries:=nil;
 fSurfaceEntries:=nil;
 fColumnValues:=nil;
 fColumnStamps:=nil;
 if fOwnLock then begin
  FreeAndNil(fLock);
 end;
 inherited Destroy;
end;

// Takes over what the answers are about, under the lock: the volume (nil without one), whether saved data waits to be
// converted, and a stamp of everything else the answers depend on (the height map, the mask); a change of any of them
// raises the revision
procedure TpvScene3DPlanetVolumeQueries.Synchronize(const aVolume:TpvScene3DPlanetVolumeData;const aLoadPending:Boolean;
                                                    const aStamp:TpvUInt64);
var NewState:TState;
begin
 if aLoadPending then begin
  NewState:=TState.LoadPending;
 end else if assigned(aVolume) then begin
  NewState:=TState.Ready;
 end else begin
  NewState:=TState.None;
 end;
 if fVolume<>aVolume then begin
  FreeAndNil(fMesher);
  fVolume:=aVolume;
  if assigned(fVolume) then begin
   fMesher:=TpvScene3DPlanetVolumeMesher.Create(fVolume,1,fVolume.ColumnResolution);
   SetLength(fColumnValues,fVolume.CountLevels);
   SetLength(fColumnStamps,fVolume.CountLevels);
   FillChar(fColumnStamps[0],length(fColumnStamps)*SizeOf(TpvUInt32),#0);
  end;
  NoteChange;
 end;
 if assigned(fVolume) then begin
  SetRadii(fVolume.BottomRadius,fVolume.TopRadius);
 end;
{if (fState<>NewState) or (fStamp<>aStamp) then begin
  fState:=NewState;
  fStamp:=aStamp;
  NoteChange;
 end;}
 if fState<>NewState then begin
  fState:=NewState;
  fStamp:=aStamp;
  NoteChange;
 end else if fStamp<>aStamp then begin
  // The height map or the mask changed, the volume did not
  fStamp:=aStamp;
  NoteHeightChange;
 end;
end;

// A change of the volume taken over (under the lock): every answer from now on belongs to a new revision
procedure TpvScene3DPlanetVolumeQueries.NoteChange;
begin
 inc(fRevision);
 inc(fContentRevision);
 fColumnValid:=false;
 if assigned(fMesher) then begin
  fMesher.ClearCaches;
 end;
end;

procedure TpvScene3DPlanetVolumeQueries.NoteHeightChange;
begin
 inc(fRevision);
 fColumnValid:=false;
 if assigned(fMesher) then begin
  fMesher.ClearCaches;
 end;
end;

// Keep the changes until the readers have a consistent view. Bound the queue even when no reader is attached: at the
// bound the older half goes, a reader that had not read it yet rescans all (see TakeColumnChanges).
procedure TpvScene3DPlanetVolumeQueries.NoteColumnChanges(const aPageX,aPageY:TpvInt32;const aMask:TpvUInt64);
const MaximumChanges=65536;
var Dropped:TpvSizeInt;
begin
{if (aMask=0) or fAllColumnsChanged then begin
  exit;
 end;
 if fCountColumnChanges>=MaximumChanges then begin
  fAllColumnsChanged:=true;
  fCountColumnChanges:=0;
  exit;
 end;}
 if aMask=0 then begin
  exit;
 end;
 if fCountColumnChanges>=MaximumChanges then begin
  Dropped:=fCountColumnChanges shr 1;
  Move(fColumnChanges[Dropped],fColumnChanges[0],(fCountColumnChanges-Dropped)*SizeOf(TColumnChange));
  dec(fCountColumnChanges,Dropped);
  inc(fFirstColumnChange,Dropped);
 end;
 if fCountColumnChanges>=length(fColumnChanges) then begin
  SetLength(fColumnChanges,Min((fCountColumnChanges*2)+16,MaximumChanges));
 end;
 fColumnChanges[fCountColumnChanges].PageX:=aPageX;
 fColumnChanges[fCountColumnChanges].PageY:=aPageY;
 fColumnChanges[fCountColumnChanges].Mask:=aMask;
 inc(fCountColumnChanges);
end;

// Only the scalar field affects the intervals. Normals and material changes on neighboring pages
// are common after a stroke and must not extend the affected area.
procedure TpvScene3DPlanetVolumeQueries.ComparePageColumns(const aPageX,aPageY:TpvInt32;const aBefore,aAfter:TpvScene3DPlanetVolumeData.TPage);
var Mask:TpvUInt64;
    Index:TpvInt32;
begin
 Mask:=0;
 for Index:=0 to TpvScene3DPlanetVolumeData.PageColumns-1 do begin
  if aBefore.Heights[Index]<>aAfter.Heights[Index] then begin
   Mask:=Mask or (TpvUInt64(1) shl Index);
  end;
 end;
 for Index:=0 to TpvScene3DPlanetVolumeData.PageSamples-1 do begin
  if (aBefore.Carve[Index]<>aAfter.Carve[Index]) or
     (aBefore.Fill[Index]<>aAfter.Fill[Index]) or
     (aBefore.Delta[Index]<>aAfter.Delta[Index]) then begin
   Mask:=Mask or (TpvUInt64(1) shl (Index and (TpvScene3DPlanetVolumeData.PageColumns-1)));
  end;
 end;
 NoteColumnChanges(aPageX,aPageY,Mask);
end;

{function TpvScene3DPlanetVolumeQueries.TakeColumnChanges(out aChanges:TColumnChanges):Boolean;
begin
 result:=not fAllColumnsChanged;
 aChanges:=Copy(fColumnChanges,0,fCountColumnChanges);
 fAllColumnsChanged:=false;
 fCountColumnChanges:=0;
end;}

// The changes a consumer has not read yet (from its serial aCursor on), without taking them from any other consumer;
// false where some of them are no longer kept (the consumer rescans all), with none of them then
function TpvScene3DPlanetVolumeQueries.TakeColumnChanges(var aCursor:TpvUInt64;out aChanges:TColumnChanges):Boolean;
var Last:TpvUInt64;
begin
 Last:=fFirstColumnChange+TpvUInt64(fCountColumnChanges);
 if aCursor<fFirstColumnChange then begin
  result:=false;
  aChanges:=nil;
 end else begin
  result:=true;
  if aCursor<Last then begin
   aChanges:=Copy(fColumnChanges,TpvSizeInt(aCursor-fFirstColumnChange),TpvSizeInt(Last-aCursor));
  end else begin
   aChanges:=nil;
  end;
 end;
 aCursor:=Last;
end;

function TpvScene3DPlanetVolumeQueries.TakeColumnChanges(out aChanges:TColumnChanges):Boolean;
begin
 result:=TakeColumnChanges(fDefaultColumnCursor,aChanges);
end;

function TpvScene3DPlanetVolumeQueries.ColumnChangeSerial:TpvUInt64;
begin
 result:=fFirstColumnChange+TpvUInt64(fCountColumnChanges);
end;

// Lets the revision go on from at least aSeed, so that the revisions of an owner made after another one (a planet
// after the one before, from the time it was made at) never repeat those of the one before
procedure TpvScene3DPlanetVolumeQueries.SeedRevision(const aSeed:TpvUInt64);
begin
 if fRevision<aSeed then begin
  fRevision:=aSeed;
 end;
 NoteChange;
end;

// Takes over both radii of the planet (under the lock); a change raises the revision
procedure TpvScene3DPlanetVolumeQueries.SetRadii(const aBottomRadius,aTopRadius:TpvDouble);
begin
 if (fBottomRadius<>aBottomRadius) or (fTopRadius<>aTopRadius) then begin
  fBottomRadius:=aBottomRadius;
  fTopRadius:=aTopRadius;
  NoteChange;
 end;
end;

// Takes the view (see the unit comment): false where another thread changes the volume right now, so that the caller
// waits for the next frame instead of blocking; views of the same thread nest
function TpvScene3DPlanetVolumeQueries.BeginView:Boolean;
begin
 result:=fLock.TryEnter;
 if result then begin
  if fViewDepth=0 then begin
   fViewThread:=GetCurrentThreadID;
  end;
  inc(fViewDepth);
  fColumnValid:=false;
 end;
end;

// Gives the view back
procedure TpvScene3DPlanetVolumeQueries.EndView;
begin
 if fViewDepth>0 then begin
  dec(fViewDepth);
  if fViewDepth=0 then begin
   fViewThread:=TThreadID(0);
  end;
  fLock.Release;
 end;
end;

// Whether a view is held
function TpvScene3DPlanetVolumeQueries.ViewActive:Boolean;
begin
 result:=fViewDepth>0;
end;

// Whether a view is held by the calling thread (whose changes of the volume then have to wait until it is given back,
// as the lock does not hold them back)
function TpvScene3DPlanetVolumeQueries.ViewActiveOnThisThread:Boolean;
begin
 result:=(fViewDepth>0) and (fViewThread=GetCurrentThreadID);
end;

// Whether the volume has any change of the ground in it, found once per revision
function TpvScene3DPlanetVolumeQueries.GetHasVolume:Boolean;
begin
 if (fState<>TState.Ready) or not assigned(fVolume) then begin
  result:=false;
 end else begin
  {if fHasContentRevision<>fRevision then begin
   fHasContent:=fVolume.HasContent;
   fHasContentRevision:=fRevision;
  end;}
  if fHasContentRevision<>fContentRevision then begin
   fHasContent:=fVolume.HasContent;
   fHasContentRevision:=fContentRevision;
  end;
  result:=fHasContent;
 end;
end;

// The composed value of a sample exactly as TpvScene3DPlanetVolumeData.GetValue gives it.
// Every missing layer shares the column's base or, for untouched columns, the current map.
function TpvScene3DPlanetVolumeQueries.SampleValue(const aColumnX,aColumnY,aLevel:TpvInt32;var aHeight:TpvDouble;
                                                   var aHeightKnown:Boolean):TpvDouble;
var Page:TpvScene3DPlanetVolumeData.PPage;
    Sample:TpvScene3DPlanetVolumeData.TSample;
    Index:TpvInt32;
    Height:TpvDouble;
begin
 if aLevel<=0 then begin
  result:=-1.0;
 end else if aLevel>=(fVolume.CountLevels-1) then begin
  result:=1.0;
 end else begin
  Page:=fVolume.FindPage(aColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                         aColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                         aLevel shr TpvScene3DPlanetVolumeData.PageShift);
  if assigned(Page) then begin
   Index:=TpvScene3DPlanetVolumeData.SampleIndex(aColumnX and TpvScene3DPlanetVolumeData.PageMask,
                                                 aColumnY and TpvScene3DPlanetVolumeData.PageMask,
                                                 aLevel and TpvScene3DPlanetVolumeData.PageMask);
   Sample.Carve:=Page^.Carve[Index];
   Sample.Fill:=Page^.Fill[Index];
   Sample.Delta:=Page^.Delta[Index];
   {Height:=Page^.Heights[((aColumnY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+
                         (aColumnX and TpvScene3DPlanetVolumeData.PageMask)];}
   Height:=fVolume.GetComposeHeight(aColumnX,aColumnY,aLevel);
  end else begin
   fVolume.GetSample(aColumnX,aColumnY,aLevel,Sample);
   if not aHeightKnown then begin
    //aHeight:=fVolume.ColumnHeight(aColumnX,aColumnY);
    aHeight:=fVolume.GetComposeHeight(aColumnX,aColumnY,aLevel);
    aHeightKnown:=true;
   end;
   Height:=aHeight;
  end;
  result:=fVolume.ComposeValue(fVolume.LevelRadius(aLevel),Height,Sample);
  if abs(result)<TpvScene3DPlanetVolumeData.MinimumValue then begin
   result:=TpvScene3DPlanetVolumeData.MinimumValue;
  end;
 end;
end;

// The value of the plain ground at a radius over the ground at aHeight, as the composition clamps it
function TpvScene3DPlanetVolumeQueries.PlainValue(const aRadius,aHeight:TpvDouble):TpvDouble;
begin
 result:=Min(Max(aRadius-aHeight,-TpvScene3DPlanetVolumeData.GroundRange),TpvScene3DPlanetVolumeData.GroundRange);
 if abs(result)<TpvScene3DPlanetVolumeData.MinimumValue then begin
  result:=TpvScene3DPlanetVolumeData.MinimumValue;
 end;
end;

// The columns of a page that are really edited (bit y*8+x): a sample of the column whose composed value lies on the
// other side of the surface than the plain ground it is composed with, or differs from it by more than EditedTolerance;
// samples a stroke wrote without effect (as low as the band, below the ground) do not count, and a page an undo took
// back to the plain ground has none. Uniform entries retain their column bases.
function TpvScene3DPlanetVolumeQueries.PageEditedColumns(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt64;
var Entry:TpvUInt32;
    Page:TpvScene3DPlanetVolumeData.PPage;
    Column,LocalLevel,Level,ColumnX,ColumnY,Index:TpvInt32;
    Height,Radius,Value,Plain:TpvDouble;
    Sample:TpvScene3DPlanetVolumeData.TSample;
begin
 result:=0;
 Entry:=fVolume.GetEntry(aPageX,aPageY,aPageZ) and TpvScene3DPlanetVolumeData.EntryPageMask;
 if Entry=TpvScene3DPlanetVolumeData.EntryUntouched then begin
  exit;
 end;
 Page:=fVolume.FindPage(aPageX,aPageY,aPageZ);
 for Column:=0 to TpvScene3DPlanetVolumeData.PageColumns-1 do begin
  ColumnX:=(aPageX shl TpvScene3DPlanetVolumeData.PageShift)+(Column and TpvScene3DPlanetVolumeData.PageMask);
  ColumnY:=(aPageY shl TpvScene3DPlanetVolumeData.PageShift)+(Column shr TpvScene3DPlanetVolumeData.PageShift);
  {if assigned(Page) then begin
   Height:=Page^.Heights[Column];
  end else begin
   Height:=fVolume.ColumnHeight(ColumnX,ColumnY);
  end;}
  //Height:=fVolume.GetComposeHeight(ColumnX,ColumnY,aPageZ shl TpvScene3DPlanetVolumeData.PageShift);
  // Without a stored basis the samples compose to plain ground at any map height.
  if not fVolume.GetStoredComposeHeight(ColumnX,ColumnY,aPageZ shl TpvScene3DPlanetVolumeData.PageShift,Height) then begin
   continue;
  end;
  for LocalLevel:=0 to TpvScene3DPlanetVolumeData.PageSize-1 do begin
   Level:=(aPageZ shl TpvScene3DPlanetVolumeData.PageShift)+LocalLevel;
   if (Level<=0) or (Level>=(fVolume.CountLevels-1)) then begin
    continue;
   end;
   if assigned(Page) then begin
    Index:=TpvScene3DPlanetVolumeData.SampleIndex(Column and TpvScene3DPlanetVolumeData.PageMask,
                                                  Column shr TpvScene3DPlanetVolumeData.PageShift,
                                                  LocalLevel);
    Sample.Carve:=Page^.Carve[Index];
    Sample.Fill:=Page^.Fill[Index];
    Sample.Delta:=Page^.Delta[Index];
   end else begin
    fVolume.GetSample(ColumnX,ColumnY,Level,Sample);
   end;
   Radius:=fVolume.LevelRadius(Level);
   Value:=fVolume.ComposeValue(Radius,Height,Sample);
   if abs(Value)<TpvScene3DPlanetVolumeData.MinimumValue then begin
    Value:=TpvScene3DPlanetVolumeData.MinimumValue;
   end;
   Plain:=PlainValue(Radius,Height);
   if ((Value<0.0)<>(Plain<0.0)) or (abs(Value-Plain)>EditedTolerance) then begin
    result:=result or (TpvUInt64(1) shl Column);
    break;
   end;
  end;
 end;
end;

// The edited columns of a page column over all its layers, cached for the revision
function TpvScene3DPlanetVolumeQueries.PageColumnEditedColumns(const aPageX,aPageY:TpvInt32):TpvUInt64;
var Key:TpvUInt32;
    Entry:PEditedEntry;
    PageZ:TpvInt32;
begin
 Key:=(TpvUInt32(aPageY)*TpvUInt32(fVolume.PagesPerAxis))+TpvUInt32(aPageX)+1;
 Entry:=@fEditedEntries[((Key*TpvUInt32(2654435761)) shr 20) and (EditedCacheSize-1)];
 //if (Entry^.Key=Key) and (Entry^.Revision=fRevision) then begin
 if (Entry^.Key=Key) and (Entry^.Revision=fContentRevision) then begin
  result:=Entry^.Mask;
  exit;
 end;
 result:=0;
 if assigned(fVolume.GetTileTableByIndex(((aPageY div fVolume.PagesPerTileAxis)*fVolume.TileMapResolution)+
                                         (aPageX div fVolume.PagesPerTileAxis))) then begin
  for PageZ:=0 to fVolume.PageLayers-1 do begin
   result:=result or PageEditedColumns(aPageX,aPageY,PageZ);
  end;
 end;
 Entry^.Key:=Key;
 //Entry^.Revision:=fRevision;
 Entry^.Revision:=fContentRevision;
 Entry^.Mask:=result;
end;

// Whether a sample lies near a surface (within VolumeAroundSurfaceReach) and is composed other than the plain ground
// (by more than VolumeAroundDifference), with the ground height of its column asked for at most once where it has no
// page (see SampleValue)
function TpvScene3DPlanetVolumeQueries.IsSurfaceSample(const aColumnX,aColumnY,aLevel:TpvInt32;var aHeight:TpvDouble;
                                                       var aHeightKnown:Boolean):Boolean;
var Value,Plain:TpvDouble;
//  Page:TpvScene3DPlanetVolumeData.PPage;
begin
 result:=false;
 Value:=SampleValue(aColumnX,aColumnY,aLevel,aHeight,aHeightKnown);
 if abs(Value)>=VolumeAroundSurfaceReach then begin
  exit;
 end;
{Page:=fVolume.FindPage(aColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                        aColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                        aLevel shr TpvScene3DPlanetVolumeData.PageShift);
 if assigned(Page) then begin
  Plain:=PlainValue(fVolume.LevelRadius(aLevel),
                    Page^.Heights[((aColumnY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+
                                  (aColumnX and TpvScene3DPlanetVolumeData.PageMask)]);
 end else begin
  if not aHeightKnown then begin
   aHeight:=fVolume.ColumnHeight(aColumnX,aColumnY);
   aHeightKnown:=true;
  end;
  Plain:=PlainValue(fVolume.LevelRadius(aLevel),aHeight);
 end;}
 // The plain ground the sample is composed with (its own stored height, else the basis of the column), as the value
 Plain:=PlainValue(fVolume.LevelRadius(aLevel),fVolume.GetComposeHeight(aColumnX,aColumnY,aLevel));
 result:=abs(Value-Plain)>VolumeAroundDifference;
end;

// The columns of a page (bit y*8+x) with a sample near a surface (IsSurfaceSample) on a level of the page other than
// the lowest and the highest of the volume, cached for the revision. An untouched entry has none: its samples are
// composed as the plain ground itself (nothing carved, nothing filled, no delta).
function TpvScene3DPlanetVolumeQueries.PageSurfaceColumns(const aPageX,aPageY,aPageZ:TpvInt32):TpvUInt64;
var Key:TpvUInt64;
    Entry:PSurfaceEntry;
    Column,ColumnX,ColumnY,LocalLevel,Level:TpvInt32;
    Height:TpvDouble;
    HeightKnown:Boolean;
begin
 Key:=((((TpvUInt64(aPageY)*TpvUInt64(fVolume.PagesPerAxis))+TpvUInt64(aPageX))*TpvUInt64(fVolume.PageLayers))+
       TpvUInt64(aPageZ))+1;
 Entry:=@fSurfaceEntries[(((TpvUInt32(Key) xor TpvUInt32(Key shr 32))*TpvUInt32(2654435761)) shr 16) and (SurfaceCacheSize-1)];
 //if (Entry^.Key=Key) and (Entry^.Revision=fRevision) then begin
 if (Entry^.Key=Key) and (Entry^.Revision=fContentRevision) then begin
  result:=Entry^.Mask;
  exit;
 end;
 result:=0;
 if (fVolume.GetEntry(aPageX,aPageY,aPageZ) and TpvScene3DPlanetVolumeData.EntryPageMask)<>TpvScene3DPlanetVolumeData.EntryUntouched then begin
  for Column:=0 to TpvScene3DPlanetVolumeData.PageColumns-1 do begin
   ColumnX:=(aPageX shl TpvScene3DPlanetVolumeData.PageShift)+(Column and TpvScene3DPlanetVolumeData.PageMask);
   ColumnY:=(aPageY shl TpvScene3DPlanetVolumeData.PageShift)+(Column shr TpvScene3DPlanetVolumeData.PageShift);
   // Avoid comparing two live map reads on an unedited column.
   //Height:=0.0;
   //HeightKnown:=false;
   if not fVolume.GetStoredComposeHeight(ColumnX,ColumnY,aPageZ shl TpvScene3DPlanetVolumeData.PageShift,Height) then begin
    continue;
   end;
   HeightKnown:=true;
   for LocalLevel:=0 to TpvScene3DPlanetVolumeData.PageSize-1 do begin
    Level:=(aPageZ shl TpvScene3DPlanetVolumeData.PageShift)+LocalLevel;
    if (Level<=0) or (Level>=(fVolume.CountLevels-1)) then begin
     continue;
    end;
    if IsSurfaceSample(ColumnX,ColumnY,Level,Height,HeightKnown) then begin
     result:=result or (TpvUInt64(1) shl Column);
     break;
    end;
   end;
  end;
 end;
 Entry^.Key:=Key;
 //Entry^.Revision:=fRevision;
 Entry^.Revision:=fContentRevision;
 Entry^.Mask:=result;
end;

// Whether a page of the volume (other than untouched) lies at or next to the page of a point, so that the field there
// is to be taken from the volume (the corners of its fine cell lie at most two columns and one level away)
function TpvScene3DPlanetVolumeQueries.NearVolume(const aPosition:TpvVector3D):Boolean;
var ColumnX,ColumnY,Level,WrappedX,WrappedY,OffsetX,OffsetY,OffsetZ,PageZ:TpvInt32;
    Key:TpvUInt64;
begin
 result:=false;
 if not GetHasVolume then begin
  exit;
 end;
 fVolume.NearestColumn(aPosition,ColumnX,ColumnY);
 Level:=Min(Max(Round((aPosition.Length-fBottomRadius)/fVolume.LevelHeight),0),fVolume.CountLevels-1);
 Key:=(((TpvUInt64(ColumnY shr TpvScene3DPlanetVolumeData.PageShift)*TpvUInt64(fVolume.PagesPerAxis))+
        TpvUInt64(ColumnX shr TpvScene3DPlanetVolumeData.PageShift))*TpvUInt64(fVolume.PageLayers+1))+
      TpvUInt64(Level shr TpvScene3DPlanetVolumeData.PageShift);
 //if (Key=fNearKey) and (fNearRevision=fRevision) then begin
 if (Key=fNearKey) and (fNearRevision=fContentRevision) then begin
  result:=fNearResult;
  exit;
 end;
 for OffsetY:=-1 to 1 do begin
  for OffsetX:=-1 to 1 do begin
   TpvScene3DPlanetVolumeData.WrapColumn(ColumnX+(OffsetX*TpvScene3DPlanetVolumeData.PageSize),
                                         ColumnY+(OffsetY*TpvScene3DPlanetVolumeData.PageSize),
                                         fVolume.ColumnResolution,WrappedX,WrappedY);
   for OffsetZ:=-1 to 1 do begin
    PageZ:=(Level shr TpvScene3DPlanetVolumeData.PageShift)+OffsetZ;
    if (PageZ>=0) and (PageZ<fVolume.PageLayers) and
       ((fVolume.GetEntry(WrappedX shr TpvScene3DPlanetVolumeData.PageShift,
                          WrappedY shr TpvScene3DPlanetVolumeData.PageShift,
                          PageZ) and TpvScene3DPlanetVolumeData.EntryPageMask)<>TpvScene3DPlanetVolumeData.EntryUntouched) then begin
     result:=true;
     break;
    end;
   end;
   if result then begin
    break;
   end;
  end;
  if result then begin
   break;
  end;
 end;
 fNearKey:=Key;
 //fNearRevision:=fRevision;
 fNearRevision:=fContentRevision;
 fNearResult:=result;
end;

// Whether a page of the volume (other than untouched) lies anywhere in the page column of a direction or next to it
function TpvScene3DPlanetVolumeQueries.NearVolumeColumn(const aDirection:TpvVector3D):Boolean;
var ColumnX,ColumnY,WrappedX,WrappedY,OffsetX,OffsetY,PageZ:TpvInt32;
begin
 result:=false;
 if not GetHasVolume then begin
  exit;
 end;
 fVolume.NearestColumn(aDirection,ColumnX,ColumnY);
 for OffsetY:=-1 to 1 do begin
  for OffsetX:=-1 to 1 do begin
   TpvScene3DPlanetVolumeData.WrapColumn(ColumnX+(OffsetX*TpvScene3DPlanetVolumeData.PageSize),
                                         ColumnY+(OffsetY*TpvScene3DPlanetVolumeData.PageSize),
                                         fVolume.ColumnResolution,WrappedX,WrappedY);
   if not assigned(fVolume.GetTileTableByIndex((((WrappedY shr TpvScene3DPlanetVolumeData.PageShift) div fVolume.PagesPerTileAxis)*fVolume.TileMapResolution)+
                                               ((WrappedX shr TpvScene3DPlanetVolumeData.PageShift) div fVolume.PagesPerTileAxis))) then begin
    continue;
   end;
   for PageZ:=0 to fVolume.PageLayers-1 do begin
    if (fVolume.GetEntry(WrappedX shr TpvScene3DPlanetVolumeData.PageShift,
                         WrappedY shr TpvScene3DPlanetVolumeData.PageShift,
                         PageZ) and TpvScene3DPlanetVolumeData.EntryPageMask)<>TpvScene3DPlanetVolumeData.EntryUntouched then begin
     result:=true;
     exit;
    end;
   end;
  end;
 end;
end;

// The field of the volume at a point (see the unit comment): the composed values of the corners of its fine cell
// trilinear; false where it lies in no fine cell
function TpvScene3DPlanetVolumeQueries.VolumeFieldAt(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
var Corners:TpvScene3DPlanetVolumeMesher.TSquareCorners;
    U,V,W:TpvDouble;
    Level,Corner,ColumnX,ColumnY:TpvInt32;
    Lower,Upper:array[0..3] of TpvDouble;
    Height:TpvDouble;
    HeightKnown:Boolean;
begin
 aValue:=0.0;
 result:=assigned(fMesher) and fMesher.LocateFineCell(aPosition,Corners,U,V,Level,W);
 if not result then begin
  exit;
 end;
 for Corner:=0 to 3 do begin
  ColumnX:=TpvInt32(Corners[Corner] mod TpvUInt32(fVolume.ColumnResolution));
  ColumnY:=TpvInt32(Corners[Corner] div TpvUInt32(fVolume.ColumnResolution));
  Height:=0.0;
  HeightKnown:=false;
  Lower[Corner]:=SampleValue(ColumnX,ColumnY,Level,Height,HeightKnown);
  Upper[Corner]:=SampleValue(ColumnX,ColumnY,Level+1,Height,HeightKnown);
 end;
 aValue:=(((((Lower[0]*(1.0-U))+(Lower[1]*U))*(1.0-V))+(((Lower[2]*(1.0-U))+(Lower[3]*U))*V))*(1.0-W))+
         (((((Upper[0]*(1.0-U))+(Upper[1]*U))*(1.0-V))+(((Upper[2]*(1.0-U))+(Upper[3]*U))*V))*W);
end;

// The field of the height map at a point: its distance over the ground along its direction
function TpvScene3DPlanetVolumeQueries.HeightFieldAt(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
var Distance:TpvDouble;
begin
 Distance:=aPosition.Length;
 result:=assigned(fOnHeight) and (Distance>1e-9);
 if result then begin
  aValue:=Distance-fOnHeight(aPosition/Distance);
 end else begin
  aValue:=0.0;
 end;
end;

// The field of the ground at a point, greater than zero in air (see the unit comment): from the volume near its pages,
// else from the height map; false where there is no value there
function TpvScene3DPlanetVolumeQueries.FieldAt(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
begin
 if NearVolume(aPosition) then begin
  result:=VolumeFieldAt(aPosition,aValue);
 end else begin
  result:=HeightFieldAt(aPosition,aValue);
 end;
end;

// The value of the ground at a point, greater than zero in air, in meters within the band around a surface; false
// where there is no value there
function TpvScene3DPlanetVolumeQueries.GetVolumeValue(const aPosition:TpvVector3D;out aValue:TpvDouble):Boolean;
begin
 result:=FieldAt(aPosition,aValue);
end;

// Opens the column of a direction for the walks along it: from the volume where a page of it lies in or next to the
// page column, else from the height map; false where it has no values
function TpvScene3DPlanetVolumeQueries.OpenColumn(const aDirection:TpvVector3D):Boolean;
var Level,Layer,Corner,ColumnX,ColumnY:TpvInt32;
    W:TpvDouble;
    Direction:TpvVector3D;
begin
 fColumnValid:=false;
 if aDirection.Length<1e-12 then begin
  result:=false;
  exit;
 end;
 Direction:=aDirection.Normalize;
 fColumnVolume:=NearVolumeColumn(Direction);
 if fColumnVolume then begin
  fColumnValid:=fMesher.LocateFineCell(Direction*((fBottomRadius+fTopRadius)*0.5),fColumnCorners,fColumnU,fColumnV,Level,W);
  fColumnHeightKnown[0]:=false;
  fColumnHeightKnown[1]:=false;
  fColumnHeightKnown[2]:=false;
  fColumnHeightKnown[3]:=false;
  // The plain page layers of the four corners and their ground heights (see fColumnLayerPlain)
  if length(fColumnLayerPlain)<>fVolume.PageLayers then begin
   SetLength(fColumnLayerPlain,fVolume.PageLayers);
  end;
  for Layer:=0 to fVolume.PageLayers-1 do begin
   fColumnLayerPlain[Layer]:=fColumnValid;
  end;
  fColumnPlainMinimum:=fTopRadius;
  fColumnPlainMaximum:=fBottomRadius;
  if fColumnValid then begin
   for Corner:=0 to 3 do begin
    ColumnX:=TpvInt32(fColumnCorners[Corner] mod TpvUInt32(fVolume.ColumnResolution));
    ColumnY:=TpvInt32(fColumnCorners[Corner] div TpvUInt32(fVolume.ColumnResolution));
    fColumnHeights[Corner]:=fVolume.ColumnHeight(ColumnX,ColumnY);
    // The layers without a stored page share the ground of the column (its basis where one is kept, see
    // TpvScene3DPlanetVolumeData.GetComposeHeight), not the height map as it is now; stored layers keep their own
    for Layer:=0 to fVolume.PageLayers-1 do begin
     if not assigned(fVolume.FindPage(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,ColumnY shr TpvScene3DPlanetVolumeData.PageShift,Layer)) then begin
      fColumnHeights[Corner]:=fVolume.GetComposeHeight(ColumnX,ColumnY,Layer shl TpvScene3DPlanetVolumeData.PageShift);
      break;
     end;
    end;
    fColumnHeightKnown[Corner]:=true;
    fColumnPlainMinimum:=Min(fColumnPlainMinimum,fColumnHeights[Corner]);
    fColumnPlainMaximum:=Max(fColumnPlainMaximum,fColumnHeights[Corner]);
    for Layer:=0 to fVolume.PageLayers-1 do begin
     if fColumnLayerPlain[Layer] and
        ((fVolume.GetEntry(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                           ColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                           Layer) and TpvScene3DPlanetVolumeData.EntryPageMask)<>TpvScene3DPlanetVolumeData.EntryUntouched) then begin
      fColumnLayerPlain[Layer]:=false;
     end;
    end;
   end;
  end;
  inc(fColumnStamp);
  if fColumnStamp=0 then begin
   FillChar(fColumnStamps[0],length(fColumnStamps)*SizeOf(TpvUInt32),#0);
   fColumnStamp:=1;
  end;
 end else begin
  fColumnValid:=assigned(fOnHeight);
  if fColumnValid then begin
   fColumnHeightMap:=fOnHeight(Direction);
  end;
 end;
 result:=fColumnValid;
end;

// The value of the open column of the volume at a level: the composed values of its four corner columns bilinear
function TpvScene3DPlanetVolumeQueries.ColumnLevelValue(const aLevel:TpvInt32):TpvDouble;
var Values:array[0..3] of TpvDouble;
    Corner,ColumnX,ColumnY:TpvInt32;
begin
 if aLevel<=0 then begin
  result:=-1.0;
 end else if aLevel>=(fVolume.CountLevels-1) then begin
  result:=1.0;
 end else if fColumnStamps[aLevel]=fColumnStamp then begin
  result:=fColumnValues[aLevel];
 end else begin
  for Corner:=0 to 3 do begin
   ColumnX:=TpvInt32(fColumnCorners[Corner] mod TpvUInt32(fVolume.ColumnResolution));
   ColumnY:=TpvInt32(fColumnCorners[Corner] div TpvUInt32(fVolume.ColumnResolution));
   Values[Corner]:=SampleValue(ColumnX,ColumnY,aLevel,fColumnHeights[Corner],fColumnHeightKnown[Corner]);
  end;
  result:=(((Values[0]*(1.0-fColumnU))+(Values[1]*fColumnU))*(1.0-fColumnV))+
          (((Values[2]*(1.0-fColumnU))+(Values[3]*fColumnU))*fColumnV);
  fColumnValues[aLevel]:=result;
  fColumnStamps[aLevel]:=fColumnStamp;
 end;
end;

// The value of the open column at a radius: linear between the levels; earth below the bottom radius, air above the
// top radius
function TpvScene3DPlanetVolumeQueries.ColumnValueAt(const aRadius:TpvDouble):TpvDouble;
var Height,Fraction:TpvDouble;
    Level:TpvInt32;
begin
 if not fColumnVolume then begin
  result:=aRadius-fColumnHeightMap;
  exit;
 end;
 Height:=(aRadius-fBottomRadius)/fVolume.LevelHeight;
 if Height<=0.0 then begin
  result:=-1.0;
 end else if Height>=(fVolume.CountLevels-1) then begin
  result:=1.0;
 end else begin
  Level:=Min(Max(Floor(Height),0),fVolume.CountLevels-2);
  Fraction:=Height-Level;
  result:=(ColumnLevelValue(Level)*(1.0-Fraction))+(ColumnLevelValue(Level+1)*Fraction);
 end;
end;

// The next radius beyond aRadius up or down the open column where its value changes its sign (exact, as the column
// is linear between its levels); false where it changes no more within both radii of the volume (or the height map)
function TpvScene3DPlanetVolumeQueries.ColumnNextCrossing(const aRadius:TpvDouble;const aUp:Boolean;
                                                          out aCrossing:TpvDouble):Boolean;
var Radius,Value,NextRadius,NextValue:TpvDouble;
    Level,Layer,LastLevel,FirstLevel:TpvInt32;
begin
 result:=false;
 aCrossing:=aRadius;
 if not fColumnVolume then begin
  if aUp then begin
   if aRadius<fColumnHeightMap then begin
    aCrossing:=fColumnHeightMap;
    result:=true;
   end;
  end else begin
   if aRadius>fColumnHeightMap then begin
    aCrossing:=fColumnHeightMap;
    result:=true;
   end;
  end;
  exit;
 end;
 Radius:=Min(Max(aRadius,fBottomRadius),fTopRadius);
 Value:=ColumnValueAt(Radius);
 if aUp then begin
  Level:=Min(Max(Floor((Radius-fBottomRadius)/fVolume.LevelHeight)+1,1),fVolume.CountLevels-1);
  while Level<fVolume.CountLevels do begin
   // A plain page layer (see fColumnLayerPlain) whose levels from here on all have the sign of the value so far: no
   // crossing in it, on from its last level (exactly: every level of it in the air over the highest ground of the
   // corners, or all of it in the earth under the lowest one, where the values are the plain ground)
   Layer:=Level shr TpvScene3DPlanetVolumeData.PageShift;
   if (Layer<length(fColumnLayerPlain)) and fColumnLayerPlain[Layer] then begin
    LastLevel:=Min(((Layer+1) shl TpvScene3DPlanetVolumeData.PageShift)-1,fVolume.CountLevels-1);
    if (LastLevel>Level) and
       (((Value>0.0) and (fVolume.LevelRadius(Level)>=fColumnPlainMaximum)) or
        ((Value<=0.0) and (fVolume.LevelRadius(LastLevel)<=(fColumnPlainMinimum-(2.0*TpvScene3DPlanetVolumeData.MinimumValue))))) then begin
     Radius:=fVolume.LevelRadius(LastLevel);
     Value:=ColumnLevelValue(LastLevel);
     Level:=LastLevel+1;
     continue;
    end;
   end;
   NextRadius:=fVolume.LevelRadius(Level);
   if NextRadius>Radius then begin
    NextValue:=ColumnLevelValue(Level);
    if (Value>0.0)<>(NextValue>0.0) then begin
     aCrossing:=Radius+((NextRadius-Radius)*(Value/(Value-NextValue)));
     result:=true;
     exit;
    end;
    Radius:=NextRadius;
    Value:=NextValue;
   end;
   inc(Level);
  end;
 end else begin
  Level:=Min(Max(Ceil((Radius-fBottomRadius)/fVolume.LevelHeight)-1,0),fVolume.CountLevels-2);
  while Level>=0 do begin
   // As upwards, from here down to the first level of the plain page layer
   Layer:=Level shr TpvScene3DPlanetVolumeData.PageShift;
   if (Layer<length(fColumnLayerPlain)) and fColumnLayerPlain[Layer] then begin
    FirstLevel:=Max(Layer shl TpvScene3DPlanetVolumeData.PageShift,1);
    if (FirstLevel<Level) and
       (((Value>0.0) and (fVolume.LevelRadius(FirstLevel)>=fColumnPlainMaximum)) or
        ((Value<=0.0) and (fVolume.LevelRadius(Level)<=(fColumnPlainMinimum-(2.0*TpvScene3DPlanetVolumeData.MinimumValue))))) then begin
     Radius:=fVolume.LevelRadius(FirstLevel);
     Value:=ColumnLevelValue(FirstLevel);
     Level:=FirstLevel-1;
     continue;
    end;
   end;
   NextRadius:=fVolume.LevelRadius(Level);
   if NextRadius<Radius then begin
    NextValue:=ColumnLevelValue(Level);
    if (Value>0.0)<>(NextValue>0.0) then begin
     aCrossing:=Radius+((NextRadius-Radius)*(Value/(Value-NextValue)));
     result:=true;
     exit;
    end;
    Radius:=NextRadius;
    Value:=NextValue;
   end;
   dec(Level);
  end;
 end;
end;

// The distance between two columns at a radius, on average over the map
function TpvScene3DPlanetVolumeQueries.ColumnSpacing(const aRadius:TpvDouble):TpvDouble;
begin
 if assigned(fVolume) then begin
  result:=(sqrt(4.0*PI)*aRadius)/fVolume.ColumnResolution;
 end else begin
  result:=0.05;
 end;
end;

// The air and the earth of the column of a direction from the bottom to the top radius, in order from the bottom; the
// count of them (zero where the column has no values)
function TpvScene3DPlanetVolumeQueries.GetIntervals(const aDirection:TpvVector3D;out aIntervals:TIntervals):TpvSizeInt;
var Radius,Crossing:TpvDouble;
    Air:Boolean;
begin
 result:=0;
 aIntervals:=nil;
 if not OpenColumn(aDirection) then begin
  exit;
 end;
 Radius:=fBottomRadius;
 Air:=ColumnValueAt(Radius)>0.0;
 while Radius<fTopRadius do begin
  if not ColumnNextCrossing(Radius,true,Crossing) then begin
   Crossing:=fTopRadius;
  end;
  Crossing:=Min(Crossing,fTopRadius);
  if length(aIntervals)<=result then begin
   SetLength(aIntervals,(result*2)+4);
  end;
  aIntervals[result].Bottom:=Radius;
  aIntervals[result].Top:=Crossing;
  aIntervals[result].Air:=Air;
  inc(result);
  if Crossing>=fTopRadius then begin
   break;
  end;
  // Just beyond the crossing, on its other side
  Radius:=Crossing+1e-7;
  Air:=not Air;
 end;
 SetLength(aIntervals,result);
end;

// Whether the column of a direction is answered from the volume (a page of it lies in or next to its page column); false
// where it is the plain ground of the height map, whose intervals are its earth up to the height map and the air over it
function TpvScene3DPlanetVolumeQueries.ColumnFromVolume(const aDirection:TpvVector3D):Boolean;
begin
 result:=(aDirection.SquaredLength>1e-24) and NearVolumeColumn(aDirection.Normalize);
end;

// The intervals of the columns of the first aCount directions, all from the same view and each exactly as GetIntervals
// gives it; the lists (and their counts) of the arrays given are reused where they are long enough
procedure TpvScene3DPlanetVolumeQueries.GetIntervalsOfDirections(const aDirections:TDirections;const aCount:TpvSizeInt;
                                                                 var aLists:TIntervalLists;var aCounts:TIntervalCounts);
var Index:TpvSizeInt;
begin
 if length(aLists)<aCount then begin
  SetLength(aLists,aCount);
 end;
 if length(aCounts)<aCount then begin
  SetLength(aCounts,aCount);
 end;
 for Index:=0 to aCount-1 do begin
  aCounts[Index]:=GetIntervals(aDirections[Index],aLists[Index]);
 end;
end;

// Whether a column of the volume is edited (see PageEditedColumns) in the region of the map between both unsigned
// octahedral coordinates (u, v in [0, 1]) or within a page around it, across the folds of the map: false where every
// column of the region and of the page around it has the plain ground of the height map
function TpvScene3DPlanetVolumeQueries.HasVolumeInRegion(const aU0,aV0,aU1,aV1:TpvDouble):Boolean;
var PageX0,PageY0,PageX1,PageY1,PageX,PageY,WrappedX,WrappedY,WrappedPageX,WrappedPageY:TpvInt32;
begin
 result:=false;
 if not GetHasVolume then begin
  exit;
 end;
 PageX0:=PageOfColumn(Floor(Min(aU0,aU1)*fVolume.ColumnResolution))-1;
 PageX1:=PageOfColumn(Floor(Max(aU0,aU1)*fVolume.ColumnResolution))+1;
 PageY0:=PageOfColumn(Floor(Min(aV0,aV1)*fVolume.ColumnResolution))-1;
 PageY1:=PageOfColumn(Floor(Max(aV0,aV1)*fVolume.ColumnResolution))+1;
 for PageY:=PageY0 to PageY1 do begin
  for PageX:=PageX0 to PageX1 do begin
   // Any column of a page folds into the same page across the edges of the map
   TpvScene3DPlanetVolumeData.WrapColumn(PageX*TpvScene3DPlanetVolumeData.PageSize,
                                         PageY*TpvScene3DPlanetVolumeData.PageSize,
                                         fVolume.ColumnResolution,WrappedX,WrappedY);
   WrappedPageX:=WrappedX shr TpvScene3DPlanetVolumeData.PageShift;
   WrappedPageY:=WrappedY shr TpvScene3DPlanetVolumeData.PageShift;
   // Really edited columns only (see PageEditedColumns), so that a region an undo took back to the plain ground has
   // no volume any more
   if PageColumnEditedColumns(WrappedPageX,WrappedPageY)<>0 then begin
    result:=true;
    exit;
   end;
  end;
 end;
end;

// The floor of the column of a direction from a start radius: in the air the top of the earth below it, in the earth
// the top of that earth; false where the column has no values or there is no floor
function TpvScene3DPlanetVolumeQueries.GetFloorRadius(const aDirection:TpvVector3D;const aStartRadius:TpvDouble;
                                                      out aRadius:TpvDouble):Boolean;
begin
 aRadius:=0.0;
 result:=OpenColumn(aDirection);
 if result then begin
  result:=ColumnNextCrossing(aStartRadius,ColumnValueAt(aStartRadius)<=0.0,aRadius);
 end;
end;

// The ceiling of the column of a direction from a start radius: in the air the bottom of the earth above it, in the
// earth the bottom of that earth; false where the column has no values or there is no ceiling (open to the top)
function TpvScene3DPlanetVolumeQueries.GetCeilingRadius(const aDirection:TpvVector3D;const aStartRadius:TpvDouble;
                                                        out aRadius:TpvDouble):Boolean;
begin
 aRadius:=0.0;
 result:=OpenColumn(aDirection);
 if result then begin
  result:=ColumnNextCrossing(aStartRadius,ColumnValueAt(aStartRadius)>0.0,aRadius);
 end;
end;

// The storeys of the column of a direction from the top down: each stretch of air with at least MinimumStoreyAir
// between its floor and its ceiling, and the open one at the top whatever its height; the count of them
function TpvScene3DPlanetVolumeQueries.GetStoreys(const aDirection:TpvVector3D;out aStoreys:TStoreys):TpvSizeInt;
var Intervals:TIntervals;
    CountIntervals,Index:TpvSizeInt;
    Interval:PInterval;
    Open:Boolean;
begin
 result:=0;
 aStoreys:=nil;
 Intervals:=nil;
 CountIntervals:=GetIntervals(aDirection,Intervals);
 SetLength(aStoreys,CountIntervals);
 for Index:=CountIntervals-1 downto 0 do begin
  Interval:=@Intervals[Index];
  if not Interval^.Air then begin
   continue;
  end;
  Open:=Interval^.Top>=fTopRadius;
  if Open or ((Interval^.Top-Interval^.Bottom)>=MinimumStoreyAir) then begin
   aStoreys[result].Floor:=Interval^.Bottom;
   aStoreys[result].Ceiling:=Interval^.Top;
   aStoreys[result].Open:=Open;
   inc(result);
  end;
 end;
 SetLength(aStoreys,result);
end;

// The gradient of the field at a point by central differences with aStep; false where any of them has no value
function TpvScene3DPlanetVolumeQueries.FieldGradientAt(const aPosition:TpvVector3D;const aStep:TpvDouble;
                                                       out aGradient:TpvVector3D):Boolean;
var Plus,Minus:TpvDouble;
begin
 aGradient:=TpvVector3D.Create(0.0,0.0,0.0);
 result:=FieldAt(aPosition+TpvVector3D.Create(aStep,0.0,0.0),Plus) and
         FieldAt(aPosition-TpvVector3D.Create(aStep,0.0,0.0),Minus);
 if not result then begin
  exit;
 end;
 aGradient.x:=(Plus-Minus)/(aStep*2.0);
 result:=FieldAt(aPosition+TpvVector3D.Create(0.0,aStep,0.0),Plus) and
         FieldAt(aPosition-TpvVector3D.Create(0.0,aStep,0.0),Minus);
 if not result then begin
  exit;
 end;
 aGradient.y:=(Plus-Minus)/(aStep*2.0);
 result:=FieldAt(aPosition+TpvVector3D.Create(0.0,0.0,aStep),Plus) and
         FieldAt(aPosition-TpvVector3D.Create(0.0,0.0,aStep),Minus);
 if not result then begin
  exit;
 end;
 aGradient.z:=(Plus-Minus)/(aStep*2.0);
end;

// The surface beside a point, floor, wall or ceiling: the point moved along the gradient of the field onto the nearest
// surface within 0.8 m, with the normal there out of the earth; false where there is none that near or no direction
function TpvScene3DPlanetVolumeQueries.GetSurface(const aPosition:TpvVector3D;out aSurface,aNormal:TpvVector3D):Boolean;
const Reach=0.8;
var Value,Step:TpvDouble;
    Gradient:TpvVector3D;
begin
 aSurface:=aPosition;
 aNormal:=TpvVector3D.Create(0.0,0.0,0.0);
 result:=false;
 if not FieldAt(aPosition,Value) then begin
  exit;
 end;
 if abs(Value)>Reach then begin
  exit;
 end;
 Step:=Max(Min(abs(Value)*0.5,0.12),0.02);
 if (not FieldGradientAt(aPosition,Step,Gradient)) or (Gradient.Length<1e-6) then begin
  exit;
 end;
 if not ProjectOntoSurface(aPosition,Gradient.Normalize,Reach,aSurface) then begin
  exit;
 end;
 if FieldGradientAt(aSurface,0.25*ColumnSpacing(aSurface.Length),Gradient) and (Gradient.Length>1e-6) then begin
  aNormal:=Gradient.Normalize;
  result:=true;
 end;
end;

// Whether a column within aRadius sideways (in meters, measured across the column at the point) is really edited (see
// PageEditedColumns), over the folds of the map as well
function TpvScene3DPlanetVolumeQueries.IsEditedAround(const aPosition:TpvVector3D;const aRadius:TpvDouble):Boolean;
const MaximumReach=2048;
var Distance,RadiusSquared,Along:TpvDouble;
    Direction,ColumnDirection:TpvVector3D;
    CenterX,CenterY,Reach,FromX,FromY,ToX,ToY,BlockX,BlockY,ColumnX,ColumnY,WrappedX,WrappedY:TpvInt32;
    Mask:TpvUInt64;
begin
 result:=false;
 if not HasVolume then begin
  exit;
 end;
 Distance:=aPosition.Length;
 if Distance<1e-9 then begin
  exit;
 end;
 Direction:=aPosition/Distance;
 RadiusSquared:=sqr(Max(aRadius,0.0));
 fVolume.NearestColumn(Direction,CenterX,CenterY);
 Reach:=Min(Ceil((1.5*Max(aRadius,0.0))/ColumnSpacing(Distance))+2,MaximumReach);
 FromX:=CenterX-Reach;
 FromY:=CenterY-Reach;
 ToX:=CenterX+Reach;
 ToY:=CenterY+Reach;
 // Block by block of the page size in the coordinates before wrapping: each block wraps into one page (the folds lie
 // on multiples of the column resolution, a multiple of the page size)
 for BlockY:=PageOfColumn(FromY) to PageOfColumn(ToY) do begin
  for BlockX:=PageOfColumn(FromX) to PageOfColumn(ToX) do begin
   TpvScene3DPlanetVolumeData.WrapColumn(BlockX*TpvScene3DPlanetVolumeData.PageSize,
                                         BlockY*TpvScene3DPlanetVolumeData.PageSize,
                                         fVolume.ColumnResolution,WrappedX,WrappedY);
   Mask:=PageColumnEditedColumns(WrappedX shr TpvScene3DPlanetVolumeData.PageShift,WrappedY shr TpvScene3DPlanetVolumeData.PageShift);
   if Mask=0 then begin
    continue;
   end;
   for ColumnY:=Max(FromY,BlockY*TpvScene3DPlanetVolumeData.PageSize) to Min(ToY,(BlockY*TpvScene3DPlanetVolumeData.PageSize)+TpvScene3DPlanetVolumeData.PageMask) do begin
    for ColumnX:=Max(FromX,BlockX*TpvScene3DPlanetVolumeData.PageSize) to Min(ToX,(BlockX*TpvScene3DPlanetVolumeData.PageSize)+TpvScene3DPlanetVolumeData.PageMask) do begin
     TpvScene3DPlanetVolumeData.WrapColumn(ColumnX,ColumnY,fVolume.ColumnResolution,WrappedX,WrappedY);
     if (Mask and (TpvUInt64(1) shl (((WrappedY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+
                                      (WrappedX and TpvScene3DPlanetVolumeData.PageMask))))=0 then begin
      continue;
     end;
     ColumnDirection:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(WrappedX,WrappedY,fVolume.ColumnResolution);
     Along:=aPosition.Dot(ColumnDirection);
     if (Along>0.0) and ((aPosition-(ColumnDirection*Along)).SquaredLength<=RadiusSquared) then begin
      result:=true;
      exit;
     end;
    end;
   end;
  end;
 end;
end;

// Whether a surface of the volume lies within the sphere of aRadius around a point: a sample of an edited column
// within it that is near a surface (within 0.4 m) and composed other than the plain ground (by more than 0.05 m), see
// IsSurfaceSample. Only the columns that have such a sample in a page within the levels of the sphere (PageSurfaceColumns,
// a level of margin on both sides against the rounding of the levels of each column) are looked at sample by sample.
function TpvScene3DPlanetVolumeQueries.IsVolumeAround(const aPosition:TpvVector3D;const aRadius:TpvDouble):Boolean;
const MaximumReach=2048;
var Distance,RadiusSquared,Along,SideSquared,Chord,Height:TpvDouble;
    Direction,ColumnDirection:TpvVector3D;
    CenterX,CenterY,Reach,FromX,FromY,ToX,ToY,BlockX,BlockY,ColumnX,ColumnY,WrappedX,WrappedY,Level,FromLevel,ToLevel,
    PageX,PageY,PageZ,FromPageZ,ToPageZ:TpvInt32;
    Mask,Surface:TpvUInt64;
    HeightKnown:Boolean;
    //Page:TpvScene3DPlanetVolumeData.PPage;
begin
 result:=false;
 if not HasVolume then begin
  exit;
 end;
 Distance:=aPosition.Length;
 if Distance<1e-9 then begin
  exit;
 end;
 Direction:=aPosition/Distance;
 RadiusSquared:=sqr(Max(aRadius,0.0));
 fVolume.NearestColumn(Direction,CenterX,CenterY);
 Reach:=Min(Ceil((1.5*Max(aRadius,0.0))/ColumnSpacing(Distance))+2,MaximumReach);
 FromX:=CenterX-Reach;
 FromY:=CenterY-Reach;
 ToX:=CenterX+Reach;
 ToY:=CenterY+Reach;
 // The page layers of the levels within the sphere (every point of it lies between Distance-aRadius and
 // Distance+aRadius from the centre), with a level of margin on both sides
 FromLevel:=Max(Ceil(((Distance-Max(aRadius,0.0))-fBottomRadius)/fVolume.LevelHeight)-1,1);
 ToLevel:=Min(Floor(((Distance+Max(aRadius,0.0))-fBottomRadius)/fVolume.LevelHeight)+1,fVolume.CountLevels-2);
 if FromLevel>ToLevel then begin
  exit;
 end;
 FromPageZ:=FromLevel shr TpvScene3DPlanetVolumeData.PageShift;
 ToPageZ:=ToLevel shr TpvScene3DPlanetVolumeData.PageShift;
 for BlockY:=PageOfColumn(FromY) to PageOfColumn(ToY) do begin
  for BlockX:=PageOfColumn(FromX) to PageOfColumn(ToX) do begin
   TpvScene3DPlanetVolumeData.WrapColumn(BlockX*TpvScene3DPlanetVolumeData.PageSize,
                                         BlockY*TpvScene3DPlanetVolumeData.PageSize,
                                         fVolume.ColumnResolution,WrappedX,WrappedY);
   PageX:=WrappedX shr TpvScene3DPlanetVolumeData.PageShift;
   PageY:=WrappedY shr TpvScene3DPlanetVolumeData.PageShift;
   Mask:=PageColumnEditedColumns(PageX,PageY);
   if Mask=0 then begin
    continue;
   end;
   // Only the columns with a sample near a surface in a page within the levels of the sphere
   Surface:=0;
   for PageZ:=FromPageZ to ToPageZ do begin
    Surface:=Surface or PageSurfaceColumns(PageX,PageY,PageZ);
   end;
   Mask:=Mask and Surface;
   if Mask=0 then begin
    continue;
   end;
   for ColumnY:=Max(FromY,BlockY*TpvScene3DPlanetVolumeData.PageSize) to Min(ToY,(BlockY*TpvScene3DPlanetVolumeData.PageSize)+TpvScene3DPlanetVolumeData.PageMask) do begin
    for ColumnX:=Max(FromX,BlockX*TpvScene3DPlanetVolumeData.PageSize) to Min(ToX,(BlockX*TpvScene3DPlanetVolumeData.PageSize)+TpvScene3DPlanetVolumeData.PageMask) do begin
     TpvScene3DPlanetVolumeData.WrapColumn(ColumnX,ColumnY,fVolume.ColumnResolution,WrappedX,WrappedY);
     if (Mask and (TpvUInt64(1) shl (((WrappedY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+
                                      (WrappedX and TpvScene3DPlanetVolumeData.PageMask))))=0 then begin
      continue;
     end;
     ColumnDirection:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(WrappedX,WrappedY,fVolume.ColumnResolution);
     Along:=aPosition.Dot(ColumnDirection);
     if Along<=0.0 then begin
      continue;
     end;
     SideSquared:=(aPosition-(ColumnDirection*Along)).SquaredLength;
     if SideSquared>RadiusSquared then begin
      continue;
     end;
     // The levels of the column within the sphere
     Chord:=sqrt(RadiusSquared-SideSquared);
     FromLevel:=Max(Ceil(((Along-Chord)-fBottomRadius)/fVolume.LevelHeight),1);
     ToLevel:=Min(Floor(((Along+Chord)-fBottomRadius)/fVolume.LevelHeight),fVolume.CountLevels-2);
     Height:=0.0;
     HeightKnown:=false;
     for Level:=FromLevel to ToLevel do begin
      if IsSurfaceSample(WrappedX,WrappedY,Level,Height,HeightKnown) then begin
       result:=true;
       exit;
      end;
     end;
     (* for Level:=FromLevel to ToLevel do begin
      Value:=SampleValue(WrappedX,WrappedY,Level,Height,HeightKnown);
      if abs(Value)>=SurfaceReach then begin
       continue;
      end;
      {Page:=fVolume.FindPage(WrappedX shr TpvScene3DPlanetVolumeData.PageShift,
                             WrappedY shr TpvScene3DPlanetVolumeData.PageShift,
                             Level shr TpvScene3DPlanetVolumeData.PageShift);
      if assigned(Page) then begin
       Plain:=PlainValue(fVolume.LevelRadius(Level),
                         Page^.Heights[((WrappedY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+
                                       (WrappedX and TpvScene3DPlanetVolumeData.PageMask)]);
      end else begin
       if not HeightKnown then begin
        Height:=fVolume.ColumnHeight(WrappedX,WrappedY);
        HeightKnown:=true;
       end;
       Plain:=PlainValue(fVolume.LevelRadius(Level),Height);
      end;}
      Plain:=PlainValue(fVolume.LevelRadius(Level),fVolume.GetComposeHeight(WrappedX,WrappedY,Level));
      if abs(Value-Plain)>Difference then begin
       result:=true;
       exit;
      end;
     end; *)
    end;
   end;
  end;
 end;
end;

// The normal of the surface around a point, seen as coarse as aRadius: the central differences of the field clamped to
// the step, the step clamp(0.4 aRadius, 0.15, 0.6) m; false where they leave less than half the step (a plate thinner
// than the step, the middle of a tunnel) or a value is missing
function TpvScene3DPlanetVolumeQueries.GetWideNormal(const aPosition:TpvVector3D;const aRadius:TpvDouble;
                                                     out aNormal:TpvVector3D):Boolean;
var Step,Plus,Minus,Len:TpvDouble;
    Axis:TpvInt32;
    Offset:TpvVector3D;
begin
 aNormal:=TpvVector3D.Create(0.0,0.0,0.0);
 result:=false;
 Step:=Min(Max(aRadius*WideNormalRadiusFactor,WideNormalMinimumStep),WideNormalMaximumStep);
 for Axis:=0 to 2 do begin
  Offset:=TpvVector3D.Create(0.0,0.0,0.0);
  case Axis of
   0:begin
    Offset.x:=Step;
   end;
   1:begin
    Offset.y:=Step;
   end;
   else begin
    Offset.z:=Step;
   end;
  end;
  if not (FieldAt(aPosition+Offset,Plus) and FieldAt(aPosition-Offset,Minus)) then begin
   exit;
  end;
  Plus:=Min(Max(Plus,-Step),Step);
  Minus:=Min(Max(Minus,-Step),Step);
  case Axis of
   0:begin
    aNormal.x:=Plus-Minus;
   end;
   1:begin
    aNormal.y:=Plus-Minus;
   end;
   else begin
    aNormal.z:=Plus-Minus;
   end;
  end;
 end;
 Len:=aNormal.Length;
 result:=Len>(Step*0.5);
 if result then begin
  aNormal:=aNormal/Len;
 end else begin
  aNormal:=TpvVector3D.Create(0.0,0.0,0.0);
 end;
end;

// The radius of the earth on the other side along the column of a point: over a floor (aCeiling false) the ceiling
// above the air over it, under a ceiling (aCeiling true) the floor below the air under it; the point may lie at most
// OppositeEarthLevels levels inside the earth. 0 where it is open (the air reaches the top radius) or nothing is found.
function TpvScene3DPlanetVolumeQueries.GetOpposite(const aPosition:TpvVector3D;const aCeiling:Boolean):TpvDouble;
var Radius,Crossing,Limit:TpvDouble;
    Up:Boolean;
begin
 result:=0.0;
 if not OpenColumn(aPosition) then begin
  exit;
 end;
 Up:=not aCeiling;
 Radius:=aPosition.Length;
 if assigned(fVolume) then begin
  Limit:=OppositeEarthLevels*fVolume.LevelHeight;
 end else begin
  Limit:=0.75;
 end;
 // Out of the earth the point lies in, not too far
 if ColumnValueAt(Radius)<=0.0 then begin
  if (not ColumnNextCrossing(Radius,Up,Crossing)) or (abs(Crossing-Radius)>Limit) then begin
   exit;
  end;
  if Up then begin
   Radius:=Crossing+1e-7;
  end else begin
   Radius:=Crossing-1e-7;
  end;
 end;
 // Through the air to the earth on the other side
 if ColumnNextCrossing(Radius,Up,Crossing) and (Crossing<fTopRadius) then begin
  result:=Crossing;
 end;
end;

// Whether there is a room under the earth below a point: from the point down (from the air into the floor under it
// first, however thin it is), earth and then air at least three levels high
function TpvScene3DPlanetVolumeQueries.HasOpenBelow(const aPosition:TpvVector3D):Boolean;
var Radius,Crossing,Floor:TpvDouble;
begin
 result:=false;
 if not OpenColumn(aPosition) then begin
  exit;
 end;
 Radius:=aPosition.Length;
 // Down into the earth
 if ColumnValueAt(Radius)>0.0 then begin
  if not ColumnNextCrossing(Radius,false,Crossing) then begin
   exit;
  end;
  Radius:=Crossing-1e-7;
 end;
 // Through the earth into the air under it
 if not ColumnNextCrossing(Radius,false,Crossing) then begin
  exit;
 end;
 Radius:=Crossing-1e-7;
 // The air under it down to its floor
 if not ColumnNextCrossing(Radius,false,Floor) then begin
  Floor:=fBottomRadius;
 end;
 if assigned(fVolume) then begin
  result:=(Crossing-Floor)>(fVolume.LevelHeight*3.0);
 end else begin
  result:=(Crossing-Floor)>0.1875;
 end;
end;

// How thick the earth below a point is down to the next open space: from the point down (from the air into the floor
// under it first), the distance from the point to the bottom of the first earth (to the bottom radius where there is
// no air under it)
function TpvScene3DPlanetVolumeQueries.GetThickness(const aPosition:TpvVector3D):TpvDouble;
var Radius,Crossing:TpvDouble;
begin
 result:=0.0;
 if not OpenColumn(aPosition) then begin
  exit;
 end;
 Radius:=aPosition.Length;
 if ColumnValueAt(Radius)>0.0 then begin
  if not ColumnNextCrossing(Radius,false,Crossing) then begin
   exit;
  end;
  Radius:=Crossing-1e-7;
 end;
 if not ColumnNextCrossing(Radius,false,Crossing) then begin
  Crossing:=fBottomRadius;
 end;
 result:=Max(aPosition.Length-Crossing,0.0);
end;

// Whether there is earth above a point: any between 0.6 m over it and the top radius
function TpvScene3DPlanetVolumeQueries.HasEarthAbove(const aPosition:TpvVector3D):Boolean;
var Radius,Crossing:TpvDouble;
begin
 result:=false;
 if not OpenColumn(aPosition) then begin
  exit;
 end;
 Radius:=aPosition.Length+0.6;
 if Radius>=fTopRadius then begin
  exit;
 end;
 if ColumnValueAt(Radius)<=0.0 then begin
  result:=true;
 end else begin
  result:=ColumnNextCrossing(Radius,true,Crossing) and (Crossing<fTopRadius);
 end;
end;

// A point moved along aNormal (either way) onto the nearest surface on that line, by at most aMaximumDistance: the
// first change of the sign of the field from the point outwards, on both sides in steps of a quarter of a level, then
// halved down to micrometers; false where there is none within that or a value is missing before it
function TpvScene3DPlanetVolumeQueries.ProjectOntoSurface(const aPosition,aNormal:TpvVector3D;
                                                          const aMaximumDistance:TpvDouble;
                                                          out aSurface:TpvVector3D):Boolean;
var Normal:TpvVector3D;
    Step,Offset,Value,PreviousPlus,PreviousMinus,Plus,Minus,Lower,Upper,Middle,LowerValue,MiddleValue:TpvDouble;
    PlusValid,MinusValid,Found:Boolean;
    Iteration,Side:TpvInt32;
    Previous:TpvDouble;
begin
 aSurface:=aPosition;
 result:=false;
 if (aNormal.Length<1e-12) or (aMaximumDistance<0.0) then begin
  exit;
 end;
 Normal:=aNormal.Normalize;
 if not FieldAt(aPosition,Value) then begin
  exit;
 end;
 if abs(Value)<1e-6 then begin
  result:=true;
  exit;
 end;
 if assigned(fVolume) then begin
  Step:=fVolume.LevelHeight*0.25;
 end else begin
  Step:=0.02;
 end;
 Step:=Max(Min(Step,aMaximumDistance*0.125),1e-4);
 PreviousPlus:=Value;
 PreviousMinus:=Value;
 Plus:=Value;
 Minus:=Value;
 PlusValid:=true;
 MinusValid:=true;
 Offset:=0.0;
 Found:=false;
 Side:=0;
 Previous:=0.0;
 while (Offset<aMaximumDistance) and (PlusValid or MinusValid) and not Found do begin
  Previous:=Offset;
  Offset:=Min(Offset+Step,aMaximumDistance);
  // The nearer side first: both are checked at the same distance, the one with the root nearer to the point wins
  if PlusValid then begin
   PlusValid:=FieldAt(aPosition+(Normal*Offset),Plus);
   if PlusValid and ((Plus>0.0)<>(PreviousPlus>0.0)) then begin
    Found:=true;
    Side:=1;
   end;
  end;
  if MinusValid then begin
   MinusValid:=FieldAt(aPosition-(Normal*Offset),Minus);
   if MinusValid and ((Minus>0.0)<>(PreviousMinus>0.0)) then begin
    if Found then begin
     // Both sides at once: the one whose linear root lies nearer
     if (abs(PreviousMinus)/Max(abs(PreviousMinus-Minus),1e-12))<(abs(PreviousPlus)/Max(abs(PreviousPlus-Plus),1e-12)) then begin
      Side:=-1;
     end;
    end else begin
     Found:=true;
     Side:=-1;
    end;
   end;
  end;
  if not Found then begin
   PreviousPlus:=Plus;
   PreviousMinus:=Minus;
  end;
 end;
 if not Found then begin
  exit;
 end;
 // Halved on the side found
 Lower:=Previous;
 Upper:=Offset;
 if Side>0 then begin
  LowerValue:=PreviousPlus;
 end else begin
  LowerValue:=PreviousMinus;
 end;
 for Iteration:=1 to 40 do begin
  Middle:=(Lower+Upper)*0.5;
  if not FieldAt(aPosition+(Normal*(Middle*Side)),MiddleValue) then begin
   break;
  end;
  if (MiddleValue>0.0)=(LowerValue>0.0) then begin
   Lower:=Middle;
   LowerValue:=MiddleValue;
  end else begin
   Upper:=Middle;
  end;
  if (Upper-Lower)<1e-7 then begin
   break;
  end;
 end;
 aSurface:=aPosition+(Normal*(((Lower+Upper)*0.5)*Side));
 result:=true;
end;

// The radius of the ground of the height map in a direction
function TpvScene3DPlanetVolumeQueries.HeightMapRadius(const aDirection:TpvVector3D):TpvDouble;
begin
 if assigned(fOnHeight) and (aDirection.Length>1e-12) then begin
  result:=fOnHeight(aDirection.Normalize);
 end else begin
  result:=0.0;
 end;
end;

// The layers of the terrain mask that cover a direction
function TpvScene3DPlanetVolumeQueries.MaskBitsAt(const aDirection:TpvVector3D):TpvUInt32;
begin
 if assigned(fOnMask) and (aDirection.Length>1e-12) then begin
  result:=fOnMask(aDirection.Normalize);
 end else begin
  result:=0;
 end;
end;

// The first change from air to earth on a stretch of a ray from aFromTime (with the value aFromValue in the air) to
// aToTime (in the earth, or with both ends in the air a stretch that may hold two): the stretch sampled in steps of
// a quarter of a level from the front for the first earth, then halved down to micrometers
function TpvScene3DPlanetVolumeQueries.FirstCrossingOnRay(const aOrigin,aDirection:TpvVector3D;
                                                          const aFromTime,aFromValue,aToTime:TpvDouble;
                                                          out aTime:TpvDouble):Boolean;
const MaximumSamples=256;
var Samples,Index,Iteration:TpvInt32;
    Step,Time,Value,Lower,Upper,Middle,MiddleValue:TpvDouble;
begin
 result:=false;
 aTime:=aToTime;
 if assigned(fVolume) then begin
  Step:=fVolume.LevelHeight*0.25;
 end else begin
  Step:=0.01;
 end;
 Samples:=Min(Max(Ceil((aToTime-aFromTime)/Step),1),MaximumSamples);
 Lower:=aFromTime;
 Upper:=aToTime;
 for Index:=1 to Samples do begin
  Time:=aFromTime+(((aToTime-aFromTime)*Index)/Samples);
  if FieldAt(aOrigin+(aDirection*Time),Value) and (Value<=0.0) then begin
   Upper:=Time;
   result:=true;
   break;
  end;
  Lower:=Time;
 end;
 if not result then begin
  exit;
 end;
 for Iteration:=1 to 48 do begin
  Middle:=(Lower+Upper)*0.5;
  if FieldAt(aOrigin+(aDirection*Middle),MiddleValue) and (MiddleValue<=0.0) then begin
   Upper:=Middle;
  end else begin
   Lower:=Middle;
  end;
  if (Upper-Lower)<1e-7 then begin
   break;
  end;
 end;
 aTime:=(Lower+Upper)*0.5;
end;

// The first surface along a ray within aMaximumDistance, from the air into the earth (see the unit comment): the ray
// bounded by the top radius, then marched with steps of the value of the field over its bound, within the limits of
// the place (near the volume a 64th of a level at least, over the height map 2 cm), where the steps are at their
// least also in the middle of each, and the first earth found sought from the front of its step. A ray that starts in
// the earth goes on through it to the air first (a point just inside of a wall sees what is in front of it). The hit is
// the point on the ray, with the normal of the field out of the earth, on the volume where a surface of the volume
// (see IsVolumeAround) lies within two columns or two levels of it, else on the height map (as over a closed room
// under the untouched ground).
function TpvScene3DPlanetVolumeQueries.RayCast(const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble;
                                               out aHit:TRayHit):Boolean;
var Direction,Point,Gradient:TpvVector3D;
    B,C,Discriminant,Root,StartTime,EndTime,Time,NextTime,Value,NextValue,MiddleValue,Step,Lipschitz,MinimumStep,
    MaximumStep,HitTime,GradientStep:TpvDouble;
    Inside,Valid,NextValid,Found,Near:Boolean;
    Steps:TpvInt32;
begin
 FillChar(aHit,SizeOf(TRayHit),#0);
 aHit.Revision:=fRevision;
 result:=false;
 if (aDirection.Length<1e-12) or (aMaximumDistance<=0.0) or (fState=TState.LoadPending) then begin
  exit;
 end;
 Direction:=aDirection.Normalize;

 // Bounded by the top radius
 B:=aOrigin.Dot(Direction);
 C:=aOrigin.SquaredLength-sqr(fTopRadius);
 Discriminant:=sqr(B)-C;
 if Discriminant<0.0 then begin
  exit;
 end;
 Root:=sqrt(Discriminant);
 StartTime:=Max(-B-Root,0.0);
 EndTime:=Min(-B+Root,aMaximumDistance);
 if StartTime>=EndTime then begin
  exit;
 end;

 Time:=StartTime;
 Valid:=FieldAt(aOrigin+(Direction*Time),Value);
 Inside:=Valid and (Value<=0.0);
 Found:=false;
 HitTime:=0.0;
 Steps:=0;
 while (Time<EndTime) and (Steps<RayMaximumSteps) do begin
  inc(Steps);
  Point:=aOrigin+(Direction*Time);
  Near:=NearVolume(Point);
  if Near then begin
   Lipschitz:=RayVolumeLipschitz;
   MinimumStep:=fVolume.LevelHeight*RayVolumeMinimumStepLevels;
   MaximumStep:=RayVolumeMaximumStep;
  end else begin
   Lipschitz:=RayHeightMapLipschitz;
   MinimumStep:=RayHeightMapMinimumStep;
   MaximumStep:=RayHeightMapMaximumStep;
  end;
  if Valid then begin
   Step:=Min(Max(abs(Value)/Lipschitz,MinimumStep),MaximumStep);
  end else begin
   Step:=MinimumStep;
  end;
  NextTime:=Min(Time+Step,EndTime);
  NextValid:=FieldAt(aOrigin+(Direction*NextTime),NextValue);
  if Inside then begin
   if NextValid and (NextValue>0.0) then begin
    Inside:=false;
   end;
  end else if NextValid and (NextValue<=0.0) then begin
   if FirstCrossingOnRay(aOrigin,Direction,Time,Value,NextTime,HitTime) then begin
    Found:=true;
    break;
   end;
  end else if NextValid and Valid and (Step<=(MinimumStep*1.000001)) then begin
   // Both ends in the air at the least step: the middle as well, as the stretch can hold a thin earth between them,
   // sought from the front up to the middle known in the earth (the whole stretch would end in the air)
   if FieldAt(aOrigin+(Direction*((Time+NextTime)*0.5)),MiddleValue) and (MiddleValue<=0.0) then begin
    if FirstCrossingOnRay(aOrigin,Direction,Time,Value,(Time+NextTime)*0.5,HitTime) then begin
     Found:=true;
     break;
    end;
   end;
  end;
  Time:=NextTime;
  Value:=NextValue;
  Valid:=NextValid;
 end;
 if not Found then begin
  exit;
 end;

 aHit.Distance:=HitTime;
 aHit.Position:=aOrigin+(Direction*HitTime);
 if NearVolume(aHit.Position) then begin
  GradientStep:=fVolume.LevelHeight*0.5;
 end else begin
  GradientStep:=0.05;
 end;
 if FieldGradientAt(aHit.Position,GradientStep,Gradient) and (Gradient.Length>1e-9) then begin
  aHit.Normal:=Gradient.Normalize;
 end else begin
  aHit.Normal:=-Direction;
 end;
 if HasVolume and IsVolumeAround(aHit.Position,Max(2.0*ColumnSpacing(aHit.Position.Length),2.0*fVolume.LevelHeight)) then begin
  aHit.Source:=SourceVolume;
 end else begin
  aHit.Source:=SourceHeightMap;
 end;
 result:=true;
end;

{ TpvScene3DPlanetVolumeRayRequests }

constructor TpvScene3DPlanetVolumeRayRequests.Create;
begin
 inherited Create;
 fLock:=TPasMPCriticalSection.Create;
 fConsumers:=nil;
 fCountConsumers:=0;
 fNextConsumer:=0;
end;

destructor TpvScene3DPlanetVolumeRayRequests.Destroy;
begin
 fConsumers:=nil;
 FreeAndNil(fLock);
 inherited Destroy;
end;

// The slot of a consumer (under the lock), made where asked for; -1 where there is none
function TpvScene3DPlanetVolumeRayRequests.SlotOf(const aConsumer:TpvUInt64;const aCreate:Boolean):TpvSizeInt;
var Index:TpvSizeInt;
begin
 for Index:=0 to fCountConsumers-1 do begin
  if fConsumers[Index].Key=aConsumer then begin
   result:=Index;
   exit;
  end;
 end;
 if aCreate then begin
  if length(fConsumers)<=fCountConsumers then begin
   SetLength(fConsumers,(fCountConsumers*2)+4);
  end;
  result:=fCountConsumers;
  inc(fCountConsumers);
  FillChar(fConsumers[result],SizeOf(TConsumer),#0);
  fConsumers[result].Key:=aConsumer;
 end else begin
  result:=-1;
 end;
end;

// Whether a ray is the one asked for, within the tolerances
class function TpvScene3DPlanetVolumeRayRequests.SameRay(const aRequest:TRequest;const aOrigin,aDirection:TpvVector3D;
                                                         const aMaximumDistance:TpvDouble):Boolean;
begin
 result:=aRequest.Valid and
         ((aRequest.Origin-aOrigin).Length<=OriginTolerance) and
         ((1.0-aRequest.Direction.Dot(aDirection))<=DirectionTolerance) and
         (abs(aRequest.MaximumDistance-aMaximumDistance)<=DistanceTolerance);
end;

// A ray asked for by a consumer, in place of the one it asked for before and that is not recorded yet
procedure TpvScene3DPlanetVolumeRayRequests.Request(const aConsumer,aID:TpvUInt64;const aOrigin,aDirection:TpvVector3D;
                                                    const aMaximumDistance:TpvDouble;const aRevision:TpvUInt64);
var Slot:TpvSizeInt;
    Consumer:PConsumer;
begin
 fLock.Acquire;
 try
  Slot:=SlotOf(aConsumer,true);
  Consumer:=@fConsumers[Slot];
  Consumer^.Pending.Valid:=true;
  Consumer^.Pending.Consumer:=aConsumer;
  Consumer^.Pending.ID:=aID;
  Consumer^.Pending.Origin:=aOrigin;
  Consumer^.Pending.Direction:=aDirection;
  Consumer^.Pending.MaximumDistance:=aMaximumDistance;
  Consumer^.Pending.Revision:=aRevision;
  Consumer^.Pending.BoundRevision:=UnknownRevision;
 finally
  fLock.Release;
 end;
end;

// The next ray to record, in turn over the consumers that wait, with the revision at the time it is recorded; false
// where none waits
function TpvScene3DPlanetVolumeRayRequests.TakeNext(const aBoundRevision:TpvUInt64;out aRequest:TRequest):Boolean;
var Index,Slot:TpvSizeInt;
begin
 result:=false;
 FillChar(aRequest,SizeOf(TRequest),#0);
 fLock.Acquire;
 try
  for Index:=0 to fCountConsumers-1 do begin
   Slot:=(fNextConsumer+Index) mod fCountConsumers;
   if fConsumers[Slot].Pending.Valid then begin
    aRequest:=fConsumers[Slot].Pending;
    aRequest.BoundRevision:=aBoundRevision;
    fConsumers[Slot].Pending.Valid:=false;
    // The one after it next (taken modulo the count then, so that a consumer added since gets its turn first)
    fNextConsumer:=Slot+1;
    result:=true;
    break;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// The answer of a recorded ray, to its consumer only
procedure TpvScene3DPlanetVolumeRayRequests.Deliver(const aRequest:TRequest;const aFound:Boolean;
                                                    const aHit:TpvScene3DPlanetVolumeQueries.TRayHit);
var Slot:TpvSizeInt;
begin
 if not aRequest.Valid then begin
  exit;
 end;
 fLock.Acquire;
 try
  Slot:=SlotOf(aRequest.Consumer,true);
  fConsumers[Slot].Latest:=aRequest;
  fConsumers[Slot].LatestFound:=aFound;
  fConsumers[Slot].LatestHit:=aHit;
  fConsumers[Slot].LatestHit.Revision:=aRequest.BoundRevision;
 finally
  fLock.Release;
 end;
end;

// A recorded ray whose answer will not come (its frame was not done): asked for again where its consumer has asked
// for nothing since
procedure TpvScene3DPlanetVolumeRayRequests.Abandon(const aRequest:TRequest);
var Slot:TpvSizeInt;
begin
 if not aRequest.Valid then begin
  exit;
 end;
 fLock.Acquire;
 try
  Slot:=SlotOf(aRequest.Consumer,true);
  if not fConsumers[Slot].Pending.Valid then begin
   fConsumers[Slot].Pending:=aRequest;
   fConsumers[Slot].Pending.BoundRevision:=UnknownRevision;
  end;
 finally
  fLock.Release;
 end;
end;

// The last answer of a consumer with its ray, whatever ray and state (for the self test, which asks with ids)
function TpvScene3DPlanetVolumeRayRequests.Latest(const aConsumer:TpvUInt64;out aRequest:TRequest;out aFound:Boolean;
                                                  out aHit:TpvScene3DPlanetVolumeQueries.TRayHit):Boolean;
var Slot:TpvSizeInt;
begin
 FillChar(aRequest,SizeOf(TRequest),#0);
 FillChar(aHit,SizeOf(TpvScene3DPlanetVolumeQueries.TRayHit),#0);
 aFound:=false;
 fLock.Acquire;
 try
  Slot:=SlotOf(aConsumer,false);
  if Slot>=0 then begin
   aRequest:=fConsumers[Slot].Latest;
   aFound:=fConsumers[Slot].LatestFound;
   aHit:=fConsumers[Slot].LatestHit;
  end;
  result:=aRequest.Valid;
 finally
  fLock.Release;
 end;
end;

// The answer of the GPU for a ray of a consumer from a view of a revision, see the class comment
function TpvScene3DPlanetVolumeRayRequests.Answer(const aConsumer:TpvUInt64;const aOrigin,aDirection:TpvVector3D;
                                                  const aMaximumDistance:TpvDouble;const aViewRevision:TpvUInt64;
                                                  out aHit:TpvScene3DPlanetVolumeQueries.TRayHit):TAnswer;
var Slot:TpvSizeInt;
begin
 FillChar(aHit,SizeOf(TpvScene3DPlanetVolumeQueries.TRayHit),#0);
 aHit.Revision:=aViewRevision;
 result:=TAnswer.Pending;
 fLock.Acquire;
 try
  Slot:=SlotOf(aConsumer,false);
  if (Slot>=0) and SameRay(fConsumers[Slot].Latest,aOrigin,aDirection,aMaximumDistance) then begin
   if (fConsumers[Slot].Latest.Revision<>aViewRevision) or (fConsumers[Slot].Latest.BoundRevision<>aViewRevision) then begin
    result:=TAnswer.Stale;
   end else if fConsumers[Slot].LatestFound then begin
    aHit:=fConsumers[Slot].LatestHit;
    result:=TAnswer.Hit;
   end else begin
    result:=TAnswer.Miss;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// A ray of a consumer from a view (aQueries under the view of the revision aViewRevision): asked of the GPU for the
// frames to come, and answered by the GPU where its answer is for this very ray and this state, else by the queries
// of the view at once; aAnswer tells which (Hit or Miss of the GPU, else Pending or Stale with the answer of the
// queries). True with a hit.
function TpvScene3DPlanetVolumeRayRequests.Cast(const aQueries:TpvScene3DPlanetVolumeQueries;const aViewRevision,aConsumer:TpvUInt64;
                                                const aOrigin,aDirection:TpvVector3D;const aMaximumDistance:TpvDouble;
                                                out aHit:TpvScene3DPlanetVolumeQueries.TRayHit;out aAnswer:TAnswer):Boolean;
var Direction:TpvVector3D;
begin
 FillChar(aHit,SizeOf(TpvScene3DPlanetVolumeQueries.TRayHit),#0);
 aHit.Revision:=aViewRevision;
 if aDirection.Length<1e-12 then begin
  aAnswer:=TAnswer.Miss;
  result:=false;
  exit;
 end;
 Direction:=aDirection.Normalize;
 Request(aConsumer,0,aOrigin,Direction,aMaximumDistance,aViewRevision);
 aAnswer:=Answer(aConsumer,aOrigin,Direction,aMaximumDistance,aViewRevision,aHit);
 case aAnswer of
  TAnswer.Hit:begin
   result:=true;
  end;
  TAnswer.Miss:begin
   result:=false;
  end;
  else begin
   result:=assigned(aQueries) and aQueries.RayCast(aOrigin,Direction,aMaximumDistance,aHit);
  end;
 end;
end;

end.
