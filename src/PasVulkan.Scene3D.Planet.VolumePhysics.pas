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
unit PasVulkan.Scene3D.Planet.VolumePhysics;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The collision mesh of the volume of a planet per tile of the physics of its surface, made on the CPU.
//
// The physics of the surface is a height map of its own resolution (the physics resolution, coarser than the columns of
// the volume), cut into tiles. Where a tile has volume, its collision mesh is the triangles of the height map that the
// volume does not replace, together with the triangles of the volume in full resolution: cells of one column and one
// level (never coarser, as a coarser grid can miss a whole layer between two of its samples), the ring of the volume
// joined to the surface of the columns.
//
// The seam. The volume cuts the surface of the columns square by square (SurfaceTriangleCut). The physics rounds that
// cut up to whole squares of its own grid: a square of the physics is cut where any square of the columns within it is
// cut, both of its triangles go, and the squares of the columns within it that are not cut are put in as triangles of
// their own. Every vertex of the surface (the ring and those triangles) is placed onto the surface of the physics,
// linear within the triangle of the physics square it lies in, so that the vertices along a side of a square of the
// physics lie on that side: the mesh is closed with the remaining triangles of the height map. Edge to edge: a square of
// the physics next to a cut one (along a side, within the tile, away from the folds) goes as well and comes back as its
// two triangles, each side towards a cut square split at the vertices of the surface of the columns on it (a fan around
// the middle of the triangle, in its plane), so that the seam has no T junctions there and the two meshes of a tile can
// share the edges along it.
//
// The copy. A builder takes a copy of everything it reads when it is created (the table entries and pages of the
// volume around its tile, the vertices of the physics around it, from which the ground heights of the columns without
// a page come), so that it can mesh on another thread while the volume and the height map change.

interface

uses SysUtils,
     Classes,
     Math,
     PasMP,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.VolumeMesh,
     PasVulkan.Scene3D.Planet.SurfaceGrid;

type // Words of a bit mask
     TpvScene3DPlanetVolumePhysicsWords=array of TpvUInt32;

     // The position of a vertex of the physics of the surface at its coordinates within the map, planet-local
     TpvScene3DPlanetVolumePhysicsVertexEvent=function(const aX,aY:TpvInt32):TpvVector3D of object;

     // Whether a triangle of a square of the surface of the columns is cut by the volume (as SurfaceTriangleCut)
     TpvScene3DPlanetVolumePhysicsCutEvent=function(const aX,aY:TpvInt32;const aSecond:Boolean):Boolean of object;

     { TpvScene3DPlanetVolumePhysicsTileBuilder }

     // The collision mesh of the volume of one tile of the physics, see the unit comment
     TpvScene3DPlanetVolumePhysicsTileBuilder=class
      public
       // The pages copied beyond each side of the tile, and the vertices of the physics
       const RegionPages=2;
             RegionPhysicsVertices=8;
       // The levels of pages around a page with something in it whose blocks are meshed, for the local field only
       // (the ground band is visited independently of the depth of the pages, see Build)
       const BlockPageLevels=2;
      private
       type TVertexKeys=array of TpvInt32;
            TVertexPositions=array of TpvVector3D;
            TPageMasks=array of TpvUInt64;
            TFlags=array of Boolean;
            // A square of the surface of the columns that lies within a square of the physics of the tile
            TSurfaceSquare=record
             X:TpvInt32;
             Y:TpvInt32;
             PhysicsSquare:TpvInt32;
             PhysicsSquareBeyond:TpvInt32;
             Cut:array[0..1] of Boolean;
            end;
            TSurfaceSquares=array of TSurfaceSquare;
      private
       fVolume:TpvScene3DPlanetVolumeData;
       fTile:TpvInt32;
       fTileX:TpvInt32;
       fTileY:TpvInt32;
       fTileMapResolution:TpvInt32;
       fPhysicsTileResolution:TpvInt32;
       fPhysicsResolution:TpvInt32;
       fStep:TpvInt32;
       fSurfaceResolution:TpvInt32;
       fSurfaceSub:TpvInt32;
       fVertexKeys:TVertexKeys;
       fVertexPositions:TVertexPositions;
       fVertexMask:TpvInt32;
       fAverageRadius:TpvDouble;
       fCountMissingVertices:TpvInt32;
       fPageMasks:TPageMasks;
       fPageRegionX:TpvInt32;
       fPageRegionY:TpvInt32;
       fPageRegionSize:TpvInt32;
       fHasVolume:Boolean;
       fCountCopiedPages:TpvInt32;
       fCountBlocks:TpvInt32;
       fCountCutSquares:TpvInt32;
       fCountVolumeTriangles:TpvInt32;
       fCountSurfaceTriangles:TpvInt32;
       fSurfaceSquares:TSurfaceSquares;
       fCountSurfaceSquares:TpvInt32;
       fSeamOnly:Boolean;
       fCut:TpvScene3DPlanetVolumePhysicsCutEvent;
       procedure CopyPhysicsVertices(const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent);
       procedure AddPhysicsVertex(const aX,aY:TpvInt32;const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent);
       function ColumnHeight(const aColumnX,aColumnY,aResolution:TpvInt32):TpvFloat;
       function PhysicsVertexHeight(const aX,aY:TpvInt32):TpvFloat;
       procedure PhysicsAxis(const aSurface:TpvInt32;const aLast:Boolean;out aSquare:TpvInt32;out aFraction:TpvDouble);
       function PageMaskAt(const aPageX,aPageY:TpvInt32):TpvUInt64;
       function VolumeNear(const aPageX0,aPageY0,aPageX1,aPageY1,aLevel0,aLevel1:TpvInt32):Boolean;
       procedure AddSurfaceSquare(const aX,aY:TpvInt32);
       function BlockMayHaveSurface(const aMesher:TpvScene3DPlanetVolumeMesher;const aBlockX,aBlockY,aBlockZ,aBlockColumns:TpvInt32):Boolean;
       procedure AddSeamVertex(var aVertices:TpvVector3DynamicArray;var aCountVertices:TpvInt32;const aPosition:TpvVector3D);
      public
       constructor Create(const aSource:TpvScene3DPlanetVolumeData;
                          const aTile,aPhysicsTileResolution:TpvInt32;
                          const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent;
                          const aStep:TpvInt32=1;
                          const aColumnHeight:TpvScene3DPlanetVolumeData.TColumnHeightEvent=nil); reintroduce;
       // Only for the seam of a tile whose triangles of the volume come from elsewhere (BuildSeam): the vertices of the
       // physics around the tile copied, no volume
       constructor CreateSeam(const aColumnResolution,aTileMapResolution,aTile,aPhysicsTileResolution:TpvInt32;
                              const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent);
       destructor Destroy; override;
       class function TileSquareCount(const aTileX,aTileY,aTileResolution,aTileMapResolution:TpvInt32):TpvInt32; static;
       // Takes out of the triangles from aFirst (three vertices each) every pair of the same three corners facing
       // each other (a wall of no thickness, which holds nothing apart) and every triangle with two corners at the same
       // place (no area: the two mirrored vertices of the middle of a fold), keeping the order of the rest
       class procedure RemoveFacingPairs(var aVertices:TpvVector3DynamicArray;var aCountVertices:TpvInt32;const aFirst:TpvInt32); static;
       function PhysicsVertex(const aX,aY:TpvInt32):TpvVector3D;
       // x - c * c of a positive c and x in single precision without a fused operation, as the physics pass works it
       // out (meshSquareRootResidual)
       class function SquareRootResidual(const aC,aX:TpvFloat):TpvFloat; static;
       // The square root of a single rounded as the physics pass rounds it on every GPU (meshExactSquareRoot)
       class function ExactSquareRoot(const aX:TpvFloat):TpvFloat; static;
       // The vertex of the surface of the columns at its coordinates within the map on the surface of the physics
       procedure SurfaceVertex(const aX,aY:TpvInt32;out aPosition,aNormal:TpvVector3D);
       // The square of the physics a square of the surface of the columns lies in (as drawn)
       function PhysicsSquareOfSurfaceSquare(const aX,aY:TpvInt32;out aPhysicsX,aPhysicsY:TpvInt32):Boolean;
       // The seam of the tile by the cut of aCut: the bits of the cut triangles of the height map and the triangles of
       // the surface of the columns that fill the cut squares of the physics, appended to aVertices
       procedure BuildSeam(const aCut:TpvScene3DPlanetVolumePhysicsCutEvent;
                           out aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                           var aVertices:TpvVector3DynamicArray;
                           var aCountVertices:TpvInt32);
       function Build(out aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;out aVertices:TpvVector3DynamicArray):Boolean;
      public
       // The copy of the volume around the tile
       property Volume:TpvScene3DPlanetVolumeData read fVolume;
       property Tile:TpvInt32 read fTile;
       // Whether the tile or the pages around it hold anything else than the height map
       property HasVolume:Boolean read fHasVolume;
       // The cells of the meshing in columns and levels (one but in tests)
       property Step:TpvInt32 read fStep;
       // Numbers of the last build, for the log and the tests
       property CountCopiedPages:TpvInt32 read fCountCopiedPages;
       property CountBlocks:TpvInt32 read fCountBlocks;
       property CountCutSquares:TpvInt32 read fCountCutSquares;
       property CountVolumeTriangles:TpvInt32 read fCountVolumeTriangles;
       property CountSurfaceTriangles:TpvInt32 read fCountSurfaceTriangles;
       // Vertices of the physics asked for outside of the copied region (none but by a fault)
       property CountMissingVertices:TpvInt32 read fCountMissingVertices;
     end;

     // The collision mesh of the volume of one tile as published: its generation (raised with every new mesh the tile
     // gets, also an empty one), the revision of the volume it was made from, the stamp of the heights of the surface
     // it was made from (of the tile and its neighbors, see TpvScene3DPlanet.VolumePhysicsHeightStamp: the mesh fits
     // the height map only while the stamp is the same), the bit mask of the triangles of the height map that go and
     // the triangles that come instead
     TpvScene3DPlanetVolumePhysicsTileData=record
      Generation:TpvUInt64;
      Revision:TpvUInt64;
      HeightStamp:TpvUInt64;
      CutTriangles:TpvScene3DPlanetVolumePhysicsWords;
      Vertices:TpvVector3DynamicArray;
     end;

     { TpvScene3DPlanetVolumePhysicsTiles }

     // The tiles of the collision mesh of the volume: which changed since their mesh was last begun (all changes kept,
     // a tile changed while its build runs is built again after it), which are being built (one build per tile at a
     // time), and the meshes published. A result is taken only where it is newer than the published one and was begun
     // after the last reset (another world), so that no old build replaces a newer state. Thread safe.
     // With half groups (see JoinHalfGroup) the tiles of a group are built on the grid of step 2 while it is half, and
     // on the grid of step 1 once it is promoted (see PromoteHalfGroups); in both changes the new meshes are held back
     // until every tile of the group has one, then published together (so that no tile of a group on one grid lies next
     // to another one of it on the other); every other tile is built on FixedStep.
     TpvScene3DPlanetVolumePhysicsTiles=class
      public
       // A group is Halving until each of its tiles has a mesh of step 2 (held back, then published together), Half
       // then, and Promoting until each of them has a mesh of step 1 (likewise, the group gone then)
       type TGroupState=
             (
              None,
              Halving,
              Half,
              Promoting
             );
      private
       type TTile=record
             Dirty:Boolean;
             CheckGroup:Boolean;
             Running:Boolean;
             Listed:Boolean;
             Valid:Boolean;
             RunningSerial:TpvUInt64;
             PublishedSerial:TpvUInt64;
             Data:TpvScene3DPlanetVolumePhysicsTileData;
             // The state as of the last TakeChanges (see GetTaken)
             TakenValid:Boolean;
             Taken:TpvScene3DPlanetVolumePhysicsTileData;
             // The step of the grid the running build is made on and of the published mesh
             RunningStep:TpvInt32;
             PublishedStep:TpvInt32;
             // The group (index plus one, zero for none) and its pending mesh of the target step
             Group:TpvInt32;
             Staged:Boolean;
             StagedSerial:TpvUInt64;
             StagedRevision:TpvUInt64;
             StagedHeightStamp:TpvUInt64;
             StagedHasData:Boolean;
             StagedCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
             StagedVertices:TpvVector3DynamicArray;
             // The least serial of a build that shows the last change of the volume of the tile, and the serial of the
             // build whose mesh is published (see Current)
             ChangeSerial:TpvUInt64;
             ShownSerial:TpvUInt64;
            end;
            PTile=^TTile;
            TTiles=array of TTile;
            TIndices=array of TpvInt32;
            TGroup=record
             State:TGroupState;
             CountTiles:TpvInt32;
            end;
            TGroups=array of TGroup;
      private
       fLock:TPasMPCriticalSection;
       fTileMapResolution:TpvInt32;
       fTiles:TTiles;
       fDirty:TIndices;
       fCountDirty:TpvInt32;
       fChanges:TIndices;
       fCountChanges:TpvInt32;
       fSerial:TpvUInt64;
       fResetSerial:TpvUInt64;
       fGeneration:TpvUInt64;
       fCountRunning:TpvInt32;
       fFixedStep:TpvInt32;
       fGroups:TGroups;
       procedure MarkDirtyUnlocked(const aTile:TpvInt32);
       procedure ListChangeUnlocked(const aTile:TpvInt32);
       procedure PublishUnlocked(const aTile:TpvInt32;const aSerial,aRevision:TpvUInt64;const aHasData:Boolean;
                                 const aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                                 const aVertices:TpvVector3DynamicArray;
                                 const aHeightStamp:TpvUInt64;const aStep:TpvInt32);
       function StepOfUnlocked(const aTile:TpvInt32):TpvInt32;
       procedure ReleaseGroupUnlocked(const aGroup:TpvInt32);
       procedure ClearGroupsUnlocked;
      public
       constructor Create(const aTileMapResolution:TpvInt32); reintroduce;
       destructor Destroy; override;
       procedure MarkDirty(const aTile:TpvInt32);
       procedure MarkDirtyAround(const aTile:TpvInt32);
       procedure MarkAllValidDirty;
       procedure Invalidate;
       function TakeDirty(var aTiles,aSerials:TpvScene3DPlanetVolumePhysicsWords;const aMaximum:TpvInt32):TpvInt32;
       function Publish(const aTile:TpvInt32;const aSerial,aRevision:TpvUInt64;
                        const aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                        const aVertices:TpvVector3DynamicArray;
                        const aHeightStamp:TpvUInt64=0):Boolean;
       procedure Abandon(const aTile:TpvInt32;const aSerial:TpvUInt64);
       procedure Reset;
       function Get(const aTile:TpvInt32;out aData:TpvScene3DPlanetVolumePhysicsTileData):Boolean;
       function TakeChanges(out aTiles:TpvScene3DPlanetVolumePhysicsWords):TpvInt32;
       // The mesh of a tile as TakeChanges took it over last (under the same lock as the list of the changes, so that
       // all who build the collision mesh from one list of changes see one state of every tile, however the builds
       // publish meanwhile; what is published later is listed for the next TakeChanges); false where it had none
       function GetTaken(const aTile:TpvInt32;out aData:TpvScene3DPlanetVolumePhysicsTileData):Boolean;
       function CountDirty:TpvInt32;
       function CountRunning:TpvInt32;
       function Settled:Boolean;
       // Whether every published mesh was built after the last change of the volume of its tile, on either grid, and
       // the changes are taken over: unlike Settled not waiting for the half groups to be built on the grid of step 1
       // again, which changes nothing of the volume
       function Current:Boolean;
       // The changed tiles not yet taken, for the half groups (see JoinHalfGroup)
       // With aNewOnly, consume only external changes. Scheduling a transition must
       // not start a fresh flood or cancel another promotion on the next dispatch.
       function CopyDirty(out aTiles:TpvScene3DPlanetVolumePhysicsWords;const aNewOnly:Boolean=false):TpvInt32;
       // Join one connected component. Outside a gesture only extend existing groups.
       // Count old members against the limit, returning to full together on overflow.
       // The number of new members, or -1 where the component exceeds the limit.
       function JoinHalfGroup(const aTiles:array of TpvInt32;const aGesture:Boolean=true;const aMaximum:TpvInt32=$7fffffff):TpvInt32;
       // Every half group promoted: its tiles noted as changed, to be built on the grid of step 1 and published together
       // once each of them has its mesh of step 1 (see Publish); the count of the groups promoted
       function PromoteHalfGroups(const aIncludeHalving:Boolean=false):TpvInt32;
       // The step of the grid the running build of a tile is made on (see TakeDirty) and of its published mesh
       function RunningStep(const aTile:TpvInt32):TpvInt32;
       function PublishedStep(const aTile:TpvInt32):TpvInt32;
       // The state of the group of a tile, and how many groups there are
       function GroupState(const aTile:TpvInt32):TGroupState;
       function CountGroups:TpvInt32;
       // Which tiles whose collision mesh is due to be built again wait (keep their mesh as it is): every such tile next
       // to a tile that waits for a mesh of the volume made from the current heights (aWaiting, over the folds), and
       // every such tile next to a waiting one, until none is left, so that two neighbors never stand on two states of
       // the heights at their shared side (the deferred ones are taken over together once nothing waits around them).
       // One entry per tile in each array.
       class procedure DeferTiles(const aTileMapResolution:TpvInt32;const aDue,aWaiting:array of Boolean;var aDefer:array of Boolean); static;
      public
       property TileMapResolution:TpvInt32 read fTileMapResolution;
       // The step of the grid of every tile outside of a half group (1 by default)
       property FixedStep:TpvInt32 read fFixedStep write fFixedStep;
     end;

implementation

{ TpvScene3DPlanetVolumePhysicsTileBuilder }

// Copies what the build of aTile reads: the vertices of the physics around the tile (by aPhysicsVertex), and the table
// entries and pages of aSource within RegionPages of the tile, over the folds as the map wraps; the ground heights of
// the copied volume come from the copied vertices as those of the planet do (bilinear in the physics)
constructor TpvScene3DPlanetVolumePhysicsTileBuilder.Create(const aSource:TpvScene3DPlanetVolumeData;
                                                            const aTile,aPhysicsTileResolution:TpvInt32;
                                                            const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent;
                                                            const aStep:TpvInt32;
                                                            const aColumnHeight:TpvScene3DPlanetVolumeData.TColumnHeightEvent);
var X,Y,Z,PageX,PageY,WrappedX,WrappedY,PagesPerTile:TpvInt32;
    Entry:TpvUInt32;
    SourcePage,Page:TpvScene3DPlanetVolumeData.PPage;
    Mask:TpvUInt64;
begin
 inherited Create;

 fTileMapResolution:=aSource.TileMapResolution;
 fTile:=aTile;
 fTileX:=aTile mod fTileMapResolution;
 fTileY:=aTile div fTileMapResolution;
 fPhysicsTileResolution:=aPhysicsTileResolution;
 fPhysicsResolution:=fPhysicsTileResolution*fTileMapResolution;
 fStep:=Max(1,aStep);
 fSurfaceResolution:=aSource.ColumnResolution div fStep;
 fSurfaceSub:=Max(1,fSurfaceResolution div fPhysicsResolution);
 fSeamOnly:=false;
 fCut:=nil;
 fCountMissingVertices:=0;
 fCountCopiedPages:=0;
 fCountBlocks:=0;
 fCountCutSquares:=0;
 fCountVolumeTriangles:=0;
 fCountSurfaceTriangles:=0;
 fSurfaceSquares:=nil;
 fCountSurfaceSquares:=0;

 // The vertices of the physics around the tile, by their index within the map
 CopyPhysicsVertices(aPhysicsVertex);
 if fAverageRadius<=0.0 then begin
  fAverageRadius:=(aSource.BottomRadius+aSource.TopRadius)*0.5;
 end;

 // The copy of the volume, whose ground heights come from the copied vertices
 fVolume:=TpvScene3DPlanetVolumeData.Create(aSource.ColumnResolution,
                                            aSource.CountLevels,
                                            aSource.TileMapResolution,
                                            aSource.BottomRadius,
                                            aSource.TopRadius);
 // The ground heights of the columns without a page from the copied vertices, or from aColumnHeight where given (which
 // has to be safe on the thread of the build)
 if assigned(aColumnHeight) then begin
  fVolume.OnColumnHeight:=aColumnHeight;
 end else begin
  fVolume.OnColumnHeight:=ColumnHeight;
 end;

 // The pages within RegionPages of the tile, and per column of pages of that region the layers that hold anything
 PagesPerTile:=aSource.PagesPerTileAxis;
 fPageRegionX:=(fTileX*PagesPerTile)-RegionPages;
 fPageRegionY:=(fTileY*PagesPerTile)-RegionPages;
 fPageRegionSize:=PagesPerTile+(RegionPages*2);
 fPageMasks:=nil;
 SetLength(fPageMasks,fPageRegionSize*fPageRegionSize);
 fHasVolume:=false;
 for Y:=0 to fPageRegionSize-1 do begin
  for X:=0 to fPageRegionSize-1 do begin
   // The page under the middle of the unwrapped page, wrapped (a page maps onto a whole page over a fold)
   TpvScene3DPlanetVolumeData.WrapColumn(((fPageRegionX+X) shl TpvScene3DPlanetVolumeData.PageShift)+3,
                                         ((fPageRegionY+Y) shl TpvScene3DPlanetVolumeData.PageShift)+3,
                                         aSource.ColumnResolution,
                                         WrappedX,
                                         WrappedY);
   PageX:=WrappedX shr TpvScene3DPlanetVolumeData.PageShift;
   PageY:=WrappedY shr TpvScene3DPlanetVolumeData.PageShift;
   Mask:=0;
   for Z:=0 to aSource.PageLayers-1 do begin
    Entry:=aSource.GetEntry(PageX,PageY,Z) and TpvScene3DPlanetVolumeData.EntryPageMask;
    if Entry<>TpvScene3DPlanetVolumeData.EntryUntouched then begin
     if Z<64 then begin
      Mask:=Mask or (TpvUInt64(1) shl Z);
     end;
     if fVolume.GetEntry(PageX,PageY,Z)=TpvScene3DPlanetVolumeData.EntryUntouched then begin
      if Entry>=TpvScene3DPlanetVolumeData.EntryFirstPage then begin
       SourcePage:=aSource.FindPage(PageX,PageY,Z);
       Page:=fVolume.AcquirePage(PageX,PageY,Z,false);
       if assigned(SourcePage) and assigned(Page) then begin
        Move(SourcePage^,Page^,SizeOf(TpvScene3DPlanetVolumeData.TPage));
        Page^.ColorPage:=TpvScene3DPlanetVolumeData.ColorPageNone;
        inc(fCountCopiedPages);
       end;
      end else begin
       //fVolume.SetUniform(PageX,PageY,Z,Entry);
       fVolume.CopyUniformEntry(aSource,PageX,PageY,Z);
      end;
     end;
    end;
   end;
   fPageMasks[(Y*fPageRegionSize)+X]:=Mask;
   if (Mask<>0) and
      (X>=(RegionPages-1)) and (X<=(fPageRegionSize-RegionPages)) and
      (Y>=(RegionPages-1)) and (Y<=(fPageRegionSize-RegionPages)) then begin
    fHasVolume:=true;
   end;
  end;
 end;

end;

// Copies the vertices of the physics around aTile alone, for BuildSeam (the triangles of the volume made elsewhere)
constructor TpvScene3DPlanetVolumePhysicsTileBuilder.CreateSeam(const aColumnResolution,aTileMapResolution,aTile,aPhysicsTileResolution:TpvInt32;
                                                                const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent);
begin
 inherited Create;
 fTileMapResolution:=aTileMapResolution;
 fTile:=aTile;
 fTileX:=aTile mod fTileMapResolution;
 fTileY:=aTile div fTileMapResolution;
 fPhysicsTileResolution:=aPhysicsTileResolution;
 fPhysicsResolution:=fPhysicsTileResolution*fTileMapResolution;
 fStep:=1;
 fSurfaceResolution:=aColumnResolution;
 fSurfaceSub:=Max(1,fSurfaceResolution div fPhysicsResolution);
 fSeamOnly:=true;
 fCut:=nil;
 fVolume:=nil;
 fPageMasks:=nil;
 fHasVolume:=true;
 fCountMissingVertices:=0;
 fCountCopiedPages:=0;
 fCountBlocks:=0;
 fCountCutSquares:=0;
 fCountVolumeTriangles:=0;
 fCountSurfaceTriangles:=0;
 fSurfaceSquares:=nil;
 fCountSurfaceSquares:=0;
 CopyPhysicsVertices(aPhysicsVertex);
end;

// The vertices of the physics around the tile (RegionPhysicsVertices beyond each side), by their index within the
// map, and their mean radius
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.CopyPhysicsVertices(const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent);
var X,Y,Size,CountVertices,Index:TpvInt32;
    Sum:TpvDouble;
begin
 CountVertices:=sqr(fPhysicsTileResolution+(RegionPhysicsVertices*2)+1);
 Size:=1024;
 while Size<(CountVertices*2) do begin
  Size:=Size*2;
 end;
 fVertexMask:=Size-1;
 fVertexKeys:=nil;
 SetLength(fVertexKeys,Size);
 fVertexPositions:=nil;
 SetLength(fVertexPositions,Size);
 for Index:=0 to Size-1 do begin
  fVertexKeys[Index]:=-1;
 end;
 for Y:=(fTileY*fPhysicsTileResolution)-RegionPhysicsVertices to ((fTileY+1)*fPhysicsTileResolution)+RegionPhysicsVertices do begin
  for X:=(fTileX*fPhysicsTileResolution)-RegionPhysicsVertices to ((fTileX+1)*fPhysicsTileResolution)+RegionPhysicsVertices do begin
   AddPhysicsVertex(X,Y,aPhysicsVertex);
  end;
 end;
 Sum:=0.0;
 CountVertices:=0;
 for Index:=0 to Size-1 do begin
  if fVertexKeys[Index]>=0 then begin
   Sum:=Sum+fVertexPositions[Index].Length;
   inc(CountVertices);
  end;
 end;
 if CountVertices>0 then begin
  fAverageRadius:=Sum/CountVertices;
 end else begin
  fAverageRadius:=0.0;
 end;
end;

// Frees the copy
destructor TpvScene3DPlanetVolumePhysicsTileBuilder.Destroy;
begin
 FreeAndNil(fVolume);
 fVertexKeys:=nil;
 fVertexPositions:=nil;
 fPageMasks:=nil;
 fSurfaceSquares:=nil;
 inherited Destroy;
end;

// Copies the vertex of the physics at coordinates that may lie outside of the map, once
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.AddPhysicsVertex(const aX,aY:TpvInt32;
                                                                    const aPhysicsVertex:TpvScene3DPlanetVolumePhysicsVertexEvent);
var WrappedX,WrappedY,Key,Slot:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fPhysicsResolution,WrappedX,WrappedY);
 Key:=(WrappedY*fPhysicsResolution)+WrappedX;
 Slot:=TpvInt32((TpvUInt32(Key)*TpvUInt32(2654435761)) shr 7) and fVertexMask;
 while fVertexKeys[Slot]>=0 do begin
  if fVertexKeys[Slot]=Key then begin
   exit;
  end;
  Slot:=(Slot+1) and fVertexMask;
 end;
 fVertexKeys[Slot]:=Key;
 fVertexPositions[Slot]:=aPhysicsVertex(WrappedX,WrappedY);
end;

// The copied vertex of the physics at coordinates that may lie outside of the map; outside of the copied region (a
// fault, counted) a point at the mean radius of the copied ones
function TpvScene3DPlanetVolumePhysicsTileBuilder.PhysicsVertex(const aX,aY:TpvInt32):TpvVector3D;
var WrappedX,WrappedY,Key,Slot:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fPhysicsResolution,WrappedX,WrappedY);
 Key:=(WrappedY*fPhysicsResolution)+WrappedX;
 Slot:=TpvInt32((TpvUInt32(Key)*TpvUInt32(2654435761)) shr 7) and fVertexMask;
 while fVertexKeys[Slot]>=0 do begin
  if fVertexKeys[Slot]=Key then begin
   result:=fVertexPositions[Slot];
   exit;
  end;
  Slot:=(Slot+1) and fVertexMask;
 end;
 inc(fCountMissingVertices);
 result:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(WrappedX,WrappedY,fPhysicsResolution)*fAverageRadius;
end;

class function TpvScene3DPlanetVolumePhysicsTileBuilder.SquareRootResidual(const aC,aX:TpvFloat):TpvFloat;
var t,High,Low,Square,Cross,Rest:TpvFloat;
begin
 t:=aC*TpvFloat(4097.0);
 // Keep each rounding of meshSquareRootResidual, also with extended x87 intermediates.
 // In one expression the subtraction in parentheses may be exact and High then equals aC.
 //High:=t-(t-aC);
 High:=t-aC;
 High:=t-High;
 Low:=aC-High;
 Square:=High*High;
 //Cross:=(High*Low)*TpvFloat(2.0);
 Cross:=High*Low;
 Cross:=Cross*TpvFloat(2.0);
 Rest:=Low*Low;
 //result:=((aX-Square)-Cross)-Rest;
 result:=aX-Square;
 result:=result-Cross;
 result:=result-Rest;
end;

class function TpvScene3DPlanetVolumePhysicsTileBuilder.ExactSquareRoot(const aX:TpvFloat):TpvFloat;
var Approximate,Offset:TpvUInt32;
    Candidate,Best,Residual,BestResidual,Root:TpvFloat;
begin
 if aX<=0.0 then begin
  result:=0.0;
  exit;
 end;
 Root:=Sqrt(aX);
 Approximate:=PpvUInt32(Pointer(@Root))^-2;
 Best:=PpvFloat(Pointer(@Approximate))^;
 BestResidual:=abs(SquareRootResidual(Best,aX));
 for Offset:=1 to 4 do begin
  Approximate:=Approximate+1;
  Candidate:=PpvFloat(Pointer(@Approximate))^;
  Residual:=abs(SquareRootResidual(Candidate,aX));
  if Residual<BestResidual then begin
   Best:=Candidate;
   BestResidual:=Residual;
  end;
 end;
 result:=Best;
end;

// The length of a vertex of the physics in single precision as the physics pass works it out (meshPhysicsVertexHeight)
function TpvScene3DPlanetVolumePhysicsTileBuilder.PhysicsVertexHeight(const aX,aY:TpvInt32):TpvFloat;
var Vertex:TpvVector3D;
    x,y,z,Squared:TpvFloat;
begin
 Vertex:=PhysicsVertex(aX,aY);
 x:=Vertex.x;
 y:=Vertex.y;
 z:=Vertex.z;
 // Round each product and each sum as in the precise expression of meshPhysicsVertexHeight.
 //Squared:=((x*x)+(y*y))+(z*z);
 x:=x*x;
 y:=y*y;
 z:=z*z;
 Squared:=x+y;
 Squared:=Squared+z;
 result:=ExactSquareRoot(Squared);
end;

// The ground height of a column as the planet has it (bilinear over the lengths of the vertices of the physics around
// its direction), from the copied vertices: in single precision step by step as the physics pass works it out
// (volumeColumnHeightHook), the place on the grid of the physics the place on the map of the columns (the last row and
// column moved by half a column) times the ratio of both resolutions, exactly, as both are the same octahedral map
function TpvScene3DPlanetVolumePhysicsTileBuilder.ColumnHeight(const aColumnX,aColumnY,aResolution:TpvInt32):TpvFloat;
var //Direction:TpvVector3D;
    //u,v:TpvDouble;
    Last:TpvInt32;
    Ratio,x,y,fx,fy,OneMinusX,OneMinusY,Left,Right,Lower,Upper:TpvFloat;
    ix,iy:TpvInt32;
begin
 //Direction:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(aColumnX,aColumnY,aResolution);
 //TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedEncode(Direction,u,v);
 Last:=aResolution-1;
 x:=aColumnX;
 y:=aColumnY;
 if aColumnX=Last then begin
  x:=x-TpvFloat(0.5);
  if aColumnY=Last then begin
   y:=y-TpvFloat(0.5);
  end;
 end else if aColumnY=Last then begin
  y:=y-TpvFloat(0.5);
 end;
 Ratio:=TpvFloat(fPhysicsResolution)/TpvFloat(aResolution);
 x:=x*Ratio;
 y:=y*Ratio;
 ix:=Trunc(x);
 if ix>x then begin
  dec(ix);
 end;
 iy:=Trunc(y);
 if iy>y then begin
  dec(iy);
 end;
 fx:=x-TpvFloat(ix);
 fy:=y-TpvFloat(iy);
 OneMinusX:=TpvFloat(1.0)-fx;
 OneMinusY:=TpvFloat(1.0)-fy;
 // Each product rounds before the addition in volumeColumnHeightHook. One bit here
 // can change the side of a level in SampleSpecial and with it the cut of a whole square.
 //Lower:=(PhysicsVertexHeight(ix,iy)*OneMinusX)+(PhysicsVertexHeight(ix+1,iy)*fx);
 //Upper:=(PhysicsVertexHeight(ix,iy+1)*OneMinusX)+(PhysicsVertexHeight(ix+1,iy+1)*fx);
 //result:=(Lower*OneMinusY)+(Upper*fy);
 Left:=PhysicsVertexHeight(ix,iy)*OneMinusX;
 Right:=PhysicsVertexHeight(ix+1,iy)*fx;
 Lower:=Left+Right;
 Left:=PhysicsVertexHeight(ix,iy+1)*OneMinusX;
 Right:=PhysicsVertexHeight(ix+1,iy+1)*fx;
 Upper:=Left+Right;
 Lower:=Lower*OneMinusY;
 Upper:=Upper*fy;
 result:=Lower+Upper;
end;

// The square of the physics along one axis that a coordinate of the surface of the columns lies in, and where within
// it (0 to 1). Both grids put their last column (row) half of one of their columns before the fold; the square of the
// physics beyond its last column is the band over the fold to the mirrored last column, three halves of a column of
// the physics on each side.
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.PhysicsAxis(const aSurface:TpvInt32;const aLast:Boolean;
                                                               out aSquare:TpvInt32;out aFraction:TpvDouble);
var Position,LastVertex:TpvDouble;
begin
 if aLast then begin
  Position:=(aSurface-0.5)/fSurfaceSub;
 end else begin
  Position:=aSurface/fSurfaceSub;
 end;
 LastVertex:=fPhysicsResolution-1.5;
 if Position>LastVertex then begin
  aSquare:=fPhysicsResolution-1;
  aFraction:=Min((Position-LastVertex)/3.0,1.0);
 end else if Position>=(fPhysicsResolution-2) then begin
  aSquare:=fPhysicsResolution-2;
  aFraction:=Min((Position-(fPhysicsResolution-2))*2.0,1.0);
 end else begin
  aSquare:=Min(Max(Trunc(Position),0),fPhysicsResolution-2);
  aFraction:=Position-aSquare;
 end;
end;

// The vertex of the surface of the columns at its coordinates within the map: on the surface of the physics, linear
// within the triangle of the square of the physics it lies in (see the unit comment); the normal outwards from the
// planet center
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.SurfaceVertex(const aX,aY:TpvInt32;out aPosition,aNormal:TpvVector3D);
var SquareX,SquareY,WrappedX,WrappedY:TpvInt32;
    t,s:TpvDouble;
    P00,P10,P01,P11:TpvVector3D;
begin
 PhysicsAxis(aX,aX=(fSurfaceResolution-1),SquareX,t);
 PhysicsAxis(aY,aY=(fSurfaceResolution-1),SquareY,s);
 // A square of the band over the fold at its second place: the same four corners as at its place drawn, the other
 // way round, so that the point lies within the triangles drawn (the second place has the other diagonal)
 if not TpvScene3DPlanetSurfaceGrid.SquareDrawn(SquareX,SquareY,1,fPhysicsResolution) then begin
  if (SquareX=(fPhysicsResolution-1)) and (SquareY<(fPhysicsResolution-1)) then begin
   SquareY:=(fPhysicsResolution-2)-SquareY;
   t:=1.0-t;
   s:=1.0-s;
  end else if (SquareY=(fPhysicsResolution-1)) and (SquareX<(fPhysicsResolution-1)) then begin
   SquareX:=(fPhysicsResolution-2)-SquareX;
   t:=1.0-t;
   s:=1.0-s;
  end;
 end;
 TpvScene3DPlanetSurfaceGrid.WrapVertex(SquareX,SquareY,1,fPhysicsResolution,WrappedX,WrappedY);
 P00:=PhysicsVertex(WrappedX,WrappedY);
 TpvScene3DPlanetSurfaceGrid.WrapVertex(SquareX+1,SquareY,1,fPhysicsResolution,WrappedX,WrappedY);
 P10:=PhysicsVertex(WrappedX,WrappedY);
 TpvScene3DPlanetSurfaceGrid.WrapVertex(SquareX,SquareY+1,1,fPhysicsResolution,WrappedX,WrappedY);
 P01:=PhysicsVertex(WrappedX,WrappedY);
 TpvScene3DPlanetSurfaceGrid.WrapVertex(SquareX+1,SquareY+1,1,fPhysicsResolution,WrappedX,WrappedY);
 P11:=PhysicsVertex(WrappedX,WrappedY);
 if TpvScene3DPlanetSurfaceGrid.SquareDiagonal(SquareX,SquareY,1,fPhysicsResolution) then begin
  // Triangles (00, 10, 11) and (00, 11, 01)
  if t>=s then begin
   aPosition:=P00+((P10-P00)*t)+((P11-P10)*s);
  end else begin
   aPosition:=P00+((P01-P00)*s)+((P11-P01)*t);
  end;
 end else begin
  // Triangles (00, 10, 01) and (10, 11, 01)
  if (t+s)<=1.0 then begin
   aPosition:=P00+((P10-P00)*t)+((P01-P00)*s);
  end else begin
   aPosition:=P11+((P01-P11)*(1.0-t))+((P10-P11)*(1.0-s));
  end;
 end;
 aNormal:=aPosition.Normalize;
end;

// The square of the physics a square of the surface of the columns lies in, as drawn (of the two places of a square of
// the band the one drawn); false where it lies in the square of the band in the middle of a fold, which has no area
function TpvScene3DPlanetVolumePhysicsTileBuilder.PhysicsSquareOfSurfaceSquare(const aX,aY:TpvInt32;out aPhysicsX,aPhysicsY:TpvInt32):Boolean;
var Fraction:TpvDouble;
    Last:TpvInt32;
begin
 // By its lowest corner, which lies on the lowest side of its square of the physics or within it; the squares of the
 // surface between the last column (row) of the physics and the fold lie in the square of the band
 PhysicsAxis(aX,false,aPhysicsX,Fraction);
 PhysicsAxis(aY,false,aPhysicsY,Fraction);
 if aX>=(fSurfaceResolution-Max(1,(3*fSurfaceSub) div 2)) then begin
  aPhysicsX:=fPhysicsResolution-1;
 end;
 if aY>=(fSurfaceResolution-Max(1,(3*fSurfaceSub) div 2)) then begin
  aPhysicsY:=fPhysicsResolution-1;
 end;
 Last:=fPhysicsResolution-1;
 if not TpvScene3DPlanetSurfaceGrid.SquareDrawn(aPhysicsX,aPhysicsY,1,fPhysicsResolution) then begin
  if (aPhysicsX=Last) and (aPhysicsY<Last) then begin
   aPhysicsY:=(fPhysicsResolution-2)-aPhysicsY;
  end else if (aPhysicsY=Last) and (aPhysicsX<Last) then begin
   aPhysicsX:=(fPhysicsResolution-2)-aPhysicsX;
  end;
 end;
 result:=TpvScene3DPlanetSurfaceGrid.SquareDrawn(aPhysicsX,aPhysicsY,1,fPhysicsResolution);
end;

// The layers holding anything of the column of pages at unwrapped page coordinates of the copied region (none outside)
function TpvScene3DPlanetVolumePhysicsTileBuilder.PageMaskAt(const aPageX,aPageY:TpvInt32):TpvUInt64;
var X,Y:TpvInt32;
begin
 X:=aPageX-fPageRegionX;
 Y:=aPageY-fPageRegionY;
 if (X>=0) and (Y>=0) and (X<fPageRegionSize) and (Y<fPageRegionSize) then begin
  result:=fPageMasks[(Y*fPageRegionSize)+X];
 end else begin
  result:=0;
 end;
end;

// Whether any page within the unwrapped page coordinates and the page layers holds anything
function TpvScene3DPlanetVolumePhysicsTileBuilder.VolumeNear(const aPageX0,aPageY0,aPageX1,aPageY1,aLevel0,aLevel1:TpvInt32):Boolean;
var X,Y,Low,High:TpvInt32;
    Mask,Levels:TpvUInt64;
begin
 Low:=Max(aLevel0,0);
 High:=Min(aLevel1,63);
 if Low>High then begin
  result:=false;
  exit;
 end;
 if (High-Low)>=63 then begin
  Levels:=TpvUInt64($ffffffffffffffff);
 end else begin
  Levels:=((TpvUInt64(1) shl ((High-Low)+1))-1) shl Low;
 end;
 Mask:=0;
 for Y:=aPageY0 to aPageY1 do begin
  for X:=aPageX0 to aPageX1 do begin
   Mask:=Mask or PageMaskAt(X,Y);
  end;
 end;
 result:=(Mask and Levels)<>0;
end;

// Notes a square of the surface of the columns whose square of the physics lies in the tile, with its cut. A square of
// the band of the surface over a fold (the last column or row of the columns) has its half beyond the fold in the
// square of the physics of its twin place, which can be another one than that of its own place: both sides of the
// band are skewed by one row over the fold, the band of the surface by one of its rows, the band of the physics by one
// of its rows, so that within the squares of the physics, whose corners the vertices of the surface are placed by,
// the two halves of such a square lie up to a square apart. Such a square is noted where either of its squares of the
// physics lies in the tile (each of them, the other one -1 where it lies in another tile).
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.AddSurfaceSquare(const aX,aY:TpvInt32);
var PhysicsX,PhysicsY,BeyondX,BeyondY,PageX,PageY,ColumnsPerSquare,Last,Own,Beyond:TpvInt32;
    SurfaceSquare:^TSurfaceSquare;
    Near,HasOwn,HasBeyond:Boolean;
begin
 if not TpvScene3DPlanetSurfaceGrid.SquareDrawn(aX,aY,1,fSurfaceResolution) then begin
  exit;
 end;
 HasOwn:=PhysicsSquareOfSurfaceSquare(aX,aY,PhysicsX,PhysicsY);
 // The half beyond the fold of a square of the band, by the lowest corner of its twin place (not at the pole)
 Last:=fSurfaceResolution-1;
 HasBeyond:=false;
 if (aX=Last) and (aY<Last) then begin
  HasBeyond:=PhysicsSquareOfSurfaceSquare(aX,(fSurfaceResolution-2)-aY,BeyondX,BeyondY);
 end else if (aY=Last) and (aX<Last) then begin
  HasBeyond:=PhysicsSquareOfSurfaceSquare((fSurfaceResolution-2)-aX,aY,BeyondX,BeyondY);
 end;
 Own:=-1;
 if HasOwn and ((PhysicsX div fPhysicsTileResolution)=fTileX) and ((PhysicsY div fPhysicsTileResolution)=fTileY) then begin
  Own:=((PhysicsY-(fTileY*fPhysicsTileResolution))*fPhysicsTileResolution)+(PhysicsX-(fTileX*fPhysicsTileResolution));
 end;
 Beyond:=-1;
 if HasBeyond and ((BeyondX div fPhysicsTileResolution)=fTileX) and ((BeyondY div fPhysicsTileResolution)=fTileY) then begin
  Beyond:=((BeyondY-(fTileY*fPhysicsTileResolution))*fPhysicsTileResolution)+(BeyondX-(fTileX*fPhysicsTileResolution));
  if Beyond=Own then begin
   Beyond:=-1;
  end;
 end;
 if (Own<0) and (Beyond<0) then begin
  exit;
 end;
 if length(fSurfaceSquares)<=fCountSurfaceSquares then begin
  SetLength(fSurfaceSquares,(fCountSurfaceSquares*2)+256);
 end;
 SurfaceSquare:=@fSurfaceSquares[fCountSurfaceSquares];
 inc(fCountSurfaceSquares);
 SurfaceSquare^.X:=aX;
 SurfaceSquare^.Y:=aY;
 SurfaceSquare^.PhysicsSquare:=Own;
 SurfaceSquare^.PhysicsSquareBeyond:=Beyond;
 // A square away from every page with something in it, and away from the folds, is never cut (without a copy of the
 // volume every square is asked)
 if fSeamOnly then begin
  Near:=true;
 end else begin
  ColumnsPerSquare:=fStep;
  PageX:=(aX*ColumnsPerSquare) shr TpvScene3DPlanetVolumeData.PageShift;
  PageY:=(aY*ColumnsPerSquare) shr TpvScene3DPlanetVolumeData.PageShift;
  Near:=(aX>=(fSurfaceResolution-8)) or (aY>=(fSurfaceResolution-8)) or (aX<8) or (aY<8) or
        VolumeNear(PageX-1,PageY-1,PageX+1,PageY+1,0,63);
 end;
 if Near then begin
  SurfaceSquare^.Cut[0]:=fCut(aX,aY,false);
  SurfaceSquare^.Cut[1]:=fCut(aX,aY,true);
 end else begin
  SurfaceSquare^.Cut[0]:=false;
  SurfaceSquare^.Cut[1]:=false;
 end;
end;

// Whether a block can have triangles. A ring belongs to the block that contains the start of the band of its square,
// even where the whole block has one sign. Any other triangle needs a change of sign along an edge of a cell the block
// owns. (The four corner columns were no safe bound of the ground inside the block, and the squares around the block
// were not the ones whose ring it owns.)
function TpvScene3DPlanetVolumePhysicsTileBuilder.BlockMayHaveSurface(const aMesher:TpvScene3DPlanetVolumeMesher;
                                                                     const aBlockX,aBlockY,aBlockZ,aBlockColumns:TpvInt32):Boolean;
var X0,Y0,Z0,X,Y,Level,Low,High,Start:TpvInt32;
    Positive:Boolean;
begin
 X0:=aBlockX*aBlockColumns;
 Y0:=aBlockY*aBlockColumns;
 Z0:=aBlockZ*aBlockColumns;
 result:=true;
 if (aBlockX=0) or (aBlockY=0) or (aBlockX=(aMesher.BlocksPerAxis-1)) or (aBlockY=(aMesher.BlocksPerAxis-1)) then begin
  exit;
 end;
 for Y:=Y0 div fStep to ((Y0+aBlockColumns) div fStep)-1 do begin
  for X:=X0 div fStep to ((X0+aBlockColumns) div fStep)-1 do begin
   if aMesher.SquareCut(X,Y) and not aMesher.SquareSpecial(X,Y) and aMesher.SquareBand(X,Y,Low,High) then begin
    Start:=Min(Max(((Low+(fStep-1)) div fStep)-1,0),aMesher.CountCells-1);
    if (Start div TpvScene3DPlanetVolumeMesher.BlockCells)=aBlockZ then begin
     exit;
    end;
   end;
  end;
 end;
 Positive:=fVolume.GetValue(X0,Y0,Z0)>0.0;
 for Y:=Y0 to Y0+aBlockColumns do begin
  for X:=X0 to X0+aBlockColumns do begin
   for Level:=Z0 to Z0+aBlockColumns do begin
    if (fVolume.GetValue(X,Y,Level)>0.0)<>Positive then begin
     exit;
    end;
   end;
  end;
 end;
 result:=false;
end;

{function TpvScene3DPlanetVolumePhysicsTileBuilder.BlockMayHaveSurface(const aMesher:TpvScene3DPlanetVolumeMesher;
                                                                     const aBlockX,aBlockY,aBlockZ,aBlockColumns:TpvInt32):Boolean;
var X0,Y0,Z0,ColumnX,ColumnY,Level,Corner,SquareX,SquareY:TpvInt32;
    Low,High,Height,Apart,Value,Plain:TpvDouble;
    Positive,Negative,NearGround,Edited:Boolean;
begin
 result:=true;
 X0:=aBlockX*aBlockColumns;
 Y0:=aBlockY*aBlockColumns;
 Z0:=aBlockZ*aBlockColumns;
 Apart:=fVolume.Band*2.0;
 Low:=fVolume.LevelRadius(Z0-fStep)-Apart;
 High:=fVolume.LevelRadius(Z0+aBlockColumns+fStep)+Apart;
 NearGround:=false;
 for Corner:=0 to 3 do begin
  Height:=fVolume.GetComposeHeight(X0+((Corner and 1)*aBlockColumns),Y0+((Corner shr 1)*aBlockColumns),Z0);
  if (Height>=Low) and (Height<=High) then begin
   NearGround:=true;
   break;
  end;
 end;
 if NearGround then begin
  for SquareY:=(Y0 div fStep)-1 to ((Y0+aBlockColumns) div fStep) do begin
   for SquareX:=(X0 div fStep)-1 to ((X0+aBlockColumns) div fStep) do begin
    if (SquareX>=0) and (SquareY>=0) and (SquareX<aMesher.Resolution) and (SquareY<aMesher.Resolution) and
       aMesher.SquareCut(SquareX,SquareY) then begin
     exit;
    end;
   end;
  end;
 end;
 // (near the ground the change of sign has to come with a sample worked on, else it is the ground of the height map,
 // which stands for the surface where no square is cut; a heap on the ground within the band has such samples)
 Positive:=false;
 Negative:=false;
 Edited:=not NearGround;
 for ColumnY:=Y0-fStep to Y0+aBlockColumns+fStep do begin
  for ColumnX:=X0-fStep to X0+aBlockColumns+fStep do begin
   if NearGround then begin
    Height:=fVolume.GetComposeHeight(ColumnX,ColumnY,Z0);
   end else begin
    Height:=0.0;
   end;
   for Level:=Z0-fStep to Z0+aBlockColumns+fStep do begin
    Value:=fVolume.GetValue(ColumnX,ColumnY,Level);
    if Value>0.0 then begin
     Positive:=true;
    end else begin
     Negative:=true;
    end;
    if (not Edited) and (Level>0) and (Level<(fVolume.CountLevels-1)) then begin
     Plain:=Min(Max(fVolume.LevelRadius(Level)-Height,-TpvScene3DPlanetVolumeData.GroundRange),TpvScene3DPlanetVolumeData.GroundRange);
     if abs(Plain)<TpvScene3DPlanetVolumeData.MinimumValue then begin
      Plain:=TpvScene3DPlanetVolumeData.MinimumValue;
     end;
     if abs(Value-Plain)>TpvScene3DPlanetVolumeMesher.EditThreshold then begin
      Edited:=true;
     end;
    end;
    if Positive and Negative and Edited then begin
     exit;
    end;
   end;
  end;
 end;
 result:=false;
end;}

// The squares of the physics drawn in a tile at the finest step (as many as the tile has pairs of triangles)
class function TpvScene3DPlanetVolumePhysicsTileBuilder.TileSquareCount(const aTileX,aTileY,aTileResolution,aTileMapResolution:TpvInt32):TpvInt32;
var X,Y,Resolution:TpvInt32;
begin
 result:=0;
 Resolution:=aTileResolution*aTileMapResolution;
 for Y:=aTileY*aTileResolution to ((aTileY+1)*aTileResolution)-1 do begin
  for X:=aTileX*aTileResolution to ((aTileX+1)*aTileResolution)-1 do begin
   if TpvScene3DPlanetSurfaceGrid.SquareDrawn(X,Y,1,Resolution) then begin
    inc(result);
   end;
  end;
 end;
end;

// The pairs of facing triangles of the same corners taken out, see the declaration: the corners keyed on a grid of a
// hundredth of a millimeter, each triangle by its keys in the turn that starts at its smallest one, sorted by its keys
// in ascending order, two triangles of the same keys and opposite turns removed
class procedure TpvScene3DPlanetVolumePhysicsTileBuilder.RemoveFacingPairs(var aVertices:TpvVector3DynamicArray;var aCountVertices:TpvInt32;
                                                                         const aFirst:TpvInt32);
const KeyScale=1e5;
      SameCornerDistance=1e-5;
type TCornerKey=array[0..2] of TpvInt64;
     TTriangleKey=record
      Corners:array[0..2] of TCornerKey; // in ascending order
      Turn:TpvInt32; // 1 or -1
      Index:TpvInt32;
      Removed:Boolean;
     end;
     TTriangleKeys=array of TTriangleKey;
     TOrder=array of TpvInt32;
var Keys:TTriangleKeys;
    Order:TOrder;
    CountTriangles,Index,Other,Corner,Gap,Value,Smallest,Kept:TpvInt32;
    Turned:array[0..2] of TCornerKey;
    Removed:Boolean;

 function KeyOf(const aVertex:TpvVector3):TCornerKey;
 begin
  result[0]:=Round(aVertex.x*KeyScale);
  result[1]:=Round(aVertex.y*KeyScale);
  result[2]:=Round(aVertex.z*KeyScale);
 end;

 function CompareCorner(const aA,aB:TCornerKey):TpvInt32;
 var Axis:TpvInt32;
 begin
  for Axis:=0 to 2 do begin
   if aA[Axis]<aB[Axis] then begin
    result:=-1;
    exit;
   end else if aA[Axis]>aB[Axis] then begin
    result:=1;
    exit;
   end;
  end;
  result:=0;
 end;

 function CompareTriangle(const aA,aB:TpvInt32):TpvInt32;
 var CornerIndex:TpvInt32;
 begin
  for CornerIndex:=0 to 2 do begin
   result:=CompareCorner(Keys[aA].Corners[CornerIndex],Keys[aB].Corners[CornerIndex]);
   if result<>0 then begin
    exit;
   end;
  end;
  result:=0;
 end;

begin
 CountTriangles:=(aCountVertices-aFirst) div 3;
 if CountTriangles<1 then begin
  exit;
 end;
 Removed:=false;
 Keys:=nil;
 SetLength(Keys,CountTriangles);
 for Index:=0 to CountTriangles-1 do begin
  for Corner:=0 to 2 do begin
   Turned[Corner]:=KeyOf(aVertices[aFirst+(Index*3)+Corner]);
  end;
  // The turn from the smallest corner on: ascending (1) or descending (-1) in the other two
  Smallest:=0;
  for Corner:=1 to 2 do begin
   if CompareCorner(Turned[Corner],Turned[Smallest])<0 then begin
    Smallest:=Corner;
   end;
  end;
  if CompareCorner(Turned[(Smallest+1) mod 3],Turned[(Smallest+2) mod 3])<0 then begin
   Keys[Index].Turn:=1;
   Keys[Index].Corners[1]:=Turned[(Smallest+1) mod 3];
   Keys[Index].Corners[2]:=Turned[(Smallest+2) mod 3];
  end else begin
   Keys[Index].Turn:=-1;
   Keys[Index].Corners[1]:=Turned[(Smallest+2) mod 3];
   Keys[Index].Corners[2]:=Turned[(Smallest+1) mod 3];
  end;
  Keys[Index].Corners[0]:=Turned[Smallest];
  Keys[Index].Index:=Index;
  // Two corners at the same place: no area (by their keys, or within a hundredth of a millimeter where the two fall
  // on either side of a step of the grid of the keys, as single precision places the mirrored vertices of the middle
  // of a fold a unit of the last place apart)
  Keys[Index].Removed:=(CompareCorner(Keys[Index].Corners[0],Keys[Index].Corners[1])=0) or
                       (CompareCorner(Keys[Index].Corners[1],Keys[Index].Corners[2])=0) or
                       ((aVertices[aFirst+(Index*3)+0]-aVertices[aFirst+(Index*3)+1]).Length<=SameCornerDistance) or
                       ((aVertices[aFirst+(Index*3)+1]-aVertices[aFirst+(Index*3)+2]).Length<=SameCornerDistance) or
                       ((aVertices[aFirst+(Index*3)+2]-aVertices[aFirst+(Index*3)+0]).Length<=SameCornerDistance);
  if Keys[Index].Removed then begin
   Removed:=true;
  end;
 end;
 // Sorted by the keys (shell sort)
 Order:=nil;
 SetLength(Order,CountTriangles);
 for Index:=0 to CountTriangles-1 do begin
  Order[Index]:=Index;
 end;
 Gap:=1;
 while Gap<(CountTriangles div 3) do begin
  Gap:=(Gap*3)+1;
 end;
 while Gap>=1 do begin
  for Index:=Gap to CountTriangles-1 do begin
   Value:=Order[Index];
   Other:=Index;
   while (Other>=Gap) and (CompareTriangle(Order[Other-Gap],Value)>0) do begin
    Order[Other]:=Order[Other-Gap];
    dec(Other,Gap);
   end;
   Order[Other]:=Value;
  end;
  Gap:=Gap div 3;
 end;
 // Facing pairs within each run of the same keys
 Index:=0;
 while Index<CountTriangles do begin
  Other:=Index+1;
  while (Other<CountTriangles) and (CompareTriangle(Order[Index],Order[Other])=0) do begin
   inc(Other);
  end;
  for Value:=Index to Other-1 do begin
   if not Keys[Order[Value]].Removed then begin
    for Gap:=Value+1 to Other-1 do begin
     if (not Keys[Order[Gap]].Removed) and (Keys[Order[Gap]].Turn<>Keys[Order[Value]].Turn) then begin
      Keys[Order[Value]].Removed:=true;
      Keys[Order[Gap]].Removed:=true;
      Removed:=true;
      break;
     end;
    end;
   end;
  end;
  Index:=Other;
 end;
 if not Removed then begin
  exit;
 end;
 // The rest moved together in their order
 Kept:=0;
 for Index:=0 to CountTriangles-1 do begin
  if not Keys[Index].Removed then begin
   if Kept<>Index then begin
    for Corner:=0 to 2 do begin
     aVertices[aFirst+(Kept*3)+Corner]:=aVertices[aFirst+(Index*3)+Corner];
    end;
   end;
   inc(Kept);
  end;
 end;
 aCountVertices:=aFirst+(Kept*3);
end;

// Appends a vertex to the triangles of a tile
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.AddSeamVertex(var aVertices:TpvVector3DynamicArray;var aCountVertices:TpvInt32;
                                                                  const aPosition:TpvVector3D);
begin
 if length(aVertices)<=aCountVertices then begin
  SetLength(aVertices,(aCountVertices*2)+768);
 end;
 aVertices[aCountVertices]:=TpvVector3.InlineableCreate(aPosition.x,aPosition.y,aPosition.z);
 inc(aCountVertices);
end;

// The seam of the tile, see the declaration: the squares of the surface of the columns within the squares of the
// physics of the tile with their cut by aCut, the squares of the physics with any of them cut, their bits, and the
// triangles of the squares of the surface within them that are not cut
procedure TpvScene3DPlanetVolumePhysicsTileBuilder.BuildSeam(const aCut:TpvScene3DPlanetVolumePhysicsCutEvent;
                                                            out aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                                                            var aVertices:TpvVector3DynamicArray;
                                                            var aCountVertices:TpvInt32);
const MeshletSquaresPerSide=8;
//var CutSquares:TFlags;
var CutSquares,TransitionSquares:TFlags;
    Index,TriangleIndex,Corner,X,Y,Band,SquareX,SquareY,Left,Top,PerSide,Meshlet,MeshletX,MeshletY,SquareI,SquareJ,
    Bit,WrappedX,WrappedY:TpvInt32;
    SurfaceSquare:^TSurfaceSquare;
    Position,Normal:TpvVector3D;
    Corners:array[0..3] of TpvInt32;
    TriangleCorners:array[0..2] of TpvInt32;
    Diagonal:Boolean;

 // If a square straddles two tiles and both remove the ground under it, the tile of its own side
 // already emits the whole square. Only the tile beyond the fold needs this check. Visit the short
 // strips of the physics square and its mirror, including the drawn twins of undrawn band squares.
 function OwnSideCut(const aX,aY:TpvInt32):Boolean;
 var OwnX,OwnY,Row,Side,First,Along,Across,TestX,TestY,PhysicsX,PhysicsY:TpvInt32;
 begin
  result:=false;
  if not PhysicsSquareOfSurfaceSquare(aX,aY,OwnX,OwnY) then begin
   exit;
  end;
  if aX=(fSurfaceResolution-1) then begin
   Row:=OwnY;
  end else begin
   Row:=OwnX;
  end;
  for Side:=0 to 1 do begin
   if Side=0 then begin
    First:=Row*fSurfaceSub;
   end else begin
    First:=((fPhysicsResolution-2)-Row)*fSurfaceSub;
   end;
   for Along:=First to (First+fSurfaceSub)-1 do begin
    for Across:=fSurfaceResolution-Band to fSurfaceResolution-1 do begin
     if aX=(fSurfaceResolution-1) then begin
      TestX:=Across;
      TestY:=Along;
     end else begin
      TestX:=Along;
      TestY:=Across;
     end;
     if PhysicsSquareOfSurfaceSquare(TestX,TestY,PhysicsX,PhysicsY) and (PhysicsX=OwnX) and (PhysicsY=OwnY) then begin
      if not TpvScene3DPlanetSurfaceGrid.SquareDrawn(TestX,TestY,1,fSurfaceResolution) then begin
       if TestX=(fSurfaceResolution-1) then begin
        TestY:=(fSurfaceResolution-2)-TestY;
       end else begin
        TestX:=(fSurfaceResolution-2)-TestX;
       end;
      end;
      if TpvScene3DPlanetSurfaceGrid.SquareDrawn(TestX,TestY,1,fSurfaceResolution) and
         (fCut(TestX,TestY,false) or fCut(TestX,TestY,true)) then begin
       result:=true;
       exit;
      end;
     end;
    end;
   end;
  end;
 end;

 // Whether the square of the physics of the tile at aSquareI, aSquareJ (within the tile) is cut, false beyond the tile
 function SquareCut(const aSquareI,aSquareJ:TpvInt32):Boolean;
 begin
  result:=(aSquareI>=0) and (aSquareJ>=0) and (aSquareI<fPhysicsTileResolution) and (aSquareJ<fPhysicsTileResolution) and
          CutSquares[(aSquareJ*fPhysicsTileResolution)+aSquareI];
 end;

 // The triangle of the height map of a transition square at aSquareI, aSquareJ with the corners aCorner0..2 (0 to 3, x
 // in the lowest bit), facing as the height map: as it is, but with each of its sides that a cut square lies beyond
 // split at the vertices of the surface of the columns on it, as a fan around its middle
 procedure AddTransitionTriangle(const aSquareI,aSquareJ,aCorner0,aCorner1,aCorner2:TpvInt32);
 var Side,CornerA,CornerB,Step,CountPoints,PointIndex:TpvInt32;
     PointsX,PointsY:array of TpvInt32;
     TriangleCornerIndices:array[0..2] of TpvInt32;
     Middle,Position,Normal:TpvVector3D;
     Split:Boolean;
  function CornerX(const aCorner:TpvInt32):TpvInt32;
  begin
   result:=(Left+aSquareI+(aCorner and 1))*fSurfaceSub;
  end;
  function CornerY(const aCorner:TpvInt32):TpvInt32;
  begin
   result:=(Top+aSquareJ+(aCorner shr 1))*fSurfaceSub;
  end;
  function SideCut(const aCornerA,aCornerB:TpvInt32):Boolean;
  begin
   // The sides of the square by their corners; the diagonal has no square beyond it
   if (aCornerA+aCornerB)=1 then begin
    result:=SquareCut(aSquareI,aSquareJ-1);
   end else if (aCornerA+aCornerB)=5 then begin
    result:=SquareCut(aSquareI,aSquareJ+1);
   end else if ((aCornerA=0) and (aCornerB=2)) or ((aCornerA=2) and (aCornerB=0)) then begin
    result:=SquareCut(aSquareI-1,aSquareJ);
   end else if ((aCornerA=1) and (aCornerB=3)) or ((aCornerA=3) and (aCornerB=1)) then begin
    result:=SquareCut(aSquareI+1,aSquareJ);
   end else begin
    result:=false;
   end;
  end;
 begin
  TriangleCornerIndices[0]:=aCorner0;
  TriangleCornerIndices[1]:=aCorner1;
  TriangleCornerIndices[2]:=aCorner2;
  PointsX:=nil;
  PointsY:=nil;
  SetLength(PointsX,3*fSurfaceSub);
  SetLength(PointsY,3*fSurfaceSub);
  CountPoints:=0;
  Split:=false;
  for Side:=0 to 2 do begin
   CornerA:=TriangleCornerIndices[Side];
   CornerB:=TriangleCornerIndices[(Side+1) mod 3];
   PointsX[CountPoints]:=CornerX(CornerA);
   PointsY[CountPoints]:=CornerY(CornerA);
   inc(CountPoints);
   if SideCut(CornerA,CornerB) then begin
    for Step:=1 to fSurfaceSub-1 do begin
     PointsX[CountPoints]:=CornerX(CornerA)+(((CornerX(CornerB)-CornerX(CornerA)) div fSurfaceSub)*Step);
     PointsY[CountPoints]:=CornerY(CornerA)+(((CornerY(CornerB)-CornerY(CornerA)) div fSurfaceSub)*Step);
     inc(CountPoints);
     Split:=true;
    end;
   end;
  end;
  if Split then begin
   Middle:=TpvVector3D.Create(0.0,0.0,0.0);
   for Side:=0 to 2 do begin
    SurfaceVertex(CornerX(TriangleCornerIndices[Side]),CornerY(TriangleCornerIndices[Side]),Position,Normal);
    Middle:=Middle+Position;
   end;
   Middle:=Middle*(1.0/3.0);
   for PointIndex:=0 to CountPoints-1 do begin
    AddSeamVertex(aVertices,aCountVertices,Middle);
    SurfaceVertex(PointsX[PointIndex],PointsY[PointIndex],Position,Normal);
    AddSeamVertex(aVertices,aCountVertices,Position);
    SurfaceVertex(PointsX[(PointIndex+1) mod CountPoints],PointsY[(PointIndex+1) mod CountPoints],Position,Normal);
    AddSeamVertex(aVertices,aCountVertices,Position);
    inc(fCountSurfaceTriangles);
   end;
  end else begin
   for Side:=0 to 2 do begin
    SurfaceVertex(CornerX(TriangleCornerIndices[Side]),CornerY(TriangleCornerIndices[Side]),Position,Normal);
    AddSeamVertex(aVertices,aCountVertices,Position);
   end;
   inc(fCountSurfaceTriangles);
  end;
 end;

begin
 fCut:=aCut;
 fCountCutSquares:=0;
 fCountSurfaceTriangles:=0;
 fCountSurfaceSquares:=0;
 aCutTriangles:=nil;
 try

  // The squares of the surface of the columns within the squares of the physics of the tile: those under the tile,
  // and in the last column (row) of tiles those of the band over the fold from the mirrored side
  Band:=Max(1,(3*fSurfaceSub) div 2);
  for Y:=fTileY*fPhysicsTileResolution*fSurfaceSub to (((fTileY+1)*fPhysicsTileResolution*fSurfaceSub)-1) do begin
   for X:=fTileX*fPhysicsTileResolution*fSurfaceSub to (((fTileX+1)*fPhysicsTileResolution*fSurfaceSub)-1) do begin
    AddSurfaceSquare(X,Y);
   end;
  end;
  if fTileX=(fTileMapResolution-1) then begin
   for Y:=0 to fSurfaceResolution-1 do begin
    if (Y<(fTileY*fPhysicsTileResolution*fSurfaceSub)) or (Y>=((fTileY+1)*fPhysicsTileResolution*fSurfaceSub)) then begin
     for X:=fSurfaceResolution-Band to fSurfaceResolution-1 do begin
      AddSurfaceSquare(X,Y);
     end;
    end;
   end;
  end;
  if fTileY=(fTileMapResolution-1) then begin
   for X:=0 to fSurfaceResolution-1 do begin
    if (X<(fTileX*fPhysicsTileResolution*fSurfaceSub)) or (X>=((fTileX+1)*fPhysicsTileResolution*fSurfaceSub)) then begin
     for Y:=fSurfaceResolution-Band to fSurfaceResolution-1 do begin
      if (fTileX<>(fTileMapResolution-1)) or (X<(fSurfaceResolution-Band)) then begin
       AddSurfaceSquare(X,Y);
      end;
     end;
    end;
   end;
  end;

  // A square of the physics is cut where any square of the surface of the columns within it is cut
  CutSquares:=nil;
  SetLength(CutSquares,fPhysicsTileResolution*fPhysicsTileResolution);
  for Index:=0 to length(CutSquares)-1 do begin
   CutSquares[Index]:=false;
  end;
  for Index:=0 to fCountSurfaceSquares-1 do begin
   SurfaceSquare:=@fSurfaceSquares[Index];
   if SurfaceSquare^.Cut[0] or SurfaceSquare^.Cut[1] then begin
    if SurfaceSquare^.PhysicsSquare>=0 then begin
     CutSquares[SurfaceSquare^.PhysicsSquare]:=true;
    end;
    if SurfaceSquare^.PhysicsSquareBeyond>=0 then begin
     CutSquares[SurfaceSquare^.PhysicsSquareBeyond]:=true;
    end;
   end;
  end;
  for Index:=0 to length(CutSquares)-1 do begin
   if CutSquares[Index] then begin
    inc(fCountCutSquares);
   end;
  end;

  Left:=fTileX*fPhysicsTileResolution;
  Top:=fTileY*fPhysicsTileResolution;

  // The transition squares: those not cut with a cut square beyond one of their sides within the tile, away from the
  // folds (whose bands have their own rules above), and only where the surface of the columns is finer than the
  // physics, so that there are vertices on their sides to meet
  TransitionSquares:=nil;
  SetLength(TransitionSquares,fPhysicsTileResolution*fPhysicsTileResolution);
  for SquareJ:=0 to fPhysicsTileResolution-1 do begin
   for SquareI:=0 to fPhysicsTileResolution-1 do begin
    TransitionSquares[(SquareJ*fPhysicsTileResolution)+SquareI]:=
     (fSurfaceSub>1) and
     (not CutSquares[(SquareJ*fPhysicsTileResolution)+SquareI]) and
     ((Left+SquareI)<(fPhysicsResolution-3)) and
     ((Top+SquareJ)<(fPhysicsResolution-3)) and
     TpvScene3DPlanetSurfaceGrid.SquareDrawn(Left+SquareI,Top+SquareJ,1,fPhysicsResolution) and
     (SquareCut(SquareI-1,SquareJ) or SquareCut(SquareI+1,SquareJ) or SquareCut(SquareI,SquareJ-1) or SquareCut(SquareI,SquareJ+1));
   end;
  end;

  // The bits of the cut triangles, in the order of the triangles of the tile (meshlets of 8 x 8 squares, each row by
  // row, two triangles per square drawn)
  SetLength(aCutTriangles,((TileSquareCount(fTileX,fTileY,fPhysicsTileResolution,fTileMapResolution)*2)+31) shr 5);
  for Index:=0 to length(aCutTriangles)-1 do begin
   aCutTriangles[Index]:=0;
  end;
{ Left:=fTileX*fPhysicsTileResolution;
  Top:=fTileY*fPhysicsTileResolution;}
  PerSide:=(fPhysicsTileResolution+(MeshletSquaresPerSide-1)) div MeshletSquaresPerSide;
  Bit:=0;
  for Meshlet:=0 to (PerSide*PerSide)-1 do begin
   MeshletX:=Meshlet mod PerSide;
   MeshletY:=Meshlet div PerSide;
   for SquareJ:=MeshletY*MeshletSquaresPerSide to Min((MeshletY+1)*MeshletSquaresPerSide,fPhysicsTileResolution)-1 do begin
    for SquareI:=MeshletX*MeshletSquaresPerSide to Min((MeshletX+1)*MeshletSquaresPerSide,fPhysicsTileResolution)-1 do begin
     if TpvScene3DPlanetSurfaceGrid.SquareDrawn(Left+SquareI,Top+SquareJ,1,fPhysicsResolution) then begin
//    if CutSquares[(SquareJ*fPhysicsTileResolution)+SquareI] then begin
      if CutSquares[(SquareJ*fPhysicsTileResolution)+SquareI] or TransitionSquares[(SquareJ*fPhysicsTileResolution)+SquareI] then begin
       aCutTriangles[Bit shr 5]:=aCutTriangles[Bit shr 5] or (TpvUInt32(1) shl (Bit and 31));
       aCutTriangles[(Bit+1) shr 5]:=aCutTriangles[(Bit+1) shr 5] or (TpvUInt32(1) shl ((Bit+1) and 31));
      end;
      inc(Bit,2);
     end;
    end;
   end;
  end;

  // The squares of the surface of the columns within cut squares of the physics that are not cut themselves, as
  // triangles of their own (the rule of the surface grid, facing outwards); a square of the band where either of its
  // squares of the physics in the tile is cut (where the other one is not, its half there lies over the height map,
  // a sliver of double ground rather than a hole)
  for Index:=0 to fCountSurfaceSquares-1 do begin
   SurfaceSquare:=@fSurfaceSquares[Index];
   if (((SurfaceSquare^.PhysicsSquare>=0) and CutSquares[SurfaceSquare^.PhysicsSquare]) or
       ((SurfaceSquare^.PhysicsSquareBeyond>=0) and CutSquares[SurfaceSquare^.PhysicsSquareBeyond])) and
      not (SurfaceSquare^.Cut[0] and SurfaceSquare^.Cut[1]) then begin
    SquareX:=SurfaceSquare^.X;
    SquareY:=SurfaceSquare^.Y;
    if (SurfaceSquare^.PhysicsSquare<0) and OwnSideCut(SquareX,SquareY) then begin
     continue;
    end;
    for Corner:=0 to 3 do begin
     TpvScene3DPlanetSurfaceGrid.WrapVertex(SquareX+(Corner and 1),SquareY+(Corner shr 1),1,fSurfaceResolution,WrappedX,WrappedY);
     Corners[Corner]:=(WrappedY*fSurfaceResolution)+WrappedX;
    end;
    Diagonal:=TpvScene3DPlanetSurfaceGrid.SquareDiagonal(SquareX,SquareY,1,fSurfaceResolution);
    for TriangleIndex:=0 to 1 do begin
     if not SurfaceSquare^.Cut[TriangleIndex] then begin
      if Diagonal then begin
       if TriangleIndex=0 then begin
        TriangleCorners[0]:=Corners[0];
        TriangleCorners[1]:=Corners[1];
        TriangleCorners[2]:=Corners[3];
       end else begin
        TriangleCorners[0]:=Corners[0];
        TriangleCorners[1]:=Corners[3];
        TriangleCorners[2]:=Corners[2];
       end;
      end else begin
       if TriangleIndex=0 then begin
        TriangleCorners[0]:=Corners[0];
        TriangleCorners[1]:=Corners[1];
        TriangleCorners[2]:=Corners[2];
       end else begin
        TriangleCorners[0]:=Corners[1];
        TriangleCorners[1]:=Corners[3];
        TriangleCorners[2]:=Corners[2];
       end;
      end;
      for Corner:=0 to 2 do begin
       SurfaceVertex(TriangleCorners[Corner] mod fSurfaceResolution,TriangleCorners[Corner] div fSurfaceResolution,Position,Normal);
       AddSeamVertex(aVertices,aCountVertices,Position);
      end;
      inc(fCountSurfaceTriangles);
     end;
    end;
   end;
  end;

  // The triangles of the transition squares (the rule of the surface grid, facing outwards), their sides towards the
  // cut squares split at the vertices of the surface of the columns there
  for SquareJ:=0 to fPhysicsTileResolution-1 do begin
   for SquareI:=0 to fPhysicsTileResolution-1 do begin
    if TransitionSquares[(SquareJ*fPhysicsTileResolution)+SquareI] then begin
     if TpvScene3DPlanetSurfaceGrid.SquareDiagonal(Left+SquareI,Top+SquareJ,1,fPhysicsResolution) then begin
      AddTransitionTriangle(SquareI,SquareJ,0,1,3);
      AddTransitionTriangle(SquareI,SquareJ,0,3,2);
     end else begin
      AddTransitionTriangle(SquareI,SquareJ,0,1,2);
      AddTransitionTriangle(SquareI,SquareJ,1,3,2);
     end;
    end;
   end;
  end;

 finally
  fCut:=nil;
 end;
end;

// The collision mesh of the volume of the tile: the bit mask of the triangles of the height map of the tile that go,
// in the order of the triangles of the tile at the finest step (TpvScene3DPlanetSurfaceGrid.TileTriangles), and the
// triangles that come instead, three planet-local vertices each, facing the air. False where the tile has no volume
// (nothing cut, nothing added).
function TpvScene3DPlanetVolumePhysicsTileBuilder.Build(out aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                                                       out aVertices:TpvVector3DynamicArray):Boolean;
var Mesher:TpvScene3DPlanetVolumeMesher;
    Block:TpvScene3DPlanetVolumeMesher.TBlock;
    CountVertices,TriangleIndex,Corner,X,Y,Z,First,Last,BlocksPerTile,BlockColumns,SurfaceIndex:TpvInt32;
    GroundFirst,GroundLast,GroundX,GroundY,Ground:TpvInt32;
    Triangle:TpvScene3DPlanetVolumeMesher.PTriangle;
    Position,Normal:TpvVector3D;
begin

 aCutTriangles:=nil;
 aVertices:=nil;
 CountVertices:=0;
 fCountBlocks:=0;
 fCountCutSquares:=0;
 fCountVolumeTriangles:=0;
 fCountSurfaceTriangles:=0;
 fCountSurfaceSquares:=0;

 result:=fHasVolume and not fSeamOnly;
 if not result then begin
  exit;
 end;

 Mesher:=TpvScene3DPlanetVolumeMesher.Create(fVolume,fStep,fVolume.ColumnResolution div fStep);
 try

  // Fixed parameters of the meshing, whatever the graphics use
  Mesher.PhysicsSurface:=true;
  Mesher.SharpFeatures:=TpvScene3DPlanetVolumeMesher.DefaultSharpFeatures;
  Mesher.CrossingInterpolation:=TpvScene3DPlanetVolumeMesher.DefaultCrossingInterpolation;
  Mesher.FoldSampling:=TpvScene3DPlanetVolumeMesher.DefaultFoldSampling;
  Mesher.SurfaceProjection:=TpvScene3DPlanetVolumeMesher.DefaultSurfaceProjection;
  Mesher.FieldOfParts:=TpvScene3DPlanetVolumeMesher.DefaultFieldOfParts;
  Mesher.CellGradientNormals:=TpvScene3DPlanetVolumeMesher.DefaultCellGradientNormals;
  Mesher.SmoothSheetCosine:=TpvScene3DPlanetVolumeMesher.DefaultSmoothSheetCosine;
  Mesher.OnSurfaceVertex:=SurfaceVertex;
  fSurfaceResolution:=Mesher.SurfaceResolution;
  fSurfaceSub:=Max(1,fSurfaceResolution div fPhysicsResolution);

  // The seam by the cut of the mesher
  BuildSeam(Mesher.SurfaceTriangleCut,aCutTriangles,aVertices,CountVertices);

  // The triangles of the volume of the blocks under the tile near pages with something in them
  BlockColumns:=TpvScene3DPlanetVolumeMesher.BlockCells*fStep;
  BlocksPerTile:=Max(1,(fPhysicsTileResolution*(fVolume.ColumnResolution div fPhysicsResolution)) div BlockColumns);
  for Y:=fTileY*BlocksPerTile to ((fTileY+1)*BlocksPerTile)-1 do begin
   for X:=fTileX*BlocksPerTile to ((fTileX+1)*BlocksPerTile)-1 do begin
    if not VolumeNear(((X*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift)-1,
                      ((Y*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift)-1,
                      (((X+1)*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift),
                      (((Y+1)*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift),0,63) then begin
     continue;
    end;
    // The layers the ground band of this column of blocks can reach, whatever the depth of the pages around it
    GroundFirst:=0;
    GroundLast:=Mesher.BlockLayers-1;
    if (X>0) and (Y>0) and (X<(Mesher.BlocksPerAxis-1)) and (Y<(Mesher.BlocksPerAxis-1)) then begin
     GroundFirst:=High(TpvInt32);
     GroundLast:=Low(TpvInt32);
     for GroundY:=Y*BlockColumns to (Y+1)*BlockColumns do begin
      for GroundX:=X*BlockColumns to (X+1)*BlockColumns do begin
       Ground:=Floor((fVolume.ColumnHeight(GroundX,GroundY)-fVolume.BottomRadius)/fVolume.LevelHeight);
       GroundFirst:=Min(GroundFirst,(Ground-2-fStep) div BlockColumns);
       GroundLast:=Max(GroundLast,(Ground+3) div BlockColumns);
      end;
     end;
    end;
    for Z:=0 to Mesher.BlockLayers-1 do begin
     First:=((Z*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift)-BlockPageLevels;
     Last:=(((Z+1)*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift)+BlockPageLevels;
     if ((Z<GroundFirst) or (Z>GroundLast)) and not VolumeNear(((X*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift)-1,
                       ((Y*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift)-1,
                       (((X+1)*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift),
                       (((Y+1)*BlockColumns) shr TpvScene3DPlanetVolumeData.PageShift),
                       First,
                       Last) then begin
      continue;
     end;
     if not BlockMayHaveSurface(Mesher,X,Y,Z,BlockColumns) then begin
      continue;
     end;
     Mesher.MeshBlock(X,Y,Z,Block);
     inc(fCountBlocks);
     for TriangleIndex:=0 to Block.CountTriangles-1 do begin
      Triangle:=@Block.Triangles[TriangleIndex];
      for Corner:=0 to 2 do begin
       if Triangle^.Indices[Corner]>=0 then begin
        AddSeamVertex(aVertices,CountVertices,Block.Vertices[Triangle^.Indices[Corner]].Position);
       end else begin
        SurfaceIndex:=-(Triangle^.Indices[Corner]+1);
        SurfaceVertex(SurfaceIndex mod fSurfaceResolution,SurfaceIndex div fSurfaceResolution,Position,Normal);
        AddSeamVertex(aVertices,CountVertices,Position);
       end;
      end;
      inc(fCountVolumeTriangles);
     end;
    end;
   end;
  end;

 finally
  FreeAndNil(Mesher);
 end;

 SetLength(aVertices,CountVertices);
 RemoveFacingPairs(aVertices,CountVertices,0);
 SetLength(aVertices,CountVertices);

end;

{ TpvScene3DPlanetVolumePhysicsTiles }

// No tile changed, none built, none published
constructor TpvScene3DPlanetVolumePhysicsTiles.Create(const aTileMapResolution:TpvInt32);
begin
 inherited Create;
 fLock:=TPasMPCriticalSection.Create;
 fTileMapResolution:=aTileMapResolution;
 fTiles:=nil;
 SetLength(fTiles,fTileMapResolution*fTileMapResolution);
 fDirty:=nil;
 fCountDirty:=0;
 fChanges:=nil;
 fCountChanges:=0;
 fSerial:=0;
 fResetSerial:=0;
 fGeneration:=0;
 fCountRunning:=0;
 fFixedStep:=1;
 fGroups:=nil;
end;

// Frees the published meshes
destructor TpvScene3DPlanetVolumePhysicsTiles.Destroy;
begin
 fTiles:=nil;
 fDirty:=nil;
 fChanges:=nil;
 fGroups:=nil;
 FreeAndNil(fLock);
 inherited Destroy;
end;

// Notes a tile as changed, once in the list
procedure TpvScene3DPlanetVolumePhysicsTiles.MarkDirtyUnlocked(const aTile:TpvInt32);
var Tile:PTile;
begin
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 Tile:=@fTiles[aTile];
 if not Tile^.Dirty then begin
  Tile^.Dirty:=true;
  if length(fDirty)<=fCountDirty then begin
   SetLength(fDirty,(fCountDirty*2)+64);
  end;
  fDirty[fCountDirty]:=aTile;
  inc(fCountDirty);
 end;
end;

// Notes a tile as having a new generation, once until taken
procedure TpvScene3DPlanetVolumePhysicsTiles.ListChangeUnlocked(const aTile:TpvInt32);
var Tile:PTile;
begin
 Tile:=@fTiles[aTile];
 if not Tile^.Listed then begin
  Tile^.Listed:=true;
  if length(fChanges)<=fCountChanges then begin
   SetLength(fChanges,(fCountChanges*2)+64);
  end;
  fChanges[fCountChanges]:=aTile;
  inc(fCountChanges);
 end;
end;

// Notes a tile as changed
procedure TpvScene3DPlanetVolumePhysicsTiles.MarkDirty(const aTile:TpvInt32);
begin
 fLock.Acquire;
 try
  MarkDirtyUnlocked(aTile);
  if (aTile>=0) and (aTile<length(fTiles)) then begin
   fTiles[aTile].CheckGroup:=true;
   fTiles[aTile].ChangeSerial:=fSerial+1;
  end;
 finally
  fLock.Release;
 end;
end;

// Notes a tile and its eight neighbors as changed, over the folds of the octahedral map as it wraps (the mesh of a
// tile reads the volume a little beyond its sides, and the square of the band over a fold lies in the tile mirrored)
procedure TpvScene3DPlanetVolumePhysicsTiles.MarkDirtyAround(const aTile:TpvInt32);
var TileX,TileY,X,Y,WrappedX,WrappedY:TpvInt32;
begin
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 TileX:=aTile mod fTileMapResolution;
 TileY:=aTile div fTileMapResolution;
 fLock.Acquire;
 try
  for Y:=TileY-1 to TileY+1 do begin
   for X:=TileX-1 to TileX+1 do begin
    TpvScene3DPlanetVolumeData.WrapColumn(X,Y,fTileMapResolution,WrappedX,WrappedY);
    MarkDirtyUnlocked((WrappedY*fTileMapResolution)+WrappedX);
    fTiles[(WrappedY*fTileMapResolution)+WrappedX].CheckGroup:=true;
    fTiles[(WrappedY*fTileMapResolution)+WrappedX].ChangeSerial:=fSerial+1;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// Notes every tile with a published mesh as changed (after the volume was cleared or loaded anew)
procedure TpvScene3DPlanetVolumePhysicsTiles.MarkAllValidDirty;
var Index:TpvInt32;
begin
 fLock.Acquire;
 try
  for Index:=0 to length(fTiles)-1 do begin
   if fTiles[Index].Valid then begin
    MarkDirtyUnlocked(Index);
    fTiles[Index].CheckGroup:=true;
    fTiles[Index].ChangeSerial:=fSerial+1;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// The volume cleared or loaded anew (another state of the same planet): every tile with a published mesh and every tile
// whose build runs is noted as changed, and no build begun before is taken any more (its result belongs to the old
// state; the tile is built again once it ends or is abandoned). The published meshes stay until their tiles are built
// again, so that the collision mesh is never without them in the meantime.
procedure TpvScene3DPlanetVolumePhysicsTiles.Invalidate;
var Index:TpvInt32;
begin
 fLock.Acquire;
 try
  fResetSerial:=fSerial;
  // No result computed before this change belongs to the new volume. Keep the
  // published half meshes together until their full replacements arrive.
  for Index:=0 to length(fTiles)-1 do begin
   if fTiles[Index].Valid or fTiles[Index].Running or fTiles[Index].Staged then begin
    MarkDirtyUnlocked(Index);
    // (a change of the volume: the mesh published is of the old state until the tile is built again)
    fTiles[Index].ChangeSerial:=fSerial+1;
   end;
  end;
  ClearGroupsUnlocked;
  for Index:=0 to length(fTiles)-1 do begin
   if not fTiles[Index].Valid then begin
    fTiles[Index].PublishedStep:=0;
   end else if (fFixedStep=1) and (fTiles[Index].PublishedStep=2) then begin
    if length(fGroups)=0 then begin
     SetLength(fGroups,1);
     fGroups[0].State:=TGroupState.Promoting;
    end;
    fTiles[Index].Group:=1;
    inc(fGroups[0].CountTiles);
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// Takes up to aMaximum changed tiles whose build is not running (those stay changed for later) and begins a build of
// each under a new serial, into aTiles and aSerials; their count
function TpvScene3DPlanetVolumePhysicsTiles.TakeDirty(var aTiles,aSerials:TpvScene3DPlanetVolumePhysicsWords;const aMaximum:TpvInt32):TpvInt32;
var Index,Kept:TpvInt32;
    Tile:PTile;
begin
 result:=0;
 fLock.Acquire;
 try
  Kept:=0;
  for Index:=0 to fCountDirty-1 do begin
   Tile:=@fTiles[fDirty[Index]];
   if Tile^.Dirty and (not Tile^.Running) and (result<aMaximum) then begin
    Tile^.Dirty:=false;
    Tile^.CheckGroup:=false;
    Tile^.Running:=true;
    inc(fCountRunning);
    inc(fSerial);
    Tile^.RunningSerial:=fSerial;
    Tile^.RunningStep:=StepOfUnlocked(fDirty[Index]);
    if length(aTiles)<=result then begin
     SetLength(aTiles,(result*2)+16);
    end;
    if length(aSerials)<=(result*2) then begin
     SetLength(aSerials,(result*4)+32);
    end;
    aTiles[result]:=TpvUInt32(fDirty[Index]);
    aSerials[(result*2)+0]:=TpvUInt32(fSerial and $ffffffff);
    aSerials[(result*2)+1]:=TpvUInt32(fSerial shr 32);
    inc(result);
   end else if Tile^.Dirty then begin
    fDirty[Kept]:=fDirty[Index];
    inc(Kept);
   end;
  end;
  fCountDirty:=Kept;
 finally
  fLock.Release;
 end;
end;

// The result of the build of a tile begun under aSerial: taken where it is newer than the published mesh and was
// begun after the last reset (true then); an empty result for a tile without a published mesh changes nothing. A
// tile whose mesh changes (also to empty) gets a new generation and is listed for TakeChanges. aHeightStamp is the stamp
// of the heights the build was made from (see TpvScene3DPlanetVolumePhysicsTileData).
function TpvScene3DPlanetVolumePhysicsTiles.Publish(const aTile:TpvInt32;const aSerial,aRevision:TpvUInt64;
                                                   const aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                                                   const aVertices:TpvVector3DynamicArray;
                                                   const aHeightStamp:TpvUInt64):Boolean;
var Tile:PTile;
    Index,Step:TpvInt32;
    HasData:Boolean;
begin
 result:=false;
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 HasData:=length(aVertices)>0;
 if not HasData then begin
  for Index:=0 to length(aCutTriangles)-1 do begin
   if aCutTriangles[Index]<>0 then begin
    HasData:=true;
    break;
   end;
  end;
 end;
 fLock.Acquire;
 try
  Tile:=@fTiles[aTile];
  if (not Tile^.Running) or (Tile^.RunningSerial<>aSerial) then begin
   exit;
  end;
  Step:=Tile^.RunningStep;
  Tile^.Running:=false;
  dec(fCountRunning);
  if (aSerial<=fResetSerial) or (aSerial<=Tile^.PublishedSerial) or (aSerial<=Tile^.StagedSerial) then begin
   exit;
  end;
  result:=true;
  if Tile^.Group>0 then begin
   case fGroups[Tile^.Group-1].State of
    TGroupState.Halving,TGroupState.Promoting:begin
     if Step=StepOfUnlocked(aTile) then begin
      // The mesh of the step the group changes to held back until every tile of the group has one, then all
      // published together
      Tile^.Staged:=true;
      Tile^.StagedSerial:=aSerial;
      Tile^.StagedRevision:=aRevision;
      Tile^.StagedHeightStamp:=aHeightStamp;
      Tile^.StagedHasData:=HasData;
      if HasData then begin
       Tile^.StagedCutTriangles:=Copy(aCutTriangles);
       Tile^.StagedVertices:=Copy(aVertices);
      end else begin
       Tile^.StagedCutTriangles:=nil;
       Tile^.StagedVertices:=nil;
      end;
      ReleaseGroupUnlocked(Tile^.Group);
      exit;
     end else begin
      // An earlier build on the other grid cannot satisfy this transition.
      Tile^.PublishedSerial:=aSerial;
      MarkDirtyUnlocked(aTile);
      exit;
     end;
    end;
    TGroupState.Half:begin
     // A mesh of another step than that of the group (begun before the tile joined it) is not taken: the tile is
     // built again on the grid of the group
     if Step<>2 then begin
      Tile^.PublishedSerial:=aSerial;
      MarkDirtyUnlocked(aTile);
      exit;
     end;
    end;
    else begin
    end;
   end;
  end;
  PublishUnlocked(aTile,aSerial,aRevision,HasData,aCutTriangles,aVertices,aHeightStamp,Step);
 finally
  fLock.Release;
 end;
end;

// Takes the mesh of a tile as the published one (see Publish), under the lock
procedure TpvScene3DPlanetVolumePhysicsTiles.PublishUnlocked(const aTile:TpvInt32;const aSerial,aRevision:TpvUInt64;const aHasData:Boolean;
                                                             const aCutTriangles:TpvScene3DPlanetVolumePhysicsWords;
                                                             const aVertices:TpvVector3DynamicArray;
                                                             const aHeightStamp:TpvUInt64;const aStep:TpvInt32);
var Tile:PTile;
begin
 Tile:=@fTiles[aTile];
 Tile^.PublishedSerial:=aSerial;
 Tile^.PublishedStep:=aStep;
 Tile^.ShownSerial:=aSerial;
 if (not aHasData) and (not Tile^.Valid) then begin
  exit;
 end;
 inc(fGeneration);
 Tile^.Valid:=aHasData;
 Tile^.Data.Generation:=fGeneration;
 Tile^.Data.Revision:=aRevision;
 Tile^.Data.HeightStamp:=aHeightStamp;
 if aHasData then begin
  if Tile^.Staged then begin
   // Staging already took private copies. Transfer their references under the lock.
   Tile^.Data.CutTriangles:=aCutTriangles;
   Tile^.Data.Vertices:=aVertices;
  end else begin
   Tile^.Data.CutTriangles:=Copy(aCutTriangles);
   Tile^.Data.Vertices:=Copy(aVertices);
  end;
 end else begin
  Tile^.Data.CutTriangles:=nil;
  Tile^.Data.Vertices:=nil;
 end;
 ListChangeUnlocked(aTile);
end;

// The step of the grid the next build of a tile is made on: 2 in a group halving or half, 1 in a group being promoted,
// else FixedStep
function TpvScene3DPlanetVolumePhysicsTiles.StepOfUnlocked(const aTile:TpvInt32):TpvInt32;
var Group:TpvInt32;
begin
 Group:=fTiles[aTile].Group;
 if Group>0 then begin
  if fGroups[Group-1].State in [TGroupState.Halving,TGroupState.Half] then begin
   result:=2;
  end else begin
   result:=1;
  end;
 end else begin
  result:=Max(1,fFixedStep);
 end;
end;

// A group halving or being promoted published once every tile of it has a mesh of the step it changes to (held back,
// or already published from before, as for a group merged in): all held back meshes at once (in one state of the list
// of the changes, see TakeChanges); the group half then, or gone once promoted. A tile changed again meanwhile is built
// again on the same step and published on its own later (a build of the other step is done before the tile can have
// one held back, see Publish).
procedure TpvScene3DPlanetVolumePhysicsTiles.ReleaseGroupUnlocked(const aGroup:TpvInt32);
var Index,Step:TpvInt32;
    Tile:PTile;
    Promoted:Boolean;
begin
 if (aGroup<=0) or (aGroup>length(fGroups)) or
    not (fGroups[aGroup-1].State in [TGroupState.Halving,TGroupState.Promoting]) then begin
  exit;
 end;
 Promoted:=fGroups[aGroup-1].State=TGroupState.Promoting;
 if Promoted then begin
  Step:=1;
 end else begin
  Step:=2;
 end;
 for Index:=0 to length(fTiles)-1 do begin
  Tile:=@fTiles[Index];
  if (Tile^.Group=aGroup) and (not Tile^.Staged) and
     ((Tile^.PublishedStep<>Step) or Tile^.Dirty or Tile^.Running) then begin
   exit;
  end;
 end;
 for Index:=0 to length(fTiles)-1 do begin
  Tile:=@fTiles[Index];
  if Tile^.Group=aGroup then begin
   if Tile^.Staged then begin
    PublishUnlocked(Index,Tile^.StagedSerial,Tile^.StagedRevision,Tile^.StagedHasData,
                    Tile^.StagedCutTriangles,Tile^.StagedVertices,Tile^.StagedHeightStamp,Step);
   end;
   if Promoted then begin
    Tile^.Group:=0;
   end;
   Tile^.Staged:=false;
   Tile^.StagedCutTriangles:=nil;
   Tile^.StagedVertices:=nil;
  end;
 end;
 if Promoted then begin
  fGroups[aGroup-1].State:=TGroupState.None;
  fGroups[aGroup-1].CountTiles:=0;
 end else begin
  fGroups[aGroup-1].State:=TGroupState.Half;
 end;
end;

// Every group gone (the tiles built on FixedStep from now on), the held back meshes dropped
procedure TpvScene3DPlanetVolumePhysicsTiles.ClearGroupsUnlocked;
var Index:TpvInt32;
begin
 for Index:=0 to length(fTiles)-1 do begin
  fTiles[Index].Group:=0;
  fTiles[Index].Staged:=false;
  fTiles[Index].StagedSerial:=0;
  fTiles[Index].StagedCutTriangles:=nil;
  fTiles[Index].StagedVertices:=nil;
 end;
 fGroups:=nil;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.CopyDirty(out aTiles:TpvScene3DPlanetVolumePhysicsWords;const aNewOnly:Boolean):TpvInt32;
var Index:TpvInt32;
begin
 aTiles:=nil;
 fLock.Acquire;
 try
  result:=0;
  SetLength(aTiles,fCountDirty);
  for Index:=0 to fCountDirty-1 do begin
   if fTiles[fDirty[Index]].Dirty and ((not aNewOnly) or fTiles[fDirty[Index]].CheckGroup) then begin
    if aNewOnly then begin
     fTiles[fDirty[Index]].CheckGroup:=false;
    end;
    aTiles[result]:=TpvUInt32(fDirty[Index]);
    inc(result);
   end;
  end;
  SetLength(aTiles,result);
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.JoinHalfGroup(const aTiles:array of TpvInt32;const aGesture:Boolean;const aMaximum:TpvInt32):TpvInt32;
var Index,Other,Group,OldGroup,Count,Groups,Step:TpvInt32;
    Tile:PTile;
    Selected,Added:array of Boolean;
    Promoting,AllHalf:Boolean;
begin
 result:=0;
 if length(aTiles)=0 then begin
  exit;
 end;
 fLock.Acquire;
 try
  // Count each previously connected group once, even when only part of it still has pages.
  Selected:=nil;
  SetLength(Selected,length(fGroups)+1);
  Added:=nil;
  SetLength(Added,length(fTiles));
  Group:=0;
  Groups:=0;
  Count:=0;
  Promoting:=false;
  for Index:=0 to length(aTiles)-1 do begin
   Other:=aTiles[Index];
   if (Other<0) or (Other>=length(fTiles)) then begin
    continue;
   end;
   OldGroup:=fTiles[Other].Group;
   if OldGroup=0 then begin
    if not Added[Other] then begin
     Added[Other]:=true;
     inc(result);
     inc(Count);
    end;
   end else if not Selected[OldGroup] then begin
    Selected[OldGroup]:=true;
    Group:=OldGroup;
    inc(Groups);
    inc(Count,fGroups[OldGroup-1].CountTiles);
    Promoting:=Promoting or (fGroups[OldGroup-1].State=TGroupState.Promoting);
   end;
  end;
  if (Count=0) or ((Group=0) and (not aGesture)) then begin
   result:=0;
   exit;
  end;
  if Count>aMaximum then begin
   result:=-1;
   if Group=0 then begin
    exit;
   end;
   Step:=1;
  end else if (not aGesture) and Promoting then begin
   Step:=1;
  end else begin
   Step:=2;
  end;
  if (Groups=1) and (Count=fGroups[Group-1].CountTiles) and (Promoting=(Step=1)) then begin
   exit;
  end;
  if Group=0 then begin
   for Index:=0 to length(fGroups)-1 do begin
    if fGroups[Index].State=TGroupState.None then begin
     Group:=Index+1;
     break;
    end;
   end;
   if Group=0 then begin
    SetLength(fGroups,length(fGroups)+1);
    Group:=length(fGroups);
   end;
  end;
  // Preserve pending results for the same target. On a reversal each discarded
  // mesh may include an edit already taken from the dirty list.
  AllHalf:=true;
  for Index:=0 to length(fTiles)-1 do begin
   Tile:=@fTiles[Index];
   if Added[Index] or Selected[Tile^.Group] then begin
    if Tile^.Staged and (StepOfUnlocked(Index)<>Step) then begin
     Tile^.Staged:=false;
     Tile^.StagedCutTriangles:=nil;
     Tile^.StagedVertices:=nil;
     MarkDirtyUnlocked(Index);
    end;
    Tile^.Group:=Group;
    if Tile^.PublishedStep<>2 then begin
     AllHalf:=false;
    end;
    if (Tile^.PublishedStep<>Step) and (not Tile^.Staged) and
       ((not Tile^.Running) or (Tile^.RunningStep<>Step) or (Tile^.RunningSerial<=fResetSerial)) then begin
     MarkDirtyUnlocked(Index);
    end;
   end;
  end;
  for Index:=1 to length(Selected)-1 do begin
   if Selected[Index] then begin
    fGroups[Index-1].State:=TGroupState.None;
    fGroups[Index-1].CountTiles:=0;
   end;
  end;
  fGroups[Group-1].CountTiles:=Count;
  if Step=1 then begin
   fGroups[Group-1].State:=TGroupState.Promoting;
  end else if AllHalf then begin
   fGroups[Group-1].State:=TGroupState.Half;
  end else begin
   fGroups[Group-1].State:=TGroupState.Halving;
  end;
  ReleaseGroupUnlocked(Group);
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.PromoteHalfGroups(const aIncludeHalving:Boolean):TpvInt32;
var Index,Group:TpvInt32;
begin
 result:=0;
 fLock.Acquire;
 try
  for Group:=1 to length(fGroups) do begin
   if (fGroups[Group-1].State=TGroupState.Half) or
      (aIncludeHalving and (fGroups[Group-1].State=TGroupState.Halving)) then begin
    fGroups[Group-1].State:=TGroupState.Promoting;
    inc(result);
    for Index:=0 to length(fTiles)-1 do begin
     if fTiles[Index].Group=Group then begin
      fTiles[Index].Staged:=false;
      fTiles[Index].StagedCutTriangles:=nil;
      fTiles[Index].StagedVertices:=nil;
      MarkDirtyUnlocked(Index);
     end;
    end;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.RunningStep(const aTile:TpvInt32):TpvInt32;
begin
 result:=Max(1,fFixedStep);
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  if fTiles[aTile].RunningStep>0 then begin
   result:=fTiles[aTile].RunningStep;
  end;
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.PublishedStep(const aTile:TpvInt32):TpvInt32;
begin
 result:=0;
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  result:=fTiles[aTile].PublishedStep;
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.GroupState(const aTile:TpvInt32):TGroupState;
begin
 result:=TGroupState.None;
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  if fTiles[aTile].Group>0 then begin
   result:=fGroups[fTiles[aTile].Group-1].State;
  end;
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.CountGroups:TpvInt32;
var Index:TpvInt32;
begin
 result:=0;
 fLock.Acquire;
 try
  for Index:=0 to length(fGroups)-1 do begin
   if fGroups[Index].State<>TGroupState.None then begin
    inc(result);
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// A build begun under aSerial that will not deliver (dropped): the tile is built again
procedure TpvScene3DPlanetVolumePhysicsTiles.Abandon(const aTile:TpvInt32;const aSerial:TpvUInt64);
var Tile:PTile;
begin
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  Tile:=@fTiles[aTile];
  if Tile^.Running and (Tile^.RunningSerial=aSerial) then begin
   Tile^.Running:=false;
   dec(fCountRunning);
   if aSerial>fResetSerial then begin
    MarkDirtyUnlocked(aTile);
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// Another world: every published mesh goes (each such tile listed with a new generation), the changes noted are
// forgotten, and the builds running are taken no more
procedure TpvScene3DPlanetVolumePhysicsTiles.Reset;
var Index:TpvInt32;
    Tile:PTile;
begin
 fLock.Acquire;
 try
  fResetSerial:=fSerial;
  ClearGroupsUnlocked;
  for Index:=0 to length(fTiles)-1 do begin
   Tile:=@fTiles[Index];
   Tile^.Dirty:=false;
   Tile^.CheckGroup:=false;
   Tile^.PublishedStep:=0;
   // (no mesh and nothing to show: the changes of the new world are noted anew)
   Tile^.ChangeSerial:=0;
   Tile^.ShownSerial:=0;
   if Tile^.Valid then begin
    inc(fGeneration);
    Tile^.Valid:=false;
    Tile^.Data.Generation:=fGeneration;
    Tile^.Data.CutTriangles:=nil;
    Tile^.Data.Vertices:=nil;
    ListChangeUnlocked(Index);
   end;
  end;
  fCountDirty:=0;
 finally
  fLock.Release;
 end;
end;

// The published mesh of a tile; false where it has none (the height map alone)
function TpvScene3DPlanetVolumePhysicsTiles.Get(const aTile:TpvInt32;out aData:TpvScene3DPlanetVolumePhysicsTileData):Boolean;
begin
 result:=false;
 aData.Generation:=0;
 aData.Revision:=0;
 aData.HeightStamp:=0;
 aData.CutTriangles:=nil;
 aData.Vertices:=nil;
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  aData.Generation:=fTiles[aTile].Data.Generation;
  if fTiles[aTile].Valid then begin
   aData.Revision:=fTiles[aTile].Data.Revision;
   aData.HeightStamp:=fTiles[aTile].Data.HeightStamp;
   aData.CutTriangles:=fTiles[aTile].Data.CutTriangles;
   aData.Vertices:=fTiles[aTile].Data.Vertices;
   result:=true;
  end;
 finally
  fLock.Release;
 end;
end;

// The tiles with a new generation since the last call, also those whose mesh is now empty; their count
function TpvScene3DPlanetVolumePhysicsTiles.TakeChanges(out aTiles:TpvScene3DPlanetVolumePhysicsWords):TpvInt32;
var Index:TpvInt32;
begin
 aTiles:=nil;
 fLock.Acquire;
 try
  result:=fCountChanges;
  SetLength(aTiles,result);
  for Index:=0 to result-1 do begin
   aTiles[Index]:=TpvUInt32(fChanges[Index]);
   fTiles[fChanges[Index]].Listed:=false;
   // The state taken over with the list (the arrays of a published mesh are never changed in place, a new mesh
   // brings new ones, so that the references stay as they are)
   fTiles[fChanges[Index]].TakenValid:=fTiles[fChanges[Index]].Valid;
   fTiles[fChanges[Index]].Taken:=fTiles[fChanges[Index]].Data;
  end;
  fCountChanges:=0;
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.GetTaken(const aTile:TpvInt32;out aData:TpvScene3DPlanetVolumePhysicsTileData):Boolean;
begin
 result:=false;
 aData.Generation:=0;
 aData.Revision:=0;
 aData.HeightStamp:=0;
 aData.CutTriangles:=nil;
 aData.Vertices:=nil;
 if (aTile<0) or (aTile>=length(fTiles)) then begin
  exit;
 end;
 fLock.Acquire;
 try
  aData.Generation:=fTiles[aTile].Taken.Generation;
  if fTiles[aTile].TakenValid then begin
   aData:=fTiles[aTile].Taken;
   result:=true;
  end;
 finally
  fLock.Release;
 end;
end;

// How many tiles are noted as changed
function TpvScene3DPlanetVolumePhysicsTiles.CountDirty:TpvInt32;
begin
 fLock.Acquire;
 try
  result:=fCountDirty;
 finally
  fLock.Release;
 end;
end;

// How many builds are running
// A worker can finish between two separate counter reads. Test the queues and the list
// still awaiting uptake as one state, including the publication of a now empty tile.
function TpvScene3DPlanetVolumePhysicsTiles.Settled:Boolean;
var Index:TpvInt32;
begin
 fLock.Acquire;
 try
  result:=(fCountDirty=0) and (fCountRunning=0) and (fCountChanges=0);
  // (a half group is still to be built on the grid of step 1 and published)
  for Index:=0 to length(fGroups)-1 do begin
   if fGroups[Index].State<>TGroupState.None then begin
    result:=false;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// See the declaration
function TpvScene3DPlanetVolumePhysicsTiles.Current:Boolean;
var Index:TpvInt32;
begin
 fLock.Acquire;
 try
  result:=fCountChanges=0;
  if result then begin
   for Index:=0 to length(fTiles)-1 do begin
    if fTiles[Index].ShownSerial<fTiles[Index].ChangeSerial then begin
     result:=false;
     break;
    end;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetVolumePhysicsTiles.CountRunning:TpvInt32;
begin
 fLock.Acquire;
 try
  result:=fCountRunning;
 finally
  fLock.Release;
 end;
end;

// See the declaration
class procedure TpvScene3DPlanetVolumePhysicsTiles.DeferTiles(const aTileMapResolution:TpvInt32;const aDue,aWaiting:array of Boolean;var aDefer:array of Boolean);
var Index,TileX,TileY,X,Y,WrappedX,WrappedY,Neighbor:TpvInt32;
    Changed:Boolean;
begin
 for Index:=0 to length(aDefer)-1 do begin
  aDefer[Index]:=false;
 end;
 // A due tile next to a waiting one (or waiting itself)
 for Index:=0 to (aTileMapResolution*aTileMapResolution)-1 do begin
  if aDue[Index] then begin
   TileX:=Index mod aTileMapResolution;
   TileY:=Index div aTileMapResolution;
   for Y:=TileY-1 to TileY+1 do begin
    for X:=TileX-1 to TileX+1 do begin
     TpvScene3DPlanetVolumeData.WrapColumn(X,Y,aTileMapResolution,WrappedX,WrappedY);
     if aWaiting[(WrappedY*aTileMapResolution)+WrappedX] then begin
      aDefer[Index]:=true;
     end;
    end;
   end;
  end;
 end;
 // And every due tile next to a deferred one, until none is left
 repeat
  Changed:=false;
  for Index:=0 to (aTileMapResolution*aTileMapResolution)-1 do begin
   if aDue[Index] and not aDefer[Index] then begin
    TileX:=Index mod aTileMapResolution;
    TileY:=Index div aTileMapResolution;
    for Y:=TileY-1 to TileY+1 do begin
     for X:=TileX-1 to TileX+1 do begin
      TpvScene3DPlanetVolumeData.WrapColumn(X,Y,aTileMapResolution,WrappedX,WrappedY);
      Neighbor:=(WrappedY*aTileMapResolution)+WrappedX;
      if aDefer[Neighbor] and not aDefer[Index] then begin
       aDefer[Index]:=true;
       Changed:=true;
      end;
     end;
    end;
   end;
  end;
 until not Changed;
end;

end.
