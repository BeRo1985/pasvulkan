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
unit PasVulkan.Scene3D.Planet.VolumeStrokes;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The strokes on the volume of a planet, as the CPU applies them: the reference that the GPU passes are checked
// against, and the description of a stroke that both share.
//
// A stroke works along a capsule from its previous to its current position; a stroke of length zero is a stamp at
// one place. The kinds:
//  Dig      a capsule of the radius carved out (Carve = max, what was filled there taken away)
//  Fill     the same capsule heaped up (Fill = max)
//  Bore     a cylinder along the normal (radius, half length Inner) or a ball, carved or heaped, only above the
//           radius Value where it is greater than zero (the floor of a door)
//  Form     an earth form heaped up, its signed distance in its own frame (dome, cube, pyramid, block, cylinder,
//           stairs, tower, wall, spiral staircase)
//  Melt     back towards the plain height map, at most Amount meters per stroke
//  Wall     flat onto the upright plane of the normal at the distance Value, only where the surface passes near it
//           with earth behind and air before
//  Flatten  onto the plane of the normal at the distance Value, or onto the radius Value without a normal: what is
//           over the target becomes air, what is open under it fills up; plates for bridges, ceilings upside down
//  Smooth   towards a blurred picture of the field taken when the stroke began
//  Push     the surface moved along its normal by Amount, the values around it made true distances first
// Melt, Smooth and Push work per time: their amount is what one stroke adds. The kinds with a falloff weigh by the
// distance to the capsule between the inner and the outer radius, or by a brush shape swept along the capsule.
//
// Masks. A stroke carries the mask bits it respects. Where they cover the ground, carved and filled distances are
// limited by the signed distance to the mask edge, so the edge is smooth, and the weights of the other kinds fall with
// the covered share.
//
// Journals. Dig, Fill, Bore, Form and Flatten note every sample they change under the journal id of the stroke, so
// that UndoJournal of the volume can take them back.

interface

uses SysUtils,
     Classes,
     Math,
     PasMP,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Scene3D.Planet.Volume;

type // The kinds of strokes, see the unit comment; the ordinals are what the GPU passes get
     TpvScene3DPlanetVolumeStrokeKind=
      (
       Dig=0,
       Fill=1,
       Bore=2,
       Form=3,
       Melt=4,
       Wall=5,
       Flatten=6,
       Smooth=7,
       Push=8
      );

     // The earth forms; the ordinals are what the GPU passes get
     TpvScene3DPlanetVolumeForm=
      (
       Dome=1,
       Cube=2,
       Pyramid=3,
       Block=4,
       Cylinder=5,
       Stairs=6,
       Tower=7,
       Wall=8,
       Spiral=9
      );

     // One stroke; positions and directions planet-local, distances in meters
     TpvScene3DPlanetVolumeStroke=record
      public
       // Flags: a bore heaps up instead of carving; a flattening works on a ceiling; a flattening fills all that is
       // open under it; a smoothing takes a new picture to smooth towards
       const FlagBuild=TpvUInt32(1) shl 0;
             FlagCeiling=TpvUInt32(1) shl 1;
             FlagDeep=TpvUInt32(1) shl 2;
             FlagRestart=TpvUInt32(1) shl 3;
      public
       Kind:TpvScene3DPlanetVolumeStrokeKind;
       Flags:TpvUInt32;
       // The capsule: from the previous to the current position (the foot of a form)
       Position:TpvVector3D;
       PreviousPosition:TpvVector3D;
       // The axis of a bore, the normal a brush shape lies on, the normal of a plane (zero for a flattening onto a
       // radius)
       Normal:TpvVector3D;
       Radius:TpvDouble;
       Inner:TpvDouble;
       // The floor radius of a bore, the plane distance or the radius of a flattening or a wall
       Value:TpvDouble;
       // The strength of the kinds that have one, in meters per stroke for melting and pushing
       Amount:TpvDouble;
       // A flattening: the radius it began at, and that of the earth over there (the ceiling over a floor, the
       // floor under a ceiling), zero where it is open
       Start:TpvDouble;
       Opposite:TpvDouble;
       // A flattening: the thickness of a plate where nothing is under it, zero for none
       Plate:TpvDouble;
       // A flattening: the id of the stroke, so that it thickens its own plate rather than taking it as ground
       StrokeID:TpvUInt32;
       // The journal the changes are noted in, zero for none
       JournalID:TpvUInt64;
       // The mask layers the stroke respects
       MaskBits:TpvUInt32;
       // The brush shape (zero for round), its softness in [0, 1] and its rotation in radians
       Shape:TpvInt32;
       ShapeSoft:TpvDouble;
       ShapeRotation:TpvDouble;
       // An earth form, its frame (x along, y up, z across), its size and its steps
       Form:TpvScene3DPlanetVolumeForm;
       AxisX:TpvVector3D;
       AxisY:TpvVector3D;
       AxisZ:TpvVector3D;
       FormSize:TpvVector3D;
       FormSteps:TpvInt32;
     end;
     PpvScene3DPlanetVolumeStroke=^TpvScene3DPlanetVolumeStroke;

     // The value in [0, 1] of a texel of a brush shape at one of its four smoothing levels (0 hardest)
     TpvScene3DPlanetVolumeShapeEvent=function(const aShape,aLevel,aX,aY:TpvInt32):TpvFloat of object;

     // The mask at a column for the layers aMaskBits: the signed distance to the edge of the masked ground in meters
     // (positive inside) and the covered share in [0, 1]
     TpvScene3DPlanetVolumeMaskEvent=procedure(const aColumnX,aColumnY:TpvInt32;const aMaskBits:TpvUInt32;out aDistance,aCoverage:TpvDouble) of object;

     { TpvScene3DPlanetVolumeStrokes }

     // Applies strokes to the volume on the CPU, see the unit comment
     TpvScene3DPlanetVolumeStrokes=class
      public
       // The texels of a brush shape along each axis, and its smoothing levels
       const ShapeSize=256;
             ShapeLevels=4;

       // How far an earth form reaches into the ground, and the heights of the cube and the pyramid, relative to the
       // size
       const FormFoot=0.5;
             FormCubeHeight=2.0;
             FormPyramidHeight=1.25;
             FormTowerTop=0.75;
             FormStairsFoot=0.5;
             FormMaximumPieces=48;
             FormTowerSlices=6;

       // How far in meters the ground of the GPU may lie from that of the CPU, which knows it only approximately:
       // a carve or fill stroke works on an untouched column of the height map where it changes the field within it
       const CreationTolerance=Double(0.3);

       // How far a brush shape reaches relative to its radius: to the corners of its square
       const ShapeCornerFactor=Double(1.4);

       // A sample of a column of the window of a stroke
       type TColumn=record
             ColumnX:TpvInt32;
             ColumnY:TpvInt32;
            end;
            PColumn=^TColumn;
            TColumns=array of TColumn;

            // The keys of pages a stroke changed
            TPageKeys=array of TpvUInt32;

            // A page by its coordinates (the level of pages may lie one outside of the volume)
            TPagePosition=record
             PageX:TpvInt32;
             PageY:TpvInt32;
             PageZ:TpvInt32;
            end;
            PPagePosition=^TPagePosition;
            TPagePositions=array of TPagePosition;

            // A unit frame
            TFrame=record
             AxisX:TpvVector3D;
             AxisY:TpvVector3D;
             AxisZ:TpvVector3D;
            end;

            // Values per level of a column, single precision
            TLevelValues=array of TpvFloat;

            // What a flattening keeps of a column it filled or made a plate on: its stroke id, and the level of the
            // earth its fill started from (-1 for a plate), so that further stamps of the same stroke finish that
            // column rather than taking it as ground
            TFlattenColumn=record
             StrokeID:TpvUInt32;
             FloorLevel:TpvInt32;
            end;
            PFlattenColumn=^TFlattenColumn;
            TFlattenColumns=array of TFlattenColumn;

            // What a smoothing keeps of a column from the first time it touched it: the clamped values then, and the
            // target of each level once worked out
            TSmoothColumn=record
             Before:TLevelValues;
             Target:TLevelValues;
            end;
            PSmoothColumn=^TSmoothColumn;
            TSmoothColumns=array of TSmoothColumn;

            // The keys of a column table and the index of each into its records
            TColumnKeys=array of TpvInt64;
            TColumnSlots=array of TpvInt32;

            // A page a stroke may write: its key, its slot, whether it was untouched before the plan made it, and the
            // columns of it the stroke works on (bit y*8+x), the only ones the GPU writes, as a page made for one
            // column holds seven more on each axis that the reference leaves alone
            TPlanPage=record
             Key:TpvUInt32;
             Slot:TpvUInt32;
             Untouched:Boolean;
             ColumnMask:TpvUInt64;
            end;
            PPlanPage=^TPlanPage;
            TPlanPages=array of TPlanPage;

            // What the GPU needs to run a stroke: the pages it may write (made where missing), the columns of the
            // kinds that work column by column, the cells of the grid of a wall, the blur of a smoothing, the frame
            // and the reach of the brush shape, and the hull. Complete where every page of it is stored; otherwise
            // MissingPages could not be had, nothing was made and the stroke is not to run (see Plan).
            TStrokePlan=record
             Complete:Boolean;
             MissingPages:TpvSizeInt;
             Pages:TPlanPages;
             CountPages:TpvSizeInt;
             Columns:TColumns;
             CountColumns:TpvSizeInt;
             WallCells:TpvInt32;
             SmoothBlur:TpvVector4D;
             Frame:TFrame;
             ShapeReach:TpvDouble;
             HullCenter:TpvVector3D;
             HullReach:TpvDouble;
            end;

            { TColumnTable }

            // Columns by their number, an open addressing hash with the index of a record per column
            TColumnTable=class
             private
              fKeys:TColumnKeys;
              fSlots:TColumnSlots;
              fCount:TpvInt32;
              fMask:TpvInt32;
              procedure Grow;
             public
              constructor Create; reintroduce;
              destructor Destroy; override;
              function Find(const aKey:TpvInt64):TpvInt32;
              procedure Add(const aKey:TpvInt64;const aIndex:TpvInt32);
              procedure Clear;
              procedure Assign(const aOther:TColumnTable);
             public
              property Count:TpvInt32 read fCount;
            end;

            // The state of the gestures as SaveGestureState took it: the columns of the flattenings, and the pictures
            // of the smoothing where taken
            TGestureState=record
             FlattenTable:TColumnTable;
             FlattenColumns:TFlattenColumns;
             CountFlattenColumns:TpvSizeInt;
             WithSmooth:Boolean;
             SmoothTable:TColumnTable;
             SmoothColumns:TSmoothColumns;
             CountSmoothColumns:TpvSizeInt;
            end;

      private
       fData:TpvScene3DPlanetVolumeData;
       fOnShape:TpvScene3DPlanetVolumeShapeEvent;
       fOnMask:TpvScene3DPlanetVolumeMaskEvent;
       fCountShapes:TpvInt32;
       // The pages changed by the stroke running now, each once, with a table of them by their keys
       fChangedKeys:TPageKeys;
       fCountChangedKeys:TpvSizeInt;
       fChangedTable:TColumnTable;
       // The pages whose normals the stroke running now renews (those it changed and their neighbors), each once,
       // with a table of them
       fNormalPages:TPagePositions;
       fCountNormalPages:TpvSizeInt;
       fNormalTable:TColumnTable;
       // The columns flattenings filled or made plates on
       fFlattenTable:TColumnTable;
       fFlattenColumns:TFlattenColumns;
       fCountFlattenColumns:TpvSizeInt;
       // The columns the smoothing of the current press touched
       fSmoothTable:TColumnTable;
       fSmoothColumns:TSmoothColumns;
       fCountSmoothColumns:TpvSizeInt;
       // While planning: nothing is written, the pages and columns are noted in the plan instead
       fPlanning:Boolean;
       fPlan:TStrokePlan;
       fPlanPageTable:TColumnTable;
       // What the flattenings kept of their columns before a walk that may not end in a stroke (see SaveGesture)
       fSavedFlattenTable:TColumnTable;
       fSavedFlattenColumns:TFlattenColumns;
       fSavedCountFlattenColumns:TpvSizeInt;
       fGestureSaved:Boolean;
       // The pages written since the last TakeWrittenKeys, with doubles
       fWrittenKeys:TPageKeys;
       fCountWrittenKeys:TpvSizeInt;
       procedure PlanLevels(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32;const aOnlyExisting:Boolean);
       procedure PlanColumn(const aColumnX,aColumnY:TpvInt32);
       procedure SaveGesture;
       procedure RestoreGesture;
       procedure Walk(const aStroke:TpvScene3DPlanetVolumeStroke;const aSaveGesture:Boolean);
       procedure ApplyStroke(const aStroke:TpvScene3DPlanetVolumeStroke);
       procedure NoteChanged(const aColumnX,aColumnY,aLevel:TpvInt32);
       procedure FinishChanged;
       function CollectColumns(const aCenter:TpvVector3D;const aOuter:TpvDouble):TColumns;
       procedure MaskAt(const aStroke:TpvScene3DPlanetVolumeStroke;const aColumnX,aColumnY:TpvInt32;out aDistance,aCoverage:TpvDouble);
       function ColumnUntouched(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32):Boolean;
       procedure WriteSample(const aStroke:TpvScene3DPlanetVolumeStroke;const aColumnX,aColumnY,aLevel:TpvInt32;const aBefore,aAfter:TpvScene3DPlanetVolumeData.TSample);
       procedure ApplyCarveFill(const aStroke:TpvScene3DPlanetVolumeStroke);
       procedure ApplyMelt(const aStroke:TpvScene3DPlanetVolumeStroke);
       procedure ApplyWall(const aStroke:TpvScene3DPlanetVolumeStroke);
       procedure ApplyFlatten(const aStroke:TpvScene3DPlanetVolumeStroke);
       procedure ApplySmooth(const aStroke:TpvScene3DPlanetVolumeStroke);
       procedure ApplyPush(const aStroke:TpvScene3DPlanetVolumeStroke);
      public
       constructor Create(const aData:TpvScene3DPlanetVolumeData); reintroduce;
       destructor Destroy; override;
       class function KindTakesJournal(const aKind:TpvScene3DPlanetVolumeStrokeKind):Boolean; static;
       class procedure CheckJournal(const aStroke:TpvScene3DPlanetVolumeStroke); static;
       class function Smoothstep(const aValue:TpvDouble):TpvDouble; static; inline;
       class function ClosestOnSegment(const aPoint,aFrom,aTo:TpvVector3D):TpvVector3D; static;
       class function RaySegmentDistance(const aDirection,aFrom,aTo:TpvVector3D;out aClosest:TpvVector3D):TpvDouble; static;
       class function ShapeFrame(const aCenter,aNormal:TpvVector3D;const aRotation:TpvDouble):TFrame; static;
       class procedure FormBounds(const aStroke:TpvScene3DPlanetVolumeStroke;out aCenter:TpvVector3D;out aRadius:TpvDouble); static;
       class function FormDistance(const aForm:TpvScene3DPlanetVolumeForm;const aPlace,aSize:TpvVector3D;const aSteps:TpvInt32):TpvDouble; static;
       function ShapeWeightAt(const aStroke:TpvScene3DPlanetVolumeStroke;const aFrame:TFrame;const aOffset:TpvVector3D):TpvDouble;
       function ShapeWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aFrame:TFrame;const aPosition:TpvVector3D):TpvDouble;
       function FalloffWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aDistance:TpvDouble):TpvDouble;
       function SampleAt(const aPosition:TpvVector3D):TpvDouble;
       function Apply(const aStroke:TpvScene3DPlanetVolumeStroke):Boolean;
       procedure Plan(const aStroke:TpvScene3DPlanetVolumeStroke;out aPlan:TStrokePlan);
       function MissingPages(const aStroke:TpvScene3DPlanetVolumeStroke):TpvSizeInt;
       procedure SaveGestureState(out aState:TGestureState;const aWithSmooth:Boolean);
       procedure RestoreGestureState(var aState:TGestureState);
       procedure FreeGestureState(var aState:TGestureState);
       function TakeWrittenKeys(out aKeys:TPageKeys):TpvSizeInt;
       procedure ForgetFlattenColumns;
      public
       property Data:TpvScene3DPlanetVolumeData read fData;
       property OnShape:TpvScene3DPlanetVolumeShapeEvent read fOnShape write fOnShape;
       property OnMask:TpvScene3DPlanetVolumeMaskEvent read fOnMask write fOnMask;
       property CountShapes:TpvInt32 read fCountShapes write fCountShapes;
     end;

     // What a queued operation on the volume does
     TpvScene3DPlanetVolumeOperationKind=
      (
       Stroke=0,
       Undo=1,
       ForgetFlatten=2
      );

     // What became of a queued operation: waiting with all after it (its pages cannot be had yet), carried out, refused
     // for good without any change (its pages can never be had, or refused by whoever queued it, or its world was
     // replaced), failed without a change that stays (its batch did not complete or did not come back as expected;
     // the journal of an undo stays, so that it can be queued again), or handed to a batch whose result is told
     // later (Complete), which only an executor gives
     TpvScene3DPlanetVolumeOperationState=
      (
       Deferred=0,
       Done=1,
       Rejected=2,
       Failed=3,
       Pending=4
      );

     // A queued operation on the volume, with the number it was queued under, the in-flight frame it was queued for and
     // whether that frame has released it
     TpvScene3DPlanetVolumeOperation=record
      Serial:TpvUInt64;
      Kind:TpvScene3DPlanetVolumeOperationKind;
      Stroke:TpvScene3DPlanetVolumeStroke;
      JournalID:TpvUInt64;
      Frame:TpvSizeInt;
      Released:Boolean;
      // Whether its waiting was told already, so that it is told once
      DeferredReported:Boolean;
     end;
     PpvScene3DPlanetVolumeOperation=^TpvScene3DPlanetVolumeOperation;
     TpvScene3DPlanetVolumeOperations=array of TpvScene3DPlanetVolumeOperation;

     // What became of a queued operation, for whoever queued it: its number, its kind, its journal, its state and,
     // where it waits or was refused, the pages it lacked
     TpvScene3DPlanetVolumeOperationResult=record
      Serial:TpvUInt64;
      Kind:TpvScene3DPlanetVolumeOperationKind;
      JournalID:TpvUInt64;
      State:TpvScene3DPlanetVolumeOperationState;
      MissingPages:TpvSizeInt;
     end;
     PpvScene3DPlanetVolumeOperationResult=^TpvScene3DPlanetVolumeOperationResult;
     TpvScene3DPlanetVolumeOperationResults=array of TpvScene3DPlanetVolumeOperationResult;
     // Numbers of queued operations
     TpvScene3DPlanetVolumeOperationSerials=array of TpvUInt64;

     // Carries out one operation and tells what became of it (Deferred to stop here and keep it with all after it;
     // Pending where its result is told later through Complete)
     TpvScene3DPlanetVolumeOperationExecutor=function(const aOperation:TpvScene3DPlanetVolumeOperation;out aMissingPages:TpvSizeInt):TpvScene3DPlanetVolumeOperationState of object;

     { TpvScene3DPlanetVolumeOperationQueue }

     // The operations on the volume in one order over all in-flight frames, the order they were queued in. Processing a
     // frame releases the operations queued for it; then the longest run of released operations from the front is
     // carried out, so that no operation of a frame not processed yet runs early and none overtakes another. An
     // operation that has to wait (its pages cannot be had yet) stops the run and stays at the front with everything
     // after it. RejectHead refuses the waiting front one for good, RejectAll every queued one (as when its world is
     // replaced). What became of each operation is kept for whoever queued it (TakeResults), by its number.
     TpvScene3DPlanetVolumeOperationQueue=class
      private
       fLock:TPasMPCriticalSection;
       fCountFrames:TpvSizeInt;
       fOperations:TpvScene3DPlanetVolumeOperations;
       fCountOperations:TpvSizeInt;
       fResults:TpvScene3DPlanetVolumeOperationResults;
       fCountResults:TpvSizeInt;
       fNextSerial:TpvUInt64;
       // The numbers of the operations handed over to a batch, whose result the batch tells (see HandOver)
       fHandedOver:TpvScene3DPlanetVolumeOperationSerials;
       fCountHandedOver:TpvSizeInt;
       // The operations handed over whose batch did not tell them yet, each with a place kept in the results
       fCountOutstanding:TpvSizeInt;
       // The operations Process took from the front and carries out, whose places in the queue stay kept for those it
       // puts back (Enqueue grows the queue past them)
       fCountTakenOut:TpvSizeInt;
       procedure ReserveResults(const aMore:TpvSizeInt);
       procedure AddResult(const aOperation:TpvScene3DPlanetVolumeOperation;const aState:TpvScene3DPlanetVolumeOperationState;const aMissingPages:TpvSizeInt);
       function TakeHandedOver(const aSerial:TpvUInt64):Boolean;
      public
       constructor Create(const aCountFrames:TpvSizeInt); reintroduce;
       destructor Destroy; override;
       class function PagesState(const aMissingPages,aNeededPages,aMaximumPages:TpvSizeInt):TpvScene3DPlanetVolumeOperationState; static;
       function Enqueue(const aFrame:TpvSizeInt;const aOperation:TpvScene3DPlanetVolumeOperation):TpvUInt64;
       function HasWork(const aFrame:TpvSizeInt):Boolean;
       function Process(const aFrame:TpvSizeInt;const aExecutor:TpvScene3DPlanetVolumeOperationExecutor):TpvSizeInt;
       procedure Complete(const aSerial:TpvUInt64;const aKind:TpvScene3DPlanetVolumeOperationKind;const aJournalID:TpvUInt64;
                          const aState:TpvScene3DPlanetVolumeOperationState);
       procedure HandOver(const aSerial:TpvUInt64);
       function CountDeferred:TpvSizeInt;
       function RejectHead:TpvSizeInt;
       function RejectAll:TpvSizeInt;
       function TakeResults(out aResults:TpvScene3DPlanetVolumeOperationResults):TpvSizeInt;
       procedure Clear;
     end;

implementation

// Pi as a double, as the untyped one of the system unit is extended
const pi=Double(System.pi);

{ TpvScene3DPlanetVolumeStrokes.TColumnTable }

// An empty table
constructor TpvScene3DPlanetVolumeStrokes.TColumnTable.Create;
begin
 inherited Create;
 fKeys:=nil;
 fSlots:=nil;
 fCount:=0;
 fMask:=-1;
end;

// Frees the table
destructor TpvScene3DPlanetVolumeStrokes.TColumnTable.Destroy;
begin
 fKeys:=nil;
 fSlots:=nil;
 inherited Destroy;
end;

// Doubles the table and puts every key into it again
procedure TpvScene3DPlanetVolumeStrokes.TColumnTable.Grow;
var OldKeys:TColumnKeys;
    OldSlots:TColumnSlots;
    Index:TpvInt32;
begin
 OldKeys:=fKeys;
 OldSlots:=fSlots;
 fKeys:=nil;
 fSlots:=nil;
 SetLength(fKeys,Max(4096,(fMask+1)*2));
 SetLength(fSlots,length(fKeys));
 fMask:=length(fKeys)-1;
 for Index:=0 to fMask do begin
  fKeys[Index]:=-1;
 end;
 fCount:=0;
 for Index:=0 to length(OldKeys)-1 do begin
  if OldKeys[Index]>=0 then begin
   Add(OldKeys[Index],OldSlots[Index]);
  end;
 end;
end;

// The record index of a column, -1 where it has none
function TpvScene3DPlanetVolumeStrokes.TColumnTable.Find(const aKey:TpvInt64):TpvInt32;
var Index:TpvInt32;
begin
 result:=-1;
 if fMask<0 then begin
  exit;
 end;
 Index:=TpvInt32(TpvUInt32((TpvUInt64(aKey)*TpvUInt64(2654435761)) shr 8)) and fMask;
 while fKeys[Index]>=0 do begin
  if fKeys[Index]=aKey then begin
   result:=fSlots[Index];
   exit;
  end;
  Index:=(Index+1) and fMask;
 end;
end;

// Adds a column with its record index; it must not be in the table yet
procedure TpvScene3DPlanetVolumeStrokes.TColumnTable.Add(const aKey:TpvInt64;const aIndex:TpvInt32);
var Index:TpvInt32;
begin
 if (fCount*2)>=(fMask+1) then begin
  Grow;
 end;
 Index:=TpvInt32(TpvUInt32((TpvUInt64(aKey)*TpvUInt64(2654435761)) shr 8)) and fMask;
 while fKeys[Index]>=0 do begin
  Index:=(Index+1) and fMask;
 end;
 fKeys[Index]:=aKey;
 fSlots[Index]:=aIndex;
 inc(fCount);
end;

// Forgets every column
procedure TpvScene3DPlanetVolumeStrokes.TColumnTable.Clear;
begin
 fKeys:=nil;
 fSlots:=nil;
 fCount:=0;
 fMask:=-1;
end;

// Becomes a copy of another table, with arrays of its own
procedure TpvScene3DPlanetVolumeStrokes.TColumnTable.Assign(const aOther:TColumnTable);
begin
 fKeys:=Copy(aOther.fKeys,0,length(aOther.fKeys));
 fSlots:=Copy(aOther.fSlots,0,length(aOther.fSlots));
 fCount:=aOther.fCount;
 fMask:=aOther.fMask;
end;

{ TpvScene3DPlanetVolumeStrokes }

// The strokes on aData
constructor TpvScene3DPlanetVolumeStrokes.Create(const aData:TpvScene3DPlanetVolumeData);
begin
 inherited Create;
 fData:=aData;
 fOnShape:=nil;
 fOnMask:=nil;
 fCountShapes:=0;
 fChangedKeys:=nil;
 fCountChangedKeys:=0;
 fChangedTable:=TColumnTable.Create;
 fNormalPages:=nil;
 fCountNormalPages:=0;
 fNormalTable:=TColumnTable.Create;
 fFlattenTable:=TColumnTable.Create;
 fFlattenColumns:=nil;
 fSmoothTable:=TColumnTable.Create;
 fSmoothColumns:=nil;
 fPlanning:=false;
 fPlanPageTable:=TColumnTable.Create;
 fSavedFlattenTable:=TColumnTable.Create;
 fSavedFlattenColumns:=nil;
 fSavedCountFlattenColumns:=0;
 fGestureSaved:=false;
end;

// Frees the tables of the flattenings and the smoothing
destructor TpvScene3DPlanetVolumeStrokes.Destroy;
begin
 fChangedKeys:=nil;
 FreeAndNil(fChangedTable);
 fNormalPages:=nil;
 FreeAndNil(fNormalTable);
 FreeAndNil(fFlattenTable);
 fFlattenColumns:=nil;
 FreeAndNil(fSmoothTable);
 fSmoothColumns:=nil;
 FreeAndNil(fPlanPageTable);
 FreeAndNil(fSavedFlattenTable);
 fSavedFlattenColumns:=nil;
 inherited Destroy;
end;

// Notes the pages of a column between two levels as pages the stroke may write, each once; with aOnlyExisting only
// pages whose entry is not untouched (or that the plan has noted already). Nothing is made here: the plan counts as
// having made its pages while it is walked (see ColumnUntouched), and Plan makes them all at once afterwards, or none.
procedure TpvScene3DPlanetVolumeStrokes.PlanLevels(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32;const aOnlyExisting:Boolean);
var ColumnX,ColumnY,PageX,PageY,PageZ:TpvInt32;
    Key,Entry:TpvUInt32;
//  Page:TpvScene3DPlanetVolumeData.PPage;
    ColumnBit:TpvUInt64;
    PlanIndex:TpvInt32;
    PlanPage:PPlanPage;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,fData.ColumnResolution,ColumnX,ColumnY);
 PageX:=ColumnX shr TpvScene3DPlanetVolumeData.PageShift;
 PageY:=ColumnY shr TpvScene3DPlanetVolumeData.PageShift;
 ColumnBit:=TpvUInt64(1) shl ((((ColumnY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+(ColumnX and TpvScene3DPlanetVolumeData.PageMask)));
 for PageZ:=Max(aFirstLevel,0) shr TpvScene3DPlanetVolumeData.PageShift to
            Min(aLastLevel,fData.CountLevels-1) shr TpvScene3DPlanetVolumeData.PageShift do begin
  Key:=fData.PageKey(PageX,PageY,PageZ);
  PlanIndex:=fPlanPageTable.Find(Key);
  if PlanIndex>=0 then begin
   PlanPage:=@fPlan.Pages[PlanIndex];
   PlanPage^.ColumnMask:=PlanPage^.ColumnMask or ColumnBit;
   continue;
  end;
  Entry:=fData.GetEntry(PageX,PageY,PageZ) and TpvScene3DPlanetVolumeData.EntryPageMask;
  if aOnlyExisting and (Entry=TpvScene3DPlanetVolumeData.EntryUntouched) then begin
   continue;
  end;
  {
  Page:=fData.AcquirePageForGPU(PageX,PageY,PageZ);
  if not assigned(Page) then begin
   continue;
  end;
  }
  if (PageZ<0) or (PageZ>=fData.PageLayers) then begin
   continue;
  end;
  if length(fPlan.Pages)<=fPlan.CountPages then begin
   SetLength(fPlan.Pages,(fPlan.CountPages*2)+16);
  end;
  PlanPage:=@fPlan.Pages[fPlan.CountPages];
  PlanPage^.Key:=Key;
  // The slot once Plan has made the page
  PlanPage^.Slot:=0;
  {
  PlanPage^.Slot:=(fData.GetEntry(PageX,PageY,PageZ) and TpvScene3DPlanetVolumeData.EntryPageMask)-
                  TpvScene3DPlanetVolumeData.EntryFirstPage;
  }
  PlanPage^.Untouched:=Entry=TpvScene3DPlanetVolumeData.EntryUntouched;
  PlanPage^.ColumnMask:=ColumnBit;
  fPlanPageTable.Add(Key,fPlan.CountPages);
  inc(fPlan.CountPages);
 end;
end;

// Hands out the pages written since the last call, with doubles
function TpvScene3DPlanetVolumeStrokes.TakeWrittenKeys(out aKeys:TPageKeys):TpvSizeInt;
begin
 result:=fCountWrittenKeys;
 aKeys:=Copy(fWrittenKeys,0,fCountWrittenKeys);
 fCountWrittenKeys:=0;
end;

// Notes a column for the kinds that work column by column
procedure TpvScene3DPlanetVolumeStrokes.PlanColumn(const aColumnX,aColumnY:TpvInt32);
var Column:PColumn;
begin
 if length(fPlan.Columns)<=fPlan.CountColumns then begin
  SetLength(fPlan.Columns,(fPlan.CountColumns*2)+16);
 end;
 Column:=@fPlan.Columns[fPlan.CountColumns];
 Column^.ColumnX:=aColumnX;
 Column^.ColumnY:=aColumnY;
 inc(fPlan.CountColumns);
end;

// The plan of a stroke for the GPU: the same walk as Apply, writing nothing, noting the pages and the columns instead.
// A flattening keeps the stroke ids of its columns while planned, as the GPU does in its table. The pages of the plan
// are the only ones the GPU writes. They are made after the walk, all of them or none: where the pool cannot hold the
// missing ones (or making one raises), nothing is made, the stroke ids of the flattening are as before and the plan is
// not Complete, so that the stroke does not run in part.
procedure TpvScene3DPlanetVolumeStrokes.Plan(const aStroke:TpvScene3DPlanetVolumeStroke;out aPlan:TStrokePlan);
var Keys:TpvScene3DPlanetVolumeData.TPageKeys;
    Index:TpvSizeInt;
    PlanPage:PPlanPage;
    PageX,PageY,PageZ:TpvInt32;
begin
 Walk(aStroke,true);
 fPlan.Complete:=false;
 try

  // The pages, all or none
  Keys:=nil;
  SetLength(Keys,fPlan.CountPages);
  for Index:=0 to fPlan.CountPages-1 do begin
   Keys[Index]:=fPlan.Pages[Index].Key;
  end;
  fPlan.MissingPages:=fData.CountMissingPages(Keys,fPlan.CountPages);
  if (fPlan.MissingPages>=0) and fData.ReservePages(Keys,fPlan.CountPages,true) then begin
   fPlan.Complete:=true;
   for Index:=0 to fPlan.CountPages-1 do begin
    PlanPage:=@fPlan.Pages[Index];
    fData.KeyToPage(PlanPage^.Key,PageX,PageY,PageZ);
    PlanPage^.Slot:=(fData.GetEntry(PageX,PageY,PageZ) and TpvScene3DPlanetVolumeData.EntryPageMask)-
                    TpvScene3DPlanetVolumeData.EntryFirstPage;
   end;
  end;

 finally
  // What the walk kept of the columns of a flattening only stays with the pages
  if fPlan.Complete then begin
   fSavedFlattenTable.Clear;
   fSavedFlattenColumns:=nil;
   fGestureSaved:=false;
  end else begin
   RestoreGesture;
  end;
 end;

 aPlan:=fPlan;
 SetLength(aPlan.Pages,aPlan.CountPages);
 SetLength(aPlan.Columns,aPlan.CountColumns);
 fPlan.Pages:=nil;
 fPlan.Columns:=nil;
end;

// The pages a stroke would have to make to run, by the walk of Plan without making any; the flattening table as
// before. -1 where one of them lies outside of the grid.
function TpvScene3DPlanetVolumeStrokes.MissingPages(const aStroke:TpvScene3DPlanetVolumeStroke):TpvSizeInt;
var Keys:TpvScene3DPlanetVolumeData.TPageKeys;
    Index:TpvSizeInt;
begin
 Walk(aStroke,true);
 try
  Keys:=nil;
  SetLength(Keys,fPlan.CountPages);
  for Index:=0 to fPlan.CountPages-1 do begin
   Keys[Index]:=fPlan.Pages[Index].Key;
  end;
  result:=fData.CountMissingPages(Keys,fPlan.CountPages);
 finally
  RestoreGesture;
  fPlan.Pages:=nil;
  fPlan.Columns:=nil;
 end;
end;

// Keeps what the flattenings kept of their columns, so that a walk that does not end in a stroke can leave it as it
// was; the only state of a gesture a walk changes (a smoothing takes its pictures only when it runs)
procedure TpvScene3DPlanetVolumeStrokes.SaveGesture;
begin
 fSavedFlattenTable.Assign(fFlattenTable);
 fSavedFlattenColumns:=Copy(fFlattenColumns,0,length(fFlattenColumns));
 fSavedCountFlattenColumns:=fCountFlattenColumns;
 fGestureSaved:=true;
end;

// Puts back what SaveGesture kept
procedure TpvScene3DPlanetVolumeStrokes.RestoreGesture;
begin
 if fGestureSaved then begin
  fFlattenTable.Assign(fSavedFlattenTable);
  fFlattenColumns:=fSavedFlattenColumns;
  fCountFlattenColumns:=fSavedCountFlattenColumns;
  fSavedFlattenTable.Clear;
  fSavedFlattenColumns:=nil;
  fGestureSaved:=false;
 end;
end;

// The walk of a plan: the pages and columns noted in fPlan, nothing made, the flattening table saved before (see
// SaveGesture); where the walk raises, the table is put back
procedure TpvScene3DPlanetVolumeStrokes.Walk(const aStroke:TpvScene3DPlanetVolumeStroke;const aSaveGesture:Boolean);
var Center:TpvVector3D;
begin
 fGestureSaved:=false;
 if aSaveGesture and (aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Flatten) then begin
  SaveGesture;
 end;
 fPlan.Complete:=false;
 fPlan.MissingPages:=0;
 fPlan.Pages:=nil;
 fPlan.CountPages:=0;
 fPlan.Columns:=nil;
 fPlan.CountColumns:=0;
 fPlan.WallCells:=0;
 fPlan.SmoothBlur:=TpvVector4D.Create(0.0,0.0,0.0,0.0);
 fPlanPageTable.Clear;

 // The frame and the reach of the brush shape, as the kinds work them out
 Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 case aStroke.Kind of
  TpvScene3DPlanetVolumeStrokeKind.Flatten:begin
   fPlan.Frame:=ShapeFrame(Center,Center.Normalize,aStroke.ShapeRotation);
  end;
  else begin
   fPlan.Frame:=ShapeFrame(Center,aStroke.Normal,aStroke.ShapeRotation);
  end;
 end;
 if aStroke.Shape>0 then begin
  fPlan.ShapeReach:=aStroke.Radius*ShapeCornerFactor;
 end else begin
  fPlan.ShapeReach:=aStroke.Radius;
 end;

 // The hull, as ApplyCarveFill reaches
 case aStroke.Kind of
  TpvScene3DPlanetVolumeStrokeKind.Bore:begin
   fPlan.HullCenter:=aStroke.Position;
   fPlan.HullReach:=sqrt(sqr(aStroke.Radius)+sqr(Max(aStroke.Inner,0.0)));
  end;
  TpvScene3DPlanetVolumeStrokeKind.Form:begin
   FormBounds(aStroke,fPlan.HullCenter,fPlan.HullReach);
  end;
  else begin
   fPlan.HullCenter:=Center;
   fPlan.HullReach:=aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5);
  end;
 end;

 // The walk
 fPlanning:=true;
 try
  try
   ApplyStroke(aStroke);
  except
   if aSaveGesture then begin
    RestoreGesture;
   end;
   raise;
  end;
 finally
  fPlanning:=false;
 end;
end;

// Forgets what the flattenings kept of their columns, as when a new flattening stroke begins
procedure TpvScene3DPlanetVolumeStrokes.ForgetFlattenColumns;
begin
 fFlattenTable.Clear;
 fFlattenColumns:=nil;
 fCountFlattenColumns:=0;
end;

// t*t*(3-2t) of the value clamped to [0, 1]
class function TpvScene3DPlanetVolumeStrokes.Smoothstep(const aValue:TpvDouble):TpvDouble;
var t:TpvDouble;
begin
 t:=Min(Max(aValue,0.0),1.0);
 result:=t*t*(3.0-(2.0*t));
end;

// The point of the segment from aFrom to aTo nearest to aPoint
class function TpvScene3DPlanetVolumeStrokes.ClosestOnSegment(const aPoint,aFrom,aTo:TpvVector3D):TpvVector3D;
var Segment:TpvVector3D;
    LengthSquared,t:TpvDouble;
begin
 Segment:=aTo-aFrom;
 LengthSquared:=Segment.SquaredLength;
 if LengthSquared<Double(1e-20) then begin
  result:=aFrom;
 end else begin
  t:=Min(Max((aPoint-aFrom).Dot(Segment)/LengthSquared,0.0),1.0);
  result:=aFrom+(Segment*t);
 end;
end;

// The distance of the segment from aFrom to aTo from the line through the planet center along aDirection (a unit
// vector), and the point of the segment nearest to it
class function TpvScene3DPlanetVolumeStrokes.RaySegmentDistance(const aDirection,aFrom,aTo:TpvVector3D;out aClosest:TpvVector3D):TpvDouble;
var FromLateral,ToLateral,Segment:TpvVector3D;
    LengthSquared,t:TpvDouble;
begin
 // Both ends projected onto the plane across the line; the nearest point of the projected segment to the line
 FromLateral:=aFrom-(aDirection*aFrom.Dot(aDirection));
 ToLateral:=aTo-(aDirection*aTo.Dot(aDirection));
 Segment:=ToLateral-FromLateral;
 LengthSquared:=Segment.SquaredLength;
 if LengthSquared<Double(1e-20) then begin
  t:=0.0;
 end else begin
  t:=Min(Max(-FromLateral.Dot(Segment)/LengthSquared,0.0),1.0);
 end;
 aClosest:=aFrom+((aTo-aFrom)*t);
 result:=(FromLateral+(Segment*t)).Length;
end;

// The frame a brush shape lies in: the tangent frame at the stroke center rotated by aRotation about the up axis,
// then turned the shortest way from the up axis onto aNormal (z of the frame)
class function TpvScene3DPlanetVolumeStrokes.ShapeFrame(const aCenter,aNormal:TpvVector3D;const aRotation:TpvDouble):TFrame;
var Up,TangentX,TangentY,Half:TpvVector3D;
    s,c:TpvDouble;
begin
 Up:=aCenter.Normalize;
 TangentX:=TpvVector3D.Create(Up.y-Up.z,Up.z-Up.x,Up.x-Up.y).Normalize;
 TangentY:=Up.Cross(TangentX).Normalize;
 SinCos(aRotation,s,c);
 result.AxisX:=(TangentX*c)-(TangentY*s);
 result.AxisY:=(TangentX*s)+(TangentY*c);
 Half:=(Up+aNormal)*(1.0/Max(1.0+Up.Dot(aNormal),Double(1e-2)));
 result.AxisX:=(result.AxisX-(Half*result.AxisX.Dot(aNormal))).Normalize;
 result.AxisY:=(result.AxisY-(Half*result.AxisY.Dot(aNormal))).Normalize;
 result.AxisZ:=aNormal;
end;

// The weight in [0, 1] of the brush shape at aOffset from its center: the shape texture over the square of half side
// Radius, bilinear, its smoothing levels blended by the softness, falling off along the normal from 0.8 to 1.2 times
// the radius
function TpvScene3DPlanetVolumeStrokes.ShapeWeightAt(const aStroke:TpvScene3DPlanetVolumeStroke;const aFrame:TFrame;const aOffset:TpvVector3D):TpvDouble;
var u,v,Depth,Soft:TpvDouble;
    x0,y0,x1,y1,Level,NextLevel:TpvInt32;

 // The bilinear texel value at one smoothing level
 function Bilinear(const aLevel:TpvInt32):TpvDouble;
 begin
  result:=(((fOnShape(aStroke.Shape,aLevel,x0,y0)*(1.0-u))+(fOnShape(aStroke.Shape,aLevel,x1,y0)*u))*(1.0-v))+
          (((fOnShape(aStroke.Shape,aLevel,x0,y1)*(1.0-u))+(fOnShape(aStroke.Shape,aLevel,x1,y1)*u))*v);
 end;

begin
 result:=0.0;
 if not assigned(fOnShape) then begin
  exit;
 end;
 u:=aOffset.Dot(aFrame.AxisX)/aStroke.Radius;
 v:=aOffset.Dot(aFrame.AxisY)/aStroke.Radius;
 Depth:=abs(aOffset.Dot(aFrame.AxisZ))/aStroke.Radius;
 if (abs(u)<1.0) and (abs(v)<1.0) and (Depth<Double(1.2)) then begin
  u:=Max((((u*0.5)+0.5)*ShapeSize)-0.5,0.0);
  v:=Max((((v*0.5)+0.5)*ShapeSize)-0.5,0.0);
  x0:=Min(Trunc(u),ShapeSize-1);
  y0:=Min(Trunc(v),ShapeSize-1);
  x1:=Min(x0+1,ShapeSize-1);
  y1:=Min(y0+1,ShapeSize-1);
  u:=u-x0;
  v:=v-y0;
  Soft:=Min(Max(aStroke.ShapeSoft,0.0),1.0)*(ShapeLevels-1);
  Level:=Min(Trunc(Soft),ShapeLevels-1);
  NextLevel:=Min(Level+1,ShapeLevels-1);
  Soft:=Soft-Level;
  result:=(Bilinear(Level)*(1.0-Soft))+(Bilinear(NextLevel)*Soft);
  result:=result*Smoothstep((Double(1.2)-Depth)/Double(0.4));
 end;
end;

// The weight of the brush shape swept along the capsule at aPosition: the largest weight of the shape placed along the
// capsule at steps of a sixteenth of its radius
function TpvScene3DPlanetVolumeStrokes.ShapeWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aFrame:TFrame;const aPosition:TpvVector3D):TpvDouble;
var Segment:TpvVector3D;
    Steps,StepIndex:TpvInt32;
begin
 // The count of steps with a hundredth of a step of slack, so that a length of a whole number of steps gives the same
 // count in single precision on the GPU as here
 Segment:=aStroke.Position-aStroke.PreviousPosition;
 Steps:=Max(0,Ceil((Segment.Length/(aStroke.Radius*Double(0.0625)))-Double(0.01)));
 result:=0.0;
 for StepIndex:=0 to Steps do begin
  if Steps>0 then begin
   result:=Max(result,
               ShapeWeightAt(aStroke,aFrame,aPosition-(aStroke.PreviousPosition+(Segment*(TpvDouble(StepIndex)/Steps)))));
  end else begin
   result:=Max(result,ShapeWeightAt(aStroke,aFrame,aPosition-aStroke.Position));
  end;
 end;
end;

// The round falloff at aDistance from the capsule: one inside the inner radius, smoothly down to zero at the radius
function TpvScene3DPlanetVolumeStrokes.FalloffWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aDistance:TpvDouble):TpvDouble;
begin
 result:=Smoothstep((aStroke.Radius-aDistance)/Max(aStroke.Radius-aStroke.Inner,Double(1e-3)));
end;

// The composed field at any planet-local position: bilinear over the four columns around it and linear between the
// two levels around it
function TpvScene3DPlanetVolumeStrokes.SampleAt(const aPosition:TpvVector3D):TpvDouble;
var u,v,ColumnU,ColumnV,LevelAt,FractionU,FractionV,FractionLevel:TpvDouble;
    ColumnX,ColumnY,Level:TpvInt32;

 // The value at one of the four columns, linear between the levels
 function At(const aColumnX,aColumnY:TpvInt32):TpvDouble;
 begin
  result:=(fData.GetValue(aColumnX,aColumnY,Level)*(1.0-FractionLevel))+
          (fData.GetValue(aColumnX,aColumnY,Level+1)*FractionLevel);
 end;

begin
 TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedEncode(aPosition,u,v);
 ColumnU:=u*fData.ColumnResolution;
 ColumnV:=v*fData.ColumnResolution;
 ColumnX:=Floor(ColumnU);
 ColumnY:=Floor(ColumnV);
 FractionU:=ColumnU-ColumnX;
 FractionV:=ColumnV-ColumnY;
 LevelAt:=Min(Max((aPosition.Length-fData.BottomRadius)/fData.LevelHeight,1.0),fData.CountLevels-2.0);
 Level:=Floor(LevelAt);
 FractionLevel:=LevelAt-Level;
 result:=(((At(ColumnX,ColumnY)*(1.0-FractionU))+(At(ColumnX+1,ColumnY)*FractionU))*(1.0-FractionV))+
         (((At(ColumnX,ColumnY+1)*(1.0-FractionU))+(At(ColumnX+1,ColumnY+1)*FractionU))*FractionV);
end;

// Notes the page of a sample as changed by the stroke running now
procedure TpvScene3DPlanetVolumeStrokes.NoteChanged(const aColumnX,aColumnY,aLevel:TpvInt32);
var ColumnX,ColumnY:TpvInt32;
    Key:TpvUInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,fData.ColumnResolution,ColumnX,ColumnY);
 Key:=fData.PageKey(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                    ColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                    aLevel shr TpvScene3DPlanetVolumeData.PageShift);
 if fChangedTable.Find(Key)>=0 then begin
  exit;
 end;
 if length(fChangedKeys)<=fCountChangedKeys then begin
  SetLength(fChangedKeys,(fCountChangedKeys*2)+16);
 end;
 fChangedKeys[fCountChangedKeys]:=Key;
 fChangedTable.Add(Key,fCountChangedKeys);
 inc(fCountChangedKeys);
end;

// The normals of the pages the stroke changed and of their neighbors: every page around a changed one (the same ones
// as UpdatePageNormalsAround of the volume visits, over the folds of the map) gathered once, then each renewed once,
// so that a page next to many changed ones is not worked out again for each of them
procedure TpvScene3DPlanetVolumeStrokes.FinishChanged;
var Index:TpvSizeInt;
    PageX,PageY,PageZ,OffsetX,OffsetY,OffsetZ,ColumnX,ColumnY,NeighborX,NeighborY,NeighborZ:TpvInt32;
    Key:TpvInt64;
    Position:PPagePosition;
begin
 // The pages around the changed ones, each once
 fNormalTable.Clear;
 fCountNormalPages:=0;
 for Index:=0 to fCountChangedKeys-1 do begin
  fData.KeyToPage(fChangedKeys[Index],PageX,PageY,PageZ);
  for OffsetZ:=-1 to 1 do begin
   for OffsetY:=-1 to 1 do begin
    for OffsetX:=-1 to 1 do begin
     TpvScene3DPlanetVolumeData.WrapColumn((PageX+OffsetX) shl TpvScene3DPlanetVolumeData.PageShift,
                                          (PageY+OffsetY) shl TpvScene3DPlanetVolumeData.PageShift,
                                          fData.ColumnResolution,ColumnX,ColumnY);
     NeighborX:=ColumnX shr TpvScene3DPlanetVolumeData.PageShift;
     NeighborY:=ColumnY shr TpvScene3DPlanetVolumeData.PageShift;
     NeighborZ:=PageZ+OffsetZ;
     Key:=(TpvInt64(NeighborZ+1) shl 40) or (TpvInt64(NeighborY) shl 20) or TpvInt64(NeighborX);
     if fNormalTable.Find(Key)>=0 then begin
      continue;
     end;
     if length(fNormalPages)<=fCountNormalPages then begin
      SetLength(fNormalPages,(fCountNormalPages*2)+16);
     end;
     Position:=@fNormalPages[fCountNormalPages];
     Position^.PageX:=NeighborX;
     Position^.PageY:=NeighborY;
     Position^.PageZ:=NeighborZ;
     fNormalTable.Add(Key,fCountNormalPages);
     inc(fCountNormalPages);
    end;
   end;
  end;
 end;

 // Their normals
 for Index:=0 to fCountNormalPages-1 do begin
  Position:=@fNormalPages[Index];
  fData.UpdatePageNormals(Position^.PageX,Position^.PageY,Position^.PageZ);
 end;
 fCountChangedKeys:=0;
 fChangedTable.Clear;
end;

// The columns whose rays may pass within aOuter of aCenter, each once: the window around the nearest column, as wide
// as the narrowest column spacing there needs, with the folds of the octahedral map resolved
function TpvScene3DPlanetVolumeStrokes.CollectColumns(const aCenter:TpvVector3D;const aOuter:TpvDouble):TColumns;
type TColumnNumbers=array of TpvInt64;
var CenterX,CenterY,HalfWidth,OffsetX,OffsetY,ColumnX,ColumnY,Count,Index,Unique,Gap,Position:TpvInt32;
    Spacing,Radius:TpvDouble;
    Numbers:TColumnNumbers;
    Number:TpvInt64;
    Column:PColumn;
begin
 fData.NearestColumn(aCenter,CenterX,CenterY);
 Radius:=Max(aCenter.Length,fData.BottomRadius);

 // The spacing of the columns around the center at the radius of the center, the narrower of both directions and
 // halved for the distortion of the map over the window
 Spacing:=Min((fData.ColumnDirection(CenterX+1,CenterY)-fData.ColumnDirection(CenterX-1,CenterY)).Length,
              (fData.ColumnDirection(CenterX,CenterY+1)-fData.ColumnDirection(CenterX,CenterY-1)).Length)*0.5*Radius;
 Spacing:=Max(Spacing*0.5,Double(1e-4));
 HalfWidth:=Min(Ceil(aOuter/Spacing)+1,fData.ColumnResolution shr 1);

 // The wrapped columns of the window, sorted, each once
 Numbers:=nil;
 SetLength(Numbers,sqr((HalfWidth*2)+1));
 Count:=0;
 for OffsetY:=-HalfWidth to HalfWidth do begin
  for OffsetX:=-HalfWidth to HalfWidth do begin
   TpvScene3DPlanetVolumeData.WrapColumn(CenterX+OffsetX,CenterY+OffsetY,fData.ColumnResolution,ColumnX,ColumnY);
   Numbers[Count]:=(TpvInt64(ColumnY)*fData.ColumnResolution)+ColumnX;
   inc(Count);
  end;
 end;
 if Count>1 then begin
  // Shell sort, as the window may hold many columns
  Gap:=1;
  while Gap<(Count div 3) do begin
   Gap:=(Gap*3)+1;
  end;
  while Gap>=1 do begin
   for Index:=Gap to Count-1 do begin
    Number:=Numbers[Index];
    Position:=Index;
    while (Position>=Gap) and (Numbers[Position-Gap]>Number) do begin
     Numbers[Position]:=Numbers[Position-Gap];
     dec(Position,Gap);
    end;
    Numbers[Position]:=Number;
   end;
   Gap:=Gap div 3;
  end;
 end;
 result:=nil;
 SetLength(result,Count);
 Unique:=0;
 for Index:=0 to Count-1 do begin
  if (Index=0) or (Numbers[Index]<>Numbers[Index-1]) then begin
   Column:=@result[Unique];
   Column^.ColumnX:=Numbers[Index] mod fData.ColumnResolution;
   Column^.ColumnY:=Numbers[Index] div fData.ColumnResolution;
   inc(Unique);
  end;
 end;
 SetLength(result,Unique);
end;

// The mask of a stroke at a column: nothing masked where the stroke respects no layer or nobody answers
procedure TpvScene3DPlanetVolumeStrokes.MaskAt(const aStroke:TpvScene3DPlanetVolumeStroke;const aColumnX,aColumnY:TpvInt32;out aDistance,aCoverage:TpvDouble);
begin
 if (aStroke.MaskBits<>0) and assigned(fOnMask) then begin
  fOnMask(aColumnX,aColumnY,aStroke.MaskBits,aDistance,aCoverage);
 end else begin
  aDistance:=-1e6;
  aCoverage:=0.0;
 end;
end;

// Whether a column has no stored page and no uniform entry between two levels: the height map alone decides there.
// While planned, a page the plan has noted counts as stored, as Plan makes it before the stroke runs.
function TpvScene3DPlanetVolumeStrokes.ColumnUntouched(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32):Boolean;
var PageZ:TpvInt32;
begin
 result:=true;
 for PageZ:=Max(aFirstLevel,0) shr TpvScene3DPlanetVolumeData.PageShift to
            Min(aLastLevel,fData.CountLevels-1) shr TpvScene3DPlanetVolumeData.PageShift do begin
  if fData.GetEntry(aColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                    aColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                    PageZ)<>TpvScene3DPlanetVolumeData.EntryUntouched then begin
   result:=false;
   exit;
  end;
  if fPlanning and
     (fPlanPageTable.Find(fData.PageKey(aColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                                        aColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                                        PageZ))>=0) then begin
   result:=false;
   exit;
  end;
 end;
end;

// Writes a sample a stroke changed, notes its page and, where the stroke has a journal, the change
procedure TpvScene3DPlanetVolumeStrokes.WriteSample(const aStroke:TpvScene3DPlanetVolumeStroke;const aColumnX,aColumnY,aLevel:TpvInt32;const aBefore,aAfter:TpvScene3DPlanetVolumeData.TSample);
begin
 if (aBefore.Carve=aAfter.Carve) and (aBefore.Fill=aAfter.Fill) and (aBefore.Delta=aAfter.Delta) then begin
  exit;
 end;
 // A sample that cannot be written (its page missing and the pool at its limit, which Apply has ruled out before) ends
 // the stroke with an exception, so that Apply puts everything back instead of leaving a part of it
 if not fData.TrySetSample(aColumnX,aColumnY,aLevel,aAfter) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume sample of a stroke not written');
 end;
 NoteChanged(aColumnX,aColumnY,aLevel);
 if length(fWrittenKeys)<=fCountWrittenKeys then begin
  SetLength(fWrittenKeys,(fCountWrittenKeys*2)+16);
 end;
 fWrittenKeys[fCountWrittenKeys]:=fData.PageKey(aColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                                                aColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                                                aLevel shr TpvScene3DPlanetVolumeData.PageShift);
 inc(fCountWrittenKeys);
 if (aStroke.JournalID<>0) and KindTakesJournal(aStroke.Kind) then begin
  fData.AddJournalEntry(aStroke.JournalID,
                        fData.PageKey(aColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                                      aColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                                      aLevel shr TpvScene3DPlanetVolumeData.PageShift),
                        TpvScene3DPlanetVolumeData.SampleIndex(aColumnX and TpvScene3DPlanetVolumeData.PageMask,
                                                               aColumnY and TpvScene3DPlanetVolumeData.PageMask,
                                                               aLevel and TpvScene3DPlanetVolumeData.PageMask),
                        aBefore,
                        aAfter);
 end;
end;

// The ball the earth form of a stroke lies in: around the foot raised by half the height of the form, so that it
// encloses all of it
class procedure TpvScene3DPlanetVolumeStrokes.FormBounds(const aStroke:TpvScene3DPlanetVolumeStroke;out aCenter:TpvVector3D;out aRadius:TpvDouble);
var Height,Lift:TpvDouble;
begin
 case aStroke.Form of
  TpvScene3DPlanetVolumeForm.Cube:begin
   Height:=FormCubeHeight;
  end;
  TpvScene3DPlanetVolumeForm.Pyramid:begin
   Height:=FormPyramidHeight;
  end;
  else begin
   Height:=0.0;
  end;
 end;
 if Height>0.0 then begin
  Lift:=aStroke.FormSize.x*(Height-FormFoot)*0.5;
  aRadius:=aStroke.FormSize.x*sqrt(2.0+sqr((Height+FormFoot)*0.5));
 end else if TpvInt32(Ord(aStroke.Form))>=TpvInt32(Ord(TpvScene3DPlanetVolumeForm.Block)) then begin
  Lift:=aStroke.FormSize.y*0.5;
  aRadius:=sqrt(sqr(aStroke.FormSize.x)+sqr(Lift)+sqr(aStroke.FormSize.z));
 end else begin
  Lift:=0.0;
  aRadius:=aStroke.FormSize.x;
 end;
 aCenter:=aStroke.Position+(aStroke.AxisY*Lift);
end;

// The signed distance into an earth form at aPlace in its own frame (x along, y up from the foot, z across), positive
// inside; exact inside, a lower bound outside the corners
class function TpvScene3DPlanetVolumeStrokes.FormDistance(const aForm:TpvScene3DPlanetVolumeForm;const aPlace,aSize:TpvVector3D;const aSteps:TpvInt32):TpvDouble;
var Side,Radius,Angle,Segment,Local,Merlon,Top,Ring,Battlement,Body,Width,Run,Rise,x,y,Height,Column,Slab,Middle,StepDistance:TpvDouble;
    Count,Index,First,Turn:TpvInt32;

 // The radius of the narrowing body of a tower at the height aY
 function TowerRadius(const aY:TpvDouble):TpvDouble;
 begin
  result:=aSize.x*(1.0-((1.0-FormTowerTop)*Min(Max(aY/Max(Body,Double(0.1)),0.0),1.0)));
 end;

begin
 Side:=aSize.x-Max(abs(aPlace.x),abs(aPlace.z));
 case aForm of

  TpvScene3DPlanetVolumeForm.Cube:begin
   result:=Min(Side,Min(aPlace.y+(aSize.x*FormFoot),(aSize.x*FormCubeHeight)-aPlace.y));
  end;

  TpvScene3DPlanetVolumeForm.Pyramid:begin
   result:=Min(Min(Side,aPlace.y+(aSize.x*FormFoot)),
               ((Side*FormPyramidHeight)-aPlace.y)/sqrt(1.0+sqr(FormPyramidHeight)));
  end;

  TpvScene3DPlanetVolumeForm.Block:begin
   result:=Min(Min(aSize.x-abs(aPlace.x),aSize.z-abs(aPlace.z)),Min(aPlace.y,aSize.y-aPlace.y));
  end;

  TpvScene3DPlanetVolumeForm.Cylinder:begin
   result:=Min(aSize.x-sqrt(sqr(aPlace.x)+sqr(aPlace.z)),Min(aPlace.y,aSize.y-aPlace.y));
  end;

  TpvScene3DPlanetVolumeForm.Stairs:begin
   // Steps rising along x, each layer reaching to the end of the stairs, on a solid foot
   Count:=Max(aSteps,1);
   Run:=(aSize.x*2.0)/Count;
   Rise:=(aSize.y-FormStairsFoot)/Count;
   x:=aPlace.x+aSize.x;
   y:=aPlace.y-FormStairsFoot;
   First:=Floor(((x+y)-Rise)/(Run+Rise));
   result:=-1e6;
   for Index:=Min(Max(First,0),Count-1) to Min(Max(First+1,0),Count-1) do begin
    result:=Max(result,Min(x-(Index*Run),((Index+1)*Rise)-y));
   end;
   result:=Min(Min(result,aSize.x-aPlace.x),Min(aSize.z-abs(aPlace.z),aPlace.y));
  end;

  TpvScene3DPlanetVolumeForm.Tower:begin
   // The layout: the ring of battlements on top of a narrowing body
   Top:=aSize.x*FormTowerTop;
   Ring:=Min(Max(Top*Double(0.35),0.25),Min(1.0,Top*0.5));
   Battlement:=Min(Max(Ring*Double(1.2),Double(0.3)),Double(0.7));
   if (aSize.y<(Battlement+FormFoot+Double(0.3))) or (Top<Double(0.3)) then begin
    Body:=aSize.y;
    Count:=0;
   end else begin
    Body:=aSize.y-Battlement;
    if aSteps>0 then begin
     Count:=aSteps;
    end else begin
     Width:=Min(Max(Ring*Double(1.4),Double(0.35)),Double(1.2));
     Count:=Round((pi*2.0*(Top-(Ring*0.5)))/(2.0*Width));
    end;
    Count:=Min(Max(Count,3),FormMaximumPieces-FormTowerSlices);
   end;
   // The body, its slope gentle enough to take the way across as the distance
   Radius:=sqrt(sqr(aPlace.x)+sqr(aPlace.z));
   Top:=TowerRadius(Body);
   result:=Min(TowerRadius(aPlace.y)-Radius,Min(aPlace.y,Body-aPlace.y));
   // Around the rim every other of 2*Count pieces of the ring is a merlon, the first one from angle 0 on
   if Count>0 then begin
    Segment:=pi/Count;
    Angle:=ArcTan2(aPlace.z,aPlace.x);
    if Angle<0.0 then begin
     Angle:=Angle+(pi*2.0);
    end;
    Index:=Floor(Angle/Segment);
    Local:=Angle-(Index*Segment);
    Merlon:=Min(Local,Segment-Local)*Max(Radius,Double(0.1));
    if (Index and 1)<>0 then begin
     Merlon:=-Merlon;
    end;
    Merlon:=Min(Min(Min(Top-Radius,Radius-(Top-Ring)),Merlon),Min(aPlace.y,aSize.y-aPlace.y));
    result:=Max(result,Merlon);
   end;
  end;

  TpvScene3DPlanetVolumeForm.Wall:begin
   // The layout: merlons on the even ones of 2*Count-1 equal pieces along the top, both ends merlons
   Battlement:=Min(Max(aSize.z*Double(2.4),Double(0.3)),Double(0.7));
   if aSize.y<(Battlement+FormFoot+Double(0.3)) then begin
    Body:=aSize.y;
    Width:=0.0;
    Count:=0;
   end else begin
    Body:=aSize.y-Battlement;
    if aSteps>0 then begin
     Count:=aSteps;
    end else begin
     Count:=Round((((2.0*aSize.x)/Min(Max(aSize.z*2.0,0.5),Double(1.2)))+1.0)*0.5);
    end;
    Count:=Min(Max(Count,1),Min(FormMaximumPieces-1,Max(1,Floor((((2.0*aSize.x)/Double(0.3))+1.0)*0.5))));
    Width:=(2.0*aSize.x)/((2*Count)-1);
   end;
   result:=Min(Min(aSize.x-abs(aPlace.x),aSize.z-abs(aPlace.z)),Min(aPlace.y,Body-aPlace.y));
   if Count>0 then begin
    Index:=Min(Max(Round((((aPlace.x+aSize.x)/Width)-0.5)*0.5),0),Count-1);
    x:=aPlace.x-((-aSize.x)+(Width*((2*Index)+0.5)));
    Merlon:=Min(Min((Width*0.5)-abs(x),aSize.z-abs(aPlace.z)),Min(aPlace.y,aSize.y-aPlace.y));
    result:=Max(result,Merlon);
   end;
  end;

  TpvScene3DPlanetVolumeForm.Spiral:begin
   // The layout: steps winding around a central column, at least eight per turn
   Height:=Max(aSize.y-FormFoot,Double(0.3));
   Column:=Min(Max(aSize.x*Double(0.18),0.25),Double(0.6));
   if aSteps>0 then begin
    Count:=aSteps;
   end else begin
    Count:=Round(Height/Double(0.3));
   end;
   Count:=Min(Max(Count,3),FormMaximumPieces-1);
   Rise:=Height/Count;
   Middle:=(Column+aSize.x)*0.5;
   Segment:=(pi*2.0)/Max(8,Round((pi*2.0*Middle)/Double(0.55)));
   Slab:=Min(Max(Rise*1.5,Double(0.4)),Double(0.6));
   // The column, then the steps over the place, one in each turn
   Radius:=sqrt(sqr(aPlace.x)+sqr(aPlace.z));
   result:=Min(Column-Radius,Min(aPlace.y,aSize.y-aPlace.y));
   Angle:=ArcTan2(aPlace.z,aPlace.x);
   if Angle<0.0 then begin
    Angle:=Angle+(pi*2.0);
   end;
   Index:=Floor(Angle/Segment);
   Local:=Angle-(Index*Segment);
   StepDistance:=(Min(Local,Segment-Local)*Max(Radius,Double(0.1)))+Double(0.03);
   Turn:=Round((pi*2.0)/Segment);
   while Index<Count do begin
    Top:=FormFoot+((Index+1)*Rise);
    result:=Max(result,Min(Min(Min(aSize.x-Radius,Radius-(Column-Double(0.1))),StepDistance),
                           Min(aPlace.y-Max(Top-Slab,0.0),Top-aPlace.y)));
    inc(Index,Turn);
   end;
  end;

  else begin
   // The dome: a ball around the foot, half of it in the ground
   result:=aSize.x-aPlace.Length;
  end;

 end;
end;

// Dig, Fill, Bore and Form: the signed distance of the shape of the stroke at every sample around it, carved out or
// heaped up within the band; a sample with a correction is set to the hard union of its old value and the shape
procedure TpvScene3DPlanetVolumeStrokes.ApplyCarveFill(const aStroke:TpvScene3DPlanetVolumeStroke);
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,Direction,Closest,Position,Offset,FormCenter,Place:TpvVector3D;
    Reach,Outer,Lateral,Along,Height,Radius,LowRadius,HighRadius,Value,MaskDistance,MaskCoverage,Old,Wanted,Band,Plain,Stored:TpvDouble;
    ColumnX,ColumnY,Level,FirstLevel,LastLevel:TpvInt32;
    Build,Changes:Boolean;
    Before,After:TpvScene3DPlanetVolumeData.TSample;

 // The signed distance of the stroke shape at the sample of the column at aLevel, positive inside
 function ShapeDistance(const aLevel:TpvInt32):TpvDouble;
 var LevelRadius,a:TpvDouble;
 begin
  LevelRadius:=fData.LevelRadius(aLevel);
  Position:=Direction*LevelRadius;
  case aStroke.Kind of
   TpvScene3DPlanetVolumeStrokeKind.Bore:begin
    Offset:=Position-aStroke.Position;
    a:=Offset.Dot(aStroke.Normal);
    if aStroke.Inner>0.0 then begin
     result:=Min(aStroke.Radius-sqrt(Max(Offset.SquaredLength-sqr(a),0.0)),aStroke.Inner-abs(a));
    end else begin
     result:=aStroke.Radius-Offset.Length;
    end;
    if aStroke.Value>0.0 then begin
     result:=Min(result,LevelRadius-aStroke.Value);
    end;
   end;
   TpvScene3DPlanetVolumeStrokeKind.Form:begin
    Offset:=Position-aStroke.Position;
    Place:=TpvVector3D.Create(Offset.Dot(aStroke.AxisX),Offset.Dot(aStroke.AxisY),Offset.Dot(aStroke.AxisZ));
    result:=FormDistance(aStroke.Form,Place,aStroke.FormSize,aStroke.FormSteps);
   end;
   else begin
    result:=aStroke.Radius-(Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).Length;
   end;
  end;
  // The mask edge limits the shape
  result:=Min(result,-MaskDistance);
 end;

begin

 // The reach of the shape around its center
 Band:=fData.Band;
 case aStroke.Kind of
  TpvScene3DPlanetVolumeStrokeKind.Bore:begin
   Center:=aStroke.Position;
   Reach:=sqrt(sqr(aStroke.Radius)+sqr(Max(aStroke.Inner,0.0)));
   Build:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0;
  end;
  TpvScene3DPlanetVolumeStrokeKind.Form:begin
   FormBounds(aStroke,FormCenter,Reach);
   Center:=FormCenter;
   Build:=true;
  end;
  else begin
   Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
   Reach:=aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5);
   Build:=aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Fill;
  end;
 end;
 Outer:=Reach+Band;

 Columns:=CollectColumns(Center,Outer);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);

  // The lateral distance of the column from the shape: the capsule axis, or the center of the others
  if aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Dig,TpvScene3DPlanetVolumeStrokeKind.Fill] then begin
   Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
   Along:=Closest.Dot(Direction);
  end else begin
   Along:=Center.Dot(Direction);
   Lateral:=(Center-(Direction*Along)).Length;
   Closest:=Center;
  end;
  if (Along<=0.0) or (Lateral>=Outer) then begin
   continue;
  end;

  // The levels the shape may reach on this column
  if aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Dig,TpvScene3DPlanetVolumeStrokeKind.Fill] then begin
   LowRadius:=Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-(aStroke.Radius+Band);
   HighRadius:=Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+(aStroke.Radius+Band);
  end else begin
   Radius:=sqrt(Max(sqr(Outer)-sqr(Lateral),0.0));
   LowRadius:=Along-Radius;
   HighRadius:=Along+Radius;
  end;
  FirstLevel:=Max(1,Floor((LowRadius-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-2,Ceil((HighRadius-fData.BottomRadius)/fData.LevelHeight));
  if FirstLevel>LastLevel then begin
   continue;
  end;

  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);

  // A column the height map alone decides is only worked on where the stroke changes the field there: where the value
  // of the shape within the band (as stored) reaches over the plain field of the height map less the blend of the
  // composition, below which the smooth maximum leaves the plain field as it is (for a fill the same mirrored), with
  // CreationTolerance for the ground of the GPU, which the CPU only knows approximately. So every sample whose value
  // the stroke changes is written, also those around the surface it makes, from which the normals there are taken
  // (the gradient of the field over the neighbors of a sample)
  if ColumnUntouched(ColumnX,ColumnY,FirstLevel,LastLevel) then begin
   Height:=fData.ColumnHeight(ColumnX,ColumnY);
   Changes:=false;
   for Level:=FirstLevel to LastLevel do begin
    Value:=ShapeDistance(Level);
    if Value>-Band then begin
     Plain:=Min(Max(fData.LevelRadius(Level)-Height,-TpvScene3DPlanetVolumeData.GroundRange),TpvScene3DPlanetVolumeData.GroundRange);
     Stored:=TpvScene3DPlanetVolumeData.DecodeSample(TpvScene3DPlanetVolumeData.EncodeSample(Min(Value,Band)));
     if Build then begin
      Changes:=Stored>((-Plain)-(TpvScene3DPlanetVolumeData.Blend+CreationTolerance));
     end else begin
      Changes:=Stored>(Plain-(TpvScene3DPlanetVolumeData.Blend+CreationTolerance));
     end;
     if Changes then begin
      break;
     end;
    end;
   end;
   if not Changes then begin
    continue;
   end;
  end;

  // Planned only: the pages of the levels the shape may reach
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;

  // Every sample within the band of the shape
  for Level:=FirstLevel to LastLevel do begin
   Value:=ShapeDistance(Level);
   if Value>-Band then begin
    fData.GetSample(ColumnX,ColumnY,Level,Before);
    if Before.Delta<>0 then begin
     Old:=fData.GetValue(ColumnX,ColumnY,Level);
    end else begin
     Old:=0.0;
    end;
    After:=Before;
    if Build then begin
     After.Fill:=Max(Before.Fill,TpvScene3DPlanetVolumeData.EncodeSample(Min(Value,Band)));
    end else begin
     After.Carve:=Max(Before.Carve,TpvScene3DPlanetVolumeData.EncodeSample(Min(Value,Band)));
     if (Before.Fill<>TpvScene3DPlanetVolumeData.SampleNever) and
        (Before.Fill>TpvScene3DPlanetVolumeData.EncodeSample(Max(-Value,-Band))) then begin
      After.Fill:=TpvScene3DPlanetVolumeData.EncodeSample(Max(-Value,-Band));
     end;
    end;
    // A corrected sample becomes the hard union of what it was and the shape
    if Before.Delta<>0 then begin
     if Build then begin
      Wanted:=Min(Old,-Value);
     end else begin
      Wanted:=Max(Old,Value);
     end;
     After.Delta:=0;
     After.Delta:=TpvScene3DPlanetVolumeData.EncodeSample(Wanted-
                                                          fData.ComposeValue(fData.LevelRadius(Level),
                                                                             fData.GetComposeHeight(ColumnX,ColumnY,Level),
                                                                             After));
    end;
    WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
   end;
  end;

 end;

 FinishChanged;

end;

// Melt: the samples of columns with volume move towards the plain height map, at most the weight in meters per
// stroke within [-1, 1]; a sample that got there or never differed is reset to nothing written
procedure TpvScene3DPlanetVolumeStrokes.ApplyMelt(const aStroke:TpvScene3DPlanetVolumeStroke);
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,Direction,Closest:TpvVector3D;
    Lateral,Along,Height,Weight,Plain,Old,Wanted,MaskDistance,MaskCoverage,CenterRadius:TpvDouble;
    ColumnX,ColumnY,Level,FirstLevel,PageZ:TpvInt32;
    Before,After,Reset:TpvScene3DPlanetVolumeData.TSample;
    Entry:TpvUInt32;
begin
 Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 Reset.Carve:=TpvScene3DPlanetVolumeData.SampleNever;
 Reset.Fill:=TpvScene3DPlanetVolumeData.SampleNever;
 Reset.Delta:=0;
 Columns:=CollectColumns(Center,aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  Along:=Closest.Dot(Direction);
  if (Lateral>=aStroke.Radius) or (Along<=0.0) then begin
   continue;
  end;

  // At least a sixth of the strength even at the rim, less where masked
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  Weight:=Max(FalloffWeight(aStroke,Lateral),Double(0.15))*aStroke.Amount*(1.0-MaskCoverage);
  if Weight<=0.0 then begin
   continue;
  end;

  // From the radius below the lower of the ground and the stroke to the top, on the pages with volume only
  Height:=fData.ColumnHeight(ColumnX,ColumnY);
  CenterRadius:=Along;
  FirstLevel:=Max(0,Floor((Min(Height,CenterRadius)-(aStroke.Radius+fData.BottomRadius))/fData.LevelHeight));
  if fPlanning then begin
   // A margin of one page below, for the ground of the GPU, which the CPU only knows approximately
   PlanColumn(ColumnX,ColumnY);
   PlanLevels(ColumnX,ColumnY,FirstLevel-TpvScene3DPlanetVolumeData.PageSize,fData.CountLevels-1,true);
   continue;
  end;
  for Level:=FirstLevel to fData.CountLevels-1 do begin
   PageZ:=Level shr TpvScene3DPlanetVolumeData.PageShift;
   Entry:=fData.GetEntry(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                         ColumnY shr TpvScene3DPlanetVolumeData.PageShift,PageZ);
   if Entry=TpvScene3DPlanetVolumeData.EntryUntouched then begin
    continue;
   end;
   fData.GetSample(ColumnX,ColumnY,Level,Before);
   Plain:=Min(Max(fData.LevelRadius(Level)-Height,-1.0),1.0);
   Old:=Min(Max(fData.GetValue(ColumnX,ColumnY,Level),-1.0),1.0);
   if (abs(Plain-Old)>Double(0.01)) and (Level>0) and (Level<(fData.CountLevels-1)) then begin
    Wanted:=Old+Min(Max(Plain-Old,-Weight),Weight);
    After:=Before;
    After.Delta:=0;
    After.Delta:=TpvScene3DPlanetVolumeData.EncodeSample(Wanted-
                                                         fData.ComposeValue(fData.LevelRadius(Level),
                                                                            fData.GetComposeHeight(ColumnX,ColumnY,Level),
                                                                            After));
   end else begin
    After:=Reset;
   end;
   WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
  end;

 end;
 FinishChanged;
end;

// Wall: the samples near the upright plane of the normal at the distance Value move onto it, but only where the
// surface passes through near the plane with earth behind and air before, found on a grid of 0.15 m in the plane
// before anything is written, so that floors and ceilings at the wall stay and no plate grows out where it ends
procedure TpvScene3DPlanetVolumeStrokes.ApplyWall(const aStroke:TpvScene3DPlanetVolumeStroke);
const CellSize=Double(0.15);
type TNearCells=array of Boolean;
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,PlaneCenter,Up,Side,Place,Direction,Closest,Position:TpvVector3D;
    Reach,HalfLength,Outer,ShapeReach,Lateral,Along,Radius,Distance,Weight,Old,Wanted,MaskDistance,MaskCoverage:TpvDouble;
    Cells,CellX,CellY,ColumnX,ColumnY,Level,FirstLevel,LastLevel:TpvInt32;
    Near:TNearCells;
    Frame:TFrame;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
begin
 Reach:=Min(Max(aStroke.Radius*Double(0.6),0.5),Double(1.2));
 Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 HalfLength:=(aStroke.Position-aStroke.PreviousPosition).Length*0.5;
 // A shape reaches to the corners of its square
 if aStroke.Shape>0 then begin
  Frame:=ShapeFrame(Center,aStroke.Normal,aStroke.ShapeRotation);
  ShapeReach:=aStroke.Radius*ShapeCornerFactor;
 end else begin
  ShapeReach:=aStroke.Radius;
 end;
 Outer:=ShapeReach+HalfLength;

 // The grid in the plane: the earth behind and the air before each cell
 PlaneCenter:=Center-(aStroke.Normal*(aStroke.Normal.Dot(Center)-aStroke.Value));
 Up:=PlaneCenter.Normalize;
 Side:=Up.Cross(aStroke.Normal).Normalize;
 Up:=aStroke.Normal.Cross(Side).Normalize;
 Cells:=Ceil(Outer/CellSize)+1;
 fPlan.WallCells:=Cells;
 Near:=nil;
 if not fPlanning then begin
  SetLength(Near,sqr((Cells*2)+1));
  for CellY:=-Cells to Cells do begin
   for CellX:=-Cells to Cells do begin
    Place:=PlaneCenter+(Side*(CellX*CellSize))+(Up*(CellY*CellSize));
    Near[((CellY+Cells)*((Cells*2)+1))+(CellX+Cells)]:=(SampleAt(Place-(aStroke.Normal*Reach))<0.0) and
                                                       (SampleAt(Place+(aStroke.Normal*Reach))>0.0);
   end;
  end;
 end;

 Columns:=CollectColumns(Center,Outer);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  Along:=Closest.Dot(Direction);
  if (Along<=0.0) or (Lateral>=ShapeReach) then begin
   continue;
  end;
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  Radius:=sqrt(sqr(ShapeReach)-sqr(Lateral));
  FirstLevel:=Max(2,Ceil(((Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-3,Floor(((Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+Radius)-fData.BottomRadius)/fData.LevelHeight));
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;
  for Level:=FirstLevel to LastLevel do begin
   Position:=Direction*fData.LevelRadius(Level);
   Distance:=aStroke.Normal.Dot(Position)-aStroke.Value;
   if abs(Distance)>Reach then begin
    continue;
   end;
   Place:=Position-PlaneCenter;
   CellX:=Round(Place.Dot(Side)/CellSize);
   CellY:=Round(Place.Dot(Up)/CellSize);
   if (abs(CellX)>Cells) or (abs(CellY)>Cells) or not Near[((CellY+Cells)*((Cells*2)+1))+(CellX+Cells)] then begin
    continue;
   end;
   if aStroke.Shape>0 then begin
    Weight:=ShapeWeight(aStroke,Frame,Position);
   end else begin
    Weight:=FalloffWeight(aStroke,
                          (Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).Length);
   end;
   Weight:=Weight*aStroke.Amount*(1.0-MaskCoverage);
   if Weight<Double(1e-3) then begin
    continue;
   end;
   fData.GetSample(ColumnX,ColumnY,Level,Before);
   Old:=Min(Max(fData.GetValue(ColumnX,ColumnY,Level),-1.0),1.0);
   Wanted:=Old+((Min(Max(Distance,-1.0),1.0)-Old)*Weight);
   if abs(Wanted-Old)>Double(0.003) then begin
    After:=Before;
    After.Delta:=0;
    After.Delta:=TpvScene3DPlanetVolumeData.EncodeSample(Wanted-
                                                         fData.ComposeValue(fData.LevelRadius(Level),
                                                                            fData.GetComposeHeight(ColumnX,ColumnY,Level),
                                                                            After));
    WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
   end;
  end;
 end;
 FinishChanged;
end;

// Flatten: what is over the target becomes air, as high as the brush is wide, but not further than where the stroke
// began and not into the earth over a room; what is open under it fills up; earth with a room further down stays.
// A plate of the given thickness is made where nothing is under the target, and a stroke with an id thickens its own
// plate and finishes its own fill rather than taking them as ground. All of it upside down for a ceiling. Only the
// composed values change (through Delta), each column on its own.
procedure TpvScene3DPlanetVolumeStrokes.ApplyFlatten(const aStroke:TpvScene3DPlanetVolumeStroke);
type TLevelFlags=array of Boolean;
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,Direction,Closest:TpvVector3D;
    Frame:TFrame;
    Rim,Outer,ShapeReach,Distance,Side,Weight,Target,Cosine,Top,Depth,p,u,Wanted,Old,MaskDistance,MaskCoverage:TpvDouble;
    Way,ColumnX,ColumnY,TargetLevel,FloorLevel,Level,KeepIndex,FirstChanged,LastChanged,FirstVisited,LastVisited:TpvInt32;
    RoundBody,Earth,Fill,Again,Plate,Changed,Any,Ceiling,Deep:Boolean;
    ColumnKey:TpvInt64;
    Used:TLevelFlags;
    Changes:TLevelValues;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
    Keep:PFlattenColumn;

 // Whether a level is one the flattening works on, two levels off both ends
 function Inside(const aLevel:TpvInt32):Boolean;
 begin
  result:=(aLevel>=2) and (aLevel<=(fData.CountLevels-3));
 end;

 // The composed value of the column at a level
 function ValueOf(const aLevel:TpvInt32):TpvDouble;
 begin
  result:=fData.GetValue(ColumnX,ColumnY,aLevel);
 end;

begin

 // The values of the stroke
 Ceiling:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagCeiling)<>0;
 Deep:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagDeep)<>0;
 if Ceiling then begin
  Way:=-1;
 end else begin
  Way:=1;
 end;
 RoundBody:=((aStroke.Plate>0.0) or Deep) and (aStroke.Shape=0) and (aStroke.Amount>Double(0.99)) and (Way>0);
 Rim:=Max((aStroke.Radius+aStroke.Inner)*0.5,aStroke.Radius-Double(0.3));
 if aStroke.Shape>0 then begin
  ShapeReach:=aStroke.Radius*ShapeCornerFactor;
 end else begin
  ShapeReach:=aStroke.Radius;
 end;
 Outer:=ShapeReach;
 if RoundBody then begin
  Outer:=Outer+0.25;
 end;
 Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 if aStroke.Shape>0 then begin
  Frame:=ShapeFrame(Center,Center.Normalize,aStroke.ShapeRotation);
 end;
 Used:=nil;
 Changes:=nil;
 SetLength(Used,fData.CountLevels);
 SetLength(Changes,fData.CountLevels);

 Columns:=CollectColumns(Center,Outer+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);

  // The distance of the column from the capsule, and from the side of the drawn out body
  Distance:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  Side:=Distance-Rim;
  if (Distance>=Outer) or (Closest.Dot(Direction)<=0.0) then begin
   continue;
  end;

  // The weight across, less where masked
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  if aStroke.Shape>0 then begin
   Weight:=ShapeWeight(aStroke,Frame,Direction*Closest.Length)*aStroke.Amount*(1.0-MaskCoverage);
   // The plan cannot know the shape and the mask as the GPU has them, so it keeps every column
   if (Weight<Double(1e-3)) and not fPlanning then begin
    continue;
   end;
  end else begin
   Weight:=FalloffWeight(aStroke,Distance)*aStroke.Amount*(1.0-MaskCoverage);
  end;

  // The target radius on this column: the radius, or where the column meets the plane
  Target:=aStroke.Value;
  if aStroke.Normal.SquaredLength>0.5 then begin
   Cosine:=aStroke.Normal.Dot(Direction);
   if Cosine<0.5 then begin
    continue;
   end;
   Target:=Target/Cosine;
  end;

  // The height of the air over the target: up to where the stroke began plus the cap of the brush, and off the earth
  // over a room
  Top:=Max((aStroke.Start-Target)*Way,0.0)+sqrt(Max(sqr(aStroke.Radius)-sqr(Distance),0.0));
  if aStroke.Opposite>0.0 then begin
   Top:=Min(Top,((aStroke.Opposite-Target)*Way)-Double(0.1));
  end;

  // How far under the target to look for something to fill
  if aStroke.Plate>0.0 then begin
   Depth:=aStroke.Plate;
  end else if Deep then begin
   Depth:=1e3;
  end else begin
   Depth:=Double(1.2)+Max(abs(aStroke.Start-Target),(Target-Closest.Length)*Way*2.0);
  end;

  // The last level under the target
  if Way>0 then begin
   TargetLevel:=Floor((Target-fData.BottomRadius)/fData.LevelHeight);
  end else begin
   TargetLevel:=Ceil((Target-fData.BottomRadius)/fData.LevelHeight);
  end;
  if not (Inside(TargetLevel) and Inside(TargetLevel+Way)) then begin
   continue;
  end;

  // Whether the target lies in earth, and else whether there is earth under it to fill up from
  Earth:=ValueOf(TargetLevel)<0.0;
  Fill:=false;
  FloorLevel:=TargetLevel;
  if not Earth then begin
   while Inside(FloorLevel) and (ValueOf(FloorLevel)>=0.0) and
         ((abs(TargetLevel-FloorLevel)*fData.LevelHeight)<=Depth) do begin
    dec(FloorLevel,Way);
   end;
   Fill:=Inside(FloorLevel) and (ValueOf(FloorLevel)<0.0);
  end;

  // The own plate or fill of this stroke, or a thinner piece of earth with air under it, which a plate thickens
  ColumnKey:=(TpvInt64(ColumnY)*fData.ColumnResolution)+ColumnX;
  KeepIndex:=fFlattenTable.Find(ColumnKey);
  if KeepIndex>=0 then begin
   Keep:=@fFlattenColumns[KeepIndex];
  end else begin
   Keep:=nil;
  end;
  Again:=Earth and (aStroke.StrokeID<>0) and assigned(Keep) and (Keep^.StrokeID=aStroke.StrokeID);
  if Earth and (aStroke.Plate>0.0) and (Way>0) and not Again then begin
   Level:=TargetLevel;
   while Inside(Level) and (ValueOf(Level)<0.0) and (((TargetLevel-Level)*fData.LevelHeight)<=aStroke.Plate) do begin
    dec(Level);
   end;
   Again:=Inside(Level) and (ValueOf(Level)>=0.0) and
          (((TargetLevel-Level)*fData.LevelHeight)<(aStroke.Plate-(fData.LevelHeight*0.5)));
  end;
  Plate:=(aStroke.Plate>0.0) and (Again or not (Earth or Fill));

  // A deep fill of the own column goes on from the earth it started from, not from whatever lies further down
  if Again and Deep and not Plate then begin
   if assigned(Keep) and (Keep^.StrokeID=aStroke.StrokeID) and (Keep^.FloorLevel>=0) then begin
    FloorLevel:=Keep^.FloorLevel;
    Fill:=true;
   end else begin
    FloorLevel:=TargetLevel;
   end;
  end;
  if Plate then begin
   FloorLevel:=Max(TargetLevel-(Ceil(aStroke.Plate/fData.LevelHeight)+2),2);
  end;

  // The levels from the floor upwards (downwards for a ceiling)
  Any:=false;
  FirstChanged:=fData.CountLevels;
  LastChanged:=-1;
  FirstVisited:=FloorLevel;
  LastVisited:=FloorLevel;
  Level:=FloorLevel;
  while Inside(Level) do begin
   FirstVisited:=Min(FirstVisited,Level);
   LastVisited:=Max(LastVisited,Level);
   p:=(fData.LevelRadius(Level)-Target)*Way;
   if p>Max(Top+Double(0.3),fData.LevelHeight) then begin
    break;
   end;
   u:=ValueOf(Level);
   Wanted:=u;
   Changed:=false;
   if RoundBody and (Fill or Plate) and ((not Earth) or Again) and ((p<=0.0) or (Level=(TargetLevel+1))) and
      not ((Side<Double(-0.1)) and ((Level=TargetLevel) or (Level=(TargetLevel+1)))) then begin
    // The drawn out body with true distances to its side, at full strength
    Wanted:=Max(p,Side);
    if Plate then begin
     Wanted:=Max(Wanted,-(p+aStroke.Plate));
    end;
    Wanted:=Min(u,Wanted);
    Old:=Min(Max(u,-1.0),1.0);
    Wanted:=Min(Max(Wanted,-1.0),1.0);
    if abs(Wanted-Old)>Double(0.003) then begin
     Used[Level]:=true;
     Changes[Level]:=Wanted;
     Any:=true;
     FirstChanged:=Min(FirstChanged,Level);
     LastChanged:=Max(LastChanged,Level);
    end;
   end else if ((Level=TargetLevel) or (Level=(TargetLevel+Way))) and (Earth or Fill or Plate) then begin
    // The surface exactly at the target in the two levels around it
    Wanted:=p;
    Changed:=true;
   end else if p<=0.0 then begin
    if Fill then begin
     Wanted:=Min(u,p);
     Changed:=Wanted<>u;
    end else if Plate then begin
     Wanted:=Min(u,Max(p,-(p+aStroke.Plate)));
     Changed:=Wanted<>u;
    end;
   end else if Top>0.0 then begin
    Wanted:=Max(u,Min(p,Top-p));
    Changed:=Wanted<>u;
   end;
   if Changed then begin
    Old:=Min(Max(u,-1.0),1.0);
    Wanted:=Min(Max(Wanted,-1.0),1.0);
    Wanted:=Old+((Wanted-Old)*Weight);
    Used[Level]:=true;
    Changes[Level]:=Wanted;
    FirstChanged:=Min(FirstChanged,Level);
    LastChanged:=Max(LastChanged,Level);
    if abs(Wanted-Old)>Double(0.003) then begin
     Any:=true;
    end;
   end;
   inc(Level,Way);
  end;

  // Planned only: the pages of every level visited, with a page of margin on both sides, as float on the GPU may
  // decide a level near a sign differently
  if fPlanning then begin
   PlanColumn(ColumnX,ColumnY);
   PlanLevels(ColumnX,ColumnY,FirstVisited-TpvScene3DPlanetVolumeData.PageSize,
              LastVisited+TpvScene3DPlanetVolumeData.PageSize,false);
  end;

  // Written where anything changed noticeably: the composed value through Delta (the column keeps its stroke id
  // when planned as well, as the GPU keeps it in its table)
  if Any then begin
   if (aStroke.StrokeID<>0) and (Plate or Fill) then begin
    if KeepIndex<0 then begin
     KeepIndex:=fCountFlattenColumns;
     if length(fFlattenColumns)<=fCountFlattenColumns then begin
      SetLength(fFlattenColumns,(fCountFlattenColumns*2)+16);
     end;
     inc(fCountFlattenColumns);
     fFlattenTable.Add(ColumnKey,KeepIndex);
     Keep:=@fFlattenColumns[KeepIndex];
     Keep^.StrokeID:=0;
     Keep^.FloorLevel:=-1;
    end;
    if Keep^.StrokeID<>aStroke.StrokeID then begin
     Keep^.StrokeID:=aStroke.StrokeID;
     if Fill and not Plate then begin
      Keep^.FloorLevel:=FloorLevel;
     end else begin
      Keep^.FloorLevel:=-1;
     end;
    end;
   end;
   if not fPlanning then begin
    for Level:=FirstChanged to LastChanged do begin
     if Used[Level] then begin
      fData.GetSample(ColumnX,ColumnY,Level,Before);
      After:=Before;
      After.Delta:=0;
      After.Delta:=TpvScene3DPlanetVolumeData.EncodeSample(Changes[Level]-
                                                           fData.ComposeValue(fData.LevelRadius(Level),
                                                                              fData.GetComposeHeight(ColumnX,ColumnY,Level),
                                                                              After));
      WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
     end;
    end;
   end;
  end;
  for Level:=Max(FirstChanged,0) to Min(LastChanged,fData.CountLevels-1) do begin
   Used[Level]:=false;
  end;

 end;
 FinishChanged;
end;

// Smooth: towards the blurred picture the press took of each column the first time the brush touched it; each step
// goes part of the way there and never past it. The blur is Gaussian over up to three columns and levels, across only
// for thin plates. All changes are worked out first and added to Delta afterwards.
procedure TpvScene3DPlanetVolumeStrokes.ApplySmooth(const aStroke:TpvScene3DPlanetVolumeStroke);
const Limit=Double(0.6);
      Margin=4;
      NoTarget=Double(1e30);
      MaximumThin=5;
type TChange=record
      ColumnX:TpvInt32;
      ColumnY:TpvInt32;
      Level:TpvInt32;
      Amount:TpvDouble;
     end;
     PChange=^TChange;
     TChanges=array of TChange;
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,Direction,Closest,Position:TpvVector3D;
    Spacing,SigmaColumns,SigmaLevels,Lateral,Radius,Value,Weight,Sum,Total,w,MaskDistance,MaskCoverage,Delta:TpvDouble;
    Reach,ReachLevels,ColumnX,ColumnY,Level,FirstLevel,LastLevel,OffsetX,OffsetY,OffsetLevel,At,SnapIndex,CenterX,CenterY:TpvInt32;
    Changes:TChanges;
    CountChanges,ChangeIndex:TpvSizeInt;
    Thin:Boolean;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
    Snap:PSmoothColumn;
    Change:PChange;

 // The clamped composed value of a column at a level now
 function Current(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
 begin
  result:=Min(Max(fData.GetValue(aColumnX,aColumnY,aLevel),-Limit),Limit);
 end;

 // The index of the snapshot of a column, -1 where the press has none of it
 function SnapOf(const aColumnX,aColumnY:TpvInt32):TpvInt32;
 var WrappedX,WrappedY:TpvInt32;
 begin
  TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,fData.ColumnResolution,WrappedX,WrappedY);
  result:=fSmoothTable.Find((TpvInt64(WrappedY)*fData.ColumnResolution)+WrappedX);
 end;

 // The value of a column at a level as the press saw it first, or now where it has no picture of it
 function BeforeOf(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
 var Index:TpvInt32;
 begin
  Index:=SnapOf(aColumnX,aColumnY);
  if Index>=0 then begin
   result:=fSmoothColumns[Index].Before[aLevel];
  end else begin
   result:=Current(aColumnX,aColumnY,aLevel);
  end;
 end;

 // Whether the earth at or next to a level is a plate thinner than five levels with earth under it
 function IsThin(const aLevel:TpvInt32):Boolean;
 var First,Last:TpvInt32;
 begin
  result:=false;
  if Current(ColumnX,ColumnY,aLevel)<0.0 then begin
   First:=aLevel;
  end else if (aLevel>0) and (Current(ColumnX,ColumnY,aLevel-1)<0.0) then begin
   First:=aLevel-1;
  end else if (aLevel<(fData.CountLevels-1)) and (Current(ColumnX,ColumnY,aLevel+1)<0.0) then begin
   First:=aLevel+1;
  end else begin
   exit;
  end;
  Last:=First;
  while (First>0) and (Current(ColumnX,ColumnY,First-1)<0.0) and ((Last-First)<MaximumThin) do begin
   dec(First);
  end;
  while (Last<(fData.CountLevels-1)) and (Current(ColumnX,ColumnY,Last+1)<0.0) and ((Last-First)<MaximumThin) do begin
   inc(Last);
  end;
  result:=((Last-First)<MaximumThin) and (First>1);
 end;

begin

 // A new press forgets the pictures of the last one
 if ((aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagRestart)<>0) and not fPlanning then begin
  fSmoothTable.Clear;
  fSmoothColumns:=nil;
  fCountSmoothColumns:=0;
 end;

 // The blur, in columns and levels, from the spacing of the columns at the center
 Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 fData.NearestColumn(Center,CenterX,CenterY);
 Spacing:=Max((fData.ColumnDirection(CenterX+1,CenterY)-fData.ColumnDirection(CenterX,CenterY)).Length*Center.Length,
              Double(0.01));
 Reach:=Min(Max(System.Round((aStroke.Radius*0.5)/Spacing),1),3);
 ReachLevels:=Min(Max(System.Round((aStroke.Radius*0.5)/fData.LevelHeight),1),3);
 SigmaColumns:=Max((aStroke.Radius*0.25)/Spacing,0.5);
 SigmaLevels:=Max((aStroke.Radius*0.25)/fData.LevelHeight,0.5);
 fPlan.SmoothBlur:=TpvVector4D.Create(Reach,ReachLevels,SigmaColumns,SigmaLevels);

 Changes:=nil;
 CountChanges:=0;
 Columns:=CollectColumns(Center,aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  if (Lateral>=aStroke.Radius) or (Closest.Dot(Direction)<=0.0) then begin
   continue;
  end;
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  if (MaskCoverage>=1.0) and not fPlanning then begin
   continue;
  end;
  Radius:=sqrt(sqr(aStroke.Radius)-sqr(Lateral));
  FirstLevel:=Max(Margin,Floor(((Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-(1+Margin),Ceil(((Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+Radius)-fData.BottomRadius)/fData.LevelHeight));
  if FirstLevel>LastLevel then begin
   continue;
  end;

  // Planned only: the pages of the levels of the ball
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;

  // The picture of the column, taken the first time this press touches it
  SnapIndex:=SnapOf(ColumnX,ColumnY);
  if SnapIndex<0 then begin
   SnapIndex:=fCountSmoothColumns;
   if length(fSmoothColumns)<=fCountSmoothColumns then begin
    SetLength(fSmoothColumns,(fCountSmoothColumns*2)+16);
   end;
   inc(fCountSmoothColumns);
   Snap:=@fSmoothColumns[SnapIndex];
   Snap^.Before:=nil;
   Snap^.Target:=nil;
   SetLength(Snap^.Before,fData.CountLevels);
   SetLength(Snap^.Target,fData.CountLevels);
   for Level:=0 to fData.CountLevels-1 do begin
    Snap^.Before[Level]:=Current(ColumnX,ColumnY,Level);
    Snap^.Target[Level]:=NoTarget;
   end;
   fSmoothTable.Add((TpvInt64(ColumnY)*fData.ColumnResolution)+ColumnX,SnapIndex);
  end else begin
   Snap:=@fSmoothColumns[SnapIndex];
  end;

  for Level:=FirstLevel to LastLevel do begin
   Value:=Current(ColumnX,ColumnY,Level);
   if abs(Value)>=Limit then begin
    continue;
   end;
   Position:=Direction*fData.LevelRadius(Level);
   Weight:=1.0-((Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).SquaredLength/
                sqr(aStroke.Radius));
   if Weight<=0.0 then begin
    continue;
   end;

   // The target of the level, once per press
   if Snap^.Target[Level]>=NoTarget then begin
    Thin:=IsThin(Level);
    Sum:=0.0;
    Total:=0.0;
    for OffsetLevel:=-ReachLevels to ReachLevels do begin
     if Thin and (OffsetLevel<>0) then begin
      continue;
     end;
     At:=Min(Max(Level+OffsetLevel,0),fData.CountLevels-1);
     for OffsetY:=-Reach to Reach do begin
      for OffsetX:=-Reach to Reach do begin
       w:=exp(-(((sqr(OffsetX)+sqr(OffsetY))/(2.0*sqr(SigmaColumns)))+(sqr(OffsetLevel)/(2.0*sqr(SigmaLevels)))));
       Sum:=Sum+(BeforeOf(ColumnX+OffsetX,ColumnY+OffsetY,At)*w);
       Total:=Total+w;
      end;
     end;
    end;
    Snap^.Target[Level]:=Sum/Total;
   end;

   Delta:=(Snap^.Target[Level]-Value)*Min(Min(Weight*2.0,1.0)*aStroke.Amount*(1.0-MaskCoverage),1.0);
   if Delta<>0.0 then begin
    if length(Changes)<=CountChanges then begin
     SetLength(Changes,(CountChanges*2)+16);
    end;
    Change:=@Changes[CountChanges];
    Change^.ColumnX:=ColumnX;
    Change^.ColumnY:=ColumnY;
    Change^.Level:=Level;
    Change^.Amount:=Delta;
    inc(CountChanges);
   end;
  end;
 end;

 // The changes added to Delta; a column the height map alone decides only for a change worth it
 for ChangeIndex:=0 to CountChanges-1 do begin
  Change:=@Changes[ChangeIndex];
  ColumnX:=Change^.ColumnX;
  ColumnY:=Change^.ColumnY;
  Level:=Change^.Level;
  if (abs(Change^.Amount)<=TpvDouble(1e-4)) and ColumnUntouched(ColumnX,ColumnY,Level,Level) then begin
   continue;
  end;
  fData.GetSample(ColumnX,ColumnY,Level,Before);
  After:=Before;
  After.Delta:=TpvScene3DPlanetVolumeData.EncodeSample(TpvScene3DPlanetVolumeData.DecodeSample(Before.Delta)+
                                                       Change^.Amount);
  WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
 end;
 FinishChanged;
end;

// Push: the surface within the brush moves along its own normal by Amount, outwards for a build stroke and inwards
// for a dig. First the values within 0.6 m of the surface are made true distances, in two local steps (the gradient of
// the field, then the value divided by its length), as the values of a column are distances only along the column;
// then the weighted amount is added. Everything is worked out from the field before the stroke and written afterwards.
procedure TpvScene3DPlanetVolumeStrokes.ApplyPush(const aStroke:TpvScene3DPlanetVolumeStroke);
const Limit=Double(0.6);
type TChange=record
      ColumnX:TpvInt32;
      ColumnY:TpvInt32;
      Level:TpvInt32;
      Value:TpvDouble;
     end;
     PChange=^TChange;
     TChanges=array of TChange;
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,Direction,Closest,Position,Gradient:TpvVector3D;
    Frame:TFrame;
    ShapeReach,Lateral,Radius,Value,Distance,Weight,MaskDistance,MaskCoverage,GradientLength,CapsuleDistance:TpvDouble;
    ColumnX,ColumnY,Level,FirstLevel,LastLevel:TpvInt32;
    Build:Boolean;
    Changes:TChanges;
    CountChanges,ChangeIndex:TpvSizeInt;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
    Change:PChange;
begin
 Build:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0;
 Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 if aStroke.Shape>0 then begin
  Frame:=ShapeFrame(Center,aStroke.Normal,aStroke.ShapeRotation);
  ShapeReach:=aStroke.Radius*ShapeCornerFactor;
 end else begin
  ShapeReach:=aStroke.Radius;
 end;

 Changes:=nil;
 CountChanges:=0;
 Columns:=CollectColumns(Center,ShapeReach+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  if (Closest.Dot(Direction)<=0.0) or (Lateral>=ShapeReach) then begin
   continue;
  end;
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  Radius:=sqrt(sqr(ShapeReach)-sqr(Lateral));
  FirstLevel:=Max(1,Floor(((Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-2,Ceil(((Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+Radius)-fData.BottomRadius)/fData.LevelHeight));
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;
  for Level:=FirstLevel to LastLevel do begin
   Position:=Direction*fData.LevelRadius(Level);
   CapsuleDistance:=(Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).Length;
   if CapsuleDistance>=ShapeReach then begin
    continue;
   end;

   // The weight
   if aStroke.Shape>0 then begin
    Weight:=ShapeWeight(aStroke,Frame,Position);
   end else begin
    Weight:=FalloffWeight(aStroke,CapsuleDistance);
   end;
   Weight:=Weight*(1.0-MaskCoverage);
   if (Weight*aStroke.Amount)<=Double(1e-5) then begin
    continue;
   end;

   // The true distance near the surface: the value over the length of its gradient
   Value:=fData.GetValue(ColumnX,ColumnY,Level);
   if abs(Value)>=Limit then begin
    continue;
   end;
   Gradient:=fData.GetGradient(ColumnX,ColumnY,Level);
   GradientLength:=Gradient.Length;
   if GradientLength<Double(1e-6) then begin
    continue;
   end;
   Distance:=Min(Max(Value/GradientLength,-(Limit*Double(0.999))),Limit*Double(0.999));
   if abs(Distance)>=Limit then begin
    continue;
   end;

   // Towards the true distance, then moved
   Value:=Value+((Distance-Value)*Min(Weight*4.0,1.0));
   if Build then begin
    Value:=Value-(Weight*aStroke.Amount);
   end else begin
    Value:=Value+(Weight*aStroke.Amount);
   end;
   if length(Changes)<=CountChanges then begin
    SetLength(Changes,(CountChanges*2)+16);
   end;
   Change:=@Changes[CountChanges];
   Change^.ColumnX:=ColumnX;
   Change^.ColumnY:=ColumnY;
   Change^.Level:=Level;
   Change^.Value:=Value;
   inc(CountChanges);
  end;
 end;

 // Written through Delta
 for ChangeIndex:=0 to CountChanges-1 do begin
  Change:=@Changes[ChangeIndex];
  ColumnX:=Change^.ColumnX;
  ColumnY:=Change^.ColumnY;
  Level:=Change^.Level;
  fData.GetSample(ColumnX,ColumnY,Level,Before);
  After:=Before;
  After.Delta:=0;
  After.Delta:=TpvScene3DPlanetVolumeData.EncodeSample(Change^.Value-
                                                       fData.ComposeValue(fData.LevelRadius(Level),
                                                                          fData.GetComposeHeight(ColumnX,ColumnY,Level),
                                                                          After));
  WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
 end;
 FinishChanged;
end;

// Whether strokes of a kind may carry a journal: the kinds that write each sample from itself and the stroke (Dig,
// Fill, Bore, Form) and Flatten, the same on the CPU and on the GPU (TpvScene3DPlanet.EnqueueVolumeStroke). Melt,
// Wall, Smooth and Push read their neighbors or a picture taken before, and refuse one.
class function TpvScene3DPlanetVolumeStrokes.KindTakesJournal(const aKind:TpvScene3DPlanetVolumeStrokeKind):Boolean;
begin
 result:=aKind in [TpvScene3DPlanetVolumeStrokeKind.Dig,
                   TpvScene3DPlanetVolumeStrokeKind.Fill,
                   TpvScene3DPlanetVolumeStrokeKind.Bore,
                   TpvScene3DPlanetVolumeStrokeKind.Form,
                   TpvScene3DPlanetVolumeStrokeKind.Flatten];
end;

// Raises for a stroke with a journal of a kind that takes none (see KindTakesJournal), before anything is changed
class procedure TpvScene3DPlanetVolumeStrokes.CheckJournal(const aStroke:TpvScene3DPlanetVolumeStroke);
begin
 if (aStroke.JournalID<>0) and not KindTakesJournal(aStroke.Kind) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume stroke of a kind that takes no journal, with a journal');
 end;
end;

// Applies a stroke to the volume, whole or not at all: a stroke with a journal of a kind that takes none raises (see
// CheckJournal), and one that would have to make more pages than the pool can still hand out (the pages of its plan,
// see MissingPages, which hold every page it writes) changes nothing and gives false. The stroke runs as a transaction
// of the volume together with the state of the gestures (the columns of the flattenings, the pictures of the
// smoothing) and the lists of pages written: where anything raises halfway (a callback while a page is made, a sample
// that cannot be written), all of it is put back as it was before the exception goes on.
function TpvScene3DPlanetVolumeStrokes.Apply(const aStroke:TpvScene3DPlanetVolumeStroke):Boolean;
var Missing,SavedWrittenKeys:TpvSizeInt;
    Gesture:TGestureState;
begin
 CheckJournal(aStroke);
 Missing:=MissingPages(aStroke);
 if (Missing<0) or (Missing>fData.FreePageSlots) then begin
  result:=false;
  exit;
 end;
 SaveGestureState(Gesture,aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Smooth);
 SavedWrittenKeys:=fCountWrittenKeys;
 fData.BeginTransaction;
 try
  ApplyStroke(aStroke);
  fData.CommitTransaction;
  FreeGestureState(Gesture);
 except
  fData.RollbackTransaction;
  RestoreGestureState(Gesture);
  fCountWrittenKeys:=SavedWrittenKeys;
  fCountChangedKeys:=0;
  fChangedTable.Clear;
  raise;
 end;
 result:=true;
end;

// The state of the gestures as it is now, a copy of its own (with the pictures of the smoothing only where asked for,
// as only a smoothing changes them), for RestoreGestureState
procedure TpvScene3DPlanetVolumeStrokes.SaveGestureState(out aState:TGestureState;const aWithSmooth:Boolean);
var Index:TpvSizeInt;
begin
 aState.FlattenTable:=TColumnTable.Create;
 aState.FlattenTable.Assign(fFlattenTable);
 aState.FlattenColumns:=Copy(fFlattenColumns,0,length(fFlattenColumns));
 aState.CountFlattenColumns:=fCountFlattenColumns;
 aState.WithSmooth:=aWithSmooth;
 aState.SmoothTable:=nil;
 aState.SmoothColumns:=nil;
 aState.CountSmoothColumns:=0;
 if aWithSmooth then begin
  aState.SmoothTable:=TColumnTable.Create;
  aState.SmoothTable.Assign(fSmoothTable);
  SetLength(aState.SmoothColumns,fCountSmoothColumns);
  for Index:=0 to fCountSmoothColumns-1 do begin
   aState.SmoothColumns[Index].Before:=Copy(fSmoothColumns[Index].Before,0,length(fSmoothColumns[Index].Before));
   aState.SmoothColumns[Index].Target:=Copy(fSmoothColumns[Index].Target,0,length(fSmoothColumns[Index].Target));
  end;
  aState.CountSmoothColumns:=fCountSmoothColumns;
 end;
end;

// Puts the state of the gestures back as SaveGestureState took it, and frees what it took
procedure TpvScene3DPlanetVolumeStrokes.RestoreGestureState(var aState:TGestureState);
begin
 if assigned(aState.FlattenTable) then begin
  fFlattenTable.Assign(aState.FlattenTable);
  fFlattenColumns:=aState.FlattenColumns;
  fCountFlattenColumns:=aState.CountFlattenColumns;
 end;
 if aState.WithSmooth and assigned(aState.SmoothTable) then begin
  fSmoothTable.Assign(aState.SmoothTable);
  fSmoothColumns:=aState.SmoothColumns;
  fCountSmoothColumns:=aState.CountSmoothColumns;
 end;
 FreeGestureState(aState);
end;

// Frees what SaveGestureState took, without putting it back
procedure TpvScene3DPlanetVolumeStrokes.FreeGestureState(var aState:TGestureState);
begin
 FreeAndNil(aState.FlattenTable);
 FreeAndNil(aState.SmoothTable);
 aState.FlattenColumns:=nil;
 aState.SmoothColumns:=nil;
end;

// The walk of a stroke, writing where not planned
procedure TpvScene3DPlanetVolumeStrokes.ApplyStroke(const aStroke:TpvScene3DPlanetVolumeStroke);
begin
 fCountChangedKeys:=0;
 fChangedTable.Clear;
 case aStroke.Kind of
  TpvScene3DPlanetVolumeStrokeKind.Dig,
  TpvScene3DPlanetVolumeStrokeKind.Fill,
  TpvScene3DPlanetVolumeStrokeKind.Bore,
  TpvScene3DPlanetVolumeStrokeKind.Form:begin
   ApplyCarveFill(aStroke);
  end;
  TpvScene3DPlanetVolumeStrokeKind.Melt:begin
   ApplyMelt(aStroke);
  end;
  TpvScene3DPlanetVolumeStrokeKind.Wall:begin
   ApplyWall(aStroke);
  end;
  TpvScene3DPlanetVolumeStrokeKind.Flatten:begin
   ApplyFlatten(aStroke);
  end;
  TpvScene3DPlanetVolumeStrokeKind.Smooth:begin
   ApplySmooth(aStroke);
  end;
  TpvScene3DPlanetVolumeStrokeKind.Push:begin
   ApplyPush(aStroke);
  end;
 end;
end;

{ TpvScene3DPlanetVolumeOperationQueue }

// An empty queue for aCountFrames in-flight frames
constructor TpvScene3DPlanetVolumeOperationQueue.Create(const aCountFrames:TpvSizeInt);
begin
 inherited Create;
 fLock:=TPasMPCriticalSection.Create;
 fCountFrames:=Max(aCountFrames,1);
 fOperations:=nil;
 fCountOperations:=0;
 fResults:=nil;
 fCountResults:=0;
 fNextSerial:=1;
 fHandedOver:=nil;
 fCountHandedOver:=0;
 fCountOutstanding:=0;
 fCountTakenOut:=0;
end;

// Makes room in the results for the outstanding operations and aMore further ones (the lock is held), so that telling
// them cannot fail for want of memory once they were carried out
procedure TpvScene3DPlanetVolumeOperationQueue.ReserveResults(const aMore:TpvSizeInt);
begin
 if length(fResults)<(fCountResults+fCountOutstanding+aMore) then begin
  SetLength(fResults,((fCountResults+fCountOutstanding+aMore)*2)+16);
 end;
end;

// Frees the queue
destructor TpvScene3DPlanetVolumeOperationQueue.Destroy;
begin
 fOperations:=nil;
 fResults:=nil;
 FreeAndNil(fLock);
 inherited Destroy;
end;

// What becomes of an operation whose pages could not be had: refused for good where it needs a page outside of the
// grid (aMissingPages<0) or more pages at once than the pool may ever hold (aNeededPages, every distinct page it needs,
// not only the missing ones), otherwise it waits
class function TpvScene3DPlanetVolumeOperationQueue.PagesState(const aMissingPages,aNeededPages,aMaximumPages:TpvSizeInt):TpvScene3DPlanetVolumeOperationState;
begin
 if (aMissingPages<0) or (aNeededPages>aMaximumPages) then begin
  result:=TpvScene3DPlanetVolumeOperationState.Rejected;
 end else begin
  result:=TpvScene3DPlanetVolumeOperationState.Deferred;
 end;
end;

// Notes what became of an operation; the lock is held
procedure TpvScene3DPlanetVolumeOperationQueue.AddResult(const aOperation:TpvScene3DPlanetVolumeOperation;
                                                        const aState:TpvScene3DPlanetVolumeOperationState;
                                                        const aMissingPages:TpvSizeInt);
var Item:PpvScene3DPlanetVolumeOperationResult;
begin
 // Never into the places kept for the results batches still owe (where room was made before, this allocates nothing)
//if length(fResults)<=fCountResults then begin
//SetLength(fResults,(fCountResults*2)+16);
//end;
 ReserveResults(1);
 Item:=@fResults[fCountResults];
 inc(fCountResults);
 Item^.Serial:=aOperation.Serial;
 Item^.Kind:=aOperation.Kind;
 Item^.JournalID:=aOperation.JournalID;
 Item^.State:=aState;
 Item^.MissingPages:=aMissingPages;
end;

// Queues an operation for an in-flight frame; the number it is queued under, by which its result is told
function TpvScene3DPlanetVolumeOperationQueue.Enqueue(const aFrame:TpvSizeInt;const aOperation:TpvScene3DPlanetVolumeOperation):TpvUInt64;
var Operation:PpvScene3DPlanetVolumeOperation;
begin
 if (aFrame<0) or (aFrame>=fCountFrames) then begin
  raise EpvScene3DPlanetVolume.Create('Planet volume operation queued for no in-flight frame');
 end;
 fLock.Acquire;
 try
  // With room kept for the operations Process may put back at the front
//if length(fOperations)<=fCountOperations then begin
// SetLength(fOperations,(fCountOperations*2)+16);
//end;
  if length(fOperations)<=(fCountOperations+fCountTakenOut) then begin
   SetLength(fOperations,((fCountOperations+fCountTakenOut)*2)+16);
  end;
  Operation:=@fOperations[fCountOperations];
  Operation^:=aOperation;
  Operation^.Serial:=fNextSerial;
  Operation^.Frame:=aFrame;
  Operation^.Released:=false;
  Operation^.DeferredReported:=false;
  inc(fCountOperations);
  result:=fNextSerial;
  inc(fNextSerial);
 finally
  fLock.Release;
 end;
end;

// Whether Process would find anything for the frame: an operation released already or one queued for it
function TpvScene3DPlanetVolumeOperationQueue.HasWork(const aFrame:TpvSizeInt):Boolean;
var Index:TpvSizeInt;
begin
 result:=false;
 fLock.Acquire;
 try
  for Index:=0 to fCountOperations-1 do begin
   if fOperations[Index].Released or (fOperations[Index].Frame=aFrame) then begin
    result:=true;
    break;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// Tells what became of an operation an executor handed to a batch (Pending), once the batch is done
procedure TpvScene3DPlanetVolumeOperationQueue.Complete(const aSerial:TpvUInt64;const aKind:TpvScene3DPlanetVolumeOperationKind;
                                                        const aJournalID:TpvUInt64;const aState:TpvScene3DPlanetVolumeOperationState);
var Operation:TpvScene3DPlanetVolumeOperation;
begin
 FillChar(Operation,SizeOf(TpvScene3DPlanetVolumeOperation),#0);
 Operation.Serial:=aSerial;
 Operation.Kind:=aKind;
 Operation.JournalID:=aJournalID;
 fLock.Acquire;
 try
  // Into the place kept for it when it was handed over
  if fCountOutstanding>0 then begin
   dec(fCountOutstanding);
  end;
  AddResult(Operation,aState,0);
 finally
  fLock.Release;
 end;
end;

// Notes that a batch took the operation of aSerial over, while the executor carries it out: from here on only the
// batch tells its result (through Complete, also where it gives the batch up), also where the executor raises
// afterwards; the note lasts as long as the executor runs for it (see Process)
procedure TpvScene3DPlanetVolumeOperationQueue.HandOver(const aSerial:TpvUInt64);
begin
 fLock.Acquire;
 try
  // The room first (the note, and the place of its result for its batch), so that nothing is noted where it fails
  if length(fHandedOver)<=fCountHandedOver then begin
   SetLength(fHandedOver,(fCountHandedOver*2)+16);
  end;
  ReserveResults(1);
  fHandedOver[fCountHandedOver]:=aSerial;
  inc(fCountHandedOver);
  inc(fCountOutstanding);
 finally
  fLock.Release;
 end;
end;

// Whether the operation of aSerial was handed over to a batch and not yet told; forgets it (the lock is held)
function TpvScene3DPlanetVolumeOperationQueue.TakeHandedOver(const aSerial:TpvUInt64):Boolean;
var Index:TpvSizeInt;
begin
 result:=false;
 for Index:=0 to fCountHandedOver-1 do begin
  if fHandedOver[Index]=aSerial then begin
   dec(fCountHandedOver);
   fHandedOver[Index]:=fHandedOver[fCountHandedOver];
   result:=true;
   exit;
  end;
 end;
end;

// Releases the operations queued for the frame (none outside of the in-flight frames) and carries out the longest run of
// released operations from the front, in order, through aExecutor; where one has to wait (Deferred), it and every one
// after it stay at the front for the next call, the first told once. The number carried out (done, refused, failed or
// handed to a batch).
function TpvScene3DPlanetVolumeOperationQueue.Process(const aFrame:TpvSizeInt;const aExecutor:TpvScene3DPlanetVolumeOperationExecutor):TpvSizeInt;
var Operations:TpvScene3DPlanetVolumeOperations;
    Count,Index,Other,MissingPages:TpvSizeInt;
    State:TpvScene3DPlanetVolumeOperationState;
begin
 result:=0;

 // Released, then the released run from the front taken over, so that the queue can fill again meanwhile
 fLock.Acquire;
 try
  for Index:=0 to fCountOperations-1 do begin
   if fOperations[Index].Frame=aFrame then begin
    fOperations[Index].Released:=true;
   end;
  end;
  Count:=0;
  while (Count<fCountOperations) and fOperations[Count].Released do begin
   inc(Count);
  end;
  Operations:=Copy(fOperations,0,Count);
  for Index:=Count to fCountOperations-1 do begin
   fOperations[Index-Count]:=fOperations[Index];
  end;
  dec(fCountOperations,Count);
  // Their places kept, so that putting them back below needs no memory
  fCountTakenOut:=Count;
 finally
  fLock.Release;
 end;

 Index:=0;
 MissingPages:=0;
 State:=TpvScene3DPlanetVolumeOperationState.Done;
 try
  while Index<Count do begin
   MissingPages:=0;
   // The place of its result first, so that telling it cannot fail once it was carried out
   fLock.Acquire;
   try
    ReserveResults(1);
   finally
    fLock.Release;
   end;
   try
    State:=aExecutor(Operations[Index],MissingPages);
   except
    // Told as failed, not carried out again; the rest goes back to the front (see below); where it was handed over
    // to a batch, the batch tells it (it gave the batch up), not this
    State:=TpvScene3DPlanetVolumeOperationState.Failed;
    fLock.Acquire;
    try
//   AddResult(Operations[Index],TpvScene3DPlanetVolumeOperationState.Failed,MissingPages);
     if not TakeHandedOver(Operations[Index].Serial) then begin
      AddResult(Operations[Index],TpvScene3DPlanetVolumeOperationState.Failed,MissingPages);
     end;
    finally
     fLock.Release;
    end;
    inc(Index);
    MissingPages:=0;
    raise;
   end;
   // Its note of being handed over done with (the batch tells it)
   fLock.Acquire;
   try
    TakeHandedOver(Operations[Index].Serial);
   finally
    fLock.Release;
   end;
   if State=TpvScene3DPlanetVolumeOperationState.Deferred then begin
    break;
   end;
   // A Pending one is told later by whoever runs its batch (Complete)
   if State<>TpvScene3DPlanetVolumeOperationState.Pending then begin
    fLock.Acquire;
    try
     AddResult(Operations[Index],State,MissingPages);
    finally
     fLock.Release;
    end;
   end;
   inc(Index);
   inc(result);
  end;
 finally
  // The rest back at the front, the first of it told once as waiting (not where the executor raised); before
  // everything queued meanwhile
  if Index<Count then begin
   fLock.Acquire;
   try
    if (State=TpvScene3DPlanetVolumeOperationState.Deferred) and not Operations[Index].DeferredReported then begin
     Operations[Index].DeferredReported:=true;
     AddResult(Operations[Index],TpvScene3DPlanetVolumeOperationState.Deferred,MissingPages);
    end;
    if length(fOperations)<(fCountOperations+(Count-Index)) then begin
     SetLength(fOperations,((fCountOperations+(Count-Index))*2)+16);
    end;
    for Other:=fCountOperations-1 downto 0 do begin
     fOperations[Other+(Count-Index)]:=fOperations[Other];
    end;
    for Other:=Index to Count-1 do begin
     fOperations[Other-Index]:=Operations[Other];
    end;
    inc(fCountOperations,Count-Index);
   finally
    fLock.Release;
   end;
  end;
  // The places of those taken out given up
  fLock.Acquire;
  try
   fCountTakenOut:=0;
  finally
   fLock.Release;
  end;
 end;
end;

// The number of operations held up by a waiting one at the front (it included, those released behind it): zero where
// nothing waits
function TpvScene3DPlanetVolumeOperationQueue.CountDeferred:TpvSizeInt;
var Index:TpvSizeInt;
begin
 result:=0;
 fLock.Acquire;
 try
  if (fCountOperations>0) and fOperations[0].DeferredReported then begin
   for Index:=0 to fCountOperations-1 do begin
    if fOperations[Index].Released then begin
     inc(result);
    end;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

// Refuses the waiting operation at the front for good, without changing anything; the ones behind it stay queued and
// run at the next call. The number refused (zero or one).
function TpvScene3DPlanetVolumeOperationQueue.RejectHead:TpvSizeInt;
var Index:TpvSizeInt;
begin
 result:=0;
 fLock.Acquire;
 try
  if (fCountOperations>0) and fOperations[0].DeferredReported then begin
   ReserveResults(1);
   AddResult(fOperations[0],TpvScene3DPlanetVolumeOperationState.Rejected,0);
   for Index:=1 to fCountOperations-1 do begin
    fOperations[Index-1]:=fOperations[Index];
   end;
   dec(fCountOperations);
   result:=1;
  end;
 finally
  fLock.Release;
 end;
end;

// Refuses every queued operation for good, released or not, in order, without changing anything (as when the world
// they were meant for is replaced); those queued afterwards are kept. The number refused.
function TpvScene3DPlanetVolumeOperationQueue.RejectAll:TpvSizeInt;
var Index:TpvSizeInt;
begin
 fLock.Acquire;
 try
  // The places of all of their results first, so that either every one is told and removed or none
  ReserveResults(fCountOperations);
  for Index:=0 to fCountOperations-1 do begin
   AddResult(fOperations[Index],TpvScene3DPlanetVolumeOperationState.Rejected,0);
  end;
  result:=fCountOperations;
  fCountOperations:=0;
 finally
  fLock.Release;
 end;
end;

// Hands out what became of the operations since the last call, in the order it happened
function TpvScene3DPlanetVolumeOperationQueue.TakeResults(out aResults:TpvScene3DPlanetVolumeOperationResults):TpvSizeInt;
begin
 fLock.Acquire;
 try
  result:=fCountResults;
  aResults:=Copy(fResults,0,fCountResults);
  fCountResults:=0;
 finally
  fLock.Release;
 end;
end;

// Forgets every queued operation and every result, without telling anything (for the end of the queue)
procedure TpvScene3DPlanetVolumeOperationQueue.Clear;
begin
 fLock.Acquire;
 try
  fCountOperations:=0;
  fCountResults:=0;
 finally
  fLock.Release;
 end;
end;

end.
