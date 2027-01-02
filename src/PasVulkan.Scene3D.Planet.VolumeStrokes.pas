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
// one place. A stroke of a capsule may have a way of further places between the two (see
// TpvScene3DPlanetVolumeStroke.Way): it then works along all of its pieces at once, each sample once by the piece that
// reaches it most, so that the way of one tick of a gesture works as much as one capsule, however many pieces it has
// (a melt by the largest weight of the pieces that reach down to the level of the sample, a flatten looking for
// something to fill as deep as its deepest piece in reach).
// The kinds:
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
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.VolumeHistory,
     PasVulkan.Scene3D.Planet.VolumeArithmetic;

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
       // ... and the way of the stroke is a stamp at each of its places rather than capsules between them
       const FlagBuild=TpvUInt32(1) shl 0;
             FlagCeiling=TpvUInt32(1) shl 1;
             FlagDeep=TpvUInt32(1) shl 2;
             FlagRestart=TpvUInt32(1) shl 3;
             FlagStamps=TpvUInt32(1) shl 4;
             // The most places of the way between the previous and the current position
             MaximumWay=8;
      public
       Kind:TpvScene3DPlanetVolumeStrokeKind;
       Flags:TpvUInt32;
       // The capsule: from the previous to the current position (the foot of a form)
       Position:TpvVector3D;
       PreviousPosition:TpvVector3D;
       // The way of a stroke of a capsule (dig, fill, melt, wall, flatten, smooth, push) between the previous and the
       // current position: the places PreviousPosition, Way[0], ..., Way[CountWay-1], Position, with a capsule from each
       // to the next (or with FlagStamps a stamp of length zero at each). The stroke works each sample once, by the
       // piece of the way that reaches it most (the nearest, for a brush shape the largest weight, for a melt the largest
       // weight of those that reach down to its level), so a way laid in one stroke works no sample twice where its
       // pieces overlap. Without a way (CountWay zero) the one capsule.
       CountWay:TpvInt32;
       Way:array[0..MaximumWay-1] of TpvVector3D;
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

     // Q30 components for directions or micrometers for positions.
     TVCVector=packed record
      x,y,z:TpvInt32;
     end;

     TVCFormLayout=packed record
      Count,Body,Ring,Turn:TpvInt32;
     end;

     // Four words per row, followed by the weights for the squared lateral and absolute level offsets.
     TVCBrush=packed record
      Position:TVCVector;
      Radius:TpvInt32;
      Previous:TVCVector;
      Inner:TpvInt32;
      Normal:TVCVector;
      Value:TpvInt32;
      Center:TVCVector;
      Amount:TpvInt32;
      AxisX:TVCVector;
      Start:TpvInt32;
      AxisY:TVCVector;
      Opposite:TpvInt32;
      AxisZ:TVCVector;
      Plate:TpvInt32;
      FormSize:TVCVector;
      ShapeReach:TpvInt32;
      ShapeX:TVCVector;
      ShapeSoft:TpvInt32;
      ShapeY:TVCVector;
      ReachXY:TpvInt32;
      ShapeZ:TVCVector;
      ReachZ:TpvInt32;
      Weights:array[0..75] of TpvInt32;
      FormLayout:TVCFormLayout;
     end;

     { TpvScene3DPlanetVolumeStrokes }

     // Applies strokes to the volume on the CPU, see the unit comment
     TpvScene3DPlanetVolumeStrokes=class
      public
       // The texels of a brush shape along each axis, and its smoothing levels
       const ShapeSize=256;
             ShapeLevels=4;
             MaximumShapeCount=256;

       // StableShapeFrame: below this length the tangent of ShapeFrame counts as vanished (it is sqrt(3) times the
       // sine of the angle between the up axis and the diagonal); below this 1 + cos the normal counts as pointing
       // straight against the up axis. Both lie well above the rounding of single precision, but a value right at
       // either of them can still be decided one way in double and the other in single precision, and the two frames
       // on both sides differ by up to a half turn about the normal: a shader that makes the frame itself has to take
       // the frame (or the side of each threshold) the CPU took, not decide again.
       const StableFrameTangent=1e-3;
             StableFrameAntiparallel=1e-4;

       // How far an earth form reaches into the ground, and the heights of the cube and the pyramid, relative to the
       // size
       const FormFoot=0.5;
             FormCubeHeight=2.0;
             FormPyramidHeight=1.25;
             FormTowerTop=0.75;
             FormStairsFoot=0.5;
             FormMaximumPieces=48;
             FormTowerSlices=6;
             // Straight stairs have no ring or column and are not subject to the limit on those forms.
             FormMaximumStraightSteps=60;

       type TFormLayout=record
             Count:TpvInt32;
             StepsPerTurn:TpvInt32;
             Body,Ring,Width,Column,Run,Rise,Slab,Segment:TpvDouble;
            end;
            TFormPiece=record
             Foot,Half:TpvVector3D;
             Yaw:TpvDouble;
             Cylinder:Boolean;
            end;
            TFormPieces=array[0..FormMaximumStraightSteps-1] of TFormPiece;

       // How far in meters the ground of the GPU may lie from that of the CPU, which knows it only approximately:
       // a carve or fill stroke works on an untouched column of the height map where it changes the field within it
       //const CreationTolerance=Double(0.3);

       // Padding only for the floating point window around the candidate columns and levels. The band itself
       // is tested at the sample in the arithmetic of the stroke.
       const PlanningMargin=Double(0.001);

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

            // Values in micrometers from the same press.
            //TLevelValues=array of TpvFloat;
            TLevelValues=array of TpvInt32;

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
             GroupIndex:TpvUInt32;
             GroupLeader:Boolean;
            end;
            PPlanPage=^TPlanPage;
            TPlanPages=array of TPlanPage;

            // For a carve or fill, one block per group of pages with the same x and y. The first page in the
            // list tests all its columns before any writes. Each word packs first and last level, zero if absent.
            TLevelRanges=array[0..TpvScene3DPlanetVolumeData.PageColumns-1] of TpvUInt32;
            TRangeGroups=array of TLevelRanges;

            // What the GPU needs to run a stroke: the pages it may write (made where missing), the columns of the
            // kinds that work column by column or the input blocks of a wall, its grid cells, the blur, the frame
            // and the reach of the brush shape, and the hull. Complete where every page of it is stored; otherwise
            // MissingPages could not be had, nothing was made and the stroke is not to run (see Plan).
            TStrokePlan=record
             VC:TVCBrush;
             Complete:Boolean;
             MissingPages:TpvSizeInt;
             Pages:TPlanPages;
             CountPages:TpvSizeInt;
             Ranges:TRangeGroups;
             CountRanges:TpvSizeInt;
             Columns:TColumns;
             CountColumns:TpvSizeInt;
             WallCells:TpvInt32;
             SmoothBlur:TpvVector4D;
             Frame:TFrame;
             ShapeReach:TpvDouble;
             HullCenter:TpvVector3D;
             HullReach:TpvDouble;
             Layout:TFormLayout;
             // Even number of steps of the feet in the read band, zero for the other kinds
             PushIterations:TpvInt32;
             // The pages a push stroke reads around those it writes (see ApplyPush), none of them made
             PushHalo:TPageKeys;
             CountPushHalo:TpvSizeInt;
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
              function HashSlot(const aKey:TpvInt64):TpvInt32; inline;
             public
              constructor Create; reintroduce;
              destructor Destroy; override;
              function Find(const aKey:TpvInt64):TpvInt32;
              procedure Add(const aKey:TpvInt64;const aIndex:TpvInt32);
              procedure Clear;
              procedure Assign(const aOther:TColumnTable);
              function KeysByIndex:TColumnKeys;
             public
              property Count:TpvInt32 read fCount;
            end;

            // The state of the gestures as SaveGestureState took it: the columns of the flattenings, and the pictures
            // of the smoothing where taken
            TGestureState=record
             Player:TpvUInt64;
             FlattenTable:TColumnTable;
             FlattenColumns:TFlattenColumns;
             CountFlattenColumns:TpvSizeInt;
             WithSmooth:Boolean;
             SmoothTable:TColumnTable;
             SmoothColumns:TSmoothColumns;
             CountSmoothColumns:TpvSizeInt;
            end;
            // A complete save has the selected player first, then the other players with live gestures.
            TGestureStates=array of TGestureState;

      private
       fData:TpvScene3DPlanetVolumeData;
       fOnShape:TpvScene3DPlanetVolumeShapeEvent;
       fOnMask:TpvScene3DPlanetVolumeMaskEvent;
       // The ground heights the decision whether an untouched column is worked on at all is made with (see
       // PlanningColumnHeight); unassigned the heights of the volume itself
       //fOnPlanningColumnHeight:TpvScene3DPlanetVolumeData.TColumnHeightEvent;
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
       // The current tables belong to this player. Switching players transfers ownership without
       // copying the page pictures of the smoothing being put aside.
       fGesturePlayer:TpvUInt64;
       fOtherGestures:TGestureStates;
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
       // The pages of the push stroke running now by their keys (see ApplyPush)
       fPushPageTable:TColumnTable;
       // The directions of the columns worked out last, by the low bits of their coordinates (see VCDirection): the
       // column number plus one, none where zero
       fDirectionCacheKeys:array of TpvUInt32;
       fDirectionCacheValues:array of TVCVector;
       // What the flattenings kept of their columns before a walk that may not end in a stroke (see SaveGesture)
       fSavedFlattenTable:TColumnTable;
       fSavedFlattenColumns:TFlattenColumns;
       fSavedCountFlattenColumns:TpvSizeInt;
       fGestureSaved:Boolean;
       // The pages written since the last TakeWrittenKeys, with doubles
       fWrittenKeys:TPageKeys;
       fCountWrittenKeys:TpvSizeInt;
       fVC:TVCBrush;
       procedure GetCurrentGesture(out aState:TGestureState);
       procedure ExchangeGesture(var aState:TGestureState);
       procedure CopyGesture(const aSource:TGestureState;out aState:TGestureState;const aWithSmooth:Boolean);
       procedure PrepareVC(const aStroke:TpvScene3DPlanetVolumeStroke);
       function VCLevel(const aLevel:TpvInt32):TpvInt32;
       function VCDirection(const aX,aY:TpvInt32):TVCVector;
       function VCPosition(const aX,aY,aLevel:TpvInt32):TVCVector;
       function VCValue(const aX,aY,aLevel:TpvInt32):TpvInt32;
       function VCHeight(const aX,aY,aLevel:TpvInt32):TpvInt32;
       function VCColumnHeight(const aX,aY:TpvInt32):TpvInt32;
       function VCWayPlace(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32):TVCVector;
       function VCWayPieces(const aStroke:TpvScene3DPlanetVolumeStroke):TpvInt32;
       procedure VCWayPiece(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32;out aFrom,aTo:TVCVector);
       function VCWayDistance(const aStroke:TpvScene3DPlanetVolumeStroke;const aPosition:TVCVector):TpvInt32;
       function VCShapeWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aPosition:TVCVector):TpvInt32;
       function VCFalloffWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aDistance:TpvInt32):TpvInt32;
       procedure VCMask(const aStroke:TpvScene3DPlanetVolumeStroke;const aX,aY:TpvInt32;out aDistance,aCoverage:TpvInt32);
       function VCPushDistance(const aX,aY,aLevel,aValue,aLimit:TpvInt32;out aDistance:TpvInt32):Boolean;
       //procedure PlanLevels(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32;const aOnlyExisting:Boolean;const aRange:Boolean=false);
       procedure PlanLevels(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32;const aOnlyExisting:Boolean;const aFieldRange:TpvUInt32=0);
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
       class function FormDistanceWithLayout(const aForm:TpvScene3DPlanetVolumeForm;const aPlace,aSize:TpvVector3D;const aLayout:TFormLayout):TpvDouble; static;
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
       // A stroke in the units every machine works on (see TpvScene3DPlanetVolumeCanonicalStroke) and back; a stroke
       // goes through both before it is carried out, so that every machine carries out the same bits
       class function StrokeToCanonical(const aStroke:TpvScene3DPlanetVolumeStroke):TpvScene3DPlanetVolumeCanonicalStroke; static;
       class function ValidCanonical(const aStroke:TpvScene3DPlanetVolumeCanonicalStroke;
                                     const aData:TpvScene3DPlanetVolumeData=nil;const aShapeCount:TpvSizeInt=MaximumShapeCount):Boolean; static;
       class function CanonicalToStroke(const aCanonical:TpvScene3DPlanetVolumeCanonicalStroke):TpvScene3DPlanetVolumeStroke; static;
       class function CanonicalStroke(const aStroke:TpvScene3DPlanetVolumeStroke):TpvScene3DPlanetVolumeStroke; static;
       class procedure CheckJournal(const aStroke:TpvScene3DPlanetVolumeStroke); static;
       class function Smoothstep(const aValue:TpvDouble):TpvDouble; static; inline;
       class function ClosestOnSegment(const aPoint,aFrom,aTo:TpvVector3D):TpvVector3D; static;
       class function RaySegmentDistance(const aDirection,aFrom,aTo:TpvVector3D;out aClosest:TpvVector3D):TpvDouble; static;
       // How far around each place of its way a flatten stroke changes the field at most: the reach of its brush (a
       // shape to the corners of its square), and for the drawn out round body (a plate or deep, at full strength,
       // upwards) a quarter of a meter beyond it
       class function FlattenReach(const aStroke:TpvScene3DPlanetVolumeStroke):TpvDouble; static;
       // The way of a stroke (see TpvScene3DPlanetVolumeStroke.Way): its places in order, its pieces (a capsule from a
       // place to the next, or a stamp at each place with FlagStamps), the distance of the way from the line through the
       // planet center along aDirection with the point of the nearest piece nearest to it (the first of equally near
       // ones), the point of the way nearest to aPoint, the center of the box of its places with the farthest distance
       // of a place from it, and the least and the most of its places along aDirection
       class function WayCount(const aStroke:TpvScene3DPlanetVolumeStroke):TpvInt32; static;
       class function WayPlace(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32):TpvVector3D; static;
       class function WayPieces(const aStroke:TpvScene3DPlanetVolumeStroke):TpvInt32; static;
       class procedure WayPiece(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32;out aFrom,aTo:TpvVector3D); static;
       class function WayRayDistance(const aStroke:TpvScene3DPlanetVolumeStroke;const aDirection:TpvVector3D;out aClosest:TpvVector3D):TpvDouble; static;
       class function WayClosest(const aStroke:TpvScene3DPlanetVolumeStroke;const aPoint:TpvVector3D):TpvVector3D; static;
       // A length in meters (of a canonical stroke, so whole micrometers) in micrometers
       class function Micrometers(const aMeters:TpvDouble):TpvInt64; static;
       // The value of the capsules of the way of a stroke at a sample in micrometers by the integer arithmetic: its
       // radius less the distance of the sample from the nearest piece of the way (the first of equal ones), positive
       // inside; the twin of volumeWayValueMicrometers of planet_volume_stroke_pages.comp
       function WayValueMicrometers(const aStroke:TpvScene3DPlanetVolumeStroke;const aColumnX,aColumnY,aLevel:TpvInt32):TpvInt64;
       class procedure WayBounds(const aStroke:TpvScene3DPlanetVolumeStroke;out aCenter:TpvVector3D;out aHalfLength:TpvDouble); static;
       class procedure WayAlong(const aStroke:TpvScene3DPlanetVolumeStroke;const aDirection:TpvVector3D;out aLow,aHigh:TpvDouble); static;
       class function ShapeFrame(const aCenter,aNormal:TpvVector3D;const aRotation:TpvDouble):TFrame; static;
       // The frame of ShapeFrame, with the same axes wherever ShapeFrame is well defined (to rounding), orthonormal and
       // finite everywhere: where the tangent of ShapeFrame vanishes (the up axis along +-(1,1,1)/sqrt(3)) the tangent
       // is taken from the fixed axis (1,-1,0)/sqrt(2), which is perpendicular to that diagonal; where the normal turns
       // against the up axis further than ShapeFrame follows exactly, the exact shortest turn is taken, and where it
       // points straight against it (within StableFrameAntiparallel) the half turn about the rotated x axis. Every
       // frame field on a sphere has such places; this one keeps them few, small and the same for the stamp and the
       // cursor that shows it.
       class function StableShapeFrame(const aCenter,aNormal:TpvVector3D;const aRotation:TpvDouble):TFrame; static;
       class function BoreBandRadius(const aStroke:TpvScene3DPlanetVolumeStroke;const aBand:TpvDouble):TpvDouble; static;
       class procedure FormBounds(const aStroke:TpvScene3DPlanetVolumeStroke;out aCenter:TpvVector3D;out aRadius:TpvDouble); static;
       class function FormLayout(const aForm:TpvScene3DPlanetVolumeForm;const aSize:TpvVector3D;const aSteps:TpvInt32):TFormLayout; static;
       class function FormPieces(const aForm:TpvScene3DPlanetVolumeForm;const aSize:TpvVector3D;const aSteps:TpvInt32;out aPieces:TFormPieces):TpvInt32; static;
       class function FormDistance(const aForm:TpvScene3DPlanetVolumeForm;const aPlace,aSize:TpvVector3D;const aSteps:TpvInt32):TpvDouble; static;
       function ShapeWeightAt(const aStroke:TpvScene3DPlanetVolumeStroke;const aFrame:TFrame;const aOffset:TpvVector3D):TpvDouble;
       function ShapeWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aFrame:TFrame;const aPosition:TpvVector3D):TpvDouble;
       function FalloffWeight(const aStroke:TpvScene3DPlanetVolumeStroke;const aDistance:TpvDouble):TpvDouble;
       function SampleAt(const aPosition:TpvVector3D):TpvDouble;
       function Apply(const aStroke:TpvScene3DPlanetVolumeStroke):Boolean;
       procedure Plan(const aStroke:TpvScene3DPlanetVolumeStroke;out aPlan:TStrokePlan);
       function MissingPages(const aStroke:TpvScene3DPlanetVolumeStroke):TpvSizeInt;
       procedure SelectGesturePlayer(const aPlayer:TpvUInt64);
       procedure EndGesture;
       procedure EndAllGestures;
       function GetFlattenColumn(const aX,aY:TpvInt32):TFlattenColumn;
       procedure SetFlattenColumn(const aX,aY:TpvInt32;const aColumn:TFlattenColumn);
       procedure SaveGestureState(out aState:TGestureState;const aWithSmooth:Boolean);
       procedure RestoreGestureState(var aState:TGestureState);
       procedure FreeGestureState(var aState:TGestureState);
       procedure SaveAllGestures(out aStates:TGestureStates);
       procedure RestoreAllGestures(var aStates:TGestureStates);
       procedure FreeAllGestures(var aStates:TGestureStates);
       function TakeWrittenKeys(out aKeys:TPageKeys):TpvSizeInt;
       procedure ForgetFlattenColumns;
      public
       property Data:TpvScene3DPlanetVolumeData read fData;
       property GesturePlayer:TpvUInt64 read fGesturePlayer;
       property OnShape:TpvScene3DPlanetVolumeShapeEvent read fOnShape write fOnShape;
       property OnMask:TpvScene3DPlanetVolumeMaskEvent read fOnMask write fOnMask;
       // For a copy of the volume that is to work on the very columns another one plans (whose GPU side writes only
       // the pages planned): the heights that other one decides with, while its own heights still compose the values
       //property OnPlanningColumnHeight:TpvScene3DPlanetVolumeData.TColumnHeightEvent read fOnPlanningColumnHeight write fOnPlanningColumnHeight;
       property CountShapes:TpvInt32 read fCountShapes write fCountShapes;
     end;

     // What a queued operation on the volume does
     TpvScene3DPlanetVolumeOperationKind=
      (
       Stroke=0,
       Undo=1,
       ForgetFlatten=2,
       ForgetJournal=3,
       GestureEnd=4,
       Transaction=5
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
      DeferredMissingPages:TpvSizeInt;
      // The request it belongs to (all zero for one of the world itself), the gesture of its stroke, and for a part of a
      // door action the transaction, the index of the part and the number of parts (one revision for all of them)
      Request:TpvScene3DPlanetVolumeRequestID;
      Gesture:TpvScene3DPlanetVolumeGestureKey;
      Transaction:TpvUInt64;
      PartIndex:TpvInt32;
      CountParts:TpvInt32;
      // The journal of an undo or a permanence is an imported one (see TpvScene3DPlanetVolumeHistory)
      Legacy:Boolean;
      // The parts of a door action (Kind Transaction), carried out in one revision or not at all
      Parts:TpvScene3DPlanetVolumeRequestParts;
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
     TpvScene3DPlanetVolumeOperationFinished=procedure(const aResult:TpvScene3DPlanetVolumeOperationResult) of object;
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
       fOnFinished:TpvScene3DPlanetVolumeOperationFinished;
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
       // The number of the first operation Process carries out now (0 while it carries out none), and the number from
       // which on Process takes nothing (0 for none), see SetHoldFrom
       fProcessingFirstSerial:TpvUInt64;
       fHoldFrom:TpvUInt64;
       // Independent of the hold of a test. A door can move the cut up to its own operation.
       fSaveHoldFrom:TpvUInt64;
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
       // The number of the last operation queued (0 before the first)
       function LastSerial:TpvUInt64;
       // Whether an operation of a number up to aSerial is still queued, being carried out or handed to a batch that
       // did not tell its result yet
       function PendingUpTo(const aSerial:TpvUInt64;const aForSave:Boolean=false):Boolean;
       // Process takes no operation of this number or later (0 for none), as for a frame that is late: for checks of
       // what waits for the operations
       procedure SetHoldFrom(const aSerial:TpvUInt64);
       // The number held from (0 for none), see SetHoldFrom
       function HoldFrom:TpvUInt64;
       function SaveHeld:Boolean;
       function HoldForSave(const aBegin:Boolean):TpvUInt64;
       procedure EndSave;
       // Called under the queue lock before the next operation can run. The handler must not enter the queue.
       property OnFinished:TpvScene3DPlanetVolumeOperationFinished read fOnFinished write fOnFinished;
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
    NewKeys:TColumnKeys;
    NewSlots:TColumnSlots;
    Index:TpvInt32;
begin
 OldKeys:=fKeys;
 OldSlots:=fSlots;
{fKeys:=nil;
 fSlots:=nil;
 SetLength(fKeys,Max(4096,(fMask+1)*2));
 SetLength(fSlots,length(fKeys));}
 // If allocation fails, the old mask and count must still refer to the old arrays.
 SetLength(NewKeys,Max(4096,(fMask+1)*2));
 SetLength(NewSlots,length(NewKeys));
 fKeys:=NewKeys;
 fSlots:=NewSlots;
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

// The first slot of a key: the key multiplied by the 64 bit golden ratio, its upper half. The keys hold the level of
// a column from bit 40 on, which the 32 bit multiplier before (its product taken from bit 8 to bit 39) left out
// entirely, so that all levels of one column probed the same run of slots.
function TpvScene3DPlanetVolumeStrokes.TColumnTable.HashSlot(const aKey:TpvInt64):TpvInt32;
begin
 result:=TpvInt32(TpvUInt32((TpvUInt64(aKey)*TpvUInt64($9e3779b97f4a7c15)) shr 32)) and fMask;
end;

// The record index of a column, -1 where it has none
function TpvScene3DPlanetVolumeStrokes.TColumnTable.Find(const aKey:TpvInt64):TpvInt32;
var Index:TpvInt32;
begin
 result:=-1;
 if fMask<0 then begin
  exit;
 end;
//Index:=TpvInt32(TpvUInt32((TpvUInt64(aKey)*TpvUInt64(2654435761)) shr 8)) and fMask;
 Index:=HashSlot(aKey);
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
//Index:=TpvInt32(TpvUInt32((TpvUInt64(aKey)*TpvUInt64(2654435761)) shr 8)) and fMask;
 Index:=HashSlot(aKey);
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
var NewKeys:TColumnKeys;
    NewSlots:TColumnSlots;
begin
//fKeys:=Copy(aOther.fKeys,0,length(aOther.fKeys));
//fSlots:=Copy(aOther.fSlots,0,length(aOther.fSlots));
 NewKeys:=Copy(aOther.fKeys,0,length(aOther.fKeys));
 NewSlots:=Copy(aOther.fSlots,0,length(aOther.fSlots));
 fKeys:=NewKeys;
 fSlots:=NewSlots;
 fCount:=aOther.fCount;
 fMask:=aOther.fMask;
end;

// Enumerate logical keys in record order, independently of hash slots and table capacity.
function TpvScene3DPlanetVolumeStrokes.TColumnTable.KeysByIndex:TColumnKeys;
var Slot:TpvSizeInt;
begin
 result:=nil;
 SetLength(result,fCount);
 for Slot:=0 to fMask do begin
  if fKeys[Slot]>=0 then begin
   result[fSlots[Slot]]:=fKeys[Slot];
  end;
 end;
end;

{ TpvScene3DPlanetVolumeStrokes }

// The strokes on aData
constructor TpvScene3DPlanetVolumeStrokes.Create(const aData:TpvScene3DPlanetVolumeData);
begin
 inherited Create;
 fData:=aData;
 fOnShape:=nil;
 fOnMask:=nil;
 //fOnPlanningColumnHeight:=nil;
 fCountShapes:=0;
 fChangedKeys:=nil;
 fCountChangedKeys:=0;
 fChangedTable:=TColumnTable.Create;
 fNormalPages:=nil;
 fCountNormalPages:=0;
 fNormalTable:=TColumnTable.Create;
 fGesturePlayer:=0;
 fOtherGestures:=nil;
 fFlattenTable:=TColumnTable.Create;
 fFlattenColumns:=nil;
 fSmoothTable:=TColumnTable.Create;
 fSmoothColumns:=nil;
 fPlanning:=false;
 fPlanPageTable:=TColumnTable.Create;
 fPushPageTable:=TColumnTable.Create;
 fDirectionCacheKeys:=nil;
 fDirectionCacheValues:=nil;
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
 FreeAllGestures(fOtherGestures);
 FreeAndNil(fFlattenTable);
 fFlattenColumns:=nil;
 FreeAndNil(fSmoothTable);
 fSmoothColumns:=nil;
 FreeAndNil(fPlanPageTable);
 FreeAndNil(fPushPageTable);
 fDirectionCacheKeys:=nil;
 fDirectionCacheValues:=nil;
 FreeAndNil(fSavedFlattenTable);
 fSavedFlattenColumns:=nil;
 inherited Destroy;
end;

// Notes the pages of a column between two levels as pages the stroke may write, each once; with aOnlyExisting only
// pages whose entry is not untouched (or that the plan has noted already). Plan makes them all at once afterwards,
// or none. A nonzero field range is the original interval for testing earlier edits. The pages needed for
// writes can span fewer levels when an oriented face of the form cuts off part of the enclosing sphere.
//procedure TpvScene3DPlanetVolumeStrokes.PlanLevels(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32;const aOnlyExisting,aRange:Boolean);
procedure TpvScene3DPlanetVolumeStrokes.PlanLevels(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32;const aOnlyExisting:Boolean;const aFieldRange:TpvUInt32);
var ColumnX,ColumnY,PageX,PageY,PageZ:TpvInt32;
    Key,Entry:TpvUInt32;
//  Page:TpvScene3DPlanetVolumeData.PPage;
    ColumnBit:TpvUInt64;
    PlanIndex,GroupIndex,LocalColumn:TpvInt32;
    GroupKey:TpvInt64;
    GroupLeader:Boolean;
    PlanPage:PPlanPage;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,fData.ColumnResolution,ColumnX,ColumnY);
 PageX:=ColumnX shr TpvScene3DPlanetVolumeData.PageShift;
 PageY:=ColumnY shr TpvScene3DPlanetVolumeData.PageShift;
 LocalColumn:=((ColumnY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+(ColumnX and TpvScene3DPlanetVolumeData.PageMask);
 ColumnBit:=TpvUInt64(1) shl LocalColumn;
 GroupIndex:=0;
 GroupLeader:=false;
 //if aRange then begin
 if aFieldRange<>0 then begin
  // The range groups share the table with the 32-bit page keys, in a disjoint key space.
  GroupKey:=(TpvInt64(1) shl 32) or fData.PageKey(PageX,PageY,0);
  GroupIndex:=fPlanPageTable.Find(GroupKey);
  if GroupIndex<0 then begin
   GroupLeader:=true;
   GroupIndex:=fPlan.CountRanges;
   if length(fPlan.Ranges)<=GroupIndex then begin
    SetLength(fPlan.Ranges,(GroupIndex*2)+16);
   end;
   FillChar(fPlan.Ranges[GroupIndex],SizeOf(TLevelRanges),#0);
   inc(fPlan.CountRanges);
   fPlanPageTable.Add(GroupKey,GroupIndex);
  end;
  //fPlan.Ranges[GroupIndex,LocalColumn]:=TpvUInt32(aFirstLevel) or (TpvUInt32(aLastLevel) shl 16);
  fPlan.Ranges[GroupIndex,LocalColumn]:=aFieldRange;
 end;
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
  PlanPage^.GroupIndex:=GroupIndex;
  PlanPage^.GroupLeader:=GroupLeader;
  GroupLeader:=false;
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

// Notes a column for the kinds that work column by column or one column per input block of a wall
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
// The walk uses geometry alone. Only execution reads the fields, the maps and the state of a press.
// Reserve all missing pages together. An incomplete plan must never execute a partial stroke.
procedure TpvScene3DPlanetVolumeStrokes.Plan(const aStroke:TpvScene3DPlanetVolumeStroke;out aPlan:TStrokePlan);
var Keys:TpvScene3DPlanetVolumeData.TPageKeys;
    Index:TpvSizeInt;
    PlanPage:PPlanPage;
    PageX,PageY,PageZ:TpvInt32;
begin
 if not ValidCanonical(StrokeToCanonical(aStroke),fData) then begin
  aPlan:=Default(TStrokePlan);
  aPlan.MissingPages:=-1;
  exit;
 end;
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
 SetLength(aPlan.Ranges,aPlan.CountRanges);
 SetLength(aPlan.Columns,aPlan.CountColumns);
 fPlan.Pages:=nil;
 fPlan.Ranges:=nil;
 fPlan.Columns:=nil;
 fPlan.PushHalo:=nil;
end;

// The pages a stroke would have to make to run, by the walk of Plan without making any; the flattening table as
// before. -1 where one of them lies outside of the grid.
function TpvScene3DPlanetVolumeStrokes.MissingPages(const aStroke:TpvScene3DPlanetVolumeStroke):TpvSizeInt;
var Keys:TpvScene3DPlanetVolumeData.TPageKeys;
    Index:TpvSizeInt;
begin
 if not ValidCanonical(StrokeToCanonical(aStroke),fData) then begin
  result:=-1;
  exit;
 end;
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
  fPlan.Ranges:=nil;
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
    HalfLength:TpvDouble;
begin
 fGestureSaved:=false;
 if aSaveGesture and (aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Flatten) then begin
  SaveGesture;
 end;
 fPlan.Complete:=false;
 fPlan.MissingPages:=0;
 fPlan.Pages:=nil;
 fPlan.CountPages:=0;
 fPlan.Ranges:=nil;
 fPlan.CountRanges:=0;
 fPlan.Columns:=nil;
 fPlan.CountColumns:=0;
 fPlan.WallCells:=0;
 FillChar(fPlan.Layout,SizeOf(TFormLayout),#0);
 fPlan.SmoothBlur:=TpvVector4D.Create(0.0,0.0,0.0,0.0);
 fPlan.PushIterations:=0;
 fPlan.PushHalo:=nil;
 fPlan.CountPushHalo:=0;
 fPlanPageTable.Clear;

 // The frame and the reach of the brush shape, as the kinds work them out
 //Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 WayBounds(aStroke,Center,HalfLength);
 case aStroke.Kind of
  TpvScene3DPlanetVolumeStrokeKind.Flatten:begin
   //fPlan.Frame:=ShapeFrame(Center,Center.Normalize,aStroke.ShapeRotation);
   fPlan.Frame:=StableShapeFrame(Center,Center,aStroke.ShapeRotation);
  end;
  else begin
   //fPlan.Frame:=ShapeFrame(Center,aStroke.Normal,aStroke.ShapeRotation);
   fPlan.Frame:=StableShapeFrame(Center,aStroke.Normal,aStroke.ShapeRotation);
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
   //fPlan.HullReach:=sqrt(sqr(aStroke.Radius)+sqr(Max(aStroke.Inner,0.0)));
   // carveFillSample adds the band to centerReach.w.
   fPlan.HullReach:=BoreBandRadius(aStroke,fData.Band)-fData.Band;
  end;
  TpvScene3DPlanetVolumeStrokeKind.Form:begin
   FormBounds(aStroke,fPlan.HullCenter,fPlan.HullReach);
   fPlan.Layout:=FormLayout(aStroke.Form,aStroke.FormSize,aStroke.FormSteps);
  end;
  else begin
   fPlan.HullCenter:=Center;
   fPlan.HullReach:=aStroke.Radius+HalfLength;
   //fPlan.HullReach:=aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5);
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

class function TpvScene3DPlanetVolumeStrokes.FlattenReach(const aStroke:TpvScene3DPlanetVolumeStroke):TpvDouble;
begin
 if aStroke.Shape>0 then begin
  result:=aStroke.Radius*ShapeCornerFactor;
 end else begin
  result:=aStroke.Radius;
 end;
 // The round body, as ApplyFlatten and the shader of the columns take it
 if ((aStroke.Plate>0.0) or ((aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagDeep)<>0)) and
    (aStroke.Shape=0) and
    (aStroke.Amount>Double(0.99)) and
    ((aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagCeiling)=0) then begin
  result:=result+0.25;
 end;
end;

class function TpvScene3DPlanetVolumeStrokes.WayCount(const aStroke:TpvScene3DPlanetVolumeStroke):TpvInt32;
begin
 result:=Min(Max(aStroke.CountWay,0),TpvScene3DPlanetVolumeStroke.MaximumWay)+2;
end;

class function TpvScene3DPlanetVolumeStrokes.WayPlace(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32):TpvVector3D;
var Count:TpvInt32;
begin
 Count:=WayCount(aStroke);
 if aIndex<=0 then begin
  result:=aStroke.PreviousPosition;
 end else if aIndex>=(Count-1) then begin
  result:=aStroke.Position;
 end else begin
  result:=aStroke.Way[aIndex-1];
 end;
end;

class function TpvScene3DPlanetVolumeStrokes.WayPieces(const aStroke:TpvScene3DPlanetVolumeStroke):TpvInt32;
begin
 if (aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagStamps)<>0 then begin
  result:=WayCount(aStroke);
 end else begin
  result:=WayCount(aStroke)-1;
 end;
end;

class procedure TpvScene3DPlanetVolumeStrokes.WayPiece(const aStroke:TpvScene3DPlanetVolumeStroke;const aIndex:TpvInt32;out aFrom,aTo:TpvVector3D);
begin
 if (aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagStamps)<>0 then begin
  aFrom:=WayPlace(aStroke,aIndex);
  aTo:=aFrom;
 end else begin
  aFrom:=WayPlace(aStroke,aIndex);
  aTo:=WayPlace(aStroke,aIndex+1);
 end;
end;

class function TpvScene3DPlanetVolumeStrokes.WayRayDistance(const aStroke:TpvScene3DPlanetVolumeStroke;const aDirection:TpvVector3D;out aClosest:TpvVector3D):TpvDouble;
var Index:TpvInt32;
    PieceFrom,PieceTo,Closest:TpvVector3D;
    Distance:TpvDouble;
begin
 WayPiece(aStroke,0,PieceFrom,PieceTo);
 result:=RaySegmentDistance(aDirection,PieceFrom,PieceTo,aClosest);
 for Index:=1 to WayPieces(aStroke)-1 do begin
  WayPiece(aStroke,Index,PieceFrom,PieceTo);
  Distance:=RaySegmentDistance(aDirection,PieceFrom,PieceTo,Closest);
  if Distance<result then begin
   result:=Distance;
   aClosest:=Closest;
  end;
 end;
end;

class function TpvScene3DPlanetVolumeStrokes.WayClosest(const aStroke:TpvScene3DPlanetVolumeStroke;const aPoint:TpvVector3D):TpvVector3D;
var Index:TpvInt32;
    PieceFrom,PieceTo,Closest:TpvVector3D;
    Distance,Nearest:TpvDouble;
begin
 WayPiece(aStroke,0,PieceFrom,PieceTo);
 result:=ClosestOnSegment(aPoint,PieceFrom,PieceTo);
 Nearest:=(aPoint-result).SquaredLength;
 for Index:=1 to WayPieces(aStroke)-1 do begin
  WayPiece(aStroke,Index,PieceFrom,PieceTo);
  Closest:=ClosestOnSegment(aPoint,PieceFrom,PieceTo);
  Distance:=(aPoint-Closest).SquaredLength;
  if Distance<Nearest then begin
   Nearest:=Distance;
   result:=Closest;
  end;
 end;
end;

class function TpvScene3DPlanetVolumeStrokes.Micrometers(const aMeters:TpvDouble):TpvInt64;
begin
 //result:=Round(aMeters*1000000.0);
 result:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aMeters);
end;

function TpvScene3DPlanetVolumeStrokes.WayValueMicrometers(const aStroke:TpvScene3DPlanetVolumeStroke;const aColumnX,aColumnY,aLevel:TpvInt32):TpvInt64;
var Index:TpvInt32;
    PX,PY,PZ,Square,Nearest:TpvInt64;
    PieceFrom,PieceTo:TpvVector3D;
begin
 fData.SamplePositionMicrometers(aColumnX,aColumnY,aLevel,PX,PY,PZ);
 Nearest:=0;
 for Index:=0 to WayPieces(aStroke)-1 do begin
  WayPiece(aStroke,Index,PieceFrom,PieceTo);
  Square:=TpvVolumeArithmetic.SegmentDistanceSquared(PX,PY,PZ,
                                                     Micrometers(PieceFrom.x),Micrometers(PieceFrom.y),Micrometers(PieceFrom.z),
                                                     Micrometers(PieceTo.x),Micrometers(PieceTo.y),Micrometers(PieceTo.z));
  if (Index=0) or (Square<Nearest) then begin
   Nearest:=Square;
  end;
 end;
 result:=Micrometers(aStroke.Radius)-TpvInt64(TpvVolumeArithmetic.ISqrt64(TpvUInt64(Nearest)));
end;

class procedure TpvScene3DPlanetVolumeStrokes.WayBounds(const aStroke:TpvScene3DPlanetVolumeStroke;out aCenter:TpvVector3D;out aHalfLength:TpvDouble);
var Index,Count:TpvInt32;
    Place,Low,High:TpvVector3D;
begin
 Count:=WayCount(aStroke);
 if Count<=2 then begin
  // The one capsule, exactly as ever
  aCenter:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
  aHalfLength:=(aStroke.Position-aStroke.PreviousPosition).Length*0.5;
  exit;
 end;
 Low:=aStroke.PreviousPosition;
 High:=Low;
 for Index:=1 to Count-1 do begin
  Place:=WayPlace(aStroke,Index);
  Low:=TpvVector3D.Create(Min(Low.x,Place.x),Min(Low.y,Place.y),Min(Low.z,Place.z));
  High:=TpvVector3D.Create(Max(High.x,Place.x),Max(High.y,Place.y),Max(High.z,Place.z));
 end;
 aCenter:=(Low+High)*0.5;
 aHalfLength:=0.0;
 for Index:=0 to Count-1 do begin
  aHalfLength:=Max(aHalfLength,(WayPlace(aStroke,Index)-aCenter).Length);
 end;
end;

class procedure TpvScene3DPlanetVolumeStrokes.WayAlong(const aStroke:TpvScene3DPlanetVolumeStroke;const aDirection:TpvVector3D;out aLow,aHigh:TpvDouble);
var Index:TpvInt32;
    Along:TpvDouble;
begin
 aLow:=aStroke.PreviousPosition.Dot(aDirection);
 aHigh:=aLow;
 for Index:=1 to WayCount(aStroke)-1 do begin
  Along:=WayPlace(aStroke,Index).Dot(aDirection);
  aLow:=Min(aLow,Along);
  aHigh:=Max(aHigh,Along);
 end;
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

class function TpvScene3DPlanetVolumeStrokes.StableShapeFrame(const aCenter,aNormal:TpvVector3D;const aRotation:TpvDouble):TFrame;
var Up,Normal,TangentX,TangentY,Half,Fallback:TpvVector3D;
    s,c,Facing,Length_:TpvDouble;
begin
 Length_:=aCenter.Length;
 if Length_>1e-12 then begin
  Up:=aCenter/Length_;
 end else begin
  // No direction at the center of the planet
  Up:=TpvVector3D.Create(0.0,1.0,0.0);
 end;
 Length_:=aNormal.Length;
 if Length_>1e-12 then begin
  Normal:=aNormal/Length_;
 end else begin
  Normal:=Up;
 end;
 // The tangent of ShapeFrame, and where it vanishes the fixed axis perpendicular to the diagonal it vanishes on
 TangentX:=TpvVector3D.Create(Up.y-Up.z,Up.z-Up.x,Up.x-Up.y);
 Length_:=TangentX.Length;
 if Length_>=StableFrameTangent then begin
  TangentX:=TangentX/Length_;
 end else begin
  Fallback:=TpvVector3D.Create(1.0,-1.0,0.0)*sqrt(0.5);
  TangentX:=(Fallback-(Up*Fallback.Dot(Up))).Normalize;
 end;
 TangentY:=Up.Cross(TangentX).Normalize;
 SinCos(aRotation,s,c);
 result.AxisX:=(TangentX*c)-(TangentY*s);
 result.AxisY:=(TangentX*s)+(TangentY*c);
 Facing:=1.0+Up.Dot(Normal);
 if Facing>=StableFrameAntiparallel then begin
  // The shortest turn from the up axis onto the normal, exact (ShapeFrame bounds the divisor at 1e-2, which leaves
  // the axes skewed where the normal turns further than about 172 degrees)
  Half:=(Up+Normal)*(1.0/Facing);
  result.AxisX:=(result.AxisX-(Half*result.AxisX.Dot(Normal))).Normalize;
 end else begin
  // Straight against it: the half turn about the x axis, which keeps x and turns y round
  result.AxisX:=(result.AxisX-(Normal*result.AxisX.Dot(Normal))).Normalize;
 end;
 // Right handed and orthonormal whatever the rounding: y from z and x
 result.AxisZ:=Normal;
 result.AxisY:=Normal.Cross(result.AxisX).Normalize;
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
var Segment,PieceFrom,PieceTo:TpvVector3D;
    Steps,StepIndex,PieceIndex:TpvInt32;
begin
 // Along each piece of the way, the largest of all: the count of steps with a hundredth of a step of slack, so that a
 // length of a whole number of steps gives the same count in single precision on the GPU as here
 result:=0.0;
 for PieceIndex:=0 to WayPieces(aStroke)-1 do begin
  WayPiece(aStroke,PieceIndex,PieceFrom,PieceTo);
  Segment:=PieceTo-PieceFrom;
  Steps:=Max(0,Ceil((Segment.Length/(aStroke.Radius*Double(0.0625)))-Double(0.01)));
  for StepIndex:=0 to Steps do begin
   if Steps>0 then begin
    result:=Max(result,
                ShapeWeightAt(aStroke,aFrame,aPosition-(PieceFrom+(Segment*(TpvDouble(StepIndex)/Steps)))));
   end else begin
    result:=Max(result,ShapeWeightAt(aStroke,aFrame,aPosition-PieceTo));
   end;
  end;
 end;
 {Segment:=aStroke.Position-aStroke.PreviousPosition;
 Steps:=Max(0,Ceil((Segment.Length/(aStroke.Radius*Double(0.0625)))-Double(0.01)));
 result:=0.0;
 for StepIndex:=0 to Steps do begin
  if Steps>0 then begin
   result:=Max(result,
               ShapeWeightAt(aStroke,aFrame,aPosition-(aStroke.PreviousPosition+(Segment*(TpvDouble(StepIndex)/Steps)))));
  end else begin
   result:=Max(result,ShapeWeightAt(aStroke,aFrame,aPosition-aStroke.Position));
  end;
 end;}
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

// The columns whose rays may pass within aOuter of aCenter, each once. Bound the window by the whole angular cap,
// including the folds of the octahedral map.
function TpvScene3DPlanetVolumeStrokes.CollectColumns(const aCenter:TpvVector3D;const aOuter:TpvDouble):TColumns;
type TColumnNumbers=array of TpvInt64;
var CenterX,CenterY,HalfWidth,OffsetX,OffsetY,ColumnX,ColumnY,Count,Index,Unique,Gap,Position:TpvInt32;
    {Spacing,}Radius:TpvDouble;
    Numbers:TColumnNumbers;
    Number:TpvInt64;
    Column:PColumn;
begin
 {
 fData.NearestColumn(aCenter,CenterX,CenterY);
 Radius:=Max(aCenter.Length,fData.BottomRadius);

 // The spacing of the columns around the center at the radius of the center, the narrower of both directions and
 // halved for the distortion of the map over the window
 Spacing:=Min((fData.ColumnDirection(CenterX+1,CenterY)-fData.ColumnDirection(CenterX-1,CenterY)).Length,
              (fData.ColumnDirection(CenterX,CenterY+1)-fData.ColumnDirection(CenterX,CenterY-1)).Length)*0.5*Radius;
 Spacing:=Max(Spacing*0.5,Double(1e-4));
 HalfWidth:=Min(Ceil(aOuter/Spacing)+1,fData.ColumnResolution shr 1);
 }

 // At angular distance t from the nearer pole the signed coordinates are linear in longitude with radius
 // r=sqrt(1-cos(t)). Their radial derivative is at most 1/sqrt(2), their angular one at most 2*r/(pi*sin(t))
 // per radian of arc, so that each signed coordinate varies by less than one per radian. Mapping to [0,1]
 // halves the bound. Allow four extra columns for the rounded center, the corrected last row and the folds.
 Radius:=aCenter.Length;
 if Radius>aOuter then begin
  HalfWidth:=Ceil((ArcSin(aOuter/Radius)*0.5)*fData.ColumnResolution)+4;
 end else begin
  HalfWidth:=fData.ColumnResolution shr 1;
 end;
 if HalfWidth>=(fData.ColumnResolution shr 1) then begin
  // The unwrapped window could be larger than the grid and overlap itself.
  result:=nil;
  SetLength(result,TpvSizeInt(fData.ColumnResolution)*fData.ColumnResolution);
  for Index:=0 to length(result)-1 do begin
   result[Index].ColumnX:=Index mod fData.ColumnResolution;
   result[Index].ColumnY:=Index div fData.ColumnResolution;
  end;
  exit;
 end;
 fData.NearestColumn(aCenter,CenterX,CenterY);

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

// Whether every field in this interval is untouched. Page allocation, compaction, changes to other columns and
// the lifetime of the ground basis across all levels are independent of this decision.
function TpvScene3DPlanetVolumeStrokes.ColumnUntouched(const aColumnX,aColumnY,aFirstLevel,aLastLevel:TpvInt32):Boolean;
var Level:TpvInt32;
    Sample:TpvScene3DPlanetVolumeData.TSample;
    //PageZ:TpvInt32;
begin
 result:=true;
 {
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
 }
 for Level:=aFirstLevel to aLastLevel do begin
  fData.GetSample(aColumnX,aColumnY,Level,Sample);
  if (Sample.Carve<>TpvScene3DPlanetVolumeData.SampleNever) or
     (Sample.Fill<>TpvScene3DPlanetVolumeData.SampleNever) or (Sample.Delta<>0) then begin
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

// A cylindrical bore takes the smaller of the radial and axial clearances. Its band extends beyond both
// faces at once, as far as the corner of the enlarged cylinder. A spherical bore has only one clearance.
class function TpvScene3DPlanetVolumeStrokes.BoreBandRadius(const aStroke:TpvScene3DPlanetVolumeStroke;const aBand:TpvDouble):TpvDouble;
begin
 result:=aStroke.Radius+aBand;
 if aStroke.Inner>0.0 then begin
  result:=sqrt(sqr(result)+sqr(aStroke.Inner+aBand));
 end;
end;

// The ball the earth form of a stroke lies in: around the foot raised by half the height of the form, so that it
// encloses all of it
class procedure TpvScene3DPlanetVolumeStrokes.FormBounds(const aStroke:TpvScene3DPlanetVolumeStroke;out aCenter:TpvVector3D;out aRadius:TpvDouble);
var Height,Lift:TpvDouble;
    Layout:TFormLayout;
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
  if aStroke.Form=TpvScene3DPlanetVolumeForm.Spiral then begin
   // The minimum column radius and the minimum total rise can exceed the requested dimensions.
   Layout:=FormLayout(aStroke.Form,aStroke.FormSize,aStroke.FormSteps);
   Height:=Max(aStroke.FormSize.y,FormFoot+(Layout.Count*Layout.Rise));
   aRadius:=Max(aRadius,sqrt(sqr(Max(Layout.Column,aStroke.FormSize.x))+sqr(Height-Lift)));
  end;
 end else begin
  Lift:=0.0;
  aRadius:=aStroke.FormSize.x;
 end;
 aCenter:=aStroke.Position+(aStroke.AxisY*Lift);
end;

function VCFormLayout(const aForm:TpvScene3DPlanetVolumeForm;const aSize:TVCVector;const aSteps:TpvInt32):TVCFormLayout; forward;

// The same subdivisions for the field and the pieces that show it.
class function TpvScene3DPlanetVolumeStrokes.FormLayout(const aForm:TpvScene3DPlanetVolumeForm;const aSize:TpvVector3D;const aSteps:TpvInt32):TFormLayout;
var Top,Battlement,Height:TpvDouble;
    Size:TVCVector;
    Layout:TVCFormLayout;
begin
 FillChar(result,SizeOf(TFormLayout),#0);
 // A zero count also requests automatic subdivision. Decide whether there is an upper row at
 // all on the same grid as the field, so a rounded height cannot turn that row back on.
 if aForm in [TpvScene3DPlanetVolumeForm.Tower,TpvScene3DPlanetVolumeForm.Wall,TpvScene3DPlanetVolumeForm.Spiral] then begin
  Size.x:=TpvVolumeArithmetic.Saturate32(TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aSize.x));
  Size.y:=TpvVolumeArithmetic.Saturate32(TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aSize.y));
  Size.z:=TpvVolumeArithmetic.Saturate32(TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aSize.z));
  Layout:=VCFormLayout(aForm,Size,aSteps);
 end;
 case aForm of
  TpvScene3DPlanetVolumeForm.Stairs:begin
   result.Count:=Max(aSteps,1);
   result.Run:=(aSize.x*2.0)/result.Count;
   result.Rise:=(aSize.y-FormStairsFoot)/result.Count;
  end;
  TpvScene3DPlanetVolumeForm.Tower:begin
   // The layout: the ring of battlements on top of a narrowing body
   Top:=aSize.x*FormTowerTop;
   result.Ring:=Min(Max(Top*Double(0.35),0.25),Min(1.0,Top*0.5));
   Battlement:=Min(Max(result.Ring*Double(1.2),Double(0.3)),Double(0.7));
   //if (aSize.y<(Battlement+FormFoot+Double(0.3))) or (Top<Double(0.3)) then begin
   if Layout.Count=0 then begin
    result.Body:=aSize.y;
    result.Count:=0;
   end else begin
    result.Body:=aSize.y-Battlement;
    if aSteps>0 then begin
     result.Count:=aSteps;
    end else begin
     result.Width:=Min(Max(result.Ring*Double(1.4),Double(0.35)),Double(1.2));
     result.Count:=Round((pi*2.0*(Top-(result.Ring*0.5)))/(2.0*result.Width));
    end;
    result.Count:=Min(Max(result.Count,3),FormMaximumPieces-FormTowerSlices);
   end;
  end;
  TpvScene3DPlanetVolumeForm.Wall:begin
   // Merlons on alternate pieces along the top, one at either end
   Battlement:=Min(Max(aSize.z*Double(2.4),Double(0.3)),Double(0.7));
   //if aSize.y<(Battlement+FormFoot+Double(0.3)) then begin
   if Layout.Count=0 then begin
    result.Body:=aSize.y;
    result.Width:=0.0;
    result.Count:=0;
   end else begin
    result.Body:=aSize.y-Battlement;
    if aSteps>0 then begin
     result.Count:=aSteps;
    end else begin
     result.Count:=Round((((2.0*aSize.x)/Min(Max(aSize.z*2.0,0.5),Double(1.2)))+1.0)*0.5);
    end;
    //result.Count:=Min(Max(result.Count,1),Min(FormMaximumPieces-1,Max(1,Floor((((2.0*aSize.x)/Double(0.3))+1.0)*0.5))));
    // Test the unrounded half length against the exact threshold for each row. Comparing to
    // the converted threshold also keeps the count stable when replaying a canonical stroke.
    result.Count:=Min(Max(result.Count,1),FormMaximumPieces-1);
    while (result.Count>1) and (aSize.x<TpvScene3DPlanetVolumeHistory.MicrometersToMeters(((2*result.Count)-1)*150000)) do begin
     dec(result.Count);
    end;
    result.Width:=(2.0*aSize.x)/((2*result.Count)-1);
   end;
  end;
  TpvScene3DPlanetVolumeForm.Spiral:begin
   // The layout: steps winding around a central column, at least eight per turn
   Height:=Max(aSize.y-FormFoot,Double(0.3));
   result.Column:=Min(Max(aSize.x*Double(0.18),0.25),Double(0.6));
   if aSteps>0 then begin
    result.Count:=aSteps;
   end else begin
    result.Count:=Round(Height/Double(0.3));
   end;
   result.Count:=Min(Max(result.Count,3),FormMaximumPieces-1);
   result.Rise:=Height/result.Count;
   //Middle:=(result.Column+aSize.x)*0.5;
   //result.Segment:=(pi*2.0)/Max(8,Round((pi*2.0*Middle)/Double(0.55)));
   //result.StepsPerTurn:=Max(8,Round((pi*2.0*Middle)/Double(0.55)));
   result.StepsPerTurn:=Layout.Turn;
   result.Segment:=(pi*2.0)/result.StepsPerTurn;
   result.Slab:=Min(Max(result.Rise*1.5,Double(0.4)),Double(0.6));
  end;
 end;
end;

function FormTowerRadius(const aRadius,aBody,aY:TpvDouble):TpvDouble; inline;
begin
 result:=aRadius*(1.0-((1.0-TpvScene3DPlanetVolumeStrokes.FormTowerTop)*Min(Max(aY/Max(aBody,Double(0.1)),0.0),1.0)));
end;

// The boxes and cylinders in the local frame of the form. A piece starts at its foot and extends
// by Half.x and Half.z on either side and Half.y upwards. Yaw turns x towards z.
class function TpvScene3DPlanetVolumeStrokes.FormPieces(const aForm:TpvScene3DPlanetVolumeForm;const aSize:TpvVector3D;const aSteps:TpvInt32;out aPieces:TFormPieces):TpvInt32;
var Layout:TFormLayout;
    Index:TpvInt32;
    Angle,Radius,Arc,Slice,Top,Bottom:TpvDouble;

 procedure Piece(const aX,aY,aZ,aHalfX,aHeight,aHalfZ,aYaw:TpvDouble;const aCylinder:Boolean);
 begin
  aPieces[result].Foot:=TpvVector3D.Create(aX,aY,aZ);
  aPieces[result].Half:=TpvVector3D.Create(aHalfX,aHeight,aHalfZ);
  aPieces[result].Yaw:=aYaw;
  aPieces[result].Cylinder:=aCylinder;
  inc(result);
 end;

begin
 result:=0;
 Layout:=FormLayout(aForm,aSize,aSteps);
 case aForm of
  TpvScene3DPlanetVolumeForm.Stairs:begin
   // The whole solid under each tread, including the foot.
   for Index:=0 to Min(Layout.Count,FormMaximumStraightSteps)-1 do begin
    Piece((-aSize.x)+((Index+0.5)*Layout.Run),0.0,0.0,Layout.Run*0.5,FormStairsFoot+((Index+1)*Layout.Rise),aSize.z,0.0,false);
   end;
  end;
  TpvScene3DPlanetVolumeForm.Tower:begin
   Slice:=Layout.Body/FormTowerSlices;
   for Index:=0 to FormTowerSlices-1 do begin
    Radius:=FormTowerRadius(aSize.x,Layout.Body,(Index+0.5)*Slice);
    Piece(0.0,Index*Slice,0.0,Radius,Slice,Radius,0.0,true);
   end;
   if Layout.Count>0 then begin
    Radius:=FormTowerRadius(aSize.x,Layout.Body,Layout.Body)-(Layout.Ring*0.5);
    Arc:=Min(Layout.Ring,(pi*Radius)/Layout.Count)*0.5;
    for Index:=0 to Layout.Count-1 do begin
     Angle:=(Index+0.25)*((2.0*pi)/Layout.Count);
     Piece(cos(Angle)*Radius,Layout.Body-Double(0.05),sin(Angle)*Radius,Arc,(aSize.y-Layout.Body)+Double(0.05),Arc,0.0,true);
    end;
   end;
  end;
  TpvScene3DPlanetVolumeForm.Wall:begin
   Piece(0.0,0.0,0.0,aSize.x,Layout.Body,aSize.z,0.0,false);
   for Index:=0 to Layout.Count-1 do begin
    Piece((-aSize.x)+(Layout.Width*((2*Index)+0.5)),Layout.Body-Double(0.05),0.0,
          Layout.Width*0.5,(aSize.y-Layout.Body)+Double(0.05),aSize.z,0.0,false);
   end;
  end;
  TpvScene3DPlanetVolumeForm.Spiral:begin
   // A square for the column and one box turned along each wedge.
   Piece(0.0,0.0,0.0,Layout.Column*Double(0.89),aSize.y,Layout.Column*Double(0.89),0.0,false);
   Radius:=(Layout.Column+aSize.x)*0.5;
   if aSize.x>Layout.Column then begin
    for Index:=0 to Layout.Count-1 do begin
     Top:=FormFoot+((Index+1)*Layout.Rise);
     Bottom:=Max(Top-Layout.Slab,0.0);
     Angle:=(Index+0.5)*Layout.Segment;
     Piece(cos(Angle)*Radius,Bottom,sin(Angle)*Radius,(aSize.x-Layout.Column)*0.5,Top-Bottom,Layout.Segment*Radius*0.5,Angle,false);
    end;
   end;
  end;
 end;
end;

// The signed distance into an earth form at aPlace in its own frame (x along, y up from the foot, z across), positive
// inside; exact inside, a lower bound outside the corners
class function TpvScene3DPlanetVolumeStrokes.FormDistance(const aForm:TpvScene3DPlanetVolumeForm;const aPlace,aSize:TpvVector3D;const aSteps:TpvInt32):TpvDouble;
begin
 result:=FormDistanceWithLayout(aForm,aPlace,aSize,FormLayout(aForm,aSize,aSteps));
end;

class function TpvScene3DPlanetVolumeStrokes.FormDistanceWithLayout(const aForm:TpvScene3DPlanetVolumeForm;const aPlace,aSize:TpvVector3D;const aLayout:TFormLayout):TpvDouble;
var Side,Radius,Angle,Segment,Local,Merlon,Top,Ring,Body,Width,Run,Rise,x,y,Column,Slab,StepDistance:TpvDouble;
    Count,Index,First,Turn:TpvInt32;

 // The radius of the narrowing body of a tower at the height aY
 function TowerRadius(const aY:TpvDouble):TpvDouble;
 begin
  //result:=aSize.x*(1.0-((1.0-FormTowerTop)*Min(Max(aY/Max(Body,Double(0.1)),0.0),1.0)));
  result:=FormTowerRadius(aSize.x,Body,aY);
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
   //Layout:=FormLayout(aForm,aSize,aSteps);
   Count:=aLayout.Count;
   Run:=aLayout.Run;
   Rise:=aLayout.Rise;
   {
   Count:=Max(aSteps,1);
   Run:=(aSize.x*2.0)/Count;
   Rise:=(aSize.y-FormStairsFoot)/Count;
   }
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
   //Layout:=FormLayout(aForm,aSize,aSteps);
   Count:=aLayout.Count;
   Body:=aLayout.Body;
   Ring:=aLayout.Ring;
   {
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
   }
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
   //Layout:=FormLayout(aForm,aSize,aSteps);
   Count:=aLayout.Count;
   Body:=aLayout.Body;
   Width:=aLayout.Width;
   {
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
   }
   result:=Min(Min(aSize.x-abs(aPlace.x),aSize.z-abs(aPlace.z)),Min(aPlace.y,Body-aPlace.y));
   if Count>0 then begin
    Index:=Min(Max(Round((((aPlace.x+aSize.x)/Width)-0.5)*0.5),0),Count-1);
    x:=aPlace.x-((-aSize.x)+(Width*((2*Index)+0.5)));
    Merlon:=Min(Min((Width*0.5)-abs(x),aSize.z-abs(aPlace.z)),Min(aPlace.y,aSize.y-aPlace.y));
    result:=Max(result,Merlon);
   end;
  end;

  TpvScene3DPlanetVolumeForm.Spiral:begin
   //Layout:=FormLayout(aForm,aSize,aSteps);
   Count:=aLayout.Count;
   Column:=aLayout.Column;
   Rise:=aLayout.Rise;
   Slab:=aLayout.Slab;
   Segment:=aLayout.Segment;
   {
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
   }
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
   //Turn:=Round((pi*2.0)/Segment);
   Turn:=aLayout.StepsPerTurn;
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
{$i PasVulkan.Scene3D.Planet.VolumeBrush.inc}
{$i PasVulkan.Scene3D.Planet.VolumeCarve.inc}
{$i PasVulkan.Scene3D.Planet.VolumeColumns.inc}
{$i PasVulkan.Scene3D.Planet.VolumePush.inc}
{$i PasVulkan.Scene3D.Planet.VolumeTools.inc}

{$if false}
procedure TpvScene3DPlanetVolumeStrokes.ApplyCarveFill(const aStroke:TpvScene3DPlanetVolumeStroke);
var Columns:TColumns;
    Column:PColumn;
    ColumnIndex:TpvSizeInt;
    Center,Direction,Closest,Position,Offset,FormCenter,Place:TpvVector3D;
    Reach,Outer,Lateral,Along,Radius,LowRadius,HighRadius,Value,MaskDistance,MaskCoverage,Old,Wanted,Band:TpvDouble;
    //Height,Plain,Stored:TpvDouble;
    LevelMicrometers,GroundMicrometers,PlainMicrometers,StoredMicrometers:TpvInt64;
    ColumnX,ColumnY,Level,FirstLevel,LastLevel:TpvInt32;
    Build,Changes,Exact:Boolean;
    StoredValue,EraseValue:TpvInt16;
    Layout:TFormLayout;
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
    //result:=FormDistance(aStroke.Form,Place,aStroke.FormSize,aStroke.FormSteps);
    result:=FormDistanceWithLayout(aStroke.Form,Place,aStroke.FormSize,Layout);
   end;
   else begin
    result:=aStroke.Radius-(Position-WayClosest(aStroke,Position)).Length;
    //result:=aStroke.Radius-(Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).Length;
   end;
  end;
  // The mask edge limits the shape
  result:=Min(result,-MaskDistance);
 end;

 // Whether the shape reaches a sample within the band, with its value in meters, its stored value and that of the
 // erasure of the other field: for the capsules of Dig and Fill by the integer arithmetic in micrometers (the mask
 // distance rounded to them), the same on every machine; for the other shapes in double precision
 function Reaches(const aLevel:TpvInt32;out aValue:TpvDouble;out aStored,aErase:TpvInt16):Boolean;
 var ValueMicrometers:TpvInt64;
 begin
  if Exact then begin
   ValueMicrometers:=WayValueMicrometers(aStroke,ColumnX,ColumnY,aLevel);
   if aStroke.MaskBits<>0 then begin
    //ValueMicrometers:=Min(ValueMicrometers,-Micrometers(Min(Max(MaskDistance,-2000.0),2000.0)));
    ValueMicrometers:=Min(ValueMicrometers,-TpvScene3DPlanetVolumeHistory.MetersToMicrometers(Min(Max(MaskDistance,-2000.0),2000.0)));
   end;
   result:=ValueMicrometers>-fData.BandMicrometers;
   aValue:=ValueMicrometers*0.000001;
   aStored:=TpvVolumeArithmetic.EncodeSample(Min(ValueMicrometers,fData.BandMicrometers));
   aErase:=TpvVolumeArithmetic.EncodeSample(Max(-ValueMicrometers,-fData.BandMicrometers));
  end else begin
   aValue:=ShapeDistance(aLevel);
   result:=aValue>-Band;
   aStored:=TpvScene3DPlanetVolumeData.EncodeSample(Min(aValue,Band));
   aErase:=TpvScene3DPlanetVolumeData.EncodeSample(Max(-aValue,-Band));
  end;
 end;

begin
 Exact:=aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Dig,TpvScene3DPlanetVolumeStrokeKind.Fill];

 // The reach of the shape around its center
 Band:=fData.Band;
 case aStroke.Kind of
  TpvScene3DPlanetVolumeStrokeKind.Bore:begin
   Center:=aStroke.Position;
   //Reach:=sqrt(sqr(aStroke.Radius)+sqr(Max(aStroke.Inner,0.0)));
   // The common outer radius below adds the band once.
   Reach:=BoreBandRadius(aStroke,Band)-Band;
   Build:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0;
  end;
  TpvScene3DPlanetVolumeStrokeKind.Form:begin
   Layout:=FormLayout(aStroke.Form,aStroke.FormSize,aStroke.FormSteps);
   if fPlanning then begin
    fPlan.Layout:=Layout;
   end;
   FormBounds(aStroke,FormCenter,Reach);
   Center:=FormCenter;
   Build:=true;
  end;
  else begin
   {Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
   Reach:=aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5);}
   WayBounds(aStroke,Center,Reach);
   Reach:=aStroke.Radius+Reach;
   Build:=aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Fill;
  end;
 end;
 //Outer:=Reach+Band;
 Outer:=Reach+Band+PlanningMargin;

 Columns:=CollectColumns(Center,Outer);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);

  // The lateral distance of the column from the shape: the capsule axis, or the center of the others
  if aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Dig,TpvScene3DPlanetVolumeStrokeKind.Fill] then begin
   Lateral:=WayRayDistance(aStroke,Direction,Closest);
   // The distance already includes the full path, unlike the bounding sphere used by
   // CollectColumns. Keep a millimeter for the single precision evaluation on the device.
   if Lateral>((aStroke.Radius+Band)+0.001) then begin
    continue;
   end;
   //Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
   Along:=Closest.Dot(Direction);
  end else begin
   Along:=Center.Dot(Direction);
   Lateral:=(Center-(Direction*Along)).Length;
   Closest:=Center;
  end;
  // The closest piece of a way can be behind this column. The projections of all the pieces bound its levels.
  //if (Along<=0.0) or (Lateral>=Outer) then begin
  if ((not Exact) and (Along<=0.0)) or (Lateral>=Outer) then begin
   continue;
  end;

  // The levels the shape may reach on this column
  if aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Dig,TpvScene3DPlanetVolumeStrokeKind.Fill] then begin
   WayAlong(aStroke,Direction,LowRadius,HighRadius);
   //LowRadius:=LowRadius-(aStroke.Radius+Band);
   //HighRadius:=HighRadius+(aStroke.Radius+Band);
   LowRadius:=LowRadius-(aStroke.Radius+Band+PlanningMargin);
   HighRadius:=HighRadius+(aStroke.Radius+Band+PlanningMargin);
   {LowRadius:=Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-(aStroke.Radius+Band);
   HighRadius:=Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+(aStroke.Radius+Band);}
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

  // Neither interpolated ground nor allocated pages can exclude a candidate. The GPU tests the same interval
  // against its input fields and the actual composition heights in a separate pass before any page is written.
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false,true);
   continue;
  end;

  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);

  (*
  // A column the height map alone decides is only worked on where the stroke changes the field there: where the value
  // of the shape within the band (as stored) reaches over the plain field of the height map less the blend of the
  // composition, below which the smooth maximum leaves the plain field as it is (for a fill the same mirrored), with
  // CreationTolerance for the ground of the GPU, which the CPU only knows approximately. So every sample whose value
  // the stroke changes is written, also those around the surface it makes, from which the normals there are taken
  // (the gradient of the field over the neighbors of a sample)
  if ColumnUntouched(ColumnX,ColumnY,FirstLevel,LastLevel) then begin
   if assigned(fOnPlanningColumnHeight) then begin
    Height:=fOnPlanningColumnHeight(ColumnX,ColumnY,fData.ColumnResolution);
   end else begin
    Height:=fData.ColumnHeight(ColumnX,ColumnY);
   end;
   Changes:=false;
   for Level:=FirstLevel to LastLevel do begin
    {Value:=ShapeDistance(Level);
    if Value>-Band then begin}
    if Reaches(Level,Value,StoredValue,EraseValue) then begin
     Plain:=Min(Max(fData.LevelRadius(Level)-Height,-TpvScene3DPlanetVolumeData.GroundRange),TpvScene3DPlanetVolumeData.GroundRange);
     //Stored:=TpvScene3DPlanetVolumeData.DecodeSample(TpvScene3DPlanetVolumeData.EncodeSample(Min(Value,Band)));
     Stored:=TpvScene3DPlanetVolumeData.DecodeSample(StoredValue);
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
  *)

  // An untouched interval only takes a stroke if some stored sample can reach the blend with the ground.
  // The basis may already be held by a distant sample, or an imported page may have a height of its own.
  if ColumnUntouched(ColumnX,ColumnY,FirstLevel,LastLevel) then begin
   Changes:=false;
   for Level:=FirstLevel to LastLevel do begin
    if Reaches(Level,Value,StoredValue,EraseValue) then begin
     LevelMicrometers:=TpvVolumeArithmetic.LevelRadiusMicrometers(Level,fData.BottomMicrometers,fData.SpanMicrometers,fData.CountLevels-1);
     GroundMicrometers:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(fData.GetComposeHeight(ColumnX,ColumnY,Level));
     PlainMicrometers:=Min(Max(LevelMicrometers-GroundMicrometers,-Micrometers(TpvScene3DPlanetVolumeData.GroundRange)),
                            Micrometers(TpvScene3DPlanetVolumeData.GroundRange));
     StoredMicrometers:=TpvInt64(StoredValue)*TpvVolumeArithmetic.SampleStep;
     if Build then begin
      PlainMicrometers:=-PlainMicrometers;
     end;
     if StoredMicrometers>(PlainMicrometers-Micrometers(TpvScene3DPlanetVolumeData.Blend)) then begin
      Changes:=true;
      break;
     end;
    end;
   end;
   if not Changes then begin
    continue;
   end;
  end;

  // Every sample within the band of the shape
  for Level:=FirstLevel to LastLevel do begin
   {Value:=ShapeDistance(Level);
   if Value>-Band then begin}
   if Reaches(Level,Value,StoredValue,EraseValue) then begin
    fData.GetSample(ColumnX,ColumnY,Level,Before);
    if Before.Delta<>0 then begin
     Old:=fData.GetValue(ColumnX,ColumnY,Level);
    end else begin
     Old:=0.0;
    end;
    After:=Before;
    {if Build then begin
     After.Fill:=Max(Before.Fill,TpvScene3DPlanetVolumeData.EncodeSample(Min(Value,Band)));
     // On pristine ground the fill has no effect only when it cannot reach the blend of the smooth maximum.
     if (aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Form) and
        (Before.Carve=TpvScene3DPlanetVolumeData.SampleNever) and
        (Before.Fill=TpvScene3DPlanetVolumeData.SampleNever) and (Before.Delta=0) then begin
      Height:=fData.GetComposeHeight(ColumnX,ColumnY,Level);
      Plain:=Min(Max(fData.LevelRadius(Level)-Height,-TpvScene3DPlanetVolumeData.GroundRange),TpvScene3DPlanetVolumeData.GroundRange);
      if TpvScene3DPlanetVolumeData.DecodeSample(After.Fill)<=((-Plain)-TpvScene3DPlanetVolumeData.Blend) then begin
       continue;
      end;
     end;
    end else begin
     After.Carve:=Max(Before.Carve,TpvScene3DPlanetVolumeData.EncodeSample(Min(Value,Band)));
     if (Before.Fill<>TpvScene3DPlanetVolumeData.SampleNever) and
        (Before.Fill>TpvScene3DPlanetVolumeData.EncodeSample(Max(-Value,-Band))) then begin
      After.Fill:=TpvScene3DPlanetVolumeData.EncodeSample(Max(-Value,-Band));
     end;
    end;}
    if Build then begin
     After.Fill:=Max(Before.Fill,StoredValue);
    end else begin
     After.Carve:=Max(Before.Carve,StoredValue);
     if (Before.Fill<>TpvScene3DPlanetVolumeData.SampleNever) and (Before.Fill>EraseValue) then begin
      After.Fill:=EraseValue;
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
    Lateral,Along,Height,Weight,Plain,Old,Wanted,MaskDistance,MaskCoverage,CenterRadius,HalfLength:TpvDouble;
    ColumnX,ColumnY,Level,FirstLevel,PageZ,CountPieces,PieceIndex:TpvInt32;
    Before,After,Reset:TpvScene3DPlanetVolumeData.TSample;
    Entry:TpvUInt32;
    PieceFrom,PieceTo:TpvVector3D;
    PieceFirstLevels:array[0..TpvScene3DPlanetVolumeStroke.MaximumWay+1] of TpvInt32;
    PieceWeights:array[0..TpvScene3DPlanetVolumeStroke.MaximumWay+1] of TpvDouble;

 // At either clamp, a single field outside the blend and its correction
 // give the exact distance in sample units. Keep the 1 cm tie on the
 // reset side even when decoding the two terms separately rounds it up.
 function NeedsDelta:Boolean;
 var Field:TpvInt16;
     Change:TpvInt32;
     Ground:TpvDouble;
 begin
  result:=abs(Plain-Old)>Double(0.01);
  if (Plain=-1.0) and (Before.Fill=TpvScene3DPlanetVolumeData.SampleNever) then begin
   Field:=Before.Carve;
   Change:=Before.Delta;
  end else if (Plain=1.0) and (Before.Carve=TpvScene3DPlanetVolumeData.SampleNever) then begin
   Field:=Before.Fill;
   Change:=-TpvInt32(Before.Delta);
  end else begin
   exit;
  end;
  if Field<>TpvScene3DPlanetVolumeData.SampleNever then begin
   Ground:=Min(Max(fData.LevelRadius(Level)-fData.GetComposeHeight(ColumnX,ColumnY,Level),
                   -TpvScene3DPlanetVolumeData.GroundRange),TpvScene3DPlanetVolumeData.GroundRange);
   if ((-Plain)*Ground)<=(TpvScene3DPlanetVolumeData.DecodeSample(Field)-TpvScene3DPlanetVolumeData.Blend) then begin
    result:=((Field+Change)*100)>(-99*Round(TpvScene3DPlanetVolumeData.SampleScale));
   end;
  end;
 end;

begin
 //Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 WayBounds(aStroke,Center,HalfLength);
 Reset.Carve:=TpvScene3DPlanetVolumeData.SampleNever;
 Reset.Fill:=TpvScene3DPlanetVolumeData.SampleNever;
 Reset.Delta:=0;
 Columns:=CollectColumns(Center,aStroke.Radius+HalfLength+PlanningMargin);
 //Columns:=CollectColumns(Center,aStroke.Radius+HalfLength);
 //Columns:=CollectColumns(Center,aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  if fPlanning then begin
   // The map and the mask belong to the event. Record every possible input column, even one without pages,
   // and let the column pass decide how far down to melt on the existing pages, including uniform ones.
   if WayRayDistance(aStroke,Direction,Closest)<(aStroke.Radius+PlanningMargin) then begin
    PlanColumn(ColumnX,ColumnY);
    PlanLevels(ColumnX,ColumnY,0,fData.CountLevels-1,true);
   end;
   continue;
  end;
  {Lateral:=WayRayDistance(aStroke,Direction,Closest);
  //Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  Along:=Closest.Dot(Direction);
  if (Lateral>=aStroke.Radius) or (Along<=0.0) then begin
   continue;
  end;}

  // Each piece of the way by the rule of one capsule: its distance, its first level (from the radius below the lower of
  // the ground and the piece) and its weight, at least a sixth of the strength even at the rim, less where masked. A
  // level takes the largest weight of the pieces that reach down to it, so that a piece higher up takes nothing from
  // one deeper down; the first level of the column is the deepest of all.
  Height:=fData.ColumnHeight(ColumnX,ColumnY);
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  FirstLevel:=fData.CountLevels;
  CountPieces:=WayPieces(aStroke);
  for PieceIndex:=0 to CountPieces-1 do begin
   WayPiece(aStroke,PieceIndex,PieceFrom,PieceTo);
   Lateral:=RaySegmentDistance(Direction,PieceFrom,PieceTo,Closest);
   Along:=Closest.Dot(Direction);
   PieceFirstLevels[PieceIndex]:=fData.CountLevels;
   PieceWeights[PieceIndex]:=0.0;
   if (Lateral<aStroke.Radius) and (Along>0.0) then begin
    Weight:=Max(FalloffWeight(aStroke,Lateral),Double(0.15))*aStroke.Amount*(1.0-MaskCoverage);
    if Weight>0.0 then begin
     CenterRadius:=Along;
     PieceWeights[PieceIndex]:=Weight;
     PieceFirstLevels[PieceIndex]:=Max(0,Floor((Min(Height,CenterRadius)-(aStroke.Radius+fData.BottomRadius))/fData.LevelHeight));
     FirstLevel:=Min(FirstLevel,PieceFirstLevels[PieceIndex]);
    end;
   end;
  end;
  if FirstLevel>=fData.CountLevels then begin
   continue;
  end;
  {// At least a sixth of the strength even at the rim, less where masked
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  Weight:=Max(FalloffWeight(aStroke,Lateral),Double(0.15))*aStroke.Amount*(1.0-MaskCoverage);
  if Weight<=0.0 then begin
   continue;
  end;

  // From the radius below the lower of the ground and the stroke to the top, on the pages with volume only
  Height:=fData.ColumnHeight(ColumnX,ColumnY);
  CenterRadius:=Along;
  FirstLevel:=Max(0,Floor((Min(Height,CenterRadius)-(aStroke.Radius+fData.BottomRadius))/fData.LevelHeight));}
  {
  if fPlanning then begin
   // A margin of one page below, for the ground of the GPU, which the CPU only knows approximately
   PlanColumn(ColumnX,ColumnY);
   PlanLevels(ColumnX,ColumnY,FirstLevel-TpvScene3DPlanetVolumeData.PageSize,fData.CountLevels-1,true);
   continue;
  end;
  }
  for Level:=FirstLevel to fData.CountLevels-1 do begin
   PageZ:=Level shr TpvScene3DPlanetVolumeData.PageShift;
   Entry:=fData.GetEntry(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                         ColumnY shr TpvScene3DPlanetVolumeData.PageShift,PageZ);
   if Entry=TpvScene3DPlanetVolumeData.EntryUntouched then begin
    continue;
   end;
   // The largest weight of the pieces that reach down to this level
   Weight:=0.0;
   for PieceIndex:=0 to CountPieces-1 do begin
    if (PieceFirstLevels[PieceIndex]<=Level) and (PieceWeights[PieceIndex]>Weight) then begin
     Weight:=PieceWeights[PieceIndex];
    end;
   end;
   fData.GetSample(ColumnX,ColumnY,Level,Before);
   Plain:=Min(Max(fData.LevelRadius(Level)-Height,-1.0),1.0);
   Old:=Min(Max(fData.GetValue(ColumnX,ColumnY,Level),-1.0),1.0);
   //if (abs(Plain-Old)>Double(0.01)) and (Level>0) and (Level<(fData.CountLevels-1)) then begin
   if (Level>0) and (Level<(fData.CountLevels-1)) and NeedsDelta then begin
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
    Reach,HalfLength,Outer,ShapeReach,Lateral,Along,Radius,Distance,Weight,Old,Wanted,MaskDistance,MaskCoverage,LowAlong,HighAlong:TpvDouble;
    Cells,CellX,CellY,ColumnX,ColumnY,Level,FirstLevel,LastLevel:TpvInt32;
    Near:TNearCells;
    Frame:TFrame;
    Before,After:TpvScene3DPlanetVolumeData.TSample;

 // The probes on either side of the plane can reach beyond the blocks the wall writes. Keep the four corners
 // sampled by SampleAt and a block of margin over the folds for projection in single precision on the GPU.
 procedure PlanProbe(const aPosition:TpvVector3D);
 var u,v:TpvDouble;
     PageX,PageY,x,y,WrappedX,WrappedY:TpvInt32;
     Key:TpvInt64;
 begin
  TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedEncode(aPosition,u,v);
  PageX:=Floor(u*fData.ColumnResolution) shr TpvScene3DPlanetVolumeData.PageShift;
  PageY:=Floor(v*fData.ColumnResolution) shr TpvScene3DPlanetVolumeData.PageShift;
  for y:=PageY-1 to PageY+1 do begin
   for x:=PageX-1 to PageX+1 do begin
    TpvScene3DPlanetVolumeData.WrapColumn(x shl TpvScene3DPlanetVolumeData.PageShift,
                                          y shl TpvScene3DPlanetVolumeData.PageShift,
                                          fData.ColumnResolution,WrappedX,WrappedY);
    Key:=(TpvInt64(1) shl 32) or fData.PageKey(WrappedX shr TpvScene3DPlanetVolumeData.PageShift,
                                               WrappedY shr TpvScene3DPlanetVolumeData.PageShift,0);
    if fPlanPageTable.Find(Key)<0 then begin
     fPlanPageTable.Add(Key,fPlan.CountColumns);
     PlanColumn(WrappedX,WrappedY);
    end;
   end;
  end;
 end;

begin
 Reach:=Min(Max(aStroke.Radius*Double(0.6),0.5),Double(1.2));
 WayBounds(aStroke,Center,HalfLength);
 {Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 HalfLength:=(aStroke.Position-aStroke.PreviousPosition).Length*0.5;}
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
 if fPlanning then begin
  for CellY:=-Cells to Cells do begin
   for CellX:=-Cells to Cells do begin
    Place:=PlaneCenter+(Side*(CellX*CellSize))+(Up*(CellY*CellSize));
    PlanProbe(Place-(aStroke.Normal*Reach));
    PlanProbe(Place+(aStroke.Normal*Reach));
   end;
  end;
 end else begin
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
  Lateral:=WayRayDistance(aStroke,Direction,Closest);
  //Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  Along:=Closest.Dot(Direction);
  if (Along<=0.0) or (Lateral>=ShapeReach) then begin
   continue;
  end;
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  Radius:=sqrt(sqr(ShapeReach)-sqr(Lateral));
  WayAlong(aStroke,Direction,LowAlong,HighAlong);
  FirstLevel:=Max(2,Ceil(((LowAlong-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-3,Floor(((HighAlong+Radius)-fData.BottomRadius)/fData.LevelHeight));
  {FirstLevel:=Max(2,Ceil(((Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-3,Floor(((Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+Radius)-fData.BottomRadius)/fData.LevelHeight));}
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
    Weight:=FalloffWeight(aStroke,(Position-WayClosest(aStroke,Position)).Length);
    {Weight:=FalloffWeight(aStroke,
                          (Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).Length);}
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
    Rim,Outer,ShapeReach,Distance,Side,Weight,Target,Cosine,Top,Depth,p,u,Wanted,Old,MaskDistance,MaskCoverage,HalfLength,PieceDistance:TpvDouble;
    PieceFrom,PieceTo,PieceClosest:TpvVector3D;
    PieceIndex:TpvInt32;
    Way,ColumnX,ColumnY,TargetLevel,FloorLevel,Level,KeepIndex,FirstChanged,LastChanged,FirstVisited,LastVisited:TpvInt32;
    RoundBody,Earth,Fill,Again,Plate,Changed,Any,Ceiling,Deep,Shielded:Boolean;
    FreeShare:TpvDouble;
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
 //Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 WayBounds(aStroke,Center,HalfLength);
 if aStroke.Shape>0 then begin
  Frame:=ShapeFrame(Center,Center.Normalize,aStroke.ShapeRotation);
 end;
 Used:=nil;
 Changes:=nil;
 SetLength(Used,fData.CountLevels);
 SetLength(Changes,fData.CountLevels);

 Columns:=CollectColumns(Center,Outer+HalfLength);
 //Columns:=CollectColumns(Center,Outer+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);

  // The distance of the column from the capsule (the nearest piece of the way), and from the side of the drawn out body
  Distance:=WayRayDistance(aStroke,Direction,Closest);
  //Distance:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  Side:=Distance-Rim;
  if (Distance>=Outer) or (Closest.Dot(Direction)<=0.0) then begin
   continue;
  end;

  // The weight across, less where masked; a column the mask protects wholly is left alone, its field and what the
  // flattenings keep of it (the plan keeps its pages all the same, as it cannot know the mask as the GPU has it)
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  FreeShare:=1.0-MaskCoverage;
  Shielded:=FreeShare<=0.0;
  if Shielded and not fPlanning then begin
   continue;
  end;
  if aStroke.Shape>0 then begin
   Weight:=ShapeWeight(aStroke,Frame,Direction*Closest.Length)*aStroke.Amount*FreeShare;
   // The plan cannot know the shape and the mask as the GPU has them, so it keeps every column
   if (Weight<Double(1e-3)) and not fPlanning then begin
    continue;
   end;
  end else begin
   Weight:=FalloffWeight(aStroke,Distance)*aStroke.Amount*FreeShare;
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
   // As deep as any piece of the way in reach would look on its own: the nearest piece gives the weight and the air
   // over the target, a deeper one may reach further down for something to fill
   for PieceIndex:=0 to WayPieces(aStroke)-1 do begin
    WayPiece(aStroke,PieceIndex,PieceFrom,PieceTo);
    PieceDistance:=RaySegmentDistance(Direction,PieceFrom,PieceTo,PieceClosest);
    if (PieceDistance<Outer) and (PieceClosest.Dot(Direction)>0.0) then begin
     Depth:=Max(Depth,Double(1.2)+Max(abs(aStroke.Start-Target),(Target-PieceClosest.Length)*Way*2.0));
    end;
   end;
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
    // At full strength, but no more than the mask leaves free (the distance to the side kept as it is)
    Wanted:=Old+((Wanted-Old)*FreeShare);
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
  // when planned as well, as the GPU keeps it in its table); nothing of a column the mask protects wholly
  if Any and not Shielded then begin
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
    Spacing,SigmaColumns,SigmaLevels,Lateral,Radius,Value,Weight,Sum,Total,w,MaskDistance,MaskCoverage,Delta,HalfLength,LowAlong,HighAlong:TpvDouble;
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
 //Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 WayBounds(aStroke,Center,HalfLength);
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
 Columns:=CollectColumns(Center,aStroke.Radius+HalfLength);
 //Columns:=CollectColumns(Center,aStroke.Radius+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  Lateral:=WayRayDistance(aStroke,Direction,Closest);
  //Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  if (Lateral>=aStroke.Radius) or (Closest.Dot(Direction)<=0.0) then begin
   continue;
  end;
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  if (MaskCoverage>=1.0) and not fPlanning then begin
   continue;
  end;
  Radius:=sqrt(sqr(aStroke.Radius)-sqr(Lateral));
  WayAlong(aStroke,Direction,LowAlong,HighAlong);
  FirstLevel:=Max(Margin,Floor(((LowAlong-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-(1+Margin),Ceil(((HighAlong+Radius)-fData.BottomRadius)/fData.LevelHeight));
  {FirstLevel:=Max(Margin,Floor(((Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-(1+Margin),Ceil(((Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+Radius)-fData.BottomRadius)/fData.LevelHeight));}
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
   Weight:=1.0-((Position-WayClosest(aStroke,Position)).SquaredLength/sqr(aStroke.Radius));
   {Weight:=1.0-((Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).SquaredLength/
                sqr(aStroke.Radius));}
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
    ShapeReach,Lateral,Radius,Value,Distance,Weight,MaskDistance,MaskCoverage,GradientLength,CapsuleDistance,HalfLength,LowAlong,HighAlong:TpvDouble;
    ColumnX,ColumnY,Level,FirstLevel,LastLevel:TpvInt32;
    Build:Boolean;
    Changes:TChanges;
    CountChanges,ChangeIndex:TpvSizeInt;
    Before,After:TpvScene3DPlanetVolumeData.TSample;
    Change:PChange;
begin
 Build:=(aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0;
 //Center:=(aStroke.Position+aStroke.PreviousPosition)*0.5;
 WayBounds(aStroke,Center,HalfLength);
 if aStroke.Shape>0 then begin
  Frame:=ShapeFrame(Center,aStroke.Normal,aStroke.ShapeRotation);
  ShapeReach:=aStroke.Radius*ShapeCornerFactor;
 end else begin
  ShapeReach:=aStroke.Radius;
 end;

 // Every sample once, by the piece of the way that reaches it most, from the field before the stroke
 Changes:=nil;
 CountChanges:=0;
 Columns:=CollectColumns(Center,ShapeReach+HalfLength);
 //Columns:=CollectColumns(Center,ShapeReach+((aStroke.Position-aStroke.PreviousPosition).Length*0.5));
 for ColumnIndex:=0 to length(Columns)-1 do begin
  Column:=@Columns[ColumnIndex];
  ColumnX:=Column^.ColumnX;
  ColumnY:=Column^.ColumnY;
  Direction:=fData.ColumnDirection(ColumnX,ColumnY);
  Lateral:=WayRayDistance(aStroke,Direction,Closest);
  //Lateral:=RaySegmentDistance(Direction,aStroke.PreviousPosition,aStroke.Position,Closest);
  if (Closest.Dot(Direction)<=0.0) or (Lateral>=ShapeReach) then begin
   continue;
  end;
  MaskAt(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  Radius:=sqrt(sqr(ShapeReach)-sqr(Lateral));
  WayAlong(aStroke,Direction,LowAlong,HighAlong);
  FirstLevel:=Max(1,Floor(((LowAlong-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-2,Ceil(((HighAlong+Radius)-fData.BottomRadius)/fData.LevelHeight));
  {FirstLevel:=Max(1,Floor(((Min(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))-Radius)-fData.BottomRadius)/fData.LevelHeight));
  LastLevel:=Min(fData.CountLevels-2,Ceil(((Max(aStroke.Position.Dot(Direction),aStroke.PreviousPosition.Dot(Direction))+Radius)-fData.BottomRadius)/fData.LevelHeight));}
  if fPlanning then begin
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false);
   continue;
  end;
  for Level:=FirstLevel to LastLevel do begin
   Position:=Direction*fData.LevelRadius(Level);
   CapsuleDistance:=(Position-WayClosest(aStroke,Position)).Length;
   //CapsuleDistance:=(Position-ClosestOnSegment(Position,aStroke.PreviousPosition,aStroke.Position)).Length;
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

{$ifend}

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

{$i PasVulkan.Scene3D.Planet.VolumeValidation.inc}

class function TpvScene3DPlanetVolumeStrokes.StrokeToCanonical(const aStroke:TpvScene3DPlanetVolumeStroke):TpvScene3DPlanetVolumeCanonicalStroke;
var Index:TpvSizeInt;

 procedure Place(const aValue:TpvVector3D;out aPlace:array of TpvInt64);
 begin
  aPlace[0]:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aValue.x);
  aPlace[1]:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aValue.y);
  aPlace[2]:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aValue.z);
 end;

 procedure Direction(const aValue:TpvVector3D;out aDirection:array of TpvInt32);
 begin
  aDirection[0]:=TpvScene3DPlanetVolumeHistory.DirectionToQ30(aValue.x);
  aDirection[1]:=TpvScene3DPlanetVolumeHistory.DirectionToQ30(aValue.y);
  aDirection[2]:=TpvScene3DPlanetVolumeHistory.DirectionToQ30(aValue.z);
 end;

begin
 FillChar(result,SizeOf(TpvScene3DPlanetVolumeCanonicalStroke),#0);
 result.Kind:=TpvUInt8(Ord(aStroke.Kind));
 result.Form:=TpvUInt8(Ord(aStroke.Form));
 result.Flags:=aStroke.Flags;
 //result.CountWay:=Min(Max(aStroke.CountWay,0),TpvScene3DPlanetVolumeCanonicalStroke.MaximumWay);
 if (aStroke.CountWay<0) or (aStroke.CountWay>TpvScene3DPlanetVolumeCanonicalStroke.MaximumWay) then begin
  raise EpvScene3DPlanetVolume.Create('Invalid volume stroke way length');
 end;
 result.CountWay:=aStroke.CountWay;
 result.StrokeID:=aStroke.StrokeID;
 Place(aStroke.Position,result.Position);
 Place(aStroke.PreviousPosition,result.PreviousPosition);
 for Index:=0 to TpvScene3DPlanetVolumeCanonicalStroke.MaximumWay-1 do begin
  if Index<result.CountWay then begin
   result.Way[Index,0]:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Way[Index].x);
   result.Way[Index,1]:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Way[Index].y);
   result.Way[Index,2]:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Way[Index].z);
  end;
 end;
 Direction(aStroke.Normal,result.Normal);
 result.MaskBits:=aStroke.MaskBits;
 result.Radius:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Radius);
 result.Inner:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Inner);
 result.Value:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Value);
 result.Amount:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Amount);
 result.Start:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Start);
 result.Opposite:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Opposite);
 result.Plate:=TpvScene3DPlanetVolumeHistory.MetersToMicrometers(aStroke.Plate);
 result.JournalID:=aStroke.JournalID;
 result.Shape:=aStroke.Shape;
 result.ShapeSoft:=TpvInt32(TpvScene3DPlanetVolumeHistory.MetersToMicrometers(Min(Max(aStroke.ShapeSoft,-1000.0),1000.0)));
 result.ShapeRotation:=TpvScene3DPlanetVolumeHistory.RadiansToTurns(aStroke.ShapeRotation);
 // Resolve before losing the submicrometer difference between two lengths at a merlon limit.
 if aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Form then begin
  result.FormSteps:=FormLayout(aStroke.Form,aStroke.FormSize,aStroke.FormSteps).Count;
 end else begin
  result.FormSteps:=aStroke.FormSteps;
 end;
 Direction(aStroke.AxisX,result.AxisX);
 Direction(aStroke.AxisY,result.AxisY);
 Direction(aStroke.AxisZ,result.AxisZ);
 Place(aStroke.FormSize,result.FormSize);
end;

class function TpvScene3DPlanetVolumeStrokes.CanonicalToStroke(const aCanonical:TpvScene3DPlanetVolumeCanonicalStroke):TpvScene3DPlanetVolumeStroke;
var Index:TpvSizeInt;

 function Place(const aPlace:array of TpvInt64):TpvVector3D;
 begin
  result.x:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aPlace[0]);
  result.y:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aPlace[1]);
  result.z:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aPlace[2]);
 end;

 function Direction(const aDirection:array of TpvInt32):TpvVector3D;
 begin
  result.x:=TpvScene3DPlanetVolumeHistory.Q30ToDirection(aDirection[0]);
  result.y:=TpvScene3DPlanetVolumeHistory.Q30ToDirection(aDirection[1]);
  result.z:=TpvScene3DPlanetVolumeHistory.Q30ToDirection(aDirection[2]);
 end;

begin
 FillChar(result,SizeOf(TpvScene3DPlanetVolumeStroke),#0);
 if not ValidCanonical(aCanonical) then begin
  raise EpvScene3DPlanetVolume.Create('Invalid canonical volume stroke');
 end;
 //if aCanonical.Kind<=TpvUInt8(Ord(High(TpvScene3DPlanetVolumeStrokeKind))) then begin
 result.Kind:=TpvScene3DPlanetVolumeStrokeKind(aCanonical.Kind);
 //end;
 if (aCanonical.Form>=TpvUInt8(Ord(Low(TpvScene3DPlanetVolumeForm)))) and
    (aCanonical.Form<=TpvUInt8(Ord(High(TpvScene3DPlanetVolumeForm)))) then begin
  result.Form:=TpvScene3DPlanetVolumeForm(aCanonical.Form);
 end else begin
  result.Form:=Low(TpvScene3DPlanetVolumeForm);
 end;
 result.Flags:=aCanonical.Flags;
 //result.CountWay:=Min(Max(aCanonical.CountWay,0),TpvScene3DPlanetVolumeStroke.MaximumWay);
 result.CountWay:=aCanonical.CountWay;
 result.StrokeID:=aCanonical.StrokeID;
 result.Position:=Place(aCanonical.Position);
 result.PreviousPosition:=Place(aCanonical.PreviousPosition);
 for Index:=0 to result.CountWay-1 do begin
  result.Way[Index]:=Place(aCanonical.Way[Index]);
 end;
 result.Normal:=Direction(aCanonical.Normal);
 result.MaskBits:=aCanonical.MaskBits;
 result.Radius:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Radius);
 result.Inner:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Inner);
 result.Value:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Value);
 result.Amount:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Amount);
 result.Start:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Start);
 result.Opposite:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Opposite);
 result.Plate:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.Plate);
 result.JournalID:=aCanonical.JournalID;
 result.Shape:=aCanonical.Shape;
 result.ShapeSoft:=TpvScene3DPlanetVolumeHistory.MicrometersToMeters(aCanonical.ShapeSoft);
 result.ShapeRotation:=TpvScene3DPlanetVolumeHistory.TurnsToRadians(aCanonical.ShapeRotation);
 result.FormSteps:=aCanonical.FormSteps;
 result.AxisX:=Direction(aCanonical.AxisX);
 result.AxisY:=Direction(aCanonical.AxisY);
 result.AxisZ:=Direction(aCanonical.AxisZ);
 result.FormSize:=Place(aCanonical.FormSize);
end;

// The stroke as every machine carries it out: through the canonical units and back
class function TpvScene3DPlanetVolumeStrokes.CanonicalStroke(const aStroke:TpvScene3DPlanetVolumeStroke):TpvScene3DPlanetVolumeStroke;
begin
 result:=CanonicalToStroke(StrokeToCanonical(aStroke));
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
 try
  fData.BeginTransaction;
 except
  FreeGestureState(Gesture);
  raise;
 end;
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

{$i PasVulkan.Scene3D.Planet.VolumeGestures.inc}

{$if false}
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
{$ifend}

// The walk of a stroke, writing where not planned
procedure TpvScene3DPlanetVolumeStrokes.ApplyStroke(const aStroke:TpvScene3DPlanetVolumeStroke);
begin
 PrepareVC(aStroke);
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
 fPlan.VC:=fVC;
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
 fProcessingFirstSerial:=0;
 fHoldFrom:=0;
 fSaveHoldFrom:=0;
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
 if assigned(fOnFinished) and not (aState in [TpvScene3DPlanetVolumeOperationState.Deferred,TpvScene3DPlanetVolumeOperationState.Pending]) then begin
  fOnFinished(Item^);
 end;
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
  Operation^.DeferredMissingPages:=0;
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
  while (Count<fCountOperations) and fOperations[Count].Released and
        ((fHoldFrom=0) or (fOperations[Count].Serial<fHoldFrom)) and
        ((fSaveHoldFrom=0) or (fOperations[Count].Serial<fSaveHoldFrom)) do begin
   inc(Count);
  end;
  if Count>0 then begin
   fProcessingFirstSerial:=fOperations[0].Serial;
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
    if State=TpvScene3DPlanetVolumeOperationState.Deferred then begin
     Operations[Index].DeferredMissingPages:=MissingPages;
     if not Operations[Index].DeferredReported then begin
      Operations[Index].DeferredReported:=true;
      AddResult(Operations[Index],TpvScene3DPlanetVolumeOperationState.Deferred,MissingPages);
     end;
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
   fProcessingFirstSerial:=0;
  finally
   fLock.Release;
  end;
 end;
end;

function TpvScene3DPlanetVolumeOperationQueue.LastSerial:TpvUInt64;
begin
 fLock.Acquire;
 try
  result:=fNextSerial-1;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetVolumeOperationQueue.PendingUpTo(const aSerial:TpvUInt64;const aForSave:Boolean):Boolean;
var Index:TpvSizeInt;
    Serial:TpvUInt64;
begin
 result:=false;
 fLock.Acquire;
 try
  // The cut may now include a door operation submitted since the save was requested.
  if aForSave and (fSaveHoldFrom<>0) then begin
   Serial:=fSaveHoldFrom-1;
  end else begin
   Serial:=aSerial;
  end;
  if (fProcessingFirstSerial<>0) and (fProcessingFirstSerial<=Serial) then begin
   result:=true;
   exit;
  end;
  for Index:=0 to fCountOperations-1 do begin
   if fOperations[Index].Serial<=Serial then begin
    result:=true;
    exit;
   end;
  end;
  for Index:=0 to fCountHandedOver-1 do begin
   if fHandedOver[Index]<=Serial then begin
    result:=true;
    exit;
   end;
  end;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetVolumeOperationQueue.SetHoldFrom(const aSerial:TpvUInt64);
begin
 fLock.Acquire;
 try
  fHoldFrom:=aSerial;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetVolumeOperationQueue.HoldFrom:TpvUInt64;
begin
 fLock.Acquire;
 try
  result:=fHoldFrom;
  if (fSaveHoldFrom<>0) and ((result=0) or (fSaveHoldFrom<result)) then begin
   result:=fSaveHoldFrom;
  end;
 finally
  fLock.Release;
 end;
end;

function TpvScene3DPlanetVolumeOperationQueue.SaveHeld:Boolean;
begin
 fLock.Acquire;
 try
  result:=fSaveHoldFrom<>0;
 finally
  fLock.Release;
 end;
end;

// Take the cut under the same lock as Enqueue. A fresh request replaces the cut of a previous one.
// A door already changed in the world must take its volume operation into the same save.
function TpvScene3DPlanetVolumeOperationQueue.HoldForSave(const aBegin:Boolean):TpvUInt64;
begin
 fLock.Acquire;
 try
  if (fSaveHoldFrom<>0) or (aBegin and (fHoldFrom=0)) then begin
   fSaveHoldFrom:=fNextSerial;
  end;
  result:=fNextSerial-1;
 finally
  fLock.Release;
 end;
end;

procedure TpvScene3DPlanetVolumeOperationQueue.EndSave;
begin
 fLock.Acquire;
 try
  fSaveHoldFrom:=0;
 finally
  fLock.Release;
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
   //AddResult(fOperations[0],TpvScene3DPlanetVolumeOperationState.Rejected,0);
   AddResult(fOperations[0],TpvScene3DPlanetVolumeOperationState.Rejected,fOperations[0].DeferredMissingPages);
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
