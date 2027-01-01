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
unit PasVulkan.Scene3D.Planet.WaterStoreys;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// Water below the outer surface of a planet with a volume: the storeys of every water texel, the water they hold, its
// flow between them and what happens to it when the ground changes.
//
// Storeys. A water texel of the water map is a column of the volume (the fine grid: the column of the same index; the
// coarse grid of half the columns: the mean of the one, two or four columns around it). Its air spaces along the
// column are its storeys, from the bottom up: each run of levels whose composed value is greater than zero, without any
// filter, so that the storeys are exactly what the mesher meshes from the same samples. The boundary between an earth
// level and an air level lies at a 64th of a level, from the values of both in whole units (EncodeValue), so that it is
// the same integer on every device. The highest level is always air, so the highest storey is open to the sky. A texel
// whose columns hold no sample that differs from the bare height map (the rule of the mesher) is smooth: it has the
// open storey alone, on the height map, and the surface water keeps it.
//
// Units. Heights are integers in a 65536th of a level (a height unit, about a micrometer in the fine grid), a storey
// boundary is 1024 of them. The water of a storey is its amount, an integer in height units times the relative area of
// its texel (AreaOne for one), the state of the water. Its column is the amount over the area. A closed storey of the
// clearance c holds up to c of column; more is stored in a slot over its ceiling, KappaInverse times less high per
// amount, and gives the pressure head. A storey that is full and sealed (pressurized) also keeps a column below c as
// suction, down to the vacuum head, as long as no air reaches it; this is what keeps a siphon running.
//
// Edges. Between two neighbor texels (across the folds of the octahedral map), every overlap of an air space of one
// with an air space of the other is an edge, from the higher bottom (Low) to the lower ceiling (High), found with two
// pointers over both sorted lists; a mere touch is none. The texel of the lower index owns the edge. Every edge moves
// water by exactly one transfer per step, which both ends see as the same integer.
//
// Step. An edge between two free storeys is a pipe as in the surface water: a flow with memory, driven by the
// difference of the heads, the lip of the edge in place of the head of a lower side that stands below it, nothing from
// a source whose head is at or below the lip, never more than the water of the source above the lip. The storeys
// under pressure solve for their heads implicitly (backward Euler with their slot as storage, exact for the booked
// water, the free storeys around them as fixed heads) by Chebyshev cycles of Jacobi steps in integers with extra
// fractional bits to a tolerance checked on the heads that are taken, warm started from the heads of the step before;
// an edge between two of them conducts more and keeps a part of its flow (momentum), an edge to a free storey moves
// the water its solved head gives without memory. Then the outflows of a storey are limited per lip to its water,
// after their quantization. Incoming water must fit together with the concurrent outflows. The implicit solve
// accounts for each binding limit as a fixed transfer or a correction to the pressure flow. Every pass checks the
// limits again on all uncut wishes. The amounts change by the sum of the transfers of their edges. Everything is in integers, so
// that the GPU twin gives the same amounts bit for bit.
//
// Ground changes. A change of the ground replaces the storeys of the changed texels (MarkTexel, ApplyTopology): every
// new storey takes the water of its overlap with the actually wet part of every old storey; what is left over (the
// water where earth is now and the slot) goes to the new storey of the same texel that overlaps the old air space the
// most, else through the old openings to the nearest texel whose new storeys continue the old space, else it stays
// bound at its place until air comes there again. Nothing is created or lost: the sum stays exact.
//
// This unit knows nothing of Vulkan, so that it can be tested on its own, and it is the reference of the GPU.

interface

uses SysUtils,
     Classes,
     Math,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.VolumeMesh;

type // Raised for storeys or water that do not fit
     EpvScene3DPlanetWaterStoreys=class(Exception);
     //EpvScene3DPlanetWaterCapacity=class(EpvScene3DPlanetWaterStoreys);

     // Raised for a fixed address, allocation or pool limit of the device that a water state or
     // its blocks would exceed, before anything of it is recorded or allocated
     EpvScene3DPlanetWaterCapacity=class(EpvScene3DPlanetWaterStoreys);

     { TpvScene3DPlanetWaterStoreys }

     // The storeys of the water texels and their water, see the unit comment
     TpvScene3DPlanetWaterStoreys=class
      public

       // A boundary of a storey in a 64th of a level, and the ceiling boundary of the open storey
       const BoundSubSteps=64;
             BoundOpen=TpvUInt32($ffff);

       // Height units per meter (the same for every grid of the volume, so that heights and amounts of a fine and a
       // coarse grid are comparable), the height units of a boundary unit of levels of a 16th of a meter (see
       // UnitsPerBound for others), and the ceiling of the open storey in height units
       const UnitsPerMeter=1048576;
             HeightUnitsPerBound=1024;
             HeightOpen=TpvInt32($7fffffff);

       // The relative area of a texel of the area of reference, as a fixed point number of 16 fractional bits
       const AreaOne=65536;

       // The largest slot column (above or below the ceiling) that is turned into a head, so that every head fits
       // into 31 bits with the largest KappaInverse
       const SlotLimit=4194304;
             KappaInverseLimit=200;

       // The largest column of an open storey that is turned into a head
       const OpenColumnLimit=536870912;

       // The bias that makes every head of the implicit solve positive
       const HeadBias=TpvInt64(1073741824);

       // The units per meter of a value of the field when the boundary of a storey is taken from it
       const EncodeScale=64000.0;

       // The fixed point scale of conductances, strengths and attenuations
       const FixedOne=65536;

       // The implicit solve: the fractional bits of its heads (a 256th of a height unit), the fixed point scale of the
       // coefficients of its Chebyshev cycles, the most iterations of a cycle, and the ranges that keep every product
       // of its residuals within 2^62 (the relative area of a texel, the conductance of an edge, the memory of a flow
       // and a head, all checked; the sums of a row are wide, see TWideSum)
       const SolveFractionOne=256;
             SolveCoefficientOne=65536;
             SolveCoefficientLimit=TpvInt64(1048576);
             SolveCycleLimit=1024;
             SolveAreaLimit=TpvInt64(2097152);
             SolveConductanceLimit=TpvInt64(1048576);
             SolveFlowLimit=TpvInt64(268435456);
             SolveHeadLimit=TpvInt64(1099511627776);

       // The solvers of the implicit solve (Parameters.Solver): Chebyshev cycles alone, or a multigrid of aggregates
       // with Chebyshev smoothing; the most levels of a multigrid and the share of the largest eigenvalue the smoothing
       // starts from
       const SolverChebyshev=0;
             SolverMultigrid=1;
             SolveLevelLimit=24;
             SmoothingRange=16.0;

       type // The boundaries of one storey in boundary units, the open storey with the ceiling BoundOpen
            TInterval=record
             Bottom:TpvUInt32;
             Ceiling:TpvUInt32;
            end;
            PInterval=^TInterval;
            TIntervals=array of TInterval;

            // A storey in height units, as the topology gives it to the water (also for the open storey of a smooth
            // texel, whose bottom is the height map)
            TLayer=record
             Bottom:TpvInt32;
             Ceiling:TpvInt32;
            end;
            PLayer=^TLayer;
            TLayers=array of TLayer;

            // The parameters of the step, in the units of the unit comment
            TParameters=record
             // The slot: a column over the ceiling counts KappaInverse times in the head
             KappaInverse:TpvInt32;
             // The amount a head difference of one height unit moves per step through a full opening, times FixedOne
             Conductance:TpvInt64;
             // The share of the new flow and of the flow of the step before, times FixedOne
             Strength:TpvInt64;
             Attenuation:TpvInt64;
             // An edge between two pressurized storeys: its conductance as a multiple of that of the edge, and the share
             // of its flow of the step before (times FixedOne)
             PressureConductanceFactor:TpvInt64;
             PressureAttenuation:TpvInt64;
             // The height of an opening from which on it conducts fully (lower ones conduct proportionally less)
             ReferenceOpening:TpvInt32;
             // The most iterations of one implicit solve, and its tolerance: the largest error of a head the residual
             // allows (the residual of a storey over its storage), in height units
             Iterations:TpvInt32;
             Tolerance:TpvInt64;
             // The suction head a pressurized storey keeps at most before it breaks
             VacuumHead:TpvInt32;
             // The height of a lip over the water of the lower side from which on a transfer counts as a fall
             FallThreshold:TpvInt32;
             // The solver of the implicit solve (see SolvePressure) and the steps of the smoothing of the multigrid
             // before and after the coarse correction on every level
             Solver:TpvInt32;
             SmoothingSteps:TpvInt32;
            end;
            PParameters=^TParameters;

            // A texel with storeys: its linear index in the water map, its coordinates, its relative area, its
            // conductance factor per side (+x, +y, -x, -y, times FixedOne) and its storeys
            TTexel=record
             Index:TpvInt32;
             X:TpvInt32;
             Y:TpvInt32;
             Area:TpvInt64;
             SideConductance:array[0..3] of TpvInt64;
             FirstStorey:TpvInt32;
             CountStoreys:TpvInt32;
             Marked:Boolean;
            end;
            PTexel=^TTexel;
            TTexels=array of TTexel;

            // A storey: its texel (slot), its boundaries in height units, its amount, whether it is under pressure, the
            // biased head of the last implicit solve (Warm, valid with WarmValid) and its edges in the adjacency list.
            // Rise is a driving head above its water for the next step while it is free, in height units (at most
            // 2^30-1, the bits over the two flags of the storey word of the GPU state), reset by the step: the column
            // of a smooth endpoint of the surface that is not lent to the step, or the rise of a body in the water, which
            // change the head and never the amount (see planet_water_storeys_couple.comp)
            TStorey=record
             Texel:TpvInt32;
             Bottom:TpvInt32;
             Ceiling:TpvInt32;
             Amount:TpvInt64;
             Pressurized:Boolean;
             WarmValid:Boolean;
             Warm:TpvInt64;
             FirstEdge:TpvInt32;
             CountEdges:TpvInt32;
             Rise:TpvInt64;
            end;
            PStorey=^TStorey;
            TStoreys=array of TStorey;

            // How an edge moves water in a step: as a pipe between two free storeys, between two pressurized storeys,
            // from a pressurized storey to the fixed head (or lip) of a free one, as a free inflow over the lip into a
            // pressurized storey, or not at all
            TEdgeKind=(Free,Pressure,Fixed,Inflow,Closed);

            // An edge: its storeys (A of the owner texel), the side of the owner it lies on, its opening, its
            // conductance, the flow memory of both directions, the transfers of the last step and the kind it had
            TEdge=record
             StoreyA:TpvInt32;
             StoreyB:TpvInt32;
             Side:TpvInt32;
             Low:TpvInt32;
             High:TpvInt32;
             Conductance:TpvInt64;
             FlowAB:TpvInt64;
             FlowBA:TpvInt64;
             TransferAB:TpvInt64;
             TransferBA:TpvInt64;
             Kind:TEdgeKind;
             // For the kinds Fixed and Inflow: whether A is the pressurized end, and the fixed head (biased)
             PressurizedA:Boolean;
             FixedHead:TpvInt64;
            end;
            PEdge=^TEdge;
            TEdges=array of TEdge;

            // Water bound at a place where no air was left for it, until air comes there again
            TBoundAmount=record
             TexelIndex:TpvInt32;
             Bottom:TpvInt32;
             Ceiling:TpvInt32;
             Amount:TpvInt64;
            end;
            PBoundAmount=^TBoundAmount;
            TBoundAmounts=array of TBoundAmount;

            // A transfer that falls: its edge, the storeys it falls from and into, the height of the lip, the height
            // it falls (to the water of the lower side or its bottom) and the amount of the step
            TFall=record
             Edge:TpvInt32;
             FromStorey:TpvInt32;
             ToStorey:TpvInt32;
             Lip:TpvInt32;
             Drop:TpvInt32;
             Amount:TpvInt64;
            end;
            PFall=^TFall;
            TFalls=array of TFall;

            // A pump: water taken at a storey and given at another one in the step after, with what is under way
            TPump=record
             Active:Boolean;
             IntakeTexel:TpvInt32;
             IntakeBottom:TpvInt32;
             OutletTexel:TpvInt32;
             OutletBottom:TpvInt32;
             Rate:TpvInt64;
             InTransit:TpvInt64;
            end;
            PPump=^TPump;
            TPumps=array of TPump;

            TInt32Array=array of TpvInt32;
            TInt64Array=array of TpvInt64;
            TBooleanArray=array of Boolean;
            TEdgeKinds=array of TEdgeKind;

            // A level of the multigrid of a component of the solve: its nodes (on the finest level the indices of the
            // solve, on a coarser one the aggregates of the level below), their storage (the diagonal without the
            // couplings), diagonal and coupling, the couplings to the other nodes (offsets into the targets and their
            // conductances), the aggregate of every node on the next coarser level, the right side, value, residual
            // and direction of the correction, the Chebyshev coefficients of its smoothing and of its cycle (the
            // coarsest level), and the shift its rows are scaled down by (coarser levels, within the range of the
            // residual)
            TSolveLevel=record
             Count:TpvInt32;
             CountAggregates:TpvInt32;
             Nodes:TInt32Array;
             Storage:TInt64Array;
             Diagonal:TInt64Array;
             Coupling:TInt64Array;
             Offsets:TInt32Array;
             Targets:TInt32Array;
             Weights:TInt64Array;
             Aggregate:TInt32Array;
             RightSide:TInt64Array;
             Value:TInt64Array;
             Residual:TInt64Array;
             Direction:TInt64Array;
             SmoothMomentum:TInt64Array;
             SmoothCoefficients:TInt64Array;
             CycleSteps:TpvInt32;
             Shift:TpvInt32;
             CycleMomentum:TInt64Array;
             CycleCoefficients:TInt64Array;
            end;
            PSolveLevel=^TSolveLevel;
            TSolveLevels=array of TSolveLevel;

            { TIndexTable }

            // An open addressed table from keys (linear texel indices) to slots
            TIndexTable=class
             private
              type TKeys=array of TpvUInt64;
             private
              fKeys:TKeys;
              fValues:TInt32Array;
              fUsed:TpvInt32;
              fMask:TpvInt32;
              procedure Grow;
             public
              constructor Create; reintroduce;
              procedure Clear;
              function Find(const aKey:TpvUInt64):TpvInt32;
              procedure Add(const aKey:TpvUInt64;const aValue:TpvInt32);
            end;

            // The new storeys of a marked texel until ApplyTopology
            TPendingTexel=record
             Index:TpvInt32;
             Area:TpvInt64;
             Layers:TLayers;
             CountLayers:TpvInt32;
            end;
            PPendingTexel=^TPendingTexel;
            TPendingTexels=array of TPendingTexel;

      private
       fResolution:TpvInt32;
       fParameters:TParameters;
       fTexels:TTexels;
       fCountTexels:TpvInt32;
       fTexelTable:TIndexTable;
       fStoreys:TStoreys;
       fCountStoreys:TpvInt32;
       fEdges:TEdges;
       fCountEdges:TpvInt32;
       fAdjacency:TInt32Array;
       fBoundAmounts:TBoundAmounts;
       fCountBoundAmounts:TpvInt32;
       fFalls:TFalls;
       fCountFalls:TpvInt32;
       fPumps:TPumps;
       fCountPumps:TpvInt32;
       // Water under way of loaded pumps that are not registered yet, by their intake and outlet
       fPendingTransits:TPumps;
       fCountPendingTransits:TpvInt32;
       fPending:TPendingTexels;
       fCountPending:TpvInt32;
       fPendingTable:TIndexTable;
       fSteps:TpvUInt64;
       fTopologyRevision:TpvUInt64;
       // What the last step needed: Jacobi iterations in all, rounds, and the largest error of a head that was left
       fLastIterations:TpvInt32;
       fLastRounds:TpvInt32;
       fLastResidual:TpvInt64;
       // Scratch of the step
       fHeads:TInt64Array;
       fOldPressurized:TBooleanArray;
       fOutflows:TInt64Array;
       fSolveIndex:TInt32Array;
       fSolveStoreys:TInt32Array;
       fSolveDiagonal:TInt64Array;
       fSolveConstant:TInt64Array;
       fSolveCurrent:TInt64Array;
       //fSolveNext:TInt64Array;
       fSolveStorage:TInt64Array;
       fSolveRest:TInt64Array;
       fSolveCeiling:TInt64Array;
       fSolveCoupling:TInt64Array;
       fSolveDirection:TInt64Array;
       fSolveResidual:TInt64Array;
       fSolveCoefficients:TInt64Array;
       fSolveMomentum:TInt64Array;
       fSolveCycle:TpvInt32;
       fSolveIterations:TpvInt32;
       // The components of the solve (their solve indices in ascending order, one after the other) and the levels of
       // the multigrid of the component in work
       fComponentFirst:TInt32Array;
       fComponentNodes:TInt32Array;
       fCountComponents:TpvInt32;
       fComponentParents:TInt32Array;
       fLevels:TSolveLevels;
       fCountLevels:TpvInt32;
       fPairs:TInt64Array;
       // The work of the last step: updates of a node by a smoothing step summed over all levels, and the smoothing
       // steps of all levels (each a pass over its level), and the most levels of a component
       fLastWork:TpvInt64;
       fLastSweeps:TpvInt64;
       fLastLevels:TpvInt32;
       fKinds:TEdgeKinds;
       fClamped:TBooleanArray;
       // A fixed flow if clamped, otherwise a signed correction to the uncut flow (zero on an unconstrained edge).
       fClampValue:TInt64Array;
       //fClampDirection:TInt32Array;
       fFreeAB:TInt64Array;
       fFreeBA:TInt64Array;
       fDesired:TInt64Array;
       // The most passes of the active set and the largest difference between a booked and a solved head of the last
       // step
       fLastPasses:TpvInt32;
       fLastHeadMismatch:TpvInt64;
       function FindTexelSlot(const aIndex:TpvInt32):TpvInt32;
       function NeighborIndex(const aX,aY,aSide:TpvInt32):TpvInt32;
       procedure BuildEdges;
       procedure AddEdges(const aTexel,aSide,aOther:TpvInt32);
       function EdgeConductance(const aTexel,aSide:TpvInt32;const aLow,aHigh:TpvInt32):TpvInt64;
       function OverLip(const aStorey:TpvInt32;const aLow:TpvInt32):TpvInt64;
       function FreeFlow(const aHeadFrom,aHeadTo,aLow:TpvInt64;const aConductance,aOldFlow:TpvInt64):TpvInt64;
       procedure RunPumps;
       function BoundTarget(const aBound:PBoundAmount):TpvInt32;
       procedure ReleaseBoundAmounts;
       function FindStoreyAt(const aTexelIndex,aBottom:TpvInt32):TpvInt32;
       function TexelArea(const aTexelIndex:TpvInt32):TpvInt64;
       function EdgeFlowOut(const aEdge:PEdge;const aStorey:TpvInt32):TpvInt64;
       procedure BuildPressureSystem(const aCountSolve:TpvInt32);
       //procedure PreparePressureCycle(const aCountSolve:TpvInt32);
       function PressureResidual(const aSolveIndex:TpvInt32):TpvInt64;
       //procedure SolvePressure(const aCountSolve:TpvInt32);
       procedure SolvePressure(const aCountSolve:TpvInt32;const aRefine:TBooleanArray);
       procedure FindPressureComponents(const aCountSolve:TpvInt32);
       //class procedure ChebyshevCoefficients(const aLower,aUpper:TpvDouble;const aSteps:TpvInt32;var aMomentum,aCoefficients:TInt64Array); static;
       //class function ChebyshevSteps(const aLower,aUpper:TpvDouble):TpvInt32; static;
       class procedure ChebyshevCoefficients(const aLower,aUpper:TpvInt64;const aSteps:TpvInt32;var aMomentum,aCoefficients:TInt64Array); static;
       class function ChebyshevSteps(const aLower,aUpper:TpvInt64):TpvInt32; static;
       function ComponentError(const aComponent:TpvInt32):TpvInt64;
       //procedure SolveComponentChebyshev(const aComponent:TpvInt32);
       procedure SolveComponentChebyshev(const aComponent:TpvInt32;const aTolerance:TpvInt64);
       procedure BuildLevels(const aComponent:TpvInt32);
       function LevelResidual(const aLevel,aIndex:TpvInt32):TpvInt64;
       procedure SmoothLevel(const aLevel,aSteps:TpvInt32;const aMomentum,aCoefficients:TInt64Array);
       procedure CycleLevel(const aLevel:TpvInt32);
       //procedure SolveComponentMultigrid(const aComponent:TpvInt32);
       procedure SolveComponentMultigrid(const aComponent:TpvInt32;const aTolerance:TpvInt64);
      public
       class function DivideFloor(const aDividend,aDivisor:TpvInt64):TpvInt64; static;
       class function DivideRound(const aDividend,aDivisor:TpvInt64):TpvInt64; static;
       class function DivideTowardZero(const aDividend,aDivisor:TpvInt64):TpvInt64; static;
       class function ScaleDown(const aValue:TpvInt64):TpvInt64; static;
      public
       constructor Create(const aResolution:TpvInt32); reintroduce;
       destructor Destroy; override;
       class function DefaultParameters:TParameters; static;
       class function ParametersFrom(const aGravity,aCrossSectionalPipeArea,aCompensationFactor,aTimeStep,
                                     aPipeLengthSquared,aStrength,aAttenuation,aLevelHeight:TpvDouble):TParameters; static;
       class function EncodeValue(const aValue:TpvFloat):TpvInt32; static;
       class function CrossingFraction(const aFirst,aSecond:TpvInt32):TpvInt32; static;
       class function IntervalsOfValues(const aValues:array of TpvFloat;const aCount:TpvInt32;out aIntervals:TIntervals):TpvInt32; static;
       class function UnitsPerBound(const aLevelHeight:TpvDouble):TpvInt32; static;
       class function LayersOfIntervals(const aIntervals:TIntervals;const aCount:TpvInt32;out aLayers:TLayers;const aUnitsPerBound:TpvInt32=HeightUnitsPerBound):TpvInt32; static;
       class function AmountOfColumn(const aColumn,aArea:TpvInt64):TpvInt64; static; inline;
       class function ColumnOfAmount(const aAmount,aArea:TpvInt64):TpvInt64; static; inline;
       procedure Clear;
       // The topology: changed texels marked with their new storeys, then taken over together (see the unit comment)
       procedure MarkTexel(const aX,aY:TpvInt32;const aLayers:array of TLayer;const aCount:TpvInt32;const aArea:TpvInt64=AreaOne);
       procedure RemoveTexel(const aX,aY:TpvInt32);
       function ApplyTopology:TpvInt64;
       procedure SetSideConductance(const aX,aY,aSide:TpvInt32;const aConductance:TpvInt64);
       // The water
       function TexelSlot(const aX,aY:TpvInt32):TpvInt32;
       function StoreyOf(const aX,aY,aOrdinal:TpvInt32):TpvInt32;
       function StoreyAtHeight(const aX,aY,aHeight:TpvInt32):TpvInt32;
       procedure AddAmount(const aStorey:TpvInt32;const aAmount:TpvInt64);
       procedure SetAmount(const aStorey:TpvInt32;const aAmount:TpvInt64);
       // The driving head of a storey for the next step (see TStorey.Rise)
       procedure SetRise(const aStorey:TpvInt32;const aRise:TpvInt64);
       procedure SetPressurized(const aStorey:TpvInt32;const aPressurized:Boolean);
       function StoreyColumn(const aStorey:TpvInt32):TpvInt64;
       function StoreyHead(const aStorey:TpvInt32;const aPressurized:Boolean):TpvInt64; overload;
       function StoreyHead(const aStorey:TpvInt32):TpvInt64; overload;
       function HeadOfAmount(const aStorey:TpvInt32;const aAmount:TpvInt64;const aPressurized:Boolean):TpvInt64;
       function StoreyLevel(const aStorey:TpvInt32):TpvInt64;
       function StoreyFull(const aStorey:TpvInt32):Boolean;
       function StoreyCapacity(const aStorey:TpvInt32):TpvInt64;
       procedure Step;
       function TotalAmount:TpvInt64;
       function BoundTotal:TpvInt64;
       function TransitTotal:TpvInt64;
       // The basins: storeys connected by edges, as one number per storey, and their count
       function Basins(out aBasinOfStorey:TInt32Array):TpvInt32;
       // The root of aIndex in a union find whose parents only decrease, walked as the step shaders walk it
       // (wsBasin, wpRoot): at most aCount links, a parent out of range or a longer path sets aFault and ends
       // the walk at the storey it reached, see WS_GUARD_FAULT
       class function GuardedRoot(const aParents:TInt32Array;const aIndex,aCount:TpvInt32;out aFault:Boolean):TpvInt32; static;
       // Pumps
       function AddPump(const aIntakeX,aIntakeY,aIntakeBottom,aOutletX,aOutletY,aOutletBottom:TpvInt32;const aRate:TpvInt64):TpvInt32;
       procedure SetPumpActive(const aPump:TpvInt32;const aActive:Boolean);
       // Saving and loading the water of the storeys (wet storeys, bound water, water under way in pumps); loading
       // onto storeys of other boundaries books it over as a change of the ground does
       procedure SaveToStream(const aStream:TStream);
       procedure LoadFromStream(const aStream:TStream);
       function HasWater:Boolean;
       // The figures of the topology and of its water as lines of text (storeys per texel, edges per storey and per
       // side, connected closed storeys, groups of aGroupSize² texels with their block sizes as the GPU keeps them),
       // the dry geometry and the water apart
       function Histogram(const aGroupSize:TpvInt32=8):TpvUTF8String;
      public
       property Resolution:TpvInt32 read fResolution;
       property Parameters:TParameters read fParameters write fParameters;
       property CountTexels:TpvInt32 read fCountTexels;
       property Texels:TTexels read fTexels;
       property CountStoreys:TpvInt32 read fCountStoreys;
       property Storeys:TStoreys read fStoreys;
       property CountEdges:TpvInt32 read fCountEdges;
       property Edges:TEdges read fEdges;
       property Adjacency:TInt32Array read fAdjacency;
       property CountBoundAmounts:TpvInt32 read fCountBoundAmounts;
       property BoundAmounts:TBoundAmounts read fBoundAmounts;
       property CountFalls:TpvInt32 read fCountFalls;
       property Falls:TFalls read fFalls;
       property CountPumps:TpvInt32 read fCountPumps;
       property Pumps:TPumps read fPumps;
       property Steps:TpvUInt64 read fSteps;
       property TopologyRevision:TpvUInt64 read fTopologyRevision;
       property LastIterations:TpvInt32 read fLastIterations;
       property LastRounds:TpvInt32 read fLastRounds;
       property LastResidual:TpvInt64 read fLastResidual;
       property LastPasses:TpvInt32 read fLastPasses;
       property LastHeadMismatch:TpvInt64 read fLastHeadMismatch;
       property LastWork:TpvInt64 read fLastWork;
       property LastSweeps:TpvInt64 read fLastSweeps;
       property LastLevels:TpvInt32 read fLastLevels;
     end;

     { TpvScene3DPlanetWaterStoreysReference }

     // The same model as TpvScene3DPlanetWaterStoreys in double precision without any quantization, on its storeys and
     // edges (taken as they are when created, and again with Synchronize after a change of the ground): the reference
     // for the levels at rest, the fill times and the balance, against which the integers must not drift
     TpvScene3DPlanetWaterStoreysReference=class
      public
       type TDoubles=array of TpvDouble;
            TBooleans=array of Boolean;
      private
       fWater:TpvScene3DPlanetWaterStoreys;
       fAmounts:TDoubles;
       fRise:TDoubles;
       fBoundAmounts:TDoubles;
       fBoundTargets:TpvScene3DPlanetWaterStoreys.TInt32Array;
       fPressurized:TBooleans;
       fWarm:TDoubles;
       fWarmValid:TBooleans;
       fFlowAB:TDoubles;
       fFlowBA:TDoubles;
       fTransferAB:TDoubles;
       fTransferBA:TDoubles;
       fHeads:TDoubles;
       fOldPressurized:TBooleans;
       fOutflows:TDoubles;
       function Column(const aStorey:TpvInt32):TpvDouble;
       function OverLip(const aStorey:TpvInt32;const aLow:TpvDouble):TpvDouble;
      public
       constructor Create(const aWater:TpvScene3DPlanetWaterStoreys); reintroduce;
       procedure Synchronize;
       function Head(const aStorey:TpvInt32;const aPressurized:Boolean):TpvDouble; overload;
       function Head(const aStorey:TpvInt32):TpvDouble; overload;
       function Level(const aStorey:TpvInt32):TpvDouble;
       function Full(const aStorey:TpvInt32):Boolean;
       function TotalAmount:TpvDouble;
       function BoundTotal:TpvDouble;
       procedure Step;
       property Amounts:TDoubles read fAmounts;
       property Pressurized:TBooleans read fPressurized;
     end;

     { TpvScene3DPlanetWaterStoreysExtraction }

     // The storeys of the water texels from the volume, in single precision step by step as the GPU computes them (see
     // the unit comment); the ground of a column without a page from OnGroundHeight (single precision, as the GPU
     // composes it from the height map), the ground of the volume data where that is not set
     TpvScene3DPlanetWaterStoreysExtraction=class
      public
       type TGroundHeightEvent=function(const aColumnX,aColumnY:TpvInt32):TpvFloat of object;
            TValues=array of TpvFloat;
      private
       fData:TpvScene3DPlanetVolumeData;
       fWaterResolution:TpvInt32;
       fOnGroundHeight:TGroundHeightEvent;
       fColumnValues:array[0..3] of TValues;
       fProfile:TValues;
       function GroundHeight(const aColumnX,aColumnY,aLevel:TpvInt32):TpvFloat;
      public
       constructor Create(const aData:TpvScene3DPlanetVolumeData;const aWaterResolution:TpvInt32); reintroduce;
       destructor Destroy; override;
       class function GroundOfHeightMap(const aBottomRadius,aTopRadius,aValue:TpvFloat):TpvFloat; static;
       function SampleValue(const aColumnX,aColumnY,aLevel:TpvInt32;out aSpecial:Boolean):TpvFloat;
       function ColumnValues(const aColumnX,aColumnY:TpvInt32;var aValues:TValues):Boolean;
       function TexelColumns(const aX,aY:TpvInt32;out aColumnsX,aColumnsY:array of TpvInt32):TpvInt32;
       function ExtractTexel(const aX,aY:TpvInt32;out aIntervals:TpvScene3DPlanetWaterStoreys.TIntervals;out aSmooth:Boolean):TpvInt32;
       property WaterResolution:TpvInt32 read fWaterResolution;
       property OnGroundHeight:TGroundHeightEvent read fOnGroundHeight write fOnGroundHeight;
     end;

implementation

uses PasVulkan.Scene3D.Planet.VolumeArithmetic;

type // A wide sum of terms of at most 2^62 in magnitude: High*2^62+Low with 0<=Low<2^62, every step within 63 bits
     TWideSum=record
      High:TpvInt64;
      Low:TpvInt64;
     end;

const WideBase=TpvInt64(4611686018427387904);

procedure WideClear(out aSum:TWideSum);
begin
 aSum.High:=0;
 aSum.Low:=0;
end;

// Adds a term of at most 2^62 in magnitude (Low plus it stays within 63 bits, the carry is -1, 0 or 1)
procedure WideAdd(var aSum:TWideSum;const aValue:TpvInt64);
var Carry:TpvInt64;
begin
 aSum.Low:=aSum.Low+aValue;
 if aSum.Low<0 then begin
  Carry:=-1;
 end else if aSum.Low>=WideBase then begin
  Carry:=1;
 end else begin
  Carry:=0;
 end;
 aSum.Low:=aSum.Low-(Carry*WideBase);
 inc(aSum.High,Carry);
end;

// Whether a wide sum lies within [-2^62, 2^62)
function WideFits(const aSum:TWideSum):Boolean;
begin
 result:=(aSum.High=0) or (aSum.High=-1);
end;

// A wide sum as a value within [-2^62, 2^62), saturated beyond
function WideValue(const aSum:TWideSum):TpvInt64;
begin
 if aSum.High>0 then begin
  result:=WideBase-1;
 end else if aSum.High<(-1) then begin
  result:=-WideBase;
 end else if aSum.High=(-1) then begin
  result:=aSum.Low-WideBase;
 end else begin
  result:=aSum.Low;
 end;
end;

const StreamSignature:array[0..3] of AnsiChar=('V','L','W','T');
      StreamVersion=2;

{ TpvScene3DPlanetWaterStoreys.TIndexTable }

constructor TpvScene3DPlanetWaterStoreys.TIndexTable.Create;
begin
 inherited Create;
 Clear;
end;

procedure TpvScene3DPlanetWaterStoreys.TIndexTable.Clear;
begin
 fKeys:=nil;
 fValues:=nil;
 fUsed:=0;
 fMask:=-1;
end;

procedure TpvScene3DPlanetWaterStoreys.TIndexTable.Grow;
var OldKeys:TKeys;
    OldValues:TInt32Array;
    Index,Size:TpvInt32;
begin
 OldKeys:=fKeys;
 OldValues:=fValues;
 if fMask<0 then begin
  Size:=64;
 end else begin
  Size:=(fMask+1)*2;
 end;
 fKeys:=nil;
 fValues:=nil;
 SetLength(fKeys,Size);
 SetLength(fValues,Size);
 for Index:=0 to Size-1 do begin
  fValues[Index]:=-1;
 end;
 fMask:=Size-1;
 fUsed:=0;
 for Index:=0 to length(OldValues)-1 do begin
  if OldValues[Index]>=0 then begin
   Add(OldKeys[Index],OldValues[Index]);
  end;
 end;
end;

function TpvScene3DPlanetWaterStoreys.TIndexTable.Find(const aKey:TpvUInt64):TpvInt32;
var Index:TpvInt32;
begin
 result:=-1;
 if fMask<0 then begin
  exit;
 end;
 Index:=TpvInt32(((aKey*TpvUInt64($9e3779b97f4a7c15)) shr 32) and TpvUInt64(fMask));
 while fValues[Index]>=0 do begin
  if fKeys[Index]=aKey then begin
   result:=fValues[Index];
   exit;
  end;
  Index:=(Index+1) and fMask;
 end;
end;

// Adds a key that is not in the table yet
procedure TpvScene3DPlanetWaterStoreys.TIndexTable.Add(const aKey:TpvUInt64;const aValue:TpvInt32);
var Index:TpvInt32;
begin
 if (fUsed*2)>=(fMask+1) then begin
  Grow;
 end;
 Index:=TpvInt32(((aKey*TpvUInt64($9e3779b97f4a7c15)) shr 32) and TpvUInt64(fMask));
 while fValues[Index]>=0 do begin
  Index:=(Index+1) and fMask;
 end;
 fKeys[Index]:=aKey;
 fValues[Index]:=aValue;
 inc(fUsed);
end;

{ TpvScene3DPlanetWaterStoreys }

constructor TpvScene3DPlanetWaterStoreys.Create(const aResolution:TpvInt32);
begin
 inherited Create;
 if aResolution<2 then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water map resolution too small');
 end;
 fResolution:=aResolution;
 fParameters:=DefaultParameters;
 fTexelTable:=TIndexTable.Create;
 fPendingTable:=TIndexTable.Create;
 Clear;
end;

destructor TpvScene3DPlanetWaterStoreys.Destroy;
begin
 FreeAndNil(fPendingTable);
 FreeAndNil(fTexelTable);
 inherited Destroy;
end;

// The parameters of the surface water of a planet at 60 steps per second (see ParametersFrom) with the slot of a
// hundredth, an opening of a quarter of a meter conducting fully, the vacuum head of ten meters and falls from a
// quarter of a meter, for levels of a 16th of a meter
class function TpvScene3DPlanetWaterStoreys.DefaultParameters:TParameters;
begin
 result:=ParametersFrom(9.81,1.0,60.0,1.0/60.0,1.0,1.0,0.98,0.0625);
end;

// The parameters from those of the surface water (gravity, cross sectional pipe area, compensation factor, time
// step, squared pipe length, strength and attenuation per step) and the height of a level in meters
class function TpvScene3DPlanetWaterStoreys.ParametersFrom(const aGravity,aCrossSectionalPipeArea,aCompensationFactor,aTimeStep,
                                                          aPipeLengthSquared,aStrength,aAttenuation,aLevelHeight:TpvDouble):TParameters;
begin
 result.KappaInverse:=100;
 // The flow of a head difference of a meter over a step, times the step over the squared pipe length (the column it
 // moves per step), per height unit both: a ratio
 result.Conductance:=Round(((((aGravity*aCrossSectionalPipeArea)*aCompensationFactor)*aTimeStep)*aTimeStep/aPipeLengthSquared)*FixedOne);
 result.Strength:=Round(aStrength*FixedOne);
 result.Attenuation:=Round(aAttenuation*FixedOne);
 // Full sections conduct ten times as much with a memory of three quarters (forty times as much at rest), so that a
 // long tunnel fills in the time of the game without a water hammer far beyond the head that drives it
 result.PressureConductanceFactor:=10;
 result.PressureAttenuation:=Round(0.75*FixedOne);
 result.ReferenceOpening:=Round(0.25*UnitsPerMeter);
 result.Iterations:=20000;
 result.Tolerance:=Round(0.0005*UnitsPerMeter);
 result.VacuumHead:=Round(10.0*UnitsPerMeter);
 result.FallThreshold:=Round(0.25*UnitsPerMeter);
 result.Solver:=SolverMultigrid;
 //result.SmoothingSteps:=3;
 result.SmoothingSteps:=2;
end;

// A value of the field in whole units of a 64000th of a meter, rounded half up, in single precision step by step
class function TpvScene3DPlanetWaterStoreys.EncodeValue(const aValue:TpvFloat):TpvInt32;
var Scaled:TpvFloat;
begin
 Scaled:=aValue*TpvFloat(EncodeScale);
 Scaled:=Scaled+TpvFloat(0.5);
 result:=Floor(Scaled);
end;

// Where the sign changes between two levels, in a 64th of a level from the first: proportional to the magnitude of
// the first value, from both in whole units, of different signs, never zero (see EncodeValue)
class function TpvScene3DPlanetWaterStoreys.CrossingFraction(const aFirst,aSecond:TpvInt32):TpvInt32;
var First,Second:TpvInt64;
begin
 First:=abs(TpvInt64(aFirst));
 Second:=abs(TpvInt64(aSecond));
 result:=TpvInt32((First*BoundSubSteps) div (First+Second));
 if result>(BoundSubSteps-1) then begin
  result:=BoundSubSteps-1;
 end;
end;

// The storeys of a column of values from the lowest level (always earth) to the highest (always air): every run of
// levels with a value greater than zero, its boundaries at the crossings; their count
class function TpvScene3DPlanetWaterStoreys.IntervalsOfValues(const aValues:array of TpvFloat;const aCount:TpvInt32;out aIntervals:TIntervals):TpvInt32;
var Level:TpvInt32;
    InAir:Boolean;
    Bottom:TpvUInt32;
begin
 aIntervals:=nil;
 result:=0;
 InAir:=false;
 Bottom:=0;
 for Level:=0 to aCount-1 do begin
  if aValues[Level]>0.0 then begin
   if not InAir then begin
    if Level=0 then begin
     Bottom:=0;
    end else begin
     Bottom:=TpvUInt32(((Level-1)*BoundSubSteps)+CrossingFraction(EncodeValue(aValues[Level-1]),EncodeValue(aValues[Level])));
    end;
    InAir:=true;
   end;
  end else begin
   if InAir then begin
    if length(aIntervals)<=result then begin
     SetLength(aIntervals,(result*2)+4);
    end;
    aIntervals[result].Bottom:=Bottom;
    aIntervals[result].Ceiling:=TpvUInt32(((Level-1)*BoundSubSteps)+CrossingFraction(EncodeValue(aValues[Level-1]),EncodeValue(aValues[Level])));
    inc(result);
    InAir:=false;
   end;
  end;
 end;
 if InAir then begin
  if length(aIntervals)<=result then begin
   SetLength(aIntervals,result+1);
  end;
  aIntervals[result].Bottom:=Bottom;
  aIntervals[result].Ceiling:=BoundOpen;
  inc(result);
 end;
end;

// The height units of a boundary unit (a 64th of a level) for levels of a height in meters, exact for the grids of
// the planets (a 16th and an 8th of a meter: 1024 and 2048)
class function TpvScene3DPlanetWaterStoreys.UnitsPerBound(const aLevelHeight:TpvDouble):TpvInt32;
begin
 result:=Round((aLevelHeight*UnitsPerMeter)/BoundSubSteps);
end;

// Storeys in boundary units as storeys in height units, a boundary unit aUnitsPerBound height units
class function TpvScene3DPlanetWaterStoreys.LayersOfIntervals(const aIntervals:TIntervals;const aCount:TpvInt32;out aLayers:TLayers;const aUnitsPerBound:TpvInt32):TpvInt32;
var Index:TpvInt32;
begin
 aLayers:=nil;
 SetLength(aLayers,aCount);
 for Index:=0 to aCount-1 do begin
  aLayers[Index].Bottom:=TpvInt32(aIntervals[Index].Bottom)*aUnitsPerBound;
  if aIntervals[Index].Ceiling=BoundOpen then begin
   aLayers[Index].Ceiling:=HeightOpen;
  end else begin
   aLayers[Index].Ceiling:=TpvInt32(aIntervals[Index].Ceiling)*aUnitsPerBound;
  end;
 end;
 result:=aCount;
end;

// The amount of a column over a relative area, and the column of an amount, both rounded down
class function TpvScene3DPlanetWaterStoreys.AmountOfColumn(const aColumn,aArea:TpvInt64):TpvInt64;
begin
 result:=(aColumn*aArea) div AreaOne;
end;

class function TpvScene3DPlanetWaterStoreys.ColumnOfAmount(const aAmount,aArea:TpvInt64):TpvInt64;
begin
 result:=(aAmount*AreaOne) div aArea;
end;

procedure TpvScene3DPlanetWaterStoreys.Clear;
begin
 fTexels:=nil;
 fCountTexels:=0;
 fTexelTable.Clear;
 fStoreys:=nil;
 fCountStoreys:=0;
 fEdges:=nil;
 fCountEdges:=0;
 fAdjacency:=nil;
 fBoundAmounts:=nil;
 fCountBoundAmounts:=0;
 fFalls:=nil;
 fCountFalls:=0;
 fPumps:=nil;
 fCountPumps:=0;
 fPendingTransits:=nil;
 fCountPendingTransits:=0;
 fPending:=nil;
 fCountPending:=0;
 fPendingTable.Clear;
 fSteps:=0;
 inc(fTopologyRevision);
end;

function TpvScene3DPlanetWaterStoreys.FindTexelSlot(const aIndex:TpvInt32):TpvInt32;
begin
 result:=fTexelTable.Find(TpvUInt64(TpvUInt32(aIndex)));
end;

// The linear index of the neighbor of a texel on a side (+x, +y, -x, -y), across the folds of the map
function TpvScene3DPlanetWaterStoreys.NeighborIndex(const aX,aY,aSide:TpvInt32):TpvInt32;
const OffsetsX:array[0..3] of TpvInt32=(1,0,-1,0);
      OffsetsY:array[0..3] of TpvInt32=(0,1,0,-1);
var X,Y:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX+OffsetsX[aSide],aY+OffsetsY[aSide],fResolution,X,Y);
 result:=(Y*fResolution)+X;
end;

function TpvScene3DPlanetWaterStoreys.TexelSlot(const aX,aY:TpvInt32):TpvInt32;
var X,Y:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fResolution,X,Y);
 result:=FindTexelSlot((Y*fResolution)+X);
end;

// The storey of a texel by its ordinal from the bottom, -1 for none
function TpvScene3DPlanetWaterStoreys.StoreyOf(const aX,aY,aOrdinal:TpvInt32):TpvInt32;
var Slot:TpvInt32;
begin
 result:=-1;
 Slot:=TexelSlot(aX,aY);
 if (Slot>=0) and (aOrdinal>=0) and (aOrdinal<fTexels[Slot].CountStoreys) then begin
  result:=fTexels[Slot].FirstStorey+aOrdinal;
 end;
end;

// The storey of a texel whose air space holds a height, -1 for none (in earth)
function TpvScene3DPlanetWaterStoreys.StoreyAtHeight(const aX,aY,aHeight:TpvInt32):TpvInt32;
var Slot,Index:TpvInt32;
    Storey:PStorey;
begin
 result:=-1;
 Slot:=TexelSlot(aX,aY);
 if Slot>=0 then begin
  for Index:=fTexels[Slot].FirstStorey to (fTexels[Slot].FirstStorey+fTexels[Slot].CountStoreys)-1 do begin
   Storey:=@fStoreys[Index];
   if (aHeight>=Storey^.Bottom) and (aHeight<Storey^.Ceiling) then begin
    result:=Index;
    exit;
   end;
  end;
 end;
end;

function TpvScene3DPlanetWaterStoreys.FindStoreyAt(const aTexelIndex,aBottom:TpvInt32):TpvInt32;
var Slot,Index:TpvInt32;
begin
 result:=-1;
 Slot:=FindTexelSlot(aTexelIndex);
 if Slot>=0 then begin
  for Index:=fTexels[Slot].FirstStorey to (fTexels[Slot].FirstStorey+fTexels[Slot].CountStoreys)-1 do begin
   if (aBottom>=fStoreys[Index].Bottom) and (aBottom<fStoreys[Index].Ceiling) then begin
    result:=Index;
    exit;
   end;
  end;
 end;
end;

// The relative area of a texel by its linear index, that of reference where it has no storeys
function TpvScene3DPlanetWaterStoreys.TexelArea(const aTexelIndex:TpvInt32):TpvInt64;
var Slot:TpvInt32;
begin
 Slot:=FindTexelSlot(aTexelIndex);
 if Slot>=0 then begin
  result:=fTexels[Slot].Area;
 end else begin
  result:=AreaOne;
 end;
end;

// Marks a texel with its new storeys (sorted from the bottom up, not overlapping) and its relative area, taken over by
// ApplyTopology; a texel marked twice takes the last storeys
procedure TpvScene3DPlanetWaterStoreys.MarkTexel(const aX,aY:TpvInt32;const aLayers:array of TLayer;const aCount:TpvInt32;const aArea:TpvInt64);
var X,Y,Index,Slot,LayerIndex:TpvInt32;
    Pending:PPendingTexel;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fResolution,X,Y);
 Index:=(Y*fResolution)+X;
 for LayerIndex:=0 to aCount-1 do begin
  if (aLayers[LayerIndex].Ceiling<=aLayers[LayerIndex].Bottom) or
     ((LayerIndex>0) and (aLayers[LayerIndex].Bottom<aLayers[LayerIndex-1].Ceiling)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Storeys not sorted or empty');
  end;
 end;
 if aArea<=0 then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Texel area not positive');
 end;
 Slot:=fPendingTable.Find(TpvUInt64(TpvUInt32(Index)));
 if Slot<0 then begin
  Slot:=fCountPending;
  if length(fPending)<=fCountPending then begin
   SetLength(fPending,(fCountPending*2)+16);
  end;
  inc(fCountPending);
  fPendingTable.Add(TpvUInt64(TpvUInt32(Index)),Slot);
 end;
 Pending:=@fPending[Slot];
 Pending^.Index:=Index;
 Pending^.Area:=aArea;
 Pending^.CountLayers:=aCount;
 Pending^.Layers:=nil;
 SetLength(Pending^.Layers,aCount);
 for LayerIndex:=0 to aCount-1 do begin
  Pending^.Layers[LayerIndex]:=aLayers[LayerIndex];
 end;
end;

// Marks a texel to be taken out (no storeys at all), its water booked over as for any change
procedure TpvScene3DPlanetWaterStoreys.RemoveTexel(const aX,aY:TpvInt32);
var Layers:array of TLayer;
begin
 Layers:=nil;
 MarkTexel(aX,aY,Layers,0,AreaOne);
end;

procedure TpvScene3DPlanetWaterStoreys.SetSideConductance(const aX,aY,aSide:TpvInt32;const aConductance:TpvInt64);
var Slot:TpvInt32;
begin
 Slot:=TexelSlot(aX,aY);
 if (Slot>=0) and (aSide>=0) and (aSide<=3) then begin
  fTexels[Slot].SideConductance[aSide]:=aConductance;
  BuildEdges;
 end;
end;

// The conductance of an edge on a side of its owner: the full one from the reference opening on, proportionally less
// below, times the factor of the side
function TpvScene3DPlanetWaterStoreys.EdgeConductance(const aTexel,aSide:TpvInt32;const aLow,aHigh:TpvInt32):TpvInt64;
var Opening:TpvInt64;
begin
 Opening:=TpvInt64(aHigh)-TpvInt64(aLow);
 if Opening>=fParameters.ReferenceOpening then begin
  result:=fParameters.Conductance;
 end else begin
  result:=(fParameters.Conductance*Opening) div fParameters.ReferenceOpening;
 end;
 result:=(result*fTexels[aTexel].SideConductance[aSide]) div FixedOne;
end;

// The edges between the storeys of a texel and those of its neighbor on a side: every overlap of their air spaces,
// found with two pointers over both sorted lists
procedure TpvScene3DPlanetWaterStoreys.AddEdges(const aTexel,aSide,aOther:TpvInt32);
var IndexA,IndexB,EndA,EndB,Low,High:TpvInt32;
    StoreyA,StoreyB:PStorey;
    Edge:PEdge;
begin
 IndexA:=fTexels[aTexel].FirstStorey;
 EndA:=IndexA+fTexels[aTexel].CountStoreys;
 IndexB:=fTexels[aOther].FirstStorey;
 EndB:=IndexB+fTexels[aOther].CountStoreys;
 while (IndexA<EndA) and (IndexB<EndB) do begin
  StoreyA:=@fStoreys[IndexA];
  StoreyB:=@fStoreys[IndexB];
  Low:=Max(StoreyA^.Bottom,StoreyB^.Bottom);
  High:=Min(StoreyA^.Ceiling,StoreyB^.Ceiling);
  if High>Low then begin
   if length(fEdges)<=fCountEdges then begin
    SetLength(fEdges,(fCountEdges*2)+64);
   end;
   Edge:=@fEdges[fCountEdges];
   inc(fCountEdges);
   FillChar(Edge^,SizeOf(TEdge),#0);
   Edge^.StoreyA:=IndexA;
   Edge^.StoreyB:=IndexB;
   Edge^.Side:=aSide;
   Edge^.Low:=Low;
   Edge^.High:=High;
   Edge^.Conductance:=EdgeConductance(aTexel,aSide,Low,High);
   Edge^.Kind:=TEdgeKind.Free;
  end;
  if StoreyA^.Ceiling<StoreyB^.Ceiling then begin
   inc(IndexA);
  end else if StoreyB^.Ceiling<StoreyA^.Ceiling then begin
   inc(IndexB);
  end else begin
   inc(IndexA);
   inc(IndexB);
  end;
 end;
end;

// All edges anew from the storeys, and the adjacency list of the storeys; the owner of a side is the texel of the
// lower index, a neighbor met over two sides counts once
procedure TpvScene3DPlanetWaterStoreys.BuildEdges;
var TexelIndex,Side,OtherSide,Other,OtherSlot,EdgeIndex,StoreyIndex,Position:TpvInt32;
    Texel:PTexel;
    Neighbors:array[0..3] of TpvInt32;
    Known:Boolean;
    Counts:TInt32Array;
begin
 fCountEdges:=0;
 for TexelIndex:=0 to fCountTexels-1 do begin
  Texel:=@fTexels[TexelIndex];
  for Side:=0 to 3 do begin
   Neighbors[Side]:=NeighborIndex(Texel^.X,Texel^.Y,Side);
  end;
  for Side:=0 to 3 do begin
   Other:=Neighbors[Side];
   if Other<=Texel^.Index then begin
    continue;
   end;
   Known:=false;
   for OtherSide:=0 to Side-1 do begin
    if Neighbors[OtherSide]=Other then begin
     Known:=true;
     break;
    end;
   end;
   if Known then begin
    continue;
   end;
   OtherSlot:=FindTexelSlot(Other);
   if OtherSlot>=0 then begin
    AddEdges(TexelIndex,Side,OtherSlot);
   end;
  end;
 end;

 // The adjacency list: the edges of each storey in the order of the edges
 Counts:=nil;
 SetLength(Counts,fCountStoreys+1);
 for StoreyIndex:=0 to fCountStoreys do begin
  Counts[StoreyIndex]:=0;
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  inc(Counts[fEdges[EdgeIndex].StoreyA]);
  inc(Counts[fEdges[EdgeIndex].StoreyB]);
 end;
 Position:=0;
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  fStoreys[StoreyIndex].FirstEdge:=Position;
  fStoreys[StoreyIndex].CountEdges:=0;
  inc(Position,Counts[StoreyIndex]);
 end;
 fAdjacency:=nil;
 SetLength(fAdjacency,Position);
 for EdgeIndex:=0 to fCountEdges-1 do begin
  StoreyIndex:=fEdges[EdgeIndex].StoreyA;
  fAdjacency[fStoreys[StoreyIndex].FirstEdge+fStoreys[StoreyIndex].CountEdges]:=EdgeIndex;
  inc(fStoreys[StoreyIndex].CountEdges);
  StoreyIndex:=fEdges[EdgeIndex].StoreyB;
  fAdjacency[fStoreys[StoreyIndex].FirstEdge+fStoreys[StoreyIndex].CountEdges]:=EdgeIndex;
  inc(fStoreys[StoreyIndex].CountEdges);
 end;
end;

// Takes over the marked texels: books the water of their old storeys over into the new ones (see the unit comment),
// builds the edges anew (the memory of every edge at a marked texel cleared, every other one kept) and returns the
// change of the bound water (positive where water was bound, negative where bound water was set free)
function TpvScene3DPlanetWaterStoreys.ApplyTopology:TpvInt64;
type TOldEdgeKey=record
      StoreyA:TpvInt32;
      StoreyB:TpvInt32;
     end;
var OldTexels:TTexels;
    OldStoreys:TStoreys;
    OldEdges:TEdges;
    OldAdjacency:TInt32Array;
    OldCountTexels,OldCountStoreys,OldCountEdges:TpvInt32;
    OldTable:TIndexTable;
    NewIndices:TInt32Array;
    CountNewIndices,Index,Slot,PendingSlot,OldSlot,StoreyIndex,OldStoreyIndex,LayerIndex,Target,EdgeIndex,
    OverlapLow,OverlapHigh,Head,Tail,Current,AdjacencyIndex,OtherStorey,OtherTexelSlot,OtherIndex,
    NewSlot,BestTexelIndex,BestOrdinal,OtherEdgeIndex,FrontEnd,TexelIndexOfOld,CandidateTexelIndex,CandidateTarget:TpvInt32;
    OldToNew:TInt32Array;
    NewSources:TInt32Array;
    OldStoreyMoved:TBooleanArray;
    Visited:TBooleanArray;
    Queue:TInt32Array;
    Texel:PTexel;
    OldTexel:PTexel;
    Storey,OldStorey:PStorey;
    Pending:PPendingTexel;
    Edge,OldEdge:PEdge;
    Bound:PBoundAmount;
    Column,Wet,Given,Displaced,WetAmount,Before,After,BoundBefore,Capacity:TpvInt64;
    Area:TpvInt64;

 // Sorts the indices of the texels ascending (insertion sort is enough for what is marked at once)
 procedure SortIndices(var aIndices:TInt32Array;const aCount:TpvInt32);
 var i,j,Value:TpvInt32;
 begin
  for i:=1 to aCount-1 do begin
   Value:=aIndices[i];
   j:=i-1;
   while (j>=0) and (aIndices[j]>Value) do begin
    aIndices[j+1]:=aIndices[j];
    dec(j);
   end;
   aIndices[j+1]:=Value;
  end;
 end;

 // The new storey of a texel (new slot) that overlaps an air space of the old topology the most, ties to the lower
 // one, -1 for none
 function BestNewStorey(const aNewSlot,aBottom,aCeiling:TpvInt32):TpvInt32;
 var StoreyIndex,Overlap,Best:TpvInt32;
 begin
  result:=-1;
  Best:=0;
  for StoreyIndex:=fTexels[aNewSlot].FirstStorey to (fTexels[aNewSlot].FirstStorey+fTexels[aNewSlot].CountStoreys)-1 do begin
   Overlap:=Min(fStoreys[StoreyIndex].Ceiling,aCeiling)-Max(fStoreys[StoreyIndex].Bottom,aBottom);
   if Overlap>Best then begin
    Best:=Overlap;
    result:=StoreyIndex;
   end;
  end;
 end;

begin
 result:=0;
 if fCountPending=0 then begin
  exit;
 end;
 Before:=TotalAmount+BoundTotal;
 BoundBefore:=BoundTotal;

 // Keep the old topology for the overlaps and the search through the old openings
 OldTexels:=fTexels;
 OldStoreys:=fStoreys;
 OldEdges:=fEdges;
 OldAdjacency:=fAdjacency;
 OldCountTexels:=fCountTexels;
 OldCountStoreys:=fCountStoreys;
 OldCountEdges:=fCountEdges;
 OldTable:=fTexelTable;
 fTexelTable:=TIndexTable.Create;
 try

  // The texels of the new topology: the old ones and the marked ones, in the order of their indices
  NewIndices:=nil;
  SetLength(NewIndices,OldCountTexels+fCountPending);
  CountNewIndices:=0;
  for Index:=0 to OldCountTexels-1 do begin
   PendingSlot:=fPendingTable.Find(TpvUInt64(TpvUInt32(OldTexels[Index].Index)));
   if (PendingSlot<0) or (fPending[PendingSlot].CountLayers>0) then begin
    NewIndices[CountNewIndices]:=OldTexels[Index].Index;
    inc(CountNewIndices);
   end;
  end;
  for Index:=0 to fCountPending-1 do begin
   if (OldTable.Find(TpvUInt64(TpvUInt32(fPending[Index].Index)))<0) and (fPending[Index].CountLayers>0) then begin
    NewIndices[CountNewIndices]:=fPending[Index].Index;
    inc(CountNewIndices);
   end;
  end;
  SortIndices(NewIndices,CountNewIndices);

  // The new texels and storeys, the unmarked ones as they were (with their water and pressure), the marked ones empty
  fTexels:=nil;
  SetLength(fTexels,CountNewIndices);
  fCountTexels:=CountNewIndices;
  fStoreys:=nil;
  SetLength(fStoreys,OldCountStoreys+64);
  fCountStoreys:=0;
  OldToNew:=nil;
  SetLength(OldToNew,OldCountStoreys);
  for Index:=0 to OldCountStoreys-1 do begin
   OldToNew[Index]:=-1;
  end;
  for Slot:=0 to CountNewIndices-1 do begin
   Texel:=@fTexels[Slot];
   FillChar(Texel^,SizeOf(TTexel),#0);
   Texel^.Index:=NewIndices[Slot];
   Texel^.X:=NewIndices[Slot] mod fResolution;
   Texel^.Y:=NewIndices[Slot] div fResolution;
   Texel^.SideConductance[0]:=FixedOne;
   Texel^.SideConductance[1]:=FixedOne;
   Texel^.SideConductance[2]:=FixedOne;
   Texel^.SideConductance[3]:=FixedOne;
   Texel^.FirstStorey:=fCountStoreys;
   fTexelTable.Add(TpvUInt64(TpvUInt32(Texel^.Index)),Slot);
   OldSlot:=OldTable.Find(TpvUInt64(TpvUInt32(Texel^.Index)));
   PendingSlot:=fPendingTable.Find(TpvUInt64(TpvUInt32(Texel^.Index)));
   if OldSlot>=0 then begin
    Texel^.SideConductance:=OldTexels[OldSlot].SideConductance;
   end;
   if PendingSlot>=0 then begin
    Pending:=@fPending[PendingSlot];
    Texel^.Marked:=true;
    Texel^.Area:=Pending^.Area;
    Texel^.CountStoreys:=Pending^.CountLayers;
    if length(fStoreys)<(fCountStoreys+Pending^.CountLayers) then begin
     SetLength(fStoreys,((fCountStoreys+Pending^.CountLayers)*2)+64);
    end;
    for LayerIndex:=0 to Pending^.CountLayers-1 do begin
     Storey:=@fStoreys[fCountStoreys];
     FillChar(Storey^,SizeOf(TStorey),#0);
     Storey^.Texel:=Slot;
     Storey^.Bottom:=Pending^.Layers[LayerIndex].Bottom;
     Storey^.Ceiling:=Pending^.Layers[LayerIndex].Ceiling;
     inc(fCountStoreys);
    end;
   end else begin
    OldTexel:=@OldTexels[OldSlot];
    Texel^.Marked:=false;
    Texel^.Area:=OldTexel^.Area;
    Texel^.CountStoreys:=OldTexel^.CountStoreys;
    if length(fStoreys)<(fCountStoreys+OldTexel^.CountStoreys) then begin
     SetLength(fStoreys,((fCountStoreys+OldTexel^.CountStoreys)*2)+64);
    end;
    for LayerIndex:=0 to OldTexel^.CountStoreys-1 do begin
     Storey:=@fStoreys[fCountStoreys];
     Storey^:=OldStoreys[OldTexel^.FirstStorey+LayerIndex];
     Storey^.Texel:=Slot;
     OldToNew[OldTexel^.FirstStorey+LayerIndex]:=fCountStoreys;
     inc(fCountStoreys);
    end;
   end;
  end;
  SetLength(fStoreys,fCountStoreys);

  // The only old storey each new one takes water from so far, -1 for none, -2 for more than one or water from
  // elsewhere
  NewSources:=nil;
  SetLength(NewSources,fCountStoreys);
  for Index:=0 to fCountStoreys-1 do begin
   NewSources[Index]:=-1;
  end;

  // Book the water of the old storeys of the marked texels over
  OldStoreyMoved:=nil;
  SetLength(OldStoreyMoved,OldCountStoreys);
  for Index:=0 to OldCountStoreys-1 do begin
   OldStoreyMoved[Index]:=false;
  end;
  Visited:=nil;
  SetLength(Visited,OldCountStoreys);
  Queue:=nil;
  SetLength(Queue,OldCountStoreys+1);
  for OldSlot:=0 to OldCountTexels-1 do begin
   OldTexel:=@OldTexels[OldSlot];
   if fPendingTable.Find(TpvUInt64(TpvUInt32(OldTexel^.Index)))<0 then begin
    continue;
   end;
   NewSlot:=fTexelTable.Find(TpvUInt64(TpvUInt32(OldTexel^.Index)));
   for OldStoreyIndex:=OldTexel^.FirstStorey to (OldTexel^.FirstStorey+OldTexel^.CountStoreys)-1 do begin
    OldStorey:=@OldStoreys[OldStoreyIndex];
    if OldStorey^.Amount<=0 then begin
     continue;
    end;
    Area:=OldTexel^.Area;
    Column:=ColumnOfAmount(OldStorey^.Amount,Area);

    // 1. The overlap of every new storey with the wet part of the old one
    if OldStorey^.Ceiling=HeightOpen then begin
     Wet:=Column;
     WetAmount:=OldStorey^.Amount;
    end else begin
     Capacity:=TpvInt64(OldStorey^.Ceiling)-TpvInt64(OldStorey^.Bottom);
     Wet:=Min(Column,Capacity);
     WetAmount:=Min(OldStorey^.Amount,AmountOfColumn(Capacity,Area));
    end;
    Displaced:=OldStorey^.Amount;
    if (NewSlot>=0) and (Wet>0) then begin
     for StoreyIndex:=fTexels[NewSlot].FirstStorey to (fTexels[NewSlot].FirstStorey+fTexels[NewSlot].CountStoreys)-1 do begin
      Storey:=@fStoreys[StoreyIndex];
      OverlapLow:=Max(Storey^.Bottom,OldStorey^.Bottom);
      OverlapHigh:=TpvInt32(Min(TpvInt64(Storey^.Ceiling),TpvInt64(OldStorey^.Bottom)+Wet));
      if OverlapHigh>OverlapLow then begin
       Given:=(WetAmount*(TpvInt64(OverlapHigh)-TpvInt64(OverlapLow))) div Wet;
       inc(Storey^.Amount,Given);
       if NewSources[StoreyIndex]=-1 then begin
        NewSources[StoreyIndex]:=OldStoreyIndex;
       end else if NewSources[StoreyIndex]<>OldStoreyIndex then begin
        NewSources[StoreyIndex]:=-2;
       end;
       dec(Displaced,Given);
      end;
     end;
    end;
    if Displaced<=0 then begin
     continue;
    end;

    // 2. The rest to the new storey of the same texel that overlaps the old air space the most
    Target:=-1;
    if NewSlot>=0 then begin
     Target:=BestNewStorey(NewSlot,OldStorey^.Bottom,OldStorey^.Ceiling);
    end;

    // 3. Else through the old openings to the nearest texel whose new storeys continue the old space
    if Target<0 then begin
     for Index:=0 to OldCountStoreys-1 do begin
      Visited[Index]:=false;
     end;
     Head:=0;
     Tail:=0;
     Queue[Tail]:=OldStoreyIndex;
     inc(Tail);
     Visited[OldStoreyIndex]:=true;
     while (Head<Tail) and (Target<0) do begin
      // One front of the search at once, so that the nearest one wins, ties to the lowest texel index and the lowest
      // storey of it
      FrontEnd:=Tail;
      BestTexelIndex:=High(TpvInt32);
      BestOrdinal:=High(TpvInt32);
      while Head<FrontEnd do begin
       Current:=Queue[Head];
       inc(Head);
       for AdjacencyIndex:=OldStoreys[Current].FirstEdge to (OldStoreys[Current].FirstEdge+OldStoreys[Current].CountEdges)-1 do begin
        OldEdge:=@OldEdges[OldAdjacency[AdjacencyIndex]];
        if OldEdge^.StoreyA=Current then begin
         OtherStorey:=OldEdge^.StoreyB;
        end else begin
         OtherStorey:=OldEdge^.StoreyA;
        end;
        if Visited[OtherStorey] then begin
         continue;
        end;
        Visited[OtherStorey]:=true;
        Queue[Tail]:=OtherStorey;
        inc(Tail);
        TexelIndexOfOld:=OldTexels[OldStoreys[OtherStorey].Texel].Index;
        OtherTexelSlot:=fTexelTable.Find(TpvUInt64(TpvUInt32(TexelIndexOfOld)));
        if OtherTexelSlot<0 then begin
         continue;
        end;
        if fTexels[OtherTexelSlot].Marked then begin
         CandidateTarget:=BestNewStorey(OtherTexelSlot,OldStoreys[OtherStorey].Bottom,OldStoreys[OtherStorey].Ceiling);
        end else begin
         CandidateTarget:=OldToNew[OtherStorey];
        end;
        if CandidateTarget>=0 then begin
         CandidateTexelIndex:=TexelIndexOfOld;
         if (CandidateTexelIndex<BestTexelIndex) or
            ((CandidateTexelIndex=BestTexelIndex) and ((CandidateTarget-fTexels[OtherTexelSlot].FirstStorey)<BestOrdinal)) then begin
          BestTexelIndex:=CandidateTexelIndex;
          BestOrdinal:=CandidateTarget-fTexels[OtherTexelSlot].FirstStorey;
          Target:=CandidateTarget;
         end;
        end;
       end;
      end;
     end;
    end;

    if Target>=0 then begin
     inc(fStoreys[Target].Amount,Displaced);
     NewSources[Target]:=-2;
    end else begin
     // 4. Bound at its place
     if length(fBoundAmounts)<=fCountBoundAmounts then begin
      SetLength(fBoundAmounts,(fCountBoundAmounts*2)+16);
     end;
     Bound:=@fBoundAmounts[fCountBoundAmounts];
     inc(fCountBoundAmounts);
     Bound^.TexelIndex:=OldTexel^.Index;
     Bound^.Bottom:=OldStorey^.Bottom;
     Bound^.Ceiling:=OldStorey^.Ceiling;
     Bound^.Amount:=Displaced;
    end;
   end;
  end;

  // Bound water at a marked texel is set free where air came there again
  Index:=0;
  while Index<fCountBoundAmounts do begin
   Bound:=@fBoundAmounts[Index];
   NewSlot:=fTexelTable.Find(TpvUInt64(TpvUInt32(Bound^.TexelIndex)));
   Target:=-1;
   if (NewSlot>=0) and fTexels[NewSlot].Marked then begin
    Target:=BestNewStorey(NewSlot,Bound^.Bottom,Bound^.Ceiling);
   end;
   if Target>=0 then begin
    inc(fStoreys[Target].Amount,Bound^.Amount);
    NewSources[Target]:=-2;
    fBoundAmounts[Index]:=fBoundAmounts[fCountBoundAmounts-1];
    dec(fCountBoundAmounts);
   end else begin
    inc(Index);
   end;
  end;

  // Water of a storey beyond its capacity (also of an unmarked one the way through the old openings led to) stays bound
  // at its place, until the storey has room for it again
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Storey:=@fStoreys[StoreyIndex];
   if Storey^.Amount>StoreyCapacity(StoreyIndex) then begin
    if length(fBoundAmounts)<=fCountBoundAmounts then begin
     SetLength(fBoundAmounts,(fCountBoundAmounts*2)+16);
    end;
    Bound:=@fBoundAmounts[fCountBoundAmounts];
    inc(fCountBoundAmounts);
    Bound^.TexelIndex:=fTexels[Storey^.Texel].Index;
    Bound^.Bottom:=Storey^.Bottom;
    Bound^.Ceiling:=Storey^.Ceiling;
    Bound^.Amount:=Storey^.Amount-StoreyCapacity(StoreyIndex);
    Storey^.Amount:=StoreyCapacity(StoreyIndex);
    NewSources[StoreyIndex]:=-2;
   end;
  end;

  // The new storeys of the marked texels: a room that stays as it was (the same boundaries, all its water from its own
  // old storey and nothing else) keeps its pressure (a siphon under it runs on); any other one is under pressure where
  // it is full; none has a solved head yet
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Storey:=@fStoreys[StoreyIndex];
   if fTexels[Storey^.Texel].Marked then begin
    OldStoreyIndex:=NewSources[StoreyIndex];
    if (OldStoreyIndex>=0) and
       (OldStoreys[OldStoreyIndex].Bottom=Storey^.Bottom) and
       (OldStoreys[OldStoreyIndex].Ceiling=Storey^.Ceiling) and
       (OldStoreys[OldStoreyIndex].Amount=Storey^.Amount) then begin
     Storey^.Pressurized:=OldStoreys[OldStoreyIndex].Pressurized;
     // Its edges to rooms that stay as well keep their flow below
     OldToNew[OldStoreyIndex]:=StoreyIndex;
    end else begin
     Storey^.Pressurized:=(Storey^.Ceiling<>HeightOpen) and
                          (ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area)>=(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom)));
    end;
    Storey^.WarmValid:=false;
    Storey^.Warm:=0;
   end;
  end;

  // BuildEdges writes existing slots before growing the array. Detach it
  // so every surviving opening can still read its own previous impulse.
  fEdges:=nil;
  BuildEdges;
  for EdgeIndex:=0 to OldCountEdges-1 do begin
   OldEdge:=@OldEdges[EdgeIndex];
   if (OldToNew[OldEdge^.StoreyA]<0) or (OldToNew[OldEdge^.StoreyB]<0) then begin
    continue;
   end;
   StoreyIndex:=OldToNew[OldEdge^.StoreyA];
   OtherIndex:=OldToNew[OldEdge^.StoreyB];
   Storey:=@fStoreys[StoreyIndex];
   for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
    OtherEdgeIndex:=fAdjacency[AdjacencyIndex];
    Edge:=@fEdges[OtherEdgeIndex];
    if (Edge^.StoreyA=StoreyIndex) and (Edge^.StoreyB=OtherIndex) and (Edge^.Low=OldEdge^.Low) and (Edge^.High=OldEdge^.High) then begin
     Edge^.FlowAB:=OldEdge^.FlowAB;
     Edge^.FlowBA:=OldEdge^.FlowBA;
     Edge^.TransferAB:=OldEdge^.TransferAB;
     Edge^.TransferBA:=OldEdge^.TransferBA;
     // The kind with its memory, so that the next step goes on from the flow of the same kind
     Edge^.Kind:=OldEdge^.Kind;
     break;
    end;
   end;
  end;

 finally
  FreeAndNil(OldTable);
 end;

 // The pumps follow their storeys by place
 fCountPending:=0;
 fPendingTable.Clear;
 inc(fTopologyRevision);

 After:=TotalAmount+BoundTotal;
 if After<>Before then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water not kept over a change of the ground');
 end;
 result:=BoundTotal-BoundBefore;
end;

procedure TpvScene3DPlanetWaterStoreys.AddAmount(const aStorey:TpvInt32;const aAmount:TpvInt64);
begin
 if (fStoreys[aStorey].Amount+aAmount)<0 then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Negative water');
 end;
 inc(fStoreys[aStorey].Amount,aAmount);
end;

procedure TpvScene3DPlanetWaterStoreys.SetAmount(const aStorey:TpvInt32;const aAmount:TpvInt64);
begin
 if aAmount<0 then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Negative water');
 end;
 fStoreys[aStorey].Amount:=aAmount;
end;

procedure TpvScene3DPlanetWaterStoreys.SetRise(const aStorey:TpvInt32;const aRise:TpvInt64);
begin
 if (aRise<0) or (aRise>$3fffffff) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Driving head out of range');
 end;
 fStoreys[aStorey].Rise:=aRise;
end;

// Sets whether a storey is under pressure (a siphon filled in advance), with no solved head yet
procedure TpvScene3DPlanetWaterStoreys.SetPressurized(const aStorey:TpvInt32;const aPressurized:Boolean);
begin
 fStoreys[aStorey].Pressurized:=aPressurized and (fStoreys[aStorey].Ceiling<>HeightOpen);
 fStoreys[aStorey].WarmValid:=false;
end;

function TpvScene3DPlanetWaterStoreys.StoreyColumn(const aStorey:TpvInt32):TpvInt64;
begin
 result:=ColumnOfAmount(fStoreys[aStorey].Amount,fTexels[fStoreys[aStorey].Texel].Area);
end;

// The head of a storey: open, its bottom plus its column; closed, the same up to the ceiling, above it (and below it
// under pressure) the ceiling plus the slot column times KappaInverse
function TpvScene3DPlanetWaterStoreys.StoreyHead(const aStorey:TpvInt32;const aPressurized:Boolean):TpvInt64;
begin
 result:=HeadOfAmount(aStorey,fStoreys[aStorey].Amount,aPressurized);
end;

// The head a storey has with an amount (see StoreyHead)
function TpvScene3DPlanetWaterStoreys.HeadOfAmount(const aStorey:TpvInt32;const aAmount:TpvInt64;const aPressurized:Boolean):TpvInt64;
var Storey:PStorey;
    Column,Clearance,Slot:TpvInt64;
begin
 Storey:=@fStoreys[aStorey];
 Column:=ColumnOfAmount(aAmount,fTexels[Storey^.Texel].Area);
 if Storey^.Ceiling=HeightOpen then begin
  result:=TpvInt64(Storey^.Bottom)+Min(Column,TpvInt64(OpenColumnLimit));
 end else begin
  Clearance:=TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom);
  if aPressurized or (Column>=Clearance) then begin
   // The same relation as in the solve, without a limit: a storey never holds more than its capacity (see
   // StoreyCapacity), and its suction breaks long before the slot reaches below the room
   //Slot:=Min(Max(Column-Clearance,-TpvInt64(SlotLimit)),TpvInt64(SlotLimit));
   Slot:=Column-Clearance;
   result:=TpvInt64(Storey^.Ceiling)+(Slot*fParameters.KappaInverse);
  end else begin
   result:=TpvInt64(Storey^.Bottom)+Column;
  end;
 end;
end;

function TpvScene3DPlanetWaterStoreys.StoreyHead(const aStorey:TpvInt32):TpvInt64;
begin
 result:=StoreyHead(aStorey,fStoreys[aStorey].Pressurized);
end;

// The height of the water surface of a storey (its ceiling when it is full)
// The most water a storey holds: a closed one its room and a slot of SlotLimit over it, an open one OpenColumnLimit;
// more is kept bound at its place (see ReleaseBoundAmounts)
function TpvScene3DPlanetWaterStoreys.StoreyCapacity(const aStorey:TpvInt32):TpvInt64;
var Storey:PStorey;
begin
 Storey:=@fStoreys[aStorey];
 if Storey^.Ceiling=HeightOpen then begin
  result:=AmountOfColumn(OpenColumnLimit,fTexels[Storey^.Texel].Area);
 end else begin
  result:=AmountOfColumn((TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))+SlotLimit,fTexels[Storey^.Texel].Area);
 end;
end;

// The target depends only on the geometry. A bound amount without an overlapping storey stays in place.
function TpvScene3DPlanetWaterStoreys.BoundTarget(const aBound:PBoundAmount):TpvInt32;
var Slot,StoreyIndex:TpvInt32;
    Overlap,BestOverlap:TpvInt64;
begin
 result:=-1;
 BestOverlap:=0;
 Slot:=fTexelTable.Find(TpvUInt64(TpvUInt32(aBound^.TexelIndex)));
 if Slot>=0 then begin
  for StoreyIndex:=fTexels[Slot].FirstStorey to (fTexels[Slot].FirstStorey+fTexels[Slot].CountStoreys)-1 do begin
   Overlap:=Min(TpvInt64(fStoreys[StoreyIndex].Ceiling),TpvInt64(aBound^.Ceiling))-
            Max(TpvInt64(fStoreys[StoreyIndex].Bottom),TpvInt64(aBound^.Bottom));
   if Overlap>BestOverlap then begin
    BestOverlap:=Overlap;
    result:=StoreyIndex;
   end;
  end;
 end;
end;

// Bound water set free into the storey of its texel that overlaps its place the most (ties to the lower one), as
// far as that storey has room below its capacity; the rest stays bound
procedure TpvScene3DPlanetWaterStoreys.ReleaseBoundAmounts;
var Index,Target:TpvInt32;
    Bound:PBoundAmount;
    Free,Amount:TpvInt64;
begin
 Index:=0;
 while Index<fCountBoundAmounts do begin
  Bound:=@fBoundAmounts[Index];
  {Slot:=fTexelTable.Find(TpvUInt64(TpvUInt32(Bound^.TexelIndex)));
  Target:=-1;
  BestOverlap:=0;
  if Slot>=0 then begin
   for StoreyIndex:=fTexels[Slot].FirstStorey to (fTexels[Slot].FirstStorey+fTexels[Slot].CountStoreys)-1 do begin
    Overlap:=Min(TpvInt64(fStoreys[StoreyIndex].Ceiling),TpvInt64(Bound^.Ceiling))-Max(TpvInt64(fStoreys[StoreyIndex].Bottom),TpvInt64(Bound^.Bottom));
    if Overlap>BestOverlap then begin
     BestOverlap:=Overlap;
     Target:=StoreyIndex;
    end;
   end;
  end;}
  Target:=BoundTarget(Bound);
  if Target>=0 then begin
   Free:=StoreyCapacity(Target)-fStoreys[Target].Amount;
   if Free>0 then begin
    Amount:=Min(Free,Bound^.Amount);
    inc(fStoreys[Target].Amount,Amount);
    dec(Bound^.Amount,Amount);
   end;
  end;
  if Bound^.Amount=0 then begin
   fBoundAmounts[Index]:=fBoundAmounts[fCountBoundAmounts-1];
   dec(fCountBoundAmounts);
  end else begin
   inc(Index);
  end;
 end;
end;

function TpvScene3DPlanetWaterStoreys.StoreyLevel(const aStorey:TpvInt32):TpvInt64;
var Storey:PStorey;
    Column:TpvInt64;
begin
 Storey:=@fStoreys[aStorey];
 Column:=ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area);
 if Storey^.Ceiling=HeightOpen then begin
  result:=TpvInt64(Storey^.Bottom)+Column;
 end else begin
  result:=TpvInt64(Storey^.Bottom)+Min(Column,TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom));
 end;
end;

// Whether a storey is full: closed, under pressure or with its column up to the ceiling (no free surface)
function TpvScene3DPlanetWaterStoreys.StoreyFull(const aStorey:TpvInt32):Boolean;
var Storey:PStorey;
begin
 Storey:=@fStoreys[aStorey];
 result:=(Storey^.Ceiling<>HeightOpen) and
         (Storey^.Pressurized or (ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area)>=(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))));
end;

// The water of a storey above a height (its whole amount for a height at or below its bottom)
function TpvScene3DPlanetWaterStoreys.OverLip(const aStorey:TpvInt32;const aLow:TpvInt32):TpvInt64;
var Storey:PStorey;
begin
 Storey:=@fStoreys[aStorey];
 if aLow<=Storey^.Bottom then begin
  result:=Storey^.Amount;
 end else begin
  result:=Max(TpvInt64(0),Storey^.Amount-AmountOfColumn(TpvInt64(aLow)-TpvInt64(Storey^.Bottom),fTexels[Storey^.Texel].Area));
 end;
end;

// The flow of a pipe from a storey to another one over a lip: nothing from a head at or below the lip (and no memory
// left), else the new flow from the difference to the higher of the other head and the lip, plus the attenuated flow of
// the step before, never negative
function TpvScene3DPlanetWaterStoreys.FreeFlow(const aHeadFrom,aHeadTo,aLow:TpvInt64;const aConductance,aOldFlow:TpvInt64):TpvInt64;
var Difference,NewFlow:TpvInt64;
begin
 if aHeadFrom<=aLow then begin
  result:=0;
 end else begin
  Difference:=aHeadFrom-Max(aHeadTo,aLow);
  if Difference<0 then begin
   Difference:=0;
  end;
  NewFlow:=(Difference*aConductance) div FixedOne;
  result:=((NewFlow*fParameters.Strength) div FixedOne)+((aOldFlow*fParameters.Attenuation) div FixedOne);
  if result<0 then begin
   result:=0;
  end;
 end;
end;

// One step with a fixed number of Jacobi iterations and pressure edges without momentum (replaced by Step below: it
// moved too little through long full sections and could reverse pressure waves)
{procedure TpvScene3DPlanetWaterStoreys.Step;
var StoreyIndex,EdgeIndex,AdjacencyIndex,Iteration,CountSolve,SolveIndex,Other,PressurizedStorey,FreeStorey:TpvInt32;
    Storey:PStorey;
    Edge:PEdge;
    Head,HeadOther,Weight,Numerator,Jacobi,Difference,Transfer,Limit,Column,Clearance,Sum:TpvInt64;
    Current,Next:TInt64Array;
    Vented:Boolean;
    Fall:PFall;
    Level:TpvInt64;
begin
 if length(fHeads)<fCountStoreys then begin
  SetLength(fHeads,fCountStoreys+64);
  SetLength(fOldPressurized,fCountStoreys+64);
  SetLength(fOutflows,fCountStoreys+64);
  SetLength(fSolveIndex,fCountStoreys+64);
 end;

 // Pumps give out what they took in the step before and take anew
 RunPumps;

 // 1. The heads at the start of the step; a closed storey that holds its whole room (filled from outside of the step:
 // a change of the ground, loading, water given to it) is pressurized from now on
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  Storey:=@fStoreys[StoreyIndex];
  if (not Storey^.Pressurized) and (Storey^.Ceiling<>HeightOpen) and
     (ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area)>=(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))) then begin
   Storey^.Pressurized:=true;
   Storey^.WarmValid:=false;
  end;
  fOldPressurized[StoreyIndex]:=Storey^.Pressurized;
  fHeads[StoreyIndex]:=StoreyHead(StoreyIndex,fOldPressurized[StoreyIndex]);
  fOutflows[StoreyIndex]:=0;
  fSolveIndex[StoreyIndex]:=-1;
 end;

 // 2. The pipes between free storeys, from the heads of the start; every edge at a pressurized storey loses its memory
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Edge^.TransferAB:=0;
  Edge^.TransferBA:=0;
  if (not fOldPressurized[Edge^.StoreyA]) and (not fOldPressurized[Edge^.StoreyB]) then begin
   Edge^.Kind:=TEdgeKind.Free;
   Edge^.FlowAB:=Min(FreeFlow(fHeads[Edge^.StoreyA],fHeads[Edge^.StoreyB],Edge^.Low,Edge^.Conductance,Edge^.FlowAB),OverLip(Edge^.StoreyA,Edge^.Low));
   Edge^.FlowBA:=Min(FreeFlow(fHeads[Edge^.StoreyB],fHeads[Edge^.StoreyA],Edge^.Low,Edge^.Conductance,Edge^.FlowBA),OverLip(Edge^.StoreyB,Edge^.Low));
   Edge^.TransferAB:=Edge^.FlowAB;
   Edge^.TransferBA:=Edge^.FlowBA;
  end else begin
   Edge^.FlowAB:=0;
   Edge^.FlowBA:=0;
  end;
 end;

 // 3. The implicit solve of the pressurized storeys
 CountSolve:=0;
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  if fOldPressurized[StoreyIndex] then begin
   fSolveIndex[StoreyIndex]:=CountSolve;
   inc(CountSolve);
  end;
 end;
 if length(fSolveStoreys)<CountSolve then begin
  SetLength(fSolveStoreys,CountSolve+64);
  SetLength(fSolveDiagonal,CountSolve+64);
  SetLength(fSolveConstant,CountSolve+64);
  SetLength(fSolveCurrent,CountSolve+64);
  SetLength(fSolveNext,CountSolve+64);
 end;
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  SolveIndex:=fSolveIndex[StoreyIndex];
  if SolveIndex<0 then begin
   continue;
  end;
  Storey:=@fStoreys[StoreyIndex];
  fSolveStoreys[SolveIndex]:=StoreyIndex;
  // The storage of the slot (the amount per height unit of head, times FixedOne) and its head as the fixed part
  Weight:=fTexels[Storey^.Texel].Area div fParameters.KappaInverse;
  if Weight<1 then begin
   Weight:=1;
  end;
  fSolveDiagonal[SolveIndex]:=Weight;
  fSolveConstant[SolveIndex]:=Weight*(fHeads[StoreyIndex]+HeadBias);
  if Storey^.WarmValid then begin
   fSolveCurrent[SolveIndex]:=Storey^.Warm;
  end else begin
   fSolveCurrent[SolveIndex]:=fHeads[StoreyIndex]+HeadBias;
  end;
 end;

 // The kind of every edge at a pressurized storey, decided with the first estimate of its head
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  if (not fOldPressurized[Edge^.StoreyA]) and (not fOldPressurized[Edge^.StoreyB]) then begin
   continue;
  end;
  if fOldPressurized[Edge^.StoreyA] and fOldPressurized[Edge^.StoreyB] then begin
   Edge^.Kind:=TEdgeKind.Pressure;
   inc(fSolveDiagonal[fSolveIndex[Edge^.StoreyA]],Edge^.Conductance);
   inc(fSolveDiagonal[fSolveIndex[Edge^.StoreyB]],Edge^.Conductance);
  end else begin
   if fOldPressurized[Edge^.StoreyA] then begin
    PressurizedStorey:=Edge^.StoreyA;
    FreeStorey:=Edge^.StoreyB;
    Edge^.PressurizedA:=true;
   end else begin
    PressurizedStorey:=Edge^.StoreyB;
    FreeStorey:=Edge^.StoreyA;
    Edge^.PressurizedA:=false;
   end;
   SolveIndex:=fSolveIndex[PressurizedStorey];
   Head:=fSolveCurrent[SolveIndex]-HeadBias;
   HeadOther:=fHeads[FreeStorey];
   if (HeadOther>=Edge^.Low) and (Head>=Edge^.Low) then begin
    // Both sides wet at the opening: the head of the free side as the fixed head
    Edge^.Kind:=TEdgeKind.Fixed;
    Edge^.FixedHead:=HeadOther+HeadBias;
   end else if HeadOther>Edge^.Low then begin
    // The free side pours over the lip into the pressurized one below it
    Edge^.Kind:=TEdgeKind.Inflow;
    Edge^.FixedHead:=HeadOther+HeadBias;
   end else if Head>Edge^.Low then begin
    // The pressurized side pours over the lip of a dry free side
    Edge^.Kind:=TEdgeKind.Fixed;
    Edge^.FixedHead:=TpvInt64(Edge^.Low)+HeadBias;
   end else begin
    Edge^.Kind:=TEdgeKind.Closed;
   end;
   case Edge^.Kind of
    TEdgeKind.Fixed:begin
     inc(fSolveDiagonal[SolveIndex],Edge^.Conductance);
     inc(fSolveConstant[SolveIndex],Edge^.Conductance*Edge^.FixedHead);
    end;
    TEdgeKind.Inflow:begin
     inc(fSolveConstant[SolveIndex],Edge^.Conductance*(HeadOther-TpvInt64(Edge^.Low)));
    end;
    else begin
    end;
   end;
  end;
 end;

 // The damped Jacobi iterations: each one the mean of the head before and the weighted mean of the fixed parts and
 // the heads of the pressurized neighbors before, rounded down
 Current:=fSolveCurrent;
 Next:=fSolveNext;
 for Iteration:=1 to fParameters.Iterations do begin
  for SolveIndex:=0 to CountSolve-1 do begin
   StoreyIndex:=fSolveStoreys[SolveIndex];
   Storey:=@fStoreys[StoreyIndex];
   Numerator:=fSolveConstant[SolveIndex];
   for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
    Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
    if Edge^.Kind=TEdgeKind.Pressure then begin
     if Edge^.StoreyA=StoreyIndex then begin
      Other:=Edge^.StoreyB;
     end else begin
      Other:=Edge^.StoreyA;
     end;
     inc(Numerator,Edge^.Conductance*Current[fSolveIndex[Other]]);
    end;
   end;
   Jacobi:=Numerator div fSolveDiagonal[SolveIndex];
   Next[SolveIndex]:=(Current[SolveIndex]+Jacobi) div 2;
  end;
  for SolveIndex:=0 to CountSolve-1 do begin
   Current[SolveIndex]:=Next[SolveIndex];
  end;
 end;

 // 4. The transfers of the edges at pressurized storeys from the solved heads
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  case Edge^.Kind of
   TEdgeKind.Pressure:begin
    Difference:=Current[fSolveIndex[Edge^.StoreyA]]-Current[fSolveIndex[Edge^.StoreyB]];
    if Difference>0 then begin
     Edge^.TransferAB:=Min((Difference*Edge^.Conductance) div FixedOne,OverLip(Edge^.StoreyA,Edge^.Low));
    end else if Difference<0 then begin
     Edge^.TransferBA:=Min(((-Difference)*Edge^.Conductance) div FixedOne,OverLip(Edge^.StoreyB,Edge^.Low));
    end;
   end;
   TEdgeKind.Fixed:begin
    if Edge^.PressurizedA then begin
     Difference:=Current[fSolveIndex[Edge^.StoreyA]]-Edge^.FixedHead;
     if Difference>0 then begin
      Edge^.TransferAB:=Min((Difference*Edge^.Conductance) div FixedOne,OverLip(Edge^.StoreyA,Edge^.Low));
     end else if (Difference<0) and (Edge^.FixedHead>(TpvInt64(Edge^.Low)+HeadBias)) then begin
      Edge^.TransferBA:=Min(((-Difference)*Edge^.Conductance) div FixedOne,OverLip(Edge^.StoreyB,Edge^.Low));
     end;
    end else begin
     Difference:=Current[fSolveIndex[Edge^.StoreyB]]-Edge^.FixedHead;
     if Difference>0 then begin
      Edge^.TransferBA:=Min((Difference*Edge^.Conductance) div FixedOne,OverLip(Edge^.StoreyB,Edge^.Low));
     end else if (Difference<0) and (Edge^.FixedHead>(TpvInt64(Edge^.Low)+HeadBias)) then begin
      Edge^.TransferAB:=Min(((-Difference)*Edge^.Conductance) div FixedOne,OverLip(Edge^.StoreyA,Edge^.Low));
     end;
    end;
   end;
   TEdgeKind.Inflow:begin
    Transfer:=((Edge^.FixedHead-(TpvInt64(Edge^.Low)+HeadBias))*Edge^.Conductance) div FixedOne;
    if Edge^.PressurizedA then begin
     Edge^.TransferBA:=Min(Transfer,OverLip(Edge^.StoreyB,Edge^.Low));
    end else begin
     Edge^.TransferAB:=Min(Transfer,OverLip(Edge^.StoreyA,Edge^.Low));
    end;
   end;
   else begin
   end;
  end;
 end;

 // 5. All outflows of a storey limited together to its amount, after their quantization
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  inc(fOutflows[Edge^.StoreyA],Edge^.TransferAB);
  inc(fOutflows[Edge^.StoreyB],Edge^.TransferBA);
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Sum:=fOutflows[Edge^.StoreyA];
  Limit:=fStoreys[Edge^.StoreyA].Amount;
  if Sum>Limit then begin
   Edge^.TransferAB:=(Edge^.TransferAB*Limit) div Sum;
  end;
  Sum:=fOutflows[Edge^.StoreyB];
  Limit:=fStoreys[Edge^.StoreyB].Amount;
  if Sum>Limit then begin
   Edge^.TransferBA:=(Edge^.TransferBA*Limit) div Sum;
  end;
  if Edge^.Kind=TEdgeKind.Free then begin
   Edge^.FlowAB:=Edge^.TransferAB;
   Edge^.FlowBA:=Edge^.TransferBA;
  end;
 end;

 // 6. The amounts change by the transfers of their edges (integer sums, in any order the same)
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  dec(fStoreys[Edge^.StoreyA].Amount,Edge^.TransferAB-Edge^.TransferBA);
  inc(fStoreys[Edge^.StoreyB].Amount,Edge^.TransferAB-Edge^.TransferBA);
 end;
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  if fStoreys[StoreyIndex].Amount<0 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Negative water after a step');
  end;
 end;

 // 7. Pressure: a storey that became full is pressurized; a pressurized one below its ceiling stays so only while no
 // air reaches it (no edge to a free storey whose water stands below the top of the opening) and its suction stays
 // within the vacuum head
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  Storey:=@fStoreys[StoreyIndex];
  if Storey^.Ceiling=HeightOpen then begin
   Storey^.Pressurized:=false;
   continue;
  end;
  Column:=ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area);
  Clearance:=TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom);
  if not fOldPressurized[StoreyIndex] then begin
   if Column>=Clearance then begin
    Storey^.Pressurized:=true;
    Storey^.WarmValid:=false;
   end;
  end else if Column<Clearance then begin
   if ((Clearance-Column)*fParameters.KappaInverse)>fParameters.VacuumHead then begin
    Storey^.Pressurized:=false;
   end else begin
    Vented:=false;
    for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
     Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
     if Edge^.StoreyA=StoreyIndex then begin
      Other:=Edge^.StoreyB;
     end else begin
      Other:=Edge^.StoreyA;
     end;
     if (not fOldPressurized[Other]) and (StoreyHead(Other,false)<Edge^.High) then begin
      Vented:=true;
      break;
     end;
    end;
    if Vented then begin
     Storey^.Pressurized:=false;
    end;
   end;
  end;
 end;

 // 8. The solved heads as the start of the next solve of the storeys that stay pressurized
 for SolveIndex:=0 to CountSolve-1 do begin
  Storey:=@fStoreys[fSolveStoreys[SolveIndex]];
  if Storey^.Pressurized then begin
   Storey^.Warm:=Current[SolveIndex];
   Storey^.WarmValid:=true;
  end else begin
   Storey^.WarmValid:=false;
  end;
 end;

 // 9. The falls: transfers over a lip that stands higher than the water of the lower side by more than the threshold
 fCountFalls:=0;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Transfer:=Edge^.TransferAB-Edge^.TransferBA;
  if Transfer=0 then begin
   continue;
  end;
  if Transfer>0 then begin
   Level:=StoreyLevel(Edge^.StoreyB);
   Other:=Edge^.StoreyB;
   StoreyIndex:=Edge^.StoreyA;
  end else begin
   Level:=StoreyLevel(Edge^.StoreyA);
   Other:=Edge^.StoreyA;
   StoreyIndex:=Edge^.StoreyB;
  end;
  if (TpvInt64(Edge^.Low)-Level)>fParameters.FallThreshold then begin
   if length(fFalls)<=fCountFalls then begin
    SetLength(fFalls,(fCountFalls*2)+16);
   end;
   Fall:=@fFalls[fCountFalls];
   inc(fCountFalls);
   Fall^.Edge:=EdgeIndex;
   Fall^.FromStorey:=StoreyIndex;
   Fall^.ToStorey:=Other;
   Fall^.Lip:=Edge^.Low;
   Fall^.Drop:=TpvInt32(TpvInt64(Edge^.Low)-Level);
   Fall^.Amount:=abs(Transfer);
  end;
 end;

 inc(fSteps);
end;}

// Floor of a share of a nonnegative budget below the sum. Split the product if a wide lip would overflow it.
function LimitedShare(const aWish,aBudget,aSum:TpvInt64):TpvInt64;
var Bit,Remainder:TpvInt64;
begin
 if (aWish=0) or (aBudget<=(High(TpvInt64) div aWish)) then begin
  result:=(aWish*aBudget) div aSum;
 end else begin
  result:=0;
  Remainder:=0;
  Bit:=TpvInt64(1) shl 62;
  while Bit>0 do begin
   result:=result*2;
   if Remainder>=(aSum-Remainder) then begin
    dec(Remainder,aSum-Remainder);
    inc(result);
   end else begin
    inc(Remainder,Remainder);
   end;
   if (aBudget and Bit)<>0 then begin
    if Remainder>=(aSum-aWish) then begin
     dec(Remainder,aSum-aWish);
     inc(result);
    end else begin
     inc(Remainder,aWish);
    end;
   end;
   Bit:=Bit shr 1;
  end;
 end;
end;

// The floor of a quotient of a signed dividend by a positive divisor
class function TpvScene3DPlanetWaterStoreys.DivideFloor(const aDividend,aDivisor:TpvInt64):TpvInt64;
begin
 if aDividend>=0 then begin
  result:=aDividend div aDivisor;
 end else begin
  result:=-(((-aDividend)+(aDivisor-1)) div aDivisor);
 end;
end;

// A fixed point product of 16 fractional bits, its magnitude rounded down (the same for both signs, so that a flow
// and its reverse are exact negations)
class function TpvScene3DPlanetWaterStoreys.ScaleDown(const aValue:TpvInt64):TpvInt64;
begin
 if aValue>=0 then begin
  result:=aValue div FixedOne;
 end else begin
  result:=-((-aValue) div FixedOne);
 end;
end;

// The quotient of a signed dividend by a positive divisor rounded to the nearest, halves up
class function TpvScene3DPlanetWaterStoreys.DivideRound(const aDividend,aDivisor:TpvInt64):TpvInt64;
begin
 result:=DivideFloor(aDividend+(aDivisor div 2),aDivisor);
end;

// The quotient of a signed dividend by a positive divisor, its magnitude rounded down (the same for both signs)
class function TpvScene3DPlanetWaterStoreys.DivideTowardZero(const aDividend,aDivisor:TpvInt64):TpvInt64;
begin
 if aDividend>=0 then begin
  result:=aDividend div aDivisor;
 end else begin
  result:=-((-aDividend) div aDivisor);
 end;
end;

// The flow of an edge out of a storey of it as the memory holds it (signed, positive out of the storey)
function TpvScene3DPlanetWaterStoreys.EdgeFlowOut(const aEdge:PEdge;const aStorey:TpvInt32):TpvInt64;
begin
 if aEdge^.StoreyA=aStorey then begin
  result:=aEdge^.FlowAB-aEdge^.FlowBA;
 end else begin
  result:=aEdge^.FlowBA-aEdge^.FlowAB;
 end;
end;

// The system of the implicit solve of the pressurized storeys, one row per storey in amounts times FixedOne times
// SolveFractionOne, in the deficit form that is exact for the booked water: the storage of the slot S (H - C) (S the
// relative area over KappaInverse, the rest of that division exact in the residual) plus the sum of the flows out of
// the storey equals its amount at the start of the step less its room (negative below the ceiling). The flow of a
// pressure edge is G' (Hi - Hj) plus the attenuated flow of the step before (G' its conductance times the pressure
// factor), of an edge to a free storey G (Hi - Hfixed), of an inflow over a lip a constant, of an edge of the active
// set its limited transfer. The diagonal is the storage (rounded up) plus all conductances, the coupling the
// conductances of the pressure edges alone.
procedure TpvScene3DPlanetWaterStoreys.BuildPressureSystem(const aCountSolve:TpvInt32);
var SolveIndex,StoreyIndex,EdgeIndex,SolveIndexA,SolveIndexB:TpvInt32;
    Storey:PStorey;
    Edge:PEdge;
    Area,Clearance,Conductance,OldFlow,Term:TpvInt64;
    Sums:array of TWideSum;

 // An edge of a pressurized storey within the range of a term of the residual (its conductance times the largest
 // difference of two heads of the solve within 2^62)
 procedure CheckConductance(const aConductance:TpvInt64);
 begin
  if aConductance>SolveConductanceLimit then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Conductance of an edge out of the range of the pressure solve');
  end;
 end;

begin
 Sums:=nil;
 SetLength(Sums,aCountSolve);
 for SolveIndex:=0 to aCountSolve-1 do begin
  StoreyIndex:=fSolveStoreys[SolveIndex];
  Storey:=@fStoreys[StoreyIndex];
  Area:=fTexels[Storey^.Texel].Area;
  if (Area<=0) or (Area>SolveAreaLimit) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Area of a texel out of the range of the pressure solve');
  end;
  Clearance:=TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom);
  fSolveStorage[SolveIndex]:=Area div fParameters.KappaInverse;
  fSolveRest[SolveIndex]:=Area mod fParameters.KappaInverse;
  fSolveCeiling[SolveIndex]:=TpvInt64(Storey^.Ceiling)*SolveFractionOne;
  WideClear(Sums[SolveIndex]);
  WideAdd(Sums[SolveIndex],((Storey^.Amount*FixedOne)-(Area*Clearance))*SolveFractionOne);
  fSolveDiagonal[SolveIndex]:=fSolveStorage[SolveIndex]+Ord(fSolveRest[SolveIndex]>0);
  fSolveCoupling[SolveIndex]:=0;
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  SolveIndexA:=fSolveIndex[Edge^.StoreyA];
  SolveIndexB:=fSolveIndex[Edge^.StoreyB];
  if (SolveIndexA<0) and (SolveIndexB<0) then begin
   continue;
  end;
  // A fixed transfer replaces the conductance. A correction to a shared transfer keeps the slope of the pipe.
  if fClamped[EdgeIndex] or (fClampValue[EdgeIndex]<>0) then begin
   Term:=(fClampValue[EdgeIndex]*FixedOne)*SolveFractionOne;
   if SolveIndexA>=0 then begin
    WideAdd(Sums[SolveIndexA],-Term);
   end;
   if SolveIndexB>=0 then begin
    WideAdd(Sums[SolveIndexB],Term);
   end;
   if fClamped[EdgeIndex] then begin
    continue;
   end;
  end;
  case fKinds[EdgeIndex] of
   TEdgeKind.Pressure:begin
    Conductance:=Edge^.Conductance*fParameters.PressureConductanceFactor;
    CheckConductance(Conductance);
    inc(fSolveDiagonal[SolveIndexA],Conductance);
    inc(fSolveDiagonal[SolveIndexB],Conductance);
    inc(fSolveCoupling[SolveIndexA],Conductance);
    inc(fSolveCoupling[SolveIndexB],Conductance);
    OldFlow:=Edge^.FlowAB-Edge^.FlowBA;
    Term:=(fParameters.PressureAttenuation*OldFlow)*SolveFractionOne;
    WideAdd(Sums[SolveIndexA],-Term);
    WideAdd(Sums[SolveIndexB],Term);
   end;
   TEdgeKind.Fixed:begin
    CheckConductance(Edge^.Conductance);
    if Edge^.PressurizedA then begin
     inc(fSolveDiagonal[SolveIndexA],Edge^.Conductance);
    end else begin
     inc(fSolveDiagonal[SolveIndexB],Edge^.Conductance);
    end;
   end;
   TEdgeKind.Inflow:begin
    CheckConductance(Edge^.Conductance);
    Term:=(Edge^.Conductance*(Edge^.FixedHead-TpvInt64(Edge^.Low)))*SolveFractionOne;
    if Edge^.PressurizedA then begin
     WideAdd(Sums[SolveIndexA],Term);
    end else begin
     WideAdd(Sums[SolveIndexB],Term);
    end;
   end;
   else begin
   end;
  end;
 end;
 // The right sides within the range of the residual (a deficit and flows of the step within it, never reached by
 // water that fits into its storeys)
 for SolveIndex:=0 to aCountSolve-1 do begin
  if not WideFits(Sums[SolveIndex]) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Right side of a storey out of the range of the pressure solve');
  end;
  fSolveConstant[SolveIndex]:=WideValue(Sums[SolveIndex]);
 end;
end;

// The Chebyshev cycle of the solve from safe bounds of the spectrum of the system over its diagonal (Gershgorin: from
// the storage and the conductances to free storeys over the diagonal up to one plus the coupling over it): its length
// for a thousandth of the error, and its coefficients in fixed point (replaced by the bounds of every component, see
// SolveComponentChebyshev)
{procedure TpvScene3DPlanetWaterStoreys.PreparePressureCycle(const aCountSolve:TpvInt32);
const Reduction=1e-3;
var SolveIndex,Index:TpvInt32;
    Lower,Upper,Center,HalfWidth,Sigma,Rho,PreviousRho,Root,Rate:TpvDouble;
begin
 Lower:=1.0;
 Upper:=1.0;
 for SolveIndex:=0 to aCountSolve-1 do begin
  Lower:=Min(Lower,((fSolveDiagonal[SolveIndex]-fSolveCoupling[SolveIndex]-Ord(fSolveRest[SolveIndex]>0))+
                    (fSolveRest[SolveIndex]/fParameters.KappaInverse))/fSolveDiagonal[SolveIndex]);
  Upper:=Max(Upper,(fSolveDiagonal[SolveIndex]+fSolveCoupling[SolveIndex])/fSolveDiagonal[SolveIndex]);
 end;
 Lower:=Max(Lower,1e-9);
 Center:=(Lower+Upper)*0.5;
 HalfWidth:=Max((Upper-Lower)*0.5,Center*1e-6);
 Root:=sqrt(Upper/Lower);
 Rate:=(Root-1.0)/(Root+1.0);
 if Rate<=1e-6 then begin
  fSolveCycle:=1;
 end else begin
  fSolveCycle:=Min(Max(TpvInt32(Ceil(ln(2.0/Reduction)/(-ln(Rate)))),1),SolveCycleLimit);
 end;
 if length(fSolveCoefficients)<fSolveCycle then begin
  SetLength(fSolveCoefficients,fSolveCycle);
  SetLength(fSolveMomentum,fSolveCycle);
 end;
 Sigma:=Center/HalfWidth;
 PreviousRho:=1.0/Sigma;
 fSolveMomentum[0]:=0;
 fSolveCoefficients[0]:=Min(Round(SolveCoefficientOne/Center),SolveCoefficientLimit);
 for Index:=1 to fSolveCycle-1 do begin
  Rho:=1.0/((2.0*Sigma)-PreviousRho);
  fSolveMomentum[Index]:=Min(Round((Rho*PreviousRho)*SolveCoefficientOne),SolveCoefficientLimit);
  fSolveCoefficients[Index]:=Min(Round(((2.0*Rho)/HalfWidth)*SolveCoefficientOne),SolveCoefficientLimit);
  PreviousRho:=Rho;
 end;
end;}

// The residual of a storey of the solve at the current heads (see BuildPressureSystem)
function TpvScene3DPlanetWaterStoreys.PressureResidual(const aSolveIndex:TpvInt32):TpvInt64;
var StoreyIndex,AdjacencyIndex,EdgeIndex,Other:TpvInt32;
    Storey:PStorey;
    Edge:PEdge;
    Head,Above:TpvInt64;
    Sum:TWideSum;
begin
 // Summed wide (every term within 2^62: conductances within SolveConductanceLimit, heads within SolveHeadLimit), the
 // residual saturated within 2^62 (a correction of a step is bounded anyway, the check is on the residual itself)
 StoreyIndex:=fSolveStoreys[aSolveIndex];
 Storey:=@fStoreys[StoreyIndex];
 Head:=fSolveCurrent[aSolveIndex];
 Above:=Head-fSolveCeiling[aSolveIndex];
 WideClear(Sum);
 WideAdd(Sum,fSolveConstant[aSolveIndex]);
 WideAdd(Sum,-(fSolveStorage[aSolveIndex]*Above));
 WideAdd(Sum,-DivideFloor(fSolveRest[aSolveIndex]*Above,fParameters.KappaInverse));
 for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
  EdgeIndex:=fAdjacency[AdjacencyIndex];
  if fClamped[EdgeIndex] then begin
   continue;
  end;
  Edge:=@fEdges[EdgeIndex];
  case fKinds[EdgeIndex] of
   TEdgeKind.Pressure:begin
    if Edge^.StoreyA=StoreyIndex then begin
     Other:=Edge^.StoreyB;
    end else begin
     Other:=Edge^.StoreyA;
    end;
    WideAdd(Sum,-((Edge^.Conductance*fParameters.PressureConductanceFactor)*(Head-fSolveCurrent[fSolveIndex[Other]])));
   end;
   TEdgeKind.Fixed:begin
    WideAdd(Sum,-(Edge^.Conductance*(Head-(Edge^.FixedHead*SolveFractionOne))));
   end;
   else begin
   end;
  end;
 end;
 result:=WideValue(Sum);
end;

// The implicit solve to the tolerance: Chebyshev cycles of Jacobi steps (all residuals at the current heads, then all
// heads), the residual checked before and after every cycle on exactly the heads that are taken; the error of a head
// is its residual over its storage (replaced by the solve per component below)
{procedure TpvScene3DPlanetWaterStoreys.SolvePressure(const aCountSolve:TpvInt32);
var SolveIndex,Index:TpvInt32;
    Residual,Weight,Error,MaximumError,Correction,Direction:TpvInt64;
begin
 BuildPressureSystem(aCountSolve);
 PreparePressureCycle(aCountSolve);
 fSolveIterations:=0;
 repeat
  MaximumError:=0;
  for SolveIndex:=0 to aCountSolve-1 do begin
   Residual:=PressureResidual(SolveIndex);
   fSolveResidual[SolveIndex]:=Residual;
   // The weight apart from the division of the error (an optimizing compiler mixed both divisions up in one term)
   Weight:=Max(TpvInt64(1),fSolveStorage[SolveIndex]);
   Weight:=Weight*SolveFractionOne;
   Error:=abs(Residual) div Weight;
   if MaximumError<Error then begin
    MaximumError:=Error;
   end;
  end;
  if MaximumError<=fParameters.Tolerance then begin
   if fLastResidual<MaximumError then begin
    fLastResidual:=MaximumError;
   end;
   break;
  end;
  if fSolveIterations>=fParameters.Iterations then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Pressure solve not converged after %d iterations (error %d)',[fSolveIterations,MaximumError]);
  end;
  for Index:=0 to fSolveCycle-1 do begin
   if Index>0 then begin
    for SolveIndex:=0 to aCountSolve-1 do begin
     fSolveResidual[SolveIndex]:=PressureResidual(SolveIndex);
    end;
   end;
   for SolveIndex:=0 to aCountSolve-1 do begin
    Correction:=Min(Max(DivideRound(fSolveResidual[SolveIndex],fSolveDiagonal[SolveIndex]),-SolveHeadLimit),SolveHeadLimit);
    if Index=0 then begin
     Direction:=DivideRound(fSolveCoefficients[0]*Correction,SolveCoefficientOne);
    end else begin
     Direction:=DivideRound((fSolveMomentum[Index]*fSolveDirection[SolveIndex])+(fSolveCoefficients[Index]*Correction),SolveCoefficientOne);
    end;
    fSolveDirection[SolveIndex]:=Min(Max(Direction,-SolveHeadLimit),SolveHeadLimit);
   end;
   for SolveIndex:=0 to aCountSolve-1 do begin
    fSolveCurrent[SolveIndex]:=Min(Max(fSolveCurrent[SolveIndex]+fSolveDirection[SolveIndex],-SolveHeadLimit),SolveHeadLimit);
   end;
   inc(fSolveIterations);
  end;
 until false;
 inc(fLastIterations,fSolveIterations);
end;}

// The components of the solve: its storeys connected by pressure edges outside of the active set, each as the list of
// its solve indices in ascending order, the components in the order of their smallest index
procedure TpvScene3DPlanetWaterStoreys.FindPressureComponents(const aCountSolve:TpvInt32);
var SolveIndex,EdgeIndex,RootA,RootB,Component:TpvInt32;
    Edge:PEdge;
    Identities:TInt32Array;

 function Find(const aIndex:TpvInt32):TpvInt32;
 //var Steps:TpvInt32;
 var Index,Next:TpvInt32;
     Fault:Boolean;
 begin
  //result:=aIndex;
  //// As many links as solve indices at most, see wpRoot
  //Steps:=0;
  //while fComponentParents[result]<>result do begin
  // if Steps>aCountSolve then begin
  //  raise EpvScene3DPlanetWaterStoreys.CreateFmt('Broken link of the pressure component of solve index %d',[aIndex]);
  // end;
  // fComponentParents[result]:=fComponentParents[fComponentParents[result]];
  // result:=fComponentParents[result];
  // inc(Steps);
  //end;
  // Check before compression. Halving a cycle of length two would turn
  // it into a root and would hide the broken link.
  result:=GuardedRoot(fComponentParents,aIndex,aCountSolve,Fault);
  if Fault then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Broken link of the pressure component of solve index %d',[aIndex]);
  end;
  Index:=aIndex;
  while fComponentParents[Index]<>result do begin
   Next:=fComponentParents[Index];
   fComponentParents[Index]:=result;
   Index:=Next;
  end;
 end;

begin
 if length(fComponentParents)<aCountSolve then begin
  SetLength(fComponentParents,aCountSolve+64);
  SetLength(fComponentNodes,aCountSolve+64);
 end;
 if length(fComponentFirst)<(aCountSolve+1) then begin
  SetLength(fComponentFirst,aCountSolve+65);
 end;
 for SolveIndex:=0 to aCountSolve-1 do begin
  fComponentParents[SolveIndex]:=SolveIndex;
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  if (fKinds[EdgeIndex]=TEdgeKind.Pressure) and not fClamped[EdgeIndex] then begin
   Edge:=@fEdges[EdgeIndex];
   RootA:=Find(fSolveIndex[Edge^.StoreyA]);
   RootB:=Find(fSolveIndex[Edge^.StoreyB]);
   if RootA<RootB then begin
    fComponentParents[RootB]:=RootA;
   end else if RootB<RootA then begin
    fComponentParents[RootA]:=RootB;
   end;
  end;
 end;
 // The smallest index of a component is its root (every union keeps the smaller root), so the components are
 // numbered in ascending order of their roots
 Identities:=nil;
 SetLength(Identities,aCountSolve);
 fCountComponents:=0;
 for SolveIndex:=0 to aCountSolve-1 do begin
  if Find(SolveIndex)=SolveIndex then begin
   Identities[SolveIndex]:=fCountComponents;
   fComponentFirst[fCountComponents]:=0;
   inc(fCountComponents);
  end;
 end;
 for SolveIndex:=0 to aCountSolve-1 do begin
  inc(fComponentFirst[Identities[Find(SolveIndex)]]);
 end;
 RootA:=0;
 for Component:=0 to fCountComponents-1 do begin
  RootB:=fComponentFirst[Component];
  fComponentFirst[Component]:=RootA;
  inc(RootA,RootB);
 end;
 fComponentFirst[fCountComponents]:=RootA;
 // Filled in ascending order of the solve indices, the firsts as cursors and back from the ends afterwards
 for SolveIndex:=0 to aCountSolve-1 do begin
  Component:=Identities[Find(SolveIndex)];
  RootA:=fComponentFirst[Component];
  fComponentNodes[RootA]:=SolveIndex;
  fComponentFirst[Component]:=RootA+1;
 end;
 for Component:=fCountComponents-1 downto 1 do begin
  fComponentFirst[Component]:=fComponentFirst[Component-1];
 end;
 fComponentFirst[0]:=0;
end;

// The steps of a Chebyshev cycle over the bounds of a spectrum for a thousandth of the error
{class function TpvScene3DPlanetWaterStoreys.ChebyshevSteps(const aLower,aUpper:TpvDouble):TpvInt32;
const Reduction=1e-3;
var Root,Rate:TpvDouble;
begin
 Root:=sqrt(aUpper/Max(aLower,1e-9));
 Rate:=(Root-1.0)/(Root+1.0);
 if Rate<=1e-6 then begin
  result:=1;
 end else begin
  result:=Min(Max(TpvInt32(Ceil(ln(2.0/Reduction)/(-ln(Rate)))),1),SolveCycleLimit);
 end;
end;

// The coefficients of a Chebyshev cycle of aSteps steps over the bounds of a spectrum in fixed point: the share of
// the direction before and of the correction of the diagonal for every step
class procedure TpvScene3DPlanetWaterStoreys.ChebyshevCoefficients(const aLower,aUpper:TpvDouble;const aSteps:TpvInt32;var aMomentum,aCoefficients:TInt64Array);
var Index:TpvInt32;
    Lower,Center,HalfWidth,Sigma,Rho,PreviousRho:TpvDouble;
begin
 if length(aMomentum)<aSteps then begin
  SetLength(aMomentum,aSteps);
  SetLength(aCoefficients,aSteps);
 end;
 Lower:=Max(aLower,1e-9);
 Center:=(Lower+aUpper)*0.5;
 HalfWidth:=Max((aUpper-Lower)*0.5,Center*1e-6);
 Sigma:=Center/HalfWidth;
 PreviousRho:=1.0/Sigma;
 aMomentum[0]:=0;
 aCoefficients[0]:=Min(Round(SolveCoefficientOne/Center),SolveCoefficientLimit);
 for Index:=1 to aSteps-1 do begin
  Rho:=1.0/((2.0*Sigma)-PreviousRho);
  aMomentum[Index]:=Min(Round((Rho*PreviousRho)*SolveCoefficientOne),SolveCoefficientLimit);
  aCoefficients[Index]:=Min(Round(((2.0*Rho)/HalfWidth)*SolveCoefficientOne),SolveCoefficientLimit);
  PreviousRho:=Rho;
 end;
end;}

const SpectrumOne=TpvInt64(1) shl 46;
      SpectrumMinimum=TpvInt64(70368); // 1e-9 in Q46

// A nonnegative ratio at most two, in Q46. Round down, to nearest (ties up), or up. Split the
// fractional bits into chunks that leave the remainder in a positive signed word on every CPU.
function SpectrumRatio(const aNumerator,aDenominator:TpvInt64;const aRounding:TpvInt32):TpvInt64;
var Bits,Shift:TpvInt32;
    Remainder,Digit:TpvInt64;
begin
 if aNumerator<(TpvInt64(1) shl 17) then begin
  Remainder:=aNumerator shl 46;
  result:=Remainder div aDenominator;
  dec(Remainder,result*aDenominator);
 end else begin
  result:=aNumerator div aDenominator;
  Remainder:=aNumerator-(result*aDenominator);
  Bits:=46;
  if aDenominator<=(TpvInt64(1) shl 40) then begin
   Shift:=23;
  end else begin
   Shift:=16;
   while (Shift>1) and (aDenominator>(TpvInt64(1) shl (63-Shift))) do begin
    dec(Shift);
   end;
  end;
  repeat
   Shift:=Min(Shift,Bits);
   Remainder:=Remainder shl Shift;
   Digit:=Remainder div aDenominator;
   dec(Remainder,Digit*aDenominator);
   result:=(result shl Shift)+Digit;
   dec(Bits,Shift);
  until Bits=0;
 end;
 if ((aRounding>0) and (Remainder>0)) or ((aRounding=0) and (Remainder>=(aDenominator-Remainder))) then begin
  inc(result);
 end;
end;

function SpectrumProduct(const aLeft,aRight,aBias:TpvInt64):TpvInt64;
var Product:TpvVolumeUInt128;
begin
 Product:=TpvVolumeArithmetic.U128Mul64(aLeft,aRight);
 Product:=TpvVolumeArithmetic.U128Add(Product,TpvVolumeArithmetic.U128(0,aBias));
 result:=TpvInt64((Product.Hi shl 18) or (Product.Lo shr 46));
end;

// Gershgorin bounds rounded outwards, including the fractional storage in the fine diagonal.
procedure SpectrumBounds(const aStorage,aDiagonal,aRest,aKappa:TpvInt64;var aLower,aUpper:TpvInt64);
var Lower:TpvInt64;
begin
 if aRest=0 then begin
  Lower:=SpectrumRatio(aStorage,aDiagonal,-1);
 end else begin
  Lower:=SpectrumRatio(((aStorage-1)*aKappa)+aRest,aDiagonal*aKappa,-1);
 end;
 aLower:=Min(aLower,Lower);
 aUpper:=Max(aUpper,SpectrumOne+SpectrumRatio(aDiagonal-aStorage,aDiagonal,1));
end;

// First n with 2000 * rate^n <= 1. Round the rate and its successive powers up to keep the bound.
class function TpvScene3DPlanetWaterStoreys.ChebyshevSteps(const aLower,aUpper:TpvInt64):TpvInt32;
var LowerRoot,UpperRoot,Rate,Power:TpvInt64;
    Square:TpvVolumeUInt128;
begin
 if aUpper=aLower then begin
  result:=1;
  exit;
 end;
 Square:=TpvVolumeArithmetic.U128ShiftLeft(TpvVolumeArithmetic.U128(0,Max(aLower,SpectrumMinimum)),46);
 LowerRoot:=TpvInt64(TpvVolumeArithmetic.ISqrt128(Square));
 Square:=TpvVolumeArithmetic.U128ShiftLeft(TpvVolumeArithmetic.U128(0,aUpper),46);
 UpperRoot:=TpvInt64(TpvVolumeArithmetic.ISqrt128(Square));
 if TpvVolumeArithmetic.U128Compare(TpvVolumeArithmetic.U128Mul64(UpperRoot,UpperRoot),Square)<0 then begin
  inc(UpperRoot);
 end;
 Rate:=SpectrumRatio(UpperRoot-LowerRoot,UpperRoot+LowerRoot,1);
 Power:=Rate;
 result:=1;
 while ((2000*Power)>SpectrumOne) and (result<SolveCycleLimit) do begin
  Power:=SpectrumProduct(Power,Rate,SpectrumOne-1);
  inc(result);
 end;
end;

// With T = half width / center and Q = rho / T, Q starts at one and each following Q is
// 1 / (2 - T^2 * Q). This avoids a large reciprocal when the interval is narrow.
class procedure TpvScene3DPlanetWaterStoreys.ChebyshevCoefficients(const aLower,aUpper:TpvInt64;const aSteps:TpvInt32;var aMomentum,aCoefficients:TInt64Array);
var Index:TpvInt32;
    Lower,Center,Ratio,Square,Q,Factor:TpvInt64;
    Scaled:TpvUInt64;
begin
 if length(aMomentum)<aSteps then begin
  SetLength(aMomentum,aSteps);
  SetLength(aCoefficients,aSteps);
 end;
 Lower:=Max(aLower,SpectrumMinimum);
 Center:=(Lower+aUpper+1) shr 1;
 Ratio:=SpectrumRatio(aUpper-Lower,aUpper+Lower,0);
 Square:=Max(TpvInt64(70),SpectrumProduct(Ratio,Ratio,SpectrumOne shr 1));
 Q:=SpectrumOne;
 for Index:=0 to aSteps-1 do begin
  if Index=0 then begin
   Factor:=SpectrumOne;
  end else begin
   Q:=SpectrumRatio(SpectrumOne,(2*SpectrumOne)-SpectrumProduct(Square,Q,SpectrumOne shr 1),0);
   Factor:=2*Q;
  end;
  aMomentum[Index]:=Min(((Factor-SpectrumOne)+(TpvInt64(1) shl 29)) shr 30,SolveCoefficientLimit);
  // The numerator including the rounding term can cross the signed limit for a very wide spectrum.
  Scaled:=(TpvUInt64(Factor)*SolveCoefficientOne)+TpvUInt64(Center shr 1);
  aCoefficients[Index]:=Min(TpvInt64(Scaled div TpvUInt64(Center)),SolveCoefficientLimit);
 end;
end;

// The largest error of a head of a component (its residual over its storage, see SolvePressure), the residuals kept;
// at or below the tolerance it counts as the error left by the solve
function TpvScene3DPlanetWaterStoreys.ComponentError(const aComponent:TpvInt32):TpvInt64;
var Index,SolveIndex:TpvInt32;
    Residual,Weight,Error:TpvInt64;
begin
 result:=0;
 for Index:=fComponentFirst[aComponent] to fComponentFirst[aComponent+1]-1 do begin
  SolveIndex:=fComponentNodes[Index];
  Residual:=PressureResidual(SolveIndex);
  fSolveResidual[SolveIndex]:=Residual;
  // The weight apart from the division of the error (an optimizing compiler mixed both divisions up in one term)
  Weight:=Max(TpvInt64(1),fSolveStorage[SolveIndex]);
  Weight:=Weight*SolveFractionOne;
  Error:=abs(Residual) div Weight;
  if result<Error then begin
   result:=Error;
  end;
 end;
 if (result<=fParameters.Tolerance) and (fLastResidual<result) then begin
  fLastResidual:=result;
 end;
end;

// A component by Chebyshev cycles of Jacobi steps (all residuals at the current heads, then all heads) over the
// bounds of its spectrum (Gershgorin: from the storage and the conductances to free storeys over the diagonal up to
// one plus the coupling over it), the residual checked before and after every cycle on exactly the heads taken
//procedure TpvScene3DPlanetWaterStoreys.SolveComponentChebyshev(const aComponent:TpvInt32);
procedure TpvScene3DPlanetWaterStoreys.SolveComponentChebyshev(const aComponent:TpvInt32;const aTolerance:TpvInt64);
var Index,Step,SolveIndex,First,Last:TpvInt32;
    //Lower,Upper:TpvDouble;
    Lower,Upper:TpvInt64;
    Correction,Direction:TpvInt64;
begin
 First:=fComponentFirst[aComponent];
 Last:=fComponentFirst[aComponent+1]-1;
 //Lower:=1.0;
 //Upper:=1.0;
 Lower:=SpectrumOne;
 Upper:=SpectrumOne;
 for Index:=First to Last do begin
  SolveIndex:=fComponentNodes[Index];
  {Lower:=Min(Lower,((fSolveDiagonal[SolveIndex]-fSolveCoupling[SolveIndex]-Ord(fSolveRest[SolveIndex]>0))+
                    (fSolveRest[SolveIndex]/fParameters.KappaInverse))/fSolveDiagonal[SolveIndex]);
  Upper:=Max(Upper,(fSolveDiagonal[SolveIndex]+fSolveCoupling[SolveIndex])/fSolveDiagonal[SolveIndex]);}
  SpectrumBounds(fSolveDiagonal[SolveIndex]-fSolveCoupling[SolveIndex],fSolveDiagonal[SolveIndex],
                 fSolveRest[SolveIndex],fParameters.KappaInverse,Lower,Upper);
 end;
 fSolveCycle:=ChebyshevSteps(Lower,Upper);
 ChebyshevCoefficients(Lower,Upper,fSolveCycle,fSolveMomentum,fSolveCoefficients);
 fSolveIterations:=0;
 //while ComponentError(aComponent)>fParameters.Tolerance do begin
 while ComponentError(aComponent)>aTolerance do begin
  // Rounding can make successive cycles alternate between the same two head vectors.
  // After three unsuccessful cycles, damp each restart with one Jacobi step. All rows
  // use the residuals just recorded at the same heads. Round the half step only once.
  if (fSolveIterations>=(3*fSolveCycle)) and (fSolveIterations<fParameters.Iterations) then begin
   for Index:=First to Last do begin
    SolveIndex:=fComponentNodes[Index];
    Correction:=DivideRound(fSolveResidual[SolveIndex],2*fSolveDiagonal[SolveIndex]);
    fSolveCurrent[SolveIndex]:=Min(Max(fSolveCurrent[SolveIndex]+Correction,-SolveHeadLimit),SolveHeadLimit);
   end;
   inc(fSolveIterations);
   inc(fLastWork,(Last-First)+1);
   inc(fLastSweeps);
   // The next cycle must start with the residuals of the damped heads.
   if ComponentError(aComponent)<=aTolerance then begin
    break;
   end;
  end;
  if fSolveIterations>=fParameters.Iterations then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Pressure solve not converged after %d iterations',[fSolveIterations]);
  end;
  for Step:=0 to fSolveCycle-1 do begin
   if Step>0 then begin
    for Index:=First to Last do begin
     fSolveResidual[fComponentNodes[Index]]:=PressureResidual(fComponentNodes[Index]);
    end;
   end;
   for Index:=First to Last do begin
    SolveIndex:=fComponentNodes[Index];
    Correction:=Min(Max(DivideRound(fSolveResidual[SolveIndex],fSolveDiagonal[SolveIndex]),-SolveHeadLimit),SolveHeadLimit);
    if Step=0 then begin
     Direction:=DivideRound(fSolveCoefficients[0]*Correction,SolveCoefficientOne);
    end else begin
     Direction:=DivideRound((fSolveMomentum[Step]*fSolveDirection[SolveIndex])+(fSolveCoefficients[Step]*Correction),SolveCoefficientOne);
    end;
    fSolveDirection[SolveIndex]:=Min(Max(Direction,-SolveHeadLimit),SolveHeadLimit);
   end;
   for Index:=First to Last do begin
    SolveIndex:=fComponentNodes[Index];
    fSolveCurrent[SolveIndex]:=Min(Max(fSolveCurrent[SolveIndex]+fSolveDirection[SolveIndex],-SolveHeadLimit),SolveHeadLimit);
   end;
   inc(fSolveIterations);
   inc(fLastWork,(Last-First)+1);
   inc(fLastSweeps);
  end;
 end;
 inc(fLastIterations,fSolveIterations);
end;

// The levels of the multigrid of a component. The finest are its storeys with the conductances of their pressure
// edges outside of the active set. A coarser level aggregates the nodes of the level below by a handshake (every node
// picks the neighbor of the largest conductance, ties by a mixed number of the pair, then the smaller index; two that
// pick each other are a pair, a
// node whose pick is in a pair joins it), numbered in ascending order of their smallest node; its storage is the sum
// of their storages, its conductances the sums of those between different aggregates (Galerkin with constant
// prolongation), its rows scaled down by a shift so that every diagonal stays within 2^20. Levels stop at one node,
// at no conductance or when fewer than a tenth of the nodes go. Each level smooths by Chebyshev over the upper part of
// its spectrum, the coarsest solves by a cycle over all of it.
procedure TpvScene3DPlanetWaterStoreys.BuildLevels(const aComponent:TpvInt32);
const DiagonalLimit=TpvInt64(1048576);
var LevelIndex,Index,Node,Target,AdjacencyIndex,EdgeIndex,Other,Root,Count,Entry,Last,Inserted,Shift:TpvInt32;
    Level,Coarse:PSolveLevel;
    Edge:PEdge;
    Best,Roots,Identities:TInt32Array;
    Weight,BestWeight,Largest,Priority,BestPriority:TpvInt64;
    //Lower,Upper:TpvDouble;
    Lower,Upper,Rest:TpvInt64;
    Matched:TBooleanArray;

 procedure Allocate(const aLevel:PSolveLevel;const aCount:TpvInt32);
 begin
  aLevel^.Count:=aCount;
  aLevel^.CountAggregates:=0;
  if length(aLevel^.Storage)<aCount then begin
   SetLength(aLevel^.Nodes,aCount);
   SetLength(aLevel^.Storage,aCount);
   SetLength(aLevel^.Diagonal,aCount);
   SetLength(aLevel^.Coupling,aCount);
   SetLength(aLevel^.Aggregate,aCount);
   SetLength(aLevel^.RightSide,aCount);
   SetLength(aLevel^.Value,aCount);
   SetLength(aLevel^.Residual,aCount);
   SetLength(aLevel^.Direction,aCount);
  end;
  if length(aLevel^.Offsets)<(aCount+1) then begin
   SetLength(aLevel^.Offsets,aCount+1);
  end;
 end;

begin
 Count:=fComponentFirst[aComponent+1]-fComponentFirst[aComponent];
 if length(fLevels)<1 then begin
  SetLength(fLevels,SolveLevelLimit);
 end;

 // The finest level: the storeys of the component (fComponentParents as the map from a solve index to its node)
 Level:=@fLevels[0];
 Allocate(Level,Count);
 Level^.Shift:=0;
 for Node:=0 to Count-1 do begin
  Level^.Nodes[Node]:=fComponentNodes[fComponentFirst[aComponent]+Node];
  fComponentParents[Level^.Nodes[Node]]:=Node;
 end;
 Entry:=0;
 for Node:=0 to Count-1 do begin
  Index:=Level^.Nodes[Node];
  Level^.Offsets[Node]:=Entry;
  Level^.Diagonal[Node]:=fSolveDiagonal[Index];
  Level^.Coupling[Node]:=fSolveCoupling[Index];
  Level^.Storage[Node]:=fSolveDiagonal[Index]-fSolveCoupling[Index];
  for AdjacencyIndex:=fStoreys[fSolveStoreys[Index]].FirstEdge to (fStoreys[fSolveStoreys[Index]].FirstEdge+fStoreys[fSolveStoreys[Index]].CountEdges)-1 do begin
   EdgeIndex:=fAdjacency[AdjacencyIndex];
   if (fKinds[EdgeIndex]=TEdgeKind.Pressure) and not fClamped[EdgeIndex] then begin
    Edge:=@fEdges[EdgeIndex];
    if Edge^.StoreyA=fSolveStoreys[Index] then begin
     Other:=Edge^.StoreyB;
    end else begin
     Other:=Edge^.StoreyA;
    end;
    if length(Level^.Targets)<=Entry then begin
     SetLength(Level^.Targets,(Entry*2)+64);
     SetLength(Level^.Weights,(Entry*2)+64);
    end;
    Level^.Targets[Entry]:=fComponentParents[fSolveIndex[Other]];
    Level^.Weights[Entry]:=Edge^.Conductance*fParameters.PressureConductanceFactor;
    inc(Entry);
   end;
  end;
 end;
 Level^.Offsets[Count]:=Entry;

 Best:=nil;
 Roots:=nil;
 Identities:=nil;
 Matched:=nil;
 fCountLevels:=1;
 while fCountLevels<SolveLevelLimit do begin
  Level:=@fLevels[fCountLevels-1];
  Count:=Level^.Count;
  if (Count<=1) or (Level^.Offsets[Count]=0) then begin
   break;
  end;
  if length(Best)<Count then begin
   SetLength(Best,Count);
   SetLength(Roots,Count);
   SetLength(Identities,Count);
   SetLength(Matched,Count);
  end;
  // The handshake
  for Node:=0 to Count-1 do begin
   Best[Node]:=-1;
   BestWeight:=0;
   BestPriority:=-1;
   for Entry:=Level^.Offsets[Node] to Level^.Offsets[Node+1]-1 do begin
    Target:=Level^.Targets[Entry];
    Weight:=Level^.Weights[Entry];
    // Equal conductances (a regular grid) ordered by a mixed number of the pair, the same seen from both nodes, so
    // that the strongest edge around is picked by both of its nodes
    Priority:=((TpvInt64(Min(Node,Target))*1103515245)+(TpvInt64(Max(Node,Target))*12345)) and $7fffffff;
    if (Weight>BestWeight) or
       ((Weight=BestWeight) and (Weight>0) and ((Priority>BestPriority) or ((Priority=BestPriority) and (Target<Best[Node])))) then begin
     Best[Node]:=Target;
     BestWeight:=Weight;
     BestPriority:=Priority;
    end;
   end;
  end;
  for Node:=0 to Count-1 do begin
   Matched[Node]:=(Best[Node]>=0) and (Best[Best[Node]]=Node);
  end;
  for Node:=0 to Count-1 do begin
   if Matched[Node] then begin
    Roots[Node]:=Min(Node,Best[Node]);
   end else if (Best[Node]>=0) and Matched[Best[Node]] then begin
    Roots[Node]:=Min(Best[Node],Best[Best[Node]]);
   end else begin
    Roots[Node]:=Node;
   end;
  end;
  Level^.CountAggregates:=0;
  for Node:=0 to Count-1 do begin
   if Roots[Node]=Node then begin
    Identities[Node]:=Level^.CountAggregates;
    inc(Level^.CountAggregates);
   end;
  end;
  if (Level^.CountAggregates*10)>(Count*9) then begin
   Level^.CountAggregates:=0;
   break;
  end;
  for Node:=0 to Count-1 do begin
   Level^.Aggregate[Node]:=Identities[Roots[Node]];
  end;

  // The coarser level: storages summed, the conductances between different aggregates per row sorted by target and
  // summed, then the rows scaled down
  Coarse:=@fLevels[fCountLevels];
  Allocate(Coarse,Level^.CountAggregates);
  Level:=@fLevels[fCountLevels-1];
  for Node:=0 to Coarse^.Count-1 do begin
   Coarse^.Storage[Node]:=0;
   Coarse^.Offsets[Node]:=0;
  end;
  for Node:=0 to Count-1 do begin
   inc(Coarse^.Storage[Level^.Aggregate[Node]],Level^.Storage[Node]);
   inc(Coarse^.Offsets[Level^.Aggregate[Node]],Level^.Offsets[Node+1]-Level^.Offsets[Node]);
  end;
  Entry:=0;
  for Node:=0 to Coarse^.Count-1 do begin
   Index:=Coarse^.Offsets[Node];
   Coarse^.Offsets[Node]:=Entry;
   inc(Entry,Index);
  end;
  Coarse^.Offsets[Coarse^.Count]:=Entry;
  if length(Coarse^.Targets)<Entry then begin
   SetLength(Coarse^.Targets,Entry+64);
   SetLength(Coarse^.Weights,Entry+64);
  end;
  for Node:=0 to Coarse^.Count-1 do begin
   Coarse^.Residual[Node]:=Coarse^.Offsets[Node];
  end;
  for Node:=0 to Count-1 do begin
   Root:=Level^.Aggregate[Node];
   for Index:=Level^.Offsets[Node] to Level^.Offsets[Node+1]-1 do begin
    Target:=Level^.Aggregate[Level^.Targets[Index]];
    if Target<>Root then begin
     // Insertion by target into the row of the aggregate, equal targets summed
     Last:=TpvInt32(Coarse^.Residual[Root]);
     Inserted:=Last;
     while (Inserted>Coarse^.Offsets[Root]) and (Coarse^.Targets[Inserted-1]>Target) do begin
      dec(Inserted);
     end;
     if (Inserted>Coarse^.Offsets[Root]) and (Coarse^.Targets[Inserted-1]=Target) then begin
      inc(Coarse^.Weights[Inserted-1],Level^.Weights[Index]);
     end else begin
      for Other:=Last downto Inserted+1 do begin
       Coarse^.Targets[Other]:=Coarse^.Targets[Other-1];
       Coarse^.Weights[Other]:=Coarse^.Weights[Other-1];
      end;
      Coarse^.Targets[Inserted]:=Target;
      Coarse^.Weights[Inserted]:=Level^.Weights[Index];
      Coarse^.Residual[Root]:=Last+1;
     end;
    end;
   end;
  end;
  // The rows compacted (each row ends at its filled length)
  Entry:=0;
  for Node:=0 to Coarse^.Count-1 do begin
   Index:=Coarse^.Offsets[Node];
   Last:=TpvInt32(Coarse^.Residual[Node]);
   Coarse^.Offsets[Node]:=Entry;
   while Index<Last do begin
    Coarse^.Targets[Entry]:=Coarse^.Targets[Index];
    Coarse^.Weights[Entry]:=Coarse^.Weights[Index];
    inc(Entry);
    inc(Index);
   end;
  end;
  Coarse^.Offsets[Coarse^.Count]:=Entry;
  // The shift that keeps every diagonal within the limit
  Largest:=0;
  for Node:=0 to Coarse^.Count-1 do begin
   Weight:=Coarse^.Storage[Node];
   for Index:=Coarse^.Offsets[Node] to Coarse^.Offsets[Node+1]-1 do begin
    inc(Weight,Coarse^.Weights[Index]);
   end;
   Largest:=Max(Largest,Weight);
  end;
  Shift:=0;
  while (Largest shr Shift)>DiagonalLimit do begin
   inc(Shift);
  end;
  Coarse^.Shift:=Shift;
  for Node:=0 to Coarse^.Count-1 do begin
   Coarse^.Storage[Node]:=Max(TpvInt64(1),DivideRound(Coarse^.Storage[Node],TpvInt64(1) shl Shift));
   Coarse^.Coupling[Node]:=0;
   for Index:=Coarse^.Offsets[Node] to Coarse^.Offsets[Node+1]-1 do begin
    Coarse^.Weights[Index]:=DivideRound(Coarse^.Weights[Index],TpvInt64(1) shl Shift);
    inc(Coarse^.Coupling[Node],Coarse^.Weights[Index]);
   end;
   Coarse^.Diagonal[Node]:=Coarse^.Storage[Node]+Coarse^.Coupling[Node];
  end;
  inc(fCountLevels);
 end;

 // The coefficients of every level from the bounds of its spectrum
 for LevelIndex:=0 to fCountLevels-1 do begin
  Level:=@fLevels[LevelIndex];
  //Lower:=1.0;
  //Upper:=1.0;
  Lower:=SpectrumOne;
  Upper:=SpectrumOne;
  for Node:=0 to Level^.Count-1 do begin
   if LevelIndex=0 then begin
    Index:=Level^.Nodes[Node];
    //Lower:=Min(Lower,((Level^.Storage[Node]-Ord(fSolveRest[Index]>0))+(fSolveRest[Index]/fParameters.KappaInverse))/Level^.Diagonal[Node]);
    Rest:=fSolveRest[Index];
   end else begin
    //Lower:=Min(Lower,Level^.Storage[Node]/Level^.Diagonal[Node]);
    Rest:=0;
   end;
   //Upper:=Max(Upper,(Level^.Diagonal[Node]+Level^.Coupling[Node])/Level^.Diagonal[Node]);
   SpectrumBounds(Level^.Storage[Node],Level^.Diagonal[Node],Rest,fParameters.KappaInverse,Lower,Upper);
  end;
  if LevelIndex=(fCountLevels-1) then begin
   Level^.CycleSteps:=ChebyshevSteps(Lower,Upper);
   ChebyshevCoefficients(Lower,Upper,Level^.CycleSteps,Level^.CycleMomentum,Level^.CycleCoefficients);
  end else begin
   //ChebyshevCoefficients(Max(Lower,Upper/SmoothingRange),Upper,fParameters.SmoothingSteps,Level^.SmoothMomentum,Level^.SmoothCoefficients);
   ChebyshevCoefficients(Max(Lower,Upper shr 4),Upper,fParameters.SmoothingSteps,Level^.SmoothMomentum,Level^.SmoothCoefficients);
  end;
 end;
 fLastLevels:=Max(fLastLevels,fCountLevels);
end;

// The residual of a node of a coarser level: its right side less its storage times its value and its conductances
// times the differences of the values
function TpvScene3DPlanetWaterStoreys.LevelResidual(const aLevel,aIndex:TpvInt32):TpvInt64;
var Level:PSolveLevel;
    Entry:TpvInt32;
    Value:TpvInt64;
begin
 Level:=@fLevels[aLevel];
 Value:=Level^.Value[aIndex];
 result:=Level^.RightSide[aIndex]-(Level^.Storage[aIndex]*Value);
 for Entry:=Level^.Offsets[aIndex] to Level^.Offsets[aIndex+1]-1 do begin
  dec(result,Level^.Weights[Entry]*(Value-Level^.Value[Level^.Targets[Entry]]));
 end;
end;

// Chebyshev steps of Jacobi on a level (on the finest the heads of the solve, else the correction of the level)
procedure TpvScene3DPlanetWaterStoreys.SmoothLevel(const aLevel,aSteps:TpvInt32;const aMomentum,aCoefficients:TInt64Array);
var Level:PSolveLevel;
    Step,Node:TpvInt32;
    Correction,Direction:TpvInt64;
begin
 Level:=@fLevels[aLevel];
 for Step:=0 to aSteps-1 do begin
  for Node:=0 to Level^.Count-1 do begin
   if aLevel=0 then begin
    Level^.Residual[Node]:=PressureResidual(Level^.Nodes[Node]);
   end else begin
    Level^.Residual[Node]:=LevelResidual(aLevel,Node);
   end;
  end;
  for Node:=0 to Level^.Count-1 do begin
   Correction:=Min(Max(DivideRound(Level^.Residual[Node],Level^.Diagonal[Node]),-SolveHeadLimit),SolveHeadLimit);
   if Step=0 then begin
    Direction:=DivideRound(aCoefficients[0]*Correction,SolveCoefficientOne);
   end else begin
    Direction:=DivideRound((aMomentum[Step]*Level^.Direction[Node])+(aCoefficients[Step]*Correction),SolveCoefficientOne);
   end;
   Level^.Direction[Node]:=Min(Max(Direction,-SolveHeadLimit),SolveHeadLimit);
  end;
  for Node:=0 to Level^.Count-1 do begin
   if aLevel=0 then begin
    fSolveCurrent[Level^.Nodes[Node]]:=Min(Max(fSolveCurrent[Level^.Nodes[Node]]+Level^.Direction[Node],-SolveHeadLimit),SolveHeadLimit);
   end else begin
    Level^.Value[Node]:=Min(Max(Level^.Value[Node]+Level^.Direction[Node],-SolveHeadLimit),SolveHeadLimit);
   end;
  end;
  inc(fLastWork,Level^.Count);
  inc(fLastSweeps);
 end;
end;

// A V-cycle from a level: smoothing, the residual summed over the aggregates (saturated, scaled down by the shift of
// the coarser level) as the right side of the coarser level, its cycle from a zero correction, the correction of its
// aggregate added to every node, smoothing again; the coarsest level by its cycle alone
procedure TpvScene3DPlanetWaterStoreys.CycleLevel(const aLevel:TpvInt32);
const SumLimit=TpvInt64(4611686018427387904);
var Level,Coarse:PSolveLevel;
    Node,Aggregate:TpvInt32;
    Residual,Sum:TpvInt64;
begin
 Level:=@fLevels[aLevel];
 if aLevel=(fCountLevels-1) then begin
  SmoothLevel(aLevel,Level^.CycleSteps,Level^.CycleMomentum,Level^.CycleCoefficients);
  exit;
 end;
 SmoothLevel(aLevel,fParameters.SmoothingSteps,Level^.SmoothMomentum,Level^.SmoothCoefficients);
 Coarse:=@fLevels[aLevel+1];
 for Node:=0 to Coarse^.Count-1 do begin
  Coarse^.RightSide[Node]:=0;
  Coarse^.Value[Node]:=0;
 end;
 for Node:=0 to Level^.Count-1 do begin
  if aLevel=0 then begin
   Residual:=PressureResidual(Level^.Nodes[Node]);
  end else begin
   Residual:=LevelResidual(aLevel,Node);
  end;
  Residual:=Min(Max(Residual,-SumLimit),SumLimit);
  Aggregate:=Level^.Aggregate[Node];
  Sum:=Min(Max(Coarse^.RightSide[Aggregate]+Residual,-SumLimit),SumLimit);
  Coarse^.RightSide[Aggregate]:=Sum;
 end;
 for Node:=0 to Coarse^.Count-1 do begin
  Coarse^.RightSide[Node]:=DivideRound(Coarse^.RightSide[Node],TpvInt64(1) shl Coarse^.Shift);
 end;
{$ifdef PlanetWaterStoreysSolveTrace}
 if (aLevel=0) and (fSolveIterations>=50) and (fSolveIterations<52) then begin
  for Node:=0 to Level^.Count-1 do begin
   WriteLn('  node ',Node,' head ',fSolveCurrent[Level^.Nodes[Node]] div 256,' residual ',PressureResidual(Level^.Nodes[Node]),
           ' diagonal ',Level^.Diagonal[Node],' storage ',Level^.Storage[Node],' aggregate ',Level^.Aggregate[Node],
           ' solve ',Level^.Nodes[Node],' entries ',Level^.Offsets[Node],'..',Level^.Offsets[Node+1],' first target ',Level^.Targets[Level^.Offsets[Node]]);
  end;
  for Node:=0 to Coarse^.Count-1 do begin
   WriteLn('  coarse ',Node,' right ',Coarse^.RightSide[Node],' diagonal ',Coarse^.Diagonal[Node],' storage ',Coarse^.Storage[Node],
           ' shift ',Coarse^.Shift,' steps ',Coarse^.CycleSteps,' coefficient ',Coarse^.CycleCoefficients[0],' entries ',
           Coarse^.Offsets[Node],'..',Coarse^.Offsets[Node+1],' fine entries ',Level^.Offsets[Level^.Count]);
  end;
 end;
{$endif}
 CycleLevel(aLevel+1);
 Level:=@fLevels[aLevel];
 Coarse:=@fLevels[aLevel+1];
{$ifdef PlanetWaterStoreysSolveTrace}
 if (aLevel=0) and (fSolveIterations>=50) and (fSolveIterations<52) then begin
  for Node:=0 to Coarse^.Count-1 do begin
   WriteLn('  coarse ',Node,' correction ',Coarse^.Value[Node] div 256);
  end;
 end;
{$endif}
 for Node:=0 to Level^.Count-1 do begin
  if aLevel=0 then begin
   fSolveCurrent[Level^.Nodes[Node]]:=Min(Max(fSolveCurrent[Level^.Nodes[Node]]+Coarse^.Value[Level^.Aggregate[Node]],-SolveHeadLimit),SolveHeadLimit);
  end else begin
   Level^.Value[Node]:=Min(Max(Level^.Value[Node]+Coarse^.Value[Level^.Aggregate[Node]],-SolveHeadLimit),SolveHeadLimit);
  end;
 end;
 SmoothLevel(aLevel,fParameters.SmoothingSteps,Level^.SmoothMomentum,Level^.SmoothCoefficients);
end;

// A component by V-cycles of its multigrid until its residual is within the tolerance (checked on the heads taken)
//procedure TpvScene3DPlanetWaterStoreys.SolveComponentMultigrid(const aComponent:TpvInt32);
procedure TpvScene3DPlanetWaterStoreys.SolveComponentMultigrid(const aComponent:TpvInt32;const aTolerance:TpvInt64);
var Node,SolveIndex:TpvInt32;
    Current,Error,NextError:TpvInt64;
    Predict:Boolean;
    Fine:PSolveLevel;
begin
 BuildLevels(aComponent);
 Fine:=@fLevels[0];
 Predict:=false;
 fSolveIterations:=0;
 //while ComponentError(aComponent)>fParameters.Tolerance do begin
 Error:=ComponentError(aComponent);
 //while Error>fParameters.Tolerance do begin
 while Error>aTolerance do begin
  if fSolveIterations>=fParameters.Iterations then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Pressure solve not converged after %d cycles',[fSolveIterations]);
  end;
{$ifdef PlanetWaterStoreysSolveTrace}
  if (fSolveIterations>=50) and (fSolveIterations<56) then begin
   WriteLn('multigrid: component of ',fLevels[0].Count,' nodes, ',fCountLevels,' levels (',fLevels[fCountLevels-1].Count,
           ' coarsest, ',fLevels[fCountLevels-1].CycleSteps,' steps), cycle ',fSolveIterations,' error ',ComponentError(aComponent));
  end;
{$endif}
  // Only coarse levels use Value for corrections. On the fine level it holds the previous input of this solve.
  for Node:=0 to Fine^.Count-1 do begin
   SolveIndex:=Fine^.Nodes[Node];
   Current:=fSolveCurrent[SolveIndex];
   if Predict then begin
    fSolveCurrent[SolveIndex]:=Min(Max(Current+DivideRound(3*(Current-Fine^.Value[Node]),8),-SolveHeadLimit),SolveHeadLimit);
   end;
   Fine^.Value[Node]:=Current;
  end;
  CycleLevel(0);
  inc(fSolveIterations);
  NextError:=ComponentError(aComponent);
  if Predict and (NextError>Error) then begin
   // Count the rejected cycle and retry from the better iterate without extrapolation.
   for Node:=0 to Fine^.Count-1 do begin
    fSolveCurrent[Fine^.Nodes[Node]]:=Fine^.Value[Node];
   end;
   Predict:=false;
  end else begin
   Predict:=NextError<=Error;
   Error:=NextError;
  end;
 end;
 inc(fLastIterations,fSolveIterations);
end;

// The implicit solve to the tolerance, every component of the system on its own (see Parameters.Solver)
//procedure TpvScene3DPlanetWaterStoreys.SolvePressure(const aCountSolve:TpvInt32);
procedure TpvScene3DPlanetWaterStoreys.SolvePressure(const aCountSolve:TpvInt32;const aRefine:TBooleanArray);
var Component,Index:TpvInt32;
    Tolerance:TpvInt64;
begin
 BuildPressureSystem(aCountSolve);
 FindPressureComponents(aCountSolve);
 for Component:=0 to fCountComponents-1 do begin
  Tolerance:=fParameters.Tolerance;
  if length(aRefine)>0 then begin
   // Opening or fixing a pipe can change the components. Follow the affected rows in the current system.
   for Index:=fComponentFirst[Component] to fComponentFirst[Component+1]-1 do begin
    if aRefine[fComponentNodes[Index]] then begin
     Tolerance:=Tolerance div 2;
     break;
    end;
   end;
   // Do not rebuild a hierarchy for a component whose solution is still valid.
   if ComponentError(Component)<=Tolerance then begin
    continue;
   end;
  end;
  if fParameters.Solver=SolverMultigrid then begin
   //SolveComponentMultigrid(Component);
   SolveComponentMultigrid(Component,Tolerance);
  end else begin
   //SolveComponentChebyshev(Component);
   SolveComponentChebyshev(Component,Tolerance);
  end;
 end;
end;

// One step of the water of the storeys, see the unit comment. In rounds: a round classifies the storeys (pressurized
// at the start, and those that the round before filled beyond their ceiling within the step), moves the water of the
// edges between free storeys as pipes and solves the heads of the pressurized storeys implicitly to the tolerance,
// the branch of every edge at a free storey decided on the solved heads (after the last branch round the branches stay
// as the last solve had them). Limit the uncut outflows per lip and net receipts per storey. Change the most
// violated constraint of every basin first. An edge whose fixed transfer fails its next check returns to the
// linear system with its slope intact and a damped correction on the right side. Continue until the limited flows
// reproduce the solved ones, including those of the corrected edges. The heads the
// booked amounts give are checked against the solved ones. A closed free storey that these amounts fill beyond its
// ceiling is pressurized and the round is done again from the start of the step (within a step the pressurized
// storeys only grow). Then the amounts, the flows, the pressure and the falls are taken over. The memory of an edge
// goes on over a change between free and pressure (the water in it keeps moving, as one signed flow under pressure);
// an edge between a pressurized and a free storey has none.
procedure TpvScene3DPlanetWaterStoreys.Step;
const MaximumBranchRounds=8;
      MaximumPasses=64;
      MaximumCorrections=20000;
      // The passes of all rounds together. At the limit book the last fully limited transfers without
      // another solve or round, see WS_TICK_PASS_LIMIT in planet_water_storeys_step_api.glsl.
      MaximumStepPasses=512;
var StoreyIndex,EdgeIndex,AdjacencyIndex,CountSolve,SolveIndex,SolveIndexA,SolveIndexB,Other,PressurizedStorey,
    FreeStorey,Round,BranchRound,Index,Count,First,GroupEnd,Passes,Basin,CountBasins,Strongest:TpvInt32;
    StepPasses:TpvInt32;
    Capped:Boolean;
    Storey:PStorey;
    Edge:PEdge;
    Head,Difference,Transfer,Column,Clearance,Sum,Available,Used,Level,Area,Mismatch,Allowed,Violation:TpvInt64;
    Tentative,Maximum,CorrectionStep:TInt64Array;
    Pressurized,Relaxed,Refine:TBooleanArray;
    BasinOfStorey,Candidate:TInt32Array;
    Bound:Boolean;
    Changed,Vented,Crossed,Added:Boolean;
    Kind:TEdgeKind;
    Fall:PFall;
    OutEdges:TInt32Array;
    OutSides:TBooleanArray;

 // The kind of an edge between a pressurized storey (head aHead, solved or estimated) and a free one (head
 // aHeadOther): an opening under the water of the free side couples to its level both ways; else, with the head of the
 // pressurized side at or above the lip, the higher of the free level and the lip is a fixed head both ways (water
 // over the lip pours in, water of the pressurized side pours out over it); below the lip only water of the free side
 // over the lip pours in; nothing else
 function BranchOf(const aEdge:PEdge;const aHead,aHeadOther:TpvInt64;out aFixed:TpvInt64):TEdgeKind;
 begin
  if aHeadOther>=aEdge^.High then begin
   result:=TEdgeKind.Fixed;
   aFixed:=aHeadOther;
  end else if aHead>=aEdge^.Low then begin
   result:=TEdgeKind.Fixed;
   aFixed:=Max(aHeadOther,TpvInt64(aEdge^.Low));
  end else if aHeadOther>aEdge^.Low then begin
   result:=TEdgeKind.Inflow;
   aFixed:=aHeadOther;
  end else begin
   result:=TEdgeKind.Closed;
   aFixed:=0;
  end;
 end;

 // The solved head of a pressurized storey in height units
 function SolvedHead(const aStorey:TpvInt32):TpvInt64;
 begin
  result:=DivideFloor(fSolveCurrent[fSolveIndex[aStorey]],SolveFractionOne);
 end;

 // A unit left on each corrected edge can add up at one storey. The actual tentative amount already sums
 // them with their signs, including the quantization of every flow. Tighten this component and re-limit
 // from the same amounts. If the row still misses, take up the remaining units that reinforce its error.
 function RefineBooking(const aSolveIndex:TpvInt32;const aError:TpvInt64):Boolean;
 var Room,At,Pipe:TpvInt32;
     Link:PEdge;
     Rest,Received:TpvInt64;
 begin
  if length(Refine)=0 then begin
   SetLength(Refine,CountSolve);
  end;
  if not Refine[aSolveIndex] then begin
   Refine[aSolveIndex]:=true;
   result:=true;
   exit;
  end;
  result:=false;
  Room:=fSolveStoreys[aSolveIndex];
  for At:=fStoreys[Room].FirstEdge to (fStoreys[Room].FirstEdge+fStoreys[Room].CountEdges)-1 do begin
   Pipe:=fAdjacency[At];
   Link:=@fEdges[Pipe];
   Rest:=(Link^.TransferAB-Link^.TransferBA)-fClampValue[Pipe];
   if not fClamped[Pipe] then begin
    dec(Rest,fDesired[Pipe]);
   end;
   Received:=Rest;
   if Link^.StoreyA=Room then begin
    Received:=-Received;
   end;
   if (Received<>0) and ((Received>0)=(aError>0)) then begin
    // Both ends share this correction. The other end sees a zero remainder if it too needs refinement.
    inc(fClampValue[Pipe],Rest);
    result:=true;
   end;
  end;
 end;

begin
 if length(fHeads)<fCountStoreys then begin
  SetLength(fHeads,fCountStoreys+64);
  SetLength(fOldPressurized,fCountStoreys+64);
  SetLength(fOutflows,fCountStoreys+64);
  SetLength(fSolveIndex,fCountStoreys+64);
 end;
 if length(fKinds)<fCountEdges then begin
  SetLength(fKinds,fCountEdges+64);
  SetLength(fClamped,fCountEdges+64);
  SetLength(fClampValue,fCountEdges+64);
  //SetLength(fClampDirection,fCountEdges+64);
  SetLength(fFreeAB,fCountEdges+64);
  SetLength(fFreeBA,fCountEdges+64);
  SetLength(fDesired,fCountEdges+64);
 end;
 Tentative:=nil;
 SetLength(Tentative,fCountStoreys);
 Pressurized:=nil;
 SetLength(Pressurized,fCountStoreys);
 Relaxed:=nil;
 SetLength(Relaxed,fCountEdges);
 CorrectionStep:=nil;
 BasinOfStorey:=nil;
 Candidate:=nil;
 Maximum:=nil;
 CountBasins:=0;
 OutEdges:=nil;
 OutSides:=nil;

 // Pumps give out what they took in the step before and take anew, bound water goes where there is room for it
 RunPumps;
 ReleaseBoundAmounts;

 // The pressure at the start of the step; a closed storey that holds its whole room (filled from outside of the step)
 // is pressurized from now on
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  Storey:=@fStoreys[StoreyIndex];
  if (not Storey^.Pressurized) and (Storey^.Ceiling<>HeightOpen) and
     (ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area)>=(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))) then begin
   Storey^.Pressurized:=true;
   Storey^.WarmValid:=false;
  end;
  fOldPressurized[StoreyIndex]:=Storey^.Pressurized;
  Pressurized[StoreyIndex]:=Storey^.Pressurized;
 end;

 fLastIterations:=0;
 fLastRounds:=0;
 fLastResidual:=0;
 fLastPasses:=0;
 fLastHeadMismatch:=0;
 fLastWork:=0;
 fLastSweeps:=0;
 fLastLevels:=0;
 CountSolve:=0;
 StepPasses:=0;
 Capped:=false;
 Round:=0;
 repeat
  inc(Round);
  if Round>(fCountStoreys+1) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Rounds of a step beyond the count of the storeys');
  end;
  fLastRounds:=Round;

  // 1. The heads at the start of the step (the slot head of a storey pressurized in this round); a free storey drives
  // with its rise as well (see TStorey.Rise), as the start of the round of the GPU adds it
  for StoreyIndex:=0 to fCountStoreys-1 do begin
// fHeads[StoreyIndex]:=StoreyHead(StoreyIndex,Pressurized[StoreyIndex]);
   fHeads[StoreyIndex]:=StoreyHead(StoreyIndex,Pressurized[StoreyIndex]);
   if not Pressurized[StoreyIndex] then begin
    inc(fHeads[StoreyIndex],fStoreys[StoreyIndex].Rise);
   end;
   fSolveIndex[StoreyIndex]:=-1;
  end;

  // 2. The pipes between free storeys from the heads of the start, the kinds of the other edges, the active set empty;
  // a further round keeps the corrections of the relaxed edges that still end at a pressurized storey, as it changes
  // only the storeys that were filled up in the round before
  for EdgeIndex:=0 to fCountEdges-1 do begin
   Edge:=@fEdges[EdgeIndex];
   //fClamped[EdgeIndex]:=false;
   //fClampValue[EdgeIndex]:=0;
   //Relaxed[EdgeIndex]:=false;
   fClamped[EdgeIndex]:=false;
   if not ((Round>1) and Relaxed[EdgeIndex] and (Pressurized[Edge^.StoreyA] or Pressurized[Edge^.StoreyB])) then begin
    fClampValue[EdgeIndex]:=0;
    Relaxed[EdgeIndex]:=false;
   end;
   if length(CorrectionStep)>0 then begin
    CorrectionStep[EdgeIndex]:=0;
   end;
   fFreeAB[EdgeIndex]:=0;
   fFreeBA[EdgeIndex]:=0;
   if (not Pressurized[Edge^.StoreyA]) and (not Pressurized[Edge^.StoreyB]) then begin
    fKinds[EdgeIndex]:=TEdgeKind.Free;
    fFreeAB[EdgeIndex]:=FreeFlow(fHeads[Edge^.StoreyA],fHeads[Edge^.StoreyB],Edge^.Low,Edge^.Conductance,Edge^.FlowAB);
    fFreeBA[EdgeIndex]:=FreeFlow(fHeads[Edge^.StoreyB],fHeads[Edge^.StoreyA],Edge^.Low,Edge^.Conductance,Edge^.FlowBA);
   end else if Pressurized[Edge^.StoreyA] and Pressurized[Edge^.StoreyB] then begin
    fKinds[EdgeIndex]:=TEdgeKind.Pressure;
   end else begin
    fKinds[EdgeIndex]:=TEdgeKind.Closed;
   end;
  end;

  // 3. The storeys of the solve and their start: the solved heads of the step before where they stay valid, else the
  // head of their amount (under pressure for those pressurized at the start, else free)
  CountSolve:=0;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   if Pressurized[StoreyIndex] then begin
    fSolveIndex[StoreyIndex]:=CountSolve;
    inc(CountSolve);
   end;
  end;
  if length(fSolveStoreys)<CountSolve then begin
   SetLength(fSolveStoreys,CountSolve+64);
   SetLength(fSolveDiagonal,CountSolve+64);
   SetLength(fSolveConstant,CountSolve+64);
   SetLength(fSolveCurrent,CountSolve+64);
   SetLength(fSolveStorage,CountSolve+64);
   SetLength(fSolveRest,CountSolve+64);
   SetLength(fSolveCeiling,CountSolve+64);
   SetLength(fSolveCoupling,CountSolve+64);
   SetLength(fSolveDirection,CountSolve+64);
   SetLength(fSolveResidual,CountSolve+64);
  end;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   SolveIndex:=fSolveIndex[StoreyIndex];
   if SolveIndex>=0 then begin
    fSolveStoreys[SolveIndex]:=StoreyIndex;
    if fStoreys[StoreyIndex].WarmValid and fOldPressurized[StoreyIndex] then begin
     fSolveCurrent[SolveIndex]:=fStoreys[StoreyIndex].Warm-(HeadBias*SolveFractionOne);
    end else begin
     fSolveCurrent[SolveIndex]:=StoreyHead(StoreyIndex,fOldPressurized[StoreyIndex])*SolveFractionOne;
    end;
   end;
  end;

  // 4. The passes of the active set: the solve with its branches, the transfers, the limit per lip (from the
  // highest lip down, all outflows over a lip and the lips above it together at most the water above that lip, after
  // their quantization), then the receiving limit and the check against the solve; a further round goes on with
  // the corrections it kept, without the passes that fix the strongest discrepancy of each basin
  Refine:=nil;
  //Passes:=0;
  if Round>1 then begin
   Passes:=MaximumPasses;
  end else begin
   Passes:=0;
  end;
  repeat
   inc(Passes);
   if Passes>(MaximumPasses+MaximumCorrections) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Active set of the limit does not settle');
   end;

   if CountSolve>0 then begin
    for BranchRound:=1 to MaximumBranchRounds do begin
     // The branches on the current heads (the first time the start values, afterwards the solved ones)
     Changed:=false;
     for EdgeIndex:=0 to fCountEdges-1 do begin
      if (fKinds[EdgeIndex]=TEdgeKind.Free) or (fKinds[EdgeIndex]=TEdgeKind.Pressure) then begin
       continue;
      end;
      Edge:=@fEdges[EdgeIndex];
      if Pressurized[Edge^.StoreyA] then begin
       PressurizedStorey:=Edge^.StoreyA;
       FreeStorey:=Edge^.StoreyB;
       Edge^.PressurizedA:=true;
      end else begin
       PressurizedStorey:=Edge^.StoreyB;
       FreeStorey:=Edge^.StoreyA;
       Edge^.PressurizedA:=false;
      end;
      Kind:=BranchOf(Edge,SolvedHead(PressurizedStorey),fHeads[FreeStorey],Head);
      if Kind<>fKinds[EdgeIndex] then begin
       Changed:=true;
      end;
      fKinds[EdgeIndex]:=Kind;
      Edge^.FixedHead:=Head;
     end;
     if (BranchRound>1) and not Changed then begin
      break;
     end;
     //SolvePressure(CountSolve);
     SolvePressure(CountSolve,Refine);
    end;
   end;

   // The uncut transfers of the pipes and the solved heads, with momentum between pressurized storeys
   for EdgeIndex:=0 to fCountEdges-1 do begin
    Edge:=@fEdges[EdgeIndex];
    Edge^.TransferAB:=0;
    Edge^.TransferBA:=0;
    // The flow every edge would take at the solved heads, also an edge of the active set (whether its limit still
    // binds, or its flow turned)
    //if fClamped[EdgeIndex] then begin
    // Transfer:=fClampValue[EdgeIndex];
    //end else
    begin
     SolveIndexA:=fSolveIndex[Edge^.StoreyA];
     SolveIndexB:=fSolveIndex[Edge^.StoreyB];
     case fKinds[EdgeIndex] of
      TEdgeKind.Free:begin
       Edge^.TransferAB:=fFreeAB[EdgeIndex];
       Edge^.TransferBA:=fFreeBA[EdgeIndex];
       fDesired[EdgeIndex]:=fFreeAB[EdgeIndex]-fFreeBA[EdgeIndex];
       continue;
      end;
      TEdgeKind.Pressure:begin
       Transfer:=DivideTowardZero(((Edge^.Conductance*fParameters.PressureConductanceFactor)*(fSolveCurrent[SolveIndexA]-fSolveCurrent[SolveIndexB]))+
                                  ((fParameters.PressureAttenuation*(Edge^.FlowAB-Edge^.FlowBA))*SolveFractionOne),
                                  FixedOne*SolveFractionOne);
      end;
      TEdgeKind.Fixed:begin
       if Edge^.PressurizedA then begin
        Transfer:=DivideTowardZero(Edge^.Conductance*(fSolveCurrent[SolveIndexA]-(Edge^.FixedHead*SolveFractionOne)),FixedOne*SolveFractionOne);
       end else begin
        Transfer:=-DivideTowardZero(Edge^.Conductance*(fSolveCurrent[SolveIndexB]-(Edge^.FixedHead*SolveFractionOne)),FixedOne*SolveFractionOne);
       end;
      end;
      TEdgeKind.Inflow:begin
       if Edge^.PressurizedA then begin
        Transfer:=-ScaleDown(Edge^.Conductance*(Edge^.FixedHead-TpvInt64(Edge^.Low)));
       end else begin
        Transfer:=ScaleDown(Edge^.Conductance*(Edge^.FixedHead-TpvInt64(Edge^.Low)));
       end;
      end;
      else begin
       Transfer:=0;
      end;
     end;
    end;
    fDesired[EdgeIndex]:=Transfer;
    {An edge of the active set gives its known flow (its wish kept for the check whether its limit still binds)
    if fClamped[EdgeIndex] then begin
     Transfer:=fClampValue[EdgeIndex];
    end;}
    if Transfer>0 then begin
     Edge^.TransferAB:=Transfer;
    end else begin
     Edge^.TransferBA:=-Transfer;
    end;
   end;

   // Rebuild every lip from all uncut wishes, including those held fixed in the solve. Higher lips spend first.
   for StoreyIndex:=0 to fCountStoreys-1 do begin
    Storey:=@fStoreys[StoreyIndex];
    Count:=0;
    if length(OutEdges)<Storey^.CountEdges then begin
     SetLength(OutEdges,Storey^.CountEdges+16);
     SetLength(OutSides,Storey^.CountEdges+16);
    end;
    for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
     EdgeIndex:=fAdjacency[AdjacencyIndex];
     Edge:=@fEdges[EdgeIndex];
     if ((Edge^.StoreyA=StoreyIndex) and (Edge^.TransferAB>0)) or ((Edge^.StoreyB=StoreyIndex) and (Edge^.TransferBA>0)) then begin
      // Sorted by lip descending, ties by the order of the edges
      Index:=Count;
      while (Index>0) and (fEdges[OutEdges[Index-1]].Low<Edge^.Low) do begin
       OutEdges[Index]:=OutEdges[Index-1];
       OutSides[Index]:=OutSides[Index-1];
       dec(Index);
      end;
      OutEdges[Index]:=EdgeIndex;
      OutSides[Index]:=Edge^.StoreyA=StoreyIndex;
      inc(Count);
     end;
    end;
    Used:=0;
    First:=0;
    while First<Count do begin
     GroupEnd:=First;
     while ((GroupEnd+1)<Count) and (fEdges[OutEdges[GroupEnd+1]].Low=fEdges[OutEdges[First]].Low) do begin
      inc(GroupEnd);
     end;
     Available:=Max(TpvInt64(0),OverLip(StoreyIndex,fEdges[OutEdges[First]].Low)-Used);
     Sum:=0;
     //KnownSum:=0;
     for Index:=First to GroupEnd do begin
      if OutSides[Index] then begin
       Transfer:=fEdges[OutEdges[Index]].TransferAB;
      end else begin
       Transfer:=fEdges[OutEdges[Index]].TransferBA;
      end;
      {if fClamped[OutEdges[Index]] then begin
       inc(KnownSum,Transfer);
      end else begin
       inc(Sum,Transfer);
      end;}
      inc(Sum,Transfer);
     end;
     {if KnownSum>Available then begin
      for Index:=First to GroupEnd do begin
       Edge:=@fEdges[OutEdges[Index]];
       if fClamped[OutEdges[Index]] then begin
        if OutSides[Index] then begin
         Edge^.TransferAB:=(Edge^.TransferAB*Available) div KnownSum;
        end else begin
         Edge^.TransferBA:=(Edge^.TransferBA*Available) div KnownSum;
        end;
       end else begin
        if OutSides[Index] then begin
         Edge^.TransferAB:=0;
        end else begin
         Edge^.TransferBA:=0;
        end;
       end;
      end;
     end else if Sum>(Available-KnownSum) then begin
      for Index:=First to GroupEnd do begin
       Edge:=@fEdges[OutEdges[Index]];
       if not fClamped[OutEdges[Index]] then begin
        if OutSides[Index] then begin
         Edge^.TransferAB:=(Edge^.TransferAB*(Available-KnownSum)) div Sum;
        end else begin
         Edge^.TransferBA:=(Edge^.TransferBA*(Available-KnownSum)) div Sum;
        end;
       end;
      end;
     end;}
     if Sum>Available then begin
      for Index:=First to GroupEnd do begin
       Edge:=@fEdges[OutEdges[Index]];
       if OutSides[Index] then begin
        Edge^.TransferAB:=LimitedShare(Edge^.TransferAB,Available,Sum);
       end else begin
        Edge^.TransferBA:=LimitedShare(Edge^.TransferBA,Available,Sum);
       end;
      end;
     end;
     for Index:=First to GroupEnd do begin
      if OutSides[Index] then begin
       inc(Used,fEdges[OutEdges[Index]].TransferAB);
      end else begin
       inc(Used,fEdges[OutEdges[Index]].TransferBA);
      end;
     end;
     First:=GroupEnd+1;
    end;
   end;

   // A concurrent outflow frees room for incoming water. Return refused water along its own edge and revisit
   // upstream slots whose outflow just fell. Only transfers decrease, including around a cycle of full slots.
   for StoreyIndex:=0 to fCountStoreys-1 do begin
    Tentative[StoreyIndex]:=fStoreys[StoreyIndex].Amount;
   end;
   for EdgeIndex:=0 to fCountEdges-1 do begin
    Edge:=@fEdges[EdgeIndex];
    dec(Tentative[Edge^.StoreyA],Edge^.TransferAB-Edge^.TransferBA);
    inc(Tentative[Edge^.StoreyB],Edge^.TransferAB-Edge^.TransferBA);
   end;
   repeat
    Changed:=false;
    for StoreyIndex:=0 to fCountStoreys-1 do begin
     Difference:=Tentative[StoreyIndex]-StoreyCapacity(StoreyIndex);
     if Difference>0 then begin
      Storey:=@fStoreys[StoreyIndex];
      Sum:=0;
      for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
       Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
       if Edge^.StoreyA=StoreyIndex then begin
        inc(Sum,Edge^.TransferBA);
       end else begin
        inc(Sum,Edge^.TransferAB);
       end;
      end;
      Available:=Sum-Difference;
      if Available<0 then begin
       raise EpvScene3DPlanetWaterStoreys.Create('Storey already above capacity before inflow');
      end;
      for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
       Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
       if Edge^.StoreyA=StoreyIndex then begin
        Other:=Edge^.StoreyB;
        Transfer:=Edge^.TransferBA;
        Edge^.TransferBA:=LimitedShare(Transfer,Available,Sum);
        dec(Transfer,Edge^.TransferBA);
       end else begin
        Other:=Edge^.StoreyA;
        Transfer:=Edge^.TransferAB;
        Edge^.TransferAB:=LimitedShare(Transfer,Available,Sum);
        dec(Transfer,Edge^.TransferAB);
       end;
       dec(Tentative[StoreyIndex],Transfer);
       inc(Tentative[Other],Transfer);
       if (Transfer>0) and (Other<StoreyIndex) then begin
        Changed:=true;
       end;
      end;
     end;
    end;
   until not Changed;

   // Both limits are complete. Even a settled active set could start another round at a newly filled room.
   inc(StepPasses);
   if StepPasses>=MaximumStepPasses then begin
    Capped:=true;
    break;
   end;

   // Change the largest discrepancy first. Ties go to the first edge. A fresh limit must reproduce the solved
   // transfers within one amount unit before they can be booked.
   Added:=false;
   for Basin:=0 to CountBasins-1 do begin
    Maximum[Basin]:=0;
   end;
   for EdgeIndex:=0 to fCountEdges-1 do begin
    if fKinds[EdgeIndex]=TEdgeKind.Free then begin
     continue;
    end;
    Edge:=@fEdges[EdgeIndex];
    Transfer:=Edge^.TransferAB-Edge^.TransferBA;
    {A free edge whose flow the limit changes becomes known; a known one stays while its wish goes the way it was
    // limited in and is at least its known flow (within a unit, no change back and forth by the rounding), else it is
    // let go (its flow turned, or its limit no longer binds), not bound the other way in the same pass
    if fKinds[EdgeIndex]=TEdgeKind.Closed then begin
     Bound:=false;
    end else if fClamped[EdgeIndex] then begin
     Bound:=((fDesired[EdgeIndex]*fClampDirection[EdgeIndex])>0) and ((abs(fDesired[EdgeIndex])+1)>=abs(Transfer));
    end else begin
     Bound:=Transfer<>fDesired[EdgeIndex];
    end;}
    Bound:=Transfer<>fDesired[EdgeIndex];
    if fClamped[EdgeIndex] then begin
     Difference:=Transfer-fClampValue[EdgeIndex];
    end else begin
     Difference:=(Transfer-fDesired[EdgeIndex])-fClampValue[EdgeIndex];
    end;
    Violation:=abs(Difference);
{$ifdef PlanetWaterStoreysSolveTrace}
    if (Passes>8) and (Violation>1) then begin
     WriteLn('pass ',Passes,' edge ',EdgeIndex,' kind ',Ord(fKinds[EdgeIndex]),' desired ',fDesired[EdgeIndex],' limited ',Transfer,
             ' clamped ',fClamped[EdgeIndex],' value ',fClampValue[EdgeIndex],' bound ',Bound,' A ',fEdges[EdgeIndex].StoreyA,
             ' B ',fEdges[EdgeIndex].StoreyB,' pressurized ',Pressurized[fEdges[EdgeIndex].StoreyA],' ',Pressurized[fEdges[EdgeIndex].StoreyB]);
    end;
{$endif}
    {if Bound<>fClamped[EdgeIndex] then begin
     Added:=true;
    end else if Bound and (abs(Transfer-fClampValue[EdgeIndex])>1) then begin
     Added:=true;
    end;
    if Bound and not fClamped[EdgeIndex] then begin
     if fDesired[EdgeIndex]>0 then begin
      fClampDirection[EdgeIndex]:=1;
     end else begin
      fClampDirection[EdgeIndex]:=-1;
     end;
    end;
    fClamped[EdgeIndex]:=Bound;
    if Bound then begin
     fClampValue[EdgeIndex]:=Transfer;
    end else begin
     fClampValue[EdgeIndex]:=0;
    end;}
    if Relaxed[EdgeIndex] then begin
     // Keep the full slope in the solve, then damp the difference between the fresh limit and that solve.
     if Violation>1 then begin
      if length(CorrectionStep)=0 then begin
       SetLength(CorrectionStep,fCountEdges);
      end;
      // Accelerate successive corrections in the same direction. Restart on a reversal, near quantization
      // or outside the range of an ordinary flow. Retain the plain damped iteration for difficult splits.
      Transfer:=DivideRound(3*Difference,4);
      // The momentum of 7/8 stays for all passes: with 15/16 only up to the pass 256, a chain of small full storeys
      // whose inflow and outflow corrections nearly cancel each other took thousands of passes.
      //if (Passes<=256) and (Violation>4) and ((Difference<0)=(CorrectionStep[EdgeIndex]<0)) and
      if (Violation>4) and ((Difference<0)=(CorrectionStep[EdgeIndex]<0)) and
         (abs(CorrectionStep[EdgeIndex])<=(16*Violation)) and (abs(fClampValue[EdgeIndex])<=SolveFlowLimit) and
         (abs(CorrectionStep[EdgeIndex])<=SolveFlowLimit) then begin
       //inc(Transfer,DivideRound(15*CorrectionStep[EdgeIndex],16));
       inc(Transfer,DivideRound(7*CorrectionStep[EdgeIndex],8));
      end;
      inc(fClampValue[EdgeIndex],Transfer);
      CorrectionStep[EdgeIndex]:=Transfer;
      Added:=true;
     end else if length(CorrectionStep)>0 then begin
      CorrectionStep[EdgeIndex]:=0;
     end;
    end else if (Violation>1) or ((Bound<>fClamped[EdgeIndex]) and (Violation>0)) then begin
     if Passes>=MaximumPasses then begin
      Relaxed[EdgeIndex]:=true;
      fClamped[EdgeIndex]:=false;
      fClampValue[EdgeIndex]:=0;
      Added:=true;
     end else begin
      if CountBasins=0 then begin
       CountBasins:=Basins(BasinOfStorey);
       SetLength(Maximum,CountBasins);
       SetLength(Candidate,CountBasins);
      end;
      Basin:=BasinOfStorey[Edge^.StoreyA];
      if Violation>Maximum[Basin] then begin
       Maximum[Basin]:=Violation;
       Candidate[Basin]:=EdgeIndex;
      end;
     end;
    end;
   end;
   for Basin:=0 to CountBasins-1 do begin
    if Maximum[Basin]>0 then begin
     Strongest:=Candidate[Basin];
     Added:=true;
     if fClamped[Strongest] then begin
      // Replacing a shared flow by another constant can flip the head difference back and forth. Reopen
      // this edge once, then solve for its correction instead. It cannot cycle back to the fixed set.
      Relaxed[Strongest]:=true;
      fClamped[Strongest]:=false;
      fClampValue[Strongest]:=0;
     end else begin
      fClamped[Strongest]:=true;
      fClampValue[Strongest]:=fEdges[Strongest].TransferAB-fEdges[Strongest].TransferBA;
     end;
    end;
   end;
   if not Added then begin
    for SolveIndex:=0 to CountSolve-1 do begin
     StoreyIndex:=fSolveStoreys[SolveIndex];
     Storey:=@fStoreys[StoreyIndex];
     Area:=fTexels[Storey^.Texel].Area;
     Difference:=HeadOfAmount(StoreyIndex,Tentative[StoreyIndex],true)-SolvedHead(StoreyIndex);
     Allowed:=fParameters.Tolerance+(fParameters.KappaInverse*(2+((Storey^.CountEdges+1)*((AreaOne+Area-1) div Area))));
     if (abs(Difference)>Allowed) and RefineBooking(SolveIndex,Difference) then begin
      Added:=true;
     end;
    end;
   end;
  until not Added;
  if fLastPasses<Passes then begin
   fLastPasses:=Passes;
  end;
  if Capped then begin
   break;
  end;

  // 5. The amounts are already available from the receiving limit.
  {The amounts these transfers give (integer sums, in any order the same)
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Tentative[StoreyIndex]:=fStoreys[StoreyIndex].Amount;
  end;
  for EdgeIndex:=0 to fCountEdges-1 do begin
   Edge:=@fEdges[EdgeIndex];
   dec(Tentative[Edge^.StoreyA],Edge^.TransferAB-Edge^.TransferBA);
   inc(Tentative[Edge^.StoreyB],Edge^.TransferAB-Edge^.TransferBA);
  end;}

  // 6. The head of the booked amount of every solved storey against its solved head: within the tolerance plus the
  // quantization (the column of the amount rounded down, and every transfer rounded toward zero, each a slot unit)
  for SolveIndex:=0 to CountSolve-1 do begin
   StoreyIndex:=fSolveStoreys[SolveIndex];
   Storey:=@fStoreys[StoreyIndex];
   Area:=fTexels[Storey^.Texel].Area;
   Mismatch:=abs(HeadOfAmount(StoreyIndex,Tentative[StoreyIndex],true)-SolvedHead(StoreyIndex));
   Allowed:=fParameters.Tolerance+(fParameters.KappaInverse*(2+((Storey^.CountEdges+1)*((AreaOne+Area-1) div Area))));
   if Mismatch>Allowed then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Booked head of a storey %d units off its solved head',[Mismatch]);
   end;
   if fLastHeadMismatch<Mismatch then begin
    fLastHeadMismatch:=Mismatch;
   end;
  end;

  // 7. A closed free storey filled beyond its ceiling within the step is pressurized, and the round done again
  Crossed:=false;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Storey:=@fStoreys[StoreyIndex];
   if (not Pressurized[StoreyIndex]) and (Storey^.Ceiling<>HeightOpen) and
      (ColumnOfAmount(Tentative[StoreyIndex],fTexels[Storey^.Texel].Area)>(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))) then begin
    Pressurized[StoreyIndex]:=true;
    Crossed:=true;
   end;
  end;
 until not Crossed;

 // The amounts and the flows taken over (the flow of a pressure edge as one signed flow)
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  if Tentative[StoreyIndex]<0 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Negative water after a step');
  end;
  fStoreys[StoreyIndex].Amount:=Tentative[StoreyIndex];
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Edge^.Kind:=fKinds[EdgeIndex];
  case fKinds[EdgeIndex] of
   TEdgeKind.Free:begin
    Edge^.FlowAB:=Edge^.TransferAB;
    Edge^.FlowBA:=Edge^.TransferBA;
   end;
   TEdgeKind.Pressure:begin
    Difference:=Edge^.TransferAB-Edge^.TransferBA;
    if abs(Difference)>SolveFlowLimit then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Flow of a pressure edge out of the range of the pressure solve');
    end;
    Edge^.FlowAB:=Max(TpvInt64(0),Difference);
    Edge^.FlowBA:=Max(TpvInt64(0),-Difference);
   end;
   else begin
    Edge^.FlowAB:=0;
    Edge^.FlowBA:=0;
   end;
  end;
 end;

 // Pressure: a storey pressurized in the step stays so where it is full; a pressurized one below its ceiling stays so
 // only while it holds water, no air reaches it (no edge to a free storey whose water stands below the top of the
 // opening) and its suction stays within the vacuum head and half of its room
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  Storey:=@fStoreys[StoreyIndex];
  if Storey^.Ceiling=HeightOpen then begin
   Storey^.Pressurized:=false;
   continue;
  end;
  Column:=ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area);
  Clearance:=TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom);
  if Column>=Clearance then begin
   if not Storey^.Pressurized then begin
    Storey^.WarmValid:=false;
   end;
   Storey^.Pressurized:=true;
  end else if not fOldPressurized[StoreyIndex] then begin
   Storey^.Pressurized:=false;
  end else begin
   if (Column<=0) or ((Clearance-Column)*2>Clearance) or (((Clearance-Column)*fParameters.KappaInverse)>fParameters.VacuumHead) then begin
    Storey^.Pressurized:=false;
   end else begin
    Vented:=false;
    for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
     Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
     if Edge^.StoreyA=StoreyIndex then begin
      Other:=Edge^.StoreyB;
     end else begin
      Other:=Edge^.StoreyA;
     end;
     if (not Pressurized[Other]) and (StoreyHead(Other,false)<Edge^.High) then begin
      Vented:=true;
      break;
     end;
    end;
    Storey^.Pressurized:=not Vented;
   end;
  end;
 end;

 // The solved heads as the start of the next solve of the storeys that stay pressurized
 for SolveIndex:=0 to CountSolve-1 do begin
  Storey:=@fStoreys[fSolveStoreys[SolveIndex]];
  // After a capped step start from the booked amount, as the last solve may disagree with it.
  //if Storey^.Pressurized then begin
  if Storey^.Pressurized and (not Capped) then begin
   Storey^.Warm:=fSolveCurrent[SolveIndex]+(HeadBias*SolveFractionOne);
   Storey^.WarmValid:=true;
  end else begin
   Storey^.WarmValid:=false;
  end;
 end;

 // The falls: transfers over a lip that stands higher than the water of the lower side by more than the threshold
 fCountFalls:=0;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Transfer:=Edge^.TransferAB-Edge^.TransferBA;
  if Transfer=0 then begin
   continue;
  end;
  if Transfer>0 then begin
   Level:=StoreyLevel(Edge^.StoreyB);
   Other:=Edge^.StoreyB;
   StoreyIndex:=Edge^.StoreyA;
  end else begin
   Level:=StoreyLevel(Edge^.StoreyA);
   Other:=Edge^.StoreyA;
   StoreyIndex:=Edge^.StoreyB;
  end;
  if (TpvInt64(Edge^.Low)-Level)>fParameters.FallThreshold then begin
   if length(fFalls)<=fCountFalls then begin
    SetLength(fFalls,(fCountFalls*2)+16);
   end;
   Fall:=@fFalls[fCountFalls];
   inc(fCountFalls);
   Fall^.Edge:=EdgeIndex;
   Fall^.FromStorey:=StoreyIndex;
   Fall^.ToStorey:=Other;
   Fall^.Lip:=Edge^.Low;
   Fall^.Drop:=TpvInt32(TpvInt64(Edge^.Low)-Level);
   Fall^.Amount:=abs(Transfer);
  end;
 end;

 // The driving heads belong to this step alone, as the finish of the GPU clears them from the storey word
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  fStoreys[StoreyIndex].Rise:=0;
 end;

 inc(fSteps);
end;

// One step with a Jacobi solve that was not damped, a storage of a slot rounded down and outflows of the solve that the
// limit took away afterwards (replaced by Step above)
{procedure TpvScene3DPlanetWaterStoreys.Step;
const MaximumRounds=8;
      MaximumBranchRounds=8;
var StoreyIndex,EdgeIndex,AdjacencyIndex,Iteration,CountSolve,SolveIndex,Other,PressurizedStorey,FreeStorey,Round,
    BranchRound,Index,Count,First,GroupEnd:TpvInt32;
    Storey:PStorey;
    Edge:PEdge;
    Head,HeadOther,Numerator,Difference,Transfer,Column,Clearance,Sum,Available,Used,Residual,Error,MaximumError,
    Weight,Level,OldFlow:TpvInt64;
    Current,Next:TInt64Array;
    Tentative:TInt64Array;
    Pressurized:TBooleanArray;
    Kinds:array of TEdgeKind;
    Changed,Vented,Crossed:Boolean;
    Fall:PFall;
    OutEdges:TInt32Array;
    OutSides:TBooleanArray;

 // The kind of an edge between a pressurized storey (head aHead, solved or estimated) and a free one (head
 // aHeadOther): an opening under the water of the free side couples to its level both ways; else, with the head of the
 // pressurized side at or above the lip, the higher of the free level and the lip is a fixed head both ways (water
 // over the lip pours in, water of the pressurized side pours out over it); below the lip only water of the free side
 // over the lip pours in; nothing else
 function BranchOf(const aEdge:PEdge;const aHead,aHeadOther:TpvInt64;out aFixed:TpvInt64):TEdgeKind;
 begin
  if aHeadOther>=aEdge^.High then begin
   result:=TEdgeKind.Fixed;
   aFixed:=aHeadOther;
  end else if aHead>=aEdge^.Low then begin
   result:=TEdgeKind.Fixed;
   aFixed:=Max(aHeadOther,TpvInt64(aEdge^.Low));
  end else if aHeadOther>aEdge^.Low then begin
   result:=TEdgeKind.Inflow;
   aFixed:=aHeadOther;
  end else begin
   result:=TEdgeKind.Closed;
   aFixed:=0;
  end;
 end;

begin
 if length(fHeads)<fCountStoreys then begin
  SetLength(fHeads,fCountStoreys+64);
  SetLength(fOldPressurized,fCountStoreys+64);
  SetLength(fOutflows,fCountStoreys+64);
  SetLength(fSolveIndex,fCountStoreys+64);
 end;
 Tentative:=nil;
 SetLength(Tentative,fCountStoreys);
 Pressurized:=nil;
 SetLength(Pressurized,fCountStoreys);
 Kinds:=nil;
 SetLength(Kinds,fCountEdges);
 OutEdges:=nil;
 OutSides:=nil;

 // Pumps give out what they took in the step before and take anew
 RunPumps;

 // The pressure at the start of the step; a closed storey that holds its whole room (filled from outside of the step)
 // is pressurized from now on
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  Storey:=@fStoreys[StoreyIndex];
  if (not Storey^.Pressurized) and (Storey^.Ceiling<>HeightOpen) and
     (ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area)>=(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))) then begin
   Storey^.Pressurized:=true;
   Storey^.WarmValid:=false;
  end;
  fOldPressurized[StoreyIndex]:=Storey^.Pressurized;
  Pressurized[StoreyIndex]:=Storey^.Pressurized;
 end;

 fLastIterations:=0;
 fLastRounds:=0;
 fLastResidual:=0;
 Current:=nil;
 Next:=nil;
 CountSolve:=0;
 for Round:=1 to MaximumRounds do begin
  fLastRounds:=Round;

  // 1. The heads at the start of the step (the slot head of a storey pressurized in this round)
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   fHeads[StoreyIndex]:=StoreyHead(StoreyIndex,Pressurized[StoreyIndex]);
   fSolveIndex[StoreyIndex]:=-1;
  end;

  // 2. The pipes between free storeys from the heads of the start
  for EdgeIndex:=0 to fCountEdges-1 do begin
   Edge:=@fEdges[EdgeIndex];
   Edge^.TransferAB:=0;
   Edge^.TransferBA:=0;
   if (not Pressurized[Edge^.StoreyA]) and (not Pressurized[Edge^.StoreyB]) then begin
    Kinds[EdgeIndex]:=TEdgeKind.Free;
    Edge^.TransferAB:=FreeFlow(fHeads[Edge^.StoreyA],fHeads[Edge^.StoreyB],Edge^.Low,Edge^.Conductance,Edge^.FlowAB);
    Edge^.TransferBA:=FreeFlow(fHeads[Edge^.StoreyB],fHeads[Edge^.StoreyA],Edge^.Low,Edge^.Conductance,Edge^.FlowBA);
   end else if Pressurized[Edge^.StoreyA] and Pressurized[Edge^.StoreyB] then begin
    Kinds[EdgeIndex]:=TEdgeKind.Pressure;
   end else begin
    Kinds[EdgeIndex]:=TEdgeKind.Closed;
   end;
  end;

  // 3. The implicit solve of the pressurized storeys: with the flow of an edge F = att F' + G (Hi - Hj) and the slot
  // as storage S (Hi - Heq) = - sum F, to the tolerance in head, the branch of every edge at a free storey decided on
  // the solved heads, solved again while a branch changes
  CountSolve:=0;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   if Pressurized[StoreyIndex] then begin
    fSolveIndex[StoreyIndex]:=CountSolve;
    inc(CountSolve);
   end;
  end;
  if length(fSolveStoreys)<CountSolve then begin
   SetLength(fSolveStoreys,CountSolve+64);
   SetLength(fSolveDiagonal,CountSolve+64);
   SetLength(fSolveConstant,CountSolve+64);
   SetLength(fSolveCurrent,CountSolve+64);
   SetLength(fSolveNext,CountSolve+64);
  end;
  Current:=fSolveCurrent;
  Next:=fSolveNext;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   SolveIndex:=fSolveIndex[StoreyIndex];
   if SolveIndex>=0 then begin
    fSolveStoreys[SolveIndex]:=StoreyIndex;
    if fStoreys[StoreyIndex].WarmValid and fOldPressurized[StoreyIndex] then begin
     Current[SolveIndex]:=fStoreys[StoreyIndex].Warm-HeadBias;
    end else begin
     Current[SolveIndex]:=fHeads[StoreyIndex];
    end;
   end;
  end;
  if CountSolve>0 then begin
   for BranchRound:=1 to MaximumBranchRounds do begin
    // The branches on the current heads (the first time the start values, afterwards the solved ones)
    Changed:=false;
    for EdgeIndex:=0 to fCountEdges-1 do begin
     Edge:=@fEdges[EdgeIndex];
     if (Kinds[EdgeIndex]=TEdgeKind.Free) or (Kinds[EdgeIndex]=TEdgeKind.Pressure) then begin
      continue;
     end;
     if Pressurized[Edge^.StoreyA] then begin
      PressurizedStorey:=Edge^.StoreyA;
      FreeStorey:=Edge^.StoreyB;
      Edge^.PressurizedA:=true;
     end else begin
      PressurizedStorey:=Edge^.StoreyB;
      FreeStorey:=Edge^.StoreyA;
      Edge^.PressurizedA:=false;
     end;
     if BranchOf(Edge,Current[fSolveIndex[PressurizedStorey]],fHeads[FreeStorey],Head)<>Kinds[EdgeIndex] then begin
      Changed:=true;
     end;
     Kinds[EdgeIndex]:=BranchOf(Edge,Current[fSolveIndex[PressurizedStorey]],fHeads[FreeStorey],Edge^.FixedHead);
    end;
    if (BranchRound>1) and not Changed then begin
     break;
    end;

    // The system: per pressurized storey the diagonal and the fixed part
    for SolveIndex:=0 to CountSolve-1 do begin
     StoreyIndex:=fSolveStoreys[SolveIndex];
     Weight:=Max(TpvInt64(1),fTexels[fStoreys[StoreyIndex].Texel].Area div fParameters.KappaInverse);
     fSolveDiagonal[SolveIndex]:=Weight;
     fSolveConstant[SolveIndex]:=Weight*fHeads[StoreyIndex];
    end;
    for EdgeIndex:=0 to fCountEdges-1 do begin
     Edge:=@fEdges[EdgeIndex];
     case Kinds[EdgeIndex] of
      TEdgeKind.Pressure:begin
       inc(fSolveDiagonal[fSolveIndex[Edge^.StoreyA]],Edge^.Conductance);
       inc(fSolveDiagonal[fSolveIndex[Edge^.StoreyB]],Edge^.Conductance);
       OldFlow:=Edge^.FlowAB-Edge^.FlowBA;
       dec(fSolveConstant[fSolveIndex[Edge^.StoreyA]],fParameters.Attenuation*OldFlow);
       inc(fSolveConstant[fSolveIndex[Edge^.StoreyB]],fParameters.Attenuation*OldFlow);
      end;
      TEdgeKind.Fixed:begin
       if Edge^.PressurizedA then begin
        PressurizedStorey:=Edge^.StoreyA;
       end else begin
        PressurizedStorey:=Edge^.StoreyB;
       end;
       SolveIndex:=fSolveIndex[PressurizedStorey];
       inc(fSolveDiagonal[SolveIndex],Edge^.Conductance);
       // Without momentum: the water at a free storey settles to its surface (with momentum it overshot it, over
       // crests it never reaches at rest)
       inc(fSolveConstant[SolveIndex],Edge^.Conductance*Edge^.FixedHead);
      end;
      TEdgeKind.Inflow:begin
       if Edge^.PressurizedA then begin
        PressurizedStorey:=Edge^.StoreyA;
       end else begin
        PressurizedStorey:=Edge^.StoreyB;
       end;
       inc(fSolveConstant[fSolveIndex[PressurizedStorey]],Edge^.Conductance*(Edge^.FixedHead-TpvInt64(Edge^.Low)));
      end;
      else begin
      end;
     end;
    end;

    // Jacobi to the tolerance (the error of a head bounded by the residual over the storage)
    for Iteration:=1 to fParameters.Iterations do begin
     MaximumError:=0;
     for SolveIndex:=0 to CountSolve-1 do begin
      StoreyIndex:=fSolveStoreys[SolveIndex];
      Storey:=@fStoreys[StoreyIndex];
      Numerator:=fSolveConstant[SolveIndex];
      for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
       Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
       if Kinds[fAdjacency[AdjacencyIndex]]=TEdgeKind.Pressure then begin
        if Edge^.StoreyA=StoreyIndex then begin
         Other:=Edge^.StoreyB;
        end else begin
         Other:=Edge^.StoreyA;
        end;
        inc(Numerator,Edge^.Conductance*Current[fSolveIndex[Other]]);
       end;
      end;
      Residual:=Numerator-(fSolveDiagonal[SolveIndex]*Current[SolveIndex]);
      Error:=abs(Residual) div Max(TpvInt64(1),fTexels[Storey^.Texel].Area div fParameters.KappaInverse);
      if Error>MaximumError then begin
       MaximumError:=Error;
      end;
      Next[SolveIndex]:=DivideFloor(Numerator,fSolveDiagonal[SolveIndex]);
     end;
     fLastResidual:=MaximumError;
     if MaximumError<=fParameters.Tolerance then begin
      break;
     end;
     for SolveIndex:=0 to CountSolve-1 do begin
      Current[SolveIndex]:=Next[SolveIndex];
     end;
     inc(fLastIterations);
    end;
   end;
  end;

  // 4. The flows of the edges at pressurized storeys from the solved heads, with momentum
  for EdgeIndex:=0 to fCountEdges-1 do begin
   Edge:=@fEdges[EdgeIndex];
   case Kinds[EdgeIndex] of
    TEdgeKind.Pressure:begin
     Transfer:=ScaleDown((Edge^.Conductance*(Current[fSolveIndex[Edge^.StoreyA]]-Current[fSolveIndex[Edge^.StoreyB]]))+
                         (fParameters.Attenuation*(Edge^.FlowAB-Edge^.FlowBA)));
    end;
    TEdgeKind.Fixed:begin
     if Edge^.PressurizedA then begin
      Transfer:=ScaleDown(Edge^.Conductance*(Current[fSolveIndex[Edge^.StoreyA]]-Edge^.FixedHead));
     end else begin
      Transfer:=-ScaleDown(Edge^.Conductance*(Current[fSolveIndex[Edge^.StoreyB]]-Edge^.FixedHead));
     end;
    end;
    TEdgeKind.Inflow:begin
     if Edge^.PressurizedA then begin
      Transfer:=-ScaleDown(Edge^.Conductance*(Edge^.FixedHead-TpvInt64(Edge^.Low)));
     end else begin
      Transfer:=ScaleDown(Edge^.Conductance*(Edge^.FixedHead-TpvInt64(Edge^.Low)));
     end;
    end;
    else begin
     continue;
    end;
   end;
   if Transfer>0 then begin
    Edge^.TransferAB:=Transfer;
   end else begin
    Edge^.TransferBA:=-Transfer;
   end;
  end;

  // 5. The outflows of every storey limited per lip: from the highest lip down, all outflows over a lip and the
  // lips above it together at most the water above that lip, after their quantization
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Storey:=@fStoreys[StoreyIndex];
   Count:=0;
   if length(OutEdges)<Storey^.CountEdges then begin
    SetLength(OutEdges,Storey^.CountEdges+16);
    SetLength(OutSides,Storey^.CountEdges+16);
   end;
   for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
    EdgeIndex:=fAdjacency[AdjacencyIndex];
    Edge:=@fEdges[EdgeIndex];
    if ((Edge^.StoreyA=StoreyIndex) and (Edge^.TransferAB>0)) or ((Edge^.StoreyB=StoreyIndex) and (Edge^.TransferBA>0)) then begin
     // Sorted by lip descending, ties by the order of the edges
     Index:=Count;
     while (Index>0) and (fEdges[OutEdges[Index-1]].Low<Edge^.Low) do begin
      OutEdges[Index]:=OutEdges[Index-1];
      OutSides[Index]:=OutSides[Index-1];
      dec(Index);
     end;
     OutEdges[Index]:=EdgeIndex;
     OutSides[Index]:=Edge^.StoreyA=StoreyIndex;
     inc(Count);
    end;
   end;
   Used:=0;
   First:=0;
   while First<Count do begin
    GroupEnd:=First;
    while ((GroupEnd+1)<Count) and (fEdges[OutEdges[GroupEnd+1]].Low=fEdges[OutEdges[First]].Low) do begin
     inc(GroupEnd);
    end;
    Available:=Max(TpvInt64(0),OverLip(StoreyIndex,fEdges[OutEdges[First]].Low)-Used);
    Sum:=0;
    for Index:=First to GroupEnd do begin
     if OutSides[Index] then begin
      inc(Sum,fEdges[OutEdges[Index]].TransferAB);
     end else begin
      inc(Sum,fEdges[OutEdges[Index]].TransferBA);
     end;
    end;
    if Sum>Available then begin
     for Index:=First to GroupEnd do begin
      Edge:=@fEdges[OutEdges[Index]];
      if OutSides[Index] then begin
       Edge^.TransferAB:=(Edge^.TransferAB*Available) div Sum;
      end else begin
       Edge^.TransferBA:=(Edge^.TransferBA*Available) div Sum;
      end;
     end;
    end;
    for Index:=First to GroupEnd do begin
     if OutSides[Index] then begin
      inc(Used,fEdges[OutEdges[Index]].TransferAB);
     end else begin
      inc(Used,fEdges[OutEdges[Index]].TransferBA);
     end;
    end;
    First:=GroupEnd+1;
   end;
  end;

  // 6. The amounts these transfers give (integer sums, in any order the same)
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Tentative[StoreyIndex]:=fStoreys[StoreyIndex].Amount;
  end;
  for EdgeIndex:=0 to fCountEdges-1 do begin
   Edge:=@fEdges[EdgeIndex];
   dec(Tentative[Edge^.StoreyA],Edge^.TransferAB-Edge^.TransferBA);
   inc(Tentative[Edge^.StoreyB],Edge^.TransferAB-Edge^.TransferBA);
  end;

  // 7. A closed free storey filled beyond its ceiling within the step is pressurized, and the round done again
  Crossed:=false;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Storey:=@fStoreys[StoreyIndex];
   if (not Pressurized[StoreyIndex]) and (Storey^.Ceiling<>HeightOpen) and
      (ColumnOfAmount(Tentative[StoreyIndex],fTexels[Storey^.Texel].Area)>(TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom))) then begin
    Pressurized[StoreyIndex]:=true;
    Crossed:=true;
   end;
  end;
  if not Crossed then begin
   break;
  end;
 end;

 // The amounts and the flows taken over (the flow of a pressure edge as one signed flow)
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  if Tentative[StoreyIndex]<0 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Negative water after a step');
  end;
  fStoreys[StoreyIndex].Amount:=Tentative[StoreyIndex];
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Edge^.Kind:=Kinds[EdgeIndex];
  if Kinds[EdgeIndex] in [TEdgeKind.Closed,TEdgeKind.Fixed,TEdgeKind.Inflow] then begin
   Edge^.FlowAB:=0;
   Edge^.FlowBA:=0;
  end else if Kinds[EdgeIndex]=TEdgeKind.Free then begin
   Edge^.FlowAB:=Edge^.TransferAB;
   Edge^.FlowBA:=Edge^.TransferBA;
  end else begin
   Difference:=Edge^.TransferAB-Edge^.TransferBA;
   Edge^.FlowAB:=Max(TpvInt64(0),Difference);
   Edge^.FlowBA:=Max(TpvInt64(0),-Difference);
  end;
 end;

 // Pressure: a storey pressurized in the step stays so where it is full; a pressurized one below its ceiling stays so
 // only while it holds water, no air reaches it (no edge to a free storey whose water stands below the top of the
 // opening) and its suction stays within the vacuum head and half of its room
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  Storey:=@fStoreys[StoreyIndex];
  if Storey^.Ceiling=HeightOpen then begin
   Storey^.Pressurized:=false;
   continue;
  end;
  Column:=ColumnOfAmount(Storey^.Amount,fTexels[Storey^.Texel].Area);
  Clearance:=TpvInt64(Storey^.Ceiling)-TpvInt64(Storey^.Bottom);
  if Column>=Clearance then begin
   if not Storey^.Pressurized then begin
    Storey^.WarmValid:=false;
   end;
   Storey^.Pressurized:=true;
  end else if not fOldPressurized[StoreyIndex] then begin
   Storey^.Pressurized:=false;
  end else begin
   if (Column<=0) or ((Clearance-Column)*2>Clearance) or (((Clearance-Column)*fParameters.KappaInverse)>fParameters.VacuumHead) then begin
    Storey^.Pressurized:=false;
   end else begin
    Vented:=false;
    for AdjacencyIndex:=Storey^.FirstEdge to (Storey^.FirstEdge+Storey^.CountEdges)-1 do begin
     Edge:=@fEdges[fAdjacency[AdjacencyIndex]];
     if Edge^.StoreyA=StoreyIndex then begin
      Other:=Edge^.StoreyB;
     end else begin
      Other:=Edge^.StoreyA;
     end;
     if (not Pressurized[Other]) and (StoreyHead(Other,false)<Edge^.High) then begin
      Vented:=true;
      break;
     end;
    end;
    Storey^.Pressurized:=not Vented;
   end;
  end;
 end;

 // The solved heads as the start of the next solve of the storeys that stay pressurized
 for SolveIndex:=0 to CountSolve-1 do begin
  Storey:=@fStoreys[fSolveStoreys[SolveIndex]];
  if Storey^.Pressurized then begin
   Storey^.Warm:=Current[SolveIndex]+HeadBias;
   Storey^.WarmValid:=true;
  end else begin
   Storey^.WarmValid:=false;
  end;
 end;

 // The falls: transfers over a lip that stands higher than the water of the lower side by more than the threshold
 fCountFalls:=0;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  Edge:=@fEdges[EdgeIndex];
  Transfer:=Edge^.TransferAB-Edge^.TransferBA;
  if Transfer=0 then begin
   continue;
  end;
  if Transfer>0 then begin
   Level:=StoreyLevel(Edge^.StoreyB);
   Other:=Edge^.StoreyB;
   StoreyIndex:=Edge^.StoreyA;
  end else begin
   Level:=StoreyLevel(Edge^.StoreyA);
   Other:=Edge^.StoreyA;
   StoreyIndex:=Edge^.StoreyB;
  end;
  if (TpvInt64(Edge^.Low)-Level)>fParameters.FallThreshold then begin
   if length(fFalls)<=fCountFalls then begin
    SetLength(fFalls,(fCountFalls*2)+16);
   end;
   Fall:=@fFalls[fCountFalls];
   inc(fCountFalls);
   Fall^.Edge:=EdgeIndex;
   Fall^.FromStorey:=StoreyIndex;
   Fall^.ToStorey:=Other;
   Fall^.Lip:=Edge^.Low;
   Fall^.Drop:=TpvInt32(TpvInt64(Edge^.Low)-Level);
   Fall^.Amount:=abs(Transfer);
  end;
 end;

 inc(fSteps);
end;}

// The pumps: what one took in the step before goes to the storey at its outlet (it waits where that has no storey
// now or the pump is off), then it takes anew at its intake, at most its rate and what is there
procedure TpvScene3DPlanetWaterStoreys.RunPumps;
var PumpIndex,Intake,Outlet:TpvInt32;
    Pump:PPump;
    Amount:TpvInt64;
begin
 for PumpIndex:=0 to fCountPumps-1 do begin
  Pump:=@fPumps[PumpIndex];
  if not Pump^.Active then begin
   continue;
  end;
  if Pump^.InTransit>0 then begin
   Outlet:=FindStoreyAt(Pump^.OutletTexel,Pump^.OutletBottom);
   if Outlet>=0 then begin
    // At most up to the capacity of the outlet, the rest waits in the pump
    //inc(fStoreys[Outlet].Amount,Pump^.InTransit);
    //Pump^.InTransit:=0;
    Amount:=Min(Pump^.InTransit,Max(TpvInt64(0),StoreyCapacity(Outlet)-fStoreys[Outlet].Amount));
    inc(fStoreys[Outlet].Amount,Amount);
    dec(Pump^.InTransit,Amount);
   end;
  end;
  Intake:=FindStoreyAt(Pump^.IntakeTexel,Pump^.IntakeBottom);
  if (Intake>=0) and (Pump^.InTransit=0) then begin
   Amount:=Min(Pump^.Rate,fStoreys[Intake].Amount);
   dec(fStoreys[Intake].Amount,Amount);
   Pump^.InTransit:=Amount;
  end;
 end;
end;

function TpvScene3DPlanetWaterStoreys.AddPump(const aIntakeX,aIntakeY,aIntakeBottom,aOutletX,aOutletY,aOutletBottom:TpvInt32;const aRate:TpvInt64):TpvInt32;
var X,Y,Index:TpvInt32;
    Pump:PPump;
begin
 if length(fPumps)<=fCountPumps then begin
  SetLength(fPumps,(fCountPumps*2)+4);
 end;
 result:=fCountPumps;
 inc(fCountPumps);
 Pump:=@fPumps[result];
 Pump^.Active:=true;
 TpvScene3DPlanetVolumeData.WrapColumn(aIntakeX,aIntakeY,fResolution,X,Y);
 Pump^.IntakeTexel:=(Y*fResolution)+X;
 Pump^.IntakeBottom:=aIntakeBottom;
 TpvScene3DPlanetVolumeData.WrapColumn(aOutletX,aOutletY,fResolution,X,Y);
 Pump^.OutletTexel:=(Y*fResolution)+X;
 Pump^.OutletBottom:=aOutletBottom;
 Pump^.Rate:=aRate;
 Pump^.InTransit:=0;
 // Water under way of a loaded pump of the same intake and outlet that was not registered yet goes on with it
 for Index:=0 to fCountPendingTransits-1 do begin
  if (fPendingTransits[Index].IntakeTexel=Pump^.IntakeTexel) and (fPendingTransits[Index].IntakeBottom=Pump^.IntakeBottom) and
     (fPendingTransits[Index].OutletTexel=Pump^.OutletTexel) and (fPendingTransits[Index].OutletBottom=Pump^.OutletBottom) then begin
   Pump^.InTransit:=fPendingTransits[Index].InTransit;
   fPendingTransits[Index]:=fPendingTransits[fCountPendingTransits-1];
   dec(fCountPendingTransits);
   break;
  end;
 end;
end;

procedure TpvScene3DPlanetWaterStoreys.SetPumpActive(const aPump:TpvInt32;const aActive:Boolean);
begin
 fPumps[aPump].Active:=aActive;
end;

function TpvScene3DPlanetWaterStoreys.TotalAmount:TpvInt64;
var Index:TpvInt32;
begin
 result:=0;
 for Index:=0 to fCountStoreys-1 do begin
  inc(result,fStoreys[Index].Amount);
 end;
end;

function TpvScene3DPlanetWaterStoreys.BoundTotal:TpvInt64;
var Index:TpvInt32;
begin
 result:=0;
 for Index:=0 to fCountBoundAmounts-1 do begin
  inc(result,fBoundAmounts[Index].Amount);
 end;
end;

function TpvScene3DPlanetWaterStoreys.TransitTotal:TpvInt64;
var Index:TpvInt32;
begin
 result:=0;
 for Index:=0 to fCountPumps-1 do begin
  inc(result,fPumps[Index].InTransit);
 end;
 for Index:=0 to fCountPendingTransits-1 do begin
  inc(result,fPendingTransits[Index].InTransit);
 end;
end;

class function TpvScene3DPlanetWaterStoreys.GuardedRoot(const aParents:TInt32Array;const aIndex,aCount:TpvInt32;out aFault:Boolean):TpvInt32;
var Steps,Parent:TpvInt32;
begin
 result:=aIndex;
 aFault:=true;
 if (aIndex<0) or (aIndex>=aCount) or (aCount>length(aParents)) then begin
  exit;
 end;
 Steps:=0;
 //while Steps<=aCount do begin
 while Steps<aCount do begin
  Parent:=aParents[result];
  if Parent=result then begin
   aFault:=false;
   exit;
  end;
  if (Parent<0) or (Parent>=aCount) then begin
   exit;
  end;
  result:=Parent;
  inc(Steps);
 end;
end;

// The basins by union of the storeys over every edge, numbered from zero in the order of their first storey
function TpvScene3DPlanetWaterStoreys.Basins(out aBasinOfStorey:TInt32Array):TpvInt32;
var Parents:TInt32Array;
    Index,EdgeIndex,RootA,RootB:TpvInt32;
    Numbers:TInt32Array;

 function Root(aIndex:TpvInt32):TpvInt32;
 var Next:TpvInt32;
     Fault:Boolean;
 begin
  //result:=aIndex;
  //while Parents[result]<>result do begin
  // result:=Parents[result];
  //end;
  result:=GuardedRoot(Parents,aIndex,fCountStoreys,Fault);
  if Fault then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Broken link of the basin of storey %d',[aIndex]);
  end;
  while Parents[aIndex]<>result do begin
   Next:=Parents[aIndex];
   Parents[aIndex]:=result;
   aIndex:=Next;
  end;
 end;

begin
 Parents:=nil;
 SetLength(Parents,fCountStoreys);
 for Index:=0 to fCountStoreys-1 do begin
  Parents[Index]:=Index;
 end;
 for EdgeIndex:=0 to fCountEdges-1 do begin
  RootA:=Root(fEdges[EdgeIndex].StoreyA);
  RootB:=Root(fEdges[EdgeIndex].StoreyB);
  if RootA<>RootB then begin
   if RootA<RootB then begin
    Parents[RootB]:=RootA;
   end else begin
    Parents[RootA]:=RootB;
   end;
  end;
 end;
 Numbers:=nil;
 SetLength(Numbers,fCountStoreys);
 aBasinOfStorey:=nil;
 SetLength(aBasinOfStorey,fCountStoreys);
 result:=0;
 for Index:=0 to fCountStoreys-1 do begin
  RootA:=Root(Index);
  if RootA=Index then begin
   Numbers[Index]:=result;
   inc(result);
  end;
  aBasinOfStorey[Index]:=Numbers[RootA];
 end;
end;

function TpvScene3DPlanetWaterStoreys.HasWater:Boolean;
var Index:TpvInt32;
begin
 result:=(fCountBoundAmounts>0) or (TransitTotal>0);
 if not result then begin
  for Index:=0 to fCountStoreys-1 do begin
   if fStoreys[Index].Amount>0 then begin
    result:=true;
    exit;
   end;
  end;
 end;
end;

// The figures of the topology and of its water (see the declaration). A histogram is a count per bucket, the bucket
// the value itself up to its last one, which takes all larger values. The block of a group as the GPU keeps it: its
// texel table of 8 bytes per texel, 12 bytes per storey and 20 per edge it owns, in a class of 1 to 32 KiB or a chain
// of blocks of 32 KiB.
function TpvScene3DPlanetWaterStoreys.Histogram(const aGroupSize:TpvInt32):TpvUTF8String;
const Buckets=17;
      CountClasses=7;
      TexelTableBytes=8;
      StoreyBytes=12;
      EdgeBytes=20;
      SmallestClassBytes=1024;
      LargestClassBytes=32768;
type TBuckets=array[0..Buckets-1] of TpvInt64;
     TClasses=array[0..CountClasses-1] of TpvInt64;
var TexelIndex,StoreyIndex,EdgeIndex,RootA,RootB,GroupKey,Slot,GroupsPerRow,Index,ClassIndex,CountGroups,
    MostStoreys,MostEdges,MostDegree,MostComponent,Components,Wet,Pressurized,WetGroups,Closed,MostSide:TpvInt32;
    StoreysPerTexel,EdgesPerStorey,EdgesPerSide,ComponentSizes:TBuckets;
    Classes:TClasses;
    Parents,ComponentSize,GroupStoreys,GroupEdges,GroupWet,SideCounts,GroupOfTexel:TInt32Array;
    GroupTable:TIndexTable;
    Bytes,ClassBytes,TotalBytes,MostBytes,Amount,PressurizedAmount:TpvInt64;
    Edge:PEdge;
    Texel:PTexel;

 function Find(const aIndex:TpvInt32):TpvInt32;
 var Index,Next:TpvInt32;
 begin
  result:=aIndex;
  while Parents[result]<>result do begin
   result:=Parents[result];
  end;
  Index:=aIndex;
  while Parents[Index]<>result do begin
   Next:=Parents[Index];
   Parents[Index]:=result;
   Index:=Next;
  end;
 end;

 procedure Add(var aBuckets:TBuckets;const aValue:TpvInt64);
 begin
  if aValue>=(Buckets-1) then begin
   inc(aBuckets[Buckets-1]);
  end else begin
   inc(aBuckets[aValue]);
  end;
 end;

 function Line(const aName:TpvUTF8String;const aBuckets:TBuckets):TpvUTF8String;
 var Index:TpvInt32;
 begin
  result:=aName+':';
  for Index:=0 to Buckets-1 do begin
   if aBuckets[Index]<>0 then begin
    if Index=(Buckets-1) then begin
     result:=result+' '+IntToStr(Index)+'+='+IntToStr(aBuckets[Index]);
    end else begin
     result:=result+' '+IntToStr(Index)+'='+IntToStr(aBuckets[Index]);
    end;
   end;
  end;
  result:=result+#10;
 end;

begin
 FillChar(StoreysPerTexel,SizeOf(TBuckets),#0);
 FillChar(EdgesPerStorey,SizeOf(TBuckets),#0);
 FillChar(EdgesPerSide,SizeOf(TBuckets),#0);
 FillChar(ComponentSizes,SizeOf(TBuckets),#0);
 FillChar(Classes,SizeOf(TClasses),#0);
 GroupsPerRow:=(fResolution+aGroupSize-1) div aGroupSize;
 GroupTable:=TIndexTable.Create;
 try

  // The groups of the texels, the storeys per texel
  GroupStoreys:=nil;
  GroupEdges:=nil;
  GroupWet:=nil;
  GroupOfTexel:=nil;
  SetLength(GroupOfTexel,fCountTexels);
  CountGroups:=0;
  MostStoreys:=0;
  for TexelIndex:=0 to fCountTexels-1 do begin
   Texel:=@fTexels[TexelIndex];
   GroupKey:=((Texel^.Y div aGroupSize)*GroupsPerRow)+(Texel^.X div aGroupSize);
   Slot:=GroupTable.Find(GroupKey);
   if Slot<0 then begin
    Slot:=CountGroups;
    inc(CountGroups);
    GroupTable.Add(GroupKey,Slot);
    if length(GroupStoreys)<CountGroups then begin
     SetLength(GroupStoreys,(CountGroups*2)+64);
     SetLength(GroupEdges,(CountGroups*2)+64);
     SetLength(GroupWet,(CountGroups*2)+64);
    end;
    GroupStoreys[Slot]:=0;
    GroupEdges[Slot]:=0;
    GroupWet[Slot]:=0;
   end;
   GroupOfTexel[TexelIndex]:=Slot;
   inc(GroupStoreys[Slot],Texel^.CountStoreys);
   Add(StoreysPerTexel,Texel^.CountStoreys);
   MostStoreys:=Max(MostStoreys,Texel^.CountStoreys);
  end;

  // The edges per storey, the water, the closed storeys connected by edges between two closed storeys
  Parents:=nil;
  SetLength(Parents,fCountStoreys);
  MostDegree:=0;
  Wet:=0;
  Pressurized:=0;
  Closed:=0;
  Amount:=0;
  PressurizedAmount:=0;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   Parents[StoreyIndex]:=StoreyIndex;
   Add(EdgesPerStorey,fStoreys[StoreyIndex].CountEdges);
   MostDegree:=Max(MostDegree,fStoreys[StoreyIndex].CountEdges);
   if fStoreys[StoreyIndex].Ceiling<>HeightOpen then begin
    inc(Closed);
   end;
   if fStoreys[StoreyIndex].Amount>0 then begin
    inc(Wet);
    inc(Amount,fStoreys[StoreyIndex].Amount);
    inc(GroupWet[GroupOfTexel[fStoreys[StoreyIndex].Texel]]);
   end;
   if fStoreys[StoreyIndex].Pressurized then begin
    inc(Pressurized);
    inc(PressurizedAmount,fStoreys[StoreyIndex].Amount);
   end;
  end;
  SideCounts:=nil;
  SetLength(SideCounts,fCountTexels*4);
  for Index:=0 to (fCountTexels*4)-1 do begin
   SideCounts[Index]:=0;
  end;
  for EdgeIndex:=0 to fCountEdges-1 do begin
   Edge:=@fEdges[EdgeIndex];
   TexelIndex:=fStoreys[Edge^.StoreyA].Texel;
   inc(SideCounts[(TexelIndex*4)+Edge^.Side]);
   inc(GroupEdges[GroupOfTexel[TexelIndex]]);
   if (fStoreys[Edge^.StoreyA].Ceiling<>HeightOpen) and (fStoreys[Edge^.StoreyB].Ceiling<>HeightOpen) then begin
    RootA:=Find(Edge^.StoreyA);
    RootB:=Find(Edge^.StoreyB);
    if RootA<>RootB then begin
     if RootA<RootB then begin
      Parents[RootB]:=RootA;
     end else begin
      Parents[RootA]:=RootB;
     end;
    end;
   end;
  end;
  MostSide:=0;
  for Index:=0 to (fCountTexels*4)-1 do begin
   if SideCounts[Index]>0 then begin
    Add(EdgesPerSide,SideCounts[Index]);
    MostSide:=Max(MostSide,SideCounts[Index]);
   end;
  end;
  ComponentSize:=nil;
  SetLength(ComponentSize,fCountStoreys);
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   ComponentSize[StoreyIndex]:=0;
  end;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   if fStoreys[StoreyIndex].Ceiling<>HeightOpen then begin
    inc(ComponentSize[Find(StoreyIndex)]);
   end;
  end;
  Components:=0;
  MostComponent:=0;
  for StoreyIndex:=0 to fCountStoreys-1 do begin
   if ComponentSize[StoreyIndex]>0 then begin
    inc(Components);
    Add(ComponentSizes,ComponentSize[StoreyIndex]);
    MostComponent:=Max(MostComponent,ComponentSize[StoreyIndex]);
   end;
  end;

  // The blocks of the groups
  MostEdges:=0;
  MostBytes:=0;
  TotalBytes:=0;
  WetGroups:=0;
  for Slot:=0 to CountGroups-1 do begin
   Bytes:=(TpvInt64(aGroupSize)*aGroupSize*TexelTableBytes)+(TpvInt64(GroupStoreys[Slot])*StoreyBytes)+(TpvInt64(GroupEdges[Slot])*EdgeBytes);
   MostBytes:=Max(MostBytes,Bytes);
   MostEdges:=Max(MostEdges,GroupEdges[Slot]);
   if GroupWet[Slot]>0 then begin
    inc(WetGroups);
   end;
   if Bytes>LargestClassBytes then begin
    ClassIndex:=CountClasses-1;
    ClassBytes:=((Bytes+LargestClassBytes-1) div LargestClassBytes)*LargestClassBytes;
   end else begin
    ClassIndex:=0;
    ClassBytes:=SmallestClassBytes;
    while ClassBytes<Bytes do begin
     ClassBytes:=ClassBytes*2;
     inc(ClassIndex);
    end;
   end;
   inc(Classes[ClassIndex]);
   inc(TotalBytes,ClassBytes);
  end;

 finally
  FreeAndNil(GroupTable);
 end;

 result:='Geometry: '+IntToStr(fCountTexels)+' texels, '+IntToStr(fCountStoreys)+' storeys ('+IntToStr(Closed)+' closed), '+
         IntToStr(fCountEdges)+' edges, at most '+IntToStr(MostStoreys)+' storeys in a texel, '+IntToStr(MostDegree)+
         ' edges at a storey, '+IntToStr(MostSide)+' openings on a side'+#10+
         Line('Storeys per texel (K)',StoreysPerTexel)+
         Line('Edges per storey',EdgesPerStorey)+
         Line('Openings per side',EdgesPerSide)+
         'Connected closed storeys: '+IntToStr(Components)+' runs, the longest '+IntToStr(MostComponent)+' storeys'+#10+
         Line('Storeys per run',ComponentSizes)+
         'Groups of '+IntToStr(aGroupSize)+'x'+IntToStr(aGroupSize)+': '+IntToStr(CountGroups)+', at most '+IntToStr(MostEdges)+
         ' edges and '+IntToStr(MostBytes)+' bytes in one, '+IntToStr((TotalBytes+1048575) div 1048576)+' MiB in blocks'+#10+
         'Blocks of 1, 2, 4, 8, 16, 32 KiB and chains: '+IntToStr(Classes[0])+', '+IntToStr(Classes[1])+', '+IntToStr(Classes[2])+', '+
         IntToStr(Classes[3])+', '+IntToStr(Classes[4])+', '+IntToStr(Classes[5])+', '+IntToStr(Classes[6])+#10+
         'Water: '+IntToStr(Wet)+' wet storeys, '+IntToStr(Pressurized)+' pressurized, '+IntToStr(WetGroups)+' wet groups, '+
         IntToStr(Amount)+' units in all, '+IntToStr(PressurizedAmount)+' under pressure, '+IntToStr(fCountBoundAmounts)+' bound amounts'+#10;
end;

// The water: a header (signature, version, resolution, height units per meter, slot, counts), then every wet storey
// (texel index, bottom, ceiling, amount, pressure), every bound amount, the water under way of every pump by its
// intake and outlet (texel and bottom each). Heights and amounts are in units of a meter, independent of the grid of
// the volume. The memory of the flows is not saved: after loading the water starts to flow anew.
procedure TpvScene3DPlanetWaterStoreys.SaveToStream(const aStream:TStream);
var Version,Resolution,KappaInverse,HeightUnits,CountWet,CountBound,CountPumps,Index,TexelIndex,Bottom,Ceiling:TpvInt32;
    Amount:TpvInt64;
    Flag:TpvUInt8;

 procedure WritePump(const aPump:TPump);
 begin
  aStream.WriteBuffer(aPump.IntakeTexel,SizeOf(TpvInt32));
  aStream.WriteBuffer(aPump.IntakeBottom,SizeOf(TpvInt32));
  aStream.WriteBuffer(aPump.OutletTexel,SizeOf(TpvInt32));
  aStream.WriteBuffer(aPump.OutletBottom,SizeOf(TpvInt32));
  aStream.WriteBuffer(aPump.InTransit,SizeOf(TpvInt64));
 end;

begin
 aStream.WriteBuffer(StreamSignature,SizeOf(StreamSignature));
 Version:=StreamVersion;
 aStream.WriteBuffer(Version,SizeOf(TpvInt32));
 Resolution:=fResolution;
 aStream.WriteBuffer(Resolution,SizeOf(TpvInt32));
 HeightUnits:=UnitsPerMeter;
 aStream.WriteBuffer(HeightUnits,SizeOf(TpvInt32));
 KappaInverse:=fParameters.KappaInverse;
 aStream.WriteBuffer(KappaInverse,SizeOf(TpvInt32));
 CountWet:=0;
 for Index:=0 to fCountStoreys-1 do begin
  if fStoreys[Index].Amount>0 then begin
   inc(CountWet);
  end;
 end;
 CountBound:=fCountBoundAmounts;
 CountPumps:=fCountPumps+fCountPendingTransits;
 aStream.WriteBuffer(CountWet,SizeOf(TpvInt32));
 aStream.WriteBuffer(CountBound,SizeOf(TpvInt32));
 aStream.WriteBuffer(CountPumps,SizeOf(TpvInt32));
 for Index:=0 to fCountStoreys-1 do begin
  if fStoreys[Index].Amount>0 then begin
   TexelIndex:=fTexels[fStoreys[Index].Texel].Index;
   Bottom:=fStoreys[Index].Bottom;
   Ceiling:=fStoreys[Index].Ceiling;
   Amount:=fStoreys[Index].Amount;
   if fStoreys[Index].Pressurized then begin
    Flag:=1;
   end else begin
    Flag:=0;
   end;
   aStream.WriteBuffer(TexelIndex,SizeOf(TpvInt32));
   aStream.WriteBuffer(Bottom,SizeOf(TpvInt32));
   aStream.WriteBuffer(Ceiling,SizeOf(TpvInt32));
   aStream.WriteBuffer(Amount,SizeOf(TpvInt64));
   aStream.WriteBuffer(Flag,SizeOf(TpvUInt8));
  end;
 end;
 for Index:=0 to fCountBoundAmounts-1 do begin
  TexelIndex:=fBoundAmounts[Index].TexelIndex;
  Bottom:=fBoundAmounts[Index].Bottom;
  Ceiling:=fBoundAmounts[Index].Ceiling;
  Amount:=fBoundAmounts[Index].Amount;
  aStream.WriteBuffer(TexelIndex,SizeOf(TpvInt32));
  aStream.WriteBuffer(Bottom,SizeOf(TpvInt32));
  aStream.WriteBuffer(Ceiling,SizeOf(TpvInt32));
  aStream.WriteBuffer(Amount,SizeOf(TpvInt64));
 end;
 for Index:=0 to fCountPumps-1 do begin
  WritePump(fPumps[Index]);
 end;
 for Index:=0 to fCountPendingTransits-1 do begin
  WritePump(fPendingTransits[Index]);
 end;
end;

// Loads the water onto the current storeys: a wet storey of the same texel and boundaries takes its amount (and its
// pressure) exactly; one of other boundaries is booked over by its overlaps as a change of the ground (see the unit
// comment); the memory of every flow starts at zero
procedure TpvScene3DPlanetWaterStoreys.LoadFromStream(const aStream:TStream);
type TSavedStorey=record
      TexelIndex:TpvInt32;
      Bottom:TpvInt32;
      Ceiling:TpvInt32;
      Amount:TpvInt64;
      Pressurized:Boolean;
      Storey:TpvInt32;
     end;
     TSavedStoreys=array of TSavedStorey;
var Signature:array[0..3] of AnsiChar;
    Version,Resolution,KappaInverse,CountWet,CountBound,CountPumps,Index,Slot,StoreyIndex,LayerIndex,CountLayers,
    First,Last,CountRestore,HeightUnits:TpvInt32;
    Pump:TPump;
    Saved:TSavedStoreys;
    Restore:TPendingTexels;
    Flag:TpvUInt8;
    Exact,TexelExact:Boolean;
    Layers:TLayers;
    Amount:TpvInt64;
    Bound:PBoundAmount;
begin
 aStream.ReadBuffer(Signature,SizeOf(Signature));
 if (Signature[0]<>StreamSignature[0]) or (Signature[1]<>StreamSignature[1]) or
    (Signature[2]<>StreamSignature[2]) or (Signature[3]<>StreamSignature[3]) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('No water of storeys');
 end;
 aStream.ReadBuffer(Version,SizeOf(TpvInt32));
 if Version<>StreamVersion then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Unknown version of the water of storeys');
 end;
 aStream.ReadBuffer(Resolution,SizeOf(TpvInt32));
 if Resolution<>fResolution then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water of storeys of another resolution');
 end;
 aStream.ReadBuffer(HeightUnits,SizeOf(TpvInt32));
 if HeightUnits<>UnitsPerMeter then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water of storeys of other units');
 end;
 aStream.ReadBuffer(KappaInverse,SizeOf(TpvInt32));
 aStream.ReadBuffer(CountWet,SizeOf(TpvInt32));
 aStream.ReadBuffer(CountBound,SizeOf(TpvInt32));
 aStream.ReadBuffer(CountPumps,SizeOf(TpvInt32));
 if (CountWet<0) or (CountBound<0) or (CountPumps<0) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Corrupt water of storeys');
 end;
 Saved:=nil;
 SetLength(Saved,CountWet);
 for Index:=0 to CountWet-1 do begin
  aStream.ReadBuffer(Saved[Index].TexelIndex,SizeOf(TpvInt32));
  aStream.ReadBuffer(Saved[Index].Bottom,SizeOf(TpvInt32));
  aStream.ReadBuffer(Saved[Index].Ceiling,SizeOf(TpvInt32));
  aStream.ReadBuffer(Saved[Index].Amount,SizeOf(TpvInt64));
  aStream.ReadBuffer(Flag,SizeOf(TpvUInt8));
  Saved[Index].Pressurized:=Flag<>0;
  if (Saved[Index].Amount<0) or (Saved[Index].TexelIndex<0) or (Saved[Index].TexelIndex>=(fResolution*fResolution)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Corrupt water of storeys');
  end;
 end;

 // No water of before, no memory, nothing bound
 for StoreyIndex:=0 to fCountStoreys-1 do begin
  fStoreys[StoreyIndex].Amount:=0;
  fStoreys[StoreyIndex].Pressurized:=false;
  fStoreys[StoreyIndex].WarmValid:=false;
 end;
 for Index:=0 to fCountEdges-1 do begin
  fEdges[Index].FlowAB:=0;
  fEdges[Index].FlowBA:=0;
  fEdges[Index].TransferAB:=0;
  fEdges[Index].TransferBA:=0;
 end;
 fCountBoundAmounts:=0;

 // The saved storeys come texel by texel from the bottom up; a texel whose every saved storey is a storey of it now
 // takes its water exactly, the others are books over below
 for Index:=1 to CountWet-1 do begin
  if (Saved[Index].TexelIndex<Saved[Index-1].TexelIndex) or
     ((Saved[Index].TexelIndex=Saved[Index-1].TexelIndex) and (Saved[Index].Bottom<Saved[Index-1].Ceiling)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Corrupt water of storeys');
  end;
 end;
 Exact:=true;
 First:=0;
 while First<CountWet do begin
  Last:=First;
  while ((Last+1)<CountWet) and (Saved[Last+1].TexelIndex=Saved[First].TexelIndex) do begin
   inc(Last);
  end;
  Slot:=FindTexelSlot(Saved[First].TexelIndex);
  TexelExact:=Slot>=0;
  for Index:=First to Last do begin
   Saved[Index].Storey:=-1;
   if Slot>=0 then begin
    for LayerIndex:=fTexels[Slot].FirstStorey to (fTexels[Slot].FirstStorey+fTexels[Slot].CountStoreys)-1 do begin
     if (fStoreys[LayerIndex].Bottom=Saved[Index].Bottom) and (fStoreys[LayerIndex].Ceiling=Saved[Index].Ceiling) then begin
      Saved[Index].Storey:=LayerIndex;
      break;
     end;
    end;
   end;
   if Saved[Index].Storey<0 then begin
    TexelExact:=false;
   end;
  end;
  if TexelExact then begin
   for Index:=First to Last do begin
    StoreyIndex:=Saved[Index].Storey;
    inc(fStoreys[StoreyIndex].Amount,Saved[Index].Amount);
    fStoreys[StoreyIndex].Pressurized:=Saved[Index].Pressurized and (fStoreys[StoreyIndex].Ceiling<>HeightOpen);
   end;
  end else begin
   Exact:=false;
   for Index:=First to Last do begin
    Saved[Index].Storey:=-1;
   end;
   // First the saved storeys in place of the current ones (no water moves, there is none yet)
   CountLayers:=(Last-First)+1;
   Layers:=nil;
   SetLength(Layers,CountLayers);
   for Index:=First to Last do begin
    Layers[Index-First].Bottom:=Saved[Index].Bottom;
    Layers[Index-First].Ceiling:=Saved[Index].Ceiling;
   end;
   MarkTexel(Saved[First].TexelIndex mod fResolution,Saved[First].TexelIndex div fResolution,Layers,CountLayers,
             TexelArea(Saved[First].TexelIndex));
  end;
  First:=Last+1;
 end;
 if not Exact then begin
  // The current storeys of the texels of other boundaries, kept to be marked again afterwards
  CountRestore:=0;
  Restore:=nil;
  SetLength(Restore,fCountPending);
  for Index:=0 to fCountPending-1 do begin
   Restore[CountRestore].Index:=fPending[Index].Index;
   Slot:=FindTexelSlot(fPending[Index].Index);
   if Slot>=0 then begin
    Restore[CountRestore].Area:=fTexels[Slot].Area;
    Restore[CountRestore].CountLayers:=fTexels[Slot].CountStoreys;
    SetLength(Restore[CountRestore].Layers,fTexels[Slot].CountStoreys);
    for LayerIndex:=0 to fTexels[Slot].CountStoreys-1 do begin
     Restore[CountRestore].Layers[LayerIndex].Bottom:=fStoreys[fTexels[Slot].FirstStorey+LayerIndex].Bottom;
     Restore[CountRestore].Layers[LayerIndex].Ceiling:=fStoreys[fTexels[Slot].FirstStorey+LayerIndex].Ceiling;
    end;
   end else begin
    Restore[CountRestore].Area:=AreaOne;
    Restore[CountRestore].CountLayers:=0;
    Restore[CountRestore].Layers:=nil;
   end;
   inc(CountRestore);
  end;
  ApplyTopology;
  // Then their water onto the saved storeys
  for Index:=0 to CountWet-1 do begin
   if Saved[Index].Storey<0 then begin
    StoreyIndex:=FindStoreyAt(Saved[Index].TexelIndex,Saved[Index].Bottom);
    if StoreyIndex>=0 then begin
     inc(fStoreys[StoreyIndex].Amount,Saved[Index].Amount);
     fStoreys[StoreyIndex].Pressurized:=Saved[Index].Pressurized and (fStoreys[StoreyIndex].Ceiling<>HeightOpen);
    end;
   end;
  end;
  // And the current storeys again, so that the water is booked over as for a change of the ground
  for Index:=0 to CountRestore-1 do begin
   MarkTexel(Restore[Index].Index mod fResolution,Restore[Index].Index div fResolution,Restore[Index].Layers,
             Restore[Index].CountLayers,Restore[Index].Area);
  end;
  ApplyTopology;
 end;

 // Bound water and water under way in pumps
 for Index:=0 to CountBound-1 do begin
  if length(fBoundAmounts)<=fCountBoundAmounts then begin
   SetLength(fBoundAmounts,(fCountBoundAmounts*2)+16);
  end;
  Bound:=@fBoundAmounts[fCountBoundAmounts];
  inc(fCountBoundAmounts);
  aStream.ReadBuffer(Bound^.TexelIndex,SizeOf(TpvInt32));
  aStream.ReadBuffer(Bound^.Bottom,SizeOf(TpvInt32));
  aStream.ReadBuffer(Bound^.Ceiling,SizeOf(TpvInt32));
  aStream.ReadBuffer(Bound^.Amount,SizeOf(TpvInt64));
 end;
 // The water under way to the registered pump of the same intake and outlet, else kept until such a pump is
 // registered (it stays in the balance)
 fCountPendingTransits:=0;
 for Index:=0 to CountPumps-1 do begin
  aStream.ReadBuffer(Pump.IntakeTexel,SizeOf(TpvInt32));
  aStream.ReadBuffer(Pump.IntakeBottom,SizeOf(TpvInt32));
  aStream.ReadBuffer(Pump.OutletTexel,SizeOf(TpvInt32));
  aStream.ReadBuffer(Pump.OutletBottom,SizeOf(TpvInt32));
  aStream.ReadBuffer(Pump.InTransit,SizeOf(TpvInt64));
  if Pump.InTransit<0 then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Corrupt water of storeys');
  end;
  if Pump.InTransit=0 then begin
   continue;
  end;
  Slot:=-1;
  for LayerIndex:=0 to fCountPumps-1 do begin
   if (fPumps[LayerIndex].IntakeTexel=Pump.IntakeTexel) and (fPumps[LayerIndex].IntakeBottom=Pump.IntakeBottom) and
      (fPumps[LayerIndex].OutletTexel=Pump.OutletTexel) and (fPumps[LayerIndex].OutletBottom=Pump.OutletBottom) and
      (fPumps[LayerIndex].InTransit=0) then begin
    Slot:=LayerIndex;
    break;
   end;
  end;
  if Slot>=0 then begin
   fPumps[Slot].InTransit:=Pump.InTransit;
  end else begin
   if length(fPendingTransits)<=fCountPendingTransits then begin
    SetLength(fPendingTransits,(fCountPendingTransits*2)+4);
   end;
   Pump.Active:=false;
   Pump.Rate:=0;
   fPendingTransits[fCountPendingTransits]:=Pump;
   inc(fCountPendingTransits);
  end;
 end;
end;

{ TpvScene3DPlanetWaterStoreysReference }

constructor TpvScene3DPlanetWaterStoreysReference.Create(const aWater:TpvScene3DPlanetWaterStoreys);
begin
 inherited Create;
 fWater:=aWater;
 Synchronize;
end;

// Takes the storeys, edges, water and pressure of the integer model as they are now (the memory of the flows anew)
procedure TpvScene3DPlanetWaterStoreysReference.Synchronize;
var Index:TpvInt32;
begin
 SetLength(fBoundAmounts,fWater.CountBoundAmounts);
 SetLength(fBoundTargets,fWater.CountBoundAmounts);
 for Index:=0 to fWater.CountBoundAmounts-1 do begin
  fBoundAmounts[Index]:=fWater.BoundAmounts[Index].Amount;
  fBoundTargets[Index]:=fWater.BoundTarget(@fWater.BoundAmounts[Index]);
 end;
 SetLength(fAmounts,fWater.CountStoreys);
 SetLength(fRise,fWater.CountStoreys);
 SetLength(fPressurized,fWater.CountStoreys);
 SetLength(fWarm,fWater.CountStoreys);
 SetLength(fWarmValid,fWater.CountStoreys);
 SetLength(fHeads,fWater.CountStoreys);
 SetLength(fOldPressurized,fWater.CountStoreys);
 SetLength(fOutflows,fWater.CountStoreys);
 for Index:=0 to fWater.CountStoreys-1 do begin
  fAmounts[Index]:=fWater.Storeys[Index].Amount;
  fRise[Index]:=fWater.Storeys[Index].Rise;
  fPressurized[Index]:=fWater.Storeys[Index].Pressurized;
  fWarmValid[Index]:=false;
  fWarm[Index]:=0.0;
 end;
 SetLength(fFlowAB,fWater.CountEdges);
 SetLength(fFlowBA,fWater.CountEdges);
 SetLength(fTransferAB,fWater.CountEdges);
 SetLength(fTransferBA,fWater.CountEdges);
 for Index:=0 to fWater.CountEdges-1 do begin
  fFlowAB[Index]:=0.0;
  fFlowBA[Index]:=0.0;
  fTransferAB[Index]:=0.0;
  fTransferBA[Index]:=0.0;
 end;
end;

function TpvScene3DPlanetWaterStoreysReference.Column(const aStorey:TpvInt32):TpvDouble;
begin
 result:=(fAmounts[aStorey]*TpvScene3DPlanetWaterStoreys.AreaOne)/fWater.Texels[fWater.Storeys[aStorey].Texel].Area;
end;

function TpvScene3DPlanetWaterStoreysReference.Head(const aStorey:TpvInt32;const aPressurized:Boolean):TpvDouble;
var Storey:TpvScene3DPlanetWaterStoreys.PStorey;
    ColumnValue,Clearance:TpvDouble;
begin
 Storey:=@fWater.Storeys[aStorey];
 ColumnValue:=Column(aStorey);
 if Storey^.Ceiling=TpvScene3DPlanetWaterStoreys.HeightOpen then begin
  result:=Storey^.Bottom+ColumnValue;
 end else begin
  Clearance:=Storey^.Ceiling-Storey^.Bottom;
  if aPressurized or (ColumnValue>=Clearance) then begin
   result:=Storey^.Ceiling+((ColumnValue-Clearance)*fWater.Parameters.KappaInverse);
  end else begin
   result:=Storey^.Bottom+ColumnValue;
  end;
 end;
end;

function TpvScene3DPlanetWaterStoreysReference.Head(const aStorey:TpvInt32):TpvDouble;
begin
 result:=Head(aStorey,fPressurized[aStorey]);
end;

function TpvScene3DPlanetWaterStoreysReference.Level(const aStorey:TpvInt32):TpvDouble;
var Storey:TpvScene3DPlanetWaterStoreys.PStorey;
begin
 Storey:=@fWater.Storeys[aStorey];
 if Storey^.Ceiling=TpvScene3DPlanetWaterStoreys.HeightOpen then begin
  result:=Storey^.Bottom+Column(aStorey);
 end else begin
  result:=Storey^.Bottom+Min(Column(aStorey),TpvDouble(Storey^.Ceiling-Storey^.Bottom));
 end;
end;

function TpvScene3DPlanetWaterStoreysReference.Full(const aStorey:TpvInt32):Boolean;
var Storey:TpvScene3DPlanetWaterStoreys.PStorey;
begin
 Storey:=@fWater.Storeys[aStorey];
 result:=(Storey^.Ceiling<>TpvScene3DPlanetWaterStoreys.HeightOpen) and
         (fPressurized[aStorey] or (Column(aStorey)>=(Storey^.Ceiling-Storey^.Bottom)));
end;

function TpvScene3DPlanetWaterStoreysReference.OverLip(const aStorey:TpvInt32;const aLow:TpvDouble):TpvDouble;
var Storey:TpvScene3DPlanetWaterStoreys.PStorey;
begin
 Storey:=@fWater.Storeys[aStorey];
 if aLow<=Storey^.Bottom then begin
  result:=fAmounts[aStorey];
 end else begin
  result:=Max(0.0,fAmounts[aStorey]-(((aLow-Storey^.Bottom)*fWater.Texels[Storey^.Texel].Area)/TpvScene3DPlanetWaterStoreys.AreaOne));
 end;
end;

function TpvScene3DPlanetWaterStoreysReference.TotalAmount:TpvDouble;
var Index:TpvInt32;
begin
 result:=0.0;
 for Index:=0 to length(fAmounts)-1 do begin
  result:=result+fAmounts[Index];
 end;
end;

function TpvScene3DPlanetWaterStoreysReference.BoundTotal:TpvDouble;
var Index:TpvInt32;
begin
 result:=0.0;
 for Index:=0 to length(fBoundAmounts)-1 do begin
  result:=result+fBoundAmounts[Index];
 end;
end;

// One step of the same model in double precision (see TpvScene3DPlanetWaterStoreys.Step): the same rounds, branches,
// limit per lip and active set, the storage of the slot exact, the implicit solve independent of the integer one (a
// conjugate gradient solve over the diagonal) converged to a nanometer of head, every flow unquantized
procedure TpvScene3DPlanetWaterStoreysReference.Step;
const MaximumBranchRounds=8;
      MaximumPasses=64;
      //MaximumCorrections=20000;
      // Unquantized transfers may still need corrections after their integer
      // counterparts have settled. Give the reference its own guard.
      MaximumCorrections=100000;
      ConvergedError=1e-3;
      MaximumIterations=1000000;
type TKinds=array of TpvScene3DPlanetWaterStoreys.TEdgeKind;
     TIndices=array of TpvInt32;
var Parameters:TpvScene3DPlanetWaterStoreys.TParameters;
    Storeys:TpvScene3DPlanetWaterStoreys.TStoreys;
    Edges:TpvScene3DPlanetWaterStoreys.TEdges;
    Adjacency:TpvScene3DPlanetWaterStoreys.TInt32Array;
    Kinds:TKinds;
    FixedHeads,Diagonal,Constant,Storage,Current,Residual,Preconditioned,Search,Product,Tentative,FreeAB,FreeBA,
    Desired,ClampValues,Maximum,CorrectionStep:TDoubles;
    PressurizedA,Pressurized,Clamped,Relaxed,Refine:TBooleans;
    OutEdges,Candidate:TIndices;
    BasinOfStorey:TpvScene3DPlanetWaterStoreys.TInt32Array;
    StoreyIndex,EdgeIndex,AdjacencyIndex,Other,PressurizedStorey,FreeStorey,Round,BranchRound,Index,Count,First,
    GroupEnd,Inserted,Passes,Basin,CountBasins,Strongest:TpvInt32;
    Edge:TpvScene3DPlanetWaterStoreys.PEdge;
    Strength,Attenuation,Conductance,Transfer,Sum,Factor,Available,Used,ColumnValue,Clearance,Fixed,Violation,Difference:TpvDouble;
    Changed,Crossed,Vented,Added,Bound:Boolean;
    Kind:TpvScene3DPlanetWaterStoreys.TEdgeKind;

 function FreeFlow(const aHeadFrom,aHeadTo,aLow,aOldFlow:TpvDouble):TpvDouble;
 begin
  if aHeadFrom<=aLow then begin
   result:=0.0;
  end else begin
   result:=Max(0.0,((Max(0.0,aHeadFrom-Max(aHeadTo,aLow))*Conductance)*Strength)+(aOldFlow*Attenuation));
  end;
 end;

 function BranchOf(const aEdge:TpvScene3DPlanetWaterStoreys.PEdge;const aHead,aHeadOther:TpvDouble;out aFixed:TpvDouble):TpvScene3DPlanetWaterStoreys.TEdgeKind;
 begin
  if aHeadOther>=aEdge^.High then begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed;
   aFixed:=aHeadOther;
  end else if aHead>=aEdge^.Low then begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed;
   aFixed:=Max(aHeadOther,TpvDouble(aEdge^.Low));
  end else if aHeadOther>aEdge^.Low then begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow;
   aFixed:=aHeadOther;
  end else begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed;
   aFixed:=0.0;
  end;
 end;

 // The matrix of the solve times a vector of heads (pressurized storeys only)
 procedure Multiply(const aVector:TDoubles;const aResult:TDoubles);
 var StoreyIndex,AdjacencyIndex,EdgeIndex,Other:TpvInt32;
     Value:TpvDouble;
 begin
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if not Pressurized[StoreyIndex] then begin
    continue;
   end;
   Value:=Diagonal[StoreyIndex]*aVector[StoreyIndex];
   for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
    EdgeIndex:=Adjacency[AdjacencyIndex];
    if (Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure) and not Clamped[EdgeIndex] then begin
     if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
      Other:=Edges[EdgeIndex].StoreyB;
     end else begin
      Other:=Edges[EdgeIndex].StoreyA;
     end;
     Value:=Value-((Edges[EdgeIndex].Conductance*Parameters.PressureConductanceFactor)*aVector[Other]);
    end;
   end;
   aResult[StoreyIndex]:=Value;
  end;
 end;

 // The system in the deficit form of the integer model (in amounts times FixedOne, the storage of the slot the
 // relative area over KappaInverse without rounding), solved by conjugate gradients over the diagonal to the error
 procedure Solve;
 var StoreyIndex,EdgeIndex,Iteration,Solved:TpvInt32;
     Edge:TpvScene3DPlanetWaterStoreys.PEdge;
     Area,Value,MaximumError,ResidualProduct,NewResidualProduct,Denominator,Alpha,Beta:TpvDouble;
 begin
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if Pressurized[StoreyIndex] then begin
    Area:=fWater.Texels[Storeys[StoreyIndex].Texel].Area;
    Storage[StoreyIndex]:=Area/Parameters.KappaInverse;
    Diagonal[StoreyIndex]:=Storage[StoreyIndex];
    Constant[StoreyIndex]:=((fAmounts[StoreyIndex]*TpvScene3DPlanetWaterStoreys.FixedOne)-(Area*(TpvDouble(Storeys[StoreyIndex].Ceiling)-Storeys[StoreyIndex].Bottom)))+
                           (Storage[StoreyIndex]*Storeys[StoreyIndex].Ceiling);
   end;
  end;
  for EdgeIndex:=0 to fWater.CountEdges-1 do begin
   Edge:=@Edges[EdgeIndex];
   if Clamped[EdgeIndex] or (ClampValues[EdgeIndex]<>0.0) then begin
    Value:=ClampValues[EdgeIndex]*TpvScene3DPlanetWaterStoreys.FixedOne;
    if Pressurized[Edge^.StoreyA] then begin
     Constant[Edge^.StoreyA]:=Constant[Edge^.StoreyA]-Value;
    end;
    if Pressurized[Edge^.StoreyB] then begin
     Constant[Edge^.StoreyB]:=Constant[Edge^.StoreyB]+Value;
    end;
    if Clamped[EdgeIndex] then begin
     continue;
    end;
   end;
   case Kinds[EdgeIndex] of
    TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure:begin
     Value:=Edge^.Conductance*Parameters.PressureConductanceFactor;
     Diagonal[Edge^.StoreyA]:=Diagonal[Edge^.StoreyA]+Value;
     Diagonal[Edge^.StoreyB]:=Diagonal[Edge^.StoreyB]+Value;
     Value:=Parameters.PressureAttenuation*(fFlowAB[EdgeIndex]-fFlowBA[EdgeIndex]);
     Constant[Edge^.StoreyA]:=Constant[Edge^.StoreyA]-Value;
     Constant[Edge^.StoreyB]:=Constant[Edge^.StoreyB]+Value;
    end;
    TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed:begin
     if PressurizedA[EdgeIndex] then begin
      PressurizedStorey:=Edge^.StoreyA;
     end else begin
      PressurizedStorey:=Edge^.StoreyB;
     end;
     Diagonal[PressurizedStorey]:=Diagonal[PressurizedStorey]+Edge^.Conductance;
     Constant[PressurizedStorey]:=Constant[PressurizedStorey]+(Edge^.Conductance*FixedHeads[EdgeIndex]);
    end;
    TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
     if PressurizedA[EdgeIndex] then begin
      PressurizedStorey:=Edge^.StoreyA;
     end else begin
      PressurizedStorey:=Edge^.StoreyB;
     end;
     Constant[PressurizedStorey]:=Constant[PressurizedStorey]+(Edge^.Conductance*(FixedHeads[EdgeIndex]-Edge^.Low));
    end;
    else begin
    end;
   end;
  end;
  Multiply(Current,Product);
  ResidualProduct:=0.0;
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if Pressurized[StoreyIndex] then begin
    Residual[StoreyIndex]:=Constant[StoreyIndex]-Product[StoreyIndex];
    Preconditioned[StoreyIndex]:=Residual[StoreyIndex]/Diagonal[StoreyIndex];
    Search[StoreyIndex]:=Preconditioned[StoreyIndex];
    ResidualProduct:=ResidualProduct+(Residual[StoreyIndex]*Preconditioned[StoreyIndex]);
   end;
  end;
  for Iteration:=0 to MaximumIterations do begin
   MaximumError:=0.0;
   Solved:=0;
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    if Pressurized[StoreyIndex] then begin
     //MaximumError:=Max(MaximumError,abs(Residual[StoreyIndex])/Storage[StoreyIndex]);
     Value:=abs(Residual[StoreyIndex])/Storage[StoreyIndex];
     if (length(Refine)>0) and Refine[StoreyIndex] then begin
      Value:=Value*2.0;
     end;
     MaximumError:=Max(MaximumError,Value);
     inc(Solved);
    end;
   end;
   if (Solved=0) or (MaximumError<=ConvergedError) then begin
    break;
   end;
   if Iteration=MaximumIterations then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Reference pressure solve not converged');
   end;
   Multiply(Search,Product);
   Denominator:=0.0;
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    if Pressurized[StoreyIndex] then begin
     Denominator:=Denominator+(Search[StoreyIndex]*Product[StoreyIndex]);
    end;
   end;
   Alpha:=ResidualProduct/Denominator;
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    if Pressurized[StoreyIndex] then begin
     Current[StoreyIndex]:=Current[StoreyIndex]+(Alpha*Search[StoreyIndex]);
    end;
   end;
   // The residual anew from the heads (no drift of a recursive residual)
   Multiply(Current,Product);
   NewResidualProduct:=0.0;
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    if Pressurized[StoreyIndex] then begin
     Residual[StoreyIndex]:=Constant[StoreyIndex]-Product[StoreyIndex];
     Preconditioned[StoreyIndex]:=Residual[StoreyIndex]/Diagonal[StoreyIndex];
     NewResidualProduct:=NewResidualProduct+(Residual[StoreyIndex]*Preconditioned[StoreyIndex]);
    end;
   end;
   Beta:=NewResidualProduct/ResidualProduct;
   ResidualProduct:=NewResidualProduct;
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    if Pressurized[StoreyIndex] then begin
     Search[StoreyIndex]:=Preconditioned[StoreyIndex]+(Beta*Search[StoreyIndex]);
    end;
   end;
  end;
 end;

 // Check the tentative booking independently of the integer solve. There is no flow quantization here.
 function BookingError(const aStorey:TpvInt32):TpvDouble;
 var Booked:TpvDouble;
 begin
  Booked:=(Tentative[aStorey]*TpvScene3DPlanetWaterStoreys.AreaOne)/fWater.Texels[Storeys[aStorey].Texel].Area;
  Booked:=Storeys[aStorey].Ceiling+((Booked-(Storeys[aStorey].Ceiling-Storeys[aStorey].Bottom))*Parameters.KappaInverse);
  result:=Booked-Current[aStorey];
 end;

 function RefineBooking(const aStorey:TpvInt32;const aError:TpvDouble):Boolean;
 var At,Pipe:TpvInt32;
     Correction,Received:TpvDouble;
 begin
  if length(Refine)=0 then begin
   SetLength(Refine,fWater.CountStoreys);
  end;
  if not Refine[aStorey] then begin
   Refine[aStorey]:=true;
   result:=true;
   exit;
  end;
  result:=false;
  for At:=Storeys[aStorey].FirstEdge to (Storeys[aStorey].FirstEdge+Storeys[aStorey].CountEdges)-1 do begin
   Pipe:=Adjacency[At];
   Correction:=fTransferAB[Pipe]-fTransferBA[Pipe];
   if not Clamped[Pipe] then begin
    Correction:=Correction-Desired[Pipe];
   end;
   Received:=Correction-ClampValues[Pipe];
   if Edges[Pipe].StoreyA=aStorey then begin
    Received:=-Received;
   end;
   if (Received<>0.0) and ((Received>0.0)=(aError>0.0)) then begin
    ClampValues[Pipe]:=Correction;
    result:=true;
   end;
  end;
 end;

begin
 Parameters:=fWater.Parameters;
 Storeys:=fWater.Storeys;
 Edges:=fWater.Edges;
 Adjacency:=fWater.Adjacency;
 Strength:=Parameters.Strength/TpvScene3DPlanetWaterStoreys.FixedOne;
 Attenuation:=Parameters.Attenuation/TpvScene3DPlanetWaterStoreys.FixedOne;
 Kinds:=nil;
 SetLength(Kinds,fWater.CountEdges);
 FixedHeads:=nil;
 SetLength(FixedHeads,fWater.CountEdges);
 PressurizedA:=nil;
 SetLength(PressurizedA,fWater.CountEdges);
 Clamped:=nil;
 SetLength(Clamped,fWater.CountEdges);
 ClampValues:=nil;
 SetLength(ClampValues,fWater.CountEdges);
 //ClampDirections:=nil;
 //SetLength(ClampDirections,fWater.CountEdges);
 Desired:=nil;
 SetLength(Desired,fWater.CountEdges);
 FreeAB:=nil;
 SetLength(FreeAB,fWater.CountEdges);
 FreeBA:=nil;
 SetLength(FreeBA,fWater.CountEdges);
 Diagonal:=nil;
 SetLength(Diagonal,fWater.CountStoreys);
 Constant:=nil;
 SetLength(Constant,fWater.CountStoreys);
 Storage:=nil;
 SetLength(Storage,fWater.CountStoreys);
 Current:=nil;
 SetLength(Current,fWater.CountStoreys);
 Residual:=nil;
 SetLength(Residual,fWater.CountStoreys);
 Preconditioned:=nil;
 SetLength(Preconditioned,fWater.CountStoreys);
 Search:=nil;
 SetLength(Search,fWater.CountStoreys);
 Product:=nil;
 SetLength(Product,fWater.CountStoreys);
 Tentative:=nil;
 SetLength(Tentative,fWater.CountStoreys);
 Pressurized:=nil;
 SetLength(Pressurized,fWater.CountStoreys);
 Relaxed:=nil;
 SetLength(Relaxed,fWater.CountEdges);
 CorrectionStep:=nil;
 BasinOfStorey:=nil;
 Candidate:=nil;
 Maximum:=nil;
 CountBasins:=0;
 OutEdges:=nil;

 // Release into the reference's own free space once, before any retries of the pressure solve.
 for Index:=0 to length(fBoundAmounts)-1 do begin
  StoreyIndex:=fBoundTargets[Index];
  if StoreyIndex>=0 then begin
   Available:=Max(0.0,fWater.StoreyCapacity(StoreyIndex)-fAmounts[StoreyIndex]);
   Transfer:=Min(Available,fBoundAmounts[Index]);
   fAmounts[StoreyIndex]:=fAmounts[StoreyIndex]+Transfer;
   fBoundAmounts[Index]:=fBoundAmounts[Index]-Transfer;
  end;
 end;
 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if (not fPressurized[StoreyIndex]) and (Storeys[StoreyIndex].Ceiling<>TpvScene3DPlanetWaterStoreys.HeightOpen) and
     (Column(StoreyIndex)>=(Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom)) then begin
   fPressurized[StoreyIndex]:=true;
   fWarmValid[StoreyIndex]:=false;
  end;
  fOldPressurized[StoreyIndex]:=fPressurized[StoreyIndex];
  Pressurized[StoreyIndex]:=fPressurized[StoreyIndex];
 end;

 Round:=0;
 repeat
  inc(Round);
  if Round>(fWater.CountStoreys+1) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Rounds of a reference step beyond the count of the storeys');
  end;

  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   fHeads[StoreyIndex]:=Head(StoreyIndex,Pressurized[StoreyIndex]);
   if not Pressurized[StoreyIndex] then begin
    fHeads[StoreyIndex]:=fHeads[StoreyIndex]+fRise[StoreyIndex];
   end;
   if Pressurized[StoreyIndex] then begin
    if fWarmValid[StoreyIndex] and fOldPressurized[StoreyIndex] then begin
     Current[StoreyIndex]:=fWarm[StoreyIndex];
    end else begin
     Current[StoreyIndex]:=Head(StoreyIndex,fOldPressurized[StoreyIndex]);
    end;
   end;
  end;

  for EdgeIndex:=0 to fWater.CountEdges-1 do begin
   Edge:=@Edges[EdgeIndex];
   Conductance:=Edge^.Conductance/TpvScene3DPlanetWaterStoreys.FixedOne;
   Clamped[EdgeIndex]:=false;
   ClampValues[EdgeIndex]:=0.0;
   Relaxed[EdgeIndex]:=false;
   if length(CorrectionStep)>0 then begin
    CorrectionStep[EdgeIndex]:=0.0;
   end;
   FreeAB[EdgeIndex]:=0.0;
   FreeBA[EdgeIndex]:=0.0;
   if (not Pressurized[Edge^.StoreyA]) and (not Pressurized[Edge^.StoreyB]) then begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free;
    FreeAB[EdgeIndex]:=FreeFlow(fHeads[Edge^.StoreyA],fHeads[Edge^.StoreyB],Edge^.Low,fFlowAB[EdgeIndex]);
    FreeBA[EdgeIndex]:=FreeFlow(fHeads[Edge^.StoreyB],fHeads[Edge^.StoreyA],Edge^.Low,fFlowBA[EdgeIndex]);
   end else if Pressurized[Edge^.StoreyA] and Pressurized[Edge^.StoreyB] then begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure;
   end else begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed;
   end;
  end;

  Refine:=nil;
  Passes:=0;
  repeat
   inc(Passes);
   if Passes>(MaximumPasses+MaximumCorrections) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Active set of the limit of a reference step does not settle');
   end;

   for BranchRound:=1 to MaximumBranchRounds do begin
    Changed:=false;
    for EdgeIndex:=0 to fWater.CountEdges-1 do begin
     if (Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free) or
        (Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure) then begin
      continue;
     end;
     Edge:=@Edges[EdgeIndex];
     if Pressurized[Edge^.StoreyA] then begin
      PressurizedStorey:=Edge^.StoreyA;
      FreeStorey:=Edge^.StoreyB;
      PressurizedA[EdgeIndex]:=true;
     end else begin
      PressurizedStorey:=Edge^.StoreyB;
      FreeStorey:=Edge^.StoreyA;
      PressurizedA[EdgeIndex]:=false;
     end;
     Kind:=BranchOf(Edge,Current[PressurizedStorey],fHeads[FreeStorey],Fixed);
     if Kind<>Kinds[EdgeIndex] then begin
      Changed:=true;
     end;
     Kinds[EdgeIndex]:=Kind;
     FixedHeads[EdgeIndex]:=Fixed;
    end;
    if (BranchRound>1) and not Changed then begin
     break;
    end;
    Solve;
   end;

   for EdgeIndex:=0 to fWater.CountEdges-1 do begin
    Edge:=@Edges[EdgeIndex];
    Conductance:=Edge^.Conductance/TpvScene3DPlanetWaterStoreys.FixedOne;
    fTransferAB[EdgeIndex]:=0.0;
    fTransferBA[EdgeIndex]:=0.0;
    // The flow at the solved heads, also of an edge of the active set (see TpvScene3DPlanetWaterStoreys.Step)
    //if Clamped[EdgeIndex] then begin
    // Transfer:=ClampValues[EdgeIndex];
    //end else
    begin
     case Kinds[EdgeIndex] of
      TpvScene3DPlanetWaterStoreys.TEdgeKind.Free:begin
       fTransferAB[EdgeIndex]:=FreeAB[EdgeIndex];
       fTransferBA[EdgeIndex]:=FreeBA[EdgeIndex];
       Desired[EdgeIndex]:=FreeAB[EdgeIndex]-FreeBA[EdgeIndex];
       continue;
      end;
      TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure:begin
       Transfer:=((Conductance*Parameters.PressureConductanceFactor)*(Current[Edge^.StoreyA]-Current[Edge^.StoreyB]))+
                 ((Parameters.PressureAttenuation/TpvScene3DPlanetWaterStoreys.FixedOne)*(fFlowAB[EdgeIndex]-fFlowBA[EdgeIndex]));
      end;
      TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed:begin
       if PressurizedA[EdgeIndex] then begin
        Transfer:=Conductance*(Current[Edge^.StoreyA]-FixedHeads[EdgeIndex]);
       end else begin
        Transfer:=-(Conductance*(Current[Edge^.StoreyB]-FixedHeads[EdgeIndex]));
       end;
      end;
      TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
       if PressurizedA[EdgeIndex] then begin
        Transfer:=-(Conductance*(FixedHeads[EdgeIndex]-Edge^.Low));
       end else begin
        Transfer:=Conductance*(FixedHeads[EdgeIndex]-Edge^.Low);
       end;
      end;
      else begin
       Transfer:=0.0;
      end;
     end;
    end;
    Desired[EdgeIndex]:=Transfer;
    {if Clamped[EdgeIndex] then begin
     Transfer:=ClampValues[EdgeIndex];
    end;}
    if Transfer>0.0 then begin
     fTransferAB[EdgeIndex]:=Transfer;
    end else begin
     fTransferBA[EdgeIndex]:=-Transfer;
    end;
   end;

   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    Count:=0;
    if length(OutEdges)<Storeys[StoreyIndex].CountEdges then begin
     SetLength(OutEdges,Storeys[StoreyIndex].CountEdges+16);
    end;
    for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
     EdgeIndex:=Adjacency[AdjacencyIndex];
     if ((Edges[EdgeIndex].StoreyA=StoreyIndex) and (fTransferAB[EdgeIndex]>0.0)) or
        ((Edges[EdgeIndex].StoreyB=StoreyIndex) and (fTransferBA[EdgeIndex]>0.0)) then begin
      Inserted:=Count;
      while (Inserted>0) and (Edges[OutEdges[Inserted-1]].Low<Edges[EdgeIndex].Low) do begin
       OutEdges[Inserted]:=OutEdges[Inserted-1];
       dec(Inserted);
      end;
      OutEdges[Inserted]:=EdgeIndex;
      inc(Count);
     end;
    end;
    Used:=0.0;
    First:=0;
    while First<Count do begin
     GroupEnd:=First;
     while ((GroupEnd+1)<Count) and (Edges[OutEdges[GroupEnd+1]].Low=Edges[OutEdges[First]].Low) do begin
      inc(GroupEnd);
     end;
     Available:=Max(0.0,OverLip(StoreyIndex,Edges[OutEdges[First]].Low)-Used);
     Sum:=0.0;
     //KnownSum:=0.0;
     for Index:=First to GroupEnd do begin
      if Edges[OutEdges[Index]].StoreyA=StoreyIndex then begin
       Transfer:=fTransferAB[OutEdges[Index]];
      end else begin
       Transfer:=fTransferBA[OutEdges[Index]];
      end;
      {if Clamped[OutEdges[Index]] then begin
       KnownSum:=KnownSum+Transfer;
      end else begin
       Sum:=Sum+Transfer;
      end;}
      Sum:=Sum+Transfer;
     end;
     if Sum>Available then begin
      Factor:=Available/Sum;
     end else begin
      Factor:=1.0;
     end;
     for Index:=First to GroupEnd do begin
      {The known flows first, the others share what is left (see TpvScene3DPlanetWaterStoreys.Step)
      if KnownSum>Available then begin
       if Clamped[OutEdges[Index]] then begin
        Factor:=Available/KnownSum;
       end else begin
        Factor:=0.0;
       end;
      end else if (Sum>(Available-KnownSum)) and not Clamped[OutEdges[Index]] then begin
       Factor:=(Available-KnownSum)/Sum;
      end else begin
       Factor:=1.0;
      end;}
      if Factor<>1.0 then begin
       if Edges[OutEdges[Index]].StoreyA=StoreyIndex then begin
        fTransferAB[OutEdges[Index]]:=fTransferAB[OutEdges[Index]]*Factor;
       end else begin
        fTransferBA[OutEdges[Index]]:=fTransferBA[OutEdges[Index]]*Factor;
       end;
      end;
      if Edges[OutEdges[Index]].StoreyA=StoreyIndex then begin
       Used:=Used+fTransferAB[OutEdges[Index]];
      end else begin
       Used:=Used+fTransferBA[OutEdges[Index]];
      end;
     end;
     First:=GroupEnd+1;
    end;
   end;

   // Limit the net receipt at the solved heads before checking the active set.
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    Tentative[StoreyIndex]:=fAmounts[StoreyIndex];
   end;
   for EdgeIndex:=0 to fWater.CountEdges-1 do begin
    Edge:=@Edges[EdgeIndex];
    Transfer:=fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex];
    Tentative[Edge^.StoreyA]:=Tentative[Edge^.StoreyA]-Transfer;
    Tentative[Edge^.StoreyB]:=Tentative[Edge^.StoreyB]+Transfer;
   end;
   repeat
    Changed:=false;
    for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
     Available:=fWater.StoreyCapacity(StoreyIndex);
     if Tentative[StoreyIndex]>Available then begin
      Sum:=0.0;
      for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
       EdgeIndex:=Adjacency[AdjacencyIndex];
       if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
        Sum:=Sum+fTransferBA[EdgeIndex];
       end else begin
        Sum:=Sum+fTransferAB[EdgeIndex];
       end;
      end;
      if Sum>0.0 then begin
       Factor:=Max(0.0,1.0-((Tentative[StoreyIndex]-Available)/Sum));
       for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
        EdgeIndex:=Adjacency[AdjacencyIndex];
        Edge:=@Edges[EdgeIndex];
        if Edge^.StoreyA=StoreyIndex then begin
         Other:=Edge^.StoreyB;
         Transfer:=fTransferBA[EdgeIndex];
         fTransferBA[EdgeIndex]:=Transfer*Factor;
         Transfer:=Transfer-fTransferBA[EdgeIndex];
        end else begin
         Other:=Edge^.StoreyA;
         Transfer:=fTransferAB[EdgeIndex];
         fTransferAB[EdgeIndex]:=Transfer*Factor;
         Transfer:=Transfer-fTransferAB[EdgeIndex];
        end;
        Tentative[Other]:=Tentative[Other]+Transfer;
        if (Transfer>0.0) and (Other<StoreyIndex) then begin
         Changed:=true;
        end;
       end;
      end;
      Tentative[StoreyIndex]:=Available;
     end;
    end;
   until not Changed;

   // The active set anew, taken when it stays and its transfers stay within a nanometer of column (relative)
   Added:=false;
   for Basin:=0 to CountBasins-1 do begin
    Maximum[Basin]:=0.0;
   end;
   for EdgeIndex:=0 to fWater.CountEdges-1 do begin
    if Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free then begin
     continue;
    end;
    Transfer:=fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex];
    {A free edge whose flow the limit changes becomes known; a known one stays while its wish goes the way it was
    // limited in and is at least its known flow, else it is let go (see TpvScene3DPlanetWaterStoreys.Step)
    if Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed then begin
     Bound:=false;
    end else if Clamped[EdgeIndex] then begin
     Bound:=((Desired[EdgeIndex]*ClampDirections[EdgeIndex])>0.0) and
            ((abs(Desired[EdgeIndex])+(1e-9*Max(1.0,abs(Desired[EdgeIndex]))))>=abs(Transfer));
    end else begin
     Bound:=abs(Transfer-Desired[EdgeIndex])>(1e-9*Max(1.0,abs(Desired[EdgeIndex])));
    end;
    if Bound and not Clamped[EdgeIndex] then begin
     if Desired[EdgeIndex]>0.0 then begin
      ClampDirections[EdgeIndex]:=1.0;
     end else begin
      ClampDirections[EdgeIndex]:=-1.0;
     end;
    end;
    if Bound<>Clamped[EdgeIndex] then begin
     Added:=true;
    end else if Bound and (abs(Transfer-ClampValues[EdgeIndex])>(1e-3+(1e-9*abs(Transfer)))) then begin
     Added:=true;
    end;}
    Bound:=abs(Transfer-Desired[EdgeIndex])>(1e-9*Max(1.0,abs(Desired[EdgeIndex])));
    if Clamped[EdgeIndex] then begin
     Difference:=Transfer-ClampValues[EdgeIndex];
    end else begin
     Difference:=(Transfer-Desired[EdgeIndex])-ClampValues[EdgeIndex];
    end;
    Violation:=abs(Difference);
{$ifdef PlanetWaterStoreysSolveTrace}
    if (Passes>8) and (Violation>(1e-3+(1e-9*abs(Transfer)))) then begin
     WriteLn('reference pass ',Passes,' edge ',EdgeIndex,' kind ',Ord(Kinds[EdgeIndex]),' desired ',Desired[EdgeIndex]:1:3,' limited ',
             Transfer:1:3,' clamped ',Clamped[EdgeIndex],' value ',ClampValues[EdgeIndex]:1:3,' bound ',Bound);
    end;
{$endif}
    {Clamped[EdgeIndex]:=Bound;
    if Bound then begin
     ClampValues[EdgeIndex]:=Transfer;
    end else begin
     ClampValues[EdgeIndex]:=0.0;
    end;}
    if Relaxed[EdgeIndex] then begin
     if Violation>(1e-3+(1e-9*abs(Transfer))) then begin
      if length(CorrectionStep)=0 then begin
       SetLength(CorrectionStep,fWater.CountEdges);
      end;
      Transfer:=0.75*Difference;
      if (Passes<=256) and ((Difference<0.0)=(CorrectionStep[EdgeIndex]<0.0)) and
         (abs(CorrectionStep[EdgeIndex])<=(16.0*Violation)) then begin
       Transfer:=Transfer+((15.0/16.0)*CorrectionStep[EdgeIndex]);
      end;
      ClampValues[EdgeIndex]:=ClampValues[EdgeIndex]+Transfer;
      CorrectionStep[EdgeIndex]:=Transfer;
      Added:=true;
     end else if length(CorrectionStep)>0 then begin
      CorrectionStep[EdgeIndex]:=0.0;
     end;
    end else if ((Bound<>Clamped[EdgeIndex]) and (Violation>0.0)) or (Bound and (Violation>(1e-3+(1e-9*abs(Transfer))))) then begin
     if Passes>=MaximumPasses then begin
      Relaxed[EdgeIndex]:=true;
      Clamped[EdgeIndex]:=false;
      ClampValues[EdgeIndex]:=0.0;
      Added:=true;
     end else begin
      if CountBasins=0 then begin
       CountBasins:=fWater.Basins(BasinOfStorey);
       SetLength(Maximum,CountBasins);
       SetLength(Candidate,CountBasins);
      end;
      Basin:=BasinOfStorey[Edges[EdgeIndex].StoreyA];
      if Violation>Maximum[Basin] then begin
       Maximum[Basin]:=Violation;
       Candidate[Basin]:=EdgeIndex;
      end;
     end;
    end;
   end;
   for Basin:=0 to CountBasins-1 do begin
    if Maximum[Basin]>0.0 then begin
     Strongest:=Candidate[Basin];
     Added:=true;
     if Clamped[Strongest] then begin
      Relaxed[Strongest]:=true;
      Clamped[Strongest]:=false;
      ClampValues[Strongest]:=0.0;
     end else begin
      Clamped[Strongest]:=true;
      ClampValues[Strongest]:=fTransferAB[Strongest]-fTransferBA[Strongest];
     end;
    end;
   end;
   if not Added then begin
    for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
     if Pressurized[StoreyIndex] then begin
      Difference:=BookingError(StoreyIndex);
      if (abs(Difference)>ConvergedError) and RefineBooking(StoreyIndex,Difference) then begin
       Added:=true;
      end;
     end;
    end;
   end;
  until not Added;

  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if Pressurized[StoreyIndex] and (abs(BookingError(StoreyIndex))>ConvergedError) then begin
    raise EpvScene3DPlanetWaterStoreys.Create('Reference booked head differs from its solved head');
   end;
  end;

  {for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   Tentative[StoreyIndex]:=fAmounts[StoreyIndex];
  end;
  for EdgeIndex:=0 to fWater.CountEdges-1 do begin
   Edge:=@Edges[EdgeIndex];
   Tentative[Edge^.StoreyA]:=Tentative[Edge^.StoreyA]-(fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex]);
   Tentative[Edge^.StoreyB]:=Tentative[Edge^.StoreyB]+(fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex]);
  end;}
  Crossed:=false;
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if (not Pressurized[StoreyIndex]) and (Storeys[StoreyIndex].Ceiling<>TpvScene3DPlanetWaterStoreys.HeightOpen) and
      (((Tentative[StoreyIndex]*TpvScene3DPlanetWaterStoreys.AreaOne)/fWater.Texels[Storeys[StoreyIndex].Texel].Area)>
       (Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom)) then begin
    Pressurized[StoreyIndex]:=true;
    Crossed:=true;
   end;
  end;
 until not Crossed;

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  fAmounts[StoreyIndex]:=Max(0.0,Tentative[StoreyIndex]);
  fRise[StoreyIndex]:=0.0;
 end;
 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  case Kinds[EdgeIndex] of
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Free:begin
    fFlowAB[EdgeIndex]:=fTransferAB[EdgeIndex];
    fFlowBA[EdgeIndex]:=fTransferBA[EdgeIndex];
   end;
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure:begin
    Transfer:=fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex];
    fFlowAB[EdgeIndex]:=Max(0.0,Transfer);
    fFlowBA[EdgeIndex]:=Max(0.0,-Transfer);
   end;
   else begin
    fFlowAB[EdgeIndex]:=0.0;
    fFlowBA[EdgeIndex]:=0.0;
   end;
  end;
 end;

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if Storeys[StoreyIndex].Ceiling=TpvScene3DPlanetWaterStoreys.HeightOpen then begin
   fPressurized[StoreyIndex]:=false;
   continue;
  end;
  ColumnValue:=Column(StoreyIndex);
  Clearance:=Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom;
  if ColumnValue>=Clearance then begin
   if not fPressurized[StoreyIndex] then begin
    fWarmValid[StoreyIndex]:=false;
   end;
   fPressurized[StoreyIndex]:=true;
  end else if not fOldPressurized[StoreyIndex] then begin
   fPressurized[StoreyIndex]:=false;
  end else if (ColumnValue<=0.0) or (((Clearance-ColumnValue)*2.0)>Clearance) or
              (((Clearance-ColumnValue)*Parameters.KappaInverse)>Parameters.VacuumHead) then begin
   fPressurized[StoreyIndex]:=false;
  end else begin
   Vented:=false;
   for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
    EdgeIndex:=Adjacency[AdjacencyIndex];
    if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
     Other:=Edges[EdgeIndex].StoreyB;
    end else begin
     Other:=Edges[EdgeIndex].StoreyA;
    end;
    if (not Pressurized[Other]) and (Head(Other,false)<Edges[EdgeIndex].High) then begin
     Vented:=true;
     break;
    end;
   end;
   fPressurized[StoreyIndex]:=not Vented;
  end;
  if fPressurized[StoreyIndex] and Pressurized[StoreyIndex] then begin
   fWarm[StoreyIndex]:=Current[StoreyIndex];
   fWarmValid[StoreyIndex]:=true;
  end else begin
   fWarmValid[StoreyIndex]:=false;
  end;
 end;
end;

// One step of the model in double precision with the storage of the slot of the integer solve, the outflows of the
// solve that the limit took away afterwards and the pressure edges of the free ones (replaced by Step above)
{procedure TpvScene3DPlanetWaterStoreysReference.Step;
const MaximumRounds=8;
      MaximumBranchRounds=8;
      ConvergedError=1e-3;
      MaximumIterations=1000000;
type TKinds=array of TpvScene3DPlanetWaterStoreys.TEdgeKind;
     TIndices=array of TpvInt32;
var Parameters:TpvScene3DPlanetWaterStoreys.TParameters;
    Storeys:TpvScene3DPlanetWaterStoreys.TStoreys;
    Edges:TpvScene3DPlanetWaterStoreys.TEdges;
    Adjacency:TpvScene3DPlanetWaterStoreys.TInt32Array;
    Kinds:TKinds;
    FixedHeads,Diagonal,Constant,Current,Next,Tentative:TDoubles;
    PressurizedA,Pressurized:TBooleans;
    OutEdges:TIndices;
    StoreyIndex,EdgeIndex,AdjacencyIndex,Iteration,Other,PressurizedStorey,FreeStorey,Round,BranchRound,Index,Count,
    First,GroupEnd,Inserted:TpvInt32;
    Edge:TpvScene3DPlanetWaterStoreys.PEdge;
    Strength,Attenuation,Conductance,HeadOther,Numerator,Transfer,Sum,Available,Used,MaximumError,Storage,ColumnValue,
    Clearance,Fixed:TpvDouble;
    Changed,Crossed,Vented:Boolean;
    Kind:TpvScene3DPlanetWaterStoreys.TEdgeKind;

 function FreeFlow(const aHeadFrom,aHeadTo,aLow,aOldFlow:TpvDouble):TpvDouble;
 begin
  if aHeadFrom<=aLow then begin
   result:=0.0;
  end else begin
   result:=Max(0.0,((Max(0.0,aHeadFrom-Max(aHeadTo,aLow))*Conductance)*Strength)+(aOldFlow*Attenuation));
  end;
 end;

 function BranchOf(const aEdge:TpvScene3DPlanetWaterStoreys.PEdge;const aHead,aHeadOther:TpvDouble;out aFixed:TpvDouble):TpvScene3DPlanetWaterStoreys.TEdgeKind;
 begin
  if aHeadOther>=aEdge^.High then begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed;
   aFixed:=aHeadOther;
  end else if aHead>=aEdge^.Low then begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed;
   aFixed:=Max(aHeadOther,TpvDouble(aEdge^.Low));
  end else if aHeadOther>aEdge^.Low then begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow;
   aFixed:=aHeadOther;
  end else begin
   result:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed;
   aFixed:=0.0;
  end;
 end;

 function FlowOut(const aEdgeIndex,aStorey:TpvInt32):TpvDouble;
 begin
  if Edges[aEdgeIndex].StoreyA=aStorey then begin
   result:=fFlowAB[aEdgeIndex]-fFlowBA[aEdgeIndex];
  end else begin
   result:=fFlowBA[aEdgeIndex]-fFlowAB[aEdgeIndex];
  end;
 end;

begin
 Parameters:=fWater.Parameters;
 Storeys:=fWater.Storeys;
 Edges:=fWater.Edges;
 Adjacency:=fWater.Adjacency;
 Strength:=Parameters.Strength/TpvScene3DPlanetWaterStoreys.FixedOne;
 Attenuation:=Parameters.Attenuation/TpvScene3DPlanetWaterStoreys.FixedOne;
 Kinds:=nil;
 SetLength(Kinds,fWater.CountEdges);
 FixedHeads:=nil;
 SetLength(FixedHeads,fWater.CountEdges);
 PressurizedA:=nil;
 SetLength(PressurizedA,fWater.CountEdges);
 Diagonal:=nil;
 SetLength(Diagonal,fWater.CountStoreys);
 Constant:=nil;
 SetLength(Constant,fWater.CountStoreys);
 Current:=nil;
 SetLength(Current,fWater.CountStoreys);
 Next:=nil;
 SetLength(Next,fWater.CountStoreys);
 Tentative:=nil;
 SetLength(Tentative,fWater.CountStoreys);
 Pressurized:=nil;
 SetLength(Pressurized,fWater.CountStoreys);
 OutEdges:=nil;

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if (not fPressurized[StoreyIndex]) and (Storeys[StoreyIndex].Ceiling<>TpvScene3DPlanetWaterStoreys.HeightOpen) and
     (Column(StoreyIndex)>=(Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom)) then begin
   fPressurized[StoreyIndex]:=true;
   fWarmValid[StoreyIndex]:=false;
  end;
  fOldPressurized[StoreyIndex]:=fPressurized[StoreyIndex];
  Pressurized[StoreyIndex]:=fPressurized[StoreyIndex];
 end;

 for Round:=1 to MaximumRounds do begin

  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   fHeads[StoreyIndex]:=Head(StoreyIndex,Pressurized[StoreyIndex]);
   if Pressurized[StoreyIndex] then begin
    if fWarmValid[StoreyIndex] and fOldPressurized[StoreyIndex] then begin
     Current[StoreyIndex]:=fWarm[StoreyIndex];
    end else begin
     Current[StoreyIndex]:=fHeads[StoreyIndex];
    end;
   end;
  end;

  for EdgeIndex:=0 to fWater.CountEdges-1 do begin
   Edge:=@Edges[EdgeIndex];
   Conductance:=Edge^.Conductance/TpvScene3DPlanetWaterStoreys.FixedOne;
   fTransferAB[EdgeIndex]:=0.0;
   fTransferBA[EdgeIndex]:=0.0;
   if (not Pressurized[Edge^.StoreyA]) and (not Pressurized[Edge^.StoreyB]) then begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free;
    fTransferAB[EdgeIndex]:=FreeFlow(fHeads[Edge^.StoreyA],fHeads[Edge^.StoreyB],Edge^.Low,fFlowAB[EdgeIndex]);
    fTransferBA[EdgeIndex]:=FreeFlow(fHeads[Edge^.StoreyB],fHeads[Edge^.StoreyA],Edge^.Low,fFlowBA[EdgeIndex]);
   end else if Pressurized[Edge^.StoreyA] and Pressurized[Edge^.StoreyB] then begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure;
   end else begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed;
   end;
  end;

  for BranchRound:=1 to MaximumBranchRounds do begin
   Changed:=false;
   for EdgeIndex:=0 to fWater.CountEdges-1 do begin
    Edge:=@Edges[EdgeIndex];
    if (Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free) or (Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure) then begin
     continue;
    end;
    if Pressurized[Edge^.StoreyA] then begin
     PressurizedStorey:=Edge^.StoreyA;
     FreeStorey:=Edge^.StoreyB;
     PressurizedA[EdgeIndex]:=true;
    end else begin
     PressurizedStorey:=Edge^.StoreyB;
     FreeStorey:=Edge^.StoreyA;
     PressurizedA[EdgeIndex]:=false;
    end;
    Kind:=BranchOf(Edge,Current[PressurizedStorey],fHeads[FreeStorey],Fixed);
    if Kind<>Kinds[EdgeIndex] then begin
     Changed:=true;
    end;
    Kinds[EdgeIndex]:=Kind;
    FixedHeads[EdgeIndex]:=Fixed;
   end;
   if (BranchRound>1) and not Changed then begin
    break;
   end;
   for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
    if Pressurized[StoreyIndex] then begin
     Storage:=fWater.Texels[Storeys[StoreyIndex].Texel].Area/Parameters.KappaInverse;
     Diagonal[StoreyIndex]:=Storage;
     Constant[StoreyIndex]:=Storage*fHeads[StoreyIndex];
    end;
   end;
   for EdgeIndex:=0 to fWater.CountEdges-1 do begin
    Edge:=@Edges[EdgeIndex];
    case Kinds[EdgeIndex] of
     TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure:begin
      Diagonal[Edge^.StoreyA]:=Diagonal[Edge^.StoreyA]+Edge^.Conductance;
      Diagonal[Edge^.StoreyB]:=Diagonal[Edge^.StoreyB]+Edge^.Conductance;
      Constant[Edge^.StoreyA]:=Constant[Edge^.StoreyA]-(Parameters.Attenuation*(fFlowAB[EdgeIndex]-fFlowBA[EdgeIndex]));
      Constant[Edge^.StoreyB]:=Constant[Edge^.StoreyB]+(Parameters.Attenuation*(fFlowAB[EdgeIndex]-fFlowBA[EdgeIndex]));
     end;
     TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed:begin
      if PressurizedA[EdgeIndex] then begin
       PressurizedStorey:=Edge^.StoreyA;
      end else begin
       PressurizedStorey:=Edge^.StoreyB;
      end;
      Diagonal[PressurizedStorey]:=Diagonal[PressurizedStorey]+Edge^.Conductance;
      Constant[PressurizedStorey]:=Constant[PressurizedStorey]+(Edge^.Conductance*FixedHeads[EdgeIndex]);
     end;
     TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
      if PressurizedA[EdgeIndex] then begin
       PressurizedStorey:=Edge^.StoreyA;
      end else begin
       PressurizedStorey:=Edge^.StoreyB;
      end;
      Constant[PressurizedStorey]:=Constant[PressurizedStorey]+(Edge^.Conductance*(FixedHeads[EdgeIndex]-Edge^.Low));
     end;
     else begin
     end;
    end;
   end;
   for Iteration:=1 to MaximumIterations do begin
    MaximumError:=0.0;
    for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
     if not Pressurized[StoreyIndex] then begin
      continue;
     end;
     Numerator:=Constant[StoreyIndex];
     for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
      EdgeIndex:=Adjacency[AdjacencyIndex];
      if Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure then begin
       if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
        Other:=Edges[EdgeIndex].StoreyB;
       end else begin
        Other:=Edges[EdgeIndex].StoreyA;
       end;
       Numerator:=Numerator+(Edges[EdgeIndex].Conductance*Current[Other]);
      end;
     end;
     MaximumError:=Max(MaximumError,abs(Numerator-(Diagonal[StoreyIndex]*Current[StoreyIndex]))/
                                    (fWater.Texels[Storeys[StoreyIndex].Texel].Area/Parameters.KappaInverse));
     Next[StoreyIndex]:=Numerator/Diagonal[StoreyIndex];
    end;
    if MaximumError<=ConvergedError then begin
     break;
    end;
    for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
     if Pressurized[StoreyIndex] then begin
      Current[StoreyIndex]:=Next[StoreyIndex];
     end;
    end;
   end;
  end;

  for EdgeIndex:=0 to fWater.CountEdges-1 do begin
   Edge:=@Edges[EdgeIndex];
   Conductance:=Edge^.Conductance/TpvScene3DPlanetWaterStoreys.FixedOne;
   case Kinds[EdgeIndex] of
    TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure:begin
     Transfer:=(Conductance*(Current[Edge^.StoreyA]-Current[Edge^.StoreyB]))+(Attenuation*(fFlowAB[EdgeIndex]-fFlowBA[EdgeIndex]));
    end;
    TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed:begin
     if PressurizedA[EdgeIndex] then begin
      Transfer:=Conductance*(Current[Edge^.StoreyA]-FixedHeads[EdgeIndex]);
     end else begin
      Transfer:=-(Conductance*(Current[Edge^.StoreyB]-FixedHeads[EdgeIndex]));
     end;
    end;
    TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
     if PressurizedA[EdgeIndex] then begin
      Transfer:=-(Conductance*(FixedHeads[EdgeIndex]-Edge^.Low));
     end else begin
      Transfer:=Conductance*(FixedHeads[EdgeIndex]-Edge^.Low);
     end;
    end;
    else begin
     continue;
    end;
   end;
   if Transfer>0.0 then begin
    fTransferAB[EdgeIndex]:=Transfer;
   end else begin
    fTransferBA[EdgeIndex]:=-Transfer;
   end;
  end;

  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   Count:=0;
   if length(OutEdges)<Storeys[StoreyIndex].CountEdges then begin
    SetLength(OutEdges,Storeys[StoreyIndex].CountEdges+16);
   end;
   for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
    EdgeIndex:=Adjacency[AdjacencyIndex];
    if ((Edges[EdgeIndex].StoreyA=StoreyIndex) and (fTransferAB[EdgeIndex]>0.0)) or
       ((Edges[EdgeIndex].StoreyB=StoreyIndex) and (fTransferBA[EdgeIndex]>0.0)) then begin
     Inserted:=Count;
     while (Inserted>0) and (Edges[OutEdges[Inserted-1]].Low<Edges[EdgeIndex].Low) do begin
      OutEdges[Inserted]:=OutEdges[Inserted-1];
      dec(Inserted);
     end;
     OutEdges[Inserted]:=EdgeIndex;
     inc(Count);
    end;
   end;
   Used:=0.0;
   First:=0;
   while First<Count do begin
    GroupEnd:=First;
    while ((GroupEnd+1)<Count) and (Edges[OutEdges[GroupEnd+1]].Low=Edges[OutEdges[First]].Low) do begin
     inc(GroupEnd);
    end;
    Available:=Max(0.0,OverLip(StoreyIndex,Edges[OutEdges[First]].Low)-Used);
    Sum:=0.0;
    for Index:=First to GroupEnd do begin
     if Edges[OutEdges[Index]].StoreyA=StoreyIndex then begin
      Sum:=Sum+fTransferAB[OutEdges[Index]];
     end else begin
      Sum:=Sum+fTransferBA[OutEdges[Index]];
     end;
    end;
    for Index:=First to GroupEnd do begin
     if Sum>Available then begin
      if Edges[OutEdges[Index]].StoreyA=StoreyIndex then begin
       fTransferAB[OutEdges[Index]]:=(fTransferAB[OutEdges[Index]]*Available)/Sum;
      end else begin
       fTransferBA[OutEdges[Index]]:=(fTransferBA[OutEdges[Index]]*Available)/Sum;
      end;
     end;
     if Edges[OutEdges[Index]].StoreyA=StoreyIndex then begin
      Used:=Used+fTransferAB[OutEdges[Index]];
     end else begin
      Used:=Used+fTransferBA[OutEdges[Index]];
     end;
    end;
    First:=GroupEnd+1;
   end;
  end;

  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   Tentative[StoreyIndex]:=fAmounts[StoreyIndex];
  end;
  for EdgeIndex:=0 to fWater.CountEdges-1 do begin
   Edge:=@Edges[EdgeIndex];
   Tentative[Edge^.StoreyA]:=Tentative[Edge^.StoreyA]-(fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex]);
   Tentative[Edge^.StoreyB]:=Tentative[Edge^.StoreyB]+(fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex]);
  end;
  Crossed:=false;
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if (not Pressurized[StoreyIndex]) and (Storeys[StoreyIndex].Ceiling<>TpvScene3DPlanetWaterStoreys.HeightOpen) and
      (((Tentative[StoreyIndex]*TpvScene3DPlanetWaterStoreys.AreaOne)/fWater.Texels[Storeys[StoreyIndex].Texel].Area)>
       (Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom)) then begin
    Pressurized[StoreyIndex]:=true;
    Crossed:=true;
   end;
  end;
  if not Crossed then begin
   break;
  end;
 end;

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  fAmounts[StoreyIndex]:=Max(0.0,Tentative[StoreyIndex]);
 end;
 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  case Kinds[EdgeIndex] of
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed,TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed,TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
    fFlowAB[EdgeIndex]:=0.0;
    fFlowBA[EdgeIndex]:=0.0;
   end;
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Free:begin
    fFlowAB[EdgeIndex]:=fTransferAB[EdgeIndex];
    fFlowBA[EdgeIndex]:=fTransferBA[EdgeIndex];
   end;
   else begin
    Transfer:=fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex];
    fFlowAB[EdgeIndex]:=Max(0.0,Transfer);
    fFlowBA[EdgeIndex]:=Max(0.0,-Transfer);
   end;
  end;
 end;

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if Storeys[StoreyIndex].Ceiling=TpvScene3DPlanetWaterStoreys.HeightOpen then begin
   fPressurized[StoreyIndex]:=false;
   continue;
  end;
  ColumnValue:=Column(StoreyIndex);
  Clearance:=Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom;
  if ColumnValue>=Clearance then begin
   if not fPressurized[StoreyIndex] then begin
    fWarmValid[StoreyIndex]:=false;
   end;
   fPressurized[StoreyIndex]:=true;
  end else if not fOldPressurized[StoreyIndex] then begin
   fPressurized[StoreyIndex]:=false;
  end else if (ColumnValue<=0.0) or (((Clearance-ColumnValue)*2.0)>Clearance) or
              (((Clearance-ColumnValue)*Parameters.KappaInverse)>Parameters.VacuumHead) then begin
   fPressurized[StoreyIndex]:=false;
  end else begin
   Vented:=false;
   for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
    EdgeIndex:=Adjacency[AdjacencyIndex];
    if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
     Other:=Edges[EdgeIndex].StoreyB;
    end else begin
     Other:=Edges[EdgeIndex].StoreyA;
    end;
    if (not Pressurized[Other]) and (Head(Other,false)<Edges[EdgeIndex].High) then begin
     Vented:=true;
     break;
    end;
   end;
   fPressurized[StoreyIndex]:=not Vented;
  end;
  if fPressurized[StoreyIndex] and Pressurized[StoreyIndex] then begin
   fWarm[StoreyIndex]:=Current[StoreyIndex];
   fWarmValid[StoreyIndex]:=true;
  end else begin
   fWarmValid[StoreyIndex]:=false;
  end;
 end;
end;}

// One step of the model of before (a fixed number of iterations, pressure edges without momentum)
{procedure TpvScene3DPlanetWaterStoreysReference.Step;
type TKinds=array of TpvScene3DPlanetWaterStoreys.TEdgeKind;
var Parameters:TpvScene3DPlanetWaterStoreys.TParameters;
    Storeys:TpvScene3DPlanetWaterStoreys.TStoreys;
    Edges:TpvScene3DPlanetWaterStoreys.TEdges;
    Adjacency:TpvScene3DPlanetWaterStoreys.TInt32Array;
    Kinds:TKinds;
    FixedHeads:TDoubles;
    PressurizedA:TBooleans;
    Diagonal,Constant,Current,Next:TDoubles;
    StoreyIndex,EdgeIndex,AdjacencyIndex,Iteration,Other,PressurizedStorey,FreeStorey:TpvInt32;
    Edge:TpvScene3DPlanetWaterStoreys.PEdge;
    Strength,Attenuation,Conductance,HeadA,HeadB,HeadValue,HeadOther,Numerator,Difference,Sum,ColumnValue,Clearance:TpvDouble;
    Vented:Boolean;

 function FreeFlow(const aHeadFrom,aHeadTo,aLow,aOldFlow:TpvDouble):TpvDouble;
 begin
  if aHeadFrom<=aLow then begin
   result:=0.0;
  end else begin
   result:=Max(0.0,((Max(0.0,aHeadFrom-Max(aHeadTo,aLow))*Conductance)*Strength)+(aOldFlow*Attenuation));
  end;
 end;

begin
 Parameters:=fWater.Parameters;
 Storeys:=fWater.Storeys;
 Edges:=fWater.Edges;
 Adjacency:=fWater.Adjacency;
 Strength:=Parameters.Strength/TpvScene3DPlanetWaterStoreys.FixedOne;
 Attenuation:=Parameters.Attenuation/TpvScene3DPlanetWaterStoreys.FixedOne;
 Kinds:=nil;
 SetLength(Kinds,fWater.CountEdges);
 FixedHeads:=nil;
 SetLength(FixedHeads,fWater.CountEdges);
 PressurizedA:=nil;
 SetLength(PressurizedA,fWater.CountEdges);
 Diagonal:=nil;
 SetLength(Diagonal,fWater.CountStoreys);
 Constant:=nil;
 SetLength(Constant,fWater.CountStoreys);
 Current:=nil;
 SetLength(Current,fWater.CountStoreys);
 Next:=nil;
 SetLength(Next,fWater.CountStoreys);

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if (not fPressurized[StoreyIndex]) and (Storeys[StoreyIndex].Ceiling<>TpvScene3DPlanetWaterStoreys.HeightOpen) and
     (Column(StoreyIndex)>=(Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom)) then begin
   fPressurized[StoreyIndex]:=true;
   fWarmValid[StoreyIndex]:=false;
  end;
  fOldPressurized[StoreyIndex]:=fPressurized[StoreyIndex];
  fHeads[StoreyIndex]:=Head(StoreyIndex,fOldPressurized[StoreyIndex]);
  fOutflows[StoreyIndex]:=0.0;
  if fOldPressurized[StoreyIndex] then begin
   Diagonal[StoreyIndex]:=fWater.Texels[Storeys[StoreyIndex].Texel].Area/Parameters.KappaInverse;
   Constant[StoreyIndex]:=Diagonal[StoreyIndex]*fHeads[StoreyIndex];
   if fWarmValid[StoreyIndex] then begin
    Current[StoreyIndex]:=fWarm[StoreyIndex];
   end else begin
    Current[StoreyIndex]:=fHeads[StoreyIndex];
   end;
  end;
 end;

 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  Edge:=@Edges[EdgeIndex];
  Conductance:=Edge^.Conductance/TpvScene3DPlanetWaterStoreys.FixedOne;
  fTransferAB[EdgeIndex]:=0.0;
  fTransferBA[EdgeIndex]:=0.0;
  if (not fOldPressurized[Edge^.StoreyA]) and (not fOldPressurized[Edge^.StoreyB]) then begin
   Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free;
   fFlowAB[EdgeIndex]:=Min(FreeFlow(fHeads[Edge^.StoreyA],fHeads[Edge^.StoreyB],Edge^.Low,fFlowAB[EdgeIndex]),OverLip(Edge^.StoreyA,Edge^.Low));
   fFlowBA[EdgeIndex]:=Min(FreeFlow(fHeads[Edge^.StoreyB],fHeads[Edge^.StoreyA],Edge^.Low,fFlowBA[EdgeIndex]),OverLip(Edge^.StoreyB,Edge^.Low));
   fTransferAB[EdgeIndex]:=fFlowAB[EdgeIndex];
   fTransferBA[EdgeIndex]:=fFlowBA[EdgeIndex];
  end else begin
   fFlowAB[EdgeIndex]:=0.0;
   fFlowBA[EdgeIndex]:=0.0;
   if fOldPressurized[Edge^.StoreyA] and fOldPressurized[Edge^.StoreyB] then begin
    Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure;
    Diagonal[Edge^.StoreyA]:=Diagonal[Edge^.StoreyA]+Edge^.Conductance;
    Diagonal[Edge^.StoreyB]:=Diagonal[Edge^.StoreyB]+Edge^.Conductance;
   end else begin
    if fOldPressurized[Edge^.StoreyA] then begin
     PressurizedStorey:=Edge^.StoreyA;
     FreeStorey:=Edge^.StoreyB;
     PressurizedA[EdgeIndex]:=true;
    end else begin
     PressurizedStorey:=Edge^.StoreyB;
     FreeStorey:=Edge^.StoreyA;
     PressurizedA[EdgeIndex]:=false;
    end;
    HeadValue:=Current[PressurizedStorey];
    HeadOther:=fHeads[FreeStorey];
    if (HeadOther>=Edge^.Low) and (HeadValue>=Edge^.Low) then begin
     Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed;
     FixedHeads[EdgeIndex]:=HeadOther;
    end else if HeadOther>Edge^.Low then begin
     Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow;
     FixedHeads[EdgeIndex]:=HeadOther;
    end else if HeadValue>Edge^.Low then begin
     Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed;
     FixedHeads[EdgeIndex]:=Edge^.Low;
    end else begin
     Kinds[EdgeIndex]:=TpvScene3DPlanetWaterStoreys.TEdgeKind.Closed;
    end;
    case Kinds[EdgeIndex] of
     TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed:begin
      Diagonal[PressurizedStorey]:=Diagonal[PressurizedStorey]+Edge^.Conductance;
      Constant[PressurizedStorey]:=Constant[PressurizedStorey]+(Edge^.Conductance*FixedHeads[EdgeIndex]);
     end;
     TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
      Constant[PressurizedStorey]:=Constant[PressurizedStorey]+(Edge^.Conductance*(HeadOther-Edge^.Low));
     end;
     else begin
     end;
    end;
   end;
  end;
 end;

 for Iteration:=1 to Parameters.Iterations do begin
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if not fOldPressurized[StoreyIndex] then begin
    continue;
   end;
   Numerator:=Constant[StoreyIndex];
   for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
    EdgeIndex:=Adjacency[AdjacencyIndex];
    if Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure then begin
     if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
      Other:=Edges[EdgeIndex].StoreyB;
     end else begin
      Other:=Edges[EdgeIndex].StoreyA;
     end;
     Numerator:=Numerator+(Edges[EdgeIndex].Conductance*Current[Other]);
    end;
   end;
   Next[StoreyIndex]:=(Current[StoreyIndex]+(Numerator/Diagonal[StoreyIndex]))*0.5;
  end;
  for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
   if fOldPressurized[StoreyIndex] then begin
    Current[StoreyIndex]:=Next[StoreyIndex];
   end;
  end;
 end;

 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  Edge:=@Edges[EdgeIndex];
  Conductance:=Edge^.Conductance/TpvScene3DPlanetWaterStoreys.FixedOne;
  case Kinds[EdgeIndex] of
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Pressure:begin
    Difference:=Current[Edge^.StoreyA]-Current[Edge^.StoreyB];
    if Difference>0.0 then begin
     fTransferAB[EdgeIndex]:=Min(Difference*Conductance,OverLip(Edge^.StoreyA,Edge^.Low));
    end else if Difference<0.0 then begin
     fTransferBA[EdgeIndex]:=Min((-Difference)*Conductance,OverLip(Edge^.StoreyB,Edge^.Low));
    end;
   end;
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Fixed:begin
    if PressurizedA[EdgeIndex] then begin
     HeadA:=Current[Edge^.StoreyA];
     HeadB:=FixedHeads[EdgeIndex];
    end else begin
     HeadA:=FixedHeads[EdgeIndex];
     HeadB:=Current[Edge^.StoreyB];
    end;
    Difference:=HeadA-HeadB;
    if (Difference>0.0) and (PressurizedA[EdgeIndex] or (FixedHeads[EdgeIndex]>Edge^.Low)) then begin
     fTransferAB[EdgeIndex]:=Min(Difference*Conductance,OverLip(Edge^.StoreyA,Edge^.Low));
    end else if (Difference<0.0) and ((not PressurizedA[EdgeIndex]) or (FixedHeads[EdgeIndex]>Edge^.Low)) then begin
     fTransferBA[EdgeIndex]:=Min((-Difference)*Conductance,OverLip(Edge^.StoreyB,Edge^.Low));
    end;
   end;
   TpvScene3DPlanetWaterStoreys.TEdgeKind.Inflow:begin
    if PressurizedA[EdgeIndex] then begin
     fTransferBA[EdgeIndex]:=Min((FixedHeads[EdgeIndex]-Edge^.Low)*Conductance,OverLip(Edge^.StoreyB,Edge^.Low));
    end else begin
     fTransferAB[EdgeIndex]:=Min((FixedHeads[EdgeIndex]-Edge^.Low)*Conductance,OverLip(Edge^.StoreyA,Edge^.Low));
    end;
   end;
   else begin
   end;
  end;
 end;

 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  fOutflows[Edges[EdgeIndex].StoreyA]:=fOutflows[Edges[EdgeIndex].StoreyA]+fTransferAB[EdgeIndex];
  fOutflows[Edges[EdgeIndex].StoreyB]:=fOutflows[Edges[EdgeIndex].StoreyB]+fTransferBA[EdgeIndex];
 end;
 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  Edge:=@Edges[EdgeIndex];
  Sum:=fOutflows[Edge^.StoreyA];
  if Sum>fAmounts[Edge^.StoreyA] then begin
   fTransferAB[EdgeIndex]:=(fTransferAB[EdgeIndex]*fAmounts[Edge^.StoreyA])/Sum;
  end;
  Sum:=fOutflows[Edge^.StoreyB];
  if Sum>fAmounts[Edge^.StoreyB] then begin
   fTransferBA[EdgeIndex]:=(fTransferBA[EdgeIndex]*fAmounts[Edge^.StoreyB])/Sum;
  end;
  if Kinds[EdgeIndex]=TpvScene3DPlanetWaterStoreys.TEdgeKind.Free then begin
   fFlowAB[EdgeIndex]:=fTransferAB[EdgeIndex];
   fFlowBA[EdgeIndex]:=fTransferBA[EdgeIndex];
  end;
 end;
 for EdgeIndex:=0 to fWater.CountEdges-1 do begin
  Edge:=@Edges[EdgeIndex];
  fAmounts[Edge^.StoreyA]:=fAmounts[Edge^.StoreyA]-(fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex]);
  fAmounts[Edge^.StoreyB]:=fAmounts[Edge^.StoreyB]+(fTransferAB[EdgeIndex]-fTransferBA[EdgeIndex]);
 end;
 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if fAmounts[StoreyIndex]<0.0 then begin
   fAmounts[StoreyIndex]:=0.0;
  end;
 end;

 for StoreyIndex:=0 to fWater.CountStoreys-1 do begin
  if Storeys[StoreyIndex].Ceiling=TpvScene3DPlanetWaterStoreys.HeightOpen then begin
   fPressurized[StoreyIndex]:=false;
   continue;
  end;
  ColumnValue:=Column(StoreyIndex);
  Clearance:=Storeys[StoreyIndex].Ceiling-Storeys[StoreyIndex].Bottom;
  if not fOldPressurized[StoreyIndex] then begin
   if ColumnValue>=Clearance then begin
    fPressurized[StoreyIndex]:=true;
    fWarmValid[StoreyIndex]:=false;
   end;
  end else if ColumnValue<Clearance then begin
   if ((Clearance-ColumnValue)*Parameters.KappaInverse)>Parameters.VacuumHead then begin
    fPressurized[StoreyIndex]:=false;
   end else begin
    Vented:=false;
    for AdjacencyIndex:=Storeys[StoreyIndex].FirstEdge to (Storeys[StoreyIndex].FirstEdge+Storeys[StoreyIndex].CountEdges)-1 do begin
     EdgeIndex:=Adjacency[AdjacencyIndex];
     if Edges[EdgeIndex].StoreyA=StoreyIndex then begin
      Other:=Edges[EdgeIndex].StoreyB;
     end else begin
      Other:=Edges[EdgeIndex].StoreyA;
     end;
     if (not fOldPressurized[Other]) and (Head(Other,false)<Edges[EdgeIndex].High) then begin
      Vented:=true;
      break;
     end;
    end;
    if Vented then begin
     fPressurized[StoreyIndex]:=false;
    end;
   end;
  end;
  if fOldPressurized[StoreyIndex] and fPressurized[StoreyIndex] then begin
   fWarm[StoreyIndex]:=Current[StoreyIndex];
   fWarmValid[StoreyIndex]:=true;
  end else if not fPressurized[StoreyIndex] then begin
   fWarmValid[StoreyIndex]:=false;
  end;
 end;
end;}

{ TpvScene3DPlanetWaterStoreysExtraction }

constructor TpvScene3DPlanetWaterStoreysExtraction.Create(const aData:TpvScene3DPlanetVolumeData;const aWaterResolution:TpvInt32);
begin
 inherited Create;
 fData:=aData;
 fWaterResolution:=aWaterResolution;
 if (fWaterResolution<>fData.ColumnResolution) and (fWaterResolution<>(fData.ColumnResolution*2)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water map resolution neither that of the volume nor twice it');
 end;
 fOnGroundHeight:=nil;
end;

destructor TpvScene3DPlanetWaterStoreysExtraction.Destroy;
begin
 inherited Destroy;
end;

// The ground of a texel of the height map (its value from zero at the bottom radius to one at the top radius) in
// single precision step by step as the GPU composes it (storeyGroundOfHeightMap of planet_water_storeys_extract.comp),
// for OnGroundHeight
class function TpvScene3DPlanetWaterStoreysExtraction.GroundOfHeightMap(const aBottomRadius,aTopRadius,aValue:TpvFloat):TpvFloat;
var Range,Offset:TpvFloat;
begin
 Range:=aTopRadius-aBottomRadius;
 Offset:=Range*aValue;
 result:=aBottomRadius+Offset;
end;

// The ground a sample is composed with: the height its page holds, else the ground of the height map
function TpvScene3DPlanetWaterStoreysExtraction.GroundHeight(const aColumnX,aColumnY,aLevel:TpvInt32):TpvFloat;
var ColumnX,ColumnY{,Level}:TpvInt32;
//  Page:TpvScene3DPlanetVolumeData.PPage;
    Height:TpvDouble;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aColumnX,aColumnY,fData.ColumnResolution,ColumnX,ColumnY);
{Level:=Min(Max(aLevel,0),fData.CountLevels-1);
 Page:=fData.FindPage(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                      ColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                      Level shr TpvScene3DPlanetVolumeData.PageShift);
 if assigned(Page) then begin
  result:=Page^.Heights[((ColumnY and TpvScene3DPlanetVolumeData.PageMask) shl TpvScene3DPlanetVolumeData.PageShift)+
                        (ColumnX and TpvScene3DPlanetVolumeData.PageMask)];
 end else if assigned(fOnGroundHeight) then begin}
 // The ground the volume composes the sample with: its own stored height, else the basis of the column for a layer
 // without page; the exact ground of the water only where the column is not edited
 if fData.GetStoredComposeHeight(ColumnX,ColumnY,aLevel,Height) then begin
  result:=Height;
 end else if assigned(fOnGroundHeight) then begin
  result:=fOnGroundHeight(ColumnX,ColumnY);
 end else begin
  result:=fData.ColumnHeight(ColumnX,ColumnY);
 end;
end;

// The composed value of a sample, in single precision step by step as the square pass of the GPU composes it
// (specialSample of planet_volume_squares.comp, SampleSpecial of the mesher), never exactly zero, the lowest level
// earth and the highest air; and whether the sample differs from the bare height map (the rule of the mesher)
function TpvScene3DPlanetWaterStoreysExtraction.SampleValue(const aColumnX,aColumnY,aLevel:TpvInt32;out aSpecial:Boolean):TpvFloat;
var Sample:TpvScene3DPlanetVolumeData.TSample;
    Radius,Ground,Distance,Value,Plain,Difference,Scale,Range,Minimum,Field:TpvFloat;

 function SmoothMaximum(const aA,aB:TpvFloat):TpvFloat;
 var h:TpvFloat;
 begin
  h:=aA-aB;
  h:=abs(h);
  h:=TpvFloat(TpvScene3DPlanetVolumeData.Blend)-h;
  if aA>aB then begin
   result:=aA;
  end else begin
   result:=aB;
  end;
  if h>0.0 then begin
   h:=h*h;
   h:=h*TpvFloat(1.25);
   result:=result+h;
  end;
 end;

begin
 if aLevel<=0 then begin
  aSpecial:=false;
  result:=-1.0;
  exit;
 end;
 if aLevel>=(fData.CountLevels-1) then begin
  aSpecial:=false;
  result:=1.0;
  exit;
 end;
 fData.GetSample(aColumnX,aColumnY,aLevel,Sample);
 Scale:=TpvFloat(0.00025);
 Range:=TpvFloat(TpvScene3DPlanetVolumeData.GroundRange);
 Minimum:=TpvFloat(TpvScene3DPlanetVolumeData.MinimumValue);
 Radius:=aLevel;
 Radius:=Radius*TpvFloat(fData.LevelHeight);
 Radius:=TpvFloat(fData.BottomRadius)+Radius;
 Ground:=GroundHeight(aColumnX,aColumnY,aLevel);
 Distance:=Radius-Ground;
 if Distance<-Range then begin
  Distance:=-Range;
 end else if Distance>Range then begin
  Distance:=Range;
 end;
 Value:=Distance;
 if Sample.Carve<>TpvScene3DPlanetVolumeData.SampleNever then begin
  Field:=Sample.Carve;
  Field:=Field*Scale;
  Value:=SmoothMaximum(Value,Field);
 end;
 if Sample.Fill<>TpvScene3DPlanetVolumeData.SampleNever then begin
  Field:=Sample.Fill;
  Field:=Field*Scale;
  Value:=-SmoothMaximum(-Value,Field);
 end;
 Field:=Sample.Delta;
 Field:=Field*Scale;
 Value:=Value+Field;
 if (Sample.Carve=TpvScene3DPlanetVolumeData.SampleNever) and
    (Sample.Fill=TpvScene3DPlanetVolumeData.SampleNever) and
    (abs(Value)>=Minimum) and
    (abs(Distance)>=Minimum) then begin
  aSpecial:=abs(TpvInt32(Sample.Delta))>TpvScene3DPlanetVolumeMesher.EditThresholdSamples;
 end else begin
  if abs(Value)<Minimum then begin
   Value:=Minimum;
  end;
  Plain:=Distance;
  if abs(Plain)<Minimum then begin
   Plain:=Minimum;
  end;
  Difference:=Value-Plain;
  aSpecial:=abs(Difference)>TpvFloat(TpvScene3DPlanetVolumeMesher.EditThreshold);
 end;
 if abs(Value)<Minimum then begin
  Value:=Minimum;
 end;
 result:=Value;
end;

// The values of all levels of a column, and whether any of them differs from the bare height map
function TpvScene3DPlanetWaterStoreysExtraction.ColumnValues(const aColumnX,aColumnY:TpvInt32;var aValues:TValues):Boolean;
var Level:TpvInt32;
    Special:Boolean;
begin
 result:=false;
 if length(aValues)<fData.CountLevels then begin
  SetLength(aValues,fData.CountLevels);
 end;
 for Level:=0 to fData.CountLevels-1 do begin
  aValues[Level]:=SampleValue(aColumnX,aColumnY,Level,Special);
  if Special then begin
   result:=true;
  end;
 end;
end;

// The columns of the volume a water texel takes its profile from (in the order x first, y second; with the coarse
// grid two or four where the texel lies between columns), wrapped; their count
function TpvScene3DPlanetWaterStoreysExtraction.TexelColumns(const aX,aY:TpvInt32;out aColumnsX,aColumnsY:array of TpvInt32):TpvInt32;
var X0,Y0,X1,Y1:TpvInt32;
begin
 if fWaterResolution=fData.ColumnResolution then begin
  TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,aColumnsX[0],aColumnsY[0]);
  result:=1;
 end else begin
  X0:=aX div 2;
  Y0:=aY div 2;
  X1:=X0+(aX and 1);
  Y1:=Y0+(aY and 1);
  TpvScene3DPlanetVolumeData.WrapColumn(X0,Y0,fData.ColumnResolution,aColumnsX[0],aColumnsY[0]);
  result:=1;
  if X1<>X0 then begin
   TpvScene3DPlanetVolumeData.WrapColumn(X1,Y0,fData.ColumnResolution,aColumnsX[result],aColumnsY[result]);
   inc(result);
  end;
  if Y1<>Y0 then begin
   TpvScene3DPlanetVolumeData.WrapColumn(X0,Y1,fData.ColumnResolution,aColumnsX[result],aColumnsY[result]);
   inc(result);
   if X1<>X0 then begin
    TpvScene3DPlanetVolumeData.WrapColumn(X1,Y1,fData.ColumnResolution,aColumnsX[result],aColumnsY[result]);
    inc(result);
   end;
  end;
 end;
end;

// The storeys of a water texel from its profile (the mean of its columns in a fixed order, exact in single
// precision), and whether it is smooth (no sample of its columns differs from the bare height map); their count
function TpvScene3DPlanetWaterStoreysExtraction.ExtractTexel(const aX,aY:TpvInt32;out aIntervals:TpvScene3DPlanetWaterStoreys.TIntervals;out aSmooth:Boolean):TpvInt32;
var ColumnsX,ColumnsY:array[0..3] of TpvInt32;
    CountColumns,ColumnIndex,Level,CountLevels:TpvInt32;
    Special:Boolean;
    Sum,SumB:TpvFloat;
begin
 CountColumns:=TexelColumns(aX,aY,ColumnsX,ColumnsY);
 Special:=false;
 for ColumnIndex:=0 to CountColumns-1 do begin
  if ColumnValues(ColumnsX[ColumnIndex],ColumnsY[ColumnIndex],fColumnValues[ColumnIndex]) then begin
   Special:=true;
  end;
 end;
 aSmooth:=not Special;
 CountLevels:=fData.CountLevels;
 if length(fProfile)<CountLevels then begin
  SetLength(fProfile,CountLevels);
 end;
 for Level:=0 to CountLevels-1 do begin
  case CountColumns of
   1:begin
    Sum:=fColumnValues[0][Level];
   end;
   2:begin
    Sum:=fColumnValues[0][Level]+fColumnValues[1][Level];
    Sum:=Sum*TpvFloat(0.5);
   end;
   else begin
    Sum:=fColumnValues[0][Level]+fColumnValues[1][Level];
    SumB:=fColumnValues[2][Level]+fColumnValues[3][Level];
    Sum:=Sum+SumB;
    Sum:=Sum*TpvFloat(0.25);
   end;
  end;
  if abs(Sum)<TpvFloat(TpvScene3DPlanetVolumeData.MinimumValue) then begin
   Sum:=TpvFloat(TpvScene3DPlanetVolumeData.MinimumValue);
  end;
  fProfile[Level]:=Sum;
 end;
 result:=TpvScene3DPlanetWaterStoreys.IntervalsOfValues(fProfile,CountLevels,aIntervals);
end;

end.
