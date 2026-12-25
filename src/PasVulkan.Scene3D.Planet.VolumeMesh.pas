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
unit PasVulkan.Scene3D.Planet.VolumeMesh;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The meshing of the volume of a planet on the CPU: the reference of the meshing pass of the GPU, which the tests and
// the self test compare against, sample by sample.
//
// Grid. The mesh is made on a grid of corners every Step columns and every Step levels (1, 2 or 4, after the step of
// the visible surface of the planet, so that a square of the volume is a square of the surface). A cell lies between
// eight corners. Blocks of 8 x 8 x 8 cells are meshed on their own.
//
// The folds of the octahedral map. Along the outer edges of the map the grid folds onto itself: a corner can be
// reached under several column coordinates, and along two edges each square exists twice. Corners, squares and cells
// therefore have a canonical identity, and everything that asks for neighbors finds them physically (the cells that
// share an edge, the squares that share a corner) instead of by stepping in the coordinates. The order around an edge
// or a corner comes from the geometry, so the same code holds inside the map, along its folds and at the pole.
//
// Merged squares. Where the fold along u = 0 or v = 0 maps a corner onto itself (the pole and the middle of both
// folds), only two squares meet in it, sharing three corners: in truth two triangles with that corner in the middle
// of the side they share. Each such pair is one square with the four other corners, the corner in its middle is no
// corner of the mesh, and every edge has at least three cells around it.
//
// Physical sampling. Every corner lies where its fine sample lies (on a coarser grid not where a grid of that
// resolution of its own would put its last column and row, half of one of its columns inwards). Along the folds the
// squares of a coarser grid are wider than their step and their edges are no lines of fine samples, and a merged
// square is not a square of the map at all. These cells, and on a coarser grid those next to the last column and
// row, are sampled physically: the values along their edges, the gradients and the normals come from the fine field
// at the points of the cell itself, trilinear in the fine cell a point lies in (found by the inverse of the map of
// the fine cells). The other cells read the fine samples along their edges directly.
//
// Cut. A square is special where the composed field differs from the bare height map within its band (the levels
// around the ground of its columns); the squares within one square of a special square are cut out of the surface of
// the height map. Within the band, special squares are meshed by dual contouring, the other cut squares stand for
// their whole band by one ring vertex, and a fan joins the ring to the exact vertices of the surface. Outside of the
// band every cell with a sign change is meshed, so that rooms deep under the surface are closed in themselves.
//
// Vertices. Dual contouring: per cell with a sign change up to four vertices (one per group of crossed edges that
// belong to the same sheet), each the solution of the quadratic error function of its edge crossings and the
// gradients of the field there, bounded to the cell. The crossings are found on the fine samples also where the step
// is coarse, linear between the two around the change of sign (the field is an exact distance within its band; a
// cubic is there for comparisons); the gradients are the local slope of the trilinear field at the crossings, so
// that edges and corners stay sharp. The vertex is then moved onto the surface of the fine field: on a coarser grid
// and in merged squares always, so that every grid stands on the same surface (the physics is a coarser grid), and
// on the grid of the fine columns where the gradients at its crossings lie close together, on a smoothly curved
// sheet, whose vertex the error function would put inside its bend, while edges and corners stay sharp.
//
// Manifold. A face crossed four times (earth at two opposite corners) keeps its earth corners apart. Where one group
// of a cell would pass such a face twice and so would the group of the cell on the other side, a single vertex on
// each side would stand for both sheets through the face, and the edge between them would be shared by four quads;
// there both cells join the earth corners of that face instead, which splits both groups. Each cell decides that
// from itself and that one neighbor alone, both come to the same, and the mesh is a manifold everywhere.
//
// Triangles. Per crossed edge one polygon of the vertices of the cells around it, ordered around the edge and facing
// the air; a quad is split along the diagonal that folds less, and into four around its middle where both diagonals
// fold or an edge is shorter than one unit of the stored field. For collision quads only the signs of the incident
// cells decide whether to add a center. The diagonal within a quad without a center still follows the normals.
//
// Meshlets. The triangles of a block go into sub-blocks of 4 x 4 x 4 cells, each split greedily into meshlets of at
// most 128 vertices and 256 triangles; a block has as many meshlets as that needs.
//
// Split cells (MeshMode). On a coarser grid a connection thinner than its step can fall between its corners and leave
// parts of the mesh on their own. With the mesh mode Adaptive a cell is split into the 2 x 2 x 2 cells of the grid of
// half its step where its step does not keep the topology the samples of that grid give (TopologyKeptOfSigns), and
// those once more on the grid of a quarter of its step, at most to the grid of the fine columns; two cells side by side
// differ by one level at most where both may be split. Cells in the band of a square that is not worked on stay at
// their step, cells within two squares of the edges of the map are split down to the grid of the fine columns (with
// its own folds; RootAlwaysSplit). The meshers of the finer grids (LevelMesher) work out the cells there,
// their vertices go into the block of this one. The polygons are those of the edges of the cells of the mesh around
// which no cell is split, the owner the lowest of the cells of the mesh of the grid of the edge; a coarser cell around
// such an edge stands there with its one vertex (AncestorVertex), twice where the edge lies within one of its faces,
// which makes the polygon a triangle. The mesh mode Fine splits every cell that may be split, for comparisons.

interface

uses SysUtils,
     Classes,
     Math,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Math.Double,
     PasVulkan.Scene3D.Planet.Volume;

type // The cut of the surface by the volume as the shaders read it from the cut mask, the twin of
     // planet_volume_cut_core.glsl: for checking what the GPU draws against the words read back from it. The mask has one
     // bit per square of the fine columns (FineResolution per axis), a cut square of the meshing grid (Step fine columns
     // per axis) sets all of its fine squares; TileCutCounts the cut fine squares per tile of the surface. The same rules
     // as SurfaceSquareCut and SurfaceTriangleCut of the mesher, which take them from the cut squares instead.
     TpvScene3DPlanetVolumeCut=record
      public
       type TWords=array of TpvUInt32;
      public
       Mask:TWords;
       TileCutCounts:TWords;
       FineResolution:TpvInt32;
       Step:TpvInt32;
       SurfaceResolution:TpvInt32;
       function Fine(const aFineX,aFineY:TpvInt32):Boolean;
       function Square(const aX,aY:TpvInt32):Boolean;
       function Band(const aSquare:TpvInt32;const aTransposed:Boolean):Boolean;
       function FoldFlipped(const aK,aJ,aCornerK,aCornerJ:TpvInt32;const aTransposed:Boolean):Boolean;
       function Triangle(const aX,aY:TpvInt32;const aSecond:Boolean):Boolean;
       function Tile(const aTileIndex,aTileResolution,aTileMapResolution:TpvInt32):Boolean;
     end;

     { TpvScene3DPlanetVolumeMesher }

     // The meshing of a planet volume on the CPU, see the unit comment
     TpvScene3DPlanetVolumeMesher=class
      public

       // The cells along each axis of a block and of a sub-block, and the limits of a meshlet (a block has as many
       // meshlets as its triangles need, there is no limit for it)
       const BlockCells=8;
             SubBlockCells=4;
             SubBlocksPerAxis=BlockCells div SubBlockCells;
             SubBlocks=SubBlocksPerAxis*SubBlocksPerAxis*SubBlocksPerAxis;
             MaximumMeshletVertices=128;
             MaximumMeshletTriangles=256;

       // The vertices a cell has at most, the corners, edges and faces of a cell, the corners and sides of one of its
       // faces, the corners and sides of a square, and the squares of the grid it consists of at most
       const MaximumCellVertices=4;
             CellCorners=8;
             CellEdges=12;
             CellFaces=6;
             FaceCorners=4;
             FaceSides=4;
             SquareCorners=4;
             SquareSides=4;
             MaximumSquareParts=2;

       // The difference of the cosines of the kinks of the two splits of a quad within which they count as the same (the
       // first diagonal then), the twin of CELL_KINK_TOLERANCE of planet_volume_cells.comp
       const KinkTolerance=Double(1e-5);

       // The difference to the bare height map in meters from which a column counts as worked on
       const EditThreshold=Double(1e-3);
             // The same in stored units of a correction (TpvScene3DPlanetVolumeData.SampleScale): a sample whose field
             // differs by its correction alone counts as worked on from one unit more (see SampleSpecial)
             EditThresholdSamples=4;

       // The Newton steps on a crossing, and the share of the largest eigenvalue below which the error function
       // ignores a direction
       const NewtonSteps=4;
             EigenvalueCut=Double(0.1);

       // The default of the smallest cosine between the gradients (in planet-local space) at the crossings of a vertex
       // on the grid of the fine columns for its sheet to count as smoothly curved: 40 degrees. On the fine grid the
       // gradients next to the edges of a cube spread wider; on the coarse grid a curved sheet (31 to 34 degrees for a
       // tunnel of 0.5 m) spreads as wide as next to an edge, and its sheet is taken as curved, so that it lies on the
       // surface of the fine field as the physics does, at the price of rounder edges there.
       const DefaultSmoothSheetCosine=Double(0.76604444311897803520);

       // The half width of the band around that cosine over which a vertex is blended from its point to its projection
       // onto the fine surface (smoothstep of the spread over the band), so that a spread on the edge of the cosine,
       // which single and double precision may put on either side, moves the vertex only a little; and the steps of
       // that weight (as the work buffer of the GPU keeps it, in twelve bits)
       const SmoothSheetBand=Double(0.01);
             ProjectionWeightSteps=4095;

       // The kinds of vertices, in the two top bits of a vertex key
       const VertexKindCell=0;
             VertexKindRing=1;
             VertexKindCenter=2;

       type // The surface vertex of the planet at a point of its grid: its position and its normal
            TSurfaceVertexEvent=procedure(const aX,aY:TpvInt32;out aPosition,aNormal:TpvVector3D) of object;

            // The interpolation of the samples along an edge on which its crossing is found: linear between the two
            // samples around it, a Hermite cubic with the tangents of Catmull-Rom, or with monotone tangents that do
            // not overshoot at a kink
            TCrossingInterpolation=
             (
              Linear,
              CatmullRom,
              MonotoneHermite
             );

            // How the cells along the folds of the map (and the merged squares) are sampled, where the fine samples do
            // not lie along their edges: from the fine field at the points of the cell itself, with every corner where
            // its fine sample lies; or from their corners alone, with the corners of a coarser grid where a grid of
            // its resolution of its own would put them (for comparisons)
            TFoldSampling=
             (
              Physical,
              Corners
             );

            // The resolution of the cells of a coarser grid (see the unit comment): every cell at its step (Rigid),
            // a cell split into the cells of the grids of half and of a quarter of its step where its step would
            // change the topology the fine samples give (Adaptive), or every cell that can be split at the finest of
            // these steps (Fine, for comparisons)
            TMeshMode=
             (
              Rigid,
              Adaptive,
              Fine
             );

       // The defaults of the parameters a mesher starts with (see the properties of the same names)
       const DefaultSharpFeatures=true;
             DefaultCrossingInterpolation=TCrossingInterpolation.Linear;
             DefaultFoldSampling=TFoldSampling.Physical;
             DefaultSurfaceProjection=true;
             DefaultFieldOfParts=true;
             DefaultCellGradientNormals=false;
             DefaultMeshMode=TMeshMode.Rigid;

       // The most grids a cell is split over (its own and those of half and of a quarter of its step), and the bits of
       // the split of a cell of the grid of the mesher: the cell split (bit 0), and each of its eight cells of the grid
       // of half its step split as well (bit 1 + its index, x + 2y + 4z)
       const MaximumMeshLevels=3;
             SplitCell=1;
             SplitChildShift=1;

       // The offset in level heights from a point of the projection onto the fine surface to where the exact gradient
       // of the field of the parts is taken (see ProjectionGradientAt): a hundredth of a level along a fixed slanted
       // direction of unit length
       const ProjectionGradientNudgeX=0.006;
             ProjectionGradientNudgeY=0.0048;
             ProjectionGradientNudgeZ=0.0064;

       type

            // Four corner indices, as the grid keys of the corners of a square
            TSquareCorners=array[0..SquareCorners-1] of TpvUInt32;

            // The coordinates of the squares of the grid a square consists of, and per square of the grid the index
            // of each corner of the square among its own
            TSquareParts=array[0..MaximumSquareParts-1] of TpvInt32;
            TSquareCornerIndices=array[0..SquareCorners-1] of TpvInt32;
            TSquarePartCorners=array[0..MaximumSquareParts-1] of TSquareCornerIndices;

            // A square: its key (canonical lowest corner), the column coordinates of its four corners in the order
            // (0, 0), (1, 0), (0, 1), (1, 1) as seen from that corner, unwrapped, and the canonical corner keys
            TSquare=record
             Valid:Boolean;
             X:TpvInt32;
             Y:TpvInt32;
             Key:TpvUInt32;
             Corners:TSquareCorners;
             // Two squares of the grid merged into one (see the unit comment), and whether the square is sampled
             // physically (merged, or on a coarser grid with a corner on the last column or row of the grid)
             Merged:Boolean;
             Physical:Boolean;
             // The squares of the grid it consists of (one, or two where merged) by their coordinates, and for each
             // of them the index of each corner of the square among its corners (-1 where it does not have it)
             CountParts:TpvInt32;
             PartsX:TSquareParts;
             PartsY:TSquareParts;
             PartCorners:TSquarePartCorners;
            end;
            PSquare=^TSquare;

            // A vertex of a block: its key, its position and its normal
            TVertex=record
             Key:TpvUInt64;
             Position:TpvVector3D;
             Normal:TpvVector3D;
             // Of the vertex of a cell: its point of least error in cell coordinates and whether it was moved onto
             // the surface of the fine field (for comparisons, as the GPU self test does them), and whether all the
             // way onto it (with the full weight of the projection)
             Solution:TpvVector3D;
             Projected:Boolean;
             FullyProjected:Boolean;
            end;
            PVertex=^TVertex;
            TVertices=array of TVertex;

            // The three corners of a triangle: from zero on a vertex of the block, below zero a vertex of the surface
            // (minus one minus its index in the grid of the surface)
            TTriangleIndices=array[0..2] of TpvInt32;

            // A triangle and the sub-block it belongs to
            TTriangle=record
             Indices:TTriangleIndices;
             SubBlock:TpvInt32;
            end;
            PTriangle=^TTriangle;
            TTriangles=array of TTriangle;

            // A meshlet: a range of the triangles of its block, the distinct vertices it uses, and its bounds
            TMeshlet=record
             FirstTriangle:TpvInt32;
             CountTriangles:TpvInt32;
             CountVertices:TpvInt32;
             BoundsMin:TpvVector3D;
             BoundsMax:TpvVector3D;
             SphereCenter:TpvVector3D;
             SphereRadius:TpvDouble;
            end;
            PMeshlet=^TMeshlet;
            TMeshlets=array of TMeshlet;

            // The mesh of a block, with counts for the tests: quads split with a fold, quads quartered, and cells whose
            // vertices were worked out with the earth corners of a face joined (see JoinedFace)
            TBlock=record
             Vertices:TVertices;
             CountVertices:TpvInt32;
             Triangles:TTriangles;
             CountTriangles:TpvInt32;
             Meshlets:TMeshlets;
             CountMeshlets:TpvInt32;
             CountFolded:TpvInt32;
             CountQuartered:TpvInt32;
             CountJoined:TpvInt32;
             BoundsMin:TpvVector3D;
             BoundsMax:TpvVector3D;
            end;

            // The keys of squares
            TSquareKeys=array of TpvUInt32;

            // Coordinates along one axis
            TCoordinates=array of TpvInt32;

            // Fine columns by their coordinates
            TColumnCoordinates=array of TpvInt32;

      private
       type // The state of a square, cached: band, special and cut
            TSquareState=record
             Known:Boolean;
             BandKnown:Boolean;
             InsideKnown:Boolean;
             Special:Boolean;
             Inside:Boolean;
             BandLow:TpvInt32;
             BandHigh:TpvInt32;
            end;
            PSquareState=^TSquareState;
            TSquareStates=array of TSquareState;

            // The samples (corner key and level) and the values of the corners of a cell, and per edge the vertex
            // of the block that stands for it
            TCellSamples=array[0..CellCorners-1] of TpvUInt64;
            TCellValues=array[0..CellCorners-1] of TpvDouble;
            TCellEdgeVertices=array[0..CellEdges-1] of TpvInt32;

            // Per edge of a cell whether the surface crosses it, and the group of crossed edges it belongs to (the
            // lowest edge of the group)
            TCellEdgeFlags=array[0..CellEdges-1] of Boolean;
            TCellEdgeGroups=array[0..CellEdges-1] of TpvInt32;

            // The directions of the four corners of a square
            TSquareDirections=array[0..SquareCorners-1] of TpvVector3D;

            // A cell: its square, its layer, its corners (with their directions and the radii of both its layers,
            // which its map blends), the face that one group of its crossed edges passes twice when every face keeps
            // its earth corners apart (-1 for none; there is never more than one), and once worked out its vertices
            // per crossed edge
            TCell=record
             Key:TpvUInt64;
             Square:TSquare;
             Z:TpvInt32;
             Samples:TCellSamples;
             Values:TCellValues;
             Parts:TpvScene3DPlanetVolumeData.TCellParts;
             Directions:TSquareDirections;
             RadiusBelow:TpvDouble;
             RadiusAbove:TpvDouble;
             DoubleFace:TpvInt32;
             Physical:Boolean;
             Computed:Boolean;
             PhysicsCrossings:TpvUInt32;
             EdgeVertices:TCellEdgeVertices;
            end;
            PCell=^TCell;

            // The cells of a block live in chunks that are never moved, so that a pointer to a cell stays valid
            // while further cells are added
            TCellChunkCells=array[0..4095] of TCell;

            { TCellChunk }

            // A chunk of cells
            TCellChunk=class
             private
              fCells:TCellChunkCells;
             public
              constructor Create; reintroduce;
              destructor Destroy; override;
             public
              function Cell(const aIndex:TpvInt32):PCell;
            end;
            TCellChunks=array of TCellChunk;

            // The keys of cells
            TCellKeys=array of TpvUInt64;

            // A small symmetric matrix and a vector of three
            TVector3Values=array[0..2] of TpvDouble;
            TMatrix3Values=array[0..2] of TVector3Values;

            // The corners of the edges of a cell, the edges of its faces, and a polygon of block vertices
            TEdgeCornerPair=array[0..1] of TpvInt32;
            TEdgeCorners=array[0..CellEdges-1] of TEdgeCornerPair;
            TFaceEdgeList=array[0..FaceSides-1] of TpvInt32;
            TFaceEdges=array[0..CellFaces-1] of TFaceEdgeList;
            TPolygon=array of TpvInt32;
            TAngles=array of TpvDouble;

            // The vertices of the surface along a side of a square, as indices of the surface
            TSurfacePath=array of TpvInt32;

            // An open addressed table from 64 bit keys to indices
            TKeyTable=class
             private
              type TKeys=array of TpvUInt64;
                   TValues=array of TpvInt32;
              private
               fKeys:TKeys;
               fValues:TValues;
               fUsed:TpvInt32;
               fMask:TpvInt32;
               procedure Grow;
              public
               constructor Create; reintroduce;
               destructor Destroy; override;
               procedure Clear;
               function Find(const aKey:TpvUInt64):TpvInt32;
               procedure Add(const aKey:TpvUInt64;const aValue:TpvInt32);
            end;

            // Two squares of the grid that are merged into one, by their coordinates (the first has the lower key)
            TMergedPair=record
             FirstX:TpvInt32;
             FirstY:TpvInt32;
             SecondX:TpvInt32;
             SecondY:TpvInt32;
            end;
            PMergedPair=^TMergedPair;
            TMergedPairs=array of TMergedPair;

            // The meshers of the grids a cell is split over, the first the mesher itself
            TLevelMeshers=array[0..MaximumMeshLevels-1] of TpvScene3DPlanetVolumeMesher;

            // Values worked out once per key (the splits of cells, whether a cell keeps the topology)
            TSplitValues=array of TpvUInt32;

      private
       fData:TpvScene3DPlanetVolumeData;
       fStep:TpvInt32;
       fResolution:TpvInt32;
       fFineResolution:TpvInt32;
       fSurfaceResolution:TpvInt32;
       fSurfaceSub:TpvInt32;
       fCountCells:TpvInt32;
       fOnSurfaceVertex:TSurfaceVertexEvent;
       fSquareStates:TSquareStates;
       fCountSquareStates:TpvInt32;
       fSquareTable:TKeyTable;
       fCellChunks:TCellChunks;
       fCountCellEntries:TpvInt32;
       fCellTable:TKeyTable;
       fBlock:TBlock;
       fBlockTable:TKeyTable;
       fMeshletTable:TKeyTable;
       fBlockX:TpvInt32;
       fBlockY:TpvInt32;
       fBlockZ:TpvInt32;
       fSharpFeatures:Boolean;
       fPhysicsSurface:Boolean;
       fCrossingInterpolation:TCrossingInterpolation;
       fFoldSampling:TFoldSampling;
       fSurfaceProjection:Boolean;
       fFieldOfParts:Boolean;
       fCellGradientNormals:Boolean;
       fSmoothSheetCosine:TpvDouble;
       fMergedPairs:TMergedPairs;
       fCountMergedPairs:TpvInt32;
       fFine:TpvScene3DPlanetVolumeMesher;
       fSurfacePath:TSurfacePath;
       fFoldPathIndex:TpvInt32;
       fMeshMode:TMeshMode;
       fRoot:TpvScene3DPlanetVolumeMesher;
       fLevel:TpvInt32;
       fCountLevels:TpvInt32;
       fLevelMeshers:TLevelMeshers;
       fSplitTable:TKeyTable;
       fSplitValues:TSplitValues;
       fCountSplitValues:TpvInt32;
       procedure SetFoldSampling(const aFoldSampling:TFoldSampling);
       procedure SetMeshMode(const aMeshMode:TMeshMode);
       procedure EnsureLevels;
       function CachedSplitValue(const aKey:TpvUInt64;out aValue:TpvUInt32):Boolean;
       procedure StoreSplitValue(const aKey:TpvUInt64;const aValue:TpvUInt32);
       class function TopologyKeptOfSigns(const aSigns:TpvUInt32):Boolean; static;
       function TopologyKept(const aLevel,aX,aY,aZ:TpvInt32):Boolean;
       function RootTopologyKept(const aX,aY,aZ:TpvInt32):Boolean;
       function RootSplittable(const aX,aY,aZ:TpvInt32):Boolean;
       function RootAlwaysSplit(const aX,aY,aZ:TpvInt32):Boolean;
       function LeafStatus(const aLevel,aX,aY,aZ:TpvInt32):TpvInt32;
       function AncestorVertex(const aCell:PCell;const aSampleA,aSampleB:TpvUInt64;const aResolution,aShift:TpvInt32):TpvInt32;
       procedure MeshLeaves(const aX,aY,aZ:TpvInt32);
       function PlainSquareAt(const aX,aY:TpvInt32):TSquare;
       function FoldFlipped(const aK,aJ,aCornerK,aCornerJ:TpvInt32;const aTransposed:Boolean):Boolean;
       procedure FindMergedSquares;
       function MergedSquare(const aPair:TMergedPair):TSquare;
       function FineMesher:TpvScene3DPlanetVolumeMesher; inline;
       function SquareDirections(const aSquare:TSquare):TSquareDirections;
       class function InverseBilinear(const aDirections:TSquareDirections;const aDirection:TpvVector3D;
                                      const aStartU,aStartV:TpvDouble;out aU,aV:TpvDouble):Boolean; static;
       function LocateFine(const aPosition:TpvVector3D;out aSquare:TSquare;out aU,aV:TpvDouble;
                           out aLevel:TpvInt32;out aW:TpvDouble):Boolean;
       function FieldAt(const aPosition:TpvVector3D):TpvDouble;
       function FieldPartsGradientInCell(const aPosition:TpvVector3D):TpvVector3D;
       function ProjectionGradientAt(const aPosition:TpvVector3D):TpvVector3D;
       function FieldGradientAt(const aPosition:TpvVector3D):TpvVector3D;
       function NormalAt(const aPosition:TpvVector3D):TpvVector3D;
       function ProjectOntoFineSurface(const aCell:PCell;const aPosition:TpvVector3D):TpvVector3D;
       function CornerDirectionAt(const aCanonicalX,aCanonicalY:TpvInt32):TpvVector3D;
       function CornerValue(const aCornerKey:TpvUInt32;const aLevel:TpvInt32):TpvDouble;
       procedure CornerCoordinates(const aSquare:TSquare;const aCorner:TpvInt32;out aX,aY:TpvInt32);
       procedure SideCoordinates(const aSquare:TSquare;const aCornerA,aCornerB:TpvInt32;
                                 out aAX,aAY,aBX,aBY,aPartX,aPartY:TpvInt32);
       procedure PhysicalColumns(const aSquare:TSquare;var aColumnsX,aColumnsY:TColumnCoordinates;
                                 var aCount:TpvInt32);
       function CanonicalCorner(const aX,aY:TpvInt32;out aCanonicalX,aCanonicalY:TpvInt32):TpvUInt32;
       procedure CanonicalFineColumn(const aX,aY:TpvInt32;out aColumnX,aColumnY:TpvInt32);
       function SquareStateOf(const aSquare:TSquare):PSquareState;
       procedure ComputeBand(const aSquare:TSquare;const aState:PSquareState);
       function PlainValue(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
       function BandCells(const aSquare:TSquare;out aLow,aHigh:TpvInt32):Boolean;
       function SampleKey(const aCornerKey:TpvUInt32;const aLevel:TpvInt32):TpvUInt64; inline;
       function SamplePosition(const aSample:TpvUInt64):TpvVector3D;
       function SampleNormal(const aColumnX,aColumnY,aLevel:TpvInt32):TpvVector3D;
       function CellKey(const aSquare:TSquare;const aZ:TpvInt32):TpvUInt64; inline;
       function CellAt(const aSquare:TSquare;const aZ:TpvInt32):PCell;
       function CellMap(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
       function CellNormal(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
       function CellField(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvDouble;
       function CellPartsGradient(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
       function CellGradient(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
       procedure EdgeCrossing(const aCell:PCell;const aEdge:TpvInt32;out aT:TpvDouble);
       class function EdgeTouches(const aEdge,aCorner:TpvInt32):Boolean; static; inline;
       class function FaceHolds(const aFace,aCorner:TpvInt32):Boolean; static; inline;
       class procedure GroupCrossedEdges(const aValues:TCellValues;const aJoinedFace:TpvInt32;
                                         out aCrossed:TCellEdgeFlags;out aGroups:TCellEdgeGroups); static;
       class function DoubleFaceOf(const aValues:TCellValues):TpvInt32; static;
       function CellAcrossFace(const aCell:PCell;const aFace:TpvInt32;out aNeighborFace:TpvInt32):PCell;
       function JoinedFace(const aCell:PCell):TpvInt32;
       procedure ComputeCellVertices(const aCell:PCell);
       function AddVertex(const aKey:TpvUInt64;const aPosition,aNormal:TpvVector3D):TpvInt32;
       function RingVertex(const aSquare:TSquare):TpvInt32;
       procedure SurfaceCorner(const aX,aY:TpvInt32;out aSurfaceX,aSurfaceY:TpvInt32);
       function SurfaceSidePath(const aSquare:TSquare;const aCornerA,aCornerB:TpvInt32):TpvInt32;
       function SquareAtFold(const aSquare:TSquare):Boolean;
       function CornerOrientation(const aFirst,aSecond:TSquare;const aCorner:TpvUInt32):TpvInt32;
       function VolumeSquareCutForSurface(const aX,aY:TpvInt32):Boolean;
       function BandProvider(const aCell:PCell;out aVertex:TpvInt32):Boolean;
       function CellVertexForEdge(const aCell:PCell;const aSampleA,aSampleB:TpvUInt64):TpvInt32;
       function IncidentCells(const aSampleA,aSampleB:TpvUInt64;out aCells:TCellKeys):TpvInt32;
       procedure CornerPosition(const aIndex:TpvInt32;out aPosition,aNormal:TpvVector3D);
       function IsFolded(const aA,aB,aC:TpvInt32):Boolean;
       procedure AddTriangle(const aA,aB,aC,aSubBlock:TpvInt32);
       procedure AddPolygon(const aPolygon:TPolygon;const aCount:TpvInt32;const aCenterKey:TpvUInt64;
                            const aSubBlock:TpvInt32;const aPhysicsCrossings:TpvUInt32);
       function SubBlockOf(const aX,aY,aZ:TpvInt32):TpvInt32;
       procedure MeshEdges(const aCell:PCell);
       procedure MeshRing(const aSquare:TSquare);
       procedure BuildMeshlets;
      public
       constructor Create(const aData:TpvScene3DPlanetVolumeData;const aStep,aSurfaceResolution:TpvInt32); reintroduce;
       destructor Destroy; override;
       function CornerKey(const aX,aY:TpvInt32):TpvUInt32;
       function CornerAliases(const aKey:TpvUInt32;out aAliasesX,aAliasesY:TCoordinates):TpvInt32;
       function CornerDirection(const aX,aY:TpvInt32):TpvVector3D;
       function SquareAt(const aX,aY:TpvInt32):TSquare;
       procedure GetMergedPair(const aIndex:TpvInt32;out aFirstX,aFirstY,aSecondX,aSecondY:TpvInt32);
       function FineFieldAt(const aPosition:TpvVector3D):TpvDouble;
       function FineFieldGradientAt(const aPosition:TpvVector3D):TpvVector3D;
       function LocateFineCell(const aPosition:TpvVector3D;out aCorners:TSquareCorners;out aU,aV:TpvDouble;
                               out aLevel:TpvInt32;out aW:TpvDouble):Boolean;
       function SquaresAroundCorner(const aKey:TpvUInt32;out aSquares:TSquareKeys):TpvInt32;
       function SquareBand(const aX,aY:TpvInt32;out aLow,aHigh:TpvInt32):Boolean;
       function BandColumns(const aSquare:TSquare;out aColumnsX,aColumnsY:TColumnCoordinates):TpvInt32;
       // Whether the field of a sample differs from the bare height map by more than EditThreshold, as the square pass
       // of the GPU decides it, which of its two ways decided and by what difference (see the implementation)
       function SampleSpecial(const aColumnX,aColumnY,aLevel:TpvInt32;out aByCorrection:Boolean;out aDifference:TpvFloat):Boolean;
       function SquareSpecial(const aX,aY:TpvInt32):Boolean;
       function SquareCut(const aX,aY:TpvInt32):Boolean;
       function SurfaceSquareCut(const aX,aY:TpvInt32):Boolean;
       function SurfaceTriangleCut(const aX,aY:TpvInt32;const aSecond:Boolean):Boolean;
       procedure ClearCaches;
       function SurfaceIndex(const aX,aY:TpvInt32):TpvInt32;
       procedure MeshBlock(const aBlockX,aBlockY,aBlockZ:TpvInt32;out aBlock:TBlock);
       function BlocksPerAxis:TpvInt32;
       function BlockLayers:TpvInt32;
       // The split of the cell of the grid at coordinates within the map (SplitCell, SplitChildShift; zero where it
       // is not split, always with the mesh mode Rigid)
       function CellSplit(const aX,aY,aZ:TpvInt32):TpvUInt32;
       // The mesher of the grid of a level of the split (0 the mesher itself, then half and a quarter of its step)
       function LevelMesher(const aLevel:TpvInt32):TpvScene3DPlanetVolumeMesher;
       procedure GroundBlocks(const aBlockX,aBlockY,aPhysicsResolution:TpvInt32;
                              const aRanges:TpvVector4DynamicArray;out aFirst,aLast:TpvInt32);
      public
       property Data:TpvScene3DPlanetVolumeData read fData;
       property Step:TpvInt32 read fStep;
       property Resolution:TpvInt32 read fResolution;
       property SurfaceResolution:TpvInt32 read fSurfaceResolution;
       property SurfaceSub:TpvInt32 read fSurfaceSub;
       property CountCells:TpvInt32 read fCountCells;
       // The pairs of squares merged into one (see the unit comment)
       property CountMergedPairs:TpvInt32 read fCountMergedPairs;
       // The mesher of the grid of the fine columns, on which points are located for the physical sampling (this one
       // itself on that grid)
       property FineGrid:TpvScene3DPlanetVolumeMesher read FineMesher;
       property OnSurfaceVertex:TSurfaceVertexEvent read fOnSurfaceVertex write fOnSurfaceVertex;
       // Whether a vertex is the point of least error (dual contouring, sharp edges and corners) or the mean of the
       // crossings (surface nets); for comparisons, on by default
       property SharpFeatures:Boolean read fSharpFeatures write fSharpFeatures;
       // Keep vertices of adjacent collision cells distinct at sharp edges.
       property PhysicsSurface:Boolean read fPhysicsSurface write fPhysicsSurface;
       // The interpolation of the crossings, linear by default: within its band the field is an exact distance, which
       // is linear between two samples on the same side of a kink; a cubic only adds the error of its neighbors (the
       // other two for comparisons)
       property CrossingInterpolation:TCrossingInterpolation read fCrossingInterpolation write fCrossingInterpolation;
       // The sampling of the cells along the folds of the map on a coarser grid, physical by default
       property FoldSampling:TFoldSampling read fFoldSampling write SetFoldSampling;
       // Whether the vertices are moved onto the surface of the fine field after dual contouring placed them (on a
       // coarser grid and in merged squares all, on the grid of the fine columns those on smoothly curved sheets; on
       // by default: the physics, a coarser grid, then stands on the surface the finest grid shows); off for
       // comparisons
       property SurfaceProjection:Boolean read fSurfaceProjection write fSurfaceProjection;
       // Whether the field between the samples is composed from their parts mixed there (TParts of the volume: the
       // ground, the carve, the fill, the correction) rather than mixed from their composed values, and the crossing on
       // an edge is the root of that field between the two samples around it; on by default, so that where the ground
       // and a carve meet (the rim of a pit) the mesh follows their smooth maximum and not chords through it; off for
       // comparisons
       property FieldOfParts:Boolean read fFieldOfParts write fFieldOfParts;
       // The normal of a vertex of a cell as the gradient of the field of the fine cell at the vertex (the normal of
       // surface nets, a comparison mode) instead of the stored normals of the fine cell around it
       property CellGradientNormals:Boolean read fCellGradientNormals write fCellGradientNormals;
       // The smallest cosine between the gradients at the crossings of a vertex on the grid of the fine columns for
       // its sheet to count as smoothly curved and to be moved onto the surface (DefaultSmoothSheetCosine by default)
       property SmoothSheetCosine:TpvDouble read fSmoothSheetCosine write fSmoothSheetCosine;
       // The resolution of the cells (Rigid by default; see TMeshMode)
       property MeshMode:TMeshMode read fMeshMode write SetMeshMode;
       // The grids the cells are split over (one for a mesher of the grid of the fine columns), and the level of the
       // grid of this mesher among those of the mesher it belongs to (0 for a mesher of its own)
       property CountLevels:TpvInt32 read fCountLevels;
       property Level:TpvInt32 read fLevel;
       // The parameters of the meshing (the properties above) taken over from another mesher, so that both mesh alike
       procedure AssignParameters(const aFrom:TpvScene3DPlanetVolumeMesher);
     end;

implementation

uses PasVulkan.Scene3D.Planet.SurfaceGrid;

type // The steps of a side over a fold per number of squares of the surface per square of the grid (1, 2 and 4)
     TFoldPaths=array[0..2] of TpvRawByteString;

// The side of a square over a fold of the last column (row) of the map, as the vertices of the surface it runs along
// from its corner within the map to its corner beyond the fold, which lies SurfaceSub - 1 further across (SurfaceCorner):
// steps along k (towards and over the fold) and across j, r one along, u one across, d one along and one across, n one
// along and one back across. One way for the side with its square on the side of the higher rows (columns), one for
// the side with its square on the side of the lower ones, both in the coordinates of the canonical square (the one
// with the smaller row or column). They take the triangles of the surface the volume cuts towards the fold such that
// the fan of the ring vertex of the square over every vertex of the side faces outwards and has an area: a straight
// staircase along the line of the corner would run within the square towards the ring vertex, which there lies on
// that line (the square over the fold is a parallelogram whose middle lies on the line of its corner), and seen from
// the ring vertex it would turn back. Every step is an edge of the triangles of the surface (SurfaceGrid); the
// triangles between the way and the squares of the surface the grid cuts change their cut accordingly, see
// SurfaceTriangleCut.
const FoldPathsAbove:TFoldPaths=('r','rdr','rrddurrr');
      FoldPathsBelow:TFoldPaths=('r','ddn','uddddrnn');

type // A triangle of the surface whose cut a side over the fold changes against the cut of whole squares: its square
     // at Along columns towards the fold from the column of the inside corner of the side (SurfaceResolution -
     // SurfaceSub) and Across rows from the row of that corner, the triangle by the corner of its square at its right
     // angle (CornerAlong, CornerAcross), and by Kind which side and where: 0 the side with its square below (north side),
     // in the rows of the square; 1 the same side, beyond the fold in the rows of the square mirrored there (Across from
     // the row of its corner beyond the fold, SurfaceResolution - SurfaceSub - the row of the inside corner); 2 the side
     // with its square above (south side), in the rows of the square
     TFoldFlip=record
      Along:TpvInt8;
      Across:TpvInt8;
      CornerAlong:TpvInt8;
      CornerAcross:TpvInt8;
      Kind:TpvInt8;
     end;
     PFoldFlip=^TFoldFlip;
     TFoldFlips=array[0..33] of TFoldFlip;
     TFoldFlipRanges=array[0..2] of TpvInt32;

// The triangles of the surface whose cut the ways of FoldPathsAbove and FoldPathsBelow change, per number of squares of
// the surface per square of the grid: FoldFlipFirst[i] the first and FoldFlipCount[i] the count in FoldFlips (none for
// one, where the way is the one step over the fold). Found as the triangles between each way and the squares of the
// surface the grid cuts; they depend on the cut of the square of the side and of its neighbor across the side alone.
const FoldFlips:TFoldFlips=(
       // Two squares of the surface per square of the grid
       (Along:0;Across:0;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:1;Across:1;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:0;Across:-1;CornerAlong:1;CornerAcross:1;Kind:1),
       (Along:1;Across:0;CornerAlong:1;CornerAcross:0;Kind:2),
       // Four squares of the surface per square of the grid
       (Along:0;Across:0;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:0;Across:0;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:0;Across:1;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:1;Across:0;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:1;Across:0;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:1;Across:1;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:1;Across:1;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:1;Across:2;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:2;Across:0;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:2;Across:0;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:2;Across:1;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:2;Across:1;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:2;Across:2;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:2;Across:2;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:2;Across:3;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:3;Across:3;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:3;Across:3;CornerAlong:0;CornerAcross:1;Kind:0),
       (Along:3;Across:4;CornerAlong:1;CornerAcross:0;Kind:0),
       (Along:0;Across:-1;CornerAlong:1;CornerAcross:1;Kind:1),
       (Along:1;Across:-2;CornerAlong:1;CornerAcross:1;Kind:1),
       (Along:1;Across:-1;CornerAlong:0;CornerAcross:0;Kind:1),
       (Along:1;Across:-1;CornerAlong:1;CornerAcross:1;Kind:1),
       (Along:2;Across:-2;CornerAlong:0;CornerAcross:0;Kind:1),
       (Along:2;Across:-2;CornerAlong:1;CornerAcross:1;Kind:1),
       (Along:2;Across:-1;CornerAlong:0;CornerAcross:0;Kind:1),
       (Along:2;Across:-1;CornerAlong:1;CornerAcross:1;Kind:1),
       (Along:2;Across:0;CornerAlong:1;CornerAcross:0;Kind:2),
       (Along:3;Across:0;CornerAlong:1;CornerAcross:0;Kind:2),
       (Along:3;Across:0;CornerAlong:0;CornerAcross:1;Kind:2),
       (Along:3;Across:1;CornerAlong:1;CornerAcross:0;Kind:2)
      );
      FoldFlipFirst:TFoldFlipRanges=(0,0,4);
      FoldFlipCount:TFoldFlipRanges=(0,4,30);

// The share of the way from the middle of the four corners of a square towards one of its corners at which its ring
// vertex lies, where the ring vertex in the middle would leave a corner triangle without area, see RingVertex
const FoldRingShift=Double(0.25);

// The share of the way from the middle of the corners of the square merged around the pole towards the vertex of the
// surface at the pole at which its ring vertex lies, see RingVertex
const FoldPoleRingShift=Double(0.5);

{ TpvScene3DPlanetVolumeMesher.TKeyTable }

// An empty table
constructor TpvScene3DPlanetVolumeMesher.TKeyTable.Create;
begin
 inherited Create;
 fKeys:=nil;
 fValues:=nil;
 fUsed:=0;
 fMask:=-1;
end;

// Frees the table
destructor TpvScene3DPlanetVolumeMesher.TKeyTable.Destroy;
begin
 fKeys:=nil;
 fValues:=nil;
 inherited Destroy;
end;

// Empties the table, keeping its size
procedure TpvScene3DPlanetVolumeMesher.TKeyTable.Clear;
var Index:TpvInt32;
begin
 for Index:=0 to length(fValues)-1 do begin
  fValues[Index]:=-1;
 end;
 fUsed:=0;
end;

// Doubles the size of the table and adds the entries again
procedure TpvScene3DPlanetVolumeMesher.TKeyTable.Grow;
var OldKeys:TKeys;
    OldValues:TValues;
    Index,Size:TpvInt32;
begin
 OldKeys:=fKeys;
 OldValues:=fValues;
 Size:=Max(1024,(fMask+1)*2);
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

// The value of a key, -1 where there is none
function TpvScene3DPlanetVolumeMesher.TKeyTable.Find(const aKey:TpvUInt64):TpvInt32;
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
procedure TpvScene3DPlanetVolumeMesher.TKeyTable.Add(const aKey:TpvUInt64;const aValue:TpvInt32);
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

{ TpvScene3DPlanetVolumeMesher.TCellChunk }

// An empty chunk
constructor TpvScene3DPlanetVolumeMesher.TCellChunk.Create;
begin
 inherited Create;
end;

// Nothing to free
destructor TpvScene3DPlanetVolumeMesher.TCellChunk.Destroy;
begin
 inherited Destroy;
end;

// A cell of the chunk
function TpvScene3DPlanetVolumeMesher.TCellChunk.Cell(const aIndex:TpvInt32):PCell;
begin
 result:=@fCells[aIndex];
end;

{ TpvScene3DPlanetVolumeMesher }

// A mesher of a volume with corners every aStep columns and levels, for a surface of aSurfaceResolution vertices per
// axis
constructor TpvScene3DPlanetVolumeMesher.Create(const aData:TpvScene3DPlanetVolumeData;
                                                const aStep,aSurfaceResolution:TpvInt32);
begin
 inherited Create;
 fData:=aData;
 fStep:=aStep;
 fFineResolution:=fData.ColumnResolution;
 fResolution:=fFineResolution div fStep;
 fSurfaceResolution:=aSurfaceResolution;
 fSurfaceSub:=Max(1,fSurfaceResolution div fResolution);
 case fSurfaceSub of
  1:begin
   fFoldPathIndex:=0;
  end;
  2:begin
   fFoldPathIndex:=1;
  end;
  4:begin
   fFoldPathIndex:=2;
  end;
  else begin
   raise EpvScene3DPlanetVolume.Create('Planet volume meshing grid with other than 1, 2 or 4 squares of the surface per square');
  end;
 end;
 fCountCells:=(fData.CountLevels-1) div fStep;
 fOnSurfaceVertex:=nil;
 fSquareStates:=nil;
 fCountSquareStates:=0;
 fSquareTable:=TKeyTable.Create;
 fCellChunks:=nil;
 fCountCellEntries:=0;
 fCellTable:=TKeyTable.Create;
 fBlockTable:=TKeyTable.Create;
 fMeshletTable:=TKeyTable.Create;
 fSharpFeatures:=DefaultSharpFeatures;
 fPhysicsSurface:=false;
 fCrossingInterpolation:=DefaultCrossingInterpolation;
 fFoldSampling:=DefaultFoldSampling;
 fSurfaceProjection:=DefaultSurfaceProjection;
 fFieldOfParts:=DefaultFieldOfParts;
 fCellGradientNormals:=DefaultCellGradientNormals;
 fSmoothSheetCosine:=DefaultSmoothSheetCosine;
 fSurfacePath:=nil;

 // A mesher of its own, without the meshers of the finer grids of a split until it splits (EnsureLevels)
 fMeshMode:=DefaultMeshMode;
 fRoot:=self;
 fLevel:=0;
 fCountLevels:=1;
 fLevelMeshers[0]:=self;
 fLevelMeshers[1]:=nil;
 fLevelMeshers[2]:=nil;
 fSplitTable:=TKeyTable.Create;
 fSplitValues:=nil;
 fCountSplitValues:=0;

 // The squares merged in pairs, and the mesher of the grid of the fine columns that the physical sampling of a
 // coarser grid locates its points in
 fMergedPairs:=nil;
 fCountMergedPairs:=0;
 FindMergedSquares;
 if fStep>1 then begin
  fFine:=TpvScene3DPlanetVolumeMesher.Create(fData,1,fFineResolution);
 end else begin
  fFine:=nil;
 end;
end;

// Frees the caches
destructor TpvScene3DPlanetVolumeMesher.Destroy;
var Index:TpvInt32;
begin
 if fRoot=self then begin
  for Index:=1 to MaximumMeshLevels-1 do begin
   FreeAndNil(fLevelMeshers[Index]);
  end;
 end;
 FreeAndNil(fSplitTable);
 fSplitValues:=nil;
 FreeAndNil(fFine);
 fMergedPairs:=nil;
 fSurfacePath:=nil;
 FreeAndNil(fMeshletTable);
 FreeAndNil(fBlockTable);
 FreeAndNil(fCellTable);
 FreeAndNil(fSquareTable);
 fSquareStates:=nil;
 for Index:=0 to length(fCellChunks)-1 do begin
  FreeAndNil(fCellChunks[Index]);
 end;
 fCellChunks:=nil;
 inherited Destroy;
end;

// Forgets everything worked out so far, as after a change of the volume
procedure TpvScene3DPlanetVolumeMesher.ClearCaches;
var Index:TpvInt32;
begin
 fSquareTable.Clear;
 fSquareStates:=nil;
 fCountSquareStates:=0;
 fCellTable.Clear;
 fCountCellEntries:=0;
 fSplitTable.Clear;
 fCountSplitValues:=0;
 if fRoot=self then begin
  for Index:=1 to MaximumMeshLevels-1 do begin
   if assigned(fLevelMeshers[Index]) then begin
    fLevelMeshers[Index].ClearCaches;
   end;
  end;
 end;
end;

// Switches the resolution of the cells, which changes their splits
procedure TpvScene3DPlanetVolumeMesher.SetMeshMode(const aMeshMode:TMeshMode);
begin
 if fMeshMode<>aMeshMode then begin
  fMeshMode:=aMeshMode;
  ClearCaches;
 end;
end;

// The meshers of the finer grids of a split: for a coarser grid those of half and of a quarter of its step (at most
// two finer grids, none finer than the grid of the fine columns), each with the parameters of this one and its
// vertices and triangles in the block of this one
procedure TpvScene3DPlanetVolumeMesher.EnsureLevels;
var Index,LevelStep:TpvInt32;
begin
 if fRoot<>self then begin
  exit;
 end;
 if fCountLevels=1 then begin
  LevelStep:=fStep;
  while (fCountLevels<MaximumMeshLevels) and (LevelStep>1) do begin
   LevelStep:=LevelStep shr 1;
   fLevelMeshers[fCountLevels]:=TpvScene3DPlanetVolumeMesher.Create(fData,LevelStep,fSurfaceResolution);
   fLevelMeshers[fCountLevels].fRoot:=self;
   fLevelMeshers[fCountLevels].fLevel:=fCountLevels;
   inc(fCountLevels);
  end;
 end;
 for Index:=1 to fCountLevels-1 do begin
  fLevelMeshers[Index].AssignParameters(self);
  fLevelMeshers[Index].fMeshMode:=fMeshMode;
 end;
end;

// The mesher of the grid of a level of the split
function TpvScene3DPlanetVolumeMesher.LevelMesher(const aLevel:TpvInt32):TpvScene3DPlanetVolumeMesher;
begin
 if (fRoot.fCountLevels=1) and (fRoot.fStep>1) then begin
  fRoot.EnsureLevels;
 end;
 result:=fRoot.fLevelMeshers[aLevel];
end;

// A value worked out before for a key (a split or a test of the topology), false where there is none
function TpvScene3DPlanetVolumeMesher.CachedSplitValue(const aKey:TpvUInt64;out aValue:TpvUInt32):Boolean;
var Index:TpvInt32;
begin
 Index:=fSplitTable.Find(aKey);
 result:=Index>=0;
 if result then begin
  aValue:=fSplitValues[Index];
 end else begin
  aValue:=0;
 end;
end;

// Keeps a value worked out for a key
procedure TpvScene3DPlanetVolumeMesher.StoreSplitValue(const aKey:TpvUInt64;const aValue:TpvUInt32);
begin
 if length(fSplitValues)<=fCountSplitValues then begin
  SetLength(fSplitValues,(fCountSplitValues*2)+256);
 end;
 fSplitValues[fCountSplitValues]:=aValue;
 fSplitTable.Add(aKey,fCountSplitValues);
 inc(fCountSplitValues);
end;

// Switches the sampling of the cells along the folds, which changes the values of their corners and their bands
procedure TpvScene3DPlanetVolumeMesher.SetFoldSampling(const aFoldSampling:TFoldSampling);
begin
 if fFoldSampling<>aFoldSampling then begin
  fFoldSampling:=aFoldSampling;
  ClearCaches;
 end;
end;

// The pairs of squares that share three corners: where the folds of the map bring the grid together in a corner
// that only two squares meet in, these two squares are in truth two triangles with that corner in the middle of the
// side they share. Each pair is one square for the mesh, so that every edge has at least three cells around it. Such a
// corner is one that the fold along u = 0 or v = 0 maps onto itself: the pole and the middle of both folds; each of
// them is taken where only two squares that share three corners meet in it (the autotest of the grid checks every
// corner along the edges of the map for any other).
procedure TpvScene3DPlanetVolumeMesher.FindMergedSquares;
const CountCandidates=3;
type TCandidates=array[0..CountCandidates-1] of TpvUInt32;
var Candidates:TCandidates;
    CandidateIndex,CountSquares,Shared,Index,Other,Count:TpvInt32;
    First,Second:TSquare;
    Squares:TSquareKeys;
    Pair:PMergedPair;
begin
 // The squares are looked at as they are on their own, the pairs only take effect once all are found
 fCountMergedPairs:=0;
 Count:=0;
 Candidates[0]:=CornerKey(0,0);
 Candidates[1]:=CornerKey(0,fResolution div 2);
 Candidates[2]:=CornerKey(fResolution div 2,0);
 for CandidateIndex:=0 to CountCandidates-1 do begin

  // The two squares around the candidate, a pair where they share three corners
  CountSquares:=SquaresAroundCorner(Candidates[CandidateIndex],Squares);
  if CountSquares<>2 then begin
   continue;
  end;
  First:=SquareAt(TpvInt32(Min(Squares[0],Squares[1]) mod TpvUInt32(fResolution)),
                  TpvInt32(Min(Squares[0],Squares[1]) div TpvUInt32(fResolution)));
  Second:=SquareAt(TpvInt32(Max(Squares[0],Squares[1]) mod TpvUInt32(fResolution)),
                   TpvInt32(Max(Squares[0],Squares[1]) div TpvUInt32(fResolution)));
  Shared:=0;
  for Index:=0 to SquareCorners-1 do begin
   for Other:=0 to SquareCorners-1 do begin
    if First.Corners[Index]=Second.Corners[Other] then begin
     inc(Shared);
    end;
   end;
  end;
  if Shared<>3 then begin
   continue;
  end;
  if length(fMergedPairs)<=Count then begin
   SetLength(fMergedPairs,(Count*2)+16);
  end;
  Pair:=@fMergedPairs[Count];
  inc(Count);
  Pair^.FirstX:=First.X;
  Pair^.FirstY:=First.Y;
  Pair^.SecondX:=Second.X;
  Pair^.SecondY:=Second.Y;
 end;
 fCountMergedPairs:=Count;
end;

// The square two squares of the grid are merged into: its corners are the corner of the first that is not shared,
// the two shared corners next to it, and the corner of the second that is not shared, where the corner they meet in
// is; ordered so that the square keeps the orientation of the first
function TpvScene3DPlanetVolumeMesher.MergedSquare(const aPair:TMergedPair):TSquare;
var First,Second:TSquare;
    Lone,CornerA,CornerB,Index,Other,PartIndex:TpvInt32;
    Found:Boolean;
begin
 First:=PlainSquareAt(aPair.FirstX,aPair.FirstY);
 Second:=PlainSquareAt(aPair.SecondX,aPair.SecondY);

 // The corner of the first that the second does not have, and the two next to it
 Lone:=0;
 for Index:=0 to SquareCorners-1 do begin
  Found:=false;
  for Other:=0 to SquareCorners-1 do begin
   if First.Corners[Index]=Second.Corners[Other] then begin
    Found:=true;
    break;
   end;
  end;
  if not Found then begin
   Lone:=Index;
   break;
  end;
 end;
 if (Lone=0) or (Lone=3) then begin
  CornerA:=Lone xor 1;
  CornerB:=Lone xor 2;
 end else begin
  CornerA:=Lone xor 2;
  CornerB:=Lone xor 1;
 end;
 result:=First;
 result.Corners[0]:=First.Corners[Lone];
 result.Corners[1]:=First.Corners[CornerA];
 result.Corners[2]:=First.Corners[CornerB];

 // The corner of the second that the first does not have
 for Index:=0 to SquareCorners-1 do begin
  Found:=false;
  for Other:=0 to SquareCorners-1 do begin
   if Second.Corners[Index]=First.Corners[Other] then begin
    Found:=true;
    break;
   end;
  end;
  if not Found then begin
   result.Corners[3]:=Second.Corners[Index];
   break;
  end;
 end;

 // Both squares as its parts, with the indices of its corners among theirs
 result.Merged:=true;
 result.Physical:=true;
 result.CountParts:=2;
 result.PartsX[0]:=First.X;
 result.PartsY[0]:=First.Y;
 result.PartsX[1]:=Second.X;
 result.PartsY[1]:=Second.Y;
 for PartIndex:=0 to MaximumSquareParts-1 do begin
  for Index:=0 to SquareCorners-1 do begin
   result.PartCorners[PartIndex][Index]:=-1;
   for Other:=0 to SquareCorners-1 do begin
    if ((PartIndex=0) and (First.Corners[Other]=result.Corners[Index])) or
       ((PartIndex=1) and (Second.Corners[Other]=result.Corners[Index])) then begin
     result.PartCorners[PartIndex][Index]:=Other;
     break;
    end;
   end;
  end;
 end;
end;

// The mesher of the grid of the fine columns: this one itself on that grid, else its own
function TpvScene3DPlanetVolumeMesher.FineMesher:TpvScene3DPlanetVolumeMesher;
begin
 if assigned(fFine) then begin
  result:=fFine;
 end else begin
  result:=self;
 end;
end;

// The directions of the corners of a square
function TpvScene3DPlanetVolumeMesher.SquareDirections(const aSquare:TSquare):TSquareDirections;
var Index:TpvInt32;
begin
 for Index:=0 to SquareCorners-1 do begin
  result[Index]:=SamplePosition(SampleKey(aSquare.Corners[Index],0)).Normalize;
 end;
end;

// The coordinates of a direction within a square: the point where the bilinear blend of the directions of its corners
// points the same way (as the cells map their coordinates), by Newton steps on its two components across the
// direction from a start near it (where the coordinates of the map put it: a square that crosses a crease of the
// octahedral map can have a second such point farther away); false where they do not converge or the point lies on
// the far side
class function TpvScene3DPlanetVolumeMesher.InverseBilinear(const aDirections:TSquareDirections;
                                                            const aDirection:TpvVector3D;
                                                            const aStartU,aStartV:TpvDouble;
                                                            out aU,aV:TpvDouble):Boolean;
const Steps=16;
var Iteration:TpvInt32;
    AxisA,AxisB,Blend,AlongU,AlongV:TpvVector3D;
    ValueA,ValueB,UA,VA,UB,VB,Determinant,StepU,StepV:TpvDouble;
begin
 // Two axes across the direction
 if abs(aDirection.x)<0.9 then begin
  AxisA:=aDirection.Cross(TpvVector3D.Create(1.0,0.0,0.0)).Normalize;
 end else begin
  AxisA:=aDirection.Cross(TpvVector3D.Create(0.0,1.0,0.0)).Normalize;
 end;
 AxisB:=aDirection.Cross(AxisA);

 // Newton from the start
 aU:=aStartU;
 aV:=aStartV;
 result:=false;
 for Iteration:=1 to Steps do begin
  Blend:=(((aDirections[0]*(1.0-aU))+(aDirections[1]*aU))*(1.0-aV))+
         (((aDirections[2]*(1.0-aU))+(aDirections[3]*aU))*aV);
  AlongU:=((aDirections[1]-aDirections[0])*(1.0-aV))+((aDirections[3]-aDirections[2])*aV);
  AlongV:=((aDirections[2]-aDirections[0])*(1.0-aU))+((aDirections[3]-aDirections[1])*aU);
  ValueA:=Blend.Dot(AxisA);
  ValueB:=Blend.Dot(AxisB);
  UA:=AlongU.Dot(AxisA);
  VA:=AlongV.Dot(AxisA);
  UB:=AlongU.Dot(AxisB);
  VB:=AlongV.Dot(AxisB);
  Determinant:=(UA*VB)-(VA*UB);
  if abs(Determinant)<Double(1e-30) then begin
   exit;
  end;
  StepU:=((ValueA*VB)-(VA*ValueB))/Determinant;
  StepV:=((UA*ValueB)-(ValueA*UB))/Determinant;
  aU:=aU-StepU;
  aV:=aV-StepV;
  if (abs(StepU)<Double(1e-12)) and (abs(StepV)<Double(1e-12)) then begin
   break;
  end;
 end;
 // Converged onto the direction itself, not onto its opposite
 Blend:=(((aDirections[0]*(1.0-aU))+(aDirections[1]*aU))*(1.0-aV))+
        (((aDirections[2]*(1.0-aU))+(aDirections[3]*aU))*aV);
 result:=(Blend.Dot(aDirection)>0.0) and
         ((sqr(Blend.Dot(AxisA))+sqr(Blend.Dot(AxisB)))<=(Blend.SquaredLength*Double(1e-18)));
end;

// The fine cell a point lies in: the square of the grid of the fine columns around the nearest fine column whose
// coordinates hold it (the one it lies the least outside of, where rounding leaves it just outside of all), its
// coordinates within it, and the fine level under it with the share towards the next
function TpvScene3DPlanetVolumeMesher.LocateFine(const aPosition:TpvVector3D;out aSquare:TSquare;
                                                 out aU,aV:TpvDouble;out aLevel:TpvInt32;out aW:TpvDouble):Boolean;
const Reach=2;
      Inside=Double(1e-9);
var Fine:TpvScene3DPlanetVolumeMesher;
    Direction:TpvVector3D;
    ColumnX,ColumnY,OffsetX,OffsetY:TpvInt32;
    U,V,MapX,MapY,BestOutside,Height:TpvDouble;

 // Tries the squares around a corner of the fine grid
 procedure TrySquaresAround(const aCornerKey:TpvUInt32);
 var Candidate:TSquare;
     Squares:TSquareKeys;
     CountSquares,SquareIndex:TpvInt32;
     Outside,StartU,StartV:TpvDouble;
 begin
  CountSquares:=Fine.SquaresAroundCorner(aCornerKey,Squares);
  for SquareIndex:=0 to CountSquares-1 do begin
   Candidate:=Fine.SquareAt(TpvInt32(Squares[SquareIndex] mod TpvUInt32(Fine.fResolution)),
                            TpvInt32(Squares[SquareIndex] div TpvUInt32(Fine.fResolution)));
   if not Candidate.Valid then begin
    continue;
   end;
   // From where the coordinates of the map put the point within the square (the middle for a merged one)
   if Candidate.Merged then begin
    StartU:=0.5;
    StartV:=0.5;
   end else begin
    StartU:=Min(Max(MapX-Candidate.X,0.0),1.0);
    StartV:=Min(Max(MapY-Candidate.Y,0.0),1.0);
   end;
   if not InverseBilinear(Fine.SquareDirections(Candidate),Direction,StartU,StartV,U,V) then begin
    continue;
   end;
   Outside:=Max(Max(-U,U-1.0),Max(Max(-V,V-1.0),0.0));
   if Outside<BestOutside then begin
    BestOutside:=Outside;
    aSquare:=Candidate;
    aU:=Min(Max(U,0.0),1.0);
    aV:=Min(Max(V,0.0),1.0);
    result:=true;
   end;
  end;
 end;

begin
 Fine:=FineMesher;
 Direction:=aPosition.Normalize;
 result:=false;
 aU:=0.0;
 aV:=0.0;
 BestOutside:=Infinity;

 // The squares around the fine corner nearest in the coordinates of the map; where none of them holds the direction
 // (along the folds, whose cells are wider and whose last column is moved, and at the merged squares) also those
 // around the corners within two columns of it
 TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedEncode(Direction,U,V);
 MapX:=U*Fine.fResolution;
 MapY:=V*Fine.fResolution;
 ColumnX:=Round(MapX);
 ColumnY:=Round(MapY);
 TrySquaresAround(Fine.CornerKey(ColumnX,ColumnY));
 if BestOutside>Inside then begin
  for OffsetY:=-Reach to Reach do begin
   for OffsetX:=-Reach to Reach do begin
    if ((OffsetX<>0) or (OffsetY<>0)) and (BestOutside>Inside) then begin
     TrySquaresAround(Fine.CornerKey(ColumnX+OffsetX,ColumnY+OffsetY));
    end;
   end;
  end;
 end;

 // The level
 Height:=(aPosition.Length-fData.BottomRadius)/fData.LevelHeight;
 aLevel:=Min(Max(Floor(Height),0),fData.CountLevels-2);
 aW:=Min(Max(Height-aLevel,0.0),1.0);
end;

procedure TpvScene3DPlanetVolumeMesher.AssignParameters(const aFrom:TpvScene3DPlanetVolumeMesher);
begin
 fSharpFeatures:=aFrom.fSharpFeatures;
 fPhysicsSurface:=aFrom.fPhysicsSurface;
 fCrossingInterpolation:=aFrom.fCrossingInterpolation;
 fFoldSampling:=aFrom.fFoldSampling;
 fSurfaceProjection:=aFrom.fSurfaceProjection;
 fFieldOfParts:=aFrom.fFieldOfParts;
 fCellGradientNormals:=aFrom.fCellGradientNormals;
 fSmoothSheetCosine:=aFrom.fSmoothSheetCosine;
 if fRoot=self then begin
  SetMeshMode(aFrom.fMeshMode);
 end;
end;

// The fine field at a point: trilinear over the fine cell it lies in
function TpvScene3DPlanetVolumeMesher.FieldAt(const aPosition:TpvVector3D):TpvDouble;
var Fine:TpvScene3DPlanetVolumeMesher;
    Square:TSquare;
    U,V,W:TpvDouble;
    Level,CornerIndex,ColumnX,ColumnY:TpvInt32;
    Values:TCellValues;
    Parts:TpvScene3DPlanetVolumeData.TCellParts;
begin
 Fine:=FineMesher;
 if not LocateFine(aPosition,Square,U,V,Level,W) then begin
  result:=0.0;
  exit;
 end;
 if fFieldOfParts then begin
  // The parts of the corners mixed, then composed
  for CornerIndex:=0 to CellCorners-1 do begin
   ColumnX:=TpvInt32(Square.Corners[CornerIndex and 3] mod TpvUInt32(Fine.fResolution));
   ColumnY:=TpvInt32(Square.Corners[CornerIndex and 3] div TpvUInt32(Fine.fResolution));
   fData.GetParts(ColumnX,ColumnY,Level+(CornerIndex shr 2),Parts[CornerIndex]);
  end;
  result:=fData.MixParts(Parts,U,V,W);
  exit;
 end;
 for CornerIndex:=0 to CellCorners-1 do begin
  ColumnX:=TpvInt32(Square.Corners[CornerIndex and 3] mod TpvUInt32(Fine.fResolution));
  ColumnY:=TpvInt32(Square.Corners[CornerIndex and 3] div TpvUInt32(Fine.fResolution));
  Values[CornerIndex]:=fData.GetValue(ColumnX,ColumnY,Level+(CornerIndex shr 2));
 end;
 result:=(((((Values[0]*(1.0-U))+(Values[1]*U))*(1.0-V))+(((Values[2]*(1.0-U))+(Values[3]*U))*V))*(1.0-W))+
         (((((Values[4]*(1.0-U))+(Values[5]*U))*(1.0-V))+(((Values[6]*(1.0-U))+(Values[7]*U))*V))*W);
end;

// The coordinates of both squares of a merged pair, the first with the lower key
procedure TpvScene3DPlanetVolumeMesher.GetMergedPair(const aIndex:TpvInt32;out aFirstX,aFirstY,aSecondX,aSecondY:TpvInt32);
var Pair:PMergedPair;
begin
 Pair:=@fMergedPairs[aIndex];
 aFirstX:=Pair^.FirstX;
 aFirstY:=Pair^.FirstY;
 aSecondX:=Pair^.SecondX;
 aSecondY:=Pair^.SecondY;
end;

// The fine field at a point, as the physical sampling and the projection onto the fine surface see it (for the tests)
function TpvScene3DPlanetVolumeMesher.FineFieldAt(const aPosition:TpvVector3D):TpvDouble;
begin
 result:=FieldAt(aPosition);
end;

// The gradient of the fine field at a point, as the projection onto the fine surface sees it (for the tests)
function TpvScene3DPlanetVolumeMesher.FineFieldGradientAt(const aPosition:TpvVector3D):TpvVector3D;
begin
 result:=ProjectionGradientAt(aPosition);
end;

// The fine cell a point lies in, as the physical sampling locates it (for the queries of the volume outside of the
// meshing): the keys of the fine columns at its four corners (y times the fine resolution plus x, in the order of the
// corners of a square: the second along aU, the third along aV), its coordinates within it, and the fine level under it
// with the share towards the next; false where it lies in none
function TpvScene3DPlanetVolumeMesher.LocateFineCell(const aPosition:TpvVector3D;out aCorners:TSquareCorners;
                                                     out aU,aV:TpvDouble;out aLevel:TpvInt32;out aW:TpvDouble):Boolean;
var Square:TSquare;
begin
 result:=LocateFine(aPosition,Square,aU,aV,aLevel,aW);
 if result then begin
  aCorners:=Square.Corners;
 end else begin
  FillChar(aCorners,SizeOf(TSquareCorners),#0);
 end;
end;

// The gradient of the fine field at a point for the projection onto the fine surface: for the field of the parts the
// exact one in the fine cell the point lies in (FieldPartsGradientInCell), whose central differences would lose the
// slope where large parts cancel each other, taken a hundredth of a level away from the point along a fixed slanted
// direction (ProjectionGradientNudge), so that a point on a face between fine cells (as a point of least error at the
// side of its cell is) takes the slope of the same of them in double and in single precision; else the central
// differences (FieldGradientAt)
function TpvScene3DPlanetVolumeMesher.ProjectionGradientAt(const aPosition:TpvVector3D):TpvVector3D;
begin
 if fFieldOfParts then begin
  result:=FieldPartsGradientInCell(aPosition+(TpvVector3D.Create(ProjectionGradientNudgeX,ProjectionGradientNudgeY,
                                                                  ProjectionGradientNudgeZ)*fData.LevelHeight));
 end else begin
  result:=FieldGradientAt(aPosition);
 end;
end;

// The exact gradient of the fine field of the parts at a point in planet-local space (see FieldOfParts): that of the
// parts mixed in the fine cell the point lies in by its coordinates there (MixPartsGradient), through the derivatives
// of those coordinates by the point. Within the square the coordinates are where the bilinear blend of its corner
// directions B(u, v) points along the point p, B = l * p / |p| with l = B . p / |p|; differentiated and solved by
// Cramer's rule, along the derivatives Bu and Bv of the blend, grad u = l / |p| * (Bv x d) / (Bu . (Bv x d)) and
// grad v = l / |p| * (d x Bu) / (Bu . (Bv x d)) with d = p / |p|; the share towards the next level grows along d by
// one per level height. Zero where the point lies in no fine cell.
function TpvScene3DPlanetVolumeMesher.FieldPartsGradientInCell(const aPosition:TpvVector3D):TpvVector3D;
var Fine:TpvScene3DPlanetVolumeMesher;
    Square:TSquare;
    U,V,W,Distance,Lambda,Determinant:TpvDouble;
    Level,CornerIndex,ColumnX,ColumnY:TpvInt32;
    Parts:TpvScene3DPlanetVolumeData.TCellParts;
    Values:TCellValues;
    Directions:TSquareDirections;
    ByCell,Direction,AlongU,AlongV,Blend,AcrossU,AcrossV:TpvVector3D;
begin
 result:=TpvVector3D.Create(0.0,0.0,0.0);
 Fine:=FineMesher;
 if not LocateFine(aPosition,Square,U,V,Level,W) then begin
  exit;
 end;
 if fFieldOfParts then begin
  for CornerIndex:=0 to CellCorners-1 do begin
   ColumnX:=TpvInt32(Square.Corners[CornerIndex and 3] mod TpvUInt32(Fine.fResolution));
   ColumnY:=TpvInt32(Square.Corners[CornerIndex and 3] div TpvUInt32(Fine.fResolution));
   fData.GetParts(ColumnX,ColumnY,Level+(CornerIndex shr 2),Parts[CornerIndex]);
  end;
  ByCell:=fData.MixPartsGradient(Parts,U,V,W);
 end else begin
  // Without the field of the parts the values of the corners trilinear (as FieldAt has them), their derivatives by
  // the coordinates of the fine cell
  for CornerIndex:=0 to CellCorners-1 do begin
   ColumnX:=TpvInt32(Square.Corners[CornerIndex and 3] mod TpvUInt32(Fine.fResolution));
   ColumnY:=TpvInt32(Square.Corners[CornerIndex and 3] div TpvUInt32(Fine.fResolution));
   Values[CornerIndex]:=fData.GetValue(ColumnX,ColumnY,Level+(CornerIndex shr 2));
  end;
  ByCell:=TpvVector3D.Create(((((Values[1]-Values[0])*(1.0-V))+((Values[3]-Values[2])*V))*(1.0-W))+
                             ((((Values[5]-Values[4])*(1.0-V))+((Values[7]-Values[6])*V))*W),
                             ((((Values[2]-Values[0])*(1.0-U))+((Values[3]-Values[1])*U))*(1.0-W))+
                             ((((Values[6]-Values[4])*(1.0-U))+((Values[7]-Values[5])*U))*W),
                             ((((Values[4]-Values[0])*(1.0-U))+((Values[5]-Values[1])*U))*(1.0-V))+
                             ((((Values[6]-Values[2])*(1.0-U))+((Values[7]-Values[3])*U))*V));
 end;
 Directions:=Fine.SquareDirections(Square);
 Distance:=aPosition.Length;
 Direction:=aPosition*(1.0/Distance);
 AlongU:=((Directions[1]-Directions[0])*(1.0-V))+((Directions[3]-Directions[2])*V);
 AlongV:=((Directions[2]-Directions[0])*(1.0-U))+((Directions[3]-Directions[1])*U);
 Blend:=(((Directions[0]*(1.0-U))+(Directions[1]*U))*(1.0-V))+(((Directions[2]*(1.0-U))+(Directions[3]*U))*V);
 Lambda:=Blend.Dot(Direction);
 AcrossU:=AlongV.Cross(Direction);
 AcrossV:=Direction.Cross(AlongU);
 Determinant:=AlongU.Dot(AcrossU);
 if abs(Determinant)<Double(1e-30) then begin
  exit;
 end;
 result:=(AcrossU*((ByCell.x*Lambda)/(Distance*Determinant)))+
         (AcrossV*((ByCell.y*Lambda)/(Distance*Determinant)))+
         (Direction*(ByCell.z/fData.LevelHeight));
end;

// The gradient of the fine field at a point in planet-local space: central differences a fiftieth of a level to each
// side, the local slope of the fine cell there, and on a face between two fine cells (as the edges of physically
// sampled cells lie) the mean of both
function TpvScene3DPlanetVolumeMesher.FieldGradientAt(const aPosition:TpvVector3D):TpvVector3D;
var Delta:TpvDouble;
begin
 Delta:=fData.LevelHeight*Double(0.02);
 result:=TpvVector3D.Create(FieldAt(aPosition+TpvVector3D.Create(Delta,0.0,0.0))-
                            FieldAt(aPosition-TpvVector3D.Create(Delta,0.0,0.0)),
                            FieldAt(aPosition+TpvVector3D.Create(0.0,Delta,0.0))-
                            FieldAt(aPosition-TpvVector3D.Create(0.0,Delta,0.0)),
                            FieldAt(aPosition+TpvVector3D.Create(0.0,0.0,Delta))-
                            FieldAt(aPosition-TpvVector3D.Create(0.0,0.0,Delta)))*(0.5/Delta);
end;

// The normal at a point: the stored normals trilinear over the fine cell it lies in
function TpvScene3DPlanetVolumeMesher.NormalAt(const aPosition:TpvVector3D):TpvVector3D;
type TCornerNormals=array[0..CellCorners-1] of TpvVector3D;
var Fine:TpvScene3DPlanetVolumeMesher;
    Square:TSquare;
    U,V,W:TpvDouble;
    Level,CornerIndex,ColumnX,ColumnY:TpvInt32;
    Normals:TCornerNormals;
begin
 Fine:=FineMesher;
 if not LocateFine(aPosition,Square,U,V,Level,W) then begin
  result:=aPosition.Normalize;
  exit;
 end;
 for CornerIndex:=0 to CellCorners-1 do begin
  ColumnX:=TpvInt32(Square.Corners[CornerIndex and 3] mod TpvUInt32(Fine.fResolution));
  ColumnY:=TpvInt32(Square.Corners[CornerIndex and 3] div TpvUInt32(Fine.fResolution));
  Normals[CornerIndex]:=SampleNormal(ColumnX,ColumnY,Level+(CornerIndex shr 2));
 end;
 result:=(((((Normals[0]*(1.0-U))+(Normals[1]*U))*(1.0-V))+(((Normals[2]*(1.0-U))+(Normals[3]*U))*V))*(1.0-W))+
         (((((Normals[4]*(1.0-U))+(Normals[5]*U))*(1.0-V))+(((Normals[6]*(1.0-U))+(Normals[7]*U))*V))*W);
 if result.Length>Double(1e-12) then begin
  result:=result.Normalize;
 end else begin
  result:=aPosition.Normalize;
 end;
end;

// A point of a cell moved onto the surface of the fine field: Newton steps along its gradient, each at most a fine
// level long and halved until the field gets closer to zero, all together at most as far as the cell is wide (its
// longest diagonal), so that the point does not jump onto a sheet of the surface that belongs to other cells
function TpvScene3DPlanetVolumeMesher.ProjectOntoFineSurface(const aCell:PCell;const aPosition:TpvVector3D):TpvVector3D;
const Steps=12;
      Halvings=6;
var StepIndex,Halving:TpvInt32;
    Gradient,Shift,Candidate:TpvVector3D;
    Value,CandidateValue,Length,Limit:TpvDouble;
begin
 // How far the point may move: the longest diagonal of the cell
 Limit:=Max(Max((CellMap(aCell,1.0,1.0,1.0)-CellMap(aCell,0.0,0.0,0.0)).Length,
                (CellMap(aCell,0.0,1.0,1.0)-CellMap(aCell,1.0,0.0,0.0)).Length),
            Max((CellMap(aCell,1.0,0.0,1.0)-CellMap(aCell,0.0,1.0,0.0)).Length,
                (CellMap(aCell,1.0,1.0,0.0)-CellMap(aCell,0.0,0.0,1.0)).Length));

 result:=aPosition;
 Value:=FieldAt(result);
 for StepIndex:=1 to Steps do begin
  if abs(Value)<Double(1e-7) then begin
   break;
  end;

  // The Newton step, at most a fine level long
  Gradient:=ProjectionGradientAt(result);
  if Gradient.SquaredLength<Double(1e-20) then begin
   break;
  end;
  Shift:=Gradient*(-(Value/Gradient.SquaredLength));
  Length:=Shift.Length;
  if Length>fData.LevelHeight then begin
   Shift:=Shift*(fData.LevelHeight/Length);
  end;

  // Halved until the field gets closer to zero, and within the reach of the start
  Halving:=0;
  repeat
   Candidate:=result+Shift;
   CandidateValue:=FieldAt(Candidate);
   if (abs(CandidateValue)<abs(Value)) and ((Candidate-aPosition).Length<=Limit) then begin
    break;
   end;
   Shift:=Shift*0.5;
   inc(Halving);
  until Halving>Halvings;
  if Halving>Halvings then begin
   break;
  end;
  result:=Candidate;
  Value:=CandidateValue;
 end;
end;

// The direction of a corner by its canonical coordinates: where its fine sample lies. With the sampling from the
// corners alone (for comparisons) the direction a grid of this resolution of its own would give it, which on a
// coarser grid moves its last column and row half of one of its columns inwards, away from their fine samples.
function TpvScene3DPlanetVolumeMesher.CornerDirectionAt(const aCanonicalX,aCanonicalY:TpvInt32):TpvVector3D;
begin
 if (fStep>1) and (fFoldSampling=TFoldSampling.Physical) then begin
  result:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(aCanonicalX*fStep,aCanonicalY*fStep,fFineResolution);
 end else begin
  result:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(aCanonicalX,aCanonicalY,fResolution);
 end;
end;

// The value of the field at a corner and a level of the grid: its fine sample, the same for every cell that has the
// corner
function TpvScene3DPlanetVolumeMesher.CornerValue(const aCornerKey:TpvUInt32;const aLevel:TpvInt32):TpvDouble;
begin
 result:=fData.GetValue(TpvInt32(aCornerKey mod TpvUInt32(fResolution))*fStep,
                        TpvInt32(aCornerKey div TpvUInt32(fResolution))*fStep,
                        aLevel*fStep);
end;

// The coordinates of a corner of a square on the grid as seen from the first of its parts that has it, unwrapped
procedure TpvScene3DPlanetVolumeMesher.CornerCoordinates(const aSquare:TSquare;const aCorner:TpvInt32;
                                                         out aX,aY:TpvInt32);
var PartIndex,Index:TpvInt32;
begin
 for PartIndex:=0 to aSquare.CountParts-1 do begin
  Index:=aSquare.PartCorners[PartIndex][aCorner];
  if Index>=0 then begin
   aX:=aSquare.PartsX[PartIndex]+(Index and 1);
   aY:=aSquare.PartsY[PartIndex]+(Index shr 1);
   exit;
  end;
 end;
 aX:=aSquare.X;
 aY:=aSquare.Y;
end;

// The coordinates of both corners of a side of a square on the grid as seen from the part that has both, unwrapped,
// and the lowest corner of that part
procedure TpvScene3DPlanetVolumeMesher.SideCoordinates(const aSquare:TSquare;const aCornerA,aCornerB:TpvInt32;
                                                       out aAX,aAY,aBX,aBY,aPartX,aPartY:TpvInt32);
var PartIndex,IndexA,IndexB:TpvInt32;
begin
 for PartIndex:=0 to aSquare.CountParts-1 do begin
  IndexA:=aSquare.PartCorners[PartIndex][aCornerA];
  IndexB:=aSquare.PartCorners[PartIndex][aCornerB];
  if (IndexA>=0) and (IndexB>=0) then begin
   aPartX:=aSquare.PartsX[PartIndex];
   aPartY:=aSquare.PartsY[PartIndex];
   aAX:=aPartX+(IndexA and 1);
   aAY:=aPartY+(IndexA shr 1);
   aBX:=aPartX+(IndexB and 1);
   aBY:=aPartY+(IndexB shr 1);
   exit;
  end;
 end;
 aPartX:=aSquare.X;
 aPartY:=aSquare.Y;
 CornerCoordinates(aSquare,aCornerA,aAX,aAY);
 CornerCoordinates(aSquare,aCornerB,aBX,aBY);
end;

// The fine columns that a physically sampled square covers: every fine column around its corners whose direction lies
// within the square or less than a fine column outside of it (in its own coordinates), so that no column whose
// samples reach into its cells is missed
procedure TpvScene3DPlanetVolumeMesher.PhysicalColumns(const aSquare:TSquare;
                                                       var aColumnsX,aColumnsY:TColumnCoordinates;
                                                       var aCount:TpvInt32);
var Directions:TSquareDirections;
    CornerIndex,CenterX,CenterY,OffsetX,OffsetY,ColumnX,ColumnY,Index,Reach:TpvInt32;
    U,V,StartU,StartV,Margin:TpvDouble;
    Known:Boolean;
begin
 Directions:=SquareDirections(aSquare);
 // Less than a fine column outside: a column exactly a fine column outside lies on the lattice right at a margin of a
 // whole column, where the rounding of the GPU and of the CPU decide each its own way; the margin a 64th of a column
 // short of it, off the lattice, as on the GPU (squareCandidateColumn)
 //Margin:=1.0/fStep;
 Margin:=(63.0/64.0)/fStep;
 Reach:=(fStep*2)+1;
 for CornerIndex:=0 to SquareCorners-1 do begin
  fData.NearestColumn(Directions[CornerIndex],CenterX,CenterY);
  for OffsetY:=-Reach to Reach do begin
   for OffsetX:=-Reach to Reach do begin
    CanonicalFineColumn(CenterX+OffsetX,CenterY+OffsetY,ColumnX,ColumnY);
    if aSquare.Merged then begin
     StartU:=0.5;
     StartV:=0.5;
    end else begin
     StartU:=Min(Max((ColumnX/fStep)-aSquare.X,0.0),1.0);
     StartV:=Min(Max((ColumnY/fStep)-aSquare.Y,0.0),1.0);
    end;
    if (not InverseBilinear(Directions,fData.ColumnDirection(ColumnX,ColumnY),StartU,StartV,U,V)) or
       (U<(-Margin)) or (U>(1.0+Margin)) or (V<(-Margin)) or (V>(1.0+Margin)) then begin
     continue;
    end;
    Known:=false;
    for Index:=0 to aCount-1 do begin
     if (aColumnsX[Index]=ColumnX) and (aColumnsY[Index]=ColumnY) then begin
      Known:=true;
      break;
     end;
    end;
    if not Known then begin
     if length(aColumnsX)<=aCount then begin
      SetLength(aColumnsX,(aCount*2)+16);
      SetLength(aColumnsY,(aCount*2)+16);
     end;
     aColumnsX[aCount]:=ColumnX;
     aColumnsY[aCount]:=ColumnY;
     inc(aCount);
    end;
   end;
  end;
 end;
end;

// The canonical coordinates and the key of a corner of the coarse grid: wrapped into the map, and of the two corners
// (0, y) and (0, Resolution - y), or (x, 0) and (Resolution - x, 0), which the fold along the edges u = 0 and v = 0 of
// the map brings together, the one with the smaller coordinate. They lie at the same place, except for the pair next
// to the pole, of which one is moved by half a column along the fold with the last row (or column) of the map; the
// grid has a gap of no area there, closed by taking both as one corner.
function TpvScene3DPlanetVolumeMesher.CanonicalCorner(const aX,aY:TpvInt32;
                                                      out aCanonicalX,aCanonicalY:TpvInt32):TpvUInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fResolution,aCanonicalX,aCanonicalY);
 if (aCanonicalX=0) and (aCanonicalY>(fResolution-aCanonicalY)) then begin
  aCanonicalY:=fResolution-aCanonicalY;
 end else if (aCanonicalY=0) and (aCanonicalX>(fResolution-aCanonicalX)) then begin
  aCanonicalX:=fResolution-aCanonicalX;
 end;
 result:=(TpvUInt32(aCanonicalY)*TpvUInt32(fResolution))+TpvUInt32(aCanonicalX);
end;

// The key of the corner at coarse coordinates, which may lie outside of the map
function TpvScene3DPlanetVolumeMesher.CornerKey(const aX,aY:TpvInt32):TpvUInt32;
var CanonicalX,CanonicalY:TpvInt32;
begin
 result:=CanonicalCorner(aX,aY,CanonicalX,CanonicalY);
end;

// The coordinates within [0, Resolution] on both axes under which a corner can be reached, as a lowest corner of a
// square or as one of its other corners
function TpvScene3DPlanetVolumeMesher.CornerAliases(const aKey:TpvUInt32;out aAliasesX,aAliasesY:TCoordinates):TpvInt32;
const CountCandidates=6;
type TCandidates=array[0..CountCandidates-1] of TpvInt32;
var CandidatesX,CandidatesY:TCandidates;
    CornerX,CornerY,IndexX,IndexY,Other,X,Y:TpvInt32;
    Known:Boolean;
begin
 aAliasesX:=nil;
 aAliasesY:=nil;
 SetLength(aAliasesX,16);
 SetLength(aAliasesY,16);
 result:=0;
 CornerX:=TpvInt32(aKey mod TpvUInt32(fResolution));
 CornerY:=TpvInt32(aKey div TpvUInt32(fResolution));
 CandidatesX[0]:=CornerX;
 CandidatesX[1]:=fResolution-CornerX;
 CandidatesX[2]:=fResolution-1-CornerX;
 CandidatesX[3]:=fResolution;
 CandidatesX[4]:=0;
 CandidatesX[5]:=fResolution-1;
 CandidatesY[0]:=CornerY;
 CandidatesY[1]:=fResolution-CornerY;
 CandidatesY[2]:=fResolution-1-CornerY;
 CandidatesY[3]:=fResolution;
 CandidatesY[4]:=0;
 CandidatesY[5]:=fResolution-1;
 for IndexY:=0 to CountCandidates-1 do begin
  Y:=CandidatesY[IndexY];
  if (Y<0) or (Y>fResolution) then begin
   continue;
  end;
  for IndexX:=0 to CountCandidates-1 do begin
   X:=CandidatesX[IndexX];
   if (X<0) or (X>fResolution) or (CornerKey(X,Y)<>aKey) then begin
    continue;
   end;
   Known:=false;
   for Other:=0 to result-1 do begin
    if (aAliasesX[Other]=X) and (aAliasesY[Other]=Y) then begin
     Known:=true;
     break;
    end;
   end;
   if not Known then begin
    if length(aAliasesX)<=result then begin
     SetLength(aAliasesX,(result*2)+16);
     SetLength(aAliasesY,(result*2)+16);
    end;
    aAliasesX[result]:=X;
    aAliasesY[result]:=Y;
    inc(result);
   end;
  end;
 end;
end;

// The direction of a corner of the grid at coordinates that may lie outside of the map (see CornerDirectionAt)
function TpvScene3DPlanetVolumeMesher.CornerDirection(const aX,aY:TpvInt32):TpvVector3D;
var CanonicalX,CanonicalY:TpvInt32;
begin
 CanonicalCorner(aX,aY,CanonicalX,CanonicalY);
 result:=CornerDirectionAt(CanonicalX,CanonicalY);
end;

// The canonical fine column of fine column coordinates: wrapped into the map, and of the two columns the fold along
// the edges u = 0 and v = 0 brings together the one with the smaller coordinate, as for the corners
procedure TpvScene3DPlanetVolumeMesher.CanonicalFineColumn(const aX,aY:TpvInt32;out aColumnX,aColumnY:TpvInt32);
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fFineResolution,aColumnX,aColumnY);
 if (aColumnX=0) and (aColumnY>(fFineResolution-aColumnY)) then begin
  aColumnY:=fFineResolution-aColumnY;
 end else if (aColumnY=0) and (aColumnX>(fFineResolution-aColumnX)) then begin
  aColumnX:=fFineResolution-aColumnX;
 end;
end;

// The square with its lowest corner at coarse coordinates within the map: the square two squares of the grid are
// merged into for either of them, else the square of the grid itself
function TpvScene3DPlanetVolumeMesher.SquareAt(const aX,aY:TpvInt32):TSquare;
var Index:TpvInt32;
    Pair:PMergedPair;
begin
 result:=PlainSquareAt(aX,aY);
 if result.Valid then begin
  for Index:=0 to fCountMergedPairs-1 do begin
   Pair:=@fMergedPairs[Index];
   if ((Pair^.FirstX=result.X) and (Pair^.FirstY=result.Y)) or
      ((Pair^.SecondX=result.X) and (Pair^.SecondY=result.Y)) then begin
    result:=MergedSquare(Pair^);
    exit;
   end;
  end;
 end;
end;

// The square of the grid with its lowest corner at coarse coordinates within the map: invalid where its corners fall
// together (the middle of a folded edge of the map), and of the two coordinates of a square that exists twice along a
// folded edge the one with the smaller row (or column) as the canonical one
function TpvScene3DPlanetVolumeMesher.PlainSquareAt(const aX,aY:TpvInt32):TSquare;

 // The four corner keys of a square at coordinates within the map
 procedure CornersOf(const aSquareX,aSquareY:TpvInt32;out aCorners:TSquareCorners);
 begin
  aCorners[0]:=CornerKey(aSquareX,aSquareY);
  aCorners[1]:=CornerKey(aSquareX+1,aSquareY);
  aCorners[2]:=CornerKey(aSquareX,aSquareY+1);
  aCorners[3]:=CornerKey(aSquareX+1,aSquareY+1);
 end;

 // Whether two squares have the same corners, in any order
 function SameCorners(const aA,aB:TSquareCorners):Boolean;
 var Index,Other:TpvInt32;
     Found:Boolean;
 begin
  result:=true;
  for Index:=0 to SquareCorners-1 do begin
   Found:=false;
   for Other:=0 to SquareCorners-1 do begin
    if aA[Index]=aB[Other] then begin
     Found:=true;
     break;
    end;
   end;
   if not Found then begin
    result:=false;
    exit;
   end;
  end;
 end;

var Corners,PartnerCorners:TSquareCorners;
    PartnerX,PartnerY,Index,Other:TpvInt32;
begin
 result.Valid:=false;
 result.X:=aX;
 result.Y:=aY;
 result.Key:=0;
 result.Merged:=false;
 result.Physical:=false;
 result.CountParts:=0;
 if (aX<0) or (aY<0) or (aX>=fResolution) or (aY>=fResolution) then begin
  exit;
 end;
 CornersOf(aX,aY,Corners);

 // Degenerate where two corners fall together
 for Index:=0 to 2 do begin
  for Other:=Index+1 to 3 do begin
   if Corners[Index]=Corners[Other] then begin
    exit;
   end;
  end;
 end;

 // The partner along a folded edge, if it has the same corners and is the canonical one
 if aX=(fResolution-1) then begin
  PartnerX:=fResolution-1;
  PartnerY:=fResolution-2-aY;
  if (PartnerY>=0) and (PartnerY<aY) then begin
   CornersOf(PartnerX,PartnerY,PartnerCorners);
   if SameCorners(Corners,PartnerCorners) then begin
    result:=PlainSquareAt(PartnerX,PartnerY);
    exit;
   end;
  end;
 end;
 if aY=(fResolution-1) then begin
  PartnerX:=fResolution-2-aX;
  PartnerY:=fResolution-1;
  if (PartnerX>=0) and (PartnerX<aX) then begin
   CornersOf(PartnerX,PartnerY,PartnerCorners);
   if SameCorners(Corners,PartnerCorners) then begin
    result:=PlainSquareAt(PartnerX,PartnerY);
    exit;
   end;
  end;
 end;

 result.Valid:=true;
 result.Key:=(TpvUInt32(aY)*TpvUInt32(fResolution))+TpvUInt32(aX);
 result.Corners:=Corners;

 // A single part; on a coarser grid sampled physically where it has a corner on the last column or row (the squares
 // along the folds, which are wider than the step, and their neighbors, whose corners lie elsewhere with the
 // sampling from the corners alone)
 result.CountParts:=1;
 result.PartsX[0]:=aX;
 result.PartsY[0]:=aY;
 for Index:=0 to SquareCorners-1 do begin
  result.PartCorners[0][Index]:=Index;
  result.PartCorners[1][Index]:=-1;
  if (fStep>1) and
     (((Corners[Index] mod TpvUInt32(fResolution))=TpvUInt32(fResolution-1)) or
      ((Corners[Index] div TpvUInt32(fResolution))=TpvUInt32(fResolution-1))) then begin
   result.Physical:=true;
  end;
 end;
end;

// The canonical squares that have a corner at the corner of a key. A corner two squares or more away from every edge
// of the map has itself as its only alias and the four plain squares around it (none of which has a corner on an edge,
// where the folds of the map and the partners along them are), unless one of them is merged: those four directly, in
// the order of the general way.
function TpvScene3DPlanetVolumeMesher.SquaresAroundCorner(const aKey:TpvUInt32;out aSquares:TSquareKeys):TpvInt32;
var AliasesX,AliasesY:TCoordinates;
    CountAliases,AliasIndex,OffsetX,OffsetY,Other,CornerX,CornerY,SquareX,SquareY:TpvInt32;
    Square:TSquare;
    Known,Plain:Boolean;
    Pair:PMergedPair;
begin
 aSquares:=nil;
 result:=0;
 CornerX:=TpvInt32(aKey mod TpvUInt32(fResolution));
 CornerY:=TpvInt32(aKey div TpvUInt32(fResolution));
 if (CornerX>=2) and (CornerY>=2) and (CornerX<=(fResolution-3)) and (CornerY<=(fResolution-3)) then begin
  Plain:=true;
  for Other:=0 to fCountMergedPairs-1 do begin
   Pair:=@fMergedPairs[Other];
   if ((Pair^.FirstX>=(CornerX-1)) and (Pair^.FirstX<=CornerX) and (Pair^.FirstY>=(CornerY-1)) and (Pair^.FirstY<=CornerY)) or
      ((Pair^.SecondX>=(CornerX-1)) and (Pair^.SecondX<=CornerX) and (Pair^.SecondY>=(CornerY-1)) and (Pair^.SecondY<=CornerY)) then begin
    Plain:=false;
    break;
   end;
  end;
  if Plain then begin
   SetLength(aSquares,4);
   for OffsetY:=0 to 1 do begin
    for OffsetX:=0 to 1 do begin
     SquareX:=CornerX-OffsetX;
     SquareY:=CornerY-OffsetY;
     aSquares[result]:=(TpvUInt32(SquareY)*TpvUInt32(fResolution))+TpvUInt32(SquareX);
     inc(result);
    end;
   end;
   exit;
  end;
 end;
 CountAliases:=CornerAliases(aKey,AliasesX,AliasesY);
 for AliasIndex:=0 to CountAliases-1 do begin
  for OffsetY:=0 to 1 do begin
   for OffsetX:=0 to 1 do begin
    Square:=SquareAt(AliasesX[AliasIndex]-OffsetX,AliasesY[AliasIndex]-OffsetY);
    if not Square.Valid then begin
     continue;
    end;
    Known:=false;
    for Other:=0 to result-1 do begin
     if aSquares[Other]=Square.Key then begin
      Known:=true;
      break;
     end;
    end;
    if not Known then begin
     if length(aSquares)<=result then begin
      SetLength(aSquares,(result*2)+16);
     end;
     aSquares[result]:=Square.Key;
     inc(result);
    end;
   end;
  end;
 end;
end;

// The value of the bare height map at a sample, with the same rules at the lowest and the highest level as the
// composed value
function TpvScene3DPlanetVolumeMesher.PlainValue(const aColumnX,aColumnY,aLevel:TpvInt32):TpvDouble;
begin
 if aLevel<=0 then begin
  result:=-1.0;
 end else if aLevel>=(fData.CountLevels-1) then begin
  result:=1.0;
 end else begin
  result:=Min(Max(fData.LevelRadius(aLevel)-fData.GetComposeHeight(aColumnX,aColumnY,aLevel),
                  -TpvScene3DPlanetVolumeData.GroundRange),
              TpvScene3DPlanetVolumeData.GroundRange);
  if abs(result)<TpvScene3DPlanetVolumeData.MinimumValue then begin
   result:=TpvScene3DPlanetVolumeData.MinimumValue;
  end;
 end;
end;

// Whether the field of a sample differs from the bare height map by more than EditThreshold, decided as the square
// pass of the GPU decides it (specialSample), bit for bit: a field that differs by its correction alone (no carve, no
// fill, and neither the composed nor the bare value so near zero that the rule against zero moves it) by the count of
// its stored units, more than EditThresholdSamples, as the difference in meters may round to either side of the
// threshold when the correction is exactly that; every other field by the composed value worked out step by step in
// single precision as there, with the smooth maximum without a division (whose precision a GPU need not keep).
// aByCorrection tells which of both decided, aDifference the difference in meters it went by (the correction alone,
// or the composed value less the bare one, both in single precision; zero on the lowest and the highest level).
function TpvScene3DPlanetVolumeMesher.SampleSpecial(const aColumnX,aColumnY,aLevel:TpvInt32;out aByCorrection:Boolean;out aDifference:TpvFloat):Boolean;
var Sample:TpvScene3DPlanetVolumeData.TSample;
    Radius,Ground,Distance,Value,Plain,Difference,Scale,Range,Minimum,Field:TpvFloat;

 // The larger of both, rounded off where they are less than the blend apart, as specialSmoothMaximum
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
   // Times the reciprocal of four times the blend (0.2), 1.25 exactly in single precision
   h:=h*h;
   h:=h*TpvFloat(1.25);
   result:=result+h;
  end;
 end;

begin
 if (aLevel<=0) or (aLevel>=(fData.CountLevels-1)) then begin
  // Always earth and always air, as the bare height map has them
  aByCorrection:=false;
  aDifference:=0.0;
  result:=false;
  exit;
 end;
 fData.GetSample(aColumnX,aColumnY,aLevel,Sample);
 Scale:=TpvFloat(0.00025);
 Range:=TpvFloat(TpvScene3DPlanetVolumeData.GroundRange);
 Minimum:=TpvFloat(TpvScene3DPlanetVolumeData.MinimumValue);
 Radius:=aLevel;
 Radius:=Radius*TpvFloat(fData.LevelHeight);
 Radius:=TpvFloat(fData.BottomRadius)+Radius;
 Ground:=fData.GetComposeHeight(aColumnX,aColumnY,aLevel);
 Distance:=Radius-Ground;
 // A stored fine height can put the sample on the other side of the bare physics surface.
 // In this case the sheet may not collapse to a ring, even on a page with no local correction.
 if fPhysicsSurface then begin
  Plain:=Radius-TpvFloat(fData.ColumnHeight(aColumnX,aColumnY));
  if (Distance<=-Minimum)<>(Plain<=-Minimum) then begin
   aByCorrection:=false;
   aDifference:=Distance-Plain;
   result:=true;
   exit;
  end;
 end;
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
  // The correction alone
  aByCorrection:=true;
  aDifference:=Field;
  result:=abs(TpvInt32(Sample.Delta))>EditThresholdSamples;
 end else begin
  if abs(Value)<Minimum then begin
   Value:=Minimum;
  end;
  Plain:=Distance;
  if abs(Plain)<Minimum then begin
   Plain:=Minimum;
  end;
  Difference:=Value-Plain;
  aByCorrection:=false;
  aDifference:=Difference;
  result:=abs(Difference)>TpvFloat(EditThreshold);
 end;
end;

// The cached state of a square
function TpvScene3DPlanetVolumeMesher.SquareStateOf(const aSquare:TSquare):PSquareState;
var Index:TpvInt32;
begin
 Index:=fSquareTable.Find(aSquare.Key);
 if Index<0 then begin
  Index:=fCountSquareStates;
  if length(fSquareStates)<=fCountSquareStates then begin
   SetLength(fSquareStates,(fCountSquareStates*2)+16);
  end;
  inc(fCountSquareStates);
  fSquareTable.Add(aSquare.Key,Index);
  FillChar(fSquareStates[Index],SizeOf(TSquareState),#0);
 end;
 result:=@fSquareStates[Index];
end;

// The fine columns whose grounds give the band of a square: for a physically sampled square every fine column it
// covers, else the fine columns of each of its parts from their lowest corners on; and its four corners. Their count.
function TpvScene3DPlanetVolumeMesher.BandColumns(const aSquare:TSquare;out aColumnsX,aColumnsY:TColumnCoordinates):TpvInt32;
var OffsetX,OffsetY,CornerIndex,PartIndex,CornerX,CornerY:TpvInt32;
begin
 aColumnsX:=nil;
 aColumnsY:=nil;
 SetLength(aColumnsX,(((fStep*fStep)+4)*MaximumSquareParts)+16);
 SetLength(aColumnsY,(((fStep*fStep)+4)*MaximumSquareParts)+16);
 result:=0;
 if aSquare.Physical and (fFoldSampling=TFoldSampling.Physical) then begin
  PhysicalColumns(aSquare,aColumnsX,aColumnsY,result);
 end else begin
  for PartIndex:=0 to aSquare.CountParts-1 do begin
   for OffsetY:=0 to fStep-1 do begin
    for OffsetX:=0 to fStep-1 do begin
     TpvScene3DPlanetVolumeData.WrapColumn((aSquare.PartsX[PartIndex]*fStep)+OffsetX,
                                          (aSquare.PartsY[PartIndex]*fStep)+OffsetY,
                                          fFineResolution,
                                          aColumnsX[result],aColumnsY[result]);
     inc(result);
    end;
   end;
  end;
 end;
 for CornerIndex:=0 to SquareCorners-1 do begin
  CornerX:=TpvInt32(aSquare.Corners[CornerIndex] mod TpvUInt32(fResolution));
  CornerY:=TpvInt32(aSquare.Corners[CornerIndex] div TpvUInt32(fResolution));
  if length(aColumnsX)<=result then begin
   SetLength(aColumnsX,(result*2)+16);
   SetLength(aColumnsY,(result*2)+16);
  end;
  aColumnsX[result]:=CornerX*fStep;
  aColumnsY[result]:=CornerY*fStep;
  inc(result);
 end;
end;

// The band of a square in fine levels: from one level under the lowest ground of its columns to two levels over the
// highest (the cell with the crossing of the bare height map and one more on each side), and whether the composed
// field differs from the bare height map anywhere within it
procedure TpvScene3DPlanetVolumeMesher.ComputeBand(const aSquare:TSquare;const aState:PSquareState);
var ColumnsX,ColumnsY:TColumnCoordinates;
    CountColumns,Index,ColumnX,ColumnY,Level,Ground:TpvInt32;
    ByCorrection:Boolean;
    Difference:TpvFloat;
begin
 CountColumns:=BandColumns(aSquare,ColumnsX,ColumnsY);

 // The band from the grounds of all these columns
 aState^.BandLow:=High(TpvInt32);
 aState^.BandHigh:=Low(TpvInt32);
 for Index:=0 to CountColumns-1 do begin
  Ground:=Floor((fData.ColumnHeight(ColumnsX[Index],ColumnsY[Index])-fData.BottomRadius)/fData.LevelHeight);
  aState^.BandLow:=Min(aState^.BandLow,Ground-1);
  aState^.BandHigh:=Max(aState^.BandHigh,Ground+2);
 end;
 aState^.BandLow:=Min(Max(aState^.BandLow,0),fData.CountLevels-1);
 aState^.BandHigh:=Min(Max(aState^.BandHigh,0),fData.CountLevels-1);

 // Special where the field differs from the bare height map within the band
 aState^.Special:=false;
 for Index:=0 to CountColumns-1 do begin
  ColumnX:=ColumnsX[Index];
  ColumnY:=ColumnsY[Index];
  for Level:=aState^.BandLow to aState^.BandHigh do begin
   //if abs(fData.GetValue(ColumnX,ColumnY,Level)-PlainValue(ColumnX,ColumnY,Level))>EditThreshold then begin
   if SampleSpecial(ColumnX,ColumnY,Level,ByCorrection,Difference) then begin
    aState^.Special:=true;
    break;
   end;
  end;
  if aState^.Special then begin
   break;
  end;
 end;
 aState^.BandKnown:=true;
end;

// The band of a square in fine levels; false for a square that does not exist
function TpvScene3DPlanetVolumeMesher.SquareBand(const aX,aY:TpvInt32;out aLow,aHigh:TpvInt32):Boolean;
var Square:TSquare;
    State:PSquareState;
begin
 Square:=SquareAt(aX,aY);
 result:=Square.Valid;
 if not result then begin
  aLow:=0;
  aHigh:=-1;
  exit;
 end;
 State:=SquareStateOf(Square);
 if not State^.BandKnown then begin
  ComputeBand(Square,State);
 end;
 aLow:=State^.BandLow;
 aHigh:=State^.BandHigh;
end;

// Whether the composed field of a square differs from the bare height map within its band
function TpvScene3DPlanetVolumeMesher.SquareSpecial(const aX,aY:TpvInt32):Boolean;
var Square:TSquare;
    State:PSquareState;
begin
 Square:=SquareAt(aX,aY);
 if not Square.Valid then begin
  result:=false;
  exit;
 end;
 State:=SquareStateOf(Square);
 if not State^.BandKnown then begin
  ComputeBand(Square,State);
 end;
 result:=State^.Special;
end;

// Whether a square is cut out of the surface: special itself, or sharing a corner with a special square
function TpvScene3DPlanetVolumeMesher.SquareCut(const aX,aY:TpvInt32):Boolean;
var Square,Other:TSquare;
    State:PSquareState;
    Neighbors:TSquareKeys;
    CornerIndex,CountNeighbors,NeighborIndex:TpvInt32;
    Inside:Boolean;
begin
 Square:=SquareAt(aX,aY);
 if not Square.Valid then begin
  result:=false;
  exit;
 end;
 State:=SquareStateOf(Square);
 if State^.InsideKnown then begin
  result:=State^.Inside;
 end else begin
  // Worked out in a local, as the state can move while the other squares are looked at
  Inside:=SquareSpecial(Square.X,Square.Y);
  CornerIndex:=0;
  while (not Inside) and (CornerIndex<4) do begin
   CountNeighbors:=SquaresAroundCorner(Square.Corners[CornerIndex],Neighbors);
   for NeighborIndex:=0 to CountNeighbors-1 do begin
    Other:=SquareAt(TpvInt32(Neighbors[NeighborIndex] mod TpvUInt32(fResolution)),
                    TpvInt32(Neighbors[NeighborIndex] div TpvUInt32(fResolution)));
    if SquareSpecial(Other.X,Other.Y) then begin
     Inside:=true;
     break;
    end;
   end;
   inc(CornerIndex);
  end;
  State:=SquareStateOf(Square);
  State^.Inside:=Inside;
  State^.InsideKnown:=true;
  result:=Inside;
 end;
end;

// Whether the square of the grid at coordinates within the map is cut, as the cut of the surface takes it: the square
// that falls together in the middle of a folded edge of the map (no area) goes to its neighbor within the map, whose
// side towards it runs over the fold (SurfaceSidePath)
function TpvScene3DPlanetVolumeMesher.VolumeSquareCutForSurface(const aX,aY:TpvInt32):Boolean;
var X,Y:TpvInt32;
begin
 X:=aX;
 Y:=aY;
 if (X=(fResolution-1)) and ((Y*2)=(fResolution-2)) then begin
  dec(X);
 end else if (Y=(fResolution-1)) and ((X*2)=(fResolution-2)) then begin
  dec(Y);
 end;
 result:=SquareCut(X,Y);
end;

// Whether the square of the surface with its lowest corner at coordinates within the map is cut, the reference of the
// cut of the drawn surface: where the square of the grid it lies in is cut. A square of the surface in the last column
// (or row) of the map is there twice, with the same corners (the second at the row mirrored over the fold), and lies
// over the fold between two squares of the grid where both grids differ in parity; it is cut where the square of the
// grid of either of its coordinates is (the side of a cut square runs around it, see SurfaceSidePath).
function TpvScene3DPlanetVolumeMesher.SurfaceSquareCut(const aX,aY:TpvInt32):Boolean;
var Last:TpvInt32;
begin
 Last:=fSurfaceResolution-1;
 result:=VolumeSquareCutForSurface(Min(aX div fSurfaceSub,fResolution-1),Min(aY div fSurfaceSub,fResolution-1));
 if (not result) and (aX=Last) and (aY<>Last) then begin
  result:=VolumeSquareCutForSurface(fResolution-1,Min((Last-1-aY) div fSurfaceSub,fResolution-1));
 end;
 if (not result) and (aY=Last) and (aX<>Last) then begin
  result:=VolumeSquareCutForSurface(Min((Last-1-aX) div fSurfaceSub,fResolution-1),fResolution-1);
 end;
end;

// Whether a side over the fold of the last column (aTransposed: row) changes the cut of the triangle of the surface in
// the square at aK along and aJ across that fold (its column and row, transposed its row and column) with its right
// angle at the corner (aCornerK, aCornerJ) of its square, an odd number of times (FoldFlips): every side counts whose
// square of the band is cut and whose neighbor across the side is not
function TpvScene3DPlanetVolumeMesher.FoldFlipped(const aK,aJ,aCornerK,aCornerJ:TpvInt32;const aTransposed:Boolean):Boolean;
var Inside,Along,Index,Row,Square,Neighbor:TpvInt32;
    Flip:PFoldFlip;

 // Whether the square of the band at its row (transposed: column) is cut, as the cut of the surface takes it
 function BandCut(const aSquare:TpvInt32):Boolean;
 begin
  if aTransposed then begin
   result:=VolumeSquareCutForSurface(aSquare,fResolution-1);
  end else begin
   result:=VolumeSquareCutForSurface(fResolution-1,aSquare);
  end;
 end;

begin
 result:=false;
 Inside:=fSurfaceResolution-fSurfaceSub;
 Along:=aK-Inside;
 if Along<0 then begin
  exit;
 end;
 // The side through the middle of the folded edge runs straight along the line of its inside corner (SurfaceSidePath):
 // the squares of the surface between that line and the fold in the rows before the middle lie on the side of the last
 // square of the band before the middle, and take its cut alone rather than the cut of the square next to the middle
 // within the map (VolumeSquareCutForSurface), those of the band (cut by either of their coordinates, SurfaceSquareCut)
 // included
 if (aJ>=((fSurfaceResolution shr 1)-fSurfaceSub)) and (aJ<(fSurfaceResolution shr 1)) then begin
  if Along<=(fSurfaceSub-2) then begin
   if BandCut((fResolution shr 1)-2)<>BandCut((fResolution shr 1)-1) then begin
    result:=true;
   end;
  end else if BandCut((fResolution shr 1)-1) and not BandCut((fResolution shr 1)-2) then begin
   result:=true;
  end;
 end;
 for Index:=FoldFlipFirst[fFoldPathIndex] to (FoldFlipFirst[fFoldPathIndex]+FoldFlipCount[fFoldPathIndex])-1 do begin
  Flip:=@FoldFlips[Index];
  if (Flip^.Along<>Along) or (Flip^.CornerAlong<>aCornerK) or (Flip^.CornerAcross<>aCornerJ) then begin
   continue;
  end;
  case Flip^.Kind of
   0:begin
    // The north side of the square below: the row of its inside corner is SurfaceSub times the next row
    Row:=aJ-Flip^.Across;
   end;
   1:begin
    // The same side beyond the fold: its corner there lies at SurfaceResolution - SurfaceSub - that row
    Row:=(Inside+Flip^.Across)-aJ;
   end;
   else begin
    // The south side of the square above: the row of its inside corner is SurfaceSub times its row
    Row:=(aJ-Flip^.Across)+fSurfaceSub;
   end;
  end;
  if (Row<fSurfaceSub) or ((Row mod fSurfaceSub)<>0) then begin
   continue;
  end;
  if Flip^.Kind=2 then begin
   Square:=(Row div fSurfaceSub)-1;
   Neighbor:=Square-1;
  end else begin
   Square:=(Row div fSurfaceSub)-1;
   Neighbor:=Square+1;
  end;
  // The canonical squares of the band, which lie before the middle of the folded edge, the side through the middle
  // aside (see above)
  if (Square<0) or (Neighbor<0) or ((Square*2)>=(fResolution-2)) or ((Flip^.Kind<>2) and ((Square*2)=(fResolution-4))) then begin
   continue;
  end;
  if BandCut(Square) and not BandCut(Neighbor) then begin
   result:=not result;
  end;
 end;
end;

{ TpvScene3DPlanetVolumeCut }

// Whether a fine square is set in the mask, by its coordinates within the map; the fine squares of the square of the
// meshing grid that falls together in the middle of a folded edge stand for the square next to it within the map
function TpvScene3DPlanetVolumeCut.Fine(const aFineX,aFineY:TpvInt32):Boolean;
var FineX,FineY,Resolution:TpvInt32;
    Bit:TpvInt64;
begin
 FineX:=aFineX;
 FineY:=aFineY;
 Resolution:=FineResolution div Step;
 if ((FineX div Step)=(Resolution-1)) and (((FineY div Step)*2)=(Resolution-2)) then begin
  dec(FineX,Step);
 end else if ((FineY div Step)=(Resolution-1)) and (((FineX div Step)*2)=(Resolution-2)) then begin
  dec(FineY,Step);
 end;
 Bit:=(TpvInt64(FineY)*FineResolution)+FineX;
 result:=((Bit shr 5)<length(Mask)) and (((Mask[Bit shr 5] shr (Bit and 31)) and 1)<>0);
end;

// Whether a square of the surface is cut, by its lowest corner within the map, a square in the last column (row) by
// either of its two coordinates (SurfaceSquareCut)
function TpvScene3DPlanetVolumeCut.Square(const aX,aY:TpvInt32):Boolean;
var Last:TpvInt64;
begin
 Last:=SurfaceResolution-1;
 result:=Fine((TpvInt64(aX)*FineResolution) div SurfaceResolution,(TpvInt64(aY)*FineResolution) div SurfaceResolution);
 if (not result) and (aX=Last) and (aY<>Last) then begin
  result:=Fine((Last*FineResolution) div SurfaceResolution,(((Last-1)-aY)*FineResolution) div SurfaceResolution);
 end;
 if (not result) and (aY=Last) and (aX<>Last) then begin
  result:=Fine((((Last-1)-aX)*FineResolution) div SurfaceResolution,(Last*FineResolution) div SurfaceResolution);
 end;
end;

// Whether the square of the band of the last column (transposed: row) of the meshing grid at its row (column) is cut
function TpvScene3DPlanetVolumeCut.Band(const aSquare:TpvInt32;const aTransposed:Boolean):Boolean;
begin
 if aTransposed then begin
  result:=Fine(aSquare*Step,FineResolution-Step);
 end else begin
  result:=Fine(FineResolution-Step,aSquare*Step);
 end;
end;

// Whether the sides over the fold change the cut of a triangle an odd number of times (FoldFlipped of the mesher)
function TpvScene3DPlanetVolumeCut.FoldFlipped(const aK,aJ,aCornerK,aCornerJ:TpvInt32;const aTransposed:Boolean):Boolean;
var SurfaceSub,PathIndex,Inside,Along,Index,Row,SquareRow,Neighbor,Resolution:TpvInt32;
    Flip:PFoldFlip;
begin
 result:=false;
 Resolution:=FineResolution div Step;
 SurfaceSub:=Max(1,SurfaceResolution div Resolution);
 case SurfaceSub of
  2:begin
   PathIndex:=1;
  end;
  4:begin
   PathIndex:=2;
  end;
  else begin
   PathIndex:=0;
  end;
 end;
 Inside:=SurfaceResolution-SurfaceSub;
 Along:=aK-Inside;
 if Along<0 then begin
  exit;
 end;
 if (aJ>=((SurfaceResolution shr 1)-SurfaceSub)) and (aJ<(SurfaceResolution shr 1)) then begin
  if Along<=(SurfaceSub-2) then begin
   if Band((Resolution shr 1)-2,aTransposed)<>Band((Resolution shr 1)-1,aTransposed) then begin
    result:=true;
   end;
  end else if Band((Resolution shr 1)-1,aTransposed) and not Band((Resolution shr 1)-2,aTransposed) then begin
   result:=true;
  end;
 end;
 for Index:=FoldFlipFirst[PathIndex] to (FoldFlipFirst[PathIndex]+FoldFlipCount[PathIndex])-1 do begin
  Flip:=@FoldFlips[Index];
  if (Flip^.Along<>Along) or (Flip^.CornerAlong<>aCornerK) or (Flip^.CornerAcross<>aCornerJ) then begin
   continue;
  end;
  case Flip^.Kind of
   0:begin
    Row:=aJ-Flip^.Across;
   end;
   1:begin
    Row:=(Inside+Flip^.Across)-aJ;
   end;
   else begin
    Row:=(aJ-Flip^.Across)+SurfaceSub;
   end;
  end;
  if (Row<SurfaceSub) or ((Row mod SurfaceSub)<>0) then begin
   continue;
  end;
  SquareRow:=(Row div SurfaceSub)-1;
  if Flip^.Kind=2 then begin
   Neighbor:=SquareRow-1;
  end else begin
   Neighbor:=SquareRow+1;
  end;
  if (Neighbor<0) or ((SquareRow*2)>=(Resolution-2)) or ((Flip^.Kind<>2) and ((SquareRow*2)=(Resolution-4))) then begin
   continue;
  end;
  if Band(SquareRow,aTransposed) and not Band(Neighbor,aTransposed) then begin
   result:=not result;
  end;
 end;
end;

// Whether a triangle of the surface is cut, aSecond the second of its square (SurfaceTriangleCut of the mesher)
function TpvScene3DPlanetVolumeCut.Triangle(const aX,aY:TpvInt32;const aSecond:Boolean):Boolean;
var CornerX,CornerY:TpvInt32;
begin
 if TpvScene3DPlanetSurfaceGrid.SquareDiagonal(aX,aY,1,SurfaceResolution) then begin
  if aSecond then begin
   CornerX:=0;
   CornerY:=1;
  end else begin
   CornerX:=1;
   CornerY:=0;
  end;
 end else begin
  if aSecond then begin
   CornerX:=1;
   CornerY:=1;
  end else begin
   CornerX:=0;
   CornerY:=0;
  end;
 end;
 result:=Square(aX,aY);
 if FoldFlipped(aX,aY,CornerX,CornerY,false) then begin
  result:=not result;
 end;
 if FoldFlipped(aY,aX,CornerY,CornerX,true) then begin
  result:=not result;
 end;
end;

// Whether a tile of the surface has a cut at all (planetVolumeCutTile): a cut fine square of its own, or in the last
// column (row) of tiles a cut square of the band in its rows or in its rows mirrored over the fold, two squares of the
// meshing grid beyond them on both sides
function TpvScene3DPlanetVolumeCut.Tile(const aTileIndex,aTileResolution,aTileMapResolution:TpvInt32):Boolean;
var TileX,TileY,Axis,Along,Across,Low,High,SquareRow,Resolution,SurfaceSub:TpvInt32;
begin
 if (length(TileCutCounts)=0) or (length(Mask)=0) then begin
  result:=false;
  exit;
 end;
 if (aTileIndex<length(TileCutCounts)) and (TileCutCounts[aTileIndex]<>0) then begin
  result:=true;
  exit;
 end;
 result:=false;
 TileX:=aTileIndex mod aTileMapResolution;
 TileY:=aTileIndex div aTileMapResolution;
 Resolution:=FineResolution div Step;
 SurfaceSub:=Max(1,SurfaceResolution div Resolution);
 for Axis:=0 to 1 do begin
  if Axis=0 then begin
   Along:=TileX;
   Across:=TileY;
  end else begin
   Along:=TileY;
   Across:=TileX;
  end;
  if Along<>(aTileMapResolution-1) then begin
   continue;
  end;
  Low:=((Across*aTileResolution) div SurfaceSub)-2;
  High:=((((Across+1)*aTileResolution)-1) div SurfaceSub)+2;
  for SquareRow:=Max(Low,0) to Min(High,Resolution-1) do begin
   if Band(SquareRow,Axis<>0) or
      ((((Resolution-2)-SquareRow)>=0) and Band((Resolution-2)-SquareRow,Axis<>0)) then begin
    result:=true;
    exit;
   end;
  end;
 end;
end;

// Whether the triangle of the surface in the square at coordinates within the map is cut, aSecond its second triangle
// (SurfaceGrid): the square cut (SurfaceSquareCut), unless the ways of the sides over the folds (FoldPathsAbove,
// FoldPathsBelow) run through it on its other side (FoldFlipped)
function TpvScene3DPlanetVolumeMesher.SurfaceTriangleCut(const aX,aY:TpvInt32;const aSecond:Boolean):Boolean;
var CornerX,CornerY:TpvInt32;
begin
 // The corner of the triangle at its right angle
 if TpvScene3DPlanetSurfaceGrid.SquareDiagonal(aX,aY,1,fSurfaceResolution) then begin
  if aSecond then begin
   CornerX:=0;
   CornerY:=1;
  end else begin
   CornerX:=1;
   CornerY:=0;
  end;
 end else begin
  if aSecond then begin
   CornerX:=1;
   CornerY:=1;
  end else begin
   CornerX:=0;
   CornerY:=0;
  end;
 end;
 result:=SurfaceSquareCut(aX,aY);
 if FoldFlipped(aX,aY,CornerX,CornerY,false) then begin
  result:=not result;
 end;
 if FoldFlipped(aY,aX,CornerY,CornerX,true) then begin
  result:=not result;
 end;
end;

// The corners of the edges of a cell (corner = x + 2y + 4z; edges 0 to 3 along x, 4 to 7 along y, 8 to 11 along z)
// and the edges of its faces (x = 0, x = 1, y = 0, y = 1, z = 0, z = 1)
const EdgeCorners:TpvScene3DPlanetVolumeMesher.TEdgeCorners=((0,1),(2,3),(4,5),(6,7),
                                                            (0,2),(1,3),(4,6),(5,7),
                                                            (0,4),(1,5),(2,6),(3,7));
      FaceEdges:TpvScene3DPlanetVolumeMesher.TFaceEdges=((4,6,8,10),(5,7,9,11),(0,2,8,9),(1,3,10,11),(0,1,4,5),
                                                         (2,3,6,7));

// The blocks along each horizontal axis
function TpvScene3DPlanetVolumeMesher.BlocksPerAxis:TpvInt32;
begin
 result:=(fResolution+(BlockCells-1)) div BlockCells;
end;

// The layers of blocks
function TpvScene3DPlanetVolumeMesher.BlockLayers:TpvInt32;
begin
 result:=(fCountCells+(BlockCells-1)) div BlockCells;
end;

// All layers a ground crossing or ring of this block column can occupy. A page may cut an entire
// square, from its lowest to its highest ground, however far the edit is from either end. The
// block that owns a crossing has the crossed edge among its own edges. Include its last corners,
// the interpolation footprint of the physics grid and the padding of ComputeBand and BandCells.
// At folds and before the first height readback use the full range.
procedure TpvScene3DPlanetVolumeMesher.GroundBlocks(const aBlockX,aBlockY,aPhysicsResolution:TpvInt32;
                                                   const aRanges:TpvVector4DynamicArray;out aFirst,aLast:TpvInt32);
var Pitch,LastX,LastY,X,Y,Index,Span:TpvInt32;
    Bounds:TpvVector4;
    Lowest,Highest:TpvDouble;
begin
 aFirst:=0;
 aLast:=BlockLayers-1;
 Pitch:=(aPhysicsResolution div fData.TileMapResolution) div 2;
 if (Pitch<1) or (length(aRanges)<>sqr(Pitch*fData.TileMapResolution)) or
    (aBlockX<=0) or (aBlockY<=0) or (aBlockX>=(BlocksPerAxis-1)) or (aBlockY>=(BlocksPerAxis-1)) then begin
  exit;
 end;
 Span:=BlockCells*aPhysicsResolution;
 LastX:=((((aBlockX+1)*Span) div fResolution)+1) div 2;
 LastY:=((((aBlockY+1)*Span) div fResolution)+1) div 2;
 if (LastX>=(aPhysicsResolution div 2)) or (LastY>=(aPhysicsResolution div 2)) then begin
  exit;
 end;
 Lowest:=fData.TopRadius;
 Highest:=fData.BottomRadius;
 for Y:=(aBlockY*Span) div (2*fResolution) to LastY do begin
  for X:=(aBlockX*Span) div (2*fResolution) to LastX do begin
   Index:=((((Y div Pitch)*fData.TileMapResolution)+(X div Pitch))*Pitch*Pitch)+((Y mod Pitch)*Pitch)+(X mod Pitch);
   Bounds:=aRanges[Index];
   if (Bounds.w<>1.0) or (Bounds.y<Bounds.x) then begin
    exit;
   end;
   Lowest:=Min(Lowest,TpvDouble(Bounds.x));
   Highest:=Max(Highest,TpvDouble(Bounds.y));
  end;
 end;
 // The ring starts at ceil((ground-1)/step)-1. Allow one further fine level for rounding.
 aFirst:=Max(0,Min(aLast,(Floor((Lowest-fData.BottomRadius)/fData.LevelHeight)-2-fStep) div (BlockCells*fStep)));
 aLast:=Max(aFirst,Min(aLast,(Floor((Highest-fData.BottomRadius)/fData.LevelHeight)+3) div (BlockCells*fStep)));
end;

// The band of a square in cells: the cells that overlap its band of fine levels
function TpvScene3DPlanetVolumeMesher.BandCells(const aSquare:TSquare;out aLow,aHigh:TpvInt32):Boolean;
var State:PSquareState;
begin
 State:=SquareStateOf(aSquare);
 if not State^.BandKnown then begin
  ComputeBand(aSquare,State);
  State:=SquareStateOf(aSquare);
 end;
 aLow:=Min(Max(((State^.BandLow+(fStep-1)) div fStep)-1,0),fCountCells-1);
 aHigh:=Min(Max(State^.BandHigh div fStep,0),fCountCells-1);
 result:=aLow<=aHigh;
end;

// The key of a sample: a corner key and a layer of corners
function TpvScene3DPlanetVolumeMesher.SampleKey(const aCornerKey:TpvUInt32;const aLevel:TpvInt32):TpvUInt64;
begin
 result:=(TpvUInt64(aCornerKey) shl 10) or TpvUInt64(aLevel);
end;

// The planet-local position of a sample of the grid
function TpvScene3DPlanetVolumeMesher.SamplePosition(const aSample:TpvUInt64):TpvVector3D;
var CornerKey:TpvUInt32;
begin
 CornerKey:=TpvUInt32(aSample shr 10);
 result:=CornerDirectionAt(TpvInt32(CornerKey mod TpvUInt32(fResolution)),
                           TpvInt32(CornerKey div TpvUInt32(fResolution)))*
         fData.LevelRadius(TpvInt32(aSample and $3ff)*fStep);
end;

// The normal of the field at a fine sample: the stored one of its page, else from the gradient as the normal pass of
// the strokes would store it
function TpvScene3DPlanetVolumeMesher.SampleNormal(const aColumnX,aColumnY,aLevel:TpvInt32):TpvVector3D;
var ColumnX,ColumnY,Level:TpvInt32;
    Page:TpvScene3DPlanetVolumeData.PPage;
begin
 CanonicalFineColumn(aColumnX,aColumnY,ColumnX,ColumnY);
 Level:=Min(Max(aLevel,0),fData.CountLevels-1);
 Page:=fData.FindPage(ColumnX shr TpvScene3DPlanetVolumeData.PageShift,
                      ColumnY shr TpvScene3DPlanetVolumeData.PageShift,
                      Level shr TpvScene3DPlanetVolumeData.PageShift);
 if assigned(Page) then begin
  result:=TpvScene3DPlanetVolumeData.DecodeNormal(Page^.Normals[TpvScene3DPlanetVolumeData.SampleIndex(
           ColumnX and TpvScene3DPlanetVolumeData.PageMask,
           ColumnY and TpvScene3DPlanetVolumeData.PageMask,
           Level and TpvScene3DPlanetVolumeData.PageMask)]);
 end else begin
  result:=fData.GetGradient(ColumnX,ColumnY,Level);
  if result.Length>Double(1e-12) then begin
   result:=result.Normalize;
  end else begin
   result:=fData.ColumnDirection(ColumnX,ColumnY);
  end;
 end;
end;

// The key of a cell: its square and its layer
function TpvScene3DPlanetVolumeMesher.CellKey(const aSquare:TSquare;const aZ:TpvInt32):TpvUInt64;
begin
 result:=(TpvUInt64(aSquare.Key) shl 10) or TpvUInt64(aZ);
end;

// The cell of a canonical square and a layer, with the values of its corners, cached for the block
function TpvScene3DPlanetVolumeMesher.CellAt(const aSquare:TSquare;const aZ:TpvInt32):PCell;
var Key:TpvUInt64;
    Index,CornerIndex:TpvInt32;
    CornerKey:TpvUInt32;
begin
 Key:=CellKey(aSquare,aZ);
 Index:=fCellTable.Find(Key);
 if Index<0 then begin
  Index:=fCountCellEntries;
  if length(fCellChunks)<=(Index shr 12) then begin
   SetLength(fCellChunks,((Index shr 12)*2)+16);
  end;
  if not assigned(fCellChunks[Index shr 12]) then begin
   fCellChunks[Index shr 12]:=TCellChunk.Create;
  end;
  inc(fCountCellEntries);
  fCellTable.Add(Key,Index);
  result:=fCellChunks[Index shr 12].Cell(Index and 4095);
  result^.Key:=Key;
  result^.Square:=aSquare;
  result^.Z:=aZ;
  result^.Computed:=false;
  result^.PhysicsCrossings:=0;
  result^.Physical:=aSquare.Physical and (fFoldSampling=TFoldSampling.Physical);
  for CornerIndex:=0 to CellCorners-1 do begin
   CornerKey:=aSquare.Corners[CornerIndex and 3];
   result^.Samples[CornerIndex]:=SampleKey(CornerKey,aZ+(CornerIndex shr 2));
   result^.Values[CornerIndex]:=CornerValue(CornerKey,aZ+(CornerIndex shr 2));
   if fFieldOfParts then begin
    fData.GetParts(TpvInt32(CornerKey mod TpvUInt32(fResolution))*fStep,
                   TpvInt32(CornerKey div TpvUInt32(fResolution))*fStep,
                   (aZ+(CornerIndex shr 2))*fStep,
                   result^.Parts[CornerIndex]);
   end;
  end;
  result^.Directions:=SquareDirections(aSquare);
  result^.RadiusBelow:=fData.LevelRadius(aZ*fStep);
  result^.RadiusAbove:=fData.LevelRadius((aZ+1)*fStep);
  result^.DoubleFace:=DoubleFaceOf(result^.Values);
  for CornerIndex:=0 to CellEdges-1 do begin
   result^.EdgeVertices[CornerIndex]:=-1;
  end;
 end else begin
  result:=fCellChunks[Index shr 12].Cell(Index and 4095);
 end;
end;

// The planet-local position of a point of a cell given in its cell coordinates in [0, 1]: the direction bilinear
// over the directions of its four corners, the radius linear between its two layers
function TpvScene3DPlanetVolumeMesher.CellMap(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
var Direction:TpvVector3D;
begin
 Direction:=(((aCell^.Directions[0]*(1.0-aX))+(aCell^.Directions[1]*aX))*(1.0-aY))+
            (((aCell^.Directions[2]*(1.0-aX))+(aCell^.Directions[3]*aX))*aY);
 result:=Direction.Normalize*((aCell^.RadiusBelow*(1.0-aZ))+(aCell^.RadiusAbove*aZ));
end;

// The normal at a point of a cell: the stored normals trilinear in the fine cell around it (for a physically sampled
// cell the one the point lies in), or over the corners of the cell where the fine samples of a coarse cell would
// cross a fold of the map, and for a square along a fold or a merged one that is not sampled physically
function TpvScene3DPlanetVolumeMesher.CellNormal(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
type TCornerNormals=array[0..CellCorners-1] of TpvVector3D;
var Normals:TCornerNormals;
    FineX,FineY,FineZ:TpvDouble;
    CellX,CellY,CellZ,OriginX,OriginY,OriginZ,CornerIndex,ColumnX,ColumnY,CornerX,CornerY:TpvInt32;
    Inside:Boolean;
begin
 // Physically: the stored normals over the fine cell the point lies in
 if aCell^.Physical then begin
  result:=NormalAt(CellMap(aCell,aX,aY,aZ));
  exit;
 end;

 OriginX:=aCell^.Square.X*fStep;
 OriginY:=aCell^.Square.Y*fStep;
 OriginZ:=aCell^.Z*fStep;
 FineX:=aX*fStep;
 FineY:=aY*fStep;
 FineZ:=aZ*fStep;
 CellX:=Min(Max(Floor(FineX),0),fStep-1);
 CellY:=Min(Max(Floor(FineY),0),fStep-1);
 CellZ:=Min(Max(Floor(FineZ),0),fStep-1);
 FineX:=FineX-CellX;
 FineY:=FineY-CellY;
 FineZ:=FineZ-CellZ;
 Inside:=(not aCell^.Square.Physical) and
         ((fStep=1) or (((OriginX+CellX+1)<fFineResolution) and ((OriginY+CellY+1)<fFineResolution)));
 for CornerIndex:=0 to CellCorners-1 do begin
  if Inside and (fStep>1) then begin
   Normals[CornerIndex]:=SampleNormal(OriginX+CellX+(CornerIndex and 1),
                                      OriginY+CellY+((CornerIndex shr 1) and 1),
                                      OriginZ+CellZ+(CornerIndex shr 2));
  end else begin
   CornerX:=TpvInt32(aCell^.Square.Corners[CornerIndex and 3] mod TpvUInt32(fResolution));
   CornerY:=TpvInt32(aCell^.Square.Corners[CornerIndex and 3] div TpvUInt32(fResolution));
   ColumnX:=CornerX*fStep;
   ColumnY:=CornerY*fStep;
   Normals[CornerIndex]:=SampleNormal(ColumnX,ColumnY,(aCell^.Z+(CornerIndex shr 2))*fStep);
  end;
 end;
 if not (Inside and (fStep>1)) then begin
  FineX:=aX;
  FineY:=aY;
  FineZ:=aZ;
 end;
 result:=(((((Normals[0]*(1.0-FineX))+(Normals[1]*FineX))*(1.0-FineY))+
           (((Normals[2]*(1.0-FineX))+(Normals[3]*FineX))*FineY))*(1.0-FineZ))+
         (((((Normals[4]*(1.0-FineX))+(Normals[5]*FineX))*(1.0-FineY))+
           (((Normals[6]*(1.0-FineX))+(Normals[7]*FineX))*FineY))*FineZ);
 if result.Length>Double(1e-12) then begin
  result:=result.Normalize;
 end else begin
  result:=CellMap(aCell,aX,aY,aZ).Normalize;
 end;
end;

// The field at a point of a cell that is not sampled physically, given in its cell coordinates (which may lie a little
// outside of [0, 1]): trilinear over the fine samples around it, or over the corners of the cell (clamped to it) where
// those fine samples would cross a fold of the map, and for a square along a fold or a merged one
function TpvScene3DPlanetVolumeMesher.CellField(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvDouble;
var FineX,FineY,FineZ,WeightX,WeightY,WeightZ:TpvDouble;
    CellX,CellY,CellZ,ColumnX,ColumnY,CornerIndex:TpvInt32;
    Values:TCellValues;
    Parts:TpvScene3DPlanetVolumeData.TCellParts;
begin
 // The fine cell around the point
 FineX:=((aCell^.Square.X+aX)*fStep);
 FineY:=((aCell^.Square.Y+aY)*fStep);
 FineZ:=((aCell^.Z+aZ)*fStep);
 CellX:=Floor(FineX);
 CellY:=Floor(FineY);
 CellZ:=Floor(FineZ);

 // Its samples where it lies within the map without crossing a fold, else the corners of the cell (with the parts of
 // them mixed and composed, see FieldOfParts)
 if (not aCell^.Square.Physical) and
    (CellX>=0) and (CellY>=0) and ((CellX+1)<fFineResolution) and ((CellY+1)<fFineResolution) and
    ((fStep>1) or (((aCell^.Square.X+1)<fResolution) and ((aCell^.Square.Y+1)<fResolution))) then begin
  WeightX:=FineX-CellX;
  WeightY:=FineY-CellY;
  WeightZ:=FineZ-CellZ;
  for CornerIndex:=0 to CellCorners-1 do begin
   CanonicalFineColumn(CellX+(CornerIndex and 1),CellY+((CornerIndex shr 1) and 1),ColumnX,ColumnY);
   if fFieldOfParts then begin
    fData.GetParts(ColumnX,ColumnY,CellZ+(CornerIndex shr 2),Parts[CornerIndex]);
   end else begin
    Values[CornerIndex]:=fData.GetValue(ColumnX,ColumnY,CellZ+(CornerIndex shr 2));
   end;
  end;
 end else begin
  WeightX:=Min(Max(aX,0.0),1.0);
  WeightY:=Min(Max(aY,0.0),1.0);
  WeightZ:=Min(Max(aZ,0.0),1.0);
  Values:=aCell^.Values;
  Parts:=aCell^.Parts;
 end;
 if fFieldOfParts then begin
  result:=fData.MixParts(Parts,WeightX,WeightY,WeightZ);
  exit;
 end;

 // Trilinear between them
 result:=(((((Values[0]*(1.0-WeightX))+(Values[1]*WeightX))*(1.0-WeightY))+
           (((Values[2]*(1.0-WeightX))+(Values[3]*WeightX))*WeightY))*(1.0-WeightZ))+
         (((((Values[4]*(1.0-WeightX))+(Values[5]*WeightX))*(1.0-WeightY))+
           (((Values[6]*(1.0-WeightX))+(Values[7]*WeightX))*WeightY))*WeightZ);
end;

// The gradient of the field of the parts at a point of a cell in its cell coordinates (see FieldOfParts): exact, from
// the parts of the fine cell around the point (MixPartsGradient), and where the point lies on a face between two fine
// cells the mean of both, as the central differences of the field give it in the limit; where the field of the cell
// comes from its corners (see CellField) from those
function TpvScene3DPlanetVolumeMesher.CellPartsGradient(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
var FineX,FineY,FineZ,WeightX,WeightY,WeightZ:TpvDouble;
    CellX,CellY,CellZ:TpvInt32;
 // The gradient of the field of the parts in the fine cell with its lowest corner at aCellX, aCellY, aCellZ
 function FineGradient(const aCellX,aCellY,aCellZ:TpvInt32;const aU,aV,aW:TpvDouble):TpvVector3D;
 var CornerIndex,ColumnX,ColumnY:TpvInt32;
     Parts:TpvScene3DPlanetVolumeData.TCellParts;
 begin
  for CornerIndex:=0 to CellCorners-1 do begin
   CanonicalFineColumn(aCellX+(CornerIndex and 1),aCellY+((CornerIndex shr 1) and 1),ColumnX,ColumnY);
   fData.GetParts(ColumnX,ColumnY,aCellZ+(CornerIndex shr 2),Parts[CornerIndex]);
  end;
  result:=fData.MixPartsGradient(Parts,aU,aV,aW);
 end;
begin
 // The fine cell around the point
 FineX:=((aCell^.Square.X+aX)*fStep);
 FineY:=((aCell^.Square.Y+aY)*fStep);
 FineZ:=((aCell^.Z+aZ)*fStep);
 CellX:=Floor(FineX);
 CellY:=Floor(FineY);
 CellZ:=Floor(FineZ);

 // Within the map without crossing a fold its samples, as CellField takes them, else the corners of the cell
 if (not aCell^.Square.Physical) and
    (CellX>=0) and (CellY>=0) and ((CellX+1)<fFineResolution) and ((CellY+1)<fFineResolution) and
    ((fStep>1) or (((aCell^.Square.X+1)<fResolution) and ((aCell^.Square.Y+1)<fResolution))) then begin
  WeightX:=FineX-CellX;
  WeightY:=FineY-CellY;
  WeightZ:=FineZ-CellZ;
  result:=FineGradient(CellX,CellY,CellZ,WeightX,WeightY,WeightZ);
  if (WeightX=0.0) and (CellX>0) then begin
   result.x:=(result.x+FineGradient(CellX-1,CellY,CellZ,1.0,WeightY,WeightZ).x)*0.5;
  end;
  if (WeightY=0.0) and (CellY>0) then begin
   result.y:=(result.y+FineGradient(CellX,CellY-1,CellZ,WeightX,1.0,WeightZ).y)*0.5;
  end;
  if (WeightZ=0.0) and (CellZ>0) then begin
   result.z:=(result.z+FineGradient(CellX,CellY,CellZ-1,WeightX,WeightY,1.0).z)*0.5;
  end;
  result:=result*fStep;
 end else begin
  result:=fData.MixPartsGradient(aCell^.Parts,Min(Max(aX,0.0),1.0),Min(Max(aY,0.0),1.0),Min(Max(aZ,0.0),1.0));
 end;
end;

// The gradient of the field at a point of a cell in its cell coordinates: the local slope of the trilinear field there
// (central differences a fiftieth of a fine cell to each side), so that at a crossing near a sharp edge it is the
// slope of the face the crossing lies on, not a mean over both faces as wider differences between the samples give;
// for the field of the parts that slope exactly (CellPartsGradient)
function TpvScene3DPlanetVolumeMesher.CellGradient(const aCell:PCell;const aX,aY,aZ:TpvDouble):TpvVector3D;
var Delta:TpvDouble;
    Gradient,AlongX,AlongY,AlongZ:TpvVector3D;
begin
 if aCell^.Physical then begin
  // Physically: the gradient of the fine field in planet-local space, turned into the cell coordinates by the
  // derivative of the map of the cell there
  Gradient:=FieldGradientAt(CellMap(aCell,aX,aY,aZ));
  Delta:=Double(1e-3);
  AlongX:=(CellMap(aCell,aX+Delta,aY,aZ)-CellMap(aCell,aX-Delta,aY,aZ))*(0.5/Delta);
  AlongY:=(CellMap(aCell,aX,aY+Delta,aZ)-CellMap(aCell,aX,aY-Delta,aZ))*(0.5/Delta);
  AlongZ:=(CellMap(aCell,aX,aY,aZ+Delta)-CellMap(aCell,aX,aY,aZ-Delta))*(0.5/Delta);
  result:=TpvVector3D.Create(Gradient.Dot(AlongX),Gradient.Dot(AlongY),Gradient.Dot(AlongZ));
 end else if fFieldOfParts then begin
  result:=CellPartsGradient(aCell,aX,aY,aZ);
 end else begin
  Delta:=Double(0.02)/fStep;
  result:=TpvVector3D.Create(CellField(aCell,aX+Delta,aY,aZ)-CellField(aCell,aX-Delta,aY,aZ),
                             CellField(aCell,aX,aY+Delta,aZ)-CellField(aCell,aX,aY-Delta,aZ),
                             CellField(aCell,aX,aY,aZ+Delta)-CellField(aCell,aX,aY,aZ-Delta))*(0.5/Delta);
 end;
end;

// The crossing of the field along an edge of a cell, from its first corner (aT = 0) to its second (aT = 1): on the
// values along the edge (the fine samples on it, or for a physically sampled cell the fine field at points along it)
// the first stretch with a change of sign, and on it the root of the field of the parts (see FieldOfParts), else on
// the interpolation of the crossings through its two values and the one before and after, by Newton steps from the
// linear estimate. Which edges are crossed the signs of the samples alone decide, so that the mesh stays closed; where
// the field of the parts crosses zero twice between two samples of the same sign (a feature thinner than a cell), the
// edge stays uncrossed as before.
procedure TpvScene3DPlanetVolumeMesher.EdgeCrossing(const aCell:PCell;const aEdge:TpvInt32;out aT:TpvDouble);
type TFineSamples=array of TpvInt32;
     TFineValues=array of TpvDouble;
const PartsBisections=20;
var CornerA,CornerB,DeltaX,DeltaY,DeltaZ,StartX,StartY,StartZ,Count,Index,Stretch:TpvInt32;
    Before,First,Second,After,TangentFirst,TangentSecond,Linear,Fraction,Value,Slope,Best:TpvDouble;
    Lower,Upper,LowerValue:TpvDouble;
    FirstParts,SecondParts:TpvScene3DPlanetVolumeData.TParts;
    ColumnsX,ColumnsY,Levels:TFineSamples;
    PhysicalValues:TFineValues;
    From,Along,Point:TpvVector3D;
    Fine:Boolean;

 // The fine column of a corner of the cell
 procedure CornerColumn(const aCorner:TpvInt32;out aColumnX,aColumnY:TpvInt32);
 var CornerKey:TpvUInt32;
 begin
  CornerKey:=aCell^.Square.Corners[aCorner and 3];
  aColumnX:=TpvInt32(CornerKey mod TpvUInt32(fResolution))*fStep;
  aColumnY:=TpvInt32(CornerKey div TpvUInt32(fResolution))*fStep;
 end;

 // The value at a step along the line of the edge (0 at the first corner, Count at the second), continued beyond
 // both corners within the volume: on the grid of the cells itself (step 1) over the folds of the map as well, on a
 // coarser grid where that stays within the map; else extrapolated linearly from the two nearest samples
 function ValueAt(const aIndex:TpvInt32):TpvDouble;
 var X,Y:TpvInt32;
 begin
  if aCell^.Physical then begin
   result:=PhysicalValues[aIndex+1];
  end else if (aIndex>=0) and (aIndex<=Count) then begin
   result:=fData.GetValue(ColumnsX[aIndex],ColumnsY[aIndex],Levels[aIndex]);
  end else if Fine and
              ((StartZ+(aIndex*DeltaZ))>=0) and ((StartZ+(aIndex*DeltaZ))<fData.CountLevels) and
              ((fStep=1) or
               (((StartX+(aIndex*DeltaX))>=0) and ((StartX+(aIndex*DeltaX))<fFineResolution) and
                ((StartY+(aIndex*DeltaY))>=0) and ((StartY+(aIndex*DeltaY))<fFineResolution))) then begin
   CanonicalFineColumn(StartX+(aIndex*DeltaX),StartY+(aIndex*DeltaY),X,Y);
   result:=fData.GetValue(X,Y,StartZ+(aIndex*DeltaZ));
  end else if aIndex<0 then begin
   result:=(2.0*ValueAt(0))-ValueAt(1);
  end else begin
   result:=(2.0*ValueAt(Count))-ValueAt(Count-1);
  end;
 end;

 // The cubic of the stretch at aT: Hermite between its two values with the tangents of the interpolation
 function Cubic(const aT:TpvDouble):TpvDouble;
 var Square,Cube:TpvDouble;
 begin
  Square:=sqr(aT);
  Cube:=Square*aT;
  result:=(First*(((2.0*Cube)-(3.0*Square))+1.0))+
          (TangentFirst*((Cube-(2.0*Square))+aT))+
          (Second*((3.0*Square)-(2.0*Cube)))+
          (TangentSecond*(Cube-Square));
 end;

 // The slope of the cubic at aT
 function CubicSlope(const aT:TpvDouble):TpvDouble;
 var Square:TpvDouble;
 begin
  Square:=sqr(aT);
  result:=(First*((6.0*Square)-(6.0*aT)))+
          (TangentFirst*(((3.0*Square)-(4.0*aT))+1.0))+
          (Second*((6.0*aT)-(6.0*Square)))+
          (TangentSecond*((3.0*Square)-(2.0*aT)));
 end;

 // The tangent at a sample between the slopes to its two neighbors: their mean (Catmull-Rom), or their harmonic mean
 // where both have the same sign and zero else (monotone, Fritsch and Butland), which does not overshoot at a kink
 function Tangent(const aSlopeBefore,aSlopeAfter:TpvDouble):TpvDouble;
 begin
  if fCrossingInterpolation=TCrossingInterpolation.CatmullRom then begin
   result:=(aSlopeBefore+aSlopeAfter)*0.5;
  end else if (aSlopeBefore*aSlopeAfter)>0.0 then begin
   result:=(2.0*aSlopeBefore*aSlopeAfter)/(aSlopeBefore+aSlopeAfter);
  end else begin
   result:=0.0;
  end;
 end;

begin
 CornerA:=EdgeCorners[aEdge][0];
 CornerB:=EdgeCorners[aEdge][1];
 DeltaX:=(CornerB and 1)-(CornerA and 1);
 DeltaY:=((CornerB shr 1) and 1)-((CornerA shr 1) and 1);
 DeltaZ:=(CornerB shr 2)-(CornerA shr 2);

 StartX:=(aCell^.Square.X+(CornerA and 1))*fStep;
 StartY:=(aCell^.Square.Y+((CornerA shr 1) and 1))*fStep;
 StartZ:=(aCell^.Z+(CornerA shr 2))*fStep;
 if aCell^.Physical then begin

  // Physically: the fine field at points along the edge of the cell itself, as many as fine columns it spans at
  // most (a square along a fold spans up to twice as many as its step), and one beyond each corner; at the corners
  // their values
  if DeltaZ<>0 then begin
   Count:=fStep;
  end else begin
   Count:=fStep*2;
  end;
  Fine:=false;
  PhysicalValues:=nil;
  SetLength(PhysicalValues,Count+3);
  From:=TpvVector3D.Create(CornerA and 1,(CornerA shr 1) and 1,CornerA shr 2);
  Along:=TpvVector3D.Create(DeltaX,DeltaY,DeltaZ);
  for Index:=-1 to Count+1 do begin
   if Index=0 then begin
    PhysicalValues[Index+1]:=aCell^.Values[CornerA];
   end else if Index=Count then begin
    PhysicalValues[Index+1]:=aCell^.Values[CornerB];
   end else begin
    Point:=From+(Along*(Index/Count));
    PhysicalValues[Index+1]:=FieldAt(CellMap(aCell,Point.x,Point.y,Point.z));
   end;
  end;

 end else begin

  // On the fine samples along the edge (on the grid of the cells itself just its two corners); on a coarser grid
  // only its two corners where the fine samples would leave the map, and for a square along a fold or a merged one
  // when it is not sampled physically
  Fine:=(not aCell^.Square.Physical) and
        ((fStep=1) or
         (((StartX+((fStep-1)*DeltaX))<fFineResolution) and ((StartY+((fStep-1)*DeltaY))<fFineResolution) and
          (StartX<fFineResolution) and (StartY<fFineResolution)));
  if Fine then begin
   Count:=fStep;
  end else begin
   Count:=1;
  end;
  ColumnsX:=nil;
  ColumnsY:=nil;
  Levels:=nil;
  SetLength(ColumnsX,Count+1);
  SetLength(ColumnsY,Count+1);
  SetLength(Levels,Count+1);
  CornerColumn(CornerA,ColumnsX[0],ColumnsY[0]);
  Levels[0]:=StartZ;
  CornerColumn(CornerB,ColumnsX[Count],ColumnsY[Count]);
  Levels[Count]:=(aCell^.Z+(CornerB shr 2))*fStep;
  for Index:=1 to Count-1 do begin
   CanonicalFineColumn(StartX+(Index*DeltaX),StartY+(Index*DeltaY),ColumnsX[Index],ColumnsY[Index]);
   Levels[Index]:=StartZ+(Index*DeltaZ);
  end;

 end;

 // The first stretch with a change of sign
 Stretch:=Count-1;
 for Index:=0 to Count-1 do begin
  if (ValueAt(Index)<0.0)<>(ValueAt(Index+1)<0.0) then begin
   Stretch:=Index;
   break;
  end;
 end;

 // With the field of the parts: the root of that field within the stretch, by bisection between its two ends (whose
 // signs differ), on the parts of the two samples of the stretch mixed along it, or for a physically sampled cell on
 // the fine field (FieldAt, of the parts as well) at the points along the edge of the cell itself
 if fFieldOfParts then begin
  if aCell^.Physical then begin
   Lower:=0.0;
   Upper:=1.0;
   LowerValue:=ValueAt(Stretch);
   for Index:=1 to PartsBisections do begin
    Fraction:=(Lower+Upper)*0.5;
    Point:=From+(Along*((Stretch+Fraction)/Count));
    Value:=FieldAt(CellMap(aCell,Point.x,Point.y,Point.z));
    if (Value<0.0)=(LowerValue<0.0) then begin
     Lower:=Fraction;
     LowerValue:=Value;
    end else begin
     Upper:=Fraction;
    end;
   end;
  end else begin
   if Fine then begin
    fData.GetParts(ColumnsX[Stretch],ColumnsY[Stretch],Levels[Stretch],FirstParts);
    fData.GetParts(ColumnsX[Stretch+1],ColumnsY[Stretch+1],Levels[Stretch+1],SecondParts);
   end else begin
    FirstParts:=aCell^.Parts[CornerA];
    SecondParts:=aCell^.Parts[CornerB];
   end;
   Lower:=0.0;
   Upper:=1.0;
   LowerValue:=ValueAt(Stretch); // the value of the sample, as the signs that found the stretch
   for Index:=1 to PartsBisections do begin
    Fraction:=(Lower+Upper)*0.5;
    Value:=fData.MixPartsAlong(FirstParts,SecondParts,Fraction);
    if (Value<0.0)=(LowerValue<0.0) then begin
     Lower:=Fraction;
     LowerValue:=Value;
    end else begin
     Upper:=Fraction;
    end;
   end;
  end;
  aT:=(Stretch+((Lower+Upper)*0.5))/Count;
  exit;
 end;

 // The cubic of the stretch: its two values and the tangents there (for a linear crossing both the slope of the
 // stretch itself, which makes the cubic a line)
 Before:=ValueAt(Stretch-1);
 First:=ValueAt(Stretch);
 Second:=ValueAt(Stretch+1);
 After:=ValueAt(Stretch+2);
 if fCrossingInterpolation=TCrossingInterpolation.Linear then begin
  TangentFirst:=Second-First;
  TangentSecond:=Second-First;
 end else begin
  TangentFirst:=Tangent(First-Before,Second-First);
  TangentSecond:=Tangent(Second-First,After-Second);
 end;

 // Newton on the cubic from the linear estimate, kept where it does not get closer to zero
 if abs(First-Second)>Double(1e-30) then begin
  Linear:=Min(Max(First/(First-Second),0.0),1.0);
 end else begin
  Linear:=0.5;
 end;
 Fraction:=Linear;
 for Index:=1 to NewtonSteps do begin
  Value:=Cubic(Fraction);
  Slope:=CubicSlope(Fraction);
  if abs(Slope)<Double(1e-12) then begin
   break;
  end;
  Fraction:=Min(Max(Fraction-(Value/Slope),0.0),1.0);
 end;
 Best:=abs(Cubic(Fraction));
 if Best>abs(Cubic(Linear)) then begin
  Fraction:=Linear;
 end;
 aT:=(Stretch+Fraction)/Count;
end;

// Adds a vertex to the block once per key, its index
function TpvScene3DPlanetVolumeMesher.AddVertex(const aKey:TpvUInt64;const aPosition,aNormal:TpvVector3D):TpvInt32;
var Vertex:PVertex;
begin
 // The vertices of the meshers of the finer grids of a split go into the block of the mesher they belong to
 if fRoot<>self then begin
  result:=fRoot.AddVertex(aKey,aPosition,aNormal);
  exit;
 end;
 result:=fBlockTable.Find(aKey);
 if result>=0 then begin
  exit;
 end;
 result:=fBlock.CountVertices;
 if length(fBlock.Vertices)<=fBlock.CountVertices then begin
  SetLength(fBlock.Vertices,(fBlock.CountVertices*2)+16);
 end;
 inc(fBlock.CountVertices);
 Vertex:=@fBlock.Vertices[result];
 Vertex^.Key:=aKey;
 Vertex^.Position:=aPosition;
 Vertex^.Normal:=aNormal;
 Vertex^.Solution:=TpvVector3D.Create(0.0,0.0,0.0);
 Vertex^.Projected:=false;
 Vertex^.FullyProjected:=false;
 fBlockTable.Add(aKey,result);
end;

// The crossed edges of a cell by the values of its corners, grouped into the sheets of the surface within the cell:
// the two crossed edges of a face crossed twice belong together; of a face crossed four times (earth at two opposite
// corners) the two crossed edges at each earth corner, which keeps the earth corners apart, except on aJoinedFace
// (or none for -1), where the two crossed edges at each air corner belong together, which joins the earth corners
class procedure TpvScene3DPlanetVolumeMesher.GroupCrossedEdges(const aValues:TCellValues;const aJoinedFace:TpvInt32;
                                                               out aCrossed:TCellEdgeFlags;out aGroups:TCellEdgeGroups);
var FaceIndex,EdgeIndex,Side,Corner,CountPoints,Root:TpvInt32;
    Earth:Boolean;

 // The root of the group of an edge
 function Find(const aEdge:TpvInt32):TpvInt32;
 begin
  result:=aEdge;
  while aGroups[result]<>result do begin
   result:=aGroups[result];
  end;
 end;

 // Unites the groups of two edges, the lower edge being the root
 procedure Unite(const aA,aB:TpvInt32);
 var RootA,RootB:TpvInt32;
 begin
  RootA:=Find(aA);
  RootB:=Find(aB);
  if RootA<>RootB then begin
   aGroups[Max(RootA,RootB)]:=Min(RootA,RootB);
  end;
 end;

begin
 // The crossed edges, each a group of its own
 for EdgeIndex:=0 to CellEdges-1 do begin
  aGroups[EdgeIndex]:=EdgeIndex;
  aCrossed[EdgeIndex]:=(aValues[EdgeCorners[EdgeIndex][0]]<0.0)<>(aValues[EdgeCorners[EdgeIndex][1]]<0.0);
 end;

 // The groups united face by face
 for FaceIndex:=0 to CellFaces-1 do begin
  CountPoints:=0;
  for Side:=0 to FaceSides-1 do begin
   if aCrossed[FaceEdges[FaceIndex][Side]] then begin
    inc(CountPoints);
   end;
  end;
  if CountPoints=2 then begin
   Root:=-1;
   for Side:=0 to FaceSides-1 do begin
    EdgeIndex:=FaceEdges[FaceIndex][Side];
    if aCrossed[EdgeIndex] then begin
     if Root<0 then begin
      Root:=EdgeIndex;
     end else begin
      Unite(Root,EdgeIndex);
     end;
    end;
   end;
  end else if CountPoints=4 then begin
   // The corners of the face whose two crossed edges belong together: earth to keep the earth corners apart, air to
   // join them
   Earth:=FaceIndex<>aJoinedFace;
   for Corner:=0 to CellCorners-1 do begin
    if (not FaceHolds(FaceIndex,Corner)) or ((aValues[Corner]<0.0)<>Earth) then begin
     continue;
    end;
    Root:=-1;
    for Side:=0 to FaceSides-1 do begin
     EdgeIndex:=FaceEdges[FaceIndex][Side];
     if EdgeTouches(EdgeIndex,Corner) then begin
      if Root<0 then begin
       Root:=EdgeIndex;
      end else begin
       Unite(Root,EdgeIndex);
      end;
     end;
    end;
   end;
  end;
 end;

 // Every edge pointing straight at the root of its group
 for EdgeIndex:=0 to CellEdges-1 do begin
  aGroups[EdgeIndex]:=Find(EdgeIndex);
 end;
end;

// Whether an edge of a cell touches a corner of it
class function TpvScene3DPlanetVolumeMesher.EdgeTouches(const aEdge,aCorner:TpvInt32):Boolean;
begin
 result:=(EdgeCorners[aEdge][0]=aCorner) or (EdgeCorners[aEdge][1]=aCorner);
end;

// Whether a face of a cell holds a corner of it (face = 2 * axis + side, corner = x + 2y + 4z)
class function TpvScene3DPlanetVolumeMesher.FaceHolds(const aFace,aCorner:TpvInt32):Boolean;
begin
 result:=((aCorner shr (aFace shr 1)) and 1)=(aFace and 1);
end;

// The face of a cell that one group of its crossed edges passes twice when every face keeps its earth corners apart:
// a face crossed four times whose two pairs of crossed edges (one at each earth corner) end up in the same group, or
// -1 for none. Of all configurations of a cell at most one face is passed twice so.
class function TpvScene3DPlanetVolumeMesher.DoubleFaceOf(const aValues:TCellValues):TpvInt32;
var Crossed:TCellEdgeFlags;
    Groups:TCellEdgeGroups;
    FaceIndex,Side,Corner,EdgeIndex,FirstGroup,CountPoints:TpvInt32;
    Twice:Boolean;
begin
 result:=-1;
 GroupCrossedEdges(aValues,-1,Crossed,Groups);
 for FaceIndex:=0 to CellFaces-1 do begin

  // Only a face crossed four times can be passed twice
  CountPoints:=0;
  for Side:=0 to FaceSides-1 do begin
   if Crossed[FaceEdges[FaceIndex][Side]] then begin
    inc(CountPoints);
   end;
  end;
  if CountPoints<>4 then begin
   continue;
  end;

  // The group of the crossed edges at each earth corner of the face; passed twice when both are the same
  FirstGroup:=-1;
  Twice:=false;
  for Corner:=0 to CellCorners-1 do begin
   if (not FaceHolds(FaceIndex,Corner)) or (aValues[Corner]>=0.0) then begin
    continue;
   end;
   for Side:=0 to FaceSides-1 do begin
    EdgeIndex:=FaceEdges[FaceIndex][Side];
    if EdgeTouches(EdgeIndex,Corner) then begin
     if FirstGroup<0 then begin
      FirstGroup:=Groups[EdgeIndex];
     end else begin
      Twice:=Groups[EdgeIndex]=FirstGroup;
     end;
     break;
    end;
   end;
  end;
  if Twice then begin
   result:=FaceIndex;
   exit;
  end;
 end;
end;

// The cell on the other side of a face of a cell, and the face of it that is shared, or nil where there is none (the
// bottom or the top of the volume). Found among the cells around an edge of the face as the one that holds all four
// samples of the face, so that it holds over the folds of the map, where the other cell may be mirrored.
function TpvScene3DPlanetVolumeMesher.CellAcrossFace(const aCell:PCell;const aFace:TpvInt32;
                                                     out aNeighborFace:TpvInt32):PCell;
type TFaceSamples=array[0..FaceCorners-1] of TpvUInt64;
var Samples:TFaceSamples;
    Cells:TCellKeys;
    Corner,CountSamples,CountCells,CellIndex,FaceIndex,Other,Matches:TpvInt32;
    SquareKey:TpvUInt32;
    Square:TSquare;
    Candidate:PCell;
    Found:Boolean;
begin
 result:=nil;
 aNeighborFace:=-1;

 // The samples of the face
 CountSamples:=0;
 for Corner:=0 to CellCorners-1 do begin
  if FaceHolds(aFace,Corner) then begin
   Samples[CountSamples]:=aCell^.Samples[Corner];
   inc(CountSamples);
  end;
 end;

 // The other cells around an edge of the face (the first two corners of a face in their order always share one),
 // each tried for a face with the same four samples
 CountCells:=IncidentCells(Samples[0],Samples[1],Cells);
 for CellIndex:=0 to CountCells-1 do begin
  if Cells[CellIndex]=aCell^.Key then begin
   continue;
  end;
  SquareKey:=TpvUInt32(Cells[CellIndex] shr 10);
  Square:=SquareAt(TpvInt32(SquareKey mod TpvUInt32(fResolution)),TpvInt32(SquareKey div TpvUInt32(fResolution)));
  Candidate:=CellAt(Square,TpvInt32(Cells[CellIndex] and $3ff));
  for FaceIndex:=0 to CellFaces-1 do begin
   Matches:=0;
   for Corner:=0 to CellCorners-1 do begin
    if not FaceHolds(FaceIndex,Corner) then begin
     continue;
    end;
    Found:=false;
    for Other:=0 to FaceCorners-1 do begin
     if Samples[Other]=Candidate^.Samples[Corner] then begin
      Found:=true;
      break;
     end;
    end;
    if Found then begin
     inc(Matches);
    end;
   end;
   if Matches=FaceCorners then begin
    result:=Candidate;
    aNeighborFace:=FaceIndex;
    exit;
   end;
  end;
 end;
end;

// The face of a cell on which its earth corners are joined: the face its crossed edges pass twice, if the cell on the
// other side passes the same face twice as well. Where both did, one vertex on each side would stand for both sheets
// through the face, and the edge between the two would be shared by four quads instead of two. Joining the earth
// corners of the face in both cells splits each group in two, after which every face of the mesh is passed at most
// once on at least one side, and the mesh is a manifold. The choice depends only on the two cells (on how they group
// when every face keeps its earth corners apart), so that both come to the same.
function TpvScene3DPlanetVolumeMesher.JoinedFace(const aCell:PCell):TpvInt32;
var Neighbor:PCell;
    NeighborFace:TpvInt32;
begin
 result:=-1;
 if aCell^.DoubleFace>=0 then begin
  Neighbor:=CellAcrossFace(aCell,aCell^.DoubleFace,NeighborFace);
  if assigned(Neighbor) and (Neighbor^.DoubleFace=NeighborFace) then begin
   // Where the cells are split, only with a neighbor that is a cell of the mesh itself (of the same grid, not split
   // and not within a coarser cell), so that both decide alike
   if (fRoot.fMeshMode<>TMeshMode.Rigid) and (fRoot.fCountLevels>1) and
      ((fRoot.LeafStatus(fLevel,
                         TpvInt32((Neighbor^.Key shr 10) mod TpvUInt64(fResolution)),
                         TpvInt32((Neighbor^.Key shr 10) div TpvUInt64(fResolution)),
                         Neighbor^.Z)<>0) or
       (fRoot.LeafStatus(fLevel,aCell^.Square.X,aCell^.Square.Y,aCell^.Z)<>0)) then begin
    exit;
   end;
   result:=aCell^.DoubleFace;
  end;
 end;
end;

// The vertices of a cell: per group of crossed edges of one sheet (see GroupCrossedEdges and JoinedFace) the point
// of least quadratic error over the crossings of its edges and the gradients there, in the cell coordinates, bounded
// to the cell
procedure TpvScene3DPlanetVolumeMesher.ComputeCellVertices(const aCell:PCell);
const PhysicsInset=Double(1.0/1024.0);
type TEdgeVectors=array[0..CellEdges-1] of TpvVector3D;
var Groups:TCellEdgeGroups;
    Points,Normals,WorldNormals:TEdgeVectors;
    AlongX,AlongY,AlongZ,WorldNormal:TpvVector3D;
    Crossed:TCellEdgeFlags;
    EdgeIndex,Other,CountCrossed,Joined,Root,Component,CountPoints,Row,Column,Sweep,Pivot,Partner,Axis:TpvInt32;
    SecondEdge:TpvInt32;
    Spread:TpvDouble;
    Position:TpvVector3D;
    CornerFrom,CornerTo:TpvInt32;
    Fraction,Theta,Tangent,CosinePart,SinePart,Largest,Projection,Shift:TpvDouble;
    Mass,Solution,Normal:TpvVector3D;
    Matrix,Vectors:TMatrix3Values;
    Values,Right:TVector3Values;
    Key:TpvUInt64;
    Projected:Boolean;
    ProjectionWeight,Blend:TpvDouble;
    PointPosition,ProjectionPosition,PointNormal,ProjectionNormal:TpvVector3D;

 // A component of a vector by index
 function Component3(const aVector:TpvVector3D;const aIndex:TpvInt32):TpvDouble;
 begin
  case aIndex of
   0:begin
    result:=aVector.x;
   end;
   1:begin
    result:=aVector.y;
   end;
   else begin
    result:=aVector.z;
   end;
  end;
 end;

begin
 aCell^.Computed:=true;

 // The crossed edges and their groups
 CountCrossed:=0;
 for EdgeIndex:=0 to CellEdges-1 do begin
  if (aCell^.Values[EdgeCorners[EdgeIndex][0]]<0.0)<>(aCell^.Values[EdgeCorners[EdgeIndex][1]]<0.0) then begin
   inc(CountCrossed);
   // Four consecutive edges per axis, ordered from low to high. Bits 0..2 for air to earth,
   // 3..5 for earth to air, from the very signs used to make this cell (pass 7 on the GPU).
   if fPhysicsSurface then begin
    Axis:=EdgeIndex shr 2;
    if aCell^.Values[EdgeCorners[EdgeIndex][0]]<0.0 then begin
     inc(Axis,3);
    end;
    aCell^.PhysicsCrossings:=aCell^.PhysicsCrossings or (TpvUInt32(1) shl Axis);
   end;
  end;
 end;
 if CountCrossed=0 then begin
  exit;
 end;
 Joined:=JoinedFace(aCell);
 if Joined>=0 then begin
  inc(fRoot.fBlock.CountJoined);
 end;
 GroupCrossedEdges(aCell^.Values,Joined,Crossed,Groups);

 // The crossings and the gradients of the field there, both in cell coordinates
 for EdgeIndex:=0 to CellEdges-1 do begin
  if not Crossed[EdgeIndex] then begin
   continue;
  end;
  EdgeCrossing(aCell,EdgeIndex,Fraction);
  CornerFrom:=EdgeCorners[EdgeIndex][0];
  CornerTo:=EdgeCorners[EdgeIndex][1];
  Points[EdgeIndex]:=TpvVector3D.Create((CornerFrom and 1)*(1.0-Fraction),
                                       ((CornerFrom shr 1) and 1)*(1.0-Fraction),
                                       (CornerFrom shr 2)*(1.0-Fraction))+
                     TpvVector3D.Create((CornerTo and 1)*Fraction,
                                       ((CornerTo shr 1) and 1)*Fraction,
                                       (CornerTo shr 2)*Fraction);
  Normal:=CellGradient(aCell,Points[EdgeIndex].x,Points[EdgeIndex].y,Points[EdgeIndex].z);
  if Normal.Length>Double(1e-30) then begin
   Normal:=Normal.Normalize;
  end;
  Normals[EdgeIndex]:=Normal;

  // The same gradient in planet-local space, by the dual basis of the derivative of the map of the cell there
  AlongX:=(CellMap(aCell,Points[EdgeIndex].x+Double(1e-3),Points[EdgeIndex].y,Points[EdgeIndex].z)-
           CellMap(aCell,Points[EdgeIndex].x-Double(1e-3),Points[EdgeIndex].y,Points[EdgeIndex].z))*500.0;
  AlongY:=(CellMap(aCell,Points[EdgeIndex].x,Points[EdgeIndex].y+Double(1e-3),Points[EdgeIndex].z)-
           CellMap(aCell,Points[EdgeIndex].x,Points[EdgeIndex].y-Double(1e-3),Points[EdgeIndex].z))*500.0;
  AlongZ:=(CellMap(aCell,Points[EdgeIndex].x,Points[EdgeIndex].y,Points[EdgeIndex].z+Double(1e-3))-
           CellMap(aCell,Points[EdgeIndex].x,Points[EdgeIndex].y,Points[EdgeIndex].z-Double(1e-3)))*500.0;
  WorldNormal:=(AlongY.Cross(AlongZ)*Normal.x)+(AlongZ.Cross(AlongX)*Normal.y)+(AlongX.Cross(AlongY)*Normal.z);
  if WorldNormal.Length>Double(1e-30) then begin
   WorldNormal:=WorldNormal.Normalize;
  end;
  WorldNormals[EdgeIndex]:=WorldNormal;
 end;

 // One vertex per group
 for EdgeIndex:=0 to CellEdges-1 do begin
  if (not Crossed[EdgeIndex]) or (Groups[EdgeIndex]<>EdgeIndex) then begin
   continue;
  end;
  Component:=EdgeIndex;

  // The error function of the group around the mean of its crossings
  Mass:=TpvVector3D.Create(0.0,0.0,0.0);
  CountPoints:=0;
  for Other:=0 to CellEdges-1 do begin
   if Crossed[Other] and (Groups[Other]=Component) then begin
    Mass:=Mass+Points[Other];
    inc(CountPoints);
   end;
  end;
  Mass:=Mass*(1.0/CountPoints);
  for Row:=0 to 2 do begin
   Right[Row]:=0.0;
   for Column:=0 to 2 do begin
    Matrix[Row][Column]:=0.0;
   end;
  end;
  for Other:=0 to CellEdges-1 do begin
   if Crossed[Other] and (Groups[Other]=Component) then begin
    Projection:=Normals[Other].Dot(Points[Other]-Mass);
    for Row:=0 to 2 do begin
     Right[Row]:=Right[Row]+(Component3(Normals[Other],Row)*Projection);
     for Column:=0 to 2 do begin
      Matrix[Row][Column]:=Matrix[Row][Column]+(Component3(Normals[Other],Row)*Component3(Normals[Other],Column));
     end;
    end;
   end;
  end;

  // Its eigen decomposition by Jacobi rotations
  for Row:=0 to 2 do begin
   for Column:=0 to 2 do begin
    if Row=Column then begin
     Vectors[Row][Column]:=1.0;
    end else begin
     Vectors[Row][Column]:=0.0;
    end;
   end;
  end;
  for Sweep:=1 to 16 do begin
   if (sqr(Matrix[0][1])+sqr(Matrix[0][2])+sqr(Matrix[1][2]))<Double(1e-30) then begin
    break;
   end;
   for Pivot:=0 to 1 do begin
    for Partner:=Pivot+1 to 2 do begin
     if abs(Matrix[Pivot][Partner])<Double(1e-30) then begin
      continue;
     end;
     Theta:=(Matrix[Partner][Partner]-Matrix[Pivot][Pivot])/(2.0*Matrix[Pivot][Partner]);
     if Theta>=0.0 then begin
      Tangent:=1.0/(Theta+sqrt(sqr(Theta)+1.0));
     end else begin
      Tangent:=-1.0/((-Theta)+sqrt(sqr(Theta)+1.0));
     end;
     CosinePart:=1.0/sqrt(sqr(Tangent)+1.0);
     SinePart:=Tangent*CosinePart;
     for Axis:=0 to 2 do begin
      Shift:=Matrix[Axis][Pivot];
      Matrix[Axis][Pivot]:=(CosinePart*Shift)-(SinePart*Matrix[Axis][Partner]);
      Matrix[Axis][Partner]:=(SinePart*Shift)+(CosinePart*Matrix[Axis][Partner]);
     end;
     for Axis:=0 to 2 do begin
      Shift:=Matrix[Pivot][Axis];
      Matrix[Pivot][Axis]:=(CosinePart*Shift)-(SinePart*Matrix[Partner][Axis]);
      Matrix[Partner][Axis]:=(SinePart*Shift)+(CosinePart*Matrix[Partner][Axis]);
     end;
     for Axis:=0 to 2 do begin
      Shift:=Vectors[Axis][Pivot];
      Vectors[Axis][Pivot]:=(CosinePart*Shift)-(SinePart*Vectors[Axis][Partner]);
      Vectors[Axis][Partner]:=(SinePart*Shift)+(CosinePart*Vectors[Axis][Partner]);
     end;
    end;
   end;
  end;

  // The solution with the weak directions left at the mean, bounded to the cell
  for Row:=0 to 2 do begin
   Values[Row]:=Matrix[Row][Row];
  end;
  Largest:=Max(Max(Values[0],Values[1]),Values[2]);
  Solution:=Mass;
  if fSharpFeatures and (Largest>Double(1e-12)) then begin
   for Axis:=0 to 2 do begin
    if Values[Axis]>(EigenvalueCut*Largest) then begin
     Projection:=((Vectors[0][Axis]*Right[0])+(Vectors[1][Axis]*Right[1])+(Vectors[2][Axis]*Right[2]))/Values[Axis];
     Solution:=Solution+(TpvVector3D.Create(Vectors[0][Axis],Vectors[1][Axis],Vectors[2][Axis])*Projection);
    end;
   end;
  end;
  Solution:=TpvVector3D.Create(Min(Max(Solution.x,0.0),1.0),
                               Min(Max(Solution.y,0.0),1.0),
                               Min(Max(Solution.z,0.0),1.0));
  // Two minimizers clamped to the same face can coincide to within a few floating point
  // units. Keep each inside its own collision cell, so both meshes retain the triangle
  // between them. The mirrored cells of a fold must continue to meet exactly.
  if fPhysicsSurface and not aCell^.Square.Physical then begin
   Solution:=TpvVector3D.Create(Min(Max(Solution.x,PhysicsInset),1.0-PhysicsInset),
                                Min(Max(Solution.y,PhysicsInset),1.0-PhysicsInset),
                                Min(Max(Solution.z,PhysicsInset),1.0-PhysicsInset));
  end;

  // The spread of the gradients at the crossings in planet-local space (a cell is not as high as it is wide, which
  // would spread them in its own coordinates): the smallest cosine between two of them
  Spread:=1.0;
  for Other:=0 to CellEdges-1 do begin
   if Crossed[Other] and (Groups[Other]=Component) then begin
    for SecondEdge:=Other+1 to CellEdges-1 do begin
     if Crossed[SecondEdge] and (Groups[SecondEdge]=Component) then begin
      Spread:=Min(Spread,WorldNormals[Other].Dot(WorldNormals[SecondEdge]));
     end;
    end;
   end;
  end;

  // The vertex, keyed by its cell and the lowest edge of its group, moved onto the surface of the fine field: on a
  // coarser grid always, in a merged square (two squares wide, with its corner in the middle) always, and else where
  // the gradients at its crossings lie close together (a smoothly curved sheet, whose vertex the error function puts
  // inside its bend; next to an edge or a corner they spread, and the vertex stays sharp). Around the cosine of a
  // smoothly curved sheet blended in over SmoothSheetBand (smoothstep of the spread), the vertex as far from its point
  // towards its projection, in the steps of the weight the GPU keeps (ProjectionWeightSteps)
  // The level of the grid of the cell among those of a split in the bits from 58 on, zero for a cell of the mesher
  // itself
  //Key:=(TpvUInt64(VertexKindCell) shl 62) or (aCell^.Key shl 4) or TpvUInt64(Component);
  Key:=(TpvUInt64(VertexKindCell) shl 62) or (TpvUInt64(fLevel) shl 58) or (aCell^.Key shl 4) or TpvUInt64(Component);
  PointPosition:=CellMap(aCell,Solution.x,Solution.y,Solution.z);
  Position:=PointPosition;
  ProjectionWeight:=0.0;
  if fSurfaceProjection then begin
   if (fStep>1) or aCell^.Square.Merged then begin
    ProjectionWeight:=1.0;
   end else begin
    Blend:=Min(Max((Spread-(fSmoothSheetCosine-SmoothSheetBand))/(2.0*SmoothSheetBand),0.0),1.0);
    ProjectionWeight:=Floor((((Blend*Blend)*(3.0-(2.0*Blend)))*ProjectionWeightSteps)+0.5)/ProjectionWeightSteps;
   end;
  end;
  Projected:=ProjectionWeight>0.0;
  ProjectionPosition:=PointPosition;
  if Projected then begin
   ProjectionPosition:=ProjectOntoFineSurface(aCell,PointPosition);
   if ProjectionWeight<1.0 then begin
    Position:=PointPosition+((ProjectionPosition-PointPosition)*ProjectionWeight);
   end else begin
    Position:=ProjectionPosition;
   end;
  end;
  // The normal at the final position: of a projected vertex the stored normals over the fine cell it lies in; with
  // CellGradientNormals the gradient of the field of the fine cell at the vertex instead (the stored normals where it
  // vanishes)
  Normal:=TpvVector3D.Create(0.0,0.0,0.0);
  if fCellGradientNormals then begin
   // The exact gradient of the fine field in the fine cell (of the field of the parts, or of the values of the corners
   // trilinear), as the pass of the gradient normals on the GPU has it
   Normal:=FieldPartsGradientInCell(Position);
   { if fFieldOfParts then begin
    Normal:=FieldPartsGradientInCell(Position);
   end else begin
    Normal:=FieldGradientAt(Position);
   end; }
  end;
  if Normal.Length>Double(1e-12) then begin
   Root:=AddVertex(Key,Position,Normal.Normalize);
  end else if Projected and (ProjectionWeight<1.0) then begin
   // Blended: the stored normals at its position, in a cell that is not sampled physically blended as far from the
   // normal of the samples of the cell (CellNormal) towards them
   ProjectionNormal:=NormalAt(Position);
   if aCell^.Physical then begin
    Root:=AddVertex(Key,Position,ProjectionNormal);
   end else begin
    PointNormal:=CellNormal(aCell,Solution.x,Solution.y,Solution.z);
    Normal:=PointNormal+((ProjectionNormal-PointNormal)*ProjectionWeight);
    if Normal.Length>Double(1e-12) then begin
     Root:=AddVertex(Key,Position,Normal.Normalize);
    end else begin
     Root:=AddVertex(Key,Position,ProjectionNormal);
    end;
   end;
  end else if Projected then begin
   Root:=AddVertex(Key,Position,NormalAt(Position));
  end else begin
   Root:=AddVertex(Key,Position,CellNormal(aCell,Solution.x,Solution.y,Solution.z));
  end;
  fRoot.fBlock.Vertices[Root].Solution:=Solution;
  fRoot.fBlock.Vertices[Root].Projected:=Projected;
  fRoot.fBlock.Vertices[Root].FullyProjected:=Projected and (ProjectionWeight>=1.0);
  for Other:=0 to CellEdges-1 do begin
   if Crossed[Other] and (Groups[Other]=Component) then begin
    aCell^.EdgeVertices[Other]:=Root;
   end;
  end;
 end;
end;

// The ring vertex of a square: the middle of its four surface corners (each at SurfaceSub times the coordinates of
// its corner within the map, see SurfaceCorner), with the mean of their normals, moved by FoldRingShift towards one of
// its corners where its middle and the middle of a neighbor lie on a line through one of their common corners, which
// would leave the corner triangle there without area (MeshRing): next to the band of the last column (row) of the map
// towards its corner on that column in its lower row (on that row in its lower column), as the ring vertex of the
// square of the band lies on the line through its middle and their common corner in its upper row; next to the edges
// of the octahedron along the grid lines (the columns and rows 0 and R / 2), where the map shears the squares on both
// sides against each other, towards its corner on that line at the end away from the common corner that line through
// both middles meets, which depends on the half of the map
function TpvScene3DPlanetVolumeMesher.RingVertex(const aSquare:TSquare):TpvInt32;
var Key:TpvUInt64;
    CornerIndex,CornerX,CornerY,Half:TpvInt32;
    Position,Normal,SurfacePosition,SurfaceNormal:TpvVector3D;
    Corners:array[0..SquareCorners-1] of TpvVector3D;
begin
 Key:=(TpvUInt64(VertexKindRing) shl 62) or TpvUInt64(aSquare.Key);
 result:=fBlockTable.Find(Key);
 if result>=0 then begin
  exit;
 end;
 Position:=TpvVector3D.Create(0.0,0.0,0.0);
 Normal:=TpvVector3D.Create(0.0,0.0,0.0);
 for CornerIndex:=0 to SquareCorners-1 do begin
  CornerX:=TpvInt32(aSquare.Corners[CornerIndex] mod TpvUInt32(fResolution));
  CornerY:=TpvInt32(aSquare.Corners[CornerIndex] div TpvUInt32(fResolution));
  CornerPosition(-(SurfaceIndex(CornerX*fSurfaceSub,CornerY*fSurfaceSub)+1),SurfacePosition,SurfaceNormal);
  Corners[CornerIndex]:=SurfacePosition;
  Position:=Position+SurfacePosition;
  Normal:=Normal+SurfaceNormal;
 end;
 Position:=Position*0.25;
 if aSquare.Merged and (aSquare.X=0) and (aSquare.Y=0) then begin
  // The square merged around the pole, which has the pole within it rather than as a corner: halfway towards the vertex
  // of the surface at the pole, as its sides over the folds pass the pole close by (the vertices next to it on the folds)
  CornerPosition(-(SurfaceIndex(0,0)+1),SurfacePosition,SurfaceNormal);
  Position:=(Position*(1.0-FoldPoleRingShift))+(SurfacePosition*FoldPoleRingShift);
 end else if not aSquare.Merged then begin
  Half:=fResolution shr 1;
  // Next to the band of the last column and row
  if aSquare.X=(fResolution-2) then begin
   Position:=(Position*(1.0-FoldRingShift))+(Corners[1]*FoldRingShift);
  end;
  if aSquare.Y=(fResolution-2) then begin
   Position:=(Position*(1.0-FoldRingShift))+(Corners[2]*FoldRingShift);
  end;
  // Next to the edges of the octahedron along the columns R / 2 and 0 (the fold along u = 0)
  if aSquare.X=(Half-1) then begin
   if aSquare.Y<Half then begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[3]*FoldRingShift);
   end else begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[1]*FoldRingShift);
   end;
  end else if aSquare.X=Half then begin
   if aSquare.Y<Half then begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[2]*FoldRingShift);
   end else begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[0]*FoldRingShift);
   end;
  end else if aSquare.X=0 then begin
   if aSquare.Y<Half then begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[0]*FoldRingShift);
   end else begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[2]*FoldRingShift);
   end;
  end;
  // Next to the edges of the octahedron along the rows R / 2 and 0 (the fold along v = 0)
  if aSquare.Y=(Half-1) then begin
   if aSquare.X<Half then begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[3]*FoldRingShift);
   end else begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[2]*FoldRingShift);
   end;
  end else if aSquare.Y=Half then begin
   if aSquare.X<Half then begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[1]*FoldRingShift);
   end else begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[0]*FoldRingShift);
   end;
  end else if aSquare.Y=0 then begin
   if aSquare.X<Half then begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[0]*FoldRingShift);
   end else begin
    Position:=(Position*(1.0-FoldRingShift))+(Corners[1]*FoldRingShift);
   end;
  end;
 end;
 result:=AddVertex(Key,Position,Normal.Normalize);
end;

// The index of a vertex of the surface at grid coordinates of the surface, which may lie outside of the map: wrapped,
// and of the two vertices the fold along the edges u = 0 and v = 0 brings together the one with the smaller
// coordinate, as for the corners
function TpvScene3DPlanetVolumeMesher.SurfaceIndex(const aX,aY:TpvInt32):TpvInt32;
var X,Y:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fSurfaceResolution,X,Y);
 if (X=0) and (Y>(fSurfaceResolution-Y)) then begin
  Y:=fSurfaceResolution-Y;
 end else if (Y=0) and (X>(fSurfaceResolution-X)) then begin
  X:=fSurfaceResolution-X;
 end;
 result:=(Y*fSurfaceResolution)+X;
end;

// The grid coordinates of the surface of a corner of the grid at unwrapped coordinates within [0, Resolution] on both
// axes: SurfaceSub times its coordinates, and beyond an odd number of folds of the map moved by SurfaceSub - 1 on both
// axes, so that it wraps to the vertex at SurfaceSub times its coordinates within the map (both grids mirror over the
// folds of the last column and row, each in its own resolution)
procedure TpvScene3DPlanetVolumeMesher.SurfaceCorner(const aX,aY:TpvInt32;out aSurfaceX,aSurfaceY:TpvInt32);
var Shift:TpvInt32;
begin
 Shift:=((ord(aX>=fResolution) xor ord(aY>=fResolution)) and 1)*(fSurfaceSub-1);
 aSurfaceX:=(aX*fSurfaceSub)+Shift;
 aSurfaceY:=(aY*fSurfaceSub)+Shift;
end;

// The vertices of the surface along a side of a square from its corner aCornerA to its corner aCornerB into
// fSurfacePath, as indices of the surface (SurfaceIndex); their count. A side whose corners lie on the same side of the
// folds of the last column and row runs straight between their vertices (SurfaceCorner). A side over such a fold runs
// along the way of FoldPathsAbove or FoldPathsBelow (by the side of the square across it) from its corner within the
// map to its corner beyond the fold, in the coordinates of the canonical square; the triangles of the surface between
// that way and the squares the grid cuts change their cut with it (SurfaceTriangleCut). The side between the two
// corners in the middle of a folded edge, where the square of the grid between them falls together (no area), is the
// side over the fold that the square next to it shares with it, and runs so.
function TpvScene3DPlanetVolumeMesher.SurfaceSidePath(const aSquare:TSquare;const aCornerA,aCornerB:TpvInt32):TpvInt32;
var PartX,PartY,AX,AY,BX,BY,InsideX,InsideY,BeyondX,BeyondY,SurfaceAX,SurfaceAY,SurfaceBX,SurfaceBY,InsideK,InsideJ,
    BeyondK,BeyondJ,Interior,Index,K,J,Swap,Stair:TpvInt32;
    Crossing,AlongX,Reverse:Boolean;
    Steps:TpvRawByteString;

 // Appends the vertex at grid coordinates along (aK) and across (aJ) the side
 procedure Append(const aK,aJ:TpvInt32);
 begin
  if length(fSurfacePath)<=result then begin
   SetLength(fSurfacePath,(result*2)+16);
  end;
  if AlongX then begin
   fSurfacePath[result]:=SurfaceIndex(aK,aJ);
  end else begin
   fSurfacePath[result]:=SurfaceIndex(aJ,aK);
  end;
  inc(result);
 end;

begin
 result:=0;

 // The corners in the coordinates of the part that has both
 SideCoordinates(aSquare,aCornerA,aCornerB,AX,AY,BX,BY,PartX,PartY);

 // Over a fold where the corners lie on different sides of the folds, or between the two corners in the middle of a
 // folded edge (the inside corner the lower one, the beyond corner its alias over the fold, the squares of the surface
 // between them on the side of the higher one, where the square is): the corner within the map, the corner beyond the
 // fold, and the side of the square across the side
 Crossing:=((ord(AX>=fResolution) xor ord(AY>=fResolution)) and 1)<>((ord(BX>=fResolution) xor ord(BY>=fResolution)) and 1);
 AlongX:=true;
 Reverse:=false;
 Interior:=1;
 InsideX:=AX;
 InsideY:=AY;
 BeyondX:=BX;
 BeyondY:=BY;
 if Crossing then begin
  AlongX:=AX<>BX;
  if AlongX then begin
   Reverse:=AX>BX;
   if AY=PartY then begin
    Interior:=1;
   end else begin
    Interior:=-1;
   end;
  end else begin
   Reverse:=AY>BY;
   if AX=PartX then begin
    Interior:=1;
   end else begin
    Interior:=-1;
   end;
  end;
  if Reverse then begin
   InsideX:=BX;
   InsideY:=BY;
   BeyondX:=AX;
   BeyondY:=AY;
  end;
 end else if (AX=(fResolution-1)) and (BX=AX) and (abs(AY-BY)=1) and (Max(AY,BY)<fResolution) and
             (CornerKey(fResolution,Min(AY,BY))=CornerKey(fResolution-1,Max(AY,BY))) then begin
  Crossing:=true;
  AlongX:=true;
  Reverse:=AY>BY;
  InsideX:=fResolution-1;
  InsideY:=Min(AY,BY);
  BeyondX:=fResolution;
  BeyondY:=InsideY;
  Interior:=1;
 end else if (AY=(fResolution-1)) and (BY=AY) and (abs(AX-BX)=1) and (Max(AX,BX)<fResolution) and
             (CornerKey(Min(AX,BX),fResolution)=CornerKey(Max(AX,BX),fResolution-1)) then begin
  Crossing:=true;
  AlongX:=false;
  Reverse:=AX>BX;
  InsideX:=Min(AX,BX);
  InsideY:=fResolution-1;
  BeyondX:=InsideX;
  BeyondY:=fResolution;
  Interior:=1;
 end;

 if not Crossing then begin

  // Straight
  SurfaceCorner(AX,AY,SurfaceAX,SurfaceAY);
  SurfaceCorner(BX,BY,SurfaceBX,SurfaceBY);
  AlongX:=true;
  for Index:=0 to fSurfaceSub do begin
   Append(SurfaceAX+(((SurfaceBX-SurfaceAX)*Index) div fSurfaceSub),
          SurfaceAY+(((SurfaceBY-SurfaceAY)*Index) div fSurfaceSub));
  end;

 end else begin

  // The way of the side over the fold from the corner within the map to the corner beyond it (FoldPathsAbove and
  // FoldPathsBelow), by the side of the square across the side
  SurfaceCorner(InsideX,InsideY,SurfaceAX,SurfaceAY);
  SurfaceCorner(BeyondX,BeyondY,SurfaceBX,SurfaceBY);
  if AlongX then begin
   InsideK:=SurfaceAX;
   InsideJ:=SurfaceAY;
   BeyondK:=SurfaceBX;
   BeyondJ:=SurfaceBY;
  end else begin
   InsideK:=SurfaceAY;
   InsideJ:=SurfaceAX;
   BeyondK:=SurfaceBY;
   BeyondJ:=SurfaceBX;
  end;
  if (InsideK=(fSurfaceResolution-fSurfaceSub)) and (InsideJ=((fSurfaceResolution shr 1)-fSurfaceSub)) then begin
   // The side through the middle of the folded edge, between the last square of the band before it and the square next
   // to it within the map, from the corner before the middle to its alias after it: straight along the line of the
   // inside corner, as the squares of the surface towards the middle belong to both halves of the map, whose diagonals
   // differ (the way of the other sides would need diagonals the surface does not have there)
   Steps:='';
   for Index:=1 to fSurfaceSub do begin
    Steps:=Steps+'u';
   end;
  end else if (InsideK=(fSurfaceResolution-fSurfaceSub)) and (InsideJ=(fSurfaceResolution-fSurfaceSub)) then begin
   // A side of the square at the pole from the corner of the map: along the line of the corner to the last line within
   // the map or its alias over the fold, across to the line of the corner beyond the fold, along that to it, the border
   // of the squares of the surface the grid cuts (SurfaceSquareCut), whose cut no way changes there
   if (BeyondJ>InsideJ)=(Interior>0) then begin
    Stair:=fSurfaceResolution;
   end else begin
    Stair:=fSurfaceResolution-1;
   end;
   Steps:='';
   for Index:=InsideK+1 to Stair do begin
    Steps:=Steps+'r';
   end;
   for Index:=InsideJ+1 to BeyondJ do begin
    Steps:=Steps+'u';
   end;
   for Index:=Stair+1 to BeyondK do begin
    Steps:=Steps+'r';
   end;
  end else if Interior>0 then begin
   Steps:=FoldPathsAbove[fFoldPathIndex];
  end else begin
   Steps:=FoldPathsBelow[fFoldPathIndex];
  end;
  K:=InsideK;
  J:=InsideJ;
  Append(K,J);
  for Index:=1 to length(Steps) do begin
   case Steps[Index] of
    'r':begin
     inc(K);
    end;
    'u':begin
     inc(J);
    end;
    'd':begin
     inc(K);
     inc(J);
    end;
    else begin
     inc(K);
     dec(J);
    end;
   end;
   Append(K,J);
  end;
  if AlongX then begin
   Assert(fSurfacePath[result-1]=SurfaceIndex(BeyondK,BeyondJ));
  end else begin
   Assert(fSurfacePath[result-1]=SurfaceIndex(BeyondJ,BeyondK));
  end;
  if Reverse then begin
   for Index:=0 to (result div 2)-1 do begin
    Swap:=fSurfacePath[Index];
    fSurfacePath[Index]:=fSurfacePath[result-1-Index];
    fSurfacePath[result-1-Index]:=Swap;
   end;
  end;

 end;
end;

// Whether a square has a corner on the last column or the last row of corners of the map: its ring meets the surface
// over the folds there, where the triangles of its ring take their orientation from the order of its corners (which
// runs around it facing outwards in the coordinates of each of its parts, also over the folds) rather than from their
// positions, as a staircase of the surface around the squares in the last column may turn against the direction up
function TpvScene3DPlanetVolumeMesher.SquareAtFold(const aSquare:TSquare):Boolean;
var CornerIndex:TpvInt32;
begin
 result:=false;
 for CornerIndex:=0 to SquareCorners-1 do begin
  if ((aSquare.Corners[CornerIndex] mod TpvUInt32(fResolution))=TpvUInt32(fResolution-1)) or
     ((aSquare.Corners[CornerIndex] div TpvUInt32(fResolution))=TpvUInt32(fResolution-1)) then begin
   result:=true;
   exit;
  end;
 end;
end;

// The orientation of the corner triangle of two squares that share a side at a corner, from the order of the corners
// of the first (around it facing outwards): 1 where the first runs along the side towards the corner (the triangle is
// the ring of the first, the ring of the second, the corner), -1 where it runs along it away from the corner (the ring
// of the second, the ring of the first, the corner), 0 where it does both (two squares that share two sides at it)
function TpvScene3DPlanetVolumeMesher.CornerOrientation(const aFirst,aSecond:TSquare;const aCorner:TpvUInt32):TpvInt32;
type TSide=array[0..1] of TpvInt32;
     TSides=array[0..SquareSides-1] of TSide;
const Sides:TSides=((0,1),(1,3),(3,2),(2,0));
var SideIndex,Other:TpvInt32;
    From,Target:TpvUInt32;
    Towards,Away,FromShared,TargetShared:Boolean;
begin
 Towards:=false;
 Away:=false;
 for SideIndex:=0 to SquareSides-1 do begin
  From:=aFirst.Corners[Sides[SideIndex][0]];
  Target:=aFirst.Corners[Sides[SideIndex][1]];
  FromShared:=false;
  TargetShared:=false;
  for Other:=0 to SquareCorners-1 do begin
   if aSecond.Corners[Other]=From then begin
    FromShared:=true;
   end;
   if aSecond.Corners[Other]=Target then begin
    TargetShared:=true;
   end;
  end;
  if (Target=aCorner) and FromShared then begin
   Towards:=true;
  end;
  if (From=aCorner) and TargetShared then begin
   Away:=true;
  end;
 end;
 if Towards and (not Away) then begin
  result:=1;
 end else if Away and (not Towards) then begin
  result:=-1;
 end else begin
  result:=0;
 end;
end;

// The position and the normal of a corner of a triangle: a vertex of the block, or a vertex of the surface as the
// planet gives it (without anybody to ask: on the ground of its column, pointing outwards)
procedure TpvScene3DPlanetVolumeMesher.CornerPosition(const aIndex:TpvInt32;out aPosition,aNormal:TpvVector3D);
var Vertex:PVertex;
    Index,X,Y:TpvInt32;
begin
 if fRoot<>self then begin
  fRoot.CornerPosition(aIndex,aPosition,aNormal);
  exit;
 end;
 if aIndex>=0 then begin
  Vertex:=@fBlock.Vertices[aIndex];
  aPosition:=Vertex^.Position;
  aNormal:=Vertex^.Normal;
 end else begin
  Index:=-(aIndex+1);
  X:=Index mod fSurfaceResolution;
  Y:=Index div fSurfaceResolution;
  if assigned(fOnSurfaceVertex) then begin
   fOnSurfaceVertex(X,Y,aPosition,aNormal);
  end else begin
   aNormal:=TpvScene3DPlanetVolumeData.ColumnDirectionAt(X,Y,fSurfaceResolution);
   aPosition:=aNormal*fData.ColumnHeight((X*fFineResolution) div fSurfaceResolution,
                                         (Y*fFineResolution) div fSurfaceResolution);
  end;
 end;
end;

// Whether a triangle faces against the normals of its corners
function TpvScene3DPlanetVolumeMesher.IsFolded(const aA,aB,aC:TpvInt32):Boolean;
var PositionA,PositionB,PositionC,NormalA,NormalB,NormalC,Face:TpvVector3D;
begin
 CornerPosition(aA,PositionA,NormalA);
 CornerPosition(aB,PositionB,NormalB);
 CornerPosition(aC,PositionC,NormalC);
 Face:=(PositionB-PositionA).Cross(PositionC-PositionA);
 result:=(Face.Length>Double(1e-20)) and (Face.Dot(NormalA+NormalB+NormalC)<0.0);
end;

// Adds a triangle of three different corners to a sub-block, counting it where it folds
procedure TpvScene3DPlanetVolumeMesher.AddTriangle(const aA,aB,aC,aSubBlock:TpvInt32);
var Triangle:PTriangle;
begin
 if fRoot<>self then begin
  fRoot.AddTriangle(aA,aB,aC,aSubBlock);
  exit;
 end;
 if (aA=aB) or (aB=aC) or (aC=aA) then begin
  exit;
 end;
 if length(fBlock.Triangles)<=fBlock.CountTriangles then begin
  SetLength(fBlock.Triangles,(fBlock.CountTriangles*2)+16);
 end;
 Triangle:=@fBlock.Triangles[fBlock.CountTriangles];
 inc(fBlock.CountTriangles);
 Triangle^.Indices[0]:=aA;
 Triangle^.Indices[1]:=aB;
 Triangle^.Indices[2]:=aC;
 Triangle^.SubBlock:=aSubBlock;
 if IsFolded(aA,aB,aC) then begin
  inc(fBlock.CountFolded);
 end;
end;

// Adds a polygon of corners ordered around its edge and facing the air: a triangle as it is, a quad along the diagonal
// that folds less (of two that fold the same, the one with the smaller kink), and into four around its middle where
// both diagonals fold or a side is too short to choose a diagonal; more corners around a middle as well. The middle
// gets the key aCenterKey. For physics, use a fan where the cells around the edge have crossings in both
// directions along an axis. The mesh can turn back there, as at a thin wall. The test is independent of the
// order of the cells and of the rounding of their vertices and normals (pass 9 in planet_volume_cells.comp).
//procedure TpvScene3DPlanetVolumeMesher.AddPolygon(const aPolygon:TPolygon;const aCount:TpvInt32;
//                                                  const aCenterKey:TpvUInt64;const aSubBlock:TpvInt32);
procedure TpvScene3DPlanetVolumeMesher.AddPolygon(const aPolygon:TPolygon;const aCount:TpvInt32;
                                                  const aCenterKey:TpvUInt64;const aSubBlock:TpvInt32;const aPhysicsCrossings:TpvUInt32);
const MaximumBridges=4;
var Corners:TPolygon;
    Count,Index,Other,Center,FoldsFirst,FoldsSecond,CountBridges,CountSequence:TpvInt32;
    Position,Normal,CornerPositionValue,CornerNormal,P0,P1,P2,P3,N0,N1,N2,N3:TpvVector3D;
    KinkFirst,KinkSecond:TpvDouble;
    UseFan:Boolean;
    BridgeBefore,BridgeDropped:array[0..MaximumBridges-1] of TpvInt32;
    Sequence:array[0..MaximumBridges+1] of TpvInt32;

 // A sub-sample side can reverse the sign of a sliver's face in single precision. Keep both
 // corners and use the same center fan as for a folded quad, also in planet_volume_cells.comp.
 function ShortSide(const aA,aB:TpvVector3D):Boolean;
 const UnitLength=1.0/TpvScene3DPlanetVolumeData.SampleScale;
 var Edge:TpvVector3D;
 begin
  Edge:=aB-aA;
  result:=Edge.Dot(Edge)<(UnitLength*UnitLength);
 end;

 // The cosine between the faces of two triangles
 function Kink(const aA,aB,aC,aD,aE,aF:TpvVector3D):TpvDouble;
 var FaceA,FaceB:TpvVector3D;
 begin
  FaceA:=(aB-aA).Cross(aC-aA);
  FaceB:=(aE-aD).Cross(aF-aD);
  if (FaceA.Length>Double(1e-20)) and (FaceB.Length>Double(1e-20)) then begin
   result:=FaceA.Normalize.Dot(FaceB.Normalize);
  end else begin
   result:=1.0;
  end;
 end;

 // Whether two corners are one: the same, or at the same place within a hundredth of a millimeter
 function SameCorner(const aA,aB:TpvInt32):Boolean;
 var PositionA,PositionB,NormalA,NormalB:TpvVector3D;
 begin
  if aA=aB then begin
   result:=true;
  end else if fPhysicsSurface then begin
   // Distinct references stay distinct until RemoveFacingPairs, so a rounded distance
   // cannot change the number of corners before the center decision.
   result:=false;
  end else begin
   CornerPosition(aA,PositionA,NormalA);
   CornerPosition(aB,PositionB,NormalB);
   result:=(PositionA-PositionB).Length<=Double(1e-5);
  end;
 end;

begin
 // The same ring vertex at two opposite corners of four (finer cells of one coarse square around an edge at the pole,
 // see BandProvider): a way there and back on both sides, no polygon
 if (aCount=4) and
    (((aPolygon[0]=aPolygon[2]) and ((fBlock.Vertices[aPolygon[0]].Key shr 62)=VertexKindRing)) or
     ((aPolygon[1]=aPolygon[3]) and ((fBlock.Vertices[aPolygon[1]].Key shr 62)=VertexKindRing))) then begin
  exit;
 end;
 // Without corners that repeat one after the other, also two vertices at the same place (the mirrored vertices of the
 // cells of the middle of a fold), as polygonSameCorner of planet_volume_cells.comp
 // A vertex left out that way is no other corner (its neighbours still use it), so it is kept in the mesh by a bridge
 // without area between the corner before it and the one after it, which keeps the edges of the mesh paired (the
 // physics leaves such triangles out, see TpvScene3DPlanetVolumePhysicsTileBuilder.RemoveFacingPairs)
 Corners:=nil;
 SetLength(Corners,aCount);
 Count:=0;
 CountBridges:=0;
 for Index:=0 to aCount-1 do begin
  if (Count=0) or not SameCorner(Corners[Count-1],aPolygon[Index]) then begin
   Corners[Count]:=aPolygon[Index];
   inc(Count);
  end else begin
   if (Corners[Count-1]<>aPolygon[Index]) and (CountBridges<MaximumBridges) then begin
    BridgeBefore[CountBridges]:=Count-1;
    BridgeDropped[CountBridges]:=aPolygon[Index];
    inc(CountBridges);
   end;
  end;
 end;
 while (Count>1) and SameCorner(Corners[Count-1],Corners[0]) do begin
  if (Corners[Count-1]<>Corners[0]) and (Count>2) and (CountBridges<MaximumBridges) then begin
   BridgeBefore[CountBridges]:=Count-2;
   BridgeDropped[CountBridges]:=Corners[Count-1];
   inc(CountBridges);
  end;
  dec(Count);
 end;
 if Count<3 then begin
  // Fewer than three places left (a polygon across the middle of a fold, between two pairs of mirrored vertices): the
  // corners as they were, without area, as a fan, so that the edges of the mesh stay paired
  if (Count=2) and (CountBridges>0) then begin
   CountSequence:=0;
   for Index:=0 to Count-1 do begin
    Sequence[CountSequence]:=Corners[Index];
    inc(CountSequence);
    for Other:=0 to CountBridges-1 do begin
     if BridgeBefore[Other]=Index then begin
      Sequence[CountSequence]:=BridgeDropped[Other];
      inc(CountSequence);
     end;
    end;
   end;
   for Index:=1 to CountSequence-2 do begin
    AddTriangle(Sequence[0],Sequence[Index],Sequence[Index+1],aSubBlock);
   end;
  end;
  exit;
 end;
 for Index:=0 to CountBridges-1 do begin
  if BridgeBefore[Index]<Count then begin
   AddTriangle(Corners[BridgeBefore[Index]],BridgeDropped[Index],Corners[(BridgeBefore[Index]+1) mod Count],aSubBlock);
  end;
 end;

 if Count=3 then begin
  AddTriangle(Corners[0],Corners[1],Corners[2],aSubBlock);
  exit;
 end;

 if Count=4 then begin
  CornerPosition(Corners[0],P0,N0);
  CornerPosition(Corners[1],P1,N1);
  CornerPosition(Corners[2],P2,N2);
  CornerPosition(Corners[3],P3,N3);
  FoldsFirst:=(Ord(IsFolded(Corners[0],Corners[1],Corners[2])) and 1)+
              (Ord(IsFolded(Corners[0],Corners[2],Corners[3])) and 1);
  FoldsSecond:=(Ord(IsFolded(Corners[0],Corners[1],Corners[3])) and 1)+
               (Ord(IsFolded(Corners[1],Corners[2],Corners[3])) and 1);
  //if (FoldsFirst=0) or (FoldsSecond=0) then begin
{ if ((FoldsFirst=0) or (FoldsSecond=0)) and
     not (ShortSide(P0,P1) or ShortSide(P1,P2) or ShortSide(P2,P3) or ShortSide(P3,P0)) then begin}
  if fPhysicsSurface then begin
   UseFan:=(aPhysicsCrossings and (aPhysicsCrossings shr 3) and 7)<>0;
  end else begin
   UseFan:=((FoldsFirst<>0) and (FoldsSecond<>0)) or
           ShortSide(P0,P1) or ShortSide(P1,P2) or ShortSide(P2,P3) or ShortSide(P3,P0);
  end;
  if not UseFan then begin
   KinkFirst:=Kink(P0,P1,P2,P0,P2,P3);
   KinkSecond:=Kink(P0,P1,P3,P1,P2,P3);
   // Kinks within KinkTolerance of each other count as the same (a flat quad, whose kinks single and double precision
   // tell apart by their rounding alone), so that the CPU and the GPU split it along the same diagonal, the first one
   if (FoldsFirst<FoldsSecond) or ((FoldsFirst=FoldsSecond) and (KinkFirst>=(KinkSecond-KinkTolerance))) then begin
    AddTriangle(Corners[0],Corners[1],Corners[2],aSubBlock);
    AddTriangle(Corners[0],Corners[2],Corners[3],aSubBlock);
   end else begin
    AddTriangle(Corners[0],Corners[1],Corners[3],aSubBlock);
    AddTriangle(Corners[1],Corners[2],Corners[3],aSubBlock);
   end;
   exit;
  end;
  inc(fRoot.fBlock.CountQuartered);
 end;

 // Around the middle
 Position:=TpvVector3D.Create(0.0,0.0,0.0);
 Normal:=TpvVector3D.Create(0.0,0.0,0.0);
 for Index:=0 to Count-1 do begin
  CornerPosition(Corners[Index],CornerPositionValue,CornerNormal);
  Position:=Position+CornerPositionValue;
  Normal:=Normal+CornerNormal;
 end;
 if Normal.Length>Double(1e-20) then begin
  Normal:=Normal.Normalize;
 end else begin
  Normal:=Position.Normalize;
 end;
 Center:=AddVertex(aCenterKey,Position*(1.0/Count),Normal);
 for Index:=0 to Count-1 do begin
  AddTriangle(Corners[Index],Corners[(Index+1) mod Count],Center,aSubBlock);
 end;
end;

// The sub-block of a cell of the current block
function TpvScene3DPlanetVolumeMesher.SubBlockOf(const aX,aY,aZ:TpvInt32):TpvInt32;
var LocalX,LocalY,LocalZ:TpvInt32;
begin
 LocalX:=Min(Max(aX-(fBlockX*BlockCells),0),BlockCells-1) div SubBlockCells;
 LocalY:=Min(Max(aY-(fBlockY*BlockCells),0),BlockCells-1) div SubBlockCells;
 LocalZ:=Min(Max(aZ-(fBlockZ*BlockCells),0),BlockCells-1) div SubBlockCells;
 result:=(((LocalZ*SubBlocksPerAxis)+LocalY)*SubBlocksPerAxis)+LocalX;
end;

// The keys of the cells around an edge between two samples: for a radial edge the cells of all squares around its
// corner, for an edge along the surface the cells of the squares that have it as a side, one layer under and one
// over it, each once
function TpvScene3DPlanetVolumeMesher.IncidentCells(const aSampleA,aSampleB:TpvUInt64;out aCells:TCellKeys):TpvInt32;
var CornerA,CornerB:TpvUInt32;
    LevelA,LevelB,CountSquares,SquareIndex,IndexA,IndexB,CornerIndex,Layer,Other:TpvInt32;
    Squares:TSquareKeys;
    Square:TSquare;
    Key:TpvUInt64;
    Known:Boolean;
begin
 aCells:=nil;
 result:=0;
 CornerA:=TpvUInt32(aSampleA shr 10);
 CornerB:=TpvUInt32(aSampleB shr 10);
 LevelA:=TpvInt32(aSampleA and $3ff);
 LevelB:=TpvInt32(aSampleB and $3ff);
 CountSquares:=SquaresAroundCorner(CornerA,Squares);
 for SquareIndex:=0 to CountSquares-1 do begin
  Square:=SquareAt(TpvInt32(Squares[SquareIndex] mod TpvUInt32(fResolution)),
                   TpvInt32(Squares[SquareIndex] div TpvUInt32(fResolution)));
  if not Square.Valid then begin
   continue;
  end;
  if CornerA<>CornerB then begin
   IndexA:=-1;
   IndexB:=-1;
   for CornerIndex:=0 to SquareCorners-1 do begin
    if Square.Corners[CornerIndex]=CornerA then begin
     IndexA:=CornerIndex;
    end;
    if Square.Corners[CornerIndex]=CornerB then begin
     IndexB:=CornerIndex;
    end;
   end;
   if (IndexA<0) or (IndexB<0) or (((IndexA xor IndexB)<>1) and ((IndexA xor IndexB)<>2)) then begin
    continue;
   end;
  end;
  for Layer:=0 to 1 do begin
   if CornerA=CornerB then begin
    if Layer=1 then begin
     break;
    end;
    Other:=Min(LevelA,LevelB);
   end else begin
    Other:=LevelA-Layer;
   end;
   if (Other<0) or (Other>=fCountCells) then begin
    continue;
   end;
   Key:=CellKey(Square,Other);
   Known:=false;
   for CornerIndex:=0 to result-1 do begin
    if aCells[CornerIndex]=Key then begin
     Known:=true;
     break;
    end;
   end;
   if not Known then begin
    if length(aCells)<=result then begin
     SetLength(aCells,(result*2)+16);
    end;
    aCells[result]:=Key;
    inc(result);
   end;
  end;
 end;
end;

// Whether a cell of the grid of this level lies within the band of its square of the grid of the meshing that is not
// worked on, and then its vertex for every edge (aVertex): the ring vertex of that square where it is cut, none else
// (there the surface of the height map is the surface). The square of the grid of the meshing the cell lies in by its
// coordinates shifted by the level (the last corner of a fold moved inwards as VolumeSquareCutForSurface does), as
// that grid finds it (mirrored and merged squares); the cell within the band where it overlaps the levels of the band
// of fine samples, not where it only touches them (the ceiling of a room right under the band, the body right over
// it), on every level alike, so that finer cells of one square of the meshing give the one ring of that square.
function TpvScene3DPlanetVolumeMesher.BandProvider(const aCell:PCell;out aVertex:TpvInt32):Boolean;
var X,Y,Low,High:TpvInt32;
    Square:TSquare;
begin
 result:=false;
 aVertex:=-1;
 X:=aCell^.Square.X shr fLevel;
 Y:=aCell^.Square.Y shr fLevel;
 if (X=(fRoot.fResolution-1)) and ((Y*2)=(fRoot.fResolution-2)) then begin
  dec(X);
 end else if (Y=(fRoot.fResolution-1)) and ((X*2)=(fRoot.fResolution-2)) then begin
  dec(Y);
 end;
 Square:=fRoot.SquareAt(X,Y);
 if Square.Valid and fRoot.SquareBand(Square.X,Square.Y,Low,High) and
    (((aCell^.Z+1)*fStep)>Low) and ((aCell^.Z*fStep)<High) and
    not fRoot.SquareSpecial(Square.X,Square.Y) then begin
  if fRoot.SquareCut(Square.X,Square.Y) then begin
   aVertex:=fRoot.RingVertex(Square);
  end;
  result:=true;
 end;
end;

// The vertex a cell gives for its edge between two samples: within the band of its square the vertex of dual
// contouring for a special square, the ring vertex for another cut square and none for a square that is not cut
// (there the surface of the height map is the surface, see BandProvider); outside of the band always the vertex of
// dual contouring
function TpvScene3DPlanetVolumeMesher.CellVertexForEdge(const aCell:PCell;const aSampleA,aSampleB:TpvUInt64):TpvInt32;
var EdgeIndex,Edge:TpvInt32;
    //BandLow,BandHigh:TpvInt32;
    //Square:TSquare;
    SampleFrom,SampleTo:TpvUInt64;
begin
 result:=-1;
 Edge:=-1;
 for EdgeIndex:=0 to CellEdges-1 do begin
  SampleFrom:=aCell^.Samples[EdgeCorners[EdgeIndex][0]];
  SampleTo:=aCell^.Samples[EdgeCorners[EdgeIndex][1]];
  if ((SampleFrom=aSampleA) and (SampleTo=aSampleB)) or ((SampleFrom=aSampleB) and (SampleTo=aSampleA)) then begin
   Edge:=EdgeIndex;
   break;
  end;
 end;
 if Edge<0 then begin
  exit;
 end;
 {Square:=aCell^.Square;
 // The cells of the finer grids of a split lie outside of the band or in the band of a square that is worked on (see
 // RootSplittable)
 if (fLevel=0) and BandCells(Square,BandLow,BandHigh) and (aCell^.Z>=BandLow) and (aCell^.Z<=BandHigh) then begin
  if not SquareSpecial(Square.X,Square.Y) then begin
   if SquareCut(Square.X,Square.Y) then begin
    result:=RingVertex(Square);
   end;
   exit;
  end;
 end;}
 if BandProvider(aCell,result) then begin
  exit;
 end;
 if not aCell^.Computed then begin
  ComputeCellVertices(aCell);
 end;
 result:=aCell^.EdgeVertices[Edge];
end;

// The polygons of the crossed edges of a cell that this cell owns (of the cells around an edge the one with the
// lowest key), each ordered by the angle of the cells around the edge, facing from its earth end to its air end
procedure TpvScene3DPlanetVolumeMesher.MeshEdges(const aCell:PCell);
type TStatuses=array of TpvInt32;
var EdgeIndex,CountCells,CellIndex,Other,CountCorners,Status,AncestorLevel,Shift:TpvInt32;
    SampleA,SampleB,SampleEarth,SampleAir,Owner:TpvUInt64;
    Cells:TCellKeys;
    Around:TCellKeys;
    Angles:TAngles;
    Corners:TPolygon;
    Statuses,AroundStatuses:TStatuses;
    Axis,Middle,FirstAxis,SecondAxis,Offset,Center:TpvVector3D;
    Cell:PCell;
    Square:TSquare;
    SwapKey:TpvUInt64;
    SwapAngle:TpvDouble;
    SwapStatus:TpvInt32;
    PhysicsCrossings:TpvUInt32;
    Split,Minimal:Boolean;
    Ancestor:TpvScene3DPlanetVolumeMesher;
begin
 Angles:=nil;
 Corners:=nil;
 Around:=nil;
 Statuses:=nil;
 AroundStatuses:=nil;
 Split:=(fRoot.fMeshMode<>TMeshMode.Rigid) and (fRoot.fCountLevels>1);
 for EdgeIndex:=0 to CellEdges-1 do begin
  if (aCell^.Values[EdgeCorners[EdgeIndex][0]]<0.0)=(aCell^.Values[EdgeCorners[EdgeIndex][1]]<0.0) then begin
   continue;
  end;
  SampleA:=aCell^.Samples[EdgeCorners[EdgeIndex][0]];
  SampleB:=aCell^.Samples[EdgeCorners[EdgeIndex][1]];

  // The cells around the edge, and whether this one owns it. Where the cells are split, each cell of this grid around
  // the edge is a cell of the mesh itself (0), lies within a coarser cell of the mesh (the count of the levels up to
  // it), or is split itself (below zero): then the edge is no edge of the mesh (the finer cells mesh its parts), and
  // else the owner is the lowest of the cells of the mesh of this grid around it (the coarser cells around it stand
  // there with their one vertex, as two corners of the polygon where the edge lies within a face of theirs, which
  // makes it a triangle).
  CountCells:=IncidentCells(SampleA,SampleB,Cells);
  if length(Statuses)<CountCells then begin
   SetLength(Statuses,(CountCells*2)+16);
  end;
  Minimal:=true;
  for CellIndex:=0 to CountCells-1 do begin
   if Split then begin
    Statuses[CellIndex]:=fRoot.LeafStatus(fLevel,
                                          TpvInt32((Cells[CellIndex] shr 10) mod TpvUInt64(fResolution)),
                                          TpvInt32((Cells[CellIndex] shr 10) div TpvUInt64(fResolution)),
                                          TpvInt32(Cells[CellIndex] and $3ff));
    if Statuses[CellIndex]<0 then begin
     Minimal:=false;
    end;
   end else begin
    Statuses[CellIndex]:=0;
   end;
  end;
  if not Minimal then begin
   continue;
  end;
  Owner:=High(TpvUInt64);
  for CellIndex:=0 to CountCells-1 do begin
   if (Statuses[CellIndex]=0) and (Cells[CellIndex]<Owner) then begin
    Owner:=Cells[CellIndex];
   end;
  end;
  if (Owner<>aCell^.Key) or (CountCells<3) then begin
   continue;
  end;

  // The axis from the earth end to the air end, and the cells ordered around it
  if aCell^.Values[EdgeCorners[EdgeIndex][0]]<0.0 then begin
   SampleEarth:=SampleA;
   SampleAir:=SampleB;
  end else begin
   SampleEarth:=SampleB;
   SampleAir:=SampleA;
  end;
  Axis:=(SamplePosition(SampleAir)-SamplePosition(SampleEarth)).Normalize;
  Middle:=(SamplePosition(SampleAir)+SamplePosition(SampleEarth))*0.5;
  if abs(Axis.x)<0.9 then begin
   FirstAxis:=Axis.Cross(TpvVector3D.Create(1.0,0.0,0.0)).Normalize;
  end else begin
   FirstAxis:=Axis.Cross(TpvVector3D.Create(0.0,1.0,0.0)).Normalize;
  end;
  SecondAxis:=Axis.Cross(FirstAxis);
  if length(Around)<CountCells then begin
   SetLength(Around,(CountCells*2)+16);
   SetLength(Angles,(CountCells*2)+16);
   SetLength(Corners,(CountCells*2)+16);
   SetLength(AroundStatuses,(CountCells*2)+16);
  end;
  for CellIndex:=0 to CountCells-1 do begin
   Square:=SquareAt(TpvInt32((Cells[CellIndex] shr 10) mod TpvUInt64(fResolution)),
                    TpvInt32((Cells[CellIndex] shr 10) div TpvUInt64(fResolution)));
   Cell:=CellAt(Square,TpvInt32(Cells[CellIndex] and $3ff));
   Center:=CellMap(Cell,0.5,0.5,0.5);
   Offset:=Center-Middle;
   Around[CellIndex]:=Cells[CellIndex];
   AroundStatuses[CellIndex]:=Statuses[CellIndex];
   Angles[CellIndex]:=ArcTan2(Offset.Dot(SecondAxis),Offset.Dot(FirstAxis));
  end;
  for CellIndex:=1 to CountCells-1 do begin
   Other:=CellIndex;
   while (Other>0) and (Angles[Other-1]>Angles[Other]) do begin
    SwapKey:=Around[Other];
    Around[Other]:=Around[Other-1];
    Around[Other-1]:=SwapKey;
    SwapStatus:=AroundStatuses[Other];
    AroundStatuses[Other]:=AroundStatuses[Other-1];
    AroundStatuses[Other-1]:=SwapStatus;
    SwapAngle:=Angles[Other];
    Angles[Other]:=Angles[Other-1];
    Angles[Other-1]:=SwapAngle;
    dec(Other);
   end;
  end;

  // The polygon of their vertices, none if a cell has none for this edge. The vertices of every cell around the edge
  // are worked out either way, so that which cells of a block have their vertices worked out does not depend on the
  // order around the edge (the GPU works them out for the same cells). A cell within a coarser cell of the mesh gives
  // the vertex of that one (AncestorVertex), where the edge lies on its side or within it.
  CountCorners:=0;
  PhysicsCrossings:=0;
  for CellIndex:=0 to CountCells-1 do begin
   Status:=AroundStatuses[CellIndex];
   if Status>0 then begin
    AncestorLevel:=fLevel-Status;
    Ancestor:=fRoot.fLevelMeshers[AncestorLevel];
    Shift:=Status;
    Square:=Ancestor.SquareAt(TpvInt32((Around[CellIndex] shr 10) mod TpvUInt64(fResolution)) shr Shift,
                              TpvInt32((Around[CellIndex] shr 10) div TpvUInt64(fResolution)) shr Shift);
    Cell:=Ancestor.CellAt(Square,TpvInt32(Around[CellIndex] and $3ff) shr Shift);
    //Corners[CellIndex]:=Ancestor.AncestorVertex(Cell,Middle);
    Corners[CellIndex]:=Ancestor.AncestorVertex(Cell,SampleA,SampleB,fResolution,Shift);
   end else begin
    Square:=SquareAt(TpvInt32((Around[CellIndex] shr 10) mod TpvUInt64(fResolution)),
                     TpvInt32((Around[CellIndex] shr 10) div TpvUInt64(fResolution)));
    Cell:=CellAt(Square,TpvInt32(Around[CellIndex] and $3ff));
    Corners[CellIndex]:=CellVertexForEdge(Cell,SampleA,SampleB);
   end;
   if (CountCorners>=0) and (Corners[CellIndex]>=0) then begin
    if fPhysicsSurface and ((fRoot.fBlock.Vertices[Corners[CellIndex]].Key shr 62)=VertexKindCell) then begin
     PhysicsCrossings:=PhysicsCrossings or Cell^.PhysicsCrossings;
    end;
    inc(CountCorners);
   end else begin
    CountCorners:=-1;
   end;
  end;
  if CountCorners>=3 then begin
   // The middle keyed by the owner with the level of its grid, as the vertices of the cells; in the sub-block of the
   // cell of the mesher itself the owner lies in
   //AddPolygon(Corners,CountCorners,(TpvUInt64(VertexKindCenter) shl 62) or (aCell^.Key shl 4) or TpvUInt64(EdgeIndex),
   //           SubBlockOf(aCell^.Square.X,aCell^.Square.Y,aCell^.Z));
   fRoot.AddPolygon(Corners,CountCorners,
                    (TpvUInt64(VertexKindCenter) shl 62) or (TpvUInt64(fLevel) shl 58) or (aCell^.Key shl 4) or TpvUInt64(EdgeIndex),
                    fRoot.SubBlockOf(aCell^.Square.X shr fLevel,aCell^.Square.Y shr fLevel,aCell^.Z shr fLevel),
                    PhysicsCrossings);
  end;
 end;
end;

// The vertex of a cell of the mesh for an edge of a finer grid on its side or within it (MeshEdges): within the band of
// its square as CellVertexForEdge (the ring vertex for a cut square that is not worked on, none for a square that is
// not cut), else its vertex of dual contouring. A cell next to a finer one keeps the topology (RootSplittable,
// TopologyKept) and has one vertex then; else of its vertices the one of its crossed edge nearest to the middle of the
// edge (the samples aSampleA and aSampleB of the grid of aResolution corners per axis, aShift levels finer), measured
// in the coordinates of the cell on that finer grid doubled, in integers (as the GPU measures it, pass 4), the first
// of those as near; none where it has no crossed edge.
//function TpvScene3DPlanetVolumeMesher.AncestorVertex(const aCell:PCell;const aPosition:TpvVector3D):TpvInt32;
function TpvScene3DPlanetVolumeMesher.AncestorVertex(const aCell:PCell;const aSampleA,aSampleB:TpvUInt64;
                                                     const aResolution,aShift:TpvInt32):TpvInt32;
var EdgeIndex,MiddleX,MiddleY,MiddleZ,CornerA,CornerB,DeltaX,DeltaY,DeltaZ:TpvInt32;
    //BandLow,BandHigh:TpvInt32;
    Distance,BestDistance:TpvInt64;
    CornerKeyA,CornerKeyB:TpvUInt32;
    //Square:TSquare;
begin
 result:=-1;
 {Square:=aCell^.Square;
 if (fLevel=0) and BandCells(Square,BandLow,BandHigh) and (aCell^.Z>=BandLow) and (aCell^.Z<=BandHigh) then begin
  if not SquareSpecial(Square.X,Square.Y) then begin
   if SquareCut(Square.X,Square.Y) then begin
    result:=RingVertex(Square);
   end;
   exit;
  end;
 end;}
 if BandProvider(aCell,result) then begin
  exit;
 end;
 if not aCell^.Computed then begin
  ComputeCellVertices(aCell);
 end;
 // Twice the middle of the edge, relative to the cell, on the finer grid
 CornerKeyA:=TpvUInt32(aSampleA shr 10);
 CornerKeyB:=TpvUInt32(aSampleB shr 10);
 MiddleX:=(TpvInt32(CornerKeyA mod TpvUInt32(aResolution))+TpvInt32(CornerKeyB mod TpvUInt32(aResolution)))-
          (aCell^.Square.X shl (aShift+1));
 MiddleY:=(TpvInt32(CornerKeyA div TpvUInt32(aResolution))+TpvInt32(CornerKeyB div TpvUInt32(aResolution)))-
          (aCell^.Square.Y shl (aShift+1));
 MiddleZ:=(TpvInt32(aSampleA and $3ff)+TpvInt32(aSampleB and $3ff))-(aCell^.Z shl (aShift+1));
 BestDistance:=0;
 for EdgeIndex:=0 to CellEdges-1 do begin
  if aCell^.EdgeVertices[EdgeIndex]>=0 then begin
   CornerA:=EdgeCorners[EdgeIndex][0];
   CornerB:=EdgeCorners[EdgeIndex][1];
   DeltaX:=MiddleX-(((CornerA and 1)+(CornerB and 1)) shl aShift);
   DeltaY:=MiddleY-((((CornerA shr 1) and 1)+((CornerB shr 1) and 1)) shl aShift);
   DeltaZ:=MiddleZ-(((CornerA shr 2)+(CornerB shr 2)) shl aShift);
   Distance:=(TpvInt64(DeltaX)*DeltaX)+(TpvInt64(DeltaY)*DeltaY)+(TpvInt64(DeltaZ)*DeltaZ);
   if (result<0) or (Distance<BestDistance) then begin
    result:=aCell^.EdgeVertices[EdgeIndex];
    BestDistance:=Distance;
   end;
  end;
 end;
end;

// The ring of a cut square that is not special: a fan from its ring vertex to the exact vertices of the surface along
// each side towards a square that is not cut (two triangles per side where a square of the volume is two squares of
// the surface), and at each corner where not all squares around are cut a triangle per pair of neighboring cut
// squares to the vertex of the surface at that corner; the corner triangles belong to the cut square around the
// corner with the lowest key
procedure TpvScene3DPlanetVolumeMesher.MeshRing(const aSquare:TSquare);
type TSide=array[0..1] of TpvInt32;
     TSides=array[0..SquareSides-1] of TSide;
const Sides:TSides=((0,1),(1,3),(3,2),(2,0));
var SideIndex,CornerA,CornerB,CountSquares,SquareIndex,Other,Index,BandLow,BandHigh,SubBlock,Ring,CountCut:TpvInt32;
    CountPath,First,Second,CornerIndex,Owner,RingA,RingB,Surface,Orientation:TpvInt32;
    Squares:TSquareKeys;
    Around:TSquareKeys;
    Angles:TAngles;
    Square,Neighbor,SquareA,SquareB:TSquare;
    Up,Position,PositionA,PositionB,PositionC,Offset,FirstAxis,SecondAxis,Center:TpvVector3D;
    Directions:TSquareDirections;
    HasNeighbor,AllCut,AtFold:Boolean;
    SwapKey:TpvUInt32;
    SwapAngle:TpvDouble;

 // Adds a triangle facing outwards
 procedure AddUpward(const aA,aB,aC:TpvInt32);
 var NormalA,NormalB,NormalC:TpvVector3D;
 begin
  CornerPosition(aA,PositionA,NormalA);
  CornerPosition(aB,PositionB,NormalB);
  CornerPosition(aC,PositionC,NormalC);
  if ((PositionB-PositionA).Cross(PositionC-PositionA)).Dot(Up)>=0.0 then begin
   AddTriangle(aA,aB,aC,SubBlock);
  end else begin
   AddTriangle(aA,aC,aB,SubBlock);
  end;
 end;

 // Whether two squares share a side
 function ShareSide(const aA,aB:TSquare):Boolean;
 var IndexA,IndexB,Shared:TpvInt32;
 begin
  Shared:=0;
  for IndexA:=0 to SquareCorners-1 do begin
   for IndexB:=0 to SquareCorners-1 do begin
    if aA.Corners[IndexA]=aB.Corners[IndexB] then begin
     inc(Shared);
    end;
   end;
  end;
  result:=Shared>=2;
 end;

begin
 BandCells(aSquare,BandLow,BandHigh);
 SubBlock:=SubBlockOf(aSquare.X,aSquare.Y,BandLow);
 Ring:=RingVertex(aSquare);
 Directions:=SquareDirections(aSquare);
 Up:=(Directions[0]+Directions[1]+Directions[2]+Directions[3]).Normalize;
 AtFold:=SquareAtFold(aSquare);

 // The fan along each side towards a square that is not cut, along the vertices of the surface of the side (in the
 // order of the corners around the square, so that its triangles face outwards where they take that order)
 for SideIndex:=0 to SquareSides-1 do begin
  CornerA:=Sides[SideIndex][0];
  CornerB:=Sides[SideIndex][1];
  HasNeighbor:=false;
  CountSquares:=SquaresAroundCorner(aSquare.Corners[CornerA],Squares);
  for SquareIndex:=0 to CountSquares-1 do begin
   if Squares[SquareIndex]=aSquare.Key then begin
    continue;
   end;
   Neighbor:=SquareAt(TpvInt32(Squares[SquareIndex] mod TpvUInt32(fResolution)),
                      TpvInt32(Squares[SquareIndex] div TpvUInt32(fResolution)));
   for Other:=0 to SquareCorners-1 do begin
    if Neighbor.Corners[Other]=aSquare.Corners[CornerB] then begin
     HasNeighbor:=SquareCut(Neighbor.X,Neighbor.Y);
     break;
    end;
   end;
   if HasNeighbor then begin
    break;
   end;
  end;
  if HasNeighbor then begin
   continue;
  end;
  CountPath:=SurfaceSidePath(aSquare,CornerA,CornerB);
  for Index:=0 to CountPath-2 do begin
   First:=fSurfacePath[Index];
   Second:=fSurfacePath[Index+1];
   if AtFold then begin
    AddTriangle(-(First+1),-(Second+1),Ring,SubBlock);
   end else begin
    AddUpward(-(First+1),-(Second+1),Ring);
   end;
  end;
 end;

 // The corner triangles where not all squares around a corner are cut
 Angles:=nil;
 Around:=nil;
 for CornerIndex:=0 to SquareCorners-1 do begin
  CountSquares:=SquaresAroundCorner(aSquare.Corners[CornerIndex],Squares);
  AllCut:=true;
  Owner:=-1;
  CountCut:=0;
  for SquareIndex:=0 to CountSquares-1 do begin
   Square:=SquareAt(TpvInt32(Squares[SquareIndex] mod TpvUInt32(fResolution)),
                    TpvInt32(Squares[SquareIndex] div TpvUInt32(fResolution)));
   if SquareCut(Square.X,Square.Y) then begin
    inc(CountCut);
    if (Owner<0) or (Squares[SquareIndex]<TpvUInt32(Owner)) then begin
     Owner:=TpvInt32(Squares[SquareIndex]);
    end;
   end else begin
    AllCut:=false;
   end;
  end;
  if AllCut or (TpvUInt32(Owner)<>aSquare.Key) or (CountCut<2) then begin
   continue;
  end;

  // The squares around the corner in their order around its direction
  Position:=SamplePosition(SampleKey(aSquare.Corners[CornerIndex],0)).Normalize;
  if abs(Position.x)<0.9 then begin
   FirstAxis:=Position.Cross(TpvVector3D.Create(1.0,0.0,0.0)).Normalize;
  end else begin
   FirstAxis:=Position.Cross(TpvVector3D.Create(0.0,1.0,0.0)).Normalize;
  end;
  SecondAxis:=Position.Cross(FirstAxis);
  if length(Around)<CountSquares then begin
   SetLength(Around,(CountSquares*2)+16);
   SetLength(Angles,(CountSquares*2)+16);
  end;
  for SquareIndex:=0 to CountSquares-1 do begin
   Square:=SquareAt(TpvInt32(Squares[SquareIndex] mod TpvUInt32(fResolution)),
                    TpvInt32(Squares[SquareIndex] div TpvUInt32(fResolution)));
   Directions:=SquareDirections(Square);
   Center:=(Directions[0]+Directions[1]+Directions[2]+Directions[3])*0.25;
   Offset:=Center-Position;
   Around[SquareIndex]:=Squares[SquareIndex];
   Angles[SquareIndex]:=ArcTan2(Offset.Dot(SecondAxis),Offset.Dot(FirstAxis));
  end;
  for SquareIndex:=1 to CountSquares-1 do begin
   Other:=SquareIndex;
   while (Other>0) and (Angles[Other-1]>Angles[Other]) do begin
    SwapKey:=Around[Other];
    Around[Other]:=Around[Other-1];
    Around[Other-1]:=SwapKey;
    SwapAngle:=Angles[Other];
    Angles[Other]:=Angles[Other-1];
    Angles[Other-1]:=SwapAngle;
    dec(Other);
   end;
  end;

  // A triangle per pair of neighboring cut squares
  for SquareIndex:=0 to CountSquares-1 do begin
   if (CountSquares=2) and (SquareIndex=1) then begin
    break;
   end;
   SquareA:=SquareAt(TpvInt32(Around[SquareIndex] mod TpvUInt32(fResolution)),
                     TpvInt32(Around[SquareIndex] div TpvUInt32(fResolution)));
   SquareB:=SquareAt(TpvInt32(Around[(SquareIndex+1) mod CountSquares] mod TpvUInt32(fResolution)),
                     TpvInt32(Around[(SquareIndex+1) mod CountSquares] div TpvUInt32(fResolution)));
   if SquareCut(SquareA.X,SquareA.Y) and SquareCut(SquareB.X,SquareB.Y) and ShareSide(SquareA,SquareB) then begin
    RingA:=RingVertex(SquareA);
    RingB:=RingVertex(SquareB);
    Surface:=-(SurfaceIndex(TpvInt32(aSquare.Corners[CornerIndex] mod TpvUInt32(fResolution))*fSurfaceSub,
                            TpvInt32(aSquare.Corners[CornerIndex] div TpvUInt32(fResolution))*fSurfaceSub)+1);
    if SquareAtFold(SquareA) or SquareAtFold(SquareB) then begin
     Orientation:=CornerOrientation(SquareA,SquareB,aSquare.Corners[CornerIndex]);
    end else begin
     Orientation:=0;
    end;
    if Orientation>0 then begin
     AddTriangle(RingA,RingB,Surface,SubBlock);
    end else if Orientation<0 then begin
     AddTriangle(RingB,RingA,Surface,SubBlock);
    end else begin
     AddUpward(RingA,RingB,Surface);
    end;
   end;
  end;
 end;
end;

// The meshlets of the block: the triangles of each sub-block in order, split greedily wherever the next triangle
// would bring more than the vertices or triangles a meshlet holds; with their bounds and the bounds of the block
procedure TpvScene3DPlanetVolumeMesher.BuildMeshlets;
var Ordered:TTriangles;
    CountOrdered,SubBlock,TriangleIndex,CornerIndex,NewVertices,MeshletIndex:TpvInt32;
    Triangle:PTriangle;
    Meshlet:PMeshlet;
    Position,Normal:TpvVector3D;
    Key:TpvUInt64;
    Radius:TpvDouble;

 // Starts a new meshlet with the next ordered triangle
 procedure StartMeshlet;
 begin
  if length(fBlock.Meshlets)<=fBlock.CountMeshlets then begin
   SetLength(fBlock.Meshlets,(fBlock.CountMeshlets*2)+16);
  end;
  Meshlet:=@fBlock.Meshlets[fBlock.CountMeshlets];
  inc(fBlock.CountMeshlets);
  Meshlet^.FirstTriangle:=CountOrdered;
  Meshlet^.CountTriangles:=0;
  Meshlet^.CountVertices:=0;
  fMeshletTable.Clear;
 end;

begin
 Ordered:=nil;
 SetLength(Ordered,Max(fBlock.CountTriangles,1));
 CountOrdered:=0;
 fBlock.CountMeshlets:=0;
 Meshlet:=nil;
 for SubBlock:=0 to SubBlocks-1 do begin
  Meshlet:=nil;
  for TriangleIndex:=0 to fBlock.CountTriangles-1 do begin
   Triangle:=@fBlock.Triangles[TriangleIndex];
   if Triangle^.SubBlock<>SubBlock then begin
    continue;
   end;
   if not assigned(Meshlet) then begin
    StartMeshlet;
   end;
   NewVertices:=0;
   for CornerIndex:=0 to 2 do begin
    if fMeshletTable.Find(TpvUInt64(TpvInt64(Triangle^.Indices[CornerIndex])))<0 then begin
     inc(NewVertices);
    end;
   end;
   if ((Meshlet^.CountVertices+NewVertices)>MaximumMeshletVertices) or
      (Meshlet^.CountTriangles>=MaximumMeshletTriangles) then begin
    StartMeshlet;
   end;
   for CornerIndex:=0 to 2 do begin
    Key:=TpvUInt64(TpvInt64(Triangle^.Indices[CornerIndex]));
    if fMeshletTable.Find(Key)<0 then begin
     fMeshletTable.Add(Key,Meshlet^.CountVertices);
     inc(Meshlet^.CountVertices);
    end;
   end;
   Ordered[CountOrdered]:=Triangle^;
   inc(CountOrdered);
   inc(Meshlet^.CountTriangles);
  end;
 end;
 fBlock.Triangles:=Ordered;

 // The bounds of each meshlet and of the block
 fBlock.BoundsMin:=TpvVector3D.Create(Infinity,Infinity,Infinity);
 fBlock.BoundsMax:=TpvVector3D.Create(-Infinity,-Infinity,-Infinity);
 for MeshletIndex:=0 to fBlock.CountMeshlets-1 do begin
  Meshlet:=@fBlock.Meshlets[MeshletIndex];
  Meshlet^.BoundsMin:=TpvVector3D.Create(Infinity,Infinity,Infinity);
  Meshlet^.BoundsMax:=TpvVector3D.Create(-Infinity,-Infinity,-Infinity);
  for TriangleIndex:=Meshlet^.FirstTriangle to (Meshlet^.FirstTriangle+Meshlet^.CountTriangles)-1 do begin
   for CornerIndex:=0 to 2 do begin
    CornerPosition(fBlock.Triangles[TriangleIndex].Indices[CornerIndex],Position,Normal);
    Meshlet^.BoundsMin:=TpvVector3D.Create(Min(Meshlet^.BoundsMin.x,Position.x),
                                           Min(Meshlet^.BoundsMin.y,Position.y),
                                           Min(Meshlet^.BoundsMin.z,Position.z));
    Meshlet^.BoundsMax:=TpvVector3D.Create(Max(Meshlet^.BoundsMax.x,Position.x),
                                           Max(Meshlet^.BoundsMax.y,Position.y),
                                           Max(Meshlet^.BoundsMax.z,Position.z));
   end;
  end;
  Meshlet^.SphereCenter:=(Meshlet^.BoundsMin+Meshlet^.BoundsMax)*0.5;
  Meshlet^.SphereRadius:=0.0;
  for TriangleIndex:=Meshlet^.FirstTriangle to (Meshlet^.FirstTriangle+Meshlet^.CountTriangles)-1 do begin
   for CornerIndex:=0 to 2 do begin
    CornerPosition(fBlock.Triangles[TriangleIndex].Indices[CornerIndex],Position,Normal);
    Radius:=(Position-Meshlet^.SphereCenter).Length;
    if Radius>Meshlet^.SphereRadius then begin
     Meshlet^.SphereRadius:=Radius;
    end;
   end;
  end;
  fBlock.BoundsMin:=TpvVector3D.Create(Min(fBlock.BoundsMin.x,Meshlet^.BoundsMin.x),
                                       Min(fBlock.BoundsMin.y,Meshlet^.BoundsMin.y),
                                       Min(fBlock.BoundsMin.z,Meshlet^.BoundsMin.z));
  fBlock.BoundsMax:=TpvVector3D.Create(Max(fBlock.BoundsMax.x,Meshlet^.BoundsMax.x),
                                       Max(fBlock.BoundsMax.y,Meshlet^.BoundsMax.y),
                                       Max(fBlock.BoundsMax.z,Meshlet^.BoundsMax.z));
 end;
end;

// Whether the 2 x 2 x 2 cells of 27 signs (bit i + 3j + 9k set for earth at the sample (i, j, k)) have the topology of
// the one cell of their eight outer corners, so that this cell may stand for them. Conservative, any doubt keeps them
// apart: no face of a cell crossed four times (where the side of a sheet is open to choice), at most one group of
// crossed edges of the one cell; on each of its edges the middle sample on the side of both ends where they agree;
// on each of its faces the samples of each side one region (by sides) that reaches the rim; in the whole the samples
// of each side one region (by faces) exactly where the corners of the one cell have that side, each without a tunnel
// (the Euler characteristic of the cubes, squares, edges and samples of a side is one).
class function TpvScene3DPlanetVolumeMesher.TopologyKeptOfSigns(const aSigns:TpvUInt32):Boolean;
type TPoint3=array[0..2] of TpvInt32;
     TVisited=array[0..26] of Boolean;
     TStack=array[0..26] of TpvInt32;
     TRim=array[0..7] of TpvInt32;
// The samples around the rim of a face of 3 x 3 samples in their order, by their two coordinates on the face
const RimU:TRim=(0,1,2,2,2,1,0,0);
      RimV:TRim=(0,0,0,1,2,2,2,1);
var Axis,Plane,U,V,P,Q,Corner,EdgeIndex,FaceIndex,Side,CountGroups,Index,Other,Count,Earth:TpvInt32;
    Euler,I,J,K,CountComponents,Top,Current,Neighbor:TpvInt32;
    A,B,C,D:TpvUInt32;
    Values:TCellValues;
    Crossed:TCellEdgeFlags;
    Groups:TCellEdgeGroups;
    Point:TPoint3;
    Visited:TVisited;
    Stack:TStack;
    ParentEarth,ParentAir:Boolean;

 // The sign of the sample (i, j, k): 1 for earth
 function S(const aI,aJ,aK:TpvInt32):TpvUInt32;
 begin
  result:=(aSigns shr (aI+(aJ*3)+(aK*9))) and 1;
 end;

 // The sign of the sample at (aU, aV) of the plane aPlane across the axis aAxis
 function OnPlane(const aAxis,aPlane,aU,aV:TpvInt32):TpvUInt32;
 begin
  case aAxis of
   0:begin
    result:=S(aPlane,aU,aV);
   end;
   1:begin
    result:=S(aU,aPlane,aV);
   end;
   else begin
    result:=S(aU,aV,aPlane);
   end;
  end;
 end;

begin
 // All of one side
 if (aSigns=0) or (aSigns=TpvUInt32($7ffffff)) then begin
  result:=true;
  exit;
 end;
 result:=false;

 // No square of the samples crossed four times
 for Axis:=0 to 2 do begin
  for Plane:=0 to 2 do begin
   for V:=0 to 1 do begin
    for U:=0 to 1 do begin
     A:=OnPlane(Axis,Plane,U,V);
     B:=OnPlane(Axis,Plane,U+1,V);
     C:=OnPlane(Axis,Plane,U,V+1);
     D:=OnPlane(Axis,Plane,U+1,V+1);
     if (A=D) and (B=C) and (A<>B) then begin
      exit;
     end;
    end;
   end;
  end;
 end;

 // The one cell: no face crossed four times, at most one group
 ParentEarth:=false;
 ParentAir:=false;
 for Corner:=0 to CellCorners-1 do begin
  if S((Corner and 1)*2,((Corner shr 1) and 1)*2,(Corner shr 2)*2)<>0 then begin
   Values[Corner]:=-1.0;
   ParentEarth:=true;
  end else begin
   Values[Corner]:=1.0;
   ParentAir:=true;
  end;
 end;
 GroupCrossedEdges(Values,-1,Crossed,Groups);
 for FaceIndex:=0 to CellFaces-1 do begin
  Count:=0;
  for Side:=0 to FaceSides-1 do begin
   if Crossed[FaceEdges[FaceIndex][Side]] then begin
    inc(Count);
   end;
  end;
  if Count=4 then begin
   exit;
  end;
 end;
 CountGroups:=0;
 for EdgeIndex:=0 to CellEdges-1 do begin
  if Crossed[EdgeIndex] and (Groups[EdgeIndex]=EdgeIndex) then begin
   inc(CountGroups);
  end;
 end;
 if CountGroups>1 then begin
  exit;
 end;

 // Its edges: the middle sample with both ends where they agree
 for EdgeIndex:=0 to CellEdges-1 do begin
  P:=EdgeCorners[EdgeIndex][0];
  Q:=EdgeCorners[EdgeIndex][1];
  A:=S((P and 1)*2,((P shr 1) and 1)*2,(P shr 2)*2);
  B:=S((Q and 1)*2,((Q shr 1) and 1)*2,(Q shr 2)*2);
  C:=S((P and 1)+(Q and 1),((P shr 1) and 1)+((Q shr 1) and 1),(P shr 2)+(Q shr 2));
  if (A=B) and (C<>A) then begin
   exit;
  end;
 end;

 // Its faces: per side one region by sides that reaches the rim (the middle sample has a neighbor of its side)
 for Axis:=0 to 2 do begin
  Plane:=0;
  while Plane<=2 do begin
   A:=OnPlane(Axis,Plane,1,1);
   if (OnPlane(Axis,Plane,0,1)<>A) and (OnPlane(Axis,Plane,2,1)<>A) and
      (OnPlane(Axis,Plane,1,0)<>A) and (OnPlane(Axis,Plane,1,2)<>A) then begin
    exit;
   end;
   for Earth:=0 to 1 do begin
    // The regions of the rim of this side: the changes of side around the rim, two per region where both sides are
    // there
    Count:=0;
    for Index:=0 to 7 do begin
     U:=RimU[Index];
     V:=RimV[Index];
     P:=RimU[(Index+1) and 7];
     Q:=RimV[(Index+1) and 7];
     if (OnPlane(Axis,Plane,U,V)=TpvUInt32(Earth)) and (OnPlane(Axis,Plane,P,Q)<>TpvUInt32(Earth)) then begin
      inc(Count);
     end;
    end;
    // Two regions of this side on the rim or more: joined through the middle they would cut the other side apart
    if Count>1 then begin
     exit;
    end;
   end;
   inc(Plane,2);
  end;
 end;

 // The regions by faces of each side, which have to be one where the corners of the one cell have that side and none
 // else, and their Euler characteristic
 for Earth:=0 to 1 do begin
  for Index:=0 to 26 do begin
   Visited[Index]:=false;
  end;
  CountComponents:=0;
  for Index:=0 to 26 do begin
   if Visited[Index] or (((aSigns shr Index) and 1)<>TpvUInt32(Earth)) then begin
    continue;
   end;
   inc(CountComponents);
   Top:=0;
   Stack[0]:=Index;
   Visited[Index]:=true;
   while Top>=0 do begin
    Current:=Stack[Top];
    dec(Top);
    Point[0]:=Current mod 3;
    Point[1]:=(Current div 3) mod 3;
    Point[2]:=Current div 9;
    for Axis:=0 to 2 do begin
     for Side:=0 to 1 do begin
      Other:=Point[Axis]+((Side*2)-1);
      if (Other<0) or (Other>2) then begin
       continue;
      end;
      case Axis of
       0:begin
        Neighbor:=Current+((Side*2)-1);
       end;
       1:begin
        Neighbor:=Current+(((Side*2)-1)*3);
       end;
       else begin
        Neighbor:=Current+(((Side*2)-1)*9);
       end;
      end;
      if (not Visited[Neighbor]) and (((aSigns shr Neighbor) and 1)=TpvUInt32(Earth)) then begin
       Visited[Neighbor]:=true;
       inc(Top);
       Stack[Top]:=Neighbor;
      end;
     end;
    end;
   end;
  end;
  if ((Earth=1) and (CountComponents<>ord(ParentEarth))) or ((Earth=0) and (CountComponents<>ord(ParentAir))) then begin
   exit;
  end;
  if CountComponents>0 then begin
   Euler:=0;
   for K:=0 to 2 do begin
    for J:=0 to 2 do begin
     for I:=0 to 2 do begin
      if S(I,J,K)<>TpvUInt32(Earth) then begin
       continue;
      end;
      // The sample, and the edges, squares and cubes of which it is the lowest corner
      inc(Euler);
      if (I<2) and (S(I+1,J,K)=TpvUInt32(Earth)) then begin
       dec(Euler);
      end;
      if (J<2) and (S(I,J+1,K)=TpvUInt32(Earth)) then begin
       dec(Euler);
      end;
      if (K<2) and (S(I,J,K+1)=TpvUInt32(Earth)) then begin
       dec(Euler);
      end;
      if (I<2) and (J<2) and (S(I+1,J,K)=TpvUInt32(Earth)) and (S(I,J+1,K)=TpvUInt32(Earth)) and
         (S(I+1,J+1,K)=TpvUInt32(Earth)) then begin
       inc(Euler);
      end;
      if (I<2) and (K<2) and (S(I+1,J,K)=TpvUInt32(Earth)) and (S(I,J,K+1)=TpvUInt32(Earth)) and
         (S(I+1,J,K+1)=TpvUInt32(Earth)) then begin
       inc(Euler);
      end;
      if (J<2) and (K<2) and (S(I,J+1,K)=TpvUInt32(Earth)) and (S(I,J,K+1)=TpvUInt32(Earth)) and
         (S(I,J+1,K+1)=TpvUInt32(Earth)) then begin
       inc(Euler);
      end;
      if (I<2) and (J<2) and (K<2) and
         (S(I+1,J,K)=TpvUInt32(Earth)) and (S(I,J+1,K)=TpvUInt32(Earth)) and (S(I+1,J+1,K)=TpvUInt32(Earth)) and
         (S(I,J,K+1)=TpvUInt32(Earth)) and (S(I+1,J,K+1)=TpvUInt32(Earth)) and (S(I,J+1,K+1)=TpvUInt32(Earth)) and
         (S(I+1,J+1,K+1)=TpvUInt32(Earth)) then begin
       dec(Euler);
      end;
     end;
    end;
   end;
   if Euler<>1 then begin
    exit;
   end;
  end;
 end;

 result:=true;
end;

// Whether the cell of the grid of a level of the split at coordinates of that grid keeps the topology of the samples of
// the grid of the next level (its 2 x 2 x 2 cells there, TopologyKeptOfSigns), worked out once per cell
function TpvScene3DPlanetVolumeMesher.TopologyKept(const aLevel,aX,aY,aZ:TpvInt32):Boolean;
var Child:TpvScene3DPlanetVolumeMesher;
    Key:TpvUInt64;
    Value,Signs:TpvUInt32;
    I,J,K:TpvInt32;
begin
 Child:=fLevelMeshers[aLevel+1];
 Key:=(TpvUInt64(aLevel) shl 56) or
      (((TpvUInt64(aY)*TpvUInt64(fLevelMeshers[aLevel].fResolution))+TpvUInt64(aX)) shl 12) or TpvUInt64(aZ);
 if CachedSplitValue(Key,Value) then begin
  result:=Value<>0;
  exit;
 end;
 Signs:=0;
 for K:=0 to 2 do begin
  for J:=0 to 2 do begin
   for I:=0 to 2 do begin
    if Child.CornerValue(Child.CornerKey((aX*2)+I,(aY*2)+J),(aZ*2)+K)<0.0 then begin
     Signs:=Signs or (TpvUInt32(1) shl (I+(J*3)+(K*9)));
    end;
   end;
  end;
 end;
 result:=TopologyKeptOfSigns(Signs);
 StoreSplitValue(Key,ord(result));
end;

// Whether a cell of the grid of the mesher keeps the topology of the fine samples, its cells of half its step each as
// well where there are three levels
function TpvScene3DPlanetVolumeMesher.RootTopologyKept(const aX,aY,aZ:TpvInt32):Boolean;
var Child:TpvInt32;
begin
 result:=true;
 if fCountLevels>2 then begin
  for Child:=0 to 7 do begin
   if not TopologyKept(1,(aX*2)+(Child and 1),(aY*2)+((Child shr 1) and 1),(aZ*2)+(Child shr 2)) then begin
    result:=false;
    exit;
   end;
  end;
 end;
 result:=TopologyKept(0,aX,aY,aZ);
end;

// Whether a cell of the grid of the mesher may be split: within the map two squares or more from its edges (whose
// squares are no 2 x 2 squares of the finer grids along the folds, and which merge squares; those are always split
// instead, see RootAlwaysSplit), on a square of its own canonical coordinates that is not merged. Also within the band
// of a square that is not worked on: its finer cells there give the ring vertex of that square or none, as the cell
// itself would (BandProvider).
function TpvScene3DPlanetVolumeMesher.RootSplittable(const aX,aY,aZ:TpvInt32):Boolean;
var Square:TSquare;
    //BandLow,BandHigh,OffsetX,OffsetY,OffsetZ,NeighborX,NeighborY,NeighborZ:TpvInt32;
    Key:TpvUInt64;
    Value:TpvUInt32;
begin
 result:=false;
 if (aX<2) or (aY<2) or (aX>(fResolution-3)) or (aY>(fResolution-3)) or (aZ<0) or (aZ>=fCountCells) then begin
  exit;
 end;
 Key:=(TpvUInt64(1) shl 62) or (((TpvUInt64(aY)*TpvUInt64(fResolution))+TpvUInt64(aX)) shl 12) or TpvUInt64(aZ);
 if CachedSplitValue(Key,Value) then begin
  result:=Value<>0;
  exit;
 end;
 Square:=SquareAt(aX,aY);
 result:=Square.Valid and (not Square.Merged) and (Square.X=aX) and (Square.Y=aY);
 {if Square.Valid and (not Square.Merged) and (Square.X=aX) and (Square.Y=aY) and
    (not (BandCells(Square,BandLow,BandHigh) and (aZ>=BandLow) and (aZ<=BandHigh) and not SquareSpecial(aX,aY))) then begin
  result:=true;
  for OffsetZ:=-1 to 1 do begin
   for OffsetY:=-1 to 1 do begin
    for OffsetX:=-1 to 1 do begin
     NeighborX:=aX+OffsetX;
     NeighborY:=aY+OffsetY;
     NeighborZ:=aZ+OffsetZ;
     if result and (NeighborZ>=0) and (NeighborZ<fCountCells) and
        ((NeighborX<2) or (NeighborY<2) or (NeighborX>(fResolution-3)) or (NeighborY>(fResolution-3))) and
        not RootTopologyKept(NeighborX,NeighborY,NeighborZ) then begin
      result:=false;
     end;
    end;
   end;
  end;
 end;}
 StoreSplitValue(Key,ord(result));
end;

// Whether a cell of the grid of the mesher is always split down to the grid of the fine columns (in the mesh modes
// Adaptive and Fine): a cell within two squares of the edges of the map, whose squares are no 2 x 2 squares of the
// finer grids (see RootSplittable), also within the band and also by coordinates whose square is mirrored or merged
// (its finer cells are meshed by their own squares, see MeshBlock). The grid of the fine columns there has its own
// folds and merged squares, and a coarse cell there that does not keep the topology of the fine samples would meet
// finer cells of the cells beside it without a crossing for their edges on its side (AncestorVertex); within the band
// of a square that is not worked on its finer cells give the ring vertex of that square or none (BandProvider).
function TpvScene3DPlanetVolumeMesher.RootAlwaysSplit(const aX,aY,aZ:TpvInt32):Boolean;
begin
 result:=false;
 if (fMeshMode=TMeshMode.Rigid) or (fStep<=1) or (aX<0) or (aY<0) or (aX>=fResolution) or (aY>=fResolution) or
    (aZ<0) or (aZ>=fCountCells) or
    not ((aX<2) or (aY<2) or (aX>(fResolution-3)) or (aY>(fResolution-3))) then begin
  exit;
 end;
 result:=true;
end;

// The split of a cell of the grid of the mesher (see the declaration): in the mesh mode Fine every cell that may be
// split, in the mode Adaptive a cell that does not keep the topology of the fine samples (RootTopologyKept, a cell of
// half its step split where that one does not keep it), and a cell next to a cell of a quarter of its step (the 26
// cells of half its step around it, of the cells around it, split themselves), so that two cells side by side differ
// by one level at most where both may be split
function TpvScene3DPlanetVolumeMesher.CellSplit(const aX,aY,aZ:TpvInt32):TpvUInt32;
var Key:TpvUInt64;
    Child,X,Y,Z:TpvInt32;
    Balance:Boolean;
    Level1:TpvScene3DPlanetVolumeMesher;
begin
 result:=0;
 if (fMeshMode=TMeshMode.Rigid) or (fStep<=1) then begin
  exit;
 end;
 if fCountLevels<2 then begin
  EnsureLevels;
 end;
 Key:=(TpvUInt64(2) shl 62) or (((TpvUInt64(aY)*TpvUInt64(fResolution))+TpvUInt64(aX)) shl 12) or TpvUInt64(aZ);
 if CachedSplitValue(Key,result) then begin
  exit;
 end;
 if RootAlwaysSplit(aX,aY,aZ) then begin
  result:=SplitCell;
  if fCountLevels>2 then begin
   result:=result or (TpvUInt32($ff) shl SplitChildShift);
  end;
 end else if RootSplittable(aX,aY,aZ) then begin
  if fMeshMode=TMeshMode.Fine then begin
   result:=SplitCell;
   if fCountLevels>2 then begin
    result:=result or (TpvUInt32($ff) shl SplitChildShift);
   end;
  end else if fCountLevels>2 then begin
   for Child:=0 to 7 do begin
    if not TopologyKept(1,(aX*2)+(Child and 1),(aY*2)+((Child shr 1) and 1),(aZ*2)+(Child shr 2)) then begin
     result:=result or (TpvUInt32(1) shl (SplitChildShift+Child));
    end;
   end;
   Balance:=false;
   if result=0 then begin
    Level1:=fLevelMeshers[1];
    for Z:=(aZ*2)-1 to (aZ*2)+2 do begin
     if (Z<0) or (Z>=Level1.fCountCells) then begin
      continue;
     end;
     for Y:=(aY*2)-1 to (aY*2)+2 do begin
      for X:=(aX*2)-1 to (aX*2)+2 do begin
       {if (not Balance) and
          (((X shr 1)<>aX) or ((Y shr 1)<>aY) or ((Z shr 1)<>aZ)) and
          RootSplittable(X shr 1,Y shr 1,Z shr 1) and
          not TopologyKept(1,X,Y,Z) then begin
        Balance:=true;
       end;}
       {if (not Balance) and
          (((X shr 1)<>aX) or ((Y shr 1)<>aY) or ((Z shr 1)<>aZ)) and
          (RootAlwaysSplit(X shr 1,Y shr 1,Z shr 1) or
           (RootSplittable(X shr 1,Y shr 1,Z shr 1) and not TopologyKept(1,X,Y,Z))) then begin
        Balance:=true;
       end;}
       // (also next to a cell always split, whose cells of half the step are all split)
       if (not Balance) and
          (((X shr 1)<>aX) or ((Y shr 1)<>aY) or ((Z shr 1)<>aZ)) and
          (RootAlwaysSplit(X shr 1,Y shr 1,Z shr 1) or
           (RootSplittable(X shr 1,Y shr 1,Z shr 1) and not TopologyKept(1,X,Y,Z))) then begin
        Balance:=true;
       end;
      end;
     end;
    end;
   end;
   if (result<>0) or Balance or not TopologyKept(0,aX,aY,aZ) then begin
    result:=result or SplitCell;
   end;
  end else if not TopologyKept(0,aX,aY,aZ) then begin
   result:=SplitCell;
  end;
 end;
 StoreSplitValue(Key,result);
end;

// Where a cell of the grid of a level of the split at coordinates of that grid stands in the mesh: zero for a cell of
// the mesh itself, the count of the levels up to the coarser cell of the mesh it lies within, below zero for a cell
// that is split
function TpvScene3DPlanetVolumeMesher.LeafStatus(const aLevel,aX,aY,aZ:TpvInt32):TpvInt32;
var Bits:TpvUInt32;
    Child:TpvInt32;
begin
 result:=0;
 if (fMeshMode=TMeshMode.Rigid) or (fCountLevels<2) then begin
  exit;
 end;
 Bits:=CellSplit(aX shr aLevel,aY shr aLevel,aZ shr aLevel);
 case aLevel of
  0:begin
   if (Bits and SplitCell)<>0 then begin
    result:=-1;
   end;
  end;
  1:begin
   if (Bits and SplitCell)=0 then begin
    result:=1;
   end else if fCountLevels>2 then begin
    Child:=(aX and 1)+((aY and 1) shl 1)+((aZ and 1) shl 2);
    if ((Bits shr (SplitChildShift+Child)) and 1)<>0 then begin
     result:=-1;
    end;
   end;
  end;
  else begin
   if (Bits and SplitCell)=0 then begin
    result:=2;
   end else begin
    Child:=((aX shr 1) and 1)+(((aY shr 1) and 1) shl 1)+(((aZ shr 1) and 1) shl 2);
    if ((Bits shr (SplitChildShift+Child)) and 1)=0 then begin
     result:=1;
    end;
   end;
  end;
 end;
end;

// The polygons of the cells of the finer grids within a split cell of the grid of the mesher: of each of its cells
// of half its step, or where that one is split as well of each of its cells of a quarter of its step, with a change of
// sign at its corners
procedure TpvScene3DPlanetVolumeMesher.MeshLeaves(const aX,aY,aZ:TpvInt32);
var Bits:TpvUInt32;
    Child,Grandchild,X,Y,Z,GrandX,GrandY,GrandZ,CornerIndex:TpvInt32;
    Mesher:TpvScene3DPlanetVolumeMesher;
    Cell:PCell;
    FineSquare:TSquare;
    Positive,Negative:Boolean;
begin
 Bits:=CellSplit(aX,aY,aZ);
 for Child:=0 to 7 do begin
  X:=(aX*2)+(Child and 1);
  Y:=(aY*2)+((Child shr 1) and 1);
  Z:=(aZ*2)+(Child shr 2);
  for Grandchild:=0 to 7 do begin
   if (fCountLevels>2) and (((Bits shr (SplitChildShift+Child)) and 1)<>0) then begin
    Mesher:=fLevelMeshers[2];
    GrandX:=(X*2)+(Grandchild and 1);
    GrandY:=(Y*2)+((Grandchild shr 1) and 1);
    GrandZ:=(Z*2)+(Grandchild shr 2);
   end else if Grandchild=0 then begin
    Mesher:=fLevelMeshers[1];
    GrandX:=X;
    GrandY:=Y;
    GrandZ:=Z;
   end else begin
    break;
   end;
   if GrandZ>=Mesher.fCountCells then begin
    continue;
   end;
   //Cell:=Mesher.CellAt(Mesher.SquareAt(GrandX,GrandY),GrandZ);
   // (a finer cell on the square of its own canonical coordinates only, as pass 1 of the GPU gathers them: within a
   // cell always split by coordinates whose square is mirrored or merged, see RootAlwaysSplit)
   FineSquare:=Mesher.SquareAt(GrandX,GrandY);
   if (not FineSquare.Valid) or (FineSquare.X<>GrandX) or (FineSquare.Y<>GrandY) then begin
    continue;
   end;
   Cell:=Mesher.CellAt(FineSquare,GrandZ);
   Positive:=false;
   Negative:=false;
   for CornerIndex:=0 to CellCorners-1 do begin
    if Cell^.Values[CornerIndex]<0.0 then begin
     Negative:=true;
    end else begin
     Positive:=true;
    end;
   end;
   if Positive and Negative then begin
    Mesher.MeshEdges(Cell);
   end;
  end;
 end;
end;

// The mesh of a block: the polygons of the crossed edges its cells own, the rings of its cut squares whose band
// starts within it, and its meshlets
procedure TpvScene3DPlanetVolumeMesher.MeshBlock(const aBlockX,aBlockY,aBlockZ:TpvInt32;out aBlock:TBlock);
var X,Y,Z,BandLow,BandHigh,CornerIndex,Index:TpvInt32;
    Square:TSquare;
    Cell:PCell;
    Positive,Negative:Boolean;
begin
 fBlockX:=aBlockX;
 fBlockY:=aBlockY;
 fBlockZ:=aBlockZ;
 fBlock.Vertices:=nil;
 fBlock.CountVertices:=0;
 fBlock.Triangles:=nil;
 fBlock.CountTriangles:=0;
 fBlock.Meshlets:=nil;
 fBlock.CountMeshlets:=0;
 fBlock.CountFolded:=0;
 fBlock.CountQuartered:=0;
 fBlock.CountJoined:=0;
 fBlockTable.Clear;
 fCellTable.Clear;
 fCountCellEntries:=0;
 // The meshers of the finer grids of a split with the parameters of this one, their cells forgotten as well
 if (fMeshMode<>TMeshMode.Rigid) and (fStep>1) then begin
  EnsureLevels;
  for Index:=1 to fCountLevels-1 do begin
   fLevelMeshers[Index].fCellTable.Clear;
   fLevelMeshers[Index].fCountCellEntries:=0;
  end;
 end;

 for Y:=aBlockY*BlockCells to Min(((aBlockY+1)*BlockCells)-1,fResolution-1) do begin
  for X:=aBlockX*BlockCells to Min(((aBlockX+1)*BlockCells)-1,fResolution-1) do begin
   Square:=SquareAt(X,Y);
   if (not Square.Valid) or (Square.X<>X) or (Square.Y<>Y) then begin
    // (the finer cells within a cell always split there may lie on squares of their own, see MeshLeaves)
    if RootAlwaysSplit(X,Y,0) then begin
     for Z:=aBlockZ*BlockCells to Min(((aBlockZ+1)*BlockCells)-1,fCountCells-1) do begin
      MeshLeaves(X,Y,Z);
     end;
    end;
    continue;
   end;

   // The crossed edges of its cells within the block
   for Z:=aBlockZ*BlockCells to Min(((aBlockZ+1)*BlockCells)-1,fCountCells-1) do begin
    Cell:=CellAt(Square,Z);
    Positive:=false;
    Negative:=false;
    for CornerIndex:=0 to CellCorners-1 do begin
     if Cell^.Values[CornerIndex]<0.0 then begin
      Negative:=true;
     end else begin
      Positive:=true;
     end;
    end;
    // A split cell by the cells of the finer grids within it (see CellSplit), also one with eight corners of the
    // same side, whose fine samples may change their side within it
    if (CellSplit(X,Y,Z) and SplitCell)<>0 then begin
     MeshLeaves(X,Y,Z);
    end else if Positive and Negative then begin
     MeshEdges(Cell);
    end;
   end;

   // Its ring where its band starts within the block
   if SquareCut(X,Y) and (not SquareSpecial(X,Y)) and BandCells(Square,BandLow,BandHigh) and
      (BandLow>=(aBlockZ*BlockCells)) and (BandLow<((aBlockZ+1)*BlockCells)) then begin
    MeshRing(Square);
   end;
  end;
 end;

 BuildMeshlets;
 aBlock:=fBlock;
 fBlock.Vertices:=nil;
 fBlock.Triangles:=nil;
 fBlock.Meshlets:=nil;
end;

end.
