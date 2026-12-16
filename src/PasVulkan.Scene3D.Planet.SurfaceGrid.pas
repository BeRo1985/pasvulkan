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
unit PasVulkan.Scene3D.Planet.SurfaceGrid;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The triangles of the surface of a planet over its octahedral map, the one rule that every path which draws or
// collides with the surface follows (the vertex path and the physics mesh of TpvScene3DPlanet.GenerateMeshIndices, the
// mesh shaders of the surface and of its voxelization, the cut lists of the volume), and its GLSL twin
// planet_surface_grid.glsl. All of it is decided on grid coordinates alone, so that the CPU and the GPU agree exactly.
//
// The map has R vertices per axis (a power of two) in tiles. The vertices of the column x = 0 lie on the fold along
// u = 0, where (0, y) and (0, R - y) are one point of the planet, the same for the row y = 0 along v = 0 (the vertex
// generation places both at the one with the smaller coordinate). The last column and row lie half a texel before the
// folds along u = 1 and v = 1; between the last column and itself mirrored over that fold lies a band of squares, each
// of which the map has twice, at the rows y and R - 2 - y, with the same four corners. The corners of the map are the
// pole.
//
// A square at a stride s (a level of detail, 1 shl level) has its lowest corner at a multiple of s and spans s on both
// axes. Its corners beyond the map wrap in the grid of that stride (R / s per axis): mirrored where they went over an
// odd number of folds, then scaled by s back, so that a coarser grid folds onto its own vertices.
//
// The rule:
//  - Each square of the band is drawn once: by the one of its two places with the smaller coordinate; the one in the
//    middle of the fold, which is its own mirror, has no area and is not drawn. The corner square of the map at the
//    pole is drawn.
//  - The diagonal of a square follows the edges of the octahedron in its quarter of the map (they run from the middle
//    of one side of the map to the middle of the next): from its lowest to its highest corner in the quarters with
//    x < R / 2 <= y and y < R / 2 <= x, from its corner (s, 0) to its corner (0, s) in the other two. So no triangle
//    crosses an edge of the octahedron, where the map bends the surface and a crossing triangle becomes a sliver. The
//    corner square of the map has the diagonal through its corner at the pole.
//  - The two triangles of a square in the order of their corners face outwards: with the diagonal from the lowest to
//    the highest corner (c00, c10, c11) and (c00, c11, c01), else (c00, c10, c01) and (c10, c11, c01).
//
// A tile at a level of detail (TileTriangles) ends at every level with all vertices of the finest step along its
// border, so that neighbors at any levels share the same vertices along their common side, also over the folds. Its
// border is its own lines of vertices, in the last column (row) of tiles the last column (row) of vertices of the map
// rather than the band beyond it. Within it lie the squares of its stride by the rule above; the outermost layer of
// them, the ring, reaches the border: each triangle of a square of the ring with a side on the border is a fan from
// its third corner over the vertices of the border along that side. The squares at the corners of the ring take the
// diagonal through the corner of the tile (both of their triangles then have a side on the border), and in the last
// column (row) the squares of the ring there end at the last column (row) of vertices. Except at the finest step, the
// tile adds the squares of the band beyond its last column (row) at the finest step, as the rule above has them. At
// the stride 2 the shortened square at the corner of the map next to the pole, (R - 2, 0) and (0, R - 2), takes the
// other diagonal of its pentagon, as the fan of the corner of the ring would turn over there.
//
// The mesh shaders draw a tile in meshlets (TileMeshletTriangles, the same triangles as TileTriangles): at the finest
// step squares of 8 x 8; above it first the inner squares of the stride in blocks of 8 x 8 (the squares of the ring in
// them left out), then the squares of the ring in their order around the tile (TileRingSquare), as many per meshlet as
// fit into its vertices and triangles (TileRingSquaresPerMeshlet), each as up to three fans (TileSquareFans), then the
// squares of the band of a tile in the last column, then those of a tile in the last row, BandSquaresPerMeshlet each.

interface

uses Math,
     PasVulkan.Types;

type // The rule of the triangles of the surface, see the unit comment
     TpvScene3DPlanetSurfaceGrid=record
      public
       type // The six vertex indices of the two triangles of a square
            TSquareIndices=array[0..5] of TpvUInt32;
            // A list of vertex indices, three per triangle
            TIndices=array of TpvUInt32;
            // A fan of triangles from the vertex at (FromX, FromY) to the vertex at (ToX, ToY) in Steps equal steps,
            // each triangle (the vertex of a step, the vertex of the next, the apex at (ApexX, ApexY)); one step is a
            // single triangle
            TFan=record
             FromX:TpvInt32;
             FromY:TpvInt32;
             ToX:TpvInt32;
             ToY:TpvInt32;
             ApexX:TpvInt32;
             ApexY:TpvInt32;
             Steps:TpvInt32;
            end;
            TFans=array[0..2] of TFan;
       // The most vertices and triangles of a meshlet of the mesh shaders, and the squares of the band per meshlet
       const MeshletVertices=81;
             MeshletTriangles=128;
             MeshletSquaresPerSide=8;
             BandSquaresPerMeshlet=32;
      public
       class procedure WrapVertex(const aX,aY,aStride,aResolution:TpvInt32;out aWrappedX,aWrappedY:TpvInt32); static;
       class function VertexIndex(const aX,aY,aTileResolution,aTileMapResolution:TpvInt32):TpvUInt32; static;
       class function SquareDrawn(const aX,aY,aStride,aResolution:TpvInt32):Boolean; static;
       class function SquareDiagonal(const aX,aY,aStride,aResolution:TpvInt32):Boolean; static;
       class function SquareTriangles(const aX,aY,aStride,aTileResolution,aTileMapResolution:TpvInt32;out aIndices:TSquareIndices):Boolean; static;
       class function TileSquareFans(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,aSquareI,aSquareJ:TpvInt32;out aFans:TFans):TpvInt32; static;
       class function TileRingSquares(const aTileResolution,aStride:TpvInt32):TpvInt32; static;
       class procedure TileRingSquare(const aTileResolution,aStride,aIndex:TpvInt32;out aSquareI,aSquareJ:TpvInt32); static;
       class function TileRingSquaresPerMeshlet(const aStride:TpvInt32):TpvInt32; static;
       class procedure TileMeshletCounts(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution:TpvInt32;out aInner,aRing,aBandColumn,aBandRow:TpvInt32); static;
       class procedure TileMeshletTriangles(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,aMeshlet:TpvInt32;var aIndices:TIndices;var aCount:TpvSizeInt); static;
       class procedure TileTriangles(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution:TpvInt32;var aIndices:TIndices;var aCount:TpvSizeInt); static;
     end;

implementation

// The vertex of a corner at unwrapped grid coordinates within [0, R] on both axes, wrapped in the grid of the stride
// (R / aStride per axis): mirrored on both axes where it went over an odd number of folds, then scaled back
class procedure TpvScene3DPlanetSurfaceGrid.WrapVertex(const aX,aY,aStride,aResolution:TpvInt32;out aWrappedX,aWrappedY:TpvInt32);
var LODResolution,LODX,LODY:TpvInt32;
    FoldsX,FoldsY:Boolean;
begin
 LODResolution:=aResolution div aStride;
 LODX:=aX div aStride;
 LODY:=aY div aStride;
 FoldsX:=LODX>=LODResolution;
 FoldsY:=LODY>=LODResolution;
 if FoldsX then begin
  dec(LODX,LODResolution);
 end;
 if FoldsY then begin
  dec(LODY,LODResolution);
 end;
 if FoldsX<>FoldsY then begin
  LODX:=(LODResolution-1)-LODX;
  LODY:=(LODResolution-1)-LODY;
 end;
 aWrappedX:=LODX*aStride;
 aWrappedY:=LODY*aStride;
end;

// The index of the vertex at coordinates within the map in the vertex buffer of the tiles
class function TpvScene3DPlanetSurfaceGrid.VertexIndex(const aX,aY,aTileResolution,aTileMapResolution:TpvInt32):TpvUInt32;
var TileX,TileY:TpvInt32;
begin
 TileX:=aX div aTileResolution;
 TileY:=aY div aTileResolution;
 result:=(TpvUInt32((TileY*aTileMapResolution)+TileX)*TpvUInt32(aTileResolution*aTileResolution))+
         TpvUInt32(((aY-(TileY*aTileResolution))*aTileResolution)+(aX-(TileX*aTileResolution)));
end;

// Whether the square at its lowest corner is drawn: not the second place of a square of the band, nor the one in the
// middle of the fold
class function TpvScene3DPlanetSurfaceGrid.SquareDrawn(const aX,aY,aStride,aResolution:TpvInt32):Boolean;
var Last:TpvInt32;
begin
 Last:=aResolution-aStride;
 result:=not (((aX=Last) and (aY<Last) and ((aY*2)>=(Last-aStride))) or
              ((aY=Last) and (aX<Last) and ((aX*2)>=(Last-aStride))));
end;

// Whether the diagonal of the square runs from its lowest to its highest corner (else from its corner (s, 0) to its
// corner (0, s))
class function TpvScene3DPlanetSurfaceGrid.SquareDiagonal(const aX,aY,aStride,aResolution:TpvInt32):Boolean;
var Half,Last:TpvInt32;
begin
 Half:=aResolution shr 1;
 Last:=aResolution-aStride;
 if (aX=Last) and (aY=Last) then begin
  result:=true;
 end else begin
  result:=(aX<Half)<>(aY<Half);
 end;
end;

// The two triangles of the square at its lowest corner as vertex indices of the tiles; false where it is not drawn
class function TpvScene3DPlanetSurfaceGrid.SquareTriangles(const aX,aY,aStride,aTileResolution,aTileMapResolution:TpvInt32;out aIndices:TSquareIndices):Boolean;
var Resolution,X,Y:TpvInt32;
    I00,I10,I01,I11:TpvUInt32;
begin
 Resolution:=aTileResolution*aTileMapResolution;
 result:=SquareDrawn(aX,aY,aStride,Resolution);
 if result then begin
  WrapVertex(aX,aY,aStride,Resolution,X,Y);
  I00:=VertexIndex(X,Y,aTileResolution,aTileMapResolution);
  WrapVertex(aX+aStride,aY,aStride,Resolution,X,Y);
  I10:=VertexIndex(X,Y,aTileResolution,aTileMapResolution);
  WrapVertex(aX,aY+aStride,aStride,Resolution,X,Y);
  I01:=VertexIndex(X,Y,aTileResolution,aTileMapResolution);
  WrapVertex(aX+aStride,aY+aStride,aStride,Resolution,X,Y);
  I11:=VertexIndex(X,Y,aTileResolution,aTileMapResolution);
  if SquareDiagonal(aX,aY,aStride,Resolution) then begin
   aIndices[0]:=I00;
   aIndices[1]:=I10;
   aIndices[2]:=I11;
   aIndices[3]:=I00;
   aIndices[4]:=I11;
   aIndices[5]:=I01;
  end else begin
   aIndices[0]:=I00;
   aIndices[1]:=I10;
   aIndices[2]:=I01;
   aIndices[3]:=I10;
   aIndices[4]:=I11;
   aIndices[5]:=I01;
  end;
 end;
end;

// The triangles of the square of the stride at (aSquareI, aSquareJ) within a tile above the finest step as fans, their
// count: two single triangles within the ring; on the ring each triangle with a side on the border of the tile a fan
// over the vertices of the border along it (see the unit comment)
class function TpvScene3DPlanetSurfaceGrid.TileSquareFans(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,
                                                          aSquareI,aSquareJ:TpvInt32;out aFans:TFans):TpvInt32;
var Resolution,Left,Top,Right,Bottom,Count,X,Y,U,V:TpvInt32;
    Diagonal,Ring:Boolean;

 // A fan from the first to the second corner around the third
 procedure Fan(const aFromX,aFromY,aToX,aToY,aApexX,aApexY,aSteps:TpvInt32);
 begin
  aFans[result].FromX:=aFromX;
  aFans[result].FromY:=aFromY;
  aFans[result].ToX:=aToX;
  aFans[result].ToY:=aToY;
  aFans[result].ApexX:=aApexX;
  aFans[result].ApexY:=aApexY;
  aFans[result].Steps:=aSteps;
  inc(result);
 end;

 // Whether the side from the first to the second corner lies on the border of the tile
 function OnBorder(const aAX,aAY,aBX,aBY:TpvInt32):Boolean;
 begin
  result:=((aAX=aBX) and ((aAX=Left) or (aAX=Right))) or ((aAY=aBY) and ((aAY=Top) or (aAY=Bottom)));
 end;

 // A triangle of the ring: its side on the border (if any) as the fan over the vertices of the border, else single
 procedure Triangle(const aAX,aAY,aBX,aBY,aCX,aCY:TpvInt32);
 begin
  if OnBorder(aAX,aAY,aBX,aBY) then begin
   Fan(aAX,aAY,aBX,aBY,aCX,aCY,Max(abs(aBX-aAX),abs(aBY-aAY)));
  end else if OnBorder(aBX,aBY,aCX,aCY) then begin
   Fan(aBX,aBY,aCX,aCY,aAX,aAY,Max(abs(aCX-aBX),abs(aCY-aBY)));
  end else if OnBorder(aCX,aCY,aAX,aAY) then begin
   Fan(aCX,aCY,aAX,aAY,aBX,aBY,Max(abs(aAX-aCX),abs(aAY-aCY)));
  end else begin
   Fan(aAX,aAY,aBX,aBY,aCX,aCY,1);
  end;
 end;

begin
 result:=0;
 Resolution:=aTileResolution*aTileMapResolution;
 Left:=aTileX*aTileResolution;
 Top:=aTileY*aTileResolution;
 // The border: the own lines of the tile, in the last column (row) of tiles the last column (row) of the map
 Right:=Min(Left+aTileResolution,Resolution-1);
 Bottom:=Min(Top+aTileResolution,Resolution-1);
 Count:=aTileResolution div aStride;
 X:=Left+(aSquareI*aStride);
 Y:=Top+(aSquareJ*aStride);
 U:=Min(X+aStride,Right);
 V:=Min(Y+aStride,Bottom);
 if (aStride=2) and (((X=(Resolution-2)) and (Y=0)) or ((X=0) and (Y=(Resolution-2)))) then begin
  // The shortened square at the corner of the map next to the pole: the pentagon of its corners and the vertex of the
  // border between them by the other diagonal (the transposed one in the order of its corners transposed)
  if Y=0 then begin
   Fan(Resolution-2,0,Resolution-1,0,Resolution-1,1,1);
   Fan(Resolution-2,0,Resolution-1,1,Resolution-2,2,1);
   Fan(Resolution-1,1,Resolution-1,2,Resolution-2,2,1);
  end else begin
   Fan(0,Resolution-2,1,Resolution-1,0,Resolution-1,1);
   Fan(0,Resolution-2,2,Resolution-2,1,Resolution-1,1);
   Fan(1,Resolution-1,2,Resolution-2,2,Resolution-1,1);
  end;
  exit;
 end;
 Ring:=(aSquareI=0) or (aSquareJ=0) or (aSquareI=(Count-1)) or (aSquareJ=(Count-1));
 if Ring and ((aSquareI=0) or (aSquareI=(Count-1))) and ((aSquareJ=0) or (aSquareJ=(Count-1))) then begin
  // A corner of the ring: the diagonal through the corner of the tile
  Diagonal:=(aSquareI=0)=(aSquareJ=0);
 end else begin
  Diagonal:=SquareDiagonal(X,Y,aStride,Resolution);
 end;
 if Ring then begin
  if Diagonal then begin
   Triangle(X,Y,U,Y,U,V);
   Triangle(X,Y,U,V,X,V);
  end else begin
   Triangle(X,Y,U,Y,X,V);
   Triangle(U,Y,U,V,X,V);
  end;
 end else if Diagonal then begin
  Fan(X,Y,U,Y,U,V,1);
  Fan(X,Y,U,V,X,V,1);
 end else begin
  Fan(X,Y,U,Y,X,V,1);
  Fan(U,Y,U,V,X,V,1);
 end;
end;

// The squares of the ring of a tile at a stride above the finest step
class function TpvScene3DPlanetSurfaceGrid.TileRingSquares(const aTileResolution,aStride:TpvInt32):TpvInt32;
begin
 result:=(4*(aTileResolution div aStride))-4;
end;

// The square of the ring of a tile by its index in the order around it: the first row from the left, the last column
// downwards, the last row from the right, the first column upwards
class procedure TpvScene3DPlanetSurfaceGrid.TileRingSquare(const aTileResolution,aStride,aIndex:TpvInt32;out aSquareI,aSquareJ:TpvInt32);
var Count:TpvInt32;
begin
 Count:=aTileResolution div aStride;
 if aIndex<Count then begin
  aSquareI:=aIndex;
  aSquareJ:=0;
 end else if aIndex<((2*Count)-1) then begin
  aSquareI:=Count-1;
  aSquareJ:=(aIndex-Count)+1;
 end else if aIndex<((3*Count)-2) then begin
  aSquareI:=(Count-2)-(aIndex-((2*Count)-1));
  aSquareJ:=Count-1;
 end else begin
  aSquareI:=0;
  aSquareJ:=(Count-2)-(aIndex-((3*Count)-2));
 end;
end;

// The squares of the ring per meshlet at a stride: as many as fit into its vertices (a square has at most two fans of
// the stride, each with its own vertices and apex) and triangles
class function TpvScene3DPlanetSurfaceGrid.TileRingSquaresPerMeshlet(const aStride:TpvInt32):TpvInt32;
begin
 result:=Max(1,Min(MeshletVertices div ((2*aStride)+4),MeshletTriangles div (2*aStride)));
end;

// The meshlets of a tile at a stride: those of the squares within the ring (at the finest step all squares of the
// tile, the band included), those of the ring, those of the band of a tile in the last column and in the last row
class procedure TpvScene3DPlanetSurfaceGrid.TileMeshletCounts(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution:TpvInt32;
                                                              out aInner,aRing,aBandColumn,aBandRow:TpvInt32);
var PerSide,Resolution,RowSquares,PerMeshlet:TpvInt32;
begin
 PerSide:=((aTileResolution div aStride)+(MeshletSquaresPerSide-1)) div MeshletSquaresPerSide;
 aInner:=PerSide*PerSide;
 aRing:=0;
 aBandColumn:=0;
 aBandRow:=0;
 if aStride>1 then begin
  PerMeshlet:=TileRingSquaresPerMeshlet(aStride);
  aRing:=(TileRingSquares(aTileResolution,aStride)+(PerMeshlet-1)) div PerMeshlet;
  Resolution:=aTileResolution*aTileMapResolution;
  if aTileX=(aTileMapResolution-1) then begin
   aBandColumn:=(aTileResolution+(BandSquaresPerMeshlet-1)) div BandSquaresPerMeshlet;
  end;
  if aTileY=(aTileMapResolution-1) then begin
   RowSquares:=Min((aTileX+1)*aTileResolution,Resolution-1)-(aTileX*aTileResolution);
   aBandRow:=(RowSquares+(BandSquaresPerMeshlet-1)) div BandSquaresPerMeshlet;
  end;
 end;
end;

// The triangles of a meshlet of a tile at a stride (see the unit comment), appended to aIndices from aCount on
class procedure TpvScene3DPlanetSurfaceGrid.TileMeshletTriangles(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,
                                                                 aMeshlet:TpvInt32;var aIndices:TIndices;var aCount:TpvSizeInt);
var Resolution,Left,Top,Count,Inner,Ring,BandColumn,BandRow,PerSide,MeshletX,MeshletY,SquareI,SquareJ,Meshlet,
    PerMeshlet,Index,First,CountFans,Square:TpvInt32;
    Fans:TFans;
    SquareIndices:TSquareIndices;

 // Appends a triangle of vertices of the map at their coordinates
 procedure Emit(const aAX,aAY,aBX,aBY,aCX,aCY:TpvInt32);
 begin
  if length(aIndices)<(aCount+3) then begin
   SetLength(aIndices,(aCount*2)+768);
  end;
  aIndices[aCount+0]:=VertexIndex(aAX,aAY,aTileResolution,aTileMapResolution);
  aIndices[aCount+1]:=VertexIndex(aBX,aBY,aTileResolution,aTileMapResolution);
  aIndices[aCount+2]:=VertexIndex(aCX,aCY,aTileResolution,aTileMapResolution);
  inc(aCount,3);
 end;

 // Appends the two triangles of a square of the rule at the finest step
 procedure EmitSquare(const aX,aY:TpvInt32);
 var SquareIndex:TpvInt32;
 begin
  if SquareTriangles(aX,aY,1,aTileResolution,aTileMapResolution,SquareIndices) then begin
   if length(aIndices)<(aCount+6) then begin
    SetLength(aIndices,(aCount*2)+768);
   end;
   for SquareIndex:=0 to 5 do begin
    aIndices[aCount+SquareIndex]:=SquareIndices[SquareIndex];
   end;
   inc(aCount,6);
  end;
 end;

 // Appends the fans of a square of the stride
 procedure EmitFans(const aSquareI,aSquareJ:TpvInt32);
 var Fan,Step:TpvInt32;
 begin
  CountFans:=TileSquareFans(aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,aSquareI,aSquareJ,Fans);
  for Fan:=0 to CountFans-1 do begin
   for Step:=0 to Fans[Fan].Steps-1 do begin
    Emit(Fans[Fan].FromX+(((Fans[Fan].ToX-Fans[Fan].FromX)*Step) div Fans[Fan].Steps),
         Fans[Fan].FromY+(((Fans[Fan].ToY-Fans[Fan].FromY)*Step) div Fans[Fan].Steps),
         Fans[Fan].FromX+(((Fans[Fan].ToX-Fans[Fan].FromX)*(Step+1)) div Fans[Fan].Steps),
         Fans[Fan].FromY+(((Fans[Fan].ToY-Fans[Fan].FromY)*(Step+1)) div Fans[Fan].Steps),
         Fans[Fan].ApexX,
         Fans[Fan].ApexY);
   end;
  end;
 end;

begin
 Resolution:=aTileResolution*aTileMapResolution;
 Left:=aTileX*aTileResolution;
 Top:=aTileY*aTileResolution;
 Count:=aTileResolution div aStride;
 TileMeshletCounts(aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,Inner,Ring,BandColumn,BandRow);
 Meshlet:=aMeshlet;
 if Meshlet<Inner then begin
  // A block of 8 x 8 squares of the stride, at the finest step by the rule, else those within the ring
  PerSide:=(Count+(MeshletSquaresPerSide-1)) div MeshletSquaresPerSide;
  MeshletX:=Meshlet mod PerSide;
  MeshletY:=Meshlet div PerSide;
  for SquareJ:=MeshletY*MeshletSquaresPerSide to Min((MeshletY+1)*MeshletSquaresPerSide,Count)-1 do begin
   for SquareI:=MeshletX*MeshletSquaresPerSide to Min((MeshletX+1)*MeshletSquaresPerSide,Count)-1 do begin
    if aStride=1 then begin
     EmitSquare(Left+SquareI,Top+SquareJ);
    end else if (SquareI>0) and (SquareJ>0) and (SquareI<(Count-1)) and (SquareJ<(Count-1)) then begin
     EmitFans(SquareI,SquareJ);
    end;
   end;
  end;
  exit;
 end;
 dec(Meshlet,Inner);
 if Meshlet<Ring then begin
  // Squares of the ring in their order around the tile
  PerMeshlet:=TileRingSquaresPerMeshlet(aStride);
  First:=Meshlet*PerMeshlet;
  for Index:=First to Min(First+PerMeshlet,TileRingSquares(aTileResolution,aStride))-1 do begin
   TileRingSquare(aTileResolution,aStride,Index,SquareI,SquareJ);
   EmitFans(SquareI,SquareJ);
  end;
  exit;
 end;
 dec(Meshlet,Ring);
 if Meshlet<BandColumn then begin
  // Squares of the band beyond the last column
  for Square:=Meshlet*BandSquaresPerMeshlet to Min((Meshlet+1)*BandSquaresPerMeshlet,aTileResolution)-1 do begin
   EmitSquare(Resolution-1,Top+Square);
  end;
  exit;
 end;
 dec(Meshlet,BandColumn);
 if Meshlet<BandRow then begin
  // Squares of the band beyond the last row
  for Square:=Meshlet*BandSquaresPerMeshlet to (Min((Meshlet+1)*BandSquaresPerMeshlet,Min(Left+aTileResolution,Resolution-1)-Left))-1 do begin
   EmitSquare(Left+Square,Resolution-1);
  end;
 end;
end;

// The triangles of a tile at a stride (see the unit comment): those of all of its meshlets, appended to aIndices from
// aCount on (aCount grows by them)
class procedure TpvScene3DPlanetSurfaceGrid.TileTriangles(const aTileX,aTileY,aStride,aTileResolution,aTileMapResolution:TpvInt32;
                                                          var aIndices:TIndices;var aCount:TpvSizeInt);
var Inner,Ring,BandColumn,BandRow,Meshlet:TpvInt32;
begin
 TileMeshletCounts(aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,Inner,Ring,BandColumn,BandRow);
 for Meshlet:=0 to (Inner+Ring+BandColumn+BandRow)-1 do begin
  TileMeshletTriangles(aTileX,aTileY,aStride,aTileResolution,aTileMapResolution,Meshlet,aIndices,aCount);
 end;
end;

end.
