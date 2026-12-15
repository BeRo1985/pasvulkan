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

interface

uses PasVulkan.Types;

type // The rule of the triangles of the surface, see the unit comment
     TpvScene3DPlanetSurfaceGrid=record
      public
       type // The six vertex indices of the two triangles of a square
            TSquareIndices=array[0..5] of TpvUInt32;
      public
       class procedure WrapVertex(const aX,aY,aStride,aResolution:TpvInt32;out aWrappedX,aWrappedY:TpvInt32); static;
       class function VertexIndex(const aX,aY,aTileResolution,aTileMapResolution:TpvInt32):TpvUInt32; static;
       class function SquareDrawn(const aX,aY,aStride,aResolution:TpvInt32):Boolean; static;
       class function SquareDiagonal(const aX,aY,aStride,aResolution:TpvInt32):Boolean; static;
       class function SquareTriangles(const aX,aY,aStride,aTileResolution,aTileMapResolution:TpvInt32;out aIndices:TSquareIndices):Boolean; static;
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

end.
