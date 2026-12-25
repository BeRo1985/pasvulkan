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
unit PasVulkan.Scene3D.Planet.WaterColumns;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// The sparse domain of water over a changing volume. Page entries bound
// the extraction. Its counts can then narrow the storage bounds without
// reading back the intervals or deciding any opening on the CPU.
interface

uses PasVulkan.Types,
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.WaterState;

type TpvScene3DPlanetWaterColumns=class
      private
       type TVolume=TpvScene3DPlanetVolumeData;
            TWords=TpvScene3DPlanetWaterWords;
            TLayers=array[0..3] of TpvUInt64;
            TColumnCounts=array of TpvUInt16;
            // Each profile of a coarse group samples the same page columns
            // except at the last x, last y, or both. Keep their masks apart.
            TGroup=record
             Key:TpvUInt32;
             Present,Dirty:TpvUInt64;
             //Layers:array[0..3] of TLayers;
             Limits:array[0..3] of TpvUInt32;
             Closed:TpvUInt32;
             Changed:Boolean;
             // After ListTexels the layer masks are no longer needed.
             // A volume has at most 256 pages of eight levels per column.
             case Boolean of
              false:(Layers:array[0..3] of TLayers);
              true:(Counts:array[0..63] of TpvUInt16);
            end;
            PGroup=^TGroup;
            TGroups=array of TGroup;
            TTile=array[0..63] of TpvUInt32;
            TTiles=array of TTile;
            TCounts=array[0..5] of TpvUInt32;
            TLimits=record
             Edges:TpvUInt32;
             Blocks,Changed:TCounts;
            end;
      private
       fData:TVolume;
       fResolution,fScale,fPitch:TpvInt32;
       fRebuild,fPrepared:Boolean;
       fReleaseToSurface:Boolean;
       fRetireSurface:Boolean;
       fPages,fTexels,fNextPages,fNextTexels,fDirty:TWords;
       fCounts,fNextCounts:TColumnCounts;
       fCountDirty:TpvSizeInt;
       fLimits,fConfirmedLimits:TLimits;
       fDirectory,fOrder:TWords;
       fTiles:TTiles;
       fGroups:TGroups;
       fCountTiles,fCountGroups:TpvSizeInt;
       class procedure Append(var aWords:TWords;var aCount:TpvSizeInt;const aWord:TpvUInt32); static;
       class procedure SortUnique(var aWords:TWords;const aCount:TpvSizeInt); static;
       function FindGroup(const aX,aY:TpvInt32):TpvUInt32; inline;
       function AddGroup(const aX,aY:TpvInt32):TpvUInt32;
       procedure AddRingTexel(const aX,aY:TpvInt32);
       procedure Project(const aKey:TpvUInt32;const aLayers:TLayers;const aDirty:Boolean);
       procedure GatherPages;
       procedure BuildGroups;
       procedure ListTexels;
       procedure MarkGroups(const aIndex:TpvUInt32);
       function Merge(out aTexels,aMarks:TWords;out aCapacity:TpvUInt32):Boolean;
       procedure Estimate;
       procedure FreePlan;
       function GetEdgeCapacity:TpvUInt32;
      public
       constructor Create(const aData:TpvScene3DPlanetVolumeData;const aResolution:TpvInt32); reintroduce;
       procedure MarkPage(const aKey:TpvUInt32);
       procedure MarkHeightTile(const aTileIndex:TpvInt32);
       procedure Rebuild;
       function Prepare(out aTexels,aMarks:TpvScene3DPlanetWaterWords;out aTiles,aGroups,aCapacity:TpvUInt32):Boolean;
       procedure Refine(const aMarks,aCounts:TpvScene3DPlanetWaterWords;out aCapacity:TpvUInt32);
       procedure Confirm;
       procedure Reject;
       function BlockCapacity(const aClass:TpvInt32):TpvUInt32;
       function ChangedBlockCapacity(const aClass:TpvInt32):TpvUInt32;
       property EdgeCapacity:TpvUInt32 read GetEdgeCapacity;
       property ReleaseToSurface:Boolean read fReleaseToSurface write fReleaseToSurface;
       property RetireSurface:Boolean read fRetireSurface;
       property ConfirmedTexels:TpvScene3DPlanetWaterWords read fTexels;
     end;

implementation

uses Math,
     PasVulkan.Scene3D.Planet.WaterStoreys;

const OffsetsX:array[0..3] of TpvInt32=(1,0,-1,0);
      OffsetsY:array[0..3] of TpvInt32=(0,1,0,-1);

constructor TpvScene3DPlanetWaterColumns.Create(const aData:TpvScene3DPlanetVolumeData;const aResolution:TpvInt32);
begin
 inherited Create;
 if (not assigned(aData)) or (aResolution>65535) or
    ((aResolution<>aData.ColumnResolution) and (aResolution<>(aData.ColumnResolution*2))) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Water columns do not match the volume grid');
 end;
 fData:=aData;
 fResolution:=aResolution;
 fScale:=aResolution div aData.ColumnResolution;
 fPitch:=(aResolution+63) shr 6;
 fRebuild:=true;
end;

class procedure TpvScene3DPlanetWaterColumns.Append(var aWords:TWords;var aCount:TpvSizeInt;const aWord:TpvUInt32);
begin
 if length(aWords)<=aCount then begin
  SetLength(aWords,(aCount*2)+64);
 end;
 aWords[aCount]:=aWord;
 inc(aCount);
end;

class procedure TpvScene3DPlanetWaterColumns.SortUnique(var aWords:TWords;const aCount:TpvSizeInt);
var Index,Other,Gap,Count:TpvSizeInt;
    Key:TpvUInt32;
begin
 Gap:=1;
 while Gap<(aCount div 3) do begin
  Gap:=(Gap*3)+1;
 end;
 while Gap>0 do begin
  for Index:=Gap to aCount-1 do begin
   Key:=aWords[Index];
   Other:=Index;
   while (Other>=Gap) and (aWords[Other-Gap]>Key) do begin
    aWords[Other]:=aWords[Other-Gap];
    dec(Other,Gap);
   end;
   aWords[Other]:=Key;
  end;
  Gap:=Gap div 3;
 end;
 Count:=0;
 for Index:=0 to aCount-1 do begin
  if (Count=0) or (aWords[Index]<>aWords[Count-1]) then begin
   aWords[Count]:=aWords[Index];
   inc(Count);
  end;
 end;
 SetLength(aWords,Count);
end;

procedure TpvScene3DPlanetWaterColumns.MarkPage(const aKey:TpvUInt32);
begin
 if not fRebuild then begin
  Append(fDirty,fCountDirty,aKey and ((TpvUInt32(1) shl TVolume.KeyShiftZ)-1));
 end;
end;

// A bare height tile may touch the ring even when it has no volume table.
procedure TpvScene3DPlanetWaterColumns.MarkHeightTile(const aTileIndex:TpvInt32);
var X,Y,FirstX,FirstY,Size:TpvInt32;
begin
 if fRebuild or (aTileIndex<0) or (aTileIndex>=(fData.TileMapResolution*fData.TileMapResolution)) or
    ((length(fPages)=0) and (length(fNextPages)=0)) then begin
  exit;
 end;
 Size:=fData.PagesPerTileAxis;
 FirstX:=(aTileIndex mod fData.TileMapResolution)*Size;
 FirstY:=(aTileIndex div fData.TileMapResolution)*Size;
 for Y:=FirstY to (FirstY+Size)-1 do begin
  for X:=FirstX to (FirstX+Size)-1 do begin
   MarkPage(fData.PageKey(X,Y,0));
  end;
 end;
end;

procedure TpvScene3DPlanetWaterColumns.Rebuild;
begin
 fRebuild:=true;
 fCountDirty:=0;
end;

// Directory and slots are one-based. Only tiles intersecting a page or
// its ring allocate storage, regardless of the resolution of the planet.
function TpvScene3DPlanetWaterColumns.FindGroup(const aX,aY:TpvInt32):TpvUInt32;
var Tile:TpvUInt32;
begin
 Tile:=fDirectory[((aY shr 6)*fPitch)+(aX shr 6)];
 if Tile=0 then begin
  result:=0;
 end else begin
  result:=fTiles[Tile-1][(aY and 56) or ((aX shr 3) and 7)];
 end;
end;

function TpvScene3DPlanetWaterColumns.AddGroup(const aX,aY:TpvInt32):TpvUInt32;
var Index,Local:TpvSizeInt;
    Tile:TpvUInt32;
begin
 Index:=((aY shr 6)*fPitch)+(aX shr 6);
 Tile:=fDirectory[Index];
 if Tile=0 then begin
  if fCountTiles>=length(fTiles) then begin
   SetLength(fTiles,(fCountTiles*2)+8);
  end;
  inc(fCountTiles);
  Tile:=fCountTiles;
  fDirectory[Index]:=Tile;
 end;
 Local:=(aY and 56) or ((aX shr 3) and 7);
 result:=fTiles[Tile-1][Local];
 if result=0 then begin
  if fCountGroups>=length(fGroups) then begin
   SetLength(fGroups,(fCountGroups*2)+64);
  end;
  inc(fCountGroups);
  result:=fCountGroups;
  fTiles[Tile-1][Local]:=result;
  fGroups[result-1].Key:=(TpvUInt32(aY and not 7)*TpvUInt32(fResolution))+TpvUInt32(aX and not 7);
 end;
end;

procedure TpvScene3DPlanetWaterColumns.AddRingTexel(const aX,aY:TpvInt32);
var X,Y:TpvInt32;
    Group:PGroup;
    Slot:TpvUInt32;
begin
 TVolume.WrapColumn(aX,aY,fResolution,X,Y);
 Slot:=AddGroup(X,Y);
 Group:=@fGroups[Slot-1];
 Group^.Present:=Group^.Present or (TpvUInt64(1) shl (((Y and 7) shl 3) or (X and 7)));
end;

// Invert the profile lookup, including its high-edge ghost columns. A
// coarse column contributes at 2*x and at both adjacent odd positions.
// The virtual x=C column maps to (C-1,C-1-y), and (C,C) maps to (0,0).
procedure TpvScene3DPlanetWaterColumns.Project(const aKey:TpvUInt32;const aLayers:TLayers;const aDirty:Boolean);
var PageX,PageY,PageZ,Size,FirstX,FirstY,LastX,LastY,Other:TpvInt32;
 procedure Rectangle(const aLeft,aTop,aRight,aBottom:TpvInt32);
 var X,Y,Kind,WordIndex:TpvInt32;
     Slot:TpvUInt32;
     Group:PGroup;
     Mask:TpvUInt64;
 begin
  // Each rectangle ends on an 8x8 boundary. It can start one texel
  // before one, covering only the last column or row of that group.
  for Y:=(aTop shr 3) to (aBottom shr 3) do begin
   for X:=(aLeft shr 3) to (aRight shr 3) do begin
    Mask:=High(TpvUInt64);
    if (X shl 3)<aLeft then begin
     Mask:=Mask and TpvUInt64($8080808080808080);
    end;
    if (Y shl 3)<aTop then begin
     Mask:=Mask and TpvUInt64($ff00000000000000);
    end;
    if aDirty then begin
     Slot:=FindGroup(X shl 3,Y shl 3);
     if Slot<>0 then begin
      Group:=@fGroups[Slot-1];
      Group^.Dirty:=Group^.Dirty or Mask;
     end;
    end else begin
     Slot:=AddGroup(X shl 3,Y shl 3);
     Group:=@fGroups[Slot-1];
     Group^.Present:=Group^.Present or Mask;
     for Kind:=0 to 3 do begin
      if (((Kind and 1)<>0) or ((X shl 3)>=aLeft)) and (((Kind and 2)<>0) or ((Y shl 3)>=aTop)) then begin
       for WordIndex:=0 to high(aLayers) do begin
        Group^.Layers[Kind][WordIndex]:=Group^.Layers[Kind][WordIndex] or aLayers[WordIndex];
       end;
      end;
     end;
    end;
   end;
  end;
  if not aDirty then begin
   for X:=aLeft to aRight do begin
    AddRingTexel(X,aTop-1);
    AddRingTexel(X,aBottom+1);
   end;
   for Y:=aTop to aBottom do begin
    AddRingTexel(aLeft-1,Y);
    AddRingTexel(aRight+1,Y);
   end;
  end;
 end;
begin
 fData.KeyToPage(aKey,PageX,PageY,PageZ);
 Size:=TVolume.PageSize*fScale;
 FirstX:=Max(0,(PageX*Size)-(fScale-1));
 FirstY:=Max(0,(PageY*Size)-(fScale-1));
 LastX:=((PageX+1)*Size)-1;
 LastY:=((PageY+1)*Size)-1;
 Rectangle(FirstX,FirstY,LastX,LastY);
 if fScale=2 then begin
  if PageX=(fData.PagesPerAxis-1) then begin
   Other:=(fData.PagesPerAxis-1)-PageY;
   Rectangle(fResolution-1,Max(0,(Other*Size)-1),fResolution-1,((Other+1)*Size)-1);
  end;
  if PageY=(fData.PagesPerAxis-1) then begin
   Other:=(fData.PagesPerAxis-1)-PageX;
   Rectangle(Max(0,(Other*Size)-1),fResolution-1,((Other+1)*Size)-1,fResolution-1);
  end;
  if (PageX=0) and (PageY=0) then begin
   Rectangle(fResolution-1,fResolution-1,fResolution-1,fResolution-1);
  end;
 end;
end;

// Only a full rebuild walks the directory. A normal batch revisits the
// last sparse list and the dirty page columns, including removed pages.
procedure TpvScene3DPlanetWaterColumns.GatherPages;
var TileIndex,Index,Axis,Stride,Layer,X,Y:TpvInt32;
    Count:TpvSizeInt;
    Table:TVolume.PTileTable;
begin
 fNextPages:=nil;
 if fRebuild then begin
  Count:=0;
  Axis:=fData.PagesPerTileAxis;
  Stride:=Axis*Axis;
  for TileIndex:=0 to (fData.TileMapResolution*fData.TileMapResolution)-1 do begin
   Table:=fData.GetTileTableByIndex(TileIndex);
   if assigned(Table) then begin
    for Index:=0 to Stride-1 do begin
     for Layer:=0 to fData.PageLayers-1 do begin
      if (Table^.Entries[(Layer*Stride)+Index] and TVolume.EntryPageMask)<>TVolume.EntryUntouched then begin
       X:=((TileIndex mod fData.TileMapResolution)*Axis)+(Index mod Axis);
       Y:=((TileIndex div fData.TileMapResolution)*Axis)+(Index div Axis);
       Append(fNextPages,Count,fData.PageKey(X,Y,0));
       break;
      end;
     end;
    end;
   end;
  end;
 end else begin
  SortUnique(fDirty,fCountDirty);
  Count:=length(fPages)+length(fDirty);
  SetLength(fNextPages,Count);
  if length(fPages)>0 then begin
   Move(fPages[0],fNextPages[0],length(fPages)*SizeOf(TpvUInt32));
  end;
  if length(fDirty)>0 then begin
   Move(fDirty[0],fNextPages[length(fPages)],length(fDirty)*SizeOf(TpvUInt32));
  end;
 end;
 SortUnique(fNextPages,Count);
end;

procedure TpvScene3DPlanetWaterColumns.BuildGroups;
var Index,Count,Current:TpvSizeInt;
    Axis,Stride,X,Y,Z,Tile,Entry:TpvInt32;
    Table:TVolume.PTileTable;
    Layers:TLayers;
begin
 SetLength(fDirectory,fPitch*fPitch);
 Axis:=fData.PagesPerTileAxis;
 Stride:=Axis*Axis;
 Count:=0;
 for Index:=0 to length(fNextPages)-1 do begin
  fData.KeyToPage(fNextPages[Index],X,Y,Z);
  Tile:=((Y div Axis)*fData.TileMapResolution)+(X div Axis);
  Table:=fData.GetTileTableByIndex(Tile);
  if assigned(Table) then begin
   Entry:=((Y mod Axis)*Axis)+(X mod Axis);
   FillChar(Layers,SizeOf(Layers),#0);
   for Z:=0 to fData.PageLayers-1 do begin
    if (Table^.Entries[(Z*Stride)+Entry] and TVolume.EntryPageMask)<>TVolume.EntryUntouched then begin
     Layers[Z shr 6]:=Layers[Z shr 6] or (TpvUInt64(1) shl (Z and 63));
    end;
   end;
   if (Layers[0] or Layers[1] or Layers[2] or Layers[3])<>0 then begin
    Project(fNextPages[Index],Layers,false);
    fNextPages[Count]:=fNextPages[Index];
    inc(Count);
   end;
  end;
 end;
 SetLength(fNextPages,Count);
 // Previously managed columns need the actual surface bed for their
 // last transfer. Only real pages enter fNextPages. Drop the extra ring
 // in the same publication, after returning its amounts to the map.
 fRetireSurface:=false;
 if fReleaseToSurface and (length(fPages)>0) then begin
  FillChar(Layers,SizeOf(Layers),#0);
  Current:=0;
  for Index:=0 to length(fPages)-1 do begin
   while (Current<Count) and (fNextPages[Current]<fPages[Index]) do begin
    inc(Current);
   end;
   if (Current>=Count) or (fNextPages[Current]<>fPages[Index]) then begin
    Project(fPages[Index],Layers,false);
    // When the whole domain disappears the final empty transfer owns it.
    fRetireSurface:=Count>0;
   end;
  end;
 end;
 //if (not fRebuild) and (Count>0) then begin
 if (not fRebuild) and (fCountGroups>0) then begin
  FillChar(Layers,SizeOf(Layers),#0);
  for Index:=0 to length(fDirty)-1 do begin
   Project(fDirty[Index],Layers,true);
  end;
 end;
end;

function ColumnKind(const aX,aY:TpvInt32):TpvInt32; inline;
begin
 result:=Ord((aX and 7)=7) or (Ord((aY and 7)=7) shl 1);
end;

// Away from occupied layers the profile is monotone. An eight-level
// layer can add at most four air runs. A coarse profile counts the union
// of the participating layers, never the sum of their individual counts.
procedure TpvScene3DPlanetWaterColumns.ListTexels;
var Index,First,Last,Count:TpvSizeInt;
    X,Y,LocalX,LocalY,Kind,WordIndex,Limit:TpvInt32;
    Key,Slot:TpvUInt32;
    Bits:TpvUInt64;
    Group:PGroup;
begin
 SetLength(fOrder,fCountGroups);
 for Index:=0 to fCountGroups-1 do begin
  Group:=@fGroups[Index];
  fOrder[Index]:=Group^.Key;
  Group^.Changed:=fRebuild;
  for Kind:=0 to 3 do begin
   Limit:=1;
   for WordIndex:=0 to high(TLayers) do begin
    Bits:=Group^.Layers[Kind][WordIndex];
    while Bits<>0 do begin
     Bits:=Bits and (Bits-1);
     inc(Limit,TVolume.PageSize div 2);
    end;
   end;
   Group^.Limits[Kind]:=Min(Limit,fData.CountLevels div 2);
  end;
 end;
 SortUnique(fOrder,fCountGroups);
 // Visit the eight rows of a strip of groups in order, not one whole
 // group after the other. The output is sorted without a per-texel sort.
 Count:=0;
 First:=0;
 while First<fCountGroups do begin
  Y:=fOrder[First] div TpvUInt32(fResolution);
  Last:=First;
  while (Last<fCountGroups) and ((fOrder[Last] div TpvUInt32(fResolution))=TpvUInt32(Y)) do begin
   inc(Last);
  end;
  for LocalY:=0 to 7 do begin
   for Index:=First to Last-1 do begin
    Key:=fOrder[Index];
    X:=Key mod TpvUInt32(fResolution);
    Slot:=FindGroup(X,Y);
    Group:=@fGroups[Slot-1];
    Bits:=(Group^.Present shr (LocalY shl 3)) and $ff;
    for LocalX:=0 to 7 do begin
     if (Bits and (TpvUInt64(1) shl LocalX))<>0 then begin
      Append(fNextTexels,Count,Key+TpvUInt32((LocalY*fResolution)+LocalX));
     end;
    end;
   end;
  end;
  First:=Last;
 end;
 SetLength(fNextTexels,Count);
end;

// Mirror the device's invalidation of the owners of the four sides.
// The center may already be absent after a removal.
procedure TpvScene3DPlanetWaterColumns.MarkGroups(const aIndex:TpvUInt32);
var X,Y,OtherX,OtherY,Side:TpvInt32;
    Slot:TpvUInt32;
begin
 X:=aIndex mod TpvUInt32(fResolution);
 Y:=aIndex div TpvUInt32(fResolution);
 Slot:=FindGroup(X,Y);
 if Slot<>0 then begin
  fGroups[Slot-1].Changed:=true;
 end;
 for Side:=0 to 3 do begin
  OtherX:=X+OffsetsX[Side];
  OtherY:=Y+OffsetsY[Side];
  if ((OtherX shr 3)<>(X shr 3)) or ((OtherY shr 3)<>(Y shr 3)) then begin
   TVolume.WrapColumn(X+OffsetsX[Side],Y+OffsetsY[Side],fResolution,OtherX,OtherY);
   Slot:=FindGroup(OtherX,OtherY);
   if Slot<>0 then begin
    fGroups[Slot-1].Changed:=true;
   end;
  end;
 end;
end;

function TpvScene3DPlanetWaterColumns.Merge(out aTexels,aMarks:TWords;out aCapacity:TpvUInt32):Boolean;
var I,J,Count,Index:TpvSizeInt;
    Key,Flag,Slot:TpvUInt32;
    X,Y,Local:TpvInt32;
    Capacity:TpvUInt64;
    Group:PGroup;
begin
 result:=false;
 SetLength(aTexels,length(fTexels)+length(fNextTexels));
 SetLength(aMarks,length(aTexels)*2);
 SetLength(fNextCounts,length(fNextTexels));
 Count:=0;
 Capacity:=0;
 I:=0;
 J:=0;
 while (I<length(fTexels)) or (J<length(fNextTexels)) do begin
  if (J>=length(fNextTexels)) or ((I<length(fTexels)) and (fTexels[I]<fNextTexels[J])) then begin
   Key:=fTexels[I];
   Flag:=3;
   inc(I);
   // The conservative union also covers an unmasked extraction.
   inc(Capacity);
  end else begin
   Key:=fNextTexels[J];
   X:=Key mod TpvUInt32(fResolution);
   Y:=Key div TpvUInt32(fResolution);
   Slot:=FindGroup(X,Y);
   Group:=@fGroups[Slot-1];
   Local:=((Y and 7) shl 3) or (X and 7);
   Group^.Counts[Local]:=Group^.Limits[ColumnKind(X,Y)];
   //inc(Capacity,Group^.Limits[ColumnKind(X,Y)]);
   inc(Capacity,Group^.Counts[Local]);
   // Zero means that this column has no confirmed extraction count.
   fNextCounts[J]:=0;
   if (I<length(fTexels)) and (fTexels[I]=Key) then begin
    //Flag:=Ord(fRebuild or ((Group^.Dirty and (TpvUInt64(1) shl (((Y and 7) shl 3) or (X and 7))))<>0));
    Flag:=Ord(fRebuild or ((Group^.Dirty and (TpvUInt64(1) shl Local))<>0));
    if Flag=0 then begin
     fNextCounts[J]:=fCounts[I];
    end;
    inc(I);
   end else begin
    Flag:=1;
   end;
   inc(J);
  end;
  if Flag<>0 then begin
   result:=true;
   if not fRebuild then begin
    MarkGroups(Key);
   end;
  end;
  aTexels[Count]:=Key;
  aMarks[Count]:=Flag;
  inc(Count);
 end;
 if Capacity>High(TpvUInt32) then begin
  //raise EpvScene3DPlanetWaterStoreys.Create('Water column capacity exceeds the device index range');
  raise EpvScene3DPlanetWaterCapacity.Create('Water column capacity exceeds the device index range');
 end;
 aCapacity:=TpvUInt32(Capacity);
 SetLength(aTexels,Count);
 SetLength(aMarks,Count*2);
 for Index:=0 to Count-1 do begin
  aMarks[Count+Index]:=TpvScene3DPlanetWaterStoreys.AreaOne;
 end;
end;

// Every occupied column has an open top. Two sorted profiles of A and B
// intervals can have no more than A+B-1 openings. This bounds allocation
// without evaluating any sample or deciding an edge on the CPU.
procedure TpvScene3DPlanetWaterColumns.Estimate;
var Index:TpvSizeInt;
    Local,BaseX,BaseY,X,Y,OtherX,OtherY,Side,Prior,SizeClass:TpvInt32;
    Key,OtherKey,Slot,Limit,Columns,Storeys,Sides,Edges,Minimum,Maximum,Blocks:TpvUInt32;
    Neighbors:array[0..3] of TpvUInt32;
    Group,Other:PGroup;
    Total:TpvUInt64;
    Duplicate:Boolean;
begin
 Total:=0;
 FillChar(fLimits,SizeOf(fLimits),#0);
 for Index:=0 to fCountGroups-1 do begin
  Group:=@fGroups[Index];
  BaseX:=Group^.Key mod TpvUInt32(fResolution);
  BaseY:=Group^.Key div TpvUInt32(fResolution);
  Columns:=0;
  Storeys:=0;
  Sides:=0;
  Edges:=0;
  for Local:=0 to 63 do begin
   if (Group^.Present and (TpvUInt64(1) shl Local))=0 then begin
    continue;
   end;
   X:=BaseX+(Local and 7);
   Y:=BaseY+(Local shr 3);
   Key:=(TpvUInt32(Y)*TpvUInt32(fResolution))+TpvUInt32(X);
   //Limit:=Group^.Limits[ColumnKind(X,Y)];
   Limit:=Group^.Counts[Local];
   inc(Columns);
   inc(Storeys,Limit);
   for Side:=0 to 3 do begin
    OtherX:=X+OffsetsX[Side];
    OtherY:=Y+OffsetsY[Side];
    if (OtherX<0) or (OtherX>=fResolution) or (OtherY<0) or (OtherY>=fResolution) then begin
     TVolume.WrapColumn(X+OffsetsX[Side],Y+OffsetsY[Side],fResolution,OtherX,OtherY);
    end;
    OtherKey:=(TpvUInt32(OtherY)*TpvUInt32(fResolution))+TpvUInt32(OtherX);
    Neighbors[Side]:=OtherKey;
    if OtherKey<=Key then begin
     continue;
    end;
    Duplicate:=false;
    for Prior:=0 to Side-1 do begin
     if Neighbors[Prior]=OtherKey then begin
      Duplicate:=true;
      break;
     end;
    end;
    if Duplicate then begin
     continue;
    end;
    Slot:=FindGroup(OtherX,OtherY);
    if Slot<>0 then begin
     Other:=@fGroups[Slot-1];
     if (Other^.Present and (TpvUInt64(1) shl (((OtherY and 7) shl 3) or (OtherX and 7))))<>0 then begin
      inc(Sides);
      //inc(Edges,(Limit+Other^.Limits[ColumnKind(OtherX,OtherY)])-1);
      inc(Edges,(Limit+Other^.Counts[((OtherY and 7) shl 3) or (OtherX and 7)])-1);
     end;
    end;
   end;
  end;
  inc(Total,Edges);
  // Four header words and 64 pairs of offsets, two counts per column,
  // two words per storey and five per edge, as in the group allocator.
  //Minimum:=132+(4*Columns)+(5*Sides);
  Minimum:=132+(4*Columns)+(2*Group^.Closed)+(5*Sides);
  Maximum:=132+(2*Columns)+(2*Storeys)+(5*Edges);
  for SizeClass:=0 to 5 do begin
   if ((SizeClass=0) or (Maximum>(128 shl SizeClass))) and
      ((SizeClass=5) or (Minimum<=(256 shl SizeClass))) then begin
    if SizeClass=5 then begin
     Blocks:=(Maximum+8190) div 8191;
    end else begin
     Blocks:=1;
    end;
    inc(fLimits.Blocks[SizeClass],Blocks);
    if Group^.Changed then begin
     inc(fLimits.Changed[SizeClass],Blocks);
    end;
   end;
  end;
 end;
 if Total>High(TpvUInt32) then begin
  //raise EpvScene3DPlanetWaterStoreys.Create('Water edge capacity exceeds the device index range');
  raise EpvScene3DPlanetWaterCapacity.Create('Water edge capacity exceeds the device index range');
 end;
 fLimits.Edges:=TpvUInt32(Total);
end;

procedure TpvScene3DPlanetWaterColumns.FreePlan;
begin
 fDirectory:=nil;
 fOrder:=nil;
 fTiles:=nil;
 fGroups:=nil;
 fCountTiles:=0;
 fCountGroups:=0;
end;

function TpvScene3DPlanetWaterColumns.Prepare(out aTexels,aMarks:TpvScene3DPlanetWaterWords;
                                              out aTiles,aGroups,aCapacity:TpvUInt32):Boolean;
begin
 result:=false;
 aTexels:=nil;
 aMarks:=nil;
 aTiles:=0;
 aGroups:=0;
 aCapacity:=0;
 //if fPrepared or ((not fRebuild) and (fCountDirty=0)) then begin
 if fPrepared or ((not fRebuild) and (fCountDirty=0) and not fRetireSurface) then begin
  exit;
 end;
 try
  GatherPages;
  BuildGroups;
  ListTexels;
  result:=Merge(aTexels,aMarks,aCapacity);
  if result then begin
   Estimate;
   aTiles:=fCountTiles;
   aGroups:=fCountGroups;
   fOrder:=nil;
   fPrepared:=true;
  end else begin
   fNextPages:=nil;
   fNextTexels:=nil;
   fNextCounts:=nil;
   aTexels:=nil;
   aMarks:=nil;
   aCapacity:=0;
  end;
  fRebuild:=false;
  fDirty:=nil;
  fCountDirty:=0;
 finally
  //FreePlan;
  if not fPrepared then begin
   FreePlan;
  end;
 end;
end;

// Counts follow the merged key list. A masked device extraction supplies
// only changed columns. A complete mirror may also supply the unchanged
// counts. Keep the compact list in confirmed key order in either case.
procedure TpvScene3DPlanetWaterColumns.Refine(const aMarks,aCounts:TpvScene3DPlanetWaterWords;out aCapacity:TpvUInt32);
var I,J:TpvSizeInt;
    Key,Flag,Count:TpvUInt32;
    X,Y,Local:TpvInt32;
    Capacity:TpvUInt64;
    Group:PGroup;
begin
 if (not fPrepared) or ((TpvUInt64(length(aCounts))*2)<>TpvUInt64(length(aMarks))) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Missing or inconsistent water extraction counts');
 end;
 for I:=0 to fCountGroups-1 do begin
  fGroups[I].Closed:=0;
 end;
 Capacity:=0;
 J:=0;
 for I:=0 to length(aCounts)-1 do begin
  Flag:=aMarks[I];
  if Flag=3 then begin
   continue;
  end;
  if (Flag>1) or (J>=length(fNextTexels)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Invalid water extraction marks');
  end;
  Key:=fNextTexels[J];
  X:=Key mod TpvUInt32(fResolution);
  Y:=Key div TpvUInt32(fResolution);
  Local:=((Y and 7) shl 3) or (X and 7);
  Group:=@fGroups[FindGroup(X,Y)-1];
  Count:=aCounts[I] and $7fffffff;
  if (Count>TpvUInt32(fData.CountLevels div 2)) or ((Count=0) and (Flag=1)) then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Invalid water column storey count');
  end;
  if Count=0 then begin
   Count:=fNextCounts[J];
  end;
  if Count>0 then begin
   fNextCounts[J]:=Count;
   Group^.Counts[Local]:=Count;
   inc(Group^.Closed,Count-1);
  end;
  // An unchanged column confirmed without Refine retains its page bound.
  inc(Capacity,Group^.Counts[Local]);
  inc(J);
 end;
 if (J<>length(fNextTexels)) or (Capacity>High(TpvUInt32)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Invalid water extraction size');
 end;
 Estimate;
 aCapacity:=TpvUInt32(Capacity);
end;

procedure TpvScene3DPlanetWaterColumns.Confirm;
begin
 if fPrepared then begin
  fPages:=fNextPages;
  fTexels:=fNextTexels;
  fCounts:=fNextCounts;
  fNextPages:=nil;
  fNextTexels:=nil;
  fNextCounts:=nil;
  fConfirmedLimits:=fLimits;
  fPrepared:=false;
  FreePlan;
 end;
end;

procedure TpvScene3DPlanetWaterColumns.Reject;
begin
 fRetireSurface:=false;
 fNextPages:=nil;
 fNextTexels:=nil;
 fNextCounts:=nil;
 fPrepared:=false;
 fLimits:=fConfirmedLimits;
 FreePlan;
 Rebuild;
end;

function TpvScene3DPlanetWaterColumns.GetEdgeCapacity:TpvUInt32;
begin
 result:=fLimits.Edges;
end;

function TpvScene3DPlanetWaterColumns.BlockCapacity(const aClass:TpvInt32):TpvUInt32;
begin
 result:=fLimits.Blocks[aClass];
end;

function TpvScene3DPlanetWaterColumns.ChangedBlockCapacity(const aClass:TpvInt32):TpvUInt32;
begin
 result:=fLimits.Changed[aClass];
end;

end.
