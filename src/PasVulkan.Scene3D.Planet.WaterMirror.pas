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
unit PasVulkan.Scene3D.Planet.WaterMirror;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

interface

uses PasVulkan.Types,
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.WaterStoreys,
     PasVulkan.Scene3D.Planet.WaterState;

// Rebuild the dry graph from a confirmed volume and the matching ground heights.
// The caller keeps both stable until the extraction has finished.
function BuildWaterMirror(const aData:TpvScene3DPlanetVolumeData;const aResolution:TpvInt32;
                          const aTexels,aMarks:TpvScene3DPlanetWaterWords;
                          const aGround:TpvScene3DPlanetWaterStoreysExtraction.TGroundHeightEvent;
                          const aParameters:TpvScene3DPlanetWaterStoreys.PParameters=nil):TpvScene3DPlanetWaterWords;

implementation

uses SysUtils;

function BuildWaterMirror(const aData:TpvScene3DPlanetVolumeData;const aResolution:TpvInt32;
                          const aTexels,aMarks:TpvScene3DPlanetWaterWords;
                          const aGround:TpvScene3DPlanetWaterStoreysExtraction.TGroundHeightEvent;
                          const aParameters:TpvScene3DPlanetWaterStoreys.PParameters):TpvScene3DPlanetWaterWords;
type TWater=TpvScene3DPlanetWaterStoreys;
     TState=TpvScene3DPlanetWaterState;
var Water:TWater;
    Extraction:TpvScene3DPlanetWaterStoreysExtraction;
    Intervals:TWater.TIntervals;
    Layers:TWater.TLayers;
    Flags:array of TpvUInt8;
    Index,Count,Slot:TpvSizeInt;
    X,Y,Units,CountLayers:TpvInt32;
    Area,Offset:TpvUInt32;
    Smooth:Boolean;
begin
 result:=nil;
 Count:=length(aTexels);
 if (not assigned(aData)) or (TpvInt64(length(aMarks))<>(TpvInt64(Count)*2)) then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Incomplete water mirror input');
 end;
 Water:=TWater.Create(aResolution);
 try
  if assigned(aParameters) then begin
   Water.Parameters:=aParameters^;
  end;
  Extraction:=TpvScene3DPlanetWaterStoreysExtraction.Create(aData,aResolution);
  try
   Extraction.OnGroundHeight:=aGround;
   Units:=TWater.UnitsPerBound(aData.LevelHeight);
   Flags:=nil;
   SetLength(Flags,Count);
   Slot:=0;
   for Index:=0 to Count-1 do begin
    if (TpvInt64(aTexels[Index])>=(TpvInt64(aResolution)*aResolution)) or
       ((Index>0) and (aTexels[Index]<=aTexels[Index-1])) then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Invalid or unordered water mirror texels');
    end;
    if aMarks[Index]=3 then begin
     continue;
    end;
    if aMarks[Index]>1 then begin
     raise EpvScene3DPlanetWaterStoreys.Create('Invalid water mirror mark');
    end;
    X:=TpvInt32(aTexels[Index]) mod aResolution;
    Y:=TpvInt32(aTexels[Index]) div aResolution;
    Area:=aMarks[Count+Index];
    if Area=0 then begin
     Area:=TWater.AreaOne;
    end;
    CountLayers:=Extraction.ExtractTexel(X,Y,Intervals,Smooth);
    TWater.LayersOfIntervals(Intervals,CountLayers,Layers,Units);
    Water.MarkTexel(X,Y,Layers,CountLayers,Area);
    // ApplyTopology sorts by key and omits empty texels. Keep the original change
    // bits in the same compact order, even though we rebuild every retained texel.
    if CountLayers>0 then begin
     Flags[Slot]:=aMarks[Index] or (Ord(Smooth) shl 1);
     inc(Slot);
    end;
   end;
  finally
   FreeAndNil(Extraction);
  end;
  Water.ApplyTopology;
  if Water.CountTexels<>Slot then begin
   raise EpvScene3DPlanetWaterStoreys.Create('Inconsistent water mirror topology');
  end;
  result:=TState.Pack(Water);
  Offset:=result[16];
  for Index:=0 to Slot-1 do begin
   result[Offset+8]:=Flags[Index];
   inc(Offset,TState.Strides[0]);
  end;
 finally
  FreeAndNil(Water);
 end;
end;

end.
