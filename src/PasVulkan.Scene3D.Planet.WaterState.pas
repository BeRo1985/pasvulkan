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
unit PasVulkan.Scene3D.Planet.WaterState;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

interface

uses SysUtils,
     PasVulkan.Types,
     PasVulkan.Scene3D.Planet.WaterStoreys;

type TpvScene3DPlanetWaterWords=array of TpvUInt32;

     // Word offsets shared with planet_water_storeys.glsl. No pointers, enums or Pascal
     // record padding cross the device boundary. Capacities are independent of counts.
     TpvScene3DPlanetWaterState=record
      public
       const HeaderWords=64;
             Strides:array[0..6] of TpvUInt32=(12,10,18,5,9,7,1);
       type TWords=TpvScene3DPlanetWaterWords;
            TWater=TpvScene3DPlanetWaterStoreys;
            TLimits=record
             Texels,Storeys,Edges,BoundAmounts,Pumps,Falls:TpvUInt32;
            end;
      public
       Header:array[0..HeaderWords-1] of TpvUInt32;
       Size:TpvUInt32;
       procedure Initialize(const aResolution:TpvUInt32;const aRevision:TpvUInt64;const aParameters:TWater.TParameters;
                            const aLimits:TLimits);
       class function Pack(const aWater:TWater):TWords; static;
       class procedure Compare(const aWater:TWater;const aWords:TWords;const aTopology:Boolean); static;
       class procedure CompareWords(const aExpected,aWords:TWords;const aTopology,aSmooth:Boolean); static;
       class procedure ExplicitLayers(const aPrevious,aCurrent:TWater;out aTexels,aMarks,aExtraction:TWords); static;
     end;

implementation

uses Math;

procedure TpvScene3DPlanetWaterState.Initialize(const aResolution:TpvUInt32;const aRevision:TpvUInt64;
                                               const aParameters:TWater.TParameters;const aLimits:TLimits);
var Index:TpvInt32;
    Count,Total:TpvUInt64;
begin
 FillChar(Header,SizeOf(Header),#0);
 Header[1]:=aResolution;
 Header[2]:=TpvUInt32(aRevision and $ffffffff);
 Header[3]:=TpvUInt32(aRevision shr 32);
 Header[10]:=aLimits.Texels;
 Header[11]:=aLimits.Storeys;
 Header[12]:=aLimits.Edges;
 Header[13]:=aLimits.BoundAmounts;
 Header[14]:=aLimits.Pumps;
 Header[15]:=aLimits.Falls;
 Total:=HeaderWords;
 for Index:=0 to 6 do begin
  Header[16+Index]:=TpvUInt32(Total);
  if Index=6 then begin
   Count:=TpvUInt64(aLimits.Edges)*2;
  end else begin
   Count:=Header[10+Index];
  end;
  inc(Total,Count*Strides[Index]);
  if (Total>High(TpvUInt32)) or (Total>(TpvUInt64(High(TpvSizeInt)) div SizeOf(TpvUInt32))) then begin
   //raise EpvScene3DPlanetWaterStoreys.Create('Water state address range exhausted');
   raise EpvScene3DPlanetWaterCapacity.Create('Water state address range exhausted');
  end;
 end;
 Size:=TpvUInt32(Total);
 Header[23]:=aParameters.Solver;
 Header[24]:=aParameters.KappaInverse;
 Header[25]:=aParameters.Conductance;
 Header[26]:=aParameters.Strength;
 Header[27]:=aParameters.Attenuation;
 Header[28]:=aParameters.PressureConductanceFactor;
 Header[29]:=aParameters.PressureAttenuation;
 Header[30]:=aParameters.ReferenceOpening;
 Header[31]:=aParameters.Iterations;
 Header[32]:=aParameters.Tolerance;
 Header[33]:=aParameters.VacuumHead;
 Header[34]:=aParameters.FallThreshold;
 Header[35]:=aParameters.SmoothingSteps;
end;

class function TpvScene3DPlanetWaterState.Pack(const aWater:TWater):TWords;
var State:TpvScene3DPlanetWaterState;
    Limits:TLimits;
    Index,Side:TpvInt32;
    Offset,Owner:TpvUInt32;
    Texel:TWater.PTexel;
    Storey:TWater.PStorey;
    Edge:TWater.PEdge;
    Bound:TWater.PBoundAmount;
    Pump:TWater.PPump;
    Fall:TWater.PFall;
 procedure Put64(const aOffset:TpvUInt32;const aValue:TpvInt64);
 begin
  result[aOffset]:=TpvUInt32(TpvUInt64(aValue) and $ffffffff);
  result[aOffset+1]:=TpvUInt32(TpvUInt64(aValue) shr 32);
 end;
begin
 Limits.Texels:=aWater.CountTexels;
 Limits.Storeys:=aWater.CountStoreys;
 Limits.Edges:=aWater.CountEdges;
 Limits.BoundAmounts:=aWater.CountBoundAmounts;
 Limits.Pumps:=aWater.CountPumps;
 Limits.Falls:=Max(aWater.CountFalls,aWater.CountEdges);
 State.Initialize(aWater.Resolution,aWater.TopologyRevision,aWater.Parameters,Limits);
 result:=nil;
 SetLength(result,State.Size);
 Move(State.Header[0],result[0],SizeOf(State.Header));
 Move(result[10],result[4],6*SizeOf(TpvUInt32));
 result[9]:=aWater.CountFalls;
 Offset:=result[16];
 for Index:=0 to aWater.CountTexels-1 do begin
  Texel:=@aWater.Texels[Index];
  result[Offset]:=Texel^.Index;
  result[Offset+1]:=Texel^.FirstStorey;
  result[Offset+2]:=Texel^.CountStoreys;
  result[Offset+3]:=Texel^.Area;
  for Side:=0 to 3 do begin
   result[Offset+4+Side]:=Texel^.SideConductance[Side];
  end;
  result[Offset+8]:=Ord(Texel^.Marked);
  inc(Offset,Strides[0]);
 end;
 Offset:=result[17];
 for Index:=0 to aWater.CountStoreys-1 do begin
  Storey:=@aWater.Storeys[Index];
  result[Offset]:=Storey^.Texel;
  result[Offset+1]:=TpvUInt32(Storey^.Bottom);
  result[Offset+2]:=TpvUInt32(Storey^.Ceiling);
  Put64(Offset+3,Storey^.Amount);
//result[Offset+5]:=Ord(Storey^.Pressurized) or (Ord(Storey^.WarmValid) shl 1);
  result[Offset+5]:=Ord(Storey^.Pressurized) or (Ord(Storey^.WarmValid) shl 1) or (TpvUInt32(Storey^.Rise and $3fffffff) shl 2);
  Put64(Offset+6,Storey^.Warm);
  result[Offset+8]:=Storey^.FirstEdge;
  result[Offset+9]:=Storey^.CountEdges;
  inc(Offset,Strides[1]);
 end;
 Offset:=result[18];
 for Index:=0 to aWater.CountEdges-1 do begin
  Edge:=@aWater.Edges[Index];
  result[Offset]:=Edge^.StoreyA;
  result[Offset+1]:=Edge^.StoreyB;
  result[Offset+2]:=Edge^.Side;
  result[Offset+3]:=TpvUInt32(Edge^.Low);
  result[Offset+4]:=TpvUInt32(Edge^.High);
  result[Offset+5]:=Edge^.Conductance;
  Put64(Offset+6,Edge^.FlowAB);
  Put64(Offset+8,Edge^.FlowBA);
  Put64(Offset+10,Edge^.TransferAB);
  Put64(Offset+12,Edge^.TransferBA);
  result[Offset+14]:=Ord(Edge^.Kind);
  result[Offset+15]:=Ord(Edge^.PressurizedA);
  Put64(Offset+16,Edge^.FixedHead);
  Owner:=result[16]+(TpvUInt32(aWater.Storeys[Edge^.StoreyA].Texel)*Strides[0]);
  inc(result[Owner+10]);
  inc(Offset,Strides[2]);
 end;
 Offset:=result[16];
 Owner:=0;
 for Index:=0 to aWater.CountTexels-1 do begin
  result[Offset+9]:=Owner;
  inc(Owner,result[Offset+10]);
  inc(Offset,Strides[0]);
 end;
 Offset:=result[19];
 for Index:=0 to aWater.CountBoundAmounts-1 do begin
  Bound:=@aWater.BoundAmounts[Index];
  result[Offset]:=Bound^.TexelIndex;
  result[Offset+1]:=TpvUInt32(Bound^.Bottom);
  result[Offset+2]:=TpvUInt32(Bound^.Ceiling);
  Put64(Offset+3,Bound^.Amount);
  inc(Offset,Strides[3]);
 end;
 Offset:=result[20];
 for Index:=0 to aWater.CountPumps-1 do begin
  Pump:=@aWater.Pumps[Index];
  result[Offset]:=Ord(Pump^.Active);
  result[Offset+1]:=Pump^.IntakeTexel;
  result[Offset+2]:=TpvUInt32(Pump^.IntakeBottom);
  result[Offset+3]:=Pump^.OutletTexel;
  result[Offset+4]:=TpvUInt32(Pump^.OutletBottom);
  Put64(Offset+5,Pump^.Rate);
  Put64(Offset+7,Pump^.InTransit);
  inc(Offset,Strides[4]);
 end;
 Offset:=result[21];
 for Index:=0 to aWater.CountFalls-1 do begin
  Fall:=@aWater.Falls[Index];
  result[Offset]:=Fall^.Edge;
  result[Offset+1]:=Fall^.FromStorey;
  result[Offset+2]:=Fall^.ToStorey;
  result[Offset+3]:=TpvUInt32(Fall^.Lip);
  result[Offset+4]:=TpvUInt32(Fall^.Drop);
  Put64(Offset+5,Fall^.Amount);
  inc(Offset,Strides[5]);
 end;
 if aWater.CountEdges>0 then begin
  Move(aWater.Adjacency[0],result[result[22]],aWater.CountEdges*2*SizeOf(TpvUInt32));
 end;
end;

class procedure TpvScene3DPlanetWaterState.Compare(const aWater:TWater;const aWords:TWords;const aTopology:Boolean);
begin
 CompareWords(Pack(aWater),aWords,aTopology,false);
end;

class procedure TpvScene3DPlanetWaterState.CompareWords(const aExpected,aWords:TWords;const aTopology,aSmooth:Boolean);
const Names:array[0..6] of AnsiString=('texel','storey','edge','bound amount','pump','fall','adjacency');
var Expected:TWords;
    Index,Kind,WordIndex,Count:TpvInt32;
    A,B,Mask:TpvUInt32;
begin
 if length(aWords)<HeaderWords then begin
  raise EpvScene3DPlanetWaterStoreys.Create('Missing water state header');
 end;
 Expected:=aExpected;
 if aWords[0]<>0 then begin
  raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water device fault %.8x (phase %d pass %d)',[aWords[0],aWords[48],aWords[50]]);
 end;
 for Kind:=0 to 6 do begin
  if (Kind=5) and aTopology then begin
   // A change of geometry does not describe the falls of an earlier simulation step.
   continue;
  end;
  if Kind=6 then begin
   Count:=Expected[6]*2;
  end else begin
   Count:=Expected[4+Kind];
   if (aWords[4+Kind]<>TpvUInt32(Count)) or (aWords[4+Kind]>aWords[10+Kind]) then begin
    raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water %s count, GPU %d CPU %d',[Names[Kind],aWords[4+Kind],Count]);
   end;
  end;
  A:=aWords[16+Kind];
  B:=Expected[16+Kind];
  if (TpvUInt64(A)+(TpvUInt64(Count)*Strides[Kind]))>TpvUInt64(length(aWords)) then begin
   raise EpvScene3DPlanetWaterStoreys.CreateFmt('Invalid water %s range',[Names[Kind]]);
  end;
  for Index:=0 to Count-1 do begin
   for WordIndex:=0 to TpvInt32(Strides[Kind])-1 do begin
    Mask:=$ffffffff;
    if (Kind=0) and (WordIndex=8) and not aSmooth then begin
     // The smooth bit belongs to extraction and is checked with the field samples.
     Mask:=1;
    end;
    if ((aWords[A+WordIndex] xor Expected[B+WordIndex]) and Mask)<>0 then begin
     raise EpvScene3DPlanetWaterStoreys.CreateFmt('Water %s %d word %d, GPU %.8x CPU %.8x',
                                                  [Names[Kind],Index,WordIndex,aWords[A+WordIndex],Expected[B+WordIndex]]);
    end;
   end;
   inc(A,Strides[Kind]);
   inc(B,Strides[Kind]);
  end;
 end;
end;

// A merged, ordered list including removed texels. The explicit layers are in height
// units so synthetic profiles need not lie on a particular volume grid.
class procedure TpvScene3DPlanetWaterState.ExplicitLayers(const aPrevious,aCurrent:TWater;out aTexels,aMarks,aExtraction:TWords);
var I,J,K,Count,Linear:TpvInt32;
    Texel:TWater.PTexel;
begin
 Count:=aCurrent.CountTexels;
 for I:=0 to aPrevious.CountTexels-1 do begin
  if aCurrent.TexelSlot(aPrevious.Texels[I].X,aPrevious.Texels[I].Y)<0 then begin
   inc(Count);
  end;
 end;
 SetLength(aTexels,Count);
 SetLength(aMarks,Count*2);
 SetLength(aExtraction,4+(2*Count)+(aCurrent.CountStoreys*2));
 aExtraction[0]:=aCurrent.CountStoreys;
 aExtraction[1]:=aCurrent.CountStoreys;
 I:=0;
 J:=0;
 for K:=0 to Count-1 do begin
  if (J>=aCurrent.CountTexels) or
     ((I<aPrevious.CountTexels) and (aPrevious.Texels[I].Index<aCurrent.Texels[J].Index)) then begin
   Linear:=aPrevious.Texels[I].Index;
   aMarks[K]:=3;
   inc(I);
  end else begin
   Texel:=@aCurrent.Texels[J];
   Linear:=Texel^.Index;
   aMarks[K]:=(Ord(Texel^.Marked) or 4);
   aMarks[K+Count]:=Texel^.Area;
   aExtraction[4+K]:=Texel^.CountStoreys;
   aExtraction[4+Count+K]:=Texel^.FirstStorey;
   if (I<aPrevious.CountTexels) and (aPrevious.Texels[I].Index=Linear) then begin
    inc(I);
   end;
   inc(J);
  end;
  aTexels[K]:=Linear;
 end;
 for I:=0 to aCurrent.CountStoreys-1 do begin
  aExtraction[4+(2*Count)+(2*I)]:=TpvUInt32(aCurrent.Storeys[I].Bottom);
  aExtraction[5+(2*Count)+(2*I)]:=TpvUInt32(aCurrent.Storeys[I].Ceiling);
 end;
end;

end.
