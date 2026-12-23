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
unit PasVulkan.Scene3D.Planet.WaterSave;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

interface

uses Classes,
     PasVulkan.Types,
     PasVulkan.Scene3D.Planet.WaterState;

type TpvScene3DPlanetWaterSave=record
      public
       const Version=3;
       type THeader=record
             WaterResolution,VolumeResolution,Levels,UnitsPerBound,ExtractionVersion,AreaConvention:TpvUInt32;
             TerrainRevision,TopologyRevision,Tick,Phase:TpvUInt64;
             WetCount,BoundCount,PumpCount:TpvUInt32;
            end;
       // The packed state supplies the water resolution, topology revision and counts.
       // A dry state without bound or transported water writes nothing.
       class function Save(const aStream:TStream;const aHeader:THeader;const aWords:TpvScene3DPlanetWaterWords):Boolean; static;
       // Read only within a bounded VLWT payload. Inspect validates it and restores
       // the starting position so the terrain can be converted before loading.
       class procedure Inspect(const aStream:TStream;out aHeader:THeader); static;
       // Geometry is the newly extracted graph including the surface water on
       // smooth texels. Its revision and directory belong to the new graph.
       class procedure Load(const aStream:TStream;out aHeader:THeader;const aGeometry:TpvScene3DPlanetWaterWords;
                            out aWords:TpvScene3DPlanetWaterWords); static;
     end;

implementation

uses SysUtils,
     Math,
     PasVulkan.Scene3D.Planet.WaterStoreys;

type TWater=TpvScene3DPlanetWaterStoreys;
     TState=TpvScene3DPlanetWaterState;
     TWords=TpvScene3DPlanetWaterWords;
     TSave=TpvScene3DPlanetWaterSave;
     TSaveHeader=TSave.THeader;
     TAmounts=array of TpvInt64;

// All fields are little-endian 32-bit words. Store boundaries in height units
// across grids, and amounts as two words just like the simulation. A wet record
// contains the five bound fields, the old area and the pressure flag. A bound
// record adds the old release target's limits and area (zero if absent). A pump
// has its persistent slot followed by its nine state words. No device addresses,
// edge memory, warm starts, fall lists or spare capacity enter this stream.
const Signature=$54574c56;
      HeaderWords=20;
      WetWords=7;
      BoundWords=5;
      SavedBoundWords=8;
      PumpWords=10;
      SmoothFlag=2;
      MaximumResolution=46340;

procedure Invalid(const aReason:TpvUTF8String);
begin
 raise EpvScene3DPlanetWaterStoreys.Create('Invalid VLWT '+String(aReason));
end;

function Read64(const aWords:TWords;const aIndex:TpvSizeInt):TpvUInt64; inline;
begin
 result:=TpvUInt64(aWords[aIndex]) or (TpvUInt64(aWords[aIndex+1]) shl 32);
end;

procedure Write64(const aWords:TWords;const aIndex:TpvSizeInt;const aValue:TpvUInt64); inline;
begin
 aWords[aIndex]:=TpvUInt32(aValue and $ffffffff);
 aWords[aIndex+1]:=TpvUInt32(aValue shr 32);
end;

procedure AddAmount(var aTotal:TpvInt64;const aAmount:TpvUInt64);
begin
 if aAmount>TpvUInt64(High(TpvInt64)-aTotal) then begin
  Invalid('amount or total');
 end;
 inc(aTotal,TpvInt64(aAmount));
end;

function Capacity(const aBottom,aCeiling:TpvInt32;const aArea:TpvUInt32):TpvInt64;
begin
 if aCeiling=TWater.HeightOpen then begin
  result:=TWater.AmountOfColumn(TWater.OpenColumnLimit,aArea);
 end else begin
  result:=TWater.AmountOfColumn((TpvInt64(aCeiling)-aBottom)+TWater.SlotLimit,aArea);
 end;
end;

// Validate all offsets before using the graph. The layout has six variable
// arrays and a final pair of adjacency slots per edge of capacity.
procedure CheckState(const aWords:TWords);
var Index,Layer,Texel,Storey,First:TpvSizeInt;
    EndOffset,Count:TpvUInt64;
    Previous:TpvInt32;
begin
 if (length(aWords)<TState.HeaderWords) or (aWords[0]<>0) or
    (aWords[1]<2) or (aWords[1]>MaximumResolution) then begin
  Invalid('state header');
 end;
 EndOffset:=TState.HeaderWords;
 for Index:=0 to 6 do begin
  if aWords[16+Index]<>EndOffset then begin
   Invalid('state offset');
  end;
  if Index=6 then begin
   Count:=TpvUInt64(aWords[12])*2;
  end else begin
   Count:=aWords[10+Index];
   if aWords[4+Index]>Count then begin
    Invalid('state count');
   end;
  end;
  inc(EndOffset,Count*TState.Strides[Index]);
 end;
 if EndOffset<>TpvUInt64(length(aWords)) then begin
  Invalid('state length');
 end;
 First:=0;
 Texel:=aWords[16];
 Storey:=aWords[17];
 for Index:=0 to TpvSizeInt(aWords[4])-1 do begin
  if (aWords[Texel]>=(aWords[1]*aWords[1])) or
     ((Index>0) and (aWords[Texel]<=aWords[Texel-TState.Strides[0]])) or
     (aWords[Texel+1]<>First) or (aWords[Texel+2]=0) or
     (TpvUInt64(First)+aWords[Texel+2]>aWords[5]) or
     (aWords[Texel+3]=0) or (aWords[Texel+3]>TWater.SolveAreaLimit) or
     (aWords[Texel+8]>3) or (((aWords[Texel+8] and SmoothFlag)<>0) and (aWords[Texel+2]<>1)) then begin
   Invalid('state texel');
  end;
  Previous:=Low(TpvInt32);
  for Layer:=0 to TpvSizeInt(aWords[Texel+2])-1 do begin
   if (aWords[Storey]<>Index) or (TpvInt32(aWords[Storey+1])<Previous) or
      (TpvInt32(aWords[Storey+2])<=TpvInt32(aWords[Storey+1])) or
      (((aWords[Texel+8] and SmoothFlag)<>0) and (aWords[Storey+2]<>TWater.HeightOpen)) or
      (aWords[Storey+5]>3) or (Read64(aWords,Storey+3)>TpvUInt64(High(TpvInt64))) then begin
    Invalid('state storey');
   end;
   Previous:=TpvInt32(aWords[Storey+2]);
   inc(Storey,TState.Strides[1]);
  end;
  inc(First,aWords[Texel+2]);
  inc(Texel,TState.Strides[0]);
 end;
 if First<>aWords[5] then begin
  Invalid('unowned storey');
 end;
end;

function ChunkWords(const aHeader:TSaveHeader):TpvSizeInt;
var Count:TpvUInt64;
begin
 Count:=HeaderWords+(TpvUInt64(aHeader.WetCount)*WetWords)+(TpvUInt64(aHeader.BoundCount)*SavedBoundWords)+
        (TpvUInt64(aHeader.PumpCount)*PumpWords)+1;
 if (Count>TpvUInt64(High(TpvSizeInt) div SizeOf(TpvUInt32))) or (Count>High(TpvUInt32)) then begin
  Invalid('size');
 end;
 result:=TpvSizeInt(Count);
end;

procedure ReadHeader(const aData:TWords;out aHeader:TSaveHeader);
begin
 if (aData[0]<>Signature) or (aData[1]<>TSave.Version) or (aData[2]=0) or
    (aData[3]<2) or (aData[3]>MaximumResolution) or
    (aData[4]<2) or (aData[4]>MaximumResolution) or
    (aData[5]<2) or (aData[5]>(TWater.BoundOpen div TWater.BoundSubSteps)+1) or
    (aData[6]<>TWater.UnitsPerMeter) or (aData[7]=0) or
    ((TpvUInt64(aData[5]-1)*TWater.BoundSubSteps*aData[7])>=TWater.HeightOpen) or (aData[8]>1) then begin
  Invalid('header');
 end;
 aHeader.ExtractionVersion:=aData[2];
 aHeader.WaterResolution:=aData[3];
 aHeader.VolumeResolution:=aData[4];
 aHeader.Levels:=aData[5];
 aHeader.UnitsPerBound:=aData[7];
 aHeader.AreaConvention:=aData[8];
 aHeader.TerrainRevision:=Read64(aData,9);
 aHeader.TopologyRevision:=Read64(aData,11);
 aHeader.Tick:=Read64(aData,13);
 aHeader.Phase:=Read64(aData,15);
 aHeader.WetCount:=aData[17];
 aHeader.BoundCount:=aData[18];
 aHeader.PumpCount:=aData[19];
end;

// CRC-32 of the wire bytes, including the complete header.
function Checksum(const aData:TWords):TpvUInt32;
var Table:array[0..255] of TpvUInt32;
    Value:TpvUInt32;
    Index,Bit:TpvSizeInt;
begin
 for Index:=0 to 255 do begin
  Value:=Index;
  for Bit:=0 to 7 do begin
   if (Value and 1)<>0 then begin
    Value:=(Value shr 1) xor $edb88320;
   end else begin
    Value:=Value shr 1;
   end;
  end;
  Table[Index]:=Value;
 end;
 result:=$ffffffff;
 for Index:=0 to length(aData)-2 do begin
  Value:=result xor aData[Index];
  for Bit:=0 to 3 do begin
   Value:=(Value shr 8) xor Table[Value and $ff];
  end;
  result:=Value;
 end;
 result:=not result;
end;

procedure Validate(const aData:TWords;const aHeader:TSaveHeader);
var Index,Offset,Previous:TpvSizeInt;
    Cells:TpvUInt32;
    Total:TpvInt64;
    Amount:TpvUInt64;
begin
 Cells:=aHeader.WaterResolution*aHeader.WaterResolution;
 Total:=0;
 Offset:=HeaderWords;
 for Index:=0 to (TpvSizeInt(aHeader.WetCount)+aHeader.BoundCount)-1 do begin
  Amount:=Read64(aData,Offset+3);
  if (aData[Offset]>=Cells) or (TpvInt32(aData[Offset+1])>=TpvInt32(aData[Offset+2])) or (Amount=0) then begin
   Invalid('interval');
  end;
  AddAmount(Total,Amount);
  if Index<aHeader.WetCount then begin
   Previous:=Offset-WetWords;
   if ((Index>0) and ((aData[Offset]<aData[Previous]) or
       ((aData[Offset]=aData[Previous]) and ((TpvInt32(aData[Offset+1])<TpvInt32(aData[Previous+2])) or
                                             (aData[Offset+5]<>aData[Previous+5]))))) or
      (aData[Offset+5]=0) or (aData[Offset+5]>TWater.SolveAreaLimit) or
      (aData[Offset+6]>1) or ((aData[Offset+6]<>0) and (aData[Offset+2]=TWater.HeightOpen)) or
      (Amount>TpvUInt64(Capacity(TpvInt32(aData[Offset+1]),TpvInt32(aData[Offset+2]),aData[Offset+5]))) then begin
    Invalid('wet storey');
   end;
   inc(Offset,WetWords);
  end else begin
   if aData[Offset+7]=0 then begin
    if (aData[Offset+5]<>0) or (aData[Offset+6]<>0) then begin
     Invalid('missing bound target');
    end;
   end else if (aData[Offset+7]>TWater.SolveAreaLimit) or
               (Max(TpvInt32(aData[Offset+1]),TpvInt32(aData[Offset+5]))>=
                Min(TpvInt32(aData[Offset+2]),TpvInt32(aData[Offset+6]))) then begin
    Invalid('bound target');
   end;
   inc(Offset,SavedBoundWords);
  end;
 end;
 for Index:=0 to TpvSizeInt(aHeader.PumpCount)-1 do begin
  if (aData[Offset]<>Index) or (aData[Offset+1]>1) or
     (aData[Offset+2]>=Cells) or (aData[Offset+4]>=Cells) or
     (Read64(aData,Offset+6)>TpvUInt64(High(TpvInt64))) then begin
   Invalid('pump');
  end;
  AddAmount(Total,Read64(aData,Offset+8));
  inc(Offset,PumpWords);
 end;
 if Total=0 then begin
  Invalid('empty chunk');
 end;
end;

procedure Transfer(const aStream:TStream;const aData:TWords;const aStart,aCount:TpvSizeInt;const aWrite:Boolean);
var Offset,Remaining,Count:TpvSizeInt;
{$ifdef BIG_ENDIAN}
    Index:TpvSizeInt;
    Value:TpvUInt32;
{$endif}
begin
 Offset:=aStart;
 Remaining:=aCount;
 while Remaining>0 do begin
  Count:=Min(Remaining,65536);
  if not aWrite then begin
   aStream.ReadBuffer(aData[Offset],Count*SizeOf(TpvUInt32));
  end;
{$ifdef BIG_ENDIAN}
  for Index:=Offset to (Offset+Count)-1 do begin
   Value:=aData[Index];
   aData[Index]:=(Value shr 24) or ((Value shr 8) and $ff00) or ((Value shl 8) and $ff0000) or (Value shl 24);
  end;
{$endif}
  if aWrite then begin
   aStream.WriteBuffer(aData[Offset],Count*SizeOf(TpvUInt32));
  end;
  inc(Offset,Count);
  dec(Remaining,Count);
 end;
end;

function ReadChunk(const aStream:TStream;out aHeader:TSaveHeader):TWords;
var Remaining:TpvInt64;
    Count:TpvSizeInt;
begin
 result:=nil;
 Remaining:=aStream.Size-aStream.Position;
 if Remaining<((HeaderWords+1)*SizeOf(TpvUInt32)) then begin
  Invalid('truncated header');
 end;
 SetLength(result,HeaderWords);
 Transfer(aStream,result,0,HeaderWords,false);
 ReadHeader(result,aHeader);
 Count:=ChunkWords(aHeader);
 if Remaining<>(TpvInt64(Count)*SizeOf(TpvUInt32)) then begin
  Invalid('chunk length');
 end;
 SetLength(result,Count);
 Transfer(aStream,result,HeaderWords,Count-HeaderWords,false);
 if result[Count-1]<>Checksum(result) then begin
  Invalid('checksum');
 end;
 Validate(result,aHeader);
end;

class procedure TpvScene3DPlanetWaterSave.Inspect(const aStream:TStream;out aHeader:THeader);
var Start:TpvInt64;
    Header:THeader;
begin
 Start:=aStream.Position;
 try
  ReadChunk(aStream,Header);
  aHeader:=Header;
 finally
  aStream.Position:=Start;
 end;
end;

function FindTexel(const aWords:TWords;const aKey:TpvUInt32):TpvSizeInt;
var LowIndex,HighIndex,Middle:TpvSizeInt;
begin
 LowIndex:=0;
 HighIndex:=TpvSizeInt(aWords[4])-1;
 while LowIndex<=HighIndex do begin
  Middle:=LowIndex+((HighIndex-LowIndex) shr 1);
  result:=aWords[16]+(Middle*TState.Strides[0]);
  if aWords[result]<aKey then begin
   LowIndex:=Middle+1;
  end else if aWords[result]>aKey then begin
   HighIndex:=Middle-1;
  end else begin
   exit;
  end;
 end;
 result:=-1;
end;

function Best(const aWords:TWords;const aTexel:TpvSizeInt;const aBottom,aCeiling:TpvInt32):TpvSizeInt;
var Layer,Room:TpvSizeInt;
    Greatest,Overlap:TpvInt64;
begin
 result:=-1;
 if aTexel>=0 then begin
  Greatest:=0;
  Room:=aWords[17]+(aWords[aTexel+1]*TState.Strides[1]);
  for Layer:=0 to TpvSizeInt(aWords[aTexel+2])-1 do begin
   Overlap:=TpvInt64(Min(TpvInt32(aWords[Room+2]),aCeiling))-Max(TpvInt32(aWords[Room+1]),aBottom);
   if Overlap>Greatest then begin
    Greatest:=Overlap;
    result:=Room;
   end;
   inc(Room,TState.Strides[1]);
  end;
 end;
end;

class function TpvScene3DPlanetWaterSave.Save(const aStream:TStream;const aHeader:THeader;const aWords:TpvScene3DPlanetWaterWords):Boolean;
var Data:TWords;
    Header:THeader;
    Index,Offset,Storey,Texel,Pump,Bound:TpvSizeInt;
    Transit:Boolean;

 function Wet:Boolean;
 begin
  Texel:=aWords[16]+(aWords[Storey]*TState.Strides[0]);
  result:=((aWords[Texel+8] and SmoothFlag)=0) and (Read64(aWords,Storey+3)<>0);
 end;

begin
 result:=false;
 if length(aWords)=0 then begin
  exit;
 end;
 CheckState(aWords);
 Header:=aHeader;
 if ((Header.WaterResolution<>0) and (Header.WaterResolution<>aWords[1])) or
    ((Header.TopologyRevision<>0) and (Header.TopologyRevision<>Read64(aWords,2))) then begin
  Invalid('snapshot revision or grid');
 end;
 Header.WaterResolution:=aWords[1];
 Header.TopologyRevision:=Read64(aWords,2);
 Header.WetCount:=0;
 Header.BoundCount:=aWords[7];
 Header.PumpCount:=aWords[8];
 Storey:=aWords[17];
 for Index:=0 to TpvSizeInt(aWords[5])-1 do begin
  if Wet then begin
   inc(Header.WetCount);
  end;
  inc(Storey,TState.Strides[1]);
 end;
 Transit:=false;
 Pump:=aWords[20];
 for Index:=0 to TpvSizeInt(Header.PumpCount)-1 do begin
  Transit:=Transit or (Read64(aWords,Pump+7)<>0);
  inc(Pump,TState.Strides[4]);
 end;
 if (Header.WetCount=0) and (Header.BoundCount=0) and not Transit then begin
  exit;
 end;
 Data:=nil;
 SetLength(Data,ChunkWords(Header));
 Data[0]:=Signature;
 Data[1]:=Version;
 Data[2]:=Header.ExtractionVersion;
 Data[3]:=Header.WaterResolution;
 Data[4]:=Header.VolumeResolution;
 Data[5]:=Header.Levels;
 Data[6]:=TWater.UnitsPerMeter;
 Data[7]:=Header.UnitsPerBound;
 Data[8]:=Header.AreaConvention;
 Write64(Data,9,Header.TerrainRevision);
 Write64(Data,11,Header.TopologyRevision);
 Write64(Data,13,Header.Tick);
 Write64(Data,15,Header.Phase);
 Data[17]:=Header.WetCount;
 Data[18]:=Header.BoundCount;
 Data[19]:=Header.PumpCount;
 Offset:=HeaderWords;
 Storey:=aWords[17];
 for Index:=0 to TpvSizeInt(aWords[5])-1 do begin
  if Wet then begin
   Data[Offset]:=aWords[Texel];
   Move(aWords[Storey+1],Data[Offset+1],4*SizeOf(TpvUInt32));
   Data[Offset+5]:=aWords[Texel+3];
   Data[Offset+6]:=aWords[Storey+5] and 1;
   inc(Offset,WetWords);
  end;
  inc(Storey,TState.Strides[1]);
 end;
 Bound:=aWords[19];
 for Index:=0 to TpvSizeInt(Header.BoundCount)-1 do begin
  Move(aWords[Bound],Data[Offset],BoundWords*SizeOf(TpvUInt32));
  Texel:=FindTexel(aWords,aWords[Bound]);
  Storey:=Best(aWords,Texel,TpvInt32(aWords[Bound+1]),TpvInt32(aWords[Bound+2]));
  if Storey>=0 then begin
   Data[Offset+5]:=aWords[Storey+1];
   Data[Offset+6]:=aWords[Storey+2];
   Data[Offset+7]:=aWords[Texel+3];
  end;
  inc(Bound,BoundWords);
  inc(Offset,SavedBoundWords);
 end;
 Pump:=aWords[20];
 for Index:=0 to TpvSizeInt(Header.PumpCount)-1 do begin
  Data[Offset]:=Index;
  Move(aWords[Pump],Data[Offset+1],TState.Strides[4]*SizeOf(TpvUInt32));
  inc(Pump,TState.Strides[4]);
  inc(Offset,PumpWords);
 end;
 ReadHeader(Data,Header);
 Validate(Data,Header);
 Data[Offset]:=Checksum(Data);
 Transfer(aStream,Data,0,length(Data),true);
 result:=true;
end;

// Exact nonnegative floor(amount * part / whole). A large amount times
// a metric overlap need not fit into a single 64-bit intermediate.
function Portion(const aAmount,aPart,aWhole:TpvInt64):TpvInt64;
var Index:TpvInt32;
    Remainder:TpvInt64;
begin
 if aPart=0 then begin
  result:=0;
 end else if aPart=aWhole then begin
  result:=aAmount;
 end else if aAmount<=(High(TpvInt64) div aPart) then begin
  result:=(aAmount*aPart) div aWhole;
 end else begin
  result:=0;
  Remainder:=0;
  for Index:=62 downto 0 do begin
   Remainder:=Remainder*2;
   if ((aAmount shr Index) and 1)<>0 then begin
    inc(Remainder,aPart);
   end;
   result:=(result*2)+(Remainder div aWhole);
   Remainder:=Remainder mod aWhole;
  end;
 end;
end;

// Grow only the arrays that may hold more records after the conversion.
// The geometry, sparse directory, revision and all adjacency indices survive.
procedure InstallExtras(var aWords:TWords;const aBound,aData:TWords;const aCount,aPumps:TpvSizeInt);
var Index,Offset,Source:TpvSizeInt;
    Total:TpvUInt64;
    NewWords:TWords;
begin
 if (aCount>aWords[13]) or (aPumps>aWords[14]) then begin
  Total:=TpvUInt64(length(aWords))+
         (TpvUInt64(Max(TpvInt64(0),TpvInt64(aCount)-aWords[13]))*TState.Strides[3])+
         (TpvUInt64(Max(TpvInt64(0),TpvInt64(aPumps)-aWords[14]))*TState.Strides[4]);
  if (Total>High(TpvUInt32)) or (Total>TpvUInt64(High(TpvSizeInt) div SizeOf(TpvUInt32))) then begin
   Invalid('restored capacity');
  end;
  NewWords:=nil;
  SetLength(NewWords,TpvSizeInt(Total));
  Move(aWords[0],NewWords[0],TpvSizeInt(aWords[19])*SizeOf(TpvUInt32));
  NewWords[13]:=Max(aWords[13],TpvUInt32(aCount));
  NewWords[14]:=Max(aWords[14],TpvUInt32(aPumps));
  for Index:=3 to 5 do begin
   NewWords[17+Index]:=NewWords[16+Index]+(NewWords[10+Index]*TState.Strides[Index]);
  end;
  if aWords[6]>0 then begin
   Move(aWords[aWords[22]],NewWords[NewWords[22]],TpvSizeInt(aWords[6])*2*SizeOf(TpvUInt32));
  end;
  aWords:=NewWords;
 end;
 aWords[7]:=aCount;
 aWords[8]:=aPumps;
 if aCount>0 then begin
  Move(aBound[0],aWords[aWords[19]],aCount*BoundWords*SizeOf(TpvUInt32));
 end;
 Offset:=aWords[20];
 Source:=length(aData)-1-(aPumps*PumpWords);
 for Index:=0 to aPumps-1 do begin
  Move(aData[Source+1],aWords[Offset],TState.Strides[4]*SizeOf(TpvUInt32));
  inc(Offset,TState.Strides[4]);
  inc(Source,PumpWords);
 end;
end;

// Transfer the stored water onto the confirmed geometry. All amounts are
// accumulated before enforcing capacities so that the result is independent
// of the order in which the contributing storeys were visited.
procedure Restore(const aHeader:TSaveHeader;const aData:TWords;var aWords:TWords);
type TIndices=array of TpvInt32;
var OldWater:TWater;
    OldResolution,NewResolution:TpvInt32;
    Queue,Visited:TIndices;
    Search:TpvInt32;
    Bound:TWords;
    Covered:TAmounts;
    Before,After,Amount,Limit:TpvInt64;
    Index,Texel,Storey,Offset,CountBound:TpvSizeInt;

 function MappedKey(const aKey:TpvUInt32):TpvUInt32;
 var X,Y:TpvInt64;
 begin
  X:=aKey mod OldResolution;
  Y:=aKey div OldResolution;
  X:=(((X*2)+1)*NewResolution) div (2*OldResolution);
  Y:=(((Y*2)+1)*NewResolution) div (2*OldResolution);
  result:=TpvUInt32((Y*NewResolution)+X);
 end;

 // Reconstruct the old openings only if an entire room vanished. The saved
 // wet columns replace the corresponding dry geometry, as for a ground edit.
 procedure PrepareSearch;
 var Layers:TWater.TLayers;
     I,J,Source,Last,Column,Room:TpvSizeInt;
     Key:TpvInt32;
 begin
  OldWater:=TWater.Create(OldResolution);
  Layers:=nil;
  if OldResolution=NewResolution then begin
   Column:=aWords[16];
   for I:=0 to TpvSizeInt(aWords[4])-1 do begin
    Key:=aWords[Column];
    SetLength(Layers,aWords[Column+2]);
    Room:=aWords[17]+(aWords[Column+1]*TState.Strides[1]);
    for J:=0 to length(Layers)-1 do begin
     Layers[J].Bottom:=TpvInt32(aWords[Room+1]);
     Layers[J].Ceiling:=TpvInt32(aWords[Room+2]);
     inc(Room,TState.Strides[1]);
    end;
    OldWater.MarkTexel(Key mod OldResolution,Key div OldResolution,Layers,length(Layers));
    inc(Column,TState.Strides[0]);
   end;
  end;
  Source:=HeaderWords;
  Last:=Source+(TpvSizeInt(aHeader.WetCount)*WetWords);
  while Source<Last do begin
   Key:=aData[Source];
   I:=Source;
   repeat
    inc(Source,WetWords);
   until (Source=Last) or (aData[Source]<>Key);
   SetLength(Layers,(Source-I) div WetWords);
   for J:=0 to length(Layers)-1 do begin
    Layers[J].Bottom:=TpvInt32(aData[I+1]);
    Layers[J].Ceiling:=TpvInt32(aData[I+2]);
    inc(I,WetWords);
   end;
   OldWater.MarkTexel(Key mod OldResolution,Key div OldResolution,Layers,length(Layers));
  end;
  OldWater.ApplyTopology;
  SetLength(Queue,OldWater.CountStoreys);
  SetLength(Visited,OldWater.CountStoreys);
 end;

 // The first reachable layer wins. For equal graph distances the packed
 // indices are already ordered by destination texel and ordinal.
 function Nearest(const aKey,aBottom:TpvInt32):TpvSizeInt;
 var Start,Head,Tail,Front,Current,Other,J:TpvInt32;
     Room:TWater.PStorey;
     Edge:TWater.PEdge;
     Target:TpvSizeInt;
 begin
  if not assigned(OldWater) then begin
   PrepareSearch;
  end;
  Start:=OldWater.StoreyAtHeight(aKey mod OldResolution,aKey div OldResolution,aBottom);
  if Start<0 then begin
   Invalid('source layer');
  end;
  if Search=High(TpvInt32) then begin
   FillChar(Visited[0],length(Visited)*SizeOf(TpvInt32),#0);
   Search:=0;
  end;
  inc(Search);
  Head:=0;
  Tail:=1;
  Queue[0]:=Start;
  Visited[Start]:=Search;
  result:=-1;
  while (Head<Tail) and (result<0) do begin
   Front:=Tail;
   while Head<Front do begin
    Current:=Queue[Head];
    inc(Head);
    Room:=@OldWater.Storeys[Current];
    for J:=Room^.FirstEdge to (Room^.FirstEdge+Room^.CountEdges)-1 do begin
     Edge:=@OldWater.Edges[OldWater.Adjacency[J]];
     Other:=Edge^.StoreyA;
     if Other=Current then begin
      Other:=Edge^.StoreyB;
     end;
     if Visited[Other]<>Search then begin
      Visited[Other]:=Search;
      Queue[Tail]:=Other;
      inc(Tail);
      Target:=Best(aWords,FindTexel(aWords,MappedKey(OldWater.Texels[OldWater.Storeys[Other].Texel].Index)),
                   OldWater.Storeys[Other].Bottom,OldWater.Storeys[Other].Ceiling);
      if (Target>=0) and ((result<0) or (Target<result)) then begin
       result:=Target;
      end;
     end;
    end;
   end;
  end;
 end;

 procedure Bind(const aKey,aBottom,aCeiling:TpvUInt32;const aAmount:TpvInt64);
 var I:TpvSizeInt;
 begin
  if CountBound>=(High(TpvSizeInt) div (BoundWords*SizeOf(TpvUInt32))) then begin
   Invalid('bound count');
  end;
  I:=CountBound*BoundWords;
  if length(Bound)<=I then begin
   SetLength(Bound,Min(High(TpvSizeInt) div SizeOf(TpvUInt32),(I*2)+(16*BoundWords)));
  end;
  Bound[I]:=aKey;
  Bound[I+1]:=aBottom;
  Bound[I+2]:=aCeiling;
  Write64(Bound,I+3,aAmount);
  inc(CountBound);
  AddAmount(After,aAmount);
 end;

 procedure Give(const aRoom:TpvSizeInt;const aAmount:TpvInt64;const aExactFlag:TpvUInt32);
 var Current:TpvInt64;
 begin
  if aAmount>0 then begin
   Current:=TpvInt64(Read64(aWords,aRoom+3));
   if Current=0 then begin
    aWords[aRoom+5]:=aExactFlag;
   end else begin
    aWords[aRoom+5]:=2;
   end;
   AddAmount(Current,aAmount);
   Write64(aWords,aRoom+3,Current);
  end;
 end;

 procedure Book(const aSource,aColumn:TpvSizeInt;const aKey:TpvUInt32;const aShare:TpvInt64;const aBound:Boolean);
 var Bottom,Ceiling:TpvInt32;
     Target,Room,Layer:TpvSizeInt;
     Area,Water,Wet,WetAmount,Overlap,Given,Left:TpvInt64;
 begin
  if aShare=0 then begin
   exit;
  end;
  Bottom:=TpvInt32(aData[aSource+1]);
  Ceiling:=TpvInt32(aData[aSource+2]);
  Target:=Best(aWords,aColumn,Bottom,Ceiling);
  if Target<0 then begin
   if not aBound then begin
    Target:=Nearest(aData[aSource],Bottom);
   end;
   if Target<0 then begin
    Bind(aKey,aData[aSource+1],aData[aSource+2],aShare);
   end else begin
    Give(Target,aShare,2);
   end;
   exit;
  end;
  if aBound then begin
   // A previous step may already have drained some water from the room
   // that originally overflowed. Its bound water waits until the next
   // step unless the geometry changed in the meantime.
   if (OldResolution=NewResolution) and (aWords[Target+1]=aData[aSource+5]) and
      (aWords[Target+2]=aData[aSource+6]) and (aWords[aColumn+3]=aData[aSource+7]) then begin
    Bind(aKey,aData[aSource+1],aData[aSource+2],aShare);
   end else begin
    Give(Target,aShare,2);
   end;
   exit;
  end;
  Area:=aData[aSource+5];
  if (OldResolution=NewResolution) and (aWords[Target+1]=aData[aSource+1]) and
     (aWords[Target+2]=aData[aSource+2]) and (aWords[aColumn+3]=Area) then begin
   Give(Target,aShare,aData[aSource+6]);
   exit;
  end;

  // The slot and the displaced water follow the largest old air overlap.
  // Only the water below the ceiling participates in vertical splitting.
  Water:=TpvInt64(Read64(aData,aSource+3));
  Wet:=TWater.ColumnOfAmount(Water,Area);
  WetAmount:=aShare;
  if Ceiling<>TWater.HeightOpen then begin
   Wet:=Min(Wet,TpvInt64(Ceiling)-Bottom);
   WetAmount:=Portion(aShare,Min(Water,TWater.AmountOfColumn(TpvInt64(Ceiling)-Bottom,Area)),Water);
  end;
  Left:=aShare;
  if Wet>0 then begin
   Room:=aWords[17]+(aWords[aColumn+1]*TState.Strides[1]);
   for Layer:=0 to TpvSizeInt(aWords[aColumn+2])-1 do begin
    Overlap:=Min(TpvInt64(TpvInt32(aWords[Room+2])),TpvInt64(Bottom)+Wet)-
             TpvInt64(Max(TpvInt32(aWords[Room+1]),Bottom));
    if Overlap>0 then begin
     Given:=Portion(WetAmount,Overlap,Wet);
     Give(Room,Given,2);
     dec(Left,Given);
    end;
    inc(Room,TState.Strides[1]);
   end;
  end;
  Give(Target,Left,2);
 end;

 // Integer intersections in a common horizontal grid. The cumulative quotient
 // assigns every last unit even for nonintegral ratios and unequal texel areas.
 procedure Distribute(const aSource:TpvSizeInt;const aBound:Boolean);
 var X,Y,FirstX,FirstY,LastX,LastY,Pass:TpvInt32;
     Key:TpvUInt32;
     Column,Slot:TpvSizeInt;
     Left,Bottom,Right,Top,Width,Height,Area,Weight,Sum,Total,Water,Given,Next:TpvInt64;
     FirstLayer:Boolean;
 begin
  Key:=aData[aSource];
  Water:=TpvInt64(Read64(aData,aSource+3));
  AddAmount(Before,Water);
  FirstLayer:=not aBound and ((aSource=HeaderWords) or (aData[aSource-WetWords]<>Key));
  if OldResolution=NewResolution then begin
   Column:=FindTexel(aWords,Key);
   if FirstLayer and (Column>=0) and ((aWords[Column+8] and SmoothFlag)<>0) then begin
    Covered[aWords[Column+1]]:=TpvInt64(OldResolution)*OldResolution;
   end;
   Book(aSource,Column,Key,Water,aBound);
   exit;
  end;
  Left:=TpvInt64(Key mod OldResolution)*NewResolution;
  Bottom:=TpvInt64(Key div OldResolution)*NewResolution;
  Right:=Left+NewResolution;
  Top:=Bottom+NewResolution;
  FirstX:=TpvInt32(Left div OldResolution);
  LastX:=TpvInt32((Right-1) div OldResolution);
  FirstY:=TpvInt32(Bottom div OldResolution);
  LastY:=TpvInt32((Top-1) div OldResolution);
  Total:=0;
  for Pass:=0 to 1 do begin
   Sum:=0;
   Given:=0;
   for Y:=FirstY to LastY do begin
    Height:=Min(Top,TpvInt64(Y+1)*OldResolution)-Max(Bottom,TpvInt64(Y)*OldResolution);
    for X:=FirstX to LastX do begin
     Width:=Min(Right,TpvInt64(X+1)*OldResolution)-Max(Left,TpvInt64(X)*OldResolution);
     Key:=(Y*NewResolution)+X;
     Column:=FindTexel(aWords,Key);
     Area:=TWater.AreaOne;
     if Column>=0 then begin
      Area:=aWords[Column+3];
      if (Pass=1) and FirstLayer and ((aWords[Column+8] and SmoothFlag)<>0) then begin
       Slot:=aWords[Column+1];
       inc(Covered[Slot],Width*Height);
      end;
     end;
     Weight:=Width*Height*Area;
     inc(Sum,Weight);
     if Pass=1 then begin
      Next:=Portion(Water,Sum,Total);
      Book(aSource,Column,Key,Next-Given,aBound);
      Given:=Next;
     end;
    end;
   end;
   Total:=Sum;
  end;
 end;

begin
 OldWater:=nil;
 OldResolution:=aHeader.WaterResolution;
 NewResolution:=aWords[1];
 CountBound:=0;
 Bound:=nil;
 Covered:=nil;
 Queue:=nil;
 Visited:=nil;
 Search:=0;
 Before:=0;
 After:=0;
 SetLength(Covered,aWords[5]);
 try
  // Keep the WMDT contribution separate until we know which portions of
  // each smooth destination were already represented by saved intervals.
  Storey:=aWords[17];
  for Index:=0 to TpvSizeInt(aWords[5])-1 do begin
   Texel:=aWords[16]+(aWords[Storey]*TState.Strides[0]);
   if (aWords[Texel+8] and SmoothFlag)<>0 then begin
    Write64(aWords,Storey+6,Read64(aWords,Storey+3));
   end else begin
    Write64(aWords,Storey+6,0);
   end;
   Write64(aWords,Storey+3,0);
   aWords[Storey+5]:=0;
   inc(Storey,TState.Strides[1]);
  end;
  Offset:=HeaderWords;
  for Index:=0 to TpvSizeInt(aHeader.WetCount)-1 do begin
   Distribute(Offset,false);
   inc(Offset,WetWords);
  end;
  for Index:=0 to TpvSizeInt(aHeader.BoundCount)-1 do begin
   Distribute(Offset,true);
   inc(Offset,SavedBoundWords);
  end;

  Storey:=aWords[17];
  for Index:=0 to TpvSizeInt(aWords[5])-1 do begin
   Texel:=aWords[16]+(aWords[Storey]*TState.Strides[0]);
   Amount:=TpvInt64(Read64(aWords,Storey+3));
   if (aWords[Texel+8] and SmoothFlag)<>0 then begin
    Limit:=TpvInt64(OldResolution)*OldResolution;
    if Covered[Index]>Limit then begin
     Invalid('double coverage');
    end;
    Limit:=Portion(TpvInt64(Read64(aWords,Storey+6)),Limit-Covered[Index],Limit);
    AddAmount(Amount,Limit);
    AddAmount(Before,Limit);
   end;
   Write64(aWords,Storey+6,0);
   Limit:=Capacity(TpvInt32(aWords[Storey+1]),TpvInt32(aWords[Storey+2]),aWords[Texel+3]);
   if Amount>Limit then begin
    Bind(aWords[Texel],aWords[Storey+1],aWords[Storey+2],Amount-Limit);
    Amount:=Limit;
    aWords[Storey+5]:=2;
   end;
   // An exact match retains siphon pressure. Rebooked water starts
   // pressurized only in a closed room whose column reaches the roof.
   if aWords[Storey+5]=2 then begin
    aWords[Storey+5]:=Ord((aWords[Storey+2]<>TWater.HeightOpen) and
                           (TWater.ColumnOfAmount(Amount,aWords[Texel+3])>=
                            (TpvInt64(TpvInt32(aWords[Storey+2]))-TpvInt32(aWords[Storey+1]))));
   end;
   Write64(aWords,Storey+3,Amount);
   AddAmount(After,Amount);
   inc(Storey,TState.Strides[1]);
  end;
  if Before<>After then begin
   Invalid('water balance');
  end;
  Offset:=aWords[18];
  for Index:=0 to TpvSizeInt(aWords[6])-1 do begin
   FillChar(aWords[Offset+6],12*SizeOf(TpvUInt32),#0);
   inc(Offset,TState.Strides[2]);
  end;
  aWords[9]:=0;
  FillChar(aWords[48],16*SizeOf(TpvUInt32),#0);
  InstallExtras(aWords,Bound,aData,CountBound,aHeader.PumpCount);
  Offset:=aWords[20];
  for Index:=0 to TpvSizeInt(aWords[8])-1 do begin
   aWords[Offset+1]:=MappedKey(aWords[Offset+1]);
   aWords[Offset+3]:=MappedKey(aWords[Offset+3]);
   AddAmount(After,Read64(aWords,Offset+7));
   inc(Offset,TState.Strides[4]);
  end;
 finally
  FreeAndNil(OldWater);
 end;
end;

class procedure TpvScene3DPlanetWaterSave.Load(const aStream:TStream;out aHeader:THeader;const aGeometry:TpvScene3DPlanetWaterWords;
                                               out aWords:TpvScene3DPlanetWaterWords);
var Data,Restored:TWords;
    Header:THeader;
begin
 Data:=ReadChunk(aStream,Header);
 CheckState(aGeometry);
 Restored:=Copy(aGeometry,0,length(aGeometry));
 Restore(Header,Data,Restored);
 aHeader:=Header;
 aWords:=Restored;
end;

end.
