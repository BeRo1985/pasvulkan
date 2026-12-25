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
unit PasVulkan.Scene3D.Planet.WaterSync;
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
     PasVulkan.Math,
     PasVulkan.Scene3D.Planet.WaterState;

type TpvScene3DPlanetWaterSync=class
      public
       const RowWords=7;
             BoundWords=5;
             PumpWords=9;
             MaxPumps=16;
             // Group keys are multiples of eight. This address space is
             // reserved for the shared ledger and the groups that own it.
             ControlKey=7;
             ControlPartWords=16200;
             // A complete slice fits in a 64 KiB transport block.
             RowsPerPart=2700;
             KeyMask=TpvUInt32($03ffffff);
             PartShift=26;
             QuietSeconds=1.0;
             RepeatSeconds=5.0;
             // Renew stalled handoffs after two full retries. A live
             // multipart transfer has its own progress deadline.
             RenewalSeconds=3.0*RepeatSeconds;
       type TReceive=(Rejected,More,Ready);
            TWords=TpvScene3DPlanetWaterWords;
      private
       type TPartOffer=record
             Serial,Tick:TpvUInt64;
             Next,Furthest:TpvSizeInt;
             Progress:TpvDouble;
            end;
            TGroup=record
             Key,First,Count:TpvUInt32;
             Hash:TpvUInt64;
             Changed,Announced,Requested:TpvDouble;
             BrushUntil:TpvUInt64;
             Sent,Waiting,Accepted:Boolean;
             Owned,Retired:Boolean;
             OfferSerial,OfferTick:TpvUInt64;
             Offers:array of TPartOffer;
             WantedHash,AcceptedTopology,AcceptedTick:TpvUInt64;
             Incoming:TWords;
             IncomingTopology,IncomingTick:TpvUInt64;
             Received:TpvUInt32;
            end;
            PGroup=^TGroup;
            TGroups=array of TGroup;
            TBrushTree=array of TpvAABB;
      private
       fWorld,fResolution:TpvUInt32;
       fTopology,fTick:TpvUInt64;
       fSnapshotTime:TpvDouble;
       fInputsPending:Boolean;
       fCursor:TpvSizeInt;
       fLookup,fRows:TWords;
       fHashBytes:TpvUInt8DynamicArray;
       fGroups:TGroups;
       fBrushTree,fControlTree:TBrushTree;
       fControlRequestSerial:TpvUInt64;
       fControl:TGroup;
       fControlActive:Boolean;
       fControlWords,fControlOwners:TWords;
       fPumpUIDs:TpvUInt64DynamicArray;
       fSerial:TpvUInt64;
       fPeerMask,fControlConfirmed:TpvUInt32;
       fControlFrozen:Boolean;
       fControlUntil:TpvDouble;
       fControlChanged:array of TpvDouble;
       fControlSerial,fControlTick,fPendingReceipt,fAppliedReceipt:TpvUInt64;
       procedure BuildBrushTree;
       procedure BuildControlTree(const aWords:TWords);
       procedure BlockGroup(const aGroup:PGroup;const aUntil:TpvUInt64;const aNow:TpvDouble);
       function BrushBlocked(const aGroup:PGroup):Boolean; inline;
       function Find(const aKey:TpvUInt32):PGroup;
       function GroupHash(const aGroup:PGroup;const aRows:TWords;const aFirst:TpvUInt32):TpvUInt64;
       function ControlHash(const aWords:TWords):TpvUInt64;
       function Owners(const aWords:TWords;out aOwners:TWords):TpvSizeInt;
       function ControlSince(const aWords:TWords;const aNow:TpvDouble;const aSameWorld:Boolean):TpvDouble;
       function PartOffer(const aGroup:PGroup;const aPeer,aFirst,aCount,aTotal:TpvSizeInt;out aSerial,aTick:TpvUInt64):Boolean;
       function HoldControl(const aNow:TpvDouble):Boolean;
       //function PackControl(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray):Boolean;
       function PackControl(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray;const aPeer:TpvSizeInt):Boolean;
       function DecodeControl(out aRows,aBound,aPumps:TWords):Boolean;
      public
       // Local slots may have gaps and may differ between peers. Intervals are
       // ordered by slot, linear texel index, then bottom within each texel.
       function Snapshot(const aWorld,aResolution:TpvUInt32;const aTopology,aTick:TpvUInt64;
                         const aRows:TWords;const aNow:TpvDouble):Boolean;
       function SnapshotState(const aWorld,aResolution:TpvUInt32;const aTopology,aTick:TpvUInt64;
                              const aRows,aBound,aPumps:TWords;const aPumpUIDs:TpvUInt64DynamicArray;const aNow:TpvDouble):Boolean;
       function NextHash(const aNow:TpvDouble;out aKey:TpvUInt32;out aHash:TpvUInt64):Boolean;
       function LookupHash(const aKey:TpvUInt32;out aHash:TpvUInt64):Boolean;
       function Request(const aKey:TpvUInt32;const aHash:TpvUInt64;const aNow:TpvDouble):Boolean;
       //function Pack(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray):Boolean;
       function Pack(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray;const aPeer:TpvSizeInt=0):Boolean;
       function Receive(const aPart:TpvUInt32;const aData:TpvUInt8DynamicArray;const aLength:TpvSizeInt;
                        out aNextPart:TpvUInt32;out aRows:TWords):TReceive;
       function ReceiveState(const aPart:TpvUInt32;const aData:TpvUInt8DynamicArray;const aLength:TpvSizeInt;
                             out aNextPart:TpvUInt32;out aRows,aBound,aPumps:TWords):TReceive;
       // Acknowledge only after the local queue has accepted every row.
       procedure Complete(const aPart:TpvUInt32;const aApplied:Boolean);
       procedure BrushPending(const aPosition:TpvVector3;const aRadius:TpvFloat;const aNow:TpvDouble);
       procedure InputsPending(const aNow:TpvDouble);
       procedure DriversChanged;
       procedure SetPeers(const aMask:TpvUInt32);
       procedure ConfirmControl(const aPeer:TpvSizeInt;const aHash:TpvUInt64);
       procedure Applied(const aHash:TpvUInt64);
       property PendingReceipt:TpvUInt64 read fPendingReceipt;
       property AppliedReceipt:TpvUInt64 read fAppliedReceipt;
       property Topology:TpvUInt64 read fTopology;
     end;

implementation

uses SysUtils,
     PasVulkan.Math.Double,
     PasVulkan.Hash.xxHash64,
     PasVulkan.Scene3D.Planet.Volume,
     PasVulkan.Scene3D.Planet.WaterStoreys;

type TSync=TpvScene3DPlanetWaterSync;
     TWater=TpvScene3DPlanetWaterStoreys;

const Signature=TpvUInt32($31534757); // WGS1
      ControlSignature=TpvUInt32($31434757); // WGC1
      WirePumpWords=TSync.PumpWords+2;
      HeaderBytes=48;
      PayloadBytes=24;
      TrailerBytes=8;

procedure Put32(const aData:PpvUInt8;const aValue:TpvUInt32); inline;
begin
 PpvUInt8Array(aData)^[0]:=TpvUInt8(aValue and $ff);
 PpvUInt8Array(aData)^[1]:=TpvUInt8((aValue shr 8) and $ff);
 PpvUInt8Array(aData)^[2]:=TpvUInt8((aValue shr 16) and $ff);
 PpvUInt8Array(aData)^[3]:=TpvUInt8(aValue shr 24);
end;

procedure Put64(const aData:PpvUInt8;const aValue:TpvUInt64); inline;
begin
 Put32(aData,TpvUInt32(aValue and $ffffffff));
 Put32(@PpvUInt8Array(aData)^[4],TpvUInt32(aValue shr 32));
end;

function Get32(const aData:PpvUInt8):TpvUInt32; inline;
begin
 result:=TpvUInt32(PpvUInt8Array(aData)^[0]) or (TpvUInt32(PpvUInt8Array(aData)^[1]) shl 8) or
         (TpvUInt32(PpvUInt8Array(aData)^[2]) shl 16) or (TpvUInt32(PpvUInt8Array(aData)^[3]) shl 24);
end;

function Get64(const aData:PpvUInt8):TpvUInt64; inline;
begin
 result:=TpvUInt64(Get32(aData)) or (TpvUInt64(Get32(@PpvUInt8Array(aData)^[4])) shl 32);
end;

function ValidRow(const aRows:TSync.TWords;const aOffset:TpvSizeInt):Boolean;
var Bottom,Ceiling:TpvInt32;
    Column:TpvInt64;
    Amount:TpvUInt64;
begin
 Bottom:=TpvInt32(aRows[aOffset+2]);
 Ceiling:=TpvInt32(aRows[aOffset+3]);
 Amount:=TpvUInt64(aRows[aOffset+4]) or (TpvUInt64(aRows[aOffset+5]) shl 32);
 result:=false;
 if (Bottom>=Ceiling) or (aRows[aOffset+6]>1) or ((Amount=0) and (aRows[aOffset+6]<>0)) then begin
  exit;
 end;
 if Ceiling=TWater.HeightOpen then begin
  if aRows[aOffset+6]<>0 then begin
   exit;
  end;
  Column:=TWater.OpenColumnLimit;
 end else begin
  Column:=(TpvInt64(Ceiling)-TpvInt64(Bottom))+TWater.SlotLimit;
 end;
 // The actual area belongs to the live graph. Its tighter bound is checked
 // there before any replacement is applied.
 result:=Amount<=TpvUInt64(TWater.AmountOfColumn(Column,TWater.SolveAreaLimit));
end;

function GroupIndex(const aTexel,aResolution:TpvUInt32):TpvUInt32; inline;
begin
 result:=(((aTexel div aResolution) shr 3)*((aResolution+7) shr 3))+((aTexel mod aResolution) shr 3);
end;

// Water samples the unshifted texel coordinates, including the last row
// and column. Comparing directions also covers both sides of every fold.
function WaterDirection(const aTexel,aResolution:TpvUInt32):TpvVector3;
begin
 result:=TpvVector3(TpvScene3DPlanetVolumeData.OctEqualAreaUnsignedDecode((aTexel mod aResolution)/aResolution,
                                                                         (aTexel div aResolution)/aResolution));
end;

// For N leaves at indices N..2*N-1 the root is always at index one.
procedure FinishBrushTree(var aTree:TSync.TBrushTree);
var Index:TpvSizeInt;
begin
 for Index:=(length(aTree) div 2)-1 downto 1 do begin
  aTree[Index]:=aTree[Index*2].Combine(aTree[(Index*2)+1]);
 end;
end;

procedure TpvScene3DPlanetWaterSync.BuildBrushTree;
var Index,Column,Offset,Leaf:TpvSizeInt;
    Texel:TpvUInt32;
    Direction:TpvVector3;
begin
 SetLength(fBrushTree,length(fGroups)*2);
 for Index:=0 to length(fGroups)-1 do begin
  Leaf:=length(fGroups)+Index;
  Offset:=TpvSizeInt(fGroups[Index].First)*RowWords;
  for Column:=0 to TpvSizeInt(fGroups[Index].Count)-1 do begin
   Texel:=fRows[Offset+1];
   if (Column=0) or (Texel<>fRows[(Offset+1)-RowWords]) then begin
    Direction:=WaterDirection(Texel,fResolution);
    if Column=0 then begin
     fBrushTree[Leaf]:=TpvAABB.Create(Direction,Direction);
    end else begin
     fBrushTree[Leaf].DirectCombineVector3(Direction);
    end;
   end;
   inc(Offset,RowWords);
  end;
 end;
 FinishBrushTree(fBrushTree);
end;

// Trapped water and a disconnected pump can refer to texels without
// a current interval. Include those endpoints in the shared correction.
procedure TpvScene3DPlanetWaterSync.BuildControlTree(const aWords:TWords);
var Count,Leaf,Index,Offset:TpvSizeInt;
 procedure Add(const aTexel:TpvUInt32);
 var Direction:TpvVector3;
 begin
  Direction:=WaterDirection(aTexel,fResolution);
  fControlTree[Leaf]:=TpvAABB.Create(Direction,Direction);
  inc(Leaf);
 end;
begin
 Count:=TpvSizeInt(aWords[0])+(TpvSizeInt(aWords[1])*2);
 SetLength(fControlTree,Count*2);
 Leaf:=Count;
 Offset:=2;
 for Index:=0 to TpvSizeInt(aWords[0])-1 do begin
  Add(aWords[Offset]);
  inc(Offset,BoundWords);
 end;
 for Index:=0 to TpvSizeInt(aWords[1])-1 do begin
  Add(aWords[Offset+3]);
  Add(aWords[Offset+5]);
  inc(Offset,WirePumpWords);
 end;
 FinishBrushTree(fControlTree);
end;

procedure TpvScene3DPlanetWaterSync.BlockGroup(const aGroup:PGroup;const aUntil:TpvUInt64;const aNow:TpvDouble);
begin
 aGroup^.Changed:=aNow;
 if aGroup^.BrushUntil<aUntil then begin
  aGroup^.BrushUntil:=aUntil;
 end;
 aGroup^.Sent:=false;
 aGroup^.Waiting:=false;
 aGroup^.Received:=0;
 aGroup^.Incoming:=nil;
 aGroup^.Offers:=nil;
 if aGroup=@fControl then begin
  // Keep the receipt of any correction already submitted to the GPU.
  fControlOwners:=nil;
 end;
end;

function TpvScene3DPlanetWaterSync.BrushBlocked(const aGroup:PGroup):Boolean;
begin
 result:=(aGroup^.BrushUntil>fSerial) or (aGroup^.Owned and (fControl.BrushUntil>fSerial));
end;

procedure TpvScene3DPlanetWaterSync.BrushPending(const aPosition:TpvVector3;const aRadius:TpvFloat;const aNow:TpvDouble);
var Sphere:TpvSphere;
    Normal:TpvVector3;
    UntilSerial:TpvUInt64;
 procedure Visit(const aTree:TBrushTree;const aNode:TpvSizeInt;const aControl:Boolean);
 var Group:PGroup;
 begin
  if not Sphere.Intersect(aTree[aNode]) then begin
   exit;
  end;
  if aNode<(length(aTree) div 2) then begin
   Visit(aTree,aNode*2,aControl);
   if not aControl or (fControl.BrushUntil<UntilSerial) then begin
    Visit(aTree,(aNode*2)+1,aControl);
   end;
  end else if aControl then begin
   BlockGroup(@fControl,UntilSerial,aNow);
  end else begin
   Group:=@fGroups[aNode-length(fGroups)];
   BlockGroup(Group,UntilSerial,aNow);
   if Group^.Owned then begin
    BlockGroup(@fControl,UntilSerial,aNow);
   end;
  end;
 end;
begin
 // One readback may have started before this edit reached the GPU.
 UntilSerial:=fSerial+2;
 // A circular brush uses chord distance. A rotated square reaches
 // sqrt(2)*radius in the tangent plane. On the visible hemisphere
 // the chord is at most another sqrt(2) times that distance. Include
 // the shader's narrow back-side fade and float rounding at the seam.
 Sphere:=TpvSphere.Create(TpvVector3.Create(0.0,0.0,0.0),2.0);
 if (aPosition.SquaredLength>1e-20) and (abs(aRadius)<1.0) then begin
  Normal:=aPosition.Normalize;
  if (Normal.SquaredLength>0.99) and (Normal.SquaredLength<1.01) then begin
   Sphere:=TpvSphere.Create(Normal,(2.01*abs(aRadius))+0.00005);
  end;
 end;
 if length(fBrushTree)>0 then begin
  Visit(fBrushTree,1,false);
 end;
 if fControlActive and (length(fControlTree)>0) then begin
  Visit(fControlTree,1,true);
 end;
end;

function TpvScene3DPlanetWaterSync.Find(const aKey:TpvUInt32):PGroup;
var Index:TpvUInt32;
begin
 result:=nil;
 if (aKey=ControlKey) and fControlActive then begin
  exit(@fControl);
 end;
 if (length(fLookup)>0) and (aKey<(fResolution*fResolution)) then begin
  Index:=fLookup[GroupIndex(aKey,fResolution)];
  if (Index>0) and (fGroups[Index-1].Key=aKey) then begin
   result:=@fGroups[Index-1];
  end;
 end;
end;

function TpvScene3DPlanetWaterSync.GroupHash(const aGroup:PGroup;const aRows:TWords;const aFirst:TpvUInt32):TpvUInt64;
var Offset,Index,Position,Bytes:TpvSizeInt;
{$ifdef BIG_ENDIAN}
    Column:TpvSizeInt;
{$endif}
begin
 Bytes:=16+(TpvSizeInt(aGroup^.Count)*PayloadBytes);
 if length(fHashBytes)<Bytes then begin
  SetLength(fHashBytes,Bytes);
 end;
 Put32(@fHashBytes[0],fWorld);
 Put32(@fHashBytes[4],fResolution);
 Put32(@fHashBytes[8],aGroup^.Key);
 Put32(@fHashBytes[12],aGroup^.Count);
 Position:=16;
 Offset:=(TpvSizeInt(aFirst)*RowWords)+1;
 for Index:=0 to TpvSizeInt(aGroup^.Count)-1 do begin
  // The slot and local revision numbers are not shared across a reload.
{$ifdef BIG_ENDIAN}
  for Column:=0 to RowWords-2 do begin
   Put32(@fHashBytes[Position+(Column*4)],aRows[Offset+Column]);
  end;
{$else}
  Move(aRows[Offset],fHashBytes[Position],PayloadBytes);
{$endif}
  inc(Offset,RowWords);
  inc(Position,PayloadBytes);
 end;
 result:=TpvHashXXHash64.Process(@fHashBytes[0],Bytes);
end;

function TpvScene3DPlanetWaterSync.Snapshot(const aWorld,aResolution:TpvUInt32;const aTopology,aTick:TpvUInt64;
                                            const aRows:TWords;const aNow:TpvDouble):Boolean;
var Lookup,Rows:TWords;
    Groups:TGroups;
    Count,Index,Offset,Previous,Target:TpvSizeInt;
    Side,Texel,Key,GroupCount,First:TpvUInt32;
    Group,Prior:PGroup;
    SameWorld,Same,SameTexels:Boolean;
begin
 result:=false;
 if (aResolution=0) or (aResolution>8192) or ((length(aRows) mod RowWords)<>0) then begin
  exit;
 end;
 SameWorld:=(aWorld=fWorld) and (aResolution=fResolution);
 Same:=SameWorld and (aTopology=fTopology);
 if Same and (aTick<fTick) then begin
  exit;
 end;
 Count:=length(aRows) div RowWords;
 Side:=(aResolution+7) shr 3;
 GroupCount:=0;
 if Count>0 then begin
  SetLength(Lookup,Side*Side);
 end;
 Offset:=0;
 for Index:=0 to Count-1 do begin
  Texel:=aRows[Offset+1];
  if (Texel>=(aResolution*aResolution)) or (aRows[Offset]>=High(TpvUInt32) div 10) or not ValidRow(aRows,Offset) then begin
   exit;
  end;
  if Index>0 then begin
   Previous:=Offset-RowWords;
   if (aRows[Offset]<=aRows[Previous]) or (Texel<aRows[Previous+1]) or
      ((Texel=aRows[Previous+1]) and (TpvInt32(aRows[Offset+2])<TpvInt32(aRows[Previous+3]))) then begin
    exit;
   end;
  end;
  Key:=GroupIndex(Texel,aResolution);
  if Lookup[Key]=0 then begin
   inc(GroupCount);
  end;
  inc(Lookup[Key]);
  if Lookup[Key]>(RowsPerPart*64) then begin
   exit;
  end;
  inc(Offset,RowWords);
 end;
 // Counting sort preserves both the interval order and the increasing local
 // slot order in each group, even when their texel rows interleave.
 SetLength(Groups,GroupCount);
 First:=0;
 GroupCount:=0;
 for Index:=0 to length(Lookup)-1 do begin
  if Lookup[Index]>0 then begin
   Group:=@Groups[GroupCount];
   Group^.Key:=(((TpvUInt32(Index) div Side)*aResolution)+(TpvUInt32(Index) mod Side))*8;
   Group^.First:=First;
   inc(First,Lookup[Index]);
   inc(GroupCount);
   Lookup[Index]:=GroupCount;
  end;
 end;
 SetLength(Rows,length(aRows));
 SameTexels:=SameWorld and (length(fRows)=length(aRows));
 Offset:=0;
 for Index:=0 to Count-1 do begin
  Group:=@Groups[Lookup[GroupIndex(aRows[Offset+1],aResolution)]-1];
  Target:=TpvSizeInt(Group^.First+Group^.Count)*RowWords;
  if SameTexels and (fRows[Target+1]<>aRows[Offset+1]) then begin
   SameTexels:=false;
  end;
  Move(aRows[Offset],Rows[Target],RowWords*SizeOf(TpvUInt32));
  inc(Group^.Count);
  inc(Offset,RowWords);
 end;
 // A revision change invalidates every partial transfer. While the revision
 // stays put, preserve request and replay state across fresh readbacks.
 fWorld:=aWorld;
 fResolution:=aResolution;
 inc(fSerial);
 fControlActive:=false;
 if not SameWorld then begin
  fControl.BrushUntil:=0;
 end;
 for Index:=0 to length(Groups)-1 do begin
  Group:=@Groups[Index];
  Group^.Hash:=GroupHash(Group,Rows,Group^.First);
  Group^.Changed:=aNow;
  if SameWorld then begin
   Prior:=Find(Group^.Key);
   if assigned(Prior) then begin
    Group^.BrushUntil:=Prior^.BrushUntil;
    // A pump may empty in the first readback after the stroke. Keep
    // both ports blocked until the second one even if ownership ends.
    if Prior^.Owned and (Group^.BrushUntil<fControl.BrushUntil) then begin
     Group^.BrushUntil:=fControl.BrushUntil;
    end;
    // The complete group hash includes all boundaries and amounts but
    // excludes local slots. A remote edit can renumber those slots.
    //if Same and not Prior^.Owned and (Prior^.Hash=Group^.Hash) then begin
    if Prior^.Hash=Group^.Hash then begin
     Group^.Changed:=Prior^.Changed;
     if not Prior^.Owned then begin
      Group^.Sent:=Prior^.Sent;
      Group^.Announced:=Prior^.Announced;
      Group^.OfferSerial:=Prior^.OfferSerial;
      Group^.OfferTick:=Prior^.OfferTick;
      Group^.Offers:=Prior^.Offers;
     end;
    end;
    Group^.Accepted:=Prior^.Accepted;
    Group^.AcceptedTopology:=Prior^.AcceptedTopology;
    Group^.AcceptedTick:=Prior^.AcceptedTick;
    //if Same and Prior^.Waiting and (Prior^.Count=Group^.Count) and (Prior^.WantedHash<>Group^.Hash) then begin
    if Same and Prior^.Waiting and (Group^.BrushUntil<=fSerial) and
       (Prior^.Count=Group^.Count) and (Prior^.WantedHash<>Group^.Hash) then begin
     Group^.Waiting:=true;
     Group^.WantedHash:=Prior^.WantedHash;
     Group^.Requested:=Prior^.Requested;
     Group^.Incoming:=Prior^.Incoming;
     Group^.IncomingTopology:=Prior^.IncomingTopology;
     Group^.IncomingTick:=Prior^.IncomingTick;
     Group^.Received:=Prior^.Received;
    end;
   end;
  end;
 end;
 fGroups:=Groups;
 fLookup:=Lookup;
 fRows:=Rows;
 if not SameTexels then begin
  BuildBrushTree;
 end;
 fTopology:=aTopology;
 fTick:=aTick;
 fSnapshotTime:=aNow;
 fInputsPending:=false;
 if fCursor>=length(fGroups) then begin
  fCursor:=0;
 end;
 result:=true;
end;

function SyncAmount(const aWords:TSync.TWords;const aIndex:TpvSizeInt):TpvUInt64; inline;
begin
 result:=TpvUInt64(aWords[aIndex]) or (TpvUInt64(aWords[aIndex+1]) shl 32);
end;

function CompareRows(const aWords:TSync.TWords;const aLeft,aRight,aWidth:TpvSizeInt):TpvInt32;
var Index:TpvSizeInt;
begin
 for Index:=0 to aWidth-1 do begin
  if aWords[aLeft+Index]<aWords[aRight+Index] then begin
   exit(-1);
  end else if aWords[aLeft+Index]>aWords[aRight+Index] then begin
   exit(1);
  end;
 end;
 result:=0;
end;

// Sort pumps by logical identity and room corrections by local slot.
// Bound rows must retain the order in which the solver releases them.
procedure SortRows(const aWords:TSync.TWords;const aStride:TpvSizeInt);
var Index,Count:TpvSizeInt;
 procedure Swap(const aLeft,aRight:TpvSizeInt);
 var Buffer:array[0..WirePumpWords-1] of TpvUInt32;
 begin
  Move(aWords[aLeft*aStride],Buffer[0],aStride*SizeOf(TpvUInt32));
  Move(aWords[aRight*aStride],aWords[aLeft*aStride],aStride*SizeOf(TpvUInt32));
  Move(Buffer[0],aWords[aRight*aStride],aStride*SizeOf(TpvUInt32));
 end;
 procedure Sift(const aRoot,aCount:TpvSizeInt);
 var Root,Child:TpvSizeInt;
 begin
  Root:=aRoot;
  while Root<(aCount shr 1) do begin
   Child:=(Root*2)+1;
   if ((Child+1)<aCount) and (CompareRows(aWords,Child*aStride,(Child+1)*aStride,aStride)<0) then begin
    inc(Child);
   end;
   if CompareRows(aWords,Root*aStride,Child*aStride,aStride)>=0 then begin
    break;
   end;
   Swap(Root,Child);
   Root:=Child;
  end;
 end;
begin
 Count:=length(aWords) div aStride;
 for Index:=(Count shr 1)-1 downto 0 do begin
  Sift(Index,Count);
 end;
 for Index:=Count-1 downto 1 do begin
  Swap(0,Index);
  Sift(0,Index);
 end;
end;

function CanonicalExtras(const aResolution:TpvUInt32;const aBound,aPumps:TSync.TWords;
                         const aUIDs:TpvUInt64DynamicArray;out aWords:TSync.TWords):Boolean;
var I,J,Source,Target,Cells,Count:TpvSizeInt;
    Total,Amount:TpvUInt64;
    Bound,Pumps:TSync.TWords;
 function Account(const aValue:TpvUInt64):Boolean;
 begin
  result:=aValue<=(TpvUInt64(High(TpvInt64))-Total);
  if result then begin
   inc(Total,aValue);
  end;
 end;
begin
 result:=false;
 aWords:=nil;
 if (aResolution=0) or (aResolution>8192) or ((length(aBound) mod TSync.BoundWords)<>0) or
    (length(aUIDs)<>TSync.MaxPumps) or
    ((length(aPumps)<>0) and (length(aPumps)<>(TSync.MaxPumps*TSync.PumpWords))) then begin
  exit;
 end;
 for I:=0 to length(aUIDs)-1 do begin
  if aUIDs[I]<>0 then begin
   for J:=0 to I-1 do begin
    if aUIDs[J]=aUIDs[I] then begin
     exit;
    end;
   end;
  end;
 end;
 Cells:=TpvSizeInt(aResolution)*aResolution;
 Total:=0;
 //Bound:=copy(aBound,0,length(aBound));
 Bound:=aBound;
 // A release fills the available space in list order and removes by
 // swapping the last row in. Even identical addresses must stay separate.
 //SortRows(Bound,TSync.BoundWords);
 //Target:=0;
 Source:=0;
 while Source<length(Bound) do begin
  Amount:=SyncAmount(Bound,Source+3);
  if (Bound[Source]>=Cells) or (TpvInt32(Bound[Source+1])>=TpvInt32(Bound[Source+2])) or
     (Amount=0) or not Account(Amount) then begin
   exit;
  end;
  //if (Target>0) and (CompareRows(Bound,Target-TSync.BoundWords,Source,3)=0) then begin
  // inc(Amount,SyncAmount(Bound,Target-2));
  // Bound[Target-2]:=TpvUInt32(Amount and $ffffffff);
  // Bound[Target-1]:=TpvUInt32(Amount shr 32);
  //end else begin
  // Move(Bound[Source],Bound[Target],TSync.BoundWords*SizeOf(TpvUInt32));
  // inc(Target,TSync.BoundWords);
  //end;
  inc(Source,TSync.BoundWords);
 end;
 //SetLength(Bound,Target);
 SetLength(Pumps,TSync.MaxPumps*WirePumpWords);
 Target:=0;
 for I:=0 to (length(aPumps) div TSync.PumpWords)-1 do begin
  Source:=I*TSync.PumpWords;
  Amount:=SyncAmount(aPumps,Source+7);
  if (aPumps[Source]<>0) or (aPumps[Source+1]>=Cells) or (aPumps[Source+3]>=Cells) or
     (aPumps[Source+6]>$7fffffff) or not Account(Amount) then begin
   exit;
  end;
  if Amount>0 then begin
   Pumps[Target]:=TpvUInt32(aUIDs[I] and $ffffffff);
   Pumps[Target+1]:=TpvUInt32(aUIDs[I] shr 32);
   Move(aPumps[Source],Pumps[Target+2],TSync.PumpWords*SizeOf(TpvUInt32));
   inc(Target,WirePumpWords);
  end;
 end;
 SetLength(Pumps,Target);
 SortRows(Pumps,WirePumpWords);
 Count:=length(Bound)+length(Pumps)+2;
 SetLength(aWords,Count);
 aWords[0]:=length(Bound) div TSync.BoundWords;
 aWords[1]:=length(Pumps) div WirePumpWords;
 if length(Bound)>0 then begin
  Move(Bound[0],aWords[2],length(Bound)*SizeOf(TpvUInt32));
 end;
 if length(Pumps)>0 then begin
  Move(Pumps[0],aWords[2+length(Bound)],length(Pumps)*SizeOf(TpvUInt32));
 end;
 result:=true;
end;

function TpvScene3DPlanetWaterSync.ControlHash(const aWords:TWords):TpvUInt64;
var Index,Bytes:TpvSizeInt;
begin
 Bytes:=16+(length(aWords)*4);
 if length(fHashBytes)<Bytes then begin
  SetLength(fHashBytes,Bytes);
 end;
 Put32(@fHashBytes[0],fWorld);
 Put32(@fHashBytes[4],fResolution);
 Put32(@fHashBytes[8],ControlKey);
 Put32(@fHashBytes[12],length(aWords));
 for Index:=0 to length(aWords)-1 do begin
  Put32(@fHashBytes[16+(Index*4)],aWords[Index]);
 end;
 result:=TpvHashXXHash64.Process(@fHashBytes[0],Bytes);
 if result=0 then begin
  result:=High(TpvUInt64);
 end;
end;

// Each interval belongs to one advertisement only. The control correction
// owns both ends of a transfer, even when the pump is currently disconnected.
function TpvScene3DPlanetWaterSync.Owners(const aWords:TWords;out aOwners:TWords):TpvSizeInt;
var I,Offset:TpvSizeInt;
 procedure Mark(const aTexel:TpvUInt32);
 var Index:TpvUInt32;
 begin
  if length(fLookup)>0 then begin
   Index:=fLookup[GroupIndex(aTexel,fResolution)];
   if Index<>0 then begin
    aOwners[Index-1]:=1;
   end;
  end;
 end;
begin
 aOwners:=nil;
 SetLength(aOwners,length(fGroups));
 Offset:=2;
 for I:=0 to TpvSizeInt(aWords[0])-1 do begin
  Mark(aWords[Offset]);
  inc(Offset,BoundWords);
 end;
 for I:=0 to TpvSizeInt(aWords[1])-1 do begin
  Mark(aWords[Offset+3]);
  Mark(aWords[Offset+5]);
  inc(Offset,WirePumpWords);
 end;
 result:=0;
 for I:=0 to length(aOwners)-1 do begin
  if aOwners[I]<>0 then begin
   inc(result,fGroups[I].Count);
  end;
 end;
end;

// All tanks and bound rows are replaced atomically. One independent,
// settled owner is enough to offer the entire current balance. For a pump
// both groups at its ports and its tank must have settled together.
function TpvScene3DPlanetWaterSync.ControlSince(const aWords:TWords;const aNow:TpvDouble;const aSameWorld:Boolean):TpvDouble;
var Index,Offset,Width,Count:TpvSizeInt;
    Since:TpvDouble;
 procedure IncludeGroup(const aTexel:TpvUInt32);
 var Slot:TpvUInt32;
 begin
  if length(fLookup)>0 then begin
   Slot:=fLookup[GroupIndex(aTexel,fResolution)];
   if (Slot<>0) and (fGroups[Slot-1].Changed>Since) then begin
    Since:=fGroups[Slot-1].Changed;
   end;
  end;
 end;
begin
 result:=aNow;
 Count:=length(fControlChanged);
 SetLength(fControlChanged,TpvSizeInt(aWords[0])+aWords[1]);
 Offset:=2;
 for Index:=0 to length(fControlChanged)-1 do begin
  if Index<aWords[0] then begin
   Width:=BoundWords;
  end else begin
   Width:=WirePumpWords;
  end;
  if not aSameWorld or (Index>=Count) or
     ((Index>=aWords[0]) and (aWords[0]<>fControlWords[0])) or
     ((Index<aWords[0]) and (Index>=fControlWords[0])) or
     not CompareMem(@aWords[Offset],@fControlWords[Offset],Width*SizeOf(TpvUInt32)) then begin
   fControlChanged[Index]:=aNow;
  end;
  Since:=fControlChanged[Index];
  if Index<aWords[0] then begin
   IncludeGroup(aWords[Offset]);
  end else begin
   IncludeGroup(aWords[Offset+3]);
   IncludeGroup(aWords[Offset+5]);
  end;
  if Since<result then begin
   result:=Since;
  end;
  inc(Offset,Width);
 end;
end;

// Each recipient has at most one continuation per group. Only the two
// header values need retaining while the payload hash remains unchanged.
function TpvScene3DPlanetWaterSync.PartOffer(const aGroup:PGroup;const aPeer,aFirst,aCount,aTotal:TpvSizeInt;out aSerial,aTick:TpvUInt64):Boolean;
begin
 result:=false;
 if (aPeer<0) or (aPeer>=32) then begin
  exit;
 end;
 aSerial:=aGroup^.OfferSerial;
 aTick:=aGroup^.OfferTick;
 if aCount<aTotal then begin
  if aFirst=0 then begin
   if length(aGroup^.Offers)<=aPeer then begin
    SetLength(aGroup^.Offers,aPeer+1);
   end;
   aGroup^.Offers[aPeer].Serial:=aSerial;
   aGroup^.Offers[aPeer].Tick:=aTick;
  end else begin
   if (aPeer>=length(aGroup^.Offers)) or (aGroup^.Offers[aPeer].Next<>aFirst) then begin
    exit;
   end;
   aSerial:=aGroup^.Offers[aPeer].Serial;
   aTick:=aGroup^.Offers[aPeer].Tick;
  end;
  aGroup^.Offers[aPeer].Next:=aFirst+aCount;
  // Repeated requests for a lost first part are not forward progress.
  if aGroup^.Offers[aPeer].Furthest<(aFirst+aCount) then begin
   aGroup^.Offers[aPeer].Furthest:=aFirst+aCount;
   aGroup^.Offers[aPeer].Progress:=fSnapshotTime;
  end;
  if aGroup^.Offers[aPeer].Next=aTotal then begin
   aGroup^.Offers[aPeer].Next:=0;
  end;
 end;
 result:=true;
end;

// Never discard an outstanding owner without its GPU receipt. A stalled
// receiver can force a newer joint offer, but cannot keep other peers on
// the same old amounts forever. Let healthy transfers finish first.
function TpvScene3DPlanetWaterSync.HoldControl(const aNow:TpvDouble):Boolean;
var Peer:TpvSizeInt;
begin
 result:=false;
 if fPeerMask=0 then begin
  exit;
 end;
 if fControlFrozen then begin
  if fControlConfirmed=fPeerMask then begin
   exit;
  end;
  if not fControl.Sent or (aNow<fControlUntil) then begin
   exit(true);
  end;
 end else if fControl.Sent and (aNow<fControlUntil) then begin
  exit(true);
 end;
 for Peer:=0 to length(fControl.Offers)-1 do begin
  if ((fPeerMask and (TpvUInt32(1) shl Peer))<>0) and (fControl.Offers[Peer].Next<>0) and
     ((aNow-fControl.Offers[Peer].Progress)<RenewalSeconds) then begin
   exit(true);
  end;
 end;
end;

function TpvScene3DPlanetWaterSync.SnapshotState(const aWorld,aResolution:TpvUInt32;const aTopology,aTick:TpvUInt64;
                                                 const aRows,aBound,aPumps:TWords;const aPumpUIDs:TpvUInt64DynamicArray;const aNow:TpvDouble):Boolean;
var SameWorld,Same:Boolean;
    I,J,Target,Source,Count,Held,Retired:TpvSizeInt;
    Words,Owned,Keys:TWords;
    Hash:TpvUInt64;
    Previous:TGroups;
    Since:TpvDouble;
begin
 result:=false;
 // A port or binding can disappear before a peer receives its last
 // correction. Retain the old owner through the first empty offer and
 // until every active peer has actually read back this replacement.
 Held:=0;
 Keys:=nil;
 Previous:=fGroups;
 //if (fWorld=aWorld) and (fResolution=aResolution) then begin
 if (fPeerMask<>0) and (fWorld=aWorld) and (fResolution=aResolution) then begin
  SetLength(Keys,length(fGroups));
  for I:=0 to length(fGroups)-1 do begin
   //if fGroups[I].Owned and (not fGroups[I].Retired or (fControlConfirmed<>fPeerMask) or
   //                        ((fPeerMask=0) and not fControl.Sent)) then begin
   if fGroups[I].Owned and (not fGroups[I].Retired or (fControlConfirmed<>fPeerMask)) then begin
    Keys[Held]:=fGroups[I].Key;
    inc(Held);
   end;
  end;
 end;
 SameWorld:=fControlActive and (fWorld=aWorld) and (fResolution=aResolution);
 Same:=SameWorld and (fTopology=aTopology) and (length(aPumpUIDs)=length(fPumpUIDs)) and
       (length(aPumpUIDs)>0) and CompareMem(@aPumpUIDs[0],@fPumpUIDs[0],length(aPumpUIDs)*SizeOf(TpvUInt64));
 if not CanonicalExtras(aResolution,aBound,aPumps,aPumpUIDs,Words) or
    not Snapshot(aWorld,aResolution,aTopology,aTick,aRows,aNow) then begin
  exit;
 end;
 Target:=length(Words);
 Count:=Owners(Words,Owned);
 // A port can start owning a group while its brush is still pending.
 for I:=0 to length(Owned)-1 do begin
  if (Owned[I]<>0) and (fGroups[I].BrushUntil>fSerial) then begin
   BlockGroup(@fControl,fGroups[I].BrushUntil,aNow);
  end;
 end;
 // Keep exactly one handoff in flight. Its payload is immutable even if
 // flowing water changes the current amounts before the next readback.
 // Newly occupied groups must stop sending ordinary offers immediately.
 //if Same and fControlFrozen and (fControlConfirmed<>fPeerMask) and (length(fGroups)=length(Previous)) then begin
 //if Same and HoldControl(aNow) and (length(fGroups)=length(Previous)) then begin
 // Replace a frozen pre-edit payload from the fresh capture as well.
 if Same and (fControl.BrushUntil<fSerial) and HoldControl(aNow) and (length(fGroups)=length(Previous)) then begin
  for I:=0 to length(fGroups)-1 do begin
   fGroups[I].Owned:=Previous[I].Owned or (Owned[I]<>0);
   fGroups[I].Retired:=Previous[I].Retired and (Owned[I]=0);
   if fGroups[I].Owned then begin
    fGroups[I].Sent:=false;
   end;
  end;
  fControlActive:=true;
  exit(true);
 end;
 if not SameWorld or (length(fControlWords)<Target) or
    not CompareMem(@fControlWords[0],@Words[0],Target*SizeOf(TpvUInt32)) then begin
  BuildControlTree(Words);
 end;
 Retired:=0;
 if length(fLookup)>0 then begin
  for I:=0 to Held-1 do begin
   J:=TpvSizeInt(fLookup[GroupIndex(Keys[I],fResolution)])-1;
   if (J>=0) and (Owned[J]=0) then begin
    Owned[J]:=2;
    inc(Count,fGroups[J].Count);
    inc(Retired);
   end;
  end;
 end;
 //SetLength(Words,Target+1+Retired+(Count*(RowWords-1)));
 fControlFrozen:=Retired>0;
 SetLength(Words,Target+1+Retired+(2*Ord(fControlFrozen))+(Count*(RowWords-1)));
 Words[Target]:=Retired;
 inc(Target);
 for I:=0 to length(fGroups)-1 do begin
  if Owned[I]=2 then begin
   Words[Target]:=fGroups[I].Key;
   inc(Target);
  end;
 end;
 if fControlFrozen then begin
  // Two transfers of the same volume must still have distinct receipts.
  fControlSerial:=fSerial;
  fControlTick:=fTick;
  Words[Target]:=TpvUInt32(fControlSerial);
  Words[Target+1]:=TpvUInt32(fControlSerial shr 32);
  inc(Target,2);
 end;
 for I:=0 to length(fGroups)-1 do begin
  if Owned[I]<>0 then begin
   fGroups[I].Owned:=true;
   fGroups[I].Retired:=Owned[I]=2;
   fGroups[I].Sent:=false;
   Source:=TpvSizeInt(fGroups[I].First)*RowWords;
   for J:=0 to TpvSizeInt(fGroups[I].Count)-1 do begin
    Move(fRows[Source+1],Words[Target],(RowWords-1)*SizeOf(TpvUInt32));
    inc(Source,RowWords);
    inc(Target,RowWords-1);
   end;
  end;
 end;
 Hash:=ControlHash(Words);
 Since:=ControlSince(Words,aNow,SameWorld);
 if not SameWorld then begin
  fControl.Accepted:=false;
  fPendingReceipt:=0;
  fAppliedReceipt:=0;
 end;
 //if not Same or (fControl.Hash<>Hash) then begin
 if not SameWorld or (fControl.Hash<>Hash) then begin
  fControl.Changed:=aNow;
  fControlUntil:=0.0;
  if not fControlFrozen and ((aNow-Since)>=QuietSeconds) then begin
   fControl.Changed:=Since;
   fControlUntil:=aNow+RepeatSeconds;
  end;
  fControl.Offers:=nil;
  fControl.Sent:=false;
  fControlConfirmed:=0;
 end;
 if not Same or (fControl.WantedHash=Hash) then begin
  fControl.Waiting:=false;
  fControl.Incoming:=nil;
  fControl.Received:=0;
  fControlOwners:=nil;
 end;
 fPumpUIDs:=copy(aPumpUIDs,0,length(aPumpUIDs));
 fControl.Key:=ControlKey;
 fControl.Hash:=Hash;
 fControlWords:=Words;
 fControlActive:=true;
 result:=true;
end;

function TpvScene3DPlanetWaterSync.NextHash(const aNow:TpvDouble;out aKey:TpvUInt32;out aHash:TpvUInt64):Boolean;
var Index:TpvSizeInt;
    Group:PGroup;
 function Offer(const aGroup:PGroup):Boolean;
 begin
  result:=not BrushBlocked(aGroup) and ((fSnapshotTime-aGroup^.Changed)>=QuietSeconds) and
          (not aGroup^.Sent or ((aNow-aGroup^.Announced)>=RepeatSeconds));
  if result then begin
   if (aGroup=@fControl) and not aGroup^.Sent then begin
    // Measure the grace period from the first announcement. A delayed
    // capture or a repeated announcement must not change its duration.
    if fControlFrozen then begin
     fControlUntil:=aNow+RenewalSeconds;
    end else if fControlUntil<>0.0 then begin
     fControlUntil:=aNow+RepeatSeconds;
    end;
   end;
   aGroup^.Announced:=aNow;
   aGroup^.Sent:=true;
   if (aGroup=@fControl) and fControlFrozen then begin
    aGroup^.OfferSerial:=fControlSerial;
    aGroup^.OfferTick:=fControlTick;
   end else begin
    aGroup^.OfferSerial:=fSerial;
    aGroup^.OfferTick:=fTick;
   end;
   aKey:=aGroup^.Key;
   aHash:=aGroup^.Hash;
  end;
 end;
begin
 result:=false;
 if fInputsPending then begin
  exit;
 end;
 if fControlActive and Offer(@fControl) then begin
  exit(true);
 end;
 for Index:=0 to length(fGroups)-1 do begin
  Group:=@fGroups[fCursor];
  inc(fCursor);
  if fCursor>=length(fGroups) then begin
   fCursor:=0;
  end;
  if not Group^.Owned and Offer(Group) then begin
   result:=true;
   break;
  end;
 end;
end;

function TpvScene3DPlanetWaterSync.LookupHash(const aKey:TpvUInt32;out aHash:TpvUInt64):Boolean;
var Group:PGroup;
begin
 Group:=Find(aKey);
 //result:=assigned(Group);
 result:=not fInputsPending and assigned(Group) and not BrushBlocked(Group);
 if result then begin
  aHash:=Group^.Hash;
 end;
end;

function TpvScene3DPlanetWaterSync.Request(const aKey:TpvUInt32;const aHash:TpvUInt64;const aNow:TpvDouble):Boolean;
var Group:PGroup;
begin
 result:=false;
 if fInputsPending then begin
  exit;
 end;
 Group:=Find(aKey);
 if not assigned(Group) or BrushBlocked(Group) then begin
  exit;
 end;
 if (Group=@fControl) and (aHash<>0) and (aHash=fAppliedReceipt) then begin
  exit;
 end;
 // A repeated hash is not a request to discard a validated prefix.
 //if Group^.Waiting and (Group^.WantedHash=aHash) and ((aNow-Group^.Requested)<RepeatSeconds) then begin
 if Group^.Waiting and (Group^.WantedHash=aHash) and
    (((aNow-Group^.Requested)<RepeatSeconds) or ((Group^.Received>0) and ((aNow-Group^.Requested)<RenewalSeconds))) then begin
  exit;
 end;
 Group^.Incoming:=nil;
 Group^.Received:=0;
 Group^.Waiting:=Group^.Hash<>aHash;
 Group^.WantedHash:=aHash;
 Group^.Requested:=aNow;
 if Group=@fControl then begin
  fControlRequestSerial:=fSerial;
 end;
 result:=Group^.Waiting;
end;

//function TpvScene3DPlanetWaterSync.Pack(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray):Boolean;
function TpvScene3DPlanetWaterSync.Pack(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray;const aPeer:TpvSizeInt):Boolean;
var Group:PGroup;
    Start,Count,Index,Column,Offset,Position:TpvSizeInt;
    Serial,Tick:TpvUInt64;
begin
 result:=false;
 aData:=nil;
 if (aPart and 7)=ControlKey then begin
  //exit(PackControl(aPart,aData));
  exit(PackControl(aPart,aData,aPeer));
 end;
 Group:=Find(aPart and KeyMask);
 Start:=TpvSizeInt(aPart shr PartShift)*RowsPerPart;
 if not assigned(Group) or BrushBlocked(Group) or Group^.Owned or not Group^.Sent or (Start>=TpvSizeInt(Group^.Count)) then begin
  exit;
 end;
 Count:=TpvSizeInt(Group^.Count)-Start;
 if Count>RowsPerPart then begin
  Count:=RowsPerPart;
 end;
 if not PartOffer(Group,aPeer,Start,Count,Group^.Count,Serial,Tick) then begin
  exit;
 end;
 SetLength(aData,HeaderBytes+(Count*PayloadBytes)+TrailerBytes);
 Put32(@aData[0],Signature);
 Put32(@aData[4],fWorld);
 Put32(@aData[8],fResolution);
 Put32(@aData[12],Group^.Key);
 // Never compare topology IDs from two machines. This is the serial
 // of the host's offer, stable for every part of this snapshot.
 //Put64(@aData[16],fTopology);
 //Put64(@aData[24],fTick);
 //Put64(@aData[16],Group^.OfferSerial);
 //Put64(@aData[24],Group^.OfferTick);
 Put64(@aData[16],Serial);
 Put64(@aData[24],Tick);
 Put32(@aData[32],Group^.Count);
 Put32(@aData[36],TpvUInt32(Start));
 Put64(@aData[40],Group^.Hash);
 Position:=HeaderBytes;
 Offset:=(TpvSizeInt(Group^.First)+Start)*RowWords;
 for Index:=0 to Count-1 do begin
  for Column:=1 to RowWords-1 do begin
   Put32(@aData[Position],fRows[Offset+Column]);
   inc(Position,4);
  end;
  inc(Offset,RowWords);
 end;
 Put64(@aData[Position],TpvHashXXHash64.Process(@aData[0],Position));
 result:=true;
end;

function TpvScene3DPlanetWaterSync.Receive(const aPart:TpvUInt32;const aData:TpvUInt8DynamicArray;const aLength:TpvSizeInt;
                                           out aNextPart:TpvUInt32;out aRows:TWords):TReceive;
var Group:PGroup;
    Start,Count,Index,Column,Offset,Position,Source:TpvSizeInt;
    HostTopology,HostTick:TpvUInt64;
begin
 result:=TReceive.Rejected;
 aRows:=nil;
 aNextPart:=0;
 if (aPart and 7)<>0 then begin
  exit;
 end;
 Group:=Find(aPart and KeyMask);
 Start:=TpvSizeInt(aPart shr PartShift)*RowsPerPart;
 if not assigned(Group) or BrushBlocked(Group) or not Group^.Waiting or (Start<>TpvSizeInt(Group^.Received)) or
    (Start>=TpvSizeInt(Group^.Count)) then begin
  exit;
 end;
 Count:=TpvSizeInt(Group^.Count)-Start;
 if Count>RowsPerPart then begin
  Count:=RowsPerPart;
 end;
 Position:=HeaderBytes+(Count*PayloadBytes);
 if (aLength<>(Position+TrailerBytes)) or (aLength>length(aData)) or
    (Get32(@aData[0])<>Signature) or (Get32(@aData[4])<>fWorld) or (Get32(@aData[8])<>fResolution) or
    (Get32(@aData[12])<>Group^.Key) or (Get32(@aData[32])<>Group^.Count) or (Get32(@aData[36])<>TpvUInt32(Start)) or
    (Get64(@aData[40])<>Group^.WantedHash) or (Get64(@aData[Position])<>TpvHashXXHash64.Process(@aData[0],Position)) then begin
  exit;
 end;
 HostTopology:=Get64(@aData[16]);
 HostTick:=Get64(@aData[24]);
 if Group^.Accepted and ((HostTopology<Group^.AcceptedTopology) or
    ((HostTopology=Group^.AcceptedTopology) and (HostTick<=Group^.AcceptedTick))) then begin
  exit;
 end;
 if Start=0 then begin
  // Allocate from the locally known number of intervals only.
  SetLength(Group^.Incoming,TpvSizeInt(Group^.Count)*RowWords);
 end else if (Group^.IncomingTopology<>HostTopology) or (HostTick<>Group^.IncomingTick) then begin
  exit;
 end;
 Position:=HeaderBytes;
 Offset:=Start*RowWords;
 Source:=(TpvSizeInt(Group^.First)*RowWords)+Offset;
 for Index:=0 to Count-1 do begin
  Group^.Incoming[Offset]:=fRows[Source];
  for Column:=1 to RowWords-1 do begin
   Group^.Incoming[Offset+Column]:=Get32(@aData[Position]);
   inc(Position,4);
  end;
  if (Group^.Incoming[Offset+1]<>fRows[Source+1]) or
     (Group^.Incoming[Offset+2]<>fRows[Source+2]) or
     (Group^.Incoming[Offset+3]<>fRows[Source+3]) or not ValidRow(Group^.Incoming,Offset) then begin
   exit;
  end;
  inc(Offset,RowWords);
  inc(Source,RowWords);
 end;
 Group^.IncomingTopology:=HostTopology;
 Group^.IncomingTick:=HostTick;
 if (Start+Count)<TpvSizeInt(Group^.Count) then begin
  Group^.Received:=TpvUInt32(Start+Count);
  if fSnapshotTime>Group^.Requested then begin
   Group^.Requested:=fSnapshotTime;
  end;
  aNextPart:=aPart+(TpvUInt32(1) shl PartShift);
  result:=TReceive.More;
  exit;
 end;
 if GroupHash(Group,Group^.Incoming,0)<>Group^.WantedHash then begin
  exit;
 end;
 Group^.Received:=Group^.Count;
 aRows:=Group^.Incoming;
 result:=TReceive.Ready;
end;

procedure TpvScene3DPlanetWaterSync.SetPeers(const aMask:TpvUInt32);
begin
 if (fPeerMask<>0) and (aMask=0) then begin
  DriversChanged;
  fGroups:=nil;
  fBrushTree:=nil;
  fRows:=nil;
  fLookup:=nil;
 end else if fControlFrozen and ((aMask and not fPeerMask)<>0) then begin
  // A new guest starts from a newer world snapshot. Regenerate the
  // handoff from the next capture, preserving the outstanding owners.
  DriversChanged;
 end;
 fPeerMask:=aMask;
 fControlConfirmed:=fControlConfirmed and aMask;
end;

procedure TpvScene3DPlanetWaterSync.ConfirmControl(const aPeer:TpvSizeInt;const aHash:TpvUInt64);
var Mask:TpvUInt32;
begin
 //if (aPeer>=0) and (aPeer<32) and fControlActive and fControl.Sent and (aHash=fControl.Hash) then begin
 if (aPeer>=0) and (aPeer<32) and fControlActive and fControlFrozen and fControl.Sent and (aHash=fControl.Hash) then begin
  Mask:=TpvUInt32(1) shl aPeer;
  fControlConfirmed:=fControlConfirmed or (Mask and fPeerMask);
 end;
end;

procedure TpvScene3DPlanetWaterSync.Applied(const aHash:TpvUInt64);
begin
 if (aHash<>0) and (aHash=fPendingReceipt) then begin
  fAppliedReceipt:=aHash;
  fPendingReceipt:=0;
 end;
end;

// Absolute amounts may already include a command still in the local queue.
// Invalidate outstanding offers and partial replies until the next completed
// capture. Keep ownership and the receipt of a handoff already sent to the GPU.
procedure TpvScene3DPlanetWaterSync.InputsPending(const aNow:TpvDouble);
var Index:TpvSizeInt;
    Pending,AppliedHash:TpvUInt64;
begin
 if fInputsPending then begin
  exit;
 end;
 fInputsPending:=true;
 Pending:=fPendingReceipt;
 AppliedHash:=fAppliedReceipt;
 DriversChanged;
 fAppliedReceipt:=AppliedHash;
 fPendingReceipt:=Pending;
 for Index:=0 to length(fGroups)-1 do begin
  fGroups[Index].Waiting:=false;
  fGroups[Index].Received:=0;
  fGroups[Index].Incoming:=nil;
  fGroups[Index].Offers:=nil;
  fGroups[Index].Sent:=false;
  fGroups[Index].Changed:=aNow;
 end;
end;

procedure TpvScene3DPlanetWaterSync.DriversChanged;
begin
 fControlActive:=false;
 fControlTree:=nil;
 fControlFrozen:=false;
 fControlUntil:=0.0;
 fControlChanged:=nil;
 fControl.Offers:=nil;
 fPendingReceipt:=0;
 fAppliedReceipt:=0;
 fControlWords:=nil;
 fControlConfirmed:=0;
 fControl.Waiting:=false;
 fControl.Sent:=false;
 fControl.Incoming:=nil;
 fControlOwners:=nil;
end;

//function TpvScene3DPlanetWaterSync.PackControl(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray):Boolean;
function TpvScene3DPlanetWaterSync.PackControl(const aPart:TpvUInt32;out aData:TpvUInt8DynamicArray;const aPeer:TpvSizeInt):Boolean;
var Start,Count,Index,Position:TpvSizeInt;
    Serial,Tick:TpvUInt64;
begin
 result:=false;
 aData:=nil;
 if not fControlActive or BrushBlocked(@fControl) or not fControl.Sent or
    ((TpvUInt64(aPart shr 3)*ControlPartWords)>=TpvUInt64(length(fControlWords))) then begin
  exit;
 end;
 Start:=TpvSizeInt(aPart shr 3)*ControlPartWords;
 Count:=length(fControlWords)-Start;
 if Count>ControlPartWords then begin
  Count:=ControlPartWords;
 end;
 if not PartOffer(@fControl,aPeer,Start,Count,length(fControlWords),Serial,Tick) then begin
  exit;
 end;
 SetLength(aData,HeaderBytes+(Count*4)+TrailerBytes);
 Put32(@aData[0],ControlSignature);
 Put32(@aData[4],fWorld);
 Put32(@aData[8],fResolution);
 Put32(@aData[12],ControlKey);
 //Put64(@aData[16],fControl.OfferSerial);
 //Put64(@aData[24],fControl.OfferTick);
 Put64(@aData[16],Serial);
 Put64(@aData[24],Tick);
 Put32(@aData[32],length(fControlWords));
 Put32(@aData[36],Start);
 Put64(@aData[40],fControl.Hash);
 Position:=HeaderBytes;
 for Index:=0 to Count-1 do begin
  Put32(@aData[Position],fControlWords[Start+Index]);
  inc(Position,4);
 end;
 Put64(@aData[Position],TpvHashXXHash64.Process(@aData[0],Position));
 result:=true;
end;

function TpvScene3DPlanetWaterSync.DecodeControl(out aRows,aBound,aPumps:TWords):Boolean;
var Incoming,Canonical,Bound,Pumps,Rows,Owned:TWords;
    I,J,Source,Target,Index,Count,Slot,Retired:TpvSizeInt;
    UID:TpvUInt64;
    Used:array[0..MaxPumps-1] of Boolean;
    Group:PGroup;
begin
 result:=false;
 aRows:=nil;
 aBound:=nil;
 aPumps:=nil;
 Incoming:=fControl.Incoming;
 if (length(Incoming)<2) or (Incoming[1]>MaxPumps) or
    ((2+(TpvUInt64(Incoming[0])*BoundWords)+(TpvUInt64(Incoming[1])*WirePumpWords))>TpvUInt64(length(Incoming))) then begin
  exit;
 end;
 Bound:=copy(Incoming,2,TpvSizeInt(Incoming[0])*BoundWords);
 Source:=2+length(Bound);
 Pumps:=nil;
 FillChar(Used,SizeOf(Used),#0);
 if Incoming[1]>0 then begin
  SetLength(Pumps,MaxPumps*PumpWords);
 end;
 for I:=0 to TpvSizeInt(Incoming[1])-1 do begin
  UID:=SyncAmount(Incoming,Source);
  Slot:=-1;
  for J:=0 to length(fPumpUIDs)-1 do begin
   if (fPumpUIDs[J]=UID) and not Used[J] then begin
    Slot:=J;
    break;
   end;
  end;
  // A disconnected tank can only use an unowned slot. Its old physical
  // ports, including its intended outlet, remain part of the transfer.
  if Slot<0 then begin
   exit;
  end;
  Used[Slot]:=true;
  Move(Incoming[Source+2],Pumps[Slot*PumpWords],PumpWords*SizeOf(TpvUInt32));
  inc(Source,WirePumpWords);
 end;
 // Re-encode before touching the directory. Pump order is canonical,
 // bound order is authoritative and the combined amount must fit.
 if not CanonicalExtras(fResolution,Bound,Pumps,fPumpUIDs,Canonical) or
    (length(Canonical)<>Source) or not CompareMem(@Canonical[0],@Incoming[0],Source*SizeOf(TpvUInt32)) then begin
  exit;
 end;
 Count:=Owners(Canonical,Owned);
 if (Source>=length(Incoming)) or (Incoming[Source]>TpvUInt32(length(fGroups))) or
    (Incoming[Source]>TpvUInt32(length(Incoming)-Source-1)) then begin
  exit;
 end;
 Retired:=Incoming[Source];
 inc(Source);
 for I:=0 to Retired-1 do begin
  if ((Incoming[Source] and 7)<>0) or (Incoming[Source]>=(fResolution*fResolution)) or
     ((I>0) and (Incoming[Source]<=Incoming[Source-1])) then begin
   exit;
  end;
  Index:=TpvSizeInt(fLookup[GroupIndex(Incoming[Source],fResolution)])-1;
  if (Index<0) or (fGroups[Index].Key<>Incoming[Source]) or (Owned[Index]<>0) then begin
   exit;
  end;
  Owned[Index]:=2;
  inc(Count,fGroups[Index].Count);
  inc(Source);
 end;
 if Retired>0 then begin
  if ((length(Incoming)-Source)<2) or (SyncAmount(Incoming,Source)<>fControl.IncomingTopology) then begin
   exit;
  end;
  inc(Source,2);
 end;
 if (length(Incoming)-Source)<>(Count*(RowWords-1)) then begin
  exit;
 end;
 SetLength(Rows,Count*RowWords);
 Target:=0;
 for I:=0 to length(Owned)-1 do begin
  if Owned[I]<>0 then begin
   Group:=@fGroups[I];
   // The sender may own rooms the recipient does not know about until
   // the last part arrives. Reject a transfer spanning a brush there,
   // even if two subsequent captures have already cleared its block.
   if Group^.BrushUntil>fControlRequestSerial then begin
    BlockGroup(@fControl,Group^.BrushUntil,fSnapshotTime);
    exit;
   end;
   //if Group^.Accepted and (Group^.AcceptedTopology>=fControl.IncomingTopology) then begin
   if Group^.Accepted and ((Group^.AcceptedTopology>fControl.IncomingTopology) or
      ((Group^.AcceptedTopology=fControl.IncomingTopology) and (fControl.WantedHash<>fPendingReceipt))) then begin
    exit;
   end;
   Index:=TpvSizeInt(Group^.First)*RowWords;
   for J:=0 to TpvSizeInt(Group^.Count)-1 do begin
    Rows[Target]:=fRows[Index];
    Move(Incoming[Source],Rows[Target+1],(RowWords-1)*SizeOf(TpvUInt32));
    if (Rows[Target+1]<>fRows[Index+1]) or (Rows[Target+2]<>fRows[Index+2]) or
       (Rows[Target+3]<>fRows[Index+3]) or not ValidRow(Rows,Target) then begin
     exit;
    end;
    inc(Target,RowWords);
    inc(Index,RowWords);
    inc(Source,RowWords-1);
   end;
  end;
 end;
 SortRows(Rows,RowWords);
 fControlOwners:=Owned;
 if Retired>0 then begin
  fPendingReceipt:=fControl.WantedHash;
 end else begin
  fPendingReceipt:=0;
 end;
 aRows:=Rows;
 aPumps:=Pumps;
 aBound:=Bound;
 result:=true;
end;

function TpvScene3DPlanetWaterSync.ReceiveState(const aPart:TpvUInt32;const aData:TpvUInt8DynamicArray;const aLength:TpvSizeInt;
                                                out aNextPart:TpvUInt32;out aRows,aBound,aPumps:TWords):TReceive;
var Serial,Tick:TpvUInt64;
    Total,Count,Start,Index,Position:TpvSizeInt;
begin
 aBound:=nil;
 aPumps:=nil;
 if (aPart and 7)<>ControlKey then begin
  exit(Receive(aPart,aData,aLength,aNextPart,aRows));
 end;
 result:=TReceive.Rejected;
 aRows:=nil;
 aNextPart:=0;
 if not fControlActive or BrushBlocked(@fControl) or not fControl.Waiting or (aLength<(HeaderBytes+TrailerBytes)) or
    (aLength>length(aData)) or (Get32(@aData[0])<>ControlSignature) or
    (Get32(@aData[4])<>fWorld) or (Get32(@aData[8])<>fResolution) or
    (Get32(@aData[12])<>ControlKey) or (Get64(@aData[40])<>fControl.WantedHash) or
    (Get32(@aData[36])<>fControl.Received) or
    ((TpvUInt64(aPart shr 3)*ControlPartWords)<>fControl.Received) then begin
  exit;
 end;
 Serial:=Get64(@aData[16]);
 Tick:=Get64(@aData[24]);
 Start:=fControl.Received;
 //if (Serial=0) or (fControl.Accepted and (Serial<=fControl.AcceptedTopology)) or
 if (Serial=0) or (fControl.Accepted and ((Serial<fControl.AcceptedTopology) or
    ((Serial=fControl.AcceptedTopology) and (fControl.WantedHash<>fPendingReceipt)))) or
    ((Start>0) and ((fControl.IncomingTopology<>Serial) or (fControl.IncomingTick<>Tick) or
                    (Get32(@aData[32])<>fControl.Count))) or
    (Get32(@aData[32])<2) or (TpvUInt64(Get32(@aData[32]))>TpvUInt64((High(TpvSizeInt)-16) div 4)) then begin
  exit;
 end;
 Total:=Get32(@aData[32]);
 if Start>=Total then begin
  exit;
 end;
 Count:=Total-Start;
 if Count>ControlPartWords then begin
  Count:=ControlPartWords;
 end;
 Position:=HeaderBytes+(Count*4);
 if (aLength<>(Position+TrailerBytes)) or
    (Get64(@aData[Position])<>TpvHashXXHash64.Process(@aData[0],Position)) then begin
  exit;
 end;
 // Allocate only for bytes already received, never for a declared length.
 SetLength(fControl.Incoming,Start+Count);
 for Index:=0 to Count-1 do begin
  fControl.Incoming[Start+Index]:=Get32(@aData[HeaderBytes+(Index*4)]);
 end;
 fControl.IncomingTopology:=Serial;
 fControl.IncomingTick:=Tick;
 fControl.Count:=Total;
 if (Start+Count)<Total then begin
  fControl.Received:=Start+Count;
  if fSnapshotTime>fControl.Requested then begin
   fControl.Requested:=fSnapshotTime;
  end;
  aNextPart:=aPart+8;
  exit(TReceive.More);
 end;
 if (ControlHash(fControl.Incoming)<>fControl.WantedHash) or not DecodeControl(aRows,aBound,aPumps) then begin
  exit;
 end;
 fControl.Received:=Total;
 result:=TReceive.Ready;
end;

procedure TpvScene3DPlanetWaterSync.Complete(const aPart:TpvUInt32;const aApplied:Boolean);
var Group:PGroup;
    Index:TpvSizeInt;
begin
 if (aPart and 7)=ControlKey then begin
  Group:=Find(ControlKey);
 end else begin
  Group:=Find(aPart and KeyMask);
 end;
 if assigned(Group) and Group^.Waiting and (Group^.Received=Group^.Count) then begin
  if aApplied then begin
   Group^.Accepted:=true;
   Group^.AcceptedTopology:=Group^.IncomingTopology;
   Group^.AcceptedTick:=Group^.IncomingTick;
   if Group=@fControl then begin
    // Older single-group replies cannot subsequently overwrite half
    // of an already accepted pump or trapped-water correction.
    for Index:=0 to length(fControlOwners)-1 do begin
     fGroups[Index].Owned:=fControlOwners[Index]<>0;
     fGroups[Index].Retired:=fControlOwners[Index]=2;
     if fControlOwners[Index]<>0 then begin
      fGroups[Index].Accepted:=true;
      fGroups[Index].AcceptedTopology:=Group^.AcceptedTopology;
      fGroups[Index].AcceptedTick:=Group^.AcceptedTick;
     end;
    end;
   end;
  end;
  Group^.Waiting:=false;
  Group^.Received:=0;
  Group^.Incoming:=nil;
 end;
end;

end.
