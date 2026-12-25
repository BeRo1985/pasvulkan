// The single player and world operations use the same path with player zero.
function TpvScene3DPlanet.FindVolumeGesture(const aPlayer:TpvUInt64;const aCreate:Boolean):TpvSizeInt;
var Index:TpvSizeInt;
begin
 result:=-1;
 for Index:=0 to length(fVolumeGestures)-1 do begin
  if fVolumeGestures[Index].Player=aPlayer then begin
   result:=Index;
   exit;
  end;
 end;
 if aCreate then begin
  result:=length(fVolumeGestures);
  SetLength(fVolumeGestures,result+1);
  fVolumeGestures[result].Player:=aPlayer;
 end;
end;

// No state is changed by a refused continuation. Replay may start inside a press whose opening
// stroke was itself undone. Its first surviving stroke then captures the picture from scratch.
function TpvScene3DPlanet.SelectVolumeGesture(const aKey:TpvScene3DPlanetVolumeGestureKey;const aStroke:TpvScene3DPlanetVolumeStroke;const aReplay:Boolean):Boolean;
begin
 result:=true;
 if not (aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Flatten,TpvScene3DPlanetVolumeStrokeKind.Smooth]) then begin
  exit;
 end;
 if (aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Smooth) and
    ((aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagRestart)=0) and not aReplay then begin
  fVolumePlayerIndex:=FindVolumeGesture(aKey.Player,false);
  if (fVolumePlayerIndex<0) or not fVolumeGestures[fVolumePlayerIndex].SmoothOpen or
     (fVolumeGestures[fVolumePlayerIndex].SmoothSerial<>aKey.Serial) then begin
   result:=false;
   exit;
  end;
 end else begin
  fVolumePlayerIndex:=FindVolumeGesture(aKey.Player,true);
 end;
 fVolumeStrokes.SelectGesturePlayer(aKey.Player);
end;

procedure TpvScene3DPlanet.ClearVolumePlayer(const aPlayer:TpvUInt64;const aFlattenOnly:Boolean);
var Index:TpvSizeInt;
begin
 Index:=FindVolumeGesture(aPlayer,false);
 if Index<0 then begin
  exit;
 end;
 fVolumeStrokes.SelectGesturePlayer(aPlayer);
 fVolumeGestures[Index].FlattenOpen:=false;
 if aFlattenOnly then begin
  fVolumeStrokes.ForgetFlattenColumns;
 end else begin
  fVolumeStrokes.EndGesture;
  fVolumeGestures[Index].SmoothOpen:=false;
  fVolumeGestures[Index].Keys:=nil;
  fVolumeGestures[Index].Pages:=nil;
  if assigned(fVolumeUpdate) and (fVolumeUpdate.fResidentPlayer=aPlayer) then begin
   fVolumeUpdate.EndGestures;
  end;
 end;
end;

// Build a map for one press only. The second word in a bucket is the one-based index. Zero
// means unused, so every page key, including zero, is valid. Released page slots are irrelevant.
procedure TpvScene3DPlanet.TVolumeUpdate.StagePress(const aPlan:TpvScene3DPlanetVolumeStrokes.TStrokePlan;const aBatch:PBatchStroke;const aRestart:Boolean);
var Map:TVolumeWords;
    Mask:TpvUInt32;
    Index,OldCount,Slot,Count:TpvSizeInt;
    Item:^TPageListItem;

 function Bucket(const aKey:TpvUInt32):TpvSizeInt;
 begin
  result:=((TpvUInt64(aKey xor (aKey shr 16))*TpvUInt64($9e3779b1)) and Mask);
  while (Map[3+(result*2)]<>0) and (Map[2+(result*2)]<>aKey) do begin
   result:=(result+1) and Mask;
  end;
  result:=2+(result*2);
 end;

begin
 fNextPress:=fPlanet.fVolumeGestures[fPlanet.fVolumePlayerIndex];
 if aRestart then begin
  fNextPress.Keys:=nil;
  fNextPress.Pages:=nil;
 end;
 fNextPress.SmoothOpen:=true;
 fNextPress.SmoothSerial:=fPlanet.fVolumeEventPendingEvent.Gesture.Serial;
 OldCount:=length(fNextPress.Keys);
 Count:=OldCount;
 if aPlan.CountPages=0 then begin
  exit;
 end;
 if (TpvInt64(Count)+aPlan.CountPages)>((High(TpvSizeInt) div 4) div SizeOf(TVolumePressPage)) then begin
  raise EpvScene3DPlanetVolumeInvariant.Create('Volume smoothing press too large');
 end;
 Mask:=15;
 while TpvInt64(Mask)<((TpvInt64(Count)+aPlan.CountPages)*2) do begin
  Mask:=(Mask shl 1) or 1;
 end;
 Map:=nil;
 SetLength(Map,2+((TpvSizeInt(Mask)+1)*2));
 Map[0]:=Mask;
 fNextPress.Keys:=Copy(fNextPress.Keys,0,Count);
 SetLength(fNextPress.Keys,Count+aPlan.CountPages);
 for Index:=0 to Count-1 do begin
  Slot:=Bucket(fNextPress.Keys[Index]);
  Map[Slot]:=fNextPress.Keys[Index];
  Map[Slot+1]:=Index+1;
 end;
 for Index:=0 to aPlan.CountPages-1 do begin
  Item:=@fStagingBytes[aBatch^.PageListOffset+(Index*SizeOf(TPageListItem))];
  Slot:=Bucket(Item^.Key);
  if Map[Slot+1]=0 then begin
   Item^.Flags:=Item^.Flags or 2;
   fNextPress.Keys[Count]:=Item^.Key;
   inc(Count);
   Map[Slot]:=Item^.Key;
   Map[Slot+1]:=Count;
  end;
  Item^.SnapshotIndex:=Map[Slot+1]-1;
 end;
 SetLength(fNextPress.Keys,Count);
 fCountSnapshots:=Count;
 fBatchMaxSnapshotIndex:=Count-1;
 aBatch^.PressMapOffset:=Stage(Map[0],length(Map)*SizeOf(TpvUInt32));
 // Keep the last confirmed picture immutable until the whole batch succeeds. On a player switch
 // or after a GPU rebuild, restore the selected picture before computing the new targets.
 fNextPress.Pages:=nil;
 SetLength(fNextPress.Pages,Count);
 if (OldCount>0) and not (fPressResident and (fResidentPlayer=fNextPress.Player)) then begin
  aBatch^.PressInputSize:=OldCount*SizeOf(TVolumePressPage);
  Move(fPlanet.fVolumeGestures[fPlanet.fVolumePlayerIndex].Pages[0],fNextPress.Pages[0],aBatch^.PressInputSize);
 end;
 aBatch^.PressOffset:=Stage(fNextPress.Pages[0],Count*SizeOf(TVolumePressPage));
end;

// The same staging allocation carries the inputs and the provisional result. The columns are
// unique within the stroke. If validation or publication fails, RestoreVolumeBatchGesture
// discards their edits. The pictures are only published by TakeVolumeBatchEvent.
procedure TpvScene3DPlanet.TVolumeUpdate.ReadGesture(const aPointer:Pointer);
var Batch:PBatchStroke;
    Index,Item:TpvSizeInt;
    Column:PColumnListItem;
    Keep:TpvScene3DPlanetVolumeStrokes.PFlattenColumn;
begin
 for Index:=0 to fCountBatchStrokes-1 do begin
  Batch:=@fBatchStrokes[Index];
  if Batch^.FlattenOffset>=0 then begin
   Column:=Pointer(TpvPtrUInt(aPointer)+TpvPtrUInt(Batch^.ColumnListOffset));
   Keep:=Pointer(TpvPtrUInt(aPointer)+TpvPtrUInt(Batch^.FlattenOffset));
   for Item:=0 to Batch^.CountColumns-1 do begin
    if Keep^.StrokeID<>0 then begin
     fPlanet.fVolumeStrokes.SetFlattenColumn(Column^.ColumnX,Column^.ColumnY,Keep^);
    end;
    inc(Column);
    inc(Keep);
   end;
  end;
  if Batch^.PressOffset>=0 then begin
   Move(Pointer(TpvPtrUInt(aPointer)+TpvPtrUInt(Batch^.PressOffset))^,fNextPress.Pages[0],length(fNextPress.Pages)*SizeOf(TVolumePressPage));
  end;
 end;
end;

// One revision contains the undo and the explicit ends of every press that was open before it.
procedure TpvScene3DPlanet.CommitVolumeUndo(const aOperation:TpvScene3DPlanetVolumeOperation;const aOpen:TVolumePlayerGestures);
var Event:TpvScene3DPlanetVolumeEvent;
    Index:TpvSizeInt;

 procedure NoteEnd(const aPlayer,aSerial:TpvUInt64);
 begin
  Event.Kind:=TpvScene3DPlanetVolumeEventKind.GestureEnd;
  Event.Legacy:=false;
  Event.JournalID:=0;
  Event.Gesture.Player:=aPlayer;
  Event.Gesture.Serial:=aSerial;
  fVolumeHistory.AddEvent(Event);
 end;

begin
 FillChar(Event,SizeOf(Event),#0);
 Event.Kind:=TpvScene3DPlanetVolumeEventKind.Undo;
 Event.Request:=aOperation.Request;
 Event.Gesture:=aOperation.Gesture;
 Event.JournalID:=aOperation.JournalID;
 //Event.Legacy:=aOperation.Legacy or not assigned(fVolumeHistory.FindJournal(aOperation.JournalID,false));
 Event.Legacy:=aOperation.Legacy;
 fVolumeHistory.BeginCommit;
 try
  // A journal from before the history may have no record in it.
  if assigned(fVolumeHistory.FindJournal(Event.JournalID,Event.Legacy)) then begin
   fVolumeHistory.AddEvent(Event);
  end;
  for Index:=0 to length(aOpen)-1 do begin
   if aOpen[Index].FlattenOpen then begin
    NoteEnd(aOpen[Index].Player,aOpen[Index].FlattenSerial);
   end;
   if aOpen[Index].SmoothOpen and
      ((not aOpen[Index].FlattenOpen) or (aOpen[Index].SmoothSerial<>aOpen[Index].FlattenSerial)) then begin
    NoteEnd(aOpen[Index].Player,aOpen[Index].SmoothSerial);
   end;
  end;
  fVolumeHistory.CommitRevision;
 except
  fVolumeHistory.AbortCommit;
  raise;
 end;
end;

// Keep the committed pictures alive across replay. The working tables start empty and can be
// discarded as a whole if an event fails. The GPU cache is then reloaded on the next press.
function TpvScene3DPlanet.ExecuteVolumeUndo(const aOperation:TpvScene3DPlanetVolumeOperation;out aMissingPages:TpvSizeInt):TpvScene3DPlanetVolumeOperationState;
var Saved:TpvScene3DPlanetVolumeStrokes.TGestureStates;
    Open:TVolumePlayerGestures;
    Success:Boolean;
begin
 Open:=Copy(fVolumeGestures,0,length(fVolumeGestures));
 fVolumeStrokes.SaveAllGestures(Saved);
 Success:=false;
 fVolumeGestureRollback:=true;
 try
  result:=ReplayVolumeUndo(aOperation,Open,aMissingPages);
  Success:=result=TpvScene3DPlanetVolumeOperationState.Done;
 finally
  fVolumeGestureRollback:=false;
  if Success then begin
   fVolumeStrokes.FreeAllGestures(Saved);
  end else begin
   fVolumeStrokes.RestoreAllGestures(Saved);
   fVolumeGestures:=Open;
   if assigned(fVolumeUpdate) then begin
    fVolumeUpdate.fPressResident:=false;
   end;
  end;
 end;
end;

function TpvScene3DPlanet.ExecuteVolumeTransaction(const aOperation:TpvScene3DPlanetVolumeOperation;out aMissingPages:TpvSizeInt):TpvScene3DPlanetVolumeOperationState;
var Saved:TpvScene3DPlanetVolumeStrokes.TGestureStates;
    Open:TVolumePlayerGestures;
    PlayerIndex:TpvSizeInt;
    Success:Boolean;
begin
 PlayerIndex:=fVolumePlayerIndex;
 Open:=Copy(fVolumeGestures,0,length(fVolumeGestures));
 fVolumeStrokes.SaveAllGestures(Saved);
 Success:=false;
 fVolumeGestureRollback:=true;
 try
  result:=RunVolumeTransaction(aOperation,aMissingPages);
  Success:=result=TpvScene3DPlanetVolumeOperationState.Done;
 finally
  fVolumeGestureRollback:=false;
  if Success then begin
   fVolumeStrokes.FreeAllGestures(Saved);
  end else begin
   fVolumeStrokes.RestoreAllGestures(Saved);
   fVolumeGestures:=Open;
   fVolumePlayerIndex:=PlayerIndex;
   fVolumeUpdate.fPressResident:=false;
  end;
 end;
end;
