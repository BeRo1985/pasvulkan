// Drive the real queue and CPU tools without a device. Exchange the smoothing images in the
// same logical page order as the device, so a continuation also has to survive a cold cache.
function TpvScene3DPlanet.ExecuteVolumeTestOperation(const aOperation:TpvScene3DPlanetVolumeOperation;out aMissingPages:TpvSizeInt):TpvScene3DPlanetVolumeOperationState;
type TStrokes=TpvScene3DPlanetVolumeStrokes;
     TTool=TpvScene3DPlanetVolumeStrokeKind;
const Samples=TpvScene3DPlanetVolumeData.PageSamples;
      Bytes=Samples*SizeOf(TpvInt32);
var Saved:TStrokes.TGestureState;
    Keys:TStrokes.TColumnKeys;
    Press:TVolumePlayerGesture;
    Event:TpvScene3DPlanetVolumeEvent;
    Index:TpvSizeInt;
begin
 if (aOperation.Kind<>TpvScene3DPlanetVolumeOperationKind.Stroke) or
    not (aOperation.Stroke.Kind in [TTool.Flatten,TTool.Smooth]) then begin
  result:=ExecuteVolumeOperation(aOperation,aMissingPages);
  exit;
 end;
 aMissingPages:=0;
 if not SelectVolumeGesture(aOperation.Gesture,aOperation.Stroke,false) then begin
  result:=RefuseVolumeOperation(aOperation,TpvScene3DPlanetVolumeRefusal.GestureEnded);
  exit;
 end;
 Press:=fVolumeGestures[fVolumePlayerIndex];
 if aOperation.Stroke.Kind=TTool.Smooth then begin
  fVolumeStrokes.SaveGestureState(Saved,true);
  try
   Saved.SmoothTable.Clear;
   Saved.CountSmoothColumns:=length(Press.Keys);
   SetLength(Saved.SmoothColumns,Saved.CountSmoothColumns);
   for Index:=0 to Saved.CountSmoothColumns-1 do begin
    Saved.SmoothTable.Add(Press.Keys[Index],Index);
    SetLength(Saved.SmoothColumns[Index].Before,Samples);
    SetLength(Saved.SmoothColumns[Index].Target,Samples);
    Move(Press.Pages[Index][0],Saved.SmoothColumns[Index].Before[0],Bytes);
    Move(Press.Pages[Index][Samples],Saved.SmoothColumns[Index].Target[0],Bytes);
   end;
   fVolumeStrokes.RestoreGestureState(Saved);
  finally
   fVolumeStrokes.FreeGestureState(Saved);
  end;
 end;
 if not fVolumeStrokes.Apply(aOperation.Stroke) then begin
  result:=TpvScene3DPlanetVolumeOperationState.Failed;
  exit;
 end;
 if aOperation.Stroke.Kind=TTool.Smooth then begin
  fVolumeStrokes.SaveGestureState(Saved,true);
  try
   Keys:=Saved.SmoothTable.KeysByIndex;
   SetLength(Press.Keys,length(Keys));
   SetLength(Press.Pages,length(Keys));
   for Index:=0 to length(Keys)-1 do begin
    Press.Keys[Index]:=Keys[Index];
    Move(Saved.SmoothColumns[Index].Before[0],Press.Pages[Index][0],Bytes);
    Move(Saved.SmoothColumns[Index].Target[0],Press.Pages[Index][Samples],Bytes);
   end;
   Press.SmoothOpen:=true;
   Press.SmoothSerial:=aOperation.Gesture.Serial;
  finally
   fVolumeStrokes.FreeGestureState(Saved);
  end;
 end else begin
  Press.FlattenOpen:=true;
  Press.FlattenSerial:=aOperation.Gesture.Serial;
 end;
 Event:=Default(TpvScene3DPlanetVolumeEvent);
 Event.Kind:=TpvScene3DPlanetVolumeEventKind.Stroke;
 Event.Request:=aOperation.Request;
 Event.Gesture:=aOperation.Gesture;
 Event.Stroke:=TStrokes.StrokeToCanonical(aOperation.Stroke);
 fVolumeHistory.BeginCommit;
 try
  fVolumeHistory.AddEvent(Event);
  fVolumeHistory.CommitRevision;
 except
  fVolumeHistory.AbortCommit;
  raise;
 end;
 fVolumeGestures[fVolumePlayerIndex]:=Press;
 result:=TpvScene3DPlanetVolumeOperationState.Done;
end;

// The batch is made without a device: only what TakeOverBatch reads of it is set, the page before it is its journal
// copy, the page read back is aReadback
function TpvScene3DPlanet.TakeOverVolumeTest(const aPageX,aPageY,aPageZ:TpvInt32;const aReadback:TpvScene3DPlanetVolumeData.TPage;const aFault:Boolean;
                                             out aChanges:TpvScene3DPlanetVolumeQueries.TColumnChanges;out aCountBatchChanges:TpvSizeInt;
                                             out aRaised:Boolean):Boolean;
var Update:TVolumeUpdate;
    Page:TpvScene3DPlanetVolumeData.PPage;
    Before,After:TpvScene3DPlanetVolumeData.TPage;
begin
 aChanges:=nil;
 aCountBatchChanges:=0;
 aRaised:=false;
 Page:=fVolume.FindPage(aPageX,aPageY,aPageZ);
 if not assigned(Page) then begin
  raise EpvScene3DPlanetVolume.Create('No stored page for the take-over test');
 end;
 Before:=Page^;
 After:=aReadback;
 fVolumeQueries.Synchronize(fVolume,false,0);
 // The changes noted before are not those of this batch
 fVolumeQueries.TakeColumnChanges(aChanges);
 aChanges:=nil;
 Update:=TVolumeUpdate(TVolumeUpdate.NewInstance);
 try
  Update.fData:=fVolume;
  Update.fPlanet:=self;
  SetLength(Update.fReadbackKeys,1);
  Update.fReadbackKeys[0]:=fVolume.PageKey(aPageX,aPageY,aPageZ);
  Update.fCountReadbackKeys:=1;
  Update.fCountJournalPages:=1;
  Update.fRecordChanges:=true;
  SetLength(Update.fBatchStrokes,1);
  Update.fCountBatchStrokes:=1;
  Update.fBatchStrokes[0].RecordChanges:=true;
  Update.fBatchStrokes[0].CountPages:=1;
  SetLength(Update.fBatchStrokes[0].Keys,1);
  Update.fBatchStrokes[0].Keys[0]:=Update.fReadbackKeys[0];
  if aFault then begin
   Update.fCountBatchOperations:=1;
   Update.fFaultInjection:=TVolumeFaultInjection.AfterFirstPage;
  end;
  try
   Update.TakeOverBatch(@After,@Before);
  except
   on EpvScene3DPlanetVolumeFault do begin
    aRaised:=true;
   end;
  end;
  aCountBatchChanges:=Update.fCountBatchChanges;
 finally
  Update.FreeInstance;
 end;
 result:=fVolumeQueries.TakeColumnChanges(aChanges);
end;

// As an undo without replay restores it: the samples of aSamples written back on the host (with the bases and exceptions
// of their page columns as they are now), the pages that say nothing more given up; the column changes the queries were
// told, false where they overflowed, and how far their revision went on
function TpvScene3DPlanet.RestoreVolumeTest(const aSamples:TpvScene3DPlanetVolumeData.TUndoSamples;
                                            out aChanges:TpvScene3DPlanetVolumeQueries.TColumnChanges;out aRevisions:TpvUInt64):Boolean;
var Update:TVolumeUpdate;
    Keys:TpvScene3DPlanetVolumeData.TPageKeys;
    Bases,Exceptions:TpvScene3DPlanetVolumeData.TColumnBases;
    Revision:TpvUInt64;
    Index:TpvSizeInt;
begin
 aChanges:=nil;
 fVolumeQueries.Synchronize(fVolume,false,0);
 Keys:=nil;
 SetLength(Keys,length(aSamples));
 for Index:=0 to length(aSamples)-1 do begin
  Keys[Index]:=aSamples[Index].Key;
 end;
 fVolume.CaptureColumnBases(Keys,length(Keys),Bases);
 fVolume.CaptureColumnExceptions(Bases,Exceptions);
 fVolumeQueries.TakeColumnChanges(aChanges);
 aChanges:=nil;
 Revision:=fVolumeQueries.Revision;
 Update:=TVolumeUpdate(TVolumeUpdate.NewInstance);
 try
  Update.fData:=fVolume;
  Update.fPlanet:=self;
  if Update.RestoreSamples(aSamples,length(aSamples),Bases,Exceptions)<0 then begin
   raise EpvScene3DPlanetVolume.Create('Samples of the restore test not written');
  end;
  fVolume.ReserveCompaction(length(Keys));
  fVolume.CompactPages(Keys,length(Keys));
 finally
  Update.FreeInstance;
 end;
 aRevisions:=fVolumeQueries.Revision-Revision;
 result:=fVolumeQueries.TakeColumnChanges(aChanges);
end;
