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
