// The references returned here are borrowed. A player switch exchanges ownership, a save
// makes independent copies of both the column tables and the pictures of the press.
procedure TpvScene3DPlanetVolumeStrokes.GetCurrentGesture(out aState:TGestureState);
begin
 aState.Player:=fGesturePlayer;
 aState.FlattenTable:=fFlattenTable;
 aState.FlattenColumns:=fFlattenColumns;
 aState.CountFlattenColumns:=fCountFlattenColumns;
 aState.WithSmooth:=true;
 aState.SmoothTable:=fSmoothTable;
 aState.SmoothColumns:=fSmoothColumns;
 aState.CountSmoothColumns:=fCountSmoothColumns;
end;

procedure TpvScene3DPlanetVolumeStrokes.ExchangeGesture(var aState:TGestureState);
var Previous:TGestureState;
begin
 GetCurrentGesture(Previous);
 fGesturePlayer:=aState.Player;
 fFlattenTable:=aState.FlattenTable;
 fFlattenColumns:=aState.FlattenColumns;
 fCountFlattenColumns:=aState.CountFlattenColumns;
 if aState.WithSmooth then begin
  fSmoothTable:=aState.SmoothTable;
  fSmoothColumns:=aState.SmoothColumns;
  fCountSmoothColumns:=aState.CountSmoothColumns;
 end else begin
  // A partial save restores only the flattenings of the already selected player.
  Previous.WithSmooth:=false;
  Previous.SmoothTable:=nil;
  Previous.SmoothColumns:=nil;
  Previous.CountSmoothColumns:=0;
 end;
 aState:=Previous;
end;

procedure TpvScene3DPlanetVolumeStrokes.SelectGesturePlayer(const aPlayer:TpvUInt64);
var Index:TpvSizeInt;
begin
 if fGesturePlayer=aPlayer then begin
  exit;
 end;
 Index:=0;
 while (Index<length(fOtherGestures)) and (fOtherGestures[Index].Player<>aPlayer) do begin
  inc(Index);
 end;
 if Index=length(fOtherGestures) then begin
  if (fCountFlattenColumns=0) and (fCountSmoothColumns=0) then begin
   // Two empty players can use the same empty tables in turn.
   fGesturePlayer:=aPlayer;
   exit;
  end;
  SetLength(fOtherGestures,Index+1);
  try
   fOtherGestures[Index].Player:=aPlayer;
   fOtherGestures[Index].FlattenTable:=TColumnTable.Create;
   fOtherGestures[Index].WithSmooth:=true;
   fOtherGestures[Index].SmoothTable:=TColumnTable.Create;
  except
   FreeGestureState(fOtherGestures[Index]);
   SetLength(fOtherGestures,Index);
   raise;
  end;
 end;
 ExchangeGesture(fOtherGestures[Index]);
 // Never keep a player just because it submitted a stroke without a gesture.
 if (fOtherGestures[Index].CountFlattenColumns=0) and (fOtherGestures[Index].CountSmoothColumns=0) then begin
  FreeGestureState(fOtherGestures[Index]);
  if Index<High(fOtherGestures) then begin
   fOtherGestures[Index]:=fOtherGestures[High(fOtherGestures)];
  end;
  SetLength(fOtherGestures,High(fOtherGestures));
 end;
end;

procedure TpvScene3DPlanetVolumeStrokes.EndGesture;
begin
 ForgetFlattenColumns;
 fSmoothTable.Clear;
 fSmoothColumns:=nil;
 fCountSmoothColumns:=0;
end;

procedure TpvScene3DPlanetVolumeStrokes.EndAllGestures;
begin
 EndGesture;
 FreeAllGestures(fOtherGestures);
 fGesturePlayer:=0;
end;

function TpvScene3DPlanetVolumeStrokes.GetFlattenColumn(const aX,aY:TpvInt32):TFlattenColumn;
var x,y,Index:TpvInt32;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,x,y);
 Index:=fFlattenTable.Find((TpvInt64(y)*fData.ColumnResolution)+x);
 if Index>=0 then begin
  result:=fFlattenColumns[Index];
 end else begin
  result.StrokeID:=0;
  result.FloorLevel:=-1;
 end;
end;

procedure TpvScene3DPlanetVolumeStrokes.SetFlattenColumn(const aX,aY:TpvInt32;const aColumn:TFlattenColumn);
var x,y,Index:TpvInt32;
    Key:TpvInt64;
begin
 TpvScene3DPlanetVolumeData.WrapColumn(aX,aY,fData.ColumnResolution,x,y);
 Key:=(TpvInt64(y)*fData.ColumnResolution)+x;
 Index:=fFlattenTable.Find(Key);
 if Index<0 then begin
  if aColumn.StrokeID=0 then begin
   exit;
  end;
  Index:=fCountFlattenColumns;
  if length(fFlattenColumns)<=Index then begin
   SetLength(fFlattenColumns,(Index*2)+16);
  end;
  fFlattenTable.Add(Key,Index);
  inc(fCountFlattenColumns);
 end;
 fFlattenColumns[Index]:=aColumn;
 if aColumn.StrokeID=0 then begin
  fFlattenColumns[Index].FloorLevel:=-1;
 end;
end;

procedure TpvScene3DPlanetVolumeStrokes.CopyGesture(const aSource:TGestureState;out aState:TGestureState;const aWithSmooth:Boolean);
var Index:TpvSizeInt;
begin
 aState.Player:=aSource.Player;
 aState.FlattenTable:=nil;
 aState.SmoothTable:=nil;
 aState.WithSmooth:=aWithSmooth;
 aState.CountSmoothColumns:=0;
 try
  aState.FlattenTable:=TColumnTable.Create;
  aState.FlattenTable.Assign(aSource.FlattenTable);
  aState.CountFlattenColumns:=aSource.CountFlattenColumns;
  aState.FlattenColumns:=Copy(aSource.FlattenColumns,0,aSource.CountFlattenColumns);
  if aWithSmooth then begin
   aState.SmoothTable:=TColumnTable.Create;
   aState.SmoothTable.Assign(aSource.SmoothTable);
   aState.CountSmoothColumns:=aSource.CountSmoothColumns;
   SetLength(aState.SmoothColumns,aSource.CountSmoothColumns);
   for Index:=0 to aSource.CountSmoothColumns-1 do begin
    aState.SmoothColumns[Index].Before:=Copy(aSource.SmoothColumns[Index].Before,0,length(aSource.SmoothColumns[Index].Before));
    aState.SmoothColumns[Index].Target:=Copy(aSource.SmoothColumns[Index].Target,0,length(aSource.SmoothColumns[Index].Target));
   end;
  end;
 except
  FreeGestureState(aState);
  raise;
 end;
end;

procedure TpvScene3DPlanetVolumeStrokes.SaveGestureState(out aState:TGestureState;const aWithSmooth:Boolean);
var Current:TGestureState;
begin
 GetCurrentGesture(Current);
 CopyGesture(Current,aState,aWithSmooth);
end;

procedure TpvScene3DPlanetVolumeStrokes.RestoreGestureState(var aState:TGestureState);
begin
 if assigned(aState.FlattenTable) then begin
  SelectGesturePlayer(aState.Player);
  ExchangeGesture(aState);
 end;
 FreeGestureState(aState);
end;

procedure TpvScene3DPlanetVolumeStrokes.FreeGestureState(var aState:TGestureState);
begin
 FreeAndNil(aState.FlattenTable);
 FreeAndNil(aState.SmoothTable);
 aState.FlattenColumns:=nil;
 aState.SmoothColumns:=nil;
 aState.CountFlattenColumns:=0;
 aState.CountSmoothColumns:=0;
 aState.WithSmooth:=false;
 aState.Player:=0;
end;

procedure TpvScene3DPlanetVolumeStrokes.SaveAllGestures(out aStates:TGestureStates);
var Index:TpvSizeInt;
begin
 aStates:=nil;
 SetLength(aStates,length(fOtherGestures)+1);
 try
  SaveGestureState(aStates[0],true);
  for Index:=0 to length(fOtherGestures)-1 do begin
   CopyGesture(fOtherGestures[Index],aStates[Index+1],true);
  end;
 except
  FreeAllGestures(aStates);
  raise;
 end;
end;

procedure TpvScene3DPlanetVolumeStrokes.RestoreAllGestures(var aStates:TGestureStates);
begin
 if length(aStates)>0 then begin
  FreeAllGestures(fOtherGestures);
  ExchangeGesture(aStates[0]);
  FreeGestureState(aStates[0]);
  if length(aStates)>1 then begin
   aStates[0]:=aStates[High(aStates)];
  end;
  SetLength(aStates,High(aStates));
  fOtherGestures:=aStates;
  aStates:=nil;
 end;
end;

procedure TpvScene3DPlanetVolumeStrokes.FreeAllGestures(var aStates:TGestureStates);
var Index:TpvSizeInt;
begin
 for Index:=0 to length(aStates)-1 do begin
  FreeGestureState(aStates[Index]);
 end;
 aStates:=nil;
end;
