// A live snapshot may carry a prefix before the ordinary volume and history. No slot numbers,
// device addresses or hash table layouts cross this boundary. All fields are fixed width.
const VolumeGestureSignature=TpvUInt32($54534756); // VGST
      VolumeGestureVersion=1;
      VolumeGestureFlatten=1;
      VolumeGestureSmooth=2;

type TVolumeGestureHeader=packed record
      Signature,Version:TpvUInt32;
      Revision,AnswerNumber:TpvUInt64;
      Count:TpvUInt32;
     end;
     TVolumeGesturePlayer=packed record
      Player,FlattenSerial,SmoothSerial:TpvUInt64;
      Flags,CountColumns,CountPages:TpvUInt32;
     end;
     TVolumeGestureColumn=packed record
      Key:TpvInt64;
      StrokeID:TpvUInt32;
      FloorLevel:TpvInt32;
     end;

// Save only confirmed state. Taking a copy leaves the selected player and the resident press alone.
procedure TpvScene3DPlanet.WriteVolumeGestures(const aStream:TStream;const aMark:TpvScene3DPlanetVolumeHistory.TRevisionMark);
type TStrokes=TpvScene3DPlanetVolumeStrokes;
var Header:TVolumeGestureHeader;
    Player:TVolumeGesturePlayer;
    Column:TVolumeGestureColumn;
    States:TStrokes.TGestureStates;
    Keys:TStrokes.TColumnKeys;
    Index,State,Item:TpvSizeInt;
    Hash:TpvHashXXHash64;
    CheckSum:TpvUInt64;

 procedure Put(const aValue;const aSize:TpvInt32);
 begin
  Hash.Update(@aValue,aSize);
  aStream.WriteBuffer(aValue,aSize);
 end;

begin
 if length(fVolumeGestures)=0 then begin
  exit;
 end;
 Header.Signature:=VolumeGestureSignature;
 Header.Version:=VolumeGestureVersion;
 Header.Revision:=aMark.Revision;
 Header.AnswerNumber:=aMark.AnswerNumber;
 Header.Count:=0;
 for Index:=0 to length(fVolumeGestures)-1 do begin
  if fVolumeGestures[Index].FlattenOpen or fVolumeGestures[Index].SmoothOpen then begin
   inc(Header.Count);
  end;
 end;
 Hash:=TpvHashXXHash64.Create;
 States:=nil;
 try
  Put(Header,SizeOf(Header));
  fVolumeStrokes.SaveAllGestures(States);
  for Index:=0 to length(fVolumeGestures)-1 do begin
   if not (fVolumeGestures[Index].FlattenOpen or fVolumeGestures[Index].SmoothOpen) then begin
    continue;
   end;
   Player:=Default(TVolumeGesturePlayer);
   Player.Player:=fVolumeGestures[Index].Player;
   State:=0;
   if fVolumeGestures[Index].FlattenOpen then begin
    Player.Flags:=VolumeGestureFlatten;
    Player.FlattenSerial:=fVolumeGestures[Index].FlattenSerial;
    while (State<length(States)) and (States[State].Player<>Player.Player) do begin
     inc(State);
    end;
    // An open press can have no columns yet.
    if State<length(States) then begin
     Player.CountColumns:=States[State].CountFlattenColumns;
    end;
   end;
   if fVolumeGestures[Index].SmoothOpen then begin
    Player.Flags:=Player.Flags or VolumeGestureSmooth;
    Player.SmoothSerial:=fVolumeGestures[Index].SmoothSerial;
    Player.CountPages:=length(fVolumeGestures[Index].Keys);
    if length(fVolumeGestures[Index].Pages)<>Player.CountPages then begin
     raise EpvScene3DPlanetVolumeInvariant.Create('Incomplete volume smoothing picture');
    end;
   end;
   Put(Player,SizeOf(Player));
   if Player.CountColumns>0 then begin
    Keys:=States[State].FlattenTable.KeysByIndex;
    for Item:=0 to TpvSizeInt(Player.CountColumns)-1 do begin
     Column.Key:=Keys[Item];
     Column.StrokeID:=States[State].FlattenColumns[Item].StrokeID;
     Column.FloorLevel:=States[State].FlattenColumns[Item].FloorLevel;
     Put(Column,SizeOf(Column));
    end;
   end;
   for Item:=0 to TpvSizeInt(Player.CountPages)-1 do begin
    Put(fVolumeGestures[Index].Keys[Item],SizeOf(TpvUInt32));
    Put(fVolumeGestures[Index].Pages[Item],SizeOf(TVolumePressPage));
   end;
  end;
  CheckSum:=Hash.Final;
  aStream.WriteBuffer(CheckSum,SizeOf(CheckSum));
 finally
  fVolumeStrokes.FreeAllGestures(States);
  Hash.Free;
 end;
end;

// Build detached tables. The caller adopts them only after the history and its mark have been
// checked, and releases even a partially read set on failure.
function TpvScene3DPlanet.ReadVolumeGestures(const aStream:TStream;out aMark:TpvScene3DPlanetVolumeHistory.TRevisionMark;
                                           out aPlayers:TVolumePlayerGestures;out aStates:TpvScene3DPlanetVolumeStrokes.TGestureStates):Boolean;
type TStrokes=TpvScene3DPlanetVolumeStrokes;
     TPlayerMap=TpvHashMap<TpvUInt64,TpvSizeInt>;
const Samples=TpvScene3DPlanetVolumeData.PageSamples;
      SmoothLimit=600000;
var Header:TVolumeGestureHeader;
    Player:TVolumeGesturePlayer;
    Column:TVolumeGestureColumn;
    Hash:TpvHashXXHash64;
    CheckSum:TpvUInt64;
    Players:TPlayerMap;
    Index,Item,Sample:TpvSizeInt;
    X,Y,Z,Value:TpvInt32;
    Key:TpvUInt32;
    Bytes,Limit:TpvInt64;

 procedure Invalid;
 begin
  raise EpvScene3DPlanetVolumeHistory.Create('Invalid volume gesture snapshot');
 end;

 procedure Get(var aValue;const aSize:TpvInt32);
 begin
  if (Limit-aStream.Position)<aSize then begin
   Invalid;
  end;
  aStream.ReadBuffer(aValue,aSize);
  Hash.Update(@aValue,aSize);
 end;

begin
 result:=false;
 aPlayers:=nil;
 aStates:=nil;
 aMark:=Default(TpvScene3DPlanetVolumeHistory.TRevisionMark);
 Limit:=aStream.Size-SizeOf(CheckSum);
 if aStream.Size<SizeOf(Header.Signature) then begin
  Invalid;
 end;
 aStream.ReadBuffer(Header.Signature,SizeOf(Header.Signature));
 aStream.Seek(0,soBeginning);
 if Header.Signature<>VolumeGestureSignature then begin
  exit;
 end;
 Players:=nil;
 Hash:=TpvHashXXHash64.Create;
 try
  Get(Header,SizeOf(Header));
  if (Header.Version<>VolumeGestureVersion) or
     (Header.Count>(High(TpvSizeInt) div SizeOf(TStrokes.TGestureState))) or
     ((TpvInt64(Header.Count)*SizeOf(Player))>(Limit-aStream.Position)) then begin
   Invalid;
  end;
  aMark.Revision:=Header.Revision;
  aMark.AnswerNumber:=Header.AnswerNumber;
  Players:=TPlayerMap.Create(-1);
  SetLength(aPlayers,Header.Count);
  SetLength(aStates,Header.Count);
  for Index:=0 to length(aPlayers)-1 do begin
   Get(Player,SizeOf(Player));
   Bytes:=(TpvInt64(Player.CountColumns)*SizeOf(Column))+
          (TpvInt64(Player.CountPages)*(SizeOf(Key)+SizeOf(TVolumePressPage)));
   if (Players[Player.Player]>=0) or (Player.Flags=0) or
      ((Player.Flags and not (VolumeGestureFlatten or VolumeGestureSmooth))<>0) or
      (((Player.Flags and VolumeGestureFlatten)=0) and ((Player.CountColumns<>0) or (Player.FlattenSerial<>0))) or
      (((Player.Flags and VolumeGestureSmooth)=0) and ((Player.CountPages<>0) or (Player.SmoothSerial<>0))) or
      (Player.CountColumns>(TpvInt64(fVolume.ColumnResolution)*fVolume.ColumnResolution)) or
      (Player.CountPages>(TpvInt64(fVolume.PagesPerAxis)*fVolume.PagesPerAxis*fVolume.PageLayers)) or
      (Player.CountPages>((High(TpvSizeInt) div 4) div SizeOf(TVolumePressPage))) or
      (Bytes>(Limit-aStream.Position)) then begin
    Invalid;
   end;
   Players[Player.Player]:=Index;
   aPlayers[Index].Player:=Player.Player;
   aPlayers[Index].FlattenOpen:=(Player.Flags and VolumeGestureFlatten)<>0;
   aPlayers[Index].SmoothOpen:=(Player.Flags and VolumeGestureSmooth)<>0;
   aPlayers[Index].FlattenSerial:=Player.FlattenSerial;
   aPlayers[Index].SmoothSerial:=Player.SmoothSerial;
   aStates[Index].Player:=Player.Player;
   aStates[Index].FlattenTable:=TStrokes.TColumnTable.Create;
   aStates[Index].SmoothTable:=TStrokes.TColumnTable.Create;
   aStates[Index].WithSmooth:=true;
   aStates[Index].CountFlattenColumns:=Player.CountColumns;
   SetLength(aStates[Index].FlattenColumns,Player.CountColumns);
   for Item:=0 to TpvSizeInt(Player.CountColumns)-1 do begin
    Get(Column,SizeOf(Column));
    if (Column.Key<0) or (Column.Key>=(TpvInt64(fVolume.ColumnResolution)*fVolume.ColumnResolution)) or
       (Column.StrokeID=0) or (Column.FloorLevel< -1) or (Column.FloorLevel>=fVolume.CountLevels) or
       (aStates[Index].FlattenTable.Find(Column.Key)>=0) then begin
     Invalid;
    end;
    aStates[Index].FlattenTable.Add(Column.Key,Item);
    aStates[Index].FlattenColumns[Item].StrokeID:=Column.StrokeID;
    aStates[Index].FlattenColumns[Item].FloorLevel:=Column.FloorLevel;
   end;
   SetLength(aPlayers[Index].Keys,Player.CountPages);
   SetLength(aPlayers[Index].Pages,Player.CountPages);
   for Item:=0 to TpvSizeInt(Player.CountPages)-1 do begin
    Get(Key,SizeOf(Key));
    fVolume.KeyToPage(Key,X,Y,Z);
    if (X>=fVolume.PagesPerAxis) or (Y>=fVolume.PagesPerAxis) or (Z>=fVolume.PageLayers) or
       (aStates[Index].SmoothTable.Find(Key)>=0) then begin
     Invalid;
    end;
    aStates[Index].SmoothTable.Add(Key,Item);
    aPlayers[Index].Keys[Item]:=Key;
    Get(aPlayers[Index].Pages[Item],SizeOf(TVolumePressPage));
    for Sample:=0 to (2*Samples)-1 do begin
     Value:=aPlayers[Index].Pages[Item][Sample];
     if ((Value< -SmoothLimit) or (Value>SmoothLimit)) and
        ((Sample<Samples) or (Value<>High(TpvInt32))) then begin
      Invalid;
     end;
    end;
   end;
   // This table only detected duplicate page keys. The confirmed picture lives in the player.
   aStates[Index].SmoothTable.Clear;
  end;
  aStream.ReadBuffer(CheckSum,SizeOf(CheckSum));
  if CheckSum<>Hash.Final then begin
   Invalid;
  end;
  result:=true;
 finally
  Players.Free;
  Hash.Free;
 end;
end;
