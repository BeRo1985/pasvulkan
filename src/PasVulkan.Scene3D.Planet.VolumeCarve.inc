// The subdivisions are part of the brush, computed only once for both the CPU and the GPU.
// The ring and the body of a spiral are its column radius and the rise of all its steps.
function VCFormLayout(const aForm:TpvScene3DPlanetVolumeForm;const aSize:TVCVector;const aSteps:TpvInt32):TVCFormLayout;
var Top,Width,Battlement:TpvInt32;
begin
 FillChar(result,SizeOf(TVCFormLayout),#0);
 result.Body:=aSize.y;
 case aForm of
  TpvScene3DPlanetVolumeForm.Stairs:begin
   result.Count:=Max(aSteps,1);
  end;
  TpvScene3DPlanetVolumeForm.Tower:begin
   Top:=VCMulDiv(aSize.x,3,4);
   result.Ring:=Min(Max(VCMulDiv(Top,7,20),250000),Min(1000000,VCMulDiv(Top,1,2)));
   Battlement:=Min(Max(VCMulDiv(result.Ring,6,5),300000),700000);
   if (aSize.y>=(Battlement+800000)) and (Top>=300000) then begin
    result.Body:=aSize.y-Battlement;
    result.Count:=aSteps;
    if result.Count<=0 then begin
     Width:=Min(Max(VCMulDiv(result.Ring,7,5),350000),1200000);
     result.Count:=TpvVolumeArithmetic.DivRound(TpvInt64((2*Top)-result.Ring)*314159265,
                                                TpvInt64(Width)*200000000);
    end;
    result.Count:=Min(Max(result.Count,3),TpvScene3DPlanetVolumeStrokes.FormMaximumPieces-
                                           TpvScene3DPlanetVolumeStrokes.FormTowerSlices);
   end;
  end;
  TpvScene3DPlanetVolumeForm.Wall:begin
   Battlement:=Min(Max(VCMulDiv(aSize.z,12,5),300000),700000);
   if aSize.y>=(Battlement+800000) then begin
    result.Body:=aSize.y-Battlement;
    result.Count:=aSteps;
    if result.Count<=0 then begin
     Width:=Min(Max(aSize.z*2,500000),1200000);
     result.Count:=TpvVolumeArithmetic.DivRound((2*aSize.x)+Width,2*Width);
    end;
    result.Count:=Min(Max(result.Count,1),Min(TpvScene3DPlanetVolumeStrokes.FormMaximumPieces-1,
                                               Max(1,((2*aSize.x)+300000) div 600000)));
   end;
  end;
  TpvScene3DPlanetVolumeForm.Spiral:begin
   result.Body:=Max(aSize.y-500000,300000);
   result.Ring:=Min(Max(VCMulDiv(aSize.x,9,50),250000),600000);
   result.Count:=aSteps;
   if result.Count<=0 then begin
    result.Count:=TpvVolumeArithmetic.DivRound(result.Body,300000);
   end;
   result.Count:=Min(Max(result.Count,3),TpvScene3DPlanetVolumeStrokes.FormMaximumPieces-1);
   result.Turn:=Max(TpvInt32(8),TpvInt32(TpvVolumeArithmetic.DivRound(TpvInt64(aSize.x+result.Ring)*314159265,
                                                                    TpvInt64(550000)*100000000)));
  end;
  else begin
  end;
 end;
end;

// The shape and field decisions use micrometers. Only the outer search window and the lateral rejection of
// whole columns of a way use floating point, with room for projection and rounding on the integer grid.
procedure TpvScene3DPlanetVolumeStrokes.ApplyCarveFill(const aStroke:TpvScene3DPlanetVolumeStroke);
const One=TpvInt32(1) shl 30;
      Margin=1000;
var Columns:TColumns;
    ColumnIndex:TpvSizeInt;
    Center,Closest:TpvVector3D;
    Reach,HalfLength:TpvDouble;
    Build,Capsule,Changes:Boolean;
    HullCenter,Direction,Perpendicular:TVCVector;
    ColumnX,ColumnY,FirstLevel,LastLevel,Level,Along,Extent,HullRadius,Band,LowRadius,HighRadius,Index:TpvInt32;
    FieldFirst,FieldLast:TpvInt32;
    FormMinimum,FormMaximum:TVCVector;
    Value,Stored,MaskDistance,MaskCoverage,Radius,Height,Plain,Old,Wanted:TpvInt32;
    Remaining,LowNumerator,HighNumerator:TpvInt64;
    Before,After:TpvScene3DPlanetVolumeData.TSample;

 // atan2(z,x) as a fraction of a turn in Q30. Reduce the octant once more at slope 1/2, so the omitted
 // term of the odd atan series is at most (1/2)^27/27 radians. The origin belongs to the first sector.
 function AngleOf(const aX,aZ:TpvInt32):TpvInt32;
 var Small,Large,t,Square,Polynomial,i:TpvInt32;
     Reduced:Boolean;
 begin
  Small:=Min(abs(aX),abs(aZ));
  Large:=Max(abs(aX),abs(aZ));
  if Large=0 then begin
   result:=0;
   exit;
  end;
  Reduced:=(Small*2)>Large;
  if Reduced then begin
   t:=VCMulDiv(Large-Small,One,Large+Small);
  end else begin
   t:=VCMulDiv(Small,One,Large);
  end;
  Square:=VCMulDiv(t,t,One);
  Polynomial:=0;
  for i:=12 downto 0 do begin
   Polynomial:=((One+i) div ((2*i)+1))-VCMulDiv(Polynomial,Square,One);
  end;
  result:=VCMulDiv(VCMulDiv(Polynomial,t,One),170891319,One);
  if Reduced then begin
   result:=(One shr 3)-result;
  end;
  if abs(aZ)>abs(aX) then begin
   result:=(One shr 2)-result;
  end;
  if aX<0 then begin
   result:=(One shr 1)-result;
  end;
  if (aZ<0) and (result<>0) then begin
   result:=One-result;
  end;
 end;

 // Split the full turn before rounding. A shared sector boundary never belongs to both sectors.
 procedure Sector(const aPlace:TVCVector;const aCount,aRadius:TpvInt32;out aIndex,aArc:TpvInt32);
 var Product:TpvInt64;
     Fraction:TpvInt32;
 begin
  Product:=TpvInt64(AngleOf(aPlace.x,aPlace.z))*aCount;
  aIndex:=Product shr 30;
  Fraction:=Product and (One-1);
  Fraction:=(Min(Fraction,One-Fraction)+(aCount shr 1)) div aCount;
  aArc:=VCMulDiv(Max(aRadius,100000),VCMulDiv(Fraction,1686629713,One shr 2),One);
 end;

 // Partitions of a length, rounded at the boundary, so the last boundary is always the full length.
 function Part(const aLength,aIndex,aCount:TpvInt32):TpvInt32;
 begin
  result:=VCMulDiv(aLength,aIndex,aCount);
 end;

 function FormValue(const aPlace:TVCVector):TpvInt32;
 var Size:TVCVector;
     Layout:TVCFormLayout;
     Side,Width,Depth,r,Top,Body,Outer,Arc,Count,i,x,y,Left,Right,Low,High,Slab,Merlon:TpvInt32;
 begin
  Size:=fVC.FormSize;
  Layout:=fVC.FormLayout;
  Count:=Layout.Count;
  Body:=Layout.Body;
  Width:=Size.x-abs(aPlace.x);
  Depth:=Size.z-abs(aPlace.z);
  Side:=Size.x-Max(abs(aPlace.x),abs(aPlace.z));
  case aStroke.Form of
   TpvScene3DPlanetVolumeForm.Cube:begin
    result:=Min(Side,Min(aPlace.y+((Size.x+1) div 2),(Size.x*2)-aPlace.y));
   end;
   TpvScene3DPlanetVolumeForm.Pyramid:begin
    // The sloping side has normal (5,4) / sqrt(41).
    result:=Min(Min(Side,aPlace.y+((Size.x+1) div 2)),VCMulDiv((5*Side)-(4*aPlace.y),167690300,One));
   end;
   TpvScene3DPlanetVolumeForm.Block:begin
    result:=Min(Min(Width,Depth),Min(aPlace.y,Size.y-aPlace.y));
   end;
   TpvScene3DPlanetVolumeForm.Cylinder:begin
    result:=Min(Size.x-VCLength(VCVector(aPlace.x,0,aPlace.z)),Min(aPlace.y,Size.y-aPlace.y));
   end;
   TpvScene3DPlanetVolumeForm.Stairs:begin
    // The horizontal distance decreases with the step number, the vertical one increases. Only their
    // crossing and its predecessor can maximize the smaller distance.
    x:=aPlace.x+Size.x;
    y:=aPlace.y-500000;
    Low:=0;
    High:=Count-1;
    if Size.y<500000 then begin
     High:=0;
    end;
    result:=-2147483647;
    repeat
     i:=Low+((High-Low) shr 1);
     Left:=x-Part(Size.x*2,i,Count);
     Right:=Part(Size.y-500000,i+1,Count)-y;
     result:=Max(result,Min(Left,Right));
     if Low>=High then begin
      break;
     end;
     if Left>Right then begin
      Low:=i+1;
     end else begin
      High:=i;
     end;
    until false;
    result:=Min(Min(result,Width),Min(Depth,aPlace.y));
   end;
   TpvScene3DPlanetVolumeForm.Tower:begin
    r:=VCLength(VCVector(aPlace.x,0,aPlace.z));
    Top:=((3*Size.x)+2) div 4;
    Outer:=Size.x-VCMulDiv(Size.x-Top,Min(Max(aPlace.y,0),Max(Body,100000)),Max(Body,100000));
    result:=Min(Outer-r,Min(aPlace.y,Body-aPlace.y));
    if Count>0 then begin
     Sector(aPlace,2*Count,r,i,Arc);
     if (i and 1)<>0 then begin
      Arc:=-Arc;
     end;
     Merlon:=Min(Min(Min(Top-r,r-(Top-Layout.Ring)),Arc),Min(aPlace.y,Size.y-aPlace.y));
     result:=Max(result,Merlon);
    end;
   end;
   TpvScene3DPlanetVolumeForm.Wall:begin
    result:=Min(Min(Width,Depth),Min(aPlace.y,Body-aPlace.y));
    if Count>0 then begin
     x:=aPlace.x+Size.x;
     Low:=Min(Max(VCMulDiv(x,(2*Count)-1,Max(Size.x*4,1)),0),Count-1);
     for i:=Max(0,Low-1) to Low do begin
      Left:=Part(Size.x*2,i*2,(2*Count)-1);
      Right:=Part(Size.x*2,(i*2)+1,(2*Count)-1);
      Merlon:=Min(Min(Min(x-Left,Right-x),Depth),Min(aPlace.y,Size.y-aPlace.y));
      result:=Max(result,Merlon);
     end;
    end;
   end;
   TpvScene3DPlanetVolumeForm.Spiral:begin
    r:=VCLength(VCVector(aPlace.x,0,aPlace.z));
    result:=Min(Layout.Ring-r,Min(aPlace.y,Size.y-aPlace.y));
    Sector(aPlace,Layout.Turn,r,i,Arc);
    Slab:=Min(Max(Part(Body,3,Count*2),400000),600000);
    while i<Count do begin
     Top:=500000+Part(Body,i+1,Count);
     result:=Max(result,Min(Min(Min(Size.x-r,r-(Layout.Ring-100000)),Arc+30000),
                            Min(aPlace.y-Max(Top-Slab,0),Top-aPlace.y)));
     inc(i,Layout.Turn);
    end;
   end;
   else begin
    result:=Size.x-VCLength(aPlace);
   end;
  end;
 end;

 function ShapeValue(const aLevel:TpvInt32):TpvInt32;
 var Position,Offset,Place:TVCVector;
     Axial:TpvInt32;
 begin
  Position:=VCScale(Direction,VCLevel(aLevel),One);
  if Capsule then begin
   result:=fVC.Radius-VCWayDistance(aStroke,Position);
  end else begin
   Offset:=VCSub(Position,fVC.Position);
   if aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Bore then begin
    if fVC.Inner>0 then begin
     Axial:=VCDot(Offset,fVC.Normal,One);
     result:=Min(fVC.Radius-VCLength(VCSub(Offset,VCScale(fVC.Normal,Axial,One))),fVC.Inner-abs(Axial));
    end else begin
     result:=fVC.Radius-VCLength(Offset);
    end;
    if fVC.Value>0 then begin
     result:=Min(result,VCLevel(aLevel)-fVC.Value);
    end;
   end else begin
    Place:=VCVector(VCDot(Offset,fVC.AxisX,One),VCDot(Offset,fVC.AxisY,One),VCDot(Offset,fVC.AxisZ,One));
    result:=FormValue(Place);
   end;
  end;
  if aStroke.MaskBits<>0 then begin
   result:=Min(result,-MaskDistance);
  end;
 end;

 // The minimum of the signed distances to the faces also reaches the band along every axis at once.
 // Expand each half extent before taking the length, including the minimum height and column of a spiral.
 procedure ShapeHull;
 var Size,Half:TVCVector;
     Bottom,Top,Lift:TpvInt32;
 begin
  HullCenter:=fVC.Position;
  if aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Bore then begin
   HullRadius:=fVC.Radius+Band;
   if fVC.Inner>0 then begin
    HullRadius:=VCLength(VCVector(HullRadius,fVC.Inner+Band,0));
   end;
  end else begin
   Size:=fVC.FormSize;
   Bottom:=-Band;
   Top:=Size.y+Band;
   Half:=VCVector(Size.x+Band,0,Size.z+Band);
   case aStroke.Form of
    TpvScene3DPlanetVolumeForm.Dome:begin
     HullRadius:=Size.x+Band;
     exit;
    end;
    TpvScene3DPlanetVolumeForm.Cube,TpvScene3DPlanetVolumeForm.Pyramid:begin
     Bottom:=-((Size.x+1) div 2)-Band;
     Half.z:=Half.x;
     if aStroke.Form=TpvScene3DPlanetVolumeForm.Cube then begin
      Top:=(2*Size.x)+Band;
     end else begin
      Top:=VCMulDiv(Size.x,5,4)+(2*Band);
     end;
    end;
    TpvScene3DPlanetVolumeForm.Cylinder,TpvScene3DPlanetVolumeForm.Tower:begin
     Half.z:=0;
    end;
    TpvScene3DPlanetVolumeForm.Stairs:begin
     Top:=Max(Size.y,500000)+Band;
    end;
    TpvScene3DPlanetVolumeForm.Spiral:begin
     Half.x:=Max(Size.x,fVC.FormLayout.Ring)+Band;
     Half.z:=0;
     Top:=500000+fVC.FormLayout.Body+Band;
    end;
    else begin
    end;
   end;
   Lift:=(Top+Bottom) div 2;
   FormMinimum:=VCVector(-Half.x,Bottom,-Half.z);
   FormMaximum:=VCVector(Half.x,Top,Half.z);
   if Half.z=0 then begin
    // A circular cross section contributed its radius just once to the enclosing sphere.
    FormMinimum.z:=-Half.x;
    FormMaximum.z:=Half.x;
   end;
   HullCenter:=VCAdd(fVC.Position,VCScale(fVC.AxisY,Lift,One));
   Half.y:=Max(Top-Lift,Lift-Bottom);
   HullRadius:=VCLength(Half);
  end;
 end;

 // Intersect the column ray with one pair of faces in the same frame used by FormValue. In Q30 the
 // projection is linear in radius. Leave a millimeter for rounding the direction, position and dots.
 // Test the endpoints before dividing so even a nearly parallel ray gives bounded quotients.
 function ClipFormAxis(const aAxis:TVCVector;const aMinimum,aMaximum:TpvInt32):Boolean;
 var Slope,Origin,Low,High,Swap:TpvInt64;
 begin
  Slope:=VCDot(Direction,aAxis,One);
  Origin:=VCDot(fVC.Position,aAxis,One);
  Low:=(Origin+aMinimum-Margin)*One;
  High:=(Origin+aMaximum+Margin)*One;
  if Slope<0 then begin
   Slope:=-Slope;
   Swap:=Low;
   Low:=-High;
   High:=-Swap;
  end;
  result:=(Low<=(Slope*HighRadius)) and (High>=(Slope*LowRadius));
  if result and (Slope>0) then begin
   if Low>(Slope*LowRadius) then begin
    LowRadius:=Max(LowRadius,(Low div Slope)-1);
   end;
   if High<(Slope*HighRadius) then begin
    HighRadius:=Min(HighRadius,(High div Slope)+1);
   end;
  end;
 end;

 procedure LevelInterval;
 begin
  LowNumerator:=(LowRadius-fData.BottomMicrometers)*(fData.CountLevels-1);
  HighNumerator:=(HighRadius-fData.BottomMicrometers)*(fData.CountLevels-1);
  FirstLevel:=Max(TpvInt64(1),LowNumerator div fData.SpanMicrometers);
  LastLevel:=Min(TpvInt64(fData.CountLevels-2),(HighNumerator+fData.SpanMicrometers-1) div fData.SpanMicrometers);
 end;

begin
 Band:=fData.BandMicrometers;
 Capsule:=aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Dig,TpvScene3DPlanetVolumeStrokeKind.Fill];
 Build:=(aStroke.Kind in [TpvScene3DPlanetVolumeStrokeKind.Fill,TpvScene3DPlanetVolumeStrokeKind.Form]) or
        ((aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Bore) and ((aStroke.Flags and TpvScene3DPlanetVolumeStroke.FlagBuild)<>0));
 //if aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Form then begin
 // fVC.FormLayout:=VCFormLayout(aStroke.Form,fVC.FormSize,aStroke.FormSteps);
 //end;
 if Capsule then begin
  WayBounds(aStroke,Center,HalfLength);
  HullRadius:=fVC.Radius+Band+Margin;
  Reach:=HalfLength+(HullRadius*0.000001);
 end else begin
  ShapeHull;
  inc(HullRadius,Margin);
  Center:=TpvVector3D.Create(HullCenter.x,HullCenter.y,HullCenter.z)*0.000001;
  Reach:=HullRadius*0.000001;
 end;
 Columns:=CollectColumns(Center,Reach);
 for ColumnIndex:=0 to length(Columns)-1 do begin
  ColumnX:=Columns[ColumnIndex].ColumnX;
  ColumnY:=Columns[ColumnIndex].ColumnY;
  if Capsule and (WayRayDistance(aStroke,fData.ColumnDirection(ColumnX,ColumnY),Closest)>(HullRadius*0.000001)) then begin
   continue;
  end;
  Direction:=VCDirection(ColumnX,ColumnY);
  if Capsule then begin
   LowRadius:=VCDot(fVC.Previous,Direction,One);
   HighRadius:=LowRadius;
   for Index:=1 to WayCount(aStroke)-1 do begin
    Along:=VCDot(VCWayPlace(aStroke,Index),Direction,One);
    LowRadius:=Min(LowRadius,Along);
    HighRadius:=Max(HighRadius,Along);
   end;
   dec(LowRadius,HullRadius);
   inc(HighRadius,HullRadius);
  end else begin
   Along:=VCDot(HullCenter,Direction,One);
   Perpendicular:=VCSub(HullCenter,VCScale(Direction,Along,One));
   Remaining:=sqr(TpvInt64(HullRadius))-VCDot64(Perpendicular,Perpendicular);
   if Remaining<0 then begin
    continue;
   end;
   Extent:=TpvVolumeArithmetic.ISqrt64(TpvUInt64(Remaining));
   LowRadius:=Along-Extent;
   HighRadius:=Along+Extent;
  end;
  LevelInterval;
  if FirstLevel>LastLevel then begin
   continue;
  end;
  FieldFirst:=FirstLevel;
  FieldLast:=LastLevel;
  if (aStroke.Kind=TpvScene3DPlanetVolumeStrokeKind.Form) and (aStroke.Form<>TpvScene3DPlanetVolumeForm.Dome) then begin
   if not (ClipFormAxis(fVC.AxisZ,FormMinimum.z,FormMaximum.z) and
           ClipFormAxis(fVC.AxisX,FormMinimum.x,FormMaximum.x) and
           ClipFormAxis(fVC.AxisY,FormMinimum.y,FormMaximum.y)) then begin
    continue;
   end;
   LevelInterval;
   if FirstLevel>LastLevel then begin
    continue;
   end;
  end;
  if fPlanning then begin
   //PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false,true);
   PlanLevels(ColumnX,ColumnY,FirstLevel,LastLevel,false,TpvUInt32(FieldFirst) or (TpvUInt32(FieldLast) shl 16));
   continue;
  end;
  VCMask(aStroke,ColumnX,ColumnY,MaskDistance,MaskCoverage);
  //if ColumnUntouched(ColumnX,ColumnY,FirstLevel,LastLevel) then begin
  if ColumnUntouched(ColumnX,ColumnY,FieldFirst,FieldLast) then begin
   Changes:=false;
   for Level:=FirstLevel to LastLevel do begin
    Value:=ShapeValue(Level);
    if Value>(-Band) then begin
     Stored:=VCEncode(Min(Value,Band));
     Plain:=Min(Max(VCLevel(Level)-VCHeight(ColumnX,ColumnY,Level),-4000000),4000000);
     if Build then begin
      Plain:=-Plain;
     end;
     if (Stored*250)>(Plain-200000) then begin
      Changes:=true;
      break;
     end;
    end;
   end;
   if not Changes then begin
    continue;
   end;
  end;
  for Level:=FirstLevel to LastLevel do begin
   Value:=ShapeValue(Level);
   if Value<=(-Band) then begin
    continue;
   end;
   fData.GetSample(ColumnX,ColumnY,Level,Before);
   After:=Before;
   Stored:=VCEncode(Min(Value,Band));
   if Build then begin
    After.Fill:=Max(Before.Fill,Stored);
   end else begin
    After.Carve:=Max(Before.Carve,Stored);
    if Before.Fill<>TpvScene3DPlanetVolumeData.SampleNever then begin
     After.Fill:=Min(Before.Fill,VCEncode(Max(-Value,-Band)));
    end;
   end;
   if Before.Delta<>0 then begin
    Radius:=VCLevel(Level);
    Height:=VCHeight(ColumnX,ColumnY,Level);
    Old:=VCCompose(Radius,Height,Before);
    if Build then begin
     Wanted:=Min(Old,-Value);
    end else begin
     Wanted:=Max(Old,Value);
    end;
    After.Delta:=0;
    After.Delta:=VCEncode(Wanted-VCComposeRaw(Radius,Height,After));
   end;
   WriteSample(aStroke,ColumnX,ColumnY,Level,Before,After);
  end;
 end;
 FinishChanged;
end;
