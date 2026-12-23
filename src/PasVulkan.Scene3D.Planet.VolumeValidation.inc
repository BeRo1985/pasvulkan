// The wire fields are wider than the brush packet. Check them before conversion, including
// intermediate results that are signed words in both the CPU walk and the compute passes.
// Without a grid this checks the portable limits. A planet also supplies its actual band,
// sample radii and number of texture layers before reserving work or restoring events.
class function TpvScene3DPlanetVolumeStrokes.ValidCanonical(const aStroke:TpvScene3DPlanetVolumeCanonicalStroke;
                                                           const aData:TpvScene3DPlanetVolumeData;const aShapeCount:TpvSizeInt):Boolean;
type TKind=TpvScene3DPlanetVolumeStrokeKind;
     TForm=TpvScene3DPlanetVolumeForm;
     TStroke=TpvScene3DPlanetVolumeStroke;
     TPoint=array[0..2] of TpvInt64;
const One=TpvInt64(1) shl 30;
      WordLimit=TpvInt64(High(TpvInt32));
      // Allow the same millimeter as the column and hull projections for rounding.
      Margin=1000;
      Limit=WordLimit-Margin;
      WallCell=150000;
var Kind:TKind;
    Flags:TpvUInt32;
    Index:TpvInt32;
    Minimum,Maximum,Center,Span:TPoint;
    Band,Top,MaxPosition,Width,Reach,Cells,Offset,Target:TpvInt64;

 function Fits(const aValue:TpvInt64):Boolean;
 begin
  // Test both ends before taking a magnitude, even for the most negative wire value.
  result:=(aValue>=-WordLimit) and (aValue<=WordLimit);
 end;

 // The sum of three squares of word magnitudes fits in an unsigned double word.
 function LengthBound(const aX,aY,aZ:TpvInt64):TpvInt64;
 var Square:TpvUInt64;
 begin
  if not (Fits(aX) and Fits(aY) and Fits(aZ)) then begin
   result:=WordLimit+1;
   exit;
  end;
  Square:=TpvUInt64(aX*aX)+TpvUInt64(aY*aY)+TpvUInt64(aZ*aZ);
  result:=TpvVolumeArithmetic.ISqrt64(Square);
  if TpvUInt64(result)*TpvUInt64(result)<Square then begin
   inc(result);
  end;
 end;

 function AddPlace(const aPlace:array of TpvInt64):Boolean;
 var Axis:TpvInt32;
 begin
  MaxPosition:=Max(MaxPosition,LengthBound(aPlace[0],aPlace[1],aPlace[2]));
  result:=MaxPosition<=Limit;
  if result then begin
   for Axis:=0 to 2 do begin
    Minimum[Axis]:=Min(Minimum[Axis],aPlace[Axis]);
    Maximum[Axis]:=Max(Maximum[Axis],aPlace[Axis]);
   end;
  end;
 end;

 function Dot(const aLeft,aRight:array of TpvInt32):TpvInt64;
 begin
  result:=(TpvInt64(aLeft[0])*aRight[0])+(TpvInt64(aLeft[1])*aRight[1])+(TpvInt64(aLeft[2])*aRight[2]);
 end;

 function Direction(const aAxis:array of TpvInt32;const aOptional:Boolean):Boolean;
 var Component:TpvInt32;
     Square:TpvInt64;
 begin
  for Component:=0 to 2 do begin
   if (aAxis[Component]<-One) or (aAxis[Component]>One) then begin
    result:=false;
    exit;
   end;
  end;
  // Each rounded component differs by at most half a unit. The Euclidean
  // error is less than one unit, hence at most 2*One+1 in the dot product.
  Square:=Dot(aAxis,aAxis);
  result:=(aOptional and (Square=0)) or (abs(Square-(One*One))<=((2*One)+1));
 end;

 function ValidForm:Boolean;
 var Form:TForm;
     X,Y,Z,HalfX,HalfZ,Bottom,Ceiling,Lift,HalfY,Hull:TpvInt64;
     Layout:TVCFormLayout;
 begin
  result:=false;
  if (aStroke.Form<Ord(Low(TForm))) or (aStroke.Form>Ord(High(TForm))) or
     (aStroke.FormSteps<0) or (aStroke.FormSteps>FormMaximumStraightSteps) or
     not Direction(aStroke.AxisX,false) or not Direction(aStroke.AxisY,false) or not Direction(aStroke.AxisZ,false) or
     (abs(Dot(aStroke.AxisX,aStroke.AxisY))>((2*One)+1)) or
     (abs(Dot(aStroke.AxisY,aStroke.AxisZ))>((2*One)+1)) or
     (abs(Dot(aStroke.AxisZ,aStroke.AxisX))>((2*One)+1)) then begin
   exit;
  end;
  Form:=TForm(aStroke.Form);
  X:=aStroke.FormSize[0];
  Y:=aStroke.FormSize[1];
  Z:=aStroke.FormSize[2];
  if (X<=0) or (Y<0) or (Z<0) or
     ((Y=0) and not (Form in [TForm.Dome,TForm.Cube,TForm.Pyramid])) or
     ((Z=0) and (Form in [TForm.Block,TForm.Wall,TForm.Stairs])) or
     (Max(X,Max(Y,Z))+Band>Limit) then begin
   exit;
  end;
  // Bound the products used in subdivision and in the signed distances before
  // calling the integer layout routine. Zero steps asks for the automatic layout.
  case Form of
   TForm.Wall:begin
    if ((4*X)>Limit) or ((2*Z)>Limit) or (aStroke.FormSteps>=FormMaximumPieces) then begin
     exit;
    end;
   end;
   TForm.Tower:begin
    if (((3*X)+2)>Limit) or (aStroke.FormSteps>(FormMaximumPieces-FormTowerSlices)) or
       ((aStroke.FormSteps>0) and (aStroke.FormSteps<3)) then begin
     exit;
    end;
   end;
   TForm.Spiral:begin
    if ((X+600000)>Limit) or (aStroke.FormSteps>=FormMaximumPieces) or
       ((aStroke.FormSteps>0) and (aStroke.FormSteps<3)) then begin
     exit;
    end;
   end;
   TForm.Stairs:begin
    if (2*X)>Limit then begin
     exit;
    end;
   end;
   else begin
    if aStroke.FormSteps<>0 then begin
     exit;
    end;
   end;
  end;
  Layout:=VCFormLayout(Form,VCVector(X,Y,Z),aStroke.FormSteps);
  if (aStroke.FormSteps>0) and (Layout.Count<>aStroke.FormSteps) then begin
   exit;
  end;
  Bottom:=-Band;
  Ceiling:=Y+Band;
  HalfX:=X+Band;
  HalfZ:=Z+Band;
  case Form of
   TForm.Dome:begin
    result:=(MaxPosition+HalfX)<=Limit;
    exit;
   end;
   TForm.Cube,TForm.Pyramid:begin
    HalfZ:=HalfX;
    Bottom:=-((X+1) div 2)-Band;
    if Form=TForm.Cube then begin
     Ceiling:=(2*X)+Band;
    end else begin
     Ceiling:=(((5*X)+2) div 4)+(2*Band);
     // The slope is evaluated as 5*side - 4*y before its normalization.
     if ((5*Max(X,Offset))+(4*Offset))>Limit then begin
      exit;
     end;
    end;
   end;
   TForm.Tower,TForm.Cylinder:begin
    HalfZ:=0;
   end;
   TForm.Stairs:begin
    Ceiling:=Max(Y,TpvInt64(500000))+Band;
   end;
   TForm.Spiral:begin
    HalfX:=Max(X,TpvInt64(Layout.Ring))+Band;
    HalfZ:=0;
    Ceiling:=500000+TpvInt64(Layout.Body)+Band;
   end;
   else begin
   end;
  end;
  Lift:=(Ceiling+Bottom) div 2;
  HalfY:=Max(Ceiling-Lift,Lift-Bottom);
  Hull:=LengthBound(HalfX,HalfY,HalfZ);
  result:=(Ceiling<=Limit) and (abs(Bottom)<=Limit) and ((MaxPosition+abs(Lift)+Hull)<=Limit) and
          ((Offset+Max(HalfX,Ceiling))<=Limit) and
          (not (Form in [TForm.Tower,TForm.Spiral]) or ((2*Offset)<=Limit));
 end;

begin
 result:=false;
 if (aStroke.Kind>Ord(High(TKind))) or (aStroke.Form>Ord(High(TForm))) or
    (aStroke.CountWay<0) or (aStroke.CountWay>TStroke.MaximumWay) or
    (aStroke.Reserved0<>0) or (aStroke.Reserved1<>0) or
    (aStroke.Shape<0) or (aStroke.Shape>=MaximumShapeCount) or (aStroke.Shape>=aShapeCount) or
    (aStroke.ShapeSoft<0) or (aStroke.ShapeSoft>1000000) or
    (aStroke.Radius<0) or (aStroke.Radius>Limit) or (aStroke.Inner<0) or (aStroke.Inner>Limit) or
    (aStroke.Amount<0) or (aStroke.Amount>WordLimit) or not Fits(aStroke.Value) or
    (aStroke.Start<0) or (aStroke.Start>Limit) or (aStroke.Opposite<0) or (aStroke.Opposite>Limit) or
    (aStroke.Plate<0) or (aStroke.Plate>Limit) then begin
  exit;
 end;
 Kind:=TKind(aStroke.Kind);
 if ((Kind<>TKind.Form) and (aStroke.Radius=0)) or
    ((aStroke.JournalID<>0) and not KindTakesJournal(Kind)) or
    ((Kind<>TKind.Bore) and (aStroke.Inner>aStroke.Radius)) or
    ((Kind in [TKind.Bore,TKind.Form]) and (aStroke.CountWay<>0)) or
    not Direction(aStroke.Normal,(Kind<>TKind.Wall) and ((Kind<>TKind.Bore) or (aStroke.Inner=0))) then begin
  exit;
 end;
 Flags:=TStroke.FlagStamps;
 case Kind of
  TKind.Bore:begin
   Flags:=TStroke.FlagBuild;
  end;
  TKind.Form:begin
   Flags:=0;
  end;
  TKind.Push:begin
   Flags:=Flags or TStroke.FlagBuild;
  end;
  TKind.Smooth:begin
   Flags:=Flags or TStroke.FlagRestart;
  end;
  TKind.Flatten:begin
   Flags:=Flags or TStroke.FlagCeiling or TStroke.FlagDeep;
  end;
  else begin
  end;
 end;
 if (aStroke.Flags and not Flags)<>0 then begin
  exit;
 end;
 Band:=0;
 Top:=0;
 if assigned(aData) then begin
  Band:=aData.BandMicrometers;
  Top:=aData.BottomMicrometers+aData.SpanMicrometers;
  if (Band<0) or (Band>Limit) or (Top<=0) or (Top>Limit) then begin
   exit;
  end;
 end;
 for Index:=0 to 2 do begin
  if not Fits(aStroke.FormSize[Index]) then begin
   exit;
  end;
  Minimum[Index]:=aStroke.Position[Index];
  Maximum[Index]:=Minimum[Index];
 end;
 MaxPosition:=0;
 if not AddPlace(aStroke.Position) or not AddPlace(aStroke.PreviousPosition) then begin
  exit;
 end;
 for Index:=0 to aStroke.CountWay-1 do begin
  if not AddPlace(aStroke.Way[Index]) then begin
   exit;
  end;
 end;
 // This diagonal bounds every difference of two way points, including the
 // segment projected onto the plane perpendicular to a column.
 for Index:=0 to 2 do begin
  Span[Index]:=Maximum[Index]-Minimum[Index];
  Center[Index]:=Minimum[Index]+((Span[Index]+1) div 2);
 end;
 Width:=LengthBound(Span[0],Span[1],Span[2]);
 MaxPosition:=Max(MaxPosition,LengthBound(Center[0],Center[1],Center[2]));
 Offset:=MaxPosition+Top;
 if (Width>Limit) or (Offset>Limit) then begin
  exit;
 end;
 Reach:=aStroke.Radius;
 if aStroke.Shape>0 then begin
  Reach:=((14*Reach)+5) div 10;
  // The number of samples along a textured segment and the millionths
  // of a radius used for texel coordinates must fit before taking abs.
  if (Reach=0) or (((2*Width)+(3*Reach))*1000000>(WordLimit*aStroke.Radius)) then begin
   exit;
  end;
 end;
 if (MaxPosition+Reach)>Limit then begin
  exit;
 end;
 case Kind of
  TKind.Dig,TKind.Fill:begin
   result:=(MaxPosition+aStroke.Radius+Band)<=Limit;
  end;
  TKind.Bore:begin
   Reach:=aStroke.Radius+Band;
   if aStroke.Inner>0 then begin
    Reach:=LengthBound(Reach,aStroke.Inner+Band,0);
   end;
   result:=(aStroke.Value>=0) and ((MaxPosition+Reach)<=Limit);
  end;
  TKind.Form:begin
   result:=ValidForm;
  end;
  TKind.Wall:begin
   // Cover the square of probes around the projected center, including
   // the outer cell, the two side probes and the subtraction of the sample.
   Cells:=((((Width+1) div 2)+Reach+WallCell-1) div WallCell)+1;
   Reach:=MaxPosition+abs(aStroke.Value)+(2*Cells*WallCell)+1200000;
   result:=(aStroke.Amount<=1000000) and ((2*Reach)<=Limit) and ((Top+Reach)<=Limit);
  end;
  TKind.Flatten:begin
   // A plane with a cosine below one half is skipped. Account for the cap,
   // the plate, the doubled depth and the extra levels on either side.
   Target:=aStroke.Value;
   if Dot(aStroke.Normal,aStroke.Normal)>0 then begin
    Target:=Target*2;
   end;
   result:=(aStroke.Amount<=1000000) and (Target>=0) and
           ((aStroke.Radius+aStroke.Inner)<=Limit) and
           ((Max(Target,aStroke.Start)+aStroke.Radius+300000)<=Limit) and
           ((Max(Top,Target)+aStroke.Plate+1200000)<=Limit) and
           ((Top+Max(aStroke.Start,2*Max(MaxPosition,Target))+1200000)<=Limit) and
           (((aStroke.Flags and TStroke.FlagDeep)=0) or ((Top+1000000000)<=Limit)) and
           ((aStroke.Opposite+100000)<=Limit);
  end;
  TKind.Smooth:begin
   result:=(MaxPosition*2)<=Limit;
  end;
  TKind.Push:begin
   // Leave space for the fitted distance and the uncorrected composite
   // when forming the new signed delta.
   result:=(aStroke.Amount+600000+(32768*250)+200000)<=Limit;
  end;
  else begin
   result:=true;
  end;
 end;
end;
