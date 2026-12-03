(******************************************************************************
 *                                 PasVulkan                                  *
 ******************************************************************************
 *                       Version see PasVulkan.Framework.pas                  *
 ******************************************************************************
 *                                zlib license                                *
 *============================================================================*
 *                                                                            *
 * Copyright (C) 2016-2026, Benjamin Rosseaux (benjamin@rosseaux.de)          *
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
unit PasVulkan.ProceduralTexture.GUI;
{$i PasVulkan.inc}
{$ifndef fpc}
 {$ifdef conditionalexpressions}
  {$if CompilerVersion>=24.0}
   {$legacyifend on}
  {$ifend}
 {$endif}
{$endif}

// A window of the TpvGUI for the procedural textures of a manager (PasVulkan.ProceduralTexture): it lists them, and shows
// the params of the chosen one, as their GUSL module declares them, with a control for every component, a swatch for a
// color, and the range of the param where it has one. A change goes to the texture at once, which then generates anew.
//
// The window asks for the manager every frame through OnGetManager, so that it never holds a manager or a texture beyond
// their lifetime; it follows new and removed textures, and a shader which was compiled anew with other params.

interface

uses SysUtils,
     Classes,
     Math,
     PasVulkan.Types,
     PasVulkan.Math,
     PasVulkan.Localization,
     PasVulkan.GUI,
     PasVulkan.ProceduralTexture;

type TpvGUIProceduralTextureEditorGetManager=function:TpvProceduralTextureManager of object;

     { TpvGUIProceduralTextureEditor }

     TpvGUIProceduralTextureEditor=class(TpvGUIWindow)
      private
       type { TParamRow }
            TParamRow=record
             Panel:TpvGUIPanel;
             Name:TpvUTF8String;
             Kind:TpvProceduralTexture.TParamKind;
             Components:TpvInt32;
             FloatEdits:array[0..3] of TpvGUIFloatEdit;
             IntegerEdits:array[0..3] of TpvGUIIntegerEdit;
             CheckBox:TpvGUICheckBox;
             ColorPanel:TpvGUIColorPanel;
            end;
            PParamRow=^TParamRow;
            TParamRows=array of TParamRow;
      private
       fOnGetManager:TpvGUIProceduralTextureEditorGetManager;
       fManager:TpvProceduralTextureManager;
       fGridLayout:TpvGUIAdvancedGridLayout;
       fComboBox:TpvGUIComboBox;
       fToolPanel:TpvGUIPanel;
       fRegenerateButton:TpvGUIButton;
       fDefaultsButton:TpvGUIButton;
       fSeedLabel:TpvGUILabel;
       fSeedEdit:TpvGUIIntegerEdit;
       fHotReloadCheckBox:TpvGUICheckBox;
       fInfoLabel:TpvGUILabel;
       fScrollPanel:TpvGUIScrollPanel;
       fTextures:array of TpvProceduralTexture;
       fTexture:TpvProceduralTexture;
       fSignature:TpvUTF8String;
       fRows:TParamRows;
       // True while the window writes values into its controls itself, whose OnChange events then do nothing
       fUpdating:boolean;
       function GetTextureCaption(const aTexture:TpvProceduralTexture):TpvUTF8String;
       function GetSignature(const aTexture:TpvProceduralTexture):TpvUTF8String;
       procedure ClearRows;
       procedure BuildRows;
       procedure SyncRows;
       procedure UpdateSwatch(const aRow:PParamRow);
       procedure Refresh;
       procedure ComboBoxOnChangeItemIndex(const aSender:TpvGUIObject);
       procedure RegenerateButtonOnClick(const aSender:TpvGUIObject);
       procedure DefaultsButtonOnClick(const aSender:TpvGUIObject);
       procedure SeedEditOnChange(const aSender:TpvGUIObject);
       procedure HotReloadCheckBoxOnChange(const aSender:TpvGUIObject);
       procedure ParamOnChange(const aSender:TpvGUIObject);
      public
       constructor Create(const aParent:TpvGUIObject;const aOnGetManager:TpvGUIProceduralTextureEditorGetManager); reintroduce;
       destructor Destroy; override;
       procedure Update; override;
      public
       property OnGetManager:TpvGUIProceduralTextureEditorGetManager read fOnGetManager write fOnGetManager;
     end;

implementation

{ TpvGUIProceduralTextureEditor }

constructor TpvGUIProceduralTextureEditor.Create(const aParent:TpvGUIObject;const aOnGetManager:TpvGUIProceduralTextureEditorGetManager);
begin

 inherited Create(aParent);

 fOnGetManager:=aOnGetManager;
 fManager:=nil;
 fTextures:=nil;
 fTexture:=nil;
 fSignature:='';
 fRows:=nil;
 fUpdating:=false;

 Modal:=false;

 Left:=60;
 Top:=40;

 Width:=560;
 Height:=480;

 // The size stays as set or as dragged, while the rows of the params come and go
 AutoSize:=false;

 Title:=Tr('proctexeditor.title','Procedural textures');

 AddMinimizationButton;
 AddMaximizationButton;
 AddCloseButton;

 fGridLayout:=TpvGUIAdvancedGridLayout.Create(Content,4.0);
 Content.Layout:=fGridLayout;
 fGridLayout.Rows.Add(32.0,0.0); // Texture
 fGridLayout.Rows.Add(32.0,0.0); // Tools
 fGridLayout.Rows.Add(24.0,0.0); // Info
 fGridLayout.Rows.Add(100.0,1.0); // Params
 fGridLayout.Columns.Add(400.0,1.0);

 fComboBox:=TpvGUIComboBox.Create(Content);
 fGridLayout.Anchors[fComboBox]:=TpvGUIAdvancedGridLayoutAnchor.Create(0,0,1,1,2.0,2.0,2.0,2.0,TpvGUILayoutAlignment.Fill,TpvGUILayoutAlignment.Fill);
 fComboBox.OnChangeItemIndex:=ComboBoxOnChangeItemIndex;

 fToolPanel:=TpvGUIPanel.Create(Content);
 fGridLayout.Anchors[fToolPanel]:=TpvGUIAdvancedGridLayoutAnchor.Create(0,1,1,1,2.0,2.0,2.0,2.0,TpvGUILayoutAlignment.Fill,TpvGUILayoutAlignment.Fill);
 fToolPanel.Layout:=TpvGUIBoxLayout.Create(fToolPanel,TpvGUILayoutAlignment.Middle,TpvGUILayoutOrientation.Horizontal,0.0,6.0);

 fRegenerateButton:=TpvGUIButton.Create(fToolPanel);
 fRegenerateButton.Caption:=Tr('proctexeditor.regenerate','Regenerate');
 fRegenerateButton.OnClick:=RegenerateButtonOnClick;

 fDefaultsButton:=TpvGUIButton.Create(fToolPanel);
 fDefaultsButton.Caption:=Tr('proctexeditor.defaults','Defaults');
 fDefaultsButton.OnClick:=DefaultsButtonOnClick;

 fSeedLabel:=TpvGUILabel.Create(fToolPanel);
 fSeedLabel.Caption:=Tr('proctexeditor.seed','Seed');

 fSeedEdit:=TpvGUIIntegerEdit.Create(fToolPanel);
 fSeedEdit.FixedWidth:=110.0;
 fSeedEdit.MinimumValue:=0;
 fSeedEdit.MaximumValue:=TpvInt64($ffffffff);
 fSeedEdit.SmallStep:=1;
 fSeedEdit.LargeStep:=100;
 fSeedEdit.Spinnable:=true;
 fSeedEdit.OnChange:=SeedEditOnChange;

 fHotReloadCheckBox:=TpvGUICheckBox.Create(fToolPanel);
 fHotReloadCheckBox.Caption:=Tr('proctexeditor.hotreload','Reload changed shaders');
 fHotReloadCheckBox.OnChange:=HotReloadCheckBoxOnChange;

 fInfoLabel:=TpvGUILabel.Create(Content);
 fGridLayout.Anchors[fInfoLabel]:=TpvGUIAdvancedGridLayoutAnchor.Create(0,2,1,1,2.0,2.0,2.0,2.0,TpvGUILayoutAlignment.Fill,TpvGUILayoutAlignment.Fill);
 fInfoLabel.TextHorizontalAlignment:=TpvGUITextAlignment.Leading;
 fInfoLabel.Caption:='';

 fScrollPanel:=TpvGUIScrollPanel.Create(Content);
 fGridLayout.Anchors[fScrollPanel]:=TpvGUIAdvancedGridLayoutAnchor.Create(0,3,1,1,2.0,2.0,2.0,2.0,TpvGUILayoutAlignment.Fill,TpvGUILayoutAlignment.Fill);
 fScrollPanel.HorizontalScrollDirection:=TpvGUIScrollPanelScrollDirection.Auto;
 fScrollPanel.VerticalScrollDirection:=TpvGUIScrollPanelScrollDirection.Auto;
 fScrollPanel.AutoSize:=false;
 fScrollPanel.Content.AutoSize:=false;
 fScrollPanel.Content.Layout:=TpvGUIGridLayout.Create(fScrollPanel.Content,
                                                      1,
                                                      TpvGUILayoutAlignment.Leading,
                                                      TpvGUILayoutAlignment.Leading,
                                                      TpvGUILayoutOrientation.Horizontal,
                                                      4.0,
                                                      4.0,
                                                      4.0);

end;

destructor TpvGUIProceduralTextureEditor.Destroy;
begin
 fRows:=nil;
 fTextures:=nil;
 inherited Destroy;
end;

function TpvGUIProceduralTextureEditor.GetTextureCaption(const aTexture:TpvProceduralTexture):TpvUTF8String;
begin
 if length(aTexture.Description.Name)>0 then begin
  result:=aTexture.Description.Name;
 end else begin
  result:=aTexture.Description.Source;
 end;
 result:=result+' ('+aTexture.Description.Source+', '+TpvUTF8String(IntToStr(aTexture.Width))+'x'+TpvUTF8String(IntToStr(aTexture.Height))+')';
end;

function TpvGUIProceduralTextureEditor.GetSignature(const aTexture:TpvProceduralTexture):TpvUTF8String;
var Index:TpvSizeInt;
    Param:TpvProceduralTexture.PParam;
begin
 // Whatever decides the controls of the params, so that a shader compiled anew with other params gets new controls
 result:=TpvUTF8String(IntToStr(TpvPtrInt(aTexture)))+'|'+TpvUTF8String(IntToStr(aTexture.CountParams));
 for Index:=0 to aTexture.CountParams-1 do begin
  Param:=aTexture.Params[Index];
  result:=result+'|'+Param^.Name+':'+TpvUTF8String(IntToStr(ord(Param^.Kind)))+':'+TpvUTF8String(IntToStr(Param^.Components))+':'+
          TpvUTF8String(IntToStr(ord(Param^.Color)))+':'+TpvUTF8String(FloatToStr(Param^.Minimum))+':'+TpvUTF8String(FloatToStr(Param^.Maximum));
 end;
end;

procedure TpvGUIProceduralTextureEditor.ClearRows;
var Index:TpvSizeInt;
begin
 for Index:=0 to length(fRows)-1 do begin
  if assigned(fRows[Index].Panel) then begin
   fRows[Index].Panel.Release;
  end;
 end;
 fRows:=nil;
end;

procedure TpvGUIProceduralTextureEditor.BuildRows;
var Index,ComponentIndex:TpvSizeInt;
    Param:TpvProceduralTexture.PParam;
    Row:PParamRow;
    NameLabel:TpvGUILabel;
    HasRange:boolean;
    FloatEdit:TpvGUIFloatEdit;
    IntegerEdit:TpvGUIIntegerEdit;
begin
 ClearRows;
 if not assigned(fTexture) then begin
  exit;
 end;
 fUpdating:=true;
 try
  SetLength(fRows,fTexture.CountParams);
  for Index:=0 to fTexture.CountParams-1 do begin
   Param:=fTexture.Params[Index];
   Row:=@fRows[Index];
   FillChar(Row^,SizeOf(TParamRow),#0);
   Row^.Name:=Param^.Name;
   Row^.Kind:=Param^.Kind;
   Row^.Components:=Min(Max(Param^.Components,1),4);
   Row^.Panel:=TpvGUIPanel.Create(fScrollPanel.Content);
   Row^.Panel.Layout:=TpvGUIBoxLayout.Create(Row^.Panel,TpvGUILayoutAlignment.Middle,TpvGUILayoutOrientation.Horizontal,0.0,4.0);
   NameLabel:=TpvGUILabel.Create(Row^.Panel);
   NameLabel.Caption:=Param^.Name;
   NameLabel.FixedWidth:=150.0;
   NameLabel.TextHorizontalAlignment:=TpvGUITextAlignment.Leading;
   HasRange:=Param^.Maximum>Param^.Minimum;
   case Param^.Kind of
    TpvProceduralTexture.TParamKind.Bool:begin
     Row^.CheckBox:=TpvGUICheckBox.Create(Row^.Panel);
     Row^.CheckBox.Caption:='';
     Row^.CheckBox.Checked:=Param^.Values[0]<>0.0;
     Row^.CheckBox.Tag:=Index;
     Row^.CheckBox.OnChange:=ParamOnChange;
    end;
    TpvProceduralTexture.TParamKind.Int,
    TpvProceduralTexture.TParamKind.UInt:begin
     for ComponentIndex:=0 to Row^.Components-1 do begin
      IntegerEdit:=TpvGUIIntegerEdit.Create(Row^.Panel);
      IntegerEdit.FixedWidth:=80.0;
      if HasRange then begin
       IntegerEdit.MinimumValue:=Floor(Param^.Minimum);
       IntegerEdit.MaximumValue:=Ceil(Param^.Maximum);
      end else if Param^.Kind=TpvProceduralTexture.TParamKind.UInt then begin
       IntegerEdit.MinimumValue:=0;
       IntegerEdit.MaximumValue:=TpvInt64($ffffffff);
      end else begin
       IntegerEdit.MinimumValue:=-TpvInt64($7fffffff)-1;
       IntegerEdit.MaximumValue:=TpvInt64($7fffffff);
      end;
      IntegerEdit.SmallStep:=1;
      IntegerEdit.LargeStep:=10;
      IntegerEdit.Spinnable:=true;
      IntegerEdit.Value:=round(Param^.Values[ComponentIndex]);
      IntegerEdit.Tag:=Index;
      IntegerEdit.OnChange:=ParamOnChange;
      Row^.IntegerEdits[ComponentIndex]:=IntegerEdit;
     end;
    end;
    else begin
     for ComponentIndex:=0 to Row^.Components-1 do begin
      FloatEdit:=TpvGUIFloatEdit.Create(Row^.Panel);
      FloatEdit.FixedWidth:=80.0;
      if HasRange then begin
       FloatEdit.MinimumValue:=Param^.Minimum;
       FloatEdit.MaximumValue:=Param^.Maximum;
       FloatEdit.SmallStep:=(Param^.Maximum-Param^.Minimum)*0.01;
       FloatEdit.LargeStep:=(Param^.Maximum-Param^.Minimum)*0.1;
      end else if Param^.Color then begin
       FloatEdit.MinimumValue:=0.0;
       FloatEdit.MaximumValue:=1.0;
       FloatEdit.SmallStep:=0.01;
       FloatEdit.LargeStep:=0.1;
      end else begin
       FloatEdit.MinimumValue:=-1e9;
       FloatEdit.MaximumValue:=1e9;
       FloatEdit.SmallStep:=0.01;
       FloatEdit.LargeStep:=0.1;
      end;
      FloatEdit.Digits:=3;
      FloatEdit.Spinnable:=true;
      FloatEdit.Value:=Param^.Values[ComponentIndex];
      FloatEdit.Tag:=Index;
      FloatEdit.OnChange:=ParamOnChange;
      Row^.FloatEdits[ComponentIndex]:=FloatEdit;
     end;
     if Param^.Color then begin
      Row^.ColorPanel:=TpvGUIColorPanel.Create(Row^.Panel);
      Row^.ColorPanel.FixedSize.Vector:=TpvVector2.InlineableCreate(24.0,24.0);
      UpdateSwatch(Row);
     end;
    end;
   end;
  end;
 finally
  fUpdating:=false;
 end;
 PerformLayout;
end;

procedure TpvGUIProceduralTextureEditor.UpdateSwatch(const aRow:PParamRow);
var Color:TpvVector4;
    ComponentIndex:TpvSizeInt;
begin
 if assigned(aRow^.ColorPanel) then begin
  Color:=TpvVector4.InlineableCreate(0.0,0.0,0.0,1.0);
  for ComponentIndex:=0 to Min(aRow^.Components,4)-1 do begin
   if assigned(aRow^.FloatEdits[ComponentIndex]) then begin
    Color.RawComponents[ComponentIndex]:=aRow^.FloatEdits[ComponentIndex].Value;
   end;
  end;
  aRow^.ColorPanel.RGBA.Vector:=Color;
 end;
end;

procedure TpvGUIProceduralTextureEditor.SyncRows;
var Index,ComponentIndex:TpvSizeInt;
    Param:TpvProceduralTexture.PParam;
    Row:PParamRow;
begin
 // Values which changed elsewhere, for instance by a script; a control which has the focus is left to the user
 fUpdating:=true;
 try
  for Index:=0 to Min(length(fRows),fTexture.CountParams)-1 do begin
   Param:=fTexture.Params[Index];
   Row:=@fRows[Index];
   if assigned(Row^.CheckBox) then begin
    if Row^.CheckBox.Checked<>(Param^.Values[0]<>0.0) then begin
     Row^.CheckBox.Checked:=Param^.Values[0]<>0.0;
    end;
   end;
   for ComponentIndex:=0 to Row^.Components-1 do begin
    if assigned(Row^.IntegerEdits[ComponentIndex]) and
       (not Row^.IntegerEdits[ComponentIndex].Focused) and
       (Row^.IntegerEdits[ComponentIndex].Value<>round(Param^.Values[ComponentIndex])) then begin
     Row^.IntegerEdits[ComponentIndex].Value:=round(Param^.Values[ComponentIndex]);
    end;
    if assigned(Row^.FloatEdits[ComponentIndex]) and
       (not Row^.FloatEdits[ComponentIndex].Focused) and
       (abs(Row^.FloatEdits[ComponentIndex].Value-Param^.Values[ComponentIndex])>1e-6) then begin
     Row^.FloatEdits[ComponentIndex].Value:=Param^.Values[ComponentIndex];
     UpdateSwatch(Row);
    end;
   end;
  end;
 finally
  fUpdating:=false;
 end;
end;

procedure TpvGUIProceduralTextureEditor.Refresh;
var Manager:TpvProceduralTextureManager;
    Index,SelectedIndex:TpvSizeInt;
    Changed:boolean;
    Signature,Info:TpvUTF8String;
begin

 if assigned(fOnGetManager) then begin
  Manager:=fOnGetManager();
 end else begin
  Manager:=nil;
 end;

 if fManager<>Manager then begin
  fManager:=Manager;
  fTextures:=nil;
  fTexture:=nil;
  fSignature:='';
  ClearRows;
  fUpdating:=true;
  try
   fComboBox.Items.Clear;
   fComboBox.ItemIndex:=-1;
  finally
   fUpdating:=false;
  end;
 end;

 if not assigned(fManager) then begin
  fInfoLabel.Caption:=Tr('proctexeditor.nomanager','No scene with procedural textures');
  exit;
 end;

 fManager.Lock;
 try

  // The list of the textures, anew where one came or went
  Changed:=length(fTextures)<>fManager.Textures.Count;
  if not Changed then begin
   for Index:=0 to length(fTextures)-1 do begin
    if fTextures[Index]<>fManager.Textures[Index] then begin
     Changed:=true;
     break;
    end;
   end;
  end;
  if Changed then begin
   SetLength(fTextures,fManager.Textures.Count);
   SelectedIndex:=-1;
   for Index:=0 to length(fTextures)-1 do begin
    fTextures[Index]:=fManager.Textures[Index];
    if fTextures[Index]=fTexture then begin
     SelectedIndex:=Index;
    end;
   end;
   if (SelectedIndex<0) and (length(fTextures)>0) then begin
    SelectedIndex:=0;
   end;
   fUpdating:=true;
   try
    fComboBox.Items.BeginUpdate;
    try
     fComboBox.Items.Clear;
     for Index:=0 to length(fTextures)-1 do begin
      fComboBox.Items.Add(String(GetTextureCaption(fTextures[Index])));
     end;
    finally
     fComboBox.Items.EndUpdate;
    end;
    fComboBox.ItemIndex:=SelectedIndex;
   finally
    fUpdating:=false;
   end;
   if SelectedIndex>=0 then begin
    fTexture:=fTextures[SelectedIndex];
   end else begin
    fTexture:=nil;
   end;
  end;

  if assigned(fTexture) then begin
   Signature:=GetSignature(fTexture);
   if fSignature<>Signature then begin
    fSignature:=Signature;
    BuildRows;
   end else begin
    SyncRows;
   end;
   fUpdating:=true;
   try
    if (not fSeedEdit.Focused) and (fSeedEdit.Value<>fTexture.Description.Seed) then begin
     fSeedEdit.Value:=fTexture.Description.Seed;
    end;
   finally
    fUpdating:=false;
   end;
   if fTexture.Failed then begin
    Info:=Tr('proctexeditor.failed','Failed:')+' '+fTexture.ErrorMessage;
   end else begin
    Info:=TpvUTF8String(IntToStr(fTexture.Width))+'x'+TpvUTF8String(IntToStr(fTexture.Height))+'x'+TpvUTF8String(IntToStr(fTexture.Layers))+', '+
          TpvUTF8String(IntToStr(fTexture.CountMipMaps))+' '+Tr('proctexeditor.mipmaps','mip levels')+', '+
          TpvUTF8String(IntToStr(fTexture.CountOutputs))+' '+Tr('proctexeditor.outputs','outputs')+', '+
          TpvUTF8String(IntToStr(fTexture.GenerationCount))+' '+Tr('proctexeditor.generations','generations')+', '+
          TpvUTF8String(FormatFloat('0.0',fTexture.MemorySize/1048576.0))+' MiB';
   end;
   if fInfoLabel.Caption<>Info then begin
    fInfoLabel.Caption:=Info;
   end;
  end else begin
   if fSignature<>'' then begin
    fSignature:='';
    ClearRows;
    PerformLayout;
   end;
   fInfoLabel.Caption:=Tr('proctexeditor.none','No procedural textures');
  end;

  fUpdating:=true;
  try
   if fHotReloadCheckBox.Checked<>fManager.HotReload then begin
    fHotReloadCheckBox.Checked:=fManager.HotReload;
   end;
  finally
   fUpdating:=false;
  end;

 finally
  fManager.Unlock;
 end;

end;

procedure TpvGUIProceduralTextureEditor.Update;
begin
 Refresh;
 inherited Update;
end;

procedure TpvGUIProceduralTextureEditor.ComboBoxOnChangeItemIndex(const aSender:TpvGUIObject);
begin
 if (not fUpdating) and (fComboBox.ItemIndex>=0) and (fComboBox.ItemIndex<length(fTextures)) then begin
  fTexture:=fTextures[fComboBox.ItemIndex];
  fSignature:='';
 end;
end;

procedure TpvGUIProceduralTextureEditor.RegenerateButtonOnClick(const aSender:TpvGUIObject);
begin
 if assigned(fTexture) then begin
  fTexture.Regenerate;
 end;
end;

procedure TpvGUIProceduralTextureEditor.DefaultsButtonOnClick(const aSender:TpvGUIObject);
var Index:TpvSizeInt;
    Param:TpvProceduralTexture.PParam;
begin
 if assigned(fTexture) then begin
  for Index:=0 to fTexture.CountParams-1 do begin
   Param:=fTexture.Params[Index];
   fTexture.SetParam(Param^.Name,[Param^.Defaults[0],Param^.Defaults[1],Param^.Defaults[2],Param^.Defaults[3]]);
  end;
 end;
end;

procedure TpvGUIProceduralTextureEditor.SeedEditOnChange(const aSender:TpvGUIObject);
begin
 if (not fUpdating) and assigned(fTexture) then begin
  fTexture.SetSeed(TpvUInt32(fSeedEdit.Value));
 end;
end;

procedure TpvGUIProceduralTextureEditor.HotReloadCheckBoxOnChange(const aSender:TpvGUIObject);
begin
 if (not fUpdating) and assigned(fManager) then begin
  fManager.HotReload:=fHotReloadCheckBox.Checked;
 end;
end;

procedure TpvGUIProceduralTextureEditor.ParamOnChange(const aSender:TpvGUIObject);
var Index,ComponentIndex:TpvSizeInt;
    Row:PParamRow;
    Values:array[0..3] of TpvDouble;
begin
 if fUpdating or (not assigned(fTexture)) or (not assigned(aSender)) then begin
  exit;
 end;
 Index:=aSender.Tag;
 if (Index<0) or (Index>=length(fRows)) then begin
  exit;
 end;
 Row:=@fRows[Index];
 for ComponentIndex:=0 to 3 do begin
  Values[ComponentIndex]:=0.0;
 end;
 if assigned(Row^.CheckBox) then begin
  if Row^.CheckBox.Checked then begin
   Values[0]:=1.0;
  end;
 end;
 for ComponentIndex:=0 to Row^.Components-1 do begin
  if assigned(Row^.IntegerEdits[ComponentIndex]) then begin
   Values[ComponentIndex]:=Row^.IntegerEdits[ComponentIndex].Value;
  end else if assigned(Row^.FloatEdits[ComponentIndex]) then begin
   Values[ComponentIndex]:=Row^.FloatEdits[ComponentIndex].Value;
  end;
 end;
 UpdateSwatch(Row);
 fTexture.SetParam(Row^.Name,Values);
end;

end.
