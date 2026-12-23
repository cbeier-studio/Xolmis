{ Xolmis Geographical Coordinates Converter form

  Copyright (C) 2023 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit ufrm_geoconverter;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, ComCtrls, Menus, LazDark, ModernAlert,
  ModernSplitter, ModernPanel, ModernCheckBox, ModernRadioButton, ModernEdit, ModernLabel, ModernButton, ModernComboBox,
  ModernBitButton, ModernPopupMenu, ModernProgressBar, ModernButtonGroup, ModernSwitch, ModernMaskEdit, SynEdit,
  SynEditTypes, SynEditMarks, SynGutterBase, SynGutter, SynGutterChanges, SynGutterCodeFolding, SynGutterLineNumber,
  SynGutterMarks, StrUtils, LConvEncoding, utils_gis, RegExpr;

type

  { TfrmGeoConverter }

  TfrmGeoConverter = class(TForm)
    cbConvertFrom: TModernComboBox;
    cbConvertTo: TModernComboBox;
    eUTMZone: TModernMaskEdit;
    lblAddUnitsZone: TModernLabel;
    iButtonsDark: TImageList;
    iButtons: TImageList;
    icoConverter: TImage;
    imgSBarDark: TImageList;
    lblLineCol: TModernLabel;
    lblOptions: TModernLabel;
    lblUTMHemisphere: TModernLabel;
    lblUTMZone: TModernLabel;
    bgUtmHemisphere: TModernButtonGroup;
    tsAddUnitsZone: TModernSwitch;
    pAddUnitsZone: TModernPanel;
    PBar: TModernProgressBar;
    pCaretPos: TModernPanel;
    pConvert: TModernPanel;
    imgSBar: TImageList;
    pConverted: TModernPanel;
    pConvertedToolbar: TModernPanel;
    pConvertFrom: TModernPanel;
    pConvertFromToolbar: TModernPanel;
    pFormatInfo: TModernAlert;
    pLeft: TModernPanel;
    pmConverted: TModernPopupMenu;
    pmConvertFrom: TModernPopupMenu;
    pmfClear: TMenuItem;
    pmfOpenFile: TMenuItem;
    pmfPaste: TMenuItem;
    pmfSwapValues: TMenuItem;
    OpenDlg: TOpenDialog;
    pmtAddToGeoBank: TMenuItem;
    pmtClear: TMenuItem;
    pmtCopy: TMenuItem;
    pmtSaveFile: TMenuItem;
    pUtmHemisphere: TModernPanel;
    pUtmZone: TModernPanel;
    SaveDlg: TSaveDialog;
    sbAddToGeoEditor: TModernButton;
    sbClear: TModernButton;
    sbConvert: TModernBitButton;
    sbCopy: TModernButton;
    sbOpenFile: TModernButton;
    sbPaste: TModernButton;
    sbSaveFile: TModernButton;
    sbSwapValues: TModernButton;
    seConverted: TSynEdit;
    seConvertFrom: TSynEdit;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    SplitSynEdit: TModernSplitter;
    procedure cbConvertToChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure sbAddToGeoEditorClick(Sender: TObject);
    procedure sbClearClick(Sender: TObject);
    procedure sbConvertClick(Sender: TObject);
    procedure sbCopyClick(Sender: TObject);
    procedure sbOpenFileClick(Sender: TObject);
    procedure sbPasteClick(Sender: TObject);
    procedure sbSaveFileClick(Sender: TObject);
    procedure sbSwapValuesClick(Sender: TObject);
    procedure seConvertFromChange(Sender: TObject);
    procedure seConvertFromClick(Sender: TObject);
    procedure seConvertFromKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure seConvertFromPaste(Sender: TObject; var AText: String; var AMode: TSynSelectionMode;
      ALogStartPos: TPoint; var AnAction: TSynCopyPasteAction);
  private
    function TryGetUTMZone(out AZone: Integer): Boolean;
    procedure AddMark(aLine: Integer);
    published
    procedure ApplyDarkMode;
    private
    function DetectCoordinateType(const aText: String): TMapCoordinateType;
    function NormalizeCoordinates(const aText: String): String;
    function FormatCoordinates(aText: String): String;
    procedure UpdateButtons;
    procedure UpdateCurrentCaretPos;
  public

  end;

var
  frmGeoConverter: TfrmGeoConverter;

implementation

uses utils_locale, utils_global, utils_dialogs, utils_themes, udm_main;

{$R *.lfm}

{ TfrmGeoConverter }

procedure TfrmGeoConverter.AddMark(aLine: Integer);
var
  m: TSynEditMark;
begin
  m := TSynEditMark.Create(seConverted);
  m.Line := aLine;
  m.ImageList := imgSBar;
  m.ImageIndex := 1;
  m.Visible := True;
  seConverted.Marks.Add(m);
end;

procedure TfrmGeoConverter.ApplyDarkMode;
var
  i: Integer;
begin
  EventBus.Publish(evThemeStateCapture);
  lblOptions.Font.Color := clVioletFG1Dark;

  seConvertFrom.Color := clSolidBGSecondaryDark;
  seConvertFrom.Gutter.Color := clSolidBGSecondaryDark;
  for i := 0 to seConvertFrom.Gutter.Parts.Count - 1 do
  begin
    seConvertFrom.Gutter.Parts[i].MarkupInfo.Background := clSolidBGSecondaryDark;
    seConvertFrom.Gutter.Parts[i].MarkupInfo.Foreground := clTextTertiaryDark;
  end;
  seConvertFrom.RightEdgeColor := clSolidBGTertiaryDark;
  seConvertFrom.Font.Color := clTextPrimaryDark;
  seConverted.Color := clSolidBGSecondaryDark;
  seConverted.Gutter.Color := clSolidBGSecondaryDark;
  for i := 0 to seConverted.Gutter.Parts.Count - 1 do
  begin
    seConverted.Gutter.Parts[i].MarkupInfo.Background := clSolidBGSecondaryDark;
    seConverted.Gutter.Parts[i].MarkupInfo.Foreground := clTextTertiaryDark;
  end;
  seConverted.RightEdgeColor := clSolidBGTertiaryDark;
  seConverted.Font.Color := clTextPrimaryDark;

  pmConvertFrom.Images := iButtonsDark;
  pmConverted.Images := iButtonsDark;
  sbConvert.Images := iButtonsDark;
  sbOpenFile.Images := iButtonsDark;
  sbPaste.Images := iButtonsDark;
  sbClear.Images := iButtonsDark;
  sbSaveFile.Images := iButtonsDark;
  sbCopy.Images := iButtonsDark;
  sbAddToGeoEditor.Images := iButtonsDark;
end;

procedure TfrmGeoConverter.cbConvertToChange(Sender: TObject);
begin
  UpdateButtons;
end;

procedure TfrmGeoConverter.FormCreate(Sender: TObject);
begin
  cbConvertFrom.Items.Clear;
  cbConvertFrom.Items.Add(rsDecimalDegrees);
  cbConvertFrom.Items.Add(rsDegreesMinutesSeconds);
  cbConvertFrom.Items.Add(rsUTM);
  cbConvertTo.Items.Assign(cbConvertFrom.Items);

  cbConvertFrom.ItemIndex := 0;
  cbConvertTo.ItemIndex := 1;
  UpdateButtons;
end;

procedure TfrmGeoConverter.FormResize(Sender: TObject);
begin
  SplitSynEdit.Left := pLeft.Width + ((ClientWidth - pLeft.Width) div 2) - (SplitSynEdit.Width div 2);
end;

procedure TfrmGeoConverter.FormShow(Sender: TObject);
var
  i: Integer;
begin
  if IsDark then
    ApplyDarkMode;

  bgUtmHemisphere.Items[0].Caption := rsNorth;
  bgUtmHemisphere.Items[1].Caption := rsSouth;

  for i := 0 to seConvertFrom.Gutter.Parts.Count - 1 do
    seConvertFrom.Gutter.Parts[i].MarkupInfo.Background := seConvertFrom.Color;
  for i := 0 to seConverted.Gutter.Parts.Count - 1 do
    seConverted.Gutter.Parts[i].MarkupInfo.Background := seConverted.Color;

  UpdateCurrentCaretPos;
end;

function TfrmGeoConverter.DetectCoordinateType(const aText: String): TMapCoordinateType;
var
  p: Extended;
  X: String;
begin
  Result := mcDecimal;

  X := Trim(ExtractDelimited(1, aText, [';']));
  if X = EmptyStr then
    Exit;

  if (WordCount(X, DMS_SYMBOLS + [' ']) > 2) or
    (ExecRegExpr('[NnSsEeWw]|''|"', X)) then
  begin
    Result := mcDMS;
    Exit;
  end;

  p := 0.0;
  if (ExecRegExpr('^[0-9]{1,3}[a-zA-Z]{1}$', X)) or
    ((TryStrToFloat(X, p)) and (p > 180)) then
    Result := mcUTM;
end;

function TfrmGeoConverter.NormalizeCoordinates(const aText: String): String;
begin
  Result := Trim(aText);
  if Result = EmptyStr then
    Exit;

  // Replace Tab separators and normalize surrounding spaces around semicolons.
  Result := ReplaceRegExpr('\t+', Result, '; ');
  Result := ReplaceRegExpr('\s*;\s*', Result, '; ');

  // Input like "12.34, -56.78" uses comma as coordinate separator.
  if (Pos('.', Result) > 0) and (Pos(';', Result) = 0) then
    Result := StringReplace(Result, ',', ';', [rfReplaceAll, rfIgnoreCase]);

  // Convert decimal dot to local decimal separator when needed.
  if FormatSettings.DecimalSeparator = ',' then
    Result := StringReplace(Result, '.', ',', [rfReplaceAll, rfIgnoreCase]);

  Result := ReplaceRegExpr('\h+', Result, ' ');
end;

function TfrmGeoConverter.FormatCoordinates(aText: String): String;
var
  pcaret: TPoint;
  aFrom: TMapCoordinateType;
begin
  Result := NormalizeCoordinates(aText);
  if Result = EmptyStr then
    Exit;

  pcaret := seConvertFrom.CaretXY;
  aFrom := DetectCoordinateType(Result);

  case aFrom of
    mcDecimal:
      begin
        cbConvertFrom.ItemIndex := 0;
        cbConvertTo.ItemIndex := 1;
      end;
    mcDMS:
      begin
        Result := RemoveSymbolsDMS(Result);
        cbConvertFrom.ItemIndex := 1;
        cbConvertTo.ItemIndex := 0;
      end;
    mcUTM:
      begin
        cbConvertFrom.ItemIndex := 2;
        cbConvertTo.ItemIndex := 0;
      end;
  end;

  seConvertFrom.CaretXY := pcaret;
  UpdateButtons;
  UpdateCurrentCaretPos;
end;

function TfrmGeoConverter.TryGetUTMZone(out AZone: Integer): Boolean;
var
  ZoneText: String;
begin
  ZoneText := UpperCase(Trim(eUTMZone.Text));
  if (Length(ZoneText) > 0) and (ZoneText[Length(ZoneText)] in ['A'..'Z']) then
    Delete(ZoneText, Length(ZoneText), 1);

  Result := TryStrToInt(ZoneText, AZone) and (AZone >= 1) and (AZone <= 60);
end;

procedure TfrmGeoConverter.sbAddToGeoEditorClick(Sender: TObject);
var
  i: Integer;
  S: String;
  MP: TMapPoint;
  Coord, DecCoord: IMapCoordinate;
  L: TStrings;
  MCT: TMapCoordinateType;
begin
  if seConverted.Lines.Count = 0 then
    Exit;

  if not DMM.tabGeoBank.Active then
    DMM.tabGeoBank.Open;

  LogEvent(leaStart, 'Add converted coordinates to GeoAssist');
  L := TStringList.Create;
  try
    L.Text := seConverted.Lines.Text;
    MCT := DetectCoordinateType(L[0]);
    try
      for i := 0 to L.Count - 1 do
      begin
        S := Trim(L[i]);
        if S = EmptyStr then
          Continue;

        Coord := TCoordinateRegistry.CreateInstance(MCT);

        if not Coord.FromString(S) then
          raise ECoordinateParseError.Create('Invalid coordinate: ' + S);

        DecCoord := TCoordinateConverter.Convert(Coord, mcDecimal);

        MP := DecCoord.ToDecimal;

        with DMM.tabGeoBank do
        begin
          Append;
          FieldByName('coordinate_name').AsString := 'Converted_' + IntToStr(i + 1);
          FieldByName('longitude').AsFloat := MP.X;
          FieldByName('latitude').AsFloat := MP.Y;
          Post;
        end;
      end;
    except
      LogWarning('Exception while adding coordinates to GeoAssist');
      raise;
    end;
  finally
    L.Free;
    LogEvent(leaFinish, 'Add converted coordinates to GeoAssist');
  end;

  MsgDlg(rsSuccessfulImportCoordinates, rsCoordinatesAvailableToUse, mtInformation);
end;

procedure TfrmGeoConverter.sbClearClick(Sender: TObject);
begin
  seConvertFrom.Lines.Clear;
  seConverted.Lines.Clear;
  seConverted.Marks.ClearLine(1);
  UpdateButtons;
end;

procedure TfrmGeoConverter.sbConvertClick(Sender: TObject);
var
  i, UTMZone: Integer;
  Line: String;
  UTMHemisphereBand: Char;
  SourceType, TargetType: TMapCoordinateType;
  Coord, Converted: IMapCoordinate;
  FOptions: TCoordinateFormatOptions;
begin
  if seConvertFrom.Lines.Count = 0 then
    Exit;

  if (cbConvertFrom.ItemIndex < 0) or (cbConvertTo.ItemIndex < 0) then
  begin
    MsgDlg('', rsSelectCoordinatesTypes, mtInformation);
    Exit;
  end;

  SourceType := TMapCoordinateType(cbConvertFrom.ItemIndex);
  TargetType := TMapCoordinateType(cbConvertTo.ItemIndex);

  UTMZone := 0;
  if (SourceType = mcUTM) and not TryGetUTMZone(UTMZone) then
  begin
    MsgDlg('', rsInformUTMZone, mtInformation);
    if eUTMZone.CanSetFocus then
      eUTMZone.SetFocus;
    Exit;
  end;

  if SourceType = TargetType then
  begin
    MsgDlg('', rsSameCoordinateFormat, mtInformation);
    Exit;
  end;

  FOptions := DefaultCoordinateOptions;
  FOptions.IncludeZone := tsAddUnitsZone.Checked;
  FOptions.IncludeSymbols := tsAddUnitsZone.Checked;

  LogEvent(leaStart, 'Convert coordinates');

  try
    PBar.Position := 0;
    PBar.Max := seConvertFrom.Lines.Count;
    PBar.Visible := True;
    //frm_Main.Taskbar.ProgressValue := 0;
    //frm_Main.Taskbar.ProgressState := TTaskBarProgressState.Normal;
    seConvertFrom.Lines.Text := FormatCoordinates(seConvertFrom.Lines.Text);
    seConverted.Lines.Clear;
    seConverted.Marks.ClearLine(1);

    for i := 0 to seConvertFrom.Lines.Count - 1 do
    begin
      Line := Trim(seConvertFrom.Lines[i]);

      if Line = '' then
      begin
        seConverted.Lines.Add('');
        Continue;
      end;

      try
        Coord := TCoordinateRegistry.CreateInstance(SourceType);

        if (SourceType = mcUTM) and (WordCount(Line, [';']) = 2) then
        begin
          if bgUtmHemisphere.ItemIndex = 0 then
            UTMHemisphereBand := 'N'
          else
            // M and N are the last south and first north UTM latitude bands.
            UTMHemisphereBand := 'M';
          Line := Format('%d%s; %s', [UTMZone, UTMHemisphereBand, Line]);
        end;

        if not Coord.FromString(Line) then
          raise ECoordinateParseError.Create('Invalid coordinate');

        Converted := TCoordinateConverter.Convert(Coord, TargetType);

        seConverted.Lines.Add(Converted.ToString(FOptions));

      except
        on E: Exception do
        begin
          seConverted.Lines.Add(Format('%s: %s [%d]', [rsTitleError, Line, i + 1]));
          AddMark(i + 1);
        end;
      end;

      PBar.Position := i + 1;
      //frm_Main.Taskbar.ProgressValue := PBar.Position;
    end;
    PBar.Position := PBar.Max;
    //frm_Main.Taskbar.ProgressValue := PBar.Max;
  finally
    PBar.Visible := False;
    PBar.Position := 0;
    //frm_Main.Taskbar.ProgressState := TTaskBarProgressState.None;
    //frm_Main.Taskbar.ProgressValue := 0;
    LogEvent(leaFinish, 'Convert coordinates');
  end;

  UpdateButtons;
end;

procedure TfrmGeoConverter.sbCopyClick(Sender: TObject);
begin
  if seConverted.Lines.Count > 0 then
  begin
    seConverted.SelectAll;
    seConverted.CopyToClipboard;
  end;
end;

procedure TfrmGeoConverter.sbOpenFileClick(Sender: TObject);
begin
  if OpenDlg.Execute then
  begin
    seConvertFrom.Lines.LoadFromFile(OpenDlg.FileName);
    seConvertFrom.Lines.Text := FormatCoordinates(seConvertFrom.Lines.Text);
    LogInfo('Coordinates loaded from file: ' + OpenDlg.FileName);
  end;
end;

procedure TfrmGeoConverter.sbPasteClick(Sender: TObject);
begin
  seConvertFrom.PasteFromClipboard;
end;

procedure TfrmGeoConverter.sbSaveFileClick(Sender: TObject);
begin
  if SaveDlg.Execute then
  begin
    seConverted.Lines.SaveToFile(SaveDlg.FileName);
    LogInfo('Converted coordinates saved to file: ' + SaveDlg.FileName);
  end;
end;

procedure TfrmGeoConverter.sbSwapValuesClick(Sender: TObject);
var
  i, StartLine, EndLine: Integer;
  s1, s2: String;
begin
  if seConvertFrom.SelAvail then
  begin
    StartLine := seConvertFrom.BlockBegin.Y - 1;
    EndLine := seConvertFrom.BlockEnd.Y - 1;
  end
  else
  begin
    StartLine := 0;
    EndLine := seConvertFrom.Lines.Count - 1;
  end;

  for i := StartLine to EndLine do
  begin
    if Trim(seConvertFrom.Lines[i]) <> EmptyStr then
    begin
      s1 := ExtractDelimited(1, seConvertFrom.Lines[i], [';']);
      s2 := ExtractDelimited(2, seConvertFrom.Lines[i], [';']);
      seConvertFrom.Lines[i] := s2 + ';' + s1;
    end;
  end;
end;

procedure TfrmGeoConverter.seConvertFromChange(Sender: TObject);
begin
  UpdateButtons;
  UpdateCurrentCaretPos;
end;

procedure TfrmGeoConverter.seConvertFromClick(Sender: TObject);
begin
  UpdateCurrentCaretPos;
end;

procedure TfrmGeoConverter.seConvertFromKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  UpdateCurrentCaretPos;
end;

procedure TfrmGeoConverter.seConvertFromPaste(Sender: TObject; var AText: String;
  var AMode: TSynSelectionMode; ALogStartPos: TPoint; var AnAction: TSynCopyPasteAction);
begin
  AText := FormatCoordinates(AText);
  UpdateCurrentCaretPos;
end;

procedure TfrmGeoConverter.UpdateButtons;
begin
  sbConvert.Enabled := Trim(seConvertFrom.Lines.Text) <> EmptyStr;
  sbSwapValues.Enabled := Trim(seConvertFrom.Lines.Text) <> EmptyStr;
  sbClear.Enabled := (Trim(seConvertFrom.Lines.Text) <> EmptyStr) or
    (Trim(seConverted.Lines.Text) <> EmptyStr);
  sbSaveFile.Enabled := Trim(seConverted.Lines.Text) <> EmptyStr;
  sbCopy.Enabled := Trim(seConverted.Lines.Text) <> EmptyStr;
  sbAddToGeoEditor.Enabled := (cbConvertTo.ItemIndex = 0) and (Trim(seConverted.Lines.Text) <> EmptyStr);

  pmfSwapValues.Enabled := sbSwapValues.Enabled;
  pmfClear.Enabled := sbClear.Enabled;
  pmtSaveFile.Enabled := sbSaveFile.Enabled;
  pmtCopy.Enabled := sbCopy.Enabled;
  pmtAddToGeoBank.Enabled := sbAddToGeoEditor.Enabled;
  pmtClear.Enabled := sbClear.Enabled;
end;

procedure TfrmGeoConverter.UpdateCurrentCaretPos;
begin
  lblLineCol.Caption := Format('Ln: %d : Col: %d',
    [seConvertFrom.CaretXY.Y, seConvertFrom.CaretXY.X]);
end;

end.

