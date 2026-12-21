{ Xolmis Audio Info Editor dialog

  Copyright (C) 2024 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit uedt_audioinfo;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, Forms, Controls, Graphics, Dialogs, DateUtils, LazFileUtils, StdCtrls, ExtCtrls, Menus, LazDark,
  ModernPanel, ModernBitButton, ModernPopupMenu, ModernLabel, ModernMemo, ModernEditButton,
  ModernDateEdit, ModernTimeEdit, ModernComboBox, ModernEdit, ModernNumberBox, ModernCheckBox, Character,
  models_media;

type

  { TedtAudioInfo }

  TedtAudioInfo = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbAudioType: TModernComboBox;
    cbCoordinatePrecision: TModernComboBox;
    cbLicenseType: TModernComboBox;
    cbPrecipitation: TModernComboBox;
    ckPlaybackUsed: TModernCheckBox;
    eAuthor: TModernEditButton;
    eCloudCover: TModernNumberBox;
    eDistance: TModernNumberBox;
    eFilterModel: TModernEdit;
    eHabitat: TModernEdit;
    eLatitude: TModernEditButton;
    eLicenseNotes: TModernEdit;
    eLicenseOwner: TModernEdit;
    eLicenseUri: TModernEdit;
    eLicenseYear: TModernEdit;
    eLocality: TModernEditButton;
    eLongitude: TModernEditButton;
    eMicModel: TModernEdit;
    eRecorderModel: TModernEdit;
    eRecordingContext: TModernEdit;
    eRecordingDate: TModernDateEdit;
    eRecordingTime: TModernTimeEdit;
    eRelativeHumidity: TModernNumberBox;
    eSubjectsTally: TModernNumberBox;
    eTaxon: TModernEditButton;
    eTemperature: TModernNumberBox;
    eWindSpeed: TModernNumberBox;
    icoFileError: TImage;
    lblAudioType: TModernLabel;
    lblAuthor: TModernLabel;
    lblCloudCover: TModernLabel;
    lblCoordinatesPrecision: TModernLabel;
    lblDistance: TModernLabel;
    lblFilterModel: TModernLabel;
    lblHabitat: TModernLabel;
    lblLatitude: TModernLabel;
    lblLicenseNotes: TModernLabel;
    lblLicenseOwner: TModernLabel;
    lblLicenseType: TModernLabel;
    lblLicenseUri: TModernLabel;
    lblLicenseYear: TModernLabel;
    lblLocality: TModernLabel;
    lblLongitude: TModernLabel;
    lblMicModel: TModernLabel;
    lblNotes1: TModernLabel;
    lblPlaybackUsed: TModernLabel;
    lblPrecipitation: TModernLabel;
    lblRecorderModel: TModernLabel;
    lblRecordingContext: TModernLabel;
    lblRecordingDate: TModernLabel;
    lblRecordingTime: TModernLabel;
    lblRelativeHumidity: TModernLabel;
    lblSubjectsTally: TModernLabel;
    lblTaxon: TModernLabel;
    lblTemperature: TModernLabel;
    lblWindSpeed: TModernLabel;
    mSubtitle: TModernMemo;
    pBottom: TModernPanel;
    pmNew: TModernPopupMenu;
    pmnNewLocality: TMenuItem;
    pmnNewPerson: TMenuItem;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    pHeader: TPanel;
    pCoordinatesPrecision: TPanel;
    pClient: TPanel;
    pHabitat: TPanel;
    pLicenseNotes: TPanel;
    pLicenseOwner: TPanel;
    pLicenseTypeYear: TPanel;
    pLicenseUri: TPanel;
    pSubjectsTallyDistance: TPanel;
    pHumidityPlayback: TPanel;
    pPrecipitationWindSpeed: TPanel;
    pTemperatureCloudCover: TPanel;
    pRecordingContext: TPanel;
    pSubtitle: TPanel;
    pDateTime: TPanel;
    pAuthor: TPanel;
    pTaxon: TPanel;
    pRecorderModel: TPanel;
    pMicModel: TPanel;
    pFilterModel: TPanel;
    pLongitudeLatitude: TPanel;
    pAudioType: TPanel;
    pLocality: TPanel;
    SBox: TScrollBox;
    txtOriginalFilename: TModernLabel;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eFilePathButtonClick(Sender: TObject);
    procedure eAuthorButtonClick(Sender: TObject);
    procedure eAuthorKeyPress(Sender: TObject; var Key: char);
    procedure eLocalityButtonClick(Sender: TObject);
    procedure eLocalityKeyPress(Sender: TObject; var Key: char);
    procedure eLongitudeButtonClick(Sender: TObject);
    procedure eLongitudeKeyPress(Sender: TObject; var Key: char);
    procedure eRecordingDateChange(Sender: TObject);
    procedure eRecordingTimeKeyPress(Sender: TObject; var Key: char);
    procedure eTaxonButtonClick(Sender: TObject);
    procedure eTaxonKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewLocalityClick(Sender: TObject);
    procedure pmnNewPersonClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FAudio: TAudioData;
    FAuthorId, FLocalityId, FTaxonId, FIndividualId: Integer;
    FSurveyId, FSightingId, FSpecimenId: Integer;
    procedure SetAudio(Value: TAudioData);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
    procedure MediaFileExists;
    function ValidateMediaFile: TModalResult;
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property AudioRecording: TAudioData read FAudio write SetAudio;
    property TaxonId: Integer read FTaxonId write FTaxonId;
    property LocalityId: Integer read FLocalityId write FLocalityId;
    property IndividualId: Integer read FIndividualId write FIndividualId;
    property SurveyId: Integer read FSurveyId write FSurveyId;
    property SightingId: Integer read FSightingId write FSightingId;
    property SpecimenId: Integer read FSpecimenId write FSpecimenId;
  end;

var
  edtAudioInfo: TedtAudioInfo;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_conversions, utils_editdialogs, utils_gis,
  utils_validations, utils_themes,
  data_types, data_consts, data_getvalue, data_columns,
  models_record_types, models_taxonomy,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtAudioInfo }

procedure TedtAudioInfo.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  icoFileError.Images := DMM.iEditsDark;
  eAuthor.Images := DMM.iEditsDark;
  eRecordingDate.Images := DMM.iEditsDark;
  eRecordingTime.Images := DMM.iEditsDark;
  eLocality.Images := DMM.iEditsDark;
  eLongitude.Images := DMM.iEditsDark;
  eLatitude.Images := DMM.iEditsDark;
  eTaxon.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtAudioInfo.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_AUDIO_RECORDINGS);
end;

procedure TedtAudioInfo.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtAudioInfo.ControlEnter(Sender: TObject);
var
  Ctrl: TControl;
  R: TRect;
begin
  if not (Sender is TControl) or not Assigned(SBox) then
    Exit;

  Ctrl := TControl(Sender);

  R := Ctrl.ClientRect;
  R.TopLeft := SBox.ScreenToClient(Ctrl.ClientToScreen(R.TopLeft));
  R.BottomRight := SBox.ScreenToClient(Ctrl.ClientToScreen(R.BottomRight));

  if R.Bottom > SBox.ClientHeight then
    SBox.VertScrollBar.Position := SBox.VertScrollBar.Position + (R.Bottom - SBox.ClientHeight) + 12
  else
  if R.Top < 0 then
    SBox.VertScrollBar.Position := SBox.VertScrollBar.Position + R.Top - 8 - lblLongitude.Height;
end;

procedure TedtAudioInfo.eFilePathButtonClick(Sender: TObject);
begin
  //DMM.OpenAudios.InitialDir := xSettings.LastPathUsed;
  //if DMM.OpenAudios.Execute then
  //  eFilePath.Text := DMM.OpenAudios.FileName;
end;

procedure TedtAudioInfo.eAuthorButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eAuthor, FAuthorId);
end;

procedure TedtAudioInfo.eAuthorKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbPeople, eAuthor, FAuthorId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FAuthorId := 0;
    eAuthor.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtAudioInfo.eLocalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfAll], eLocality, FLocalityId);
end;

procedure TedtAudioInfo.eLocalityKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindSiteDlg([gfAll], eLocality, FLocalityId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FLocalityId := 0;
    eLocality.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtAudioInfo.eLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eLongitude, eLatitude);
end;

procedure TedtAudioInfo.eLongitudeKeyPress(Sender: TObject; var Key: char);
const
  AllowedChars = ['0'..'9', ',', '.', '+', '-', #8, #13, #27];
var
  EditText: String;
  PosDecimal: Integer;
  DecimalValue: Extended;
begin
  FormKeyPress(Sender, Key);

  EditText := EmptyStr;
  PosDecimal := 0;
  DecimalValue := 0;

  if not (Key in AllowedChars) then
  begin
    Key := #0;
    Exit;
  end;

  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
    Exit;
  end;

  //if (Sender is TEdit) then
  //  EditText := TEdit(Sender).Text
  //else
  if (Sender is TModernEdit) then
    EditText := TModernEdit(Sender).Text
  else
  if (Sender is TModernEditButton) then
    EditText := TModernEditButton(Sender).Text;
  //else
  //if (Sender is TEditButton) then
  //  EditText := TEditButton(Sender).Text;
  PosDecimal := Pos(FormatSettings.DecimalSeparator, EditText);

  // Decimal separator
  if (Key in [',', '.']) then
  begin
    if (PosDecimal = 0) then
      Key := FormatSettings.DecimalSeparator
    else
      Key := #0;
    Exit;
  end;

  // Numeric signal
  if (Key in ['+', '-']) then
  begin
    if (Length(EditText) > 0) then
    begin
      if TryStrToFloat(EditText, DecimalValue) then
      begin
        if ((DecimalValue > 0) and (Key = '-')) or ((DecimalValue < 0) and (Key = '+')) then
          DecimalValue := DecimalValue * -1.0;
        EditText := FloatToStr(DecimalValue);

        //if (Sender is TEdit) then
        //begin
        //  TEdit(Sender).Text := EditText;
        //  TEdit(Sender).SelStart := Length(EditText);
        //end
        //else
        if (Sender is TModernEdit) then
        begin
          TModernEdit(Sender).Text := EditText;
          TModernEdit(Sender).SelStart := Length(EditText);
        end
        else
        if (Sender is TModernEditButton) then
        begin
          TModernEditButton(Sender).Text := EditText;
          TModernEditButton(Sender).SelStart := Length(EditText);
        //end
        //else
        //if (Sender is TEditButton) then
        //begin
        //  TEditButton(Sender).Text := EditText;
        //  TEditButton(Sender).SelStart := Length(EditText);
        end;
      end;
      Key := #0;
    end
    else
    begin
      if (Key = '+') then
        Key := #0;
    end;

    Exit;
  end;
end;

procedure TedtAudioInfo.eRecordingDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtAudioInfo.eRecordingTimeKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtAudioInfo.eTaxonButtonClick(Sender: TObject);
begin
  FindTaxonDlg([tfAll], eTaxon, True, FTaxonId);
end;

procedure TedtAudioInfo.eTaxonKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindTaxonDlg([tfAll], eTaxon, True, FTaxonId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FTaxonId := 0;
    eTaxon.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtAudioInfo.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  { SAVE = Ctrl + S }
  if (ssCtrl in Shift) and (Key = Ord('S')) then
  begin
    Key := 0;
    if not sbSave.Enabled then
      Exit;

    sbSaveClick(nil);
  end;
end;

procedure TedtAudioInfo.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtAudioInfo.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  FAuthorId := 0;
  FLocalityId := 0;
  FTaxonId := 0;
  FIndividualId := 0;
  FSurveyId := 0;
  FSightingId := 0;
  FSpecimenId := 0;

  with cbAudioType.Items do
  begin
    Clear;
    Add(rsAudioUnknown);
    Add(rsAudioSong);
    Add(rsAudioDuet);
    Add(rsAudioCall);
    Add(rsAudioAlarm);
    Add(rsAudioTerritorial);
    Add(rsAudioCourtship);
    Add(rsAudioAggression);
    Add(rsAudioContact);
    Add(rsAudioFlock);
    Add(rsAudioFlight);
    Add(rsAUdioNestling);
    Add(rsAudioNonVocal);
    Add(rsAudioEnvironmental);
    Add(rsAudioOther);
  end;

  with cbCoordinatePrecision.Items do
  begin
    Add(rsExactCoordinate);
    Add(rsApproximatedCoordinate);
    Add(rsReferenceCoordinate);
  end;

  cbPrecipitation.Items.Clear;
  cbPrecipitation.Items.Add(rsPrecipitationNone);
  cbPrecipitation.Items.Add(rsPrecipitationFog);
  cbPrecipitation.Items.Add(rsPrecipitationMist);
  cbPrecipitation.Items.Add(rsPrecipitationDrizzle);
  cbPrecipitation.Items.Add(rsPrecipitationRain);

  with cbLicenseType.Items do
  begin
    Add(rsLicenseCopyright);
    Add(rsLicenseCCBY);
    Add(rsLicenseCCBYSA);
    Add(rsLicenseCCBYND);
    Add(rsLicenseCCBYNC);
    Add(rsLicenseCCBYNCSA);
    Add(rsLicenseCCBYNCND);
    Add(rsLicenseCC0);
    Add(rsLicenseCommercial);
  end;

  if not FIsNew then
  begin
    GetRecord;
    MediaFileExists;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtAudioInfo.GetRecord;
begin
  txtOriginalFilename.Caption := FAudio.OriginalFilename;
  mSubtitle.Text := FAudio.Subtitle;
  FAuthorId := FAudio.AuthorId;
  eAuthor.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FAuthorId);
  eRecordingDate.Text := DateToStr(FAudio.RecordingDate);
  if FAudio.RecordingTime <> NullTime then
    eRecordingTime.Text := TimeToStr(FAudio.RecordingTime);
  case FAudio.AudioType of
    atUnknown:      cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioUnknown);
    atSong:         cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioSong);
    atDuet:         cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioDuet);
    atCall:         cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioCall);
    atAlarm:        cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioAlarm);
    atTerritorial:  cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioTerritorial);
    atCourtship:    cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioCourtship);
    atAggression:   cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioAggression);
    atContact:      cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioContact);
    atFlock:        cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioFlock);
    atFlight:       cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioFlight);
    atNestling:     cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAUdioNestling);
    atNonVocal:     cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioNonVocal);
    atEnvironmental: cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioEnvironmental);
    atOther:        cbAudioType.ItemIndex := cbAudioType.Items.IndexOf(rsAudioOther);
  else
    cbAudioType.ItemIndex := -1;
  end;
  FLocalityId := FAudio.LocalityId;
  eLocality.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FLocalityId);
  if (FAudio.Longitude <> 0) and (FAudio.Latitude <> 0) then
  begin
    eLongitude.Text := FloatToStr(FAudio.Longitude);
    eLatitude.Text := FloatToStr(FAudio.Latitude);
  end;
  case FAudio.CoordinatePrecision of
    cpExact:        cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsExactCoordinate);
    cpApproximated: cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsApproximatedCoordinate);
    cpReference:    cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsReferenceCoordinate);
  else
    cbCoordinatePrecision.ItemIndex := -1;
  end;
  FTaxonId := FAudio.TaxonId;
  eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
  FIndividualId := FAudio.IndividualId;
  FSightingId := FAudio.SightingId;
  FSpecimenId := FAudio.SpecimenId;
  eRecorderModel.Text := FAudio.RecorderModel;
  eMicModel.Text := FAudio.MicModel;
  eFilterModel.Text := FAudio.FilterModel;
  eRecordingContext.Text := FAudio.Context;
  eSubjectsTally.Value := FAudio.SubjectsTally;
  eDistance.Value := FAudio.Distance;
  eTemperature.Value := FAudio.Temperature;
  eCloudCover.Value := FAudio.CloudCover;
  case FAudio.Precipitation of
    wpNone:     cbPrecipitation.ItemIndex := cbPrecipitation.Items.IndexOf(rsPrecipitationNone);
    wpFog:      cbPrecipitation.ItemIndex := cbPrecipitation.Items.IndexOf(rsPrecipitationFog);
    wpMist:     cbPrecipitation.ItemIndex := cbPrecipitation.Items.IndexOf(rsPrecipitationMist);
    wpDrizzle:  cbPrecipitation.ItemIndex := cbPrecipitation.Items.IndexOf(rsPrecipitationDrizzle);
    wpRain:     cbPrecipitation.ItemIndex := cbPrecipitation.Items.IndexOf(rsPrecipitationRain);
  else
    cbPrecipitation.ItemIndex := -1;
  end;
  eWindSpeed.Value := FAudio.WindSpeedBft;
  eRelativeHumidity.Value := FAudio.RelativeHumidity;
  ckPlaybackUsed.Checked := FAudio.PlaybackUsed;
  eHabitat.Text := FAudio.Habitat;
  cbLicenseType.ItemIndex := cbLicenseType.Items.IndexOf(FAudio.LicenseType);
  if FAudio.LicenseYear > 0 then
    eLicenseYear.Text := IntToStr(FAudio.LicenseYear);
  eLicenseOwner.Text := FAudio.LicenseOwner;
  eLicenseNotes.Text := FAudio.LicenseNotes;
  eLicenseUri.Text := FAudio.LicenseUri;
end;

function TedtAudioInfo.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eRecordingDate.Text <> EmptyStr) then
    Result := True;
end;

procedure TedtAudioInfo.MediaFileExists;
var
  FullPath: String;
begin
  FullPath := CreateAbsolutePath(FAudio.FilePath, xSettings.MediaStorageFolder);
  if not FileExists(FullPath) then
  begin
    pHeader.Color := ActiveTheme.System.CriticalBG;
    txtOriginalFilename.Font.Color := ActiveTheme.System.CriticalFG;
    icoFileError.Hint := rsTitleFileNotFound;
    icoFileError.Visible := True;
  end
  else
  begin
    pHeader.Color := clDefault;
    txtOriginalFilename.Font.Color := clDefault;
    icoFileError.Hint := EmptyStr;
    icoFileError.Visible := False;
  end;
end;

procedure TedtAudioInfo.pmnNewLocalityClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TedtAudioInfo.pmnNewPersonClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TedtAudioInfo.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  case ValidateMediaFile of
    mrIgnore: ;
    mrNo:
    begin
      ModalResult := mrNo;
      Exit;
    end;
  end;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtAudioInfo.SetAudio(Value: TAudioData);
begin
  if Assigned(Value) then
    FAudio := Value;
end;

procedure TedtAudioInfo.SetRecord;
begin
  FAudio.Subtitle      := mSubtitle.Text;
  FAudio.AuthorId      := FAuthorId;
  FAudio.RecordingDate := TextToDate(eRecordingDate.Text);
  FAudio.RecordingTime := TextToTime(eRecordingTime.Text);
  FAudio.AudioType     := StrToAudioType(cbAudioType.Text);
  //FAudio.FilePath      := ExtractRelativePath(xSettings.AudiosFolder, eFilePath.Text);
  FAudio.LocalityId    := FLocalityId;
  FAudio.Longitude     := StrToFloatDef(eLongitude.Text, 0);
  FAudio.Latitude      := StrToFloatDef(eLatitude.Text, 0);
  FAudio.CoordinatePrecision := StrToCoordinatePrecision(cbCoordinatePrecision.Text);
  FAudio.TaxonId       := FTaxonId;
  FAudio.IndividualId  := FIndividualId;
  FAudio.SightingId    := FSightingId;
  FAudio.SpecimenId    := FSpecimenId;
  FAudio.RecorderModel := eRecorderModel.Text;
  FAudio.MicModel      := eMicModel.Text;
  FAudio.FilterModel   := eFilterModel.Text;
  FAudio.Context       := eRecordingContext.Text;
  FAudio.SubjectsTally := eSubjectsTally.ValueAsInteger;
  FAudio.Distance      := eDistance.Value;
  FAudio.Temperature   := eTemperature.Value;
  FAudio.CloudCover    := eCloudCover.ValueAsInteger;
  FAudio.Precipitation := StrToPrecipitation(cbPrecipitation.Text);
  FAudio.WindSpeedBft     := eWindSpeed.ValueAsInteger;
  FAudio.RelativeHumidity := eRelativeHumidity.Value;
  FAudio.PlaybackUsed     := ckPlaybackUsed.Checked;
  FAudio.Habitat          := eHabitat.Text;
  FAudio.LicenseType      := cbLicenseType.Text;
  FAudio.LicenseYear      := StrToIntDef(eLicenseYear.Text, 0);
  FAudio.LicenseOwner     := eLicenseOwner.Text;
  FAudio.LicenseNotes     := eLicenseNotes.Text;
  FAudio.LicenseUri       := eLicenseUri.Text;
end;

function TedtAudioInfo.ValidateFields: Boolean;
var
  Msgs: TStrings;
  Msg: String;
begin
  Result := True;
  Msgs := TStringList.Create;
  Msg := '';

  // Required fields
  if (eRecordingDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscDate]));
  //if (eFilePath.Text = EmptyStr) then
  //  Msgs.Add(Format(rsRequiredField, [rscFileName]));
  // Conditional required fields
  if (eLongitude.Text <> EmptyStr) and (eLatitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLatitude]));
  if (eLatitude.Text <> EmptyStr) and (eLongitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLongitude]));

  // Dates
  if (eRecordingDate.Text <> EmptyStr) then
    if ValidDate(eRecordingDate.Text, rscDate, Msgs) then
      IsFutureDate(StrToDate(eRecordingDate.Text), Today, rscDate, rsDateToday, Msgs);

  // Time
  if eRecordingTime.Text <> EmptyStr then
    ValidTime(eRecordingTime.Text, rscTime, Msgs);

  // Geographical coordinates
  if eLongitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLongitude.Text), -180.0, 180.0, rsLongitude, Msgs, Msg);
  if eLatitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLatitude.Text), -90.0, 90.0, rsLatitude, Msgs, Msg);

  // Files
  //if (eFilePath.Text <> EmptyStr) then
  //  if not FileExists(eFilePath.Text) then
  //    Msgs.Add(Format(rsErrorFileNotFound, [eFilePath.Text]));

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

function TedtAudioInfo.ValidateMediaFile: TModalResult;
var
  dlgTask: TTaskDialog;
  btnCustom: TTaskDialogBaseButtonItem;
  FullPath: String;
begin
  Result := mrNone;

  if (FAudio.FilePath = EmptyStr) then
    Exit;

  FullPath := ConcatPaths([xSettings.MediaStorageFolder, FAudio.FilePath]);
  if not FileExists(FullPath) then
  begin
    dlgTask := TTaskDialog.Create(nil);
    try
      dlgTask.Title := rsTitleFileNotFound;
      dlgTask.Caption := APP_NAME;
      dlgTask.Text := Format(rsPromptMediaFileNotFound, [FullPath]);
      dlgTask.MainIcon := tdiQuestion;
      dlgTask.Flags := dlgTask.Flags + [tfUseCommandLinks];
      dlgTask.CommonButtons := [];

      btnCustom := dlgTask.Buttons.Add;
      btnCustom.Caption := rsIgnoreAction;
      btnCustom.ModalResult := mrIgnore;

      btnCustom := dlgTask.Buttons.Add;
      btnCustom.Caption := rsDeleteRecordTitle;
      btnCustom.ModalResult := mrNo;

      if dlgTask.Execute then
        Result := dlgTask.ModalResult;
    finally
      dlgTask.Free;
    end;
  end;
end;

end.

