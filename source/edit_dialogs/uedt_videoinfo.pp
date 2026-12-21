{ Xolmis Video Info Editor dialog

  Copyright (C) 2025 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit uedt_videoinfo;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, Forms, Controls, Graphics, Dialogs, DateUtils, LazFileUtils, StdCtrls, ExtCtrls, Menus, LazDark,
  ModernPopupMenu, ModernPanel, ModernBitButton, ModernLabel, ModernMemo, ModernEditButton,
  ModernDateEdit, ModernTimeEdit, ModernComboBox, ModernEdit, ModernNumberBox, Character, models_media;

type

  { TedtVideoInfo }

  TedtVideoInfo = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbCoordinatePrecision: TModernComboBox;
    cbLicenseType: TModernComboBox;
    cbVideoType: TModernComboBox;
    eAuthor: TModernEditButton;
    eCameraModel: TModernEdit;
    eDistance: TModernNumberBox;
    eHabitat: TModernEdit;
    eLatitude: TModernEditButton;
    eLicenseNotes: TModernEdit;
    eLicenseOwner: TModernEdit;
    eLicenseUri: TModernEdit;
    eLicenseYear: TModernEdit;
    eLocality: TModernEditButton;
    eLongitude: TModernEditButton;
    eRecordingContext: TModernEdit;
    eRecordingDate: TModernDateEdit;
    eRecordingTime: TModernTimeEdit;
    eTaxon: TModernEditButton;
    icoFileError: TImage;
    lblAuthor: TModernLabel;
    lblCameraModel: TModernLabel;
    lblCoordinatesPrecision: TModernLabel;
    lblDistance: TModernLabel;
    lblDistance1: TModernLabel;
    lblHabitat: TModernLabel;
    lblLatitude: TModernLabel;
    lblLicenseNotes: TModernLabel;
    lblLicenseOwner: TModernLabel;
    lblLicenseType: TModernLabel;
    lblLicenseUri: TModernLabel;
    lblLicenseYear: TModernLabel;
    lblLocality: TModernLabel;
    lblLongitude: TModernLabel;
    lblNotes1: TModernLabel;
    lblRecordingContext: TModernLabel;
    lblRecordingDate: TModernLabel;
    lblRecordingTime: TModernLabel;
    lblTaxon: TModernLabel;
    lblVideoType: TModernLabel;
    mSubtitle: TModernMemo;
    pBottom: TModernPanel;
    pCoordinatesPrecision: TPanel;
    pHeader: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewLocality: TMenuItem;
    pmnNewPerson: TMenuItem;
    pVideoType: TPanel;
    pAuthor: TPanel;
    pClient: TPanel;
    pDateTime: TPanel;
    pHabitat: TPanel;
    pLicenseNotes: TPanel;
    pLicenseOwner: TPanel;
    pLicenseTypeYear: TPanel;
    pLicenseUri: TPanel;
    pLocality: TPanel;
    pLongitudeLatitude: TPanel;
    pCameraModel: TPanel;
    pRecordingContext: TPanel;
    pDistance: TPanel;
    pSubtitle: TPanel;
    pTaxon: TPanel;
    sbCancel: TModernBitButton;
    SBox: TScrollBox;
    sbSave: TModernBitButton;
    txtOriginalFilename: TModernLabel;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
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
    procedure eFilePathButtonClick(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewLocalityClick(Sender: TObject);
    procedure pmnNewPersonClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FVideo: TVideoData;
    FAuthorId, FLocalityId, FTaxonId, FIndividualId, FCaptureId: Integer;
    FSurveyId, FSightingId, FNestId, FNestRevisionId: Integer;
    procedure SetVideo(Value: TVideoData);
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
    property Video: TVideoData read FVideo write SetVideo;
    property TaxonId: Integer read FTaxonId write FTaxonId;
    property LocalityId: Integer read FLocalityId write FLocalityId;
    property IndividualId: Integer read FIndividualId write FIndividualId;
    property CaptureId: Integer read FCaptureId write FCaptureId;
    property SurveyId: Integer read FSurveyId write FSurveyId;
    property SightingId: Integer read FSightingId write FSightingId;
    property NestId: Integer read FNestId write FNestId;
    property NestRevisionId: Integer read FNestRevisionId write FNestRevisionId;
  end;

var
  edtVideoInfo: TedtVideoInfo;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_conversions, utils_editdialogs, utils_gis,
  utils_validations, utils_themes,
  data_types, data_consts, data_getvalue, data_columns,
  models_record_types, models_taxonomy,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtVideoInfo }

procedure TedtVideoInfo.ApplyDarkMode;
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

procedure TedtVideoInfo.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_VIDEOS);
end;

procedure TedtVideoInfo.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtVideoInfo.ControlEnter(Sender: TObject);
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

procedure TedtVideoInfo.eAuthorButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eAuthor, FAuthorId);
end;

procedure TedtVideoInfo.eAuthorKeyPress(Sender: TObject; var Key: char);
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

procedure TedtVideoInfo.eLocalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfAll], eLocality, FLocalityId);
end;

procedure TedtVideoInfo.eLocalityKeyPress(Sender: TObject; var Key: char);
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

procedure TedtVideoInfo.eLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eLongitude, eLatitude);
end;

procedure TedtVideoInfo.eLongitudeKeyPress(Sender: TObject; var Key: char);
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

procedure TedtVideoInfo.eRecordingDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtVideoInfo.eRecordingTimeKeyPress(Sender: TObject; var Key: char);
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

procedure TedtVideoInfo.eTaxonButtonClick(Sender: TObject);
begin
  FindTaxonDlg([tfAll], eTaxon, True, FTaxonId);
end;

procedure TedtVideoInfo.eTaxonKeyPress(Sender: TObject; var Key: char);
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

procedure TedtVideoInfo.eFilePathButtonClick(Sender: TObject);
begin
  //DMM.OpenVideos.InitialDir := xSettings.LastPathUsed;
  //if DMM.OpenVideos.Execute then
  //  eFilePath.Text := DMM.OpenVideos.FileName;
end;

procedure TedtVideoInfo.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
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

procedure TedtVideoInfo.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtVideoInfo.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  FAuthorId := 0;
  FLocalityId := 0;
  FTaxonId := 0;
  FIndividualId := 0;
  FCaptureId := 0;
  FSurveyId := 0;
  FSightingId := 0;
  FNestId := 0;
  FNestRevisionId := 0;

  with cbVideoType.Items do
  begin
    Clear;
    Add(rsVideoUnknown);
    Add(rsVideoGeneral);
    Add(rsVideoForaging);
    Add(rsVideoVocalizing);
    Add(rsVideoCourtship);
    Add(rsVideoAggression);
    Add(rsVideoSocial);
    Add(rsVideoParentalCare);
    Add(rsVideoNestBuilding);
    Add(rsVideoIncubation);
    Add(rsVideoNestlings);
    Add(rsVideoFlight);
    Add(rsVideoLocomotion);
    Add(rsVideoHygiene);
    Add(rsVideoPredation);
    Add(rsVideoMortality);
    Add(rsVideoEnvironmental);
    Add(rsVideoFieldwork);
    Add(rsVideoOther);
  end;

  with cbCoordinatePrecision.Items do
  begin
    Add(rsExactCoordinate);
    Add(rsApproximatedCoordinate);
    Add(rsReferenceCoordinate);
  end;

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

procedure TedtVideoInfo.GetRecord;
begin
  txtOriginalFilename.Caption := FVideo.OriginalFilename;
  mSubtitle.Text := FVideo.Subtitle;
  FAuthorId := FVideo.AuthorId;
  eAuthor.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FAuthorId);
  eRecordingDate.Text := DateToStr(FVideo.RecordingDate);
  if FVideo.RecordingTime <> NullTime then
    eRecordingTime.Text := TimeToStr(FVideo.RecordingTime);
  case FVideo.VideoType of
    vtUnknown:      cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoUnknown);
    vtGeneral:      cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoGeneral);
    vtForaging:     cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoForaging);
    vtVocalizing:   cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoVocalizing);
    vtCourtship:    cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoCourtship);
    vtAggression:   cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoAggression);
    vtSocial:       cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoSocial);
    vtParentalCare: cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoParentalCare);
    vtNestBuilding: cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoNestBuilding);
    vtIncubation:   cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoIncubation);
    vtNestlings:    cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoNestlings);
    vtFlight:       cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoFlight);
    vtLocomotion:   cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoLocomotion);
    vtHygiene:      cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoHygiene);
    vtPredation:    cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoPredation);
    vtMortality:    cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoMortality);
    vtEnvironmental: cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoEnvironmental);
    vtFieldwork:    cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoFieldwork);
    vtOther:        cbVideoType.ItemIndex := cbVideoType.Items.IndexOf(rsVideoOther);
  else
    cbVideoType.ItemIndex := -1;
  end;
  FLocalityId := FVideo.LocalityId;
  eLocality.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FLocalityId);
  if (FVideo.Longitude <> 0) and (FVideo.Latitude <> 0) then
  begin
    eLongitude.Text := FloatToStr(FVideo.Longitude);
    eLatitude.Text := FloatToStr(FVideo.Latitude);
  end;
  case FVideo.CoordinatePrecision of
    cpExact:        cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsExactCoordinate);
    cpApproximated: cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsApproximatedCoordinate);
    cpReference:    cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsReferenceCoordinate);
  else
    cbCoordinatePrecision.ItemIndex := -1;
  end;
  FTaxonId := FVideo.TaxonId;
  eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
  FIndividualId := FVideo.IndividualId;
  FCaptureId := FVideo.CaptureId;
  FSurveyId := FVideo.SurveyId;
  FSightingId := FVideo.SightingId;
  FNestId := FVideo.NestId;
  FNestRevisionId := FVideo.NestRevisionId;
  eCameraModel.Text := FVideo.CameraModel;
  eRecordingContext.Text := FVideo.Context;
  eDistance.Value := FVideo.Distance;
  eHabitat.Text := FVideo.Habitat;
  cbLicenseType.ItemIndex := cbLicenseType.Items.IndexOf(FVideo.LicenseType);
  if FVideo.LicenseYear > 0 then
    eLicenseYear.Text := IntToStr(FVideo.LicenseYear);
  eLicenseOwner.Text := FVideo.LicenseOwner;
  eLicenseNotes.Text := FVideo.LicenseNotes;
  eLicenseUri.Text := FVideo.LicenseUri;
end;

function TedtVideoInfo.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eRecordingDate.Text <> EmptyStr) then
    Result := True;
end;

procedure TedtVideoInfo.MediaFileExists;
var
  FullPath: String;
begin
  FullPath := CreateAbsolutePath(FVideo.FilePath, xSettings.MediaStorageFolder);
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

procedure TedtVideoInfo.pmnNewLocalityClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TedtVideoInfo.pmnNewPersonClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TedtVideoInfo.sbSaveClick(Sender: TObject);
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

procedure TedtVideoInfo.SetRecord;
begin
  FVideo.Subtitle       := mSubtitle.Text;
  FVideo.AuthorId       := FAuthorId;
  FVideo.RecordingDate  := TextToDate(eRecordingDate.Text);
  FVideo.RecordingTime  := TextToTime(eRecordingTime.Text);
  FVideo.VideoType      := StrToVideoType(cbVideoType.Text);
  //FVideo.FilePath       := ExtractRelativePath(xSettings.VideosFolder, eFilePath.Text);
  FVideo.LocalityId     := FLocalityId;
  FVideo.Longitude      := StrToFloatDef(eLongitude.Text, 0);
  FVideo.Latitude       := StrToFloatDef(eLatitude.Text, 0);
  FVideo.CoordinatePrecision := StrToCoordinatePrecision(cbCoordinatePrecision.Text);
  FVideo.TaxonId        := FTaxonId;
  FVideo.IndividualId   := FIndividualId;
  FVideo.CaptureId      := FCaptureId;
  FVideo.SurveyId       := FSurveyId;
  FVideo.SightingId     := FSightingId;
  FVideo.NestId         := FNestId;
  FVideo.NestRevisionId := FNestRevisionId;
  FVideo.CameraModel    := eCameraModel.Text;
  FVideo.Context        := eRecordingContext.Text;
  FVideo.Distance       := eDistance.Value;
  FVideo.Habitat        := eHabitat.Text;
  FVideo.LicenseType    := cbLicenseType.Text;
  FVideo.LicenseYear    := StrToIntDef(eLicenseYear.Text, 0);
  FVideo.LicenseOwner   := eLicenseOwner.Text;
  FVideo.LicenseNotes   := eLicenseNotes.Text;
  FVideo.LicenseUri     := eLicenseUri.Text;
end;

procedure TedtVideoInfo.SetVideo(Value: TVideoData);
begin
  if Assigned(Value) then
    FVideo := Value;
end;

function TedtVideoInfo.ValidateFields: Boolean;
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

function TedtVideoInfo.ValidateMediaFile: TModalResult;
var
  dlgTask: TTaskDialog;
  btnCustom: TTaskDialogBaseButtonItem;
  FullPath: String;
begin
  Result := mrNone;

  if (FVideo.FilePath = EmptyStr) then
    Exit;

  FullPath := ConcatPaths([xSettings.MediaStorageFolder, FVideo.FilePath]);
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

