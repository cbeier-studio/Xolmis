{ Xolmis Sighting Editor dialog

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

unit uedt_sighting;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, Forms, Controls, Graphics, Dialogs, DateUtils, fpjson, jsonparser, LazDark,
  ExtCtrls, Character, StdCtrls, Menus, models_sightings, chipspanel,
  ModernPopupMenu, ModernPanel, ModernBitButton, ModernLabel, ModernEditButton, ModernComboBox, ModernDateEdit,
  ModernTimeEdit, ModernButton, ModernNumberBox, ModernEdit, ModernCheckBox, ModernMemo;

type

  { TedtSighting }

  TedtSighting = class(TForm)
    btnAddObserver: TModernBitButton;
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbCoordinatePrecision: TModernComboBox;
    cbFlightDirection: TModernComboBox;
    ckIsDoubtful: TModernCheckBox;
    ckIsInEbird: TModernCheckBox;
    ckNotSurveying: TModernCheckBox;
    eAdultsTally: TModernEdit;
    eBreedingStatus: TModernEditButton;
    eDate: TModernDateEdit;
    eDistance: TModernNumberBox;
    eFemalesTally: TModernEdit;
    eFlightHeight: TModernNumberBox;
    eImmaturesTally: TModernEdit;
    eIndividual: TModernEditButton;
    eLatitude: TModernEditButton;
    eLocality: TModernEditButton;
    eLongitude: TModernEditButton;
    eMackinnonListNumber: TModernEdit;
    eMalesTally: TModernEdit;
    eMethod: TModernEditButton;
    eNewCapturesTally: TModernNumberBox;
    eNotAgedTally: TModernEdit;
    eNotSexedTally: TModernEdit;
    eQuantity: TModernNumberBox;
    eRecapturesTally: TModernNumberBox;
    eSurvey: TModernEditButton;
    eTaxon: TModernEditButton;
    eTime: TModernTimeEdit;
    eUnbandedTally: TModernNumberBox;
    lblActivities: TModernLabel;
    lblAdultsTally: TModernLabel;
    lblBreedingStatus: TModernLabel;
    lblCoordinatesPrecision: TModernLabel;
    lblDate: TModernLabel;
    lblDetectionModes: TModernLabel;
    lblDistance: TModernLabel;
    lblDistance1: TModernLabel;
    lblEvidences: TModernLabel;
    lblFemalesTally: TModernLabel;
    lblFlightHeight: TModernLabel;
    lblHabitats: TModernLabel;
    lblImmaturesTally: TModernLabel;
    lblIndividual: TModernLabel;
    lblLatitude: TModernLabel;
    lblLocality: TModernLabel;
    lblLongitude: TModernLabel;
    lblMackinnonListNumber: TModernLabel;
    lblMalesTally: TModernLabel;
    lblMethod: TModernLabel;
    lblNewCapturesTally: TModernLabel;
    lblNotAgedTally: TModernLabel;
    lblNotes: TModernLabel;
    lblNotSexedTally: TModernLabel;
    lblObserver: TModernLabel;
    lblQuantity: TModernLabel;
    lblRecapturesTally: TModernLabel;
    lblSurvey: TModernLabel;
    lblTaxon: TModernLabel;
    lblTime: TModernLabel;
    lblUnbandedTally: TModernLabel;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pEvidencesChips: TChipsPanel;
    pActivitiesChips: TChipsPanel;
    pHabitatsChips: TChipsPanel;
    pDetectionModes: TPanel;
    pDetectionChips: TChipsPanel;
    pEvidences: TPanel;
    pActivities: TPanel;
    pHabitats: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewIndividual: TMenuItem;
    pmnNewLocality: TMenuItem;
    pmnNewMethod: TMenuItem;
    pmnNewPerson: TMenuItem;
    pmnNewSurvey: TMenuItem;
    pObserversToolbar: TPanel;
    pObserverChips: TChipsPanel;
    pCoordinatesPrecision: TPanel;
    pMethod: TPanel;
    pClient: TPanel;
    pCapturesRecapturesUnbanded: TPanel;
    pMalesFemalesNotSexed: TPanel;
    pAdultsImmaturesNotAged: TPanel;
    pInEbirdNotSurveying: TPanel;
    pNotes: TPanel;
    pDateTime: TPanel;
    pIndividual: TPanel;
    pObserver: TPanel;
    pFlightHeightDirection: TPanel;
    pSurvey: TModernPanel;
    pTaxon: TPanel;
    pLongitudeLatitude: TPanel;
    pBreedingMackinnon: TPanel;
    pLocality: TPanel;
    pQuantityDistance: TPanel;
    sbAddCustomTaxon: TModernButton;
    sbCancel: TModernBitButton;
    SBox: TScrollBox;
    sbSave: TModernBitButton;
    procedure btnAddObserverClick(Sender: TObject);
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eDateKeyPress(Sender: TObject; var Key: char);
    procedure eBreedingStatusButtonClick(Sender: TObject);
    procedure eIndividualButtonClick(Sender: TObject);
    procedure eIndividualEditingDone(Sender: TObject);
    procedure eIndividualKeyPress(Sender: TObject; var Key: char);
    procedure eLocalityButtonClick(Sender: TObject);
    procedure eLocalityKeyPress(Sender: TObject; var Key: char);
    procedure eLongitudeButtonClick(Sender: TObject);
    procedure eLongitudeKeyPress(Sender: TObject; var Key: char);
    procedure eMalesTallyKeyPress(Sender: TObject; var Key: char);
    procedure eMethodButtonClick(Sender: TObject);
    procedure eMethodChange(Sender: TObject);
    procedure eMethodKeyPress(Sender: TObject; var Key: char);
    procedure eNewCapturesTallyEditingDone(Sender: TObject);
    procedure eSurveyButtonClick(Sender: TObject);
    procedure eSurveyKeyPress(Sender: TObject; var Key: char);
    procedure eTaxonButtonClick(Sender: TObject);
    procedure eTaxonKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewIndividualClick(Sender: TObject);
    procedure pmnNewLocalityClick(Sender: TObject);
    procedure pmnNewMethodClick(Sender: TObject);
    procedure pmnNewPersonClick(Sender: TObject);
    procedure pmnNewSurveyClick(Sender: TObject);
    procedure sbAddCustomTaxonClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FSighting: TSighting;
    FSurveyId, FObserverId, FMethodId, FLocalityId, FTaxonId, FIndividualId: Integer;
    FCustomTaxonName: String;
    procedure SetSighting(Value: TSighting);
    procedure GetActivities;
    procedure GetDetectionModes;
    procedure GetEvidences;
    procedure GetHabitats;
    procedure GetObservers;
    procedure GetRecord;
    procedure SetDetectionModes;
    procedure SetEvidences;
    procedure SetHabitats;
    procedure SetActivities;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    procedure UpdateTaxonField;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property Sighting: TSighting read FSighting write SetSighting;
    property SurveyId: Integer read FSurveyId write FSurveyId;
    property IndividualId: Integer read FIndividualId write FIndividualId;
  end;

var
  edtSighting: TedtSighting;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_validations, utils_themes, utils_editdialogs,
  utils_gis, utils_conversions,
  data_types, data_consts, data_getvalue, data_columns, models_record_types, models_taxonomy,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtSighting }

procedure TedtSighting.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eSurvey.Images := DMM.iEditsDark;
  eTime.Images := DMM.iEditsDark;
  eMethod.Images := DMM.iEditsDark;
  eLocality.Images := DMM.iEditsDark;
  eLongitude.Images := DMM.iEditsDark;
  eLatitude.Images := DMM.iEditsDark;
  eDate.Images := DMM.iEditsDark;
  eTaxon.Images := DMM.iEditsDark;
  sbAddCustomTaxon.Images := DMM.iEditsDark;
  eIndividual.Images := DMM.iEditsDark;
  //eDetectionType.Images := DMM.iEditsDark;
  eBreedingStatus.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
  btnAddObserver.Images := DMM.iEditsDark;

  pObserverChips.DarkMode := True;
  pDetectionChips.DarkMode := True;
  pEvidencesChips.DarkMode := True;
  pHabitatsChips.DarkMode := True;
  pActivitiesChips.DarkMode := True;
end;

procedure TedtSighting.btnAddObserverClick(Sender: TObject);
begin
  if FindDlg(tbPeople, btnAddObserver, FObserverId) then
  begin
    pObserverChips.AddChip(GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId), IntToStr(FObserverId));
    xSettings.LastObserverId := FObserverId;
  end;
end;

procedure TedtSighting.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_SIGHTINGS);
end;

procedure TedtSighting.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtSighting.ControlEnter(Sender: TObject);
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

procedure TedtSighting.eBreedingStatusButtonClick(Sender: TObject);
begin
  BreedingDialog(eBreedingStatus);
end;

procedure TedtSighting.eDateKeyPress(Sender: TObject; var Key: char);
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

procedure TedtSighting.eIndividualButtonClick(Sender: TObject);
begin
  FindDlg(tbIndividuals, eIndividual, FIndividualId);
end;

procedure TedtSighting.eIndividualEditingDone(Sender: TObject);
begin
  if (FIndividualId > 0) then
    eQuantity.Value := 1;
end;

procedure TedtSighting.eIndividualKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbIndividuals, eIndividual, FIndividualId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FIndividualId := 0;
    eIndividual.Clear;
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

procedure TedtSighting.eLocalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfAll], eLocality, FLocalityId);
  if FLocalityId > 0 then
    xSettings.LastLocalityId := FLocalityId;
end;

procedure TedtSighting.eLocalityKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindSiteDlg([gfAll], eLocality, FLocalityId, Key);
    if FLocalityId > 0 then
      xSettings.LastLocalityId := FLocalityId;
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

procedure TedtSighting.eLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eLongitude, eLatitude);
end;

procedure TedtSighting.eLongitudeKeyPress(Sender: TObject; var Key: char);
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

procedure TedtSighting.eMalesTallyKeyPress(Sender: TObject; var Key: char);
const
  AllowedChars = ['0'..'9', 'X', 'x', #8, #13, #27];
var
  EditText: String;
  PosX: Integer;
begin
  EditText := '';

  FormKeyPress(Sender, Key);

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
  PosX := Pos('X', EditText);

  if (PosX > 0) and (Key in ['0'..'9']) then
  begin
    //if (Sender is TEdit) then
    //  TEdit(Sender).Clear
    //else
    if (Sender is TModernEdit) then
      TModernEdit(Sender).Clear
    else
    if (Sender is TModernEditButton) then
      TModernEditButton(Sender).Clear;
    //else
    //if (Sender is TEditButton) then
    //  TEditButton(Sender).Clear;
    //Key := #0;
    Exit;
  end;

  if (Key in ['X', 'x']) then
  begin
    //if (Sender is TEdit) then
    //  TEdit(Sender).Text := AnsiUpperCase(Key)
    //else
    if (Sender is TModernEdit) then
      TModernEdit(Sender).Text := AnsiUpperCase(Key)
    else
    if (Sender is TModernEditButton) then
      TModernEditButton(Sender).Text := AnsiUpperCase(Key);
    //else
    //if (Sender is TEditButton) then
    //  TEditButton(Sender).Text := AnsiUpperCase(Key);
    Key := #0;
    Exit;
  end;
end;

procedure TedtSighting.eMethodButtonClick(Sender: TObject);
begin
  FindDlg(tbMethods, eMethod, FMethodId);
  if FMethodId > 0 then
    xSettings.LastMethodId := FMethodId;
end;

procedure TedtSighting.eMethodChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtSighting.eMethodKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbMethods, eMethod, FMethodId, Key);
    if FMethodId > 0 then
      xSettings.LastMethodId := FMethodId;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FMethodId := 0;
    eMethod.Clear;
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

procedure TedtSighting.eNewCapturesTallyEditingDone(Sender: TObject);
begin
  //if (eNewCapturesTally.Value > 0) or (eRecapturesTally.Value > 0) or (eUnbandedTally.Value > 0) then
  //  ckCaptured.Checked := True;
end;

procedure TedtSighting.eSurveyButtonClick(Sender: TObject);
begin
  FindDlg(tbSurveys, eSurvey, FSurveyId);
end;

procedure TedtSighting.eSurveyKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbSurveys, eSurvey, FSurveyId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FSurveyId := 0;
    eSurvey.Clear;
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

procedure TedtSighting.eTaxonButtonClick(Sender: TObject);
begin
  if FindTaxonDlg([tfAll], eTaxon, True, FTaxonId) then
    FCustomTaxonName := EmptyStr;

  UpdateTaxonField;
end;

procedure TedtSighting.eTaxonKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    if FindTaxonDlg([tfAll], eTaxon, True, FTaxonId, Key) then
      FCustomTaxonName := EmptyStr;
    UpdateTaxonField;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FTaxonId := 0;
    FCustomTaxonName := EmptyStr;
    eTaxon.Clear;
    UpdateTaxonField;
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

procedure TedtSighting.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  { SAVE = Ctrl + S }
  if (ssCtrl in Shift) and (Key = Ord('S')) then
  begin
    Key := 0;
    //if not (dsLink.State in [dsInsert, dsEdit]) then
    if not sbSave.Enabled then
      Exit;

    sbSaveClick(nil);
  end;
end;

procedure TedtSighting.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtSighting.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  pSurvey.Visible := FSurveyId = 0;
  pIndividual.Visible := FIndividualId = 0;

  with cbCoordinatePrecision.Items do
  begin
    Add(rsExactCoordinate);
    Add(rsApproximatedCoordinate);
    Add(rsReferenceCoordinate);
  end;

  pObserverChips.BeginUpdate;
  pDetectionChips.BeginUpdate;
  pEvidencesChips.BeginUpdate;
  pHabitatsChips.BeginUpdate;
  pActivitiesChips.BeginUpdate;
  try
    pDetectionChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
    pDetectionChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
    pDetectionChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
    pDetectionChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
    pDetectionChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
    pDetectionChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
    with pDetectionChips do
    begin
      AddChip(rsDetectionVisual, 'visual');
      AddChip(rsDetectionSong, 'song');
      AddChip(rsDetectionCall, 'call');
      AddChip(rsDetectionWingFlapping, 'wing_flapping');
      AddChip(rsDetectionDrumming, 'drumming');
      AddChip(rsDetectionCapture, 'capture');
      AddChip(rsDetectionRemote, 'remote');
      AddChip(rsDetectionTrack, 'track');
      AddChip(rsDetectionOther, 'other');
    end;

    pEvidencesChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
    pEvidencesChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
    pEvidencesChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
    pEvidencesChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
    pEvidencesChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
    pEvidencesChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
    with pEvidencesChips do
    begin
      AddChip(rsEvidencePhoto, 'photo');
      AddChip(rsEvidenceAudio, 'audio');
      AddChip(rsEvidenceVideo, 'video');
      AddChip(rsEvidenceCapture, 'capture');
      AddChip(rsEvidenceSample, 'sample');
      AddChip(rsEvidenceOther, 'other');
    end;

    pHabitatsChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
    pHabitatsChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
    pHabitatsChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
    pHabitatsChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
    pHabitatsChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
    pHabitatsChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
    with pHabitatsChips do
    begin
      AddChip(rsHabitatForest, 'forest');
      AddChip(rsHabitatWoods, 'woods');
      AddChip(rsHabitatSavanna, 'savanna');
      AddChip(rsHabitatShrubs, 'shrubs');
      AddChip(rsHabitatGrassland, 'grassland');
      AddChip(rsHabitatWetland, 'wetland');
      AddChip(rsHabitatCoastal, 'coastal');
      AddChip(rsHabitatMarine, 'marine');
      AddChip(rsHabitatMangrove, 'mangrove');
      AddChip(rsHabitatFreshwater, 'freshwater');
      AddChip(rsHabitatCropland, 'cropland');
      AddChip(rsHabitatUrban, 'urban');
      AddChip(rsHabitatRocky, 'rocky');
      AddChip(rsHabitatDesert, 'desert');
      AddChip(rsHabitatOther, 'other');
    end;

    pActivitiesChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
    pActivitiesChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
    pActivitiesChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
    pActivitiesChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
    pActivitiesChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
    pActivitiesChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
    with pActivitiesChips do
    begin
      AddChip(rsActivityResting, 'resting');
      AddChip(rsActivityFeeding, 'feeding');
      AddChip(rsActivityPreening, 'preening');
      AddChip(rsActivityFlying, 'flying');
      AddChip(rsActivityWalking, 'walking');
      AddChip(rsActivitySwimming, 'swimming');
      AddChip(rsActivityVocalizing, 'vocalizing');
      AddChip(rsActivitySocial, 'social');
      AddChip(rsActivityCourtship, 'courtship');
      AddChip(rsActivityNestBuilding, 'nesting');
      AddChip(rsActivityIncubationBroodCare, 'brooding');
      AddChip(rsActivityTerritorial, 'territorial');
      AddChip(rsActivityVigilance, 'vigilance');
      AddChip(rsActivityPredatorAvoidance, 'predator');
      AddChip(rsActivityOther, 'other');
    end;

    if FIsNew then
    begin
      Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionSighting)]);
      if not DateIsNull(FSighting.SightingDate) then
        eDate.Text := DateToStr(FSighting.SightingDate)
      else
        eDate.Text := DateToStr(Today);
      if FSighting.MethodId > 0 then
      begin
        FMethodId := FSighting.MethodId;
        eMethod.Text := GetName(TBL_METHODS, COL_METHOD_NAME, COL_METHOD_ID, FMethodId);
      end;
      if FSighting.LocalityId > 0 then
      begin
        FLocalityId := FSighting.LocalityId;
        eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
      end;
      if FSighting.TaxonId > 0 then
      begin
        FTaxonId := FSighting.TaxonId;
        eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
      end;

      if (FSighting.LocalityId = 0) and (xSettings.RememberCollectionInfo) then
      begin
        FSighting.LocalityId := xSettings.LastLocalityId;
        FLocalityId := FSighting.LocalityId;
        eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
      end;
      if (FObserverId = 0) and (xSettings.RememberCollectionInfo) then
      begin
        //FObserverId := xSettings.LastObserverId;
        FObserverId := xSettings.LastObserverId;
        //FObserverId := FSighting.ObserverId;
        //eObserver.Text := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId);
      end;
      if (FSighting.MethodId = 0) and (xSettings.RememberCollectionInfo) then
      begin
        FSighting.MethodId := xSettings.LastMethodId;
        FMethodId := FSighting.MethodId;
        eMethod.Text := GetName(TBL_METHODS, COL_METHOD_NAME, COL_METHOD_ID, FMethodId);
      end;
    end
    else
    begin
      Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionSighting)]);
      GetRecord;
      sbSave.Enabled := IsRequiredFilled;
    end;
  finally
    pObserverChips.EndUpdate;
    pDetectionChips.EndUpdate;
    pEvidencesChips.EndUpdate;
    pHabitatsChips.EndUpdate;
    pActivitiesChips.EndUpdate;
  end;
end;

procedure TedtSighting.GetActivities;
var
  Arr: TJSONArray;
  i: Integer;
  Value: String;
begin
  with pActivitiesChips do
  begin
    if FSighting.Activities = EmptyStr then
      FSighting.Activities := '[]';
    Arr := GetJSON(FSighting.Activities) as TJSONArray;
    try
      for i := 0 to Arr.Count - 1 do
      begin
        Value := Arr.Strings[i];

        SelectByID(Value);
      end;
    finally
      Arr.Free;
    end;
  end;
end;

procedure TedtSighting.GetDetectionModes;
var
  Arr: TJSONArray;
  i: Integer;
  Value: String;
begin
  with pDetectionChips do
  begin
    if FSighting.DetectionModes = EmptyStr then
      FSighting.DetectionModes := '[]';
    Arr := GetJSON(FSighting.DetectionModes) as TJSONArray;
    try
      for i := 0 to Arr.Count - 1 do
      begin
        Value := Arr.Strings[i];

        SelectByID(Value);
      end;
    finally
      Arr.Free;
    end;
  end;
end;

procedure TedtSighting.GetEvidences;
var
  Arr: TJSONArray;
  i: Integer;
  Value: String;
begin
  with pEvidencesChips do
  begin
    if FSighting.Evidences = EmptyStr then
      FSighting.Evidences := '[]';
    Arr := GetJSON(FSighting.Evidences) as TJSONArray;
    try
      for i := 0 to Arr.Count - 1 do
      begin
        Value := Arr.Strings[i];

        SelectByID(Value);
      end;
    finally
      Arr.Free;
    end;
  end;
end;

procedure TedtSighting.GetHabitats;
var
  Arr: TJSONArray;
  i: Integer;
  Value: String;
begin
  with pHabitatsChips do
  begin
    if FSighting.Habitats = EmptyStr then
      FSighting.Habitats := '[]';
    Arr := GetJSON(FSighting.Habitats) as TJSONArray;
    try
      for i := 0 to Arr.Count - 1 do
      begin
        Value := Arr.Strings[i];

        SelectByID(Value);
      end;
    finally
      Arr.Free;
    end;
  end;
end;

procedure TedtSighting.GetObservers;
var
  Qry: TSQLQuery;
begin
  Qry := nil;
  pObserverChips.ClearSelection;
  pObserverChips.ClearChips;

  pObserverChips.SelectedBorderDark := clHighlight;
  pObserverChips.SelectedBorderLight := clHighlight;

  if FSighting.SurveyId > 0 then
  begin
    Qry := TSQLQuery.Create(nil);
    with Qry, SQL do
    try
      DataBase := DMM.sqlCon;

      // Get observers from survey
      Add('SELECT st.person_id, p.abbreviation AS person_name FROM survey_team AS st');
      Add('LEFT JOIN people AS p ON st.person_id = p.person_id');
      Add('WHERE (st.survey_id = :survey_id) AND (st.active_status = 1)');
      Add('ORDER BY person_name ASC');
      ParamByName('survey_id').AsInteger := FSighting.SurveyId;
      Open;
      if not IsEmpty then
      begin
        First;
        while not EOF do
        begin
          pObserverChips.AddChip(FieldByName('person_name').AsString, FieldByName('person_id').AsString);
          Next;
        end;
        Close;

        Clear;
        Add('SELECT so.person_id, p.abbreviation AS person_name FROM sighting_observers AS so');
        Add('LEFT JOIN people AS p ON so.person_id = p.person_id');
        Add('WHERE (so.sighting_id = :sighting_id) AND (so.active_status = 1)');
        Add('ORDER BY person_name ASC');
        ParamByName('sighting_id').AsInteger := FSighting.Id;
        Open;
        if not IsEmpty then
        begin
          First;
          while not EOF do
          begin
            pObserverChips.SelectByCaption(FieldByName('person_name').AsString);
            Next;
          end;
        end
        else
        begin
          if (pObserverChips.SelectedChips.Count = 0) and (FObserverId > 0) and (xSettings.RememberCollectionInfo) then
            pObserverChips.SelectByCaption(GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId));
        end;
        Close;
      end
      else
      begin
        Close;

        pObserverChips.Selectable := False;
        pObserversToolbar.Visible := True;

        Clear;
        Add('SELECT so.person_id, p.abbreviation AS person_name FROM sighting_observers AS so');
        Add('LEFT JOIN people AS p ON so.person_id = p.person_id');
        Add('WHERE (so.sighting_id = :sighting_id) AND (so.active_status = 1)');
        Add('ORDER BY person_name ASC');
        ParamByName('sighting_id').AsInteger := FSighting.Id;
        Open;
        if not IsEmpty then
        begin
          First;
          while not EOF do
          begin
            pObserverChips.AddChip(FieldByName('person_name').AsString, FieldByName('person_id').AsString);
            Next;
          end;
        end
        else
        begin
          if (FObserverId > 0) and (xSettings.RememberCollectionInfo) then
            pObserverChips.AddChip(GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId), IntToStr(FObserverId));
        end;
        Close;
      end;
    finally
      FreeAndNil(Qry);
    end;
  end
  else
  begin
    pObserverChips.Selectable := False;
    pObserversToolbar.Visible := True;

    Qry := TSQLQuery.Create(nil);
    with Qry, SQL do
    try
      DataBase := DMM.sqlCon;

      Add('SELECT so.person_id, p.abbreviation AS person_name FROM sighting_observers AS so');
      Add('LEFT JOIN people AS p ON so.person_id = p.person_id');
      Add('WHERE (so.sighting_id = :sighting_id) AND (so.active_status = 1)');
      Add('ORDER BY person_name ASC');
      ParamByName('sighting_id').AsInteger := FSighting.Id;
      Open;
      if not IsEmpty then
      begin
        First;
        while not EOF do
        begin
          pObserverChips.AddChip(FieldByName('person_name').AsString, FieldByName('person_id').AsString);
          //pObserverChips.SelectByCaption(FieldByName('person_name').AsString);
          Next;
        end;
      end
      else
      begin
        if (pObserverChips.Chips.Count = 0) and (FObserverId > 0) and (xSettings.RememberCollectionInfo) then
          pObserverChips.AddChip(GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId), IntToStr(FObserverId));
      end;
      Close;
    finally
      FreeAndNil(Qry);
    end;
  end;

  if pObserverChips.Selectable then
    lblObserver.Caption := rsObserversSelect
  else
    lblObserver.Caption := rsObserversAddRemove;
end;

procedure TedtSighting.GetRecord;
begin
  FSurveyId := FSighting.SurveyId;
  eSurvey.Text := GetName(TBL_SURVEYS, COL_FULL_NAME, COL_SURVEY_ID, FSurveyId);
  //FObserverId := FSighting.ObserverId;
  //eObserver.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FObserverId);
  GetObservers;
  FMethodId := FSighting.MethodId;
  eMethod.Text := GetName(TBL_METHODS, COL_METHOD_NAME, COL_METHOD_ID, FMethodId);
  FLocalityId := FSighting.LocalityId;
  eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
  if (FSighting.Longitude <> 0.0) or (FSighting.Latitude <> 0.0) then
  begin
    eLongitude.Text := FloatToStr(FSighting.Longitude);
    eLatitude.Text := FloatToStr(FSighting.Latitude);
  end;
  case FSighting.CoordinatePrecision of
    cpExact:        cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsExactCoordinate);
    cpApproximated: cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsApproximatedCoordinate);
    cpReference:    cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsReferenceCoordinate);
  else
    cbCoordinatePrecision.ItemIndex := -1;
  end;
  if not DateIsNull(FSighting.SightingDate) then
    eDate.Text := DateToStr(FSighting.SightingDate);
  if (FSighting.SightingTime <> NullTime) then
    eTime.Text := FormatDateTime('hh:nn', FSighting.SightingTime);
  FTaxonId := FSighting.TaxonId;
  FCustomTaxonName := FSighting.CustomTaxonName;
  if (FCustomTaxonName <> EmptyStr) then
    eTaxon.Text := FCustomTaxonName
  else
    eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
  FIndividualId := FSighting.IndividualId;
  eIndividual.Text := GetName(TBL_INDIVIDUALS, COL_FULL_NAME, COL_INDIVIDUAL_ID, FIndividualId);
  eQuantity.Value := FSighting.SubjectTally;
  eDistance.Value := FSighting.SubjectDistance;
  eFlightHeight.Value := FSighting.FlightHeight;
  cbFlightDirection.ItemIndex := cbFlightDirection.Items.IndexOf(FSighting.FlightDirection);
  eBreedingStatus.Text := FSighting.BreedingStatus;
  if (FSighting.MackinnonListNumber > 0) then
    eMackinnonListNumber.Text := IntToStr(FSighting.MackinnonListNumber);
  GetDetectionModes;
  GetEvidences;
  GetHabitats;
  GetActivities;
  eNewCapturesTally.Value := FSighting.NewCapturesTally;
  eRecapturesTally.Value := FSighting.RecapturesTally;
  eUnbandedTally.Value := FSighting.UnbandedTally;
  eAdultsTally.Text := FSighting.AdultsTally;
  eImmaturesTally.Text := FSighting.ImmatureTally;
  eNotAgedTally.Text := FSighting.NotAgedTally;
  eMalesTally.Text := FSighting.MalesTally;
  eFemalesTally.Text := FSighting.FemalesTally;
  eNotSexedTally.Text := FSighting.NotSexedTally;
  ckIsInEbird.Checked := FSighting.IsOnEbird;
  ckNotSurveying.Checked := FSighting.OutOfSample;
  ckIsDoubtful.Checked := FSighting.IsDoubtful;
  mNotes.Text := FSighting.Notes;
end;

function TedtSighting.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (FLocalityId > 0) and
    (FMethodId > 0) and
    ((FTaxonId > 0) or (FCustomTaxonName <> EmptyStr)) and
    (eDate.Text <> EmptyStr) then
    Result := True;
end;

procedure TedtSighting.pmnNewIndividualClick(Sender: TObject);
begin
  EditIndividual(DMG.qIndividuals, True);
end;

procedure TedtSighting.pmnNewLocalityClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TedtSighting.pmnNewMethodClick(Sender: TObject);
begin
  EditMethod(DMG.qMethods, True);
end;

procedure TedtSighting.pmnNewPersonClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TedtSighting.pmnNewSurveyClick(Sender: TObject);
begin
  EditSurvey(DMG.qSurveys, 0, True);
end;

procedure TedtSighting.sbAddCustomTaxonClick(Sender: TObject);
var
  strInput: String;
begin
  if FCustomTaxonName <> EmptyStr then
    strInput := FCustomTaxonName
  else
    strInput := ' ';

  if (FTaxonId > 0) then
    if MsgDlg(rsTemporaryTaxonName, rsReplaceTaxonWithCustomTaxonPrompt, mtConfirmation) = False then
      Exit;

  if not QueryDlg(rsTemporaryTaxonName, rsInformTemporaryTaxonName, strInput, strInput) then
    Exit;

  if strInput <> EmptyStr then
  begin
    FTaxonId := 0;
    FCustomTaxonName := strInput;
    eTaxon.Text := FCustomTaxonName;
  end;

  UpdateTaxonField;
end;

procedure TedtSighting.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtSighting.SetActivities;
var
  Arr: TJSONArray;
  I: Integer;
  Chip: TChip;
begin
  Arr := TJSONArray.Create;
  try
    for I := 0 to pActivitiesChips.GetSelectedChips.Count - 1 do
    begin
      Chip := TChip(pActivitiesChips.GetSelectedChips[I]);
      Arr.Add(Chip.ID);
    end;

    FSighting.Activities := Arr.AsJSON;
  finally
    Arr.Free;
  end;
end;

procedure TedtSighting.SetDetectionModes;
var
  Arr: TJSONArray;
  I: Integer;
  Chip: TChip;
begin
  Arr := TJSONArray.Create;
  try
    for I := 0 to pDetectionChips.GetSelectedChips.Count - 1 do
    begin
      Chip := TChip(pDetectionChips.GetSelectedChips[I]);
      Arr.Add(Chip.ID);
    end;

    FSighting.DetectionModes := Arr.AsJSON;
  finally
    Arr.Free;
  end;
end;

procedure TedtSighting.SetEvidences;
var
  Arr: TJSONArray;
  I: Integer;
  Chip: TChip;
begin
  Arr := TJSONArray.Create;
  try
    for I := 0 to pEvidencesChips.GetSelectedChips.Count - 1 do
    begin
      Chip := TChip(pEvidencesChips.GetSelectedChips[I]);
      Arr.Add(Chip.ID);
    end;

    FSighting.Evidences := Arr.AsJSON;
  finally
    Arr.Free;
  end;
end;

procedure TedtSighting.SetHabitats;
var
  Arr: TJSONArray;
  I: Integer;
  Chip: TChip;
begin
  Arr := TJSONArray.Create;
  try
    for I := 0 to pHabitatsChips.GetSelectedChips.Count - 1 do
    begin
      Chip := TChip(pHabitatsChips.GetSelectedChips[I]);
      Arr.Add(Chip.ID);
    end;

    FSighting.Habitats := Arr.AsJSON;
  finally
    Arr.Free;
  end;
end;

procedure TedtSighting.SetRecord;
begin
  FSighting.SurveyId            := FSurveyId;
  //FSighting.ObserverId          := FObserverId;
  FSighting.MethodId            := FMethodId;
  FSighting.LocalityId          := FLocalityId;
  FSighting.Longitude           := StrToFloatDef(eLongitude.Text, 0.0);
  FSighting.Latitude            := StrToFloatDef(eLatitude.Text, 0.0);
  FSighting.CoordinatePrecision := StrToCoordinatePrecision(cbCoordinatePrecision.Text);
  FSighting.SightingDate        := StrToDateDef(eDate.Text, NullDate);
  FSighting.SightingTime        := StrToTimeDef(eTime.Text, NullTime);
  FSighting.TaxonId             := FTaxonId;
  FSighting.CustomTaxonName     := FCustomTaxonName;
  FSighting.IndividualId        := FIndividualId;
  FSighting.SubjectTally        := eQuantity.ValueAsInteger;
  FSighting.SubjectDistance     := eDistance.Value;
  FSighting.FlightHeight        := eFlightHeight.Value;
  FSighting.FlightDirection     := cbFlightDirection.Text;
  FSighting.BreedingStatus      := eBreedingStatus.Text;
  FSighting.MackinnonListNumber := StrToIntDef(eMackinnonListNumber.Text, 0);
  SetDetectionModes;
  SetEvidences;
  SetHabitats;
  SetActivities;
  FSighting.NewCapturesTally    := eNewCapturesTally.ValueAsInteger;
  FSighting.RecapturesTally     := eRecapturesTally.ValueAsInteger;
  FSighting.UnbandedTally       := eUnbandedTally.ValueAsInteger;
  FSighting.AdultsTally         := eAdultsTally.Text;
  FSighting.ImmatureTally       := eImmaturesTally.Text;
  FSighting.NotAgedTally        := eNotAgedTally.Text;
  FSighting.MalesTally          := eMalesTally.Text;
  FSighting.FemalesTally        := eFemalesTally.Text;
  FSighting.NotSexedTally       := eNotSexedTally.Text;
  FSighting.IsOnEbird           := ckIsInEbird.Checked;
  FSighting.OutOfSample         := ckNotSurveying.Checked;
  FSighting.IsDoubtful          := ckIsDoubtful.Checked;
  FSighting.Notes               := mNotes.Text;
end;

procedure TedtSighting.SetSighting(Value: TSighting);
begin
  if Assigned(Value) then
    FSighting := Value;
end;

procedure TedtSighting.UpdateTaxonField;
begin
  if (FCustomTaxonName <> EmptyStr) then
    eTaxon.Font.Color := ActiveTheme.System.CriticalFG
  else
    eTaxon.Font.Color := clDefault;
end;

function TedtSighting.ValidateFields: Boolean;
var
  Msgs: TStrings;
  Msg: String;
begin
  Result := True;
  Msg := EmptyStr;
  Msgs := TStringList.Create;

  // Required fields
  if (FTaxonId = 0) and (FCustomTaxonName = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscTaxon]));
  if (FMethodId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscMethod]));
  if (FLocalityId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscLocality]));
  if (eDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscDate]));
  // Conditional required fields
  if (eLongitude.Text <> EmptyStr) and (eLatitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLatitude]));
  if (eLatitude.Text <> EmptyStr) and (eLongitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLongitude]));
  if (FMethodId > 0) then
  begin
    if (FMethodId = GetMethodKey(rsMobileMackinnonList)) and (eMackinnonListNumber.Text = EmptyStr) then
      Msgs.Add(Format(rsRequiredField, [rscMackinnonList]));
  end;

  // Dates
  if eDate.Text <> EmptyStr then
    ValidDate(eDate.Text, rscDate, Msgs);

  // Time
  if eTime.Text <> EmptyStr then
    ValidTime(eTime.Text, rscTime, Msgs);

  // Geographical coordinates
  if eLongitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLongitude.Text), -180.0, 180.0, rscLongitude, Msgs, Msg);
  if eLatitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLatitude.Text), -90.0, 90.0, rscLatitude, Msgs, Msg);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

