{ Xolmis Nest Editor dialog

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

unit uedt_nest;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Character, DB, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls, Menus, LazDark,
  ModernPopupMenu, ModernPanel, ModernBitButton, ModernLabel, ModernButton, ModernEditButton, ModernEdit,
  ModernComboBox, ModernDateEdit, ModernMemo, ModernNumberBox, models_breeding;

type

  { TedtNest }

  TedtNest = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbCoordinatePrecision: TModernComboBox;
    cbLossCause: TModernComboBox;
    cbNestFate: TModernComboBox;
    cbNestShape: TModernComboBox;
    cbSupportType: TModernComboBox;
    eActiveDays: TModernNumberBox;
    eBuildingDays: TModernNumberBox;
    eCenterDistance: TModernNumberBox;
    eEdgeDistance: TModernNumberBox;
    eExternalHeight: TModernNumberBox;
    eExternalMaxDiameter: TModernNumberBox;
    eExternalMinDiameter: TModernNumberBox;
    eFieldNumber: TModernEdit;
    eFoundDate: TModernDateEdit;
    eHeightAboveGround: TModernNumberBox;
    eIncubatingDays: TModernNumberBox;
    eInternalHeight: TModernNumberBox;
    eInternalMaxDiameter: TModernNumberBox;
    eInternalMinDiameter: TModernNumberBox;
    eLastDate: TModernDateEdit;
    eLatitude: TModernEditButton;
    eLocality: TModernEditButton;
    eLongitude: TModernEditButton;
    eNestCover: TModernNumberBox;
    eNestlingDays: TModernNumberBox;
    eObserver: TModernEditButton;
    eOtherSupport: TModernEdit;
    ePlantDbh: TModernNumberBox;
    ePlantHeight: TModernNumberBox;
    ePlantMaxDiameter: TModernNumberBox;
    ePlantMinDiameter: TModernNumberBox;
    eProductivity: TModernNumberBox;
    eProject: TModernEditButton;
    eSupportPlant1: TModernEditButton;
    eSupportPlant2: TModernEditButton;
    eTaxon: TModernEditButton;
    lblActiveDays: TModernLabel;
    lblCenterDistance: TModernLabel;
    lblConstructionDays: TModernLabel;
    lblCoordinatesPrecision: TModernLabel;
    lblDescription: TModernLabel;
    lblEdgeDistance: TModernLabel;
    lblExternalHeight: TModernLabel;
    lblExternalMaxDiameter: TModernLabel;
    lblExternalMinDiameter: TModernLabel;
    lblFieldNumber: TModernLabel;
    lblFoundDate: TModernLabel;
    lblHeightAboveGround: TModernLabel;
    lblIncubationDays: TModernLabel;
    lblInternalHeight: TModernLabel;
    lblInternalMaxDiameter: TModernLabel;
    lblInternalMinDiameter: TModernLabel;
    lblLastDate: TModernLabel;
    lblLatitude: TModernLabel;
    lblLocality: TModernLabel;
    lblLongitude: TModernLabel;
    lblLossCause: TModernLabel;
    lblNestCover: TModernLabel;
    lblNestCover1: TModernLabel;
    lblNestFate: TModernLabel;
    lblNestlingDays: TModernLabel;
    lblNestShape: TModernLabel;
    lblNotes: TModernLabel;
    lblObserver: TModernLabel;
    lblOtherSupport: TModernLabel;
    lblPlantDbh: TModernLabel;
    lblPlantHeight: TModernLabel;
    lblPlantMaxDiameter: TModernLabel;
    lblPlantMinDiameter: TModernLabel;
    lblProductivity: TModernLabel;
    lblProject: TModernLabel;
    lblSupportPlant1: TModernLabel;
    lblSupportPlant2: TModernLabel;
    lblSupportType: TModernLabel;
    lblTaxon: TModernLabel;
    mDescription: TModernMemo;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pCoordinatesPrecision: TPanel;
    pClient: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewBotanicTaxon: TMenuItem;
    pmnNewLocality: TMenuItem;
    pmnNewPerson: TMenuItem;
    pmnNewProject: TMenuItem;
    pNotes: TPanel;
    pDescription: TPanel;
    pFieldNumberFate: TPanel;
    pObserver: TPanel;
    pExternalDiameter: TPanel;
    pLossCause: TPanel;
    pSupportPlant2: TPanel;
    pNestCover: TPanel;
    pProductivity: TPanel;
    pSupportPlant1: TPanel;
    pOtherSupport: TPanel;
    pTaxon: TPanel;
    pInternalDiameter: TPanel;
    pEdgeCenterDistance: TPanel;
    pInternalExternalHeight: TPanel;
    pDateFoundLast: TPanel;
    pLongLat: TPanel;
    pTypeHeight: TPanel;
    pPlantHeightDbh: TPanel;
    pPlantDiameter: TPanel;
    pConstructionIncubationDays: TPanel;
    pNestlingActiveDays: TPanel;
    pLocality: TPanel;
    pProject: TPanel;
    sbAddCustomTaxon: TModernButton;
    sbCancel: TModernBitButton;
    SBox: TScrollBox;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure cbSupportTypeSelect(Sender: TObject);
    procedure eFieldNumberKeyPress(Sender: TObject; var Key: char);
    procedure eLocalityButtonClick(Sender: TObject);
    procedure eLocalityKeyPress(Sender: TObject; var Key: char);
    procedure eLongitudeButtonClick(Sender: TObject);
    procedure eLongitudeKeyPress(Sender: TObject; var Key: char);
    procedure eObserverButtonClick(Sender: TObject);
    procedure eObserverKeyPress(Sender: TObject; var Key: char);
    procedure eProjectButtonClick(Sender: TObject);
    procedure eProjectKeyPress(Sender: TObject; var Key: char);
    procedure eSupportPlant1ButtonClick(Sender: TObject);
    procedure eSupportPlant1KeyPress(Sender: TObject; var Key: char);
    procedure eSupportPlant2ButtonClick(Sender: TObject);
    procedure eSupportPlant2KeyPress(Sender: TObject; var Key: char);
    procedure eTaxonButtonClick(Sender: TObject);
    procedure eTaxonChange(Sender: TObject);
    procedure eTaxonKeyPress(Sender: TObject; var Key: char);
    procedure FormCreate(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewBotanicTaxonClick(Sender: TObject);
    procedure pmnNewLocalityClick(Sender: TObject);
    procedure pmnNewPersonClick(Sender: TObject);
    procedure pmnNewProjectClick(Sender: TObject);
    procedure sbAddCustomTaxonClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FNest: TNest;
    FTaxonId, FProjectId, FObserverId, FLocalityId: Integer;
    FSupportPlant1Id, FSupportPlant2Id: Integer;
    FCustomTaxonName: String;
    procedure SetNest(Value: TNest);
    procedure GetRecord;
    procedure SetRecord;
    published
    procedure ApplyDarkMode;
    private
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    procedure UpdateTaxonField;
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property Nest: TNest read FNest write SetNest;
  end;

var
  edtNest: TedtNest;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_validations, utils_editdialogs, utils_gis,
  utils_conversions, utils_themes,
  data_types, data_consts, data_getvalue, data_columns, models_taxonomy, models_record_types,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtNest }

procedure TedtNest.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eTaxon.Images := DMM.iEditsDark;
  sbAddCustomTaxon.Images := DMM.iEditsDark;
  eFoundDate.Images := DMM.iEditsDark;
  eLastDate.Images := DMM.iEditsDark;
  eProject.Images := DMM.iEditsDark;
  eObserver.Images := DMM.iEditsDark;
  eLocality.Images := DMM.iEditsDark;
  eLongitude.Images := DMM.iEditsDark;
  eLatitude.Images := DMM.iEditsDark;
  eSupportPlant1.Images := DMM.iEditsDark;
  eSupportPlant2.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtNest.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_NESTS);
end;

procedure TedtNest.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtNest.cbSupportTypeSelect(Sender: TObject);
begin
  if cbSupportType.ItemIndex = cbSupportType.Items.Count - 1 then
    pOtherSupport.Visible := True
  else
    pOtherSupport.Visible := False;
end;

procedure TedtNest.ControlEnter(Sender: TObject);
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

procedure TedtNest.eFieldNumberKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNest.eLocalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfAll], eLocality, FLocalityId);
  if FLocalityId > 0 then
    xSettings.LastLocalityId := FLocalityId;
end;

procedure TedtNest.eLocalityKeyPress(Sender: TObject; var Key: char);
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

procedure TedtNest.eLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eLongitude, eLatitude);
end;

procedure TedtNest.eLongitudeKeyPress(Sender: TObject; var Key: char);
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

procedure TedtNest.eObserverButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eObserver, FObserverId);
  if FObserverId > 0 then
    xSettings.LastObserverId := FObserverId;
end;

procedure TedtNest.eObserverKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbPeople, eObserver, FObserverId, Key);
    if FObserverId > 0 then
      xSettings.LastObserverId := FObserverId;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FObserverId := 0;
    eObserver.Clear;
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

procedure TedtNest.eProjectButtonClick(Sender: TObject);
begin
  FindDlg(tbProjects, eProject, FProjectId);
end;

procedure TedtNest.eProjectKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbProjects, eProject, FProjectId, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FProjectId := 0;
    eProject.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNest.eSupportPlant1ButtonClick(Sender: TObject);
begin
  FindBotanicDlg([tfAll], eSupportPlant1, FSupportPlant1Id);
end;

procedure TedtNest.eSupportPlant1KeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindBotanicDlg([tfAll], eSupportPlant1, FSupportPlant1Id, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FSupportPlant1Id := 0;
    eSupportPlant1.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNest.eSupportPlant2ButtonClick(Sender: TObject);
begin
  FindBotanicDlg([tfAll], eSupportPlant2, FSupportPlant2Id);
end;

procedure TedtNest.eSupportPlant2KeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindBotanicDlg([tfAll], eSupportPlant2, FSupportPlant2Id, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FSupportPlant2Id := 0;
    eSupportPlant2.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNest.eTaxonButtonClick(Sender: TObject);
begin
  if FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], eTaxon, True, FTaxonId) then
    FCustomTaxonName := EmptyStr;

  UpdateTaxonField;
end;

procedure TedtNest.eTaxonChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtNest.eTaxonKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    if FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], eTaxon, True, FTaxonId, Key) then
      FCustomTaxonName := EmptyStr;
    UpdateTaxonField;
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FTaxonId := 0;
    FCustomTaxonName := EmptyStr;
    eTaxon.Clear;
    UpdateTaxonField;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNest.FormCreate(Sender: TObject);
begin
  with cbCoordinatePrecision.Items do
  begin
    Add(rsExactCoordinate);
    Add(rsApproximatedCoordinate);
    Add(rsReferenceCoordinate);
  end;

  cbNestFate.Items.CommaText := '"' + rsNestLost + '","' + rsNestSuccess + '","' + rsNestUnknown + '"';
  cbSupportType.Items.CommaText := '"' + rsSupportGround + '","' +
    rsSupportHerbBush + '","' + rsSupportBranchFork + '","' + rsSupportLeaves + '","' +
    rsSupportLedge + '","' + rsSupportRockCliff + '","' + rsSupportRavine + '","' + rsSupportNestBox + '","' +
    rsSupportAnthropic + '","' + rsSupportOther + '"';
  cbNestShape.Items.CommaText := '"' + rsNestShapeScrape + '","' + rsNestShapeCup + '","' +
    rsNestShapePlate + '","' + rsNestShapeSphere + '","' + rsNestShapePendent + '","' +
    rsNestShapePlatform + '","' + rsNestShapeMound + '","' + rsNestShapeBurrow + '","' + rsNestShapeCavity + '"';
  cbLossCause.Items.CommaText := '"' + rsLossUnknown + '","' +
    rsLossPredation + '","' + rsLossParasitism + '","' + rsLossDisease + '","' +
    rsLossWeather + '","' + rsLossFire + '","' + rsLossAbandonment + '","' + rsLossPollution + '","' +
    rsLossHumanDisturbance + '","' + rsLossImproperManagement + '"';
end;

procedure TedtNest.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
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

procedure TedtNest.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtNest.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionNest)]);
    if FNest.TaxonId > 0 then
    begin
      FTaxonId := FNest.TaxonId;
      eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
    end;

    if (FNest.LocalityId = 0) and (xSettings.RememberCollectionInfo) then
    begin
      FNest.LocalityId := xSettings.LastLocalityId;
      FLocalityId := FNest.LocalityId;
      eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
    end;
    if (FNest.ObserverId = 0) and (xSettings.RememberCollectionInfo) then
    begin
      FNest.ObserverId := xSettings.LastObserverId;
      FObserverId := FNest.ObserverId;
      eObserver.Text := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId);
    end;
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionNest)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;

  sBox.VertScrollBar.Position := 0;

  eTaxon.SetFocus;

end;

procedure TedtNest.GetRecord;
begin
  FTaxonId := FNest.TaxonId;
  FCustomTaxonName := FNest.CustomTaxonName;
  if (FCustomTaxonName <> EmptyStr) then
    eTaxon.Text := FCustomTaxonName
  else
    eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
  eFieldNumber.Text := FNest.FieldNumber;
  case FNest.NestFate of
    nfLoss:     cbNestFate.ItemIndex := cbNestFate.Items.IndexOf(rsNestLost);
    nfSuccess:  cbNestFate.ItemIndex := cbNestFate.Items.IndexOf(rsNestSuccess);
    nfUnknown:  cbNestFate.ItemIndex := cbNestFate.Items.IndexOf(rsNestUnknown);
  end;
  if not DateIsNull(FNest.FoundDate) then
    eFoundDate.Text := DateToStr(FNest.FoundDate);
  if not DateIsNull(FNest.LastDate) then
    eLastDate.Text := DateToStr(FNest.LastDate);
  FProjectId := FNest.ProjectId;
  eProject.Text := GetName(TBL_PROJECTS, COL_SHORT_TITLE, COL_PROJECT_ID, FProjectId);
  FObserverId := FNest.ObserverId;
  eObserver.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FObserverId);
  FLocalityId := FNest.LocalityId;
  eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
  if (FNest.Longitude <> 0) and (FNest.Latitude <> 0) then
  begin
    eLongitude.Text := FloatToStr(FNest.Longitude);
    eLatitude.Text := FloatToStr(FNest.Latitude);
  end;
  case FNest.CoordinatePrecision of
    cpExact:        cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsExactCoordinate);
    cpApproximated: cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsApproximatedCoordinate);
    cpReference:    cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsReferenceCoordinate);
  else
    cbCoordinatePrecision.ItemIndex := -1;
  end;
  mDescription.Text := FNest.Description;
  eProductivity.Value := FNest.NestProductivity;
  case FNest.NestShape of
    'SC': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapeScrape);
    'CP': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapeCup);
    'PT': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapePlate);
    'SP': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapeSphere);
    'PD': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapePendent);
    'PL': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapePlatform);
    'MN': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapeMound);
    'BR': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapeBurrow);
    'CV': cbNestShape.ItemIndex := cbNestShape.Items.IndexOf(rsNestShapeCavity);
  end;
  case FNest.LossCause of
    nlcUnknown:             cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossUnknown);
    nlcPredation:           cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossPredation);
    nlcParasitism:          cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossParasitism);
    nlcDisease:             cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossDisease);
    nlcWeather:             cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossWeather);
    nlcFire:                cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossFire);
    nlcAbandonment:         cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossAbandonment);
    nlcPollution:           cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossPollution);
    nlcHumanDisturbance:    cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossHumanDisturbance);
    nlcImproperManagement:  cbLossCause.ItemIndex := cbLossCause.Items.IndexOf(rsLossImproperManagement);
  end;
  case FNest.SupportType of
    'G': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportGround);
    'H': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportHerbBush);
    'F': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportBranchFork);
    'L': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportLeaves);
    'D': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportLedge);
    'C': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportRockCliff);
    'R': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportRavine);
    'B': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportNestBox);
    'A': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportAnthropic);
    'O': cbSupportType.ItemIndex := cbSupportType.Items.IndexOf(rsSupportOther);
  end;
  eHeightAboveGround.Value := FNest.HeightAboveGround;
  FSupportPlant1Id := FNest.SupportPlant1Id;
  eSupportPlant1.Text := GetName(TBL_BOTANIC_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FSupportPlant1Id);
  FSupportPlant2Id := FNest.SupportPlant2Id;
  eSupportPlant2.Text := GetName(TBL_BOTANIC_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FSupportPlant2Id);
  eOtherSupport.Text := FNest.OtherSupport;
  ePlantHeight.Value := FNest.PlantHeight;
  ePlantDbh.Value := FNest.PlantDbh;
  ePlantMaxDiameter.Value := FNest.PlantMaxDiameter;
  ePlantMinDiameter.Value := FNest.PlantMinDiameter;
  eBuildingDays.Value := FNest.BuildingDays;
  eIncubatingDays.Value := FNest.IncubationDays;
  eNestlingDays.Value := FNest.NestlingDays;
  eActiveDays.Value := FNest.ActiveDays;
  eInternalMinDiameter.Value := FNest.InternalMinDiameter;
  eInternalMaxDiameter.Value := FNest.InternalMaxDiameter;
  eExternalMinDiameter.Value := FNest.ExternalMinDiameter;
  eExternalMaxDiameter.Value := FNest.ExternalMaxDiameter;
  eInternalHeight.Value := FNest.InternalHeight;
  eExternalHeight.Value := FNest.ExternalHeight;
  eEdgeDistance.Value := FNest.EdgeDistance;
  eCenterDistance.Value := FNest.CenterDistance;
  eNestCover.Value := FNest.NestCover;
  mNotes.Text := FNest.Notes;
end;

function TedtNest.IsRequiredFilled: Boolean;
begin
  Result := False;

  //if (dsLink.DataSet.FieldByName('field_number').AsString <> EmptyStr) and
  //  (dsLink.DataSet.FieldByName('taxon_id').AsInteger <> 0) and
  //  (dsLink.DataSet.FieldByName('observer_id').AsInteger <> 0) and
  //  (dsLink.DataSet.FieldByName('locality_id').AsInteger <> 0) then
  if (eFieldNumber.Text <> EmptyStr) and
    ((FTaxonId > 0) or (FCustomTaxonName <> EmptyStr)) and
    (FObserverId > 0) and
    (FLocalityId > 0) then
    Result := True;
end;

procedure TedtNest.pmnNewBotanicTaxonClick(Sender: TObject);
begin
  EditBotanicTaxon(DMG.qBotany, True);
end;

procedure TedtNest.pmnNewLocalityClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TedtNest.pmnNewPersonClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TedtNest.pmnNewProjectClick(Sender: TObject);
begin
  EditProject(DMG.qProjects, True);
end;

procedure TedtNest.sbAddCustomTaxonClick(Sender: TObject);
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

procedure TedtNest.sbSaveClick(Sender: TObject);
begin
  // Data validation
  if not ValidateFields then
    Exit;

  // Workaround to not post zero value when it is null
  //with dsLink.DataSet do
  //begin
  //  if (FieldByName('longitude').AsFloat = 0.0) and (FieldByName('latitude').AsFloat = 0.0)
  //  then
  //  begin
  //    FieldByName('longitude').Clear;
  //    FieldByName('latitude').Clear;
  //  end;
  //end;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtNest.SetNest(Value: TNest);
begin
  if Assigned(Value) then
    FNest := Value;
end;

procedure TedtNest.SetRecord;
begin
  FNest.TaxonId     := FTaxonId;
  FNest.CustomTaxonName := FCustomTaxonName;
  FNest.FieldNumber := eFieldNumber.Text;
  FNest.NestFate := StrToNestFate(cbNestFate.Text);
  FNest.FoundDate         := StrToDateDef(eFoundDate.Text, NullDate);
  FNest.LastDate          := StrToDateDef(eLastDate.Text, NullDate);
  FNest.ProjectId         := FProjectId;
  FNest.ObserverId        := FObserverId;
  FNest.LocalityId        := FLocalityId;
  FNest.Longitude         := StrToFloatDef(eLongitude.Text, 0);
  FNest.Latitude          := StrToFloatDef(eLatitude.Text, 0);
  FNest.CoordinatePrecision := StrToCoordinatePrecision(cbCoordinatePrecision.Text);
  FNest.Description       := mDescription.Text;
  FNest.NestProductivity  := eProductivity.ValueAsInteger;
  FNest.NestShape := StrToNestShape(cbNestShape.Text);
  FNest.LossCause := StrToLossCause(cbLossCause.Text);
  FNest.SupportType := StrToSupportType(cbSupportType.Text);
  FNest.HeightAboveGround   := eHeightAboveGround.Value;
  FNest.SupportPlant1Id     := FSupportPlant1Id;
  FNest.SupportPlant2Id     := FSupportPlant2Id;
  FNest.OtherSupport        := eOtherSupport.Text;
  FNest.PlantHeight         := ePlantHeight.Value;
  FNest.PlantDbh            := ePlantDbh.Value;
  FNest.PlantMaxDiameter    := ePlantMaxDiameter.Value;
  FNest.PlantMinDiameter    := ePlantMinDiameter.Value;
  FNest.BuildingDays    := eBuildingDays.Value;
  FNest.IncubationDays      := eIncubatingDays.Value;
  FNest.NestlingDays        := eNestlingDays.Value;
  FNest.ActiveDays          := eActiveDays.Value;
  FNest.InternalMinDiameter := eInternalMinDiameter.Value;
  FNest.InternalMaxDiameter := eInternalMaxDiameter.Value;
  FNest.ExternalMinDiameter := eExternalMinDiameter.Value;
  FNest.ExternalMaxDiameter := eExternalMaxDiameter.Value;
  FNest.InternalHeight      := eInternalHeight.Value;
  FNest.ExternalHeight      := eExternalHeight.Value;
  FNest.EdgeDistance        := eEdgeDistance.Value;
  FNest.CenterDistance      := eCenterDistance.Value;
  FNest.NestCover           := eNestCover.ValueAsInteger;
  FNest.Notes               := mNotes.Text;
end;

procedure TedtNest.UpdateTaxonField;
begin
  if (FCustomTaxonName <> EmptyStr) then
    eTaxon.Font.Color := ActiveTheme.System.CriticalFG
  else
    eTaxon.Font.Color := clDefault;
end;

function TedtNest.ValidateFields: Boolean;
var
  Msgs: TStrings;
  Msg: String;
begin
  Result := True;
  Msg := EmptyStr;
  Msgs := TStringList.Create;

  // Required fields
  if (eFieldNumber.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscFieldNumber]));
  if (FTaxonId = 0) and (FCustomTaxonName = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscTaxon]));
  if (FObserverId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscObserver]));
  if (FLocalityId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscLocality]));
  // Conditional required fields
  if (eLongitude.Text <> EmptyStr) and (eLatitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLatitude]));
  if (eLatitude.Text <> EmptyStr) and (eLongitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLongitude]));
  if (cbSupportType.ItemIndex = cbSupportType.Items.Count - 1) then
    Msgs.Add(Format(rsRequiredField, [rscOtherSupport]));
  if (cbNestFate.ItemIndex = 0) and (cbLossCause.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscLossCause]));

  // Dates
  if eFoundDate.Text <> EmptyStr then
    ValidDate(eFoundDate.Text, rsDateFound, Msgs);
  if eLastDate.Text <> EmptyStr then
    ValidDate(eLastDate.Text, rsDateLast, Msgs);

  // Geographical coordinates
  if eLongitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLongitude.Text), -180.0, 180.0, rsLongitude, Msgs, Msg);
  if eLatitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLatitude.Text), -90.0, 90.0, rsLatitude, Msgs, Msg);

  // Unique fields
  if (eFieldNumber.Text <> EmptyStr) then
    RecordDuplicated(tbNests, COL_NEST_ID, COL_FIELD_NUMBER, eFieldNumber.Text, FNest.Id, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

