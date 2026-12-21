{ Xolmis Institution Editor dialog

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

unit uedt_institution;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, EditBtn, SysUtils, Character, DB, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls, Buttons, Menus,
  ModernPopupMenu, ModernPanel, ModernBitButton, ModernLabel, ModernEdit, ModernEditButton, ModernMemo, LazDark,
  models_institutions;

type

  { TedtInstitution }

  TedtInstitution = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    eAbbreviation: TModernEdit;
    eAddress: TModernEdit;
    eComplement: TModernEdit;
    eCountry: TModernEditButton;
    eEmail: TModernEdit;
    eFullname: TModernEdit;
    eManagerName: TModernEdit;
    eMunicipality: TModernEditButton;
    eNeighborhood: TModernEdit;
    ePhone: TModernEdit;
    ePostalCode: TModernEdit;
    eState: TModernEditButton;
    lblAbbreviation: TModernLabel;
    lblAbbreviation1: TModernLabel;
    lblAddress: TModernLabel;
    lblComplement: TModernLabel;
    lblCountry: TModernLabel;
    lblEmail: TModernLabel;
    lblFullname: TModernLabel;
    lblManagerName: TModernLabel;
    lblMunicipality: TModernLabel;
    lblNeighborhood: TModernLabel;
    lblNotes: TModernLabel;
    lblPhone: TModernLabel;
    lblPhone1: TModernLabel;
    lblPostalCode: TModernLabel;
    lblPostalCode1: TModernLabel;
    lblState: TModernLabel;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pClient: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewToponym: TMenuItem;
    pNotes: TPanel;
    pComplement: TPanel;
    pAddress: TPanel;
    pNeighborhood: TPanel;
    pManagerName: TPanel;
    pEmail: TPanel;
    pFullname: TPanel;
    pPhone: TPanel;
    pAbbreviation: TPanel;
    pPostalCode: TPanel;
    pMunicipality: TPanel;
    pState: TPanel;
    pCountry: TPanel;
    sbCancel: TModernBitButton;
    SBox: TScrollBox;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eCountryButtonClick(Sender: TObject);
    procedure eCountryKeyPress(Sender: TObject; var Key: char);
    procedure eFullnameChange(Sender: TObject);
    procedure eFullnameKeyPress(Sender: TObject; var Key: char);
    procedure eMunicipalityButtonClick(Sender: TObject);
    procedure eMunicipalityKeyPress(Sender: TObject; var Key: char);
    procedure eStateButtonClick(Sender: TObject);
    procedure eStateKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewToponymClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FInstitution: TInstitution;
    FMunicipalityId, FCountyId, FStateId, FCountryId: Integer;
    procedure SetInstitution(Value: TInstitution);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
    procedure GetStateCountry(Sender: TObject);
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property Institution: TInstitution read FInstitution write SetInstitution;
  end;

var
  edtInstitution: TedtInstitution;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_validations, utils_editdialogs,
  data_types, data_getvalue, data_consts, data_columns, models_record_types, models_geo,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtInstitution }

procedure TedtInstitution.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eMunicipality.Images := DMM.iEditsDark;
  eState.Images := DMM.iEditsDark;
  eCountry.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtInstitution.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_INSTITUTIONS);
end;

procedure TedtInstitution.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtInstitution.ControlEnter(Sender: TObject);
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
    SBox.VertScrollBar.Position := SBox.VertScrollBar.Position + R.Top - 8 - lblMunicipality.Height;
end;

procedure TedtInstitution.eCountryButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfCountries], eCountry, FCountryId, '', COL_SITE_NAME);
end;

procedure TedtInstitution.eCountryKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindSiteDlg([gfCountries], eCountry, FCountryId, Key, COL_SITE_NAME);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FCountryId := 0;
    eCountry.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtInstitution.eFullnameChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtInstitution.eFullnameKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtInstitution.eMunicipalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfCities], eMunicipality, FMunicipalityId, '', COL_SITE_NAME);
  GetStateCountry(Sender);
end;

procedure TedtInstitution.eMunicipalityKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindSiteDlg([gfCities], eMunicipality, FMunicipalityId, Key, COL_SITE_NAME);
    GetStateCountry(Sender);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FMunicipalityId := 0;
    eMunicipality.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtInstitution.eStateButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfStates], eState, FStateId, '', COL_SITE_NAME);
  GetStateCountry(Sender);
end;

procedure TedtInstitution.eStateKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindSiteDlg([gfStates], eState, FStateId, Key, COL_SITE_NAME);
    GetStateCountry(Sender);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FStateId := 0;
    eState.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtInstitution.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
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

procedure TedtInstitution.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtInstitution.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionInstitution)]);
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionInstitution)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtInstitution.GetRecord;
begin
  eFullname.Text := FInstitution.FullName;
  eAbbreviation.Text := FInstitution.Abbreviation;
  ePostalCode.Text := FInstitution.PostalCode;
  eAddress.Text := FInstitution.Address1;
  eComplement.Text := FInstitution.Address2;
  eNeighborhood.Text := FInstitution.Neighborhood;
  FMunicipalityId := FInstitution.MunicipalityId;
  eMunicipality.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FMunicipalityId);
  FStateId := FInstitution.StateId;
  eState.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FStateId);
  FCountryId := FInstitution.CountryId;
  eCountry.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FCountryId);
  eManagerName.Text := FInstitution.ManagerName;
  eEmail.Text := FInstitution.Email;
  ePhone.Text := FInstitution.Phone;
  mNotes.Text := FInstitution.Notes;
end;

procedure TedtInstitution.GetStateCountry(Sender: TObject);
var
  FSiteRepo: TSiteRepository;
  FSite: TSite;
begin
  if (Sender = eMunicipality) and (FMunicipalityId > 0) then
  begin
    FSiteRepo := TSiteRepository.Create(DMM.sqlCon);
    FSite := TSite.Create();
    try
      FSiteRepo.GetById(FMunicipalityId, FSite);
      if not FSite.IsNew then
      begin
        FCountyId := FSite.CountyId;
        FStateId := FSite.StateId;
        eState.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FStateId);
        FCountryId := FSite.CountryId;
        eCountry.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FCountryId);
      end;
    finally
      FSite.Free;
      FSiteRepo.Free;
    end;
  end
  else
  //if (Sender = eCounty) and (FCountyId > 0) then
  //begin
    //FMunicipalityId := 0;
    //eMunicipality.Clear;
  //  FSiteRepo := TSiteRepository.Create(DMM.sqlCon);
  //  FSite := TSite.Create();
  //  try
  //    FSiteRepo.GetById(FCountyId, FSite);
  //    if not FSite.IsNew then
  //    begin
  //      FStateId := FSite.StateId;
  //      eState.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FStateId);
  //      FCountryId := FSite.CountryId;
  //      eCountry.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FCountryId);
  //    end;
  //  finally
  //    FSite.Free;
  //    FSiteRepo.Free;
  //  end;
  //end
  //else
  if (Sender = eState) and (FStateId > 0) and (FMunicipalityId = 0) then
  begin
    FSiteRepo := TSiteRepository.Create(DMM.sqlCon);
    FSite := TSite.Create();
    try
      FSiteRepo.GetById(FStateId, FSite);
      if not FSite.IsNew then
      begin
        FCountryId := FSite.CountryId;
        eCountry.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FCountryId);
      end;
    finally
      FSite.Free;
      FSiteRepo.Free;
    end;
  end;
end;

function TedtInstitution.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eFullname.Text <> EmptyStr) and
    (eAbbreviation.Text <> EmptyStr) then
    Result := True;
end;

procedure TedtInstitution.pmnNewToponymClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TedtInstitution.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtInstitution.SetInstitution(Value: TInstitution);
begin
  if Assigned(Value) then
    FInstitution := Value;
end;

procedure TedtInstitution.SetRecord;
begin
  FInstitution.FullName       := eFullname.Text;
  FInstitution.Abbreviation        := eAbbreviation.Text;
  FInstitution.PostalCode        := ePostalCode.Text;
  FInstitution.Address1       := eAddress.Text;
  FInstitution.Address2       := eComplement.Text;
  FInstitution.Neighborhood   := eNeighborhood.Text;
  FInstitution.MunicipalityId := FMunicipalityId;
  FInstitution.StateId        := FStateId;
  FInstitution.CountryId      := FCountryId;
  FInstitution.ManagerName    := eManagerName.Text;
  FInstitution.Email          := eEmail.Text;
  FInstitution.Phone          := ePhone.Text;
  FInstitution.Notes          := mNotes.Text;
end;

function TedtInstitution.ValidateFields: Boolean;
var
  Msgs: TStrings;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (eFullName.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscName]));
  if (eAbbreviation.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscAbbreviation]));

  // E-mail
  if (eEmail.Text <> EmptyStr) then
    CheckEmail(eEmail.Text, Msgs);

  // Unique fields
  if (eFullname.Text <> EmptyStr) then
    RecordDuplicated(tbInstitutions, COL_INSTITUTION_ID, COL_FULL_NAME, eFullname.Text, FInstitution.Id, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

