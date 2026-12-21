{ Xolmis Nest Revision Editor dialog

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

unit uedt_nestrevision;

{$mode objfpc}{$H+}

interface

uses
  Classes, EditBtn, SysUtils, Character, DB, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, LazDark,
  Buttons, Menus, ModernPopupMenu, ModernPanel, ModernLabel, ModernEditButton, ModernBitButton, ModernDateEdit,
  ModernTimeEdit, ModernComboBox, ModernNumberBox, ModernCheckBox, ModernMemo, DateUtils,
  models_breeding;

type

  { TedtNestRevision }

  TedtNestRevision = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbNestStage: TModernComboBox;
    cbNestStatus: TModernComboBox;
    ckHasPhilornisLarvae: TModernCheckBox;
    eHostEggsTally: TModernNumberBox;
    eHostNestlingsTally: TModernNumberBox;
    eNest: TModernEditButton;
    eNidoparasite: TModernEditButton;
    eNidoparasiteEggsTally: TModernNumberBox;
    eNidoparasiteNestlingsTally: TModernNumberBox;
    eObserver1: TModernEditButton;
    eObserver2: TModernEditButton;
    eRevisionDate: TModernDateEdit;
    eRevisionTime: TModernTimeEdit;
    lblHostEggsTally: TModernLabel;
    lblHostNestlingsTally: TModernLabel;
    lblNest: TModernLabel;
    lblNestStage: TModernLabel;
    lblNestStatus: TModernLabel;
    lblNidoparasite: TModernLabel;
    lblNidoparasiteEggsTally: TModernLabel;
    lblNidoparasiteNestlingsTally: TModernLabel;
    lblNotes: TModernLabel;
    lblObserver1: TModernLabel;
    lblObserver2: TModernLabel;
    lblRevisionDate: TModernLabel;
    lblRevisionTime: TModernLabel;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pContent: TPanel;
    pHostEggsTally: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewNest: TMenuItem;
    pmnNewPerson: TMenuItem;
    pNest: TModernPanel;
    pNidoparasiteEggsTally: TPanel;
    pNestStage: TPanel;
    pPhilornis: TPanel;
    pRevisionDate: TPanel;
    pNotes: TPanel;
    pObserver1: TPanel;
    pNidoparasite: TPanel;
    sbCancel: TModernBitButton;
    sBox: TScrollBox;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure cbNestStageSelect(Sender: TObject);
    procedure eNestButtonClick(Sender: TObject);
    procedure eNestKeyPress(Sender: TObject; var Key: char);
    procedure eNidoparasiteButtonClick(Sender: TObject);
    procedure eNidoparasiteKeyPress(Sender: TObject; var Key: char);
    procedure eObserver1ButtonClick(Sender: TObject);
    procedure eObserver1KeyPress(Sender: TObject; var Key: char);
    procedure eObserver2ButtonClick(Sender: TObject);
    procedure eObserver2KeyPress(Sender: TObject; var Key: char);
    procedure eRevisionDateChange(Sender: TObject);
    procedure eRevisionTimeKeyPress(Sender: TObject; var Key: char);
    procedure FormCreate(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewNestClick(Sender: TObject);
    procedure pmnNewPersonClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FIsNew: Boolean;
    FRevision: TNestRevision;
    FNestId, FObserver1Id, FObserver2Id, FNidoparasiteId: Integer;
    procedure SetRevision(Value: TNestRevision);
    procedure GetRecord;
    procedure SetRecord;
    published
    procedure ApplyDarkMode;
    private
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property NestRevision: TNestRevision read FRevision write SetRevision;
    property NestId: Integer read FNestId write FNestId;
  end;

var
  edtNestRevision: TedtNestRevision;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_themes, utils_validations, utils_editdialogs,
  utils_conversions,
  data_types, data_getvalue, data_consts, data_columns, models_record_types, models_taxonomy,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtNestRevision }

procedure TedtNestRevision.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eNest.Images := DMM.iEditsDark;
  eRevisionDate.Images := DMM.iEditsDark;
  eRevisionTime.Images := DMM.iEditsDark;
  eObserver1.Images := DMM.iEditsDark;
  eObserver2.Images := DMM.iEditsDark;
  eNidoparasite.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtNestRevision.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_NESTS);
end;

procedure TedtNestRevision.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtNestRevision.cbNestStageSelect(Sender: TObject);
begin
  if cbNestStage.Text = rsNestInactive then
    cbNestStatus.ItemIndex := cbNestStatus.Items.IndexOf(rsNestInactive);
end;

procedure TedtNestRevision.eNestButtonClick(Sender: TObject);
begin
  FindDlg(tbNests, eNest, FNestId);
end;

procedure TedtNestRevision.eNestKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbNests, eNest, FNestId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FNestId := 0;
    eNest.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNestRevision.eNidoparasiteButtonClick(Sender: TObject);
begin
  FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], eNidoparasite, True, FNidoparasiteId);
end;

procedure TedtNestRevision.eNidoparasiteKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], eNidoparasite, True, FNidoparasiteId, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FNidoparasiteId := 0;
    eNidoparasite.Clear;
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

procedure TedtNestRevision.eObserver1ButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eObserver1, FObserver1Id);
  if FObserver1Id > 0 then
    xSettings.LastObserverId := FObserver1Id;
end;

procedure TedtNestRevision.eObserver1KeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbPeople, eObserver1, FObserver1Id, Key);
    if FObserver1Id > 0 then
      xSettings.LastObserverId := FObserver1Id;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FObserver1Id := 0;
    eObserver1.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNestRevision.eObserver2ButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eObserver2, FObserver2Id);
end;

procedure TedtNestRevision.eObserver2KeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbPeople, eObserver2, FObserver2Id, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FObserver2Id := 0;
    eObserver2.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtNestRevision.eRevisionDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtNestRevision.eRevisionTimeKeyPress(Sender: TObject; var Key: char);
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

procedure TedtNestRevision.FormCreate(Sender: TObject);
begin
  cbNestStage.Items.CommaText := '"' + rsNestBuilding + '","' + rsNestLaying + '","' + rsNestIncubating +
    '","' + rsNestHatching + '","' + rsNestNestling + '","' + rsNestInactive + '","' + rsNestUnknown+ '"';
  cbNestStatus.Items.CommaText := '"' + rsNestActive + '","' + rsNestInactive + '","' + rsNestUnknown + '"';
end;

procedure TedtNestRevision.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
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

procedure TedtNestRevision.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtNestRevision.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  pNest.Visible := FNestId = 0;

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionNestRevision)]);

    if (FRevision.Observer1Id = 0) and (xSettings.RememberCollectionInfo) then
    begin
      FRevision.Observer1Id := xSettings.LastObserverId;
      FObserver1Id := FRevision.Observer1Id;
      eObserver1.Text := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserver1Id);
    end;
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionNestRevision)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;

  sBox.VertScrollBar.Position := 0;

  eRevisionDate.SetFocus;
end;

procedure TedtNestRevision.GetRecord;
begin
  FNestId := FRevision.NestId;
  if pNest.Visible then
    eNest.Text := GetName(TBL_NESTS, COL_FULL_NAME, COL_NEST_ID, FNestId);
  if not DateIsNull(FRevision.RevisionDate) then
    eRevisionDate.Text := DateToStr(FRevision.RevisionDate);
  if not TimeIsNull(FRevision.RevisionTime) then
    eRevisionTime.Text := FormatDateTime('hh:nn', FRevision.RevisionTime);
  FObserver1Id := FRevision.Observer1Id;
  eObserver1.Text := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FRevision.Observer1Id);
  FObserver2Id := FRevision.Observer2Id;
  eObserver2.Text := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FRevision.Observer2Id);
  case FRevision.NestStage of
    nsgInactive:      cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestInactive);
    nsgConstruction:  cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestBuilding);
    nsgLaying:        cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestLaying);
    nsgIncubation:    cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestIncubating);
    nsgHatching:      cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestHatching);
    nsgNestling:      cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestNestling);
    nsgUnknown:       cbNestStage.ItemIndex := cbNestStage.Items.IndexOf(rsNestUnknown);
  end;
  case FRevision.NestStatus of
    nstInactive:  cbNestStatus.ItemIndex := cbNestStatus.Items.IndexOf(rsNestInactive);
    nstActive:    cbNestStatus.ItemIndex := cbNestStatus.Items.IndexOf(rsNestActive);
    nstUnknown:   cbNestStatus.ItemIndex := cbNestStatus.Items.IndexOf(rsNestUnknown);
  end;
  eHostEggsTally.Value := FRevision.HostEggsTally;
  eHostNestlingsTally.Value := FRevision.HostNestlingsTally;
  FNidoparasiteId := FRevision.NidoparasiteId;
  eNidoparasite.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FNidoparasiteId);
  eNidoparasiteEggsTally.Value := FRevision.NidoparasiteEggsTally;
  eNidoparasiteNestlingsTally.Value := FRevision.NidoparasiteNestlingsTally;
  ckHasPhilornisLarvae.Checked := FRevision.HavePhilornisLarvae;
  mNotes.Text := FRevision.Notes;
end;

function TedtNestRevision.IsRequiredFilled: Boolean;
begin
  Result := False;

  //if (dsLink.DataSet.FieldByName('revision_date').AsString <> EmptyStr) and
  //  (dsLink.DataSet.FieldByName('observer_1_id').AsInteger <> 0) and
  //  (dsLink.DataSet.FieldByName('nest_stage').AsString <> EmptyStr) and
  //  (dsLink.DataSet.FieldByName('nest_status').AsString <> EmptyStr) then
  if (eRevisionDate.Text <> EmptyStr) and
    (FObserver1Id > 0) and
    (cbNestStage.ItemIndex >= 0) and
    (cbNestStatus.ItemIndex >= 0) then
    Result := True;
end;

procedure TedtNestRevision.pmnNewNestClick(Sender: TObject);
begin
  EditNest(DMG.qNests, 0, True);
end;

procedure TedtNestRevision.pmnNewPersonClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TedtNestRevision.sbSaveClick(Sender: TObject);
begin
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOK;
end;

procedure TedtNestRevision.SetRecord;
begin
  FRevision.NestId := FNestId;
  FRevision.RevisionDate := StrToDate(eRevisionDate.Text);
  FRevision.RevisionTime := StrToTimeDef(eRevisionTime.Text, NullTime);
  FRevision.Observer1Id  := FObserver1Id;
  FRevision.Observer2Id  := FObserver2Id;
  FRevision.NestStage := StrToNestStage(cbNestStage.Text);
  FRevision.NestStatus := StrToNestStatus(cbNestStatus.Text);
  FRevision.HostEggsTally              := eHostEggsTally.ValueAsInteger;
  FRevision.HostNestlingsTally         := eHostNestlingsTally.ValueAsInteger;
  FRevision.NidoparasiteId             := FNidoparasiteId;
  FRevision.NidoparasiteEggsTally      := eNidoparasiteEggsTally.ValueAsInteger;
  FRevision.NidoparasiteNestlingsTally := eNidoparasiteNestlingsTally.ValueAsInteger;
  FRevision.HavePhilornisLarvae        := ckHasPhilornisLarvae.Checked;
  FRevision.Notes                      := mNotes.Text;
end;

procedure TedtNestRevision.SetRevision(Value: TNestRevision);
begin
  if Assigned(Value) then
    FRevision := Value;
end;

function TedtNestRevision.ValidateFields: Boolean;
var
  Msgs: TStrings;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (eRevisionDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rsDateNestRevision]));
  if (FObserver1Id = 0) then
    Msgs.Add(Format(rsRequiredField, [rscObserver1]));
  if (cbNestStatus.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscStatus]));
  if (cbNestStage.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscNestStage]));

  // Dates
  if (eRevisionDate.Text <> EmptyStr) then
    if ValidDate(eRevisionDate.Text, rsDateNestRevision, Msgs) then
      IsFutureDate(StrToDate(eRevisionDate.Text), Today, rsDateNestRevision, rsDateToday, Msgs);

  // Time
  if eRevisionTime.Text <> EmptyStr then
    ValidTime(eRevisionTime.Text, rscTime, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

