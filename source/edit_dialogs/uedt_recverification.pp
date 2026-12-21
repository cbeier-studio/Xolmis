{ Xolmis Record Verification Editor dialog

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

unit uedt_recverification;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, DateUtils, StdCtrls, ExtCtrls, EditBtn, LazDark,
  Buttons, Menus, ModernPopupMenu, ModernPanel, ModernBitButton, ModernLabel, ModernComboBox, ModernEditButton,
  ModernMemo, DB, SQLDB, Character, data_types;

type

  { TedtRecVerification }

  TedtRecVerification = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbStatus: TModernComboBox;
    eResearcher: TModernEditButton;
    lblNotes: TModernLabel;
    lblResearcher: TModernLabel;
    lblStatus: TModernLabel;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pContent: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewPerson: TMenuItem;
    pResearcher: TPanel;
    pNotes: TPanel;
    pDate: TPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eDateKeyPress(Sender: TObject; var Key: char);
    procedure eResearcherButtonClick(Sender: TObject);
    procedure eResearcherKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewPersonClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FTableType, FChildType: TTableType;
    FId, FPersonId: Integer;
    procedure AddVerification;
    published
    procedure ApplyDarkMode;
    private
    function ValidateData: Boolean;
  public
    property TableType: TTableType read FTableType write FTableType default tbNone;
    property ChildType: TTableType read FChildType write FChildType default tbNone;
    property Id: Integer read FId write FId;
  end;

var
  edtRecVerification: TedtRecVerification;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_editdialogs,
  udm_main, udm_grid, udm_sampling;

{$R *.lfm}

{ TedtRecVerification }

procedure TedtRecVerification.AddVerification;
const
  VerificationTypes: array of String = ('OK', 'WT', 'WL', 'WC', 'WM', 'WV', 'MD');
var
  Qry: TSQLQuery;
  Tabela, Tipo: String;
begin
  if FChildType <> tbNone then
    Tabela := TABLE_NAMES[FChildType]
  else
    Tabela := TABLE_NAMES[FTableType];
  Tipo := VerificationTypes[cbStatus.ItemIndex];

  Qry := TSQLQuery.Create(nil);
  with Qry, SQL do
  try
    Database := DMM.sqlCon;
    if not DMM.sqlTrans.Active then
      DMM.sqlTrans.StartTransaction;
    try
      Add(xProvider.RecordVerifications.Insert);

      ParamByName('table_name').AsString := Tabela;
      ParamByName('record_id').AsInteger := FId;
      ParamByName('verification_date').AsDateTime := Now;
      ParamByName('verification_status').AsString := Tipo;
      ParamByName('person_id').AsInteger := FPersonId;
      ParamByName('notes').AsString := mNotes.Lines.Text;
      ExecSQL;

      DMM.sqlTrans.CommitRetaining;
    except
      DMM.sqlTrans.RollbackRetaining;
      raise;
    end;
  finally
    FreeAndNil(Qry);
  end;
end;

procedure TedtRecVerification.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  //eDate.Images := DMM.iEditsDark;
  eResearcher.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtRecVerification.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_RECORD_VERIFICATIONS);
end;

procedure TedtRecVerification.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtRecVerification.eDateKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtRecVerification.eResearcherButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eResearcher, FPersonId);
end;

procedure TedtRecVerification.eResearcherKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbPeople, eResearcher, FPersonId, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    FPersonId := 0;
    eResearcher.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtRecVerification.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  { SAVE = Ctrl + S }
  if (ssCtrl in Shift) and (Key = Ord('S')) then
  begin
    Key := 0;
    sbSaveClick(nil);
  end;
end;

procedure TedtRecVerification.FormKeyPress(Sender: TObject; var Key: char);
begin
  { CLOSE = Esc }
  if (Key = #27) then
  begin
    {$IFDEF DEBUG}
    LogDebug('HOTKEY: Esc');
    {$ENDIF}
    Key := #0;
    ModalResult := mrClose;
  end;
end;

procedure TedtRecVerification.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  cbStatus.Items.Clear;
  cbStatus.Items.Add(rsRecordOK);
  cbStatus.Items.Add(rsWrongTaxon);
  cbStatus.Items.Add(rsWrongLocation);
  cbStatus.Items.Add(rsWrongCoordinates);
  cbStatus.Items.Add(rsWrongMeasurement);
  cbStatus.Items.Add(rsWrongValues);
  cbStatus.Items.Add(rsMissingData);

  //eDate.Date := Today;
  FPersonId := 0;
end;

procedure TedtRecVerification.pmnNewPersonClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TedtRecVerification.sbSaveClick(Sender: TObject);
begin
  if not ValidateData then
    Exit;

  AddVerification;

  ModalResult := mrOk;
end;

function TedtRecVerification.ValidateData: Boolean;
var
  Msgs: TStringList;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (cbStatus.ItemIndex < 0) or (cbStatus.Text = '') then
    Msgs.Add(rsRequiredVerificationStatus);
  //if Length(aDate) < 10 then
  //  Msgs.Add(Format(rsRequiredField, [rsCaptionDate]));
  if FPersonId <= 0 then
    Msgs.Add(Format(rsRequiredField, [rsCaptionPerson]));

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

