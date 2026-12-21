{ Xolmis Record History dialog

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

unit udlg_rechistory;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, Forms, Controls, Graphics, Dialogs, ExtCtrls, DBGrids, Buttons, StdCtrls, LazDark,
  ModernButtonPanel, ModernPanel, ModernDBCheckBox, ModernLabel, ModernDBText, ModernDBMemo, data_types;

type

  { TdlgRecHistory }

  TdlgRecHistory = class(TForm)
    ckAtivo: TModernDBCheckBox;
    ckExportado: TModernDBCheckBox;
    ckMarcado: TModernDBCheckBox;
    lblNewValue: TModernLabel;
    lblNotes: TModernLabel;
    lblOldValue: TModernLabel;
    lblRecordId: TModernLabel;
    lblUsername: TModernLabel;
    mNewValue: TModernDBMemo;
    dsHistory: TDataSource;
    mNotes: TModernDBMemo;
    mOldValue: TModernDBMemo;
    pBottom: TModernButtonPanel;
    pTop: TModernPanel;
    txtRecordId: TModernDBText;
    qHistoryevent_action: TStringField;
    qHistoryevent_date: TDateTimeField;
    qHistoryevent_field: TStringField;
    qHistorynew_value: TMemoField;
    qHistorynotes: TMemoField;
    qHistoryold_value: TMemoField;
    qHistoryuser_id: TLongintField;
    qHistoryuser_name: TStringField;
    dbgHistory: TDBGrid;
    qHistory: TSQLQuery;
    SBox: TScrollBox;
    txtUsername: TModernDBText;
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pBottomHelpButtonClick(Sender: TObject);
    procedure qHistoryevent_actionGetText(Sender: TField; var aText: string; DisplayText: Boolean);
  private
    FTableType, FChildType: TTableType;
    FId: Integer;
    published
    procedure ApplyDarkMode;
    private
  public
    procedure LoadData;

    property TableType: TTableType read FTableType write FTableType default tbNone;
    property ChildType: TTableType read FChildType write FChildType default tbNone;
    property Id: Integer read FId write FId;
  end;

var
  dlgRecHistory: TdlgRecHistory;

implementation

uses
  utils_locale, utils_global, data_management, data_columns, utils_themes;

{$R *.lfm}

{ TdlgRecHistory }

procedure TdlgRecHistory.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  SBox.Color := ActiveTheme.Background.CardDefault;

  txtRecordId.Font.Color := ActiveTheme.Interactive.WindowTitle;
end;

procedure TdlgRecHistory.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  qHistory.Close;

  CloseAction := caFree;
end;

procedure TdlgRecHistory.FormKeyPress(Sender: TObject; var Key: char);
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

procedure TdlgRecHistory.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  TranslateRecordHistory(qHistory);
  LoadData;
end;

procedure TdlgRecHistory.qHistoryevent_actionGetText(Sender: TField; var aText: string;
  DisplayText: Boolean);
begin
  if Sender.AsString = 'I' then
    aText := rsActionCreated
  else
  if Sender.AsString = 'U' then
    aText := rsActionEdited
  else
  if Sender.AsString = 'D' then
    aText := rsActionDeleted
  else
  if Sender.AsString = 'R' then
    aText := rsActionRestored;

  DisplayText := True;
end;

procedure TdlgRecHistory.LoadData;
var
  DS: TDataSource = nil;
begin
  if qHistory.Active then
    qHistory.Close;

  DS := GetDataSource(FTableType, FChildType);

  if DS = nil then
    Exit;

  txtRecordId.DataSource := DS;
  txtRecordId.DataField := GetPrimaryKey(DS.DataSet);
  txtRecordId.Refresh;
  ckAtivo.DataSource := DS;
  ckMarcado.DataSource := DS;
  ckExportado.DataSource := DS;

  with qHistory do
  begin
    ParamByName('TABNAME').Bound := True;
    if FChildType <> tbNone then
      ParamByName('TABNAME').AsString := TABLE_NAMES[FChildType]
    else
      ParamByName('TABNAME').AsString := TABLE_NAMES[FTableType];
    ParamByName('COD').AsInteger := FId;
    //DataSource := DS;
    Open;
  end;
end;

procedure TdlgRecHistory.pBottomHelpButtonClick(Sender: TObject);
begin
  OpenHelp(HELP_RECORD_HISTORY);
end;

end.

