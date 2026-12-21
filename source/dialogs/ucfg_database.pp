{ Xolmis Database Management dialog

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

unit ucfg_database;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, Forms, Controls, Graphics, Dialogs, ExtCtrls, Buttons, StdCtrls, Menus, LazDark,
  ModernSearchBox, ModernButton, ModernDivider, ModernButtonPanel, ModernPanel, ModernPopupMenu,
  VirtualDBGrid, VirtualTrees;

type

  { TcfgDatabase }

  TcfgDatabase = class(TForm)
    dsConn: TDataSource;
    iButtonsDark: TImageList;
    iconDB: TImageList;
    iButtons: TImageList;
    eSearch: TModernSearchBox;
    mmOptimizeDB: TMenuItem;
    mmTestConnection: TMenuItem;
    mmVacuumDB: TMenuItem;
    pBottom: TModernButtonPanel;
    pChildToolbar: TModernPanel;
    pmAddExistingDatabase: TMenuItem;
    pClient: TPanel;
    pmgDelete: TMenuItem;
    pmgEdit: TMenuItem;
    pmgNew: TMenuItem;
    pmgRefresh: TMenuItem;
    pmGrid: TModernPopupMenu;
    pmgTest: TMenuItem;
    pmNew: TModernPopupMenu;
    pmNewDatabase: TMenuItem;
    pmTools: TModernPopupMenu;
    sbDelete: TModernButton;
    sbEdit: TModernButton;
    sbMore: TModernButton;
    sbNew: TModernButton;
    sbRefreshRecords: TModernButton;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator7: TModernDivider;
    Separator8: TModernDivider;
    TimerFind: TTimer;
    vtConnections: TVirtualDBGrid;
    procedure dsConnStateChange(Sender: TObject);
    procedure eSearchChange(Sender: TObject);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure mmOptimizeDBClick(Sender: TObject);
    procedure mmTestConnectionClick(Sender: TObject);
    procedure mmVacuumDBClick(Sender: TObject);
    procedure pmAddExistingDatabaseClick(Sender: TObject);
    procedure pmNewDatabaseClick(Sender: TObject);
    procedure sbEditClick(Sender: TObject);
    procedure sbDeleteClick(Sender: TObject);
    procedure sbRefreshRecordsClick(Sender: TObject);
    procedure TimerFindTimer(Sender: TObject);
    procedure vtConnectionsGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
  private
    published
    procedure ApplyDarkMode;
    private
    procedure UpdateButtons;
  public

  end;

var
  cfgDatabase: TcfgDatabase;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_themes, data_types, data_search, models_users, models_access_control,
  udm_main, uedt_database;

{$R *.lfm}

{ TcfgDatabase }

procedure TcfgDatabase.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  pClient.Color := ActiveTheme.Background.SolidBase;

  sbNew.Images := iButtonsDark;
  sbEdit.Images := iButtonsDark;
  sbMore.Images := iButtonsDark;
  sbRefreshRecords.Images := iButtonsDark;
  sbDelete.Images := iButtonsDark;
  pmNew.Images := iButtonsDark;
  pmTools.Images := iButtonsDark;
  pmGrid.Images := iButtonsDark;

  eSearch.Images := iButtonsDark;
end;

procedure TcfgDatabase.dsConnStateChange(Sender: TObject);
begin
  UpdateButtons;
end;

procedure TcfgDatabase.eSearchChange(Sender: TObject);
begin
  TimerFind.Enabled := False;
  TimerFind.Enabled := True;
end;

procedure TcfgDatabase.FormKeyPress(Sender: TObject; var Key: char);
begin
  { CANCEL = Esc }
  if Key = #27 then
  begin
    GravaStat(Name, '', 'Esc');
    {$IFDEF DEBUG}
    LogDebug('HOTKEY: Esc');
    {$ENDIF}
    Key := #0;
    if (eSearch.Text <> EmptyStr) then
      eSearch.Clear
    else
      ModalResult := mrClose;
  end;
end;

procedure TcfgDatabase.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  if not DMM.sysCon.Connected then
    DMM.sysCon.Open;

  if not dsConn.DataSet.Active then
    dsConn.DataSet.Open;
  //if ActiveUser.IsVisitor or not ActiveUser.AllowManageCollection then
  //  (dsConn.DataSet as TSQLQuery).ReadOnly := True;

  UpdateButtons;
  dsConn.DataSet.Refresh;
end;

procedure TcfgDatabase.mmOptimizeDBClick(Sender: TObject);
var
  Conn: TDBParams;
begin
  Conn.Name := dsConn.DataSet.FieldByName('connection_name').AsString;
  Conn.LoadParams;

  Conn.Optimize;

  if not DMM.sysCon.Connected then
    DMM.sysCon.Open;
  if not DMM.qsConn.Active then
    DMM.qsConn.Open;
end;

procedure TcfgDatabase.mmTestConnectionClick(Sender: TObject);
var
  Conn: TDBParams;
begin
  Conn.Name := dsConn.DataSet.FieldByName('connection_name').AsString;
  Conn.LoadParams;

  if Conn.TestConnection then
    MsgDlg(rsTitleConnectionTest, rsSuccessfulConnectionTest, mtInformation)
  else
    MsgDlg(rsTitleConnectionTest, rsErrorConnectingDatabase, mtError);

  if not DMM.sysCon.Connected then
    DMM.sysCon.Open;
  if not DMM.qsConn.Active then
    DMM.qsConn.Open;
end;

procedure TcfgDatabase.mmVacuumDBClick(Sender: TObject);
var
  Conn: TDBParams;
begin
  Conn.Name := dsConn.DataSet.FieldByName('connection_name').AsString;
  Conn.LoadParams;

  Conn.Vacuum;

  if not DMM.sysCon.Connected then
    DMM.sysCon.Open;
  if not DMM.qsConn.Active then
    DMM.qsConn.Open;
end;

procedure TcfgDatabase.pmAddExistingDatabaseClick(Sender: TObject);
begin
  edtDatabase := TedtDatabase.Create(Application);
  with edtDatabase do
  try
    dsConn.DataSet.Append;
    dsConn.DataSet.FieldByName('database_type').AsInteger := 0;
    if ShowModal = mrOk then
    begin
      if not FileExists(dsConn.DataSet.FieldByName('database_name').AsString) then
      begin
        MsgDlg(rsTitleCreateDatabase, rsUseNewDatabaseOption, mtWarning);
        dsConn.DataSet.Cancel;
      end
      else
        dsConn.DataSet.Post;
    end
    else
      dsConn.DataSet.Cancel;
  finally
    FreeAndNil(edtDatabase);
  end;
end;

procedure TcfgDatabase.pmNewDatabaseClick(Sender: TObject);
begin
  if NewDatabase then
    ShowOnboardingBig(obtNewDatabase);

  dsConn.DataSet.Refresh;
end;

procedure TcfgDatabase.sbRefreshRecordsClick(Sender: TObject);
begin
  if not dsConn.DataSet.Active then
    dsConn.DataSet.Open;

  dsConn.DataSet.Refresh;

  UpdateButtons;
end;

procedure TcfgDatabase.TimerFindTimer(Sender: TObject);
begin
  TimerFind.Enabled := False;

  dsConn.DataSet.Close;
  SetConnectionsSQL(DMM.qsConn.SQL, fvNone);

  if (eSearch.Text <> EmptyStr) then
  begin
    with DMM.qsConn, SQL do
    begin
      Add('WHERE (connection_name LIKE :connection_name)');
      Add('ORDER BY connection_name ASC');

      ParamByName('connection_name').AsString := '%' + eSearch.Text + '%';
    end;
  end
  else
  begin
    with DMM.qsConn, SQL do
    begin
      Add('ORDER BY connection_name ASC');
    end;
  end;
  dsConn.DataSet.Open;
  UpdateButtons;
end;

procedure TcfgDatabase.sbEditClick(Sender: TObject);
begin
  edtDatabase := TedtDatabase.Create(Application);
  with edtDatabase do
  try
    dsConn.DataSet.Edit;
    if ShowModal = mrOk then
      dsConn.DataSet.Post
    else
      dsConn.DataSet.Cancel;
  finally
    FreeAndNil(edtDatabase);
  end;
end;

procedure TcfgDatabase.sbDeleteClick(Sender: TObject);
begin
  if not MsgDlg(rsDeleteConnectionTitle, rsDeleteConnectionPrompt, mtConfirmation) then
    Exit;
  dsConn.DataSet.Delete;
end;

procedure TcfgDatabase.vtConnectionsGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
begin
  ImageIndex := dsConn.DataSet.FieldByName('database_type').AsInteger;
end;

procedure TcfgDatabase.UpdateButtons;
begin
  case dsConn.State of
    dsInactive:
      begin
        sbNew.Enabled := False;
        sbEdit.Enabled := False;
        sbDelete.Enabled := False;
        sbRefreshRecords.Enabled := True;
        pBottom.CloseButton.Enabled := True;
        mmTestConnection.Enabled := False;
        mmOptimizeDB.Enabled := False;
        mmVacuumDB.Enabled := False;
        //eSearch.Enabled := False;
      end;
    dsBrowse:
      begin
        sbNew.Enabled := not (dsConn.DataSet as TSQLQuery).ReadOnly and ActiveUser.HasPermission(PERM_DATABASE_CREATE);
        sbEdit.Enabled := not (dsConn.DataSet as TSQLQuery).ReadOnly and not (dsConn.DataSet.IsEmpty) and ActiveUser.HasPermission(PERM_DATABASE_EDIT);
        sbDelete.Enabled := not (dsConn.DataSet as TSQLQuery).ReadOnly and not (dsConn.DataSet.IsEmpty) and ActiveUser.HasPermission(PERM_DATABASE_DELETE);
        sbRefreshRecords.Enabled := True;
        pBottom.CloseButton.Enabled := True;
        mmTestConnection.Enabled := not (dsConn.DataSet.IsEmpty);
        mmOptimizeDB.Enabled := not (dsConn.DataSet.IsEmpty) and ActiveUser.HasPermission(PERM_DATABASE_MAINTENANCE);
        mmVacuumDB.Enabled := not (dsConn.DataSet.IsEmpty) and ActiveUser.HasPermission(PERM_DATABASE_MAINTENANCE);
        //eSearch.Enabled := True;
      end;
    dsEdit, dsInsert:
      begin
        sbNew.Enabled := False;
        sbEdit.Enabled := False;
        sbDelete.Enabled := False;
        sbRefreshRecords.Enabled := False;
        pBottom.CloseButton.Enabled := False;
        mmTestConnection.Enabled := False;
        mmOptimizeDB.Enabled := False;
        mmVacuumDB.Enabled := False;
        //eSearch.Enabled := False;
      end;
  end;
  pmgRefresh.Enabled := sbRefreshRecords.Enabled;
  pmgNew.Enabled := sbNew.Enabled;
  pmgEdit.Enabled := sbEdit.Enabled;
  pmgDelete.Enabled := sbDelete.Enabled;
  pmgTest.Enabled := mmTestConnection.Enabled;

  vtConnections.Refresh;
end;

end.

