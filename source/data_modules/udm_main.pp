{ Xolmis Main data module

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

unit udm_main;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Dialogs, ExtDlgs, Controls, fpsexport, UniqueInstance, DB, SdfData, SQLDB, SQLDBLib,
  SQLite3Conn, fpjson, eventlog, models_users, fpcsvexport, fpSimpleXMLExport, fpDBExport, memds, ImgList, LazDark,
  LazDarkComponent, ModernThemeManager, mvPluginCommon, mvPlugins;

type

  { TDMM }

  TDMM = class(TDataModule)
    CSVExport: TCSVExporter;
    evLog: TEventLog;
    FPSExport: TFPSExport;
    iAddMenuDark: TImageList;
    iBandTypesDark: TImageList;
    iTips: TImageList;
    iTipsDark: TImageList;
    iWeb: TImageList;
    iCheckboxDark: TImageList;
    iEditsDark: TImageList;
    iFilesDark: TImageList;
    iLogos: TImageList;
    iBandTypes: TImageList;
    iEdits: TImageList;
    iAddMenu: TImageList;
    iFiles: TImageList;
    iMaps: TImageList;
    iTrees: TImageList;
    iCheckbox: TImageList;
    iTreesDark: TImageList;
    iWebDark: TImageList;
    ModernThemes: TModernThemeManager;
    OpenAudios: TOpenDialog;
    OpenVideos: TOpenDialog;
    OpenDocs: TOpenDialog;
    OpenKmlDlg: TOpenDialog;
    qsConnlast_backup: TDateTimeField;
    qUsersinactivated_by: TStringField;
    SaveKmlDlg: TSaveDialog;
    tabGeoBank: TMemDataset;
    qsConnconnection_id: TLongintField;
    qsConnconnection_name: TStringField;
    qsConndatabase_name: TStringField;
    qsConndatabase_port: TLongintField;
    qsConndatabase_server: TStringField;
    qsConndatabase_type: TLongintField;
    qsConninsert_date: TDateTimeField;
    qsConnupdate_date: TDateTimeField;
    qsConnuser_name: TStringField;
    qsConnuser_password: TMemoField;
    qsUsageDatacontrol: TStringField;
    qsUsageDataevent: TStringField;
    qsUsageDatamodule: TStringField;
    qsUsageDatarun_tally: TLongintField;
    qsUsageDatausage_id: TLongintField;
    qUsersallow_print: TBooleanField;
    qUsersuuid: TStringField;
    scriptUserDBInit: TSQLScript;
    tabGeoBank1altitude: TFloatField;
    tabGeoBank1latitude: TFloatField;
    tabGeoBank1longitude: TFloatField;
    tabGeoBankaltitude: TFloatField;
    tabGeoBankcoordinate_name: TStringField;
    tabGeoBanklatitude: TFloatField;
    tabGeoBanklongitude: TFloatField;
    QTaskDlg: TTaskDialog;
    vIcons: TImageList;
    vIconsDark: TImageList;
    XMLExport: TSimpleXMLExporter;
    sqlCon: TSQLConnector;
    sysCon: TSQLConnector;
    sqliteLibLoader: TSQLDBLibraryLoader;
    qsConn: TSQLQuery;
    qsUsageData: TSQLQuery;
    sqlTrans: TSQLTransaction;
    batchCsvRead: TSdfDataSet;
    dsUsers: TDataSource;
    qUsers: TSQLQuery;
    qUsersactive_status: TBooleanField;
    qUsersallow_collection_edit: TBooleanField;
    qUsersallow_export: TBooleanField;
    qUsersallow_import: TBooleanField;
    qUsersexported_status: TBooleanField;
    qUsersfull_name: TStringField;
    qUsersinsert_date: TDateTimeField;
    qUsersmarked_status: TBooleanField;
    qUsersrole_id: TLongintField;
    qUsersupdate_date: TDateTimeField;
    qUsersuser_id: TLongintField;
    qUsersuser_inserted: TLongintField;
    qUsersuser_name: TStringField;
    qUsersuser_password: TMemoField;
    qUsersuser_rank: TStringField;
    qUsersuser_updated: TLongintField;
    sysTrans: TSQLTransaction;
    OpenCsvDlg: TOpenDialog;
    OpenImgs: TOpenPictureDialog;
    tabGeoBank1coordinate_id: TAutoIncField;
    tabGeoBank1coordinate_name: TStringField;
    TaskDlg: TTaskDialog;
    UniqueInstance1: TUniqueInstance;
    procedure DataModuleCreate(Sender: TObject);
    procedure DataModuleDestroy(Sender: TObject);
    procedure iCheckboxGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
      var AResultWidth: Integer);
    procedure iMapsGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
      var AResultWidth: Integer);
    procedure iTreesGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
      var AResultWidth: Integer);
    procedure qsConnAfterInsert(DataSet: TDataSet);
    procedure qsConnBeforeOpen(DataSet: TDataSet);
    procedure qsConnBeforePost(DataSet: TDataSet);
    procedure qsConndatabase_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
    procedure qsConndatabase_typeSetText(Sender: TField; const aText: string);
    procedure qUsersAfterCancel(DataSet: TDataSet);
    procedure qUsersAfterInsert(DataSet: TDataSet);
    procedure qUsersAfterPost(DataSet: TDataSet);
    procedure qUsersBeforeEdit(DataSet: TDataSet);
    procedure qUsersBeforeOpen(DataSet: TDataSet);
    procedure qUsersBeforePost(DataSet: TDataSet);
    procedure qUsersuser_rankGetText(Sender: TField; var aText: string; DisplayText: Boolean);
    procedure qUsersuser_rankSetText(Sender: TField; const aText: string);
    procedure sqlConAfterConnect(Sender: TObject);
    procedure sqlConAfterDisconnect(Sender: TObject);
    procedure sqlConBeforeConnect(Sender: TObject);
    procedure sqlConLog(Sender: TSQLConnection; EventType: TDBEventType;
      const Msg: String);
    procedure sysConBeforeConnect(Sender: TObject);
    procedure UniqueInstance1OtherInstance(Sender: TObject; ParamCount: Integer;
      const Parameters: array of String);
  private
    UID: TGUID;
    OldUser: TUser;
    FWaitingConnection: Boolean;
    procedure OnThemeChanged;
    procedure OpenSystemDatabase;
  public
    property WaitingConnection: Boolean read FWaitingConnection write FWaitingConnection;
  end;

var
  DMM: TDMM;

implementation

uses
  utils_locale, utils_global, utils_dialogs,
  data_types, data_management, data_columns, data_schema, data_providers, models_access_control;

{$R *.lfm}

{ TDMM }

procedure TDMM.DataModuleCreate(Sender: TObject);
var
  logFull: Boolean;
begin
  EventBus.Subscribe(evThemeChanged, @OnThemeChanged);
  FWaitingConnection := False;
  sysCon.DatabaseName := EmptyStr;
  sqlCon.DatabaseName := EmptyStr;

  { >> Create SQL provider }
  //RegisterDatabaseSchema;
  xProvider := TSQLProvider.Create(dbSqlite);

  { >> Create active user and settings objects }
  ActiveUser := TUser.Create();
  //xSettings := TXolmisSettings.Create;
  //xSettings.LoadFromFile;

  { >> Log file }
  logFull := CheckLogsFull;

  evLog.FileName := ConcatPaths([AppDataDir, LOG_FILE]);
  evLog.Active := True;

  LogEvent(leaStarting, '=========================================');
  if logFull then
    LogWarning('Log file reached the max size');

  { >> SQLite3 library}
  sqliteLibLoader.ConnectionType := 'SQLite3';
  {$IFDEF MSWINDOWS}
  sqliteLibLoader.LibraryName := ConcatPaths([InstallDir, 'sqlite3.dll']);
  {$ENDIF}
  {$IFDEF DARWIN}
  sqliteLibLoader.LibraryName := '/usr/lib/libsqlite3.dylib';
  {$ENDIF}
  {$IFDEF LINUX}
  sqliteLibLoader.LibraryName := '/usr/lib/x86_64-linux-gnu/libsqlite3.so.0';
  {$ENDIF} 
  sqliteLibLoader.Enabled := True;
  sqliteLibLoader.LoadLibrary;
  LogDebug('SQLite library loaded: ' + sqliteLibLoader.LibraryName);

  OpenSystemDatabase;

  tabGeoBank.FileName := ConcatPaths([AppDataDir, GEO_BANK_FILE]);
  //if not FileExists(ConcatPaths([AppDataDir, GEO_BANK_FILE])) then
  //  tabGeoBank.CreateDataset;
  tabGeoBank.Open;

  LoadLocaleTablesDict;

  //RegisterDatabaseSchema;

  case xSettings.SelectedTheme of
    0:
    begin
      if IsDark then
        ModernThemes.ActiveTheme := 'Dark'
      else
        ModernThemes.ActiveTheme := 'Light';
    end;
    1:
    begin
      ModernThemes.ActiveTheme := 'Dark';
    end;
    2:
    begin
      ModernThemes.ActiveTheme := 'Light';
    end;
  end;
end;

procedure TDMM.DataModuleDestroy(Sender: TObject);
begin
  EventBus.Unsubscribe(evThemeChanged, @OnThemeChanged);
  if Assigned(DBSchema) then
    DBSchema.Free;

  if Assigned(LocaleTablesDict) then
    LocaleTablesDict.Free;

  //tabGeoBank.SaveToFile(ConcatPaths([AppDataDir, GEO_BANK_FILE]));
  //tabGeoBank.SaveFileAs(ConcatPaths([AppDataDir, GEO_BANK_FILE]));
  //tabGeoBank.SaveToFile(ConcatPaths([AppDataDir, GEO_BANK_FILE]), True);
  tabGeoBank.Close;

  sqlCon.Close;
  sysCon.Close;

  if Assigned(xSettings) then
  begin
    xSettings.AppTerminatedOk := True;
    xSettings.SaveToFile;
  end;

  LogEvent(leaEnd, '-----------------------------------------');
  evLog.Active := False;

  //if Assigned(ActiveUser) then
    FreeAndNil(ActiveUser);

  //xProvider.Free;

  if Assigned(xSettings) then
  begin
    xSettings.Free;
  end;
end;

procedure TDMM.OnThemeChanged;
begin
  if LazDark.IsDark then
    ModernThemes.ActiveTheme := 'Dark'
  else
    ModernThemes.ActiveTheme := 'Light';
end;

procedure TDMM.iCheckboxGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
  var AResultWidth: Integer);
begin
  AResultWidth := AImageWidth * APPI div 96;
end;

procedure TDMM.iMapsGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
  var AResultWidth: Integer);
begin
  AResultWidth := AImageWidth * APPI div 96;
end;

procedure TDMM.iTreesGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
  var AResultWidth: Integer);
begin
  AResultWidth := AImageWidth * APPI div 96;
end;

procedure TDMM.qsConnAfterInsert(DataSet: TDataSet);
begin
  DataSet.FieldByName('database_type').AsInteger := 0;
end;

procedure TDMM.qsConnBeforeOpen(DataSet: TDataSet);
begin
  TranslateConnections(DataSet);
end;

procedure TDMM.qsConnBeforePost(DataSet: TDataSet);
begin
  if DataSet.State = dsInsert then
    DataSet.FieldByName('insert_date').AsDateTime := Now
  else
    DataSet.FieldByName('update_date').AsDateTime := Now;
end;

procedure TDMM.qsConndatabase_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
begin
  if Sender.IsNull then
    Exit;

  case Sender.AsInteger of
    0: aText := 'SQLite';
    1: aText := 'Firebird';
    2: aText := 'PostgreSQL';
    3: aText := 'MariaDB';
  end;

  DisplayText := True;
end;

procedure TDMM.qsConndatabase_typeSetText(Sender: TField; const aText: string);
begin
  if aText = EmptyStr then
    Exit;

  case aText of
    'SQLite':     Sender.AsInteger := 0;
    'Firebird':   Sender.AsInteger := 1;
    'PostgreSQL': Sender.AsInteger := 2;
    'MariaDB':    Sender.AsInteger := 3;
  end;
end;

procedure TDMM.qUsersAfterCancel(DataSet: TDataSet);
begin
  if Assigned(OldUser) then
    FreeAndNil(OldUser);
end;

procedure TDMM.qUsersAfterInsert(DataSet: TDataSet);
begin
  DataSet.FieldByName('role_id').AsInteger := ROLE_STANDARD_ID;
  DataSet.FieldByName('user_rank').AsString := GetRoleNameById(sqlCon, ROLE_STANDARD_ID);
  DataSet.FieldByName('allow_collection_edit').AsBoolean := True;
  DataSet.FieldByName('allow_print').AsBoolean := True;
  DataSet.FieldByName('allow_export').AsBoolean := True;
  DataSet.FieldByName('allow_import').AsBoolean := True;
end;

procedure TDMM.qUsersAfterPost(DataSet: TDataSet);
var
  Repo: TUserRepository;
  NewUser: TUser;
begin
  { Save changes to the record history }
  if Assigned(OldUser) then
  begin
    Repo := TUserRepository.Create(DMM.sqlCon);
    NewUser := TUser.Create;
    Repo.Hydrate(DataSet, NewUser);
    try
      WriteDiff(tbUsers, OldUser, NewUser, rsEditedByForm);
    finally
      FreeAndNil(NewUser);
      FreeAndNil(OldUser);
      Repo.Free;
    end;
  end
  else
    WriteRecHistory(tbUsers, haCreated, 0, '', '', '', rsInsertedByForm);
end;

procedure TDMM.qUsersBeforeEdit(DataSet: TDataSet);
begin
  OldUser := TUser.Create(DataSet.FieldByName('user_id').AsInteger);
end;

procedure TDMM.qUsersBeforeOpen(DataSet: TDataSet);
begin
  TranslateUsers(DataSet);
end;

procedure TDMM.qUsersBeforePost(DataSet: TDataSet);
begin
  if DataSet.FindField('role_id') <> nil then
    DataSet.FieldByName('user_rank').AsString := GetRoleNameById(sqlCon, DataSet.FieldByName('role_id').AsInteger);
  SetRecordDateUser(DataSet);
end;

procedure TDMM.qUsersuser_rankGetText(Sender: TField; var aText: string; DisplayText: Boolean);
begin
  if Sender.AsString = EmptyStr then
    Exit;

  case Sender.AsString of
    'A','Administrator': aText := rsAdminUser;
    'Supervisor': aText := rsSupervisorUser;
    'S','Standard': aText := rsStandardUser;
    'R','Reader': aText := rsReaderUser;
    'V','Visitor','G','Guest': aText := rsGuestUser;
  end;

  DisplayText := True;
end;

procedure TDMM.qUsersuser_rankSetText(Sender: TField; const aText: string);
begin
  if aText = EmptyStr then
    Exit;

  Sender.AsString := aText;
end;

procedure TDMM.sqlConAfterConnect(Sender: TObject);
begin
  xSettings.LoadMediaFoldersFromDatabase;
end;

procedure TDMM.sqlConAfterDisconnect(Sender: TObject);
begin
  FWaitingConnection := True;
end;

procedure TDMM.sqlConBeforeConnect(Sender: TObject);
begin
  sqlCon.DatabaseName := databaseConnection.Database;
end;

procedure TDMM.sqlConLog(Sender: TSQLConnection; EventType: TDBEventType; const Msg: String);
begin
  if not xSettings.AllowWriteLogs or not evLog.Active then
    Exit;

  case EventType of
    detCustom: ;
    detPrepare: ;
    detExecute:
    begin
      if xSettings.WriteDetailedLogs then
      begin
        //if not Msg.Contains('FROM record_verifications') then
          LogEvent(leaExecute, Msg);
      //end
      //else
      //begin
      //  if (Pos('INSERT', UpperCase(Msg)) > 0) or
      //     (Pos('UPDATE', UpperCase(Msg)) > 0) or
      //     (Pos('DELETE', UpperCase(Msg)) > 0) then
      //    LogEvent(leaExecute, Msg);
      end;
    end;
    detFetch: ;
    detCommit: LogEvent(leaCommit, Msg);
    detRollBack: LogEvent(leaRollback, Msg);
    detParamValue:
    begin
      if xSettings.WriteDetailedLogs then
        LogInfo(Msg);
    end;
    detActualSQL:
    begin
      if xSettings.WriteDetailedLogs then
        LogInfo(Msg);
    end;
  end;
end;

procedure TDMM.sysConBeforeConnect(Sender: TObject);
begin
  sysCon.DatabaseName := ConcatPaths([AppDataDir, 'systemdb.sqlite3']);
end;

procedure TDMM.UniqueInstance1OtherInstance(Sender: TObject; ParamCount: Integer;
  const Parameters: array of String);
begin
  Application.Restore;
  Application.BringToFront;
end;

procedure TDMM.OpenSystemDatabase;
begin
  sysCon.Close;
  sysCon.DatabaseName := ConcatPaths([AppDataDir, 'systemdb.sqlite3']);

  if not (FileExists(sysCon.DatabaseName)) then
    if not CreateSystemDatabase(sysCon.DatabaseName) then
    begin
      MsgDlg('', rsErrorCreatingSystemDatabase, mtError);
      Application.Terminate;
    end;

  if not Application.Terminated then
  begin
    sysCon.Open;
    LogDebug('System database connected: ' + sysCon.DatabaseName);
  end;
end;

end.

