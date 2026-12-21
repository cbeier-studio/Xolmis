{ Xolmis Diagnostics dialog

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

unit udlg_diagnostic;

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
  {$modeswitch objectivec1}
{$ENDIF}

interface

uses
  Classes, ExtCtrls, SysUtils, Forms, Controls, Graphics, StdCtrls, Buttons, Clipbrd, LazDark,
  {$IFDEF WINDOWS} Win32Proc,{$ENDIF}{$IFDEF DARWIN} CocoaAll,{$ENDIF}
  Dialogs, ValEdit, Grids, ModernPanel, ModernBitButton, ModernLabel;

type

  { TdlgDiagnostic }

  TdlgDiagnostic = class(TForm)
    iButtons: TImageList;
    iButtonsDark: TImageList;
    lblAppName: TModernLabel;
    pBottom: TModernPanel;
    pTitle: TModernPanel;
    sbClose: TModernBitButton;
    sbCopy: TModernBitButton;
    vlResult: TValueListEditor;
    procedure FormShow(Sender: TObject);
    procedure sbCopyClick(Sender: TObject);
    procedure vlResultPrepareCanvas(Sender: TObject; aCol, aRow: Integer; aState: TGridDrawState);
  private
    published
    procedure ApplyDarkMode;
    private
    procedure RunDiagnostic;
  public

  end;

var
  dlgDiagnostic: TdlgDiagnostic;

implementation

uses
  utils_global, data_types, data_management, utils_autoupdate, utils_system, udm_main, utils_themes;

{$R *.lfm}

{ TdlgDiagnostic }

procedure TdlgDiagnostic.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  pTitle.Color := ActiveTheme.Background.SolidBase;

  lblAppName.Font.Color := ActiveTheme.Interactive.WindowTitle;

  sbCopy.Images := iButtonsDark;
end;

procedure TdlgDiagnostic.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  RunDiagnostic;
end;

procedure TdlgDiagnostic.RunDiagnostic;
begin

  // Application info
  vlResult.Values['APPLICATION'] := '';
  {$IFDEF WINDOWS}
  case WindowsVersion of
    wvUnknown:    vlResult.Values['OS'] := 'Windows ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv95:         vlResult.Values['OS'] := 'Windows 95 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wvNT4:        vlResult.Values['OS'] := 'Windows NT 4 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv98:         vlResult.Values['OS'] := 'Windows 98 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wvMe:         vlResult.Values['OS'] := 'Windows Me ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv2000:       vlResult.Values['OS'] := 'Windows 2000 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wvXP:         vlResult.Values['OS'] := 'Windows XP ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wvServer2003: vlResult.Values['OS'] := 'Windows Server 2003 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wvVista:      vlResult.Values['OS'] := 'Windows Vista ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv7:          vlResult.Values['OS'] := 'Windows 7 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv8:          vlResult.Values['OS'] := 'Windows 8 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv8_1:        vlResult.Values['OS'] := 'Windows 8.1 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv10:         vlResult.Values['OS'] := 'Windows 10 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wv11:         vlResult.Values['OS'] := 'Windows 11 ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
    wvLater:      vlResult.Values['OS'] := 'Windows 11+ ' + IntToStr(Win32MajorVersion) + '.' + IntToStr(Win32MinorVersion) + '.' + IntToStr(Win32BuildNumber);
  end;
  {$ENDIF}
  {$IFDEF LINUX}
  vlResult.Values['OS'] := 'Linux';
  {$ENDIF}
  {$IFDEF DARWIN}
  with NSProcessInfo, ProcessInfo do
  begin
    vlResult.Values['OS'] := 'MacOS ' + operatingSystemVersionString.UTF8String;
  end;
  {$ENDIF}
  vlResult.Values['Instalation path'] := InstallDir;
  vlResult.Values['App data path'] := AppDataDir;
  vlResult.Values['App version'] := GetBuildInfoAsString;
  vlResult.Values['System logs'] := BoolToStr(xSettings.AllowWriteLogs, 'Enabled', 'Disabled');
  vlResult.Values['Settings file'] := XSettings.SettingsFile;
  vlResult.Values['Settings size'] := GetFileSizeReadable(xSettings.SettingsFile);

  // DLLs
  if FileExists(ConcatPaths([InstallDir, 'sqlite3.dll'])) then
    vlResult.Values['sqlite3.dll'] := GetFileBuildAsString(ConcatPaths([InstallDir, 'sqlite3.dll']))
  else
    vlResult.Values['sqlite3.dll'] := 'Not found';
  //if FileExists(ConcatPaths([InstallDir, 'fbclient.dll'])) then
  //  vlResult.Values['fbclient.dll'] := GetFileBuildAsString(ConcatPaths([InstallDir, 'fbclient.dll']))
  //else
  //  vlResult.Values['fbclient.dll'] := 'Not found';
  //if FileExists(ConcatPaths([InstallDir, 'libpq.dll'])) then
  //  vlResult.Values['libpq.dll'] := GetFileBuildAsString(ConcatPaths([InstallDir, 'libpq.dll']))
  //else
  //  vlResult.Values['libpq.dll'] := 'Not found';

  // Data files
  if FileExists(ConcatPaths([AppDataDir, 'countries+states+cities.json'])) then
    vlResult.Values['countries+states+cities.json'] := GetFileSizeReadable(ConcatPaths([AppDataDir, 'countries+states+cities.json']))
  else
    vlResult.Values['countries+states+cities.json'] := 'Not found';
  if FileExists(ConcatPaths([AppDataDir, 'methods_en-US.json'])) then
    vlResult.Values['methods_en-US.json'] := GetFileSizeReadable(ConcatPaths([AppDataDir, 'methods_en-US.json']))
  else
    vlResult.Values['methods_en-US.json'] := 'Not found';
  if FileExists(ConcatPaths([AppDataDir, 'methods_pt-BR.json'])) then
    vlResult.Values['methods_pt-BR.json'] := GetFileSizeReadable(ConcatPaths([AppDataDir, 'methods_pt-BR.json']))
  else
    vlResult.Values['methods_pt-BR.json'] := 'Not found';
  if FileExists(ConcatPaths([AppDataDir, 'taxon_ranks_en-US.json'])) then
    vlResult.Values['taxon_ranks_en-US.json'] := GetFileSizeReadable(ConcatPaths([AppDataDir, 'taxon_ranks_en-US.json']))
  else
    vlResult.Values['taxon_ranks_en-US.json'] := 'Not found';
  if FileExists(ConcatPaths([AppDataDir, 'methods_pt-BR.json'])) then
    vlResult.Values['taxon_ranks_pt-BR.json'] := GetFileSizeReadable(ConcatPaths([AppDataDir, 'taxon_ranks_pt-BR.json']))
  else
    vlResult.Values['taxon_ranks_pt-BR.json'] := 'Not found';
  if FileExists(ConcatPaths([AppDataDir, 'zoo_taxa_init.csv'])) then
    vlResult.Values['zoo_taxa_init.csv'] := GetFileSizeReadable(ConcatPaths([AppDataDir, 'zoo_taxa_init.csv']))
  else
    vlResult.Values['zoo_taxa_init.csv'] := 'Not found';

  // Fonts
  if IsFontInstalled('Fira Code') then
    vlResult.Values['Fira Code font'] := 'Installed'
  else
    vlResult.Values['Fira Code font'] := 'Not found';
  if IsFontInstalled('Fira Sans') then
    vlResult.Values['Fira Sans font'] := 'Installed'
  else
    vlResult.Values['Fira Sans font'] := 'Not found';

  // System Database info
  vlResult.Values['SYSTEM DATABASE'] := '';
  vlResult.Values['System database file'] := DMM.sysCon.DatabaseName;
  vlResult.Values['System database size'] := GetFileSizeReadable(DMM.sysCon.DatabaseName);

  // User Database info
  vlResult.Values['USER DATABASE'] := '';
  case databaseConnection.Backend of
    dbSqlite:
    begin
      vlResult.Values['Database type'] := 'SQLite';
      vlResult.Values['Database file'] := databaseConnection.Database;
      vlResult.Values['Database size'] := GetFileSizeReadable(databaseConnection.Database);
    end;
    dbFirebird:
    begin
      vlResult.Values['Database type'] := 'Firebird';
      vlResult.Values['Database server'] := databaseConnection.Server;
      vlResult.Values['Database port'] := IntToStr(databaseConnection.Port);
      vlResult.Values['Database file'] := databaseConnection.Database;
      vlResult.Values['Database size'] := GetFileSizeReadable(databaseConnection.Database);
    end;
    dbPostgre:
    begin
      vlResult.Values['Database type'] := 'PostgreSQL';
      vlResult.Values['Database server'] := databaseConnection.Server;
      vlResult.Values['Database port'] := IntToStr(databaseConnection.Port);
      vlResult.Values['Database'] := databaseConnection.Database;
      //vlResult.Values['Database size'] := GetFileSizeReadable(databaseConnection.Database);
    end;
    dbMaria:
    begin
      vlResult.Values['Database type'] := 'MariaDB';
      vlResult.Values['Database server'] := databaseConnection.Server;
      vlResult.Values['Database port'] := IntToStr(databaseConnection.Port);
      vlResult.Values['Database'] := databaseConnection.Database;
      //vlResult.Values['Database size'] := GetFileSizeReadable(databaseConnection.Database);
    end;
  end;
  vlResult.Values['Schema version'] := ReadDatabaseMetadata(DMM.sqlCon, 'version');
  vlResult.Values['Taxonomy version'] := ReadDatabaseMetadata(DMM.sqlCon, 'taxonomy_version');

  vlResult.AutoSizeColumn(0);
end;

procedure TdlgDiagnostic.sbCopyClick(Sender: TObject);
var
  sDiag: TStringList;
  r: Integer;
begin
  sDiag := TStringList.Create;
  with sDiag do
  begin
    for r := 1 to vlResult.RowCount - 1 do
      Add(vlResult.Keys[r] + ';' + vlResult.Values[vlResult.Keys[r]]);

  end;
  Clipboard.AsText := sDiag.Text;
  //ModalResult := mrClose;
end;

procedure TdlgDiagnostic.vlResultPrepareCanvas(Sender: TObject; aCol, aRow: Integer; aState: TGridDrawState);
begin
  if (vlResult.Cells[aCol, aRow] = 'APPLICATION') or (vlResult.Cells[aCol, aRow] = 'SYSTEM DATABASE')
    or (vlResult.Cells[aCol, aRow] = 'USER DATABASE') then
    vlResult.Canvas.Font.Style := [fsBold];
end;

end.

