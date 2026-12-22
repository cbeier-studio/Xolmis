{ Xolmis Settings dialog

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

unit ucfg_options;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, EditBtn, Buttons, ComCtrls, lclintf,
  LazFileUtils, Character, FileUtil, FileCtrl, SQLDB, LazDark, ModernSwitch,
  ModernBitButton, ModernButtonPanel, ModernNavDrawer, ModernSlider, ModernDirectoryEdit, ModernComboBox, ModernPanel,
  ModernLabel, ModernEditButton, ModernButtonGroup, utils_media;

type

  { TcfgOptions }

  TcfgOptions = class(TForm)
    btnChangeMediaPath: TModernBitButton;
    btnClearBandSupplier: TModernBitButton;
    btnClearThumbnailCache: TModernBitButton;
    btnDefaultRowHeight: TModernBitButton;
    btnClearTemporaryFiles: TModernBitButton;
    btnFactoryReset: TModernBitButton;
    btnForceMediaMigration: TModernBitButton;
    btnNewSettingsBackup: TModernBitButton;
    btnRestoreSettingsBackup: TModernBitButton;
    btnRunDiagnostic: TModernBitButton;
    btnCheckDatabaseIntegrity: TModernBitButton;
    cbCheckUpdates: TModernComboBox;
    cbClearDeleted: TModernComboBox;
    cbStartPage: TModernComboBox;
    cbStartupBackup: TModernComboBox;
    cbVernacularNames: TModernComboBox;
    eBackupPath: TModernDirectoryEdit;
    eBandSupplier: TModernEditButton;
    icoAllowUsageData: TImage;
    icoAllowWriteLog: TImage;
    icoAutoFillCoordinates: TImage;
    icoAutoSizeColumns: TImage;
    icoBackupPath: TImage;
    icoDatabaseIntegrity: TImage;
    icoDatabaseOptimization: TImage;
    icoBandSupplier: TImage;
    icoCheckUpdates: TImage;
    icoClearDeleted: TImage;
    icoConfirmCancel: TImage;
    icoDeleteMedia: TImage;
    icoEnterAsTab: TImage;
    icoFactoryReset: TImage;
    icoTemporaryFiles: TImage;
    icoMediaPath: TImage;
    icoMoveMedia: TImage;
    icoOpenAfterExport: TImage;
    icoRememberCollectionInfo: TImage;
    icoRememberConnection: TImage;
    icoRememberUser: TImage;
    icoRowHeight: TImage;
    icoSelectedTheme: TImage;
    icoSettingsBackup: TImage;
    icoDiagnostic: TImage;
    icoShowOutliers: TImage;
    icoShowSynonyms: TImage;
    icoStartPage: TImage;
    icoStartupBackup: TImage;
    icoThumbCache: TImage;
    icoUseConditionalFormatting: TImage;
    icoVernacularNames: TImage;
    icoWriteDetailedLogs: TImage;
    imgPrivacyTerms: TImage;
    lblAllowUsageData: TModernLabel;
    lblAllowWriteLog: TModernLabel;
    lblAutoFillCoordinates: TModernLabel;
    lblAutoSizeColumns: TModernLabel;
    lblBackupPath: TModernLabel;
    lblDatabaseIntegrity: TModernLabel;
    lblBandSupplier: TModernLabel;
    lblBandSupplierInfo: TModernLabel;
    lblCheckUpdates: TModernLabel;
    lblClearDeleted: TModernLabel;
    lblConfirmCancel: TModernLabel;
    lblDeleteMedia: TModernLabel;
    lblEnterAsTab: TModernLabel;
    lblFactoryReset: TModernLabel;
    lblFactoryResetInfo: TModernLabel;
    lblTemporaryFiles: TModernLabel;
    lblTemporaryFilesInfo: TModernLabel;
    lblManageBackups: TModernLabel;
    lblDatabaseOptimization: TModernLabel;
    lblMediaPath: TModernLabel;
    lblMoveMedia: TModernLabel;
    lblOpenAfterExport: TModernLabel;
    lblPrivacyTerms: TLabel;
    lblRememberCollectionInfo: TModernLabel;
    lblRememberConnection: TModernLabel;
    lblRememberUser: TModernLabel;
    lblRowHeight: TModernLabel;
    lblSelectedTheme: TModernLabel;
    lblSettingsBackup: TModernLabel;
    lblDiagnostic: TModernLabel;
    lblShowOutliers: TModernLabel;
    lblShowSynonyms: TModernLabel;
    lblStartPage: TModernLabel;
    lblStartupBackup: TModernLabel;
    lblThumbnailCache: TModernLabel;
    lblTitleTrobleshooting: TLabel;
    lblUseConditionalFormatting: TModernLabel;
    lblVernacularNames: TModernLabel;
    lblWriteDetailedLogs: TModernLabel;
    bgSelectedTheme: TModernButtonGroup;
    bgMoveMediaFile: TModernButtonGroup;
    navMenu: TModernNavDrawer;
    pDatabaseIntegrity: TModernPanel;
    pContentTrobleshooting: TPanel;
    pFactoryReset: TModernPanel;
    pTemporaryFiles: TModernPanel;
    pgTrobleshooting: TPage;
    pAllowUsageData: TModernPanel;
    pAllowWriteLog: TModernPanel;
    pAutoFillCoordinates: TModernPanel;
    pAutoSizeColumns: TModernPanel;
    pBackupPath: TModernPanel;
    pBandSupplier: TModernPanel;
    pBottom: TModernButtonPanel;
    pCheckUpdates: TModernPanel;
    pClearDeleted: TModernPanel;
    pConfirmCancel: TModernPanel;
    pDeleteMedia: TModernPanel;
    pEnterAsTab: TModernPanel;
    pManageBackups: TModernPanel;
    pDatabaseOptimization: TModernPanel;
    pMediaPath: TModernPanel;
    pMoveMedia: TModernPanel;
    pOpenAfterExport: TModernPanel;
    pPrivacyTerms: TModernPanel;
    pRememberCollectionInfo: TModernPanel;
    pRememberConnection: TModernPanel;
    pRememberUser: TModernPanel;
    pRowHeight: TModernPanel;
    pSelectedTheme: TModernPanel;
    pSettingsBackup: TModernPanel;
    pDiagnostic: TModernPanel;
    pShowOutliers: TModernPanel;
    pShowSynonyms: TModernPanel;
    pStartPage: TModernPanel;
    pStartupBackup: TModernPanel;
    pThumbnailCache: TModernPanel;
    pUseConditionalFormatting: TModernPanel;
    pVernacularNames: TModernPanel;
    pWriteDetailedLogs: TModernPanel;
    sbCheckUpdatesNow: TModernBitButton;
    sbClearLogFiles: TModernBitButton;
    sbClearUsageData: TModernBitButton;
    sbNewBackup: TModernBitButton;
    sbRestoreBackup: TModernBitButton;
    btnOptimizeDatabase: TModernBitButton;
    scrollTrobleshooting: TScrollBox;
    sliderRowHeight: TModernSlider;
    tsAllowUsageData: TModernSwitch;
    tsAutoFillCoordinates: TModernSwitch;
    tsAutoSizeColumns: TModernSwitch;
    tsConfirmCancel: TModernSwitch;
    tsDeleteMediaFile: TModernSwitch;
    tsEnterAsTab: TModernSwitch;
    tsOpenAfterExport: TModernSwitch;
    tsRememberCollectionInfo: TModernSwitch;
    tsRememberConnection: TModernSwitch;
    tsRememberUser: TModernSwitch;
    tsShowOutliers: TModernSwitch;
    tsShowSynonyms: TModernSwitch;
    tsUseConditionalFormatting: TModernSwitch;
    tsWriteDetailedLogs: TModernSwitch;
    tsWriteLogs: TModernSwitch;
    SelectDirDlg: TSelectDirectoryDialog;
    lblTitleAppearance: TLabel;
    lblTitleBackup: TLabel;
    lblTitleCollection: TLabel;
    lblTitleInterface: TLabel;
    lblTitleMedia: TLabel;
    lblTitleSecurity: TLabel;
    iIconsDark: TImageList;
    iIcons: TImageList;
    nbPages: TNotebook;
    pContentAppearance: TPanel;
    pgAppearance: TPage;
    pgSecurity: TPage;
    pgBackup: TPage;
    pContentSecurity: TPanel;
    pContentBackup: TPanel;
    pContentGeneral: TPanel;
    pContentCollection: TPanel;
    pContentMedia: TPanel;
    pgGeneral: TPage;
    pgCollection: TPage;
    pgMedia: TPage;
    OpenDlg: TOpenDialog;
    scrollGeneral: TScrollBox;
    scrollCollection: TScrollBox;
    scrollAppearance: TScrollBox;
    scrollMedia: TScrollBox;
    scrollSecurity: TScrollBox;
    scrollBackup: TScrollBox;
    txtMediaPath: TModernLabel;
    txtThumbnailCacheSize: TModernLabel;
    procedure bgMoveMediaFileChange(Sender: TObject);
    procedure bgSelectedThemeChange(Sender: TObject);
    procedure btnChangeMediaPathClick(Sender: TObject);
    procedure btnCheckDatabaseIntegrityClick(Sender: TObject);
    procedure btnClearBandSupplierClick(Sender: TObject);
    procedure btnClearTemporaryFilesClick(Sender: TObject);
    procedure btnClearThumbnailCacheClick(Sender: TObject);
    procedure btnDefaultRowHeightClick(Sender: TObject);
    procedure btnFactoryResetClick(Sender: TObject);
    procedure btnForceMediaMigrationClick(Sender: TObject);
    procedure btnNewSettingsBackupClick(Sender: TObject);
    procedure btnOptimizeDatabaseClick(Sender: TObject);
    procedure btnRestoreSettingsBackupClick(Sender: TObject);
    procedure btnRunDiagnosticClick(Sender: TObject);
    procedure cbCheckUpdatesChange(Sender: TObject);
    procedure cbClearDeletedChange(Sender: TObject);
    procedure cbStartPageChange(Sender: TObject);
    procedure cbStartupBackupSelect(Sender: TObject);
    procedure cbVernacularNamesChange(Sender: TObject);
    procedure eBackupPathChange(Sender: TObject);
    procedure eBandSupplierButtonClick(Sender: TObject);
    procedure eBandSupplierKeyPress(Sender: TObject; var Key: char);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure lblPrivacyTermsClick(Sender: TObject);
    procedure navMenuNavigate(Sender: TObject; Index: Integer);
    procedure pBottomHelpButtonClick(Sender: TObject);
    procedure sbCheckUpdatesNowClick(Sender: TObject);
    procedure sbClearLogFilesClick(Sender: TObject);
    procedure sbNewBackupClick(Sender: TObject);
    procedure sbRestoreBackupClick(Sender: TObject);
    procedure sliderRowHeightChangeValue(Sender: TObject);
    procedure tsAllowUsageDataChange(Sender: TObject);
    procedure tsAutoFillCoordinatesChange(Sender: TObject);
    procedure tsAutoSizeColumnsChange(Sender: TObject);
    procedure tsConfirmCancelChange(Sender: TObject);
    procedure tsDeleteMediaFileChange(Sender: TObject);
    procedure tsEnterAsTabChange(Sender: TObject);
    procedure tsOpenAfterExportChange(Sender: TObject);
    procedure tsRememberCollectionInfoChange(Sender: TObject);
    procedure tsRememberConnectionChange(Sender: TObject);
    procedure tsRememberUserChange(Sender: TObject);
    procedure tsShowOutliersChange(Sender: TObject);
    procedure tsShowSynonymsChange(Sender: TObject);
    procedure tsUseConditionalFormattingChange(Sender: TObject);
    procedure tsWriteDetailedLogsChange(Sender: TObject);
    procedure tsWriteLogsChange(Sender: TObject);
  private
    FLoadingConfig: Boolean;
    FThumbManager: TThumbnailManager;
    function IsLikelyUrl(const aValue: String): Boolean;
    function MigrateMediaPaths(const aTableName, aOldBaseFolder, aNewBaseFolder: String; MustMoveFiles: Boolean = True;
      aSkipUrls: Boolean = True): Integer;
    function ConfirmAndMigrateMediaPaths(aOldBaseFolder, aNewBaseFolder: String): Integer;
    procedure LoadConfig;
    procedure RefreshCacheSizeDisplay;
    procedure RefreshTemporaryFilesSize;
  public

  published
    procedure ApplyDarkMode;
  end;

var
  cfgOptions: TcfgOptions;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_backup, utils_autoupdate, utils_themes,
  utils_finddialogs, utils_conversions, utils_system,
  data_getvalue, data_types, data_consts, data_management,
  models_users, udm_main, udlg_diagnostic;

{$R *.lfm}

{ TcfgOptions }

procedure TcfgOptions.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  navMenu.Images := iIconsDark;
  icoStartPage.Images := iIconsDark;
  icoEnterAsTab.Images := iIconsDark;
  icoConfirmCancel.Images := iIconsDark;
  icoClearDeleted.Images := iIconsDark;
  icoCheckUpdates.Images := iIconsDark;
  icoSelectedTheme.Images := iIconsDark;
  icoAutoSizeColumns.Images := iIconsDark;
  icoRowHeight.Images := iIconsDark;
  icoUseConditionalFormatting.Images := iIconsDark;
  icoShowOutliers.Images := iIconsDark;
  icoVernacularNames.Images := iIconsDark;
  //icoMainTaxonomy.Images := iIconsDark;
  icoShowSynonyms.Images := iIconsDark;
  icoBandSupplier.Images := iIconsDark;
  icoRememberCollectionInfo.Images := iIconsDark;
  icoAutoFillCoordinates.Images := iIconsDark;
  icoMediaPath.Images := iIconsDark;
  icoMoveMedia.Images := iIconsDark;
  icoDeleteMedia.Images := iIconsDark;
  icoRememberConnection.Images := iIconsDark;
  icoRememberUser.Images := iIconsDark;
  icoAllowWriteLog.Images := iIconsDark;
  icoWriteDetailedLogs.Images := iIconsDark;
  icoAllowUsageData.Images := iIconsDark;
  imgPrivacyTerms.Images := iIconsDark;
  icoBackupPath.Images := iIconsDark;
  icoStartupBackup.Images := iIconsDark;
  icoSettingsBackup.Images := iIconsDark;
  icoOpenAfterExport.Images := iIconsDark;
  icoFactoryReset.Images := iIconsDark;
  icoDiagnostic.Images := iIconsDark;
  icoDatabaseIntegrity.Images := iIconsDark;
  icoDatabaseOptimization.Images := iIconsDark;
  icoTemporaryFiles.Images := iIconsDark;

  lblTitleInterface.Font.Color := ActiveTheme.Interactive.WindowTitle;
  lblTitleAppearance.Font.Color := ActiveTheme.Interactive.WindowTitle;
  lblTitleCollection.Font.Color := ActiveTheme.Interactive.WindowTitle;
  lblTitleMedia.Font.Color := ActiveTheme.Interactive.WindowTitle;
  lblTitleSecurity.Font.Color := ActiveTheme.Interactive.WindowTitle;
  lblTitleBackup.Font.Color := ActiveTheme.Interactive.WindowTitle;
  lblTitleTrobleshooting.Font.Color := ActiveTheme.Interactive.WindowTitle;

  eBandSupplier.Images := DMM.iEditsDark;
  eBackupPath.Images := DMM.iEditsDark;

  //tvMenu.SelectionColor := clVioletBrand1Dark;
end;

procedure TcfgOptions.bgMoveMediaFileChange(Sender: TObject);
begin
  xSettings.MoveOriginalFile := TMoveMediaType(bgMoveMediaFile.ItemIndex);
end;

procedure TcfgOptions.bgSelectedThemeChange(Sender: TObject);
begin
  xSettings.SelectedTheme := bgSelectedTheme.ItemIndex;
  case xSettings.SelectedTheme of
    0:
    begin
      LazDark.SetMode(dmSystem);
      if IsDark then
        DMM.ModernThemes.ActiveTheme := 'Dark'
      else
        DMM.ModernThemes.ActiveTheme := 'Light';
    end;
    1:
    begin
      LazDark.SetMode(dmDark);
      DMM.ModernThemes.ActiveTheme := 'Dark';
    end;
    2:
    begin
      LazDark.SetMode(dmLight);
      DMM.ModernThemes.ActiveTheme := 'Light';
    end;
  end;
  if IsDark then
    SetupDarkTheme
  else
    SetupLightTheme;
  NotifyThemeChanged;
end;

procedure TcfgOptions.btnChangeMediaPathClick(Sender: TObject);
var
  OldPath, NewPath: String;
begin
  OldPath := xSettings.MediaStorageFolder;
  SelectDirDlg.InitialDir := OldPath;
  if SelectDirDlg.Execute then
  begin
    NewPath := SelectDirDlg.FileName;
  end;

  if SameText(ExcludeTrailingPathDelimiter(OldPath), ExcludeTrailingPathDelimiter(NewPath)) then
    Exit;

  case ConfirmAndMigrateMediaPaths(OldPath, NewPath) of
    101, 102, 103:
    begin
      xSettings.MediaStorageFolder := NewPath;
    end
    else
    begin
      xSettings.MediaStorageFolder := OldPath;
    end;
  end;
  txtMediaPath.Caption := MinimizeName(xSettings.MediaStorageFolder, txtMediaPath.Canvas, txtMediaPath.Width);
end;

procedure TcfgOptions.btnCheckDatabaseIntegrityClick(Sender: TObject);
begin
  databaseConnection.IntegrityCheck;
end;

procedure TcfgOptions.btnClearBandSupplierClick(Sender: TObject);
begin
  xSettings.DefaultBandSupplier := 0;
  eBandSupplier.Clear;
end;

procedure TcfgOptions.btnClearTemporaryFilesClick(Sender: TObject);
var
  FileInfo: TSearchRec;
  Dir, FilePath: string;
begin
  Dir := ConcatPaths([AppDataDir, 'map-cache\']);

  // Check if directory exists
  if not DirectoryExists(Dir) then
    raise EDirectoryNotFoundException.CreateFmt(rsErrorFolderNotFound, [Dir]);

  // Find files in directory
  if FindFirst(IncludeTrailingPathDelimiter(Dir) + '*', faAnyFile, FileInfo) = 0 then
  try
    repeat
      // Ignore "." and ".."
      if (FileInfo.Name <> '.') and (FileInfo.Name <> '..') then
      begin
        FilePath := IncludeTrailingPathDelimiter(Dir) + FileInfo.Name;

        // Check if is a file and delete it
        if (FileInfo.Attr and faDirectory) = 0 then
        begin
          if not DeleteFile(FilePath) then
            raise Exception.CreateFmt(rsErrorDeletingFile, [FilePath]);
        end;
      end;
    until FindNext(FileInfo) <> 0;
  finally
    FindClose(FileInfo);
  end;

  MsgDlg(rsTitleInformation, rsSuccessfulClearTemporaryFiles, mtInformation);
end;

procedure TcfgOptions.btnClearThumbnailCacheClick(Sender: TObject);
begin
  if MsgDlg(rsClearThumbnailCache, rsClearThumbnailCachePrompt, mtConfirmation) then
  begin
    Screen.Cursor := crHourGlass;
    try
      FThumbManager.ClearAllCache;
      RefreshCacheSizeDisplay;
      ShowMessage(rsSuccessfulThumbnailCacheCleared);
    finally
      Screen.Cursor := crDefault;
    end;
  end;
end;

procedure TcfgOptions.btnDefaultRowHeightClick(Sender: TObject);
begin
  //xSettings.DefaultRowHeight := DEFAULT_ROW_HEIGHT;
  sliderRowHeight.Value := (DEFAULT_ROW_HEIGHT - MIN_ROW_HEIGHT) div 2;
end;

procedure TcfgOptions.btnFactoryResetClick(Sender: TObject);
begin
  if MsgDlg(rsTitleConfirmation, rsFactoryResetPrompt, mtConfirmation) then
  begin
    xSettings.Reset;
  end;
end;

procedure TcfgOptions.btnForceMediaMigrationClick(Sender: TObject);
begin
  MigrateMediaToManagedFolder;
end;

procedure TcfgOptions.btnNewSettingsBackupClick(Sender: TObject);
begin
  BackupSettings;
end;

procedure TcfgOptions.btnOptimizeDatabaseClick(Sender: TObject);
begin
  databaseConnection.Optimize;
end;

procedure TcfgOptions.btnRestoreSettingsBackupClick(Sender: TObject);
begin
  OpenDlg.InitialDir := xSettings.BackupFolder;
  OpenDlg.DefaultExt := '.zip';
  OpenDlg.Filter := 'Backup files|*.zip';
  OpenDlg.Options := [ofFileMustExist, ofEnableSizing];
  OpenDlg.Title := rsOpenBackupFile;
  if OpenDlg.Execute then
    if RestoreSettings(OpenDlg.FileName) then
      xSettings.LoadFromFile;
end;

procedure TcfgOptions.btnRunDiagnosticClick(Sender: TObject);
begin
  dlgDiagnostic := TdlgDiagnostic.Create(nil);
  try
    dlgDiagnostic.ShowModal;
  finally
    FreeAndNil(dlgDiagnostic);
  end;
end;

procedure TcfgOptions.cbStartPageChange(Sender: TObject);
begin
  xSettings.StartPage := cbStartPage.ItemIndex;
end;

procedure TcfgOptions.cbStartupBackupSelect(Sender: TObject);
begin
  xSettings.AutomaticBackup := cbStartupBackup.ItemIndex;
end;

procedure TcfgOptions.cbClearDeletedChange(Sender: TObject);
begin
  xSettings.ClearDeletedPeriod := cbClearDeleted.ItemIndex;
end;

procedure TcfgOptions.cbCheckUpdatesChange(Sender: TObject);
begin
  xSettings.AutoUpdates := cbCheckUpdates.ItemIndex;
end;

procedure TcfgOptions.cbVernacularNamesChange(Sender: TObject);
begin
  xSettings.VernacularNamesLanguage := cbVernacularNames.ItemIndex;
end;

procedure TcfgOptions.eBackupPathChange(Sender: TObject);
begin
  xSettings.BackupFolder := eBackupPath.Text;
end;

procedure TcfgOptions.eBandSupplierButtonClick(Sender: TObject);
var
  FSupplierId: Integer;
begin
  FSupplierId := xSettings.DefaultBandSupplier;
  FindDlg(tbInstitutions, eBandSupplier, FSupplierId, '', COL_ABBREVIATION);
  xSettings.DefaultBandSupplier := FSupplierId;
end;

procedure TcfgOptions.eBandSupplierKeyPress(Sender: TObject; var Key: char);
var
  FSupplierId: Integer;
begin
  //FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FSupplierId := xSettings.DefaultBandSupplier;
    FindDlg(tbInstitutions, eBandSupplier, FSupplierId, Key, COL_ABBREVIATION);
    xSettings.DefaultBandSupplier := FSupplierId;
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    xSettings.DefaultBandSupplier := 0;
    eBandSupplier.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> key }
  //if (Key = #13) and (xSettings.UseEnterAsTab) then
  //begin
  //  if (Sender is TEditButton) then
  //    Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
  //  else
  //    SelectNext(Sender as TWinControl, True, True);
  //  Key := #0;
  //end;
end;

procedure TcfgOptions.FormCreate(Sender: TObject);
begin
  FThumbManager := TThumbnailManager.Create;
end;

procedure TcfgOptions.FormDestroy(Sender: TObject);
begin
  xSettings.SaveToFile;

  FThumbManager.Free;
end;

function TcfgOptions.IsLikelyUrl(const aValue: String): Boolean;
var
  S: String;
begin
  S := LowerCase(Trim(aValue));
  Result := (Pos('://', S) > 0) or (Pos('mailto:', S) = 1) or (Pos('www.', S) = 1);
end;

function TcfgOptions.MigrateMediaPaths(const aTableName, aOldBaseFolder, aNewBaseFolder: String;
  MustMoveFiles: Boolean; aSkipUrls: Boolean): Integer;
var
  QrySel: TSQLQuery;
  PrevTransActive, WasMoved: Boolean;
  OldRelPath, OldAbsPath, NewAbsPath: String;
begin
  Result := 0;

  QrySel := TSQLQuery.Create(nil);
  QrySel.SQLConnection := DMM.sqlCon;
  QrySel.MacroCheck := True;

  try
    QrySel.SQL.Text := 'SELECT file_path FROM %atable';
    //if (aTableName = TBL_DOCUMENTS) and (aSkipUrls) then
    //  QrySel.SQL.Add('WHERE document_type != ''url''');
    QrySel.MacroByName('atable').Value := aTableName;
    QrySel.Open;

    while not QrySel.EOF do
    begin
      OldRelPath := Trim(QrySel.FieldByName(COL_FILE_PATH).AsString);
      if (OldRelPath <> EmptyStr) and (not (aSkipUrls and IsLikelyUrl(OldRelPath))) then
      begin
        OldAbsPath := CreateAbsolutePath(OldRelPath, aOldBaseFolder);
        NewAbsPath := CreateAbsolutePath(OldRelPath, aNewBaseFolder);

        if not FileExists(OldAbsPath) then
          raise Exception.CreateFmt(rsErrorFileNotFound, [OldAbsPath]);

        if not SameText(OldAbsPath, NewAbsPath) then
        begin
          if not ForceDirectory(ExtractFileDir(NewAbsPath)) then
            raise Exception.Create(rsErrorCreateFolder + ' ' + NewAbsPath);
          if not CopyFile(OldAbsPath, NewAbsPath, True) then
            raise Exception.CreateFmt(rsErrorCopyingFile, [OldAbsPath, NewAbsPath]);

          WasMoved := FileExists(NewAbsPath);
          if WasMoved and MustMoveFiles then
          begin
            DeleteFile(OldAbsPath);
          end;

          Inc(Result);
        end;
      end;

      QrySel.Next;
    end;
    QrySel.Close;
  finally
    QrySel.Free;
  end;
end;

procedure TcfgOptions.navMenuNavigate(Sender: TObject; Index: Integer);
begin
  nbPages.PageIndex := navMenu.SelectedIndex;
end;

procedure TcfgOptions.pBottomHelpButtonClick(Sender: TObject);
begin
  OpenHelp(HELP_SETTINGS);
end;

procedure TcfgOptions.RefreshCacheSizeDisplay;
var
  SizeBytes: Int64;
begin
  if Assigned(FThumbManager) then
  begin
    SizeBytes := FThumbManager.GetCacheSizeBytes;
    txtThumbnailCacheSize.Caption := FormatBytes(SizeBytes);
    btnClearThumbnailCache.Enabled := SizeBytes > 0;
  end;
end;

procedure TcfgOptions.RefreshTemporaryFilesSize;
const
  KB = 1024;         // 1 KB = 1024 bytes
  MB = 1024 * KB;    // 1 MB = 1024 KB
  GB = 1024 * MB;    // 1 GB = 1024 MB
var
  SizeInBytes: Int64;
begin
  if not DirectoryExists(ConcatPaths([AppDataDir, 'map-cache'])) then
    CreateDir(ConcatPaths([AppDataDir, 'map-cache']));
  SizeInBytes := GetDirectorySize(ConcatPaths([AppDataDir, 'map-cache']));

  if SizeInBytes >= GB then
    lblTemporaryFilesInfo.Caption := Format('%.2f GB', [SizeInBytes / GB])
  else if SizeInBytes >= MB then
    lblTemporaryFilesInfo.Caption := Format('%.2f MB', [SizeInBytes / MB])
  else if SizeInBytes >= KB then
    lblTemporaryFilesInfo.Caption := Format('%.2f KB', [SizeInBytes / KB])
  else
    lblTemporaryFilesInfo.Caption := Format('%d bytes', [SizeInBytes]);
end;

function TcfgOptions.ConfirmAndMigrateMediaPaths(aOldBaseFolder, aNewBaseFolder: String): Integer;
var
  ImgMovedCount, AudMovedCount, VidMovedCount, DocMovedCount, TotalMovedCount: Integer;
  Msg: String;
  Dlg: TTaskDialog;
  MustMoveFiles: Boolean;
begin
  Result := mrCancel;

  Msg := Format(rsPromptMigrateMediaPath, [aOldBaseFolder, aNewBaseFolder]);

  Dlg := TTaskDialog.Create(Self);
  try
    Dlg.Caption := APP_NAME;
    Dlg.Title := rsMediaFolderChanged;
    Dlg.Text := Msg;
    Dlg.CommonButtons := [tcbCancel];
    Dlg.Flags := Dlg.Flags + [tfUseCommandLinks];
    with TTaskDialogButtonItem(Dlg.Buttons.Add) do
    begin
      Caption := rsChangeFolderAndMoveFiles;
      CommandLinkHint := rsHintChangeFolderAndMoveFiles;
      ModalResult := 101;
    end;
    with TTaskDialogButtonItem(Dlg.Buttons.Add) do
    begin
      Caption := rsChangeFolderAndCopyFiles;
      CommandLinkHint := rsHintChangeFolderAndCopyFiles;
      ModalResult := 102;
    end;
    with TTaskDialogButtonItem(Dlg.Buttons.Add) do
    begin
      Caption := rsChangeFolderOnly;
      CommandLinkHint := rsHintChangeFolderOnly;
      ModalResult := 103;
    end;
    if not Dlg.Execute then
      Exit(mrCancel);
    Result := Dlg.ModalResult;
  finally
    Dlg.Free;
  end;

  if not Result = 103 then
  begin
    MustMoveFiles := Result = 101;
    try
      ImgMovedCount := MigrateMediaPaths(TBL_IMAGES, aOldBaseFolder, aNewBaseFolder, MustMoveFiles, False);
      AudMovedCount := MigrateMediaPaths(TBL_AUDIO_LIBRARY, aOldBaseFolder, aNewBaseFolder, MustMoveFiles, False);
      VidMovedCount := MigrateMediaPaths(TBL_VIDEOS, aOldBaseFolder, aNewBaseFolder, MustMoveFiles, False);
      DocMovedCount := MigrateMediaPaths(TBL_DOCUMENTS, aOldBaseFolder, aNewBaseFolder, MustMoveFiles, True);
      TotalMovedCount := ImgMovedCount + AudMovedCount + VidMovedCount + DocMovedCount;
      MsgDlg(rsMediaMigrationCompleted, Format(rsMigratedMediaPaths, [TotalMovedCount]), mtInformation);
    except
      on E: Exception do
      begin
        MsgDlg(rsTitleError, Format(rsMediaMigrationError, [E.Message]), mtWarning);
        Result := mrCancel;
      end;
    end;
  end;
end;

procedure TcfgOptions.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  // Show button to force media folder migration
  //btnForceMediaMigration.Visible := ActiveUser.IsAdmin;

  //SBox.VertScrollBar.Position := 0;
  navMenu.SelectedIndex := 0;
  navMenu.Items[0].Caption := rsSettingsGeneral;
  navMenu.Items[1].Caption := rsSettingsAppearance;
  navMenu.Items[2].Caption := rsSettingsCollection;
  navMenu.Items[3].Caption := rsSettingsMedia;
  navMenu.Items[4].Caption := rsSettingsSecurityAndPrivacy;
  navMenu.Items[5].Caption := rsSettingsBackup;
  navMenu.Items[6].Caption := rsSettingsTrobleshooting;

  cbStartPage.Items.Clear;
  cbStartPage.Items.Add(rsCaptionExpeditions);
  cbStartPage.Items.Add(rsTitleSurveys);
  cbStartPage.Items.Add(rsTitleSightings);
  cbStartPage.Items.Add(rsTitleSpecimens);
  cbStartPage.Items.Add(rsTitleBands);
  cbStartPage.Items.Add(rsTitleIndividuals);
  cbStartPage.Items.Add(rsTitleCaptures);
  cbStartPage.Items.Add(rsTitleNests);
  cbStartPage.Items.Add(rsTitleResearchers);
  cbStartPage.Items.Add(rsTitleProjects);
  cbStartPage.Items.Add(rsTitlePermits);
  cbStartPage.Items.Add(rsTitleGazetteer);
  cbStartPage.Items.Add(rsTitleCoordinateConverter);

  cbClearDeleted.Items[0] := rsNever;

  cbCheckUpdates.Items.Clear;
  cbCheckUpdates.Items.Add(rsNever);
  cbCheckUpdates.Items.Add(rsDaily);
  cbCheckUpdates.Items.Add(rsWeekly);
  cbCheckUpdates.Items.Add(rsMonthly);

  bgSelectedTheme.Items[0].Caption := rsAuto;
  bgSelectedTheme.Items[1].Caption := rsDark;
  bgSelectedTheme.Items[2].Caption := rsLight;

  cbVernacularNames.Items.Clear;
  cbVernacularNames.Items.Add(rsEnglish);
  cbVernacularNames.Items.Add(rsPortuguese);
  cbVernacularNames.Items.Add(rsSpanish);

  bgMoveMediaFile.Items[0].Caption := rsMoveMediaFiles;
  bgMoveMediaFile.Items[1].Caption := rsCopyMediaFiles;

  cbStartupBackup.Items.Assign(cbCheckUpdates.Items);

  pManageBackups.Enabled := not (ActiveUser.IsVisitor);

  LoadConfig;

  lblShowOutliers.Enabled := tsUseConditionalFormatting.Checked;
  tsShowOutliers.Enabled := tsUseConditionalFormatting.Checked;
  lblWriteDetailedLogs.Enabled := tsWriteLogs.Checked;
  tsWriteDetailedLogs.Enabled := tsWriteLogs.Checked;

  RefreshCacheSizeDisplay;
  RefreshTemporaryFilesSize;
end;

procedure TcfgOptions.lblPrivacyTermsClick(Sender: TObject);
begin
  OpenHelp(HELP_PRIVACY);
end;

procedure TcfgOptions.LoadConfig;
begin
  FLoadingConfig := True;
  try
  { GENERAL PARAMETERS AND INTERFACE }
  cbStartPage.ItemIndex := xSettings.StartPage;
  tsConfirmCancel.Checked := xSettings.ConfirmCancel;
  cbClearDeleted.ItemIndex := xSettings.ClearDeletedPeriod;
  tsEnterAsTab.Checked := xSettings.UseEnterAsTab;

  { APPEARANCE }
  bgSelectedTheme.ItemIndex := xSettings.SelectedTheme;
  tsAutoSizeColumns.Checked := xSettings.AutoAdjustColumns;
  sliderRowHeight.Value := (xSettings.DefaultRowHeight - MIN_ROW_HEIGHT) div 2;
  tsUseConditionalFormatting.Checked := xSettings.UseConditionalFormatting;
  tsShowOutliers.Checked := xSettings.ShowOutliersOnGrid;

  { COLLECTION }
  cbVernacularNames.ItemIndex := xSettings.VernacularNamesLanguage;
  //cbMainTaxonomy.ItemIndex := xSettings.Taxonomy;
  tsShowSynonyms.Checked := xSettings.ShowSynonyms;
  if xSettings.DefaultBandSupplier > 0 then
    eBandSupplier.Text := GetName(TBL_INSTITUTIONS, COL_ABBREVIATION, COL_INSTITUTION_ID, xSettings.DefaultBandSupplier);
  tsRememberCollectionInfo.Checked := xSettings.RememberCollectionInfo;
  tsAutoFillCoordinates.Checked := xSettings.AutoFillCoordinates;

  { MEDIA }
  txtMediaPath.Caption := MinimizeName(xSettings.MediaStorageFolder, txtMediaPath.Canvas, txtMediaPath.Width);
  bgMoveMediaFile.ItemIndex := Ord(xSettings.MoveOriginalFile);
  tsDeleteMediaFile.Checked := xSettings.DeleteMediaFile;
  tsOpenAfterExport.Checked := xSettings.OpenFileAfterExport;

  { SECURITY }
  tsRememberUser.Checked := xSettings.RememberUser;
  tsRememberConnection.Checked := xSettings.RememberConnection;
  cbCheckUpdates.ItemIndex := xSettings.AutoUpdates;

  { PRIVACY }
  tsWriteLogs.Checked := xSettings.AllowWriteLogs;
  tsWriteDetailedLogs.Checked := xSettings.WriteDetailedLogs;
  tsAllowUsageData.Checked := xSettings.AllowSendUsageData;

  { BACKUP AND RESTORE }
  eBackupPath.Text := xSettings.BackupFolder;
  cbStartupBackup.ItemIndex := xSettings.AutomaticBackup;
  finally
    FLoadingConfig := False;
  end;

end;

procedure TcfgOptions.sbCheckUpdatesNowClick(Sender: TObject);
begin
  LogInfo('Check Xolmis updates');
  case CheckUpdates of
    ckrNone: ;
    ckrUpdated: MsgDlg(rsCheckUpdates, rsIsUpToDate, mtInformation);
    ckrNewVersion:
    begin
      if MsgDlg(rsCheckUpdates, Format(rsNewUpdateAvailable, [APP_NAME]), mtConfirmation) then
        RunUpdate;
    end;
    ckrError: ;
  end;
end;

procedure TcfgOptions.sbClearLogFilesClick(Sender: TObject);
var
  FLog: String;
begin
  FLog := ConcatPaths([AppDataDir, LOG_FILE]);
  if FileExists(FLog) then
    DeleteFile(FLog);
end;

procedure TcfgOptions.sbNewBackupClick(Sender: TObject);
begin
  GravaStat(Name, TComponent(Sender).Name, 'click');

  VacuumIntoBackup; //NewBackup;
end;

procedure TcfgOptions.sbRestoreBackupClick(Sender: TObject);
begin
  GravaStat(Name, TComponent(Sender).Name, 'click');
  if not MsgDlg(rsTitleRestore, rsRestoreBackupPrompt, mtConfirmation) then
    Exit;

  OpenDlg.InitialDir:= xSettings.BackupFolder;
  OpenDlg.DefaultExt := '.zip';
  OpenDlg.Filter := 'Backup files|*.zip';
  OpenDlg.Options := [ofFileMustExist, ofEnableSizing];
  OpenDlg.Title := rsOpenBackupFile;
  if OpenDlg.Execute then
    RestoreBackup(OpenDlg.FileName);
end;

procedure TcfgOptions.sliderRowHeightChangeValue(Sender: TObject);
begin
  xSettings.DefaultRowHeight := MIN_ROW_HEIGHT + (sliderRowHeight.Value * 2);
  // Notify modules to update row height
  EventBus.Publish(evDefaultRowHeightChanged);
end;

procedure TcfgOptions.tsAllowUsageDataChange(Sender: TObject);
begin
  xSettings.AllowSendUsageData := tsAllowUsageData.Checked;
end;

procedure TcfgOptions.tsAutoFillCoordinatesChange(Sender: TObject);
begin
  xSettings.AutoFillCoordinates := tsAutoFillCoordinates.Checked;
end;

procedure TcfgOptions.tsAutoSizeColumnsChange(Sender: TObject);
begin
  xSettings.AutoAdjustColumns := tsAutoSizeColumns.Checked;
  // Notify modules to auto adjust columns or not
  EventBus.Publish(evAutoAdjustColumnsChanged);
end;

procedure TcfgOptions.tsConfirmCancelChange(Sender: TObject);
begin
  xSettings.ConfirmCancel := tsConfirmCancel.Checked;
end;

procedure TcfgOptions.tsDeleteMediaFileChange(Sender: TObject);
begin
  xSettings.DeleteMediaFile := tsDeleteMediaFile.Checked;
end;

procedure TcfgOptions.tsEnterAsTabChange(Sender: TObject);
begin
  xSettings.UseEnterAsTab := tsEnterAsTab.Checked;
end;

procedure TcfgOptions.tsOpenAfterExportChange(Sender: TObject);
begin
  xSettings.OpenFileAfterExport := tsOpenAfterExport.Checked;
end;

procedure TcfgOptions.tsRememberCollectionInfoChange(Sender: TObject);
begin
  xSettings.RememberCollectionInfo := tsRememberCollectionInfo.Checked;
end;

procedure TcfgOptions.tsRememberConnectionChange(Sender: TObject);
begin
  xSettings.RememberConnection := tsRememberConnection.Checked;
  if tsRememberConnection.Checked then
    xSettings.LastConnection := databaseConnection.Name
  else
    xSettings.Delete('SECURITY', 'LastConnection');
end;

procedure TcfgOptions.tsRememberUserChange(Sender: TObject);
begin
  xSettings.RememberUser := tsRememberUser.Checked;
  if tsRememberUser.Checked then
    xSettings.LastUser := ActiveUser.UserName
  else
    xSettings.Delete('SECURITY', 'LastUser');
end;

procedure TcfgOptions.tsShowOutliersChange(Sender: TObject);
begin
  xSettings.ShowOutliersOnGrid := tsShowOutliers.Checked;
end;

procedure TcfgOptions.tsShowSynonymsChange(Sender: TObject);
begin
  xSettings.ShowSynonyms := tsShowSynonyms.Checked;
end;

procedure TcfgOptions.tsUseConditionalFormattingChange(Sender: TObject);
begin
  xSettings.UseConditionalFormatting := tsUseConditionalFormatting.Checked;

  lblShowOutliers.Enabled := tsUseConditionalFormatting.Checked;
  tsShowOutliers.Enabled := tsUseConditionalFormatting.Checked;
end;

procedure TcfgOptions.tsWriteDetailedLogsChange(Sender: TObject);
begin
  xSettings.WriteDetailedLogs := tsWriteDetailedLogs.Checked;
end;

procedure TcfgOptions.tsWriteLogsChange(Sender: TObject);
begin
  xSettings.AllowWriteLogs := tsWriteLogs.Checked;

  lblWriteDetailedLogs.Enabled := tsWriteLogs.Checked;
  tsWriteDetailedLogs.Enabled := tsWriteLogs.Checked;
end;

end.

