{ Xolmis Global library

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

unit utils_global;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Variants, DateUtils, LCLIntf, lazfileutils, FileUtil, jsonconf, fgl, StrUtils,
  Forms, Controls, Dialogs, Menus, Buttons, Graphics, DB, SQLDB,
  utils_system, data_types, data_providers, models_record_types,
  udm_main, ucfg_database;

const
  APP_NAME: String           = 'Xolmis';
  PRE_RELEASE_STAGE: String  = 'Beta';
  XOLMIS_MOBILE: String      = 'Xolmis Mobile';
  XOLMIS_DESKTOP: String     = 'Xolmis Desktop';

const
  DEFAULT_SETTINGS_FILE: String   = 'settings.json';
  DEBUG_SETTINGS_FILE: String     = 'settings_debug.json';
  LOG_FILE: String                = 'xlmslog.txt';
  GEO_BANK_FILE: String           = 'geobank.dat';
  NULL_DATE_STR: String           = '30/12/1500';
  NULL_TIME_STR: String           = '00:00:00';

  MIN_ROW_HEIGHT: Integer         = 21; // in pixels
  MAX_ROW_HEIGHT: Integer         = 65; // in pixels
  DEFAULT_ROW_HEIGHT: Integer     = 25; // in pixels
  MAX_LOG_SIZE: Integer           = 5;  // in MB

  { Format masks constants }
const
  MASK_LONGITUDE: String            = '##00.00000000';
  MASK_LATITUDE: String             = '#00.00000000';
  MASK_LONGITUDE_ZERO_BLANK: String = '##00.00000000;;''''';
  MASK_LATITUDE_ZERO_BLANK: String  = '#00.00000000;;''''';
  MASK_NUM_INTERNO: String          = '###,###,###,###,###';
  MASK_INTEGER: String              = '#,##0';
  MASK_INTEGER_NEGATIVE: String     = '#,##0;##,##0';
  MASK_ONE_DECIMAL: String          = '#,##0.0';
  MASK_TWO_DECIMAL: String          = '#,##0.00';
  MASK_SHORT_DATE: String           = 'dd/mm/yyyy';
  MASK_ISO_DATE: String             = 'yyyy-mm-dd';
  MASK_ISO_DATE_TIME: String        = 'yyyy-mm-dd hh:nn:ss';
  MASK_DISPLAY_TIME: String         = 'hh:nn';
  MASK_EDIT_TIME: String            = '!90:00;1;_';
  MASK_EDIT_CEP: String             = '!00000-000;0;_';
  MASK_EDIT_PHONE: String           = '!(00)_0000-0000;0;_';
  MASK_EDIT_MOBILE_PHONE: String    = '!(00)_000_000_000;0;_';

  { Hashtags }
const
  HASHTAG_ALL: array of String        = ('#tudo', '#all');
  HASHTAG_MARKED: array of String     = ('#marcados', '#marked');
  HASHTAG_UNMARKED: array of String   = ('#naomarcados', '#unmarked');
  HASHTAG_FILTER: array of String     = ('#filtro', '#filter');
  HASHTAG_DELETED: array of String    = ('#lixo', '#deleted');
  HASHTAG_PRINT_QUEUE: array of String = ('#fila', '#queued', '#toprint');
  HASHTAG_ORDER: array of String      = ('#ordem', '#order', '#ord');
  HASHTAG_FAMILY: array of String     = ('#familia', '#family', '#fam');
  HASHTAG_GENUS: array of String      = ('#genero', '#genus', '#gen');
  HASHTAG_SPECIES: array of String    = ('#especie', '#species', '#sp');
  HASHTAG_SITE: array of String       = ('#local', '#site');
  HASHTAG_QUALIFIER: array of String  = ('#quali', '#qualifier');
  HASHTAG_PARENT: array of String     = ('#superior', '#parent');
  HASHTAG_RANK: array of String       = ('#nivel', '#categoria', '#rank');
  HASHTAG_LISTS: array of String      = ('#listas', '#lists');
  HASHTAG_SQL: array of String        = ('#sql', '#sqlfilter');

  { Help files }
const
  HELP_INDEX: String          = 'index.html';
  HELP_LICENSE: String        = 'license.html';
  HELP_PRIVACY: String        = 'privacy.html';
  HELP_THIRD_PARTY: String    = 'third-party.html';
  HELP_FEEDBACK: String       = 'feedback.html';
  HELP_GLOSSARY: String       = 'glossary.html';
  HELP_INSTALLING: String     = 'installing.html';
  HELP_INTERFACE: String      = 'interface.html';
  HELP_INTRODUCTION: String   = 'introduction.html';
  HELP_RELEASE_NOTES: String  = 'release-notes.html';
  HELP_XOLMIS_MOBILE: String  = 'xolmis-mobile.html';

  HELP_AUDIO_RECORDINGS: String = 'audio-recordings.html';
  HELP_BANDS: String            = 'bands.html';
  HELP_BOTANICAL_TAXA: String   = 'botanical-taxa.html';
  HELP_CAPTURES: String         = 'captures.html';
  HELP_DOCUMENTS: String        = 'documents.html';
  HELP_EGGS: String             = 'eggs.html';
  HELP_EXPEDITIONS: String      = 'expeditions.html';
  HELP_FEATHERS: String         = 'feathers.html';
  HELP_GAZETTEER: String        = 'gazetteer.html';
  HELP_IMAGES: String           = 'images.html';
  HELP_INDIVIDUALS: String      = 'individuals.html';
  HELP_INSTITUTIONS: String     = 'institutions.html';
  HELP_METHODS: String          = 'methods.html';
  HELP_NESTS: String            = 'nests.html';
  HELP_PERMITS: String          = 'permits.html';
  HELP_PROJECTS: String         = 'projects.html';
  HELP_RESEARCHERS: String      = 'researchers.html';
  HELP_SAMPLING_PLOTS: String   = 'sampling-plots.html';
  HELP_SIGHTINGS: String        = 'sightings.html';
  HELP_SPECIMENS: String        = 'specimens.html';
  HELP_SURVEYS: String          = 'surveys.html';
  HELP_TAXA: String             = 'taxa.html';
  HELP_USERS: String            = 'users.html';
  HELP_VIDEOS: String           = 'videos.html';
  HELP_OCCURRENCE_POINTS: String = 'occurrence-points.html';

  HELP_ADDING_AND_EDITING_DATA: String    = 'adding-and-editing-data.html';
  HELP_CONNECTIONS: String                = 'connections.html';
  HELP_COORDINATES_CONVERTER: String      = 'coordinates-converter.html';
  HELP_EXPORTING_DATA: String             = 'exporting-data.html';
  HELP_IMPORTING_DATA: String             = 'importing-data.html';
  HELP_MAP: String                        = 'map.html';
  HELP_PRINT_DATA: String                 = 'print-data.html';
  HELP_RECORD_HISTORY: String             = 'record-history.html';
  HELP_RECORD_VERIFICATIONS: String       = 'record-verifications.html';
  HELP_SEARCH_AND_FILTERING_DATA: String  = 'search-and-filtering-data.html';
  HELP_SETTINGS: String                   = 'settings.html';
  HELP_SUMMARY: String                    = 'summary.html';
  HELP_MAINTENANCE: String                = 'maintenance.html';

  { File extensions }
const
  TEXT_EXTENSIONS: array of String = ('.doc','.docx','.odt','.rtf','.txt','.md','.adoc','.tex','.pages');
  SPREADSHEET_EXTENSIONS: array of String = ('.xls','.xlsx','.xlsm','.ods','.csv','.tsv','.numbers');
  PRESENTATION_EXTENSIONS: array of String = ('.ppt','.pptx','.pps','.ppsx','.odp','.key');
  PDF_EXTENSIONS: array of String = ('.pdf','.xps');
  SCRIPT_EXTENSIONS: array of String = ('.r','.rmd','.rscript','.qmd','.py','.ipynb','.sql','.psql','.jl',
    '.sh','.bash','.bat','.ps1','.iss','.pl','.rb','.wl');
  WEBPAGE_EXTENSIONS: array of String = ('.htm','.html','.xhtml','.php','.js','.ts','.css','.asp','.aspx',
    '.jsp','.cgi','.wasm');
  SOURCE_CODE_EXTENSIONS: array of String = ('.java','.c','.cpp','.cc','.h','.hpp','.cs','.go','.vb','.lua',
    '.swift','.kt','.kts','.dart','.pas','.pp','.inc','.lpi','.lpr','.lpk','.lfm','.lrs','.dpr','.dproj','.dfm',
    '.dpk','.fmx','.cbl','.cob','.po','.for','.f90','.f95','.hs','.ml','.mli','.ocaml','.scm','.ss','.lisp',
    '.cl','.cu','.scala','.ex','.exs','.erl','.hrl','.adb','.ads','.groovy','.clj','.cljs','.rs');
  INTEROPERABLE_EXTENSIONS: array of String = ('.xml','.json','.ndjson','.jsonl','.yaml','.yml','.rdf','.owl',
    '.dwc','.abc','.toml','.ini','.parquet','.orc');
  GIS_EXTENSIONS: array of String = ('.kml','.kmz','.gpx','.geojson','.shp','.qgs','.qgz','.qlr','.qml','.gpkg',
    '.aprx','.lpkx','.mpkx','.tbx','.mxd','.lyr','.geotiff','.grib','.vrt');
  IMAGE_EXTENSIONS: array of String = ('.jpg','.jpeg','.jpe','.jfif','.png','.bmp','.tif','.tiff','.gif','.xcf',
    '.xpm','.pbm','.pgm','.ppm','.psd','.psb','.webp','.heic','.heif','.hif','.dng','.raw','.cr2','.cr3','.nef','.nrw',
    '.arw','.srf','.sr2','.raf','.orf','.rw2','.rwl','.pef','.kdc','.mrw','.afphoto','.j2k','.jp2','.jxr',
    '.wdp','.hdp','.jxl','.tga');
  AUDIO_EXTENSIONS: array of String = ('.wav','.mp3','.aac','.flac','.wma','.ogg','.midi','.mid','.aif','.aiff');
  VIDEO_EXTENSIONS: array of String = ('.mp4','.mpg','.mpeg','.wmv','.avi','.mov','.m4v','.mkv','.webm','.3gp',
    '.vob','.mts','.m2ts','.avif');
  VECTORIAL_EXTENSIONS: array of String = ('.ai','.cdr','.svg','.svgz','.dwg','.dxf','.emf','.wmf','.wmz','.eps',
    '.odg','.skp','.indd','.idml','.af','.afdesign','.afpub','.cnv','.dia','.ccdx');
  DATABASE_EXTENSIONS: array of String = ('.db','.db3','.dbf','.sqlite','.sqlite3','.sdb3','.fdb','.gdb',
    '.accdb','.mdb','.odb','.myd','.myi','.ibd','.pgsql','.bson','.tpy','.duckdb');
  ARCHIVE_EXTENSIONS: array of String = ('.zip','.7z','.rar','.tar','.gz','.bz2','.zoo','.arc','.lzma','.xz','.pea');
  BIBLIOGRAPHY_EXTENSIONS: array of String = ('.bib','.ris','.endnote','.enl','.csl','.cff');
  STATISTIC_EXTENSIONS: array of String = ('.sav','.dta','.sas7bdat','.mat','.m','.rdata','.rds','.h5','.hdf5',
    '.nc','.netcdf','.dat','.nb','.fits','.fts','.fit');
  METADATA_EXTENSIONS: array of String = ('.exif','.tdms');
  BIOINFORMATIC_EXTENSIONS: array of String = ('.pdb','.fasta','.fa','.fastq','.fq','.gb','.gbk','.vcf','.bcf',
    '.gff','.gff3','.gtf','.sam','.bam','.cram','.bed','.sdf','.mmcif','.mol2','.cel','.gct','.phy','.nex',
    '.nexus','.aln','.stockholm','.obo','.mesquite','.trees','.tre','.nwk','.dnd');
  EBOOK_EXTENSIONS: array of String = ('.epub','.mobi','.azw','.azw3','.kf8','.lit','.fb2','.ibooks','.djvu');
  NOTES_EXTENSIONS: array of String = ('.one','.enex','.jex');

  SUPPORTED_IMAGE_EXTENSIONS: array of String = ('.png','.xpm','.bmp','.jpeg','.jpg','.jpe','.jfif',
    '.tif','.tiff','.pbm','.pgm','.ppm');
  SUPPORTED_AUDIO_EXTENSIONS: array of String = ('.wav','.mp3','.aac','.flac', '.wma');
  SUPPORTED_VIDEO_EXTENSIONS: array of String = ('.avi','.mp4','.m4v','.mov','.wmv','.mkv');
  UNSUPPORTED_IMAGE_EXTENSIONS: array of String = ('.gif','.xcf','.psd','.psb','.webp','.heic','.heif','.hif','.dng',
    '.raw','.cr2','.cr3','.nef','.nrw','.arw','.srf','.sr2','.raf','.orf','.rw2','.rwl','.pef','.kdc','.mrw',
    '.afphoto','.j2k','.jp2','.jxr','.wdp','.hdp','.jxl','.tga');

type
  THistoryAction = (haCreated, haEdited, haDeleted, haRestored);
  TLogEventAction = (leaStarting, leaEnd, leaStart, leaFinish, leaOpen, leaClose, leaActiveTab,
    leaExecute, leaCommit, leaRollback);
  TAppEvent = (evGazetteerChanged, evMethodCategoryChanged, evAutoAdjustColumnsChanged, evDefaultRowHeightChanged,
    evDatabaseRestored, evThemeChanged, evThemeStateCapture);


const
  HISTORY_ACTIONS: array [THistoryAction] of String = ('I', 'U', 'D', 'R');
  LOG_EVENT_ACTIONS: array[TLogEventAction] of String = ('STARTING', 'END', 'START', 'FINISH', 'OPEN', 'CLOSE',
    'ACTIVE TAB', 'EXECUTE', 'COMMIT', 'ROLLBACK');

type
  TMethodArray = array of TMethod;
  TEventHandler = procedure of object;

  { TEventBus }

  TEventBus = class
  private
    FSubscribers: array[TAppEvent] of TMethodArray;
    class function MethodsEqual(const ALeft, ARight: TMethod): Boolean; static;
    function IndexOfSubscriber(E: TAppEvent; const AMethod: TMethod): Integer;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Subscribe(E: TAppEvent; Handler: TEventHandler);
    procedure Publish(E: TAppEvent);
    procedure Unsubscribe(E: TAppEvent; Handler: TEventHandler);
  end;

type
  TMoveMediaType = (mofAlwaysMove, mofAlwaysCopy, mofAlwaysAsk);

  { TXolmisSettings }

  TXolmisSettings = class
  private
    FConfig: TJSONConfig;
    FFileName: String;
    { General }
    FStartPage: Integer;
    FConfirmCancel, FEnterAsTab, FTerminatedOk: Boolean;
    FClearDeletedPeriod: Integer;
    FLastClearDeleted, FLastDatabaseOptimization, FLastAutoUpdate: TDateTime;
    FLastPathUsed: String;
    { Appearance }
    FSelectedTheme: Integer;
    FShowGridLines, FAutoAdjustColumns: Boolean;
    FUseConditionalFormatting: Boolean;
    FShowOutliersOnGrid: Boolean;
    FDefaultRowHeight: Integer;
    FAlternateRowColor: TColor;
    { Collection }
    FVernacularNamesLanguage: Integer;
    //FTaxonomy: Integer;
    FShowSynonyms: Boolean;
    FRememberCollectionInfo, FAutoFillCoordinates: Boolean;
    FLastLocalityId, FLastObserverId, FLastMethodId: Integer;
    FDefaultBandSupplier: Integer;
    { Media }
    FMediaFolder: String;
    FImagesFolder, FAudiosFolder, FVideosFolder, FDocumentsFolder: String;
    FMoveOriginalFile: TMoveMediaType;
    FDeleteMediaFile: Boolean;
    FMediaMigrated: Boolean;
    FOpenAfterExport: Boolean;
    FLastCachePurge: TDateTime;
    { Security }
    FRememberUser, FRememberConnection: Boolean;
    FLastUser, FLastConnection: String;
    FAutoUpdates: Integer;
    { Privacy }
    FAllowWriteLogs, FWriteDetailedLogs, FAllowUsageData: Boolean;
    { Backup }
    FBackupFolder: String;
    FAutomaticBackup: Integer;
    FBackupsToKeep: Integer;
    { CSV options }
    FHaveHeader: Boolean;
    FQuotedAsText: Boolean;
    FDelimiterIndex: Integer;
    FDelimiter: Char;
    FDecimalSeparator: Char;
    procedure SetFileName(aValue: String);
    procedure SetImagesFolder(aValue: String);
    procedure SetAudiosFolder(aValue: String);
    procedure SetVideosFolder(aValue: String);
    procedure SetDocumentsFolder(aValue: String);
    procedure SetBackupFolder(aValue: String);
    procedure SetLastPathUsed(aValue: String);
  public
    { Onboarding }
    FirstBetaVersion,
    FirstAppExecution, FirstDeletedRecord, FirstMediaAdded, FirstSummaryView, FirstColumnsView,
    FirstQuickExport, FirstMapView, FirstNewBatchBands, FirstTransferBands, FirstBandsOpen,
    FirstFeathersOpen, FirstNewBatchNets, FirstProjectsOpen, FirstGazetteerOpen, FirstBotanicalTaxaOpen,
    FirstTaxaOpen, FirstCoordinateConverterOpen, FirstGeoAssistUse, FirstQuickEntryUse, FirstUsersOpen,
    FirstImportWizardUse, FirstImportMobileUse, FirstImportEbirdUse, FirstSettingsOpen, FirstCapturesOpen,
    FirstAutomaticBackup, FirstDeletedRecordsCleaning, FirstSearchUse, FirstFeedback: Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure LoadFromFile;
    procedure LoadMediaFoldersFromDatabase;
    procedure SaveOnboarding(aPath: String; aValue: Boolean);
    procedure SaveToFile;
    procedure Reset;
    procedure Delete(aSection, aKey: String);
  published
    property SettingsFile: String read FFileName write SetFileName;
    { General }
    property StartPage: Integer read FStartPage write FStartPage;
    property ConfirmCancel: Boolean read FConfirmCancel write FConfirmCancel;
    property UseEnterAsTab: Boolean read FEnterAsTab write FEnterAsTab;
    property AppTerminatedOk: Boolean read FTerminatedOk write FTerminatedOk;
    property ClearDeletedPeriod: Integer read FClearDeletedPeriod write FClearDeletedPeriod;
    property LastClearDeleted: TDateTime read FLastClearDeleted write FLastClearDeleted;
    property LastDatabaseOptimization: TDateTime read FLastDatabaseOptimization write FLastDatabaseOptimization;
    property LastAutoUpdate: TDateTime read FLastAutoUpdate write FLastAutoUpdate;
    property LastPathUsed: String read FLastPathUsed write SetLastPathUsed;
    { Appearance }
    property SelectedTheme: Integer read FSelectedTheme write FSelectedTheme;
    property ShowGridLines: Boolean read FShowGridLines write FShowGridLines;
    property AutoAdjustColumns: Boolean read FAutoAdjustColumns write FAutoAdjustColumns;
    property UseConditionalFormatting: Boolean read FUseConditionalFormatting write FUseConditionalFormatting;
    property ShowOutliersOnGrid: Boolean read FShowOutliersOnGrid write FShowOutliersOnGrid;
    property DefaultRowHeight: Integer read FDefaultRowHeight write FDefaultRowHeight;
    property AlternateRowColor: TColor read FAlternateRowColor write FAlternateRowColor;
    { Collection }
    property VernacularNamesLanguage: Integer read FVernacularNamesLanguage write FVernacularNamesLanguage;
    //property Taxonomy: Integer read FTaxonomy write FTaxonomy;
    property ShowSynonyms: Boolean read FShowSynonyms write FShowSynonyms;
    property RememberCollectionInfo: Boolean read FRememberCollectionInfo write FRememberCollectionInfo;
    property AutoFillCoordinates: Boolean read FAutoFillCoordinates write FAutoFillCoordinates;
    property LastLocalityId: Integer read FLastLocalityId write FLastLocalityId;
    property LastObserverId: Integer read FLastObserverId write FLastObserverId;
    property LastMethodId: Integer read FLastMethodId write FLastMethodId;
    property DefaultBandSupplier: Integer read FDefaultBandSupplier write FDefaultBandSupplier;
    { Media }
    property MediaStorageFolder: String read FMediaFolder write FMediaFolder;
    property ImagesFolder: String read FImagesFolder write SetImagesFolder;
    property AudiosFolder: String read FAudiosFolder write SetAudiosFolder;
    property VideosFolder: String read FVideosFolder write SetVideosFolder;
    property DocumentsFolder: String read FDocumentsFolder write SetDocumentsFolder;
    property MoveOriginalFile: TMoveMediaType read FMoveOriginalFile write FMoveOriginalFile;
    property DeleteMediaFile: Boolean read FDeleteMediaFile write FDeleteMediaFile;
    property MediaStorageMigrated: Boolean read FMediaMigrated write FMediaMigrated;
    property OpenFileAfterExport: Boolean read FOpenAfterExport write FOpenAfterExport;
    property LastCachePurgeDate: TDateTime read FLastCachePurge write FLastCachePurge;
    { Security }
    property RememberUser: Boolean read FRememberUser write FRememberUser;
    property LastUser: String read FLastUser write FLastUser;
    property RememberConnection: Boolean read FRememberConnection write FRememberConnection;
    property LastConnection: String read FLastConnection write FLastConnection;
    property AutoUpdates: Integer read FAutoUpdates write FAutoUpdates;
    { Privacy }
    property AllowWriteLogs: Boolean read FAllowWriteLogs write FAllowWriteLogs;
    property WriteDetailedLogs: Boolean read FWriteDetailedLogs write FWriteDetailedLogs;
    property AllowSendUsageData: Boolean read FAllowUsageData write FAllowUsageData;
    { Backup }
    property BackupFolder: String read FBackupFolder write SetBackupFolder;
    property AutomaticBackup: Integer read FAutomaticBackup write FAutomaticBackup;
    property BackupsToKeep: Integer read FBackupsToKeep write FBackupsToKeep;
    { CSV options }
    property HaveHeader: Boolean read FHaveHeader write FHaveHeader;
    property QuotedAsText: Boolean read FQuotedAsText write FQuotedAsText;
    property DelimiterIndex: Integer read FDelimiterIndex write FDelimiterIndex;
    property Delimiter: Char read FDelimiter write FDelimiter;
    property DecimalSeparator: Char read FDecimalSeparator write FDecimalSeparator;
  end;

type
  TNotificationPriority = (npRegular, npImportant);
  TNotificationCategory = (ncMessage, ncAlert, ncSystem);

  { TNotification }

  TNotification = class
  private
    FTitle: String;
    FMessage: String;
    FCategory: TNotificationCategory;
    FPriority: TNotificationPriority;
    FIsRead: Boolean;
    FIsVisible: Boolean;
  public
    constructor Create(const ATitle, AMessage: String; ACategory: TNotificationCategory; APriority: TNotificationPriority);
    procedure MarkAsRead;
    procedure Dismiss;

    property Title: String read FTitle;
    property Message: String read FMessage;
    property Category: TNotificationCategory read FCategory;
    property Priority: TNotificationPriority read FPriority;
    property IsRead: Boolean read FIsRead;
    property IsVisible: Boolean read FIsVisible;
  end;

  TNotificationList = specialize TFPGObjectList<TNotification>;

  TScheduledNotificationCheckProc = procedure of object;

  TScheduledNotificationCheck = record
    CheckName: String;
    ExecuteAtTick: QWord;
    CheckProc: TScheduledNotificationCheckProc;
  end;

var
  wasSafelyTerminated: Boolean;
  databaseConnection: TDBParams;
  xProvider: ISQLProvider;
  xSettings: TXolmisSettings;
  xNotifications: TNotificationList;
  EventBus: TEventBus;

var
  isOpening, isWorking, isClosing: Boolean;
  stopProcess: Boolean;
  isRunning: Boolean;
  FNotificationsNeedUpdate: Boolean;
  MsgValor: String;
  EditSourceStr: String;
  oldPPI: Integer;
  oldRowHeight: Integer;

  { System logging }
  procedure LogEvent(aAction: TLogEventAction; Msg: String);
  procedure LogDebug(Msg: String);
  procedure LogSQL(aSQL: TStrings);
  procedure LogError(Msg: String);
  procedure LogWarning(Msg: String);
  procedure LogInfo(Msg: String);
  function CheckLogsFull: Boolean;
  procedure WriteRecHistory(aTable: TTableType; aAction: THistoryAction; aCodigo: Integer = 0;
    aField: String = ''; aOldValue: String = ''; aNewValue: String = ''; aNote: String = '');
  procedure WriteDiff(const TableType: TTableType; OldRec, NewRec: TXolmisRecord; aNote: String = '');
  procedure GravaStat(const aModule, aControl, aEvent: String);

  { System variables }
  function InstallDir: String;
  function AppDataDir: String;
  function ThumbnailsDir: String;
  function TempDir: String;
  function HelpDir: String;
  function NullDate: TDate;
  function NullTime: TTime;
  function NullDateTime: TDateTime;

  { System settings and user permissions manipulation }
  function NewDatabase: Boolean;
  function DatabaseConfig: Boolean;
  procedure LoadDatabaseParams(aConnectionName: String; aConnector: TSQLConnector);
  function ConnectDatabase: Boolean;
  procedure CloseDatabase;

  { Notification system }
  procedure CreateNotificationList;
  procedure DestroyNotificationList;
  procedure DismissNotification(AIndex: Integer);
  procedure NewNotification(const ATitle, AMessage: String; APriority: TNotificationPriority);
  procedure NewAlert(const ATitle, AMessage: String; APriority: TNotificationPriority);
  procedure NewSystemNotification(const ATitle, AMessage: String; APriority: TNotificationPriority);

  { Help manipulation }
  procedure OpenHelp(aHelpFile: String; aTopic: String = '');

  function HasInternetConnection(const AUrl: String): Boolean;

  function GetFileCategoryFromExt(aExtension: String): TFileCategory;


implementation

uses
  {$IFDEF WINDOWS}WinSock2,{$ENDIF}
  {$IFDEF UNIX}use BaseUnix, NetDB,{$ENDIF}
  utils_locale, utils_conversions, data_management, models_users, udlg_connect, udlg_newdatabase;

const
  DBMETA_MEDIA_IMAGES_FOLDER = 'media_images_folder';
  DBMETA_MEDIA_AUDIOS_FOLDER = 'media_audios_folder';
  DBMETA_MEDIA_VIDEOS_FOLDER = 'media_videos_folder';
  DBMETA_MEDIA_DOCUMENTS_FOLDER = 'media_documents_folder';

function DefaultMediaFolder(const aSubFolder: String): String;
begin
  Result := IncludeTrailingPathDelimiter(ConcatPaths([AppDataDir, aSubFolder]));
end;

procedure WriteMetadataValue(const aKey, aValue: String);
var
  PrevTransActive: Boolean;
begin
  if (not Assigned(DMM)) or (not DMM.sqlCon.Connected) then
    Exit;

  PrevTransActive := DMM.sqlTrans.Active;
  if not PrevTransActive then
    DMM.sqlTrans.StartTransaction;

  try
    WriteDatabaseMetadata(DMM.sqlCon, aKey, aValue);
    if not PrevTransActive then
      DMM.sqlTrans.CommitRetaining;
  except
    if not PrevTransActive then
      DMM.sqlTrans.RollbackRetaining;
    raise;
  end;
end;

function ReadMediaFolderValue(const aKey, aDefaultSubFolder: String): String;
var
  ValueFromDb: String;
begin
  Result := DefaultMediaFolder(aDefaultSubFolder);

  if (not Assigned(DMM)) or (not DMM.sqlCon.Connected) then
    Exit;

  ValueFromDb := Trim(ReadDatabaseMetadata(DMM.sqlCon, aKey));
  if ValueFromDb <> EmptyStr then
    Result := IncludeTrailingPathDelimiter(ValueFromDb);
end;

{ ---------------------------------------------------------------------------------------- }
{ System logging }
{ ---------------------------------------------------------------------------------------- }

const
  LOG_SIZE_CHECK_INTERVAL_MS = 5000; // throttle log size checks so bulk logging (e.g. big imports) stays fast

var
  FLastLogSizeCheckTick: QWord = 0;

function NextOldLogFileName: String;
var
  Logs: TStringList;
begin
  Logs := TStringList.Create;
  try
    Logs.Assign(FindAllFiles(AppDataDir, 'xlmslog-old*.txt'));
    Result := ConcatPaths([AppDataDir, Format('xlmslog-old-%d.txt', [Logs.Count + 1])]);
  finally
    FreeAndNil(Logs);
  end;
end;

{ Renames the current log file and reopens the log, without losing evLog's active state }
procedure RotateActiveLogFile;
var
  currLog: String;
begin
  currLog := ConcatPaths([AppDataDir, LOG_FILE]);

  DMM.evLog.Active := False;
  try
    RenameFile(currLog, NextOldLogFileName);
  finally
    DMM.evLog.FileName := currLog;
    DMM.evLog.Active := True;
  end;

  LogEvent(leaStarting, '=========================================');
  LogWarning('Log file reached the max size, started new log file');
end;

{ Checks the active log file size and rotates it on the fly if it reached the limit.
  Throttled by LOG_SIZE_CHECK_INTERVAL_MS to avoid a FileSize call on every single log write. }
procedure CheckActiveLogSize;
const
  MB = 1024 * 1024;
var
  nowTick: QWord;
begin
  nowTick := GetTickCount64;
  if (FLastLogSizeCheckTick <> 0) and (nowTick - FLastLogSizeCheckTick < LOG_SIZE_CHECK_INTERVAL_MS) then
    Exit;
  FLastLogSizeCheckTick := nowTick;

  if not DMM.evLog.Active or (DMM.evLog.FileName = EmptyStr) then
    Exit;

  if FileExists(DMM.evLog.FileName) and (FileSize(DMM.evLog.FileName) >= (MAX_LOG_SIZE * MB)) then
    RotateActiveLogFile;
end;

procedure LogEvent(aAction: TLogEventAction; Msg: String);
begin
  if not xSettings.AllowWriteLogs then
    Exit;

  CheckActiveLogSize;

  case aAction of
    leaStarting,
    leaEnd,
    leaStart,
    leaFinish,
    leaOpen,
    leaClose,
    leaActiveTab,
    leaCommit,
    leaRollback:
      DMM.evLog.Info(LOG_EVENT_ACTIONS[aAction] + ' | ' + Msg);
    leaExecute:
      DMM.evLog.Debug(LOG_EVENT_ACTIONS[aAction] + ' | ' + Msg);
  end;
end;

procedure LogDebug(Msg: String);
begin
  if not xSettings.AllowWriteLogs then
    Exit;

  CheckActiveLogSize;

  DMM.evLog.Debug(Msg);
end;

procedure LogSQL(aSQL: TStrings);
begin
  if not xSettings.AllowWriteLogs then
    Exit;
  if not xSettings.WriteDetailedLogs then
    Exit;

  CheckActiveLogSize;

  DMM.evLog.Debug(TrimList(aSQL));
end;

procedure LogError(Msg: String);
begin
  if not xSettings.AllowWriteLogs then
    Exit;

  CheckActiveLogSize;

  DMM.evLog.Error(Msg);
end;

procedure LogWarning(Msg: String);
begin
  if not xSettings.AllowWriteLogs then
    Exit;

  CheckActiveLogSize;

  DMM.evLog.Warning(Msg);
end;

procedure LogInfo(Msg: String);
begin
  if not xSettings.AllowWriteLogs then
    Exit;

  CheckActiveLogSize;

  DMM.evLog.Info(Msg);
end;

function CheckLogsFull: Boolean;
const
  KB = 1024;         // 1 KB = 1024 bytes
  MB = 1024 * KB;    // 1 MB = 1024 KB
  //GB = 1024 * MB;    // 1 GB = 1024 MB
var
  currLog: String;
  LogSize: Int64;
  LogSizeMB: Double;
begin
  Result := False;

  LogSizeMB := 0.0;
  currLog := ConcatPaths([AppDataDir, LOG_FILE]);
  if FileExists(currLog) then
  begin
    { If the log file is bigger than MAX_LOG_SIZE in MB }
    LogSize := FileSize(currLog);
    LogSizeMB := (LogSize / MB);
    if (Round(LogSizeMB)) >= MAX_LOG_SIZE then
    begin
      Result := True;
      { Do not log here: evLog is not configured/active yet at this point,
        and TEventLog auto-activates itself (with the wrong file) on first use. }
      RenameFile(currLog, NextOldLogFileName);
    end;
  end;
end;

procedure WriteRecHistory(aTable: TTableType; aAction: THistoryAction; aCodigo: Integer = 0;
    aField: String = ''; aOldValue: String = ''; aNewValue: String = ''; aNote: String = '');
var
  Cod: Integer;
  Qry: TSQLQuery;
begin
  Qry := TSQLQuery.Create(nil);
  with Qry, SQL do
  try
    Database := DMM.sqlCon;
    Transaction := DMM.sqlTrans;
    { Get the autoincrement value of the last inserted record }
    if (aAction = haCreated) and (aTable <> tbNone) and (aCodigo = 0) then
    begin
      Cod := GetLastInsertedKey(aTable);
    end
    else
      Cod := aCodigo;

    { Add record history entry }
    Clear;
    Add(xProvider.RecordHistory.Insert);

    ParamByName('user_id').AsInteger := ActiveUser.Id;
    ParamByName('event_action').AsString := HISTORY_ACTIONS[aAction];
    ParamByName('event_table').AsString := TABLE_NAMES[aTable];
    ParamByName('event_field').AsString := aField;
    ParamByName('record_id').AsInteger := Cod;
    ParamByName('old_value').AsString := aOldValue;
    ParamByName('new_value').AsString := aNewValue;
    ParamByName('notes').AsString := aNote;

    //{$IFDEF DEBUG}
    //LogSQL(SQL);
    //{$ENDIF}

    ExecSQL;

    LogDebug(Format('Record history written for Table=%s, ID=%d', [TABLE_NAMES[aTable], aCodigo]));
  finally
    FreeAndNil(Qry);
  end;
end;

procedure WriteDiff(const TableType: TTableType; OldRec, NewRec: TXolmisRecord; aNote: String);
var
  lstDiff: TStrings;
  D: String;
begin
  if (OldRec = nil) or (NewRec = nil) then
    Exit;

  if OldRec.ClassType <> NewRec.ClassType then
    raise Exception.Create('Record types do not match for Diff operation.');

  lstDiff := TStringList.Create;
  try
    if NewRec.Diff(OldRec, lstDiff) then
    begin
      for D in lstDiff do
      begin
        WriteRecHistory(
          TableType,
          haEdited,
          OldRec.Id,
          ExtractDelimited(1, D, [';']),
          ExtractDelimited(2, D, [';']),
          ExtractDelimited(3, D, [';']),
          aNote
        );
      end;
    end;
  finally
    lstDiff.Free;
  end;
end;

{ Log usage stats }
procedure GravaStat(const aModule, aControl, aEvent: String);
var
  aStat: TUsageStat;
begin
  if xSettings.AllowSendUsageData then
  begin
    aStat.Module := aModule;
    aStat.Control := aControl;
    aStat.Event := aEvent;
    aStat.AddCount;
  end;
end;

{ ---------------------------------------------------------------------------------------- }
{ System variables }
{ ---------------------------------------------------------------------------------------- }

// Get the application/installation path
function InstallDir: String;
var
  s: String;
begin
  s := ExtractFilePath(Application.ExeName);
  s := IncludeTrailingPathDelimiter(s);

  Result := s;
end;

// Get the Xolmis' AppData path
function AppDataDir: String;
var
  s: String;
begin
  s := GetAppConfigDir(False);
  s := IncludeTrailingPathDelimiter(s);

  Result:= s;
  if not DirectoryExists(Result) then
    ForceDirectory(Result);
end;

function ThumbnailsDir: String;
var
  s: String;
begin
  s := ConcatPaths([GetAppConfigDir(False), 'thumbs']);
  s := IncludeTrailingPathDelimiter(s);

  Result:= s;
  if not DirectoryExists(Result) then
    ForceDirectory(Result);
end;

// Get the Xolmis' Temp path
function TempDir: String;
var
  s: String;
begin
  s := ConcatPaths([GetTempDir(False), APP_NAME]);
  s := IncludeTrailingPathDelimiter(s);

  Result := s;
  if not DirectoryExists(Result) then
    ForceDirectory(Result);
end;

function HelpDir: String;
begin
  Result := IncludeTrailingPathDelimiter(ConcatPaths([InstallDir, 'docs']));
end;

function NullDate: TDate;
begin
  Result := StrToDate(NULL_DATE_STR);
end;

function NullTime: TTime;
begin
  Result := StrToTime(NULL_TIME_STR);
end;

function NullDateTime: TDateTime;
begin
  Result := StrToDateTime(NULL_DATE_STR + ' ' + NULL_TIME_STR);
end;

{ ---------------------------------------------------------------------------------------- }
{ System settings and user permissions manipulation }
{ ---------------------------------------------------------------------------------------- }

function DatabaseConfig: Boolean;
begin
  Result := False;

  LogEvent(leaOpen, 'Manage connections');
  Application.CreateForm(TcfgDatabase, cfgDatabase);
  with cfgDatabase do
  try
    GravaStat(Name, '', 'open');
    if ShowModal = mrOK then
      Result := True;
  finally
    FreeAndNil(cfgDatabase);
    LogEvent(leaClose, 'Manage connections');
  end;
end;

procedure LoadDatabaseParams(aConnectionName: String; aConnector: TSQLConnector);
const
  { SQLite constants }
  sqliteOpenModes: array of String = ('CreateUTF8', 'ReadWrite', 'ReadOnly');
  sqliteGUIDFormats: array of String = ('String', 'Binary');
  sqliteStringFormats: array of String = ('Unicode', 'ANSI', 'Choose');
  { Firebird constants }
  fbOpenModes: array of String = ('OpenOrCreate', 'Create', 'Open');
  fbProtocols: array of String = ('Local', 'TCPIP', 'NetBEUI', 'SPX');
  fbGUIDEndians: array of String = ('Little', 'Big');
begin
  databaseConnection.Clear;

  databaseConnection.Name := aConnectionName;
  databaseConnection.LoadParams;

  case databaseConnection.Backend of
    dbSqlite:
      begin
        aConnector.Params.Clear;
        aConnector.ConnectorType := 'SQLite3';
        aConnector.DatabaseName := databaseConnection.Database;
        //aConnector.Params.Add('StringFormat=' + sqliteStringFormats[Ord(databaseConnection.StringFormat)]);
        //aConnector.Params.Add('OpenMode=' + sqliteOpenModes[Ord(databaseConnection.OpenMode)]);
        //aConnector.Params.Add('GUIDFormat=' + sqliteGUIDFormats[Ord(databaseConnection.GUIDFormat)]);
        aConnector.Params.Add('JournalMode=WAL');
        aConnector.Params.Add('ForeignKeys=True');
        {$IFDEF DEBUG}
        aConnector.Params.Add('LockingMode=Normal');
        aConnector.Params.Add('Synchronous=Full');
        {$ELSE}
        aConnector.Params.Add('LockingMode=Exclusive');
        aConnector.Params.Add('Synchronous=Off');
        {$ENDIF}
      end;
    dbFirebird:
      begin
        aConnector.Params.Clear;
        aConnector.ConnectorType := 'Firebird';
        aConnector.DatabaseName := databaseConnection.Database;
        aConnector.HostName := databaseConnection.Server;
        aConnector.UserName := databaseConnection.UserName;
        aConnector.Password := databaseConnection.Password;
        //aConnector.Params.Add('Protocol=' + fbProtocols[Ord(databaseConnection.Protocol)]);
        aConnector.Params.Add('Port=' + IntToStr(databaseConnection.Port));
        aConnector.Params.Add('CharSet=' + databaseConnection.CharacterSet);
        //aConnector.Params.Add('OpenMode=' + fbOpenModes[Ord(databaseConnection.OpenMode)]);
        //aConnector.Params.Add('PageSize=' + IntToStr(databaseConnection.PageSize));
      end;
    dbPostgre:
      begin
        aConnector.Params.Clear;
        aConnector.ConnectorType := 'PostgreSQL';
        aConnector.DatabaseName := databaseConnection.Database;
        aConnector.HostName := databaseConnection.Server;
        aConnector.UserName := databaseConnection.UserName;
        aConnector.Password := databaseConnection.Password;
        aConnector.Params.Add('SSLMode=disable');
        aConnector.Params.Add('Port=' + IntToStr(databaseConnection.Port));
        aConnector.Params.Add('ApplicationName=Xolmis');
      end;
    dbMaria:
      begin
        aConnector.Params.Clear;
        aConnector.ConnectorType := 'Firebird';
        aConnector.DatabaseName := databaseConnection.Database;
        aConnector.HostName := databaseConnection.Server;
        aConnector.UserName := databaseConnection.UserName;
        aConnector.Password := databaseConnection.Password;
        aConnector.Params.Add('UseSSL=False');
        aConnector.Params.Add('Port=' + IntToStr(databaseConnection.Port));
        aConnector.Params.Add('CharSet=' + databaseConnection.CharacterSet);
      end;
  end;
  //aConnector.CheckConnectionDef;
  LogDebug('Database params loaded: ' + aConnector.DatabaseName);
end;

function ConnectDatabase: Boolean;
begin
  Result := False;

  LogEvent(leaOpen, 'Connect dialog');
  dlgConnect := TdlgConnect.Create(nil);
  with dlgConnect do
  try
    if dlgConnect.ShowModal = mrOk then
    begin
      CloseDatabase;
      LoadDatabaseParams(SelectedConnection, DMM.sqlCon);

      try
        if not DMM.sqlCon.Connected then
          DMM.sqlCon.Open;
        LogDebug('Database connected');
        Result := True;
      except
        Result := False;
        raise EDatabaseError.Create(rsErrorConnectingDatabase);
      end;

      if DMM.sqlCon.Connected then
      begin
        UpgradeDatabaseSchema(databaseConnection.Backend);
        xSettings.LoadMediaFoldersFromDatabase;
      end;
    end;
  finally
    FreeAndNil(dlgConnect);
    LogEvent(leaClose, 'Connect dialog');
  end;
end;

procedure CloseDatabase;
begin
  if DMM.sqlCon.Connected then
    DMM.sqlCon.Close;

  databaseConnection.Clear;
end;

function NewDatabase: Boolean;
begin
  Result := False;

  LogEvent(leaOpen, 'New database');
  Application.CreateForm(TdlgNewDatabase, dlgNewDatabase);
  with dlgNewDatabase do
  try
    GravaStat(Name, '', 'open');
    if ShowModal = mrOK then
      Result := True;
  finally
    FreeAndNil(dlgNewDatabase);
    LogEvent(leaClose, 'New database');
  end;
end;

{ ---------------------------------------------------------------------------------------- }
{ Notification system }
{ ---------------------------------------------------------------------------------------- }

procedure CreateNotificationList;
begin
  FNotificationsNeedUpdate := False;

  xNotifications := TNotificationList.Create;

  // Add notifications to the list
end;

procedure DestroyNotificationList;
begin
  if Assigned(xNotifications) then
    xNotifications.Free;
end;

procedure DismissNotification(AIndex: Integer);
begin
  xNotifications[AIndex].Dismiss;

  FNotificationsNeedUpdate := True;
end;

procedure NewNotification(const ATitle, AMessage: String; APriority: TNotificationPriority);
var
  ANotification: TNotification;
begin
  ANotification := TNotification.Create(ATitle, AMessage, ncMessage, APriority);

  xNotifications.Add(ANotification);

  FNotificationsNeedUpdate := True;
end;

procedure NewAlert(const ATitle, AMessage: String; APriority: TNotificationPriority);
var
  ANotification: TNotification;
begin
  ANotification := TNotification.Create(ATitle, AMessage, ncAlert, APriority);

  xNotifications.Add(ANotification);

  FNotificationsNeedUpdate := True;
end;

procedure NewSystemNotification(const ATitle, AMessage: String; APriority: TNotificationPriority);
var
  ANotification: TNotification;
begin
  ANotification := TNotification.Create(ATitle, AMessage, ncSystem, APriority);

  xNotifications.Add(ANotification);

  FNotificationsNeedUpdate := True;
end;

{ ---------------------------------------------------------------------------------------- }
{ Help manipulation }
{ ---------------------------------------------------------------------------------------- }

procedure OpenHelp(aHelpFile: String; aTopic: String);
var
  HelpPath, HelpUrl: String;
begin
  HelpPath := ConcatPaths([HelpDir, aHelpFile]);

  //HelpUrl := FilenameToURI(HelpPath);
  HelpUrl := StringReplace(HelpPath, '\', '/', [rfReplaceAll]);
  //if aTopic <> EmptyStr then
  //  HelpUrl := HelpUrl + '#' + aTopic;
  { #todo : Review OpenHelp: aTopic not used }
  OpenURL(HelpUrl);

  LogDebug('Help file opened: ' + aHelpFile);
end;

function HasInternetConnection(const AUrl: String): Boolean;
var
  Host, Url: String;
  HostStart, HostEnd: Integer;
begin
  Result := False;
  Url := Trim(AUrl);
  if Url = EmptyStr then
    Exit;

  Host := Url;
  HostStart := Pos('://', Host);
  if HostStart > 0 then
    Delete(Host, 1, HostStart + 2);

  HostEnd := Pos('/', Host);
  if HostEnd = 0 then
    HostEnd := Pos('?', Host);
  if HostEnd = 0 then
    HostEnd := Pos('#', Host);
  if HostEnd > 0 then
    Host := Copy(Host, 1, HostEnd - 1);

  if Host <> EmptyStr then
    Result := Assigned(gethostbyname(PChar(Host)));
end;

function GetFileCategoryFromExt(aExtension: String): TFileCategory;

  function ContainsExt(const Arr: array of String; const Ext: String): Boolean;
  var
    i: Integer;
    e, target: String;
  begin
    target := LowerCase(Ext);
    for i := 0 to High(Arr) do
    begin
      e := LowerCase(Arr[i]);
      if SameText(e, target) then
        Exit(True);
    end;
    Result := False;
  end;

begin
  if (aExtension <> '') and (aExtension[1] <> '.') then
    aExtension := '.' + aExtension;
  aExtension := LowerCase(aExtension);

  if ContainsExt(TEXT_EXTENSIONS, aExtension) then
    Result := fcText
  else if ContainsExt(SPREADSHEET_EXTENSIONS, aExtension) then
    Result := fcSpreadsheet
  else if ContainsExt(PRESENTATION_EXTENSIONS, aExtension) then
    Result := fcPresentation
  else if ContainsExt(PDF_EXTENSIONS, aExtension) then
    Result := fcPdf
  else if ContainsExt(IMAGE_EXTENSIONS, aExtension) then
    Result := fcImage
  else if ContainsExt(AUDIO_EXTENSIONS, aExtension) then
    Result := fcAudio
  else if ContainsExt(VIDEO_EXTENSIONS, aExtension) then
    Result := fcVideo
  else if ContainsExt(VECTORIAL_EXTENSIONS, aExtension) then
    Result := fcVectorial
  else if ContainsExt(SCRIPT_EXTENSIONS, aExtension) then
    Result := fcScript
  else if ContainsExt(WEBPAGE_EXTENSIONS, aExtension) then
    Result := fcWebpage
  else if ContainsExt(SOURCE_CODE_EXTENSIONS, aExtension) then
    Result := fcSourceCode
  else if ContainsExt(INTEROPERABLE_EXTENSIONS, aExtension) then
    Result := fcDataset
  else if ContainsExt(DATABASE_EXTENSIONS, aExtension) then
    Result := fcDatabase
  else if ContainsExt(GIS_EXTENSIONS, aExtension) then
    Result := fcGis
  else if ContainsExt(ARCHIVE_EXTENSIONS, aExtension) then
    Result := fcArchive
  else if ContainsExt(STATISTIC_EXTENSIONS, aExtension) then
    Result := fcStatistic
  else if ContainsExt(BIOINFORMATIC_EXTENSIONS, aExtension) then
    Result := fcBioinformatic
  else if ContainsExt(METADATA_EXTENSIONS, aExtension) then
    Result := fcMetadata
  else if ContainsExt(BIBLIOGRAPHY_EXTENSIONS, aExtension) then
    Result := fcBibliography
  else if ContainsExt(NOTES_EXTENSIONS, aExtension) then
    Result := fcNote
  else if ContainsExt(EBOOK_EXTENSIONS, aExtension) then
    Result := fcEbook
  else
    Result := fcOther;
end;

{ TEventBus }

class function TEventBus.MethodsEqual(const ALeft, ARight: TMethod): Boolean;
begin
  Result := (ALeft.Code = ARight.Code) and (ALeft.Data = ARight.Data);
end;

function TEventBus.IndexOfSubscriber(E: TAppEvent; const AMethod: TMethod): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FSubscribers[E]) do
    if MethodsEqual(FSubscribers[E][I], AMethod) then
      Exit(I);

  Result := -1;
end;

constructor TEventBus.Create;
var
  E: TAppEvent;
begin
  for E := Low(TAppEvent) to High(TAppEvent) do
    SetLength(FSubscribers[E], 0);
end;

destructor TEventBus.Destroy;
var
  E: TAppEvent;
begin
  for E := Low(TAppEvent) to High(TAppEvent) do
    SetLength(FSubscribers[E], 0);
  inherited Destroy;
end;

procedure TEventBus.Publish(E: TAppEvent);
var
  I: Integer;
  M: TMethod;
  Handler: TEventHandler;
  Subscribers: TMethodArray;
begin
  Subscribers := Copy(FSubscribers[E]);
  for I := 0 to High(Subscribers) do
  begin
    M := Subscribers[I];
    TMethod(Handler) := M;
    if Assigned(Handler) then
      Handler;
  end;
end;

procedure TEventBus.Subscribe(E: TAppEvent; Handler: TEventHandler);
var
  M: TMethod;
  SubscriberCount: Integer;
begin
  M := TMethod(Handler);
  if not Assigned(Handler) then
    Exit;

  if IndexOfSubscriber(E, M) >= 0 then
    Exit;

  SubscriberCount := Length(FSubscribers[E]);
  SetLength(FSubscribers[E], SubscriberCount + 1);
  FSubscribers[E][SubscriberCount] := M;
end;

procedure TEventBus.Unsubscribe(E: TAppEvent; Handler: TEventHandler);
var
  I: Integer;
  M: TMethod;
begin
  M := TMethod(Handler);
  if not Assigned(Handler) then
    Exit;

  I := IndexOfSubscriber(E, M);
  if I < 0 then
    Exit;

  while I < High(FSubscribers[E]) do
  begin
    FSubscribers[E][I] := FSubscribers[E][I + 1];
    Inc(I);
  end;

  SetLength(FSubscribers[E], Length(FSubscribers[E]) - 1);
end;

{ TXolmisSettings }

procedure TXolmisSettings.SetFileName(aValue: String);
begin
  if FFileName <> EmptyStr then
    SaveToFile;
  FFileName := aValue;
end;

procedure TXolmisSettings.SetImagesFolder(aValue: String);
begin
  FImagesFolder := IncludeTrailingPathDelimiter(aValue);
  WriteMetadataValue(DBMETA_MEDIA_IMAGES_FOLDER, FImagesFolder);
end;

procedure TXolmisSettings.SetLastPathUsed(aValue: String);
begin
  FLastPathUsed := ExtractFileRoot(aValue);
end;

procedure TXolmisSettings.SetVideosFolder(aValue: String);
begin
  FVideosFolder := IncludeTrailingPathDelimiter(aValue);
  WriteMetadataValue(DBMETA_MEDIA_VIDEOS_FOLDER, FVideosFolder);
end;

procedure TXolmisSettings.SetAudiosFolder(aValue: String);
begin
  FAudiosFolder := IncludeTrailingPathDelimiter(aValue);
  WriteMetadataValue(DBMETA_MEDIA_AUDIOS_FOLDER, FAudiosFolder);
end;

procedure TXolmisSettings.SetDocumentsFolder(aValue: String);
begin
  FDocumentsFolder := IncludeTrailingPathDelimiter(aValue);
  WriteMetadataValue(DBMETA_MEDIA_DOCUMENTS_FOLDER, FDocumentsFolder);
end;

procedure TXolmisSettings.SetBackupFolder(aValue: String);
begin
  FBackupFolder := IncludeTrailingPathDelimiter(aValue);
end;

constructor TXolmisSettings.Create;
begin
  inherited;
  {$IFDEF DEBUG}
  FFileName := ConcatPaths([AppDataDir, DEBUG_SETTINGS_FILE]);
  {$ELSE}
  FFileName := ConcatPaths([AppDataDir, DEFAULT_SETTINGS_FILE]);
  {$ENDIF}
  FConfig := TJSONConfig.Create(nil);
  try
    FConfig.Formatted:= True;
    FConfig.Filename:= FFileName;
  except
    Exit;
  end;
end;

destructor TXolmisSettings.Destroy;
begin
  FConfig.Flush;
  FConfig.Free;
  inherited Destroy;
end;

procedure TXolmisSettings.LoadFromFile;
begin
  { General }
  FStartPage := FConfig.GetValue('/GENERAL/StartPage', 12);
  FConfirmCancel := FConfig.GetValue('/GENERAL/ConfirmCancel', False);
  FEnterAsTab := FConfig.GetValue('/GENERAL/EnterAsTab', True);
  FTerminatedOk := FConfig.GetValue('/GENERAL/TerminatedOk', True);
  FClearDeletedPeriod := FConfig.GetValue('/GENERAL/ClearDeletedPeriod', 2);
  FLastClearDeleted := FConfig.GetValue('/GENERAL/LastClearDeleted', NullDateTime);
  FLastDatabaseOptimization := FConfig.GetValue('/GENERAL/LastDatabaseOptimization', NullDateTime);
  FAutoUpdates := FConfig.GetValue('/GENERAL/AutoUpdates', 2);
  FLastAutoUpdate := FConfig.GetValue('/GENERAL/LastAutoUpdate', NullDateTime);
  { Appearance }
  FSelectedTheme := FConfig.GetValue('/APPEARANCE/SelectedTheme', 1);
  FShowGridLines := FConfig.GetValue('/APPEARANCE/ShowGridLines', True);
  FAutoAdjustColumns := FConfig.GetValue('/APPEARANCE/AutoAdjustColumns', True);
  FUseConditionalFormatting := FConfig.GetValue('/APPEARANCE/UseConditionalFormatting', True);
  FShowOutliersOnGrid := FConfig.GetValue('/APPEARANCE/ShowOutliersOnGrid', True);
  FDefaultRowHeight := FConfig.GetValue('/APPEARANCE/DefaultRowHeight', 25);
  FAlternateRowColor := FConfig.GetValue('/APPEARANCE/AlternateRowColor', StringToColor('$00FFFFFF'));
  { Collection }
  FVernacularNamesLanguage := FConfig.GetValue('/COLLECTION/VernacularNamesLanguage', 0);
  //FTaxonomy := FConfig.GetValue('/COLLECTION/Taxonomy', 0);
  FShowSynonyms := FConfig.GetValue('/COLLECTION/ShowSynonyms', True);
  FRememberCollectionInfo := FConfig.GetValue('/COLLECTION/RememberCollectionInfo', True);
  FAutoFillCoordinates := FConfig.GetValue('/COLLECTION/AutoFillCoordinates', True);
  FLastLocalityId := FConfig.GetValue('/COLLECTION/LastLocalityId', 0);
  FLastObserverId := FConfig.GetValue('/COLLECTION/LastObserverId', 0);
  FLastMethodId := FConfig.GetValue('/COLLECTION/LastMethodId', 0);
  FDefaultBandSupplier := FConfig.GetValue('/COLLECTION/DefaultBandSupplier', 0);
  { Media }
  FMediaFolder := FConfig.GetValue('/MEDIA/MediaStorageFolder', ConcatPaths([AppDataDir, 'storage']));
  LoadMediaFoldersFromDatabase;
  //FImagesFolder := FConfig.GetValue('/MEDIA/ImagesFolder', ConcatPaths([InstallDir, 'images']));
  //FAudiosFolder := FConfig.GetValue('/MEDIA/AudiosFolder', ConcatPaths([InstallDir, 'sounds']));
  //FVideosFolder := FConfig.GetValue('/MEDIA/VideosFolder', ConcatPaths([InstallDir, 'videos']));
  //FDocumentsFolder := FConfig.GetValue('/MEDIA/DocumentsFolder', ConcatPaths([InstallDir, 'documents']));
  FMoveOriginalFile := TMoveMediaType(FConfig.GetValue('/MEDIA/MoveOriginalFile', 1));
  FDeleteMediaFile := FConfig.GetValue('/MEDIA/DeleteMediaFile', False);
  FMediaMigrated := FConfig.GetValue('/MEDIA/MediaStorageMigrated', False);
  FOpenAfterExport := FConfig.GetValue('/MEDIA/OpenAfterExport', True);
  FLastCachePurge := FConfig.GetValue('/MEDIA/LastCachePurge', NullDateTime);
  { Security }
  FRememberUser := FConfig.GetValue('/SECURITY/RememberUser', False);
  FRememberConnection := FConfig.GetValue('/SECURITY/RememberConnection', True);
  FLastUser := FConfig.GetValue('/SECURITY/LastUser', EmptyStr);
  FLastConnection := FConfig.GetValue('/SECURITY/LastConnection', EmptyStr);
  { Privacy }
  FAllowWriteLogs := FConfig.GetValue('/PRIVACY/AllowWriteLogs', False);
  FWriteDetailedLogs := FConfig.GetValue('/PRIVACY/WriteDetailedLogs', False);
  FAllowUsageData := FConfig.GetValue('/PRIVACY/AllowUsageData', False);
  { Backup }
  FBackupFolder := FConfig.GetValue('/BACKUP/BackupFolder', ConcatPaths([InstallDir, 'backup']));
  FAutomaticBackup := FConfig.GetValue('/BACKUP/AutomaticBackup', 1);
  FBackupsToKeep := FConfig.GetValue('/BACKUP/BackupsToKeep', 10);
  { CSV options }
  FHaveHeader := FConfig.GetValue('/CSV/HaveHeader', True);
  FQuotedAsText := FConfig.GetValue('/CSV/QuotedAsText', True);
  FDelimiterIndex := FConfig.GetValue('/CSV/DelimiterIndex', 0);
  FDelimiter := FConfig.GetValue('/CSV/Delimiter', ';')[1];
  FDecimalSeparator := FConfig.GetValue('/CSV/DecimalSeparator', ',')[1];
  { Onboarding }
  FirstBetaVersion := FConfig.GetValue('/ONBOARDING/FirstBetaVersion', True);
  FirstAppExecution := FConfig.GetValue('/ONBOARDING/FirstAppExecution', True);
  FirstDeletedRecord := FConfig.GetValue('/ONBOARDING/FirstDeletedRecord', True);
  FirstMediaAdded := FConfig.GetValue('/ONBOARDING/FirstMediaAdded', True);
  FirstSummaryView := FConfig.GetValue('/ONBOARDING/FirstSummaryView', True);
  FirstColumnsView := FConfig.GetValue('/ONBOARDING/FirstColumnsView', True);
  FirstQuickExport := FConfig.GetValue('/ONBOARDING/FirstQuickExport', True);
  FirstMapView := FConfig.GetValue('/ONBOARDING/FirstMapView', True);
  FirstNewBatchBands := FConfig.GetValue('/ONBOARDING/FirstNewBatchBands', True);
  FirstTransferBands := FConfig.GetValue('/ONBOARDING/FirstTransferBands', True);
  FirstBandsOpen := FConfig.GetValue('/ONBOARDING/FirstBandsOpen', True);
  FirstFeathersOpen := FConfig.GetValue('/ONBOARDING/FirstFeathersOpen', True);
  FirstNewBatchNets := FConfig.GetValue('/ONBOARDING/FirstNewBatchNets', True);
  FirstProjectsOpen := FConfig.GetValue('/ONBOARDING/FirstProjectsOpen', True);
  FirstGazetteerOpen := FConfig.GetValue('/ONBOARDING/FirstGazetteerOpen', True);
  FirstBotanicalTaxaOpen := FConfig.GetValue('/ONBOARDING/FirstBotanicalTaxaOpen', True);
  FirstTaxaOpen := FConfig.GetValue('/ONBOARDING/FirstTaxaOpen', True);
  FirstCoordinateConverterOpen := FConfig.GetValue('/ONBOARDING/FirstCoordinateConverterOpen', True);
  FirstGeoAssistUse := FConfig.GetValue('/ONBOARDING/FirstGeoAssistUse', True);
  FirstQuickEntryUse := FConfig.GetValue('/ONBOARDING/FirstQuickEntryUse', True);
  FirstUsersOpen := FConfig.GetValue('/ONBOARDING/FirstUsersOpen', True);
  FirstImportWizardUse := FConfig.GetValue('/ONBOARDING/FirstImportWizardUse', True);
  FirstImportMobileUse := FConfig.GetValue('/ONBOARDING/FirstImportMobileUse', True);
  FirstImportEbirdUse := FConfig.GetValue('/ONBOARDING/FirstImportEbirdUse', True);
  FirstSettingsOpen := FConfig.GetValue('/ONBOARDING/FirstSettingsOpen', True);
  FirstCapturesOpen := FConfig.GetValue('/ONBOARDING/FirstCapturesOpen', True);
  FirstAutomaticBackup := FConfig.GetValue('/ONBOARDING/FirstAutomaticBackup', True);
  FirstDeletedRecordsCleaning := FConfig.GetValue('/ONBOARDING/FirstDeletedRecordsCleaning', True);
  FirstSearchUse := FConfig.GetValue('/ONBOARDING/FirstSearchUse', True);
  FirstFeedback := FConfig.GetValue('/ONBOARDING/FirstFeedback', True);
end;

procedure TXolmisSettings.LoadMediaFoldersFromDatabase;
begin
  if (not Assigned(DMM)) or (not DMM.sqlCon.Connected) then
    Exit;

  ImagesFolder := ReadMediaFolderValue(DBMETA_MEDIA_IMAGES_FOLDER, 'images');
  AudiosFolder := ReadMediaFolderValue(DBMETA_MEDIA_AUDIOS_FOLDER, 'sounds');
  VideosFolder := ReadMediaFolderValue(DBMETA_MEDIA_VIDEOS_FOLDER, 'videos');
  DocumentsFolder := ReadMediaFolderValue(DBMETA_MEDIA_DOCUMENTS_FOLDER, 'documents');
end;

procedure TXolmisSettings.SaveToFile;
begin
  if not Assigned(FConfig) then
    Exit;

  { General }
  FConfig.SetValue('/GENERAL/StartPage', FStartPage);
  FConfig.SetValue('/GENERAL/ConfirmCancel', FConfirmCancel);
  FConfig.SetValue('/GENERAL/EnterAsTab', FEnterAsTab);
  FConfig.SetValue('/GENERAL/TerminatedOk', FTerminatedOk);
  FConfig.SetValue('/GENERAL/ClearDeletedPeriod', FClearDeletedPeriod);
  FConfig.SetValue('/GENERAL/LastClearDeleted', FLastClearDeleted);
  FConfig.SetValue('/GENERAL/LastDatabaseOptimization', FLastDatabaseOptimization);
  FConfig.SetValue('/GENERAL/AutoUpdates', FAutoUpdates);
  FConfig.SetValue('/GENERAL/LastAutoUpdate', FLastAutoUpdate);
  { Appearance }
  FConfig.SetValue('/APPEARANCE/SelectedTheme', FSelectedTheme);
  FConfig.SetValue('/APPEARANCE/ShowGridLines', FShowGridLines);
  FConfig.SetValue('/APPEARANCE/AutoAdjustColumns', FAutoAdjustColumns);
  FConfig.SetValue('/APPEARANCE/UseConditionalFormatting', FUseConditionalFormatting);
  FConfig.SetValue('/APPEARANCE/ShowOutliersOnGrid', FShowOutliersOnGrid);
  FConfig.SetValue('/APPEARANCE/DefaultRowHeight', FDefaultRowHeight);
  FConfig.SetValue('/APPEARANCE/AlternateRowColor', ColorToString(FAlternateRowColor));
  { Collection }
  FConfig.SetValue('/COLLECTION/VernacularNamesLanguage', FVernacularNamesLanguage);
  //FConfig.SetValue('/COLLECTION/Taxonomy', FTaxonomy);
  FConfig.SetValue('/COLLECTION/ShowSynonyms', FShowSynonyms);
  FConfig.SetValue('/COLLECTION/RememberCollectionInfo', FRememberCollectionInfo);
  FConfig.SetValue('/COLLECTION/AutoFillCoordinates', FAutoFillCoordinates);
  FConfig.SetValue('/COLLECTION/LastLocalityId', FLastLocalityId);
  FConfig.SetValue('/COLLECTION/LastObserverId', FLastObserverId);
  FConfig.SetValue('/COLLECTION/LastMethodId', FLastMethodId);
  FConfig.SetValue('/COLLECTION/DefaultBandSupplier', FDefaultBandSupplier);
  { Media }
  FConfig.SetValue('/MEDIA/MediaStorageFolder', FMediaFolder);
  FConfig.SetValue('/MEDIA/ImagesFolder', FImagesFolder);
  FConfig.SetValue('/MEDIA/AudiosFolder', FAudiosFolder);
  FConfig.SetValue('/MEDIA/VideosFolder', FVideosFolder);
  FConfig.SetValue('/MEDIA/DocumentsFolder', FDocumentsFolder);
  FConfig.SetValue('/MEDIA/MoveOriginalFile', Ord(FMoveOriginalFile));
  FConfig.SetValue('/MEDIA/DeleteMediaFile', FDeleteMediaFile);
  FConfig.SetValue('/MEDIA/MediaStorageMigrated', FMediaMigrated);
  FConfig.SetValue('/MEDIA/OpenAfterExport', FOpenAfterExport);
  FConfig.SetValue('/MEDIA/LastCachePurge', FLastCachePurge);
  { Security }
  FConfig.SetValue('/SECURITY/RememberUser', FRememberUser);
  FConfig.SetValue('/SECURITY/RememberConnection', FRememberConnection);
  FConfig.SetValue('/SECURITY/LastUser', FLastUser);
  FConfig.SetValue('/SECURITY/LastConnection', FLastConnection);
  { Privacy }
  FConfig.SetValue('/PRIVACY/AllowWriteLogs', FAllowWriteLogs);
  FConfig.SetValue('/PRIVACY/WriteDetailedLogs', FWriteDetailedLogs);
  FConfig.SetValue('/PRIVACY/AllowUsageData', FAllowUsageData);
  { Backup }
  FConfig.SetValue('/BACKUP/BackupFolder', FBackupFolder);
  FConfig.SetValue('/BACKUP/AutomaticBackup', FAutomaticBackup);
  FConfig.SetValue('/BACKUP/BackupsToKeep', FBackupsToKeep);
  { CSV options }
  FConfig.SetValue('/CSV/HaveHeader', FHaveHeader);
  FConfig.SetValue('/CSV/QuotedAsText', FQuotedAsText);
  FConfig.SetValue('/CSV/DelimiterIndex', FDelimiterIndex);
  FConfig.SetValue('/CSV/Delimiter', FDelimiter);
  FConfig.SetValue('/CSV/DecimalSeparator', FDecimalSeparator);

  FConfig.Flush;

  LogDebug('Settings saved to file: ' + FConfig.Filename);
end;

procedure TXolmisSettings.Reset;
begin
  FConfig.Clear;
  FConfig.Flush;

  LogDebug('Reset settings');
  LoadFromFile;
end;

procedure TXolmisSettings.SaveOnboarding(aPath: String; aValue: Boolean);
begin
  FConfig.SetValue(aPath, aValue);

  FConfig.Flush;
end;

procedure TXolmisSettings.Delete(aSection, aKey: String);
begin
  FConfig.DeleteValue('/' + aSection + '/' + aKey);
end;

{ TNotification }

constructor TNotification.Create(const ATitle, AMessage: string; ACategory: TNotificationCategory;
    APriority: TNotificationPriority);
begin
  FTitle := ATitle;
  FMessage := AMessage;
  FCategory := ACategory;
  FPriority := APriority;
  FIsRead := False;
  FIsVisible := True;
end;

procedure TNotification.Dismiss;
begin
  FIsRead := True;
  FIsVisible := False;
end;

procedure TNotification.MarkAsRead;
begin
  FIsRead := True;
end;

initialization
  EventBus := TEventBus.Create;

finalization
  FreeAndNil(EventBus);

end.
