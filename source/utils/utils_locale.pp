{ Xolmis Localization (English US - en-US)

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

unit utils_locale;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

function LocalizePermissionGroup(const PermissionGroup: String): String;
function LocalizePermissionName(const PermissionName: String): String;
function LocalizePermissionDescription(const PermissionName: String; const FallbackDescription: String = ''): String;

function TranslateSightingJsonValue(const AValue: String): String;

  {
    Unicode diacritics (pt-BR):
    À = #192; Á = #193; Â = #194; Ã = #195
    à = #224; á = #225; â = #226; ã = #227
    É = #201; Ê = #202
    é = #233; ê = #234
    Í = #205; í = #237
    Ó = #211; Ô = #212; Õ = #213
    ó = #243; ô = #244; õ = #245
    Ú = #218; ú = #250
    Ç = #199; ç = #231
    ª = #170; º = #186; ° = #176
  }

  resourcestring
    { Titles }
    rsHome = 'Home';
    rsTitleCoordinateConverter = 'Coordinates converter';
    rsTitleUsers = 'Users';
    rsTitleHistory = 'History';
    rsTitleLanguages = 'Languages';
    rsTitleCountries = 'Countries';
    rsTitleTaxonRanks = 'Taxonomic ranks';
    rsTitleBotanicalTaxa = 'Botanical taxa';
    rsTitleZooTaxa = 'Taxa';
    rsTitleTaxonSynonyms = 'Taxon synonyms';
    rsTitleTaxonVernacularNames = 'Taxon vernacular names';
    rsTitleTaxonOccurrence = 'Taxon occurrence';
    rsTitleSightings = 'Sightings';
    rsTitleSightingObservers = 'Sighting observers';
    rsTitleCaptures = 'Captures';
    rsTitleBands = 'Bands';
    rsTitleIndividuals = 'Individuals';
    rsTitleFeathersAndMolt = 'Feathers and molt';
    rsTitleMolts = 'Molts';
    rsTitleNests = 'Nests';
    rsTitleNestOwners = 'Owners';
    rsTitleNestRevisions = 'Revisions';
    rsTitleEggs = 'Eggs';
    rsTitleInstitutions = 'Institutions';
    rsTitleResearchers = 'Researchers';
    rsTitleProjects = 'Projects';
    rsTitleProjectMembers = 'Project members';
    rsTitleProjectGoals = 'Project goals';
    rsTitleGoals = 'Goals';
    rsTitleProjectChronograms = 'Project chronograms';
    rsTitleChronogram = 'Chronogram';
    rsTitleProjectBudgets = 'Project budgets';
    rsTitleBudget = 'Budget';
    rsTitleProjectExpenses = 'Project expenses';
    rsTitleExpenses = 'Expenses';
    rsTitleTeam = 'Team';
    rsTitlePermits = 'Permits';
    rsTitleGazetteer = 'Gazetteer';
    rsTitleSamplingPlots = 'Sampling plots';
    rsTitlePermanentNets = 'Permanent nets';
    rsTitleMethods = 'Methods';
    rsTitleSurveys = 'Surveys';
    rsTitleSurveyTeam = 'Survey team';
    rsTitleNetsEffort = 'Nets';
    rsTitleSpecimens = 'Specimens';
    rsTitleCollectors = 'Collectors';
    rsTitleSamplePreps = 'Preparations';
    rsTitleWeather = 'Weather';
    rsTitleVegetation = 'Vegetation sample';
    rsTitleDBMetadata = 'Database metadata';
    rsTitleVerifications = 'Verifications';
    rsTitleBandHistory = 'Band history';
    rsTitleSpecimenCollectors = 'Collectors';
    rsTitlePoiLibrary = 'Points of interest';
    rsTitleOccurrencePoints = 'Occurrence points';
    rsTitleImages = 'Images';
    rsTitleDocuments = 'Documents and links';
    rsTitleAudioLibrary = 'Audio recordings';
    rsTitleVideos = 'Videos';
    rsTitleNextBirthdays = 'Next birthdays';
    rsTitleLastSurveys = 'Last surveys';
    rsTitleLastLifers = 'Last lifers';
    rsTitleExpiredPermits = 'Expired permits';
    rsTitleBandsBalance = 'Bands balance';
    rsTitleBandsRunningOut = 'Bands running out';
    rsTitleAvgExpeditionDuration = 'Average expedition duration';
    rsTitleEndingProjects = 'Ending projects';
    rsTitleExpiringActivities = 'Ending activities';
    rsTitleUpcomingFieldwork = 'Upcoming fieldwork';
    rsTitleImportCoordinates = 'Import coordinates';
    rsTitleNew = 'New %s';
    rsTitleEditing = 'Editing %s';
    rsTitleError = 'Error';
    rsTitleConfirmation = 'Confirmation';
    rsTitleInformation = 'Information';
    rsTitleCaution = 'Caution!';
    rsTitleInputText = 'Input required';
    rsTitleImportFile = 'Import file';
    rsTitleCreateDatabase = 'Create database';
    rsTitleSelectDatabaseFile = 'Select database';
    rsTitleAdminPassword = 'Admin password';
    rsTitleBackup = 'Backup';
    rsTitleRestore = 'Restore backup';
    rsTitleNewBandsBatch = 'New batch of bands';
    rsTitleTransferBands = 'Transfer bands';
    rsTitleAutoUpdate = 'Automatic updates';
    rsTitleUpgradeDatabase = 'Upgrade database';
    rsTitleTaxonHierarchy = 'Taxa hierarchy';
    rsTitleRecreateThumbnails = 'Recreate thumbnails';
    rsTitlePrintPreview = 'Print preview';
    rsTitleConnectionTest = 'Test connection';
    rsTitleLogin = 'Login';
    rsTitleNoConnectionsFound = 'No connections found';
    rsTitleProfilePicture = 'Profile picture';
    rsTitleValidateSchema = 'Validate schema';
    rsTitleImportProfiles = 'Import profiles';
    rsTitleFileNotFound = 'File not found';
    rsClosing = 'Closing...';

    { Input messages }
    rsCoordinatesNameInput = 'Give a name to the coordinates set:';
    rsCreateDatabasePrompt = 'Database file not found. Do you want to create it?';
    rsDropFilesHere = 'Drop files here';
    rsSelectAnOptionToProceed = 'Select an option to proceed:';
    rsNewDatabase = 'New database';
    rsOpenDatabase = 'Open database';
    rsOpenImportProfile = 'Open import profile';
    rsSaveImportProfile = 'Save import profile';
    rsInformTemporaryTaxonName = 'Inform a temporary taxon name:';
    rsReplaceTaxonWithCustomTaxonPrompt = 'The sighting already have a valid taxon name. Do you want to replace it with a temporary taxon name?';

    { Error messages }
    rsErrorFound = '<p><b>%d error</b> found! Please fix it before proceeding.</p>';
    rsErrorsFound = '<p><b>%d errors</b> found! Please fix it before proceeding.</p>';
    rsErrorConnectionNotFound = 'Connection "%s" not found.';
    rsErrorCreatingSystemDatabase = 'Unable to create the system database.';
    rsErrorTableNotFound = 'Table "%s" not found.';
    rsErrorDatabaseSweep = 'Error running database Sweep and Analyze';
    rsErrorDeletingFile = 'Error deleting file %s.';
    rsErrorCreateFolder = 'Not able to create folder:';
    rsErrorTitleHelpNotFound = 'Help files not found!';
    rsErrorHelpNotFound = 'Check if the help files are in the folder: %s';
    rsErrorInvalidDate = 'Invalid date. Check if it was typed correctly.';
    rsErrorConnectingDatabase = 'Unable to connect to database. Check if the connection settings and the database path are correct.';
    rsErrorGeneratingMap = 'Error generating map.';
    rsErrorGeneratingFiles = 'Error generating files: %s';
    rsErrorFolderNotFound = 'Directory %s not found.';
    rsErrorFileNotFound = 'File %s not found.';
    rsErrorInserting = 'An error occurred while inserting row %d: %s';
    rsErrorImporting = 'An error occurred while importing: %s';
    rsErrorImportFinished = 'An error occurred while importing.';
    rsErrorImportProfileNotFound = 'Saved import profile "%s" was not found.';
    rsErrorImportProfileEmpty = 'Saved import profile "%s" has empty settings.';
    rsErrorImportProfileFileEmpty = 'Import profile file is empty.';
    rsErrorImportProfileInvalidObject = 'Invalid import profile file: root node must be an object.';
    rsErrorImportProfileInvalidSource = 'Invalid import profile file: unsupported source.';
    rsErrorImportProfileInvalidSchema = 'Invalid import profile file: unsupported schema.';
    rsErrorImportProfileInvalidName = 'Invalid import profile file: missing profile_name.';
    rsErrorImportProfileInvalidSettings = 'Invalid import profile file: missing settings object.';
    rsErrorImportProfileMissingFieldInProfile = 'Saved profile "%s" does not match file fields. Missing in profile: %s';
    rsErrorImportProfileMissingFieldInFile = 'Saved profile "%s" does not match file fields. Missing in file: %s';
    rsErrorImportProfileSelectBeforeSaving = 'Select an import profile before saving.';
    rsErrorImportProfileNameCannotBeEmpty = 'Profile name cannot be empty.';
    rsErrorExporting = 'An error occurred exporting: %s';
    rsErrorDatabaseNotFound = 'Database file not found: %s';
    rsErrorDatabaseCorrupted = 'The database file is corrupted. Restoring a database backup is recommended.';
    rsErrorCreatingDatabaseSchema = 'Error while creating the database schema: %s';
    rsErrorUpgradingDatabaseSchema = 'Error while upgrading the database schema: %s';
    rsErrorPopulatingTables = 'Error while populating the tables: %s';
    rsErrorBackupFailed = 'Backup file creation failed.';
    rsErrorBackupNotFound = 'Backup file not found: %s';
    rsErrorRestoreFailed = 'Backup restore failed.';
    rsErrorMontaData = 'Invalid year digits (%d). Please report this issue to support.';
    rsErrorRewritingHierarchy = 'Error rewriting the hierarchy. All rewriting changes were discarded.';
    rsErrorEmptyFieldName = 'Error loading field info: the field name is blank.';
    rsErrorCSVIndexNotFound = 'CSV field index does not exist!';
    rsErrorReadingJSONFile = 'Error reading the JSON file: %s';
    rsErrorDatabaseCreation = 'The database file was not created.';
    rsErrorUpdatingAdminPassword = 'An error occurred while updating the Admin password.';
    rsErrorCheckingUpdates = 'An error occurred while checking for updates.';
    rsErrorNoInternetConnection = 'No internet connection available. Check your network settings and try again.';
    rsTitleNoInternetConnection = 'No internet connection';
    rsErrorReportNotFound = 'Report template not found: %s';
    rsErrorOptimizingDatabase = 'An error occurred while optimizing the database: %s';
    rsErrorVacuumingDatabase = 'An error occurred while vacuuming the database: %s';
    rsErrorCheckingIntegrityDatabase = 'An error occurred while checking integrity of the database: %s';
    rsErrorCreatingUser = 'An error occurred while creating the user: %s';
    rsErrorWritingAdminPassword = 'An error occurred while writing the Admin user password: %s';
    rsErrorEmptyId = 'ID is empty';
    rsErrorImageNotSupported = 'Image format not supported! Supported formats: JPEG and Bitmap.';
    rsErrorValidatingUser = 'Error validating user: %s';
    rsErrorValidatingPassword = 'Error validating password: %s';
    rsErrorFieldsAndValuesDiffer = 'The length of field and value lists do not match.';
    rsErrorModuleNotSupported = 'The module is not supported.';
    rsErrorModuleIsDifferent = 'The file module is different from the Quick Entry module.';
    rsErrorNoImporterRegisteredForExtension = 'No importer registered for %s';
    rsErrorTableNotSupportedInDocuments = 'Table not supported in documents and links.';
    rsErrorFileFormatNotSupported = 'File format not supported: %s';
    rsErrorInvalidIntegerForField = 'Value "%s" is not a valid integer for the field %s.';
    rsErrorInvalidNumberForField = 'Value "%s" is not a valid number for the field %s.';
    rsErrorInvalidBooleanForField = 'Value "%s" is not a valid boolean for the field %s.';
    rsErrorInvalidDateForField = 'Value "%s" is not a valid date for the field %s.';
    rsErrorInvalidTimeForField = 'Value "%s" is not a valid time for the field %s.';
    rsErrorInvalidDateTimeForField = 'Value "%s" is not a valid date and time for the field %s.';
    rsErrorInvalidURL = 'Invalid URL: %s';
    rsErrorUnsupportedDataTypeForField = 'Unsupported data type for the field %s.';
    rsErrorNotFoundLookupValue = 'Value "%s" was not found in the lookup table "%s".';
    rsErrorRequiredField = 'The field "%s" is required and must not be empty.';
    rsErrorValueExceededMaxLength = 'The value "%s" exceeds the allowed maximum length (%d) for the field "%s".';
    rsErrorValueNotAllowedForField = 'The value "%s" is not allowed for the field "%s". Valid values: %s';
    rsErrorLookupValueNotFoundForField = 'The value "%s" does not match any valid record in the lookup table "%s".';
    rsErrorDuplicateValueForField = 'The value "%s" is already in use for the field "%s" and must be unique.';
    rsErrorLoadingDatabaseSchema = 'The database schema was not loaded.';
    rsErrorLoadingTableSchema = 'The table schema was not loaded.';
    rsErrorLoadingFieldSchema = 'The field schema was not loaded.';
    rsErrorLoadingDataFromJSONFile = 'Error loading data from the JSON file: %s';
    rsErrorLoadingReport = 'Error loading report.';
    rsErrorLoadingImageThumbnail = 'Error loading image thumbnail.';
    rsErrorExportingEbird = 'Error exporting eBird data: %s';
    rsErrorValidationFailed = 'Data validation found issues.';
    rsErrorSavingPDF = 'Error saving PDF.';
    rsErrorSavingMediaPaths = 'Error saving the media paths: %s';
    rsErrorTaxonNotFound = 'Taxon "%s" not found.';
    rsErrorTaxonMustBeSelected = 'A valid taxon must be selected.';
    rsErrorFieldNotFoundInSchema = 'Field "%s" not found in table "%s" schema.';
    rsErrorObserverNotFound = 'Observer "%s" not found.';
    rsErrorToponymNotFound = 'Toponym "%s" not found.';
    rsErrorNestNotFound = 'Nest "%s" not found.';
    rsErrorSamplingPlotNotFound = 'Sampling plot "%s" not found.';
    rsErrorSurveyNotFound = 'Survey "%s" not found.';
    rsErrorCopyingFile = 'Error copying file "%s" to "%s".';
    rsErrorAbsolutePathNotAllowed = 'Absolute path not allowed in GetFullPath: %s';
    rsErrorDatabaseFileAlreadyExists = 'The database file %s already exists. You must create a database using a new file name.';
    rsErrorStartingChromium = 'Error starting Chromium.';
    rsErrorGeneratingReport = 'Error generating report "%s".';

    { Warning messages }
    rsWarningSchemaVersionMismatch = 'Schema version mismatch: file has v%d, expected v%d.';

    { Progress messages }
    rsProgressPreparing = 'Preparing...';
    rsProgressImportFiles = 'Processing %d of %d files...';
    rsProgressImportImages = 'Processing %d of %d images...';
    rsProgressImportAudios = 'Processing %d of %d audio files...';
    rsProgressImportVideos = 'Processing %d of %d videos...';
    rsProgressImportDocs = 'Processing %d of %d documents...';
    rsProgressExporting = 'Exporting data: %d%%';
    rsProgressUnpreparing = 'Unpreparing...';
    rsProgressStarting = 'Starting...';
    rsProgressFinishing = 'Finishing...';
    rsProgressNewBandsBatch = 'Inserting new bands...';
    rsProgressTransferingBands = 'Transfering bands...';
    rsProgressReceivingBands = 'Receiving bands...';
    rsProgressNewFeathersBatch = 'Inserting new feathers...';
    rsProgressRewritingHierarchy = 'Rewriting %s...';
    rsProgressLoadingCSVFile = 'Loading CSV file... %d%%';
    rsProgressImportingCSVFile = 'Importing CSV file...';
    rsProgressImportBandingJournal = 'Importing banding journals...';
    rsProgressImportBandingWeatherLog = 'Importing banding weather log...';
    rsProgressImportBandingEffort = 'Importing banding effort...';
    rsProgressImportCaptures = 'Importing captures...';
    rsProgressImportingFile = 'Importing file "%s"';
    rsFinishedImporting = 'Finished importing!';
    rsProgressRecords = 'Processing %d of %d records...';
    rsFinishedInsertingUpdating = 'Finished inserting or updating records!';
    rsProgressGeneratingReport = 'Generating report...';
    rsProgressCreatingTable = 'Creating table: %s (%d/%d)';
    rsProgressCreatingView = 'Creating view: %s (%d/%d)';
    rsProgressPopulatingTables = 'Populating tables (%s)... This may take a few minutes.';
    rsProgressOptimizingDatabase = 'Optimizing database...';
    rsUpgradingDatabaseSchema = 'Upgrading database schema...';
    rsInsertingRecords = 'Inserting records in database...';
    rsOptimizingDatabase = 'Optimizing database...';
    rsProgressMigrating = 'Migrating %s... This may take a few minutes.';

    { Splash screen messages }
    rsStartingXolmis = 'Starting Xolmis...';
    rsLoadingConnectionDataModule = 'Loading connection data module...';
    rsLoadingDatasetsDataModule = 'Loading datasets data module...';
    rsLoadingMainWindow = 'Loading main window...';
    rsMainWindowLoaded = 'Main window loaded!';

    { Success messages }
    rsSuccessfulUpdate = '%s was updated successfully!';
    rsSuccessfulImport = 'The selected file(s) were successfully imported.';
    rsSuccessfulImportEbird = 'eBird file imported successfully!';
    rsSuccessfulImportBandingJournal = 'Banding journals imported successfully!';
    rsSuccessfulImportBandingEffort = 'Banding effort imported successfully!';
    rsSuccessfulImportBandingWeatherLog = 'Banding weather log imported successfully!';
    rsSuccessfulImportCaptures = 'Captures file imported successfully!';
    rsSuccessfulImportNests = 'Nests imported successfully!';
    rsSuccessfulImportNestRevisions = 'Nest revisions imported successfully!';
    rsSuccessfulImportEggs = 'Eggs imported successfully!';
    rsSuccessfulImportRecords = '%d record(s) successfully imported!';
    rsSuccessfulInsertRecords = '%d record(s) successfully inserted!';
    rsSuccessfulBackup = 'Backup file created successfully: %s';
    rsSuccessfulRestore = 'Backup restored successfully: %s';
    rsSuccessfulImportCoordinates = 'Coordinates imported successfully!';
    rsSuccessfulNewBatch = 'New batch inserted successfully!';
    rsSuccessfulTransferBands = 'Bands transferred successfully!';
    rsSuccessfulReceiveBands = 'Bands received successfully!';
    rsSuccessfulRecreateThumbnails = 'Image thumbnails recreated successfully!';
    rsSuccessfulConnectionTest = 'Connection to database was successful!';
    rsSuccessfulDatabaseCreation = 'The database file was created successfully!';
    rsSuccessfulDatabaseUpgrade = 'The database schema was upgraded successfully!';
    rsSuccessfulUpdateAdminPassword = 'The Admin password was updated successfully!';
    rsSuccessfulDatabaseOptimization = 'The selected database was optimized!';
    rsSuccessfulDatabaseVacuum = 'The selected database was vacuumed!';
    rsSuccessfulDatabaseIntegrityCheck = 'The selected database integrity is OK!';
    rsSuccessfulExportEbird = 'Data exported successfully to: %s';
    rsSuccessfulLoadImportProfile = 'Import profile loaded successfully.';
    rsSuccessfulSaveImportProfile = 'Import profile saved to database successfully.';
    rsSuccessfulExportImportProfile = 'Import profile exported successfully.';
    rsSuccessfulThumbnailCacheCleared = 'Image thumbnail cache cleared successfully.';

    { Deletion messages }
    rsDeleteConnectionTitle = 'Delete connection';
    rsDeleteConnectionPrompt = 'Do you really want to delete this connection?';
    rsDeleteRowTitle = 'Delete row';
    rsDeleteRowPrompt = 'Do you really want to delete the selected row?';
    rsDeleteRecordTitle = 'Delete record';
    rsDeleteRecordPrompt = 'Do you really want to delete this record?';
    rsDeleteRecordFooter = 'Deleted records remain in the recycle bin for a duration specified in the ' +
      'Settings before they are permanently deleted.';
    rsDeleteSubmoduleRecordsPrompt = 'Do you want to also delete related records in the %s submodule?';
    rsDeleteImagePrompt = 'Do you really want to delete this record?' + LineEnding +
      'This action cannot be undone.';
    rsDeleteProfilePicture = 'Do you really want to remove the profile picture?';
    rsClearAllTitle = 'Clear all';
    rsClearAllPrompt = 'Do you really want to clear all rows from Quick Entry?';
    rsReplaceDataTitle = 'Replace data';
    rsReplaceDataPrompt = 'The Quick Entry already has data. Do you want to replace it?';

    rsCantDeleteRecord = 'This record cannot be deleted as it is associated with other records.';
    rsCantDeleteUser = 'User %s should not be deleted as it might affect the proper functioning of Xolmis.';
    rsCannotDelete = 'Cannot delete record';
    rsCannotDeleteMethod = 'The selected method cannot be deleted because some Xolmis'' features depend on it.';

    rsRecycleAutoDeleteInfo = 'Records that remain in the recycle bin for more than %d days will be automatically deleted.';
    rsRecycleDeleteTitle = 'Delete permanently';
    rsRecycleDeletePermanentlyPrompt = 'Are you sure you want to permanently delete ALL records in this recycle bin list?';

    { Restoration messages }
    rsRestoreRecordTitle = 'Restore record';
    rsRestoreRecordPrompt = 'Do you really want to restore this record?';
    rsRestoreBackupPrompt = 'Do you really want to restore this backup?' + LineEnding +
      'This operation will overwrite the database and records may be lost.';

    { Exportation messages }
    rsExportDataTitle = 'Export data';
    rsExportCanceled = 'Export canceled!';
    rsExportCanceledByUser = 'Export canceled by the user.';
    rsExportFieldsNotFound = 'No fields selected to export!';
    rsExportEmpty = 'No records found! Export canceled.';
    rsExportFinished = 'Export to %s: Finished!';
    rsExportEbird = 'Export to eBird';
    rsExportingCSV = 'Exporting CSV';
    rsExportingJSON = 'Exporting JSON';
    rsExportingNDJSON = 'Exporting NDJSON';
    rsExportingODS = 'Exporting ODS';
    rsExportingTSV = 'Exporting TSV';
    rsExportingXLSX = 'Exporting XLSX';
    rsExportingXML = 'Exporting XML';

    { Media messages }
    rsImageNotSupported = 'Image type not supported: %s';
    rsImageNotFound = 'Image file not found: %s';
    rsImagePathIsEmpty = 'No image file path';
    rsPromptMediaFileNotFound = 'The media file "%s" was not found. How do you want to proceed?';
    rsMissingMediaFile = 'Missing media file';
    rsAddLink = 'Add link';
    rsPromptAddLink = 'Type or paste an URL:';

    { Preparation messages }
    rsPreparingBackup = 'Preparing backup...';
    rsPreparingRestore = 'Preparing backup restore...';

    { Importation messages }
    rsImportFilesTitle = 'Import files';
    rsImportImagesTitle = 'Import images';
    rsImportAudiosTitle = 'Import audio files';
    rsImportVideosTitle = 'Import videos';
    rsImportDocsTitle = 'Import documents';
    rsImportCanceled = 'Import canceled!';
    rsImportCanceledByUser = 'Import canceled by the user.';
    rsImportCanceledByError = 'An error occurred and the import was canceled.';
    rsBatchCanceledByUser = 'Operation was canceled by user.';
    rsImporting = 'Importing';
    rsImportingFile = 'Importing file %s';
    rsImportingFiles = 'Importing files...';
    rsImportingCSV = 'Importing CSV';
    rsImportingJSON = 'Importing JSON';
    rsImportingNDJSON = 'Importing NDJSON';
    rsImportingODS = 'Importing ODS';
    rsImportingXLSX = 'Importing XLSX';
    rsImportingXML = 'Importing XML';
    rsImportingDBF = 'Importing DBF';
    rsImportingToTable = 'Importing to %s';
    rsPleaseWaitWhileImporting = 'Please wait while importing the selected files.';
    rsRecordUpdated = 'Updated existing record: %d';
    rsNewRecordOmitted = 'New record omitted: %s';
    rsExistingRecordOmitted = 'Existing record omitted: %s';
    rsModuleDoesNotSupportAttachments = 'This module does not support file attachments.';
    rsModuleDoesNotSupportSomeFilesBeingAttached = 'This module does not support some files being attached.';
    rsImportAbortedByUser = 'Import aborted by the user.';

    { Loading messages }
    rsLoadingForm = 'Loading %s...';
    rsLoadingCSVFile = 'Loading CSV file...';
    rsLoadingJSONFile = 'Loading JSON file...';
    rsLoadingImportSettings = 'Loading import settings...';
    rsLoadingImportPreview = 'Loading import preview...';
    rsLoadingRecordsToImport = 'Loading records to import...';
    rsLoadingListOfCountries = 'Loading list of countries...';
    rsLoadingListOfCities = 'Loading list of cities...';
    rsCalculatingBandBalance = 'Calculating band balance...';
    rsCheckingDatabaseIntegrity = 'Checking database integrity...';
    rsLoadingListOfSheets = 'Loading list of sheets...';
    rsLoadingListOfFields = 'Loading list of fields...';
    rsLoadingMap = 'Loading map tiles...';
    rsMapLoaded = 'Map loaded';

    { Backup messages }
    rsPromptBackupNow = 'The automatic backup will start now and may take several minutes. ' +
      'Do you want to proceed with the backup?';
    rsCreatingBackup = 'Creating backup...';
    rsCompressingBackup = 'Compressing backup...';
    rsDecompressingBackup = 'Decompressing backup...';
    rsRestoringBackup = 'Restoring backup...';
    rsRunningStartupBackup = 'Creating startup backup...';

    { Update messages }
    rsCheckUpdates = 'Check updates';
    rsUpdatedNewVersion = 'New version: %s';
    rsNewUpdateAvailable = 'A new version of %s is available!' + LineEnding +
      'Do you want to download it now?';
    rsIsUpToDate = 'You are running the most recent version!';

    { Notification messages }
    rsSoftwareUpdateNotification = 'Software update';
    rsNestsToCheckNotification = 'Nests to check';
    rsNestsToCheckMessage = 'Some nests were not checked recently.';
    rsBirthdayNotification = 'Birthday';
    rsActivityDueDateNotification = 'Activity due date';
    rsPeriodicReportNotification = 'Periodic report';
    rsSevereWeatherAlert = 'Severe weather alert';
    rsRemindLaterAction = 'Remind later';
    rsUpdateNowAction = 'Update now';
    rsViewRecordsAction = 'View records';
    rsViewAlertAction = 'View alert';
    rsViewReportAction = 'View report';
    rsIgnoreAction = 'Ignore';
    rsCancelAction = 'Cancel';
    rsBandExhaustedNotification = 'Band stock exhausted';
    rsBandExhaustedMessage = 'Band stock is exhausted for %d size(s).' + LineEnding + 'Affected sizes: %s.';
    rsBandRunningLowNotification = 'Band stock running low';
    rsBandRunningLowMessage = 'Band stock is running low for %d size(s). Recommended to request more bands.' + LineEnding +
      'Affected sizes: %s.';
    rsPermitsExpiredNotification = 'Expired permits';
    rsPermitsExpiredMessage = 'There are %d expired permit(s).' + LineEnding + 'Affected permits: %s.';
    rsPermitsExpiringSoonNotification = 'Permits expiring soon';
    rsPermitsExpiringSoonMessage = 'There are %d permit(s) expiring soon.' + LineEnding + 'Affected permits: %s.';
    rsProjectsFinishedNotification = 'Finished projects';
    rsProjectsFinishedMessage = 'There are %d finished projects.' + LineEnding + 'Affected projects: %s.';
    rsProjectsFinishingSoonNotification = 'Projects finishing soon';
    rsProjectsFinishingSoonMessage = 'There are %d projects finishing soon.' + LineEnding + 'Affected projects: %s.';
    rsActivitiesFinishedNotification = 'Finished project activities';
    rsActivitiesFinishedMessage = 'There are %d finished project activities.' + LineEnding + 'Affected activities: %s.';
    rsActivitiesFinishingSoonNotification = 'Project activities finishing soon';
    rsActivitiesFinishingSoonMessage = 'There are %d project activities finishing soon.' + LineEnding + 'Affected activities: %s.';
    rsUpcomingFieldworkNotification = 'Upcoming fieldwork';
    rsUpcomingExpeditionsMessage = 'There are %d upcoming expeditions.';
    rsUpcomingSurveysMessage = 'There are %d upcoming surveys.';
    rsNestsNeedingRevisionNotification = 'Nests needing revision';
    rsNestsNeedingRevisionMessage = 'There are %d nests that need to be checked.';

    { Cancel messages }
    rsPostBeforeClosePrompt = 'There are unsaved changes. Do you want to save it?';
    rsDiscardChangesTitle = 'Discard changes';
    rsCancelEditingPrompt = 'There are unsaved changes.' + LineEnding +
      'Do you really want to discard it?';
    rsModificationsNotSaved = 'Changes not saved';
    rsUseNewDatabaseOption = 'The database file was not found. Use the New database option.';

    { Print messages }
    rsPrintRecordsTitle = 'Print records';
    rsNothingToPrint = 'There are no records to print!';
    rsPromptSelectSurvey = 'Select the survey to generate the report:';

    { Coordinates messages }
    rsCoordinatesAvailableToUse = 'Coordinates are available at the GeoAssist.';
    rsSelectCoordinatesTypes = 'Select the origin and destination coordinate types.';
    rsInformUTMZone = 'Inform the origin UTM Zone and the Hemisphere.';
    rsSameCoordinateFormat = 'Please select a destination coordinate type that differs from the origin type.';

    { Maintenance messages }
    rsNoThumbnails = 'There are no images to recreate the thumbnails!';
    rsRecreateThumbnailsPrompt = 'Do you really want to recreate all image thumbnails?' + LineEnding +
      'Once completed, this operation cannot be undone.';
    rsTitleRewriteFullnames = 'Rewrite full names';
    rsRewriteFullnamesPrompt = 'Do you really want to rewrite all individuals'' full names?' + LineEnding +
      'Once completed, this operation cannot be undone.';
    rsActionCannotBeUndone = 'This action cannot be undone.';
    rsFactoryResetPrompt = 'Do you really want to reset settings to factory defaults?';
    rsClearLogsPrompt = 'Do you really want to delete all log files?';
    rsSuccessfulClearTemporaryFiles = 'The temporary files were deleted!';
    rsIntegrityCheckReturnedErrors = 'The database integrity check returned some errors.';

    { Authentication messages }
    rsAuthentication = 'Authentication';
    rsInvalidLogin = 'User not found.';
    rsIncorrectPassword = 'Incorrect password.';
    rsUserIsNotAdmin = 'The user do not have administrator permissions.';

    { Gazetteer Autofill }
    rsAutofillCountries = 'Select the countries that you want to add to your Gazetteer, with their states/provinces:';
    rsAutofillCities = 'Select the cities/municipalities that you want to add to your Gazetteer, from the state/province below:';
    rsInsertingToponyms = 'Inserting toponyms in Gazetteer...';
    rsToponymMustBeState = 'The selected toponym must be a state or province.';
    rsAtLeastOneItemMustBeChecked = 'At least one item must be selected to proceed.';
    rsUpdateFullName = 'Update full name';
    rsUpdateFullNamePrompt = 'The site definitions changed. Do you want to update and replace the full name?' + LineEnding + LineEnding +
      'Current: %s' + LineEnding +
      'New: %s';

    { Validation messages }
    rsCPFTooShort = 'CPF number must have 11 digits.';
    rsCNPJTooShort = 'CNPJ number must have 14 digits.';
    rsCNPJInCPF = 'A CNPJ number was entered in the CPF field.';
    rsCPFInCNPJ = 'A CPF number was entered in the CNPJ field.';
    rsRequiredField = 'Field %s must be filled.';
    rsRequiredBandSize = 'A band size must be selected.';
    rsRequiredBandType = 'A band type must be selected.';
    rsRequiredToNumber = 'The Final number must be entered.';
    rsRequiredFromNetNumber = 'The Start number must be entered.';
    rsRequiredToNetNumber = 'The Final number must be entered.';
    rsRequiredOpenTime1 = 'The Open time 1 must be entered.';
    rsRequiredCloseTime1 = 'The Close time 1 must be entered.';
    rsRequiredVerificationStatus = 'A verification status must be selected.';
    rsMinPasswordLength = 'The password must have 8 characters or more.';
    rsConfirmPasswordError = 'Incorrect password confirmation. Try to retype it.';
    rsForeignNotExist = 'Selected %s does not exist. Select a valid record.';
    rsRecordDuplicated = 'A record with the same values already exists.';
    rsActiveRecordDuplicated = 'A record with the same %s value already exists (%s).';
    rsInactiveRecordDuplicated = 'An inactive record with the same %s value already exists (%s).';
    rsQualifierOnlyInGenus = 'The sp. qualifier can only be used with genera rank.';
    rsEpithetOnlyInInfrasp = 'The Infraspecific epithet must be filled when an Infraspecific category was selected.';
    rsInvalidLongitude = 'The Longitude entered is not a valid decimal number.';
    rsInvalidLatitude = 'The Latitude entered is not a valid decimal number.';
    rsInvalidEmail = 'The address %s is not a valid e-mail.';
    rsInvalidCPF = 'The CPF number entered is invalid.';
    rsInvalidDate = 'The %s is not a valid date.';
    rsInvalidPartialDate = 'The %s is not a valid date.';
    rsInvalidTime = 'The %s is not a valid time.';
    rsInvalidTimeRange = 'The end time must be later than the start time.';
    rsInvalidDateRange = 'The %s must be later than the %s.';
    rsInvalidIntegerForField = 'Invalid integer value "%s" for field %s';
    rsInvalidFloatForField = 'Invalid float value "%s" for field %s';
    rsInvalidBooleanForField = 'Invalid boolean value "%s" for field %s';
    rsInvalidDateTimeForField = 'Invalid date/time "%s" for field %s';
    rsInvalidBandStatusTransition = 'Invalid band status transition: %s -> %s';
    rsMustBeAValidInteger = '%s must be a valid integer.';
    rsMustBeAValidNumber = '%s must be a valid number.';
    rsMustBeAValidDate = '%s must have a valid date.';
    rsMustBeAValidTime = '%s must have a valid time.';
    rsMustBeAValidDateTime = '%s must have a valid date and time.';
    rsMustBeAValidBoolean = '%s must have a valid boolean.';
    rsValueNotInRange = 'The value of %s must be between %f and %f.';
    rsDateTimeNotInRange = 'The value of %s must be between %s and %s.';
    rsValueNotInSet = 'The value of %s must be one of the following: %s.';
    rsPartialDateEmpty = 'At least the year of %s must be entered.';
    rsFutureDate = '%s must be after %s (%s).';
    rsFutureDateFromToday = 'The date must be today or earlier.';
    rsFuturePartialDate = '%s must be before or equal to %s (%s).';
    rsFromNumberLessThanZero = 'The start number must be greater than zero.';
    rsToNumberLessThanZero = 'The final number must be greater than zero.';
    rsToNumberLessThanFromNumber = 'The final number must be greater than the start number.';
    rsPlantminerGenusSpeciesOnly = 'Plantminer query works only for Genera and Species.';
    rsMaxCollectorsReached = 'The maximum number of authors (%d) was reached!';
    rsListCheckedNone = 'No list items were checked!';
    rsCycleNotSelected = 'No item were selected in one or more columns.';
    rsUpdateSumCaptures = 'The sum of new captures, recaptures, and unmarked individuals does not match the total count. Update it?';
    rsRequesterAndSenderMustBeDifferent = 'The requester and the sender of the band %s must be different.';
    rsBandNotAvailable = 'The band %s is not available.';
    rsBandNotFound = 'The band %s was not found.';
    rsBandNotOrdered = 'The band %s was not ordered.';
    rsBandAlreadyExists = 'The band %s already exists.';
    rsBandsTransferedWithErrors = 'The transfer of bands was finished, but some bands have problems and were not transfered.';
    rsBandsReceivedWithErrors = 'The receiving of bands was finished, but some bands have problems and were not received.';
    rsRepositoryConnectionCannotBeNil = 'Repository Connection cannot be nil.';
    rsFieldNotAllowedInFindBy = 'Field "%s" not allowed in FindBy.';
    rsExceededMaxLength = '%s exceeded the maximum length (%d of %d).';
    rsColumnCountMismatch = 'Column count mismatch.';
    rsColumnMismatch = 'Column %d mismatch. Expected "%s", got "%s".';
    rsRequiredColumnNotFound = 'Required column "%s" not found.';
    rsUnexpectedColumnFound = 'Unexpected column "%s" found in CSV header.';
    rsFillOneMeasurement = 'Fill at least one measurement.';

    { HTML validation messages }
    //rsForeignNotExist = 'Selected <b>%s</b> does not exist. Select a valid record.';
    //rsActiveRecordDuplicated = 'A record with the same <b>%s</b> value already exists (<font color="blue">%s</font>).';
    //rsInactiveRecordDuplicated = 'An <b>inactive</b> record with the same <b>%s</b> value already exists (<font color="blue">%s</font>).';
    //rsQualifierOnlyInGenus = 'The <font color="green">sp.</font> <b>qualifier</b> can only be used with genera rank.';
    //rsEpithetOnlyInInfrasp = 'The <b>Infraspecific epithet</b> must be filled when an <b>Infraspecific category</b> was selected.';
    //rsInvalidLongitude = 'The <b>Longitude</b> entered is not a valid decimal number.';
    //rsInvalidLatitude = 'The <b>Latitude</b> entered is not a valid decimal number.';
    //rsInvalidEmail = 'The address <font color="blue">%s</font> is not a valid <b>e-mail</b>.';
    //rsValueNotInRange = 'The value of <b>%s</b> must be between <font color="green">%d</font> and <font color="green">%d</font>.';
    //rsValueNotInSet = 'The value of <b>%s</b> must be one of the following: <font color=''green''>%s</font>.';
    //rsInvalidCPF = 'The <b>CPF number</b> entered is invalid.';
    //rsInvalidDate = 'The <b>%s</b> is not a valid date.';
    //rsInvalidPartialDate = 'The <b>%s</b> is not a valid date.';
    //rsPartialDateEmpty = 'At least the <font color="blue">year</font> of <b>%s</b> must be entered.';
    //rsFutureDate = '<b>%s</b> must be after <b>%s</b> (<font color="green">%s</font>).';
    //rsFuturePartialDate = '<b>%s</b> must be before or equal to <b>%s</b> (<font color="green">%s</font>).';

    { Onboarding }
    rsAddMediaFiles = 'Add media files';
    rsSummary = 'Summary';
    rsColumns = 'Columns';
    rsQuickExport = 'Quick Export';
    rsMapView = 'Map view';
    rsNewBatchOfBands = 'New batch of bands';
    rsTransferBands = 'Transfer bands';
    rsNewBatchOfNets = 'New batch of mist nets';
    rsGeoAssist = 'GeoAssist';
    rsQuickEntry = 'Quick Entry';
    rsImportWizard = 'Import Wizard';
    rsImportXolmisMobile = 'Import from Xolmis Mobile';
    rsImportUseXolmisMobileImporter = 'This file was exported by Xolmis Mobile. Please use "Import from Xolmis Mobile" instead of the Import Wizard.';
    rsImportEbirdData = 'Import eBird data';
    rsDarkMode = 'Dark mode';
    rsMeasurementsOutliers = 'Measurement outliers';
    rsAutomaticBackup = 'Automatic Backup';
    rsCleaningDeletedRecords = 'Cleaning Deleted Records';
    rsSearch = 'Search';
    rsFeedback = 'Feedback';
    rsMediaManagement = 'Media Management';
    rsSelectStorageLocation = 'Select storage location';
    rsUseDefaultLocation = 'Use default location';
    rsOnboardingMediaStorageChange = 'Xolmis changed the way media files are managed.' + LineEnding +
      'Now all media files are stored in a single folder managed automatically.' + LineEnding + LineEnding +
      'All media files will be copied to the new media storage folder.' + LineEnding + LineEnding +
      'How do you want to proceed?';
    rsOnboardingDeleteRecord = 'When you delete a record in Xolmis, it is not removed immediately. ' +
        'Instead, the record is moved to a temporary "recycle bin" area, where it can be restored if needed.' + LineEnding + LineEnding +
        'Please note that records in the recycle bin are periodically cleared to free up space. ' +
        'You can configure how often the recycle bin is emptied in Settings.' + LineEnding + LineEnding +
        'This ensures you have a chance to recover deleted records while keeping your database clean and efficient.';
    rsOnboardingAddMedia = 'To add files in Xolmis, you have two options:' + LineEnding +
        '1. Click the Add button in the side panel to select files from your computer.' + LineEnding +
        '2. Or simply drag and drop files into the side panel.' + LineEnding + LineEnding +
        'This makes it easy to attach images, audio, video, or documents directly to your records.';
    rsOnboardingSummary = 'The Summary view provides quick statistics for the selected column. ' +
        'Depending on the type of data, it may show a simple count, average, or other basic measures. ' +
        'This helps you understand patterns in your dataset without leaving the grid.' + LineEnding + LineEnding +
        'If a statistic is available for the chosen column, it will be displayed automatically in the side panel.';
    rsOnboardingGridSettings = 'The Columns panel lets you customize how your data grid is displayed.' + LineEnding + LineEnding +
        'You can: choose which columns are visible, reorder columns to match your workflow, ' +
        'adjust column widths to fit their content, and increase or decrease the row height for better readability.' + LineEnding + LineEnding +
        'Use these options to tailor the grid layout to your needs and make data exploration more efficient.';
    rsOnboardingQuickExport = 'The exported content will match exactly what you see in the data grid, including any filters or search criteria applied.' + LineEnding + LineEnding +
        'To proceed:' + LineEnding +
        '1. Check or uncheck the columns to include or exclude them from the export.' + LineEnding +
        '2. Select the desired file format from the list on the top right.' + LineEnding +
        '3. Configure the export using the options on the right.' + LineEnding + LineEnding +
        'This ensures you have full control over the structure, scope and format of the exported dataset.';
    rsOnboardingMap = 'The Map view lets you explore the geographic distribution of your records.' + LineEnding + LineEnding +
        'If you need to export coordinates, use the Export button located in the side panel above the map. ' +
        'This allows you to save the geographic data for use in other applications or analyses.';
    rsOnboardingNewBatchBands = 'The "New batch of bands" dialog allows you to create a set of bands at once.' + LineEnding + LineEnding +
        'You can define the start and end numbers of the bands sequence, and other details to generate multiple bands efficiently. ' +
        'This helps organize individual records by assigning unique band codes without having to enter them one by one.' + LineEnding + LineEnding +
        'Once created, the batch will be available for use across your dataset.';
    rsOnboardingTransferBands = 'The "Transfer bands" dialog allows you to move a range of band identifiers to another bander.' + LineEnding + LineEnding +
        'You define the starting and ending numbers of the batch, and all bands within that interval will be transferred.' + LineEnding + LineEnding +
        'This makes it easy to reassign bands between users.';
    rsOnboardingBands = 'The Bands module is where you manage all band identifiers used in your records.' + LineEnding + LineEnding +
        'Here you can create new batches of bands, transfer bands between banders, and track their usage. ' +
        'This central view helps you keep bands organized and ensures consistency across your dataset. ' +
        'Use it to maintain clear control over band assignments and availability.';
    rsOnboardingFeathers = 'The Feathers module allows you to manage individual feather records linked to your dataset.' + LineEnding + LineEnding +
        'You can add feathers one by one or create them in batches for faster entry. ' +
        'Beyond storing individual records, this module can also be used to analyze molting patterns, helping you study feather replacement across individuals or groups.' + LineEnding + LineEnding +
        'Use it to keep feather data organized, accessible, and valuable for both detailed records and broader biological insights.';
    rsOnboardingNewBatchNets = 'The "New batch of nets" dialog allows you to create multiple net records at once.' + LineEnding + LineEnding +
        'You define the starting and ending numbers of the batch, and each net in that interval will be generated automatically. ' +
        'For every net, you can assign opening and closing times, as well as its height and length.' + LineEnding + LineEnding +
        'This makes it easy to register a complete set of nets consistently without entering each one individually.';
    rsOnboardingProjects = 'The Projects module helps you organize and track your research initiatives.' + LineEnding + LineEnding +
        'Here you can define project timelines with schedules and milestones, and manage budgets including related expenses. ' +
        'This central view keeps both planning and financial information connected, making it easier to monitor progress and resource allocation.' + LineEnding + LineEnding +
        'Use it to maintain clear oversight of your projects from start to finish.';
    rsOnboardingGazetteer = 'The Gazetteer module organizes place names in a hierarchical structure.' + LineEnding + LineEnding +
        'Each toponym can be linked to a higher-level entry by filling in the Parent toponym field. ' +
        'This hierarchy allows you to build relationships between locations, making it easier to navigate and analyze geographic data.' + LineEnding + LineEnding +
        'Use the Parent toponym to ensure your gazetteer reflects the correct structure of countries, states, municipalities and localities.';
    rsOnboardingBotanicalTaxa = 'The Botanical taxa module organizes plant taxa in a hierarchical structure.' + LineEnding + LineEnding +
        'Each taxon can be linked to a higher-level entry by filling in the Parent taxon field. ' +
        'This hierarchy allows you to represent relationships between species, genera, families, and other ranks.' + LineEnding + LineEnding +
        'Use the Parent taxon to ensure your botanical dataset reflects the correct taxonomic structure.';
    rsOnboardingTaxa = 'The Taxa module is a read-only consultation tool.' + LineEnding + LineEnding +
        'To begin, search for a taxon using the search field.' + LineEnding +
        'Once selected, the module will display information and basic statistics related to that taxon.' + LineEnding + LineEnding +
        'Use this view to explore taxonomic details without modifying the underlying data.';
    rsOnboardingCoordinatesConverter = 'The Coordinate Converter allows you to transform coordinates into different formats.' + LineEnding + LineEnding +
        'You can provide coordinates by typing them directly, pasting from another source, or opening a file. ' +
        'This flexibility makes it easy to work with geographic data from various inputs.' + LineEnding + LineEnding +
        'Use the converter to quickly standardize coordinates for analysis or export.';
    rsOnboardingGeoAssist = 'GeoAssist helps you fill in geographic coordinates within the modules.' + LineEnding + LineEnding +
        'You can enter longitude and latitude manually in DMS (degrees, minutes, seconds) format, ' +
        'or select from a list of previously imported coordinates.' + LineEnding + LineEnding +
        'This tool makes it easier to ensure accurate location data and streamline the process of adding geographic information to your records.';
    rsOnboardingQuickEntry = 'Quick Entry provides a spreadsheet-style interface for faster data input.' + LineEnding + LineEnding +
        'You can add multiple records directly in the grid and ' +
        'All entries are validated before being saved to the database, ensuring data quality and consistency.' + LineEnding + LineEnding +
        'Use Quick Entry to capture information quickly while maintaining accuracy across your dataset.';
    rsOnboardingUsers = 'The Users module allows you to manage system accounts.' + LineEnding + LineEnding +
        'Here you can assign permissions to control what each user can access or modify. ' +
        'Users can also change their own password to keep their account secure.' + LineEnding + LineEnding +
        'Use this module to maintain proper access levels and ensure account security across the system.';
    rsOnboardingImportWizard = 'The Import Wizard guides you through bringing external data into the Xolmis.' + LineEnding + LineEnding +
        'The process has four main steps:' + LineEnding +
        '1. Select the file you want to import and the target destination.' + LineEnding +
        '2. Configure how to read the file.' + LineEnding +
        '3. Verify and adjust the field mapping to ensure fields align correctly.' + LineEnding +
        '4. Import the data into the database.' + LineEnding + LineEnding +
        'This step-by-step flow helps guarantee that your data is integrated accurately and consistently.';
    rsOnboardingImportMobile = 'The Xolmis Mobile Import guides you through bringing field data into the system.' + LineEnding + LineEnding +
        'The process includes the following steps:' + LineEnding +
        '1. Select the file you want to import.' + LineEnding +
        '2. Optionally, specify the expedition to which the data belongs.' + LineEnding +
        '3. Review the records to be imported and fill in any missing values.' + LineEnding +
        '4. Import the data into the database.' + LineEnding + LineEnding +
        'This workflow ensures that mobile-collected information is integrated accurately and consistently.';
    rsOnboardingImportEbird = 'The eBird Import allows you to bring bird observation records into the system.' + LineEnding + LineEnding +
        'Simply select the file, and the import will be performed automatically. ' +
        'Please note that the data must first be manually exported from your eBird profile.' + LineEnding + LineEnding +
        'This ensures that your observations are integrated quickly and consistently.';
    rsOnboardingDarkMode = 'Dark mode changes the interface to a darker color scheme, reducing eye strain and improving visibility in low-light environments.' + LineEnding + LineEnding +
        'You can enable or disable Dark mode at any time in Settings.';
    rsOnboardingCaptureOutliers = 'The Captures module displays morphometric values for each record.' + LineEnding + LineEnding +
        'Cells containing values that appear to be outliers are highlighted in yellow to draw attention. ' +
        'If you prefer, this automatic highlighting can be disabled in Settings.' + LineEnding + LineEnding +
        'Use this feature to quickly spot unusual measurements while keeping control over how data is presented.';
    rsOnboardingAutomaticBackup = 'An automatic backup of your data will be created now.' + LineEnding + LineEnding +
        'You can define how often backups are performed by adjusting the periodicity in Settings.' + LineEnding + LineEnding +
        'This ensures your information is safely stored and kept up to date according to your preferences.';
    rsOnboardingClearDeletedRecords = 'Deleted records are automatically cleaned up when starting Xolmis.' + LineEnding + LineEnding +
        'The period of time that a deleted record remains in the recycle bin before being permanently removed can be defined in Settings.' + LineEnding + LineEnding +
        'This ensures your database stays organized while giving you control over how long deleted data is retained.';
    rsOnboardingSearch = 'The Search bar helps you quickly find records in the current module.' + LineEnding + LineEnding +
        'Here are some tips to refine your queries:' + LineEnding +
        '- Start with "$" to search for terms that begin with the entered text.' + LineEnding +
        '- Start with "=" to search for an exact match.' + LineEnding +
        '- Separate terms with spaces to search for them in separated words.' + LineEnding +
        '- Separate terms with ".." to search a range of dates or times.' + LineEnding + LineEnding +
        'You can also use the Ctrl+F keyboard shortcut to go to the search bar instantly.';
    rsOnboardingFeedback = 'The Feedback option opens the Xolmis GitHub Issues page. ' +
        'There you can report bugs you encounter or suggest new features for future development.' + LineEnding + LineEnding +
        'Your input helps improve the system and ensures that Xolmis continues to evolve with user needs.';
    rsOnboardingNewDatabase = '### Database Created Successfully!' + LineEnding + LineEnding +
        'Now you can connect to it and start adding some data.' + LineEnding + LineEnding +
        'To keep your data organized and avoid errors, we recommend setting up your base in the following order:' + LineEnding + LineEnding +
        '**1. Essential Setup:**' + LineEnding + LineEnding +
        '- **Gazetteer** (Geographic hierarchy)' + LineEnding +
        '- **Sampling plots** (Field stations and study sites)' + LineEnding +
        '- **Institutions** (Organizations and affiliations)' + LineEnding +
        '- **Researchers** (Authorship and team members)' + LineEnding + LineEnding +
        '**2. Optional (when needed):**' + LineEnding + LineEnding +
        '- Projects, Permits, Band stock, and Sampling methods' + LineEnding + LineEnding +
        '---' + LineEnding + LineEnding +
        'Following this order ensures your database is properly structured and ready for registering observations, captures, and specimens.';
    //rsOnboardingNewDatabase = 'A new database has been created.' + LineEnding + LineEnding +
    //    'To get started, you should enter the core information in the following order:' + LineEnding +
    //    '1. Gazetteer' + LineEnding +
    //    '2. Sampling plots' + LineEnding +
    //    '3. Institutions' + LineEnding +
    //    '4. Researchers' + LineEnding + LineEnding +
    //    'Optionally, you may also add: Projects, Permits, Bands, and Methods.' + LineEnding + LineEnding +
    //    'Following this sequence ensures that your database is properly structured and ready for use.';
    rsOnboardingBetaVersion = '# Welcome to the Xolmis Desktop Beta' + LineEnding + LineEnding +
        'Thank you for testing **Xolmis Desktop**! This is an **evolving test and evaluation version**. To ensure the safety of your ornithological data, please keep the following precautions in mind:' + LineEnding + LineEnding +
        '- **Exercise caution with batch changes:** Be careful when importing large volumes of data, performing bulk edits, or permanently deleting records.'  + LineEnding +
        '- **Back up frequently:** Create backups of your database before making major changes via **File → Settings → Backup and restore**.'  + LineEnding +
        '- **Use test databases:** When first exploring the system, opt for a test database containing non-critical records.'  + LineEnding + LineEnding +
        '## Your feedback matters!'  + LineEnding + LineEnding +
        'Found a bug or have suggestions to improve the system? Report them directly via the menu: **Help → Feedback**.';

    { Hints }
    rsHintCheckUncheckAll = 'Mark/unmark all';
    rsHintHeaderAllUnmarked = 'No marked records';
    rsHintHeaderSomeMarked = '%d of %d records marked';
    rsHintHeaderAllMarked = 'All %d records marked';
    rsHintAddExistingSurvey = 'Add existing survey';
    rsCheckUncheckAll = 'Mark/unmark all records';
    rsHintFind = 'Find %s...';
    rsHintNewDatabase = 'Create an empty database file';
    rsHintOpenDatabase = 'Select an existing database file';
    rsHintBackupDisabled = 'Automatic backup disabled';
    rsHintBackupEnabledNotDone = 'Automatic backup not done';
    rsHintBackupEnabledDone = 'Automatic backup done';

    { Filtering }
    rsFilterAnd = 'and ';
    rsFilterOr = 'or ';
    rsFilterLike = 'contains';
    rsFilterStartLike = 'start with';
    rsFilterEqual = 'equal to';
    rsFilterNotEqual = 'not equal to';
    rsFilterBetween = 'between';
    rsFilterMoreThan = 'greater than or equal to';
    rsFilterLessThan = 'lesser than or equal to';
    rsFilterNull = 'empty';
    rsFilterNotNull = 'not empty';

    { Record history }
    rsActionCreated = 'Created';
    rsActionEdited = 'Edited';
    rsActionDeleted = 'Deleted';
    rsActionRestored = 'Restored';
    rsInsertedByForm = 'Inserted by form';
    rsInsertedByGrid = 'Inserted by grid';
    rsInsertedByBatch = 'Inserted by batch';
    rsInsertedByImport = 'Inserted by import';
    rsInsertedByQuickEntry = 'Inserted by Quick Entry';
    rsInsertedByDrop = 'Inserted by drag and drop';
    rsEditedByForm = 'Edited by form';
    rsEditedByGrid = 'Edited by grid';
    rsEditedByBatch = 'Edited by batch';
    rsEditedByImport = 'Edited by import';
    rsEditedByQuickEntry = 'Edited by Quick Entry';

    { Users and permissions }
    rsStandardUser = 'Standard';
    rsSupervisorUser = 'Supervisor';
    rsReaderUser = 'Reader';
    rsAdminUser = 'Administrator';
    rsGuestUser = 'Guest';
    rsAdminRoleDescription = 'Full access to all modules.';
    rsSupervisorRoleDescription = 'Operational management role.';
    rsStandardRoleDescription = 'Default internal user role.';
    rsReaderRoleDescription = 'Read-only access with export and printing.';
    rsGuestRoleDescription = 'Minimal read-only access.';
    rsNewPassword = 'New password';
    rsConfirmPassword = 'Confirm password';
    rsSystemAdmin = 'System Administrator';
    rsRole = 'Role';
    rsRoles = 'Roles';
    rsPermissions = 'Permissions';
    rsRolePermissions = 'Role permissions';
    rsRoleCannotBeEdited = 'This role cannot be edited.';
    rsRoleCannotBeDeleted = 'This role cannot be deleted.';
    rsDeleteRole = 'Delete role';
    rsDeleteRolePrompt = 'Delete the selected role?';
    rsPermissionGroupGlobal = 'Global';
    rsPermissionGroupImport = 'Import';
    rsPermissionGroupSystem = 'System';
    rsPermissionGroupAdministration = 'Administration';
    rsPermissionModuleBirds = 'Bird records';
    rsPermissionModuleBreeding = 'Breeding records';
    rsPermissionModuleSampling = 'Sampling records';
    rsPermissionModuleTaxa = 'Taxa';
    rsPermissionModuleUsers = 'Users';
    rsPermissionModuleRoles = 'Roles';
    rsPermissionModulePermissions = 'Permissions';
    rsPermissionModuleSystem = 'System';
    rsPermissionModuleDatabase = 'Database';
    rsPermissionModuleImport = 'Import';
    rsPermissionModuleReport = 'Reports';
    rsPermissionModuleSpecimens = 'Specimens';
    rsPermissionModuleInstitutions = 'Institutions';
    rsPermissionModuleGazetteer = 'Gazetteer';
    rsPermissionModuleBotany = 'Botanical taxa';
    rsPermissionModuleBands = 'Bands';
    rsPermissionModuleProjects = 'Projects';
    rsPermissionModulePermits = 'Permits';
    rsPermissionModulePeople = 'People';
    rsPermissionModuleMethods = 'Methods';
    rsPermissionModuleSamplingPlots = 'Sampling plots';
    rsPermissionModuleSightings = 'Sightings';
    rsPermissionActionView = 'View';
    rsPermissionActionInsert = 'Insert';
    rsPermissionActionEdit = 'Edit';
    rsPermissionActionDelete = 'Delete';
    rsPermissionActionExport = 'Export';
    rsPermissionActionPrint = 'Print';
    rsPermissionActionManage = 'Manage';
    rsPermissionActionCreate = 'Create';
    rsPermissionActionVerify = 'Verify';
    rsPermissionDescriptionTemplate = 'Allow %s on %s.';
    rsPermissionDescriptionVerify = 'Allow verifications of records.';
    rsPermissionDescriptionRestore = 'Allow restoring deleted records.';
    rsPermissionDescriptionUndo = 'Allow undoing edits.';
    rsPermissionDescriptionImportWizard = 'Allow importing data via the import wizard.';
    rsPermissionDescriptionImportXolmisMobile = 'Allow importing data from Xolmis Mobile.';
    rsPermissionDescriptionImportBanding = 'Allow importing banding data.';
    rsPermissionDescriptionImportNests = 'Allow importing nest data.';
    rsPermissionDescriptionImportEbird = 'Allow importing eBird data.';
    rsPermissionDescriptionImportGeoCoords = 'Allow importing geographic coordinates.';
    rsPermissionDescriptionDatabaseMaintenance = 'Allow using database maintenance tools.';
    rsPermissionDescriptionReportExport = 'Allow exporting reports.';
    rsPermissionManageUsers = 'Manage users';
    rsPermissionManageRoles = 'Manage roles';
    rsPermissionManagePermissions = 'Manage permissions';
    rsPermissionSystemMaintenance = 'Access maintenance tools';
    rsPermissionImportWizard = 'Import data via wizard';
    rsPermissionImportXolmisMobile = 'Import data from Xolmis Mobile';
    rsPermissionImportBanding = 'Import banding data';
    rsPermissionImportNesting = 'Import nesting data';
    rsPermissionImportEbird = 'Import data from eBird';
    rsPermissionImportCoordinates = 'Import geographical coordinates';
    rsPermissionVerifyRecords = 'Allow record verifications';
    rsPermissionRestoreRecords = 'Allow restore deleted records';
    rsPermissionUndoEdits = 'Allow undo record edits';
    rsPermissionExportReports = 'Export reports';
    rsPermissionCreateDatabase = 'Create new database';
    rsPermissionEditDatabase = 'Edit database connection';
    rsPermissionDeleteDatabase = 'Delete database connection';
    rsPermissionDatabaseMaintenance = 'Use database maintenance tools';

    { Loading and count }
    rsLoading = 'Loading';
    rsLoadingRecords = 'Loading records...';
    rsNoRecordsFound = 'No records found!';
    rsRecordsFound = '%d record found';
    rsRecordsFoundPlural = '%d records found';
    rsRecords = 'record';
    rsRecordsPlural = 'records';
    rsMarked = 'marked';
    rsMarkedPlural = 'marked';
    rsFound = 'found';
    rsFoundPlural = 'found';
    rsNoneSelected = 'none selected';
    rsOneSelected = '%d selected';
    rsMoreSelected = '%d selected';
    rsNoneSelectedFemale = 'none selected';
    rsOneSelectedFemale = '%d selected';
    rsMoreSelectedFemale = '%d selected';
    rsTotalRecords = '%s %d of %d %s';
    rsTotalMarked = '%d of %d %s';
    rsRecordNumber = 'record %d of %d';
    rsFoundFiles = 'Files found: %d';
    rsRecNoEmpty = 'record 0 of 0';
    rsUserNumberAndTotal = 'user %d of %d';
    rsNoUserFound = 'no user found';
    rsLine = 'Line: %d';
    rsTotalResearchers = '%d researcher(s)';
    rsRow = '%d row';
    rsRows = '%d rows';
    rsTotalProblems = '%d problem';
    rsTotalProblemsPlural = '%d problems';
    rsPageOfPages = '%d of %d';
    rsLogging = 'Logging';
    rsLogsOff = 'Logs OFF';
    rsBackupScheduled = 'Backup scheduled';
    rsBackupOff = 'Backup OFF';
    rsBackupInDays = 'Backup in %d day';
    rsBackupInDaysPlural = 'Backup in %d days';
    rsUnitDays = 'day(s)';
    rsQuickEntrySubmodule = '%s of record %d from %s';

    { Files }
    rsFileExtCSV = 'Comma-Separated Values (CSV)';
    rsFileExtTSV = 'Tab-Separated Values (TSV)';
    rsFileExtJSON = 'JavaScript Object Notation (JSON)';
    rsFileExtODS = 'Open Document Spreadsheet';
    rsFileExtXLSX = 'Microsoft Excel';
    rsFileExtXML = 'Extensible Markup Language (XML)';
    rsFileExtKML = 'Keyhole Markup Language (KML)';
    rsFileExtGPX = 'GPS Exchange Format (GPX)';
    rsFileExtDBF = 'dBase Format (DBF)';
    rsFileExtGeoJSON = 'GeoJSON';
    rsFileExtPDF = 'Portable Document Format (PDF)';
    rsFileXolmisDatabasesFilter = 'Xolmis databases (SQLite)';

    { Settings }
    rsSettingsGeneral = 'General';
    rsSettingsAppearance = 'Appearance';
    rsSettingsCollection = 'Collection';
    rsSettingsMedia = 'Media';
    rsSettingsSecurityAndPrivacy = 'Security and privacy';
    rsSettingsBackup = 'Backup and restore';
    rsSettingsTrobleshooting = 'Trobleshooting';
    rsNever = 'Never';
    rsDaily = 'Daily';
    rsWeekly = 'Weekly';
    rsMonthly = 'Monthly';
    rsDefault = 'Default';
    rsAuto = 'Auto';
    rsDark = 'Dark';
    rsLight = 'Light';
    rsPromptMigrateMediaPath = 'You changed the media storage folder.' + LineEnding + LineEnding +
      'Old: %s' + LineEnding +
      'New: %s' + LineEnding + LineEnding +
      'To keep existing links working, Xolmis can migrate the stored files to the new location.';
    rsMediaFolderChanged = 'Media folder changed';
    rsMediaMigrationCompleted = 'Migration completed';
    rsMigratedMediaPaths = '%d media files were moved.';
    rsMediaMigrationError = 'Could not move media files:' + LineEnding + '%s';
    rsChangeFolderOnly = 'Change folder only';
    rsHintChangeFolderOnly = 'Update the storage folder setting without moving the files.';
    rsChangeFolderAndMoveFiles = 'Move files';
    rsHintChangeFolderAndMoveFiles = 'Update the storage folder setting and move all stored files to the new location.';
    rsChangeFolderAndCopyFiles = 'Copy files';
    rsHintChangeFolderAndCopyFiles = 'Update the storage folder setting and create a copy all stored files in the new location.';
    rsMoveMediaFiles = 'Move media files';
    rsCopyMediaFiles = 'Copy media files';
    rsClearThumbnailCache = 'Clear thumbnail cache';
    rsClearThumbnailCachePrompt = 'Do you really want to delete all image thumbnails in cache?' + LineEnding +
      'They will be created again automatically on demand.';
    rsThumbnailCacheSize = 'Image thumbnails cache: %s';
    rsOpenBackupFile = 'Open backup file';

    { Languages }
    rsEnglish = 'English';
    rsPortuguese = 'Portuguese';
    rsSpanish = 'Spanish';

    { Charts }
    rsSeasonality = 'Seasonality';
    rsNumberOfRecords = 'Number of records';
    rsMonth = 'Month';
    rsRecordPerYear = 'Records per year';
    rsYear = 'Year';
    rsNestFate = 'Nest fate';

    { Geographical coordinates }
    rsLatitude = 'Latitude';
    rsLongitude = 'Longitude';
    rsLatitudeCaption = 'Latitude: <font color="$00C75F5B">%s</font>';
    rsLongitudeCaption = 'Longitude: <font color="$00C75F5B">%s</font>';
    rsLatitudeWithCoordinate = 'Latitude: %s';
    rsLongitudeWithCoordinate = 'Longitude: %s';
    rsExactCoordinate = 'Exact';
    rsApproximatedCoordinate = 'Approximated';
    rsReferenceCoordinate = 'Reference coordinate';
    rsDecimalDegrees = 'Decimal degrees';
    rsDegreesMinutesSeconds = 'Degrees, minutes and seconds';
    rsUTM = 'UTM';
    rsNorth = 'North';
    rsSouth = 'South';
    rsEast = 'East';
    rsWest = 'West';

    { Colored bands }
    rsColorBandsRightLeft = 'r %s / l %s';
    rsRightLegEmpty = 'r-';
    rsRightLeg = 'r%s';
    rsLeftLegEmpty = 'l-';
    rsLeftLeg = 'l%s';

    { Captures }
    rsCloacalProtuberance = 'cloacal protuberance';
    rsBroodPatch = 'brood patch';
    rsSubcutaneousFat = 'subcutaneous fat';
    rsBodyMolt = 'body molt';
    rsFlightMolt = 'flight feathers molt';
    rsFlightWear = 'flight feathers wear';
    rsSkullOssification = 'skull ossification';

    { Dates }
    rsDateToday = 'today';
    rsDateCapture = 'Capture date';
    rsDateIssue = 'Issue date';
    rsDateDispatch = 'Dispatch date';
    rsDateExpiration = 'Expiration date';
    rsDateExpire = 'Expire date';
    rsDateStart = 'Start date';
    rsDateEnd = 'End date';
    rsDateBirth = 'Birth date';
    rsDateDeath = 'Death date';
    rsDateOrder = 'Order date';
    rsDateReceipt = 'Receipt date';
    rsDateTransfer = 'Transfer date';
    rsDateBanding = 'Banding date';
    rsDateBandChange = 'Band change date';
    rsDateReport = 'Report date';
    rsDateDischarge = 'Discharge date';
    rsDateMeasured = 'Measurement date';
    rsDateNestRevision = 'Nest revision date';
    rsDatePreparation = 'Preparation date';
    rsDateCollection = 'Collection date';
    rsDateSurvey = 'Survey date';
    rsDateSighting = 'Sighting date';
    rsDateFound = 'Date found';
    rsDateLast = 'Last date active';
    rsDateImage = 'Image date';
    rsDateDay = 'Day';
    rsDateMonth = 'Month';
    rsDateYear = 'Year';

    { Times }
    rsTimeCapture = 'Capture time';

    { Plantminer }
    rsInfraRank = 'Infraspecific rank';
    rsInfraEpithet = 'Infraspecific epithet';
    rsAuthorship = 'Authorship';
    rsAccepted = 'Accepted';
    rsUnresolved = 'Unresolved';
    rsSynonym = 'Synonym';
    rsConfidenceLevel = 'Confidence level';
    rsSourceReference = 'Reference source';
    rsIdentifier = 'Identifier';
    rsAcceptedIdentifier = 'Accepted identifier';
    rsNotFullName = 'not fullname';
    rsNameNotFound = 'not found';
    rsWasMisspelled = 'was misspelled';
    rsReplacedSynonym = 'replaced synonym';
    rsNoteStr = 'Note';
    rsOriginalSearch = 'Original search';

    { Sightings }
    rsCaptured = 'Captured';
    rsSeen = 'Seen';
    rsHeard = 'Heard';
    rsPhotographed = 'Photographed';
    rsAudioRecorded = 'Audio recorded';
    rsTemporaryTaxonName = 'Temporary taxon name';
    rsObserversSelect = 'Observers: (select the observers involved)';
    rsObserversAddRemove = 'Observers: (add the involved observers and remove the others)';
    rsDetectionTypes = '"visual","song","call","wing flapping","drumming","capture","remote","track or sign","other"';
    rsDetectionVisual = 'Visual';
    rsDetectionSong = 'Song';
    rsDetectionCall = 'Call';
    rsDetectionWingFlapping = 'Wing flapping';
    rsDetectionDrumming = 'Drumming';
    rsDetectionCapture = 'Capture';
    rsDetectionRemote = 'Remote';
    rsDetectionTrack = 'Track or sign';
    rsDetectionOther = 'Other';
    rsEvidencePhoto = 'Photo';
    rsEvidenceAudio = 'Audio';
    rsEvidenceVideo = 'Video';
    rsEvidenceCapture = 'Capture';
    rsEvidenceSample = 'Sample';
    rsEvidenceOther = 'Other';
    rsHabitatForest = 'Forest';
    rsHabitatWoods = 'Woods';
    rsHabitatSavanna = 'Savanna';
    rsHabitatShrubs = 'Shrubs';
    rsHabitatGrassland = 'Grassland';
    rsHabitatWetland = 'Wetland';
    rsHabitatCoastal = 'Coastal';
    rsHabitatMarine = 'Marine';
    rsHabitatMangrove = 'Mangrove';
    rsHabitatFreshwater= 'Freshwater';
    rsHabitatCropland = 'Cropland';
    rsHabitatUrban = 'Urban';
    rsHabitatRocky = 'Rocky';
    rsHabitatDesert = 'Desert';
    rsHabitatOther = 'Other';
    rsActivityResting = 'Resting/Roosting';
    rsActivityFeeding = 'Feeding/Foraging';
    rsActivityPreening = 'Preening';
    rsActivityFlying = 'Flying';
    rsActivityWalking = 'Walking/Hopping';
    rsActivitySwimming = 'Swimming/Diving';
    rsActivityVocalizing = 'Vocalizing';
    rsActivitySocial = 'Social interaction';
    rsActivityCourtship = 'Courtship/Mating';
    rsActivityNestBuilding = 'Nest building';
    rsActivityIncubationBroodCare = 'Incubation/Brood care';
    rsActivityTerritorial = 'Territorial behavior';
    rsActivityVigilance = 'Vigilance';
    rsActivityPredatorAvoidance = 'Predator avoidance';
    rsActivityOther = 'Other';
    rsBreedingCodes = '"Confirmed","NY - Nest with Young","NE - Nest with Eggs","FS - carrying Fecal Sac",' +
      '"FY - Feeding Young","CF - Carrying Food","FL - recently Fledged young","ON - Occupied Nest",' +
      '"UN - Used Nest","DD - Distraction Display,"Confirmed/Probable","NB - Nest Building",' +
      '"CN - Carrying Nesting material","Probable","PE - Physiological Evidence",' +
      '"B - wren/woodpecker nest Building","A - Agitated behavior","N - visiting probable Nest site",' +
      '"C - Courtship, display or copulation","T - Territorial defense","P - Pair in suitable habitat",' +
      '"M - Multiple singing birds (7+)","S7 - Singing bird present 7+ days","Possible","S - Singing bird",' +
      '"H - in appropriate Habitat","Observed","F - Flyover"';

    { Feathers }
    rsFeatherUnknown = 'Unknown';
    rsFeatherCapture = 'Capture';
    rsFeatherSighting = 'Sighting';
    rsFeatherPhoto = 'Photo';

    rsSymmetrical = 'Symmetrical';
    rsAsymmetrical = 'Asymmetrical';

    rsTraitBody = 'Body';
    rsTraitPrimary = 'Primary';
    rsTraitSecondary = 'Secondary';
    rsTraitRectrix = 'Rectrix';
    rsTraitPrimaryCovert = 'Primary Covert';
    rsTraitGreatCovert = 'Great Covert';
    rsTraitMedianCovert = 'Median Covert';
    rsTraitLesserCovert = 'Lesser Covert';
    rsTraitCarpalCovert = 'Carpal Covert';
    rsTraitAlula = 'Alula';

    rsNotApplicable = 'Not applicable';
    rsSideRight = 'Right';
    rsSideLeft = 'Left';

    { Image types }
    rsBirdInHandFlank = 'Bird in hand - flank';
    rsBirdInHandBelly = 'Bird in hand - belly';
    rsBirdInHandBack = 'Bird in hand - back';
    rsBirdInHandWing = 'Bird in hand - wing spread';
    rsBirdInHandTail = 'Bird in hand - tail spread';
    rsBirdInHandHead = 'Bird in hand - head';
    rsBirdInHandFeet = 'Bird in hand - feet/bands';
    rsFreeBirdStanding = 'Free bird - perched';
    rsFreeBirdFlying = 'Free bird - flying';
    rsFreeBirdSwimming = 'Free bird - swimming';
    rsFreeBirdForraging = 'Free bird - forraging/feeding';
    rsFreeBirdCopulating = 'Free bird - copulating';
    rsFreeBirdBuildingNest = 'Free bird - building nest';
    rsFreeBirdDisplaying = 'Free bird - displaying';
    rsFreeBirdIncubating = 'Free bird - in nest';
    rsFreeBirdVocalizing = 'Free bird - vocalizing';
    rsFreeBirdAgonistic = 'Free bird - agonistic behavior';
    rsDeadBird = 'Dead bird';
    rsBirdFlock = 'Flock';
    rsBirdNest = 'Nest';
    rsBirdEgg = 'Egg';
    rsBirdNestling = 'Nestling';
    rsEctoparasite = 'Ectoparasite';
    rsFootprint = 'Footprint';
    rsFeather = 'Feather';
    rsFeces = 'Feces';
    rsFood = 'Food';
    rsEnvironment = 'Environment';
    rsFieldwork = 'Fieldwork';
    rsTeam = 'Team';

    { Bands }
    rsBandOrdered = 'Ordered';
    rsBandAvailable = 'Available';
    rsBandUsed = 'Used';
    rsBandRemoved = 'Removed';
    rsBandBroken = 'Broken';
    rsBandLost = 'Lost';
    rsBandTransferred = 'Transferred';
    rsBandReturned = 'Returned';
    rsBandStatusList = 'Ordered,Available,Used,Removed,Transferred,Broken,Lost,Returned';
    rsBandOpen = 'Butt-end';
    rsBandClosed = 'Closed';
    rsBandTriangular = 'Triangular';
    rsBandFlag = 'Flag';
    rsBandNeck = 'Neck collar';
    rsBandWingTag = 'Wing tag';
    rsBandLockOn = 'Lock on';
    rsBandRivet = 'Rivet';
    rsBandOther = 'Other';
    rsBandTypeList = '"Butt-end","Flag","Neck collar","Wing tag","Triangular","Lock on","Rivet","Closed","Other"';
    rsBandAcquiredFromSupplier = 'Acquired from supplier';
    rsBandTransferBetweenBanders = 'Transfer between banders';
    rsBandLivingBirdBandedByOthers = 'Bird banded by others (alive)';
    rsBandDeadBirdBandedByOthers = 'Dead bird banded by others';
    rsBandFoundLoose = 'Found in the field (loose)';
    rsBandEventOrder = 'Order';
    rsBandEventReceive = 'Receive';
    rsBandEventTransfer = 'Transfer';
    rsBandEventRetrieve = 'Retrieve';
    rsBandEventReport = 'Report';
    rsBandEventUse = 'Use';
    rsBandEventDischarge = 'Discharge';
    rsBandEventReturn = 'Return';
    rsBandEventTypeList = 'Order,Receive,Transfer,Retrieve,Report,Use,Discharge,Return';

    rsBandColorList = '"yellow","orange","red","carmine","pink","violet","pale blue","blue","green",' +
      '"lime green","umber","white","gray","black","other"';
    rsColorYellow = 'yellow';
    rsColorOrange = 'orange';
    rsColorRed = 'red';
    rsColorCarmine = 'carmine';
    rsColorPink = 'pink';
    rsColorViolet = 'violet';
    rsColorPaleBlue = 'pale blue';
    rsColorBlue = 'blue';
    rsColorGreen = 'green';
    rsColorLimeGreen = 'lime green';
    rsColorUmber = 'umber';
    rsColorWhite = 'white';
    rsColorGray = 'gray';
    rsColorBlack = 'black';
    rsColorOther = 'other';

    { Nests }
    rsNestActive = 'Active';
    rsNestInactive = 'Inactive';
    rsNestLost = 'Lost';
    rsNestSuccess = 'Success';
    rsNestUnknown = 'Unknown';
    rsNestOwnersRoleList = '"Breeding male","Breeding female","Helper","Offspring","Unknown"';
    rsNestMale = 'Breeding male';
    rsNestFemale = 'Breeding female';
    rsNestHelper = 'Helper';
    rsNestOffspring = 'Offspring';

    { Nests' loss causes }
    rsLossUnknown = 'Unknown';
    rsLossPredation = 'Predation';
    rsLossParasitism = 'Parasitism';
    rsLossDisease = 'Disease';
    rsLossWeather = 'Weather/climate';
    rsLossFire = 'Fire';
    rsLossAbandonment = 'Abandonment';
    rsLossPollution = 'Pollution/garbage';
    rsLossHumanDisturbance = 'Human disturbance';
    rsLossImproperManagement = 'Improper management';

    { Eggs }
    rsEggSpherical = 'Spherical';
    rsEggElliptical = 'Elliptical';
    rsEggOval = 'Oval';
    rsEggPyriform = 'Pyriform';
    rsEggConical = 'Conical';
    rsEggBiconical = 'Biconical';
    rsEggCylindrical = 'Cylindrical';
    rsEggLongitudinal = 'Longitudinal';
    rsEggUnknown = 'Unknown';
    rsEggChalky = 'Chalky';
    rsEggShiny = 'Shiny';
    rsEggGlossy = 'Glossy';
    rsEggPitted = 'Pitted';
    rsEggStreaks = 'Streaks';
    rsEggSpots = 'Spots';
    rsEggBlotches = 'Blotches';
    rsEggSquiggles = 'Squiggles';
    rsEggScrawls = 'Scrawls';
    rsEggSpotsSquiggles = 'Spots and squiggles';
    rsEggBlotchesSquiggles = 'Blotches and squiggles';

    { Nest stage }
    rsNestBuilding = 'Building';
    rsNestLaying = 'Laying';
    rsNestIncubating = 'Incubating';
    rsNestHatching = 'Hatching';
    rsNestNestling = 'Nestling';

    { Nest support type }
    rsSupportGround = 'Ground';
    rsSupportHerbBush = 'Herb/bush';
    rsSupportBranchFork = 'Branch/fork';
    rsSupportLeaves = 'Leaves';
    rsSupportLedge = 'Ledge';
    rsSupportRockCliff = 'Rock/Cliff';
    rsSupportRavine = 'Ravine';
    rsSupportNestBox = 'Nest box';
    rsSupportAnthropic = 'Anthropic';
    rsSupportOther = 'Other';

    { Nest shapes }
    rsNestShapeScrape = 'Scrape';
    rsNestShapeCup = 'Cup';
    rsNestShapePlate = 'Plate';
    rsNestShapeSphere = 'Sphere';
    rsNestShapePendent = 'Pendent';
    rsNestShapePlatform = 'Platform';
    rsNestShapeMound = 'Mound';
    rsNestShapeBurrow = 'Burrow';
    rsNestShapeCavity = 'Cavity';

    { Age }
    rsAgeUnknown = 'Unknown';
    rsAgeAdult = 'Adult';
    rsAgeJuvenile = 'Juvenile';
    rsAgeFledgling = 'Fledgling';
    rsAgeNestling = 'Nestling';
    rsAgeFirstYear = 'First year';
    rsAgeSecondYear = 'Second year';
    rsAgeThirdYear = 'Third year';
    rsAgeFourthYear = 'Fourth year';
    rsAgeFifthYear = 'Fifth year';

    { Molt }
    rsMoltCycles = '"U - Unknown molt cycle","D - Definitive molt cycle","F - First molt cycle",' +
      '"S - Second molt cycle","T - Third molt cycle","4 - Fourth molt cycle","5 - Fifth molt cycle"';
    rsMoltings = '"C - not molting (Cycle)","P - molting (Pre)","A - After a given plumage"';
    rsPlumages = '"U - Unknown plumage","J - Juvenal plumage","S - Supplemental plumage",' +
      '"F - Formative plumage","B - Basic plumage","A - Alternate plumage"';
    rsMoltLimitsList = '"N - No molt limits found after examination",' +
      '"U - Molt limits are Undetermined after examination","P - Primary flight feathers",' +
      '"S - Secondary flight feathers","D - primary coverts","G - Greater coverts",' +
      '"V - primaries Vs. greater coverts","R - Rectrices","L - Lesser coverts","M - Median coverts",' +
      '"B - Body plumage","C - Carpal covert vs. alula covert/lesser alula",' +
      '"A - Alula covert vs. lesser alula","Y - It has limits but is not determined where"';
    rsHowAgedSexedList = '"Physical differences","B - Brood patch","C - Cloacal protuberance",' +
      '"@ - egg in oviduct","E - Eye color","I - mouth/bill color or striations on bill (in hummingbirds)",' +
      '"G - Gape","$ - feet or legs","S - Skull ossification","Q - measurements (details in notes)",' +
      '"Y - symmetrical flight feather molt","Plumage characters","K - definitive basic plumage",' +
      '"A - definitve Alternate plumage","F - Formative plumage (applies to first alternate plumage as well)",' +
      '"J - Juvenal plumage","M - Molt limits","P - Plumage (only for sexual dimorphism)",' +
      '"L - plumage color patch Length or extent (details in notes)","Feather characters","W - feather Wear",' +
      '"V - feather shape","R - Prejuvenal (first prebasic) molt","= - fault bar alignment",' +
      '"# - growth bar alignment","Undetermined or remaining",' +
      '"O - Other (such as behavior/copulation; put in notes)","U - Undetermined after examination",' +
      '"X - age or sex determination not attempted","Z - less precise age (< 95%) but high certainty"';

    { Sex }
    rsSexMale = 'Male';
    rsSexFemale = 'Female';
    rsSexUnknown = 'Unknown';

    { Capture types }
    rsCaptureNew = 'New capture';
    rsCaptureRecapture = 'Recapture';
    rsCaptureSameDay = 'Same day';
    rsCaptureChangeBand = 'Change band';
    rsCaptureUnbanded = 'Unbanded';
    rsCaptureTypeList = '"New capture","Recapture","Same day","Change band","Unbanded"';

    { Capture status }
    rsStatusNormal = 'N - normal';
    rsStatusInjured = 'I - injured';
    rsStatusWingSprain = 'W - wing sprain';
    rsStatusStressed = 'X - stressed (not flying)';
    rsStatusDead = 'D - dead';

    { Specimen types }
    rsSpecimenCarcassWhole = 'Whole carcass';
    rsSpecimenCarcassPartial = 'Partial carcass';
    rsSpecimenNest = 'Nest';
    rsSpecimenBones = 'Bones';
    rsSpecimenEgg = 'Egg';
    rsSpecimenParasites = 'Parasites';
    rsSpecimenFeathers = 'Feathers';
    rsSpecimenBlood = 'Blood';
    rsSpecimenClaw = 'Claw';
    rsSpecimenSwab = 'Swab';
    rsSpecimenTissues = 'Tissues';
    rsSpecimenFeces = 'Feces';
    rsSpecimenRegurgite = 'Regurgite';

    { Preparation types }
    rsSampleSkinStandard = 'Skin (standard)';
    rsSampleSkinShmoo = 'Skin (shmoo)';
    rsSampleSkinMounted = 'Skin (mounted)';
    rsSampleOpenedWing = 'Wing open';
    rsSampleSkeletonWhole = 'Skeleton (whole)';
    rsSampleSkeletonPartial = 'Skeleton (partial)';
    rsSampleNest = 'Nest';
    rsSampleEgg = 'Egg';
    rsSampleParasites = 'Parasites';
    rsSampleFeathers = 'Feathers';
    rsSampleBloodDry = 'Blood (dry)';
    rsSampleBloodWet = 'Blood (wet)';
    rsSampleBloodSmear = 'Blood (smear)';
    rsSampleSexing = 'Sexing';
    rsSampleGeneticSequence = 'Genetic sequencing';
    rsSampleMicrobialCulture = 'Microbial culture';
    rsSampleTissues = 'Tissues';
    rsSampleEyes = 'Eyes';
    rsSampleTongue = 'Tongue';
    rsSampleSyrinx = 'Syrinx';
    rsSampleGonads = 'Gonads';
    rsSampleStomach = 'Stomach';

    { People }
    rsGenderList = 'he/him,she/her,they/them';
    rsTreatmentList = 'Mr.,Sir,Mrs.,Miss,Ms.,Madam,B./BS.,M./MSc.,Dr./PhD.';

    { Project }
    rsProjectPlanned = 'Planned';
    rsProjectActive = 'Active';
    rsProjectPaused = 'Paused';
    rsProjectFinished = 'Finished';
    rsProjectCancelled = 'Cancelled';

    rsGoalPending = 'Pending';
    rsGoalReached = 'Reached';
    rsGoalCanceled = 'Canceled';

    rsActivityToDo = 'To do';
    rsActivityInProgress = 'In progress';
    rsActivityDone = 'Done';
    rsActivityCanceled = 'Canceled';
    rsActivityDelayed = 'Delayed';
    rsActivityNeedsReview = 'Needs review';
    rsActivityBlocked = 'Blocked';

    { Transport modes }
    rsTransportNotApplicable = 'Not applicable';
    rsTransportWalking = 'Walking';
    rsTransportVehicle = 'Vehicle/Car';
    rsTransportVessel = 'Vessel/Boat';
    rsTransportAerial = 'Aircraft/Drone';
    rsTransportBicycle = 'Vehicle/Bicycle';
    rsTransportAnimal = 'Animal/Horse';
    rsTransportRemote = 'Remote';
    rsTransportOther = 'Other';

    { Sampling moments }
    rsMomentStart = 'Start';
    rsMomentMiddle = 'Middle';
    rsMomentEnd = 'End';

    { Precipitation }
    rsPrecipitationNone = 'None';
    rsPrecipitationFog = 'Fog';
    rsPrecipitationMist = 'Mist';
    rsPrecipitationDrizzle = 'Drizzle';
    rsPrecipitationRain = 'Rain';
    rsPrecipitationShowers = 'Showers';
    rsPrecipitationSnow = 'Snow';
    rsPrecipitationHail = 'Hail';
    rsPrecipitationFrost = 'Frost';

    { Permits }
    rsPermitBanding = 'Banding Permit';
    rsPermitCollection = 'Collection Permit';
    rsPermitResearch = 'Research Permit';
    rsPermitEntry = 'Entry Permit';
    rsPermitTransport = 'Transport Permit';
    rsPermitOther = 'Other Permit';
    rsPermitActive = 'Active';
    rsPermitReplaced = 'Replaced';
    rsPermitArchived = 'Archived';
    rsPermitCancelled = 'Cancelled';

    { Record verifications }
    rsRecordOK = 'Record OK';
    rsWrongTaxon = 'Wrong taxon';
    rsWrongLocation = 'Wrong location';
    rsWrongCoordinates = 'Wrong coordinates';
    rsWrongMeasurement = 'Wrong measurement';
    rsWrongValues = 'Wrong values';
    rsMissingData = 'Missing data';
    rsNotReviewed = 'Not reviewed';

    { Use licenses }
    rsLicenseCopyright = 'Copyright';
    rsLicenseCCBY = 'CC BY';
    rsLicenseCCBYSA = 'CC BY-SA';
    rsLicenseCCBYND = 'CC BY-ND';
    rsLicenseCCBYNC = 'CC BY-NC';
    rsLicenseCCBYNCSA = 'CC BY-NC-SA';
    rsLicenseCCBYNCND = 'CC BY-NC-ND';
    rsLicenseCC0 = 'CC0';
    rsLicenseCommercial = 'Commercial';

    { Documents }
    rsDocDocument = 'Document';
    rsDocSpreadsheet = 'Spreadsheet';
    rsDocPresentation = 'Presentation';
    rsDocPdf = 'PDF document';
    rsDocUrl = 'URL';
    rsDocDatabase = 'Database';
    rsDocImage = 'Image';
    rsDocAudio = 'Audio file';
    rsDocVideo = 'Video';
    rsDocCode = 'Source code';
    rsDocGis = 'GIS file';
    rsDocScript = 'Script';
    rsDocWebpage = 'Webpage';
    rsDocDataset = 'Dataset';
    rsDocStatistic = 'Statistic';
    rsDocVectorial = 'Vectorial';
    rsDocArchive = 'Archive';
    rsDocBibliography = 'Bibliography';
    rsDocMetadata = 'Metadata';
    rsDocBioinformatic = 'Bioinformatic';
    rsDocEbook = 'eBook';
    rsDocNote = 'Note';
    rsDocOther = 'Other';

    { Audio recordings }
    rsAudioUnknown = 'Unknown';
    rsAudioSong = 'Song';
    rsAudioDuet = 'Duet';
    rsAudioCall = 'Call';
    rsAudioAlarm = 'Alarm/stress';
    rsAudioTerritorial = 'Territorial';
    rsAudioCourtship = 'Courtship';
    rsAudioAggression = 'Aggression';
    rsAudioContact = 'Contact';
    rsAudioFlock = 'Flock';
    rsAudioFlight = 'Flight call/song';
    rsAUdioNestling = 'Nestling/fledgling';
    rsAudioNonVocal = 'Non vocal/mechanical';
    rsAudioEnvironmental = 'Environmental';
    rsAudioOther = 'Other';

    { Videos }
    rsVideoUnknown = 'Unknown';
    rsVideoGeneral = 'General behavior';
    rsVideoForaging = 'Foraging/feeding';
    rsVideoVocalizing = 'Vocalizing';
    rsVideoCourtship = 'Courtship/display';
    rsVideoAggression = 'Aggression/territoriality';
    rsVideoSocial = 'Social interaction';
    rsVideoParentalCare = 'Parental care';
    rsVideoNestBuilding = 'Nest building';
    rsVideoIncubation = 'Incubation';
    rsVideoNestlings = 'Nestlings';
    rsVideoFlight = 'Flight';
    rsVideoLocomotion = 'Locomotion';
    rsVideoHygiene = 'Preening/bath/hygiene';
    rsVideoPredation = 'Predation';
    rsVideoMortality = 'Dead bird';
    rsVideoEnvironmental = 'Environmental';
    rsVideoFieldwork = 'Fieldwork';
    rsVideoOther = 'Other';

    { Import/export options }
    rsDelimiterSemicolon = 'Semicolon';
    rsDelimiterComma = 'Comma';
    rsDelimiterTab = 'Tab';
    rsDelimiterOther = 'Other...';
    rsDecimalSeparatorComma = 'Comma';
    rsDecimalSeparatorPeriod = 'Period';
    rsQuoteCharDouble = 'Double quote';
    rsQuoteCharSingle = 'Single quote';
    rsImportIgnoreExisting = 'Ignore existing';
    rsImportReplaceExisting = 'Replace existing';
    rsImportAllowDuplicates = 'Allow duplicates';
    rsAbortOnError = 'Abort on first error';
    rsIgnoreErrors = 'Ignore and log errors';
    rsImportAddTemporaryTaxon = 'Add as temporary taxon name';
    rsImportAskUnknownTaxon = 'Ask what to do';
    rsImportAbortUnknownTaxon = 'Abort importing';
    rsSystemEncoding = 'System encoding';
    rsNullIgnore = 'Ignore';
    rsNullDefaultValue = 'Default value';
    rsNullMeanValue = 'Mean value';
    rsNullMedianValue = 'Median value';
    rsNullModeValue = 'Mode value';
    rsTextCaseOriginal = 'Original case';
    rsTextCaseLower = 'Lower case';
    rsTextCaseUpper = 'Upper case';
    rsTextCaseSentence = 'Sentence case';
    rsTextCaseTitle = 'Title case';
    rsScaleNone = 'None';
    rsScaleMultiply = 'Multiply';
    rsScaleDivide = 'Divide';
    rsCoordinatesDecimal = 'Decimal degrees';
    rsCoordinatesDms = 'Degrees, Minutes and Seconds';
    rsCoordinatesUtm = 'UTM';

    { Versions }
    rsVersionStr = 'Version %s';
    rsVersionPlusStr = 'Version %s (%s)';

    { Geographic hierarchy }
    rsCaptionRegion = 'Region';
    rsCaptionDistrict = 'District';
    rsCaptionLocality = 'Locality';
    rsCaptionMunicipality = 'Municipality';
    rsCaptionState = 'State';
    rsCaptionCountry = 'Country';
    rsCaptionProperty = 'Property';
    rsCaptionCounty = 'County';

    { Button captions }
    rsLoginButton = 'Sign in';
    rsCaptionNext = 'Next';
    rsCaptionFinish = 'Finish';
    rsCaptionYes = 'Yes';
    rsCaptionNo = 'No';

    { Xolmis Mobile captions }
    rsMobileQualitativeFree = 'Free Qualitative List';
    rsMobileQualitativeTimed = 'Timed Qualitative List';
    rsMobileQualitativeInterval = 'Intervaled Qualitative List';
    rsMobileMackinnonList = 'Mackinnon List';
    rsMobileTransectCount = 'Transect Count';
    rsMobilePointCount = 'Point Count';
    rsMobileBanding = 'Banding';
    rsMobileCasual = 'Casual Observation';
    rsMobileTransectDetection = 'Detection Transect';
    rsMobilePointDetection = 'Detection Point Count';

    rsMobileSurveyCreated = 'Survey created: %d - %s';
    rsMobileSurveyUpdated = 'Survey updated: %d - %s';
    rsMobileNestCreated = 'Nest created: %d - %s';
    rsMobileNestUpdated = 'Nest updated: %d - %s';
    rsMobileSpecimenCreated = 'Specimen created: %d - %s';
    rsMobileSpecimenUpdated = 'Specimen updated: %d - %s';
    rsMobileImportingSpecies = 'Importing species list...';
    rsMobileImportingVegetation = 'Importing vegetation data...';
    rsMobileImportingWeather = 'Importing weather data...';
    rsMobileSpeciesExists = 'Species %s already recorded!';
    rsMobileVegetationExists = 'Vegetation already recorded: %s';
    rsMobileWeatherExists = 'Weather already recorded: %s';
    rsMobileImportingRevision = 'Importing nest revisions...';
    rsMobileImportingEgg = 'Importing eggs...';
    rsMobileRevisionExists = 'Nest revision already recorded: %s';
    rsMobileEggExists = 'Egg already recorded: %s';
    rsMobileImportingSpecimens = 'Importing specimens...';
    rsMobileSpecimenExists = 'Specimen already recorded: %s';
    rsMobileFileNotFound = 'File not found.';
    rsMobileFileNotSelected = 'File not selected.';
    rsMobileFileSelectedAndLoaded = 'File selected and loaded.';
    rsMobileErrorOpeningFile = 'Error opening file.';
    rsMobileErrorInvalidFileFormat = 'Invalid file format.';
    rsMobileHaveMissingInvalidValuesOnGrid = 'The records have missing (required) or invalid values (highlighted in red) that need to be corrected before importing.';

    rsDistributionNone = 'None';
    rsDistributionRare = 'Rare';
    rsDistributionFewSparse = 'Few sparse individuals';
    rsDistributionOnePatch = 'Only one patch';
    rsDistributionOnePatchFewSparse = 'Only one patch and some isolated individuals';
    rsDistributionManySparse = 'Many sparse individuals';
    rsDistributionOnePatchManySparse = 'Only one patch and many isolated individuals';
    rsDistributionFewPatches = 'Few patches';
    rsDistributionFewPatchesSparse = 'Few patches and isolated individuals';
    rsDistributionManyPatches = 'Many patches evenly distributed';
    rsDistributionManyPatchesSparse = 'Many patches evenly distributed with sparse individuals';
    rsDistributionEvenHighDensity = 'Evenly distributed isolated individuals in high density';
    rsDistributionContinuousFewGaps = 'Continuous cover with some gaps in evaluated stratum';
    rsDistributionContinuousDense = 'Continuous and dense cover';
    rsDistributionContinuousDenseEdge = 'Continuous and dense cover with clear edge with other stratum';

    { Conservation status }
    rsLeastConcern = 'Least Concern';
    rsNearThreatened = 'Near Threatened';
    rsVulnerable = 'Vulnerable';
    rsEndangered = 'Endangered';
    rsCriticallyEndangered = 'Critically Endangered';
    rsExtinctInTheWild = 'Extinct in the Wild';
    rsExtinct = 'Extinct';
    rsDataDeficient = 'Data Deficient';
    rsNotEvaluated = 'Not Evaluated';

    rsNoSynonyms = 'This taxon do not have synonyms.';
    rsTaxonSummary = 'Summary';
    rsTaxonOccurrence = 'Occurrence';
    rsTaxonBreeding = 'Breeding';
    rsTaxonCapturesAndMorphometry = 'Captures and Morphometry';
    rsTaxonEcology = 'Ecology';
    rsTaxonQualityAndGaps = 'Quality and Gaps';

    { Reports }
    rsReportSimpleList = 'Simple List';
    rsReportGroupedList = 'Grouped List';
    rsReportGeneratedBy = 'Generated by Xolmis Desktop v%s in %s';
    rsReportTitleSimpleList = 'List of %s';
    rsReportFiltersApplied = 'Applied filters';
    rsReportParentRecord = 'Parent record: %s';
    rsReportFilterEmpty = '(empty)';
    rsReportFilterNotEmpty = '(not empty)';
    rsReportProfileTitle = '%s - %s';
    rsReportProfileAll = 'All columns';
    rsReportProfileSummary = 'Summary';
    rsReportProfileMorphometry = 'Morphometry';
    rsReportProfileCondition = 'Molt and breeding condition';
    rsReportProfileSamples = 'Samples and photos';
    rsReportProfileDetection = 'Detection and ecology';
    rsReportProfileLocation = 'Location and status';
    rsReportProfileEffort = 'Sampling effort';
    rsReportProfileSupport = 'Support and vegetation';
    rsReportProfileContact = 'Contact and address';
    rsReportProfilePersonal = 'Personal details and profiles';

    rsPageSizeLetter = 'Letter';
    rsPageOrientationLandscape = 'Landscape';
    rsPageOrientationPortrait = 'Portrait';
    rsReportThemeColored = 'Colored';
    rsReportThemeGrayscale = 'Grayscale';

    { Varied captions }
    rsLabelName = 'Database name: *';
    rsLabelFile = 'Database file: *';
    rsLabelProfileName = 'Profile name:';
    rsCaptionClose = 'Close';
    rsCaptionCancel = 'Cancel';
    rsCaptionSpecies = 'Species';
    rsCaptionGenus = 'Genus';
    rsCaptionSubfamily = 'Subfamily';
    rsCaptionFamily = 'Family';
    rsCaptionOrder = 'Order';
    rsCaptionSspGroup = 'Subspecific group';
    rsCaptionSubspecificTaxa = 'Subspecific taxa';
    rsCaptionName = 'Name';
    rsCaptionHigh = 'High';
    rsCaptionMedium = 'Medium';
    rsCaptionLow = 'Low';
    rsCaptionAll = 'All';
    rsCaptionNone = 'None';
    rsCaptionTaxon = 'Taxon';
    rsCaptionRank = 'Rank';
    rsCaptionBand = 'Band';
    rsCaptionDoubleBand = 'Double band';
    rsCaptionRemovedBand = 'Removed band';
    rsCaptionNest = 'Nest';
    rsCaptionFather = 'Father';
    rsCaptionMother = 'Mother';
    rsCaptionObserver = 'Observer';
    rsCaptionIndividual = 'Individual';
    rsCaptionPermit = 'Permit';
    rsCaptionSupplier = 'Supplier';
    rsCaptionDate = 'Date';
    rsCaptionMethod = 'Method';
    rsCaptionSamplingPlot = 'Sampling plot';
    rsCaptionProject = 'Project';
    rsCaptionInstitution = 'Institution';
    rsCaptionFind = 'Find';
    rsCaptionVersion = 'Version';
    rsCaptionExpedition = 'Expedition';
    rsCaptionExpeditions = 'Expeditions';
    rsCaptionImages = 'Images';
    rsCaptionAudioLibrary = 'Audio recordings';
    rsCaptionEgg = 'Egg';
    rsCaptionNestRevision = 'Nest revision';
    rsCaptionNestOwner = 'Nest owner';
    rsCaptionCapture = 'Capture';
    rsCaptionMolt = 'Molt';
    rsCaptionMistnet = 'Mistnet';
    rsCaptionPermanentNet = 'Permanent mistnet';
    rsCaptionPerson = 'Researcher';
    rsCaptionSighting = 'Sighting';
    rsCaptionSpecimen = 'Specimen';
    rsCaptionToponym = 'Toponym';
    rsCaptionSurvey = 'Survey';
    rsCaptionConnection = 'Connection';
    rsCaptionUser = 'User';
    rsCaptionWeatherLogEntry = 'Weather log entry';
    rsCaptionParentSite = 'Parent toponym';
    rsCaptionVegetation = 'Vegetation';
    rsCaptionSurveyMember = 'Survey member';
    rsCaptionCollector = 'Collector';
    rsCaptionProjectMember = 'Project member';
    rsCaptionProjectGoal = 'Project goal';
    rsCaptionProjectActivity = 'Activity';
    rsCaptionProjectRubric = 'Rubric';
    rsCaptionProjectExpense = 'Expense';
    rsCaptionTeam = 'Team';
    rsCaptionGoals = 'Goals';
    rsCaptionChronogram = 'Chronogram';
    rsCaptionBudget = 'Budget';
    rsCaptionExpenses = 'Expenses';
    rsCaptionFeather = 'Feather';
    rsCaptionFeathers = 'Feathers';
    rsCaptionOccurrencePoint = 'Occurrence point';
    rsCaptionEnabled = 'Enabled';
    rsCaptionDisabled = 'Disabled';

implementation

function PermissionToken(const S: String; const Index: Integer): String;
var
  P: SizeInt;
begin
  Result := '';
  P := Pos('.', S);
  if P <= 0 then
  begin
    if Index = 0 then
      Result := S;
    Exit;
  end;

  if Index = 0 then
    Result := Copy(S, 1, P - 1)
  else
    Result := Copy(S, P + 1, Length(S) - P);
end;

function PermissionModuleLabel(const ModuleKey: String): String;
begin
  Result := ModuleKey;
  case LowerCase(ModuleKey) of
    'specimens': Result := rsTitleSpecimens;
    'institutions': Result := rsTitleInstitutions;
    'gazetteer': Result := rsTitleGazetteer;
    'breeding': Result := rsPermissionModuleBreeding;
    'botany': Result := rsTitleBotanicalTaxa;
    'birds': Result := rsPermissionModuleBirds;
    'bands': Result := rsTitleBands;
    'projects': Result := rsTitleProjects;
    'permits': Result := rsTitlePermits;
    'people': Result := rsTitleResearchers;
    'methods': Result := rsTitleMethods;
    'sampling_plots': Result := rsTitleSamplingPlots;
    'sampling': Result := rsPermissionModuleSampling;
    'sightings': Result := rsTitleSightings;
    'taxa': Result := rsPermissionModuleTaxa;
    'users': Result := rsPermissionModuleUsers;
    'roles': Result := rsPermissionModuleRoles;
    'permissions': Result := rsPermissionModulePermissions;
    'system': Result := rsPermissionModuleSystem;
    'database': Result := rsPermissionModuleDatabase;
    'import': Result := rsPermissionModuleImport;
    'report': Result := rsPermissionModuleReport;
  end;
end;

function PermissionActionLabel(const ActionKey: String): String;
begin
  Result := ActionKey;
  case LowerCase(ActionKey) of
    'view': Result := rsPermissionActionView;
    'insert': Result := rsPermissionActionInsert;
    'edit': Result := rsPermissionActionEdit;
    'delete': Result := rsPermissionActionDelete;
    'export': Result := rsPermissionActionExport;
    'print': Result := rsPermissionActionPrint;
    'manage': Result := rsPermissionActionManage;
    'create': Result := rsPermissionActionCreate;
    'verify': Result := rsPermissionActionVerify;
  end;
end;

function LocalizePermissionGroup(const PermissionGroup: String): String;
var
  G: String;
begin
  Result := PermissionGroup;
  G := LowerCase(Trim(PermissionGroup));
  case G of
    'global': Result := rsPermissionGroupGlobal;
    'import': Result := rsPermissionGroupImport;
    'system': Result := rsPermissionGroupSystem;
    'administração', 'administration': Result := rsPermissionGroupAdministration;
    'sightings': Result := rsPermissionModuleSightings;
    'taxa': Result := rsPermissionModuleTaxa;
    'bands': Result := rsPermissionModuleBands;
    'birds': Result := rsPermissionModuleBirds;
    'botany': Result := rsPermissionModuleBotany;
    'breeding': Result := rsPermissionModuleBreeding;
    'gazetteer': Result := rsPermissionModuleGazetteer;
    'institutions': Result := rsPermissionModuleInstitutions;
    'methods': Result := rsPermissionModuleMethods;
    'people': Result := rsPermissionModulePeople;
    'permits': Result := rsPermissionModulePermits;
    'projects': Result := rsPermissionModuleProjects;
    'sampling': Result := rsPermissionModuleSampling;
    'sampling plots': Result := rsPermissionModuleSamplingPlots;
    'specimens': Result := rsPermissionModuleSpecimens;
  end;
end;

function LocalizePermissionName(const PermissionName: String): String;
var
  ModuleKey: String;
  ActionKey: String;
begin
  ModuleKey := PermissionToken(Trim(PermissionName), 0);
  ActionKey := PermissionToken(Trim(PermissionName), 1);

  if (ModuleKey = '') or (ActionKey = '') then
  begin
    Result := PermissionName;
    Exit;
  end;

  Result := PermissionActionLabel(ActionKey) + ' ' + PermissionModuleLabel(ModuleKey);
end;

function LocalizePermissionDescription(const PermissionName: String; const FallbackDescription: String): String;
var
  PName: String;
  ModuleKey: String;
  ActionKey: String;
begin
  PName := LowerCase(Trim(PermissionName));

  if PName = 'verify.records' then
    Exit(rsPermissionDescriptionVerify);
  if PName = 'restore.records' then
    Exit(rsPermissionDescriptionRestore);
  if PName = 'undo.edits' then
    Exit(rsPermissionDescriptionUndo);
  if PName = 'import.wizard' then
    Exit(rsPermissionDescriptionImportWizard);
  if PName = 'import.xolmis_mobile' then
    Exit(rsPermissionDescriptionImportXolmisMobile);
  if PName = 'import.banding' then
    Exit(rsPermissionDescriptionImportBanding);
  if PName = 'import.nests' then
    Exit(rsPermissionDescriptionImportNests);
  if PName = 'import.ebird' then
    Exit(rsPermissionDescriptionImportEbird);
  if PName = 'import.geocoords' then
    Exit(rsPermissionDescriptionImportGeoCoords);
  if PName = 'database.maintenance' then
    Exit(rsPermissionDescriptionDatabaseMaintenance);
  if PName = 'report.export' then
    Exit(rsPermissionDescriptionReportExport);

  ModuleKey := PermissionToken(PName, 0);
  ActionKey := PermissionToken(PName, 1);

  if (ModuleKey <> '') and (ActionKey <> '') then
    Exit(Format(rsPermissionDescriptionTemplate, [LowerCase(PermissionActionLabel(ActionKey)), LowerCase(PermissionModuleLabel(ModuleKey))]));

  if FallbackDescription <> '' then
    Result := FallbackDescription
  else
    Result := PermissionName;
end;

function TranslateSightingJsonValue(const AValue: String): String;
begin
  case AValue of
    'visual':        Result := rsDetectionVisual;
    'song':          Result := rsDetectionSong;
    'call':          Result := rsDetectionCall;
    'wing_flapping': Result := rsDetectionWingFlapping;
    'drumming':      Result := rsDetectionDrumming;
    'capture':       Result := rsDetectionCapture;
    'remote':        Result := rsDetectionRemote;
    'track':         Result := rsDetectionTrack;

    'photo':         Result := rsEvidencePhoto;
    'audio':         Result := rsEvidenceAudio;
    'video':         Result := rsEvidenceVideo;
    //'capture':       Result := rsEvidenceCapture;
    'sample':        Result := rsEvidenceSample;

    'forest':         Result := rsHabitatForest;
    'woods':          Result := rsHabitatWoods;
    'savanna':        Result := rsHabitatSavanna;
    'shrubs':         Result := rsHabitatShrubs;
    'grassland':      Result := rsHabitatGrassland;
    'wetland':        Result := rsHabitatWetland;
    'coastal':        Result := rsHabitatCoastal;
    'marine':         Result := rsHabitatMarine;
    'mangrove':       Result := rsHabitatMangrove;
    'freshwater':     Result := rsHabitatFreshwater;
    'cropland':       Result := rsHabitatCropland;
    'urban':          Result := rsHabitatUrban;
    'rocky':          Result := rsHabitatRocky;
    'desert':         Result := rsHabitatDesert;

    'resting':        Result := rsActivityResting;
    'feeding':        Result := rsActivityFeeding;
    'preening':       Result := rsActivityPreening;
    'flying':         Result := rsActivityFlying;
    'walking':        Result := rsActivityWalking;
    'swimming':       Result := rsActivitySwimming;
    'vocalizing':     Result := rsActivityVocalizing;
    'social':         Result := rsActivitySocial;
    'courtship':      Result := rsActivityCourtship;
    'nesting':        Result := rsActivityNestBuilding;
    'brooding':       Result := rsActivityIncubationBroodCare;
    'territorial':    Result := rsActivityTerritorial;
    'vigilance':      Result := rsActivityVigilance;
    'predator':       Result := rsActivityPredatorAvoidance;
    'other':          Result := rsActivityOther;
  else
    Result := AValue;
  end;
end;

end.
