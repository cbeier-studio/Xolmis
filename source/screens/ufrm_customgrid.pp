{ Xolmis Custom Grid form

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

unit ufrm_customgrid;

{$mode objfpc}{$H+}
// Disable hint "marked as inline is not inlined"
{$WARN 6058 OFF}

interface

uses
  Classes, SysUtils, Contnrs, Forms, Controls, Graphics, Dialogs, StrUtils, RegExpr, DB, SQLDB, DateUtils, Grids,
  fgl, fpjson, jsonparser,
  DBGrids, ExtCtrls, EditBtn, StdCtrls, ComCtrls, Menus, LCLIntf, LCLType, Character, Buttons, CheckLst,
  DBCtrls, laz.VirtualTrees, TAGraph, TASeries, TADbSource, atshapelinebgra, BCPanel, bctypes,
  Types, ImgList, ToggleSwitch, XolmisDBGrid, chipspanel, mvMapViewer, mvDE_BGRA, ColorSpeedButton, LazFileUtils,
  mvTypes, mvGpsObj, mvDrawingEngine, mvPluginCommon, mvMapScalePlugin, mvPlugins, mvMarkerPlugins, BGRABitmap, Math,
  data_types, data_filters, models_media, modules_core, utils_media, xrs_core;

type
  { TStringMemoEditor }

  TStringMemoEditor = class(TMemo)
  private
    FGrid: TCustomGrid;
    FCol,FRow:Integer;
  protected
    procedure msgSetValue(var Msg: TGridMessage);   message GM_SETVALUE;
    procedure msgGetValue(var Msg: TGridMessage);   message GM_GETVALUE;
    procedure msgSetGrid(var Msg: TGridMessage);    message GM_SETGRID;
    procedure msgSetBounds(var Msg: TGridMessage);  message GM_SETBOUNDS;
    procedure msgSelectAll(var Msg: TGridMessage);  message GM_SELECTALL;
  end;

  TCustomPanelTab = class;

  { TfrmCustomGrid }

  TfrmCustomGrid = class(TForm)
    cbCategoryFilter: TComboBox;
    cbMapProvider: TComboBox;
    icoHabitatFilter: TImage;
    icoActivityFilter: TImage;
    icoEvidenceFilter: TImage;
    lblCountHabitatFilter: TLabel;
    lblCountActivityFilter: TLabel;
    lblCountEvidenceFilter: TLabel;
    lblHabitatFilter: TLabel;
    lblActivityFilter: TLabel;
    lblEvidenceFilter: TLabel;
    mvMarkerHintPlugin: TMarkerHintPlugin;
    pDetectionChips: TChipsPanel;
    DBG: TXolmisDBGrid;
    dbgRecycle: TDrawGrid;
    gridChild1: TXolmisDBGrid;
    gridChild2: TXolmisDBGrid;
    gridChild3: TXolmisDBGrid;
    gridChild4: TXolmisDBGrid;
    gridChild5: TXolmisDBGrid;
    gridChild6: TXolmisDBGrid;
    gridChild7: TXolmisDBGrid;
    gridImages: TDrawGrid;
    dsLink7: TDataSource;
    dsVideos: TDataSource;
    eSearch: TEdit;
    gridVideos: TDBGrid;
    icoCategoryFilter: TImage;
    iconSearch: TImage;
    icoIsDoubtfulFilter: TImage;
    icoDetectionFilter: TImage;
    iSearch: TImageList;
    iSearchDark: TImageList;
    lblCategoryFilter: TLabel;
    lblCountDetectionFilter: TLabel;
    lblIsDoubtfulFilter: TLabel;
    lblRecycleStatus: TLabel;
    lblProjectBalance: TLabel;
    lblMapStatus: TLabel;
    lblRubricBalance: TLabel;
    lblDetectionFilter: TLabel;
    pHabitatChips: TChipsPanel;
    pActivityChips: TChipsPanel;
    pHabitatFilters: TBCPanel;
    pActivityFilters: TBCPanel;
    pEvidenceChips: TChipsPanel;
    pmcNewOccurrencePoint: TMenuItem;
    pgChild7: TPage;
    pmcAutoSizeColumns: TMenuItem;
    pmpReceiveBands: TMenuItem;
    pCategoryFilter: TBCPanel;
    pmpAddCountriesAndStates: TMenuItem;
    pmpAddMunicipalities: TMenuItem;
    pmcColumnAutoAdjustWidth: TMenuItem;
    MvPluginManager: TMvPluginManager;
    mvLegalNoticePlugin: TLegalNoticePlugin;
    mvMapScalePlugin: TMapScalePlugin;
    cardVideos: TPage;
    pmPrintChild: TPopupMenu;
    pmvAddVideo: TMenuItem;
    pmvVideoInfo: TMenuItem;
    pmvDelVideo: TMenuItem;
    pmvPlayVideo: TMenuItem;
    pmvRefreshVideos: TMenuItem;
    pmVideos: TPopupMenu;
    pIsDoubtfulFilter: TBCPanel;
    pRecycleStatus: TBCPanel;
    pMapStatus: TBCPanel;
    pSearch: TBCPanel;
    pDetectionFilters: TBCPanel;
    pEvidenceFilters: TBCPanel;
    pTitleDetectionFilter: TPanel;
    pTitleHabitatFilter: TPanel;
    pTitleActivityFilter: TPanel;
    pTitleEvidenceFilter: TPanel;
    pVideosToolbar: TBCPanel;
    pmpBandsBalance: TMenuItem;
    pmgBandHistory: TMenuItem;
    pmpBandHistory: TMenuItem;
    pmpTransferBandsTo: TMenuItem;
    pmMore: TPopupMenu;
    qAudiosauthor_id: TLongintField;
    qAudiosauthor_name: TStringField;
    qAudioscoordinate_precision: TStringField;
    qAudiosfile_hash: TStringField;
    qAudiosfile_path: TStringField;
    qAudiosinactivated_by: TStringField;
    qAudiosoriginal_filename: TStringField;
    qDocsauthor_id: TLongintField;
    qDocsfile_hash: TStringField;
    qDocsfile_path: TStringField;
    qDocsinactivated_by: TStringField;
    qDocsoriginal_filename: TStringField;
    qImagesfile_hash: TStringField;
    qImagesfile_path: TStringField;
    qImagesinactivated_by: TStringField;
    qImagesoriginal_filename: TStringField;
    qVideos: TSQLQuery;
    qVideosactive_status: TBooleanField;
    qVideosauthor_id: TLongintField;
    qVideoscamera_model: TStringField;
    qVideoscapture_id: TLongintField;
    qVideoscoordinate_precision: TStringField;
    qVideosdistance: TFloatField;
    qVideosexported_status: TBooleanField;
    qVideosfile_hash: TStringField;
    qVideosfile_path: TStringField;
    qVideosfull_name: TStringField;
    qVideoshabitat: TStringField;
    qVideosinactivated_by: TStringField;
    qVideosindividual_id: TLongintField;
    qVideosinsert_date: TDateTimeField;
    qVideoslatitude: TFloatField;
    qVideoslicense_notes: TStringField;
    qVideoslicense_owner: TStringField;
    qVideoslicense_type: TStringField;
    qVideoslicense_uri: TStringField;
    qVideoslicense_year: TLongintField;
    qVideoslocality_id: TLongintField;
    qVideoslongitude: TFloatField;
    qVideosmarked_status: TBooleanField;
    qVideosnest_id: TLongintField;
    qVideosnest_revision_id: TLongintField;
    qVideosnotes: TMemoField;
    qVideosoriginal_filename: TStringField;
    qVideosrecording_context: TStringField;
    qVideosrecording_date: TDateField;
    qVideosrecording_time: TTimeField;
    qVideossighting_id: TLongintField;
    qVideossubtitle: TMemoField;
    qVideossurvey_id: TLongintField;
    qVideostaxon_id: TLongintField;
    qVideosupdate_date: TDateTimeField;
    qVideosuser_inserted: TLongintField;
    qVideosuser_updated: TLongintField;
    qVideosvideo_id: TLongintField;
    qVideosvideo_type: TStringField;
    rbIsDoubtfulAll: TRadioButton;
    rbIsDoubtfulNo: TRadioButton;
    rbIsDoubtfulYes: TRadioButton;
    sbAddChild: TSpeedButton;
    sbAddVideo: TSpeedButton;
    sbAddFeathersBatch: TSpeedButton;
    sbClearSearch: TColorSpeedButton;
    sbEmptyAddCountries: TSpeedButton;
    sbPrintChild: TSpeedButton;
    sbVideoInfo: TSpeedButton;
    sbDelVideo: TSpeedButton;
    sbEmptyQuickEntry: TSpeedButton;
    sbPlayVideo: TSpeedButton;
    sbQuickEntry: TSpeedButton;
    sbInsertBatch: TSpeedButton;
    sbQuickEntryChild: TSpeedButton;
    sbMoreOptions: TSpeedButton;
    sbEmptyNewRecord: TSpeedButton;
    sbEmptyImport: TSpeedButton;
    sbEmptyClearAll: TSpeedButton;
    sbShowVideos: TSpeedButton;
    Separator21: TMenuItem;
    Separator35: TShapeLineBGRA;
    Separator36: TMenuItem;
    Separator37: TMenuItem;
    Separator38: TMenuItem;
    TimerFind: TTimer;
    TimerUpdate: TTimer;
    TimerOpen: TTimer;
    TimerChildUpdate: TTimer;
    titleVideos: TLabel;
    txtProjectBalance: TLabel;
    pChildRightPanel: TBCPanel;
    dsDocs: TDataSource;
    dsLink6: TDataSource;
    gridDocs: TDBGrid;
    pmdAddDocument: TMenuItem;
    pmdAddLink: TMenuItem;
    pmcNewFeather: TMenuItem;
    pmcNewExpenseFromRubric: TMenuItem;
    pmcNewProjectActivityFromGoal: TMenuItem;
    pmcNewProjectGoal: TMenuItem;
    pmcNewChronogramActivity: TMenuItem;
    pmcNewBudgetItem: TMenuItem;
    pmcNewExpense: TMenuItem;
    pmrRefresh: TMenuItem;
    pmcNewVegetation: TMenuItem;
    pgChild6: TPage;
    pmAddLink: TMenuItem;
    pmAddDocument: TMenuItem;
    pDocsToolbar: TBCPanel;
    pmdAddDoc: TMenuItem;
    pmdDocInfo: TMenuItem;
    pmdDelDoc: TMenuItem;
    pmdOpenDoc: TMenuItem;
    pmdRefreshDocs: TMenuItem;
    pmDocs: TPopupMenu;
    pmAddDocs: TPopupMenu;
    qDocsactive_status: TBooleanField;
    qDocscapture_id: TLongintField;
    qDocsdocument_date: TDateField;
    qDocsdocument_id: TLongintField;
    qDocsdocument_name: TStringField;
    qDocsdocument_time: TTimeField;
    qDocsdocument_type: TStringField;
    qDocsexpedition_id: TLongintField;
    qDocsexported_status: TBooleanField;
    qDocsindividual_id: TLongintField;
    qDocsinsert_date: TDateTimeField;
    qDocslicense_notes: TStringField;
    qDocslicense_owner: TStringField;
    qDocslicense_type: TStringField;
    qDocslicense_uri: TStringField;
    qDocslicense_year: TLongintField;
    qDocsmarked_status: TBooleanField;
    qDocsmethod_id: TLongintField;
    qDocsnest_id: TLongintField;
    qDocsnet_station_id: TLongintField;
    qDocspermit_id: TLongintField;
    qDocsperson_id: TLongintField;
    qDocsproject_id: TLongintField;
    qDocssighting_id: TLongintField;
    qDocsspecimen_id: TLongintField;
    qDocssurvey_id: TLongintField;
    qDocsupdate_date: TDateTimeField;
    qDocsuser_inserted: TLongintField;
    qDocsuser_updated: TLongintField;
    qImagesfeather_id: TLongintField;
    sbAddDoc: TSpeedButton;
    sbClearAllFilters: TSpeedButton;
    sbShowChildSidePanel: TSpeedButton;
    sbDocInfo: TSpeedButton;
    sbDelDoc: TSpeedButton;
    sbOpenDoc: TSpeedButton;
    sbSaveRecord: TBitBtn;
    cbEggShapeFilter: TComboBox;
    cbEggPatternFilter: TComboBox;
    cbEggTextureFilter: TComboBox;
    cbPermitTypeFilter: TComboBox;
    cbNestStatusFilter: TComboBox;
    cbBandTypeFilter: TComboBox;
    cbBandSourceFilter: TComboBox;
    cbCaptureTypeFilter: TComboBox;
    cbCaptureStatusFilter: TComboBox;
    cbNestStageFilter: TComboBox;
    dsAudios: TDataSource;
    gridAudios: TDBGrid;
    dsChart: TDataSource;
    dsImages: TDataSource;
    pAudiosToolbar: TBCPanel;
    pmaAddAudio: TMenuItem;
    pmaDelAudio: TMenuItem;
    pmaAudioInfo: TMenuItem;
    pmAudios: TPopupMenu;
    pmaRefreshAudios: TMenuItem;
    pmaPlayAudio: TMenuItem;
    gridSummary: TDBGrid;
    dsRecycle: TDataSource;
    iButtons: TImageList;
    iButtonsDark: TImageList;
    icoReportedFilter: TImage;
    icoEscapedFilter: TImage;
    icoNeedsReviewFilter: TImage;
    icoRecycleWarning: TImage;
    icoMarkedFilter: TImage;
    iHeadersDark: TImageList;
    iIcons: TImageList;
    iIconsDark: TImageList;
    lblReportedFilter: TLabel;
    lblEscapedFilter: TLabel;
    lblNeedsReviewFilter: TLabel;
    lblRecycleWarning: TLabel;
    dsLink: TDataSource;
    dsLink1: TDataSource;
    dsLink2: TDataSource;
    dsLink3: TDataSource;
    dsLink4: TDataSource;
    dsLink5: TDataSource;
    eNestFilter: TEditButton;
    eIndividualFilter: TEditButton;
    eExpeditionFilter: TEditButton;
    eEggFilter: TEditButton;
    ePlantFilter: TEditButton;
    eSamplingPlotFilter: TEditButton;
    eSurveyFilter: TEditButton;
    ePersonFilter: TEditButton;
    eInstitutionFilter: TEditButton;
    eMethodFilter: TEditButton;
    eProjectFilter: TEditButton;
    icoEggTextureFilter: TImage;
    icoEggShapeFilter: TImage;
    icoReplacedBandFilter: TImage;
    icoPermitTypeFilter: TImage;
    icoNestStatusFilter: TImage;
    icoBandTypeFilter: TImage;
    icoBandSourceFilter: TImage;
    icoCaptureTypeFilter: TImage;
    icoCaptureStatusFilter: TImage;
    icoEggFilter: TImage;
    icoNestStageFilter: TImage;
    icoNidoparasiteFilter: TImage;
    icoHatchedFilter: TImage;
    icoPhilornisFilter: TImage;
    icoRecordInEbirdFilter: TImage;
    icoNestFilter: TImage;
    icoIndividualFilter: TImage;
    icoExpeditionFilter: TImage;
    icoPlantFilter: TImage;
    icoOutOfSampleFilter: TImage;
    icoEggPatternFilter: TImage;
    icoSamplingPlotFilter: TImage;
    icoSurveyFilter: TImage;
    icoPersonFilter: TImage;
    icoInstitutionFilter: TImage;
    icoProjectFilter: TImage;
    iHeaders: TImageList;
    lblEggShapeFilter: TLabel;
    lblReplacedBandFilter: TLabel;
    lblPermitTypeFilter: TLabel;
    lblNestStatusFilter: TLabel;
    lblBandTypeFilter: TLabel;
    lblBandSourceFilter: TLabel;
    lblCaptureTypeFilter: TLabel;
    lblCaptureStatusFilter: TLabel;
    lblEggFilter: TLabel;
    lblNestStageFilter: TLabel;
    lblNidoparasiteFilter: TLabel;
    lblHatchedFilter: TLabel;
    lblEggTextureFilter: TLabel;
    lblPhilornisFilter: TLabel;
    lblRecordInEbirdFilter: TLabel;
    lblEmptyQuery: TLabel;
    lblNestFilter: TLabel;
    lblIndividualFilter: TLabel;
    lblExpeditionFilter: TLabel;
    lblPlantFilter: TLabel;
    lblOutOfSampleFilter: TLabel;
    lblEggPatternFilter: TLabel;
    lblMarkedFilter: TLabel;
    lblSamplingPlotFilter: TLabel;
    lblSurveyFilter: TLabel;
    lblPersonFilter: TLabel;
    lblInstitutionFilter: TLabel;
    lblRecordStatus: TLabel;
    lblChildStatus: TLabel;
    lblProjectFilter: TLabel;
    cardMap: TPage;
    mapGeo: TMapView;
    pMapToolbar: TBCPanel;
    pmiAddImage: TMenuItem;
    pmiImageInfo: TMenuItem;
    pmiViewImage: TMenuItem;
    pmiDelImage: TMenuItem;
    pmiRefreshImages: TMenuItem;
    pmcAllColumnsAutoAdjustWidth: TMenuItem;
    pmcColumnSortAsc: TMenuItem;
    pmcColumnSortDesc: TMenuItem;
    pmcHideColumn: TMenuItem;
    MvBGRADraw: TMvBGRADrawingEngine;
    pmMarkColumns: TPopupMenu;
    pmmMarkAllColumns: TMenuItem;
    pmmUnmarkAllColumns: TMenuItem;
    pMsgSummary: TBCPanel;
    pmmMarkAll: TMenuItem;
    pmmUnmarkAll: TMenuItem;
    pmmInvertMarked: TMenuItem;
    pmcRecordVerifications: TMenuItem;
    pmgRecordVerifications: TMenuItem;
    pmgDefaultRowHeight: TMenuItem;
    pmgIncreaseRowHeight: TMenuItem;
    pmgRowHeight: TMenuItem;
    pmgDecreaseRowHeight: TMenuItem;
    pmgAutoSizeColumns: TMenuItem;
    pmcRecordHistory: TMenuItem;
    pmrRestoreRecord: TMenuItem;
    pmrDelPermanently: TMenuItem;
    pEggShapeFilter: TBCPanel;
    pEggTraitsFilters: TBCPanel;
    pmRecycle: TPopupMenu;
    pmMark: TPopupMenu;
    pmColumn: TPopupMenu;
    pmImages: TPopupMenu;
    pmPrint: TPopupMenu;
    pReportedFilter: TBCPanel;
    pEscapedFilter: TBCPanel;
    pNeedsReviewFilter: TBCPanel;
    pRecycleToolbar: TBCPanel;
    pRecycleWarning: TBCPanel;
    pReplacedBandFilter: TBCPanel;
    pPermitTypeFilter: TBCPanel;
    pNestStatusFilter: TBCPanel;
    pBandTypeFilter: TBCPanel;
    pBandSourceFilter: TBCPanel;
    pCaptureTypeFilter: TBCPanel;
    pCaptureStatusFilter: TBCPanel;
    pFiltersToolbar: TBCPanel;
    pEggFilter: TBCPanel;
    pNestStageFilter: TBCPanel;
    pNidoparasiteFilter: TBCPanel;
    pHatchedFilter: TBCPanel;
    pEggTextureFilter: TBCPanel;
    pPhilornisFilter: TBCPanel;
    pRecordInEbirdFilter: TBCPanel;
    pmcNewNestOwner: TMenuItem;
    pEmptyQuery: TBCPanel;
    pmcDel: TMenuItem;
    pmcEdit: TMenuItem;
    pmcRefresh: TMenuItem;
    pmGridChild: TPopupMenu;
    pNestFilter: TBCPanel;
    pIndividualFilter: TBCPanel;
    pExpeditionFilter: TBCPanel;
    pPlantFilter: TBCPanel;
    pOutOfSampleFilter: TBCPanel;
    pEggPatternFilter: TBCPanel;
    pMarkedFilter: TBCPanel;
    pSamplingPlotFilter: TBCPanel;
    pSurveyFilter: TBCPanel;
    pPersonFilter: TBCPanel;
    pmcNewSurvey: TMenuItem;
    pmcNewCollector: TMenuItem;
    pmgInsert: TMenuItem;
    pmcNewSurveyMember: TMenuItem;
    pmcNewMistnet: TMenuItem;
    pmcNewWeatherLog: TMenuItem;
    pmcNewNestRevision: TMenuItem;
    pmcNewEgg: TMenuItem;
    pmcNewPermanentNet: TMenuItem;
    pmcNewSamplePrep: TMenuItem;
    pmcNewProjectMember: TMenuItem;
    pGrid: TBCPanel;
    cbAgeFilter: TComboBox;
    cbBodyMoltFilter: TComboBox;
    cbFFMoltFilter: TComboBox;
    cbFFWearFilter: TComboBox;
    cbSkullOssificationFilter: TComboBox;
    eCycleCodeFilter: TEditButton;
    eAddChild: TEdit;
    eEndTimeFilter: TTimeEdit;
    eHowAgedFilter: TEditButton;
    eMoltLimitsFilter: TEditButton;
    eStartTimeFilter: TTimeEdit;
    icoAgingFilter: TImage;
    icoSkullOssificationFilter: TImage;
    icoTaxonomyCbroFilter: TImage;
    icoBandSizeFilter12: TImage;
    icoHowAgedFilter: TImage;
    icoEndTimeFilter: TImage;
    icoBandSizeFilter5: TImage;
    icoBandSizeFilter6: TImage;
    icoBandSizeFilter7: TImage;
    icoBandSizeFilter8: TImage;
    icoTaxonomyIocFilter: TImage;
    icoStartTimeFilter: TImage;
    icoMoltFilter: TImage;
    icoSynonymsFilter: TImage;
    icoTaxonomiesFilter: TImage;
    lblAgeFilter: TLabel;
    lblBodyMoltFilter: TLabel;
    lblChildCount1: TLabel;
    lblChildTag1: TLabel;
    lblClementsFilter: TLabel;
    lblCycleCodeFilter: TLabel;
    lblEndTimeFilter: TLabel;
    lblFFMoltFilter: TLabel;
    lblFFWearFilter: TLabel;
    lblHasSynonymsFilter: TLabel;
    lblHowAgedFilter: TLabel;
    lblMoltLimitsFilter: TLabel;
    lblSkullOssificationFilter: TLabel;
    lblStartTimeFilter: TLabel;
    lblSynonymFilter: TLabel;
    lblTaxonomyCbroFilter: TLabel;
    lblTaxonomyIocFilter: TLabel;
    nbChilds: TNotebook;
    pAgeFilter: TBCPanel;
    pBodyMoltFilter: TBCPanel;
    pChildCount1: TBCPanel;
    pChildTag1: TBCPanel;
    pChildsBar: TBCPanel;
    pEndTimeFilter: TBCPanel;
    pFFMoltFilter: TBCPanel;
    pFFWearFilter: TBCPanel;
    pgChild1: TPage;
    pgChild2: TPage;
    pgChild4: TPage;
    pgChild3: TPage;
    pgChild5: TPage;
    pHasSynonymsFilter: TBCPanel;
    pHowAgedFilter: TBCPanel;
    pIsSynonymFilter: TBCPanel;
    pmAddChild: TPopupMenu;
    pmcNewCapture: TMenuItem;
    pmcNewMolt: TMenuItem;
    pmcNewNest: TMenuItem;
    pmcNewSighting: TMenuItem;
    pmcNewSpecimen: TMenuItem;
    pMoltCycleFilter: TBCPanel;
    pMoltLimitsFilter: TBCPanel;
    pInstitutionFilter: TBCPanel;
    pRecordStatus: TBCPanel;
    pChildStatus: TBCPanel;
    pRecordToolbar: TBCPanel;
    pColumnsToolbar: TBCPanel;
    pImagesToolbar: TBCPanel;
    pSkullOssificationFilter: TBCPanel;
    pStartTimeFilter: TBCPanel;
    cbBroodPatchFilter: TComboBox;
    cbCloacalProtuberanceFilter: TComboBox;
    cbSexFilter: TComboBox;
    eHowSexedFilter: TEditButton;
    icoBandSizeFilter2: TImage;
    icoBandSizeFilter3: TImage;
    icoBandSizeFilter4: TImage;
    icoSexFilter: TImage;
    lblBroodPatchFilter: TLabel;
    lblCloacalProtuberanceFilter: TLabel;
    lblHowSexedFilter: TLabel;
    lblSexFilter: TLabel;
    pBroodPatchFilter: TBCPanel;
    pCloacalProtuberanceFilter: TBCPanel;
    pHowSexedFilter: TBCPanel;
    pSexFilter: TBCPanel;
    pSexingFilters: TBCPanel;
    cbBandSizeFilter: TComboBox;
    cbBandStatusFilter: TComboBox;
    cbFatFilter: TComboBox;
    cbMaterialFilter: TComboBox;
    cbNestFateFilter: TComboBox;
    cbNestSupportFilter: TComboBox;
    cbSiteRankFilter: TComboBox;
    clbTaxonRanksFilter: TCheckListBox;
    icoBandSizeFilter: TImage;
    icoBandStatusFilter: TImage;
    icoDateFilter: TImage;
    icoExtinctFilter: TImage;
    icoFatFilter: TImage;
    icoMaterialFilter: TImage;
    icoMethodFilter: TImage;
    icoNestFateFilter: TImage;
    icoNestSupportFilter: TImage;
    icoSiteFilter: TImage;
    icoSiteRankFilter: TImage;
    icoTaxaFilter: TImage;
    icoTaxonRanksFilter: TImage;
    icoWithColorBandsFilter: TImage;
    icoWithRecapturesFilter: TImage;
    lblBandSizeFilter: TLabel;
    lblBandStatusFilter: TLabel;
    lblCountDateFilter: TLabel;
    lblCountSiteFilter: TLabel;
    lblCountTaxonFilter: TLabel;
    lblCountTaxonRanksFilter: TLabel;
    lblDateFilter: TLabel;
    lblExtinctFilter: TLabel;
    lblFatFilter: TLabel;
    lblMaterialFilter: TLabel;
    lblMethodFilter: TLabel;
    lblNestFateFilter: TLabel;
    lblNestSupportFilter: TLabel;
    lblSiteFilter: TLabel;
    lblSiteRankFilter: TLabel;
    lblTaxonFilter: TLabel;
    lblTaxonRanksFilter: TLabel;
    lblWithColorBandsFilter: TLabel;
    lblWithRecapturesFilter: TLabel;
    pBandSizeFilter: TBCPanel;
    pBandStatusFilter: TBCPanel;
    pDateFilter: TPanel;
    pDatesFilters: TBCPanel;
    pExtinctFilter: TBCPanel;
    pFatFilter: TBCPanel;
    pMaterialFilter: TBCPanel;
    pMethodFilter: TBCPanel;
    pNestFateFilter: TBCPanel;
    pNestSupportFilter: TBCPanel;
    pQuickFiltersContent: TBCPanel;
    pChildToolbar: TBCPanel;
    pSiteFilters: TBCPanel;
    pSiteRankFilter: TBCPanel;
    pProjectFilter: TBCPanel;
    pSynonymFilters: TBCPanel;
    pMoltingFilters: TBCPanel;
    pTaxonomiesFilters: TBCPanel;
    pTimeFilters: TBCPanel;
    pAgingFilters: TBCPanel;
    pTaxonFilters: TBCPanel;
    pTaxonomyCbroFilter: TBCPanel;
    pTaxonomyClementsFilter: TBCPanel;
    pTaxonomyIocFilter: TBCPanel;
    pTaxonRanksFilters: TBCPanel;
    pTitleSiteFilter: TPanel;
    bvSpacerFilters: TBevel;
    lineRight: TShapeLineBGRA;
    pSideToolbar: TPanel;
    pChild: TPanel;
    pClient: TPanel;
    pTitleTaxonFilter: TPanel;
    pTitleTaxonRanksFilter: TPanel;
    pWithColorBandsFilter: TBCPanel;
    pWithRecapturesFilter: TBCPanel;
    qAudiosactive_status: TBooleanField;
    qAudiosaudio_id: TLongintField;
    qAudiosaudio_type: TStringField;
    qAudioscloud_cover: TLongintField;
    qAudiosdistance: TFloatField;
    qAudiosexported_status: TBooleanField;
    qAudiosfilter_model: TStringField;
    qAudiosfull_name: TStringField;
    qAudioshabitat: TStringField;
    qAudiosindividual_id: TLongintField;
    qAudiosindividual_name: TStringField;
    qAudiosinsert_date: TDateTimeField;
    qAudioslatitude: TFloatField;
    qAudioslicense_notes: TStringField;
    qAudioslicense_owner: TStringField;
    qAudioslicense_type: TStringField;
    qAudioslicense_uri: TStringField;
    qAudioslicense_year: TLongintField;
    qAudioslocality_id: TLongintField;
    qAudioslocality_name: TStringField;
    qAudioslongitude: TFloatField;
    qAudiosmarked_status: TBooleanField;
    qAudiosmic_model: TStringField;
    qAudiosnotes: TMemoField;
    qAudiosplayback_used: TBooleanField;
    qAudiosprecipitation: TStringField;
    qAudiosrecorder_model: TStringField;
    qAudiosrecording_context: TStringField;
    qAudiosrecording_date: TDateField;
    qAudiosrecording_time: TTimeField;
    qAudiosrelative_humidity: TLongintField;
    qAudiossighting_id: TLongintField;
    qAudiossighting_name: TStringField;
    qAudiosspecimen_id: TLongintField;
    qAudiosspecimen_name: TStringField;
    qAudiossubjects_tally: TLongintField;
    qAudiossubtitle: TMemoField;
    qAudiostaxon_id: TLongintField;
    qAudiostaxon_name: TStringField;
    qAudiostemperature: TFloatField;
    qAudiosupdate_date: TDateTimeField;
    qAudiosuser_inserted: TLongintField;
    qAudiosuser_updated: TLongintField;
    qAudioswind_speed: TLongintField;
    qImagesactive_status: TBooleanField;
    qImagesauthor_id: TLongintField;
    qImagesauthor_name: TStringField;
    qImagescapture_id: TLongintField;
    qImagescapture_name: TStringField;
    qImagescoordinate_precision: TStringField;
    qImagesegg_id: TLongintField;
    qImagesegg_name: TStringField;
    qImagesexported_status: TBooleanField;
    qImagesimage_date: TDateField;
    qImagesimage_id: TLongintField;
    qImagesimage_time: TTimeField;
    qImagesimage_type: TStringField;
    qImagesindividual_id: TLongintField;
    qImagesindividual_name: TStringField;
    qImagesinsert_date: TDateTimeField;
    qImageslatitude: TFloatField;
    qImageslicense_notes: TStringField;
    qImageslicense_owner: TStringField;
    qImageslicense_type: TStringField;
    qImageslicense_uri: TStringField;
    qImageslicense_year: TLongintField;
    qImageslocality_id: TLongintField;
    qImageslocality_name: TStringField;
    qImageslongitude: TFloatField;
    qImagesmarked_status: TBooleanField;
    qImagesnest_id: TLongintField;
    qImagesnest_name: TStringField;
    qImagesnest_revision_id: TLongintField;
    qImagesrevision_name: TStringField;
    qImagessighting_id: TLongintField;
    qImagessighting_name: TStringField;
    qImagesspecimen_id: TLongintField;
    qImagesspecimen_name: TStringField;
    qImagessubtitle: TMemoField;
    qImagessurvey_id: TLongintField;
    qImagessurvey_name: TStringField;
    qImagestaxon_id: TLongintField;
    qImagestaxon_name: TStringField;
    qImagesupdate_date: TDateTimeField;
    qImagesuser_inserted: TLongintField;
    qImagesuser_updated: TLongintField;
    rbReportedAll: TRadioButton;
    rbEscapedAll: TRadioButton;
    rbNeedsReviewAll: TRadioButton;
    rbMarkedAll: TRadioButton;
    rbReportedNo: TRadioButton;
    rbEscapedNo: TRadioButton;
    rbNeedsReviewNo: TRadioButton;
    rbMarkedNo: TRadioButton;
    rbReportedYes: TRadioButton;
    rbEscapedYes: TRadioButton;
    rbNeedsReviewYes: TRadioButton;
    rbReplacedBandAll: TRadioButton;
    rbIsSynonymAll: TRadioButton;
    rbIsSynonymNo: TRadioButton;
    rbIsSynonymYes: TRadioButton;
    rbHasSynonymsAll: TRadioButton;
    rbHasSynonymsNo: TRadioButton;
    rbHasSynonymsYes: TRadioButton;
    rbExtinctAll: TRadioButton;
    rbExtinctNo: TRadioButton;
    rbExtinctYes: TRadioButton;
    rbMarkedYes: TRadioButton;
    rbWithRecapturesAll: TRadioButton;
    rbWithRecapturesNo: TRadioButton;
    rbWithRecapturesYes: TRadioButton;
    rbWithColorBandsAll: TRadioButton;
    rbReplacedBandNo: TRadioButton;
    rbWithColorBandsNo: TRadioButton;
    rbReplacedBandYes: TRadioButton;
    rbNidoparasiteAll: TRadioButton;
    rbHatchedAll: TRadioButton;
    rbPhilornisAll: TRadioButton;
    rbNidoparasiteNo: TRadioButton;
    rbHatchedNo: TRadioButton;
    rbPhilornisNo: TRadioButton;
    rbNidoparasiteYes: TRadioButton;
    rbHatchedYes: TRadioButton;
    rbPhilornisYes: TRadioButton;
    rbRecordInEbirdAll: TRadioButton;
    rbOutOfSampleAll: TRadioButton;
    rbOutOfSampleNo: TRadioButton;
    rbRecordInEbirdYes: TRadioButton;
    rbRecordInEbirdNo: TRadioButton;
    rbOutOfSampleYes: TRadioButton;
    rbWithColorBandsYes: TRadioButton;
    sbAddAudio: TSpeedButton;
    sbChildHistory: TSpeedButton;
    sbClearFilters: TSpeedButton;
    sbDelAudio: TSpeedButton;
    sbAudioInfo: TSpeedButton;
    sbCancelRecord: TBitBtn;
    sbShareMapPoints: TSpeedButton;
    sbDelChild: TSpeedButton;
    sbDelRecord: TSpeedButton;
    sbEditChild: TSpeedButton;
    sbAddNetsBatch: TSpeedButton;
    sbEditRecord: TSpeedButton;
    sbDelPermanently: TSpeedButton;
    sbMarkColumns: TSpeedButton;
    sbRecordHistory: TSpeedButton;
    sbRecordVerifications: TSpeedButton;
    sbChildVerifications: TSpeedButton;
    sbMarkRecords: TSpeedButton;
    sbRefreshChild: TSpeedButton;
    sbRefreshRecords: TSpeedButton;
    sbRestoreRecord: TSpeedButton;
    sbShareRecords: TSpeedButton;
    sbRowHeightDecrease: TSpeedButton;
    sbDelImage: TSpeedButton;
    sbRowHeightDefault: TSpeedButton;
    sbColumnWidthAutoAdjust: TSpeedButton;
    sbColumnHide: TSpeedButton;
    sbMoveColumnDown: TSpeedButton;
    sbMoveColumnUp: TSpeedButton;
    sbImageInfo: TSpeedButton;
    sbShareChild: TSpeedButton;
    sbPrint: TSpeedButton;
    sbShowMap: TSpeedButton;
    sbViewImage: TSpeedButton;
    sbFirstRecord: TSpeedButton;
    sbFirstChild: TSpeedButton;
    sbInsertRecord: TSpeedButton;
    sbRowHeightIncrease: TSpeedButton;
    sbAddImage: TSpeedButton;
    sbLastRecord: TSpeedButton;
    sbLastChild: TSpeedButton;
    sbNextRecord: TSpeedButton;
    sbNextChild: TSpeedButton;
    sbPriorRecord: TSpeedButton;
    sbPriorChild: TSpeedButton;
    sbShowRecord: TSpeedButton;
    sbShowQuickFilters: TSpeedButton;
    sbShowImages: TSpeedButton;
    sbShowAudio: TSpeedButton;
    sbShowDocs: TSpeedButton;
    sbShowColumns: TSpeedButton;
    sbShowRecycle: TSpeedButton;
    sbShowSummary: TSpeedButton;
    sbPlayAudio: TSpeedButton;
    Separator10: TShapeLineBGRA;
    Separator11: TShapeLineBGRA;
    Separator12: TMenuItem;
    Separator13: TMenuItem;
    Separator14: TMenuItem;
    Separator15: TMenuItem;
    Separator16: TShapeLineBGRA;
    Separator17: TMenuItem;
    Separator18: TMenuItem;
    Separator19: TMenuItem;
    Separator20: TShapeLineBGRA;
    Separator22: TMenuItem;
    Separator23: TMenuItem;
    Separator24: TMenuItem;
    Separator25: TMenuItem;
    Separator26: TShapeLineBGRA;
    Separator27: TMenuItem;
    Separator28: TMenuItem;
    Separator29: TMenuItem;
    Separator30: TShapeLineBGRA;
    Separator31: TMenuItem;
    Separator32: TMenuItem;
    Separator33: TMenuItem;
    Separator34: TMenuItem;
    Separator5: TShapeLineBGRA;
    Separator6: TMenuItem;
    Separator7: TShapeLineBGRA;
    Separator8: TShapeLineBGRA;
    Separator9: TShapeLineBGRA;
    SplitChild: TSplitter;
    cardImages: TPage;
    cardAudio: TPage;
    cardDocs: TPage;
    cardSummary: TPage;
    cardColumns: TPage;
    cardRecycle: TPage;
    pmtExpandAll: TMenuItem;
    pmtColapseAll: TMenuItem;
    pmtRefresh: TMenuItem;
    pmtClearSelection: TMenuItem;
    pmgRefresh: TMenuItem;
    pmgEdit: TMenuItem;
    pmgDel: TMenuItem;
    pmgRecordHistory: TMenuItem;
    pmGrid: TPopupMenu;
    pmTree: TPopupMenu;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    cpSide: TNotebook;
    pSide: TPanel;
    cardQuickFilters: TPage;
    cardViewRecord: TPage;
    scrollFilter: TScrollBox;
    gridColumns: TStringGrid;
    gridRecord: TStringGrid;
    qRecycle: TSQLQuery;
    qChart: TSQLQuery;
    qImages: TSQLQuery;
    qAudios: TSQLQuery;
    qDocs: TSQLQuery;
    TimerRecordUpdate: TTimer;
    titleViewRecord: TLabel;
    titleRecycle: TLabel;
    titleColumns: TLabel;
    titleSummary: TLabel;
    titleDocs: TLabel;
    titleAudios: TLabel;
    titleImages: TLabel;
    titleQuickFilters: TLabel;
    titleMap: TLabel;
    tsTaxonomyClements: TToggleSwitch;
    tsTaxonomyIoc: TToggleSwitch;
    tsTaxonomyCbro: TToggleSwitch;
    tvDateFilter: TLazVirtualStringTree;
    tvSiteFilter: TLazVirtualStringTree;
    tvTaxaFilter: TLazVirtualStringTree;
    txtRubricBalance: TLabel;
    procedure cbMapProviderChange(Sender: TObject);
    procedure DBGColEnter(Sender: TObject);
    procedure DBGContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
    procedure DBGDblClick(Sender: TObject);
    procedure DBGDrawColumnCell(Sender: TObject; const Rect: TRect; DataCol: Integer; Column: TColumn;
      State: TGridDrawState);
    procedure DBGEditButtonClick(Sender: TObject);
    procedure DBGEditingDone(Sender: TObject);
    procedure DBGKeyPress(Sender: TObject; var Key: char);
    procedure DBGMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure DBGMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure DBGMouseUp
      (Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer
      );
    procedure DBGMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint;
      var Handled: Boolean);
    procedure DBGPrepareCanvas(sender: TObject; DataCol: Integer; Column: TColumn;
      AState: TGridDrawState);
    procedure dbgRecycleDrawCell(Sender: TObject; aCol, aRow: Integer; aRect: TRect; aState: TGridDrawState);
    procedure dbgRecycleSelectCell(Sender: TObject; aCol, aRow: Integer; var CanSelect: Boolean);
    procedure DBGSelectEditor(Sender: TObject; Column: TColumn; var Editor: TWinControl);
    procedure dsAudiosDataChange(Sender: TObject; Field: TField);
    procedure dsAudiosStateChange(Sender: TObject);
    procedure dsDocsDataChange(Sender: TObject; Field: TField);
    procedure dsDocsStateChange(Sender: TObject);
    procedure dsImagesDataChange(Sender: TObject; Field: TField);
    procedure dsImagesStateChange(Sender: TObject);
    procedure dsLink1DataChange(Sender: TObject; Field: TField);
    procedure dsLink1StateChange(Sender: TObject);
    procedure dsLink2DataChange(Sender: TObject; Field: TField);
    procedure dsLink2StateChange(Sender: TObject);
    procedure dsLink3DataChange(Sender: TObject; Field: TField);
    procedure dsLink3StateChange(Sender: TObject);
    procedure dsLink4DataChange(Sender: TObject; Field: TField);
    procedure dsLink4StateChange(Sender: TObject);
    procedure dsLink5DataChange(Sender: TObject; Field: TField);
    procedure dsLink5StateChange(Sender: TObject);
    procedure dsLink6DataChange(Sender: TObject; Field: TField);
    procedure dsLink6StateChange(Sender: TObject);
    procedure dsLink7DataChange(Sender: TObject; Field: TField);
    procedure dsLink7StateChange(Sender: TObject);
    procedure dsLinkDataChange(Sender: TObject; Field: TField);
    procedure dsLinkStateChange(Sender: TObject);
    procedure dsRecycleStateChange(Sender: TObject);
    procedure dsVideosDataChange(Sender: TObject; Field: TField);
    procedure dsVideosStateChange(Sender: TObject);
    procedure eAddChildClick(Sender: TObject);
    procedure eAddChildKeyPress(Sender: TObject; var Key: char);
    procedure eCycleCodeFilterButtonClick(Sender: TObject);
    procedure eCycleCodeFilterKeyPress(Sender: TObject; var Key: char);
    procedure eEggFilterButtonClick(Sender: TObject);
    procedure eEggFilterKeyPress(Sender: TObject; var Key: char);
    procedure eExpeditionFilterButtonClick(Sender: TObject);
    procedure eExpeditionFilterKeyPress(Sender: TObject; var Key: char);
    procedure eHowAgedFilterButtonClick(Sender: TObject);
    procedure eHowAgedFilterKeyPress(Sender: TObject; var Key: char);
    procedure eHowSexedFilterButtonClick(Sender: TObject);
    procedure eHowSexedFilterKeyPress(Sender: TObject; var Key: char);
    procedure eIndividualFilterButtonClick(Sender: TObject);
    procedure eIndividualFilterKeyPress(Sender: TObject; var Key: char);
    procedure eInstitutionFilterButtonClick(Sender: TObject);
    procedure eInstitutionFilterKeyPress(Sender: TObject; var Key: char);
    procedure eMethodFilterButtonClick(Sender: TObject);
    procedure eMethodFilterKeyPress(Sender: TObject; var Key: char);
    procedure eMoltLimitsFilterButtonClick(Sender: TObject);
    procedure eMoltLimitsFilterKeyPress(Sender: TObject; var Key: char);
    procedure eNestFilterButtonClick(Sender: TObject);
    procedure eNestFilterKeyPress(Sender: TObject; var Key: char);
    procedure ePersonFilterButtonClick(Sender: TObject);
    procedure ePersonFilterKeyPress(Sender: TObject; var Key: char);
    procedure ePlantFilterButtonClick(Sender: TObject);
    procedure ePlantFilterKeyPress(Sender: TObject; var Key: char);
    procedure eProjectFilterButtonClick(Sender: TObject);
    procedure eProjectFilterKeyPress(Sender: TObject; var Key: char);
    procedure eSamplingPlotFilterButtonClick(Sender: TObject);
    procedure eSamplingPlotFilterKeyPress(Sender: TObject; var Key: char);
    procedure eSearchChange(Sender: TObject);
    procedure eSearchEnter(Sender: TObject);
    procedure eSearchExit(Sender: TObject);
    procedure eSurveyFilterButtonClick(Sender: TObject);
    procedure eSurveyFilterKeyPress(Sender: TObject; var Key: char);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormDropFiles(Sender: TObject; const FileNames: array of string);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormResize(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure gridAudiosDblClick(Sender: TObject);
    procedure gridChild1ContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
    procedure gridChild1DblClick(Sender: TObject);
    procedure gridColumnsCheckboxToggled(Sender: TObject; aCol, aRow: Integer; aState: TCheckboxState);
    procedure gridColumnsColRowMoved(Sender: TObject; IsColumn: Boolean; sIndex, tIndex: Integer);
    procedure gridDocsDblClick(Sender: TObject);
    procedure gridDocsDrawColumnCell(Sender: TObject; const Rect: TRect; DataCol: Integer; Column: TColumn;
      State: TGridDrawState);
    procedure gridImagesDblClick(Sender: TObject);
    procedure gridImagesDrawCell(Sender: TObject; aCol, aRow: Integer; aRect: TRect; aState: TGridDrawState);
    procedure gridImagesSelectCell(Sender: TObject; aCol, aRow: Integer; var CanSelect: Boolean);
    procedure gridRecordDrawCell(Sender: TObject; aCol, aRow: Integer; aRect: TRect; aState: TGridDrawState);
    procedure gridRecordPrepareCanvas(Sender: TObject; aCol, aRow: Integer; aState: TGridDrawState);
    procedure gridVideosDblClick(Sender: TObject);
    procedure iHeadersGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
      var AResultWidth: Integer);
    procedure iIconsGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer; var AResultWidth: Integer);
    procedure mapGeoCenterMove(Sender: TObject);
    procedure mapGeoDrawGpsPoint(Sender: TObject; ADrawer: TMvCustomDrawingEngine; APoint: TGpsPoint);
    procedure mvMarkerHintPluginCreateHintWindow(AMapView: TMapView; out AHintWindow: THintWindow);
    procedure pActivityChipsChipClick(Sender: TObject; AChip: TChip);
    procedure pClientResize(Sender: TObject);
    procedure pDetectionChipsChipClick(Sender: TObject; AChip: TChip);
    procedure pEvidenceChipsChipClick(Sender: TObject; AChip: TChip);
    procedure pHabitatChipsChipClick(Sender: TObject; AChip: TChip);
    procedure pmAddDocumentClick(Sender: TObject);
    procedure pmAddLinkClick(Sender: TObject);
    procedure pmaRefreshAudiosClick(Sender: TObject);
    procedure pmcAutoSizeColumnsClick(Sender: TObject);
    procedure pmcColumnAutoAdjustWidthClick(Sender: TObject);
    procedure pmcColumnSortAscClick(Sender: TObject);
    procedure pmcColumnSortDescClick(Sender: TObject);
    procedure pmcHideColumnClick(Sender: TObject);
    procedure pmcNewBudgetItemClick(Sender: TObject);
    procedure pmcNewCaptureClick(Sender: TObject);
    procedure pmcNewChronogramActivityClick(Sender: TObject);
    procedure pmcNewCollectorClick(Sender: TObject);
    procedure pmcNewEggClick(Sender: TObject);
    procedure pmcNewExpenseClick(Sender: TObject);
    procedure pmcNewExpenseFromRubricClick(Sender: TObject);
    procedure pmcNewFeatherClick(Sender: TObject);
    procedure pmcNewMistnetClick(Sender: TObject);
    procedure pmcNewNestClick(Sender: TObject);
    procedure pmcNewNestOwnerClick(Sender: TObject);
    procedure pmcNewNestRevisionClick(Sender: TObject);
    procedure pmcNewOccurrencePointClick(Sender: TObject);
    procedure pmcNewPermanentNetClick(Sender: TObject);
    procedure pmcNewProjectActivityFromGoalClick(Sender: TObject);
    procedure pmcNewProjectGoalClick(Sender: TObject);
    procedure pmcNewProjectMemberClick(Sender: TObject);
    procedure pmcNewSamplePrepClick(Sender: TObject);
    procedure pmcNewSightingClick(Sender: TObject);
    procedure pmcNewSpecimenClick(Sender: TObject);
    procedure pmcNewSurveyClick(Sender: TObject);
    procedure pmcNewSurveyMemberClick(Sender: TObject);
    procedure pmcNewVegetationClick(Sender: TObject);
    procedure pmcNewWeatherLogClick(Sender: TObject);
    procedure pmdRefreshDocsClick(Sender: TObject);
    procedure pmGridChildPopup(Sender: TObject);
    procedure pmiRefreshImagesClick(Sender: TObject);
    procedure pmmInvertMarkedClick(Sender: TObject);
    procedure pmmMarkAllClick(Sender: TObject);
    procedure pmmMarkAllColumnsClick(Sender: TObject);
    procedure pmmUnmarkAllClick(Sender: TObject);
    procedure pmmUnmarkAllColumnsClick(Sender: TObject);
    procedure pmpAddCountriesAndStatesClick(Sender: TObject);
    procedure pmpAddMunicipalitiesClick(Sender: TObject);
    procedure pmpBandHistoryClick(Sender: TObject);
    procedure pmpBandsBalanceClick(Sender: TObject);
    procedure pmpReceiveBandsClick(Sender: TObject);
    procedure pmPrintBandsByCarrierClick(Sender: TObject);
    procedure pmPrintBandsByStatusClick(Sender: TObject);
    procedure pmPrintBandsClick(Sender: TObject);
    procedure pmPrintBandsWithHistoryClick(Sender: TObject);
    procedure pmPrintExpeditionsClick(Sender: TObject);
    procedure pmPrintGazetteerClick(Sender: TObject);
    procedure pmPrintInstitutionsClick(Sender: TObject);
    procedure pmPrintMethodsClick(Sender: TObject);
    procedure pmPrintPermitsByExpirationClick(Sender: TObject);
    procedure pmPrintPermitsByProjectClick(Sender: TObject);
    procedure pmPrintPermitsClick(Sender: TObject);
    procedure pmPrintProjectsClick(Sender: TObject);
    procedure pmPrintResearchersClick(Sender: TObject);
    procedure pmPrintSamplingPlotsByLocalityClick(Sender: TObject);
    procedure pmPrintSamplingPlotsClick(Sender: TObject);
    procedure pmPrintSightingsByObserverClick(Sender: TObject);
    procedure pmPrintSightingsClick(Sender: TObject);
    procedure pmPrintSpecimensClick(Sender: TObject);
    procedure pmPrintSurveysClick(Sender: TObject);
    procedure pmpTransferBandsToClick(Sender: TObject);
    procedure pmrRefreshClick(Sender: TObject);
    procedure pmtClearSelectionClick(Sender: TObject);
    procedure pmtColapseAllClick(Sender: TObject);
    procedure pmtExpandAllClick(Sender: TObject);
    procedure pmtRefreshClick(Sender: TObject);
    procedure pmvRefreshVideosClick(Sender: TObject);
    procedure qAudiosaudio_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
    procedure qAudiosaudio_typeSetText(Sender: TField; const aText: string);
    procedure qAudiosBeforePost(DataSet: TDataSet);
    procedure qAudiosprecipitationGetText(Sender: TField; var aText: string; DisplayText: Boolean);
    procedure qAudiosprecipitationSetText(Sender: TField; const aText: string);
    procedure qDocsBeforePost(DataSet: TDataSet);
    procedure qDocsdocument_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
    procedure qDocsdocument_typeSetText(Sender: TField; const aText: string);
    procedure qImagesBeforePost(DataSet: TDataSet);
    procedure qImagesimage_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
    procedure qImagesimage_typeSetText(Sender: TField; const aText: string);
    procedure qVideosBeforePost(DataSet: TDataSet);
    procedure sbAddAudioClick(Sender: TObject);
    procedure sbAddChildClick(Sender: TObject);
    procedure sbAddDocClick(Sender: TObject);
    procedure sbAddFeathersBatchClick(Sender: TObject);
    procedure sbAddImageClick(Sender: TObject);
    procedure sbAddNetsBatchClick(Sender: TObject);
    procedure sbAddVideoClick(Sender: TObject);
    procedure sbAudioInfoClick(Sender: TObject);
    procedure sbCancelRecordClick(Sender: TObject);
    procedure sbChildVerificationsClick(Sender: TObject);
    procedure sbClearFiltersClick(Sender: TObject);
    procedure sbClearSearchClick(Sender: TObject);
    procedure sbColumnHideClick(Sender: TObject);
    procedure sbColumnWidthAutoAdjustClick(Sender: TObject);
    procedure sbDelAudioClick(Sender: TObject);
    procedure sbDelChildClick(Sender: TObject);
    procedure sbDelDocClick(Sender: TObject);
    procedure sbDelImageClick(Sender: TObject);
    procedure sbDelPermanentlyClick(Sender: TObject);
    procedure sbDelRecordClick(Sender: TObject);
    procedure sbDelVideoClick(Sender: TObject);
    procedure sbDocInfoClick(Sender: TObject);
    procedure sbEditChildClick(Sender: TObject);
    procedure sbEditRecordClick(Sender: TObject);
    procedure sbEmptyClearAllClick(Sender: TObject);
    procedure sbFirstChildClick(Sender: TObject);
    procedure sbFirstRecordClick(Sender: TObject);
    procedure sbImageInfoClick(Sender: TObject);
    procedure sbInsertBatchClick(Sender: TObject);
    procedure sbInsertRecordClick(Sender: TObject);
    procedure sbLastChildClick(Sender: TObject);
    procedure sbLastRecordClick(Sender: TObject);
    procedure sbMarkColumnsClick(Sender: TObject);
    procedure sbMarkRecordsClick(Sender: TObject);
    procedure sbMoreOptionsClick(Sender: TObject);
    procedure sbMoveColumnDownClick(Sender: TObject);
    procedure sbMoveColumnUpClick(Sender: TObject);
    procedure sbNextChildClick(Sender: TObject);
    procedure sbNextRecordClick(Sender: TObject);
    procedure sbOpenDocClick(Sender: TObject);
    procedure sbPlayAudioClick(Sender: TObject);
    procedure sbPlayVideoClick(Sender: TObject);
    procedure sbPrintChildClick(Sender: TObject);
    procedure sbPrintClick(Sender: TObject);
    procedure sbPriorChildClick(Sender: TObject);
    procedure sbPriorRecordClick(Sender: TObject);
    procedure sbQuickEntryChildClick(Sender: TObject);
    procedure sbQuickEntryClick(Sender: TObject);
    procedure sbRecordHistoryClick(Sender: TObject);
    procedure sbChildHistoryClick(Sender: TObject);
    procedure sbRecordVerificationsClick(Sender: TObject);
    procedure sbRefreshChildClick(Sender: TObject);
    procedure sbRefreshRecordsClick(Sender: TObject);
    procedure sbRestoreRecordClick(Sender: TObject);
    procedure sbRowHeightDecreaseClick(Sender: TObject);
    procedure sbRowHeightDefaultClick(Sender: TObject);
    procedure sbRowHeightIncreaseClick(Sender: TObject);
    procedure sbSaveRecordClick(Sender: TObject);
    procedure sbShareChildClick(Sender: TObject);
    procedure sbShareMapPointsClick(Sender: TObject);
    procedure sbShareRecordsClick(Sender: TObject);
    procedure sbShowChildSidePanelClick(Sender: TObject);
    procedure sbShowRecordClick(Sender: TObject);
    procedure sbVideoInfoClick(Sender: TObject);
    procedure sbViewImageClick(Sender: TObject);
    procedure SetFilters(Sender: TObject);
    procedure SplitChildMoved(Sender: TObject);
    procedure SplitRightMoved(Sender: TObject);
    procedure TimerChildUpdateTimer(Sender: TObject);
    procedure TimerFindTimer(Sender: TObject);
    procedure TimerOpenTimer(Sender: TObject);
    procedure TimerRecordUpdateTimer(Sender: TObject);
    procedure TimerUpdateTimer(Sender: TObject);
    procedure tvDateFilterChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure tvDateFilterChecking(Sender: TBaseVirtualTree; Node: PVirtualNode; var NewState: TCheckState;
      var Allowed: Boolean);
    procedure tvDateFilterFreeNode(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure tvDateFilterGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure tvDateFilterInitNode(Sender: TBaseVirtualTree; ParentNode, Node: PVirtualNode;
      var InitialStates: TVirtualNodeInitStates);
    procedure tvSiteFilterChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure tvSiteFilterChecking(Sender: TBaseVirtualTree; Node: PVirtualNode; var NewState: TCheckState;
      var Allowed: Boolean);
    procedure tvSiteFilterFreeNode(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure tvSiteFilterGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode; Kind: TVTImageKind;
      Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
    procedure tvSiteFilterGetText(Sender: TBaseVirtualTree; Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType; var CellText: String);
    procedure tvSiteFilterInitNode(Sender: TBaseVirtualTree; ParentNode, Node: PVirtualNode;
      var InitialStates: TVirtualNodeInitStates);
    procedure tvTaxaFilterChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure tvTaxaFilterChecking(Sender: TBaseVirtualTree; Node: PVirtualNode; var NewState: TCheckState;
      var Allowed: Boolean);
    procedure tvTaxaFilterFreeNode(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure tvTaxaFilterGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
    procedure tvTaxaFilterGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure tvTaxaFilterInitNode(Sender: TBaseVirtualTree; ParentNode, Node: PVirtualNode;
      var InitialStates: TVirtualNodeInitStates);
    procedure tvTaxaFilterPaintText(Sender: TBaseVirtualTree; const TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType);
  private
    FModule: TModuleController;
    FReportRenderers: TObjectList;
    FReportPageSize: TXRSPageSize;
    FReportPageOrientation: TXRSOrientation;
    FReportColorTheme: TXolmisReportTheme;
    FTableType, FChildTable: TTableType;
    FSearch: TCustomSearch;
    isFiltered: Boolean;
    FSidePanel, oldSidePanel, oldAutoSizeCols: Boolean;
    FSideIndex, oldSideIndex: Integer;
    FSearchString, oldSearchString: String;
    FPersonKeyFilter, FInstitutionKeyFilter, FSurveyKeyFilter, FMethodKeyFilter: Integer;
    FProjectKeyFilter, FNestKeyFilter, FIndividualKeyFilter, FExpeditionKeyFilter: Integer;
    FPlantKeyFilter, FSamplingPlotKeyFilter, FEggKeyFilter: Integer;
    FCanToggle: Boolean;
    FIsResizing: Boolean;
    FIsMoving: Boolean;
    FStartX: Integer;
    FStartY: Integer;
    FStartCol: Integer;
    FStartRow: Integer;
    FSidePanelFactor: Double;
    FChildPanelFactor: Double;
    FDragging: Boolean;
    FImageList: TAttachedImageList;
    FRecycleList: TRecycleList;
    FChildOpened: array[0..6] of Boolean;
    FClosedCountMasterId: Integer;
    // Exact total of the master query (-1 = unknown); needed because only 300 records are loaded at a time
    FMasterTotal: Integer;
    FFiltersPanelOpened, FFiltersDirty: Boolean;
    FThumbManager: TThumbnailManager;
    cellMemo: TMemo;

    panelTabs: specialize TFPGList<TCustomPanelTab>;
    procedure CreatePanelTabs;
    procedure CreateModules;

    procedure AddAudio(aFileName: String; aAttachment: TMediaAttachment);
    procedure AddDocument(aFileName: String; aAttachment: TMediaAttachment);
    procedure AddGridColumns(aTable: TTableType; aGrid: TDBGrid);
    procedure AddLink(aUrl: String; aAttachment: TMediaAttachment);
    procedure AddOrEditChild(const aTableType: TTableType; const isNew: Boolean);
    procedure AddSortedField(aFieldName: String; aDirection: TSortDirection; aCollation: String = '';
      aUseTablePrefix: Boolean = False);
    procedure AddVideo(aFileName: String; aAttachment: TMediaAttachment);

    procedure ApplyDarkMode;
    function AttachMediaDlg(aTableType: TTableType; aMediaType: TAttachMediaTypes = []): TMediaAttachment;
    procedure CellKeyPress(Sender: TObject; var Key: Char);

    procedure ClearSearch;

    procedure DrawJsonTags(ACanvas: TCanvas; const ARect: TRect; const JsonText: String; Selected: Boolean);

    function GetChildDataSet: TDataSet;

    procedure GetColumns;

    procedure GetFilters;

    procedure HandleChildDataChange(PageIndex: Integer);

    procedure LoadColumnsConfig;
    procedure LoadColumnsConfigGrid;
    procedure LoadRecordColumns;
    procedure LoadRecordRow;
    procedure LoadImagesMetadataFromDB;
    procedure LoadRecycleMetadataFromDB;

    procedure EnsureFiltersLoaded;
    procedure EnsureRecycleLoaded;
    procedure EnsureSidePanelLoaded;

    procedure OnAutoAdjustColumnsChanged;
    procedure OnDatesFilterChanged;
    procedure OnDefaultRowHeightChanged;
    procedure OnGazetteerFilterChanged;
    procedure OnMapLoaded(Sender: TObject);
    procedure OnMapLoading(const TileId: TTileId);
    procedure OnMethodCategoryFilterChanged;
    procedure OnThumbnailReadyEvent(Sender: TObject; const AMediaHash: string; const ABitmap: TBitmap);

    procedure OpenAsync;
    procedure OpenChild(aIndex: Integer);

    procedure QuickAddChild(aInitialValue: String = '');

    procedure RefreshAutoSizeColumns;
    procedure RefreshMap;
    procedure RefreshMapSurvey;

    procedure SaveColumnsConfig;

    procedure SetGridColumns(aGrid: TDBGrid);
    procedure SetXRSPrintMenu(aPopupMenu: TPopupMenu);
    procedure XRSReportMenuItemClick(Sender: TObject);
    procedure XRSReportProgress(Sender: TObject; const AMessage: string; APercent: Integer);

    procedure SetModule;

    procedure SetAudios;
    procedure SetDocs;
    procedure SetImages;
    procedure SetRecycle;
    procedure SetSidePanel(aValue: Boolean);
    procedure SetSideIndex(aValue: Integer);
    procedure SetSearchString(aValue: String);
    procedure SetVideos;

    function Search(aValue: String): Boolean;
    function GetPermissionForTableAction(const ATable: TTableType; const AAction: String): String;
    function HasTablePermission(const ATable: TTableType; const AAction: String): Boolean;
    function CanInsertTable(const ATable: TTableType): Boolean;
    function CanEditTable(const ATable: TTableType): Boolean;
    function CanDeleteTable(const ATable: TTableType): Boolean;
    function CanExportTable(const ATable: TTableType): Boolean;
    function CanPrintTable(const ATable: TTableType): Boolean;

    procedure Summary;

    procedure UpdateAutoSizeColumns;
    procedure UpdateButtons(aDataSet: TDataSet);
    procedure UpdateChildBar;
    procedure UpdateChildButtons(aDataSet: TDataSet);
    procedure UpdateChildCount(aPageIndex: Integer = -1);
    procedure UpdateMasterCountLabel;
    procedure UpdateClosedChildCounts(aForce: Boolean = False);
    procedure UpdateChildRightPanel;
    procedure UpdateChildStatus(aRecordCount: Integer);
    procedure UpdateGridTitles(aGrid: TDBGrid; aSearch: TCustomSearch);
    procedure UpdateImageButtons(aDataSet: TDataSet);
    procedure UpdateAudioButtons(aDataSet: TDataSet);
    procedure UpdateVideoButtons(aDataSet: TDataSet);
    procedure UpdateDocButtons(aDataSet: TDataSet);
    procedure UpdateRecycleButtons(aDataset: TDataSet);
    procedure UpdateRowHeights;

    procedure UpdateFilterPanels;

    function ValidateMediaFile(const AFilePath: String): TModalResult;
  public
    property TableType: TTableType read FTableType write FTableType;
    property ChildTable: TTableType read FChildTable write FChildTable;

    property SearchConfig: TCustomSearch read FSearch write FSearch;
    property SearchString: String read FSearchString write SetSearchString;
    property ShowSidePanel: Boolean read FSidePanel write SetSidePanel;
    property SidePanelIndex: Integer read FSideIndex write SetSideIndex;

    property PersonIdFilter: Integer read FPersonKeyFilter write FPersonKeyFilter;
    property InstitutionIdFilter: Integer read FInstitutionKeyFilter write FInstitutionKeyFilter;
    property SurveyIdFilter: Integer read FSurveyKeyFilter write FSurveyKeyFilter;
    property MethodIdFilter: Integer read FMethodKeyFilter write FMethodKeyFilter;
    property ProjectIdFilter: Integer read FProjectKeyFilter write FProjectKeyFilter;
    property NestIdFilter: Integer read FNestKeyFilter write FNestKeyFilter;
    property IndividualIdFilter: Integer read FIndividualKeyFilter write FIndividualKeyFilter;
    property ExpeditionIdFilter: Integer read FExpeditionKeyFilter write FExpeditionKeyFilter;
    property SupportPlantIdFilter: Integer read FPlantKeyFilter write FPlantKeyFilter;
    property SamplingPlotIdFilter: Integer read FSamplingPlotKeyFilter write FSamplingPlotKeyFilter;
    property EggIdFilter: Integer read FEggKeyFilter write FEggKeyFilter;
  end;

  { TCustomPanelTab }

  TCustomPanelTab = class(TBCPanel)
  private
    FTitleLabel: TLabel;
    FCounterBadge: TBCPanel;
    FCounterLabel: TLabel;
    FPageIndex: Integer;
    FIsActive: Boolean;
    FParentForm: TfrmCustomGrid;
    procedure TabClick(Sender: TObject);
    procedure TabMouseEnter(Sender: TObject);
    procedure TabMouseLeave(Sender: TObject);
    procedure SetActive(Value: Boolean);
  public
    constructor Create(AOwner: TComponent; AParentForm: TfrmCustomGrid; ATitle: string; ACount: Integer; APageIndex: Integer); reintroduce;
    procedure UpdateCounter(ACount: Integer);
    property PageIndex: Integer read FPageIndex write FPageIndex;
    property IsActive: Boolean read FIsActive write SetActive;
  end;

var
  frmCustomGrid: TfrmCustomGrid;

implementation

uses
  utils_locale, utils_global, utils_system, utils_themes, utils_editdialogs, utils_dialogs, utils_math,
  utils_finddialogs, utils_print, utils_gis, utils_taxonomy, utils_validations, utils_web, utils_conversions,
  data_management, data_getvalue, data_columns, data_setparam, data_consts, data_count,
  models_access_control, models_taxonomy, models_users, models_record_types,
  modules_bands, modules_birds, modules_botany, modules_breeding, modules_gazetteer, modules_institutions,
  modules_methods, modules_people, modules_permits, modules_projects, modules_sampling, modules_sampling_plots,
  modules_sightings, modules_specimens, modules_pois,
  udlg_loading, udlg_progress, udlg_exportpreview, udlg_bandsbalance, ucfg_report,
  xrs_renderer, xrs_simplelist,
  {$IFDEF DEBUG}utils_debug,{$ENDIF} uDarkStyleParams,
  udm_main, udm_grid, udm_individuals, udm_breeding, udm_sampling, udm_reports,
  ufrm_main, ufrm_quickentry, udlg_selectrecord, udlg_bandhistory, udlg_gazetteerautofill, udlg_attachmedia,
  ubatch_neteffort, ubatch_feathers, ubatch_bands, ubatch_bandstransfer, ubatch_bandsreceive;

{$R *.lfm}

type
  TXRSReportMenuItem = class(TMenuItem)
  public
    ReportClass: TXolmisReportClass;
    Controller: TBaseController;
  end;

{ Cheap record count for enabling navigation buttons: it avoids a SELECT COUNT(*) on every record change.
  When a full packet was loaded there may be more records, so a large value is returned. }
function NavigationRecordCount(aDataSet: TDataSet): Integer;
begin
  Result := aDataSet.RecordCount;
  if (aDataSet is TSQLQuery) and (TSQLQuery(aDataSet).PacketRecords > 0) and
    (Result >= TSQLQuery(aDataSet).PacketRecords) then
    Result := High(Integer);
end;

function ReplaceTrailingOrderBy(const ASQL: String; const AOrderBy: String): String;
var
  RegEx: TRegExpr;
begin
  Result := TrimRight(ASQL);

  RegEx := TRegExpr.Create;
  try
    RegEx.ModifierI := True;
    RegEx.Expression := '\s+ORDER\s+BY\s+[\s\S]*$';
    if RegEx.Exec(Result) then
      Result := TrimRight(Copy(Result, 1, RegEx.MatchPos[0] - 1));
  finally
    FreeAndNil(RegEx);
  end;

  Result := Result + LineEnding + 'ORDER BY ' + AOrderBy;
end;

{ TStringMemoEditor }

procedure TStringMemoEditor.msgGetValue(var Msg: TGridMessage);
begin
  Msg.Value := Self.Text;
end;

procedure TStringMemoEditor.msgSelectAll(var Msg: TGridMessage);
begin
  SelectAll;
end;

procedure TStringMemoEditor.msgSetBounds(var Msg: TGridMessage);
var
  R: TRect;
begin
  {$IFNDEF DEBUG}
  TStringGrid(Msg.Grid).RowHeights[Msg.Row] := 52;
  {$ENDIF}
  R := Msg.CellRect;
  R.Height := 52;
  BoundsRect := R;
end;

procedure TStringMemoEditor.msgSetGrid(var Msg: TGridMessage);
begin
  FGrid := Msg.Grid;
  Msg.Options := EO_SELECTALL or EO_HOOKKEYDOWN or EO_HOOKKEYPRESS or EO_HOOKKEYUP;
end;

procedure TStringMemoEditor.msgSetValue(var Msg: TGridMessage);
begin
  Self.Text := Msg.Value;
end;

{ TCustomPanelTab }

constructor TCustomPanelTab.Create
  (AOwner: TComponent; AParentForm: TfrmCustomGrid; ATitle: string; ACount: Integer; APageIndex: Integer);
var
  Panel: TBCPanel;
  LeftBorder: Integer;
begin
  inherited Create(AOwner);

  FPageIndex := APageIndex;
  FIsActive := False;
  FParentForm := AParentForm;
  Panel := Owner as TBCPanel;
  LeftBorder := Panel.Width + (Panel.ComponentCount + 10);

  // BCPanel setting
  Self.Parent := TWinControl(AOwner);
  Self.Height := 50;
  Self.Width := 150;
  Self.Left := LeftBorder;
  Self.Align := alLeft;
  Self.BevelOuter := bvNone;
  Self.BevelInner := bvNone;
  Self.BorderBCStyle := bpsBorder;
  Self.Caption := '';
  Self.Rounding.RoundX := 4;
  Self.Rounding.RoundY := 4;
  Self.ChildSizing.HorizontalSpacing := 8;
  Self.ChildSizing.LeftRightSpacing := 16;
  Self.ChildSizing.TopBottomSpacing := 8;
  Self.OnClick := @TabClick;
  Self.OnMouseEnter := @TabMouseEnter;
  Self.OnMouseLeave := @TabMouseLeave;
  Self.Border.Style := bboSolid;
  if IsDarkModeEnabled then
  begin
    Self.Background.Color := ActiveTheme.Background.CardSecondary; // clCardBGSecondaryDark;
    Self.Border.Color := ActiveTheme.Border.Default; // clSolidBGTertiaryDark;
    Self.Color := ActiveTheme.Background.CardDefault; // clCardBGDefaultDark;
  end
  else
  begin
    Self.Border.Color := ActiveTheme.Border.Default; // $00D1D1D1;
    Self.Background.Color := ActiveTheme.Background.CardSecondary; // $00FAFAFA;
    Self.Color := ActiveTheme.Background.SolidBase; // $00F3F3F3;
  end;

  // Title label
  FTitleLabel := TLabel.Create(Self);
  FTitleLabel.Parent := Self;
  FTitleLabel.Caption := ATitle;
  FTitleLabel.Top := 5;
  FTitleLabel.Left := 5;
  //if IsDarkModeEnabled then
  //begin
  //  FTitleLabel.Font.Color := $00C75F5B;
  //end
  //else
  //begin
  //  FTitleLabel.Font.Color := clDefault;
  //end;
  FTitleLabel.AnchorVerticalCenterTo(Self);
  FTitleLabel.AnchorSide[akLeft].Side := asrLeft;
  FTitleLabel.AnchorSide[akLeft].Control := Self;
  FTitleLabel.OnClick := @TabClick;
  FTitleLabel.OnMouseEnter := @TabMouseEnter;
  FTitleLabel.OnMouseLeave := @TabMouseLeave;

  // Counter badge
  FCounterBadge := TBCPanel.Create(Self);
  FCounterBadge.Parent := Self;
  FCounterBadge.Height := 18;
  FCounterBadge.Width := 25;
  FCounterBadge.BevelOuter := bvNone;
  FCounterBadge.BevelInner := bvNone;
  FCounterBadge.BorderBCStyle := bpsBorder;
  FCounterBadge.Caption := '';
  FCounterBadge.Rounding.RoundX := 12;
  FCounterBadge.Rounding.RoundY := 12;
  FCounterBadge.OnClick := @TabClick;
  FCounterBadge.OnMouseEnter := @TabMouseEnter;
  FCounterBadge.OnMouseLeave := @TabMouseLeave;
  FCounterBadge.Border.Style := bboNone;
  if IsDarkModeEnabled then
  begin
    FCounterBadge.Border.Color := ActiveTheme.Brand.JacarandaContainer;
    FCounterBadge.Background.Color := ActiveTheme.Brand.JacarandaContainer;
  end
  else
  begin
    FCounterBadge.Border.Color := ActiveTheme.Brand.JacarandaCore;
    FCounterBadge.Background.Color := ActiveTheme.Brand.JacarandaCore;
  end;
  FCounterBadge.Color := Self.Background.Color;
  FCounterBadge.AnchorVerticalCenterTo(Self);
  FCounterBadge.AnchorSide[akLeft].Side := asrRight;
  FCounterBadge.AnchorSide[akLeft].Control := FTitleLabel;
  FCounterBadge.OnClick := @TabClick;
  FCounterBadge.OnMouseEnter := @TabMouseEnter;
  FCounterBadge.OnMouseLeave := @TabMouseLeave;

  // Counter label
  FCounterLabel := TLabel.Create(FCounterBadge);
  FCounterLabel.Parent := FCounterBadge;
  FCounterLabel.Caption := IntToStr(ACount);
  FCounterLabel.Top := 5;
  FCounterLabel.Left := 5;
  FCounterLabel.BorderSpacing.Left := 8;
  FCounterLabel.BorderSpacing.Right := 8;
  FCounterLabel.BorderSpacing.Top := 2;
  FCounterLabel.BorderSpacing.Bottom := 2;
  FCounterLabel.Font.Style := [fsBold];
  FCounterLabel.Font.Color := ActiveTheme.Foreground.TextOnAccentPrimary; // $00FAEBE8;
  FCounterLabel.AutoSize := True;
  FCounterLabel.Layout := tlCenter;
  FCounterLabel.Align := alClient;
  FCounterLabel.OnClick := @TabClick;
  FCounterLabel.OnMouseEnter := @TabMouseEnter;
  FCounterLabel.OnMouseLeave := @TabMouseLeave;

  FCounterBadge.AutoSize := True;
  Self.AutoSize := True;
end;

procedure TCustomPanelTab.SetActive(Value: Boolean);
begin
  if FIsActive <> Value then
  begin
    FIsActive := Value;
    if FIsActive then
    begin
      Self.Border.Color := ActiveTheme.Interactive.WindowTitle; // clVioletFGLight;
      Self.Border.Width := 2;
    end
    else
    begin
      //if IsDarkModeEnabled then
        Self.Border.Color := ActiveTheme.Border.Default; // clSolidBGTertiaryDark
      //else
      //  Self.Border.Color := $00D1D1D1;
      Self.Border.Width := 1;
    end;
  end;
end;

procedure TCustomPanelTab.TabClick(Sender: TObject);
var
  i: Integer;
  Panel: TBCPanel;
  PanelTab: TCustomPanelTab;
begin
  if isWorking then
    Exit;

  isWorking := True;
  Panel := Owner as TBCPanel;
  // Iterate all tabs and deactivate them
  for i := 0 to Panel.ComponentCount - 1 do
  begin
    if Panel.Components[i] is TCustomPanelTab then
    begin
      PanelTab := TCustomPanelTab(Panel.Components[i]);
      PanelTab.IsActive := False;
    end;
  end;

  //if IsDarkModeEnabled then
    Self.Background.Color := ActiveTheme.Interactive.SelectionBackground; // clVioletBG1Dark
  //else
  //  Self.Background.Color := clVioletBG1Light;
  FCounterBadge.Color := Self.Background.Color;
  if (FParentForm.pChild.Visible) and (Self.PageIndex = FParentForm.nbChilds.PageIndex) then
  begin
    // Hide child grid, if clicked then activate tab
    FParentForm.pChild.Visible := False;
    //if IsDarkModeEnabled then
      Self.Border.Color := ActiveTheme.Border.Default; // clSolidBGTertiaryDark
    //else
    //  Self.Border.Color := $00D1D1D1;
    Self.Border.Width := 1;
  end
  else
  begin
    // Show child grid when there is no active tab
    FParentForm.nbChilds.PageIndex := Self.PageIndex;
    FParentForm.OpenChild(Self.PageIndex);
    if not FParentForm.pChild.Visible then
      FParentForm.pChild.Visible := True;
    FParentForm.pChild.Top := FParentForm.pChildsBar.Top + FParentForm.pChildsBar.Height + 1;

    // Activate clicked tab
    Self.IsActive := True;
  end;
  //splitChild.Visible := pChild.Visible;
  if IsDarkModeEnabled then
    Self.Background.Color := ActiveTheme.Interactive.SelectionBackground // clVioletBG1Dark
  else
    Self.Background.Color := $00E0C0C0;  { #todo : add color $00E0C0C0 to the themes }
  FCounterBadge.Color := Self.Background.Color;

  FParentForm.eAddChild.Visible := False;
  FParentForm.sbAddNetsBatch.Visible := False;
  FParentForm.sbAddFeathersBatch.Visible := False;
  FParentForm.sbShowChildSidePanel.Visible := False;
  FParentForm.pChildRightPanel.Visible := False;

  // Set the child table
  case FParentForm.TableType of
    tbIndividuals:
      case FParentForm.nbChilds.PageIndex of
        0: FParentForm.ChildTable := tbCaptures;
        1:
        begin
          FParentForm.ChildTable := tbFeathers;
          FParentForm.sbAddFeathersBatch.Visible := True;
        end;
        2: FParentForm.ChildTable := tbSightings;
        3: FParentForm.ChildTable := tbNests;
        4: FParentForm.ChildTable := tbSpecimens;
        5: FParentForm.ChildTable := tbPoiLibrary;
      end;
    tbNests:
      case FParentForm.nbChilds.PageIndex of
        0: FParentForm.ChildTable := tbNestOwners;
        1: FParentForm.ChildTable := tbNestRevisions;
        2: FParentForm.ChildTable := tbEggs;
      end;
    tbExpeditions:
      case FParentForm.nbChilds.PageIndex of
        0:
        begin
          FParentForm.ChildTable := tbSurveys;
          FParentForm.eAddChild.Visible := True;
          //FParentForm.eAddChild.TextHint := rsHintAddExistingSurvey;
        end;
      end;
    tbSurveys:
      case FParentForm.nbChilds.PageIndex of
        0:
        begin
          FParentForm.ChildTable := tbSurveyTeams;
          FParentForm.eAddChild.Visible := True;
        end;
        1:
        begin
          FParentForm.ChildTable := tbNetsEffort;
          FParentForm.sbAddNetsBatch.Visible := True;
        end;
        2: FParentForm.ChildTable := tbWeatherLogs;
        3: FParentForm.ChildTable := tbCaptures;
        4: FParentForm.ChildTable := tbSightings;
        5: FParentForm.ChildTable := tbVegetation;
        6: FParentForm.ChildTable := tbPoiLibrary;
      end;
    tbSightings:
      case FParentForm.nbChilds.PageIndex of
        0: FParentForm.ChildTable := tbPoiLibrary;
      end;
    tbSpecimens:
      case FParentForm.nbChilds.PageIndex of
        0:
        begin
          FParentForm.ChildTable := tbSpecimenCollectors;
          FParentForm.eAddChild.Visible := True;
        end;
        1: FParentForm.ChildTable := tbSamplePreps;
      end;
    tbSamplingPlots:
      case FParentForm.nbChilds.PageIndex of
        0: FParentForm.ChildTable := tbPermanentNets;
      end;
    tbProjects:
      case FParentForm.nbChilds.PageIndex of
        0:
        begin
          FParentForm.ChildTable := tbProjectTeams;
          FParentForm.eAddChild.Visible := True;
        end;
        1: FParentForm.ChildTable := tbProjectGoals;
        2: FParentForm.ChildTable := tbProjectChronograms;
        3:
        begin
          FParentForm.ChildTable := tbProjectBudgets;
          FParentForm.sbShowChildSidePanel.Visible := True;
          FParentForm.pChildRightPanel.Visible := FParentForm.sbShowChildSidePanel.Down;
          FParentForm.UpdateChildRightPanel;
        end;
        4: FParentForm.ChildTable := tbProjectExpenses;
      end;
  end;

  case FParentForm.nbChilds.PageIndex of
    0: FParentForm.UpdateChildButtons(FParentForm.dsLink1.DataSet);
    1: FParentForm.UpdateChildButtons(FParentForm.dsLink2.DataSet);
    2: FParentForm.UpdateChildButtons(FParentForm.dsLink3.DataSet);
    3: FParentForm.UpdateChildButtons(FParentForm.dsLink4.DataSet);
    4: FParentForm.UpdateChildButtons(FParentForm.dsLink5.DataSet);
    5: FParentForm.UpdateChildButtons(FParentForm.dsLink6.DataSet);
    6: FParentForm.UpdateChildButtons(FParentForm.dsLink7.DataSet);
  end;

  FParentForm.UpdateChildCount(Self.PageIndex);
  isWorking := False;
end;

procedure TCustomPanelTab.TabMouseEnter(Sender: TObject);
begin
  if IsDarkModeEnabled then
    Self.Background.Color := ActiveTheme.Interactive.SelectionBackground // clVioletBG1Dark
  else
    Self.Background.Color := $00E0C0C0;
  FCounterBadge.Color := Self.Background.Color;
end;

procedure TCustomPanelTab.TabMouseLeave(Sender: TObject);
begin
  //if IsDarkModeEnabled then
    Self.Background.Color := ActiveTheme.Background.CardSecondary; // clCardBGSecondaryDark
  //else
  //  Self.Background.Color := clCardBGSecondaryLight;
  FCounterBadge.Color := Self.Background.Color;
end;

procedure TCustomPanelTab.UpdateCounter(ACount: Integer);
begin
  if ACount > 0 then
  begin
    FCounterLabel.Caption := IntToStr(ACount);
    FCounterBadge.Visible := True;
  end
  else
  begin
    FCounterBadge.Visible := False;
  end;
end;

{ TfrmCustomGrid }

function TfrmCustomGrid.GetPermissionForTableAction(const ATable: TTableType; const AAction: String): String;
begin
  Result := EmptyStr;

  case ATable of
    tbGazetteer:
      case AAction of
        'VIEW': Result := PERM_GAZETTEER_VIEW;
        'INSERT': Result := PERM_GAZETTEER_INSERT;
        'EDIT': Result := PERM_GAZETTEER_EDIT;
        'DELETE': Result := PERM_GAZETTEER_DELETE;
        'EXPORT': Result := PERM_GAZETTEER_EXPORT;
        'PRINT': Result := PERM_GAZETTEER_PRINT;
      end;
    tbSamplingPlots, tbPermanentNets:
      case AAction of
        'VIEW': Result := PERM_SAMPLING_PLOTS_VIEW;
        'INSERT': Result := PERM_SAMPLING_PLOTS_INSERT;
        'EDIT': Result := PERM_SAMPLING_PLOTS_EDIT;
        'DELETE': Result := PERM_SAMPLING_PLOTS_DELETE;
        'EXPORT': Result := PERM_SAMPLING_PLOTS_EXPORT;
        'PRINT': Result := PERM_SAMPLING_PLOTS_PRINT;
      end;
    tbInstitutions:
      case AAction of
        'VIEW': Result := PERM_INSTITUTIONS_VIEW;
        'INSERT': Result := PERM_INSTITUTIONS_INSERT;
        'EDIT': Result := PERM_INSTITUTIONS_EDIT;
        'DELETE': Result := PERM_INSTITUTIONS_DELETE;
        'EXPORT': Result := PERM_INSTITUTIONS_EXPORT;
        'PRINT': Result := PERM_INSTITUTIONS_PRINT;
      end;
    tbPeople:
      case AAction of
        'VIEW': Result := PERM_PEOPLE_VIEW;
        'INSERT': Result := PERM_PEOPLE_INSERT;
        'EDIT': Result := PERM_PEOPLE_EDIT;
        'DELETE': Result := PERM_PEOPLE_DELETE;
        'EXPORT': Result := PERM_PEOPLE_EXPORT;
        'PRINT': Result := PERM_PEOPLE_PRINT;
      end;
    tbProjects, tbProjectTeams, tbProjectGoals, tbProjectChronograms, tbProjectBudgets, tbProjectExpenses:
      case AAction of
        'VIEW': Result := PERM_PROJECTS_VIEW;
        'INSERT': Result := PERM_PROJECTS_INSERT;
        'EDIT': Result := PERM_PROJECTS_EDIT;
        'DELETE': Result := PERM_PROJECTS_DELETE;
        'EXPORT': Result := PERM_PROJECTS_EXPORT;
        'PRINT': Result := PERM_PROJECTS_PRINT;
      end;
    tbPermits:
      case AAction of
        'VIEW': Result := PERM_PERMITS_VIEW;
        'INSERT': Result := PERM_PERMITS_INSERT;
        'EDIT': Result := PERM_PERMITS_EDIT;
        'DELETE': Result := PERM_PERMITS_DELETE;
        'EXPORT': Result := PERM_PERMITS_EXPORT;
        'PRINT': Result := PERM_PERMITS_PRINT;
      end;
    tbBotanicTaxa:
      case AAction of
        'VIEW': Result := PERM_BOTANY_VIEW;
        'INSERT': Result := PERM_BOTANY_INSERT;
        'EDIT': Result := PERM_BOTANY_EDIT;
        'DELETE': Result := PERM_BOTANY_DELETE;
        'EXPORT': Result := PERM_BOTANY_EXPORT;
        'PRINT': Result := PERM_BOTANY_PRINT;
      end;
    tbBands, tbBandHistory:
      case AAction of
        'VIEW': Result := PERM_BANDS_VIEW;
        'INSERT': Result := PERM_BANDS_INSERT;
        'EDIT': Result := PERM_BANDS_EDIT;
        'DELETE': Result := PERM_BANDS_DELETE;
        'EXPORT': Result := PERM_BANDS_EXPORT;
        'PRINT': Result := PERM_BANDS_PRINT;
      end;
    tbIndividuals, tbCaptures, tbFeathers:
      case AAction of
        'VIEW': Result := PERM_BIRDS_VIEW;
        'INSERT': Result := PERM_BIRDS_INSERT;
        'EDIT': Result := PERM_BIRDS_EDIT;
        'DELETE': Result := PERM_BIRDS_DELETE;
        'EXPORT': Result := PERM_BIRDS_EXPORT;
        'PRINT': Result := PERM_BIRDS_PRINT;
      end;
    tbNests, tbNestOwners, tbNestRevisions, tbEggs:
      case AAction of
        'VIEW': Result := PERM_BREEDING_VIEW;
        'INSERT': Result := PERM_BREEDING_INSERT;
        'EDIT': Result := PERM_BREEDING_EDIT;
        'DELETE': Result := PERM_BREEDING_DELETE;
        'EXPORT': Result := PERM_BREEDING_EXPORT;
        'PRINT': Result := PERM_BREEDING_PRINT;
      end;
    tbMethods:
      case AAction of
        'VIEW': Result := PERM_METHODS_VIEW;
        'INSERT': Result := PERM_METHODS_INSERT;
        'EDIT': Result := PERM_METHODS_EDIT;
        'DELETE': Result := PERM_METHODS_DELETE;
        'EXPORT': Result := PERM_METHODS_EXPORT;
        'PRINT': Result := PERM_METHODS_PRINT;
      end;
    tbExpeditions, tbSurveys, tbSurveyTeams, tbNetsEffort, tbWeatherLogs, tbVegetation:
      case AAction of
        'VIEW': Result := PERM_SAMPLING_VIEW;
        'INSERT': Result := PERM_SAMPLING_INSERT;
        'EDIT': Result := PERM_SAMPLING_EDIT;
        'DELETE': Result := PERM_SAMPLING_DELETE;
        'EXPORT': Result := PERM_SAMPLING_EXPORT;
        'PRINT': Result := PERM_SAMPLING_PRINT;
      end;
    tbSightings, tbPoiLibrary:
      case AAction of
        'VIEW': Result := PERM_SIGHTINGS_VIEW;
        'INSERT': Result := PERM_SIGHTINGS_INSERT;
        'EDIT': Result := PERM_SIGHTINGS_EDIT;
        'DELETE': Result := PERM_SIGHTINGS_DELETE;
        'EXPORT': Result := PERM_SIGHTINGS_EXPORT;
        'PRINT': Result := PERM_SIGHTINGS_PRINT;
      end;
    tbSpecimens, tbSamplePreps, tbSpecimenCollectors:
      case AAction of
        'VIEW': Result := PERM_SPECIMENS_VIEW;
        'INSERT': Result := PERM_SPECIMENS_INSERT;
        'EDIT': Result := PERM_SPECIMENS_EDIT;
        'DELETE': Result := PERM_SPECIMENS_DELETE;
        'EXPORT': Result := PERM_SPECIMENS_EXPORT;
        'PRINT': Result := PERM_SPECIMENS_PRINT;
      end;
  end;
end;

function TfrmCustomGrid.HasTablePermission(const ATable: TTableType; const AAction: String): Boolean;
var
  PermissionName: String;
begin
  Result := False;
  if not Assigned(ActiveUser) then
    Exit;

  PermissionName := GetPermissionForTableAction(ATable, AAction);
  if PermissionName = EmptyStr then
    Exit;

  Result := ActiveUser.HasPermission(PermissionName);
end;

function TfrmCustomGrid.CanInsertTable(const ATable: TTableType): Boolean;
begin
  Result := HasTablePermission(ATable, 'INSERT');
end;

function TfrmCustomGrid.CanEditTable(const ATable: TTableType): Boolean;
begin
  Result := HasTablePermission(ATable, 'EDIT');
end;

function TfrmCustomGrid.CanDeleteTable(const ATable: TTableType): Boolean;
begin
  Result := HasTablePermission(ATable, 'DELETE');
end;

function TfrmCustomGrid.CanExportTable(const ATable: TTableType): Boolean;
begin
  Result := HasTablePermission(ATable, 'EXPORT');
end;

function TfrmCustomGrid.CanPrintTable(const ATable: TTableType): Boolean;
begin
  Result := HasTablePermission(ATable, 'PRINT');
end;

procedure TfrmCustomGrid.AddAudio(aFileName: String; aAttachment: TMediaAttachment);
var
  originalName, newPath, mediaHash: String;
  SearchRec: TSearchRec;
  CreationDate: TDateTime;
  Media: TAudioData;
  Repo: TAudioRepository;
  Manager: TMediaManager;
begin
  if not (FileExists(aFileName)) then
  begin
    //LogError(Format(rsImageNotFound, [aFileName]));
    Exit;
  end;

  if FindFirst(aFileName, faAnyFile, SearchRec) = 0 then
  try
    CreationDate := FileDateToDateTime(SearchRec.Time);
  finally
    FindClose(SearchRec);
  end;

  Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
  try
    newPath := Manager.ImportFile(aFileName, originalName, mediaHash, xSettings.MoveOriginalFile = mofAlwaysMove);
  finally
    Manager.Free;
  end;

  Repo := TAudioRepository.Create(DMM.sqlCon);
  Media := TAudioData.Create();
  try
    // Check if the audio is in the dataset
    Repo.FindBy(COL_ORIGINAL_FILENAME, originalName, Media);

    if Media.IsNew then
    begin
      Media.FilePath := newPath;
      Media.OriginalFilename := originalName;
    end;
    Media.FileHash := mediaHash;
    Media.RecordingDate := CreationDate;
    Media.RecordingTime := CreationDate;

    if aAttachment.AuthorId > 0 then
      Media.AuthorId := aAttachment.AuthorId;
    if aAttachment.LocalityId > 0 then
      Media.LocalityId := aAttachment.LocalityId;
    if aAttachment.TaxonId > 0 then
      Media.TaxonId := aAttachment.TaxonId;
    if aAttachment.IndividualId > 0 then
      Media.IndividualId := aAttachment.IndividualId;
    if aAttachment.SightingId > 0 then
      Media.SightingId := aAttachment.SightingId;
    if aAttachment.SpecimenId > 0 then
      Media.SpecimenId := aAttachment.SpecimenId;

    if Media.IsNew then
      Repo.Insert(Media)
    else
      Repo.Update(Media);
  finally
    Media.Free;
    Repo.Free;
  end;
end;

procedure TfrmCustomGrid.AddDocument(aFileName: String; aAttachment: TMediaAttachment);
var
  originalName, newPath, mediaHash: String;
  SearchRec: TSearchRec;
  CreationDate: TDateTime;
  Media: TDocumentData;
  Repo: TDocumentRepository;
  Manager: TMediaManager;
begin
  if not (FileExists(aFileName)) then
  begin
    //LogError(Format(rsImageNotFound, [aFileName]));
    Exit;
  end;

  if FindFirst(aFileName, faAnyFile, SearchRec) = 0 then
  try
    CreationDate := FileDateToDateTime(SearchRec.Time);
  finally
    FindClose(SearchRec);
  end;

  Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
  try
    newPath := Manager.ImportFile(aFileName, originalName, mediaHash, xSettings.MoveOriginalFile = mofAlwaysMove);
  finally
    Manager.Free;
  end;

  Repo := TDocumentRepository.Create(DMM.sqlCon);
  Media := TDocumentData.Create();
  try
    //case FTableType of
    //  tbSamplingPlots:  Repo.FindBySamplingPlot(relPath, aAttachment.SamplingPlotId, Media);
    //  tbProjects:       Repo.FindByProject(relPath, aAttachment.ProjectId, Media);
    //  tbPermits:        Repo.FindByPermit(relPath, aAttachment.PermitId, Media);
    //  tbIndividuals:    Repo.FindByIndividual(relPath, aAttachment.IndividualId, Media);
    //  tbCaptures:       Repo.FindByCapture(relPath, aAttachment.CaptureId, Media);
    //  tbNests:          Repo.FindByNest(relPath, aAttachment.NestId, Media);
    //  tbMethods:        Repo.FindByMethod(relPath, aAttachment.MethodId, Media);
    //  tbExpeditions:    Repo.FindByExpedition(relPath, aAttachment.ExpeditionId, Media);
    //  tbSurveys:        Repo.FindBySurvey(relPath, aAttachment.SurveyId, Media);
    //  tbSightings:      Repo.FindBySighting(relPath, aAttachment.SightingId, Media);
    //  tbSpecimens:      Repo.FindBySpecimen(relPath, aAttachment.SpecimenId, Media);
    //else
    //  raise Exception.Create(rsErrorTableNotSupportedInDocuments);
    //end;
    Repo.FindBy(COL_ORIGINAL_FILENAME, originalName, Media);

    if Media.IsNew then
    begin
      Media.FilePath := newPath;
      Media.OriginalFilename := originalName;
    end;
    Media.FileHash := mediaHash;
    Media.DocumentDate := CreationDate;
    Media.DocumentTime := CreationDate;
    Media.DocumentType := GetFileCategoryFromExt(ExtractFileExt(aFileName));
    Media.Name := ExtractFileNameOnly(aFileName);

    if aAttachment.AuthorId > 0 then
      Media.PersonId := aAttachment.AuthorId;
    if aAttachment.MethodId > 0 then
      Media.MethodId := aAttachment.MethodId;
    if aAttachment.IndividualId > 0 then
      Media.IndividualId := aAttachment.IndividualId;
    if aAttachment.CaptureId > 0 then
      Media.CaptureId := aAttachment.CaptureId;
    if aAttachment.ExpeditionId > 0 then
      Media.ExpeditionId := aAttachment.ExpeditionId;
    if aAttachment.SurveyId > 0 then
      Media.SurveyId := aAttachment.SurveyId;
    if aAttachment.SightingId > 0 then
      Media.SightingId := aAttachment.SightingId;
    if aAttachment.NestId > 0 then
      Media.NestId := aAttachment.NestId;
    if aAttachment.SpecimenId > 0 then
      Media.SpecimenId := aAttachment.SpecimenId;
    if aAttachment.SamplingPlotId > 0 then
      Media.SamplingPlotId := aAttachment.SamplingPlotId;
    if aAttachment.ProjectId > 0 then
      Media.ProjectId := aAttachment.ProjectId;
    if aAttachment.PermitId > 0 then
      Media.PermitId := aAttachment.PermitId;

    if Media.IsNew then
      Repo.Insert(Media)
    else
      Repo.Update(Media);

  finally
    Media.Free;
    Repo.Free;
  end;
end;

procedure TfrmCustomGrid.AddGridColumns(aTable: TTableType; aGrid: TDBGrid);
var
  C: TColumn;
  i: Integer;
begin
  if aGrid.DataSource = nil then
    Exit;

  try
    aGrid.BeginUpdate;
    {$IFDEF DEBUG}PerfMark('AddGridColumns: start');{$ENDIF}
    aGrid.Columns.Clear;
    {$IFDEF DEBUG}PerfMark('AddGridColumns: Columns.Clear');{$ENDIF}

    // Collection-level update lock: avoids a full grid relayout for every column added
    aGrid.Columns.BeginUpdate;
    try
      for i := 0 to (aGrid.DataSource.DataSet.FieldCount-1) do
        // Add only fields set as visible
        //if aGrid.DataSource.DataSet.Fields[i].Visible then
        begin
          C := aGrid.Columns.Add;
          C.FieldName := aGrid.DataSource.DataSet.Fields[i].FieldName;
          // Set all fields as read only, except marked_status
          C.ReadOnly := not (C.FieldName = COL_MARKED_STATUS);
          C.Visible := aGrid.DataSource.DataSet.Fields[i].Visible;
          //C := nil;
        end;
    finally
      aGrid.Columns.EndUpdate;
    end;
    {$IFDEF DEBUG}PerfMark(Format('AddGridColumns: Columns.Add x%d', [aGrid.DataSource.DataSet.FieldCount]));{$ENDIF}

    SetGridColumns(aGrid);
    {$IFDEF DEBUG}PerfMark('AddGridColumns: SetGridColumns (ConfigureColumns)');{$ENDIF}

    // The record panel mirrors only the master grid
    if aGrid = DBG then
    begin
      LoadRecordColumns;
      LoadRecordRow;
    end;
    {$IFDEF DEBUG}PerfMark('AddGridColumns: LoadRecordColumns/Row');{$ENDIF}

    if (aGrid = DBG) and xSettings.AutoAdjustColumns then
      DBG.AutoAdjustColumns;
    {$IFDEF DEBUG}PerfMark('AddGridColumns: AutoAdjustColumns');{$ENDIF}
  finally
    //aGrid.Columns.LinkFields;
    aGrid.EndUpdate;
    {$IFDEF DEBUG}PerfMark('AddGridColumns: EndUpdate (relayout/repaint)');{$ENDIF}
  end;
end;

procedure TfrmCustomGrid.AddLink(aUrl: String; aAttachment: TMediaAttachment);
var
  originalName, newPath, mediaHash, DocName: String;
  SearchRec: TSearchRec;
  CreationDate: TDateTime;
  Media: TDocumentData;
  Repo: TDocumentRepository;
begin
  if not (IsValidURL(aUrl)) then
    raise Exception.CreateFmt(rsErrorInvalidURL, [aUrl]);

  if HasInternetConnection(aUrl) then
  begin
    DocName := GetPageTitle(aUrl);
    if Trim(DocName) = EmptyStr then
      DocName := aUrl;
  end
  else
    DocName := aUrl;

  Repo := TDocumentRepository.Create(DMM.sqlCon);
  Media := TDocumentData.Create();
  try
    Repo.FindBy(COL_ORIGINAL_FILENAME, aUrl, Media);

    if Media.IsNew then
    begin
      Media.FilePath := aUrl;
      Media.OriginalFilename := aUrl;
    end;
    Media.FileHash := '';
    Media.DocumentDate := Now;
    Media.DocumentTime := Now;
    Media.DocumentType := fcUrl;
    Media.Name := DocName;

    if aAttachment.AuthorId > 0 then
      Media.PersonId := aAttachment.AuthorId;
    if aAttachment.MethodId > 0 then
      Media.MethodId := aAttachment.MethodId;
    if aAttachment.IndividualId > 0 then
      Media.IndividualId := aAttachment.IndividualId;
    if aAttachment.CaptureId > 0 then
      Media.CaptureId := aAttachment.CaptureId;
    if aAttachment.ExpeditionId > 0 then
      Media.ExpeditionId := aAttachment.ExpeditionId;
    if aAttachment.SurveyId > 0 then
      Media.SurveyId := aAttachment.SurveyId;
    if aAttachment.SightingId > 0 then
      Media.SightingId := aAttachment.SightingId;
    if aAttachment.NestId > 0 then
      Media.NestId := aAttachment.NestId;
    if aAttachment.SpecimenId > 0 then
      Media.SpecimenId := aAttachment.SpecimenId;
    if aAttachment.SamplingPlotId > 0 then
      Media.SamplingPlotId := aAttachment.SamplingPlotId;
    if aAttachment.ProjectId > 0 then
      Media.ProjectId := aAttachment.ProjectId;
    if aAttachment.PermitId > 0 then
      Media.PermitId := aAttachment.PermitId;

    if Media.IsNew then
      Repo.Insert(Media)
    else
      Repo.Update(Media);

  finally
    Media.Free;
    Repo.Free;
  end;
end;

procedure TfrmCustomGrid.AddOrEditChild(const aTableType: TTableType; const isNew: Boolean);
begin
  case aTableType of
    tbSamplingPlots:
      case nbChilds.PageIndex of
        0: EditPermanentNet(DMG.qPermanentNets, dsLink.DataSet.FieldByName(COL_SAMPLING_PLOT_ID).AsInteger, isNew);
      end;
    tbProjects:
      case nbChilds.PageIndex of
        0: EditProjectMember(DMG.qProjectTeam, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, isNew);
        1: EditProjectGoal(DMG.qProjectGoals, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, isNew);
        2: EditProjectActivity(DMG.qProjectChronogram, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, 0, isNew);
        3: EditProjectRubric(DMG.qProjectBudget, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, isNew);
        4: EditProjectExpense(DMG.qProjectExpenses, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, 0, isNew);
      end;
    tbIndividuals:
      case nbChilds.PageIndex of
        0: EditCapture(DMI.qCaptures, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, 0, isNew);
        1: EditFeather(DMI.qFeathers, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, 0, 0, isNew);
        2: EditSighting(DMI.qSightings, 0, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, isNew);
        3: EditNest(DMI.qNests, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, isNew);
        4: EditSpecimen(DMI.qSpecimens, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, isNew);
        5: EditPoi(DMI.qPois, 0, 0, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, isNew);
      end;
    tbNests:
      case nbChilds.PageIndex of
        0: EditNestOwner(DMB.qNestOwners, dsLink.DataSet.FieldByName(COL_NEST_ID).AsInteger, isNew);
        1: EditNestRevision(DMB.qNestRevisions, dsLink.DataSet.FieldByName(COL_NEST_ID).AsInteger, isNew);
        2: EditEgg(DMB.qEggs, dsLink.DataSet.FieldByName(COL_NEST_ID).AsInteger, isNew);
      end;
    tbExpeditions:
      case nbChilds.PageIndex of
        0: EditSurvey(DMS.qSurveys, dsLink.DataSet.FieldByName(COL_EXPEDITION_ID).AsInteger, isNew);
      end;
    tbSurveys:
      case nbChilds.PageIndex of
        0: EditSurveyMember(DMS.qSurveyTeam, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, isNew);
        1: EditNetEffort(DMS.qNetsEffort, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, isNew);
        2: EditWeatherLog(DMS.qWeatherLogs, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, isNew);
        3: EditCapture(DMS.qCaptures, 0, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, isNew);
        4: EditSighting(DMS.qSightings, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, 0, isNew);
        5: EditVegetation(DMS.qVegetation, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, isNew);
        6: EditPoi(DMS.qPois, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, 0, 0, isNew);
      end;
    tbSightings:
      case nbChilds.PageIndex of
        0: EditPoi(DMG.qSightingPois, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger,
          dsLink.DataSet.FieldByName(COL_SIGHTING_ID).AsInteger, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, isNew);
      end;
    tbSpecimens:
      case nbChilds.PageIndex of
        0: EditCollector(DMG.qSampleCollectors, dsLink.DataSet.FieldByName(COL_SPECIMEN_ID).AsInteger, isNew);
        1: EditSamplePrep(DMG.qSamplePreps, dsLink.DataSet.FieldByName(COL_SPECIMEN_ID).AsInteger, isNew);
      end;
  end;

  RefreshAutoSizeColumns;
end;

procedure TfrmCustomGrid.AddSortedField(aFieldName: String; aDirection: TSortDirection;
  aCollation: String = ''; aUseTablePrefix: Boolean = False);
var
  p, idx: Integer;
begin
  p := -1;

  for idx := 0 to (FSearch.SortFields.Count - 1) do
    if aFieldName = FSearch.SortFields[idx].FieldName then
    begin
      p := idx;
      Break;
    end;

  if p < 0 then
    p := FSearch.SortFields.Add(TSortedField.Create);

  FSearch.SortFields[p].FieldName := aFieldName;
  if Assigned(FSearch.DataSet) then
    // Define the sort type by field type
    case FSearch.DataSet.FieldByName(aFieldName).DataType of
      ftUnknown, ftGuid:
        FSearch.SortFields[p].SortType := stNone;
      ftString, ftMemo, ftFmtMemo, ftFixedChar, ftWideString, ftFixedWideChar, ftWideMemo:
        FSearch.SortFields[p].SortType := stAlphanumeric;
      ftSmallint, ftInteger, ftLargeint, ftWord, ftAutoInc, ftBytes, ftVarBytes:
        FSearch.SortFields[p].SortType := stNumeric;
      ftFloat, ftCurrency, ftBCD, ftFMTBcd:
        FSearch.SortFields[p].SortType := stNumeric;
      ftDate, ftTime, ftDateTime, ftTimeStamp:
        FSearch.SortFields[p].SortType := stDateTime;
      ftBoolean:
        FSearch.SortFields[p].SortType := stBoolean;
    else
      FSearch.SortFields[p].SortType := stNone;
    end;
  FSearch.SortFields[p].Direction := aDirection;
  FSearch.SortFields[p].Collation := aCollation;
  FSearch.SortFields[p].UseTablePrefix := aUseTablePrefix;

  UpdateGridTitles(DBG, FSearch);
end;

procedure TfrmCustomGrid.AddVideo(aFileName: String; aAttachment: TMediaAttachment);
var
  originalName, newPath, mediaHash: String;
  SearchRec: TSearchRec;
  CreationDate: TDateTime;
  Media: TVideoData;
  Repo: TVideoRepository;
  Manager: TMediaManager;
begin
  if not (FileExists(aFileName)) then
  begin
    //LogError(Format(rsImageNotFound, [aFileName]));
    Exit;
  end;

  if FindFirst(aFileName, faAnyFile, SearchRec) = 0 then
  try
    CreationDate := FileDateToDateTime(SearchRec.Time);
  finally
    FindClose(SearchRec);
  end;

  Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
  try
    newPath := Manager.ImportFile(aFileName, originalName, mediaHash, xSettings.MoveOriginalFile = mofAlwaysMove);
  finally
    Manager.Free;
  end;

  Repo := TVideoRepository.Create(DMM.sqlCon);
  Media := TVideoData.Create();
  try
    Repo.FindBy(COL_ORIGINAL_FILENAME, originalName, Media);

    if Media.IsNew then
    begin
      Media.FilePath := newPath;
      Media.OriginalFilename := originalName;
    end;
    Media.FileHash := mediaHash;
    Media.RecordingDate := CreationDate;
    Media.RecordingTime := CreationDate;

    if aAttachment.AuthorId > 0 then
      Media.AuthorId := aAttachment.AuthorId;
    if aAttachment.LocalityId > 0 then
      Media.LocalityId := aAttachment.LocalityId;
    if aAttachment.TaxonId > 0 then
      Media.TaxonId := aAttachment.TaxonId;
    if aAttachment.IndividualId > 0 then
      Media.IndividualId := aAttachment.IndividualId;
    if aAttachment.CaptureId > 0 then
      Media.CaptureId := aAttachment.CaptureId;
    if aAttachment.SurveyId > 0 then
      Media.SurveyId := aAttachment.SurveyId;
    if aAttachment.SightingId > 0 then
      Media.SightingId := aAttachment.SightingId;
    if aAttachment.NestId > 0 then
      Media.NestId := aAttachment.NestId;
    if aAttachment.NestRevisionId > 0 then
      Media.NestRevisionId := aAttachment.NestRevisionId;

    if Media.IsNew then
      Repo.Insert(Media)
    else
      Repo.Update(Media);
  finally
    Media.Free;
    Repo.Free;
  end;
end;

procedure TfrmCustomGrid.ApplyDarkMode;
begin
  // Set panels colors
  pClient.Color := ActiveTheme.Background.SolidBase;
  pSide.Color := ActiveTheme.Background.SolidTertiary;
  scrollFilter.Color := ActiveTheme.Background.SolidTertiary;
  pQuickFiltersContent.Background.Color := ActiveTheme.Background.SolidTertiary;
  pFiltersToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pFiltersToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pImagesToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pImagesToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pAudiosToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pAudiosToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pVideosToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pVideosToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pDocsToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pDocsToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pMapToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pMapToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pMapStatus.Background.Color := ActiveTheme.Background.CardDefault;
  pMapStatus.Border.Color := ActiveTheme.Background.CardSecondary;
  pColumnsToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pColumnsToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pRecycleToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pRecycleToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pRecycleStatus.Background.Color := ActiveTheme.Background.CardDefault;
  pRecycleStatus.Border.Color := ActiveTheme.Background.CardSecondary;
  pRecycleWarning.Background.Color := ActiveTheme.System.AttentionBG;
  pRecycleWarning.Border.Color := ActiveTheme.System.AttentionFG;
  pMsgSummary.Background.Color := ActiveTheme.Background.CardDefault;
  pMsgSummary.Border.Color := ActiveTheme.Background.CardSecondary;
  pMsgSummary.FontEx.Color := ActiveTheme.Foreground.TextPrimary;
  pMsgSummary.Color := gridSummary.Color;

  pEmptyQuery.Background.Color := ActiveTheme.Background.CardDefault;
  pEmptyQuery.Border.Color := ActiveTheme.Background.CardSecondary;
  pEmptyQuery.Color := DBG.Color;

  pRecordToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pRecordToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pRecordStatus.Background.Color := ActiveTheme.Background.CardDefault;
  pRecordStatus.Border.Color := ActiveTheme.Background.CardSecondary;
  pChildToolbar.Background.Color := ActiveTheme.Background.CardDefault;
  pChildToolbar.Border.Color := ActiveTheme.Background.CardSecondary;
  pChildStatus.Background.Color := ActiveTheme.Background.CardDefault;
  pChildStatus.Border.Color := ActiveTheme.Background.CardSecondary;
  pChildsBar.Background.Color := ActiveTheme.Background.CardDefault;
  pChildsBar.Border.Color := ActiveTheme.Background.CardSecondary;
  pChildRightPanel.Background.Color := ActiveTheme.Background.SolidSecondary;
  pChildRightPanel.Border.Color := ActiveTheme.Background.CardSecondary;

  pSideToolbar.Color := ActiveTheme.Background.SolidQuaternary;

  // Set font colors
  titleViewRecord.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleQuickFilters.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleImages.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleAudios.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleVideos.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleDocs.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleMap.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleSummary.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleColumns.Font.Color := ActiveTheme.Interactive.WindowTitle;
  titleRecycle.Font.Color := ActiveTheme.Interactive.WindowTitle;

  // Set images
  DBG.TitleImageList := iHeadersDark;
  pmGrid.Images := iButtonsDark;
  pmGridChild.Images := iButtonsDark;
  pmColumn.Images := iButtonsDark;
  pmPrint.Images := iButtonsDark;
  pmTree.Images := iButtonsDark;
  pmRecycle.Images := iButtonsDark;
  pmMark.Images := iButtonsDark;
  pmMarkColumns.Images := iButtonsDark;
  pmImages.Images := iButtonsDark;
  pmAudios.Images := iButtonsDark;
  pmVideos.Images := iButtonsDark;
  pmDocs.Images := iButtonsDark;
  pmAddChild.Images := DMM.iAddMenuDark;
  pmMore.Images := iButtonsDark;
  icoRecycleWarning.Images := iIconsDark;
  // Set buttons images
  sbInsertRecord.Images := iButtonsDark;
  sbQuickEntry.Images := iButtonsDark;
  sbInsertBatch.Images := iButtonsDark;
  sbEditRecord.Images := iButtonsDark;
  sbRecordVerifications.Images := iButtonsDark;
  sbMarkRecords.Images := iButtonsDark;
  sbRecordHistory.Images := iButtonsDark;
  sbShareRecords.Images := iButtonsDark;
  sbPrint.Images := iButtonsDark;
  sbSaveRecord.Images := iButtonsDark;
  sbCancelRecord.Images := iButtonsDark;
  sbDelRecord.Images := iButtonsDark;
  sbRefreshRecords.Images := iButtonsDark;
  sbFirstRecord.Images := iButtonsDark;
  sbPriorRecord.Images := iButtonsDark;
  sbNextRecord.Images := iButtonsDark;
  sbLastRecord.Images := iButtonsDark;
  sbAddChild.Images := iButtonsDark;
  sbQuickEntryChild.Images := iButtonsDark;
  sbAddNetsBatch.Images := iButtonsDark;
  sbAddFeathersBatch.Images := iButtonsDark;
  sbEditChild.Images := iButtonsDark;
  sbChildHistory.Images := iButtonsDark;
  sbChildVerifications.Images := iButtonsDark;
  sbShareChild.Images := iButtonsDark;
  sbDelChild.Images := iButtonsDark;
  sbRefreshChild.Images := iButtonsDark;
  sbFirstChild.Images := iButtonsDark;
  sbPriorChild.Images := iButtonsDark;
  sbNextChild.Images := iButtonsDark;
  sbLastChild.Images := iButtonsDark;
  sbShowChildSidePanel.Images := iButtonsDark;
  sbShowRecord.Images := iButtonsDark;
  sbShowQuickFilters.Images := iButtonsDark;
  sbShowImages.Images := iButtonsDark;
  sbAddImage.Images := iButtonsDark;
  sbImageInfo.Images := iButtonsDark;
  sbViewImage.Images := iButtonsDark;
  sbDelImage.Images := iButtonsDark;
  sbShowAudio.Images := iButtonsDark;
  sbAddAudio.Images := iButtonsDark;
  sbAudioInfo.Images := iButtonsDark;
  sbPlayAudio.Images := iButtonsDark;
  sbDelAudio.Images := iButtonsDark;
  sbShowVideos.Images := iButtonsDark;
  sbAddVideo.Images := iButtonsDark;
  sbVideoInfo.Images := iButtonsDark;
  sbPlayVideo.Images := iButtonsDark;
  sbDelVideo.Images := iButtonsDark;
  sbShowDocs.Images := iButtonsDark;
  sbAddDoc.Images := iButtonsDark;
  sbDocInfo.Images := iButtonsDark;
  sbOpenDoc.Images := iButtonsDark;
  sbDelDoc.Images := iButtonsDark;
  sbShowMap.Images := iButtonsDark;
  sbShareMapPoints.Images := iButtonsDark;
  sbShowSummary.Images := iButtonsDark;
  sbShowColumns.Images := iButtonsDark;
  sbRowHeightIncrease.Images := iButtonsDark;
  sbRowHeightDecrease.Images := iButtonsDark;
  sbRowHeightDefault.Images := iButtonsDark;
  sbColumnWidthAutoAdjust.Images := iButtonsDark;
  sbMoveColumnDown.Images := iButtonsDark;
  sbMoveColumnUp.Images := iButtonsDark;
  sbMarkColumns.Images := iButtonsDark;
  sbColumnHide.Images := iButtonsDark;
  sbShowRecycle.Images := iButtonsDark;
  sbClearFilters.Images := iButtonsDark;
  sbClearAllFilters.Images := iButtonsDark;
  sbRestoreRecord.Images := iButtonsDark;
  sbDelPermanently.Images := iButtonsDark;
  sbEmptyNewRecord.Images := iButtonsDark;
  sbEmptyQuickEntry.Images := iButtonsDark;
  sbEmptyAddCountries.Images := iButtonsDark;
  sbEmptyImport.Images := iButtonsDark;
  sbEmptyClearAll.Images := iButtonsDark;
  sbMoreOptions.Images := iButtonsDark;

  // Search box
  pSearch.Background.Color := ActiveTheme.Background.ControlDefault;
  pSearch.Border.Color := ActiveTheme.Background.SolidSecondary;
  pSearch.ParentBackground := True;
  eSearch.Color := pSearch.Background.Color;
  iconSearch.Images := iSearchDark;
  sbClearSearch.Images := iSearchDark;
  sbClearSearch.StateHover.Color := ActiveTheme.Background.SolidSecondary;
  sbClearSearch.StateActive.Color := ActiveTheme.Background.SolidTertiary;
  sbClearSearch.StateNormal.Color := pSearch.Background.Color;

  // Set filter cards colors
  pSiteFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pSiteFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleSiteFilter.Color := ActiveTheme.Background.CardDefault;
  pSiteRankFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pSiteRankFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTaxonRanksFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pTaxonRanksFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleTaxonRanksFilter.Color := ActiveTheme.Background.CardDefault;
  pMaterialFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pMaterialFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pMethodFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pMethodFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pCategoryFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pCategoryFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pBandSizeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pBandSizeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pWithRecapturesFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pWithRecapturesFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pFatFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pFatFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pBandStatusFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pBandStatusFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pDatesFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pDatesFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pDateFilter.Color := ActiveTheme.Background.CardDefault;
  pNestFateFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNestFateFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pNestSupportFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNestSupportFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTaxonFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pTaxonFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleTaxonFilter.Color := ActiveTheme.Background.CardDefault;
  pExtinctFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pExtinctFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pWithColorBandsFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pWithColorBandsFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pSexFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pSexFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pCloacalProtuberanceFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pCloacalProtuberanceFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pBroodPatchFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pBroodPatchFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pHowSexedFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pHowSexedFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pReportedFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pReportedFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pIsSynonymFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pIsSynonymFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pHasSynonymsFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pHasSynonymsFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pBodyMoltFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pBodyMoltFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pFFMoltFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pFFMoltFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pFFWearFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pFFWearFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pMoltLimitsFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pMoltLimitsFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pMoltCycleFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pMoltCycleFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTaxonomyClementsFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pTaxonomyClementsFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTaxonomyIocFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pTaxonomyIocFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTaxonomyCbroFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pTaxonomyCbroFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pStartTimeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pStartTimeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pEndTimeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pEndTimeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pAgeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pAgeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pSkullOssificationFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pSkullOssificationFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pHowAgedFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pHowAgedFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pMarkedFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pMarkedFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pPersonFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pPersonFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pInstitutionFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pInstitutionFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pSurveyFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pSurveyFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pProjectFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pProjectFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pNestFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNestFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pIndividualFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pIndividualFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pSamplingPlotFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pSamplingPlotFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pExpeditionFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pExpeditionFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pPlantFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pPlantFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pNeedsReviewFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNeedsReviewFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pEscapedFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pEscapedFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pRecordInEbirdFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pRecordInEbirdFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pEggFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pEggFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pOutOfSampleFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pOutOfSampleFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pIsDoubtfulFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pIsDoubtfulFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pDetectionFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pDetectionFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleDetectionFilter.Color := ActiveTheme.Background.CardDefault;
  pEvidenceFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pEvidenceFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleEvidenceFilter.Color := ActiveTheme.Background.CardDefault;
  pHabitatFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pHabitatFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleHabitatFilter.Color := ActiveTheme.Background.CardDefault;
  pActivityFilters.Background.Color := ActiveTheme.Background.CardDefault;
  pActivityFilters.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pTitleActivityFilter.Color := ActiveTheme.Background.CardDefault;
  pNidoparasiteFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNidoparasiteFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pHatchedFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pHatchedFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pPhilornisFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pPhilornisFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pCaptureTypeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pCaptureTypeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pCaptureStatusFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pCaptureStatusFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pBandTypeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pBandTypeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pBandSourceFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pBandSourceFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pNestStatusFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNestStatusFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pNestStageFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pNestStageFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pEggPatternFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pEggPatternFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pEggTextureFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pEggTextureFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pEggShapeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pEggShapeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pPermitTypeFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pPermitTypeFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;
  pReplacedBandFilter.Background.Color := ActiveTheme.Background.CardDefault;
  pReplacedBandFilter.Border.Color := ActiveTheme.System.SolidNeutralFG;

  pDetectionChips.DarkMode := True;
  pEvidenceChips.DarkMode := True;
  pHabitatChips.DarkMode := True;
  pActivityChips.DarkMode := True;

  // Set filter edits images
  eEggFilter.Images := DMM.iEditsDark;
  ePlantFilter.Images := DMM.iEditsDark;
  eExpeditionFilter.Images := DMM.iEditsDark;
  eSamplingPlotFilter.Images := DMM.iEditsDark;
  eIndividualFilter.Images := DMM.iEditsDark;
  eNestFilter.Images := DMM.iEditsDark;
  eProjectFilter.Images := DMM.iEditsDark;
  eSurveyFilter.Images := DMM.iEditsDark;
  eInstitutionFilter.Images := DMM.iEditsDark;
  ePersonFilter.Images := DMM.iEditsDark;
  eHowAgedFilter.Images := DMM.iEditsDark;
  eStartTimeFilter.Images := DMM.iEditsDark;
  eEndTimeFilter.Images := DMM.iEditsDark;
  eCycleCodeFilter.Images := DMM.iEditsDark;
  eMoltLimitsFilter.Images := DMM.iEditsDark;
  eHowSexedFilter.Images := DMM.iEditsDark;
  eMethodFilter.Images := DMM.iEditsDark;

  // Set filter trees colors
  tvSiteFilter.Colors.TreeLineColor := ActiveTheme.Foreground.TextSecondary;
  tvDateFilter.Colors.TreeLineColor := ActiveTheme.Foreground.TextSecondary;
  tvTaxaFilter.Colors.TreeLineColor := ActiveTheme.Foreground.TextSecondary;
  tsTaxonomyClements.Color := pTaxonomyClementsFilter.Background.Color;
  tsTaxonomyIoc.Color := pTaxonomyIocFilter.Background.Color;
  tsTaxonomyCbro.Color := pTaxonomyCbroFilter.Background.Color;

  // Set filter icons
  icoSiteFilter.Images := iIconsDark;
  icoSiteRankFilter.Images := iIconsDark;
  icoTaxonRanksFilter.Images := iIconsDark;
  icoMaterialFilter.Images := iIconsDark;
  icoMethodFilter.Images := iIconsDark;
  icoCategoryFilter.Images := iIconsDark;
  icoBandSizeFilter.Images := iIconsDark;
  icoWithRecapturesFilter.Images := iIconsDark;
  icoFatFilter.Images := iIconsDark;
  icoBandStatusFilter.Images := iIconsDark;
  icoDateFilter.Images := iIconsDark;
  icoNestFateFilter.Images := iIconsDark;
  icoNestSupportFilter.Images := iIconsDark;
  icoTaxaFilter.Images := iIconsDark;
  icoExtinctFilter.Images := iIconsDark;
  icoWithColorBandsFilter.Images := iIconsDark;
  icoSexFilter.Images := iIconsDark;
  icoReportedFilter.Images := iIconsDark;
  icoSynonymsFilter.Images := iIconsDark;
  icoMoltFilter.Images := iIconsDark;
  icoTaxonomiesFilter.Images := iIconsDark;
  icoStartTimeFilter.Images := iIconsDark;
  icoAgingFilter.Images := iIconsDark;
  icoMarkedFilter.Images := iIconsDark;
  icoPersonFilter.Images := iIconsDark;
  icoInstitutionFilter.Images := iIconsDark;
  icoSurveyFilter.Images := iIconsDark;
  icoProjectFilter.Images := iIconsDark;
  icoNestFilter.Images := iIconsDark;
  icoIndividualFilter.Images := iIconsDark;
  icoSamplingPlotFilter.Images := iIconsDark;
  icoExpeditionFilter.Images := iIconsDark;
  icoPlantFilter.Images := iIconsDark;
  icoNeedsReviewFilter.Images := iIconsDark;
  icoEscapedFilter.Images := iIconsDark;
  icoRecordInEbirdFilter.Images := iIconsDark;
  icoEggFilter.Images := iIconsDark;
  icoOutOfSampleFilter.Images := iIconsDark;
  icoIsDoubtfulFilter.Images := iIconsDark;
  icoDetectionFilter.Images := iIconsDark;
  icoEvidenceFilter.Images := iIconsDark;
  icoHabitatFilter.Images := iIconsDark;
  icoActivityFilter.Images := iIconsDark;
  icoNidoparasiteFilter.Images := iIconsDark;
  icoHatchedFilter.Images := iIconsDark;
  icoPhilornisFilter.Images := iIconsDark;
  icoCaptureTypeFilter.Images := iIconsDark;
  icoCaptureStatusFilter.Images := iIconsDark;
  icoBandTypeFilter.Images := iIconsDark;
  icoBandSourceFilter.Images := iIconsDark;
  icoNestStatusFilter.Images := iIconsDark;
  icoNestStageFilter.Images := iIconsDark;
  icoEggPatternFilter.Images := iIconsDark;
  icoPermitTypeFilter.Images := iIconsDark;
  icoReplacedBandFilter.Images := iIconsDark;
end;

function TfrmCustomGrid.AttachMediaDlg(aTableType: TTableType; aMediaType: TAttachMediaTypes): TMediaAttachment;
begin
  dlgAttachMedia := TdlgAttachMedia.Create(nil);
  with dlgAttachMedia do
  try
    AttachmentType := aMediaType;
    case aTableType of
      tbSamplingPlots:
      begin
        SamplingPlotId := DMG.qSamplingPlots.FieldByName(COL_SAMPLING_PLOT_ID).AsInteger;
        LocalityId := DMG.qSamplingPlots.FieldByName(COL_LOCALITY_ID).AsInteger;
      end;
      tbPeople:
      begin
        AuthorId := DMG.qPeople.FieldByName(COL_PERSON_ID).AsInteger;
      end;
      tbProjects:
      begin
        ProjectId := DMG.qProjects.FieldByName(COL_PROJECT_ID).AsInteger;
      end;
      tbPermits:
      begin
        PermitId := DMG.qPermits.FieldByName(COL_PERMIT_ID).AsInteger;
        ProjectId := DMG.qPermits.FieldByName(COL_PROJECT_ID).AsInteger;
      end;
      tbIndividuals:
      begin
        IndividualId := DMG.qIndividuals.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
        TaxonId := DMG.qIndividuals.FieldByName(COL_TAXON_ID).AsInteger;
        NestId := DMG.qIndividuals.FieldByName(COL_NEST_ID).AsInteger;
      end;
      tbCaptures:
      begin
        CaptureId := DMG.qCaptures.FieldByName(COL_CAPTURE_ID).AsInteger;
        AuthorId := DMG.qCaptures.FieldByName(COL_PHOTOGRAPHER_1_ID).AsInteger;
        LocalityId := DMG.qCaptures.FieldByName(COL_LOCALITY_ID).AsInteger;
        TaxonId := DMG.qCaptures.FieldByName(COL_TAXON_ID).AsInteger;
        IndividualId := DMG.qCaptures.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
        SurveyId := DMG.qCaptures.FieldByName(COL_SURVEY_ID).AsInteger;
        ProjectId := DMG.qCaptures.FieldByName(COL_PROJECT_ID).AsInteger;
        SamplingPlotId := DMG.qCaptures.FieldByName(COL_NET_STATION_ID).AsInteger;
      end;
      tbFeathers:
      begin
        TaxonId := DMG.qFeathers.FieldByName(COL_TAXON_ID).AsInteger;
        LocalityId := DMG.qFeathers.FieldByName(COL_LOCALITY_ID).AsInteger;
        AuthorId := DMG.qFeathers.FieldByName(COL_OBSERVER_ID).AsInteger;
        IndividualId := DMG.qFeathers.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
        CaptureId := DMG.qFeathers.FieldByName(COL_CAPTURE_ID).AsInteger;
        SightingId := DMG.qFeathers.FieldByName(COL_SIGHTING_ID).AsInteger;
      end;
      tbNests:
      begin
        NestId := DMG.qNests.FieldByName(COL_NEST_ID).AsInteger;
        AuthorId := DMG.qNests.FieldByName(COL_OBSERVER_ID).AsInteger;
        LocalityId := DMG.qNests.FieldByName(COL_LOCALITY_ID).AsInteger;
        TaxonId := DMG.qNests.FieldByName(COL_TAXON_ID).AsInteger;
        ProjectId := DMG.qNests.FieldByName(COL_PROJECT_ID).AsInteger;
      end;
      tbNestRevisions:
      begin
        NestRevisionId := DMG.qNestRevisions.FieldByName(COL_NEST_REVISION_ID).AsInteger;
        NestId := DMG.qNestRevisions.FieldByName(COL_NEST_ID).AsInteger;
        AuthorId := DMG.qNestRevisions.FieldByName(COL_OBSERVER_1_ID).AsInteger;
      end;
      tbEggs:
      begin
        EggId := DMG.qEggs.FieldByName(COL_EGG_ID).AsInteger;
        NestId := DMG.qEggs.FieldByName(COL_NEST_ID).AsInteger;
        TaxonId := DMG.qEggs.FieldByName(COL_TAXON_ID).AsInteger;
        AuthorId := DMG.qEggs.FieldByName(COL_OBSERVER_ID).AsInteger;
        IndividualId := DMG.qEggs.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
      end;
      tbMethods:
      begin
        MethodId := DMG.qMethods.FieldByName(COL_METHOD_ID).AsInteger;
      end;
      tbExpeditions:
      begin
        ExpeditionId := DMG.qExpeditions.FieldByName(COL_EXPEDITION_ID).AsInteger;
        ProjectId := DMG.qExpeditions.FieldByName(COL_PROJECT_ID).AsInteger;
      end;
      tbSurveys:
      begin
        LocalityId := DMG.qSurveys.FieldByName(COL_LOCALITY_ID).AsInteger;
        MethodId := DMG.qSurveys.FieldByName(COL_METHOD_ID).AsInteger;
        ExpeditionId := DMG.qSurveys.FieldByName(COL_EXPEDITION_ID).AsInteger;
        SamplingPlotId := DMG.qSurveys.FieldByName(COL_LOCALITY_ID).AsInteger;
        ProjectId := DMG.qSurveys.FieldByName(COL_PROJECT_ID).AsInteger;
      end;
      tbSightings:
      begin
        SightingId := DMG.qSightings.FieldByName(COL_SIGHTING_ID).AsInteger;
        SurveyId := DMG.qSightings.FieldByName(COL_SURVEY_ID).AsInteger;
        IndividualId := DMG.qSightings.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
        LocalityId := DMG.qSightings.FieldByName(COL_LOCALITY_ID).AsInteger;
        MethodId := DMG.qSightings.FieldByName(COL_METHOD_ID).AsInteger;
        AuthorId := DMG.qSightings.FieldByName(COL_OBSERVER_ID).AsInteger;
        TaxonId := DMG.qSightings.FieldByName(COL_TAXON_ID).AsInteger;
      end;
      tbSpecimens:
      begin
        SpecimenId := DMG.qSpecimens.FieldByName(COL_SPECIMEN_ID).AsInteger;
        TaxonId := DMG.qSpecimens.FieldByName(COL_TAXON_ID).AsInteger;
        LocalityId := DMG.qSpecimens.FieldByName(COL_LOCALITY_ID).AsInteger;
        IndividualId := DMG.qSpecimens.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
        NestId := DMG.qSpecimens.FieldByName(COL_NEST_ID).AsInteger;
        EggId := DMG.qSpecimens.FieldByName(COL_EGG_ID).AsInteger;
      end;
    end;
    if ShowModal = mrOK then
    begin
      Result.Loaded := True;
      Result.AuthorId := AuthorId;
      Result.LocalityId := LocalityId;
      Result.TaxonId := TaxonId;
      Result.IndividualId := IndividualId;
      Result.CaptureId := CaptureId;
      Result.FeatherId := FeatherId;
      Result.ExpeditionId := ExpeditionId;
      Result.SurveyId := SurveyId;
      Result.SightingId := SightingId;
      Result.NestId := NestId;
      Result.NestRevisionId := NestRevisionId;
      Result.EggId := EggId;
      Result.SpecimenId := SpecimenId;
      Result.ProjectId := ProjectId;
      Result.PermitId := PermitId;
      Result.SamplingPlotId := SamplingPlotId;
      Result.MethodId := MethodId;
    end
    else
      Result.Loaded := False;
  finally
    FreeAndNil(dlgAttachMedia);
  end;
end;

procedure TfrmCustomGrid.cbMapProviderChange(Sender: TObject);
begin
  mapGeo.Active := False;
  mapGeo.MapProvider := cbMapProvider.Text;
  case cbMapProvider.ItemIndex of
    0: mvLegalNoticePlugin.LegalNotice := 'Map data from [https://www.openstreetmap.org/copyright OpenStreetMap and contributors]';
    1: mvLegalNoticePlugin.LegalNotice := 'Map data: [https://www.openstreetmap.org/copyright OpenStreetMap] contributors | Map style: [https://opentopomap.org OpenTopoMap]';
    2: mvLegalNoticePlugin.LegalNotice := '[https://www.bing.com/maps/ Bing Maps]';
  end;
  mapGeo.Active := True;
end;

procedure TfrmCustomGrid.CellKeyPress(Sender: TObject; var Key: Char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    with (Sender as TDBGrid), SelectedColumn do
    begin
      if FieldName = COL_TAXON_NAME then
        FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
          DataSource.DataSet, COL_TAXON_ID, COL_TAXON_NAME, True, Key);
      if FieldName = COL_NIDOPARASITE_NAME then
        FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
          DataSource.DataSet, COL_NIDOPARASITE_ID, COL_NIDOPARASITE_NAME, True, Key);

      if FieldName = COL_PARENT_TAXON_NAME then
        FindBotanicDlg([tfAll], InplaceEditor,
          DataSource.DataSet, COL_PARENT_TAXON_ID, COL_PARENT_TAXON_NAME, Key);
      if FieldName = COL_VALID_NAME then
        FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
          DataSource.DataSet, COL_VALID_ID, COL_VALID_NAME, Key);
      if FieldName = COL_SUPPORT_PLANT_1_NAME then
        FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
          DataSource.DataSet, COL_SUPPORT_PLANT_1_ID, COL_SUPPORT_PLANT_1_NAME, Key);
      if FieldName = COL_SUPPORT_PLANT_2_NAME then
        FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
          DataSource.DataSet, COL_SUPPORT_PLANT_2_ID, COL_SUPPORT_PLANT_2_NAME, Key);

      if FieldName = COL_COUNTRY_NAME then
        FindSiteDlg([gfCountries], InplaceEditor, DataSource.DataSet, COL_COUNTRY_ID, COL_COUNTRY_NAME, Key);
      if FieldName = COL_STATE_NAME then
        FindSiteDlg([gfStates], InplaceEditor, DataSource.DataSet, COL_STATE_ID, COL_STATE_NAME, Key);
      if FieldName = COL_MUNICIPALITY_NAME then
        FindSiteDlg([gfCities], InplaceEditor, DataSource.DataSet, COL_MUNICIPALITY_ID, COL_MUNICIPALITY_NAME, Key);
      if FieldName = COL_LOCALITY_NAME then
        FindSiteDlg([gfLocalities], InplaceEditor, DataSource.DataSet, COL_LOCALITY_ID, COL_LOCALITY_NAME, Key);
      if FieldName = COL_PARENT_SITE_NAME then
        FindSiteDlg([gfLocalities], InplaceEditor, DataSource.DataSet, COL_PARENT_SITE_ID, COL_PARENT_SITE_NAME, Key);

      if FieldName = COL_INSTITUTION_NAME then
        FindDlg(tbInstitutions, InplaceEditor, DataSource.DataSet, COL_INSTITUTION_ID, COL_INSTITUTION_NAME, False, Key);
      if FieldName = COL_SUPPLIER_NAME then
        FindDlg(tbInstitutions, InplaceEditor, DataSource.DataSet, COL_SUPPLIER_ID, COL_SUPPLIER_NAME, False, Key);

      if FieldName = COL_EXPEDITION_NAME then
        FindDlg(tbExpeditions, InplaceEditor, DataSource.DataSet, COL_EXPEDITION_ID, COL_EXPEDITION_NAME, False, Key);

      if FieldName = COL_SURVEY_NAME then
        FindDlg(tbSurveys, InplaceEditor, DataSource.DataSet, COL_SURVEY_ID, COL_SURVEY_NAME, False, Key);

      if FieldName = COL_NET_STATION_NAME then
        FindDlg(tbSamplingPlots, InplaceEditor, DataSource.DataSet, COL_NET_STATION_ID, COL_NET_STATION_NAME, False, Key);

      if FieldName = COL_OBSERVER_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_ID, COL_OBSERVER_NAME, False, Key);
      if FieldName = COL_OBSERVER_1_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_1_ID, COL_OBSERVER_1_NAME, False, Key);
      if FieldName = COL_OBSERVER_2_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_2_ID, COL_OBSERVER_2_NAME, False, Key);
      if FieldName = COL_CARRIER_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_CARRIER_ID, COL_CARRIER_NAME, False, Key);
      if FieldName = COL_BANDER_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_BANDER_ID, COL_BANDER_NAME, False, Key);
      if FieldName = COL_ANNOTATOR_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_ANNOTATOR_ID, COL_ANNOTATOR_NAME, False, Key);
      if FieldName = COL_PHOTOGRAPHER_1_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_PHOTOGRAPHER_1_ID, COL_PHOTOGRAPHER_1_NAME, False, Key);
      if FieldName = COL_PHOTOGRAPHER_2_NAME then
        FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_PHOTOGRAPHER_2_ID, COL_PHOTOGRAPHER_2_NAME, False, Key);

      if FieldName = COL_PROJECT_NAME then
        FindDlg(tbProjects, InplaceEditor, DataSource.DataSet, COL_PROJECT_ID, COL_PROJECT_NAME, False, Key);

      if FieldName = COL_INDIVIDUAL_NAME then
        FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_INDIVIDUAL_ID, COL_INDIVIDUAL_NAME, False, Key);
      if FieldName = COL_FATHER_NAME then
        FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_FATHER_ID, COL_FATHER_NAME, False, Key);
      if FieldName = COL_MOTHER_NAME then
        FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_MOTHER_ID, COL_MOTHER_NAME, False, Key);

      if FieldName = COL_NEST_NAME then
        FindDlg(tbNests, InplaceEditor, DataSource.DataSet, COL_NEST_ID, COL_NEST_NAME, False, Key);

      if FieldName = COL_EGG_NAME then
        FindDlg(tbEggs, InplaceEditor, DataSource.DataSet, COL_EGG_ID, COL_EGG_NAME, False, Key);

      if FieldName = COL_BAND_NAME then
        FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_BAND_ID, COL_BAND_NAME, False, Key);
      if FieldName = COL_DOUBLE_BAND_NAME then
        FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_DOUBLE_BAND_ID, COL_DOUBLE_BAND_NAME, False, Key);
      if FieldName = COL_REMOVED_BAND_NAME then
        FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_REMOVED_BAND_ID, COL_REMOVED_BAND_NAME, False, Key);
    end;
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    with (Sender as TDBGrid), SelectedColumn do
    begin
      if FieldName = COL_TAXON_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_TAXON_ID).Clear;
        DataSource.DataSet.FieldByName(COL_TAXON_NAME).Clear;
      end;
      if FieldName = COL_NIDOPARASITE_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_NIDOPARASITE_ID).Clear;
        DataSource.DataSet.FieldByName(COL_NIDOPARASITE_NAME).Clear;
      end;

      if FieldName = COL_PARENT_TAXON_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_PARENT_TAXON_ID).Clear;
        DataSource.DataSet.FieldByName(COL_PARENT_TAXON_NAME).Clear;
      end;
      if FieldName = COL_VALID_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_VALID_ID).Clear;
        DataSource.DataSet.FieldByName(COL_VALID_NAME).Clear;
      end;
      if FieldName = COL_SUPPORT_PLANT_1_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_1_ID).Clear;
        DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_1_NAME).Clear;
      end;
      if FieldName = COL_SUPPORT_PLANT_2_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_2_ID).Clear;
        DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_2_NAME).Clear;
      end;

      if FieldName = COL_COUNTRY_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_COUNTRY_ID).Clear;
        DataSource.DataSet.FieldByName(COL_COUNTRY_NAME).Clear;
      end;
      if FieldName = COL_STATE_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_STATE_ID).Clear;
        DataSource.DataSet.FieldByName(COL_STATE_NAME).Clear;
      end;
      if FieldName = COL_MUNICIPALITY_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_MUNICIPALITY_ID).Clear;
        DataSource.DataSet.FieldByName(COL_MUNICIPALITY_NAME).Clear;
      end;
      if FieldName = COL_LOCALITY_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_LOCALITY_ID).Clear;
        DataSource.DataSet.FieldByName(COL_LOCALITY_NAME).Clear;
      end;
      if FieldName = COL_PARENT_SITE_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_PARENT_SITE_ID).Clear;
        DataSource.DataSet.FieldByName(COL_PARENT_SITE_NAME).Clear;
      end;

      if FieldName = COL_INSTITUTION_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_INSTITUTION_ID).Clear;
        DataSource.DataSet.FieldByName(COL_INSTITUTION_NAME).Clear;
      end;
      if FieldName = COL_SUPPLIER_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_SUPPLIER_ID).Clear;
        DataSource.DataSet.FieldByName(COL_SUPPLIER_NAME).Clear;
      end;

      if FieldName = COL_EXPEDITION_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_EXPEDITION_ID).Clear;
        DataSource.DataSet.FieldByName(COL_EXPEDITION_NAME).Clear;
      end;

      if FieldName = COL_SURVEY_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_SURVEY_ID).Clear;
        DataSource.DataSet.FieldByName(COL_SURVEY_NAME).Clear;
      end;

      if FieldName = COL_NET_STATION_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_NET_STATION_ID).Clear;
        DataSource.DataSet.FieldByName(COL_NET_STATION_NAME).Clear;
      end;

      if FieldName = COL_OBSERVER_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_OBSERVER_ID).Clear;
        DataSource.DataSet.FieldByName(COL_OBSERVER_NAME).Clear;
      end;
      if FieldName = COL_OBSERVER_1_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_OBSERVER_1_ID).Clear;
        DataSource.DataSet.FieldByName(COL_OBSERVER_1_NAME).Clear;
      end;
      if FieldName = COL_OBSERVER_2_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_OBSERVER_2_ID).Clear;
        DataSource.DataSet.FieldByName(COL_OBSERVER_2_NAME).Clear;
      end;
      if FieldName = COL_CARRIER_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_CARRIER_ID).Clear;
        DataSource.DataSet.FieldByName(COL_CARRIER_NAME).Clear;
      end;
      if FieldName = COL_BANDER_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_BANDER_ID).Clear;
        DataSource.DataSet.FieldByName(COL_BANDER_NAME).Clear;
      end;
      if FieldName = COL_ANNOTATOR_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_ANNOTATOR_ID).Clear;
        DataSource.DataSet.FieldByName(COL_ANNOTATOR_NAME).Clear;
      end;
      if FieldName = COL_PHOTOGRAPHER_1_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_1_ID).Clear;
        DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_1_NAME).Clear;
      end;
      if FieldName = COL_PHOTOGRAPHER_2_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_2_ID).Clear;
        DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_2_NAME).Clear;
      end;

      if FieldName = COL_PROJECT_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_PROJECT_ID).Clear;
        DataSource.DataSet.FieldByName(COL_PROJECT_NAME).Clear;
      end;

      if FieldName = COL_INDIVIDUAL_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_INDIVIDUAL_ID).Clear;
        DataSource.DataSet.FieldByName(COL_INDIVIDUAL_NAME).Clear;
      end;
      if FieldName = COL_FATHER_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_FATHER_ID).Clear;
        DataSource.DataSet.FieldByName(COL_FATHER_NAME).Clear;
      end;
      if FieldName = COL_MOTHER_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_MOTHER_ID).Clear;
        DataSource.DataSet.FieldByName(COL_MOTHER_NAME).Clear;
      end;

      if FieldName = COL_NEST_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_NEST_ID).Clear;
        DataSource.DataSet.FieldByName(COL_NEST_NAME).Clear;
      end;

      if FieldName = COL_EGG_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_EGG_ID).Clear;
        DataSource.DataSet.FieldByName(COL_EGG_NAME).Clear;
      end;

      if FieldName = COL_BAND_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_BAND_ID).Clear;
        DataSource.DataSet.FieldByName(COL_BAND_NAME).Clear;
      end;
      if FieldName = COL_DOUBLE_BAND_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_DOUBLE_BAND_ID).Clear;
        DataSource.DataSet.FieldByName(COL_DOUBLE_BAND_NAME).Clear;
      end;
      if FieldName = COL_REMOVED_BAND_NAME then
      begin
        DataSource.DataSet.FieldByName(COL_REMOVED_BAND_ID).Clear;
        DataSource.DataSet.FieldByName(COL_REMOVED_BAND_NAME).Clear;
      end;
    end;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.ClearSearch;
begin
  if not FCanToggle then
    Exit;

  FCanToggle := False;
  rbMarkedAll.Checked := True;

  EnsureFiltersLoaded;
  FModule.ClearFilters;

  //EP.Clear;
  FSearch.QuickFilters.Clear;

  FSearch.RunSearch;

  FCanToggle := True;

  LogDebug('Filters cleared');
end;

procedure TfrmCustomGrid.CreateModules;
begin
  case FTableType of
    tbGazetteer:      FModule := TGazetteerModuleController.Create(Self);
    tbSamplingPlots:  FModule := TSamplingPlotsModuleController.Create(Self);
    tbInstitutions:   FModule := TInstitutionsModuleController.Create(Self);
    tbPeople:         FModule := TPeopleModuleController.Create(Self);
    tbProjects:       FModule := TProjectsModuleController.Create(Self);
    tbPermits:        FModule := TPermitsModuleController.Create(Self);
    tbBotanicTaxa:    FModule := TBotanicalTaxaModuleController.Create(Self);
    tbBands:          FModule := TBandsModuleController.Create(Self);
    tbIndividuals:    FModule := TIndividualsModuleController.Create(Self);
    tbCaptures:       FModule := TCapturesModuleController.Create(Self);
    tbFeathers:       FModule := TFeathersModuleController.Create(Self);
    tbNests:          FModule := TNestsModuleController.Create(Self);
    tbNestRevisions:  FModule := TNestRevisionsModuleController.Create(Self);
    tbEggs:           FModule := TEggsModuleController.Create(Self);
    tbMethods:        FModule := TMethodsModuleController.Create(Self);
    tbExpeditions:    FModule := TExpeditionsModuleController.Create(Self);
    tbSurveys:        FModule := TSurveysModuleController.Create(Self);
    tbSightings:      FModule := TSightingsModuleController.Create(Self);
    tbSpecimens:      FModule := TSpecimensModuleController.Create(Self);
    tbPoiLibrary:     FModule := TPoiModuleController.Create(Self);
  else
    raise Exception.Create(rsErrorModuleNotSupported);
  end;
end;

procedure TfrmCustomGrid.CreatePanelTabs;
var
  PanelTab: TCustomPanelTab;
  i: Integer;
  XPos: Integer;
begin
  XPos := 70;

  if FModule.Submodules.Count = 0 then
    Exit;

  for i := 0 to FModule.Submodules.Count - 1 do
  begin
    PanelTab := TCustomPanelTab.Create(pChildsBar, Self, FModule.Submodules[i].CaptionText, 0, i);
    PanelTab.Left := XPos;
    PanelTab.Top := 0; //i * (PanelTab.Height + 5) + 10;

    XPos := XPos + PanelTab.Width + 10;

    panelTabs.Add(PanelTab);
  end;
end;

procedure TfrmCustomGrid.DBGColEnter(Sender: TObject);
begin
  //if sbEditRecord.Enabled then
    gridColumns.Row := DBG.SelectedColumn.Field.Index + 1;

  if sbShowSummary.Visible then
    Summary;
end;

procedure TfrmCustomGrid.DBGContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
begin
  // if right clicked column header, open the column menu
  if MousePos.Y < TDBGrid(Sender).DefaultRowHeight then
  begin
    pmColumn.PopUp;
    Handled := True;
  end;
  // else, open the grid menu
end;

procedure TfrmCustomGrid.DBGDblClick(Sender: TObject);
begin
  if sbEditRecord.Enabled then
    sbEditRecordClick(nil);
end;

procedure TfrmCustomGrid.DBGDrawColumnCell(Sender: TObject; const Rect: TRect; DataCol: Integer; Column: TColumn;
  State: TGridDrawState);
var
  Grid: TXolmisDBGrid;
begin
  Grid := TXolmisDBGrid(Sender);

  if (Column.FieldName = COL_DETECTION_MODES) or (Column.FieldName = COL_EVIDENCES) or
     (Column.FieldName = COL_HABITATS) or (Column.FieldName = COL_ACTIVITIES) then
  begin
    Grid.Canvas.FillRect(Rect);

    DrawJsonTags(Grid.Canvas, Rect, Column.Field.AsString, gdSelected in State);
  end
  else
    Grid.DefaultDrawColumnCell(Rect, DataCol, Column, State);
end;

procedure TfrmCustomGrid.DBGEditButtonClick(Sender: TObject);
begin
  with (Sender as TDBGrid), SelectedColumn do
  begin
    // Open find dialog
    if FieldName = COL_TAXON_NAME then
      FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
        DataSource.DataSet, COL_TAXON_ID, COL_TAXON_NAME, True);
    if FieldName = COL_NIDOPARASITE_NAME then
      FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
        DataSource.DataSet, COL_NIDOPARASITE_ID, COL_NIDOPARASITE_NAME, True);

    if FieldName = COL_PARENT_TAXON_NAME then
      FindBotanicDlg([tfAll], InplaceEditor,
        DataSource.DataSet, COL_PARENT_TAXON_ID, COL_PARENT_TAXON_NAME);
    if FieldName = COL_VALID_NAME then
      FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
        DataSource.DataSet, COL_VALID_ID, COL_VALID_NAME);
    if FieldName = COL_SUPPORT_PLANT_1_NAME then
      FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
        DataSource.DataSet, COL_SUPPORT_PLANT_1_ID, COL_SUPPORT_PLANT_1_NAME);
    if FieldName = COL_SUPPORT_PLANT_2_NAME then
      FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
        DataSource.DataSet, COL_SUPPORT_PLANT_2_ID, COL_SUPPORT_PLANT_2_NAME);

    if FieldName = COL_COUNTRY_NAME then
      FindSiteDlg([gfCountries], InplaceEditor, DataSource.DataSet, COL_COUNTRY_ID, COL_COUNTRY_NAME);
    if FieldName = COL_STATE_NAME then
      FindSiteDlg([gfStates], InplaceEditor, DataSource.DataSet, COL_STATE_ID, COL_STATE_NAME);
    if FieldName = COL_MUNICIPALITY_NAME then
      FindSiteDlg([gfCities], InplaceEditor, DataSource.DataSet, COL_MUNICIPALITY_ID, COL_MUNICIPALITY_NAME);
    if FieldName = COL_LOCALITY_NAME then
      FindSiteDlg([gfLocalities], InplaceEditor, DataSource.DataSet, COL_LOCALITY_ID, COL_LOCALITY_NAME);
    if FieldName = COL_PARENT_SITE_NAME then
      FindSiteDlg([gfLocalities], InplaceEditor, DataSource.DataSet, COL_PARENT_SITE_ID, COL_PARENT_SITE_NAME);

    if FieldName = COL_INSTITUTION_NAME then
      FindDlg(tbInstitutions, InplaceEditor, DataSource.DataSet, COL_INSTITUTION_ID, COL_INSTITUTION_NAME, False);
    if FieldName = COL_SUPPLIER_NAME then
      FindDlg(tbInstitutions, InplaceEditor, DataSource.DataSet, COL_SUPPLIER_ID, COL_SUPPLIER_NAME, False);

    if FieldName = COL_EXPEDITION_NAME then
      FindDlg(tbExpeditions, InplaceEditor, DataSource.DataSet, COL_EXPEDITION_ID, COL_EXPEDITION_NAME, False);

    if FieldName = COL_SURVEY_NAME then
      FindDlg(tbSurveys, InplaceEditor, DataSource.DataSet, COL_SURVEY_ID, COL_SURVEY_NAME, False);

    if FieldName = COL_NET_STATION_NAME then
      FindDlg(tbSamplingPlots, InplaceEditor, DataSource.DataSet, COL_NET_STATION_ID, COL_NET_STATION_NAME, False);

    if FieldName = COL_OBSERVER_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_ID, COL_OBSERVER_NAME, False);
    if FieldName = COL_OBSERVER_1_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_1_ID, COL_OBSERVER_1_NAME, False);
    if FieldName = COL_OBSERVER_2_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_2_ID, COL_OBSERVER_2_NAME, False);
    if FieldName = COL_CARRIER_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_CARRIER_ID, COL_CARRIER_NAME, False);
    if FieldName = COL_BANDER_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_BANDER_ID, COL_BANDER_NAME, False);
    if FieldName = COL_ANNOTATOR_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_ANNOTATOR_ID, COL_ANNOTATOR_NAME, False);
    if FieldName = COL_PHOTOGRAPHER_1_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_PHOTOGRAPHER_1_ID, COL_PHOTOGRAPHER_1_NAME, False);
    if FieldName = COL_PHOTOGRAPHER_2_NAME then
      FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_PHOTOGRAPHER_2_ID, COL_PHOTOGRAPHER_2_NAME, False);

    if FieldName = COL_PROJECT_NAME then
      FindDlg(tbProjects, InplaceEditor, DataSource.DataSet, COL_PROJECT_ID, COL_PROJECT_NAME, False);

    if FieldName = COL_INDIVIDUAL_NAME then
      FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_INDIVIDUAL_ID, COL_INDIVIDUAL_NAME, False);
    if FieldName = COL_FATHER_NAME then
      FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_FATHER_ID, COL_FATHER_NAME, False);
    if FieldName = COL_MOTHER_NAME then
      FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_MOTHER_ID, COL_MOTHER_NAME, False);

    if FieldName = COL_NEST_NAME then
      FindDlg(tbNests, InplaceEditor, DataSource.DataSet, COL_NEST_ID, COL_NEST_NAME, False);

    if FieldName = COL_EGG_NAME then
      FindDlg(tbEggs, InplaceEditor, DataSource.DataSet, COL_EGG_ID, COL_EGG_NAME, False);

    if FieldName = COL_BAND_NAME then
      FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_BAND_ID, COL_BAND_NAME, False);
    if FieldName = COL_DOUBLE_BAND_NAME then
      FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_DOUBLE_BAND_ID, COL_DOUBLE_BAND_NAME, False);
    if FieldName = COL_REMOVED_BAND_NAME then
      FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_REMOVED_BAND_ID, COL_REMOVED_BAND_NAME, False);

    // Open detection dialog
    if FieldName = COL_DETECTION_MODES then
      MultiChipsDialog(cdtDetectionModes, DataSource.DataSet, COL_DETECTION_MODES,
        DataSource.DataSet.FieldByName(COL_DETECTION_TYPE).AsString);
    // Open breeding and behavior dialog
    if FieldName = COL_BREEDING_STATUS then
      BreedingDialog(DataSource.DataSet.FieldByName(COL_BREEDING_STATUS).AsString,
        DataSource.DataSet, COL_BREEDING_STATUS);

    // Open molt limits dialog
    if FieldName = COL_MOLT_LIMITS then
      MoltLimitsDialog(DataSource.DataSet.FieldByName(COL_MOLT_LIMITS).AsString, DataSource.DataSet, COL_MOLT_LIMITS);
    // Open molt cycle code dialog
    if FieldName = COL_CYCLE_CODE then
      MoltCycleDialog(DataSource.DataSet.FieldByName(COL_CYCLE_CODE).AsString, DataSource.DataSet, COL_CYCLE_CODE);
    // Open how was aged/sexed dialog
    if FieldName = COL_HOW_AGED then
      HowAgedDialog(DataSource.DataSet.FieldByName(COL_HOW_AGED).AsString,  DataSource.DataSet, COL_HOW_AGED);
    if FieldName = COL_HOW_SEXED then
      HowAgedDialog(DataSource.DataSet.FieldByName(COL_HOW_SEXED).AsString, DataSource.DataSet, COL_HOW_SEXED);

    // Open band colors dialog
    if FieldName = COL_RIGHT_TARSUS then
      EditColorBands(DataSource.DataSet, COL_RIGHT_TARSUS, InplaceEditor);
    if FieldName = COL_LEFT_TARSUS then
      EditColorBands(DataSource.DataSet, COL_LEFT_TARSUS, InplaceEditor);
    if FieldName = COL_RIGHT_TIBIA then
      EditColorBands(DataSource.DataSet, COL_RIGHT_TIBIA, InplaceEditor);
    if FieldName = COL_LEFT_TIBIA then
      EditColorBands(DataSource.DataSet, COL_LEFT_TIBIA, InplaceEditor);

    // Open calendar dialog
    if (FieldName = COL_SIGHTING_DATE) or
      (FieldName = COL_MEASURE_DATE) or
      (FieldName = COL_START_DATE) or
      (FieldName = COL_END_DATE) or
      (FieldName = COL_SURVEY_DATE) or
      (FieldName = COL_BIRTH_DATE) or
      (FieldName = COL_DEATH_DATE) or
      (FieldName = COL_BANDING_DATE) or
      (FieldName = COL_BAND_CHANGE_DATE) or
      (FieldName = COL_FOUND_DATE) or
      (FieldName = COL_LAST_DATE) or
      (FieldName = COL_REVISION_DATE) or
      (FieldName = COL_DISPATCH_DATE) or
      (FieldName = COL_EXPIRE_DATE) or
      (FieldName = COL_SAMPLE_DATE) or
      (FieldName = COL_CAPTURE_DATE) then
      CalendarDlg(InplaceEditor, DataSource.DataSet, FieldName);

    // Open GeoAssist dialog
    if (FieldName = COL_LONGITUDE) or (FieldName = COL_LATITUDE) then
      GeoAssistDlg(InplaceEditor, DataSource.DataSet, COL_LONGITUDE, COL_LATITUDE);
    if (FieldName = COL_START_LONGITUDE) or (FieldName = COL_START_LATITUDE) then
      GeoAssistDlg(InplaceEditor, DataSource.DataSet, COL_START_LONGITUDE, COL_START_LATITUDE);
    if (FieldName = COL_END_LONGITUDE) or (FieldName = COL_END_LATITUDE) then
      GeoAssistDlg(InplaceEditor, DataSource.DataSet, COL_END_LONGITUDE, COL_END_LATITUDE);
  end;
end;

procedure TfrmCustomGrid.DBGEditingDone(Sender: TObject);
begin
  EditSourceStr := rsEditedByGrid;

  //if cellMemo.Tag < 0 then
  //  Exit;

  //if not (dsLink.State in [dsEdit, dsInsert]) then
  //  dsLink.DataSet.Edit;
  //
  //dsLink.DataSet.FieldByName(DBG.SelectedField.FieldName).AsString := cellMemo.Text;

  //dsLink.DataSet.Edit;
  //dsLink.DataSet.Fields[cellMemo.Tag].AsString := cellMemo.Lines.Text;
  //dsLink.DataSet.Post;

  // Restore previous row height to default
  //TDBGrid(Sender).BeginUpdate;
  //TDBGrid(Sender).DefaultRowHeight := TDBGrid(Sender).DefaultRowHeight + 1;
  //TDBGrid(Sender).DefaultRowHeight := TDBGrid(Sender).DefaultRowHeight - 1;
  //TDBGrid(Sender).EndUpdate;
  //{$IFNDEF DEBUG}
  //if TStringGrid(Sender).RowCount > TStringGrid(Sender).Row then
  //  TStringGrid(Sender).RowHeights[TStringGrid(Sender).Row] := TStringGrid(Sender).DefaultRowHeight;
  //{$ENDIF}
end;

procedure TfrmCustomGrid.DBGKeyPress(Sender: TObject; var Key: char);
const
  FPress: array of String = (COL_TAXON_NAME, COL_NIDOPARASITE_NAME, COL_PARENT_TAXON_NAME, COL_VALID_NAME,
    COL_SUPPORT_PLANT_1_NAME, COL_SUPPORT_PLANT_2_NAME, COL_COUNTRY_NAME, COL_STATE_NAME, COL_MUNICIPALITY_NAME,
    COL_LOCALITY_NAME, COL_PARENT_SITE_NAME, COL_INSTITUTION_NAME, COL_SUPPLIER_NAME, COL_EXPEDITION_NAME,
    COL_SURVEY_NAME, COL_NET_STATION_NAME, COL_OBSERVER_NAME, COL_OBSERVER_1_NAME, COL_OBSERVER_2_NAME,
    COL_CARRIER_NAME, COL_BANDER_NAME, COL_ANNOTATOR_NAME, COL_PHOTOGRAPHER_1_NAME, COL_PHOTOGRAPHER_2_NAME,
    COL_PROJECT_NAME, COL_INDIVIDUAL_NAME, COL_FATHER_NAME, COL_MOTHER_NAME, COL_NEST_NAME, COL_EGG_NAME,
    COL_BAND_NAME, COL_DOUBLE_BAND_NAME, COL_REMOVED_BAND_NAME);
var
  Grid: TDBGrid;
begin
  FormKeyPress(Sender, Key);

  Grid := TDBGrid(Sender);
  if (Grid.EditorMode) and (Grid.SelectedColumn.FieldName in FPress) then
  begin
    { Alphabetic search in numeric field }
    if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
    begin
      with Grid, SelectedColumn do
      begin
        if FieldName = COL_TAXON_NAME then
          FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
            DataSource.DataSet, COL_TAXON_ID, COL_TAXON_NAME, True, Key);
        if FieldName = COL_NIDOPARASITE_NAME then
          FindTaxonDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
            DataSource.DataSet, COL_NIDOPARASITE_ID, COL_NIDOPARASITE_NAME, True, Key);

        if FieldName = COL_PARENT_TAXON_NAME then
          FindBotanicDlg([tfAll], InplaceEditor,
            DataSource.DataSet, COL_PARENT_TAXON_ID, COL_PARENT_TAXON_NAME, Key);
        if FieldName = COL_VALID_NAME then
          FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
            DataSource.DataSet, COL_VALID_ID, COL_VALID_NAME, Key);
        if FieldName = COL_SUPPORT_PLANT_1_NAME then
          FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
            DataSource.DataSet, COL_SUPPORT_PLANT_1_ID, COL_SUPPORT_PLANT_1_NAME, Key);
        if FieldName = COL_SUPPORT_PLANT_2_NAME then
          FindBotanicDlg([tfSpecies,tfSubspecies,tfSubspeciesGroups], InplaceEditor,
            DataSource.DataSet, COL_SUPPORT_PLANT_2_ID, COL_SUPPORT_PLANT_2_NAME, Key);

        if FieldName = COL_COUNTRY_NAME then
          FindSiteDlg([gfCountries], InplaceEditor, DataSource.DataSet, COL_COUNTRY_ID, COL_COUNTRY_NAME, Key);
        if FieldName = COL_STATE_NAME then
          FindSiteDlg([gfStates], InplaceEditor, DataSource.DataSet, COL_STATE_ID, COL_STATE_NAME, Key);
        if FieldName = COL_MUNICIPALITY_NAME then
          FindSiteDlg([gfCities], InplaceEditor, DataSource.DataSet, COL_MUNICIPALITY_ID, COL_MUNICIPALITY_NAME, Key);
        if FieldName = COL_LOCALITY_NAME then
          FindSiteDlg([gfLocalities], InplaceEditor, DataSource.DataSet, COL_LOCALITY_ID, COL_LOCALITY_NAME, Key);
        if FieldName = COL_PARENT_SITE_NAME then
          FindSiteDlg([gfLocalities], InplaceEditor, DataSource.DataSet, COL_PARENT_SITE_ID, COL_PARENT_SITE_NAME, Key);

        if FieldName = COL_INSTITUTION_NAME then
          FindDlg(tbInstitutions, InplaceEditor, DataSource.DataSet, COL_INSTITUTION_ID, COL_INSTITUTION_NAME, False, Key);
        if FieldName = COL_SUPPLIER_NAME then
          FindDlg(tbInstitutions, InplaceEditor, DataSource.DataSet, COL_SUPPLIER_ID, COL_SUPPLIER_NAME, False, Key);

        if FieldName = COL_EXPEDITION_NAME then
          FindDlg(tbExpeditions, InplaceEditor, DataSource.DataSet, COL_EXPEDITION_ID, COL_EXPEDITION_NAME, False, Key);

        if FieldName = COL_SURVEY_NAME then
          FindDlg(tbSurveys, InplaceEditor, DataSource.DataSet, COL_SURVEY_ID, COL_SURVEY_NAME, False, Key);

        if FieldName = COL_NET_STATION_NAME then
          FindDlg(tbSamplingPlots, InplaceEditor, DataSource.DataSet, COL_NET_STATION_ID, COL_NET_STATION_NAME, False, Key);

        if FieldName = COL_OBSERVER_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_ID, COL_OBSERVER_NAME, False, Key);
        if FieldName = COL_OBSERVER_1_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_1_ID, COL_OBSERVER_1_NAME, False, Key);
        if FieldName = COL_OBSERVER_2_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_OBSERVER_2_ID, COL_OBSERVER_2_NAME, False, Key);
        if FieldName = COL_CARRIER_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_CARRIER_ID, COL_CARRIER_NAME, False, Key);
        if FieldName = COL_BANDER_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_BANDER_ID, COL_BANDER_NAME, False, Key);
        if FieldName = COL_ANNOTATOR_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_ANNOTATOR_ID, COL_ANNOTATOR_NAME, False, Key);
        if FieldName = COL_PHOTOGRAPHER_1_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_PHOTOGRAPHER_1_ID, COL_PHOTOGRAPHER_1_NAME, False, Key);
        if FieldName = COL_PHOTOGRAPHER_2_NAME then
          FindDlg(tbPeople, InplaceEditor, DataSource.DataSet, COL_PHOTOGRAPHER_2_ID, COL_PHOTOGRAPHER_2_NAME, False, Key);

        if FieldName = COL_PROJECT_NAME then
          FindDlg(tbProjects, InplaceEditor, DataSource.DataSet, COL_PROJECT_ID, COL_PROJECT_NAME, False, Key);

        if FieldName = COL_INDIVIDUAL_NAME then
          FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_INDIVIDUAL_ID, COL_INDIVIDUAL_NAME, False, Key);
        if FieldName = COL_FATHER_NAME then
          FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_FATHER_ID, COL_FATHER_NAME, False, Key);
        if FieldName = COL_MOTHER_NAME then
          FindDlg(tbIndividuals, InplaceEditor, DataSource.DataSet, COL_MOTHER_ID, COL_MOTHER_NAME, False, Key);

        if FieldName = COL_NEST_NAME then
          FindDlg(tbNests, InplaceEditor, DataSource.DataSet, COL_NEST_ID, COL_NEST_NAME, False, Key);

        if FieldName = COL_EGG_NAME then
          FindDlg(tbEggs, InplaceEditor, DataSource.DataSet, COL_EGG_ID, COL_EGG_NAME, False, Key);

        if FieldName = COL_BAND_NAME then
          FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_BAND_ID, COL_BAND_NAME, False, Key);
        if FieldName = COL_DOUBLE_BAND_NAME then
          FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_DOUBLE_BAND_ID, COL_DOUBLE_BAND_NAME, False, Key);
        if FieldName = COL_REMOVED_BAND_NAME then
          FindDlg(tbBands, InplaceEditor, DataSource.DataSet, COL_REMOVED_BAND_ID, COL_REMOVED_BAND_NAME, False, Key);
      end;
      Key := #0;
    end;
    { CLEAR FIELD VALUE = Backspace }
    if (Key = #8) then
    begin
      with (Sender as TDBGrid), SelectedColumn do
      begin
        if FieldName = COL_TAXON_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_TAXON_ID).Clear;
          DataSource.DataSet.FieldByName(COL_TAXON_NAME).Clear;
        end;
        if FieldName = COL_NIDOPARASITE_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_NIDOPARASITE_ID).Clear;
          DataSource.DataSet.FieldByName(COL_NIDOPARASITE_NAME).Clear;
        end;

        if FieldName = COL_PARENT_TAXON_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_PARENT_TAXON_ID).Clear;
          DataSource.DataSet.FieldByName(COL_PARENT_TAXON_NAME).Clear;
        end;
        if FieldName = COL_VALID_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_VALID_ID).Clear;
          DataSource.DataSet.FieldByName(COL_VALID_NAME).Clear;
        end;
        if FieldName = COL_SUPPORT_PLANT_1_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_1_ID).Clear;
          DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_1_NAME).Clear;
        end;
        if FieldName = COL_SUPPORT_PLANT_2_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_2_ID).Clear;
          DataSource.DataSet.FieldByName(COL_SUPPORT_PLANT_2_NAME).Clear;
        end;

        if FieldName = COL_COUNTRY_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_COUNTRY_ID).Clear;
          DataSource.DataSet.FieldByName(COL_COUNTRY_NAME).Clear;
        end;
        if FieldName = COL_STATE_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_STATE_ID).Clear;
          DataSource.DataSet.FieldByName(COL_STATE_NAME).Clear;
        end;
        if FieldName = COL_MUNICIPALITY_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_MUNICIPALITY_ID).Clear;
          DataSource.DataSet.FieldByName(COL_MUNICIPALITY_NAME).Clear;
        end;
        if FieldName = COL_LOCALITY_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_LOCALITY_ID).Clear;
          DataSource.DataSet.FieldByName(COL_LOCALITY_NAME).Clear;
        end;
        if FieldName = COL_PARENT_SITE_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_PARENT_SITE_ID).Clear;
          DataSource.DataSet.FieldByName(COL_PARENT_SITE_NAME).Clear;
        end;

        if FieldName = COL_INSTITUTION_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_INSTITUTION_ID).Clear;
          DataSource.DataSet.FieldByName(COL_INSTITUTION_NAME).Clear;
        end;
        if FieldName = COL_SUPPLIER_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_SUPPLIER_ID).Clear;
          DataSource.DataSet.FieldByName(COL_SUPPLIER_NAME).Clear;
        end;

        if FieldName = COL_EXPEDITION_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_EXPEDITION_ID).Clear;
          DataSource.DataSet.FieldByName(COL_EXPEDITION_NAME).Clear;
        end;

        if FieldName = COL_SURVEY_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_SURVEY_ID).Clear;
          DataSource.DataSet.FieldByName(COL_SURVEY_NAME).Clear;
        end;

        if FieldName = COL_NET_STATION_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_NET_STATION_ID).Clear;
          DataSource.DataSet.FieldByName(COL_NET_STATION_NAME).Clear;
        end;

        if FieldName = COL_OBSERVER_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_OBSERVER_ID).Clear;
          DataSource.DataSet.FieldByName(COL_OBSERVER_NAME).Clear;
        end;
        if FieldName = COL_OBSERVER_1_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_OBSERVER_1_ID).Clear;
          DataSource.DataSet.FieldByName(COL_OBSERVER_1_NAME).Clear;
        end;
        if FieldName = COL_OBSERVER_2_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_OBSERVER_2_ID).Clear;
          DataSource.DataSet.FieldByName(COL_OBSERVER_2_NAME).Clear;
        end;
        if FieldName = COL_CARRIER_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_CARRIER_ID).Clear;
          DataSource.DataSet.FieldByName(COL_CARRIER_NAME).Clear;
        end;
        if FieldName = COL_BANDER_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_BANDER_ID).Clear;
          DataSource.DataSet.FieldByName(COL_BANDER_NAME).Clear;
        end;
        if FieldName = COL_ANNOTATOR_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_ANNOTATOR_ID).Clear;
          DataSource.DataSet.FieldByName(COL_ANNOTATOR_NAME).Clear;
        end;
        if FieldName = COL_PHOTOGRAPHER_1_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_1_ID).Clear;
          DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_1_NAME).Clear;
        end;
        if FieldName = COL_PHOTOGRAPHER_2_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_2_ID).Clear;
          DataSource.DataSet.FieldByName(COL_PHOTOGRAPHER_2_NAME).Clear;
        end;

        if FieldName = COL_PROJECT_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_PROJECT_ID).Clear;
          DataSource.DataSet.FieldByName(COL_PROJECT_NAME).Clear;
        end;

        if FieldName = COL_INDIVIDUAL_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_INDIVIDUAL_ID).Clear;
          DataSource.DataSet.FieldByName(COL_INDIVIDUAL_NAME).Clear;
        end;
        if FieldName = COL_FATHER_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_FATHER_ID).Clear;
          DataSource.DataSet.FieldByName(COL_FATHER_NAME).Clear;
        end;
        if FieldName = COL_MOTHER_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_MOTHER_ID).Clear;
          DataSource.DataSet.FieldByName(COL_MOTHER_NAME).Clear;
        end;

        if FieldName = COL_NEST_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_NEST_ID).Clear;
          DataSource.DataSet.FieldByName(COL_NEST_NAME).Clear;
        end;

        if FieldName = COL_EGG_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_EGG_ID).Clear;
          DataSource.DataSet.FieldByName(COL_EGG_NAME).Clear;
        end;

        if FieldName = COL_BAND_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_BAND_ID).Clear;
          DataSource.DataSet.FieldByName(COL_BAND_NAME).Clear;
        end;
        if FieldName = COL_DOUBLE_BAND_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_DOUBLE_BAND_ID).Clear;
          DataSource.DataSet.FieldByName(COL_DOUBLE_BAND_NAME).Clear;
        end;
        if FieldName = COL_REMOVED_BAND_NAME then
        begin
          DataSource.DataSet.FieldByName(COL_REMOVED_BAND_ID).Clear;
          DataSource.DataSet.FieldByName(COL_REMOVED_BAND_NAME).Clear;
        end;
      end;
      Key := #0;
    end;
  end;
end;

procedure TfrmCustomGrid.DBGMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  ACol, ARow: Longint;
  Grid: TDBGrid;
  CellRect: TRect;
begin
  Grid := TDBGrid(Sender);
  Grid.MouseToCell(X, Y, ACol, ARow);

  FIsResizing := False;
  FIsMoving := False;
  FStartX := X;
  FStartY := Y;
  FStartCol := ACol;
  FStartRow := ARow;

  if (Button = mbLeft) and (ARow = 0) then
  begin
    CellRect := Grid.CellRect(ACol, ARow);
    // Check if mouse is near the column right border to resize
    if (Abs(X - CellRect.Right) <= 3) then
    begin
      FIsResizing := True;
    end;
  end;
end;

procedure TfrmCustomGrid.DBGMouseMove
  (Sender: TObject; Shift: TShiftState; X, Y: Integer);
var
  DeltaX, DeltaY: Integer;
begin
  if FIsResizing then
  begin
    // Add here the column resizing logic, if necessary
  end
  else if (ssLeft in Shift) then
  begin
    DeltaX := Abs(X - FStartX);
    DeltaY := Abs(Y - FStartY);

    if (DeltaX > 4) or (DeltaY > 4) then
    begin
      FIsMoving := True;
      // Add here the column moving logic, if necessary
    end;
  end;
end;

procedure TfrmCustomGrid.DBGMouseUp
  (Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Direction: TSortDirection;
  ACol, ARow: Longint;
  Column: TColumn;
  Grid: TDBGrid;
  idx: Integer;
begin
  Grid := TDBGrid(Sender);
  idx := -1;

  // If was resizing or moving a column, do not sort records
  if FIsResizing or FIsMoving then
  begin
    FIsResizing := False;
    FIsMoving := False;
    Exit;
  end;

  { Sort records on title click }
  if (Button = mbLeft) and (Grid.MouseCoord(X, Y).Y = 0) then
  begin
    Direction := sdAscending;

    Grid.MouseToCell(X, Y, ACol, ARow);
    Column := Grid.Columns[ACol - 1];

    if FSearch.SortFields.Count > 0 then
    begin
      for idx := 0 to (FSearch.SortFields.Count - 1) do
      begin
        if Column.FieldName = FSearch.SortFields[idx].FieldName then
        begin
          if FSearch.SortFields[idx].Direction = sdAscending then
            Direction := sdDescending
          else
            Direction := sdAscending;
          Break;
        end;
      end;
    end;

    // column header click holding Ctrl key, adds column to the sorting
    // if not, sort only the column clicked
    if not (ssCtrl in Shift) then
      FSearch.SortFields.Clear;

    if not (pfInUpdate in Grid.DataSource.DataSet.FieldByName(Column.FieldName).ProviderFlags) then
      AddSortedField(Column.FieldName, Direction)
    else
      AddSortedField(Column.FieldName, Direction, '', True);
    Search(FSearchString);
  end;
end;

procedure TfrmCustomGrid.DBGMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer;
  MousePos: TPoint; var Handled: Boolean);

  function GetScrollLines: Integer;
  begin
    {$IFDEF WINDOWS}
    SystemParametersInfo(SPI_GETWHEELSCROLLLINES, 0, @Result, 0);
    {$ELSE}
    Result := 3; // default value for Linux/macOS
    {$ENDIF}
  end;

var
  Grid: TDBGrid;
  Lines: Integer;
begin
  Grid := TDBGrid(Sender);

  if not Assigned(Grid.DataSource) or
     not Assigned(Grid.DataSource.DataSet) then Exit;

  Lines := GetScrollLines;

  if WheelDelta < 0 then
    Grid.DataSource.DataSet.MoveBy(Lines)
  else
    Grid.DataSource.DataSet.MoveBy(-Lines);

  Grid.Invalidate;
  Handled := True;
end;

procedure TfrmCustomGrid.DBGPrepareCanvas(sender: TObject; DataCol: Integer; Column: TColumn;
  AState: TGridDrawState);
begin
  if (Column.Visible = False) then
    Exit;
  if (gdSelected in AState) or (gdFixed in AState) then
    Exit;

  if Sender = DBG then
  begin
    FModule.PrepareCanvas(Column, Sender);
  end
  else
  if (Sender = gridChild1) and (Assigned(gridChild1.DataSource)) then
    FModule.Submodules[0].PrepareCanvas(Column, Sender)
  else
  if (Sender = gridChild2) and (Assigned(gridChild2.DataSource)) then
    FModule.Submodules[1].PrepareCanvas(Column, Sender)
  else
  if (Sender = gridChild3) and (Assigned(gridChild3.DataSource)) then
    FModule.Submodules[2].PrepareCanvas(Column, Sender)
  else
  if (Sender = gridChild4) and (Assigned(gridChild4.DataSource)) then
    FModule.Submodules[3].PrepareCanvas(Column, Sender)
  else
  if (Sender = gridChild5) and (Assigned(gridChild5.DataSource)) then
    FModule.Submodules[4].PrepareCanvas(Column, Sender)
  else
  if (Sender = gridChild6) and (Assigned(gridChild6.DataSource)) then
    FModule.Submodules[5].PrepareCanvas(Column, Sender)
  else
  if (Sender = gridChild7) and (Assigned(gridChild7.DataSource)) then
    FModule.Submodules[6].PrepareCanvas(Column, Sender);

  // Here you choose what column will be affected (the columns of the DBGrid not SQL).
  //if Column.Field.DataType in [ftMemo,ftWideMemo] then
  //begin
  //  // The next is not neccesary but you can use it to adjust your text appearance.
  //  // you can change colors, font, size, as well other parameters.
  //  MyTextStyle := TDBGrid(Sender).Canvas.TextStyle;
  //  MyTextStyle.SingleLine := False;
  //  MyTextStyle.Wordbreak  := False;
  //  MyTextStyle.Layout := tlTop;
  //  TDBGrid(Sender).Canvas.TextStyle := MyTextStyle;
  //
  //  // Here how to show any text:
  //  // just assign an event procedure to OnGetText of the Field.
  //  //Column.Field.OnGetText := @DBGridOnGetText;
  //end;
end;

procedure TfrmCustomGrid.dbgRecycleDrawCell(Sender: TObject; aCol, aRow: Integer; aRect: TRect; aState: TGridDrawState);
const
  CellPadding = 6;
  LineHeight = 20;

  // Truncate text with a trailing ellipsis if it doesn't fit in AMaxWidth
  function EllipsisText(ACanvas: TCanvas; const AText: String; AMaxWidth: Integer): String;
  begin
    Result := AText;
    if ACanvas.TextWidth(Result) <= AMaxWidth then
      Exit;
    while (Length(Result) > 0) and (ACanvas.TextWidth(Result + '...') > AMaxWidth) do
      Delete(Result, Length(Result), 1);
    Result := Result + '...';
  end;

var
  Grid: TDrawGrid;
  RText: TRect;
  TextTop: Integer;
  Item: TRecycleItem;
begin
  Grid := TDrawGrid(Sender);

  if (aCol < 1) then
    Exit;
  if (aRow < 0) or (aRow >= FRecycleList.Count) then
    Exit;
  Item := FRecycleList[aRow];

  // Background (highlight for selected row)
  if gdSelected in aState then
  begin
    Grid.Canvas.Brush.Color := clHighlight;
    Grid.Canvas.Font.Color := clHighlightText;
  end
  else
  begin
    Grid.Canvas.Brush.Color := clWindow;
    Grid.Canvas.Font.Color := clWindowText;
  end;
  Grid.Canvas.FillRect(aRect);

  // Square thumbnail filling the row height on the left, metadata on the right
  RText := Rect(aRect.Left + CellPadding, aRect.Top + CellPadding, aRect.Right - CellPadding, aRect.Bottom - CellPadding);

  // Metadata (everything except Subtitle), drawn to the right of the thumbnail
  Grid.Canvas.Font.Bold := True;
  Grid.Canvas.TextOut(RText.Left, RText.Top, EllipsisText(Grid.Canvas, Item.RecordName, RText.Width));
  Grid.Canvas.Font.Bold := False;
  TextTop := RText.Top + LineHeight;

  Grid.Canvas.TextOut(RText.Left, TextTop, EllipsisText(Grid.Canvas,
    Trim(Item.RecordDate) + ' • ID # ' + IntToStr(Item.RecordID), RText.Width));
end;

procedure TfrmCustomGrid.dbgRecycleSelectCell(Sender: TObject; aCol, aRow: Integer; var CanSelect: Boolean);
begin
  if (qRecycle.Active) and (dbgRecycle.RowCount > 0) then
    qRecycle.RecNo := aRow + 1;
end;

procedure TfrmCustomGrid.DBGSelectEditor(Sender: TObject; Column: TColumn; var Editor: TWinControl);
begin
  if isOpening or isClosing then
    Exit;

  if not Assigned(Column) or not Assigned(Column.Field) then
    Exit;

  case Column.Field.DataType of
    ftMemo:
      begin
        if (cellMemo = nil) then
        begin
          cellMemo := TStringMemoEditor.Create(Self);
          cellMemo.Parent := (Sender as TDBGrid);
          cellMemo.ScrollBars := ssAutoVertical;
          cellMemo.Visible := False;
        end;
        Editor := cellMemo;
      end;
  end;

end;

procedure TfrmCustomGrid.DrawJsonTags(ACanvas: TCanvas; const ARect: TRect; const JsonText: String; Selected: Boolean);
var
  Arr: TJSONArray;
  i: Integer;
  X, Y: Integer;
  TagRect: TRect;
  S, OverflowText: String;
  TagWidth: Integer;
  HiddenCount: Integer;
  BgColor, FontColor: TColor;

  function CalcTagWidth(const Text: String): Integer;
  begin
    Result := ACanvas.TextWidth(Text) + 12;
  end;

begin
  if JsonText = '' then Exit;

  //if Selected then
  //begin
  //  BgColor := clHighlight;
  //  FontColor := clHighlightText;
  //end
  //else
  //if IsDarkModeEnabled then
  //begin
    BgColor := ActiveTheme.Categorical.Anil.Background;
    FontColor := ActiveTheme.Categorical.Anil.Foreground;
  //end
  //else
  //begin
  //  BgColor := $00E6E6E6;
  //  FontColor := clBlack;
  //end;

  Arr := GetJSON(JsonText) as TJSONArray;
  try
    X := ARect.Left + 3;
    Y := ARect.Top + 2;
    HiddenCount := 0;

    for i := 0 to Arr.Count - 1 do
    begin

      S := TranslateSightingJsonValue(Arr.Strings[i]);
      TagWidth := CalcTagWidth(S);

      if X + TagWidth > ARect.Right - 3 then
      begin
        HiddenCount := Arr.Count - i;
        Break;
      end;

      TagRect := Rect(X, Y, X + TagWidth, ARect.Bottom - 2);

      ACanvas.Brush.Color := BgColor;
      ACanvas.Pen.Color := BgColor;
      ACanvas.RoundRect(TagRect.Left, TagRect.Top, TagRect.Right, TagRect.Bottom, 8, 8);

      ACanvas.Font.Color := FontColor;

      ACanvas.TextOut(TagRect.Left + 6, TagRect.Top +
        ((TagRect.Bottom - TagRect.Top - ACanvas.TextHeight(S)) div 2), S);

      Inc(X, TagWidth + 4);
    end;

    if HiddenCount > 0 then
    begin
      OverflowText := Format('+%d', [HiddenCount]);
      TagWidth := CalcTagWidth(OverflowText);

      if X + TagWidth <= ARect.Right - 2 then
      begin
        TagRect := Rect(X, Y, X + TagWidth, ARect.Bottom - 2);

        ACanvas.Brush.Color := BgColor;
        ACanvas.Pen.Color := BgColor;

        ACanvas.RoundRect(TagRect.Left, TagRect.Top, TagRect.Right, TagRect.Bottom, 8, 8);

        ACanvas.Font.Color := clWhite;

        ACanvas.TextOut(TagRect.Left + 6, TagRect.Top +
            ((TagRect.Bottom - TagRect.Top - ACanvas.TextHeight(OverflowText)) div 2), OverflowText);
      end;
    end;
  finally
    Arr.Free;
  end;
end;

procedure TfrmCustomGrid.dsAudiosDataChange(Sender: TObject; Field: TField);
begin
  UpdateAudioButtons(qAudios);
  {$IFDEF DEBUG}
  LogDebug('Param: ' + qAudios.Params[0].Name + ' ' + qAudios.Params[0].AsString);
  {$ENDIF}
end;

procedure TfrmCustomGrid.dsAudiosStateChange(Sender: TObject);
begin
  UpdateAudioButtons(qAudios);
end;

procedure TfrmCustomGrid.dsDocsDataChange(Sender: TObject; Field: TField);
begin
  UpdateDocButtons(qDocs);
  {$IFDEF DEBUG}
  LogDebug('Param: ' + qDocs.Params[0].Name + ' ' + qDocs.Params[0].AsString);
  {$ENDIF}
end;

procedure TfrmCustomGrid.dsDocsStateChange(Sender: TObject);
begin
  UpdateDocButtons(qDocs);
end;

procedure TfrmCustomGrid.dsImagesDataChange(Sender: TObject; Field: TField);
begin
  UpdateImageButtons(qImages);
  {$IFDEF DEBUG}
  LogDebug('Param: ' + qImages.Params[0].Name + ' ' + qImages.Params[0].AsString);
  {$ENDIF}
end;

procedure TfrmCustomGrid.dsImagesStateChange(Sender: TObject);
begin
  UpdateImageButtons(qImages);
end;

procedure TfrmCustomGrid.dsLink1DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(0);
end;

procedure TfrmCustomGrid.dsLink1StateChange(Sender: TObject);
begin
  if Assigned(dsLink1.DataSet) and (nbChilds.PageIndex = 0) then
    UpdateChildButtons(dsLink1.DataSet);
end;

procedure TfrmCustomGrid.dsLink2DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(1);
end;

procedure TfrmCustomGrid.dsLink2StateChange(Sender: TObject);
begin
  if Assigned(dsLink2.DataSet) and (nbChilds.PageIndex = 1) then
    UpdateChildButtons(dsLink2.DataSet);
end;

procedure TfrmCustomGrid.dsLink3DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(2);
end;

procedure TfrmCustomGrid.dsLink3StateChange(Sender: TObject);
begin
  if Assigned(dsLink3.DataSet) and (nbChilds.PageIndex = 2) then
    UpdateChildButtons(dsLink3.DataSet);
end;

procedure TfrmCustomGrid.dsLink4DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(3);
  if FChildTable = tbProjectBudgets then
    UpdateChildRightPanel;
end;

procedure TfrmCustomGrid.dsLink4StateChange(Sender: TObject);
begin
  if Assigned(dsLink4.DataSet) and (nbChilds.PageIndex = 3) then
    UpdateChildButtons(dsLink4.DataSet);
end;

procedure TfrmCustomGrid.dsLink5DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(4);
end;

procedure TfrmCustomGrid.dsLink5StateChange(Sender: TObject);
begin
  if Assigned(dsLink5.DataSet) and (nbChilds.PageIndex = 4) then
    UpdateChildButtons(dsLink5.DataSet);
end;

procedure TfrmCustomGrid.dsLink6DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(5);
end;

procedure TfrmCustomGrid.dsLink6StateChange(Sender: TObject);
begin
  if Assigned(dsLink6.DataSet) and (nbChilds.PageIndex = 5) then
    UpdateChildButtons(dsLink6.DataSet);
end;

procedure TfrmCustomGrid.dsLink7DataChange(Sender: TObject; Field: TField);
begin
  HandleChildDataChange(6);
end;

procedure TfrmCustomGrid.dsLink7StateChange(Sender: TObject);
begin
  if Assigned(dsLink7.DataSet) and (nbChilds.PageIndex = 6) then
    UpdateChildButtons(dsLink7.DataSet);
end;

procedure TfrmCustomGrid.dsLinkDataChange(Sender: TObject; Field: TField);
begin
  LoadRecordRow;

  if mapGeo.Active and (pSide.Visible) and (cpSide.ActivePageComponent = cardMap) then
    RefreshMap;

  UpdateChildBar;
  UpdateChildRightPanel;

  TimerRecordUpdate.Enabled := False;

  FImageList.Clear;
  gridImages.RowCount := 0;
  gridImages.Invalidate;

  TimerRecordUpdate.Enabled := True;
end;

procedure TfrmCustomGrid.dsLinkStateChange(Sender: TObject);
begin
  if Assigned(dsLink.DataSet) then
    UpdateButtons(dsLink.DataSet);

  sbEmptyAddCountries.Visible := FTableType = tbGazetteer;
  pEmptyQuery.Visible := dsLink.DataSet.IsEmpty;

  UpdateChildBar;
end;

procedure TfrmCustomGrid.dsRecycleStateChange(Sender: TObject);
begin
  UpdateRecycleButtons(qRecycle);
end;

procedure TfrmCustomGrid.dsVideosDataChange(Sender: TObject; Field: TField);
begin
  UpdateVideoButtons(qVideos);
  {$IFDEF DEBUG}
  LogDebug('Param: ' + qVideos.Params[0].Name + ' ' + qVideos.Params[0].AsString);
  {$ENDIF}
end;

procedure TfrmCustomGrid.dsVideosStateChange(Sender: TObject);
begin
  UpdateVideoButtons(qVideos);
end;

procedure TfrmCustomGrid.eAddChildClick(Sender: TObject);
begin
  QuickAddChild;
end;

procedure TfrmCustomGrid.eAddChildKeyPress(Sender: TObject; var Key: char);
begin
  QuickAddChild(Key);
  Key := #0;
end;

procedure TfrmCustomGrid.eCycleCodeFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  MoltCycleDialog(eCycleCodeFilter);
end;

procedure TfrmCustomGrid.eCycleCodeFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eCycleCodeFilter.Clear;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eEggFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbEggs, eEggFilter, FEggKeyFilter);
end;

procedure TfrmCustomGrid.eEggFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbEggs, eEggFilter, FEggKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eEggFilter.Clear;
    FEggKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eExpeditionFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbExpeditions, eExpeditionFilter, FExpeditionKeyFilter);
end;

procedure TfrmCustomGrid.eExpeditionFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbExpeditions, eExpeditionFilter, FExpeditionKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eExpeditionFilter.Clear;
    FExpeditionKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eHowAgedFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  HowAgedDialog(eHowAgedFilter);
end;

procedure TfrmCustomGrid.eHowAgedFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eHowAgedFilter.Clear;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eHowSexedFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  HowAgedDialog(eHowSexedFilter);
end;

procedure TfrmCustomGrid.eHowSexedFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eHowSexedFilter.Clear;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eIndividualFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbIndividuals, eIndividualFilter, FIndividualKeyFilter);
end;

procedure TfrmCustomGrid.eIndividualFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbIndividuals, eIndividualFilter, FIndividualKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eIndividualFilter.Clear;
    FIndividualKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eInstitutionFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbInstitutions, eInstitutionFilter, FInstitutionKeyFilter);
end;

procedure TfrmCustomGrid.eInstitutionFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbInstitutions, eInstitutionFilter, FInstitutionKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eInstitutionFilter.Clear;
    FInstitutionKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eMethodFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbMethods, eMethodFilter, FMethodKeyFilter);
end;

procedure TfrmCustomGrid.eMethodFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbMethods, eMethodFilter, FMethodKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eMethodFilter.Clear;
    FMethodKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eMoltLimitsFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  MoltLimitsDialog(eMoltLimitsFilter);
end;

procedure TfrmCustomGrid.eMoltLimitsFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eMoltLimitsFilter.Clear;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eNestFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbNests, eNestFilter, FNestKeyFilter);
end;

procedure TfrmCustomGrid.eNestFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbNests, eNestFilter, FNestKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eNestFilter.Clear;
    FNestKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.ePersonFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbPeople, ePersonFilter, FPersonKeyFilter);
end;

procedure TfrmCustomGrid.ePersonFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbPeople, ePersonFilter, FPersonKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    ePersonFilter.Clear;
    FPersonKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.ePlantFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbBotanicTaxa, ePlantFilter, FPlantKeyFilter);
end;

procedure TfrmCustomGrid.ePlantFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbBotanicTaxa, ePlantFilter, FPlantKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    ePlantFilter.Clear;
    FPlantKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eProjectFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbProjects, eProjectFilter, FProjectKeyFilter);
end;

procedure TfrmCustomGrid.eProjectFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbProjects, eProjectFilter, FProjectKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eProjectFilter.Clear;
    FProjectKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eSamplingPlotFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbSamplingPlots, eSamplingPlotFilter, FSamplingPlotKeyFilter);
end;

procedure TfrmCustomGrid.eSamplingPlotFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbSamplingPlots, eSamplingPlotFilter, FSamplingPlotKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eSamplingPlotFilter.Clear;
    FSamplingPlotKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.eSearchChange(Sender: TObject);
begin
  TimerFind.Enabled := False;
  TimerFind.Enabled := True;

  sbClearSearch.Visible := Length(eSearch.Text) > 0;
end;

procedure TfrmCustomGrid.eSearchEnter(Sender: TObject);
begin
  if xSettings.FirstSearchUse then
  begin
    ShowOnboardingBig(obtSearch);
    xSettings.FirstSearchUse := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstSearchUse', False);
  end;

  if eSearch.Text = EmptyStr then
    pSearch.Width := ClientWidth div 4;
  if IsDarkModeEnabled then
  begin
    pSearch.Background.Color := ActiveTheme.Background.SolidBase;
    pSearch.Border.Color := ActiveTheme.AccentPalette.Dark1; //clSolidBGTertiaryDark;
  end
  else
  begin
    pSearch.Background.Color := clWhite;
    pSearch.Border.Color := ActiveTheme.AccentFill.Tertiary;
  end;
  eSearch.Color := pSearch.Background.Color;
  sbClearSearch.StateNormal.Color := pSearch.Background.Color;
end;

procedure TfrmCustomGrid.eSearchExit(Sender: TObject);
begin
  if eSearch.Text = EmptyStr then
    pSearch.Width := 148;
  if IsDarkModeEnabled then
  begin
    pSearch.Background.Color := ActiveTheme.Background.ControlDefault;
    pSearch.Border.Color := ActiveTheme.Background.SolidSecondary;
  end
  else
  begin
    pSearch.Background.Color := ActiveTheme.Background.CardSecondary;
    pSearch.Border.Color := ActiveTheme.Border.Default;
  end;
  pSearch.Border.Width := 1;
  eSearch.Color := pSearch.Background.Color;
  sbClearSearch.StateNormal.Color := pSearch.Background.Color;
end;

procedure TfrmCustomGrid.eSurveyFilterButtonClick(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  FindDlg(tbSurveys, eSurveyFilter, FSurveyKeyFilter);
end;

procedure TfrmCustomGrid.eSurveyFilterKeyPress(Sender: TObject; var Key: char);
begin
  if not FCanToggle then
    Exit;

  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbSurveys, eSurveyFilter, FSurveyKeyFilter, Key);
    Key := #0;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    eSurveyFilter.Clear;
    FSurveyKeyFilter := 0;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  TimerChildUpdate.Enabled := False;
  TimerRecordUpdate.Enabled := False;
  TimerUpdate.Enabled := False;
  //TimerFind.Enabled := False;

  // Save the columns layout
  SaveColumnsConfig;

  // Close the datasets
  if qRecycle.Active then
    qRecycle.Close;

  if Assigned(dsLink7.DataSet) then
    dsLink7.DataSet.Close;
  if Assigned(dsLink6.DataSet) then
    dsLink6.DataSet.Close;
  if Assigned(dsLink5.DataSet) then
    dsLink5.DataSet.Close;
  if Assigned(dsLink4.DataSet) then
    dsLink4.DataSet.Close;
  if Assigned(dsLink3.DataSet) then
    dsLink3.DataSet.Close;
  if Assigned(dsLink2.DataSet) then
    dsLink2.DataSet.Close;
  if Assigned(dsLink1.DataSet) then
    dsLink1.DataSet.Close;

  if Assigned(dsLink.DataSet) then
    dsLink.DataSet.Close;

  //tvTaxaFilter.BeginUpdate;
  //try
  //  tvTaxaFilter.Clear;
  //finally
  //  tvTaxaFilter.EndUpdate;
  //end;

  LogEvent(leaClose, Caption);

  CloseAction := caFree;
end;

procedure TfrmCustomGrid.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  { If editing when isClosing, ask what the user want to do }
  if (dsLink.State in [dsInsert, dsEdit]) then
  begin
    case MessageDlg(rsModificationsNotSaved, rsPostBeforeClosePrompt, mtConfirmation,
      mbYesNoCancel, 0, mbCancel) of
      { Save modifications and close }
      mrYes:
        begin
          sbSaveRecordClick(nil);
          CanClose := True;
        end;
      { Cancel modifications and close }
      mrNo:
        begin
          sbCancelRecordClick(nil);
          CanClose := True;
        end;
      { Do not close }
      mrCancel:
        CanClose := False;
    end;
  end;
end;

procedure TfrmCustomGrid.FormCreate(Sender: TObject);
begin
  FCanToggle := False;
  FReportPageSize := xpsA4;
  FReportPageOrientation := xpoLandscape;
  FReportColorTheme := xrtBrand;
  FMasterTotal := -1;
  isFiltered := False;
  oldAutoSizeCols := False;
  oldSidePanel := False;
  oldSideIndex := -1;

  // Initialize the filter trees
  tvTaxaFilter.NodeDataSize := SizeOf(PTaxonNodeData);
  tvSiteFilter.NodeDataSize := SizeOf(PSiteNodeData);
  tvDateFilter.NodeDataSize := SizeOf(PDateNodeData);

  // Initialize the attached images list
  FImageList := TAttachedImageList.Create(True);
  FRecycleList := TRecycleList.Create(True);

  // Initialize the child tabs
  panelTabs := specialize TFPGList<TCustomPanelTab>.Create;

  FThumbManager := TThumbnailManager.Create;
  FThumbManager.OnThumbnailReady := @OnThumbnailReadyEvent;

  //cellMemo.Tag := -1;

  {$IFDEF DEBUG}PerfMark('FormCreate: lists/managers');{$ENDIF}
  // Open reports data module
  if not Assigned(DMR) then
    DMR := TDMR.Create(nil);
  {$IFDEF DEBUG}PerfMark('FormCreate: TDMR.Create');{$ENDIF}
  if not Assigned(DMS) then
    DMS := TDMS.Create(nil);
  {$IFDEF DEBUG}PerfMark('FormCreate: TDMS.Create');{$ENDIF}
  if not Assigned(DMI) then
    DMI := TDMI.Create(nil);
  {$IFDEF DEBUG}PerfMark('FormCreate: TDMI.Create');{$ENDIF}
  if not Assigned(DMB) then
    DMB := TDMB.Create(nil);
  {$IFDEF DEBUG}PerfMark('FormCreate: TDMB.Create');{$ENDIF}
end;

procedure TfrmCustomGrid.FormDestroy(Sender: TObject);
var
  PanelTab: TCustomPanelTab;
begin
  // Unsubscribe events
  EventBus.Unsubscribe(evGazetteerChanged, @OnGazetteerFilterChanged);
  EventBus.Unsubscribe(evMethodCategoryChanged, @OnMethodCategoryFilterChanged);
  EventBus.Unsubscribe(evAutoAdjustColumnsChanged, @OnAutoAdjustColumnsChanged);
  EventBus.Unsubscribe(evDefaultRowHeightChanged, @OnDefaultRowHeightChanged);

  //if Assigned(DMI) then
  //  FreeAndNil(DMI);
  //if Assigned(DMB) then
  //  FreeAndNil(DMB);

  // Destroy the child tabs
  for PanelTab in panelTabs do
    PanelTab.Free;
  panelTabs.Free;

  FImageList.Free;
  FRecycleList.Free;
  FThumbManager.Free;
  FreeAndNil(FReportRenderers);

  FreeAndNil(FSearch);

  FreeAndNil(FModule);
end;

procedure TfrmCustomGrid.FormDropFiles(Sender: TObject; const FileNames: array of string);
var
  i: Integer;
  Ext: String;
  FAttachment: TMediaAttachment;
  SupportedDocs: TStringList;
  importingMediaTypes, unsupportedMedia: TAttachMediaTypes;
begin
  if not (CanInsertTable(FTableType)) then
    Exit;

  if (FModule.SupportedMedia = []) then
  begin
    MsgDlg(rsTitleInformation, rsModuleDoesNotSupportAttachments, mtInformation);
    Exit;
  end;

  SupportedDocs := TStringList.Create;
  try
    // Merge the supported documents list
    SupportedDocs.AddStrings(TEXT_EXTENSIONS);
    SupportedDocs.AddStrings(SPREADSHEET_EXTENSIONS);
    SupportedDocs.AddStrings(PRESENTATION_EXTENSIONS);
    SupportedDocs.AddStrings(SCRIPT_EXTENSIONS);
    SupportedDocs.AddStrings(WEBPAGE_EXTENSIONS);
    SupportedDocs.AddStrings(SOURCE_CODE_EXTENSIONS);
    SupportedDocs.AddStrings(INTEROPERABLE_EXTENSIONS);
    SupportedDocs.AddStrings(GIS_EXTENSIONS);
    SupportedDocs.AddStrings(VECTORIAL_EXTENSIONS);
    SupportedDocs.AddStrings(DATABASE_EXTENSIONS);
    SupportedDocs.AddStrings(ARCHIVE_EXTENSIONS);
    SupportedDocs.AddStrings(BIBLIOGRAPHY_EXTENSIONS);
    SupportedDocs.AddStrings(STATISTIC_EXTENSIONS);
    SupportedDocs.AddStrings(BIOINFORMATIC_EXTENSIONS);
    SupportedDocs.AddStrings(METADATA_EXTENSIONS);
    SupportedDocs.AddStrings(EBOOK_EXTENSIONS);
    SupportedDocs.AddStrings(NOTES_EXTENSIONS);
    SupportedDocs.AddStrings(UNSUPPORTED_IMAGE_EXTENSIONS);

    // Get media types to be imported
    importingMediaTypes := [];
    dlgLoading.Show;
    try
      Ext := EmptyStr;
      dlgLoading.UpdateProgress(rsProgressPreparing, -1);
      for i := 0 to Length(FileNames) - 1 do
      begin
        Ext := LowerCase(ExtractFileExt(FileNames[i]));

        if (Ext in SUPPORTED_IMAGE_EXTENSIONS) then
          importingMediaTypes := importingMediaTypes + [amtImages]
        else
        if (Ext in SUPPORTED_AUDIO_EXTENSIONS) then
          importingMediaTypes := importingMediaTypes + [amtAudios]
        else
        if (Ext in SUPPORTED_VIDEO_EXTENSIONS) then
          importingMediaTypes := importingMediaTypes + [amtVideos]
        else
        if (SupportedDocs.IndexOf(Ext) <> -1) then
          importingMediaTypes := importingMediaTypes + [amtDocuments];

        Application.ProcessMessages;
      end;
    finally
      dlgLoading.Hide;
    end;

    // Check if there are unsupported files in the current module
    unsupportedMedia := importingMediaTypes - FModule.SupportedMedia;
    if unsupportedMedia <> [] then
    begin
      MsgDlg(rsTitleInformation, rsModuleDoesNotSupportSomeFilesBeingAttached, mtInformation);
      Exit;
    end;

    // Show media attachment dialog
    FAttachment := AttachMediaDlg(FTableType, importingMediaTypes);
    // If the attachment was cancelled
    if (FAttachment.Loaded = False) then
      Exit;

    // Show progress dialog
    dlgProgress := TdlgProgress.Create(nil);
    try
      dlgProgress.Show;
      dlgProgress.Title := rsImportFilesTitle;
      dlgProgress.Text := rsProgressPreparing;
      dlgProgress.Max := Length(FileNames);
      stopProcess := False;
      Application.ProcessMessages;
      if not DMM.sqlTrans.Active then
        DMM.sqlCon.StartTransaction;
      try
        Ext := EmptyStr;
        for i := 0 to Length(FileNames) - 1 do
        begin
          dlgProgress.Text := Format(rsProgressImportFiles, [i + 1, Length(FileNames)]);

          Ext := LowerCase(ExtractFileExt(FileNames[i]));

          // Import media by type
          if (sbShowImages.Visible) and (Ext in SUPPORTED_IMAGE_EXTENSIONS) then
            AddImage(FileNames[i], FAttachment)
          else
          if (sbShowAudio.Visible) and (Ext in SUPPORTED_AUDIO_EXTENSIONS) then
            AddAudio(FileNames[i], FAttachment)
          else
          if (sbShowVideos.Visible) and (Ext in SUPPORTED_VIDEO_EXTENSIONS) then
            AddVideo(FileNames[i], FAttachment)
          else
          if (sbShowDocs.Visible) and (SupportedDocs.IndexOf(Ext) <> -1) then
            AddDocument(FileNames[i], FAttachment);

          dlgProgress.Position := i + 1;
          Application.ProcessMessages;
          if stopProcess then
            Break;
        end;
        if stopProcess then
          DMM.sqlTrans.RollbackRetaining
        else
          DMM.sqlTrans.CommitRetaining;
      except
        DMM.sqlTrans.RollbackRetaining;
        raise;
      end;
      dlgProgress.Text := rsProgressFinishing;
      dlgProgress.Position := Length(FileNames);
      Application.ProcessMessages;
      stopProcess := False;

      qImages.Refresh;
      qAudios.Refresh;
      qVideos.Refresh;
      qDocs.Refresh;
    finally
      dlgProgress.Close;
      FreeAndNil(dlgProgress);
    end;
  finally
    FreeAndNil(SupportedDocs);
  end;
end;

procedure TfrmCustomGrid.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  //{ NEXT TAB = Ctrl + . }
  //if ([ssCtrl] = Shift) and (Key = VK_OEM_PERIOD) then
  //begin
  //  Key := 0;
  //  if (dsLink.State in [dsInsert, dsEdit]) then
  //    Exit;
  //
  //  if frmMain.pmtNextTab.Enabled then
  //    frmMain.pmtNextTabClick(nil);
  //end;
  //{ PRIOR TAB = Ctrl + , }
  //if ([ssCtrl] = Shift) and (Key = VK_OEM_COMMA) then
  //begin
  //  Key := 0;
  //  if (dsLink.State in [dsInsert, dsEdit]) then
  //    Exit;
  //
  //  if frmMain.pmtPriorTab.Enabled then
  //    frmMain.pmtPriorTabClick(nil);
  //end;
  { NEW BATCH = Ctrl + B }
  if ([ssCtrl] = Shift) and (Key = Ord('B')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if sbInsertBatch.Visible then
      sbInsertBatchClick(nil);
  end;
  { FIND = Ctrl + F }
  if ([ssCtrl] = Shift) and (Key = Ord('F')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if eSearch.CanSetFocus then
      eSearch.SetFocus;
    //if frmMain.eSearch.CanSetFocus then
    //  frmMain.eSearch.SetFocus;
  end;
  { SHOW/HIDE RELATED PANEL = Ctrl + J }
  if ([ssCtrl] = Shift) and (Key = Ord('J')) then
  begin
    Key := 0;
    //if (dsLink.State in [dsInsert, dsEdit]) then
    //  Exit;

    { #todo : Show/hide related panel }
  end;
  { QUICK ENTRY = Ctrl + Q }
  if ([ssCtrl] = Shift) and (Key = Ord('Q')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    sbQuickEntryClick(nil);
  end;
  { SHOW QUICK FILTERS = Ctrl + Shift + F }
  if ([ssCtrl, ssShift] = Shift) and (Key = Ord('F')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if sbShowQuickFilters.Enabled then
    begin
      sbShowQuickFilters.Down := True;
      sbShowRecordClick(sbShowQuickFilters);
    end;
  end;
  { SHOW IMAGES = Ctrl + Alt + I }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('I')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShowImages.Visible) and (sbShowImages.Enabled) then
    begin
      sbShowImages.Down := True;
      sbShowRecordClick(sbShowImages);
    end;
  end;
  { SHOW AUDIO RECORDINGS = Ctrl + Alt + A }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('A')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShowAudio.Visible) and (sbShowAudio.Enabled) then
    begin
      sbShowAudio.Down := True;
      sbShowRecordClick(sbShowAudio);
    end;
  end;
  { SHOW VIDEOS = Ctrl + Alt + V }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('V')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShowVideos.Visible) and (sbShowVideos.Enabled) then
    begin
      sbShowVideos.Down := True;
      sbShowRecordClick(sbShowVideos);
    end;
  end;
  { SHOW DOCUMENTS = Ctrl + Alt + D }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('D')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShowDocs.Visible) and (sbShowDocs.Enabled) then
    begin
      sbShowDocs.Down := True;
      sbShowRecordClick(sbShowDocs);
    end;
  end;
  { SHOW MAP = Ctrl + Alt + M }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('M')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShowMap.Visible) and (sbShowMap.Enabled) then
    begin
      sbShowMap.Down := True;
      sbShowRecordClick(sbShowMap);
    end;
  end;
  { SHOW SUMMARY = Ctrl + Alt + L }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('L')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShowSummary.Visible) and (sbShowSummary.Enabled) then
    begin
      sbShowSummary.Down := True;
      sbShowRecordClick(sbShowSummary);
    end;
  end;
  { QUICK EXPORT = Ctrl + Alt + E }
  if ([ssCtrl, ssAlt] = Shift) and (Key = Ord('E')) then
  begin
    Key := 0;
    if (dsLink.State in [dsInsert, dsEdit]) then
      Exit;

    if (sbShareRecords.Visible) and (sbShareRecords.Enabled) then
    begin
      sbShareRecordsClick(nil);
    end;
  end;
end;

procedure TfrmCustomGrid.FormKeyPress(Sender: TObject; var Key: char);
begin
  if (Key = #27) then     { <ESC> key }
  begin
    if (dsLink.DataSet.State in [dsInsert, dsEdit]) then
    begin
      { CANCEL }
      sbCancelRecordClick(nil);
    end;
    Key := #0;
  end;
end;

procedure TfrmCustomGrid.FormResize(Sender: TObject);
begin
  pSide.Width := Round((ClientWidth - pSideToolbar.Width) * FSidePanelFactor);
end;

procedure TfrmCustomGrid.FormShow(Sender: TObject);
begin
  {$IFDEF DEBUG}PerfMark('FormShow: start (gap since FormCreate/ShowFormInPage)');{$ENDIF}
  if IsDarkModeEnabled then
    ApplyDarkMode;
  {$IFDEF DEBUG}PerfMark('FormShow: ApplyDarkMode');{$ENDIF}

  // Initialize module
  CreateModules;
  {$IFDEF DEBUG}PerfMark('FormShow: CreateModules');{$ENDIF}

  FSearch := TCustomSearch.Create(FTableType);

  mapGeo.CachePath := IncludeTrailingPathDelimiter(ConcatPaths([AppDataDir, 'map-cache']));
  mapGeo.Engine.JobQueue.OnIdle := @OnMapLoaded;
  mapGeo.Engine.OnTileDownloaded := @OnMapLoading;


  { Resize panels }
  pSide.Visible := False;
  scrollFilter.VertScrollBar.Position := 0;
  FSidePanelFactor := pSide.Width / (ClientWidth - pSideToolbar.Width);
  FChildPanelFactor := 0.4;
  pChild.Height := Round((pClient.Height - SplitChild.Height) * FChildPanelFactor);
  UpdateRowHeights;
  {$IFDEF DEBUG}PerfMark('FormShow: map/panels/UpdateRowHeights');{$ENDIF}
  Application.ProcessMessages;
  {$IFDEF DEBUG}PerfMark('FormShow: ProcessMessages');{$ENDIF}

  { Load datasources }
  SetModule;
  {$IFDEF DEBUG}PerfMark('FormShow: SetModule (total)');{$ENDIF}

  // Use a timer to load the rest to speed up opening
  TimerOpen.Enabled := True;
  //TimerUpdate.Enabled := True;

  // Subscribe events
  EventBus.Subscribe(evAutoAdjustColumnsChanged, @OnAutoAdjustColumnsChanged);
  EventBus.Subscribe(evDefaultRowHeightChanged, @OnDefaultRowHeightChanged);
  if (fufSites in FModule.FilterUiFlags) then
    EventBus.Subscribe(evGazetteerChanged, @OnGazetteerFilterChanged);
  if (fufCategory in FModule.FilterUiFlags) then
    EventBus.Subscribe(evMethodCategoryChanged, @OnMethodCategoryFilterChanged);
end;

function TfrmCustomGrid.GetChildDataSet: TDataSet;
begin
  Result := nil;

  if FModule.Submodules.Count > 0 then
  begin
    Result := FModule.Submodules[nbChilds.PageIndex].DataSet;
  end;
end;

procedure TfrmCustomGrid.GetColumns;
var
  i: Integer;
begin
  //LoadColumnsConfig;

  gridColumns.RowCount := dsLink.DataSet.Fields.Count + 1;

  for i := 0 to dsLink.DataSet.Fields.Count - 1 do
  begin
    gridColumns.Cells[2, i + 1] := dsLink.DataSet.Fields[i].DisplayName;
    gridColumns.Cells[3, i + 1] := IntToStr(dsLink.DataSet.Fields[i].DisplayWidth);
    if dsLink.DataSet.Fields[i].Visible then
      gridColumns.Cells[1, i + 1] := '1'
    else
      gridColumns.Cells[1, i + 1] := '0';
  end;

  gridColumns.ColWidths[0] := 40;
end;

procedure TfrmCustomGrid.GetFilters;
begin
  if not FCanToggle then
    Exit;

  FCanToggle := False;

  AddBooleanFilter(FSearch, COL_MARKED_STATUS, rscMarkedStatus, rbMarkedYes.Checked, rbMarkedNo.Checked);

  //FModule.ApplyFilters;

  isFiltered := FSearch.QuickFilters.Count > 0;
  FCanToggle := True;
end;

procedure TfrmCustomGrid.gridAudiosDblClick(Sender: TObject);
begin
  if sbPlayAudio.Enabled then
    sbPlayAudioClick(nil);
end;

procedure TfrmCustomGrid.gridChild1ContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
begin
  if MousePos.Y < TDBGrid(Sender).DefaultRowHeight then
  begin
    //pmColumn.PopUp;
    Handled := True;
  end;
end;

procedure TfrmCustomGrid.gridChild1DblClick(Sender: TObject);
begin
  if sbEditChild.Enabled then
    sbEditChildClick(Sender);
end;

procedure TfrmCustomGrid.gridColumnsCheckboxToggled(Sender: TObject; aCol, aRow: Integer; aState: TCheckboxState);
begin
  if not FCanToggle then
    Exit;

  if aCol = 1 then
  begin
    dsLink.DataSet.Fields[aRow - 1].Visible := aState = cbChecked;

    //SaveColumnsConfig;

    AddGridColumns(FTableType, DBG);
  end;
end;

procedure TfrmCustomGrid.gridColumnsColRowMoved(Sender: TObject; IsColumn: Boolean; sIndex, tIndex: Integer);
begin
  // Moving row
  if not IsColumn then
  begin
    dsLink.DataSet.Close;
    dsLink.DataSet.Fields[sIndex-1].Index := tIndex - 1;
    dsLink.DataSet.Open;

    AddGridColumns(FTableType, DBG);
  end;
end;

procedure TfrmCustomGrid.gridDocsDblClick(Sender: TObject);
begin
  if sbOpenDoc.Enabled then
    sbOpenDocClick(nil);
end;

procedure TfrmCustomGrid.gridDocsDrawColumnCell(Sender: TObject; const Rect: TRect; DataCol: Integer;
  Column: TColumn; State: TGridDrawState);
var
  ImgList: TImageList;
  ImgIndex: Integer;
  ScaleFactor: Single;
  IconSize: Integer;
begin
  ImgIndex := -1;

  if Column.FieldName = COL_DOCUMENT_TYPE then
  begin
    // Get image index from cell value
    case Column.Field.AsString of
      'url': ImgIndex := 0;
      'doc': ImgIndex := 4;
      'spr': ImgIndex := 3;
      'prs': ImgIndex := 5;
      'pdf': ImgIndex := 2;
      'img': ImgIndex := 7;
      'aud': ImgIndex := 8;
      'vid': ImgIndex := 11;
      'cod': ImgIndex := 6;
      'db':  ImgIndex := 9;
      'gis': ImgIndex := 10;
      'oth': ImgIndex := 1;
    end;

    if IsDarkModeEnabled then
      ImgList := DMM.iFilesDark
    else
      ImgList := DMM.iFiles;

    if (ImgIndex >= 0) and (ImgIndex < ImgList.Count) then
    begin
      // Calc scale factor for the screen DPI
      ScaleFactor := Screen.PixelsPerInch / 96; // 96 DPI is the default

      gridDocs.Canvas.FillRect(Rect);

      IconSize := Round(16 * ScaleFactor);

      // Draw image in the cell
      ImgList.DrawForControl(gridDocs.Canvas, Rect.Left + (Rect.Width - IconSize) div 2,
        Rect.Top + (Rect.Height - IconSize) div 2, ImgIndex, 16, gridDocs);
    end;
  end
  else
  begin
    // Draw cell normally
    gridDocs.DefaultDrawColumnCell(Rect, DataCol, Column, State);
  end;
end;

procedure TfrmCustomGrid.gridImagesDblClick(Sender: TObject);
begin
  if sbViewImage.Enabled then
    sbViewImageClick(nil);
end;

procedure TfrmCustomGrid.gridImagesDrawCell(Sender: TObject; aCol, aRow: Integer; aRect: TRect; aState: TGridDrawState);
const
  CellPadding = 6;
  ThumbTextGap = 10;
  LineHeight = 20;

  // Truncate text with a trailing ellipsis if it doesn't fit in AMaxWidth
  function EllipsisText(ACanvas: TCanvas; const AText: String; AMaxWidth: Integer): String;
  begin
    Result := AText;
    if ACanvas.TextWidth(Result) <= AMaxWidth then
      Exit;
    while (Length(Result) > 0) and (ACanvas.TextWidth(Result + '...') > AMaxWidth) do
      Delete(Result, Length(Result), 1);
    Result := Result + '...';
  end;

var
  Grid: TDrawGrid;
  Item: TAttachedImageItem;
  RThumb, RText, SrcRect, ErrRect: TRect;
  ThumbSize, TextTop, SrcSize, ErrHeight: Integer;
  ScaleFactor: Single;
  IconSize: Integer;
  FullFilePath: String;
begin
  Grid := TDrawGrid(Sender);

  if (aRow < 0) or (aRow >= FImageList.Count) then
    Exit;
  Item := FImageList[aRow];
  ScaleFactor := Screen.PixelsPerInch / 96;
  IconSize := Round(20 * ScaleFactor);

  // Background (highlight for selected row)
  if gdSelected in aState then
  begin
    Grid.Canvas.Brush.Color := clHighlight;
    Grid.Canvas.Font.Color := clHighlightText;
  end
  else
  begin
    Grid.Canvas.Brush.Color := clWindow;
    Grid.Canvas.Font.Color := clWindowText;
  end;
  Grid.Canvas.FillRect(aRect);

  // Square thumbnail filling the row height on the left, metadata on the right
  ThumbSize := aRect.Height - (CellPadding * 2);
  RThumb := Rect(aRect.Left + CellPadding, aRect.Top + CellPadding,
    aRect.Left + CellPadding + ThumbSize, aRect.Top + CellPadding + ThumbSize);
  RText := Rect(RThumb.Right + ThumbTextGap, aRect.Top + CellPadding, aRect.Right - CellPadding, aRect.Bottom - CellPadding);

  FullFilePath := CreateAbsolutePath(Item.FileName, xSettings.MediaStorageFolder);

  if (not Item.HasError) and (not Item.ThumbReady) and (not Item.ThumbLoading) then
    FThumbManager.GetThumbnailAsync(FullFilePath, Item.FileHash, Item);

  // Draw the thumbnail, an error badge, or a placeholder
  if Item.ThumbReady and (Item.Thumbnail <> nil) then
  begin
    // Center-crop the source to a square so it fills RThumb without distortion
    SrcSize := Min(Item.Thumbnail.Width, Item.Thumbnail.Height);
    SrcRect := Rect((Item.Thumbnail.Width - SrcSize) div 2, (Item.Thumbnail.Height - SrcSize) div 2,
      (Item.Thumbnail.Width - SrcSize) div 2 + SrcSize, (Item.Thumbnail.Height - SrcSize) div 2 + SrcSize);
    Grid.Canvas.CopyRect(RThumb, Item.Thumbnail.Bitmap.Canvas, SrcRect);
    Grid.Canvas.Pen.Color := clMedGray;
    Grid.Canvas.FrameRect(RThumb);
  end
  else
  begin
    Grid.Canvas.Brush.Color := ActiveTheme.Background.CardDefault;
    Grid.Canvas.Pen.Color := ActiveTheme.Border.Default;
    Grid.Canvas.Rectangle(RThumb);
    if IsDarkModeEnabled then
      iIconsDark.DrawForControl(Grid.Canvas, (RThumb.Right - RThumb.Width div 2) - (IconSize div 2),
        (RThumb.Bottom - RThumb.Height div 2) - (IconSize div 2), 42, 20, Grid)
    else
      iIcons.DrawForControl(Grid.Canvas, (RThumb.Right - RThumb.Width div 2) - (IconSize div 2),
        (RThumb.Bottom - RThumb.Height div 2) - (IconSize div 2), 42, 20, Grid);
  end;

  // Overlay the error icon when the thumbnail is shown but the original file is missing
  if Item.HasError then
  begin
    if IsDarkModeEnabled then
      iIconsDark.DrawForControl(Grid.Canvas, RText.Right - IconSize - 2, RText.Bottom - IconSize - 2, 41, 20, Grid)
    else
      iIcons.DrawForControl(Grid.Canvas, RText.Right - IconSize - 2, RText.Bottom - IconSize - 2, 41, 20, Grid);
  end;

  // Metadata (everything except Subtitle), drawn to the right of the thumbnail
  if gdSelected in aState then
  begin
    Grid.Canvas.Brush.Color := clHighlight;
    Grid.Canvas.Font.Color := clHighlightText;
  end
  else
  begin
    Grid.Canvas.Brush.Color := clWindow;
    Grid.Canvas.Font.Color := clWindowText;
  end;

  Grid.Canvas.Font.Bold := True;
  Grid.Canvas.TextOut(RText.Left, RText.Top, EllipsisText(Grid.Canvas, Item.OriginalName, RText.Width));
  Grid.Canvas.Font.Bold := False;
  TextTop := RText.Top + LineHeight;

  Grid.Canvas.TextOut(RText.Left, TextTop, EllipsisText(Grid.Canvas, Trim(Item.ImageDate + ' ' + Item.ImageTime), RText.Width));
  Inc(TextTop, LineHeight);
  Grid.Canvas.TextOut(RText.Left, TextTop, EllipsisText(Grid.Canvas, Item.ImageType, RText.Width));
  Inc(TextTop, LineHeight);
  Grid.Canvas.TextOut(RText.Left, TextTop, EllipsisText(Grid.Canvas, Item.AuthorName, RText.Width));
  Inc(TextTop, LineHeight);

  if Item.HasError then
  begin
    if (gdSelected in aState) and (not IsDarkModeEnabled) then
      Grid.Canvas.Font.Color := ActiveTheme.System.CriticalBG
    else
      Grid.Canvas.Font.Color := ActiveTheme.System.CriticalFG;
    // Word-wrap the error message, capped to two lines within the remaining space
    ErrRect := Rect(RText.Left, TextTop, RText.Right, RText.Bottom);
    DrawText(Grid.Canvas.Handle, PChar(Item.ErrorMessage), Length(Item.ErrorMessage), ErrRect,
      DT_WORDBREAK or DT_LEFT or DT_NOPREFIX or DT_CALCRECT);
    ErrHeight := Max(ErrRect.Bottom - TextTop, LineHeight * 2);
    ErrRect := Rect(RText.Left, TextTop, RText.Right, TextTop + ErrHeight);
    DrawText(Grid.Canvas.Handle, PChar(Item.ErrorMessage), Length(Item.ErrorMessage), ErrRect,
      DT_WORDBREAK or DT_LEFT or DT_NOPREFIX);
    Inc(TextTop, ErrHeight);
    if gdSelected in aState then
      Grid.Canvas.Font.Color := clHighlightText
    else
      Grid.Canvas.Font.Color := clWindowText;
  end;
end;

procedure TfrmCustomGrid.gridImagesSelectCell(Sender: TObject; aCol, aRow: Integer; var CanSelect: Boolean);
begin
  if (FImageList.Count > 0) then
    qImages.RecNo := aRow + 1;
end;

procedure TfrmCustomGrid.gridRecordDrawCell(Sender: TObject; aCol, aRow: Integer; aRect: TRect;
  aState: TGridDrawState);
var
  Txt: String;
  R, FDrawRect: TRect;
  Flags: Longint;
  Padding, NeededHeight: Integer;
  Field: TField;

  function IsJsonArrayField(AField: TField): Boolean;
  begin
    Result :=
      (AField <> nil) and
      AField.FieldName.EndsWith('_json') and
      (AField.AsString <> '');
  end;

  // gridRecord lists only the visible columns of DBG, so the row index is not the column index
  function FieldOfRow(aRowIndex: Integer): TField;
  var
    k, VisibleIdx: Integer;
  begin
    Result := nil;
    VisibleIdx := 0;
    for k := 0 to DBG.Columns.Count - 1 do
      if DBG.Columns[k].Visible then
      begin
        if VisibleIdx = aRowIndex then
          Exit(DBG.Columns[k].Field);
        Inc(VisibleIdx);
      end;
  end;

begin
  if (ACol = 1) and (ARow >= 0) then
  begin
    Field := FieldOfRow(ARow);

    if Assigned(Field) then
    begin

      { JSON arrays }
      if IsJsonArrayField(Field) then
      begin
        gridRecord.Canvas.FillRect(ARect);

        DrawJsonTags(gridRecord.Canvas, ARect, Field.AsString, gdSelected in aState);

        Exit;
      end;

      { Memo fields }
      if not dsLink.DataSet.IsEmpty
      and (Field.DataType = ftMemo) then
      begin
        Padding := Round(2 * Self.GetCanvasScaleFactor);
        Txt := gridRecord.Cells[ACol, ARow];

        Flags := DT_WORDBREAK or DT_LEFT or DT_NOPREFIX;

        R := ARect;
        InflateRect(R, -Padding, -Padding);

        DrawText(gridRecord.Canvas.Handle, PChar(Txt), Length(Txt), R, Flags or DT_CALCRECT);

        NeededHeight := (R.Bottom - R.Top) + Padding * 2;

        if gridRecord.RowHeights[ARow] < NeededHeight then
          gridRecord.RowHeights[ARow] := NeededHeight;

        gridRecord.Canvas.FillRect(ARect);

        FDrawRect := ARect;
        InflateRect(FDrawRect, -Padding, -Padding);

        DrawText(gridRecord.Canvas.Handle, PChar(Txt), Length(Txt), FDrawRect, Flags);

        Exit;
      end;
    end;
  end;

  gridRecord.DefaultDrawCell(ACol, ARow, ARect, AState);
end;

procedure TfrmCustomGrid.gridRecordPrepareCanvas(Sender: TObject; aCol, aRow: Integer; aState: TGridDrawState);
var
  colField: String;
begin
  colField := gridRecord.Cells[0, ARow];

  if ACol = 1 then
  begin
    if (gridRecord.Cells[1, aRow] = 'True') then
    begin
      gridRecord.Canvas.Font.Color := ActiveTheme.System.CriticalFG;
    end;

    if (colField = rscTaxon) then
    begin
      gridRecord.Canvas.Font.Style := gridRecord.Canvas.Font.Style + [fsItalic];
    end
    else
    if (colField = rscDate) then
    begin
      if (FTableType = tbSurveys) and (gridRecord.Cells[1, aRow] <> EmptyStr) and
        (StrToDate(gridRecord.Cells[1, aRow]) > Today) then
      begin
        gridRecord.Canvas.Brush.Color := ActiveTheme.System.NeutralBG;
        gridRecord.Canvas.Font.Color := ActiveTheme.System.NeutralFG;
      end;
    end
    else
    if (FTableType = tbExpeditions) and ((colField = rscStartDate) or (colField = rscEndDate))  then
    begin
      if (gridRecord.Cells[1, aRow] <> EmptyStr) and
        (StrToDate(gridRecord.Cells[1, aRow]) > Today) then
      begin
        gridRecord.Canvas.Brush.Color := ActiveTheme.System.NeutralBG;
        gridRecord.Canvas.Font.Color := ActiveTheme.System.NeutralFG;
      end;
    end
    else
    if (FTableType = tbProjects) and (colField = rscEndDate)  then
    begin
      if (gridRecord.Cells[1, aRow] <> EmptyStr) and
        (StrToDate(gridRecord.Cells[1, aRow]) < Today) then
      begin
        gridRecord.Canvas.Brush.Color := ActiveTheme.System.CriticalBG;
        gridRecord.Canvas.Font.Color := ActiveTheme.System.CriticalFG;
      end;
    end
    else
    if (FTableType = tbPermits) and (colField = rscExpireDate)  then
    begin
      if (gridRecord.Cells[1, aRow] <> EmptyStr) and
        (StrToDate(gridRecord.Cells[1, aRow]) < Today) then
      begin
        gridRecord.Canvas.Brush.Color := ActiveTheme.System.CriticalBG;
        gridRecord.Canvas.Font.Color := ActiveTheme.System.CriticalFG;
      end;
    end;
  end;
end;

procedure TfrmCustomGrid.gridVideosDblClick(Sender: TObject);
begin
  if sbPlayVideo.Enabled then
    sbPlayVideoClick(nil);
end;

procedure TfrmCustomGrid.HandleChildDataChange(PageIndex: Integer);
begin
  UpdateChildCount(PageIndex);
  if nbChilds.PageIndex = PageIndex then 
  begin
    TimerChildUpdate.Enabled := False;
    TimerChildUpdate.Enabled := True;
  end;
end;

procedure TfrmCustomGrid.iHeadersGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
  var AResultWidth: Integer);
begin
  AResultWidth := AImageWidth * APPI div 96;
end;

procedure TfrmCustomGrid.iIconsGetWidthForPPI(Sender: TCustomImageList; AImageWidth, APPI: Integer;
  var AResultWidth: Integer);
var
  IdealWidth: Integer;
begin
  // AImageWidth is the requested base size (eg: 20)
  // Calculate the ideal size for the current PPI
  IdealWidth := MulDiv(AImageWidth, APPI, 96);

  // Mpas for the best resolution available
  if IdealWidth <= 22 then
    AResultWidth := 20
  else
  if IdealWidth <= 28 then
    AResultWidth := 24
  else
  if IdealWidth <= 40 then
    AResultWidth := 32
  else
    AResultWidth := IdealWidth;
end;

procedure TfrmCustomGrid.LoadColumnsConfig;
var
  ColsFile, ColsFolder: String;
begin
  {$IFDEF DEBUG}
  ColsFolder := 'debug_columns\';
  {$ELSE}
  ColsFolder := 'columns\';
  {$ENDIF}

  ColsFile := ConcatPaths([AppDataDir, ColsFolder, TABLE_NAMES[FTableType] + '_columns.json']);
  if not FileExists(ColsFile) then
  begin
    //GetColumns;
    Exit;
  end;

  LoadFieldsSettings(dsLink.dataset, ColsFile);

  LoadColumnsConfigGrid;

  LogDebug('Loaded columns settings: ' + ColsFile);
end;

procedure TfrmCustomGrid.LoadColumnsConfigGrid;
var
  i: Integer;
  Field: TField;
begin
  gridColumns.RowCount := dsLink.DataSet.Fields.Count + 1;
  for i := 0 to dsLink.DataSet.Fields.Count - 1 do
  begin
    Field := dsLink.DataSet.Fields[i];

    if Field.Visible then
      gridColumns.Cells[1, i+1] := '1'
    else
      gridColumns.Cells[1, i+1] := '0';

    // FieldName column (not visible)
    gridColumns.Cells[2, i+1] := Field.FieldName;

    // if DisplayLabel is empty, use FieldName
    if Trim(Field.DisplayLabel) = EmptyStr then
      gridColumns.Cells[3, i+1] := Field.FieldName
    else
      gridColumns.Cells[3, i+1] := Field.DisplayLabel;
  end;
  gridColumns.ColWidths[0] := 40;

  {$IFDEF DEBUG}
  LogDebug('gridColumns loaded: ' + IntToStr(gridColumns.RowCount));
  {$ENDIF}
end;

procedure TfrmCustomGrid.LoadImagesMetadataFromDB;
var
  Item: TAttachedImageItem;
  FullFilePath: String;
begin
  FImageList.Clear;

  if not qImages.Active then
    Exit;

  // Avoid re-entrant DataChange events while scrolling through qImages
  qImages.DisableControls;
  try
    qImages.First;
    while not qImages.EOF do
    begin
      Item := TAttachedImageItem.Create;
      Item.ImageID := qImages.FieldByName('image_id').AsInteger;
      Item.FileName := qImages.FieldByName('file_path').AsString;
      Item.OriginalName := qImages.FieldByName('original_filename').AsString;
      if qImages.FindField('file_hash') <> nil then
        Item.FileHash := qImages.FieldByName('file_hash').AsString
      else
        Item.FileHash := ExtractFileNameOnly(Item.FileName);
      Item.ImageDate := qImages.FieldByName('image_date').DisplayText;
      Item.ImageTime := qImages.FieldByName('image_time').DisplayText;
      Item.ImageType := qImages.FieldByName('image_type').DisplayText;
      Item.Subtitle := qImages.FieldByName('subtitle').AsString;
      Item.AuthorName := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, qImages.FieldByName('author_id').AsInteger);

      FullFilePath := CreateAbsolutePath(Item.FileName, xSettings.MediaStorageFolder);
      if not FileExists(FullFilePath) then
      begin
        Item.HasError := True;
        Item.ErrorMessage := rsTitleFileNotFound;
      end;

      Item.ThumbReady := False;
      Item.ThumbLoading := False;

      FImageList.Add(Item);
      qImages.Next;
    end;
  finally
    qImages.EnableControls;
  end;

  gridImages.RowCount := FImageList.Count;
  gridImages.Invalidate;
end;

procedure TfrmCustomGrid.LoadRecordColumns;
var
  i, RowIndex: Integer;
begin
  gridRecord.ClearRows;
  gridRecord.ColWidths[0] := Round(gridRecord.Width * 0.3);

  gridRecord.BeginUpdate;
  try
    RowIndex := 0;
    for i := 0 to (DBG.Columns.Count - 1) do
    begin
      if DBG.Columns.Items[i].Visible then
      begin
        if gridRecord.RowCount <= RowIndex then
          gridRecord.RowCount := RowIndex + 1;
        gridRecord.Cells[0, RowIndex] := DBG.Columns.Items[i].Title.Caption;

        if ((DBG.Columns.Items[i].Field.DataType = ftMemo) or
          (DBG.Columns.Items[i].Field.DataType = ftBlob)) and
          (not DBG.Columns.Items[i].Field.FieldName.EndsWith('_json')) then
        begin
          gridRecord.RowHeights[RowIndex] := gridRecord.DefaultRowHeight * 4;
        end;

        Inc(RowIndex);
      end;
    end;
  finally
    gridRecord.EndUpdate;
  end;
end;

procedure TfrmCustomGrid.LoadRecordRow;
var
  i, RowIndex: Integer;
begin
  //if isWorking then
  //  Exit;

  gridRecord.BeginUpdate;
  try
    RowIndex := 0;
    for i := 0 to (DBG.Columns.Count - 1) do
    begin
      if DBG.Columns.Items[i].Visible then
      begin
        if gridRecord.RowCount <= RowIndex then
          gridRecord.RowCount := RowIndex + 1;
        if not (dsLink.DataSet.IsEmpty) and (DBG.Columns.Items[i].Field.DataType = ftMemo) then
          gridRecord.Cells[1, RowIndex] := DBG.Columns.Items[i].Field.AsString
        else
          gridRecord.Cells[1, RowIndex] := DBG.Columns.Items[i].Field.DisplayText;
        Inc(RowIndex);
      end;
    end;
  finally
    gridRecord.EndUpdate;
  end;
end;

procedure TfrmCustomGrid.LoadRecycleMetadataFromDB;
var
  Item: TRecycleItem;
begin
  FRecycleList.Clear;

  if not qRecycle.Active then
    Exit;

  // Avoid re-entrant DataChange events while scrolling through qRecycle
  qRecycle.DisableControls;
  try
    qRecycle.First;
    while not qRecycle.EOF do
    begin
      Item := TRecycleItem.Create;
      Item.RecordID := qRecycle.FieldByName('record_id').AsInteger;
      Item.RecordName := qRecycle.FieldByName('record_name').AsString;
      Item.RecordDate := qRecycle.FieldByName('update_date').AsString;

      FRecycleList.Add(Item);
      qRecycle.Next;
    end;
  finally
    qRecycle.EnableControls;
  end;

  dbgRecycle.RowCount := FRecycleList.Count;

  if FRecycleList.Count < 1 then
    lblRecycleStatus.Caption := rsNoRecordsFound
  else
  if FRecycleList.Count = 1 then
    lblRecycleStatus.Caption := Format(rsRecordsFound, [FRecycleList.Count])
  else
    lblRecycleStatus.Caption := Format(rsRecordsFoundPlural, [FRecycleList.Count]);

  dbgRecycle.Invalidate;
end;

procedure TfrmCustomGrid.mapGeoCenterMove(Sender: TObject);
begin
  lblMapStatus.Caption := rsLoadingMap;
end;

procedure TfrmCustomGrid.mapGeoDrawGpsPoint(Sender: TObject; ADrawer: TMvCustomDrawingEngine; APoint: TGpsPoint);
const
  R = 8;
  Rs = 6;
var
  P: TPoint;
  ext: TSize;
begin
  P := TMapView(Sender).LatLonToScreen(APoint.RealPoint);
  ADrawer.BrushStyle := bsSolid;
  ADrawer.PenWidth := 2;
  if APoint.IdOwner = 0 then
  begin
    ADrawer.BrushColor := clLightRedChart;
    ADrawer.PenColor := clRedChart;
    ADrawer.Ellipse(P.X - R, P.Y - R, P.X + R, P.Y + R);
    P.Y := P.Y + R;
  end
  else
  begin
    ADrawer.BrushColor := clLightYellowChart;
    ADrawer.PenColor := clYellowChart;
    ADrawer.Ellipse(P.X - Rs, P.Y - Rs, P.X + Rs, P.Y + Rs);
    P.Y := P.Y + Rs;
  end;

  //ext := ADrawer.TextExtent(APoint.Name);
  //ADrawer.BrushColor := clWhite;
  //ADrawer.BrushStyle := bsClear;
  //ADrawer.TextOut(P.X - ext.CX div 2, P.Y + 5, APoint.Name);
end;

procedure TfrmCustomGrid.mvMarkerHintPluginCreateHintWindow(AMapView: TMapView; out AHintWindow: THintWindow);
begin
  AHintWindow := THintWindow.Create(AMapView);
end;

procedure TfrmCustomGrid.OnAutoAdjustColumnsChanged;
begin
  UpdateAutoSizeColumns;
end;

procedure TfrmCustomGrid.OnDatesFilterChanged;
begin
  if (fufDates in FModule.FilterUiFlags) then
  begin
    if FFiltersPanelOpened then
      LoadDateTreeData(FTableType, tvDateFilter)
    else
      FFiltersDirty := True;
  end;
end;

procedure TfrmCustomGrid.OnDefaultRowHeightChanged;
begin
  UpdateRowHeights;
end;

procedure TfrmCustomGrid.OnGazetteerFilterChanged;
begin
  if (fufSites in FModule.FilterUiFlags) then
  begin
    if FFiltersPanelOpened then
      LoadSiteTreeData(FTableType, tvSiteFilter, 4)
    else
      FFiltersDirty := True;
  end;
end;

procedure TfrmCustomGrid.OnMapLoaded(Sender: TObject);
begin
  lblMapStatus.Caption := rsMapLoaded;
  //mapGeo.Invalidate;
end;

procedure TfrmCustomGrid.OnMapLoading(const TileId: TTileId);
begin
  lblMapStatus.Caption := rsLoadingMap;
  mapGeo.Invalidate;
end;

procedure TfrmCustomGrid.OnMethodCategoryFilterChanged;
var
  S: String;
begin
  S := EmptyStr;

  if (fufCategory in FModule.FilterUiFlags) then
  begin
    if not FFiltersPanelOpened then
    begin
      FFiltersDirty := True;
      Exit;
    end;
    if cbCategoryFilter.ItemIndex > 0 then
      S := cbCategoryFilter.Text;
    cbCategoryFilter.Items.Clear;
    cbCategoryFilter.Items.Add(rsCaptionAll);
    LoadMethodCategories(cbCategoryFilter.Items);
    if S <> EmptyStr then
      cbCategoryFilter.ItemIndex := cbCategoryFilter.Items.IndexOf(S)
    else
      cbCategoryFilter.ItemIndex := 0;
  end;
end;

procedure TfrmCustomGrid.OnThumbnailReadyEvent(Sender: TObject; const AMediaHash: string; const ABitmap: TBitmap);
begin
  gridImages.Invalidate;
end;

procedure TfrmCustomGrid.OpenAsync;
{$IFDEF DEBUG}
var
  Usage: TElapsedTimer;
{$ENDIF}
begin
  {$IFDEF DEBUG}
  Usage := TElapsedTimer.Create(Format('Show %s', [Caption]), 'load master table');
  {$ENDIF}

  {$IFDEF DEBUG}PerfMark('OpenAsync: start (timer delay)');{$ENDIF}
  { Load master grid columns }
  if Assigned(dsLink.DataSet) then
  begin
    {$IFDEF DEBUG}
    Usage.AddPart('load master grid columns');
    {$ENDIF}
    LoadColumnsConfig;
    {$IFDEF DEBUG}PerfMark('OpenAsync: LoadColumnsConfig');{$ENDIF}
    AddGridColumns(FTableType, DBG);
    {$IFDEF DEBUG}PerfMark('OpenAsync: AddGridColumns');{$ENDIF}
    //if ActiveUser.IsVisitor or not ActiveUser.AllowManageCollection then
    //  (dsLink.DataSet as TSQLQuery).ReadOnly := True;
    if not (dsLink.DataSet.Active) then
      dsLink.DataSet.Open;
    UpdateGridTitles(DBG, FSearch);
    {$IFDEF DEBUG}PerfMark('OpenAsync: UpdateGridTitles');{$ENDIF}
    {$IFDEF DEBUG}
    LogDebug(Format('%s: %d records loaded', [dsLink.DataSet.Name, dsLink.DataSet.RecordCount]));
    {$ENDIF}
    Application.ProcessMessages;
    {$IFDEF DEBUG}PerfMark('OpenAsync: ProcessMessages #1');{$ENDIF}
  end;

  { Load side panels }
  {$IFDEF DEBUG}
  Usage.AddPart('load side panels');
  {$ENDIF}
  LoadRecordColumns;
  {$IFDEF DEBUG}PerfMark('OpenAsync: LoadRecordColumns');{$ENDIF}
  LoadRecordRow;
  {$IFDEF DEBUG}PerfMark('OpenAsync: LoadRecordRow');{$ENDIF}
  UpdateFilterPanels;
  {$IFDEF DEBUG}PerfMark('OpenAsync: UpdateFilterPanels');{$ENDIF}
  UpdateButtons(dsLink.DataSet);
  {$IFDEF DEBUG}PerfMark('OpenAsync: UpdateButtons');{$ENDIF}
  UpdateChildCount;
  {$IFDEF DEBUG}PerfMark('OpenAsync: UpdateChildCount');{$ENDIF}
  if DBG.CanSetFocus then
    DBG.SetFocus;
  if gridColumns.RowCount <= 2 then
    LoadColumnsConfigGrid;
  {$IFDEF DEBUG}PerfMark('OpenAsync: SetFocus/LoadColumnsConfigGrid');{$ENDIF}
  SetImages;
  {$IFDEF DEBUG}PerfMark('OpenAsync: SetImages');{$ENDIF}
  SetAudios;
  {$IFDEF DEBUG}PerfMark('OpenAsync: SetAudios');{$ENDIF}
  SetVideos;
  {$IFDEF DEBUG}PerfMark('OpenAsync: SetVideos');{$ENDIF}
  SetDocs;
  {$IFDEF DEBUG}PerfMark('OpenAsync: SetDocs');{$ENDIF}
  SetRecycle;
  FCanToggle := True;
  Application.ProcessMessages;
  {$IFDEF DEBUG}PerfMark('OpenAsync: SetRecycle + ProcessMessages #2');{$ENDIF}

  dlgLoading.Hide;

  {$IFDEF DEBUG}
  Usage.StopTimer;
  FreeAndNil(Usage);
  {$ENDIF}
end;

procedure TfrmCustomGrid.OpenChild(aIndex: Integer);
var
  Grid: TDBGrid;
  Source: TDataSource;
begin
  if (aIndex < 0) or (aIndex > High(FChildOpened)) or FChildOpened[aIndex] then
    Exit;
  if aIndex >= FModule.Submodules.Count then
    Exit;

  case aIndex of
    0: begin Grid := gridChild1; Source := dsLink1; end;
    1: begin Grid := gridChild2; Source := dsLink2; end;
    2: begin Grid := gridChild3; Source := dsLink3; end;
    3: begin Grid := gridChild4; Source := dsLink4; end;
    4: begin Grid := gridChild5; Source := dsLink5; end;
    5: begin Grid := gridChild6; Source := dsLink6; end;
    6: begin Grid := gridChild7; Source := dsLink7; end;
  end;
  if not Assigned(Source.DataSet) then
    Exit;

  // Child grids are opened only when their tab is first selected
  AddGridColumns(FModule.Submodules[aIndex].TableType, Grid);
  if not Source.DataSet.Active then
    Source.DataSet.Open;
  FChildOpened[aIndex] := True;
end;

procedure TfrmCustomGrid.pActivityChipsChipClick(Sender: TObject; AChip: TChip);
begin
  if pActivityChips.SelectedChips.Count = 1 then
    lblCountActivityFilter.Caption := Format(rsOneSelected, [pActivityChips.SelectedChips.Count])
  else
  if pActivityChips.SelectedChips.Count > 1 then
    lblCountActivityFilter.Caption := Format(rsMoreSelected, [pActivityChips.SelectedChips.Count])
  else
    lblCountActivityFilter.Caption := rsNoneSelected;

  if FCanToggle then
    Search(FSearchString);
end;

procedure TfrmCustomGrid.pClientResize(Sender: TObject);
begin
  pChild.Height := Round((pClient.Height - SplitChild.Height) * FChildPanelFactor);
end;

procedure TfrmCustomGrid.pDetectionChipsChipClick(Sender: TObject; AChip: TChip);
begin
  if pDetectionChips.SelectedChips.Count = 1 then
    lblCountDetectionFilter.Caption := Format(rsOneSelected, [pDetectionChips.SelectedChips.Count])
  else
  if pDetectionChips.SelectedChips.Count > 1 then
    lblCountDetectionFilter.Caption := Format(rsMoreSelected, [pDetectionChips.SelectedChips.Count])
  else
    lblCountDetectionFilter.Caption := rsNoneSelected;

  if FCanToggle then
    Search(FSearchString);
end;

procedure TfrmCustomGrid.pEvidenceChipsChipClick(Sender: TObject; AChip: TChip);
begin
  if pEvidenceChips.SelectedChips.Count = 1 then
    lblCountEvidenceFilter.Caption := Format(rsOneSelected, [pEvidenceChips.SelectedChips.Count])
  else
  if pEvidenceChips.SelectedChips.Count > 1 then
    lblCountEvidenceFilter.Caption := Format(rsMoreSelected, [pEvidenceChips.SelectedChips.Count])
  else
    lblCountEvidenceFilter.Caption := rsNoneSelected;

  if FCanToggle then
    Search(FSearchString);
end;

procedure TfrmCustomGrid.pHabitatChipsChipClick(Sender: TObject; AChip: TChip);
begin
  if pHabitatChips.SelectedChips.Count = 1 then
    lblCountHabitatFilter.Caption := Format(rsOneSelected, [pHabitatChips.SelectedChips.Count])
  else
  if pHabitatChips.SelectedChips.Count > 1 then
    lblCountHabitatFilter.Caption := Format(rsMoreSelected, [pHabitatChips.SelectedChips.Count])
  else
    lblCountHabitatFilter.Caption := rsNoneSelected;

  if FCanToggle then
    Search(FSearchString);
end;

procedure TfrmCustomGrid.pmAddDocumentClick(Sender: TObject);
var
  i: Integer;
  FAttachment: TMediaAttachment;
begin
  DMM.OpenDocs.InitialDir := xSettings.LastPathUsed;
  if DMM.OpenDocs.Execute then
  begin
    FAttachment := AttachMediaDlg(FTableType, [amtDocuments]);
    // If the attachment was cancelled
    if (FAttachment.Loaded = False) then
      Exit;

    dlgProgress := TdlgProgress.Create(nil);
    try
      dlgProgress.Show;
      dlgProgress.Title := rsImportDocsTitle;
      dlgProgress.Text := rsProgressPreparing;
      dlgProgress.Max := DMM.OpenDocs.Files.Count;
      stopProcess := False;
      Application.ProcessMessages;
      if not DMM.sqlTrans.Active then
        DMM.sqlCon.StartTransaction;
      try
        for i := 0 to DMM.OpenDocs.Files.Count - 1 do
        begin
          dlgProgress.Text := Format(rsProgressImportDocs, [i + 1, DMM.OpenDocs.Files.Count]);

          AddDocument(DMM.OpenDocs.Files[i], FAttachment);

          dlgProgress.Position := i + 1;
          Application.ProcessMessages;
          if stopProcess then
            Break;
        end;
        if stopProcess then
          DMM.sqlTrans.RollbackRetaining
        else
          DMM.sqlTrans.CommitRetaining;
      except
        DMM.sqlTrans.RollbackRetaining;
        raise;
      end;
      dlgProgress.Text := rsProgressFinishing;
      dlgProgress.Position := DMM.OpenDocs.Files.Count;
      Application.ProcessMessages;
      stopProcess := False;
    finally
      dlgProgress.Close;
      FreeAndNil(dlgProgress);
    end;
  end;
end;

procedure TfrmCustomGrid.pmAddLinkClick(Sender: TObject);
var
  FAttachment: TMediaAttachment;
  aUrl: String;
begin
  aUrl := InputBox(rsAddLink, rsPromptAddLink, '');
  if Trim(aUrl) = EmptyStr then
    Exit;

  FAttachment := AttachMediaDlg(FTableType, [amtDocuments]);

  AddLink(aUrl, FAttachment);
end;

procedure TfrmCustomGrid.pmaRefreshAudiosClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  qAudios.Refresh;
end;

procedure TfrmCustomGrid.pmcAutoSizeColumnsClick(Sender: TObject);
begin
  case nbChilds.PageIndex of
    0: gridChild1.AutoAdjustColumns;
    1: gridChild2.AutoAdjustColumns;
    2: gridChild3.AutoAdjustColumns;
    3: gridChild4.AutoAdjustColumns;
    4: gridChild5.AutoAdjustColumns;
    5: gridChild6.AutoAdjustColumns;
    6: gridChild7.AutoAdjustColumns;
  end;
end;

procedure TfrmCustomGrid.pmcColumnAutoAdjustWidthClick(Sender: TObject);
begin
  if DBG.SelectedIndex > -1 then
    DBG.AutoAdjustColumn(FStartCol);
end;

procedure TfrmCustomGrid.pmcColumnSortAscClick(Sender: TObject);
var
  Direction: TSortDirection;
  ACol, ARow: Longint;
  Column: TColumn;
  Grid: TDBGrid;
begin
  Grid := DBG;
  Grid.MouseToCell(pmColumn.PopupPoint.X, pmColumn.PopupPoint.Y, ACol, ARow);
  Column := Grid.Columns[ACol - 1];

  Direction := sdAscending;

  FSearch.SortFields.Clear;
  if not (pfInUpdate in Grid.DataSource.DataSet.FieldByName(Column.FieldName).ProviderFlags) then
    AddSortedField(Column.FieldName, Direction)
  else
    AddSortedField(Column.FieldName, Direction, '', True);
  Search(FSearchString);
end;

procedure TfrmCustomGrid.pmcColumnSortDescClick(Sender: TObject);
var
  Direction: TSortDirection;
  ACol, ARow: Longint;
  Column: TColumn;
  Grid: TDBGrid;
begin
  Grid := DBG;
  Grid.MouseToCell(pmColumn.PopupPoint.X, pmColumn.PopupPoint.Y, ACol, ARow);
  Column := Grid.Columns[ACol - 1];

  Direction := sdDescending;

  FSearch.SortFields.Clear;
  if not (pfInUpdate in Grid.DataSource.DataSet.FieldByName(Column.FieldName).ProviderFlags) then
    AddSortedField(Column.FieldName, Direction)
  else
    AddSortedField(Column.FieldName, Direction, '', True);
  Search(FSearchString);
end;

procedure TfrmCustomGrid.pmcHideColumnClick(Sender: TObject);
var
  ACol, ARow: Longint;
  Column: TColumn;
begin
  DBG.MouseToCell(pmColumn.PopupPoint.X, pmColumn.PopupPoint.Y, ACol, ARow);
  Column := DBG.Columns[ACol - 1];

  dsLink.DataSet.FieldByName(Column.FieldName).Visible := False;

  //GetColumns;
  AddGridColumns(FTableType, DBG);
end;

procedure TfrmCustomGrid.pmcNewBudgetItemClick(Sender: TObject);
begin
  EditProjectRubric(DMG.qProjectBudget, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, True);

  UpdateChildButtons(DMG.qProjectBudget);
end;

procedure TfrmCustomGrid.pmcNewCaptureClick(Sender: TObject);
begin
  case FTableType of
    tbIndividuals:
      EditCapture(DMI.qCaptures, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, 0, True);
    tbSurveys:
      EditCapture(DMS.qCaptures, 0, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, True);
  end;

  UpdateChildBar;
end;

procedure TfrmCustomGrid.pmcNewChronogramActivityClick(Sender: TObject);
begin
  EditProjectActivity(DMG.qProjectChronogram, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, 0, True);

  UpdateChildButtons(DMG.qProjectChronogram);
end;

procedure TfrmCustomGrid.pmcNewCollectorClick(Sender: TObject);
begin
  EditCollector(DMG.qSampleCollectors, dsLink.DataSet.FieldByName(COL_SPECIMEN_ID).AsInteger, True);

  UpdateChildButtons(DMG.qSampleCollectors);
end;

procedure TfrmCustomGrid.pmcNewEggClick(Sender: TObject);
begin
  EditEgg(DMB.qEggs, dsLink.DataSet.FieldByName(COL_NEST_ID).AsInteger, True);

  UpdateChildButtons(DMB.qEggs);
end;

procedure TfrmCustomGrid.pmcNewExpenseClick(Sender: TObject);
begin
  EditProjectExpense(DMG.qProjectExpenses, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, 0, True);

  UpdateChildButtons(DMG.qProjectExpenses);
end;

procedure TfrmCustomGrid.pmcNewExpenseFromRubricClick(Sender: TObject);
begin
  EditProjectExpense(DMG.qProjectExpenses, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger,
    dsLink4.DataSet.FieldByName(COL_BUDGET_ID).AsInteger, True);

  UpdateChildButtons(DMG.qProjectExpenses);
  UpdateChildRightPanel;
end;

procedure TfrmCustomGrid.pmcNewFeatherClick(Sender: TObject);
begin
  EditFeather(DMI.qFeathers, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, 0, 0, True);

  UpdateChildButtons(DMI.qFeathers);
end;

procedure TfrmCustomGrid.pmcNewMistnetClick(Sender: TObject);
begin
  EditNetEffort(DMS.qNetsEffort, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, True);

  UpdateChildButtons(DMS.qNetsEffort);
end;

procedure TfrmCustomGrid.pmcNewNestClick(Sender: TObject);
begin
  EditNest(DMI.qNests, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, True);

  UpdateChildButtons(DMI.qNests);
end;

procedure TfrmCustomGrid.pmcNewNestOwnerClick(Sender: TObject);
begin
  EditNestOwner(DMB.qNestOwners, dsLink.DataSet.FieldByName(COL_NEST_ID).AsInteger, True);

  UpdateChildButtons(DMB.qNestOwners);
end;

procedure TfrmCustomGrid.pmcNewNestRevisionClick(Sender: TObject);
begin
  EditNestRevision(DMB.qNestRevisions, dsLink.DataSet.FieldByName(COL_NEST_ID).AsInteger, True);

  UpdateChildButtons(DMB.qNestRevisions);
end;

procedure TfrmCustomGrid.pmcNewOccurrencePointClick(Sender: TObject);
begin
  case FTableType of
    tbIndividuals:
      EditPoi(DMI.qPois, 0, 0, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, True);
    tbSurveys:
      EditPoi(DMS.qPois, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, 0, 0, True);
    tbSightings:
      EditPoi(DMG.qSightingPois, 0, dsLink.DataSet.FieldByName(COL_SIGHTING_ID).AsInteger, 0, True);
  end;

  UpdateChildBar;
end;

procedure TfrmCustomGrid.pmcNewPermanentNetClick(Sender: TObject);
begin
  EditPermanentNet(DMG.qPermanentNets, dsLink.DataSet.FieldByName(COL_SAMPLING_PLOT_ID).AsInteger, True);

  UpdateChildButtons(DMG.qPermanentNets);
end;

procedure TfrmCustomGrid.pmcNewProjectActivityFromGoalClick(Sender: TObject);
begin
  EditProjectActivity(DMG.qProjectChronogram, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger,
    dsLink2.DataSet.FieldByName(COL_GOAL_ID).AsInteger, True);

  UpdateChildButtons(DMG.qProjectChronogram);
end;

procedure TfrmCustomGrid.pmcNewProjectGoalClick(Sender: TObject);
begin
  EditProjectGoal(DMG.qProjectGoals, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, True);

  UpdateChildButtons(DMG.qProjectGoals);
end;

procedure TfrmCustomGrid.pmcNewProjectMemberClick(Sender: TObject);
begin
  EditProjectMember(DMG.qProjectTeam, dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger, True);

  UpdateChildButtons(DMG.qProjectTeam);
end;

procedure TfrmCustomGrid.pmcNewSamplePrepClick(Sender: TObject);
begin
  EditSamplePrep(DMG.qSamplePreps, dsLink.DataSet.FieldByName(COL_SPECIMEN_ID).AsInteger, True);

  UpdateChildButtons(DMG.qSamplePreps);
end;

procedure TfrmCustomGrid.pmcNewSightingClick(Sender: TObject);
begin
  case FTableType of
    tbIndividuals:
      EditSighting(DMI.qSightings, 0, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, True);
    tbSurveys:
      EditSighting(DMS.qSightings, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, 0, True);
  end;

  UpdateChildBar;
end;

procedure TfrmCustomGrid.pmcNewSpecimenClick(Sender: TObject);
begin
  EditSpecimen(DMI.qSpecimens, dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger, True);
end;

procedure TfrmCustomGrid.pmcNewSurveyClick(Sender: TObject);
begin
  EditSurvey(DMS.qSurveys, dsLink.DataSet.FieldByName(COL_EXPEDITION_ID).AsInteger, True);

  UpdateChildButtons(DMS.qSurveys);
end;

procedure TfrmCustomGrid.pmcNewSurveyMemberClick(Sender: TObject);
begin
  EditSurveyMember(DMS.qSurveyTeam, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, True);

  UpdateChildButtons(DMS.qSurveyTeam);
end;

procedure TfrmCustomGrid.pmcNewVegetationClick(Sender: TObject);
begin
  EditVegetation(DMS.qVegetation, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, True);

  UpdateChildButtons(DMS.qVegetation);
end;

procedure TfrmCustomGrid.pmcNewWeatherLogClick(Sender: TObject);
begin
  EditWeatherLog(DMS.qWeatherLogs, dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger, True);

  UpdateChildButtons(DMS.qWeatherLogs);
end;

procedure TfrmCustomGrid.pmdRefreshDocsClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  qDocs.Refresh;
end;

procedure TfrmCustomGrid.pmGridChildPopup(Sender: TObject);
begin
  pmcNewProjectActivityFromGoal.Visible := (ChildTable = tbProjectGoals) and dsLink2.DataSet.Active and
    not dsLink2.DataSet.IsEmpty;
  pmcNewExpenseFromRubric.Visible := (ChildTable = tbProjectBudgets) and dsLink4.DataSet.Active and
    not dsLink4.DataSet.IsEmpty;
end;

procedure TfrmCustomGrid.pmiRefreshImagesClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  qImages.Refresh;
  LoadImagesMetadataFromDB;
end;

procedure TfrmCustomGrid.pmmInvertMarkedClick(Sender: TObject);
var
  BM: TBookmark;
begin
  FCanToggle := False;

  with dsLink.DataSet do
  try
    BM := Bookmark;
    DisableControls;
    First;
    repeat
      Edit;
      FieldByName(COL_MARKED_STATUS).AsBoolean := not FieldByName(COL_MARKED_STATUS).AsBoolean;
      Post;
      Next;
    until Eof;
  finally
    EnableControls;
    Bookmark := BM;
    FCanToggle := True;
  end;
end;

procedure TfrmCustomGrid.pmmMarkAllClick(Sender: TObject);
var
  BM: TBookmark;
begin
  FCanToggle := False;

  with dsLink.DataSet do
  try
    BM := Bookmark;
    DisableControls;
    First;
    repeat
      Edit;
      FieldByName(COL_MARKED_STATUS).AsBoolean := True;
      Post;
      Next;
    until Eof;
  finally
    EnableControls;
    Bookmark := BM;
    FCanToggle := True;
  end;
end;

procedure TfrmCustomGrid.pmmMarkAllColumnsClick(Sender: TObject);
var
  i: Integer;
begin
  FCanToggle := False;

  try
    for i := 0 to dsLink.DataSet.Fields.Count - 1 do
    begin
      gridColumns.Cells[1, i+1] := '1';
      dsLink.DataSet.Fields[i].Visible := True;
    end;

    //GetColumns;
    AddGridColumns(FTableType, DBG);
  finally
    FCanToggle := True;
  end;
end;

procedure TfrmCustomGrid.pmmUnmarkAllClick(Sender: TObject);
var
  BM: TBookmark;
begin
  FCanToggle := False;

  with dsLink.DataSet do
  try
    BM := Bookmark;
    DisableControls;
    First;
    repeat
      Edit;
      FieldByName(COL_MARKED_STATUS).AsBoolean := False;
      Post;
      Next;
    until Eof;
  finally
    EnableControls;
    Bookmark := BM;
    FCanToggle := True;
  end;
end;

procedure TfrmCustomGrid.pmmUnmarkAllColumnsClick(Sender: TObject);
var
  i: Integer;
begin
  FCanToggle := False;

  try
    for i := 0 to dsLink.DataSet.Fields.Count - 1 do
    begin
      gridColumns.Cells[1, i+1] := '0';
      dsLink.DataSet.Fields[i].Visible := False;
    end;

    //GetColumns;
    AddGridColumns(FTableType, DBG);
  finally
    FCanToggle := True;
  end;
end;

procedure TfrmCustomGrid.pmpAddCountriesAndStatesClick(Sender: TObject);
begin
  dlgGazetteerAutofill := TdlgGazetteerAutofill.Create(nil);
  with dlgGazetteerAutofill do
  try
    AutofillType := gatCountries;
    if ShowModal = mrOK then
    begin
      sbRefreshRecordsClick(nil);
      EventBus.Publish(evGazetteerChanged);
    end;
  finally
    FreeAndNil(dlgGazetteerAutofill);
  end;
end;

procedure TfrmCustomGrid.pmpAddMunicipalitiesClick(Sender: TObject);
begin
  if dsLink.DataSet.FieldByName('site_rank').AsString <> SITE_RANKS[srState] then
  begin
    MsgDlg(rsTitleInformation, rsToponymMustBeState, mtInformation);
    Exit;
  end;

  dlgGazetteerAutofill := TdlgGazetteerAutofill.Create(nil);
  with dlgGazetteerAutofill do
  try
    AutofillType := gatCities;
    CountryName := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, dsLink.DataSet.FieldByName('country_id').AsInteger);
    StateName := dsLink.DataSet.FieldByName('site_name').AsString;
    if ShowModal = mrOK then
    begin
      sbRefreshRecordsClick(nil);
      EventBus.Publish(evGazetteerChanged);
    end;
  finally
    FreeAndNil(dlgGazetteerAutofill);
  end;
end;

procedure TfrmCustomGrid.pmpBandHistoryClick(Sender: TObject);
begin
  AbreForm(TdlgBandHistory, dlgBandHistory);
end;

procedure TfrmCustomGrid.pmpBandsBalanceClick(Sender: TObject);
begin
  AbreForm(TdlgBandsBalance, dlgBandsBalance);
end;

procedure TfrmCustomGrid.pmpReceiveBandsClick(Sender: TObject);
var
  needsRefresh: Boolean;
begin
  if isWorking then
    Exit;

  isWorking := True;
  //if xSettings.FirstTransferBands then
  //begin
  //  ShowOnboardingBig(obtTransferBands);
  //  xSettings.FirstTransferBands := False;
  //  xSettings.SaveOnboarding('/ONBOARDING/FirstTransferBands', False);
  //end;

  try
    batchBandsReceive := TbatchBandsReceive.Create(nil);
    with batchBandsReceive do
    try
      needsRefresh := ShowModal = mrOK;
    finally
      FreeAndNil(batchBandsReceive);
    end;

    if needsRefresh then
    begin
      UpdateButtons(dsLink.DataSet);
      UpdateFilterPanels;
      UpdateChildRightPanel;
    end;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.pmPrintBandsByCarrierClick(Sender: TObject);
begin
  DMR.qBands.SQL.Text := ReplaceTrailingOrderBy(TSQLQuery(dsLink.DataSet).SQL.Text,
    'carrier_name ASC, b.band_size ASC, b.band_number ASC');

  PrintPreview(BANDS_BY_CARRIER_REPORT_FILE, DMR.dsBands);
end;

procedure TfrmCustomGrid.pmPrintBandsByStatusClick(Sender: TObject);
begin
  DMR.qBands.SQL.Text := ReplaceTrailingOrderBy(TSQLQuery(dsLink.DataSet).SQL.Text,
    'b.band_status ASC, b.band_size ASC, b.band_number ASC');

  PrintPreview(BANDS_BY_STATUS_REPORT_FILE, DMR.dsBands);
end;

procedure TfrmCustomGrid.pmPrintBandsClick(Sender: TObject);
begin
  DMR.qBands.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(BANDS_REPORT_FILE, DMR.dsBands);
end;

procedure TfrmCustomGrid.pmPrintBandsWithHistoryClick(Sender: TObject);
begin
  DMR.qBands.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;
  DMR.qBandHistory.SQL.Text := DMG.qBandHistory.SQL.Text;

  PrintPreview(BANDS_HISTORY_REPORT_FILE, DMR.dsBands, DMR.dsBandHistory);
end;

procedure TfrmCustomGrid.pmPrintExpeditionsClick(Sender: TObject);
begin
  DMR.qExpeditions.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;
  DMR.qSurveys.SQL.Text := TSQLQuery(dsLink1.DataSet).SQL.Text;
  DMR.qSurveys.DataSource := DMR.dsExpeditions;

  PrintPreview(EXPEDITIONS_REPORT_FILE, DMR.dsExpeditions, DMR.dsSurveys);
end;

procedure TfrmCustomGrid.pmPrintGazetteerClick(Sender: TObject);
begin
  DMR.qGazetteer.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(GAZETTEER_REPORT_FILE, DMR.dsGazetteer);
end;

procedure TfrmCustomGrid.pmPrintInstitutionsClick(Sender: TObject);
begin
  DMR.qInstitutions.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(INSTITUTIONS_REPORT_FILE, DMR.dsInstitutions);
end;

procedure TfrmCustomGrid.pmPrintMethodsClick(Sender: TObject);
begin
  DMR.qMethods.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(METHODS_REPORT_FILE, DMR.dsMethods);
end;

procedure TfrmCustomGrid.pmPrintPermitsByExpirationClick(Sender: TObject);
begin
  DMR.qPermits.SQL.Text := ReplaceTrailingOrderBy(TSQLQuery(dsLink.DataSet).SQL.Text,
    'l.expire_date ASC, l.permit_name ASC');

  PrintPreview(PERMITS_BY_EXPIRATION_REPORT_FILE, DMR.dsPermits);
end;

procedure TfrmCustomGrid.pmPrintPermitsByProjectClick(Sender: TObject);
begin
  DMR.qPermits.SQL.Text := ReplaceTrailingOrderBy(TSQLQuery(dsLink.DataSet).SQL.Text,
    'project_name ASC, l.permit_name ASC');

  PrintPreview(PERMITS_BY_PROJECT_REPORT_FILE, DMR.dsPermits);
end;

procedure TfrmCustomGrid.pmPrintPermitsClick(Sender: TObject);
begin
  DMR.qPermits.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(PERMITS_REPORT_FILE, DMR.dsPermits);
end;

procedure TfrmCustomGrid.pmPrintProjectsClick(Sender: TObject);
begin
  DMR.qProjects.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;
  DMR.qProjectTeam.SQL.Text := TSQLQuery(dsLink1.DataSet).SQL.Text;

  PrintPreview(PROJECTS_REPORT_FILE, DMR.dsProjects, DMR.dsProjectTeam);
end;

procedure TfrmCustomGrid.pmPrintResearchersClick(Sender: TObject);
begin
  DMR.qPeople.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(PEOPLE_REPORT_FILE, DMR.dsPeople);
end;

procedure TfrmCustomGrid.pmPrintSamplingPlotsByLocalityClick(Sender: TObject);
begin
  DMR.qSamplingPlots.SQL.Text := ReplaceTrailingOrderBy(TSQLQuery(dsLink.DataSet).SQL.Text,
    'locality_name ASC, pl.full_name ASC');

  PrintPreview(SAMPLING_PLOTS_BY_LOCALITY_REPORT_FILE, DMR.dsSamplingPlots);
end;

procedure TfrmCustomGrid.pmPrintSamplingPlotsClick(Sender: TObject);
begin
  DMR.qSamplingPlots.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(SAMPLING_PLOTS_REPORT_FILE, DMR.dsSamplingPlots);
end;

procedure TfrmCustomGrid.pmPrintSightingsByObserverClick(Sender: TObject);
var
  Qry, qObservers: TSQLQuery;
  aSurvey, i: Integer;
begin
  aSurvey := 0;
  // Show dialog to select a survey
  dlgSelectRecord := TdlgSelectRecord.Create(nil);
  with dlgSelectRecord do
  try
    PromptString := rsPromptSelectSurvey;
    if ShowModal = mrOK then
      aSurvey := RecordKey
    else
      Exit;
  finally
    FreeAndNil(dlgSelectRecord);
  end;

  Qry := TSQLQuery.Create(nil);
  qObservers := TSQLQuery.Create(nil);
  try
    Qry.SQLConnection := DMM.sqlCon;
    Qry.SQLTransaction := DMM.sqlTrans;
    qObservers.SQLConnection := DMM.sqlCon;
    qObservers.SQLTransaction := DMM.sqlTrans;

    // Load the list of distinct observers from sighting_observers
    qObservers.SQL.Text := 'SELECT DISTINCT so.person_id, p.abbreviation FROM sighting_observers AS so ' +
      'JOIN sightings AS s ON so.sighting_id = s.sighting_id ' +
      'LEFT JOIN people AS p ON so.person_id = p.person_id ' +
      'WHERE (s.survey_id = :survey_id) AND (so.active_status = 1) AND (s.active_status = 1);';
    qObservers.ParamByName('survey_id').AsInteger := aSurvey;
    qObservers.Open;

    // Check if there are observers in the list
    if qObservers.IsEmpty then
    begin
      MsgDlg(rsTitleInformation, rsNothingToPrint, mtInformation);
      Exit;
    end;

    // Load the number of sightings per observer
    Qry.SQL.Add('SELECT z.scientific_name, ');
    qObservers.First;
    while not qObservers.EOF do
    begin
      Qry.SQL.Add('MAX(CASE WHEN EXISTS (SELECT 1 FROM sighting_observers AS xso WHERE xso.sighting_id = s.sighting_id ' +
        'AND xso.person_id = ' + qObservers.FieldByName('person_id').AsString + ' AND xso.active_status = 1) ' +
        'THEN ''X'' ELSE '' '' END) AS ' + qObservers.FieldByName('abbreviation').AsString + ', ');

      qObservers.Next;
    end;
    Qry.SQL.Add('COUNT(DISTINCT so.person_id) AS X_Count');
    Qry.SQL.Add('FROM sightings AS s');
    Qry.SQL.Add('LEFT JOIN zoo_taxa AS z ON s.taxon_id = z.taxon_id');
    Qry.SQL.Add('LEFT JOIN sighting_observers AS so ON so.sighting_id = s.sighting_id AND so.active_status = 1');
    Qry.SQL.Add('WHERE (s.survey_id = :survey_id) AND (s.active_status = 1)');
    Qry.SQL.Add('GROUP BY s.taxon_id;');
    Qry.ParamByName('survey_id').AsInteger := aSurvey;

    with Qry do
    begin
      for i := 0 to Fields.Count - 1 do
      begin
        case Fields[i].FieldName of
          'scientific_name':        Fields[i].DisplayLabel := rscTaxon;
          'X_Count':                Fields[i].DisplayLabel := rscTally;
        end;
      end;
    end;

    Qry.Open;

    // Show the resulting list
    dlgExportPreview := TdlgExportPreview.Create(nil);
    with dlgExportPreview do
    try
      dlgExportPreview.dsLink.DataSet := Qry;
      ShowModal;
    finally
      FreeAndNil(dlgExportPreview);
    end;

    qObservers.Close;
    Qry.Close;
  finally
    FreeAndNil(qObservers);
    FreeAndNil(Qry);
  end;
end;

procedure TfrmCustomGrid.pmPrintSightingsClick(Sender: TObject);
begin
  DMR.qSightings.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;

  PrintPreview(SIGHTINGS_REPORT_FILE, DMR.dsSightings);
end;

procedure TfrmCustomGrid.pmPrintSpecimensClick(Sender: TObject);
begin
  DMR.qSpecimens.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;
  DMR.qSampleCollectors.SQL.Text := TSQLQuery(dsLink1.DataSet).SQL.Text;

  PrintPreview(SPECIMENS_REPORT_FILE, DMR.dsSpecimens, DMR.dsSampleCollectors);
end;

procedure TfrmCustomGrid.pmPrintSurveysClick(Sender: TObject);
begin
  DMR.qSurveys.SQL.Text := TSQLQuery(dsLink.DataSet).SQL.Text;
  DMR.qSurveys.DataSource := nil;

  PrintPreview(SURVEYS_REPORT_FILE, DMR.dsSurveys);
end;

procedure TfrmCustomGrid.pmpTransferBandsToClick(Sender: TObject);
var
  needsRefresh: Boolean;
begin
  if isWorking then
    Exit;

  isWorking := True;
  if xSettings.FirstTransferBands then
  begin
    ShowOnboardingBig(obtTransferBands);
    xSettings.FirstTransferBands := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstTransferBands', False);
  end;

  try
    batchBandsTransfer := TbatchBandsTransfer.Create(nil);
    with batchBandsTransfer do
    try
      needsRefresh := ShowModal = mrOK;
    finally
      FreeAndNil(batchBandsTransfer);
    end;

    if needsRefresh then
    begin
      UpdateButtons(dsLink.DataSet);
      UpdateFilterPanels;
      UpdateChildRightPanel;
    end;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.pmrRefreshClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if dsRecycle.DataSet.Active then
    begin
      dsRecycle.DataSet.Refresh;
      LoadRecycleMetadataFromDB;
    end
    else
      EnsureRecycleLoaded;
    UpdateRecycleButtons(dsRecycle.DataSet);
    UpdateButtons(dsLink.DataSet);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.pmtClearSelectionClick(Sender: TObject);
begin
  TBaseVirtualTree(pmTree.PopupComponent).ClearChecked;
end;

procedure TfrmCustomGrid.pmtColapseAllClick(Sender: TObject);
begin
  TBaseVirtualTree(pmTree.PopupComponent).FullCollapse();
end;

procedure TfrmCustomGrid.pmtExpandAllClick(Sender: TObject);
begin
  TBaseVirtualTree(pmTree.PopupComponent).FullExpand();
end;

procedure TfrmCustomGrid.pmtRefreshClick(Sender: TObject);
begin
  if pmTree.PopupComponent = tvTaxaFilter then
    LoadTaxaTreeData(FTableType, tvTaxaFilter, 0)
  else
  if pmTree.PopupComponent = tvSiteFilter then
    LoadSiteTreeData(FTableType, tvSiteFilter, 4)
  else
  if pmTree.PopupComponent = tvDateFilter then
    LoadDateTreeData(FTableType, tvDateFilter);
end;

procedure TfrmCustomGrid.pmvRefreshVideosClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  qVideos.Refresh;
end;

procedure TfrmCustomGrid.qAudiosaudio_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
begin
  case Sender.AsString of
    'sng': aText := rsAudioSong;
    'due': aText := rsAudioDuet;
    'cal': aText := rsAudioCall;
    'alm': aText := rsAudioAlarm;
    'ter': aText := rsAudioTerritorial;
    'cor': aText := rsAudioCourtship;
    'agg': aText := rsAudioAggression;
    'con': aText := rsAudioContact;
    'flk': aText := rsAudioFlock;
    'fly': aText := rsAudioFlight;
    'nst': aText := rsAUdioNestling;
    'nvc': aText := rsAudioNonVocal;
    'env': aText := rsAudioEnvironmental;
    'oth': aText := rsAudioOther;
  end;

  DisplayText := True;
end;

procedure TfrmCustomGrid.qAudiosaudio_typeSetText(Sender: TField; const aText: string);
begin
  if aText = rsAudioSong then
    Sender.AsString := 'sng'
  else
  if aText = rsAudioDuet then
    Sender.AsString := 'due'
  else
  if aText = rsAudioCall then
    Sender.AsString := 'cal'
  else
  if aText = rsAudioAlarm then
    Sender.AsString := 'alm'
  else
  if aText = rsAudioTerritorial then
    Sender.AsString := 'ter'
  else
  if aText = rsAudioCourtship then
    Sender.AsString := 'cor'
  else
  if aText = rsAudioAggression then
    Sender.AsString := 'agg'
  else
  if aText = rsAudioContact then
    Sender.AsString := 'con'
  else
  if aText = rsAudioFlock then
    Sender.AsString := 'flk'
  else
  if aText = rsAudioFlight then
    Sender.AsString := 'fly'
  else
  if aText = rsAUdioNestling then
    Sender.AsString := 'nst'
  else
  if aText = rsAudioNonVocal then
    Sender.AsString := 'nvc'
  else
  if aText = rsAudioEnvironmental then
    Sender.AsString := 'env'
  else
  if aText = rsAudioOther then
    Sender.AsString := 'oth';
end;

procedure TfrmCustomGrid.qAudiosBeforePost(DataSet: TDataSet);
begin
  SetRecordDateUser(DataSet);

  { Load hierarchies }
  //if not DataSet.FieldByName('taxon_id').IsNull then
  //  GetTaxonHierarchy(DataSet, DataSet.FieldByName('taxon_id').AsInteger);
  //
  //if not DataSet.FieldByName('locality_id').IsNull then
  //  GetSiteHierarchy(DataSet, DataSet.FieldByName('locality_id').AsInteger);
end;

procedure TfrmCustomGrid.qAudiosprecipitationGetText(Sender: TField; var aText: string; DisplayText: Boolean);
begin
  case Sender.AsString of
    'N': aText := rsPrecipitationNone;
    'F': aText := rsPrecipitationFog;
    'M': aText := rsPrecipitationMist;
    'D': aText := rsPrecipitationDrizzle;
    'R': aText := rsPrecipitationRain;
  end;

  DisplayText := True;
end;

procedure TfrmCustomGrid.qAudiosprecipitationSetText(Sender: TField; const aText: string);
begin
  if aText = rsPrecipitationNone then
    Sender.AsString := 'N'
  else
  if aText = rsPrecipitationFog then
    Sender.AsString := 'F'
  else
  if aText = rsPrecipitationMist then
    Sender.AsString := 'M'
  else
  if aText = rsPrecipitationDrizzle then
    Sender.AsString := 'D'
  else
  if aText = rsPrecipitationRain then
    Sender.AsString := 'R';
end;

procedure TfrmCustomGrid.qDocsBeforePost(DataSet: TDataSet);
begin
  SetRecordDateUser(DataSet);
end;

procedure TfrmCustomGrid.qDocsdocument_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
begin
  case Sender.AsString of
    'url': aText := rsDocUrl;
    'doc': aText := rsDocDocument;
    'spr': aText := rsDocSpreadsheet;
    'prs': aText := rsDocPresentation;
    'pdf': aText := rsDocPdf;
    'img': aText := rsDocImage;
    'aud': aText := rsDocAudio;
    'vid': aText := rsDocVideo;
    'cod': aText := rsDocCode;
    'db':  aText := rsDocDatabase;
    'gis': aText := rsDocGis;
    'scr': aText := rsDocScript;
    'web': aText := rsDocWebpage;
    'ds':  aText := rsDocDataset;
    'sta': aText := rsDocStatistic;
    'vec': aText := rsDocVectorial;
    'arc': aText := rsDocArchive;
    'bib': aText := rsDocBibliography;
    'met': aText := rsDocMetadata;
    'gen': aText := rsDocBioinformatic;
    'ebk': aText := rsDocEbook;
    'not': aText := rsDocNote;
  else
    aText := rsDocOther;
  end;

  DisplayText := True;
end;

procedure TfrmCustomGrid.qDocsdocument_typeSetText(Sender: TField; const aText: string);
begin
  if aText = rsDocUrl then
    Sender.AsString := 'url'
  else
  if aText = rsDocDocument then
    Sender.AsString := 'doc'
  else
  if aText = rsDocSpreadsheet then
    Sender.AsString := 'spr'
  else
  if aText = rsDocPresentation then
    Sender.AsString := 'prs'
  else
  if aText = rsDocPdf then
    Sender.AsString := 'pdf'
  else
  if aText = rsDocImage then
    Sender.AsString := 'img'
  else
  if aText = rsDocAudio then
    Sender.AsString := 'aud'
  else
  if aText = rsDocVideo then
    Sender.AsString := 'vid'
  else
  if aText = rsDocCode then
    Sender.AsString := 'cod'
  else
  if aText = rsDocDatabase then
    Sender.AsString := 'db'
  else
  if aText = rsDocGis then
    Sender.AsString := 'gis'
  else
  if aText = rsDocOther then
    Sender.AsString := 'oth';
end;

procedure TfrmCustomGrid.qImagesBeforePost(DataSet: TDataSet);
begin
  SetRecordDateUser(DataSet);
end;

procedure TfrmCustomGrid.qImagesimage_typeGetText(Sender: TField; var aText: string; DisplayText: Boolean);
begin
  case Sender.AsString of
    'flank': aText := rsBirdInHandFlank;
    'belly': aText := rsBirdInHandBelly;
    'back':  aText := rsBirdInHandBack;
    'wing':  aText := rsBirdInHandWing;
    'tail':  aText := rsBirdInHandTail;
    'head':  aText := rsBirdInHandHead;
    'feet':  aText := rsBirdInHandFeet;
    'stand': aText := rsFreeBirdStanding;
    'fly':   aText := rsFreeBirdFlying;
    'swim':  aText := rsFreeBirdSwimming;
    'forr':  aText := rsFreeBirdForraging;
    'copul': aText := rsFreeBirdCopulating;
    'build': aText := rsFreeBirdBuildingNest;
    'disp':  aText := rsFreeBirdDisplaying;
    'incub': aText := rsFreeBirdIncubating;
    'vocal': aText := rsFreeBirdVocalizing;
    'agon':  aText := rsFreeBirdAgonistic;
    'dead':  aText := rsDeadBird;
    'flock': aText := rsBirdFlock;
    'nest':  aText := rsBirdNest;
    'egg':   aText := rsBirdEgg;
    'nstln': aText := rsBirdNestling;
    'paras': aText := rsEctoparasite;
    'fprnt': aText := rsFootprint;
    'feath': aText := rsFeather;
    'feces': aText := rsFeces;
    'food':  aText := rsFood;
    'envir': aText := rsEnvironment;
    'fwork': aText := rsFieldwork;
    'team':  aText := rsTeam;
  end;

  DisplayText := True;
end;

procedure TfrmCustomGrid.qImagesimage_typeSetText(Sender: TField; const aText: string);
begin
  if aText = rsBirdInHandFlank then
    Sender.AsString := 'flank'
  else
  if aText = rsBirdInHandBelly then
    Sender.AsString := 'belly'
  else
  if aText = rsBirdInHandBack then
    Sender.AsString := 'back'
  else
  if aText = rsBirdInHandWing then
    Sender.AsString := 'wing'
  else
  if aText = rsBirdInHandTail then
    Sender.AsString := 'tail'
  else
  if aText = rsBirdInHandHead then
    Sender.AsString := 'head'
  else
  if aText = rsBirdInHandFeet then
    Sender.AsString := 'feet'
  else
  if aText = rsFreeBirdStanding then
    Sender.AsString := 'stand'
  else
  if aText = rsFreeBirdFlying then
    Sender.AsString := 'fly'
  else
  if aText = rsFreeBirdSwimming then
    Sender.AsString := 'swim'
  else
  if aText = rsFreeBirdForraging then
    Sender.AsString := 'forr'
  else
  if aText = rsFreeBirdCopulating then
    Sender.AsString := 'copul'
  else
  if aText = rsFreeBirdBuildingNest then
    Sender.AsString := 'build'
  else
  if aText = rsFreeBirdDisplaying then
    Sender.AsString := 'disp'
  else
  if aText = rsFreeBirdIncubating then
    Sender.AsString := 'incub'
  else
  if aText = rsFreeBirdVocalizing then
    Sender.AsString := 'vocal'
  else
  if aText = rsFreeBirdAgonistic then
    Sender.AsString := 'agon'
  else
  if aText = rsDeadBird then
    Sender.AsString := 'dead'
  else
  if aText = rsBirdFlock then
    Sender.AsString := 'flock'
  else
  if aText = rsBirdNest then
    Sender.AsString := 'nest'
  else
  if aText = rsBirdEgg then
    Sender.AsString := 'egg'
  else
  if aText = rsBirdNestling then
    Sender.AsString := 'nstln'
  else
  if aText = rsEctoparasite then
    Sender.AsString := 'paras'
  else
  if aText = rsFootprint then
    Sender.AsString := 'fprnt'
  else
  if aText = rsFeather then
    Sender.AsString := 'feath'
  else
  if aText = rsFeces then
    Sender.AsString := 'feces'
  else
  if aText = rsFood then
    Sender.AsString := 'food'
  else
  if aText = rsEnvironment then
    Sender.AsString := 'envir'
  else
  if aText = rsFieldwork then
    Sender.AsString := 'fwork'
  else
  if aText = rsTeam then
    Sender.AsString := 'team';
end;

procedure TfrmCustomGrid.QuickAddChild(aInitialValue: String);
var
  aSurvey, aPerson, aInstitution: Integer;
  aInst: Variant;
  Qry: TSQLQuery;
begin
  aSurvey := 0;
  aPerson := 0;
  aInstitution := 0;

  case FTableType of
    tbExpeditions:
    begin
      case FChildTable of
        tbSurveys:
        begin
          if FindDlg(tbSurveys, eAddChild, aSurvey, aInitialValue) then
          begin
            if not DMM.sqlTrans.Active then
              DMM.sqlTrans.StartTransaction;
            try
              Qry := TSQLQuery.Create(nil);
              with Qry, SQL do
              try
                SQLConnection := DMM.sqlCon;
                Clear;

                Add('UPDATE surveys SET expedition_id = :aexpedition WHERE survey_id = :asurvey');
                ParamByName('AEXPEDITION').AsInteger := DBG.DataSource.DataSet.FieldByName(COL_EXPEDITION_ID).AsInteger;
                ParamByName('ASURVEY').AsInteger := aSurvey;

                ExecSQL;
              finally
                FreeAndNil(Qry);
              end;

              eAddChild.Clear;
              dsLink1.DataSet.Refresh;
              RefreshAutoSizeColumns;
              DMM.sqlTrans.CommitRetaining;
            except
              DMM.sqlTrans.RollbackRetaining;
              raise;
            end;
          end;
        end;
      end;
    end;
    tbSurveys:
    begin
      case FChildTable of
        tbSurveyTeams:
        begin
          if FindDlg(tbPeople, eAddChild, aPerson, aInitialValue) then
          begin
            if not DMM.sqlTrans.Active then
              DMM.sqlTrans.StartTransaction;
            try
              Qry := TSQLQuery.Create(nil);
              with Qry, SQL do
              try
                SQLConnection := DMM.sqlCon;
                SQLTransaction := DMM.sqlTrans;
                Clear;

                Add(xProvider.SurveyTeams.Insert);

                SetForeignParam(ParamByName('survey_id'), dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger);
                SetForeignParam(ParamByName('person_id'), aPerson);
                ParamByName('visitor').AsBoolean := False;
                ParamByName('user_inserted').AsInteger := ActiveUser.Id;

                ExecSQL;
              finally
                FreeAndNil(Qry);
              end;

              eAddChild.Clear;
              dsLink1.DataSet.Refresh;
              RefreshAutoSizeColumns;
              DMM.sqlTrans.CommitRetaining;
            except
              DMM.sqlTrans.RollbackRetaining;
              raise;
            end;
          end;
        end;
      end;
    end;
    tbProjects:
    begin
      case FChildTable of
        tbProjectTeams:
        begin
          if FindDlg(tbPeople, eAddChild, aPerson, aInitialValue) then
          begin
            if not DMM.sqlTrans.Active then
              DMM.sqlTrans.StartTransaction;
            try
              Qry := TSQLQuery.Create(nil);
              with Qry, SQL do
              try
                SQLConnection := DMM.sqlCon;
                SQLTransaction := DMM.sqlTrans;
                Clear;

                Add(xProvider.ProjectTeams.Insert);

                SetForeignParam(ParamByName('project_id'), dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger);
                SetForeignParam(ParamByName('person_id'), aPerson);
                ParamByName('project_manager').AsBoolean := False;
                aInst := GetFieldValue('people', COL_INSTITUTION_ID, COL_PERSON_ID, aPerson);
                if aInst <> Null then
                begin
                  aInstitution := aInst;
                  SetForeignParam(ParamByName(COL_INSTITUTION_ID), aInstitution);
                end;
                ParamByName('user_inserted').AsInteger := ActiveUser.Id;

                ExecSQL;
              finally
                FreeAndNil(Qry);
              end;

              eAddChild.Clear;
              dsLink1.DataSet.Refresh;
              RefreshAutoSizeColumns;
              DMM.sqlTrans.CommitRetaining;
            except
              DMM.sqlTrans.RollbackRetaining;
              raise;
            end;
          end;
        end;
        tbProjectGoals: ;
        tbProjectChronograms: ;
        tbProjectBudgets: ;
        tbProjectExpenses: ;
      end;
    end;
    tbSpecimens:
    begin
      case FChildTable of
        tbSpecimenCollectors:
        begin
          if FindDlg(tbPeople, eAddChild, aPerson, aInitialValue) then
          begin
            if not DMM.sqlTrans.Active then
              DMM.sqlTrans.StartTransaction;
            try
              Qry := TSQLQuery.Create(nil);
              with Qry, SQL do
              try
                SQLConnection := DMM.sqlCon;
                SQLTransaction := DMM.sqlTrans;
                Clear;

                Add(xProvider.SpecimenCollectors.Insert);

                SetForeignParam(ParamByName('specimen_id'), dsLink.DataSet.FieldByName(COL_SPECIMEN_ID).AsInteger);
                SetForeignParam(ParamByName('person_id'), aPerson);
                ParamByName('collector_seq').AsInteger := GetNextCollectorSeq(dsLink.DataSet.FieldByName(COL_SPECIMEN_ID).AsInteger);
                ParamByName('user_inserted').AsInteger := ActiveUser.Id;

                ExecSQL;
              finally
                FreeAndNil(Qry);
              end;

              eAddChild.Clear;
              dsLink1.DataSet.Refresh;
              RefreshAutoSizeColumns;
              DMM.sqlTrans.CommitRetaining;
            except
              DMM.sqlTrans.RollbackRetaining;
              raise;
            end;
          end;
        end;
        tbSamplePreps: ;
      end;
    end;
  end;
end;

procedure TfrmCustomGrid.qVideosBeforePost(DataSet: TDataSet);
begin
  SetRecordDateUser(DataSet);
end;

procedure TfrmCustomGrid.RefreshAutoSizeColumns;
begin
  if xSettings.AutoAdjustColumns then
  begin
    DBG.AutoAdjustColumns;
    gridChild1.AutoAdjustColumns;
    gridChild2.AutoAdjustColumns;
    gridChild3.AutoAdjustColumns;
    gridChild4.AutoAdjustColumns;
    gridChild5.AutoAdjustColumns;
    gridChild6.AutoAdjustColumns;
    gridChild7.AutoAdjustColumns;
  end
end;

procedure TfrmCustomGrid.RefreshMap;
var
  poi: TGpsPoint;
  rp: TRealPoint;
begin
  lblMapStatus.Caption := rsLoadingMap;

  rp.InitLatLon(0, 0);

  mapGeo.GPSItems.Clear(0);
  mapGeo.GPSItems.Clear(1);
  mapGeo.Refresh;

  case FTableType of
    tbGazetteer,
    tbSamplingPlots,
    tbCaptures,
    tbNests,
    tbSightings,
    tbSpecimens:
    begin
      rp.Lon := dsLink.DataSet.FieldByName(COL_LONGITUDE).AsFloat;
      rp.Lat := dsLink.DataSet.FieldByName(COL_LATITUDE).AsFloat;
    end;
    tbSurveys:
    begin
      rp.Lon := dsLink.DataSet.FieldByName(COL_START_LONGITUDE).AsFloat;
      rp.Lat := dsLink.DataSet.FieldByName(COL_START_LATITUDE).AsFloat;
      RefreshMapSurvey;
    end;
  end;

  if not (rp.Lon = 0) and not (rp.Lat = 0) then
  begin
    poi := TGPSPointOfInterest.CreateFrom(rp);
    poi.Name := dsLink.DataSet.FieldByName(COL_FULL_NAME).AsString;
    mapGeo.GPSItems.Add(poi, 0);
  end;

  if (mapGeo.GPSItems.Count > 0) then
  begin
    mapGeo.ZoomOnArea(mapGeo.GPSItems.BoundingBox);
    if FTableType = tbGazetteer then
    begin
      case StrToSiteRank(dsLink.DataSet.FieldByName(COL_SITE_RANK).AsString) of
        srNone: ;
        srCountry: mapGeo.Zoom := 4;
        srState,
        srCounty,
        srMunicipality: mapGeo.Zoom := 6;
        srLocality,
        srProperty: ;
      end;
    end;
    if mapGeo.Zoom > 14 then
      mapGeo.Zoom := 14
    else
      mapGeo.Zoom := mapGeo.Zoom - 1;
  end;
end;

procedure TfrmCustomGrid.RefreshMapSurvey;
var
  BM: TBookMark;
  poi: TGpsPoint;
  rp: TRealPoint;
begin
  // Mistnets
  with dsLink2.DataSet do
  begin
    if not dsLink2.DataSet.Active then
      Open;

    if not dsLink2.DataSet.IsEmpty then
    try
      BM := Bookmark;
      DisableControls;
      First;
      repeat
        rp.Lon := FieldByName(COL_LONGITUDE).AsFloat;
        rp.Lat := FieldByName(COL_LATITUDE).AsFloat;
        if (not (rp.Lon = 0) and not (rp.Lat = 0)) then
        begin
          poi := TGPSPointOfInterest.CreateFrom(rp);
          poi.Name := FieldByName(COL_FULL_NAME).AsString;
          mapGeo.GPSItems.Add(poi, 1);
        end;
        Next;
      until EOF;
    finally
      EnableControls;
      Bookmark := BM;
    end;
  end;
end;

procedure TfrmCustomGrid.SaveColumnsConfig;
var
  ColsFile, ColsFolder: String;
begin
  {$IFDEF DEBUG}
  ColsFolder := 'debug_columns\';
  {$ELSE}
  ColsFolder := 'columns\';
  {$ENDIF}
  if not DirectoryExists(AppDataDir + ColsFolder) then
    CreateDir(AppDataDir + ColsFolder);

  ColsFile := ConcatPaths([AppDataDir, ColsFolder, TABLE_NAMES[FTableType] + '_columns.json']);

  SaveFieldsSettings(dsLink.DataSet, ColsFile);

  LogDebug('Columns settings saved: ' + ColsFile);
end;

procedure TfrmCustomGrid.sbAddAudioClick(Sender: TObject);
var
  i: Integer;
  FAttachment: TMediaAttachment;
begin
  DMM.OpenAudios.InitialDir := xSettings.LastPathUsed;
  if DMM.OpenAudios.Execute then
  begin
    FAttachment := AttachMediaDlg(FTableType, [amtAudios]);
    // If the attachment was cancelled
    if (FAttachment.Loaded = False) then
      Exit;

    dlgProgress := TdlgProgress.Create(nil);
    try
      dlgProgress.Show;
      dlgProgress.Title := rsImportAudiosTitle;
      dlgProgress.Text := rsProgressPreparing;
      dlgProgress.Max := DMM.OpenAudios.Files.Count;
      stopProcess := False;
      Application.ProcessMessages;
      if not DMM.sqlTrans.Active then
        DMM.sqlCon.StartTransaction;
      try
        for i := 0 to DMM.OpenAudios.Files.Count - 1 do
        begin
          dlgProgress.Text := Format(rsProgressImportAudios, [i + 1, DMM.OpenAudios.Files.Count]);

          AddAudio(DMM.OpenAudios.Files[i], FAttachment);

          dlgProgress.Position := i + 1;
          Application.ProcessMessages;
          if stopProcess then
            Break;
        end;
        if stopProcess then
          DMM.sqlTrans.RollbackRetaining
        else
          DMM.sqlTrans.CommitRetaining;
      except
        DMM.sqlTrans.RollbackRetaining;
        raise;
      end;
      dlgProgress.Text := rsProgressFinishing;
      dlgProgress.Position := DMM.OpenAudios.Files.Count;
      Application.ProcessMessages;
      stopProcess := False;
    finally
      dlgProgress.Close;
      FreeAndNil(dlgProgress);
    end;
  end;
end;

procedure TfrmCustomGrid.sbAddChildClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  //if not pChild.Visible then
  //begin
  //  with TSpeedButton(Sender).ClientToScreen(point(0, -1)) do
  //    pmAddChild.Popup(X, Y);
  //end
  //else
  begin
    isWorking := True;
    try
      AddOrEditChild(FTableType, True);
    finally
      UpdateChildBar;
      UpdateChildRightPanel;
      isWorking := False;
    end;
  end;
end;

procedure TfrmCustomGrid.sbAddDocClick(Sender: TObject);
begin
  with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
    pmAddDocs.Popup(X, Y);
end;

procedure TfrmCustomGrid.sbAddFeathersBatchClick(Sender: TObject);
begin
  batchFeathers := TbatchFeathers.Create(nil);
  with batchFeathers do
  try
    case TableType of
      tbIndividuals: IndividualId := dsLink.DataSet.FieldByName(COL_INDIVIDUAL_ID).AsInteger;
      tbCaptures:    CaptureId := dsLink.DataSet.FieldByName(COL_CAPTURE_ID).AsInteger;
      tbSightings:   SightingId := dsLink.DataSet.FieldByName(COL_SIGHTING_ID).AsInteger;
    end;

    ShowModal;
  finally
    FreeAndNil(batchFeathers);
  end;

  //GetChildDataSet.Refresh;
  sbRefreshChildClick(nil);
end;

procedure TfrmCustomGrid.sbAddImageClick(Sender: TObject);
var
  i: Integer;
  FAttachment: TMediaAttachment;
begin
  DMM.OpenImgs.InitialDir := xSettings.LastPathUsed;
  if DMM.OpenImgs.Execute then
  begin
    FAttachment := AttachMediaDlg(FTableType, [amtImages]);
    // If the attachment was cancelled
    if (FAttachment.Loaded = False) then
      Exit;

    dlgProgress := TdlgProgress.Create(nil);
    try
      dlgProgress.Show;
      dlgProgress.Title := rsImportImagesTitle;
      dlgProgress.Text := rsProgressPreparing;
      dlgProgress.Max := DMM.OpenImgs.Files.Count;
      stopProcess := False;
      Application.ProcessMessages;
      if not DMM.sqlTrans.Active then
        DMM.sqlCon.StartTransaction;
      try
        for i := 0 to DMM.OpenImgs.Files.Count - 1 do
        begin
          dlgProgress.Text := Format(rsProgressImportImages, [i + 1, DMM.OpenImgs.Files.Count]);

          AddImage(DMM.OpenImgs.Files[i], FAttachment);

          dlgProgress.Position := i + 1;
          Application.ProcessMessages;
          if stopProcess then
            Break;
        end;
        if stopProcess then
          DMM.sqlTrans.RollbackRetaining
        else
          DMM.sqlTrans.CommitRetaining;
      except
        DMM.sqlTrans.RollbackRetaining;
        raise;
      end;
      dlgProgress.Text := rsProgressFinishing;
      dlgProgress.Position := DMM.OpenImgs.Files.Count;
      Application.ProcessMessages;
      stopProcess := False;
    finally
      dlgProgress.Close;
      FreeAndNil(dlgProgress);
    end;
    LoadImagesMetadataFromDB;
  end;
end;

procedure TfrmCustomGrid.sbAddNetsBatchClick(Sender: TObject);
begin
  if xSettings.FirstNewBatchNets then
  begin
    ShowOnboardingBig(obtNewBatchNets);
    xSettings.FirstNewBatchNets := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstNewBatchNets', False);
  end;

  batchNetEffort := TbatchNetEffort.Create(nil);
  with batchNetEffort do
  try
    SurveyId := dsLink.DataSet.FieldByName(COL_SURVEY_ID).AsInteger;
    ShowModal;
  finally
    FreeAndNil(batchNetEffort);
  end;

  //GetChildDataSet.Refresh;
  sbRefreshChildClick(nil);
end;

procedure TfrmCustomGrid.sbAddVideoClick(Sender: TObject);
var
  i: Integer;
  FAttachment: TMediaAttachment;
begin
  DMM.OpenVideos.InitialDir := xSettings.LastPathUsed;
  if DMM.OpenVideos.Execute then
  begin
    FAttachment := AttachMediaDlg(FTableType, [amtVideos]);
    // If the attachment was cancelled
    if (FAttachment.Loaded = False) then
      Exit;

    dlgProgress := TdlgProgress.Create(nil);
    try
      dlgProgress.Show;
      dlgProgress.Title := rsImportVideosTitle;
      dlgProgress.Text := rsProgressPreparing;
      dlgProgress.Max := DMM.OpenVideos.Files.Count;
      stopProcess := False;
      Application.ProcessMessages;
      if not DMM.sqlTrans.Active then
        DMM.sqlCon.StartTransaction;
      try
        for i := 0 to DMM.OpenVideos.Files.Count - 1 do
        begin
          dlgProgress.Text := Format(rsProgressImportVideos, [i + 1, DMM.OpenVideos.Files.Count]);

          AddVideo(DMM.OpenVideos.Files[i], FAttachment);

          dlgProgress.Position := i + 1;
          Application.ProcessMessages;
          if stopProcess then
            Break;
        end;
        if stopProcess then
          DMM.sqlTrans.RollbackRetaining
        else
          DMM.sqlTrans.CommitRetaining;
      except
        DMM.sqlTrans.RollbackRetaining;
        raise;
      end;
      dlgProgress.Text := rsProgressFinishing;
      dlgProgress.Position := DMM.OpenVideos.Files.Count;
      Application.ProcessMessages;
      stopProcess := False;
    finally
      dlgProgress.Close;
      FreeAndNil(dlgProgress);
    end;
  end;
end;

procedure TfrmCustomGrid.sbAudioInfoClick(Sender: TObject);
begin
  EditAudioInfo(qAudios, dsLink.DataSet, FTableType);
end;

procedure TfrmCustomGrid.sbCancelRecordClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if (dsLink.DataSet.Modified) and (xSettings.ConfirmCancel) then
    begin
      if not MsgDlg(rsDiscardChangesTitle, rsCancelEditingPrompt, mtConfirmation) then
        Exit;
    end;

    dsLink.DataSet.Cancel;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbChildHistoryClick(Sender: TObject);
var
  aKeyField: String;
  aDataSet: TDataSet;
begin
  aDataSet := nil;

  case nbChilds.PageIndex of
    0: aDataSet := gridChild1.DataSource.DataSet;
    1: aDataSet := gridChild2.DataSource.DataSet;
    2: aDataSet := gridChild3.DataSource.DataSet;
    3: aDataSet := gridChild4.DataSource.DataSet;
    4: aDataSet := gridChild5.DataSource.DataSet;
    5: aDataSet := gridChild6.DataSource.DataSet;
    6: aDataSet := gridChild7.DataSource.DataSet;
  end;
  aKeyField := GetPrimaryKey(aDataSet);

  ShowHistory(FTableType, FChildTable, aDataSet.FieldByName(aKeyField).AsInteger);
end;

procedure TfrmCustomGrid.sbChildVerificationsClick(Sender: TObject);
var
  DS: TDataSet;
begin
  DS := nil;
  //with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
  //begin
  //  pmVerifications.PopupComponent := sbChildVerifications;
  //  pmVerifications.Popup(X, Y);
  //end;

  case nbChilds.PageIndex of
    0: DS := dsLink1.DataSet;
    1: DS := dsLink2.DataSet;
    2: DS := dsLink3.DataSet;
    3: DS := dsLink4.DataSet;
    4: DS := dsLink5.DataSet;
    5: DS := dsLink6.DataSet;
    6: DS := dsLink7.DataSet;
  end;
  ShowVerifications(FTableType, FChildTable, DS.FieldByName(GetPrimaryKey(DS)).AsInteger);

  TimerChildUpdate.Enabled := True;
end;

procedure TfrmCustomGrid.sbClearFiltersClick(Sender: TObject);
begin
  ClearSearch;
end;

procedure TfrmCustomGrid.sbClearSearchClick(Sender: TObject);
begin
  LogDebug('Search cleared');

  eSearch.Clear;
  if eSearch.CanSetFocus then
    eSearch.SetFocus;

  //ClearSearch;
end;

procedure TfrmCustomGrid.sbColumnHideClick(Sender: TObject);
begin
  gridColumns.Cells[1, gridColumns.Row] := '0';
  dsLink.DataSet.Fields[gridColumns.Row - 1].Visible := False;

  //GetColumns;
  AddGridColumns(FTableType, DBG);
end;

procedure TfrmCustomGrid.sbColumnWidthAutoAdjustClick(Sender: TObject);
begin
  if DBG.SelectedIndex > -1 then
    DBG.AutoAdjustColumns;
end;

procedure TfrmCustomGrid.sbDelAudioClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if xSettings.DeleteMediaFile then
    begin
      Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
      try
        Manager.RemoveFile(qAudios.FieldByName(COL_FILE_PATH).AsString);
      finally
        Manager.Free;
      end;
    end;
    DeleteRecord(tbAudioLibrary, qAudios);
    UpdateAudioButtons(qAudios);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbDelChildClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  if xSettings.FirstDeletedRecord then
  begin
    ShowOnboardingBig(obtDeleteRecord);
    xSettings.FirstDeletedRecord := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstDeletedRecord', False);
  end;

  try
    case FTableType of
      tbSamplingPlots:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbPermanentNets, DMG.qPermanentNets);
        end;
      tbProjects:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbProjectTeams, DMG.qProjectTeam);
          1: DeleteRecord(tbProjectGoals, DMG.qProjectGoals);
          2: DeleteRecord(tbProjectChronograms, DMG.qProjectChronogram);
          3: DeleteRecord(tbProjectBudgets, DMG.qProjectBudget);
          4: DeleteRecord(tbProjectExpenses, DMG.qProjectExpenses);
        end;
      tbIndividuals:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbCaptures, DMI.qCaptures);
          1: DeleteRecord(tbFeathers, DMI.qFeathers);
          2: DeleteRecord(tbSightings, DMI.qSightings);
          3: DeleteRecord(tbNests, DMI.qNests);
          4: DeleteRecord(tbSpecimens, DMI.qSpecimens);
          5: DeleteRecord(tbPoiLibrary, DMI.qPois);
        end;
      tbNests:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbNestOwners, DMB.qNestOwners);
          1: DeleteRecord(tbNestRevisions, DMB.qNestRevisions);
          2: DeleteRecord(tbEggs, DMB.qEggs);
        end;
      tbExpeditions:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbSurveys, DMS.qSurveys);
        end;
      tbSurveys:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbSurveyTeams, DMS.qSurveyTeam);
          1: DeleteRecord(tbNetsEffort, DMS.qNetsEffort);
          2: DeleteRecord(tbWeatherLogs, DMS.qWeatherLogs);
          3: DeleteRecord(tbCaptures, DMS.qCaptures);
          4: DeleteRecord(tbSightings, DMS.qSightings);
          5: DeleteRecord(tbVegetation, DMS.qVegetation);
          6: DeleteRecord(tbPoiLibrary, DMS.qPois);
        end;
      tbSightings:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbPoiLibrary, DMG.qSightingPois);
        end;
      tbSpecimens:
        case nbChilds.PageIndex of
          0: DeleteRecord(tbSpecimenCollectors, DMG.qSampleCollectors);
          1: DeleteRecord(tbSamplePreps, DMG.qSamplePreps);
        end;
    end;
    dsLink1.DataSet.Refresh;
    dsLink2.DataSet.Refresh;
    dsLink3.DataSet.Refresh;
    dsLink4.DataSet.Refresh;
    dsLink5.DataSet.Refresh;
    dsLink6.DataSet.Refresh;
    dsLink7.DataSet.Refresh;
  finally
    UpdateChildBar;
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbDelDocClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if xSettings.DeleteMediaFile then
    begin
      Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
      try
        Manager.RemoveFile(qDocs.FieldByName(COL_FILE_PATH).AsString);
      finally
        Manager.Free;
      end;
    end;
    DeleteRecord(tbDocuments, qDocs);
    qDocs.Refresh;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbDelImageClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if xSettings.DeleteMediaFile then
    begin
      Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
      try
        Manager.RemoveFile(qImages.FieldByName(COL_FILE_PATH).AsString);
      finally
        Manager.Free;
      end;
    end;
    DeleteRecord(tbImages, qImages);
    LoadImagesMetadataFromDB;
    UpdateImageButtons(qImages);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbDelPermanentlyClick(Sender: TObject);
var
  Qry: TSQLQuery;
begin
  if isWorking then
    Exit;

  isWorking := True;
  if MsgDlg(rsRecycleDeleteTitle, rsRecycleDeletePermanentlyPrompt, mtConfirmation) then
  begin
    Qry := TSQLQuery.Create(nil);
    with Qry do
    try
      SQLConnection := DMM.sqlCon;
      MacroCheck := True;
      SQL.Add('DELETE FROM %ftable WHERE (active_status = 0)');
      MacroByName('FTABLE').AsString := TABLE_NAMES[FTableType];
      ExecSQL;
      if qRecycle.Active then
        qRecycle.Refresh;
    finally
      FreeAndNil(Qry);
    end;
  end;
  UpdateRecycleButtons(dsRecycle.DataSet);
  dbgRecycle.RowCount := 0;
  LoadRecycleMetadataFromDB;
  isWorking := False;
end;

procedure TfrmCustomGrid.sbDelRecordClick(Sender: TObject);
var
  aKeyField: String;
  aKeyValue: Integer;
  SM: TSubmoduleController;
begin
  if isWorking then
    Exit;

  if FTableType = tbMethods then
  begin
    if dsLink.DataSet.FieldByName(COL_CAN_DELETE).AsBoolean = False then
    begin
      MsgDlg(rsCannotDelete, rsCannotDeleteMethod, mtInformation);
      Exit;
    end;
  end;

  isWorking := True;
  if xSettings.FirstDeletedRecord then
  begin
    ShowOnboardingBig(obtDeleteRecord);
    xSettings.FirstDeletedRecord := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstDeletedRecord', False);
  end;

  try
    aKeyField := GetPrimaryKey(dsLink.DataSet);
    aKeyValue := dsLink.DataSet.FieldByName(aKeyField).AsInteger;

    // Inactivate the selected record
    DeleteRecord(FTableType, dsLink.DataSet);
    FMasterTotal := -1;
    dsLink.DataSet.Refresh;
    UpdateButtons(dsLink.DataSet);
    // Notify modules to update site filters
    if (FTableType = tbGazetteer) then
      EventBus.Publish(evGazetteerChanged);

    // Inactivate the child records
    if FModule.Submodules.Count > 0 then
    begin
      for SM in FModule.Submodules do
      begin
        if SM.DataSet.IsEmpty then
          Continue;

        if SM.TableType in [tbCaptures, tbSightings, tbNests, tbSpecimens] then
        begin
          if MsgDlg(rsDeleteRecordTitle, Format(rsDeleteSubmoduleRecordsPrompt, [SM.CaptionText]), mtConfirmation) then
            DeleteChildRecords(SM.TableType, aKeyField, aKeyValue);
        end else
        begin
          DeleteChildRecords(SM.TableType, aKeyField, aKeyValue);
        end;
      end;
    end;

    // Update the recycle bin
    if dsRecycle.DataSet.Active then
      dsRecycle.DataSet.Refresh;
    UpdateRecycleButtons(dsRecycle.DataSet);
    dbgRecycle.RowCount := 0;
    LoadRecycleMetadataFromDB;
    RefreshAutoSizeColumns;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbDelVideoClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if xSettings.DeleteMediaFile then
    begin
      Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
      try
        Manager.RemoveFile(qVideos.FieldByName(COL_FILE_PATH).AsString);
      finally
        Manager.Free;
      end;
    end;
    DeleteRecord(tbVideos, qVideos);
    UpdateVideoButtons(qVideos);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbDocInfoClick(Sender: TObject);
begin
  EditDocInfo(qDocs, dsLink.DataSet, FTableType);
end;

procedure TfrmCustomGrid.sbEditChildClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    AddOrEditChild(FTableType, False);
  finally
    UpdateChildBar;
    UpdateChildRightPanel;
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbEditRecordClick(Sender: TObject);
var
  needsRefresh: Boolean;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    case FTableType of
      tbGazetteer:     needsRefresh := EditSite(dsLink.DataSet);
      tbSamplingPlots: needsRefresh := EditSamplingPlot(dsLink.DataSet);
      tbInstitutions:  needsRefresh := EditInstitution(dsLink.DataSet);
      tbPeople:        needsRefresh := EditPerson(dsLink.DataSet);
      tbProjects:      needsRefresh := EditProject(dsLink.DataSet);
      tbPermits:       needsRefresh := EditPermit(dsLink.DataSet);
      tbBotanicTaxa:   needsRefresh := EditBotanicTaxon(dsLink.DataSet);
      tbBands:         needsRefresh := EditBand(dsLink.DataSet);
      tbIndividuals:   needsRefresh := EditIndividual(dsLink.DataSet);
      tbCaptures:      needsRefresh := EditCapture(dsLink.DataSet);
      tbFeathers:      needsRefresh := EditFeather(dsLink.DataSet);
      tbNests:         needsRefresh := EditNest(dsLink.DataSet);
      tbNestOwners:    needsRefresh := EditNestOwner(dsLink.DataSet);
      tbNestRevisions: needsRefresh := EditNestRevision(dsLink.DataSet);
      tbEggs:          needsRefresh := EditEgg(dsLink.DataSet);
      tbMethods:       needsRefresh := EditMethod(dsLink.DataSet);
      tbExpeditions:   needsRefresh := EditExpedition(dsLink.DataSet);
      tbSurveys:       needsRefresh := EditSurvey(dsLink.DataSet);
      tbSightings:     needsRefresh := EditSighting(dsLink.DataSet);
      tbSpecimens:     needsRefresh := EditSpecimen(dsLink.DataSet);
    end;

    if needsRefresh then
    begin
      UpdateButtons(dsLink.DataSet);
      //UpdateFilterPanels;
      OnDatesFilterChanged;
      UpdateChildRightPanel;
      RefreshAutoSizeColumns;
    end;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbEmptyClearAllClick(Sender: TObject);
begin
  ClearSearch;
  if eSearch.CanSetFocus then
  begin
    sbClearSearchClick(nil);
  end;
end;

procedure TfrmCustomGrid.sbFirstChildClick(Sender: TObject);
var
  aDataSet: TDataSet;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    aDataSet := GetChildDataSet;

    if Assigned(aDataSet) then
      aDataSet.First;
  finally
    UpdateChildButtons(aDataSet);
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbFirstRecordClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    dsLink.DataSet.First;
    UpdateButtons(dsLink.DataSet);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbImageInfoClick(Sender: TObject);
var
  needsRefresh: Boolean;
begin
  needsRefresh := EditImageInfo(qImages, dsLink.DataSet, FTableType);

  if needsRefresh then
  begin
    UpdateImageButtons(qImages);
    LoadImagesMetadataFromDB;
    TimerRecordUpdate.Enabled := True;
  end;
end;

procedure TfrmCustomGrid.sbInsertBatchClick(Sender: TObject);
var
  needsRefresh: Boolean;
begin
  if isWorking then
    Exit;

  isWorking := True;
  if xSettings.FirstNewBatchBands then
  begin
    ShowOnboardingBig(obtNewBatchBands);
    xSettings.FirstNewBatchBands := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstNewBatchBands', False);
  end;

  try
    case FTableType of
      //tbNone: ;
      tbBands:
      begin
        batchBands := TbatchBands.Create(nil);
        with batchBands do
        try
          needsRefresh := ShowModal = mrOK;
        finally
          FreeAndNil(batchBands);
        end;
      end;
      tbFeathers:
      begin
        batchFeathers := TbatchFeathers.Create(nil);
        with batchFeathers do
        try
          needsRefresh := ShowModal = mrOK;
        finally
          FreeAndNil(batchFeathers);
        end;
      end;
    end;

    if needsRefresh then
    begin
      FMasterTotal := -1;
      dsLink.DataSet.Refresh;
      UpdateButtons(dsLink.DataSet);
      //UpdateFilterPanels;
      OnDatesFilterChanged;
      UpdateChildRightPanel;
      RefreshAutoSizeColumns;
      pEmptyQuery.Visible := dsLink.DataSet.IsEmpty;
    end;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbInsertRecordClick(Sender: TObject);
var
  needsRefresh: Boolean;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    case FTableType of
      tbGazetteer:     needsRefresh := EditSite(dsLink.DataSet, True);
      tbSamplingPlots: needsRefresh := EditSamplingPlot(dsLink.DataSet, True);
      tbInstitutions:  needsRefresh := EditInstitution(dsLink.DataSet, True);
      tbPeople:        needsRefresh := EditPerson(dsLink.DataSet, True);
      tbProjects:      needsRefresh := EditProject(dsLink.DataSet, True);
      tbPermits:       needsRefresh := EditPermit(dsLink.DataSet, 0, True);
      tbBotanicTaxa:   needsRefresh := EditBotanicTaxon(dsLink.DataSet, True);
      tbBands:         needsRefresh := EditBand(dsLink.DataSet, True);
      tbIndividuals:   needsRefresh := EditIndividual(dsLink.DataSet, True);
      tbCaptures:      needsRefresh := EditCapture(dsLink.DataSet, 0, 0, True);
      tbFeathers:      needsRefresh := EditFeather(dsLink.DataSet, 0, 0, 0, True);
      tbNests:         needsRefresh := EditNest(dsLink.DataSet, 0, True);
      tbNestOwners:    needsRefresh := EditNestOwner(dsLink.DataSet, 0, True);
      tbNestRevisions: needsRefresh := EditNestRevision(dsLink.DataSet, 0, True);
      tbEggs:          needsRefresh := EditEgg(dsLink.DataSet, 0, True);
      tbMethods:       needsRefresh := EditMethod(dsLink.DataSet, True);
      tbExpeditions:   needsRefresh := EditExpedition(dsLink.DataSet, True);
      tbSurveys:       needsRefresh := EditSurvey(dsLink.DataSet, 0, True);
      tbSightings:     needsRefresh := EditSighting(dsLink.DataSet, 0, 0, True);
      tbSpecimens:     needsRefresh := EditSpecimen(dsLink.DataSet, 0, True);
    end;

    if needsRefresh then
    begin
      UpdateButtons(dsLink.DataSet);
      //UpdateFilterPanels;
      OnDatesFilterChanged;
      UpdateChildRightPanel;
      //RefreshAutoSizeColumns;
      pEmptyQuery.Visible := dsLink.DataSet.IsEmpty;
    end;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbLastChildClick(Sender: TObject);
var
  aDataSet: TDataSet;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    aDataSet := GetChildDataSet;

    if Assigned(aDataSet) then
      aDataSet.Last;
  finally
    UpdateChildButtons(aDataSet);
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbLastRecordClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    dsLink.DataSet.Last;
    UpdateButtons(dsLink.DataSet);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbMarkColumnsClick(Sender: TObject);
begin
  with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
    pmMarkColumns.Popup(X, Y);
end;

procedure TfrmCustomGrid.sbMarkRecordsClick(Sender: TObject);
begin
  with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
    pmMark.Popup(X, Y);
end;

procedure TfrmCustomGrid.sbMoreOptionsClick(Sender: TObject);
begin
  with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
    pmMore.Popup(X, Y);
end;

procedure TfrmCustomGrid.sbMoveColumnDownClick(Sender: TObject);
var
  r: Integer;
begin
  r := gridColumns.Row - 1;
  if dsLink.DataSet.Fields[r].Index = dsLink.DataSet.FieldCount - 1 then
    Exit;

  dsLink.DataSet.Close;
  dsLink.DataSet.Fields[r].Index := dsLink.DataSet.Fields[r].Index + 1;
  dsLink.DataSet.Open;

  //GetColumns;
  gridColumns.MoveColRow(False, gridColumns.Row, gridColumns.Row + 1);
  //gridColumns.Row := gridColumns.Row + 1;

  AddGridColumns(FTableType, DBG);
end;

procedure TfrmCustomGrid.sbMoveColumnUpClick(Sender: TObject);
var
  r: Integer;
begin
  r := gridColumns.Row - 1;
  if dsLink.DataSet.Fields[r].Index = 0 then
    Exit;

  dsLink.DataSet.Close;
  dsLink.DataSet.Fields[r].Index := dsLink.DataSet.Fields[r].Index - 1;
  dsLink.DataSet.Open;

  //GetColumns;
  gridColumns.MoveColRow(False, gridColumns.Row, gridColumns.Row - 1);
  //gridColumns.Row := gridColumns.Row - 1;

  AddGridColumns(FTableType, DBG);
end;

procedure TfrmCustomGrid.sbNextChildClick(Sender: TObject);
var
  aDataSet: TDataSet;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    aDataSet := GetChildDataSet;

    if Assigned(aDataSet) then
      aDataSet.Next;
  finally
    UpdateChildButtons(aDataSet);
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbNextRecordClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    dsLink.DataSet.Next;
    UpdateButtons(dsLink.DataSet);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbOpenDocClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  if qDocs.FieldByName(COL_DOCUMENT_TYPE).AsString = 'url' then
  begin
    OpenUrl(qDocs.FieldByName(COL_FILE_PATH).AsString);
  end
  else
  begin
    case ValidateMediaFile(qDocs.FieldByName(COL_FILE_PATH).AsString) of
      mrIgnore: Exit;
      mrNo:
      begin
        if xSettings.DeleteMediaFile then
        begin
          Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
          try
            Manager.RemoveFile(qDocs.FieldByName(COL_FILE_PATH).AsString);
          finally
            Manager.Free;
          end;
        end;
        DeleteRecord(tbDocuments, qDocs, False);
        qDocs.Refresh;
        Exit;
      end;
    end;

    OpenDocument(qDocs.FieldByName(COL_FILE_PATH).AsString);
  end;
end;

procedure TfrmCustomGrid.sbPlayAudioClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  { #todo : Audio player }
  case ValidateMediaFile(qAudios.FieldByName(COL_FILE_PATH).AsString) of
    mrIgnore: Exit;
    mrNo:
    begin
      if xSettings.DeleteMediaFile then
      begin
        Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
        try
          Manager.RemoveFile(qAudios.FieldByName(COL_FILE_PATH).AsString);
        finally
          Manager.Free;
        end;
      end;
      DeleteRecord(tbAudioLibrary, qAudios, False);
      qAudios.Refresh;
      Exit;
    end;
  end;

  // Temporary solution
  OpenDocument(qAudios.FieldByName(COL_FILE_PATH).AsString);
end;

procedure TfrmCustomGrid.sbPlayVideoClick(Sender: TObject);
var
  Manager: TMediaManager;
begin
  { #todo : Video player }
  case ValidateMediaFile(qVideos.FieldByName(COL_FILE_PATH).AsString) of
    mrIgnore: Exit;
    mrNo:
    begin
      if xSettings.DeleteMediaFile then
      begin
        Manager := TMediaManager.Create(xSettings.MediaStorageFolder);
        try
          Manager.RemoveFile(qVideos.FieldByName(COL_FILE_PATH).AsString);
        finally
          Manager.Free;
        end;
      end;
      DeleteRecord(tbVideos, qVideos, False);
      qVideos.Refresh;
      Exit;
    end;
  end;

  // Temporary solution
  OpenDocument(qVideos.FieldByName(COL_FILE_PATH).AsString);
end;

procedure TfrmCustomGrid.sbPrintChildClick(Sender: TObject);
begin
  SetXRSPrintMenu(pmPrintChild);
  with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
    pmPrintChild.Popup(X, Y);
end;

procedure TfrmCustomGrid.sbPrintClick(Sender: TObject);
begin
  SetXRSPrintMenu(pmPrint);
  with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
    pmPrint.Popup(X, Y);
end;

procedure TfrmCustomGrid.SetXRSPrintMenu(aPopupMenu: TPopupMenu);
var
  I, InsertIndex: Integer;
  ReportClasses: specialize TFPGList<TXolmisReportClass>;
  ReportClass: TXolmisReportClass;
  ReportItem: TXRSReportMenuItem;
  Controller: TBaseController;
begin
  for I := aPopupMenu.Items.Count - 1 downto 0 do
    if aPopupMenu.Items[I] is TXRSReportMenuItem then
      aPopupMenu.Items[I].Free;

  if not Assigned(FModule) then
    Exit;

  // The child menu reports on the active submodule; the main menu on the module itself
  Controller := FModule;
  if aPopupMenu = pmPrintChild then
  begin
    if (FModule.Submodules.Count = 0) or (nbChilds.PageIndex < 0) or
      (nbChilds.PageIndex >= FModule.Submodules.Count) then
      Exit;
    Controller := FModule.Submodules[nbChilds.PageIndex];
  end;

  if not CanPrintTable(Controller.TableType) or
    not Assigned(Controller.DataSet) or not Controller.DataSet.Active then
    Exit;

  ReportClasses := ReportRegistry.GetReportsForContext(GetModuleContextForTable(Controller.TableType));
  try
    InsertIndex := 0;
    for ReportClass in ReportClasses do
    begin
      ReportItem := TXRSReportMenuItem.Create(aPopupMenu);
      ReportItem.Caption := ReportClass.GetReportTitle;
      ReportItem.ReportClass := ReportClass;
      ReportItem.Controller := Controller;
      ReportItem.OnClick := @XRSReportMenuItemClick;
      aPopupMenu.Items.Insert(InsertIndex, ReportItem);
      Inc(InsertIndex);
    end;
  finally
    ReportClasses.Free;
  end;
end;

procedure TfrmCustomGrid.XRSReportProgress(Sender: TObject; const AMessage: string; APercent: Integer);
begin
  dlgLoading.UpdateProgress(AMessage, APercent);
end;

procedure TfrmCustomGrid.XRSReportMenuItemClick(Sender: TObject);
var
  ReportClass: TXolmisReportClass;
  Report: TXolmisReport;
  Renderer: TReportRenderer;
  Dialog: TdlgReportSettings;
  Settings: TXolmisReportSettings;
  Controller: TBaseController;
begin
  if not (Sender is TXRSReportMenuItem) or not Assigned(FModule) then
    Exit;

  Controller := TXRSReportMenuItem(Sender).Controller;
  if not Assigned(Controller) or not CanPrintTable(Controller.TableType) then
    Exit;

  if not Assigned(Controller.DataSet) or not Controller.DataSet.Active or Controller.DataSet.IsEmpty then
  begin
    MsgDlg(rsTitleInformation, rsNothingToPrint, mtInformation);
    Exit;
  end;

  ReportClass := TXRSReportMenuItem(Sender).ReportClass;

  Dialog := TdlgReportSettings.Create(nil);
  try
    Dialog.PageSize := FReportPageSize;
    Dialog.PageOrientation := FReportPageOrientation;
    Dialog.ColorTheme := FReportColorTheme;
    Dialog.TableType := Controller.TableType;
    if Dialog.ShowModal <> mrOK then
      Exit;
    FReportPageSize := Dialog.PageSize;
    FReportPageOrientation := Dialog.PageOrientation;
    FReportColorTheme := Dialog.ColorTheme;
    Settings.PageSize := Dialog.PageSize;
    Settings.PageOrientation := Dialog.PageOrientation;
    Settings.GroupingField := Dialog.GroupingField;
    Settings.ReportProfile := Dialog.ReportProfile;
    Settings.ColorTheme := Dialog.ColorTheme;
  finally
    FreeAndNil(Dialog);
  end;

  Report := nil;
  Renderer := TReportRenderer.Create;
  try
    try
      dlgLoading.Show;
      try
        dlgLoading.UpdateProgress(rsProgressPreparing, -1);
        Report := ReportClass.CreateForDataSet(Controller.DataSet, Controller.TableType);
        Report.ApplySettings(Settings);
        Report.OnProgress := @XRSReportProgress;
        if Report is TReportSimpleList then
        begin
          if Controller = FModule then
            TReportSimpleList(Report).SetSearch(FSearch)
          else
            TReportSimpleList(Report).SetParentRecord(FModule.TableType, FModule.DataSet);
        end;
        Renderer.ShowPreview(Report);
      finally
        dlgLoading.Hide;
      end;
      if not Assigned(FReportRenderers) then
        FReportRenderers := TObjectList.Create(True);
      FReportRenderers.Add(Renderer);
      Renderer := nil;
    except
      on E: Exception do
      begin
        LogError(Format('XRS report "%s" failed (%s): %s',
          [ReportClass.GetReportTitle, E.ClassName, E.Message]));
        MsgDlg(rsTitleError, Format(rsErrorGeneratingReport, [ReportClass.GetReportTitle]), mtError);
      end;
    end;
  finally
    Report.Free;
    Renderer.Free;
  end;
end;

procedure TfrmCustomGrid.sbPriorChildClick(Sender: TObject);
var
  aDataSet: TDataSet;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    aDataSet := GetChildDataSet;

    if Assigned(aDataSet) then
      aDataSet.Prior;
  finally
    UpdateChildButtons(aDataSet);
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbPriorRecordClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    dsLink.DataSet.Prior;
    UpdateButtons(dsLink.DataSet);
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbQuickEntryChildClick(Sender: TObject);
begin
  if xSettings.FirstQuickEntryUse then
  begin
    ShowOnboardingBig(obtQuickEntry);
    xSettings.FirstQuickEntryUse := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstQuickEntryUse', False);
  end;

  frmQuickEntry := TfrmQuickEntry.Create(nil);
  with frmQuickEntry do
  try
    frmQuickEntry.TableType := FChildTable;
    MasterTable := FTableType;
    MasterKey := dsLink.DataSet.FieldByName(GetPrimaryKey(FTableType)).AsInteger;
    case FTableType of
      tbIndividuals:
        case FChildTable of
          tbCaptures:
          begin
            frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
            frmQuickEntry.BandId := dsLink.DataSet.FieldByName(COL_BAND_ID).AsInteger;
          end;
          tbFeathers: frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
          tbSightings: frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
          tbNests: frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
          tbSpecimens: frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
          tbPoiLibrary: frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
        end;
      tbNests:
        case FChildTable of
          tbEggs: frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
        end;
      tbSurveys:
        case FChildTable of
          tbNetsEffort: frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SURVEY_DATE).AsDateTime;
          tbWeatherLogs: frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SURVEY_DATE).AsDateTime;
          tbCaptures:
          begin
            frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SURVEY_DATE).AsDateTime;
            frmQuickEntry.LocalityId := dsLink.DataSet.FieldByName(COL_LOCALITY_ID).AsInteger;
          end;
          tbSightings:
          begin
            frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SURVEY_DATE).AsDateTime;
            frmQuickEntry.MethodId := dsLink.DataSet.FieldByName(COL_METHOD_ID).AsInteger;
            frmQuickEntry.LocalityId := dsLink.DataSet.FieldByName(COL_LOCALITY_ID).AsInteger;
          end;
          tbVegetation: frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SURVEY_DATE).AsDateTime;
          tbPoiLibrary: frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SURVEY_DATE).AsDateTime;
        end;
      tbSightings:
        case FChildTable of
          tbPoiLibrary:
          begin
            frmQuickEntry.SampleDate := dsLink.DataSet.FieldByName(COL_SIGHTING_DATE).AsDateTime;
            frmQuickEntry.TaxonId := dsLink.DataSet.FieldByName(COL_TAXON_ID).AsInteger;
            frmQuickEntry.ObserverId := dsLink.DataSet.FieldByName(COL_OBSERVER_ID).AsInteger;
          end;
        end;
    end;

    ShowModal;
    sbRefreshChildClick(nil);
  finally
    FreeAndNil(frmQuickEntry);
  end;
end;

procedure TfrmCustomGrid.sbQuickEntryClick(Sender: TObject);
begin
  if xSettings.FirstQuickEntryUse then
  begin
    ShowOnboardingBig(obtQuickEntry);
    xSettings.FirstQuickEntryUse := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstQuickEntryUse', False);
  end;

  frmQuickEntry := TfrmQuickEntry.Create(nil);
  with frmQuickEntry do
  try
    frmQuickEntry.TableType := FTableType;
    ShowModal;
    sbRefreshRecordsClick(nil);
    OnDatesFilterChanged;
  finally
    FreeAndNil(frmQuickEntry);
  end;
end;

procedure TfrmCustomGrid.sbRecordHistoryClick(Sender: TObject);
var
  aKeyField: String;
begin
  aKeyField := GetPrimaryKey(dsLink.DataSet);
  ShowHistory(FTableType, tbNone, dsLink.DataSet.FieldByName(aKeyField).AsInteger);
end;

procedure TfrmCustomGrid.sbRecordVerificationsClick(Sender: TObject);
var
  DS: TDataSet;
begin
  //with TSpeedButton(Sender).ClientToScreen(point(0, TSpeedButton(Sender).Height + 1)) do
  //begin
  //  pmVerifications.PopupComponent := sbRecordVerifications;
  //  pmVerifications.Popup(X, Y);
  //end;

  DS := dsLink.DataSet;
  ShowVerifications(FTableType, tbNone, DS.FieldByName(GetPrimaryKey(DS)).AsInteger);
  TimerRecordUpdate.Enabled := True;
end;

procedure TfrmCustomGrid.sbRefreshChildClick(Sender: TObject);
var
  DS: TDataSet;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    case nbChilds.PageIndex of
      0: DS := dsLink1.DataSet;
      1: DS := dsLink2.DataSet;
      2: DS := dsLink3.DataSet;
      3: DS := dsLink4.DataSet;
      4: DS := dsLink5.DataSet;
      5: DS := dsLink6.DataSet;
      6: DS := dsLink7.DataSet;
    end;
    if not DS.Active then
      DS.Open;
    DS.Refresh;
    UpdateChildButtons(DS);
    if xSettings.AutoAdjustColumns then
    begin
      gridChild1.AutoAdjustColumns;
      gridChild2.AutoAdjustColumns;
      gridChild3.AutoAdjustColumns;
      gridChild4.AutoAdjustColumns;
      gridChild5.AutoAdjustColumns;
      gridChild6.AutoAdjustColumns;
      gridChild7.AutoAdjustColumns;
    end;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbRefreshRecordsClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    if not dsLink.DataSet.Active then
      dsLink.DataSet.Open;
    FMasterTotal := -1;
    dsLink.DataSet.Refresh;
    UpdateButtons(dsLink.DataSet);
    RefreshAutoSizeColumns;
    pEmptyQuery.Visible := dsLink.DataSet.IsEmpty;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbRestoreRecordClick(Sender: TObject);
var
  SM: TSubmoduleController;
  aKeyField: String;
  aKeyValue: LongInt;
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    aKeyField := 'record_id';
    aKeyValue := dsRecycle.DataSet.FieldByName(aKeyField).AsInteger;

    // Restore the selected record
    RestoreRecord(FTableType, dsRecycle.DataSet);
    FMasterTotal := -1;
    dsLink.DataSet.Refresh;
    UpdateButtons(dsLink.DataSet);

    // Restore the child records
    if FModule.Submodules.Count > 0 then
    begin
      for SM in FModule.Submodules do
      begin
        RestoreChildRecords(SM.TableType, aKeyField, aKeyValue);
      end;
    end;

    // Update the recycle bin
    if dsRecycle.DataSet.Active then
      dsRecycle.DataSet.Refresh;
    UpdateRecycleButtons(dsRecycle.DataSet);
    dbgRecycle.RowCount := 0;
    LoadRecycleMetadataFromDB;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbRowHeightDecreaseClick(Sender: TObject);
begin
  if xSettings.DefaultRowHeight <= MIN_ROW_HEIGHT then
    Exit;

  oldRowHeight := xSettings.DefaultRowHeight;
  xSettings.DefaultRowHeight := xSettings.DefaultRowHeight - 2;

  //UpdateRowHeights;
end;

procedure TfrmCustomGrid.sbRowHeightDefaultClick(Sender: TObject);
begin
  oldRowHeight := xSettings.DefaultRowHeight;
  xSettings.DefaultRowHeight := DEFAULT_ROW_HEIGHT;

  //UpdateRowHeights;
end;

procedure TfrmCustomGrid.sbRowHeightIncreaseClick(Sender: TObject);
begin
  if xSettings.DefaultRowHeight >= MAX_ROW_HEIGHT then
    Exit;

  oldRowHeight := xSettings.DefaultRowHeight;
  xSettings.DefaultRowHeight := xSettings.DefaultRowHeight + 2;

  //UpdateRowHeights;
end;

procedure TfrmCustomGrid.sbSaveRecordClick(Sender: TObject);
begin
  if isWorking then
    Exit;

  isWorking := True;
  try
    dsLink.DataSet.Post;
  finally
    isWorking := False;
  end;
end;

procedure TfrmCustomGrid.sbShareChildClick(Sender: TObject);
begin
  if xSettings.FirstQuickExport then
  begin
    ShowOnboardingBig(obtQuickExport);
    xSettings.FirstQuickExport := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstQuickExport', False);
  end;

  case nbChilds.PageIndex of
    0: ExportDlg(dsLink1.DataSet);
    1: ExportDlg(dsLink2.DataSet);
    2: ExportDlg(dsLink3.DataSet);
    3: ExportDlg(dsLink4.DataSet);
    4: ExportDlg(dsLink5.DataSet);
    5: ExportDlg(dsLink6.DataSet);
    6: ExportDlg(dsLink7.DataSet);
  end;
end;

procedure TfrmCustomGrid.sbShareMapPointsClick(Sender: TObject);
var
  aFilename: String;
  Pts: TMapPointList;
begin
  // Export map points
  DMM.SaveKmlDlg.InitialDir := xSettings.LastPathUsed;
  if DMM.SaveKmlDlg.Execute then
  begin
    aFilename := DMM.SaveKmlDlg.FileName;
    Pts := TMapPointList.Create;
    try
      DBToMapPoints(FTableType, dsLink.DataSet, True, Pts);

      case ExtractFileExt(aFilename) of
        '.kml':     SavePointsToKML(Pts, aFilename);
        '.kmz':     SavePointsToKML(Pts, aFilename, True);
        '.gpx':     SavePointsToGPX(Pts, aFilename);
        '.csv':     SavePointsToCSV(Pts, aFilename);
        '.geojson': SavePointsToGeoJSON(Pts, aFilename);
      end;
    finally
      Pts.Free;
    end;
  end;
end;

procedure TfrmCustomGrid.sbShareRecordsClick(Sender: TObject);
begin
  if xSettings.FirstQuickExport then
  begin
    ShowOnboardingBig(obtQuickExport);
    xSettings.FirstQuickExport := False;
    xSettings.SaveOnboarding('/ONBOARDING/FirstQuickExport', False);
  end;

  ExportDlg(dsLink.DataSet);
end;

procedure TfrmCustomGrid.sbShowChildSidePanelClick(Sender: TObject);
begin
  pChildRightPanel.Visible := sbShowChildSidePanel.Down;
  UpdateChildRightPanel;
end;

procedure TfrmCustomGrid.sbShowRecordClick(Sender: TObject);
begin
  pSide.Visible := (Sender as TSpeedButton).Down;
  //SplitRight.Visible := pSide.Visible;

  if (Sender as TSpeedButton).Down then
  begin
    cpSide.PageIndex := (Sender as TSpeedButton).Tag;
    EnsureSidePanelLoaded;

    if (cpSide.ActivePageComponent = cardMap) then
    begin
      if xSettings.FirstMapView then
      begin
        ShowOnboardingBig(obtMap);
        xSettings.FirstMapView := False;
        xSettings.SaveOnboarding('/ONBOARDING/FirstMapView', False);
      end;
      RefreshMap;
    end
    else
    if (cpSide.ActivePageComponent = cardImages) or (cpSide.ActivePageComponent = cardAudio) or
      (cpSide.ActivePageComponent = cardVideos) or (cpSide.ActivePageComponent = cardDocs) then
    begin
      if xSettings.FirstMediaAdded then
      begin
        ShowOnboardingBig(obtAddMedia);
        xSettings.FirstMediaAdded := False;
        xSettings.SaveOnboarding('/ONBOARDING/FirstMediaAdded', False);
      end;
      if (cpSide.ActivePageComponent = cardImages) then
        gridImages.Invalidate;
    end
    else
    if (cpSide.ActivePageComponent = cardSummary) then
    begin
      if xSettings.FirstSummaryView then
      begin
        ShowOnboardingBig(obtSummary);
        xSettings.FirstSummaryView := False;
        xSettings.SaveOnboarding('/ONBOARDING/FirstSummaryView', False);
      end;
    end
    else
    if (cpSide.ActivePageComponent = cardColumns) then
    begin
      if xSettings.FirstColumnsView then
      begin
        ShowOnboardingBig(obtGridSettings);
        xSettings.FirstColumnsView := False;
        xSettings.SaveOnboarding('/ONBOARDING/FirstColumnsView', False);
      end;
    end;
  end;

  if (pSide.Visible) and (cpSide.ActivePageComponent = cardSummary) then
    Summary;

  //frmMain.UpdateMenu(frmMain.PGW.ActivePageComponent);
end;

procedure TfrmCustomGrid.sbVideoInfoClick(Sender: TObject);
begin
  EditVideoInfo(qVideos, dsLink.DataSet, FTableType);
end;

procedure TfrmCustomGrid.sbViewImageClick(Sender: TObject);
begin
  ViewImage(qImages);
  LoadImagesMetadataFromDB;
end;

function TfrmCustomGrid.Search(aValue: String): Boolean;
begin
  Result := False;

  if isWorking then
    Exit;

  isWorking := True;
  DBG.BeginUpdate;
  try
    {$IFDEF DEBUG}
    LogDebug('Search value: ' + aValue);
    {$ENDIF}
    FSearch.TextFilters.Clear;
    FSearch.QuickFilters.Clear;
    FSearch.ScientificNameSearch := Trim(aValue);
    FMasterTotal := -1;
    lblRecordStatus.Caption := rsLoadingRecords;

    AddBooleanFilter(FSearch, COL_MARKED_STATUS, rscMarkedStatus, rbMarkedYes.Checked, rbMarkedNo.Checked);

    Result := FModule.Search(aValue);

    LoadRecordRow;
    UpdateButtons(dsLink.DataSet);
    //RefreshAutoSizeColumns;
  finally
    isFiltered := FSearch.QuickFilters.Count > 0;
    isWorking := False;
    DBG.EndUpdate;
  end;

  LogDebug('Filters applied');
end;

procedure TfrmCustomGrid.SetAudios;
begin
  with qAudios, SQL do
  begin
    case FTableType of
      tbNone: ;
      //tbZooTaxa: ;
      tbIndividuals:    Add('WHERE (snd.active_status = 1) AND (snd.individual_id = :individual_id)');
      //tbCaptures: ;
      //tbExpeditions: ;
      //tbSurveys: ;
      tbSightings:      Add('WHERE (snd.active_status = 1) AND (snd.sighting_id = :sighting_id)');
      tbSpecimens:      Add('WHERE (snd.active_status = 1) AND (snd.specimen_id = :specimen_id)');
      //tbSamplePreps: ;
    end;
  end;

  if FTableType in [tbIndividuals, tbSightings, tbSpecimens] then
  begin
    qAudios.SQL.Add('ORDER BY snd.recording_date, snd.recording_time ASC');
    qAudios.DataSource := dsLink;
    //{$IFDEF DEBUG}
    //LogSQL(qAudios.SQL);
    //{$ENDIF}
    qAudios.Open;
  end;
end;

procedure TfrmCustomGrid.SetDocs;
begin
  with qDocs, SQL do
  begin
    case FTableType of
      tbNone: ;
      //tbUsers: ;
      //tbRecordHistory: ;
      //tbRecordVerifications: ;
      //tbGazetteer: ;
      tbSamplingPlots:  Add('WHERE (active_status = 1) AND (net_station_id = :sampling_plot_id)');
      //tbPermanentNets: ;
      //tbInstitutions: ;
      tbPeople:         Add('WHERE (active_status = 1) AND (person_id = :person_id)');
      tbProjects:       Add('WHERE (active_status = 1) AND (project_id = :project_id)');
      //tbProjectTeams: ;
      tbPermits:        Add('WHERE (active_status = 1) AND (permit_id = :permit_id)');
      //tbTaxonRanks: ;
      //tbZooTaxa: ;
      //tbBotanicTaxa: ;
      //tbBands: ;
      //tbBandHistory: ;
      tbIndividuals:    Add('WHERE (active_status = 1) AND (individual_id = :individual_id)');
      tbCaptures:       Add('WHERE (active_status = 1) AND (capture_id = :capture_id)');
      //tbMolts: ;
      tbNests:          Add('WHERE (active_status = 1) AND (nest_id = :nest_id)');
      //tbNestOwners: ;
      //tbNestRevisions: ;
      //tbEggs: ;
      tbMethods:        Add('WHERE (active_status = 1) AND (method_id = :method_id)');
      tbExpeditions:    Add('WHERE (active_status = 1) AND (expedition_id = :expedition_id)');
      tbSurveys:        Add('WHERE (active_status = 1) AND (survey_id = :survey_id)');
      //tbSurveyTeams: ;
      //tbNetsEffort: ;
      //tbWeatherLogs: ;
      tbSightings:      Add('WHERE (active_status = 1) AND (sighting_id = :sighting_id)');
      tbSpecimens:      Add('WHERE (active_status = 1) AND (specimen_id = :specimen_id)');
      //tbSamplePreps: ;
      //tbSpecimenCollectors: ;
    end;
  end;

  if FTableType in [tbIndividuals, tbSightings, tbSpecimens, tbSamplingPlots, tbPeople, tbProjects, tbPermits,
    tbCaptures, tbNests, tbMethods, tbExpeditions, tbSurveys] then
  begin
    qDocs.SQL.Add('ORDER BY document_date, document_time ASC');
    qDocs.DataSource := dsLink;
    //{$IFDEF DEBUG}
    //LogSQL(qDocs.SQL);
    //{$ENDIF}
    qDocs.Open;
  end;
end;

procedure TfrmCustomGrid.SetFilters(Sender: TObject);
begin
  if not FCanToggle then
    Exit;

  Search(FSearchString);
end;

procedure TfrmCustomGrid.SetGridColumns(aGrid: TDBGrid);
begin
  if aGrid.DataSource = nil then
    Exit;

  if aGrid = DBG then
    FModule.ConfigureColumns(aGrid)
  else
  if aGrid = gridChild1 then
    FModule.Submodules[0].ConfigureColumns
  else
  if aGrid = gridChild2 then
    FModule.Submodules[1].ConfigureColumns
  else
  if aGrid = gridChild3 then
    FModule.Submodules[2].ConfigureColumns
  else
  if aGrid = gridChild4 then
    FModule.Submodules[3].ConfigureColumns
  else
  if aGrid = gridChild5 then
    FModule.Submodules[4].ConfigureColumns
  else
  if aGrid = gridChild6 then
    FModule.Submodules[5].ConfigureColumns
  else
  if aGrid = gridChild7 then
    FModule.Submodules[6].ConfigureColumns;

  //aGrid.OptionsExtra := aGrid.OptionsExtra - [dgeAutoColumns];

  {$IFDEF DEBUG}
  LogDebug(Format('%s: %d columns (%d visible)', [aGrid.Name, aGrid.Columns.Count, aGrid.Columns.VisibleCount]));
  {$ENDIF}
end;

procedure TfrmCustomGrid.SetImages;
begin
  with qImages, SQL do
  begin
    case FTableType of
      tbNone: ;
      //tbGazetteer: ;
      //tbSamplingPlots: ;
      //tbPermanentNets: ;
      //tbInstitutions: ;
      //tbPeople: ;
      //tbProjects: ;
      //tbPermits: ;
      //tbZooTaxa: ;
      //tbBotanicTaxa: ;
      tbIndividuals:    Add('WHERE (img.active_status = 1) AND (img.individual_id = :individual_id)');
      tbCaptures:       Add('WHERE (img.active_status = 1) AND (img.capture_id = :capture_id)');
      tbFeathers:       Add('WHERE (img.active_status = 1) AND (img.feather_id = :feather_id)');
      tbNests:          Add('WHERE (img.active_status = 1) AND (img.nest_id = :nest_id)');
      tbNestRevisions:  Add('WHERE (img.active_status = 1) AND (img.nest_revision_id = :nest_revision_id)');
      tbEggs:           Add('WHERE (img.active_status = 1) AND (img.egg_id = :egg_id)');
      //tbMethods: ;
      //tbExpeditions: ;
      tbSurveys:        Add('WHERE (img.active_status = 1) AND (img.survey_id = :survey_id)');
      //tbWeatherLogs: ;
      tbSightings:      Add('WHERE (img.active_status = 1) AND (img.sighting_id = :sighting_id)');
      tbSpecimens:      Add('WHERE (img.active_status = 1) AND (img.specimen_id = :specimen_id)');
      //tbSamplePreps: ;
      //tbVegetation: ;
    end;
  end;

  if FTableType in [tbIndividuals, tbCaptures, tbNests, tbNestRevisions, tbEggs, tbSurveys, tbSightings, tbSpecimens] then
  begin
    qImages.SQL.Add('ORDER BY img.image_date, img.image_time ASC');
    qImages.DataSource := dsLink;
    //{$IFDEF DEBUG}
    //LogSQL(qImages.SQL);
    //{$ENDIF}
    qImages.Open;
  end;
end;

procedure TfrmCustomGrid.SetModule;
var
  i: Integer;
begin
  // "Disconnected" queries (sqoKeepOpenOnCommit) require PacketRecords = -1
  if (FModule.DataSet is TSQLQuery) and
    not (sqoKeepOpenOnCommit in TSQLQuery(FModule.DataSet).Options) then
    TSQLQuery(FModule.DataSet).PacketRecords := 300;
  for i := 0 to FModule.Submodules.Count - 1 do
    if (FModule.Submodules[i].DataSet is TSQLQuery) and
      not (sqoKeepOpenOnCommit in TSQLQuery(FModule.Submodules[i].DataSet).Options) then
      TSQLQuery(FModule.Submodules[i].DataSet).PacketRecords := 300;
  qAudios.PacketRecords := 300;
  qDocs.PacketRecords := 300;
  qImages.PacketRecords := 300;
  qRecycle.PacketRecords := 300;
  qVideos.PacketRecords := 300;

  Caption := FModule.CaptionText;
  FSearch.DataSet := TSQLQuery(FModule.DataSet);
  dsLink.DataSet := FSearch.DataSet;
  if FModule.TableType = tbSightings then
    FSearch.GroupBy.Text := 's.sighting_id';

  // Set default data sorting
  for i := 0 to FModule.DefaultSort.Count - 1 do
  begin
    AddSortedField(FModule.DefaultSort[i].FieldName, FModule.DefaultSort[i].Direction,
      FModule.DefaultSort[i].Collation, FModule.DefaultSort[i].UseTablePrefix);
  end;

  // Set visible buttons
  sbRecordVerifications.Visible := (gufShowVerifications in FModule.UiFlags);
  sbShowSummary.Visible := (gufShowSummary in FModule.UiFlags);
  if (gufShowMap in FModule.UiFlags) then
  begin
    mapGeo.Active := True;
    sbShowMap.Visible := True;
  end;
  sbShowImages.Visible := (gufShowImages in FModule.UiFlags);
  sbShowAudio.Visible := (gufShowAudios in FModule.UiFlags);
  sbShowVideos.Visible := (gufShowVideos in FModule.UiFlags);
  sbShowDocs.Visible := (gufShowDocs in FModule.UiFlags);
  if (gufShowMoreOptions in FModule.UiFlags) then
  begin
    pmpAddCountriesAndStates.Visible := (gufShowAddCountries in FModule.UiFlags);
    pmpAddMunicipalities.Visible := (gufShowAddMunicipalities in FModule.UiFlags);
    pmpReceiveBands.Visible := (gufShowReceiveBands in FModule.UiFlags);
    pmpTransferBandsTo.Visible := (gufShowTransferBands in FModule.UiFlags);
    pmpBandHistory.Visible := (gufShowBandHistory in FModule.UiFlags);
    pmgBandHistory.Visible := (gufShowBandHistory in FModule.UiFlags);
    pmpBandsBalance.Visible := (gufShowBandsBalance in FModule.UiFlags);
    sbMoreOptions.Visible := True;
  end;
  if (gufShowInsertBatch in FModule.UiFlags) then
  begin
    if FModule.TableType = tbFeathers then
    begin
      sbInsertBatch.ImageIndex := 104;
      sbInsertBatch.DisabledImageIndex := 105;
    end;
    sbInsertBatch.Visible := True;
  end;

  // Set the childs panel
  FChildTable := tbNone;
  nbChilds.PageIndex := 0;
  if not Assigned(DMS) then
    DMS := TDMS.Create(nil);
  if not Assigned(DMB) then
    DMB := TDMB.Create(nil);
  if not Assigned(DMI) then
    DMI := TDMI.Create(nil);

  if FModule.Submodules.Count > 0 then
  begin
    FChildTable := FModule.Submodules[0].TableType;
    for i := 0 to FModule.Submodules.Count - 1 do
    begin
      case i of
        0: dsLink1.DataSet := FModule.Submodules[i].DataSet;
        1: dsLink2.DataSet := FModule.Submodules[i].DataSet;
        2: dsLink3.DataSet := FModule.Submodules[i].DataSet;
        3: dsLink4.DataSet := FModule.Submodules[i].DataSet;
        4: dsLink5.DataSet := FModule.Submodules[i].DataSet;
        5: dsLink6.DataSet := FModule.Submodules[i].DataSet;
        6: dsLink7.DataSet := FModule.Submodules[i].DataSet;
      end;
    end;
  end;
  pChildsBar.Visible := FModule.Submodules.Count > 0;
  // Set the new child menu
  pmcNewSurvey.Visible := (FModule.TableType = tbExpeditions);

  pmcNewCapture.Visible := (FModule.TableType = tbIndividuals);
  pmcNewFeather.Visible := (FModule.TableType = tbIndividuals);
  pmcNewSighting.Visible := (FModule.TableType = tbIndividuals);
  pmcNewNest.Visible := (FModule.TableType = tbIndividuals);
  pmcNewSpecimen.Visible := (FModule.TableType = tbIndividuals);

  pmcNewNestOwner.Visible := (FModule.TableType = tbNests);
  pmcNewNestRevision.Visible := (FModule.TableType = tbNests);
  pmcNewEgg.Visible := (FModule.TableType = tbNests);

  pmcNewPermanentNet.Visible := (FModule.TableType = tbSamplingPlots);

  pmcNewOccurrencePoint.Visible := (FModule.TableType in [tbSightings, tbSurveys, tbIndividuals]);

  pmcNewProjectMember.Visible := (FModule.TableType = tbProjects);
  pmcNewProjectGoal.Visible := (FModule.TableType = tbProjects);
  pmcNewChronogramActivity.Visible := (FModule.TableType = tbProjects);
  pmcNewBudgetItem.Visible := (FModule.TableType = tbProjects);
  pmcNewExpense.Visible := (FModule.TableType = tbProjects);

  pmcNewCollector.Visible := (FModule.TableType = tbSpecimens);
  pmcNewSamplePrep.Visible := (FModule.TableType = tbSpecimens);

  pmcNewSurveyMember.Visible := (FModule.TableType = tbSurveys);
  pmcNewMistnet.Visible := (FModule.TableType = tbSurveys);
  pmcNewWeatherLog.Visible := (FModule.TableType = tbSurveys);
  pmcNewCapture.Visible := (FModule.TableType = tbSurveys);
  pmcNewSighting.Visible := (FModule.TableType = tbSurveys);
  pmcNewVegetation.Visible := (FModule.TableType = tbSurveys);
  // Set visible child buttons
  sbChildVerifications.Visible := (gufShowVerifications in FModule.UiFlags);

  {$IFDEF DEBUG}PerfMark('SetModule: visibility flags');{$ENDIF}
  CreatePanelTabs;
  {$IFDEF DEBUG}PerfMark('SetModule: CreatePanelTabs');{$ENDIF}
  SplitChild.Visible := pChild.Visible;
  Search(EmptyStr);
  {$IFDEF DEBUG}PerfMark('SetModule: Search(EmptyStr) (main query open)');{$ENDIF}
end;

procedure TfrmCustomGrid.EnsureRecycleLoaded;
begin
  if qRecycle.Active then
    Exit;

  qRecycle.Open;

  lblRecycleWarning.Caption := Format(rsRecycleAutoDeleteInfo, [xSettings.ClearDeletedPeriod * 30]);
  pRecycleWarning.Visible := xSettings.ClearDeletedPeriod > 0;

  LoadRecycleMetadataFromDB;
end;

procedure TfrmCustomGrid.EnsureFiltersLoaded;
begin
  FFiltersPanelOpened := True;
  if FFiltersDirty then
  begin
    FFiltersDirty := False;
    UpdateFilterPanels;
  end;
end;

procedure TfrmCustomGrid.EnsureSidePanelLoaded;
begin
  if cpSide.ActivePageComponent = cardQuickFilters then
    EnsureFiltersLoaded
  else
  if cpSide.ActivePageComponent = cardRecycle then
    EnsureRecycleLoaded;
end;

procedure TfrmCustomGrid.SetRecycle;
begin

  case FTableType of
    tbNone: ;
    tbUsers: ;
    tbRecordHistory: ;
    tbGazetteer:
    begin
      qRecycle.MacroByName('FID').AsString := COL_SITE_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_SITE_NAME;
    end;
    tbSamplingPlots:
    begin
      qRecycle.MacroByName('FID').AsString := COL_SAMPLING_PLOT_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbPermanentNets: ;
    tbInstitutions:
    begin
      qRecycle.MacroByName('FID').AsString := COL_INSTITUTION_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbPeople:
    begin
      qRecycle.MacroByName('FID').AsString := COL_PERSON_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbProjects:
    begin
      qRecycle.MacroByName('FID').AsString := COL_PROJECT_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_PROJECT_TITLE;
    end;
    tbProjectTeams: ;
    tbPermits:
    begin
      qRecycle.MacroByName('FID').AsString := COL_PERMIT_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_PERMIT_NAME;
    end;
    tbTaxonRanks: ;
    tbZooTaxa: ;
    tbBotanicTaxa:
    begin
      qRecycle.MacroByName('FID').AsString := COL_TAXON_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_SCIENTIFIC_NAME;
    end;
    tbBands:
    begin
      qRecycle.MacroByName('FID').AsString := COL_BAND_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbBandHistory: ;
    tbIndividuals:
    begin
      qRecycle.MacroByName('FID').AsString := COL_INDIVIDUAL_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbCaptures:
    begin
      qRecycle.MacroByName('FID').AsString := COL_CAPTURE_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbFeathers:
    begin
      qRecycle.MacroByName('FID').AsString := COL_FEATHER_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FEATHER_TRAIT;
    end;
    tbNests:
    begin
      qRecycle.MacroByName('FID').AsString := COL_NEST_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbNestOwners: ;
    tbNestRevisions:
    begin
      qRecycle.MacroByName('FID').AsString := COL_NEST_REVISION_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbEggs:
    begin
      qRecycle.MacroByName('FID').AsString := COL_EGG_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbMethods:
    begin
      qRecycle.MacroByName('FID').AsString := COL_METHOD_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_METHOD_NAME;
    end;
    tbExpeditions:
    begin
      qRecycle.MacroByName('FID').AsString := COL_EXPEDITION_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_EXPEDITION_NAME;
    end;
    tbSurveys:
    begin
      qRecycle.MacroByName('FID').AsString := COL_SURVEY_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbSurveyTeams: ;
    tbNetsEffort: ;
    tbWeatherLogs: ;
    tbSightings:
    begin
      qRecycle.MacroByName('FID').AsString := COL_SIGHTING_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbSpecimens:
    begin
      qRecycle.MacroByName('FID').AsString := COL_SPECIMEN_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_FULL_NAME;
    end;
    tbSamplePreps: ;
    tbSpecimenCollectors: ;
    tbImages: ;
    tbAudioLibrary: ;
    tbPoiLibrary:
    begin
      qRecycle.MacroByName('FID').AsString := COL_POI_ID;
      qRecycle.MacroByName('FNAME').AsString := COL_POI_NAME;
    end;
  end;
  qRecycle.MacroByName('FTABLE').AsString := TABLE_NAMES[FTableType];
  //lblRecycleId.DataField := qRecycle.MacroByName('FID').AsString;
  //lblRecycleName.DataField := qRecycle.MacroByName('FNAME').AsString;

end;

procedure TfrmCustomGrid.SetSidePanel(aValue: Boolean);
begin
  if FSidePanel <> oldSidePanel then
    oldSidePanel := FSidePanel;
  FSidePanel := aValue;
  pSide.Visible := FSidePanel;
  //SplitRight.Visible := pSide.Visible;
end;

procedure TfrmCustomGrid.SetVideos;
begin
  with qVideos, SQL do
  begin
    case FTableType of
      tbNone: ;
      //tbGazetteer: ;
      //tbSamplingPlots: ;
      //tbPermanentNets: ;
      //tbInstitutions: ;
      //tbPeople: ;
      //tbProjects: ;
      //tbPermits: ;
      //tbZooTaxa: ;
      //tbBotanicTaxa: ;
      tbIndividuals:    Add('WHERE (vid.active_status = 1) AND (vid.individual_id = :individual_id)');
      tbCaptures:       Add('WHERE (vid.active_status = 1) AND (vid.capture_id = :capture_id)');
      //tbFeathers: ;
      tbNests:          Add('WHERE (vid.active_status = 1) AND (vid.nest_id = :nest_id)');
      tbNestRevisions:  Add('WHERE (vid.active_status = 1) AND (vid.nest_revision_id = :nest_revision_id)');
      //tbEggs: ;
      //tbMethods: ;
      //tbExpeditions: ;
      tbSurveys:        Add('WHERE (vid.active_status = 1) AND (vid.survey_id = :survey_id)');
      //tbWeatherLogs: ;
      tbSightings:      Add('WHERE (vid.active_status = 1) AND (vid.sighting_id = :sighting_id)');
      //tbSpecimens: ;
      //tbSamplePreps: ;
      //tbVegetation: ;
    end;
  end;

  if FTableType in [tbIndividuals, tbCaptures, tbNests, tbNestRevisions, tbSurveys, tbSightings] then
  begin
    qVideos.SQL.Add('ORDER BY vid.recording_date, vid.recording_time ASC');
    qVideos.DataSource := dsLink;
    //{$IFDEF DEBUG}
    //LogSQL(qImages.SQL);
    //{$ENDIF}
    qVideos.Open;
  end;
end;

procedure TfrmCustomGrid.SetSideIndex(aValue: Integer);
begin
  if ShowSidePanel then
  begin
    if FSideIndex <> oldSideIndex then
      oldSideIndex := FSideIndex;
    FSideIndex := aValue;
    cpSide.PageIndex := FSideIndex;
    EnsureSidePanelLoaded;
  end;
end;

procedure TfrmCustomGrid.SetSearchString(aValue: String);
begin
  if not FCanToggle then
    Exit;

  if FSearchString <> oldSearchString then
    oldSearchString := FSearchString;
  FSearchString := aValue;

  Search(FSearchString);
end;

procedure TfrmCustomGrid.SplitChildMoved(Sender: TObject);
begin
  FChildPanelFactor := pChild.Height / (pClient.Height - SplitChild.Height);
end;

procedure TfrmCustomGrid.SplitRightMoved(Sender: TObject);
begin
  FSidePanelFactor := pSide.Width / (ClientWidth);
end;

procedure TfrmCustomGrid.Summary;
begin
  if not sbShowSummary.Down then
    Exit;

  try
    pMsgSummary.Visible := True;
    gridSummary.BeginUpdate;
    case FTableType of
      tbNone: ;
      tbGazetteer:          SummaryGazetteer(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbSamplingPlots:      SummarySamplingPlots(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      //tbPermanentNets: ;
      tbInstitutions:       SummaryInstitutions(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbPeople:             SummaryPeople(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbProjects:           SummaryProjects(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      //tbProjectTeams: ;
      tbPermits:            SummaryPermits(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      //tbTaxonRanks: ;
      //tbZooTaxa: ;
      tbBotanicTaxa:        SummaryBotanicTaxa(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbBands:              SummaryBands(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbIndividuals:        SummaryIndividuals(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbCaptures:           SummaryCaptures(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbFeathers:           SummaryFeathers(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbNests:              SummaryNests(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      //tbNestOwners: ;
      tbNestRevisions:      SummaryNestRevisions(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbEggs:               SummaryEggs(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbMethods:            SummaryMethods(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbExpeditions:        SummaryExpeditions(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbSurveys:            SummarySurveys(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      //tbSurveyTeams: ;
      //tbNetsEffort: ;
      //tbWeatherLogs: ;
      tbSightings:          SummarySightings(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      tbSpecimens:          SummarySpecimens(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
      //tbSamplePreps: ;
      //tbSpecimenCollectors: ;
      tbPoiLibrary:         SummaryPoiLibrary(qChart, DBG.SelectedColumn.FieldName, FSearch.SQLString);
    end;
    TranslateSummary(qChart);
    gridSummary.AutoAdjustColumns;
  finally
    gridSummary.EndUpdate;
    pMsgSummary.Visible := False;
  end;
end;

procedure TfrmCustomGrid.TimerChildUpdateTimer(Sender: TObject);
var
  DS: TDataSet;
  aId, aTotalProblems: Integer;
  aStatus: TRecordReviewStatus;
begin
  DS := nil;
  TimerChildUpdate.Enabled := False;
  aTotalProblems := 0;

  if (isClosing) then
    Exit;

  case nbChilds.PageIndex of
    0: DS := dsLink1.DataSet;
    1: DS := dsLink2.DataSet;
    2: DS := dsLink3.DataSet;
    3: DS := dsLink4.DataSet;
    4: DS := dsLink5.DataSet;
    5: DS := dsLink6.DataSet;
    6: DS := dsLink7.DataSet;
  end;

  aId := DS.FieldByName(GetPrimaryKey(FChildTable)).AsInteger;

  aStatus := GetRecordVerification(TABLE_NAMES[FChildTable], aId, aTotalProblems);

  case aStatus of
    rvwNotReviewed: sbChildVerifications.Caption := rsNotReviewed;
    rvwRecordOk: sbChildVerifications.Caption := rsRecordOK;
    rvwRecordWithProblems:
    begin
      if aTotalProblems > 1 then
        sbChildVerifications.Caption := Format(rsTotalProblemsPlural, [aTotalProblems])
      else
        sbChildVerifications.Caption := Format(rsTotalProblems, [aTotalProblems]);
    end;
  end;
end;

procedure TfrmCustomGrid.TimerFindTimer(Sender: TObject);
begin
  TimerFind.Enabled := False;

  SearchString := eSearch.Text;
end;

procedure TfrmCustomGrid.TimerOpenTimer(Sender: TObject);
begin
  TimerOpen.Enabled := False;
  //try
  //  Screen.BeginTempCursor(crAppStart);
    OpenAsync;
  //finally
  //  Screen.EndTempCursor(crAppStart);
  //end;
end;

procedure TfrmCustomGrid.TimerRecordUpdateTimer(Sender: TObject);
var
  aStatus: TRecordReviewStatus;
  aId, aTotalProblems: Integer;
  DS: TDataSet;
begin
  TimerRecordUpdate.Enabled := False;
  aTotalProblems := 0;

  if (isClosing) then
    Exit;

  DS := dsLink.DataSet;
  aId := DS.FieldByName(GetPrimaryKey(FTableType)).AsInteger;

  LoadImagesMetadataFromDB;
  RefreshAutoSizeColumns;
  UpdateClosedChildCounts;
  UpdateMasterCountLabel;

  aStatus := GetRecordVerification(TABLE_NAMES[FTableType], aId, aTotalProblems);

  case aStatus of
    rvwNotReviewed: sbRecordVerifications.Caption := rsNotReviewed;
    rvwRecordOk: sbRecordVerifications.Caption := rsRecordOK;
    rvwRecordWithProblems:
    begin
      if aTotalProblems > 1 then
        sbRecordVerifications.Caption := Format(rsTotalProblemsPlural, [aTotalProblems])
      else
        sbRecordVerifications.Caption := Format(rsTotalProblems, [aTotalProblems]);
    end;
  end;

  if FTableType = tbGazetteer then
    pmpAddMunicipalities.Enabled := dsLink.DataSet.FieldByName(COL_SITE_RANK).AsString = SITE_RANKS[srState];
end;

procedure TfrmCustomGrid.TimerUpdateTimer(Sender: TObject);
begin
  if (isWorking) or (isOpening) or (isClosing) then
    Exit;

  if (oldAutoSizeCols <> xSettings.AutoAdjustColumns) then
    UpdateAutoSizeColumns;
  if (oldRowHeight <> xSettings.DefaultRowHeight) then
    UpdateRowHeights;
end;

procedure TfrmCustomGrid.tvDateFilterChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Data: PSiteNodeData;
begin
  Data := Sender.GetNodeData(Node);
  Data^.Checked := Node^.CheckState = csCheckedNormal;

  if Sender.CheckedCount = 1 then
    lblCountDateFilter.Caption := Format(rsOneSelectedFemale, [Sender.CheckedCount])
  else
  if Sender.CheckedCount > 1 then
    lblCountDateFilter.Caption := Format(rsMoreSelectedFemale, [Sender.CheckedCount])
  else
    lblCountDateFilter.Caption := rsNoneSelectedFemale;

  if FCanToggle then
    Search(FSearchString);
end;

procedure TfrmCustomGrid.tvDateFilterChecking(Sender: TBaseVirtualTree; Node: PVirtualNode;
  var NewState: TCheckState; var Allowed: Boolean);
begin
  //Allowed := FCanToggle;
end;

procedure TfrmCustomGrid.tvDateFilterFreeNode(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Data: PDateNodeData;
begin
  Data := Sender.GetNodeData(Node);
  Data^.Free;
end;

procedure TfrmCustomGrid.tvDateFilterGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
var
  Data: PDateNodeData;
begin
  Data := Sender.GetNodeData(Node);

  CellText := Data^.Caption;
end;

procedure TfrmCustomGrid.tvDateFilterInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
begin
  Node^.CheckType := ctTriStateCheckBox;
end;

procedure TfrmCustomGrid.tvSiteFilterChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Data: PSiteNodeData;
begin
  Data := Sender.GetNodeData(Node);
  Data^.Checked := Node^.CheckState = csCheckedNormal;

  if Sender.CheckedCount = 1 then
    lblCountSiteFilter.Caption := Format(rsOneSelected, [Sender.CheckedCount])
  else
  if Sender.CheckedCount > 1 then
    lblCountSiteFilter.Caption := Format(rsMoreSelected, [Sender.CheckedCount])
  else
    lblCountSiteFilter.Caption := rsNoneSelected;

  if FCanToggle then
    Search(FSearchString);
end;

procedure TfrmCustomGrid.tvSiteFilterChecking(Sender: TBaseVirtualTree; Node: PVirtualNode;
  var NewState: TCheckState; var Allowed: Boolean);
begin
  //Allowed := FCanToggle;
end;

procedure TfrmCustomGrid.tvSiteFilterFreeNode(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Data: PSiteNodeData;
begin
  Data := Sender.GetNodeData(Node);
  Data^.Free;
end;

procedure TfrmCustomGrid.tvSiteFilterGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
var
  Data: PSiteNodeData;
begin
  Data := Sender.GetNodeData(Node);
  ImageIndex := Data^.ImageIndex;
end;

procedure TfrmCustomGrid.tvSiteFilterGetText(Sender: TBaseVirtualTree; Node: PVirtualNode; Column: TColumnIndex;
  TextType: TVSTTextType; var CellText: String);
var
  Data: PSiteNodeData;
begin
  Data := Sender.GetNodeData(Node);

  CellText := Data^.Caption;
end;

procedure TfrmCustomGrid.tvSiteFilterInitNode(Sender: TBaseVirtualTree; ParentNode, Node: PVirtualNode;
  var InitialStates: TVirtualNodeInitStates);
begin
  Node^.CheckType := ctCheckBox;
end;

procedure TfrmCustomGrid.tvTaxaFilterChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Data: PTaxonNodeData;
begin
  if not FCanToggle then
    Exit;

  Data := Sender.GetNodeData(Node);
  Data^.Checked := Node^.CheckState = csCheckedNormal;

  if Sender.CheckedCount = 1 then
    lblCountTaxonFilter.Caption := Format(rsOneSelected, [Sender.CheckedCount])
  else
  if Sender.CheckedCount > 1 then
    lblCountTaxonFilter.Caption := Format(rsMoreSelected, [Sender.CheckedCount])
  else
    lblCountTaxonFilter.Caption := rsNoneSelected;

  Search(FSearchString);
end;

procedure TfrmCustomGrid.tvTaxaFilterChecking(Sender: TBaseVirtualTree; Node: PVirtualNode;
  var NewState: TCheckState; var Allowed: Boolean);
begin
  //Allowed := FCanToggle;
end;

procedure TfrmCustomGrid.tvTaxaFilterFreeNode(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Data: PTaxonNodeData;
begin
  Data := Sender.GetNodeData(Node);
  Data^.Free;
end;

procedure TfrmCustomGrid.tvTaxaFilterGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
var
  Data: PTaxonNodeData;
begin
  Data := Sender.GetNodeData(Node);
  ImageIndex := Data^.ImageIndex;
end;

procedure TfrmCustomGrid.tvTaxaFilterGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
var
  Data: PTaxonNodeData;
begin
  Data := Sender.GetNodeData(Node);

  CellText := Data^.Caption;
end;

procedure TfrmCustomGrid.tvTaxaFilterInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
begin
  Node^.CheckType := ctCheckBox;
end;

procedure TfrmCustomGrid.tvTaxaFilterPaintText(Sender: TBaseVirtualTree;
  const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType);
var
  Level: Integer;
begin
  Level := Sender.GetNodeLevel(Node);
  if Level > 1 then
    TargetCanvas.Font.Style := Font.Style + [fsItalic];
end;

procedure TfrmCustomGrid.UpdateAudioButtons(aDataSet: TDataSet);
var
  Cnt, MasterCnt: Integer;
begin
  if isClosing then
    Exit;

  case aDataSet.State of
    dsInactive:
    begin
      sbAddAudio.Enabled := False;
      sbAudioInfo.Enabled := False;
      sbDelAudio.Enabled := False;
      sbPlayAudio.Enabled := False;

    end;
    dsBrowse:
    begin
      MasterCnt := Ord(not dsLink.DataSet.IsEmpty);
      Cnt := Ord(not aDataSet.IsEmpty);
      sbAddAudio.Enabled := (MasterCnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanInsertTable(FTableType);
      sbAudioInfo.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FTableType);
      sbDelAudio.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanDeleteTable(FTableType);
      sbPlayAudio.Enabled := (Cnt > 0);

    end;
    dsEdit, dsInsert:
    begin
      sbAddAudio.Enabled := False;
      sbAudioInfo.Enabled := False;
      sbDelAudio.Enabled := False;
      sbPlayAudio.Enabled := False;

    end;
  end;

  pmaAddAudio.Enabled := sbAddAudio.Enabled;
  pmaAudioInfo.Enabled := sbAudioInfo.Enabled;
  pmaDelAudio.Enabled := sbDelAudio.Enabled;
  pmaPlayAudio.Enabled := sbPlayAudio.Enabled;
  pmaRefreshAudios.Enabled := sbAddAudio.Enabled;
end;

procedure TfrmCustomGrid.UpdateAutoSizeColumns;
begin
  oldAutoSizeCols := xSettings.AutoAdjustColumns;
  if xSettings.AutoAdjustColumns then
  begin
    DBG.Options := DBG.Options + [dgAutoSizeColumns];
    gridChild1.Options := gridChild1.Options + [dgAutoSizeColumns];
    gridChild2.Options := gridChild2.Options + [dgAutoSizeColumns];
    gridChild3.Options := gridChild3.Options + [dgAutoSizeColumns];
    gridChild4.Options := gridChild4.Options + [dgAutoSizeColumns];
    gridChild5.Options := gridChild5.Options + [dgAutoSizeColumns];
    gridChild6.Options := gridChild6.Options + [dgAutoSizeColumns];
    gridChild7.Options := gridChild7.Options + [dgAutoSizeColumns];

    DBG.AutoAdjustColumns;
    gridChild1.AutoAdjustColumns;
    gridChild2.AutoAdjustColumns;
    gridChild3.AutoAdjustColumns;
    gridChild4.AutoAdjustColumns;
    gridChild5.AutoAdjustColumns;
    gridChild6.AutoAdjustColumns;
    gridChild7.AutoAdjustColumns;
  end
  else
  begin
    DBG.Options := DBG.Options - [dgAutoSizeColumns];
    gridChild1.Options := gridChild1.Options - [dgAutoSizeColumns];
    gridChild2.Options := gridChild2.Options - [dgAutoSizeColumns];
    gridChild3.Options := gridChild3.Options - [dgAutoSizeColumns];
    gridChild4.Options := gridChild4.Options - [dgAutoSizeColumns];
    gridChild5.Options := gridChild5.Options - [dgAutoSizeColumns];
    gridChild6.Options := gridChild6.Options - [dgAutoSizeColumns];
    gridChild7.Options := gridChild7.Options - [dgAutoSizeColumns];
  end;
end;

procedure TfrmCustomGrid.UpdateButtons(aDataSet: TDataSet);
var
  Cnt, MasterCnt: Integer;
begin
  case aDataSet.State of
    dsInactive:
    begin
      sbInsertRecord.Enabled := False;
      sbEditRecord.Enabled := False;
      sbDelRecord.Enabled := False;
      sbFirstRecord.Enabled := False;
      sbPriorRecord.Enabled := False;
      sbNextRecord.Enabled := False;
      sbLastRecord.Enabled := False;
      sbRecordHistory.Enabled := False;
      sbRecordVerifications.Enabled := False;
      sbShareRecords.Enabled := False;
      sbPrint.Enabled := False;
      sbMarkRecords.Enabled := False;

      sbShowQuickFilters.Enabled := False;
      sbShowImages.Enabled := False;
      sbShowAudio.Enabled := False;
      sbShowDocs.Enabled := False;
      sbShowSummary.Enabled := False;
      sbShowRecycle.Enabled := False;
      sbShowMap.Enabled := False;
      sbShowColumns.Enabled := False;

      sbCancelRecord.Visible := False;
      sbSaveRecord.Visible := False;

      sbRefreshRecords.Enabled := True;

      //navGrid.Enabled := False;
      //frmMain.navTabs.GetTabData((Self.Parent as TPage).PageIndex).TabModified := False;
      pSide.Enabled := False;
    end;
    dsBrowse:
    begin
      Cnt := NavigationRecordCount(aDataSet);
      sbInsertRecord.Enabled := not (TSQLQuery(aDataSet).ReadOnly) and CanInsertTable(FTableType);
      sbEditRecord.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FTableType);
      sbDelRecord.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanDeleteTable(FTableType);
      sbRecordHistory.Enabled := (Cnt > 0);
      sbRecordVerifications.Enabled := (Cnt > 0);
      sbShareRecords.Enabled := (Cnt > 0) and CanExportTable(FTableType);
      sbPrint.Enabled := (Cnt > 0) and CanPrintTable(FTableType);
      sbMarkRecords.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FTableType);

      sbFirstRecord.Enabled := (Cnt > 1) and (aDataSet.RecNo > 1);
      sbPriorRecord.Enabled := (Cnt > 1) and (aDataSet.RecNo > 1);
      sbNextRecord.Enabled := (Cnt > 1) and (aDataSet.RecNo < Cnt);
      sbLastRecord.Enabled := (Cnt > 1) and (aDataSet.RecNo < Cnt);

      sbShowQuickFilters.Enabled := True;
      sbShowImages.Enabled := True;
      sbShowAudio.Enabled := True;
      sbShowDocs.Enabled := True;
      sbShowSummary.Enabled := True;
      sbShowRecycle.Enabled := True;
      sbShowMap.Enabled := True;
      sbShowColumns.Enabled := True;

      sbRefreshRecords.Enabled := True;

      sbSaveRecord.Visible := False;
      sbCancelRecord.Visible := False;

      //navGrid.Enabled := True;
      if (Self.Parent is TPage) and (frmMain.navTabs.TabCount = frmMain.PGW.PageCount) then
        frmMain.navTabs.GetTabData((Self.Parent as TPage).PageIndex).TabModified := False;
      pSide.Enabled := True;
    end;
    dsEdit, dsInsert:
    begin
      sbInsertRecord.Enabled := False;
      sbEditRecord.Enabled := False;
      sbDelRecord.Enabled := False;
      sbFirstRecord.Enabled := False;
      sbPriorRecord.Enabled := False;
      sbNextRecord.Enabled := False;
      sbLastRecord.Enabled := False;
      sbRecordHistory.Enabled := False;
      sbRecordVerifications.Enabled := False;
      sbShareRecords.Enabled := False;
      sbPrint.Enabled := False;
      sbMarkRecords.Enabled := False;

      sbShowQuickFilters.Enabled := False;
      sbShowImages.Enabled := False;
      sbShowAudio.Enabled := False;
      sbShowDocs.Enabled := False;
      sbShowSummary.Enabled := False;
      sbShowRecycle.Enabled := False;
      sbShowMap.Enabled := False;
      sbShowColumns.Enabled := False;

      sbCancelRecord.Visible := True;
      sbSaveRecord.Visible := True;

      sbRefreshRecords.Enabled := False;

      //navGrid.Enabled := False;
      if (Self.Parent is TPage) and (frmMain.navTabs.TabCount = frmMain.PGW.PageCount) then
        frmMain.navTabs.GetTabData((Self.Parent as TPage).PageIndex).TabModified := True;
      pSide.Enabled := False;
      // The total may change when the record is saved
      FMasterTotal := -1;
    end;

  end;
  pmgRefresh.Enabled := sbRefreshRecords.Enabled;
  pmgInsert.Enabled := sbInsertRecord.Enabled;
  pmgEdit.Enabled := sbEditRecord.Enabled;
  pmgDel.Enabled := sbDelRecord.Enabled;
  pmgRecordHistory.Enabled := sbRecordHistory.Enabled;
  pmgRecordVerifications.Enabled := sbRecordVerifications.Enabled;
  sbInsertBatch.Enabled := sbInsertRecord.Enabled;
  sbQuickEntry.Enabled := sbInsertRecord.Enabled;
  //sbMoreOptions.Enabled := sbShareRecords.Enabled;

  sbClearFilters.Enabled := FSearch.QuickFilters.Count > 0;
  sbClearAllFilters.Enabled := sbClearFilters.Enabled;
  sbEmptyClearAll.Visible := (FSearch.QuickFilters.Count > 0) or (FSearchString <> EmptyStr);
  sbShareMapPoints.Enabled := sbShareRecords.Enabled;

  pmpReceiveBands.Enabled := sbRecordHistory.Enabled;
  pmpTransferBandsTo.Enabled := sbRecordHistory.Enabled;
  pmpBandHistory.Enabled := sbRecordHistory.Enabled;
  pmpBandsBalance.Enabled := sbRecordHistory.Enabled;
  pmpAddCountriesAndStates.Enabled := sbInsertRecord.Enabled;
  pmpAddMunicipalities.Enabled := sbInsertRecord.Enabled;

  // aDataSet is the master dataset at every call site.
  if aDataSet.State <> dsBrowse then
    Exit;

  if Cnt = High(Integer) then
  begin
    // Packet is full: the exact total comes from a count query, cached until the data changes
    if FMasterTotal >= 0 then
      MasterCnt := FMasterTotal
    else
    begin
      lblRecordStatus.Caption := rsLoadingRecords;
      TimerRecordUpdate.Enabled := False;
      TimerRecordUpdate.Enabled := True;
      Exit;
    end;
  end
  else
  begin
    MasterCnt := Cnt;
    FMasterTotal := Cnt;
  end;
  if MasterCnt = 1 then
    lblRecordStatus.Caption := Format(rsRecordsFound, [MasterCnt])
  else
  if MasterCnt > 1 then
    lblRecordStatus.Caption := Format(rsRecordsFoundPlural, [MasterCnt])
  else
    lblRecordStatus.Caption := rsNoRecordsFound;
end;

procedure TfrmCustomGrid.UpdateMasterCountLabel;
begin
  if (FMasterTotal >= 0) or not dsLink.DataSet.Active or (dsLink.DataSet.State <> dsBrowse) then
    Exit;

  try
    FMasterTotal := QueryRecordCount(TSQLQuery(dsLink.DataSet));
  except
    FMasterTotal := -1;
    Exit;
  end;

  if FMasterTotal = 1 then
    lblRecordStatus.Caption := Format(rsRecordsFound, [FMasterTotal])
  else
  if FMasterTotal > 1 then
    lblRecordStatus.Caption := Format(rsRecordsFoundPlural, [FMasterTotal])
  else
    lblRecordStatus.Caption := rsNoRecordsFound;
end;

procedure TfrmCustomGrid.UpdateChildBar;
begin
  if pChildsBar.Visible then
    case nbChilds.PageIndex of
      0: UpdateChildButtons(dsLink1.DataSet);
      1: UpdateChildButtons(dsLink2.DataSet);
      2: UpdateChildButtons(dsLink3.DataSet);
      3: UpdateChildButtons(dsLink4.DataSet);
      4: UpdateChildButtons(dsLink5.DataSet);
      5: UpdateChildButtons(dsLink6.DataSet);
      6: UpdateChildButtons(dsLink7.DataSet);
    end;
end;

procedure TfrmCustomGrid.UpdateChildButtons(aDataSet: TDataSet);
var
  Cnt, MasterCnt: Integer;
begin
  if isClosing then
    Exit;
  if not Assigned(aDataSet) then
    Exit;

  case aDataSet.State of
    dsInactive:
    begin
      sbAddChild.Enabled := False;
      sbEditChild.Enabled := False;
      sbDelChild.Enabled := False;
      sbFirstChild.Enabled := False;
      sbPriorChild.Enabled := False;
      sbNextChild.Enabled := False;
      sbLastChild.Enabled := False;
      sbChildHistory.Enabled := False;
      sbChildVerifications.Enabled := False;
      sbShareChild.Enabled := False;
      sbPrintChild.Enabled := False;
      sbRefreshChild.Enabled := True;
    end;
    dsBrowse:
    begin
      Cnt := NavigationRecordCount(aDataSet);
      MasterCnt := Ord(not dsLink.DataSet.IsEmpty);
      sbAddChild.Enabled := (MasterCnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanInsertTable(FChildTable);
      sbEditChild.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FChildTable);
      sbDelChild.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanDeleteTable(FChildTable);
      sbChildHistory.Enabled := (Cnt > 0);
      sbChildVerifications.Enabled := (Cnt > 0);
      sbShareChild.Enabled := (Cnt > 0) and CanExportTable(FChildTable);
      sbPrintChild.Enabled := (Cnt > 0) and CanPrintTable(FChildTable);
      sbRefreshChild.Enabled := True;
      sbFirstChild.Enabled := (Cnt > 1) and (aDataSet.RecNo > 1);
      sbPriorChild.Enabled := (Cnt > 1) and (aDataSet.RecNo > 1);
      sbNextChild.Enabled := (Cnt > 1) and (aDataSet.RecNo < Cnt);
      sbLastChild.Enabled := (Cnt > 1) and (aDataSet.RecNo < Cnt);
    end;
    dsEdit, dsInsert:
    begin
      sbAddChild.Enabled := False;
      sbEditChild.Enabled := False;
      sbDelChild.Enabled := False;
      sbFirstChild.Enabled := False;
      sbPriorChild.Enabled := False;
      sbNextChild.Enabled := False;
      sbLastChild.Enabled := False;
      sbChildHistory.Enabled := False;
      sbChildVerifications.Enabled := False;
      sbShareChild.Enabled := False;
      sbPrintChild.Enabled := False;
      sbRefreshChild.Enabled := False;
    end;
  end;
  sbQuickEntryChild.Enabled := sbAddChild.Enabled;
  eAddChild.Enabled := sbAddChild.Enabled;
  sbAddNetsBatch.Enabled := sbAddChild.Enabled;
  sbAddFeathersBatch.Enabled := sbAddChild.Enabled;
  pmcEdit.Enabled := sbEditChild.Enabled;
  pmcDel.Enabled := sbDelChild.Enabled;
  pmcRefresh.Enabled := sbRefreshChild.Enabled;
  pmcRecordHistory.Enabled := sbChildHistory.Enabled;
  pmcRecordVerifications.Enabled := sbChildVerifications.Enabled;

  //UpdateChildCount;
end;

procedure TfrmCustomGrid.UpdateChildCount(aPageIndex: Integer);
var
  PanelTab: TCustomPanelTab;
  i, Cnt, SelectedCount: Integer;
  DS: TDataSet;
begin
  if isClosing then
    Exit;

  if not dsLink.DataSet.Active then
  begin
    for PanelTab in panelTabs do
      PanelTab.UpdateCounter(0);

    Exit;
  end;

  if aPageIndex >= 0 then
  begin
    if (aPageIndex >= FModule.Submodules.Count) or
       (aPageIndex > High(FChildOpened)) or not FChildOpened[aPageIndex] then
      Exit;

    DS := FModule.Submodules[aPageIndex].DataSet;
    if DS.Active then
      Cnt := QueryRecordCount(TSQLQuery(DS))
    else
      Cnt := 0;
    panelTabs[aPageIndex].UpdateCounter(Cnt);
    if aPageIndex = nbChilds.PageIndex then
      UpdateChildStatus(Cnt);
    Exit;
  end;

  UpdateClosedChildCounts(True);

  SelectedCount := 0;
  if FModule.Submodules.Count > 0 then
  begin
    for i := 0 to FModule.Submodules.Count - 1 do
    begin
      if (i <= High(FChildOpened)) and FChildOpened[i] then
      begin
        DS := FModule.Submodules[i].DataSet;
        if DS.Active then
          Cnt := QueryRecordCount(TSQLQuery(DS))
        else
          Cnt := 0;
        panelTabs[i].UpdateCounter(Cnt);
        if i = nbChilds.PageIndex then
          SelectedCount := Cnt;
      end;
    end;
  end;

  if (nbChilds.PageIndex <= High(FChildOpened)) and FChildOpened[nbChilds.PageIndex] then
    UpdateChildStatus(SelectedCount);
end;

procedure TfrmCustomGrid.UpdateClosedChildCounts(aForce: Boolean);
var
  i, aMasterId: Integer;
  DS: TDataSet;
  AllCountsSucceeded: Boolean;
begin
  if isClosing or not Assigned(FModule) or not dsLink.DataSet.Active then
    Exit;

  aMasterId := dsLink.DataSet.FieldByName(GetPrimaryKey(FTableType)).AsInteger;
  // Counts of unopened tabs only depend on the master record
  if (not aForce) and (aMasterId = FClosedCountMasterId) then
    Exit;

  AllCountsSucceeded := True;
  for i := 0 to FModule.Submodules.Count - 1 do
  begin
    if (i > High(FChildOpened)) or FChildOpened[i] or (i >= panelTabs.Count) then
      Continue;

    DS := FModule.Submodules[i].DataSet;
    if not (Assigned(DS) and (DS is TSQLQuery)) or DS.Active then
      Continue;

    try
      panelTabs[i].UpdateCounter(QueryRecordCount(TSQLQuery(DS)));
    except
      on E: Exception do
      begin
        LogError(Format('Child count failed for %s: %s', [DS.Name, E.Message]));
        AllCountsSucceeded := False;
      end;
    end;
  end;

  if AllCountsSucceeded then
    FClosedCountMasterId := aMasterId;
end;

procedure TfrmCustomGrid.UpdateChildRightPanel;
var
  aProjectId, aRubricId: Integer;
  ProjectBalance, RubricBalance: Double;
begin
  ProjectBalance := 0;
  RubricBalance := 0;

  if FChildTable <> tbProjectBudgets then
    Exit;

  aProjectId := dsLink.DataSet.FieldByName(COL_PROJECT_ID).AsInteger;
  aRubricId := dsLink4.DataSet.FieldByName(COL_BUDGET_ID).AsInteger;

  ProjectBalance := GetProjectBalance(aProjectId);
  RubricBalance := GetRubricBalance(aRubricId);

  if FTableType = tbProjects then
  begin
    txtProjectBalance.Caption := Format('%s / %s', [FormatFloat(MASK_TWO_DECIMAL, ProjectBalance),
      FormatFloat(MASK_TWO_DECIMAL, GetProjectTotalBudget(aProjectId))]);
    if ProjectBalance < 0 then
    begin
      txtProjectBalance.Font.Color := ActiveTheme.System.CriticalFG;
    end
    else
      txtProjectBalance.Font.Color := clDefault;
    txtRubricBalance.Caption := Format('%s / %s', [FormatFloat(MASK_TWO_DECIMAL, RubricBalance),
      FormatFloat(MASK_TWO_DECIMAL, dsLink4.DataSet.FieldByName(COL_AMOUNT).AsFloat)]);
    if RubricBalance < 0 then
    begin
      txtRubricBalance.Font.Color := ActiveTheme.System.CriticalFG;
    end
    else
      txtRubricBalance.Font.Color := clDefault;
  end;
end;

procedure TfrmCustomGrid.UpdateChildStatus(aRecordCount: Integer);
begin
  if FChildTable = tbNone then
    Exit;

  if aRecordCount = 1 then
    lblChildStatus.Caption := Format(rsRecordsFound, [aRecordCount])
  else
  if aRecordCount > 1 then
    lblChildStatus.Caption := Format(rsRecordsFoundPlural, [aRecordCount])
  else
    lblChildStatus.Caption := rsNoRecordsFound;
end;

procedure TfrmCustomGrid.UpdateDocButtons(aDataSet: TDataSet);
begin
  if isClosing then
    Exit;

  case aDataSet.State of
    dsInactive:
    begin
      sbAddDoc.Enabled := False;
      sbDocInfo.Enabled := False;
      sbDelDoc.Enabled := False;
      sbOpenDoc.Enabled := False;

    end;
    dsBrowse:
    begin
      sbAddDoc.Enabled := (not dsLink.DataSet.IsEmpty) and not (TSQLQuery(aDataSet).ReadOnly) and CanInsertTable(FTableType);
      sbDocInfo.Enabled := (not aDataSet.IsEmpty) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FTableType);
      sbDelDoc.Enabled := (not aDataSet.IsEmpty) and not (TSQLQuery(aDataSet).ReadOnly) and CanDeleteTable(FTableType);
      sbOpenDoc.Enabled := (not aDataSet.IsEmpty);

    end;
    dsEdit, dsInsert:
    begin
      sbAddDoc.Enabled := False;
      sbDocInfo.Enabled := False;
      sbDelDoc.Enabled := False;
      sbOpenDoc.Enabled := False;

    end;
  end;

  pmdAddDoc.Enabled := sbAddDoc.Enabled;
  pmdDocInfo.Enabled := sbDocInfo.Enabled;
  pmdDelDoc.Enabled := sbDelDoc.Enabled;
  pmdOpenDoc.Enabled := sbOpenDoc.Enabled;
  pmdRefreshDocs.Enabled := sbAddDoc.Enabled;
end;

procedure TfrmCustomGrid.UpdateGridTitles(aGrid: TDBGrid; aSearch: TCustomSearch);
const
  ArrowAsc: Integer = 3;
  ArrowDesc: Integer = 4;
var
  i: Integer;
begin
  if aGrid.Columns.Count = 0 then
    Exit;

  for i := 0 to aGrid.Columns.Count - 1 do
    aGrid.Columns[i].Title.ImageIndex := -1;

  if aSearch.SortFields.Count = 0 then
    Exit;

  for i := 0 to aSearch.SortFields.Count - 1 do
  begin
    if aGrid.Columns.ColumnByFieldname(aSearch.SortFields[i].FieldName) = nil then
      Break;

    case aSearch.SortFields[i].Direction of
      sdAscending: aGrid.Columns.ColumnByFieldname(aSearch.SortFields[i].FieldName).Title.ImageIndex := ArrowAsc;
      sdDescending: aGrid.Columns.ColumnByFieldname(aSearch.SortFields[i].FieldName).Title.ImageIndex := ArrowDesc;
    end;
  end;
end;

procedure TfrmCustomGrid.UpdateImageButtons(aDataSet: TDataSet);
var
  Cnt, MasterCnt: Integer;
begin
  if isClosing then
    Exit;

  case aDataSet.State of
    dsInactive:
    begin
      sbAddImage.Enabled := False;
      sbImageInfo.Enabled := False;
      sbDelImage.Enabled := False;
      sbViewImage.Enabled := False;

    end;
    dsBrowse:
    begin
      Cnt := Ord(not aDataSet.IsEmpty);
      MasterCnt := Ord(not dsLink.DataSet.IsEmpty);
      sbAddImage.Enabled := (MasterCnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanInsertTable(FTableType);
      sbImageInfo.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FTableType);
      sbDelImage.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanDeleteTable(FTableType);
      sbViewImage.Enabled := (Cnt > 0);

    end;
    dsEdit, dsInsert:
    begin
      sbAddImage.Enabled := False;
      sbImageInfo.Enabled := False;
      sbDelImage.Enabled := False;
      sbViewImage.Enabled := False;

    end;
  end;

  pmiAddImage.Enabled := sbAddImage.Enabled;
  pmiImageInfo.Enabled := sbImageInfo.Enabled;
  pmiDelImage.Enabled := sbDelImage.Enabled;
  pmiViewImage.Enabled := sbViewImage.Enabled;
  pmiRefreshImages.Enabled := sbViewImage.Enabled;
end;

procedure TfrmCustomGrid.UpdateRecycleButtons(aDataset: TDataSet);
var
  Cnt: Integer;
begin
  case aDataset.State of
    dsInactive:
    begin
      sbRestoreRecord.Enabled := False;
      sbDelPermanently.Enabled := False;
    end;
    dsBrowse:
    begin
      Cnt := Ord(not aDataset.IsEmpty);
      sbRestoreRecord.Enabled := (Cnt > 0) and ActiveUser.HasPermission(PERM_RESTORE_RECORDS);
      sbDelPermanently.Enabled := (Cnt > 0) and CanDeleteTable(FTableType);
    end;
    dsEdit, dsInsert:
    begin
      sbRestoreRecord.Enabled := False;
      sbDelPermanently.Enabled := False;
    end;
  end;
end;

procedure TfrmCustomGrid.UpdateRowHeights;
begin
  DBG.DefaultRowHeight := xSettings.DefaultRowHeight;

  gridChild1.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridChild2.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridChild3.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridChild4.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridChild5.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridChild6.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridChild7.DefaultRowHeight := xSettings.DefaultRowHeight;

  gridRecord.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridAudios.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridDocs.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridSummary.DefaultRowHeight := xSettings.DefaultRowHeight;
  gridColumns.DefaultRowHeight := xSettings.DefaultRowHeight;
end;

procedure TfrmCustomGrid.UpdateVideoButtons(aDataSet: TDataSet);
var
  Cnt, MasterCnt: Integer;
begin
  if isClosing then
    Exit;

  case aDataSet.State of
    dsInactive:
    begin
      sbAddVideo.Enabled := False;
      sbVideoInfo.Enabled := False;
      sbDelVideo.Enabled := False;
      sbPlayVideo.Enabled := False;

    end;
    dsBrowse:
    begin
      Cnt := Ord(not aDataSet.IsEmpty);
      MasterCnt := Ord(not dsLink.DataSet.IsEmpty);
      sbAddVideo.Enabled := (MasterCnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanInsertTable(FTableType);
      sbVideoInfo.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanEditTable(FTableType);
      sbDelVideo.Enabled := (Cnt > 0) and not (TSQLQuery(aDataSet).ReadOnly) and CanDeleteTable(FTableType);
      sbPlayVideo.Enabled := (Cnt > 0);

    end;
    dsEdit, dsInsert:
    begin
      sbAddVideo.Enabled := False;
      sbVideoInfo.Enabled := False;
      sbDelVideo.Enabled := False;
      sbPlayVideo.Enabled := False;

    end;
  end;

  pmvAddVideo.Enabled := sbAddVideo.Enabled;
  pmvVideoInfo.Enabled := sbVideoInfo.Enabled;
  pmvDelVideo.Enabled := sbDelVideo.Enabled;
  pmvPlayVideo.Enabled := sbPlayVideo.Enabled;
  pmvRefreshVideos.Enabled := sbAddVideo.Enabled;
end;

function TfrmCustomGrid.ValidateMediaFile(const AFilePath: String): TModalResult;
var
  dlgTask: TTaskDialog;
  btnCustom: TTaskDialogBaseButtonItem;
  FullPath: String;
begin
  Result := mrNone;

  if (AFilePath = EmptyStr) then
    Exit;

  FullPath := ConcatPaths([xSettings.MediaStorageFolder, AFilePath]);
  if not FileExists(FullPath) then
  begin
    dlgTask := TTaskDialog.Create(nil);
    try
      dlgTask.Title := rsTitleFileNotFound;
      dlgTask.Caption := APP_NAME;
      dlgTask.Text := Format(rsPromptMediaFileNotFound, [FullPath]);
      dlgTask.MainIcon := tdiQuestion;
      dlgTask.Flags := dlgTask.Flags + [tfUseCommandLinks];
      dlgTask.CommonButtons := [];

      btnCustom := dlgTask.Buttons.Add;
      btnCustom.Caption := rsIgnoreAction;
      btnCustom.ModalResult := mrIgnore;

      btnCustom := dlgTask.Buttons.Add;
      btnCustom.Caption := rsDeleteRecordTitle;
      btnCustom.ModalResult := mrNo;

      if dlgTask.Execute then
        Result := dlgTask.ModalResult;
    finally
      dlgTask.Free;
    end;
  end;
end;

procedure TfrmCustomGrid.UpdateFilterPanels;
begin
  // Dynamic filters are built only when the filters panel is first opened
  if not FFiltersPanelOpened then
  begin
    FFiltersDirty := True;
    Exit;
  end;

  pQuickFiltersContent.DisableAlign;
  try
    // Band size
    pBandSizeFilter.Visible := (fufBandSize in FModule.FilterUiFlags);
    // Band status
    if (fufBandStatus in FModule.FilterUiFlags) then
    begin
      cbBandStatusFilter.Items.Clear;
      cbBandStatusFilter.Items.Add(rsCaptionAll);
      cbBandStatusFilter.Items.AddCommaText(rsBandStatusList);
      pBandStatusFilter.Visible := True;
    end;
    // Band type
    if (fufBandType in FModule.FilterUiFlags) then
    begin
      cbBandTypeFilter.Items.Clear;
      cbBandTypeFilter.Items.Add(rsCaptionAll);
      cbBandTypeFilter.Items.AddCommaText(rsBandTypeList);
      pBandTypeFilter.Visible := True;
    end;
    // Band source
    if (fufBandSource in FModule.FilterUiFlags) then
    begin
      cbBandSourceFilter.Items.Clear;
      cbBandSourceFilter.Items.CommaText := rsCaptionAll + ',"' + rsBandAcquiredFromSupplier + '","' +
        rsBandTransferBetweenBanders + '","' + rsBandLivingBirdBandedByOthers + '","' +
        rsBandDeadBirdBandedByOthers + '","' + rsBandFoundLoose + '"';
      pBandSourceFilter.Visible := True;
    end;
    // Band reported
    pReportedFilter.Visible := (fufBandReported in FModule.FilterUiFlags);
    // Person
    pPersonFilter.Visible := (fufPerson in FModule.FilterUiFlags);
    // Institution
    pInstitutionFilter.Visible := (fufInstitution in FModule.FilterUiFlags);
    // Project
    pProjectFilter.Visible := (fufProject in FModule.FilterUiFlags);

    // Taxon ranks
    if (fufTaxonRanks in FModule.FilterUiFlags) then
    begin
      pTaxonRanksFilters.Visible := True;
      LoadTaxaRanks(DMM.sqlCon, clbTaxonRanksFilter);
    end;
    // Synonyms
    pSynonymFilters.Visible := (fufSynonyms in FModule.FilterUiFlags);

    // Taxa
    if (fufTaxa in FModule.FilterUiFlags) then
    begin
      pTaxonFilters.Visible := True;
      LoadTaxaTreeData(FTableType, tvTaxaFilter, 0);
      pTaxonFilters.SendToBack;
    end;
    // Dates
    if (fufDates in FModule.FilterUiFlags) then
    begin
      pDatesFilters.Visible := True;
      LoadDateTreeData(FTableType, tvDateFilter);
    end;
    // Sites
    if (fufSites in FModule.FilterUiFlags) then
    begin
      pSiteFilters.Visible := True;
      LoadSiteTreeData(FTableType, tvSiteFilter, 4);
    end;
    // Capture type
    if (fufCaptureType in FModule.FilterUiFlags) then
    begin
      cbCaptureTypeFilter.Items.Clear;
      cbCaptureTypeFilter.Items.Add(rsCaptionAll);
      cbCaptureTypeFilter.Items.AddCommaText(rsCaptureTypeList);
      pCaptureTypeFilter.Visible := True;
    end;
    // Release status
    if (fufReleaseStatus in FModule.FilterUiFlags) then
    begin
      cbCaptureStatusFilter.Items.Clear;
      cbCaptureStatusFilter.Items.CommaText := rsCaptionAll + ',"' + rsStatusNormal + '","' + rsStatusInjured + '","' +
        rsStatusWingSprain + '","' + rsStatusStressed + '","' + rsStatusDead + '"';
      pCaptureStatusFilter.Visible := True;
    end;
    // Aging specs
    if (fufAgingSpecs in FModule.FilterUiFlags) then
    begin
      cbAgeFilter.Items.Clear;
      cbAgeFilter.Items.CommaText := rsCaptionAll + ',' + rsAgeUnknown + ',' + rsAgeAdult + ',' + rsAgeJuvenile + ',' +
        rsAgeFledgling + ',' + rsAgeNestling + ',"' + rsAgeFirstYear + '","' + rsAgeSecondYear + '","' +
        rsAgeThirdYear + '","' + rsAgeFourthYear + '","' + rsAgeFifthYear + '"';
      pAgingFilters.Visible := True;
    end;
    // Sexing specs
    if (fufSexingSpecs in FModule.FilterUiFlags) then
    begin
      cbSexFilter.Items.Clear;
      cbSexFilter.Items.CommaText := rsCaptionAll + ',' + rsSexMale + ',' + rsSexFemale + ',' + rsSexUnknown;
      pSexingFilters.Visible := True;
    end;
    // Fat
    pFatFilter.Visible := (fufFat in FModule.FilterUiFlags);
    // Molt specs
    pMoltingFilters.Visible := (fufMoltSpecs in FModule.FilterUiFlags);
    // Time interval
    pTimeFilters.Visible := (fufTimeInterval in FModule.FilterUiFlags);
    // Survey
    pSurveyFilter.Visible := (fufSurvey in FModule.FilterUiFlags);
    // Method
    pMethodFilter.Visible := (fufMethod in FModule.FilterUiFlags);
    // Individual
    pIndividualFilter.Visible := (fufIndividual in FModule.FilterUiFlags);
    // Sampling plot
    pSamplingPlotFilter.Visible := (fufSamplingPlot in FModule.FilterUiFlags);
    // Needs review
    pNeedsReviewFilter.Visible := (fufNeedsReview in FModule.FilterUiFlags);
    // Escaped
    pEscapedFilter.Visible := (fufEscaped in FModule.FilterUiFlags);
    // Philornis presence
    pPhilornisFilter.Visible := (fufPhilornisPresence in FModule.FilterUiFlags);
    // Band replaced
    pReplacedBandFilter.Visible := (fufBandReplaced in FModule.FilterUiFlags);

    // Egg specs
    if (fufEggSpecs in FModule.FilterUiFlags) then
    begin
      cbEggShapeFilter.Items.Clear;
      cbEggShapeFilter.Items.CommaText := rsCaptionAll + ',' + rsEggSpherical + ',' + rsEggElliptical + ',' + rsEggOval + ',' +
        rsEggPyriform + ',' + rsEggConical + ',' + rsEggBiconical + ',' + rsEggCylindrical + ',' +
        rsEggLongitudinal + ',' + rsEggUnknown;
      cbEggPatternFilter.Items.Clear;
      cbEggPatternFilter.Items.CommaText := rsCaptionAll + ',"' + rsEggSpots + '","' + rsEggBlotches + '","' +
        rsEggSquiggles + '","' + rsEggStreaks + '","' + rsEggScrawls + '","' + rsEggSpotsSquiggles + '","' +
        rsEggBlotchesSquiggles + '","' + rsEggUnknown + '"';
      cbEggTextureFilter.Items.Clear;
      cbEggTextureFilter.Items.CommaText := rsCaptionAll + ',' + rsEggChalky + ',' + rsEggShiny + ',' + rsEggGlossy + ',' +
        rsEggPitted + ',' + rsEggUnknown;
      pEggTraitsFilters.Visible := True;
    end;
    // Nest
    pNestFilter.Visible := (fufNest in FModule.FilterUiFlags);
    // Egg hatched
    pHatchedFilter.Visible := (fufEggHatched in FModule.FilterUiFlags);

    // Site rank
    if (fufSiteRank in FModule.FilterUiFlags) then
    begin
      cbSiteRankFilter.Items.Clear;
      cbSiteRankFilter.Items.Add(rsCaptionAll);
      cbSiteRankFilter.Items.Add(rsCaptionCountry);
      cbSiteRankFilter.Items.Add(rsCaptionState);
      cbSiteRankFilter.Items.Add(rsCaptionRegion);
      cbSiteRankFilter.Items.Add(rsCaptionMunicipality);
      cbSiteRankFilter.Items.Add(rsCaptionDistrict);
      cbSiteRankFilter.Items.Add(rsCaptionLocality);
      pSiteRankFilter.Visible := True;
    end;

    // Age
    if (fufAge in FModule.FilterUiFlags) then
    begin
      pSkullOssificationFilter.Visible := False;
      pHowAgedFilter.Visible := False;
      pAgeFilter.Rounding.RoundOptions := [];
      cbAgeFilter.Items.Clear;
      cbAgeFilter.Items.CommaText := rsCaptionAll + ',' + rsAgeUnknown + ',' + rsAgeAdult + ',' + rsAgeJuvenile + ',' +
        rsAgeFledgling + ',' + rsAgeNestling + ',"' + rsAgeFirstYear + '","' + rsAgeSecondYear + '","' +
        rsAgeThirdYear + '","' + rsAgeFourthYear + '","' + rsAgeFifthYear + '"';
      pAgingFilters.Visible := True;
    end;
    // Sex
    if (fufSex in FModule.FilterUiFlags) then
    begin
      pCloacalProtuberanceFilter.Visible := False;
      pBroodPatchFilter.Visible := False;
      pHowSexedFilter.Visible := False;
      pSexFilter.Rounding.RoundOptions := [];
      cbSexFilter.Items.Clear;
      cbSexFilter.Items.CommaText := rsCaptionAll + ',' + rsSexMale + ',' + rsSexFemale + ',' + rsSexUnknown;
      pSexingFilters.Visible := True;
    end;

    // Category
    if (fufCategory in FModule.FilterUiFlags) then
    begin
      cbCategoryFilter.Items.Clear;
      cbCategoryFilter.Items.Add(rsCaptionAll);
      LoadMethodCategories(cbCategoryFilter.Items);
      pCategoryFilter.Visible := True;
    end;

    // Nest fate
    if (fufNestFate in FModule.FilterUiFlags) then
    begin
      cbNestFateFilter.Items.Clear;
      cbNestFateFilter.Items.CommaText := rsCaptionAll + ',"' + rsNestLost + '","' + rsNestSuccess + '","' +
        rsNestUnknown + '"';
      pNestFateFilter.Visible := True;
    end;
    // Support type
    if (fufSupportType in FModule.FilterUiFlags) then
    begin
      cbNestSupportFilter.Items.Clear;
      cbNestSupportFilter.Items.CommaText := rsCaptionAll + ',"' + rsSupportGround + '","' +
        rsSupportHerbBush + '","' + rsSupportBranchFork + '","' + rsSupportLeaves + '","' +
        rsSupportLedge + '","' + rsSupportRockCliff + '","' + rsSupportRavine + '","' + rsSupportNestBox + '","' +
        rsSupportAnthropic + '","' + rsSupportOther + '"';
      pNestSupportFilter.Visible := True;
    end;
    // Support plant
    pPlantFilter.Visible := (fufSupportPlant in FModule.FilterUiFlags);

    // Nest status
    if (fufNestStatus in FModule.FilterUiFlags) then
    begin
      cbNestStatusFilter.Items.Clear;
      cbNestStatusFilter.Items.CommaText := rsCaptionAll + ',' + rsNestActive + ',' + rsNestInactive + ',' + rsNestUnknown;
      pNestStatusFilter.Visible := True;
    end;
    // Nest stage
    if (fufNestStage in FModule.FilterUiFlags) then
    begin
      cbNestStageFilter.Items.CommaText := rsCaptionAll + ',' + rsNestBuilding + ',' + rsNestLaying + ',' +
        rsNestIncubating + ',' + rsNestHatching + ',' + rsNestNestling + ',' + rsNestInactive + ',' +
        rsNestUnknown;
      pNestStageFilter.Visible := True;
    end;
    // Nidoparasite presence
    pNidoparasiteFilter.Visible := (fufNidoparasitePresence in FModule.FilterUiFlags);

    // Permit type
    if (fufPermitType in FModule.FilterUiFlags) then
    begin
      cbPermitTypeFilter.Items.Clear;
      cbPermitTypeFilter.Items.CommaText := rsCaptionAll + ',"' + rsPermitBanding + '","' + rsPermitCollection + '","' +
        rsPermitResearch + '","' + rsPermitEntry + '","' + rsPermitTransport + '","' + rsPermitOther + '"';
      pPermitTypeFilter.Visible := True;
    end;

    // Detection mode
    if (fufDetectionModes in FModule.FilterUiFlags) then
    begin
      pDetectionChips.Color := pDetectionFilters.Background.Color;
      pDetectionChips.BeginUpdate;
      try
        pDetectionChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
        pDetectionChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
        pDetectionChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
        pDetectionChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
        pDetectionChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
        pDetectionChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
        with pDetectionChips do
        begin
          AddChip(rsDetectionVisual, 'visual');
          AddChip(rsDetectionSong, 'song');
          AddChip(rsDetectionCall, 'call');
          AddChip(rsDetectionWingFlapping, 'wing_flapping');
          AddChip(rsDetectionDrumming, 'drumming');
          AddChip(rsDetectionCapture, 'capture');
          AddChip(rsDetectionRemote, 'remote');
          AddChip(rsDetectionTrack, 'track');
          AddChip(rsDetectionOther, 'other');
        end;
      finally
        pDetectionChips.EndUpdate;
      end;
      pDetectionChips.AutoSize := True;
      pDetectionFilters.Visible := True;
    end;
    // Evidences
    if (fufEvidences in FModule.FilterUiFlags) then
    begin
      pEvidenceChips.Color := pEvidenceFilters.Background.Color;
      pEvidenceChips.BeginUpdate;
      try
        pEvidenceChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
        pEvidenceChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
        pEvidenceChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
        pEvidenceChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
        pEvidenceChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
        pEvidenceChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
        with pEvidenceChips do
        begin
          AddChip(rsEvidencePhoto, 'photo');
          AddChip(rsEvidenceAudio, 'audio');
          AddChip(rsEvidenceVideo, 'video');
          AddChip(rsEvidenceCapture, 'capture');
          AddChip(rsEvidenceSample, 'sample');
          AddChip(rsEvidenceOther, 'other');
        end;
      finally
        pEvidenceChips.EndUpdate;
      end;
      pEvidenceChips.AutoSize := True;
      pEvidenceFilters.Visible := True;
    end;
    // Habitats
    if (fufHabitats in FModule.FilterUiFlags) then
    begin
      pHabitatChips.Color := pHabitatFilters.Background.Color;
      pHabitatChips.BeginUpdate;
      try
        pHabitatChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
        pHabitatChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
        pHabitatChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
        pHabitatChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
        pHabitatChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
        pHabitatChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
        with pHabitatChips do
        begin
          AddChip(rsHabitatForest, 'forest');
          AddChip(rsHabitatWoods, 'woods');
          AddChip(rsHabitatSavanna, 'savanna');
          AddChip(rsHabitatShrubs, 'shrubs');
          AddChip(rsHabitatGrassland, 'grassland');
          AddChip(rsHabitatWetland, 'wetland');
          AddChip(rsHabitatCoastal, 'coastal');
          AddChip(rsHabitatMarine, 'marine');
          AddChip(rsHabitatMangrove, 'mangrove');
          AddChip(rsHabitatFreshwater, 'freshwater');
          AddChip(rsHabitatCropland, 'cropland');
          AddChip(rsHabitatUrban, 'urban');
          AddChip(rsHabitatRocky, 'rocky');
          AddChip(rsHabitatDesert, 'desert');
          AddChip(rsHabitatOther, 'other');
        end;
      finally
        pHabitatChips.EndUpdate;
      end;
      pHabitatChips.AutoSize := True;
      pHabitatFilters.Visible := True;
    end;
    // Activities
    if (fufActivities in FModule.FilterUiFlags) then
    begin
      pActivityChips.Color := pActivityFilters.Background.Color;
      pActivityChips.BeginUpdate;
      try
        pActivityChips.SingleChipColorDark := ActiveTheme.Brand.JacarandaDeep;
        pActivityChips.SingleChipColorLight := ActiveTheme.Brand.JacarandaContainer;
        pActivityChips.SelectedBorderDark := ActiveTheme.Brand.JacarandaContainer;
        pActivityChips.SelectedBorderLight := ActiveTheme.Brand.JacarandaDeep;
        pActivityChips.SingleTextColorDark := ActiveTheme.Brand.JacarandaContainer;
        pActivityChips.SingleTextColorLight := ActiveTheme.Brand.JacarandaDeep;
        with pActivityChips do
        begin
          AddChip(rsActivityResting, 'resting');
          AddChip(rsActivityFeeding, 'feeding');
          AddChip(rsActivityPreening, 'preening');
          AddChip(rsActivityFlying, 'flying');
          AddChip(rsActivityWalking, 'walking');
          AddChip(rsActivitySwimming, 'swimming');
          AddChip(rsActivityVocalizing, 'vocalizing');
          AddChip(rsActivitySocial, 'social');
          AddChip(rsActivityCourtship, 'courtship');
          AddChip(rsActivityNestBuilding, 'nesting');
          AddChip(rsActivityIncubationBroodCare, 'brooding');
          AddChip(rsActivityTerritorial, 'territorial');
          AddChip(rsActivityVigilance, 'vigilance');
          AddChip(rsActivityPredatorAvoidance, 'predator');
          AddChip(rsActivityOther, 'other');
        end;
      finally
        pActivityChips.EndUpdate;
      end;
      pActivityChips.AutoSize := True;
      pActivityFilters.Visible := True;
    end;

    // Is in eBird
    pRecordInEbirdFilter.Visible := (fufIsOnEbird in FModule.FilterUiFlags);
    // Out of sample
    pOutOfSampleFilter.Visible := (fufOutOfSample in FModule.FilterUiFlags);
    // Is doubtful
    pIsDoubtfulFilter.Visible := (fufIsDoubtful in FModule.FilterUiFlags);

    // Sample type
    if (fufSampleType in FModule.FilterUiFlags) then
    begin
      cbMaterialFilter.Items.Clear;
      cbMaterialFilter.Items.Add(rsCaptionAll);
      cbMaterialFilter.Items.Add(rsSpecimenCarcassWhole);
      cbMaterialFilter.Items.Add(rsSpecimenCarcassPartial);
      cbMaterialFilter.Items.Add(rsSpecimenNest);
      cbMaterialFilter.Items.Add(rsSpecimenBones);
      cbMaterialFilter.Items.Add(rsSpecimenEgg);
      cbMaterialFilter.Items.Add(rsSpecimenParasites);
      cbMaterialFilter.Items.Add(rsSpecimenFeathers);
      cbMaterialFilter.Items.Add(rsSpecimenBlood);
      cbMaterialFilter.Items.Add(rsSpecimenClaw);
      cbMaterialFilter.Items.Add(rsSpecimenSwab);
      cbMaterialFilter.Items.Add(rsSpecimenTissues);
      cbMaterialFilter.Items.Add(rsSpecimenFeces);
      cbMaterialFilter.Items.Add(rsSpecimenRegurgite);
      pMaterialFilter.Visible := True;
    end;
    // Egg
    pEggFilter.Visible := (fufEgg in FModule.FilterUiFlags);

    // Expedition
    pExpeditionFilter.Visible := (fufExpedition in FModule.FilterUiFlags);

    pTaxonomiesFilters.Visible := (fufTaxonomies in FModule.FilterUiFlags);
    pExtinctFilter.Visible := (fufIsExtinct in FModule.FilterUiFlags);
  finally
    pQuickFiltersContent.EnableAlign;
  end;
end;

end.
