{ Xolmis New Feathers Batch dialog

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

unit ubatch_feathers;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, Character, Graphics, Dialogs, ExtCtrls, Menus, LazDark,
  ModernPanel, ModernBitButton, ModernPopupMenu, ModernLabel, ModernNumberBox, ModernEditButton,
  ModernDateEdit, ModernTimeEdit, ModernComboBox, DateUtils;

type

  { TbatchFeathers }

  TbatchFeathers = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbSource: TModernComboBox;
    cbSymmetry: TModernComboBox;
    eCapture: TModernEditButton;
    eDate: TModernDateEdit;
    eIndividual: TModernEditButton;
    eLocality: TModernEditButton;
    eObserver: TModernEditButton;
    eP1: TModernNumberBox;
    eP10: TModernNumberBox;
    eP2: TModernNumberBox;
    eP3: TModernNumberBox;
    eP4: TModernNumberBox;
    eP5: TModernNumberBox;
    eP6: TModernNumberBox;
    eP7: TModernNumberBox;
    eP8: TModernNumberBox;
    eP9: TModernNumberBox;
    eR1: TModernNumberBox;
    eR2: TModernNumberBox;
    eR3: TModernNumberBox;
    eR4: TModernNumberBox;
    eR5: TModernNumberBox;
    eR6: TModernNumberBox;
    eS1: TModernNumberBox;
    eS2: TModernNumberBox;
    eS3: TModernNumberBox;
    eS4: TModernNumberBox;
    eS5: TModernNumberBox;
    eS6: TModernNumberBox;
    eS7: TModernNumberBox;
    eS8: TModernNumberBox;
    eS9: TModernNumberBox;
    eSighting: TModernEditButton;
    eTaxon: TModernEditButton;
    eTime: TModernTimeEdit;
    lblCapture: TModernLabel;
    lblIndividual: TModernLabel;
    lblLocality: TModernLabel;
    lblObserver: TModernLabel;
    lblP1: TModernLabel;
    lblP10: TModernLabel;
    lblP2: TModernLabel;
    lblP3: TModernLabel;
    lblP4: TModernLabel;
    lblP5: TModernLabel;
    lblP6: TModernLabel;
    lblP7: TModernLabel;
    lblP8: TModernLabel;
    lblP9: TModernLabel;
    lblR1: TModernLabel;
    lblR10: TModernLabel;
    lblR2: TModernLabel;
    lblR3: TModernLabel;
    lblR4: TModernLabel;
    lblR5: TModernLabel;
    lblR6: TModernLabel;
    lblR7: TModernLabel;
    lblR8: TModernLabel;
    lblR9: TModernLabel;
    lblS1: TModernLabel;
    lblS10: TModernLabel;
    lblS2: TModernLabel;
    lblS3: TModernLabel;
    lblS4: TModernLabel;
    lblS5: TModernLabel;
    lblS6: TModernLabel;
    lblS7: TModernLabel;
    lblS8: TModernLabel;
    lblS9: TModernLabel;
    lblSampleDate: TModernLabel;
    lblSampleTime: TModernLabel;
    lblSighting: TModernLabel;
    lblSource: TModernLabel;
    lblSymmetry: TModernLabel;
    lblTaxon: TModernLabel;
    lblTitlePrimaries: TModernLabel;
    lblTitleRectrices: TModernLabel;
    lblTitleSecondaries: TModernLabel;
    pBottom: TModernPanel;
    pClient: TPanel;
    pDateTime: TPanel;
    pLocality: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewCapture: TMenuItem;
    pmnNewIndividual: TMenuItem;
    pmnNewLocality: TMenuItem;
    pmnNewObserver: TMenuItem;
    pmnNewSighting: TMenuItem;
    pObserver: TPanel;
    pPrimaries: TPanel;
    pRectrices: TPanel;
    pSecondaries: TPanel;
    pSourceSymmetry: TPanel;
    pTaxon: TPanel;
    pIndividual: TPanel;
    pSighting: TPanel;
    pCapture: TPanel;
    pTitlePrimaries: TPanel;
    pTitleRectrices: TPanel;
    pTitleSecondaries: TPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    ScrollBox1: TScrollBox;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eCaptureButtonClick(Sender: TObject);
    procedure eCaptureKeyPress(Sender: TObject; var Key: char);
    procedure eDateChange(Sender: TObject);
    procedure eDateKeyPress(Sender: TObject; var Key: char);
    procedure eIndividualButtonClick(Sender: TObject);
    procedure eIndividualKeyPress(Sender: TObject; var Key: char);
    procedure eLocalityButtonClick(Sender: TObject);
    procedure eLocalityKeyPress(Sender: TObject; var Key: char);
    procedure eObserverButtonClick(Sender: TObject);
    procedure eObserverKeyPress(Sender: TObject; var Key: char);
    procedure eSightingButtonClick(Sender: TObject);
    procedure eSightingKeyPress(Sender: TObject; var Key: char);
    procedure eTaxonButtonClick(Sender: TObject);
    procedure eTaxonKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewCaptureClick(Sender: TObject);
    procedure pmnNewIndividualClick(Sender: TObject);
    procedure pmnNewLocalityClick(Sender: TObject);
    procedure pmnNewObserverClick(Sender: TObject);
    procedure pmnNewSightingClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FCaptureId, FSightingId, FIndividualId: Integer;
    FTaxonId, FLocalityId, FObserverId: Integer;
    procedure AddFeathersBatch;
    published
    procedure ApplyDarkMode;
    private
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
  public
    property CaptureId: Integer read FCaptureId write FCaptureId;
    property SightingId: Integer read FSightingId write FSightingId;
    property IndividualId: Integer read FIndividualId write FIndividualId;
  end;

var
  batchFeathers: TbatchFeathers;

implementation

uses
  utils_locale, utils_global, utils_finddialogs, utils_dialogs, utils_editdialogs, utils_validations, utils_conversions,
  data_types, data_getvalue, data_columns, data_consts, models_record_types, models_birds, models_taxonomy,
  udlg_loading, udm_main, udm_grid;

{$R *.lfm}

{ TbatchFeathers }

procedure TbatchFeathers.AddFeathersBatch;
var
  FRepo: TFeatherRepository;
  FFeather: TFeather;
begin
  //dlgProgress := TdlgProgress.Create(nil);
  //dlgProgress.Text := rsProgressNewFeathersBatch;
  //dlgProgress.Max := 25;
  //dlgProgress.Show;

  dlgLoading.Show;
  dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, 0);
  dlgLoading.Max := 25;

  FRepo := TFeatherRepository.Create(DMM.sqlCon);
  FFeather := TFeather.Create();
  try
    FFeather.SampleDate := StrToDate(eDate.Text);
    if eTime.Text <> EmptyStr then
      FFeather.SampleTime := StrToTime(eTime.Text);
    FFeather.CaptureId := FCaptureId;
    FFeather.SightingId := FSightingId;
    FFeather.IndividualId := FIndividualId;
    FFeather.TaxonId := FTaxonId;
    FFeather.LocalityId := FLocalityId;
    FFeather.ObserverId := FObserverId;
    FFeather.SourceType := StrToFeatherSource(cbSource.Text);
    FFeather.Symmetrical := StrToSymmetry(cbSymmetry.Text);
    FFeather.BodySide := bsdRight;
    FFeather.FeatherAge := fageAdult;
    // Primaries
    FFeather.FeatherTrait := ftrPrimary;
    if eP1.Value > 0 then
    begin
      FFeather.FeatherNumber := 1;
      FFeather.PercentGrown := eP1.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP2.Value > 0 then
    begin
      FFeather.FeatherNumber := 2;
      FFeather.PercentGrown := eP2.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP3.Value > 0 then
    begin
      FFeather.FeatherNumber := 3;
      FFeather.PercentGrown := eP3.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP4.Value > 0 then
    begin
      FFeather.FeatherNumber := 4;
      FFeather.PercentGrown := eP4.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP5.Value > 0 then
    begin
      FFeather.FeatherNumber := 5;
      FFeather.PercentGrown := eP5.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP6.Value > 0 then
    begin
      FFeather.FeatherNumber := 6;
      FFeather.PercentGrown := eP6.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP7.Value > 0 then
    begin
      FFeather.FeatherNumber := 7;
      FFeather.PercentGrown := eP7.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP8.Value > 0 then
    begin
      FFeather.FeatherNumber := 8;
      FFeather.PercentGrown := eP8.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP9.Value > 0 then
    begin
      FFeather.FeatherNumber := 9;
      FFeather.PercentGrown := eP9.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eP10.Value > 0 then
    begin
      FFeather.FeatherNumber := 10;
      FFeather.PercentGrown := eP10.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    // Secondaries
    FFeather.FeatherTrait := ftrSecondary;
    if eS1.Value > 0 then
    begin
      FFeather.FeatherNumber := 1;
      FFeather.PercentGrown := eS1.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS2.Value > 0 then
    begin
      FFeather.FeatherNumber := 2;
      FFeather.PercentGrown := eS2.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS3.Value > 0 then
    begin
      FFeather.FeatherNumber := 3;
      FFeather.PercentGrown := eS3.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS4.Value > 0 then
    begin
      FFeather.FeatherNumber := 4;
      FFeather.PercentGrown := eS4.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS5.Value > 0 then
    begin
      FFeather.FeatherNumber := 5;
      FFeather.PercentGrown := eS5.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS6.Value > 0 then
    begin
      FFeather.FeatherNumber := 6;
      FFeather.PercentGrown := eS6.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS7.Value > 0 then
    begin
      FFeather.FeatherNumber := 7;
      FFeather.PercentGrown := eS7.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS8.Value > 0 then
    begin
      FFeather.FeatherNumber := 8;
      FFeather.PercentGrown := eS8.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eS9.Value > 0 then
    begin
      FFeather.FeatherNumber := 9;
      FFeather.PercentGrown := eS9.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    // Rectrices
    FFeather.FeatherTrait := ftrRectrix;
    if eR1.Value > 0 then
    begin
      FFeather.FeatherNumber := 1;
      FFeather.PercentGrown := eR1.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eR2.Value > 0 then
    begin
      FFeather.FeatherNumber := 2;
      FFeather.PercentGrown := eR2.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eR3.Value > 0 then
    begin
      FFeather.FeatherNumber := 3;
      FFeather.PercentGrown := eR3.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eR4.Value > 0 then
    begin
      FFeather.FeatherNumber := 4;
      FFeather.PercentGrown := eR4.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eR5.Value > 0 then
    begin
      FFeather.FeatherNumber := 5;
      FFeather.PercentGrown := eR5.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    if eR6.Value > 0 then
    begin
      FFeather.FeatherNumber := 6;
      FFeather.PercentGrown := eR6.Value;
      FRepo.Insert(FFeather);
      FFeather.PercentGrown := 0;
    end;
    dlgLoading.UpdateProgress(rsProgressNewFeathersBatch, dlgLoading.Progress + 1);
    //dlgProgress.Position := dlgProgress.Position + 1;
    //dlgProgress.Close;
  finally
    FFeather.Free;
    FRepo.Free;
    dlgLoading.Hide;
    dlgLoading.Max := 100;
    //FreeAndNil(dlgProgress);
  end;
end;

procedure TbatchFeathers.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eCapture.Images := DMM.iEditsDark;
  eSighting.Images := DMM.iEditsDark;
  eIndividual.Images := DMM.iEditsDark;
  eTaxon.Images := DMM.iEditsDark;
  eLocality.Images := DMM.iEditsDark;
  eObserver.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TbatchFeathers.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_FEATHERS);
end;

procedure TbatchFeathers.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TbatchFeathers.eCaptureButtonClick(Sender: TObject);
begin
  if FindDlg(tbCaptures, eCapture, FCaptureId) then
  begin
    if pIndividual.Visible then
    begin
      FIndividualId := GetFieldValue(TBL_CAPTURES, COL_INDIVIDUAL_ID, COL_CAPTURE_ID, FCaptureId);
      if FIndividualId > 0 then
        eIndividual.Text := GetName(TBL_INDIVIDUALS, COL_FULL_NAME, COL_INDIVIDUAL_ID, FIndividualId);
    end;
    FTaxonId := GetFieldValue(TBL_CAPTURES, COL_TAXON_ID, COL_CAPTURE_ID, FCaptureId);
    eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
    FLocalityId := GetFieldValue(TBL_CAPTURES, COL_LOCALITY_ID, COL_CAPTURE_ID, FCaptureId);
    eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
    FObserverId := GetFieldValue(TBL_CAPTURES, COL_BANDER_ID, COL_CAPTURE_ID, FCaptureId);
    eObserver.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FObserverId);
  end;
end;

procedure TbatchFeathers.eCaptureKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    if FindDlg(tbCaptures, eCapture, FCaptureId, Key) then
    begin
      if pIndividual.Visible then
      begin
        FIndividualId := GetFieldValue(TBL_CAPTURES, COL_INDIVIDUAL_ID, COL_CAPTURE_ID, FCaptureId);
        if FIndividualId > 0 then
          eIndividual.Text := GetName(TBL_INDIVIDUALS, COL_FULL_NAME, COL_INDIVIDUAL_ID, FIndividualId);
      end;
      FTaxonId := GetFieldValue(TBL_CAPTURES, COL_TAXON_ID, COL_CAPTURE_ID, FCaptureId);
      eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
      FLocalityId := GetFieldValue(TBL_CAPTURES, COL_LOCALITY_ID, COL_CAPTURE_ID, FCaptureId);
      eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
      FObserverId := GetFieldValue(TBL_CAPTURES, COL_BANDER_ID, COL_CAPTURE_ID, FCaptureId);
      eObserver.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FObserverId);
    end;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FCaptureId := 0;
    eCapture.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.eDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TbatchFeathers.eDateKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // <ENTER/RETURN> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.eIndividualButtonClick(Sender: TObject);
begin
  if FindDlg(tbIndividuals, eIndividual, FIndividualId) then
  begin
    FTaxonId := GetFieldValue(TBL_INDIVIDUALS, COL_TAXON_ID, COL_INDIVIDUAL_ID, FIndividualId);
    eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
  end;
end;

procedure TbatchFeathers.eIndividualKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    if FindDlg(tbIndividuals, eIndividual, FIndividualId, Key) then
    begin
      FTaxonId := GetFieldValue(TBL_INDIVIDUALS, COL_TAXON_ID, COL_INDIVIDUAL_ID, FIndividualId);
      eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
    end;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FIndividualId := 0;
    eIndividual.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.eLocalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfAll], eLocality, FLocalityId);
end;

procedure TbatchFeathers.eLocalityKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindSiteDlg([gfAll], eLocality, FLocalityId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FLocalityId := 0;
    eLocality.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.eObserverButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eObserver, FObserverId);
end;

procedure TbatchFeathers.eObserverKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbPeople, eObserver, FObserverId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FObserverId := 0;
    eObserver.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.eSightingButtonClick(Sender: TObject);
begin
  if FindDlg(tbSightings, eSighting, FSightingId) then
  begin
    if pIndividual.Visible then
    begin
      FIndividualId := GetFieldValue(TBL_SIGHTINGS, COL_INDIVIDUAL_ID, COL_SIGHTING_ID, FSightingId);
      if FIndividualId > 0 then
        eIndividual.Text := GetName(TBL_INDIVIDUALS, COL_FULL_NAME, COL_INDIVIDUAL_ID, FIndividualId);
    end;
    FTaxonId := GetFieldValue(TBL_SIGHTINGS, COL_TAXON_ID, COL_SIGHTING_ID, FSightingId);
    eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
    FLocalityId := GetFieldValue(TBL_SIGHTINGS, COL_LOCALITY_ID, COL_SIGHTING_ID, FSightingId);
    eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
    FObserverId := GetFieldValue(TBL_SIGHTINGS, COL_OBSERVER_ID, COL_SIGHTING_ID, FSightingId);
    eObserver.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FObserverId);
  end;
end;

procedure TbatchFeathers.eSightingKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    if FindDlg(tbSightings, eSighting, FSightingId, Key) then
    begin
      if pIndividual.Visible then
      begin
        FIndividualId := GetFieldValue(TBL_SIGHTINGS, COL_INDIVIDUAL_ID, COL_SIGHTING_ID, FSightingId);
        if FIndividualId > 0 then
          eIndividual.Text := GetName(TBL_INDIVIDUALS, COL_FULL_NAME, COL_INDIVIDUAL_ID, FIndividualId);
      end;
      FTaxonId := GetFieldValue(TBL_SIGHTINGS, COL_TAXON_ID, COL_SIGHTING_ID, FSightingId);
      eTaxon.Text := GetName(TBL_ZOO_TAXA, COL_SCIENTIFIC_NAME, COL_TAXON_ID, FTaxonId);
      FLocalityId := GetFieldValue(TBL_SIGHTINGS, COL_LOCALITY_ID, COL_SIGHTING_ID, FSightingId);
      eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
      FObserverId := GetFieldValue(TBL_SIGHTINGS, COL_OBSERVER_ID, COL_SIGHTING_ID, FSightingId);
      eObserver.Text := GetName(TBL_PEOPLE, COL_FULL_NAME, COL_PERSON_ID, FObserverId);
    end;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FSightingId := 0;
    eSighting.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.eTaxonButtonClick(Sender: TObject);
begin
  FindTaxonDlg([tfAll], eTaxon, True, FTaxonId);
end;

procedure TbatchFeathers.eTaxonKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindTaxonDlg([tfAll], eTaxon, True, FTaxonId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FTaxonId := 0;
    eTaxon.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchFeathers.FormKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  { SAVE = Ctrl + S }
  if (ssCtrl in Shift) and (Key = Ord('S')) then
  begin
    Key := 0;
    if not (sbSave.Enabled) then
      Exit;

    sbSaveClick(nil);
  end;
end;

procedure TbatchFeathers.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TbatchFeathers.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  cbSource.Items.Clear;
  cbSource.Items.Add(rsFeatherUnknown);
  cbSource.Items.Add(rsFeatherCapture);
  cbSource.Items.Add(rsFeatherSighting);
  cbSource.Items.Add(rsFeatherPhoto);

  cbSymmetry.Items.Clear;
  cbSymmetry.Items.Add(rsFeatherUnknown);
  cbSymmetry.Items.Add(rsSymmetrical);
  cbSymmetry.Items.Add(rsAsymmetrical);

  pCapture.Visible := FCaptureId = 0;
  pSighting.Visible := FSightingId = 0;
  pIndividual.Visible := FIndividualId = 0;
end;

function TbatchFeathers.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eDate.Text <> EmptyStr) and
    (FTaxonId > 0) and
    (FLocalityId > 0) then
    Result := True;
end;

procedure TbatchFeathers.pmnNewCaptureClick(Sender: TObject);
begin
  EditCapture(DMG.qCaptures, 0, 0, True);
end;

procedure TbatchFeathers.pmnNewIndividualClick(Sender: TObject);
begin
  EditIndividual(DMG.qIndividuals, True);
end;

procedure TbatchFeathers.pmnNewLocalityClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TbatchFeathers.pmnNewObserverClick(Sender: TObject);
begin
  EditPerson(DMG.qPeople, True);
end;

procedure TbatchFeathers.pmnNewSightingClick(Sender: TObject);
begin
  EditSighting(DMG.qSightings, 0, 0, True);
end;

procedure TbatchFeathers.sbSaveClick(Sender: TObject);
begin
  if not ValidateFields then
    Exit;

  AddFeathersBatch;

  ModalResult := mrOk;
end;

function TbatchFeathers.ValidateFields: Boolean;
var
  Msgs: TStrings;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (eDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscDate]));
  if (FTaxonId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscTaxon]));
  if (FLocalityId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscLocality]));
  // Require at least one measurement
  if (eP1.Value = 0) and (eP2.Value = 0) and (eP3.Value = 0) and
    (eP4.Value = 0) and (eP5.Value = 0) and (eP6.Value = 0) and
    (eP7.Value = 0) and (eP8.Value = 0) and (eP9.Value = 0) and (eP10.Value = 0) and
    (eS1.Value = 0) and (eS2.Value = 0) and (eS3.Value = 0) and
    (eS4.Value = 0) and (eS5.Value = 0) and (eS6.Value = 0) and
    (eS7.Value = 0) and (eS8.Value = 0) and (eS9.Value = 0) and
    (eR1.Value = 0) and (eR2.Value = 0) and (eR3.Value = 0) and
    (eR4.Value = 0) and (eR5.Value = 0) and (eR6.Value = 0) then
    Msgs.Add(rsFillOneMeasurement);

  // Dates
  if eDate.Text <> EmptyStr then
    if ValidDate(eDate.Text, rsCaptionDate, Msgs) then
      IsFutureDate(StrToDate(eDate.Text), Today, rscDate, rsDateToday, Msgs);

  // Time
  if (eTime.Text <> EmptyStr) then
    ValidTime(eTime.Text, rscTime, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

