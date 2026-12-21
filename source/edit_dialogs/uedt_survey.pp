{ Xolmis Survey Editor dialog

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

unit uedt_survey;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Character, DB, SQLDB, Forms, Controls, Graphics, DateUtils, Dialogs, ExtCtrls, Menus, LazDark,
  StdCtrls, ModernPopupMenu, ModernBitButton, ModernPanel, ModernLabel, ModernEditButton,
  ModernDateEdit, ModernNumberBox, ModernTimeEdit, ModernComboBox, ModernEdit, ModernMemo,
  models_sampling;

type

  { TedtSurvey }

  TedtSurvey = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    cbCoordinatePrecision: TModernComboBox;
    eArea: TModernNumberBox;
    eDate: TModernDateEdit;
    eDistance: TModernNumberBox;
    eDuration: TModernNumberBox;
    eEndLatitude: TModernEditButton;
    eEndLongitude: TModernEditButton;
    eEndTime: TModernTimeEdit;
    eExpedition: TModernEditButton;
    eLatitude: TModernEditButton;
    eLocality: TModernEditButton;
    eLongitude: TModernEditButton;
    eMethod: TModernEditButton;
    eNetStation: TModernEditButton;
    eObserversTally: TModernNumberBox;
    eProject: TModernEditButton;
    eSampleId: TModernEdit;
    eStartTime: TModernTimeEdit;
    eTotalNets: TModernNumberBox;
    lblArea: TModernLabel;
    lblCoordinatesPrecision: TModernLabel;
    lblDistance: TModernLabel;
    lblDuration: TModernLabel;
    lblEndLatitude: TModernLabel;
    lblEndLongitude: TModernLabel;
    lblEndTime: TModernLabel;
    lblExpedition: TModernLabel;
    lblHabitat: TModernLabel;
    lblLocality: TModernLabel;
    lblMethod: TModernLabel;
    lblNetEffort: TModernLabel;
    lblNetRounds: TModernLabel;
    lblNetStation: TModernLabel;
    lblNetsTotal: TModernLabel;
    lblNotes: TModernLabel;
    lblObserversTally: TModernLabel;
    lblProject: TModernLabel;
    lblSampleId: TModernLabel;
    lblStartLatitude: TModernLabel;
    lblStartLongitude: TModernLabel;
    lblStartTime: TModernLabel;
    lblSurveyDate: TModernLabel;
    mHabitat: TModernMemo;
    mNetRounds: TModernMemo;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pCoordinatesPrecision: TPanel;
    pExpedition: TModernPanel;
    pmNew: TModernPopupMenu;
    pmnNewExpedition: TMenuItem;
    pmnNewLocality: TMenuItem;
    pmnNewMethod: TMenuItem;
    pmnNewMistnetStation: TMenuItem;
    pmnNewProject: TMenuItem;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    pClient: TPanel;
    pNotes: TPanel;
    pHabitat: TPanel;
    pNetRounds: TPanel;
    pStartEndDate: TPanel;
    pMethod: TPanel;
    pObserversSampleId: TPanel;
    pNetStation: TPanel;
    pDateDuration: TPanel;
    pStartCoordinate: TPanel;
    pEndCoordinate: TPanel;
    pAreaDistance: TPanel;
    pNetsTotalEffort: TPanel;
    pLocality: TPanel;
    pProject: TPanel;
    SBox: TScrollBox;
    txtNetEffort: TModernLabel;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eDateChange(Sender: TObject);
    procedure eDurationKeyPress(Sender: TObject; var Key: char);
    procedure eEndLongitudeButtonClick(Sender: TObject);
    procedure eExpeditionButtonClick(Sender: TObject);
    procedure eExpeditionKeyPress(Sender: TObject; var Key: char);
    procedure eLocalityButtonClick(Sender: TObject);
    procedure eLocalityKeyPress(Sender: TObject; var Key: char);
    procedure eLongitudeButtonClick(Sender: TObject);
    procedure eLongitudeKeyPress(Sender: TObject; var Key: char);
    procedure eMethodButtonClick(Sender: TObject);
    procedure eMethodKeyPress(Sender: TObject; var Key: char);
    procedure eNetStationButtonClick(Sender: TObject);
    procedure eNetStationKeyPress(Sender: TObject; var Key: char);
    procedure eProjectButtonClick(Sender: TObject);
    procedure eProjectKeyPress(Sender: TObject; var Key: char);
    procedure eStartTimeEditingDone(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewExpeditionClick(Sender: TObject);
    procedure pmnNewLocalityClick(Sender: TObject);
    procedure pmnNewMethodClick(Sender: TObject);
    procedure pmnNewMistnetStationClick(Sender: TObject);
    procedure pmnNewProjectClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FSurvey: TSurvey;
    FExpeditionId, FMethodId, FLocalityId, FSamplingPlotId, FProjectId: Integer;
    procedure SetSurvey(Value: TSurvey);
    procedure SetExpeditionId(Value: Integer);
    procedure GetRecord;
    procedure SetRecord;
    procedure GetFullName;
    procedure AutoCalcFields;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property Survey: TSurvey read FSurvey write SetSurvey;
    property ExpeditionId: Integer read FExpeditionId write SetExpeditionId;
  end;

var
  edtSurvey: TedtSurvey;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_gis, utils_validations, utils_themes,
  utils_fullnames, utils_editdialogs, utils_conversions,
  data_types, data_getvalue, data_consts, data_columns,
  models_record_types,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtSurvey }

procedure TedtSurvey.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eExpedition.Images := DMM.iEditsDark;
  eDate.Images := DMM.iEditsDark;
  eStartTime.Images := DMM.iEditsDark;
  eEndTime.Images := DMM.iEditsDark;
  eMethod.Images := DMM.iEditsDark;
  eLocality.Images := DMM.iEditsDark;
  eNetStation.Images := DMM.iEditsDark;
  eProject.Images := DMM.iEditsDark;
  eLongitude.Images := DMM.iEditsDark;
  eLatitude.Images := DMM.iEditsDark;
  eEndLongitude.Images := DMM.iEditsDark;
  eEndLatitude.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtSurvey.AutoCalcFields;
var
  Qry: TSQLQuery;
begin
  if not FIsNew then
  begin
    Qry := TSQLQuery.Create(nil);
    with Qry, SQL do
    try
      SQLConnection := DMM.sqlCon;
      SQLTransaction := DMM.sqlTrans;

      Add('SELECT CAST(SUM(net_area * open_time_total) AS REAL)');
      Add('FROM nets_effort');
      Add('WHERE (survey_id = :survey_id) AND (active_status = 1)');
      ParamByName('survey_id').AsInteger := FSurvey.Id;
      Open;
      if (RecordCount > 0) and not (Fields[0].IsNull) then
        txtNetEffort.Caption := FloatToStr(Fields[0].AsFloat)
      else
        txtNetEffort.Caption := '0';
      Close;
    finally
      FreeAndNil(Qry);
    end;
  end else
    txtNetEffort.Caption := '0';
end;

procedure TedtSurvey.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_SURVEYS);
end;

procedure TedtSurvey.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtSurvey.ControlEnter(Sender: TObject);
var
  Ctrl: TControl;
  R: TRect;
begin
  if not (Sender is TControl) or not Assigned(SBox) then
    Exit;

  Ctrl := TControl(Sender);

  R := Ctrl.ClientRect;
  R.TopLeft := SBox.ScreenToClient(Ctrl.ClientToScreen(R.TopLeft));
  R.BottomRight := SBox.ScreenToClient(Ctrl.ClientToScreen(R.BottomRight));

  if R.Bottom > SBox.ClientHeight then
    SBox.VertScrollBar.Position := SBox.VertScrollBar.Position + (R.Bottom - SBox.ClientHeight) + 12
  else
  if R.Top < 0 then
    SBox.VertScrollBar.Position := SBox.VertScrollBar.Position + R.Top - 8 - lblStartLongitude.Height;
end;

procedure TedtSurvey.eDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtSurvey.eDurationKeyPress(Sender: TObject; var Key: char);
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

procedure TedtSurvey.eEndLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eEndLongitude, eEndLatitude);
end;

procedure TedtSurvey.eExpeditionButtonClick(Sender: TObject);
begin
  FindDlg(tbExpeditions, eExpedition, FExpeditionId);
end;

procedure TedtSurvey.eExpeditionKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbExpeditions, eExpedition, FExpeditionId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FExpeditionId := 0;
    eExpedition.Text := EmptyStr;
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

procedure TedtSurvey.eLocalityButtonClick(Sender: TObject);
begin
  FindSiteDlg([gfAll], eLocality, FLocalityId);
  if FLocalityId > 0 then
    xSettings.LastLocalityId := FLocalityId;
end;

procedure TedtSurvey.eLocalityKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindSiteDlg([gfAll], eLocality, FLocalityId, Key);
    if FLocalityId > 0 then
      xSettings.LastLocalityId := FLocalityId;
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

procedure TedtSurvey.eLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eLongitude, eLatitude);
end;

procedure TedtSurvey.eLongitudeKeyPress(Sender: TObject; var Key: char);
const
  AllowedChars = ['0'..'9', ',', '.', '+', '-', #8, #13, #27];
var
  EditText: String;
  PosDecimal: Integer;
  DecimalValue: Extended;
begin
  FormKeyPress(Sender, Key);

  sbSave.Enabled := IsRequiredFilled;

  EditText := EmptyStr;
  PosDecimal := 0;
  DecimalValue := 0;

  if not (Key in AllowedChars) then
  begin
    Key := #0;
    Exit;
  end;

  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
    Exit;
  end;

  //if (Sender is TEdit) then
  //  EditText := TEdit(Sender).Text
  //else
  if (Sender is TModernEdit) then
    EditText := TModernEdit(Sender).Text
  else
  if (Sender is TModernEditButton) then
    EditText := TModernEditButton(Sender).Text;
  //else
  //if (Sender is TEditButton) then
  //  EditText := TEditButton(Sender).Text;
  PosDecimal := Pos(FormatSettings.DecimalSeparator, EditText);

  // Decimal separator
  if (Key in [',', '.']) then
  begin
    if (PosDecimal = 0) then
      Key := FormatSettings.DecimalSeparator
    else
      Key := #0;
    Exit;
  end;

  // Numeric signal
  if (Key in ['+', '-']) then
  begin
    if (Length(EditText) > 0) then
    begin
      if TryStrToFloat(EditText, DecimalValue) then
      begin
        if ((DecimalValue > 0) and (Key = '-')) or ((DecimalValue < 0) and (Key = '+')) then
          DecimalValue := DecimalValue * -1.0;
        EditText := FloatToStr(DecimalValue);

        //if (Sender is TEdit) then
        //begin
        //  TEdit(Sender).Text := EditText;
        //  TEdit(Sender).SelStart := Length(EditText);
        //end
        //else
        if (Sender is TModernEdit) then
        begin
          TModernEdit(Sender).Text := EditText;
          TModernEdit(Sender).SelStart := Length(EditText);
        end
        else
        if (Sender is TModernEditButton) then
        begin
          TModernEditButton(Sender).Text := EditText;
          TModernEditButton(Sender).SelStart := Length(EditText);
        //end
        //else
        //if (Sender is TEditButton) then
        //begin
        //  TEditButton(Sender).Text := EditText;
        //  TEditButton(Sender).SelStart := Length(EditText);
        end;
      end;
      Key := #0;
    end
    else
    begin
      if (Key = '+') then
        Key := #0;
    end;

    Exit;
  end;
end;

procedure TedtSurvey.eMethodButtonClick(Sender: TObject);
begin
  FindDlg(tbMethods, eMethod, FMethodId);
  if FMethodId > 0 then
    xSettings.LastMethodId := FMethodId;
end;

procedure TedtSurvey.eMethodKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbMethods, eMethod, FMethodId, Key);
    if FMethodId > 0 then
      xSettings.LastMethodId := FMethodId;
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FMethodId := 0;
    eMethod.Text := EmptyStr;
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

procedure TedtSurvey.eNetStationButtonClick(Sender: TObject);
begin
  FindDlg(tbSamplingPlots, eNetStation, FSamplingPlotId);
end;

procedure TedtSurvey.eNetStationKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbSamplingPlots, eNetStation, FSamplingPlotId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FSamplingPlotId := 0;
    eNetStation.Text := EmptyStr;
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

procedure TedtSurvey.eProjectButtonClick(Sender: TObject);
begin
  FindDlg(tbProjects, eProject, FProjectId);
end;

procedure TedtSurvey.eProjectKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbProjects, eProject, FProjectId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FProjectId := 0;
    eProject.Text := EmptyStr;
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

procedure TedtSurvey.eStartTimeEditingDone(Sender: TObject);
var
  st1, et1: TDateTime;
begin
  // Recalculate duration
  if (eStartTime.Text <> EmptyStr) and (eEndTime.Text <> EmptyStr) and (Sender <> eDuration) then
    if (TryStrToTime(eStartTime.Text, st1)) and (TryStrToTime(eEndTime.Text, et1)) then
      eDuration.Value := MinutesBetween(st1, et1);

  // Recalculate end time
  if (eDuration.Value > 0) and (eStartTime.Text <> EmptyStr) and (Sender <> eEndTime) then
    if (TryStrToTime(eStartTime.Text, st1)) then
      eEndTime.Text := FormatDateTime('hh:nn', IncMinute(st1, eDuration.ValueAsInteger));

  // Recalculate start time
  if (eDuration.Value > 0) and (eEndTime.Text <> EmptyStr) and (Sender <> eStartTime) then
    if (TryStrToTime(eEndTime.Text, et1)) then
      eStartTime.Text := FormatDateTime('hh:nn', IncMinute(et1, (eDuration.ValueAsInteger * -1)));
end;

procedure TedtSurvey.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  { SAVE = Ctrl + S }
  if (ssCtrl in Shift) and (Key = Ord('S')) then
  begin
    Key := 0;
    //if not (dsLink.State in [dsInsert, dsEdit]) then
    if not (sbSave.Enabled) then
      Exit;

    sbSaveClick(nil);
  end;
end;

procedure TedtSurvey.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtSurvey.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  pExpedition.Visible := FExpeditionId = 0;
  pmnNewExpedition.Visible := FExpeditionId = 0;

  with cbCoordinatePrecision.Items do
  begin
    Add(rsExactCoordinate);
    Add(rsApproximatedCoordinate);
    Add(rsReferenceCoordinate);
  end;

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionSurvey)]);
    eDate.Text := DateToStr(Today);
    AutoCalcFields;

    if (FSurvey.LocalityId = 0) and (xSettings.RememberCollectionInfo) then
    begin
      FSurvey.LocalityId := xSettings.LastLocalityId;
      FLocalityId := FSurvey.LocalityId;
      eLocality.Text := GetName(TBL_GAZETTEER, COL_FULL_NAME, COL_SITE_ID, FLocalityId);
    end;
    if (FSurvey.MethodId = 0) and (xSettings.RememberCollectionInfo) then
    begin
      FSurvey.MethodId := xSettings.LastMethodId;
      FMethodId := FSurvey.MethodId;
      eMethod.Text := GetName(TBL_METHODS, COL_METHOD_NAME, COL_METHOD_ID, FMethodId);
    end;
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionSurvey)]);
    GetRecord;
    AutoCalcFields;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtSurvey.GetFullName;
begin
  FSurvey.FullName := GetSurveyFullname(FSurvey.SurveyDate, FLocalityId, FMethodId, FSamplingPlotId, FSurvey.SampleId);
end;

procedure TedtSurvey.GetRecord;
begin
  FExpeditionId := FSurvey.ExpeditionId;
  eExpedition.Text := GetName(TBL_EXPEDITIONS, COL_EXPEDITION_NAME, COL_EXPEDITION_ID, FExpeditionId);
  if not DateIsNull(FSurvey.SurveyDate) then
    eDate.Text := DateToStr(FSurvey.SurveyDate);
  eDuration.Value := FSurvey.Duration;
  if (FSurvey.StartTime <> NullTime) then
    eStartTime.Text := FormatDateTime('hh:nn', FSurvey.StartTime);
  if (FSurvey.EndTime <> NullTime) then
    eEndTime.Text := FormatDateTime('hh:nn', FSurvey.EndTime);
  FMethodId := FSurvey.MethodId;
  eMethod.Text := GetName(TBL_METHODS, COL_METHOD_NAME, COL_METHOD_ID, FMethodId);
  FLocalityId := FSurvey.LocalityId;
  eLocality.Text := GetName(TBL_GAZETTEER, COL_SITE_NAME, COL_SITE_ID, FLocalityId);
  FSamplingPlotId := FSurvey.NetStationId;
  eNetStation.Text := GetName(TBL_SAMPLING_PLOTS, COL_FULL_NAME, COL_SAMPLING_PLOT_ID, FSamplingPlotId);
  FProjectId := FSurvey.ProjectId;
  eProject.Text := GetName(TBL_PROJECTS, COL_SHORT_TITLE, COL_PROJECT_ID, FProjectId);
  if (FSurvey.StartLongitude <> 0.0) or (FSurvey.StartLatitude <> 0.0) then
  begin
    eLongitude.Text := FloatToStr(FSurvey.StartLongitude);
    eLatitude.Text := FloatToStr(FSurvey.StartLatitude);
  end;
  if (FSurvey.EndLongitude <> 0.0) or (FSurvey.EndLatitude <> 0.0) then
  begin
    eEndLongitude.Text := FloatToStr(FSurvey.EndLongitude);
    eEndLatitude.Text := FloatToStr(FSurvey.EndLatitude);
  end;
  case FSurvey.CoordinatePrecision of
    cpExact:        cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsExactCoordinate);
    cpApproximated: cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsApproximatedCoordinate);
    cpReference:    cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsReferenceCoordinate);
  else
    cbCoordinatePrecision.ItemIndex := -1;
  end;
  eObserversTally.Value := FSurvey.ObserversTally;
  eSampleId.Text := FSurvey.SampleId;
  eArea.Value := FSurvey.TotalArea;
  eDistance.Value := FSurvey.TotalDistance;
  eTotalNets.Value := FSurvey.TotalNets;
  mHabitat.Text := FSurvey.Habitat;
  mNetRounds.Text := FSurvey.NetRounds;
  mNotes.Text := FSurvey.Notes;
end;

function TedtSurvey.IsRequiredFilled: Boolean;
begin
  Result := False;

  //if (dsLink.DataSet.FieldByName('locality_id').AsInteger <> 0) and
  //  (dsLink.DataSet.FieldByName('method_id').AsInteger <> 0) and
  //  (dsLink.DataSet.FieldByName('survey_date').IsNull = False) then
  if (eDate.Text <> EmptyStr) and
    (FMethodId > 0) and
    (FLocalityId > 0) then
    Result := True;
end;

procedure TedtSurvey.pmnNewExpeditionClick(Sender: TObject);
begin
  EditExpedition(DMG.qExpeditions, True);
end;

procedure TedtSurvey.pmnNewLocalityClick(Sender: TObject);
begin
  EditSite(DMG.qGazetteer, True);
end;

procedure TedtSurvey.pmnNewMethodClick(Sender: TObject);
begin
  EditMethod(DMG.qMethods, True);
end;

procedure TedtSurvey.pmnNewMistnetStationClick(Sender: TObject);
begin
  EditSamplingPlot(DMG.qSamplingPlots, True);
end;

procedure TedtSurvey.pmnNewProjectClick(Sender: TObject);
begin
  EditProject(DMG.qProjects, True);
end;

procedure TedtSurvey.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtSurvey.SetExpeditionId(Value: Integer);
begin
  if Value > 0 then
  begin
    FExpeditionId := Value;
    FSurvey.ExpeditionId := Value;
  end;
end;

procedure TedtSurvey.SetRecord;
begin
  FSurvey.ExpeditionId   := FExpeditionId;
  FSurvey.SurveyDate     := StrToDate(eDate.Text);
  FSurvey.Duration       := eDuration.ValueAsInteger;
  FSurvey.StartTime      := StrToTimeDef(eStartTime.Text, NullTime);
  FSurvey.EndTime        := StrToTimeDef(eEndTime.Text, NullTime);
  FSurvey.MethodId       := FMethodId;
  FSurvey.LocalityId     := FLocalityId;
  FSurvey.NetStationId   := FSamplingPlotId;
  FSurvey.ProjectId      := FProjectId;
  FSurvey.StartLongitude := StrToFloatDef(eLongitude.Text, 0.0);
  FSurvey.StartLatitude  := StrToFloatDef(eLatitude.Text, 0.0);
  FSurvey.EndLongitude   := StrToFloatDef(eEndLongitude.Text, 0.0);
  FSurvey.EndLatitude    := StrToFloatDef(eEndLatitude.Text, 0.0);
  FSurvey.CoordinatePrecision := StrToCoordinatePrecision(cbCoordinatePrecision.Text);
  FSurvey.ObserversTally := eObserversTally.ValueAsInteger;
  FSurvey.SampleId       := eSampleId.Text;
  FSurvey.TotalArea      := eArea.Value;
  FSurvey.TotalDistance  := eDistance.Value;
  FSurvey.TotalNets      := eTotalNets.ValueAsInteger;
  FSurvey.Habitat        := mHabitat.Text;
  FSurvey.NetRounds      := mNetRounds.Text;
  FSurvey.Notes          := mNotes.Text;

  GetFullName;
end;

procedure TedtSurvey.SetSurvey(Value: TSurvey);
begin
  if Assigned(Value) then
    FSurvey := Value;
end;

function TedtSurvey.ValidateFields: Boolean;
var
  Msgs: TStrings;
  Msg: String;
  st1, et1: Boolean;
begin
  Result := True;
  Msg := EmptyStr;
  Msgs := TStringList.Create;
  st1 := False;
  et1 := False;

  // Required fields
  if (eDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rsDateSurvey]));
  if (FMethodId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscMethod]));
  if (FLocalityId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscLocality]));
  // Conditional required fields
  if (eLongitude.Text <> EmptyStr) and (eLatitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLatitude]));
  if (eLatitude.Text <> EmptyStr) and (eLongitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLongitude]));
  if (eEndLongitude.Text <> EmptyStr) and (eEndLatitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscEndLatitude]));
  if (eEndLatitude.Text <> EmptyStr) and (eEndLongitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscEndLongitude]));
  if (FMethodId > 0) then
  begin
    if (FMethodId = GetMethodKey(rsMobileBanding)) and (eTotalNets.Value = 0) then
      Msgs.Add(Format(rsRequiredField, [rscMistnets]));
  end;

  // Dates
  if eDate.Text <> EmptyStr then
    ValidDate(eDate.Text, rsDateSurvey, Msgs);

  // Time
  if eStartTime.Text <> EmptyStr then
    st1 := ValidTime(eStartTime.Text, rscStartTime, Msgs);
  if eEndTime.Text <> EmptyStr then
    et1 := ValidTime(eEndTime.Text, rscEndTime, Msgs);
  if (st1) and (et1) then
    if (StrToTime(eStartTime.Text) > StrToTime(eEndTime.Text)) then
      Msgs.Add(Format(rsInvalidDateRange, [rscEndTime, rscStartTime]));

  // Geographical coordinates
  if eLongitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLongitude.Text), -180.0, 180.0, rsLongitude, Msgs, Msg);
  if eLatitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLatitude.Text), -90.0, 90.0, rsLatitude, Msgs, Msg);
  if eEndLongitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eEndLongitude.Text), -180.0, 180.0, rsLongitude, Msgs, Msg);
  if eEndLatitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eEndLatitude.Text), -90.0, 90.0, rsLatitude, Msgs, Msg);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

