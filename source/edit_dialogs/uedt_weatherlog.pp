{ Xolmis Weather Log Editor dialog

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

unit uedt_weatherlog;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, DB, LResources, Forms, Controls, DateUtils, Character, Graphics, Dialogs, LazDark,
  ExtCtrls, StdCtrls, ModernPanel, ModernBitButton, ModernLabel, ModernDateEdit, ModernTimeEdit,
  ModernComboBox, ModernEditButton, ModernNumberBox, ModernMemo, models_sampling;

type

  { TedtWeatherLog }

  TedtWeatherLog = class(TForm)
    btnHelp: TModernBitButton;
    cbPrecipitation: TModernComboBox;
    cbSampleMoment: TModernComboBox;
    cbWindDirection: TModernComboBox;
    eAtmosphericPressure: TModernNumberBox;
    eCloudCover: TModernNumberBox;
    eObserver: TModernEditButton;
    eRainfall: TModernNumberBox;
    eRelativeHumidity: TModernNumberBox;
    eSampleDate: TModernDateEdit;
    eSampleTime: TModernTimeEdit;
    eTemperature: TModernNumberBox;
    eWindSpeedBft: TModernNumberBox;
    eWindSpeedKmh: TModernNumberBox;
    lblAtmosphericPressure: TModernLabel;
    lblCloudCover: TModernLabel;
    lblNotes: TModernLabel;
    lblObserver: TModernLabel;
    lblPrecipitation: TModernLabel;
    lblRainfall: TModernLabel;
    lblRelativeHumidity: TModernLabel;
    lblSampleDate: TModernLabel;
    lblSampleMoment: TModernLabel;
    lblSampleTime: TModernLabel;
    lblTemperature: TModernLabel;
    lblWindDirection: TModernLabel;
    lblWindDirection1: TModernLabel;
    lblWindSpeedBft: TModernLabel;
    lblWindSpeedKmh: TModernLabel;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pSampleMoment: TPanel;
    pContent: TPanel;
    pNotes: TPanel;
    pSampleDateTime: TPanel;
    pWindDirection: TPanel;
    pWindSpeed: TPanel;
    pPrecipitationRainfall: TPanel;
    pCloudCoverTemperature: TPanel;
    pHumidityPressure: TPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    scrollContent: TScrollBox;
    procedure btnHelpClick(Sender: TObject);
    procedure eObserverButtonClick(Sender: TObject);
    procedure eObserverKeyPress(Sender: TObject; var Key: char);
    procedure eSampleDateChange(Sender: TObject);
    procedure eSampleTimeKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FIsNew: Boolean;
    FWeather: TWeatherLog;
    FSurveyId, FObserverId: Integer;
    procedure SetWeather(Value: TWeatherLog);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property WeatherLog: TWeatherLog read FWeather write SetWeather;
    property SurveyId: Integer read FSurveyId write FSurveyId;
  end;

var
  edtWeatherLog: TedtWeatherLog;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_validations, utils_conversions, utils_finddialogs,
  data_types, data_columns, data_consts, data_getvalue, models_record_types,
  udm_main;

{ TedtWeatherLog }

procedure TedtWeatherLog.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eSampleDate.Images := DMM.iEditsDark;
  eSampleTime.Images := DMM.iEditsDark;
  eObserver.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
end;

procedure TedtWeatherLog.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_SURVEYS);
end;

procedure TedtWeatherLog.eObserverButtonClick(Sender: TObject);
begin
  FindDlg(tbPeople, eObserver, FObserverId, '', COL_ABBREVIATION);
end;

procedure TedtWeatherLog.eObserverKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { Alphabetic search in numeric field }
  if IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key) then
  begin
    FindDlg(tbPeople, eObserver, FObserverId, Key, COL_ABBREVIATION);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FObserverId := 0;
    eObserver.Clear;
    Key := #0;
  end;
  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtWeatherLog.eSampleDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtWeatherLog.eSampleTimeKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtWeatherLog.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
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

procedure TedtWeatherLog.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtWeatherLog.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  cbSampleMoment.Items.CommaText := rsMomentStart + ',' + rsMomentMiddle + ',' + rsMomentEnd;
  cbPrecipitation.Items.CommaText := rsPrecipitationNone + ',' +
                                     rsPrecipitationFog + ',' +
                                     rsPrecipitationMist + ',' +
                                     rsPrecipitationDrizzle + ',' +
                                     rsPrecipitationRain + ',' +
                                     rsPrecipitationShowers + ',' +
                                     rsPrecipitationSnow + ',' +
                                     rsPrecipitationHail + ',' +
                                     rsPrecipitationFrost;

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionWeatherLogEntry)]);
    if not DateIsNull(FWeather.SampleDate) then
      eSampleDate.Text := DateToStr(FWeather.SampleDate);
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionWeatherLogEntry)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtWeatherLog.GetRecord;
begin
  if not DateIsNull(FWeather.SampleDate) then
    eSampleDate.Text := DateToStr(FWeather.SampleDate);
  if not TimeIsNull(FWeather.SampleTime) then
    eSampleTime.Text := FormatDateTime('hh:nn', FWeather.SampleTime);
  case FWeather.SampleMoment of
    wmStart:  cbSampleMoment.ItemIndex := 0;
    wmMiddle: cbSampleMoment.ItemIndex := 1;
    wmEnd:    cbSampleMoment.ItemIndex := 2;
  else
    cbSampleMoment.ItemIndex := -1;
  end;
  FObserverId := FWeather.ObserverId;
  eObserver.Text := GetName(TBL_PEOPLE, COL_ABBREVIATION, COL_PERSON_ID, FObserverId);
  eCloudCover.Value := FWeather.CloudCover;
  eTemperature.Value := FWeather.Temperature;
  case FWeather.Precipitation of
    wpNone:    cbPrecipitation.ItemIndex := 0;
    wpFog:     cbPrecipitation.ItemIndex := 1;
    wpMist:    cbPrecipitation.ItemIndex := 2;
    wpDrizzle: cbPrecipitation.ItemIndex := 3;
    wpRain:    cbPrecipitation.ItemIndex := 4;
    wpShowers: cbPrecipitation.ItemIndex := 5;
    wpSnow:    cbPrecipitation.ItemIndex := 6;
    wpHail:    cbPrecipitation.ItemIndex := 7;
    wpFrost:   cbPrecipitation.ItemIndex := 8;
  else
    cbPrecipitation.ItemIndex := -1;
  end;
  eRainfall.Value := FWeather.Rainfall;
  eWindSpeedBft.Value := FWeather.WindSpeedBft;
  eWindSpeedKmh.Value := FWeather.WindSpeedKmH;
  if (FWeather.WindDirection <> EmptyStr) then
    cbWindDirection.ItemIndex := cbWindDirection.Items.IndexOf(FWeather.WindDirection);
  eRelativeHumidity.Value := FWeather.RelativeHumidity;
  eAtmosphericPressure.Value := FWeather.AtmosphericPressure;
  mNotes.Text := FWeather.Notes;
end;

function TedtWeatherLog.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eSampleDate.Text <> EmptyStr) and
    (cbSampleMoment.ItemIndex >= 0) then
    Result := True;
end;

procedure TedtWeatherLog.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtWeatherLog.SetRecord;
begin
  FWeather.SurveyId := FSurveyId;
  FWeather.SampleDate := StrToDate(eSampleDate.Text);
  FWeather.SampleTime := StrToTimeDef(eSampleTime.Text, NullTime);
  FWeather.SampleMoment := StrToSampleMoment(cbSampleMoment.Text);
  FWeather.ObserverId := FObserverId;
  FWeather.CloudCover  := eCloudCover.ValueAsInteger;
  FWeather.Temperature := eTemperature.Value;
  FWeather.Precipitation := StrToPrecipitation(cbPrecipitation.Text);
  FWeather.Rainfall            := eRainfall.ValueAsInteger;
  FWeather.WindSpeedBft        := eWindSpeedBft.ValueAsInteger;
  FWeather.WindSpeedKmH        := eWindSpeedKmh.Value;
  FWeather.WindDirection       := cbWindDirection.Text;
  FWeather.RelativeHumidity    := eRelativeHumidity.Value;
  FWeather.AtmosphericPressure := eAtmosphericPressure.Value;
  FWeather.Notes               := mNotes.Text;
end;

procedure TedtWeatherLog.SetWeather(Value: TWeatherLog);
begin
  if Assigned(Value) then
    FWeather := Value;
end;

function TedtWeatherLog.ValidateFields: Boolean;
var
  Msgs: TStrings;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (eSampleDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscDate]));
  if (cbSampleMoment.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscMoment]));
  // Require at least on measurement
  //if (eCloudCover.Value = 0) and (eTemperature.Value = 0) and (cbPrecipitation.ItemIndex < 0) and
  //  (eRainfall.Value = 0) and (eWindSpeedBft.Value = 0) and (eWindSpeedKmh.Value = 0) and
  //  (cbWindDirection.ItemIndex < 0) and (eRelativeHumidity.Value = 0) and (eAtmosphericPressure.Value = 0) then
  //  Msgs.Add(rsFillOneMeasurement);

  // Dates
  if (eSampleDate.Text <> EmptyStr) then
    if ValidDate(eSampleDate.Text, rscDate, Msgs) then
      IsFutureDate(StrToDate(eSampleDate.Text), Today, rscDate, rsDateToday, Msgs);

  // Time
  if (eSampleTime.Text <> EmptyStr) then
    ValidTime(eSampleTime.Text, rscTime, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

initialization
  {$I uedt_weatherlog.lrs}

end.

