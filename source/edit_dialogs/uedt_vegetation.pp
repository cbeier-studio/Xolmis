{ Xolmis Vegetation Editor dialog

  Copyright (C) 2024 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit uedt_vegetation;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, DB, SysUtils, Forms, DateUtils, Controls, Graphics, StdCtrls, ExtCtrls, LazDark,
  Dialogs, ModernPanel, ModernBitButton, ModernLabel, ModernMemo, ModernDateEdit, ModernTimeEdit,
  ModernEditButton, ModernComboBox, ModernNumberBox, models_sampling;

type

  { TedtVegetation }

  TedtVegetation = class(TForm)
    btnHelp: TModernBitButton;
    cbCoordinatePrecision: TModernComboBox;
    cbHerbsDistribution: TModernComboBox;
    cbShrubsDistribution: TModernComboBox;
    cbTreesDistribution: TModernComboBox;
    eHerbsAvgHeight: TModernNumberBox;
    eHerbsProportion: TModernNumberBox;
    eLatitude: TModernEditButton;
    eLongitude: TModernEditButton;
    eSampleDate: TModernDateEdit;
    eSampleTime: TModernTimeEdit;
    eShrubsAvgHeight: TModernNumberBox;
    eShrubsProportion: TModernNumberBox;
    eTreesAvgHeight: TModernNumberBox;
    eTreesProportion: TModernNumberBox;
    lblCloudCover: TModernLabel;
    lblCloudCover1: TModernLabel;
    lblCloudCover2: TModernLabel;
    lblCoordinatesPrecision: TModernLabel;
    lblLatitude: TModernLabel;
    lblLongitude: TModernLabel;
    lblNotes: TModernLabel;
    lblSampleDate: TModernLabel;
    lblSampleMoment: TModernLabel;
    lblSampleMoment1: TModernLabel;
    lblSampleMoment2: TModernLabel;
    lblSampleTime: TModernLabel;
    lblTemperature: TModernLabel;
    lblTemperature1: TModernLabel;
    lblTemperature2: TModernLabel;
    lblTitleHerbs: TModernLabel;
    lblTitleShrubs: TModernLabel;
    lblTitleTrees: TModernLabel;
    mNotes: TModernMemo;
    pBottom: TModernPanel;
    pCoordinatesPrecision: TPanel;
    pHerbsProportionHeight: TPanel;
    pShrubsProportionHeight: TPanel;
    pTreesProportionHeight: TPanel;
    pContent: TPanel;
    pLongitudeLatitude: TPanel;
    pNotes: TPanel;
    pSampleDateTime: TPanel;
    pHerbsDIstribution: TPanel;
    pShrubsDistribution: TPanel;
    pTreesDistribution: TPanel;
    pTitleHerbs: TPanel;
    pTitleShrubs: TPanel;
    pTitleTrees: TPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    scrollContent: TScrollBox;
    procedure btnHelpClick(Sender: TObject);
    procedure eLongitudeButtonClick(Sender: TObject);
    procedure eLongitudeKeyPress(Sender: TObject; var Key: char);
    procedure eSampleDateChange(Sender: TObject);
    procedure eSampleTimeKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FIsNew: Boolean;
    FVegetation: TVegetation;
    FSurveyId: Integer;
    procedure SetVegetation(Value: TVegetation);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property Vegetation: TVegetation read FVegetation write SetVegetation;
    property SurveyId: Integer read FSurveyId write FSurveyId;
  end;

var
  edtVegetation: TedtVegetation;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_validations, utils_gis, utils_conversions,
  data_columns, models_record_types,
  udm_main;

{$R *.lfm}

{ TedtVegetation }

procedure TedtVegetation.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eSampleDate.Images := DMM.iEditsDark;
  eSampleTime.Images := DMM.iEditsDark;
  eLongitude.Images := DMM.iEditsDark;
  eLatitude.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
end;

procedure TedtVegetation.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_SURVEYS);
end;

procedure TedtVegetation.eLongitudeButtonClick(Sender: TObject);
begin
  GeoAssistDlg(TControl(Sender), eLongitude, eLatitude);
end;

procedure TedtVegetation.eLongitudeKeyPress(Sender: TObject; var Key: char);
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
  //if (Sender is TModernEdit) then
  //  EditText := TModernEdit(Sender).Text
  //else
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
        //if (Sender is TModernEdit) then
        //begin
        //  TModernEdit(Sender).Text := EditText;
        //  TModernEdit(Sender).SelStart := Length(EditText);
        //end
        //else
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

procedure TedtVegetation.eSampleDateChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtVegetation.eSampleTimeKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;

  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtVegetation.FormKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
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

procedure TedtVegetation.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtVegetation.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  with cbCoordinatePrecision.Items do
  begin
    Add(rsExactCoordinate);
    Add(rsApproximatedCoordinate);
    Add(rsReferenceCoordinate);
  end;

  cbHerbsDistribution.Items.Add(rsDistributionNone);
  cbHerbsDistribution.Items.Add(rsDistributionRare);
  cbHerbsDistribution.Items.Add(rsDistributionFewSparse);
  cbHerbsDistribution.Items.Add(rsDistributionOnePatch);
  cbHerbsDistribution.Items.Add(rsDistributionOnePatchFewSparse);
  cbHerbsDistribution.Items.Add(rsDistributionManySparse);
  cbHerbsDistribution.Items.Add(rsDistributionOnePatchManySparse);
  cbHerbsDistribution.Items.Add(rsDistributionFewPatches);
  cbHerbsDistribution.Items.Add(rsDistributionFewPatchesSparse);
  cbHerbsDistribution.Items.Add(rsDistributionManyPatches);
  cbHerbsDistribution.Items.Add(rsDistributionManyPatchesSparse);
  cbHerbsDistribution.Items.Add(rsDistributionEvenHighDensity);
  cbHerbsDistribution.Items.Add(rsDistributionContinuousFewGaps);
  cbHerbsDistribution.Items.Add(rsDistributionContinuousDense);
  cbHerbsDistribution.Items.Add(rsDistributionContinuousDenseEdge);

  cbShrubsDistribution.Items.Assign(cbHerbsDistribution.Items);
  cbTreesDistribution.Items.Assign(cbHerbsDistribution.Items);

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionVegetation)]);
    if not DateIsNull(FVegetation.SampleDate) then
      eSampleDate.Text := DateToStr(FVegetation.SampleDate);
    cbHerbsDistribution.ItemIndex := 0;
    cbShrubsDistribution.ItemIndex := 0;
    cbTreesDistribution.ItemIndex := 0;
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionVegetation)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtVegetation.GetRecord;
begin
  if not DateIsNull(FVegetation.SampleDate) then
    eSampleDate.Text := DateToStr(FVegetation.SampleDate);
  if not TimeIsNull(FVegetation.SampleTime) then
    eSampleTime.Text := FormatDateTime('hh:nn', FVegetation.SampleTime);
  if (FVegetation.Longitude <> 0.0) and (FVegetation.Latitude <> 0.0) then
  begin
    eLongitude.Text := FloatToStr(FVegetation.Longitude);
    eLatitude.Text := FloatToStr(FVegetation.Latitude);
  end;
  case FVegetation.CoordinatePrecision of
    cpExact:        cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsExactCoordinate);
    cpApproximated: cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsApproximatedCoordinate);
    cpReference:    cbCoordinatePrecision.ItemIndex := cbCoordinatePrecision.Items.IndexOf(rsReferenceCoordinate);
  else
    cbCoordinatePrecision.ItemIndex := -1;
  end;
  cbHerbsDistribution.ItemIndex := Ord(FVegetation.HerbsDistribution);
  eHerbsProportion.Value := FVegetation.HerbsProportion;
  eHerbsAvgHeight.Value := FVegetation.HerbsAvgHeight;
  cbShrubsDistribution.ItemIndex := Ord(FVegetation.ShrubsDistribution);
  eShrubsProportion.Value := FVegetation.ShrubsProportion;
  eShrubsAvgHeight.Value := FVegetation.ShrubsAvgHeight;
  cbTreesDistribution.ItemIndex := Ord(FVegetation.TreesDistribution);
  eTreesProportion.Value := FVegetation.TreesProportion;
  eTreesAvgHeight.Value := FVegetation.TreesAvgHeight;
  mNotes.Text := FVegetation.Notes;
end;

function TedtVegetation.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eSampleDate.Text <> EmptyStr) and
    (cbHerbsDistribution.ItemIndex >= 0) and
    (cbShrubsDistribution.ItemIndex >= 0) and
    (cbTreesDistribution.ItemIndex >= 0) then
    Result := True;
end;

procedure TedtVegetation.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtVegetation.SetRecord;
begin
  FVegetation.SurveyId           := FSurveyId;
  FVegetation.SampleDate         := StrToDate(eSampleDate.Text);
  FVegetation.SampleTime         := StrToTimeDef(eSampleTime.Text, 0);
  FVegetation.Longitude          := StrToFloatDef(eLongitude.Text, 0);
  FVegetation.Latitude           := StrToFloatDef(eLatitude.Text, 0);
  FVegetation.CoordinatePrecision := StrToCoordinatePrecision(cbCoordinatePrecision.Text);
  FVegetation.HerbsDistribution  := TStratumDistribution(cbHerbsDistribution.ItemIndex);
  FVegetation.HerbsProportion    := eHerbsProportion.ValueAsInteger;
  FVegetation.HerbsAvgHeight     := eHerbsAvgHeight.ValueAsInteger;
  FVegetation.ShrubsDistribution := TStratumDistribution(cbShrubsDistribution.ItemIndex);
  FVegetation.ShrubsProportion   := eShrubsProportion.ValueAsInteger;
  FVegetation.ShrubsAvgHeight    := eShrubsAvgHeight.ValueAsInteger;
  FVegetation.TreesDistribution  := TStratumDistribution(cbTreesDistribution.ItemIndex);
  FVegetation.TreesProportion    := eTreesProportion.ValueAsInteger;
  FVegetation.TreesAvgHeight     := eTreesAvgHeight.ValueAsInteger;
  FVegetation.Notes              := mNotes.Text;
end;

procedure TedtVegetation.SetVegetation(Value: TVegetation);
begin
  if Assigned(Value) then
    FVegetation := Value;
end;

function TedtVegetation.ValidateFields: Boolean;
var
  Msgs: TStrings;
  Msg: String;
begin
  Result := True;
  Msg := EmptyStr;
  Msgs := TStringList.Create;

  // Required fields
  if (eSampleDate.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscDate]));
  if (cbHerbsDistribution.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscHerbsDistribution]));
  if (cbShrubsDistribution.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscShrubsDistribution]));
  if (cbTreesDistribution.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscTreesDistribution]));
  // Conditional required fields
  if (eLongitude.Text <> EmptyStr) and (eLatitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLatitude]));
  if (eLatitude.Text <> EmptyStr) and (eLongitude.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscLongitude]));
  if cbHerbsDistribution.ItemIndex > 0 then
  begin
    if eHerbsProportion.Value = 0 then
      Msgs.Add(Format(rsRequiredField, [rscProportionOfHerbs]));
    if eHerbsAvgHeight.Value = 0 then
      Msgs.Add(Format(rsRequiredField, [rscAvgHeightOfHerbs]));
  end;
  if cbShrubsDistribution.ItemIndex > 0 then
  begin
    if eShrubsProportion.Value = 0 then
      Msgs.Add(Format(rsRequiredField, [rscProportionOfShrubs]));
    if eShrubsAvgHeight.Value = 0 then
      Msgs.Add(Format(rsRequiredField, [rscAvgHeightOfShrubs]));
  end;
  if cbTreesDistribution.ItemIndex > 0 then
  begin
    if eTreesProportion.Value = 0 then
      Msgs.Add(Format(rsRequiredField, [rscProportionOfTrees]));
    if eTreesAvgHeight.Value = 0 then
      Msgs.Add(Format(rsRequiredField, [rscAvgHeightOfTrees]));
  end;

  // Dates
  if (eSampleDate.Text <> EmptyStr) then
    if ValidDate(eSampleDate.Text, rscDate, Msgs) then
      IsFutureDate(StrToDate(eSampleDate.Text), Today, rscDate, rsDateToday, Msgs);

  // Time
  if (eSampleTime.Text <> EmptyStr) then
    ValidTime(eSampleTime.Text, rscTime, Msgs);

  // Geographical coordinates
  if eLongitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLongitude.Text), -180.0, 180.0, rsLongitude, Msgs, Msg);
  if eLatitude.Text <> EmptyStr then
    ValueInRange(StrToFloat(eLatitude.Text), -90.0, 90.0, rsLatitude, Msgs, Msg);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

