{ Xolmis Mistnets Batch Editor dialog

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

unit ubatch_neteffort;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, Graphics, Dialogs, DB, SQLDB, ExtCtrls, LazDark,
  ModernPanel, ModernBitButton, ModernLabel, ModernEditButton, ModernNumberBox, ModernTimeEdit,
  Character, models_sampling;

type

  { TbatchNetEffort }

  TbatchNetEffort = class(TForm)
    btnHelp: TModernBitButton;
    eCloseTime1: TModernTimeEdit;
    eCloseTime2: TModernTimeEdit;
    eCloseTime3: TModernTimeEdit;
    eCloseTime4: TModernTimeEdit;
    eEndNumber: TModernNumberBox;
    eNetHeight: TModernNumberBox;
    eNetLength: TModernNumberBox;
    eNetMesh: TModernNumberBox;
    eOpenTime1: TModernTimeEdit;
    eOpenTime2: TModernTimeEdit;
    eOpenTime3: TModernTimeEdit;
    eOpenTime4: TModernTimeEdit;
    eStartNumber: TModernNumberBox;
    eSurvey: TModernEditButton;
    lblCloseTime1: TModernLabel;
    lblCloseTime2: TModernLabel;
    lblCloseTime3: TModernLabel;
    lblCloseTime4: TModernLabel;
    lblEndNumber: TModernLabel;
    lblNetHeight: TModernLabel;
    lblNetLength: TModernLabel;
    lblNetMesh: TModernLabel;
    lblNetMesh1: TModernLabel;
    lblOpenTime1: TModernLabel;
    lblOpenTime2: TModernLabel;
    lblOpenTime3: TModernLabel;
    lblOpenTime4: TModernLabel;
    lblStartNumber: TModernLabel;
    lblSurvey: TModernLabel;
    lblSurveyInfo: TModernLabel;
    pBottom: TModernPanel;
    pOpenCloseTime4: TPanel;
    pOpenCloseTime1: TPanel;
    pOpenCloseTime2: TPanel;
    pOpenCloseTime3: TPanel;
    pEdit: TPanel;
    pFromToNumber: TPanel;
    pNetSize: TPanel;
    pNetMesh: TPanel;
    pSurvey: TModernPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure eStartNumberEditingDone(Sender: TObject);
    procedure eStartNumberKeyPress(Sender: TObject; var Key: char);
    procedure eSurveyButtonClick(Sender: TObject);
    procedure eSurveyKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    fromSurveyId, FSurveyId: Integer;
    aSurvey: TSurvey;
    function IsRequiredFilled: Boolean;
    function ValidateData: Boolean;
    procedure AddNetsBatch;
    published
    procedure ApplyDarkMode;
    private
  public
    property SurveyId: Integer read FSurveyId write FSurveyId;
  end;

var
  batchNetEffort: TbatchNetEffort;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_themes, utils_validations,
  data_types, data_columns,
  udm_main;

{$R *.lfm}

{ TbatchNetEffort }

procedure TbatchNetEffort.AddNetsBatch;
var
  SurveyRepo: TSurveyRepository;
  Repo: TNetEffortRepository;
  FRecord: TNetEffort;
  FNetCopy: TNetEffort;
  i: Integer;
  Ini, Fim: Integer;
begin
  LogEvent(leaStart, 'Add batch of nets');
  Repo := TNetEffortRepository.Create(DMM.sqlCon);
  FRecord := TNetEffort.Create();
  Ini := eStartNumber.ValueAsInteger;
  Fim := eEndNumber.ValueAsInteger;
  SurveyRepo := TSurveyRepository.Create(DMM.sqlCon);
  aSurvey := TSurvey.Create(SurveyId);
  SurveyRepo.GetById(SurveyId, aSurvey);
  FNetCopy := TNetEffort.Create();
  try
    if not DMM.sqlTrans.Active then
      DMM.sqlTrans.StartTransaction;
    try
      for i := Ini to Fim do
      begin
        FRecord.Clear;
        FNetCopy.Clear;

        FRecord.SurveyId := SurveyId;
        FRecord.NetStationId := aSurvey.NetStationId;
        if fromSurveyId > 0 then
        begin
          Repo.FindBySurvey(fromSurveyId, IntToStr(i), FNetCopy);
          if (FNetCopy.Id > 0) then
          begin
            FRecord.PermanentNetId := FNetCopy.PermanentNetId;
            FRecord.Longitude := FNetCopy.Longitude;
            FRecord.Latitude := FNetCopy.Latitude;
          end;
        end;
        FRecord.NetNumber := i;
        //FRecord.FullName := Format('%s %3.3d', [aSurvey.FullName, i]);
        FRecord.SampleDate := aSurvey.SurveyDate;
        if not (eOpenTime1.Text = EmptyStr) then
          FRecord.NetOpen1 := eOpenTime1.Time;
        if not (eCloseTime1.Text = EmptyStr) then
          FRecord.NetClose1 := eCloseTime1.Time;
        if not (eOpenTime2.Text = EmptyStr) then
          FRecord.NetOpen2 := eOpenTime2.Time;
        if not (eCloseTime2.Text = EmptyStr) then
          FRecord.NetClose2 := eCloseTime2.Time;
        if not (eOpenTime3.Text = EmptyStr) then
          FRecord.NetOpen3 := eOpenTime3.Time;
        if not (eCloseTime3.Text = EmptyStr) then
          FRecord.NetClose3 := eCloseTime3.Time;
        if not (eOpenTime4.Text = EmptyStr) then
          FRecord.NetOpen4 := eOpenTime4.Time;
        if not (eCloseTime4.Text = EmptyStr) then
          FRecord.NetClose4 := eCloseTime4.Time;
        if eNetLength.Value > 0.0 then
          FRecord.NetLength := eNetLength.Value;
        if eNetHeight.Value > 0.0 then
          FRecord.NetHeight := eNetHeight.Value;
        if eNetMesh.Value > 0 then
          FRecord.NetMesh := eNetMesh.ValueAsInteger;

        Repo.Insert(FRecord);
      end;

      DMM.sqlTrans.CommitRetaining;
    except
      DMM.sqlTrans.RollbackRetaining;
      raise;
    end;

  finally
    FRecord.Free;
    aSurvey.Free;
    FNetCopy.Free;
    Repo.Free;
    SurveyRepo.Free;
    LogEvent(leaFinish, 'Add batch of nets');
  end;
end;

procedure TbatchNetEffort.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eSurvey.Images := DMM.iEditsDark;
  eOpenTime1.Images := DMM.iEditsDark;
  eCloseTime1.Images := DMM.iEditsDark;
  eOpenTime2.Images := DMM.iEditsDark;
  eCloseTime2.Images := DMM.iEditsDark;
  eOpenTime3.Images := DMM.iEditsDark;
  eCloseTime3.Images := DMM.iEditsDark;
  eOpenTime4.Images := DMM.iEditsDark;
  eCloseTime4.Images := DMM.iEditsDark;
end;

procedure TbatchNetEffort.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_SURVEYS);
end;

procedure TbatchNetEffort.eStartNumberEditingDone(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TbatchNetEffort.eStartNumberKeyPress(Sender: TObject; var Key: char);
begin
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchNetEffort.eSurveyButtonClick(Sender: TObject);
begin
  FindDlg(tbSurveys, eSurvey, fromSurveyId);
end;

procedure TbatchNetEffort.eSurveyKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);
  { Alphabetic search in numeric field }
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    if eSurvey.Focused then
    begin
      FindDlg(tbSurveys, eSurvey, fromSurveyId, Key);
      Key := #0;
    end;
  end;
  { CLEAR FIELD VALUE = Backspace }
  if (Key = #8) then
  begin
    if eSurvey.Focused then
    begin
      fromSurveyId := 0;
      eSurvey.Clear;
      Key := #0;
    end;
  end;
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    //if (Sender is TEditButton) then
    //  Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    //else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TbatchNetEffort.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (ssCtrl in Shift) then
  begin
    { SAVE = Ctrl + S }
    if (Key = 83) then
    begin
      sbSaveClick(nil);
      Key := 0;
    end;
  end;
end;

procedure TbatchNetEffort.FormKeyPress(Sender: TObject; var Key: char);
begin
  { CANCEL = Esc }
  if (Key = #27) then
  begin
    ModalResult := mrCancel;
    Key := #0;
  end;
end;

procedure TbatchNetEffort.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;
end;

function TbatchNetEffort.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eStartNumber.Value > 0) and
    (eEndNumber.Value > 0) and
    (eOpenTime1.Text <> EmptyStr) and
    (eCloseTime1.Text <> EmptyStr) then
    Result := True;
end;

procedure TbatchNetEffort.sbSaveClick(Sender: TObject);
begin
  if not ValidateData then
    Exit;

  AddNetsBatch;

  ModalResult := mrOk;
end;

function TbatchNetEffort.ValidateData: Boolean;
var
  Msgs: TStrings;
  vot1, vct1, vot2, vct2, vot3, vct3, vot4, vct4: Boolean;
  // Msg: String;
begin
  Result := True;
  Msgs := TStringList.Create;
  vot1 := False;
  vot2 := False;
  vot3 := False;
  vot4 := False;
  vct1 := False;
  vct2 := False;
  vct3 := False;
  vct4 := False;

  // Required fields
  if eStartNumber.Text = EmptyStr then
    Msgs.Add(rsRequiredFromNetNumber);
  if eEndNumber.Text = EmptyStr then
    Msgs.Add(rsRequiredToNetNumber);
  if (Trim(eOpenTime1.Text) = EmptyStr) then
    Msgs.Add(rsRequiredOpenTime1);
  if (Trim(eCloseTime1.Text) = EmptyStr) then
    Msgs.Add(rsRequiredCloseTime1);
  // Conditional required fields
  if (eOpenTime2.Text <> EmptyStr) and (eCloseTime2.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscCloseTime2]));
  if (eCloseTime2.Text <> EmptyStr) and (eOpenTime2.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscOpenTime2]));
  if (eOpenTime3.Text <> EmptyStr) and (eCloseTime3.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscCloseTime3]));
  if (eCloseTime3.Text <> EmptyStr) and (eOpenTime3.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscOpenTime3]));
  if (eOpenTime4.Text <> EmptyStr) and (eCloseTime4.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscCloseTime4]));
  if (eCloseTime4.Text <> EmptyStr) and (eOpenTime4.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscOpenTime4]));

  // Time
  if eOpenTime1.Text <> EmptyStr then
    vot1 := ValidTime(eOpenTime1.Text, rscOpenTime1, Msgs);
  if eCloseTime1.Text <> EmptyStr then
    vct1 := ValidTime(eCloseTime1.Text, rscCloseTime1, Msgs);
  if (vot1) and (vct1) then
    if (StrToTime(eCloseTime1.Text) < StrToTime(eOpenTime1.Text)) then
      Msgs.Add(Format(rsInvalidDateRange, [rscCloseTime1, rscOpenTime1]));

  if eOpenTime2.Text <> EmptyStr then
    vot2 := ValidTime(eOpenTime2.Text, rscOpenTime2, Msgs);
  if eCloseTime2.Text <> EmptyStr then
    vct2 := ValidTime(eCloseTime2.Text, rscCloseTime2, Msgs);
  if (vot2) and (vct2) then
    if (StrToTime(eCloseTime2.Text) < StrToTime(eOpenTime2.Text)) then
      Msgs.Add(Format(rsInvalidDateRange, [rscCloseTime2, rscOpenTime2]));

  if eOpenTime3.Text <> EmptyStr then
    vot3 := ValidTime(eOpenTime3.Text, rscOpenTime3, Msgs);
  if eCloseTime3.Text <> EmptyStr then
    vct3 := ValidTime(eCloseTime3.Text, rscCloseTime3, Msgs);
  if (vot3) and (vct3) then
    if (StrToTime(eCloseTime3.Text) < StrToTime(eOpenTime3.Text)) then
      Msgs.Add(Format(rsInvalidDateRange, [rscCloseTime3, rscOpenTime3]));

  if eOpenTime4.Text <> EmptyStr then
    vot4 := ValidTime(eOpenTime4.Text, rscOpenTime4, Msgs);
  if eCloseTime4.Text <> EmptyStr then
    vct4 := ValidTime(eCloseTime4.Text, rscCloseTime4, Msgs);
  if (vot4) and (vct4) then
    if (StrToTime(eCloseTime4.Text) < StrToTime(eOpenTime4.Text)) then
      Msgs.Add(Format(rsInvalidDateRange, [rscCloseTime4, rscOpenTime4]));

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

