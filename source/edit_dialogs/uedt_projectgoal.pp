{ Xolmis Project Goal Editor dialog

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

unit uedt_projectgoal;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, DB, ExtCtrls, StdCtrls, SysUtils, Forms, Controls, EditBtn, LazDark,
  Graphics, Dialogs, Buttons, ModernPanel, ModernBitButton, ModernLabel, ModernMemo, ModernComboBox, models_projects;

type

  { TedtProjectGoal }

  TedtProjectGoal = class(TForm)
    btnHelp: TModernBitButton;
    cbStatus: TModernComboBox;
    lblDescription: TModernLabel;
    lblStatus: TModernLabel;
    lblStatus1: TModernLabel;
    mDescription: TModernMemo;
    pBottom: TModernPanel;
    pContent: TPanel;
    pDescription: TPanel;
    pStatus: TPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure cbStatusKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure mDescriptionChange(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FIsNew: Boolean;
    FGoal: TProjectGoal;
    FProjectId: Integer;
    procedure SetGoal(Value: TProjectGoal);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property ProjectGoal: TProjectGoal read FGoal write SetGoal;
    property ProjectId: Integer read FProjectId write FProjectId;
  end;

var
  edtProjectGoal: TedtProjectGoal;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_conversions,
  data_columns, models_record_types,
  udm_main;

{$R *.lfm}

{ TedtProjectGoal }

procedure TedtProjectGoal.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  btnHelp.Images := DMM.iEditsDark;
end;

procedure TedtProjectGoal.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_PROJECTS);
end;

procedure TedtProjectGoal.cbStatusKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  { <ENTER/RETURN> Key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtProjectGoal.FormKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  { SAVE = Ctrl + S }
  if (ssCtrl in Shift) and (Key = Ord('S')) then
  begin
    Key := 0;
    if not sbSave.Enabled then
      Exit;

    sbSaveClick(nil);
  end;
end;

procedure TedtProjectGoal.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtProjectGoal.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  cbStatus.Items.Clear;
  cbStatus.Items.Add(rsGoalPending);
  cbStatus.Items.Add(rsGoalReached);
  cbStatus.Items.Add(rsGoalCanceled);

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionProjectGoal)]);
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionProjectGoal)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtProjectGoal.GetRecord;
begin
  mDescription.Text := FGoal.Description;
  case FGoal.Status of
    gstPending:   cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsGoalPending);
    gstReached:   cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsGoalReached);
    gstCanceled:  cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsGoalCanceled);
  end;
end;

function TedtProjectGoal.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (mDescription.Text <> EmptyStr) and
    (cbStatus.ItemIndex >= 0) then
    Result := True;
end;

procedure TedtProjectGoal.mDescriptionChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtProjectGoal.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtProjectGoal.SetGoal(Value: TProjectGoal);
begin
  if Assigned(Value) then
    FGoal := Value;
end;

procedure TedtProjectGoal.SetRecord;
begin
  FGoal.ProjectId := FProjectId;
  FGoal.Description := mDescription.Text;
  FGoal.Status := StrToGoalStatus(cbStatus.Text);
end;

function TedtProjectGoal.ValidateFields: Boolean;
var
  Msgs: TStrings;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (mDescription.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscDescription]));
  if (cbStatus.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscStatus]));

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

