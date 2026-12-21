{ Xolmis Project Editor dialog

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

unit uedt_project;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, EditBtn, SysUtils, DB, DateUtils, LResources, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, LazDark,
  Buttons, ModernPanel, ModernBitButton, ModernLabel, ModernEdit, ModernComboBox, ModernDateEdit, ModernMemo,
  models_projects;

type

  { TedtProject }

  TedtProject = class(TForm)
    btnHelp: TModernBitButton;
    cbStatus: TModernComboBox;
    eContactName: TModernEdit;
    eEmail: TModernEdit;
    eEndDate: TModernDateEdit;
    eProtocolNumber: TModernEdit;
    eShortTitle: TModernEdit;
    eStartDate: TModernDateEdit;
    eTitle: TModernEdit;
    eWebsite: TModernEdit;
    lblAbstract: TModernLabel;
    lblContactName: TModernLabel;
    lblEmail: TModernLabel;
    lblEndDate: TModernLabel;
    lblMainGoal: TModernLabel;
    lblNotes: TModernLabel;
    lblProtocolNumber: TModernLabel;
    lblRisks: TModernLabel;
    lblShortTitle: TModernLabel;
    lblStartDate: TModernLabel;
    lblStatus: TModernLabel;
    lblTitle: TModernLabel;
    lblWebsite: TModernLabel;
    mAbstract: TModernMemo;
    mMainGoal: TModernMemo;
    mNotes: TModernMemo;
    mRisks: TModernMemo;
    pBottom: TModernPanel;
    pMainGoal: TPanel;
    pRisks: TPanel;
    pStartEndDate: TPanel;
    pClient: TPanel;
    pNotes: TPanel;
    pAbstract: TPanel;
    pProtocol: TPanel;
    pTitle: TPanel;
    pShortTitle: TPanel;
    pContactName: TPanel;
    pWebsite: TPanel;
    pEmail: TPanel;
    sbCancel: TModernBitButton;
    SBox: TScrollBox;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure eTitleChange(Sender: TObject);
    procedure eTitleKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
  private
    FIsNew: Boolean;
    FProject: TProject;
    procedure SetProject(Value: TProject);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property Project: TProject read FProject write SetProject;
  end;

var
  edtProject: TedtProject;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_validations, utils_conversions,
  data_types, data_consts, data_columns, models_record_types,
  udm_main;

{ TedtProject }

procedure TedtProject.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eStartDate.Images := DMM.iEditsDark;
  eEndDate.Images := DMM.iEditsDark;
end;

procedure TedtProject.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_PROJECTS);
end;

procedure TedtProject.ControlEnter(Sender: TObject);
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
    SBox.VertScrollBar.Position := SBox.VertScrollBar.Position + R.Top - 8 - lblContactName.Height;
end;

procedure TedtProject.eTitleChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtProject.eTitleKeyPress(Sender: TObject; var Key: char);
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

procedure TedtProject.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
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

procedure TedtProject.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtProject.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  cbStatus.Items.Add(rsProjectPlanned);
  cbStatus.Items.Add(rsProjectActive);
  cbStatus.Items.Add(rsProjectPaused);
  cbStatus.Items.Add(rsProjectFinished);
  cbStatus.Items.Add(rsProjectCancelled);

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionProject)]);
    cbStatus.ItemIndex := 0;
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionProject)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtProject.GetRecord;
begin
  eTitle.Text := FProject.Title;
  eShortTitle.Text := FProject.ShortTitle;
  if not DateIsNull(FProject.StartDate) then
    eStartDate.Text := DateToStr(FProject.StartDate);
  if not DateIsNull(FProject.EndDate) then
    eEndDate.Text := DateToStr(FProject.EndDate);
  eWebsite.Text := FProject.WebsiteUri;
  eEmail.Text := FProject.EmailAddress;
  eContactName.Text := FProject.ContactName;
  eProtocolNumber.Text := FProject.ProtocolNumber;
  case FProject.ProjectStatus of
    prtPlanned:   cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsProjectPlanned);
    prtActive:    cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsProjectActive);
    prtPaused:    cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsProjectPaused);
    prtFinished:  cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsProjectFinished);
    prtCancelled: cbStatus.ItemIndex := cbStatus.Items.IndexOf(rsProjectCancelled);
  end;
  mMainGoal.Text := FProject.MainGoal;
  mRisks.Text := FProject.Risks;
  mAbstract.Text := FProject.ProjectAbstract;
  mNotes.Text := FProject.Notes;
end;

function TedtProject.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eTitle.Text <> EmptyStr) and
    (eShortTitle.Text <> EmptyStr) then
    Result := True;
end;

procedure TedtProject.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtProject.SetProject(Value: TProject);
begin
  if Assigned(Value) then
    FProject := Value;
end;

procedure TedtProject.SetRecord;
begin
  FProject.Title           := eTitle.Text;
  FProject.ShortTitle      := eShortTitle.Text;
  FProject.StartDate     := StrToDateDef(eStartDate.Text, NullDate);
  FProject.EndDate       := StrToDateDef(eEndDate.Text, NullDate);
  FProject.WebsiteUri      := eWebsite.Text;
  FProject.EmailAddress    := eEmail.Text;
  FProject.ContactName     := eContactName.Text;
  FProject.ProtocolNumber  := eProtocolNumber.Text;
  FProject.ProjectStatus := StrToProjectStatus(cbStatus.Text);
  FProject.MainGoal        := mMainGoal.Text;
  FProject.Risks           := mRisks.Text;
  FProject.ProjectAbstract := mAbstract.Text;
  FProject.Notes           := mNotes.Text;
end;

function TedtProject.ValidateFields: Boolean;
var
  Msgs: TStrings;
  vsd1, ved1: Boolean;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (eTitle.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscTitle]));
  if (eShortTitle.Text = EmptyStr) then
    Msgs.Add(Format(rsRequiredField, [rscShortTitle]));
  if (cbStatus.ItemIndex < 0) then
    Msgs.Add(Format(rsRequiredField, [rscProjectStatus]));

  // Dates
  vsd1 := False;
  ved1 := False;
  if (eStartDate.Text <> EmptyStr) then
    vsd1 := ValidDate(eStartDate.Text, rscStartDate, Msgs);
  if (eEndDate.Text <> EmptyStr) then
    ved1 := ValidDate(eEndDate.Text, rscEndDate, Msgs);
  if (vsd1) and (ved1) then
    if (StrToDate(eEndDate.Text) < StrToDate(eStartDate.Text)) then
      Msgs.Add(Format(rsInvalidDateRange, [rscEndDate, rscStartDate]));

  // E-mail
  if (eEmail.Text <> EmptyStr) then
    CheckEmail(eEmail.Text, Msgs);

  // Unique fields
  if (eTitle.Text <> EmptyStr) then
    RecordDuplicated(tbProjects, COL_PROJECT_ID, COL_PROJECT_TITLE, eTitle.Text, FProject.Id, Msgs);
  if (eShortTitle.Text <> EmptyStr) then
    RecordDuplicated(tbProjects, COL_PROJECT_ID, COL_SHORT_TITLE, eShortTitle.Text, FProject.Id, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

initialization
  {$I uedt_project.lrs}

end.

