{ Xolmis Project Expense Editor dialog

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

unit uedt_projectexpense;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, DB, EditBtn, StdCtrls, ExtCtrls, SysUtils, Forms, Controls, Character, DateUtils, LazDark,
  Graphics, Dialogs, Buttons, Menus, ModernPopupMenu, ModernPanel, ModernBitButton, ModernLabel, ModernEditButton,
  ModernEdit, ModernDateEdit, ModernNumberBox, models_projects;

type

  { TedtProjectExpense }

  TedtProjectExpense = class(TForm)
    btnHelp: TModernBitButton;
    btnNew: TModernBitButton;
    eAmount: TModernNumberBox;
    eDate: TModernDateEdit;
    eItem: TModernEdit;
    eRubric: TModernEditButton;
    lblAmount: TModernLabel;
    lblDate: TModernLabel;
    lblItem: TModernLabel;
    lblRubric: TModernLabel;
    pBottom: TModernPanel;
    pClient: TPanel;
    pmNew: TModernPopupMenu;
    pmnNewRubric: TMenuItem;
    pRubric: TPanel;
    pDateAmount: TPanel;
    pItem: TPanel;
    sbCancel: TModernBitButton;
    sbSave: TModernBitButton;
    procedure btnHelpClick(Sender: TObject);
    procedure btnNewClick(Sender: TObject);
    procedure eItemKeyPress(Sender: TObject; var Key: char);
    procedure eRubricButtonClick(Sender: TObject);
    procedure eRubricChange(Sender: TObject);
    procedure eRubricKeyPress(Sender: TObject; var Key: char);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure pmnNewRubricClick(Sender: TObject);
    procedure sbSaveClick(Sender: TObject);
  private
    FIsNew: Boolean;
    FExpense: TProjectExpense;
    FProjectId, FRubricId: Integer;
    procedure SetExpense(Value: TProjectExpense);
    procedure GetRecord;
    procedure SetRecord;
    function IsRequiredFilled: Boolean;
    function ValidateFields: Boolean;
    published
    procedure ApplyDarkMode;
    private
  public
    property IsNewRecord: Boolean read FIsNew write FIsNew default False;
    property ProjectExpense: TProjectExpense read FExpense write SetExpense;
    property ProjectId: Integer read FProjectId write FProjectId;
    property RubricId: Integer read FRubricId write FRubricId;
  end;

var
  edtProjectExpense: TedtProjectExpense;

implementation

uses
  utils_locale, utils_global, utils_dialogs, utils_finddialogs, utils_validations, utils_conversions, utils_editdialogs,
  data_types, data_getvalue, data_consts, data_columns,
  udm_main, udm_grid;

{$R *.lfm}

{ TedtProjectExpense }

procedure TedtProjectExpense.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  eRubric.Images := DMM.iEditsDark;
  eDate.Images := DMM.iEditsDark;
  btnHelp.Images := DMM.iEditsDark;
  btnNew.Images := DMM.iEditsDark;
end;

procedure TedtProjectExpense.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_PROJECTS);
end;

procedure TedtProjectExpense.btnNewClick(Sender: TObject);
begin
  //with TBitBtn(Sender).ClientToScreen(point(0, TBitBtn(Sender).Height + 1)) do
  //  pmNew.Popup(X, Y);
end;

procedure TedtProjectExpense.eItemKeyPress(Sender: TObject; var Key: char);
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

procedure TedtProjectExpense.eRubricButtonClick(Sender: TObject);
begin
  FindDlg(tbProjectBudgets, eRubric, FRubricId);
end;

procedure TedtProjectExpense.eRubricChange(Sender: TObject);
begin
  sbSave.Enabled := IsRequiredFilled;
end;

procedure TedtProjectExpense.eRubricKeyPress(Sender: TObject; var Key: char);
begin
  FormKeyPress(Sender, Key);

  // Alphabetic search in numeric fields
  if (IsLetter(Key) or IsNumber(Key) or IsPunctuation(Key) or IsSeparator(Key) or IsSymbol(Key)) then
  begin
    FindDlg(tbProjectBudgets, eRubric, FRubricId, Key);
    Key := #0;
  end;
  { CLEAR FIELD = Backspace }
  if (Key = #8) then
  begin
    FRubricId := 0;
    eRubric.Text := EmptyStr;
    Key := #0;
  end;

  // <ENTER> Key
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    if (Sender is TEditButton) then
      Screen.ActiveForm.SelectNext(Screen.ActiveControl, True, True)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
end;

procedure TedtProjectExpense.FormKeyDown(Sender: TObject;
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

procedure TedtProjectExpense.FormKeyPress(Sender: TObject; var Key: char);
begin
  { <ESC> key }
  if (Key = #27) then
  begin
    Key := #0;

    ModalResult := mrCancel; { Cancel insert/edit }
  end;
end;

procedure TedtProjectExpense.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  if FIsNew then
  begin
    Caption := Format(rsTitleNew, [AnsiLowerCase(rsCaptionProjectExpense)]);
    eDate.Text := DateToStr(Today);
    if FRubricId > 0 then
      eRubric.Text := GetName(TBL_PROJECT_BUDGET, COL_RUBRIC, COL_BUDGET_ID, FRubricId);
  end
  else
  begin
    Caption := Format(rsTitleEditing, [AnsiLowerCase(rsCaptionProjectExpense)]);
    GetRecord;
    sbSave.Enabled := IsRequiredFilled;
  end;
end;

procedure TedtProjectExpense.GetRecord;
begin
  FRubricId := FExpense.BudgetId;
  eRubric.Text := GetNameConcat(TBL_PROJECT_BUDGET, COL_RUBRIC, COL_ITEM_NAME, COL_BUDGET_ID, FRubricId);
  eItem.Text := FExpense.Description;
  if not DateIsNull(FExpense.ExpenseDate) then
    eDate.Text := DateToStr(FExpense.ExpenseDate);
  eAmount.Value := FExpense.Amount;
end;

function TedtProjectExpense.IsRequiredFilled: Boolean;
begin
  Result := False;

  if (eRubric.Text <> EmptyStr) then
    Result := True;
end;

procedure TedtProjectExpense.pmnNewRubricClick(Sender: TObject);
begin
  EditProjectRubric(DMG.qProjectBudget, FProjectId, True);
end;

procedure TedtProjectExpense.sbSaveClick(Sender: TObject);
begin
  // Validate data
  if not ValidateFields then
    Exit;

  SetRecord;

  ModalResult := mrOk;
end;

procedure TedtProjectExpense.SetExpense(Value: TProjectExpense);
begin
  if Assigned(Value) then
    FExpense := Value;
end;

procedure TedtProjectExpense.SetRecord;
begin
  FExpense.ProjectId   := FProjectId;
  FExpense.BudgetId    := FRubricId;
  FExpense.Description := eItem.Text;
  FExpense.ExpenseDate := TextToDate(eDate.Text);
  FExpense.Amount      := eAmount.Value;
end;

function TedtProjectExpense.ValidateFields: Boolean;
var
  Msgs: TStrings;
begin
  Result := True;
  Msgs := TStringList.Create;

  // Required fields
  if (FRubricId = 0) then
    Msgs.Add(Format(rsRequiredField, [rscRubric]));
  if (eAmount.Value = 0) then
    Msgs.Add(Format(rsRequiredField, [rscAmount]));

  // Dates
  if (eDate.Text <> EmptyStr) then
    ValidDate(eDate.Text, rscDate, Msgs);

  if Msgs.Count > 0 then
  begin
    Result := False;
    ValidateDlg(Msgs);
  end;
  Msgs.Free;
end;

end.

