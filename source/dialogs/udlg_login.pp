{ Xolmis User Authentication dialog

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

unit udlg_login;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, DB, SQLDB, Forms, Controls, Graphics, Dialogs, ExtCtrls, LCLType, LazDark,
  StdCtrls, Buttons, ModernLabel, ModernEdit, ModernEditButton, ModernPanel, ModernBitButton;

type

  { TdlgLogin }

  TdlgLogin = class(TForm)
    ePassword: TModernEditButton;
    eUsername: TModernEdit;
    iButtons: TImageList;
    iButtonsDark: TImageList;
    imgLogin: TImage;
    lblLogin: TModernLabel;
    pBottom: TModernPanel;
    pClient: TModernPanel;
    sbCancel: TModernBitButton;
    sbOK: TModernBitButton;
    procedure ePasswordButtonClick(Sender: TObject);
    procedure eUsernameChange(Sender: TObject);
    procedure eUsernameKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure eUsernameKeyPress(Sender: TObject; var Key: char);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure sbOKClick(Sender: TObject);
  private
    xCodUser, uForce: Integer;
    xNome, xUser: String;
    nAdmin, LoginOK: Boolean;
    published
    procedure ApplyDarkMode;
    private
    function ValidatePassword: Boolean;
  public
    property NeedAdmin: Boolean read nAdmin write nAdmin;
    property ForceUser: Integer read uForce write uForce;
    property UserCodigo: Integer read xCodUser write xCodUser;
    property UserNome: String read xNome write xNome;
    property UserLogin: String read xUser write xUser;
  end;

var
  dlgLogin: TdlgLogin;

implementation

uses
  utils_locale, utils_global, utils_graphics, utils_themes, utils_dialogs, data_getvalue, data_consts, udm_main,
  utils_passwords;

{$R *.lfm}

{ TdlgLogin }

procedure TdlgLogin.eUsernameKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  { <ARROW DOWN> key }
  if (Key = VK_DOWN) then
  begin
    GravaStat(Name, '', 'Down');
    SelectNext(Sender as TWinControl, True, True);
    Key := 0;
  end;
  { <ARROW UP> key }
  if Key = VK_UP then
  begin
    GravaStat(Name, '', 'Up');
    Key := 0;
    SelectNext(Sender as TWinControl, False, True);
  end;
end;

procedure TdlgLogin.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  ePassword.Images := iButtonsDark;

  lblLogin.Font.Color := ActiveTheme.Interactive.WindowTitle;
end;

procedure TdlgLogin.ePasswordButtonClick(Sender: TObject);
begin
  GravaStat(Name, 'ePassword', 'buttonclick');
  TogglePassView(ePassword);
end;

procedure TdlgLogin.eUsernameChange(Sender: TObject);
begin
  { Enable/disable Login button }
  sbOK.Enabled := Length(eUsername.Text) > 0;
end;

procedure TdlgLogin.eUsernameKeyPress(Sender: TObject; var Key: char);
begin
  { <ENTER/RETURN> key }
  if (Key = #13) and (xSettings.UseEnterAsTab) then
  begin
    GravaStat(Name, '', 'Enter');
    if ePassword.Focused and SBOK.Enabled then
      SBOKClick(nil)
    else
      SelectNext(Sender as TWinControl, True, True);
    Key := #0;
  end;
  { <ESC> key }
  if Key = #27 then
  begin
    GravaStat(Name, '', 'Esc');
    Key := #0;
    ModalResult := mrCancel;
  end;
end;

procedure TdlgLogin.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Clear edits }
  eUsername.Clear;
  ePassword.Clear;

  CloseAction := caFree;
end;

procedure TdlgLogin.FormCreate(Sender: TObject);
begin
  { Load username of last login }
  if not(NeedAdmin) and (xSettings.RememberUser) then
    eUsername.Text := xSettings.LastUser;
end;

procedure TdlgLogin.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  eUsername.ReadOnly := False;

  { If it needs administrator permission }
  if NeedAdmin then
  begin
    //eUsername.ReadOnly := True;
    //eUsername.Text := 'admin';
    { yellow }
    eUsername.Font.Color := ActiveTheme.System.CautionFG;
    eUsername.Color := ActiveTheme.System.CautionBG;
    lblLogin.Caption := rsAdminUser;
    sbOK.Caption := 'OK';
  end
  else
  begin
    if ForceUser > 0 then
    begin
      { If it needs authentication of a specific user }
      eUsername.ReadOnly := True;
      eUsername.Text := GetName(TBL_USERS, COL_USER_NAME, COL_USER_ID, ForceUser);
      eUsername.Font.Color := clDefault;
      eUsername.Color := clDefault;
    end;
    sbOK.Caption := rsLoginButton;
  end;

  if (eUsername.Text <> EmptyStr) then
    ePassword.SetFocus
  else
    eUsername.SetFocus;
end;

procedure TdlgLogin.sbOKClick(Sender: TObject);
begin
  GravaStat(Name, 'sbOK', 'click');
  LoginOK := False;

  if not ValidatePassword then
    Exit;

  LoginOK := True;

  { Save settings }
  if not NeedAdmin then
    if xSettings.RememberUser then
      xSettings.LastUser := eUsername.Text;

  { Close dialog }
  if LoginOK then
    ModalResult := mrOK
  else
    ModalResult := mrCancel;
end;

function TdlgLogin.ValidatePassword: Boolean;
var
  Qry: TSQLQuery;
begin
  Result := False;
  eUsername.Text := Trim(eUsername.Text);

  { Check user }
  Qry := TSQLQuery.Create(nil);
  with Qry, SQL do
  try
    Database := DMM.sqlCon;
    Clear;
    Add('SELECT user_id, role_id, user_name, user_password FROM users');
    Add('WHERE (active_status = 1) AND (user_name = :login)');
    ParamByName('LOGIN').DataType := ftString;
    ParamByName('LOGIN').AsString := eUsername.Text;
    Open;
    if (IsEmpty) then
    begin
      LogError('User not found');
      MsgDlg(rsAuthentication, rsInvalidLogin, mtError);
      if eUsername.CanSetFocus then
        eUsername.SetFocus;
      Exit;
    end;

    if (NeedAdmin) and (FieldByName('role_id').AsInteger <> 1) then
    begin
      LogError('User is not admin');
      MsgDlg(rsAuthentication, rsUserIsNotAdmin, mtError);
      if eUsername.CanSetFocus then
        eUsername.SetFocus;
      Exit;
    end;

    if (ForceUser > 0) and (FieldByName('user_id').AsInteger <> ForceUser) then
    begin
      LogError('Forced user mismatch');
      MsgDlg(rsAuthentication, rsInvalidLogin, mtError);
      if eUsername.CanSetFocus then
        eUsername.SetFocus;
      Exit;
    end;

    { Check password }
    if (not VerifyPasswordArgon2id(ePassword.Text, FieldByName('user_password').AsString)) and
      (FieldByName('user_password').AsString <> EmptyStr) then
    begin
      LogError('Incorrect password');
      MsgDlg(rsAuthentication, rsIncorrectPassword, mtError);
      ePassword.SetFocus;
      Exit;
    end;

    UserCodigo := FieldByName('user_id').AsInteger;
    //UserNome := FieldByName('full_name').AsString;
    UserLogin := FieldByName('user_name').AsString;

    Result := True;
    Close;
  finally
    FreeAndNil(Qry);
  end;
end;

end.

