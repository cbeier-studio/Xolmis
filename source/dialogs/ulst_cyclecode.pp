{ Xolmis Molt Cycle Code Editor dialog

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

unit ulst_cyclecode;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, Buttons, LazDark, ModernPanel, ModernBitButton,
  ModernRadioGroup, ModernLabel;

type

  { TlstCycleCode }

  TlstCycleCode = class(TForm)
    lblCode: TModernLabel;
    rgFirst: TModernRadioGroup;
    pBottom: TModernPanel;
    pCode: TModernPanel;
    pContent: TPanel;
    rgThird: TModernRadioGroup;
    rgSecond: TModernRadioGroup;
    sbCancel: TModernBitButton;
    sbOK: TModernBitButton;
    procedure FormCreate(Sender: TObject);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure rgFirstSelectionChanged(Sender: TObject);
    procedure sbOKClick(Sender: TObject);
  private
    xCiclo: String;
    published
    procedure ApplyDarkMode;
    private
    function CycleCode: String;
  public
    property Ciclo: String read xCiclo write xCiclo;
  end;

var
  lstCycleCode: TlstCycleCode;

implementation

uses utils_locale, utils_global, utils_dialogs, utils_themes;

{$R *.lfm}

{ TlstCycleCode }

procedure TlstCycleCode.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);

end;

function TlstCycleCode.CycleCode: String;
var
  F, S, T: String;
begin
  Result := '';
  F := '-';
  S := '-';
  T := '-';

  case rgFirst.ItemIndex of
   -1: F := '-';
    0: F := 'U';
    1: F := 'D';
    2: F := 'F';
    3: F := 'S';
    4: F := 'T';
    5: F := '4';
    6: F := '5';
  end;
  case rgSecond.ItemIndex of
   -1: S := '-';
    0: S := 'C';
    1: S := 'P';
    2: S := 'A';
  end;
  case rgThird.ItemIndex of
   -1: T := '-';
    0: T := 'U';
    1: T := 'J';
    2: T := 'S';
    3: T := 'F';
    4: T := 'B';
    5: T := 'A';
  end;

  Result := F + S + T;
end;

procedure TlstCycleCode.FormCreate(Sender: TObject);
begin
  xCiclo := '';
end;

procedure TlstCycleCode.FormKeyPress(Sender: TObject; var Key: char);
begin
  { CANCELAR = Esc }
  if Key = #27 then
  begin
    {$IFDEF DEBUG}
    LogDebug('HOTKEY: Esc');
    {$ENDIF}
    Key := #0;
    ModalResult := mrCancel;
  end;
  { APLICAR = Enter }
  if Key = #13 then
  begin
    {$IFDEF DEBUG}
    LogDebug('HOTKEY: Enter/Return');
    {$ENDIF}
    Key := #0;
    sbOKClick(nil);
  end;
end;

procedure TlstCycleCode.FormShow(Sender: TObject);
var
  C: Char;
  // i: Integer;
begin
  if IsDark then
    ApplyDarkMode;

  rgFirst.Items.CommaText := rsMoltCycles;
  rgSecond.Items.CommaText := rsMoltings;
  rgThird.Items.CommaText := rsPlumages;

  if Length(xCiclo) > 0 then
  begin
    C := xCiclo[1];
    case C of
      '-': rgFirst.ItemIndex := -1;
      'U': rgFirst.ItemIndex := 0;
      'D': rgFirst.ItemIndex := 1;
      'F': rgFirst.ItemIndex := 2;
      'S': rgFirst.ItemIndex := 3;
      'T': rgFirst.ItemIndex := 4;
      '4': rgFirst.ItemIndex := 5;
      '5': rgFirst.ItemIndex := 6;
    end;
    C := xCiclo[2];
    case C of
      '-': rgSecond.ItemIndex := -1;
      'C': rgSecond.ItemIndex := 0;
      'P': rgSecond.ItemIndex := 1;
      'A': rgSecond.ItemIndex := 2;
    end;
    C := xCiclo[3];
    case C of
      '-': rgThird.ItemIndex := -1;
      'U': rgThird.ItemIndex := 0;
      'J': rgThird.ItemIndex := 1;
      'S': rgThird.ItemIndex := 2;
      'F': rgThird.ItemIndex := 3;
      'B': rgThird.ItemIndex := 4;
      'A': rgThird.ItemIndex := 5;
    end;
    lblCode.Caption := xCiclo;
  end;
end;

procedure TlstCycleCode.rgFirstSelectionChanged(Sender: TObject);
begin
  lblCode.Caption := CycleCode;
end;

procedure TlstCycleCode.sbOKClick(Sender: TObject);
begin
  if (rgFirst.ItemIndex < 0) or (rgSecond.ItemIndex < 0) or (rgThird.ItemIndex < 0) then
  begin
    MsgDlg('', rsCycleNotSelected, mtError);
    Exit;
  end;

  xCiclo := CycleCode;

  ModalResult := mrOK;
end;

end.

