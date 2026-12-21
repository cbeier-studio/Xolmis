{ Xolmis Progress dialog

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

unit udlg_progress;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls, ExtCtrls, Buttons, ModernProgressBar,
  ModernLabel, ModernButtonPanel, ModernPanel, LazDark;

type

  { TdlgProgress }

  TdlgProgress = class(TForm)
    iButtons: TImageList;
    iButtonsDark: TImageList;
    lblTitle: TModernLabel;
    lStatus: TModernLabel;
    PBar: TModernProgressBar;
    pBottom: TModernButtonPanel;
    pClient: TModernPanel;
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormShow(Sender: TObject);
    procedure pBottomCancelButtonClick(Sender: TObject);
  private
    sTitle, sText: String;
    vMin, vMax, vPosition: Integer;
    bAllowCancel, bIndeterminate: Boolean;
    published
    procedure ApplyDarkMode;
    private
    procedure SetTitle(aTitle: String);
    procedure SetText(aText: String);
    procedure SetMin(aMin: Integer);
    procedure SetMax(aMax: Integer);
    procedure SetPosition(aValue: Integer);
    procedure SetAllowCancel(aValue: Boolean);
    procedure SetIndeterminate(aValue: Boolean);
  public
    property Title: String read sTitle write SetTitle;
    property Text: String read sText write SetText;
    property Min: Integer read vMin write SetMin default 0;
    property Max: Integer read vMax write SetMax default 100;
    property Position: Integer read vPosition write SetPosition default 0;
    property AllowCancel: Boolean read bAllowCancel write SetAllowCancel default True;
    property Indeterminate: Boolean read bIndeterminate write SetIndeterminate default False;
  end;

var
  dlgProgress: TdlgProgress;

implementation

uses utils_global, utils_themes;

{$R *.lfm}

{ TdlgProgress }

procedure TdlgProgress.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  lblTitle.Font.Color := ActiveTheme.Interactive.WindowTitle;

  pBottom.Images := iButtonsDark;
end;

procedure TdlgProgress.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
end;

procedure TdlgProgress.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;
end;

procedure TdlgProgress.pBottomCancelButtonClick(Sender: TObject);
begin
  stopProcess := True;
end;

procedure TdlgProgress.SetTitle(aTitle: String);
begin
  sTitle := aTitle;
  lblTitle.Caption := sTitle;
  Application.ProcessMessages;
end;

procedure TdlgProgress.SetText(aText: String);
begin
  sText := aText;
  lStatus.Caption := sText;
  Application.ProcessMessages;
end;

procedure TdlgProgress.SetMin(aMin: Integer);
begin
  vMin := aMin;
  PBar.Min := vMin;
end;

procedure TdlgProgress.SetMax(aMax: Integer);
begin
  vMax := aMax;
  PBar.Max := vMax;
end;

procedure TdlgProgress.SetPosition(aValue: Integer);
begin
  if aValue < vMin then
    aValue := vMin;
  if aValue > vMax then
    aValue := vMax;

  vPosition := aValue;
  PBar.Position := vPosition;
  Application.ProcessMessages;
end;

procedure TdlgProgress.SetAllowCancel(aValue: Boolean);
begin
  bAllowCancel := aValue;
  pBottom.Visible := bAllowCancel;
end;

procedure TdlgProgress.SetIndeterminate(aValue: Boolean);
begin
  bIndeterminate := aValue;
  PBar.Indeterminate := bIndeterminate;
end;

end.

