{ Xolmis Loading dialog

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

unit udlg_loading;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ModernProgressRing, ModernLabel,
  BCFluentProgressRing;

type

  { TdlgLoading }

  TdlgLoading = class(TForm)
    lblLoading: TModernLabel;
    ringProgress: TModernProgressRing;
    procedure FormShow(Sender: TObject);
    procedure BackupProgress(Sender: TObject; Remaining, PageCount: integer);
    procedure ZipperProgress(Sender: TObject; const Pct: Double);
  private
    published
    procedure ApplyDarkMode;
    private
    function GetMin: Integer;
    function GetMax: Integer;
    function GetProgress: Integer;
    procedure SetMin(aValue: Integer);
    procedure SetMax(aValue: Integer);
    procedure SetProgress(aValue: Integer);
  public
    procedure UpdateProgress(const aMessage: String; aPercent: Integer);

    property Max: Integer read GetMax write SetMax;
    property Min: Integer read GetMin write SetMin;
    property Progress: Integer read GetProgress write SetProgress;
  end;

var
  dlgLoading: TdlgLoading;

implementation

uses
  utils_system, utils_themes;

{$R *.lfm}

{ TdlgLoading }

procedure TdlgLoading.FormShow(Sender: TObject);
begin
  {$IFDEF MSWINDOWS}
  SetRoundedCorners(Self.Handle, rcOn);
  {$ENDIF}

  ApplyDarkMode;
end;

function TdlgLoading.GetMax: Integer;
begin
  Result := ringProgress.Max;
end;

function TdlgLoading.GetMin: Integer;
begin
  Result := ringProgress.Min;
end;

function TdlgLoading.GetProgress: Integer;
begin
  Result := ringProgress.Position;
end;

procedure TdlgLoading.SetMax(aValue: Integer);
begin
  ringProgress.Max := aValue;
end;

procedure TdlgLoading.SetMin(aValue: Integer);
begin
  ringProgress.Min := aValue;
end;

procedure TdlgLoading.SetProgress(aValue: Integer);
begin
  ringProgress.Position := aValue;
end;

procedure TdlgLoading.ApplyDarkMode;
begin
  CaptureLightThemeState;
end;

procedure TdlgLoading.BackupProgress(Sender: TObject; Remaining, PageCount: integer);
begin
  ringProgress.Position := 100 * (Remaining - PageCount) div PageCount;
  Application.ProcessMessages;
end;

procedure TdlgLoading.UpdateProgress(const aMessage: String; aPercent: Integer);
begin
  lblLoading.Caption := aMessage;
  if aPercent < 0 then
  begin
    ringProgress.Indeterminate := True;
  end
  else
  begin
    ringProgress.Indeterminate := False;
    ringProgress.Position := aPercent;
  end;
  Application.ProcessMessages;
end;

procedure TdlgLoading.ZipperProgress(Sender: TObject; const Pct: Double);
begin
  ringProgress.Position := Round(Pct);
  Application.ProcessMessages;
end;

end.

