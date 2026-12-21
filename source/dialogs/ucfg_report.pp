{ Xolmis Report Settings dialog

  Copyright (C) 2026 Christian Beier <hello@christianbeier.studio>

  This source is free software; you can redistribute it and/or modify it under the terms of the GNU General
  Public License as published by the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied
  warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with this program.  If not,
  see <https://www.gnu.org/licenses/>.
}

unit ucfg_report;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, Buttons, LazDark, xrs_core,
  LCLType, ModernButtonPanel, ModernButtonGroup, ModernComboBox, ModernPanel, ModernLabel, data_types;

type

  { TdlgReportSettings }

  TdlgReportSettings = class(TForm)
    bgPageOrientation: TModernButtonGroup;
    bgPageSize: TModernButtonGroup;
    bgTheme: TModernButtonGroup;
    cbGroupingField: TModernComboBox;
    cbReportProfile: TModernComboBox;
    lblColorTheme: TModernLabel;
    lblGroupingField: TModernLabel;
    lblPageOrientation: TModernLabel;
    lblPageSize: TModernLabel;
    lblReportProfile: TModernLabel;
    pBottom: TModernButtonPanel;
    pClient: TPanel;
    pColorTheme: TModernPanel;
    pGroupingField: TModernPanel;
    pPageOrientation: TModernPanel;
    pPageSize: TModernPanel;
    pReportProfile: TModernPanel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure pBottomOKButtonClick(Sender: TObject);
  private
    FTableType: TTableType;
    FPageSize: TXRSPageSize;
    FPageOrientation: TXRSOrientation;
    FHasGroupingFields: Boolean;
    FGroupingField: String;
    FReportProfile: String;
    FColorTheme: TXolmisReportTheme;
    published
    procedure ApplyDarkMode;
    private
    procedure GetSettings;
    procedure LoadProfiles;
    procedure SetSettings;
  public
    property TableType: TTableType read FTableType write FTableType;
    property PageSize: TXRSPageSize read FPageSize write FPageSize default xpsA4;
    property PageOrientation: TXRSOrientation read FPageOrientation write FPageOrientation default xpoLandscape;
    property HasGroupingFields: Boolean read FHasGroupingFields write FHasGroupingFields default False;
    property GroupingField: String read FGroupingField write FGroupingField;
    { Name of the report profile (see TTableSchema.ReportProfiles); empty shows all columns. }
    property ReportProfile: String read FReportProfile write FReportProfile;
    property ColorTheme: TXolmisReportTheme read FColorTheme write FColorTheme default xrtBrand;
  end;

var
  dlgReportSettings: TdlgReportSettings;

implementation

uses
  utils_locale, utils_global, utils_themes, data_schema;

{$R *.lfm}

{ TdlgReportSettings }

procedure TdlgReportSettings.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);

end;

procedure TdlgReportSettings.FormCreate(Sender: TObject);
var
  Btn: TModernButtonGroupItem;
begin
  with bgPageSize do
  begin
    Items.Clear;
    Btn := Items.Add;
    Btn.Caption := 'A4';
    Btn := Items.Add;
    Btn.Caption := rsPageSizeLetter;
  end;

  with bgPageOrientation do
  begin
    Items.Clear;
    Btn := Items.Add;
    Btn.Caption := rsPageOrientationLandscape;
    Btn := Items.Add;
    Btn.Caption := rsPageOrientationPortrait;
  end;

  with bgTheme do
  begin
    Items.Clear;
    Btn := Items.Add;
    Btn.Caption := rsReportThemeColored;
    Btn := Items.Add;
    Btn.Caption := rsReportThemeGrayscale;
  end;
end;

procedure TdlgReportSettings.LoadProfiles;
var
  ATableSchema: TTableSchema;
  I: Integer;
begin
  cbReportProfile.Items.Clear;
  ATableSchema := nil;
  if Assigned(DBSchema) then
    ATableSchema := DBSchema.GetTable(FTableType);

  if Assigned(ATableSchema) and (ATableSchema.ReportProfiles.Count > 0) then
  begin
    // Index 0 is "all columns"; profile i is at index i + 1
    cbReportProfile.Items.Add(rsReportProfileAll);
    for I := 0 to ATableSchema.ReportProfiles.Count - 1 do
      cbReportProfile.Items.Add(ATableSchema.ReportProfiles[I].Caption);
  end;
  pReportProfile.Visible := cbReportProfile.Items.Count > 0;
end;

procedure TdlgReportSettings.pBottomOKButtonClick(Sender: TObject);
begin
  SetSettings;
end;

procedure TdlgReportSettings.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  pGroupingField.Visible := FHasGroupingFields;
  LoadProfiles;

  GetSettings;
end;

procedure TdlgReportSettings.GetSettings;
var
  ATableSchema: TTableSchema;
  I: Integer;
begin
  cbReportProfile.ItemIndex := -1;
  if cbReportProfile.Items.Count > 0 then
  begin
    cbReportProfile.ItemIndex := 0;
    ATableSchema := DBSchema.GetTable(FTableType);
    if Assigned(ATableSchema) and (FReportProfile <> EmptyStr) then
      for I := 0 to ATableSchema.ReportProfiles.Count - 1 do
        if SameText(ATableSchema.ReportProfiles[I].Name, FReportProfile) then
        begin
          cbReportProfile.ItemIndex := I + 1;
          Break;
        end;
  end;
  case FPageSize of
    xpsA4:      bgPageSize.ItemIndex := 0;
    xpsLetter:  bgPageSize.ItemIndex := 1;
  end;
  case FPageOrientation of
    xpoLandscape: bgPageOrientation.ItemIndex := 0;
    xpoPortrait:  bgPageOrientation.ItemIndex := 1;
  end;
  if FGroupingField <> EmptyStr then
    cbGroupingField.ItemIndex := cbGroupingField.Items.IndexOf(FGroupingField)
  else
    cbGroupingField.Clear;
  case FColorTheme of
    xrtBrand: bgTheme.ItemIndex := 0;
    xrtPrint: bgTheme.ItemIndex := 1;
  end;
end;

procedure TdlgReportSettings.SetSettings;
var
  ATableSchema: TTableSchema;
begin
  FReportProfile := EmptyStr;
  if cbReportProfile.ItemIndex > 0 then
  begin
    ATableSchema := DBSchema.GetTable(FTableType);
    if Assigned(ATableSchema) and (cbReportProfile.ItemIndex <= ATableSchema.ReportProfiles.Count) then
      FReportProfile := ATableSchema.ReportProfiles[cbReportProfile.ItemIndex - 1].Name;
  end;
  FPageSize := TXRSPageSize(bgPageSize.ItemIndex);
  FPageOrientation := TXRSOrientation(bgPageOrientation.ItemIndex);
  if FHasGroupingFields then
    FGroupingField := cbGroupingField.Text
  else
    FGroupingField := EmptyStr;
  FColorTheme := TXolmisReportTheme(bgTheme.ItemIndex);
end;

end.
