{ Xolmis Delimited File Settings dialog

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

unit ucfg_delimiters;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, Buttons, ToggleSwitch, ModernPanel,
  ModernBitButton, ModernLabel, ModernSwitch, ModernEdit, ModernComboBox, atshapelinebgra, BCPanel;

type

  { TcfgDelimiters }

  TcfgDelimiters = class(TForm)
    btnHelp: TModernBitButton;
    cbDecimalSeparator: TModernComboBox;
    cbDelimiter: TModernComboBox;
    eOther: TModernEdit;
    lblDecimalSeparator: TModernLabel;
    lblDelimiter: TModernLabel;
    lblHaveHeader: TModernLabel;
    lblQuotedAsText: TModernLabel;
    lblTitleFields: TModernLabel;
    lblTitleNumbers: TModernLabel;
    pBottom: TModernPanel;
    pDecimalSeparator: TModernPanel;
    pDelimiter: TModernPanel;
    pHaveHeader: TModernPanel;
    pClient: TPanel;
    pQuotedAsText: TModernPanel;
    sbCancel: TModernBitButton;
    sbOK: TModernBitButton;
    tsHaveHeader: TModernSwitch;
    tsQuotedAsText: TModernSwitch;
    procedure btnHelpClick(Sender: TObject);
    procedure cbDelimiterSelect(Sender: TObject);
    procedure FormKeyPress(Sender: TObject; var Key: char);
    procedure FormShow(Sender: TObject);
    procedure sbOKClick(Sender: TObject);
  private
    FDelimiter, FDecimalSeparator: Char;
    FQuotedAsText, FHaveHeader: Boolean;
    published
    procedure ApplyDarkMode;
    private
    procedure SetQuotedAsText(aValue: Boolean);
    procedure SetDelimiter(aValue: Char);
    procedure SetDecimalSeparator(aValue: Char);
    procedure SetHaveHeader(aValue: Boolean);
  public
    property QuotedAsText: Boolean read FQuotedAsText write FQuotedAsText default False;
    property Delimiter: Char read FDelimiter write FDelimiter default ';';
    property DecimalSeparator: Char read FDecimalSeparator write FDecimalSeparator default ',';
    property HaveHeader: Boolean read FHaveHeader write FHaveHeader default True;
  end;

var
  cfgDelimiters: TcfgDelimiters;

implementation

uses utils_global, utils_locale, utils_themes;

{$R *.lfm}

{ TcfgDelimiters }

procedure TcfgDelimiters.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  lblTitleFields.Font.Color := clVioletFG1Dark;
  lblTitleNumbers.Font.Color := clVioletFG1Dark;
end;

procedure TcfgDelimiters.btnHelpClick(Sender: TObject);
begin
  OpenHelp(HELP_EXPORTING_DATA);
end;

procedure TcfgDelimiters.cbDelimiterSelect(Sender: TObject);
begin
  eOther.Visible := cbDelimiter.ItemIndex = 3;
end;

procedure TcfgDelimiters.FormKeyPress(Sender: TObject; var Key: char);
begin
  { CANCEL = Esc }
  if (Key = #27) then
  begin
    GravaStat(Name, TComponent(Sender).Name, 'Esc');
    {$IFDEF DEBUG}
    LogDebug('HOTKEY: Esc');
    {$ENDIF}
    Key := #0;
    ModalResult := mrCancel;
  end;
end;

procedure TcfgDelimiters.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  // Get values from settings
  FHaveHeader := xSettings.HaveHeader;
  FQuotedAsText := xSettings.QuotedAsText;
  FDelimiter := xSettings.Delimiter;
  FDecimalSeparator := xSettings.DecimalSeparator;

  // Translate comboboxes' items
  cbDelimiter.Items.Clear;
  cbDelimiter.Items.Add(rsDelimiterSemicolon);
  cbDelimiter.Items.Add(rsDelimiterComma);
  cbDelimiter.Items.Add(rsDelimiterTab);
  cbDelimiter.Items.Add(rsDelimiterOther);
  cbDecimalSeparator.Items.Clear;
  cbDecimalSeparator.Items.Add(rsDecimalSeparatorComma);
  cbDecimalSeparator.Items.Add(rsDecimalSeparatorPeriod);

  // Load values in UI
  tsQuotedAsText.Checked := FQuotedAsText;

  case FDelimiter of
    ';': cbDelimiter.ItemIndex := 0;
    ',': cbDelimiter.ItemIndex := 1;
    #9 : cbDelimiter.ItemIndex := 2;
  else
    cbDelimiter.ItemIndex := 3;
    eOther.Visible := True;
    eOther.Text := FDelimiter;
  end;

  tsHaveHeader.Checked := FHaveHeader;

  case FDecimalSeparator of
    ',': cbDecimalSeparator.ItemIndex := 0;
    '.': cbDecimalSeparator.ItemIndex := 1;
  end;

end;

procedure TcfgDelimiters.sbOKClick(Sender: TObject);
var
  cOther: Char;
  sOther: String;
begin
  GravaStat(Name, TComponent(Sender).Name, 'click');

  { Double quoted values as text }
  FQuotedAsText := tsQuotedAsText.Checked;
  { Delimiter }
  cOther := #0;
  if (cbDelimiter.ItemIndex = 3) and (Length(Trim(eOther.Text)) > 0) then
  begin
    sOther := eOther.Text;
    cOther := sOther[1];
  end;
  case cbDelimiter.ItemIndex of
    0: FDelimiter := ';'; { semicolon }
    1: FDelimiter := ','; { comma }
    2: FDelimiter := #9;  { <Tab> }
    3: FDelimiter := cOther;   { other delimiter }
  end;
  { Decimal separator }
  case cbDecimalSeparator.ItemIndex of
    0: FDecimalSeparator := ',';  { comma }
    1: FDecimalSeparator := '.';  { period/point }
  end;
  { Have a header line with column names }
  FHaveHeader := tsHaveHeader.Checked;

  xSettings.HaveHeader := FHaveHeader;
  xSettings.QuotedAsText := FQuotedAsText;
  xSettings.DelimiterIndex := cbDelimiter.ItemIndex;
  xSettings.Delimiter := FDelimiter;
  xSettings.DecimalSeparator := FDecimalSeparator;
  xSettings.SaveToFile;

  ModalResult := mrOK;
end;

procedure TcfgDelimiters.SetQuotedAsText(aValue: Boolean);
begin
  FQuotedAsText := aValue;
  tsQuotedAsText.Checked := FQuotedAsText;
end;

procedure TcfgDelimiters.SetDelimiter(aValue: Char);
begin
  FDelimiter := aValue;
  case FDelimiter of
    ';': cbDelimiter.ItemIndex := 0;
    ',': cbDelimiter.ItemIndex := 1;
    #9 : cbDelimiter.ItemIndex := 2;
  else
    cbDelimiter.ItemIndex := 3;
    eOther.Visible := True;
    eOther.Text := FDelimiter;
  end;
end;

procedure TcfgDelimiters.SetDecimalSeparator(aValue: Char);
begin
  FDecimalSeparator := aValue;
  case FDecimalSeparator of
    ',': cbDecimalSeparator.ItemIndex := 0;
    '.': cbDecimalSeparator.ItemIndex := 1;
  end;
end;

procedure TcfgDelimiters.SetHaveHeader(aValue: Boolean);
begin
  FHaveHeader := aValue;
  tsHaveHeader.Checked := FHaveHeader;
end;

end.

