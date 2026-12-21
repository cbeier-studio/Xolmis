{ Xolmis About dialog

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

unit udlg_about;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, Buttons, Clipbrd, lclintf, LazDark,
  ModernDivider, ModernHyperlink, ModernPanel, ModernBitButton;

type

  { TdlgAbout }

  TdlgAbout = class(TForm)
    imgMasterSponsor: TImage;
    imgMasterSponsor1: TImage;
    lblAppVersion: TLabel;
    lblPlatinumSponsor: TLabel;
    iButtons: TImageList;
    iButtonsDark: TImageList;
    linkClementsVersion: TModernHyperlink;
    linkLicense: TModernHyperlink;
    linkPrivacy: TModernHyperlink;
    linkThirdParty: TModernHyperlink;
    linkWebsite: TModernHyperlink;
    pAppVersion: TLabel;
    pBottom: TModernPanel;
    pClements: TModernPanel;
    pClementsVersion: TLabel;
    pSponsors: TPanel;
    lblAppName: TLabel;
    lblAppDescription: TLabel;
    lblAppCopyright: TLabel;
    pTitle: TPanel;
    pVersion: TModernPanel;
    pContent: TPanel;
    sbClose: TModernBitButton;
    sbCopy: TModernBitButton;
    procedure FormShow(Sender: TObject);
    procedure imgMasterSponsor1Click(Sender: TObject);
    procedure imgMasterSponsorClick(Sender: TObject);
    procedure linkLicenseClick(Sender: TObject);
    procedure linkPrivacyClick(Sender: TObject);
    procedure linkThirdPartyClick(Sender: TObject);
    procedure sbCopyClick(Sender: TObject);
  private
    published
    procedure ApplyDarkMode;
    private
  public

  end;

var
  dlgAbout: TdlgAbout;

implementation

uses
  utils_global, utils_taxonomy, utils_autoupdate, utils_themes;

{$R *.lfm}

{ TdlgAbout }

procedure TdlgAbout.ApplyDarkMode;
begin
  EventBus.Publish(evThemeStateCapture);
  pTitle.Color := ActiveTheme.Background.SolidBase;
  //pContent.Color := clVioletBG1Dark;

  lblAppName.Font.Color := ActiveTheme.Interactive.WindowTitle;

  pAppVersion.Font.Color := ActiveTheme.Foreground.TextPrimary;
  pClementsVersion.Font.Color := ActiveTheme.Interactive.WindowTitle;

  sbCopy.Images := iButtonsDark;
end;

procedure TdlgAbout.FormShow(Sender: TObject);
begin
  if IsDark then
    ApplyDarkMode;

  pAppVersion.Caption := GetBuildInfoAsString;

  pClementsVersion.Caption := FloatToStr(ReadTaxonomyVersion);
  //pIocVersion.Caption := xSettings.IocVersion;
  //pCbroVersion.Caption := xSettings.CbroVersion;
end;

procedure TdlgAbout.imgMasterSponsor1Click(Sender: TObject);
begin
  OpenURL('https://www.savebrasil.org.br');
end;

procedure TdlgAbout.imgMasterSponsorClick(Sender: TObject);
begin
  OpenURL('https://www.alianzadelpastizal.org.br');
end;

procedure TdlgAbout.linkLicenseClick(Sender: TObject);
begin
  OpenHelp(HELP_LICENSE);
end;

procedure TdlgAbout.linkPrivacyClick(Sender: TObject);
begin
  OpenHelp(HELP_PRIVACY);
end;

procedure TdlgAbout.linkThirdPartyClick(Sender: TObject);
begin
  OpenHelp(HELP_THIRD_PARTY);
end;

procedure TdlgAbout.sbCopyClick(Sender: TObject);
var
  sAbout: TStringList;
begin
  sAbout := TStringList.Create;
  with sAbout do
  begin
    Add(lblAppName.Caption);
    //Add(lblAppDescription.Caption);
    Add(lblAppCopyright.Caption);
    Add(lblAppVersion.Caption + ' ' + pAppVersion.Caption);
    Add(linkClementsVersion.Caption + ' ' + pClementsVersion.Caption);
    //Add(lblIocVersion.Caption + ' ' + pIocVersion.Caption);
    //Add(lblCbroVersion.Caption + ' ' + pCbroVersion.Caption);
  end;
  Clipboard.AsText := sAbout.Text;
  ModalResult := mrClose;
end;

end.

