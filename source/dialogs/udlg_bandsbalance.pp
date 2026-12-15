{ Xolmis Bands Balance dialog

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

unit udlg_bandsbalance;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, DB, SQLDB, fpcsvexport, atshapelinebgra,
  BCPanel, Grids, DBGrids, Menus, StdCtrls, Buttons, ModernPanel, ModernButton, ModernPopupMenu, xrs_renderer;

type

  { TdlgBandsBalance }

  TdlgBandsBalance = class(TForm)
    CSVExporter1: TCSVExporter;
    dbgSaldo: TDBGrid;
    dsBandsBalance: TDataSource;
    iPopup: TImageList;
    iPopupDark: TImageList;
    pmgPrint: TMenuItem;
    pmgRefresh: TMenuItem;
    pmGrid: TModernPopupMenu;
    pmgSavesAs: TMenuItem;
    pMsg: TBCPanel;
    pToolbar: TModernPanel;
    qBandsBalance: TSQLQuery;
    qBandsBalanceband_size: TStringField;
    qBandsBalancemaximo_dia: TLongintField;
    qBandsBalancemedia_dia: TFloatField;
    qBandsBalancesaldo: TLongintField;
    SaveDlg: TSaveDialog;
    sbClose: TModernButton;
    sbPrint: TModernButton;
    sbRefresh: TModernButton;
    sbShareRecords: TModernButton;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    TimerLoad: TTimer;
    procedure dbgSaldoPrepareCanvas(sender: TObject; DataCol: Integer; Column: TColumn;
      AState: TGridDrawState);
    procedure dsBandsBalanceStateChange(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure pmgPrintClick(Sender: TObject);
    procedure pmgRefreshClick(Sender: TObject);
    procedure pmgSavesAsClick(Sender: TObject);
    procedure sbCloseClick(Sender: TObject);
    procedure TimerLoadTimer(Sender: TObject);
  private
    FReportRenderer: TReportRenderer;
    MediaDiasExpedicao: Integer;
    procedure ApplyDarkMode;
    procedure UpdateButtons;
  public

  end;

var
  dlgBandsBalance: TdlgBandsBalance;

implementation

uses
  utils_locale, utils_global, utils_themes, models_users, models_access_control,
  udm_main, udlg_loading, utils_dialogs, xrs_simplelist, uDarkStyleParams;

{$R *.lfm}

{ TdlgBandsBalance }

procedure TdlgBandsBalance.TimerLoadTimer(Sender: TObject);
begin
  TimerLoad.Enabled := False;
  //pMsg.Visible := True;
  dlgLoading.Show;
  dlgLoading.UpdateProgress(rsCalculatingBandBalance, -1);

  with TSQLQuery.Create(nil) do
  try
    Database := DMM.sqlCon;
    SQL.Add('SELECT media_dias_expedicao FROM get_average_expedition_duration');
    Open;
    MediaDiasExpedicao := Fields[0].AsInteger;
    Close;
  finally
    Free;
  end;

  if qBandsBalance.Active then
    qBandsBalance.Refresh
  else
    qBandsBalance.Open;

  dlgLoading.Hide;
  //pMsg.Visible := False;

  UpdateButtons;
end;

procedure TdlgBandsBalance.UpdateButtons;
begin
  pmgSavesAs.Enabled := ActiveUser.HasPermission(PERM_BANDS_EXPORT) and not (qBandsBalance.IsEmpty);
  pmgPrint.Enabled := ActiveUser.HasPermission(PERM_BANDS_PRINT) and not (qBandsBalance.IsEmpty);

  sbShareRecords.Enabled := pmgSavesAs.Enabled;
  sbPrint.Enabled := pmgPrint.Enabled;
end;

procedure TdlgBandsBalance.FormDestroy(Sender: TObject);
begin
  TimerLoad.Enabled := False;

  qBandsBalance.Close;
  FreeAndNil(FReportRenderer);
end;

procedure TdlgBandsBalance.ApplyDarkMode;
begin
  pMsg.Background.Color := ActiveTheme.Background.CardDefault;
  pMsg.Border.Color := ActiveTheme.Border.Default;
  pMsg.FontEx.Color := ActiveTheme.Foreground.TextPrimary;
  pMsg.Color := dbgSaldo.Color;

  pmGrid.Images := iPopupDark;

  sbShareRecords.Images := iPopupDark;
  sbPrint.Images := iPopupDark;
  sbRefresh.Images := iPopupDark;
  sbClose.Images := iPopupDark;
end;

procedure TdlgBandsBalance.dbgSaldoPrepareCanvas(sender: TObject; DataCol: Integer;
  Column: TColumn; AState: TGridDrawState);
var
  BandAvgPerDay: Double;
  vSaldo: Integer;
begin
  //vSaldo := 0;
  // if Column.FieldName = 'saldo' then
  // begin
    vSaldo := dbgSaldo.Columns[1].Field.AsInteger;
    BandAvgPerDay := qBandsBalance.FieldByName('media_dia').AsFloat * MediaDiasExpedicao;
    if (vSaldo = 0) or (vSaldo < BandAvgPerDay) then
    begin
      with (Sender as TDBGrid) do
      begin
        Canvas.Font.Style := Canvas.Font.Style + [fsBold];
        if vSaldo = 0 then
        begin
          Canvas.Brush.Color := ActiveTheme.System.CriticalBG;
          Canvas.Font.Color := ActiveTheme.System.CriticalFG;
        end else
        begin
          Canvas.Brush.Color := ActiveTheme.System.CautionBG;
          Canvas.Font.Color := ActiveTheme.System.CautionFG;
        end;
      end;
    end;
  // end;
end;

procedure TdlgBandsBalance.dsBandsBalanceStateChange(Sender: TObject);
begin
  UpdateButtons;
end;

procedure TdlgBandsBalance.FormShow(Sender: TObject);
begin
  if IsDarkModeEnabled then
    ApplyDarkMode;

  TimerLoad.Enabled := True;
end;

procedure TdlgBandsBalance.pmgPrintClick(Sender: TObject);
var
  Report: TReportSimpleList;
begin
  if not ActiveUser.HasPermission(PERM_BANDS_PRINT) or not qBandsBalance.Active or qBandsBalance.IsEmpty then
    Exit;

  Report := nil;
  try
    try
      Report := TReportSimpleList.Create(qBandsBalance, rsTitleBandsBalance);
      if not Assigned(FReportRenderer) then
        FReportRenderer := TReportRenderer.Create;
      FReportRenderer.ShowPreview(Report);
    except
      on E: Exception do
      begin
        LogError(Format('Bands balance report failed (%s): %s', [E.ClassName, E.Message]));
        MsgDlg(rsTitleError, Format(rsErrorGeneratingReport, [rsTitleBandsBalance]), mtError);
      end;
    end;
  finally
    FreeAndNil(Report);
  end;
end;

procedure TdlgBandsBalance.pmgRefreshClick(Sender: TObject);
begin
  TimerLoad.Enabled := True;
end;

procedure TdlgBandsBalance.pmgSavesAsClick(Sender: TObject);
begin
  SaveDlg.InitialDir := xSettings.LastPathUsed;
  if SaveDlg.Execute then
  begin
    CSVExporter1.FileName := SaveDlg.FileName;
    CSVExporter1.Execute;
    //dbgSaldo.SaveToFile(SaveDlg.FileName);
  end;
end;

procedure TdlgBandsBalance.sbCloseClick(Sender: TObject);
begin
  ModalResult := mrClose;
end;

end.
