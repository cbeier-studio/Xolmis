{ Xolmis Graphics library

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

unit utils_graphics;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics, Controls, StdCtrls, ExtCtrls, ImgList, EditBtn, DateUtils, ModernEditButton,
  StrUtils, LCLIntf, LCLType;

  { Modify the graphic interface elements }
  procedure DrawDragDropOverlay(aControl: TCustomControl);
  procedure RemoveDragDropOverlay(aControl: TCustomControl);
  procedure MakeRounded(Control: TWinControl);
  procedure RoundPanels(aParentControl: TWinControl);
  procedure PaintColorBand(aColor: String; aShape: TShape; aLabel: TLabel);
  procedure SetBoldFont(AFont: TFont);
  procedure LoadGlyph(aImgLst: TCustomImageList; aIndex: Integer; aGlyph: TBitmap);
  procedure LoadIcone(aImgLst: TCustomImageList; aIndex: Integer; aIcon: TIcon);
  procedure LoadEditButton(aButtonedEdit: TEditButton; aIndex: Integer);
  //procedure UpdateHeaderCheck(aDataset: TDataset; aTabela: TTableType; aModifier: TRecordStatus;
  //  aWhere: TStrings; aColumn: TRxColumn);
  procedure TogglePassView(aEdit: TEditButton); overload;
  procedure TogglePassView(aEdit: TModernEditButton); overload;

  function TryExifStringToDateTime(const S: string; var aDateTime: TDateTime): Boolean;

  // Color treatment
  function GenerateRandomColor(const Mix: TColor = clWhite): TColor;

implementation

uses
  utils_themes, utils_locale, models_record_types;

procedure MakeRounded(Control: TWinControl);
var
  R: TRect;
  Rgn: HRGN;
begin
  R := Control.ClientRect;
  Rgn := CreateRoundRectRgn(R.Left, R.Top, R.Right, R.Bottom, 20, 20);
  SetWindowRgn(Control.Handle, Rgn, True);
  DeleteObject(Rgn);
end;

procedure RoundPanels(aParentControl: TWinControl);
var
  i: Integer;
begin
  for i := 0 to (aParentControl.ComponentCount - 1) do
    if (aParentControl.Components[i] is TPanel) then
      //if (aParentControl.Components[i] as TPanel).Visible then
        MakeRounded(aParentControl.Components[i] as TPanel);
end;

procedure PaintColorBand(aColor: String; aShape: TShape; aLabel: TLabel);
var
  Cores: array of String;
  cBrush: TColor;
begin
  if aColor = '' then
  begin
    aLabel.Caption := '';
    aShape.Brush.Style := bsClear;
    aShape.Pen.Style := psDot;
    aShape.Pen.Color := clSilver;
    Exit;
  end;

  aLabel.Caption := aColor;
  aLabel.Font.Color := clTextPrimaryLight;

  for Cores in BAND_COLORS do
  begin
    if AnsiString(Cores[0]).Equals(aColor) then
    begin
      cBrush := StringToColor(Cores[1]);
      aShape.Brush.Color := cBrush;
      aShape.Pen.Style := psSolid;
      if MatchStr(aColor, ['A', 'V', 'B', 'G', 'U', 'S', 'N']) then
        aLabel.Font.Color := clTextOnAccentPrimaryLight;

      Break;
    end;
  end;
end;

procedure SetBoldFont(AFont: TFont);
begin
  if AFont = nil then
    Exit;

  {$IFDEF MSWINDOWS}
  AFont.Name := 'Segoe UI Semibold';
  {$ELSE}
  AFont.Style := [fsBold];
  {$ENDIF}
end;

procedure LoadGlyph(aImgLst: TCustomImageList; aIndex: Integer; aGlyph: TBitmap);
var
  bmp: TBitmap;
begin
  bmp := TBitmap.Create;
  aImgLst.GetBitmap(aIndex, bmp);
  aGlyph.Assign(bmp);
  bmp.Free;
end;

procedure LoadIcone(aImgLst: TCustomImageList; aIndex: Integer; aIcon: TIcon);
var
  ico: TIcon;
begin
  ico := TIcon.Create;
  aImgLst.GetIcon(aIndex, ico);
  aIcon.Assign(ico);
  ico.Free;
end;

procedure LoadEditButton(aButtonedEdit: TEditButton; aIndex: Integer);
begin
  aButtonedEdit.ImageIndex := aIndex;
end;

//procedure UpdateHeaderCheck(aDataset: TDataset; aTabela: TTableType; aModifier: TRecordStatus;
//  aWhere: TStrings; aColumn: TRxColumn);
//var
//  nMark: Integer;
//begin
//  { DataSet is empty }
//  if (aDataset.RecordCount = 0) then
//  begin
//    aColumn.Title.ImageIndex := 6;
//    //aColumn.Title.Hint := rs_HintHeaderAllUnmarked;
//    Exit;
//  end;
//
//  nMark := MarkedCount(aTabela, aModifier, aWhere);
//
//  { All unmarked }
//  if nMark = 0 then
//  begin
//    aColumn.Title.ImageIndex := 6;
//    //aColumn.Title.Hint := rs_HintHeaderAllUnmarked;
//  end else
//  { Some marked }
//  if (nMark > 0) and (nMark < aDataset.RecordCount) then
//  begin
//    aColumn.Title.ImageIndex := 7;
//    //aColumn.Title.Hint := Format(rs_HintHeaderSomeMarked, [nMark, aDataSet.RecordCount]);
//  end else
//  { All marked }
//  if nMark = aDataset.RecordCount then
//  begin
//    aColumn.Title.ImageIndex := 8;
//    //aColumn.Title.Hint := Format(rs_HintHeaderAllMarked, [nMark]);
//  end;
//end;

procedure TogglePassView(aEdit: TEditButton);
begin
  if aEdit.EchoMode = emNormal then
  begin
    { oculta senha }
    //aEdit.PasswordChar := #$25CF;
    aEdit.EchoMode := emPassword;
    aEdit.ImageIndex := 0;
  end
  else
  begin
    { mostra senha }
    //aEdit.PasswordChar := #0;
    aEdit.EchoMode := emNormal;
    aEdit.ImageIndex := 1;
  end;
end;

procedure TogglePassView(aEdit: TModernEditButton);
begin
  if aEdit.EchoMode = emNormal then
  begin
    { oculta senha }
    //aEdit.PasswordChar := #$25CF;
    aEdit.EchoMode := emPassword;
    aEdit.ImageIndex := 0;
  end
  else
  begin
    { mostra senha }
    //aEdit.PasswordChar := #0;
    aEdit.EchoMode := emNormal;
    aEdit.ImageIndex := 1;
  end;
end;

function TryExifStringToDateTime(const S: string; var aDateTime: TDateTime): Boolean;
var
  Ano, Mes, Dia, Hora, Minuto, Segundo: Integer;
begin // '2007:09:02 02:30:49'
  Result := (Length(S) >= 19) and (S[5] = ':') and (S[8] = ':') and TryStrToInt(Copy(S, 1, 4), Ano)
    and TryStrToInt(Copy(S, 6, 2), Mes) and TryStrToInt(Copy(S, 9, 2), Dia) and
    TryStrToInt(Copy(S, 12, 2), Hora) and TryStrToInt(Copy(S, 15, 2), Minuto) and
    TryStrToInt(Copy(S, 18, 2), Segundo) and TryEncodeDateTime(Ano, Mes, Dia, Hora, Minuto, Segundo,
    0, aDateTime);
end;

function GenerateRandomColor(const Mix: TColor): TColor;
var
  Red, Green, Blue: Integer;
begin
  Red := Random(256);
  Green := Random(256);
  Blue := Random(256);

  Red := (Red + GetRValue(ColorToRGB(Mix))) div 2;
  Green := (Green + GetGValue(ColorToRGB(Mix))) div 2;
  Blue := (Blue + GetBValue(ColorToRGB(Mix))) div 2;
  Result := RGB(Red, Green, Blue);
end;

procedure DrawDragDropOverlay(aControl: TCustomControl);
var
  OverlayRect: TRect;
  HCenter, VCenter, WText, HText: Integer;
begin
  OverlayRect := aControl.ClientRect;
  with aControl.Canvas do
  begin
    SetBkMode(aControl.Canvas.Handle, TRANSPARENT);
    Brush.Style := bsSolid;
    Brush.Color := clVioletBrand1Light;
    FillRect(OverlayRect);

    Pen.Color := clVioletFGLight;
    Pen.Style := psDash;
    Pen.Width := 3;
    FrameRect(OverlayRect);

    Brush.Style := bsClear;
    Font.Color := clVioletFGLight;
    Font.Size := 12;
    Font.Style := [fsBold];
    WText := TextWidth(rsDropFilesHere);
    HText := TextHeight(rsDropFilesHere);
    HCenter := (OverlayRect.Width div 2) - (WText div 2);
    VCenter := (OverlayRect.Height div 2) - (HText div 2);
    TextOut(HCenter, VCenter, rsDropFilesHere);
  end;
end;

procedure RemoveDragDropOverlay(aControl: TCustomControl);
begin
  aControl.Invalidate;
end;

end.

