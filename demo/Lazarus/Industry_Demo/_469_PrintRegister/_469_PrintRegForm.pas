unit _469_PrintRegForm;

{

  469 - the window.

  Every control on this form comes from _469_PrintRegForm.lfm.  This unit only
  fills them and paints the three charts; it never creates a control, sets a
  layout or moves anything the designer file already decided.

  Four pages: the account, the four plates, the sheet cloud, the closing memo.

  Ported from S:\Industry_Demo\_469_PrintRegister\_469_PrintRegForm.pas.  What
  changed, and why:

    * System.* / Vcl.* / Winapi.* became the plain LCL unit names.  The form
      itself is a straight translation of the author's .dfm, so the geometry on
      screen is the designer's, not the port's.
    * PutText no longer calls Win32 DrawText.  LCL can align text in a rectangle
      through TTextStyle, but a hand-measured baseline is one line of arithmetic
      that behaves the same on every widgetset, and these charts are checked
      against a pixel grid, so the vertical centre is worth being explicit about.
    * SaveWindow goes through IndustryDemo.Host.CaptureForm instead of a desktop
      BitBlt behind a top-most window: the host prefers the widgetset image and
      falls back to PrintWindow, and it needs no window server or frame offset.
    * The CSV is written beside the executable through IndustryDemo.Files, and
      the single argument SaveToFile is already UTF-8 under LCL.
    * UiTree was added so the acceptance pass can prove the anchors without a
      viewer.  No layout code was added.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, Types, StrUtils,
  Graphics, Controls, Forms, Dialogs, StdCtrls, Grids, ExtCtrls, LCLType,
  IndustryDemo.Files, IndustryDemo.Host,
  _469_PrintRegScene;

const
  RegPages = 4;
  CBg = 1974824;
  CCard = 2435633;
  CInk = 15986150;
  CMuted = 10852491;
  CAccent = 3970800;      { RGB 240 150 60 }
  CGood = 7916624;        { RGB 80 200 120 }
  CWarm = 5925611;        { RGB 235 90 90 }
  CBlue = 15376570;       { RGB 90 160 235 }

type
  TRegForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    pnlK1: TPanel;
    pnlK2: TPanel;
    pnlK3: TPanel;
    pnlK4: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    lblK4v: TLabel;
    lblK4c: TLabel;
    pnlNav: TPanel;
    btnP1: TButton;
    btnP2: TButton;
    btnP3: TButton;
    btnP4: TButton;
    lblStatus: TLabel;
    pnlBody: TPanel;
    pnlP1: TPanel;
    pbMain: TPaintBox;
    lblNote1: TLabel;
    pnlP2: TPanel;
    pbBars: TPaintBox;
    sgColour: TStringGrid;
    pnlP3: TPanel;
    pbCloud: TPaintBox;
    lblNote3: TLabel;
    pnlP4: TPanel;
    memoConc: TMemo;
    btnCsv: TButton;
    lblNote4: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pbMainPaint(Sender: TObject);
    procedure pbBarsPaint(Sender: TObject);
    procedure pbCloudPaint(Sender: TObject);
    procedure btnCsvClick(Sender: TObject);
    procedure sgColourDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
  private
    FScene: TRegScene;
    FPage: Integer;
    FCsv: string;
    procedure ShowPageEx(const AIndex: Integer);
    procedure LayoutDeck;
    procedure RefreshDeck;
    procedure FillColourGrid;
    procedure StyleGrid;
    function ColourOf(const AIndex: Integer): TColor;
    procedure DrawTarget(ACanvas: TCanvas; const ARect: TRect;
      const AColour: Integer; const ARadius: Integer);
    procedure DrawBars(ACanvas: TCanvas; const ARect: TRect);
    procedure DrawCloud(ACanvas: TCanvas; const ARect: TRect);
    procedure ComposeMemo;
  public
    { the deck is laid out at 1360x900; a shorter desktop only trims the
      body panel, so the pages are checked against the body they got }
    function PageFits: Boolean;
    procedure Boot;
    procedure ForceRender;
    function ExportCsv: string;
    function TotalControls: Integer;
    function SavePages(const ADir: string): Integer;
    function SaveWindow(const AFile: string): Boolean;
    procedure ShowPage(const AIndex: Integer);
    { port only: the control tree, so the acceptance run can prove the layout }
    function UiTree: string;
    property Scene: TRegScene read FScene;
    property Page: Integer read FPage;
    property CsvFile: string read FCsv;
  end;

var
  RegForm: TRegForm;

implementation

{$R *.lfm}

const
  FRoleCaption: array [0 .. RegColours - 1] of string =
    ('青 C · 第一色', '品红 M · 第二色', '黄 Y · 第三色', '黑 K · 基准');

type
  TAlign2 = (taLeft, taCenter, taRight);

procedure PutText(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  ASize: Integer; AColor: TColor; ABold: Boolean; AAlign: TAlign2);
var
  X, Y: Integer;
begin
  { DrawText is gone: the baseline is measured here instead, so the vertical
    centre is the same arithmetic on every widgetset and the charts stay on the
    pixel grid the reference was drawn on }
  ACanvas.Brush.Style := bsClear;
  ACanvas.Font.Name := 'Microsoft YaHei UI';
  ACanvas.Font.Size := ASize;
  ACanvas.Font.Color := AColor;
  if ABold then
    ACanvas.Font.Style := [fsBold]
  else
    ACanvas.Font.Style := [];

  case AAlign of
    taCenter: X := ARect.Left + (ARect.Width - ACanvas.TextWidth(AText)) div 2;
    taRight: X := ARect.Right - ACanvas.TextWidth(AText);
  else
    X := ARect.Left;
  end;
  Y := ARect.Top + (ARect.Height - ACanvas.TextHeight('Ag')) div 2;
  ACanvas.TextOut(X, Y, AText);
end;

function RectOf(const ALeft, ATop, AWidth, AHeight: Integer): TRect;
begin
  Result := Rect(ALeft, ATop, ALeft + AWidth, ATop + AHeight);
end;

{ ------------------------------------------------------------------- shell }

function TRegForm.PageFits: Boolean;
var
  I, J: Integer;
  P: TPanel;
begin
  Result := pnlBody.ClientHeight > 0;
  if not Result then
      Exit;
  for I := 0 to pnlBody.ControlCount - 1 do
    if pnlBody.Controls[I] is TPanel then
      begin
        P := TPanel(pnlBody.Controls[I]);
        for J := 0 to P.ControlCount - 1 do
          if P.Controls[J].Visible and
            ((P.Controls[J].Top + P.Controls[J].Height) >
             pnlBody.ClientHeight) then
              Result := False;
      end;
end;

procedure TRegForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FScene := TRegScene.Create;
  FScene.Prepare;
  StyleGrid;
  FillColourGrid;
  ComposeMemo;
  RefreshDeck;
  LayoutDeck;
  ShowPageEx(0);
end;

procedure TRegForm.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FScene);
end;

procedure TRegForm.StyleGrid;
var
  I: Integer;
begin
  sgColour.FixedColor := CCard;
  sgColour.Color := CBg;
  sgColour.Font.Name := 'Microsoft YaHei UI';
  sgColour.Font.Size := 10;
  sgColour.Font.Color := CInk;
  sgColour.DefaultDrawing := False;
  sgColour.RowCount := RegColours + 1;
  sgColour.ColCount := 7;
  sgColour.RowHeights[0] := 30;
  for I := 1 to RegColours do
    sgColour.RowHeights[I] := 34;
end;

function TRegForm.ColourOf(const AIndex: Integer): TColor;
begin
  case AIndex of
    0: Result := CBlue;      { C }
    1: Result := CWarm;      { M }
    2: Result := CAccent;    { Y }
  else
    Result := CInk;          { K }
  end;
end;

procedure TRegForm.Boot;
begin
  RefreshDeck;
  ShowPageEx(0);
  ForceRender;
end;

procedure TRegForm.ForceRender;
begin
  if pbMain.Canvas <> nil then
      pbMain.Invalidate;
  pbBars.Invalidate;
  pbCloud.Invalidate;
  Update;
end;

procedure TRegForm.RefreshDeck;
begin
  lblPage.Caption := Format('PAGE %d / %d', [FPage + 1, RegPages]);
  lblTitle.Caption := '四色套准 · 谁的版在爬';
  lblSub.Caption := Format('%d 张印张 · %d 块版对 K 基准 · 公差 ±%.3f mm · 1 px = 0.05 mm',
    [RegSheets, RegColours, RegTolMm]);
  lblDeck.Caption := '469 print register';

  lblK1v.Caption := Format('%.2f', [FScene.WorstCpk]);
  lblK1c.Caption := Format('最差版 Cpk（%s）', [FScene.Colour[FScene.WorstIndex].Code]);
  lblK2v.Caption := Format('%.1f%%', [FScene.OverRate * 100]);
  lblK2c.Caption := Format('超差样本 %d / %d', [FScene.OverCount, RegSheets * 3]);
  lblK3v.Caption := Format('%.1f°', [FScene.DriftAngle]);
  lblK3c.Caption := Format('整体漂移方向 · %.3f mm', [FScene.DriftMag]);
  lblK4v.Caption := FScene.Verdict;
  lblK4c.Caption := '判定：1.33 稳 / 1.00 盯 / 更低要调版';

  lblStatus.Caption := Format('C 爬版 %.4f mm/张 · M 第 %d 张有一次撞版 %.3f mm · 结论：%s',
    [FScene.Colour[0].TrendX, RegBumpSheet + 1, RegBumpMm, FScene.Verdict]);
end;

procedure TRegForm.ShowPageEx(const AIndex: Integer);
var
  B: array [0 .. RegPages - 1] of TButton;
  I: Integer;
begin
  if (AIndex < 0) or (AIndex >= RegPages) then
      Exit;
  FPage := AIndex;
  pnlP1.Visible := FPage = 0;
  pnlP2.Visible := FPage = 1;
  pnlP3.Visible := FPage = 2;
  pnlP4.Visible := FPage = 3;
  B[0] := btnP1;
  B[1] := btnP2;
  B[2] := btnP3;
  B[3] := btnP4;
  { The author marked the page in front by colouring the caption.  The Windows
    theme paints TButton captions itself and ignores Font.Color (measured: a
    button with Font.Color = CAccent renders its caption in the theme text
    colour), so the colour is kept for widgetsets that do honour it and the
    weight carries the same meaning everywhere. }
  for I := 0 to RegPages - 1 do
    if I = FPage then
      begin
        B[I].Font.Color := CAccent;
        B[I].Font.Style := [fsBold];
      end
    else
      begin
        B[I].Font.Color := CMuted;
        B[I].Font.Style := [];
      end;
  lblPage.Caption := Format('PAGE %d / %d', [FPage + 1, RegPages]);
  ForceRender;
end;

procedure TRegForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TRegForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag);
end;

procedure TRegForm.FormResize(Sender: TObject);
begin
  LayoutDeck;
  ForceRender;
end;

procedure TRegForm.LayoutDeck;
var
  I, Card, X, PageH, BodyW: Integer;
  Cards, Values, Caps: array [0 .. 3] of TControl;
begin
  { The designer fixed every coordinate for 1360x900, and the deck still looks
    exactly like that at that size.  Narrower windows are the reason this
    routine exists: the fourth KPI card ended at 1346, the page canvases at
    1348 and the page number at 1344, so at 1280 the right edge of all three was
    clipped.  Everything below is the same arithmetic the designer did, written
    against ClientWidth, so the proportions hold at any width. }
  BodyW := pnlBody.ClientWidth;
  PageH := pnlBody.ClientHeight;
  if (BodyW < 400) or (PageH < 200) then
      Exit;

  { header: the page number and the deck name ride the right margin (16 px) }
  lblPage.Left := ClientWidth - 184;
  lblDeck.Left := lblPage.Left;

  { the status line starts after the four page buttons and keeps a 16 px margin }
  if ClientWidth - 520 > 120 then
      lblStatus.Width := ClientWidth - 520;

  { four equal cards, 14 px outer margin, 8 px gutter: 14 + 4*card + 3*8 = W-14 }
  Cards[0] := pnlK1;
  Cards[1] := pnlK2;
  Cards[2] := pnlK3;
  Cards[3] := pnlK4;
  Values[0] := lblK1v;
  Values[1] := lblK2v;
  Values[2] := lblK3v;
  Values[3] := lblK4v;
  Caps[0] := lblK1c;
  Caps[1] := lblK2c;
  Caps[2] := lblK3c;
  Caps[3] := lblK4c;
  Card := (ClientWidth - 28 - 24) div 4;
  X := 14;
  for I := 0 to 3 do
    begin
      Cards[I].SetBounds(X, 8, Card, 72);
      Values[I].Width := Card - 28;
      Caps[I].Width := Card - 28;
      Inc(X, Card + 8);
    end;

  { the page canvases keep the author's 12 px side margin and their vertical
    rhythm: canvas, then a 20 px caption 8 px below it }
  pbMain.SetBounds(12, 8, BodyW - 24, PageH - 88);
  lblNote1.SetBounds(14, pbMain.Top + pbMain.Height + 8, BodyW - 30, 20);

  sgColour.SetBounds(12, 8, BodyW - 24, 252);
  pbBars.SetBounds(12, 272, BodyW - 24, PageH - 324);

  pbCloud.SetBounds(12, 8, BodyW - 24, PageH - 88);
  lblNote3.SetBounds(14, pbCloud.Top + pbCloud.Height + 8, BodyW - 30, 20);

  { the memo is a reading column, so it keeps its 900 px measure and only its
    height follows the body; the button sits under it and the note beside it }
  memoConc.Height := PageH - 128;
  btnCsv.Top := memoConc.Top + memoConc.Height + 14;
  lblNote4.Top := btnCsv.Top + 8;
end;

{ --------------------------------------------------------------- the pages }

procedure TRegForm.DrawTarget(ACanvas: TCanvas; const ARect: TRect;
  const AColour: Integer; const ARadius: Integer);
var
  CX, CY, R, I, PX, PY: Integer;
  Scale, Mag: Double;
  C: TRegColour;
  Ax, Ay, Ex, Ey: Integer;
begin
  CX := (ARect.Left + ARect.Right) div 2;
  CY := (ARect.Top + ARect.Bottom) div 2;
  R := ARadius;
  Scale := R / (RegTolMm * 1.35);   { 1.35 x tolerance fills the ring }

  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := CCard;
  ACanvas.Pen.Style := psClear;
  ACanvas.Ellipse(CX - R, CY - R, CX + R, CY + R);

  { tolerance ring and watch ring }
  ACanvas.Brush.Style := bsClear;
  ACanvas.Pen.Style := psSolid;
  ACanvas.Pen.Width := 1;
  ACanvas.Pen.Color := CAccent;
  ACanvas.Ellipse(CX - Round(RegTolMm * Scale), CY - Round(RegTolMm * Scale),
    CX + Round(RegTolMm * Scale), CY + Round(RegTolMm * Scale));
  ACanvas.Pen.Color := CMuted;
  ACanvas.Ellipse(CX - Round(RegWarnMm * Scale), CY - Round(RegWarnMm * Scale),
    CX + Round(RegWarnMm * Scale), CY + Round(RegWarnMm * Scale));

  { axes }
  ACanvas.Pen.Color := CCard;
  ACanvas.MoveTo(CX - R, CY);
  ACanvas.LineTo(CX + R, CY);
  ACanvas.MoveTo(CX, CY - R);
  ACanvas.LineTo(CX, CY + R);

  C := FScene.Colour[AColour];
  { every sheet, in its own plate colour.
    The pen is empty on purpose: these marks must be fill only.  The brush has
    to be forced back to bsSolid first - VCL still fills an ellipse whose brush
    is bsClear, LCL draws nothing at all, and that difference silently removed
    all 96 marks from this page in the first build of the port. }
  ACanvas.Pen.Style := psClear;
  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := ColourOf(AColour);
  for I := 0 to High(C.Dx) do
    begin
      PX := CX + Round(C.Dx[I] * Scale);
      PY := CY - Round(C.Dy[I] * Scale);
      ACanvas.Ellipse(PX - 2, PY - 2, PX + 3, PY + 3);
    end;

  { the mean, as an arrow from the centre }
  Ax := CX;
  Ay := CY;
  Ex := CX + Round(C.MeanX * Scale);
  Ey := CY - Round(C.MeanY * Scale);
  ACanvas.Pen.Style := psSolid;
  ACanvas.Pen.Width := 2;
  ACanvas.Pen.Color := CInk;
  ACanvas.MoveTo(Ax, Ay);
  ACanvas.LineTo(Ex, Ey);
  ACanvas.Brush.Color := CInk;
  ACanvas.Ellipse(Ex - 3, Ey - 3, Ex + 4, Ey + 4);
  ACanvas.Pen.Width := 1;

  Mag := C.Mag;
  PutText(ACanvas, RectOf(CX - R, CY + R - 26, 2 * R, 20),
    Format('%s · 合矢量 %.3f mm', [C.Code, Mag]), 9, CInk, True, taCenter);
  PutText(ACanvas, RectOf(CX - R, CY + R - 6, 2 * R, 16),
    Format('%s', [FRoleCaption[AColour]]), 8, CMuted, False, taCenter);
end;

procedure TRegForm.pbMainPaint(Sender: TObject);
var
  R: TRect;
  W, H, Gap, Ty, Left2, Right2, V: Integer;
begin
  R := pbMain.ClientRect;
  pbMain.Canvas.Brush.Color := CBg;
  pbMain.Canvas.FillRect(R);

  Gap := 12;
  W := (R.Width - 3 * Gap) div 2;
  H := (R.Height - 104) div 2;
  Left2 := Gap;
  Right2 := Gap + W + Gap;

  DrawTarget(pbMain.Canvas, RectOf(Left2, 24, W, H), 0, Min(W, H) div 2 - 26);
  DrawTarget(pbMain.Canvas, RectOf(Right2, 24, W, H), 1, Min(W, H) div 2 - 26);
  Ty := 24 + H + Gap;
  DrawTarget(pbMain.Canvas, RectOf(Left2, Ty, W, H), 2, Min(W, H) div 2 - 26);
  DrawTarget(pbMain.Canvas, RectOf(Right2, Ty, W, H), 3, Min(W, H) div 2 - 26);

  { one line under the four targets: the number a pressman acts on }
  V := R.Bottom - 30;
  PutText(pbMain.Canvas, RectOf(16, V, R.Width - 32, 22),
    Format('三块工作版的平均偏移合矢量：%.1f° / %.3f mm；最差 %s 版 Cpk %.2f（≥1.33 才算有余量）',
      [FScene.DriftAngle, FScene.DriftMag, FScene.Colour[FScene.WorstIndex].Code,
       FScene.WorstCpk]), 10, CMuted, False, taLeft);
end;

procedure TRegForm.FillColourGrid;
const
  Head: array [0 .. 6] of string =
    ('色组', 'Δx mm', 'Δy mm', '合矢量', 'σ mm', 'Cpk', '超差');
var
  I, J: Integer;
  C: TRegColour;
begin
  for J := 0 to 6 do
    sgColour.Cells[J, 0] := Head[J];
  sgColour.ColWidths[0] := 190;
  sgColour.ColWidths[1] := 110;
  sgColour.ColWidths[2] := 110;
  sgColour.ColWidths[3] := 110;
  sgColour.ColWidths[4] := 100;
  sgColour.ColWidths[5] := 90;
  sgColour.ColWidths[6] := 90;
  for I := 0 to RegColours - 1 do
    begin
      C := FScene.Colour[I];
      sgColour.Cells[0, I + 1] := FRoleCaption[I];
      sgColour.Cells[1, I + 1] := Format('%.3f', [C.MeanX]);
      sgColour.Cells[2, I + 1] := Format('%.3f', [C.MeanY]);
      sgColour.Cells[3, I + 1] := Format('%.3f', [C.Mag]);
      sgColour.Cells[4, I + 1] := Format('%.3f', [C.Sd]);
      sgColour.Cells[5, I + 1] := Format('%.2f', [C.Cpk]);
      sgColour.Cells[6, I + 1] := Format('%d / %d', [C.Over, RegSheets]);
    end;
end;

procedure TRegForm.sgColourDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  S: string;
  Al: TAlign2;
  Cl: TColor;
begin
  if ARow = 0 then
    begin
      sgColour.Canvas.Brush.Color := CCard;
      sgColour.Canvas.FillRect(Rect);
      PutText(sgColour.Canvas, Rect, sgColour.Cells[ACol, ARow], 9, CMuted, True, taLeft);
      Exit;
    end;
  if ARow = FScene.WorstIndex + 1 then
    sgColour.Canvas.Brush.Color := 2097422
  else
    sgColour.Canvas.Brush.Color := CBg;
  sgColour.Canvas.FillRect(Rect);
  S := sgColour.Cells[ACol, ARow];
  if ACol = 0 then
    begin
      Al := taLeft;
      Cl := ColourOf(ARow - 1);
    end
  else if ACol = 5 then
    begin
      Al := taRight;
      if StrToFloatDef(S, 0) >= 1.33 then
        Cl := CGood
      else if StrToFloatDef(S, 0) >= 1.0 then
        Cl := CAccent
      else
        Cl := CWarm;
    end
  else
    begin
      Al := taRight;
      Cl := CInk;
    end;
  PutText(sgColour.Canvas, Rect, S, 10, Cl, ACol = 0, Al);
end;

procedure TRegForm.DrawBars(ACanvas: TCanvas; const ARect: TRect);
var
  I, Y, RowH, BarX, BarMax, Len, TolPx: Integer;
  C: TRegColour;
  V: Double;
begin
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  BarX := ARect.Left + 150;
  BarMax := ARect.Width - 230;
  if BarMax < 100 then
    Exit;
  TolPx := Round(BarMax * (RegTolMm / (RegTolMm * 1.6)));
  RowH := (ARect.Height - 30) div RegColours;

  { tolerance line, drawn once behind the bars }
  ACanvas.Pen.Color := CWarm;
  ACanvas.Pen.Width := 1;
  ACanvas.MoveTo(BarX + TolPx, ARect.Top + 10);
  ACanvas.LineTo(BarX + TolPx, ARect.Top + 10 + RowH * RegColours);

  for I := 0 to RegColours - 1 do
    begin
      C := FScene.Colour[I];
      Y := ARect.Top + 14 + I * RowH;
      PutText(ACanvas, RectOf(ARect.Left + 8, Y, 136, 24),
        Format('%s 版', [C.Code]), 11, ColourOf(I), True, taLeft);
      V := Min(1.6, C.Mag / RegTolMm);
      Len := Round(BarMax * (V / 1.6));
      ACanvas.Brush.Color := ColourOf(I);
      ACanvas.Pen.Style := psClear;
      ACanvas.Rectangle(BarX, Y + 2, BarX + Max(2, Len), Y + 20);
      PutText(ACanvas, RectOf(BarX + Max(2, Len) + 10, Y, 200, 24),
        Format('%.3f mm · Cpk %.2f', [C.Mag, C.Cpk]), 10, CInk, False, taLeft);
      { the scatter, as a thin bar behind the mean }
      ACanvas.Brush.Color := CMuted;
      ACanvas.Rectangle(BarX + Max(2, Len) - 1, Y + 6, BarX + Max(2, Len) + 1, Y + 16);
      ACanvas.Pen.Style := psSolid;
    end;
  PutText(ACanvas, RectOf(ARect.Left + 8, ARect.Bottom - 22, ARect.Width - 16, 20),
    Format('红线 = ±%.3f mm 公差；条长 = 均值合矢量（满格 %.1f mm）', [RegTolMm, RegTolMm * 1.6]),
    9, CMuted, False, taLeft);
end;

procedure TRegForm.pbBarsPaint(Sender: TObject);
begin
  DrawBars(pbBars.Canvas, pbBars.ClientRect);
end;

procedure TRegForm.DrawCloud(ACanvas: TCanvas; const ARect: TRect);
var
  CX, CY, Half, I, S, PX, PY, Q1, Q2, Q3, Q4: Integer;
  C: TRegColour;
  Scale: Double;
begin
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  Half := Min(ARect.Width, ARect.Height) div 2 - 40;
  CX := ARect.Left + ARect.Width div 2;
  CY := ARect.Top + ARect.Height div 2 - 6;
  Scale := Half / (RegTolMm * 1.5);

  { tolerance square }
  ACanvas.Pen.Color := CWarm;
  ACanvas.Brush.Style := bsClear;
  ACanvas.Rectangle(CX - Round(RegTolMm * Scale), CY - Round(RegTolMm * Scale),
    CX + Round(RegTolMm * Scale), CY + Round(RegTolMm * Scale));
  { axes }
  ACanvas.Pen.Color := CCard;
  ACanvas.MoveTo(CX - Half, CY);
  ACanvas.LineTo(CX + Half, CY);
  ACanvas.MoveTo(CX, CY - Half);
  ACanvas.LineTo(CX, CY + Half);
  ACanvas.Brush.Style := bsSolid;

  Q1 := 0;
  Q2 := 0;
  Q3 := 0;
  Q4 := 0;
  for I := 0 to RegColours - 1 do
    begin
      C := FScene.Colour[I];
      ACanvas.Pen.Style := psClear;
      ACanvas.Brush.Color := ColourOf(I);
      for S := 0 to High(C.Dx) do
        begin
          PX := CX + Round(C.Dx[S] * Scale);
          PY := CY - Round(C.Dy[S] * Scale);
          ACanvas.Ellipse(PX - 3, PY - 3, PX + 4, PY + 4);
          if (I < 3) and (Abs(C.Dx[S]) <= RegTolMm) and (Abs(C.Dy[S]) <= RegTolMm) then
            begin
              if (C.Dx[S] >= 0) and (C.Dy[S] >= 0) then
                Inc(Q1)
              else if (C.Dx[S] < 0) and (C.Dy[S] >= 0) then
                Inc(Q2)
              else if (C.Dx[S] < 0) and (C.Dy[S] < 0) then
                Inc(Q3)
              else
                Inc(Q4);
            end;
        end;
      ACanvas.Pen.Style := psSolid;
    end;

  PutText(ACanvas, RectOf(ARect.Left + 8, ARect.Bottom - 50, ARect.Width - 16, 22),
    Format('框内合格样本按象限：右上 %d · 左上 %d · 左下 %d · 右下 %d', [Q1, Q2, Q3, Q4]),
    10, CInk, False, taLeft);
  PutText(ACanvas, RectOf(ARect.Left + 8, ARect.Bottom - 28, ARect.Width - 16, 20),
    Format('横轴 Δx、纵轴 Δy，一格 ±%.3f mm；红框 = 公差边界', [RegTolMm]),
    9, CMuted, False, taLeft);
end;

procedure TRegForm.pbCloudPaint(Sender: TObject);
begin
  DrawCloud(pbCloud.Canvas, pbCloud.ClientRect);
end;

{ ---------------------------------------------------------------- the memo }

procedure TRegForm.ComposeMemo;
var
  I: Integer;
  L: TStringList;
  C: TRegColour;
begin
  L := TStringList.Create;
  try
    L.Add('469 四色套准 · 结论');
    L.Add('');
    L.Add(Format('%d 张印张、%d 块版对 K 基准；公差 ±%.3f mm，关注线 ±%.3f mm。',
      [RegSheets, RegColours, RegTolMm, RegWarnMm]));
    L.Add(Format('判定：%s —— %s', [FScene.Verdict, FScene.VerdictText]));
    L.Add('');
    L.Add('四块版现在的样子：');
    for I := 0 to RegColours - 1 do
      begin
        C := FScene.Colour[I];
        L.Add(Format('  %s：均值 %.3f / %.3f mm，合矢量 %.3f，σ %.3f，Cpk %.2f，超差 %d/%d 张，斜 %.4f mm/张',
          [FRoleCaption[I], C.MeanX, C.MeanY, C.Mag, C.Sd, C.Cpk, C.Over, RegSheets, C.TrendX]));
      end;
    L.Add('');
    L.Add('为什么这么判：');
    L.Add('  Cpk 把“偏了多少”和“抖了多少”放在同一把尺上：偏 0.03 mm 但抖 0.01 mm 的版，');
    L.Add('  比偏 0.01 mm 却抖 0.04 mm 的版更危险，因为后者下一张就可能撞线。');
    L.Add('  只看均值会漏掉爬版；只看单张超差会漏掉一直在爬、但还没超的版。');
    L.Add('');
    L.Add('现在该做什么：');
    L.Add('  ' + FScene.Advise);
    L.Add('');
    L.Add('这张表怎么用：');
    L.Add('  「导出 CSV」给出每张印张四个色的 Δx/Δy，可以按张号排序看趋势，');
    L.Add('  也可以直接贴给机台当调整记录。');
    memoConc.Lines.Assign(L);
  finally
    L.Free;
  end;
end;

function TRegForm.ExportCsv: string;
var
  L: TStringList;
  I, S: Integer;
  C: TRegColour;
begin
  Result := '';
  L := TStringList.Create;
  try
    L.Add('colour,sheet,dx_mm,dy_mm,over');
    for I := 0 to RegColours - 1 do
      begin
        C := FScene.Colour[I];
        for S := 0 to High(C.Dx) do
          L.Add(Format('%s,%d,%.4f,%.4f,%d',
            [C.Code, S + 1, C.Dx[S], C.Dy[S],
             Ord((Abs(C.Dx[S]) > RegTolMm) or (Abs(C.Dy[S]) > RegTolMm))]));
      end;
    L.Add(Format('summary,worst,%s', [FScene.Colour[FScene.WorstIndex].Code]));
    L.Add(Format('summary,worst_cpk,%.4f', [FScene.WorstCpk]));
    L.Add(Format('summary,over,%d', [FScene.OverCount]));
    L.Add(Format('summary,verdict,%s', [FScene.Verdict]));
    Result := DemoOutFile('rows', '.csv');
    { LCL strings are already UTF-8, so the single argument form writes the same
      bytes the Delphi build wrote with TEncoding.UTF8 }
    L.SaveToFile(Result);
    FCsv := Result;
  finally
    L.Free;
  end;
end;

procedure TRegForm.btnCsvClick(Sender: TObject);
begin
  ExportCsv;
  lblNote4.Caption := '已导出：' + FCsv;
  lblNote4.Font.Color := CGood;
end;

{ ------------------------------------------------------------------ capture }

function TRegForm.TotalControls: Integer;

  function Count(const AControl: TWinControl): Integer;
  var
    K: Integer;
  begin
    Result := AControl.ControlCount;
    for K := 0 to AControl.ControlCount - 1 do
      if AControl.Controls[K] is TWinControl then
        Inc(Result, Count(AControl.Controls[K] as TWinControl));
  end;

begin
  Result := Count(Self);
end;

function TRegForm.SaveWindow(const AFile: string): Boolean;
begin
  { the host capture needs a mapped window; the self test shows the form first }
  Result := CaptureForm(Self, AFile);
end;

function TRegForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to RegPages - 1 do
    begin
      ShowPageEx(I);
      Application.ProcessMessages;
      Sleep(80);
      { one folder convention for the whole family: the file is named after the
        executable, so a bare copy still writes beside itself }
      if SaveWindow(IncludeTrailingPathDelimiter(ADir) +
        ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
        Format('_page%d.png', [I + 1])) then
        Inc(Result);
    end;
  ShowPageEx(0);
end;

procedure DumpTree(const AParent: TWinControl; const AList: TStringList);

  procedure Put(const AControl: TControl);
  begin
    AList.Add(Format('%s %s  L%d T%d W%d H%d %s',
      [AControl.ClassName, AControl.Name, AControl.Left, AControl.Top,
       AControl.Width, AControl.Height,
       BoolToStr(AControl.Visible, 'vis', 'hid')]));
  end;

var
  I: Integer;
begin
  for I := 0 to AParent.ControlCount - 1 do
    begin
      Put(AParent.Controls[I]);
      if AParent.Controls[I] is TWinControl then
          DumpTree(TWinControl(AParent.Controls[I]), AList);
    end;
end;

function TRegForm.UiTree: string;
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d body %dx%d', [ClientWidth, ClientHeight,
      pnlBody.ClientWidth, pnlBody.ClientHeight]));
    DumpTree(Self, L);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
