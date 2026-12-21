unit _471_TorqueAuditForm;

{

  471 - the deck.  Three pages:

    1  every bolt on one torque-angle plot, with the pass window drawn on it
    2  only the ten that failed, and what kind of failure they are
    3  what to do with the lot, and the CSV

  Port notes (Lazarus/FPC):

    * PutText measures with TextWidth/TextHeight instead of Win32 DrawText, so
      the port does not depend on the dialogs units.
    * The author leaves Brush.Style at bsClear after painting the pass window
      outline and then calls Ellipse for each bolt.  VCL fills an ellipse whose
      pen is set and whose brush is clear; LCL draws the ring only, in the
      background colour, which would make all 72 bolts invisible.  Every dot
      therefore sets Brush.Style := bsSolid first.
    * Active page button is marked with Font.Style = [fsBold] instead of
      Font.Color, because the Windows theme draws TButton captions and ignores
      Font.Color (measured on 469).

}

{$mode delphi}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, StrUtils, Graphics, Controls, Forms,
  StdCtrls, Grids, ExtCtrls, LCLIntf, LCLType,
  IndustryDemo.Files,
  IndustryDemo.Host,
  _471_TorqueAuditScene;

const
  AudPages = 3;
  CBg = 1974824;
  CCard = 2435633;
  CInk = 15986150;
  CMuted = 10852491;
  CGrid = 10526880;
  CGood = 8431580;
  CWarn = 2584831;
  CBad = 4474623;
  CAccent = 3970800;
  CWindow = 2106152;      { the pass window fill }
  CHigh = 15376570;       { over-torque purple }
  CRelax = 7847040;       { relaxed blue }

type
  TAuditForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblPage: TLabel;
    lblDeck: TLabel;
    pnlKpi: TPanel;
    pnlK1: TPanel;
    lblK1v: TLabel;
    lblK1c: TLabel;
    pnlK2: TPanel;
    lblK2v: TLabel;
    lblK2c: TLabel;
    pnlK3: TPanel;
    lblK3v: TLabel;
    lblK3c: TLabel;
    pnlK4: TPanel;
    lblK4v: TLabel;
    lblK4c: TLabel;
    pnlNav: TPanel;
    btnP1: TButton;
    btnP2: TButton;
    btnP3: TButton;
    lblStatus: TLabel;
    pnlBody: TPanel;
    pnlP1: TPanel;
    pbPlot: TPaintBox;
    lblNote1: TLabel;
    pnlP2: TPanel;
    sgBad: TStringGrid;
    pbCount: TPaintBox;
    pnlP3: TPanel;
    memoConc: TMemo;
    btnCsv: TButton;
    lblNote3: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnPageClick(Sender: TObject);
    procedure pbPlotPaint(Sender: TObject);
    procedure pbCountPaint(Sender: TObject);
    procedure sgBadDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
    procedure btnCsvClick(Sender: TObject);
  private
    FAudit: TAuditScene;
    FPage: Integer;
    FCsv: string;
    procedure StyleGrid;
    procedure LayoutDeck;
    procedure ForceRender;
    procedure RefreshDeck;
    procedure ShowPageEx(const AIndex: Integer);
    procedure DrawPlot(ACanvas: TCanvas; const ARect: TRect);
    procedure DrawCounts(ACanvas: TCanvas; const ARect: TRect);
    function ColourOf(const ACode: string): TColor;
    procedure FillGrid;
    procedure ComposeMemo;
  public
    { the deck is laid out at 1360x900; a shorter desktop only trims the
      body panel, so the pages are checked against the body they got }
    function PageFits: Boolean;
    procedure Boot;
    procedure ShowPage(const AIndex: Integer);
    function SavePages(const ADir: string): Integer;
    function TotalControls: Integer;
    function ExportCsv: string;
    function SaveWindow(const AFile: string): Boolean;
    function UiTree: string;
    property Scene: TAuditScene read FAudit;
  end;

var
  AuditForm: TAuditForm;

implementation

{$R *.lfm}

{ ------------------------------------------------------------------ helpers }

procedure PutText(ACanvas: TCanvas; const ARect: TRect; const AText: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean;
  const AAlign: TAlignment);
var
  W, H, X, Y: Integer;
begin
  ACanvas.Brush.Style := bsClear;
  ACanvas.Font.Name := 'Microsoft YaHei UI';
  ACanvas.Font.Size := ASize;
  ACanvas.Font.Color := AColor;
  ACanvas.Font.Charset := DEFAULT_CHARSET;
  if ABold then
    ACanvas.Font.Style := [fsBold]
  else
    ACanvas.Font.Style := [];
  W := ACanvas.TextWidth(AText);
  H := ACanvas.TextHeight('Ag');
  X := ARect.Left;
  if AAlign = taCenter then
    X := ARect.Left + (ARect.Right - ARect.Left - W) div 2
  else if AAlign = taRightJustify then
    X := ARect.Right - W;
  Y := ARect.Top + (ARect.Bottom - ARect.Top - H) div 2;
  ACanvas.TextOut(X, Y, AText);
end;

function RectOf(const ALeft, ATop, AWidth, AHeight: Integer): TRect;
begin
  Result := Rect(ALeft, ATop, ALeft + AWidth, ATop + AHeight);
end;

{ ------------------------------------------------------------------- layout }

procedure TAuditForm.FormResize(Sender: TObject);
begin
  LayoutDeck;
  ForceRender;
end;

function TAuditForm.TotalControls: Integer;

  function Walk(const AControl: TControl): Integer;
  var
    I: Integer;
  begin
    Result := 1;
    if AControl is TWinControl then
      for I := 0 to TWinControl(AControl).ControlCount - 1 do
        Result := Result + Walk(TWinControl(AControl).Controls[I]);
  end;

var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ComponentCount - 1 do
    if Components[I] is TControl then
      Result := Result + Walk(TControl(Components[I]));
end;

function TAuditForm.PageFits: Boolean;
var
  I, J: Integer;
  P: TPanel;
begin
  Result := (pnlBody.ClientHeight > 0) and (pnlBody.ClientWidth > 0);
  if not Result then
    Exit;
  for I := 0 to pnlBody.ControlCount - 1 do
    if pnlBody.Controls[I] is TPanel then
      begin
        P := TPanel(pnlBody.Controls[I]);
        { only a page that is on screen has been laid out; LCL leaves the
          client-aligned pages that are not visible at their design width }
        if not P.Visible then
          Continue;
        for J := 0 to P.ControlCount - 1 do
          if (P.Controls[J].Left + P.Controls[J].Width > pnlBody.ClientWidth) or
             (P.Controls[J].Top + P.Controls[J].Height > pnlBody.ClientHeight) then
            Result := False;
      end;
end;

procedure TAuditForm.LayoutDeck;
var
  Cw, Ch, Avail, GridH, Card, X, Last: Integer;

  { one KPI card: the number on top, its caption under it, both card-width-30 }
  procedure PlaceCard(const APanel, AValue, ACaption: TControl; const AWidth: Integer);
  begin
    APanel.SetBounds(X, 8, AWidth, 72);
    AValue.SetBounds(14, 6, AWidth - 30, 36);
    ACaption.SetBounds(14, 44, AWidth - 30, 18);
    Inc(X, AWidth + 8);
  end;

begin
  { The author lays every page out at 1360x900 with dead coordinates.  A 1280
    desktop leaves the body 76 px shorter and 80 px narrower, so the pages are
    re-derived from the client size - the same arithmetic, written against
    ClientWidth/ClientHeight, and exactly the design values at 1360x900. }
  Cw := ClientWidth;
  Ch := ClientHeight;
  if (Cw <= 0) or (Ch <= 0) then
    Exit;

  pnlNav.Width := Cw;
  pnlKpi.Width := Cw;
  lblStatus.Width := Cw - 470;
  { the page counter and the deck name are pinned to the right edge at 1360
    (1176 + 168 = 1344, a 16 px margin) and would run off a 1280 canvas }
  lblPage.SetBounds(Cw - 184, lblPage.Top, 168, lblPage.Height);
  lblDeck.SetBounds(Cw - 184, lblDeck.Top, 168, lblDeck.Height);

  { four KPI cards, 14 px in, 8 px apart, 14 px out; at 1360 that is 326 x 3
    plus the 330 the author gave the verdict card }
  Last := Cw - 28 - 24;
  Card := Last * 326 div 1308;
  X := 14;
  PlaceCard(pnlK1, lblK1v, lblK1c, Card);
  PlaceCard(pnlK2, lblK2v, lblK2c, Card);
  PlaceCard(pnlK3, lblK3v, lblK3c, Card);
  PlaceCard(pnlK4, lblK4v, lblK4c, Last - Card * 3);
  { the page counter and the deck name are pinned to the right edge at 1360
    (1176 + 168 = 1344, a 16 px margin) and would run off a 1280 canvas }
  lblPage.SetBounds(Cw - 184, lblPage.Top, 168, lblPage.Height);
  lblDeck.SetBounds(Cw - 184, lblDeck.Top, 168, lblDeck.Height);

  { the body is whatever the three fixed bands leave }
  Avail := Ch - 216;
  if Avail < 120 then
    Avail := 120;
  pnlBody.Realign;

  { page 1: plot above, note under it }
  pnlP1.Width := pnlBody.ClientWidth;
  pnlP1.Height := pnlBody.ClientHeight;
  pbPlot.SetBounds(12, 8, pnlBody.ClientWidth - 24, Avail - 88);
  lblNote1.SetBounds(14, Avail - 72, pnlBody.ClientWidth - 30, 20);

  { page 2: grid on top, counts under it, 372:240 split of what is left }
  pnlP2.Width := pnlBody.ClientWidth;
  pnlP2.Height := pnlBody.ClientHeight;
  GridH := (Avail - 72) * 372 div 612;
  sgBad.SetBounds(12, 8, pnlBody.ClientWidth - 24, GridH);
  pbCount.SetBounds(12, 20 + GridH, pnlBody.ClientWidth - 24, Avail - 72 - GridH);

  { page 3: memo, button and note pinned to the bottom of the body }
  pnlP3.Width := pnlBody.ClientWidth;
  pnlP3.Height := pnlBody.ClientHeight;
  memoConc.SetBounds(12, 8, 900, Avail - 128);
  btnCsv.SetBounds(12, Avail - 106, 190, 34);
  lblNote3.SetBounds(216, Avail - 98, 900, 22);
end;

procedure TAuditForm.Boot;
begin
  FAudit.Prepare;
  FillGrid;
  StyleGrid;
  ComposeMemo;
  ShowPageEx(0);
end;

procedure TAuditForm.FormCreate(Sender: TObject);
begin
  FAudit := TAuditScene.Create;
  FPage := 0;
  LayoutDeck;
  Boot;
end;

procedure TAuditForm.FormDestroy(Sender: TObject);
begin
  FAudit.Free;
end;

procedure TAuditForm.StyleGrid;
var
  I: Integer;
begin
  sgBad.Font.Name := 'Microsoft YaHei UI';
  sgBad.Font.Size := 10;
  sgBad.Font.Color := CInk;
  sgBad.Color := CCard;
  sgBad.FixedColor := CBg;
  sgBad.RowHeights[0] := 32;
  for I := 1 to sgBad.RowCount - 1 do
    sgBad.RowHeights[I] := 30;
end;

procedure TAuditForm.ForceRender;
begin
  if FPage = 0 then
    pbPlot.Invalidate
  else if FPage = 1 then
    begin
      pbCount.Invalidate;
      sgBad.Invalidate;
    end;
end;

procedure TAuditForm.RefreshDeck;
var
  S: TAuditScene;
begin
  S := FAudit;
  lblK1v.Caption := IntToStr(S.BadCount) + ' / ' + IntToStr(AudBolts);
  lblK1c.Caption := '不过判据的螺栓';
  lblK2v.Caption := IntToStr(S.CodeCount('SHORT-ANGLE'));
  lblK2c.Caption := '扭矩到了但角度不够（二次打）';
  lblK3v.Caption := IntToStr(S.CodeCount('RELAXED'));
  lblK3c.Caption := '24 h 后夹紧力掉了的';
  lblK4v.Caption := S.Verdict;
  lblK4c.Caption := '判定：有假紧就不放行';
  if S.Verdict = 'REJECT LOT' then
    lblK4v.Font.Color := CBad
  else if S.Verdict = 'REWORK' then
    lblK4v.Font.Color := CWarn
  else
    lblK4v.Font.Color := CGood;
  lblStatus.Caption := Format('峰值 %.0f±%.0f Nm，转角 %.0f..%.0f 度，残余 ≥ %.0f%% 峰值；%d 颗不过',
    [AudTarget, AudTol, AudAngleLo, AudAngleHi, AudResidualMin * 100, S.BadCount]);
end;

procedure TAuditForm.ShowPageEx(const AIndex: Integer);
begin
  FPage := AIndex;
  pnlP1.Visible := AIndex = 0;
  pnlP2.Visible := AIndex = 1;
  pnlP3.Visible := AIndex = 2;
  lblPage.Caption := Format('PAGE %d / %d', [AIndex + 1, AudPages]);
  { the theme paints the button caption itself and ignores Font.Color, so the
    active page is marked with weight instead of colour }
  btnP1.Font.Color := CMuted;
  btnP2.Font.Color := CMuted;
  btnP3.Font.Color := CMuted;
  btnP1.Font.Style := [];
  btnP2.Font.Style := [];
  btnP3.Font.Style := [];
  case AIndex of
    0: begin btnP1.Font.Color := CAccent; btnP1.Font.Style := [fsBold]; end;
    1: begin btnP2.Font.Color := CAccent; btnP2.Font.Style := [fsBold]; end;
    2: begin btnP3.Font.Color := CAccent; btnP3.Font.Style := [fsBold]; end;
  end;
  RefreshDeck;
  ForceRender;
end;

procedure TAuditForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TAuditForm.btnPageClick(Sender: TObject);
begin
  ShowPageEx((Sender as TButton).Tag);
end;

function TAuditForm.ColourOf(const ACode: string): TColor;
begin
  if ACode = 'LOW-TORQUE' then
    Result := CBad
  else if ACode = 'HIGH-TORQUE' then
    Result := CHigh
  else if ACode = 'SHORT-ANGLE' then
    Result := CWarn
  else if ACode = 'RELAXED' then
    Result := CRelax
  else
    Result := CGood;
end;

{ -------------------------------------------------------------- page 1 plot }

procedure TAuditForm.DrawPlot(ACanvas: TCanvas; const ARect: TRect);
var
  I, X0, Y0, Wd, Ht, Px, Py, Gx, Gy: Integer;
  B: TBolt;
  R: TRect;

  function Sx(const AAngle: Double): Integer;
  begin
    Result := X0 + Round(AAngle / 150 * Wd);
  end;

  function Sy(const ATorque: Double): Integer;
  begin
    Result := Y0 + Ht - Round((ATorque - 70) / 100 * Ht);
  end;

begin
  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  X0 := ARect.Left + 70;
  Y0 := ARect.Top + 48;
  Wd := ARect.Width - 150;
  Ht := ARect.Height - 110;

  { the pass window }
  R := Rect(Sx(AudAngleLo), Sy(AudTarget + AudTol), Sx(AudAngleHi), Sy(AudTarget - AudTol));
  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := CWindow;
  ACanvas.Pen.Style := psClear;
  ACanvas.FillRect(R);
  ACanvas.Pen.Style := psSolid;
  ACanvas.Brush.Style := bsSolid;   { LCL needs a solid brush with a bare pen }
  ACanvas.Brush.Color := CWindow;
  ACanvas.Pen.Color := CGood;
  ACanvas.Pen.Width := 2;
  ACanvas.Rectangle(R);
  ACanvas.Pen.Width := 1;
  PutText(ACanvas, RectOf(R.Left + 8, R.Top + 4, 240, 18), '合格窗口', 9, CGood, True, taLeftJustify);

  { grid and axis labels }
  ACanvas.Pen.Style := psSolid;
  ACanvas.Pen.Color := CGrid;
  ACanvas.Pen.Width := 1;
  for I := 0 to 5 do
    begin
      Gy := Sy(70 + I * 20);
      ACanvas.MoveTo(X0, Gy);
      ACanvas.LineTo(X0 + Wd, Gy);
      PutText(ACanvas, RectOf(X0 - 54, Gy - 9, 48, 18), Format('%.0f', [70 + I * 20.0]), 8,
        CMuted, False, taRightJustify);
    end;
  for I := 0 to 5 do
    begin
      Gx := Sx(I * 30);
      ACanvas.MoveTo(Gx, Y0);
      ACanvas.LineTo(Gx, Y0 + Ht);
      PutText(ACanvas, RectOf(Gx - 30, Y0 + Ht + 6, 60, 18), Format('%.0f', [I * 30.0]), 8,
        CMuted, False, taCenter);
    end;
  PutText(ACanvas, RectOf(X0, Y0 + Ht + 24, Wd, 18), '转角（度，过贴合点之后）', 9, CMuted, False, taCenter);
  PutText(ACanvas, RectOf(ARect.Left + 8, Y0 - 26, 240, 18), '峰值扭矩 Nm', 9, CMuted, False, taLeftJustify);

  { one dot per bolt, colour = verdict.  The brush has to be solid: PutText and
    the window outline both leave it clear, and LCL would draw only a ring in
    the background colour. }
  for I := 0 to AudBolts - 1 do
    begin
      B := FAudit.Bolt[I];
      Px := Sx(B.Angle);
      Py := Sy(B.Torque);
      ACanvas.Brush.Style := bsSolid;
      ACanvas.Brush.Color := ColourOf(B.Code);
      ACanvas.Pen.Color := CBg;
      ACanvas.Pen.Width := 1;
      ACanvas.Ellipse(Px - 5, Py - 5, Px + 5, Py + 5);
    end;

  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Top, ARect.Width - 24, 18),
    '72 颗螺栓的扭矩-转角；落在绿框外的不一定都坏，但每一颗都要有说法',
    9, CMuted, False, taLeftJustify);
  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Bottom - 26, ARect.Width - 24, 20),
    '红 = 扭矩不够 · 紫 = 超扭 · 黄 = 角度不够（二次打） · 蓝 = 24 h 后松弛 · 绿 = 合格',
    9, CMuted, False, taLeftJustify);
end;

procedure TAuditForm.pbPlotPaint(Sender: TObject);
begin
  DrawPlot(pbPlot.Canvas, pbPlot.ClientRect);
end;

{ ------------------------------------------------------------ page 2 counts }

procedure TAuditForm.DrawCounts(ACanvas: TCanvas; const ARect: TRect);
const
  Cap: array [0 .. 4] of string = ('OK', 'LOW-TORQUE', 'HIGH-TORQUE', 'SHORT-ANGLE', 'RELAXED');
var
  I, X0, Y0, Wd, Ht, Y, Len, MaxV: Integer;
  Cnt: array [0 .. 4] of Integer;
  S: TAuditScene;
begin
  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := CBg;
  ACanvas.FillRect(ARect);
  S := FAudit;
  MaxV := 1;
  for I := 0 to 4 do
    begin
      Cnt[I] := S.CodeCount(Cap[I]);
      if Cnt[I] > MaxV then
        MaxV := Cnt[I];
    end;

  X0 := ARect.Left + 150;
  Y0 := ARect.Top + 28;
  Wd := ARect.Width - 300;
  Ht := ARect.Height - 70;
  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Top, ARect.Width - 24, 18),
    '按判据分组：同一批里坏法不一样，处理方式也不一样', 9, CMuted, False, taLeftJustify);

  for I := 0 to 4 do
    begin
      Y := Y0 + I * (Ht div 5);
      PutText(ACanvas, RectOf(ARect.Left + 14, Y, 130, 22), Cap[I], 9,
        ColourOf(Cap[I]), I = 0, taLeftJustify);
      Len := Round(Cnt[I] / MaxV * Wd);
      if Len > 0 then
        begin
          ACanvas.Brush.Style := bsSolid;
          ACanvas.Brush.Color := ColourOf(Cap[I]);
          ACanvas.Pen.Style := psClear;
          ACanvas.Rectangle(X0, Y + 2, X0 + Len, Y + 20);
          ACanvas.Pen.Style := psSolid;
        end;
      PutText(ACanvas, RectOf(X0 + Len + 8, Y, 90, 22),
        Format('%d 颗', [Cnt[I]]), 9, CInk, False, taLeftJustify);
    end;

  PutText(ACanvas, RectOf(ARect.Left + 12, ARect.Bottom - 24, ARect.Width - 24, 20),
    'LOW 和 SHORT 是没夹紧，要重打；HIGH 是过头，要换件；RELAXED 是夹紧力自己掉了，要查垫片',
    9, CMuted, False, taLeftJustify);
end;

procedure TAuditForm.pbCountPaint(Sender: TObject);
begin
  DrawCounts(pbCount.Canvas, pbCount.ClientRect);
end;

{ ------------------------------------------------------------ page 2 grid }

procedure TAuditForm.FillGrid;
const
  Head: array [0 .. 6] of string = ('螺栓号', '峰值 Nm', '转角 度', '残余 Nm', '残余/峰值', '判据', '现场说法');
var
  I, Row: Integer;
  B: TBolt;
begin
  sgBad.ColCount := 7;
  sgBad.RowCount := FAudit.BadCount + 1;
  sgBad.ColWidths[0] := 100;
  sgBad.ColWidths[1] := 120;
  sgBad.ColWidths[2] := 110;
  sgBad.ColWidths[3] := 120;
  sgBad.ColWidths[4] := 120;
  sgBad.ColWidths[5] := 150;
  sgBad.ColWidths[6] := 424;
  for I := 0 to 6 do
    sgBad.Cells[I, 0] := Head[I];
  Row := 0;
  for I := 0 to AudBolts - 1 do
    begin
      B := FAudit.Bolt[I];
      if B.Code = 'OK' then
        Continue;
      Inc(Row);
      sgBad.Cells[0, Row] := Format('%02d', [B.Id]);
      sgBad.Cells[1, Row] := Format('%.1f', [B.Torque]);
      sgBad.Cells[2, Row] := Format('%.1f', [B.Angle]);
      sgBad.Cells[3, Row] := Format('%.1f', [B.Residual]);
      sgBad.Cells[4, Row] := Format('%.2f', [B.Residual / Max(1E-6, B.Torque)]);
      sgBad.Cells[5, Row] := B.Code;
      sgBad.Cells[6, Row] := B.Note;
    end;
end;

procedure TAuditForm.sgBadDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  S: string;
  TC: TColor;
  H, X, Y: Integer;
begin
  S := sgBad.Cells[ACol, ARow];
  sgBad.Canvas.Brush.Style := bsSolid;
  sgBad.Canvas.Brush.Color := CCard;
  if ARow = 0 then
    sgBad.Canvas.Brush.Color := CBg;
  sgBad.Canvas.FillRect(Rect);
  TC := CInk;
  if (ARow > 0) and (ACol = 5) then
    TC := ColourOf(S);
  sgBad.Canvas.Font.Color := TC;
  sgBad.Canvas.Font.Name := 'Microsoft YaHei UI';
  sgBad.Canvas.Font.Size := 10;
  if ACol = 5 then
    sgBad.Canvas.Font.Style := [fsBold]
  else
    sgBad.Canvas.Font.Style := [];
  InflateRect(Rect, -6, 0);
  H := sgBad.Canvas.TextHeight('Ag');
  X := Rect.Left;
  Y := Rect.Top + (Rect.Bottom - Rect.Top - H) div 2;
  { clip so a long note cannot bleed into the next column }
  SelectClipRgn(sgBad.Canvas.Handle, 0);
  with Rect do
    IntersectClipRect(sgBad.Canvas.Handle, Left, Top, Right, Bottom);
  sgBad.Canvas.TextOut(X, Y, S);
  SelectClipRgn(sgBad.Canvas.Handle, 0);
  sgBad.Canvas.Font.Style := [];
end;

{ ---------------------------------------------------------------- page 3 text }

procedure TAuditForm.ComposeMemo;
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add('471 拧紧扭矩三判据');
    L.Add('');
    L.AddStrings(FAudit.Report);
    L.Add('');
    L.Add('三条判据为什么要一起看');
    L.Add('只看峰值：二次打能打出好看的扭矩，但螺栓根本没转，夹紧力是假的。');
    L.Add('只看角度：有的螺栓转角漂亮，扭矩却超了，螺纹已经在屈服。');
    L.Add('都不看残余：拧完就松的那几颗，扳手上的读数完全正常。');
    L.Add('');
    L.Add('现在该做什么');
    L.Add(FAudit.Verdict + '：' + FAudit.VerdictText);
    memoConc.Lines.Assign(L);
  finally
    L.Free;
  end;
end;

procedure TAuditForm.btnCsvClick(Sender: TObject);
var
  P: string;
begin
  P := ExportCsv;
  lblNote3.Caption := '已导出：' + ExtractFileName(P);
  lblNote3.Font.Color := CGood;
end;

function TAuditForm.ExportCsv: string;
var
  L: TStringList;
  I: Integer;
  B: TBolt;
begin
  L := TStringList.Create;
  try
    L.Add('bolt,torque_nm,angle_deg,residual_nm,residual_ratio,code,note');
    for I := 0 to AudBolts - 1 do
      begin
        B := FAudit.Bolt[I];
        L.Add(Format('%d,%.1f,%.1f,%.1f,%.3f,%s,%s',
          [B.Id, B.Torque, B.Angle, B.Residual, B.Residual / Max(1E-6, B.Torque),
           B.Code, B.Note]));
      end;
    L.Add(Format('summary,bolts=%d,bad=%d,verdict=%s', [AudBolts, FAudit.BadCount, FAudit.Verdict]));
    FCsv := DemoOutFile('rows', '.csv');
    L.SaveToFile(FCsv);
  finally
    L.Free;
  end;
  Result := FCsv;
end;

{ -------------------------------------------------------------- diagnostics }

function TAuditForm.UiTree: string;

  procedure Walk(const AControl: TControl; const ADepth: Integer; const L: TStrings);
  var
    I: Integer;
    V: string;
  begin
    if AControl.Visible then
      V := 'vis'
    else
      V := 'hid';
    L.Add(StringOfChar(' ', ADepth * 2) + AControl.Name + ' ' + AControl.ClassName +
      Format(' L%d T%d W%d H%d ', [AControl.Left, AControl.Top, AControl.Width,
      AControl.Height]) + V);
    if AControl is TWinControl then
      for I := 0 to TWinControl(AControl).ControlCount - 1 do
        Walk(TWinControl(AControl).Controls[I], ADepth + 1, L);
  end;

var
  I: Integer;
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d body %dx%d', [ClientWidth, ClientHeight,
      pnlBody.ClientWidth, pnlBody.ClientHeight]));
    { walk Self.Controls once: iterating Components[] as well would print every
      child twice, because a control is both owned by the form and parented }
    for I := 0 to ControlCount - 1 do
      Walk(Controls[I], 1, L);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

function TAuditForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TAuditForm.SavePages(const ADir: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to AudPages - 1 do
    begin
      ShowPageEx(I);
      Application.ProcessMessages;
      Sleep(80);
      if SaveWindow(IncludeTrailingPathDelimiter(ADir) +
        ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
        Format('_page%d.png', [I + 1])) then
        Inc(Result);
    end;
end;

end.
