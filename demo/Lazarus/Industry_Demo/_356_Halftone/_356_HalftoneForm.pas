unit _356_HalftoneForm;

{

  Window for demo 356 - dot gain on press (LCL).

  Ported from S:\Industry_Demo\_356_Halftone\_356_HalftoneForm.pas (VCL).

  The left card is the strip itself, drawn from the synthesized grey plane: six
  patches, each labelled with the nominal dot area above and, below, the printed
  area against what the chosen route reads.  A three-tick ruler under every
  patch carries nominal, printed and read, so the gain is a length you can see
  rather than a number you have to trust.

  The right card is a tone reproduction curve: measured against printed, five
  routes, with the identity line dashed behind them so that "above the line"
  means "reads darker than it is".  Under the curve sit five bill columns, one
  per route, because a curve is only interesting once it is priced.

      header
      KPI (best route / MAE / plate remakes / money)
      +---------------------------+-------------------------+
      | the strip, six patches    | tone curve, five routes |
      | + magnified screen        | + five bill columns     |
      +---------------------------+-------------------------+
      bottom: patch picker, export, about

  Port notes:

    * the strip is a 24 bit TBitmap built through ScanLine exactly as the source
      builds it, with PByteArray dereferenced as Row^[...] (FPC does not
      auto-dereference a pointer to an array the way dcc32 does);
    * the source assigns ComboPick.ItemIndex in FormCreate, before FScene exists,
      and the change handler reads FScene on its first line.  A log probe on both
      builds shows neither dcc32 nor LCL fires OnChange at that assignment, so
      the source is not broken there; the port keeps the same order and adds a
      nil guard as cheap insurance rather than as a fix;
    * FOutDir was assigned in the source and never read again: dropped, since a
      field nobody reads is a trap for the next reader;
    * shares (0.52 / 0.44 / 0.6) are typed Double constants: an untyped real
      constant is a Single under FPC and would round the split differently from
      dcc32 at some window widths;
    * export goes through DemoWriteCsv, the capture through CaptureForm.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _356_HalftoneScene;

type
  THalftoneForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSub: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
    Cell1: TPanel;
    Cap1: TLabel;
    Val1: TLabel;
    Det1: TLabel;
    Cell2: TPanel;
    Cap2: TLabel;
    Val2: TLabel;
    Det2: TLabel;
    Cell3: TPanel;
    Cap3: TLabel;
    Val3: TLabel;
    Det3: TLabel;
    Cell4: TPanel;
    Cap4: TLabel;
    Val4: TLabel;
    Det4: TLabel;
    PanelBody: TPanel;
    CardStrip: TPanel;
    LblStripTitle: TLabel;
    LblStripTag: TLabel;
    PaintStrip: TPaintBox;
    CardCurve: TPanel;
    LblCurveTitle: TLabel;
    LblCurveTag: TLabel;
    PaintCurve: TPaintBox;
    PanelBottom: TPanel;
    LblPickCap: TLabel;
    ComboPick: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintStripPaint(Sender: TObject);
    procedure PaintCurvePaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: THalftoneScene;
    FStrip: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure BuildStrip;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawStrip(const C: TCanvas; const W, H: Integer);
    procedure DrawMagnified(const C: TCanvas; const X, Y, W, H: Integer);
    procedure DrawCurve(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  HalftoneForm356: THalftoneForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_356_Halftone';
  CfgPlates = 1400.0;
  CfgPlateCost = 860.0;
  { the strip card gets 52 percent of the body, the curve card the rest; the
    curve needs 44 percent of the card height for its plot }
  CardShare: Double = 0.52;
  CurveShare: Double = 0.44;
  { an eight point average error already means a remake on nearly every plate }
  RemakeCap: Double = 0.9;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CViolet: TColor;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1; const ADash: Boolean = False);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  if ADash then C.Pen.Style := psDash else C.Pen.Style := psSolid;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Style := psSolid;
  C.Pen.Width := 1;
end;

procedure Dot(const C: TCanvas; const X, Y, R: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Brush.Style := bsClear;
end;

function RouteColor(const ARoute: Integer): TColor;
begin
  case ARoute of
    1: Result := CBlue;
    2: Result := CGreen;
    3: Result := CAmber;
    4: Result := CViolet;
  else
    Result := CRed;
  end;
end;

function PlatesRemade(const AMae: Double): Double;
begin
  Result := CfgPlates * Min(RemakeCap, AMae / 8.0);
end;

procedure THalftoneForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('356 halftone dot gain, five routes on one strip');

  CDesk := C_(233, 232, 226);
  CCard := C_(252, 251, 248);
  CRule := C_(212, 210, 203);
  CInk := C_(34, 33, 30);
  CMuted := C_(120, 118, 112);
  CRed := C_(176, 48, 40);
  CGreen := C_(26, 106, 68);
  CBlue := C_(36, 76, 132);
  CAmber := C_(186, 124, 22);
  CViolet := C_(126, 62, 128);

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardStrip.Color := CCard;
  CardCurve.Color := CCard;

  Caption := '356 半色调网点 — 六块网屏，五把尺';
  LblTitle.Caption := '印 出 来 的 点';
  LblSub.Caption := '356 · 自建网屏（6 块，10–96%）· 印刷加 3 个点的扩大 · 五条路线对同一个真值';
  BtnClose.Caption := '关闭';

  LblStripTitle.Caption := '一 条 网 屏 条，六 块 阶 调';
  LblStripTag.Caption := '每块下面三根针＝标称 / 印出 / 读到';
  LblCurveTitle.Caption := '五 条 曲 线 对 一 条 45°';
  LblCurveTag.Caption := '横＝印出点数，纵＝读到点数；线上方＝读深了';

  LblPickCap.Caption := '放大看';
  BtnExport.Caption := '导出六块';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('10% 块（最小点）');
  ComboPick.Items.Add('20% 块');
  ComboPick.Items.Add('40% 块');
  ComboPick.Items.Add('60% 块');
  ComboPick.Items.Add('80% 块');
  ComboPick.Items.Add('96% 块（点会粘）');
  { assigned before FScene exists; the change handler in this port is guarded
    against that window, see the note there }
  ComboPick.ItemIndex := 0;
  FSel := 0;

  FStrip := Graphics.TBitmap.Create;
  FScene := THalftoneScene.Create;
  try
    FScene.Prepare;
    BuildStrip;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure THalftoneForm.BuildStrip;
var
  X, Y: Integer;
  P: PByteArray;
  G: Byte;
begin
  if FScene = nil then Exit;
  FStrip.PixelFormat := pf24bit;
  FStrip.Width := FScene.W;
  FStrip.Height := FScene.H;
  for Y := 0 to FScene.H - 1 do
    begin
      P := PByteArray(FStrip.ScanLine[Y]);
      for X := 0 to FScene.W - 1 do
        begin
          G := FScene.Grey[Y * FScene.W + X];
          P^[X * 3] := G;
          P^[X * 3 + 1] := G;
          P^[X * 3 + 2] := G;
        end;
    end;
end;

procedure THalftoneForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FStrip.Free;
end;

procedure THalftoneForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看三根针差多少，再看曲线离 45° 有多远');
end;

procedure THalftoneForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure THalftoneForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintStrip.Invalidate;
  PaintCurve.Invalidate;
  if FReady then UpdateStatus('窗口变了，网屏条按新比例重画');
  FReady := True;
end;

procedure THalftoneForm.Layout;
var
  W: Integer;
begin
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W := W div 4;
  Cell1.Width := W;
  Cell2.Width := W;
  Cell3.Width := W;
  Cell4.Width := W;
  Cell1.Left := 4;
  Cell2.Left := Cell1.Left + W + 4;
  Cell3.Left := Cell2.Left + W + 4;
  Cell4.Left := Cell3.Left + W + 4;
  { the strip needs width, the curve needs height: the split follows what each
    card has to hold }
  CardStrip.Width := Round(PanelBody.ClientWidth * CardShare);
  CardCurve.Width := PanelBody.ClientWidth - CardStrip.Width;
  CardCurve.Left := CardStrip.Width;
end;

procedure THalftoneForm.UpdateKpi;
var
  S: THalftoneScene;
  B, W, WP: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;
  W := S.WorstRoute;
  WP := S.RouteOf(B).WorstPatch;

  Cap1.Caption := '最 省 的 一 条';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := S.RouteOf(B).Name;

  Cap2.Caption := '它 的 平 均 误 差';
  Val2.Caption := FormatFloat('0.00', S.RouteOf(B).Mae) + ' 点';
  Det2.Caption := Format('最差一块标称 %.0f%%，差 %.1f 点',
    [S.NominalOf(WP), Abs(S.MeasuredOf(B, WP) - S.PrintedOf(WP))]);

  Cap3.Caption := '一 年 要 重 制 版';
  Val3.Caption := FormatFloat('#,##0', PlatesRemade(S.RouteOf(B).Mae));
  Det3.Caption := Format('共 %.0f 块版，%.0f 元/块', [CfgPlates, CfgPlateCost]);

  Cap4.Caption := '换 个 读 法 一 年 省';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('比 %s 少 %.0f 元/块', [S.RouteOf(W).Key, S.GainPerPlate]);
end;

procedure THalftoneForm.UpdateStatus(const ANote: string);
var
  S: THalftoneScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.1f  ', [S.RouteOf(I).Key, S.RouteOf(I).Mae]);
  LblStatus.Caption := Format('误差（点）：%s／纸 %.0f 墨 %.0f／%s',
    [T, S.PaperLevel, S.InkLevel, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure THalftoneForm.DrawStrip(const C: TCanvas; const W, H: Integer);
var
  S: THalftoneScene;
  I, L, T, AW, AH, KX: Integer;
  Ms, Prt, Nm: Double;
  Col: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 14;
  T := 40;
  AW := W - 28;
  AH := Round(AW * S.H / S.W);
  if AH > H div 2 - 60 then
    begin
      AH := Max(60, H div 2 - 60);
      AW := Round(AH * S.W / S.H);
    end;

  C.Brush.Color := C_(245, 244, 240);
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(L, T, L + AW, T + AH));
  C.StretchDraw(Rect(L, T, L + AW, T + AH), FStrip);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(L - 1, T - 1, L + AW + 1, T + AH + 1);

  for I := 0 to 5 do
    begin
      Ms := S.MeasuredOf(S.BestRoute, I);
      Prt := S.PrintedOf(I);
      Nm := S.NominalOf(I);
      KX := L + Round((S.PatchX0(I) + 90) / S.W * AW);
      Say(C, KX - 30, T - 18, Format('标称 %.0f%%', [Nm]), 9, CMuted);
      if Abs(Ms - Prt) <= 1.0 then Col := CGreen
      else if Abs(Ms - Prt) <= 3.0 then Col := CAmber
      else Col := CRed;
      Say(C, KX - 34, T + AH + 6, Format('印 %.1f · 读 %.1f', [Prt, Ms]), 9, Col);
      { three needles on one short ruler: nominal, printed, read }
      Seg(C, KX - 30, T + AH + 30, KX + 30, T + AH + 30, CRule, 1);
      Seg(C, KX - 30 + Round(Nm * 0.6), T + AH + 25,
        KX - 30 + Round(Nm * 0.6), T + AH + 35, CInk, 2);
      Seg(C, KX - 30 + Round(Prt * 0.6), T + AH + 25,
        KX - 30 + Round(Prt * 0.6), T + AH + 35, CRed, 2);
      Seg(C, KX - 30 + Round(Min(Double(100), Ms) * 0.6), T + AH + 25,
        KX - 30 + Round(Min(Double(100), Ms) * 0.6), T + AH + 35,
        RouteColor(S.BestRoute), 2);
    end;

  Say(C, L, T + AH + 46, Format('黑＝标称，红＝印出的 %.1f 点，彩针＝%s 读到的点数',
    [S.PrintedOf(0), S.RouteOf(S.BestRoute).Key]), 9, CMuted);

  DrawMagnified(C, L, T + AH + 72, Min(AW, 320), H - (T + AH + 72) - 6);
end;

procedure THalftoneForm.DrawMagnified(const C: TCanvas; const X, Y, W, H: Integer);
var
  S: THalftoneScene;
  PX, PY, Cell, Zoom, L, T, N, R: Integer;
  G: Byte;
begin
  S := FScene;
  if (S = nil) or (W < 60) or (H < 60) then Exit;
  L := X;
  T := Y;
  Cell := 8;
  N := Cell * 5;
  { fill what the card gives, capped so a dot stays a shape }
  Zoom := Max(2, Min(W div N, 12));
  if Zoom > (H - 22) div N then Zoom := Max(2, (H - 22) div N);

  for PY := 0 to N - 1 do
    for PX := 0 to N - 1 do
      begin
        G := S.Grey[(S.PatchY0 + 2 + PY) * S.W + S.PatchX0(FSel) + 2 + PX];
        { C_ gives the same bit layout as Delphi's RGB(), which LCL does not
          export as a function }
        Box(C, L + PX * Zoom, T + PY * Zoom, L + PX * Zoom + Zoom,
          T + PY * Zoom + Zoom, C_(G, G, G));
      end;
  C.Pen.Color := CRule;
  C.Brush.Style := bsClear;
  C.Rectangle(L, T, L + N * Zoom, T + N * Zoom);
  { the circle R4 would put on a dot, at the median diameter it measured }
  R := Round(S.DotDiaOf(FSel) * Zoom / 2);
  if R > 0 then
    begin
      C.Pen.Color := CRed;
      C.Ellipse(L + Zoom * (Cell div 2) + Zoom div 2 - R,
        T + Zoom * (Cell div 2) + Zoom div 2 - R,
        L + Zoom * (Cell div 2) + Zoom div 2 + R,
        T + Zoom * (Cell div 2) + Zoom div 2 + R);
    end;
  Say(C, L, T + N * Zoom + 4, Format('放大 %dx · 8 px 网目 · %d 个点 · 中位直径 %.1f px',
    [Zoom, S.DotsOf(FSel), S.DotDiaOf(FSel)]), 9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure THalftoneForm.DrawCurve(const C: TCanvas; const W, H: Integer);
var
  S: THalftoneScene;
  I, K, L, T, CW, CH, PX, PY, BillH, BarW, MaxBill, Best: Integer;
  X, Y: Integer;
  V: Double;
  Col: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 46;
  T := 44;
  CW := W - 116;
  CH := Round(H * CurveShare);
  Best := S.BestRoute;

  Box(C, L, T, L + CW, T + CH, C_(250, 249, 246));
  Seg(C, L, T + CH, L + CW, T, CRule, 1, True);
  Say(C, L + CW - 82, T + 4, '45° 无扩大', 9, CMuted);
  Seg(C, L, T, L, T + CH, CRule, 1);
  Seg(C, L, T + CH, L + CW, T + CH, CRule, 1);
  for K := 0 to 4 do
    begin
      Seg(C, L + Round(K * 25 * CW / 100), T + CH, L + Round(K * 25 * CW / 100),
        T + CH + 4, CRule, 1);
      Say(C, L + Round(K * 25 * CW / 100) - 6, T + CH + 6, IntToStr(K * 25), 8, CMuted);
    end;
  Say(C, 10, T + CH - 24, '读 到', 9, CMuted);
  Say(C, L + CW - 34, T + CH + 22, '印 出', 9, CMuted);

  for I := 1 to 5 do
    begin
      Col := RouteColor(I);
      for K := 0 to 4 do
        begin
          PX := L + Round(S.PrintedOf(K) * CW / 100);
          PY := T + CH - Round(Min(Double(100), S.MeasuredOf(I, K)) * CH / 100);
          X := L + Round(S.PrintedOf(K + 1) * CW / 100);
          Y := T + CH - Round(Min(Double(100), S.MeasuredOf(I, K + 1)) * CH / 100);
          Seg(C, PX, PY, X, Y, Col, 2);
        end;
      for K := 0 to 5 do
        begin
          PX := L + Round(S.PrintedOf(K) * CW / 100);
          PY := T + CH - Round(Min(Double(100), S.MeasuredOf(I, K)) * CH / 100);
          Dot(C, PX, PY, 3, Col);
        end;
      Say(C, L + CW + 8, T + 18 + (I - 1) * 20,
        Format('%s %.1f', [S.RouteOf(I).Key, S.RouteOf(I).Mae]), 9, Col, I = Best);
    end;

  { five bill columns along the bottom of the card }
  Say(C, L - 30, T + CH + 34, '一 年 的 账', 10, CInk, True);
  BillH := H - (T + CH + 96) - 10;
  if BillH < 60 then BillH := 60;
  MaxBill := 1;
  for I := 1 to 5 do
    if Round(S.RouteOf(I).Bill) > MaxBill then MaxBill := Round(S.RouteOf(I).Bill);
  BarW := (CW - 16) div 5 - 10;
  for I := 1 to 5 do
    begin
      Col := RouteColor(I);
      PX := L + 4 + (I - 1) * (BarW + 10);
      PY := T + CH + 56;
      V := S.RouteOf(I).Bill / MaxBill;
      Box(C, PX, PY, PX + BarW, PY + BillH, C_(240, 239, 235));
      Box(C, PX, PY + Round(BillH * (1 - V)), PX + BarW, PY + BillH, Col);
      if I = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(PX - 2, PY - 2, PX + BarW + 2, PY + BillH + 2);
          C.Pen.Width := 1;
        end;
      Say(C, PX, PY + BillH + 4, S.RouteOf(I).Key, 9, Col, I = Best);
      Say(C, PX, PY + BillH + 18, Format('%.0f 万', [S.RouteOf(I).Bill / 10000]), 9, CInk);
      Say(C, PX, PY + BillH + 32, Format('%.1f 点', [S.RouteOf(I).Mae]), 8, CMuted);
    end;

  Say(C, L, T - 16, Format('最差 %s %.1f 点，最好 %s %.1f 点；账单按每块版 860 元算',
    [S.RouteOf(S.WorstRoute).Key, S.RouteOf(S.WorstRoute).Mae,
    S.RouteOf(Best).Key, S.RouteOf(Best).Mae]), 9, CMuted);
end;

procedure THalftoneForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 10, CInk);
end;

{ ---------------------------------------------------------------- events }

procedure THalftoneForm.PaintStripPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintStrip.Canvas, PaintStrip.ClientWidth, PaintStrip.ClientHeight, FFatal)
    else
      DrawStrip(PaintStrip.Canvas, PaintStrip.ClientWidth, PaintStrip.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintStrip.Canvas, PaintStrip.ClientWidth,
        PaintStrip.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure THalftoneForm.PaintCurvePaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintCurve.Canvas, PaintCurve.ClientWidth, PaintCurve.ClientHeight, FFatal)
    else
      DrawCurve(PaintCurve.Canvas, PaintCurve.ClientWidth, PaintCurve.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCurve.Canvas, PaintCurve.ClientWidth,
        PaintCurve.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure THalftoneForm.ComboPickChange(Sender: TObject);
begin
  { FormCreate sets ItemIndex before the scene exists.  Neither dcc32 nor LCL
    fires OnChange at that point (checked with a log probe on both builds), so
    this is not an observed defect in the source; the guard is kept as cheap
    insurance, because the handler reads the scene on its first line and a
    widgetset that does fire there would fault. }
  if FScene = nil then Exit;
  if (ComboPick.ItemIndex >= 0) and (ComboPick.ItemIndex <= 5) then
    begin
      FSel := ComboPick.ItemIndex;
      PaintStrip.Invalidate;
      UpdateStatus(Format('放大标称 %.0f%% 块：%d 个点，中位直径 %.1f px',
        [FScene.NominalOf(FSel), FScene.DotsOf(FSel), FScene.DotDiaOf(FSel)]));
    end;
end;

procedure THalftoneForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I, K: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('dotgain', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('patch,nominal,printed,R1,R2,R3,R4,R5');
    for K := 0 to 5 do
      Lst.Add(Format('%.1f,%.1f,%.1f,%.2f,%.2f,%.2f,%.2f,%.2f', [K + 1.0,
        FScene.NominalOf(K), FScene.PrintedOf(K), FScene.MeasuredOf(1, K),
        FScene.MeasuredOf(2, K), FScene.MeasuredOf(3, K), FScene.MeasuredOf(4, K),
        FScene.MeasuredOf(5, K)]));
    Lst.Add('');
    for I := 1 to 5 do
      Lst.Add(Format('%s,%s,%.3f,%.0f,%.0f', [FScene.RouteOf(I).Key,
        FScene.RouteOf(I).Name, FScene.RouteOf(I).Mae, FScene.RouteOf(I).Ms,
        FScene.RouteOf(I).Bill]));
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('六块读数已写到 CSV');
end;

procedure THalftoneForm.BtnAboutClick(Sender: TObject);
var
  S: THalftoneScene;
begin
  S := FScene;
  ShowMessage('演示 356 ／ 半色调网点：这条网屏条是本程序自己生成的，六块阶调，'
    + '标称 10、20、40、60、80、96 个点，印刷时每块都加了 3 个点的扩大。'
    + sLineBreak + sLineBreak
    + '因为条子是自己做的，"印出来的点数"就是已知的真值，五条路线才对得上同一把尺子。'
    + '换成一张客户给的照片，这件事根本没法做：你只能争论谁的数字更像。'
    + sLineBreak + sLineBreak
    + Format('R1 全场一个 Otsu 门线（%d）。', [S.LevelOf(1)])
    + Format('R2 先用纸边把场拉平，再过同一道门（%d）：门线一样，只是光不一样，'
      + '所以 R1 与 R2 的差就是"场不匀"值多少钱。', [S.LevelOf(2)])
    + sLineBreak + sLineBreak
    + Format('R3 每块各过一个门线（最小 %d）。96%% 那块整块几乎全黑、直方图没有双峰，'
      + '门线被推到边上，读数就掉。', [S.LevelOf(3)])
    + sLineBreak + sLineBreak
    + Format('R4 数点：10%% 块 %d 个点、中位直径 %.2f px；96%% 块只剩 %d 个——'
      + '点粘成一片，一个连通域包了几十个点，N × 面积就崩了。',
      [S.DotsOf(0), S.DotDiaOf(0), S.DotsOf(5)])
    + sLineBreak + sLineBreak
    + Format('R5 固定 50%% 门线（%d），是 RIP 的假设：纸、墨、标定都和那天一样，它就准。',
      [S.LevelOf(5)])
    + sLineBreak + sLineBreak
    + Format('结论：%s 最省，平均误差 %.2f 点，一年 %.0f 万；最差 %s，%.0f 万。'
      + '把最差换成最好，一年省 %.0f 万，合每块版 %.0f 元。',
      [S.RouteOf(S.BestRoute).Key, S.RouteOf(S.BestRoute).Mae,
      S.RouteOf(S.BestRoute).Bill / 10000, S.RouteOf(S.WorstRoute).Key,
      S.RouteOf(S.WorstRoute).Bill / 10000, S.GainPerYear / 10000,
      S.GainPerPlate])
    + sLineBreak + sLineBreak
    + '要点不在"哪个算法好"：真值已知时，五条路线差的是几十万一年；'
    + '真值未知时，它们差的是一个争论。');
end;

procedure THalftoneForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function THalftoneForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the strip card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintStrip.ClientWidth);
    Bmp.Height := Max(420, PaintStrip.ClientHeight);
    DrawStrip(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function THalftoneForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function THalftoneForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function THalftoneForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure THalftoneForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintStrip.Invalidate;
  PaintCurve.Invalidate;
  PaintStrip.Update;
  PaintCurve.Update;
end;

end.
