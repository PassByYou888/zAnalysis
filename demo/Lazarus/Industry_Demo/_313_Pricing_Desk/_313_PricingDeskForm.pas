unit _313_PricingDeskForm;

{

  Window for demo 313 - pricing desk (LCL).

  Ported from S:\Industry_Demo\_313_Pricing_Desk\_313_PricingDeskForm.pas.

  A ledger, not a poster: the left card is a price book you could read out over
  the phone, the right card is the same seven rows as a curve plus the two
  numbers that decide the argument - the lift the discount needs and the lift
  the market actually gives.

      header / KPI (best discount, gain at the best, the twenty per cent deal)
      +--------------------------+---------------------------------------+
      | price book: seven rows   | profit against discount, two curves    |
      | of discount and profit   | and the required-versus-actual lift    |
      +--------------------------+---------------------------------------+

  Port notes:
    * the two curves were anonymous functions over the scene.  Here the plot
      helper takes the scene and an elasticity instead, and calls
      Sc.ProfitAtE(x, e) itself - same arithmetic, no closure, and the helper
      stays a plain procedure;
    * the price book marks the two interesting rows (the chosen discount and the
      arithmetic optimum) by compare-with-tolerance, so both marks survive a
      float round trip the same way the Delphi build does;
    * the preview is the curve card, drawn again at box size into a pf24bit
      bitmap, which is what makes a pixel comparison against the Delphi
      _preview.png possible;
    * both combos get their ItemIndex in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _313_PricingDeskScene;

type
  TPricingDeskForm = class(TForm)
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
    PanelBody: TPanel;
    CardBook: TPanel;
    LblBookTitle: TLabel;
    LblBookTag: TLabel;
    PaintBook: TPaintBox;
    CardCurve: TPanel;
    LblCurveTitle: TLabel;
    PaintCurve: TPaintBox;
    PanelBottom: TPanel;
    LblElCap: TLabel;
    ComboEl: TComboBox;
    LblDiscCap: TLabel;
    ComboDisc: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintBookPaint(Sender: TObject);
    procedure PaintCurvePaint(Sender: TObject);
    procedure ComboElChange(Sender: TObject);
    procedure ComboDiscChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPricingDeskScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawBookCard(const C: TCanvas; const W, H: Integer);
    procedure DrawCurveCard(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer;
      const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  PricingForm313: TPricingDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_313_Pricing_Desk';

{ ------------------------------------------------------------- draw helpers }
{ The ledger palette of the Delphi window, same integers: on win32 TColor is
  already $00BBGGRR. }

var
  CPaper, CCard, CHair, CInk, CMuted, CNavy, CRed, CGreen, CWash: TColor;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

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

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Width := 1;
end;

{ One profit curve at a fixed elasticity.  The Delphi version wrapped the scene
  call in an anonymous function; passing the scene and the elasticity is the
  same thing without a closure. }
procedure CurveOf(const C: TCanvas; const X, Y, W, H: Integer;
  const XLo, XHi, YLo, YHi: Double; const Sc: TPricingDeskScene;
  const AE: Double; const AColor: TColor; const AWidth: Integer = 2);
var
  Pts: array of TPoint;
  I, N: Integer;
  V, T: Double;
begin
  N := Math.Max(48, W div 2);
  SetLength(Pts, N + 1);
  for I := 0 to N do
    begin
      T := XLo + (XHi - XLo) * I / N;
      V := Sc.ProfitAtE(T, AE);
      if V < YLo then V := YLo;
      if V > YHi then V := YHi;
      Pts[I].X := X + Round(W * I / N);
      Pts[I].Y := Y + H - Round(H * (V - YLo) / (YHi - YLo));
    end;
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.Polyline(Pts);
  C.Pen.Width := 1;
end;

{ Required lift in per cent, plus the one case the formula cannot answer.

  RequiredLift is d / (m - d).  At the deepest row of the price book the
  discount equals the whole margin, so the divisor is zero and the quotient is
  infinite - no amount of extra volume earns that row back.  Printing the raw
  quotient is how the original build ends up showing a nine digit percentage
  and the verdict "this row pays", which is the opposite of the truth.  The
  room left per unit decides it, and the panel says so. }
function RequiredPct(const Sc: TPricingDeskScene; const ADiscount: Double): Double;
var
  Room: Double;
begin
  Room := Sc.MarginPct - ADiscount;
  if Room <= 1e-9 then
      Exit(1000);            { the bar saturates and the label reads 无解 }
  Result := Sc.RequiredLift(ADiscount) * 100;
end;

{ ------------------------------------------------------------------- window }

procedure TPricingDeskForm.FormCreate(Sender: TObject);
begin
  { Every file this demo writes sits beside the executable. }
  EvidenceBegin('313 pricing desk');

  CPaper := C_(247, 245, 240);
  CCard := C_(255, 255, 253);
  CHair := C_(222, 216, 205);
  CInk := C_(32, 30, 28);
  CMuted := C_(128, 120, 110);
  CNavy := C_(38, 62, 110);
  CRed := C_(166, 58, 52);
  CGreen := C_(24, 118, 84);
  CWash := C_(250, 242, 228);

  FScene := TPricingDeskScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  Color := CPaper;
  PanelTop.Color := CCard;
  PanelKpi.Color := CPaper;
  PanelBody.Color := CPaper;
  PanelBottom.Color := CCard;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  CardBook.Color := CCard;
  CardCurve.Color := CCard;

  Caption := '313 定价台 — 折扣、弹性与利润';
  LblTitle.Caption := '定价台';
  LblSub.Caption := '313 · 商业 · 打折换量，换回来的量够不够补掉让掉的价';
  BtnClose.Caption := '关闭';
  LblBookTitle.Caption := '价目本';
  LblBookTag.Caption := '七档折扣，价格、销量、利润、与列价比的差额';
  LblCurveTitle.Caption := '利润对折扣，以及这一档折扣要多少量';
  LblElCap.Caption := '需求弹性';
  LblDiscCap.Caption := '折扣';
  BtnExport.Caption := '导出售价表';
  BtnAbout.Caption := '关于';

  ComboEl.Items.Clear;
  ComboEl.Items.Add('弹性 3.5（降 10% 多卖 36%）');
  ComboEl.Items.Add('弹性 2.2（降 10% 只多卖 22%）');

  ComboDisc.Items.Clear;
  ComboDisc.Items.Add('列价 0%');
  ComboDisc.Items.Add('5% 试探');
  ComboDisc.Items.Add('9% 算术最优');
  ComboDisc.Items.Add('15% 渠道要的');
  ComboDisc.Items.Add('20% 销售提议');
  ComboDisc.Items.Add('27% 清库存');
  ComboDisc.Items.Add('35% 上限');
  { The indices land in FormShow - see the port note in the header. }
end;

procedure TPricingDeskForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPricingDeskForm.FormShow(Sender: TObject);
begin
  FSilent := True;
  ComboEl.ItemIndex := FScene.ElasticityIndex;
  ComboDisc.ItemIndex := FScene.DiscountIndex;
  FSilent := False;
  Layout;
  UpdateKpi;
  if FFatal <> '' then
      UpdateStatus('准备失败：' + FFatal)
  else
      UpdateStatus('价目本已按弹性 ' + FormatFloat('0.0', FScene.Elasticity) + ' 重算');
end;

procedure TPricingDeskForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing the window leaves the same evidence a --shot run leaves.  The click
    sweep can reach Close twice (the Close button, then the driver's own exit),
    so only the first pass captures - otherwise the screen png is written twice
    in the same second. }
  if FClosed then
      Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TPricingDeskForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPricingDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintBook.Invalidate;
  PaintCurve.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变化后重绘');
  FReady := True;
end;

procedure TPricingDeskForm.Layout;
var
  W, W2: Integer;
begin
  { Three KPI cells across the strip, then the price book at 42 % of the body
    with a 460 px floor, and the curve takes the rest. }
  W := PanelKpi.ClientWidth - 16;
  if W < 300 then W := 300;
  W2 := W div 3;
  Cell1.Width := W2;
  Cell2.Width := W2;

  W := PanelBody.ClientWidth;
  CardBook.Width := W * 42 div 100;
  if CardBook.Width < 460 then CardBook.Width := 460;
end;

procedure TPricingDeskForm.UpdateKpi;
begin
  Cap1.Caption := '算术最优折扣';
  Val1.Caption := FormatFloat('0.0', FScene.BestDiscount * 100) + '%';
  Det1.Caption := Format('列价 1000 降到 %s，销量从 1.8 万涨到 %s',
    [FormatFloat('#,##0', FScene.PriceAt(FScene.BestDiscount)),
     FormatFloat('#,##0', FScene.VolumeAtE(FScene.BestDiscount, 3.5))]);

  Cap2.Caption := '一年多赚';
  Val2.Caption := FormatFloat('#,##0', FScene.GainBest) + ' 元';
  Det2.Caption := Format('比死守列价多这些，幅度 %.0f%%',
    [FScene.GainBest / FScene.ProfitBase * 100]);

  Cap3.Caption := '销售那笔 20%';
  Val3.Caption := FormatFloat('#,##0', FScene.GainNow) + ' 元';
  Det3.Caption := Format('要 %s%% 的量，只来 %s%%',
    [FormatFloat('0', FScene.RequiredLift(0.20) * 100),
     FormatFloat('0', FScene.ActualLift(0.20) * 100)]);
end;

procedure TPricingDeskForm.UpdateStatus(const ANote: string);
begin
  { The status label is 540 px wide at 12 pt, a little over thirty characters.
    The old line repeated every KPI plus a full file name and ran past the right
    edge, so the tail was cut.  Profit is shown in 万 and the export note names the
    format only; the numbers live in the KPIs and the table above. }
  LblStatus.Caption := Format('折扣 %.0f%% ／ 价 %s ／ 量 %s ／ 利润 %s 万 ／ 弹性 %.1f ／ %s',
    [FScene.Discount * 100, FormatFloat('#,##0', FScene.PriceAt(FScene.Discount)),
     FormatFloat('#,##0', FScene.VolumeAt(FScene.Discount)),
     FormatFloat('#,##0.0', FScene.ProfitNow / 10000), FScene.Elasticity, ANote]);
end;

{ ------------------------------------------------------------------- charts }

procedure TPricingDeskForm.DrawBookCard(const C: TCanvas; const W, H: Integer);
var
  I, Y, RowH, X1, X2, X3, X4, X5: Integer;
  P, V, Pr, Gain: Double;
  Marked: Boolean;
begin
  Box(C, 0, 0, W, H, CCard);

  X1 := 12;
  X2 := W * 22 div 100;
  X3 := W * 40 div 100;
  X4 := W * 58 div 100;
  X5 := W * 80 div 100;

  Say(C, X1, 12, '折扣', 8, CMuted);
  Say(C, X2, 12, '成交价', 8, CMuted);
  Say(C, X3, 12, '销量', 8, CMuted);
  Say(C, X4, 12, '年利润 万元', 8, CMuted);
  Say(C, X5, 12, '比列价', 8, CMuted);
  Seg(C, 10, 32, W - 10, 32, CInk);

  RowH := (H - 92) div 7;
  if RowH > 44 then RowH := 44;
  if RowH < 28 then RowH := 28;
  Y := 38;

  for I := 0 to FScene.DiscountCount - 1 do
    begin
      P := FScene.PriceAt(FScene.DiscountAt(I));
      V := FScene.VolumeAt(FScene.DiscountAt(I));
      Pr := FScene.ProfitAt(FScene.DiscountAt(I));
      Gain := Pr - FScene.ProfitBase;
      Marked := Abs(FScene.DiscountAt(I) - FScene.Discount) < 0.0005;

      if Marked then
        begin
          Box(C, 6, Y - 4, W - 6, Y + RowH - 6, CWash);
          Seg(C, 6, Y - 4, 6, Y + RowH - 6, CNavy, 3);
        end;

      Say(C, X1, Y, FormatFloat('0', FScene.DiscountAt(I) * 100) + '%',
        9, CInk, Marked);
      Say(C, X2, Y, FormatFloat('#,##0', P), 9, CInk);
      Say(C, X3, Y, FormatFloat('#,##0', V), 9, CInk);
      Say(C, X4, Y, FormatFloat('#,##0', Pr / 10000), 9, CInk);
      if Gain >= 0 then
        Say(C, X5, Y, '+' + FormatFloat('#,##0', Gain / 10000) + ' 万', 9, CGreen)
      else
        Say(C, X5, Y, '-' + FormatFloat('#,##0', -Gain / 10000) + ' 万', 9, CRed);

      if Abs(FScene.DiscountAt(I) - FScene.BestDiscount) < 0.006 then
        Say(C, W - 46, Y, '最优', 8, CGreen);
      Seg(C, 10, Y + RowH - 8, W - 10, Y + RowH - 8, CHair);
      Y := Y + RowH;
    end;

  Y := Y + 4;
  if Y + 40 < H then
    begin
      Seg(C, 10, Y, W - 10, Y, CInk);
      Say(C, 10, Y + 6, Format('列价毛利 %s 元/件，毛利率 %s%%；固定成本 %s 万元',
        [FormatFloat('#,##0', FScene.MarginUnit),
         FormatFloat('0', FScene.MarginPct * 100),
         FormatFloat('#,##0', 4800000 / 10000)]), 9, CMuted);
      Say(C, 10, Y + 24, '折扣让掉的是毛利，不是价格；所以补量要按毛利率算',
        9, CMuted);
    end;
end;

procedure TPricingDeskForm.DrawCurveCard(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, X, Y, Y0, BarW: Integer;
  Lo, Hi, D, Room, Need, Got: Double;
  NeedLabel: string;
  Sc: TPricingDeskScene;
begin
  Box(C, 0, 0, W, H, CCard);
  Sc := FScene;
  PX := 66;
  PY := 30;
  PW := W - 66 - 24;
  PH := (H - 150) * 62 div 100;
  if PH < 120 then PH := 120;

  Lo := Sc.ProfitAtE(0, 2.2);
  if Sc.ProfitAtE(0.35, 3.5) < Lo then Lo := Sc.ProfitAtE(0.35, 3.5);
  Hi := Sc.ProfitAtE(0, 3.5);
  if Sc.ProfitAtE(Sc.BestDiscount, 3.5) > Hi then
    Hi := Sc.ProfitAtE(Sc.BestDiscount, 3.5);
  Lo := Lo - (Hi - Lo) * 0.12;
  Hi := Hi + (Hi - Lo) * 0.10;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      Say(C, 6, Y - 8, FormatFloat('#,##0', (Hi - (Hi - Lo) * I / 4) / 10000)
        + ' 万', 8, CMuted);
    end;

  { the line the whole argument is about: profit if nobody moves the price }
  Y0 := PY + PH - Round(PH * (Sc.ProfitBase - Lo) / (Hi - Lo));
  Seg(C, PX, Y0, PX + PW, Y0, CInk);

  CurveOf(C, PX, PY, PW, PH, 0, 0.35, Lo, Hi, Sc, 3.5, CGreen, 2);
  CurveOf(C, PX, PY, PW, PH, 0, 0.35, Lo, Hi, Sc, 2.2, CRed, 2);

  for I := 0 to 7 do
    begin
      X := PX + PW * I div 7;
      Seg(C, X, PY + PH, X, PY + PH + 4, CMuted);
      Say(C, X - 8, PY + PH + 6, FormatFloat('0', 35 * I / 7) + '%', 8, CMuted);
    end;

  { the optimum, and the deal on the table }
  X := PX + Round(PW * Sc.BestDiscount / 0.35);
  Y := PY + PH - Round(PH * (Sc.ProfitBest - Lo) / (Hi - Lo));
  C.Brush.Color := CGreen;
  C.Pen.Color := CGreen;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  Say(C, X + 6, Y - 16, '最优 ' + FormatFloat('0.0', Sc.BestDiscount * 100) + '%',
    8, CGreen);

  X := PX + Round(PW * 0.20 / 0.35);
  Y := PY + PH - Round(PH * (Sc.ProfitAt(0.20) - Lo) / (Hi - Lo));
  C.Brush.Color := CRed;
  C.Pen.Color := CRed;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  Say(C, X - 70, Y + 8, '20% 那笔', 8, CRed);

  { underneath: the lift the discount needs against the lift it gets }
  Y := PY + PH + 26;
  Say(C, 12, Y, '这一档折扣要的量，与真正会来的量', 9, CInk, True);
  BarW := W - 160;
  if BarW < 80 then BarW := 80;

  D := Sc.Discount;
  Room := Sc.MarginPct - D;
  Need := RequiredPct(Sc, D);
  Got := Sc.ActualLift(D) * 100;
  if Room <= 1e-9 then
      NeedLabel := '无解'
  else
      NeedLabel := FormatFloat('0', Need) + '%';

  Say(C, 12, Y + 22, '需要', 8, CMuted);
  Box(C, 62, Y + 20, 62 + BarW, Y + 34, CHair);
  Box(C, 62, Y + 20, 62 + Round(BarW * Math.Min(Need / 250, 1)), Y + 34, C_(214, 170, 96));
  Say(C, 62 + BarW + 6, Y + 18, NeedLabel, 8, C_(150, 110, 40));

  Say(C, 12, Y + 44, '实得', 8, CMuted);
  Box(C, 62, Y + 42, 62 + BarW, Y + 56, CHair);
  Box(C, 62, Y + 42, 62 + Round(BarW * Math.Min(Got / 250, 1)), Y + 56, CNavy);
  Say(C, 62 + BarW + 6, Y + 40, FormatFloat('0', Got) + '%', 8, CNavy);

  if Y + 76 < H then
    begin
      if Room <= 1e-9 then
        Say(C, 12, Y + 64, '这一档把毛利让光了：多卖多少也补不回来', 9, CRed)
      else if Got < Need then
        Say(C, 12, Y + 64, Format('差 %s 个百分点：这一档是拿利润换销量',
          [FormatFloat('0', Need - Got)]), 9, CRed)
      else
        Say(C, 12, Y + 64, Format('多出 %s 个百分点：这一档划算',
          [FormatFloat('0', Got - Need)]), 9, CGreen);
    end;
end;

procedure TPricingDeskForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPricingDeskForm.PaintBookPaint(Sender: TObject);
begin
  try
    DrawBookCard(PaintBook.Canvas, PaintBook.ClientWidth, PaintBook.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintBook.Canvas, PaintBook.ClientWidth, PaintBook.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPricingDeskForm.PaintCurvePaint(Sender: TObject);
begin
  try
    DrawCurveCard(PaintCurve.Canvas, PaintCurve.ClientWidth,
      PaintCurve.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCurve.Canvas, PaintCurve.ClientWidth,
        PaintCurve.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TPricingDeskForm.ComboElChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetElasticity(ComboEl.ItemIndex);
  UpdateKpi;
  PaintBook.Invalidate;
  PaintCurve.Invalidate;
  UpdateStatus('弹性 ' + ComboEl.Text);
end;

procedure TPricingDeskForm.ComboDiscChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetDiscount(ComboDisc.ItemIndex);
  UpdateKpi;
  PaintBook.Invalidate;
  PaintCurve.Invalidate;
  UpdateStatus('折扣 ' + ComboDisc.Text);
end;

procedure TPricingDeskForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  D: Double;
  FileName: string;
begin
  FileName := DemoOutFile('price_book', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('discount,price,volume_strong,volume_weak,profit_strong,profit_weak');
    I := 0;
    while I <= 35 do
      begin
        D := I / 100;
        Lines.Add(Format('%.2f,%.2f,%.1f,%.1f,%.0f,%.0f',
          [D, FScene.PriceAt(D), FScene.VolumeAtE(D, 3.5),
           FScene.VolumeAtE(D, 2.2), FScene.ProfitAtE(D, 3.5),
           FScene.ProfitAtE(D, 2.2)]));
        I := I + 1;
      end;
    Lines.Add(Format('# best=%.4f closed_strong=%.4f closed_weak=%.4f '
      + 'profit_base=%.0f required_at_20=%.4f actual_at_20=%.4f',
      [FScene.BestDiscount, FScene.ClosedFormDiscount(3.5),
       FScene.ClosedFormDiscount(2.2), FScene.ProfitBase,
       FScene.RequiredLift(0.20), FScene.ActualLift(0.20)]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPricingDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 313 ／ 商业·定价' + sLineBreak + sLineBreak
    + '列价 1000 元，变动成本 650 元，一年卖 18000 件，固定成本 480 万。'
    + '销售提出降 20% 换量。' + sLineBreak + sLineBreak
    + '两件事要分开算：' + sLineBreak
    + '① 折扣要买回多少量才不亏 —— d / (m − d)，20% 要 133% 的量；' + sLineBreak
    + '② 市场会给多少量 —— 恒定弹性下 (1−d)^(0−e) 的抬升，3.5 只给 129%。'
    + sLineBreak + sLineBreak
    + Format('恒定弹性下的最优折扣有闭式解 d* = (e·m − 1)/(e − 1)，此处 %.1f%%；'
      + '弹性 2.2 时它变成负数，意思是任何折扣都别打。'
      + '逐点扫描复核闭式解，自检里逐条对过。',
      [FScene.ClosedFormDiscount(3.5) * 100]));
end;

procedure TPricingDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TPricingDeskForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the curve card, drawn at box size, so it can be compared with
    the Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(400, PaintCurve.ClientWidth);
    Bmp.Height := Math.Max(240, PaintCurve.ClientHeight);
    DrawCurveCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPricingDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPricingDeskForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPricingDeskForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPricingDeskForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintBook.Invalidate;
  PaintCurve.Invalidate;
  PaintBook.Update;
  PaintCurve.Update;
end;

end.
