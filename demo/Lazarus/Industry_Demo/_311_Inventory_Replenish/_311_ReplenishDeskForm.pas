unit _311_ReplenishDeskForm;

{

  Window for demo 311 - inventory replenishment desk (LCL).

  Ported from S:\Industry_Demo\_311_Inventory_Replenish\_311_ReplenishDeskForm.pas.

  Self contained on purpose: this window draws its own panels with the plain
  canvas and borrows no shared demo units.  What is worth reading here is the
  running logic, not the frame around it.

      header / KPI (order quantity, yearly saving, fill rate)
      +---------------------------+---------------------+-------------+
      | two cost lines crossing   | the two promises    | the bill    |
      +---------------------------+---------------------+-------------+

  Controls: the service target and the order quantity, the two arguments this
  desk actually settles.

  Port notes:
    * the Delphi form passed the three cost curves as anonymous functions
      ("reference to").  fpc has no anonymous methods, and it does not need
      them here: all three curves are methods of the scene, so one method
      pointer type does the same job with no closure at all;
    * the panels draw straight into the paint box canvas, exactly as Delphi did.
      A throw inside a paint would otherwise become a modal box with no text in
      it, so each handler catches and paints the diagnosis into the panel - the
      screenshot then carries the reason;
    * ComboSvc/ComboQty get their ItemIndex in FormShow behind FSilent: on the
      LCL setting the index of a csDropDownList before the window exists raises
      EOSError 6 (same trap as demos 308, 309 and 310);
    * the window capture goes through CaptureForm, because BitBlt of an LCL
      surface returns a black sheet.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _311_ReplenishDeskScene;

type
  { One cost curve as a function of the order quantity.  Methods of the scene
    have this shape already, so the caller hands over @Scene.OrderCostAt. }
  TCostAt = function(const AX: Double): Double of object;

  TReplenishDeskForm = class(TForm)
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
    CardQty: TPanel;
    LblQtyTitle: TLabel;
    LblQtyTag: TLabel;
    PaintQty: TPaintBox;
    CardService: TPanel;
    LblSvcTitle: TLabel;
    PaintSvc: TPaintBox;
    CardBill: TPanel;
    LblBillTitle: TLabel;
    PaintBill: TPaintBox;
    PanelBottom: TPanel;
    LblSvcCap: TLabel;
    ComboSvc: TComboBox;
    LblQtyCap: TLabel;
    ComboQty: TComboBox;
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
    procedure PaintQtyPaint(Sender: TObject);
    procedure PaintSvcPaint(Sender: TObject);
    procedure PaintBillPaint(Sender: TObject);
    procedure ComboSvcChange(Sender: TObject);
    procedure ComboQtyChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TReplenishDeskScene;
    FReady: Boolean;
    FClosed: Boolean;
    FSilent: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateTag;
    procedure UpdateStatus(const ANote: string);
    procedure DrawQtyCard(const C: TCanvas; const W, H: Integer);
    procedure DrawSvcCard(const C: TCanvas; const W, H: Integer);
    procedure DrawBillCard(const C: TCanvas; const W, H: Integer);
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
  DeskForm311: TReplenishDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_311_Inventory_Replenish';

{ ------------------------------------------------------------- draw helpers }
{ The palette is the same one the Delphi window sets up in FormCreate, kept as
  plain integers: TColor already carries $00BBGGRR on win32, so no conversion. }

var
  CBg, CCard, CGrid, CText, CMuted, CGreen, CAmber, CRed, CBlue: TColor;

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

{ A polyline built from a value function, so a curve is one call. }
procedure Curve(const C: TCanvas; const X, Y, W, H: Integer;
  const XLo, XHi, YMax: Double; const Fn: TCostAt; const AColor: TColor;
  const AWidth: Integer = 2);
var
  Pts: array of TPoint;
  I, N: Integer;
  V: Double;
begin
  N := Math.Max(24, W div 3);
  SetLength(Pts, N + 1);
  for I := 0 to N do
    begin
      V := Fn(XLo + (XHi - XLo) * I / N);
      if V > YMax then V := YMax;
      if V < 0 then V := 0;
      Pts[I].X := X + Round(W * I / N);
      Pts[I].Y := Y + H - Round(H * V / YMax);
    end;
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.Polyline(Pts);
  C.Pen.Width := 1;
end;

{ ------------------------------------------------------------------- window }

procedure TReplenishDeskForm.FormCreate(Sender: TObject);
begin
  { Every file this demo writes sits beside the executable, so there is no
    directory to create and no path to remember. }
  EvidenceBegin('311 inventory replenish');

  CBg := C_(244, 245, 247);
  CCard := C_(26, 30, 38);
  CGrid := C_(52, 60, 74);
  CText := C_(232, 238, 246);
  CMuted := C_(150, 162, 178);
  CGreen := C_(72, 200, 140);
  CAmber := C_(245, 172, 60);
  CRed := C_(240, 110, 110);
  CBlue := C_(94, 172, 250);

  FScene := TReplenishDeskScene.Create;
  FScene.Prepare;

  Color := CBg;
  PanelTop.Color := clWhite;
  PanelKpi.Color := CBg;
  PanelBody.Color := CBg;
  PanelBottom.Color := clWhite;
  Cell1.Color := clWhite;
  Cell2.Color := clWhite;
  Cell3.Color := clWhite;
  CardQty.Color := CCard;
  CardService.Color := CCard;
  CardBill.Color := CCard;

  Caption := '311 补货策略台 — 订货批量 / 服务水平 / 库存账单';
  LblTitle.Caption := '补货策略台';
  LblSub.Caption := '311 · 供应链 · 一次订多少、留多少缓冲，两个问题的答案不是一回事';
  BtnClose.Caption := '关闭';
  LblQtyTitle.Caption := '订货成本与持有成本';
  LblSvcTitle.Caption := '同一批缓冲，两种说法';
  LblBillTitle.Caption := '这一单的年度账';
  LblSvcCap.Caption := '服务水平';
  LblQtyCap.Caption := '订货批量';
  BtnExport.Caption := '导出账单 CSV';
  BtnAbout.Caption := '关于';

  ComboSvc.Items.Clear;
  ComboSvc.Items.Add('周期服务 90%');
  ComboSvc.Items.Add('周期服务 95%');
  ComboSvc.Items.Add('周期服务 98%');

  ComboQty.Items.Clear;
  ComboQty.Items.Add('现状 3000（一月一订）');
  ComboQty.Items.Add('平方根 4045');
  ComboQty.Items.Add('一次 6000（两月）');
  { The indices land in FormShow - see the port note in the header. }
end;

procedure TReplenishDeskForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TReplenishDeskForm.FormShow(Sender: TObject);
begin
  FSilent := True;
  ComboSvc.ItemIndex := FScene.ServiceIndex;
  ComboQty.ItemIndex := FScene.QuantityIndex;
  FSilent := False;
  Layout;
  UpdateKpi;
  UpdateTag;
  UpdateStatus('账面已算好');
end;

procedure TReplenishDeskForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing the window leaves the same evidence a --shot run leaves.  The
    click sweep can reach Close twice (the Close button, then the driver's own
    exit), so only the first pass captures. }
  if FClosed then
      Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TReplenishDeskForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TReplenishDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintQty.Invalidate;
  PaintSvc.Invalidate;
  PaintBill.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变化后重绘');
  FReady := True;
end;

procedure TReplenishDeskForm.Layout;
var
  W, W2, W3: Integer;
begin
  { Three KPI cells that split the strip evenly, then two cards whose widths are
    the argument: the crossing chart needs room for its labels, the bill is a
    column of text and does not. }
  W := PanelKpi.ClientWidth - 16;
  if W < 300 then W := 300;
  W2 := W div 3;
  Cell1.Width := W2;
  Cell2.Width := W2;
  W3 := PanelBody.ClientWidth;
  CardBill.Width := 300;
  if W3 < 900 then CardBill.Width := 260;
  CardQty.Width := (W3 - CardBill.Width) * 52 div 100;
end;

procedure TReplenishDeskForm.UpdateKpi;
begin
  Cap1.Caption := '最优订货批量';
  Val1.Caption := FormatFloat('#,##0', FScene.Eoq) + ' 件';
  Det1.Caption := Format('现在是 %s 件，一月一订',
    [FormatFloat('#,##0', FScene.CurrentQty)]);

  Cap2.Caption := '一年省';
  Val2.Caption := FormatFloat('#,##0', FScene.AnnualSave) + ' 元';
  Det2.Caption := Format('订货加持有，省 %.1f%%', [FScene.SavePct]);

  Cap3.Caption := '填满率';
  Val3.Caption := FormatFloat('0.00', FScene.FillRate * 100) + '%';
  Det3.Caption := Format('周期服务报的是 %.0f%%',
    [FScene.CycleService * 100]);
end;

procedure TReplenishDeskForm.UpdateTag;
begin
  LblQtyTag.Caption := Format('按 %s 件下单 · 每年 %.1f 次 · 合计 %s 元',
    [FormatFloat('#,##0', FScene.ChosenQty), FScene.OrdersAt(FScene.ChosenQty),
     FormatFloat('#,##0', FScene.TotalCostAt(FScene.ChosenQty))]);
end;

procedure TReplenishDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('批量 %s ／ 年费 %s 元 ／ 填满率 %.4f ／ %s',
    [FormatFloat('#,##0', FScene.ChosenQty),
     FormatFloat('#,##0', FScene.TotalCostAt(FScene.ChosenQty)),
     FScene.FillRate, ANote]);
end;

{ ------------------------------------------------------------------- charts }

procedure TReplenishDeskForm.DrawQtyCard(const C: TCanvas; const W, H: Integer);
const
  XLo = 1500.0;
  XHi = 8000.0;
  YMax = 48000.0;
var
  PX, PY, PW, PH, I, X, Y: Integer;
  Sc: TReplenishDeskScene;
begin
  Box(C, 0, 0, W, H, CCard);
  Sc := FScene;
  PX := 62;
  PY := 34;
  PW := W - 62 - 18;
  PH := H - 34 - 78;
  if PH < 80 then PH := 80;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CGrid);
      Say(C, 8, Y - 8, FormatFloat('#,##0', YMax * (4 - I) / 4), 8, CMuted);
    end;
  Seg(C, PX, PY + PH, PX + PW, PY + PH, CMuted);

  { Three curves, three methods: the scene owns the arithmetic, the card only
    scales it into the plot rectangle. }
  Curve(C, PX, PY, PW, PH, XLo, XHi, YMax, @Sc.OrderCostAt, CAmber, 2);
  Curve(C, PX, PY, PW, PH, XLo, XHi, YMax, @Sc.HoldCostAt, CBlue, 2);
  Curve(C, PX, PY, PW, PH, XLo, XHi, YMax, @Sc.TotalCostAt, CGreen, 2);

  for I := 0 to 3 do
    Say(C, PX + PW * I div 3 - 12, PY + PH + 4,
      FormatFloat('#,##0', XLo + (XHi - XLo) * I / 3), 8, CMuted);

  { The two markers are the whole argument: the monthly habit, and the crossing. }
  X := PX + Round(PW * (Sc.CurrentQty - XLo) / (XHi - XLo));
  if (X > PX) and (X < PX + PW) then
    begin
      Seg(C, X, PY, X, PY + PH, CRed, 1);
      Say(C, X + 3, PY + 2, '现状 3000', 8, CRed);
    end;
  X := PX + Round(PW * (Sc.Eoq - XLo) / (XHi - XLo));
  Seg(C, X, PY, X, PY + PH, CGreen, 1);
  Say(C, X + 3, PY + 18, '平方根 ' + FormatFloat('#,##0', Sc.Eoq), 8, CGreen);

  Y := PY + PH - Round(PH * Math.Min(Sc.TotalCostAt(Sc.Eoq) / YMax, 1));
  C.Brush.Color := CGreen;
  C.Pen.Color := CGreen;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);

  Say(C, 8, PY + 4, '元/年', 8, CMuted);
  Say(C, 8, H - 52, '知：订货成本随批量下降，持有成本随批量上升，交叉点就是平方根公式',
    9, CText);
  Say(C, 8, H - 34, Format('现在这一单 %s 元/年，最优 %s 元/年，差 %s 元',
    [FormatFloat('#,##0', Sc.TotalCostAt(Sc.CurrentQty)),
     FormatFloat('#,##0', Sc.TotalCostAt(Sc.Eoq)),
     FormatFloat('#,##0', Sc.AnnualSave)]), 9, CMuted);
  Say(C, 8, H - 16, '红＝现状批量　绿＝平方根最优　橙＝订货成本　蓝＝持有成本', 8, CMuted);
end;

procedure TReplenishDeskForm.DrawSvcCard(const C: TCanvas; const W, H: Integer);
var
  Lbl1, Lbl2, BarW, Y, X: Integer;
  Pct: Double;
begin
  Box(C, 0, 0, W, H, CCard);

  { Two gauges on the same 90 to 100 per cent scale.  They look almost equal,
    which is the point: the promises differ by a whole sentence, not by a curve. }
  Lbl1 := 44;
  BarW := W - 44 - 30;
  if BarW < 60 then BarW := 60;

  Say(C, 12, 12, '同一批安全库存，两种承诺', 10, CText);
  Say(C, 12, 32, '周期服务水平 = 这一轮不缺货的概率', 8, CMuted);
  Y := 52;
  Pct := (FScene.CycleService * 100 - 90) / 10;
  Box(C, Lbl1, Y, Lbl1 + BarW, Y + 22, CGrid);
  Box(C, Lbl1, Y, Lbl1 + Round(BarW * Pct), Y + 22, CAmber);
  Say(C, 12, Y + 4, '周期', 9, CMuted);
  Say(C, Lbl1 + BarW + 6, Y + 4, FormatFloat('0.0', FScene.CycleService * 100)
    + '%', 9, CAmber);

  Say(C, 12, 84, '填满率 = 这一轮要的量里真的供上的比例', 8, CMuted);
  Y := 104;
  Pct := (FScene.FillRate * 100 - 90) / 10;
  Box(C, Lbl1, Y, Lbl1 + BarW, Y + 22, CGrid);
  Box(C, Lbl1, Y, Lbl1 + Round(BarW * Math.Min(Pct, 1)), Y + 22, CGreen);
  Say(C, 12, Y + 4, '填满', 9, CMuted);
  Say(C, Lbl1 + BarW + 6, Y + 4,
    FormatFloat('0.0000', FScene.FillRate * 100) + '%', 9, CGreen);

  { Where the buffer sits, in units, so the two percentages have a size. }
  Y := 148;
  Seg(C, 12, Y, W - 12, Y, CGrid);
  Say(C, 12, Y + 6, Format('安全库存 %.0f 件 = %.0f 元，z = %.2f，再订货点 %.0f 件',
    [FScene.BufferUnits, FScene.BufferCash, FScene.ZValue,
     FScene.ReorderPoint]), 9, CText);
  Say(C, 12, Y + 26, Format('提前期 9 天，日需求波动 18 件，提前期标准差 %.0f 件',
    [FScene.SigmaAtLead]), 9, CMuted);
  Say(C, 12, Y + 46, Format('每周期平均缺 %.2f 件：除以批量 %s 才是填满率',
    [FScene.ShortPerCycle, FormatFloat('#,##0', FScene.ChosenQty)]), 9, CMuted);

  if H > Y + 96 then
    begin
      X := 12;
      Say(C, X, H - 34, '报 95% 却按 99.99% 交付，指标永远对不上；', 9, CAmber);
      Say(C, X, H - 16, '要么把口径写清楚，要么把库存补到口径上。', 9, CAmber);
    end;
end;

procedure TReplenishDeskForm.DrawBillCard(const C: TCanvas; const W, H: Integer);
var
  I, Y: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 10, 10, FScene.BillTitle, 9, CMuted);
  Y := 34;
  for I := 0 to 7 do
    begin
      if Y + 16 > H then Break;
      Say(C, 10, Y, FScene.BillLine(I), 9, CText);
      Y := Y + 22;
    end;
  if Y + 4 < H then
    begin
      Seg(C, 10, Y + 4, W - 10, Y + 4, CGrid);
      Say(C, 10, Y + 10, Format('现金占用 %.0f 元（批量的一半加缓冲）',
        [FScene.CashAt(FScene.ChosenQty)]), 9, CAmber);
    end;
end;

{ A paint that throws would otherwise open a modal box and hide the reason, so
  the panel itself reports it - the screenshot then carries the diagnosis. }
procedure TReplenishDeskForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CText);
end;

procedure TReplenishDeskForm.PaintQtyPaint(Sender: TObject);
begin
  try
    DrawQtyCard(PaintQty.Canvas, PaintQty.ClientWidth, PaintQty.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintQty.Canvas, PaintQty.ClientWidth, PaintQty.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TReplenishDeskForm.PaintSvcPaint(Sender: TObject);
begin
  try
    DrawSvcCard(PaintSvc.Canvas, PaintSvc.ClientWidth, PaintSvc.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintSvc.Canvas, PaintSvc.ClientWidth, PaintSvc.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TReplenishDeskForm.PaintBillPaint(Sender: TObject);
begin
  try
    DrawBillCard(PaintBill.Canvas, PaintBill.ClientWidth, PaintBill.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintBill.Canvas, PaintBill.ClientWidth, PaintBill.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TReplenishDeskForm.ComboSvcChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetService(ComboSvc.ItemIndex);
  UpdateKpi;
  UpdateTag;
  PaintSvc.Invalidate;
  PaintBill.Invalidate;
  UpdateStatus('服务水平 ' + ComboSvc.Text);
end;

procedure TReplenishDeskForm.ComboQtyChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetQtyMode(ComboQty.ItemIndex);
  UpdateKpi;
  UpdateTag;
  PaintQty.Invalidate;
  PaintSvc.Invalidate;
  PaintBill.Invalidate;
  UpdateStatus('批量 ' + ComboQty.Text);
end;

procedure TReplenishDeskForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  Q: Double;
  FileName: string;
begin
  FileName := DemoOutFile('replenish_curve', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('qty,order_cost,hold_cost,total_cost,cash');
    Q := 500;
    while Q <= 8000 do
      begin
        Lines.Add(Format('%.0f,%.2f,%.2f,%.2f,%.2f',
          [Q, FScene.OrderCostAt(Q), FScene.HoldCostAt(Q),
           FScene.TotalCostAt(Q), FScene.CashAt(Q)]));
        Q := Q + 250;
      end;
    Lines.Add('service,cycle_pct,fill_pct,buffer_units,buffer_cash,short_per_cycle');
    Lines.Add(Format('%.4f,%.4f,%.4f,%.1f,%.0f,%.4f',
      [FScene.CycleService, FScene.CycleService * 100, FScene.FillRate * 100,
       FScene.BufferUnits, FScene.BufferCash, FScene.ShortPerCycle]));
    Lines.Add(Format('# eoq=%.2f current=%.0f chosen=%.0f annual_save=%.2f '
      + 'save_pct=%.4f z=%.4f', [FScene.Eoq, FScene.CurrentQty,
      FScene.ChosenQty, FScene.AnnualSave, FScene.SavePct, FScene.ZValue]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TReplenishDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 311 ／ 供应链·补货策略' + sLineBreak + sLineBreak
    + Format('年需求 %s 件、单价 40 元、订货 1200 元、持有 22%%；现在 3000 件一订。'
      + '平方根批量 %.0f 件，一年省 %.0f 元（%.1f%%）。',
      [FormatFloat('#,##0', 60000), FScene.Eoq, FScene.AnnualSave,
       FScene.SavePct])
    + sLineBreak + sLineBreak
    + Format('服务水平目标 %.0f%%，z = %.2f，安全库存 %.0f 件（%.0f 元）；'
      + '周期服务 %.1f%% 时填满率 %.4f%%，每周期平均缺 %.2f 件。',
      [FScene.CycleService * 100, FScene.ZValue, FScene.BufferUnits,
       FScene.BufferCash, FScene.CycleService * 100, FScene.FillRate * 100,
       FScene.ShortPerCycle])
    + sLineBreak + sLineBreak
    + '算法：EOQ 平方根公式并用三分搜索复核最小值；Acklam 逆正态求 z；'
    + '单位正态损失函数把缺货量换成填满率；A&S 7.1.26 误差函数。'
    + '自检逐条验算曲线、交叉点、缓冲成本与两种服务口径。');
end;

procedure TReplenishDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TReplenishDeskForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the order-card alone, drawn again at the size the card has on
    screen, so it can be compared with the Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(320, PaintQty.ClientWidth);
    Bmp.Height := Math.Max(200, PaintQty.ClientHeight);
    DrawQtyCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TReplenishDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TReplenishDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TReplenishDeskForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if ReportText = '' then Result := 1;
end;

procedure TReplenishDeskForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  UpdateTag;
  PaintQty.Invalidate;
  PaintSvc.Invalidate;
  PaintBill.Invalidate;
  PaintQty.Update;
  PaintSvc.Update;
  PaintBill.Update;
end;

end.
