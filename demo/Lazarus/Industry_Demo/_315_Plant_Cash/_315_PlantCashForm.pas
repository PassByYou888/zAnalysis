unit _315_PlantCashForm;

{

  Window for demo 315 - the plant's cash desk (LCL).

  Ported from S:\Industry_Demo\_315_Plant_Cash\_315_PlantCashForm.pas.

  A statement, not a chart show: the left card is thirty six months of cash
  position for three routes, the right card is the same thing as a table with
  the numbers a controller would read out.

      header / KPI (month of the crossing, money down, monthly gain)
      +-----------------------------------+----------------------+
      | cumulative cash, three routes,    | 前置现金 / 年账 /    |
      | the crossing and the paybacks     | 月省 / 回本月        |
      +-----------------------------------+----------------------+

  Port notes:
    * the plot is a nested procedure over the card's locals (YOf/Plot), which
      FPC supports as-is, so the drawing code is the Delphi code;
    * CardTable is alClient inside PanelBody and therefore the last child in the
      .lfm; CardCash is alLeft at 64 % with a 620 px floor;
    * the horizon combo gets its ItemIndex in FormShow behind FSilent
      (defect #19), and the change handler re-reads FMonths from the index;
    * the preview is the cash card at box size in a pf24bit bitmap, so it can be
      compared with the Delphi _preview.png pixel for pixel.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _315_PlantCashScene;

type
  TPlantCashForm = class(TForm)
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
    CardCash: TPanel;
    LblCashTitle: TLabel;
    LblCashTag: TLabel;
    PaintCash: TPaintBox;
    CardTable: TPanel;
    LblTableTitle: TLabel;
    PaintTable: TPaintBox;
    PanelBottom: TPanel;
    LblHorizonCap: TLabel;
    ComboHorizon: TComboBox;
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
    procedure PaintCashPaint(Sender: TObject);
    procedure PaintTablePaint(Sender: TObject);
    procedure ComboHorizonChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPlantCashScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FMonths: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawCashCard(const C: TCanvas; const W, H: Integer);
    procedure DrawTableCard(const C: TCanvas; const W, H: Integer);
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
  CashForm315: TPlantCashForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_315_Plant_Cash';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CHair, CInk, CMuted, CGreen, CAmber, CRed, CNavy: TColor;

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

{ ------------------------------------------------------------------- window }

procedure TPlantCashForm.FormCreate(Sender: TObject);
begin
  { Every file this demo writes sits beside the executable. }
  EvidenceBegin('315 plant cash');

  CDesk := C_(245, 244, 238);
  CCard := C_(255, 255, 252);
  CHair := C_(219, 216, 205);
  CInk := C_(36, 34, 30);
  CMuted := C_(126, 122, 112);
  CGreen := C_(26, 110, 74);
  CAmber := C_(186, 132, 30);
  CRed := C_(172, 58, 52);
  CNavy := C_(42, 58, 96);

  FScene := TPlantCashScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FMonths := 36;

  Color := CDesk;
  PanelTop.Color := CCard;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CCard;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  CardCash.Color := CCard;
  CardTable.Color := CCard;

  Caption := '315 工厂现金 — 三条路线的现金曲线';
  LblTitle.Caption := '工厂现金';
  LblSub.Caption := '315 · 制造 · 最省钱的那条路，先把最多的钱垫出去';
  BtnClose.Caption := '关闭';
  LblCashTitle.Caption := '对“照旧”的累计现金（元）';
  LblCashTag.Caption := '负数是垫出去的钱，过零点就是回本，两线相交是反超';
  LblTableTitle.Caption := '三条路线';
  LblHorizonCap.Caption := '看多少个月';
  BtnExport.Caption := '导出 36 个月现金流';
  BtnAbout.Caption := '关于';

  ComboHorizon.Items.Clear;
  ComboHorizon.Items.Add('24 个月');
  ComboHorizon.Items.Add('36 个月');
  ComboHorizon.Items.Add('48 个月');
  { The index lands in FormShow - see the port note in the header. }
end;

procedure TPlantCashForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPlantCashForm.FormShow(Sender: TObject);
begin
  FSilent := True;
  ComboHorizon.ItemIndex := 1;
  FSilent := False;
  Layout;
  UpdateKpi;
  if FFatal <> '' then
      UpdateStatus('准备失败：' + FFatal)
  else
      UpdateStatus('现金流已排到 36 个月');
end;

procedure TPlantCashForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing the window leaves the same evidence a --shot run leaves.  The click
    sweep can reach Close twice, so only the first pass captures. }
  if FClosed then
      Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TPlantCashForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPlantCashForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintCash.Invalidate;
  PaintTable.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变化后重绘');
  FReady := True;
end;

procedure TPlantCashForm.Layout;
var
  W, W2: Integer;
begin
  { Three KPI cells, then the cash card at 64 % of the body (620 px floor) and
    the table takes the rest. }
  W := PanelKpi.ClientWidth - 16;
  if W < 300 then W := 300;
  W2 := W div 3;
  Cell1.Width := W2;
  Cell2.Width := W2;

  W := PanelBody.ClientWidth;
  CardCash.Width := W * 64 div 100;
  if CardCash.Width < 620 then CardCash.Width := 620;
end;

procedure TPlantCashForm.UpdateKpi;
begin
  Cap1.Caption := 'SMED 反超批量路线';
  Val1.Caption := FormatFloat('0.0', FScene.CrossMonth) + ' 个月';
  Det1.Caption := Format('第 %s 个月之后，垫得多的那条反而更宽裕',
    [FormatFloat('0', FScene.CrossMonth)]);

  Cap2.Caption := '先垫出去';
  Val2.Caption := FormatFloat('#,##0', FScene.UpfrontSmed / 10000) + ' 万';
  Det2.Caption := Format('30 万项目 ＋ %s 万库存',
    [FormatFloat('0.0', (FScene.UpfrontSmed - 300000) / 10000)]);

  Cap3.Caption := '每月多出';
  Val3.Caption := FormatFloat('#,##0', FScene.MonthlySmed) + ' 元';
  Det3.Caption := Format('批量路线每月 %s，两条都跑赢照旧',
    [FormatFloat('#,##0', FScene.MonthlyBatch)]);
end;

procedure TPlantCashForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('回本：批量 %.1f 月 / SMED %.1f 月 ／ 反超 %.1f 月 ／ 年账 %.0f vs %.0f ／ %s',
    [FScene.PaybackBatch, FScene.PaybackSmed, FScene.CrossMonth,
     FScene.AnnualBatch, FScene.AnnualSmed, ANote]);
end;

{ ------------------------------------------------------------------- charts }

procedure TPlantCashForm.DrawCashCard(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, X, Y, Y0, M: Integer;
  Lo, Hi, V: Double;

  { Value to pixel: the vertical scale of the card. }
  function YOf(const AValue: Double): Integer;
  begin
    Result := PY + PH - Round(PH * (AValue - Lo) / (Hi - Lo));
  end;

  { One route across the horizon, point by point, in its own colour. }
  procedure Plot(const ARoute: Integer; const AColor: TColor;
    const AWidth: Integer);
  var
    K, XX, YY: Integer;
  begin
    C.Pen.Color := AColor;
    C.Pen.Width := AWidth;
    for K := 0 to FMonths do
      begin
        XX := PX + PW * K div FMonths;
        YY := YOf(FScene.Cumulative(ARoute, K));
        if K = 0 then C.MoveTo(XX, YY) else C.LineTo(XX, YY);
      end;
    C.Pen.Width := 1;
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  PX := 78;
  PY := 28;
  PW := W - 78 - 24;
  PH := H - 28 - 84;
  if PH < 120 then PH := 120;

  { The scale has to hold both the deepest trough and the best month, with a
    tenth of headroom on each side. }
  Lo := 0;
  Hi := 0;
  for I := 0 to FMonths do
    begin
      V := FScene.Cumulative(2, I);
      if V < Lo then Lo := V;
      if V > Hi then Hi := V;
      V := FScene.Cumulative(1, I);
      if V < Lo then Lo := V;
      if V > Hi then Hi := V;
    end;
  Hi := Hi * 1.12;
  Lo := Lo * 1.12;
  if Hi - Lo < 1 then Hi := Lo + 1;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      Say(C, 6, Y - 8, FormatFloat('#,##0', (Hi - (Hi - Lo) * I / 4) / 10000)
        + ' 万', 8, CMuted);
    end;

  Y0 := YOf(0);
  Seg(C, PX, Y0, PX + PW, Y0, CInk);

  Plot(0, C_(176, 172, 162), 1);
  Plot(1, CNavy, 2);
  Plot(2, CGreen, 2);

  for I := 0 to 6 do
    begin
      X := PX + PW * I div 6;
      Seg(C, X, PY + PH, X, PY + PH + 4, CMuted);
      Say(C, X - 6, PY + PH + 6, IntToStr(FMonths * I div 6), 8, CMuted);
    end;
  Say(C, PX + PW - 26, PY + PH + 22, '月', 8, CMuted);

  { the crossing, and the two paybacks }
  M := Round(FScene.CrossMonth);
  if M <= FMonths then
    begin
      X := PX + PW * M div FMonths;
      Seg(C, X, PY, X, PY + PH, CRed);
      Say(C, X + 4, PY + 2, '反超 ' + FormatFloat('0.0', FScene.CrossMonth)
        + ' 个月', 8, CRed);
    end;

  M := Round(FScene.PaybackBatch);
  if M <= FMonths then
    begin
      X := PX + PW * M div FMonths;
      Y := YOf(0);
      C.Brush.Color := CNavy;
      C.Pen.Color := CNavy;
      C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
      Say(C, X - 26, Y + 8, '批量回本', 8, CNavy);
    end;

  M := Round(FScene.PaybackSmed);
  if M <= FMonths then
    begin
      X := PX + PW * M div FMonths;
      Y := YOf(0);
      C.Brush.Color := CGreen;
      C.Pen.Color := CGreen;
      C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
      Say(C, X - 20, Y - 20, 'SMED 回本', 8, CGreen);
    end;

  Say(C, 10, H - 44, '灰＝照旧（基线）　藏青＝平方根批量　绿＝SMED 路线', 9, CInk);
  Say(C, 10, H - 26, Format('前置现金 %.0f 万对 %.0f 万，月省 %.0f 对 %.0f，'
    + '所以两条线的斜率只差 %.0f 元',
    [FScene.UpfrontSmed / 10000, FScene.UpfrontBatch / 10000,
     FScene.MonthlySmed, FScene.MonthlyBatch,
     FScene.MonthlySmed - FScene.MonthlyBatch]), 9, CMuted);
end;

procedure TPlantCashForm.DrawTableCard(const C: TCanvas; const W, H: Integer);
var
  I, Y, RowH: Integer;
  A, U, M, P: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 10, '路线', 8, CMuted);
  Say(C, 12, 30, '', 8, CMuted);
  Say(C, W - 96, 10, '年账 万元', 8, CMuted);
  Seg(C, 10, 30, W - 10, 30, CInk);

  RowH := 68;
  Y := 40;
  for I := 0 to 2 do
    begin
      A := FScene.RouteAnnual(I);
      U := FScene.RouteUpfront(I);
      if I = 0 then M := 0 else M := (FScene.AnnualNow - A) / 12;
      if (I = 0) or (M <= 0) then P := 0 else P := U / M;

      Say(C, 12, Y, FScene.RouteName(I), 10, CInk, I = 2);
      Say(C, W - 96, Y, FormatFloat('#,##0', A / 10000), 10, CInk, I = 2);
      Say(C, 12, Y + 20, Format('前置 %s 元',
        [FormatFloat('#,##0', U)]), 8, CMuted);
      if I = 0 then
        Say(C, 12, Y + 38, '零投入，也就没有回本', 8, CMuted)
      else
        Say(C, 12, Y + 38, Format('月省 %s ／ 回本 %.1f 月',
          [FormatFloat('#,##0', M), P]), 8, CMuted);
      Y := Y + RowH + 14;
      Seg(C, 10, Y - 10, W - 10, Y - 10, CHair);
    end;

  if Y + 90 < H then
    begin
      Say(C, 12, Y + 4, '现金最少的那一刻', 9, CInk, True);
      Say(C, 12, Y + 26, Format('批量：−%s 元（第 0 个月）',
        [FormatFloat('#,##0', FScene.UpfrontBatch)]), 9, CNavy);
      Say(C, 12, Y + 46, Format('SMED：−%s 元（第 0 个月）',
        [FormatFloat('#,##0', FScene.UpfrontSmed)]), 9, CGreen);
      Say(C, 12, Y + 70, Format('差 %s 元，要 %s 个月的月省差额才追平',
        [FormatFloat('#,##0', FScene.UpfrontSmed - FScene.UpfrontBatch),
         FormatFloat('0.0', FScene.CrossMonth)]), 8, CMuted);
    end;
end;

procedure TPlantCashForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPlantCashForm.PaintCashPaint(Sender: TObject);
begin
  try
    DrawCashCard(PaintCash.Canvas, PaintCash.ClientWidth, PaintCash.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCash.Canvas, PaintCash.ClientWidth, PaintCash.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPlantCashForm.PaintTablePaint(Sender: TObject);
begin
  try
    DrawTableCard(PaintTable.Canvas, PaintTable.ClientWidth,
      PaintTable.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintTable.Canvas, PaintTable.ClientWidth,
        PaintTable.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TPlantCashForm.ComboHorizonChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  case ComboHorizon.ItemIndex of
    0: FMonths := 24;
    1: FMonths := 36;
  else
    FMonths := 48;
  end;
  PaintCash.Invalidate;
  UpdateStatus('横轴 ' + ComboHorizon.Text);
end;

procedure TPlantCashForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I, K: Integer;
  FileName: string;
begin
  FileName := DemoOutFile('plant_cash', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('month,cash_do_nothing,cash_batch,cash_smed');
    for I := 0 to 36 do
      begin
        Lines.Add(Format('%d,%.0f,%.0f,%.0f',
          [I, FScene.Cumulative(0, I), FScene.Cumulative(1, I),
           FScene.Cumulative(2, I)]));
      end;
    Lines.Add('route,annual,upfront,monthly,payback_months');
    for K := 0 to 2 do
      begin
        if K = 0 then
          Lines.Add(Format('%s,%.0f,%.0f,0,0',
            [FScene.RouteName(K), FScene.RouteAnnual(K), FScene.RouteUpfront(K)]))
        else
          Lines.Add(Format('%s,%.0f,%.0f,%.0f,%.2f',
            [FScene.RouteName(K), FScene.RouteAnnual(K), FScene.RouteUpfront(K),
             FScene.RouteAnnual(0) - FScene.RouteAnnual(K),
             FScene.RouteUpfront(K) / ((FScene.RouteAnnual(0)
               - FScene.RouteAnnual(K)) / 12)]));
      end;
    Lines.Add(Format('# cross_month=%.2f eoq_batch=%.0f eoq_smed=%.0f',
      [FScene.CrossMonth, FScene.EoqBatch, FScene.EoqSmed]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPlantCashForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 315 ／ 制造·现金' + sLineBreak + sLineBreak
    + '同一条线，三本账：照旧一年 52.6 万（含 20.4 万加班），'
    + '平方根批量一年 20.8 万但要压 57.9 万的货，'
    + 'SMED 一年 13.7 万但要先付 30 万项目费加 38.0 万库存。'
    + sLineBreak + sLineBreak
    + Format('两件事分开看：' + sLineBreak
      + '① 回本：批量 %.1f 个月，SMED %.1f 个月；' + sLineBreak
      + '② 反超：SMED 多垫 %.0f 元，月省多 %.0f 元，'
      + '所以第 %.1f 个月之后它才比批量路线更宽裕。',
      [FScene.PaybackBatch, FScene.PaybackSmed,
       FScene.UpfrontSmed - FScene.UpfrontBatch,
       FScene.MonthlySmed - FScene.MonthlyBatch, FScene.CrossMonth])
    + sLineBreak + sLineBreak
    + '算法：三条路线各自的批量、年账、前置现金、月度节余与累计现金；'
    + '自检逐条验过回本月份、反超月份、交点在第二年内、'
    + '以及“现金曲线斜率＝月省”这条恒等式。');
end;

procedure TPlantCashForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TPlantCashForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the cash card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCash.ClientWidth);
    Bmp.Height := Math.Max(260, PaintCash.ClientHeight);
    DrawCashCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPlantCashForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPlantCashForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPlantCashForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPlantCashForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintCash.Invalidate;
  PaintTable.Invalidate;
  PaintCash.Update;
  PaintTable.Update;
end;

end.
