unit _314_ChangeoverDeskForm;

{

  Window for demo 314 - changeover desk (LCL).

  Ported from S:\Industry_Demo\_314_Changeover_Desk\_314_ChangeoverDeskForm.pas.

  Steel and paper: a wall of hours on the left, three bars standing against it,
  and the cost curve beside.  The bars answer "does it fit", the curve answers
  "what does it cost", the bill answers "where did the money go".

      header / KPI (yearly saving, utilisation, overtime)
      +---------------------+------------------------+---------------+
      | hours against the   | annual cost against    | the bill      |
      | 2100 hour wall      | batch size, two routes |               |
      +---------------------+------------------------+---------------+

  Port notes:
    * the two cost curves were anonymous functions over the scene; the plot
      helper takes the scene and a setup time instead and calls
      Sc.AnnualWith(x, setup) itself - same arithmetic, no closure;
    * CardCost is alClient inside PanelBody, so it is the last child declared in
      the .lfm; CardHours (alLeft) and CardBill (alRight) claim their widths in
      Layout and the middle card takes what is left;
    * both combos get their ItemIndex in FormShow behind FSilent (defect #19);
    * the preview is the hours card, redrawn at box size into a pf24bit bitmap,
      which is what makes a pixel comparison against the Delphi _preview.png
      possible.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _314_ChangeoverDeskScene;

type
  TChangeoverDeskForm = class(TForm)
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
    CardHours: TPanel;
    LblHoursTitle: TLabel;
    LblHoursTag: TLabel;
    PaintHours: TPaintBox;
    CardCost: TPanel;
    LblCostTitle: TLabel;
    PaintCost: TPaintBox;
    CardBill: TPanel;
    LblBillTitle: TLabel;
    PaintBill: TPaintBox;
    PanelBottom: TPanel;
    LblQtyCap: TLabel;
    ComboQty: TComboBox;
    LblSmedCap: TLabel;
    ComboSmed: TComboBox;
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
    procedure PaintHoursPaint(Sender: TObject);
    procedure PaintCostPaint(Sender: TObject);
    procedure PaintBillPaint(Sender: TObject);
    procedure ComboQtyChange(Sender: TObject);
    procedure ComboSmedChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TChangeoverDeskScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateTag;
    procedure UpdateStatus(const ANote: string);
    procedure DrawHoursCard(const C: TCanvas; const W, H: Integer);
    procedure DrawCostCard(const C: TCanvas; const W, H: Integer);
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
  ChangeForm314: TChangeoverDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_314_Changeover_Desk';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CBg, CCard, CHair, CInk, CMuted, CSteel, CAmber, CRed, CTeal: TColor;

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

procedure Dash(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
var
  X: Integer;
begin
  { A dashed rule twelve pixels on, six drawn - the 2100 hour wall. }
  X := X1;
  while X < X2 do
    begin
      Seg(C, X, Y1, Math.Min(X + 6, X2), Y1, AColor);
      X := X + 12;
    end;
end;

{ One annual-cost curve at a fixed setup time.  The Delphi card wrapped the
  scene call in an anonymous function; passing the setup time is the same thing
  without a closure. }
procedure CurveOf(const C: TCanvas; const X, Y, W, H: Integer;
  const XLo, XHi, YLo, YHi: Double; const Sc: TChangeoverDeskScene;
  const ASetupHours: Double; const AColor: TColor; const AWidth: Integer = 2);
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
      V := Sc.AnnualWith(T, ASetupHours);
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

{ ------------------------------------------------------------------- window }

procedure TChangeoverDeskForm.FormCreate(Sender: TObject);
begin
  { Every file this demo writes sits beside the executable. }
  EvidenceBegin('314 changeover desk');

  CBg := C_(233, 237, 241);
  CCard := C_(255, 255, 255);
  CHair := C_(206, 214, 222);
  CInk := C_(24, 34, 48);
  CMuted := C_(112, 126, 142);
  CSteel := C_(60, 96, 140);
  CAmber := C_(206, 138, 34);
  CRed := C_(184, 62, 62);
  CTeal := C_(30, 128, 132);

  FScene := TChangeoverDeskScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  Color := CBg;
  PanelTop.Color := CCard;
  PanelKpi.Color := CBg;
  PanelBody.Color := CBg;
  PanelBottom.Color := CCard;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  CardHours.Color := CCard;
  CardCost.Color := CCard;
  CardBill.Color := CCard;

  Caption := '314 换型台 — 批量、换型时间与那堵 2100 小时的墙';
  LblTitle.Caption := '换型台';
  LblSub.Caption := '314 · 制造 · 一次换型四点二小时，一个月一换就换来每月加班';
  BtnClose.Caption := '关闭';
  LblHoursTitle.Caption := '一年的小时怎么花掉';
  LblHoursTag.Caption := '青＝开机　橙＝换型　红＝越过日历的那一段';
  LblCostTitle.Caption := '年度账对批量，两条路线';
  LblBillTitle.Caption := '这一笔账';
  LblQtyCap.Caption := '批量';
  LblSmedCap.Caption := '换型';
  BtnExport.Caption := '导出批量曲线';
  BtnAbout.Caption := '关于';

  ComboQty.Items.Clear;
  ComboQty.Items.Add('现状 5000（一月一换）');
  ComboQty.Items.Add('9000（两周一换）');
  ComboQty.Items.Add('13616（平方根）');
  ComboQty.Items.Add('20000（大批到底）');

  ComboSmed.Items.Clear;
  ComboSmed.Items.Add('现状 4.2 小时');
  ComboSmed.Items.Add('SMED 后 1.0 小时');
  { The indices land in FormShow - see the port note in the header. }
end;

procedure TChangeoverDeskForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TChangeoverDeskForm.FormShow(Sender: TObject);
begin
  FSilent := True;
  ComboQty.ItemIndex := FScene.BatchIndex;
  ComboSmed.ItemIndex := 0;
  FSilent := False;
  Layout;
  UpdateKpi;
  UpdateTag;
  if FFatal <> '' then
      UpdateStatus('准备失败：' + FFatal)
  else
      UpdateStatus('日历与标准工时已load');
end;

procedure TChangeoverDeskForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing the window leaves the same evidence a --shot run leaves.  The click
    sweep can reach Close twice, so only the first pass captures. }
  if FClosed then
      Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TChangeoverDeskForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TChangeoverDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintHours.Invalidate;
  PaintCost.Invalidate;
  PaintBill.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变化后重绘');
  FReady := True;
end;

procedure TChangeoverDeskForm.Layout;
var
  W, W2: Integer;
begin
  { Three KPI cells across the strip; then the hours wall at 38 % of the body
    (420 px floor), the bill fixed on the right, and the cost curve in between
    takes whatever is left. }
  W := PanelKpi.ClientWidth - 16;
  if W < 300 then W := 300;
  W2 := W div 3;
  Cell1.Width := W2;
  Cell2.Width := W2;

  W := PanelBody.ClientWidth;
  CardHours.Width := W * 38 div 100;
  if CardHours.Width < 420 then CardHours.Width := 420;
  CardBill.Width := 300;
  if W < 1000 then CardBill.Width := 250;
end;

procedure TChangeoverDeskForm.UpdateKpi;
begin
  Cap1.Caption := '一年省';
  Val1.Caption := FormatFloat('#,##0', FScene.Saving) + ' 元';
  Det1.Caption := Format('从 %s 降到 %s，省 %.1f%%',
    [FormatFloat('#,##0', FScene.AnnualNow),
     FormatFloat('#,##0', FScene.AnnualChosen), FScene.SavingPct]);

  Cap2.Caption := '日历占用';
  Val2.Caption := FormatFloat('0.0', FScene.UtilizationAt(FScene.ChosenQty) * 100)
    + '%';
  Det2.Caption := Format('开机 %.0f 小时 ＋ 换型 %.0f 小时，墙在 2100',
    [FScene.RunHours, FScene.ChangeoverHoursAt(FScene.ChosenQty)]);

  Cap3.Caption := '加班';
  Val3.Caption := FormatFloat('#,##0',
    FScene.OvertimeHoursAt(FScene.ChosenQty)) + ' 小时';
  Det3.Caption := Format('一小时 %s 元，共 %s 元',
    [FormatFloat('#,##0', 1344), FormatFloat('#,##0',
     FScene.OvertimeCostAt(FScene.ChosenQty))]);
end;

procedure TChangeoverDeskForm.UpdateTag;
begin
  LblHoursTag.Caption := Format('批量 %s 件 · 一年 %s 次换型 · 每次 %s 小时',
    [FormatFloat('#,##0', FScene.ChosenQty),
     FormatFloat('0.0', FScene.ChangeoversAt(FScene.ChosenQty)),
     FormatFloat('0.0', FScene.SetupHours)]);
end;

procedure TChangeoverDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('批量 %s ／ 换型 %s ／ 年账 %s 元 ／ 加班 %s 小时 ／ %s',
    [FormatFloat('#,##0', FScene.ChosenQty),
     FormatFloat('0.0', FScene.SetupHours),
     FormatFloat('#,##0', FScene.AnnualChosen),
     FormatFloat('#,##0', FScene.OvertimeHoursAt(FScene.ChosenQty)), ANote]);
end;

{ ------------------------------------------------------------------- charts }

procedure TChangeoverDeskForm.DrawHoursCard(const C: TCanvas; const W, H: Integer);
const
  YMax = 2600.0;
var
  PX, PY, PW, PH, I, K, X, BW, Y, YTop, YWall: Integer;
  Tot, Run, SetH: Double;
  Names: array[0..2] of string;
  Vals: array[0..2] of Double;
  Csets: array[0..2] of Double;
  Cqty: array[0..2] of Double;
begin
  Box(C, 0, 0, W, H, CCard);
  PX := 54;
  PY := 26;
  PW := W - 54 - 20;
  PH := H - 26 - 96;
  if PH < 100 then PH := 100;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      Say(C, 6, Y - 8, FormatFloat('#,##0', YMax * (4 - I) / 4), 8, CMuted);
    end;

  YWall := PY + PH - Round(PH * 2100 / YMax);
  Dash(C, PX, YWall, PX + PW, YWall, CRed);
  Say(C, PX + PW - 96, YWall - 16, '2100 小时墙', 8, CRed);

  { three bars: where we are, where the batch takes us, where SMED takes us }
  Names[0] := '现状 5000';
  Names[1] := '当前批量';
  Names[2] := 'SMED 路径';
  Cqty[0] := 5000;
  Cqty[1] := FScene.ChosenQty;
  Cqty[2] := FScene.SmedEoq;
  Csets[0] := 4.2;
  Csets[1] := FScene.SetupHours;
  Csets[2] := 1.0;

  BW := PW div 5;
  if BW > 78 then BW := 78;
  if BW < 40 then BW := 40;

  for K := 0 to 2 do
    begin
      X := PX + PW * (2 * K + 1) div 6 - BW div 2;
      Run := FScene.RunHours;
      SetH := FScene.ChangeoverHoursWith(Cqty[K], Csets[K]);
      Tot := Run + SetH;

      Y := PY + PH - Round(PH * Math.Min(Run / YMax, 1));
      Box(C, X, Y, X + BW, PY + PH, CTeal);

      YTop := PY + PH - Round(PH * Math.Min(Tot / YMax, 1));
      if Tot <= 2100 then
        Box(C, X, YTop, X + BW, Y, CAmber)
      else
        begin
          { changeover up to the wall in amber, then the spill in red: the
            height of the red band is exactly the overtime }
          Y := PY + PH - Round(PH * 2100 / YMax);
          Box(C, X, Y, X + BW, PY + PH - Round(PH * Math.Min(Run / YMax, 1)), CAmber);
          Box(C, X, YTop, X + BW, Y, CRed);
        end;

      Say(C, X - 4, YTop - 18, FormatFloat('#,##0', Tot), 8, CInk, True);
      Say(C, X - 10, PY + PH + 6, Names[K], 8, CMuted);
      Say(C, X - 4, PY + PH + 24, FormatFloat('#,##0', Cqty[K]) + ' 件', 8, CMuted);
    end;

  Say(C, 8, H - 46, '批量和换型时间是同一道题的两半：', 9, CInk);
  Say(C, 8, H - 28, Format('平方根说 %s 件一换，SMED 把这个数压到 %s 件',
    [FormatFloat('#,##0', FScene.Eoq), FormatFloat('#,##0', FScene.SmedEoq)]),
    9, CMuted);
end;

procedure TChangeoverDeskForm.DrawCostCard(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, X, Y: Integer;
  Lo, Hi: Double;
  Sc: TChangeoverDeskScene;
begin
  Box(C, 0, 0, W, H, CCard);
  Sc := FScene;
  PX := 70;
  PY := 28;
  PW := W - 70 - 22;
  PH := H - 28 - 78;
  if PH < 100 then PH := 100;

  Lo := 0;
  Hi := Sc.AnnualWith(1000, 4.2);
  if Sc.AnnualWith(20000, 1.0) > Hi then Hi := Sc.AnnualWith(20000, 1.0);
  Hi := Hi * 1.08;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      Say(C, 6, Y - 8, FormatFloat('#,##0', (Hi - Hi * I / 4) / 10000) + ' 万',
        8, CMuted);
    end;

  CurveOf(C, PX, PY, PW, PH, 1000, 20000, Lo, Hi, Sc, 4.2, CSteel, 2);
  CurveOf(C, PX, PY, PW, PH, 1000, 20000, Lo, Hi, Sc, 1.0, CTeal, 2);

  for I := 0 to 4 do
    begin
      X := PX + PW * I div 4;
      Seg(C, X, PY + PH, X, PY + PH + 4, CMuted);
      Say(C, X - 10, PY + PH + 6,
        FormatFloat('#,##0', 1000 + 19000 * I / 4), 8, CMuted);
    end;
  Say(C, PX + PW - 60, PY + PH + 22, '件/批', 8, CMuted);

  { markers: where the line stands, and the two square roots }
  X := PX + Round(PW * (5000 - 1000) / 19000);
  Y := PY + PH - Round(PH * Math.Min(Sc.AnnualWith(5000, FScene.SetupHours) / Hi, 1));
  C.Brush.Color := CRed;
  C.Pen.Color := CRed;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  Say(C, X + 6, Y - 20, '现状', 8, CRed);

  X := PX + Round(PW * (Sc.ChosenQty - 1000) / 19000);
  Y := PY + PH - Round(PH * Math.Min(Sc.AnnualChosen / Hi, 1));
  C.Brush.Color := CSteel;
  C.Pen.Color := CSteel;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  Say(C, X + 6, Y + 4, '选中 ' + FormatFloat('#,##0', Sc.ChosenQty), 8, CSteel);

  X := PX + Round(PW * (Sc.Eoq - 1000) / 19000);
  Y := PY + PH - Round(PH * Math.Min(Sc.AnnualAt(Sc.Eoq) / Hi, 1));
  C.Brush.Color := CAmber;
  C.Pen.Color := CAmber;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  Say(C, X + 6, Y - 16, '平方根', 8, CAmber);

  Say(C, 10, H - 34, '钢蓝＝现在换四次二小时　青＝SMED 后一小时；两条线的底都是同一个开机工时',
    8, CMuted);
end;

procedure TChangeoverDeskForm.DrawBillCard(const C: TCanvas; const W, H: Integer);
var
  Y: Integer;
  Lines: array[0..8] of string;
  I: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 10, Format('批量 %s 件 · 每次 %s 小时',
    [FormatFloat('#,##0', FScene.ChosenQty),
     FormatFloat('0.0', FScene.SetupHours)]), 9, CMuted);
  Seg(C, 10, 32, W - 10, 32, CHair);

  Lines[0] := Format('换型次数　%.1f 次/年',
    [FScene.ChangeoversAt(FScene.ChosenQty)]);
  Lines[1] := Format('换型工时　%.0f 小时',
    [FScene.ChangeoverHoursAt(FScene.ChosenQty)]);
  Lines[2] := Format('换型成本　%s 元（班组＋报废）',
    [FormatFloat('#,##0', FScene.SetupCostAt(FScene.ChosenQty))]);
  Lines[3] := Format('库存持有　%s 元（平均 %s 件）',
    [FormatFloat('#,##0', FScene.HoldCostAt(FScene.ChosenQty)),
     FormatFloat('#,##0', FScene.ChosenQty / 2)]);
  Lines[4] := Format('加班工时　%s 小时',
    [FormatFloat('#,##0', FScene.OvertimeHoursAt(FScene.ChosenQty))]);
  Lines[5] := Format('加班成本　%s 元',
    [FormatFloat('#,##0', FScene.OvertimeCostAt(FScene.ChosenQty))]);
  Lines[6] := '————————————————';
  Lines[7] := Format('合计　　　%s 元/年',
    [FormatFloat('#,##0', FScene.AnnualChosen)]);
  Lines[8] := Format('仓库占用　%s 元',
    [FormatFloat('#,##0', FScene.CashInStock(FScene.ChosenQty))]);

  Y := 42;
  for I := 0 to 8 do
    begin
      case I of
        6: Say(C, 12, Y, Lines[I], 8, CHair);
        7: Say(C, 12, Y, Lines[I], 10, CInk, True);
        8: Say(C, 12, Y + 6, Lines[I], 9, CAmber);
      else
        Say(C, 12, Y, Lines[I], 9, CInk);
      end;
      if I = 6 then Y := Y + 16 else Y := Y + 26;
    end;

  if Y + 40 < H then
    begin
      Seg(C, 10, Y + 4, W - 10, Y + 4, CHair);
      Say(C, 12, Y + 10, Format('比现状省 %s 元（%.1f%%）',
        [FormatFloat('#,##0', FScene.Saving), FScene.SavingPct]), 9, CTeal, True);
      Say(C, 12, Y + 30, Format('SMED 那条路：%s 元/年，回本 %.1f 年',
        [FormatFloat('#,##0', FScene.AnnualSmedPath), FScene.SmedPayback]), 9, CMuted);
    end;
end;

procedure TChangeoverDeskForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TChangeoverDeskForm.PaintHoursPaint(Sender: TObject);
begin
  try
    DrawHoursCard(PaintHours.Canvas, PaintHours.ClientWidth,
      PaintHours.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintHours.Canvas, PaintHours.ClientWidth,
        PaintHours.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TChangeoverDeskForm.PaintCostPaint(Sender: TObject);
begin
  try
    DrawCostCard(PaintCost.Canvas, PaintCost.ClientWidth, PaintCost.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCost.Canvas, PaintCost.ClientWidth, PaintCost.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TChangeoverDeskForm.PaintBillPaint(Sender: TObject);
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

procedure TChangeoverDeskForm.ComboQtyChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetBatch(ComboQty.ItemIndex);
  UpdateKpi;
  UpdateTag;
  PaintHours.Invalidate;
  PaintCost.Invalidate;
  PaintBill.Invalidate;
  UpdateStatus('批量 ' + ComboQty.Text);
end;

procedure TChangeoverDeskForm.ComboSmedChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetSmed(ComboSmed.ItemIndex = 1);
  UpdateKpi;
  UpdateTag;
  PaintHours.Invalidate;
  PaintCost.Invalidate;
  PaintBill.Invalidate;
  UpdateStatus('换型 ' + ComboSmed.Text);
end;

procedure TChangeoverDeskForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  Q: Double;
  FileName: string;
begin
  FileName := DemoOutFile('changeover_curve', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('qty,changeovers,setup_hours,total_hours,overtime_hours,'
      + 'setup_cost,hold_cost,overtime_cost,annual');
    Q := 2000;
    while Q <= 20000 do
      begin
        Lines.Add(Format('%.0f,%.3f,%.2f,%.2f,%.2f,%.0f,%.0f,%.0f,%.0f',
          [Q, FScene.ChangeoversAt(Q), FScene.ChangeoverHoursAt(Q),
           FScene.TotalHoursAt(Q), FScene.OvertimeHoursAt(Q),
           FScene.SetupCostAt(Q), FScene.HoldCostAt(Q),
           FScene.OvertimeCostAt(Q), FScene.AnnualAt(Q)]));
        Q := Q + 500;
      end;
    Lines.Add(Format('# eoq=%.1f smed_eoq=%.1f annual_now=%.0f annual_eoq=%.0f '
      + 'annual_smed=%.0f saving=%.0f payback=%.3f',
      [FScene.Eoq, FScene.SmedEoq, FScene.AnnualNow, FScene.AnnualAt(FScene.Eoq),
       FScene.AnnualSmedPath, FScene.Saving, FScene.SmedPayback]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TChangeoverDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 314 ／ 制造·换型' + sLineBreak + sLineBreak
    + '三十万件一年，开机一百五十件一小时，日历两千一百小时。'
    + '换型四点二小时、报废一千二百元，批量五千就是一年六十次换型。'
    + sLineBreak + sLineBreak
    + Format('现状：开机 %.0f 小时 ＋ 换型 %.0f 小时 ＝ %.0f 小时，'
      + '越过日历 %.0f 小时，加班费 %.0f 元；年账 %.0f 元。',
      [FScene.RunHours, FScene.ChangeoverHoursAt(5000), FScene.HoursNow,
       FScene.OvertimeHoursAt(5000), FScene.OvertimeCostAt(5000),
       FScene.AnnualNow])
    + sLineBreak + sLineBreak
    + Format('平方根批量 %.0f 件：换型 %.0f 小时刚好塞进日历，年账 %.0f 元，'
      + '代价是仓库里压 %.0f 元的货。',
      [FScene.Eoq, FScene.ChangeoverHoursAt(FScene.Eoq),
       FScene.AnnualAt(FScene.Eoq), FScene.CashInStock(FScene.Eoq)])
    + sLineBreak + sLineBreak
    + Format('SMED 把换型压到一小时：最优批量掉到 %.0f 件，年账 %.0f 元，'
      + '三十万的项目 %.2f 年回本。', [FScene.SmedEoq, FScene.AnnualSmedPath,
      FScene.SmedPayback])
    + sLineBreak + sLineBreak
    + '算法：EOQ 平方根并用百分之一精度的扫描复核；加班按超出日历的小时计价；'
    + '自检对过小时守恒、墙的位置、两条路线的账与回本期。');
end;

procedure TChangeoverDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TChangeoverDeskForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the hours card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(360, PaintHours.ClientWidth);
    Bmp.Height := Math.Max(240, PaintHours.ClientHeight);
    DrawHoursCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TChangeoverDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TChangeoverDeskForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TChangeoverDeskForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TChangeoverDeskForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  UpdateTag;
  PaintHours.Invalidate;
  PaintCost.Invalidate;
  PaintBill.Invalidate;
  PaintHours.Update;
  PaintCost.Update;
  PaintBill.Update;
end;

end.
