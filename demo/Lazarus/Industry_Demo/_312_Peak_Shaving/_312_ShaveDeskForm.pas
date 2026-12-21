unit _312_ShaveDeskForm;

{

  Window for demo 312 - peak shaving desk (LCL).

  Ported from S:\Industry_Demo\_312_Peak_Shaving\_312_ShaveDeskForm.pas.

  Light, drawn-on-paper style: hairlines, small numerals, three cards that each
  answer one question and nothing more.

      header / KPI (peak, yearly saving, payback)
      +-----------------------------+---------------------------+
      | one day, ninety-six quarter | the sweep: net against    |
      | hours, with the tariff strip| battery size              |
      | underneath                  +---------------------------+
      |                             | three bills, side by side |
      +-----------------------------+---------------------------+

  Controls: how much of the peak the plant agrees to move, and how big a pack
  it buys.

  Port notes:
    * the window draws with the plain canvas, exactly like demo 311, so no z
      raster and no card manager are involved: three paint boxes, three draw
      procedures, one bitmap for the preview;
    * Prepare is wrapped in try/except in FormCreate as the original does.  A
      throw there would otherwise open a modal box before the window exists and
      leave the acceptance run waiting for a button nobody can press; instead
      the message is carried into the report as a FAIL line;
    * CardSide is alClient and holds CardSweep (alTop, 44 % of the height) above
      CardBill (alClient).  The alClient child has to be declared last in the
      .lfm or it takes the row before the alTop sibling is placed;
    * both combos get their ItemIndex in FormShow behind FSilent: the LCL raises
      EOSError 6 when the index of a csDropDownList is set before the handle
      exists (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _312_ShaveDeskScene;

type
  TShaveDeskForm = class(TForm)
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
    CardLoad: TPanel;
    LblLoadTitle: TLabel;
    LblLoadTag: TLabel;
    PaintLoad: TPaintBox;
    CardSide: TPanel;
    CardSweep: TPanel;
    LblSweepTitle: TLabel;
    PaintSweep: TPaintBox;
    CardBill: TPanel;
    LblBillTitle: TLabel;
    PaintBill: TPaintBox;
    PanelBottom: TPanel;
    LblShareCap: TLabel;
    ComboShare: TComboBox;
    LblCapCap: TLabel;
    ComboCap: TComboBox;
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
    procedure PaintLoadPaint(Sender: TObject);
    procedure PaintSweepPaint(Sender: TObject);
    procedure PaintBillPaint(Sender: TObject);
    procedure ComboShareChange(Sender: TObject);
    procedure ComboCapChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TShaveDeskScene;
    FFatal: string;
    FReady: Boolean;
    FClosed: Boolean;
    FSilent: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateTag;
    procedure UpdateStatus(const ANote: string);
    procedure DrawLoadCard(const C: TCanvas; const W, H: Integer);
    procedure DrawSweepCard(const C: TCanvas; const W, H: Integer);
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
  ShaveForm312: TShaveDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_312_Peak_Shaving';
  SlotHours = 0.25;

{ ------------------------------------------------------------- draw helpers }
{ The paper palette of the Delphi window, same integers: on win32 TColor is
  already $00BBGGRR, so C_(r, g, b) maps straight onto it. }

var
  CPaper, CCard, CHair, CInk, CMuted, CBlue, CAmber, CGreen, CRed, CBand: TColor;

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

{ ------------------------------------------------------------------- window }

procedure TShaveDeskForm.FormCreate(Sender: TObject);
begin
  { Every file this demo writes sits beside the executable. }
  EvidenceBegin('312 peak shaving');

  CPaper := C_(237, 239, 242);
  CCard := C_(255, 255, 255);
  CHair := C_(220, 224, 230);
  CInk := C_(34, 40, 48);
  CMuted := C_(122, 132, 146);
  CBlue := C_(38, 112, 196);
  CAmber := C_(214, 140, 22);
  CGreen := C_(22, 148, 100);
  CRed := C_(198, 62, 62);
  CBand := C_(243, 245, 248);

  FScene := TShaveDeskScene.Create;
  { a throw here would otherwise open a modal box before the window exists and
    leave the acceptance run waiting on a button nobody can press }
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
  CardLoad.Color := CCard;
  CardSide.Color := CPaper;
  CardSweep.Color := CCard;
  CardBill.Color := CCard;

  Caption := '312 削峰台 — 移峰 / 电池 / 需量电费';
  LblTitle.Caption := '削峰台';
  LblSub.Caption := '312 · 能源 · 电费有两半：按小时的能量，按最差一刻钟的需量';
  BtnClose.Caption := '关闭';
  LblLoadTitle.Caption := '一整天的九十六个一刻钟';
  LblLoadTag.Caption := '阴影＝峰段电价，下面那条色带就是价目表';
  LblSweepTitle.Caption := '电池买多大才划算';
  LblBillTitle.Caption := '三张账单';
  LblShareCap.Caption := '移峰比例';
  LblCapCap.Caption := '电池容量';
  BtnExport.Caption := '导出日负荷 CSV';
  BtnAbout.Caption := '关于';

  ComboShare.Items.Clear;
  ComboShare.Items.Add('不移峰');
  ComboShare.Items.Add('移 25% 峰段负荷');
  ComboShare.Items.Add('移 40%（夜里装不下）');

  ComboCap.Items.Clear;
  ComboCap.Items.Add('不装电池');
  ComboCap.Items.Add('2600 kWh / 500 kW');
  ComboCap.Items.Add('1300 kWh / 500 kW');
  ComboCap.Items.Add('3900 kWh / 500 kW');
  { The indices land in FormShow - see the port note in the header. }
end;

procedure TShaveDeskForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TShaveDeskForm.FormShow(Sender: TObject);
begin
  FSilent := True;
  ComboShare.ItemIndex := FScene.ShareIndex;
  ComboCap.ItemIndex := FScene.CapacityIndex;
  FSilent := False;
  Layout;
  UpdateKpi;
  UpdateTag;
  if FFatal <> '' then
      UpdateStatus('准备失败：' + FFatal)
  else
      UpdateStatus('价目表与负荷已就位');
end;

procedure TShaveDeskForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing the window leaves the same evidence a --shot run leaves.  The
    click sweep can reach Close twice (the Close button, then the driver's own
    exit), so only the first pass captures. }
  if FClosed then
      Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TShaveDeskForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TShaveDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintLoad.Invalidate;
  PaintSweep.Invalidate;
  PaintBill.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变化后重绘');
  FReady := True;
end;

procedure TShaveDeskForm.Layout;
var
  W, W2, H: Integer;
begin
  { Three KPI cells across the strip, then the day card at 58 % of the body with
    a 520 px floor, and the side column split 44 / 56 between sweep and bills. }
  W := PanelKpi.ClientWidth - 16;
  if W < 300 then W := 300;
  W2 := W div 3;
  Cell1.Width := W2;
  Cell2.Width := W2;

  W := PanelBody.ClientWidth;
  CardLoad.Width := W * 58 div 100;
  if CardLoad.Width < 520 then CardLoad.Width := 520;
  H := CardSide.ClientHeight;
  CardSweep.Height := H * 44 div 100;
end;

procedure TShaveDeskForm.UpdateKpi;
begin
  Cap1.Caption := '需量峰值';
  Val1.Caption := FormatFloat('#,##0', FScene.DemandBatt) + ' kW';
  Det1.Caption := Format('原来 %s kW，需量电费按最差一刻钟算',
    [FormatFloat('#,##0', FScene.DemandBase)]);

  Cap2.Caption := '一年省';
  Val2.Caption := FormatFloat('#,##0', FScene.AnnualSave) + ' 元';
  Det2.Caption := Format('已扣电池本钱 %s 元/年，省 %.1f%%',
    [FormatFloat('#,##0', FScene.Capex), FScene.SavePct]);

  Cap3.Caption := '回本';
  Val3.Caption := FormatFloat('0.00', FScene.PaybackYears) + ' 年';
  Det3.Caption := Format('电池 %s kWh，日循环 %s kWh',
    [FormatFloat('#,##0', FScene.CapacityKwh),
     FormatFloat('#,##0', FScene.CycleKwhDay)]);
end;

procedure TShaveDeskForm.UpdateTag;
begin
  LblLoadTag.Caption := Format('移峰 %s kWh/天 · 电池循环 %s kWh/天 · 底色是价目表（峰 1.06 / 平 0.62 / 谷 0.32）',
    [FormatFloat('#,##0', FScene.ShiftedKwhDay),
     FormatFloat('#,##0', FScene.CycleKwhDay)]);
end;

procedure TShaveDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('峰值 %s kW ／ 年账单 %s 元 ／ 年省 %s 元 ／ %s',
    [FormatFloat('#,##0', FScene.DemandBatt),
     FormatFloat('#,##0', FScene.BillBatt), FormatFloat('#,##0', FScene.AnnualSave),
     ANote]);
end;

{ ------------------------------------------------------------------- charts }

procedure TShaveDeskForm.DrawLoadCard(const C: TCanvas; const W, H: Integer);
const
  YMax = 2200.0;
var
  PX, PY, PW, PH, I, X, Y, K: Integer;
  Prev, Cur, PK: TPoint;
  Val: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  PX := 54;
  PY := 26;
  PW := W - 54 - 16;
  PH := H - 26 - 92;
  if PH < 90 then PH := 90;

  { the tariff strip is drawn first: bands behind the curves, one per hour }
  for I := 0 to 95 do
    begin
      Val := FScene.PriceAt(I);
      if Val > 0.9 then
        begin
          X := PX + PW * I div 96;
          Seg(C, X, PY, X, PY + PH, C_(250, 236, 232));
        end;
    end;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      Say(C, 6, Y - 8, FormatFloat('#,##0', YMax * (4 - I) / 4), 8, CMuted);
    end;
  Seg(C, PX, PY + PH, PX + PW, PY + PH, CMuted);

  { three curves, thin: this is a drawing, not a poster }
  for K := 0 to 2 do
    begin
      case K of
        0: C.Pen.Color := C_(176, 184, 194);
        1: C.Pen.Color := CAmber;
      else
        C.Pen.Color := CGreen;
      end;
      C.Pen.Width := 2;
      Prev.X := PX;
      Prev.Y := PY + PH - Round(PH * Math.Min(FScene.LoadAt(K, 0) / YMax, 1));
      C.MoveTo(Prev.X, Prev.Y);
      for I := 1 to 95 do
        begin
          Cur.X := PX + PW * I div 95;
          Cur.Y := PY + PH - Round(PH * Math.Min(FScene.LoadAt(K, I) / YMax, 1));
          C.LineTo(Cur.X, Cur.Y);
          Prev := Cur;
        end;
      C.Pen.Width := 1;
    end;

  { the peak of the chosen curve, marked once }
  X := PX + PW * FScene.PeakBatt div 95;
  Y := PY + PH - Round(PH * Math.Min(FScene.DemandBatt / YMax, 1));
  C.Brush.Color := CGreen;
  C.Pen.Color := CGreen;
  C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
  PK.X := X;
  PK.Y := Y;
  if PK.X > PX + PW - 130 then Say(C, PK.X - 132, PY + 2, '峰 ' +
    FormatFloat('#,##0', FScene.DemandBatt) + ' kW', 8, CGreen)
  else
    Say(C, PK.X + 6, PY + 2, '峰 ' + FormatFloat('#,##0', FScene.DemandBatt)
      + ' kW', 8, CGreen);

  for I := 0 to 8 do
    begin
      X := PX + PW * I div 8;
      Seg(C, X, PY + PH, X, PY + PH + 4, CMuted);
      Say(C, X - 6, PY + PH + 6, IntToStr(I * 3), 8, CMuted);
    end;
  Say(C, PX + PW - 22, PY + PH + 22, '时', 8, CMuted);

  { the tariff strip itself, a row of slots coloured by price }
  for I := 0 to 95 do
    begin
      X := PX + PW * I div 96;
      if FScene.PriceAt(I) > 0.9 then Box(C, X, PY + PH + 30, X + PW div 96, PY + PH + 38, C_(226, 138, 120))
      else if FScene.PriceAt(I) < 0.4 then Box(C, X, PY + PH + 30, X + PW div 96, PY + PH + 38, C_(150, 190, 220))
      else Box(C, X, PY + PH + 30, X + PW div 96, PY + PH + 38, C_(196, 204, 214));
    end;

  Say(C, 10, PY + PH + 52, '灰＝原来　橙＝移峰后　绿＝再装电池', 9, CInk);
  Say(C, 10, PY + PH + 70, Format('移峰把 %s kWh 从峰段搬到夜里，路上损耗 6%%；电池再顶 %s kWh',
    [FormatFloat('#,##0', FScene.ShiftedKwhDay),
     FormatFloat('#,##0', FScene.CycleKwhDay)]), 9, CMuted);
end;

procedure TShaveDeskForm.DrawSweepCard(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, X, Y, Y0: Integer;
  XBest, YBest, XZero, LabelY: Integer;
  Lo, Hi, V: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  PX := 62;
  PY := 26;
  PW := W - 62 - 20;
  PH := H - 26 - 44;
  if PH < 60 then PH := 60;

  Lo := 0;
  Hi := 0;
  for I := 0 to FScene.SweepCount - 1 do
    begin
      V := FScene.SweepNetAt(I);
      if V < Lo then Lo := V;
      if V > Hi then Hi := V;
    end;
  if Hi <= 0 then Hi := 1000;
  if Lo >= 0 then Lo := -1000;
  Hi := Hi * 1.15;
  Lo := Lo * 1.15;

  Y0 := PY + Round(PH * Hi / (Hi - Lo));

  for I := 0 to 3 do
    begin
      Y := PY + PH * I div 3;
      Seg(C, PX, Y, PX + PW, Y, CHair);
      Say(C, 6, Y - 8, FormatFloat('#,##0', Hi - (Hi - Lo) * I / 3), 8, CMuted);
    end;
  Seg(C, PX, Y0, PX + PW, Y0, CInk, 1);

  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  for I := 0 to FScene.SweepCount - 1 do
    begin
      X := PX + PW * I div (FScene.SweepCount - 1);
      Y := PY + PH - Round(PH * (FScene.SweepNetAt(I) - Lo) / (Hi - Lo));
      if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
    end;
  C.Pen.Width := 1;

  { the best pack, and the point where the line stops paying }
  XBest := PX + Round(PW * FScene.BestCap / 6000);
  YBest := PY + PH - Round(PH * (FScene.BestNet - Lo) / (Hi - Lo));
  C.Brush.Color := CGreen;
  C.Pen.Color := CGreen;
  C.Ellipse(XBest - 4, YBest - 4, XBest + 4, YBest + 4);
  Say(C, XBest + 6, YBest - 14, '最优 ' + FormatFloat('#,##0', FScene.BestCap), 8, CGreen);

  if FScene.ZeroCap > 0 then
    begin
      XZero := PX + Round(PW * FScene.ZeroCap / 6000);
      Seg(C, XZero, PY, XZero, PY + PH, CRed);
      { ZeroCap can sit close to BestCap, and then the two notes land on the same
        line and paint through each other.  The red one drops a row whenever the
        horizontal gap is small enough for the two texts to touch. }
      LabelY := PY + 2;
      if Abs(XZero - XBest) < 90 then
          LabelY := PY + 20;
      Say(C, Math.Max(PX + 2, XZero - 92), LabelY,
        '过此不划算 ' + FormatFloat('#,##0', FScene.ZeroCap), 8, CRed);
    end;

  for I := 0 to 4 do
    begin
      X := PX + PW * I div 4;
      Say(C, X - 12, PY + PH + 4, FormatFloat('#,##0', 6000 * I / 4), 8, CMuted);
    end;
  Say(C, 6, PY + PH + 20, '元/年　横向：电池 kWh', 8, CMuted);
end;

procedure TShaveDeskForm.DrawBillCard(const C: TCanvas; const W, H: Integer);
var
  X0, Y, RowH, BarMax, I, EB, DB, L1, L2: Integer;
  E, D, Tot, MaxTot: Double;
  Names: array[0..2] of string;
begin
  Box(C, 0, 0, W, H, CCard);
  MaxTot := FScene.BillBase;
  if FScene.BillShift > MaxTot then MaxTot := FScene.BillShift;
  X0 := 74;
  BarMax := W - X0 - 108;
  if BarMax < 60 then BarMax := 60;
  RowH := 40;
  Y := 30;
  Names[0] := '现状';
  Names[1] := '移峰';
  Names[2] := '移峰＋电池';

  for I := 0 to 2 do
    begin
      case I of
        0: begin E := FScene.BillEnergyBase; D := FScene.BillDemandBase; end;
        1: begin E := FScene.BillEnergyShift; D := FScene.BillDemandShift; end;
      else
        E := FScene.BillEnergyBatt; D := FScene.BillDemandBatt;
      end;
      Tot := E + D;
      Say(C, 10, Y + 6, Names[I], 9, CInk, I = 2);
      EB := Round(BarMax * E / MaxTot);
      DB := Round(BarMax * D / MaxTot);
      Box(C, X0, Y, X0 + EB, Y + 20, CBlue);
      Box(C, X0 + EB, Y, X0 + EB + DB, Y + 20, CAmber);
      Say(C, X0 + EB + DB + 6, Y + 3, FormatFloat('#,##0', Tot), 8, CInk);
      Say(C, X0, Y + 22, Format('能量 %s ＋ 需量 %s',
        [FormatFloat('#,##0', E), FormatFloat('#,##0', D)]), 8, CMuted);
      Y := Y + RowH + 18;
    end;

  Y := Y + 2;
  Seg(C, 10, Y, W - 10, Y, CHair);
  Say(C, 10, Y + 6, Format('比现状省 %s 元/年（%.1f%%），电池本钱 %s 元/年',
    [FormatFloat('#,##0', FScene.BillBase - FScene.BillBatt),
     FScene.SavePct, FormatFloat('#,##0', FScene.Capex)]), 9, CGreen);

  L1 := 10;
  L2 := W - 96;
  if H > Y + 46 then
    begin
      Box(C, L1, Y + 28, L1 + 10, Y + 36, CBlue);
      Say(C, L1 + 14, Y + 26, '能量', 8, CMuted);
      Box(C, L1 + 56, Y + 28, L1 + 66, Y + 36, CAmber);
      Say(C, L1 + 70, Y + 26, '需量（×12 个月）', 8, CMuted);
    end;
end;

procedure TShaveDeskForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, C_(255, 246, 246));
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TShaveDeskForm.PaintLoadPaint(Sender: TObject);
begin
  try
    DrawLoadCard(PaintLoad.Canvas, PaintLoad.ClientWidth, PaintLoad.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintLoad.Canvas, PaintLoad.ClientWidth, PaintLoad.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TShaveDeskForm.PaintSweepPaint(Sender: TObject);
begin
  try
    DrawSweepCard(PaintSweep.Canvas, PaintSweep.ClientWidth,
      PaintSweep.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintSweep.Canvas, PaintSweep.ClientWidth,
        PaintSweep.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TShaveDeskForm.PaintBillPaint(Sender: TObject);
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

procedure TShaveDeskForm.ComboShareChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetShare(ComboShare.ItemIndex);
  UpdateKpi;
  UpdateTag;
  PaintLoad.Invalidate;
  PaintSweep.Invalidate;
  PaintBill.Invalidate;
  UpdateStatus('移峰 ' + ComboShare.Text);
end;

procedure TShaveDeskForm.ComboCapChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
      Exit;
  FScene.SetCapacity(ComboCap.ItemIndex);
  UpdateKpi;
  UpdateTag;
  PaintLoad.Invalidate;
  PaintSweep.Invalidate;
  PaintBill.Invalidate;
  UpdateStatus('电池 ' + ComboCap.Text);
end;

procedure TShaveDeskForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  FileName: string;
begin
  FileName := DemoOutFile('shave_day', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('slot,hour,price,base_kw,shift_kw,batt_kw');
    for I := 0 to 95 do
      Lines.Add(Format('%d,%.2f,%.2f,%.1f,%.1f,%.1f',
        [I, I * SlotHours, FScene.PriceAt(I), FScene.LoadAt(0, I),
         FScene.LoadAt(1, I), FScene.LoadAt(2, I)]));
    Lines.Add('cap_kwh,net_year');
    for I := 0 to FScene.SweepCount - 1 do
      Lines.Add(Format('%.0f,%.0f',
        [FScene.SweepCapAt(I), FScene.SweepNetAt(I)]));
    Lines.Add(Format('# demand_base=%.1f demand_shift=%.1f demand_batt=%.1f '
      + 'save=%.0f capex=%.0f best_cap=%.0f zero_cap=%.0f',
      [FScene.DemandBase, FScene.DemandShift, FScene.DemandBatt,
       FScene.AnnualSave, FScene.Capex, FScene.BestCap, FScene.ZeroCap]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TShaveDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 312 ／ 能源·削峰' + sLineBreak + sLineBreak
    + '两兆瓦的厂，一天切成九十六个一刻钟。能量按小时计价，需量按最差的'
    + '那一个一刻钟读表，再乘十二个月。'
    + sLineBreak + sLineBreak
    + Format('现在峰值 %.0f kW，需量电费占账单 %.1f%%。移峰把峰段负荷的 %.0f%% '
      + '搬到夜里（夜里余量 450 kW，路上损耗 6%%）；电池 %.0f kWh / 500 kW，'
      + '往返效率 88%%，每度循环成本 0.05 元，本钱 520 元/kWh·年。',
      [FScene.DemandBase, FScene.BillDemandBase / FScene.BillBase * 100,
       FScene.SharePct, FScene.CapacityKwh])
    + sLineBreak + sLineBreak
    + Format('这一年：账单从 %.0f 元降到 %.0f 元，扣掉电池本钱还省 %.0f 元，'
      + '回本 %.2f 年。扫描说最划算的是 %.0f kWh，再往上就过了 %.0f kWh 那条线。',
      [FScene.BillBase, FScene.BillBatt, FScene.AnnualSave, FScene.PaybackYears,
       FScene.BestCap, FScene.ZeroCap])
    + sLineBreak + sLineBreak
    + '自检：价目表峰段小时数、需量占比、移峰前后的峰值与夜间负荷、'
    + '电池功率上限、不向电网倒送、循环电量上限、扫描曲线有内点最优且会转负、'
    + '年账＝日账×365＋十二个月需量。');
end;

procedure TShaveDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TShaveDeskForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the day card alone, drawn at the size it has on screen, so it
    can be compared with the Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(400, PaintLoad.ClientWidth);
    Bmp.Height := Math.Max(240, PaintLoad.ClientHeight);
    DrawLoadCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TShaveDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TShaveDeskForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TShaveDeskForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TShaveDeskForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  UpdateTag;
  PaintLoad.Invalidate;
  PaintSweep.Invalidate;
  PaintBill.Invalidate;
  PaintLoad.Update;
  PaintSweep.Update;
  PaintBill.Update;
end;

end.
