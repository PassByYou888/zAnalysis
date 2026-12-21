unit _333_ChartBoardForm;

{

  Window for demo 333 - the chart board (LCL).

  Ported from S:\Industry_Demo\_333_Chart_Board\_333_ChartBoardForm.pas.

  Four windows on the left, one data panel on the right, three boards behind
  a combo box.  Every chart is drawn by hand on a TCanvas: no chart control,
  no shared drawing unit, because the point of the demo is the arithmetic of
  the axes - where the 80% line lands, why the OEE is a product, why the
  waterfall has to close.

      header
      KPI strip (output / OEE / defects / cost)
      +---------------------------+----------------------+
      | four chart windows (2 x 2) | data table + notes  |
      +---------------------------+----------------------+
      bottom: board picker, export, about

  Port notes:
    * six chart kinds, one per method, copied line for line - the coordinates
      are the source's, so the preview can be compared pixel for pixel;
    * `Min`/`Max` are spelled `Math.Min`/`Math.Max`: a `Windows` import would
      have shadowed them with the LongInt overloads;
    * `TEncoding.UTF8` has no FPC counterpart, so the csv goes through the same
      `DemoWriteCsv` the rest of the batch uses;
    * the combo index is set in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _333_ChartBoardScene;

type
  TChartBoardForm = class(TForm)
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
    CardPhoto: TPanel;
    LblPhotoTitle: TLabel;
    LblPhotoTag: TLabel;
    PaintPhoto: TPaintBox;
    CardCheck: TPanel;
    LblCheckTitle: TLabel;
    LblCheckTag: TLabel;
    PaintCheck: TPaintBox;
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
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TChartBoardScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FBoard: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawGrid(const C: TCanvas; const W, H: Integer);
    procedure DrawPanel(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
    procedure ChartBars(const C: TCanvas; const R: TRect);
    procedure ChartLine(const C: TCanvas; const R: TRect);
    procedure ChartReasons(const C: TCanvas; const R: TRect);
    procedure ChartDonut(const C: TCanvas; const R: TRect);
    procedure ChartPareto(const C: TCanvas; const R: TRect);
    procedure ChartWaterfall(const C: TCanvas; const R: TRect);
    procedure ChartGauge(const C: TCanvas; const R: TRect);
    procedure ChartLines(const C: TCanvas; const R: TRect);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  ChartBoardForm333: TChartBoardForm;

implementation

{$R *.lfm}

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;
  CGrid, CPale, CBlue2, CGreen2: TColor;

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

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(XRight - C.TextWidth(S), Y, S);
  C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Frame(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
begin
  C.Brush.Style := bsClear;
  C.Pen.Color := AColor;
  C.Rectangle(X1, Y1, X2, Y2);
  C.Pen.Color := CInk;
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

function Pick(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

{ a chart window: title strip, plotting area, and a caption line }
function PlotRect(const R: TRect): TRect;
begin
  Result := Rect(R.Left + 34, R.Top + 26, R.Right - 10, R.Bottom - 22);
end;

procedure WinFrame(const C: TCanvas; const R: TRect; const ATitle, ASub: string);
begin
  Box(C, R.Left, R.Top, R.Right, R.Bottom, CCard);
  Frame(C, R.Left, R.Top, R.Right, R.Bottom, C_(228, 228, 222));
  Say(C, R.Left + 8, R.Top + 4, ATitle, 8, CInk, True);
  SayNum(C, R.Right - 8, R.Top + 5, ASub, 7, CMuted);
end;

procedure AxisLeft(const C: TCanvas; const P: TRect; const AMax: Double;
  const ATicks: Integer; const AUnit: string);
var
  I, Y: Integer;
begin
  for I := 1 to ATicks do
    begin
      Y := P.Bottom - Round((P.Bottom - P.Top) * I / ATicks);
      Seg(C, P.Left, Y, P.Right, Y, CGrid);
      SayNum(C, P.Left - 4, Y - 6, FormatFloat('0', AMax * I / ATicks), 6, CMuted);
    end;
  Seg(C, P.Left, P.Bottom, P.Right, P.Bottom, C_(200, 200, 194));
  if AUnit <> '' then
    Say(C, P.Left - 32, P.Top - 2, AUnit, 6, CMuted);
end;

procedure TChartBoardForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('333 chart board');

  CDesk := C_(232, 234, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 213, 208);
  CInk := C_(32, 33, 31);
  CMuted := C_(116, 117, 112);
  CRed := C_(174, 56, 44);
  CGreen := C_(34, 104, 72);
  CBlue := C_(40, 74, 126);
  CAmber := C_(184, 130, 34);
  CGrid := C_(232, 232, 226);
  CPale := C_(244, 244, 239);
  CBlue2 := C_(120, 142, 178);
  CGreen2 := C_(120, 168, 140);

  FScene := TChartBoardScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardPhoto.Color := CCard;
  CardCheck.Color := CCard;

  Caption := '333 图表看板 — 四个窗口，三块板';
  LblTitle.Caption := '图 表 看 板';
  LblSub.Caption := '333 · 车间三块板 · 柱/折线/环形/帕累托/瀑布/仪表全部手画，坐标轴自己算';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '四 个 窗 口';
  LblPhotoTag.Caption := '每块板四个窗口，换板只换数据与图形，坐标轴现算';
  LblCheckTitle.Caption := '数 据 面 板';
  LblCheckTag.Caption := '窗口里每个数都在这张表上，加起来对得上';

  LblPickCap.Caption := '看板';
  BtnExport.Caption := '导出数据';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add(FScene.BoardName(0));
  ComboPick.Items.Add(FScene.BoardName(1));
  ComboPick.Items.Add(FScene.BoardName(2));
end;

procedure TChartBoardForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TChartBoardForm.FormShow(Sender: TObject);
begin
  { The board starts on production, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 0;
  FSilent := False;
  FBoard := ComboPick.ItemIndex;
  if FBoard < 0 then FBoard := 0;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('先看生产板：柱是产出，横线是目标');
end;

procedure TChartBoardForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TChartBoardForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TChartBoardForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，四个窗格按新宽高重新切');
  FReady := True;
end;

procedure TChartBoardForm.Layout;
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
  Cell2.Left := Cell1.Left + W;
  Cell3.Left := Cell2.Left + W;
  Cell4.Left := Cell3.Left + W;

  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 62 div 100;
  if CardPhoto.Width < 520 then CardPhoto.Width := 520;
  if CardPhoto.Width > W - 360 then CardPhoto.Width := W - 360;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TChartBoardForm.UpdateKpi;
var
  D: TBoardData;
begin
  D := FScene.Data;
  Cap1.Caption := '周 产 出';
  Val1.Caption := FormatFloat('0', FScene.OutputSum);
  Det1.Caption := '12 周合计，目标每周 1200 件';

  Cap2.Caption := 'O E E';
  Val2.Caption := FormatFloat('0.0', D.Oee * 100) + '%';
  Det2.Caption := '92% × 88% × 97%，不是三个数的平均';

  Cap3.Caption := '不 良';
  Val3.Caption := FormatFloat('0', FScene.DefectSum) + ' 件';
  Det3.Caption := '毛刺一类占 41.8%，前三类占 86%';

  Cap4.Caption := '单 件 成 本';
  Val4.Caption := FormatFloat('0.00', D.CostTotal);
  Det4.Caption := '材料 12.4 占了 ' + FormatFloat('0', D.Cost[0] / D.CostTotal * 100)
    + '%';
end;

procedure TChartBoardForm.UpdateStatus(const ANote: string);
var
  D: TBoardData;
begin
  D := FScene.Data;
  LblStatus.Caption := Format('%s ／ 产出 %s 件 ／ OEE %.1f%% ／ 停机 %s 分钟 ／ 不良 %s 件 ／ 成本 %.2f 元 ｜ %s',
    [FScene.BoardName(FBoard), FormatFloat('0', FScene.OutputSum),
     D.Oee * 100, FormatFloat('0', FScene.DowntimeSum),
     FormatFloat('0', FScene.DefectSum), D.CostTotal, ANote]);
end;

{ ------------------------------------------------------------------ charts }

procedure TChartBoardForm.ChartBars(const C: TCanvas; const R: TRect);
var
  P: TRect;
  D: TBoardData;
  I, BW, Gap, X, Y, TargetY: Integer;
  MaxV: Double;
begin
  WinFrame(C, R, '周产出与目标', '件 / 周');
  P := PlotRect(R);
  D := FScene.Data;
  MaxV := 1400;
  AxisLeft(C, P, MaxV, 4, '');
  Gap := 4;
  BW := (P.Right - P.Left - Gap * (CbWeeks - 1)) div CbWeeks;
  if BW < 3 then BW := 3;
  for I := 0 to CbWeeks - 1 do
    begin
      X := P.Left + I * (BW + Gap);
      Y := P.Bottom - Round((P.Bottom - P.Top) * D.Output[I] / MaxV);
      Box(C, X, Y, X + BW, P.Bottom, Pick(D.Output[I] >= D.Target, CBlue, CBlue2));
      if (I mod 2 = 0) then
        Say(C, X, P.Bottom + 3, IntToStr(I + 1), 6, CMuted);
    end;
  TargetY := P.Bottom - Round((P.Bottom - P.Top) * D.Target / MaxV);
  Seg(C, P.Left, TargetY, P.Right, TargetY, CRed, 2);
  Say(C, P.Right - 62, TargetY - 14, '目标 1200', 6, CRed, True);
  Say(C, R.Left + 8, R.Bottom - 16, '灰蓝 = 未达标；深蓝 = 达标。九周达标，三周没到。',
    7, CMuted);
end;

procedure TChartBoardForm.ChartLine(const C: TCanvas; const R: TRect);
var
  P: TRect;
  D: TBoardData;
  I, X, Y, X0, Y0: Integer;
  Cum, CumT, MaxV: Double;
begin
  WinFrame(C, R, '累计产出与累计目标', '件');
  P := PlotRect(R);
  D := FScene.Data;
  MaxV := 0;
  Cum := 0;
  for I := 0 to CbWeeks - 1 do
    begin
      Cum := Cum + D.Output[I];
      if Cum > MaxV then MaxV := Cum;
    end;
  MaxV := MaxV * 1.08;
  AxisLeft(C, P, MaxV, 3, '');

  Cum := 0;
  CumT := 0;
  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  X0 := 0;
  Y0 := 0;
  for I := 0 to CbWeeks - 1 do
    begin
      Cum := Cum + D.Output[I];
      X := P.Left + Round((P.Right - P.Left) * I / (CbWeeks - 1));
      Y := P.Bottom - Round((P.Bottom - P.Top) * Cum / MaxV);
      if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
      X0 := X;
      Y0 := Y;
    end;
  C.Pen.Width := 1;

  CumT := 0;
  C.Pen.Color := CRed;
  C.Pen.Width := 1;
  for I := 0 to CbWeeks - 1 do
    begin
      CumT := CumT + D.Target;
      X := P.Left + Round((P.Right - P.Left) * I / (CbWeeks - 1));
      Y := P.Bottom - Round((P.Bottom - P.Top) * CumT / MaxV);
      if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
    end;
  if X0 > 0 then
    Box(C, X0 - 2, Y0 - 2, X0 + 3, Y0 + 3, CBlue);
  Say(C, R.Left + 8, R.Bottom - 16, '蓝 = 实际累计，红 = 计划累计；两线之间就是缺口，不靠文字。',
    7, CMuted);
end;

procedure TChartBoardForm.ChartReasons(const C: TCanvas; const R: TRect);
var
  P: TRect;
  D: TBoardData;
  I, BW, Gap, X, Y: Integer;
  MaxV: Double;
begin
  WinFrame(C, R, '停机原因（分钟）', '横条');
  P := Rect(R.Left + 46, R.Top + 26, R.Right - 30, R.Bottom - 22);
  D := FScene.Data;
  MaxV := 0;
  for I := 0 to CbDowntimeKinds - 1 do
    if D.Downtime[I] > MaxV then MaxV := D.Downtime[I];
  Gap := 6;
  BW := (P.Bottom - P.Top - Gap * (CbDowntimeKinds - 1)) div CbDowntimeKinds;
  if BW < 4 then BW := 4;
  for I := 0 to CbDowntimeKinds - 1 do
    begin
      Y := P.Top + I * (BW + Gap);
      Say(C, R.Left + 8, Y + BW div 2 - 6, D.DowntimeName[I], 7, CMuted);
      Box(C, P.Left, Y, P.Right, Y + BW, CPale);
      X := P.Left + Round((P.Right - P.Left) * D.Downtime[I] / MaxV);
      Box(C, P.Left, Y, X, Y + BW, Pick(I = 0, CRed, CBlue2));
      SayNum(C, R.Right - 6, Y + BW div 2 - 6, FormatFloat('0', D.Downtime[I]), 7,
        CInk);
    end;
  Say(C, R.Left + 8, R.Bottom - 16, '换型 320 分钟一项就占四成：这是工艺问题，不是工人问题。',
    7, CMuted);
end;

procedure TChartBoardForm.ChartDonut(const C: TCanvas; const R: TRect);
var
  D: TBoardData;
  CX, CY, Rad, I, X, Y: Integer;
  Start, Sweep: Double;
  Cols: array [0 .. 2] of TColor;
begin
  WinFrame(C, R, '三条线负荷', '环形');
  D := FScene.Data;
  Rad := Math.Min(R.Right - R.Left, R.Bottom - R.Top) div 2 - 34;
  if Rad < 30 then Rad := 30;
  CX := R.Left + (R.Right - R.Left) div 2 - 24;
  CY := R.Top + 26 + Rad + 4;
  if CY + Rad > R.Bottom - 8 then CY := R.Bottom - 8 - Rad;
  Cols[0] := CBlue;
  Cols[1] := CAmber;
  Cols[2] := CGreen;

  Start := -Pi / 2;
  for I := 0 to 2 do
    begin
      Sweep := D.Load[I] / 100 * 2 * Pi;
      C.Brush.Color := Cols[I];
      C.Brush.Style := bsSolid;
      C.Pen.Color := CCard;
      C.Pen.Width := 2;
      C.Pie(CX - Rad, CY - Rad, CX + Rad, CY + Rad,
        Round(CX + Rad * Cos(Start)), Round(CY + Rad * Sin(Start)),
        Round(CX + Rad * Cos(Start + Sweep)),
        Round(CY + Rad * Sin(Start + Sweep)));
      Start := Start + Sweep;
    end;
  C.Pen.Width := 1;
  C.Pen.Color := CInk;
  C.Brush.Color := CCard;
  C.Brush.Style := bsSolid;
  C.Ellipse(CX - Rad div 2, CY - Rad div 2, CX + Rad div 2, CY + Rad div 2);
  C.Brush.Style := bsClear;
  SayNum(C, CX + 18, CY - 8,
    FormatFloat('0', D.Load[0]) + '/' + FormatFloat('0', D.Load[1]) + '/'
    + FormatFloat('0', D.Load[2]), 7, CMuted);

  X := R.Right - 78;
  Y := R.Top + 34;
  for I := 0 to 2 do
    begin
      Box(C, X, Y + 3, X + 8, Y + 11, Cols[I]);
      Say(C, X + 12, Y, D.LoadName[I] + ' ' + FormatFloat('0', D.Load[I]) + '%',
        7, CInk);
      Inc(Y, 16);
    end;
  Say(C, R.Left + 8, R.Bottom - 16, '三线加起来 100%：环形图唯一比柱图强的地方。', 7, CMuted);
end;

procedure TChartBoardForm.ChartPareto(const C: TCanvas; const R: TRect);
var
  P: TRect;
  D: TBoardData;
  I, BW, Gap, X, Y, Y80: Integer;
  Px, Py, Lx, Ly: Integer;
  MaxV: Double;
begin
  WinFrame(C, R, '缺陷帕累托', '件 + 累计 %');
  P := PlotRect(R);
  D := FScene.Data;
  MaxV := 50;
  AxisLeft(C, P, MaxV, 2, '');
  Gap := 8;
  BW := (P.Right - P.Left - Gap * (CbDefectKinds - 1)) div CbDefectKinds;
  if BW < 4 then BW := 4;
  for I := 0 to CbDefectKinds - 1 do
    begin
      X := P.Left + I * (BW + Gap);
      Y := P.Bottom - Round((P.Bottom - P.Top) * D.Defects[I] / MaxV);
      Box(C, X, Y, X + BW, P.Bottom, Pick(I < 3, CBlue, CBlue2));
      Say(C, X, P.Bottom + 3, D.DefectName[I], 6, CMuted);
      SayNum(C, X + BW, Y - 12, FormatFloat('0', D.Defects[I]), 6, CInk);
    end;

  { cumulative line, on its own 0..100 scale }
  Lx := 0;
  Ly := 0;
  C.Pen.Color := CRed;
  C.Pen.Width := 2;
  for I := 0 to CbDefectKinds - 1 do
    begin
      Px := P.Left + I * (BW + Gap) + BW div 2;
      Py := P.Bottom - Round((P.Bottom - P.Top) * D.Pareto[I] / 100);
      if I = 0 then C.MoveTo(Px, Py) else C.LineTo(Px, Py);
      Lx := Px;
      Ly := Py;
    end;
  C.Pen.Width := 1;
  Y80 := P.Bottom - Round((P.Bottom - P.Top) * 0.8);
  Seg(C, P.Left, Y80, P.Right, Y80, CAmber, 1);
  Say(C, P.Left + 2, Y80 - 12, '80%', 6, CAmber, True);
  if Lx > 0 then
    begin
      Box(C, Lx - 2, Ly - 2, Lx + 3, Ly + 3, CRed);
      SayNum(C, Lx, Ly - 14, FormatFloat('0.0', D.Pareto[CbDefectKinds - 1]) + '%',
        6, CRed);
    end;
  Say(C, R.Left + 8, R.Bottom - 16, '前三类 86.4%：做完这三个，剩下两个不值得排计划。', 7, CMuted);
end;

procedure TChartBoardForm.ChartWaterfall(const C: TCanvas; const R: TRect);
var
  P: TRect;
  D: TBoardData;
  I, BW, Gap, X, Y0, Y1: Integer;
  Run, MaxV: Double;
begin
  WinFrame(C, R, '单件成本瀑布', '元 / 件');
  P := PlotRect(R);
  D := FScene.Data;
  MaxV := 24;
  AxisLeft(C, P, MaxV, 4, '');
  Gap := 6;
  BW := (P.Right - P.Left - Gap * CbCostItems) div (CbCostItems + 1);
  if BW < 4 then BW := 4;
  Run := 0;
  for I := 0 to CbCostItems - 1 do
    begin
      X := P.Left + I * (BW + Gap);
      Y0 := P.Bottom - Round((P.Bottom - P.Top) * Run / MaxV);
      Run := Run + D.Cost[I];
      Y1 := P.Bottom - Round((P.Bottom - P.Top) * Run / MaxV);
      Box(C, X, Y1, X + BW, Y0, Pick(I = 0, CBlue, CBlue2));
      Say(C, X, P.Bottom + 3, D.CostName[I], 6, CMuted);
      SayNum(C, X + BW, Y1 - 12, FormatFloat('0.0', D.Cost[I]), 6, CInk);
      if I < CbCostItems - 1 then
        Seg(C, X + BW, Y0, X + BW + Gap, Y0, C_(206, 206, 200), 1);
    end;
  X := P.Left + CbCostItems * (BW + Gap);
  Y1 := P.Bottom - Round((P.Bottom - P.Top) * D.CostTotal / MaxV);
  Box(C, X, Y1, X + BW, P.Bottom, CInk);
  Say(C, X, P.Bottom + 3, '合计', 6, CInk, True);
  SayNum(C, X + BW + 2, Y1 - 12, FormatFloat('0.00', D.CostTotal), 6, CInk, True);
  Say(C, R.Left + 8, R.Bottom - 16, '瀑布最后一根必须等于合计：不等就是漏了一项。', 7, CMuted);
end;

procedure TChartBoardForm.ChartGauge(const C: TCanvas; const R: TRect);
var
  D: TBoardData;
  CX, CY, Rad, I, X, Y, Px, Py: Integer;
  Ang, Frac: Double;
begin
  WinFrame(C, R, '产出达成率', '仪表');
  D := FScene.Data;
  Rad := Math.Min(R.Right - R.Left, R.Bottom - R.Top) div 2 - 30;
  if Rad < 28 then Rad := 28;
  CX := R.Left + (R.Right - R.Left) div 2;
  CY := R.Bottom - 30;
  if CY - Rad < R.Top + 24 then CY := R.Top + 24 + Rad;

  C.Brush.Style := bsClear;
  C.Pen.Color := C_(232, 232, 226);
  C.Pen.Width := 12;
  C.Arc(CX - Rad, CY - Rad, CX + Rad, CY + Rad,
    Round(CX + Rad * 10), CY, Round(CX - Rad * 10), CY);
  C.Pen.Width := 1;

  Frac := Math.Min(1.0, D.Achieve / 100);
  Ang := Pi - Frac * Pi;
  Px := Round(CX + Rad * Cos(Ang));
  Py := Round(CY - Rad * Sin(Ang));
  C.Pen.Color := Pick(D.Achieve >= 100, CGreen, CAmber);
  C.Pen.Width := 12;
  for I := 0 to 24 do
    begin
      Ang := Pi - Pi * Frac * I / 24;
      X := Round(CX + Rad * Cos(Ang));
      Y := Round(CY - Rad * Sin(Ang));
      if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
    end;
  C.Pen.Width := 1;
  C.Pen.Color := CInk;
  Seg(C, CX, CY, Px, Py, CInk, 2);
  C.Brush.Color := CInk;
  C.Brush.Style := bsSolid;
  C.Ellipse(CX - 4, CY - 4, CX + 4, CY + 4);
  C.Brush.Style := bsClear;

  SayNum(C, CX + 30, CY - 44, FormatFloat('0.0', D.Achieve) + '%', 13,
    Pick(D.Achieve >= 100, CGreen, CInk), True);
  Say(C, CX - 26, CY + 6, '0', 6, CMuted);
  Say(C, CX + Rad - 14, CY + 6, '100', 6, CMuted);
  Say(C, R.Left + 8, R.Bottom - 16, '93.7% 不是 100%：针偏一点，别画成满格。', 7, CMuted);
end;

procedure TChartBoardForm.ChartLines(const C: TCanvas; const R: TRect);
var
  P: TRect;
  D: TBoardData;
  I, BW, Gap, X, Y, MaxV: Integer;
  LimitY: Integer;
begin
  WinFrame(C, R, '三条线不良率', '千件不良');
  P := PlotRect(R);
  D := FScene.Data;
  MaxV := 20;
  AxisLeft(C, P, MaxV, 2, '‰');
  Gap := 18;
  BW := (P.Right - P.Left - Gap * 2) div 3;
  if BW < 6 then BW := 6;
  for I := 0 to 2 do
    begin
      X := P.Left + I * (BW + Gap) + 6;
      Y := P.Bottom - Round((P.Bottom - P.Top) * D.LineDefect[I] / MaxV);
      Box(C, X, Y, X + BW, P.Bottom,
        Pick(D.LineDefect[I] <= 10, CGreen2, CRed));
      Say(C, X + BW div 2 - 8, P.Bottom + 3, D.LoadName[I], 6, CMuted);
      SayNum(C, X + BW div 2 + 8, Y - 12, FormatFloat('0.0', D.LineDefect[I]), 6,
        CInk);
    end;
  LimitY := P.Bottom - Round((P.Bottom - P.Top) * 10 / MaxV);
  Seg(C, P.Left, LimitY, P.Right, LimitY, CAmber, 1);
  Say(C, P.Left + 2, LimitY - 12, '目标 10‰', 6, CAmber, True);
  Say(C, R.Left + 8, R.Bottom - 16, '二线 12.4‰ 是唯一越线的：先查它，别三条线一起开会。',
    7, CMuted);
end;

{ ------------------------------------------------------------------ board }

procedure TChartBoardForm.DrawGrid(const C: TCanvas; const W, H: Integer);
var
  GapX, GapY, GX, GY, I: Integer;
  R: TRect;
begin
  Box(C, 0, 0, W, H, CDesk);
  GapX := 8;
  GapY := 8;
  GX := (W - 24 - GapX) div 2;
  GY := (H - 24 - GapY) div 2;
  if GX < 120 then GX := 120;
  if GY < 100 then GY := 100;

  for I := 0 to 3 do
    begin
      R := Rect(12 + (I mod 2) * (GX + GapX), 12 + (I div 2) * (GY + GapY),
        12 + (I mod 2) * (GX + GapX) + GX, 12 + (I div 2) * (GY + GapY) + GY);
      try
        case FBoard of
          0:
            case I of
              0: ChartBars(C, R);
              1: ChartLine(C, R);
              2: ChartReasons(C, R);
              3: ChartDonut(C, R);
            end;
          1:
            case I of
              0: ChartPareto(C, R);
              1: ChartLines(C, R);
              2: ChartReasons(C, R);
              3: ChartDonut(C, R);
            end;
        else
          case I of
            0: ChartWaterfall(C, R);
            1: ChartGauge(C, R);
            2: ChartBars(C, R);
            3: ChartDonut(C, R);
          end;
        end;
      except
        on E: Exception do
          begin
            Box(C, R.Left, R.Top, R.Right, R.Bottom, CCard);
            Say(C, R.Left + 8, R.Top + 8, '窗口绘制失败', 8, CRed, True);
            Say(C, R.Left + 8, R.Top + 26, E.ClassName, 7, CInk);
          end;
      end;
    end;
end;

procedure TChartBoardForm.DrawPanel(const C: TCanvas; const W, H: Integer);
var
  D: TBoardData;
  Y, I: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  D := FScene.Data;
  Say(C, 14, 8, FScene.BoardName(FBoard), 10, CInk, True);
  Seg(C, 14, 30, W - 14, 30, CRule);

  Y := 38;
  Say(C, 14, Y, '周产出', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0', FScene.OutputSum) + ' 件', 8, CInk);
  Y := Y + 18;
  Say(C, 14, Y, '周均 / 目标', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0', FScene.OutputSum / CbWeeks) + ' / '
    + FormatFloat('0', D.Target), 8, CInk);
  Y := Y + 18;
  Say(C, 14, Y, 'OEE（乘积）', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0.0', D.Oee * 100) + '%', 8, CInk);
  Y := Y + 18;
  Say(C, 14, Y, '停机合计', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0', FScene.DowntimeSum) + ' 分钟', 8, CInk);
  Y := Y + 18;
  Say(C, 14, Y, '不良合计', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0', FScene.DefectSum) + ' 件', 8, CInk);
  Y := Y + 18;
  Say(C, 14, Y, '单件成本', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0.00', D.CostTotal) + ' 元', 8, CInk);

  Y := Y + 26;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Y := Y + 8;
  Say(C, 14, Y, '明细（窗口里的数都在这）', 8, CInk, True);
  Y := Y + 18;

  case FBoard of
    0:
      begin
        for I := 0 to CbDowntimeKinds - 1 do
          begin
            if Y + 16 > H - 8 then Break;
            Say(C, 14, Y, D.DowntimeName[I], 7, CMuted);
            SayNum(C, W - 60, Y, FormatFloat('0', D.Downtime[I]), 7, CInk);
            SayNum(C, W - 14, Y, FormatFloat('0',
              D.Downtime[I] / FScene.DowntimeSum * 100) + '%', 7, CMuted);
            Inc(Y, 16);
          end;
      end;
    1:
      begin
        for I := 0 to CbDefectKinds - 1 do
          begin
            if Y + 16 > H - 8 then Break;
            Say(C, 14, Y, D.DefectName[I], 7, CMuted);
            SayNum(C, W - 60, Y, FormatFloat('0', D.Defects[I]), 7, CInk);
            SayNum(C, W - 14, Y, FormatFloat('0.0', D.Pareto[I]) + '%', 7,
              Pick(D.Pareto[I] >= 80, CAmber, CMuted));
            Inc(Y, 16);
          end;
      end;
  else
    for I := 0 to CbCostItems - 1 do
      begin
        if Y + 16 > H - 8 then Break;
        Say(C, 14, Y, D.CostName[I], 7, CMuted);
        SayNum(C, W - 60, Y, FormatFloat('0.0', D.Cost[I]), 7, CInk);
        SayNum(C, W - 14, Y, FormatFloat('0', D.Cost[I] / D.CostTotal * 100) + '%',
          7, CMuted);
        Inc(Y, 16);
      end;
  end;

  if Y + 32 < H then
    begin
      Seg(C, 14, Y + 6, W - 14, Y + 6, CRule);
      Say(C, 14, Y + 12, '图不是装饰：每个窗口回答一个问题。', 7, CAmber);
      Say(C, 14, Y + 28, '答不出的窗口就写"数据没接"，别画假柱。', 7, CAmber);
    end;
end;

procedure TChartBoardForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TChartBoardForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawGrid(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TChartBoardForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawPanel(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TChartBoardForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FBoard := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  case FBoard of
    0: UpdateStatus('生产板：柱与目标线、累计缺口、停机原因、三线负荷');
    1: UpdateStatus('质量板：帕累托的 80% 线是收手的地方');
  else
    UpdateStatus('成本板：瀑布最后一根必须等于合计');
  end;
end;

procedure TChartBoardForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  D: TBoardData;
  I: Integer;
  FileName: string;
begin
  D := FScene.Data;
  FileName := DemoOutFile('board_data', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('kind,name,value,share_or_cum');
    for I := 0 to CbWeeks - 1 do
      Lines.Add(Format('output,第%d周,%.0f,%.1f', [I + 1, D.Output[I],
        D.Output[I] / D.Target * 100]));
    for I := 0 to CbDowntimeKinds - 1 do
      Lines.Add(Format('downtime,%s,%.0f,%.1f', [D.DowntimeName[I],
        D.Downtime[I], D.Downtime[I] / FScene.DowntimeSum * 100]));
    for I := 0 to CbDefectKinds - 1 do
      Lines.Add(Format('defect,%s,%.0f,%.1f', [D.DefectName[I], D.Defects[I],
        D.Pareto[I]]));
    for I := 0 to CbCostItems - 1 do
      Lines.Add(Format('cost,%s,%.2f,%.1f', [D.CostName[I], D.Cost[I],
        D.Cost[I] / D.CostTotal * 100]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TChartBoardForm.BtnAboutClick(Sender: TObject);
var
  D: TBoardData;
begin
  D := FScene.Data;
  ShowMessage('演示 333 ／ 图表看板：三块板，每块四个窗口，图形全部手画'
    + sLineBreak + sLineBreak
    + '为什么 OEE 是乘积：可用率 92%、性能 88%、合格率 97%，'
    + '平均出来是 92.3%，乘积是 78.5%。真实产线时间是乘出来的，'
    + '不是平均出来的，差的那 14 个点就是三个环节各自的损耗叠加。'
    + sLineBreak + sLineBreak
    + '为什么帕累托要排序再累加：不排序的叫柱状图。排完累加，'
    + '80% 线才会落在第三类上，前三个缺陷类型就是全部整改计划。'
    + sLineBreak + sLineBreak
    + '为什么瀑布必须闭合：每一根是"再加一项"，最后一根是合计；'
    + '两者不等，说明有一项没进瀑布，或者进了两次。'
    + sLineBreak + sLineBreak
    + Format('当前 %s：周产出合计 %.0f 件，达成率 %.1f%%，单件成本 %.2f 元。',
      [FScene.BoardName(FBoard), FScene.OutputSum, D.Achieve, D.CostTotal]));
end;

procedure TChartBoardForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TChartBoardForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the four chart windows on the left card - the grid, not the
    data panel, and that is what the Delphi source captures. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(640, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(460, PaintPhoto.ClientHeight);
    DrawGrid(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TChartBoardForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TChartBoardForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TChartBoardForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TChartBoardForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
