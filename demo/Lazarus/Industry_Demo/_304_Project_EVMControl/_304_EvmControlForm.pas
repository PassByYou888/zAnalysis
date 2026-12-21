unit _304_EvmControlForm;

{

  Window for demo 304 - earned value and critical path control desk (LCL).

  Ported from S:\Industry_Demo\_304_Project_EVMControl\_304_EvmControlForm.pas.

  A monthly project review: three cumulative curves against a data date, the
  forecast that the curves imply, and the network that decides whether a slip
  is a delay or a claim.

      header / KPI strip (SPI, CPI, EAC, TCPI)
      +-------------+------------------------------+------------------+
      | forecast    | cumulative PV / EV / AC      | network table    |
      | bars        | (data date rule)             | (real grid)      |
      | (BAC/EAC/AC +----------------------------+------------------+
      |  /ETC/VAC)  | network bars: work + float   | memo             |
      +-------------+------------------------------+------------------+

  Port notes:
    * TGridPanel does not exist in LCL; the four KPI cells are equalised by
      width in LayoutKpiCells and still come from the .lfm;
    * VCL `AlignWithMargins` + `Margins` is `BorderSpacing` here - LCL registers
      Margins only as a skipped compatibility property, so a copied
      `Margins.Left` would compile and do nothing;
    * the paint boxes fill their card edge to edge, exactly as the VCL build
      did: the .dfm carries Margins 6 on both paint boxes but the shipped
      Delphi screenshot shows the plots flush with the card, so the margins are
      not reproduced;
    * two charts, two TLearnCanvas and two bitmaps, each rendered by SetSize /
      Draw* / Flush / RasterToBitmap - the one-call VCL helper is not here;
    * the .dfm kept every caption as '--' and the VCL build set them from code
      because the designer file is ASCII; that split is kept.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, ComCtrls, LCLType,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _304_EvmControlScene;

type
  TEvmControlForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSubtitle: TLabel;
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
    PanelLeft: TPanel;
    LblForecastTitle: TLabel;
    PanelR1: TPanel;
    LblRC1: TLabel;
    Bar1: TProgressBar;
    LblRV1: TLabel;
    PanelR2: TPanel;
    LblRC2: TLabel;
    Bar2: TProgressBar;
    LblRV2: TLabel;
    PanelR3: TPanel;
    LblRC3: TLabel;
    Bar3: TProgressBar;
    LblRV3: TLabel;
    PanelR4: TPanel;
    LblRC4: TLabel;
    Bar4: TProgressBar;
    LblRV4: TLabel;
    PanelR5: TPanel;
    LblRC5: TLabel;
    Bar5: TProgressBar;
    LblRV5: TLabel;
    LblFNote: TLabel;
    LblFScale: TLabel;
    MemoHow: TMemo;
    PanelRight: TPanel;
    LblNetTitle: TLabel;
    PanelNetHead: TPanel;
    LblNH1: TLabel;
    LblNH2: TLabel;
    LblNH3: TLabel;
    LblNH4: TLabel;
    GridNet: TStringGrid;
    LblMemoTitle: TLabel;
    MemoInfo: TMemo;
    PanelCenter: TPanel;
    PanelCurves: TPanel;
    LblCurveTag: TLabel;
    PaintCurves: TPaintBox;
    PanelGantt: TPanel;
    LblGanttTag: TLabel;
    PaintGantt: TPaintBox;
    PanelBottom: TPanel;
    BtnResample: TButton;
    LblDateCap: TLabel;
    ComboDate: TComboBox;
    LblMethodCap: TLabel;
    ComboMethod: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintCurvesPaint(Sender: TObject);
    procedure PaintGanttPaint(Sender: TObject);
    procedure BtnResampleClick(Sender: TObject);
    procedure ComboDateChange(Sender: TObject);
    procedure ComboMethodChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TEvmControlScene;
    FCurveCanvas, FGanttCanvas: TLearnCanvas;
    FCurveBitmap, FGanttBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    { Set while the initial combo selections are applied, so a programmatic
      selection does not run the change handler before the first full pass. }
    FSilent: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure UpdateForecast;
    procedure UpdateMemo;
    procedure FillNetTable;
    procedure LayoutKpiCells;
    procedure UpdateStatus(const ANote: string);
    function ExportDeviation(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _304_EvmControlForm as well, so the instance cannot. }
  DemoForm304: TEvmControlForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_304_Project_EVMControl';
  { The four review points the combo offers.  Index 3 is the end of month four,
    the data date the demo narrative is written around. }
  DatePoints: array[0..3] of Integer = (3, 5, 7, 9);

procedure TEvmControlForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoExeDir;
  EvidenceBegin('304 project evm control');

  FCurveBitmap := Graphics.TBitmap.Create;
  FCurveBitmap.PixelFormat := pf24bit;
  FGanttBitmap := Graphics.TBitmap.Create;
  FGanttBitmap.PixelFormat := pf24bit;
  FSeed := 20261204;

  EvidenceNote('stage create.scene.begin');
  FScene := TEvmControlScene.Create(DemoBoot(DemoFolder));
  FScene.Prepare;
  EvidenceNote(Format('scene ready spi=%s cpi=%s eac=%s',
    [DemoNum(FScene.Spi, 4), DemoNum(FScene.Cpi, 4),
     DemoNum(FScene.EacView, 1)]));
  SetVDemoChinese(True);

  { Static captions live here, not in the .lfm: the designer file stays ASCII
    and a non-ASCII literal in it is a mojibake trap no converter can catch. }
  Caption := '304 挣值与关键路径台 — 曲线 / 预测 / 网络';
  LblTitle.Caption := '挣值分析与关键路径台';
  LblSubtitle.Caption := '304 · 项目 · 十个计划月、一个数据日期 · '
    + '拖期与超支是两件事，只有零机动的那条路才会变成索赔';
  BtnClose.Caption := '关闭';
  LblForecastTitle.Caption := '完工预测（千元）';
  LblNetTitle.Caption := '关键路径（天）';
  LblMemoTitle.Caption := '复盘说明';
  LblCurveTag.Caption := '计划值 / 挣值 / 实际成本';
  LblGanttTag.Caption := '活动工期与机动时间';
  BtnResample.Caption := '换一套项目数据';
  BtnExport.Caption := '导出偏差 CSV';
  BtnAbout.Caption := '关于';
  LblDateCap.Caption := '数据日期';
  LblMethodCap.Caption := '预测口径';

  ComboDate.Items.Clear;
  ComboDate.Items.Add('第 4 个月末');
  ComboDate.Items.Add('第 6 个月末');
  ComboDate.Items.Add('第 8 个月末');
  ComboDate.Items.Add('第 10 个月末');
  { The selection itself is applied in FormShow: a TComboBox that already
    carries an index while its window is being created makes the win32
    widgetset apply it to a half-built list box and fail with an invalid
    handle. }

  ComboMethod.Items.Clear;
  ComboMethod.Items.Add('复合 EAC');
  ComboMethod.Items.Add('BAC/CPI EAC');

  EvidenceNote('stage create.captions.done');
  UpdateMemo;
  EvidenceNote('stage create.memo.done');
  LayoutKpiCells;
  EvidenceNote('stage create.layout.done');

  FRenderMs := 0;
end;

procedure TEvmControlForm.FormDestroy(Sender: TObject);
begin
  FCurveCanvas.Free;
  FGanttCanvas.Free;
  FCurveBitmap.Free;
  FGanttBitmap.Free;
  FScene.Free;
end;

procedure TEvmControlForm.FormClose(Sender: TObject; var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TEvmControlForm.FormShow(Sender: TObject);
begin
  { Rows are filled once the window exists, so the first paint already shows
    real numbers and a resample only touches live controls. }
  EvidenceNote('stage show.begin');
  if FSilent or (ComboDate.ItemIndex < 0) or (ComboMethod.ItemIndex < 0) then
    begin
      FSilent := True;
      try
        if ComboDate.ItemIndex < 0 then
            ComboDate.ItemIndex := 0;
        if ComboMethod.ItemIndex < 0 then
            ComboMethod.ItemIndex := 0;
      finally
        FSilent := False;
      end;
    end;
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      EvidenceNote('stage show.kpi.done');
      UpdateForecast;
      EvidenceNote('stage show.forecast.done');
      FillNetTable;
      EvidenceNote('stage show.table.done');
      UpdateStatus('样本已生成');
    end;
  EvidenceNote('stage show.render.begin');
  RenderAll;
  EvidenceNote('stage show.render.done');
end;

procedure TEvmControlForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TEvmControlForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  LayoutKpiCells;
  RenderAll;
  FillNetTable;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TEvmControlForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  I, Slot, Wide: Integer;
begin
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  { LCL has no Margins: the 4px gutter of the .dfm is BorderSpacing, which the
    widgetset adds around an aligned control, so the width handed to a cell is
    the slot minus both gutters.  Keeping the gutters out of the arithmetic is
    what makes the last cell absorb the remainder instead of overflowing. }
  Wide := PanelKpi.ClientWidth;
  Slot := Wide div 4;
  for I := 0 to 2 do
      Cells[I].Width := Slot - 8;
  Cells[3].Width := Wide - 3 * Slot - 8;
end;

{ ------------------------------------------------------------------- charts }

procedure TEvmControlForm.RenderAll;
var
  Ms: QWord;
  CurveH: Integer;
begin
  { The gantt keeps a floor: a short window gives height back to the curves
    instead of squeezing the five network bars until labels collide. }
  CurveH := PanelCenter.ClientHeight - 250;
  if CurveH < 280 then
      CurveH := 280;
  if CurveH > 340 then
      CurveH := 340;
  if PanelCurves.Height <> CurveH then
      PanelCurves.Height := CurveH;

  Ms := GetTickCount64;
  { Two cards, two sizes, so two canvases and two bitmaps; each one is rendered
    at exactly the size its paint box handed over. }
  if (PaintCurves.ClientWidth >= 120) and (PaintCurves.ClientHeight >= 80) then
    begin
      if FCurveCanvas = nil then
        begin
          FCurveCanvas := NewLearnCanvas;
          FCurveCanvas.NativeText := True;
          FCurveCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FCurveCanvas.SetSize(PaintCurves.ClientWidth, PaintCurves.ClientHeight,
        VDemoPanel);
      FScene.DrawCurves(FCurveCanvas, 0, 0, PaintCurves.ClientWidth,
        PaintCurves.ClientHeight);
      FCurveCanvas.Flush;
      RasterToBitmap(FCurveCanvas, FCurveBitmap);
      PaintCurves.Invalidate;
    end;

  if (PaintGantt.ClientWidth >= 120) and (PaintGantt.ClientHeight >= 80) then
    begin
      if FGanttCanvas = nil then
        begin
          FGanttCanvas := NewLearnCanvas;
          FGanttCanvas.NativeText := True;
          FGanttCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FGanttCanvas.SetSize(PaintGantt.ClientWidth, PaintGantt.ClientHeight,
        VDemoPanel);
      FScene.DrawGantt(FGanttCanvas, 0, 0, PaintGantt.ClientWidth,
        PaintGantt.ClientHeight);
      FGanttCanvas.Flush;
      RasterToBitmap(FGanttCanvas, FGanttBitmap);
      PaintGantt.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render curves %dx%d gantt %dx%d card=%d %.0f ms',
    [PaintCurves.ClientWidth, PaintCurves.ClientHeight,
     PaintGantt.ClientWidth, PaintGantt.ClientHeight, PanelCurves.Height,
     FRenderMs]));
end;

procedure TEvmControlForm.PaintCurvesPaint(Sender: TObject);
begin
  if (FCurveBitmap <> nil) and (FCurveBitmap.Width > 0) then
      PaintCurves.Canvas.Draw(0, 0, FCurveBitmap)
  else
    begin
      PaintCurves.Canvas.Brush.Color := VDemoPanel;
      PaintCurves.Canvas.FillRect(PaintCurves.ClientRect);
    end;
end;

procedure TEvmControlForm.PaintGanttPaint(Sender: TObject);
begin
  if (FGanttBitmap <> nil) and (FGanttBitmap.Width > 0) then
      PaintGantt.Canvas.Draw(0, 0, FGanttBitmap)
  else
    begin
      PaintGantt.Canvas.Brush.Color := VDemoPanel;
      PaintGantt.Canvas.FillRect(PaintGantt.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TEvmControlForm.UpdateKpi;
begin
  Cap1.Caption := '进度绩效 SPI';
  Val1.Caption := VFmtNum(FScene.Spi, 3);
  Det1.Caption := Format('拖期 %s 千 ／ 第 %d 个月末',
    [VFmtNum(-FScene.Sv, 0), FScene.DataMonth]);

  Cap2.Caption := '成本绩效 CPI';
  Val2.Caption := VFmtNum(FScene.Cpi, 3);
  Det2.Caption := Format('超支 %s 千 ／ 已花 %s 千',
    [VFmtNum(-FScene.Cv, 0), VFmtNum(FScene.CurveAc(FScene.DataMonth - 1), 0)]);

  Cap3.Caption := '完工预测 EAC';
  Val3.Caption := VFmtNum(FScene.EacView, 0);
  Det3.Caption := Format('预算 %s 千 ／ 偏差 %s 千',
    [VFmtNum(FScene.Bac, 0), VFmtNum(FScene.VacView, 0)]);

  Cap4.Caption := '完工效率 TCPI';
  Val4.Caption := VFmtNum(FScene.Tcpi, 2);
  Det4.Caption := Format('还需 %s 千 ／ 剩余工作所需效率',
    [VFmtNum(FScene.EtcView, 0)]);

  { Colour is a verdict, not decoration: below one on SPI or CPI, and a
    forecast above the budget, are the three ways this project is in trouble. }
  if FScene.Spi < 1.0 then
      Val1.Font.Color := $002020C0
  else
      Val1.Font.Color := $0050A050;
  if FScene.Cpi < 1.0 then
      Val2.Font.Color := $002020C0
  else
      Val2.Font.Color := $0050A050;
  if FScene.EacView > FScene.Bac then
      Val3.Font.Color := $002020C0
  else
      Val3.Font.Color := $0050A050;
  if FScene.Tcpi > 1.0 then
      Val4.Font.Color := $002020C0
  else
      Val4.Font.Color := $0050A050;
end;

{ ------------------------------------------------------------ forecast bars }

procedure TEvmControlForm.UpdateForecast;
var
  Scale: Double;

  procedure SetBar(const ABar: TProgressBar; const AValue: Double);
  var
    P: Double;
  begin
    P := 0;
    if Scale > 0 then
        P := AValue / Scale * 1000;
    if P < 0 then
        P := 0;
    if P > 1000 then
        P := 1000;
    ABar.Max := 1000;
    ABar.Position := Integer(Round(P));
  end;

begin
  { One scale for all five bars, so their lengths can be compared by eye: a bar
    per own maximum would make BAC and ETC look the same size. }
  Scale := Max(Max(FScene.Bac, FScene.EacView), FScene.CurveAc(
    FScene.DataMonth - 1)) * 1.04;
  if Scale <= 0 then
      Scale := 1;

  LblRC1.Caption := 'BAC 预算';
  LblRV1.Caption := VFmtNum(FScene.Bac, 0);
  SetBar(Bar1, FScene.Bac);

  LblRC2.Caption := 'EAC ' + FScene.MethodName;
  LblRV2.Caption := VFmtNum(FScene.EacView, 0);
  SetBar(Bar2, FScene.EacView);

  LblRC3.Caption := 'AC 已花费';
  LblRV3.Caption := VFmtNum(FScene.CurveAc(FScene.DataMonth - 1), 0);
  SetBar(Bar3, FScene.CurveAc(FScene.DataMonth - 1));

  LblRC4.Caption := 'ETC 还需';
  LblRV4.Caption := VFmtNum(FScene.EtcView, 0);
  SetBar(Bar4, FScene.EtcView);

  LblRC5.Caption := 'VAC 偏差';
  LblRV5.Caption := VFmtNum(FScene.VacView, 0);
  SetBar(Bar5, FScene.VacView);

  { Two forecasts are quoted in the same meeting; naming both here is what stops
    the argument about which number is "the" EAC. }
  LblFScale.Caption := Format('同一刻度 0–%s 千', [VFmtNum(Scale, 0)]);
  LblFNote.Caption := Format(
    '两种口径：按 CPI %s，复合 %s。'
    + '条形同一个刻度，第二根超过第一根的长度就是超支。',
    [VFmtNum(FScene.EacAtCpi, 0), VFmtNum(FScene.EacComposite, 0)]);

  if FScene.VacView < 0 then
      LblRV5.Font.Color := $002020C0
  else
      LblRV5.Font.Color := $0050A050;

  { The left column has room below the bars; putting the reading rules there is
    better than leaving a white hole in the middle of the window. }
  MemoHow.Lines.BeginUpdate;
  try
    MemoHow.Lines.Clear;
    MemoHow.Lines.Add('五根条形共用同一刻度，一眼可比长短：');
    MemoHow.Lines.Add('第二根比第一根长多少，就是超支多少。');
    MemoHow.Lines.Add('');
    MemoHow.Lines.Add(Format('现在 EAC 比 BAC 多 %s 千；',
      [VFmtNum(FScene.EacView - FScene.Bac, 0)]));
    MemoHow.Lines.Add(Format('按 CPI 口径 %s，复合口径 %s。',
      [VFmtNum(FScene.EacAtCpi, 0), VFmtNum(FScene.EacComposite, 0)]));
    MemoHow.Lines.Add('');
    MemoHow.Lines.Add('VAC 为负，说明按当前口径会超预算；');
    MemoHow.Lines.Add('TCPI 大于 1，剩余工作得比计划更省。');
    MemoHow.Lines.Add('');
    MemoHow.Lines.Add('条形只画到刻度满格，超出的部分靠数字读。');
  finally
    MemoHow.Lines.EndUpdate;
  end;
  MemoHow.SelStart := 0;
end;

procedure TEvmControlForm.UpdateMemo;
begin
  MemoInfo.Lines.BeginUpdate;
  try
    MemoInfo.Lines.Clear;
    MemoInfo.Lines.Add(Format('第 %d 个月末复盘：计划 %s 千，挣到 %s 千，',
      [FScene.DataMonth, VFmtNum(FScene.CurvePv(FScene.DataMonth - 1), 0),
       VFmtNum(FScene.CurveEv(FScene.DataMonth - 1), 0)]));
    MemoInfo.Lines.Add(Format('花掉 %s 千。',
      [VFmtNum(FScene.CurveAc(FScene.DataMonth - 1), 0)]));
    MemoInfo.Lines.Add('SV 与 CV 同时为负，说明慢和贵是两件事，');
    MemoInfo.Lines.Add('不能用一个红黄绿格子代替。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('SPI %s：按现在的速度，%s 千的工作',
      [VFmtNum(FScene.Spi, 3), VFmtNum(FScene.Bac, 0)]));
    MemoInfo.Lines.Add(Format('要做到 %s 个月，不是 10 个月。',
      [VFmtNum(10 / Max(FScene.Spi, 0.01), 1)]));
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('CPI %s：每花一元只挣回 %s 元，',
      [VFmtNum(FScene.Cpi, 3), VFmtNum(FScene.Cpi, 2)]));
    MemoInfo.Lines.Add(Format('按 CPI 外推完工 %s 千，复合口径 %s 千。',
      [VFmtNum(FScene.EacAtCpi, 0), VFmtNum(FScene.EacComposite, 0)]));
    MemoInfo.Lines.Add('复合口径假设剩余工作按计划效率做，因此低于按 CPI。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('网络共 %d 项、%s 天，%d 项零机动。',
      [FScene.ActivityCount, VFmtNum(FScene.ProjectDuration, 0),
       FScene.CriticalCount]));
    MemoInfo.Lines.Add(Format('采购有机动 %s 天，土建为零：',
      [VFmtNum(FScene.FloatProcure, 0)]));
    MemoInfo.Lines.Add('B 拖一天不花钱，C 一天都不能拖。');
  finally
    MemoInfo.Lines.EndUpdate;
  end;
  MemoInfo.SelStart := 0;
end;

{ ------------------------------------------------------------- network table }

procedure TEvmControlForm.FillNetTable;
var
  I, RowH, GridW, C0, C1, C2, Pad: Integer;
begin
  { Header is its own strip of labels, not a frozen grid row: a frozen row on a
    grid that is resized inside an aligned card repaints its band twice and
    reads as a duplicated header. }
  LblNH1.Caption := '活动';
  LblNH2.Caption := '开始';
  LblNH3.Caption := '结束';
  LblNH4.Caption := '机动';

  GridW := GridNet.ClientWidth - 4;
  C0 := Integer(Round(GridW * 0.40));
  C1 := Integer(Round(GridW * 0.20));
  C2 := Integer(Round(GridW * 0.20));
  GridNet.ColWidths[0] := C0;
  GridNet.ColWidths[1] := C1;
  GridNet.ColWidths[2] := C2;
  GridNet.ColWidths[3] := GridW - C0 - C1 - C2;

  { Keep the header labels on the same vertical rules as the columns: the grid
    may adjust the widths it is given, so read them back instead of trusting
    the numbers computed above. }
  Pad := 8;
  LblNH1.Left := Pad;
  Pad := Pad + GridNet.ColWidths[0];
  LblNH2.Left := Pad;
  Pad := Pad + GridNet.ColWidths[1];
  LblNH3.Left := Pad;
  Pad := Pad + GridNet.ColWidths[2];
  LblNH4.Left := Pad;

  RowH := (GridNet.ClientHeight - 2) div 5;
  if RowH < 22 then
      RowH := 22;
  if RowH > 40 then
      RowH := 40;

  GridNet.RowCount := 5;
  GridNet.DefaultRowHeight := RowH;
  GridNet.TopRow := 0;

  for I := 0 to 4 do
    begin
      GridNet.Cells[0, I] := FScene.ActivityName(I);
      GridNet.Cells[1, I] := VFmtNum(FScene.ActivityEs(I), 0);
      GridNet.Cells[2, I] := VFmtNum(FScene.ActivityEf(I), 0);
      if FScene.ActivityCritical(I) then
          GridNet.Cells[3, I] := '0 关键'
      else
          GridNet.Cells[3, I] := VFmtNum(FScene.ActivityFloat(I), 0) + ' 天';
    end;

  GridNet.Row := 0;
  GridNet.Col := 0;
  GridNet.Invalidate;
end;

{ ------------------------------------------------------------------ actions }

procedure TEvmControlForm.BtnResampleClick(Sender: TObject);
begin
  Inc(FSeed, 7919);
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateForecast;
  UpdateMemo;
  FillNetTable;
  RenderAll;
  UpdateStatus(Format('换一套数据 ／ SPI %s ／ CPI %s',
    [VFmtNum(FScene.Spi, 3), VFmtNum(FScene.Cpi, 3)]));
  EvidenceNote(Format('resample seed=%d spi=%s cpi=%s',
    [FSeed, DemoNum(FScene.Spi, 4), DemoNum(FScene.Cpi, 4)]));
end;

procedure TEvmControlForm.ComboDateChange(Sender: TObject);
var
  Idx: Integer;
begin
  if FSilent then
      Exit;
  Idx := ComboDate.ItemIndex;
  if (Idx < Low(DatePoints)) or (Idx > High(DatePoints)) then
      Idx := 0;
  FScene.SetDataIndex(DatePoints[Idx]);
  UpdateKpi;
  UpdateForecast;
  UpdateMemo;
  RenderAll;
  UpdateStatus(Format('数据日期 ／ 第 %d 个月末 ／ SV %s 千',
    [FScene.DataMonth, VFmtNum(FScene.Sv, 0)]));
  EvidenceNote(Format('data index=%d month=%d sv=%s',
    [Idx, FScene.DataMonth, DemoNum(FScene.Sv, 1)]));
end;

procedure TEvmControlForm.ComboMethodChange(Sender: TObject);
begin
  if FSilent then
      Exit;
  FScene.SetMethod(ComboMethod.ItemIndex);
  UpdateKpi;
  UpdateForecast;
  RenderAll;
  UpdateStatus(Format('预测口径 %s ／ EAC %s 千',
    [FScene.MethodName, VFmtNum(FScene.EacView, 0)]));
  EvidenceNote(Format('method=%d name=%s eac=%s', [FScene.MethodIndex,
    FScene.MethodName, DemoNum(FScene.EacView, 1)]));
end;

function TEvmControlForm.ExportDeviation(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
  I: Integer;
  Pv, Ev, Ac, Spi, Cpi: Double;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('month,pv,ev,ac,sv,cv,spi,cpi');
    for I := 0 to 9 do
      begin
        Pv := FScene.CurvePv(I);
        Ev := FScene.CurveEv(I);
        Ac := FScene.CurveAc(I);
        { Per month ratios are computed here, not read from the scene: the
          scene only keeps the ratios for the selected data date. }
        if Pv > 0 then
            Spi := Ev / Pv
        else
            Spi := 0;
        if Ac > 0 then
            Cpi := Ev / Ac
        else
            Cpi := 0;
        Lines.Add(Format('%d,%.3f,%.3f,%.3f,%.3f,%.3f,%.6f,%.6f',
          [FScene.CurveMonth(I), Pv, Ev, Ac, Ev - Pv, Ev - Ac, Spi, Cpi]));
      end;
    Lines.Add(Format('# bac=%.3f eac_cpi=%.3f eac_composite=%.3f tcpi=%.3f',
      [FScene.Bac, FScene.EacAtCpi, FScene.EacComposite, FScene.Tcpi]));
    Lines.Add(Format('# data_month=%d method=%s network_days=%.2f float_b=%.2f',
      [FScene.DataMonth, FScene.MethodName, FScene.ProjectDuration,
       FScene.FloatProcure]));
    { The method name is Chinese, so the file is written as utf-8 with a bom by
      hand: fpc's TStrings.SaveToFile takes no encoding parameter.  Encode once
      into a variable - calling UTF8Encode twice in one statement writes the
      length of one buffer from another. }
    Bom[0] := $EF;
    Bom[1] := $BB;
    Bom[2] := $BF;
    Utf8 := UTF8Encode(Lines.Text);
    Stream := TFileStream.Create(AFileName, fmCreate);
    try
      Stream.WriteBuffer(Bom, 3);
      if Utf8 <> '' then
          Stream.WriteBuffer(PChar(Utf8)^, Length(Utf8));
    finally
      Stream.Free;
    end;
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TEvmControlForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('evm_deviation', '.csv');
  if ExportDeviation(FileName) then
    begin
      UpdateStatus('偏差明细已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TEvmControlForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 304 ／ 项目·挣值与关键路径' + sLineBreak + sLineBreak
    + '十个月计划，在第 4 个月末复盘：计划 400 千、挣到 350 千、花掉 380 千，'
    + '于是 SPI 0.875、CPI 0.921，EAC 指向 1071 千。' + sLineBreak
    + '算法：Z.Project.EVM（SPI/CPI、按 CPI 与复合两种 EAC、TCPI、'
    + '正推逆推与总时差、误期赔偿按比例封顶、质保金）。' + sLineBreak + sLineBreak
    + '两张图都按当前矩形重画；换一个数据日期会移动竖线并重算全部指标，'
    + '换预测口径会切换第二根条形；关键路径表是真表格，可选中复制或导出 CSV。');
  EvidenceNote('about shown');
end;

procedure TEvmControlForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

procedure TEvmControlForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('SPI %s ／ CPI %s ／ EAC %s ／ %.0f ms ／ %s',
    [VFmtNum(FScene.Spi, 3), VFmtNum(FScene.Cpi, 3),
     VFmtNum(FScene.EacView, 0), FRenderMs, ANote]);
end;

{ --------------------------------------------------------------- self test }

procedure TEvmControlForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      UpdateForecast;
      FillNetTable;
      UpdateMemo;
    end;
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TEvmControlForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FCurveCanvas = nil then
      Exit;
  FCurveCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok='
    + BoolToStr(Result, True));
end;

function TEvmControlForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TEvmControlForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TEvmControlForm.FaultCount: Integer;
var
  Lines: TStringList;
  I: Integer;
  T: string;
begin
  { A report without the counter must not pass silently, so the default is 1. }
  Result := 1;
  Lines := TStringList.Create;
  try
    Lines.Text := ReportText;
    for I := 0 to Lines.Count - 1 do
      begin
        T := Trim(Lines[I]);
        if Pos('TOTAL_FAIL=', UpperCase(T)) = 1 then
            Result := StrToIntDef(Copy(T, Length('TOTAL_FAIL=') + 1, MaxInt), 1);
      end;
  finally
    Lines.Free;
  end;
end;

end.
