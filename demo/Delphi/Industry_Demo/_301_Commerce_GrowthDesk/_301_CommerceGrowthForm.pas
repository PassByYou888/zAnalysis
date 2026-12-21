unit _301_CommerceGrowthForm;

{

  Window for demo 301 - e-commerce growth (VCL).

  Three levers, three witnesses, and this one is deliberately not a wall of
  charts.  The funnel is the one thing everybody reads at a glance, so it is
  built out of five real TProgressBar controls: the bar length is the surviving
  traffic, the label carries the count and the step rate, and the narrowest step
  is coloured.  No pixels are spent redrawing a funnel by hand.

      header / KPI strip
      +------------------+------------------------+------------------+
      | funnel           | GMV bridge             | RFM segments     |
      | (5 progress bars)|------------------------| (grid)           |
      | + reading notes  | checkout A/B           |------------------|
      |                  |                        | memo             |
      +------------------+------------------------+------------------+

  Both plots are dark cards redrawn into their own rectangle, so resizing the
  window re-lays the bridge and the bars instead of stretching a bitmap.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Grids, Vcl.ComCtrls,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, LearnDemo.VclHost,
  _301_CommerceGrowthScene;

type
  TCommerceGrowthForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSubtitle: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
    GridKpi: TGridPanel;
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
    PanelFunnel: TPanel;
    LblFunnelTitle: TLabel;
    LblFunnelStat: TLabel;
    LblStep1: TLabel;
    LblStepVal1: TLabel;
    Bar1: TProgressBar;
    LblStep2: TLabel;
    LblStepVal2: TLabel;
    Bar2: TProgressBar;
    LblStep3: TLabel;
    LblStepVal3: TLabel;
    Bar3: TProgressBar;
    LblStep4: TLabel;
    LblStepVal4: TLabel;
    Bar4: TProgressBar;
    LblStep5: TLabel;
    LblStepVal5: TLabel;
    Bar5: TProgressBar;
    LblFunnelFoot: TLabel;
    LblFunnelNote: TLabel;
    PanelRight: TPanel;
    LblSegTitle: TLabel;
    GridSeg: TStringGrid;
    LblSegFoot: TLabel;
    MemoInfo: TMemo;
    PanelCharts: TPanel;
    PanelGMV: TPanel;
    LblGMVTitle: TLabel;
    LblGMVStat: TLabel;
    PaintGMV: TPaintBox;
    PanelAB: TPanel;
    LblABTitle: TLabel;
    LblABStat: TLabel;
    PaintAB: TPaintBox;
    PanelBottom: TPanel;
    BtnReplay: TButton;
    BtnExportSeg: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintGMVPaint(Sender: TObject);
    procedure PaintABPaint(Sender: TObject);
    procedure BtnReplayClick(Sender: TObject);
    procedure BtnExportSegClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TCommerceGrowthScene;
    FGMVCanvas, FABCanvas: TLearnCanvas;
    FGMVBitmap, FABBitmap: TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure UpdateFunnel;
    procedure FillSegGrid;
    procedure UpdateStatus(const ANote: string);
    function ExportSegments(const AFileName: string): Boolean;
    function FmtSigned(const V: Double; const ADigits: Integer): string;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _301_CommerceGrowthForm as well, so the global instance cannot. }
  DemoForm301: TCommerceGrowthForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_301_Commerce_GrowthDesk';

procedure TCommerceGrowthForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FGMVBitmap := TBitmap.Create;
  FGMVBitmap.PixelFormat := pf24bit;
  FABBitmap := TBitmap.Create;
  FABBitmap.PixelFormat := pf24bit;
  FSeed := 20261128;

  FScene := TCommerceGrowthScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('一年 40 万次会话只出了九千单，问题不在');
  MemoInfo.Lines.Add('流量，在漏斗的哪一级漏水。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('GMV = 会话 × 转化 × 客单价，三项各自取');
  MemoInfo.Lines.Add('对数再看：谁给了增量，谁在拖后腿。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('结算页换了新版，两万四千人分流，');
  MemoInfo.Lines.Add('要读到 1 个点的差别，每组得一万上下；');
  MemoInfo.Lines.Add('组没凑够就先别下结论。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('CRM 名单按 R/F/M 各切一刀：');
  MemoInfo.Lines.Add('高价值客户是一小撮人撑起大半营收，');
  MemoInfo.Lines.Add('召回成本要按客群算，不能按全站平均。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('单位经济：LTV/CAC > 3 才值得加投放，');
  MemoInfo.Lines.Add('回本期超过一年，现金流会先撑不住。');
  MemoInfo.SelStart := 0;
end;

procedure TCommerceGrowthForm.FormDestroy(Sender: TObject);
begin
  FGMVCanvas.Free;
  FABCanvas.Free;
  FGMVBitmap.Free;
  FABBitmap.Free;
  FScene.Free;
end;

procedure TCommerceGrowthForm.FormShow(Sender: TObject);
begin
  { Bars and rows are filled once the window exists, so a reload only touches
    live controls and the first paint already shows real numbers. }
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      UpdateFunnel;
      FillSegGrid;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
end;

procedure TCommerceGrowthForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCommerceGrowthForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TCommerceGrowthForm.RenderAll;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FGMVCanvas, FScene.DrawGMVBridge, FGMVBitmap,
    PaintGMV.ClientWidth, PaintGMV.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
  DemoRenderToBitmap(FABCanvas, FScene.DrawABChart, FABBitmap,
    PaintAB.ClientWidth, PaintAB.ClientHeight, VDemoPanel, Ms);
  PaintGMV.Invalidate;
  PaintAB.Invalidate;
end;

procedure TCommerceGrowthForm.PaintGMVPaint(Sender: TObject);
begin
  if (FGMVBitmap <> nil) and (FGMVBitmap.Width > 0) then
      PaintGMV.Canvas.Draw(0, 0, FGMVBitmap)
  else
    begin
      PaintGMV.Canvas.Brush.Color := VDemoPanel;
      PaintGMV.Canvas.FillRect(PaintGMV.ClientRect);
    end;
end;

procedure TCommerceGrowthForm.PaintABPaint(Sender: TObject);
begin
  if (FABBitmap <> nil) and (FABBitmap.Width > 0) then
      PaintAB.Canvas.Draw(0, 0, FABBitmap)
  else
    begin
      PaintAB.Canvas.Brush.Color := VDemoPanel;
      PaintAB.Canvas.FillRect(PaintAB.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TCommerceGrowthForm.UpdateKpi;
begin
  Cap1.Caption := 'GMV';
  Val1.Caption := VFmtNum(FScene.GMV / 10000, 1) + ' 万';
  Det1.Caption := Format('%s 次会话 ／ %s 张订单',
    [VFmtNum(FScene.Sessions / 10000, 1) + ' 万',
     VFmtNum(FScene.Orders, 0)]);

  Cap2.Caption := '转化率';
  Val2.Caption := VFmtNum(FScene.Orders / FScene.Sessions * 100, 2) + '%';
  Det2.Caption := Format('端到端 %s ／ 最窄一步 %s',
    [VFmtNum(FScene.EndToEndRate * 100, 2) + '%',
     VFmtNum(FScene.StepRate(FScene.BottleneckIndex) * 100, 1) + '%']);

  Cap3.Caption := '客单价';
  Val3.Caption := '¥' + VFmtNum(FScene.AOV, 0);
  Det3.Caption := Format('每会话营收 ¥%s ／ 弃购 %s',
    [VFmtNum(FScene.RevenuePerSession, 2),
     VFmtNum(FScene.CartAbandonRate * 100, 1) + '%']);

  Cap4.Caption := 'LTV / CAC';
  Val4.Caption := VFmtNum(FScene.LTV / FScene.CAC, 2);
  Det4.Caption := Format('回本 %s 个月 ／ 周转 %s 次',
    [VFmtNum(FScene.Payback, 1), VFmtNum(FScene.Turns, 1)]);

  { Colour is a verdict, not decoration. }
  if FScene.LTV / FScene.CAC < 3.0 then
      Val4.Font.Color := $002020C0
  else
      Val4.Font.Color := $0050A050;
  if FScene.CartAbandonRate > 0.70 then
      Val3.Font.Color := $002020C0
  else
      Val3.Font.Color := $0050A050;

  { Two lines on purpose: one line of five factors gets cut by the card edge. }
  LblGMVStat.Caption :=
    Format('去年 %s 万 → 今年 %s 万（%s）',
      [VFmtNum(FScene.PrevGMV / 10000, 1), VFmtNum(FScene.NowGMV / 10000, 1),
       FmtSigned(FScene.LogChange * 100, 1) + '%'])
    + sLineBreak
    + Format('流量 %s%% ／ 转化 %s%% ／ 客单 %s%%',
      [FmtSigned(FScene.TrafficShare * 100, 0),
       FmtSigned(FScene.ConversionShare * 100, 0),
       FmtSigned(FScene.BasketShare * 100, 0)]);

  LblABStat.Caption := Format('对照 %s%% → 新版 %s%%（%s，p = %s）',
    [VFmtNum(FScene.ControlRate * 100, 2), VFmtNum(FScene.TreatRate * 100, 2),
     FmtSigned(FScene.AbsoluteLift * 100, 2) + 'pp', VFmtNum(FScene.PValue, 3)]);
end;

{ ------------------------------------------------------------------- funnel }

procedure TCommerceGrowthForm.UpdateFunnel;
var
  Names: array[0..4] of TLabel;
  Vals: array[0..4] of TLabel;
  Bars: array[0..4] of TProgressBar;
  I, Pct: Integer;
  Top: Int64;
begin
  Names[0] := LblStep1; Names[1] := LblStep2; Names[2] := LblStep3;
  Names[3] := LblStep4; Names[4] := LblStep5;
  Vals[0] := LblStepVal1; Vals[1] := LblStepVal2; Vals[2] := LblStepVal3;
  Vals[3] := LblStepVal4; Vals[4] := LblStepVal5;
  Bars[0] := Bar1; Bars[1] := Bar2; Bars[2] := Bar3;
  Bars[3] := Bar4; Bars[4] := Bar5;

  Top := FScene.StepVisitors(0);
  if Top < 1 then
      Top := 1;

  for I := 0 to 4 do
    begin
      { The bar is the surviving share of the first step, not of the previous
        one: that is the width a funnel is drawn with. }
      Pct := Round(FScene.StepVisitors(I) / Top * 1000);
      if Pct < 4 then
          Pct := 4;
      Bars[I].Max := 1000;
      Bars[I].Position := Pct;

      Names[I].Caption := Format('%d. %s', [I + 1, FScene.StepName(I)]);
      if I = 0 then
          Vals[I].Caption := Format('%s 次 ／ 起步', [VFmtNum(FScene.StepVisitors(I), 0)])
      else
          Vals[I].Caption := Format('%s 次 ／ 本步 %s',
            [VFmtNum(FScene.StepVisitors(I), 0),
             VFmtNum(FScene.StepRate(I) * 100, 1) + '%']);

      if I = FScene.BottleneckIndex then
        begin
          Names[I].Font.Color := $000080C0;
          Names[I].Font.Style := [fsBold];
        end
      else
        begin
          Names[I].Font.Color := $00333333;
          Names[I].Font.Style := [];
        end;
    end;

  LblFunnelStat.Caption := Format('端到端 %s ／ 最窄一步：%s（%s）',
    [VFmtNum(FScene.EndToEndRate * 100, 2) + '%',
     FScene.StepName(FScene.BottleneckIndex),
     VFmtNum(FScene.StepRate(FScene.BottleneckIndex) * 100, 1) + '%']);

  LblFunnelFoot.Caption := Format('弃购 %s ／ 每会话 ¥%s ／ 年订单 %s 张',
    [VFmtNum(FScene.CartAbandonRate * 100, 1) + '%',
     VFmtNum(FScene.RevenuePerSession, 2), VFmtNum(FScene.Orders, 0)]);

  { What the bars mean, in the space the funnel does not need. }
  LblFunnelNote.Caption :=
    '条形是本步客流占第一步的比例，不是相对上一步；'
    + '整块的轮廓就是漏斗，越往下越窄。' + sLineBreak
    + sLineBreak
    + '要修就修最窄的一步：它决定了整条漏斗的斜率，'
    + '其它三步修好也补不回来。' + sLineBreak
    + sLineBreak
    + '换一批数据后轮廓若明显变形，这条结论就先别写进'
    + '周报里。';
end;

{ ------------------------------------------------------------------ segments }

procedure TCommerceGrowthForm.FillSegGrid;
var
  I, J, K, N: Integer;
  Idx: array of Integer;
  Tmp: Integer;
begin
  N := FScene.SegmentCountN;
  GridSeg.RowCount := N + 1;
  GridSeg.Cells[0, 0] := '分群';
  GridSeg.Cells[1, 0] := '人数';
  GridSeg.Cells[2, 0] := '营收占比';

  { The file comes out in R/F/M code order, which means nothing to a reader.
    Rows are sorted by revenue so the eye lands on the segment that pays. }
  SetLength(Idx, N);
  for I := 0 to N - 1 do
      Idx[I] := I;
  for I := 0 to N - 2 do
    for J := 0 to N - 2 - I do
      if FScene.SegmentValue(Idx[J]) < FScene.SegmentValue(Idx[J + 1]) then
        begin
          Tmp := Idx[J];
          Idx[J] := Idx[J + 1];
          Idx[J + 1] := Tmp;
        end;

  for I := 0 to N - 1 do
    begin
      K := Idx[I];
      GridSeg.Cells[0, I + 1] := FScene.SegmentName(K);
      GridSeg.Cells[1, I + 1] := IntToStr(FScene.SegmentCustomers(K));
      GridSeg.Cells[2, I + 1] := VFmtNum(FScene.SegmentShare(K) * 100, 1) + '%';
    end;

  GridSeg.ColWidths[0] := 176;
  GridSeg.ColWidths[1] := 66;
  GridSeg.ColWidths[2] := 106;

  LblSegFoot.Caption := Format('头部客群拿走 %s 的营收',
    [VFmtNum(FScene.ChampionsShare * 100, 1) + '%']);
end;

procedure TCommerceGrowthForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('样本种子 %d ／ %s 次会话 ／ 桥图 %dx%d ／ 重绘 %.0f ms ／ %s',
    [FSeed, VFmtNum(FScene.Sessions, 0), PaintGMV.ClientWidth,
     PaintGMV.ClientHeight, FRenderMs, ANote]);
end;

{ ----------------------------------------------------------------- buttons }

procedure TCommerceGrowthForm.BtnReplayClick(Sender: TObject);
begin
  { Same desk, another year: the funnel shape and the experiment verdict have to
    survive a resample or they were noise to begin with. }
  FSeed := FSeed + 7919;
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateFunnel;
  FillSegGrid;
  RenderAll;
  UpdateStatus('已换一批数据');
end;

{ Signed percentage, so a drag and a gain are told apart at a glance. }
function TCommerceGrowthForm.FmtSigned(const V: Double; const ADigits: Integer): string;
begin
  if V >= 0 then
      Result := '+' + VFmtNum(V, ADigits)
  else
      Result := VFmtNum(V, ADigits);
end;

function TCommerceGrowthForm.ExportSegments(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Lines := TStringList.Create;
  try
    Lines.Add('segment,customers,revenue,share');
    for I := 0 to FScene.SegmentCountN - 1 do
        Lines.Add(Format('%s,%d,%.2f,%.5f',
          [FScene.SegmentName(I), FScene.SegmentCustomers(I),
           FScene.SegmentValue(I), FScene.SegmentShare(I)]));
    Lines.Add(Format('# gmv=%.2f cr=%.5f aov=%.2f ltv_cac=%.3f p=%.4f lift=%.5f',
      [FScene.GMV, FScene.Orders / FScene.Sessions, FScene.AOV,
       FScene.LTV / FScene.CAC, FScene.PValue, FScene.RelativeLift]));
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TCommerceGrowthForm.BtnExportSegClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('segments', '.csv');
  if ExportSegments(FileName) then
      UpdateStatus('分群名单已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TCommerceGrowthForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 301 ／ 电商增长台' + sLineBreak + sLineBreak
    + '40 万次会话、五级漏斗、两个 GMV 年度对照、一次 12,000/组 的结算页 A/B，'
    + '外加 200 位客户的 RFM 名单。' + sLineBreak
    + '算法：Z.Industry.CommerceGrowth（漏斗 / 对数桥 / 双比例检验 / RFM）。'
    + sLineBreak + sLineBreak
    + '漏斗是五个真进度条，不是画出来的色块；两张深色卡按当前矩形重画；'
    + '分群表可选中复制或导出 CSV。');
end;

procedure TCommerceGrowthForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TCommerceGrowthForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FGMVCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FGMVCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TCommerceGrowthForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
end;

function TCommerceGrowthForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TCommerceGrowthForm.FaultCount: Integer;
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

procedure TCommerceGrowthForm.ForceRender;
begin
  RenderAll;
  UpdateStatus('自检渲染');
end;

end.
