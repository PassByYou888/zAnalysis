unit _302_PerformanceDeskForm;

{

  Window for demo 302 - performance and attribution (LCL).

  Ported from S:\Industry_Demo\_302_Finance_PerformanceDesk\
  _302_PerformanceDeskForm.pas.

  A fund's year, read the way an allocator reads it: one wide chart of wealth
  against the benchmark with the drawdown window shaded, the underwater curve
  underneath it, and the attribution as a table rather than a third picture -
  because allocation / selection / interaction is arithmetic somebody will
  re-add, and a table can be selected and exported.

      header / KPI strip
      +--------------------------------------------------+
      | wealth: fund vs benchmark, drawdown window shaded |
      +-------------------------+------------------------+
      | underwater curve        | Brinson table  | memo  |
      +-------------------------+------------------------+

  Port notes:
    * TGridPanel does not exist in LCL, so the four designed KPI cells stay in
      the .lfm and are equalised in LayoutKpiCells;
    * DemoRenderToBitmap has no counterpart, so RenderAll drives each card
      itself: SetSize, Draw*, Flush, RasterToBitmap;
    * the two static captions that the VCL build set from code (because the
      .dfm is kept ASCII) are set from code here as well, for the same reason;
    * TStrings has no encoding overload in fpc, so the attribution csv is
      written plain - every text field in it is ASCII.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, LCLType,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _302_PerformanceDeskScene;

type
  TPerformanceDeskForm = class(TForm)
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
    PanelHero: TPanel;
    LblHeroTitle: TLabel;
    LblHeroStat: TLabel;
    LblLegendP: TLabel;
    LblLegendB: TLabel;
    LblLegendDD: TLabel;
    PaintWealth: TPaintBox;
    PanelLower: TPanel;
    PanelUnder: TPanel;
    LblUnderTitle: TLabel;
    LblUnderStat: TLabel;
    PaintUnder: TPaintBox;
    PanelRight: TPanel;
    LblBrTitle: TLabel;
    GridBr: TStringGrid;
    LblBrFoot: TLabel;
    MemoInfo: TMemo;
    PanelBottom: TPanel;
    BtnReplay: TButton;
    BtnExportBr: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintWealthPaint(Sender: TObject);
    procedure PaintUnderPaint(Sender: TObject);
    procedure BtnReplayClick(Sender: TObject);
    procedure BtnExportBrClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPerformanceDeskScene;
    FWealthCanvas, FUnderCanvas: TLearnCanvas;
    FWealthBitmap, FUnderBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure FillBrinson;
    procedure UpdateStatus(const ANote: string);
    procedure LayoutKpiCells;
    function ExportBrinson(const AFileName: string): Boolean;
    function FmtSigned(const V: Double; const ADigits: Integer): string;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _302_PerformanceDeskForm as well, so the instance cannot. }
  DemoForm302: TPerformanceDeskForm;

implementation

{$R *.lfm}

procedure TPerformanceDeskForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoExeDir;
  EvidenceBegin('302 finance performance desk');

  FWealthBitmap := Graphics.TBitmap.Create;
  FWealthBitmap.PixelFormat := pf24bit;
  FUnderBitmap := Graphics.TBitmap.Create;
  FUnderBitmap.PixelFormat := pf24bit;
  FSeed := 20261127;

  FScene := TPerformanceDeskScene.Create(DemoBoot('_302_Finance_PerformanceDesk'));
  FScene.Prepare;
  EvidenceNote(Format('scene ready seed=%d ann=%s mdd=%s ir=%s',
    [FSeed, DemoNum(FScene.AnnualReturn * 100, 2),
     DemoNum(FScene.MaxDrawdown * 100, 2),
     DemoNum(FScene.InformationRatio, 2)]));
  SetVDemoChinese(True);

  { Static captions live here, not in the .lfm: the designer file stays ASCII
    and a non-ASCII literal in it is a mojibake trap no converter can catch. }
  LblHeroTitle.Caption := '累计净值 / 组合与基准';
  LblUnderTitle.Caption := '回撤 / 深度与时长';
  LblLegendP.Caption := '组合';
  LblLegendB.Caption := '基准';
  LblLegendDD.Caption := '回撤区间';
  LblBrFoot.Caption := '--';

  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('头条是年化，客户问的是回撤。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('七天暴跌不是波动率事件：净值');
  MemoInfo.Lines.Add('从高点被按下去十几个点，年化波动率');
  MemoInfo.Lines.Add('只涨了一点点。路径不是二阶矩。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('回撤看两件事：多深、多久。');
  MemoInfo.Lines.Add('浅而长的回撤一样丢委托。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('归因三项要加回超额：配置、选股、');
  MemoInfo.Lines.Add('交互。配置赢不等于会选股。');
  MemoInfo.SelStart := 0;

  LayoutKpiCells;
end;

procedure TPerformanceDeskForm.FormDestroy(Sender: TObject);
begin
  FWealthCanvas.Free;
  FUnderCanvas.Free;
  FWealthBitmap.Free;
  FUnderBitmap.Free;
  FScene.Free;
end;

procedure TPerformanceDeskForm.FormClose(Sender: TObject; var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TPerformanceDeskForm.FormShow(Sender: TObject);
begin
  { Rows are filled once the window exists, so the first paint already shows
    real numbers and a reload only touches live controls. }
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      FillBrinson;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
end;

procedure TPerformanceDeskForm.FormResize(Sender: TObject);
begin
  LayoutKpiCells;
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPerformanceDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  FillBrinson;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TPerformanceDeskForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  I, Slot, Wide: Integer;
begin
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  Wide := PanelKpi.ClientWidth - 40;
  Slot := Wide div 4;
  for I := 0 to 2 do
      Cells[I].Width := Slot;
  Cells[3].Width := Wide - 3 * Slot;
end;

{ ------------------------------------------------------------------- charts }

procedure TPerformanceDeskForm.RenderAll;
var
  Ms: QWord;
  HeroH: Integer;
begin
  { The lower row keeps a readable floor: a short window gives the height back
    to the underwater curve and the table instead of overflowing them. }
  HeroH := PanelBody.ClientHeight - 252;
  if HeroH < 280 then
      HeroH := 280;
  if HeroH > 336 then
      HeroH := 336;
  if PanelHero.Height <> HeroH then
      PanelHero.Height := HeroH;

  if (PaintWealth.ClientWidth < 80) or (PaintWealth.ClientHeight < 60) then
      Exit;

  Ms := GetTickCount64;
  if FWealthCanvas = nil then
    begin
      FWealthCanvas := NewLearnCanvas;
      FWealthCanvas.NativeText := True;
      FWealthCanvas.FontFace := 'Microsoft YaHei UI';
    end;
  FWealthCanvas.SetSize(PaintWealth.ClientWidth, PaintWealth.ClientHeight,
    VDemoPanel);
  FScene.DrawWealth(FWealthCanvas, 0, 0, PaintWealth.ClientWidth,
    PaintWealth.ClientHeight);
  FWealthCanvas.Flush;
  RasterToBitmap(FWealthCanvas, FWealthBitmap);
  PaintWealth.Invalidate;

  if (PaintUnder.ClientWidth >= 80) and (PaintUnder.ClientHeight >= 60) then
    begin
      if FUnderCanvas = nil then
        begin
          FUnderCanvas := NewLearnCanvas;
          FUnderCanvas.NativeText := True;
          FUnderCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FUnderCanvas.SetSize(PaintUnder.ClientWidth, PaintUnder.ClientHeight,
        VDemoPanel);
      FScene.DrawUnderwater(FUnderCanvas, 0, 0, PaintUnder.ClientWidth,
        PaintUnder.ClientHeight);
      FUnderCanvas.Flush;
      RasterToBitmap(FUnderCanvas, FUnderBitmap);
      PaintUnder.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render wealth %dx%d under %dx%d hero=%d %.0f ms',
    [PaintWealth.ClientWidth, PaintWealth.ClientHeight, PaintUnder.ClientWidth,
     PaintUnder.ClientHeight, PanelHero.Height, FRenderMs]));
end;

procedure TPerformanceDeskForm.PaintWealthPaint(Sender: TObject);
begin
  if (FWealthBitmap <> nil) and (FWealthBitmap.Width > 0) then
      PaintWealth.Canvas.Draw(0, 0, FWealthBitmap)
  else
    begin
      PaintWealth.Canvas.Brush.Color := VDemoPanel;
      PaintWealth.Canvas.FillRect(PaintWealth.ClientRect);
    end;
end;

procedure TPerformanceDeskForm.PaintUnderPaint(Sender: TObject);
begin
  if (FUnderBitmap <> nil) and (FUnderBitmap.Width > 0) then
      PaintUnder.Canvas.Draw(0, 0, FUnderBitmap)
  else
    begin
      PaintUnder.Canvas.Brush.Color := VDemoPanel;
      PaintUnder.Canvas.FillRect(PaintUnder.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TPerformanceDeskForm.UpdateKpi;
begin
  Cap1.Caption := '年化收益';
  Val1.Caption := FmtSigned(FScene.AnnualReturn * 100, 2) + '%';
  Det1.Caption := Format('累计 %s ／ 基准 %s',
    [FmtSigned(FScene.TotalReturn * 100, 2) + '%',
     FmtSigned(FScene.BenchTotal * 100, 2) + '%']);

  Cap2.Caption := '夏普比率';
  Val2.Caption := VFmtNum(FScene.Sharpe, 2);
  Det2.Caption := Format('波动 %s ／ Calmar %s',
    [VFmtNum(FScene.AnnualVol * 100, 1) + '%', VFmtNum(FScene.Calmar, 2)]);

  Cap3.Caption := '最大回撤';
  Val3.Caption := VFmtNum(FScene.MaxDrawdown * 100, 2) + '%';
  Det3.Caption := Format('第 %d 天见顶 ／ 第 %d 天见底',
    [FScene.PeakIndex, FScene.TroughIndex]);

  Cap4.Caption := '信息比率';
  Val4.Caption := VFmtNum(FScene.InformationRatio, 2);
  Det4.Caption := Format('误差 %s ／ 超额 %s',
    [VFmtNum(FScene.TrackingError * 100, 2) + '%',
     FmtSigned(FScene.AttributionActive * 100, 2)]);

  { Colour is a verdict, not decoration. }
  if FScene.AnnualReturn <= 0 then
      Val1.Font.Color := $002020C0
  else
      Val1.Font.Color := $0050A050;
  if FScene.InformationRatio < 0.5 then
      Val4.Font.Color := $002020C0
  else
      Val4.Font.Color := $0050A050;

  LblHeroStat.Caption := Format('组合 %s%% ／ 基准 %s%% ／ 超额 %s 个点 ／ '
    + 'VaR95 %s%% ／ CVaR95 %s%%',
    [VFmtNum(FScene.TotalReturn * 100, 2), VFmtNum(FScene.BenchTotal * 100, 2),
     FmtSigned((FScene.TotalReturn - FScene.BenchTotal) * 100, 2),
     VFmtNum(FScene.VaR95 * 100, 2), VFmtNum(FScene.CVaR95 * 100, 2)]);

  LblUnderStat.Caption := Format('水下 %d 天 ／ 贝塔 %s',
    [FScene.UnderwaterDays, VFmtNum(FScene.Beta, 2)]);

  LblBrTitle.Caption := Format('Brinson 归因 / 超额 %s 个点',
    [FmtSigned(FScene.AttributionActive * 100, 2)]);
end;

{ ------------------------------------------------------------------ Brinson }

procedure TPerformanceDeskForm.FillBrinson;
var
  I, Row: Integer;
begin
  GridBr.RowCount := FScene.SectorCount + 2;
  GridBr.Cells[0, 0] := '行业';
  GridBr.Cells[1, 0] := '配置';
  GridBr.Cells[2, 0] := '选股';
  GridBr.Cells[3, 0] := '交互';
  GridBr.Cells[4, 0] := '合计';

  for I := 0 to FScene.SectorCount - 1 do
    begin
      Row := I + 1;
      GridBr.Cells[0, Row] := FScene.SectorName(I);
      GridBr.Cells[1, Row] := FmtSigned(FScene.SectorAllocation(I) * 100, 2);
      GridBr.Cells[2, Row] := FmtSigned(FScene.SectorSelection(I) * 100, 2);
      GridBr.Cells[3, Row] := FmtSigned(FScene.SectorInteraction(I) * 100, 2);
      GridBr.Cells[4, Row] := FmtSigned(FScene.SectorTotal(I) * 100, 2);
    end;

  Row := FScene.SectorCount + 1;
  GridBr.Cells[0, Row] := '合计';
  GridBr.Cells[1, Row] := FmtSigned(FScene.Allocation * 100, 2);
  GridBr.Cells[2, Row] := FmtSigned(FScene.Selection * 100, 2);
  GridBr.Cells[3, Row] := FmtSigned(FScene.Interaction * 100, 2);
  GridBr.Cells[4, Row] := FmtSigned(FScene.AttributionActive * 100, 2);

  GridBr.ColWidths[0] := 110;
  GridBr.ColWidths[1] := 84;
  GridBr.ColWidths[2] := 84;
  GridBr.ColWidths[3] := 84;
  GridBr.ColWidths[4] := 90;

  { Five rows in a card that keeps growing: stretch the rows instead of leaving
    a dead white band under the table. }
  Row := (GridBr.ClientHeight - 4) div GridBr.RowCount;
  if Row < 20 then
      Row := 20;
  if Row > 40 then
      Row := 40;
  GridBr.DefaultRowHeight := Row;

  LblBrFoot.Caption := Format('三项加总 = 超额 %s 个点，残差 %s ／ 选股 %s ＞ 配置 %s',
    [FmtSigned(FScene.AttributionActive * 100, 2),
     VFmtNum(FScene.AttributionResidual * 100, 8),
     FmtSigned(FScene.Selection * 100, 2),
     FmtSigned(FScene.Allocation * 100, 2)]);
end;

procedure TPerformanceDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('种子 %d ／ 年化 %s%% ／ 净值图 %dx%d ／ 重绘 %.0f ms ／ %s',
    [FSeed, FmtSigned(FScene.AnnualReturn * 100, 2), PaintWealth.ClientWidth,
     PaintWealth.ClientHeight, FRenderMs, ANote]);
end;

{ ----------------------------------------------------------------- buttons }

procedure TPerformanceDeskForm.BtnReplayClick(Sender: TObject);
begin
  { Another year of the same mandate: if the drawdown keeps its shape and the
    attribution keeps closing, the read is robust. }
  FSeed := FSeed + 7919;
  FScene.Resample(FSeed);
  UpdateKpi;
  FillBrinson;
  RenderAll;
  UpdateStatus('已换一年数据');
  EvidenceNote(Format('replay seed=%d ann=%s mdd=%s',
    [FSeed, DemoNum(FScene.AnnualReturn * 100, 2),
     DemoNum(FScene.MaxDrawdown * 100, 2)]));
end;

function TPerformanceDeskForm.FmtSigned(const V: Double; const ADigits: Integer): string;
begin
  if V >= 0 then
      Result := '+' + VFmtNum(V, ADigits)
  else
      Result := VFmtNum(V, ADigits);
end;

function TPerformanceDeskForm.ExportBrinson(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('sector,allocation,selection,interaction,total');
    for I := 0 to FScene.SectorCount - 1 do
        Lines.Add(Format('%s,%.6f,%.6f,%.6f,%.6f',
          [FScene.SectorName(I), FScene.SectorAllocation(I),
           FScene.SectorSelection(I), FScene.SectorInteraction(I),
           FScene.SectorTotal(I)]));
    Lines.Add(Format('# total,%.6f,%.6f,%.6f,%.6f',
      [FScene.Allocation, FScene.Selection, FScene.Interaction,
       FScene.AttributionActive]));
    Lines.Add(Format('# ann=%.6f mdd=%.6f sharpe=%.4f ir=%.4f te=%.6f beta=%.4f',
      [FScene.AnnualReturn, FScene.MaxDrawdown, FScene.Sharpe,
       FScene.InformationRatio, FScene.TrackingError, FScene.Beta]));
    { Sector names are ASCII and fpc has no encoding overload here. }
    Lines.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TPerformanceDeskForm.BtnExportBrClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoFile('brinson', '.csv');
  if ExportBrinson(FileName) then
    begin
      UpdateStatus('归因表已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TPerformanceDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 302 ／ 金融·业绩与归因' + sLineBreak + sLineBreak
    + '252 个交易日、一个基准、一次连续七天的暴跌；三个行业的多空账本。'
    + sLineBreak
    + '算法：Z.Finance.Performance（几何年化 / 夏普 / 回撤与 Calmar / '
    + '历史法 VaR-CVaR / 回归贝塔与跟踪误差 / Brinson 配置-选股-交互）。'
    + sLineBreak + sLineBreak
    + '净值图与回撤图都按当前矩形重画，回撤区间在净值图上直接着色；'
    + '归因是真表格，可以选中复制或导出 CSV。');
  EvidenceNote('about shown');
end;

procedure TPerformanceDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

procedure TPerformanceDeskForm.ForceRender;
begin
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TPerformanceDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FWealthCanvas = nil then
      Exit;
  FWealthCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok=' + BoolToStr(Result, True));
end;

function TPerformanceDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPerformanceDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TPerformanceDeskForm.FaultCount: Integer;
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
