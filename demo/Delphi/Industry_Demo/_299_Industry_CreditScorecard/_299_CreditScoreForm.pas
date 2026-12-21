unit _299_CreditScoreForm;

{

  Window for demo 299 - credit scorecard (VCL).

  This demo is read as a card, not as a poster: the model is only defensible if
  every bin can be inspected, so the window is built around a real TStringGrid
  of the fitted bins, with a feature picker above it:

      header / KPI strip (AUC, KS, IV, PSI)
      +--------------------+--------------------+----------------+
      | ROC curve          | score distribution | why-it-matters |
      | (paint box)        | (paint box)        | memo           |
      +--------------------+--------------------+                |
      | bin table: 分箱 / 区间 / 样本 / 坏账 / 坏账率 / WOE        |
      +--------------------------------------------------------+

  The grid is a control, not text painted into the curve: a reviewer selects
  the weak feature, copies the WOE column and files the objection.  The charts
  only draw their own plot area, so the titles and the AUC/Gini/KS numbers stay
  real labels and re-flow when the window is resized.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Grids,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, LearnDemo.VclHost,
  _299_CreditScoreScene;

type
  TCreditScoreForm = class(TForm)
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
    PanelInfo: TPanel;
    LblInfoTitle: TLabel;
    MemoInfo: TMemo;
    PanelGrid: TPanel;
    LblGridTitle: TLabel;
    LblFeature: TLabel;
    LblGridIV: TLabel;
    ComboFeature: TComboBox;
    GridBins: TStringGrid;
    PanelCharts: TPanel;
    PanelROC: TPanel;
    LblRocTitle: TLabel;
    LblRocStat: TLabel;
    PaintROC: TPaintBox;
    PanelScore: TPanel;
    LblScoreTitle: TLabel;
    LblScoreStat: TLabel;
    PaintScore: TPaintBox;
    PanelBottom: TPanel;
    BtnRefit: TButton;
    BtnExportBins: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintROCPaint(Sender: TObject);
    procedure PaintScorePaint(Sender: TObject);
    procedure ComboFeatureChange(Sender: TObject);
    procedure BtnRefitClick(Sender: TObject);
    procedure BtnExportBinsClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TCreditScoreScene;
    FRocCanvas, FScoreCanvas: TLearnCanvas;
    FRocBitmap, FScoreBitmap: TBitmap;
    FSeed: Int64;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure FillGrid;
    procedure UpdateStatus(const ANote: string);
    function ExportBins(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The window unit is called _299_CreditScoreForm as well, so the global instance
    gets a neutral name: an identifier cannot repeat its unit name. }
  DemoForm299: TCreditScoreForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_299_Industry_CreditScorecard';

procedure TCreditScoreForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FRocBitmap := TBitmap.Create;
  FRocBitmap.PixelFormat := pf24bit;
  FScoreBitmap := TBitmap.Create;
  FScoreBitmap.PixelFormat := pf24bit;
  FSeed := 20261127;

  FScene := TCreditScoreScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  ComboFeature.Items.Clear;
  ComboFeature.Items.Add(FScene.FeatureName(0));
  ComboFeature.Items.Add(FScene.FeatureName(1));
  ComboFeature.Items.Add(FScene.FeatureName(2));
  ComboFeature.ItemIndex := 0;

  { The narrative is a memo because a reviewer scrolls it, selects a line and
    asks about it; text painted into the ROC panel could only be photographed. }
  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('评分卡是一台带审计痕迹的排序机器');
  MemoInfo.Lines.Add('AUC 只说明排序还行，Gini 与 KS 才说明');
  MemoInfo.Lines.Add('坏人是不是真的被顶到了低分那端。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('数据与算法');
  MemoInfo.Lines.Add('分位数分箱 → PAVA 强制单调 WOE');
  MemoInfo.Lines.Add('→ IRLS 逻辑回归 → PDO 刻度。');
  MemoInfo.Lines.Add('600 分对应 20:1 好坏比，每 50 分翻倍。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('切分');
  MemoInfo.Lines.Add('批准率由政策给定 70%，');
  MemoInfo.Lines.Add('分数线下沿由此推出，不是自由参数。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('常见错误');
  MemoInfo.Lines.Add('只报 AUC；把特征切成 20 箱，');
  MemoInfo.Lines.Add('让每个 WOE 都“显著”；用原始值拟合');
  MemoInfo.Lines.Add('却把系数当效应大小；上线不带 PSI。');
  MemoInfo.SelStart := 0;

  UpdateKpi;
  FillGrid;
  UpdateStatus('样本已生成');
end;

procedure TCreditScoreForm.FormDestroy(Sender: TObject);
begin
  FRocCanvas.Free;
  FScoreCanvas.Free;
  FRocBitmap.Free;
  FScoreBitmap.Free;
  FScene.Free;
end;

procedure TCreditScoreForm.FormShow(Sender: TObject);
begin
  RenderAll;
end;

procedure TCreditScoreForm.FormResize(Sender: TObject);
begin
  { The info memo is bottom-anchored, but its panel is aligned before the memo
    sees the new height, so the memo is fitted explicitly on every resize.  It
    must never reach past the panel it lives in, whatever the desktop allows. }
  MemoInfo.Height := PanelInfo.ClientHeight - MemoInfo.Top - 14;
  if MemoInfo.Height < 60 then MemoInfo.Height := 60;

  { A live drag fires WM_SIZE per pixel; the timer coalesces the storm. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCreditScoreForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TCreditScoreForm.RenderAll;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FRocCanvas, FScene.DrawROCCurve, FRocBitmap,
    PaintROC.ClientWidth, PaintROC.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
  DemoRenderToBitmap(FScoreCanvas, FScene.DrawScoreBars, FScoreBitmap,
    PaintScore.ClientWidth, PaintScore.ClientHeight, VDemoPanel, Ms);
  PaintROC.Invalidate;
  PaintScore.Invalidate;
end;

procedure TCreditScoreForm.PaintROCPaint(Sender: TObject);
begin
  if (FRocBitmap <> nil) and (FRocBitmap.Width > 0) then
      PaintROC.Canvas.Draw(0, 0, FRocBitmap)
  else
    begin
      PaintROC.Canvas.Brush.Color := VDemoPanel;
      PaintROC.Canvas.FillRect(PaintROC.ClientRect);
    end;
end;

procedure TCreditScoreForm.PaintScorePaint(Sender: TObject);
begin
  if (FScoreBitmap <> nil) and (FScoreBitmap.Width > 0) then
      PaintScore.Canvas.Draw(0, 0, FScoreBitmap)
  else
    begin
      PaintScore.Canvas.Brush.Color := VDemoPanel;
      PaintScore.Canvas.FillRect(PaintScore.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TCreditScoreForm.UpdateKpi;
begin
  Cap1.Caption := '排序能力 AUC';
  Val1.Caption := VFmtNum(FScene.AUC, 3);
  Det1.Caption := 'Gini ' + VFmtNum(FScene.Gini, 3) + ' ／ 好坏样本等权';

  Cap2.Caption := 'KS 最大间距';
  Val2.Caption := VFmtNum(FScene.KS, 3);
  Det2.Caption := '好坏累计曲线分离最宽处';

  Cap3.Caption := '证据强度 IV';
  Val3.Caption := VFmtNum(FScene.TotalIV, 3);
  Det3.Caption := Format('收入 %s ／ 逾期 %s ／ 使用率 %s',
    [VFmtNum(FScene.FeatureIV(0), 3), VFmtNum(FScene.FeatureIV(1), 3),
     VFmtNum(FScene.FeatureIV(2), 3)]);

  Cap4.Caption := '稳定性 PSI';
  Val4.Caption := VFmtNum(FScene.PSI, 3);
  Det4.Caption := Format('批准 %s ／ 其中坏账 %s',
    [VFmtNum(FScene.ApprovalRate * 100, 1) + '%',
     VFmtNum(FScene.ApprovedBadRate * 100, 1) + '%']);

  { Colour is a verdict: a card that has drifted must not look calm. }
  if FScene.PSI >= 0.25 then
      Val4.Font.Color := $002020C0
  else if FScene.PSI >= 0.10 then
      Val4.Font.Color := $00007FA5
  else
      Val4.Font.Color := $0050A050;
  if FScene.AUC < 0.65 then
      Val1.Font.Color := $002020C0
  else
      Val1.Font.Color := $0050A050;

  LblRocStat.Caption := Format('AUC %s   Gini %s   KS %s',
    [VFmtNum(FScene.AUC, 3), VFmtNum(FScene.Gini, 3), VFmtNum(FScene.KS, 3)]);
  LblScoreStat.Caption := Format('切分 %s ／ 基线坏账 %s ／ PDO 50',
    [VFmtNum(FScene.Cutoff, 0), VFmtNum(FScene.BaseBadRate * 100, 1) + '%']);
end;

{ --------------------------------------------------------------- bins table }

procedure TCreditScoreForm.FillGrid;
var
  I, Count, N, Bads: Integer;
  BadRate, WoE: Double;
  Feat: Integer;
begin
  Feat := ComboFeature.ItemIndex;
  if Feat < 0 then
      Feat := 0;
  Count := FScene.FeatureBinCount(Feat);

  GridBins.RowCount := Max(2, Count + 1);
  GridBins.Cells[0, 0] := '分箱';
  GridBins.Cells[1, 0] := '区间';
  GridBins.Cells[2, 0] := '样本';
  GridBins.Cells[3, 0] := '坏账';
  GridBins.Cells[4, 0] := '坏账率';
  GridBins.Cells[5, 0] := 'WOE';

  { A refit can shorten the binning, so the leftover rows are cleared instead
    of keeping last sample's numbers. }
  for I := 1 to GridBins.RowCount - 1 do
    begin
      GridBins.Cells[0, I] := '';
      GridBins.Cells[1, I] := '';
      GridBins.Cells[2, I] := '';
      GridBins.Cells[3, I] := '';
      GridBins.Cells[4, I] := '';
      GridBins.Cells[5, I] := '';
    end;

  for I := 0 to Count - 1 do
    begin
      FScene.FeatureBinStats(Feat, I, N, Bads, BadRate, WoE);
      GridBins.Cells[0, I + 1] := 'b' + IntToStr(I + 1);
      GridBins.Cells[1, I + 1] := FScene.FeatureBinCaption(Feat, I);
      GridBins.Cells[2, I + 1] := IntToStr(N);
      GridBins.Cells[3, I + 1] := IntToStr(Bads);
      GridBins.Cells[4, I + 1] := VFmtNum(BadRate * 100, 1) + '%';
      GridBins.Cells[5, I + 1] := VFmtNum(WoE, 3);
    end;

  GridBins.ColWidths[0] := 64;
  GridBins.ColWidths[1] := 190;
  GridBins.ColWidths[2] := 80;
  GridBins.ColWidths[3] := 80;
  GridBins.ColWidths[4] := 90;
  GridBins.ColWidths[5] := 90;

  LblGridIV.Caption := Format('%s ／ %d 箱 ／ IV %s',
    [FScene.FeatureName(Feat), Count, VFmtNum(FScene.FeatureIV(Feat), 4)]);
end;

procedure TCreditScoreForm.ComboFeatureChange(Sender: TObject);
begin
  FillGrid;
  UpdateStatus('切换特征，分箱表已重排');
end;

procedure TCreditScoreForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('样本种子 %d ／ 800 笔申请 ／ ROC 区 %dx%d ／ 重绘 %.0f ms ／ %s',
    [FSeed, PaintROC.ClientWidth, PaintROC.ClientHeight, FRenderMs, ANote]);
end;

{ ----------------------------------------------------------------- buttons }

procedure TCreditScoreForm.BtnRefitClick(Sender: TObject);
begin
  { A new deterministic sample: the same code path runs again, so the numbers
    move for a reason a reviewer can reproduce. }
  FSeed := FSeed + 7919;
  FScene.Resample(FSeed);
  UpdateKpi;
  FillGrid;
  RenderAll;
  UpdateStatus('已重新拟合');
end;

function TCreditScoreForm.ExportBins(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Feat, I, N, Bads: Integer;
  BadRate, WoE: Double;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Lines := TStringList.Create;
  try
    Lines.Add('feature,bin,range,samples,bads,bad_rate,woe');
    for Feat := 0 to FScene.FeatureCount - 1 do
      for I := 0 to FScene.FeatureBinCount(Feat) - 1 do
        begin
          FScene.FeatureBinStats(Feat, I, N, Bads, BadRate, WoE);
          Lines.Add(Format('%s,b%d,%s,%d,%d,%.4f,%.4f',
            [FScene.FeatureName(Feat), I + 1, FScene.FeatureBinCaption(Feat, I),
             N, Bads, BadRate, WoE]));
        end;
    Lines.Add(Format('# model: AUC=%.4f Gini=%.4f KS=%.4f IV=%.4f PSI=%.4f',
      [FScene.AUC, FScene.Gini, FScene.KS, FScene.TotalIV, FScene.PSI]));
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TCreditScoreForm.BtnExportBinsClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('bins', '.csv');
  if ExportBins(FileName) then
      UpdateStatus('分箱表已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TCreditScoreForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 299 ／ 行业信用评分卡' + sLineBreak + sLineBreak
    + '800 笔合成申请，三个特征，WOE 分箱 + 逻辑回归 + PDO 刻度。' + sLineBreak
    + '算法：Z.Industry.CreditScore / Z.Industry.Common。' + sLineBreak + sLineBreak
    + '分箱表是真表格：切换特征、选中复制、导出 CSV；'
    + '窗口拖动后两张曲线按新尺寸重排，不是把位图拉伸。');
end;

procedure TCreditScoreForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TCreditScoreForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FRocCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FRocCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TCreditScoreForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
end;

function TCreditScoreForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TCreditScoreForm.FaultCount: Integer;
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

procedure TCreditScoreForm.ForceRender;
begin
  RenderAll;
  UpdateStatus('自检渲染');
end;

end.
