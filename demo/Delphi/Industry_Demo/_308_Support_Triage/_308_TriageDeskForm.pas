unit _308_TriageDeskForm;

{

  Window for demo 308 - support ticket triage desk (VCL).

  The page a service operations lead opens before deciding whether to let the
  bot answer on its own: the confusion matrix on the held-out tickets, the gate
  curve that decides how many tickets may go automatic, and the labour bill.

      header / KPI strip (accuracy, coverage, accuracy inside coverage, saving)
      +----------------+------------------------------+-----------------+
      | confusion 4x4  | gate: coverage vs accuracy   | labour bill     |
      | (audit trail)  | at 41 thresholds, floor rule | (before/after)  |
      +----------------+------------------------------+-----------------+

  Three cards side by side, not one hero and two readings: the argument is a
  chain (matrix proves the reading, the gate turns it into coverage, the bill
  prices it), so the three are read left to right in that order.

  Controls: pin the gate by hand, deal a new corpus, export the numbers.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, LearnDemo.VclHost,
  _308_TriageDeskScene;

type
  TTriageDeskForm = class(TForm)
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
    PanelMatrix: TPanel;
    LblMatrixTitle: TLabel;
    LblMatrixTag: TLabel;
    PaintMatrix: TPaintBox;
    PanelGate: TPanel;
    LblGateTitle: TLabel;
    LblGateTag: TLabel;
    PaintGate: TPaintBox;
    PanelLabor: TPanel;
    LblLaborTitle: TLabel;
    PaintLabor: TPaintBox;
    PanelBottom: TPanel;
    BtnResample: TButton;
    LblGateCap: TLabel;
    ComboGate: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintMatrixPaint(Sender: TObject);
    procedure PaintGatePaint(Sender: TObject);
    procedure PaintLaborPaint(Sender: TObject);
    procedure BtnResampleClick(Sender: TObject);
    procedure ComboGateChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TTriageDeskScene;
    FMatrixCanvas, FGateCanvas, FLaborCanvas: TLearnCanvas;
    FMatrixBitmap, FGateBitmap, FLaborBitmap: TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure RenderMatrix;
    procedure LayoutCards;
    procedure UpdateKpi;
    procedure UpdateTags;
    procedure UpdateStatus(const ANote: string);
    function ExportTriage(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _308_TriageDeskForm as well, so the instance cannot be. }
  DemoForm308: TTriageDeskForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_308_Support_Triage';
  GateChoices = 5;   { manual gates offered by the combo, 0.5 .. 2.5 }

procedure TTriageDeskForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FMatrixBitmap := TBitmap.Create;
  FMatrixBitmap.PixelFormat := pf24bit;
  FGateBitmap := TBitmap.Create;
  FGateBitmap.PixelFormat := pf24bit;
  FLaborBitmap := TBitmap.Create;
  FLaborBitmap.PixelFormat := pf24bit;
  FSeed := 20261208;

  FScene := TTriageDeskScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  { Captions live here, not in the dfm: the dfm stays pure ASCII and a non ASCII
    literal in it is a mojibake trap no converter catches. }
  Caption := '308 客服工单分流台 — 混淆矩阵 / 置信门槛 / 人工账';
  LblTitle.Caption := '客服工单智能分流台';
  LblSubtitle.Caption := '308 · 客服 · 一张混淆矩阵、一条置信门槛曲线、一张人工账 · '
    + '工单按中文单字＋双字 gram 分词，朴素贝叶斯分流，只把够确信的交给机器人';
  BtnClose.Caption := '关闭';
  LblMatrixTitle.Caption := '混淆矩阵（测试集）';
  LblGateTitle.Caption := '置信阈值与自动覆盖';
  LblLaborTitle.Caption := '人工账';
  BtnResample.Caption := '换一批工单';
  BtnExport.Caption := '导出分流 CSV';
  BtnAbout.Caption := '关于';
  LblGateCap.Caption := '置信门槛';

  ComboGate.Items.Clear;
  ComboGate.Items.Add('自动');
  ComboGate.Items.Add('0.5');
  ComboGate.Items.Add('1.0');
  ComboGate.Items.Add('1.5');
  ComboGate.Items.Add('2.0');
  ComboGate.Items.Add('2.5');
  ComboGate.ItemIndex := 0;

  UpdateTags;
end;

procedure TTriageDeskForm.FormDestroy(Sender: TObject);
begin
  FMatrixCanvas.Free;
  FGateCanvas.Free;
  FLaborCanvas.Free;
  FMatrixBitmap.Free;
  FGateBitmap.Free;
  FLaborBitmap.Free;
  FScene.Free;
end;

procedure TTriageDeskForm.FormShow(Sender: TObject);
begin
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      UpdateStatus('语料已生成、模型已训练');
    end;
  RenderAll;
end;

procedure TTriageDeskForm.FormResize(Sender: TObject);
begin
  { One redraw per drag, not one per WM_SIZE. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TTriageDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TTriageDeskForm.LayoutCards;
var
  Avail, MatrixW, LaborW: Integer;
begin
  { Three cards in one row: the matrix needs width to stay square, the labour
    bill is a column of words, and the gate takes whatever is left. Both fixed
    widths give up room to the gate before they clip their own text. }
  Avail := PanelBody.ClientWidth - 48;
  if Avail < 600 then Avail := 600;
  MatrixW := Avail * 32 div 100;
  LaborW := Avail * 24 div 100;

  if MatrixW < 384 then MatrixW := 384;
  if MatrixW > Avail - 620 then MatrixW := Avail - 620;

  if LaborW < 286 then LaborW := 286;
  if LaborW > Avail - MatrixW - 400 then LaborW := Avail - MatrixW - 400;

  if PanelMatrix.Width <> MatrixW then PanelMatrix.Width := MatrixW;
  if PanelLabor.Width <> LaborW then PanelLabor.Width := LaborW;
end;

procedure TTriageDeskForm.RenderMatrix;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FMatrixCanvas, FScene.DrawMatrix, FMatrixBitmap,
    PaintMatrix.ClientWidth, PaintMatrix.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
end;

procedure TTriageDeskForm.RenderAll;
var
  Ms: Double;
begin
  LayoutCards;
  RenderMatrix;
  DemoRenderToBitmap(FGateCanvas, FScene.DrawGate, FGateBitmap,
    PaintGate.ClientWidth, PaintGate.ClientHeight, VDemoPanel, Ms);
  DemoRenderToBitmap(FLaborCanvas, FScene.DrawLabor, FLaborBitmap,
    PaintLabor.ClientWidth, PaintLabor.ClientHeight, VDemoPanel, Ms);
  PaintMatrix.Invalidate;
  PaintGate.Invalidate;
  PaintLabor.Invalidate;
end;

procedure TTriageDeskForm.PaintMatrixPaint(Sender: TObject);
begin
  { A paint box laid out after the last render would blit a bitmap of the wrong
    size, or nothing at all: re-render instead of showing stale pixels. }
  if (FMatrixBitmap = nil) or (FMatrixBitmap.Width <> PaintMatrix.ClientWidth)
    or (FMatrixBitmap.Height <> PaintMatrix.ClientHeight) then
      RenderMatrix;
  if (FMatrixBitmap <> nil) and (FMatrixBitmap.Width > 0) then
      PaintMatrix.Canvas.Draw(0, 0, FMatrixBitmap)
  else
    begin
      PaintMatrix.Canvas.Brush.Color := VDemoPanel;
      PaintMatrix.Canvas.FillRect(PaintMatrix.ClientRect);
    end;
end;

procedure TTriageDeskForm.PaintGatePaint(Sender: TObject);
begin
  if (FGateBitmap <> nil) and (FGateBitmap.Width > 0) then
      PaintGate.Canvas.Draw(0, 0, FGateBitmap)
  else
    begin
      PaintGate.Canvas.Brush.Color := VDemoPanel;
      PaintGate.Canvas.FillRect(PaintGate.ClientRect);
    end;
end;

procedure TTriageDeskForm.PaintLaborPaint(Sender: TObject);
begin
  if (FLaborBitmap <> nil) and (FLaborBitmap.Width > 0) then
      PaintLabor.Canvas.Draw(0, 0, FLaborBitmap)
  else
    begin
      PaintLabor.Canvas.Brush.Color := VDemoPanel;
      PaintLabor.Canvas.FillRect(PaintLabor.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TTriageDeskForm.UpdateKpi;
begin
  Cap1.Caption := '判读准确率';
  Val1.Caption := VFmtNum(FScene.Accuracy * 100, 1) + '%';
  Det1.Caption := Format('测试 %d 单，四分类', [FScene.TestCount]);

  Cap2.Caption := '自动覆盖';
  Val2.Caption := VFmtNum(FScene.Coverage * 100, 0) + '%';
  if FScene.GateIsAuto then
      Det2.Caption := Format('自动门槛 %s', [VFmtNum(FScene.Gate, 1)])
  else
      Det2.Caption := Format('手动门槛 %s', [VFmtNum(FScene.Gate, 1)]);

  Cap3.Caption := '覆盖内准确';
  Val3.Caption := VFmtNum(FScene.CoverageAccuracy * 100, 1) + '%';
  Det3.Caption := Format('门槛 %s%% 才放行', [VFmtNum(FScene.Floor * 100, 0)]);

  Cap4.Caption := '年省人工';
  Val4.Caption := VFmtNum(FScene.SavingMoney / 10000, 1) + ' 万';
  Det4.Caption := Format('每天省 %s 分钟／%s FTE',
    [VFmtNum(FScene.SavingMin, 0), VFmtNum(FScene.SavingFTE, 2)]);

  { Colour is a verdict: if the coverage accuracy falls under the floor the
    policy on screen is not the one the business can sign off. }
  if FScene.CoverageAccuracy >= FScene.Floor then
      Val3.Font.Color := $0050A050
  else
      Val3.Font.Color := $002020C0;
  if FScene.SavingMoney > 0 then
      Val4.Font.Color := $0050A050
  else
      Val4.Font.Color := $002020C0;
end;

procedure TTriageDeskForm.UpdateTags;
begin
  LblMatrixTag.Caption := Format('测试 %d 单 · 词表 %d',
    [FScene.TestCount, FScene.VocabSize]);
  LblGateTag.Caption := Format('覆盖 %s%% / 覆盖内 %s%%',
    [VFmtNum(FScene.Coverage * 100, 0),
     VFmtNum(FScene.CoverageAccuracy * 100, 1)]);
end;

procedure TTriageDeskForm.UpdateStatus(const ANote: string);
begin
  { One short line: the strip is read at a glance, and a long tail was being
    clipped at the right edge of the window. }
  LblStatus.Caption := Format('准确 %s%% ／ 覆盖 %s%% ／ 年省 %s 万 ／ %.0f ms ／ %s',
    [VFmtNum(FScene.Accuracy * 100, 1), VFmtNum(FScene.Coverage * 100, 0),
     VFmtNum(FScene.SavingMoney / 10000, 1), FRenderMs, ANote]);
end;

{ ------------------------------------------------------------------ actions }

procedure TTriageDeskForm.BtnResampleClick(Sender: TObject);
begin
  { Same four queues, new draw of tickets: the corpus changes, the templates do
    not, so a reader sees how much the numbers move on sampling alone. }
  Inc(FSeed, 7919);
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateTags;
  RenderAll;
  UpdateStatus('换一批工单');
end;

procedure TTriageDeskForm.ComboGateChange(Sender: TObject);
var
  Gate: Double;
begin
  if ComboGate.ItemIndex <= 0 then
      Gate := -1
  else
      Gate := ComboGate.ItemIndex * 0.5;
  FScene.SetGate(Gate);
  UpdateKpi;
  UpdateTags;
  RenderAll;
  if FScene.GateIsAuto then
      UpdateStatus('门槛回到自动')
  else
      UpdateStatus(Format('门槛手动 %s', [VFmtNum(FScene.Gate, 1)]));
end;

function TTriageDeskForm.ExportTriage(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I, J: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Lines := TStringList.Create;
  try
    { The matrix, the whole gate sweep and the bill, so the page can be
      rebuilt without the binary. }
    Lines.Add('true_queue,' + Format('%s,%s,%s,%s', [
      FScene.ClassShort(0), FScene.ClassShort(1), FScene.ClassShort(2),
      FScene.ClassShort(3)]));
    for I := 0 to FScene.ClassCount - 1 do
      begin
        Lines.Add(FScene.ClassShort(I) + Format(',%d,%d,%d,%d',
          [FScene.MatrixValue(I, 0), FScene.MatrixValue(I, 1),
           FScene.MatrixValue(I, 2), FScene.MatrixValue(I, 3)]));
      end;
    Lines.Add('threshold,coverage_pct,accuracy_inside_pct');
    J := 0;
    for I := 0 to FScene.ThresholdCount - 1 do
      begin
        { Every other step is enough for a spreadsheet and keeps the file
          readable; the policy row is added separately below. }
        if (I mod 2 = 0) or (Abs(FScene.ThresholdAt(I) - FScene.Gate) < 1E-9) then
            Lines.Add(Format('%.1f,%.2f,%.2f', [FScene.ThresholdAt(I),
              FScene.CoverageAt(I) * 100, FScene.AccuracyAt(I) * 100]));
        Inc(J);
      end;
    Lines.Add(Format('# gate=%.2f auto=%s accuracy_all=%.4f coverage=%.4f '
      + 'coverage_accuracy=%.4f saving_min=%.2f saving_money=%.2f fte=%.3f '
      + 'auto_wrong=%.2f deflected=%.2f test=%d vocab=%d',
      [FScene.Gate, BoolToStr(FScene.GateIsAuto, True), FScene.Accuracy,
       FScene.Coverage, FScene.CoverageAccuracy, FScene.SavingMin,
       FScene.SavingMoney, FScene.SavingFTE, FScene.AutoWrong,
       FScene.Deflected, FScene.TestCount, FScene.VocabSize]));
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TTriageDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('triage_gate', '.csv');
  if ExportTriage(FileName) then
      UpdateStatus('矩阵与门槛曲线已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 data 目录权限');
end;

procedure TTriageDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 308 ／ 客服·工单智能分流' + sLineBreak + sLineBreak
    + Format('%d 单四队列语料，训练 %d 单、测试 %d 单；整体准确 %s%%，'
      + '门槛 %s 时覆盖 %s%%、覆盖内 %s%%，年省 %s 元。',
      [FScene.TestCount + FScene.TrainCount, FScene.TrainCount, FScene.TestCount,
       VFmtNum(FScene.Accuracy * 100, 1), VFmtNum(FScene.Gate, 1),
       VFmtNum(FScene.Coverage * 100, 0),
       VFmtNum(FScene.CoverageAccuracy * 100, 1),
       VFmtNum(FScene.SavingMoney, 0)])
    + sLineBreak + sLineBreak
    + '算法：Z.Industry.SupportTriage（中文单字 + 双字 gram 分词、拉普拉斯平滑的'
    + '多项式朴素贝叶斯、最佳与次佳队列的置信边际、覆盖/准确率标定、'
    + '含误判返工的净节省）。'
    + sLineBreak + sLineBreak
    + '三张卡各按自己那块矩形重画；门槛下拉可手动压高阈值看覆盖与准确率如何'
    + '互换；换一批工单只重抽语料；导出 CSV 含矩阵、门槛扫描与汇总行。');
end;

procedure TTriageDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TTriageDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FMatrixCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FMatrixCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TTriageDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
end;

function TTriageDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TTriageDeskForm.FaultCount: Integer;
var
  Lines: TStringList;
  I: Integer;
  T: string;
begin
  { A report without the counter must not pass silently. }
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

procedure TTriageDeskForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      UpdateTags;
    end;
  RenderAll;
  UpdateStatus('自检');
end;

end.
