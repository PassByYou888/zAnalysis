unit _300_RetailOpsForm;

{

  Window for demo 300 - retail operations (VCL).

  This one is a trading desk, not a report: three plots side by side answer the
  three numeric questions a category manager argues about (concentration,
  replenishment, price), and the whole lower half is a ranked SKU book plus the
  written argument:

      header / KPI strip
      +------------+------------+------------+
      | Pareto     | demand/SBA | price      |
      +------------+------------+------------+
      | why these four questions            | SKU list  |
      | (memo)                              | (grid)    |
      +-------------------------------------+-----------+

  The ranked list is a real TStringGrid and can be exported, because "top 20
  per cent carry what" is a claim somebody will re-check in Excel.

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
  _300_RetailOpsScene;

type
  TRetailOpsForm = class(TForm)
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
    PanelCharts: TPanel;
    PanelABC: TPanel;
    LblABCTitle: TLabel;
    LblABCStat: TLabel;
    PaintABC: TPaintBox;
    PanelDemand: TPanel;
    LblDemandTitle: TLabel;
    LblDemandStat: TLabel;
    PaintDemand: TPaintBox;
    PanelPrice: TPanel;
    LblPriceTitle: TLabel;
    LblPriceStat: TLabel;
    PaintPrice: TPaintBox;
    PanelLower: TPanel;
    PanelMemo: TPanel;
    LblMemoTitle: TLabel;
    MemoInfo: TMemo;
    PanelList: TPanel;
    LblListTitle: TLabel;
    LblListNote: TLabel;
    GridSku: TStringGrid;
    PanelBottom: TPanel;
    BtnReplay: TButton;
    BtnExportSku: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintABCPaint(Sender: TObject);
    procedure PaintDemandPaint(Sender: TObject);
    procedure PaintPricePaint(Sender: TObject);
    procedure BtnReplayClick(Sender: TObject);
    procedure BtnExportSkuClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TRetailOpsScene;
    FABCCanvas, FDemandCanvas, FPriceCanvas: TLearnCanvas;
    FABCBitmap, FDemandBitmap, FPriceBitmap: TBitmap;
    FSeed: Int64;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure FillSkuGrid;
    procedure UpdateStatus(const ANote: string);
    function ExportSku(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _300_RetailOpsForm as well, so the global instance cannot. }
  DemoForm300: TRetailOpsForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_300_Industry_RetailOps';
  { The list is an excerpt, not the book: twelve rows keeps the argument visible
    without turning the window into a spreadsheet. }
  ListRows = 9;

procedure TRetailOpsForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FABCBitmap := TBitmap.Create;
  FABCBitmap.PixelFormat := pf24bit;
  FDemandBitmap := TBitmap.Create;
  FDemandBitmap.PixelFormat := pf24bit;
  FPriceBitmap := TBitmap.Create;
  FPriceBitmap.PixelFormat := pf24bit;
  FSeed := 20261127;

  FScene := TRetailOpsScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  MemoInfo.Lines.Clear;
  MemoInfo.Lines.Add('什么该盘点：前 20% 拿走大部分营收，');
  MemoInfo.Lines.Add('A 类管数量精度，C 类双箱法就够。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('一次订多少：慢动销 5 期才动一次，');
  MemoInfo.Lines.Add('均值补货会把库存堆成命中率的倒数。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('卖什么价：p* = c·e/(1+e)，e < -1 才成立。');
  MemoInfo.Lines.Add('');
  MemoInfo.Lines.Add('谁挨着谁摆：关联度 > 1 才值货架位，');
  MemoInfo.Lines.Add('先扣掉两个商品各自的基准占比。');
  MemoInfo.SelStart := 0;

  UpdateKpi;
  FillSkuGrid;
  UpdateStatus('样本已生成');
end;

procedure TRetailOpsForm.FormDestroy(Sender: TObject);
begin
  FABCCanvas.Free;
  FDemandCanvas.Free;
  FPriceCanvas.Free;
  FABCBitmap.Free;
  FDemandBitmap.Free;
  FPriceBitmap.Free;
  FScene.Free;
end;

procedure TRetailOpsForm.FormShow(Sender: TObject);
begin
  RenderAll;
end;

procedure TRetailOpsForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRetailOpsForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TRetailOpsForm.RenderAll;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FABCCanvas, FScene.DrawABC, FABCBitmap,
    PaintABC.ClientWidth, PaintABC.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
  DemoRenderToBitmap(FDemandCanvas, FScene.DrawDemand, FDemandBitmap,
    PaintDemand.ClientWidth, PaintDemand.ClientHeight, VDemoPanel, Ms);
  DemoRenderToBitmap(FPriceCanvas, FScene.DrawPrice, FPriceBitmap,
    PaintPrice.ClientWidth, PaintPrice.ClientHeight, VDemoPanel, Ms);
  PaintABC.Invalidate;
  PaintDemand.Invalidate;
  PaintPrice.Invalidate;
end;

procedure TRetailOpsForm.PaintABCPaint(Sender: TObject);
begin
  if (FABCBitmap <> nil) and (FABCBitmap.Width > 0) then
      PaintABC.Canvas.Draw(0, 0, FABCBitmap)
  else
    begin
      PaintABC.Canvas.Brush.Color := VDemoPanel;
      PaintABC.Canvas.FillRect(PaintABC.ClientRect);
    end;
end;

procedure TRetailOpsForm.PaintDemandPaint(Sender: TObject);
begin
  if (FDemandBitmap <> nil) and (FDemandBitmap.Width > 0) then
      PaintDemand.Canvas.Draw(0, 0, FDemandBitmap)
  else
    begin
      PaintDemand.Canvas.Brush.Color := VDemoPanel;
      PaintDemand.Canvas.FillRect(PaintDemand.ClientRect);
    end;
end;

procedure TRetailOpsForm.PaintPricePaint(Sender: TObject);
begin
  if (FPriceBitmap <> nil) and (FPriceBitmap.Width > 0) then
      PaintPrice.Canvas.Draw(0, 0, FPriceBitmap)
  else
    begin
      PaintPrice.Canvas.Brush.Color := VDemoPanel;
      PaintPrice.Canvas.FillRect(PaintPrice.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TRetailOpsForm.UpdateKpi;
begin
  Cap1.Caption := '前 20% SKU 营收占比';
  Val1.Caption := VFmtNum(FScene.Top20Share * 100, 1) + '%';
  Det1.Caption := Format('A %d ／ B %d ／ C %d 个 SKU',
    [FScene.ACount, FScene.BCount, FScene.CCount]);

  Cap2.Caption := '期均需求（SBA）';
  Val2.Caption := VFmtNum(FScene.RateSBA, 2);
  Det2.Caption := Format('%d/%d 期有需求 ／ 均值法 %s',
    [FScene.Occurrences, FScene.Periods, VFmtNum(FScene.NaiveMean, 2)]);

  Cap3.Caption := '经济批量 EOQ';
  Val3.Caption := VFmtNum(Sqrt(2 * 12000 * 50 / 2.5), 0);
  Det3.Caption := '年需求 12k ／ 单次 50 ／ 持有 2.5';

  Cap4.Caption := '篮筐关联度';
  Val4.Caption := VFmtNum(FScene.LiftValue, 2);
  Det4.Caption := '构造的搭配商品 ／ >1 才值得给货架位';

  { Colour is a verdict, not decoration. }
  if FScene.Top20Share < 0.50 then
      Val1.Font.Color := $002020C0
  else
      Val1.Font.Color := $0050A050;
  if FScene.LiftValue <= 1.0 then
      Val4.Font.Color := $002020C0
  else
      Val4.Font.Color := $0050A050;

  LblABCStat.Caption := Format('A %d ／ B %d ／ C %d，界线 70%% 与 90%%',
    [FScene.ACount, FScene.BCount, FScene.CCount]);
  LblDemandStat.Caption := Format('%d/%d 期有需求（%s） ／ SBA %s ／ 均值法 %s',
    [FScene.Occurrences, FScene.Periods, VFmtNum(FScene.HitRate * 100, 1) + '%',
     VFmtNum(FScene.RateSBA, 2), VFmtNum(FScene.NaiveMean, 2)]);
  LblPriceStat.Caption := Format('弹性 %s ／ R² %s ／ 最优价 %s ／ 挂牌 %s',
    [VFmtNum(FScene.Elasticity, 2), VFmtNum(FScene.ElasticityR2, 2),
     VFmtNum(FScene.OptimalPrice, 2), VFmtNum(FScene.ShelfPrice, 2)]);
end;

{ ---------------------------------------------------------------- SKU list }

procedure TRetailOpsForm.FillSkuGrid;
var
  I: Integer;
begin
  GridSku.RowCount := ListRows + 1;
  GridSku.Cells[0, 0] := '名次';
  GridSku.Cells[1, 0] := '类别';
  GridSku.Cells[2, 0] := '年营收';
  GridSku.Cells[3, 0] := '占比';
  GridSku.Cells[4, 0] := '累计';

  for I := 0 to ListRows - 1 do
    begin
      GridSku.Cells[0, I + 1] := '#' + IntToStr(I + 1);
      GridSku.Cells[1, I + 1] := FScene.SkuClass(I);
      GridSku.Cells[2, I + 1] := VFmtNum(FScene.SkuValue(I), 0);
      GridSku.Cells[3, I + 1] := VFmtNum(FScene.SkuShare(I) * 100, 1) + '%';
      GridSku.Cells[4, I + 1] := VFmtNum(FScene.SkuCumShare(I) * 100, 1) + '%';
    end;

  GridSku.ColWidths[0] := 90;
  GridSku.ColWidths[1] := 70;
  GridSku.ColWidths[2] := 130;
  GridSku.ColWidths[3] := 110;
  GridSku.ColWidths[4] := 110;

  LblListNote.Caption := Format('共 %d 个 SKU ／ 前 %d 名累计 %s',
    [FScene.SkusCount, ListRows,
     VFmtNum(FScene.SkuCumShare(ListRows - 1) * 100, 1) + '%']);
end;

procedure TRetailOpsForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('样本种子 %d ／ %d 个 SKU ／ 图表 %dx%d ／ 重绘 %.0f ms ／ %s',
    [FSeed, FScene.SkusCount, PaintABC.ClientWidth, PaintABC.ClientHeight,
     FRenderMs, ANote]);
end;

{ ----------------------------------------------------------------- buttons }

procedure TRetailOpsForm.BtnReplayClick(Sender: TObject);
begin
  { A new deterministic book: same formulas, different catalogue, so a reviewer
    can see which conclusions survive the resample. }
  FSeed := FSeed + 7919;
  FScene.Resample(FSeed);
  UpdateKpi;
  FillSkuGrid;
  RenderAll;
  UpdateStatus('已换一批数据');
end;

function TRetailOpsForm.ExportSku(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Lines := TStringList.Create;
  try
    Lines.Add('rank,class,annual_value,share,cumulative');
    for I := 0 to FScene.SkusCount - 1 do
        Lines.Add(Format('%d,%s,%.2f,%.5f,%.5f',
          [I + 1, FScene.SkuClass(I), FScene.SkuValue(I),
           FScene.SkuShare(I), FScene.SkuCumShare(I)]));
    Lines.Add(Format('# top20=%.4f elasticity=%.4f optimum=%.2f lift=%.3f sba=%.3f',
      [FScene.Top20Share, FScene.Elasticity, FScene.OptimalPrice,
       FScene.LiftValue, FScene.RateSBA]));
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TRetailOpsForm.BtnExportSkuClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('skus', '.csv');
  if ExportSku(FileName) then
      UpdateStatus('SKU 榜已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TRetailOpsForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 300 ／ 行业零售运营' + sLineBreak + sLineBreak
    + '60 个 SKU、120 期间歇需求、24 个价格观测点、400 个篮筐。' + sLineBreak
    + '算法：Z.Industry.RetailOps（ABC / Croston+SBA / EOQ / 价格弹性 / 篮筐关联度）。'
    + sLineBreak + sLineBreak
    + '三张图都是按当前矩形重画，不是位图缩放；SKU 榜是真表格，可选中复制或导出。');
end;

procedure TRetailOpsForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TRetailOpsForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FABCCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FABCCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TRetailOpsForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
end;

function TRetailOpsForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TRetailOpsForm.FaultCount: Integer;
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

procedure TRetailOpsForm.ForceRender;
begin
  RenderAll;
  UpdateStatus('自检渲染');
end;

end.
