unit _300_RetailOpsForm;

{

  Window for demo 300 - retail operations.  FPC/LCL port of
  S:\Industry_Demo\_300_Industry_RetailOps\_300_RetailOpsForm.pas.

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

  The ranked list is a real TStringGrid and can be exported, because "top 20 per
  cent carry what" is a claim somebody will re-check in Excel.

  Port notes against the Delphi build:
    * Vcl.* units became LCL units; TGridPanel does not exist in LCL, so the
      four designed KPI cells are equalised by LayoutKpiCells from FormResize
      and are still declared in the .lfm, never built in code.
    * DemoRenderToBitmap (LearnDemo.VclHost) has no counterpart here, so
      RenderAll does the three steps itself - SetSize, scene.Draw*, Flush,
      RasterToBitmap - once for each of the three paint boxes.
    * the exit screenshot is taken in FormClose and bound in the .lfm by
      OnClose = FormClose; a method that exists but is not bound never runs.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, LCLType,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _300_RetailOpsScene;

type
  TRetailOpsForm = class(TForm)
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
    { The parameter is not called Action: TForm already publishes an Action
      property, and a parameter of that name collides with it in fpc. }
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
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
    { Graphics.TBitmap, not TBitmap: the Windows unit declares its own TBitmap
      record and shadows the one from Graphics. }
    FABCBitmap, FDemandBitmap, FPriceBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure FillSkuGrid;
    procedure UpdateStatus(const ANote: string);
    procedure LayoutKpiCells;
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

{$R *.lfm}

const
  { The list is an excerpt, not the book.  The design gives the grid 220 px and
    a 20 px row (the .dfm says DefaultRowHeight = 20), so nine rows plus the
    fixed header use 200 of them and the tenth stays for the phantom row. }
  ListRows = 9;

{ ------------------------------------------------------------------- window }

procedure TRetailOpsForm.FormCreate(Sender: TObject);
begin
  { Everything this demo writes lands beside the executable. }
  FOutputDir := DemoExeDir;
  EvidenceBegin('300 industry retail operations');

  FABCBitmap := Graphics.TBitmap.Create;
  FABCBitmap.PixelFormat := pf24bit;
  FDemandBitmap := Graphics.TBitmap.Create;
  FDemandBitmap.PixelFormat := pf24bit;
  FPriceBitmap := Graphics.TBitmap.Create;
  FPriceBitmap.PixelFormat := pf24bit;
  FSeed := 20261127;

  { A stage trace next to the pictures is the only way to locate a fault in a
    GUI process that has no console. }
  FScene := TRetailOpsScene.Create(DemoBoot('_300_Industry_RetailOps'));
  FScene.Prepare;
  EvidenceNote(Format('scene ready seed=%d skus=%d top20=%s lift=%s',
    [FSeed, FScene.SkusCount, DemoNum(FScene.Top20Share, 4),
     DemoNum(FScene.LiftValue, 3)]));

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

  LayoutKpiCells;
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

procedure TRetailOpsForm.FormClose(Sender: TObject; var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  { The last state is left beside the exe as <exe>_screen.png, so a human run
    can be reviewed afterwards without repeating the clicks. }
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TRetailOpsForm.FormShow(Sender: TObject);
begin
  RenderAll;
end;

procedure TRetailOpsForm.FormResize(Sender: TObject);
begin
  LayoutKpiCells;
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRetailOpsForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  I, Slot, Wide: Integer;
begin
  { Each cell carries 4 px of BorderSpacing on both sides, so the strip spends
    8 px on the outer margins and 8 px per cell.  The last cell absorbs the
    remainder, otherwise rounding leaves a 1-3 px gutter at 100 % zoom. }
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

procedure TRetailOpsForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TRetailOpsForm.RenderAll;
var
  W, H: Integer;
  Tick: QWord;
begin
  W := PaintABC.ClientWidth;
  H := PaintABC.ClientHeight;
  if (W >= 80) and (H >= 80) then
    begin
      Tick := GetTickCount64;
      if FABCCanvas = nil then
        begin
          FABCCanvas := NewLearnCanvas;
          { Z.DrawEngine rasterises CJK itself; the flag and the face name are
            kept only so the scene code ports without edits. }
          FABCCanvas.NativeText := True;
          FABCCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FABCCanvas.SetSize(W, H, VDemoPanel);
      FScene.DrawABC(FABCCanvas, 0, 0, W, H);
      FABCCanvas.Flush;
      RasterToBitmap(FABCCanvas, FABCBitmap);
      PaintABC.Invalidate;
      FRenderMs := GetTickCount64 - Tick;
    end;

  W := PaintDemand.ClientWidth;
  H := PaintDemand.ClientHeight;
  if (W >= 80) and (H >= 80) then
    begin
      if FDemandCanvas = nil then
        begin
          FDemandCanvas := NewLearnCanvas;
          FDemandCanvas.NativeText := True;
          FDemandCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FDemandCanvas.SetSize(W, H, VDemoPanel);
      FScene.DrawDemand(FDemandCanvas, 0, 0, W, H);
      FDemandCanvas.Flush;
      RasterToBitmap(FDemandCanvas, FDemandBitmap);
      PaintDemand.Invalidate;
    end;

  W := PaintPrice.ClientWidth;
  H := PaintPrice.ClientHeight;
  if (W >= 80) and (H >= 80) then
    begin
      if FPriceCanvas = nil then
        begin
          FPriceCanvas := NewLearnCanvas;
          FPriceCanvas.NativeText := True;
          FPriceCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FPriceCanvas.SetSize(W, H, VDemoPanel);
      FScene.DrawPrice(FPriceCanvas, 0, 0, W, H);
      FPriceCanvas.Flush;
      RasterToBitmap(FPriceCanvas, FPriceBitmap);
      PaintPrice.Invalidate;
    end;

  EvidenceNote(Format('render abc %dx%d demand %dx%d price %dx%d %.0f ms',
    [PaintABC.ClientWidth, PaintABC.ClientHeight,
     PaintDemand.ClientWidth, PaintDemand.ClientHeight,
     PaintPrice.ClientWidth, PaintPrice.ClientHeight, FRenderMs]));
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

  { Colour is a verdict, not decoration.  The literals are the Delphi TColor
    values from the .dfm, unchanged - LCL keeps the same $00BBGGRR order. }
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

  { Widths sum to 662 of the designed 672 px, so the five columns fill the grid
    and the empty strip on the right disappears at the default size. }
  GridSku.ColWidths[0] := 96;
  GridSku.ColWidths[1] := 76;
  GridSku.ColWidths[2] := 160;
  GridSku.ColWidths[3] := 165;
  GridSku.ColWidths[4] := 165;

  { The baseline screenshot has the first row selected, so the list reads as a
    starting point rather than as a frozen table. }
  GridSku.Row := 1;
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
  EvidenceNote(Format('replay seed=%d top20=%s lift=%s',
    [FSeed, DemoNum(FScene.Top20Share, 4), DemoNum(FScene.LiftValue, 3)]));
end;

function TRetailOpsForm.ExportSku(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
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
    { The csv is pure ASCII (rank, class letter, numbers), so no encoding
      parameter is needed and fpc's plain SaveToFile is enough. }
    Lines.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TRetailOpsForm.BtnExportSkuClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoFile('skus', '.csv');
  if ExportSku(FileName) then
    begin
      UpdateStatus('SKU 榜已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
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
  EvidenceNote('about shown');
end;

procedure TRetailOpsForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

procedure TRetailOpsForm.ForceRender;
begin
  { A resize that arrives while the form is still hidden leaves the paint boxes
    at their design size; the self test calls this once the window is up. }
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TRetailOpsForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FABCCanvas = nil then
      Exit;
  FABCCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok=' + BoolToStr(Result, True));
end;

function TRetailOpsForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TRetailOpsForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TRetailOpsForm.FaultCount: Integer;
var
  Lines: TStringList;
  I: Integer;
  LineText: string;
begin
  Result := 0;
  Lines := TStringList.Create;
  try
    Lines.Text := ReportText;
    for I := 0 to Lines.Count - 1 do
      begin
        LineText := Trim(Lines[I]);
        if Pos('TOTAL_FAIL=', UpperCase(LineText)) = 1 then
            Result := StrToIntDef(Copy(LineText, Length('TOTAL_FAIL=') + 1,
              MaxInt), 1);
      end;
    { A report without the counter must not pass silently. }
    if Pos('TOTAL_FAIL=', UpperCase(Lines.Text)) = 0 then
        Result := 1;
  finally
    Lines.Free;
  end;
end;

end.
