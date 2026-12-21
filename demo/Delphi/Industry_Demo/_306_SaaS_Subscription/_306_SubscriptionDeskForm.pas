unit _306_SubscriptionDeskForm;

{

  Window for demo 306 - recurring revenue desk (VCL).

  The page a head of revenue opens on Monday: this month's MRR bridge, the
  cohort ladder behind the retention claim, the four investor ratios against
  their thresholds, and the line by line movements the bridge was built from.

      header / KPI strip (closing MRR hero, NDR, GRR, Rule of 40)
      +-------------------+--------------------------+------------------+
      | cohort ladder     | MRR waterfall            | investor memo    |
      | (painted)         | (painted, hero)          |                  |
      +-------------------+--------------------------+                  |
      | ratios vs line    | movement table           |                  |
      | (painted)         | (real grid, copyable)    |                  |
      +-------------------+--------------------------+------------------+

  Layout note: the KPI strip is deliberately unequal - closing MRR is the number
  everyone reads first, so it gets a third of the width and a bigger type.

  The scope combo switches between this month, last month and the plan; every
  panel, including the table, moves with it.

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
  _306_SubscriptionDeskScene;

type
  TSubscriptionDeskForm = class(TForm)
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
    PanelLeft: TPanel;
    PanelCohort: TPanel;
    LblCohortTitle: TLabel;
    PaintCohort: TPaintBox;
    PanelRatio: TPanel;
    LblRatioTitle: TLabel;
    PaintRatio: TPaintBox;
    PanelCenter: TPanel;
    PanelBridge: TPanel;
    LblBridgeTitle: TLabel;
    PaintBridge: TPaintBox;
    PanelBook: TPanel;
    LblBookTitle: TLabel;
    LblBH1: TLabel;
    LblBH2: TLabel;
    LblBH3: TLabel;
    LblBH4: TLabel;
    GridBook: TStringGrid;
    LblBookNote: TLabel;
    PanelRight: TPanel;
    LblMemoTitle: TLabel;
    MemoInfo: TMemo;
    PanelBottom: TPanel;
    BtnResample: TButton;
    LblScopeCap: TLabel;
    ComboScope: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintBridgePaint(Sender: TObject);
    procedure PaintCohortPaint(Sender: TObject);
    procedure PaintRatioPaint(Sender: TObject);
    procedure GridBookDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
    procedure BtnResampleClick(Sender: TObject);
    procedure ComboScopeChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TSubscriptionDeskScene;
    FBridgeCanvas, FCohortCanvas, FRatioCanvas: TLearnCanvas;
    FBridgeBitmap, FCohortBitmap, FRatioBitmap: TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure RenderBridge;
    procedure UpdateKpi;
    procedure UpdateMemo;
    procedure FillBook;
    procedure LayoutCards;
    procedure UpdateStatus(const ANote: string);
    function ExportBridge(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _306_SubscriptionDeskForm as well, so the instance cannot. }
  DemoForm306: TSubscriptionDeskForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_306_SaaS_Subscription';

procedure TSubscriptionDeskForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FBridgeBitmap := TBitmap.Create;
  FBridgeBitmap.PixelFormat := pf24bit;
  FCohortBitmap := TBitmap.Create;
  FCohortBitmap.PixelFormat := pf24bit;
  FRatioBitmap := TBitmap.Create;
  FRatioBitmap.PixelFormat := pf24bit;
  FSeed := 20261206;

  FScene := TSubscriptionDeskScene.Create(DemoOutFile('runtime_trace',
    '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  { Captions live here, not in the dfm: the dfm stays pure ASCII and a non ASCII
    literal in it is a mojibake trap no converter catches. }
  Caption := '306 订阅收入台 — MRR 桥 / 同期群 / 投资人指标';
  LblTitle.Caption := '订阅收入台';
  LblSubtitle.Caption := '306 · SaaS · 一个月 MRR 桥、四个季度同期群、四条门槛线 · '
    + '期末 MRR 要对得上账，留存要活得过第 12 个月';
  BtnClose.Caption := '关闭';
  LblCohortTitle.Caption := '同期群留存 / 按季度';
  LblRatioTitle.Caption := '投资人指标 / 对照门槛';
  LblBridgeTitle.Caption := 'MRR 桥图 / 五个变动';
  LblBookTitle.Caption := '变动明细（千元）';
  LblMemoTitle.Caption := '投资人一页';
  LblBH1.Caption := '变动';
  LblBH2.Caption := 'MRR';
  LblBH3.Caption := '占期初';
  LblBH4.Caption := '读法';
  BtnResample.Caption := '换一个月账本';
  BtnExport.Caption := '导出桥图 CSV';
  BtnAbout.Caption := '关于';
  LblScopeCap.Caption := '口径';

  ComboScope.Items.Clear;
  ComboScope.Items.Add('本月');
  ComboScope.Items.Add('上月');
  ComboScope.Items.Add('预算');
  ComboScope.ItemIndex := 0;

  UpdateMemo;
end;

procedure TSubscriptionDeskForm.FormDestroy(Sender: TObject);
begin
  FBridgeCanvas.Free;
  FCohortCanvas.Free;
  FRatioCanvas.Free;
  FBridgeBitmap.Free;
  FCohortBitmap.Free;
  FRatioBitmap.Free;
  FScene.Free;
end;

procedure TSubscriptionDeskForm.FormShow(Sender: TObject);
begin
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      FillBook;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
end;

procedure TSubscriptionDeskForm.FormResize(Sender: TObject);
begin
  { One redraw per drag, not one per WM_SIZE. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TSubscriptionDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  LayoutCards;
  RenderAll;
  FillBook;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TSubscriptionDeskForm.LayoutCards;
var
  CohortH, BookH: Integer;
begin
  { The cohort card and the table keep a floor, so a short window gives height
    back to the waterfall instead of squeezing rows until the numbers clip. }
  CohortH := PanelLeft.ClientHeight div 2;
  if CohortH < 230 then
      CohortH := 230;
  if PanelCohort.Height <> CohortH then
      PanelCohort.Height := CohortH;

  BookH := PanelCenter.ClientHeight - 300;
  if BookH < 210 then
      BookH := 210;
  if BookH > 268 then
      BookH := 268;
  if PanelBook.Height <> BookH then
      PanelBook.Height := BookH;
end;

procedure TSubscriptionDeskForm.RenderBridge;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FBridgeCanvas, FScene.DrawBridge, FBridgeBitmap,
    PaintBridge.ClientWidth, PaintBridge.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
end;

procedure TSubscriptionDeskForm.RenderAll;
var
  Ms: Double;
begin
  LayoutCards;
  RenderBridge;
  DemoRenderToBitmap(FCohortCanvas, FScene.DrawCohort, FCohortBitmap,
    PaintCohort.ClientWidth, PaintCohort.ClientHeight, VDemoPanel, Ms);
  DemoRenderToBitmap(FRatioCanvas, FScene.DrawRatios, FRatioBitmap,
    PaintRatio.ClientWidth, PaintRatio.ClientHeight, VDemoPanel, Ms);
  PaintBridge.Invalidate;
  PaintCohort.Invalidate;
  PaintRatio.Invalidate;
end;

procedure TSubscriptionDeskForm.PaintBridgePaint(Sender: TObject);
begin
  { A paint box that was laid out after the last render would show a bitmap of
    the wrong size, or nothing at all: re-render instead of blitting stale
    pixels. }
  if (FBridgeBitmap = nil) or (FBridgeBitmap.Width <> PaintBridge.ClientWidth)
    or (FBridgeBitmap.Height <> PaintBridge.ClientHeight) then
      RenderBridge;
  if (FBridgeBitmap <> nil) and (FBridgeBitmap.Width > 0) then
      PaintBridge.Canvas.Draw(0, 0, FBridgeBitmap)
  else
    begin
      PaintBridge.Canvas.Brush.Color := VDemoPanel;
      PaintBridge.Canvas.FillRect(PaintBridge.ClientRect);
    end;
end;

procedure TSubscriptionDeskForm.PaintCohortPaint(Sender: TObject);
begin
  if (FCohortBitmap <> nil) and (FCohortBitmap.Width > 0) then
      PaintCohort.Canvas.Draw(0, 0, FCohortBitmap)
  else
    begin
      PaintCohort.Canvas.Brush.Color := VDemoPanel;
      PaintCohort.Canvas.FillRect(PaintCohort.ClientRect);
    end;
end;

procedure TSubscriptionDeskForm.PaintRatioPaint(Sender: TObject);
begin
  if (FRatioBitmap <> nil) and (FRatioBitmap.Width > 0) then
      PaintRatio.Canvas.Draw(0, 0, FRatioBitmap)
  else
    begin
      PaintRatio.Canvas.Brush.Color := VDemoPanel;
      PaintRatio.Canvas.FillRect(PaintRatio.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TSubscriptionDeskForm.UpdateKpi;
begin
  Cap1.Caption := '期末 MRR（千）';
  Val1.Caption := VFmtNum(FScene.Closing, 0);
  Det1.Caption := Format('期初 %s ＋ 净增 %s ／ %s口径',
    [VFmtNum(FScene.Opening, 0),
     VFmtNum(FScene.Closing - FScene.Opening, 0), FScene.ScenarioName]);

  Cap2.Caption := 'NDR 净收入留存';
  Val2.Caption := VFmtNum(FScene.NDR * 100, 1) + '%';
  Det2.Caption := '含扩容，老客户越用越多';

  Cap3.Caption := 'GRR 毛收入留存';
  Val3.Caption := VFmtNum(FScene.GRR * 100, 1) + '%';
  Det3.Caption := '不含扩容，只看漏掉多少';

  Cap4.Caption := '40 法则';
  Val4.Caption := VFmtNum(FScene.Rule40, 2);
  Det4.Caption := '增长 ＋ 利润率，门槛 0.40';

  { Colour is a verdict: retention below 100 percent means the base shrank on
    its own, and Rule of 40 below 0.40 means growth is not paying for itself. }
  if FScene.NDR >= 1.0 then
      Val2.Font.Color := $0050A050
  else
      Val2.Font.Color := $002020C0;
  if FScene.GRR >= 0.85 then
      Val3.Font.Color := $0050A050
  else
      Val3.Font.Color := $002020C0;
  if FScene.Rule40 >= 0.40 then
      Val4.Font.Color := $0050A050
  else
      Val4.Font.Color := $002020C0;
end;

procedure TSubscriptionDeskForm.UpdateMemo;
begin
  MemoInfo.Lines.BeginUpdate;
  try
    MemoInfo.Lines.Clear;
    MemoInfo.Lines.Add(Format('%s：期初 %s，期末 %s，净增 %s 千。',
      [FScene.ScenarioName, VFmtNum(FScene.Opening, 0),
       VFmtNum(FScene.Closing, 0),
       VFmtNum(FScene.Closing - FScene.Opening, 0)]));
    MemoInfo.Lines.Add('');
    { Every sentence carries its number: the memo is read after the data moved,
      and a hard coded "2.3x" next to a fresh 1.88x would be a lie in the
      corner of the page. }
    MemoInfo.Lines.Add(Format('NDR %s%%，GRR %s%%：',
      [VFmtNum(FScene.NDR * 100, 1), VFmtNum(FScene.GRR * 100, 1)]));
    if FScene.NDR >= 1.0 then
        MemoInfo.Lines.Add('老客户自己没缩，增长全靠新签。')
    else
        MemoInfo.Lines.Add('存量自己在缩，新签在补洞。');
    MemoInfo.Lines.Add('每 100 块存量，一个月漏 '
      + VFmtNum((1 - FScene.GRR) * 100, 0) + ' 块。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('快速比率 %s：每漏 1 块，',
      [VFmtNum(FScene.QuickRatio, 2)]));
    MemoInfo.Lines.Add(Format('花 %s 块买回 1 块增长。',
      [VFmtNum(FScene.QuickRatio, 2)]));
    if FScene.QuickRatio >= 4 then
        MemoInfo.Lines.Add('大于 4 说明买得便宜。')
    else
        MemoInfo.Lines.Add('不到 4，这笔增长买贵了。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('40 法则 %s，门槛 0.40：',
      [VFmtNum(FScene.Rule40, 2)]));
    MemoInfo.Lines.Add('增长和利润率加起来算，');
    if FScene.Rule40 >= 0.40 then
        MemoInfo.Lines.Add('够 40，可以按成长股讲故事。')
    else
        MemoInfo.Lines.Add('不到 40，一条腿软另一条也不硬。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('同期群第 12 个月留存 %s%%，',
      [VFmtNum(FScene.Month12 * 100, 0)]));
    MemoInfo.Lines.Add(Format('平均生命周期 %s 个月：',
      [VFmtNum(FScene.AverageLife, 2)]));
    if FScene.AverageLife < 12 then
      begin
        MemoInfo.Lines.Add('不到一年就换一茬客户，');
        MemoInfo.Lines.Add('获客成本必须当期收回。');
      end
    else
      begin
        MemoInfo.Lines.Add('客户留得住，');
        MemoInfo.Lines.Add('获客成本可以摊到第二年。');
      end;
  finally
    MemoInfo.Lines.EndUpdate;
  end;
  MemoInfo.SelStart := 0;
end;

{ -------------------------------------------------------------------- table }

procedure TSubscriptionDeskForm.FillBook;
var
  I, RowH, GridW, C0, C1, C2, NoteH: Integer;
begin
  { The grid is aligned top, so its height comes from the dfm unless it is
    computed here; and the footnote has to follow it, or the fifth row ends up
    under the card's bottom edge.  When the card is short the footnote is the
    thing that goes, not a row of numbers. }
  NoteH := 0;
  if PanelBook.ClientHeight >= 246 then
      NoteH := 42;
  GridBook.Height := PanelBook.ClientHeight - 70 - NoteH - 4;
  if GridBook.Height < 110 then
      GridBook.Height := 110;
  LblBookNote.Visible := NoteH > 0;
  LblBookNote.Top := GridBook.Top + GridBook.Height + 4;

  GridW := GridBook.ClientWidth - 2;
  C0 := Max(52, Round(GridW * 0.16));
  C1 := Max(54, Round(GridW * 0.15));
  C2 := Max(54, Round(GridW * 0.15));
  { Keep at least 120 pixels for the description column; if the minimums above
    would eat it, give the numbers back proportionally rather than clipping
    every row into an ellipsis. }
  if C0 + C1 + C2 + 120 > GridW then
    begin
      C0 := GridW * 16 div 100;
      C1 := GridW * 15 div 100;
      C2 := GridW * 15 div 100;
    end;
  GridBook.ColWidths[0] := C0;
  GridBook.ColWidths[1] := C1;
  GridBook.ColWidths[2] := C2;
  GridBook.ColWidths[3] := GridW - C0 - C1 - C2;

  LblBH1.Left := 8;
  LblBH2.Left := 8 + GridBook.ColWidths[0];
  LblBH3.Left := 8 + GridBook.ColWidths[0] + GridBook.ColWidths[1];
  LblBH4.Left := 8 + GridBook.ColWidths[0] + GridBook.ColWidths[1]
    + GridBook.ColWidths[2];

  RowH := GridBook.ClientHeight div FScene.DeltaCount;
  if RowH < 22 then
      RowH := 22;
  if RowH > 36 then
      RowH := 36;
  GridBook.RowCount := FScene.DeltaCount;
  GridBook.DefaultRowHeight := RowH;

  for I := 0 to FScene.DeltaCount - 1 do
    begin
      GridBook.Cells[0, I] := FScene.DeltaCaption(I);
      GridBook.Cells[1, I] := VFmtNum(FScene.Delta(I), 0);
      GridBook.Cells[2, I] := VFmtNum(FScene.DeltaShare(I), 1) + '%';
      case I of
        0: GridBook.Cells[3, I] := '起点，账上已有的存量';
        1: GridBook.Cells[3, I] := '新签首单，最贵的增长';
        2: GridBook.Cells[3, I] := '老客户加购，最便宜的';
        3: GridBook.Cells[3, I] := '降套餐，人还在收入掉了';
        4: GridBook.Cells[3, I] := '走了，人和收入都没了';
      end;
    end;
  GridBook.Row := 0;
  GridBook.Col := 0;
  GridBook.Invalidate;

  LblBookNote.Caption := Format(
    '把降级和流失分开看：降级的人还在，续费还能谈；'
    + '流失才是真的没有下个月。本口径降级 %s、流失 %s。',
    [VFmtNum(-FScene.Delta(3), 0), VFmtNum(-FScene.Delta(4), 0)]);
end;

procedure TSubscriptionDeskForm.GridBookDrawCell(Sender: TObject;
  ACol, ARow: Integer; Rect: TRect; State: TGridDrawState);
var
  Txt: TColor;
  S: string;
begin
  GridBook.Canvas.Brush.Color := clWhite;
  GridBook.Canvas.FillRect(Rect);
  S := GridBook.Cells[ACol, ARow];

  if ACol = 0 then
    begin
      Txt := $00202020;
      GridBook.Canvas.Font.Style := [fsBold];
    end
  else if ACol = 3 then
    begin
      Txt := $00686868;
      GridBook.Canvas.Font.Style := [];
    end
  else
    begin
      GridBook.Canvas.Font.Style := [];
      { Green for money coming in, red for money leaving: the sign is already in
        the number, the colour just makes five rows scannable. }
      if (ARow = 3) or (ARow = 4) then
          Txt := $002020C0
      else
          Txt := $0050A050;
    end;
  GridBook.Canvas.Font.Color := Txt;
  InflateRect(Rect, -4, 0);
  DrawText(GridBook.Canvas.Handle, PChar(S), Length(S), Rect,
    DT_LEFT or DT_VCENTER or DT_SINGLELINE or DT_END_ELLIPSIS);
end;

{ ------------------------------------------------------------------ actions }

procedure TSubscriptionDeskForm.BtnResampleClick(Sender: TObject);
begin
  Inc(FSeed, 7919);
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateMemo;
  FillBook;
  RenderAll;
  UpdateStatus(Format('换一个月账本 ／ 期末 %s ／ 净增 %s',
    [VFmtNum(FScene.Closing, 0),
     VFmtNum(FScene.Closing - FScene.Opening, 0)]));
end;

procedure TSubscriptionDeskForm.ComboScopeChange(Sender: TObject);
begin
  FScene.SetScenario(ComboScope.ItemIndex);
  UpdateKpi;
  UpdateMemo;
  FillBook;
  RenderAll;
  UpdateStatus(Format('口径切到 %s', [FScene.ScenarioName]));
end;

function TSubscriptionDeskForm.ExportBridge(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I, J, Saved: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Lines := TStringList.Create;
  try
    { All three months are exported, not only the visible one: the comparison is
      the point, and a reader can rebuild the chart from the file. }
    Lines.Add('scenario,opening,new,expansion,contraction,churn,closing');
    Saved := FScene.ScenarioIndex;
    for I := 0 to FScene.ScenarioCount - 1 do
      begin
        FScene.SetScenario(I);
        Lines.Add(Format('%s,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f',
          [FScene.ScenarioName, FScene.Opening, FScene.Delta(1),
           FScene.Delta(2), -FScene.Delta(3), -FScene.Delta(4),
           FScene.Closing]));
      end;
    FScene.SetScenario(Saved);
    Lines.Add('cohort,month0,month1,month2,month3,month4,month5');
    for I := 0 to FScene.CohortRows - 1 do
      begin
        Lines.Add(FScene.CohortName(I));
        for J := 0 to FScene.CohortColumns - 1 do
            if FScene.HasCohortCell(I, J) then
                Lines[Lines.Count - 1] := Lines[Lines.Count - 1]
                  + Format(',%.3f', [FScene.CohortCell(I, J)])
            else
                Lines[Lines.Count - 1] := Lines[Lines.Count - 1] + ',-';
      end;
    Lines.Add(Format('# ndr=%.4f grr=%.4f quick=%.4f rule40=%.4f magic=%.4f '
      + 'month12=%.4f life=%.4f', [FScene.NDR, FScene.GRR, FScene.QuickRatio,
      FScene.Rule40, FScene.Magic, FScene.Month12, FScene.AverageLife]));
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TSubscriptionDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('mrr_bridge', '.csv');
  if ExportBridge(FileName) then
      UpdateStatus('桥图与同期群已导出 ' + ExtractFileName(FileName))
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TSubscriptionDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 306 ／ SaaS·订阅收入' + sLineBreak + sLineBreak
    + '一个月五个变动：期初 1000、新增 200、扩容 150、降级 50、流失 100，'
    + '期末 1200；NDR 100%、GRR 85%、快速比率 2.33、40 法则 0.20。'
    + sLineBreak + sLineBreak
    + '算法：Z.SaaS.Subscription（MRR 变动桥并校验闭合、NDR/GRR 同分母、'
    + '快速比率、40 法则、魔法数字、同期群留存与平均生命周期面积）。'
    + sLineBreak + sLineBreak
    + '三张图各按自己那块矩形重画；明细是真表格，可选中复制或导出 CSV；'
    + '口径下拉在上月、本月、预算之间切换，所有面板和表格一起动。');
end;

procedure TSubscriptionDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

procedure TSubscriptionDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('MRR %s ／ NDR %s%% ／ 快速比 %s ／ %.0f ms ／ %s',
    [VFmtNum(FScene.Closing, 0), VFmtNum(FScene.NDR * 100, 1),
     VFmtNum(FScene.QuickRatio, 2), FRenderMs, ANote]);
end;

{ --------------------------------------------------------------- self test }

function TSubscriptionDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FBridgeCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FBridgeCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TSubscriptionDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
end;

function TSubscriptionDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TSubscriptionDeskForm.FaultCount: Integer;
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

procedure TSubscriptionDeskForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      FillBook;
      UpdateMemo;
    end;
  RenderAll;
  UpdateStatus('自检');
end;

end.
