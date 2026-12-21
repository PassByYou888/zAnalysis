unit _306_SubscriptionDeskForm;

{

  Window for demo 306 - recurring revenue desk (LCL).

  Ported from S:\Industry_Demo\_306_SaaS_Subscription\_306_SubscriptionDeskForm.pas.

  A revenue page a SaaS head of revenue opens on Monday: this month's MRR
  bridge, the cohort ladder behind the retention claim, the four investor
  ratios against their thresholds, and the movement rows the bridge was built
  from.

      header / KPI strip (closing MRR hero, NDR, GRR, Rule of 40)
      +------------------+----------------------+----------------+
      | cohort ladder    | MRR waterfall (hero) | investor memo  |
      | (painted)        | (painted)            |                |
      +------------------+----------------------+                |
      | investor ratios  | movement table       |                |
      | (painted)        | (real grid)          |                |
      +------------------+----------------------+----------------+

  Port notes:
    * TGridPanel does not exist in LCL.  The four KPI cells are alLeft and are
      sized by LayoutKpiCells with the same 34/22/22/22 split the .dfm declares,
      so the hero number keeps a third of the strip;
    * VCL AlignWithMargins + Margins became BorderSpacing; the dark cards keep
      no spacing at all because the .dfm card colour (2562837) is VDemoPanel
      itself, so the gutters it declares are invisible in the Delphi build;
    * three charts, three TLearnCanvas and three bitmaps, each rendered at
      exactly the size its paint box hands over;
    * the movement table is a real TStringGrid with FixedRows/FixedCols at 0 and
      its header drawn as labels above the grid - a frozen row inside an
      aligned card repaints twice and reads as a duplicated header;
    * every caption is '--' in the .lfm and assigned here, so the designer file
      stays ASCII and cannot be turned into mojibake by a converter.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, LCLType, LazUTF8,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _306_SubscriptionDeskScene;

type
  TSubscriptionDeskForm = class(TForm)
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
    PanelCohort: TPanel;
    LblCohortTitle: TLabel;
    PaintCohort: TPaintBox;
    PanelRatio: TPanel;
    LblRatioTitle: TLabel;
    PaintRatio: TPaintBox;
    PanelCenter: TPanel;
    PanelBook: TPanel;
    LblBookTitle: TLabel;
    LblBH1: TLabel;
    LblBH2: TLabel;
    LblBH3: TLabel;
    LblBH4: TLabel;
    GridBook: TStringGrid;
    LblBookNote: TLabel;
    PanelBridge: TPanel;
    LblBridgeTitle: TLabel;
    PaintBridge: TPaintBox;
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
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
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
    FBridgeBitmap, FCohortBitmap, FRatioBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    { Set while the initial combo selection is applied, so a programmatic
      selection does not run the change handler before the first full pass. }
    FSilent: Boolean;
    FRenderMs: Double;
    procedure RenderAll;
    procedure RenderBridge;
    procedure UpdateKpi;
    procedure UpdateMemo;
    procedure FillBook;
    procedure LayoutCards;
    procedure LayoutKpiCells;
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
  { The unit is called _306_SubscriptionDeskForm as well, so the instance
    cannot. }
  DemoForm306: TSubscriptionDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_306_SaaS_Subscription';

procedure TSubscriptionDeskForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('306 saas subscription');

  FBridgeBitmap := Graphics.TBitmap.Create;
  FBridgeBitmap.PixelFormat := pf24bit;
  FCohortBitmap := Graphics.TBitmap.Create;
  FCohortBitmap.PixelFormat := pf24bit;
  FRatioBitmap := Graphics.TBitmap.Create;
  FRatioBitmap.PixelFormat := pf24bit;
  FSeed := 20261206;

  EvidenceNote('stage create.scene.begin');
  FScene := TSubscriptionDeskScene.Create(DemoBoot(DemoFolder));
  FScene.Prepare;
  EvidenceNote(Format('scene ready closing=%s ndr=%s grr=%s',
    [DemoNum(FScene.Closing, 2), DemoNum(FScene.NDR, 6),
     DemoNum(FScene.GRR, 6)]));
  SetVDemoChinese(True);

  { Static captions live here, not in the .lfm: the designer file stays ASCII
    and a non ASCII literal in it is a mojibake trap no converter catches. }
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
  { The selection itself is applied in FormShow: a TComboBox that already
    carries an index while its window is being created makes the win32
    widgetset apply it to a half-built list box and fail with an invalid
    handle. }

  EvidenceNote('stage create.captions.done');
  UpdateMemo;
  LayoutKpiCells;
  FRenderMs := 0;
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

procedure TSubscriptionDeskForm.FormClose(Sender: TObject;
  var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TSubscriptionDeskForm.FormShow(Sender: TObject);
begin
  { Controls are filled once the window exists, so the first paint already
    shows real numbers and a resample only touches live controls. }
  EvidenceNote('stage show.begin');
  if FSilent or (ComboScope.ItemIndex < 0) then
    begin
      FSilent := True;
      try
        if ComboScope.ItemIndex < 0 then
            ComboScope.ItemIndex := 0;
      finally
        FSilent := False;
      end;
    end;
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      FillBook;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
  EvidenceNote('stage show.render.done');
end;

procedure TSubscriptionDeskForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TSubscriptionDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  LayoutKpiCells;
  LayoutCards;
  RenderAll;
  FillBook;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TSubscriptionDeskForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  I, Wide, S1, S2: Integer;
begin
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  { LCL has no Margins: the 4px gutter of the .dfm is BorderSpacing, which the
    widgetset adds around an aligned control, so the width handed to a cell is
    the slot minus both gutters.  The strip is deliberately unequal - the
    closing MRR is the number everyone reads first - hence the 34/22/22/22
    split rather than four equal slots.  The slots are computed over the strip
    minus its own 4px padding on both sides (the .dfm puts GridKpi at Left=4
    with Width = parent - 8), because the VCL TGridPanel divided that inner
    width and using the outer one shifted every later card about ten pixels
    right. }
  Wide := PanelKpi.ClientWidth - 8;
  S1 := Wide * 34 div 100;
  S2 := Wide * 22 div 100;
  Cells[0].Width := S1 - 8;
  for I := 1 to 2 do
      Cells[I].Width := S2 - 8;
  Cells[3].Width := Wide - S1 - 2 * S2 - 8;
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
  Ms: QWord;
begin
  { The waterfall is the hero card and the only chart the preview captures, so
    it is rendered on its own as well as from RenderAll. }
  if (PaintBridge.ClientWidth < 120) or (PaintBridge.ClientHeight < 80) then
      Exit;
  if FBridgeCanvas = nil then
    begin
      FBridgeCanvas := NewLearnCanvas;
      FBridgeCanvas.NativeText := True;
      FBridgeCanvas.FontFace := 'Microsoft YaHei UI';
    end;
  Ms := GetTickCount64;
  FBridgeCanvas.SetSize(PaintBridge.ClientWidth, PaintBridge.ClientHeight,
    VDemoPanel);
  FScene.DrawBridge(FBridgeCanvas, 0, 0, PaintBridge.ClientWidth,
    PaintBridge.ClientHeight);
  FBridgeCanvas.Flush;
  RasterToBitmap(FBridgeCanvas, FBridgeBitmap);
  PaintBridge.Invalidate;
  FRenderMs := GetTickCount64 - Ms;
end;

procedure TSubscriptionDeskForm.RenderAll;
var
  Ms: QWord;
begin
  LayoutCards;
  Ms := GetTickCount64;
  { Three cards, three sizes, three canvases: each one is rendered at exactly
    the size its paint box handed over, so a resized window never shows a
    stretched bitmap. }
  if (PaintBridge.ClientWidth >= 120) and (PaintBridge.ClientHeight >= 80) then
    begin
      if FBridgeCanvas = nil then
        begin
          FBridgeCanvas := NewLearnCanvas;
          FBridgeCanvas.NativeText := True;
          FBridgeCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FBridgeCanvas.SetSize(PaintBridge.ClientWidth, PaintBridge.ClientHeight,
        VDemoPanel);
      FScene.DrawBridge(FBridgeCanvas, 0, 0, PaintBridge.ClientWidth,
        PaintBridge.ClientHeight);
      FBridgeCanvas.Flush;
      RasterToBitmap(FBridgeCanvas, FBridgeBitmap);
      PaintBridge.Invalidate;
    end;

  if (PaintCohort.ClientWidth >= 120) and (PaintCohort.ClientHeight >= 80) then
    begin
      if FCohortCanvas = nil then
        begin
          FCohortCanvas := NewLearnCanvas;
          FCohortCanvas.NativeText := True;
          FCohortCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FCohortCanvas.SetSize(PaintCohort.ClientWidth, PaintCohort.ClientHeight,
        VDemoPanel);
      FScene.DrawCohort(FCohortCanvas, 0, 0, PaintCohort.ClientWidth,
        PaintCohort.ClientHeight);
      FCohortCanvas.Flush;
      RasterToBitmap(FCohortCanvas, FCohortBitmap);
      PaintCohort.Invalidate;
    end;

  if (PaintRatio.ClientWidth >= 120) and (PaintRatio.ClientHeight >= 80) then
    begin
      if FRatioCanvas = nil then
        begin
          FRatioCanvas := NewLearnCanvas;
          FRatioCanvas.NativeText := True;
          FRatioCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FRatioCanvas.SetSize(PaintRatio.ClientWidth, PaintRatio.ClientHeight,
        VDemoPanel);
      FScene.DrawRatios(FRatioCanvas, 0, 0, PaintRatio.ClientWidth,
        PaintRatio.ClientHeight);
      FRatioCanvas.Flush;
      RasterToBitmap(FRatioCanvas, FRatioBitmap);
      PaintRatio.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render bridge %dx%d cohort %dx%d ratio %dx%d book=%d %.0f ms',
    [PaintBridge.ClientWidth, PaintBridge.ClientHeight,
     PaintCohort.ClientWidth, PaintCohort.ClientHeight,
     PaintRatio.ClientWidth, PaintRatio.ClientHeight, PanelBook.Height,
     FRenderMs]));
end;

procedure TSubscriptionDeskForm.PaintBridgePaint(Sender: TObject);
begin
  { A paint box laid out after the last render would show a bitmap of the wrong
    size, or nothing at all: re-render instead of blitting stale pixels. }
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
      and a hard coded "2.3x" next to a fresh 1.88x would be a lie in the corner
      of the page. }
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
  { The grid is aligned top, so its height comes from here and not from the
    .lfm; and the footnote has to follow it, or the fifth row ends up under the
    card's bottom edge.  When the card is short the footnote is the thing that
    goes, not a row of numbers. }
  NoteH := 0;
  if PanelBook.ClientHeight >= 246 then
      NoteH := 42;
  GridBook.Height := PanelBook.ClientHeight - 70 - NoteH - 4;
  if GridBook.Height < 110 then
      GridBook.Height := 110;
  LblBookNote.Visible := NoteH > 0;
  LblBookNote.Top := GridBook.Top + GridBook.Height + 4;

  { The card may have been resized in this very pass, and an aligned child is
    only re-laid-out on the next alignment cycle: the grid would still report
    the width of the previous window and every column would be computed too
    wide, which pushes the description column past the card edge (seen at
    1180x760, grid reported 570 inside a 408 wide card).  Assign the width the
    alignment will produce anyway, then measure. }
  GridBook.Width := PanelBook.ClientWidth - 22;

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

  { Header labels follow the widths the grid actually took, not the ones asked
    for: a grid inside an aligned card adjusts them and the rules would drift. }
  LblBH1.Left := 8;
  LblBH2.Left := 8 + GridBook.ColWidths[0];
  LblBH3.Left := 8 + GridBook.ColWidths[0] + GridBook.ColWidths[1];
  LblBH4.Left := 8 + GridBook.ColWidths[0] + GridBook.ColWidths[1]
    + GridBook.ColWidths[2];

  { Round, not div: the VCL build divided its MasksClientHeight (152) by five
    and got 30 px rows; here ClientHeight is the same 152 minus the grid's own
    4px border, and a plain div would give 29 and pull every row one pixel up. }
  RowH := Round(GridBook.ClientHeight / FScene.DeltaCount);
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

  EvidenceNote(Format('book panel=%dx%d grid=%dx%d cols=%d,%d,%d,%d rowh=%d rows=%d',
    [PanelBook.ClientWidth, PanelBook.ClientHeight,
     GridBook.ClientWidth, GridBook.ClientHeight,
     GridBook.ColWidths[0], GridBook.ColWidths[1], GridBook.ColWidths[2],
     GridBook.ColWidths[3], GridBook.DefaultRowHeight, GridBook.RowCount]));
end;

procedure TSubscriptionDeskForm.GridBookDrawCell(Sender: TObject;
  ACol, ARow: Integer; Rect: TRect; State: TGridDrawState);
var
  Txt: TColor;
  S: string;
  C: TCanvas;
  Avail, TW, TH: Integer;
begin
  C := GridBook.Canvas;
  C.Brush.Style := bsSolid;
  C.Brush.Color := clWhite;
  C.FillRect(Rect);
  S := GridBook.Cells[ACol, ARow];

  if ACol = 0 then
    begin
      Txt := $00202020;
      C.Font.Style := [fsBold];
    end
  else if ACol = 3 then
    begin
      Txt := $00686868;
      C.Font.Style := [];
    end
  else
    begin
      C.Font.Style := [];
      { Green for money coming in, red for money leaving: the sign is already in
        the number, the colour just makes five rows scannable. }
      if (ARow = 3) or (ARow = 4) then
          Txt := $002020C0
      else
          Txt := $0050A050;
    end;
  C.Font.Color := Txt;

  { Text is placed by hand and elided by hand: the VCL build asked DrawTextW for
    DT_END_ELLIPSIS, but that entry point takes utf-16 and this string is utf-8,
    and the LCL TextRect flags live in a unit this project does not otherwise
    need.  Deleting whole code points keeps the tail from splitting a glyph. }
  Avail := Rect.Right - Rect.Left - 8;
  if (Avail > 12) and (C.TextWidth(S) > Avail) then
    begin
      while (Utf8Length(S) > 0) and (C.TextWidth(S + '...') > Avail) do
          Utf8Delete(S, Utf8Length(S), 1);
      S := S + '...';
    end;
  TW := C.TextWidth(S);
  TH := C.TextHeight(S);
  C.TextOut(Rect.Left + 4, Rect.Top + (Rect.Bottom - Rect.Top - TH) div 2, S);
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
  EvidenceNote(Format('resample seed=%d closing=%s ndr=%s',
    [FSeed, DemoNum(FScene.Closing, 3), DemoNum(FScene.NDR, 6)]));
end;

procedure TSubscriptionDeskForm.ComboScopeChange(Sender: TObject);
begin
  if FSilent then
      Exit;
  FScene.SetScenario(ComboScope.ItemIndex);
  UpdateKpi;
  UpdateMemo;
  FillBook;
  RenderAll;
  UpdateStatus(Format('口径切到 %s', [FScene.ScenarioName]));
  EvidenceNote(Format('scenario index=%d name=%s closing=%s',
    [ComboScope.ItemIndex, FScene.ScenarioName, DemoNum(FScene.Closing, 3)]));
end;

function TSubscriptionDeskForm.ExportBridge(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
  I, J, Saved: Integer;
begin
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
    { The file is written as utf-8 with a bom by hand: fpc's TStrings.SaveToFile
      takes no encoding parameter.  Encode once into a variable - calling
      UTF8Encode twice in one statement writes the length of one buffer from
      another. }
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

procedure TSubscriptionDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('mrr_bridge', '.csv');
  if ExportBridge(FileName) then
    begin
      UpdateStatus('桥图与同期群已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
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
  EvidenceNote('about shown');
end;

procedure TSubscriptionDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

procedure TSubscriptionDeskForm.UpdateStatus(const ANote: string);
var
  Msg: string;
begin
  Msg := Format('MRR %s ／ NDR %s%% ／ 快速比 %s ／ %.0f ms ／ %s',
    [VFmtNum(FScene.Closing, 0), VFmtNum(FScene.NDR * 100, 1),
     VFmtNum(FScene.QuickRatio, 2), FRenderMs, ANote]);
  { LCL registers EllipsisPosition as a VCL compatibility property and then
    ignores it, so an over long status would be cut in the middle of a glyph.
    Eliding here keeps the VCL look (the tail becomes '...') and, because the
    cut runs through utf-8 bytes, deletes whole code points only. }
  Canvas.Font.Assign(LblStatus.Font);
  if Canvas.TextWidth(Msg) > LblStatus.ClientWidth - 2 then
    begin
      while (Utf8Length(Msg) > 0)
        and (Canvas.TextWidth(Msg + '...') > LblStatus.ClientWidth - 2) do
          Utf8Delete(Msg, Utf8Length(Msg), 1);
      Msg := Msg + '...';
    end;
  LblStatus.Caption := Msg;
end;

{ --------------------------------------------------------------- self test }

procedure TSubscriptionDeskForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      FillBook;
      UpdateMemo;
    end;
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TSubscriptionDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FBridgeCanvas = nil then
      Exit;
  FBridgeCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok='
    + BoolToStr(Result, True));
end;

function TSubscriptionDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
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
