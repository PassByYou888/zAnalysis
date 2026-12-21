unit _305_ReserveDeskForm;

{

  Window for demo 305 - non life reserving desk (LCL).

  Ported from S:\Industry_Demo\_305_Insurance_Reserve\_305_ReserveDeskForm.pas.

  A reserving committee sheet: the paid loss triangle as a heat grid, the paid
  plus IBNR stack per accident year, the ratio bars against the 100 percent
  rule, and a per year table that the actuary can copy into the valuation file.

      header / KPI strip (IBNR, ultimate, combined ratio, IBNR share)
      +------------------+---------------------+-------------------+
      | paid triangle    | paid + IBNR stack   | per year table    |
      | (real grid,      | per accident year   | (real grid)       |
      |  cells coloured) +---------------------+-------------------+
      |                  | loss / expense /    | memo              |
      |                  | combined vs 100%    |                   |
      +------------------+---------------------+-------------------+

  Port notes:
    * TGridPanel does not exist in LCL; the four KPI cells are alLeft and are
      equalised by width in LayoutKpiCells, exactly as in demo 304;
    * VCL `AlignWithMargins` + `Margins` became `BorderSpacing`; the two paint
      boxes keep no spacing at all, because the card colour (2562837) is
      VDemoPanel itself, so the 6px margin the .dfm carries is invisible in the
      Delphi build and has nothing to reproduce;
    * the triangle is drawn in OnDrawCell by hand: the VCL grid paints its cell
      with a one pixel light rule between cells, so the port fills the cell
      white and then fills the colour tile inset by one pixel on the right and
      bottom edge.  Doing the rule here instead of trusting the widgetset keeps
      the tile geometry identical on any LCL widget set;
    * two charts, two TLearnCanvas and two bitmaps, each rendered with SetSize /
      Draw* / Flush / RasterToBitmap - the one call VCL helper is not here;
    * the .lfm keeps every caption as '--' and the captions are assigned here,
      so the designer file stays ASCII and cannot be turned into mojibake by a
      converter.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, LCLType, LazUTF8,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _305_ReserveDeskScene;

type
  TReserveDeskForm = class(TForm)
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
    LblTriTitle: TLabel;
    PanelTriHead: TPanel;
    LblTH0: TLabel;
    LblTH1: TLabel;
    LblTH2: TLabel;
    LblTH3: TLabel;
    LblTH4: TLabel;
    LblTH5: TLabel;
    GridTri: TStringGrid;
    LblTriNote: TLabel;
    PanelRight: TPanel;
    LblTableTitle: TLabel;
    PanelDetHead: TPanel;
    LblDH1: TLabel;
    LblDH2: TLabel;
    LblDH3: TLabel;
    LblDH4: TLabel;
    LblDH5: TLabel;
    GridDetail: TStringGrid;
    LblMemoTitle: TLabel;
    MemoInfo: TMemo;
    PanelCenter: TPanel;
    PanelUltimate: TPanel;
    LblUltTitle: TLabel;
    PaintUltimate: TPaintBox;
    PanelRatio: TPanel;
    LblRatioTitle: TLabel;
    PaintRatio: TPaintBox;
    PanelBottom: TPanel;
    BtnResample: TButton;
    LblSensCap: TLabel;
    ComboSens: TComboBox;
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
    procedure PaintUltimatePaint(Sender: TObject);
    procedure PaintRatioPaint(Sender: TObject);
    procedure GridTriDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
    procedure BtnResampleClick(Sender: TObject);
    procedure ComboSensChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TReserveDeskScene;
    FUltCanvas, FRatioCanvas: TLearnCanvas;
    FUltBitmap, FRatioBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    { Set while the initial combo selection is applied, so a programmatic
      selection does not run the change handler before the first full pass. }
    FSilent: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure UpdateMemo;
    procedure FillTriangle;
    procedure FillDetail;
    procedure LayoutBars;
    procedure LayoutKpiCells;
    procedure UpdateStatus(const ANote: string);
    function ExportReserve(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _305_ReserveDeskForm as well, so the instance cannot. }
  DemoForm305: TReserveDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_305_Insurance_Reserve';

procedure TReserveDeskForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoExeDir;
  EvidenceBegin('305 insurance reserve');

  FUltBitmap := Graphics.TBitmap.Create;
  FUltBitmap.PixelFormat := pf24bit;
  FRatioBitmap := Graphics.TBitmap.Create;
  FRatioBitmap.PixelFormat := pf24bit;
  FSeed := 20261205;

  EvidenceNote('stage create.scene.begin');
  FScene := TReserveDeskScene.Create(DemoBoot(DemoFolder));
  FScene.Prepare;
  EvidenceNote(Format('scene ready ibnr=%s combined=%s',
    [DemoNum(FScene.TotalIbnrAdj, 1), DemoNum(FScene.CombinedValue, 6)]));
  SetVDemoChinese(True);

  { Static captions live here, not in the .lfm: the designer file stays ASCII
    and a non-ASCII literal in it is a mojibake trap no converter can catch. }
  Caption := '305 财险准备金台 — 三角 / 最终损失 / 承保结果';
  LblTitle.Caption := '财险准备金台';
  LblSubtitle.Caption := '305 · 保险 · 五个事故年度、一条链梯 · '
    + '已付是事实，IBNR 是估计，准备金是两者之差';
  BtnClose.Caption := '关闭';
  LblTriTitle.Caption := '进展三角（已付赔款，千元）';
  LblTableTitle.Caption := '分年度准备金（千元）';
  LblMemoTitle.Caption := '评估说明';
  LblUltTitle.Caption := '已付 + IBNR = 最终损失';
  LblRatioTitle.Caption := '承保结果对 100% 线';
  BtnResample.Caption := '换一个三角';
  BtnExport.Caption := '导出准备金 CSV';
  BtnAbout.Caption := '关于';
  LblSensCap.Caption := '敏感性';

  LblTH0.Caption := '年度';
  LblTH1.Caption := '第 1 年';
  LblTH2.Caption := '第 2 年';
  LblTH3.Caption := '第 3 年';
  LblTH4.Caption := '第 4 年';
  LblTH5.Caption := '第 5 年';

  ComboSens.Items.Clear;
  ComboSens.Items.Add('基准');
  ComboSens.Items.Add('+5% 恶化');
  ComboSens.Items.Add('-5% 改善');
  { The selection itself is applied in FormShow: a TComboBox that already
    carries an index while its window is being created makes the win32
    widgetset apply it to a half-built list box and fail with an invalid
    handle. }

  EvidenceNote('stage create.captions.done');
  UpdateMemo;
  LayoutKpiCells;
  FRenderMs := 0;
end;

procedure TReserveDeskForm.FormDestroy(Sender: TObject);
begin
  FUltCanvas.Free;
  FRatioCanvas.Free;
  FUltBitmap.Free;
  FRatioBitmap.Free;
  FScene.Free;
end;

procedure TReserveDeskForm.FormClose(Sender: TObject; var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TReserveDeskForm.FormShow(Sender: TObject);
begin
  { Rows are filled once the window exists, so the first paint already shows
    real numbers and a resample only touches live controls. }
  EvidenceNote('stage show.begin');
  if FSilent or (ComboSens.ItemIndex < 0) then
    begin
      FSilent := True;
      try
        if ComboSens.ItemIndex < 0 then
            ComboSens.ItemIndex := 0;
      finally
        FSilent := False;
      end;
    end;
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      FillTriangle;
      FillDetail;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
  EvidenceNote('stage show.render.done');
end;

procedure TReserveDeskForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TReserveDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  LayoutKpiCells;
  LayoutBars;
  RenderAll;
  FillTriangle;
  FillDetail;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TReserveDeskForm.LayoutKpiCells;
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

procedure TReserveDeskForm.LayoutBars;
var
  UltH: Integer;
begin
  { The ratio card keeps a floor: a short window gives height back to the stack
    instead of squeezing three bars until their labels collide. }
  UltH := PanelCenter.ClientHeight - 236;
  if UltH < 270 then
      UltH := 270;
  if UltH > 340 then
      UltH := 340;
  if PanelUltimate.Height <> UltH then
      PanelUltimate.Height := UltH;
end;

procedure TReserveDeskForm.RenderAll;
var
  Ms: QWord;
begin
  LayoutBars;
  Ms := GetTickCount64;
  { Two cards, two sizes, so two canvases and two bitmaps; each one is rendered
    at exactly the size its paint box handed over. }
  if (PaintUltimate.ClientWidth >= 120) and (PaintUltimate.ClientHeight >= 80)
  then
    begin
      if FUltCanvas = nil then
        begin
          FUltCanvas := NewLearnCanvas;
          FUltCanvas.NativeText := True;
          FUltCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FUltCanvas.SetSize(PaintUltimate.ClientWidth, PaintUltimate.ClientHeight,
        VDemoPanel);
      FScene.DrawUltimate(FUltCanvas, 0, 0, PaintUltimate.ClientWidth,
        PaintUltimate.ClientHeight);
      FUltCanvas.Flush;
      RasterToBitmap(FUltCanvas, FUltBitmap);
      PaintUltimate.Invalidate;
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
      FScene.DrawRatio(FRatioCanvas, 0, 0, PaintRatio.ClientWidth,
        PaintRatio.ClientHeight);
      FRatioCanvas.Flush;
      RasterToBitmap(FRatioCanvas, FRatioBitmap);
      PaintRatio.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render ultimate %dx%d ratio %dx%d card=%d %.0f ms',
    [PaintUltimate.ClientWidth, PaintUltimate.ClientHeight,
     PaintRatio.ClientWidth, PaintRatio.ClientHeight, PanelUltimate.Height,
     FRenderMs]));
end;

procedure TReserveDeskForm.PaintUltimatePaint(Sender: TObject);
begin
  if (FUltBitmap <> nil) and (FUltBitmap.Width > 0) then
      PaintUltimate.Canvas.Draw(0, 0, FUltBitmap)
  else
    begin
      PaintUltimate.Canvas.Brush.Color := VDemoPanel;
      PaintUltimate.Canvas.FillRect(PaintUltimate.ClientRect);
    end;
end;

procedure TReserveDeskForm.PaintRatioPaint(Sender: TObject);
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

procedure TReserveDeskForm.UpdateKpi;
begin
  Cap1.Caption := 'IBNR 准备金';
  Val1.Caption := VFmtNum(FScene.TotalIbnrAdj, 0);
  Det1.Caption := Format('已付 %s ／ %s',
    [VFmtNum(FScene.TotalPaid, 0), FScene.SensitivityName]);

  Cap2.Caption := '最终损失';
  Val2.Caption := VFmtNum(FScene.TotalUltimateAdj, 0);
  Det2.Caption := Format('已付 %s ／ 待估 %s',
    [VFmtNum(FScene.TotalPaid, 0), VFmtNum(FScene.TotalIbnrAdj, 0)]);

  Cap3.Caption := '综合成本率';
  Val3.Caption := VFmtNum(FScene.CombinedValue * 100, 1) + '%';
  Det3.Caption := Format('赔付 %s%% ＋ 费用 %s%%',
    [VFmtNum(FScene.LossRatioValue * 100, 1),
     VFmtNum(FScene.ExpenseRatioValue * 100, 1)]);

  Cap4.Caption := 'IBNR 占比';
  Val4.Caption := VFmtNum(FScene.IbnrShare, 1) + '%';
  Det4.Caption := '最终损失中仍为估计值';

  { Colour is a verdict, not decoration: above 100 percent the book is paying
    out more than it takes in. }
  if FScene.CombinedValue < 1.0 then
      Val3.Font.Color := $0050A050
  else
      Val3.Font.Color := $002020C0;
  if FScene.Sensitivity > 0 then
      Val1.Font.Color := $002020C0
  else if FScene.Sensitivity < 0 then
      Val1.Font.Color := $0050A050
  else
      Val1.Font.Color := 2105376;
end;

procedure TReserveDeskForm.UpdateMemo;
begin
  MemoInfo.Lines.BeginUpdate;
  try
    MemoInfo.Lines.Clear;
    MemoInfo.Lines.Add(Format('%d 个事故年度，已付 %s 千，',
      [FScene.YearCount, VFmtNum(FScene.TotalPaid, 0)]));
    MemoInfo.Lines.Add(Format('最终 %s 千，IBNR %s 千（%s）',
      [VFmtNum(FScene.TotalUltimateAdj, 0),
       VFmtNum(FScene.TotalIbnrAdj, 0), FScene.SensitivityName]));
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('链梯因子 %s / %s / %s / %s，',
      [VFmtNum(FScene.Factor(0), 3), VFmtNum(FScene.Factor(1), 3),
       VFmtNum(FScene.Factor(2), 3), VFmtNum(FScene.Factor(3), 3)]));
    MemoInfo.Lines.Add('按量加权，不是把每年的比率简单平均，');
    MemoInfo.Lines.Add('否则小年度会把因子拖偏。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('最老年度 2019 的 IBNR 是 %s，',
      [VFmtNum(FScene.Ibnr(0), 0)]));
    MemoInfo.Lines.Add(Format('最新年度 2023 是 %s：',
      [VFmtNum(FScene.Ibnr(FScene.YearCount - 1), 0)]));
    MemoInfo.Lines.Add('越新的年度，格子里空得越多，准备金越重。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('综合成本率 %s%%：赔付 %s%% 加费用 %s%%。',
      [VFmtNum(FScene.CombinedValue * 100, 1),
       VFmtNum(FScene.LossRatioValue * 100, 1),
       VFmtNum(FScene.ExpenseRatioValue * 100, 1)]));
    MemoInfo.Lines.Add('只看赔付率会以为还有余量，费用一加就没了。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add('敏感性只动 IBNR，已付不动：');
    MemoInfo.Lines.Add('估计值可以谈，事实不能谈。');
  finally
    MemoInfo.Lines.EndUpdate;
  end;
  MemoInfo.SelStart := 0;
end;

{ -------------------------------------------------------------------- grids }

procedure TReserveDeskForm.FillTriangle;
var
  I, J, GridW, C0, CW, RowH, Pad: Integer;
begin
  GridW := GridTri.ClientWidth - 2;
  C0 := Integer(Round(GridW * 0.22));
  CW := (GridW - C0) div 5;
  GridTri.ColWidths[0] := C0;
  for J := 1 to 5 do
    begin
      if J < 5 then
          GridTri.ColWidths[J] := CW
      else
          GridTri.ColWidths[J] := GridW - C0 - CW * 4;
    end;

  { Header labels follow the widths the grid actually took, not the ones asked
    for: a grid inside an aligned card adjusts them and the rules would drift. }
  LblTH0.Left := 8;
  Pad := GridTri.ColWidths[0];
  LblTH1.Left := Pad + 6;
  Pad := Pad + GridTri.ColWidths[1];
  LblTH2.Left := Pad + 6;
  Pad := Pad + GridTri.ColWidths[2];
  LblTH3.Left := Pad + 6;
  Pad := Pad + GridTri.ColWidths[3];
  LblTH4.Left := Pad + 6;
  Pad := Pad + GridTri.ColWidths[4];
  LblTH5.Left := Pad + 6;

  RowH := GridTri.ClientHeight div FScene.YearCount;
  if RowH < 40 then
      RowH := 40;
  GridTri.RowCount := FScene.YearCount;
  GridTri.DefaultRowHeight := RowH;

  for I := 0 to FScene.YearCount - 1 do
    begin
      GridTri.Cells[0, I] := FScene.YearName(I);
      for J := 1 to 5 do
          if FScene.HasCell(I, J - 1) then
              GridTri.Cells[J, I] := VFmtNum(FScene.TriangleValue(I, J - 1), 0)
          else
              GridTri.Cells[J, I] := '-';
    end;
  GridTri.Row := 0;
  GridTri.Col := 0;
  GridTri.Invalidate;

  LblTriNote.Caption := Format(
    '格子的颜色按全表同一刻度（最深的 %s 千），'
    + '所以一行和一行的颜色可以直接比。空格就是未来：准备金长在那里。',
    [VFmtNum(FScene.MaxCellValue, 0)]);
end;

procedure TReserveDeskForm.GridTriDrawCell(Sender: TObject; ACol, ARow: Integer;
  Rect: TRect; State: TGridDrawState);
var
  V, R: Double;
  Col, Txt: TColor;
  TileR: TRect;
  C: TCanvas;
  S: string;
  TW, TH: Integer;
begin
  C := GridTri.Canvas;
  C.Brush.Style := bsSolid;

  { The cell is painted white first, then the tile is filled one pixel short of
    the right and bottom edge: those two pixels are the light rule the VCL grid
    drew between cells, and drawing it here keeps the tile geometry the same
    whatever the widget set would have done. }
  C.Brush.Color := clWhite;
  C.FillRect(Rect);
  TileR := Rect;
  Dec(TileR.Right);
  Dec(TileR.Bottom);

  S := GridTri.Cells[ACol, ARow];

  if (ACol = 0) or not FScene.HasCell(ARow, ACol - 1) then
    begin
      if ACol = 0 then
          Txt := $00505050
      else
          Txt := $00B0B0B0;
      C.Font.Color := Txt;
      C.Font.Style := [];
      TH := C.TextHeight(S);
      if S <> '' then
          C.TextOut(TileR.Left, TileR.Top + (TileR.Bottom - TileR.Top - TH) div 2, S);
      Exit;
    end;

  { One ramp for the whole grid: a cell colour has to be comparable with a cell
    three rows down, so the scale is global, not per row.  A single hue getting
    darker is a heat map; four unrelated hues would be a legend nobody reads. }
  V := FScene.TriangleValue(ARow, ACol - 1);
  R := V / FScene.MaxCellValue;
  if R > 0.75 then
    begin
      Col := $00803818;
      Txt := clWhite;
    end
  else if R > 0.5 then
    begin
      Col := $00C07840;
      Txt := clWhite;
    end
  else if R > 0.25 then
    begin
      Col := $00E8B888;
      Txt := $00202020;
    end
  else
    begin
      Col := $00F4DCC0;
      Txt := $00202020;
    end;
  C.Brush.Color := Col;
  C.FillRect(TileR);

  C.Font.Color := Txt;
  C.Font.Style := [fsBold];
  TW := C.TextWidth(S);
  TH := C.TextHeight(S);
  C.TextOut(TileR.Left + (TileR.Right - TileR.Left - TW) div 2,
    TileR.Top + (TileR.Bottom - TileR.Top - TH) div 2, S);
end;

procedure TReserveDeskForm.FillDetail;
var
  I, RowH, GridW, C0, C1, C2, C3, Pad: Integer;
  Share: Double;
begin
  { Header is its own strip of labels, not a frozen grid row: a frozen row on a
    grid that is resized inside an aligned card repaints its band twice and
    reads as a duplicated header. }
  LblDH1.Caption := '年度';
  LblDH2.Caption := '已付';
  LblDH3.Caption := 'IBNR';
  LblDH4.Caption := '最终';
  LblDH5.Caption := '占最终';

  GridW := GridDetail.ClientWidth - 4;
  C0 := Integer(Round(GridW * 0.22));
  C1 := Integer(Round(GridW * 0.20));
  C2 := Integer(Round(GridW * 0.20));
  C3 := Integer(Round(GridW * 0.20));
  GridDetail.ColWidths[0] := C0;
  GridDetail.ColWidths[1] := C1;
  GridDetail.ColWidths[2] := C2;
  GridDetail.ColWidths[3] := C3;
  GridDetail.ColWidths[4] := GridW - C0 - C1 - C2 - C3;

  { Keep the header labels on the same vertical rules as the columns: the grid
    may adjust the widths it is given, so read them back instead of trusting
    the numbers computed above. }
  Pad := 8;
  LblDH1.Left := Pad;
  Pad := Pad + GridDetail.ColWidths[0];
  LblDH2.Left := Pad;
  Pad := Pad + GridDetail.ColWidths[1];
  LblDH3.Left := Pad;
  Pad := Pad + GridDetail.ColWidths[2];
  LblDH4.Left := Pad;
  Pad := Pad + GridDetail.ColWidths[3];
  LblDH5.Left := Pad;

  RowH := GridDetail.ClientHeight div FScene.YearCount;
  if RowH < 26 then
      RowH := 26;
  if RowH > 44 then
      RowH := 44;
  GridDetail.RowCount := FScene.YearCount;
  GridDetail.DefaultRowHeight := RowH;
  GridDetail.TopRow := 0;

  for I := 0 to FScene.YearCount - 1 do
    begin
      if FScene.TotalUltimateAdj > 0 then
          Share := FScene.AdjUltimate(I) / FScene.TotalUltimateAdj * 100
      else
          Share := 0;
      GridDetail.Cells[0, I] := FScene.YearName(I);
      GridDetail.Cells[1, I] := VFmtNum(FScene.LatestPaid(I), 0);
      GridDetail.Cells[2, I] := VFmtNum(FScene.AdjIbnr(I), 0);
      GridDetail.Cells[3, I] := VFmtNum(FScene.AdjUltimate(I), 0);
      GridDetail.Cells[4, I] := VFmtNum(Share, 1) + '%';
    end;
  GridDetail.Row := 0;
  GridDetail.Col := 0;
  GridDetail.Invalidate;
end;

{ ------------------------------------------------------------------ actions }

procedure TReserveDeskForm.BtnResampleClick(Sender: TObject);
begin
  Inc(FSeed, 7919);
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateMemo;
  FillTriangle;
  FillDetail;
  RenderAll;
  UpdateStatus(Format('换一个三角 ／ IBNR %s ／ 已付 %s',
    [VFmtNum(FScene.TotalIbnrAdj, 0), VFmtNum(FScene.TotalPaid, 0)]));
  EvidenceNote(Format('resample seed=%d ibnr=%s paid=%s',
    [FSeed, DemoNum(FScene.TotalIbnrAdj, 3), DemoNum(FScene.TotalPaid, 3)]));
end;

procedure TReserveDeskForm.ComboSensChange(Sender: TObject);
var
  V: Double;
begin
  if FSilent then
      Exit;
  case ComboSens.ItemIndex of
    1: V := 0.05;
    2: V := -0.05;
  else
    V := 0;
  end;
  FScene.SetSensitivity(V);
  UpdateKpi;
  UpdateMemo;
  FillDetail;
  RenderAll;
  UpdateStatus(Format('敏感性 %s', [FScene.SensitivityName]));
  EvidenceNote(Format('sensitivity index=%d name=%s ibnr=%s',
    [ComboSens.ItemIndex, FScene.SensitivityName,
     DemoNum(FScene.TotalIbnrAdj, 3)]));
end;

function TReserveDeskForm.ExportReserve(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
  I, J: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('year,period,paid_cumulative,factor');
    for I := 0 to FScene.YearCount - 1 do
      for J := 0 to FScene.PeriodCount - 1 do
          if FScene.HasCell(I, J) then
              Lines.Add(Format('%s,%d,%.2f,%.6f',
                [FScene.YearName(I), J + 1, FScene.TriangleValue(I, J),
                 FScene.Factor(J)]));
    Lines.Add('year,paid,ibnr,ultimate,share');
    for I := 0 to FScene.YearCount - 1 do
      begin
        if FScene.TotalUltimateAdj > 0 then
            Lines.Add(Format('%s,%.2f,%.2f,%.2f,%.6f',
              [FScene.YearName(I), FScene.LatestPaid(I), FScene.AdjIbnr(I),
               FScene.AdjUltimate(I),
               FScene.AdjUltimate(I) / FScene.TotalUltimateAdj]))
        else
            Lines.Add(Format('%s,%.2f,%.2f,%.2f,0', [FScene.YearName(I),
              FScene.LatestPaid(I), FScene.AdjIbnr(I), FScene.AdjUltimate(I)]));
      end;
    Lines.Add(Format('# ibnr=%.3f ibnr_base=%.3f ultimate=%.3f paid=%.3f '
      + 'sens=%.3f combined=%.6f renewal=%.6f',
      [FScene.TotalIbnrAdj, FScene.TotalIbnrBase, FScene.TotalUltimateAdj,
       FScene.TotalPaid, FScene.Sensitivity, FScene.CombinedValue,
       FScene.RenewalValue]));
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

procedure TReserveDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('reserve_by_year', '.csv');
  if ExportReserve(FileName) then
    begin
      UpdateStatus('准备金明细已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TReserveDeskForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 305 ／ 保险·财险准备金' + sLineBreak + sLineBreak
    + '五个事故年度的累计已付赔款三角，链梯因子 845/565、707/605、475/445、'
    + '232/225，2023 年 IBNR 最大、2019 年为零。' + sLineBreak
    + '算法：Z.Insurance.Actuarial（按量加权的链梯因子、分年度最终损失与 IBNR、'
    + '赔付/费用/综合成本率、指数分布下免赔额期望损失、续保率）。'
    + sLineBreak + sLineBreak
    + '两张图按当前矩形重画；三角是真表格并按全表刻度着色；'
    + '敏感性只动 IBNR，已付不动；分年度表可选中复制或导出 CSV。');
  EvidenceNote('about shown');
end;

procedure TReserveDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

procedure TReserveDeskForm.UpdateStatus(const ANote: string);
var
  Msg: string;
begin
  Msg := Format('IBNR %s ／ 最终 %s ／ 综合 %s%% ／ %.0f ms ／ %s',
    [VFmtNum(FScene.TotalIbnrAdj, 0), VFmtNum(FScene.TotalUltimateAdj, 0),
     VFmtNum(FScene.CombinedValue * 100, 1), FRenderMs, ANote]);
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

procedure TReserveDeskForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      FillTriangle;
      FillDetail;
      UpdateMemo;
    end;
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TReserveDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FUltCanvas = nil then
      Exit;
  FUltCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok='
    + BoolToStr(Result, True));
end;

function TReserveDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TReserveDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TReserveDeskForm.FaultCount: Integer;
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
