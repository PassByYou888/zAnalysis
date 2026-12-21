unit _303_OeePlantForm;

{

  Window for demo 303 - OEE and plant economics (LCL).

  Ported from S:\Industry_Demo\_303_Ops_OEEPlant\_303_OeePlantForm.pas.

  A shift handover sheet: what the shift was planned for, what it produced, and
  the three losses that explain the difference; then the two questions a plant
  manager gets asked next - can the line hold takt, and how much inventory does
  a changeover buy us.

      header / KPI strip (OEE, availability, performance, quality)
      +---------------------+----------------------+-------------------+
      | loss: one bar, four | station times vs the | lot cost curves,  |
      | segments + legend   | takt rule            | changeover POV    |
      +---------------------+----------------------+-------------------+
      | loss table (real grid)                       | memo            |
      +----------------------------------------------+-----------------+

  Port notes:
    * TGridPanel is not in LCL; the four KPI cells are equalised by width in
      LayoutKpiCells and still come from the .lfm;
    * three cards, three TLearnCanvas and three bitmaps, each rendered by
      SetSize / Draw* / Flush / RasterToBitmap - the VCL helper that did this
      in one call does not exist here;
    * the .dfm kept every caption as '--' and the VCL build set them from code
      because the designer file is ASCII; that split is kept;
    * TStrings has no encoding overload in fpc, so the csv is written plain
      with a hand-written utf-8 bom: the item names are Chinese.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, Grids, LCLType,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _303_OeePlantScene;

type
  TOeePlantForm = class(TForm)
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
    PanelLoss: TPanel;
    LblLossTag: TLabel;
    PaintLoss: TPaintBox;
    PanelBalance: TPanel;
    LblBalanceTag: TLabel;
    PaintBalance: TPaintBox;
    PanelLot: TPanel;
    LblLotTag: TLabel;
    PaintLot: TPaintBox;
    PanelLower: TPanel;
    PanelTable: TPanel;
    LblTableTitle: TLabel;
    PanelHead: TPanel;
    LblH1: TLabel;
    LblH2: TLabel;
    LblH3: TLabel;
    LblH4: TLabel;
    GridLoss: TStringGrid;
    PanelMemo: TPanel;
    LblMemoTitle: TLabel;
    MemoInfo: TMemo;
    PanelBottom: TPanel;
    BtnShift: TButton;
    LblSetupCap: TLabel;
    ComboSetup: TComboBox;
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
    procedure PaintLossPaint(Sender: TObject);
    procedure PaintBalancePaint(Sender: TObject);
    procedure PaintLotPaint(Sender: TObject);
    procedure BtnShiftClick(Sender: TObject);
    procedure ComboSetupChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TOeePlantScene;
    FLossCanvas, FBalanceCanvas, FLotCanvas: TLearnCanvas;
    FLossBitmap, FBalanceBitmap, FLotBitmap: Graphics.TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure UpdateMemo;
    procedure FillLossTable;
    procedure UpdateStatus(const ANote: string);
    procedure LayoutKpiCells;
    function ExportLoss(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _303_OeePlantForm as well, so the instance cannot. }
  DemoForm303: TOeePlantForm;

implementation

{$R *.lfm}

procedure TOeePlantForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoExeDir;
  EvidenceBegin('303 ops oee plant');

  FLossBitmap := Graphics.TBitmap.Create;
  FLossBitmap.PixelFormat := pf24bit;
  FBalanceBitmap := Graphics.TBitmap.Create;
  FBalanceBitmap.PixelFormat := pf24bit;
  FLotBitmap := Graphics.TBitmap.Create;
  FLotBitmap.PixelFormat := pf24bit;
  FSeed := 20261203;

  EvidenceNote('stage create.scene.begin');
  FScene := TOeePlantScene.Create(DemoBoot('_303_Ops_OEEPlant'));
  FScene.Prepare;
  { The scene owns the seed it prepared with; ours only moves it forward. }
  FSeed := FScene.Seed;
  EvidenceNote(Format('scene ready seed=%d oee=%s balance=%s',
    [FSeed, DemoNum(FScene.Oee * 100, 2), DemoNum(FScene.Balance * 100, 2)]));
  SetVDemoChinese(True);

  { Static captions live here, not in the .lfm: the designer file stays ASCII
    and a non-ASCII literal in it is a mojibake trap no converter can catch. }
  Caption := '303 OEE 与工厂经济性 — 班次损失 / 工位平衡 / 批量';
  LblTitle.Caption := 'OEE 与工厂经济性';
  LblSubtitle.Caption := '303 · 制造 · 一个班次、五个工位 · '
    + '损失能加回 480 分钟，节拍能守住，换型不是免费的';
  BtnClose.Caption := '关闭';
  BtnShift.Caption := '换一个班次';
  BtnExport.Caption := '导出损失 CSV';
  BtnAbout.Caption := '关于';
  LblLossTag.Caption := '班次损失';
  LblBalanceTag.Caption := '工位平衡';
  LblLotTag.Caption := '批量成本';
  LblTableTitle.Caption := '损失明细（分钟 / 占比 / 折成合格产出）';
  LblMemoTitle.Caption := '交接说明';
  LblSetupCap.Caption := '换型时长';

  ComboSetup.Items.Clear;
  ComboSetup.Items.Add('30 分钟');
  ComboSetup.Items.Add('90 分钟');
  ComboSetup.Items.Add('180 分钟');
  { The index is set after the list is full: an index selected while the list is
    still empty is rejected by the widgetset without an error.  It is applied
    from FormShow instead of here: a TComboBox that already carries a selection
    when its window is created makes the win32 widgetset apply the selection to
    a half-built list box and fail with ERROR_INVALID_HANDLE. }

  EvidenceNote('stage create.captions.done');
  UpdateMemo;
  EvidenceNote('stage create.memo.done');
  LayoutKpiCells;
  EvidenceNote('stage create.layout.done');

  { One bitmap per chart: three independent sizes, so three buffers. }
  FRenderMs := 0;
end;

procedure TOeePlantForm.UpdateMemo;
var
  I: Integer;
begin
  MemoInfo.Lines.BeginUpdate;
  try
    MemoInfo.Lines.Clear;
    MemoInfo.Lines.Add('OEE 不是一个数字，是三个能加回时间的数。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('停机 %s、降速 %s、废品 %s 分钟，',
      [VFmtNum(FScene.LossDowntime, 1), VFmtNum(FScene.LossSpeed, 1),
       VFmtNum(FScene.LossQuality, 1)]));
    MemoInfo.Lines.Add(Format('正好是 %s 减去 %s。',
      [VFmtNum(FScene.PlannedMinutes, 0),
       VFmtNum(FScene.NetProductionMinutes, 1)]));
    MemoInfo.Lines.Add('三项加起来对不上，就说明有因子用了');
    MemoInfo.Lines.Add('另一套时钟。');
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('瓶颈决定节拍：%s %s 分钟，',
      [FScene.StationName(FScene.Bottleneck),
       VFmtNum(FScene.StationTime(FScene.Bottleneck), 1)]));
    MemoInfo.Lines.Add(Format('节拍 %s 分钟，其余工位只能等它。',
      [VFmtNum(FScene.TaktValue, 1)]));
    MemoInfo.Lines.Add('');
    MemoInfo.Lines.Add(Format('换型 30→90 分钟，批量只涨 %s 倍，',
      [VFmtNum(FScene.Eoq90 / FScene.Eoq30, 2)]));
    MemoInfo.Lines.Add('不是 3 倍。库存的钱按平方根走。');
  finally
    MemoInfo.Lines.EndUpdate;
  end;
  MemoInfo.SelStart := 0;
end;

procedure TOeePlantForm.FormDestroy(Sender: TObject);
begin
  FLossCanvas.Free;
  FBalanceCanvas.Free;
  FLotCanvas.Free;
  FLossBitmap.Free;
  FBalanceBitmap.Free;
  FLotBitmap.Free;
  FScene.Free;
end;

procedure TOeePlantForm.FormClose(Sender: TObject; var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TOeePlantForm.FormShow(Sender: TObject);
begin
  { Rows are filled once the window exists, so the first paint already shows
    real numbers and a resample only touches live controls. }
  EvidenceNote('stage show.begin');
  if ComboSetup.ItemIndex < 0 then
      ComboSetup.ItemIndex := 1;
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      EvidenceNote('stage show.kpi.done');
      FillLossTable;
      EvidenceNote('stage show.table.done');
      UpdateStatus('样本已生成');
    end;
  EvidenceNote('stage show.render.begin');
  RenderAll;
  EvidenceNote('stage show.render.done');
end;

procedure TOeePlantForm.FormResize(Sender: TObject);
begin
  LayoutKpiCells;
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  { TEMP PROBE: timer disabled to isolate the streaming crash. }
end;

procedure TOeePlantForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  FillLossTable;
  UpdateStatus('窗口尺寸变化后重绘');
end;

procedure TOeePlantForm.LayoutKpiCells;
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
  Wide := PanelKpi.ClientWidth - 8;
  Slot := Wide div 4;
  for I := 0 to 2 do
      Cells[I].Width := Slot - 8;
  Cells[3].Width := Wide - 3 * Slot - 8;
end;

{ ------------------------------------------------------------------- charts }

procedure TOeePlantForm.RenderAll;
var
  Ms: QWord;
  ChartH: Integer;
begin
  { The table row keeps a floor: a short window gives height back to the charts
    instead of squeezing the grid until the fourth row disappears. }
  ChartH := PanelBody.ClientHeight - 210;
  if ChartH < 300 then
      ChartH := 300;
  if ChartH > 372 then
      ChartH := 372;
  if PanelCharts.Height <> ChartH then
      PanelCharts.Height := ChartH;

  Ms := GetTickCount64;
  { Three cards, three sizes, so three canvases and three bitmaps; each one is
    rendered at exactly the size its paint box handed over. }
  if (PaintLoss.ClientWidth >= 80) and (PaintLoss.ClientHeight >= 60) then
    begin
      if FLossCanvas = nil then
        begin
          FLossCanvas := NewLearnCanvas;
          FLossCanvas.NativeText := True;
          FLossCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FLossCanvas.SetSize(PaintLoss.ClientWidth, PaintLoss.ClientHeight,
        VDemoPanel);
      FScene.DrawLossChart(FLossCanvas, 0, 0, PaintLoss.ClientWidth,
        PaintLoss.ClientHeight);
      FLossCanvas.Flush;
      RasterToBitmap(FLossCanvas, FLossBitmap);
      PaintLoss.Invalidate;
    end;

  if (PaintBalance.ClientWidth >= 80) and (PaintBalance.ClientHeight >= 60) then
    begin
      if FBalanceCanvas = nil then
        begin
          FBalanceCanvas := NewLearnCanvas;
          FBalanceCanvas.NativeText := True;
          FBalanceCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FBalanceCanvas.SetSize(PaintBalance.ClientWidth,
        PaintBalance.ClientHeight, VDemoPanel);
      FScene.DrawBalanceChart(FBalanceCanvas, 0, 0, PaintBalance.ClientWidth,
        PaintBalance.ClientHeight);
      FBalanceCanvas.Flush;
      RasterToBitmap(FBalanceCanvas, FBalanceBitmap);
      PaintBalance.Invalidate;
    end;

  if (PaintLot.ClientWidth >= 80) and (PaintLot.ClientHeight >= 60) then
    begin
      if FLotCanvas = nil then
        begin
          FLotCanvas := NewLearnCanvas;
          FLotCanvas.NativeText := True;
          FLotCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FLotCanvas.SetSize(PaintLot.ClientWidth, PaintLot.ClientHeight,
        VDemoPanel);
      FScene.DrawLotChart(FLotCanvas, 0, 0, PaintLot.ClientWidth,
        PaintLot.ClientHeight);
      FLotCanvas.Flush;
      RasterToBitmap(FLotCanvas, FLotBitmap);
      PaintLot.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render loss %dx%d balance %dx%d lot %dx%d charts=%d %.0f ms',
    [PaintLoss.ClientWidth, PaintLoss.ClientHeight, PaintBalance.ClientWidth,
     PaintBalance.ClientHeight, PaintLot.ClientWidth, PaintLot.ClientHeight,
     PanelCharts.Height, FRenderMs]));
end;

procedure TOeePlantForm.PaintLossPaint(Sender: TObject);
begin
  if (FLossBitmap <> nil) and (FLossBitmap.Width > 0) then
      PaintLoss.Canvas.Draw(0, 0, FLossBitmap)
  else
    begin
      PaintLoss.Canvas.Brush.Color := VDemoPanel;
      PaintLoss.Canvas.FillRect(PaintLoss.ClientRect);
    end;
end;

procedure TOeePlantForm.PaintBalancePaint(Sender: TObject);
begin
  if (FBalanceBitmap <> nil) and (FBalanceBitmap.Width > 0) then
      PaintBalance.Canvas.Draw(0, 0, FBalanceBitmap)
  else
    begin
      PaintBalance.Canvas.Brush.Color := VDemoPanel;
      PaintBalance.Canvas.FillRect(PaintBalance.ClientRect);
    end;
end;

procedure TOeePlantForm.PaintLotPaint(Sender: TObject);
begin
  if (FLotBitmap <> nil) and (FLotBitmap.Width > 0) then
      PaintLot.Canvas.Draw(0, 0, FLotBitmap)
  else
    begin
      PaintLot.Canvas.Brush.Color := VDemoPanel;
      PaintLot.Canvas.FillRect(PaintLot.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TOeePlantForm.UpdateKpi;
begin
  Cap1.Caption := '设备综合效率';
  Val1.Caption := VFmtNum(FScene.Oee * 100, 1) + '%';
  Det1.Caption := Format('净生产 %s 分钟 ／ 计划 %s 分钟',
    [VFmtNum(FScene.NetProductionMinutes, 1),
     VFmtNum(FScene.PlannedMinutes, 0)]);

  Cap2.Caption := '时间开动率';
  Val2.Caption := VFmtNum(FScene.Availability * 100, 1) + '%';
  Det2.Caption := Format('MTBF %s ／ MTTR %s 小时',
    [VFmtNum(FScene.MtbfHours, 0), VFmtNum(FScene.MttrHours, 0)]);

  Cap3.Caption := '性能开动率';
  Val3.Caption := VFmtNum(FScene.Performance * 100, 1) + '%';
  Det3.Caption := '运行时间 ÷ 理想节拍产出';

  Cap4.Caption := '质量合格率';
  Val4.Caption := Format('%.1f%%', [FScene.Quality * 100]);
  Det4.Caption := Format('废品 %s 分钟 ／ 平衡率 %s%%',
    [VFmtNum(FScene.LossQuality, 1), VFmtNum(FScene.Balance * 100, 1)]);

  { Colour is a verdict, not decoration: 85 percent is the usual OEE bar. }
  if FScene.Oee < 0.85 then
      Val1.Font.Color := $002020C0
  else
      Val1.Font.Color := $0050A050;
  if FScene.Quality < 0.97 then
      Val4.Font.Color := $002020C0
  else
      Val4.Font.Color := $0050A050;
end;

{ --------------------------------------------------------------- loss table }

procedure TOeePlantForm.FillLossTable;
var
  I, Row, RowH, GridW, C0, C1, C2, Pad: Integer;
  Minutes, Share: Double;
  Names: array[0..3] of string;
  Values: array[0..3] of Double;
begin
  Names[0] := '停机';
  Names[1] := '降速';
  Names[2] := '废品';
  Names[3] := '有效生产';
  Values[0] := FScene.LossDowntime;
  Values[1] := FScene.LossSpeed;
  Values[2] := FScene.LossQuality;
  Values[3] := FScene.NetProductionMinutes;

  { Header is its own strip of labels, not a frozen grid row: a frozen row on a
    grid that is resized inside an aligned card repaints its band twice and
    reads as a duplicated header. }
  LblH1.Caption := '项目';
  LblH2.Caption := '分钟';
  LblH3.Caption := '占计划';
  LblH4.Caption := '折合格件';

  GridW := GridLoss.ClientWidth - 4;
  C0 := Round(GridW * 0.30);
  C1 := Round(GridW * 0.22);
  C2 := Round(GridW * 0.22);
  GridLoss.ColWidths[0] := C0;
  GridLoss.ColWidths[1] := C1;
  GridLoss.ColWidths[2] := C2;
  GridLoss.ColWidths[3] := GridW - C0 - C1 - C2;

  { Keep the header labels on the same vertical rules as the columns: the grid
    may adjust the widths it is given, so read them back instead of trusting
    the numbers computed above. }
  Pad := 8;
  LblH1.Left := Pad;
  Pad := Pad + GridLoss.ColWidths[0];
  LblH2.Left := Pad;
  Pad := Pad + GridLoss.ColWidths[1];
  LblH3.Left := Pad;
  Pad := Pad + GridLoss.ColWidths[2];
  LblH4.Left := Pad;

  RowH := (GridLoss.ClientHeight - 2) div 4;
  if RowH < 22 then
      RowH := 22;
  if RowH > 40 then
      RowH := 40;

  GridLoss.RowCount := 4;
  GridLoss.DefaultRowHeight := RowH;
  GridLoss.TopRow := 0;

  for I := 0 to 3 do
    begin
      Row := I;
      Minutes := Values[I];
      Share := Minutes / FScene.PlannedMinutes * 100;
      GridLoss.Cells[0, Row] := Names[I];
      GridLoss.Cells[1, Row] := VFmtNum(Minutes, 1);
      GridLoss.Cells[2, Row] := VFmtNum(Share, 1) + '%';
      { Lost minutes converted into pieces at the ideal cycle: a number a shift
        leader can compare with the output of the shift. }
      GridLoss.Cells[3, Row] := VFmtNum(Minutes / 0.5, 0);
    end;

  GridLoss.Row := 0;
  GridLoss.Col := 0;
  GridLoss.Invalidate;
end;

{ ------------------------------------------------------------------ actions }

procedure TOeePlantForm.BtnShiftClick(Sender: TObject);
begin
  Inc(FSeed, 7919);
  FScene.Resample(FSeed);
  UpdateKpi;
  UpdateMemo;
  FillLossTable;
  RenderAll;
  UpdateStatus(Format('换班次 ／ %s ／ OEE %s%%',
    [FScene.ShiftTag, VFmtNum(FScene.Oee * 100, 1)]));
  EvidenceNote(Format('shift seed=%d tag=%s oee=%s', [FSeed, FScene.ShiftTag,
    DemoNum(FScene.Oee * 100, 2)]));
end;

procedure TOeePlantForm.ComboSetupChange(Sender: TObject);
var
  Minutes: Double;
begin
  case ComboSetup.ItemIndex of
    0: Minutes := 30;
    2: Minutes := 180;
  else
    Minutes := 90;
  end;
  FScene.SetSetupMinutes(Minutes);
  RenderAll;
  UpdateStatus(Format('换型 %s 分钟 ／ 经济批量 %s 件',
    [VFmtNum(Minutes, 0), VFmtNum(FScene.EoqView, 0)]));
  EvidenceNote(Format('setup=%s eoq=%s', [DemoNum(Minutes, 0),
    DemoNum(FScene.EoqView, 0)]));
end;

function TOeePlantForm.ExportLoss(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('item,minutes,share,pieces');
    Lines.Add(Format('停机,%.3f,%.4f,%.1f', [FScene.LossDowntime,
      FScene.LossDowntime / FScene.PlannedMinutes,
      FScene.LossDowntime / 0.5]));
    Lines.Add(Format('降速,%.3f,%.4f,%.1f', [FScene.LossSpeed,
      FScene.LossSpeed / FScene.PlannedMinutes,
      FScene.LossSpeed / 0.5]));
    Lines.Add(Format('废品,%.3f,%.4f,%.1f', [FScene.LossQuality,
      FScene.LossQuality / FScene.PlannedMinutes,
      FScene.LossQuality / 0.5]));
    Lines.Add(Format('有效,%.3f,%.4f,%.1f', [FScene.NetProductionMinutes,
      FScene.NetProductionMinutes / FScene.PlannedMinutes,
      FScene.NetProductionMinutes / 0.5]));
    Lines.Add(Format('# oee=%.6f a=%.6f p=%.6f q=%.6f', [FScene.Oee,
      FScene.Availability, FScene.Performance, FScene.Quality]));
    Lines.Add(Format('# balance=%.6f takt=%.4f eoq30=%.3f eoq90=%.3f',
      [FScene.Balance, FScene.TaktValue, FScene.Eoq30, FScene.Eoq90]));
    { The item column is Chinese, so the file is written as utf-8 with a bom by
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

procedure TOeePlantForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoFile('shift_losses', '.csv');
  if ExportLoss(FileName) then
    begin
      UpdateStatus('损失明细已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 exe 所在目录的写入权限');
end;

procedure TOeePlantForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 303 ／ 制造·OEE 与工厂经济性' + sLineBreak + sLineBreak
    + '五工位产线的一个班次：计划 480 分钟，运行 420 分钟，产出 700 件，'
    + '良品 665 件。' + sLineBreak
    + '算法：Z.Ops.Manufacturing（A/P/Q 三因子与时间等价损失、节拍、'
    + '线平衡与瓶颈、MTBF/MTTR、换型感知经济批量）。' + sLineBreak + sLineBreak
    + '三张图都按当前矩形重画；换型时长可以切换，换一个班次会重算损失与瓶颈；'
    + '损失明细是真表格，可以选中复制或导出 CSV。');
  EvidenceNote('about shown');
end;

procedure TOeePlantForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

procedure TOeePlantForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('OEE %s%% ／ 平衡 %s%% ／ %.0f ms ／ %s',
    [VFmtNum(FScene.Oee * 100, 1), VFmtNum(FScene.Balance * 100, 1),
     FRenderMs, ANote]);
end;

{ --------------------------------------------------------------- self test }

procedure TOeePlantForm.ForceRender;
begin
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      FillLossTable;
    end;
  RenderAll;
  UpdateStatus('自检渲染');
end;

function TOeePlantForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FLossCanvas = nil then
      Exit;
  FLossCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok=' + BoolToStr(Result, True));
end;

function TOeePlantForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TOeePlantForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TOeePlantForm.FaultCount: Integer;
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
