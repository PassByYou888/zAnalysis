unit _303_OeePlantForm;

{

  Window for demo 303 - OEE and plant economics (VCL).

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

  The changeover combo and "another shift" button drive the same window, so the
  page answers "what if" without a rebuild; every chart is painted into the
  rectangle its control hands over, so a resize re-lays the layout.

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
  _303_OeePlantScene;

type
  TOeePlantForm = class(TForm)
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
    FLossBitmap, FBalanceBitmap, FLotBitmap: TBitmap;
    FSeed: Int64;
    FPopulated: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure UpdateKpi;
    procedure UpdateMemo;
    procedure FillLossTable;
    procedure UpdateStatus(const ANote: string);
    function ExportLoss(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _303_OeePlantForm as well, so the global instance cannot. }
  DemoForm303: TOeePlantForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_303_Ops_OEEPlant';

procedure TOeePlantForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FLossBitmap := TBitmap.Create;
  FLossBitmap.PixelFormat := pf24bit;
  FBalanceBitmap := TBitmap.Create;
  FBalanceBitmap.PixelFormat := pf24bit;
  FLotBitmap := TBitmap.Create;
  FLotBitmap.PixelFormat := pf24bit;
  FSeed := 20261203;

  FScene := TOeePlantScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  { Static captions live here, not in the dfm: the dfm stays pure ASCII and a
    non-ASCII literal there is a mojibake trap the converter cannot detect. }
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
  ComboSetup.ItemIndex := 1;

  UpdateMemo;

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

procedure TOeePlantForm.FormShow(Sender: TObject);
begin
  { Rows are filled once the window exists, so the first paint already shows
    real numbers and a resample only touches live controls. }
  if not FPopulated then
    begin
      FPopulated := True;
      UpdateKpi;
      FillLossTable;
      UpdateStatus('样本已生成');
    end;
  RenderAll;
end;

procedure TOeePlantForm.FormResize(Sender: TObject);
begin
  { Coalesce the WM_SIZE storm of a live drag into one redraw. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TOeePlantForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  RenderAll;
  FillLossTable;
  UpdateStatus('窗口尺寸变化后重绘');
end;

{ ------------------------------------------------------------------- charts }

procedure TOeePlantForm.RenderAll;
var
  Ms: Double;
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

  DemoRenderToBitmap(FLossCanvas, FScene.DrawLossChart, FLossBitmap,
    PaintLoss.ClientWidth, PaintLoss.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
  DemoRenderToBitmap(FBalanceCanvas, FScene.DrawBalanceChart, FBalanceBitmap,
    PaintBalance.ClientWidth, PaintBalance.ClientHeight, VDemoPanel, Ms);
  DemoRenderToBitmap(FLotCanvas, FScene.DrawLotChart, FLotBitmap,
    PaintLot.ClientWidth, PaintLot.ClientHeight, VDemoPanel, Ms);
  PaintLoss.Invalidate;
  PaintBalance.Invalidate;
  PaintLot.Invalidate;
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
end;

function TOeePlantForm.ExportLoss(const AFileName: string): Boolean;
var
  Lines: TStringList;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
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
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TOeePlantForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('shift_losses', '.csv');
  if ExportLoss(FileName) then
      UpdateStatus('损失明细已导出 ' + ExtractFileName(FileName))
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

function TOeePlantForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FLossCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FLossCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TOeePlantForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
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

end.
