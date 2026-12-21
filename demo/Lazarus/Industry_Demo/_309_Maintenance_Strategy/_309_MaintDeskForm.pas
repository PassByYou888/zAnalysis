unit _309_MaintDeskForm;

{

  Window for demo 309 - maintenance strategy desk (LCL).

  Ported from S:\Industry_Demo\_309_Maintenance_Strategy\_309_MaintDeskForm.pas.

  The page a reliability engineer opens before signing the annual overhaul plan:
  the life distribution with the supplier interval and the optimum on it, the
  cost-rate curve that makes the choice arguable, and the three policies priced
  for the whole fleet.

      header / KPI strip (interval, cost per unit-month, availability, saving)
      +--------------------------------------+-------------------+
      | survival + hazard against age        | three policies,   |
      | (big)                                | a year of money   |
      |--------------------------------------|                   |
      | cost per unit-month against interval |                   |
      +--------------------------------------+-------------------+

  Two rows on the left, one tall ladder on the right: the two curves are read
  together (where is the part on the life curve, what does it cost at that age),
  while the money column is a single argument read top to bottom.

  Controls: the life shape and the price of a failure, which are the two things
  a review actually argues about.

  Port notes:
    * TGridPanel does not exist in LCL: the four KPI cells are alLeft and sized
      by LayoutKpiCells.  This demo splits them 27/23/23/27, not into quarters -
      the two cards carrying a word ("不设间隔", "万") need the room;
    * both combos carry their index only from FormShow (win32 widgetset and a
      half-built list box), behind FSilent so the initial pick does not recompute
      the optimum before the first frame;
    * every caption is '--' in the .lfm and assigned here, so the designer file
      stays ASCII.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, StrUtils, Forms, Controls, Graphics, Dialogs,
  StdCtrls, ExtCtrls, LCLType,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Files, IndustryDemo.Check, IndustryDemo.Host,
  _309_MaintDeskScene;

type
  TMaintDeskForm = class(TForm)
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
    PanelSide: TPanel;
    LblPolicyTitle: TLabel;
    PaintPolicy: TPaintBox;
    PanelLeft: TPanel;
    PanelLife: TPanel;
    LblLifeTitle: TLabel;
    LblLifeTag: TLabel;
    PaintLife: TPaintBox;
    PanelRate: TPanel;
    LblRateTitle: TLabel;
    PaintRate: TPaintBox;
    PanelBottom: TPanel;
    LblProfileCap: TLabel;
    ComboProfile: TComboBox;
    LblMulCap: TLabel;
    ComboFailure: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormClose(Sender: TObject; var AAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintLifePaint(Sender: TObject);
    procedure PaintRatePaint(Sender: TObject);
    procedure PaintPolicyPaint(Sender: TObject);
    procedure ComboProfileChange(Sender: TObject);
    procedure ComboFailureChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TMaintDeskScene;
    FLifeCanvas, FRateCanvas, FPolicyCanvas: TLearnCanvas;
    FLifeBitmap, FRateBitmap, FPolicyBitmap: Graphics.TBitmap;
    FPopulated: Boolean;
    FResizedOnce: Boolean;
    { Set while the initial combo selection is applied, so a programmatic pick
      does not recompute the optimum before the first full pass. }
    FSilent: Boolean;
    FRenderMs: Double;
    procedure RenderAll;
    procedure RenderLife;
    procedure LayoutCards;
    procedure LayoutKpiCells;
    procedure UpdateKpi;
    procedure UpdateTags;
    procedure UpdateStatus(const ANote: string);
    function ExportPolicy(const AFileName: string): Boolean;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  { The unit is called _309_MaintDeskForm as well, so the instance cannot be. }
  DemoForm309: TMaintDeskForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_309_Maintenance_Strategy';

procedure TMaintDeskForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('309 maintenance strategy');

  FLifeBitmap := Graphics.TBitmap.Create;
  FLifeBitmap.PixelFormat := pf24bit;
  FRateBitmap := Graphics.TBitmap.Create;
  FRateBitmap.PixelFormat := pf24bit;
  FPolicyBitmap := Graphics.TBitmap.Create;
  FPolicyBitmap.PixelFormat := pf24bit;

  EvidenceNote('stage create.scene.begin');
  FScene := TMaintDeskScene.Create(DemoBoot(DemoFolder));
  FScene.Prepare;
  EvidenceNote(Format('scene ready profile=%s opt=%s rate=%s saving=%s',
    [FScene.ProfileName, DemoNum(FScene.OptInterval, 2),
     DemoNum(FScene.OptRate, 2), DemoNum(FScene.SavingMoney, 2)]));
  SetVDemoChinese(True);

  { Captions live here, not in the .lfm: the designer file stays ASCII and a non
    ASCII literal in it is a mojibake trap no converter catches. }
  Caption := '309 设备维修策略台 — 寿命曲线 / 费用率 / 年度账';
  LblTitle.Caption := '设备维修策略台';
  LblSubtitle.Caption := '309 · 设备 · 一条寿命曲线、一条费用率曲线、一张三策略年度账 · '
    + '换早了浪费好寿命，换晚了赔故障停机，只在“单位时间费用”上可比';
  BtnClose.Caption := '关闭';
  LblLifeTitle.Caption := '可靠度与失效率';
  LblRateTitle.Caption := '费用率随更换间隔';
  LblPolicyTitle.Caption := '三种策略的年度账';
  LblProfileCap.Caption := '寿命形态';
  LblMulCap.Caption := '故障成本';
  BtnExport.Caption := '导出策略 CSV';
  BtnAbout.Caption := '关于';

  ComboProfile.Items.Clear;
  ComboProfile.Items.Add('磨损型 β=3.4');
  ComboProfile.Items.Add('平缓磨损 β=2.0');
  ComboProfile.Items.Add('随机失效 β=1.0');
  ComboProfile.Items.Add('早期失效 β=0.8');

  ComboFailure.Items.Clear;
  ComboFailure.Items.Add('×1（8220 元）');
  ComboFailure.Items.Add('×1.5');
  ComboFailure.Items.Add('×2');
  ComboFailure.Items.Add('×3');
  { Both indexes are applied in FormShow: an ItemIndex set while the win32 list
    box is still being built fails with EOSError 6. }

  EvidenceNote('stage create.captions.done');
  UpdateTags;
end;

procedure TMaintDeskForm.FormDestroy(Sender: TObject);
begin
  FLifeCanvas.Free;
  FRateCanvas.Free;
  FPolicyCanvas.Free;
  FLifeBitmap.Free;
  FRateBitmap.Free;
  FPolicyBitmap.Free;
  FScene.Free;
end;

procedure TMaintDeskForm.FormShow(Sender: TObject);
begin
  if ComboProfile.ItemIndex < 0 then
    begin
      FSilent := True;
      try
        ComboProfile.ItemIndex := FScene.ProfileIndex;
        ComboFailure.ItemIndex := 0;
      finally
        FSilent := False;
      end;
    end;
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      UpdateStatus('寿命分布与三策略已算好');
    end;
  RenderAll;
  EvidenceNote('stage show.render.done');
end;

procedure TMaintDeskForm.FormClose(Sender: TObject;
  var AAction: TCloseAction);
begin
  EvidenceNote('close.begin');
  if Visible then
      CaptureForm(Self, DemoFile('screen', '.png'));
  EvidenceFinish;
end;

procedure TMaintDeskForm.FormResize(Sender: TObject);
begin
  { One redraw per drag, not one per WM_SIZE. }
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TMaintDeskForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  LayoutKpiCells;
  RenderAll;
  { The first timer run is the initial layout, not a resize. }
  if FResizedOnce then
      UpdateStatus('窗口尺寸变化后重绘')
  else
    begin
      FResizedOnce := True;
      UpdateStatus('寿命分布与三策略已算好');
    end;
end;

{ ------------------------------------------------------------------- charts }

procedure TMaintDeskForm.LayoutKpiCells;
var
  Cells: array[0..3] of TPanel;
  Wide, W1, W2: Integer;
begin
  Cells[0] := Cell1;
  Cells[1] := Cell2;
  Cells[2] := Cell3;
  Cells[3] := Cell4;
  { 27/23/23/27 over the strip minus its own 4px padding: the .dfm records
    365/311/311/365 inside 1352, and the two outer cards are the ones whose text
    ("不设间隔", "万") needs the extra room. }
  Wide := PanelKpi.ClientWidth - 8;
  W1 := Wide * 27 div 100;
  W2 := Wide * 23 div 100;
  Cells[0].Width := W1 - 8;
  Cells[1].Width := W2 - 8;
  Cells[2].Width := W2 - 8;
  Cells[3].Width := Wide - W1 - 2 * W2 - 8;
end;

procedure TMaintDeskForm.LayoutCards;
var
  LifeH: Integer;
begin
  { The life curve needs height to show that hazard only lifts after 30 months;
    the rate curve is a U and survives being short. }
  LifeH := (PanelLeft.ClientHeight * 56) div 100;
  if LifeH < 250 then
      LifeH := 250;
  if LifeH > PanelLeft.ClientHeight - 180 then
      LifeH := PanelLeft.ClientHeight - 180;
  if PanelLife.Height <> LifeH then
      PanelLife.Height := LifeH;
end;

procedure TMaintDeskForm.RenderLife;
var
  Ms: QWord;
begin
  if (PaintLife.ClientWidth < 120) or (PaintLife.ClientHeight < 80) then
      Exit;
  if FLifeCanvas = nil then
    begin
      FLifeCanvas := NewLearnCanvas;
      FLifeCanvas.NativeText := True;
      FLifeCanvas.FontFace := 'Microsoft YaHei UI';
    end;
  Ms := GetTickCount64;
  FLifeCanvas.SetSize(PaintLife.ClientWidth, PaintLife.ClientHeight, VDemoPanel);
  FScene.DrawLife(FLifeCanvas, 0, 0, PaintLife.ClientWidth, PaintLife.ClientHeight);
  FLifeCanvas.Flush;
  RasterToBitmap(FLifeCanvas, FLifeBitmap);
  PaintLife.Invalidate;
  FRenderMs := GetTickCount64 - Ms;
end;

procedure TMaintDeskForm.RenderAll;
var
  Ms: QWord;
begin
  LayoutCards;
  Ms := GetTickCount64;
  if (PaintLife.ClientWidth >= 120) and (PaintLife.ClientHeight >= 80) then
    begin
      if FLifeCanvas = nil then
        begin
          FLifeCanvas := NewLearnCanvas;
          FLifeCanvas.NativeText := True;
          FLifeCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FLifeCanvas.SetSize(PaintLife.ClientWidth, PaintLife.ClientHeight,
        VDemoPanel);
      FScene.DrawLife(FLifeCanvas, 0, 0, PaintLife.ClientWidth,
        PaintLife.ClientHeight);
      FLifeCanvas.Flush;
      RasterToBitmap(FLifeCanvas, FLifeBitmap);
      PaintLife.Invalidate;
    end;

  if (PaintRate.ClientWidth >= 120) and (PaintRate.ClientHeight >= 80) then
    begin
      if FRateCanvas = nil then
        begin
          FRateCanvas := NewLearnCanvas;
          FRateCanvas.NativeText := True;
          FRateCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FRateCanvas.SetSize(PaintRate.ClientWidth, PaintRate.ClientHeight,
        VDemoPanel);
      FScene.DrawRate(FRateCanvas, 0, 0, PaintRate.ClientWidth,
        PaintRate.ClientHeight);
      FRateCanvas.Flush;
      RasterToBitmap(FRateCanvas, FRateBitmap);
      PaintRate.Invalidate;
    end;

  if (PaintPolicy.ClientWidth >= 120) and (PaintPolicy.ClientHeight >= 80) then
    begin
      if FPolicyCanvas = nil then
        begin
          FPolicyCanvas := NewLearnCanvas;
          FPolicyCanvas.NativeText := True;
          FPolicyCanvas.FontFace := 'Microsoft YaHei UI';
        end;
      FPolicyCanvas.SetSize(PaintPolicy.ClientWidth, PaintPolicy.ClientHeight,
        VDemoPanel);
      FScene.DrawPolicy(FPolicyCanvas, 0, 0, PaintPolicy.ClientWidth,
        PaintPolicy.ClientHeight);
      FPolicyCanvas.Flush;
      RasterToBitmap(FPolicyCanvas, FPolicyBitmap);
      PaintPolicy.Invalidate;
    end;
  FRenderMs := GetTickCount64 - Ms;

  EvidenceNote(Format('render life %dx%d rate %dx%d policy %dx%d life=%d '
    + '%.0f ms',
    [PaintLife.ClientWidth, PaintLife.ClientHeight,
     PaintRate.ClientWidth, PaintRate.ClientHeight,
     PaintPolicy.ClientWidth, PaintPolicy.ClientHeight, PanelLife.Height,
     FRenderMs]));
end;

procedure TMaintDeskForm.PaintLifePaint(Sender: TObject);
begin
  { A paint box laid out after the last render would blit a bitmap of the wrong
    size, or nothing at all: re-render instead of showing stale pixels. }
  if (FLifeBitmap = nil) or (FLifeBitmap.Width <> PaintLife.ClientWidth)
    or (FLifeBitmap.Height <> PaintLife.ClientHeight) then
      RenderLife;
  if (FLifeBitmap <> nil) and (FLifeBitmap.Width > 0) then
      PaintLife.Canvas.Draw(0, 0, FLifeBitmap)
  else
    begin
      PaintLife.Canvas.Brush.Color := VDemoPanel;
      PaintLife.Canvas.FillRect(PaintLife.ClientRect);
    end;
end;

procedure TMaintDeskForm.PaintRatePaint(Sender: TObject);
begin
  if (FRateBitmap <> nil) and (FRateBitmap.Width > 0) then
      PaintRate.Canvas.Draw(0, 0, FRateBitmap)
  else
    begin
      PaintRate.Canvas.Brush.Color := VDemoPanel;
      PaintRate.Canvas.FillRect(PaintRate.ClientRect);
    end;
end;

procedure TMaintDeskForm.PaintPolicyPaint(Sender: TObject);
begin
  if (FPolicyBitmap <> nil) and (FPolicyBitmap.Width > 0) then
      PaintPolicy.Canvas.Draw(0, 0, FPolicyBitmap)
  else
    begin
      PaintPolicy.Canvas.Brush.Color := VDemoPanel;
      PaintPolicy.Canvas.FillRect(PaintPolicy.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- KPI cells }

procedure TMaintDeskForm.UpdateKpi;
begin
  Cap1.Caption := '最优更换间隔';
  if FScene.HasOptimum then
    begin
      Val1.Caption := VFmtNum(FScene.OptInterval, 1) + ' 月';
      Det1.Caption := Format('厂家建议 %s 月，差 %s 月',
        [VFmtNum(FScene.VendorMonths, 0),
         VFmtNum(FScene.OptInterval - FScene.VendorMonths, 1)]);
      Val1.Font.Color := $0050A050;
    end
  else
    begin
      { A constant hazard has no interior optimum: saying "0 months" would read
        as a bug, saying "no interval" is the finding. }
      Val1.Caption := '不设间隔';
      Det1.Caption := '该形态没有更省的定期更换点';
      Val1.Font.Color := $002020C0;
    end;

  Cap2.Caption := '单台月费';
  Val2.Caption := VFmtNum(FScene.OptRate, 0) + ' 元';
  Det2.Caption := Format('事后 %s 元／厂家 %s 元',
    [VFmtNum(FScene.RtfRate, 0), VFmtNum(FScene.VendorRate, 0)]);

  Cap3.Caption := '可用率';
  Val3.Caption := VFmtNum(FScene.OptAvailability * 100, 2) + '%';
  Det3.Caption := Format('年停机 %s 小时/台', [VFmtNum(FScene.OptDownHours, 1)]);

  Cap4.Caption := '年省';
  Val4.Caption := VFmtNum(FScene.SavingMoney / 10000, 1) + ' 万';
  Det4.Caption := Format('对比事后维修，%s 台的账单',
    [IntToStr(FScene.FleetUnits)]);
  if FScene.SavingMoney > 0 then
      Val4.Font.Color := $0050A050
  else
      Val4.Font.Color := $002020C0;
end;

procedure TMaintDeskForm.UpdateTags;
begin
  { The card header carries the setting, so the chart itself can spend its top
    line on the axis subtitle instead of repeating the numbers. }
  LblLifeTag.Caption := Format('%s / η=%s 月 · 故障 ×%s · MTTF %s 月',
    [FScene.ProfileName, VFmtNum(FScene.Scale, 0),
     VFmtNum(FScene.FailureMultiple, 1), VFmtNum(FScene.Mttf, 1)]);
end;

procedure TMaintDeskForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('最优 %s ／ 月费 %s 元 ／ 年省 %s 万 ／ %.0f ms ／ %s',
    [IfThen(FScene.HasOptimum, VFmtNum(FScene.OptInterval, 1) + ' 月', '不设间隔'),
     VFmtNum(FScene.OptRate, 0), VFmtNum(FScene.SavingMoney / 10000, 1),
     FRenderMs, ANote]);
end;

{ ------------------------------------------------------------------ actions }

procedure TMaintDeskForm.ComboProfileChange(Sender: TObject);
begin
  if FSilent then
      Exit;
  FScene.SetProfile(ComboProfile.ItemIndex);
  UpdateKpi;
  UpdateTags;
  RenderAll;
  UpdateStatus(Format('寿命形态 %s', [ComboProfile.Text]));
  EvidenceNote(Format('profile index=%d opt=%s rate=%s',
    [ComboProfile.ItemIndex, DemoNum(FScene.OptInterval, 2),
     DemoNum(FScene.OptRate, 2)]));
end;

procedure TMaintDeskForm.ComboFailureChange(Sender: TObject);
const
  Muls: array[0..3] of Double = (1.0, 1.5, 2.0, 3.0);
begin
  if FSilent then
      Exit;
  FScene.SetFailureMultiple(Muls[Max(0, Min(3, ComboFailure.ItemIndex))]);
  UpdateKpi;
  UpdateTags;
  RenderAll;
  UpdateStatus(Format('故障成本 %s', [ComboFailure.Text]));
  EvidenceNote(Format('failure index=%d mult=%s opt=%s saving=%s',
    [ComboFailure.ItemIndex, DemoNum(FScene.FailureMultiple, 2),
     DemoNum(FScene.OptInterval, 2), DemoNum(FScene.SavingMoney, 2)]));
end;

function TMaintDeskForm.ExportPolicy(const AFileName: string): Boolean;
var
  Lines: TStringList;
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    { The life curve at a readable step, then the rate curve, then the three
      policies, then one summary line: the page can be rebuilt from this. }
    Lines.Add('month,reliability_pct,failure_prob_pct,hazard_share_pct,cost_per_month');
    for I := 3 to 96 do
      if I mod 3 = 0 then
          Lines.Add(Format('%d,%.3f,%.3f,%.3f,%.2f', [I,
            FScene.ReliabilityAt(I) * 100, FScene.FailureProbAt(I) * 100,
            FScene.HazardShareAt(I) * 100, FScene.RateAt(I)]));
    Lines.Add('policy,interval_months,cost_per_unit_month,availability_pct,year_cost');
    Lines.Add(Format('run_to_failure,0,%.2f,%.5f,%.2f', [FScene.RtfMonthCost,
      FScene.RtfAvailability * 100, FScene.YearRtf]));
    Lines.Add(Format('vendor,%.2f,%.2f,%.5f,%.2f', [FScene.VendorMonths,
      FScene.VendorMonthCost, FScene.VendorAvailability * 100,
      FScene.YearVendor]));
    Lines.Add(Format('optimum,%.2f,%.2f,%.5f,%.2f', [FScene.OptInterval,
      FScene.OptMonthCost, FScene.OptAvailability * 100, FScene.YearOpt]));
    Lines.Add(Format('# profile=%.1f/%.1f failure_multiple=%.2f failure_cost=%.0f '
      + 'saving=%.2f saving_pct=%.4f fleet=%d months=12',
      [FScene.Shape, FScene.Scale, FScene.FailureMultiple,
       FScene.FailureMoney, FScene.SavingMoney, FScene.SavingPct,
       FScene.FleetUnits]));
    { utf-8 with a bom, written by hand: fpc's TStrings.SaveToFile takes no
      encoding parameter.  Encode once into a variable. }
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

procedure TMaintDeskForm.BtnExportClick(Sender: TObject);
var
  FileName: string;
begin
  FileName := DemoOutFile('maintenance_policy', '.csv');
  if ExportPolicy(FileName) then
    begin
      UpdateStatus('已导出 CSV');
      EvidenceNote('csv=' + ExtractFileName(FileName) + ' ok=True');
    end
  else
      UpdateStatus('导出失败，请检查 data 目录权限');
end;

procedure TMaintDeskForm.BtnAboutClick(Sender: TObject);
var
  Ending: string;
begin
  if FScene.HasOptimum then
      Ending := Format('最优间隔 %s 月，单台月费 %s 元，可用率 %s%%，'
        + '比事后维修年省 %s 万。',
        [VFmtNum(FScene.OptInterval, 1), VFmtNum(FScene.OptRate, 0),
         VFmtNum(FScene.OptAvailability * 100, 2),
         VFmtNum(FScene.SavingMoney / 10000, 1)])
  else
      Ending := Format('该形态没有更省的定期更换点，与事后维修同为 %s 元/台·月，'
        + '可用率 %s%%。', [VFmtNum(FScene.OptRate, 0),
        VFmtNum(FScene.OptAvailability * 100, 2)]);

  ShowMessage('演示 309 ／ 设备·维修策略' + sLineBreak + sLineBreak
    + Format('%d 台空压机，威布尔 β=%s、η=%s 月，MTTF %s 月；计划更换 %s 元、'
      + '故障 %s 元。%s',
      [FScene.FleetUnits, VFmtNum(FScene.Shape, 1), VFmtNum(FScene.Scale, 0),
       VFmtNum(FScene.Mttf, 1), VFmtNum(FScene.PlannedMoney, 0),
       VFmtNum(FScene.FailureMoney, 0), Ending])
    + sLineBreak + sLineBreak
    + '算法：Z.Industry.Maintenance（威布尔可靠度与失效率、Lanczos Γ 求 MTTF、'
    + 'R(t) 辛普森积分求期望寿命、单位时间费用最小化（网格 + 黄金分割）、'
    + '同源积分导出可用率）。'
    + sLineBreak + sLineBreak
    + '三张卡各按自己那块矩形重画；寿命形态下拉换 β/η，故障成本下拉乘费用，'
    + '两者都会重算最优间隔；导出 CSV 含寿命曲线、费用率与三策略。');
  EvidenceNote('about shown');
end;

procedure TMaintDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

procedure TMaintDeskForm.ForceRender;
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

function TMaintDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FLifeCanvas = nil then
      Exit;
  FLifeCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
  EvidenceNote('chart=' + ExtractFileName(AFileName) + ' ok='
    + BoolToStr(Result, True));
end;

function TMaintDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TMaintDeskForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TMaintDeskForm.FaultCount: Integer;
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

end.
