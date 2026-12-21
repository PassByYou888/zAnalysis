unit _309_MaintDeskForm;

{

  Window for demo 309 - maintenance strategy desk (VCL).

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

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.StrUtils, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit, LearnDemo.VclHost,
  _309_MaintDeskScene;

type
  TMaintDeskForm = class(TForm)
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
    PanelLife: TPanel;
    LblLifeTitle: TLabel;
    LblLifeTag: TLabel;
    PaintLife: TPaintBox;
    PanelRate: TPanel;
    LblRateTitle: TLabel;
    PaintRate: TPaintBox;
    PanelSide: TPanel;
    LblPolicyTitle: TLabel;
    PaintPolicy: TPaintBox;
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
    FLifeBitmap, FRateBitmap, FPolicyBitmap: TBitmap;
    FPopulated: Boolean;
    FResizedOnce: Boolean;
    FRenderMs: Double;
    FOutputDir: string;
    procedure RenderAll;
    procedure RenderLife;
    procedure LayoutCards;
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

{$R *.dfm}

const
  DemoFolder = '_309_Maintenance_Strategy';

procedure TMaintDeskForm.FormCreate(Sender: TObject);
begin
  FOutputDir := DemoDataDir(DemoFolder);
  DemoEnsureDir(FOutputDir);
  FLifeBitmap := TBitmap.Create;
  FLifeBitmap.PixelFormat := pf24bit;
  FRateBitmap := TBitmap.Create;
  FRateBitmap.PixelFormat := pf24bit;
  FPolicyBitmap := TBitmap.Create;
  FPolicyBitmap.PixelFormat := pf24bit;

  FScene := TMaintDeskScene.Create(DemoOutFile('runtime_trace', '.txt'));
  FScene.Prepare;
  SetVDemoChinese(True);

  { Captions live here, not in the dfm: the dfm stays pure ASCII and a non ASCII
    literal in it is a mojibake trap no converter catches. }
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
  ComboProfile.ItemIndex := FScene.ProfileIndex;

  ComboFailure.Items.Clear;
  ComboFailure.Items.Add('×1（8220 元）');
  ComboFailure.Items.Add('×1.5');
  ComboFailure.Items.Add('×2');
  ComboFailure.Items.Add('×3');
  ComboFailure.ItemIndex := 0;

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
  if not FPopulated then
    begin
      FPopulated := True;
      LayoutCards;
      UpdateKpi;
      UpdateStatus('寿命分布与三策略已算好');
    end;
  RenderAll;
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

procedure TMaintDeskForm.LayoutCards;
var
  LifeH: Integer;
begin
  { The life curve needs height to show that hazard only lifts after 30 months;
    the rate curve is a U and survives being short. }
  LifeH := (PanelLeft.ClientHeight * 56) div 100;
  if LifeH < 250 then LifeH := 250;
  if LifeH > PanelLeft.ClientHeight - 180 then
      LifeH := PanelLeft.ClientHeight - 180;
  if PanelLife.Height <> LifeH then PanelLife.Height := LifeH;
end;

procedure TMaintDeskForm.RenderLife;
var
  Ms: Double;
begin
  DemoRenderToBitmap(FLifeCanvas, FScene.DrawLife, FLifeBitmap,
    PaintLife.ClientWidth, PaintLife.ClientHeight, VDemoPanel, Ms);
  FRenderMs := Ms;
end;

procedure TMaintDeskForm.RenderAll;
var
  Ms: Double;
begin
  LayoutCards;
  RenderLife;
  DemoRenderToBitmap(FRateCanvas, FScene.DrawRate, FRateBitmap,
    PaintRate.ClientWidth, PaintRate.ClientHeight, VDemoPanel, Ms);
  DemoRenderToBitmap(FPolicyCanvas, FScene.DrawPolicy, FPolicyBitmap,
    PaintPolicy.ClientWidth, PaintPolicy.ClientHeight, VDemoPanel, Ms);
  PaintLife.Invalidate;
  PaintRate.Invalidate;
  PaintPolicy.Invalidate;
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
  FScene.SetProfile(ComboProfile.ItemIndex);
  UpdateKpi;
  UpdateTags;
  RenderAll;
  UpdateStatus(Format('寿命形态 %s', [ComboProfile.Text]));
end;

procedure TMaintDeskForm.ComboFailureChange(Sender: TObject);
const
  Muls: array[0..3] of Double = (1.0, 1.5, 2.0, 3.0);
begin
  FScene.SetFailureMultiple(Muls[Max(0, Min(3, ComboFailure.ItemIndex))]);
  UpdateKpi;
  UpdateTags;
  RenderAll;
  UpdateStatus(Format('故障成本 %s', [ComboFailure.Text]));
end;

function TMaintDeskForm.ExportPolicy(const AFileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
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
    Lines.SaveToFile(AFileName, TEncoding.UTF8);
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
      UpdateStatus('已导出 ' + ExtractFileName(FileName))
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
end;

procedure TMaintDeskForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TMaintDeskForm.SavePreview(const AFileName: string): Boolean;
begin
  Result := False;
  if FLifeCanvas = nil then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  FLifeCanvas.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

function TMaintDeskForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := DemoCaptureWindow(Self, AFileName,
    DemoOutFile('capture', '.log'));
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

end.
