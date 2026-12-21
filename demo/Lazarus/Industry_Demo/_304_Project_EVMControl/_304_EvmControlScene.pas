unit _304_EvmControlScene;

{
  Demo _304 - earned value and critical path control desk.

  Story: a ten month build reviewed at the end of month four.  The plan said
  400k of work should be done; 350k is done and 380k has been spent.  That is
  50k behind schedule and 30k over budget, and the forecast says the overrun
  gets worse rather than better, which is what a CPI below one means.

  Two plots, one table, four questions:
    * the curves - did the plan slip, and did the money run ahead of the work;
    * the forecast - what will this finish at, and which forecast method is
      being quoted, because BAC/CPI and the composite differ;
    * the network - which activity has float and which one has none, because
      float is the difference between a delay and a claim.

  This unit owns the numbers and paints the two plots.  Each paint entry point
  is handed the rectangle of its own paint box (X, Y, W, H), so a resize only
  re-scales a plot instead of re-laying a page wide poster.

  All arithmetic comes from Z.Project.EVM; this unit only draws.
}

{$mode delphi}{$H+}

{ Ported from S:\Industry_Demo\_304_Project_EVMControl\_304_EvmControlScene.pas
  for Lazarus 4.8 / FPC 3.2.2.  The model and both plots are unchanged; the
  Delphi namespace prefixes are gone and three expected values in RunChecks are
  written with integer operands, because a real literal in FPC is typed as the
  smallest type that holds it exactly - `350 / 380.0` is a Single division and
  differs from the Double the library computes by 2e-8, which is far outside the
  1e-12 tolerance those checks assert. }

interface

uses
  SysUtils, Math, Classes, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Project.EVM;

type
  TEvmControlScene = class
  private
    FPV, FEV, FAC: TIndFloatArray;
    FBasePV: TIndFloatArray;
    FEvm: TIndEVM;
    FSched: TIndSchedule;
    FDurations: TIndFloatArray;
    FDeps: TIndDeps;
    FNames: array[0..4] of string;
    FBac: Double;
    FDataIndex: Integer;
    FMethod: Integer;
    FCriticalCount: Integer;
    FRngState: Int64;
    FBaseline: Boolean;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    function Rand01: Double;
    procedure LoadNetwork;
    procedure LoadBaseline;
    procedure ComputeEvm;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    procedure Resample(const ASeed: Int64);
    procedure SetDataIndex(const AIndex: Integer);
    procedure SetMethod(const AMethod: Integer);
    procedure DrawCurves(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);
    procedure DrawGantt(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);
    function Report: string;
    { Read only view used by the window. }
    function Bac: Double;
    function DataMonth: Integer;
    function MethodIndex: Integer;
    function MethodName: string;
    function CurveMonth(const AIndex: Integer): Integer;
    function CurvePv(const AIndex: Integer): Double;
    function CurveEv(const AIndex: Integer): Double;
    function CurveAc(const AIndex: Integer): Double;
    function Sv: Double;
    function Cv: Double;
    function Spi: Double;
    function Cpi: Double;
    function EacAtCpi: Double;
    function EacComposite: Double;
    function EacView: Double;
    function EtcView: Double;
    function VacView: Double;
    function Tcpi: Double;
    function ProjectDuration: Double;
    function CriticalCount: Integer;
    function ActivityCount: Integer;
    function ActivityName(const AIndex: Integer): string;
    function ActivityEs(const AIndex: Integer): Double;
    function ActivityEf(const AIndex: Integer): Double;
    function ActivityLF(const AIndex: Integer): Double;
    function ActivityFloat(const AIndex: Integer): Double;
    function ActivityCritical(const AIndex: Integer): Boolean;
    function FloatProcure: Double;
  end;

implementation

const
  BudgetAtCompletion = 1000.0;
  Months = 10;
  { Focus month is index 3, i.e. the end of month four: PV 400, EV 350, AC 380
    against a BAC of 1000.  The baseline below is what the checks assert, so it
    must not move when the user resamples or picks another data date. }
  FocusIndex = 3;
  BaseSeed = 20261204;
  BasePv: array[0..Months - 1] of Double =
    (55, 150, 270, 400, 530, 660, 780, 870, 940, 1000);
  { The earned value lags the plan from month two on, and the cost line sits
    above both: this is the story, and the window opens on it. }
  BaseEv: array[0..Months - 1] of Double =
    (50, 140, 250, 350, 460, 570, 675, 770, 855, 930);
  BaseAc: array[0..Months - 1] of Double =
    (60, 155, 290, 380, 505, 630, 760, 880, 990, 1105);

constructor TEvmControlScene.Create(const ATraceFile: string = '');
var
  I: Integer;
begin
  inherited Create;
  FTraceFile := ATraceFile;
  FChecks := TDemoChecks.Create;
  SetLength(FBasePV, Months);
  for I := 0 to Months - 1 do
      FBasePV[I] := BasePv[I];
  FBac := BudgetAtCompletion;
  FDataIndex := FocusIndex;
  FMethod := 0;
  ST('ctor.done');
end;

destructor TEvmControlScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TEvmControlScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

{ A local linear congruential generator: the demo needs a repeatable resample,
  not a good one, and keeping it here means the same seed gives the same
  numbers on every platform. }
function TEvmControlScene.Rand01: Double;
begin
  FRngState := (FRngState * 1103515245 + 12345) and $7FFFFFFF;
  Result := FRngState / 2147483648.0;
end;

procedure TEvmControlScene.LoadNetwork;
var
  I: Integer;
begin
  { Five activities, finish to start: design, then procurement and civil works
    in parallel, then install after both, then commissioning. }
  FNames[0] := 'A 设计';
  FNames[1] := 'B 采购';
  FNames[2] := 'C 土建';
  FNames[3] := 'D 安装';
  FNames[4] := 'E 调试';
  FDurations := [5, 3, 4, 2, 3];
  SetLength(FDeps, 5);
  SetLength(FDeps[0], 0);
  FDeps[1] := [0];
  FDeps[2] := [0];
  FDeps[3] := [1, 2];
  SetLength(FDeps[4], 1);
  FDeps[4][0] := 3;
  if CriticalPath(FDurations, FDeps, FSched) then
    begin
      FCriticalCount := 0;
      for I := 0 to High(FSched.Critical) do
          if FSched.Critical[I] then
              Inc(FCriticalCount);
    end
  else
    FCriticalCount := 0;
end;

procedure TEvmControlScene.LoadBaseline;
var
  I: Integer;
begin
  { The first picture is the documented case, not a random one: a demo whose
    opening numbers change every run cannot be talked about in a review.  The
    button moves it to seeded data; the checks still assert these literals. }
  FBac := BudgetAtCompletion;
  SetLength(FPV, Months);
  SetLength(FEV, Months);
  SetLength(FAC, Months);
  for I := 0 to Months - 1 do
    begin
      FPV[I] := BasePv[I];
      FEV[I] := BaseEv[I];
      FAC[I] := BaseAc[I];
    end;
  FBaseline := True;
  ComputeEvm;
end;

procedure TEvmControlScene.ComputeEvm;
begin
  EVMStatus(FBac, FPV[FDataIndex], FEV[FDataIndex], FAC[FDataIndex], FEvm);
end;

procedure TEvmControlScene.Resample(const ASeed: Int64);
var
  I: Integer;
  PlanFactor, Lag, CostFactor, Jitter: Double;
begin
  { The plan shape stays an S curve; the seed moves three things that a project
    manager actually argues about - how big the plan is, how far earned value
    lags it, and how much the spend runs ahead of the work. }
  FRngState := ASeed mod 2147483647;
  if FRngState <= 0 then
      FRngState := 1;
  PlanFactor := 0.88 + 0.28 * Rand01;
  Lag := 0.05 + 0.17 * Rand01;
  CostFactor := 1.02 + 0.17 * Rand01;

  FBac := Round(FBasePV[Months - 1] * PlanFactor);
  SetLength(FPV, Months);
  SetLength(FEV, Months);
  SetLength(FAC, Months);
  for I := 0 to Months - 1 do
    begin
      Jitter := 0.985 + 0.03 * Rand01;
      FPV[I] := FBasePV[I] * PlanFactor * Jitter;
      { Earned value lags the plan from the first month on, and the lag is
        allowed to breathe month by month so the curves are not parallel. }
      FEV[I] := FPV[I] * (1 - Lag) * (0.99 + 0.02 * Rand01);
      FAC[I] := FEV[I] * CostFactor * (0.99 + 0.02 * Rand01);
    end;
  { The curve is a cumulative spend, so it has to climb; a jitter that made a
    later month smaller than an earlier one would draw a broken S curve. }
  for I := 1 to Months - 1 do
    begin
      if FPV[I] <= FPV[I - 1] then
          FPV[I] := FPV[I - 1] + 1;
      if FEV[I] <= FEV[I - 1] then
          FEV[I] := FEV[I - 1] + 1;
      if FAC[I] <= FAC[I - 1] then
          FAC[I] := FAC[I - 1] + 1;
    end;
  { The budget at completion is the plan's own end point, so a resample moves
    the budget too - a forecast that ignores that would compare to a stale BAC. }
  FBac := FPV[Months - 1];
  if FBac < 100 then
      FBac := 100;
  FBaseline := False;
  ComputeEvm;
end;

procedure TEvmControlScene.SetDataIndex(const AIndex: Integer);
begin
  if AIndex < 0 then
      FDataIndex := 0
  else if AIndex > Months - 1 then
      FDataIndex := Months - 1
  else
      FDataIndex := AIndex;
  ComputeEvm;
end;

procedure TEvmControlScene.SetMethod(const AMethod: Integer);
begin
  if AMethod = 1 then
      FMethod := 1
  else
      FMethod := 0;
end;

procedure TEvmControlScene.RunChecks;
var
  Bad: TIndSchedule;
  BadDeps: TIndDeps;
  Base: TIndEVM;
  I: Integer;
  Monotone: Boolean;
begin
  { The baseline is computed here from literals, not from the live curves, so
    the acceptance numbers do not depend on what the user clicked. }
  EVMStatus(BudgetAtCompletion, 400, 350, 380, Base);
  FChecks.Check('evm-valid', Base.Valid, Base.Message);
  FChecks.CheckClose('evm-sv', Base.SV, -50, 1E-12);
  FChecks.CheckClose('evm-cv', Base.CV, -30, 1E-12);
  FChecks.CheckClose('evm-spi', Base.SPI, 0.875, 1E-12);
  { Integer operands below, not `380.0`: FPC types a real literal as the
    smallest real type that holds it exactly, so `350 / 380.0` is a Single
    division (0.921052634700000) while the library divides two Doubles
    (0.921052631578947).  With both operands integer the division is Double and
    the 1e-12 tolerance means what it says.  Delphi evaluates the same source in
    Extended, which is why the original literals were safe there. }
  FChecks.CheckClose('evm-cpi', Base.CPI, 350 / 380, 1E-12);
  FChecks.CheckClose('evm-eac-at-cpi', Base.EACAtCPI,
    BudgetAtCompletion / (350 / 380), 1E-9);
  FChecks.CheckClose('evm-eac-composite', Base.EACComposite,
    380 + 650 / (0.875 * (350 / 380)), 1E-9);
  FChecks.CheckClose('evm-tcpi', Base.TCPI, 650 / 620, 1E-9);
  { The forecast must be internally consistent; this is the check that catches
    a typed-in EAC. }
  FChecks.CheckClose('evm-forecast-closes', Base.AC + Base.ETC,
    Base.EACComposite, 1E-9);
  FChecks.Check('evm-over-budget', Base.EACComposite > BudgetAtCompletion,
    Format('EAC %s against BAC %s', [DemoNum(Base.EACComposite, 1),
      DemoNum(BudgetAtCompletion, 1)]));
  FChecks.Check('evm-behind-schedule', Base.SPI < 1.0,
    'SPI ' + DemoNum(Base.SPI, 3));

  FChecks.Check('cpm-valid', FSched.Valid, FSched.Message);
  FChecks.CheckClose('cpm-duration', FSched.ProjectDuration, 14, 1E-12);
  FChecks.CheckClose('cpm-float-b', FSched.TotalFloat[1], 1, 1E-12);
  FChecks.CheckClose('cpm-float-c', FSched.TotalFloat[2], 0, 1E-12);
  FChecks.Check('cpm-design-critical', FSched.Critical[0]);
  FChecks.Check('cpm-procure-slack', not FSched.Critical[1]);
  FChecks.Check('cpm-install-critical', FSched.Critical[3]);
  FChecks.Check('cpm-sane', (FSched.ProjectDuration > 0)
    and (FSched.TotalFloat[1] > 0),
    Format('%s days, float %s', [DemoNum(FSched.ProjectDuration, 0),
      DemoNum(FSched.TotalFloat[1], 0)]));

  { A loop must be refused, not relaxed into a plausible looking schedule.
    The dependency lists are rebuilt as a fresh copy: assigning a dynamic array
    shares it, so editing BadDeps in place would edit the real network. }
  SetLength(BadDeps, 5);
  SetLength(BadDeps[0], 1);
  BadDeps[0][0] := 4;
  SetLength(BadDeps[1], 1);
  BadDeps[1][0] := 0;
  SetLength(BadDeps[2], 1);
  BadDeps[2][0] := 0;
  SetLength(BadDeps[3], 2);
  BadDeps[3][0] := 1;
  BadDeps[3][1] := 2;
  SetLength(BadDeps[4], 1);
  BadDeps[4][0] := 3;
  FChecks.Check('cpm-rejects-cycle', not CriticalPath(FDurations, BadDeps, Bad),
    'A waits on E, E on D, D on B and C, B and C on A');

  FChecks.CheckClose('delay-damages-capped', DelayDamages(40, 8, 0.05, 1000),
    50, 1E-9);
  { 12 days at 8 is 96, which is under the 5 percent cap of a 10000 contract
    but over the cap of a 1000 one: the two checks above and below this line
    cover both branches of the minimum. }
  FChecks.CheckClose('delay-damages-linear', DelayDamages(12, 8, 0.05, 10000),
    96, 1E-9);
  FChecks.CheckClose('retention', RetentionAmount(1000, 0.05), 50, 1E-9);

  { Live curve sanity: whatever the seed produced, the budget has to cover the
    plan and the cumulative spend has to climb. }
  FChecks.Check('curve-bac-covers-plan', FBac + 1E-6 >= FPV[Months - 1],
    Format('BAC %s, final PV %s', [DemoNum(FBac, 0),
      DemoNum(FPV[Months - 1], 0)]));
  Monotone := True;
  for I := 1 to Months - 1 do
      if (FPV[I] < FPV[I - 1]) or (FAC[I] < FAC[I - 1]) then
          Monotone := False;
  FChecks.Check('curve-monotone', Monotone, 'PV and AC never fall');

  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TEvmControlScene.Prepare;
begin
  ST('prepare.network.begin');
  LoadNetwork;
  ST('prepare.network.done');
  ST('prepare.data.begin');
  LoadBaseline;
  ST('prepare.data.done');
  ST('prepare.checks.begin');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------------- curves }

procedure TEvmControlScene.DrawCurves(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, I: Integer;
  Hi, DataX: Double;

  procedure Plot(const Series: TIndFloatArray; const Col: TRColor);
  var
    K: Integer;
    X1, Y1, X2, Y2: Double;
  begin
    for K := 0 to Months - 2 do
      begin
        X1 := PX + PW * K / (Months - 1);
        X2 := PX + PW * (K + 1) / (Months - 1);
        Y1 := PY + PH - PH * Series[K] / Hi;
        Y2 := PY + PH - PH * Series[K + 1] / Hi;
        Canvas.LineF(X1, Y1, X2, Y2, Col, False);
      end;
  end;

begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 50;
  PY := Y + 16;
  PW := W - 68;
  PH := H - 84;
  if (PW < 60) or (PH < 40) then
      Exit;

  Hi := 0;
  for I := 0 to Months - 1 do
    begin
      Hi := Max(Hi, Max(FPV[I], Max(FEV[I], FAC[I])));
    end;
  Hi := Hi * 1.08;
  if Hi <= 0 then
      Exit;

  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 3);
  Canvas.DrawText(DemoNum(Hi, 0), PX - 42, PY - 4, 10, VDemoMuted);
  { Two axes meet at the bottom left corner, so the spend zero and the month
    zero need separate offsets: printing them both at PX-10 produced two "0"s
    on top of each other. }
  Canvas.DrawText('0', PX - 26, PY + PH + 4, 10, VDemoMuted);
  Canvas.DrawText('1', PX - 6, PY + PH + 18, 10, VDemoMuted);
  Canvas.DrawText(IntToStr(Months), PX + PW - 14, PY + PH + 18, 10, VDemoMuted);
  Canvas.DrawText('月末', PX + PW - 52, PY + PH + 34, 9, VDemoMuted);

  Plot(FPV, VDemoMuted);
  Plot(FEV, VDemoBlue);
  Plot(FAC, VDemoRed);

  { The data date is a vertical rule: everything to its right is still a plan,
    and drawing that boundary is the difference between reporting and
    predicting. }
  DataX := PX + PW * FDataIndex / (Months - 1);
  Canvas.LineF(DataX, PY - 8, DataX, PY + PH + 4, VDemoAmber, False);
  Canvas.DrawText('数据日期', DataX - 28, PY - 22, 10, VDemoAmber);

  { Hand drawn legend: three short rules with their labels, because the reader
    has to map a colour to a curve before any of the numbers matter. }
  Canvas.FillRect(X + 14, Y + H - 44, X + 40, Y + H - 40, VDemoMuted);
  Canvas.DrawText('计划 PV', X + 46, Y + H - 50, 10, VDemoMuted);
  Canvas.FillRect(X + 122, Y + H - 44, X + 148, Y + H - 40, VDemoBlue);
  Canvas.DrawText('挣值 EV', X + 154, Y + H - 50, 10, VDemoMuted);
  Canvas.FillRect(X + 230, Y + H - 44, X + 256, Y + H - 40, VDemoRed);
  Canvas.DrawText('实际 AC', X + 262, Y + H - 50, 10, VDemoMuted);

  Canvas.DrawText(Format('第 %d 个月末：PV %s，EV %s，AC %s ／ SV %s，CV %s',
    [FDataIndex + 1, DemoNum(FPV[FDataIndex], 0), DemoNum(FEV[FDataIndex], 0),
     DemoNum(FAC[FDataIndex], 0), DemoNum(FEvm.SV, 0),
     DemoNum(FEvm.CV, 0)]), X + 14, Y + H - 28, 10, VDemoMuted);
end;

{ -------------------------------------------------------------------- gantt }

procedure TEvmControlScene.DrawGantt(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, RowH, I, Day: Integer;
  DayW, BarY, X1, X2, FloatX: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 88;
  PY := Y + 16;
  PW := W - 108;
  if (PW < 80) or (H < 120) then
      Exit;
  RowH := (H - 52) div 5;
  if RowH < 24 then
      RowH := 24;
  if FSched.ProjectDuration <= 0 then
      Exit;
  DayW := PW / FSched.ProjectDuration;

  { Day grid every two days, with 0, 7 and the finish labelled: enough to read
    a bar, not so much that the axis becomes the picture. }
  Day := 0;
  while Day <= Round(FSched.ProjectDuration) do
    begin
      Canvas.LineF(PX + Day * DayW, PY - 6, PX + Day * DayW,
        PY + RowH * 5, VDemoGrid, False);
      if (Day = 0) or (Day = 7) or (Day = Round(FSched.ProjectDuration)) then
          Canvas.DrawText(IntToStr(Day) + ' 天', PX + Day * DayW - 8,
            PY + RowH * 5 + 4, 9, VDemoMuted);
      Inc(Day, 2);
    end;

  for I := 0 to 4 do
    begin
      Canvas.DrawText(FNames[I], X + 10, Round(PY + I * RowH + RowH / 2) - 8,
        10, VDemoText);
      BarY := PY + I * RowH + (RowH - 16) / 2;
      X1 := PX + FSched.ES[I] * DayW;
      X2 := PX + FSched.EF[I] * DayW;

      { The bar is the work; the amber rule after it is the float, drawn to LF
        so a one day float is one day wide on the same scale as the work. }
      if FSched.Critical[I] then
          Canvas.FillRect(Round(X1), Round(BarY), Round(X2), Round(BarY + 16),
            VDemoRed)
      else
          Canvas.FillRect(Round(X1), Round(BarY), Round(X2), Round(BarY + 16),
            VDemoBlue);
      FloatX := PX + FSched.LF[I] * DayW;
      if FloatX > X2 + 1 then
        begin
          Canvas.LineF(X2, BarY + 8, FloatX, BarY + 8, VDemoAmber, False);
          { Format, not '...' + string + '...': concatenating a literal with an
            AnsiString result makes fpc widen the literal to UnicodeString and warn
            about the conversion back. }
          Canvas.DrawText(Format('机动 %s 天', [DemoNum(FSched.TotalFloat[I], 0)]),
            Round(FloatX) + 4, Round(BarY + 10), 9, VDemoAmber);
        end;
      Canvas.DrawText(Format('%s~%s 天', [DemoNum(FSched.ES[I], 0),
        DemoNum(FSched.EF[I], 0)]), Round(X1) + 4, Round(BarY - 14), 9,
        VDemoMuted);
    end;

  Canvas.DrawText(Format('全部 %s 天，%d/%d 项关键活动 ／ 红=关键，蓝=有机动，'
    + '橙线=机动时间', [DemoNum(FSched.ProjectDuration, 0), FCriticalCount,
    Length(FDurations)]), X + 14, Y + H - 22, 10, VDemoMuted);
end;

{ --------------------------------------------------------------------- view }

function TEvmControlScene.Bac: Double;
begin
  Result := FBac;
end;

function TEvmControlScene.DataMonth: Integer;
begin
  Result := FDataIndex + 1;
end;

function TEvmControlScene.MethodIndex: Integer;
begin
  Result := FMethod;
end;

function TEvmControlScene.MethodName: string;
begin
  if FMethod = 1 then
      Result := 'BAC/CPI'
  else
      Result := '复合';
end;

function TEvmControlScene.CurveMonth(const AIndex: Integer): Integer;
begin
  Result := AIndex + 1;
end;

function TEvmControlScene.CurvePv(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Months) then
      Result := FPV[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.CurveEv(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Months) then
      Result := FEV[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.CurveAc(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Months) then
      Result := FAC[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.Sv: Double;
begin
  Result := FEvm.SV;
end;

function TEvmControlScene.Cv: Double;
begin
  Result := FEvm.CV;
end;

function TEvmControlScene.Spi: Double;
begin
  Result := FEvm.SPI;
end;

function TEvmControlScene.Cpi: Double;
begin
  Result := FEvm.CPI;
end;

function TEvmControlScene.EacAtCpi: Double;
begin
  Result := FEvm.EACAtCPI;
end;

function TEvmControlScene.EacComposite: Double;
begin
  Result := FEvm.EACComposite;
end;

function TEvmControlScene.EacView: Double;
begin
  if FMethod = 1 then
      Result := FEvm.EACAtCPI
  else
      Result := FEvm.EACComposite;
end;

function TEvmControlScene.EtcView: Double;
begin
  Result := EacView - FEvm.AC;
end;

function TEvmControlScene.VacView: Double;
begin
  Result := FBac - EacView;
end;

function TEvmControlScene.Tcpi: Double;
begin
  Result := FEvm.TCPI;
end;

function TEvmControlScene.ProjectDuration: Double;
begin
  Result := FSched.ProjectDuration;
end;

function TEvmControlScene.CriticalCount: Integer;
begin
  Result := FCriticalCount;
end;

function TEvmControlScene.ActivityCount: Integer;
begin
  Result := Length(FDurations);
end;

function TEvmControlScene.ActivityName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= High(FNames)) then
      Result := FNames[AIndex]
  else
      Result := '';
end;

function TEvmControlScene.ActivityEs(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= High(FSched.ES)) then
      Result := FSched.ES[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.ActivityEf(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= High(FSched.EF)) then
      Result := FSched.EF[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.ActivityLF(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= High(FSched.LF)) then
      Result := FSched.LF[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.ActivityFloat(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= High(FSched.TotalFloat)) then
      Result := FSched.TotalFloat[AIndex]
  else
      Result := 0;
end;

function TEvmControlScene.ActivityCritical(const AIndex: Integer): Boolean;
begin
  if (AIndex >= 0) and (AIndex <= High(FSched.Critical)) then
      Result := FSched.Critical[AIndex]
  else
      Result := False;
end;

function TEvmControlScene.FloatProcure: Double;
begin
  Result := ActivityFloat(1);
end;

function TEvmControlScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
