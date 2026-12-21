unit _302_PerformanceDeskScene;

{
  Demo _302 - Performance and attribution desk.

  Story: a fund ran 252 trading days against a benchmark.  It made 1.15 times
  the market's moves, added a small alpha, and took a seven day market shock in
  the middle of the year.  The year looks fine on the headline return and much
  worse on the drawdown, which is the point: drawdown is path dependent and
  volatility is not.

  Three panels, three questions a consultant actually asks:
    * cumulative wealth against the benchmark, with the drawdown peak and
      trough marked;
    * the underwater curve, because "how long were we down" is a different
      question from "how deep did it go";
    * Brinson attribution by sector, allocation / selection / interaction,
      closing exactly to the active return.

  Everything numeric comes from Z.Finance.Performance and Z.Industry.Common;
  this unit generates a deterministic synthetic year and lays out pixels.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Math, System.Classes, System.StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Finance.Performance;

type
  TPerformanceDeskScene = class
  private
    FSeed: Int64;
    FPort, FBench: TIndFloatArray;
    FStats: TIndPerfStats;
    FRel: TIndRelPerf;
    FBrinson: TIndBrinson;
    FSectorNames: array[0..2] of string;
    FWp, FWb, FRp, FRb: TIndFloatArray;
    FBenchTotal: Double;
    FUnderwaterDays: Integer;
    FChecks: TDemoChecks;
    FTraceFile: string;
    function NextUniform: Double;
    function NextGauss: Double;
    procedure ST(const Stage: string);
    procedure GenerateYear;
    procedure ComputeAttribution;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { Re-generates the same year with another seed. }
    procedure Resample(const ASeed: Int64);
    function Report: string;

    { Temperature first: the numbers the desk leads with. }
    property AnnualReturn: Double read FStats.AnnualReturn;
    property TotalReturn: Double read FStats.TotalReturn;
    property AnnualVol: Double read FStats.AnnualVol;
    property Sharpe: Double read FStats.Sharpe;
    property MaxDrawdown: Double read FStats.MaxDrawdown;
    property VaR95: Double read FStats.VaR95;
    property CVaR95: Double read FStats.CVaR95;
    property CVaR99: Double read FStats.CVaR99;
    property Calmar: Double read FStats.Calmar;
    property PeakIndex: Integer read FStats.PeakIndex;
    property TroughIndex: Integer read FStats.TroughIndex;
    property BenchTotal: Double read FBenchTotal;
    property UnderwaterDays: Integer read FUnderwaterDays;

    property Beta: Double read FRel.Beta;
    property Correlation: Double read FRel.Correlation;
    property TrackingError: Double read FRel.TrackingErrorAnnual;
    property InformationRatio: Double read FRel.InformationRatio;
    property ActiveReturnAnnual: Double read FRel.ActiveReturnAnnual;

    { Brinson closes to the active return; the table shows the three legs. }
    function SectorCount: Integer;
    function SectorName(const AIndex: Integer): string;
    function SectorAllocation(const AIndex: Integer): Double;
    function SectorSelection(const AIndex: Integer): Double;
    function SectorInteraction(const AIndex: Integer): Double;
    function SectorTotal(const AIndex: Integer): Double;
    property Allocation: Double read FBrinson.Allocation;
    property Selection: Double read FBrinson.Selection;
    property Interaction: Double read FBrinson.Interaction;
    property AttributionActive: Double read FBrinson.ActiveReturn;
    property AttributionResidual: Double read FBrinson.Residual;

    { Both charts paint into the rectangle they are handed: captions and the
      legend are real controls in the window. }
    procedure DrawWealth(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawUnderwater(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
  end;

implementation

const
  TradingDays = 252;
  RiskFreeAnnual = 0.030;
  FundBeta = 1.15;
  { Three percent a year of alpha on six percent of active risk: an
    information ratio near 0.5, which is what a real active mandate looks like
    when it is working.  A larger alpha would make the demo a fantasy. }
  FundAlphaDaily = 0.00012;
  BenchmarkDailyVol = 0.0088;
  IdioDailyVol = 0.0035;
  { A positive drift, so the year ends up ahead even after the seven day shock:
    the demo is about measuring the path, not about a losing fund. }
  BenchmarkDrift = 0.00095;
  ShockFirst = 118;
  ShockLast = 124;
  ShockDaily = -0.022;
  { Sector book: the fund overweights technology, the sector that rallied, but
    the published style example says allocation usually carries the day.  Here
    it does not: selection does, which is worth showing because it is the
    less common outcome. }
  TechWp = 0.42; TechWb = 0.30; TechRp = 0.240; TechRb = 0.180;
  ConsWp = 0.38; ConsWb = 0.45; ConsRp = 0.060; ConsRb = 0.050;
  HealthWp = 0.20; HealthWb = 0.25; HealthRp = 0.110; HealthRb = 0.090;

constructor TPerformanceDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261127;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TPerformanceDeskScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TPerformanceDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TPerformanceDeskScene.NextUniform: Double;
begin
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

function TPerformanceDeskScene.NextGauss: Double;
var
  I: Integer;
  Sum: Double;
begin
  { Irwin-Hall: twelve uniforms minus six is standard normal to three decimals
    and needs no transcendental function, so the series is reproducible. }
  Sum := 0;
  for I := 1 to 12 do
      Sum := Sum + NextUniform;
  Result := Sum - 6.0;
end;

procedure TPerformanceDeskScene.GenerateYear;
var
  I: Integer;
  RfDaily, Bench, Port: Double;
begin
  SetLength(FPort, TradingDays);
  SetLength(FBench, TradingDays);
  RfDaily := Power(1.0 + RiskFreeAnnual, 1.0 / TradingDays) - 1.0;
  for I := 0 to TradingDays - 1 do
    begin
      Bench := BenchmarkDrift + BenchmarkDailyVol * NextGauss;
      { One regime break in the middle of the year: seven consecutive down
        days.  This is what makes the drawdown chart and the volatility
        number disagree, and it is deliberate. }
      if (I >= ShockFirst) and (I <= ShockLast) then
          Bench := ShockDaily + 0.001 * NextGauss;
      Port := RfDaily + FundBeta * (Bench - RfDaily) + FundAlphaDaily
        + IdioDailyVol * NextGauss;
      FBench[I] := Bench;
      FPort[I] := Port;
    end;

  PerformanceStats(FPort, RiskFreeAnnual, 0.0, TradingDays, FStats);
  RelativePerformance(FPort, FBench, RiskFreeAnnual, TradingDays, FRel);

  { Two numbers the wealth table needs and the library does not report: what
    the benchmark compounded to, and how many days the fund spent below its own
    high-water mark.  Both are derived from the same series that is drawn. }
  Bench := 1.0;
  for I := 0 to TradingDays - 1 do
      Bench := Bench * (1.0 + FBench[I]);
  FBenchTotal := Bench - 1.0;

  FUnderwaterDays := 0;
  Bench := 1.0;
  Port := 1.0;
  for I := 0 to TradingDays - 1 do
    begin
      Port := Port * (1.0 + FPort[I]);
      if Port >= Bench then
          Bench := Port
      else
          Inc(FUnderwaterDays);
    end;

  ST(Format('year.ann=%s mdd=%s', [DemoNum(FStats.AnnualReturn * 100, 2),
    DemoNum(FStats.MaxDrawdown * 100, 2)]));
end;

procedure TPerformanceDeskScene.ComputeAttribution;
begin
  FSectorNames[0] := '科技';
  FSectorNames[1] := '消费';
  FSectorNames[2] := '医药';
  FWp := [TechWp, ConsWp, HealthWp];
  FWb := [TechWb, ConsWb, HealthWb];
  FRp := [TechRp, ConsRp, HealthRp];
  FRb := [TechRb, ConsRb, HealthRb];
  BrinsonAttribution(FSectorNames, FWp, FWb, FRp, FRb, FBrinson);
  ST(Format('attribution.active=%s residual=%s',
    [DemoNum(FBrinson.ActiveReturn * 100, 2), DemoNum(FBrinson.Residual, 10)]));
end;

procedure TPerformanceDeskScene.RunChecks;
var
  Closes, PathOk: Boolean;
begin
  FChecks.Check('stats-valid', FStats.Valid, FStats.Message);
  FChecks.Check('periods-252', FStats.Periods = TradingDays,
    Format('%d periods', [FStats.Periods]));
  FChecks.Check('vol-plausible', (FStats.AnnualVol > 0.08)
    and (FStats.AnnualVol < 0.25),
    Format('annual vol %s%%', [DemoNum(FStats.AnnualVol * 100, 2)]));
  FChecks.Check('sharpe-finite', (FStats.Sharpe > -1.0) and (FStats.Sharpe < 2.0),
    Format('sharpe %s at rf %s%%', [DemoNum(FStats.Sharpe, 2),
      DemoNum(RiskFreeAnnual * 100, 1)]));
  FChecks.Check('drawdown-deeper-than-ten', FStats.MaxDrawdown < -0.10,
    Format('mdd %s%%', [DemoNum(FStats.MaxDrawdown * 100, 2)]));
  FChecks.Check('drawdown-after-peak', FStats.TroughIndex > FStats.PeakIndex,
    Format('peak %d, trough %d', [FStats.PeakIndex, FStats.TroughIndex]));
  { Calmar is algebraically the annual return over the absolute drawdown; a
    mismatch means one of the two numbers was computed on a different series. }
  FChecks.CheckClose('calmar-is-return-over-mdd', FStats.Calmar,
    FStats.AnnualReturn / Abs(FStats.MaxDrawdown), 1E-9);
  FChecks.Check('year-ahead', FStats.AnnualReturn > 0,
    Format('annual %s%% after a %s%% drawdown',
      [DemoNum(FStats.AnnualReturn * 100, 2), DemoNum(FStats.MaxDrawdown * 100, 2)]));
  FChecks.Check('var-positive', FStats.VaR95 > 0,
    Format('95%% VaR %s%%', [DemoNum(FStats.VaR95 * 100, 2)]));
  FChecks.Check('cvar-covers-var', FStats.CVaR95 >= FStats.VaR95,
    Format('CVaR %s%% vs VaR %s%%', [DemoNum(FStats.CVaR95 * 100, 2),
      DemoNum(FStats.VaR95 * 100, 2)]));
  FChecks.Check('cvar-99-deeper', FStats.CVaR99 > FStats.CVaR95,
    Format('%s%% vs %s%%', [DemoNum(FStats.CVaR99 * 100, 2),
      DemoNum(FStats.CVaR95 * 100, 2)]));

  { The synthetic book was built with beta 1.15: a regression that returns
    something else means the factor exposure or the alignment is wrong. }
  FChecks.Check('beta-recovers-truth', Abs(FRel.Beta - FundBeta) < 0.12,
    Format('fitted beta %s against a generating %s',
      [DemoNum(FRel.Beta, 3), DemoNum(FundBeta, 2)]));
  FChecks.Check('correlation-high', FRel.Correlation > 0.85,
    Format('corr %s', [DemoNum(FRel.Correlation, 3)]));
  FChecks.Check('tracking-error-band', (FRel.TrackingErrorAnnual > 0.03)
    and (FRel.TrackingErrorAnnual < 0.15),
    Format('TE %s%%', [DemoNum(FRel.TrackingErrorAnnual * 100, 2)]));
  FChecks.Check('information-ratio-finite',
    (FRel.InformationRatio > -1.0) and (FRel.InformationRatio < 2.0),
    Format('IR %s on active %s%%', [DemoNum(FRel.InformationRatio, 2),
      DemoNum(FRel.ActiveReturnAnnual * 100, 2)]));

  FChecks.Check('brinson-valid', FBrinson.Valid, FBrinson.Message);
  FChecks.CheckClose('brinson-closes', FBrinson.Residual, 0.0, 1E-12);
  { Published arithmetic for this book: allocation 1.36, selection 2.75,
    interaction 0.55, active 4.66 points. }
  FChecks.CheckClose('brinson-allocation', FBrinson.Allocation, 0.0136, 1E-12);
  FChecks.CheckClose('brinson-selection', FBrinson.Selection, 0.0275, 1E-12);
  FChecks.CheckClose('brinson-interaction', FBrinson.Interaction, 0.0055, 1E-12);
  FChecks.CheckClose('brinson-active', FBrinson.ActiveReturn, 0.0466, 1E-12);
  FChecks.Check('selection-beat-allocation',
    FBrinson.Selection > FBrinson.Allocation,
    Format('selection %s vs allocation %s points',
      [DemoNum(FBrinson.Selection * 100, 2), DemoNum(FBrinson.Allocation * 100, 2)]));

  { Two invariants that must hold whatever the data did: the drawdown is a
    loss, and the attribution closes to the active return.  A demo that only
    checks its own happy path would not catch a sign error. }
  Closes := Abs(FBrinson.Allocation + FBrinson.Selection
    + FBrinson.Interaction - FBrinson.ActiveReturn) < 1E-9;
  PathOk := (FStats.MaxDrawdown <= 0) and (FStats.PeakIndex < FStats.TroughIndex);
  FChecks.Check('invariants-hold', PathOk and Closes,
    Format('mdd %s, closed attribution %s',
      [DemoNum(FStats.MaxDrawdown * 100, 2), BoolToStr(Closes, True)]));
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TPerformanceDeskScene.Prepare;
begin
  ST('prepare.year.begin');
  GenerateYear;
  ST('prepare.year.done');
  ComputeAttribution;
  ST('prepare.attribution.done');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------- accessors }

function TPerformanceDeskScene.SectorCount: Integer;
begin
  Result := Length(FSectorNames);
end;

function TPerformanceDeskScene.SectorName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex < Length(FSectorNames)) then
      Result := FSectorNames[AIndex]
  else
      Result := '';
end;

function TPerformanceDeskScene.SectorAllocation(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < 3) then
      Result := FBrinson.Segments[AIndex].Allocation
  else
      Result := 0;
end;

function TPerformanceDeskScene.SectorSelection(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < 3) then
      Result := FBrinson.Segments[AIndex].Selection
  else
      Result := 0;
end;

function TPerformanceDeskScene.SectorInteraction(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < 3) then
      Result := FBrinson.Segments[AIndex].Interaction
  else
      Result := 0;
end;

function TPerformanceDeskScene.SectorTotal(const AIndex: Integer): Double;
begin
  Result := SectorAllocation(AIndex) + SectorSelection(AIndex)
    + SectorInteraction(AIndex);
end;

{ ------------------------------------------------------------------- charts }

procedure TPerformanceDeskScene.DrawWealth(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, PX, PY, PW, PH: Integer;
  MinW, MaxW, W0, W1, Lo, Hi: Double;
  CurveP, CurveB: TIndFloatArray;
  X1, Y1, X2, Y2, PeakY, TroughY: Double;
  Top, Bot: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  SetLength(CurveP, TradingDays);
  SetLength(CurveB, TradingDays);
  W0 := 100.0;
  W1 := 100.0;
  MinW := 100.0;
  MaxW := 100.0;
  for I := 0 to TradingDays - 1 do
    begin
      W0 := W0 * (1.0 + FPort[I]);
      W1 := W1 * (1.0 + FBench[I]);
      CurveP[I] := W0;
      CurveB[I] := W1;
      MinW := Min(MinW, Min(W0, W1));
      MaxW := Max(MaxW, Max(W0, W1));
    end;

  { The hero chart gets the whole width, so the plot is inset more than the
    small cards in the earlier demos: the value labels sit in their own margin
    and the day marks under the axis. }
  PX := X + 66;
  PY := Y + 14;
  PW := W - 88;
  PH := H - 62;
  if (PW < 80) or (PH < 60) then
      Exit;

  if MaxW - MinW < 1 then
      MaxW := MinW + 1;
  Lo := MinW - (MaxW - MinW) * 0.08;
  Hi := MaxW + (MaxW - MinW) * 0.08;

  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 6, 4);
  Canvas.DrawText(DemoNum(Lo, 0), PX - 52, PY + PH - 6, 8, VDemoMuted);
  Canvas.DrawText(DemoNum(Hi, 0), PX - 52, PY - 2, 8, VDemoMuted);

  { Day marks: without them the reader cannot tell the shock from the recovery. }
  for I := 0 to 4 do
      Canvas.DrawText(IntToStr(I * (TradingDays - 1) div 4),
        PX + PW * I / 4 - 8, PY + PH + 6, 8, VDemoMuted);

  { Shade the drawdown window first, under both curves, so the reader can see
    where the red segment of the underwater chart comes from. }
  if (FStats.PeakIndex >= 0) and (FStats.TroughIndex > FStats.PeakIndex) then
    begin
      Top := PY;
      Bot := PY + PH;
      Canvas.FillRect(PX + PW * FStats.PeakIndex / (TradingDays - 1), Top,
        PX + PW * FStats.TroughIndex / (TradingDays - 1), Bot, $00332A22);
    end;

  for I := 0 to TradingDays - 2 do
    begin
      X1 := PX + PW * I / (TradingDays - 1);
      X2 := PX + PW * (I + 1) / (TradingDays - 1);
      Y1 := PY + PH - PH * (CurveB[I] - Lo) / (Hi - Lo);
      Y2 := PY + PH - PH * (CurveB[I + 1] - Lo) / (Hi - Lo);
      Canvas.LineF(X1, Y1, X2, Y2, VDemoMuted, False);
      Y1 := PY + PH - PH * (CurveP[I] - Lo) / (Hi - Lo);
      Y2 := PY + PH - PH * (CurveP[I + 1] - Lo) / (Hi - Lo);
      Canvas.LineF(X1, Y1, X2, Y2, VDemoBlue, False);
    end;

  if (FStats.PeakIndex >= 0) and (FStats.TroughIndex >= 0) then
    begin
      PeakY := PY + PH - PH * (CurveP[FStats.PeakIndex] - Lo) / (Hi - Lo);
      TroughY := PY + PH - PH * (CurveP[FStats.TroughIndex] - Lo) / (Hi - Lo);
      Canvas.LineF(PX + PW * FStats.PeakIndex / (TradingDays - 1), PeakY,
        PX + PW * FStats.TroughIndex / (TradingDays - 1), TroughY,
        VDemoRed, False);
    end;
end;

procedure TPerformanceDeskScene.DrawUnderwater(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, PX, PY, PW, PH: Integer;
  Wealth, Peak, DD, Y0, Y1, X0, X1, PlotMax: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 16;
  PY := Y + 18;
  PW := W - 32;
  PH := H - 58;
  if (PW < 60) or (PH < 50) then
      Exit;
  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 2);
  Canvas.DrawText('0%', PX + 2, PY - 14, 9, VDemoMuted);

  Wealth := 1.0;
  Peak := 1.0;
  PlotMax := Max(0.01, Abs(FStats.MaxDrawdown));
  for I := 0 to TradingDays - 2 do
    begin
      Wealth := Wealth * (1.0 + FPort[I]);
      if Wealth > Peak then
          Peak := Wealth;
      DD := Wealth / Peak - 1.0;
      { The zero line is at PY and depth grows downward: DD is negative, so
        the sign is flipped before it is turned into pixels. }
      Y0 := PY - PH * (DD / PlotMax);
      X0 := PX + PW * I / (TradingDays - 1);
      X1 := PX + PW * (I + 1) / (TradingDays - 1);
      Y1 := PY - PH * (DD / PlotMax);
      if DD < -1E-9 then
          Canvas.FillRect(X0, PY, X1, Y1, VDemoRed);
      Canvas.LineF(X0, Y0, X1, Y1, VDemoRed, False);
    end;

  Canvas.DrawText(DemoNum(FStats.MaxDrawdown * 100, 1) + '%',
    PX + 2, PY + PH - 4, 9, VDemoMuted);
end;

procedure TPerformanceDeskScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed;
  Prepare;
end;

function TPerformanceDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
