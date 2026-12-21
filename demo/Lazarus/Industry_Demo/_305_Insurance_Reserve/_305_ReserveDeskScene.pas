unit _305_ReserveDeskScene;

{
  Demo _305 - non life reserving desk.

  Story: five accident years, five development periods, cumulative paid loss.
  The oldest year is fully developed; the youngest has one year of payments and
  four years still to come.  The chain ladder turns that triangle into an
  ultimate per year and an IBNR per year, and the IBNR is the number the
  balance sheet needs.

  Two plots and two tables, four questions:
    * the triangle - how much of each year has actually been paid;
    * the stack - paid plus IBNR per accident year, because the reserve is the
      amber part, not one total at the bottom;
    * the ratios - loss, expense and combined against the 100 percent rule;
    * the sensitivity - a five percent development load, because a reserve that
      cannot be moved by a scenario is not an estimate, it is a wish.

  This unit owns the numbers and paints the two plots; the window owns the
  grids.  Each paint entry point is handed the rectangle of its own paint box,
  so a resize re-scales a plot instead of re-laying a page wide poster.

  All arithmetic comes from Z.Insurance.Actuarial; this unit only draws.

  Port notes (305):
    * the delphi mode directive replaces the Delphi-only FPC_DELPHI_MODE define and the
      System.* prefixes are dropped - fpc has no dotted RTL namespace;
    * the expected ratios are written as integer ratios (845 / 565, 620 / 1000)
      rather than as decimals: fpc gives a real literal the smallest type that
      holds it exactly, so 565.0 is a Single and 565.0 would make factor-1
      differ from the Double the library returns by 8E-8, which fails the 1E-9
      check.  See Porting_KB 06 #13.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Insurance.Actuarial;

type
  TReserveDeskScene = class
  private
    FTriangle: TIndTriangle;
    FReserve: TIndReserve;
    FYears: array[0..4] of string;
    FMaxCell: Double;
    FLossRatio, FExpenseRatio, FCombined, FRenewal: Double;
    FSens: Double;
    FRngState: Int64;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    function Rand01: Double;
    procedure LoadBaseTriangle;
    procedure Recompute;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    procedure Resample(const ASeed: Int64);
    procedure SetSensitivity(const AValue: Double);
    procedure DrawUltimate(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);
    procedure DrawRatio(const Canvas: TLearnCanvas;
      const X, Y, W, H: Integer);
    function Report: string;
    { Read only view used by the window. }
    function YearName(const AIndex: Integer): string;
    function YearCount: Integer;
    function PeriodCount: Integer;
    function TriangleValue(const AYear, APeriod: Integer): Double;
    function HasCell(const AYear, APeriod: Integer): Boolean;
    function MaxCellValue: Double;
    function Factor(const AIndex: Integer): Double;
    function LatestPaid(const AYear: Integer): Double;
    function Ibnr(const AYear: Integer): Double;
    function Ultimate(const AYear: Integer): Double;
    function AdjIbnr(const AYear: Integer): Double;
    function AdjUltimate(const AYear: Integer): Double;
    function TotalPaid: Double;
    function TotalIbnrBase: Double;
    function TotalIbnrAdj: Double;
    function TotalUltimateAdj: Double;
    function IbnrShare: Double;
    function LossRatioValue: Double;
    function ExpenseRatioValue: Double;
    function CombinedValue: Double;
    function RenewalValue: Double;
    function Sensitivity: Double;
    function SensitivityName: string;
    function DeductibleLoss: Double;
  end;

implementation

const
  EarnedPremium = 1000.0;
  IncurredLosses = 620.0;
  UnderwritingExpenses = 270.0;
  SeverityMean = 1000.0;
  Deductible = 500.0;
  Years = 5;
  Periods = 5;

constructor TReserveDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  FChecks := TDemoChecks.Create;
  FSens := 0;
  ST('ctor.done');
end;

destructor TReserveDeskScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TReserveDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TReserveDeskScene.Rand01: Double;
begin
  FRngState := (FRngState * 1103515245 + 12345) and $7FFFFFFF;
  Result := FRngState / 2147483648.0;
end;

procedure TReserveDeskScene.LoadBaseTriangle;
begin
  { Cumulative paid loss by accident year and development period, in thousands.
    Each row is one year longer than the next: that is what makes it a triangle
    and what makes the newest year mostly reserve rather than payment. }
  FYears[0] := '2019';
  FYears[1] := '2020';
  FYears[2] := '2021';
  FYears[3] := '2022';
  FYears[4] := '2023';
  SetLength(FTriangle, Years);
  FTriangle[0] := [120, 180, 210, 225, 232];
  FTriangle[1] := [135, 200, 235, 250];
  FTriangle[2] := [150, 225, 262];
  FTriangle[3] := [160, 240];
  FTriangle[4] := [175];
  Recompute;
end;

procedure TReserveDeskScene.Recompute;
var
  I, J: Integer;
begin
  FMaxCell := 0;
  for I := 0 to High(FTriangle) do
      for J := 0 to High(FTriangle[I]) do
          FMaxCell := Max(FMaxCell, FTriangle[I][J]);
  if FMaxCell <= 0 then
      FMaxCell := 1;

  ChainLadder(FTriangle, FReserve);
  FLossRatio := LossRatio(IncurredLosses, EarnedPremium);
  FExpenseRatio := ExpenseRatio(UnderwritingExpenses, EarnedPremium);
  FCombined := CombinedRatio(IncurredLosses, UnderwritingExpenses, EarnedPremium);
  FRenewal := RenewalRate(860, 1000);
end;

procedure TReserveDeskScene.Resample(const ASeed: Int64);
var
  I, J, N: Integer;
  F: array[0..Periods - 2] of Double;
  V, Base: Double;
begin
  { One development pattern per column, shared by the rows, with a little row
    noise: that is how a real triangle looks and it keeps every factor above
    one, which chain ladder requires.  The factors decay towards one with age,
    because the product of four independent 1.3 factors would put an IBNR on
    the page that no actuary would sign. }
  FRngState := ASeed mod 2147483647;
  if FRngState <= 0 then
      FRngState := 1;
  for J := 0 to Periods - 2 do
    begin
      Base := 1.46 - 0.13 * J;
      F[J] := Base * (0.92 + 0.16 * Rand01);
      if F[J] < 1.02 then
          F[J] := 1.02;
    end;

  SetLength(FTriangle, Years);
  for I := 0 to Years - 1 do
    begin
      N := Periods - I;
      SetLength(FTriangle[I], N);
      V := 115 + 70 * Rand01;
      FTriangle[I][0] := Round(V);
      for J := 1 to N - 1 do
        begin
          V := V * F[J - 1] * (0.99 + 0.02 * Rand01);
          FTriangle[I][J] := Round(V);
        end;
    end;
  Recompute;
end;

procedure TReserveDeskScene.SetSensitivity(const AValue: Double);
begin
  { Only three states matter for the demo: base, a five percent deterioration
    and the mirror improvement.  Anything else is rounded into base, so a bad
    caller cannot leave the window quoting a number nobody asked for. }
  if AValue > 0.025 then
      FSens := 0.05
  else if AValue < -0.025 then
      FSens := -0.05
  else
      FSens := 0;
end;

procedure TReserveDeskScene.RunChecks;
var
  Fall: TIndTriangle;
  Bad: TIndReserve;
  Base: TIndReserve;
begin
  { The checks assert the documented triangle, not the live one, so a resample
    cannot relax them. }
  SetLength(Fall, 5);
  Fall[0] := [120, 180, 210, 225, 232];
  Fall[1] := [135, 200, 235, 250];
  Fall[2] := [150, 225, 262];
  Fall[3] := [160, 240];
  Fall[4] := [175];
  ChainLadder(Fall, Base);

  FChecks.Check('chain-ladder-valid', Base.Valid, Base.Message);
  { Volume weighted factors, hand computed from the triangle sums:
    f1 = (180+200+225+240)/(120+135+150+160) = 845/565,
    f2 = (210+235+262)/(180+200+225) = 707/605. }
  FChecks.CheckClose('factor-1', Base.Factors[0], 845 / 565, 1E-9);
  FChecks.CheckClose('factor-2', Base.Factors[1], 707 / 605, 1E-9);
  FChecks.CheckClose('factor-3', Base.Factors[2], 475 / 445, 1E-9);
  FChecks.CheckClose('factor-4', Base.Factors[3], 232 / 225, 1E-9);
  FChecks.Check('factors-above-one', Base.Factors[0] > 1.0,
    'cumulative paid loss only grows');

  { The oldest year is fully developed so its IBNR is exactly zero; the newest
    carries most of the reserve. }
  FChecks.CheckClose('oldest-ibnr-zero', Base.IBNR[0], 0.0, 1E-9);
  FChecks.Check('newest-carries-most', Base.IBNR[4] > Base.IBNR[3],
    Format('2023 %s against 2022 %s', [DemoNum(Base.IBNR[4], 1),
      DemoNum(Base.IBNR[3], 1)]));
  FChecks.CheckClose('reserve-identity', Base.TotalIBNR,
    Base.TotalUltimate - Base.TotalPaid, 1E-9);
  FChecks.Check('ibnr-positive', Base.TotalIBNR > 0,
    'IBNR ' + DemoNum(Base.TotalIBNR, 1));

  { An incremental or recovery-laden triangle produces a factor below one, and
    chain ladder would then "develop" losses downward.  That must be refused. }
  SetLength(Fall, 3);
  Fall[0] := [100, 60];
  Fall[1] := [120, 50];
  Fall[2] := [130];
  FChecks.Check('rejects-falling-triangle', not ChainLadder(Fall, Bad),
    'f1 would be 110/220');

  FChecks.CheckClose('loss-ratio', FLossRatio, 620 / 1000, 1E-12);
  FChecks.CheckClose('expense-ratio', FExpenseRatio, 270 / 1000, 1E-12);
  FChecks.CheckClose('combined-ratio', FCombined, 890 / 1000, 1E-12);
  FChecks.Check('combined-below-one', FCombined < 1.0,
    'margin ' + DemoNum((1.0 - FCombined) * 100, 1) + '%');

  { Exponential severity with mean 1000 and a 500 deductible: the insurer pays
    393.5 of a 1000 mean claim, and the two pieces must add back to the mean. }
  FChecks.CheckClose('deductible-expected-loss',
    DeductibleExpectedLoss(SeverityMean, Deductible),
    SeverityMean * (1 - Exp(-Deductible / SeverityMean)), 1E-9);
  FChecks.CheckClose('excess-expected-loss',
    ExcessExpectedLoss(SeverityMean, Deductible),
    SeverityMean * Exp(-Deductible / SeverityMean), 1E-9);
  FChecks.CheckClose('severity-splits',
    DeductibleExpectedLoss(SeverityMean, Deductible)
    + ExcessExpectedLoss(SeverityMean, Deductible), SeverityMean, 1E-9);

  FChecks.CheckClose('renewal-rate', FRenewal, 860 / 1000, 1E-12);

  { Live triangle sanity: whatever the seed produced, every row still develops
    upward and the live reserve still closes against its own ultimate. }
  FChecks.Check('live-factors-above-one', FReserve.Factors[0] > 1.0,
    'live f1 ' + DemoNum(FReserve.Factors[0], 4));
  FChecks.CheckClose('live-reserve-identity', FReserve.TotalIBNR,
    FReserve.TotalUltimate - FReserve.TotalPaid, 1E-9);

  { The sensitivity switch must move the quoted IBNR by exactly its own rate
    and leave the paid side alone. }
  FChecks.CheckClose('sensitivity-on-ibnr', TotalIbnrAdj,
    FReserve.TotalIBNR * (1 + FSens), 1E-9);
  FChecks.CheckClose('sensitivity-keeps-paid', TotalPaid, FReserve.TotalPaid,
    1E-9);

  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TReserveDeskScene.Prepare;
begin
  ST('prepare.triangle.begin');
  LoadBaseTriangle;
  ST('prepare.triangle.done');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------------ ultimate }

procedure TReserveDeskScene.DrawUltimate(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, RowH, I: Integer;
  Scale, PaidW, IbnrW, MaxUltimate: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 54;
  PY := Y + 20;
  PW := W - 76;
  if (PW < 80) or (H < 140) then
      Exit;
  RowH := (H - 92) div Years;
  MaxUltimate := 1;
  for I := 0 to High(FReserve.Ultimates) do
      MaxUltimate := Max(MaxUltimate, AdjUltimate(I));
  Scale := PW / (MaxUltimate * 1.02);

  for I := 0 to Years - 1 do
    begin
      Canvas.DrawText(FYears[I], X + 6, PY + I * RowH + 4, 9, VDemoMuted);
      PaidW := FReserve.LatestPaid[I] * Scale;
      IbnrW := AdjIbnr(I) * Scale;
      { Paid is blue, IBNR is amber: the part already paid is a fact, the part
        still estimated is the reserve that gets restated.  The caption has to
        sit right under its own bar, otherwise it reads as the title of the
        next one. }
      Canvas.FillRect(PX, PY + I * RowH + 2, Round(PX + PaidW),
        PY + I * RowH + 14, VDemoBlue);
      Canvas.FillRect(Round(PX + PaidW), PY + I * RowH + 2,
        Round(PX + PaidW + IbnrW), PY + I * RowH + 14, VDemoAmber);
      Canvas.DrawText(Format('已付 %s + IBNR %s = %s',
        [DemoNum(FReserve.LatestPaid[I], 0), DemoNum(AdjIbnr(I), 0),
         DemoNum(AdjUltimate(I), 0)]),
        X + 54, PY + I * RowH + 18, 9, VDemoMuted);
    end;

  Canvas.DrawText(Format('蓝=已付  橙=IBNR（%s） ／ IBNR 合计 %s，占最终 %s%%',
    [SensitivityName, DemoNum(TotalIbnrAdj, 0), DemoNum(IbnrShare, 1)]),
    X + 14, Y + H - 22, 10, VDemoMuted);
end;

{ -------------------------------------------------------------------- ratios }

procedure TReserveDeskScene.DrawRatio(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, RowH, I: Integer;
  Scale, V, XTo: Double;
  Captions: array[0..2] of string;
  Values: array[0..2] of Double;
  Colors: array[0..2] of TRColor;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  Captions[0] := '赔付率';
  Captions[1] := '费用率';
  Captions[2] := '综合成本率';
  Values[0] := FLossRatio;
  Values[1] := FExpenseRatio;
  Values[2] := FCombined;
  Colors[0] := VDemoRed;
  Colors[1] := VDemoAmber;
  Colors[2] := VDemoBlue;

  PX := X + 96;
  PY := Y + 22;
  PW := W - 118;
  if (PW < 80) or (H < 120) then
      Exit;
  RowH := (H - 74) div 3;
  Scale := Max(1.2, FCombined * 1.15);

  for I := 0 to 2 do
    begin
      Canvas.DrawText(Captions[I], X + 10, PY + I * RowH + 14, 10, VDemoMuted);
      V := Values[I];
      XTo := PX + PW * V / Scale;
      Canvas.FillRect(PX, PY + I * RowH + 4, Round(XTo), PY + I * RowH + 20,
        Colors[I]);
      Canvas.DrawText(DemoNum(V * 100, 1) + '%', Round(XTo) + 6,
        PY + I * RowH + 15, 10, VDemoText);
    end;

  { The 100 percent rule: right of it, the book is paying out more than it
    takes in, whatever the loss ratio alone says. }
  Canvas.LineF(PX + PW * 1.0 / Scale, PY - 8, PX + PW * 1.0 / Scale,
    PY + 3 * RowH, VDemoText, False);
  Canvas.DrawText('100%', Round(PX + PW / Scale) - 22, PY + 3 * RowH + 2, 9,
    VDemoText);

  Canvas.DrawText(Format('免赔 %s、均值 %s：保险人赔付 %s ／ 续保率 %s%%',
    [DemoNum(Deductible, 0), DemoNum(SeverityMean, 0),
     DemoNum(DeductibleLoss, 0), DemoNum(FRenewal * 100, 0)]),
    X + 14, Y + H - 20, 10, VDemoMuted);
end;

{ ---------------------------------------------------------------------- view }

function TReserveDeskScene.YearName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= High(FYears)) then
      Result := FYears[AIndex]
  else
      Result := '';
end;

function TReserveDeskScene.YearCount: Integer;
begin
  Result := Years;
end;

function TReserveDeskScene.PeriodCount: Integer;
begin
  Result := Periods;
end;

function TReserveDeskScene.TriangleValue(const AYear, APeriod: Integer): Double;
begin
  if (AYear >= 0) and (AYear <= High(FTriangle))
    and (APeriod >= 0) and (APeriod <= High(FTriangle[AYear])) then
      Result := FTriangle[AYear][APeriod]
  else
      Result := 0;
end;

function TReserveDeskScene.HasCell(const AYear, APeriod: Integer): Boolean;
begin
  Result := (AYear >= 0) and (AYear <= High(FTriangle))
    and (APeriod >= 0) and (APeriod <= High(FTriangle[AYear]));
end;

function TReserveDeskScene.MaxCellValue: Double;
begin
  Result := FMaxCell;
end;

function TReserveDeskScene.Factor(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= High(FReserve.Factors)) then
      Result := FReserve.Factors[AIndex]
  else
      Result := 0;
end;

function TReserveDeskScene.LatestPaid(const AYear: Integer): Double;
begin
  if (AYear >= 0) and (AYear <= High(FReserve.LatestPaid)) then
      Result := FReserve.LatestPaid[AYear]
  else
      Result := 0;
end;

function TReserveDeskScene.Ibnr(const AYear: Integer): Double;
begin
  if (AYear >= 0) and (AYear <= High(FReserve.IBNR)) then
      Result := FReserve.IBNR[AYear]
  else
      Result := 0;
end;

function TReserveDeskScene.Ultimate(const AYear: Integer): Double;
begin
  if (AYear >= 0) and (AYear <= High(FReserve.Ultimates)) then
      Result := FReserve.Ultimates[AYear]
  else
      Result := 0;
end;

function TReserveDeskScene.AdjIbnr(const AYear: Integer): Double;
begin
  Result := Ibnr(AYear) * (1 + FSens);
end;

function TReserveDeskScene.AdjUltimate(const AYear: Integer): Double;
begin
  Result := LatestPaid(AYear) + AdjIbnr(AYear);
end;

function TReserveDeskScene.TotalPaid: Double;
begin
  Result := FReserve.TotalPaid;
end;

function TReserveDeskScene.TotalIbnrBase: Double;
begin
  Result := FReserve.TotalIBNR;
end;

function TReserveDeskScene.TotalIbnrAdj: Double;
begin
  Result := FReserve.TotalIBNR * (1 + FSens);
end;

function TReserveDeskScene.TotalUltimateAdj: Double;
begin
  Result := FReserve.TotalPaid + TotalIbnrAdj;
end;

function TReserveDeskScene.IbnrShare: Double;
begin
  if TotalUltimateAdj > 0 then
      Result := TotalIbnrAdj / TotalUltimateAdj * 100
  else
      Result := 0;
end;

function TReserveDeskScene.LossRatioValue: Double;
begin
  Result := FLossRatio;
end;

function TReserveDeskScene.ExpenseRatioValue: Double;
begin
  Result := FExpenseRatio;
end;

function TReserveDeskScene.CombinedValue: Double;
begin
  Result := FCombined;
end;

function TReserveDeskScene.RenewalValue: Double;
begin
  Result := FRenewal;
end;

function TReserveDeskScene.Sensitivity: Double;
begin
  Result := FSens;
end;

function TReserveDeskScene.SensitivityName: string;
begin
  if FSens > 0 then
      Result := '加重 5%'
  else if FSens < 0 then
      Result := '改善 5%'
  else
      Result := '基准';
end;

function TReserveDeskScene.DeductibleLoss: Double;
begin
  Result := DeductibleExpectedLoss(SeverityMean, Deductible);
end;

function TReserveDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
