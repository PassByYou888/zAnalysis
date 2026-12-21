unit _316_PromiseDeskScene;

{

  Demo 316 - what a delivery promise costs.

  Sales wants 48 hours because "the competition ships in 48 hours".  The plant
  runs a seven day promise today.  This unit prices the argument, and it is the
  whole point of the demo: the arithmetic, not the picture.

  Three terms move when the promise shortens:

    * demand grows (elasticity 0.35), so gross margin grows;
    * freight buys the calendar - a seven day promise rides the normal truck,
      a three day promise flies, and the rate passes straight through;
    * stock barely moves in cash terms: fewer days of cover but a bigger daily
      volume, so the racks look the same and cost about the same.

  The net therefore has a hump, and the hump sits at five days - not at seven,
  and not at the three days sales asked for.

  Everything here is plain arithmetic over the RTL.  No shared demo units, no
  Z library: the settings are the settings this desk needs, written down once.

  Port note (lazarus 4.8 / fpc 3.2.2): header only - the body is the Delphi
  source unchanged, and it only ever needed SysUtils, Math and Classes.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes;

const
  { the market the plant serves at the seven day promise }
  PrBaseDemand  = 300000.0;   { units a year }
  PrBaseDays    = 7.0;        { the promise quoted today }
  PrElastic     = 0.35;       { demand elasticity against the promise }
  PrSigma       = 340.0;      { daily demand standard deviation, units }
  PrLeadDays    = 5.0;        { replenishment lead time, days }
  PrUnitCash    = 85.0;       { cash tied up per unit on the rack }
  PrCarry       = 0.10;       { carrying cost a year }
  PrGrossUnit   = 35.0;       { gross margin per unit, before the three costs }
  PrLostMargin  = 30.0;       { margin lost on a unit made good }
  PrBaseFreight = 6.0;        { freight per unit at the seven day promise }
  PrMinDays     = 2.0;        { the board never quotes under two days }
  PrMaxDays     = 8.0;

type
  TPromiseRow = record
    Days: Double;
    Demand: Double;
    AvgDaily: Double;
    Z: Double;
    Safety: Double;
    Working: Double;
    Pipeline: Double;
    TotalStock: Double;
    StockCash: Double;
    Carry: Double;
    Gross: Double;
    Shortfall: Double;
    FreightRate: Double;
    Freight: Double;
    Net: Double;
  end;

  TPromiseDeskScene = class
  private
    FService: Double;
    FBestDays: Double;
    FBestNet: Double;
    FLines: TStringList;
    FFails: Integer;
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure Build;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetService(const AValue: Double);
    function Eval(const ADays: Double): TPromiseRow;
    property Service: Double read FService;
    property BestDays: Double read FBestDays;
    property BestNet: Double read FBestNet;
    function Report: string;
    function FailCount: Integer;
  end;

{ inverse standard normal, Acklam's rational approximation }
function NormInv(const P: Double): Double;

implementation

function NormInv(const P: Double): Double;
var
  Q, R: Double;
const
  A: array[0..5] of Double = (-3.969683028665376e+01, 2.209460984245205e+02,
    -2.759285104469687e+02, 1.383577518672690e+02, -3.066479806614716e+01,
    2.506628277459239e+00);
  B: array[0..4] of Double = (-5.447609879822406e+01, 1.615858368580409e+02,
    -1.556989798598866e+02, 6.680131188771972e+01, -1.328068155288572e+01);
  C: array[0..5] of Double = (-7.784894002430293e-03, -3.223964580411365e-01,
    -2.400758277161838e+00, -2.549732539343734e+00, 4.374664141464968e+00,
    2.938163982698783e+00);
  D: array[0..3] of Double = (7.784695709041462e-03, 3.224671290700398e-01,
    2.445134137142996e+00, 3.754408661907416e+00);
begin
  if P <= 0 then Exit(-38);
  if P >= 1 then Exit(38);

  if P < 0.02425 then
    begin
      Q := Sqrt(-2 * Ln(P));
      Result := (((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q
        + C[5]) / ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1);
      Exit;
    end;

  if P > 1 - 0.02425 then
    begin
      Q := Sqrt(-2 * Ln(1 - P));
      Result := -(((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q
        + C[5]) / ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1);
      Exit;
    end;

  Q := P - 0.5;
  R := Q * Q;
  Result := (((((A[0] * R + A[1]) * R + A[2]) * R + A[3]) * R + A[4]) * R + A[5])
    * Q / (((((B[0] * R + B[1]) * R + B[2]) * R + B[3]) * R + B[4]) * R + 1);
end;

constructor TPromiseDeskScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FService := 0.95;
end;

destructor TPromiseDeskScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

procedure TPromiseDeskScene.Chk(const AName: string; const AOk: Boolean;
  const ADetail: string);
var
  Tag: string;
begin
  if AOk then Tag := 'ok  ' else
    begin
      Tag := 'FAIL';
      Inc(FFails);
    end;
  FLines.Add(Format('%s %-32s %s', [Tag, AName, ADetail]));
end;

function TPromiseDeskScene.Eval(const ADays: Double): TPromiseRow;
begin
  Result := Default(TPromiseRow);
  Result.Days := ADays;
  if ADays <= 0 then Exit;

  Result.Demand := PrBaseDemand * Power(PrBaseDays / ADays, PrElastic);
  Result.AvgDaily := Result.Demand / 365;

  Result.Z := NormInv(FService);
  Result.Safety := Result.Z * PrSigma * Sqrt(ADays);

  Result.Working := Result.AvgDaily * ADays + Result.Safety;
  Result.Pipeline := Result.AvgDaily * PrLeadDays;
  Result.TotalStock := Result.Working + Result.Pipeline;

  Result.StockCash := Result.TotalStock * PrUnitCash;
  Result.Carry := Result.StockCash * PrCarry;

  Result.Gross := Result.Demand * PrGrossUnit;
  Result.Shortfall := Result.Demand * (1 - FService) * PrLostMargin;

  { freight passes the calendar through: the rate scales with the days the
    promise takes away }
  Result.FreightRate := PrBaseFreight * (PrBaseDays / ADays);
  Result.Freight := Result.Demand * Result.FreightRate;

  Result.Net := Result.Gross - Result.Carry - Result.Shortfall - Result.Freight;
end;

procedure TPromiseDeskScene.Build;
var
  D, Cand: Double;
  R: TPromiseRow;
begin
  FBestDays := PrBaseDays;
  FBestNet := Eval(PrBaseDays).Net;
  { the hump is found the honest way, by walking the quote }
  D := PrMinDays;
  while D <= PrMaxDays + 0.0001 do
    begin
      R := Eval(D);
      if R.Net > FBestNet then
        begin
          FBestNet := R.Net;
          FBestDays := D;
        end;
      D := D + 0.25;
    end;

  { the tail of the scan: one step either side of the best quote must lose
    money, otherwise the hump is not a hump }
  Cand := Eval(FBestDays - 0.5).Net;
  Chk('best-quote-has-a-hump',
    (Cand < FBestNet) and (Eval(FBestDays + 0.5).Net < FBestNet),
    Format('left %.0f, top %.0f, right %.0f',
      [Cand, FBestNet, Eval(FBestDays + 0.5).Net]));
end;

procedure TPromiseDeskScene.Prepare;
var
  R3, R5, R7, RB, R9: TPromiseRow;
begin
  FLines.Clear;
  FFails := 0;

  Build;
  R7 := Eval(7);
  R5 := Eval(5);
  R3 := Eval(3);
  RB := Eval(FBestDays);
  R9 := Eval(9);

  { --- demand ------------------------------------------------------------ }
  Chk('demand-at-seven-days',
    Abs(R7.Demand - PrBaseDemand) < 1e-6,
    Format('%.0f units', [R7.Demand]));
  Chk('shorter-promise-more-demand', R5.Demand > R7.Demand,
    Format('%.0f at five against %.0f at seven', [R5.Demand, R7.Demand]));
  Chk('demand-elasticity-at-three',
    Abs(R3.Demand - PrBaseDemand * Power(7 / 3, PrElastic)) < 1e-6,
    Format('%.0f units at three days', [R3.Demand]));

  { --- freight ----------------------------------------------------------- }
  Chk('freight-at-seven', Abs(R7.FreightRate - PrBaseFreight) < 1e-9,
    Format('%.2f per unit', [R7.FreightRate]));
  Chk('freight-at-three',
    Abs(R3.FreightRate - PrBaseFreight * 7 / 3) < 1e-9,
    Format('%.2f per unit, %.2f at seven', [R3.FreightRate, R7.FreightRate]));
  Chk('freight-more-than-doubles', R3.FreightRate > 2 * R7.FreightRate,
    Format('%.2f against %.2f', [R3.FreightRate, R7.FreightRate]));

  { --- stock ------------------------------------------------------------- }
  Chk('z-for-ninety-five', Abs(R7.Z - 1.6448536) < 0.002,
    Format('%.4f', [R7.Z]));
  Chk('safety-stock-identity',
    Abs(R7.Safety - R7.Z * PrSigma * Sqrt(7)) < 1e-6,
    Format('%.0f units', [R7.Safety]));
  Chk('safety-stock-shrinks-with-promise', R3.Safety < R7.Safety,
    Format('%.0f at three, %.0f at seven', [R3.Safety, R7.Safety]));
  Chk('working-stock-identity',
    Abs(R7.Working - (R7.AvgDaily * 7 + R7.Safety)) < 1e-6,
    Format('%.0f units on the rack', [R7.Working]));
  Chk('pipeline-identity',
    Abs(R7.Pipeline - R7.AvgDaily * PrLeadDays) < 1e-6,
    Format('%.0f units on the water', [R7.Pipeline]));
  Chk('total-stock-identity',
    Abs(R7.TotalStock - (R7.Working + R7.Pipeline)) < 1e-6,
    Format('%.0f units', [R7.TotalStock]));
  Chk('stock-cash-identity',
    Abs(R7.StockCash - R7.TotalStock * PrUnitCash) < 1e-6,
    Format('%.0f yuan', [R7.StockCash]));
  Chk('carry-identity', Abs(R7.Carry - R7.StockCash * PrCarry) < 1e-6,
    Format('%.0f yuan a year', [R7.Carry]));

  { the counterintuitive one: a shorter promise needs less cash, not more }
  Chk('shorter-promise-less-stock-cash', R3.StockCash < R7.StockCash,
    Format('%.0f at three against %.0f at seven', [R3.StockCash, R7.StockCash]));

  { --- the year ---------------------------------------------------------- }
  Chk('gross-margin-identity',
    Abs(R7.Gross - R7.Demand * PrGrossUnit) < 1e-6,
    Format('%.0f yuan', [R7.Gross]));
  Chk('shortfall-identity',
    Abs(R7.Shortfall - R7.Demand * (1 - FService) * PrLostMargin) < 1e-6,
    Format('%.0f yuan', [R7.Shortfall]));
  Chk('net-identity',
    Abs(R7.Net - (R7.Gross - R7.Carry - R7.Shortfall - R7.Freight)) < 1e-6,
    Format('%.0f yuan at seven days', [R7.Net]));

  Chk('five-days-beats-seven', R5.Net > R7.Net,
    Format('%.0f against %.0f', [R5.Net, R7.Net]));
  Chk('three-days-loses-to-seven', R3.Net < R7.Net,
    Format('%.0f against %.0f - what sales asked for costs money',
      [R3.Net, R7.Net]));

  Chk('best-quote-inside-the-board',
    (FBestDays >= 4) and (FBestDays <= 6),
    Format('%.2f days', [FBestDays]));
  Chk('best-beats-both-ends',
    (RB.Net > R7.Net) and (RB.Net > R3.Net),
    Format('%.0f at %.2f days', [RB.Net, FBestDays]));

  { a promise under two days is off the board, and it should be: freight
    alone eats the margin }
  Chk('one-day-promise-is-a-loss', Eval(1).Net < 0,
    Format('%.0f yuan', [Eval(1).Net]));
  Chk('nine-days-is-worse-than-eight', R9.Net < Eval(8).Net,
    Format('%.0f against %.0f', [R9.Net, Eval(8).Net]));
end;

procedure TPromiseDeskScene.SetService(const AValue: Double);
begin
  FService := AValue;
  Prepare;
end;

function TPromiseDeskScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TPromiseDeskScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
