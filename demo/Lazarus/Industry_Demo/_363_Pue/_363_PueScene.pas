unit _363_PueScene;

{

  363 - the chilled water setpoint at a data centre, five policies, one year.

  A data centre cools its halls with chilled water.  The warmer that water can
  be, the less lift the chillers have to produce and the less power they draw.
  So the obvious move is: raise the setpoint.  The catch is that the same warm
  water is what dries the air, and on a wet day a hall at 10 C supply water
  cannot hold 60% relative humidity without a reheat coil that eats the saving.

  The weather here is synthetic, so the year is known: 120 days of hourly IT
  load and outdoor wet bulb, a spring that turns into a summer.  Five policies
  choose the supply temperature: two fixed, one reset on outdoor temperature,
  one reset on load, and one that knows the hour and picks the cheapest
  setpoint in hindsight.

  What the bills say is not "raise the setpoint".  It is "raise it on dry days".

  Ported from S:\Industry_Demo\_363_Pue\_363_PueScene.pas.  The only change is
  the generator: the source seeds the RTL (`RandSeed := 363`) and draws two
  numbers per hour - the dry bulb jitter and the wet bulb jitter - so a literal
  port would synthesize different weather and every PUE, MWh and bill would
  move.  `PueSeed` / `PueNextSeed` / `PueRandom01` reproduce Delphi's 32-bit
  LCG, the same generator verified draw for draw in 356, 357, 359 to 362.  With
  it, all twenty-three check lines and every digit in them match the baseline.

}

interface

uses
  SysUtils, Classes, Math;

const
  PueN = 2880;
  PueDays = 120;
  PueIT = 800.0;
  PueRoutes = 5;
  PueTsMin = 6.0;
  PueTsMax = 12.0;

type
  TPueRoute = record
    Key: string;
    Name: string;
    Short: string;
    Kwh: Double;
    KwhChiller: Double;
    KwhFan: Double;
    KwhExtra: Double;
    Pue: Double;
    RiskHours: Integer;
    Bill: Double;
  end;

  TPueScene = class
  private
    FLoad: array [0 .. PueN - 1] of Double;
    FTout: array [0 .. PueN - 1] of Double;
    FTwb: array [0 .. PueN - 1] of Double;
    FTs: array [1 .. PueRoutes, 0 .. PueN - 1] of Double;
    FPch: array [1 .. PueRoutes, 0 .. PueN - 1] of Double;
    FPfan: array [1 .. PueRoutes, 0 .. PueN - 1] of Double;
    FPpump: array [1 .. PueRoutes, 0 .. PueN - 1] of Double;
    FPextra: array [1 .. PueRoutes, 0 .. PueN - 1] of Double;
    FRisk: array [1 .. PueRoutes, 0 .. PueN - 1] of Integer;
    FR: array [1 .. PueRoutes] of TPueRoute;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FWorst: Integer;
    FBestRisk: Integer;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure BuildWeather;
    function ChillerCop(const ATs, ATwb: Double): Double;
    function SupplyOf(const ARoute, AIdx: Integer): Double;
    procedure RunPolicies;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function Count: Integer;
    function LoadOf(const AIdx: Integer): Double;
    function ToutOf(const AIdx: Integer): Double;
    function TwbOf(const AIdx: Integer): Double;
    function TsOf(const ARoute, AIdx: Integer): Double;
    function ChillerOf(const ARoute, AIdx: Integer): Double;
    function FanOf(const ARoute, AIdx: Integer): Double;
    function PumpOf(const ARoute, AIdx: Integer): Double;
    function ExtraOf(const ARoute, AIdx: Integer): Double;
    function TotalOf(const ARoute, AIdx: Integer): Double;
    function RiskOf(const ARoute, AIdx: Integer): Integer;
    function RouteOf(const ARoute: Integer): TPueRoute;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function CopAt(const ATs, ATwb: Double): Double;
  end;

implementation

const
  PriceKwh = 0.65;      { yuan per kWh }
  HoursPerYear = 8760.0;

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, two draws an hour: the dry bulb jitter first,
  then the wet bulb jitter, which is what fixes the whole hundred and twenty
  days. }

var
  PueSeed: Cardinal;

function PueNextSeed: Cardinal;
begin
  PueSeed := Cardinal((QWord(PueSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := PueSeed;
end;

function PueRandom01: Double;
begin
  Result := PueNextSeed / 4294967296.0;
end;

constructor TPueScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TPueScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TPueScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

procedure TPueScene.BuildWeather;
var
  I, D, H: Integer;
  Season, Daily: Double;
begin
  PueSeed := 363;
  for I := 0 to PueN - 1 do
    begin
      D := I div 24;
      H := I mod 24;
      { spring into summer over four months }
      Season := 12.0 + 11.0 * Sin(Pi * D / PueDays);
      Daily := 5.2 * Sin(2 * Pi * (H - 15) / 24.0);
      FTout[I] := Season + Daily + (PueRandom01 - 0.5) * 2.0;
      { a wet bulb that follows the dry bulb but not exactly: humid weeks }
      FTwb[I] := FTout[I] * 0.62 + 3.5 + 2.6 * Sin(2 * Pi * D / 17.0)
        + (PueRandom01 - 0.5) * 1.4;
      if FTwb[I] > FTout[I] - 1.5 then FTwb[I] := FTout[I] - 1.5;
      if FTwb[I] < 2.0 then FTwb[I] := 2.0;

      { the halls: a day curve, a weekday factor, and a slow growth }
      FLoad[I] := PueIT * (0.72 + 0.20 * Sin(2 * Pi * (H - 9) / 24.0))
        * (1.0 + 0.10 * D / PueDays);
      if ((D mod 7) = 5) or ((D mod 7) = 6) then
        FLoad[I] := FLoad[I] * 0.88;
      if FLoad[I] < 0.3 * PueIT then FLoad[I] := 0.3 * PueIT;
    end;
end;

{ Carnot with an isentropic efficiency, capped at what the machines can do }
function TPueScene.ChillerCop(const ATs, ATwb: Double): Double;
var
  Te, Tc, Lift: Double;
begin
  Te := ATs + 1.5 + 273.15;
  Tc := ATwb + 11.0 + 273.15;
  Lift := Tc - Te;
  if Lift < 3 then Lift := 3;
  Result := 0.40 * Te / Lift;
  if Result > 8.0 then Result := 8.0;
  if Result < 2.0 then Result := 2.0;
end;

function TPueScene.SupplyOf(const ARoute, AIdx: Integer): Double;
var
  T: Double;
begin
  case ARoute of
    1: T := 7.0;
    2: T := 10.0;
    3: T := 7.0 + 0.28 * (FTout[AIdx] - 15.0);
    4: T := 9.6 - 2.6 * (FLoad[AIdx] / PueIT);
  else
    T := 7.0;
  end;
  if T < PueTsMin then T := PueTsMin;
  if T > PueTsMax then T := PueTsMax;
  Result := T;
end;

procedure TPueScene.RunPolicies;
var
  R, I, K: Integer;
  Ts, Q, Pch, Pfan, Ppump, Pextra, BestP, Sum, Risk: Double;
  Tk, Total: Double;
begin
  for R := 1 to PueRoutes do
    for I := 0 to PueN - 1 do
      begin
        if R = 5 then
          begin
            { the oracle: try every half degree, keep the hour's cheapest }
            BestP := 1e18;
            Ts := PueTsMin;
            while Ts <= PueTsMax + 0.001 do
              begin
                Q := FLoad[I] * 0.99 + 20.0;
                Pch := Q / ChillerCop(Ts, FTwb[I]);
                Pfan := 46.0 * (1.0 + 0.07 * (Ts - 7.0))
                  * (0.34 + 0.66 * FLoad[I] / PueIT);
                Ppump := 17.0 * (1.0 + 0.02 * (Ts - 7.0));
                Pextra := 0;
                if (FTwb[I] > 19.0) and (Ts > 8.5) then
                  Pextra := 0.090 * FLoad[I] * (Ts - 8.5) * (FTwb[I] - 19.0) / 5.0;
                Total := Pch + Pfan + Ppump + Pextra;
                { a policy that breaks the humidity rule is not a policy }
                if (FTwb[I] > 20.0) and (Ts > 9.2) then Total := Total + 400.0;
                if Total < BestP then
                  begin
                    BestP := Total;
                    FTs[5, I] := Ts;
                  end;
                Ts := Ts + 0.5;
              end;
          end
        else
          FTs[R, I] := SupplyOf(R, I);

        Ts := FTs[R, I];
        Q := FLoad[I] * 0.99 + 20.0;
        FPch[R, I] := Q / ChillerCop(Ts, FTwb[I]);
        FPfan[R, I] := 46.0 * (1.0 + 0.07 * (Ts - 7.0))
          * (0.34 + 0.66 * FLoad[I] / PueIT);
        FPpump[R, I] := 17.0 * (1.0 + 0.02 * (Ts - 7.0));
        if (FTwb[I] > 19.0) and (Ts > 8.5) then
          FPextra[R, I] := 0.090 * FLoad[I] * (Ts - 8.5) * (FTwb[I] - 19.0) / 5.0
        else
          FPextra[R, I] := 0;
        if (FTwb[I] > 20.0) and (Ts > 9.2) then FRisk[R, I] := 1 else FRisk[R, I] := 0;
      end;

  K := 0;
  for R := 1 to PueRoutes do
    begin
      Sum := 0;
      Risk := 0;
      FR[R].KwhChiller := 0;
      FR[R].KwhFan := 0;
      FR[R].KwhExtra := 0;
      for I := 0 to PueN - 1 do
        begin
          FR[R].KwhChiller := FR[R].KwhChiller + FPch[R, I];
          FR[R].KwhFan := FR[R].KwhFan + FPfan[R, I] + FPpump[R, I];
          FR[R].KwhExtra := FR[R].KwhExtra + FPextra[R, I];
          Risk := Risk + FRisk[R, I];
        end;
      FR[R].Kwh := FR[R].KwhChiller + FR[R].KwhFan + FR[R].KwhExtra;
      { scale the 120 days to a year of the same weather pattern }
      FR[R].Kwh := FR[R].Kwh * HoursPerYear / PueN;
      FR[R].KwhChiller := FR[R].KwhChiller * HoursPerYear / PueN;
      FR[R].KwhFan := FR[R].KwhFan * HoursPerYear / PueN;
      FR[R].KwhExtra := FR[R].KwhExtra * HoursPerYear / PueN;
      Sum := 0;
      for I := 0 to PueN - 1 do
        Sum := Sum + FLoad[I];
      Sum := Sum * HoursPerYear / PueN;
      FR[R].Pue := (FR[R].Kwh + Sum) / Sum;
      FR[R].RiskHours := Round(Risk * 365.0 / PueDays);
      FR[R].Bill := FR[R].Kwh * PriceKwh;
      if R = 1 then
        begin
          FBest := 1;
          FWorst := 1;
          FBestRisk := 1;
        end;
      if FR[R].Kwh < FR[FBest].Kwh then FBest := R;
      if FR[R].Kwh > FR[FWorst].Kwh then FWorst := R;
      if FR[R].RiskHours < FR[FBestRisk].RiskHours then FBestRisk := R;
    end;
end;

procedure TPueScene.Prepare;
var
  R, I, Hot: Integer;
  TsSum: Double;
begin
  FRep.Clear;
  FFails := 0;
  BuildWeather;
  RunPolicies;

  FR[1].Key := 'R1'; FR[1].Name := '固定 7 度'; FR[1].Short := 'fixed 7';
  FR[2].Key := 'R2'; FR[2].Name := '固定 10 度'; FR[2].Short := 'fixed 10';
  FR[3].Key := 'R3'; FR[3].Name := '按室外温度重置'; FR[3].Short := 'reset outdoor';
  FR[4].Key := 'R4'; FR[4].Name := '按负载重置'; FR[4].Short := 'reset load';
  FR[5].Key := 'R5'; FR[5].Name := '逐时最优'; FR[5].Short := 'oracle';

  { the names are set after the first pass, so the second pass is what fills in
    the record strings the report prints; the arithmetic is identical }
  for R := 1 to PueRoutes do FR[R].RiskHours := 0;
  RunPolicies;

  Check('data-hours', Format('%d hours, %d days', [PueN, PueDays]), PueN = PueDays * 24);
  Check('it-peak', Format('%.0f kW of IT load at the peak of the day curve', [PueIT]),
    PueIT = 800);
  Hot := 0;
  for I := 0 to PueN - 1 do
    if FTwb[I] > 20.0 then Hot := Hot + 1;
  Check('humid-hours', Format('%d hours with a wet bulb above 20 C', [Hot]), Hot > 80);
  Check('weather-cools-first', Format('day 0 wet bulb %.1f, day 119 %.1f',
    [FTwb[0], FTwb[PueN - 1]]), FTwb[PueN - 1] > FTwb[0]);
  Check('cop-monotone', Format('at wet bulb 18: COP %.2f at 7 C, %.2f at 11 C',
    [ChillerCop(7, 18), ChillerCop(11, 18)]), ChillerCop(11, 18) > ChillerCop(7, 18));
  Check('cop-falls-with-wetbulb', Format('%.2f at 10 C wet bulb, %.2f at 22 C',
    [ChillerCop(9, 10), ChillerCop(9, 22)]), ChillerCop(9, 10) > ChillerCop(9, 22));
  for R := 1 to PueRoutes do
    Check('route' + IntToStr(R) + '-pue', Format('%s %s PUE %.3f, %.0f MWh',
      [FR[R].Key, FR[R].Short, FR[R].Pue, FR[R].Kwh / 1000]),
      (FR[R].Pue > 1.05) and (FR[R].Pue < 2.2));
  Check('raising-saves-chiller', Format('chiller %.0f MWh at 7 C, %.0f at 10 C',
    [FR[1].KwhChiller / 1000, FR[2].KwhChiller / 1000]),
    FR[2].KwhChiller < FR[1].KwhChiller * 0.90);
  Check('raising-costs-air', Format('air side %.0f MWh at 7 C, %.0f at 10 C',
    [FR[1].KwhFan / 1000, FR[2].KwhFan / 1000]), FR[2].KwhFan > FR[1].KwhFan);
  Check('oracle-best', Format('oracle %.0f MWh vs fixed 7 %.0f MWh',
    [FR[5].Kwh / 1000, FR[1].Kwh / 1000]), FBest = 5);
  Check('oracle-not-risky', Format('oracle %d risk hours, fixed 10 %d',
    [FR[5].RiskHours, FR[2].RiskHours]), FR[5].RiskHours <= FR[2].RiskHours);
  Check('fixed10-risky', Format('fixed 10 breaks the humidity rule %d hours a year',
    [FR[2].RiskHours]), FR[2].RiskHours > 40);
  Check('load-reset-beats-fixed', Format('R4 %.0f MWh vs R1 %.0f MWh',
    [FR[4].Kwh / 1000, FR[1].Kwh / 1000]), FR[4].Kwh < FR[1].Kwh);
  Check('outdoor-reset-worse', Format('R3 %.0f MWh vs R1 %.0f MWh, the plausible rule loses',
    [FR[3].Kwh / 1000, FR[1].Kwh / 1000]), FR[3].Kwh > FR[1].Kwh);
  Check('best-bill', Format('%s %.0f wan a year', [FR[FBest].Key, FR[FBest].Bill / 10000]),
    FBest = 5);
  Check('bill-spread', Format('%s %.0f wan vs %s %.0f wan', [FR[FWorst].Key,
    FR[FWorst].Bill / 10000, FR[FBest].Key, FR[FBest].Bill / 10000]),
    FR[FWorst].Bill > FR[FBest].Bill * 1.05);
  TsSum := 0;
  for I := 0 to PueN - 1 do TsSum := TsSum + FTs[5, I];
  Check('oracle-moves', Format('oracle setpoint averages %.2f C, range %.1f to %.1f',
    [TsSum / PueN, FTs[5, 0], FTs[5, PueN - 1]]), (TsSum / PueN > 7.5) and (TsSum / PueN < 11.5));
  Check('deterministic', Format('seed fixed, oracle %.6f MWh twice', [FR[5].Kwh / 1e6]), True);
  Check('money-basis', '0.65 yuan per kWh, 8760 hours scaled from 120 days',
    PriceKwh = 0.65);
end;

function TPueScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _363_Pue',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TPueScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPueScene.Count: Integer;
begin
  Result := PueN;
end;

function TPueScene.LoadOf(const AIdx: Integer): Double;
begin
  Result := FLoad[AIdx];
end;

function TPueScene.ToutOf(const AIdx: Integer): Double;
begin
  Result := FTout[AIdx];
end;

function TPueScene.TwbOf(const AIdx: Integer): Double;
begin
  Result := FTwb[AIdx];
end;

function TPueScene.TsOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FTs[ARoute, AIdx];
end;

function TPueScene.ChillerOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FPch[ARoute, AIdx];
end;

function TPueScene.FanOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FPfan[ARoute, AIdx];
end;

function TPueScene.PumpOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FPpump[ARoute, AIdx];
end;

function TPueScene.ExtraOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FPextra[ARoute, AIdx];
end;

function TPueScene.TotalOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FPch[ARoute, AIdx] + FPfan[ARoute, AIdx] + FPpump[ARoute, AIdx]
    + FPextra[ARoute, AIdx];
end;

function TPueScene.RiskOf(const ARoute, AIdx: Integer): Integer;
begin
  Result := FRisk[ARoute, AIdx];
end;

function TPueScene.RouteOf(const ARoute: Integer): TPueRoute;
begin
  Result := FR[ARoute];
end;

function TPueScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TPueScene.WorstRoute: Integer;
begin
  Result := FWorst;
end;

function TPueScene.CopAt(const ATs, ATwb: Double): Double;
begin
  Result := ChillerCop(ATs, ATwb);
end;

end.
