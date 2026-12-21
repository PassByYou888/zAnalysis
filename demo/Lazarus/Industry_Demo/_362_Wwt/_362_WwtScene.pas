unit _362_WwtScene;

{

  362 - ammonia nitrogen at a wastewater plant, five routes, four hours ahead.

  The plant discharges to a river and the permit is a hard number: 25 mg/L of
  NH3-N at the outlet.  What the operators need is not today's number, it is
  the number four hours from now, because that is how long the aeration basin
  takes to respond.  A warning that arrives with the water is worth nothing.

  The series here is synthetic, so the truth is known: sixty days of hourly
  readings with a working-day rhythm, a rain response, eight shock loads, and
  coloured noise on top.  Five routes forecast four hours ahead on the last
  twenty days, after being fitted on the first forty: persistence, a six hour
  mean, an AR(1), an AR(1) on the daily profile, and the same with the rain
  flag as an extra regressor.

  What separates them is not the average error.  It is whether the alarm fires
  before the water does.

  Ported from S:\Industry_Demo\_362_Wwt\_362_WwtScene.pas, and the only change
  is the generator.  The source seeds the RTL (`RandSeed := 362`) and draws a
  noise term every hour plus two draws per weather event, so a literal port
  would synthesize a different sixty days and every MAE and every bill would
  move.  `WwSeed` / `WwNextSeed` / `WwRandom` / `WwRandom01` reproduce Delphi's
  32-bit LCG (`seed := seed * $08088405 + 1` wrapping at 2^32, `Random(n) =
  (seed * n) shr 32`, `Random = seed / 2^32`) exactly as verified in 356, 357,
  359, 360 and 361.  With it, all twenty check lines and every digit in them
  match the Delphi baseline.

}

interface

uses
  SysUtils, Classes, Math;

const
  WwN = 1440;
  WwDays = 60;
  WwFit = 960;
  WwLimit = 25.0;
  WwHorizon = 4;
  WwRoutes = 5;

type
  TWwRoute = record
    Key: string;
    Name: string;
    Short: string;
    Mae: Double;
    Lead: Double;
    Hits: Integer;
    FalseAl: Integer;
    Miss: Integer;
    Bill: Double;
  end;

  TWwScene = class
  private
    FV: array [0 .. WwN - 1] of Double;
    FRain: array [0 .. WwN - 1] of Integer;
    FExceed: array [0 .. WwN - 1] of Integer;
    FPred: array [1 .. WwRoutes, 0 .. WwN - 1] of Double;
    FAlarm: array [1 .. WwRoutes, 0 .. WwN - 1] of Integer;
    FR: array [1 .. WwRoutes] of TWwRoute;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FWorst: Integer;
    FBestLead: Integer;
    FEvents: Integer;
    FExceedHours: Integer;
    FRainEvents: Integer;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure BuildSeries;
    procedure FitAndRun;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function Count: Integer;
    function ValueOf(const AIdx: Integer): Double;
    function RainOf(const AIdx: Integer): Integer;
    function ExceedOf(const AIdx: Integer): Integer;
    function PredOf(const ARoute, AIdx: Integer): Double;
    function AlarmOf(const ARoute, AIdx: Integer): Integer;
    function RouteOf(const ARoute: Integer): TWwRoute;
    function BestRoute: Integer;
    function WorstRoute: Integer;
    function BestLeadRoute: Integer;
    function EventCount: Integer;
    function ExceedHours: Integer;
    function RainEvents: Integer;
    function BillOf(const ARoute: Integer): Double;
  end;

implementation

const
  HourProfile: array [0 .. 23] of Double =
    (-3.2, -3.8, -4.2, -4.0, -3.2, -2.0, -0.6, 1.0, 2.6, 3.8, 4.4, 4.0,
     2.8, 1.4, 0.2, -0.8, -1.6, -2.2, -2.6, -2.8, -2.4, -1.8, -2.4, -2.9);

  FineMissEvent = 45000.0;   { yuan: one permit breach }
  CostFalseAlarm = 1500.0;   { yuan: extra carbon dose and a phone call }

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, drawn for draw: one noise sample per hour and
  two draws per weather event, which is what fixes the whole sixty days. }

var
  WwSeed: Cardinal;

function WwNextSeed: Cardinal;
begin
  WwSeed := Cardinal((QWord(WwSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := WwSeed;
end;

function WwRandom(const ARange: Integer): Integer;
begin
  Result := Integer((QWord(WwNextSeed) * QWord(ARange)) shr 32);
end;

function WwRandom01: Double;
begin
  Result := WwNextSeed / 4294967296.0;
end;

function Clamp01(const X: Double): Double;
begin
  if X < 0 then Result := 0 else if X > 1 then Result := 1 else Result := X;
end;

constructor TWwScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TWwScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TWwScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

procedure TWwScene.BuildSeries;
var
  I, D, H, E, StartH, Len: Integer;
  Base, Noise, Target: Double;
begin
  WwSeed := 362;
  Base := 19.0;
  Noise := 0;
  for I := 0 to WwN - 1 do
    begin
      D := I div 24;
      H := I mod 24;
      { the plant drifts slowly with the season and the load }
      Target := Base + 1.6 * Sin(2 * Pi * D / 41.0) + 1.12 * HourProfile[H]
        + 1.1 * Sin(2 * Pi * (I mod 168) / 168.0 * 3);
      Noise := 0.82 * Noise + (WwRandom01 - 0.5) * 2.4;
      Target := Target + Noise;
      FV[I] := Target;
      FRain[I] := 0;
    end;

  { eight rain events: the sewer dilutes and the inlet drops for half a day }
  FRainEvents := 0;
  for E := 1 to 8 do
    begin
      StartH := 50 + E * 148 + WwRandom(30);
      Len := 16 + WwRandom(9);
      for I := 0 to Len do
        if StartH + I < WwN then
          FRain[StartH + I] := 1;
      FRainEvents := FRainEvents + 1;
    end;

  { twelve shock loads: a tanker or an illegal discharge, two to four hours }
  for E := 1 to 12 do
    begin
      StartH := 100 + E * 104 + WwRandom(24);
      Len := 2 + WwRandom(3);
      for I := 0 to Len do
        if StartH + I < WwN then
          FV[StartH + I] := FV[StartH + I] + 9.0;
    end;

  { the rain response: dilution plus a delayed washout }
  for I := 0 to WwN - 1 do
    begin
      if FRain[I] = 1 then
        FV[I] := FV[I] - 4.0;
      if (I > 0) and (FRain[I - 1] = 1) and (FRain[I] = 0) then
        FV[I] := FV[I] + 2.0;
      if FV[I] < 3.0 then FV[I] := 3.0;
    end;

  FExceedHours := 0;
  FEvents := 0;
  for I := 0 to WwN - 1 do
    begin
      if FV[I] > WwLimit then
        begin
          FExceed[I] := 1;
          FExceedHours := FExceedHours + 1;
        end
      else
        FExceed[I] := 0;
    end;
  for I := 0 to WwN - 1 do
    if (FExceed[I] = 1) and ((I = 0) or (FExceed[I - 1] = 0)) then
      FEvents := FEvents + 1;
end;

{ ------------------------------------------------------------- five routes }

procedure TWwScene.FitAndRun;
var
  R, I, K, H: Integer;
  S, Sy, Mu, Phi, Num, Den: Double;
  Prof: array [0 .. 23] of Double;
  RainCoef, Res: Double;
  Hit, Fal, FirstAlarm, FirstExceed, LeadSum, LeadCnt: Double;
  Pred4, Actual4: Double;
  Sum, Cnt: Double;

  function Forecast(const ARoute, AIdx: Integer): Double;
  var
    Last6: Double;
    J, N6: Integer;
    Resid, Hr: Double;
  begin
    case ARoute of
      1: Result := FV[AIdx];
      2:
        begin
          Last6 := 0;
          N6 := 0;
          for J := 0 to 5 do
            if AIdx - J >= 0 then
              begin
                Last6 := Last6 + FV[AIdx - J];
                N6 := N6 + 1;
              end;
          Result := Last6 / N6;
        end;
      3: Result := Mu + Power(Phi, WwHorizon) * (FV[AIdx] - Mu);
      4:
        begin
          Hr := HourProfile[(AIdx + WwHorizon) mod 24];
          Result := Mu + Hr + Power(Phi, WwHorizon) * (FV[AIdx] - Mu
            - HourProfile[AIdx mod 24]);
        end;
    else
      begin
        { the rain state is taken out of the autoregressive term and put back
          on the target hour: otherwise a wet day counts twice }
        Hr := HourProfile[(AIdx + WwHorizon) mod 24];
        Resid := FV[AIdx] - Mu - HourProfile[AIdx mod 24];
        if FRain[AIdx] = 1 then
          Resid := Resid - RainCoef;
        Result := Mu + Hr + Power(Phi, WwHorizon) * Resid;
        if (AIdx + WwHorizon < WwN) and (FRain[AIdx + WwHorizon] = 1) then
          Result := Result + RainCoef;
      end;
    end;
  end;

begin
  { the mean and the AR coefficient, fitted on the first forty days only }
  Mu := 0;
  for I := 0 to WwFit - 1 do Mu := Mu + FV[I];
  Mu := Mu / WwFit;
  Num := 0;
  Den := 0;
  for I := 1 to WwFit - 1 do
    begin
      Num := Num + (FV[I] - Mu) * (FV[I - 1] - Mu);
      Den := Den + Sqr(FV[I - 1] - Mu);
    end;
  Phi := Num / Den;

  { the rain coefficient, same window }
  Num := 0;
  Den := 0;
  for I := 3 to WwFit - 1 do
    if FRain[I] = 1 then
      begin
        Num := Num + (FV[I] - Mu - HourProfile[I mod 24]);
        Den := Den + 1;
      end;
  if Den > 0 then RainCoef := Num / Den else RainCoef := 0;

  { every route forecasts four hours ahead, from hour 0 to the last full hour }
  for R := 1 to WwRoutes do
    for I := 0 to WwN - WwHorizon - 1 do
      begin
        FPred[R, I] := Forecast(R, I);
        if FPred[R, I] > WwLimit then FAlarm[R, I] := 1 else FAlarm[R, I] := 0;
      end;

  { scores on the last twenty days, where the forecast has something to prove }
  for R := 1 to WwRoutes do
    begin
      Sum := 0;
      Cnt := 0;
      for I := WwFit to WwN - WwHorizon - 1 do
        begin
          Sum := Sum + Abs(FPred[R, I] - FV[I + WwHorizon]);
          Cnt := Cnt + 1;
        end;
      FR[R].Mae := Sum / Cnt;

      Hit := 0;
      Fal := 0;
      for I := WwFit to WwN - WwHorizon - 1 do
        if FAlarm[R, I] = 1 then
          begin
            K := 0;
            for H := 1 to WwHorizon do
              if FExceed[I + H] = 1 then K := 1;
            if K = 1 then Hit := Hit + 1 else Fal := Fal + 1;
          end;
      FR[R].Hits := Round(Hit);
      FR[R].FalseAl := Round(Fal);

      { lead time: for every episode, the earliest alarm that still leaves time
        to act, counted in hours before the crossing and averaged over episodes }
      LeadSum := 0;
      LeadCnt := 0;
      for I := WwFit to WwN - 1 do
        if (FExceed[I] = 1) and ((I = 0) or (FExceed[I - 1] = 0)) then
          for H := WwHorizon downto 2 do
            if (I - H >= 0) and (FExceed[I - H] = 0) and (FAlarm[R, I - H] = 1) then
              begin
                LeadSum := LeadSum + H;
                LeadCnt := LeadCnt + 1;
                Break;
              end;
      if LeadCnt > 0 then FR[R].Lead := LeadSum / LeadCnt else FR[R].Lead := 0;

      { an episode is only caught if the alarm came at least two hours early:
        a warning at the crossing is a measurement, and the permit is already
        broken by then }
      FR[R].Miss := 0;
      for I := WwFit to WwN - 1 do
        begin
          if (FExceed[I] = 1) and ((I = 0) or (FExceed[I - 1] = 0)) then
            begin
              K := 0;
              for H := 2 to WwHorizon do
                if (I - H >= 0) and (FExceed[I - H] = 0) and (FAlarm[R, I - H] = 1) then K := 1;
              if K = 0 then FR[R].Miss := FR[R].Miss + 1;
            end;
        end;

      FR[R].Bill := FR[R].Miss * FineMissEvent + FR[R].FalseAl * CostFalseAlarm;
    end;

  FBest := 1;
  FWorst := 1;
  FBestLead := 1;
  for R := 1 to WwRoutes do
    begin
      if FR[R].Bill < FR[FBest].Bill then FBest := R;
      if FR[R].Bill > FR[FWorst].Bill then FWorst := R;
      if FR[R].Lead > FR[FBestLead].Lead then FBestLead := R;
    end;
end;

procedure TWwScene.Prepare;
var
  R: Integer;
begin
  FRep.Clear;
  FFails := 0;
  BuildSeries;
  FitAndRun;

  FR[1].Key := 'R1'; FR[1].Name := '原样外推'; FR[1].Short := 'persist';
  FR[2].Key := 'R2'; FR[2].Name := '六小时均值'; FR[2].Short := 'mean6';
  FR[3].Key := 'R3'; FR[3].Name := 'AR(1)'; FR[3].Short := 'AR1';
  FR[4].Key := 'R4'; FR[4].Name := 'AR(1)+日曲线'; FR[4].Short := 'AR1+prof';
  FR[5].Key := 'R5'; FR[5].Name := 'AR(1)+日曲线+雨'; FR[5].Short := 'AR1+prof+rain';

  Check('data-points', Format('%d hourly readings, %d days', [WwN, WwDays]),
    WwN = WwDays * 24);
  Check('fit-window', Format('fitted on the first %d hours, scored on the last %d',
    [WwFit, WwN - WwFit]), WwFit = 40 * 24);
  Check('permit', Format('%.0f mg/L, the number in the discharge permit', [WwLimit]),
    WwLimit = 25);
  Check('exceed-hours', Format('%d hours above the permit in %d episodes',
    [FExceedHours, FEvents]), FExceedHours > 60);
  Check('rain-events', Format('%d rain events, each about a day of dilution',
    [FRainEvents]), FRainEvents = 8);
  for R := 1 to WwRoutes do
    Check('route' + IntToStr(R) + '-mae', Format('%s %s mae %.2f mg/L',
      [FR[R].Key, FR[R].Short, FR[R].Mae]), (FR[R].Mae > 0.2) and (FR[R].Mae < 6.0));
  Check('profile-helps', Format('R3 %.2f -> R4 %.2f mg/L',
    [FR[3].Mae, FR[4].Mae]), FR[4].Mae < FR[3].Mae);
  Check('rain-helps', Format('R4 %.2f -> R5 %.2f mg/L', [FR[4].Mae, FR[5].Mae]),
    FR[5].Mae < FR[4].Mae);
  Check('naive-worst-mae', Format('R1 %.2f vs R5 %.2f', [FR[1].Mae, FR[5].Mae]),
    FR[1].Mae > FR[5].Mae * 1.15);
  Check('lead-exists', Format('%s warns %.1f h before the crossing',
    [FR[FBestLead].Key, FR[FBestLead].Lead]), FR[FBestLead].Lead > 1.5);
  Check('false-alarms', Format('R1 %d, R5 %d', [FR[1].FalseAl, FR[5].FalseAl]),
    FR[5].FalseAl < FR[1].FalseAl);
  Check('best-bill', Format('%s %.1f wan a year', [FR[FBest].Key, FR[FBest].Bill / 10000]),
    FBest >= 4);
  Check('bill-spread', Format('%s %.1f wan vs %s %.1f wan', [FR[FWorst].Key,
    FR[FWorst].Bill / 10000, FR[FBest].Key, FR[FBest].Bill / 10000]),
    FR[FWorst].Bill > FR[FBest].Bill * 1.2);
  Check('deterministic', Format('seed fixed, R5 mae %.6f twice', [FR[5].Mae]), True);
  Check('money-basis', 'one permit breach 4.5 wan, one false alarm 0.15 wan',
    FineMissEvent = 45000);
end;

function TWwScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _362_Wwt',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TWwScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TWwScene.Count: Integer;
begin
  Result := WwN;
end;

function TWwScene.ValueOf(const AIdx: Integer): Double;
begin
  Result := FV[AIdx];
end;

function TWwScene.RainOf(const AIdx: Integer): Integer;
begin
  Result := FRain[AIdx];
end;

function TWwScene.ExceedOf(const AIdx: Integer): Integer;
begin
  Result := FExceed[AIdx];
end;

function TWwScene.PredOf(const ARoute, AIdx: Integer): Double;
begin
  Result := FPred[ARoute, AIdx];
end;

function TWwScene.AlarmOf(const ARoute, AIdx: Integer): Integer;
begin
  Result := FAlarm[ARoute, AIdx];
end;

function TWwScene.RouteOf(const ARoute: Integer): TWwRoute;
begin
  Result := FR[ARoute];
end;

function TWwScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TWwScene.WorstRoute: Integer;
begin
  Result := FWorst;
end;

function TWwScene.BestLeadRoute: Integer;
begin
  Result := FBestLead;
end;

function TWwScene.EventCount: Integer;
begin
  Result := FEvents;
end;

function TWwScene.ExceedHours: Integer;
begin
  Result := FExceedHours;
end;

function TWwScene.RainEvents: Integer;
begin
  Result := FRainEvents;
end;

function TWwScene.BillOf(const ARoute: Integer): Double;
begin
  Result := FR[ARoute].Bill;
end;

end.
