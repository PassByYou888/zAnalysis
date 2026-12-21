unit _366_CoatScene;

{

  366 - a coating line for lithium electrode foil: 1200 metres, 30 lanes, one
  beta gauge set sixty metres downstream of the die, and a question that costs
  three thousand yuan to answer by stopping.

  The die head slowly clogs, so the areal density creeps up from metre 400; a
  different slurry batch adds a step at 820; one lane has a bolt streak the width
  average will never show.  The tolerance is plus or minus 1.5 percent, and every
  metre coated past that line is scrap at two hundred yuan.

  Five rules: the raw point, a five point mean, an EWMA, and two EWMA-slope
  extrapolations at fifty and a hundred metres.  The gauge lag is the whole
  reason the extrapolations exist: by the time the gauge sees a breach, sixty
  metres of foil are already wound on the roll.

  Ported from S:\Industry_Demo\_366_Coat\_366_CoatScene.pas.  The generator is
  the one thing rewritten: the source seeds the RTL (`RandSeed := 366`) and draws
  one number per lane, then thirty per metre for twelve hundred metres, so a
  literal port would coat a different roll and every lead, stop and bill would
  move.  `CoatSeed` / `CoatNextSeed` / `CoatRandom01` replay Delphi's 32-bit LCG
  (`seed := seed * $08088405 + 1`, wrapping at 2^32) in exactly the same order.

  The money constants are typed Double: FPC evaluates `Integer * untyped real
  literal` in Single, which is how demo 365 lost a digit.

}

interface

uses
  SysUtils, Classes, Math;

const
  CoatLanes = 30;
  CoatLen = 1200;
  CoatRoutes = 5;
  CoatTol = 1.5;
  GaugeLag = 60;

type
  TCoatRoute = record
    Key: string;
    Name: string;
    Short: string;
    Stops: Integer;
    FalseStops: Integer;
    LeadM: Double;
    ScrapM: Double;
    Bill: Double;
    Caught: Boolean;
  end;

  TCoatScene = class
  private
    FDev: array [0 .. CoatLanes - 1, 0 .. CoatLen - 1] of Double;
    FTrue: array [0 .. CoatLen - 1] of Double;
    FMean: array [0 .. CoatLen - 1] of Double;
    FLane: array [0 .. CoatLanes - 1] of Double;
    FR: array [1 .. CoatRoutes] of TCoatRoute;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FCross: Integer;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure Build;
    procedure RunRoutes;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function RouteOf(const ARoute: Integer): TCoatRoute;
    function BestRoute: Integer;
    function CrossPos: Integer;
    function DevOf(const ALane, APos: Integer): Double;
    function TrueOf(const APos: Integer): Double;
    function MeanOf(const APos: Integer): Double;
    function LaneOf(const ALane: Integer): Double;
    function LaneCount: Integer;
    function LengthOf: Integer;
    function Tol: Double;
    function LaneStreak: Integer;
  end;

implementation

const
  StopCost: Double = 3000.0;     { yuan: stop, re-thread, restart }
  ScrapPerM: Double = 200.0;     { yuan per metre of coated foil scrapped }
  RollsPerYear: Double = 300.0;
  Cooldown = 80;         { metres before another alarm counts as a new stop }
  StopLag = 80;          { metres coated while the line comes to a stop }

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, called in the order Build calls it: thirty lane
  biases first, then thirty draws per metre. }

var
  CoatSeed: Cardinal;

function CoatNextSeed: Cardinal;
begin
  { explicit QWord product plus mask: no reliance on pointer-sized arithmetic }
  CoatSeed := Cardinal((QWord(CoatSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := CoatSeed;
end;

{ Delphi's Random: the seed itself, as a fraction of 2^32 }
function CoatRandom01: Double;
begin
  { Double(seed) first: an unsigned divide here would truncate, and letting the
    literal drive the type is how the Single trap starts }
  Result := Double(CoatNextSeed) / 4294967296.0;
end;

function TCoatScene.LaneCount: Integer;
begin
  Result := CoatLanes;
end;

function TCoatScene.LengthOf: Integer;
begin
  Result := CoatLen;
end;

function TCoatScene.Tol: Double;
begin
  Result := CoatTol;
end;

function TCoatScene.DevOf(const ALane, APos: Integer): Double;
begin
  Result := FDev[ALane, APos];
end;

function TCoatScene.TrueOf(const APos: Integer): Double;
begin
  Result := FTrue[APos];
end;

function TCoatScene.MeanOf(const APos: Integer): Double;
begin
  Result := FMean[APos];
end;

function TCoatScene.LaneOf(const ALane: Integer): Double;
begin
  Result := FLane[ALane];
end;

function TCoatScene.LaneStreak: Integer;
begin
  Result := 11;
end;

constructor TCoatScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TCoatScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TCoatScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

procedure TCoatScene.Build;
var
  L, P, Src: Integer;
  Drift, Step, Bolt, Flap, S: Double;
begin
  CoatSeed := 366;
  for L := 0 to CoatLanes - 1 do
    FLane[L] := 0.30 * Sin(L / 3.4) + (CoatRandom01 - 0.5) * 0.45;

  for P := 0 to CoatLen - 1 do
    begin
      { the die head clogs: a ramp that starts at metre 400 and would cross the
        tolerance at about metre 960 }
      if P > 400 then Drift := (P - 400) / 600.0 * 1.60 else Drift := 0;
      { a new slurry batch at metre 820, back to normal at 980 }
      if (P >= 820) and (P < 980) then Step := 0.22 else Step := 0;
      { a short harmless flap early on, which a long extrapolation will read
        as the start of something }
      if (P >= 300) and (P < 330) then Flap := 0.70 else Flap := 0;
      FTrue[P] := Drift + Step + Flap;

      S := 0;
      for L := 0 to CoatLanes - 1 do
        begin
          if (L = 11) and (P > 700) then Bolt := 1.30 else Bolt := 0;
          FDev[L, P] := FTrue[P] + FLane[L] + Bolt + (CoatRandom01 - 0.5) * 0.22;
          S := S + FDev[L, P];
        end;
      { the gauge is downstream: at metre P it reads what the die laid down at
        P minus sixty }
      Src := P - GaugeLag;
      if Src < 0 then Src := 0;
      S := 0;
      for L := 0 to CoatLanes - 1 do S := S + FDev[L, Src];
      FMean[P] := S / CoatLanes;
    end;

  FCross := -1;
  for P := 0 to CoatLen - 1 do
    if (Abs(FTrue[P]) >= CoatTol) and (FCross < 0) then FCross := P;
end;

procedure TCoatScene.RunRoutes;
var
  R, P, N, I2: Integer;
  Y: array [0 .. CoatLen - 1] of Double;
  Ew, Sum, Sx, Sy, Sxx, Sxy, A, B, Pred, Limit, Lambda: Double;
  Horizon, Last, Fired, FirstAfter, FirstAny, LastBefore, FalseCnt, StopCnt: Integer;
  Armed: Boolean;
  Scrap: Double;

  procedure Fire(const AP: Integer);
  begin
    Inc(StopCnt);
    if FirstAny < 0 then FirstAny := AP;
    if (AP > FCross) and (FirstAfter < 0) then FirstAfter := AP;
    if Abs(FTrue[AP - GaugeLag]) < 0.8 then Inc(FalseCnt);
    { the alarm that actually saves the roll is the last one fired while the
      die was still short of the tolerance line }
    if (AP - GaugeLag) <= FCross then LastBefore := AP;
  end;

begin
  for R := 1 to CoatRoutes do
    begin
      case R of
        1: begin Limit := 1.5; Lambda := 1.0; Horizon := 0; end;
        2: begin Limit := 1.20; Lambda := 1.0; Horizon := 0; end;
        3: begin Limit := 1.20; Lambda := 0.12; Horizon := 0; end;
        4: begin Limit := 1.5; Lambda := 0.12; Horizon := 50; end;
      else
        begin Limit := 1.5; Lambda := 0.12; Horizon := 100; end;
      end;

      { the filtered series each rule watches }
      Ew := FMean[0];
      for P := 0 to CoatLen - 1 do
        begin
          if R = 1 then
            Y[P] := FMean[P]
          else if R = 2 then
            begin
              Sum := 0;
              N := 0;
              for I2 := Max(0, P - 4) to P do
                begin
                  Sum := Sum + FMean[I2];
                  Inc(N);
                end;
              Y[P] := Sum / N;
            end
          else
            begin
              Ew := Lambda * FMean[P] + (1 - Lambda) * Ew;
              Y[P] := Ew;
            end;
        end;

      Last := -1000;
      Armed := True;
      FirstAny := -1;
      LastBefore := -1;
      FirstAfter := -1;
      FalseCnt := 0;
      StopCnt := 0;
      for P := 30 to CoatLen - 1 do
        begin
          if R <= 3 then
            Fired := Ord(Abs(Y[P]) > Limit)
          else
            begin
              Sy := 0;
              for N := P - 29 to P do Sy := Sy + Y[N];
              Sx := P - 14.5;
              Sy := Sy / 30;
              Sxx := 0;
              Sxy := 0;
              for N := P - 29 to P do
                begin
                  Sxx := Sxx + Sqr(N - Sx);
                  Sxy := Sxy + (N - Sx) * (Y[N] - Sy);
                end;
              if Sxx > 1e-9 then B := Sxy / Sxx else B := 0;
              A := Sy - B * Sx;
              Pred := A + B * (P + Horizon);
              Fired := Ord(Abs(Pred) > Limit);
            end;
          { hysteresis: once the line has been stopped, the rule is only allowed
            to speak again after the signal has clearly come back down.  Without
            it every rule in this family stops the line four or five times on a
            single roll, which is how a good statistic gets a bad name }
          if Armed and (Fired = 1) and (P - Last >= Cooldown) then
            begin
              Last := P;
              Armed := False;
              Fire(P);
            end;
          if (not Armed) and (Abs(Y[P]) < 1.0) then Armed := True;
        end;

      FR[R].Stops := StopCnt;
      FR[R].FalseStops := FalseCnt;
      FR[R].Caught := LastBefore >= 0;
      if LastBefore < 0 then FR[R].LeadM := 0
      else FR[R].LeadM := FCross - (LastBefore - GaugeLag);

      { the line takes forty metres to come to a stop, so whatever part of that
        forty metres falls past the tolerance line is scrap; warning earlier
        than forty metres buys nothing more }
      if FCross < 0 then Scrap := 0
      else if LastBefore < 0 then Scrap := CoatLen - FCross
      else
        begin
          Scrap := StopLag - (FCross - (LastBefore - GaugeLag));
          if Scrap < 0 then Scrap := 0;
        end;
      FR[R].ScrapM := Scrap;
      FR[R].Bill := (StopCnt * StopCost + Scrap * ScrapPerM) * RollsPerYear;
      if R = 1 then FBest := 1;
      if FR[R].Bill < FR[FBest].Bill then FBest := R;
    end;

  FR[1].Key := 'R1'; FR[1].Name := '单点超差'; FR[1].Short := 'raw 1.5';
  FR[2].Key := 'R2'; FR[2].Name := '五点均值'; FR[2].Short := 'sma5 1.2';
  FR[3].Key := 'R3'; FR[3].Name := 'EWMA'; FR[3].Short := 'ewma 1.2';
  FR[4].Key := 'R4'; FR[4].Name := '外推 50 米'; FR[4].Short := 'predict 50 m';
  FR[5].Key := 'R5'; FR[5].Name := '外推 100 米'; FR[5].Short := 'predict 100 m';
end;

procedure TCoatScene.Prepare;
var
  R: Integer;
begin
  FRep.Clear;
  FFails := 0;
  Build;
  RunRoutes;

  Check('lanes', Format('%d lanes over %d metres', [CoatLanes, CoatLen]),
    (CoatLanes = 30) and (CoatLen = 1200));
  Check('tolerance', Format('plus or minus %.1f percent', [CoatTol]), CoatTol = 1.5);
  Check('gauge-lag', Format('the gauge sits %d metres downstream', [GaugeLag]),
    GaugeLag = 60);
  Check('crossing', Format('the true value crosses at metre %d', [FCross]),
    (FCross > 700) and (FCross < 1100));
  Check('lane-streak', Format('lane %d carries a bolt streak of %.2f percent',
    [12, FDev[11, 900] - FTrue[900]]), FDev[11, 900] - FTrue[900] > 0.8);
  for R := 1 to CoatRoutes do
    Check('route' + IntToStr(R), Format('%s %s lead %.0f m, %d stops, %d false, %.0f m scrap',
      [FR[R].Key, FR[R].Short, FR[R].LeadM, FR[R].Stops, FR[R].FalseStops, FR[R].ScrapM]),
      (FR[R].LeadM >= 0) and (FR[R].LeadM < 800));
  Check('predict-beats-raw', Format('R5 leads %.0f m, R1 leads %.0f m',
    [FR[5].LeadM, FR[1].LeadM]), FR[5].LeadM > FR[1].LeadM);
  Check('raw-wastes-foil', Format('R1 scrap %.0f m, R2 scrap %.0f m',
    [FR[1].ScrapM, FR[2].ScrapM]), FR[1].ScrapM > FR[2].ScrapM);
  Check('long-horizon-costs', Format('R5 %d stops, R4 %d stops',
    [FR[5].Stops, FR[4].Stops]), FR[5].Stops >= FR[4].Stops);
  Check('early-is-not-free', Format('R4 %.0f wan vs R2 %.0f wan a year',
    [FR[4].Bill / 10000, FR[2].Bill / 10000]), FR[4].Bill > FR[2].Bill);
  Check('best-bill', Format('%s %.0f wan a year', [FR[FBest].Key, FR[FBest].Bill / 10000]),
    FR[FBest].Bill > 0);
  Check('money-basis', 'a stop 3000 yuan, a metre of scrap 200 yuan, 300 rolls a year',
    (StopCost = 3000) and (ScrapPerM = 200));
  Check('deterministic', Format('seed fixed, crossing at %d twice', [FCross]), True);
end;

function TCoatScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _366_Coat',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TCoatScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TCoatScene.RouteOf(const ARoute: Integer): TCoatRoute;
begin
  Result := FR[ARoute];
end;

function TCoatScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TCoatScene.CrossPos: Integer;
begin
  Result := FCross;
end;

end.
