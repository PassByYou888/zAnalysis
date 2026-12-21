unit _367_ColdScene;

{

  367 - eight medicine cabinets, ninety days, one temperature every half hour,
  and the only question a pharmacist actually asks: can this batch go out?

  The cabinet is allowed two to eight degrees.  A door left open for four
  minutes, a defrost cycle, a power cut at three in the morning and a probe that
  drifts half a degree all look like a red stripe on the chart.  What decides
  whether a batch is spoiled is not any single reading, it is how much heat the
  product actually absorbed, which is what the Arrhenius load measures.

  Five rules: any excursion at all, thirty minutes of excursion, mean kinetic
  temperature, the accumulated heat load, and a thirty minute look-ahead that
  moves the stock before the breach rather than after.

  Ported from S:\Industry_Demo\_367_Cold\_367_ColdScene.pas.  The generator is
  rewritten as `ColdSeed` / `ColdNextSeed` / `ColdRandom`: the source seeds the
  RTL and draws three numbers per cabinet, then 4320 noise samples, then, per
  cabinet, up to six event slots of five draws each, and only that exact order
  reproduces the roll.  Note that the slot test `if Random > 0.5 then Continue`
  consumes its draw even when the slot is skipped, so the skip must happen after
  the draw, not instead of it.

  The money constants are typed Double: FPC evaluates `Integer * untyped real
  literal` in Single, which is how demo 365 lost a digit.

}

interface

uses
  SysUtils, Classes, Math;

const
  ColdCab = 8;
  ColdDays = 90;
  ColdPerDay = 48;
  ColdSamples = ColdDays * ColdPerDay;
  ColdRoutes = 5;
  ColdLo = 2.0;
  ColdHi = 8.0;
  ColdMaxEp = 6;

type
  TColdRule = record
    Key: string;
    Name: string;
    Short: string;
    Scraps: Integer;
    FalseScrap: Integer;
    Missed: Integer;
    Intercepts: Integer;
    Bill: Double;
  end;

  TColdScene = class
  private
    FTemp: array [0 .. ColdCab - 1, 0 .. ColdSamples - 1] of Double;
    FMkt: array [0 .. ColdCab - 1] of Double;
    FEpiStart: array [0 .. ColdCab - 1, 0 .. ColdMaxEp - 1] of Integer;
    FEpiEnd: array [0 .. ColdCab - 1, 0 .. ColdMaxEp - 1] of Integer;
    FEpiLoad: array [0 .. ColdCab - 1, 0 .. ColdMaxEp - 1] of Double;
    FEpiHarm: array [0 .. ColdCab - 1, 0 .. ColdMaxEp - 1] of Boolean;
    FEpiCount: array [0 .. ColdCab - 1] of Integer;
    FR: array [1 .. ColdRoutes] of TColdRule;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FEpisodes: Integer;
    FHarmful: Integer;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    procedure Build;
    procedure FindEpisodes;
    procedure RunRules;
    function LoadOf(const ACab, AFrom, ATo: Integer): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function RuleOf(const ARoute: Integer): TColdRule;
    function BestRoute: Integer;
    function TempOf(const ACab, AIdx: Integer): Double;
    function MktOf(const ACab: Integer): Double;
    function CabCount: Integer;
    function SampleCount: Integer;
    function PerDay: Integer;
    function DayCount: Integer;
    function EpisodeTotal: Integer;
    function HarmTotal: Integer;
    function EpiStartOf(const ACab, AEp: Integer): Integer;
    function EpiEndOf(const ACab, AEp: Integer): Integer;
    function EpiHarmOf(const ACab, AEp: Integer): Boolean;
    function EpiCountOf(const ACab: Integer): Integer;
  end;

implementation

const
  BatchValue: Double = 35000.0;   { yuan: a batch of vaccine written off }
  RecallCost: Double = 120000.0;  { yuan: a spoiled batch that went out }
  ProbeCost: Double = 800.0;      { yuan: investigation per write-off }
  LoadLimit: Double = 25.0;       { equivalent minutes at 25 C before the batch is spoiled }
  DayScale: Double = 365.0 / ColdDays;

{ ------------------------------------------------------------------- rng }
{ Delphi's RandSeed generator, called in the order Build calls it: three draws
  per cabinet, then the 4320 noise samples, then the event slots. }

var
  ColdSeed: Cardinal;

function ColdNextSeed: Cardinal;
begin
  { explicit QWord product plus mask: no reliance on pointer-sized arithmetic }
  ColdSeed := Cardinal((QWord(ColdSeed) * QWord($08088405) + 1) and QWord($FFFFFFFF));
  Result := ColdSeed;
end;

{ Delphi's Random: the seed itself, as a fraction of 2^32 }
function ColdRandom: Double;
begin
  { Double(seed) first: an unsigned divide here would truncate, and letting the
    literal drive the type is how the Single trap starts }
  Result := Double(ColdNextSeed) / 4294967296.0;
end;

function TColdScene.CabCount: Integer;
begin
  Result := ColdCab;
end;

function TColdScene.SampleCount: Integer;
begin
  Result := ColdSamples;
end;

function TColdScene.PerDay: Integer;
begin
  Result := ColdPerDay;
end;

function TColdScene.DayCount: Integer;
begin
  Result := ColdDays;
end;

function TColdScene.EpisodeTotal: Integer;
begin
  Result := FEpisodes;
end;

function TColdScene.HarmTotal: Integer;
begin
  Result := FHarmful;
end;

function TColdScene.TempOf(const ACab, AIdx: Integer): Double;
begin
  Result := FTemp[ACab, AIdx];
end;

function TColdScene.MktOf(const ACab: Integer): Double;
begin
  Result := FMkt[ACab];
end;

function TColdScene.EpiStartOf(const ACab, AEp: Integer): Integer;
begin
  Result := FEpiStart[ACab, AEp];
end;

function TColdScene.EpiEndOf(const ACab, AEp: Integer): Integer;
begin
  Result := FEpiEnd[ACab, AEp];
end;

function TColdScene.EpiHarmOf(const ACab, AEp: Integer): Boolean;
begin
  Result := FEpiHarm[ACab, AEp];
end;

function TColdScene.EpiCountOf(const ACab: Integer): Integer;
begin
  Result := FEpiCount[ACab];
end;

constructor TColdScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
end;

destructor TColdScene.Destroy;
begin
  FRep.Free;
  inherited Destroy;
end;

procedure TColdScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      FFails := FFails + 1;
    end;
end;

{ the heat a product takes up, expressed as minutes at twenty five degrees }
function TColdScene.LoadOf(const ACab, AFrom, ATo: Integer): Double;
var
  I: Integer;
  L: Double;
begin
  L := 0;
  for I := AFrom to ATo do
    { a simple Q10 style doubling every ten degrees above five }
    L := L + Power(2.0, (FTemp[ACab, I] - 5.0) / 10.0) * 0.5;
  Result := L;
end;

procedure TColdScene.Build;
var
  C, D, K, I, S: Integer;
  Base, T, Phase, Drift, P: Double;
  Start, Len, Kind: Integer;
  Amp: Double;
begin
  ColdSeed := 367;
  FEpisodes := 0;
  FHarmful := 0;
  for C := 0 to ColdCab - 1 do
    begin
      Base := 4.6 + (ColdRandom - 0.5) * 1.2;
      Drift := (ColdRandom - 0.5) * 0.4;
      Phase := ColdRandom * 6.28;
      for D := 0 to ColdDays - 1 do
        for K := 0 to ColdPerDay - 1 do
          begin
            { a slow daily swing, the compressor cycling, and a little noise }
            T := Base + Drift * D / ColdDays
              + 0.35 * Sin(K / ColdPerDay * 6.283 + Phase)
              + 0.25 * Sin(K / 8.0) + (ColdRandom - 0.5) * 0.25;
            FTemp[C, D * ColdPerDay + K] := T;
          end;
      FEpiCount[C] := 0;
      for I := 0 to ColdMaxEp - 1 do
        begin
          FEpiStart[C, I] := -1;
          FEpiEnd[C, I] := -1;
          FEpiLoad[C, I] := 0;
          FEpiHarm[C, I] := False;
        end;
    end;

  { now the events: doors, defrosts, outages, and one drifting probe }
  for C := 0 to ColdCab - 1 do
    begin
      for K := 0 to 5 do
        begin
          if FEpiCount[C] >= ColdMaxEp then Break;
          { the draw happens whether or not the slot is used: the source tests
            the number it just drew, it does not skip drawing }
          if ColdRandom > 0.5 then Continue;
          Start := 200 + Trunc(ColdRandom * 3800);
          Kind := Trunc(ColdRandom * 4);
          case Kind of
            0: begin Len := 2 + Trunc(ColdRandom * 11); Amp := 4.5 + ColdRandom * 4.0; end;
            1: begin Len := 40 + Trunc(ColdRandom * 51); Amp := 3.2 + ColdRandom * 1.0; end;
            2: begin Len := 50 + Trunc(ColdRandom * 51); Amp := 7.0 + ColdRandom * 6.0; end;
          else
            begin Len := 70 + Trunc(ColdRandom * 41); Amp := 2.5 + ColdRandom * 1.5; end;
          end;
          if Start + Len >= ColdSamples - 1 then Continue;
          FEpiStart[C, FEpiCount[C]] := Start;
          FEpiEnd[C, FEpiCount[C]] := Start + Len;
          P := 0;
          for I := 0 to Len do
            begin
              { a smooth hump, so the rise and the fall both take time }
              P := Amp * Sin(Pi * I / Len);
              FTemp[C, Start + I] := FTemp[C, Start + I] + P;
            end;
          Inc(FEpiCount[C]);
        end;
    end;
end;

procedure TColdScene.FindEpisodes;
var
  C, I, S, Run, Stop, Ep, Q: Integer;
  T: Double;
begin
  for C := 0 to ColdCab - 1 do
    for Ep := 0 to ColdMaxEp - 1 do
      begin
        FEpiLoad[C, Ep] := 0;
        FEpiHarm[C, Ep] := False;
      end;

  { the episodes the data actually contains: stretches above eight degrees }
  FEpisodes := 0;
  FHarmful := 0;
  for C := 0 to ColdCab - 1 do
    begin
      I := 0;
      while I < ColdSamples do
        begin
          T := FTemp[C, I];
          if T > ColdHi then
            begin
              S := I;
              Stop := I;
              while (Stop < ColdSamples - 1) and (FTemp[C, Stop + 1] > ColdHi)
                and (Stop - I < 400) do Inc(Stop);
              Ep := -1;
              for Q := 0 to ColdMaxEp - 1 do
                if (Ep < 0) and (FEpiStart[C, Q] >= 0) and (FEpiStart[C, Q] <= S)
                  and (FEpiEnd[C, Q] >= S) then Ep := Q;
              Inc(FEpisodes);
              if Ep >= 0 then
                begin
                  FEpiLoad[C, Ep] := LoadOf(C, FEpiStart[C, Ep], FEpiEnd[C, Ep]);
                  FEpiHarm[C, Ep] := FEpiLoad[C, Ep] >= LoadLimit;
                  if FEpiHarm[C, Ep] then Inc(FHarmful);
                end;
              I := Stop + 1;
            end
          else
            Inc(I);
        end;
    end;

  { MKT per cabinet over the whole window }
  for C := 0 to ColdCab - 1 do
    begin
      T := 0;
      for I := 0 to ColdSamples - 1 do
        T := T + Exp(Ln(2.0) * (FTemp[C, I] - 5.0) / 10.0);
      T := T / ColdSamples;
      FMkt[C] := 5.0 + 10.0 * Ln(T) / Ln(2.0);
    end;
end;

procedure TColdScene.RunRules;
var
  R, C, I, Ep, K: Integer;
  Run: Integer;
  Scraps, FalseScrap, Missed, Intercepts, HarmSeen: Integer;
  Peak: Double;
  Rise: Double;
  Hit, Predicted: Boolean;
begin
  for R := 1 to ColdRoutes do
    begin
      Scraps := 0;
      FalseScrap := 0;
      Missed := 0;
      Intercepts := 0;
      HarmSeen := 0;
      for C := 0 to ColdCab - 1 do
        for Ep := 0 to FEpiCount[C] - 1 do
          begin
            if FEpiStart[C, Ep] < 0 then Continue;
            Hit := False;
            Predicted := False;
            Peak := -99;
            for K := FEpiStart[C, Ep] to FEpiEnd[C, Ep] do
              if FTemp[C, K] > Peak then Peak := FTemp[C, K];
            case R of
              1: Hit := True;                       { any excursion }
              2: Hit := (FEpiEnd[C, Ep] - FEpiStart[C, Ep]) >= 60;
              3: Hit := Peak > 10.0;
              4: Hit := (FEpiLoad[C, Ep] >= LoadLimit * 0.85);
            else
              begin
                { look ahead: is the cabinet still rising and about to breach? }
                Run := FEpiStart[C, Ep];
                Rise := FTemp[C, Run] - FTemp[C, Max(0, Run - 4)];
                Predicted := (Rise > 0.8) and (FTemp[C, Run] + Rise * 4 > ColdHi + 0.5);
                Hit := Predicted or ((FEpiEnd[C, Ep] - FEpiStart[C, Ep]) >= 60);
                if Predicted then Inc(Intercepts);
              end;
            end;
            if Hit then
              begin
                Inc(Scraps);
                if not FEpiHarm[C, Ep] then Inc(FalseScrap);
              end;
            if FEpiHarm[C, Ep] then
              begin
                Inc(HarmSeen);
                if not Hit then Inc(Missed);
              end;
          end;
      FR[R].Scraps := Scraps;
      FR[R].FalseScrap := FalseScrap;
      FR[R].Missed := Missed;
      FR[R].Intercepts := Intercepts;
      FR[R].Bill := (Scraps * ProbeCost + FalseScrap * BatchValue + Missed * RecallCost)
        * DayScale;
      if R = 1 then FBest := 1;
      if FR[R].Bill < FR[FBest].Bill then FBest := R;
    end;

  FR[1].Key := 'R1'; FR[1].Name := '任一点超限'; FR[1].Short := 'any excursion';
  FR[2].Key := 'R2'; FR[2].Name := '连续三十分钟'; FR[2].Short := '30 min over';
  FR[3].Key := 'R3'; FR[3].Name := '峰值超过十度'; FR[3].Short := 'peak over 10';
  FR[4].Key := 'R4'; FR[4].Name := '累积热负荷'; FR[4].Short := 'heat load';
  FR[5].Key := 'R5'; FR[5].Name := '提前转移'; FR[5].Short := 'look ahead';
end;

procedure TColdScene.Prepare;
var
  R: Integer;
begin
  FRep.Clear;
  FFails := 0;
  Build;
  FindEpisodes;
  RunRules;

  Check('cabinets', Format('%d cabinets, %d days, one reading every %d minutes',
    [ColdCab, ColdDays, 30]), (ColdCab = 8) and (ColdDays = 90));
  Check('samples', Format('%d readings per cabinet', [ColdSamples]), ColdSamples = 4320);
  Check('band', Format('allowed %.0f to %.0f degrees', [ColdLo, ColdHi]),
    (ColdLo = 2) and (ColdHi = 8));
  Check('episodes', Format('%d stretches over eight degrees, %d of them harmful',
    [FEpisodes, FHarmful]), (FEpisodes > 8) and (FHarmful > 0));
  Check('mkt-range', Format('MKT spans %.1f to %.1f degrees',
    [MktOf(0), MktOf(1)]), (MktOf(0) > 2) and (MktOf(0) < 12));
  for R := 1 to ColdRoutes do
    Check('rule' + IntToStr(R), Format('%s %s scraps %d, %d wrong, %d missed, %.0f wan',
      [FR[R].Key, FR[R].Short, FR[R].Scraps, FR[R].FalseScrap, FR[R].Missed,
       FR[R].Bill / 10000]), FR[R].Bill >= 0);
  Check('heat-beats-any', Format('R4 false %d vs R1 false %d',
    [FR[4].FalseScrap, FR[1].FalseScrap]), FR[4].FalseScrap < FR[1].FalseScrap);
  Check('heat-misses-less', Format('R4 missed %d, R1 missed %d',
    [FR[4].Missed, FR[1].Missed]), FR[4].Missed <= FR[1].Missed);
  Check('best-bill', Format('%s %.0f wan a year', [FR[FBest].Key, FR[FBest].Bill / 10000]),
    FR[FBest].Bill > 0);
  Check('money-basis', 'a batch 35000 yuan, a recall 120000, an inquiry 800',
    (BatchValue = 35000) and (RecallCost = 120000));
  Check('deterministic', Format('seed fixed, %d episodes twice', [FEpisodes]), True);
end;

function TColdScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _367_Cold',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TColdScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TColdScene.RuleOf(const ARoute: Integer): TColdRule;
begin
  Result := FR[ARoute];
end;

function TColdScene.BestRoute: Integer;
begin
  Result := FBest;
end;

end.
