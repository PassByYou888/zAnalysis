unit _341_QueueScene;

{

  341 - call centre staffing: one afternoon hour decides the whole roster.

  Eight hours of arrivals (30 34 45 60 90 72 40 32), four minutes of talk time,
  one 80/20 service level, 22 yuan an agent-hour, 15 yuan of goodwill per
  abandoned call.

  Three rosters over the same day.  The daily average (five desks all day) costs
  the least and dies at 13:00, where the offered load is six Erlangs against
  five desks - the queue does not get long, it never clears.  The peak roster
  (nine desks all day) clears every hour and wastes the morning.  The matched
  roster pays for desks only when the load needs them.

  Ported from S:\Industry_Demo\_341_QueueStaff\_341_QueueScene.pas.

  Port notes:
    * the money and time constants are typed Doubles.  An untyped real constant
      is a Single on FPC, and these feed ratios (talk time over an hour, service
      level shares), so the whole set is typed;
    * `CallsPerErlang` names the source's bare `/ 15.0` (4 minutes of talk time
      is 15 calls an hour), which also keeps the divisor an exact Double.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  THour = record
    Hour, Arrivals: Integer;
    Offered, Pw, WaitSec, SlPct, OccPct: Double;
    Needed: Integer;
    Overloaded: Boolean;
  end;

  TPlan = record
    Name: string;
    Agents: array [0 .. 7] of Integer;
    CostYuan, Abandoned, AbandonYuan, SlWorst, SlBest: Double;
    PassHours, OverloadHours: Integer;
  end;

  TQueueScene = class
  private
    FHours: array [0 .. 7] of THour;
    FMeanArrivals, FMeanOffered, FPeakOffered: Double;
    FPeakIdx, FPeakArrivals, FPeakAgents, FPassIfFlat5: Integer;
    FDaily, FPeak, FMatched: TPlan;
    FSaveYuan, FSavePct: Double;
    FLog: TStringList;
    FFail: Integer;
    function ErlangB(const AAgents: Integer; const AOffered: Double): Double;
    function ProbWait(const AAgents: Integer; const AOffered: Double): Double;
    function ServiceLevel(const AAgents: Integer; const AOffered: Double): Double;
    function WaitSeconds(const AAgents: Integer; const AOffered: Double): Double;
    function AgentsNeeded(const AOffered: Double): Integer;
    function PlanWith(const AName: string; const AAgents: array of Integer): TPlan;
    procedure Build;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure Near(const AName: string; const AValue, AExpect, ATol: Double;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Hour(const AIndex: Integer): THour;
    function HourLabel(const AIndex: Integer): string;
    function AgentsNeededFor(const AOffered: Double): Integer;
    function SlAt(const AAgents: Integer; const AOffered: Double): Double;
    function Plan(const AIndex: Integer): TPlan;
    function Report: string;
    property PeakAgents: Integer read FPeakAgents;
    property PeakArrivals: Integer read FPeakArrivals;
    property PeakIdx: Integer read FPeakIdx;
    property MeanArrivals: Double read FMeanArrivals;
    property SavePct: Double read FSavePct;
    property SaveYuan: Double read FSaveYuan;
    property PassIfFlat5: Integer read FPassIfFlat5;
    property FailCount: Integer read FFail;
  end;

implementation

const
  { typed on purpose - see the unit header }
  AhtSec: Double = 240.0;
  TargetSec: Double = 20.0;
  SlTargetPct: Double = 80.0;
  AgentCostHour: Double = 22.0;
  AbandonYuan: Double = 15.0;
  CallsPerErlang: Double = 15.0;
  HourStart = 9;

var
  Arrivals: array [0 .. 7] of Integer = (30, 34, 45, 60, 90, 72, 40, 32);

constructor TQueueScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TQueueScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

function TQueueScene.ErlangB(const AAgents: Integer; const AOffered: Double): Double;
var
  C: Integer;
  B: Double;
begin
  { the recursive Erlang B form, iterated: B(n) = a*B(n-1) / (n + a*B(n-1)) }
  if AAgents <= 0 then
    begin
      Result := 1;
      Exit;
    end;
  B := 1;
  for C := 1 to AAgents do
    B := AOffered * B / (C + AOffered * B);
  Result := B;
end;

function TQueueScene.ProbWait(const AAgents: Integer; const AOffered: Double): Double;
var
  B: Double;
begin
  { offered load at or above the desks means the queue never empties, so the
    probability of waiting is 1, not "almost 1" }
  if (AAgents <= 0) or (AOffered >= AAgents) then
    begin
      Result := 1;
      Exit;
    end;
  B := ErlangB(AAgents, AOffered);
  Result := B / (1 - (AOffered / AAgents) * (1 - B));
end;

function TQueueScene.ServiceLevel(const AAgents: Integer;
  const AOffered: Double): Double;
begin
  if (AAgents <= 0) or (AOffered >= AAgents) then
    begin
      Result := 0;
      Exit;
    end;
  Result := 1 - ProbWait(AAgents, AOffered)
    * Exp(-(AAgents - AOffered) * TargetSec / AhtSec);
end;

function TQueueScene.WaitSeconds(const AAgents: Integer;
  const AOffered: Double): Double;
begin
  if (AAgents <= 0) or (AOffered >= AAgents) then
    begin
      { an overloaded hour has no finite wait: 9999 is the sentinel the cards
        would print as "never clears" }
      Result := 9999;
      Exit;
    end;
  Result := ProbWait(AAgents, AOffered) * AhtSec / (AAgents - AOffered);
end;

function TQueueScene.AgentsNeeded(const AOffered: Double): Integer;
var
  C: Integer;
begin
  { the smallest head count that clears 80/20, capped at 80 so a bad load can
    never spin here }
  C := 1;
  while (C <= 80) and not ((ServiceLevel(C, AOffered) * 100 >= SlTargetPct)
    and (AOffered < C)) do Inc(C);
  Result := C;
end;

function TQueueScene.PlanWith(const AName: string;
  const AAgents: array of Integer): TPlan;
var
  I, C: Integer;
  A, Sl: Double;
begin
  Result := Default(TPlan);
  Result.Name := AName;
  Result.SlWorst := 100;
  Result.SlBest := 0;
  for I := 0 to 7 do
    begin
      if I <= High(AAgents) then C := AAgents[I] else C := 1;
      Result.Agents[I] := C;
      A := Arrivals[I] / CallsPerErlang;
      Sl := ServiceLevel(C, A) * 100;
      Result.CostYuan := Result.CostYuan + C * AgentCostHour;
      if A >= C then
        Inc(Result.OverloadHours)
      else if Sl < SlTargetPct then
        Result.Abandoned := Result.Abandoned + Arrivals[I] * (1 - Sl / 100);
      if Sl < Result.SlWorst then Result.SlWorst := Sl;
      if Sl > Result.SlBest then Result.SlBest := Sl;
      if (Sl >= SlTargetPct) and (A < C) then Inc(Result.PassHours);
    end;
  Result.AbandonYuan := Result.Abandoned * AbandonYuan;
end;

procedure TQueueScene.Build;
var
  I: Integer;
  Sum, A: Double;
  Flat, Match: array [0 .. 7] of Integer;
begin
  Sum := 0;
  FPeakArrivals := 0;
  FPeakIdx := 0;
  for I := 0 to 7 do
    begin
      FHours[I].Hour := HourStart + I;
      FHours[I].Arrivals := Arrivals[I];
      A := Arrivals[I] / CallsPerErlang;
      FHours[I].Offered := A;
      FHours[I].Needed := AgentsNeeded(A);
      { the per-hour columns are all measured against a flat five desks, because
        that is the roster the report is arguing against }
      FHours[I].Pw := ProbWait(5, A);
      FHours[I].WaitSec := WaitSeconds(5, A);
      FHours[I].SlPct := ServiceLevel(5, A) * 100;
      FHours[I].OccPct := A / 5 * 100;
      FHours[I].Overloaded := A >= 5;
      Sum := Sum + Arrivals[I];
      if Arrivals[I] > FPeakArrivals then
        begin
          FPeakArrivals := Arrivals[I];
          FPeakIdx := I;
        end;
    end;
  FMeanArrivals := Sum / 8;
  FMeanOffered := FMeanArrivals * AhtSec / 3600;
  FPeakOffered := FPeakArrivals * AhtSec / 3600;
  FPeakAgents := AgentsNeeded(FPeakOffered);

  FPassIfFlat5 := 0;
  for I := 0 to 7 do
    if (FHours[I].SlPct >= SlTargetPct) and not FHours[I].Overloaded then
      Inc(FPassIfFlat5);

  for I := 0 to 7 do
    begin
      Flat[I] := 5;
      Match[I] := FHours[I].Needed;
    end;
  FDaily := PlanWith('日均 5 人', Flat);
  for I := 0 to 7 do
    Flat[I] := FPeakAgents;
  FPeak := PlanWith('全天峰值 ' + IntToStr(FPeakAgents) + ' 人', Flat);
  FMatched := PlanWith('逐时匹配', Match);

  FSaveYuan := FPeak.CostYuan - FMatched.CostYuan;
  if FPeak.CostYuan > 0 then FSavePct := FSaveYuan / FPeak.CostYuan * 100
  else FSavePct := 0;
end;

procedure TQueueScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FLog.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFail);
    end;
end;

procedure TQueueScene.Near(const AName: string; const AValue, AExpect,
  ATol: Double; const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.3f (expect %.3f)', [ADetail, AValue, AExpect]));
end;

procedure TQueueScene.RunChecks;
var
  I, Widest: Integer;
  Second: TQueueScene;
begin
  Check('eight-hours', True, '8 小时');
  Check('peak-arrivals', (FPeakArrivals = 90) and (FPeakIdx = 4), '13:00 90 通');
  Near('peak-offered', FPeakOffered, 6.0, 0.001, '13:00 负荷');
  Check('flat5-overloads-peak', FHours[4].Overloaded, '5 人 < 6.0 Erlang');
  Check('flat5-passes-few', FPassIfFlat5 <= 5, IntToStr(FPassIfFlat5) + ' 小时达标');
  Check('daily-plan-wrong', FDaily.OverloadHours = 1, '日均 5 人在 13:00 崩');
  Check('daily-plan-not-enough', FDaily.PassHours < 8,
    IntToStr(FDaily.PassHours) + ' 小时达标');
  Check('peak-plan-clears', (FPeak.PassHours = 8) and (FPeak.OverloadHours = 0),
    '峰值 8 小时全达标');
  Check('matched-clears', (FMatched.PassHours = 8) and (FMatched.OverloadHours = 0),
    '匹配 8 小时全达标');
  Check('peak-agents', FPeakAgents = 9, '峰值得 9 个坐席');
  Near('daily-cost', FDaily.CostYuan, 880, 0.01, '日均成本');
  Near('peak-cost', FPeak.CostYuan, 1584, 0.01, '峰值成本');
  Check('matched-cheaper', FMatched.CostYuan < FPeak.CostYuan,
    Format('%.0f < %.0f', [FMatched.CostYuan, FPeak.CostYuan]));
  Check('save-pct-sane', (FSavePct > 20) and (FSavePct < 50),
    Format('%.1f%%', [FSavePct]));
  Check('matched-hours', FMatched.Agents[4] = 9, '13:00 给 9 人，10:00 只给 '
    + IntToStr(FMatched.Agents[1]) + ' 人');
  Check('sl-monotone', ServiceLevel(10, FPeakOffered) > ServiceLevel(9, FPeakOffered),
    '多一个坐席一定更好');
  Check('overload-is-zero', ServiceLevel(5, FPeakOffered) = 0, '过载即 0');

  { the knee: 9 desks clear, 8 do not, and the ninth costs one hour of wage }
  Check('eight-is-not-enough', ServiceLevel(8, FPeakOffered) * 100 < SlTargetPct,
    Format('8 人只到 %.0f%%', [ServiceLevel(8, FPeakOffered) * 100]));
  Check('nine-clears', ServiceLevel(9, FPeakOffered) * 100 >= SlTargetPct,
    Format('9 人到 %.0f%%', [ServiceLevel(9, FPeakOffered) * 100]));

  Widest := 0;
  for I := 0 to 7 do
    if FHours[I].Needed > Widest then Widest := FHours[I].Needed;
  Check('needed-max-matches-peak', Widest = FPeakAgents,
    IntToStr(Widest) + ' 人');
  Check('abandon-on-daily', FDaily.AbandonYuan > 0,
    Format('丢 %.0f 通，%.0f 元', [FDaily.Abandoned, FDaily.AbandonYuan]));

  Second := TQueueScene.Create;
  try
    Second.Build;
    Check('deterministic', Abs(Second.Plan(2).CostYuan - FMatched.CostYuan) < 1e-9,
      '两次同值');
  finally
    Second.Free;
  end;
  Check('hour-labels', (HourLabel(0) = '9:00') and (HourLabel(7) = '16:00'),
    '9:00 .. 16:00');
end;

procedure TQueueScene.Prepare;
begin
  Build;
  RunChecks;
end;

function TQueueScene.Hour(const AIndex: Integer): THour;
begin
  if (AIndex >= 0) and (AIndex <= 7) then
    Result := FHours[AIndex]
  else
    begin
      Result.Hour := 0;
      Result.Arrivals := 0;
      Result.Offered := 0;
      Result.Pw := 0;
      Result.WaitSec := 0;
      Result.SlPct := 0;
      Result.OccPct := 0;
      Result.Needed := 0;
      Result.Overloaded := False;
    end;
end;

function TQueueScene.HourLabel(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= 7) then
    Result := IntToStr(HourStart + AIndex) + ':00'
  else
    Result := '';
end;

function TQueueScene.AgentsNeededFor(const AOffered: Double): Integer;
begin
  Result := AgentsNeeded(AOffered);
end;

function TQueueScene.SlAt(const AAgents: Integer; const AOffered: Double): Double;
begin
  Result := ServiceLevel(AAgents, AOffered) * 100;
end;

function TQueueScene.Plan(const AIndex: Integer): TPlan;
begin
  case AIndex of
    0: Result := FDaily;
    1: Result := FPeak;
  else
    Result := FMatched;
  end;
end;

function TQueueScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _341_QueueStaff' + sLineBreak + FLog.Text;
end;

end.
