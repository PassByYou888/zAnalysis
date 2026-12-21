unit _337_DispatchScene;

{

  337 - dispatch sequence (port of S:\Industry_Demo\_337_DispatchSeq).

  Eight drops, one van, one 8:00 departure; only the visiting order changes.
  Three routes over the same stops: the list the office typed (1..8), the
  nearest-neighbour route a routing engine hands back, and the window-first
  route a dispatcher builds by hand.

      manual   58.3 km, 3 stops late, 1,339.5 yuan of fines
      nearest  39.7 km - 18.6 km shorter, and 1,494.7 yuan of fines
      window   58.2 km, nothing late, 218 yuan in total

  The nearest route is the shortest and the most expensive, because a kilometre
  costs 0.85 yuan while a late minute costs 5: one late minute is worth 5.88 km.

  Model: straight line distance, 25 km/h, 8:00 departure, a hard window and a
  service time per stop, 30 yuan per late stop plus 5 per late minute, 0.85 per
  km, and the driver at 45 an hour until the van is back.

  Port notes:
    * the money constants are declared **typed** (`SpeedKmh: Double = 25.0`).
      An untyped real constant is typed by FPC as the smallest real that holds
      it, i.e. a Single, and `Leg * 60 / SpeedKmh` would then run in float32 and
      drift away from the baseline numbers the checks assert (see the 336 note
      in 17_industry_port.md);
    * `System.SysUtils` / `System.Math` have no FPC counterpart, so the units are
      spelled `SysUtils` / `Math`;
    * an open array parameter stays an open array: the source calls
      `Simulate([0, 0, 1, ...], 'bad')` to prove the duplicate rejection, and
      FPC accepts the same literal;
    * `Default(TPlan)` clears the whole record including the eight visits, which
      is what makes the out-of-range branches safe.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math;

type
  TStop = record
    No: Integer;
    Name: string;
    X, Y: Double;
    WinStart, WinEnd, ServiceMin: Double;
  end;

  TVisit = record
    StopIdx: Integer;
    LegKm, ArriveMin, WaitMin, StartMin, DoneMin, LateMin: Double;
  end;

  TPlan = record
    Name: string;
    Visits: array [0 .. 7] of TVisit;
    TotalKm, DriveMin, WaitMin, WorkMin, LateMin, FinishMin: Double;
    LateCount, WorstVisit: Integer;
    WorstLateMin, PenaltyYuan, FuelYuan, LaborYuan, TotalCostYuan: Double;
    Valid: Boolean;
    Message: string;
  end;

  TIntArray = array of Integer;

  TDispatchScene = class
  private
    FManual, FNearest, FWindow: TPlan;
    FBest: Integer;
    FLog: TStringList;
    FFail: Integer;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure Near(const AName: string; const AValue, AExpect, ATol: Double;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Stop(const AIndex: Integer): TStop;
    function Simulate(const AOrder: array of Integer; const AName: string): TPlan;
    function Plan(const AIndex: Integer): TPlan;
    function PlanName(const AIndex: Integer): string;
    function Report: string;
    property BestIndex: Integer read FBest;
    property FailCount: Integer read FFail;
  end;

implementation

const
  StopNames: array [0 .. 7] of string = ('城南超市', '钢厂食堂', '妇幼保健院',
    '学府路便利店', '老城菜场', '高铁站仓', '城北工业园', '湖畔餐厅');
  { No, X, Y, window open, window close, service minutes }
  StopNum: array [0 .. 7, 0 .. 5] of Double = (
    (1, 0, 4, 20, 60, 8),
    (2, 6, 3, 60, 120, 10),
    (3, 3, 7, 100, 150, 9),
    (4, 8, 7, 150, 210, 7),
    (5, 2, -3, 30, 90, 6),
    (6, 9, 1, 120, 180, 8),
    (7, 1, 10, 200, 260, 12),
    (8, -4, 6, 90, 150, 6));
  { typed on purpose - an untyped `25.0` is a Single and would drag the whole
    simulation down to float32 }
  SpeedKmh: Double = 25.0;
  FuelPerKm: Double = 0.85;
  LatePerStop: Double = 30.0;
  LatePerMin: Double = 5.0;
  LaborPerMin: Double = 0.75;
  PlanManualName = '原派单顺序';
  PlanNearName = '半径最近';
  PlanWindowName = '按时间窗先跑';

function DistKm(const AX, AY, BX, BY: Double): Double;
begin
  Result := Sqrt(Sqr(BX - AX) + Sqr(BY - AY));
end;

constructor TDispatchScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TDispatchScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

function TDispatchScene.Stop(const AIndex: Integer): TStop;
begin
  if (AIndex >= 0) and (AIndex <= 7) then
    begin
      Result.No := Trunc(StopNum[AIndex, 0]);
      Result.Name := StopNames[AIndex];
      Result.X := StopNum[AIndex, 1];
      Result.Y := StopNum[AIndex, 2];
      Result.WinStart := StopNum[AIndex, 3];
      Result.WinEnd := StopNum[AIndex, 4];
      Result.ServiceMin := StopNum[AIndex, 5];
    end
  else
    begin
      Result.No := 0; Result.Name := ''; Result.X := 0; Result.Y := 0;
      Result.WinStart := 0; Result.WinEnd := 0; Result.ServiceMin := 0;
    end;
end;

function TDispatchScene.Simulate(const AOrder: array of Integer;
  const AName: string): TPlan;
var
  I, Idx: Integer;
  S, Prev: TStop;
  Clock, Leg, Arrive, Start, Done, Late: Double;
  Used: array [0 .. 7] of Boolean;
begin
  Result := Default(TPlan);
  Result.Name := AName;
  Result.Valid := True;
  Result.Message := 'ok';
  Result.WorstVisit := -1;
  for I := 0 to 7 do Result.Visits[I].StopIdx := -1;

  { a route is legal only when it names all eight stops exactly once; both
    rejections are asserted by the checks, so the guards are part of the demo }
  if Length(AOrder) <> 8 then
    begin
      Result.Valid := False;
      Result.Message := 'route must visit every stop exactly once';
      Exit;
    end;
  for I := 0 to 7 do Used[I] := False;
  for I := 0 to 7 do
    begin
      Idx := AOrder[I];
      if (Idx < 0) or (Idx > 7) or Used[Idx] then
        begin
          Result.Valid := False;
          Result.Message := 'duplicate or invalid stop index';
          Exit;
        end;
      Used[Idx] := True;
    end;

  Clock := 0;
  Prev := Stop(0);
  Prev.X := 0; Prev.Y := 0;
  for I := 0 to 7 do
    begin
      S := Stop(AOrder[I]);
      if I = 0 then Leg := DistKm(0, 0, S.X, S.Y)
      else Leg := DistKm(Prev.X, Prev.Y, S.X, S.Y);
      { the clock is minutes after 8:00; a stop is never served before its
        window opens, so the van waits and the wait is counted separately }
      Arrive := Clock + Leg * 60.0 / SpeedKmh;
      Start := Arrive;
      if Start < S.WinStart then Start := S.WinStart;
      Done := Start + S.ServiceMin;
      Late := Start - S.WinEnd;
      if Late < 0 then Late := 0;

      Result.Visits[I].StopIdx := AOrder[I];
      Result.Visits[I].LegKm := Leg;
      Result.Visits[I].ArriveMin := Arrive;
      Result.Visits[I].WaitMin := Start - Arrive;
      Result.Visits[I].StartMin := Start;
      Result.Visits[I].DoneMin := Done;
      Result.Visits[I].LateMin := Late;

      if Late > 0 then
        begin
          Inc(Result.LateCount);
          Result.LateMin := Result.LateMin + Late;
          if Late > Result.WorstLateMin then
            begin
              Result.WorstLateMin := Late;
              Result.WorstVisit := I;
            end;
        end;
      Result.TotalKm := Result.TotalKm + Leg;
      Result.DriveMin := Result.DriveMin + Leg * 60.0 / SpeedKmh;
      Result.WaitMin := Result.WaitMin + (Start - Arrive);
      Result.WorkMin := Result.WorkMin + S.ServiceMin;
      Clock := Done;
      Prev := S;
    end;

  Result.FinishMin := Clock;
  Result.PenaltyYuan := Result.LateCount * LatePerStop + Result.LateMin * LatePerMin;
  Result.FuelYuan := Result.TotalKm * FuelPerKm;
  Result.LaborYuan := Result.FinishMin * LaborPerMin;
  Result.TotalCostYuan := Result.PenaltyYuan + Result.FuelYuan + Result.LaborYuan;
end;

procedure TDispatchScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then FLog.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFail);
    end;
end;

procedure TDispatchScene.Near(const AName: string; const AValue, AExpect,
  ATol: Double; const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.2f (expect %.2f)', [ADetail, AValue, AExpect]));
end;

procedure TDispatchScene.RunChecks;
var
  Order: array [0 .. 7] of Integer;
  I, J, Best, Tmp: Integer;
  Used: array [0 .. 7] of Boolean;
  CurX, CurY: Double;
  Keys: array [0 .. 7] of Double;
  P: TPlan;
  Ratio: Double;
  FShort: TIntArray;
begin
  { manual: 1..8 as typed by the office }
  for I := 0 to 7 do Order[I] := I;
  FManual := Simulate(Order, PlanManualName);

  { nearest neighbour from the depot, ties go to the lower index because the
    comparison is strict }
  for I := 0 to 7 do Used[I] := False;
  CurX := 0; CurY := 0;
  for I := 0 to 7 do
    begin
      Best := -1;
      for J := 0 to 7 do
        if not Used[J] then
          if (Best < 0) or (DistKm(CurX, CurY, Stop(J).X, Stop(J).Y)
            < DistKm(CurX, CurY, Stop(Best).X, Stop(Best).Y)) then Best := J;
      Used[Best] := True;
      Order[I] := Best;
      CurX := Stop(Best).X;
      CurY := Stop(Best).Y;
    end;
  FNearest := Simulate(Order, PlanNearName);

  { window first: bubble sort by the closing minute, stable, and the key is
    re-read from the (already swapped) order so the two arrays stay in step }
  for I := 0 to 7 do
    begin
      Order[I] := I;
      Keys[I] := Stop(I).WinEnd;
    end;
  for I := 0 to 6 do
    for J := 0 to 6 - I do
      if Keys[J] > Keys[J + 1] then
        begin
          Tmp := Order[J]; Order[J] := Order[J + 1]; Order[J + 1] := Tmp;
          Keys[J] := Stop(Order[J]).WinEnd;
          Keys[J + 1] := Stop(Order[J + 1]).WinEnd;
        end;
  FWindow := Simulate(Order, PlanWindowName);

  FBest := 0;
  if FNearest.TotalCostYuan < FManual.TotalCostYuan then FBest := 1;
  if FWindow.TotalCostYuan < Plan(FBest).TotalCostYuan then FBest := 2;

  Check('three-valid', FManual.Valid and FNearest.Valid and FWindow.Valid, '3 条路线都合法');
  Check('eight-visits', Length(FManual.Visits) = 8, '8 个点');

  Near('manual-km', FManual.TotalKm, 58.252, 0.02, '原顺序里程');
  Check('manual-late-count', FManual.LateCount = 3, IntToStr(FManual.LateCount) + ' 个点迟到');
  Near('manual-late-min', FManual.LateMin, 249.9, 0.2, '迟到分钟');
  Near('manual-penalty', FManual.PenaltyYuan, 1339.5, 1.0, '罚款');
  Near('manual-finish', FManual.FinishMin, 280.6, 0.5, '收车');

  Check('near-first-stop', FNearest.Visits[0].StopIdx = 4, '先跑老城菜场');
  Near('near-km', FNearest.TotalKm, 39.667, 0.02, '最近邻里程');
  Near('near-penalty', FNearest.PenaltyYuan, 1494.65, 1.0, '最近邻罚款');
  Near('near-finish', FNearest.FinishMin, 251.33, 0.5, '最近邻收车');
  Near('near-total', FNearest.TotalCostYuan, 1716.87, 2.0, '最近邻总成本');

  Check('window-order-first', FWindow.Visits[0].StopIdx = 0, '第一站城南超市');
  Near('window-km', FWindow.TotalKm, 58.19, 0.02, '按窗里程');
  Check('window-no-late', FWindow.LateCount = 0, '0 个点迟到');
  Near('window-finish', FWindow.FinishMin, 225.3, 0.5, '按窗收车');
  Near('window-total', FWindow.TotalCostYuan, 218.46, 1.0, '按窗总成本');

  Check('shortest-is-nearest', (FNearest.TotalKm < FManual.TotalKm)
    and (FNearest.TotalKm < FWindow.TotalKm),
    Format('%.1f km 最少', [FNearest.TotalKm]));
  Check('shortest-pays-most', FNearest.PenaltyYuan > FManual.PenaltyYuan,
    Format('最近邻罚款更高 %.0f > %.0f', [FNearest.PenaltyYuan, FManual.PenaltyYuan]));
  Check('same-road-same-km', Abs(FWindow.TotalKm - FManual.TotalKm) < 0.1,
    Format('两条路线里程差 %.2f km', [FManual.TotalKm - FWindow.TotalKm]));
  Check('window-wins', FBest = 2, '按时间窗先跑总成本最低');
  Ratio := FNearest.TotalCostYuan / FWindow.TotalCostYuan;
  Check('cost-ratio', (Ratio > 7.0) and (Ratio < 9.0), Format('%.1f 倍', [Ratio]));

  Check('manual-worst-stop', FManual.Visits[FManual.WorstVisit].StopIdx = 7,
    '湖畔餐厅迟到 ' + FormatFloat('0.0', FManual.WorstLateMin) + ' 分钟');
  Check('near-worst-stop', FNearest.Visits[FNearest.WorstVisit].StopIdx = 0,
    '城南超市迟到 ' + FormatFloat('0.0', FNearest.WorstLateMin) + ' 分钟');
  Check('minute-in-km', Abs(LatePerMin / FuelPerKm - 5.882) < 0.01,
    Format('1 分钟 = %.2f km', [LatePerMin / FuelPerKm]));
  Check('minute-costs-more', LatePerMin > FuelPerKm, '5 元 > 0.85 元');

  { two illegal routes: a duplicate index and a short one }
  P := Simulate([0, 0, 1, 2, 3, 4, 5, 6], 'bad');
  Check('rejects-duplicate', not P.Valid, P.Message);
  SetLength(FShort, 3);
  for I := 0 to 2 do FShort[I] := I;
  P := Simulate(FShort, 'short');
  Check('rejects-short', not P.Valid, P.Message);

  Check('window-wait-counted', FWindow.WaitMin > 18,
    Format('等窗口 %.1f 分钟', [FWindow.WaitMin]));
  Check('driver-hour', Abs(LaborPerMin * 60.0 - 45.0) < 0.001, '司机 45 元/小时');
end;

procedure TDispatchScene.Prepare;
begin
  RunChecks;
end;

function TDispatchScene.Plan(const AIndex: Integer): TPlan;
begin
  case AIndex of
    0: Result := FManual;
    1: Result := FNearest;
  else
    Result := FWindow;
  end;
end;

function TDispatchScene.PlanName(const AIndex: Integer): string;
begin
  Result := Plan(AIndex).Name;
end;

function TDispatchScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _337_DispatchSeq' + sLineBreak + FLog.Text;
end;

end.
