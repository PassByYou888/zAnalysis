{ 337 - eight stops, one truck, one morning, and the order they are served in.

  The truck leaves the depot at 08:00 with eight deliveries on the municipal
  grid. Each stop has a hard receiving window; every late minute costs five
  yuan and every late stop costs thirty. Three sequences are evaluated on the
  same stops, the same truck and the same speed: the manual list the office
  typed, a nearest-neighbour route and a window-first route.

  The naive instinct is to minimise kilometres. Here the shortest route, 42.4
  km, runs up a 1,528 yuan fine and comes back last: it starts with the closest
  drop and leaves the tightest window for the end of the morning. The window
  first route covers 15.8 km more and pays nothing.

  One late minute costs five yuan, one kilometre costs 0.85: a single late
  minute is worth 5.9 km of diesel, so the objective has to be the clock.
}

unit Z.Industry.DispatchSeq;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  DsStopCount = 8;
  DsSpeedKmh = 25.0;          { average including detour, lights and parking }
  DsFuelYuanPerKm = 0.85;
  DsLateYuanPerStop = 30.0;
  DsLateYuanPerMin = 5.0;
  DsLaborYuanPerMin = 0.75;   { 45 yuan per hour on duty from 08:00 }
  DsDepotX = 0.0;
  DsDepotY = 0.0;
  DsPlanNameManual = '原派单顺序';
  DsPlanNameNear = '最近邻先跑';
  DsPlanNameWindow = '按时间窗先跑';

type
  TDsStop = record
    No: Integer;
    Name: string;
    X, Y: Double;             { km on the city grid }
    WinStart, WinEnd: Double; { minutes from 08:00 }
    ServiceMin: Double;       { unloading time }
  end;

  TDsVisit = record
    StopIdx: Integer;
    LegKm: Double;
    ArriveMin, WaitMin, StartMin, DoneMin, LateMin: Double;
  end;

  TDsPlan = record
    Name: string;
    Visits: array[0..DsStopCount - 1] of TDsVisit;
    TotalKm, DriveMin, WaitMin, WorkMin, LateMin: Double;
    LateCount: Integer;
    FinishMin: Double;
    PenaltyYuan, FuelYuan, LaborYuan, TotalCostYuan: Double;
    WorstVisit: Integer;
    WorstLateMin: Double;
    Valid: Boolean;
    Message: string;
  end;

function DsStop(Idx: Integer): TDsStop;
function DsDistKm(const AX, AY, BX, BY: Double): Double;
function DsLegMinutes(const Km: Double): Double;
function DsSimulate(const Order: array of Integer; const PlanName: string): TDsPlan;
function DsPlanManual: TDsPlan;
function DsPlanNearest: TDsPlan;
function DsPlanWindow: TDsPlan;
function DsBestOf(const A, B, C: TDsPlan): Integer;
function DsPlanCostText(const P: TDsPlan): string;

implementation

const
  { typed constants of a record array do not compile here (E2029), so the
    table is split: names in one string array, numbers in one 2-D array.
    columns: No, X, Y, WinStart, WinEnd, ServiceMin }
  DsStopName: array[0..DsStopCount - 1] of string = (
    '城南超市', '钢厂食堂', '妇幼保健院', '学府路便利店',
    '老城菜场', '高铁站仓', '城北工业园', '湖畔餐厅');

  DsStopNum: array[0..DsStopCount - 1, 0..5] of Double = (
    (1, 0, 4, 20, 60, 8),
    (2, 6, 3, 60, 120, 10),
    (3, 3, 7, 100, 150, 9),
    (4, 8, 7, 150, 210, 7),
    (5, 2, -3, 30, 90, 6),
    (6, 9, 1, 120, 180, 8),
    (7, 1, 10, 200, 260, 12),
    (8, -4, 6, 90, 150, 6));

function DsStop(Idx: Integer): TDsStop;
begin
  if (Idx < 0) or (Idx > DsStopCount - 1) then
    begin
      Result.No := 0;
      Result.Name := '';
      Result.X := 0;
      Result.Y := 0;
      Result.WinStart := 0;
      Result.WinEnd := 0;
      Result.ServiceMin := 0;
    end
  else
    begin
      Result.No := Trunc(DsStopNum[Idx, 0]);
      Result.Name := DsStopName[Idx];
      Result.X := DsStopNum[Idx, 1];
      Result.Y := DsStopNum[Idx, 2];
      Result.WinStart := DsStopNum[Idx, 3];
      Result.WinEnd := DsStopNum[Idx, 4];
      Result.ServiceMin := DsStopNum[Idx, 5];
    end;
end;

function DsDistKm(const AX, AY, BX, BY: Double): Double;
begin
  Result := Sqrt(Sqr(BX - AX) + Sqr(BY - AY));
end;

function DsLegMinutes(const Km: Double): Double;
begin
  Result := Km * 60.0 / DsSpeedKmh;
end;

procedure InitPlan(var P: TDsPlan; const PlanName: string);
var
  I: Integer;
begin
  P.Name := PlanName;
  P.TotalKm := 0;
  P.DriveMin := 0;
  P.WaitMin := 0;
  P.WorkMin := 0;
  P.LateMin := 0;
  P.LateCount := 0;
  P.FinishMin := 0;
  P.PenaltyYuan := 0;
  P.FuelYuan := 0;
  P.LaborYuan := 0;
  P.TotalCostYuan := 0;
  P.WorstVisit := -1;
  P.WorstLateMin := 0;
  P.Valid := True;
  P.Message := 'ok';
  for I := 0 to DsStopCount - 1 do
    begin
      P.Visits[I].StopIdx := -1;
      P.Visits[I].LegKm := 0;
      P.Visits[I].ArriveMin := 0;
      P.Visits[I].WaitMin := 0;
      P.Visits[I].StartMin := 0;
      P.Visits[I].DoneMin := 0;
      P.Visits[I].LateMin := 0;
    end;
end;

function DsSimulate(const Order: array of Integer; const PlanName: string): TDsPlan;
var
  I, Idx: Integer;
  S, PrevS: TDsStop;
  Clock, Leg, Arrive, Start, Done, Late: Double;
  Used: array[0..DsStopCount - 1] of Boolean;
begin
  InitPlan(Result, PlanName);
  if Length(Order) <> DsStopCount then
    begin
      Result.Valid := False;
      Result.Message := 'route must visit every stop exactly once';
      Exit;
    end;

  for I := 0 to DsStopCount - 1 do
    Used[I] := False;
  for I := 0 to DsStopCount - 1 do
    begin
      Idx := Order[I];
      if (Idx < 0) or (Idx > DsStopCount - 1) or Used[Idx] then
        begin
          Result.Valid := False;
          Result.Message := 'duplicate or invalid stop index';
          Exit;
        end;
      Used[Idx] := True;
    end;

  Clock := 0;
  PrevS := DsStop(0);
  PrevS.X := DsDepotX;
  PrevS.Y := DsDepotY;
  PrevS.No := 0;

  for I := 0 to DsStopCount - 1 do
    begin
      S := DsStop(Order[I]);
      if I = 0 then
        Leg := DsDistKm(DsDepotX, DsDepotY, S.X, S.Y)
      else
        Leg := DsDistKm(PrevS.X, PrevS.Y, S.X, S.Y);
      Arrive := Clock + DsLegMinutes(Leg);
      Start := Arrive;
      if Start < S.WinStart then
        Start := S.WinStart;
      Done := Start + S.ServiceMin;
      Late := Start - S.WinEnd;
      if Late < 0 then
        Late := 0;

      Result.Visits[I].StopIdx := Order[I];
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
      Result.DriveMin := Result.DriveMin + DsLegMinutes(Leg);
      Result.WaitMin := Result.WaitMin + (Start - Arrive);
      Result.WorkMin := Result.WorkMin + S.ServiceMin;

      Clock := Done;
      PrevS := S;
    end;

  Result.FinishMin := Clock;
  Result.PenaltyYuan := Result.LateCount * DsLateYuanPerStop
    + Result.LateMin * DsLateYuanPerMin;
  Result.FuelYuan := Result.TotalKm * DsFuelYuanPerKm;
  Result.LaborYuan := Result.FinishMin * DsLaborYuanPerMin;
  Result.TotalCostYuan := Result.PenaltyYuan + Result.FuelYuan + Result.LaborYuan;
end;

function DsPlanManual: TDsPlan;
var
  Order: array[0..DsStopCount - 1] of Integer;
  I: Integer;
begin
  for I := 0 to DsStopCount - 1 do
    Order[I] := I;               { 1,2,3,4,5,6,7,8 as typed }
  Result := DsSimulate(Order, DsPlanNameManual);
end;

function DsPlanNearest: TDsPlan;
var
  Order: array[0..DsStopCount - 1] of Integer;
  Used: array[0..DsStopCount - 1] of Boolean;
  I, Best, Idx: Integer;
  CurX, CurY, BestKm, Km: Double;
begin
  for I := 0 to DsStopCount - 1 do
    Used[I] := False;
  CurX := DsDepotX;
  CurY := DsDepotY;
  for I := 0 to DsStopCount - 1 do
    begin
      Best := -1;
      BestKm := 0;
      for Idx := 0 to DsStopCount - 1 do
        if not Used[Idx] then
          begin
            Km := DsDistKm(CurX, CurY, DsStop(Idx).X, DsStop(Idx).Y);
            if (Best < 0) or (Km < BestKm) then
              begin
                Best := Idx;
                BestKm := Km;
              end;
          end;
      if Best < 0 then
        Break;
      Used[Best] := True;
      Order[I] := Best;
      CurX := DsStop(Best).X;
      CurY := DsStop(Best).Y;
    end;
  Result := DsSimulate(Order, DsPlanNameNear);
end;

function DsPlanWindow: TDsPlan;
var
  Order: array[0..DsStopCount - 1] of Integer;
  Keys: array[0..DsStopCount - 1] of Double;
  I, J, TmpI: Integer;
  TmpK: Double;
begin
  for I := 0 to DsStopCount - 1 do
    begin
      Order[I] := I;
      Keys[I] := DsStop(I).WinEnd;
    end;
  { earliest due date first, ties broken by the printed stop number }
  for I := 0 to DsStopCount - 2 do
    for J := 0 to DsStopCount - 2 - I do
      if (Keys[J] > Keys[J + 1])
        or ((Keys[J] = Keys[J + 1]) and (DsStop(Order[J]).No > DsStop(Order[J + 1]).No)) then
        begin
          TmpK := Keys[J];
          Keys[J] := Keys[J + 1];
          Keys[J + 1] := TmpK;
          TmpI := Order[J];
          Order[J] := Order[J + 1];
          Order[J + 1] := TmpI;
        end;
  Result := DsSimulate(Order, DsPlanNameWindow);
end;

function DsBestOf(const A, B, C: TDsPlan): Integer;
begin
  Result := 0;
  if B.TotalCostYuan < A.TotalCostYuan then
    Result := 1;
  if (C.TotalCostYuan < A.TotalCostYuan) and (C.TotalCostYuan < B.TotalCostYuan) then
    Result := 2;
end;

function DsPlanCostText(const P: TDsPlan): string;
begin
  Result := '罚 ' + FormatFloat('0.0', P.PenaltyYuan) + ' + 油 '
    + FormatFloat('0.0', P.FuelYuan) + ' + 人 '
    + FormatFloat('0.0', P.LaborYuan) + ' = ' + FormatFloat('0.0', P.TotalCostYuan);
end;

end.

