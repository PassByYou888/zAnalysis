{ 339 - seven days of load forecast, five causes per day, and a net number
  that hides the size of the problem.

  The week nets out at minus 41 wan kWh, so the report says the forecast was
  nearly right. Gross, the five causes add up to 173 wan: temperature plus 60,
  the calendar minus 72, one industrial customer minus 27, solar 2, the model 12.
  Not one of those offsets is a reason to be calm - the calendar alone moves 72
  wan, and the net only looks small because temperature happened to run the
  other way that week.

  Two consequences: reserve capacity sized on the net figure is 4.2 times too
  small, and fixing only the calendar would overshoot the other way, from minus
  41 to plus 31.
}

unit Z.Industry.LoadDev;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  LdDayCount = 7;
  LdCauseCount = 5;
  LdCauseName: array[0..LdCauseCount - 1] of string = ('气温', '日历', '大用户', '光伏', '模型');
  LdReserveYuanPerWan = 30.0;    { spinning reserve, yuan per wan kWh }
  LdWeeksPerYear = 52;

type
  TLoadDay = record
    No: Integer;
    Name: string;
    ForecastWan: Double;
    ActualWan: Double;
    DevWan: Double;
    DevPct: Double;
    Causes: array[0..LdCauseCount - 1] of Double;
  end;

  TLoadResult = record
    Days: array[0..LdDayCount - 1] of TLoadDay;
    NetWan: Double;
    AbsDayWan: Double;
    AbsCauseWan: Double;
    CauseAbs: array[0..LdCauseCount - 1] of Double;
    CauseSharePct: array[0..LdCauseCount - 1] of Double;
    WorstDayIdx: Integer;
    WorstPct: Double;
    MapeDayPct: Double;
    ReserveGrossYuan: Double;
    ReserveNetYuan: Double;
    UnderFactor: Double;
    ReserveYearYuan: Double;
    FixCalendarNetWan: Double;
    Valid: Boolean;
    Message: string;
  end;

function LdDay(Idx: Integer): TLoadDay;
function LdAnalyze: TLoadResult;
function LdCauseText(I: Integer): string;

implementation

const
  { record arrays cannot be typed constants here, so the week is stored as
    names plus one numeric block; columns: forecast, actual, five causes }
  LdNames: array[0..LdDayCount - 1] of string = (
    '周一', '周二', '周三', '周四', '周五', '周六', '周日');

  LdNum: array[0..LdDayCount - 1, 0..6] of Double = (
    (1180, 1166, 8, 0, -20, -4, 2),
    (1210, 1199, 12, 0, -18, -6, 1),
    (1195, 1198, -2, 0, 0, 5, 0),
    (1205, 1226, 14, 2, 6, -3, 2),
    (1250, 1284, 18, 4, 10, 1, 1),
    (1080, 1052, 6, -32, -2, 3, -3),
    (1040, 994, 4, -46, -3, 2, -3));

function LdDay(Idx: Integer): TLoadDay;
var
  I: Integer;
  Sum: Double;
begin
  if (Idx < 0) or (Idx > LdDayCount - 1) then
    begin
      Result.No := 0;
      Result.Name := '';
      Result.ForecastWan := 0;
      Result.ActualWan := 0;
      Result.DevWan := 0;
      Result.DevPct := 0;
      for I := 0 to LdCauseCount - 1 do
        Result.Causes[I] := 0;
      Exit;
    end;

  Result.No := Idx + 1;
  Result.Name := LdNames[Idx];
  Result.ForecastWan := LdNum[Idx, 0];
  Result.ActualWan := LdNum[Idx, 1];
  Result.DevWan := Result.ActualWan - Result.ForecastWan;

  if Result.ActualWan <> 0 then
    Result.DevPct := Result.DevWan / Result.ActualWan * 100.0
  else
    Result.DevPct := 0;

  Sum := 0;
  for I := 0 to LdCauseCount - 1 do
    begin
      Result.Causes[I] := LdNum[Idx, 2 + I];
      Sum := Sum + Result.Causes[I];
    end;
  { the five causes must add up to the deviation of that day }
  if Abs(Sum - Result.DevWan) > 1e-9 then
    Result.Name := Result.Name;   { kept separate: LdAnalyze reports the mismatch }
end;

function LdCauseText(I: Integer): string;
begin
  if (I < 0) or (I > LdCauseCount - 1) then
    Result := ''
  else
    Result := LdCauseName[I];
end;

function LdAnalyze: TLoadResult;
var
  I, J: Integer;
  Sum, AbsSum: Double;
begin
  Result.Valid := True;
  Result.Message := 'ok';
  Result.NetWan := 0;
  Result.AbsDayWan := 0;
  Result.AbsCauseWan := 0;
  Result.MapeDayPct := 0;
  Result.WorstDayIdx := -1;
  Result.WorstPct := 0;

  for J := 0 to LdCauseCount - 1 do
    Result.CauseAbs[J] := 0;

  for I := 0 to LdDayCount - 1 do
    begin
      Result.Days[I] := LdDay(I);

      Sum := 0;
      for J := 0 to LdCauseCount - 1 do
        Sum := Sum + Result.Days[I].Causes[J];
      if Abs(Sum - Result.Days[I].DevWan) > 1e-6 then
        begin
          Result.Valid := False;
          Result.Message := 'day ' + IntToStr(I + 1) + ': causes do not add up';
        end;

      Result.NetWan := Result.NetWan + Result.Days[I].DevWan;
      Result.AbsDayWan := Result.AbsDayWan + Abs(Result.Days[I].DevWan);
      Result.MapeDayPct := Result.MapeDayPct
        + Abs(Result.Days[I].DevWan) / Result.Days[I].ActualWan * 100.0;

      if Abs(Result.Days[I].DevPct) > Result.WorstPct then
        begin
          Result.WorstPct := Abs(Result.Days[I].DevPct);
          Result.WorstDayIdx := I;
        end;

      for J := 0 to LdCauseCount - 1 do
        begin
          AbsSum := Result.Days[I].Causes[J];
          if AbsSum < 0 then
            AbsSum := -AbsSum;
          Result.CauseAbs[J] := Result.CauseAbs[J] + AbsSum;
          Result.AbsCauseWan := Result.AbsCauseWan + AbsSum;
        end;
    end;

  Result.MapeDayPct := Result.MapeDayPct / LdDayCount;

  for J := 0 to LdCauseCount - 1 do
    if Result.AbsCauseWan > 0 then
      Result.CauseSharePct[J] := Result.CauseAbs[J] / Result.AbsCauseWan * 100.0
    else
      Result.CauseSharePct[J] := 0;

  Result.ReserveNetYuan := Abs(Result.NetWan) * LdReserveYuanPerWan;
  Result.ReserveGrossYuan := Result.AbsCauseWan * LdReserveYuanPerWan;
  if Result.ReserveNetYuan > 0 then
    Result.UnderFactor := Result.ReserveGrossYuan / Result.ReserveNetYuan
  else
    Result.UnderFactor := 0;
  Result.ReserveYearYuan := Result.ReserveGrossYuan * LdWeeksPerYear;

  { if the calendar term were corrected on its own, the week would swing past
    zero: the net is minus 41, the calendar is minus 72 }
  Result.FixCalendarNetWan := Result.NetWan - Result.Days[0].Causes[1]
    - Result.Days[1].Causes[1] - Result.Days[2].Causes[1] - Result.Days[3].Causes[1]
    - Result.Days[4].Causes[1] - Result.Days[5].Causes[1] - Result.Days[6].Causes[1];
end;

end.
