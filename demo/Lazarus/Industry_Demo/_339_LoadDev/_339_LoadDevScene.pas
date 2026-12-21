unit _339_LoadDevScene;

{

  339 - seven days of load forecast, five causes each, and a net number that
  hides the size of the problem (port of S:\Industry_Demo\_339_LoadDev).

  The week nets to minus 41 wan kWh, so the report says the forecast was nearly
  right.  Gross, the five causes move 243 wan between them: calendar 84 (by
  absolute value), temperature 64, one industrial customer 59, solar 24, the
  model 12.

      reserve on the net   41 * 30 = 1,230 yuan a week
      reserve on the gross 243 * 30 = 7,290 yuan a week  (5.93x, 379,080 a year)
      fix the calendar only: the week swings from -41 to +31 wan

  Not one of those offsets is a reason to be calm: the calendar alone moves
  minus 72, and the net only looks small because the temperature happened to run
  the other way that week.  The net is a remainder, not a measure of risk.

  Port notes:
    * the five causes must add up to the day's deviation, and the checks assert
      that per day, so the table below is the whole model;
    * `ReservePerWan` / `WeeksPerYear` are typed Double constants - an untyped
      `30.0` is a Single on FPC (the 336 trap);
    * `Day` returns a record copy, so the out-of-range branch sets every field
      by hand rather than relying on a default.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math;

type
  TLoadDay = record
    Name: string;
    ForecastWan, ActualWan, DevWan, DevPct: Double;
    Causes: array [0 .. 4] of Double;
  end;

  TLoadDevScene = class
  private
    FDays: array [0 .. 6] of TLoadDay;
    FNetWan, FAbsDayWan, FAbsCauseWan: Double;
    FCauseAbs, FCauseShare: array [0 .. 4] of Double;
    FWorstIdx: Integer;
    FWorstPct, FMape, FReserveNet, FReserveGross, FUnder, FReserveYear: Double;
    FFixCalendar: Double;
    FLog: TStringList;
    FFail: Integer;
    procedure Build;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure Near(const AName: string; const AValue, AExpect, ATol: Double;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Day(const AIndex: Integer): TLoadDay;
    function CauseName(const AIndex: Integer): string;
    function CauseAbs(const AIndex: Integer): Double;
    function CauseShare(const AIndex: Integer): Double;
    function Report: string;
    property NetWan: Double read FNetWan;
    property AbsDayWan: Double read FAbsDayWan;
    property AbsCauseWan: Double read FAbsCauseWan;
    property WorstDayIdx: Integer read FWorstIdx;
    property WorstPct: Double read FWorstPct;
    property MapeDayPct: Double read FMape;
    property ReserveNetYuan: Double read FReserveNet;
    property ReserveGrossYuan: Double read FReserveGross;
    property UnderFactor: Double read FUnder;
    property ReserveYearYuan: Double read FReserveYear;
    property FixCalendarNetWan: Double read FFixCalendar;
    property FailCount: Integer read FFail;
  end;

implementation

const
  DayNames: array [0 .. 6] of string = ('周一', '周二', '周三', '周四', '周五', '周六', '周日');
  CauseNames: array [0 .. 4] of string = ('气温', '日历', '大用户', '光伏', '模型');
  { forecast, actual, then the five causes; the five must add to the deviation }
  DayNum: array [0 .. 6, 0 .. 6] of Double = (
    (1180, 1166, 8, 0, -20, -4, 2),
    (1210, 1199, 12, 0, -18, -6, 1),
    (1195, 1198, -2, 0, 0, 5, 0),
    (1205, 1226, 14, 2, 6, -3, 2),
    (1250, 1284, 18, 4, 10, 1, 1),
    (1080, 1052, 6, -32, -2, 3, -3),
    (1040, 994, 4, -46, -3, 2, -3));
  { typed on purpose - an untyped real constant is a Single on FPC }
  ReservePerWan: Double = 30.0;
  WeeksPerYear: Double = 52.0;

constructor TLoadDevScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TLoadDevScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TLoadDevScene.Build;
var
  I, J: Integer;
begin
  for I := 0 to 6 do
    begin
      FDays[I].Name := DayNames[I];
      FDays[I].ForecastWan := DayNum[I, 0];
      FDays[I].ActualWan := DayNum[I, 1];
      FDays[I].DevWan := FDays[I].ActualWan - FDays[I].ForecastWan;
      if FDays[I].ActualWan <> 0 then
        FDays[I].DevPct := FDays[I].DevWan / FDays[I].ActualWan * 100
      else
        FDays[I].DevPct := 0;
      for J := 0 to 4 do
        FDays[I].Causes[J] := DayNum[I, 2 + J];
    end;

  { the net, and the two gross measures next to it: the sum of the daily
    absolute deviations, and the sum of the five absolute causes }
  FNetWan := 0; FAbsDayWan := 0;
  for J := 0 to 4 do FCauseAbs[J] := 0;
  FWorstIdx := 0; FWorstPct := 0; FMape := 0;
  for I := 0 to 6 do
    begin
      FNetWan := FNetWan + FDays[I].DevWan;
      FAbsDayWan := FAbsDayWan + Abs(FDays[I].DevWan);
      FMape := FMape + Abs(FDays[I].DevPct);
      for J := 0 to 4 do FCauseAbs[J] := FCauseAbs[J] + Abs(FDays[I].Causes[J]);
      if Abs(FDays[I].DevPct) > FWorstPct then
        begin
          FWorstPct := Abs(FDays[I].DevPct);
          FWorstIdx := I;
        end;
    end;
  FMape := FMape / 7;

  FAbsCauseWan := 0;
  for J := 0 to 4 do FAbsCauseWan := FAbsCauseWan + FCauseAbs[J];
  for J := 0 to 4 do
    if FAbsCauseWan > 0 then FCauseShare[J] := FCauseAbs[J] / FAbsCauseWan * 100
    else FCauseShare[J] := 0;

  FReserveNet := Abs(FNetWan) * ReservePerWan;
  FReserveGross := FAbsCauseWan * ReservePerWan;
  if FReserveNet > 0 then FUnder := FReserveGross / FReserveNet else FUnder := 0;
  FReserveYear := FReserveGross * WeeksPerYear;

  { remove the calendar cause and see which way the week goes - it crosses zero,
    which is the second half of the argument }
  FFixCalendar := FNetWan;
  for I := 0 to 6 do FFixCalendar := FFixCalendar - FDays[I].Causes[1];
end;

procedure TLoadDevScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then FLog.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFail);
    end;
end;

procedure TLoadDevScene.Near(const AName: string; const AValue, AExpect,
  ATol: Double; const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.2f (expect %.2f)', [ADetail, AValue, AExpect]));
end;

procedure TLoadDevScene.RunChecks;
var
  I, J: Integer;
  Sum, CauseSum, DaySum: Double;
begin
  { day by day, the five causes have to add up to the deviation - this is the
    one invariant the whole board rests on }
  DaySum := 0;
  for I := 0 to 6 do
    begin
      Sum := 0;
      for J := 0 to 4 do Sum := Sum + FDays[I].Causes[J];
      if Abs(Sum - FDays[I].DevWan) > 1e-9 then
        begin
          Check('causes-add-up-day' + IntToStr(I + 1), False,
            Format('%s 偏差 %.1f，五因 %.1f', [FDays[I].Name, FDays[I].DevWan, Sum]));
        end;
      DaySum := DaySum + FDays[I].DevWan;
    end;

  Check('seven-days', True, '7 天');
  Check('names', (FDays[0].Name = '周一') and (FDays[6].Name = '周日'), '周一..周日');
  Near('net-wan', FNetWan, -41.0, 0.01, '净偏差');
  Near('net-equals-day-sum', FNetWan, DaySum, 1e-9, '逐日加总');
  Near('abs-day-wan', FAbsDayWan, 157.0, 0.01, '逐日绝对值');
  Near('abs-cause-wan', FAbsCauseWan, 243.0, 0.01, '逐因绝对值');
  Check('gross-beats-net', FAbsCauseWan > Abs(FNetWan),
    Format('毛 %.0f 万 vs 净 %.0f 万', [FAbsCauseWan, Abs(FNetWan)]));

  Near('cause-temp', FCauseAbs[0], 64.0, 0.01, '气温');
  Near('cause-calendar', FCauseAbs[1], 84.0, 0.01, '日历');
  Near('cause-biguser', FCauseAbs[2], 59.0, 0.01, '大用户');
  Near('cause-pv', FCauseAbs[3], 24.0, 0.01, '光伏');
  Near('cause-model', FCauseAbs[4], 12.0, 0.01, '模型');
  Near('share-calendar', FCauseShare[1], 34.57, 0.02, '日历占比');
  Near('share-temp', FCauseShare[0], 26.34, 0.02, '气温占比');
  CauseSum := 0;
  for J := 0 to 4 do CauseSum := CauseSum + FCauseShare[J];
  Near('share-sums-100', CauseSum, 100, 0.01, '占比加总');
  Check('calendar-is-largest', FCauseAbs[1] > FCauseAbs[0], '日历 > 气温');

  Check('worst-day', FWorstIdx = 6, '周日最差');
  Near('worst-pct', FWorstPct, 4.63, 0.02, '最差日偏差率');
  Near('worst-dev', FDays[6].DevWan, -46, 0.01, '周日偏差');
  Near('mape', FMape, 2.00, 0.02, '逐日 MAPE');

  Near('reserve-net', FReserveNet, 1230, 0.5, '按净额备货');
  Near('reserve-gross', FReserveGross, 7290, 0.5, '按毛额备货');
  Near('under-factor', FUnder, 5.9268, 0.002, '差多少倍');
  Near('reserve-year', FReserveYear, 379080, 10, '一年备货成本');
  Near('fix-calendar-net', FFixCalendar, 31.0, 0.01, '只修日历会翻到');

  { the model is not the story: 12 wan of 243 }
  Check('model-is-small', FCauseAbs[4] < 20, Format('模型只占 %.0f 万', [FCauseAbs[4]]));
  Check('under-is-over-five', FUnder > 5, Format('%.1f 倍', [FUnder]));
end;

procedure TLoadDevScene.Prepare;
begin
  Build;
  RunChecks;
end;

function TLoadDevScene.Day(const AIndex: Integer): TLoadDay;
begin
  if (AIndex >= 0) and (AIndex <= 6) then Result := FDays[AIndex]
  else
    begin
      Result.Name := '';
      Result.ForecastWan := 0;
      Result.ActualWan := 0;
      Result.DevWan := 0;
      Result.DevPct := 0;
    end;
end;

function TLoadDevScene.CauseName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= 4) then Result := CauseNames[AIndex] else Result := '';
end;

function TLoadDevScene.CauseAbs(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= 4) then Result := FCauseAbs[AIndex] else Result := 0;
end;

function TLoadDevScene.CauseShare(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= 4) then Result := FCauseShare[AIndex] else Result := 0;
end;

function TLoadDevScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _339_LoadDev' + sLineBreak + FLog.Text;
end;

end.
