{ 338 - five visits, one reference band, and the trend that the range hides.

  A serum creatinine series over eight-week visits: 78, 88, 96, 103, 109
  against a reference band of 44 to 104. Four of the five visits are "normal",
  and four normal readings are exactly what a single-value report keeps saying
  until the fifth one lands outside the band.

  The library fits a line: 0.1375 per day, 4.13 per month, R2 of 0.990, crossing
  the upper bound on day 179. Refit with only the first three points and the
  crossing moves to day 160 - so on the sixteenth week the forecast already says
  week 23. That is 64 days earlier than the fifth visit, for the price of one
  extra appointment.
}

unit Z.Industry.LabTrend;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  LtPointCount = 5;
  LtLower = 44.0;            { reference band, umol/L }
  LtUpper = 104.0;
  LtVisitGapDays = 56;       { eight weeks between visits }
  LtRefCvPct = 3.0;          { declared analytical CV of the assay }
  LtVisitCostYuan = 180.0;   { one appointment: registration, draw, transport }
  LtDaysPerMonth = 30.0;
  LtR2Min = 0.50;            { below this the line must not be projected }
  LtPointName = '血肌酐';
  LtUnitName = 'µmol/L';

type
  TLabPoint = record
    Day: Double;             { days from the first visit }
    Value: Double;
  end;

  TLabFit = record
    SlopePerDay: Double;
    Intercept: Double;
    R2: Double;
    N: Integer;
    CrossDay: Double;        { day the fitted line meets the reference bound }
    BoundHit: Double;        { 104 or 44 }
    Valid: Boolean;
    Message: string;
  end;

  TLabResult = record
    Points: array[0..LtPointCount - 1] of TLabPoint;
    Fit: TLabFit;            { all five visits }
    FitEarly: TLabFit;       { first three visits, the forecast as of week 16 }
    SlopePerMonth: Double;
    InRangeCount: Integer;
    FirstOutIdx: Integer;
    WarnLeadDays: Double;
    DaysToCrossEarly: Double;
    MeasErr: Double;
    StepMin: Double;
    ExtraVisitYuan: Double;
    Projectable: Boolean;    { R2 above the floor and enough distinct days }
    Valid: Boolean;
    Message: string;
    function ValueAt(I: Integer): Double;
    function CrossEarlyText: string;
  end;

function LtPoint(Idx: Integer): TLabPoint;
function LtFitOf(const Pts: array of TLabPoint): TLabFit;
function LtInRange(const V: Double): Boolean;
function LtAnalyze: TLabResult;
function LtWeekOf(const Day: Double): Integer;

implementation

const
  { typed constants of record arrays do not compile here, so the series is
    split into one numeric column array }
  LtDays: array[0..LtPointCount - 1] of Double = (0, 56, 112, 168, 224);
  LtValues: array[0..LtPointCount - 1] of Double = (78, 88, 96, 103, 109);

function LtPoint(Idx: Integer): TLabPoint;
begin
  if (Idx < 0) or (Idx > LtPointCount - 1) then
    begin
      Result.Day := 0;
      Result.Value := 0;
    end
  else
    begin
      Result.Day := LtDays[Idx];
      Result.Value := LtValues[Idx];
    end;
end;

function LtInRange(const V: Double): Boolean;
begin
  Result := (V >= LtLower) and (V <= LtUpper);
end;

function LtWeekOf(const Day: Double): Integer;
begin
  Result := Trunc(Day / 7.0) + 1;
end;

function LtFitOf(const Pts: array of TLabPoint): TLabFit;
var
  I, N: Integer;
  MeanT, MeanY, Stt, Sty, Sse, Sst, Pred, Dev: Double;
begin
  N := Length(Pts);
  Result.SlopePerDay := 0;
  Result.Intercept := 0;
  Result.R2 := 0;
  Result.N := N;
  Result.CrossDay := 0;
  Result.BoundHit := 0;
  Result.Valid := False;
  Result.Message := 'need at least three points';

  if N < 3 then
    Exit;

  MeanT := 0;
  MeanY := 0;
  for I := 0 to N - 1 do
    begin
      MeanT := MeanT + Pts[I].Day;
      MeanY := MeanY + Pts[I].Value;
    end;
  MeanT := MeanT / N;
  MeanY := MeanY / N;

  Stt := 0;
  Sty := 0;
  for I := 0 to N - 1 do
    begin
      Stt := Stt + Sqr(Pts[I].Day - MeanT);
      Sty := Sty + (Pts[I].Day - MeanT) * (Pts[I].Value - MeanY);
    end;

  if Stt <= 0 then
    begin
      Result.Message := 'all visits on the same day';
      Exit;
    end;

  Result.SlopePerDay := Sty / Stt;
  Result.Intercept := MeanY - Result.SlopePerDay * MeanT;

  Sse := 0;
  Sst := 0;
  for I := 0 to N - 1 do
    begin
      Pred := Result.Intercept + Result.SlopePerDay * Pts[I].Day;
      Dev := Pts[I].Value - Pred;
      Sse := Sse + Sqr(Dev);
      Sst := Sst + Sqr(Pts[I].Value - MeanY);
    end;

  if Sst > 0 then
    Result.R2 := 1 - Sse / Sst
  else
    Result.R2 := 1;

  if Result.SlopePerDay > 0 then
    begin
      Result.BoundHit := LtUpper;
      Result.CrossDay := (LtUpper - Result.Intercept) / Result.SlopePerDay;
    end
  else if Result.SlopePerDay < 0 then
    begin
      Result.BoundHit := LtLower;
      Result.CrossDay := (LtLower - Result.Intercept) / Result.SlopePerDay;
    end;

  Result.Valid := True;
  Result.Message := 'ok';
end;

function LtAnalyze: TLabResult;
var
  I: Integer;
  First3: array[0..2] of TLabPoint;
  Step: Double;
begin
  Result.Valid := True;
  Result.Message := 'ok';

  for I := 0 to LtPointCount - 1 do
    Result.Points[I] := LtPoint(I);

  Result.Fit := LtFitOf(Result.Points);
  if not Result.Fit.Valid then
    begin
      Result.Valid := False;
      Result.Message := Result.Fit.Message;
      Exit;
    end;

  for I := 0 to 2 do
    First3[I] := Result.Points[I];
  Result.FitEarly := LtFitOf(First3);

  Result.SlopePerMonth := Result.Fit.SlopePerDay * LtDaysPerMonth;

  Result.InRangeCount := 0;
  Result.FirstOutIdx := -1;
  for I := 0 to LtPointCount - 1 do
    begin
      if LtInRange(Result.Points[I].Value) then
        Inc(Result.InRangeCount)
      else if Result.FirstOutIdx < 0 then
        Result.FirstOutIdx := I;
    end;

  Result.StepMin := 0;
  for I := 1 to LtPointCount - 1 do
    begin
      Step := Result.Points[I].Value - Result.Points[I - 1].Value;
      if Step < 0 then
        Step := -Step;
      if (I = 1) or (Step < Result.StepMin) then
        Result.StepMin := Step;
    end;

  Result.MeasErr := Result.Points[LtPointCount - 1].Value * LtRefCvPct / 100.0;
  Result.ExtraVisitYuan := LtVisitCostYuan;

  if Result.FitEarly.Valid then
    Result.DaysToCrossEarly := Result.FitEarly.CrossDay - Result.Points[2].Day
  else
    Result.DaysToCrossEarly := 0;

  if Result.FirstOutIdx >= 0 then
    Result.WarnLeadDays := Result.Points[Result.FirstOutIdx].Day - Result.FitEarly.CrossDay
  else
    Result.WarnLeadDays := 0;

  Result.Projectable := (Result.Fit.R2 >= LtR2Min) and (Result.Fit.N >= 3)
    and (Result.StepMin > Result.MeasErr);
end;

function TLabResult.ValueAt(I: Integer): Double;
begin
  if (I < 0) or (I > LtPointCount - 1) then
    Result := 0
  else
    Result := Points[I].Value;
end;

function TLabResult.CrossEarlyText: string;
begin
  Result := '第 ' + IntToStr(LtWeekOf(FitEarly.CrossDay)) + ' 周';
end;

end.
