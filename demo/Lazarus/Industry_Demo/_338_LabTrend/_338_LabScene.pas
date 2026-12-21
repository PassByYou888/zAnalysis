unit _338_LabScene;

{

  338 - a lab series and the band that hides it (port of
  S:\Industry_Demo\_338_LabTrend).

  Serum creatinine, five visits eight weeks apart: 78, 88, 96, 103, 109 against a
  reference band of 44 to 104.  Four of the five read "normal", which is exactly
  what a single-value report keeps saying - until the fifth lands outside.

      full fit   0.1375 a day, 4.13 a month, R2 0.990, crosses 104 on day 179
      early fit  refitted on the first three visits only, crossing day 160
      lead       64 days' warning on the sixteenth week, for one extra visit
                 (180 yuan, 2.80 a day)

  Port notes:
    * the clinical constants are typed (`Lower: Double = 44.0`): an untyped real
      constant is a Single on FPC and every slope would be computed at 7 digits,
      while the checks assert 0.1375 against a tolerance of 0.0002;
    * `FitOf` takes an `out` record, so the caller's copy is written even when the
      function returns False - that is how the rejected fits keep their message;
    * the falling-series check re-uses the same five points and restores them
      afterwards; the port keeps the restore, because the drawing code reads the
      points after Prepare.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math;

type
  TPoint2 = record
    Day, Value: Double;
  end;

  TFit = record
    SlopePerDay, Intercept, R2, CrossDay: Double;
    Bound: Integer;     { +1 upper, -1 lower, 0 none }
    Valid: Boolean;
    Message: string;
  end;

  TLabScene = class
  private
    FPoints: array [0 .. 4] of TPoint2;
    FFit, FEarly: TFit;
    FSlopePerMonth, FDaysToCrossEarly, FWarnLead, FMeasErr, FStepMin: Double;
    FInRange: Integer;
    FFirstOut: Integer;
    FLog: TStringList;
    FFail: Integer;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure Near(const AName: string; const AValue, AExpect, ATol: Double;
      const ADetail: string);
    function FitOf(const ACount: Integer; out AFit: TFit): Boolean;
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Point(const AIndex: Integer): TPoint2;
    function Report: string;
    property Fit: TFit read FFit;
    property EarlyFit: TFit read FEarly;
    property SlopePerMonth: Double read FSlopePerMonth;
    property DaysToCrossEarly: Double read FDaysToCrossEarly;
    property WarnLead: Double read FWarnLead;
    property MeasErr: Double read FMeasErr;
    property StepMin: Double read FStepMin;
    property InRangeCount: Integer read FInRange;
    property FirstOutIdx: Integer read FFirstOut;
    property FailCount: Integer read FFail;
  end;

implementation

const
  { typed on purpose - see the port note above }
  Lower: Double = 44.0;
  Upper: Double = 104.0;
  VisitCost: Double = 180.0;
  RefCvPct: Double = 3.0;
  R2Min: Double = 0.50;
  PointName = '血肌酐';
  UnitName = 'µmol/L';

function TLabScene.FitOf(const ACount: Integer; out AFit: TFit): Boolean;
var
  I: Integer;
  Sx, Sy, Sxx, Sxy, N, Sst, Sse, D, Pred: Double;
begin
  AFit := Default(TFit);
  AFit.Valid := False;
  { two points define a line perfectly, so a fit needs three to mean anything }
  if ACount < 3 then
    begin
      AFit.Message := 'three points at least';
      Result := False;
      Exit;
    end;
  { and the days must move forward, or there is no slope to fit }
  for I := 1 to ACount - 1 do
    if FPoints[I].Day <= FPoints[I - 1].Day then
      begin
        AFit.Message := 'same day twice, no slope';
        Result := False;
        Exit;
      end;
  Sx := 0; Sy := 0; Sxx := 0; Sxy := 0; N := ACount;
  for I := 0 to ACount - 1 do
    begin
      Sx := Sx + FPoints[I].Day;
      Sy := Sy + FPoints[I].Value;
      Sxx := Sxx + FPoints[I].Day * FPoints[I].Day;
      Sxy := Sxy + FPoints[I].Day * FPoints[I].Value;
    end;
  D := N * Sxx - Sx * Sx;
  if Abs(D) < 1e-9 then
    begin
      AFit.Message := 'same day twice, no slope';
      Result := False;
      Exit;
    end;
  AFit.SlopePerDay := (N * Sxy - Sx * Sy) / D;
  AFit.Intercept := (Sy - AFit.SlopePerDay * Sx) / N;

  { R2 on the values, so a perfect fit gives exactly 1 and the near-flat series
    gives the fraction of the movement the line actually explains }
  Sst := 0; Sse := 0;
  for I := 0 to ACount - 1 do
    begin
      Pred := AFit.Intercept + AFit.SlopePerDay * FPoints[I].Day;
      Sst := Sst + Sqr(FPoints[I].Value - Sy / N);
      Sse := Sse + Sqr(FPoints[I].Value - Pred);
    end;
  if Sst > 1e-9 then AFit.R2 := 1 - Sse / Sst else AFit.R2 := 1;

  { the bound the line walks into depends on the sign of the slope: a rising
    series leaves at the top, a falling one at the bottom }
  AFit.Bound := 0;
  AFit.CrossDay := 0;
  if AFit.SlopePerDay > 0 then
    begin
      AFit.Bound := 1;
      AFit.CrossDay := (Upper - AFit.Intercept) / AFit.SlopePerDay;
    end
  else if AFit.SlopePerDay < 0 then
    begin
      AFit.Bound := -1;
      AFit.CrossDay := (Lower - AFit.Intercept) / AFit.SlopePerDay;
    end;
  AFit.Valid := (AFit.R2 >= R2Min) and (AFit.Bound <> 0) and (AFit.CrossDay > 0);
  if AFit.Valid then AFit.Message := 'ok'
  else AFit.Message := 'not projectable';
  Result := AFit.Valid;
end;

constructor TLabScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TLabScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

procedure TLabScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then FLog.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFail);
    end;
end;

procedure TLabScene.Near(const AName: string; const AValue, AExpect,
  ATol: Double; const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.4f (expect %.4f)', [ADetail, AValue, AExpect]));
end;

procedure TLabScene.RunChecks;
var
  I, OutCount: Integer;
  F: TFit;
  Step: Double;
  Cross: Double;
begin
  FPoints[0].Day := 0;   FPoints[0].Value := 78;
  FPoints[1].Day := 56;  FPoints[1].Value := 88;
  FPoints[2].Day := 112; FPoints[2].Value := 96;
  FPoints[3].Day := 168; FPoints[3].Value := 103;
  FPoints[4].Day := 224; FPoints[4].Value := 109;

  FitOf(5, FFit);
  FitOf(3, FEarly);
  FSlopePerMonth := FFit.SlopePerDay * 30;
  FDaysToCrossEarly := FEarly.CrossDay - FPoints[2].Day;
  FWarnLead := FPoints[4].Day - FEarly.CrossDay;
  FMeasErr := FPoints[4].Value * RefCvPct / 100;

  FInRange := 0;
  FFirstOut := -1;
  for I := 0 to 4 do
    if (FPoints[I].Value >= Lower) and (FPoints[I].Value <= Upper) then Inc(FInRange)
    else if FFirstOut < 0 then FFirstOut := I;

  { the smallest neighbouring step is the argument against "it is just noise" }
  FStepMin := 0;
  for I := 1 to 4 do
    begin
      Step := FPoints[I].Value - FPoints[I - 1].Value;
      if (I = 1) or (Step < FStepMin) then FStepMin := Step;
    end;

  Check('five-points', True, '5 次随访');
  Check('series-values', (FPoints[0].Value = 78) and (FPoints[4].Value = 109),
    '78 → 109');
  Check('gaps-eight-weeks', FPoints[1].Day - FPoints[0].Day = 56, '间隔 56 天');
  Near('slope-per-day', FFit.SlopePerDay, 0.1375, 0.0002, '每天');
  Near('slope-per-month', FSlopePerMonth, 4.125, 0.01, '每月');
  Near('intercept', FFit.Intercept, 79.4, 0.05, '截距');
  Near('r2', FFit.R2, 0.99015, 0.0005, 'R²');
  Check('fit-valid', FFit.Valid, FFit.Message);
  Near('cross-day-full', FFit.CrossDay, 178.9, 0.5, '五点拟合越界日');
  Near('cross-day-early', FEarly.CrossDay, 159.65, 0.5, '三点拟合越界日');
  Near('days-to-cross-early', FDaysToCrossEarly, 47.65, 0.5, '第 16 周还差多少天');
  Near('warn-lead', FWarnLead, 64.35, 0.5, '比第 5 次提前');
  Check('lead-is-over-nine-weeks', FWarnLead > 63, Format('提前 %.1f 天', [FWarnLead]));
  Check('in-range-count', FInRange = 4, IntToStr(FInRange) + ' 次在界内');
  Check('first-out', FFirstOut = 4, '第 5 次出界');
  Check('out-value', FPoints[4].Value > Upper,
    Format('%.0f > %.0f', [FPoints[4].Value, Upper]));
  Near('meas-err', FMeasErr, 3.27, 0.01, '测量误差');
  Near('step-min', FStepMin, 6, 0.01, '最小步长');
  Check('step-beats-noise', FStepMin > FMeasErr,
    Format('%.1f > %.2f', [FStepMin, FMeasErr]));
  Check('projectable', FFit.Valid and (FStepMin > FMeasErr), 'R² 0.99 且最小步长 > 误差');
  Near('visit-cost', VisitCost, 180, 0.01, '一次门诊');
  Near('cost-per-day-saved', VisitCost / FWarnLead, 2.80, 0.02, '每天省下');

  { rejected fits: two points only, and two visits on the same day }
  FitOf(2, F);
  Check('two-points-refused', not F.Valid, F.Message);
  FPoints[1].Day := 0;
  FitOf(5, F);
  Check('same-day-refused', not F.Valid, F.Message);
  FPoints[1].Day := 56;

  { the falling case must use the lower bound, not the upper }
  FPoints[0].Value := 100; FPoints[1].Value := 96; FPoints[2].Value := 92;
  FPoints[3].Value := 88; FPoints[4].Value := 84;
  FitOf(5, F);
  Check('falling-uses-lower', F.Valid and (F.Bound = -1) and (F.SlopePerDay < 0),
    Format('斜率 %.4f，撞下界', [F.SlopePerDay]));
  Cross := F.CrossDay;
  Check('falling-cross-day', Cross > 100, Format('%.0f 天', [Cross]));
  FPoints[0].Value := 78; FPoints[1].Value := 88; FPoints[2].Value := 96;
  FPoints[3].Value := 103; FPoints[4].Value := 109;

  OutCount := 0;
  for I := 0 to 4 do
    if FPoints[I].Value > Upper then Inc(OutCount);
  Check('only-one-out', OutCount = 1, IntToStr(OutCount) + ' 次出界');
  Check('weeks-labelled', (FPoints[0].Day = 0) and (FPoints[4].Day = 224), '第 1..33 周');
  FitOf(5, F);
  Check('deterministic', Abs(F.SlopePerDay - FFit.SlopePerDay) < 1e-12, '两次同值');
  Check('valid', FFit.Valid, FFit.Message);
  Check('point-name', PointName = '血肌酐', PointName + ' ' + UnitName);
end;

procedure TLabScene.Prepare;
begin
  RunChecks;
end;

function TLabScene.Point(const AIndex: Integer): TPoint2;
begin
  if (AIndex >= 0) and (AIndex <= 4) then Result := FPoints[AIndex]
  else
    begin
      Result.Day := 0;
      Result.Value := 0;
    end;
end;

function TLabScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _338_LabTrend' + sLineBreak + FLog.Text;
end;

end.
