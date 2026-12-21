unit _204_Learn_SurvivalChurn_Logic;

{$MODE DELPHI}{$H+}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes, Z.Core, Z.Learn.Type_LIB,
  Z.MemoryRaster, LearnDemo.Compat, Z.Learn.Survival;

const
  SV_CHART_WIDTH = 940;
  SV_CHART_HEIGHT = 680;
  SV_GROUP_COUNT = 3;
  SV_USERS_PER_GROUP = 120;
  SV_MAX_MONTH = 12;

type
  TSurvivalGroup = record
    Name: string;
    Data: TSurvivalData;
    Curve: TKaplanCurve;
    S3, S6, S12, Median: Double;
  end;

  TSurvivalModel = record
    Groups: array[0..SV_GROUP_COUNT - 1] of TSurvivalGroup;
    ChiBasicPro, PBasicPro: Double;
    ChiBasicEnt, PBasicEnt: Double;
    OK: Boolean;
    Message: string;
  end;

function BuildSurvivalModel(out Model: TSurvivalModel): Boolean;
function BuildSurvivalChart(const Model: TSurvivalModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildSurvivalReport(const Model: TSurvivalModel): string;
function BuildSurvivalInput(const Model: TSurvivalModel): string;
{ Builds the three cohorts, fits the Kaplan-Meier curves and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function Rand01: Double;
begin
  Result := TMT19937.Random;
  if Result <= 0 then Result := 1.0E-9;
  if Result >= 1 then Result := 0.999999999;
end;

procedure BuildCohort(var Data: TSurvivalData; const N: Integer;
  const Hazard: Double);
var
  I, T: Integer;
begin
  SetLength(Data, N);
  for I := 0 to N - 1 do
    begin
      Data[I].Duration := SV_MAX_MONTH;
      Data[I].Event := False;
      for T := 1 to SV_MAX_MONTH do
        if Rand01 < Hazard then
          begin
            Data[I].Duration := T;
            Data[I].Event := True;
            Break;
          end;
    end;
end;

function BuildSurvivalModel(out Model: TSurvivalModel): Boolean;
var
  I: Integer;
  Monotone: Boolean;
  Temp: Double;
begin
  Model := Default(TSurvivalModel);
  TMT19937.SetSeed(20261201);
  Model.Groups[0].Name := 'Basic';
  Model.Groups[1].Name := 'Pro';
  Model.Groups[2].Name := 'Enterprise';
  BuildCohort(Model.Groups[0].Data, SV_USERS_PER_GROUP, 0.20);
  BuildCohort(Model.Groups[1].Data, SV_USERS_PER_GROUP, 0.10);
  BuildCohort(Model.Groups[2].Data, SV_USERS_PER_GROUP, 0.04);

  Monotone := True;
  for I := 0 to SV_GROUP_COUNT - 1 do
    begin
      KaplanMeier(Model.Groups[I].Data, SV_MAX_MONTH, Model.Groups[I].Curve);
      Model.Groups[I].S3 := SurvivalAt(Model.Groups[I].Curve, 3);
      Model.Groups[I].S6 := SurvivalAt(Model.Groups[I].Curve, 6);
      Model.Groups[I].S12 := SurvivalAt(Model.Groups[I].Curve, 12);
      Model.Groups[I].Median := MedianSurvival(Model.Groups[I].Curve, SV_MAX_MONTH);
    end;

  for I := 1 to High(Model.Groups[0].Curve) do
    if Model.Groups[0].Curve[I].Survival > Model.Groups[0].Curve[I - 1].Survival + 1.0E-12 then
      Monotone := False;

  LogRankTest(Model.Groups[0].Data, Model.Groups[1].Data,
    Model.ChiBasicPro, Model.PBasicPro);
  LogRankTest(Model.Groups[0].Data, Model.Groups[2].Data,
    Model.ChiBasicEnt, Model.PBasicEnt);

  Model.OK := Monotone;
  Result := Model.OK;
end;

function GroupColor(const I: Integer): TRColor;
begin
  if I = 0 then Result := DemoAccentRed
  else if I = 1 then Result := DemoAccentAmber
  else Result := DemoAccentGreen;
end;

function PText(const P: Double): string;
begin
  if P < 0.0001 then Result := '0.0000'
  else Result := FmtNum(P, 4);
end;

function MonthX(const Month: Integer): Double;
begin
  Result := 54 + 500 * Month / SV_MAX_MONTH;
end;

function SurvivalY(const S: Double): Double;
begin
  Result := 390 - 250 * S;
end;

function BuildSurvivalChart(const Model: TSurvivalModel;
  const Width, Height: Integer): TLearnCanvas;
var
  I, J, M, X1, Y1, X2, Y2, BarW, BaseY: Integer;
  S: Double;
  TextY: Double;
  C: TRColor;
  P: TKaplanPoint;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Survival analysis - retention is a curve, not a single churn rate',
    Format('12-month retention: Basic %s  |  Pro %s  |  Enterprise %s',
      [FmtPct(Model.Groups[0].S12, 1), FmtPct(Model.Groups[1].S12, 1),
       FmtPct(Model.Groups[2].S12, 1)]),
    'Kaplan-Meier handles censored users; log-rank asks whether two curves differ beyond noise.',
    DemoAccentGreen);

  Result.FillRect(20, 100, 600, 430, DemoPanel);
  Result.DrawText('KAPLAN-MEIER RETENTION  /  months since signup', 34, 108, 10, DemoText);
  DrawPlotGrid(Result, 54, 140, 500, 250, 5, 5);
  Result.DrawText('100%', 26, 136, 8, DemoMuted);
  Result.DrawText('0%', 30, 382, 8, DemoMuted);
  for M := 0 to 4 do
    begin
      Result.DrawText(IntToStr(M * 3), Round(MonthX(M * 3)) - 4, 398, 8, DemoMuted);
    end;

  for I := 0 to SV_GROUP_COUNT - 1 do
    begin
      C := GroupColor(I);
      X1 := Round(MonthX(0));
      Y1 := Round(SurvivalY(1));
      for J := 0 to High(Model.Groups[I].Curve) do
        begin
          P := Model.Groups[I].Curve[J];
          X2 := Round(MonthX(P.Time));
          Result.LineF(X1, Y1, X2, Y1, C, False);
          Y2 := Round(SurvivalY(P.Survival));
          Result.LineF(X2, Y1, X2, Y2, C, False);
          X1 := X2;
          Y1 := Y2;
        end;
      Result.DrawText(Model.Groups[I].Name, 300 + I * 82, 424, 9, C);
    end;

  Result.FillRect(20, 440, 600, 566, DemoPanel);
  Result.DrawText('RETENTION SNAPSHOTS  /  month 3, 6, 12', 34, 448, 9, DemoText);
  for I := 0 to SV_GROUP_COUNT - 1 do
    begin
      C := GroupColor(I);
      Result.DrawText(Model.Groups[I].Name, 34, 470 + I * 30, 8, DemoText);
      for J := 0 to 2 do
        begin
          if J = 0 then S := Model.Groups[I].S3
          else if J = 1 then S := Model.Groups[I].S6
          else S := Model.Groups[I].S12;
          { The percentage sits on the same baseline as its bar, immediately to
            the right of the bar end.  Columns are 150 px wide so even a 96 px
            bar plus its label never runs into the next month column. }
          BarW := Round(96 * S);
          Result.FillRect(130 + J * 150, 470 + I * 30, 130 + J * 150 + BarW, 480 + I * 30, C);
          Result.DrawText(FmtPct(S, 0), 130 + J * 150 + BarW + 6, 470 + I * 30, 8, DemoMuted);
        end;
    end;

  DrawInfoPanel(Result, 620, 100, 300, 330,
    'A single churn rate hides when people leave. The curve shows the shape; the log-rank test shows whether the gap is real.',
    'SaaS retention, subscription boxes, mobile apps, clinical follow-up, warranty claims.',
    'Kaplan-Meier product limit + log-rank chi-square; censored users stay at risk until they leave the window.',
    'Do not compare 12-month retention on users who all signed up last month. Censoring must be explicit.', DemoAccentGreen);

  Result.FillRect(620, 410, 920, 566, DemoPanel);
  Result.DrawText('LOG-RANK  /  are the curves different?', 636, 418, 9, DemoAccentAmber);
  Result.DrawText(Format('Basic vs Pro  chi2 %.1f  p %s', [Model.ChiBasicPro,
    PText(Model.PBasicPro)]), 636, 438, 9, DemoText);
  Result.DrawText(Format('Basic vs Ent  chi2 %.1f  p %s', [Model.ChiBasicEnt,
    PText(Model.PBasicEnt)]), 636, 456, 9, DemoText);
  Result.DrawText(Format('median months  B %.0f  P %.0f  E %.0f',
    [Model.Groups[0].Median, Model.Groups[1].Median,
     Model.Groups[2].Median]), 636, 478, 8, DemoMuted);
  Result.DrawText('p below 0.05: gap unlikely under equal hazards.', 636, 502, 8, DemoMuted);
  Result.DrawText('It does not measure the size of the gap.', 636, 516, 8, DemoMuted);

  DrawKpiRow(Result, 20, 580, 880, 62,
    ['BASIC M12', 'PRO M12', 'LOG-RANK P', 'USERS'],
    [FmtPct(Model.Groups[0].S12, 1), FmtPct(Model.Groups[1].S12, 1),
     PText(Model.PBasicPro), IntToStr(SV_USERS_PER_GROUP * SV_GROUP_COUNT)],
    ['lowest tier', 'mid tier', 'Basic vs Pro', '120 per cohort'],
    DemoAccentGreen);
  DrawDemoFooter(Result,
    'SurvivalChurn  |  Kaplan-Meier + log-rank, deterministic monthly cohorts.');
end;

function BuildSurvivalReport(const Model: TSurvivalModel): string;
var
  I: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('SURVIVAL / CHURN REPORT');
    Lines.Add('-----------------------');
    Lines.Add(Format('users=%d groups=%d max_month=%d',
      [SV_USERS_PER_GROUP * SV_GROUP_COUNT, SV_GROUP_COUNT, SV_MAX_MONTH]));
    for I := 0 to SV_GROUP_COUNT - 1 do
      Lines.Add(Format('%s|S3=%.4f S6=%.4f S12=%.4f median=%.1f',
        [Model.Groups[I].Name, Model.Groups[I].S3, Model.Groups[I].S6,
         Model.Groups[I].S12, Model.Groups[I].Median]));
    Lines.Add(Format('logrank_basic_pro chi2=%.4f p=%.6f',
      [Model.ChiBasicPro, Model.PBasicPro]));
    Lines.Add(Format('logrank_basic_ent chi2=%.4f p=%.6f',
      [Model.ChiBasicEnt, Model.PBasicEnt]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildSurvivalInput(const Model: TSurvivalModel): string;
begin
  Result := Format('users=%d per_group max_month=%d',
    [SV_USERS_PER_GROUP, SV_MAX_MONTH]);
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TSurvivalModel;
begin
  Result := nil;
  if not BuildSurvivalModel(Model) then
      Exit;
  Result := BuildSurvivalChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Model: TSurvivalModel;
  Lines: TStringList;
  Pass: Boolean;
  I, J: Integer;
begin
  Pass := True;
  Lines := TStringList.Create;
  try
    BuildSurvivalModel(Model);
    Lines.Add('SURVIVAL CHURN SELFTEST');
    Lines.Add('-----------------------');
    for I := 0 to SV_GROUP_COUNT - 1 do
      Lines.Add(Format('%s users=%d S3=%.4f S6=%.4f S12=%.4f median=%.1f',
        [Model.Groups[I].Name, Length(Model.Groups[I].Data),
         Model.Groups[I].S3, Model.Groups[I].S6, Model.Groups[I].S12,
         Model.Groups[I].Median]));
    Lines.Add(Format('logrank_basic_pro chi2=%.4f p=%.6f',
      [Model.ChiBasicPro, Model.PBasicPro]));
    Lines.Add(Format('logrank_basic_ent chi2=%.4f p=%.6f',
      [Model.ChiBasicEnt, Model.PBasicEnt]));

    for I := 0 to SV_GROUP_COUNT - 1 do
      if Length(Model.Groups[I].Data) <> SV_USERS_PER_GROUP then Pass := False;
    if Model.Groups[0].S12 >= Model.Groups[1].S12 then Pass := False;
    if Model.Groups[1].S12 >= Model.Groups[2].S12 then Pass := False;
    if Model.Groups[0].S12 > 0.15 then Pass := False;
    if Model.Groups[2].S12 < 0.45 then Pass := False;
    if Model.PBasicPro > 0.001 then Pass := False;
    if Model.Groups[0].Median > 6 then Pass := False;
    for I := 0 to SV_GROUP_COUNT - 1 do
      for J := 1 to High(Model.Groups[I].Curve) do
        if Model.Groups[I].Curve[J].Survival >
           Model.Groups[I].Curve[J - 1].Survival + 1.0E-12 then Pass := False;

    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

