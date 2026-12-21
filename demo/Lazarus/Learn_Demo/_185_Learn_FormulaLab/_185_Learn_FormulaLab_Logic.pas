unit _185_Learn_FormulaLab_Logic;

{$MODE DELPHI}{$H+}

{ Visual formula-fitting demo built on top of Z.Learn.Formula.

  The logic layer is deliberately independent from the FMX form:
    * deterministic sample series
    * text -> series parsing
    * full fit and holdout validation
    * 940x680 chart used by both the form and --selftest }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.Formula, Z.MemoryRaster;

const
  FORMULA_SAMPLE_COUNT = 24;
  FORMULA_CHART_WIDTH = 940;
  FORMULA_CHART_HEIGHT = 680;

type
  TFormulaValidation = record
    OK: Boolean;
    Message: string;
    TrainCount: Integer;
    TestCount: Integer;
    R2: Double;
    MAE: Double;
    RMSE: Double;
    MaxError: Double;
    Formula: string;
  end;

function GenerateSampleSeries(const N: Integer; out X, Y: TLVec;
  out Text: string): Boolean;
function FitSeriesText(const Text: string; const Model: TFormulaModel;
  const Degree: Integer; const Solver: TFormulaSolver;
  out X, Y: TLVec; out Fit: TFormulaFit; out ErrorMessage: string): Boolean;
function ValidateFormulaHoldout(const X, Y: TLVec; const Options: TFormulaOptions;
  const HoldoutCount: Integer; out TrainFit: TFormulaFit;
  out Validation: TFormulaValidation): Boolean;
function BuildFormulaChart(const X, Y: TLVec; const Fit: TFormulaFit;
  const Width, Height: Integer): TLearnCanvas;
{ Samples the series, fits the cubic and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function NumText(const V: Double; const Digits: Integer = 6): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 1) or (D > 12) then
      D := 6;
  Result := FormatFloat('0.' + StringOfChar('#', D), V);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function GenerateSampleSeries(const N: Integer; out X, Y: TLVec;
  out Text: string): Boolean;
var
  I: Integer;
  Lines: TStringList;
begin
  Result := False;
  SetLength(X, 0);
  SetLength(Y, 0);
  Text := '';
  if N < 4 then
      Exit;

  TMT19937.SetSeed(20261124);
  SetLength(X, N);
  SetLength(Y, N);
  for I := 0 to N - 1 do
    begin
      X[I] := I + 1;
      { A cubic trend plus small Gaussian noise.  The signal is intentionally
        not a pure polynomial, so R2 is meaningful rather than a tautology. }
      Y[I] := 17.0 + 4.0 * X[I] - 0.30 * Sqr(X[I]) +
        0.008 * X[I] * X[I] * X[I] + 0.55 * GaussNoise;
    end;

  Lines := TStringList.Create;
  try
    Lines.Add('x,y');
    for I := 0 to N - 1 do
        Lines.Add(IntToStr(Round(X[I])) + ', ' + NumText(Y[I], 4));
    Text := Lines.Text;
  finally
    Lines.Free;
  end;
  Result := True;
end;

function FitSeriesText(const Text: string; const Model: TFormulaModel;
  const Degree: Integer; const Solver: TFormulaSolver;
  out X, Y: TLVec; out Fit: TFormulaFit; out ErrorMessage: string): Boolean;
var
  Options: TFormulaOptions;
  ParseError: string;
begin
  Result := False;
  Fit := Default(TFormulaFit);
  ErrorMessage := '';
  if not ParseXYSeries(Text, X, Y, ParseError) then
    begin
      ErrorMessage := ParseError;
      Exit;
    end;

  Options := DefaultFormulaOptions;
  Options.Model := Model;
  Options.PolynomialDegree := Degree;
  Options.Solver := Solver;
  Fit := FitFormula(X, Y, Options);
  if not Fit.OK then
    begin
      ErrorMessage := Fit.Message;
      Exit;
    end;
  Result := True;
end;

function CopySeries(const Source: TLVec; const Start, Count: Integer): TLVec;
var
  I: Integer;
begin
  SetLength(Result, Count);
  for I := 0 to Count - 1 do
      Result[I] := Source[Start + I];
end;

function ValidateFormulaHoldout(const X, Y: TLVec; const Options: TFormulaOptions;
  const HoldoutCount: Integer; out TrainFit: TFormulaFit;
  out Validation: TFormulaValidation): Boolean;
var
  TrainX, TrainY, TestX, TestY: TLVec;
  Metrics: TFormulaMetrics;
  TestCount: Integer;
begin
  Result := False;
  TrainFit := Default(TFormulaFit);
  Validation := Default(TFormulaValidation);
  if Length(X) <> Length(Y) then
    begin
      Validation.Message := 'x/y length mismatch';
      Exit;
    end;
  if Length(X) < 4 then
    begin
      Validation.Message := 'need at least four points';
      Exit;
    end;
  TestCount := HoldoutCount;
  if TestCount < 1 then
      TestCount := 1;
  if TestCount > Length(X) - 2 then
      TestCount := Length(X) - 2;
  if TestCount < 1 then
    begin
      Validation.Message := 'holdout leaves too few training points';
      Exit;
    end;

  TrainX := CopySeries(X, 0, Length(X) - TestCount);
  TrainY := CopySeries(Y, 0, Length(X) - TestCount);
  TestX := CopySeries(X, Length(X) - TestCount, TestCount);
  TestY := CopySeries(Y, Length(X) - TestCount, TestCount);

  TrainFit := FitFormula(TrainX, TrainY, Options);
  if not TrainFit.OK then
    begin
      Validation.Message := TrainFit.Message;
      Exit;
    end;

  Metrics := EvaluateFormulaSet(TrainFit, TestX, TestY);
  if not Metrics.OK then
    begin
      Validation.Message := Metrics.Message;
      Exit;
    end;

  Validation.OK := True;
  Validation.Message := 'ok';
  Validation.TrainCount := Length(TrainX);
  Validation.TestCount := TestCount;
  Validation.R2 := Metrics.R2;
  Validation.MAE := Metrics.MAE;
  Validation.RMSE := Metrics.RMSE;
  Validation.MaxError := Metrics.MaxError;
  Validation.Formula := TrainFit.Formula;
  Result := True;
end;

procedure DrawWrappedText(const R: TLearnCanvas; const Text: string; const X: Double;
  var Y: Double; const Size, MaxChars: Integer; const Color: TRColor);
var
  S, Line: string;
  Cut, I, P: Integer;
begin
  S := Text;
  while (S <> '') and (Y < R.height - 6) do
    begin
      if Length(S) <= MaxChars then
        begin
          Line := S;
          S := '';
        end
      else
        begin
          Cut := MaxChars;
          P := 0;
          for I := Cut downto Max(Cut div 2, 2) do
            if CharInSet(S[I], [' ', '+', '-']) then
              begin
                P := I;
                Break;
              end;
          if P > 0 then
              Cut := P;
          Line := Copy(S, 1, Cut);
          S := Trim(Copy(S, Cut + 1, Length(S)));
        end;
      R.DrawText(Trim(Line), X, Y, Size, Color);
      Y := Y + Size + 3;
    end;
end;

function BuildFormulaChart(const X, Y: TLVec; const Fit: TFormulaFit;
  const Width, Height: Integer): TLearnCanvas;
const
  PlotX = 64;
  PlotY = 132;
  PlotW = 520;
  PlotH = 270;
  ResX = 64;
  ResY = 458;
  ResW = 520;
  ResH = 72;
  RightX = 620;
  RightY = 88;
  RightW = 300;
  RightH = 500;
var
  I, Steps: Integer;
  MinX, MaxX, MinY, MaxY, YPad, PX, PY, XV, YV: Double;
  ResScale: Double;
  PredValid, PrevValid: Boolean;
  PrevX, PrevY: Double;
  SummaryLine: string;
  Col: TRColor;
  TextY: Double;
  Metrics: TFormulaMetrics;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));
  Result.DrawText('Formula lab: series -> equation', 20, 14, 20,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(
    'Paste X,Y pairs -> least squares -> readable formula + Excel-ready cell formula.',
    20, 44, 12, RasterColor(130, 145, 170, 255));

  if (Length(X) < 2) or (Length(Y) <> Length(X)) then
    begin
      Result.DrawText('Please provide at least two X,Y pairs.', 20, 90, 14,
        RasterColor(255, 120, 120, 255));
      Exit;
    end;
  if not Fit.OK then
    begin
      Result.DrawText('Fit failed: ' + Fit.Message, 20, 90, 14,
        RasterColor(255, 120, 120, 255));
      Exit;
    end;

  SummaryLine := Format('points=%d   model=%s   degree=%d   solver=%s',
    [Length(X), ModelName(Fit.Model), Fit.Degree, SolverName(Fit.SolverUsed)]);
  Result.DrawText(SummaryLine, 20, 66, 12, RasterColor(180, 190, 210, 255));

  MinX := X[0];
  MaxX := X[0];
  MinY := Y[0];
  MaxY := Y[0];
  for I := 0 to High(X) do
    begin
      if X[I] < MinX then MinX := X[I];
      if X[I] > MaxX then MaxX := X[I];
      if Y[I] < MinY then MinY := Y[I];
      if Y[I] > MaxY then MaxY := Y[I];
    end;
  for I := 0 to High(Fit.Predictions) do
    begin
      if Fit.Predictions[I] < MinY then MinY := Fit.Predictions[I];
      if Fit.Predictions[I] > MaxY then MaxY := Fit.Predictions[I];
    end;
  if MaxX - MinX < 1.0E-9 then
    begin
      MinX := MinX - 1.0;
      MaxX := MaxX + 1.0;
    end;
  YPad := (MaxY - MinY) * 0.12;
  if YPad < 1.0 then YPad := 1.0;
  MinY := MinY - YPad;
  MaxY := MaxY + YPad;

  { Left: measured points and the fitted curve share one y-range. }
  Result.FillRect(20, 88, 600, 558, RasterColor(20, 26, 38, 255));
  Result.FillRect(PlotX, PlotY, PlotX + PlotW, PlotY + PlotH,
    RasterColor(25, 32, 45, 255));
  for I := 0 to 4 do
    begin
      PX := PlotX + PlotW * I / 4.0;
      PY := PlotY + PlotH * I / 4.0;
      Result.LineF(PX, PlotY, PX, PlotY + PlotH,
        RasterColor(48, 58, 76, 255), False);
      Result.LineF(PlotX, PY, PlotX + PlotW, PY,
        RasterColor(48, 58, 76, 255), False);
    end;
  Result.LineF(PlotX, PlotY + PlotH, PlotX + PlotW, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);
  Result.LineF(PlotX, PlotY, PlotX, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);

  for I := 0 to High(X) do
    begin
      PX := PlotX + (X[I] - MinX) / (MaxX - MinX) * PlotW;
      PY := PlotY + PlotH - (Y[I] - MinY) / (MaxY - MinY) * PlotH;
      Result.FillRect(Round(PX - 2), Round(PY - 2), Round(PX + 3),
        Round(PY + 3), RasterColor(110, 185, 255, 255));
    end;

  Steps := 240;
  PrevValid := False;
  PrevX := 0.0;
  PrevY := 0.0;
  for I := 0 to Steps do
    begin
      XV := MinX + (MaxX - MinX) * I / Steps;
      PredValid := TryEvaluateFormula(Fit, XV, YV);
      if PredValid then
        begin
          PX := PlotX + (XV - MinX) / (MaxX - MinX) * PlotW;
          PY := PlotY + PlotH - (YV - MinY) / (MaxY - MinY) * PlotH;
          if PrevValid then
              Result.LineF(PrevX, PrevY, PX, PY,
                RasterColor(255, 160, 80, 255), False);
          PrevX := PX;
          PrevY := PY;
        end;
      PrevValid := PredValid;
    end;

  Result.DrawText('Series and fitted curve', PlotX, 98, 14,
    RasterColor(210, 220, 235, 255));
  Result.DrawText('x', PlotX + PlotW div 2 - 4, PlotY + PlotH + 8, 12,
    RasterColor(160, 170, 190, 255));
  Result.DrawText(NumText(MaxX, 3), PlotX + PlotW - 28, PlotY + PlotH + 8, 10,
    RasterColor(150, 165, 190, 255));
  Result.DrawText(NumText(MinX, 3), PlotX, PlotY + PlotH + 8, 10,
    RasterColor(150, 165, 190, 255));
  Result.DrawText(NumText(MaxY, 3), 40, PlotY - 7, 10,
    RasterColor(150, 165, 190, 255));
  Result.DrawText(NumText(MinY, 3), 40, PlotY + PlotH - 8, 10,
    RasterColor(150, 165, 190, 255));

  Result.FillRect(PlotX + 278, 116, PlotX + 290, 126,
    RasterColor(110, 185, 255, 255));
  Result.DrawText('actual', PlotX + 296, 114, 11,
    RasterColor(190, 205, 225, 255));
  Result.FillRect(PlotX + 360, 116, PlotX + 372, 126,
    RasterColor(255, 160, 80, 255));
  Result.DrawText('fitted', PlotX + 378, 114, 11,
    RasterColor(190, 205, 225, 255));

  { Residual strip: positive residuals are above the zero line. }
  Result.FillRect(20, 416, 600, 558, RasterColor(20, 26, 38, 255));
  Result.DrawText('Residuals (prediction - actual)', ResX, 428, 12,
    RasterColor(180, 190, 210, 255));
  Result.LineF(ResX, ResY + ResH / 2, ResX + ResW, ResY + ResH / 2,
    RasterColor(150, 165, 190, 255), False);
  ResScale := 1.0E-9;
  for I := 0 to High(Fit.Residuals) do
    begin
      if Abs(Fit.Residuals[I]) > ResScale then
          ResScale := Abs(Fit.Residuals[I]);
    end;
  for I := 0 to High(Fit.Residuals) do
    begin
      PX := ResX + (X[I] - MinX) / (MaxX - MinX) * ResW;
      PY := ResY + ResH / 2 - Fit.Residuals[I] / ResScale * (ResH / 2 - 5.0);
      Col := RasterColor(120, 200, 170, 255);
      if Fit.Residuals[I] < 0 then
          Col := RasterColor(255, 120, 140, 255);
      Result.FillRect(Round(PX - 2), Round(PY - 2), Round(PX + 2),
        Round(PY + 2), Col);
    end;

  { Right panel: formula, Excel cell formula, and fit quality. }
  Result.FillRect(RightX, RightY, RightX + RightW, RightY + RightH,
    RasterColor(20, 26, 38, 255));
  Result.DrawText('Generated formula', RightX + 16, 108, 16,
    RasterColor(210, 220, 235, 255));
  TextY := 134;
  DrawWrappedText(Result, Fit.Formula, RightX + 16, TextY, 9, 38,
    RasterColor(235, 240, 250, 255));
  TextY := Max(TextY + 6, 190);
  Result.DrawText('Excel (paste into B2)', RightX + 16, TextY, 11,
    RasterColor(180, 190, 210, 255));
  TextY := TextY + 18;
  DrawWrappedText(Result, Fit.ExcelFormula, RightX + 16, TextY, 8, 44,
    RasterColor(120, 200, 230, 255));
  TextY := Max(TextY + 8, 262);

  Result.DrawText('Fit quality', RightX + 16, TextY, 16,
    RasterColor(210, 220, 235, 255));
  TextY := TextY + 26;
  Result.DrawText(Format('R2    = %.4f', [Fit.R2]), RightX + 16, TextY, 12,
    RasterColor(235, 240, 250, 255));
  TextY := TextY + 20;
  Result.DrawText(Format('Adj R2= %.4f', [Fit.AdjustedR2]), RightX + 16, TextY, 12,
    RasterColor(235, 240, 250, 255));
  TextY := TextY + 20;
  Result.DrawText(Format('MAE   = %.4f', [Fit.MAE]), RightX + 16, TextY, 12,
    RasterColor(235, 240, 250, 255));
  TextY := TextY + 20;
  Result.DrawText(Format('RMSE  = %.4f', [Fit.RMSE]), RightX + 16, TextY, 12,
    RasterColor(235, 240, 250, 255));
  TextY := TextY + 20;
  Result.DrawText(Format('max   = %.4f', [Fit.MaxError]), RightX + 16, TextY, 12,
    RasterColor(180, 190, 210, 255));
  TextY := TextY + 20;
  Result.DrawText(Format('bias  = %.4f', [Fit.MeanError]), RightX + 16, TextY, 12,
    RasterColor(180, 190, 210, 255));
  TextY := TextY + 20;
  Result.DrawText(Format('n     = %d', [Fit.Count]), RightX + 16, TextY, 12,
    RasterColor(180, 190, 210, 255));

  Metrics := EvaluateFormulaSet(Fit, X, Y);
  if Metrics.OK and (Metrics.R2 < 0.0) then
      Result.DrawText('Warning: fit is worse than a mean baseline.', RightX + 16,
        RightY + RightH - 24, 10, RasterColor(255, 160, 100, 255));

  Result.DrawText(
    'Formula is fitted on all points. Use Validate to fit the first 80% and score the held-out 20%.',
    20, 594, 11, RasterColor(130, 145, 170, 255));
  Result.DrawText(
    'Polynomials use centered/scaled x internally, then expand coefficients back to the displayed power basis.',
    20, 616, 11, RasterColor(130, 145, 170, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  X, Y, NormalX, NormalY: TLVec;
  Text, ParseError: string;
  Fit: TFormulaFit;
begin
  Result := nil;
  if not GenerateSampleSeries(FORMULA_SAMPLE_COUNT, X, Y, Text) then
      Exit;
  if not FitSeriesText(Text, fmPolynomial, 3, fsStable, NormalX, NormalY,
    Fit, ParseError) then
      Exit;
  Result := BuildFormulaChart(X, Y, Fit, Width, Height);
end;

function RunSelfTest: string;
var
  X, Y, NormalX, NormalY: TLVec;
  Text, ParseError: string;
  Fit, NormalFit: TFormulaFit;
  TrainFit: TFormulaFit;
  Validation: TFormulaValidation;
  Options: TFormulaOptions;
  Lines: TStringList;
  OK, NormalOK, Pass: Boolean;
begin
  OK := GenerateSampleSeries(FORMULA_SAMPLE_COUNT, X, Y, Text);
  if OK then
      OK := FitSeriesText(Text, fmPolynomial, 3, fsStable, NormalX, NormalY,
        Fit, ParseError);
  if OK then
    begin
      Options := DefaultFormulaOptions;
      Options.Model := fmPolynomial;
      Options.PolynomialDegree := 3;
      Options.Solver := fsNormalEquation;
      NormalFit := FitFormula(X, Y, Options);
      NormalOK := NormalFit.OK and (NormalFit.R2 >= 0.95) and
        (NormalFit.Count = Length(X)) and
        (Length(NormalFit.Predictions) = Length(X));

      Options := DefaultFormulaOptions;
      Options.Model := fmPolynomial;
      Options.PolynomialDegree := 3;
      Options.Solver := fsStable;
      OK := ValidateFormulaHoldout(X, Y, Options, 5, TrainFit, Validation);
    end
  else
      NormalOK := False;

  if not OK then
      Validation := Default(TFormulaValidation);

  Pass := OK and NormalOK and Validation.OK and (Fit.R2 >= 0.95) and
    (Validation.R2 >= 0.80) and (Length(Fit.Coefficients) = 4) and
    (Fit.Count = FORMULA_SAMPLE_COUNT) and
    (Length(Fit.Predictions) = FORMULA_SAMPLE_COUNT) and
    (Length(Fit.Residuals) = FORMULA_SAMPLE_COUNT);

  Lines := TStringList.Create;
  try
    Lines.Add('FORMULA_LAB_SELFTEST');
    Lines.Add(Format('points=%d', [Length(X)]));
    Lines.Add(Format('model=%s', [ModelName(fmPolynomial)]));
    Lines.Add('degree=3');
    Lines.Add(Format('solver=%s', [SolverName(Fit.SolverUsed)]));
    Lines.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    Lines.Add(Format('normal_solver_ok=%s', [BoolToStr(NormalOK, True)]));
    if OK then
      begin
        Lines.Add(Format('r2=%.4f', [Fit.R2]));
        Lines.Add(Format('adjusted_r2=%.4f', [Fit.AdjustedR2]));
        Lines.Add(Format('mae=%.4f', [Fit.MAE]));
        Lines.Add(Format('rmse=%.4f', [Fit.RMSE]));
        Lines.Add(Format('max_error=%.4f', [Fit.MaxError]));
        Lines.Add(Format('formula=%s', [Fit.Formula]));
        Lines.Add(Format('excel=%s', [Fit.ExcelFormula]));
        Lines.Add(Format('pred_first=%.6f', [Fit.Predictions[0]]));
        Lines.Add(Format('pred_last=%.6f', [Fit.Predictions[High(Fit.Predictions)]]));
        Lines.Add(Format('eval_first=%.6f', [EvaluateFormula(Fit, X[0])]));
        Lines.Add(Format('eval_last=%.6f', [EvaluateFormula(Fit, X[High(X)])]));
        Lines.Add(Format('holdout_train=%d', [Validation.TrainCount]));
        Lines.Add(Format('holdout_test=%d', [Validation.TestCount]));
        Lines.Add(Format('holdout_r2=%.4f', [Validation.R2]));
        Lines.Add(Format('holdout_mae=%.4f', [Validation.MAE]));
      end;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

