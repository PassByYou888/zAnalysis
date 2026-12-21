unit Z.Learn.Formula;

{ Symbolic formula generation on top of the Learn linear least-squares core.

  The engine already exposes LSFitLinear and PolynomialFit, but those return
  coefficients or a barycentric interpolant, not a human-readable equation.
  This unit adds the missing presentation layer:

    series -> basis matrix -> least-squares solver -> coefficients
           -> readable formula -> fit metrics -> evaluator

  Supported models:
    * linear
    * polynomial (degree 1..12, optional zero intercept)
    * logarithmic
    * exponential
    * power
    * reciprocal

  Two linear algebra paths are exposed through TFormulaSolver:
    * fsStable        - Z.Learn LSFitLinear (QR with SVD fallback)
    * fsNormalEquation - explicit normal equations + pivoted Gauss elimination

  Polynomial fitting is performed in a centered/scaled variable for numerical
  stability.  The public formula is expanded back to the original x variable;
  evaluation keeps the stable centered coefficients internally. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn;

type
  TFormulaModel = (fmLinear, fmPolynomial, fmLogarithmic, fmExponential,
    fmPower, fmReciprocal);

  TFormulaSolver = (fsAuto, fsStable, fsNormalEquation);

  TFormulaOptions = record
    Model: TFormulaModel;
    PolynomialDegree: Integer;
    ForceThroughOrigin: Boolean;
    Solver: TFormulaSolver;
    RidgeLambda: Double;
    CoefficientDigits: Integer;
  end;

  TFormulaCoefficient = record
    Name: string;
    Value: Double;
  end;

  TFormulaMetrics = record
    OK: Boolean;
    Message: string;
    Count: Integer;
    R2: Double;
    AdjustedR2: Double;
    MAE: Double;
    RMSE: Double;
    MaxError: Double;
    MeanError: Double;
  end;

  TFormulaFit = record
    OK: Boolean;
    Message: string;
    Model: TFormulaModel;
    Degree: Integer;
    SolverRequested: TFormulaSolver;
    SolverUsed: TFormulaSolver;
    Formula: string;
    ExcelFormula: string;
    Coefficients: array of TFormulaCoefficient;
    EvalCoefficients: TLVec;
    BasisCenter: Double;
    BasisScale: Double;
    ParameterCount: Integer;
    PredictorCount: Integer;
    CoefficientDigits: Integer;
    Count: Integer;
    R2: Double;
    AdjustedR2: Double;
    MAE: Double;
    RMSE: Double;
    MaxError: Double;
    MeanError: Double;
    XMin: Double;
    XMax: Double;
    YMin: Double;
    YMax: Double;
    TaskRCond: Double;
    Predictions: TLVec;
    Residuals: TLVec;
  end;

function DefaultFormulaOptions: TFormulaOptions;
function ModelName(const Model: TFormulaModel): string;
function SolverName(const Solver: TFormulaSolver): string;

{ Fit a formula.  The overload with Model/Degree uses default options except
  for the two supplied fields. }
function FitFormula(const X, Y: TLVec; const Options: TFormulaOptions): TFormulaFit; overload;
function FitFormula(const X, Y: TLVec; const Model: TFormulaModel;
  const Degree: Integer = 3): TFormulaFit; overload;

{ Evaluate one x value.  TryEvaluateFormula returns False for a domain error
  (for example log(x) with x <= 0). }
function TryEvaluateFormula(const Fit: TFormulaFit; const X: Double;
  out Y: Double): Boolean;
function EvaluateFormula(const Fit: TFormulaFit; const X: Double): Double;

{ Score an arbitrary (x,y) set with a previously fitted formula.  This is the
  building block for train/test holdout validation in the demos. }
function EvaluateFormulaSet(const Fit: TFormulaFit; const X, Y: TLVec): TFormulaMetrics;

{ Generate the readable formula and the Excel-ready cell formula. }
function BuildFormulaText(const Fit: TFormulaFit; const VariableName: string;
  const ExcelSyntax: Boolean): string; overload;
function BuildFormulaText(const Fit: TFormulaFit): string; overload;
function BuildExcelFormula(const Fit: TFormulaFit; const XCell: string = 'A2'): string;

{ Parse a pasted two-column series.  Accepted separators are comma, semicolon
  and whitespace.  A single numeric column is accepted as y with x=1..N.
  A leading non-numeric header line is skipped. }
function ParseXYSeries(const Text: string; out X, Y: TLVec;
  out ErrorMessage: string): Boolean;

implementation

const
  FORMULA_EPS = 1.0E-12;
  FORMULA_MAX_DEGREE = 12;

function IsFiniteValue(const V: Double): Boolean;
begin
  Result := (not IsNan(V)) and (not IsInfinite(V));
end;

function DefaultFormulaOptions: TFormulaOptions;
begin
  Result := Default(TFormulaOptions);
  Result.Model := fmPolynomial;
  Result.PolynomialDegree := 3;
  Result.ForceThroughOrigin := False;
  Result.Solver := fsAuto;
  Result.RidgeLambda := 0.0;
  Result.CoefficientDigits := 6;
end;

function ModelName(const Model: TFormulaModel): string;
begin
  case Model of
    fmLinear: Result := 'Linear';
    fmPolynomial: Result := 'Polynomial';
    fmLogarithmic: Result := 'Logarithmic';
    fmExponential: Result := 'Exponential';
    fmPower: Result := 'Power';
    fmReciprocal: Result := 'Reciprocal';
  else
    Result := 'Unknown';
  end;
end;

function SolverName(const Solver: TFormulaSolver): string;
begin
  case Solver of
    fsAuto: Result := 'Auto';
    fsStable: Result := 'Stable (QR/SVD)';
    fsNormalEquation: Result := 'Normal equations (matrix)';
  else
    Result := 'Unknown';
  end;
end;

{ Format a coefficient with a dot decimal separator.  Delphi's FormatFloat
  follows the process locale, so the comma-to-dot replacement is deliberate:
  formulas are copied into Excel, which expects a dot. }
function FormatCoefficientValue(const V: Double; const Digits: Integer): string;
var
  D: Integer;
  S, Fmt: string;
begin
  D := Digits;
  if (D < 1) or (D > 12) then
      D := 6;
  if Abs(V) < FORMULA_EPS then
      Result := '0'
  else
    begin
      if (Abs(V) < 1.0E-5) or (Abs(V) >= 1.0E8) then
          S := Format('%.' + IntToStr(D) + 'e', [V])
      else
        begin
          Fmt := '0.' + StringOfChar('#', D);
          S := FormatFloat(Fmt, V);
        end;
      S := StringReplace(S, ',', '.', [rfReplaceAll]);
      S := StringReplace(S, 'e', 'E', [rfReplaceAll]);
      Result := S;
    end;
end;

{ Signed variant used inside EXP(...) and x^(...).  FormatCoefficientValue
  returns the magnitude, which is correct for a top-level term because
  AppendFormulaTerm writes the sign separately; an exponent needs its own
  minus sign. }
function FormatSignedValue(const V: Double; const Digits: Integer): string;
begin
  if V < 0.0 then
      Result := '-' + FormatCoefficientValue(Abs(V), Digits)
  else
      Result := FormatCoefficientValue(V, Digits);
end;

{ Append one signed term to a formula body.  The caller supplies a positive
  absolute coefficient; this routine decides whether the sign needs a ' + '
  or ' - ' connector. }
procedure AppendFormulaTerm(var Body: string; const Coeff: Double;
  const TermText: string; var First: Boolean; const Digits: Integer);
var
  A: Double;
  CText: string;
begin
  A := Abs(Coeff);
  if A < FORMULA_EPS then
      Exit;

  if First then
    begin
      if Coeff < 0 then
          Body := Body + '-';
    end
  else
    begin
      if Coeff < 0 then
          Body := Body + ' - '
      else
          Body := Body + ' + ';
    end;

  if TermText = '' then
      CText := FormatCoefficientValue(A, Digits)
  else if TermText[1] = '/' then
      CText := FormatCoefficientValue(A, Digits)
  else if Abs(A - 1.0) < FORMULA_EPS then
      CText := ''
  else
      CText := FormatCoefficientValue(A, Digits) + '*';

  Body := Body + CText + TermText;
  First := False;
end;

function BinomialCoefficient(const N, K: Integer): Double;
var
  I: Integer;
begin
  Result := 1.0;
  for I := 1 to K do
      Result := Result * (N - K + I) / I;
end;

{ Convert centered polynomial coefficients c[j] (basis t=(x-center)/scale)
  into ordinary power-basis coefficients a[k] for x^k.  Expanding is exact:
    c[j] * ((x-center)/scale)^j
      = c[j]/scale^j * sum_k C(j,k) * x^k * (-center)^(j-k). }
procedure ExpandPolynomialCoefficients(const C: TLVec; const Center, Scale: Double;
  const Degree: Integer; var A: TLVec);
var
  J, K: Integer;
  Factor: Double;
begin
  SetLength(A, Degree + 1);
  for K := 0 to Degree do
      A[K] := 0.0;
  for J := 0 to Degree do
    begin
      if Abs(C[J]) < FORMULA_EPS then
          Continue;
      Factor := C[J] / Power(Scale, J);
      for K := 0 to J do
          A[K] := A[K] + Factor * BinomialCoefficient(J, K) *
            Power(-Center, J - K);
    end;
end;

{ Stable least-squares path.  LSFitLinear uses QR reduction and an SVD-based
  solver when the reduced system is ill-conditioned. }
function SolveStable(const F: TLMatrix; const Y: TLVec; const N, M: Integer;
  out C: TLVec; out RCond: Double; out Message_: string): Boolean;
var
  Info: TLInt;
  Rep: TLSFitReport;
begin
  Result := False;
  SetLength(C, 0);
  RCond := 0.0;
  if (N < 1) or (M < 1) then
    begin
      Message_ := 'invalid basis dimensions';
      Exit;
    end;

  LSFitLinear(Y, F, N, M, Info, C, Rep);
  if (Info <> 1) or (Length(C) <> M) then
    begin
      Message_ := Format('LSFitLinear failed (Info=%d)', [Info]);
      Exit;
    end;

  RCond := Rep.TaskRCond;
  Message_ := 'ok';
  Result := True;
end;

{ Explicit matrix method: build A^T A and A^T y, then solve with partial
  pivoting.  This is intentionally kept as a separate path so users can see
  the difference between the stable QR/SVD solver and normal equations. }
function SolveNormalEquations(const F: TLMatrix; const Y: TLVec;
  const N, M: Integer; const RidgeLambda: Double; out C: TLVec;
  out Message_: string): Boolean;

  function SolveDense(var A: TLMatrix; var B: TLVec): Boolean;
  var
    I, J, K, Pivot: Integer;
    MaxAbs, Tmp, Factor, Sum: Double;
    TmpRow: TLVec;
  begin
    Result := False;
    for K := 0 to M - 1 do
      begin
        Pivot := K;
        MaxAbs := Abs(A[K, K]);
        for I := K + 1 to M - 1 do
          if Abs(A[I, K]) > MaxAbs then
            begin
              MaxAbs := Abs(A[I, K]);
              Pivot := I;
            end;
        if MaxAbs < 1.0E-14 then
          begin
            Message_ := 'normal equations are singular (try fsStable or add ridge)';
            Exit;
          end;

        if Pivot <> K then
          begin
            SetLength(TmpRow, M);
            for J := 0 to M - 1 do
                TmpRow[J] := A[K, J];
            for J := 0 to M - 1 do
                A[K, J] := A[Pivot, J];
            for J := 0 to M - 1 do
                A[Pivot, J] := TmpRow[J];
            Tmp := B[K];
            B[K] := B[Pivot];
            B[Pivot] := Tmp;
          end;

        for I := K + 1 to M - 1 do
          begin
            Factor := A[I, K] / A[K, K];
            for J := K to M - 1 do
                A[I, J] := A[I, J] - Factor * A[K, J];
            B[I] := B[I] - Factor * B[K];
          end;
      end;

    SetLength(C, M);
    for I := M - 1 downto 0 do
      begin
        Sum := B[I];
        for J := I + 1 to M - 1 do
            Sum := Sum - A[I, J] * C[J];
        C[I] := Sum / A[I, I];
      end;
    Result := True;
  end;

var
  AtA: TLMatrix;
  AtB: TLVec;
  I, J, K: Integer;
  Sum: Double;
begin
  Result := False;
  SetLength(C, 0);
  if (N < 1) or (M < 1) then
    begin
      Message_ := 'invalid basis dimensions';
      Exit;
    end;
  if N < M then
    begin
      Message_ := 'normal equations need N >= number of basis functions';
      Exit;
    end;

  SetLength(AtA, M, M);
  SetLength(AtB, M);
  for I := 0 to M - 1 do
    begin
      AtB[I] := 0.0;
      for J := 0 to M - 1 do
          AtA[I, J] := 0.0;
    end;

  for I := 0 to M - 1 do
    begin
      for J := I to M - 1 do
        begin
          Sum := 0.0;
          for K := 0 to N - 1 do
              Sum := Sum + F[K, I] * F[K, J];
          AtA[I, J] := Sum;
          AtA[J, I] := Sum;
        end;
    end;
  for I := 0 to M - 1 do
    begin
      Sum := 0.0;
      for K := 0 to N - 1 do
          Sum := Sum + F[K, I] * Y[K];
      AtB[I] := Sum;
    end;

  if RidgeLambda > 0.0 then
      for I := 0 to M - 1 do
          AtA[I, I] := AtA[I, I] + RidgeLambda;

  Result := SolveDense(AtA, AtB);
  if Result then
      Message_ := 'ok';
end;

function SolveBasis(const F: TLMatrix; const Y: TLVec; const N, M: Integer;
  const Options: TFormulaOptions; out C: TLVec; out RCond: Double;
  out Used: TFormulaSolver; out Message_: string): Boolean;
begin
  Used := Options.Solver;
  if Used = fsAuto then
      Used := fsStable;

  if (Options.RidgeLambda > 0.0) and (Used = fsStable) then
    begin
      Result := False;
      Message_ := 'RidgeLambda requires fsNormalEquation';
      Exit;
    end;

  if Used = fsNormalEquation then
      Result := SolveNormalEquations(F, Y, N, M, Options.RidgeLambda, C, Message_)
  else
      Result := SolveStable(F, Y, N, M, C, RCond, Message_);
end;

function TryEvaluateFormula(const Fit: TFormulaFit; const X: Double;
  out Y: Double): Boolean;
var
  T, P, Sum: Double;
  J: Integer;
  A, B: Double;
begin
  Result := False;
  Y := 0.0;
  if not IsFiniteValue(X) then
      Exit;

  case Fit.Model of
    fmLinear:
      begin
        if Length(Fit.EvalCoefficients) < 2 then
            Exit;
        Y := Fit.EvalCoefficients[0] * X + Fit.EvalCoefficients[1];
      end;

    fmPolynomial:
      begin
        if Length(Fit.EvalCoefficients) < 1 then
            Exit;
        if Abs(Fit.BasisScale) < FORMULA_EPS then
            T := X - Fit.BasisCenter
        else
            T := (X - Fit.BasisCenter) / Fit.BasisScale;
        P := 1.0;
        Sum := 0.0;
        for J := 0 to High(Fit.EvalCoefficients) do
          begin
            Sum := Sum + Fit.EvalCoefficients[J] * P;
            P := P * T;
          end;
        Y := Sum;
      end;

    fmLogarithmic:
      begin
        if (X <= 0.0) or (Length(Fit.EvalCoefficients) < 2) then
            Exit;
        Y := Fit.EvalCoefficients[0] * Ln(X) + Fit.EvalCoefficients[1];
      end;

    fmExponential:
      begin
        if Length(Fit.EvalCoefficients) < 2 then
            Exit;
        A := Fit.EvalCoefficients[0];
        B := Fit.EvalCoefficients[1];
        Y := A * Exp(B * X);
      end;

    fmPower:
      begin
        if (X <= 0.0) or (Length(Fit.EvalCoefficients) < 2) then
            Exit;
        A := Fit.EvalCoefficients[0];
        B := Fit.EvalCoefficients[1];
        Y := A * Power(X, B);
      end;

    fmReciprocal:
      begin
        if (Abs(X) < FORMULA_EPS) or (Length(Fit.EvalCoefficients) < 2) then
            Exit;
        Y := Fit.EvalCoefficients[0] / X + Fit.EvalCoefficients[1];
      end;
  else
    Exit;
  end;

  Result := IsFiniteValue(Y);
end;

function EvaluateFormula(const Fit: TFormulaFit; const X: Double): Double;
begin
  if not TryEvaluateFormula(Fit, X, Result) then
      Result := 0.0;
end;

function EvaluateFormulaSet(const Fit: TFormulaFit; const X, Y: TLVec): TFormulaMetrics;
var
  I: Integer;
  Pred, MeanY, SST, SSE, SAE, SumErr, MaxErr: Double;
  Valid: Boolean;
begin
  Result := Default(TFormulaMetrics);
  Result.Count := Length(X);
  if not Fit.OK then
    begin
      Result.Message := 'fit is not valid';
      Exit;
    end;
  if (Length(X) <> Length(Y)) or (Length(X) < 1) then
    begin
      Result.Message := 'x/y length mismatch';
      Exit;
    end;

  MeanY := 0.0;
  for I := 0 to High(Y) do
    begin
      if not IsFiniteValue(Y[I]) then
        begin
          Result.Message := Format('non-finite y at index %d', [I]);
          Exit;
        end;
      MeanY := MeanY + Y[I];
    end;
  MeanY := MeanY / Length(Y);

  SST := 0.0;
  for I := 0 to High(Y) do
      SST := SST + Sqr(Y[I] - MeanY);

  SSE := 0.0;
  SAE := 0.0;
  SumErr := 0.0;
  MaxErr := 0.0;
  for I := 0 to High(X) do
    begin
      if not TryEvaluateFormula(Fit, X[I], Pred) then
        begin
          Result.Message := Format('formula domain error at x index %d', [I]);
          Exit;
        end;
      SSE := SSE + Sqr(Pred - Y[I]);
      SAE := SAE + Abs(Pred - Y[I]);
      SumErr := SumErr + (Pred - Y[I]);
      if Abs(Pred - Y[I]) > MaxErr then
          MaxErr := Abs(Pred - Y[I]);
    end;

  Result.Count := Length(X);
  Result.MAE := SAE / Length(X);
  Result.RMSE := Sqrt(SSE / Length(X));
  Result.MaxError := MaxErr;
  Result.MeanError := SumErr / Length(X);
  if SST > FORMULA_EPS then
      Result.R2 := 1.0 - SSE / SST
  else
      Result.R2 := 1.0;

  if (Fit.PredictorCount > 0) and ((Length(X) - Fit.PredictorCount - 1) > 0) then
      Result.AdjustedR2 := 1.0 - (1.0 - Result.R2) * (Length(X) - 1) /
        (Length(X) - Fit.PredictorCount - 1)
  else
      Result.AdjustedR2 := 0.0;

  Result.OK := True;
  Result.Message := 'ok';
end;

function BuildFormulaText(const Fit: TFormulaFit; const VariableName: string;
  const ExcelSyntax: Boolean): string;
var
  Body: string;
  First: Boolean;
  K, Digits: Integer;
  A, B: Double;
  FuncLn, FuncExp, Term: string;

  procedure Add(const Coeff: Double; const TermText: string);
  begin
    AppendFormulaTerm(Body, Coeff, TermText, First, Digits);
  end;

begin
  Body := '';
  First := True;
  Digits := Fit.CoefficientDigits;
  if Digits < 1 then
      Digits := 6;

  if ExcelSyntax then
    begin
      FuncLn := 'LN';
      FuncExp := 'EXP';
    end
  else
    begin
      FuncLn := 'ln';
      FuncExp := 'exp';
    end;

  case Fit.Model of
    fmLinear:
      begin
        if Length(Fit.Coefficients) >= 2 then
          begin
            Add(Fit.Coefficients[0].Value, VariableName);
            Add(Fit.Coefficients[1].Value, '');
          end;
      end;

    fmPolynomial:
      begin
        for K := Fit.Degree downto 0 do
          begin
            if K > High(Fit.Coefficients) then
                Continue;
            if K = 0 then
                Term := ''
            else if K = 1 then
                Term := VariableName
            else
                Term := VariableName + '^' + IntToStr(K);
            Add(Fit.Coefficients[K].Value, Term);
          end;
      end;

    fmLogarithmic:
      begin
        if Length(Fit.Coefficients) >= 2 then
          begin
            Add(Fit.Coefficients[0].Value, FuncLn + '(' + VariableName + ')');
            Add(Fit.Coefficients[1].Value, '');
          end;
      end;

    fmExponential:
      begin
        if Length(Fit.Coefficients) >= 2 then
          begin
            A := Fit.Coefficients[0].Value;
            B := Fit.Coefficients[1].Value;
            if Abs(B) < FORMULA_EPS then
                Add(A, '')
            else if Abs(B - 1.0) < FORMULA_EPS then
                Add(A, FuncExp + '(' + VariableName + ')')
            else if Abs(B + 1.0) < FORMULA_EPS then
                Add(A, FuncExp + '(-' + VariableName + ')')
            else
                Add(A, FuncExp + '(' +
                  FormatSignedValue(B, Digits) + '*' + VariableName + ')');
          end;
      end;

    fmPower:
      begin
        if Length(Fit.Coefficients) >= 2 then
          begin
            A := Fit.Coefficients[0].Value;
            B := Fit.Coefficients[1].Value;
            if Abs(B) < FORMULA_EPS then
                Add(A, '')
            else if Abs(B - 1.0) < FORMULA_EPS then
                Add(A, VariableName)
            else if B < 0.0 then
                Add(A, VariableName + '^(' + FormatSignedValue(B, Digits) + ')')
            else
                Add(A, VariableName + '^' + FormatSignedValue(B, Digits));
          end;
      end;

    fmReciprocal:
      begin
        if Length(Fit.Coefficients) >= 2 then
          begin
            Add(Fit.Coefficients[0].Value, '/' + VariableName);
            Add(Fit.Coefficients[1].Value, '');
          end;
      end;
  end;

  if First or (Body = '') then
      Body := '0';
  if ExcelSyntax then
      Result := '=' + Body
  else
      Result := 'y = ' + Body;
end;

function BuildFormulaText(const Fit: TFormulaFit): string;
begin
  Result := BuildFormulaText(Fit, 'x', False);
end;

function BuildExcelFormula(const Fit: TFormulaFit; const XCell: string): string;
begin
  Result := BuildFormulaText(Fit, XCell, True);
end;

function ParseXYSeries(const Text: string; out X, Y: TLVec;
  out ErrorMessage: string): Boolean;
var
  Lines: TStringList;
  I, J, LineNo: Integer;
  S: string;
  Fields: array of string;
  Sep: Char;
  Cur: string;
  VX, VY: Double;
  HavePoint: Boolean;

  procedure SplitLine(const Line: string);
  var
    P: Integer;
    Ch: Char;
  begin
    SetLength(Fields, 0);
    Sep := #0;
    if Pos(',', Line) > 0 then
        Sep := ','
    else if Pos(';', Line) > 0 then
        Sep := ';'
    else
        Sep := ' ';
    Cur := '';
    for P := 1 to Length(Line) do
      begin
        Ch := Line[P];
        if ((Sep = ' ') and (Ch in [' ', #9])) or (Ch = Sep) then
          begin
            if Trim(Cur) <> '' then
              begin
                SetLength(Fields, Length(Fields) + 1);
                Fields[High(Fields)] := Trim(Cur);
              end;
            Cur := '';
          end
        else
            Cur := Cur + Ch;
      end;
    if Trim(Cur) <> '' then
      begin
        SetLength(Fields, Length(Fields) + 1);
        Fields[High(Fields)] := Trim(Cur);
      end;
  end;

  function ParseNumber(const Text_: string; out Value: Double): Boolean;
  var
    T: string;
  begin
    T := Trim(Text_);
    Result := TryStrToFloat(T, Value);
    if not Result then
      begin
        T := StringReplace(T, ',', '.', [rfReplaceAll]);
        Result := TryStrToFloat(T, Value);
      end;
  end;

begin
  Result := False;
  SetLength(X, 0);
  SetLength(Y, 0);
  ErrorMessage := '';
  Lines := TStringList.Create;
  try
    Lines.Text := Text;
    LineNo := 0;
    HavePoint := False;
    for I := 0 to Lines.Count - 1 do
      begin
        Inc(LineNo);
        S := Trim(Lines[I]);
        if S = '' then
            Continue;
        if S[1] = '#' then
            Continue;

        SplitLine(S);
        if Length(Fields) = 0 then
            Continue;

        if not ParseNumber(Fields[0], VX) then
          begin
            { Only the first non-data line may be a header.  A malformed data
              line must fail loudly rather than silently disappearing. }
            if not HavePoint then
                Continue;
            ErrorMessage := Format('line %d: first column is not numeric', [LineNo]);
            Exit;
          end;

        if Length(Fields) = 1 then
          begin
            VY := VX;
            VX := Length(X) + 1;
          end
        else
          begin
            if not ParseNumber(Fields[1], VY) then
              begin
                ErrorMessage := Format('line %d: second column is not numeric', [LineNo]);
                Exit;
              end;
          end;

        if not (IsFiniteValue(VX) and IsFiniteValue(VY)) then
          begin
            ErrorMessage := Format('line %d: non-finite value', [LineNo]);
            Exit;
          end;

        SetLength(X, Length(X) + 1);
        SetLength(Y, Length(Y) + 1);
        X[High(X)] := VX;
        Y[High(Y)] := VY;
        HavePoint := True;
      end;

    if Length(X) < 2 then
      begin
        ErrorMessage := 'need at least two x/y pairs';
        Exit;
      end;
    Result := True;
  finally
    Lines.Free;
  end;
end;

function FitPolynomialCore(const X, Y: TLVec; const Options: TFormulaOptions;
  out Fit: TFormulaFit): Boolean;
var
  F: TLMatrix;
  C, EvalC, A: TLVec;
  N, M, Degree, BasePower, I, J: Integer;
  Center, Scale, T, MinX, MaxX: Double;
  RCond: Double;
  Used: TFormulaSolver;
  Message_: string;
begin
  Result := False;
  Fit := Default(TFormulaFit);
  Degree := Options.PolynomialDegree;
  if (Degree < 1) or (Degree > FORMULA_MAX_DEGREE) then
    begin
      Fit.Message := 'polynomial degree must be 1..12';
      Exit;
    end;

  N := Length(X);
  M := Degree + 1;
  BasePower := 0;
  if Options.ForceThroughOrigin then
    begin
      BasePower := 1;
      M := Degree;
    end;
  if (M < 1) or (N < M) then
    begin
      Fit.Message := 'not enough points for the requested polynomial degree';
      Exit;
    end;

  MinX := X[0];
  MaxX := X[0];
  for I := 1 to High(X) do
    begin
      if X[I] < MinX then
          MinX := X[I];
      if X[I] > MaxX then
          MaxX := X[I];
    end;
  Center := (MinX + MaxX) * 0.5;
  Scale := (MaxX - MinX) * 0.5;
  if Scale < FORMULA_EPS then
      Scale := 1.0;

  SetLength(F, N, M);
  for I := 0 to N - 1 do
    begin
      T := (X[I] - Center) / Scale;
      for J := 0 to M - 1 do
          F[I, J] := Power(T, BasePower + J);
    end;

  if not SolveBasis(F, Y, N, M, Options, C, RCond, Used, Message_) then
    begin
      Fit.Message := Message_;
      Exit;
    end;

  SetLength(EvalC, Degree + 1);
  for J := 0 to Degree do
      EvalC[J] := 0.0;
  for J := 0 to M - 1 do
      EvalC[BasePower + J] := C[J];

  ExpandPolynomialCoefficients(EvalC, Center, Scale, Degree, A);
  SetLength(Fit.Coefficients, Degree + 1);
  for J := 0 to Degree do
    begin
      Fit.Coefficients[J].Name := 'a' + IntToStr(J);
      Fit.Coefficients[J].Value := A[J];
    end;

  Fit.Model := Options.Model;
  Fit.Degree := Degree;
  Fit.SolverRequested := Options.Solver;
  Fit.SolverUsed := Used;
  Fit.ParameterCount := Degree + 1;
  Fit.PredictorCount := Degree;
  Fit.CoefficientDigits := Options.CoefficientDigits;
  Fit.BasisCenter := Center;
  Fit.BasisScale := Scale;
  Fit.EvalCoefficients := EvalC;
  Fit.TaskRCond := RCond;
  Result := True;
end;

function FitBasisModel(const X, Y: TLVec; const Options: TFormulaOptions;
  out Fit: TFormulaFit): Boolean;
var
  F: TLMatrix;
  C, YUse: TLVec;
  N, M, I: Integer;
  RCond, A, B: Double;
  Used: TFormulaSolver;
  Message_: string;

  procedure SetupCoefficients(const C0, C1: Double);
  begin
    SetLength(Fit.Coefficients, 2);
    Fit.Coefficients[0].Name := 'a';
    Fit.Coefficients[0].Value := C0;
    Fit.Coefficients[1].Name := 'b';
    Fit.Coefficients[1].Value := C1;
    SetLength(Fit.EvalCoefficients, 2);
    Fit.EvalCoefficients[0] := C0;
    Fit.EvalCoefficients[1] := C1;
  end;

begin
  Result := False;
  Fit := Default(TFormulaFit);
  N := Length(X);
  if N < 2 then
    begin
      Fit.Message := 'need at least two points';
      Exit;
    end;

  YUse := Y;
  if Options.Model = fmExponential then
    begin
      for I := 0 to High(Y) do
        if Y[I] <= 0.0 then
          begin
            Fit.Message := 'exponential model requires y > 0';
            Exit;
          end;
      SetLength(YUse, N);
      for I := 0 to High(Y) do
          YUse[I] := Ln(Y[I]);
    end
  else if Options.Model = fmPower then
    begin
      for I := 0 to High(X) do
        if X[I] <= 0.0 then
          begin
            Fit.Message := 'power model requires x > 0';
            Exit;
          end;
      for I := 0 to High(Y) do
        if Y[I] <= 0.0 then
          begin
            Fit.Message := 'power model requires y > 0';
            Exit;
          end;
      SetLength(YUse, N);
      for I := 0 to High(Y) do
          YUse[I] := Ln(Y[I]);
    end;

  if (Options.Model = fmLogarithmic) then
    begin
      for I := 0 to High(X) do
        if X[I] <= 0.0 then
          begin
            Fit.Message := 'logarithmic model requires x > 0';
            Exit;
          end;
    end;
  if (Options.Model = fmReciprocal) then
    begin
      for I := 0 to High(X) do
        if Abs(X[I]) < FORMULA_EPS then
          begin
            Fit.Message := 'reciprocal model requires x <> 0';
            Exit;
          end;
    end;

  if Options.ForceThroughOrigin and
    (Options.Model in [fmLogarithmic, fmExponential, fmPower]) then
    begin
      Fit.Message := 'ForceThroughOrigin is not supported for this model';
      Exit;
    end;

  M := 2;
  if Options.ForceThroughOrigin then
      M := 1;
  SetLength(F, N, M);
  for I := 0 to High(X) do
    begin
      case Options.Model of
        fmLinear:
          begin
            F[I, 0] := X[I];
            if M > 1 then
                F[I, 1] := 1.0;
          end;
        fmLogarithmic:
          begin
            F[I, 0] := Ln(X[I]);
            if M > 1 then
                F[I, 1] := 1.0;
          end;
        fmExponential:
          begin
            F[I, 0] := X[I];
            F[I, 1] := 1.0;
          end;
        fmPower:
          begin
            F[I, 0] := Ln(X[I]);
            F[I, 1] := 1.0;
          end;
        fmReciprocal:
          begin
            F[I, 0] := 1.0 / X[I];
            if M > 1 then
                F[I, 1] := 1.0;
          end;
      end;
    end;

  if not SolveBasis(F, YUse, N, M, Options, C, RCond, Used, Message_) then
    begin
      Fit.Message := Message_;
      Exit;
    end;

  Fit.Model := Options.Model;
  Fit.Degree := 1;
  Fit.SolverRequested := Options.Solver;
  Fit.SolverUsed := Used;
  Fit.ParameterCount := M;
  Fit.PredictorCount := 1;
  Fit.CoefficientDigits := Options.CoefficientDigits;
  Fit.BasisCenter := 0.0;
  Fit.BasisScale := 1.0;
  Fit.TaskRCond := RCond;

  case Options.Model of
    fmLinear:
      begin
        A := C[0];
        if M > 1 then
            B := C[1]
        else
            B := 0.0;
        SetupCoefficients(A, B);
      end;
    fmLogarithmic:
      begin
        A := C[0];
        if M > 1 then
            B := C[1]
        else
            B := 0.0;
        SetupCoefficients(A, B);
      end;
    fmExponential:
      begin
        B := C[0];
        A := Exp(C[1]);
        SetupCoefficients(A, B);
      end;
    fmPower:
      begin
        B := C[0];
        A := Exp(C[1]);
        SetupCoefficients(A, B);
      end;
    fmReciprocal:
      begin
        A := C[0];
        if M > 1 then
            B := C[1]
        else
            B := 0.0;
        SetupCoefficients(A, B);
      end;
  end;

  Result := True;
end;

function FitFormula(const X, Y: TLVec; const Options: TFormulaOptions): TFormulaFit;
var
  I: Integer;
  Metrics: TFormulaMetrics;
  MinX, MaxX, MinY, MaxY: Double;
begin
  Result := Default(TFormulaFit);
  Result.SolverRequested := Options.Solver;
  Result.Model := Options.Model;
  Result.Degree := Options.PolynomialDegree;
  Result.Message := '';
  if (Length(X) <> Length(Y)) then
    begin
      Result.Message := 'x/y length mismatch';
      Exit;
    end;
  if Length(X) < 2 then
    begin
      Result.Message := 'need at least two points';
      Exit;
    end;
  if (Options.RidgeLambda < 0.0) then
    begin
      Result.Message := 'RidgeLambda must be >= 0';
      Exit;
    end;
  for I := 0 to High(X) do
    begin
      if not IsFiniteValue(X[I]) then
        begin
          Result.Message := Format('non-finite x at index %d', [I]);
          Exit;
        end;
      if not IsFiniteValue(Y[I]) then
        begin
          Result.Message := Format('non-finite y at index %d', [I]);
          Exit;
        end;
    end;

  MinX := X[0];
  MaxX := X[0];
  MinY := Y[0];
  MaxY := Y[0];
  for I := 1 to High(X) do
    begin
      if X[I] < MinX then
          MinX := X[I];
      if X[I] > MaxX then
          MaxX := X[I];
      if Y[I] < MinY then
          MinY := Y[I];
      if Y[I] > MaxY then
          MaxY := Y[I];
    end;
  Result.XMin := MinX;
  Result.XMax := MaxX;
  Result.YMin := MinY;
  Result.YMax := MaxY;
  Result.Count := Length(X);

  if Options.Model = fmPolynomial then
    begin
      if not FitPolynomialCore(X, Y, Options, Result) then
          Exit;
    end
  else
    begin
      if not FitBasisModel(X, Y, Options, Result) then
          Exit;
    end;

  { The core resets the result record, so restore the series-wide metadata
    after the model-specific fit has completed. }
  Result.Count := Length(X);
  Result.XMin := MinX;
  Result.XMax := MaxX;
  Result.YMin := MinY;
  Result.YMax := MaxY;

  SetLength(Result.Predictions, Length(X));
  SetLength(Result.Residuals, Length(X));
  for I := 0 to High(X) do
    begin
      if not TryEvaluateFormula(Result, X[I], Result.Predictions[I]) then
        begin
          Result.Message := Format('generated formula cannot evaluate x index %d', [I]);
          Exit;
        end;
      Result.Residuals[I] := Result.Predictions[I] - Y[I];
    end;

  Result.OK := True;
  Metrics := EvaluateFormulaSet(Result, X, Y);
  if not Metrics.OK then
    begin
      Result.OK := False;
      Result.Message := Metrics.Message;
      Exit;
    end;

  Result.R2 := Metrics.R2;
  Result.AdjustedR2 := Metrics.AdjustedR2;
  Result.MAE := Metrics.MAE;
  Result.RMSE := Metrics.RMSE;
  Result.MaxError := Metrics.MaxError;
  Result.MeanError := Metrics.MeanError;
  Result.Formula := BuildFormulaText(Result, 'x', False);
  Result.ExcelFormula := BuildFormulaText(Result, 'A2', True);
  Result.OK := True;
  Result.Message := 'ok';
end;

function FitFormula(const X, Y: TLVec; const Model: TFormulaModel;
  const Degree: Integer): TFormulaFit;
var
  Options: TFormulaOptions;
begin
  Options := DefaultFormulaOptions;
  Options.Model := Model;
  Options.PolynomialDegree := Degree;
  Result := FitFormula(X, Y, Options);
end;

end.
