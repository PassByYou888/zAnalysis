{ ******************************************************************************** }
{ * Z.MemoryRaster.CVTOOL : PCA, SVD and dense linear solving.                  * }
{ *                                                                              * }
{ * Source of truth: modules/core/src/pca.cpp, lapack.cpp (SVD/solve/invert).   * }
{ *                                                                              * }
{ * Covered API                                                                  * }
{ *   - PCA compute, project and back-project.                                  * }
{ *   - one-sided Jacobi SVD with ordered singular values.                      * }
{ *   - SolveLinearSystem and InvertMatrix with partial pivoting.               * }
{ *                                                                              * }
{ * Deliberate boundaries                                                       * }
{ *   - Matrices are TCVTOOLFloatMap values: Width is the column count and      * }
{ *     Height the row count. Single precision storage, Double accumulation.    * }
{ *   - PCA covariance uses the unbiased 1/(N-1) scale, like OpenCV's default.  * }
{ *   - SVD returns thin factors only: U is m x k, S has k values, Vt is k x n.  * }
{ *   - Solve/Invert require a square non-singular system and return False      * }
{ *     instead of raising on a singular pivot.                                 * }
{ ******************************************************************************** }

unit Z.MemoryRaster.CVTOOL.Statistical;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Types,
  Z.Core, Z.PascalStrings, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base;

type
  TCVTOOLDoubleArray = array of Double;

  TCVTOOLPCA = class(TCore_Object_Intermediate)
  private
    FMean: TCVTOOLDoubleArray;
    FEigenvalues: TCVTOOLDoubleArray;
    FEigenvectors: TCVTOOLDoubleArray;
    FFeatures: Integer;
    FComponents: Integer;
    function GetMean(const I: Integer): Double;
    function GetEigenvalue(const I: Integer): Double;
    function GetEigenvector(const Component, Feature: Integer): Double;
  public
    procedure Compute(const Samples: TCVTOOLFloatMap;
      const MaxComponents: Integer = 0);
    function Project(const Samples: TCVTOOLFloatMap): TCVTOOLFloatMap;
    function BackProject(const Scores: TCVTOOLFloatMap): TCVTOOLFloatMap;
    property Mean[const I: Integer]: Double read GetMean;
    property Eigenvalue[const I: Integer]: Double read GetEigenvalue;
    property Eigenvector[const Component, Feature: Integer]: Double
      read GetEigenvector;
    property FeatureCount: Integer read FFeatures;
    property ComponentCount: Integer read FComponents;
  end;

  TCVTOOLSVD = class(TCore_Object_Intermediate)
  private
    FU: TCVTOOLDoubleArray;
    FS: TCVTOOLDoubleArray;
    FVt: TCVTOOLDoubleArray;
    FRows: Integer;
    FCols: Integer;
    FRank: Integer;
    function GetU(const Row, Col: Integer): Double;
    function GetS(const I: Integer): Double;
    function GetVt(const Row, Col: Integer): Double;
  public
    procedure Compute(const A: TCVTOOLFloatMap);
    function Reconstruct: TCVTOOLFloatMap;
    property U[const Row, Col: Integer]: Double read GetU;
    property S[const I: Integer]: Double read GetS;
    property Vt[const Row, Col: Integer]: Double read GetVt;
    property Rows: Integer read FRows;
    property Cols: Integer read FCols;
    property Rank: Integer read FRank;
  end;

function SolveLinearSystem(const A, B: TCVTOOLFloatMap;
  const X: TCVTOOLFloatMap): Boolean;
function InvertMatrix(const A, Inv: TCVTOOLFloatMap): Boolean;

implementation

function MatrixValue(const M: TCVTOOLFloatMap; const R, C: Integer): Double; inline;
begin
  Result := M.Value[C, R];
end;

procedure SetMatrixValue(const M: TCVTOOLFloatMap; const R, C: Integer;
  const V: Double); inline;
begin
  M.Value[C, R] := V;
end;

{ Cyclic Jacobi for a symmetric N x N matrix. Eigenvectors are returned as
  rows of V (V[I, J] is component I, feature J). }
procedure JacobiEigen(const A: TCVTOOLDoubleArray; const N: Integer;
  out Values, Vectors: TCVTOOLDoubleArray);
const
  MaxSweeps = 100;
var
  M, V: TCVTOOLDoubleArray;
  Sweep, P, Q, I, J: Integer;
  App, Aqq, Apq, C, S, T, Tau, H, G, Theta: Double;
  Converged: Boolean;
begin
  SetLength(M, N * N);
  SetLength(V, N * N);
  for I := 0 to N * N - 1 do
      M[I] := A[I];
  for I := 0 to N - 1 do
    for J := 0 to N - 1 do
      if I = J then V[I * N + J] := 1 else V[I * N + J] := 0;

  for Sweep := 1 to MaxSweeps do
    begin
      Converged := True;
      for P := 0 to N - 2 do
        for Q := P + 1 to N - 1 do
          begin
            Apq := M[P * N + Q];
            if Abs(Apq) < 1e-15 then
                Continue;
            App := M[P * N + P];
            Aqq := M[Q * N + Q];
            Theta := 0.5 * (Aqq - App) / Apq;
            if Theta >= 0 then
                T := 1 / (Theta + Sqrt(1 + Theta * Theta))
            else
                T := -1 / (-Theta + Sqrt(1 + Theta * Theta));
            C := 1 / Sqrt(1 + T * T);
            S := T * C;
            Tau := S / (1 + C);

            M[P * N + P] := App - T * Apq;
            M[Q * N + Q] := Aqq + T * Apq;
            M[P * N + Q] := 0;
            M[Q * N + P] := 0;
            for I := 0 to N - 1 do
              if (I <> P) and (I <> Q) then
                begin
                  G := M[I * N + P];
                  H := M[I * N + Q];
                  M[I * N + P] := G - S * (H + Tau * G);
                  M[I * N + Q] := H + S * (G - Tau * H);
                  M[P * N + I] := M[I * N + P];
                  M[Q * N + I] := M[I * N + Q];
                end;
            for I := 0 to N - 1 do
              begin
                G := V[I * N + P];
                H := V[I * N + Q];
                V[I * N + P] := G - S * (H + Tau * G);
                V[I * N + Q] := H + S * (G - Tau * H);
              end;
            Converged := False;
          end;
      if Converged then
          Break;
    end;

  SetLength(Values, N);
  SetLength(Vectors, N * N);
  for I := 0 to N - 1 do
    begin
      Values[I] := M[I * N + I];
      for J := 0 to N - 1 do
          Vectors[I * N + J] := V[J * N + I]; // transpose: rows are components
    end;
end;

procedure SortEigenDescending(const N: Integer; var Values, Vectors:
  TCVTOOLDoubleArray);
var
  I, J, K: Integer;
  Tmp: Double;
begin
  for I := 0 to N - 2 do
    begin
      K := I;
      for J := I + 1 to N - 1 do
        if Values[J] > Values[K] then K := J;
      if K <> I then
        begin
          Tmp := Values[I]; Values[I] := Values[K]; Values[K] := Tmp;
          for J := 0 to N - 1 do
            begin
              Tmp := Vectors[I * N + J];
              Vectors[I * N + J] := Vectors[K * N + J];
              Vectors[K * N + J] := Tmp;
            end;
        end;
    end;
end;

procedure TCVTOOLPCA.Compute(const Samples: TCVTOOLFloatMap;
  const MaxComponents: Integer);
var
  N, D, I, J, K, Count: Integer;
  Cov: TCVTOOLDoubleArray;
  V: Double;
begin
  if (Samples = nil) or (Samples.Height < 1) or (Samples.Width < 1) then
      raise EArgumentException.Create('PCA: samples must be a non-empty matrix');
  N := Samples.Height;
  D := Samples.Width;
  FFeatures := D;
  SetLength(FMean, D);
  for J := 0 to D - 1 do
    begin
      V := 0;
      for I := 0 to N - 1 do
          V := V + MatrixValue(Samples, I, J);
      FMean[J] := V / N;
    end;

  SetLength(Cov, D * D);
  for J := 0 to D - 1 do
    for K := 0 to D - 1 do
      begin
        V := 0;
        for I := 0 to N - 1 do
            V := V + (MatrixValue(Samples, I, J) - FMean[J])
              * (MatrixValue(Samples, I, K) - FMean[K]);
        if N > 1 then
            Cov[J * D + K] := V / (N - 1)
        else
            Cov[J * D + K] := V;
      end;

  JacobiEigen(Cov, D, FEigenvalues, FEigenvectors);
  SortEigenDescending(D, FEigenvalues, FEigenvectors);
  Count := D;
  if (MaxComponents > 0) and (MaxComponents < Count) then
      Count := MaxComponents;
  FComponents := Count;
  SetLength(FEigenvalues, Count);
  SetLength(FEigenvectors, Count * D);
  for I := 0 to Count - 1 do
    begin
      FEigenvalues[I] := Max(0.0, FEigenvalues[I]);
      for J := 0 to D - 1 do
          FEigenvectors[I * D + J] := FEigenvectors[I * D + J];
    end;
end;

function TCVTOOLPCA.Project(const Samples: TCVTOOLFloatMap): TCVTOOLFloatMap;
var
  I, J, K: Integer;
  V: Double;
begin
  if FComponents <= 0 then
      raise EArgumentException.Create('PCA: call Compute first');
  if (Samples = nil) or (Samples.Width <> FFeatures) then
      raise EArgumentException.Create('PCA: sample width does not match');
  Result := TCVTOOLFloatMap.Create;
  try
    Result.SetSize(FComponents, Samples.Height, 0);
    for I := 0 to Samples.Height - 1 do
      for K := 0 to FComponents - 1 do
        begin
          V := 0;
          for J := 0 to FFeatures - 1 do
              V := V + (MatrixValue(Samples, I, J) - FMean[J])
                * GetEigenvector(K, J);
          Result.Value[K, I] := V;
        end;
  except
    DisposeObject(Result);
    raise;
  end;
end;

function TCVTOOLPCA.BackProject(const Scores: TCVTOOLFloatMap): TCVTOOLFloatMap;
var
  I, J, K: Integer;
  V: Double;
begin
  if FComponents <= 0 then
      raise EArgumentException.Create('PCA: call Compute first');
  if (Scores = nil) or (Scores.Width <> FComponents) then
      raise EArgumentException.Create('PCA: score width does not match');
  Result := TCVTOOLFloatMap.Create;
  try
    Result.SetSize(FFeatures, Scores.Height, 0);
    for I := 0 to Scores.Height - 1 do
      for J := 0 to FFeatures - 1 do
        begin
          V := FMean[J];
          for K := 0 to FComponents - 1 do
              V := V + MatrixValue(Scores, I, K) * GetEigenvector(K, J);
          Result.Value[J, I] := V;
        end;
  except
    DisposeObject(Result);
    raise;
  end;
end;

function TCVTOOLPCA.GetMean(const I: Integer): Double;
begin
  Result := FMean[I];
end;

function TCVTOOLPCA.GetEigenvalue(const I: Integer): Double;
begin
  Result := FEigenvalues[I];
end;

function TCVTOOLPCA.GetEigenvector(const Component, Feature: Integer): Double;
begin
  Result := FEigenvectors[Component * FFeatures + Feature];
end;

{ One-sided Jacobi: orthogonalize the columns of B, then normalize them to get
  U and V. This is the same family of method LAPACK uses for small dense SVD. }
procedure OneSidedSVD(const B: array of Double; const Rows, Cols: Integer;
  out U, S, Vt: TCVTOOLDoubleArray);
const
  MaxSweeps = 100;
var
  Work: TCVTOOLDoubleArray;
  V: TCVTOOLDoubleArray;
  I, J, P, Q, Sweep: Integer;
  Alpha, Beta, Gamma, C, SS, T, Tau, Norm: Double;
  Converged: Boolean;
begin
  SetLength(Work, Rows * Cols);
  SetLength(V, Cols * Cols);
  for I := 0 to Rows * Cols - 1 do
      Work[I] := B[I];
  for I := 0 to Cols - 1 do
    for J := 0 to Cols - 1 do
      if I = J then V[I * Cols + J] := 1 else V[I * Cols + J] := 0;

  for Sweep := 1 to MaxSweeps do
    begin
      Converged := True;
      for P := 0 to Cols - 2 do
        for Q := P + 1 to Cols - 1 do
          begin
            Alpha := 0;
            Beta := 0;
            Gamma := 0;
            for I := 0 to Rows - 1 do
              begin
                Alpha := Alpha + Work[I * Cols + P] * Work[I * Cols + P];
                Beta := Beta + Work[I * Cols + Q] * Work[I * Cols + Q];
                Gamma := Gamma + Work[I * Cols + P] * Work[I * Cols + Q];
              end;
            if Abs(Gamma) <= 1e-14 * Sqrt(Alpha * Beta) then
                Continue;
            Tau := (Beta - Alpha) / (2 * Gamma);
            if Tau >= 0 then
                T := 1 / (Tau + Sqrt(1 + Tau * Tau))
            else
                T := -1 / (-Tau + Sqrt(1 + Tau * Tau));
            C := 1 / Sqrt(1 + T * T);
            SS := T * C;
            for I := 0 to Rows - 1 do
              begin
                Alpha := Work[I * Cols + P];
                Beta := Work[I * Cols + Q];
                Work[I * Cols + P] := C * Alpha - SS * Beta;
                Work[I * Cols + Q] := SS * Alpha + C * Beta;
              end;
            for I := 0 to Cols - 1 do
              begin
                Alpha := V[I * Cols + P];
                Beta := V[I * Cols + Q];
                V[I * Cols + P] := C * Alpha - SS * Beta;
                V[I * Cols + Q] := SS * Alpha + C * Beta;
              end;
            Converged := False;
          end;
      if Converged then
          Break;
    end;

  SetLength(S, Cols);
  SetLength(U, Rows * Cols);
  SetLength(Vt, Cols * Cols);
  for J := 0 to Cols - 1 do
    begin
      Norm := 0;
      for I := 0 to Rows - 1 do
          Norm := Norm + Work[I * Cols + J] * Work[I * Cols + J];
      S[J] := Sqrt(Norm);
      if S[J] > 1e-15 then
        for I := 0 to Rows - 1 do
            U[I * Cols + J] := Work[I * Cols + J] / S[J]
      else
        for I := 0 to Rows - 1 do
            U[I * Cols + J] := 0;
    end;

  // Sort singular values descending, carrying U and V columns together.
  for I := 0 to Cols - 2 do
    begin
      P := I;
      for J := I + 1 to Cols - 1 do
        if S[J] > S[P] then P := J;
      if P <> I then
        begin
          T := S[I]; S[I] := S[P]; S[P] := T;
          for J := 0 to Rows - 1 do
            begin
              T := U[J * Cols + I]; U[J * Cols + I] := U[J * Cols + P];
              U[J * Cols + P] := T;
            end;
          for J := 0 to Cols - 1 do
            begin
              T := V[J * Cols + I]; V[J * Cols + I] := V[J * Cols + P];
              V[J * Cols + P] := T;
            end;
        end;
    end;

  SetLength(Vt, Cols * Cols);
  for I := 0 to Cols - 1 do
    for J := 0 to Cols - 1 do
        Vt[I * Cols + J] := V[J * Cols + I];
end;

procedure TCVTOOLSVD.Compute(const A: TCVTOOLFloatMap);
var
  M, N, K, I, J: Integer;
  B: TCVTOOLDoubleArray;
  U1, S1, V1: TCVTOOLDoubleArray;
begin
  if (A = nil) or (A.Width < 1) or (A.Height < 1) then
      raise EArgumentException.Create('SVD: empty matrix');
  M := A.Height;
  N := A.Width;
  FRows := M;
  FCols := N;
  K := Min(M, N);
  if M >= N then
    begin
      SetLength(B, M * N);
      for I := 0 to M - 1 do
        for J := 0 to N - 1 do
            B[I * N + J] := MatrixValue(A, I, J);
      OneSidedSVD(B, M, N, U1, S1, V1);
      FU := U1;
      FS := S1;
      FVt := V1;
    end
  else
    begin
      // SVD(A) from SVD(A^T): A = (U1 S V1^T)^T = V1 S U1^T.
      SetLength(B, N * M);
      for I := 0 to N - 1 do
        for J := 0 to M - 1 do
            B[I * M + J] := MatrixValue(A, J, I);
      OneSidedSVD(B, N, M, U1, S1, V1);
      FU := V1; // M x K
      FS := S1;
      FVt := U1; // K x N
      SetLength(FU, M * K);
      SetLength(FVt, K * N);
      for I := 0 to M - 1 do
        for J := 0 to K - 1 do
            FU[I * K + J] := V1[J * K + I];
      for I := 0 to K - 1 do
        for J := 0 to N - 1 do
            FVt[I * N + J] := U1[J * K + I];
      SetLength(FVt, K * N);
    end;
  SetLength(FS, K);
  FRank := 0;
  for I := 0 to K - 1 do
      if FS[I] > 1e-12 * Max(1.0, FS[0]) then Inc(FRank);
end;

function TCVTOOLSVD.Reconstruct: TCVTOOLFloatMap;
var
  I, J, K: Integer;
  V: Double;
begin
  Result := TCVTOOLFloatMap.Create;
  try
    Result.SetSize(FCols, FRows, 0);
    for I := 0 to FRows - 1 do
      for J := 0 to FCols - 1 do
        begin
          V := 0;
          for K := 0 to Min(FRows, FCols) - 1 do
              V := V + GetU(I, K) * GetS(K) * GetVt(K, J);
          Result.Value[J, I] := V;
        end;
  except
    DisposeObject(Result);
    raise;
  end;
end;

function TCVTOOLSVD.GetU(const Row, Col: Integer): Double;
begin
  Result := FU[Row * Min(FRows, FCols) + Col];
end;

function TCVTOOLSVD.GetS(const I: Integer): Double;
begin
  Result := FS[I];
end;

function TCVTOOLSVD.GetVt(const Row, Col: Integer): Double;
begin
  Result := FVt[Row * FCols + Col];
end;

function SolveLinearSystem(const A, B: TCVTOOLFloatMap;
  const X: TCVTOOLFloatMap): Boolean;
var
  N, I, J, K, Pivot: Integer;
  M: TCVTOOLDoubleArray;
  Factor, Tmp, Sum: Double;
begin
  if (A = nil) or (B = nil) or (X = nil) then
      raise EArgumentException.Create('solve: matrix argument is nil');
  N := A.Height;
  if (A.Width <> N) or (B.Height <> N) or (B.Width <> 1) then
      raise EArgumentException.Create('solve: expected square A and N x 1 B');
  SetLength(M, N * (N + 1));
  for I := 0 to N - 1 do
    begin
      for J := 0 to N - 1 do
          M[I * (N + 1) + J] := MatrixValue(A, I, J);
      M[I * (N + 1) + N] := MatrixValue(B, I, 0);
    end;

  for K := 0 to N - 1 do
    begin
      Pivot := K;
      for I := K + 1 to N - 1 do
        if Abs(M[I * (N + 1) + K]) > Abs(M[Pivot * (N + 1) + K]) then
            Pivot := I;
      if Abs(M[Pivot * (N + 1) + K]) < 1e-14 then
        begin
          Result := False;
          Exit;
        end;
      if Pivot <> K then
        for J := 0 to N do
          begin
            Tmp := M[K * (N + 1) + J];
            M[K * (N + 1) + J] := M[Pivot * (N + 1) + J];
            M[Pivot * (N + 1) + J] := Tmp;
          end;
      Factor := M[K * (N + 1) + K];
      for J := K to N do
          M[K * (N + 1) + J] := M[K * (N + 1) + J] / Factor;
      for I := 0 to N - 1 do
        if I <> K then
          begin
            Factor := M[I * (N + 1) + K];
            if Abs(Factor) > 0 then
              for J := K to N do
                  M[I * (N + 1) + J] := M[I * (N + 1) + J]
                    - Factor * M[K * (N + 1) + J];
          end;
    end;

  X.SetSize(1, N, 0);
  for I := 0 to N - 1 do
      X.Value[0, I] := M[I * (N + 1) + N];
  Result := True;
end;

function InvertMatrix(const A, Inv: TCVTOOLFloatMap): Boolean;
var
  N, I, J, K, Pivot: Integer;
  M: TCVTOOLDoubleArray;
  Factor, Tmp: Double;
begin
  if (A = nil) or (Inv = nil) then
      raise EArgumentException.Create('invert: matrix argument is nil');
  N := A.Height;
  if A.Width <> N then
      raise EArgumentException.Create('invert: matrix must be square');
  SetLength(M, N * 2 * N);
  for I := 0 to N - 1 do
    for J := 0 to N - 1 do
      begin
        M[I * 2 * N + J] := MatrixValue(A, I, J);
        if I = J then M[I * 2 * N + N + J] := 1
        else M[I * 2 * N + N + J] := 0;
      end;

  for K := 0 to N - 1 do
    begin
      Pivot := K;
      for I := K + 1 to N - 1 do
        if Abs(M[I * 2 * N + K]) > Abs(M[Pivot * 2 * N + K]) then
            Pivot := I;
      if Abs(M[Pivot * 2 * N + K]) < 1e-14 then
        begin
          Result := False;
          Exit;
        end;
      if Pivot <> K then
        for J := 0 to 2 * N - 1 do
          begin
            Tmp := M[K * 2 * N + J];
            M[K * 2 * N + J] := M[Pivot * 2 * N + J];
            M[Pivot * 2 * N + J] := Tmp;
          end;
      Factor := M[K * 2 * N + K];
      for J := 0 to 2 * N - 1 do
          M[K * 2 * N + J] := M[K * 2 * N + J] / Factor;
      for I := 0 to N - 1 do
        if I <> K then
          begin
            Factor := M[I * 2 * N + K];
            if Abs(Factor) > 0 then
              for J := 0 to 2 * N - 1 do
                  M[I * 2 * N + J] := M[I * 2 * N + J]
                    - Factor * M[K * 2 * N + J];
          end;
    end;

  Inv.SetSize(N, N, 0);
  for I := 0 to N - 1 do
    for J := 0 to N - 1 do
        Inv.Value[J, I] := M[I * 2 * N + N + J];
  Result := True;
end;

end.
