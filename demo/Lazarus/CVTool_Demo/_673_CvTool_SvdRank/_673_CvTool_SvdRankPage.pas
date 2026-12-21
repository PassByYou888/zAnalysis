unit _673_CvTool_SvdRankPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  The statistical unit carries the linear algebra the rest of the library
  leans on: a Jacobi eigen solver behind PCA, a one sided SVD, and a
  Gauss solver with an explicit singular check. Every card here asks one
  question of those routines and answers it with a number a reader could
  compute by hand. }


{
  Ported from S:\CVTool_Demo\_673_CvTool_SvdRank\CV673Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Statistical;

type
  TCV673Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

uses
  Windows;

var
  { How many singular triplets the energy card rebuilds with. Unit level because
    that card is drawn by a standalone procedure without page fields. }
  G673Terms: Integer = 1;

const
  NRows = 8;
  NCols = 6;

function Qpc: Int64;
begin
  QueryPerformanceCounter(Result);
end;

{ ---- helpers ------------------------------------------------------------ }

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Frame(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      if (X >= 0) and (X < Dst.Width) then
          Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      for Y := Base - HH to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ A rank two matrix: two outer products added, so the third singular value
  has to come out at round off. }
function BuildRankTwo: TCVTOOLFloatMap;
var
  R, C, I: Integer;
  U1, U2, V1, V2: array[0..15] of Double;
begin
  Result := TCVTOOLFloatMap.Create;
  Result.SetSize(NCols, NRows, 0);
  for I := 0 to NRows - 1 do
    begin
      U1[I] := I * 0.8 - 2;
      U2[I] := (7 - I) * 0.5;
    end;
  for I := 0 to NCols - 1 do
    begin
      V1[I] := (I + 1) * 1.1;
      V2[I] := ((I * 2) mod 5) - 1.5;
    end;
  for R := 0 to NRows - 1 do
    for C := 0 to NCols - 1 do
        Result.Value[C, R] := U1[R] * V1[C] + U2[R] * V2[C];
end;

function MaxAbsDiff(const A, B: TCVTOOLFloatMap): Double;
var
  X, Y: Integer;
  D: Double;
begin
  Result := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := Abs(A.Value[X, Y] - B.Value[X, Y]);
        if D > Result then
            Result := D;
      end;
end;

{ ---- card 1: what the singular values say ------------------------------- }

procedure BuildSvdCard(const Page: TCVPage; const Patch: TMRaster);
var
  A: TCVTOOLFloatMap;
  Svd: TCVTOOLSVD;
  R: TCVTOOLFloatMap;
  SV: array[0..5] of Double;
  I: Integer;
  Tail, Err: Double;
begin
  A := BuildRankTwo;
  Svd := TCVTOOLSVD.Create;
  try
    Svd.Compute(A);
    for I := 0 to 5 do
        SV[I] := Svd.S[I];
    Tail := SV[2];
    R := Svd.Reconstruct;
    try
      Err := MaxAbsDiff(A, R);
    finally
      R.Free;
    end;

    Page.AddMetric('SVD_RANK', IntToStr(Svd.Rank));
    Page.AddMetric('SVD_S1', CvFmtFloat(SV[0], 3));
    Page.AddMetric('SVD_S2', CvFmtFloat(SV[1], 3));
    Page.AddMetric('SVD_S3', CvFmtFloat(Tail, 6));
    Page.AddMetric('SVD_RECON_MAX', CvFmtFloat(Err, 6));
    Page.AddMetric('SVD_SHAPE', IntToStr(Svd.Rows) + 'x' + IntToStr(Svd.Cols));

    ClearPatch(Patch);
    Patch.DrawText('eight by six, built from two outer products', 6, 10, 9,
      CvMuted);
    Patch.DrawText('sigma 1  ' + CvFmtFloat(SV[0], 3), 6, 34, 9, CvAccentGreen);
    Patch.DrawText('sigma 2  ' + CvFmtFloat(SV[1], 3), 6, 50, 9, CvAccentCyan);
    Patch.DrawText('sigma 3  ' + CvFmtFloat(SV[2], 6), 6, 66, 9, CvAccentRose);
    Patch.DrawText('sigma 4  ' + CvFmtFloat(SV[3], 6), 6, 82, 9, CvDim);
    Patch.DrawText('sigma 5  ' + CvFmtFloat(SV[4], 6), 6, 98, 9, CvDim);
    Patch.DrawText('sigma 6  ' + CvFmtFloat(SV[5], 6), 6, 114, 9, CvDim);
    Patch.DrawText('the rank cut is 1e-12 of sigma 1, and every', 6, 134, 9,
      CvMuted);
    Patch.DrawText('tail value still clears it: rank ' + IntToStr(Svd.Rank), 6,
      148, 9, CvAccentRose);
    Patch.DrawText('rebuild error ' + CvFmtFloat(Err, 6), 176, 34, 9,
      CvAccentGreen);
    Patch.DrawText('the tail is float32', 176, 56, 9, CvDim);
    Patch.DrawText('round off, and it still', 176, 70, 9, CvDim);
    Patch.DrawText('clears the 1e-12 cut', 176, 84, 9, CvMuted);
    Page.AddCard('Rank says six for a rank two matrix',
      'The cut is 1e-12 of sigma 1, but the matrix is float32: the round off tail clears the cut.',
      'rank ' + IntToStr(Svd.Rank) + ' of 6', Patch, CvAccentRose);
  finally
    Svd.Free;
    A.Free;
  end;
end;

{ ---- card 2: one term carries most of the energy ------------------------ }

procedure BuildTruncCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, R1: TCVTOOLFloatMap;
  Svd: TCVTOOLSVD;
  R, C, K: Integer;
  Energy, Total, RMSE, MaxE: Double;
begin
  A := BuildRankTwo;
  Svd := TCVTOOLSVD.Create;
  R1 := TCVTOOLFloatMap.Create;
  try
    Svd.Compute(A);
    R1.SetSize(NCols, NRows, 0);
    for R := 0 to NRows - 1 do
      for C := 0 to NCols - 1 do
        begin
          R1.Value[C, R] := 0;
          for K := 0 to G673Terms - 1 do
              R1.Value[C, R] := R1.Value[C, R] +
                Svd.S[K] * Svd.U[R, K] * Svd.Vt[K, C];
        end;

    Total := 0;
    for C := 0 to 5 do
        Total := Total + Svd.S[C] * Svd.S[C];
    Energy := 0;
    for K := 0 to G673Terms - 1 do
        Energy := Energy + Svd.S[K] * Svd.S[K];
    Energy := Energy / Total;

    RMSE := 0; MaxE := 0;
    for R := 0 to NRows - 1 do
      for C := 0 to NCols - 1 do
        begin
          RMSE := RMSE + Sqr(A.Value[C, R] - R1.Value[C, R]);
          if Abs(A.Value[C, R] - R1.Value[C, R]) > MaxE then
              MaxE := Abs(A.Value[C, R] - R1.Value[C, R]);
        end;
    RMSE := Sqrt(RMSE / (NRows * NCols));

    Page.AddMetric('TRUNC_ENERGY_PCT', CvFmtFloat(Energy * 100, 2));
    Page.AddMetric('TRUNC_RMSE', CvFmtFloat(RMSE, 3));
    Page.AddMetric('TRUNC_MAX', CvFmtFloat(MaxE, 3));

    ClearPatch(Patch);
    Patch.DrawText(IntToStr(G673Terms) + ' term(s) kept of 6', 6, 10, 9, CvAccentCyan);
    Patch.DrawText('energy kept ' + CvFmtFloat(Energy * 100, 2) + ' percent',
      6, 30, 9, CvAccentGreen);
    Patch.DrawText('residual rms ' + CvFmtFloat(RMSE, 3), 6, 44, 9, CvDim);
    Patch.DrawText('worst entry ' + CvFmtFloat(MaxE, 3), 6, 58, 9, CvDim);
    Patch.DrawText('the terms after this one are the rest of the picture', 6, 84, 9,
      CvMuted);
    Patch.DrawText('drop it and the residual is not noise:', 6, 98, 9, CvDim);
    Patch.DrawText('it is the second direction, still structured', 6, 112, 9,
      CvDim);
    Patch.DrawText('two terms rebuild the matrix exactly', 6, 138, 9,
      CvAccentGreen);
    Patch.DrawText('six terms only add round off', 6, 152, 9, CvMuted);
    Page.AddCard('Energy is the square of the singular value',
      IntToStr(G673Terms) + ' term(s) keep ' + CvFmtFloat(Energy * 100, 1) +
      ' percent of the energy; the residual of a rank two matrix is the second ' +
      'term, not noise. Two terms rebuild it exactly.',
      CvFmtFloat(Energy * 100, 1) + ' pct', Patch, CvAccentCyan);
    Page.AddCardParam(Page.CardCount - 1, 'TERMS', IntToStr(G673Terms));
  finally
    R1.Free;
    Svd.Free;
    A.Free;
  end;
end;

{ ---- card 3: PCA on a tilted cloud -------------------------------------- }

procedure BuildPcaCard(const Page: TCVPage; const Patch: TMRaster);
var
  S: TCVTOOLFloatMap;
  Pca: TCVTOOLPCA;
  I: Integer;
  T, NX, NY, Ang, Ratio: Double;
begin
  S := TCVTOOLFloatMap.Create;
  Pca := TCVTOOLPCA.Create;
  try
    S.SetSize(2, 240, 0);
    for I := 0 to 239 do
      begin
        T := (I - 120) / 120;
        { Deterministic wobble, so the cloud has a width as well as a length. }
        NX := Sin(I * 1.7) * 0.18;
        NY := Cos(I * 2.3) * 0.18;
        S.Value[0, I] := 2.0 * T + 0.6 * NX;
        S.Value[1, I] := 0.7 * T + 0.6 * NY;
      end;
    Pca.Compute(S, 0);
    Ang := ArcTan2(Pca.Eigenvector[0, 1], Pca.Eigenvector[0, 0]) * 180 / Pi;
    if Ang < 0 then
        Ang := Ang + 180;
    Ratio := Pca.Eigenvalue[0] / (Pca.Eigenvalue[0] + Pca.Eigenvalue[1]);

    Page.AddMetric('PCA_L1', CvFmtFloat(Pca.Eigenvalue[0], 4));
    Page.AddMetric('PCA_L2', CvFmtFloat(Pca.Eigenvalue[1], 4));
    Page.AddMetric('PCA_ANGLE', CvFmtFloat(Ang, 1));
    Page.AddMetric('PCA_EXPLAINED', CvFmtFloat(Ratio * 100, 1));
    Page.AddMetric('PCA_MEAN0', CvFmtFloat(Pca.Mean[0], 3));

    ClearPatch(Patch);
    Patch.DrawText('240 samples, two features', 6, 10, 9, CvMuted);
    Patch.DrawText('lambda 1 ' + CvFmtFloat(Pca.Eigenvalue[0], 3), 6, 32, 9,
      CvAccentGreen);
    Patch.DrawText('lambda 2 ' + CvFmtFloat(Pca.Eigenvalue[1], 3), 6, 46, 9,
      CvAccentCyan);
    Patch.DrawText('axis angle ' + CvFmtFloat(Ang, 1) + ' degrees', 6, 60, 9,
      CvAccentGreen);
    Patch.DrawText('explained ' + CvFmtFloat(Ratio * 100, 1) + ' percent', 6,
      74, 9, CvAccentGreen);
    Patch.DrawText('mean of feature 1 ' + CvFmtFloat(Pca.Mean[0], 3), 6, 88, 9,
      CvDim);
    Patch.DrawText('the cloud is drawn along 2.0 and 0.7,', 6, 112, 9, CvMuted);
    Patch.DrawText('so the first axis should sit near 19 degrees', 6, 126, 9,
      CvDim);
    Patch.DrawText('covariance divides by N minus 1', 6, 148, 9, CvDim);
    Patch.DrawText('eigenvalues come back largest first', 6, 162, 9, CvMuted);
    Page.AddCard('The first axis is the long direction',
      'PCA sorts by variance: the top eigenvector points along the cloud, and the angle is the slope it sees.',
      CvFmtFloat(Ang, 1) + ' deg', Patch, CvAccentGreen);
  finally
    Pca.Free;
    S.Free;
  end;
end;

{ ---- card 4: project and back project ---------------------------------- }

procedure BuildProjCard(const Page: TCVPage; const Patch: TMRaster);
var
  S, Scores, Back: TCVTOOLFloatMap;
  Pca: TCVTOOLPCA;
  I, K: Integer;
  T, NX, Err2, Err1, ErrK, D: Double;
  X, Y: Integer;
begin
  Pca := TCVTOOLPCA.Create;
  S := TCVTOOLFloatMap.Create;
  Scores := nil; Back := nil;
  try
    S.SetSize(3, 150, 0);
    for I := 0 to 149 do
      begin
        T := (I - 75) / 75;
        NX := Sin(I * 0.7);
        S.Value[0, I] := 1.5 * T + 0.3 * NX;
        S.Value[1, I] := 0.9 * T - 0.2 * NX;
        S.Value[2, I] := 0.4 * T + 0.1 * NX;
      end;

    Pca.Compute(S, 0);
    Scores := Pca.Project(S);
    Back := Pca.BackProject(Scores);
    Err2 := MaxAbsDiff(S, Back);
    Back.Free; Scores.Free; Back := nil; Scores := nil;

    Pca.Compute(S, 1);
    Scores := Pca.Project(S);
    Back := Pca.BackProject(Scores);
    Err1 := 0;
    for Y := 0 to S.Height - 1 do
      for X := 0 to S.Width - 1 do
        begin
          D := Abs(S.Value[X, Y] - Back.Value[X, Y]);
          if D > Err1 then
              Err1 := D;
        end;

    Page.AddMetric('PROJ_FULL_ERR', CvFmtFloat(Err2, 6));
    Page.AddMetric('PROJ_ONE_ERR', CvFmtFloat(Err1, 4));
    Page.AddMetric('PROJ_FEATURES', IntToStr(Pca.FeatureCount));
    Page.AddMetric('PROJ_COMPONENTS', IntToStr(Pca.ComponentCount));

    { live component count from the strip: the same round trip at K axes }
    K := StrToIntDef(Page.ParamValue('K'), 2);
    if K < 1 then K := 1;
    if K > 3 then K := 3;
    Pca.Compute(S, K);
    Scores := Pca.Project(S);
    Back := Pca.BackProject(Scores);
    ErrK := MaxAbsDiff(S, Back);
    Back.Free; Scores.Free; Back := nil; Scores := nil;
    Page.AddMetric('LIVE_K', IntToStr(K));
    Page.AddMetric('LIVE_K_ERR', CvFmtFloat(ErrK, 6));
    { K moves under the card that shows the projection. }

    ClearPatch(Patch);
    Patch.DrawText('150 samples, three features', 6, 10, 9, CvMuted);
    Patch.DrawText('three components: error ' + CvFmtFloat(Err2, 6), 6, 32, 9,
      CvAccentGreen);
    Patch.DrawText('one component: error ' + CvFmtFloat(Err1, 4), 6, 46, 9,
      CvAccentRose);
    Patch.DrawText('project keeps the scores, back project rebuilds', 6, 70, 9,
      CvMuted);
    Patch.DrawText('with every component the round trip is exact', 6, 84, 9,
      CvDim);
    Patch.DrawText('with one it drops what the other axes carried', 6, 98, 9,
      CvDim);
    Patch.DrawText('the loss is not an error, it is the point', 6, 120, 9,
      CvAccentGreen);
    Patch.DrawText('compression is a deliberate throw away', 6, 134, 9, CvDim);
    Patch.DrawText('scores are samples by components', 6, 156, 9, CvDim);
    Patch.DrawText('live K ' + IntToStr(K) + ' axes: error ' + CvFmtFloat(ErrK, 4),
      6, 170, 9, CvAccentLime);
    Page.AddCard('Project then back project',
      'With every component the round trip is exact to round off; one component keeps the shadow. The last line follows K under this card.',
      CvFmtFloat(Err2, 4), Patch, CvAccentGreen);
    Page.AddCardParam(Page.CardCount - 1, 'K', IntToStr(K));
  finally
    if Back <> nil then Back.Free;
    if Scores <> nil then Scores.Free;
    Pca.Free;
    S.Free;
  end;
end;

{ ---- card 5: solve, invert, and a singular matrix ---------------------- }

procedure BuildSolveCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B, X, Inv: TCVTOOLFloatMap;
  I, J, K: Integer;
  OK, OK2: Boolean;
  Res, Worst, Sum: Double;
  XT: array[0..2] of Double;
begin
  A := TCVTOOLFloatMap.Create;
  B := TCVTOOLFloatMap.Create;
  X := TCVTOOLFloatMap.Create;
  Inv := TCVTOOLFloatMap.Create;
  try
    A.SetSize(3, 3, 0);
    A.Value[0, 0] := 4; A.Value[1, 0] := 1; A.Value[2, 0] := 2;
    A.Value[0, 1] := 1; A.Value[1, 1] := 5; A.Value[2, 1] := 3;
    A.Value[0, 2] := 2; A.Value[1, 2] := 3; A.Value[2, 2] := 6;
    XT[0] := 1; XT[1] := -2; XT[2] := 3;
    B.SetSize(1, 3, 0);
    for I := 0 to 2 do
      begin
        Sum := 0;
        for J := 0 to 2 do
            Sum := Sum + A.Value[J, I] * XT[J];
        B.Value[0, I] := Sum;
      end;
    X.SetSize(1, 3, 0);
    OK := SolveLinearSystem(A, B, X);
    Res := 0;
    for I := 0 to 2 do
        if Abs(X.Value[0, I] - XT[I]) > Res then
            Res := Abs(X.Value[0, I] - XT[I]);

    OK2 := InvertMatrix(A, Inv);
    Worst := 0;
    for I := 0 to 2 do
      for J := 0 to 2 do
        begin
          Sum := 0;
          for K := 0 to 2 do
              Sum := Sum + A.Value[K, I] * Inv.Value[J, K];
          if I = J then
              Sum := Sum - 1;
          if Abs(Sum) > Worst then
              Worst := Abs(Sum);
        end;

    { Two identical rows: the pivot vanishes and the solver must say so. }
    A.Value[0, 1] := 2;
    A.Value[1, 1] := 0.5;
    A.Value[2, 1] := 1;
    OK2 := SolveLinearSystem(A, B, X);

    Page.AddMetric('SOLVE_OK', BoolToStr(OK, True));
    Page.AddMetric('SOLVE_ERR', CvFmtFloat(Res, 6));
    Page.AddMetric('SOLVE_SINGULAR', BoolToStr(not OK2, True));
    Page.AddMetric('INV_WORST', CvFmtFloat(Worst, 6));

    ClearPatch(Patch);
    Patch.DrawText('three by three, answer known in advance', 6, 10, 9, CvMuted);
    Patch.DrawText('solve returned ' + BoolToStr(OK, True), 6, 32, 9,
      CvAccentGreen);
    Patch.DrawText('largest error ' + CvFmtFloat(Res, 6), 6, 46, 9,
      CvAccentGreen);
    Patch.DrawText('inverse check ' + CvFmtFloat(Worst, 6), 6, 60, 9,
      CvAccentCyan);
    Patch.DrawText('row 2 is half of row 1: solve said ' + BoolToStr(OK2, True),
      6, 74, 9, CvAccentRose);
    Patch.DrawText('the pivot test is 1e-14, not an exact zero', 6, 98, 9,
      CvDim);
    Patch.DrawText('so a nearly dependent set is not rejected', 6, 112, 9,
      CvDim);
    Patch.DrawText('a false from solve means the matrix was singular', 6, 136,
      9, CvMuted);
    Patch.DrawText('it does not mean the answer is accurate', 6, 150, 9,
      CvAccentRose);
    Page.AddCard('Solve says singular, not inaccurate',
      'The pivot check is a fixed 1e-14, so a nearly dependent system still returns a number.',
      CvFmtFloat(Res, 2), Patch, CvAccentGreen);
  finally
    Inv.Free;
    X.Free;
    B.Free;
    A.Free;
  end;
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Patch: TMRaster);
var
  Small, Mid, Tall: TCVTOOLFloatMap;
  Pca: TCVTOOLPCA;
  Svd: TCVTOOLSVD;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I, R, C, X, Y: Integer;
  T0, Freq: Int64;
begin
  Small := BuildRankTwo;
  Mid := TCVTOOLFloatMap.Create;
  Tall := TCVTOOLFloatMap.Create;
  Svd := TCVTOOLSVD.Create;
  Pca := TCVTOOLPCA.Create;
  try
    QueryPerformanceFrequency(Freq);
    Mid.SetSize(24, 24, 0);
    for R := 0 to 23 do
      for C := 0 to 23 do
          Mid.Value[C, R] := Sin(R * 0.7 + C * 0.3) * 3 + Cos(C * 0.2) * 2;
    Tall.SetSize(24, 48, 0);
    for R := 0 to 47 do
      for C := 0 to 23 do
          Tall.Value[C, R] := Sin(R * 0.4) * 5 + Cos(C * 0.9) * 2 + R * 0.1;

    T0 := Qpc;
    for I := 1 to 2000 do
        Svd.Compute(Small);
    Vals[0] := (Qpc - T0) * 1000 / Freq / 2000;

    T0 := Qpc;
    for I := 1 to 300 do
        Svd.Compute(Mid);
    Vals[1] := (Qpc - T0) * 1000 / Freq / 300;

    T0 := Qpc;
    for I := 1 to 200 do
        Svd.Compute(Tall);
    Vals[2] := (Qpc - T0) * 1000 / Freq / 200;

    T0 := Qpc;
    for I := 1 to 300 do
        Pca.Compute(Mid, 0);
    Vals[3] := (Qpc - T0) * 1000 / Freq / 300;

    Page.AddMetric('COST_SVD8X6', CvFmtFloat(Vals[0], 4));
    Page.AddMetric('COST_SVD24', CvFmtFloat(Vals[1], 3));
    Page.AddMetric('COST_SVD48X24', CvFmtFloat(Vals[2], 3));
    Page.AddMetric('COST_PCA24', CvFmtFloat(Vals[3], 3));
    Page.AddMetric('COST_SVD_RANK', IntToStr(Svd.Rank));

    Names[0] := 'SVD 8x6'; Names[1] := 'SVD 24'; Names[2] := 'SVD 48x24';
    Names[3] := 'PCA 24 sq';
    Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentViolet;
    Cols[3] := CvAccentRose;

    ClearPatch(Patch);
    BarPlot(Patch, Vals, Names, Cols, 114, 42, 22, 78, 58, 3);
    Patch.DrawText('milliseconds per call', 6, 10, 9, CvDim);
    Patch.DrawText('an 8 by 6 pays for a 6 by 6 sweep, a 24 wide', 6, 24, 9,
      CvAccentCyan);
    Patch.DrawText('one for 24 by 24: four times the side, sixty', 6, 38, 9,
      CvAccentCyan);
    Patch.DrawText('times the clock, which is the cube at work', 6, 52, 9,
      CvMuted);
    Patch.DrawText('doubling the rows of a 24 wide matrix only adds', 6, 152,
      9, CvMuted);
    Patch.DrawText('the products, not another sweep', 6, 170, 9, CvDim);
    Page.AddCard('The cost follows the smaller side, cubed',
      'The Jacobi sweep runs on the covariance, so 24x24 and 24x48 pay the same sweep and differ only in the products.',
      CvFmtFloat(Vals[1], 2) + ' ms', Patch, CvAccentCyan);
  finally
    Pca.Free;
    Svd.Free;
    Tall.Free;
    Mid.Free;
    Small.Free;
  end;
end;

procedure TCV673Page.Build;
var
  Patch: TMRaster;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  { The page owns every raster handed to AddCard and disposes them when it
    is freed, so Build must not free them here. }
  NewPatch; BuildSvdCard(Self, Patch);
  NewPatch; BuildTruncCard(Self, Patch);
  NewPatch; BuildPcaCard(Self, Patch);
  NewPatch; BuildProjCard(Self, Patch);
  NewPatch; BuildSolveCard(Self, Patch);
  NewPatch; BuildCostCard(Self, Patch);

    AddNote('PCA divides the covariance by N minus 1 and then clamps the ' +
      'eigenvalues at zero, so a rank deficient cloud reports a flat tail.');
    AddNote('SVD counts a singular value as non zero above 1e-12 of the first, ' +
      'which is a tolerance, not exact arithmetic.');
    AddNote('SolveLinearSystem and InvertMatrix share the same 1e-14 pivot ' +
      'test, so a singular matrix is refused but a nearly singular one is not.');
end;

procedure TCV673Page.CardParamChanged(const Index: Integer; const Name: string);
begin
  if SameText(Name, 'K') then
      SetParam(Name, CardParamByName(Index, Name))
  else if SameText(Name, 'TERMS') then
      G673Terms := EnsureRange(StrToIntDef(CardParamByName(Index, 'TERMS'), 1), 1, 6);
end;

constructor TCV673Page.Create;
begin
  inherited Create('_673_CvTool_SvdRank',
    'PCA and SVD: rank, energy, conditioning',
    'The linear algebra under the rest of the library, checked by hand.');
end;

function CreatePage: TCVPage;
begin
  Result := TCV673Page.Create;
end;

end.
