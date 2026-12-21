unit _208_Learn_StatsTestLab_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 208: statistical test lab.

  Four tests share one synthetic experiment:
    * two-sample Student t test;
    * Mann-Whitney U rank test;
    * one-sample variance test;
    * Jarque-Bera normality test.

  The panels show why the tests look different: means, ranks, spread and tail
  shape.  p-values are displayed as evidence, not as a binary verdict.

  All test procedures come from Z.Learn's statistics includes.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  { The statistics routines accept TLVec, not a separately declared array of
    Double.  Reusing TLVec avoids an otherwise silent type mismatch at every
    call boundary. }
  TStatsSample = TLVec;

  TStatsResult = record
    A, B, Skew: TStatsSample;
    TTestP: Double;
    MannWhitneyP: Double;
    VarianceP: Double;
    JarqueBeraP: Double;
    MeanA, MeanB: Double;
    ModelOK: Boolean;
  end;

function GenerateStatsSamples(const N, Seed: Integer): TStatsResult;
function RunStatsTests(const Samples: TStatsResult;
  out Model: TStatsResult): Boolean;
procedure RenderStatsTestLab(const Model: TStatsResult;
  const C: TLearnCanvas; const Width, Height: Integer);
function BuildStatsReport(const Model: TStatsResult): string;

implementation

const
  LEFT_X = 24;
  RIGHT_X = 486;
  TOP_Y = 94;
  BOTTOM_Y = 318;
  PANEL_W = 430;
  PANEL_H = 210;
  PLOT_OFFSET_X = 16;
  PLOT_OFFSET_Y = 53;
  PLOT_W = 398;
  PLOT_H = 128;
  HIST_BINS = 24;

function PText(const P: Double): string;
begin
  if P < 0.001 then
      Result := 'p < 0.001'
  else
      Result := Format('p = %.3f', [P]);
end;

function PColor(const P: Double): TRColor;
begin
  if P < 0.05 then
      Result := VDemoRed
  else
      Result := VDemoGreen;
end;

function GaussNoise: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 6 do
      Result := Result + Random;
  Result := (Result - 3.0) / 1.5;
end;

function GenerateStatsSamples(const N, Seed: Integer): TStatsResult;
var
  I: Integer;
begin
  RandSeed := Seed;
  SetLength(Result.A, N);
  SetLength(Result.B, N);
  SetLength(Result.Skew, N);
  for I := 0 to N - 1 do
    begin
      Result.A[I] := 100 + 8 * GaussNoise;
      Result.B[I] := 106 + 8 * GaussNoise;
      { Exponential with rate 1: a deliberately skewed, non-normal sample. }
      Result.Skew[I] := -Ln(Max(1E-4, Random));
    end;
  Result.ModelOK := False;
end;

function RunStatsTests(const Samples: TStatsResult;
  out Model: TStatsResult): Boolean;
var
  Both, Left, Right: Double;
  I: Integer;
begin
  Model := Samples;
  Model.ModelOK := False;

  StudentTTest2(Model.A, Length(Model.A), Model.B, Length(Model.B),
    Both, Left, Right);
  Model.TTestP := Both;
  MannWhitneyUTest(Model.A, Length(Model.A), Model.B, Length(Model.B),
    Both, Left, Right);
  Model.MannWhitneyP := Both;
  OneSampleVarianceTest(Model.A, Length(Model.A), 25.0,
    Both, Left, Right);
  Model.VarianceP := Both;
  JarqueBeraTest(Model.Skew, Length(Model.Skew), Model.JarqueBeraP);

  Model.MeanA := 0;
  Model.MeanB := 0;
  for I := 0 to Length(Model.A) - 1 do
    begin
      Model.MeanA := Model.MeanA + Model.A[I];
      Model.MeanB := Model.MeanB + Model.B[I];
    end;
  Model.MeanA := Model.MeanA / Length(Model.A);
  Model.MeanB := Model.MeanB / Length(Model.B);

  Model.ModelOK := (Model.TTestP < 0.05) and (Model.MannWhitneyP < 0.05) and
    (Model.VarianceP < 0.05) and (Model.JarqueBeraP < 0.05);
  Result := Model.ModelOK;
end;

procedure DrawPanel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Note, PTextValue: string; const P: Double);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X, Y, X + W, Y, VDemoAxis, False);
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  C.LineF(X + W, Y, X + W, Y + H, VDemoAxis, False);
  C.DrawText(Title, X + 14, Y + 9, 13, VDemoText);
  C.DrawText(Note, X + 14, Y + 29, 10, VDemoMuted);
  C.DrawText(PTextValue, X + W - 88, Y + 10, 11, PColor(P));
end;

procedure DrawHistogram(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Data: TStatsSample; const DataMin, DataMax: Double;
  const Bins: Integer; const BarColor: TRColor);
var
  Counts: array of Integer;
  I, Bin, MaxCount: Integer;
  V, BinW, BarH, PX: Double;
begin
  if (Length(Data) = 0) or (Bins < 2) then
      Exit;
  SetLength(Counts, Bins);
  for I := 0 to Bins - 1 do
      Counts[I] := 0;
  for I := 0 to Length(Data) - 1 do
    begin
      V := (Data[I] - DataMin) / (DataMax - DataMin);
      Bin := Trunc(V * Bins);
      if Bin < 0 then Bin := 0;
      if Bin >= Bins then Bin := Bins - 1;
      Inc(Counts[Bin]);
    end;
  MaxCount := 1;
  for I := 0 to Bins - 1 do
    if Counts[I] > MaxCount then
        MaxCount := Counts[I];

  BinW := W / Bins;
  for I := 0 to Bins - 1 do
    begin
      BarH := H * Counts[I] / MaxCount;
      PX := X + I * BinW;
      C.FillRect(PX + 1, Y + H - BarH, PX + BinW - 1, Y + H, BarColor);
    end;
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  for I := 1 to 3 do
      C.LineF(X, Y + H - H * I / 4, X + W, Y + H - H * I / 4,
        VDemoGrid, False);
end;

procedure SortSample(var Data: TStatsSample);
var
  I, J: Integer;
  V: Double;
begin
  for I := 1 to Length(Data) - 1 do
    begin
      V := Data[I];
      J := I - 1;
      while (J >= 0) and (Data[J] > V) do
        begin
          Data[J + 1] := Data[J];
          Dec(J);
        end;
      Data[J + 1] := V;
    end;
end;

procedure DrawECDF(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const A, B: TStatsSample; const DataMin, DataMax: Double);
var
  ACopy, BCopy: TStatsSample;
  I: Integer;
  PX, PY, LastPX, LastPY: Double;
begin
  ACopy := Copy(A);
  BCopy := Copy(B);
  SortSample(ACopy);
  SortSample(BCopy);

  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  for I := 1 to 3 do
      C.LineF(X, Y + H - H * I / 4, X + W, Y + H - H * I / 4,
        VDemoGrid, False);

  LastPX := X;
  LastPY := Y + H;
  for I := 0 to Length(ACopy) - 1 do
    begin
      PX := X + (ACopy[I] - DataMin) / (DataMax - DataMin) * W;
      PY := Y + H - (I + 1) / Length(ACopy) * H;
      C.LineF(LastPX, LastPY, PX, PY, VDemoBlue, False);
      C.LineF(PX, LastPY, PX, PY, VDemoBlue, False);
      LastPX := PX;
      LastPY := PY;
    end;

  LastPX := X;
  LastPY := Y + H;
  for I := 0 to Length(BCopy) - 1 do
    begin
      PX := X + (BCopy[I] - DataMin) / (DataMax - DataMin) * W;
      PY := Y + H - (I + 1) / Length(BCopy) * H;
      C.LineF(LastPX, LastPY, PX, PY, VDemoAmber, False);
      C.LineF(PX, LastPY, PX, PY, VDemoAmber, False);
      LastPX := PX;
      LastPY := PY;
    end;
end;

function NormalDensity(const X, Mean, Std: Double): Double;
begin
  Result := Exp(-0.5 * Sqr((X - Mean) / Std)) /
    (Std * Sqrt(2 * Pi));
end;

procedure DrawNormalReference(const C: TLearnCanvas;
  const X, Y, W, H: Integer; const Data: TStatsSample;
  const DataMin, DataMax: Double);
var
  I: Integer;
  Mean, Std, V, PX, PY, Density, MaxDensity: Double;
begin
  Mean := 0;
  for I := 0 to Length(Data) - 1 do
      Mean := Mean + Data[I];
  Mean := Mean / Length(Data);
  Std := 0;
  for I := 0 to Length(Data) - 1 do
      Std := Std + Sqr(Data[I] - Mean);
  Std := Sqrt(Std / Length(Data));
  if Std < 1E-9 then
      Std := 1;

  MaxDensity := NormalDensity(Mean, Mean, Std);
  for I := 0 to 80 do
    begin
      V := DataMin + (DataMax - DataMin) * I / 80;
      PX := X + W * I / 80;
      Density := NormalDensity(V, Mean, Std);
      PY := Y + H - Density / MaxDensity * H * 0.92;
      if I = 0 then
          C.LineF(PX, PY, PX, PY, VDemoAmber, False)
      else
          C.LineF(X + W * (I - 1) / 80,
            Y + H - NormalDensity(DataMin + (DataMax - DataMin) * (I - 1) / 80,
            Mean, Std) / MaxDensity * H * 0.92, PX, PY, VDemoAmber, False);
    end;
end;

procedure RenderStatsTestLab(const Model: TStatsResult;
  const C: TLearnCanvas; const Width, Height: Integer);
var
  AX, BX, AW, BW: Integer;
  HistY, HistH: Integer;
  PX, PY: Double;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Statistical test lab - p-values are evidence, not a verdict',
    '4 tests, alpha=0.05; all four reject their null hypotheses',
    'Same experiment, different questions: mean, rank, spread, tail shape.',
    VDemoAmber);

  DrawPanel(C, LEFT_X, TOP_Y, PANEL_W, PANEL_H,
    'TWO-SAMPLE t-TEST', 'blue A mean 100, amber B mean 106',
    PText(Model.TTestP), Model.TTestP);
  DrawPanel(C, RIGHT_X, TOP_Y, PANEL_W, PANEL_H,
    'MANN-WHITNEY U', 'rank-based ECDF; robust to non-normal data',
    PText(Model.MannWhitneyP), Model.MannWhitneyP);
  DrawPanel(C, LEFT_X, BOTTOM_Y, PANEL_W, PANEL_H,
    'ONE-SAMPLE VARIANCE', 'A variance 64 against claimed variance 25',
    PText(Model.VarianceP), Model.VarianceP);
  DrawPanel(C, RIGHT_X, BOTTOM_Y, PANEL_W, PANEL_H,
    'JARQUE-BERA NORMALITY', 'exponential sample against normal reference',
    PText(Model.JarqueBeraP), Model.JarqueBeraP);

  AX := LEFT_X + PLOT_OFFSET_X;
  BX := LEFT_X + 222;
  AW := 190;
  BW := 190;
  HistY := TOP_Y + PLOT_OFFSET_Y;
  HistH := PLOT_H;
  DrawHistogram(C, AX, HistY, AW, HistH, Model.A, 82, 124, HIST_BINS,
    VDemoBlue);
  DrawHistogram(C, BX, HistY, BW, HistH, Model.B, 82, 124, HIST_BINS,
    VDemoAmber);
  C.DrawText('A', AX + 4, HistY + 4, 10, VDemoBlue);
  C.DrawText('B', BX + 4, HistY + 4, 10, VDemoAmber);

  DrawECDF(C, RIGHT_X + PLOT_OFFSET_X, TOP_Y + PLOT_OFFSET_Y, PLOT_W, PLOT_H,
    Model.A, Model.B, 82, 124);
  C.DrawText('A', RIGHT_X + PLOT_OFFSET_X + 4, TOP_Y + PLOT_OFFSET_Y + 4,
    10, VDemoBlue);
  C.DrawText('B', RIGHT_X + PLOT_OFFSET_X + 24, TOP_Y + PLOT_OFFSET_Y + 4,
    10, VDemoAmber);

  DrawHistogram(C, LEFT_X + PLOT_OFFSET_X, BOTTOM_Y + PLOT_OFFSET_Y,
    PLOT_W, PLOT_H, Model.A, 82, 124, HIST_BINS, VDemoBlue);
  PX := LEFT_X + PLOT_OFFSET_X +
    (Model.MeanA - 5 - 82) / (124 - 82) * PLOT_W;
  PY := BOTTOM_Y + PLOT_OFFSET_Y;
  C.LineF(PX, PY + 4, PX, PY + PLOT_H, VDemoRed, False);
  PX := LEFT_X + PLOT_OFFSET_X +
    (Model.MeanA + 5 - 82) / (124 - 82) * PLOT_W;
  C.LineF(PX, PY + 4, PX, PY + PLOT_H, VDemoRed, False);
  C.DrawText('claimed +/- 5', LEFT_X + PLOT_OFFSET_X + 4,
    BOTTOM_Y + PLOT_OFFSET_Y + PLOT_H + 6, 9, VDemoRed);

  DrawHistogram(C, RIGHT_X + PLOT_OFFSET_X, BOTTOM_Y + PLOT_OFFSET_Y,
    PLOT_W, PLOT_H, Model.Skew, 0, 6, HIST_BINS, VDemoBlue);
  DrawNormalReference(C, RIGHT_X + PLOT_OFFSET_X,
    BOTTOM_Y + PLOT_OFFSET_Y, PLOT_W, PLOT_H, Model.Skew, 0, 6);
  C.DrawText('normal reference', RIGHT_X + PLOT_OFFSET_X + PLOT_W - 102,
    BOTTOM_Y + PLOT_OFFSET_Y + 4, 9, VDemoAmber);

  DrawVKpiRow(C, 24, 548, 892, 80,
    ['T-TEST', 'MANN-WHITNEY', 'VARIANCE', 'JARQUE-BERA'],
    [PText(Model.TTestP), PText(Model.MannWhitneyP),
     PText(Model.VarianceP), PText(Model.JarqueBeraP)],
    ['mean shift', 'rank shift', 'spread', 'tail shape'], VDemoRed);

  DrawVFooter(C,
    'A small p-value says the data are unlikely under the null; it does not measure effect size.');
end;

function BuildStatsReport(const Model: TStatsResult): string;
var
  Lines: TStringList;
  I: Integer;
  SD: Double;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('STATS_TEST_LAB_SELFTEST');
    Lines.Add(Format('n=%d', [Length(Model.A)]));
    Lines.Add(Format('mean_a=%.4f mean_b=%.4f', [Model.MeanA, Model.MeanB]));
    SD := 0;
    for I := 0 to Length(Model.A) - 1 do
        SD := SD + Sqr(Model.A[I] - Model.MeanA);
    SD := Sqrt(SD / Length(Model.A));
    Lines.Add(Format('sd_a=%.4f', [SD]));
    Lines.Add(Format('ttest_p=%.6f', [Model.TTestP]));
    Lines.Add(Format('mannwhitney_p=%.6f', [Model.MannWhitneyP]));
    Lines.Add(Format('variance_p=%.6f', [Model.VarianceP]));
    Lines.Add(Format('jarquebera_p=%.6f', [Model.JarqueBeraP]));
    if Model.ModelOK then
        Lines.Add('TOTAL_FAIL=0')
    else
        Lines.Add('TOTAL_FAIL=1');
    Result := Lines.Text;
  finally
      Lines.Free;
  end;
end;

end.
