unit _214_Learn_DistributionFit_Logic;

{ ------------------------------------------------------------------------------
  Demo 214: distribution fitting with a contaminated sample.

  A mostly normal sample is polluted by a few large positive outliers.  A
  normal fit and a grid-searched Student-t fit are compared with the empirical
  CDF, Kolmogorov-Smirnov distance and a normal QQ plot.  The t fit is expected
  to win because its tails absorb the outliers.
  ------------------------------------------------------------------------------ }

interface

uses
  System.SysUtils, System.Classes, System.Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TDistModel = record
    Sorted: TLVec;
    N: Integer;
    Mean, StdDev: Double;
    NormalMu, NormalSigma: Double;
    TLoc, TScale: Double;
    TDf: Integer;
    KSNormal, KST: Double;
    QQR: Double;
    ModelOK: Boolean;
  end;

function BuildDistributionFit(out Model: TDistModel): Boolean;
procedure RenderDistributionFit(const Model: TDistModel; const C: TLearnCanvas;
  const Width, Height: Integer);
function BuildDistributionReport(const Model: TDistModel): string;

implementation

const
  SAMPLE_N = 400;
  SAMPLE_SEED = 20261126;
  HIST_BINS = 24;
  LEFT_X = 20;
  LEFT_Y = 100;
  LEFT_W = 440;
  LEFT_H = 220;
  RIGHT_X = 480;
  RIGHT_Y = 100;
  RIGHT_W = 440;
  RIGHT_H = 220;
  QQ_X = 20;
  QQ_Y = 332;
  QQ_W = 440;
  QQ_H = 196;
  INFO_X = 480;
  INFO_Y = 332;
  INFO_W = 440;
  INFO_H = 196;

function GaussRandom: Double;
var
  U1, U2: Double;
begin
  U1 := Max(1e-12, Random);
  U2 := Random;
  Result := Sqrt(-2 * Ln(U1)) * Cos(2 * Pi * U2);
end;

procedure SortVector(var V: TLVec);
var
  I, J: Integer;
  T: Double;
begin
  for I := 1 to High(V) do
    begin
      T := V[I];
      J := I - 1;
      while (J >= 0) and (V[J] > T) do
        begin
          V[J + 1] := V[J];
          Dec(J);
        end;
      V[J + 1] := T;
    end;
end;

function NormalCDF(const X, Mu, Sigma: Double): Double;
begin
  if Sigma <= 0 then
      Result := 0.5
  else
      Result := NormalDistribution((X - Mu) / Sigma);
end;

function TCDF(const X, Loc, Scale: Double; const Df: Integer): Double;
begin
  if Scale <= 0 then
      Result := 0.5
  else
      Result := StudentTDistribution(Df, (X - Loc) / Scale);
end;

function EmpiricalCDF(const Sorted: TLVec; const X: Double): Double;
var
  Lo, Hi, Mid: Integer;
begin
  Lo := 0;
  Hi := Length(Sorted);
  while Lo < Hi do
    begin
      Mid := (Lo + Hi) div 2;
      if Sorted[Mid] <= X then
          Lo := Mid + 1
      else
          Hi := Mid;
    end;
  Result := Lo / Length(Sorted);
end;

function KSStat(const Sorted: TLVec; const IsT: Boolean;
  const Loc, Scale: Double; const Df: Integer): Double;
var
  I: Integer;
  CdfV, Diff: Double;
begin
  Result := 0;
  for I := 0 to High(Sorted) do
    begin
      if IsT then
          CdfV := TCDF(Sorted[I], Loc, Scale, Df)
      else
          CdfV := NormalCDF(Sorted[I], Loc, Scale);
      Diff := Abs((I + 1) / Length(Sorted) - CdfV);
      Result := Max(Result, Diff);
    end;
end;

function BuildDistributionFit(out Model: TDistModel): Boolean;
var
  Raw: TLVec;
  I, Df, BestDf: Integer;
  Sum, Sum2, V, Std, BestKS, KSTry, Scale: Double;
  MedianV, Q1, Q3, RobustSigma: Double;
begin
  Result := False;
  FillChar(Model, SizeOf(Model), 0);
  RandSeed := SAMPLE_SEED;
  SetLength(Raw, SAMPLE_N);
  Sum := 0;
  Sum2 := 0;
  for I := 0 to SAMPLE_N - 1 do
    begin
      V := 1.2 + 0.85 * GaussRandom;
      if (I mod 17) = 0 then
          V := V + 3.6;
      Raw[I] := V;
      Sum := Sum + V;
      Sum2 := Sum2 + Sqr(V);
    end;
  Model.N := SAMPLE_N;
  Model.Mean := Sum / SAMPLE_N;
  Std := Sqrt(Max(0, Sum2 / SAMPLE_N - Sqr(Model.Mean)));
  Model.StdDev := Std;
  Model.Sorted := DynamicArrayCopy(Raw);
  SortVector(Model.Sorted);

  Model.NormalMu := Model.Mean;
  Model.NormalSigma := Max(1e-6, Std);
  Model.KSNormal := KSStat(Model.Sorted, False, Model.NormalMu, Model.NormalSigma, 0);

  { The t location and scale must be robust to the contamination, otherwise the
    outliers inflate the scale and the heavy-tail advantage disappears. }
  MedianV := Model.Sorted[Model.N div 2];
  Q1 := Model.Sorted[Model.N div 4];
  Q3 := Model.Sorted[(3 * Model.N) div 4];
  RobustSigma := Max(1e-6, (Q3 - Q1) / 1.349);
  Model.TLoc := MedianV;

  BestDf := 3;
  BestKS := 1e30;
  for Df := 3 to 30 do
    begin
      { Student-t variance is scale^2 * df / (df-2); invert that relation so
        the fitted scale matches the robust sample sigma. }
      Scale := RobustSigma * Sqrt((Df - 2) / Df);
      KSTry := KSStat(Model.Sorted, True, Model.TLoc, Scale, Df);
      if KSTry < BestKS then
        begin
          BestKS := KSTry;
          BestDf := Df;
          Model.TScale := Scale;
        end;
    end;
  Model.TDf := BestDf;
  Model.KST := BestKS;

  Sum := 0;
  Sum2 := 0;
  for I := 0 to SAMPLE_N - 1 do
    begin
      V := InvNormalDistribution((I + 0.5) / SAMPLE_N);
      Sum := Sum + V * (Model.Sorted[I] - Model.NormalMu) / Model.NormalSigma;
      Sum2 := Sum2 + Sqr(V);
    end;
  Model.QQR := Sum / Max(1e-9, Sqrt(Sum2 * SAMPLE_N));

  Model.ModelOK := (Model.N = SAMPLE_N) and (Model.KSNormal > 0) and
    (Model.KST > 0) and (Model.KST < Model.KSNormal) and (Model.QQR > 0.9);
  Result := Model.ModelOK;
end;

procedure DrawPanel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Subtitle: string);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.DrawText(Title, X + 12, Y + 8, 10, VDemoText);
  C.DrawText(Subtitle, X + 12, Y + 24, 8, VDemoMuted);
end;

procedure RenderDistributionFit(const Model: TDistModel; const C: TLearnCanvas;
  const Width, Height: Integer);
var
  I, J, Count, Bin, MaxCount: Integer;
  XMin, XMax, BinW, PX, PY, VX, VY, H, CdfV, Pdf, Dx, LastX, LastY: Double;
  Counts: array[0..HIST_BINS - 1] of Integer;
  PlotX, PlotY, PlotW, PlotH: Integer;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Distribution fit - one normal, one heavy tail',
    Format('N=%d  mean=%.3f  sd=%.3f  KS normal=%.4f  KS t=%.4f',
      [Model.N, Model.Mean, Model.StdDev, Model.KSNormal, Model.KST]),
    'A contaminated sample; normal and Student-t fits compared by ECDF and QQ.',
    VDemoGreen);

  if not Model.ModelOK then
    begin
      C.DrawText('Distribution model failed.', 24, 120, 14, VDemoRed);
      DrawVFooter(C, 'Distribution fit: model failed.');
      Exit;
    end;

  XMin := Model.Sorted[0];
  XMax := Model.Sorted[High(Model.Sorted)];
  if XMax - XMin < 1e-6 then
      XMax := XMin + 1;
  for I := 0 to HIST_BINS - 1 do
      Counts[I] := 0;
  for I := 0 to High(Model.Sorted) do
    begin
      Bin := Trunc((Model.Sorted[I] - XMin) / (XMax - XMin) * HIST_BINS);
      if Bin < 0 then
          Bin := 0;
      if Bin >= HIST_BINS then
          Bin := HIST_BINS - 1;
      Inc(Counts[Bin]);
    end;
  MaxCount := 1;
  for I := 0 to HIST_BINS - 1 do
      MaxCount := Max(MaxCount, Counts[I]);

  DrawPanel(C, LEFT_X, LEFT_Y, LEFT_W, LEFT_H, 'HISTOGRAM + FITTED DENSITIES',
    'amber: normal; green: Student-t (density derived from CDF)');
  PlotX := LEFT_X + 40;
  PlotY := LEFT_Y + 42;
  PlotW := LEFT_W - 56;
  PlotH := LEFT_H - 62;
  DrawVPlotGrid(C, PlotX, PlotY, PlotW, PlotH, 4, 4);
  BinW := PlotW / HIST_BINS;
  for I := 0 to HIST_BINS - 1 do
    begin
      H := Counts[I] / MaxCount * (PlotH - 8);
      PX := PlotX + I * BinW;
      PY := PlotY + PlotH - H;
      C.FillRect(PX + 1, PY, PX + BinW - 1, PlotY + PlotH, VDemoBlue);
    end;
  Dx := (XMax - XMin) / 220;
  LastX := 0;
  LastY := 0;
  for J := 0 to 220 do
    begin
      VX := XMin + J * Dx;
      Pdf := (NormalCDF(VX + Dx / 2, Model.NormalMu, Model.NormalSigma) -
        NormalCDF(VX - Dx / 2, Model.NormalMu, Model.NormalSigma)) / Dx;
      VY := Pdf * Model.N * (XMax - XMin) / HIST_BINS;
      PY := PlotY + PlotH - Min(PlotH - 4, VY / MaxCount * (PlotH - 8));
      PX := PlotX + J / 220 * PlotW;
      if J > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoAmber, False);
      LastX := PX;
      LastY := PY;
    end;
  LastX := 0;
  LastY := 0;
  for J := 0 to 220 do
    begin
      VX := XMin + J * Dx;
      Pdf := (TCDF(VX + Dx / 2, Model.TLoc, Model.TScale, Model.TDf) -
        TCDF(VX - Dx / 2, Model.TLoc, Model.TScale, Model.TDf)) / Dx;
      VY := Pdf * Model.N * (XMax - XMin) / HIST_BINS;
      PY := PlotY + PlotH - Min(PlotH - 4, VY / MaxCount * (PlotH - 8));
      PX := PlotX + J / 220 * PlotW;
      if J > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoGreen, False);
      LastX := PX;
      LastY := PY;
    end;

  DrawPanel(C, RIGHT_X, RIGHT_Y, RIGHT_W, RIGHT_H, 'EMPIRICAL CDF VS FITS',
    'blue: sample; amber: normal; green: Student-t');
  PlotX := RIGHT_X + 48;
  PlotY := RIGHT_Y + 42;
  PlotW := RIGHT_W - 62;
  PlotH := RIGHT_H - 62;
  DrawVPlotGrid(C, PlotX, PlotY, PlotW, PlotH, 4, 4);
  LastX := 0;
  LastY := 0;
  for J := 0 to 220 do
    begin
      VX := XMin + J / 220 * (XMax - XMin);
      CdfV := EmpiricalCDF(Model.Sorted, VX);
      PX := PlotX + J / 220 * PlotW;
      PY := PlotY + PlotH - CdfV * PlotH;
      if J > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoBlue, False);
      LastX := PX;
      LastY := PY;
    end;
  LastX := 0;
  LastY := 0;
  for J := 0 to 220 do
    begin
      VX := XMin + J / 220 * (XMax - XMin);
      CdfV := NormalCDF(VX, Model.NormalMu, Model.NormalSigma);
      PX := PlotX + J / 220 * PlotW;
      PY := PlotY + PlotH - CdfV * PlotH;
      if J > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoAmber, False);
      LastX := PX;
      LastY := PY;
    end;
  LastX := 0;
  LastY := 0;
  for J := 0 to 220 do
    begin
      VX := XMin + J / 220 * (XMax - XMin);
      CdfV := TCDF(VX, Model.TLoc, Model.TScale, Model.TDf);
      PX := PlotX + J / 220 * PlotW;
      PY := PlotY + PlotH - CdfV * PlotH;
      if J > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoGreen, False);
      LastX := PX;
      LastY := PY;
    end;

  DrawPanel(C, QQ_X, QQ_Y, QQ_W, QQ_H, 'NORMAL QQ PLOT',
    'the tails leave the diagonal; that is what the t fit repairs');
  PlotX := QQ_X + 48;
  PlotY := QQ_Y + 40;
  PlotW := QQ_W - 62;
  PlotH := QQ_H - 56;
  DrawVPlotGrid(C, PlotX, PlotY, PlotW, PlotH, 4, 4);
  C.LineF(PlotX, PlotY + PlotH, PlotX + PlotW, PlotY, VDemoGrid, False);
  for I := 0 to Model.N - 1 do
    begin
      VX := InvNormalDistribution((I + 0.5) / Model.N);
      VY := (Model.Sorted[I] - Model.NormalMu) / Model.NormalSigma;
      PX := PlotX + (VX + 3.4) / 6.8 * PlotW;
      PY := PlotY + PlotH - (VY + 3.4) / 6.8 * PlotH;
      if (PX >= PlotX) and (PX <= PlotX + PlotW) and
         (PY >= PlotY) and (PY <= PlotY + PlotH) then
          C.FillCircle(Vec2(PX, PY), 1.8, VDemoBlue);
    end;

  DrawPanel(C, INFO_X, INFO_Y, INFO_W, INFO_H, 'FIT DIAGNOSTICS',
    'KS is the maximum ECDF gap; lower is better');
  C.DrawText(Format('normal: mu=%.3f  sigma=%.3f  KS=%.4f',
    [Model.NormalMu, Model.NormalSigma, Model.KSNormal]),
    INFO_X + 16, INFO_Y + 56, 9, VDemoAmber);
  C.DrawText(Format('Student-t: df=%d  loc=%.3f  scale=%.3f  KS=%.4f',
    [Model.TDf, Model.TLoc, Model.TScale, Model.KST]),
    INFO_X + 16, INFO_Y + 78, 9, VDemoGreen);
  C.DrawText(Format('QQ correlation (normal): %.4f', [Model.QQR]),
    INFO_X + 16, INFO_Y + 100, 9, VDemoBlue);
  C.DrawText('Outliers bend the upper tail upward;', INFO_X + 16, INFO_Y + 128,
    8, VDemoMuted);
  C.DrawText('the t fit buys tail mass with degrees of freedom.', INFO_X + 16,
    INFO_Y + 144, 8, VDemoMuted);

  DrawVKpiRow(C, 20, 542, 900, 80,
    ['SAMPLE SIZE', 'KS NORMAL', 'KS STUDENT-T', 'QQ R'],
    [IntToStr(Model.N), Format('%.4f', [Model.KSNormal]),
     Format('%.4f (df=%d)', [Model.KST, Model.TDf]),
     Format('%.4f', [Model.QQR])],
    ['5.9% contamination', 'tails too light', 'best grid df', 'normal scores'],
    VDemoGreen);
  { The mean / sd / scale line that used to sit here repeated the header
    subtitle and ran into the footer band; the KPI row now ends the content and
    the footer keeps the only closing sentence. }
  DrawVFooter(C, 'Fitting is not guessing a name: KS and QQ expose where the tail fails.');
end;

function BuildDistributionReport(const Model: TDistModel): string;
var
  Lines: TStringList;
  FailCount: Integer;
begin
  Lines := TStringList.Create;
  try
    FailCount := 0;
    if Model.N <> SAMPLE_N then
        Inc(FailCount);
    if Model.KSNormal <= 0 then
        Inc(FailCount);
    if Model.KST >= Model.KSNormal then
        Inc(FailCount);
    if Model.KST > 0.08 then
        Inc(FailCount);
    if Model.QQR < 0.9 then
        Inc(FailCount);
    if (Model.TDf < 3) or (Model.TDf > 30) then
        Inc(FailCount);

    Lines.Add('DISTRIBUTION_FIT_SELFTEST');
    Lines.Add(Format('n=%d', [Model.N]));
    Lines.Add(Format('mean=%.9f', [Model.Mean]));
    Lines.Add(Format('sd=%.9f', [Model.StdDev]));
    Lines.Add(Format('normal_mu=%.9f', [Model.NormalMu]));
    Lines.Add(Format('normal_sigma=%.9f', [Model.NormalSigma]));
    Lines.Add(Format('ks_normal=%.9f', [Model.KSNormal]));
    Lines.Add(Format('t_df=%d', [Model.TDf]));
    Lines.Add(Format('t_loc=%.9f', [Model.TLoc]));
    Lines.Add(Format('t_scale=%.9f', [Model.TScale]));
    Lines.Add(Format('ks_t=%.9f', [Model.KST]));
    Lines.Add(Format('qq_r=%.9f', [Model.QQR]));
    Lines.Add(Format('TOTAL_FAIL=%d', [FailCount]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.
</content>
</path>
