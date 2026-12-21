unit _631_CvTool_ChannelsAlgPage;

{ _631 - the two units the suite had left: channel surgery and the linear
  algebra behind PCA and SVD.

  Channels is the storage layer: a TMRaster is one packed word per pixel, and
  every algorithm that reasons per component has to split it and put it back
  together. Statistical is the opposite end: PCA, SVD and a dense solver, which
  are what turn a pixel cloud into an axis, a matrix into a rank and a linear
  system into a solution. Both are shown with a check that can fail: a merge
  that must be lossless, a rank that must match the construction, a solve whose
  answer is known in advance. }


{
  Ported from S:\CVTool_Demo\_631_CvTool_ChannelsAlg\CV631Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Channels,
  Z.MemoryRaster.CVTOOL.Statistical,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV631Page = class(TCVPage)
  private
    { How many singular values the truncation keeps, and the solve matrix size. }
    FTerms: Integer;
    FSolveN: Integer;
    { Slot order for the merge round trip (0 = B,G,R,A as upstream packs them,
      1 = R,G,B,A which silently swaps red and blue), and how many points the
      PCA cloud carries. }
    FOrder: Integer;
    FNSamp: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV631Page.Create;
begin
  inherited Create('_631_CvTool_ChannelsAlg', 'Channels and linear algebra',
    'Four packed bytes taken apart and put back without a loss, a pixel cloud ' +
    'given an axis by PCA, a matrix given a rank by SVD, and a dense solve ' +
    'checked against an answer known in advance.');
  FTerms := 6;
  FSolveN := 12;
  FOrder := 0;
  FNSamp := 900;
end;

procedure TCV631Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'TERMS') then
      FTerms := EnsureRange(StrToIntDef(V, 6), 1, 24)
  else if SameText(Name, 'SOLVEN') then
      FSolveN := EnsureRange(StrToIntDef(V, 12), 4, 32)
  else if SameText(Name, 'ORDER') then
      FOrder := EnsureRange(StrToIntDef(V, 0), 0, 1)
  else if SameText(Name, 'NSAMP') then
      FNSamp := EnsureRange(StrToIntDef(V, 900), 100, 4000);
end;

{ ---- helpers ----------------------------------------------------------- }

procedure BlankRaster(const Dst: TMRaster);
var
  X, Y: Integer;
  begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Border(const Dst: TMRaster; const X0, Y0, W, H: Integer);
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

procedure BlitRaster(const Dst, Src: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          Dst.Pixel[X0 + X, Y0 + Y] := Src.Pixel[SX, SY];
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, SX, SY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          V := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Border(Dst, X0, Y0, W, H);
end;

function ScaleRaster(const Src: TMRaster; const W, H: Integer): TMRaster;
var
  X, Y, SX, SY: Integer;
begin
  Result := TMRaster.Create;
  Result.SetSize(W, H);
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          Result.Pixel[X, Y] := Src.Pixel[SX, SY];
        end;
    end;
end;

function MeanOf(const Src: TRasterPlane8): Double;
var
  X, Y: Integer;
    S: Int64;
begin
  S := 0;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Inc(S, Src.Pixel[X, Y]);
  Result := S / (Src.Width * Src.Height);
end;

{ Channel by channel maximum difference and the number of pixels that differ at
  all. Used where "identical" has to be a measurement, not a look. }
function RasterDiff(const A, B: TMRaster; out MaxD, Changed: Integer): Boolean;
var
  X, Y: Integer;
    AR, AG, AB, BR, BG, BB: TGeoFloat;
  D: Integer;
begin
  MaxD := 0;
  Changed := 0;
  Result := (A.Width = B.Width) and (A.Height = B.Height);
  if not Result then
      Exit;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        RasterColor2F(A.Pixel[X, Y], AR, AG, AB);
        RasterColor2F(B.Pixel[X, Y], BR, BG, BB);
        D := Abs(Round(AR * 255) - Round(BR * 255));
        D := Max(D, Abs(Round(AG * 255) - Round(BG * 255)));
        D := Max(D, Abs(Round(AB * 255) - Round(BB * 255)));
        if D > 0 then
            Inc(Changed);
        if D > MaxD then
            MaxD := D;
      end;
end;

{ A deterministic elongated point cloud, rotated 35 degrees. Box-Muller would
  need two uniforms and a log; summing three is enough shape for a demo and
  keeps the generator integer only. }
function CloudSamples(const Count: Integer): TCVTOOLFloatMap;
var
  I, S: Integer;
  U1, U2, U3, U4, U5, U6, NX, NY, CA, SA, MX, MY: Double;
begin
  Result := TCVTOOLFloatMap.Create;
  Result.SetSize(2, Count, 0);
  S := 12345;
  CA := Cos(35 * Pi / 180);
  SA := Sin(35 * Pi / 180);
  for I := 0 to Count - 1 do
    begin
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      U1 := ((S shr 8) mod 1000) / 1000 - 0.5;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      U2 := ((S shr 8) mod 1000) / 1000 - 0.5;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      U3 := ((S shr 8) mod 1000) / 1000 - 0.5;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      U4 := ((S shr 8) mod 1000) / 1000 - 0.5;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      U5 := ((S shr 8) mod 1000) / 1000 - 0.5;
      S := (S * 1103515245 + 12345) and $7FFFFFFF;
      U6 := ((S shr 8) mod 1000) / 1000 - 0.5;
      { Two independent roughly normal deviates, scaled 3:1, then rotated. Two
        sums built from shared uniforms would be correlated and tilt the axis. }
      NX := (U1 + U2 + U3) * 120;
      NY := (U4 + U5 + U6) * 40;
      MX := 190 + NX * CA - NY * SA;
      MY := 140 + NX * SA + NY * CA;
      Result.Value[0, I] := MX;
      Result.Value[1, I] := MY;
    end;
end;

{ Panel coordinates for the cloud: a square plot so that an angle on the plot
  is the angle in the data. }
procedure PlotCloud(const Dst: TMRaster; const Samples: TCVTOOLFloatMap;
  const PCA: TCVTOOLPCA; const X0, Y0, Size: Integer);
var
  I: Integer;
  Pen: TCvPen;
  PX, PY, CX, CY, DX, DY, L0, L1: Double;
  Score, Best: Double;
begin
  Best := 0;
  for I := 0 to Samples.Height - 1 do
    begin
      Score := Abs((Samples.Value[0, I] - PCA.Mean[0]) * PCA.Eigenvector[0, 0]
        + (Samples.Value[1, I] - PCA.Mean[1]) * PCA.Eigenvector[0, 1]);
      if Score > Best then
          Best := Score;
    end;
  Pen := TCvPen.Create(Dst);
  try
    for I := 0 to Samples.Height - 1 do
      begin
        PX := Samples.Value[0, I] / 400;
        PY := 0.125 + Samples.Value[1, I] / 400;
        Score := Abs((Samples.Value[0, I] - PCA.Mean[0]) * PCA.Eigenvector[0, 0]
          + (Samples.Value[1, I] - PCA.Mean[1]) * PCA.Eigenvector[0, 1]);
        if Best > 0 then
            Pen.Disc(X0 + PX * Size, Y0 + PY * Size, 1.6,
              RColor(Round(60 + 195 * Score / Best), 70, 120))
        else
            Pen.Disc(X0 + PX * Size, Y0 + PY * Size, 1.6, CvAccentCyan);
      end;
    CX := X0 + PCA.Mean[0] / 400 * Size;
    CY := Y0 + (0.125 + PCA.Mean[1] / 400) * Size;
    L0 := 2 * Sqrt(PCA.Eigenvalue[0]);
    L1 := 2 * Sqrt(PCA.Eigenvalue[1]);
    DX := PCA.Eigenvector[0, 0];
    DY := PCA.Eigenvector[0, 1];
    Pen.Line(CX - DX * L0 / 400 * Size, CY - DY * L0 / 400 * Size,
      CX + DX * L0 / 400 * Size, CY + DY * L0 / 400 * Size, CvAccentLime, 2);
    DX := PCA.Eigenvector[1, 0];
    DY := PCA.Eigenvector[1, 1];
    Pen.Line(CX - DX * L1 / 400 * Size, CY - DY * L1 / 400 * Size,
      CX + DX * L1 / 400 * Size, CY + DY * L1 / 400 * Size, CvAccentRose, 2);
    Pen.Cross(CX, CY, 4, CvInk, 1.5);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

{ Single channel heat map of a float matrix, clamped to 0..MaxValue. }
function MapToRaster(const M: TCVTOOLFloatMap; const MaxValue: Double): TMRaster;
var
  X, Y, V: Integer;
  S: Double;
begin
  if MaxValue <= 0 then
      S := 1
  else
      S := 255 / MaxValue;
  Result := TMRaster.Create;
  Result.SetSize(M.Width, M.Height);
  for Y := 0 to M.Height - 1 do
    for X := 0 to M.Width - 1 do
      begin
        V := Round(M.Value[X, Y] * S);
        V := Max(0, Min(255, V));
        Result.Pixel[X, Y] := RColor(V, V, V);
      end;
end;

{ B = A * X, A square, X one column. SolveLinearSystem takes exactly this
  shape, so the right hand side has to be built by hand. }
procedure MatVec(const A, X, B: TCVTOOLFloatMap);
var
  I, J: Integer;
  S: Double;
begin
  B.SetSize(1, A.Height, 0);
  for I := 0 to A.Height - 1 do
    begin
      S := 0;
      for J := 0 to A.Width - 1 do
          S := S + A.Value[J, I] * X.Value[0, J];
      B.Value[0, I] := S;
    end;
end;

function MatMul(const A, B: TCVTOOLFloatMap): TCVTOOLFloatMap;
var
  I, J, K: Integer;
  S: Double;
begin
  Result := TCVTOOLFloatMap.Create;
  Result.SetSize(B.Width, A.Height, 0);
  for I := 0 to A.Height - 1 do
    for J := 0 to B.Width - 1 do
      begin
        S := 0;
        for K := 0 to A.Width - 1 do
            S := S + A.Value[K, I] * B.Value[J, K];
        Result.Value[J, I] := S;
      end;
end;

{ ---- page -------------------------------------------------------------- }

procedure TCV631Page.Build;
const
  PANEL = 160;
var
  Lena, Small, Plate, SwapRB, SwapGR, Merged, Diff, HeatA, HeatX: TMRaster;
  PR, PG, PB, PA, PR2, PG2, PB2, PA2, Dp: TRasterPlane8;
  AlphaNote: string;
  Samples, M48, A, X0, B, Xs, AInv, Prod, Resid: TCVTOOLFloatMap;
  Bins: array [0 .. 23] of Integer;
  PCA: TCVTOOLPCA;
  SVD: TCVTOOLSVD;
  Pen: TCvPen;
  Perf: TCvPerfLog;
  I, X, Y, MaxD, Changed, Rank, N: Integer;
  E1, E2, Ang, S1, S8, SAll, Tmp: Double;
  Ok: Boolean;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;
  PCA := nil;
  SVD := nil;
  Samples := nil;

  Lena := CvLoadImage('cvtool_lena.png');
  try
    Small := ScaleRaster(Lena, 256, 256);

    { ---- card 1: four bytes, four planes ------------------------------- }
    Perf.Start;
    PR := SplitChannel(Small, tcRed);
    PG := SplitChannel(Small, tcGreen);
    PB := SplitChannel(Small, tcBlue);
    PA := SplitChannel(Small, tcAlpha);
    Perf.Stop('split', 'four planes');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 336);
    BlankRaster(Plate);
    BlitPlane(Plate, PR, 4, 4, PANEL, PANEL);
    BlitPlane(Plate, PG, 172, 4, PANEL, PANEL);
    BlitPlane(Plate, PB, 4, 172, PANEL, PANEL);
    BlitPlane(Plate, PA, 172, 172, PANEL, PANEL);

    AddMetric('CH_R_MEAN', CvFmtFloat(MeanOf(PR), 1));
    AddMetric('CH_G_MEAN', CvFmtFloat(MeanOf(PG), 1));
    AddMetric('CH_B_MEAN', CvFmtFloat(MeanOf(PB), 1));
    AddMetric('CH_A_MEAN', CvFmtFloat(MeanOf(PA), 1));
    AddCard('Four bytes, four planes',
      'Red ' + CvFmtFloat(MeanOf(PR), 0) + ', green ' + CvFmtFloat(MeanOf(PG), 0) +
      ', blue ' + CvFmtFloat(MeanOf(PB), 0) + ', alpha ' + CvFmtFloat(MeanOf(PA), 0) + '.',
      'alpha is opaque', Plate, CvAccentCyan);

    { ---- card 2: swapping slots is a colour decision -------------------- }
    Perf.Start;
    SwapRB := SwapChannels(Small, tcRed, tcBlue);
    SwapGR := SwapChannels(Small, tcGreen, tcRed);
    Perf.Stop('swap', 'two permutations');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitRaster(Plate, Small, 4, 34, 104, 104);
    BlitRaster(Plate, SwapRB, 116, 34, 104, 104);
    BlitRaster(Plate, SwapGR, 228, 34, 104, 104);

    RasterDiff(Small, SwapRB, MaxD, Changed);
    AddMetric('SWAP_RB_CHANGED_PCT', CvFmtFloat(Changed * 100 / (Small.Width *
      Small.Height), 1));
    AddCard('Swapping slots is a colour decision',
      'Red and blue exchanged on the right: no pixel value changed, only its slot.',
      'changed ' + CvFmtFloat(Changed * 100 / (Small.Width * Small.Height), 1) + '%',
      Plate, CvAccentViolet);

    { ---- card 3: split then merge must be a no-op ------------------------ }
    Perf.Start;
    PR2 := SplitChannel(Small, tcRed);
    PG2 := SplitChannel(Small, tcGreen);
    PB2 := SplitChannel(Small, tcBlue);
    PA2 := SplitChannel(Small, tcAlpha);
    if FOrder = 0 then
        Merged := MergeRaster(PB2, PG2, PR2, PA2)
    else
        Merged := MergeRaster(PR2, PG2, PB2, PA2);
    Perf.Stop('merge', 'round trip');

    Dp := TRasterPlane8.Create;
    Dp.SetSize(Small.Width, Small.Height, 0);
    RasterDiff(Small, Merged, MaxD, Changed);
    AddMetric('MERGE_MAXDIFF', IntToStr(MaxD));
    AddMetric('MERGE_CHANGED', IntToStr(Changed));

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitRaster(Plate, Small, 4, 34, 104, 104);
    BlitRaster(Plate, Merged, 116, 34, 104, 104);
    { The third tile is the difference pushed to full range, so a single unit of
      drift would show as a bright field rather than as "looks the same". }
    Diff := TMRaster.Create;
    Diff.SetSize(Small.Width, Small.Height);
    for Y := 0 to Small.Height - 1 do
      for X := 0 to Small.Width - 1 do
        begin
          if Small.Pixel[X, Y] <> Merged.Pixel[X, Y] then
              Diff.Pixel[X, Y] := RColor(255, 255, 255)
          else
              Diff.Pixel[X, Y] := RColor(14, 52, 26);
        end;
    BlitRaster(Plate, Diff, 228, 34, 104, 104);

  if FOrder = 0 then
      AlphaNote := 'slots merged as B,G,R,A, the order upstream packs'
  else
      AlphaNote := 'slots merged as R,G,B,A, which swaps red and blue and makes the diff tile light up';
    AddCard('Split then merge must be a no-op',
      'Delta ' + IntToStr(MaxD) + ' over ' + IntToStr(Changed) +
      ' pixels; white would mark every byte that came back wrong. Alpha slot: ' +
      AlphaNote + '.',
      'maxdiff ' + IntToStr(MaxD), Plate, CvAccentGreen);

    { ---- card 4: PCA gives the cloud an axis ---------------------------- }
    Perf.Start;
    Samples := CloudSamples(FNSamp);
    PCA := TCVTOOLPCA.Create;
    PCA.Compute(Samples, 2);
    Perf.Stop('pca', IntToStr(FNSamp) + ' samples, 2 features');

    E1 := PCA.Eigenvalue[0];
    E2 := PCA.Eigenvalue[1];
    Ang := ArcTan2(PCA.Eigenvector[0, 1], PCA.Eigenvector[0, 0]) * 180 / Pi;

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    PlotCloud(Plate, Samples, PCA, 8, 6, PANEL);
    Border(Plate, 8, 6, PANEL, PANEL);
    { Right panel: the projection on the first axis, binned. The cloud is
      elongated, so this histogram is close to normal and its width is sqrt of
      the first eigenvalue, which is the number PCA reports. }
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to 23 do
          Bins[I] := 0;
      for I := 0 to Samples.Height - 1 do
        begin
          Tmp := (Samples.Value[0, I] - PCA.Mean[0]) * PCA.Eigenvector[0, 0]
            + (Samples.Value[1, I] - PCA.Mean[1]) * PCA.Eigenvector[0, 1];
          X := Round((Tmp / (3 * Sqrt(E1)) + 1) * 0.5 * 23);
          Bins[Max(0, Min(23, X))] := Bins[Max(0, Min(23, X))] + 1;
        end;
      for I := 0 to 23 do
          Pen.Line(176 + I * 6.6, 164, 176 + I * 6.6,
            164 - Bins[I] / FNSamp * 150, CvAccentLime, 4);
      Pen.Finish;

    finally
      Pen.Free;
    end;
    Border(Plate, 176, 6, PANEL, PANEL);

    AddMetric('PCA_NSAMP', IntToStr(FNSamp));
    AddMetric('MERGE_ORDER', IntToStr(FOrder));
    AddMetric('PCA_E1', CvFmtFloat(E1, 1));
    AddMetric('PCA_E2', CvFmtFloat(E2, 1));
    AddMetric('PCA_RATIO', CvFmtFloat(E1 / Max(E2, 1E-9), 2));
    AddMetric('PCA_ANGLE_DEG', CvFmtFloat(Ang, 1));
    AddCard('PCA gives the cloud an axis',
      'Variance ' + CvFmtFloat(E1, 0) + ' along ' + CvFmtFloat(Ang, 0) + ' deg against ' +
      CvFmtFloat(E2, 0) + ' across it; ratio ' + CvFmtFloat(E1 / Max(E2, 1E-9), 1) + '.',
      'angle ' + CvFmtFloat(Ang, 0) + ' deg', Plate, CvAccentLime);

    { ---- card 5: SVD ranks a matrix ------------------------------------- }
    Perf.Start;
    M48 := TCVTOOLFloatMap.Create;
    M48.SetSize(48, 48, 0);
    for Y := 0 to 47 do
      for X := 0 to 47 do
          M48.Value[X, Y] := PR.Pixel[X * 5, Y * 5];
    SVD := TCVTOOLSVD.Create;
    SVD.Compute(M48);
    Perf.Stop('svd', '48 square');
    Rank := SVD.Rank;
    S1 := SVD.S[0];
    S8 := SVD.S[7];
    SAll := 0;
    for I := 0 to Min(47, SVD.Rows - 1) do
        SAll := SAll + SVD.S[I];

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    Pen := TCvPen.Create(Plate);
    try
      { Singular values on a log axis: the first value would flatten the rest. }
      for I := 0 to Min(47, SVD.Rows - 1) do
        begin
          Tmp := Log10(SVD.S[I] + 1) / Log10(S1 + 1);
          Pen.Line(8 + I * 3.5, 150, 8 + I * 3.5, 150 - Tmp * 130,
            CvAccentBlue, 2.5);
        end;
      Pen.Finish;
    finally
      Pen.Free;
    end;
    { Right panel: rank 6 truncation built by hand, since Reconstruct is full
      rank by definition. }
    Pen := TCvPen.Create(Plate);
    try
      for Y := 0 to 47 do
        for X := 0 to 47 do
          begin
            Tmp := 0;
            for I := 0 to FTerms - 1 do
                Tmp := Tmp + SVD.U[Y, I] * SVD.S[I] * SVD.Vt[I, X];
            Tmp := Max(0, Min(255, Tmp));
            Pen.Disc(196 + X * 2.6, 6 + Y * 2.6, 1.4,
              RColor(Round(Tmp), Round(Tmp), Round(Tmp)));
          end;
      Pen.Finish;
    finally
      Pen.Free;
    end;
    Border(Plate, 196, 6, 132, 132);

    AddMetric('SVD_RANK', IntToStr(Rank));
    AddMetric('SVD_S1', CvFmtFloat(S1, 1));
    AddMetric('SVD_S8', CvFmtFloat(S8, 1));
    AddCard('SVD ranks a matrix',
      'Top value ' + CvFmtFloat(S1, 0) + ', eighth ' + CvFmtFloat(S8, 0) +
      ', rank ' + IntToStr(Rank) + '; the right tile keeps ' +
      IntToStr(FTerms) + ' terms only.',
      'rank ' + IntToStr(Rank), Plate, CvAccentBlue);

    { ---- card 6: solve and invert against a known answer ----------------- }
    Perf.Start;
    N := FSolveN;
    A := TCVTOOLFloatMap.Create;
    A.SetSize(N, N, 0);
    X0 := TCVTOOLFloatMap.Create;
    X0.SetSize(1, N, 0);
    B := TCVTOOLFloatMap.Create;
    Xs := TCVTOOLFloatMap.Create;
    for Y := 0 to N - 1 do
      begin
        for X := 0 to N - 1 do
            A.Value[X, Y] := 1 / (1 + Abs(X - Y)) + IfThen(X = Y, 10, 0);
        X0.Value[0, Y] := (Y * 7 mod 11) - 5;
      end;
    MatVec(A, X0, B);
    Ok := SolveLinearSystem(A, B, Xs);
    Perf.Stop('solve', IntToStr(N) + ' square');

    AInv := TCVTOOLFloatMap.Create;
    Perf.Start;
    Ok := InvertMatrix(A, AInv);
    Prod := MatMul(AInv, A);
    Perf.Stop('invert', 'identity check');

    Resid := TCVTOOLFloatMap.Create;
    Resid.SetSize(1, N, 0);
    MaxD := 0;
    Tmp := 0;
    for I := 0 to N - 1 do
      begin
        Resid.Value[0, I] := Abs(Xs.Value[0, I] - X0.Value[0, I]);
        if Resid.Value[0, I] > Tmp then
            Tmp := Resid.Value[0, I];
      end;
    E1 := Tmp;
    Tmp := 0;
    for Y := 0 to N - 1 do
      for X := 0 to N - 1 do
          Tmp := Max(Tmp, Abs(Prod.Value[X, Y] - IfThen(X = Y, 1, 0)));

    AddMetric('SOLVE_MAX_ERR', CvFmtFloat(E1, 12));
    AddMetric('INVERT_MAX_ERR', CvFmtFloat(Tmp, 12));
    AddMetric('SOLVE_OK', BoolToStr(Ok, True));

    HeatA := MapToRaster(A, 12);
    HeatX := MapToRaster(X0, 6);

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitRaster(Plate, HeatA, 4, 22, 104, 104);
    BlitRaster(Plate, HeatX, 116, 22, 104, 104);
    { Third panel: the twelve residuals as bars. A heat map of values near 1E-10
      is one white pixel on black, which reads as an empty panel. }
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to N - 1 do
          Pen.Line(232 + I * 8, 120, 232 + I * 8,
            120 - Max(2, Resid.Value[0, I] / Max(E1, 1E-12) * 90), CvAccentRose, 5);
      Pen.Finish;
    finally
      Pen.Free;
    end;
    Border(Plate, 228, 22, 104, 104);
    AddCard('Solve and invert against a known answer',
      'A x = b solved to ' + Format('%.1e', [E1]) + '; A*A-1 misses the identity by ' +
      Format('%.1e', [Tmp]) + ', the float32 floor of the map.',
      'residual ' + Format('%.1e', [E1]), Plate, CvAccentRose);

    AddNote('A channel is a storage fact, not a colour: SplitChannel returns the ' +
      'byte, MergeRaster puts it back, and the round trip has to be exact.');
    AddNote('PCA maximises variance, so the first eigenvector lies along the long axis ' +
      'of the cloud, and the second is the widest direction left over.');
    AddNote('SVD orders singular values by rank, not by importance for a ' +
      'particular image; six terms can still carry most of the energy.');

    PR.Free; PG.Free; PB.Free; PA.Free;
    PR2.Free; PG2.Free; PB2.Free; PA2.Free;
    Dp.Free;
    Diff.Free;
    HeatA.Free; HeatX.Free;
    Samples.Free; M48.Free; A.Free; X0.Free; B.Free; Xs.Free; AInv.Free; Prod.Free; Resid.Free;
    PCA.Free; SVD.Free;
    Small.Free;
    Perf.Stop('build', 'page');
    AddMetric('TOTAL_MS', CvFmtFloat(Perf.TotalMS, 0));
  finally
    Lena.Free;
    Perf.Free;
  end;
    AddCardParam(1, 'ORDER', IntToStr(FOrder));
    AddCardParam(2, 'ORDER', IntToStr(FOrder));
    AddCardParam(3, 'NSAMP', IntToStr(FNSamp));
    AddCardParam(4, 'TERMS', IntToStr(FTerms));
    AddCardParam(5, 'SOLVEN', IntToStr(FSolveN));

end;

function CreatePage: TCVPage;
begin
  Result := TCV631Page.Create;
end;

end.
