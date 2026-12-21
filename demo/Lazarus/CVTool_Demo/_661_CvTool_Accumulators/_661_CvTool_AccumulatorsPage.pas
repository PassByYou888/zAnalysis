unit _661_CvTool_AccumulatorsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  The core extras are the arithmetic under every estimator: an accumulator
  that sums eight bit frames into a float map, a reduction that collapses an
  axis, a full sort, and a distance between two histograms. Each card is
  checked against a value worked out by hand, not against a picture. }


{
  Ported from S:\CVTool_Demo\_661_CvTool_Accumulators\CV661Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Histogram,
  Z.MemoryRaster.CVTOOL.CoreExtra;

type
  TCV661Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values: the frame count both accumulators see, and the probe column. }
  G661Frames: Integer;
  G661ColX: Integer;

procedure TCV661Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'FRAMES') then
    G661Frames := EnsureRange(StrToIntDef(V, 32), 2, 64)
  else if SameText(Name, 'COLX') then
    G661ColX := EnsureRange(StrToIntDef(V, 13), 0, 319);
end;

const
  BW = 320;
  BH = 240;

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

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

{ Float map to grey, multiplied by Gain so a narrow range stays visible. }
procedure BlitMap(const Dst: TMRaster; const Src: TCVTOOLFloatMap;
  const Gain: Double; const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Round(Src.Value[PX, PY] * Gain);
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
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

{ ---- deterministic noise ------------------------------------------------ }

var
  GSeed: LongWord = 20261129;

function NextUnit: Double;
begin
  GSeed := GSeed * 1103515245 + 12345;
  Result := ((GSeed shr 8) and $FFFF) / 65535.0;
end;

{ A horizontal ramp plus noise from three uniform draws, clipped to a byte. }
function MakeFrame(const Sigma: Double): TRasterPlane8;
var
  X, Y, V, N: Integer;
  G: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        G := (NextUnit + NextUnit + NextUnit - 1.5) * 2.0;
        N := Round(G * Sigma);
        V := 60 + (X * 135) div (BW - 1) + N;
        if V < 0 then V := 0;
        if V > 255 then V := 255;
        Result.Pixel[X, Y] := V;
      end;
end;

function MakeClean: TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
        Result.Pixel[X, Y] := 60 + (X * 135) div (BW - 1);
end;

function SigmaOf(const A, Ref: TRasterPlane8): Double;
var
  X, Y: Integer;
  S: Double;
begin
  S := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
        S := S + Sqr(A.Pixel[X, Y] - Ref.Pixel[X, Y]);
  Result := Sqrt(S / (A.Width * A.Height));
end;

{ ---- card 1: averaging frames ------------------------------------------- }

procedure BuildMeanCard(const Page: TCVPage; const Clean: TRasterPlane8;
  const Patch: TMRaster; const Frames: Integer);
var
  Acc: TCVTOOLFloatMap;
  F, Mean: TRasterPlane8;
  I, X, Y: Integer;
  SigFrame, SigMean: Double;
begin
  Acc := TCVTOOLFloatMap.Create;
  Mean := TRasterPlane8.Create;
  F := nil;
  try
    for I := 1 to Frames do
      begin
        F := MakeFrame(25);
        AccumulatePlaneTo(F, Acc);
        F.Free;
        F := nil;
      end;
    { one fresh frame to stand in for the noisy input in the picture }
    F := MakeFrame(25);
    SigFrame := SigmaOf(F, Clean);

    Mean.SetSize(BW, BH, 0);
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
          Mean.Pixel[X, Y] := Round(Acc.Value[X, Y] / Frames);
    SigMean := SigmaOf(Mean, Clean);

    Page.AddMetric('MEAN_FRAMES', IntToStr(Frames));
    Page.AddMetric('MEAN_SIGMA_ONE', CvFmtFloat(SigFrame, 2));
    Page.AddMetric('MEAN_SIGMA_AVG', CvFmtFloat(SigMean, 2));
    Page.AddMetric('MEAN_RATIO', CvFmtFloat(SigFrame / Max(SigMean, 1e-9), 2));
    Page.AddMetric('MEAN_ROUND1', CvFmtFloat(SigFrame / Sqrt(Frames), 2));

    ClearPatch(Patch);
    BlitPlane(Patch, F, 6, 10, 150, 112);
    BlitPlane(Patch, Mean, 176, 10, 150, 112);
    Patch.DrawText('one frame', 6, 128, 9, CvMuted);
    Patch.DrawText(IntToStr(Frames) + ' frame mean', 176, 128, 9, CvMuted);
    Patch.DrawText('sigma ' + CvFmtFloat(SigFrame, 1) + ' down to ' +
      CvFmtFloat(SigMean, 1), 6, 144, 9, CvAccentGreen);
    Page.AddCard('Averaging is a square root, not a division',
      'AccumulatePlaneTo adds an eight bit frame into a float map, so the sum ' +
      'holds more precision than any single frame. Dividing by the count gives ' +
      'the mean, and the noise falls with the square root of the count: thirty ' +
      'two frames should cut sigma by 5.7, not by 32. The ratio of the two ' +
      'readings is the check.',
      CvFmtFloat(SigFrame / Max(SigMean, 1e-9), 1) + 'x less noise', Patch,
      CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'FRAMES', IntToStr(G661Frames));
  finally
    if F <> nil then F.Free;
    Mean.Free;
    Acc.Free;
  end;
end;

{ ---- card 2: variance from the two accumulators ------------------------- }

procedure BuildVarianceCard(const Page: TCVPage; const Patch: TMRaster;
  const Frames: Integer);
var
  Sum, Sq: TCVTOOLFloatMap;
  F: TRasterPlane8;
  SigMap: TRasterPlane8;
  I, X, Y, V: Integer;
  Mean, Variance, Sig, Lo, Hi: Double;
begin
  Sum := TCVTOOLFloatMap.Create;
  Sq := TCVTOOLFloatMap.Create;
  SigMap := TRasterPlane8.Create;
  SigMap.SetSize(BW, BH, 0);
  try
    for I := 1 to Frames do
      begin
        F := MakeFrame(20);
        try
          { The left half is pulled towards the clean ramp, so its noise drops
            to a third while the right half keeps the full amount. }
          for Y := 0 to BH - 1 do
            for X := 0 to BW div 2 - 1 do
                F.Pixel[X, Y] := Round(60 + (X * 135) div (BW - 1) +
                  (F.Pixel[X, Y] - (60 + (X * 135) div (BW - 1))) / 3);
          AccumulatePlaneTo(F, Sum);
          AccumulateSquarePlaneTo(F, Sq);
        finally
          F.Free;
        end;
      end;

    { sigma from the two sums: sqrt(E[x^2] - E[x]^2), no second pass. }
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          Mean := Sum.Value[X, Y] / Frames;
          Variance := Sq.Value[X, Y] / Frames - Mean * Mean;
          if Variance < 0 then
              Variance := 0;
          Sig := Sqrt(Variance);
          V := Round(Sig * 6);
          if V > 255 then V := 255;
          SigMap.Pixel[X, Y] := V;
        end;

    Lo := 0; Hi := 0;
    for Y := 0 to BH - 1 do
      begin
        Lo := Lo + SigMap.Pixel[BW div 4, Y] / 6 / BH;
        Hi := Hi + SigMap.Pixel[BW * 3 div 4, Y] / 6 / BH;
      end;

    Page.AddMetric('VAR_FRAMES', IntToStr(Frames));
    Page.AddMetric('VAR_SIGMA_LOW', CvFmtFloat(Lo, 2));
    Page.AddMetric('VAR_SIGMA_HIGH', CvFmtFloat(Hi, 2));
    Page.AddMetric('VAR_RATIO', CvFmtFloat(Hi / Max(Lo, 1e-9), 2));

    ClearPatch(Patch);
    BlitPlane(Patch, SigMap, 6, 10, 150, 112);
    BlitMap(Patch, Sum, 1.4 / Frames, 176, 10, 150, 112);
    Patch.DrawText('sigma map, gain 6', 6, 128, 9, CvMuted);
    Patch.DrawText('mean map, gain 1.4', 176, 128, 9, CvMuted);
    Patch.DrawText('sigma ' + CvFmtFloat(Lo, 1) + ' left, ' +
      CvFmtFloat(Hi, 1) + ' right', 6, 144, 9, CvAccentViolet);
    Page.AddCard('Variance from two sums, no second pass',
      'Square every frame into a second accumulator and the variance falls out ' +
      'of the two sums: E of x squared minus the square of E of x. No frame ' +
      'has to be kept. The left half of the plate is damped to a third of the ' +
      'noise, so the sigma map must show a step at the midpoint and the ratio ' +
      'of the two readings must come out near three.',
      CvFmtFloat(Hi, 1) + ' vs ' + CvFmtFloat(Lo, 1), Patch, CvAccentViolet);
  finally
    SigMap.Free;
    Sq.Free;
    Sum.Free;
  end;
end;

{ ---- card 3: reduce against a hand loop --------------------------------- }

procedure BuildReduceCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  RowSum, RowMax: TCVTOOLFloatMap;
  Vals: array[0..9] of Double;
  Names: array[0..9] of string;
  Cols: array[0..9] of TRColor;
  ColsX: array[0..4] of Integer;
  I, X, Y, Best, K, TX: Integer;
  S, Diff: Double;
begin
  ColsX[0] := G661ColX; ColsX[1] := 77; ColsX[2] := 149; ColsX[3] := 223;
  ColsX[4] := 307;
  RowSum := ReducePlane(Src, 0, rdoSum);
  RowMax := ReducePlane(Src, 0, rdoMax);
  try
    Diff := 0;
    for I := 0 to 4 do
      begin
        X := ColsX[I];
        S := 0;
        Best := 0;
        for Y := 0 to BH - 1 do
          begin
            S := S + Src.Pixel[X, Y];
            if Src.Pixel[X, Y] > Best then
                Best := Src.Pixel[X, Y];
          end;
        K := I * 2;
        Vals[K] := S;
        Vals[K + 1] := RowSum.Value[X, 0];
        Diff := Max(Diff, Abs(Vals[K] - Vals[K + 1]));
        if Best <> Round(RowMax.Value[X, 0]) then
            Diff := Max(Diff, 1);
        Names[K] := '';
        Names[K + 1] := '';
        Cols[K] := CvAccentCyan;
        Cols[K + 1] := CvAccentBlue;
      end;
    Page.AddMetric('REDUCE_MAXDIFF', CvFmtFloat(Diff, 6));
    Page.AddMetric('REDUCE_ROWS', IntToStr(RowSum.Height) + 'x' +
      IntToStr(RowSum.Width));
    Page.AddMetric('REDUCE_COL_SUM', CvFmtFloat(RowSum.Value[G661ColX, 0], 0));
    Page.AddMetric('REDUCE_COL_MAX', CvFmtFloat(RowMax.Value[G661ColX, 0], 0));

    ClearPatch(Patch);
    BarPlot(Patch, Vals, Names, Cols, 72, 50, 8, 31, 14, -1);
    for I := 0 to 4 do
      begin
        TX := 8 + I * 62;  { sit under the cyan bar of each pair }
        Patch.DrawText('c' + IntToStr(ColsX[I]), TX, 90, 9, CvDim);
        Patch.DrawText(CvFmtFloat(Vals[I * 2], 0), TX, 104, 9, CvAccentCyan);
        Patch.DrawText(CvFmtFloat(Vals[I * 2 + 1], 0), TX, 118, 9,
          CvAccentBlue);
      end;
    Patch.DrawText('column sums: cyan by hand, blue from ReducePlane', 4, 140,
      9, CvMuted);
    Page.AddCard('Reducing an axis is exact, not approximate',
      'Dim zero walks the rows of each column and leaves one row of results, so ' +
      'the output is one pixel high and the full width wide. Sums run in single ' +
      'precision over a few hundred bytes, well inside the exact integer range ' +
      'of a float, and the five columns plotted against a hand written loop ' +
      'should agree to the last digit. Max and min come from the same walk.',
      'max diff ' + CvFmtFloat(Diff, 3), Patch, CvAccentBlue);
  finally
    RowMax.Free;
    RowSum.Free;
  end;
    Page.AddCardParam(Page.CardCount - 1, 'COLX', IntToStr(G661ColX));
end;

{ ---- card 4: sort ------------------------------------------------------- }

procedure BuildSortCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  Asc, Desc: TRasterPlane8;
  X, Y, Inv, InvD, I: Integer;
  A, B: TCVTOOLHistogram;
  Sum: Int64;
begin
  Asc := SortPlane(Src, sdoAscending);
  Desc := SortPlane(Src, sdoDescending);
  try
    Inv := 0;
    InvD := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          if X < BW - 1 then
            begin
              if Asc.Pixel[X, Y] > Asc.Pixel[X + 1, Y] then Inc(Inv);
              if Desc.Pixel[X, Y] < Desc.Pixel[X + 1, Y] then Inc(InvD);
            end;
          if Y < BH - 1 then
            begin
              if Asc.Pixel[X, Y] > Asc.Pixel[X, Y + 1] then Inc(Inv);
              if Desc.Pixel[X, Y] < Desc.Pixel[X, Y + 1] then Inc(InvD);
            end;
        end;

    { A sort must be a permutation of the same values: the histograms match. }
    A := CalcHistPlane(Src);
    B := CalcHistPlane(Asc);
    Sum := 0;
    for I := 0 to 255 do
        Sum := Sum + Abs(A[I] - B[I]);

    Page.AddMetric('SORT_INVERSIONS', IntToStr(Inv));
    Page.AddMetric('SORT_INVERSIONS_DESC', IntToStr(InvD));
    Page.AddMetric('SORT_HIST_DIFF', CvFmtFloat(Sum, 0));
    Page.AddMetric('SORT_MIN', IntToStr(Asc.Pixel[0, 0]));
    Page.AddMetric('SORT_MAX', IntToStr(Asc.Pixel[BW - 1, BH - 1]));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 6, 10, 150, 112);
    BlitPlane(Patch, Asc, 176, 10, 150, 112);
    Patch.DrawText('source, noise on a ramp', 6, 128, 9, CvMuted);
    Patch.DrawText('sorted ascending', 176, 128, 9, CvMuted);
    Patch.DrawText(IntToStr(Inv) + ' breaks in order, ' +
      CvFmtFloat(Sum, 0) + ' bins lost', 6, 144, 9, CvAccentCyan);
    Page.AddCard('Sorting the plane rewrites the picture',
      'SortPlane returns a new plane of the same size with every value in ' +
      'order, so a ramp plus noise becomes a smooth ramp and the two ' +
      'histograms stay identical, which is the test that nothing was dropped. ' +
      'Order is checked along both axes, so a sort that only ordered each row ' +
      'would be caught.',
      'hist diff ' + CvFmtFloat(Sum, 0), Patch, CvAccentCyan);
  finally
    Desc.Free;
    Asc.Free;
  end;
end;

{ ---- card 5: histogram distance ----------------------------------------- }

procedure BuildEmdCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  HA, HB: TCVTOOLHistogram;
  Shifts: array[0..4] of Integer;
  Vals: array[0..4] of Double;
  Names: array[0..4] of string;
  Cols: array[0..4] of TRColor;
  I, X, Y, D, V: Integer;
  Err: Double;
begin
  Shifts[0] := 0; Shifts[1] := 8; Shifts[2] := 16; Shifts[3] := 32; Shifts[4] := 48;
  A := MakeClean;
  try
    { The clean ramp holds 60..195 in even counts, so shifting by D is a pure
      translation of the histogram as long as no bin leaves 0..255. }
    HA := CalcHistPlane(A);
    Err := 0;
    for I := 0 to 4 do
      begin
        B := TRasterPlane8.Create;
        B.SetSize(BW, BH, 0);
        D := Shifts[I];
        for Y := 0 to BH - 1 do
          for X := 0 to BW - 1 do
            begin
              V := A.Pixel[X, Y] + D;
              if V > 255 then V := 255;
              B.Pixel[X, Y] := V;
            end;
        try
          HB := CalcHistPlane(B);
          Vals[I] := HistogramEMD(HA, HB);
        finally
          B.Free;
        end;
        Names[I] := '+' + IntToStr(D);
        Cols[I] := CvAccentLime;
        Err := Max(Err, Abs(Vals[I] - D));
      end;
    Page.AddMetric('EMD_0', CvFmtFloat(Vals[0], 3));
    Page.AddMetric('EMD_8', CvFmtFloat(Vals[1], 3));
    Page.AddMetric('EMD_16', CvFmtFloat(Vals[2], 3));
    Page.AddMetric('EMD_32', CvFmtFloat(Vals[3], 3));
    Page.AddMetric('EMD_48', CvFmtFloat(Vals[4], 3));
    Page.AddMetric('EMD_MAXERR', CvFmtFloat(Err, 3));

    ClearPatch(Patch);
    BarPlot(Patch, Vals, Names, Cols, 80, 58, 30, 60, 32, 2);
    Patch.DrawText('EMD against the same histogram shifted by k', 4, 122, 9,
      CvDim);
    Patch.DrawText('each bar should read exactly k, a shift in grey levels', 4,
      136, 9, CvMuted);
    Patch.DrawText('worst error ' + CvFmtFloat(Err, 3), 4, 150, 9, CvAccentLime);
    Page.AddCard('The distance between histograms is a shift',
      'Both histograms are normalised by their own total and the result is the ' +
      'area between the two cumulative curves. For a translation of a uniform ' +
      'histogram that area equals the shift in grey levels, exactly, so the ' +
      'bars have to land on 0, 8, 16, 32 and 48. Anything else means the ' +
      'cumulative form is wrong.',
      'max error ' + CvFmtFloat(Err, 2), Patch, CvAccentLime);
  finally
    A.Free;
  end;
end;

{ ---- card 6: cost ------------------------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const Src, Clean: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Acc: TCVTOOLFloatMap;
  F, S: TRasterPlane8;
  R: TCVTOOLFloatMap;
  H1, H2: TCVTOOLHistogram;
  I, J: Integer;
  E, EmdMS: Double;
begin
  Names[0] := 'accumulate'; Names[1] := 'square'; Names[2] := 'reduce sum';
  Names[3] := 'sort plane';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentViolet;
  Cols[2] := CvAccentBlue; Cols[3] := CvAccentCyan;

  Acc := TCVTOOLFloatMap.Create;
  F := MakeFrame(20);
  Perf.Start;
  for J := 1 to 3 do
    for I := 1 to 8 do
        AccumulatePlaneTo(F, Acc);
  Perf.Stop('cost_acc', '8 frames');
  Ms[0] := Perf.ByName('cost_acc').Milliseconds / 24;

  Perf.Start;
  for J := 1 to 3 do
    for I := 1 to 8 do
        AccumulateSquarePlaneTo(F, Acc);
  Perf.Stop('cost_sq', '8 frames');
  Ms[1] := Perf.ByName('cost_sq').Milliseconds / 24;

  Perf.Start;
  for J := 1 to 10 do
    begin
      R := ReducePlane(Src, 0, rdoSum);
      R.Free;
    end;
  Perf.Stop('cost_red', 'dim 0');
  Ms[2] := Perf.ByName('cost_red').Milliseconds / 10;

  Ms[3] := 0;
  Perf.Start;
  for J := 1 to 3 do
    begin
      S := SortPlane(Src, sdoAscending);
      S.Free;
    end;
  Perf.Stop('cost_sort', '76800 values');
  Ms[3] := Perf.ByName('cost_sort').Milliseconds / 3;

  H1 := CalcHistPlane(Src);
  H2 := CalcHistPlane(Clean);
  Perf.Start;
  for J := 1 to 2000 do
      E := HistogramEMD(H1, H2);
  Perf.Stop('cost_emd', '256 bins');
  EmdMS := Perf.ByName('cost_emd').Milliseconds / 2000 * 1000;

  for I := 0 to 3 do
      Page.AddMetric('COST_A' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));
  Page.AddMetric('COST_EMD_US', CvFmtFloat(EmdMS, 3));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 80, 58, 16, 78, 56, 2);
  Patch.DrawText('ms per call on a 320 by 240 plane', 4, 122, 9, CvDim);
  Patch.DrawText('the sort is not the outlier, all four are one pass', 4, 136,
    9, CvMuted);
  Patch.DrawText('emd over 256 bins costs ' + CvFmtFloat(EmdMS, 1) + ' us', 4,
    150, 9, CvAccentLime);
  Page.AddCard('The sort is not the expensive part',
    'The accumulators touch each pixel once and add in float, a reduction walks ' +
    'the plane once and writes a single row, and the sort turns out to cost ' +
    'about the same as one accumulation pass, because ordering bytes can be ' +
    'done by counting instead of comparing. The histogram distance is barely ' +
    'measurable at all: 256 bins and no pixels.',
    CvFmtFloat(Ms[3], 1) + ' ms to sort', Patch, CvAccentCyan);
  F.Free;
  Acc.Free;
end;

procedure TCV661Page.Build;
var
  Clean, Src: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Clean := nil; Src := nil;
  Perf := TCvPerfLog.Create;
  try
    Clean := MakeClean;
    Src := MakeFrame(20);

    NewPatch; BuildMeanCard(Self, Clean, Patch, G661Frames);
    NewPatch; BuildVarianceCard(Self, Patch, G661Frames);
    NewPatch; BuildReduceCard(Self, Src, Patch);
    NewPatch; BuildSortCard(Self, Src, Patch);
    NewPatch; BuildEmdCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Src, Clean, Patch, Perf);

    AddNote('AccumulatePlaneTo resizes and clears the float map on the first call, so the caller only creates it.');
    AddNote('ReducePlane with Dim 0 returns a map one row high and the full width wide; Dim 1 returns one column wide.');
    AddNote('SortPlane is a full sort, so its output is a picture of the histogram rather than a filtered image.');
  finally
    Perf.Free;
    if Src <> nil then Src.Free;
    if Clean <> nil then Clean.Free;
  end;
end;

constructor TCV661Page.Create;
begin
  inherited Create('_661_CvTool_Accumulators', 'Accumulate, reduce, sort',
    'The arithmetic under every estimator, checked by hand.');
  G661Frames := 32;
  G661ColX := 13;
end;

function CreatePage: TCVPage;
begin
  Result := TCV661Page.Create;
end;

end.
