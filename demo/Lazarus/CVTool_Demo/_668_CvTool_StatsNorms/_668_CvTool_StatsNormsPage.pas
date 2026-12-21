unit _668_CvTool_StatsNormsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  The statistics unit is small: sum, mean, standard deviation, min and max,
  and three norms. Each card takes one of those numbers apart, because the
  traps are in the types and the orderings rather than in the formulas: a
  byte sum that overflows a signed 32 bit integer, a norm ordering that only
  holds for non-negative data, and a min and max that silently pick the first
  of several equal candidates. }


{
  Ported from S:\CVTool_Demo\_668_CvTool_StatsNorms\CV668Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Stats;

type
  TCV668Page = class(TCVPage)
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
  { Live values: the shift card 2 measures, and the side of card 5's big tile. }
  G668ShiftX: Integer;
  G668Big: Integer;

procedure TCV668Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'SHIFTX') then
    G668ShiftX := EnsureRange(StrToIntDef(V, 3), 0, 24)
  else if SameText(Name, 'BIGW') then
    G668Big := EnsureRange(StrToIntDef(V, 4096), 1024, 6144);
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

{ ---- synthetic boards --------------------------------------------------- }

{ A board with a ramp, a disc, a checker patch and a bright bar: enough
  variety that the mean, the deviation and the peak are all non-trivial. }
function BuildBoard: TRasterPlane8;
var
  R: TRasterPlane8;
  X, Y, DX, DY, V: Integer;
begin
  R := TRasterPlane8.Create;
  R.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        V := 30 + X * 60 div (BW - 1);
        DX := X - 110;
        DY := Y - 120;
        if Sqrt(DX * DX + DY * DY) <= 55 then
            V := 230;
        if (X >= 210) and (Y >= 150) then
          begin
            if ((X div 6) + (Y div 6)) and 1 = 1 then
                V := 240
            else
                V := 0;
          end;
        if (Y >= 18) and (Y <= 34) and (X >= 18) and (X <= 150) then
            V := 200;
        R.Pixel[X, Y] := V;
      end;
  Result := R;
end;

function FlatPlane(const W, H, Value: Integer): TRasterPlane8;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, Value);
end;

{ ---- card 1: three norms, normalised ----------------------------------- }

procedure BuildNormCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  L1, L2, LI: Double;
  N: Int64;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..4] of TRColor;
  OK: Boolean;
begin
  N := Int64(BW) * BH;
  L1 := NormPlane(Src, ntL1);
  L2 := NormPlane(Src, ntL2);
  LI := NormPlane(Src, ntInf);

  Vals[0] := L1 / N;
  Vals[1] := L2 / Sqrt(N);
  Vals[2] := LI;
  OK := (Vals[0] <= Vals[1] + 1e-9) and (Vals[1] <= Vals[2] + 1e-9);

  Page.AddMetric('NORM_L1', CvFmtFloat(L1, 0));
  Page.AddMetric('NORM_L2', CvFmtFloat(L2, 0));
  Page.AddMetric('NORM_INF', CvFmtFloat(LI, 0));
  Page.AddMetric('NORM_MEAN', CvFmtFloat(Vals[0], 2));
  Page.AddMetric('NORM_RMS', CvFmtFloat(Vals[1], 2));
  Page.AddMetric('NORM_ORDER_OK', BoolToStr(OK, True));

  Names[0] := 'mean'; Names[1] := 'rms'; Names[2] := 'peak';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;

  ClearPatch(Patch);
  BlitPlane(Patch, Src, 6, 10, 128, 96);
  BarPlot(Patch, Vals, Names, Cols, 96, 60, 152, 60, 42, -1);

  { Four lines under the plate at the 18 px pitch.  The last two used to sit at
    146 and 152, six pixels apart, so 'order holds' printed through 'Linf'. }
  CvPatchText(Patch, 'L1/N = mean ' + CvFmtFloat(Vals[0], 2), 6, 112, 9,
    CvAccentGreen);
  CvPatchText(Patch, 'L2/sqrt(N) = rms ' + CvFmtFloat(Vals[1], 2), 6, 130, 9,
    CvAccentCyan);
  CvPatchText(Patch, 'Linf = peak ' + CvFmtFloat(LI, 0), 6, 148, 9, CvAccentRose);
  CvPatchText(Patch, 'order holds: ' + BoolToStr(OK, True), 6, 166, 9, CvMuted);
  Page.AddCard('Three norms, three different averages',
    'Divide by N, by sqrt(N) or not at all: mean, rms and peak, in that order.',
    'mean ' + CvFmtFloat(Vals[0], 1), Patch, CvAccentGreen);
end;

{ ---- card 2: the same difference, three scores -------------------------- }

procedure BuildDiffCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster);
var
  B: TRasterPlane8;
  X, Y, V, Touched: Integer;
  D1, D2, DI, Manual: Double;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..4] of TRColor;
  N: Int64;
begin
  B := TRasterPlane8.Create;
  B.SetSize(BW, BH, 0);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        if (X >= G668ShiftX) and (Y >= 2) then
            V := Src.Pixel[X - G668ShiftX, Y - 2]
        else
            V := 0;
        B.Pixel[X, Y] := V;
      end;
  try
    N := Int64(BW) * BH;
    D1 := NormDiffPlane(Src, B, ntL1);
    D2 := NormDiffPlane(Src, B, ntL2);
    DI := NormDiffPlane(Src, B, ntInf);

    Manual := 0;
    Touched := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          V := Abs(Integer(Src.Pixel[X, Y]) - Integer(B.Pixel[X, Y]));
          Manual := Manual + V;
          if V > 0 then
              Inc(Touched);
        end;

    Vals[0] := D1 / N;
    Vals[1] := D2 / Sqrt(N);
    Vals[2] := DI;

    Page.AddMetric('DIFF_L1', CvFmtFloat(D1, 0));
    Page.AddMetric('DIFF_L2', CvFmtFloat(D2, 0));
    Page.AddMetric('DIFF_INF', CvFmtFloat(DI, 0));
    Page.AddMetric('DIFF_MEAN', CvFmtFloat(Vals[0], 3));
    Page.AddMetric('DIFF_MANUAL_EQ', CvFmtFloat(Abs(Manual - D1), 0));
    Page.AddMetric('DIFF_TOUCHED', IntToStr(Touched));

    Names[0] := 'mean'; Names[1] := 'rms'; Names[2] := 'max';
    Cols[0] := CvAccentBlue; Cols[1] := CvAccentViolet; Cols[2] := CvAccentRose;

    ClearPatch(Patch);
    { Base 82 puts the value row at 101, and the three lines at 124 / 142 / 160
      clear it; the old base left the value row at 111 and the first line at 124
      over the numbers. }
    BarPlot(Patch, Vals, Names, Cols, 82, 66, 26, 100, 66, 1);
    Patch.DrawText('the same board shifted right 3 and down 2', 6, 124, 9,
      CvDim);
    Patch.DrawText(IntToStr(Touched) + ' pixels differ, L1 total ' +
      CvFmtFloat(D1, 0), 6, 142, 9, CvMuted);
    Patch.DrawText('L1 matches a hand sum exactly: ' +
      CvFmtFloat(Abs(Manual - D1), 0), 6, 160, 9, CvAccentLime);
    Page.AddCard('A difference score depends on the norm',
      'Same planes, three scores: mean ' + CvFmtFloat(Vals[0], 1) + ', rms ' +
      CvFmtFloat(Vals[1], 1) + ', peak ' + CvFmtFloat(DI, 0) + '.',
      'mean ' + CvFmtFloat(Vals[0], 2), Patch, CvAccentBlue);
  finally
    B.Free;
  end;
  Page.AddCardParam(Page.CardCount - 1, 'SHIFTX', IntToStr(G668ShiftX));
end;

{ ---- card 3: same mean, different texture ------------------------------ }

procedure BuildRegionCard(const Page: TCVPage; const Patch: TMRaster);
var
  Flat, Ramp, Check: TRasterPlane8;
  X, Y, V: Integer;
  M1, S1, M2, S2, M3, S3: Double;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..4] of TRColor;
begin
  Flat := FlatPlane(120, 90, 128);
  Ramp := TRasterPlane8.Create;
  Ramp.SetSize(120, 90, 0);
  Check := TRasterPlane8.Create;
  Check.SetSize(120, 90, 0);
  try
    for Y := 0 to 89 do
      for X := 0 to 119 do
        begin
          Ramp.Pixel[X, Y] := X * 255 div 119;
          if ((X div 6) + (Y div 6)) and 1 = 1 then
              V := 255
          else
              V := 0;
          Check.Pixel[X, Y] := V;
        end;

    MeanStdDevPlane(Flat, M1, S1);
    MeanStdDevPlane(Ramp, M2, S2);
    MeanStdDevPlane(Check, M3, S3);

    Vals[0] := S1; Vals[1] := S2; Vals[2] := S3;
    Page.AddMetric('REG_M1', CvFmtFloat(M1, 2));
    Page.AddMetric('REG_M2', CvFmtFloat(M2, 2));
    Page.AddMetric('REG_M3', CvFmtFloat(M3, 2));
    Page.AddMetric('REG_S1', CvFmtFloat(S1, 2));
    Page.AddMetric('REG_S2', CvFmtFloat(S2, 2));
    Page.AddMetric('REG_S3', CvFmtFloat(S3, 2));

    Names[0] := 'flat'; Names[1] := 'ramp'; Names[2] := 'checker';
    Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentRose;

    ClearPatch(Patch);
    BlitPlane(Patch, Flat, 6, 6, 90, 56);
    BlitPlane(Patch, Ramp, 120, 6, 90, 56);
    BlitPlane(Patch, Check, 234, 6, 90, 56);
    Patch.DrawText('means ' + CvFmtFloat(M1, 1) + ' / ' + CvFmtFloat(M2, 1) +
      ' / ' + CvFmtFloat(M3, 1), 6, 68, 9, CvMuted);
    Patch.DrawText('deviations ' + CvFmtFloat(S1, 1) + ' / ' + CvFmtFloat(S2, 1) +
      ' / ' + CvFmtFloat(S3, 1), 6, 82, 9, CvAccentRose);
    Patch.DrawText('population deviation, divided by N', 6, 96, 9, CvMuted);
    BarPlot(Patch, Vals, Names, Cols, 148, 40, 24, 104, 70, -1);
    Page.AddCard('The mean says nothing about texture',
      'Flat, ramp and checker all average 128; deviations 0, 74 and 127.',
      'std ' + CvFmtFloat(S3, 0), Patch, CvAccentRose);
  finally
    Check.Free; Ramp.Free; Flat.Free;
  end;
end;

{ ---- card 4: first of several equal maxima ------------------------------ }

procedure BuildLocCard(const Page: TCVPage; const Patch: TMRaster);
var
  Src: TRasterPlane8;
  Loc: TCVTOOLMinMaxLoc;
  OK: Boolean;
  Ties, X, Y, MX, MY: Integer;
begin
  Src := BuildBoard;
  try
    { Three pixels all reach 255. }
    Src.Pixel[200, 50] := 255;
    Src.Pixel[60, 180] := 255;
    Src.Pixel[260, 200] := 255;

    OK := MinMaxLocPlane(Src, Loc);
    Ties := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        if Src.Pixel[X, Y] = Loc.MaxValue then
            Inc(Ties);

    Page.AddMetric('LOC_VALID', BoolToStr(OK, True));
    Page.AddMetric('LOC_MAX', IntToStr(Loc.MaxValue));
    Page.AddMetric('LOC_MAX_XY', IntToStr(Loc.MaxX) + ',' + IntToStr(Loc.MaxY));
    Page.AddMetric('LOC_TIES', IntToStr(Ties));
    Page.AddMetric('LOC_MIN_XY', IntToStr(Loc.MinX) + ',' + IntToStr(Loc.MinY));

    ClearPatch(Patch);
    BlitPlane(Patch, Src, 8, 10, 150, 112);

    { Ring around the pixel the routine reported. }
    MX := 8 + Loc.MaxX * 150 div BW;
    MY := 10 + Loc.MaxY * 112 div BH;
    for Y := -8 to 8 do
      for X := -8 to 8 do
        if (Abs(X) > 5) or (Abs(Y) > 5) then
            if (MX + X >= 0) and (MX + X < 336) and (MY + Y >= 0) and
               (MY + Y < 172) then
                Patch.Pixel[MX + X, MY + Y] := CvAccentGreen;

    { Two dashes for the maxima it skipped. }
    MX := 8 + 60 * 150 div BW;
    MY := 10 + 180 * 112 div BH;
    for X := -5 to 5 do
      if (MX + X >= 0) and (MX + X < 336) then
          Patch.Pixel[MX + X, MY] := CvDim;
    MX := 8 + 260 * 150 div BW;
    MY := 10 + 200 * 112 div BH;
    for X := -5 to 5 do
      if (MX + X >= 0) and (MX + X < 336) then
          Patch.Pixel[MX + X, MY] := CvDim;

    Patch.DrawText('max ' + IntToStr(Loc.MaxValue) + ' at ' +
      IntToStr(Loc.MaxX) + ',' + IntToStr(Loc.MaxY), 170, 18, 9, CvAccentGreen);
    Patch.DrawText('ties at 60,180 and 260,200', 170, 32, 9, CvDim);
    Patch.DrawText('first in raster order wins,', 170, 54, 9, CvMuted);
    Patch.DrawText('not the leftmost and not', 170, 68, 9, CvMuted);
    Patch.DrawText('the last one written', 170, 82, 9, CvMuted);
    Patch.DrawText(IntToStr(Ties) + ' pixels hold the peak', 170, 106, 9,
      CvAccentCyan);
    Patch.DrawText('min ' + IntToStr(Loc.MinValue) + ' at ' +
      IntToStr(Loc.MinX) + ',' + IntToStr(Loc.MinY), 170, 120, 9, CvDim);
    Patch.DrawText('row major: y first, then x', 170, 144, 9, CvMuted);
    Page.AddCard('MinMaxLoc returns the first of equals',
      'Three pixels hold 255; the first in raster order is the one reported.',
      'max at ' + IntToStr(Loc.MaxX) + ',' + IntToStr(Loc.MaxY), Patch,
      CvAccentGreen);
  finally
    Src.Free;
  end;
end;

{ ---- card 5: the sum needs sixty four bits ----------------------------- }

procedure BuildSumCard(const Page: TCVPage; const Patch: TMRaster);
var
  Big: TRasterPlane8;
  Total: Int64;
  Wrapped32: Int32;
  N: Int64;
begin
  N := Int64(G668Big) * G668Big;
  Big := FlatPlane(G668Big, G668Big, 255);
  try
    Total := SumPlane(Big);
    Wrapped32 := Int32(Total and $FFFFFFFF);

    Page.AddMetric('SUM_PIXELS', IntToStr(N));
    Page.AddMetric('SUM_TOTAL', IntToStr(Total));
    Page.AddMetric('SUM_INT32', IntToStr(Wrapped32));
    Page.AddMetric('SUM_FITS32', BoolToStr(Total <= High(Int32), True));
    Page.AddMetric('SUM_MEAN', CvFmtFloat(Total / N, 2));

    ClearPatch(Patch);
    BlitPlane(Patch, Big, 8, 12, 44, 33);
    Patch.DrawText(IntToStr(G668Big) + ' x ' + IntToStr(G668Big) + ' of 255',
      62, 14, 9, CvDim);
    Patch.DrawText(IntToStr(N) + ' pixels', 62, 28, 9, CvDim);

    Patch.DrawText('SumPlane returns Int64', 8, 62, 9, CvAccentLime);
    Patch.DrawText('total ' + IntToStr(Total), 8, 76, 9, CvAccentLime);
    Patch.DrawText('2^31 is only ' + IntToStr(Int64(1) shl 31), 8, 96, 9,
      CvMuted);
    Patch.DrawText('narrowed to Int32: ' + IntToStr(Wrapped32), 8, 112, 9,
      CvAccentRose);
    Patch.DrawText('a negative area from a plane of 255', 8, 126, 9,
      CvAccentRose);
    Patch.DrawText('the mean is still right at ' + CvFmtFloat(Total / N, 2),
      8, 148, 9, CvAccentCyan);
    Patch.DrawText('overflow needs 16.7 megapixels, one big tile', 8, 162, 9,
      CvMuted);
    Page.AddCard('A megapixel of 255 overflows Int32',
      '16.7M pixels of 255 sum past 2^31: the Int64 return is not optional.',
      CvFmtFloat(Total / 1e9, 2) + 'e9 total', Patch, CvAccentRose);
  finally
    Big.Free;
  end;
  Page.AddCardParam(Page.CardCount - 1, 'BIGW', IntToStr(G668Big));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Vals: array[0..4] of Double;
  Names: array[0..4] of string;
  Cols: array[0..4] of TRColor;
  I, J: Integer;
  D: Double;
  Loc: TCVTOOLMinMaxLoc;
  MP: Double;
begin
  MP := BW * BH / 1000000;

  Perf.Start;
  for J := 1 to 200 do D := NormPlane(Src, ntL1);
  Perf.Stop('c1', 'L1');

  Perf.Start;
  for J := 1 to 200 do D := NormPlane(Src, ntL2);
  Perf.Stop('c2', 'L2');

  Perf.Start;
  for J := 1 to 200 do D := NormPlane(Src, ntInf);
  Perf.Stop('c3', 'Inf');

  Perf.Start;
  for J := 1 to 200 do MeanStdDevPlane(Src, D, D);
  Perf.Stop('c4', 'mean');

  Perf.Start;
  for J := 1 to 200 do MinMaxLocPlane(Src, Loc);
  Perf.Stop('c5', 'minmax');

  Vals[0] := Perf.ByName('c1').Milliseconds / 200 / MP * 1000;
  Vals[1] := Perf.ByName('c2').Milliseconds / 200 / MP * 1000;
  Vals[2] := Perf.ByName('c3').Milliseconds / 200 / MP * 1000;
  Vals[3] := Perf.ByName('c4').Milliseconds / 200 / MP * 1000;
  Vals[4] := Perf.ByName('c5').Milliseconds / 200 / MP * 1000;

  for I := 0 to 4 do
      Page.AddMetric('COST_C' + IntToStr(I), CvFmtFloat(Vals[I], 1));

  Names[0] := 'L1'; Names[1] := 'L2'; Names[2] := 'Inf';
  Names[3] := 'mean'; Names[4] := 'minmax';
  Cols[0] := CvAccentGreen; Cols[1] := CvAccentCyan; Cols[2] := CvAccentBlue;
  Cols[3] := CvAccentViolet; Cols[4] := CvAccentRose;

  ClearPatch(Patch);
  { Base 78 puts the value row at 97; the notes start at 121. }
  BarPlot(Patch, Vals, Names, Cols, 78, 52, 18, 64, 46, 1);
  Patch.DrawText('microseconds per megapixel, 200 passes each', 6, 121, 9,
    CvDim);
  Patch.DrawText('L2 costs its root once, not once per pixel', 6, 139, 9,
    CvMuted);
  { The single pass line repeated the card blurb, and a fourth row would have
    run off this 184 px patch. }
  Patch.DrawText('L1 ' + CvFmtFloat(Vals[0], 0) + ' vs L2 ' +
    CvFmtFloat(Vals[1], 0) + ' us per megapixel', 6, 157, 9, CvMuted);
  Page.AddCard('Every statistic is a single pass',
    'All five walk the plane once; the root in L2 is paid once, not per pixel.',
    CvFmtFloat(Vals[0], 0) + ' us/MP', Patch, CvAccentGreen);
end;

procedure TCV668Page.Build;
var
  Src: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Src := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildBoard;

    NewPatch; BuildNormCard(Self, Src, Patch);
    NewPatch; BuildDiffCard(Self, Src, Patch);
    NewPatch; BuildRegionCard(Self, Patch);
    NewPatch; BuildLocCard(Self, Patch);
    NewPatch; BuildSumCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('L1, L2 and Linf only nest as mean <= rms <= peak because a byte ' +
      'plane carries no negative values.');
    AddNote('MinMaxLocPlane scans in raster order, so a tie goes to the ' +
      'smallest y and then the smallest x.');
    AddNote('MeanStdDevPlane returns the population deviation, divided by N, ' +
      'not by N minus one.');
  finally
    Perf.Free;
    if Src <> nil then Src.Free;
  end;
end;

constructor TCV668Page.Create;
begin
  inherited Create('_668_CvTool_StatsNorms', 'Statistics: norms, ties, 64 bit sums',
    'Six numbers, each with a type or an ordering trap behind it.');
  G668ShiftX := 3;
  G668Big := 4096;

end;

function CreatePage: TCVPage;
begin
  Result := TCV668Page.Create;
end;

end.
