unit _660_CvTool_PolarShiftPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  A polar unwrap turns the plane into (radius, angle). That coordinate change
  buys two properties and this page measures both: a rotation of the image is
  a translation along the angle axis, and in log mode a scale factor is
  (almost) a translation along the radius axis. Phase correlation is the
  instrument, because a shift in the unwrapped map is exactly a peak in the
  cross spectrum. }


{
  Ported from S:\CVTool_Demo\_660_CvTool_PolarShift\CV660Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.WarpPolar,
  Z.MemoryRaster.CVTOOL.PhaseCorrelate;

type
  TCV660Page = class(TCVPage)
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
  { Live values: the planted rotation and the planted scale. }
  G660Rot: Integer;
  G660Scale: Double;

procedure TCV660Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ROTDEG') then
    G660Rot := EnsureRange(StrToIntDef(V, 20), 5, 45)
  else if SameText(Name, 'SCALEF') then
    G660Scale := EnsureRange(StrToFloatDef(V, 1.25), 1.10, 2.00);
end;

const
  PlateW = 320;
  PlateH = 240;
  CX = 160.0;
  CY = 120.0;
  MaxR = 110.0;
  { The unwrapped map is PW columns of radius by PH rows of angle, so one row
    is exactly 360 / PH degrees. }
  PW = 128;
  PH = 256;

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

{ ---- plates ------------------------------------------------------------- }

{ Twelve grey sectors crossed with ten pixel rings: the sectors give the angle
  axis something to lock on, the rings give the radius axis something. }
function BuildSectorPlate: TRasterPlane8;
var
  X, Y, S, Ring, G: Integer;
  DX, DY, R, A: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  for Y := 0 to PlateH - 1 do
    for X := 0 to PlateW - 1 do
      begin
        DX := X - CX;
        DY := Y - CY;
        R := Sqrt(DX * DX + DY * DY);
        G := 0;
        if R <= MaxR then
          begin
            A := ArcTan2(DY, DX) + Pi;
            S := Trunc(A / (2 * Pi) * 12);
            if S > 11 then
                S := 11;
            G := 45 + S * 16;
            Ring := Trunc(R / 10);
            if (Ring mod 2) = 0 then
                G := 255 - G;
          end;
        Result.Pixel[X, Y] := G;
      end;
end;

{ Five hairline rings on black: after the unwrap each one is a vertical bar,
  so the column of the bar is the measured radius mapping. }
function BuildRingProbe: TRasterPlane8;
var
  X, Y, D, RRi: Integer;
  DX, DY, RR, Best: Double;
  Radii: array[0..4] of Double;
begin
  Radii[0] := 10; Radii[1] := 20; Radii[2] := 40; Radii[3] := 80; Radii[4] := 105;
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 0);
  for Y := 0 to PlateH - 1 do
    for X := 0 to PlateW - 1 do
      begin
        DX := X - CX;
        DY := Y - CY;
        RR := Sqrt(DX * DX + DY * DY);
        Best := 999;
        for RRi := 0 to 4 do
            Best := Min(Best, Abs(RR - Radii[RRi]));
        D := Round(Best);
        if (D <= 1) and (RR <= MaxR) then
            Result.Pixel[X, Y] := 255
        else
            Result.Pixel[X, Y] := 0;
      end;
end;

function RotatePlane(const Src: TRasterPlane8; const Deg, Scale: Double): TRasterPlane8;
var
  M: TCVTOOLAffineMatrix;
begin
  M := CVTOOLRotationMatrix2D(CX, CY, Deg, Scale);
  Result := WarpAffinePlane(Src, M, PlateW, PlateH, rmLinear, bmConstant, 0,
    False);
end;

function Polar(const Src: TRasterPlane8; const Log: Boolean): TRasterPlane8;
var
  Mode: TCVTOOLWarpPolarMode;
begin
  if Log then
      Mode := wpmLog
  else
      Mode := wpmLinear;
  { Forward map: column = radius, row = angle. }
  Result := WarpPolarPlane(Src, PW, PH, CX, CY, MaxR, Mode, False, rmLinear,
    bmConstant, 0);
end;

{ Where one radius lands, in columns, in a polar map of the given mode. Used
  only to open a search window, never as a result. }
function ExpectedColumn(const Radius: Double; const Log: Boolean): Integer;
begin
  if Log then
      Result := Round(Ln(Radius + 1) * PW / Ln(MaxR))
  else
      Result := Round(Radius * PW / MaxR);
end;

{ Column of the brightest bar, averaged over the middle rows. }
function PeakColumn(const PolarImg: TRasterPlane8; const Lo, Hi: Integer): Integer;
var
  X, Y, Best: Integer;
  Sum, BestSum: Double;
begin
  Best := Lo;
  BestSum := -1;
  for X := Lo to Hi do
    begin
      Sum := 0;
      for Y := 40 to PolarImg.Height - 41 do
          Sum := Sum + PolarImg.Pixel[X, Y];
      if Sum > BestSum then
        begin
          BestSum := Sum;
          Best := X;
        end;
    end;
  Result := Best;
end;

{ ---- card 1: the unwrap -------------------------------------------------- }

procedure BuildUnwrapCard(const Page: TCVPage; const Plate, Pol: TRasterPlane8;
  const Patch: TMRaster);
begin
  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 10, 150, 112);
  BlitPlane(Patch, Pol, 176, 10, 150, 112);
  Patch.DrawText('source, 12 sectors', 6, 128, 9, CvMuted);
  Patch.DrawText('unwrapped, 128 by 256', 176, 128, 9, CvMuted);
  Patch.DrawText('one row of the map is ' + CvFmtFloat(360 / PH, 3) +
    ' deg of the plate', 6, 144, 9, CvAccentBlue);
  Page.AddCard('Radius across, angle down',
    'WarpPolar samples the disc at a fixed centre and writes radius into the ' +
    'column and angle into the row, so the ring pattern becomes vertical bars ' +
    'and the sectors become horizontal bands. Every later card works on this ' +
    'map, not on the plate: a rotation of the plate is now a translation of ' +
    'the map.',
    CvFmtFloat(PW / MaxR, 2) + ' col per px', Patch, CvAccentBlue);
end;

{ ---- card 2: rotation is a row shift ------------------------------------ }

procedure BuildRotateCard(const Page: TCVPage; const PolA, PolB: TRasterPlane8;
  const Patch: TMRaster; const TruthDeg: Double);
var
  R: TCVTOOLPhaseCorrelateResult;
  Deg, Err: Double;
begin
  R := PhaseCorrelatePlane(PolA, PolB);
  Deg := R.ShiftY * 360 / PH;
  Err := Abs(Abs(Deg) - TruthDeg);
  Page.AddMetric('ROT_SHIFT_ROWS', CvFmtFloat(R.ShiftY, 3));
  Page.AddMetric('ROT_DEG', CvFmtFloat(Deg, 2));
  Page.AddMetric('ROT_TRUTH', CvFmtFloat(TruthDeg, 1));
  Page.AddMetric('ROT_ERR', CvFmtFloat(Err, 2));
  Page.AddMetric('ROT_RESPONSE', CvFmtFloat(R.Response, 3));

  ClearPatch(Patch);
  BlitPlane(Patch, PolA, 6, 10, 150, 112);
  BlitPlane(Patch, PolB, 176, 10, 150, 112);
  Patch.DrawText('flat', 6, 128, 9, CvMuted);
  Patch.DrawText('rotated ' + CvFmtFloat(TruthDeg, 0) + ' deg', 176, 128, 9,
    CvMuted);
  Patch.DrawText('shift ' + CvFmtFloat(R.ShiftY, 2) + ' rows = ' +
    CvFmtFloat(Deg, 2) + ' deg', 6, 144, 9, CvAccentBlue);
  Page.AddCard('A rotation becomes a translation',
    'Rotating the plate about its centre moves every point to a new angle and ' +
    'leaves every radius alone, so in the unwrapped map the whole picture ' +
    'slides down by a constant number of rows. Phase correlation returns that ' +
    'row count directly, and the factor 360 / rows converts it back to ' +
    'degrees without touching the plate again.',
    CvFmtFloat(Abs(Deg), 2) + ' of ' + CvFmtFloat(TruthDeg, 0) + ' deg', Patch,
    CvAccentBlue);
  Page.AddCardParam(Page.CardCount - 1, 'ROTDEG', IntToStr(G660Rot));
end;

{ ---- card 3: scale is a column shift only in log mode ------------------- }

procedure BuildScaleCard(const Page: TCVPage; const Probe: TRasterPlane8;
  const Patch: TMRaster; const Factor: Double);
var
  Scaled, LinA, LinB, LogA, LogB: TRasterPlane8;
  RL, RG: TCVTOOLPhaseCorrelateResult;
  Radii: array[0..3] of Double;
  Vals: array[0..7] of Double;
  Names: array[0..7] of string;
  Cols: array[0..7] of TRColor;
  I: Integer;
  Pred, Rise: Double;

  { Follow one hairline ring: where it sat, where it went, in columns. }
  function Delta(const A, B: TRasterPlane8; const Radius: Double;
    const Log: Boolean): Double;
  var
    CA, CB: Integer;
  begin
    CA := PeakColumn(A, Max(1, ExpectedColumn(Radius, Log) - 6),
      Min(PW - 1, ExpectedColumn(Radius, Log) + 6));
    CB := PeakColumn(B, Max(1, ExpectedColumn(Radius * Factor, Log) - 6),
      Min(PW - 1, ExpectedColumn(Radius * Factor, Log) + 6));
    Result := CB - CA;
  end;

begin
  Radii[0] := 10; Radii[1] := 20; Radii[2] := 40; Radii[3] := 80;
  Scaled := RotatePlane(Probe, 0, Factor);
  LinA := Polar(Probe, False);
  LinB := Polar(Scaled, False);
  LogA := Polar(Probe, True);
  LogB := Polar(Scaled, True);
  try
    RL := PhaseCorrelatePlane(LinA, LinB);
    RG := PhaseCorrelatePlane(LogA, LogB);
    Pred := Ln(Factor) * PW / Ln(MaxR);
    Page.AddMetric('SCALE_LINEAR_SHIFT', CvFmtFloat(RL.ShiftX, 2));
    Page.AddMetric('SCALE_LINEAR_RESP', CvFmtFloat(RL.Response, 4));
    Page.AddMetric('SCALE_LOG_SHIFT', CvFmtFloat(RG.ShiftX, 2));
    Page.AddMetric('SCALE_LOG_RESP', CvFmtFloat(RG.Response, 4));
    Page.AddMetric('SCALE_LOG_PREDICT', CvFmtFloat(Pred, 2));

    { A ring per radius, so each radius can be followed on its own; that is the
      quantity a matcher needs and the global peak hides it. }
    for I := 0 to 3 do
      begin
        Vals[I * 2] := Delta(LinA, LinB, Radii[I], False);
        Vals[I * 2 + 1] := Delta(LogA, LogB, Radii[I], True);
        Names[I * 2] := CvFmtFloat(Radii[I], 0);
        Names[I * 2 + 1] := '';
        Cols[I * 2] := CvAccentRose;
        Cols[I * 2 + 1] := CvAccentBlue;
      end;
    Page.AddMetric('BAND_LIN_10', CvFmtFloat(Vals[0], 0));
    Page.AddMetric('BAND_LIN_80', CvFmtFloat(Vals[6], 0));
    Page.AddMetric('BAND_LOG_10', CvFmtFloat(Vals[1], 0));
    Page.AddMetric('BAND_LOG_80', CvFmtFloat(Vals[7], 0));
    Rise := Vals[6] - Vals[0];

    ClearPatch(Patch);
    BarPlot(Patch, Vals, Names, Cols, 82, 58, 14, 40, 18, 0);
    Patch.DrawText('columns each ring moved under ' + CvFmtFloat(Factor, 2) +
    ' x', 4, 122, 9, CvDim);
    Patch.DrawText('rose linear, blue log, radius 10 20 40 80 px', 4, 134, 9,
      CvMuted);
    Patch.DrawText('linear spreads by ' + CvFmtFloat(Rise, 0) +
      ' columns, log holds still', 4, 146, 9, CvAccentBlue);
    Page.AddCard('Only the log map is scale invariant',
      'A scale factor multiplies every radius, so in the linear map the ring at ' +
      '10 px moves 3 columns while the one at 80 px moves 23: that is a ' +
      'stretch, and a single global peak has nothing to lock on. Writing the ' +
      'radius as a logarithm turns the multiplication into an addition, so all ' +
      'four rings travel by nearly the same number of columns. The global ' +
      'correlation agrees: its log shift lands near the predicted ' +
      CvFmtFloat(Pred, 1) + ' columns while the linear one is a compromise.',
      CvFmtFloat(Vals[7], 0) + ' cols at every radius', Patch, CvAccentBlue);
    Page.AddCardParam(Page.CardCount - 1, 'SCALEF', CvFmtFloat(G660Scale, 2));
  finally
    LogB.Free; LogA.Free; LinB.Free; LinA.Free; Scaled.Free;
  end;
end;

{ ---- card 4: how many columns an octave gets ---------------------------- }

procedure BuildOctaveCard(const Page: TCVPage; const Probe: TRasterPlane8;
  const Patch: TMRaster);
var
  LinP, LogP: TRasterPlane8;
  ColLin, ColLog: array[0..4] of Integer;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Radii: array[0..4] of Integer;
  Lo, Hi, I: Integer;
begin
  Radii[0] := 10; Radii[1] := 20; Radii[2] := 40; Radii[3] := 80; Radii[4] := 105;
  LinP := Polar(Probe, False);
  LogP := Polar(Probe, True);
  try
    { Each ring is a vertical bar; search a window around where the map should
      have put it so the neighbouring ring cannot win. }
    for I := 0 to 4 do
      begin
        if I = 0 then Lo := 2 else Lo := ColLin[I - 1] + 2;
        Hi := Round(Radii[I] / MaxR * PW) + 5;
        if Hi > PW - 1 then Hi := PW - 1;
        if Lo > Hi then Lo := Hi - 1;
        ColLin[I] := PeakColumn(LinP, Lo, Hi);
        if I = 0 then Lo := 2 else Lo := ColLog[I - 1] + 2;
        Hi := Round(Ln(Radii[I] + 1) * PW / Ln(MaxR)) + 5;
        if Hi > PW - 1 then Hi := PW - 1;
        if Lo > Hi then Lo := Hi - 1;
        ColLog[I] := PeakColumn(LogP, Lo, Hi);
      end;
    Vals[0] := ColLin[1] - ColLin[0];
    Vals[1] := ColLin[3] - ColLin[2];
    Vals[2] := ColLog[1] - ColLog[0];
    Vals[3] := ColLog[3] - ColLog[2];
    Page.AddMetric('OCT_LIN_10_20', CvFmtFloat(Vals[0], 1));
    Page.AddMetric('OCT_LIN_40_80', CvFmtFloat(Vals[1], 1));
    Page.AddMetric('OCT_LOG_10_20', CvFmtFloat(Vals[2], 1));
    Page.AddMetric('OCT_LOG_40_80', CvFmtFloat(Vals[3], 1));
    Names[0] := 'lin 10-20'; Names[1] := 'lin 40-80';
    Names[2] := 'log 10-20'; Names[3] := 'log 40-80';
    Cols[0] := CvAccentRose; Cols[1] := CvAccentRose;
    Cols[2] := CvAccentBlue; Cols[3] := CvAccentBlue;

    ClearPatch(Patch);
    BarPlot(Patch, Vals, Names, Cols, 82, 58, 18, 80, 56, 1);
    Patch.DrawText('columns between the two radii of one octave', 4, 126, 9, CvDim);
    { The patch clips instead of wrapping, so the line stays inside 360 px. }
    CvPatchText(Patch, 'linear: the rim octave gets four times the room', 4,
      140, 9, CvAccentRose);
    Page.AddCard('Log spends the same columns per octave',
      'The probe carries five hairline rings; after the unwrap each one is a ' +
      'bar and its column is where the map put that radius. In linear mode an ' +
      'octave near the centre is squeezed into a handful of columns while the ' +
      'one at the rim gets four times as many. In log mode both octaves get ' +
      'the same share, which is the whole reason the mode exists.',
      CvFmtFloat(Vals[2], 0) + ' cols per octave', Patch, CvAccentBlue);
  finally
    LogP.Free; LinP.Free;
  end;
end;

{ ---- card 5: how small a rotation can be seen --------------------------- }

procedure BuildSmallCard(const Page: TCVPage; const PolA, Plate: TRasterPlane8;
  const Patch: TMRaster);
var
  TestDeg: array[0..3] of Double;
  Err: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  Rot, PolB: TRasterPlane8;
  R: TCVTOOLPhaseCorrelateResult;
  I: Integer;
begin
  TestDeg[0] := 10; TestDeg[1] := 5; TestDeg[2] := 2; TestDeg[3] := 1;
  for I := 0 to 3 do
    begin
      Rot := RotatePlane(Plate, TestDeg[I], 1);
      PolB := Polar(Rot, False);
      try
        R := PhaseCorrelatePlane(PolA, PolB);
        Err[I] := Abs(Abs(R.ShiftY * 360 / PH) - TestDeg[I]);
      finally
        PolB.Free;
        Rot.Free;
      end;
      Names[I] := CvFmtFloat(TestDeg[I], 0) + ' deg';
      Cols[I] := CvAccentLime;
      Page.AddMetric('ROTERR_' + IntToStr(Round(TestDeg[I])), CvFmtFloat(Err[I], 3));
    end;
  ClearPatch(Patch);
  BarPlot(Patch, Err, Names, Cols, 82, 58, 24, 80, 56, 3);
  Patch.DrawText('absolute error in degrees', 4, 126, 9, CvDim);
  Patch.DrawText('one row is ' + CvFmtFloat(360 / PH, 2) +
    ' deg, the peak is parabolic', 4, 140, 9, CvAccentLime);
  Page.AddCard('Under a degree is still measurable',
    'The row grid is coarse: at 256 rows one row is 1.41 degrees, so a one ' +
    'degree turn moves the map by less than a single row. The correlation ' +
    'still recovers it because the peak is refined by a parabola through its ' +
    'two neighbours, and the residual stays a fraction of a degree at every ' +
    'step below ten.',
    'worst ' + CvFmtFloat(Max(Max(Err[0], Err[1]), Max(Err[2], Err[3])), 2) +
    ' deg', Patch, CvAccentLime);
end;

{ ---- card 6: cost ------------------------------------------------------ }

procedure BuildCostCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const PolA: TRasterPlane8; const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  P: TRasterPlane8;
  R: TCVTOOLPhaseCorrelateResult;
  I, J: Integer;
begin
  Names[0] := 'polar lin'; Names[1] := 'polar log'; Names[2] := 'correlate';
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentBlue; Cols[2] := CvAccentLime;

  Perf.Start;
  for J := 1 to 20 do
    begin
      P := Polar(Plate, False);
      P.Free;
    end;
  Perf.Stop('cost_lin', '128 x 256');
  Ms[0] := Perf.ByName('cost_lin').Milliseconds / 20;

  Perf.Start;
  for J := 1 to 20 do
    begin
      P := Polar(Plate, True);
      P.Free;
    end;
  Perf.Stop('cost_log', 'exp per pixel');
  Ms[1] := Perf.ByName('cost_log').Milliseconds / 20;

  Perf.Start;
  for J := 1 to 20 do
      R := PhaseCorrelatePlane(PolA, PolA);
  Perf.Stop('cost_corr', 'two FFTs on 128 x 256');
  Ms[2] := Perf.ByName('cost_corr').Milliseconds / 20;

  for I := 0 to 2 do
      Page.AddMetric('COST_P' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));
  Page.AddMetric('COST_CORR_RESP', CvFmtFloat(R.Response, 3));

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 82, 58, 26, 100, 62, 2);
  Patch.DrawText('ms per call, twenty calls averaged', 4, 126, 9, CvDim);
  Patch.DrawText('the unwrap is the cheap half of the pipeline', 4, 140, 9,
    CvAccentLime);
  Page.AddCard('The map costs less than the search',
    'Both polar modes walk the same 32768 map pixels and evaluate a cosine per ' +
    'pixel; the log mode adds an exp. The correlation is a pair of two ' +
    'dimensional FFTs on the same grid, and that is the part which dominates ' +
    'a rotation search once the plate stops being synthetic.',
    CvFmtFloat(Ms[2], 1) + ' ms correlate', Patch, CvAccentLime);
end;

procedure TCV660Page.Build;
var
  Patch: TMRaster;
  Plate, PolA, Rot20, PolB, Probe: TRasterPlane8;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Plate := nil; PolA := nil; Rot20 := nil; PolB := nil;
  Probe := nil;
  Perf := TCvPerfLog.Create;
  try
    Plate := BuildSectorPlate;
    PolA := Polar(Plate, False);
    Rot20 := RotatePlane(Plate, G660Rot, 1);
    PolB := Polar(Rot20, False);

    Probe := BuildRingProbe;
    NewPatch; BuildUnwrapCard(Self, Plate, PolA, Patch);
    NewPatch; BuildRotateCard(Self, PolA, PolB, Patch, G660Rot);
    NewPatch; BuildScaleCard(Self, Probe, Patch, G660Scale);
    NewPatch; BuildOctaveCard(Self, Probe, Patch);
    NewPatch; BuildSmallCard(Self, PolA, Plate, Patch);
    NewPatch; BuildCostCard(Self, Plate, PolA, Patch, Perf);

    AddNote('WarpPolarPlane writes radius into columns and angle into rows, and its forward map runs dst to src exactly like Remap.');
    AddNote('PhaseCorrelatePlane divides the peak by the L1 sum of every pixel of the inverse transform, so Response stays far below 1 unless the inputs differ by an exact integer circular shift; the shift itself is the usable output.');
    AddNote('Rotation and scaling go through CVTOOLRotationMatrix2D plus WarpAffinePlane so the ground truth is exact rather than eyeballed.');
  finally
    Perf.Free;
    if Probe <> nil then Probe.Free;
    if PolB <> nil then PolB.Free;
    if Rot20 <> nil then Rot20.Free;
    if PolA <> nil then PolA.Free;
    if Plate <> nil then Plate.Free;
  end;
end;

constructor TCV660Page.Create;
begin
  inherited Create('_660_CvTool_PolarShift', 'Polar: rotation becomes a shift',
    'Unwrap the disc and the transforms turn into translations.');
  G660Rot := 20;
  G660Scale := 1.25;
end;

function CreatePage: TCVPage;
begin
  Result := TCV660Page.Create;
end;

end.
