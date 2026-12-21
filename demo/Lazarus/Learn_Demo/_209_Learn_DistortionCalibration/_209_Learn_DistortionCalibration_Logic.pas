unit _209_Learn_DistortionCalibration_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 209: lens distortion calibration.

  A synthetic camera target (dot grid plus concentric rings) is warped with a
  known radial barrel model.  BuildDistortionModel_Polynomial fits the forward
  radius mapping from calibration pairs, and ProcessDistortionRaster_Polynomial
  applies the inverse warp.  The corrected image is compared with the ideal
  target pixel by pixel.

  The target is deliberately simple: straight grid segments and circular rings
  make radial distortion easy to see without a photographic scene.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  Z.Learn.Distortion,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TDistortionLab = class
  public
    Ideal, Distorted, Corrected: TMRaster;
    Model: TBarycentricInterpolant;
    ModelOK: Boolean;
    Degree, PairCount: Integer;
    RMS, MaxResidual, ImageMAE, BadPct: Double;
    constructor Create;
    destructor Destroy; override;
  end;

function BuildDistortionLab: TDistortionLab;
procedure RenderDistortionLab(const Lab: TDistortionLab;
  const C: TLearnCanvas; const Width, Height: Integer);
function BuildDistortionReport(const Lab: TDistortionLab): string;

implementation

const
  TARGET_SIZE = 300;
  TARGET_CENTER = 150;
  TARGET_RMAX = 120.0;
  BARREL_K = 0.15;
  MODEL_DEGREE = 3;
  MODEL_PAIRS = 121;
  PANEL_Y = 94;
  PANEL_W = 430;
  PANEL_H = 310;
  IMAGE_SIZE = 250;
  KPI_Y = 414;
  CHART_Y = 500;
  CHART_H = 96;

function ForwardRadius(const R: Double): Double;
begin
  Result := R * (1 + BARREL_K * Sqr(R / TARGET_RMAX));
end;

function WarpedPoint(const X, Y: Double; const Distorted: Boolean): TVec2;
var
  DX, DY, R, Scale: Double;
begin
  DX := X - TARGET_CENTER;
  DY := Y - TARGET_CENTER;
  R := Sqrt(Sqr(DX) + Sqr(DY));
  if R < 1E-9 then
      Exit(Vec2(TARGET_CENTER, TARGET_CENTER));
  if Distorted then
      Scale := ForwardRadius(R) / R
  else
      Scale := 1.0;
  Result := Vec2(TARGET_CENTER + DX * Scale, TARGET_CENTER + DY * Scale);
end;

procedure PlotPixel(const R: TMRaster; const X, Y: Integer;
  const Color: TRasterColor);
begin
  if (X >= 0) and (Y >= 0) and (X < R.Width) and (Y < R.Height) then
      R.FastPixel[X, Y] := Color;
end;

procedure DrawLinePx(const R: TMRaster;
  const X1, Y1, X2, Y2: Double; const Color: TRasterColor);
var
  Steps, I: Integer;
  X, Y: Double;
begin
  Steps := Trunc(Max(Abs(X2 - X1), Abs(Y2 - Y1)));
  if Steps <= 0 then
    begin
      PlotPixel(R, Round(X1), Round(Y1), Color);
      Exit;
    end;
  for I := 0 to Steps do
    begin
      X := X1 + (X2 - X1) * I / Steps;
      Y := Y1 + (Y2 - Y1) * I / Steps;
      PlotPixel(R, Round(X), Round(Y), Color);
    end;
end;

procedure DrawDotPx(const R: TMRaster; const P: TVec2;
  const Radius: Integer; const Color: TRasterColor);
 var
  DX, DY: Integer;
begin
  for DY := -Radius to Radius do
    for DX := -Radius to Radius do
      if Sqr(DX) + Sqr(DY) <= Sqr(Radius) then
          PlotPixel(R, Round(P[0]) + DX, Round(P[1]) + DY, Color);
end;

procedure DrawRingPx(const R: TMRaster; const Radius: Double;
  const Distorted: Boolean; const Color: TRasterColor);
var
  I: Integer;
  Ang: Double;
  P: TVec2;
begin
  for I := 0 to 719 do
    begin
      Ang := I * 2 * Pi / 720;
      P := WarpedPoint(TARGET_CENTER + Radius * Cos(Ang),
        TARGET_CENTER + Radius * Sin(Ang), Distorted);
      PlotPixel(R, Round(P[0]), Round(P[1]), Color);
    end;
end;

function BuildTarget(const Distorted: Boolean): TMRaster;
var
  I, J: Integer;
  X, Y: Double;
  P, P1, P2: TVec2;
  Inside: array[0..8, 0..8] of Boolean;
  GridColor, DotColor, RingColor: TRasterColor;
begin
  Result := NewRaster();
  Result.SetSize(TARGET_SIZE, TARGET_SIZE, RasterColor(10, 14, 22, 255));
  GridColor := RasterColor(62, 92, 124, 210);
  DotColor := RasterColor(238, 243, 250, 255);
  RingColor := RasterColor(255, 205, 86, 230);

  FillChar(Inside, SizeOf(Inside), 0);
  for J := 0 to 8 do
    for I := 0 to 8 do
      begin
        X := 30 + I * 30;
        Y := 30 + J * 30;
        Inside[I, J] := Sqrt(Sqr(X - TARGET_CENTER) + Sqr(Y - TARGET_CENTER))
          <= TARGET_RMAX;
      end;

  { Grid segments first, so dots sit on top. }
  for J := 0 to 8 do
    for I := 0 to 7 do
      if Inside[I, J] and Inside[I + 1, J] then
        begin
          P1 := WarpedPoint(30 + I * 30, 30 + J * 30, Distorted);
          P2 := WarpedPoint(30 + (I + 1) * 30, 30 + J * 30, Distorted);
          DrawLinePx(Result, P1[0], P1[1], P2[0], P2[1], GridColor);
        end;
  for I := 0 to 8 do
    for J := 0 to 7 do
      if Inside[I, J] and Inside[I, J + 1] then
        begin
          P1 := WarpedPoint(30 + I * 30, 30 + J * 30, Distorted);
          P2 := WarpedPoint(30 + I * 30, 30 + (J + 1) * 30, Distorted);
          DrawLinePx(Result, P1[0], P1[1], P2[0], P2[1], GridColor);
        end;

  DrawRingPx(Result, 40, Distorted, RingColor);
  DrawRingPx(Result, 80, Distorted, RingColor);
  DrawRingPx(Result, 118, Distorted, RingColor);

  for J := 0 to 8 do
    for I := 0 to 8 do
      if Inside[I, J] then
        begin
          P := WarpedPoint(30 + I * 30, 30 + J * 30, Distorted);
          DrawDotPx(Result, P, 2, DotColor);
        end;

  DrawLinePx(Result, TARGET_CENTER - 10, TARGET_CENTER,
    TARGET_CENTER + 10, TARGET_CENTER, DotColor);
  DrawLinePx(Result, TARGET_CENTER, TARGET_CENTER - 10,
    TARGET_CENTER, TARGET_CENTER + 10, DotColor);
end;

constructor TDistortionLab.Create;
begin
  inherited Create;
  ModelOK := False;
  Degree := MODEL_DEGREE;
  PairCount := MODEL_PAIRS;
  RMS := 0;
  MaxResidual := 0;
  ImageMAE := 999;
  BadPct := 100;
end;

destructor TDistortionLab.Destroy;
begin
  if Assigned(Ideal) then DisposeObject(Ideal);
  if Assigned(Distorted) then DisposeObject(Distorted);
  if Assigned(Corrected) then DisposeObject(Corrected);
  inherited;
end;

function BuildDistortionLab: TDistortionLab;
var
  Pairs: TArrayVec2;
  I, X, Y: Integer;
  U, V, Pred, Residual, SumSq, Diff, SumDiff: Double;
  GrayA, GrayB: Byte;
  Bad: Int64;
  Total: Int64;
begin
  Result := TDistortionLab.Create;
  try
    Result.Ideal := BuildTarget(False);
    Result.Distorted := BuildTarget(True);

    SetLength(Pairs, MODEL_PAIRS);
    for I := 0 to MODEL_PAIRS - 1 do
      begin
        U := I;
        V := ForwardRadius(U);
        { The learner expects a radial point profile.  The first point is the
          optical centre; every later point sits on the distorted radius.  Its
          distance from the centre is the measured image radius. }
        Pairs[I] := Vec2(V, 0);
      end;
    Result.ModelOK := BuildDistortionModel_Polynomial(Pairs, MODEL_DEGREE,
      Result.Model);

    SumSq := 0;
    Result.MaxResidual := 0;
    if Result.ModelOK then
      for I := 0 to MODEL_PAIRS - 1 do
        begin
          U := I;
          V := ForwardRadius(U);
          Pred := BarycentricCalc(Result.Model, U * ForwardRadius(1));
          Residual := Pred - V;
          SumSq := SumSq + Sqr(Residual);
          if Abs(Residual) > Result.MaxResidual then
              Result.MaxResidual := Abs(Residual);
        end;
    if Result.ModelOK then
        Result.RMS := Sqrt(SumSq / MODEL_PAIRS)
    else
        Result.RMS := 999;

    if Result.ModelOK then
        Result.Corrected := ProcessDistortionRaster_Polynomial(Result.Model,
          Vec2(TARGET_CENTER, TARGET_CENTER), Result.Distorted, False)
    else
      begin
        Result.Corrected := NewRaster();
        Result.Corrected.SetSize(TARGET_SIZE, TARGET_SIZE,
          RasterColor(10, 14, 22, 255));
      end;

    SumDiff := 0;
    Bad := 0;
    Total := Int64(TARGET_SIZE) * TARGET_SIZE;
    for Y := 0 to TARGET_SIZE - 1 do
      for X := 0 to TARGET_SIZE - 1 do
        begin
          GrayA := RasterColor2Gray(Result.Ideal.Pixel[X, Y]);
          GrayB := RasterColor2Gray(Result.Corrected.Pixel[X, Y]);
          Diff := Abs(Int64(GrayA) - Int64(GrayB));
          SumDiff := SumDiff + Diff;
          if Diff > 24 then
              Inc(Bad);
        end;
    Result.ImageMAE := SumDiff / Total;
    Result.BadPct := Bad / Total * 100.0;
  except
    Result.Free;
    raise;
  end;
end;

procedure DrawImagePanel(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Note: string; const Image: TMRaster; const Accent: TRColor);
var
  IX, IY: Integer;
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X, Y, X + W, Y, VDemoAxis, False);
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  C.LineF(X + W, Y, X + W, Y + H, VDemoAxis, False);
  C.DrawText(Title, X + 14, Y + 9, 13, VDemoText);
  C.DrawText(Note, X + 14, Y + 29, 10, VDemoMuted);
  IX := X + (W - IMAGE_SIZE) div 2;
  { The note line is 10 pt and is drawn at Y + 29; starting the image at Y + 46
    clipped the lower half of that line.  Y + 56 leaves a clean gap and the
    taller panel still ends above the KPI row at 414. }
  IY := Y + 56;
  if Assigned(Image) then
      C.DrawRaster(Image, RectV2(0, 0, Image.Width, Image.Height),
        RectV2(IX, IY, IX + IMAGE_SIZE, IY + IMAGE_SIZE), True, 1.0);
  C.LineF(IX - 1, IY - 1, IX + IMAGE_SIZE + 1, IY - 1, Accent, False);
  C.LineF(IX - 1, IY + IMAGE_SIZE + 1, IX + IMAGE_SIZE + 1,
    IY + IMAGE_SIZE + 1, Accent, False);
end;

procedure RenderDistortionLab(const Lab: TDistortionLab;
  const C: TLearnCanvas; const Width, Height: Integer);
var
  ChartX, ChartY, ChartW, ChartH: Integer;
  YMax, CY, PX, PY, Residual: Double;
  I: Integer;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'Lens distortion calibration - polynomial inverse warp',
    'degree 3 | 121 radial pairs | k=0.15 barrel simulation',
    'Dot grid and concentric rings are warped, then restored with Z.Learn.Distortion.',
    VDemoAmber);

  DrawImagePanel(C, 24, PANEL_Y, PANEL_W, PANEL_H,
    'DISTORTED INPUT (SIMULATED LENS)',
    'barrel model pushes points outward; rings become non-circular',
    Lab.Distorted, VDemoAmber);
  DrawImagePanel(C, 486, PANEL_Y, PANEL_W, PANEL_H,
    'CORRECTED OUTPUT (Z.LEARN)',
    'polynomial radial warp pulls the target back onto its ideal grid',
    Lab.Corrected, VDemoGreen);

  DrawVKpiRow(C, 24, KPI_Y, 892, 70,
    ['MODEL DEGREE', 'RADIAL PAIRS', 'MODEL RMSE', 'IMAGE MAE'],
    [Format('%d', [Lab.Degree]), Format('%d', [Lab.PairCount]),
     Format('%.3f px', [Lab.RMS]), Format('%.1f gray', [Lab.ImageMAE])],
    ['polynomial fit', 'r_u samples', 'forward radius', 'corrected vs ideal'],
    VDemoGreen);

  ChartX := 86;
  ChartY := CHART_Y + 44;
  ChartW := 806;
  ChartH := 42;
  C.FillRect(24, CHART_Y, 916, CHART_Y + CHART_H, VDemoPanel);
  C.DrawText('RADIAL MODEL RESIDUAL', 38, CHART_Y + 8, 12, VDemoText);
  C.DrawText('model minus true forward radius, in pixels',
    38, CHART_Y + 25, 9, VDemoMuted);
  C.LineF(ChartX, ChartY + ChartH, ChartX + ChartW, ChartY + ChartH,
    VDemoAxis, False);
  C.LineF(ChartX, ChartY, ChartX, ChartY + ChartH, VDemoAxis, False);
  YMax := Max(0.05, Lab.MaxResidual * 1.1);
  CY := ChartY + ChartH / 2;
  C.LineF(ChartX, CY, ChartX + ChartW, CY, VDemoGrid, False);
  for I := 0 to 60 do
    begin
      Residual := BarycentricCalc(Lab.Model, I * 2) - ForwardRadius(I * 2);
      PX := ChartX + ChartW * I / 60;
      PY := CY - Residual / YMax * (ChartH / 2);
      if I = 0 then
          C.LineF(PX, PY, PX, PY, VDemoGreen, False)
      else
          C.LineF(ChartX + ChartW * (I - 1) / 60,
            CY - (BarycentricCalc(Lab.Model, (I - 1) * 2) -
            ForwardRadius((I - 1) * 2)) / YMax * (ChartH / 2),
            PX, PY, VDemoGreen, False);
    end;
  C.DrawText('0', ChartX - 4, ChartY + ChartH - 2, 8, VDemoMuted);
  C.DrawText('120 px', ChartX + ChartW - 34, ChartY + ChartH - 2, 8, VDemoMuted);
  C.DrawText(Format('max %.2f px', [Lab.MaxResidual]),
    ChartX + ChartW - 82, ChartY + 3, 8, VDemoMuted);

  DrawVFooter(C,
    'A calibrated polynomial model removes the radial component; tangential distortion is out of scope here.');
end;

function BuildDistortionReport(const Lab: TDistortionLab): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('DISTORTION_CALIBRATION_SELFTEST');
    Lines.Add(Format('degree=%d pairs=%d', [Lab.Degree, Lab.PairCount]));
    Lines.Add(Format('model_ok=%d', [Ord(Lab.ModelOK)]));
    Lines.Add(Format('model_rmse=%.6f', [Lab.RMS]));
    Lines.Add(Format('model_max=%.6f', [Lab.MaxResidual]));
    Lines.Add(Format('image_mae=%.4f', [Lab.ImageMAE]));
    Lines.Add(Format('bad_pixels_pct=%.4f', [Lab.BadPct]));
    if Lab.ModelOK and (Lab.RMS < 0.05) and (Lab.ImageMAE < 18.0) and
      (Lab.BadPct < 3.0) then
        Lines.Add('TOTAL_FAIL=0')
    else
        Lines.Add('TOTAL_FAIL=1');
    Result := Lines.Text;
  finally
      Lines.Free;
  end;
end;

end.
