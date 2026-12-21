unit _658_CvTool_AffineFitPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  getAffineTransform and getPerspectiveTransform are solvers, not resamplers.
  The page builds a known matrix, applies it to the minimum number of points,
  fits the matrix back and quotes the largest entry error. Everything else
  here (warping with the fitted matrix, the keystone straightened from its
  own corners, the two failure modes) follows from that measurement. }


{
  Ported from S:\CVTool_Demo\_658_CvTool_AffineFit\CV658Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Warp;

type
  TCV658Page = class(TCVPage)
  private
    FRot: Integer;
    FScale: Double;
    FKey: Integer;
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
  { Live values the page builds its truth matrices from. }
  G658Rot: Integer;
  G658Scale: Double;
  G658Key: Integer;

procedure TCV658Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'ROT') then
    begin
      FRot := EnsureRange(StrToIntDef(V, 20), -45, 45);
      G658Rot := FRot;
    end
  else if SameText(Name, 'SCALE') then
    begin
      FScale := EnsureRange(StrToFloatDef(V, 1.25), 0.6, 2.0);
      G658Scale := FScale;
    end
  else if SameText(Name, 'KEYSTONE') then
    begin
      FKey := EnsureRange(StrToIntDef(V, 18), 0, 60);
      G658Key := FKey;
    end;
end;

const
  PlateW = 320;
  PlateH = 240;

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
  I, HH, X, Y, X1, Y1: Integer;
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
      Y1 := Base - HH;
      for Y := Y1 to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

function Pt(const X, Y: Double): TCVTOOLPoint2F;
begin
  Result.X := X;
  Result.Y := Y;
end;

{ A plate with a rectangle border, two diagonals and a bright block: every
  feature sits at a known pixel position, so a warp can be checked. }
function BuildPlate: TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(PlateW, PlateH, 18);
  for X := 40 to 280 do
    begin
      Result.Pixel[X, 40] := 230;
      Result.Pixel[X, 200] := 230;
    end;
  for Y := 40 to 200 do
    begin
      Result.Pixel[40, Y] := 230;
      Result.Pixel[280, Y] := 230;
    end;
  for X := 0 to 200 do
    begin
      if 40 + X <= 240 then
          Result.Pixel[40 + X, 40 + X] := 120;
      if 280 - X >= 80 then
          Result.Pixel[280 - X, 40 + X] := 120;
    end;
  for Y := 150 to 160 do
    for X := 150 to 170 do
        Result.Pixel[X, Y] := 255;
end;

function MaxAffineDiff(const A, B: TCVTOOLAffineMatrix): Double;
begin
  Result := Abs(A.M11 - B.M11);
  Result := Max(Result, Abs(A.M12 - B.M12));
  Result := Max(Result, Abs(A.M13 - B.M13));
  Result := Max(Result, Abs(A.M21 - B.M21));
  Result := Max(Result, Abs(A.M22 - B.M22));
  Result := Max(Result, Abs(A.M23 - B.M23));
end;

function MaxPerspDiff(const A, B: TCVTOOLPerspectiveMatrix): Double;
begin
  Result := Abs(A.M11 - B.M11);
  Result := Max(Result, Abs(A.M12 - B.M12));
  Result := Max(Result, Abs(A.M13 - B.M13));
  Result := Max(Result, Abs(A.M21 - B.M21));
  Result := Max(Result, Abs(A.M22 - B.M22));
  Result := Max(Result, Abs(A.M23 - B.M23));
  Result := Max(Result, Abs(A.M31 - B.M31));
  Result := Max(Result, Abs(A.M32 - B.M32));
  Result := Max(Result, Abs(A.M33 - B.M33));
end;

function CountDiff(const A, B: TRasterPlane8; const Limit: Integer): Int64;
var
  X, Y: Integer;
begin
  Result := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      if Abs(A.Pixel[X, Y] - B.Pixel[X, Y]) > Limit then
          Inc(Result);
end;

{ ---- card 1: three points, one affine ----------------------------------- }

procedure BuildAffineCard(const Page: TCVPage; const Plate, Warped: TRasterPlane8;
  const FitErr: Double; const Patch: TMRaster);
begin
  Page.AddMetric('AFFINE_FIT_ERR', CvFmtFloat(FitErr, 12));
  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 10, 150, 112);
  BlitPlane(Patch, Warped, 176, 10, 150, 112);
  Patch.DrawText('plate', 6, 128, 9, CvMuted);
  Patch.DrawText('rotate ' + IntToStr(G658Rot) + ' deg, scale ' +
    CvFmtFloat(G658Scale, 2), 176, 128, 9, CvMuted);
  Patch.DrawText('largest matrix entry error ' + CvFmtFloat(FitErr, 12), 6, 144, 9,
    CvAccentCyan);
  Page.AddCard('Three points determine an affine exactly',
    'A 2 x 3 affine has six unknowns and each point pair supplies two ' +
    'equations, so three pairs are an exact system, not a fit. Feeding the ' +
    'truth matrix forward to build the pairs and solving back must return the ' +
    'same six numbers to the last digits the double format allows.',
    'error ' + CvFmtFloat(FitErr, 12), Patch, CvAccentCyan);
  Page.AddCardParam(Page.CardCount - 1, 'ROT', IntToStr(G658Rot));
end;

{ ---- card 2: the fitted matrix warps the same way ----------------------- }

procedure BuildFittedWarpCard(const Page: TCVPage; const Truth, Fitted: TRasterPlane8;
  const Patch: TMRaster; const Mismatch: Int64);
begin
  Page.AddMetric('FIT_WARP_MISMATCH', CvFmtInt(Mismatch));
  ClearPatch(Patch);
  BlitPlane(Patch, Truth, 6, 10, 150, 112);
  BlitPlane(Patch, Fitted, 176, 10, 150, 112);
  Patch.DrawText('truth matrix', 6, 128, 9, CvMuted);
  Patch.DrawText('fitted matrix', 176, 128, 9, CvMuted);
  Patch.DrawText('pixels over one level apart: ' + CvFmtInt(Mismatch), 6, 144, 9,
    CvAccentGreen);
  Page.AddCard('The fitted matrix is the same warp',
    'Both images are resampled by the same linear kernel; only the matrix ' +
    'differs, one known and one solved back from three points. A zero pixel ' +
    'count means the solver returned a matrix that is indistinguishable after ' +
    'the resampling rounds it to bytes.',
    'mismatch ' + CvFmtInt(Mismatch), Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'SCALE', CvFmtFloat(G658Scale, 2));
end;

{ ---- card 3: four points, one perspective ------------------------------- }

procedure BuildPerspCard(const Page: TCVPage; const Plate, Warped: TRasterPlane8;
  const FitErr: Double; const Patch: TMRaster);
begin
  Page.AddMetric('PERSP_FIT_ERR', CvFmtFloat(FitErr, 12));
  ClearPatch(Patch);
  BlitPlane(Patch, Plate, 6, 10, 150, 112);
  BlitPlane(Patch, Warped, 176, 10, 150, 112);
  Patch.DrawText('plate', 6, 128, 9, CvMuted);
  Patch.DrawText('keystone ' + IntToStr(G658Key) + ' per 10k', 176, 128, 9, CvMuted);
  Patch.DrawText('largest entry error ' + CvFmtFloat(FitErr, 12), 6, 144, 9,
    CvAccentViolet);
  Page.AddCard('Four points determine a homography',
    'A projective matrix has eight unknowns once M33 is fixed to one, and four ' +
    'point pairs give exactly eight equations. The fit is exact up to rounding, ' +
    'and the entry error below is quoted at twelve digits because the first ten ' +
    'are zero.',
    'error ' + CvFmtFloat(FitErr, 12), Patch, CvAccentViolet);
  Page.AddCardParam(Page.CardCount - 1, 'KEYSTONE', IntToStr(G658Key));
end;

{ ---- card 4: the degenerate cases --------------------------------------- }

procedure BuildDegenerateCard(const Page: TCVPage; const Patch: TMRaster;
  const Raised: Integer; const ZeroCount: Integer; const SingularDet: Double);
var
  V: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
begin
  V[0] := Raised;
  V[1] := ZeroCount;
  V[2] := Abs(SingularDet);
  Names[0] := 'fit raises'; Names[1] := 'zeros'; Names[2] := '|det|';
  Cols[0] := CvAccentRose; Cols[1] := CvAccentCyan; Cols[2] := CvAccentViolet;
  Page.AddMetric('DEGEN_AFFINE_RAISED', IntToStr(Raised));
  Page.AddMetric('DEGEN_INV_ZEROS', IntToStr(ZeroCount));
  Page.AddMetric('DEGEN_SINGULAR_DET', CvFmtFloat(SingularDet, 6));

  ClearPatch(Patch);
  BarPlot(Patch, V, Names, Cols, 82, 58, 18, 80, 52, 2);
  Patch.DrawText('one means exception thrown, the other entries zero', 4, 126, 9, CvDim);
  { Fits inside the 360 px patch: the raster clips, it does not wrap. }
  CvPatchText(Patch, 'a collinear triangle is a division by zero', 4, 140, 9,
    CvAccentRose);
  Page.AddCard('Two ways to say "cannot"',
    'Three collinear points make the affine system singular, and the fit raises ' +
    'EArgumentException instead of returning a matrix. Inverting a singular ' +
    'matrix is a different decision: 1/det is set to zero and a matrix of zeros ' +
    'comes back, with no exception. A caller has to check for both.',
    'raised ' + IntToStr(Raised), Patch, CvAccentRose);
end;

{ ---- card 5: straighten the keystone ------------------------------------ }

procedure BuildStraightenCard(const Page: TCVPage; const Plate, Keystone,
  Straight: TRasterPlane8; const Patch: TMRaster; const CornerRes,
  Mismatch: Double);
begin
  Page.AddMetric('STRAIGHT_CORNER_RES', CvFmtFloat(CornerRes, 12));
  Page.AddMetric('STRAIGHT_OFF_PCT', CvFmtFloat(Mismatch, 2));
  ClearPatch(Patch);
  BlitPlane(Patch, Keystone, 6, 10, 150, 112);
  BlitPlane(Patch, Straight, 176, 10, 150, 112);
  Patch.DrawText('keystone', 6, 128, 9, CvMuted);
  Patch.DrawText('four corners fitted back', 176, 128, 9, CvMuted);
  Patch.DrawText('corner residual ' + CvFmtFloat(CornerRes, 12) + ', ' +
    CvFmtFloat(Mismatch, 2) + '% off', 6, 144, 9, CvAccentGreen);
  Page.AddCard('Fitting corners straightens it back',
    'The keystone was built by the page, so the warped corner positions are ' +
    'known exactly. Fitting those four back onto the original rectangle and ' +
    'warping again returns the plate, up to the sampling of two passes. That ' +
    'is all a document rectification does.',
    'residual ' + CvFmtFloat(CornerRes, 12), Patch, CvAccentGreen);
end;

{ ---- card 6: cost -------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plate: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..2] of Double;
  V: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
  M: TCVTOOLAffineMatrix;
  S0, S1, S2, D0, D1, D2: TCVTOOLPoint2F;
  P0, P1, P2, P3, Q0, Q1, Q2, Q3: TCVTOOLPoint2F;
  P: TRasterPlane8;
  J: Integer;
begin
  S0 := Pt(10, 10); S1 := Pt(200, 30); S2 := Pt(60, 180);
  D0 := Pt(40, 20); D1 := Pt(230, 40); D2 := Pt(90, 190);
  P0 := Pt(40, 40); P1 := Pt(280, 40); P2 := Pt(280, 200); P3 := Pt(40, 200);
  Q0 := Pt(30, 20); Q1 := Pt(290, 55); Q2 := Pt(270, 215); Q3 := Pt(20, 190);

  Cols[0] := CvAccentCyan; Cols[1] := CvAccentViolet;
  Names[0] := 'affine fit'; Names[1] := 'persp fit';

  Perf.Start;
  for J := 1 to 2000 do
      M := CVTOOLGetAffineTransform(S0, S1, S2, D0, D1, D2);
  Perf.Stop('cost_affine_fit', 'six unknowns');
  Ms[0] := Perf.ByName('cost_affine_fit').Milliseconds / 2000 * 1000;

  Perf.Start;
  for J := 1 to 500 do
      M := CVTOOLIdentityAffine;
  Perf.Stop('noise', 'identity');
  Ms[2] := Perf.ByName('noise').Milliseconds / 500;

  Perf.Start;
  for J := 1 to 2000 do
      CVTOOLGetPerspectiveTransform(P0, P1, P2, P3, Q0, Q1, Q2, Q3);
  Perf.Stop('cost_persp_fit', 'eight unknowns');
  Ms[1] := Perf.ByName('cost_persp_fit').Milliseconds / 2000 * 1000;

  Perf.Start;
  for J := 1 to 5 do
    begin
      P := WarpAffinePlane(Plate, M, PlateW, PlateH, rmLinear, bmReplicate, 0, False);
      P.Free;
    end;
  Perf.Stop('cost_warp', 'raster pass');
  Ms[2] := Perf.ByName('cost_warp').Milliseconds / 5;

  Page.AddMetric('COST_AFFINE_FIT_US', CvFmtFloat(Ms[0], 2));
  Page.AddMetric('COST_PERSP_FIT_US', CvFmtFloat(Ms[1], 2));
  Page.AddMetric('COST_WARP_MS', CvFmtFloat(Ms[2], 3));

  V[0] := Ms[0]; V[1] := Ms[1];
  ClearPatch(Patch);
  BarPlot(Patch, V, Names, Cols, 82, 58, 70, 110, 70, 2);
  Patch.DrawText('microseconds per fit, two thousand averaged', 4, 126, 9, CvDim);
  Patch.DrawText('one 320 x 240 linear warp costs ' + CvFmtFloat(Ms[2], 1) + ' ms',
    4, 140, 9, CvAccentCyan);
  Page.AddCard('The solver is cheap next to the image',
    'Both fits solve a small dense system and finish in microseconds, while any ' +
    'raster warp costs milliseconds. The expensive part of rectification is ' +
    'therefore always the second warp, never the matrix.',
    CvFmtFloat(Ms[1], 1) + ' us persp fit', Patch, CvAccentBlue);
end;

procedure TCV658Page.Build;
var
  Patch: TMRaster;
  Plate, Warped, FitWarped, Keystone, Straight: TRasterPlane8;
  M, MFit, MSing, MInv: TCVTOOLAffineMatrix;
  H, HFit: TCVTOOLPerspectiveMatrix;
  S0, S1, S2, D0, D1, D2: TCVTOOLPoint2F;
  P0, P1, P2, P3, Q0, Q1, Q2, Q3, R0, R1, R2, R3: TCVTOOLPoint2F;
  FitErr, PErr, CornerRes, OffPct, Det: Double;
  Raised, ZeroCount, Mismatch, OffCount, IX, IY: Integer;
  Perf: TCvPerfLog;

  function PtResidual(const W, T: TCVTOOLPoint2F): Double;
  begin
    Result := Max(Abs(W.X - T.X), Abs(W.Y - T.Y));
  end;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Plate := nil; Warped := nil; FitWarped := nil;
  Keystone := nil; Straight := nil;
  Perf := TCvPerfLog.Create;
  try
    Plate := BuildPlate;
    M := CVTOOLRotationMatrix2D(160, 120, G658Rot, G658Scale);

    { Card 1/2: three point pairs taken from the truth matrix itself. }
    S0 := Pt(40, 40); S1 := Pt(280, 40); S2 := Pt(160, 200);
    D0 := CVTOOLAffineApply(M, S0.X, S0.Y);
    D1 := CVTOOLAffineApply(M, S1.X, S1.Y);
    D2 := CVTOOLAffineApply(M, S2.X, S2.Y);
    MFit := CVTOOLGetAffineTransform(S0, S1, S2, D0, D1, D2);
    FitErr := MaxAffineDiff(M, MFit);
    Warped := WarpAffinePlane(Plate, M, PlateW, PlateH, rmLinear, bmReplicate, 0, False);
    FitWarped := WarpAffinePlane(Plate, MFit, PlateW, PlateH, rmLinear, bmReplicate, 0, False);
    Mismatch := CountDiff(Warped, FitWarped, 1);

    { Card 3: keystone homography, fitted back from four corners. }
    H := CVTOOLIdentityPerspective;
    H.M31 := G658Key / 10000;
    H.M32 := G658Key * 0.611 / 10000;
    P0 := Pt(40, 40); P1 := Pt(280, 40); P2 := Pt(280, 200); P3 := Pt(40, 200);
    Q0 := CVTOOLPerspectiveApply(H, P0.X, P0.Y);
    Q1 := CVTOOLPerspectiveApply(H, P1.X, P1.Y);
    Q2 := CVTOOLPerspectiveApply(H, P2.X, P2.Y);
    Q3 := CVTOOLPerspectiveApply(H, P3.X, P3.Y);
    HFit := CVTOOLGetPerspectiveTransform(P0, P1, P2, P3, Q0, Q1, Q2, Q3);
    PErr := MaxPerspDiff(H, HFit);
    Keystone := WarpPerspectivePlane(Plate, H, PlateW, PlateH, rmLinear,
      bmReplicate, 0, False);

    { Card 5: straighten the keystone by fitting its own corners. }
    HFit := CVTOOLGetPerspectiveTransform(Q0, Q1, Q2, Q3, P0, P1, P2, P3);
    Straight := WarpPerspectivePlane(Keystone, HFit, PlateW, PlateH, rmLinear,
      bmReplicate, 0, False);
    R0 := CVTOOLPerspectiveApply(HFit, Q0.X, Q0.Y);
    R1 := CVTOOLPerspectiveApply(HFit, Q1.X, Q1.Y);
    R2 := CVTOOLPerspectiveApply(HFit, Q2.X, Q2.Y);
    R3 := CVTOOLPerspectiveApply(HFit, Q3.X, Q3.Y);
    CornerRes := Max(Max(PtResidual(R0, P0), PtResidual(R1, P1)),
      Max(PtResidual(R2, P2), PtResidual(R3, P3)));
    OffCount := 0;
    for IX := 50 to 270 do
      for IY := 50 to 190 do
        if Abs(Plate.Pixel[IX, IY] - Straight.Pixel[IX, IY]) > 6 then
            Inc(OffCount);
    OffPct := OffCount * 100 / (221 * 141);

    { Card 4: the two failure modes. }
    Raised := 0;
    try
      MFit := CVTOOLGetAffineTransform(Pt(10, 10), Pt(40, 25), Pt(70, 40),
        Pt(10, 10), Pt(40, 25), Pt(70, 40));
    except
      on EArgumentException do
          Raised := 1;
    end;
    MSing.M11 := 1; MSing.M12 := 1; MSing.M13 := 0;
    MSing.M21 := 2; MSing.M22 := 2; MSing.M23 := 0;
    MInv := CVTOOLInvertAffine(MSing);
    ZeroCount := 0;
    if MInv.M11 = 0 then Inc(ZeroCount);
    if MInv.M12 = 0 then Inc(ZeroCount);
    if MInv.M13 = 0 then Inc(ZeroCount);
    if MInv.M21 = 0 then Inc(ZeroCount);
    if MInv.M22 = 0 then Inc(ZeroCount);
    if MInv.M23 = 0 then Inc(ZeroCount);
    Det := MSing.M11 * MSing.M22 - MSing.M12 * MSing.M21;

    AddMetric('AFFINE_WARP_MISMATCH', CvFmtInt(Mismatch));
    AddMetric('STRAIGHT_OFF_PX', CvFmtInt(OffCount));

    NewPatch; BuildAffineCard(Self, Plate, Warped, FitErr, Patch);
    NewPatch; BuildFittedWarpCard(Self, Warped, FitWarped, Patch, Mismatch);
    NewPatch; BuildPerspCard(Self, Plate, Keystone, PErr, Patch);
    NewPatch; BuildDegenerateCard(Self, Patch, Raised, ZeroCount, Det);
    NewPatch; BuildStraightenCard(Self, Plate, Keystone, Straight, Patch, CornerRes,
      OffPct);
    NewPatch; BuildCostCard(Self, Plate, Patch, Perf);

    AddNote('CVTOOLGetAffineTransform(S0,S1,S2,D0,D1,D2) maps S onto D and raises EArgumentException on collinear input.');
    AddNote('CVTOOLGetPerspectiveTransform takes four pairs and normalises M33 to 1.');
    AddNote('CVTOOLInvertAffine sets 1/det to zero for a singular matrix and returns zeros; it never raises.');
  finally
    Perf.Free;
    if Straight <> nil then Straight.Free;
    if Keystone <> nil then Keystone.Free;
    if FitWarped <> nil then FitWarped.Free;
    if Warped <> nil then Warped.Free;
    if Plate <> nil then Plate.Free;
  end;
end;

constructor TCV658Page.Create;
begin
  inherited Create('_658_CvTool_AffineFit', 'Affine and perspective fit',
    'Known matrix, minimum points, the error back.');
  FRot := 20;
  FScale := 1.25;
  FKey := 18;
  G658Rot := 20;
  G658Scale := 1.25;
  G658Key := 18;
end;

function CreatePage: TCVPage;
begin
  Result := TCV658Page.Create;
end;

end.
