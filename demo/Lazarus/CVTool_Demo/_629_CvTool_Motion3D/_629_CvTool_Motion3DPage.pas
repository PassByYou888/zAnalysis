unit _629_CvTool_Motion3DPage;

{ _629 - estimating motion, and going from 3D back to pixels.

  Four estimators, each with a different assumption, and the page puts the
  assumption on the card where it can be checked:

    PhaseCorrelate   one global translation, found in the frequency domain. It
                     returns a fraction of a pixel because the peak of the
                     correlation surface is interpolated, and it fails softly
                     on anything that is not a pure shift.
    OpticalFlow      local displacement per corner (sparse, pyramidal Lucas
                     Kanade). Pyramids are what make a large shift visible to a
                     small window; without them a 17 pixel move is invisible.
    Farneback/lk     dense flow: every pixel gets a vector, which turns the
                     frame into a direction field instead of a list of points.
    FindHomography   eight parameters from four point pairs, refined against
                     noisy correspondences. RANSAC keeps the outliers out; card
                     four shows the recovered matrix pulling a warped frame back.

  Calib3D closes the loop: Rodrigues between a rotation vector and a matrix,
  and ProjectPoints turning 3D coordinates into the pixels a camera would
  actually see. }


{
  Ported from S:\CVTool_Demo\_629_CvTool_Motion3D\CV629Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Corner,
  Z.MemoryRaster.CVTOOL.CornerExtra,
  Z.MemoryRaster.CVTOOL.OpticalFlow,
  Z.MemoryRaster.CVTOOL.PhaseCorrelate,
  Z.MemoryRaster.CVTOOL.Homography,
  Z.MemoryRaster.CVTOOL.Calib3D,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV629Page = class(TCVPage)
  private
    { The synthetic shift is the ground truth every tracker on the page is scored
      against, so it is a live value rather than a literal. }
    FDx: Double;
    FDy: Double;
    FCornerCount: Integer;
    FLkWin: Integer;
    FDenseWin: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV629Page.Create;
begin
  inherited Create('_629_CvTool_Motion3D', 'Phase correlate, optical flow, homography, projection',
    'One global shift found in the frequency domain, a sparse pyramidal flow, a dense ' +
    'direction field, a homography that undoes a warp, and a 3D point cloud projected ' +
    'back into pixels.');
  FDx := 17.5;
  FDy := -9.25;
  FCornerCount := 80;
  FLkWin := 21;
  FDenseWin := 9;
end;

{ Local window sizes are odd by definition in this page: the adaptive threshold and
  the separable filters underneath it reject an even block, and a percentage step
  can land on one.  Keeping the knob inside the legal set is cheaper than letting
  the user's click raise. }
function OddOrNext(const V, Lo, Hi: Integer): Integer;
begin
  Result := EnsureRange(V, Lo, Hi);
  if not Odd(Result) then
    begin
      if Result < Hi then
          Inc(Result)
      else
          Dec(Result);
    end;
end;

procedure TCV629Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'DX') then
      FDx := EnsureRange(StrToFloatDef(V, 17.5), -40, 40)
  else if SameText(Name, 'DY') then
      FDy := EnsureRange(StrToFloatDef(V, -9.25), -40, 40)
  else if SameText(Name, 'CORNERS') then
      FCornerCount := EnsureRange(StrToIntDef(V, 80), 20, 300)
  else if SameText(Name, 'LKWIN') then
      FLkWin := OddOrNext(StrToIntDef(V, 21), 5, 41)
  else if SameText(Name, 'DWIN') then
      FDenseWin := OddOrNext(StrToIntDef(V, 9), 3, 21);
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
  C: TRColor;
begin
  for Y := 0 to H - 1 do
    begin
      SY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          SX := X * Src.Width div W;
          C := Src.Pixel[SX, SY];
          Dst.Pixel[X0 + X, Y0 + Y] := C;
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

{ Map a direction to a hue: angle 0 is red, a quarter turn is green-yellow,
  half is cyan, three quarters violet. Saturation carries magnitude. }
function FlowColor(const DX, DY: Double; const MaxLen: Double): TRColor;
var
  A, H, S, V, C, X_, M, R, G, B: Double;
  Hh: Integer;
begin
  A := ArcTan2(DY, DX);
  if A < 0 then
      A := A + 2 * Pi;
  H := A / (2 * Pi) * 6;
  S := 0.85;
  V := Min(1.0, Sqrt(DX * DX + DY * DY) / MaxLen);
  V := 0.25 + 0.75 * V;
  Hh := Trunc(H);
  C := V * S;
  X_ := C * (1 - Abs(Hh mod 2 - 1));
  M := V - C;
  case Hh mod 6 of
    0: begin R := C; G := X_; B := 0; end;
    1: begin R := X_; G := C; B := 0; end;
    2: begin R := 0; G := C; B := X_; end;
    3: begin R := 0; G := X_; B := C; end;
    4: begin R := X_; G := 0; B := C; end;
  else
    begin R := C; G := 0; B := X_; end;
  end;
  Result := RColor(Round((R + M) * 255), Round((G + M) * 255), Round((B + M) * 255));
end;

function Dist(const Ax, Ay, Bx, By: Double): Double;
begin
  Result := Sqrt(Sqr(Ax - Bx) + Sqr(Ay - By));
end;

{ Quarter the area averages four samples, which keeps the corners LK needs
  while cutting the window count by sixteen. }
function Downsample(const Src: TRasterPlane8; const Factor: Integer): TRasterPlane8;
var
  X, Y, DX, DY, Sum, N: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width div Factor, Src.Height div Factor, 0);
  for Y := 0 to Result.Height - 1 do
    for X := 0 to Result.Width - 1 do
      begin
        Sum := 0;
        N := 0;
        for DY := 0 to Factor - 1 do
          for DX := 0 to Factor - 1 do
            begin
              if (X * Factor + DX < Src.Width) and (Y * Factor + DY < Src.Height) then
                begin
                  Sum := Sum + Src.Pixel[X * Factor + DX, Y * Factor + DY];
                  Inc(N);
                end;
            end;
        Result.Pixel[X, Y] := Sum div Max(1, N);
      end;
end;

{ The same translation applied to a plane, so the estimator has a known answer
  to find. }
function Shifted(const Src: TRasterPlane8; const DX, DY: Double): TRasterPlane8;
var
  M: TCVTOOLAffineMatrix;
begin
  M := CVTOOLIdentityAffine;
  M.M13 := DX;
  M.M23 := DY;
  Result := WarpAffinePlane(Src, M, Src.Width, Src.Height, rmLinear, bmConstant, 0, False);
end;

{ The number of the card is not known to the player, only to the page: this
  builds one perspective matrix by hand so FindHomography has a target. }
function DemoPerspective: TCVTOOLPerspectiveMatrix;
begin
  Result := CVTOOLIdentityPerspective;
  Result.M11 := 1.10; Result.M12 := 0.06; Result.M13 := -30;
  Result.M21 := -0.04; Result.M22 := 1.08; Result.M23 := 22;
  Result.M31 := 8.0E-4; Result.M32 := 5.0E-4; Result.M33 := 1;
end;

procedure ApplyPerspective(const M: TCVTOOLPerspectiveMatrix;
  const X, Y: Double; out OX, OY: Double);
var
  W: Double;
begin
  W := M.M31 * X + M.M32 * Y + M.M33;
  OX := (M.M11 * X + M.M12 * Y + M.M13) / W;
  OY := (M.M21 * X + M.M22 * Y + M.M23) / W;
end;

{ Point coordinates live in image space (up to 512) while a card image is 160
  wide, and a rotated or projected set easily leaves that window. This fits a
  copy of the set into the card, uniformly so the shape survives. It is also
  the only safe way to hand plotted points to TCvPen: a coordinate outside the
  raster is an out of bounds write, not a clipped draw. }
procedure FitPoints(var Pts: TCVTOOLPoint2FArray; const X0, Y0, W, H: Integer;
  const Margin: Double);
var
  I: Integer;
  MinX, MinY, MaxX, MaxY, SX, SY, S: Double;
begin
  if Length(Pts) = 0 then Exit;
  MinX := Pts[0].X; MaxX := MinX; MinY := Pts[0].Y; MaxY := MinY;
  for I := 1 to High(Pts) do
    begin
      MinX := Min(MinX, Pts[I].X); MaxX := Max(MaxX, Pts[I].X);
      MinY := Min(MinY, Pts[I].Y); MaxY := Max(MaxY, Pts[I].Y);
    end;
  SX := (W - 2 * Margin) / Max(1E-6, MaxX - MinX);
  SY := (H - 2 * Margin) / Max(1E-6, MaxY - MinY);
  S := Min(SX, SY);
  for I := 0 to High(Pts) do
    begin
      Pts[I].X := X0 + Margin + (Pts[I].X - MinX) * S;
      Pts[I].Y := Y0 + Margin + (Pts[I].Y - MinY) * S;
    end;
end;

procedure TCV629Page.Build;
const
  PTS: array [0 .. 9] of TPoint =
    ((X: 40; Y: 40), (X: 472; Y: 40), (X: 472; Y: 472), (X: 40; Y: 472),
     (X: 256; Y: 40), (X: 472; Y: 256), (X: 256; Y: 472), (X: 40; Y: 256),
     (X: 150; Y: 150), (X: 350; Y: 330));
var
  Lena: TMRaster;
  Plate: TMRaster;
  A, B, Back, Moved, DownA, DownB: TRasterPlane8;
  FlowDense: TCVTOOLFlowField;
  Corners, Next: TCVTOOLCornerArray;
  StatusArr: TCVTOOLBoolArray;
  Crit, CritDense: TCVTOOLTermCriteria;
  Phase: TCVTOOLPhaseCorrelateResult;
  H, HTrue: TCVTOOLPerspectiveMatrix;
  Aff: TCVTOOLAffineMatrix;
  Src2, Dst2: TCVTOOLPoint2FArray;
  Inliers: TCVTOOLByteArray;
  Obj: TCVTOOLPoint3DArray;
  Proj: TCVTOOLPoint2FArray;
  K: TCVTOOLPerspectiveMatrix;
  Rvec, Tvec, RBack: TCVTOOLPoint3D;
  Dist_: TCVTOOLDistortion;
  Pen: TCvPen;
  Perf: TCvPerfLog;
  I, X, Y, N, OkCount, InlierCount: Integer;
  OX, OY, Err, ErrSum, MaxErr, RMSE, RErr: Double;
begin
  Perf := TCvPerfLog.Create;
  Perf.Start;

  Lena := CvLoadImage('cvtool_lena.png');
  try
    A := TRasterPlane8.Create;
    A.BuildFromRaster(Lena, gmAverage);

    { ---- card 1: one global shift, found in frequency ------------------- }

    Perf.Start;
    B := Shifted(A, FDx, FDy);
    Phase := PhaseCorrelatePlane(A, B);
    Perf.Stop('phase-correlate', 'dx dy');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, A, 4, 4, 160, 160);
    BlitPlane(Plate, B, 172, 4, 160, 160);

    { The same spot marked on both frames: the cross sits on the centre of A's
      image and on B at the coordinate that content has left, so the 17.5 pixel
      move is visible without measuring anything. }
    Pen := TCvPen.Create(Plate);
    try
      Pen.Cross(4 + 80, 4 + 80, 9, CvAccentLime, 1.5);
      Pen.Cross(172 + 80, 4 + 80, 9, CvAccentRose, 1.5);
      Pen.Finish;
    finally
      Pen.Free;
    end;

    AddMetric('PHASE_SHIFT_X', CvFmtFloat(Phase.ShiftX, 3));
    AddMetric('PHASE_SHIFT_Y', CvFmtFloat(Phase.ShiftY, 3));
    AddMetric('PHASE_RESPONSE', CvFmtFloat(Phase.Response, 4));
    AddCard('A subpixel shift with no interpolation',
      'B is A moved ' + CvFmtFloat(FDx, 2) + ', ' + CvFmtFloat(FDy, 2) +
      '; the peak reads ' + CvFmtFloat(Phase.ShiftX, 2) +
      ', ' + CvFmtFloat(Phase.ShiftY, 2) + '.',
      'shift ' + CvFmtFloat(Phase.ShiftX, 2) + ', ' + CvFmtFloat(Phase.ShiftY, 2),
      Plate, CvAccentCyan);
    AddCardParam(CardCount - 1, 'DX', CvFmtFloat(FDx, 2));
    AddCardParam(CardCount - 1, 'DY', CvFmtFloat(FDy, 2));

    { ---- card 2: sparse flow on corners -------------------------------- }

    Perf.Start;
    Corners := GoodFeaturesToTrackPlane(A, FCornerCount, 0.02, 12, 5, 3, False,
      0.04, bmReflect101);
    Crit := CVTOOLTermCriteria(30, 0.01);
    OpticalFlowPyrLKPlane(A, B, Corners, Next, StatusArr, FLkWin, 3, Crit);
    Perf.Stop('pyr-lk', '80 corners, 3 levels');

    OkCount := 0;
    ErrSum := 0;
    MaxErr := 0;
    for I := 0 to High(Corners) do
      if StatusArr[I] then
        begin
          Inc(OkCount);
          Err := Dist(Next[I].X, Next[I].Y, Corners[I].X + FDx, Corners[I].Y + FDy);
          ErrSum := ErrSum + Err;
          if Err > MaxErr then
              MaxErr := Err;
        end;

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, A, 4, 4, 160, 160);
    BlitPlane(Plate, B, 172, 4, 160, 160);
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to High(Corners) do
        if StatusArr[I] and
          (Dist(Next[I].X, Next[I].Y, Corners[I].X + FDx, Corners[I].Y + FDy) < 8) then
            Pen.Line(4 + Corners[I].X * 160 / A.Width, 4 + Corners[I].Y * 160 / A.Height,
              4 + Next[I].X * 160 / A.Width, 4 + Next[I].Y * 160 / A.Height,
              CvAccentLime, 1.2);
      Pen.Finish;
    finally
      Pen.Free;
    end;

    AddMetric('LK_CORNERS', IntToStr(Length(Corners)));
    AddMetric('LK_OK', IntToStr(OkCount));
    AddMetric('LK_MEAN_ERR', CvFmtFloat(ErrSum / Max(1, OkCount), 2));
    AddMetric('LK_MAX_ERR', CvFmtFloat(MaxErr, 2));
    AddCard('Pyramids make a large shift visible',
      IntToStr(FCornerCount) + ' corners, 3 levels: ' + IntToStr(OkCount) +
      ' tracked, mean err ' + CvFmtFloat(ErrSum / Max(1, OkCount), 2) +
      ' px on a ' + CvFmtFloat(FDx, 2) + ', ' + CvFmtFloat(FDy, 2) + ' move.',
      'tracked ' + IntToStr(OkCount), Plate, CvAccentLime);
    AddCardParam(CardCount - 1, 'CORNERS', IntToStr(FCornerCount));
    AddCardParam(CardCount - 1, 'LKWIN', IntToStr(FLkWin));

    { ---- card 3: dense flow as a direction field ------------------------ }

    { Dense LK searches a full window at every pixel, three pyramid levels and
      up to thirty iterations each: at 512 square that is 262 thousand windows
      and the page took twenty seconds. The field is displayed at 160 wide, so
      it is computed on a 64 square copy with a shorter iteration budget and
      every vector scaled back by the same factor. }
    DownA := Downsample(A, 4);
    DownB := Downsample(B, 4);
    CritDense := CVTOOLTermCriteria(3, 0.02);
    Perf.Start;
    FlowDense := OpticalFlowDenseLKPlane(DownA, DownB, FDenseWin, 2, CritDense);
    Perf.Stop('dense-lk', '128 square, scaled x4');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    { Two decompositions of one field: hue is the direction and a grey level is
      the magnitude. A pure shift should read as one flat hue and one flat grey;
      the coloured rim is where the window sees a brightness edge instead of
      motion, which is the honest failure mode of Lucas Kanade. }
    for Y := 0 to 159 do
      for X := 0 to 159 do
        begin
          OX := FlowDense.DX.Value[X * DownA.Width div 160, Y * DownA.Height div 160] * 4;
          OY := FlowDense.DY.Value[X * DownA.Width div 160, Y * DownA.Height div 160] * 4;
          Plate.Pixel[4 + X, 4 + Y] := FlowColor(OX, OY, 22);
          N := Round(Min(255, Sqrt(OX * OX + OY * OY) / 26 * 255));
          Plate.Pixel[172 + X, 4 + Y] := RColor(N, N, N);
        end;
    Border(Plate, 4, 4, 160, 160);
    Border(Plate, 172, 4, 160, 160);

    AddMetric('DENSE_DX_MID', CvFmtFloat(FlowDense.DX.Value[64, 64] * 4, 2));
    AddMetric('DENSE_DY_MID', CvFmtFloat(FlowDense.DY.Value[64, 64] * 4, 2));
    AddCard('Dense flow: hue is direction, grey is length',
      'One flat hue and one flat grey would mean a pure shift.',
      'direction field', Plate, CvAccentViolet);
    AddCardParam(CardCount - 1, 'DWIN', IntToStr(FDenseWin));

    { ---- card 4: homography recovers a warp ----------------------------- }

    Perf.Start;
    HTrue := DemoPerspective;
    Moved := WarpPerspectivePlane(A, HTrue, A.Width, A.Height, rmLinear, bmConstant, 0,
      False);

    SetLength(Src2, 10);
    SetLength(Dst2, 10);
    for I := 0 to 9 do
      begin
        { Destination points are the true positions plus a little noise, so
          RANSAC has something to reject rather than a perfect fit. }
        ApplyPerspective(HTrue, PTS[I].X, PTS[I].Y, OX, OY);
        if (I = 2) or (I = 5) then
          begin
            Src2[I].X := PTS[I].X + 45;
            Src2[I].Y := PTS[I].Y + 36;
          end
        else
          begin
            Src2[I].X := PTS[I].X + ((I * 7) mod 5 - 2);
            Src2[I].Y := PTS[I].Y + ((I * 3) mod 5 - 2);
          end;
        Dst2[I].X := OX;
        Dst2[I].Y := OY;
      end;
    H := FindHomography(Dst2, Src2, Inliers, 4, 3.0);
    Back := WarpPerspectivePlane(Moved, H, A.Width, A.Height, rmLinear, bmConstant, 0,
      False);

    ErrSum := 0;
    N := 0;
    for Y := 10 to A.Height - 10 do
      for X := 10 to A.Width - 10 do
        begin
          ErrSum := ErrSum + Abs(Back.Pixel[X, Y] - A.Pixel[X, Y]);
          Inc(N);
        end;
    RMSE := ErrSum / N;
    InlierCount := 0;
    for I := 0 to High(Inliers) do
      if Inliers[I] <> 0 then
          Inc(InlierCount);
    Perf.Stop('homography', '8 points, 8 params');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    BlitPlane(Plate, Moved, 4, 4, 160, 160);
    BlitPlane(Plate, Back, 172, 4, 160, 160);

    AddMetric('H_INLIERS', IntToStr(InlierCount) + '/' + IntToStr(Length(Inliers)));
    AddMetric('H_MEAN_ABS_DIFF', CvFmtFloat(RMSE, 2));
    AddMetric('H_DET', CvFmtFloat(CVTOOLPerspectiveDeterminant(H), 5));
    AddCard('Eight parameters, two bad pairs rejected',
      'Ten pairs, two wrong: RANSAC keeps ' + IntToStr(InlierCount) +
      ' and the warp unwinds, mean diff ' + CvFmtFloat(RMSE, 2) + '.',
      'residual ' + CvFmtFloat(RMSE, 1), Plate, CvAccentBlue);

    { ---- card 5: full affine against partial affine --------------------- }

    Perf.Start;
    SetLength(Src2, 12);
    SetLength(Dst2, 12);
    for I := 0 to 11 do
      begin
        Src2[I].X := 40 + (I mod 4) * 120;
        Src2[I].Y := 40 + (I div 4) * 180;
        { A similarity: rotation 6 degrees, scale 1.05, shift 9, -6. }
        Dst2[I].X := 9 + 1.05 * (Src2[I].X * Cos(Pi / 30) - Src2[I].Y * Sin(Pi / 30));
        Dst2[I].Y := -6 + 1.05 * (Src2[I].X * Sin(Pi / 30) + Src2[I].Y * Cos(Pi / 30));
        if I = 5 then
          begin
            Dst2[I].X := Dst2[I].X + 40;
            Dst2[I].Y := Dst2[I].Y - 33;
          end;
      end;
    Aff := EstimateAffine2D(Src2, Dst2, Inliers, 4, 3.0);
    Perf.Stop('affine', '12 points, one outlier');

    InlierCount := 0;
    for I := 0 to High(Inliers) do
      if Inliers[I] <> 0 then
          Inc(InlierCount);

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    FitPoints(Src2, 4, 4, 160, 160, 12);
    FitPoints(Dst2, 172, 4, 160, 160, 12);
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to 11 do
        begin
          Pen.Cross(Src2[I].X, Src2[I].Y, 5, CvAccentCyan, 1.4);
          if Inliers[I] <> 0 then
              Pen.Disc(Dst2[I].X, Dst2[I].Y, 3.5, CvAccentRose)
          else
              Pen.Disc(Dst2[I].X, Dst2[I].Y, 3.5, CvDim);
        end;
      Pen.Finish;
    finally
      Pen.Free;
    end;
    Border(Plate, 4, 4, 160, 160);
    Border(Plate, 172, 4, 160, 160);

    AddMetric('AFF_INLIERS', IntToStr(InlierCount) + '/12');
    AddMetric('AFF_M11', CvFmtFloat(Aff.M11, 4));
    AddMetric('AFF_M12', CvFmtFloat(Aff.M12, 4));
    AddMetric('AFF_M13', CvFmtFloat(Aff.M13, 3));
    AddCard('Six parameters, one reject',
      'Similarity 1.05 at 6 deg, one point 40 px off: ' +
      IntToStr(InlierCount) + ' inliers, M11 ' + CvFmtFloat(Aff.M11, 3) + '.',
      'inliers ' + IntToStr(InlierCount), Plate, CvAccentRose);

    { ---- card 6: 3D points projected into pixels ------------------------ }

    Perf.Start;
    K := CVTOOLIdentityPerspective;
    K.M11 := 700; K.M22 := 700;
    K.M13 := 256; K.M23 := 256;
    K.M33 := 1; K.M31 := 0; K.M32 := 0;
    Dist_ := CVTOOLZeroDistortion;
    Rvec.X := 0.18; Rvec.Y := -0.25; Rvec.Z := 0.06;
    Tvec.X := 0; Tvec.Y := 0; Tvec.Z := 620;

    SetLength(Obj, 25);
    for Y := 0 to 4 do
      for X := 0 to 4 do
        begin
          Obj[Y * 5 + X].X := (X - 2) * 40;
          Obj[Y * 5 + X].Y := (Y - 2) * 40;
          Obj[Y * 5 + X].Z := 0;
        end;
    Proj := ProjectPoints(Obj, Rvec, Tvec, K, Dist_);
    RBack := RodriguesFromMatrix(RodriguesToMatrix(Rvec));
    RErr := Dist(Rvec.X, Rvec.Y, RBack.X, RBack.Y) +
      Dist(Rvec.Z, 0, RBack.Z, 0);
    Perf.Stop('calib3d', '5x5 grid');

    Plate := TMRaster.Create;
    Plate.SetSize(336, 172);
    BlankRaster(Plate);
    FitPoints(Proj, 4, 4, 160, 160, 16);
    Pen := TCvPen.Create(Plate);
    try
      for I := 0 to High(Proj) - 1 do
        if (I mod 5) <> 4 then
            Pen.Line(Proj[I].X, Proj[I].Y, Proj[I + 1].X, Proj[I + 1].Y, CvMuted, 1);
      for I := 0 to High(Proj) - 5 do
          Pen.Line(Proj[I].X, Proj[I].Y, Proj[I + 5].X, Proj[I + 5].Y, CvMuted, 1);
      for I := 0 to High(Proj) do
          Pen.Cross(Proj[I].X, Proj[I].Y, 3, CvAccentCyan, 1.2);
      Pen.Finish;
    finally
      Pen.Free;
    end;
    Border(Plate, 4, 4, 160, 160);

    AddMetric('PROJ_COUNT', IntToStr(Length(Proj)));
    AddMetric('RODRIGUES_ERR', CvFmtFloat(RErr, 9));
    AddCard('A camera is a matrix and a rotation',
      '25 points at z 620 rotated by Rodrigues land as a 5x5 grid.',
      '25 points', Plate, CvAccentGreen);

    { ---- notes ---------------------------------------------------------- }

    AddNote('Phase correlation assumes one global translation; a rotation or a ' +
      'scale spreads the peak and the reported shift becomes a compromise.');
    AddNote('LK tracks corners because a window without texture has an ' +
      'unconstrained gradient matrix; pyramids handle the magnitude that a 21 px ' +
      'window cannot.');
    AddNote('A homography has eight degrees of freedom, so four point pairs are ' +
      'the minimum; the affine has six, and the partial affine only four.');

    FlowDense.Free;
    DownA.Free;
    DownB.Free;
    A.Free;
    B.Free;
    Back.Free;
    Moved.Free;
  finally
    Lena.Free;
  end;

  Perf.Stop('build', 'page');
  Perf.Free;
end;

function CreatePage: TCVPage;
begin
  Result := TCV629Page.Create;
end;

end.
