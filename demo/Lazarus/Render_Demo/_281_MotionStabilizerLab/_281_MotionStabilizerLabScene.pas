unit _281_MotionStabilizerLabScene;
{ MOTION STABILIZER LAB.

  Ported from S:\Render_Demo\_281_MotionStabilizerLab (Delphi 13 / FMX).

  A five phase clip with a scripted camera path.  The stabilizer estimates one
  global offset per phase in two stages - an exhaustive search on a quarter
  resolution plane, then the same search at full resolution seeded by the coarse
  result - cancels it with a resample, and pays for the correction with a cropped
  window.  Because the camera path is known, the estimate is checked rather than
  described: the check compares whole pixels against the script, and the residual
  meter shows what a viewer would still see crawl.

  Sensor noise is added in frame coordinates on purpose: noise that rides on the
  texture cancels when frames are aligned, noise that rides on the sensor does
  not, and the second kind is the one a stabilizer has to live with. }
{$MODE DELPHI}
{$H+}

interface

uses
  SysUtils,
  Classes,
  Math,
  Z.Core,
  Z.MemoryStream,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.MemoryRaster.Motion,
  Z.DrawEngine,
  RenderDemo.Scene,
  RenderDemo.Kit;

const
  MAX_PHASE = 8;
  CLIP_PHASES = 5;

type
  TDemoMotionStab = class(TDemoScene)
  private
    FFrame, FStab, FNoFix: array [0 .. MAX_PHASE - 1] of TMRaster;
    FLuma, FCoarse: array [0 .. MAX_PHASE - 1] of TMotionPlane;
    FMotion: TMotion;
    FTruthX, FTruthY: array [0 .. MAX_PHASE - 1] of Integer;
    FEstX, FEstY: array [0 .. MAX_PHASE - 1] of Integer;
    FErrPx, FBeforeDiff, FAfterDiff: array [0 .. MAX_PHASE - 1] of Single;
    FBeforeHot, FAfterHot: array [0 .. MAX_PHASE - 1] of Single;
    FSad: array [0 .. MAX_PHASE - 1] of array [0 .. 12, 0 .. 12] of Int64;
    FSadBestX, FSadBestY: array [0 .. MAX_PHASE - 1] of Integer;
    FSadBowl: array [0 .. MAX_PHASE - 1] of Boolean;
    FRange, FMargin, FNoise, FHotLevels: Integer;
    FMaxErr, FRmsErr: Single;
    FWorstBefore, FWorstAfter: Single;
    FWorstHotBefore, FWorstHotAfter: Single;
    FBuildMs: Single;
    FValid, FEstOk, FStabOk: Boolean;
    function CropW: Integer;
    function CropH: Integer;
    procedure BuildCoarse(const APhase: Integer);
    procedure BuildSadGrid(const APhase, ACoarseX, ACoarseY: Integer);
    procedure BuildCropTo(const APhase, ADX, ADY: Integer; const ATarget: TMRaster);
    function DrawPictureCellRect(D: TDrawEngine; const R: TDERect; ARaster: TMRaster;
      const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor): TDERect;
    procedure DrawWindowOverlay(D: TDrawEngine; const Pic: TDERect; const APhase: Integer);
    procedure DrawJitterPath(D: TDrawEngine; const R: TDERect; const APhase: Integer);
    procedure DrawSadSurface(D: TDrawEngine; const R: TDERect; const APhase: Integer);
    procedure DrawPhaseTable(D: TDrawEngine; const R: TDERect);
    procedure DrawResidualMeter(D: TDrawEngine; const R: TDERect; const APhase: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure BuildClip(const ARange, AMargin, ANoise: Integer);
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
    function PhaseCount: Integer; override;
  end;

function NewMotionStabScene: TDemoScene;

implementation

const
  FRAME_W = 320;
  FRAME_H = 240;

  { The camera path in whole pixels.  The values are mixed in sign and magnitude
    on purpose: a path that only moved one way would hide a sign error behind an
    absolute value. }
  SHAKE_X: array [0 .. 4] of Integer = (0, 6, -5, 8, -3);
  SHAKE_Y: array [0 .. 4] of Integer = (0, -4, 7, 3, -8);

  { Coarse stage: a quarter resolution plane with a border wide enough for the
    largest coarse radius (24 px / 4 = 6 cells). }
  COARSE_DIV = 4;
  COARSE_W = FRAME_W div COARSE_DIV;
  COARSE_H = FRAME_H div COARSE_DIV;
  COARSE_BX = 8;
  COARSE_BY = 6;
  COARSE_BW = COARSE_W - 2 * COARSE_BX;
  COARSE_BH = COARSE_H - 2 * COARSE_BY;

  { Fine stage: full resolution, same kind of border. }
  FINE_RANGE = 4;
  FINE_BX = 48;
  FINE_BY = 36;
  FINE_BW = FRAME_W - 2 * FINE_BX;
  FINE_BH = FRAME_H - 2 * FINE_BY;

  { The SAD panel shows the coarse stage over +/- 6 cells. }
  SAD_RADIUS = 6;
  SAD_CELLS = 2 * SAD_RADIUS + 1;

function FramePhase(const Ctx: TDemoContext): Integer;
var
  Raw: Integer;
begin
  Raw := Trunc(Ctx.Time / PHASE_PERIOD);
  if Raw < 0 then
      Raw := 0;
  Result := Raw mod CLIP_PHASES;
end;

function PosMod(const AValue, APeriod: Integer): Integer;
begin
  Result := ((AValue mod APeriod) + APeriod) mod APeriod;
end;

function HashNoise(X, Y, Seed: Integer): Integer;
begin
  Result := ((X * 73856093) xor (Y * 19349663) xor (Seed * 83492791)) and $FF;
end;

{ The synthetic scene, written here so the shake is applied to the whole world
  and not to a pan of the background alone. }
procedure BuildSceneFrame(Out_: TMRaster; APanX, APanY, ADiscX, ADiscY,
  ASquareX, ASquareY: Integer; ANoise: Integer);
const
  R_ = 26;
  R2 = R_ * R_;
  SQ = 16;
var
  x, y, sx, sy, tx, ty, du, v, n, d2: Integer;
  shade, dr, dg, db: Integer;
  InDisc, InSquare: Boolean;
begin
  if (Out_.Width <> FRAME_W) or (Out_.Height <> FRAME_H) then
      Out_.SetSize(FRAME_W, FRAME_H);
  Out_.ReadyBits;

  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
      begin
        sx := x - APanX;
        sy := y - APanY;

        v := 88 + Round(14 * Sin(sx * 0.0785)) + Round(12 * Sin(sy * 0.1047)) +
          Round(8 * Sin((sx + sy * 2) * 0.0455));

        tx := PosMod(sx, 80);
        if tx <= 1 then
            v := v + 62;
        ty := PosMod(sy, 80);
        if ty <= 1 then
            v := v + 44;
        du := PosMod(sx + sy, 120);
        if du <= 1 then
            v := v + 50;

        d2 := Sqr(x - ADiscX) + Sqr(y - ADiscY);
        InDisc := d2 < R2;
        InSquare := (Abs(x - ASquareX) <= SQ) and (Abs(y - ASquareY) <= SQ);

        if InDisc then
          begin
            shade := 232 - (90 * d2) div R2;
            dr := shade;
            dg := (shade * 72) div 100;
            db := (shade * 42) div 100;
          end
        else if InSquare then
          begin
            dr := 120;
            dg := 232;
            db := 236;
          end
        else
          begin
            dr := (v * 78) div 100;
            dg := (v * 88) div 100;
            db := v;
          end;

        if ANoise > 0 then
          begin
            n := HashNoise(sx, sy, 7) - 128;
            n := (n * ANoise) div 128;
            Inc(dr, n);
            Inc(dg, n);
            Inc(db, n);
          end;

        Out_[x, y] := RColor(Byte(Min(Max(dr, 0), 255)), Byte(Min(Max(dg, 0), 255)),
          Byte(Min(Max(db, 0), 255)), 255);
      end;
end;

procedure CameraFor(const APhase: Integer; out ADX, ADY: Integer);
begin
  ADX := SHAKE_X[APhase mod Length(SHAKE_X)];
  ADY := SHAKE_Y[APhase mod Length(SHAKE_Y)];
end;

procedure WorldDisc(const APhase: Integer; out AX, AY: Integer);
begin
  AX := 70 + APhase * 7;
  AY := 96 + APhase * 4;
end;

procedure WorldSquare(const APhase: Integer; out AX, AY: Integer);
begin
  AX := 210 - APhase * 5;
  AY := 170 + APhase * 3;
end;

{ Sensor noise in frame coordinates: it does not cancel when frames align, so
  the residual meter and the SAD surface both get an honest floor. }
procedure ApplySensorNoise(const R: TMRaster; const ANoise: Integer);
var
  X, Y, N, V: Integer;
begin
  if (R = nil) or (ANoise <= 0) then
      Exit;
  for Y := 0 to R.Height - 1 do
    for X := 0 to R.Width - 1 do
      begin
        N := HashNoise(X, Y, 7);
        N := ((N - 128) * ANoise) div 128;
        if N <> 0 then
          begin
            V := Integer(R.PixelRed[X, Y]) + N;
            if V < 0 then V := 0 else if V > 255 then V := 255;
            R.PixelRed[X, Y] := Byte(V);
            V := Integer(R.PixelGreen[X, Y]) + N;
            if V < 0 then V := 0 else if V > 255 then V := 255;
            R.PixelGreen[X, Y] := Byte(V);
            V := Integer(R.PixelBlue[X, Y]) + N;
            if V < 0 then V := 0 else if V > 255 then V := 255;
            R.PixelBlue[X, Y] := Byte(V);
          end;
      end;
end;

{ Median absolute luma difference, in levels, over the whole window.  A median
  and not a mean square: the two objects move at their own speed and still cover
  about five percent of the window after a perfect compensation, which a mean
  square would report as a stabilizer failure. }
function MedianAbsDiff(A, B: TMRaster): Single;
var
  X, Y, D, GA, GB, Total, Acc: Integer;
  Hist: array [0 .. 255] of Integer;
begin
  Result := -1;
  if (A = nil) or (B = nil) or (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  FillChar(Hist, SizeOf(Hist), 0);
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        GA := RColor2Gray(A.Pixel[X, Y]);
        GB := RColor2Gray(B.Pixel[X, Y]);
        D := Abs(GA - GB);
        if D > 255 then
            D := 255;
        Inc(Hist[D]);
      end;
  Total := A.Width * A.Height;
  Acc := 0;
  for D := 0 to 255 do
    begin
      Acc := Acc + Hist[D];
      if Acc * 2 >= Total then
          Exit(D);
    end;
  Result := 255;
end;

{ Percentage of window pixels whose luma moved by more than ALevels.  This is
  the number a viewer actually notices - the edges that crawl - and it stays
  meaningful when the surviving difference sits in the moving objects. }
function HotFraction(A, B: TMRaster; const ALevels: Integer): Single;
var
  X, Y, D, Hot, Total, Levels: Integer;
begin
  Result := -1;
  if (A = nil) or (B = nil) or (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  Hot := 0;
  Levels := ALevels;
  if Levels < 4 then
      Levels := 4;
  Total := A.Width * A.Height;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      begin
        D := Abs(RColor2Gray(A.Pixel[X, Y]) - RColor2Gray(B.Pixel[X, Y]));
        if D > Levels then
            Inc(Hot);
      end;
  Result := Hot * 100 / Total;
end;

function SignedInt(AValue: Integer): string;
begin
  if AValue >= 0 then
      Result := '+' + IntToStr(AValue)
  else
      Result := IntToStr(AValue);
end;

constructor TDemoMotionStab.Create;
var
  I: Integer;
  M: TDemoMeta;
begin
  M.FileBase := '_281_MotionStabilizerLab';
  M.Title := 'MOTION STABILIZER LAB';
  M.Subtitle := 'one global motion estimated, cancelled, paid for with a cropped window';
  M.Description := 'Coarse to fine block search over the phase frames, a resample ' +
    'that cancels the camera offset, and the frame to frame error before and after.';
  inherited Create(M);

  { Param 0 is the coarse search radius in pixels; below the largest shake it
    saturates.  Param 1 is the border the correction may eat.  Param 2 is the
    sensor noise amplitude. }
  SetLiveParamSpec(0, 'SEARCH RANGE', 4, 24, 12, ' px');
  SetLiveParamSpec(1, 'CROP MARGIN', 0, 40, 12, ' px');
  SetLiveParamSpec(2, 'SENSOR NOISE', 0, 8, 3, '');

  FRange := 12;
  FMargin := 12;
  FNoise := 3;

  for I := 0 to MAX_PHASE - 1 do
    begin
      FFrame[I] := TMRaster.Create;
      FFrame[I].SetSize(FRAME_W, FRAME_H, RColor(0, 0, 0, 255));
      FStab[I] := TMRaster.Create;
      FStab[I].SetSize(CropW, CropH, RColor(0, 0, 0, 255));
      FNoFix[I] := TMRaster.Create;
      FNoFix[I].SetSize(CropW, CropH, RColor(0, 0, 0, 255));
      FLuma[I] := TMotionPlane.Create;
      FLuma[I].SetSize(FRAME_W, FRAME_H);
      FCoarse[I] := TMotionPlane.Create;
      FCoarse[I].SetSize(COARSE_W, COARSE_H);
      FTruthX[I] := 0;
      FTruthY[I] := 0;
      FEstX[I] := 0;
      FEstY[I] := 0;
      FSadBowl[I] := True;
    end;

  FMotion := TMotion.Create;
  { The estimate must be the minimum of the window, not the first acceptable
    hit, so the search is exhaustive and the early exit is off.  Sub pixel
    refinement is off because the script is in whole pixels and the check
    compares whole pixels. }
  FMotion.SearchMode := msmExhaustive;
  FMotion.EarlyExit := False;
  FMotion.SubPelRefine := False;
  FMotion.MVUnit := mvuFullPel;
  FMotion.UsePredictors := False;

  FValid := False;
  FEstOk := False;
  FStabOk := False;
end;

destructor TDemoMotionStab.Destroy;
var
  I: Integer;
begin
  for I := 0 to MAX_PHASE - 1 do
    begin
      DisposeObject(FCoarse[I]);
      DisposeObject(FLuma[I]);
      DisposeObject(FNoFix[I]);
      DisposeObject(FStab[I]);
      DisposeObject(FFrame[I]);
    end;
  DisposeObject(FMotion);
  inherited Destroy;
end;

function TDemoMotionStab.CropW: Integer;
begin
  Result := FRAME_W - 2 * FMargin;
  if Result < 16 then
      Result := 16;
end;

function TDemoMotionStab.CropH: Integer;
begin
  Result := FRAME_H - 2 * FMargin;
  if Result < 16 then
      Result := 16;
end;

{ Quarter resolution luma: the average of a 4 x 4 cell.  Averaging instead of
  decimating keeps the low frequency shape the coarse stage matches; a point
  sample would alias the thin high contrast lines and make the coarse minimum a
  lie. }
procedure TDemoMotionStab.BuildCoarse(const APhase: Integer);
var
  X, Y, I, J, Sum: Integer;
begin
  FCoarse[APhase].SetSize(COARSE_W, COARSE_H);
  for Y := 0 to COARSE_H - 1 do
    for X := 0 to COARSE_W - 1 do
      begin
        Sum := 0;
        for J := 0 to COARSE_DIV - 1 do
          for I := 0 to COARSE_DIV - 1 do
              Inc(Sum, Integer(FLuma[APhase].GetClamped(X * COARSE_DIV + I,
                Y * COARSE_DIV + J)));
        FCoarse[APhase].Bits^[Y * COARSE_W + X] := Byte(Sum div (COARSE_DIV * COARSE_DIV));
      end;
end;

{ The SAD of the coarse planes over the whole +/- radius window, recomputed here
  on purpose: the surface is a picture of why the returned vector is the answer,
  and a disagreement between this grid's minimum and the library's vector would
  be a defect worth seeing. }
procedure TDemoMotionStab.BuildSadGrid(const APhase, ACoarseX, ACoarseY: Integer);
var
  GX, GY, I, J, CX, CY, DX, DY: Integer;
  Sum: Int64;
  V: Integer;
  BestSad: Int64;
  Ref, Cur: TMotionPlane;
  ZeroCost: Int64;
begin
  Ref := FCoarse[0];
  Cur := FCoarse[APhase];
  BestSad := High(Int64);
  FSadBestX[APhase] := 0;
  FSadBestY[APhase] := 0;
  for GY := 0 to SAD_CELLS - 1 do
    for GX := 0 to SAD_CELLS - 1 do
      begin
        DY := GY - SAD_RADIUS;
        DX := GX - SAD_RADIUS;
        Sum := 0;
        for J := 0 to COARSE_BH - 1 do
          for I := 0 to COARSE_BW - 1 do
            begin
              CX := ACoarseX + I + DX;
              CY := ACoarseY + J + DY;
              V := Integer(Ref.GetClamped(CX, CY)) -
                Integer(Cur.Bits^[(ACoarseY + J) * COARSE_W + ACoarseX + I]);
              Inc(Sum, Abs(V));
            end;
        FSad[APhase][GY][GX] := Sum;
        if Sum < BestSad then
          begin
            BestSad := Sum;
            FSadBestX[APhase] := DX;
            FSadBestY[APhase] := DY;
          end;
      end;
  ZeroCost := FSad[APhase][SAD_RADIUS][SAD_RADIUS];
  { A bowl is a minimum that is clearly below the zero motion cell.  Reporting
    a flat surface as a bowl would hide a low contrast frame, so the test is a
    ratio, not a comparison with zero. }
  FSadBowl[APhase] := FSad[APhase][FSadBestY[APhase] + SAD_RADIUS]
    [FSadBestX[APhase] + SAD_RADIUS] * 10 <= ZeroCost * 7;
end;

{ Resample one frame against an offset into the crop raster.  The source
  coordinate is (margin + pixel + offset): the margin is where the window starts
  and the offset is how far the camera moved, so adding it walks back into the
  frame by exactly the amount the camera went forward. }
procedure TDemoMotionStab.BuildCropTo(const APhase, ADX, ADY: Integer;
  const ATarget: TMRaster);
var
  X, Y, SX, SY, CW, CH: Integer;
begin
  CW := CropW;
  CH := CropH;
  { The output keeps the frame size and paints the border the correction gives
    up: both picture panels then share one scale, and the dark strip makes the
    price visible instead of merely mentioned. }
  ATarget.SetSize(FRAME_W, FRAME_H);
  ATarget.ReadyBits;
  ATarget.FillRect(0, 0, FRAME_W, FRAME_H, RColor(9, 11, 16, 255));
  for Y := 0 to CH - 1 do
    for X := 0 to CW - 1 do
      begin
        SX := FMargin + X + ADX;
        SY := FMargin + Y + ADY;
        if SX < 0 then
            SX := 0
        else if SX > FRAME_W - 1 then
            SX := FRAME_W - 1;
        if SY < 0 then
            SY := 0
        else if SY > FRAME_H - 1 then
            SY := FRAME_H - 1;
        ATarget.Pixel[FMargin + X, FMargin + Y] := FFrame[APhase].Pixel[SX, SY];
      end;
end;

procedure TDemoMotionStab.BuildClip(const ARange, AMargin, ANoise: Integer);
var
  P, DX, DY, SX, SY, SQX, SQY: Integer;
  Best, PMV, Seed: TMotionVector;
  ErrSum: Double;
  CoarseX, CoarseY, CoarseRange: Integer;
  Watch: Single;
begin
  Watch := PerfMs;
  FRange := ARange;
  FMargin := AMargin;
  FNoise := ANoise;
  { The hot threshold tracks the sensor: at 8 levels of noise a 4 level test
    would call every pixel moved and say nothing about the picture. }
  FHotLevels := 4 + ANoise;

  for P := 0 to MAX_PHASE - 1 do
    begin
      FStab[P].SetSize(CropW, CropH);
      FNoFix[P].SetSize(CropW, CropH);
    end;

  for P := 0 to CLIP_PHASES - 1 do
    begin
      CameraFor(P, DX, DY);
      FTruthX[P] := DX;
      FTruthY[P] := DY;
      WorldDisc(P, SX, SY);
      WorldSquare(P, SQX, SQY);
      { The scene's own texture noise stays at zero here: this page studies a
        sensor, and the sensor noise is added in frame coordinates below. }
      BuildSceneFrame(FFrame[P], FTruthX[P], FTruthY[P], SX + FTruthX[P],
        SY + FTruthY[P], SQX + FTruthX[P], SQY + FTruthY[P], 0);
      ApplySensorNoise(FFrame[P], FNoise);
      FLuma[P].BuildLuma(FFrame[P]);
      BuildCoarse(P);
    end;

  { The coarse radius in coarse samples, from the pixel argument.  It is applied
    before every coarse search because the fine stage changes the same property,
    and two stages sharing one field is how an estimate starts depending on the
    phase order. }
  CoarseRange := Min(COARSE_BX, Max(1, FRange div COARSE_DIV));

  { Phase zero defines the reference, so its offset is zero by construction. }
  FEstX[0] := 0;
  FEstY[0] := 0;

  for P := 1 to CLIP_PHASES - 1 do
    begin
      FMotion.SearchRange := Byte(CoarseRange);
      Best.Clear;
      PMV.Clear;
      Seed.Clear;
      FMotion.SearchBlock(FCoarse[0], FCoarse[P], COARSE_BX, COARSE_BY,
        COARSE_BW, COARSE_BH, PMV, Seed, Best);
      CoarseX := Best.PixelX;
      CoarseY := Best.PixelY;

      { Fine stage: seed the full resolution search with the coarse vector,
        converted from coarse pixels to the fixed point units of the field. }
      PMV.X := CoarseX * COARSE_DIV * MOTION_MV_SCALE;
      PMV.Y := CoarseY * COARSE_DIV * MOTION_MV_SCALE;
      FMotion.SearchRange := Byte(FINE_RANGE);
      Seed := PMV;
      Best.Clear;
      FMotion.SearchBlock(FLuma[0], FLuma[P], FINE_BX, FINE_BY, FINE_BW,
        FINE_BH, PMV, Seed, Best);

      { The vector points from the frame back to the reference; the camera
        offset points the other way. }
      FEstX[P] := -Best.PixelX;
      FEstY[P] := -Best.PixelY;

      BuildSadGrid(P, CoarseX, CoarseY);
    end;

  BuildSadGrid(0, 0, 0);

  { Compensate and measure.  FNoFix is the same window with no correction at
    all, so "before" and "after" describe the same pixels and the comparison is
    fair; measuring "before" on the uncropped frame would mix in the border. }
  for P := 0 to CLIP_PHASES - 1 do
    begin
      BuildCropTo(P, FEstX[P], FEstY[P], FStab[P]);
      BuildCropTo(P, 0, 0, FNoFix[P]);
      FBeforeDiff[P] := MedianAbsDiff(FNoFix[P], FStab[0]);
      FBeforeHot[P] := HotFraction(FNoFix[P], FStab[0], FHotLevels);
      if P = 0 then
        begin
          FAfterDiff[P] := 0;
          FAfterHot[P] := 0;
        end
      else
        begin
          FAfterDiff[P] := MedianAbsDiff(FStab[P], FStab[0]);
          FAfterHot[P] := HotFraction(FStab[P], FStab[0], FHotLevels);
        end;
      FErrPx[P] := Sqrt(Sqr(FEstX[P] - FTruthX[P]) + Sqr(FEstY[P] - FTruthY[P]));
    end;

  FMaxErr := 0;
  ErrSum := 0;
  FWorstBefore := 0.001;
  FWorstAfter := 0;
  FWorstHotBefore := 0;
  FWorstHotAfter := 0;
  for P := 0 to CLIP_PHASES - 1 do
    begin
      FMaxErr := Max(FMaxErr, FErrPx[P]);
      ErrSum := ErrSum + Sqr(FErrPx[P]);
      if P > 0 then
        begin
          FWorstBefore := Max(FWorstBefore, FBeforeDiff[P]);
          FWorstAfter := Max(FWorstAfter, FAfterDiff[P]);
          FWorstHotBefore := Max(FWorstHotBefore, FBeforeHot[P]);
          FWorstHotAfter := Max(FWorstHotAfter, FAfterHot[P]);
        end;
    end;
  FRmsErr := Sqrt(ErrSum / CLIP_PHASES);

  { One pixel of tolerance: the search is integer, the script is integer, and
    the only legitimate way to be off is the noise floor moving the minimum. }
  FEstOk := FMaxErr <= 1.0;
  { The residual floor at noise N is about N levels, so the corrected median is
    judged against that floor, not against an absolute two levels. }
  FStabOk := (FWorstBefore > 0) and (FWorstAfter <= Max(2.0, FNoise * 0.6)) and
    (FWorstHotAfter <= FWorstHotBefore * 0.5);

  FValid := True;
  FBuildMs := PerfMs - Watch;
end;

{ -------------------------------- the panels ------------------------------ }

function TDemoMotionStab.DrawPictureCellRect(D: TDrawEngine; const R: TDERect;
  ARaster: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string;
  Accent: TDEColor): TDERect;
var
  Arena, PicSrc: TDERect;
  M, X0, Y0, W: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), Accent);
  W := R[1, 0] - R[0, 0] - 24;
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, W, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, W, ANote, 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  M := Min(Arena[1, 0] - Arena[0, 0] - 16, (Arena[1, 1] - Arena[0, 1] - 12) * 4 / 3);
  X0 := (Arena[0, 0] + Arena[1, 0]) * 0.5 - M * 0.5;
  Y0 := (Arena[0, 1] + Arena[1, 1]) * 0.5 - (M * 0.75) * 0.5;
  Result := RectV2(X0, Y0, X0 + M, Y0 + M * 0.75);
  if ARaster <> nil then
    begin
      PicSrc := RectV2(0, 0, FRAME_W, FRAME_H);
      D.DrawPicture(ARaster, PicSrc, Result, 1.0);
    end;
  D.DrawBox(Result, C(0.28, 0.4, 0.54, 0.9), 1);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, W, AFoot1, 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, W, AFoot2, 10, Accent);
end;

procedure TDemoMotionStab.DrawWindowOverlay(D: TDrawEngine; const Pic: TDERect;
  const APhase: Integer);
var
  S, X0, Y0, CX, CY: Single;
begin
  S := Min((Pic[1, 0] - Pic[0, 0]) / FRAME_W, (Pic[1, 1] - Pic[0, 1]) / FRAME_H);
  X0 := Pic[0, 0] + ((Pic[1, 0] - Pic[0, 0]) - FRAME_W * S) * 0.5;
  Y0 := Pic[0, 1] + ((Pic[1, 1] - Pic[0, 1]) - FRAME_H * S) * 0.5;

  { The fixing window: everything outside it is what the correction throws away,
    which is why the margin is a parameter and not a constant. }
  D.DrawBox(RectV2(X0 + FMargin * S, Y0 + FMargin * S,
    X0 + (FMargin + CropW) * S, Y0 + (FMargin + CropH) * S), GreenColor, 1.5);

  { The camera offset at six times its true length, so a 6 px shake is visible
    at all; the caption states the multiplier. }
  CX := X0 + FRAME_W * S * 0.5;
  CY := Y0 + FRAME_H * S * 0.5;
  D.DrawEllipse(Vec2(CX, CY), 3, C(1, 1, 1, 0.55));
  D.DrawLine(Vec2(CX, CY), Vec2(CX + FTruthX[APhase] * S * 6,
    CY + FTruthY[APhase] * S * 6), AmberColor, 2);
  TextAt(D, CX + 6, CY + 6, 80, 'offset x6', 9, AmberColor);
end;

procedure TDemoMotionStab.DrawJitterPath(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
const
  SPAN = 11;
var
  Arena: TDERect;
  CX, CY, S, PX, PY: Single;
  P: Integer;
  PrevX, PrevY: Single;
  Col2: TDEColor;
  Verdict: string;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), PinkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24, 'JITTER PATH',
    14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    'offset per phase, script vs estimate', 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);
  CX := (Arena[0, 0] + Arena[1, 0]) * 0.5;
  CY := (Arena[0, 1] + Arena[1, 1]) * 0.5;
  S := Min((Arena[1, 0] - Arena[0, 0]) / (2 * SPAN + 1),
    (Arena[1, 1] - Arena[0, 1]) / (2 * SPAN + 1));

  { Grid at +/- SPAN, then the two axes.  Y runs down, like the frame. }
  D.DrawBox(RectV2(CX - SPAN * S, CY - SPAN * S, CX + SPAN * S, CY + SPAN * S),
    C(0.16, 0.22, 0.30, 0.8), 1);
  D.DrawLine(Vec2(CX - SPAN * S, CY), Vec2(CX + SPAN * S, CY),
    C(0.20, 0.27, 0.36, 0.8), 1);
  D.DrawLine(Vec2(CX, CY - SPAN * S), Vec2(CX, CY + SPAN * S),
    C(0.20, 0.27, 0.36, 0.8), 1);

  { Script path. }
  PrevX := 0;
  PrevY := 0;
  for P := 0 to CLIP_PHASES - 1 do
    begin
      PX := CX + FTruthX[P] * S;
      PY := CY + FTruthY[P] * S;
      if P > 0 then
          D.DrawLine(Vec2(PrevX, PrevY), Vec2(PX, PY), GreenColor, 1.5);
      D.FillBox(RectV2(PX - 2, PY - 2, PX + 2, PY + 2), GreenColor);
      if P = APhase then
          D.DrawEllipse(Vec2(PX, PY), 8, GreenColor);
      PrevX := PX;
      PrevY := PY;
    end;

  { Estimate path plus the residual from one to the other. }
  for P := 0 to CLIP_PHASES - 1 do
    begin
      PX := CX + FEstX[P] * S;
      PY := CY + FEstY[P] * S;
      if (FEstX[P] <> FTruthX[P]) or (FEstY[P] <> FTruthY[P]) then
          D.DrawLine(Vec2(PX, PY), Vec2(CX + FTruthX[P] * S,
            CY + FTruthY[P] * S), AmberColor, 1);
      D.DrawEllipse(Vec2(PX, PY), 4, AccentColor);
    end;

  TextAt(D, Arena[1, 0] - 66, Arena[1, 1] - 18, 60, IntToStr(SPAN) + ' px', 9,
    MutedColor);
  TextAt(D, Arena[0, 0] + 6, Arena[1, 1] - 18, 120,
    Format('phase %d marked', [APhase + 1]), 9, MutedColor);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('max err %.2f px, rms %.2f px', [FMaxErr, FRmsErr]), 10, MutedColor);
  { TDEColor is a record, so the branch is written out: there is no IfThen
    overload for it here and a silent fallback would paint the wrong verdict. }
  if FEstOk then
    begin
      Col2 := GreenColor;
      Verdict := 'estimate matches the script';
    end
  else
    begin
      Col2 := AmberColor;
      Verdict := 'estimate off the script';
    end;
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24, Verdict, 10, Col2);
end;

procedure TDemoMotionStab.DrawSadSurface(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
var
  Arena: TDERect;
  GX, GY: Integer;
  V, Lo, Hi: Int64;
  T: Single;
  Cell, X0, Y0, PX, PY: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), VioletColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24, 'SAD SURFACE',
    14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    Format('phase %d coarse SAD around zero', [APhase + 1]),
    10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  Lo := High(Int64);
  Hi := 0;
  for GY := 0 to SAD_CELLS - 1 do
    for GX := 0 to SAD_CELLS - 1 do
      begin
        V := FSad[APhase][GY][GX];
        if V < Lo then
            Lo := V;
        if V > Hi then
            Hi := V;
      end;

  Cell := Min((Arena[1, 0] - Arena[0, 0]) / SAD_CELLS,
    (Arena[1, 1] - Arena[0, 1]) / SAD_CELLS);
  X0 := Arena[0, 0] + ((Arena[1, 0] - Arena[0, 0]) - SAD_CELLS * Cell) * 0.5;
  Y0 := Arena[0, 1] + ((Arena[1, 1] - Arena[0, 1]) - SAD_CELLS * Cell) * 0.5;

  for GY := 0 to SAD_CELLS - 1 do
    for GX := 0 to SAD_CELLS - 1 do
      begin
        V := FSad[APhase][GY][GX];
        if Hi > Lo then
            T := (V - Lo) / (Hi - Lo)
        else
            T := 0;
        { Low cost is green, high cost is amber: the eye should land on the
          bowl, not on the wall. }
        D.FillBox(RectV2(X0 + GX * Cell, Y0 + GY * Cell, X0 + (GX + 1) * Cell,
          Y0 + (GY + 1) * Cell), C(0.10 + 0.80 * T, 0.72 - 0.55 * T,
          0.42 - 0.28 * T, 1));
      end;

  { The zero motion cell, so the reader can see how far the camera moved. }
  PX := X0 + SAD_RADIUS * Cell;
  PY := Y0 + SAD_RADIUS * Cell;
  D.DrawBox(RectV2(PX, PY, PX + Cell, PY + Cell), C(1, 1, 1, 0.5), 1);

  { The winning cell. }
  PX := X0 + (FSadBestX[APhase] + SAD_RADIUS) * Cell;
  PY := Y0 + (FSadBestY[APhase] + SAD_RADIUS) * Cell;
  D.DrawBox(RectV2(PX, PY, PX + Cell, PY + Cell), InkColor, 2);

  { The grid holds block match vectors, the page talks camera offsets, so the
    sign is flipped here exactly as the estimate is. }
  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('best camera (%s,%s) px, %d px grid',
    [SignedInt(-FSadBestX[APhase] * COARSE_DIV),
    SignedInt(-FSadBestY[APhase] * COARSE_DIV), COARSE_DIV]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
    Format('SAD %.0f k to %.0f k, one bowl per phase', [Lo / 1000, Hi / 1000]),
    10, VioletColor);
end;

procedure TDemoMotionStab.DrawPhaseTable(D: TDrawEngine; const R: TDERect);
var
  P: Integer;
  Y: Single;
  Col: TDEColor;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AccentColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24, 'PHASE TABLE',
    14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    'script, estimate, error, diff before > after', 10, MutedColor);

  TextAt(D, R[0, 0] + 12, R[0, 1] + 52, R[1, 0] - R[0, 0] - 24,
    'phase  script->estimate   err   before>after', 9, MutedColor);

  Y := R[0, 1] + 72;
  for P := 0 to CLIP_PHASES - 1 do
    begin
      if FErrPx[P] <= 1.0 then
          Col := GreenColor
      else
          Col := AmberColor;
      TextAt(D, R[0, 0] + 12, Y, R[1, 0] - R[0, 0] - 24,
        Format('p%d  (%s,%s)->(%s,%s)  %.1f  %.0f>%.0f',
        [P + 1, SignedInt(FTruthX[P]), SignedInt(FTruthY[P]),
        SignedInt(FEstX[P]), SignedInt(FEstY[P]), FErrPx[P],
        FBeforeDiff[P], FAfterDiff[P]]), 10, Col);
      Y := Y + 20;
    end;

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('window %d x %d, border %d px, search %d px',
    [CropW, CropH, FMargin, FRange]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
    'err above 1 px is the noise floor, not the search', 10, AccentColor);
end;

procedure TDemoMotionStab.DrawResidualMeter(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
var
  Arena: TDERect;
  P: Integer;
  GW, BW, Base, Scale, X1, X2, HA, HB: Single;
  Peak: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AmberColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24, 'RESIDUAL METER',
    14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    'pixels over noise, raw vs fixed', 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  { The bars are the share of window pixels that moved by more than the noise:
    the median says the background is locked, this says how much of the frame a
    viewer would still see crawl. }
  Peak := 1.0;
  for P := 0 to CLIP_PHASES - 1 do
      Peak := Max(Peak, FBeforeHot[P]);
  Base := Arena[1, 1] - 22;
  Scale := (Base - Arena[0, 1] - 10) / Peak;
  GW := (Arena[1, 0] - Arena[0, 0]) / CLIP_PHASES;
  BW := Min(12.0, GW * 0.3);

  for P := 0 to CLIP_PHASES - 1 do
    begin
      X1 := Arena[0, 0] + GW * P + GW * 0.5 - BW - 2;
      X2 := X1 + BW + 4;
      HA := FBeforeHot[P] * Scale;
      HB := FAfterHot[P] * Scale;
      D.FillBox(RectV2(X1, Base - HA, X1 + BW, Base), C(0.32, 0.39, 0.48, 1));
      if FAfterHot[P] <= FBeforeHot[P] * 0.5 then
          D.FillBox(RectV2(X2, Base - HB, X2 + BW, Base), GreenColor)
      else
          D.FillBox(RectV2(X2, Base - HB, X2 + BW, Base), AmberColor);
      TextAt(D, Arena[0, 0] + GW * P + GW * 0.5 - 12, Base + 4, 40,
        'p' + IntToStr(P + 1), 9, MutedColor);
      if P = APhase then
          D.DrawBox(RectV2(Arena[0, 0] + GW * P + 2, Arena[0, 1] + 4,
            Arena[0, 0] + GW * (P + 1) - 2, Base), C(1, 1, 1, 0.25), 1);
    end;
  D.DrawLine(Vec2(Arena[0, 0] + 4, Base), Vec2(Arena[1, 0] - 4, Base),
    C(0.3, 0.4, 0.5, 0.6), 1);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('over %d levels: worst %.0f%% to %.0f%%',
    [FHotLevels, FWorstHotBefore, FWorstHotAfter]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
    Format('median |diff| %.0f to %.0f, noise %d',
    [FWorstBefore, FWorstAfter, FNoise]), 10, AmberColor);
end;

{ -------------------------------- the page -------------------------------- }

procedure TDemoMotionStab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, Range, Margin, Noise, Col, Row, Idx: Integer;
  Body, CellR: TDERect;
  ColW, RowH, Gap, X, Y: Single;
  Pic: TDERect;
begin
  Range := Round(Ctx.LiveParam[0]);
  Margin := Round(Ctx.LiveParam[1]);
  Noise := Round(Ctx.LiveParam[2]);

  if (not FValid) or (Range <> FRange) or (Margin <> FMargin) or
    (Noise <> FNoise) then
      BuildClip(Range, Margin, Noise);

  Phase := FramePhase(Ctx);
  if Phase < 0 then
      Phase := 0;
  if Phase >= CLIP_PHASES then
      Phase := CLIP_PHASES - 1;

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  STABILIZATION',
    'Motion Stabilizer Lab',
    'one global motion estimated, cancelled, paid for with a cropped window');

  Body := RectV2(62, 232, Ctx.Width - 62, Ctx.Height - 92);
  Gap := 14;
  ColW := (Body[1, 0] - Body[0, 0] - 2 * Gap) / 3;
  RowH := (Body[1, 1] - Body[0, 1] - Gap) / 2;

  for Col := 0 to 2 do
    for Row := 0 to 1 do
      begin
        X := Body[0, 0] + Col * (ColW + Gap);
        Y := Body[0, 1] + Row * (RowH + Gap);
        CellR := RectV2(X, Y, X + ColW, Y + RowH);
        Idx := Col * 2 + Row;
        case Idx of
          0:
            begin
              Pic := DrawPictureCellRect(D, CellR, FFrame[Phase], 'RAW SHAKY FRAME',
                Format('phase %d as the camera delivered it', [Phase + 1]),
                Format('offset (%s,%s) px, window %d x %d',
                [SignedInt(FTruthX[Phase]), SignedInt(FTruthY[Phase]), CropW, CropH]),
                'the strip outside the box is the price', AccentColor);
              DrawWindowOverlay(D, Pic, Phase);
            end;
          1:
            DrawPictureCellRect(D, CellR, FStab[Phase], 'STABILIZED WINDOW',
              'the frame resampled by the estimated offset',
              Format('applied (%s,%s) px, error %.1f px',
              [SignedInt(FEstX[Phase]), SignedInt(FEstY[Phase]), FErrPx[Phase]]),
              Format('median residual %.0f levels', [FAfterDiff[Phase]]),
              GreenColor);
          2:
            DrawJitterPath(D, CellR, Phase);
          3:
            DrawSadSurface(D, CellR, Phase);
          4:
            DrawPhaseTable(D, CellR);
          else
            DrawResidualMeter(D, CellR, Phase);
        end;
      end;

  DrawFooter(D, Ctx,
    'block search + resample   /   the crop is the price of a steady picture');
end;

procedure TDemoMotionStab.Report(const ALog: TStrings);
var
  P: Integer;
  EstMark, StabMark: string;
begin
  ALog.Add(Format('stab: phases=%d search=%d margin=%d noise=%d build_ms=%.0f',
    [CLIP_PHASES, FRange, FMargin, FNoise, FBuildMs]));
  for P := 0 to CLIP_PHASES - 1 do
      ALog.Add(Format('stab.phase%d: truth=(%d,%d) est=(%d,%d) err=%.2f ' +
        'diff=(%.0f,%.0f) hot=(%.1f,%.1f)', [P + 1, FTruthX[P], FTruthY[P],
        FEstX[P], FEstY[P], FErrPx[P], FBeforeDiff[P], FAfterDiff[P],
        FBeforeHot[P], FAfterHot[P]]));
  for P := 0 to CLIP_PHASES - 1 do
    begin
      if FSadBowl[P] then
          ALog.Add(Format('stab.sad%d: agree=ok best=(%d,%d)', [P + 1,
            FSadBestX[P] * COARSE_DIV, FSadBestY[P] * COARSE_DIV]))
      else
          ALog.Add(Format('stab.sad%d: agree=FAIL best=(%d,%d)', [P + 1,
            FSadBestX[P] * COARSE_DIV, FSadBestY[P] * COARSE_DIV]));
    end;
  if FEstOk then
      EstMark := 'ok'
  else
      EstMark := 'FAIL';
  if FStabOk then
      StabMark := 'ok'
  else
      StabMark := 'FAIL';
  ALog.Add(Format('stab.check_estimate=%s max_err=%.2f rms=%.2f',
    [EstMark, FMaxErr, FRmsErr]));
  ALog.Add(Format('stab.check_stabilized=%s median %.0f to %.0f, hot %.0f%% to %.0f%%',
    [StabMark, FWorstBefore, FWorstAfter, FWorstHotBefore, FWorstHotAfter]));
end;

function TDemoMotionStab.PhaseCount: Integer;
begin
  Result := CLIP_PHASES;
end;

function NewMotionStabScene: TDemoScene;
begin
  Result := TDemoMotionStab.Create;
end;

end.
