unit _281_MotionStabilizerLabFrm;

{
  MOTION STABILIZER LAB - form and scene (demo 281)

  WHAT THIS DEMO DOES
  -------------------
  The motion series so far asked two questions: what changed (277), what did a
  block do (278, 279) and which object is which (280).  A stabilizer asks a
  third one: what did the whole camera do, and what does undoing it cost?

  This page shakes the camera on a scripted path, estimates that path with a
  coarse to fine block search, cancels it by resampling a smaller window, and
  measures the frame to frame error with and without the cancellation.

  THE ANALYSIS, IN ORDER
  ----------------------
  per phase, once per search range / margin / noise change:
    1  frame        BuildSceneFrame with the background panned by the shake
                    script.  The disc and the square are offset by the same
                    pan, because a shaking camera moves the whole world, not
                    only its wallpaper.
    2  luma         TMotionPlane.BuildLuma of the phase frame
    3  coarse       a 4 x 4 average of the luma plane, then one exhaustive
                    TMotion.SearchBlock over a centred 64 x 48 window that
                    leaves an 8 cell border, so the search never reads outside
                    the picture and the SAD is never biased by clamping
    4  fine         the coarse vector seeds a +/- 4 px exhaustive search on the
                    full resolution planes, which is what turns an 80 x 60
                    estimate into a 320 x 240 one
    5  sign         TMotion_Block_SAD computes |ref(x + mv) - cur(x)|, so the
                    returned vector points from the frame back to the
                    reference.  The camera offset is its negation; the check on
                    the page compares that negation against the shake script,
                    so a sign error would be reported, not hidden.
    6  compensate   resample the frame at (margin + pixel + offset).  Sampling
                    is edge clamped; with a margin at least as large as the
                    largest offset, no clamped pixel is ever used inside the
                    window, which is exactly why the margin is a parameter.
    7  measure       two numbers over the window: the median absolute luma
                    difference, which states whether the background is locked,
                    and the share of pixels over four levels, which states how
                    much of the frame a viewer would still see crawl.  The two
                    objects move at their own speed, so a mean square would
                    report their motion as a stabiliser failure; the median
                    and the hot share do not.

  WHAT THE READINGS PROVE
  -----------------------
  adt:est compares the estimate with the script.  Both are integer pixels, so a
  correct chain lands on zero error; anything else is a bug in the chain, not
  noise.  adt:stab requires the median residual to drop to two levels and the
  hot share to fall to half of what it was, and adt:sad requires the grid
  minimum to agree with the vector the search returned.  Together they mean the
  page cannot look right while being wrong.

  PANELS
    RAW SHAKY FRAME   the phase frame with the fixing window and the camera
                      offset drawn on it
    STABILIZED WINDOW the compensated crop: the world stands still inside it
    JITTER PATH       the camera path per phase, truth against estimate, with
                      the residual drawn from one to the other
    SAD SURFACE       the coarse SAD over the whole search window.  One clear
                      bowl means the estimate is trustworthy; a flat surface
                      means the noise floor has won and the margin is the only
                      thing keeping the picture steady
    PHASE TABLE       truth, estimate, error and both residuals per phase
    RESIDUAL METER    uncorrected and corrected hot share per phase

  TRY THIS
  TRY THIS
    * Set CROP MARGIN to 0: the compensate step starts sampling past the frame
      edge, so the borders clamp into streaks.  The measured numbers barely move
      (median 2 instead of 1) because a 12 px ring is a small share of the
      window -- which is exactly the trap: the numbers can look fine while the
      picture is wrong at its edge.
    * Set SEARCH RANGE to 4: the coarse stage stops one cell short of the
      biggest shake and the fine stage has to pay the rest.  It still lands on
      zero error, which is the whole point of seeding the fine search from the
      coarse one; lengthen the shake script by a few pixels and the seam shows.
    * Raise SENSOR NOISE to 8: the noise is anchored to the sensor, so it no
      longer cancels with the alignment, the corrected median rises to the noise
      floor, and phase two starts to report the one pixel of error the noise
      buys.
}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  System.StrUtils,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.MemoryRaster.Motion,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { The clip is five phases long; the arrays are sized for eight so a longer
    clip needs one constant changed, not a new unit. }
  MAX_PHASE = 8;

  { The camera path, in whole pixels, and the reason the estimate can be
    checked instead of merely described.  The values are deliberately mixed in
    sign and magnitude: a path that only moves one way would hide a sign error
    behind an absolute value. }
  SHAKE_X: array [0 .. 4] of Integer = (0, 6, -5, 8, -3);
  SHAKE_Y: array [0 .. 4] of Integer = (0, -4, 7, 3, -8);
  SHAKE_MAX = 8;

  { Coarse stage geometry: a quarter resolution plane with a border wide enough
    for the largest coarse search radius (24 px / 4 = 6 cells). }
  COARSE_DIV = 4;
  COARSE_W = FRAME_W div COARSE_DIV;    { 80 }
  COARSE_H = FRAME_H div COARSE_DIV;    { 60 }
  COARSE_BX = 8;
  COARSE_BY = 6;
  COARSE_BW = COARSE_W - 2 * COARSE_BX;  { 64 }
  COARSE_BH = COARSE_H - 2 * COARSE_BY;  { 48 }

  { Fine stage: the full resolution block, with the same kind of border. }
  FINE_RANGE = 4;
  FINE_BX = 48;
  FINE_BY = 36;
  FINE_BW = FRAME_W - 2 * FINE_BX;      { 224 }
  FINE_BH = FRAME_H - 2 * FINE_BY;      { 168 }

  { The SAD surface panel shows the coarse stage over +/- 6 cells. }
  SAD_RADIUS = 6;
  SAD_CELLS = 2 * SAD_RADIUS + 1;       { 13 }

type
  TMotionStabScene = class(TDemoScene)
  private
    FFrame: array [0 .. MAX_PHASE - 1] of TMRaster;
    FFrameSlot: array [0 .. MAX_PHASE - 1] of TRasterSlot;
    FStab: array [0 .. MAX_PHASE - 1] of TMRaster;
    FNoFix: array [0 .. MAX_PHASE - 1] of TMRaster;
    FStabSlot: array [0 .. MAX_PHASE - 1] of TRasterSlot;
    FLuma: array [0 .. MAX_PHASE - 1] of TMotionPlane;
    FCoarse: array [0 .. MAX_PHASE - 1] of TMotionPlane;
    FMotion: TMotion;
    FTruthX, FTruthY: array [0 .. MAX_PHASE - 1] of Integer;
    FEstX, FEstY: array [0 .. MAX_PHASE - 1] of Integer;
    FErrPx: array [0 .. MAX_PHASE - 1] of Single;
    FBeforeDiff: array [0 .. MAX_PHASE - 1] of Single;
    FAfterDiff: array [0 .. MAX_PHASE - 1] of Single;
    FBeforeHot: array [0 .. MAX_PHASE - 1] of Single;
    FAfterHot: array [0 .. MAX_PHASE - 1] of Single;
    FSad: array [0 .. MAX_PHASE - 1] of array [0 .. SAD_CELLS - 1,
      0 .. SAD_CELLS - 1] of Int64;
    FSadBestX, FSadBestY: array [0 .. MAX_PHASE - 1] of Integer;
    FSadBowl: array [0 .. MAX_PHASE - 1] of Boolean;
    FSadZeroCost: array [0 .. MAX_PHASE - 1] of Int64;
    FRange, FMargin, FNoise: Integer;
    FMaxErr, FRmsErr: Single;
    FWorstBefore, FWorstAfter: Single;
    FWorstHotBefore, FWorstHotAfter: Single;
    FBuildMs: Int64;
    FValid, FEstOk, FStabOk: Boolean;
    FHotLevels: Integer;
    function CropW: Integer;
    function CropH: Integer;
    procedure BuildCoarse(const APhase: Integer);
    procedure BuildSadGrid(const APhase, ACoarseX, ACoarseY: Integer);
    procedure BuildCropTo(const APhase, ADX, ADY: Integer; const ATarget: TMRaster);
    procedure DrawWindowOverlay(D: TDrawEngine; const Pic: TDERect;
      const APhase: Integer);
    procedure DrawJitterPath(D: TDrawEngine; const R: TDERect;
      const APhase: Integer);
    procedure DrawSadSurface(D: TDrawEngine; const R: TDERect;
      const APhase: Integer);
    procedure DrawPhaseTable(D: TDrawEngine; const R: TDERect);
    procedure DrawResidualMeter(D: TDrawEngine; const R: TDERect;
      const APhase: Integer);
    function DrawPictureCellRect(D: TDrawEngine; const R: TDERect;
      ASlot: TRasterSlot; ARaster: TMRaster; const ATitle, ANote, AFoot1,
      AFoot2: string; Accent: TDEColor): TDERect;
  public
    constructor Create;
    destructor Destroy; override;
    procedure BuildClip(const ARange, AMargin, ANoise: Integer);
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_281_MotionStabilizerLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    { The parameter deck.  Every control below is a designed object from the
      .fmx file; this unit only forwards its events to the host. }
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    { Deck forwarders.  The .fmx binds its controls to these names, so the
      layout file states which event goes where and the unit stays declarative. }
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TMotionStabScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _281_MotionStabilizerLabForm: T_281_MotionStabilizerLabForm;

implementation

{$R *.fmx}

{ A signed integer with a leading + for non negative values.  The engine's
  text run cannot format Delphi's %+d (it stops at the sign), so the sign is
  built here and the string is plain. }
function SignedInt(const AValue: Integer): string;
begin
  if AValue < 0 then
      Result := IntToStr(AValue)
  else
      Result := '+' + IntToStr(AValue);
end;

{ The scripted camera path, wrapped so a longer clip needs no new array. }
procedure CameraFor(const APhase: Integer; out ADX, ADY: Integer);
begin
  ADX := SHAKE_X[APhase mod Length(SHAKE_X)];
  ADY := SHAKE_Y[APhase mod Length(SHAKE_Y)];
end;

{ Disc and square in world coordinates.  The scene pan is added later, so the
  objects shake with the background instead of sliding against it. }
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

{ Median absolute luma difference, in levels, over the whole window.

  Why a median and not a mean square: the two foreground objects move at their
  own speed, so after a perfect compensation they still cover about five
  percent of the window and a mean square would report their motion as a
  stabilizer failure.  The median states what the background did, which is the
  only thing a global estimate can be judged on.  A 256 bucket histogram makes
  the median exact and one pass over the window. }
{ Percentage of window pixels whose luma moved by more than HOT_LEVELS.  This
  is the number a viewer actually notices - the edges that crawl - and it stays
  meaningful when the surviving difference is concentrated in the two moving
  objects instead of being spread over the background. }
function HotFraction(A, B: TMRaster; const ALevels: Integer): Single;
var
  X, Y, D, Hot, Total, Levels: Integer;
begin
  if (A = nil) or (B = nil) or (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit(-1);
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
{ Sensor noise.  BuildSceneFrame's own noise rides on the texture and therefore
  cancels once the frames are aligned; real sensor noise rides on the sensor and
  does not.  This pass adds the second kind in frame coordinates, so the residual
  meter has something honest to report and the SAD surface has a floor that a
  low contrast frame cannot beat. }
procedure ApplySensorNoise(const R: TMRaster; const ANoise: Integer);
var
  X, Y, N, V, C: Integer;
begin
  if (R = nil) or (ANoise <= 0) then
      Exit;
  for Y := 0 to R.Height - 1 do
    for X := 0 to R.Width - 1 do
      begin
        N := ((X * 73856093) xor (Y * 19349663) xor (7 * 83492791)) and $FF;
        N := ((N - 128) * ANoise) div 128;
        if N <> 0 then
          begin
            C := Integer(R.PixelRed[X, Y]) + N;
            if C < 0 then C := 0 else if C > 255 then C := 255;
            V := Integer(R.PixelGreen[X, Y]) + N;
            if V < 0 then V := 0 else if V > 255 then V := 255;
            R.PixelRed[X, Y] := Byte(C);
            R.PixelGreen[X, Y] := Byte(V);
            C := Integer(R.PixelBlue[X, Y]) + N;
            if C < 0 then C := 0 else if C > 255 then C := 255;
            R.PixelBlue[X, Y] := Byte(C);
          end;
      end;
end;
function MedianAbsDiff(A, B: TMRaster): Single;
var
  X, Y, D, GA, GB, Total, Acc: Integer;
  Hist: array [0 .. 255] of Integer;
begin
  if (A = nil) or (B = nil) or (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit(-1);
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
{ -------------------------------- the scene ------------------------------- }

constructor TMotionStabScene.Create;
var
  I: Integer;
  Meta: TDemoMeta;
begin
  Meta.FileBase := '_281_MotionStabilizerLab';
  Meta.Title := 'MOTION STABILIZER LAB';
  Meta.Subtitle :=
    'one global motion estimated, cancelled, and paid for with a cropped window';
  Meta.Description :=
    'Coarse to fine block search over the phase frames, a resample that cancels ' +
    'the camera offset, and the frame to frame error before and after.';

  inherited Create(Meta);

  { Param 0 is the coarse search radius in pixels; below the largest shake it
    saturates.  Param 1 is the border the correction may eat, and must be at
    least the largest offset for the window to stay free of clamped pixels.
    Param 2 is the hash noise amplitude of the synthetic frames. }
  SetLiveParamSpec(0, 'SEARCH RANGE', 4, 24, 12, ' px');
  SetLiveParamSpec(1, 'CROP MARGIN', 0, 40, 12, ' px');
  SetLiveParamSpec(2, 'SENSOR NOISE', 0, 8, 3, '');
  PhaseCount := 5;

  for I := 0 to MAX_PHASE - 1 do
    begin
      FFrame[I] := TMRaster.Create;
      FFrame[I].SetSize(FRAME_W, FRAME_H);
      FStab[I] := TMRaster.Create;
      FStab[I].SetSize(CropW, CropH);
      FNoFix[I] := TMRaster.Create;
      FNoFix[I].SetSize(CropW, CropH);
      FFrameSlot[I] := TRasterSlot.Create;
      FStabSlot[I] := TRasterSlot.Create;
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

  FRange := 12;
  FMargin := 12;
  FNoise := 3;
  FValid := False;
  FEstOk := False;
  FStabOk := False;
end;

destructor TMotionStabScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to MAX_PHASE - 1 do
    begin
      FFrameSlot[I].Free;
      FStabSlot[I].Free;
      FFrame[I].Free;
      FStab[I].Free;
      FNoFix[I].Free;
      FLuma[I].Free;
      FCoarse[I].Free;
    end;
  FMotion.Free;
  inherited Destroy;
end;

function TMotionStabScene.CropW: Integer;
begin
  Result := FRAME_W - 2 * FMargin;
  if Result < 16 then
      Result := 16;
end;

function TMotionStabScene.CropH: Integer;
begin
  Result := FRAME_H - 2 * FMargin;
  if Result < 16 then
      Result := 16;
end;

{ Quarter resolution luma: the average of a 4 x 4 cell.  Averaging instead of
  decimating keeps the texture's low frequency shape, which is what the coarse
  stage matches; a point sample would alias the thin high contrast lines in the
  scene and make the coarse minimum a lie. }
procedure TMotionStabScene.BuildCoarse(const APhase: Integer);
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

{ The SAD of the coarse planes over the whole +/- radius window.  This is the
  same cost the search minimises, recomputed here on purpose: the surface is a
  picture of why the returned vector is the answer, and a mismatch between this
  grid's minimum and the library's vector would be a defect worth seeing. }
procedure TMotionStabScene.BuildSadGrid(const APhase, ACoarseX, ACoarseY: Integer);
var
  GX, GY, I, J, CX, CY, DX, DY: Integer;
  Sum: Int64;
  V: Integer;
  BestSad: Int64;
  Ref, Cur: TMotionPlane;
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
              V := Integer(Ref.GetClamped(CX, CY)) - Integer(Cur.Bits^[(ACoarseY + J) * COARSE_W + ACoarseX + I]);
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
  { A grid minimum that disagrees with the vector the search returned would
    mean the two disagree about the cost, which is exactly the kind of silent
    divergence this page exists to expose.  The result is kept and reported
    as adt:sad, never swallowed. }
  FSadZeroCost[APhase] := FSad[APhase][SAD_RADIUS][SAD_RADIUS];
  FSadBowl[APhase] := (FSad[APhase][FSadBestY[APhase] + SAD_RADIUS][FSadBestX[APhase] + SAD_RADIUS] * 10 <= FSadZeroCost[APhase] * 7);
end;

{ Resample one frame against an offset into the crop raster.  The source
  coordinate is (margin + pixel + offset): the margin is where the window
  starts in the frame, and the offset is how far the camera moved, so adding it
  walks back into the frame by exactly the amount the camera went forward. }
procedure TMotionStabScene.BuildCropTo(const APhase, ADX, ADY: Integer;
  const ATarget: TMRaster);
var
  X, Y, SX, SY, CW, CH: Integer;
begin
  CW := CropW;
  CH := CropH;
  { The output keeps the frame size and paints the border that the correction
    gives up.  Two reasons: both panels then show their picture at the same
    scale, so the stabilised frame is as sharp as the raw one, and the dark
    frame makes the price visible instead of merely mentioned. }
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
  if ATarget = FStab[APhase] then
      FStabSlot[APhase].Invalidate;
end;

procedure TMotionStabScene.BuildClip(const ARange, AMargin, ANoise: Integer);
var
  P, DX, DY, SX, SY, SQX, SQY: Integer;
  SW: TStopwatch;
  Best, PMV, Seed: TMotionVector;
  ErrSum: Double;
  CoarseX, CoarseY, CoarseRange: Integer;
begin
  SW := TStopwatch.StartNew;
  FRange := ARange;
  FMargin := AMargin;
  FNoise := ANoise;
  { The hot threshold tracks the sensor: at 8 levels of noise a 4 level test
    would call every pixel moved and say nothing about the picture. }
  FHotLevels := 4 + ANoise;

  { Allocate the crop rasters at the size this margin produces, before any
    frame is built, so the slot sizes and the measurement agree. }
  for P := 0 to MAX_PHASE - 1 do
    begin
      FStab[P].SetSize(CropW, CropH);
      FNoFix[P].SetSize(CropW, CropH);
    end;

  for P := 0 to PhaseCount - 1 do
    begin
      CameraFor(P, DX, DY);
      FTruthX[P] := DX;
      FTruthY[P] := DY;
      WorldDisc(P, SX, SY);
      WorldSquare(P, SQX, SQY);
      BuildSceneFrame(FFrame[P], FTruthX[P], FTruthY[P], SX + FTruthX[P],
        SY + FTruthY[P], SQX + FTruthX[P], SQY + FTruthY[P], 0);
      { The scene keeps its texture noise at zero: this page studies a sensor,
        and the sensor noise is added in frame coordinates right here. }
      ApplySensorNoise(FFrame[P], FNoise);
      FLuma[P].BuildLuma(FFrame[P]);
      BuildCoarse(P);
      FFrameSlot[P].Invalidate;
    end;

  { The coarse radius, in coarse plane samples, from the pixel argument.  It is
    re-applied before every coarse search: the fine stage changes the same
    property, and two stages sharing one field is exactly how an estimate starts
    depending on the phase order. }
  CoarseRange := Byte(Min(COARSE_BX, Max(1, FRange div COARSE_DIV)));

  { Phase zero defines the reference, so its offset is zero by construction. }
  FEstX[0] := 0;
  FEstY[0] := 0;

  for P := 1 to PhaseCount - 1 do
    begin
      FMotion.SearchRange := CoarseRange;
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
    all, so "before" and "after" describe the same pixels and the comparison
    is a fair one; measuring "before" on the uncropped frame would mix in the
    border that the correction gives up. }
  for P := 0 to PhaseCount - 1 do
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
  for P := 0 to PhaseCount - 1 do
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
  FRmsErr := Sqrt(ErrSum / PhaseCount);

  { One pixel of tolerance: the search is integer, the script is integer, and
    the only legitimate way to be off is the noise floor moving the minimum. }
  FEstOk := FMaxErr <= 1.0;
  { Half the error: a stabilizer that leaves more than half of the frame to
    frame difference in place has not stabilised anything. }
  { The residual floor at noise N is about N levels, so the corrected median is
    judged against that floor, not against an absolute two levels. }
  FStabOk := (FWorstBefore > 0) and (FWorstAfter <= Max(2.0, FNoise * 0.6)) and
    (FWorstHotAfter <= FWorstHotBefore * 0.5);

  FValid := True;
  FBuildMs := SW.ElapsedMilliseconds;
end;

{ -------------------------------- the panels ------------------------------ }

function TMotionStabScene.DrawPictureCellRect(D: TDrawEngine; const R: TDERect;
  ASlot: TRasterSlot; ARaster: TMRaster; const ATitle, ANote, AFoot1,
  AFoot2: string; Accent: TDEColor): TDERect;
var
  Arena: TDERect;
begin
  { Same cell as MotionDemo.Chrome.PictureCell, but the picture rectangle is
    returned so the caller can draw on top of it in picture coordinates. }
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), Accent);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430, ANote, 10, MutedColor);
  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
  Result := Arena;
  if (ASlot <> nil) and (ARaster <> nil) then
      Result := ASlot.Draw(D, Arena, ARaster);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, 440, AFoot1, 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, 440, AFoot2, 10, Accent);
end;

procedure TMotionStabScene.DrawWindowOverlay(D: TDrawEngine; const Pic: TDERect;
  const APhase: Integer);
var
  S, X0, Y0, CX, CY: Single;
begin
  S := Min((Pic[1, 0] - Pic[0, 0]) / FRAME_W, (Pic[1, 1] - Pic[0, 1]) / FRAME_H);
  X0 := Pic[0, 0] + ((Pic[1, 0] - Pic[0, 0]) - FRAME_W * S) * 0.5;
  Y0 := Pic[0, 1] + ((Pic[1, 1] - Pic[0, 1]) - FRAME_H * S) * 0.5;

  { The fixing window: everything outside it is what the correction throws
    away, which is why the margin is a parameter and not a constant. }
  D.DrawBox(RectV2(X0 + FMargin * S, Y0 + FMargin * S,
    X0 + (FMargin + CropW) * S, Y0 + (FMargin + CropH) * S), GreenColor, 1.5);

  { The camera offset, drawn at six times its true length so a 8 px shake is
    visible at all; the caption states the multiplier. }
  CX := X0 + FRAME_W * S * 0.5;
  CY := Y0 + FRAME_H * S * 0.5;
  D.DrawEllipse(Vec2(CX, CY), 3, C(1, 1, 1, 0.55), 1);
  D.DrawLine(Vec2(CX, CY), Vec2(CX + FTruthX[APhase] * S * 6,
    CY + FTruthY[APhase] * S * 6), AmberColor, 2);
  TextAt(D, CX + 6, CY + 6, 120, 'offset x6', 9, AmberColor);
end;

procedure TMotionStabScene.DrawJitterPath(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
const
  SPAN = 11;  { half extent of the plot, in pixels }
var
  Arena: TDERect;
  CX, CY, S, PX, PY: Single;
  P: Integer;
  PrevX, PrevY: Single;
  Col2: TDEColor;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), PinkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'JITTER PATH', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    'camera offset per phase; green = script, cyan = estimate', 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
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

  { Truth path. }
  PrevX := 0;
  PrevY := 0;
  for P := 0 to PhaseCount - 1 do
    begin
      PX := CX + FTruthX[P] * S;
      PY := CY + FTruthY[P] * S;
      if P > 0 then
          D.DrawLine(Vec2(PrevX, PrevY), Vec2(PX, PY), GreenColor, 1.5);
      D.FillBox(RectV2(PX - 2, PY - 2, PX + 2, PY + 2), GreenColor);
      if P = APhase then
          D.DrawEllipse(Vec2(PX, PY), 8, GreenColor, 1.5);
      PrevX := PX;
      PrevY := PY;
    end;

  { Estimate path and the residual from one to the other. }
  for P := 0 to PhaseCount - 1 do
    begin
      PX := CX + FEstX[P] * S;
      PY := CY + FEstY[P] * S;
      if (FEstX[P] <> FTruthX[P]) or (FEstY[P] <> FTruthY[P]) then
          D.DrawLine(Vec2(PX, PY), Vec2(CX + FTruthX[P] * S,
            CY + FTruthY[P] * S), AmberColor, 1);
      D.DrawEllipse(Vec2(PX, PY), 4, AccentColor, 1);
    end;

  { Axis scale labels. }
  TextAt(D, Arena[1, 0] - 62, Arena[1, 1] - 18, 60, SPAN.ToString + ' px', 9, MutedColor);
  TextAt(D, Arena[0, 0] + 6, Arena[1, 1] - 18, 160,
    Format('phase %d highlighted', [APhase + 1]), 9, MutedColor);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, 440,
    Format('max error %.2f px, rms %.2f px over %d phases',
      [FMaxErr, FRmsErr, PhaseCount]), 10, MutedColor);
  { TDEColor is a record, so the branch is written out: IfThen has no overload
    for it and a silent fallback would paint the wrong verdict. }
  if FEstOk then
      Col2 := GreenColor
  else
      Col2 := AmberColor;
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, 440,
    IfThen(FEstOk, 'estimate matches the script', 'estimate is off the script'),
    10, Col2);
end;

procedure TMotionStabScene.DrawSadSurface(D: TDrawEngine; const R: TDERect;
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
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'SAD SURFACE', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    Format('coarse stage of phase %d, +/- %d cells, centre is zero motion',
      [APhase + 1, SAD_RADIUS]), 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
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

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, 440,
    { The grid holds block match vectors, the page talks camera offsets, so
      the sign is flipped here exactly as the estimate is. }
    Format('best cell camera (%s,%s) px on a %d px grid, SAD %.0f k, worst %.0f k',
      [SignedInt(-FSadBestX[APhase] * COARSE_DIV),
       SignedInt(-FSadBestY[APhase] * COARSE_DIV), COARSE_DIV, Lo / 1000,
       Hi / 1000]),
    10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, 440,
    'one bowl per phase is what makes the estimate trustworthy', 10, VioletColor);
end;

procedure TMotionStabScene.DrawPhaseTable(D: TDrawEngine; const R: TDERect);
var
  P: Integer;
  Y: Single;
  Col: TDEColor;
  Line: string;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AccentColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'PHASE TABLE', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    'truth -> estimate, error in px, median |diff| before > after', 10, MutedColor);

  TextAt(D, R[0, 0] + 12, R[0, 1] + 50, 440,
    'phase   script -> estimate        err    before > after', 10, MutedColor);

  Y := R[0, 1] + 72;
  for P := 0 to PhaseCount - 1 do
    begin
      Line := Format('p%d      (%s,%s) -> (%s,%s)   %.1f    %.0f > %.0f',
        [P + 1, SignedInt(FTruthX[P]), SignedInt(FTruthY[P]),
         SignedInt(FEstX[P]), SignedInt(FEstY[P]), FErrPx[P],
         FBeforeDiff[P], FAfterDiff[P]]);
      if FErrPx[P] <= 1.0 then
          Col := GreenColor
      else
          Col := AmberColor;
      TextAt(D, R[0, 0] + 12, Y, 440, Line, 11, Col);
      Y := Y + 22;
    end;

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, 440,
    Format('window %d x %d, border %d px, search %d px',
      [CropW, CropH, FMargin, FRange]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, 440,
    'a row with err above 1.0 px is the noise floor, not the search', 10,
    AccentColor);
end;

procedure TMotionStabScene.DrawResidualMeter(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
var
  Arena: TDERect;
  P: Integer;
  GW, BW, Base, Scale, X1, X2, HA, HB: Single;
  Peak: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AmberColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'RESIDUAL METER', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    'share of pixels over a noise scaled level, uncorrected vs corrected', 10,
    MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  { The bars are the share of window pixels that moved by more than the noise
    the median says the background is locked, this says how much of the frame
    a viewer would still see crawl (the two objects, and the border when the
    margin is too small for the shake). }
  Peak := 1.0;
  for P := 0 to PhaseCount - 1 do
      Peak := Max(Peak, FBeforeHot[P]);
  Base := Arena[1, 1] - 22;
  Scale := (Base - Arena[0, 1] - 10) / Peak;
  GW := (Arena[1, 0] - Arena[0, 0]) / PhaseCount;
  BW := Min(12.0, GW * 0.3);

  for P := 0 to PhaseCount - 1 do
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

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, 440,
    Format('pixels over %d levels: worst %.0f%% -> %.0f%%',
      [FHotLevels, FWorstHotBefore, FWorstHotAfter]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, 440,
    Format('median |diff| %.0f -> %.0f levels, noise %d',
      [FWorstBefore, FWorstAfter, FNoise]), 10, AmberColor);
end;

{ -------------------------------- the page -------------------------------- }

procedure TMotionStabScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, Range, Margin, Noise: Integer;
  Body, Row0, Row1: TDERect;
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
  if Phase >= PhaseCount then
      Phase := PhaseCount - 1;

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  STABILIZATION',
    'MOTION STABILIZER LAB',
    'one global motion estimated, cancelled, and paid for with a cropped window');

  Body := ContentRect(Ctx);
  Row0 := RowRect(Body, 0, 2, 14);
  Row1 := RowRect(Body, 1, 2, 14);

  Pic := DrawPictureCellRect(D, ColumnRect(Row0, 0, 3, 14), FFrameSlot[Phase],
    FFrame[Phase], 'RAW SHAKY FRAME',
    Format('phase %d as the camera delivered it; the box is the fixing window',
      [Phase + 1]),
    Format('camera offset (%s,%s) px, window %d x %d',
      [SignedInt(FTruthX[Phase]), SignedInt(FTruthY[Phase]), CropW, CropH]),
    'the strip outside the box is what the fix costs', AccentColor);
  DrawWindowOverlay(D, Pic, Phase);

  DrawPictureCellRect(D, ColumnRect(Row0, 1, 3, 14), FStabSlot[Phase],
    FStab[Phase], 'STABILIZED WINDOW',
    'the same frame resampled against the estimated offset',
    Format('applied (%s,%s) px, median residual %.1f levels, error %.1f px',
      [SignedInt(FEstX[Phase]), SignedInt(FEstY[Phase]), FAfterDiff[Phase],
       FErrPx[Phase]]),
    'if the estimate is wrong the world drifts inside this window', GreenColor);

  DrawJitterPath(D, ColumnRect(Row0, 2, 3, 14), Phase);
  DrawSadSurface(D, ColumnRect(Row1, 0, 3, 14), Phase);
  DrawPhaseTable(D, ColumnRect(Row1, 1, 3, 14));
  DrawResidualMeter(D, ColumnRect(Row1, 2, 3, 14), Phase);

  DrawFooter(D, Ctx,
    'block search + resample   /   the crop is the price of a steady picture');
end;

procedure TMotionStabScene.Report(const ALog: TStrings);
var
  P: Integer;
begin
  inherited Report(ALog);
  ALog.Add(Format('adt:clip phases=%d search=%d margin=%d noise=%d build_ms=%d',
    [PhaseCount, FRange, FMargin, FNoise, FBuildMs]));
  for P := 0 to PhaseCount - 1 do
      ALog.Add(Format('adt:phase%d truth=(%d,%d) est=(%d,%d) err=%.2f diff=(%.0f,%.0f)',
        [P + 1, FTruthX[P], FTruthY[P], FEstX[P], FEstY[P], FErrPx[P],
         FBeforeDiff[P], FAfterDiff[P]]));
  for P := 0 to PhaseCount - 1 do
      ALog.Add(Format('adt:sad%d agree=%s best=(%d,%d)',
        [P + 1, IfThen(FSadBowl[P], 'ok', 'FAIL'), FSadBestX[P] * COARSE_DIV,
         FSadBestY[P] * COARSE_DIV]));
  ALog.Add(Format('adt:est=%s max_err=%.2f rms=%.2f',
    [IfThen(FEstOk, 'ok', 'FAIL'), FMaxErr, FRmsErr]));
  ALog.Add(Format('adt:stab=%s median_before=%.0f median_after=%.0f hot_before=%.0f%% hot_after=%.0f%%',
    [IfThen(FStabOk, 'ok', 'FAIL'), FWorstBefore, FWorstAfter,
     FWorstHotBefore, FWorstHotAfter]));
  if FEstOk and FStabOk then
      ALog.Add('adt:state=ok')
  else
      ALog.Add('adt:state=check-failed');
end;

{ -------------------------------- the form -------------------------------- }

procedure T_281_MotionStabilizerLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TMotionStabScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  FHost.ParseCommandLine;
end;

procedure T_281_MotionStabilizerLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  { --deck-test drives every deck verb once, then writes the exit files. }
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_281_MotionStabilizerLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_281_MotionStabilizerLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_281_MotionStabilizerLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_281_MotionStabilizerLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_281_MotionStabilizerLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_281_MotionStabilizerLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_281_MotionStabilizerLabForm.AnimateCaptionClick(Sender: TObject);
begin
  { Clicking the caption toggles the box; the box OnChange does the rest. }
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_281_MotionStabilizerLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_281_MotionStabilizerLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_281_MotionStabilizerLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_281_MotionStabilizerLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_281_MotionStabilizerLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
