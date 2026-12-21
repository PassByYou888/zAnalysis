unit _277_MotionBlockLabScene;

{
  Render_Demo 277 - Motion Block Mask Lab: the scene.

  Ported from S:\Render_Demo\_277_MotionBlockLab\_277_MotionBlockLabFrm.pas
  (TMotionBlockScene).

  Two ways of saying "something changed", on the same 320 x 240 footage:

    1. block grid  - TMotion.BuildBlockRaster averages luma per 16 px block,
                     ComputeMotionDiff compares two grids and returns one
                     boolean per block.  Done twice: BG vs A answers "where is
                     an object", A vs B answers "what moved".
    2. pixel chain - the max channel distance against the background model is
                     binarized, closed, opened and segmented into pools, so the
                     moving disc can be compared with Pi * 26^2.

  The mask is built against a background *model* (the same texture with both
  objects parked outside the frame), not against the next frame: differencing
  two frames returns the edges of a moving object - two crescents for a disc -
  and their areas cannot be checked against anything.

  Everything is cached on phase / threshold / min-area and only re-blitted
  between rebuilds.

  Live: MASK THRESHOLD, MIN SEGMENT.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.MemoryRaster.Motion, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoMotionBlock = class(TDemoScene)
  private
    FMotion: TMotion;
    FFrameA, FFrameB, FFrameBG: TMRaster;
    FGrayA, FGrayB, FGrayBG: TMRaster;
    FDiff, FBlockGrid, FBlockView, FSegView: TMRaster;
    FBuffA, FBuffB, FBuffBG: TMorphomatics;
    FBlockObjects, FBlockMotion: TMorphologyBinaryzation;
    FDiffPlane: TMorphomatics;
    FMaskRaw, FMaskClosed, FMaskClean, FKernel, FPoolMask: TMorphologyBinaryzation;
    FSeg: TMorphologySegmentation;
    FCachePhase, FCacheMinArea: Integer;
    FCacheThreshold: Single;
    FCacheValid: Boolean;
    FObjectBlocks, FMotionBlocks, FBlockTotal: Integer;
    FMaskRawPx, FMaskClosedPx, FMaskCleanPx: Integer;
    FSegCount, FSegLargest, FSegTotalArea, FSegBounds, FSegLibrarySum: Integer;
    FDiscAreaExpected: Integer;
    FDiscAreaOk: Boolean;
    FBuildMs: Double;
    FAnalysisError: string;
    procedure BuildAnalysis(const APhase: Integer; const AThreshold: Single;
      const AMinArea: Integer);
    procedure DrawCell(D: TDrawEngine; const R: TDERect; APic: TMRaster;
      const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMotionBlockScene: TDemoScene;

implementation

const
  FRAME_W = 320;
  FRAME_H = 240;
  BLOCK_SIZE = 16;
  PHASE_COUNT = 5;

function FramePhase(const Ctx: TDemoContext): Integer;
begin
  Result := Trunc(Ctx.Time / PHASE_PERIOD) mod PHASE_COUNT;
end;

{ Palette for connected pools.  Built through RColor rather than packed
  $AARRGGBB literals: the packed form depends on the host byte order and on how
  TRColor is declared, the function does not. }
function SegColor(AIndex: Integer): TRColor;
begin
  case AIndex mod 8 of
    0: Result := RColor($33, $CC, $FF, 255);
    1: Result := RColor($FF, $9F, $33, 255);
    2: Result := RColor($66, $E2, $8F, 255);
    3: Result := RColor($FF, $6E, $9A, 255);
    4: Result := RColor($B0, $8C, $FF, 255);
    5: Result := RColor($4F, $D2, $E6, 255);
    6: Result := RColor($F2, $E2, $4B, 255);
    else Result := RColor($DD, $DD, $DD, 255);
  end;
end;

{ Positive remainder.  Pascal's mod keeps the sign of the dividend, so a texture
  sampled at negative sx would otherwise produce negative indices. }
function PosMod(const AValue, APeriod: Integer): Integer;
begin
  Result := ((AValue mod APeriod) + APeriod) mod APeriod;
end;

function HashNoise(X, Y, Seed: Integer): Integer;
begin
  Result := ((X * 73856093) xor (Y * 19349663) xor (Seed * 83492791)) and $FF;
end;

procedure SceneParams(const APhase: Integer; out PanX, PanY, DiscX, DiscY,
  SquareX, SquareY: Integer);
begin
  { Background pans 3 px per phase on both axes, the disc travels 7 px, the
    square 5 px: three distinct velocities, which is the smallest arrangement
    where a block grid has to choose between layers. }
  PanX := APhase * 3;
  PanY := APhase * 2;
  DiscX := 70 + APhase * 7;
  DiscY := 96 + APhase * 4;
  SquareX := 210 - APhase * 5;
  SquareY := 170 + APhase * 3;
end;

procedure BuildSceneFrame(Out_: TMRaster; APanX, APanY, ADiscX, ADiscY,
  ASquareX, ASquareY: Integer; ANoise: Integer);
const
  DISC_R = 26;
  DISC_R2 = DISC_R * DISC_R;
  SQ_HALF = 16;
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
        { Texture space: subtracting the pan makes the background a pure
          translation of the same pattern, which is the ground truth every
          estimator in the series is measured against. }
        sx := x - APanX;
        sy := y - APanY;

        { Low frequency field, deliberately free of high frequency detail: the
          gradient is about one level per pixel, so a 3 px pan costs about four
          levels while a moving object edge costs over one hundred.  An 8 px
          checker (the first version) changed at every pixel and no threshold
          could separate motion from texture. }
        v := 88 + Round(14 * Sin(sx * 0.0785)) + Round(12 * Sin(sy * 0.1047)) +
          Round(8 * Sin((sx + sy * 2) * 0.0455));

        { Sparse thin structure: three high contrast lines in texture space.
          They are the only background that survives a pan as a residual band,
          and the opening kernel is what removes those bands. }
        tx := PosMod(sx, 80);
        if tx <= 1 then
            v := v + 62;
        ty := PosMod(sy, 80);
        if ty <= 1 then
            v := v + 44;
        du := PosMod(sx + sy, 120);
        if du <= 1 then
            v := v + 50;

        { Foreground layers live in absolute coordinates: they move at their own
          speed, not with the panned texture. }
        d2 := Sqr(x - ADiscX) + Sqr(y - ADiscY);
        InDisc := d2 < DISC_R2;
        InSquare := (Abs(x - ASquareX) <= SQ_HALF) and (Abs(y - ASquareY) <= SQ_HALF);

        if InDisc then
          begin
            shade := 232 - (90 * d2) div DISC_R2;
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
            { Normalised by 128, not by an arbitrary constant: the amplitude
              argument is in levels, so ANoise = 3 really means +-3 levels. }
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

procedure BuildGrayTo(Src, Dst: TMRaster);
var
  x, y, g: Integer;
begin
  if (Src = nil) or (Dst = nil) then
      Exit;
  Dst.SetSize(Src.Width, Src.Height);
  Dst.ReadyBits;
  for y := 0 to Src.Height - 1 do
    for x := 0 to Src.Width - 1 do
      begin
        { RColor2Gray is the library luma, so this plane agrees with the plane
          the motion estimator builds internally. }
        g := RColor2Gray(Src[x, y]);
        Dst[x, y] := RColor(g, g, g, 255);
      end;
end;

constructor TDemoMotionBlock.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '53_motion_block_lab';
  Meta.Title := 'Motion Block Mask Lab';
  Meta.Subtitle := 'block grid change detection, then a pixel morphology chain on the same footage';
  Meta.Description := 'TMotion.BuildBlockRaster + ComputeMotionDiff against a binarized residual plane cleaned by closing and opening and segmented into pools.';
  inherited Create(Meta);

  { Param 0 is the binarization threshold in the 0..1 value domain of
    TMorphomatics, so 0.060 means "15 levels".  The scene gradient costs about
    four levels across a three pixel pan while an object edge costs over one
    hundred, so 15 sits comfortably between them.  Param 1 is the smallest pool
    the segmentation keeps, in pixels. }
  SetLiveParamSpec(0, 'MASK THRESHOLD', 0.004, 0.20, 0.060, '');
  SetLiveParamSpec(1, 'MIN SEGMENT', 0.0, 400.0, 40.0, ' px');

  FMotion := TMotion.Create;
  FMotion.Reset(FRAME_W, FRAME_H, BLOCK_SIZE);

  FFrameA := TMRaster.Create;
  FFrameA.SetSize(FRAME_W, FRAME_H);
  FFrameB := TMRaster.Create;
  FFrameB.SetSize(FRAME_W, FRAME_H);
  FFrameBG := TMRaster.Create;
  FFrameBG.SetSize(FRAME_W, FRAME_H);
  FGrayA := TMRaster.Create;
  FGrayA.SetSize(FRAME_W, FRAME_H);
  FGrayB := TMRaster.Create;
  FGrayB.SetSize(FRAME_W, FRAME_H);
  FGrayBG := TMRaster.Create;
  FGrayBG.SetSize(FRAME_W, FRAME_H);
  FDiff := TMRaster.Create;
  FDiff.SetSize(FRAME_W, FRAME_H);
  FBlockGrid := TMRaster.Create;
  FBlockGrid.SetSize(FRAME_W, FRAME_H);
  FBlockView := TMRaster.Create;
  FBlockView.SetSize(FRAME_W, FRAME_H);
  FSegView := TMRaster.Create;
  FSegView.SetSize(FRAME_W, FRAME_H);

  FBuffA := TMorphomatics.Create;
  FBuffB := TMorphomatics.Create;
  FBuffBG := TMorphomatics.Create;
  FDiffPlane := TMorphomatics.Create;
  FDiffPlane.SetSize(FRAME_W, FRAME_H, 0);

  FBlockObjects := TMorphologyBinaryzation.Create;
  FBlockMotion := TMorphologyBinaryzation.Create;
  FMaskRaw := TMorphologyBinaryzation.Create;
  FMaskClosed := TMorphologyBinaryzation.Create;
  FMaskClean := TMorphologyBinaryzation.Create;
  FKernel := TMorphologyBinaryzation.Create;
  FPoolMask := TMorphologyBinaryzation.Create;
  FPoolMask.SetSize(FRAME_W, FRAME_H, False);

  FCacheValid := False;
end;

destructor TDemoMotionBlock.Destroy;
begin
  FreeAndNil(FSeg);
  FreeAndNil(FPoolMask);
  FreeAndNil(FKernel);
  FreeAndNil(FMaskClean);
  FreeAndNil(FMaskClosed);
  FreeAndNil(FMaskRaw);
  FreeAndNil(FBlockMotion);
  FreeAndNil(FBlockObjects);
  FreeAndNil(FDiffPlane);
  FreeAndNil(FBuffBG);
  FreeAndNil(FBuffA);
  FreeAndNil(FBuffB);
  FreeAndNil(FSegView);
  FreeAndNil(FBlockView);
  FreeAndNil(FBlockGrid);
  FreeAndNil(FDiff);
  FreeAndNil(FGrayBG);
  FreeAndNil(FGrayB);
  FreeAndNil(FGrayA);
  FreeAndNil(FFrameBG);
  FreeAndNil(FFrameB);
  FreeAndNil(FFrameA);
  FreeAndNil(FMotion);
  inherited Destroy;
end;

procedure TDemoMotionBlock.BuildAnalysis(const APhase: Integer;
  const AThreshold: Single; const AMinArea: Integer);
var
  I, x, y, px, py, dx, dy, sx, sy, d, v, area, maxArea: Integer;
  TmpMask: TMorphologyBinaryzation;
  BR: TRectV2;
  Watch: Double;
begin
  Watch := PerfMs;
  FAnalysisError := '';

  { Three frames per phase from the same deterministic builder:

      A   phase N
      B   phase N + 1
      BG  the same texture with both objects placed outside the frame

    BG is the background *model*, not a cheat: it is what a background
    subtractor converges to, and because the noise term is keyed on texture
    coordinates the noise of BG and A is identical and cancels exactly, so the
    residual holds the objects and nothing else. }
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameA, px, py, dx, dy, sx, sy, 3);
  SceneParams(APhase + 1, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameB, px, py, dx, dy, sx, sy, 3);
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameBG, px, py, -120, -120, 420, 120, 3);

  BuildGrayTo(FFrameA, FGrayA);
  BuildGrayTo(FFrameB, FGrayB);
  BuildGrayTo(FFrameBG, FGrayBG);

  { ---- block path ---- }
  FMotion.Reset(FRAME_W, FRAME_H, BLOCK_SIZE);
  FMotion.BuildBlockRaster(FGrayA, FBuffA);
  FMotion.BuildBlockRaster(FGrayB, FBuffB);
  FMotion.BuildBlockRaster(FGrayBG, FBuffBG);
  FBlockTotal := FBuffA.Width * FBuffA.Height;

  { Eight levels of mean luma is the smallest jump this scene makes visible; the
    convolution argument is the kernel *diameter* in blocks, so 3 grows the mask
    by one block in every direction.  Two masks, one operator, two questions:
    objects (BG vs A) and motion (A vs B). }
  FMotion.ComputeMotionDiff(FBuffBG, FBuffA, 3, 8, FBlockObjects);
  FObjectBlocks := FBlockObjects.ValueSum(True);
  FMotion.ComputeMotionDiff(FBuffA, FBuffB, 3, 8, FBlockMotion);
  FMotionBlocks := FBlockMotion.ValueSum(True);

  FBlockGrid.SetSize(FRAME_W, FRAME_H);
  FMotion.ExtractBlock(FBuffA, FBlockGrid);
  FMotion.ExtractMotionDiff(FBlockObjects, RColor(255, 86, 64, 255), FBlockGrid);

  { ---- block grid over the picture ---- }
  FBlockView.SetSize(FRAME_W, FRAME_H);
  FBlockView.ReadyBits;
  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
        FBlockView[x, y] := FFrameA[x, y];
  for x := 0 to FRAME_W div BLOCK_SIZE do
      FBlockView.FillRect(x * BLOCK_SIZE, 0, x * BLOCK_SIZE + 1, FRAME_H,
        RColor(40, 60, 80, 255));
  for y := 0 to FRAME_H div BLOCK_SIZE do
      FBlockView.FillRect(0, y * BLOCK_SIZE, FRAME_W, y * BLOCK_SIZE + 1,
        RColor(40, 60, 80, 255));
  FMotion.ExtractMotionDiff(FBlockMotion, RColor(255, 86, 64, 255), FBlockView);

  { ---- pixel path: residual plane and the preview ---- }
  FDiffPlane.SetSize(FRAME_W, FRAME_H, 0);
  FDiff.SetSize(FRAME_W, FRAME_H);
  FDiff.ReadyBits;
  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
      begin
        { One measurement feeds both the mask and the preview, so what the reader
          sees is exactly what is thresholded.  Gain 2 only lifts the object
          interiors away from black. }
        d := RColorDistanceMax(FFrameA[x, y], FFrameBG[x, y]);
        FDiffPlane[x, y] := d / 255.0;
        v := d * 2;
        if v > 255 then
            v := 255;
        FDiff[x, y] := RColor(v, v, v, 255);
      end;

  TmpMask := FDiffPlane.Binarization(AThreshold);
  try
    if TmpMask = nil then
        FAnalysisError := 'Binarization returned nil'
    else
        FMaskRaw.Assign(TmpMask);
  finally
    FreeAndNil(TmpMask);
  end;
  FMaskRawPx := FMaskRaw.ValueSum(True);

  { Closing fills the pinholes the disc highlight leaves, the opening drops
    anything thinner than the kernel.  Both kernels are odd, so the library's
    even-kernel asymmetry rule cannot bite. }
  FKernel.SetConvolutionSize(5, 5, True);
  FMaskRaw.Closing(FKernel, FMaskClosed);
  FMaskClosedPx := FMaskClosed.ValueSum(True);
  FMaskClosed.Opening(FKernel, FMaskClean);
  FMaskCleanPx := FMaskClean.ValueSum(True);

  { ---- segmentation ---- }
  FreeAndNil(FSeg);
  FSeg := FMaskClean.BuildMorphologySegmentation;
  FSeg.RemoveNoise(AMinArea);

  FSegCount := FSeg.Count;
  FSegTotalArea := 0;
  FSegLibrarySum := 0;
  maxArea := 0;
  FSegBounds := 0;
  for I := 0 to FSegCount - 1 do
    begin
      { Exact pixel count of a pool: FillToBinaryzation rasterizes the pool's
        runs and ValueSum counts them.  pool.PixelSum is NOT used as the area -
        it sums (R - L) per run, which undercounts a run by one and overcounts
        once a pool holds several linked runs.  The library metric is still
        logged so the difference stays visible. }
      FPoolMask.SetSize(FRAME_W, FRAME_H, False);
      FSeg.Items[I].FillToBinaryzation(FPoolMask);
      area := FPoolMask.ValueSum(True);
      Inc(FSegTotalArea, area);
      Inc(FSegLibrarySum, FSeg.Items[I].PixelSum);
      if area > maxArea then
        begin
          maxArea := area;
          FSegBounds := FSeg.Items[I].Area;
        end;
    end;
  FSegLargest := maxArea;

  { Analytic check: the disc is drawn by "d2 < 26 * 26", so its area is very
    close to Pi * 26^2 = 2124 and the square is 33 x 33 = 1089.  The largest
    pool must be the disc, so a five percent band around 2124 checks the whole
    chain (scene, threshold, kernels, segmentation) against ground truth
    instead of describing it. }
  FDiscAreaExpected := Round(Pi * 26 * 26);
  FDiscAreaOk := (FSegLargest > 0) and
    (Abs(FSegLargest - FDiscAreaExpected) <= FDiscAreaExpected div 20);

  { ---- pool view ---- }
  FSegView.SetSize(FRAME_W, FRAME_H);
  FSegView.ReadyBits;
  FSegView.FillRect(0, 0, FRAME_W, FRAME_H, RColor(8, 12, 18, 255));
  for I := 0 to FSegCount - 1 do
      FSeg.Items[I].DrawTo(FSegView, SegColor(I));
  if FSegCount > 0 then
    begin
      BR := FSeg.Items[0].BoundsRectV2;
      { Bound box of the largest pool: four one pixel edges drawn by hand, so
        this unit needs no raster box primitive it has not verified. }
      FSegView.FillRect(Round(BR[0, 0]), Round(BR[0, 1]), Round(BR[1, 0]),
        Round(BR[0, 1]) + 1, RColor(255, 255, 255, 255));
      FSegView.FillRect(Round(BR[0, 0]), Round(BR[1, 1]) - 1, Round(BR[1, 0]),
        Round(BR[1, 1]), RColor(255, 255, 255, 255));
      FSegView.FillRect(Round(BR[0, 0]), Round(BR[0, 1]), Round(BR[0, 0]) + 1,
        Round(BR[1, 1]), RColor(255, 255, 255, 255));
      FSegView.FillRect(Round(BR[1, 0]) - 1, Round(BR[0, 1]), Round(BR[1, 0]),
        Round(BR[1, 1]), RColor(255, 255, 255, 255));
    end;

  FCachePhase := APhase;
  FCacheThreshold := AThreshold;
  FCacheMinArea := AMinArea;
  FCacheValid := True;
  FBuildMs := PerfMs - Watch;
end;


procedure TDemoMotionBlock.DrawCell(D: TDrawEngine; const R: TDERect;
  APic: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor);
var
  Arena, PicSrc, PicDst: TDERect;
  M, X0, Y0, W: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);

  { The accent bar is what makes a page of six similar frames readable at a
    glance: each column keeps one colour for its whole vertical run. }
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), Accent);
  W := R[1, 0] - R[0, 0] - 24;

  { DrawText never clips, so every caption here is deliberately kept short
    enough to end well inside the cell border (verified by scanning the shot:
    the longest line stops 65 px before the frame). }
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, W, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, W, ANote, 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  { Four by three source, kept square: the block grid must not be stretched or
    the 16 px cells stop being recognisable. }
  M := Min(Arena[1, 0] - Arena[0, 0] - 16, (Arena[1, 1] - Arena[0, 1] - 12) * 4 / 3);
  X0 := (Arena[0, 0] + Arena[1, 0]) * 0.5 - M * 0.5;
  Y0 := (Arena[0, 1] + Arena[1, 1]) * 0.5 - (M * 0.75) * 0.5;
  PicSrc := RectV2(0, 0, FRAME_W, FRAME_H);
  PicDst := RectV2(X0, Y0, X0 + M, Y0 + M * 0.75);
  if APic <> nil then
      D.DrawPicture(APic, PicSrc, PicDst, 1.0);
  D.DrawBox(PicDst, C(0.28, 0.40, 0.54, 0.9), 1);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, W, AFoot1, 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, W, AFoot2, 10, Accent);
end;

procedure TDemoMotionBlock.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, Col, Row: Integer;
  Threshold: Single;
  MinArea: Integer;
  Body, CellR: TDERect;
  ColW, RowH, Gap, X, Y: Single;
begin
  Threshold := Ctx.LiveParam[0];
  MinArea := Round(Ctx.LiveParam[1]);
  Phase := FramePhase(Ctx);
  if (not FCacheValid) or (Phase <> FCachePhase) or
    (Abs(Threshold - FCacheThreshold) > 1E-4) or (MinArea <> FCacheMinArea) then
      BuildAnalysis(Phase, Threshold, MinArea);

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  MORPHOLOGY', 'Motion Block Mask Lab',
    'background model change detection in blocks, then a pixel level morphology chain');

  { The source used a fixed 1600 page; derive the grid so a 1280 window gets the
    same six cells without clipping the 320 x 240 pictures. }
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
        case Col * 2 + Row of
          0:
            DrawCell(D, CellR, FFrameA, 'SOURCE FRAME A',
              'phase ' + IntToStr(Phase) + '   the frame being inspected',
              '320 x 240 frame, disc r=26, 33 x 33 square',
              'background model: same texture, no objects', AccentColor);
          1:
            DrawCell(D, CellR, FFrameB, 'SOURCE FRAME B',
              'phase ' + IntToStr(Phase + 1) + '   the next frame',
              'camera (3,2)   disc (+7,+4)   square (-5,+3)',
              'only the motion mask uses frame B', AmberColor);
          2:
            DrawCell(D, CellR, FBlockGrid, 'OBJECT BLOCKS  BG vs A',
              'mean luma per block; object blocks in red',
              Format('%d of %d blocks, dilated by a 3 x 3 kernel',
              [FObjectBlocks, FBlockTotal]),
              'one bit per 16 x 16 cell: coarsest truth', GreenColor);
          3:
            DrawCell(D, CellR, FBlockView, 'MOTION BLOCKS  A vs B',
              'same operator, A vs B, drawn over A',
              Format('%d of %d blocks moved, grid every 16 px',
              [FMotionBlocks, FBlockTotal]),
              'a 26 px disc spans blocks: surrounded', GreenColor);
          4:
            DrawCell(D, CellR, FDiff, 'PIXEL RESIDUAL x2',
              'max channel distance to the background',
              Format('threshold %.3f  =  %.1f levels',
              [Threshold, Threshold * 255]),
              'noise cancels exactly, so objects survive', PinkColor);
          else
            DrawCell(D, CellR, FSegView, 'CLEANED MASK + POOLS',
              Format('raw %d > closed %d > open %d px',
              [FMaskRawPx, FMaskClosedPx, FMaskCleanPx]),
              Format('%d pools, largest %d px, bounds %d px',
              [FSegCount, FSegLargest, FSegBounds]),
              Format('disc expects %d px, %.1f ms',
              [FDiscAreaExpected, FBuildMs]), VioletColor);
        end;
      end;

  DrawFooter(D, Ctx,
    'blocks = ComputeMotionDiff(BG, A)   /   pools = Binarization + Closing + Opening + Segment');
end;

procedure TDemoMotionBlock.Report(const ALog: TStrings);
begin
  ALog.Add(Format('motionblock: phase=%d grid=%dx%d block=%d objects=%d/%d ' +
    'motion=%d/%d build_ms=%.1f', [FCachePhase, FMotion.Width, FMotion.Height,
    BLOCK_SIZE, FObjectBlocks, FBlockTotal, FMotionBlocks, FBlockTotal, FBuildMs]));
  ALog.Add(Format('motionblock.mask: raw=%d closed=%d clean=%d thr=%.3f',
    [FMaskRawPx, FMaskClosedPx, FMaskCleanPx, FCacheThreshold]));
  ALog.Add(Format('motionblock.pools: count=%d largest=%d bounds=%d total=%d ' +
    'library_sum=%d min_seg=%d', [FSegCount, FSegLargest, FSegBounds,
    FSegTotalArea, FSegLibrarySum, FCacheMinArea]));
  if FAnalysisError <> '' then
      ALog.Add('motionblock.error=' + FAnalysisError);
  { Real invariants of the chain: closing is extensive (it can only add pixels)
    and opening is anti-extensive (it can only drop them), so raw <= closed and
    clean <= closed must both hold.  A demo that asserted clean <= raw instead
    would be false by definition. }
  if FMaskClosedPx < FMaskRawPx then
      ALog.Add('motionblock.warn=closing removed pixels');
  if FMaskCleanPx > FMaskClosedPx then
      ALog.Add('motionblock.warn=opening added pixels');
  if FDiscAreaOk then
      ALog.Add(Format('motionblock.check_disc=ok largest=%d expect=%d',
        [FSegLargest, FDiscAreaExpected]))
  else
      ALog.Add(Format('motionblock.check_disc=OFF largest=%d expect=%d',
        [FSegLargest, FDiscAreaExpected]));
end;

function NewMotionBlockScene: TDemoScene;
begin
  Result := TDemoMotionBlock.Create;
end;

end.
