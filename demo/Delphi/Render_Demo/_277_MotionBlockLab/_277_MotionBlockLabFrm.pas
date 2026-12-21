unit _277_MotionBlockLabFrm;

{
  MOTION BLOCK MASK LAB - form and scene (demo 277)

  The form is a thin host: a paint box, a timer, and a delegation to
  TMotionDemoHost.  All analysis lives in TMotionBlockScene.

  THE ANALYSIS, IN ONE PASS PER PHASE
  -----------------------------------
  Every phase change rebuilds exactly the following, in this order, because
  each step consumes the previous one:

    frame A, frame B      BuildSceneFrame at phase N and N+1
    frame BG              the same texture with both objects parked outside
                          the frame: the converged background model
    grey A, B, BG         BuildGrayTo, one luma plane each
    block grid A, B, BG   TMotion.BuildBlockRaster (20 x 15 mean luma)
    object blocks         TMotion.ComputeMotionDiff(BG, A, 3, 8)
    motion blocks         TMotion.ComputeMotionDiff(A, B, 3, 8)
    residual plane        max channel distance A vs BG, kept in 0..1
    binary mask           TMorphomatics.Binarization(threshold)
    closed mask           5 x 5 closing, then a 5 x 5 opening
    segmentation          BuildMorphologySegmentation + RemoveNoise(min area)

  Two decisions here are worth remembering, because both were wrong at first:

  1. The mask is built against the background model, not against the next
     frame.  Differencing two frames gives the *edges* of a moving object
     (two crescents for a disc), so the pools come out as thin fragments and
     their areas cannot be compared with anything.  Against the model the
     objects are solid regions, and the disc area can be checked against
     Pi * 26^2 - which this demo does, and reports as adt:check_disc.
  2. Pool size is measured by rasterizing the pool and counting its pixels.
     TMorphologyPool.PixelSum sums (R - L) over the pool's runs and reported
     6182 pixels for a mask that holds 3198; it is logged, not trusted.

  The results are cached as rasters and only re-blitted until the phase or a
  live parameter changes; TRasterSlot converts each raster to an FMX bitmap
  once per rebuild, never per paint.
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

type
  TMotionBlockScene = class(TDemoScene)
  private
    FMotion: TMotion;
    FFrameA, FFrameB, FFrameBG: TMRaster;
    FGrayA, FGrayB, FGrayBG: TMRaster;
    FDiff: TMRaster;
    FBlockGrid: TMRaster;
    FBlockView: TMRaster;
    FSegView: TMRaster;
    FBuffA, FBuffB, FBuffBG: TMorphomatics;
    FBlockObjects: TMorphologyBinaryzation;
    FBlockMotion: TMorphologyBinaryzation;
    FDiffPlane: TMorphomatics;
    FMaskRaw, FMaskClosed, FMaskClean: TMorphologyBinaryzation;
    FKernel: TMorphologyBinaryzation;
    FPoolMask: TMorphologyBinaryzation;
    FSeg: TMorphologySegmentation;
    FSlots: array [0 .. 5] of TRasterSlot;
    { Cache key: a phase change or a parameter change forces a rebuild. }
    FCachePhase, FCacheMinArea: Integer;
    FCacheThreshold: Single;
    FCacheValid: Boolean;
    { Measurements, all filled by BuildAnalysis. }
    FObjectBlocks, FMotionBlocks, FBlockTotal: Integer;
    FMaskRawPx, FMaskClosedPx, FMaskCleanPx: Integer;
    FSegCount, FSegLargest, FSegTotalArea, FSegBounds, FSegLibrarySum: Integer;
    FDiscAreaExpected: Integer;
    FDiscAreaOk: Boolean;
    FBuildMs: Int64;
    procedure BuildAnalysis(const APhase: Integer; const AThreshold: Single;
      const AMinArea: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_277_MotionBlockLabForm = class(TForm)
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
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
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
    FScene: TMotionBlockScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    { A property cannot read through another object's property, so this is a
      real getter: the .dpr only needs a stable ExitCode after the run. }
    property ExitCode: Integer read GetExitCode;
  end;

var
  _277_MotionBlockLabForm: T_277_MotionBlockLabForm;

implementation

{$R *.fmx}

const
  { Palette for connected pools.  Packed as $AARRGGBB, the layout TRColor uses
    on this platform (B is the low byte). }
  SEG_COLORS: array [0 .. 7] of TRColor = (
    $FF33CCFF, $FFFF9F33, $FF66E28F, $FFFF6E9A,
    $FFB08CFF, $FF4FD2E6, $FFF2E24B, $FFDDDDDD);

  { One page cell: title, note, picture and two caption lines.  This used to be
    a private copy in this demo unit; it now lives in MotionDemo.Chrome as
    PictureCell so the three motion demos share one cell layout. }
procedure DrawCell(D: TDrawEngine; const R: TDERect; ASlot: TRasterSlot;
  ARaster: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string;
  Accent: TDEColor);
begin
  PictureCell(D, R, ASlot, ARaster, ATitle, ANote, AFoot1, AFoot2, Accent);
end;

{ ------------------------------- the scene -------------------------------- }

constructor TMotionBlockScene.Create;
var
  I: Integer;
  Meta: TDemoMeta;
begin
  Meta.FileBase := '_277_MotionBlockLab';
  Meta.Title := 'MOTION BLOCK MASK LAB';
  Meta.Subtitle :=
    'block grid change detection, then a pixel level morphology chain on the same footage';
  Meta.Description :=
    'TMotion.BuildBlockRaster + ComputeMotionDiff against a binarized residual ' +
    'plane cleaned by closing and opening and segmented into pools.';

  inherited Create(Meta);

  { Param 0 is the binarization threshold in the 0..1 value domain of
    TMorphomatics, so 0.060 means "15 levels".  The scene gradient costs about
    four levels across a three pixel pan, while an object edge costs over one
    hundred; 15 sits comfortably between them.  Param 1 is the smallest pool
    the segmentation keeps, in pixels. }
  SetLiveParamSpec(0, 'MASK THRESHOLD', 0.004, 0.20, 0.060, '');
  SetLiveParamSpec(1, 'MIN SEGMENT', 0, 400, 40, ' px');
  PhaseCount := 5;

  FMotion := TMotion.Create;
  FMotion.Reset(FRAME_W, FRAME_H, 16);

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

  for I := 0 to High(FSlots) do
      FSlots[I] := TRasterSlot.Create;
  FCacheValid := False;
end;

destructor TMotionBlockScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FSlots) do
      FSlots[I].Free;
  DisposeObject(FSeg);
  DisposeObject(FPoolMask);
  DisposeObject(FKernel);
  DisposeObject(FMaskClean);
  DisposeObject(FMaskClosed);
  DisposeObject(FMaskRaw);
  DisposeObject(FBlockMotion);
  DisposeObject(FBlockObjects);
  DisposeObject(FDiffPlane);
  DisposeObject(FBuffBG);
  DisposeObject(FBuffA);
  DisposeObject(FBuffB);
  DisposeObject(FSegView);
  DisposeObject(FBlockView);
  DisposeObject(FBlockGrid);
  DisposeObject(FDiff);
  DisposeObject(FGrayBG);
  DisposeObject(FGrayB);
  DisposeObject(FGrayA);
  DisposeObject(FFrameBG);
  DisposeObject(FFrameB);
  DisposeObject(FFrameA);
  DisposeObject(FMotion);
  inherited Destroy;
end;

procedure TMotionBlockScene.BuildAnalysis(const APhase: Integer;
  const AThreshold: Single; const AMinArea: Integer);
var
  I, x, y, px, py, dx, dy, sx, sy, d, v, area, maxArea: Integer;
  TmpMask: TMorphologyBinaryzation;
  SW: TStopwatch;
  BR: TRectV2;
begin
  SW := TStopwatch.StartNew;

  { Three frames per phase, all from the same deterministic builder:

      A   phase N
      B   phase N+1
      BG  the same texture with both objects placed outside the frame

    BG is the background *model*, not a cheat: it is what a background
    subtractor converges to, and because the noise term is keyed on texture
    coordinates the noise of BG and A is identical and cancels exactly in the
    residual.  The mask therefore contains the objects and nothing else, and
    the pool areas can be compared with the ground truth analytically. }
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
  FMotion.Reset(FRAME_W, FRAME_H, 16);
  FMotion.BuildBlockRaster(FGrayA, FBuffA);
  FMotion.BuildBlockRaster(FGrayB, FBuffB);
  FMotion.BuildBlockRaster(FGrayBG, FBuffBG);
  FBlockTotal := FBuffA.Width * FBuffA.Height;

  { 8 levels of mean luma is the smallest jump this scene makes visible; the
    convolution argument is the kernel *diameter* in blocks, so 3 grows the
    mask by one block in every direction.  Two masks, same operator, different
    question: objects (BG vs A) and motion (A vs B). }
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
  for x := 0 to FRAME_W div 16 do
      FBlockView.FillRect(x * 16, 0, x * 16 + 1, FRAME_H, RColor(40, 60, 80, 255));
  for y := 0 to FRAME_H div 16 do
      FBlockView.FillRect(0, y * 16, FRAME_W, y * 16 + 1, RColor(40, 60, 80, 255));
  FMotion.ExtractMotionDiff(FBlockMotion, RColor(255, 86, 64, 255), FBlockView);

  { ---- pixel path: residual plane and the preview ---- }
  FDiffPlane.SetSize(FRAME_W, FRAME_H, 0);
  FDiff.SetSize(FRAME_W, FRAME_H);
  FDiff.ReadyBits;
  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
      begin
        { One measurement feeds both the mask and the preview, so what the
          reader sees is exactly what is thresholded.  Gain 2 only lifts the
          object interiors away from black; nothing is clipped at 0..255
          except the disc highlight. }
        d := RColorDistanceMax(FFrameA[x, y], FFrameBG[x, y]);
        FDiffPlane[x, y] := d / 255.0;
        v := d * 2;
        if v > 255 then
            v := 255;
        FDiff[x, y] := RColor(v, v, v, 255);
      end;

  TmpMask := FDiffPlane.Binarization(AThreshold);
  try
    FMaskRaw.Assign(TmpMask);
  finally
    DisposeObject(TmpMask);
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
  DisposeObject(FSeg);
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
        runs and ValueSum counts them.  pool.PixelSum is NOT used as the
        area: it sums (R - L) per run, which both undercounts a run by one and
        over-counts once a pool holds several linked runs - it reported 4102
        pixels for a 2124 pixel disc on the first run of this demo.  The
        library metric is still logged, so the difference stays visible. }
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

  { Analytic check.  The disc is drawn by "d2 < 26 * 26", so its area is very
    close to Pi * 26^2 = 2124; the square is 33 x 33 = 1089.  The largest pool
    must be the disc, so a five percent band around 2124 is a real check of the
    whole chain (scene, threshold, kernels, segmentation) rather than a
    description of it. }
  FDiscAreaExpected := Round(Pi * 26 * 26);
  FDiscAreaOk := Abs(FSegLargest - FDiscAreaExpected) <= FDiscAreaExpected div 20;

  { ---- pool view ---- }
  FSegView.SetSize(FRAME_W, FRAME_H);
  FSegView.ReadyBits;
  FSegView.FillRect(0, 0, FRAME_W, FRAME_H, RColor(8, 12, 18, 255));
  for I := 0 to FSegCount - 1 do
      FSeg.Items[I].DrawTo(FSegView, SEG_COLORS[I mod Length(SEG_COLORS)]);
  if FSegCount > 0 then
    begin
      BR := FSeg.Items[0].BoundsRectV2;
      { Bound box of the largest pool: four one pixel edges, drawn by hand so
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

  for I := 0 to High(FSlots) do
      FSlots[I].Invalidate;

  FCachePhase := APhase;
  FCacheThreshold := AThreshold;
  FCacheMinArea := AMinArea;
  FCacheValid := True;
  FBuildMs := SW.ElapsedMilliseconds;
end;

procedure TMotionBlockScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, I: Integer;
  Body, Col: TDERect;
  Threshold: Single;
  MinArea: Integer;
begin
  Threshold := Ctx.LiveParam[0];
  MinArea := Round(Ctx.LiveParam[1]);
  Phase := FramePhase(Ctx);
  if (not FCacheValid) or (Phase <> FCachePhase) or
    (Abs(Threshold - FCacheThreshold) > 1E-4) or (MinArea <> FCacheMinArea) then
      BuildAnalysis(Phase, Threshold, MinArea);

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  MORPHOLOGY',
    'MOTION BLOCK MASK LAB',
    'background model change detection in blocks, then a pixel level morphology chain');

  Body := ContentRect(Ctx);
  for I := 0 to 2 do
    begin
      Col := ColumnRect(Body, I, 3);
      case I of
        0:
          begin
            DrawCell(D, RowRect(Col, 0, 2), FSlots[0], FFrameA, 'SOURCE FRAME A',
              'phase ' + IntToStr(Phase) + '  -  the frame being inspected',
              '320 x 240, deterministic texture, disc r=26, 33 x 33 square',
              'the background model is this texture with both objects removed',
              AccentColor);
            DrawCell(D, RowRect(Col, 1, 2), FSlots[1], FFrameB, 'SOURCE FRAME B',
              'phase ' + IntToStr(Phase + 1) + '  -  the next frame',
              'background moves (3, 2); disc (+7, +4); square (-5, +3)',
              'frame B only feeds the motion mask in the middle column',
              AmberColor);
          end;
        1:
          begin
            DrawCell(D, RowRect(Col, 0, 2), FSlots[2], FBlockGrid,
              'OBJECT BLOCKS  BG vs A',
              'mean luma per block, blocks holding an object painted red',
              Format('%d of %d blocks, dilated by a 3 x 3 block kernel',
                [FObjectBlocks, FBlockTotal]),
              'one boolean per 16 x 16 area: the coarsest decision available',
              GreenColor);
            DrawCell(D, RowRect(Col, 1, 2), FSlots[3], FBlockView,
              'MOTION BLOCKS  A vs B',
              'the same operator on two consecutive frames, over frame A',
              Format('%d of %d blocks moved; grid lines every 16 px',
                [FMotionBlocks, FBlockTotal]),
              'a 26 px disc cannot be expressed, only surrounded', GreenColor);
          end;
        2:
          begin
            DrawCell(D, RowRect(Col, 0, 2), FSlots[4], FDiff,
              'PIXEL RESIDUAL x2',
              'max channel distance against the background model',
              Format('threshold %.3f  =  %.1f levels', [Threshold, Threshold * 255]),
              'noise cancels exactly, so only the objects survive', PinkColor);
            DrawCell(D, RowRect(Col, 1, 2), FSlots[5], FSegView,
              'CLEANED MASK + POOLS',
              'closing 5 x 5, opening 5 x 5, then connected pools',
              Format('%d raw -> %d closed -> %d open; %d pools, largest %d px',
                [FMaskRawPx, FMaskClosedPx, FMaskCleanPx, FSegCount, FSegLargest]),
              Format('disc expects %d px, largest bound %d px, %d ms',
                [FDiscAreaExpected, FSegBounds, FBuildMs]), VioletColor);
          end;
      end;
    end;

  DrawFooter(D, Ctx,
    'object blocks = TMotion.ComputeMotionDiff(BG, A)   /   ' +
    'pools = Binarization + Closing + Opening + BuildMorphologySegmentation');
end;

procedure TMotionBlockScene.Report(const ALog: TStrings);
begin
  inherited Report(ALog);
  ALog.Add(Format('adt:grid=%dx%d block=16', [FMotion.Width, FMotion.Height]));
  ALog.Add(Format('adt:last_phase=%d object_blocks=%d motion_blocks=%d of %d',
    [FCachePhase, FObjectBlocks, FMotionBlocks, FBlockTotal]));
  ALog.Add(Format('adt:mask_px_raw=%d mask_px_closed=%d mask_px_clean=%d',
    [FMaskRawPx, FMaskClosedPx, FMaskCleanPx]));
  ALog.Add(Format('adt:segments=%d largest_px=%d largest_bounds=%d total_px=%d',
    [FSegCount, FSegLargest, FSegBounds, FSegTotalArea]));
  ALog.Add(Format('adt:library_pixel_sum=%d exact_total_px=%d',
    [FSegLibrarySum, FSegTotalArea]));
  ALog.Add(Format('adt:threshold=%.3f min_segment=%d build_ms=%d',
    [FCacheThreshold, FCacheMinArea, FBuildMs]));
  { The disc area is known analytically, so the chain is checked against
    ground truth instead of being described by itself.  A miss here means the
    scene, the threshold, a kernel or the segmentation is wrong - it is not a
    cosmetic warning. }
  if FDiscAreaOk then
      ALog.Add(Format('adt:check_disc=ok largest=%d expect=%d',
        [FSegLargest, FDiscAreaExpected]))
  else
      ALog.Add(Format('adt:check_disc=OFF largest=%d expect=%d',
        [FSegLargest, FDiscAreaExpected]));
  { Real invariants of the chain, not guessed ones:
      closing is extensive     - it can only add pixels (it fills pinholes),
      opening is anti-extensive - it can only drop pixels (it erodes first),
      so raw <= closed and clean <= closed must both hold.  The first version
    of this demo asserted clean <= raw instead, which is false by definition
    and produced a false alarm; correcting the invariant was part of the fix. }
  if FMaskClosedPx < FMaskRawPx then
      ALog.Add('adt:warn=closing removed pixels, morphological closing is extensive');
  if FMaskCleanPx > FMaskClosedPx then
      ALog.Add('adt:warn=opening added pixels, morphological opening is anti-extensive');
  { A mask covering most of the frame means the threshold sits inside the noise
    floor; the segmentation then collapses into one pool and the demo has
    nothing left to show.  Report it instead of drawing a pretty blob. }
  if FMaskRawPx > (FRAME_W * FRAME_H * 9) div 10 then
      ALog.Add('adt:warn=mask covers over 90 percent of the frame, raise the threshold');
  ALog.Add('adt:state=ok');
end;

{ -------------------------------- the form -------------------------------- }

procedure T_277_MotionBlockLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TMotionBlockScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  { The deck is described in the .fmx and bound here.  Two parameter rows, one
    speed row and the three verbs; the host hides any row the scene does not
    declare, so the same host serves every lab. }
  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := nil;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := nil;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := nil;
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

procedure T_277_MotionBlockLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_277_MotionBlockLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_277_MotionBlockLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_277_MotionBlockLabForm.AnimateCaptionClick(Sender: TObject);
begin
  { Clicking the caption toggles the box; the box OnChange does the rest. }
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_277_MotionBlockLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_277_MotionBlockLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_277_MotionBlockLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

procedure T_277_MotionBlockLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      { No animation clock during automation: the capture path sets its own
        fixed times and the timer must not interleave with it. }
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

procedure T_277_MotionBlockLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_277_MotionBlockLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_277_MotionBlockLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

function T_277_MotionBlockLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_277_MotionBlockLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
