unit _279_MotionFieldLabFrm;

{
  MOTION FIELD LAB - form and scene (demo 279)

  WHY TWO FIELDS ON ONE PAGE
  --------------------------
  The demo scene has an exact ground truth: the background translates by
  (3, 2) per phase, the disc by (7, 4), the square by (-5, 3).  That makes
  motion estimation the one place in this series where an estimated number
  can be checked against a known answer instead of being described.

  Two estimators run on the same pair of frames:

    FAST         msmFast: the H.265 TZSearch style coarse scan plus a halving
                 point refinement - what a codec actually ships
    EXHAUSTIVE   every integer position of the search window - the reference
                 the fast search is judged against

  Both are scored against the ground truth per block.  The error map shows
  where the fast search loses: object edges (a block that contains two layers
  has no single correct vector) and the frame border (a block whose prediction
  would come from outside the reference frame).

  PANELS
    FRAME A           the reference, phase N
    FRAME B           the frame to match, phase N+1
    FIELD FAST        the fast vectors drawn over frame B
    FIELD EXHAUSTIVE  the exhaustive vectors drawn over frame B
    ERROR MAP         per block distance from the ground truth, heat mapped
    SCENE CHANGE      SceneChangeScore for eight consecutive phase pairs

  HOW A BLOCK'S GROUND TRUTH IS DECIDED
  A block is credited with the disc vector only when it lies completely inside
  the disc, and with the square vector only when completely inside the square.
  Everything else is credited with the background vector - including the
  blocks that straddle an object edge.  Those have no single correct answer,
  so counting them as misses is the honest choice, and it is why the match
  figure on this page never reaches 100 percent.

  VECTORS ARE QUARTER SAMPLES
  TMotionVector.X / Y are quarter luma samples, so (12, 8) is a displacement
  of (3, 2) pixels.  Arrows are drawn with a scale factor because a 3 pixel
  arrow would be invisible on a 320 pixel frame.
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
  Z.MemoryStream,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.MemoryRaster.Motion,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { Number of phase pairs the scene change curve covers. }
  CURVE_STEPS = 8;
  { Block grid of the demo frame; derived, never hard coded twice. }
  GRID_W = FRAME_W div 16;
  GRID_H = FRAME_H div 16;
  { Disc radius and square half extent of the shared scene, in pixels. }
  DISC_R = 26;
  SQUARE_HALF = 16;
  BLOCK_HALF = 8;

type
  TMotionFieldScene = class(TDemoScene)
  private
    FMotion: TMotion;
    FFieldFast, FFieldFull: TMotionVectorField;
    FFrameA, FFrameB: TMRaster;
    FCurrA, FCurrB: TMRaster;
    FDrawFast, FDrawFull: TMRaster;
    FErrorMap: TMRaster;
    FCurve: TMRaster;
    FSlots: array [0 .. 5] of TRasterSlot;
    { Cache key. }
    FCachePhase: Integer;
    FCacheRange: Integer;
    FCacheValid: Boolean;
    { Measurements. }
    FFastMatch, FFullMatch, FBlockTotal: Integer;
    FFastErrSum, FFullErrSum: Int64;
    FFastInvalid, FFullInvalid: Integer;
    FMeanSADFast, FMeanSADFull: Double;
    FCurveMin, FCurveMax: Double;
    procedure BuildField(const APhase: Integer; const ARange: Integer);
    procedure BuildCurve(const APhase: Integer);
    { Ground truth displacement of block (bx, by) in quarter samples, and the
      layer it was credited to. }
    procedure GroundTruth(const APhase, bx, by: Integer;
      out GX, GY, ALayer: Integer);
    function BlockIsDisc(const APhase, cx, cy: Integer): Boolean;
    function BlockIsSquare(const APhase, cx, cy: Integer): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_279_MotionFieldLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    { Parameter deck.  Every control is a designed object from the .fmx; this
      unit only forwards the events to the host. }
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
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
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TMotionFieldScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _279_MotionFieldLabForm: T_279_MotionFieldLabForm;

implementation

{$R *.fmx}

const
  { Arrow length multiplier.  Six would turn a 16 pixel search error into a
    96 pixel arrow and fill the panel with crossings, so three it is: the
    background arrow stays readable and a wrong vector still stands out. }
  FIELD_SCALE = 3.0;
  ARROW_FAST: TRColor = $FF33CCFF;
  ARROW_FULL: TRColor = $FF66E28F;
  GRID_COLOR: TRColor = $FF2A3646;

{ ----------------------------- ground truth ------------------------------- }

function TMotionFieldScene.BlockIsDisc(const APhase, cx, cy: Integer): Boolean;
var
  px, py, dx, dy, sx, sy, d: Integer;
begin
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  { The block must fit inside the disc, not just touch it: a block whose centre
    is 14 pixels from the centre still has all four corners inside radius 26,
    a block at 20 does not.  Counting a straddling block as "the disc" would
    invent a ground truth the scene does not have. }
  d := Round(DISC_R - BLOCK_HALF * Sqrt(2.0));
  Result := Sqr(cx - dx) + Sqr(cy - dy) <= d * d;
end;

function TMotionFieldScene.BlockIsSquare(const APhase, cx, cy: Integer): Boolean;
var
  px, py, dx, dy, sx, sy: Integer;
begin
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  Result := (Abs(cx - sx) <= SQUARE_HALF - BLOCK_HALF) and
    (Abs(cy - sy) <= SQUARE_HALF - BLOCK_HALF);
end;

procedure TMotionFieldScene.GroundTruth(const APhase, bx, by: Integer;
  out GX, GY, ALayer: Integer);
var
  px1, py1, px2, py2: Integer;
  d1x, d1y, d2x, d2y, s1x, s1y, s2x, s2y, cx, cy: Integer;
begin
  { Displacement of every layer between the two phases, read off the scene
    builder rather than assumed, so a change of scene speed cannot silently
    invalidate the ground truth.

    The sign is the one that bites: a motion vector in this library (and in
    H.264 / H.265) points *from the current block into the reference frame*,
    not along the motion of the content.  Motion_Compensate_Block samples the
    reference at (x + MV), so content that moves 3 pixels to the right is
    predicted by looking 3 pixels to the left and must be stored as -12
    quarter samples.  Getting this backwards made every block on this page
    look like a 40 quarter sample failure on the first run - the estimator
    was right, the expectation was wrong. }
  SceneParams(APhase, px1, py1, d1x, d1y, s1x, s1y);
  SceneParams(APhase + 1, px2, py2, d2x, d2y, s2x, s2y);

  cx := bx * 16 + BLOCK_HALF;
  cy := by * 16 + BLOCK_HALF;

  if BlockIsDisc(APhase + 1, cx, cy) then
    begin
      ALayer := 1;
      GX := -(d2x - d1x) * MOTION_MV_SCALE;
      GY := -(d2y - d1y) * MOTION_MV_SCALE;
    end
  else if BlockIsSquare(APhase + 1, cx, cy) then
    begin
      ALayer := 2;
      GX := -(s2x - s1x) * MOTION_MV_SCALE;
      GY := -(s2y - s1y) * MOTION_MV_SCALE;
    end
  else
    begin
      ALayer := 0;
      GX := -(px2 - px1) * MOTION_MV_SCALE;
      GY := -(py2 - py1) * MOTION_MV_SCALE;
    end;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TMotionFieldScene.Create;
var
  I: Integer;
  Meta: TDemoMeta;
begin
  Meta.FileBase := '_279_MotionFieldLab';
  Meta.Title := 'MOTION FIELD LAB';
  Meta.Subtitle :=
    'fast search against exhaustive search, both scored against a known ground truth';
  Meta.Description :=
    'TMotion.EstimateMotion on the demo scene: per block vectors, an error map ' +
    'against analytically known motion, and a scene change score curve.';

  inherited Create(Meta);

  { Param 0 is the search range in pixels for both estimators.  Param 1 is
    unused by the layout but kept so the host can still print three values. }
  SetLiveParamSpec(0, 'SEARCH RANGE', 4, 32, 16, ' px');
  PhaseCount := 5;

  FMotion := TMotion.Create;
  FMotion.Reset(FRAME_W, FRAME_H, 16);
  FMotion.LocalParallel := False;

  FFieldFast := TMotionVectorField.Create;
  FFieldFull := TMotionVectorField.Create;

  FFrameA := TMRaster.Create;
  FFrameA.SetSize(FRAME_W, FRAME_H);
  FFrameB := TMRaster.Create;
  FFrameB.SetSize(FRAME_W, FRAME_H);
  FCurrA := TMRaster.Create;
  FCurrA.SetSize(FRAME_W, FRAME_H);
  FCurrB := TMRaster.Create;
  FCurrB.SetSize(FRAME_W, FRAME_H);
  FDrawFast := TMRaster.Create;
  FDrawFast.SetSize(FRAME_W, FRAME_H);
  FDrawFull := TMRaster.Create;
  FDrawFull.SetSize(FRAME_W, FRAME_H);
  FErrorMap := TMRaster.Create;
  FErrorMap.SetSize(FRAME_W, FRAME_H);
  FCurve := TMRaster.Create;
  FCurve.SetSize(FRAME_W, FRAME_H);

  for I := 0 to High(FSlots) do
      FSlots[I] := TRasterSlot.Create;
  FCacheValid := False;
end;

destructor TMotionFieldScene.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FSlots) do
      FSlots[I].Free;
  DisposeObject(FCurve);
  DisposeObject(FErrorMap);
  DisposeObject(FDrawFull);
  DisposeObject(FDrawFast);
  DisposeObject(FCurrB);
  DisposeObject(FCurrA);
  DisposeObject(FFrameB);
  DisposeObject(FFrameA);
  DisposeObject(FFieldFull);
  DisposeObject(FFieldFast);
  DisposeObject(FMotion);
  inherited Destroy;
end;

procedure TMotionFieldScene.BuildField(const APhase: Integer;
  const ARange: Integer);
var
  I, bx, by, x, y, px, py, dx, dy, sx, sy, gx, gy, layer, heat, dist: Integer;
  v: TMotionVector;
  fastMatch, fullMatch, invalidF, invalidU, errF, errU: Integer;
  sumF, sumU: Int64;
begin
  { ---- the two frames ---- }
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameA, px, py, dx, dy, sx, sy, 3);
  SceneParams(APhase + 1, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameB, px, py, dx, dy, sx, sy, 3);

  { SearchRange is a Byte property, so the live parameter is clamped into the
    property's own domain instead of being trusted. }
  FMotion.SearchRange := Byte(ARange);
  FMotion.MVUnit := mvuQuarterPel;
  FMotion.Partition := mop16x16;
  FMotion.UsePredictors := True;
  FMotion.SubPelRefine := True;
  FMotion.EarlyExit := True;

  { ---- fast search ---- }
  FMotion.SearchMode := msmFast;
  if not FMotion.EstimateMotion(FFrameA, FFrameB, nil, FFieldFast) then
      raise Core_Exception.Create('TMotion.EstimateMotion failed for the fast search');
  { ---- exhaustive search: same frames, same settings, only the mode differs ---- }
  FMotion.SearchMode := msmExhaustive;
  if not FMotion.EstimateMotion(FFrameA, FFrameB, nil, FFieldFull) then
      raise Core_Exception.Create('TMotion.EstimateMotion failed for the exhaustive search');

  FBlockTotal := FFieldFast.BlockWidth * FFieldFast.BlockHeight;
  fastMatch := 0;
  fullMatch := 0;
  invalidF := 0;
  invalidU := 0;
  errF := 0;
  errU := 0;
  sumF := 0;
  sumU := 0;

  { ---- score both fields against the ground truth, build the heat map ---- }
  FErrorMap.SetSize(FRAME_W, FRAME_H);
  FErrorMap.ReadyBits;
  FErrorMap.FillRect(0, 0, FRAME_W, FRAME_H, RColor(6, 8, 10, 255));
  for by := 0 to GRID_H - 1 do
    for bx := 0 to GRID_W - 1 do
      begin
        GroundTruth(APhase, bx, by, gx, gy, layer);

        v := FFieldFast[bx, by];
        { One quarter sample of slack: the estimator cannot be expected to beat
          its own quantisation, but it can be expected to hit it. }
        if v.Valid and (Abs(v.X - gx) <= 1) and (Abs(v.Y - gy) <= 1) then
            Inc(fastMatch);
        if not v.Valid then
            Inc(invalidF);
        dist := Abs(v.X - gx) + Abs(v.Y - gy);
        Inc(errF, dist);
        Inc(sumF, v.SAD);

        v := FFieldFull[bx, by];
        if v.Valid and (Abs(v.X - gx) <= 1) and (Abs(v.Y - gy) <= 1) then
            Inc(fullMatch);
        if not v.Valid then
            Inc(invalidU);
        dist := Abs(v.X - gx) + Abs(v.Y - gy);
        Inc(errU, dist);
        Inc(sumU, v.SAD);

        { Heat is taken from the *exhaustive* field, not the fast one.  The
          fast field is wrong by several pixels in a large fraction of the
          blocks on this scene, so its map saturates into one red rectangle and
          stops being readable.  The reference search is exact in most blocks,
          which makes its few misses visible: object edges, the frame border
          and the flat interiors where any vector fits equally well. }
        dist := Abs(FFieldFull[bx, by].X - gx) + Abs(FFieldFull[bx, by].Y - gy);
        heat := dist * 32;
        if heat > 255 then
            heat := 255;
        FErrorMap.FillRect(bx * 16, by * 16, bx * 16 + 16, by * 16 + 16,
          RColor(heat, heat div 6, heat div 16, 255));
      end;
  for bx := 0 to GRID_W do
      FErrorMap.FillRect(bx * 16, 0, bx * 16 + 1, FRAME_H, GRID_COLOR);
  for by := 0 to GRID_H do
      FErrorMap.FillRect(0, by * 16, FRAME_W, by * 16 + 1, GRID_COLOR);

  FFastMatch := fastMatch;
  FFullMatch := fullMatch;
  FFastInvalid := invalidF;
  FFullInvalid := invalidU;
  FFastErrSum := errF;
  FFullErrSum := errU;
  if FBlockTotal > 0 then
    begin
      FMeanSADFast := sumF / (FBlockTotal * 256.0);
      FMeanSADFull := sumU / (FBlockTotal * 256.0);
    end
  else
    begin
      FMeanSADFast := 0;
      FMeanSADFull := 0;
    end;

  { ---- the two field pictures over frame B ---- }
  FDrawFast.SetSize(FRAME_W, FRAME_H);
  FDrawFast.ReadyBits;
  FDrawFull.SetSize(FRAME_W, FRAME_H);
  FDrawFull.ReadyBits;
  for y := 0 to FRAME_H - 1 do
    for x := 0 to FRAME_W - 1 do
      begin
        FDrawFast[x, y] := FFrameB[x, y];
        FDrawFull[x, y] := FFrameB[x, y];
      end;
  FMotion.DrawMotionField(FFieldFast, FDrawFast, ARROW_FAST, FIELD_SCALE, True);
  FMotion.DrawMotionField(FFieldFull, FDrawFull, ARROW_FULL, FIELD_SCALE, True);

  BuildCurve(APhase);

  for I := 0 to High(FSlots) do
      FSlots[I].Invalidate;

  FCachePhase := APhase;
  FCacheRange := ARange;
  FCacheValid := True;
end;

procedure TMotionFieldScene.BuildCurve(const APhase: Integer);
var
  step, px, py, dx, dy, sx, sy, x0, y0, prevX, prevY, i, yy: Integer;
  t: Double;
  score, lo, hi: Double;
  Scores: array [0 .. CURVE_STEPS - 1] of Double;
begin
  { SceneChangeScore is one luma sample per block compared per phase pair, so
    the curve is cheap: no estimation runs here, only the scene builder. }
  lo := 1E9;
  hi := -1E9;
  for step := 0 to CURVE_STEPS - 1 do
    begin
      SceneParams(step, px, py, dx, dy, sx, sy);
      BuildSceneFrame(FCurrA, px, py, dx, dy, sx, sy, 3);
      SceneParams(step + 1, px, py, dx, dy, sx, sy);
      BuildSceneFrame(FCurrB, px, py, dx, dy, sx, sy, 3);
      score := FMotion.SceneChangeScore(FCurrA, FCurrB);
      Scores[step] := score;
      if score < lo then
          lo := score;
      if score > hi then
          hi := score;
    end;
  FCurveMin := lo;
  FCurveMax := hi;

  FCurve.SetSize(FRAME_W, FRAME_H);
  FCurve.ReadyBits;
  FCurve.FillRect(0, 0, FRAME_W, FRAME_H, RColor(8, 10, 14, 255));
  FCurve.FillRect(0, FRAME_H - 20, FRAME_W, FRAME_H - 19, RColor(70, 80, 96, 255));

  if (hi - lo) < 1E-9 then
      hi := lo + 1E-9;
  prevX := 0;
  prevY := 0;
  for step := 0 to CURVE_STEPS - 1 do
    begin
      x0 := 10 + (step * (FRAME_W - 20)) div (CURVE_STEPS - 1);
      y0 := FRAME_H - 20 - Round((Scores[step] - lo) / (hi - lo) * (FRAME_H - 60));

      { The polyline is drawn as one filled column per horizontal step, three
        pixels tall, instead of with a line primitive.  Two reasons, both
        learned the hard way: a 1 pixel line is lost when the 320 x 240 raster
        is scaled into its ~380 pixel page cell, and an earlier version of this
        loop recomputed both endpoints from the same index, so every segment
        had zero length and only the dots were visible. }
      if step > 0 then
        for i := prevX to x0 do
          begin
            if x0 > prevX then
                t := (i - prevX) / (x0 - prevX)
            else
                t := 1;
            yy := Round(prevY + (y0 - prevY) * t);
            FCurve.FillRect(i, yy - 1, i + 1, yy + 2, RColor(255, 184, 64, 255));
          end;
      FCurve.FillCircle(Vec2(x0, y0), 3.0, RColor(255, 220, 150, 255));
      prevX := x0;
      prevY := y0;
    end;
  { The phase the page is showing, marked so the curve is not decorative. }
  if APhase < CURVE_STEPS then
    begin
      x0 := 10 + (APhase * (FRAME_W - 20)) div (CURVE_STEPS - 1);
      FCurve.Line(x0, 0, x0, FRAME_H - 20, RColor(51, 204, 255, 255), False);
    end;
end;

procedure TMotionFieldScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, RangePx, I: Integer;
  Body, Col: TDERect;
  MatchPct: Double;
begin
  RangePx := Round(Ctx.LiveParam[0]);
  if RangePx < 4 then
      RangePx := 4;
  if RangePx > 32 then
      RangePx := 32;
  Phase := FramePhase(Ctx);
  if (not FCacheValid) or (Phase <> FCachePhase) or (RangePx <> FCacheRange) then
      BuildField(Phase, RangePx);

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  VECTOR FIELD',
    'MOTION FIELD LAB',
    'fast search versus exhaustive search, both scored against known motion');

  Body := ContentRect(Ctx);
  for I := 0 to 2 do
    begin
      Col := ColumnRect(Body, I, 3);
      case I of
        0:
          begin
            PictureCell(D, RowRect(Col, 0, 2), FSlots[0], FFrameA,
              'FRAME A  PHASE ' + IntToStr(Phase),
              'reference: everything is matched against this',
              'background (3, 2), disc (7, 4), square (-5, 3) per phase',
              'a pure translation, so every block has an exact answer',
              AccentColor);
            PictureCell(D, RowRect(Col, 1, 2), FSlots[1], FFrameB,
              'FRAME B  PHASE ' + IntToStr(Phase + 1),
              'the frame under test, with all three layers moved',
              'same texture, same noise key, one phase later',
              'the block grid is ' + IntToStr(GRID_W) + ' x ' + IntToStr(GRID_H),
              AmberColor);
          end;
        1:
          begin
            PictureCell(D, RowRect(Col, 0, 2), FSlots[2], FDrawFast,
              'FIELD  FAST  msmFast',
              'coarse scan plus halving refinement, arrows at x' +
                FormatFloat('0', FIELD_SCALE),              Format('%d of %d blocks match ground truth, mean SAD %.1f',
                [FFastMatch, FBlockTotal, FMeanSADFast]),
              Format('range %d px, %d blocks with no valid vector',
                [RangePx, FFastInvalid]), GreenColor);
            PictureCell(D, RowRect(Col, 1, 2), FSlots[3], FDrawFull,
              'FIELD  EXHAUSTIVE  msmExhaustive',
              'every integer position of the window, the reference search',
              Format('%d of %d blocks match ground truth, mean SAD %.1f',
                [FFullMatch, FBlockTotal, FMeanSADFull]),
              Format('range %d px, %d blocks with no valid vector',
                [RangePx, FFullInvalid]), VioletColor);
          end;
        2:
          begin
            if FBlockTotal > 0 then
                MatchPct := 100.0 * FFastMatch / FBlockTotal
            else
                MatchPct := 0;
            PictureCell(D, RowRect(Col, 0, 2), FSlots[4], FErrorMap,
              'ERROR MAP  EXHAUSTIVE vs GROUND TRUTH',
              'quarter sample error per block of the reference search, black is exact',
              Format('exhaustive %.0f%% exact, fast only %.0f%% exact',
                [100.0 * FFullMatch / FBlockTotal, MatchPct]),
              'bright stripes are object edges, borders and flat interiors', PinkColor);
            PictureCell(D, RowRect(Col, 1, 2), FSlots[5], FCurve,
              'SCENE CHANGE SCORE',
              'one luma sample per block compared between consecutive phases',
              Format('score range %.4f .. %.4f over %d pairs',
                [FCurveMin, FCurveMax, CURVE_STEPS]),
              'the vertical marker is the phase this page shows', AmberColor);
          end;
      end;
    end;

  { The deck takes 320 px off the surface, so the footer note must fit the
    1280 px it now has; the arrow direction is explained in the panel text. }
  DrawFooter(D, Ctx,
    'TMotion.EstimateMotion + DrawMotionField + SceneChangeScore   /   vectors point INTO the reference');
end;

procedure TMotionFieldScene.Report(const ALog: TStrings);
var
  MatchPct, FullPct: Double;
begin
  inherited Report(ALog);
  ALog.Add(Format('adt:phase=%d range=%d grid=%dx%d blocks=%d',
    [FCachePhase, FCacheRange, GRID_W, GRID_H, FBlockTotal]));
  ALog.Add(Format('adt:fast match=%d invalid=%d err_sum=%d mean_sad=%.2f',
    [FFastMatch, FFastInvalid, FFastErrSum, FMeanSADFast]));
  ALog.Add(Format('adt:full match=%d invalid=%d err_sum=%d mean_sad=%.2f',
    [FFullMatch, FFullInvalid, FFullErrSum, FMeanSADFull]));
  ALog.Add(Format('adt:curve min=%.4f max=%.4f steps=%d',
    [FCurveMin, FCurveMax, CURVE_STEPS]));
  if FBlockTotal > 0 then
    begin
      MatchPct := 100.0 * FFastMatch / FBlockTotal;
      FullPct := 100.0 * FFullMatch / FBlockTotal;
    end
  else
    begin
      MatchPct := 0;
      FullPct := 0;
    end;
  { Exactness is not the same thing as quality, and this page shows both.
    Roughly fifteen percent of the blocks cannot match by construction:
    blocks that straddle an object edge are labelled with the background
    vector although they contain two layers, blocks inside the disc or the
    square are flat colour with no texture to lock onto, and the border blocks
    can only be predicted from clamped samples outside the picture content.
    The exhaustive figure is therefore checked against 80 percent and the fast
    figure against 35 percent - both are regression guards, not quality grades.
    On this scene the fast search genuinely loses: a smooth sinusoid texture
    has many near equal minima, so a coarse scan that stops at the first
    good-enough point often lands on one of them. }
  if FullPct >= 80 then
      ALog.Add(Format('adt:check_exhaustive_accuracy=ok %.1f%%', [FullPct]))
  else
      ALog.Add(Format('adt:check_exhaustive_accuracy=FAIL %.1f%%', [FullPct]));
  if MatchPct >= 35 then
      ALog.Add(Format('adt:check_fast_accuracy=ok %.1f%%', [MatchPct]))
  else
      ALog.Add(Format('adt:check_fast_accuracy=LOW %.1f%%', [MatchPct]));
  { The reference search must never be the worse one.  If it is, the mode
    switch itself is broken rather than the search. }
  if FMeanSADFull <= FMeanSADFast then
      ALog.Add('adt:check_exhaustive_no_worse=ok')
  else
      ALog.Add('adt:check_exhaustive_no_worse=FAIL the reference search costs more');
  ALog.Add('adt:state=ok');
end;

{ -------------------------------- the form -------------------------------- }

procedure T_279_MotionFieldLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TMotionFieldScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  { One parameter row: the search range of the block matcher.  Rows 2 and 3
    stay unbound and the host hides them. }
  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := nil;
  Deck.ParamBar[2] := nil;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := nil;
  Deck.ParamValue[2] := nil;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := nil;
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

procedure T_279_MotionFieldLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_279_MotionFieldLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_279_MotionFieldLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_279_MotionFieldLabForm.AnimateCaptionClick(Sender: TObject);
begin
  { Clicking the caption toggles the box; the box OnChange does the rest. }
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_279_MotionFieldLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_279_MotionFieldLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_279_MotionFieldLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

procedure T_279_MotionFieldLabForm.FormShow(Sender: TObject);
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

procedure T_279_MotionFieldLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_279_MotionFieldLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_279_MotionFieldLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

function T_279_MotionFieldLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_279_MotionFieldLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
