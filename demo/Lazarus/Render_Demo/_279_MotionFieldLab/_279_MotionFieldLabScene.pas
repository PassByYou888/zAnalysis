unit _279_MotionFieldLabScene;
{ MOTION FIELD LAB.

  Ported from S:\Render_Demo\_279_MotionFieldLab (Delphi 13 / FMX).

  The page runs the same estimator twice over the same two frames - once with
  the fast search, once with the exhaustive search - and scores both against a
  ground truth read off the scene builder rather than assumed.  That is the
  whole point: "the vectors look plausible" is not evidence, a per block error
  against known motion is.

  A motion vector points from the current block INTO the reference frame, so
  content moving right is stored as a negative vector.  Getting that sign wrong
  made every block on the first run of the original demo look like a forty
  quarter sample failure; the comment stays here so the next reader does not
  repeat it. }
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

type
  TDemoMotionField = class(TDemoScene)
  private
    FMotion: TMotion;
    FFieldFast, FFieldFull: TMotionVectorField;
    FFrameA, FFrameB, FCurrA, FCurrB: TMRaster;
    FDrawFast, FDrawFull, FErrorMap, FCurve: TMRaster;
    FCachePhase, FCacheRange: Integer;
    FCacheValid: Boolean;
    FFastMatch, FFullMatch, FBlockTotal: Integer;
    FFastErrSum, FFullErrSum: Int64;
    FFastInvalid, FFullInvalid: Integer;
    FMeanSADFast, FMeanSADFull: Double;
    FCurveMin, FCurveMax: Double;
    FBuildMs: Single;
    procedure BuildField(const APhase: Integer; const ARange: Integer);
    procedure BuildCurve(const APhase: Integer);
    { Ground truth displacement of block (bx, by) in quarter samples plus the
      layer it was credited to. }
    procedure GroundTruth(const APhase, bx, by: Integer;
      out GX, GY, ALayer: Integer);
    function BlockIsDisc(const APhase, cx, cy: Integer): Boolean;
    function BlockIsSquare(const APhase, cx, cy: Integer): Boolean;
    procedure DrawCell(D: TDrawEngine; const R: TDERect; APic: TMRaster;
      const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
    function PhaseCount: Integer; override;
  end;

function NewMotionFieldScene: TDemoScene;

implementation

const
  FRAME_W = 320;
  FRAME_H = 240;
  CURVE_STEPS = 8;
  GRID_W = FRAME_W div 16;
  GRID_H = FRAME_H div 16;
  DISC_R = 26;
  SQUARE_HALF = 16;
  BLOCK_HALF = 8;
  PHASE_COUNT = 5;

  { A three pixel arrow would be invisible on a 320 pixel frame; three times
    keeps the background arrow readable without filling the panel with
    crossings. }
  FIELD_SCALE = 3.0;

function FramePhase(const Ctx: TDemoContext): Integer;
begin
  Result := Trunc(Ctx.Time / PHASE_PERIOD) mod PHASE_COUNT;
end;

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

constructor TDemoMotionField.Create;
var
  M: TDemoMeta;
begin
  M.FileBase := '_279_MotionFieldLab';
  M.Title := 'MOTION FIELD LAB';
  M.Subtitle := 'fast search against exhaustive search, both scored against known motion';
  M.Description := 'TMotion.EstimateMotion on the demo scene: per block vectors, ' +
    'an error map against analytically known motion, and a scene change curve.';
  inherited Create(M);

  SetLiveParamSpec(0, 'SEARCH RANGE', 4, 32, 16, ' px');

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

  FCacheValid := False;
end;

destructor TDemoMotionField.Destroy;
begin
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

function TDemoMotionField.BlockIsDisc(const APhase, cx, cy: Integer): Boolean;
var
  px, py, dx, dy, sx, sy, d: Integer;
begin
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  { The block must fit inside the disc, not merely touch it: a block whose
    centre is 14 px from the middle still has all corners inside radius 26, one
    at 20 does not.  Counting a straddling block as "the disc" would invent a
    ground truth the scene does not have. }
  d := Round(DISC_R - BLOCK_HALF * Sqrt(2.0));
  Result := Sqr(cx - dx) + Sqr(cy - dy) <= d * d;
end;

function TDemoMotionField.BlockIsSquare(const APhase, cx, cy: Integer): Boolean;
var
  px, py, dx, dy, sx, sy: Integer;
begin
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  Result := (Abs(cx - sx) <= SQUARE_HALF - BLOCK_HALF) and
    (Abs(cy - sy) <= SQUARE_HALF - BLOCK_HALF);
end;

procedure TDemoMotionField.GroundTruth(const APhase, bx, by: Integer;
  out GX, GY, ALayer: Integer);
var
  px1, py1, px2, py2: Integer;
  d1x, d1y, d2x, d2y, s1x, s1y, s2x, s2y, cx, cy: Integer;
begin
  { Displacement of every layer between the two phases, read off the scene
    builder so a change of scene speed cannot silently invalidate the truth,
    and negated because a vector points into the reference. }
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

procedure TDemoMotionField.BuildField(const APhase: Integer; const ARange: Integer);
var
  bx, by, x, y, px, py, dx, dy, sx, sy, gx, gy, layer, heat, dist: Integer;
  v: TMotionVector;
  fastMatch, fullMatch, invalidF, invalidU: Integer;
  errF, errU: Int64;
  sumF, sumU: Int64;
  Watch: Single;
begin
  Watch := PerfMs;

  { ---- the two frames ---- }
  SceneParams(APhase, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameA, px, py, dx, dy, sx, sy, 3);
  SceneParams(APhase + 1, px, py, dx, dy, sx, sy);
  BuildSceneFrame(FFrameB, px, py, dx, dy, sx, sy, 3);

  { SearchRange is a Byte property, so the live value is clamped into the
    property's own domain instead of being trusted. }
  FMotion.SearchRange := Byte(ARange);
  FMotion.MVUnit := mvuQuarterPel;
  FMotion.Partition := mop16x16;
  FMotion.UsePredictors := True;
  FMotion.SubPelRefine := True;
  FMotion.EarlyExit := True;

  FMotion.SearchMode := msmFast;
  if not FMotion.EstimateMotion(FFrameA, FFrameB, nil, FFieldFast) then
      raise Exception.Create('TMotion.EstimateMotion failed for the fast search');

  { Exhaustive search: same frames, same settings, only the mode differs. }
  FMotion.SearchMode := msmExhaustive;
  if not FMotion.EstimateMotion(FFrameA, FFrameB, nil, FFieldFull) then
      raise Exception.Create('TMotion.EstimateMotion failed for the exhaustive search');

  FBlockTotal := FFieldFast.BlockWidth * FFieldFast.BlockHeight;
  fastMatch := 0;
  fullMatch := 0;
  invalidF := 0;
  invalidU := 0;
  errF := 0;
  errU := 0;
  sumF := 0;
  sumU := 0;

  { ---- score both fields against the truth, build the heat map ---- }
  FErrorMap.SetSize(FRAME_W, FRAME_H);
  FErrorMap.ReadyBits;
  FErrorMap.FillRect(0, 0, FRAME_W, FRAME_H, RColor(6, 8, 10, 255));
  for by := 0 to GRID_H - 1 do
    for bx := 0 to GRID_W - 1 do
      begin
        GroundTruth(APhase, bx, by, gx, gy, layer);

        v := FFieldFast[bx, by];
        { One quarter sample of slack: an estimator cannot beat its own
          quantisation, but it can be expected to hit it. }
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

        { Heat comes from the exhaustive field, not the fast one: the fast field
          is wrong by several pixels in a large fraction of blocks here, so its
          map saturates into one red rectangle and stops being readable. }
        dist := Abs(FFieldFull[bx, by].X - gx) + Abs(FFieldFull[bx, by].Y - gy);
        heat := dist * 32;
        if heat > 255 then
            heat := 255;
        FErrorMap.FillRect(bx * 16, by * 16, bx * 16 + 16, by * 16 + 16,
          RColor(heat, heat div 6, heat div 16, 255));
      end;
  for bx := 0 to GRID_W do
      FErrorMap.FillRect(bx * 16, 0, bx * 16 + 1, FRAME_H, RColor($2A, $36, $46, 255));
  for by := 0 to GRID_H do
      FErrorMap.FillRect(0, by * 16, FRAME_W, by * 16 + 1, RColor($2A, $36, $46, 255));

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

  { ---- the two field pictures drawn over frame B ---- }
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
  FMotion.DrawMotionField(FFieldFast, FDrawFast, RColor($33, $CC, $FF, 255),
    FIELD_SCALE, True);
  FMotion.DrawMotionField(FFieldFull, FDrawFull, RColor($66, $E2, $8F, 255),
    FIELD_SCALE, True);

  BuildCurve(APhase);

  FCachePhase := APhase;
  FCacheRange := ARange;
  FCacheValid := True;
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoMotionField.BuildCurve(const APhase: Integer);
var
  step, px, py, dx, dy, sx, sy, x0, y0, prevX, prevY, i, yy: Integer;
  t: Double;
  score, lo, hi: Double;
  Scores: array [0 .. CURVE_STEPS - 1] of Double;
begin
  { SceneChangeScore is one luma sample per block per phase pair, so the curve
    is cheap: no estimation runs here, only the scene builder. }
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

      { The polyline is one filled column per horizontal step, three pixels
        tall, not a line primitive: a one pixel line disappears when the 320 x
        240 raster is scaled into its page cell.  An earlier version of the
        original demo recomputed both endpoints from the same index, so every
        segment had zero length and only the dots were visible. }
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

procedure TDemoMotionField.DrawCell(D: TDrawEngine; const R: TDERect;
  APic: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor);
var
  Arena, PicSrc, PicDst: TDERect;
  M, X0, Y0, W: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), Accent);
  W := R[1, 0] - R[0, 0] - 24;

  { Short captions by construction: DrawText does not clip, and a line that
    reaches the panel border is unreadable in a screenshot. }
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, W, ATitle, 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, W, ANote, 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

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

procedure TDemoMotionField.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, RangePx, Col, Row, Idx: Integer;
  Body, CellR: TDERect;
  ColW, RowH, Gap, X, Y: Single;
  MatchPct, FullPct: Double;
begin
  RangePx := Round(Ctx.LiveParam[0]);
  if RangePx < 4 then
      RangePx := 4;
  if RangePx > 32 then
      RangePx := 32;
  Phase := FramePhase(Ctx);
  if (not FCacheValid) or (Phase <> FCachePhase) or (RangePx <> FCacheRange) then
      BuildField(Phase, RangePx);

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  VECTOR FIELD', 'Motion Field Lab',
    'fast search versus exhaustive search, both scored against known motion');

  Body := RectV2(62, 232, Ctx.Width - 62, Ctx.Height - 92);
  Gap := 14;
  ColW := (Body[1, 0] - Body[0, 0] - 2 * Gap) / 3;
  RowH := (Body[1, 1] - Body[0, 1] - Gap) / 2;

  if FBlockTotal > 0 then
    begin
      FullPct := 100.0 * FFullMatch / FBlockTotal;
      MatchPct := 100.0 * FFastMatch / FBlockTotal;
    end
  else
    begin
      FullPct := 0;
      MatchPct := 0;
    end;

  for Col := 0 to 2 do
    for Row := 0 to 1 do
      begin
        X := Body[0, 0] + Col * (ColW + Gap);
        Y := Body[0, 1] + Row * (RowH + Gap);
        CellR := RectV2(X, Y, X + ColW, Y + RowH);
        Idx := Col * 2 + Row;
        case Idx of
          0:
            DrawCell(D, CellR, FFrameA, 'FRAME A  PHASE ' + IntToStr(Phase),
              'reference: everything is matched against this',
              'camera (3,2), disc (7,4), square (-5,3)',
              'a pure translation: every block has an answer', AccentColor);
          1:
            DrawCell(D, CellR, FFrameB, 'FRAME B  PHASE ' + IntToStr(Phase + 1),
              'the frame under test, all layers moved',
              'same texture, same noise key, one phase later',
              'the block grid is ' + IntToStr(GRID_W) + ' x ' + IntToStr(GRID_H),
              AmberColor);
          2:
            DrawCell(D, CellR, FDrawFast, 'FIELD  FAST  msmFast',
              'coarse scan plus halving refinement',
              Format('%d of %d match truth, mean SAD %.1f',
              [FFastMatch, FBlockTotal, FMeanSADFast]),
              Format('range %d px, %d blocks without a vector',
              [RangePx, FFastInvalid]), GreenColor);
          3:
            DrawCell(D, CellR, FDrawFull, 'FIELD  EXHAUSTIVE',
              'every integer position, the reference search',
              Format('%d of %d match truth, mean SAD %.1f',
              [FFullMatch, FBlockTotal, FMeanSADFull]),
              Format('range %d px, %d blocks without a vector',
              [RangePx, FFullInvalid]), VioletColor);
          4:
            DrawCell(D, CellR, FErrorMap, 'ERROR MAP vs TRUTH',
              'quarter sample error per block, black is exact',
              Format('exhaustive %.0f%% exact, fast %.0f%%', [FullPct, MatchPct]),
              'bright: edges, borders, flat interiors', PinkColor);
          else
            DrawCell(D, CellR, FCurve, 'SCENE CHANGE SCORE',
              'one luma sample per block, consecutive phases',
              Format('range %.4f .. %.4f over %d pairs',
              [FCurveMin, FCurveMax, CURVE_STEPS]),
              'the vertical marker is the phase shown', AmberColor);
        end;
      end;

  DrawFooter(D, Ctx,
    'TMotion.EstimateMotion + DrawMotionField + SceneChangeScore   /   ' +
    'vectors point into the reference frame');
end;

procedure TDemoMotionField.Report(const ALog: TStrings);
var
  MatchPct, FullPct: Double;
begin
  ALog.Add(Format('field: phase=%d range=%d grid=%dx%d blocks=%d',
    [FCachePhase, FCacheRange, GRID_W, GRID_H, FBlockTotal]));
  ALog.Add(Format('field.fast: match=%d invalid=%d err_sum=%d mean_sad=%.2f',
    [FFastMatch, FFastInvalid, FFastErrSum, FMeanSADFast]));
  ALog.Add(Format('field.full: match=%d invalid=%d err_sum=%d mean_sad=%.2f',
    [FFullMatch, FFullInvalid, FFullErrSum, FMeanSADFull]));
  ALog.Add(Format('field.curve: min=%.4f max=%.4f steps=%d build_ms=%.1f',
    [FCurveMin, FCurveMax, CURVE_STEPS, FBuildMs]));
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
  { Roughly fifteen percent of the blocks cannot match by construction: blocks
    that straddle an object edge carry the background vector although they hold
    two layers, blocks inside the disc or square are flat colour with no texture
    to lock onto, and border blocks can only be predicted from clamped samples.
    The thresholds are regression guards, not quality grades. }
  if FullPct >= 80 then
      ALog.Add(Format('field.check_exhaustive_accuracy=ok %.1f%%', [FullPct]))
  else
      ALog.Add(Format('field.check_exhaustive_accuracy=FAIL %.1f%%', [FullPct]));
  if MatchPct >= 35 then
      ALog.Add(Format('field.check_fast_accuracy=ok %.1f%%', [MatchPct]))
  else
      ALog.Add(Format('field.check_fast_accuracy=LOW %.1f%%', [MatchPct]));
  { The reference search must never be the worse one; if it is, the mode switch
    is broken rather than the search. }
  if FMeanSADFull <= FMeanSADFast then
      ALog.Add('field.check_exhaustive_no_worse=ok')
  else
      ALog.Add('field.check_exhaustive_no_worse=FAIL the reference search costs more');
end;

function TDemoMotionField.PhaseCount: Integer;
begin
  Result := PHASE_COUNT;
end;

function NewMotionFieldScene: TDemoScene;
begin
  Result := TDemoMotionField.Create;
end;

end.
