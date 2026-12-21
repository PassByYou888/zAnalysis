unit _280_MotionTrackLabScene;
{ MOTION TRACK LAB.

  Ported from S:\Render_Demo\_280_MotionTrackLab (Delphi 13 / FMX).

  The clip is five phases of the synthetic scene.  Every phase is turned into a
  foreground mask (residual against a background model, threshold, closing,
  opening, connected pools), the pools become detections, and the detections of
  consecutive phases are associated by a gated nearest prediction.  The page then
  checks the only thing that really matters: the longest track has to be the
  disc, and its displacement has to equal the scene's own motion.  A tracker that
  looks pretty but swaps identities fails that check. }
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
  { The clip is five phases long; the arrays are sized for eight so a longer
    clip needs one constant changed, not a new unit. }
  MAX_PHASE = 8;
  CLIP_PHASES = 5;
  { Detections kept per phase; six leaves room for specks a low threshold
    creates without pricing every paint. }
  MAX_DET = 6;
  MAX_TRACK = 12;
  { Pools examined per phase.  The cap is stated on the page and in the log, so
    a reader can tell a truncated count from a real one. }
  POOL_CAP = 64;

type
  TTrackPoint = record
    Valid: Boolean;
    X, Y: Integer;
  end;

  TTrack = record
    ID, Hits, Misses: Integer;
    PathPx, CostSum, VX, VY: Single;
    LastX, LastY: Integer;
    P: array [0 .. MAX_PHASE - 1] of TTrackPoint;
  end;

  TDetection = record
    X, Y, W, H, Area, TrackID: Integer;
    Cost: Single;
  end;

  TDemoMotionTrack = class(TDemoScene)
  private
    FFrame, FMaskView: array [0 .. MAX_PHASE - 1] of TMRaster;
    FBgModel: TMRaster;
    FDiffPlane: TMorphomatics;
    FMaskRaw, FMaskClosed, FMaskClean: TMorphologyBinaryzation;
    FKernel, FPoolMask: TMorphologyBinaryzation;
    FSeg: TMorphologySegmentation;
    FDet: array [0 .. MAX_PHASE - 1] of array [0 .. MAX_DET - 1] of TDetection;
    FDetCount, FPoolsTotal, FMaskPx: array [0 .. MAX_PHASE - 1] of Integer;
    FCostPhase: array [0 .. MAX_PHASE - 1] of Single;
    FTracks: array [0 .. MAX_TRACK - 1] of TTrack;
    FTrackCount, FMatchPairs: Integer;
    FCostSum, FCostMax: Single;
    FBuildMs, FTrackMs: Single;
    FClipThreshold, FClipMinArea, FTrackGate: Single;
    FClipValid, FTrackValid: Boolean;
    FCheckDx, FCheckDy, FExpectDx, FExpectDy: Integer;
    FCheckOk: Boolean;
    FBestTrack: Integer;
    procedure BuildClip(const AThreshold, AMinArea: Single);
    procedure BuildTracks(const AGate: Single);
    function DrawPictureCellRect(D: TDrawEngine; const R: TDERect; ARaster: TMRaster;
      const ATitle, ANote, AFoot1, AFoot2: string; Accent: TDEColor): TDERect;
    procedure DrawOverlay(D: TDrawEngine; const PictureRect: TDERect;
      const APhase: Integer);
    procedure DrawTrails(D: TDrawEngine; const R: TDERect; const APhase: Integer);
    procedure DrawAssociation(D: TDrawEngine; const R: TDERect; const APhase: Integer);
    procedure DrawTrackTable(D: TDrawEngine; const R: TDERect);
    procedure DrawPhaseChart(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
    function PhaseCount: Integer; override;
  end;

function NewMotionTrackScene: TDemoScene;

implementation

const
  FRAME_W = 320;
  FRAME_H = 240;

{ Palette for pools and tracks, built through RColor so it does not depend on
  the packed byte order of the host. }
function TrackColor(AIndex: Integer): TDEColor;
begin
  case AIndex mod 8 of
    0: Result := C(0.20, 0.80, 1.00, 1);
    1: Result := C(1.00, 0.62, 0.20, 1);
    2: Result := C(0.40, 0.89, 0.56, 1);
    3: Result := C(0.43, 0.60, 1.00, 1);
    4: Result := C(0.69, 0.55, 1.00, 1);
    5: Result := C(0.31, 0.82, 0.90, 1);
    6: Result := C(0.95, 0.89, 0.29, 1);
    else Result := C(0.87, 0.87, 0.87, 1);
  end;
end;

function TrackRColor(AIndex: Integer): TRColor;
begin
  case AIndex mod 8 of
    0: Result := RColor($33, $CC, $FF, 255);
    1: Result := RColor($FF, $9F, $33, 255);
    2: Result := RColor($66, $E2, $8F, 255);
    3: Result := RColor($6E, $9A, $FF, 255);
    4: Result := RColor($B0, $8C, $FF, 255);
    5: Result := RColor($4F, $D2, $E6, 255);
    6: Result := RColor($F2, $E2, $4B, 255);
    else Result := RColor($DD, $DD, $DD, 255);
  end;
end;

{ Explicit sign prefixes: a plus flag in Format is unreliable across compilers
  and the text renderer can drop a leading sign, so the sign is built by hand. }
function SignedInt(AValue: Integer): string;
begin
  if AValue >= 0 then
      Result := '+' + IntToStr(AValue)
  else
      Result := IntToStr(AValue);
end;

function Signed1(AValue: Single): string;
begin
  if AValue >= 0 then
      Result := '+' + Format('%.1f', [AValue])
  else
      Result := Format('%.1f', [AValue]);
end;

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

constructor TDemoMotionTrack.Create;
var
  I, P: Integer;
  M: TDemoMeta;
begin
  M.FileBase := '_280_MotionTrackLab';
  M.Title := 'MOTION TRACK LAB';
  M.Subtitle := 'detections in every phase, then prediction, gating and identity';
  M.Description := 'Morphology pools reduced to points, associated phase to phase ' +
    'by a gated nearest prediction; tracks carry an ID, a path and a velocity.';
  inherited Create(M);

  { Param 0 thresholds the residual in the 0..1 domain of TMorphomatics, so
    0.060 is about 15 luma levels.  Param 1 is the association gate in pixels
    and must stay above the per phase step of the fastest object (8.06 px for
    the disc).  Param 2 drops pools smaller than that many pixels. }
  SetLiveParamSpec(0, 'MASK THRESHOLD', 0.004, 0.20, 0.060, '');
  SetLiveParamSpec(1, 'TRACK GATE', 8, 80, 30, ' px');
  SetLiveParamSpec(2, 'MIN SEGMENT', 0, 400, 40, ' px');

  for I := 0 to MAX_PHASE - 1 do
    begin
      FFrame[I] := TMRaster.Create;
      FFrame[I].SetSize(FRAME_W, FRAME_H, RColor(0, 0, 0, 255));
      FMaskView[I] := TMRaster.Create;
      FMaskView[I].SetSize(FRAME_W, FRAME_H, RColor(0, 0, 0, 255));
    end;

  FBgModel := TMRaster.Create;
  FBgModel.SetSize(FRAME_W, FRAME_H, RColor(0, 0, 0, 255));

  FDiffPlane := TMorphomatics.Create;
  FDiffPlane.SetSize(FRAME_W, FRAME_H, 0);
  FMaskRaw := TMorphologyBinaryzation.Create;
  FMaskClosed := TMorphologyBinaryzation.Create;
  FMaskClean := TMorphologyBinaryzation.Create;
  FKernel := TMorphologyBinaryzation.Create;
  FPoolMask := TMorphologyBinaryzation.Create;
  FPoolMask.SetSize(FRAME_W, FRAME_H, False);

  for P := 0 to MAX_PHASE - 1 do
    begin
      FDetCount[P] := 0;
      FPoolsTotal[P] := 0;
      FMaskPx[P] := 0;
      FCostPhase[P] := 0;
    end;
  FTrackCount := 0;
  FBestTrack := -1;
  FClipValid := False;
  FTrackValid := False;
end;

destructor TDemoMotionTrack.Destroy;
var
  I: Integer;
begin
  DisposeObject(FSeg);
  DisposeObject(FPoolMask);
  DisposeObject(FKernel);
  DisposeObject(FMaskClean);
  DisposeObject(FMaskClosed);
  DisposeObject(FMaskRaw);
  DisposeObject(FDiffPlane);
  DisposeObject(FBgModel);
  for I := 0 to MAX_PHASE - 1 do
    begin
      DisposeObject(FMaskView[I]);
      DisposeObject(FFrame[I]);
    end;
  inherited Destroy;
end;

procedure TDemoMotionTrack.BuildClip(const AThreshold, AMinArea: Single);
var
  P, I, K, x, y, px, py, dx, dy, sx, sy, d, cap: Integer;
  tmp: TMorphologyBinaryzation;
  Areas: array [0 .. POOL_CAP - 1] of Integer;
  Boxes: array [0 .. POOL_CAP - 1] of TRectV2;
  Order: array [0 .. POOL_CAP - 1] of Integer;
  SwapI, BestI, BestA, TmpA: Integer;
  Watch: Single;
begin
  Watch := PerfMs;

  for P := 0 to CLIP_PHASES - 1 do
    begin
      { Phase frame and a background model of the same phase.  The model carries
        the same texture noise, keyed on texture coordinates, and no objects, so
        the residual holds the objects and nothing else. }
      SceneParams(P, px, py, dx, dy, sx, sy);
      BuildSceneFrame(FFrame[P], px, py, dx, dy, sx, sy, 3);
      BuildSceneFrame(FBgModel, px, py, -120, -120, 420, 120, 3);

      { ---- residual plane ---- }
      for y := 0 to FRAME_H - 1 do
        for x := 0 to FRAME_W - 1 do
          begin
            d := RColorDistanceMax(FFrame[P][x, y], FBgModel[x, y]);
            FDiffPlane[x, y] := d / 255.0;
          end;

      tmp := FDiffPlane.Binarization(AThreshold);
      try
        FMaskRaw.Assign(tmp);
      finally
        DisposeObject(tmp);
      end;

      { Closing fills the pinholes a highlight leaves behind, the opening
        removes anything thinner than the kernel. }
      FKernel.SetConvolutionSize(5, 5, True);
      FMaskRaw.Closing(FKernel, FMaskClosed);
      FMaskClosed.Opening(FKernel, FMaskClean);
      FMaskPx[P] := FMaskClean.ValueSum(True);

      { ---- pools ---- }
      DisposeObject(FSeg);
      FSeg := FMaskClean.BuildMorphologySegmentation;
      FSeg.RemoveNoise(Round(AMinArea));
      FPoolsTotal[P] := FSeg.Count;

      cap := Min(FSeg.Count, POOL_CAP);
      for I := 0 to cap - 1 do
        begin
          FPoolMask.SetSize(FRAME_W, FRAME_H, False);
          FSeg.Items[I].FillToBinaryzation(FPoolMask);
          Areas[I] := FPoolMask.ValueSum(True);
          Boxes[I] := FSeg.Items[I].BoundsRectV2;
          Order[I] := I;
        end;

      { Largest first: a selection sort over at most 64 entries is cheaper to
        read than a callback sort, and it runs five times per rebuild. }
      for I := 0 to cap - 1 do
        begin
          BestI := I;
          BestA := Areas[I];
          for K := I + 1 to cap - 1 do
            if Areas[K] > BestA then
              begin
                BestA := Areas[K];
                BestI := K;
              end;
          if BestI <> I then
            begin
              SwapI := Order[I];
              Order[I] := Order[BestI];
              Order[BestI] := SwapI;
              TmpA := Areas[I];
              Areas[I] := Areas[BestI];
              Areas[BestI] := TmpA;
            end;
        end;

      FDetCount[P] := Min(cap, MAX_DET);
      for I := 0 to FDetCount[P] - 1 do
        begin
          FDet[P][I].Area := Areas[I];
          FDet[P][I].X := Round((Boxes[Order[I]][0, 0] + Boxes[Order[I]][1, 0]) * 0.5);
          FDet[P][I].Y := Round((Boxes[Order[I]][0, 1] + Boxes[Order[I]][1, 1]) * 0.5);
          FDet[P][I].W := Round(Boxes[Order[I]][1, 0] - Boxes[Order[I]][0, 0]);
          FDet[P][I].H := Round(Boxes[Order[I]][1, 1] - Boxes[Order[I]][0, 1]);
          FDet[P][I].TrackID := -1;
          FDet[P][I].Cost := 0;
        end;

      { ---- mask view, one colour per pool ---- }
      FMaskView[P].SetSize(FRAME_W, FRAME_H);
      FMaskView[P].ReadyBits;
      FMaskView[P].FillRect(0, 0, FRAME_W, FRAME_H, RColor(8, 12, 18, 255));
      for I := 0 to Min(FSeg.Count, POOL_CAP) - 1 do
          FSeg.Items[I].DrawTo(FMaskView[P], TrackRColor(I));
    end;

  FClipThreshold := AThreshold;
  FClipMinArea := AMinArea;
  FClipValid := True;
  FTrackValid := False;
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoMotionTrack.BuildTracks(const AGate: Single);
var
  P, T, D, BestT, BestD: Integer;
  BestCost, C, Ex, Ey, Dist: Single;
  TrackOK: array [0 .. MAX_TRACK - 1] of Boolean;
  DetOK: array [0 .. MAX_DET - 1] of Boolean;
  Pairs: Integer;
  CostTotal, MaxCost: Single;
  First: TTrackPoint;
  Watch: Single;

  { One place for the creation rules: first hit, velocity unknown. }
  procedure AddTrack(const ADet: TDetection; const APhase: Integer);
  var
    ID: Integer;
  begin
    if FTrackCount >= MAX_TRACK then
        Exit;
    ID := FTrackCount;
    Inc(FTrackCount);
    FillChar(FTracks[ID], SizeOf(FTracks[ID]), 0);
    FTracks[ID].ID := ID;
    FTracks[ID].Hits := 1;
    FTracks[ID].P[APhase].Valid := True;
    FTracks[ID].P[APhase].X := ADet.X;
    FTracks[ID].P[APhase].Y := ADet.Y;
    FTracks[ID].LastX := ADet.X;
    FTracks[ID].LastY := ADet.Y;
  end;

  function PredictX(const ATrack: TTrack): Single;
  begin
    Result := ATrack.LastX + ATrack.VX;
  end;

  function PredictY(const ATrack: TTrack): Single;
  begin
    Result := ATrack.LastY + ATrack.VY;
  end;

  function FirstValid(const ATrack: TTrack): TTrackPoint;
  var
    K: Integer;
  begin
    Result.Valid := False;
    Result.X := 0;
    Result.Y := 0;
    for K := 0 to MAX_PHASE - 1 do
      if ATrack.P[K].Valid then
        begin
          Result := ATrack.P[K];
          Exit;
        end;
  end;

begin
  Watch := PerfMs;
  FTrackCount := 0;
  FMatchPairs := 0;
  FCostSum := 0;
  FCostMax := 0;
  FBestTrack := -1;
  for P := 0 to MAX_PHASE - 1 do
      FCostPhase[P] := 0;
  if not FClipValid then
      Exit;

  { Phase 0 cannot predict anything, so every detection becomes a track. }
  for D := 0 to FDetCount[0] - 1 do
    begin
      AddTrack(FDet[0][D], 0);
      FDet[0][D].TrackID := FTrackCount - 1;
    end;

  for P := 1 to CLIP_PHASES - 1 do
    begin
      for T := 0 to FTrackCount - 1 do
          TrackOK[T] := FTracks[T].Misses <= 1;
      for D := 0 to FDetCount[P] - 1 do
        begin
          DetOK[D] := True;
          FDet[P][D].TrackID := -1;
          FDet[P][D].Cost := 0;
        end;

      { Greedy global nearest first: take the cheapest pair still inside the
        gate, then repeat.  A Hungarian assignment would only help when two
        objects sit closer to one prediction than the gate allows, which this
        scene never does. }
      Pairs := 0;
      CostTotal := 0;
      MaxCost := 0;
      while True do
        begin
          BestCost := AGate;
          BestT := -1;
          BestD := -1;
          for T := 0 to FTrackCount - 1 do
            if TrackOK[T] then
              for D := 0 to FDetCount[P] - 1 do
                if DetOK[D] then
                  begin
                    Ex := PredictX(FTracks[T]) - FDet[P][D].X;
                    Ey := PredictY(FTracks[T]) - FDet[P][D].Y;
                    C := Sqrt(Ex * Ex + Ey * Ey);
                    if C <= BestCost then
                      begin
                        BestCost := C;
                        BestT := T;
                        BestD := D;
                      end;
                  end;
          if (BestT < 0) or (BestD < 0) then
              Break;

          { The velocity is a running average: one step of a moving object is a
            measurement, not a velocity. }
          Ex := FDet[P][BestD].X - FTracks[BestT].LastX;
          Ey := FDet[P][BestD].Y - FTracks[BestT].LastY;
          Dist := Sqrt(Ex * Ex + Ey * Ey);
          if FTracks[BestT].Hits = 1 then
            begin
              FTracks[BestT].VX := Ex;
              FTracks[BestT].VY := Ey;
            end
          else
            begin
              FTracks[BestT].VX := (FTracks[BestT].VX + Ex) * 0.5;
              FTracks[BestT].VY := (FTracks[BestT].VY + Ey) * 0.5;
            end;
          FTracks[BestT].PathPx := FTracks[BestT].PathPx + Dist;
          FTracks[BestT].CostSum := FTracks[BestT].CostSum + BestCost;
          FTracks[BestT].Misses := 0;
          Inc(FTracks[BestT].Hits);
          FTracks[BestT].LastX := FDet[P][BestD].X;
          FTracks[BestT].LastY := FDet[P][BestD].Y;
          FTracks[BestT].P[P].Valid := True;
          FTracks[BestT].P[P].X := FDet[P][BestD].X;
          FTracks[BestT].P[P].Y := FDet[P][BestD].Y;

          FDet[P][BestD].TrackID := BestT;
          FDet[P][BestD].Cost := BestCost;
          TrackOK[BestT] := False;
          DetOK[BestD] := False;
          Inc(Pairs);
          CostTotal := CostTotal + BestCost;
          if BestCost > MaxCost then
              MaxCost := BestCost;
        end;

      { Leftover detections are new objects, leftover tracks only age. }
      for D := 0 to FDetCount[P] - 1 do
        if DetOK[D] then
          begin
            AddTrack(FDet[P][D], P);
            if FTrackCount > 0 then
                FDet[P][D].TrackID := FTrackCount - 1;
          end;
      for T := 0 to FTrackCount - 1 do
        if TrackOK[T] then
            Inc(FTracks[T].Misses);

      Inc(FMatchPairs, Pairs);
      FCostSum := FCostSum + CostTotal;
      if MaxCost > FCostMax then
          FCostMax := MaxCost;
      if Pairs > 0 then
          FCostPhase[P] := CostTotal / Pairs;
    end;

  { The longest track is the disc.  Its displacement over the clip is the
    analytic statement that the association kept one identity. }
  FExpectDx := 7 * (CLIP_PHASES - 1);
  FExpectDy := 4 * (CLIP_PHASES - 1);
  FCheckDx := 0;
  FCheckDy := 0;
  FCheckOk := False;
  for T := 0 to FTrackCount - 1 do
    if (FBestTrack < 0) or (FTracks[T].PathPx > FTracks[FBestTrack].PathPx) then
        FBestTrack := T;
  if FBestTrack >= 0 then
    begin
      First := FirstValid(FTracks[FBestTrack]);
      FCheckDx := FTracks[FBestTrack].LastX - First.X;
      FCheckDy := FTracks[FBestTrack].LastY - First.Y;
      FCheckOk := (Abs(FCheckDx - FExpectDx) <= 6) and
        (Abs(FCheckDy - FExpectDy) <= 6) and (FTracks[FBestTrack].Hits >= 4);
    end;

  FTrackGate := AGate;
  FTrackValid := True;
  FTrackMs := PerfMs - Watch;
end;

{ ------------------------------- page parts -------------------------------- }

function TDemoMotionTrack.DrawPictureCellRect(D: TDrawEngine; const R: TDERect;
  ARaster: TMRaster; const ATitle, ANote, AFoot1, AFoot2: string;
  Accent: TDEColor): TDERect;
var
  Arena, PicSrc: TDERect;
  M, X0, Y0, W: Single;
begin
  { Same cell as the sibling motion demos, but the picture rectangle is
    returned so the caller can draw detections on top of it. }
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

procedure TDemoMotionTrack.DrawOverlay(D: TDrawEngine; const PictureRect: TDERect;
  const APhase: Integer);
var
  I: Integer;
  S, PX, PY, Radius: Single;
  Col: TDEColor;
begin
  S := (PictureRect[1, 0] - PictureRect[0, 0]) / FRAME_W;
  for I := 0 to FDetCount[APhase] - 1 do
    begin
      PX := PictureRect[0, 0] + FDet[APhase][I].X * S;
      PY := PictureRect[0, 1] + FDet[APhase][I].Y * S;
      if FDet[APhase][I].TrackID >= 0 then
          Col := TrackColor(FDet[APhase][I].TrackID)
      else
          Col := C(1, 1, 1, 0.55);
      { The ring is the pool's half box plus a margin, so a reader can tell a
        big pool from a speck without reading numbers. }
      Radius := Max(6.0, Max(FDet[APhase][I].W, FDet[APhase][I].H) * S * 0.5 + 4);
      D.DrawEllipse(Vec2(PX, PY), Radius, Col);
      if FDet[APhase][I].TrackID >= 0 then
          TextAt(D, PX + Radius + 3, PY - 8, 60,
            'T' + IntToStr(FDet[APhase][I].TrackID + 1), 11, Col)
      else
          TextAt(D, PX + Radius + 3, PY - 8, 60, '?', 11, Col);
    end;
end;

procedure TDemoMotionTrack.DrawTrails(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
var
  T, K, Last: Integer;
  Arena: TDERect;
  S, X0, Y0, PX, PY, QX, QY: Single;
  Col: TDEColor;
  Any: Boolean;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), PinkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24,
    'TRACK TRAILS', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    'every phase position per track, joined in order', 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  S := Min((Arena[1, 0] - Arena[0, 0]) / FRAME_W,
    (Arena[1, 1] - Arena[0, 1]) / FRAME_H);
  X0 := Arena[0, 0] + ((Arena[1, 0] - Arena[0, 0]) - FRAME_W * S) * 0.5;
  Y0 := Arena[0, 1] + ((Arena[1, 1] - Arena[0, 1]) - FRAME_H * S) * 0.5;

  Any := False;
  for T := 0 to FTrackCount - 1 do
    begin
      Col := TrackColor(T);
      Last := -1;
      for K := 0 to CLIP_PHASES - 1 do
        if FTracks[T].P[K].Valid then
          begin
            PX := X0 + FTracks[T].P[K].X * S;
            PY := Y0 + FTracks[T].P[K].Y * S;
            if Last >= 0 then
              begin
                QX := X0 + FTracks[T].P[Last].X * S;
                QY := Y0 + FTracks[T].P[Last].Y * S;
                D.DrawLine(Vec2(QX, QY), Vec2(PX, PY), Col, 2.0);
              end;
            D.FillBox(RectV2(PX - 2, PY - 2, PX + 2, PY + 2), Col);
            Last := K;
            Any := True;
          end;
      if Last >= 0 then
        begin
          PX := X0 + FTracks[T].P[Last].X * S;
          PY := Y0 + FTracks[T].P[Last].Y * S;
          D.DrawEllipse(Vec2(PX, PY), 7, Col);
          TextAt(D, PX + 9, PY - 8, 60, 'T' + IntToStr(T + 1), 11, Col);
        end;
    end;

  if not Any then
      TextCenter(D, Arena, 'NO TRACKS AT THIS GATE', 13, MutedColor);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('%d tracks, %d detections in phase %d',
    [FTrackCount, FDetCount[APhase], APhase + 1]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
    Format('gate %.0f px  /  frame %d x %d', [FTrackGate, FRAME_W, FRAME_H]),
    10, PinkColor);
end;

procedure TDemoMotionTrack.DrawAssociation(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
var
  Arena: TDERect;
  S, X0, Y0, PX, PY, QX, QY, MX, MY: Single;
  I, Prev, Track, AP: Integer;
  Col: TDEColor;
  MeanCost: Single;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AmberColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24,
    'ASSOCIATION', 14, InkColor);
  { Phase 0 has no transition behind it, so the panel shows 1 -> 2 there. }
  AP := Max(1, APhase);
  Prev := AP - 1;
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    Format('phase %d prediction -> phase %d detection', [Prev + 1, AP + 1]),
    10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  S := Min((Arena[1, 0] - Arena[0, 0]) / FRAME_W,
    (Arena[1, 1] - Arena[0, 1]) / FRAME_H);
  X0 := Arena[0, 0] + ((Arena[1, 0] - Arena[0, 0]) - FRAME_W * S) * 0.5;
  Y0 := Arena[0, 1] + ((Arena[1, 1] - Arena[0, 1]) - FRAME_H * S) * 0.5;

  for I := 0 to FDetCount[AP] - 1 do
    begin
      QX := X0 + FDet[AP][I].X * S;
      QY := Y0 + FDet[AP][I].Y * S;
      Track := FDet[AP][I].TrackID;
      if Track < 0 then
        begin
          D.DrawEllipse(Vec2(QX, QY), 6, C(1, 1, 1, 0.6));
          TextAt(D, QX + 8, QY - 8, 60, 'NEW', 10, C(1, 1, 1, 0.6));
          Continue;
        end;
      Col := TrackColor(Track);
      { The prediction is the newest hit minus one velocity step, hollow because
        it is an estimate, while the square is the measurement. }
      PX := X0 + (FTracks[Track].LastX - FTracks[Track].VX) * S;
      PY := Y0 + (FTracks[Track].LastY - FTracks[Track].VY) * S;
      D.DrawEllipse(Vec2(PX, PY), 5, Col);
      D.DrawLine(Vec2(PX, PY), Vec2(QX, QY), Col, 1.5);
      D.FillBox(RectV2(QX - 3, QY - 3, QX + 3, QY + 3), Col);
      MX := (PX + QX) * 0.5;
      MY := (PY + QY) * 0.5;
      TextAt(D, MX + 4, MY - 14, 50, Format('%.1f', [FDet[AP][I].Cost]), 10, Col);
    end;

  if FDetCount[AP] = 0 then
      TextCenter(D, Arena, 'NO DETECTIONS IN THIS PHASE', 12, MutedColor);

  { The gate as a circle around the newest hit of the longest track is the one
    graphic that makes the parameter's meaning obvious. }
  if FBestTrack >= 0 then
    begin
      PX := X0 + FTracks[FBestTrack].LastX * S;
      PY := Y0 + FTracks[FBestTrack].LastY * S;
      D.DrawEllipse(Vec2(PX, PY), FTrackGate * S, C(0.55, 0.65, 0.8, 0.35));
      TextAt(D, PX + FTrackGate * S + 4, PY - 8, 60, 'GATE', 10, MutedColor);
    end;

  if FMatchPairs > 0 then
      MeanCost := FCostSum / FMatchPairs
  else
      MeanCost := 0;
  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('%d pairs, mean %.2f px, worst %.2f px',
    [FMatchPairs, MeanCost, FCostMax]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
    'ring = prediction, square = detection', 10, AmberColor);
end;

procedure TDemoMotionTrack.DrawTrackTable(D: TDrawEngine; const R: TDERect);
var
  T, Row: Integer;
  Y: Single;
  Col: TDEColor;
  State: string;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), GreenColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24,
    'TRACK TABLE', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    'id, hits, path in px, last velocity, state', 10, MutedColor);

  Y := R[0, 1] + 50;
  TextAt(D, R[0, 0] + 12, Y, R[1, 0] - R[0, 0] - 24,
    'TRACK  HITS  PATH  VELOCITY  STATE', 9, MutedColor);
  Y := Y + 18;

  Row := 0;
  for T := 0 to FTrackCount - 1 do
    begin
      Col := TrackColor(T);
      if FTracks[T].Misses > 0 then
          Col := C(0.6, 0.6, 0.6, 1);
      if FTracks[T].Misses > 0 then
          State := 'LOST'
      else if FTracks[T].Hits >= CLIP_PHASES then
          State := 'FULL'
      else
          State := 'OPEN';
      TextAt(D, R[0, 0] + 12, Y, R[1, 0] - R[0, 0] - 24,
        Format('T%d  %dh  %.0f px  v=(%s,%s)  %s',
        [T + 1, FTracks[T].Hits, FTracks[T].PathPx,
        Signed1(FTracks[T].VX), Signed1(FTracks[T].VY), State]), 10, Col);
      Y := Y + 17;
      Inc(Row);
      if Y > R[1, 1] - 52 then
          Break;
    end;

  if FTrackCount = 0 then
      TextAt(D, R[0, 0] + 12, Y, R[1, 0] - R[0, 0] - 24,
        'no tracks: raise threshold or lower gate', 10, MutedColor);
  if Row < FTrackCount then
      TextAt(D, R[0, 0] + 12, Y, R[1, 0] - R[0, 0] - 24,
        Format('%d more tracks below the fold', [FTrackCount - Row]), 9, MutedColor);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('longest T%d moved (%s,%s), truth (%s,%s)',
    [FBestTrack + 1, SignedInt(FCheckDx), SignedInt(FCheckDy),
    SignedInt(FExpectDx), SignedInt(FExpectDy)]), 10, MutedColor);
  if FCheckOk then
      TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
        'CHECK OK  identity held', 10, GreenColor)
  else
      TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
        'CHECK FAILED  longest is not the disc', 10, PinkColor);
end;

procedure TDemoMotionTrack.DrawPhaseChart(D: TDrawEngine; const R: TDERect);
var
  I, MaxDet: Integer;
  Arena: TDERect;
  BW, BX, BH, Y0, PY, PrevX, PrevY, PX, MaxCost, H: Single;
  Col: TDEColor;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AccentColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, R[1, 0] - R[0, 0] - 24,
    'DETECTIONS / COST', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 26, R[1, 0] - R[0, 0] - 24,
    'bars: detections kept.  line: mean match cost', 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 48, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  MaxDet := 1;
  for I := 0 to CLIP_PHASES - 1 do
    if FDetCount[I] > MaxDet then
        MaxDet := FDetCount[I];

  BW := (Arena[1, 0] - Arena[0, 0]) / (CLIP_PHASES * 2);
  H := Arena[1, 1] - Arena[0, 1] - 40;
  Y0 := Arena[1, 1] - 20;
  for I := 0 to CLIP_PHASES - 1 do
    begin
      BX := Arena[0, 0] + BW * (I * 2 + 0.5);
      BH := H * FDetCount[I] / MaxDet;
      if FDetCount[I] > 0 then
        begin
          Col := C(0.20, 0.55, 0.85, 0.9);
          D.FillBox(RectV2(BX, Y0 - BH, BX + BW, Y0), Col);
        end;
      TextAt(D, BX - 4, Y0 - BH - 16, BW + 8, IntToStr(FDetCount[I]), 10, MutedColor);
      TextAt(D, BX - 4, Y0 + 4, BW + 8, Format('p%d', [I + 1]), 9, MutedColor);
    end;

  { Mean cost line, normalised to the gate: a point at the top means the
    association is paying the whole gate to keep a track alive.  It starts at
    phase 2, the first step with a link behind it. }
  MaxCost := Max(FTrackGate, 0.001);
  PrevX := 0;
  PrevY := 0;
  for I := 1 to CLIP_PHASES - 1 do
    begin
      PX := Arena[0, 0] + BW * (I * 2 + 0.5);
      PY := Y0 - H * Min(1.0, FCostPhase[I] / MaxCost);
      if I > 1 then
          D.DrawLine(Vec2(PrevX, PrevY), Vec2(PX, PY), AmberColor, 1.5);
      D.FillBox(RectV2(PX - 2, PY - 2, PX + 2, PY + 2), AmberColor);
      PrevX := PX;
      PrevY := PY;
    end;

  D.DrawLine(Vec2(Arena[0, 0], Y0), Vec2(Arena[1, 0], Y0), C(0.3, 0.4, 0.5, 0.6), 1.0);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 40, R[1, 0] - R[0, 0] - 24,
    Format('pools %d/%d/%d/%d/%d, capped at %d',
    [FPoolsTotal[0], FPoolsTotal[1], FPoolsTotal[2], FPoolsTotal[3],
    FPoolsTotal[CLIP_PHASES - 1], POOL_CAP]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 24, R[1, 0] - R[0, 0] - 24,
    Format('clip %.0f ms, track %.0f ms, p1 mask %d px',
    [FBuildMs, FTrackMs, FMaskPx[0]]), 10, AccentColor);
end;

{ -------------------------------- the page -------------------------------- }

procedure TDemoMotionTrack.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase, Col, Row, Idx: Integer;
  Threshold, Gate, MinArea: Single;
  Body, CellR: TDERect;
  ColW, RowH, Gap, X, Y: Single;
  Pic: TDERect;
begin
  Threshold := Ctx.LiveParam[0];
  Gate := Ctx.LiveParam[1];
  MinArea := Ctx.LiveParam[2];

  if (not FClipValid) or (Abs(Threshold - FClipThreshold) > 1E-4) or
    (Abs(MinArea - FClipMinArea) > 0.5) then
      BuildClip(Threshold, MinArea);
  if (not FTrackValid) or (Abs(Gate - FTrackGate) > 1E-3) then
      BuildTracks(Gate);

  Phase := FramePhase(Ctx);
  if Phase < 0 then
      Phase := 0;
  if Phase >= CLIP_PHASES then
      Phase := CLIP_PHASES - 1;

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  TRACKING', 'Motion Track Lab',
    'detections, prediction, gate and identity: phase to phase association');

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
              Pic := DrawPictureCellRect(D, CellR, FFrame[Phase],
                'SOURCE + DETECTIONS',
                Format('phase %d, every kept pool ringed', [Phase + 1]),
                Format('%d detections, %d mask px',
                [FDetCount[Phase], FMaskPx[Phase]]),
                'a ring is a claim of identity', AccentColor);
              DrawOverlay(D, Pic, Phase);
            end;
          1:
            DrawPictureCellRect(D, CellR, FMaskView[Phase], 'FOREGROUND POOLS',
              'the cleaned mask, one colour per pool',
              Format('%d pools found, %d kept over %d px',
              [FPoolsTotal[Phase], FDetCount[Phase], Round(MinArea)]),
              'pool colour means nothing, the id does', AmberColor);
          2:
            DrawTrails(D, CellR, Phase);
          3:
            DrawAssociation(D, CellR, Phase);
          4:
            DrawTrackTable(D, CellR);
          else
            DrawPhaseChart(D, CellR);
        end;
      end;

  DrawFooter(D, Ctx,
    'segmentation + gated nearest prediction   /   a track survives one miss, not a longer gap');
end;

procedure TDemoMotionTrack.Report(const ALog: TStrings);
var
  T, P: Integer;
  MeanCost: Single;
begin
  ALog.Add(Format('track: clip phases=%d threshold=%.3f min_area=%.0f build_ms=%.0f',
    [CLIP_PHASES, FClipThreshold, FClipMinArea, FBuildMs]));
  if FMatchPairs > 0 then
      MeanCost := FCostSum / FMatchPairs
  else
      MeanCost := 0;
  ALog.Add(Format('track.gate: gate=%.1f tracks=%d pairs=%d mean_cost=%.2f worst=%.2f',
    [FTrackGate, FTrackCount, FMatchPairs, MeanCost, FCostMax]));
  for P := 0 to CLIP_PHASES - 1 do
      ALog.Add(Format('track.phase%d: pools=%d kept=%d mask_px=%d mean_cost=%.2f',
        [P + 1, FPoolsTotal[P], FDetCount[P], FMaskPx[P], FCostPhase[P]]));
  for T := 0 to FTrackCount - 1 do
      ALog.Add(Format('track.track%d: hits=%d misses=%d path=%.1f vel=(%.1f,%.1f)',
        [T + 1, FTracks[T].Hits, FTracks[T].Misses, FTracks[T].PathPx,
        FTracks[T].VX, FTracks[T].VY]));
  if FCheckOk then
      ALog.Add(Format('track.check_disc=ok longest=T%d moved=(%d,%d) expect=(%d,%d)',
        [FBestTrack + 1, FCheckDx, FCheckDy, FExpectDx, FExpectDy]))
  else
      ALog.Add(Format('track.check_disc=FAIL longest=T%d moved=(%d,%d) expect=(%d,%d)',
        [FBestTrack + 1, FCheckDx, FCheckDy, FExpectDx, FExpectDy]));
end;

function TDemoMotionTrack.PhaseCount: Integer;
begin
  Result := CLIP_PHASES;
end;

function NewMotionTrackScene: TDemoScene;
begin
  Result := TDemoMotionTrack.Create;
end;

end.
