unit _280_MotionTrackLabFrm;

{
  MOTION TRACK LAB - form and scene (demo 280)

  WHAT THIS DEMO DOES
  -------------------
  Takes the five phase clip that the motion series already uses, detects the
  moving objects in every phase, and then links those detections into tracks:
  per phase it predicts where each known track should be, matches the
  prediction to the nearest detection inside a gate, and either extends the
  track or starts a new one.

  The page is the argument for the parts a tracker needs beyond a mask:

    detection     a pool from the morphology chain, reduced to one point and
                  one area.  The point is the centre of the pool's bounding
                  box, not a pixel weighted centroid: for a disc and a square
                  the two agree exactly, and the box centre costs one pass over
                  the pool instead of one pass per candidate.
    prediction    last position plus a smoothed velocity.  With one previous
                  point the velocity is the last step, which is why phase one
                  of any clip can only guess.
    gate          the largest distance a prediction may jump to claim a
                  detection.  Below the per phase step of the fastest object
                  the track is dropped and a new ID appears: that failure is
                  visible here by lowering the gate, and it is the reason a
                  real tracker also carries appearance or size cues.
    identity      the track ID, kept across phases.  The block and pixel labs
                  answer "where did something change"; this one answers "which
                  thing is that, and where was it in the previous phase".

  THE ANALYSIS, IN ORDER
  ----------------------
  per phase, once per threshold or noise floor change:
    1  frame        BuildSceneFrame at the phase's truth parameters
    2  background   the same texture with both objects parked outside the
                    frame, i.e. the converged background model
    3  residual     max channel distance per pixel, kept in 0..1
    4  mask         Binarization, 5 x 5 closing, 5 x 5 opening
    5  pools        BuildMorphologySegmentation, RemoveNoise(min area)
    6  detections   area and bounding box of the largest pools, capped at 64
                    so a threshold of 0.004 cannot turn one paint into a
                    thousand pool scans
  then once per gate change:
    7  phase 0 creates one track per detection
    8  each later phase matches greedily by distance inside the gate, extends
       the matched tracks, starts tracks for leftovers, ages the rest

  GROUND TRUTH
  ------------
  SceneParams moves the disc by (7, 4) and the square by (-5, 3) per phase.
  Over five phases the disc travels (28, 16).  The longest track must be the
  disc, so its total displacement is checked against (28, 16) within 6 px and
  logged as adt:check_disc: that is a test of the whole chain - scene, mask,
  segmentation, association - not a description of it.

  PANELS
    SOURCE + DETECTIONS   the phase frame with every kept pool ringed and the
                          ID of the track that owns it
    FOREGROUND POOLS      the cleaned mask, one colour per pool
    TRACK TRAILS          all phase positions per track, joined, with the ID
    ASSOCIATION           the last transition: prediction, detection, link and
                          the distance that paid for it
    TRACK TABLE           id, hits, path length and last velocity per track
    DETECTIONS / COST     detections per phase as bars, mean match cost as a
                          line, so a gate that is too tight shows up as tracks
                          that stop reaching the last phase

  TRY THIS
    * Set the gate to 8 px and watch the disc track split: its step is 8.06 px.
    * Set the minimum segment to 0 and count the short tracks the specks make.
    * Open the gate to 80 px and the square may be claimed by the disc's track
      while both are far apart: a gate wider than the object spacing is not a
      safety margin, it is a bug waiting for two objects to meet.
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
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome,
  MotionDemo.Host;

const
  { The clip is five phases long; the arrays are sized for eight so a longer
    clip needs one constant changed, not a new unit. }
  MAX_PHASE = 8;
  { Detections kept per phase.  Two objects move in this scene; six leaves room
    for the specks a low threshold creates without pricing every paint. }
  MAX_DET = 6;
  MAX_TRACK = 12;
  { Pools examined per phase.  The cap is stated on the page and in the run log
    so a reader can tell a truncated count from a real one. }
  POOL_CAP = 64;

type
  TTrackPoint = record
    Valid: Boolean;
    X, Y: Integer;
  end;

  TTrack = record
    ID: Integer;
    Hits: Integer;
    Misses: Integer;
    PathPx: Single;
    CostSum: Single;
    VX, VY: Single;
    LastX, LastY: Integer;
    P: array [0 .. MAX_PHASE - 1] of TTrackPoint;
  end;

  TDetection = record
    X, Y: Integer;
    W, H: Integer;
    Area: Integer;
    TrackID: Integer;
    Cost: Single;
  end;

  TMotionTrackScene = class(TDemoScene)
  private
    FFrame: array [0 .. MAX_PHASE - 1] of TMRaster;
    FMaskView: array [0 .. MAX_PHASE - 1] of TMRaster;
    FFrameSlot: array [0 .. MAX_PHASE - 1] of TRasterSlot;
    FMaskSlot: array [0 .. MAX_PHASE - 1] of TRasterSlot;
    FBgModel: TMRaster;
    FDiffPlane: TMorphomatics;
    FMaskRaw, FMaskClosed, FMaskClean: TMorphologyBinaryzation;
    FKernel: TMorphologyBinaryzation;
    FPoolMask: TMorphologyBinaryzation;
    FSeg: TMorphologySegmentation;
    FDet: array [0 .. MAX_PHASE - 1] of array [0 .. MAX_DET - 1] of TDetection;
    FDetCount: array [0 .. MAX_PHASE - 1] of Integer;
    FPoolsTotal: array [0 .. MAX_PHASE - 1] of Integer;
    FMaskPx: array [0 .. MAX_PHASE - 1] of Integer;
    FCostPhase: array [0 .. MAX_PHASE - 1] of Single;
    FTracks: array [0 .. MAX_TRACK - 1] of TTrack;
    FTrackCount: Integer;
    FMatchPairs: Integer;
    FCostSum: Single;
    FCostMax: Single;
    FBuildMs: Int64;
    FClipThreshold, FClipMinArea: Single;
    FTrackGate: Single;
    FClipValid, FTrackValid: Boolean;
    FCheckDx, FCheckDy, FExpectDx, FExpectDy: Integer;
    FCheckOk: Boolean;
    FBestTrack: Integer;
    function DrawPictureCellRect(D: TDrawEngine; const R: TDERect;
      ASlot: TRasterSlot; ARaster: TMRaster; const ATitle, ANote, AFoot1,
      AFoot2: string; Accent: TDEColor): TDERect;
    procedure BuildClip(const AThreshold, AMinArea: Single);
    procedure BuildTracks(const AGate: Single);
    procedure DrawOverlay(D: TDrawEngine; const PictureRect: TDERect;
      const APhase: Integer);
    procedure DrawTrails(D: TDrawEngine; const R: TDERect;
      const APhase: Integer);
    procedure DrawAssociation(D: TDrawEngine; const R: TDERect;
      const APhase: Integer);
    procedure DrawTrackTable(D: TDrawEngine; const R: TDERect);
    procedure DrawPhaseChart(D: TDrawEngine; const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_280_MotionTrackLabForm = class(TForm)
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
    FScene: TMotionTrackScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _280_MotionTrackLabForm: T_280_MotionTrackLabForm;

implementation

{$R *.fmx}

const
  { Palette for pools and tracks.  Packed $AARRGGBB, the layout TRColor uses
    on this platform (blue in the low byte). }
  TRACK_COLORS: array [0 .. 7] of TRColor = (
    $FF33CCFF, $FFFF9F33, $FF66E28F, $FF6E9AFF,
    $FFB08CFF, $FF4FD2E6, $FFF2E24B, $FFDDDDDD);

{ Explicit sign prefixes.  Delphi 13 Format with the plus flag returned a
{ string the engine text renderer cut at the sign, so both helpers build the
{ sign themselves and every caller gets the whole number. }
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

{ The raster side takes a packed TRColor, the draw engine takes a TDEColor
  record.  One conversion keeps the two palettes from drifting apart. }
function TrackColor(AIndex: Integer): TDEColor;
var
  v: TRColor;
begin
  v := TRACK_COLORS[AIndex mod Length(TRACK_COLORS)];
  Result := C(Byte(v shr 16) / 255, Byte(v shr 8) / 255, Byte(v) / 255,
    Byte(v shr 24) / 255);
end;

{ ------------------------------- the scene -------------------------------- }

constructor TMotionTrackScene.Create;
var
  I, P: Integer;
  Meta: TDemoMeta;
begin
  Meta.FileBase := '_280_MotionTrackLab';
  Meta.Title := 'MOTION TRACK LAB';
  Meta.Subtitle :=
    'detections in every phase, then prediction, gating and identity across phases';
  Meta.Description :=
    'Morphology pools reduced to points, associated phase to phase by a gated ' +
    'nearest prediction; tracks carry an ID, a path length and a velocity.';

  inherited Create(Meta);

  { Param 0 thresholds the residual in the 0..1 domain of TMorphomatics, so
    0.060 is 15 luma levels.  Param 1 is the association gate in pixels and
    must stay above the per phase step of the fastest object (8.06 px for the
    disc).  Param 2 drops pools smaller than that many pixels. }
  SetLiveParamSpec(0, 'MASK THRESHOLD', 0.004, 0.20, 0.060, '');
  SetLiveParamSpec(1, 'TRACK GATE', 8, 80, 30, ' px');
  SetLiveParamSpec(2, 'MIN SEGMENT', 0, 400, 40, ' px');
  PhaseCount := 5;

  for I := 0 to MAX_PHASE - 1 do
    begin
      FFrame[I] := TMRaster.Create;
      FFrame[I].SetSize(FRAME_W, FRAME_H);
      FMaskView[I] := TMRaster.Create;
      FMaskView[I].SetSize(FRAME_W, FRAME_H);
      FFrameSlot[I] := TRasterSlot.Create;
      FMaskSlot[I] := TRasterSlot.Create;
    end;

  FBgModel := TMRaster.Create;
  FBgModel.SetSize(FRAME_W, FRAME_H);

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

destructor TMotionTrackScene.Destroy;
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
      FFrameSlot[I].Free;
      FMaskSlot[I].Free;
      DisposeObject(FMaskView[I]);
      DisposeObject(FFrame[I]);
    end;
  inherited Destroy;
end;

procedure TMotionTrackScene.BuildClip(const AThreshold, AMinArea: Single);
var
  P, I, K, x, y, px, py, dx, dy, sx, sy, d, cap: Integer;
  tmp: TMorphologyBinaryzation;
  Areas: array [0 .. POOL_CAP - 1] of Integer;
  Boxes: array [0 .. POOL_CAP - 1] of TRectV2;
  Order: array [0 .. POOL_CAP - 1] of Integer;
  SwapI, BestI, BestA, TmpA: Integer;
  SW: TStopwatch;
begin
  SW := TStopwatch.StartNew;

  for P := 0 to PhaseCount - 1 do
    begin
      { Phase frame and the background model of the same phase.  The model
        carries the same texture noise, keyed on texture coordinates, so the
        residual of the objects is exact and the mask holds nothing else. }
      SceneParams(P, px, py, dx, dy, sx, sy);
      BuildSceneFrame(FFrame[P], px, py, dx, dy, sx, sy, 3);
      SceneParams(P, px, py, dx, dy, sx, sy);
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

      { Closing fills the pinholes a specular highlight leaves behind, the
        opening removes anything thinner than the kernel. }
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

      { Largest first.  A selection sort over at most 64 entries is cheaper to
        read than a callback sort, and this code runs five times per rebuild. }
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
          FDet[P][I].X := Round((Boxes[Order[I]][0, 0] +
            Boxes[Order[I]][1, 0]) * 0.5);
          FDet[P][I].Y := Round((Boxes[Order[I]][0, 1] +
            Boxes[Order[I]][1, 1]) * 0.5);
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
          FSeg.Items[I].DrawTo(FMaskView[P],
            TRACK_COLORS[I mod Length(TRACK_COLORS)]);

      FFrameSlot[P].Invalidate;
      FMaskSlot[P].Invalidate;
    end;

  FClipThreshold := AThreshold;
  FClipMinArea := AMinArea;
  FClipValid := True;
  FTrackValid := False;
  FBuildMs := SW.ElapsedMilliseconds;
end;

procedure TMotionTrackScene.BuildTracks(const AGate: Single);
var
  P, T, D, BestT, BestD: Integer;
  BestCost, C, Ex, Ey, Dist: Single;
  TrackOK: array [0 .. MAX_TRACK - 1] of Boolean;
  DetOK: array [0 .. MAX_DET - 1] of Boolean;
  Pairs: Integer;
  CostTotal, MaxCost: Single;
  First: TTrackPoint;

  { Adds a track for one detection.  Kept as one place so the creation rules
    (first hit, velocity unknown) are stated once. }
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
  FTrackCount := 0;
  FMatchPairs := 0;
  FCostSum := 0;
  FCostMax := 0;
  FBestTrack := -1;
  for P := 0 to MAX_PHASE - 1 do
      FCostPhase[P] := 0;
  if not FClipValid then
      Exit;

  { Phase 0 cannot predict anything: every detection becomes a track. }
  for D := 0 to FDetCount[0] - 1 do
    begin
      AddTrack(FDet[0][D], 0);
      FDet[0][D].TrackID := FTrackCount - 1;
    end;

  for P := 1 to PhaseCount - 1 do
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
        gate, then repeat.  A Hungarian assignment would do better only when
        two objects sit closer to one prediction than the gate allows, which
        this scene reaches only when the gate is set absurdly wide. }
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

          { Extend the track.  The velocity is a running average, because one
            step of a moving object is a measurement, not a velocity. }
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
    analytic statement that the association kept one identity, so the check
    below compares it with the scene's own truth. }
  FExpectDx := 7 * (PhaseCount - 1);
  FExpectDy := 4 * (PhaseCount - 1);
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
end;

{ ------------------------------- page parts -------------------------------- }

function TMotionTrackScene.DrawPictureCellRect(D: TDrawEngine; const R: TDERect;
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

procedure TMotionTrackScene.DrawOverlay(D: TDrawEngine;
  const PictureRect: TDERect; const APhase: Integer);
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
      { The ring is the pool's box half extent plus a margin, so a reader can
        tell a big pool from a speck without reading the numbers. }
      Radius := Max(6.0, Max(FDet[APhase][I].W, FDet[APhase][I].H) * S * 0.5 + 4);
      D.DrawEllipse(Vec2(PX, PY), Radius, Col, 1.5);
      if FDet[APhase][I].TrackID >= 0 then
          TextAt(D, PX + Radius + 3, PY - 8, 80,
            'T' + IntToStr(FDet[APhase][I].TrackID + 1), 11, Col)
      else
          TextAt(D, PX + Radius + 3, PY - 8, 80, '?', 11, Col);
    end;
end;

procedure TMotionTrackScene.DrawTrails(D: TDrawEngine; const R: TDERect;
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
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'TRACK TRAILS', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    'every phase position per track, joined in order; the ring is the newest hit',
    10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  { Frame coordinates into the arena, aspect preserved. }
  S := Min((Arena[1, 0] - Arena[0, 0]) / FRAME_W,
    (Arena[1, 1] - Arena[0, 1]) / FRAME_H);
  X0 := Arena[0, 0] + ((Arena[1, 0] - Arena[0, 0]) - FRAME_W * S) * 0.5;
  Y0 := Arena[0, 1] + ((Arena[1, 1] - Arena[0, 1]) - FRAME_H * S) * 0.5;

  Any := False;
  for T := 0 to FTrackCount - 1 do
    begin
      Col := TrackColor(T);
      Last := -1;
      for K := 0 to PhaseCount - 1 do
        if FTracks[T].P[K].Valid then
          begin
            PX := X0 + FTracks[T].P[K].X * S;
            PY := Y0 + FTracks[T].P[K].Y * S;
            if Last >= 0 then
              begin
                QX := X0 + FTracks[T].P[Last].X * S;
                QY := Y0 + FTracks[T].P[Last].Y * S;
                D.DrawLine(Vec2(QX, QY), Vec2(PX, PY), Col, 2);
              end;
            D.FillBox(RectV2(PX - 2, PY - 2, PX + 2, PY + 2), Col);
            Last := K;
            Any := True;
          end;
      if Last >= 0 then
        begin
          PX := X0 + FTracks[T].P[Last].X * S;
          PY := Y0 + FTracks[T].P[Last].Y * S;
          D.DrawEllipse(Vec2(PX, PY), 7, Col, 1.5);
          TextAt(D, PX + 9, PY - 8, 90, 'T' + IntToStr(T + 1), 11, Col);
        end;
    end;

  if not Any then
      TextCenter(D, Arena, 'NO TRACKS AT THIS GATE / THRESHOLD', 13, MutedColor);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 34, 430,
    Format('%d tracks, %d detections in phase %d', [FTrackCount,
      FDetCount[APhase], APhase + 1]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 20, 430,
    Format('gate %.0f px  /  frame %d x %d', [FTrackGate, FRAME_W, FRAME_H]),
    10, PinkColor);
end;

procedure TMotionTrackScene.DrawAssociation(D: TDrawEngine; const R: TDERect;
  const APhase: Integer);
var
  Arena: TDERect;
  S, X0, Y0, PX, PY, QX, QY, MX, MY: Single;
  I, Prev, Track, AP: Integer;
  Col: TDEColor;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AmberColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'ASSOCIATION', 14, InkColor);
  { Phase 0 has no transition behind it, so the panel shows 1 -> 2 there. }
  AP := Max(1, APhase);
  Prev := AP - 1;
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    Format('phase %d prediction -> phase %d detection, link length in px',
      [Prev + 1, AP + 1]), 10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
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
          D.DrawEllipse(Vec2(QX, QY), 6, C(1, 1, 1, 0.6), 1.5);
          TextAt(D, QX + 8, QY - 8, 90, 'NEW', 10, C(1, 1, 1, 0.6));
          Continue;
        end;
      Col := TrackColor(Track);
      { The prediction is the newest hit minus one velocity step, drawn hollow
        because it is an estimate and the square is the measurement. }
      PX := X0 + (FTracks[Track].LastX - FTracks[Track].VX) * S;
      PY := Y0 + (FTracks[Track].LastY - FTracks[Track].VY) * S;
      D.DrawEllipse(Vec2(PX, PY), 5, Col, 1);
      D.DrawLine(Vec2(PX, PY), Vec2(QX, QY), Col, 1.5);
      D.FillBox(RectV2(QX - 3, QY - 3, QX + 3, QY + 3), Col);
      MX := (PX + QX) * 0.5;
      MY := (PY + QY) * 0.5;
      TextAt(D, MX + 4, MY - 14, 70, Format('%.1f', [FDet[AP][I].Cost]), 10, Col);
    end;

  if FDetCount[AP] = 0 then
      TextCenter(D, Arena, 'NO DETECTIONS IN THIS PHASE', 13, MutedColor);

  { The gate as a circle around the newest hit of the longest track is the one
    graphic that makes the parameter's meaning obvious. }
  if FBestTrack >= 0 then
    begin
      PX := X0 + FTracks[FBestTrack].LastX * S;
      PY := Y0 + FTracks[FBestTrack].LastY * S;
      D.DrawEllipse(Vec2(PX, PY), FTrackGate * S, C(0.55, 0.65, 0.8, 0.35), 1);
      TextAt(D, PX + FTrackGate * S + 4, PY - 8, 120, 'GATE', 10, MutedColor);
    end;

  TextAt(D, R[0, 0] + 12, R[1, 1] - 34, 430,
    Format('%d matched pairs over the clip, mean %.2f px, worst %.2f px',
      [FMatchPairs, IfThen(FMatchPairs > 0, FCostSum / FMatchPairs, 0.0),
       FCostMax]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 20, 430,
    'hollow ring = prediction, filled square = detection, line = the jump',
    10, AmberColor);
end;

procedure TMotionTrackScene.DrawTrackTable(D: TDrawEngine; const R: TDERect);
var
  T, Row: Integer;
  Y: Single;
  Col: TDEColor;
  State: string;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), GreenColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'TRACK TABLE', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    'id / hits / path in px / last velocity in px per phase', 10, MutedColor);

  Y := R[0, 1] + 50;
  TextAt(D, R[0, 0] + 12, Y, 430, 'TRACK   HITS   PATH      VELOCITY     STATE',
    9, MutedColor);
  Y := Y + 18;

  Row := 0;
  for T := 0 to FTrackCount - 1 do
    begin
      Col := TrackColor(T);
      if FTracks[T].Misses > 0 then
          Col := C(0.6, 0.6, 0.6, 1);
      if FTracks[T].Misses > 0 then
          State := 'LOST'
      else if FTracks[T].Hits >= PhaseCount then
          State := 'FULL'
      else
          State := 'OPEN';
      TextAt(D, R[0, 0] + 12, Y, 460,
        Format('T%d   %d hits   %.1f px   v=(%s,%s)   %s',
          [T + 1, FTracks[T].Hits, FTracks[T].PathPx,
           Signed1(FTracks[T].VX), Signed1(FTracks[T].VY), State]), 11, Col);
      Y := Y + 18;
      Inc(Row);
      if Y > R[1, 1] - 34 then
          Break;
    end;

  if FTrackCount = 0 then
      TextAt(D, R[0, 0] + 12, Y, 430,
        'no tracks: raise the threshold or lower the gate', 11, MutedColor);
  if Row < FTrackCount then
      TextAt(D, R[0, 0] + 12, Y, 430,
        Format('%d more tracks below the fold', [FTrackCount - Row]), 9, MutedColor);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 34, 460,
    Format('longest track T%d moved (%s,%s), truth (%s,%s)',
      [FBestTrack + 1, SignedInt(FCheckDx), SignedInt(FCheckDy),
       SignedInt(FExpectDx), SignedInt(FExpectDy)]), 10, MutedColor);
  if FCheckOk then
      TextAt(D, R[0, 0] + 12, R[1, 1] - 20, 460,
        'CHECK OK  identity held for the whole clip', 10, GreenColor)
  else
      TextAt(D, R[0, 0] + 12, R[1, 1] - 20, 460,
        'CHECK FAILED  the longest track is not the disc', 10, PinkColor);
end;

procedure TMotionTrackScene.DrawPhaseChart(D: TDrawEngine; const R: TDERect);
var
  I, MaxDet: Integer;
  Arena: TDERect;
  BW, BX, BH, Y0, PY, PrevX, PrevY, PX, MaxCost, H: Single;
  Col: TDEColor;
begin
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 24), AccentColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 5, 420, 'DETECTIONS / COST', 14, InkColor);
  TextAt(D, R[0, 0] + 12, R[0, 1] + 25, 430,
    'bars: detections kept per phase.  line: mean match cost, scaled to the gate',
    10, MutedColor);

  Arena := RectV2(R[0, 0] + 12, R[0, 1] + 46, R[1, 0] - 12, R[1, 1] - 44);
  Panel(D, Arena, C(0.035, 0.05, 0.07, 1), C(0.14, 0.2, 0.28, 0.6), 1);

  MaxDet := 1;
  for I := 0 to PhaseCount - 1 do
    if FDetCount[I] > MaxDet then
        MaxDet := FDetCount[I];

  BW := (Arena[1, 0] - Arena[0, 0]) / (PhaseCount * 2);
  H := Arena[1, 1] - Arena[0, 1] - 40;
  Y0 := Arena[1, 1] - 20;
  for I := 0 to PhaseCount - 1 do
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

  { Mean cost line, normalised to the gate, so a point at the top means the
    association is paying the whole gate to keep a track alive.  Phase 1 has no
    link behind it, so the line starts at phase 2 - which is exactly the step
    where a track still has no velocity and must pay its own speed. }
  MaxCost := Max(FTrackGate, 0.001);
  PrevX := 0;
  PrevY := 0;
  for I := 1 to PhaseCount - 1 do
    begin
      PX := Arena[0, 0] + BW * (I * 2 + 0.5);
      PY := Y0 - H * Min(1.0, FCostPhase[I] / MaxCost);
      if I > 1 then
          D.DrawLine(Vec2(PrevX, PrevY), Vec2(PX, PY), AmberColor, 1.5);
      D.FillBox(RectV2(PX - 2, PY - 2, PX + 2, PY + 2), AmberColor);
      PrevX := PX;
      PrevY := PY;
    end;

  D.DrawLine(Vec2(Arena[0, 0], Y0), Vec2(Arena[1, 0], Y0),
    C(0.3, 0.4, 0.5, 0.6), 1);

  TextAt(D, R[0, 0] + 12, R[1, 1] - 34, 460,
    Format('pools per phase %d / %d / %d / %d / %d, capped at %d',
      [FPoolsTotal[0], FPoolsTotal[Min(1, PhaseCount - 1)],
       FPoolsTotal[Min(2, PhaseCount - 1)], FPoolsTotal[Min(3, PhaseCount - 1)],
       FPoolsTotal[PhaseCount - 1], POOL_CAP]), 10, MutedColor);
  TextAt(D, R[0, 0] + 12, R[1, 1] - 20, 460,
    Format('clip built in %.1f ms, phase 1 mask %d px',
      [Double(FBuildMs), FMaskPx[0]]), 10, AccentColor);
end;

{ -------------------------------- the page -------------------------------- }

procedure TMotionTrackScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Phase: Integer;
  Threshold, Gate, MinArea: Single;
  Body, Row0, Row1: TDERect;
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
  if Phase >= PhaseCount then
      Phase := PhaseCount - 1;

  DrawHeader(D, Ctx, 'Z.MEMORYRASTER.MOTION  /  TRACKING',
    'MOTION TRACK LAB',
    'detections, prediction, gate and identity: the phase to phase association');

  Body := ContentRect(Ctx);
  Row0 := RowRect(Body, 0, 2, 14);
  Row1 := RowRect(Body, 1, 2, 14);

  Pic := DrawPictureCellRect(D, ColumnRect(Row0, 0, 3, 14), FFrameSlot[Phase],
    FFrame[Phase], 'SOURCE + DETECTIONS',
    Format('phase %d frame, every kept pool ringed with its track id', [Phase + 1]),
    Format('%d detections, %d pixels of mask', [FDetCount[Phase], FMaskPx[Phase]]),
    'a ring is a claim of identity, not a measurement', AccentColor);
  DrawOverlay(D, Pic, Phase);

  DrawPictureCellRect(D, ColumnRect(Row0, 1, 3, 14), FMaskSlot[Phase],
    FMaskView[Phase], 'FOREGROUND POOLS',
    'the cleaned mask, one colour per connected pool',
    Format('%d pools found, %d kept after the %d px noise floor',
      [FPoolsTotal[Phase], FDetCount[Phase], Round(MinArea)]),
    'the pool colour means nothing across phases; the id does', AmberColor);

  DrawTrails(D, ColumnRect(Row0, 2, 3, 14), Phase);
  DrawAssociation(D, ColumnRect(Row1, 0, 3, 14), Phase);
  DrawTrackTable(D, ColumnRect(Row1, 1, 3, 14));
  DrawPhaseChart(D, ColumnRect(Row1, 2, 3, 14));

  DrawFooter(D, Ctx,
    'segmentation + gated nearest prediction   /   a track survives one miss, not a longer gap');
end;

procedure TMotionTrackScene.Report(const ALog: TStrings);
var
  T, P: Integer;
begin
  inherited Report(ALog);
  ALog.Add(Format('adt:clip phases=%d threshold=%.3f min_area=%.0f build_ms=%d',
    [PhaseCount, FClipThreshold, FClipMinArea, FBuildMs]));
  ALog.Add(Format('adt:gate=%.1f tracks=%d pairs=%d mean_cost=%.2f worst=%.2f',
    [FTrackGate, FTrackCount, FMatchPairs,
     IfThen(FMatchPairs > 0, FCostSum / FMatchPairs, 0.0), FCostMax]));
  for P := 0 to PhaseCount - 1 do
      ALog.Add(Format('adt:phase%d pools=%d kept=%d mask_px=%d mean_cost=%.2f',
        [P + 1, FPoolsTotal[P], FDetCount[P], FMaskPx[P], FCostPhase[P]]));
  for T := 0 to FTrackCount - 1 do
      ALog.Add(Format('adt:track%d hits=%d misses=%d path=%.1f vel=(%.1f,%.1f)',
        [T + 1, FTracks[T].Hits, FTracks[T].Misses, FTracks[T].PathPx,
         FTracks[T].VX, FTracks[T].VY]));
  ALog.Add(Format('adt:check_disc=%s longest=T%d moved=(%d,%d) expect=(%d,%d)',
    [IfThen(FCheckOk, 'ok', 'FAIL'), FBestTrack + 1, FCheckDx, FCheckDy,
     FExpectDx, FExpectDy]));
  if FCheckOk then
      ALog.Add('adt:state=ok')
  else
      ALog.Add('adt:state=check-failed');
end;

{ -------------------------------- the form -------------------------------- }

procedure T_280_MotionTrackLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TMotionTrackScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  { Three parameter rows: mask threshold, gate and the noise floor.  The host
    hides any row the scene does not declare. }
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

procedure T_280_MotionTrackLabForm.FormShow(Sender: TObject);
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

procedure T_280_MotionTrackLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FScene.Free;
end;

procedure T_280_MotionTrackLabForm.pbScenePaint(Sender: TObject;
  Canvas: TCanvas);
begin
  FHost.PaintLive;
end;

procedure T_280_MotionTrackLabForm.Timer1Timer(Sender: TObject);
begin
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_280_MotionTrackLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_280_MotionTrackLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_280_MotionTrackLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_280_MotionTrackLabForm.AnimateCaptionClick(Sender: TObject);
begin
  { Clicking the caption toggles the box; the box OnChange does the rest. }
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_280_MotionTrackLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_280_MotionTrackLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_280_MotionTrackLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_280_MotionTrackLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

function T_280_MotionTrackLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 1;
end;

end.
