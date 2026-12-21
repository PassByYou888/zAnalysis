unit _295_PackRaceLabScene;

{ Delphi 13 / FMX demo _295_PackRaceLab, ported to Lazarus 4.8 + FPC 3.2.2.

  Concept kept from the original: three engines run the same closed track at three
  different pace profiles.  Each engine has its own recorder, so each comet keeps
  its own tail, and the running order is kept as accumulated distance rather than
  as position - a crossing in that curve is a real overtake on the track.

  Port notes
  ----------
  * FMX form and paint box are replaced by RenderDemo.Host.
  * The head sprite is still a file beside the exe (_295_PackRaceLab_orb.png).
  * The ribbon is a continuous buffer owned by the scene, not by the engine's
    recorder: the recorder is emptied on every lap wrap, and a tail copied from it
    would blink short once per lap.  The track is closed and sample zero is the
    start point, so the seam stays exact.
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.DrawEngine, Z.BulletMovementEngine,
  Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit;

const
  ASSET_ORB = '_orb.png';
  ORB_TEX = 128;

  STEP_DT = 1 / 60;
  ROLL_DPS = 180000;

  MAX_SAMPLES = 96;
  RING_BUF = 1024;
  RUNNERS = 3;

  CAP_MIN = 8;
  CAP_MAX = 72;
  CAP_DEF = 54;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_DEF = 640;
  SPREAD_MIN = 0.00;
  SPREAD_MAX = 1.00;
  SPREAD_DEF = 0.80;

  { A lateral offset per runner, in pixels: the way a running track gives each
    athlete a lane.  The path, the arc length and every distance stay the same -
    the offset is a display channel only, so three tails a few seconds apart do
    not hide inside each other. }
  LANE_PX = 11.0;

  { Steps in one pace cycle.  Longer than the window, so the pack spreads out and
    closes again instead of every runner swelling in phase. }
  PACE_PERIOD = 64.0;
  AMP_A = 0.30;
  AMP_B = 0.55;
  AMP_C = 0.55;
  PHASE_A = 0.0;
  PHASE_B = 2.0;
  PHASE_C = 4.0;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TOrbMover = class(TCore_InterfacedObject_Intermediate,
    IBulletMovementInterface)
  public
    P: TVec2;
    A: TGeoFloat;
    function GetBulletPosition: TVec2;
    procedure SetBulletPosition(const Value: TVec2);
    function GetBulletRollAngle: TGeoFloat;
    procedure SetBulletRollAngle(const Value: TGeoFloat);
    procedure StartBulletMovement;
    procedure DoneBulletMovement;
    procedure StartBulletRoll;
    procedure DoneBulletRoll;
    procedure StopBullet;
    procedure PauseBullet;
    procedure ResumeBullet;
    procedure BulletStep(OldStep, NewStep: TBulletMovementStepData);
    procedure BulletProgress(deltaTime: Double);
  end;

  { One comet: its own engine, its own continuous ribbon and its own odometer. }
  TRunner = class
  public
    Tag: string;
    Hue: TDEColor;
    Mover: TOrbMover;
    Engine: TBulletMovementEngine;
    Sample: array [0 .. MAX_SAMPLES - 1] of TVec2;
    Angle: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    N: Integer;
    Head: TVec2;
    Dist: Single;
    LastStep: Single;
    Laps: Integer;
    Inside: Boolean;
    { Accumulated distance per step, ring buffered, so the chart can be drawn from
      the same numbers the stage used. }
    Ring: array [0 .. RING_BUF - 1] of Single;
    constructor Create(const ATag: string; const AHue: TDEColor);
    destructor Destroy; override;
  end;

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TRaceScene = class(TDemoScene)
  private
    R: array [0 .. RUNNERS - 1] of TRunner;
    FTrack: TV2L;
    FOrb: TMRaster;
    FOrbFromFile: Boolean;

    StepIndex: Integer;
    FCap: Integer;
    FSpeed: Single;
    FSpread: Single;
    PaceStep: array [0 .. RUNNERS - 1] of Single;
    FullSeen: array [0 .. RUNNERS - 1] of Boolean;
    Sign3: array [0 .. 2] of Integer;

    CrossWin: Integer;
    CrossTotal: Integer;
    LeadMax: Single;
    NMin: Integer;
    ChSteps: Integer;

    FTrackW: Single;
    FTrackH: Single;
    FTrackReady: Boolean;

    FStarted: Boolean;
    FLastTime: Double;
    FAcc: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    FSpritePx: Single;
    FDrawMs: Double;

    procedure EnsureAssets;
    procedure BuildOrbRaster(var RA: TMRaster; const AW, AH: Integer);
    procedure BuildTrack(const ABox: TDERect);
    function PaceOf(const AIndex, AStep: Integer; const ASpeed,
      ASpread: Single): Double;
    procedure StartRunner(const AIndex: Integer);
    procedure ResetAll;
    procedure StepAll(const Ctx: TDemoContext; const ACap, ASpeed,
      ASpread: Single);
    procedure ReadRunner(const AIndex: Integer);
    function RunnerDistAt(const AIndex, ABack: Integer): Single;
    procedure UpdateCrossings;
    procedure DrawRibbon(D: TDrawEngine; const AIndex: Integer);
    procedure DrawHeads(D: TDrawEngine);
    procedure DrawStage(D: TDrawEngine; const Rc: TDERect);
    procedure DrawLead(D: TDrawEngine; const Rc: TDERect);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPackRaceScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function MixCol(const A, B: TDEColor; const T: Single): TDEColor;
var
  K: Single;
begin
  K := EnsureRange(T, 0, 1);
  Result := C(A[0] + (B[0] - A[0]) * K, A[1] + (B[1] - A[1]) * K,
    A[2] + (B[2] - A[2]) * K, 1);
end;

function WithAlpha(const A: TDEColor; const Alpha: Single): TDEColor;
begin
  Result := C(A[0], A[1], A[2], EnsureRange(Alpha, 0, 1));
end;

function SignedArea(const P: TArrayVec2): Single;
var
  I, Cnt: Integer;
begin
  Result := 0;
  Cnt := Length(P);
  if Cnt < 3 then
      Exit;
  for I := 0 to Cnt - 1 do
      Result := Result + P[I][0] * P[(I + 1) mod Cnt][1] -
        P[(I + 1) mod Cnt][0] * P[I][1];
  Result := Result * 0.5;
end;

{ DrawText does not clip, so every string is measured before it is placed. }
function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function CaptionFor(D: TDrawEngine; const ALong, AShort: string;
  const AMaxW: Single): string;
begin
  if FitsText(D, ALong, 10, AMaxW) then
      Result := ALong
  else
      Result := AShort;
end;

function CountStr(const AText, APart: string): Integer;
var
  P: Integer;
begin
  Result := 0;
  if APart = '' then
      Exit;
  P := Pos(APart, AText);
  while P > 0 do
    begin
      Inc(Result);
      P := Pos(APart, AText, P + Length(APart));
    end;
end;

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;

  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; const Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.20, 0.28, 0.40, 0.55), 1);
end;

{ ------------------------------- the mover -------------------------------- }

function TOrbMover.GetBulletPosition: TVec2;
begin
  Result := P;
end;

procedure TOrbMover.SetBulletPosition(const Value: TVec2);
begin
  P := Value;
end;

function TOrbMover.GetBulletRollAngle: TGeoFloat;
begin
  Result := A;
end;

procedure TOrbMover.SetBulletRollAngle(const Value: TGeoFloat);
begin
  A := Value;
end;

procedure TOrbMover.StartBulletMovement;
begin
end;

procedure TOrbMover.DoneBulletMovement;
begin
end;

procedure TOrbMover.StartBulletRoll;
begin
end;

procedure TOrbMover.DoneBulletRoll;
begin
end;

procedure TOrbMover.StopBullet;
begin
end;

procedure TOrbMover.PauseBullet;
begin
end;

procedure TOrbMover.ResumeBullet;
begin
end;

procedure TOrbMover.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin
end;

procedure TOrbMover.BulletProgress(deltaTime: Double);
begin
end;

{ ------------------------------- a runner --------------------------------- }

constructor TRunner.Create(const ATag: string; const AHue: TDEColor);
begin
  inherited Create;
  Tag := ATag;
  Hue := AHue;
  Mover := TOrbMover.Create;
  Engine := TBulletMovementEngine.Create;
  Engine.OnInterface := Mover;
  N := 0;
  Head := Vec2(0, 0);
  Dist := 0;
  LastStep := 0;
  Laps := 0;
  Inside := True;
end;

destructor TRunner.Destroy;
begin
  Engine.Free;
  Mover.Free;
  inherited;
end;

{ ------------------------------- the scene -------------------------------- }

constructor TRaceScene.Create;
begin
  Meta.FileBase := '_295_PackRaceLab';
  Meta.Title := 'PACK RACE';
  Meta.Subtitle :=
    'three engines on one track: the tail is the recorder, the curve is the running order';
  Meta.Description :=
    'Z.BulletMovementEngine x3 with three pace profiles -> three continuous ribbons -> lead against the pack mean, plotted';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, ' px/s');
  SetLiveParamSpec(2, 'SPREAD', SPREAD_MIN, SPREAD_MAX, SPREAD_DEF, ' x');

  R[0] := TRunner.Create('A', C(0.98, 0.42, 0.62, 1));
  R[1] := TRunner.Create('B', C(0.35, 0.85, 1.00, 1));
  R[2] := TRunner.Create('C', C(1.00, 0.78, 0.30, 1));

  FTrack := TV2L.Create;
  FOrb := TMRaster.Create;
  FOrbFromFile := False;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'LEAD (px)';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  { Three curves in a narrow plot: a legend inside it would sit on the data. }
  FChart.Legend.Position := clpTop;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('a');
  FChart.Data.AddColumn('b');
  FChart.Data.AddColumn('c');
  with FChart.AddSeries('line', 'i', 'a',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'A';
      Color := R[0].Hue;
    end;
  with FChart.AddSeries('line', 'i', 'b',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'B';
      Color := R[1].Hue;
    end;
  with FChart.AddSeries('line', 'i', 'c',
    'smooth=false;linewidth=2.2;marker=none') do
    begin
      Name := 'C';
      Color := R[2].Hue;
    end;

  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartMs := 0;
  FChartRenders := 0;

  StepIndex := 0;
  FCap := CAP_DEF;
  FSpeed := SPEED_DEF;
  FSpread := SPREAD_DEF;
  CrossWin := 0;
  CrossTotal := 0;
  LeadMax := 0;
  NMin := 0;
  ChSteps := 0;
  FTrackReady := False;
  FStarted := False;
  FSpritePx := 26;
  FDrawMs := 0;
  Sign3[0] := 0;
  Sign3[1] := 0;
  Sign3[2] := 0;
  FullSeen[0] := False;
  FullSeen[1] := False;
  FullSeen[2] := False;
end;

destructor TRaceScene.Destroy;
var
  I: Integer;
begin
  FChart.Free;
  FOrb.Free;
  FTrack.Free;
  for I := 0 to RUNNERS - 1 do
      R[I].Free;
  inherited;
end;

{ A white body with a hot rim, so one sprite serves three hues: the hue is painted
  as a dot on top and as the ribbon, never baked into the sprite. }
procedure TRaceScene.BuildOrbRaster(var RA: TMRaster; const AW, AH: Integer);
var
  X, Y: Integer;
  CX, CY, DX, DY, Dist, Body, Rim, Spot, Alpha, Shade: Single;
begin
  if RA = nil then
      Exit;
  RA.SetSize(AW, AH);
  CX := (AW - 1) * 0.5;
  CY := (AH - 1) * 0.5;
  for Y := 0 to AH - 1 do
    for X := 0 to AW - 1 do
      begin
        DX := (X - CX) / CX;
        DY := (Y - CY) / CY;
        Dist := Sqrt(DX * DX + DY * DY);
        if Dist >= 1 then
          begin
            RA.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        { A filled body with a soft rim, plus a small brighter spot off centre so
          the head has a direction even when it stops turning. }
        Body := Power(MaxF(0, 1 - Dist / 0.74), 1.10);
        Rim := Power(MaxF(0, 1 - Dist), 3.2) * 0.55;
        Spot := Power(MaxF(0, 1 - Sqrt(Sqr(DX + 0.22) + Sqr(DY + 0.22)) / 0.42), 2.0);
        Alpha := EnsureRange(Body + Rim + Spot * 0.5, 0, 1);
        Shade := EnsureRange(Body * 1.3 + Spot * 0.6, 0, 1);
        RA.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (0.62 + 0.38 * Shade))),
          ClampByte(Round(255 * (0.66 + 0.34 * Shade))),
          ClampByte(Round(255 * (0.72 + 0.28 * Shade))),
          ClampByte(Round(Alpha * 255)));
      end;
  RA.ReadyBits;
end;

procedure TRaceScene.EnsureAssets;
var
  F: string;
begin
  if FOrb.Width > 2 then
      Exit;
  F := ArtifactPath(ASSET_ORB);
  FOrbFromFile := False;
  if FileExists(F) then
    begin
      try
        FOrb.LoadFromFile(F);
        FOrbFromFile := FOrb.Width > 2;
      except
        FOrbFromFile := False;
      end;
    end;
  if not FOrbFromFile then
    begin
      BuildOrbRaster(FOrb, ORB_TEX, ORB_TEX);
      try
        FOrb.SaveToFile(F);
      except
        { A read only directory must not stop the page from drawing. }
      end;
    end;
  FOrb.ReadyBits;
end;

{ One closed rounded track shared by all three engines.  Shared geometry is the
  premise of the page: if the tracks differed, a crossing would say nothing. }
procedure TRaceScene.BuildTrack(const ABox: TDERect);
var
  W, H, CX, CY, Rad, NB, NV, Q, Perim, S, A: Single;
  Cnt, J: Integer;
  P: TVec2;

  function PointAt(const AArc: Single): TVec2;
  var
    S2: Single;
  begin
    S2 := AArc - Perim * Floor(AArc / Perim);
    if S2 < NB then
        Result := Vec2(-NB * 0.5 + S2, H * 0.5)
    else
      begin
        S2 := S2 - NB;
        if S2 < Q then
          begin
            A := Pi * 0.5 - S2 / Rad;
            Result := Vec2(NB * 0.5 + Rad * Cos(A), NV * 0.5 + Rad * Sin(A));
          end
        else
          begin
            S2 := S2 - Q;
            if S2 < NV then
                Result := Vec2(W * 0.5, NV * 0.5 - S2)
            else
              begin
                S2 := S2 - NV;
                if S2 < Q then
                  begin
                    A := -S2 / Rad;
                    Result := Vec2(NB * 0.5 + Rad * Cos(A),
                      -NV * 0.5 + Rad * Sin(A));
                  end
                else
                  begin
                    S2 := S2 - Q;
                    if S2 < NB then
                        Result := Vec2(NB * 0.5 - S2, -H * 0.5)
                    else
                      begin
                        S2 := S2 - NB;
                        if S2 < Q then
                          begin
                            A := Pi * 1.5 - S2 / Rad;
                            Result := Vec2(-NB * 0.5 + Rad * Cos(A),
                              -NV * 0.5 + Rad * Sin(A));
                          end
                        else
                          begin
                            S2 := S2 - Q;
                            if S2 < NV then
                                Result := Vec2(-W * 0.5, -NV * 0.5 + S2)
                            else
                              begin
                                S2 := S2 - NV;
                                A := Pi - S2 / Rad;
                                Result := Vec2(-NB * 0.5 + Rad * Cos(A),
                                  NV * 0.5 + Rad * Sin(A));
                              end;
                          end;
                      end;
                  end;
              end;
          end;
      end;
  end;

begin
  W := ABox[1, 0] - ABox[0, 0];
  H := ABox[1, 1] - ABox[0, 1];
  CX := (ABox[0, 0] + ABox[1, 0]) * 0.5;
  CY := (ABox[0, 1] + ABox[1, 1]) * 0.5;

  { 2.2 sprite widths of margin: the sprite turns with the track and each head is
    also pushed sideways onto its lane, so both offsets have to fit. }
  W := MaxF(W - FSpritePx * 2.2, 80);
  H := MaxF(H - FSpritePx * 2.2, 60);
  Rad := EnsureRange(MinF(W, H) * 0.34, 8, MinF(W, H) * 0.49);
  NB := W - 2 * Rad;
  NV := H - 2 * Rad;
  Q := Pi * Rad * 0.5;
  Perim := 2 * NB + 2 * NV + 4 * Q;
  if Perim < 40 then
      Exit;

  FTrack.Clear;
  Cnt := Ceil(Perim / 2.0);
  for J := 0 to Cnt - 1 do
    begin
      S := J * Perim / Cnt;
      P := PointAt(S);
      FTrack.Add(P[0] + CX, P[1] + CY);
    end;
  P := PointAt(0);
  FTrack.Add(P[0] + CX, P[1] + CY);

  FTrackW := ABox[1, 0] - ABox[0, 0];
  FTrackH := ABox[1, 1] - ABox[0, 1];
  FTrackReady := True;
end;

function TRaceScene.PaceOf(const AIndex, AStep: Integer; const ASpeed,
  ASpread: Single): Double;
begin
  case AIndex of
    0:
      Result := ASpeed * (1 + AMP_A * ASpread *
        Sin(2 * Pi * AStep / PACE_PERIOD + PHASE_A));
    1:
      Result := ASpeed * (1 + AMP_B * ASpread *
        Sin(2 * Pi * AStep / PACE_PERIOD + PHASE_B));
  else
    Result := ASpeed * (1 + AMP_C * ASpread *
      Sin(2 * Pi * AStep / PACE_PERIOD + PHASE_C));
  end;
end;

procedure TRaceScene.StartRunner(const AIndex: Integer);
begin
  if (FTrack = nil) or (FTrack.Count < 3) then
      Exit;
  R[AIndex].Mover.P := FTrack[0]^;
  R[AIndex].Engine.Start(FTrack);
  Inc(R[AIndex].Laps);
end;

{ A full reset is the only place the ribbon is emptied: a lap wrap on its own must
  not touch it, the stage tail is continuous across laps. }
procedure TRaceScene.ResetAll;
var
  I: Integer;
begin
  StepIndex := 0;
  for I := 0 to RUNNERS - 1 do
    begin
      R[I].Dist := 0;
      R[I].LastStep := 0;
      R[I].Laps := 0;
      R[I].N := 0;
      FullSeen[I] := False;
      StartRunner(I);
    end;
  CrossWin := 0;
  CrossTotal := 0;
  LeadMax := 0;
  Sign3[0] := 0;
  Sign3[1] := 0;
  Sign3[2] := 0;
  FStarted := False;
end;

procedure TRaceScene.StepAll(const Ctx: TDemoContext; const ACap, ASpeed,
  ASpread: Single);
var
  DT, V: Double;
  I, K: Integer;
begin
  FCap := Round(ACap);
  for I := 0 to RUNNERS - 1 do
    begin
      R[I].Engine.MaxStepHistoryNum := FCap;
      R[I].Engine.RollSpeed := ROLL_DPS;
    end;

  if not FStarted then
    begin
      { Prime the ribbons so the first painted frame already shows three tails. }
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for K := 0 to 89 do
        begin
          for I := 0 to RUNNERS - 1 do
            begin
              if not R[I].Engine.Active then
                  StartRunner(I);
              V := PaceOf(I, StepIndex, ASpeed, ASpread);
              R[I].LastStep := V * STEP_DT;
              R[I].Dist := R[I].Dist + V * STEP_DT;
              R[I].Ring[StepIndex mod RING_BUF] := R[I].Dist;
              R[I].Engine.MoveSpeed := V;
              R[I].Engine.Progress(STEP_DT);
              { One ribbon sample per simulation step, not per painted frame: the
                auto run paints a few frames but simulates hundreds of steps, and
                the tail has to follow the simulation. }
              ReadRunner(I);
              if (FCap > 0) and (R[I].N >= FCap) then
                  FullSeen[I] := True;
            end;
          Inc(StepIndex);
          UpdateCrossings;
        end;
      Exit;
    end;

  DT := Ctx.Time - FLastTime;
  if (DT < 0) or (DT > 6) then
      DT := 0;
  FLastTime := Ctx.Time;
  FAcc := FAcc + DT;

  K := 0;
  while (FAcc >= STEP_DT) and (K < 240) do
    begin
      { All three engines take the same step at the same instant, so their rings
        share one index and the lead curve compares like with like. }
      for I := 0 to RUNNERS - 1 do
        begin
          if not R[I].Engine.Active then
              StartRunner(I);
          V := PaceOf(I, StepIndex, ASpeed, ASpread);
          R[I].LastStep := V * STEP_DT;
          R[I].Dist := R[I].Dist + V * STEP_DT;
          R[I].Ring[StepIndex mod RING_BUF] := R[I].Dist;
          R[I].Engine.MoveSpeed := V;
          R[I].Engine.Progress(STEP_DT);
          ReadRunner(I);
          if (FCap > 0) and (R[I].N >= FCap) then
              FullSeen[I] := True;
        end;
      Inc(StepIndex);
      UpdateCrossings;
      FAcc := FAcc - STEP_DT;
      Inc(K);
    end;
end;

{ The engine restarts its own recorder every time a runner completes a lap, so
  right after a wrap its list holds only a few nodes and a tail copied straight
  from it would blink short.  The stage therefore keeps its own continuous ribbon:
  one new head sample per step, oldest dropped. }
procedure TRaceScene.ReadRunner(const AIndex: Integer);
var
  P: TBulletMovementStepHistory.POrderStruct;
  Guard, J, Cap: Integer;
  Newest: TVec2;
  NewAngle: Single;
  Found: Boolean;
begin
  Newest := Vec2(0, 0);
  NewAngle := 0;
  Found := False;
  P := R[AIndex].Engine.StepHistory.Current;
  Guard := 0;
  while (P <> nil) and (Guard < 4096) do
    begin
      Newest := P^.Data.Position;
      NewAngle := P^.Data.Angle;
      Found := True;
      Inc(Guard);
      P := P^.Next;
    end;
  if not Found then
      Exit;

  { A wrap may hand the same node twice; appending it again would only add a
    zero length segment, so the tail is left alone. }
  if (R[AIndex].N > 0) and
     (Abs(R[AIndex].Sample[R[AIndex].N - 1][0] - Newest[0]) < 0.01) and
     (Abs(R[AIndex].Sample[R[AIndex].N - 1][1] - Newest[1]) < 0.01) then
    begin
      R[AIndex].Head := Newest;
      Exit;
    end;

  Cap := FCap;
  if Cap < 2 then
      Cap := 2;
  if Cap > MAX_SAMPLES then
      Cap := MAX_SAMPLES;
  if R[AIndex].N >= Cap then
    begin
      for J := 0 to Cap - 2 do
        begin
          R[AIndex].Sample[J] := R[AIndex].Sample[J + 1];
          R[AIndex].Angle[J] := R[AIndex].Angle[J + 1];
        end;
      R[AIndex].N := Cap - 1;
    end;
  R[AIndex].Sample[R[AIndex].N] := Newest;
  R[AIndex].Angle[R[AIndex].N] := NewAngle;
  Inc(R[AIndex].N);
  R[AIndex].Head := Newest;
end;

function TRaceScene.RunnerDistAt(const AIndex, ABack: Integer): Single;
var
  AbsIdx: Integer;
begin
  AbsIdx := StepIndex - 1 - ABack;
  if AbsIdx < 0 then
      Result := 0
  else
      Result := R[AIndex].Ring[AbsIdx mod RING_BUF];
end;

{ Two comets swap places when the sign of their gap changes between two steps.
  All three pairs are tracked while stepping, so the running total survives the
  window sliding past the moment of the pass. }
procedure TRaceScene.UpdateCrossings;
const
  PA: array [0 .. 2] of Integer = (0, 0, 1);
  PB: array [0 .. 2] of Integer = (1, 2, 2);
var
  Pair, S: Integer;
begin
  for Pair := 0 to 2 do
    begin
      if R[PA[Pair]].Dist < R[PB[Pair]].Dist then
          S := -1
      else if R[PA[Pair]].Dist > R[PB[Pair]].Dist then
          S := 1
      else
          S := 0;
      if (S <> 0) and (Sign3[Pair] <> 0) and (S <> Sign3[Pair]) then
          Inc(CrossTotal);
      if S <> 0 then
          Sign3[Pair] := S;
    end;
end;

{ One quad per recorded segment, shifted sideways onto the runner's lane.  Each
  segment is stretched by half a pixel at both ends: two quads that only share an
  edge leave a one pixel dark line at every join, because the edges are anti
  aliased against the background. }
procedure TRaceScene.DrawRibbon(D: TDrawEngine; const AIndex: Integer);
var
  I, Cnt: Integer;
  T, Lane, W0, W1, DX, DY, Len, NX, NY, TX, TY, Lap: Single;
  Quad: TArrayVec2;
  Tmp: TVec2;
  Hue: TDEColor;
begin
  Cnt := R[AIndex].N;
  if Cnt < 2 then
      Exit;
  Hue := R[AIndex].Hue;
  Lane := (AIndex - 1) * LANE_PX;

  SetLength(Quad, 4);
  for I := 1 to Cnt - 1 do
    begin
      T := I / (Cnt - 1);
      W0 := (2.0 + 5.0 * ((I - 1) / (Cnt - 1))) * 0.5;
      W1 := (2.0 + 5.0 * T) * 0.5;

      DX := R[AIndex].Sample[I][0] - R[AIndex].Sample[I - 1][0];
      DY := R[AIndex].Sample[I][1] - R[AIndex].Sample[I - 1][1];
      Len := Sqrt(DX * DX + DY * DY);
      if Len < 0.001 then
          Continue;
      NX := -DY / Len;
      NY := DX / Len;
      TX := DX / Len;
      TY := DY / Len;
      Lap := 0.6;

      Quad[0] := Vec2(R[AIndex].Sample[I - 1][0] - TX * Lap + NX * (Lane + W0),
        R[AIndex].Sample[I - 1][1] - TY * Lap + NY * (Lane + W0));
      Quad[1] := Vec2(R[AIndex].Sample[I][0] + TX * Lap + NX * (Lane + W1),
        R[AIndex].Sample[I][1] + TY * Lap + NY * (Lane + W1));
      Quad[2] := Vec2(R[AIndex].Sample[I][0] + TX * Lap + NX * (Lane - W1),
        R[AIndex].Sample[I][1] + TY * Lap + NY * (Lane - W1));
      Quad[3] := Vec2(R[AIndex].Sample[I - 1][0] - TX * Lap + NX * (Lane - W0),
        R[AIndex].Sample[I - 1][1] - TY * Lap + NY * (Lane - W0));

      if SignedArea(Quad) < 0 then
        begin
          Tmp := Quad[1];
          Quad[1] := Quad[3];
          Quad[3] := Tmp;
        end;

      { Opaque colour mixed towards the panel instead of a translucent one: two
        overlapping translucent quads composite twice and leave a bright ladder
        along the tail.  The fade is unchanged - at the tail the hue sits almost
        on the panel colour, at the head it is the pure hue. }
      D.FillPolygon(Quad, MixCol(PanelColor, Hue, 0.16 + 0.84 * T));
    end;
  SetLength(Quad, 0);
end;

procedure TRaceScene.DrawHeads(D: TDrawEngine);
var
  I, K: Integer;
  Half, Lane, DX, DY, Len, NX, NY, HX, HY: Single;
  Sour: TDERect;
  Hue: TDEColor;
begin
  if FOrb.Width < 3 then
      Exit;
  Sour := RectV2(0, 0, FOrb.Width, FOrb.Height);

  for I := 0 to RUNNERS - 1 do
    begin
      if R[I].N < 1 then
          Continue;
      Hue := R[I].Hue;
      Lane := (I - 1) * LANE_PX;

      { The head sits on the same lane as its tail: the normal comes from the last
        segment, so head and ribbon cannot drift apart. }
      NX := 0;
      NY := 0;
      if R[I].N >= 2 then
        begin
          DX := R[I].Sample[R[I].N - 1][0] - R[I].Sample[R[I].N - 2][0];
          DY := R[I].Sample[R[I].N - 1][1] - R[I].Sample[R[I].N - 2][1];
          Len := Sqrt(DX * DX + DY * DY);
          if Len > 0.001 then
            begin
              NX := -DY / Len;
              NY := DX / Len;
            end;
        end;
      HX := R[I].Head[0] + NX * Lane;
      HY := R[I].Head[1] + NY * Lane;

      { Nested ellipses stand in for a radial gradient: the engine fills flat
        colour, and one flat disc would read as a painted ring, not light. }
      for K := 3 downto 1 do
        begin
          Half := FSpritePx * (0.34 + 0.17 * K);
          D.FillEllipse(RectV2(HX - Half, HY - Half, HX + Half, HY + Half),
            WithAlpha(Hue, 0.085));
        end;
      Half := FSpritePx * 0.5;
      D.DrawPicture(FOrb, Sour, RectV2(HX - Half, HY - Half, HX + Half,
        HY + Half), R[I].Angle[R[I].N - 1], 0.95);
      { A hue dot in the middle of the white body: when two heads overlap for a
        moment, the colour still says which one is which. }
      D.FillEllipse(RectV2(HX - 4, HY - 4, HX + 4, HY + 4), Hue);
      TextAt(D, HX + FSpritePx * 0.55, HY - FSpritePx * 0.95, 30, R[I].Tag, 11,
        Hue);
    end;
end;

procedure TRaceScene.DrawStage(D: TDrawEngine; const Rc: TDERect);
var
  Box: TDERect;
  W, H, GX, GY, VX, VY, Half: Single;
  I, K, Best: Integer;
  Order: array [0 .. RUNNERS - 1] of Integer;
begin
  CellChrome(D, Rc, VioletColor, '01', 'PACK RACE',
    'three recorders, one track, one hue each: the order keeps changing',
    'one track, three recorders');
  Box := CellBoxOf(Rc);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 80) or (H < 120) then
      Exit;

  GY := Box[0, 1] + 14;
  while GY < Box[1, 1] do
    begin
      GX := Box[0, 0] + 14;
      while GX < Box[1, 0] do
        begin
          D.FillBox(RectV2(GX, GY, GX + 1.5, GY + 1.5),
            C(0.30, 0.42, 0.58, 0.14));
          GX := GX + 26;
        end;
      GY := GY + 26;
    end;

  if FTrackReady and (FTrack.Count > 2) then
    begin
      I := 0;
      while I + 2 < FTrack.Count do
        begin
          VX := FTrack[I]^[0];
          VY := FTrack[I]^[1];
          D.DrawLine(Vec2(VX, VY), Vec2(FTrack[I + 2]^[0], FTrack[I + 2]^[1]),
            C(0.35, 0.50, 0.70, 0.22), 1);
          Inc(I, 3);
        end;
    end;

  { Ribbons are drawn back to front - the trailing comet first, the leader last -
    so the leading ribbon is never hidden under a slower one. }
  for I := 0 to RUNNERS - 1 do
      Order[I] := I;
  for I := 0 to RUNNERS - 2 do
    for K := I + 1 to RUNNERS - 1 do
      if R[Order[K]].Dist < R[Order[I]].Dist then
        begin
          Best := Order[I];
          Order[I] := Order[K];
          Order[K] := Best;
        end;
  for I := 0 to RUNNERS - 1 do
      DrawRibbon(D, Order[I]);
  DrawHeads(D);

  if NMin > 0 then
    begin
      Half := FSpritePx * 0.5;
      for I := 0 to RUNNERS - 1 do
        begin
          R[I].Inside := R[I].N > 0;
          for K := 0 to R[I].N - 1 do
            if (R[I].Sample[K][0] - Half < Box[0, 0]) or
              (R[I].Sample[K][0] + Half > Box[1, 0]) or
              (R[I].Sample[K][1] - Half < Box[0, 1]) or
              (R[I].Sample[K][1] + Half > Box[1, 1]) then
              begin
                R[I].Inside := False;
                Break;
              end;
        end;
    end;

  { Three entry legend instead of a colour ramp: the hues name the runners. }
  GX := Box[0, 0];
  GY := Box[1, 1] - 22;
  for I := 0 to RUNNERS - 1 do
    begin
      D.FillBox(RectV2(GX, GY + 3, GX + 10, GY + 13), R[I].Hue);
      TextAt(D, GX + 15, GY, 150, Format('%s  %.0f px/s', [R[I].Tag,
        PaceStep[I] * 60]), 10, InkColor);
      GX := GX + 170;
    end;
end;

procedure TRaceScene.DrawLead(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, M, K: Integer;
  T0: Double;
  Diag: string;
  DMean: array [0 .. MAX_SAMPLES - 1] of Single;
  Val: Single;
begin
  CellChrome(D, Rc, AccentColor, '02', 'LEAD TRACK',
    'measured distance minus the pack mean; where two curves cross, one overtook',
    'distance against the pack mean');
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  M := ChSteps;
  if M < 4 then
    begin
      TextCenter(D, Plot, 'collecting the three windows', 12, MutedColor);
      Exit;
    end;

  for I := 0 to M - 1 do
    begin
      { Index 0 is the oldest sample in the window, so time runs left to right and
        the heads are the right hand edge.  The curves are plotted against the
        pack mean, not against the last place: with the minimum as the zero line a
        curve could only touch zero and nothing would ever cross. }
      DMean[I] := 0;
      for K := 0 to RUNNERS - 1 do
          DMean[I] := DMean[I] + RunnerDistAt(K, M - 1 - I);
      DMean[I] := DMean[I] / RUNNERS;
    end;

  for I := 0 to M - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      Val := RunnerDistAt(0, M - 1 - I) - DMean[I];
      FChart.Data.SetNumber('a', I, Val);
      Val := RunnerDistAt(1, M - 1 - I) - DMean[I];
      FChart.Data.SetNumber('b', I, Val);
      Val := RunnerDistAt(2, M - 1 - I) - DMean[I];
      FChart.Data.SetNumber('c', I, Val);
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;

  T0 := PerfMs;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := PerfMs - T0;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Format('%d steps  /  spread %.0f px  /  %d crossings in view', [M, LeadMax,
    CrossWin]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    CaptionFor(D,
    'a crossing is a place on the track, not a speed spike: the tails say the same',
    'a crossing is a real pass on the track', Rc[1, 0] - Rc[0, 0] - 36), 10,
    MutedColor);
  if CountStr(Diag, 'valid=false') > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TRaceScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'SPREAD';
  Values[0] := Format('%.0f px', [LeadMax]);
  Notes[0] := 'first to last place, in track pixels';
  Accents[0] := AccentColor;
  Labels[1] := 'XING';
  Values[1] := IntToStr(CrossTotal);
  Notes[1] := Format('%d inside this window', [CrossWin]);
  Accents[1] := AmberColor;
  Labels[2] := 'LAPS';
  Values[2] := Format('%d / %d / %d', [R[0].Laps, R[1].Laps, R[2].Laps]);
  Notes[2] := 'closed laps completed by A / B / C';
  Accents[2] := GreenColor;
  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FDrawMs]);
  Notes[3] := Format('chart %.2f ms, %d series', [FChartMs, FChart.SeriesCount]);
  Accents[3] := PinkColor;

  { StatCard needs about 76 px; below that the value would be printed outside its
    own card, so the row degrades to one metric per line. }
  CardH := Rc[1, 1] - Rc[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + K * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K],
            8.5, Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

{ ------------------------------ the readings ------------------------------- }

function TRaceScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay: TPageLayout;
  Box: TDERect;
  Ok: Boolean;
  Diag, S: string;
  I: Integer;
begin
  Ok := True;
  S := '';
  for I := 0 to RUNNERS - 1 do
      S := S + BoolToStr(FullSeen[I], True) + ' ';
  ALog.Add(Format('race:engine a=%d b=%d c=%d cap=%d seen=%s', [R[0].N, R[1].N,
    R[2].N, FCap, Trim(S)]));
  ALog.Add(Format('race:pace a=%.2f b=%.2f c=%.2f px/step speed=%.0f spread=%.2f',
    [PaceStep[0], PaceStep[1], PaceStep[2], FSpeed, FSpread]));
  ALog.Add(Format('race:lead max=%.1f px  dist=%.0f/%.0f/%.0f', [LeadMax,
    R[0].Dist, R[1].Dist, R[2].Dist]));
  ALog.Add(Format('race:cross window=%d total=%d', [CrossWin, CrossTotal]));
  ALog.Add(Format('race:inside a=%s b=%s c=%s', [BoolToStr(R[0].Inside, True),
    BoolToStr(R[1].Inside, True), BoolToStr(R[2].Inside, True)]));
  ALog.Add(Format('race:rows nmin=%d chsteps=%d chartrows=%d', [NMin, ChSteps,
    FChartRows]));
  ALog.Add(Format('race:track pts=%d w=%.0f h=%.0f sprite=%.0f', [FTrack.Count,
    FTrackW, FTrackH, FSpritePx]));

  ALog.Add('chart:rows=' + IntToStr(FChartRows) + ' series=' +
    IntToStr(FChart.SeriesCount));
  Diag := FChart.LastDiagnostics;
  ALog.Add('chart:diag=' + StringReplace(Diag, sLineBreak, ' | ',
    [rfReplaceAll]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));

  Lay := LayoutOf(1600, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('race:box 1600x900 stage=%.0fx%.0f signal=%.0fx%.0f cards=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    Lay.CardRow[1, 1] - Lay.CardRow[0, 1]]));
  Lay := LayoutOf(1240, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('race:box 1240x900 stage=%.0fx%.0f signal=%.0fx%.0f cards=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    Lay.CardRow[1, 1] - Lay.CardRow[0, 1]]));

  for I := 0 to RUNNERS - 1 do
    if not FullSeen[I] then
      begin
        ALog.Add('race:fail recorder ' + R[I].Tag +
          ' never filled its window');
        Ok := False;
      end;
  { A chart drawn from fewer steps than a window would hide the very overtakes it
    exists to show, so the page refuses to call itself done too early. }
  if ChSteps < 20 then
    begin
      ALog.Add(Format('race:fail only %d steps of lead history', [ChSteps]));
      Ok := False;
    end;
  for I := 0 to RUNNERS - 1 do
    if not R[I].Inside then
      begin
        ALog.Add('race:fail runner ' + R[I].Tag + ' left the stage box');
        Ok := False;
      end;
  { The overtakes have to happen inside the window that is on screen: counting only
    the running total would let start up jitter pass for a race. }
  if CrossWin < 2 then
    begin
      ALog.Add(Format('race:fail only %d overtakes inside the window',
        [CrossWin]));
      Ok := False;
    end;
  if FChart.SeriesCount <> RUNNERS then
    begin
      ALog.Add('race:fail chart does not hold three series');
      Ok := False;
    end;
  if (CountStr(Diag, 'valid=true') < RUNNERS) or
    (CountStr(Diag, 'valid=false') > 0) then
    begin
      ALog.Add('race:fail a chart series is not valid');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('race:fail chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('race:state=ok')
  else
      ALog.Add('race:state=fail');
  Result := Ok;
end;

procedure TRaceScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  W, H, Speed, Spread: Single;
  T0: Double;
  I, M, K: Integer;
  DTop, DBot: Single;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  FSpritePx := EnsureRange(MinF(W, H) * 0.095, 20, 34);

  if (not FTrackReady) or (Abs(W - FTrackW) > 0.5) or
    (Abs(H - FTrackH) > 0.5) then
    begin
      BuildTrack(Box);
      ResetAll;
    end;

  Speed := Ctx.LiveParam[1];
  Spread := Ctx.LiveParam[2];
  FSpeed := Speed;
  FSpread := Spread;

  T0 := PerfMs;
  StepAll(Ctx, Ctx.LiveParam[0], Speed, Spread);

  NMin := MAX_SAMPLES;
  for I := 0 to RUNNERS - 1 do
      if R[I].N < NMin then
          NMin := R[I].N;
  if NMin = MAX_SAMPLES then
      NMin := 0;
  for I := 0 to RUNNERS - 1 do
    if (FCap > 0) and (R[I].N >= FCap) then
        FullSeen[I] := True;
  ChSteps := StepIndex;
  if ChSteps > FCap then
      ChSteps := FCap;
  if ChSteps > MAX_SAMPLES then
      ChSteps := MAX_SAMPLES;

  for I := 0 to RUNNERS - 1 do
      PaceStep[I] := R[I].LastStep;

  { The gap between the leader and the last place, and the overtakes inside the
    window.  The running total is kept while stepping, so an overtake is not lost
    when the window slides past it. }
  LeadMax := 0;
  CrossWin := 0;
  if ChSteps >= 4 then
    begin
      for M := 0 to ChSteps - 1 do
        begin
          DTop := RunnerDistAt(0, M);
          DBot := DTop;
          for I := 1 to RUNNERS - 1 do
            begin
              DTop := MaxF(DTop, RunnerDistAt(I, M));
              DBot := MinF(DBot, RunnerDistAt(I, M));
            end;
          if (DTop - DBot) > LeadMax then
              LeadMax := DTop - DBot;
        end;

      for M := 0 to ChSteps - 2 do
        for I := 0 to RUNNERS - 2 do
          for K := I + 1 to RUNNERS - 1 do
            if ((RunnerDistAt(I, M) - RunnerDistAt(K, M)) *
              (RunnerDistAt(I, M + 1) - RunnerDistAt(K, M + 1))) < 0 then
                Inc(CrossWin);
    end;

  DrawHeader(D, Ctx, '295 RACE', 'PACK RACE',
    'three engines, three recorders, one track: the chart is the running order and its crossings are overtakes');
  DrawStage(D, Lay.StageCell);
  DrawLead(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := PerfMs - T0;
  DrawFooter(D, Ctx,
    'each ribbon comes from its own recorder; the curves come from accumulated distance, so a crossing is a real pass');
end;

procedure TRaceScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

function NewPackRaceScene: TDemoScene;
begin
  Result := TRaceScene.Create;
end;

end.
