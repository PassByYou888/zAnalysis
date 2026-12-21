{ Delphi 13 / FMX demo _294_SpeedRampLab, ported to Lazarus 4.8 + FPC 3.2.2.

  Concept kept from the original: one engine walks a closed rounded track while the
  speed commanded into it swells and lulls.  Every recorded step keeps the command
  that produced it, so the measured pace can be compared with the commanded pace
  and the ribbon is coloured by the *measured* value, never by the command.

  Port notes
  ----------
  * The FMX form and its paint box are replaced by RenderDemo.Host, which owns the
    window, the deck sidebar and the snapshot plumbing.
  * The head sprite is still a file beside the exe (_294_SpeedRampLab_orb.png) and
    is regenerated from arithmetic when the file is missing.
  * Drawing goes through Z.DrawEngine exactly as before: FillPolygon for the
    ribbon quads, DrawPicture for the sprite, the chart library for the two curves.
}

unit _294_SpeedRampLabScene;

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

  { Engine cadence.  One recorded step is exactly STEP_DT of simulated time. }
  STEP_DT = 1 / 60;
  ROLL_DPS = 180000;

  { One turn of a closed rounded track: two long straights, two short ones and
    four quarter turns.  A single lap keeps the geometry readable and the pace
    difference visible along the visible tail. }
  LAPS = 3;
  PTS_PER_LAP = 900;

  MAX_SAMPLES = 96;
  CMD_BUF = 1024;

  CAP_MIN = 8;
  CAP_MAX = 72;
  CAP_DEF = 60;
  SPEED_MIN = 200;
  SPEED_MAX = 1600;
  SPEED_DEF = 700;
  MOD_MIN = 0.00;
  MOD_MAX = 0.90;
  MOD_DEF = 0.65;

  { Length of the commanded speed cycle in steps: one swell and one lull in half
    a second, slow enough to read along the tail and fast enough to see it move. }
  PACE_PERIOD = 30.0;

  { Page grid, shared with the rest of the 29x family. }
  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  { The engine only talks to its host through this interface.  The callbacks stay
    empty on purpose: this page samples the recorder instead of reacting to steps. }
  TSpeedMover = class(TCore_InterfacedObject_Intermediate,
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

  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TSpeedRampScene = class(TDemoScene)
  private
    FMover: TSpeedMover;
    FEngine: TBulletMovementEngine;
    FPath: TV2L;
    FOrb: TMRaster;
    FOrbFromFile: Boolean;

    { One entry per recorded sample, oldest first, in stage pixels. }
    Samples: array [0 .. MAX_SAMPLES - 1] of TVec2;
    Angles: array [0 .. MAX_SAMPLES - 1] of TGeoFloat;
    Pace: array [0 .. MAX_SAMPLES - 1] of Single;
    Cmd: array [0 .. MAX_SAMPLES - 1] of Single;
    Ramp: array [0 .. MAX_SAMPLES - 1] of Single;
    N: Integer;

    { Commanded pixels per step, ring buffered, so a recorded interval can be
      paired with the command that produced it: the recorder only stores geometry. }
    CmdRing: array [0 .. CMD_BUF - 1] of Single;
    StepIndex: Integer;

    Head: TVec2;
    StepMin: Single;
    StepMean: Single;
    StepMax: Single;
    TrackErr: Single;
    SeenErr: Single;
    Inside: Boolean;
    SeenFull: Boolean;
    SeenRatio: Single;
    Restarts: Integer;
    FSteps: Integer;

    { Stage box the geometry lives in, kept for the containment test. }
    BoxL, BoxT, BoxR, BoxB: Single;

    FPathW: Single;
    FPathH: Single;
    FPathReady: Boolean;

    FStarted: Boolean;
    FLastTime: Double;
    FAcc: Double;

    FChart: TChart;
    FChartOk: Boolean;
    FChartRenders: Integer;
    FChartRows: Integer;
    FChartError: string;
    FChartMs: Double;

    FCap: Integer;
    FSpritePx: Single;
    FDrawMs: Double;
    FMod: Single;
    FSpeed: Single;
    FSlow: Single;
    FFast: Single;

    procedure EnsureAssets;
    procedure BuildOrbRaster(var R: TMRaster; const AW, AH: Integer);
    procedure BuildPath(const ABox: TDERect);
    procedure Restart;
    procedure Prime(const ASpeed, AMod: Single; const ASteps: Integer);
    procedure StepEngine(const Ctx: TDemoContext; const ACap, ASpeed,
      AMod: Single);
    procedure ReadChannel;
    procedure ComputeRamp(const ASpeed, AMod: Single);
    function RampColor(const T: Single; const Alpha: Single): TDEColor;
    procedure DrawRibbon(D: TDrawEngine);
    procedure DrawHead(D: TDrawEngine);
    procedure DrawLegend(D: TDrawEngine; const R: TDERect);
    procedure DrawStage(D: TDrawEngine; const R: TDERect);
    procedure DrawSignal(D: TDrawEngine; const R: TDERect);
    procedure DrawCards(D: TDrawEngine; const R: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSpeedRampScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function WithAlpha(const A: TDEColor; const Alpha: Single): TDEColor;
begin
  Result := C(A[0], A[1], A[2], EnsureRange(Alpha, 0, 1));
end;

{ Signed shoelace area.  A quad wound the other way has a negative area, and a
  backend that guards on the sign would drop it without any error, so the winding
  is normalised by the caller. }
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

{ DrawText does not clip, so a caption wider than its cell paints over its
  neighbour.  Measure first, with the backend's 17 percent width under-report
  corrected, and let the caller supply a shorter wording. }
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
  { DrawText does not clip, so a note wider than its cell would paint over its
    neighbour.  The short wording is used whenever the long one does not fit. }
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.024, 0.035, 0.055, 1));
  D.DrawBox(Box, C(0.20, 0.28, 0.40, 0.55), 1);
end;

{ ------------------------------- the mover -------------------------------- }

function TSpeedMover.GetBulletPosition: TVec2;
begin
  Result := P;
end;

procedure TSpeedMover.SetBulletPosition(const Value: TVec2);
begin
  P := Value;
end;

function TSpeedMover.GetBulletRollAngle: TGeoFloat;
begin
  Result := A;
end;

procedure TSpeedMover.SetBulletRollAngle(const Value: TGeoFloat);
begin
  A := Value;
end;

procedure TSpeedMover.StartBulletMovement;
begin
end;

procedure TSpeedMover.DoneBulletMovement;
begin
end;

procedure TSpeedMover.StartBulletRoll;
begin
end;

procedure TSpeedMover.DoneBulletRoll;
begin
end;

procedure TSpeedMover.StopBullet;
begin
end;

procedure TSpeedMover.PauseBullet;
begin
end;

procedure TSpeedMover.ResumeBullet;
begin
end;

procedure TSpeedMover.BulletStep(OldStep, NewStep: TBulletMovementStepData);
begin
end;

procedure TSpeedMover.BulletProgress(deltaTime: Double);
begin
end;

{ ------------------------------- the scene -------------------------------- }

constructor TSpeedRampScene.Create;
begin
  Meta.FileBase := '_294_SpeedRampLab';
  Meta.Title := 'SPEED RAMP';
  Meta.Subtitle :=
    'the same track walked at a varying pace: colour is the measured step, not the command';
  Meta.Description :=
    'Z.BulletMovementEngine + a sine pace profile -> ribbon coloured by measured pace -> command vs measurement plotted';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'HISTORY', CAP_MIN, CAP_MAX, CAP_DEF, ' pts');
  SetLiveParamSpec(1, 'SPEED', SPEED_MIN, SPEED_MAX, SPEED_DEF, ' px/s');
  SetLiveParamSpec(2, 'MOD', MOD_MIN, MOD_MAX, MOD_DEF, ' x');

  FMover := TSpeedMover.Create;
  FEngine := TBulletMovementEngine.Create;
  FEngine.OnInterface := FMover;
  FPath := TV2L.Create;
  FOrb := TMRaster.Create;
  FOrbFromFile := False;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'PACE PER STEP';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  { Two curves in a narrow plot: a legend inside it would sit on the data, so it
    goes above the plot area. }
  FChart.Legend.Position := clpTop;
  FChart.Data.AddColumn('i');
  FChart.Data.AddColumn('cmd');
  FChart.Data.AddColumn('got');
  { smooth=false on purpose: a spline through 1/60 s samples overshoots on the
    steep parts of the swell and the overshoot is clipped, which reads as a broken
    curve instead of a fast one. }
  with FChart.AddSeries('line', 'i', 'cmd',
    'smooth=false;linewidth=2.0;marker=none') do
    begin
      Name := 'commanded';
      Color := C(1.00, 0.72, 0.30, 1);
    end;
  with FChart.AddSeries('line', 'i', 'got',
    'smooth=false;linewidth=2.4;marker=none') do
    begin
      Name := 'measured';
      Color := C(0.40, 0.86, 1.00, 1);
    end;

  FChartOk := False;
  FChartError := '';
  FChartRows := 0;
  FChartMs := 0;
  FChartRenders := 0;

  N := 0;
  StepIndex := 0;
  Head := Vec2(0, 0);
  StepMin := 0;
  StepMean := 0;
  StepMax := 0;
  TrackErr := 0;
  SeenErr := 0;
  Inside := True;
  SeenFull := False;
  SeenRatio := 0;
  Restarts := 0;
  FSteps := 0;
  FPathReady := False;
  FStarted := False;
  FCap := CAP_DEF;
  FSpritePx := 36;
  FDrawMs := 0;
  FSpeed := SPEED_DEF;
  FMod := MOD_DEF;
  FSlow := 0;
  FFast := 0;
  BoxL := 0;
  BoxT := 0;
  BoxR := 0;
  BoxB := 0;
end;

destructor TSpeedRampScene.Destroy;
begin
  FChart.Free;
  FOrb.Free;
  FPath.Free;
  FEngine.Free;
  FMover.Free;
  inherited;
end;

{ An orb is arithmetic: a hot core, a halo that falls off with the squared
  radius, and a six lobed modulation that reads as rays.  Painted once and written
  beside the exe, where real artwork of the same size may replace it. }
procedure TSpeedRampScene.BuildOrbRaster(var R: TMRaster; const AW,
  AH: Integer);
var
  X, Y: Integer;
  CX, CY, DX, DY, Dist, Ang, Halo, Core, Rays, Alpha, Shade: Single;
begin
  if R = nil then
      Exit;
  R.SetSize(AW, AH);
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
            R.Pixel[X, Y] := RColor(0, 0, 0, 0);
            Continue;
          end;
        { A filled disc with a soft rim rather than a tight glow: the sprite is
          drawn at 0.92 alpha on the head and must read as a solid body at the
          end of a ribbon that is already 13 px wide. }
        Core := Power(MaxF(0, 1 - Dist / 0.68), 1.20);
        Halo := Power(MaxF(0, 1 - Dist), 2.6) * 0.40;
        Ang := ArcTan2(DY, DX);
        Rays := 0.82 + 0.18 * Power(Abs(Cos(Ang * 3)), 6);
        Alpha := EnsureRange(Core + Halo * Rays, 0, 1);
        Shade := EnsureRange(Core * 1.4, 0, 1);
        R.Pixel[X, Y] := RColor(
          ClampByte(Round(255 * (0.98 + 0.02 * Shade))),
          ClampByte(Round(255 * (0.62 + 0.34 * Shade))),
          ClampByte(Round(255 * (0.30 + 0.56 * Shade))),
          ClampByte(Round(Alpha * 255)));
      end;
  R.ReadyBits;
end;

procedure TSpeedRampScene.EnsureAssets;
var
  F: string;
begin
  if FOrb.Width > 2 then
      Exit;
  { ArtifactPath resolves against the exe folder and prefixes the exe name, so a
    copied exe finds its sprite beside itself and nowhere else. }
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

{ A closed rounded track, walked by arc length.  Knowing the perimeter up front
  lets the tail cover a planned share of the lap: at 700 px/s a 60 step window is
  about 700 px of track, so the perimeter is kept near 1700 px and roughly 40 % of
  the lap stays lit. }
procedure TSpeedRampScene.BuildPath(const ABox: TDERect);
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

  { The sprite turns with the track, so its corners need the full diagonal of room
    on every bend; 1.6 sprite widths is the margin the original used and it keeps
    the head inside the box on the tightest corner. }
  W := MaxF(W - FSpritePx * 1.6, 80);
  H := MaxF(H - FSpritePx * 1.6, 60);
  Rad := EnsureRange(MinF(W, H) * 0.34, 8, MinF(W, H) * 0.49);
  NB := W - 2 * Rad;
  NV := H - 2 * Rad;
  Q := Pi * Rad * 0.5;
  Perim := 2 * NB + 2 * NV + 4 * Q;
  if Perim < 40 then
      Exit;

  FPath.Clear;
  Cnt := Ceil(Perim / 2.0);
  for J := 0 to Cnt - 1 do
    begin
      S := J * Perim / Cnt;
      P := PointAt(S);
      FPath.Add(P[0] + CX, P[1] + CY);
    end;
  { Close the lap exactly: PointAt(0) is the point the walk started from. }
  P := PointAt(0);
  FPath.Add(P[0] + CX, P[1] + CY);

  FPathW := ABox[1, 0] - ABox[0, 0];
  FPathH := ABox[1, 1] - ABox[0, 1];
  FPathReady := True;
end;

procedure TSpeedRampScene.Restart;
begin
  if (FPath = nil) or (FPath.Count < 3) then
      Exit;
  FMover.P := FPath[0]^;
  FEngine.Start(FPath);
  { The recorder starts empty, so the command ring must start empty as well, or a
    sample would be paired with the command of a previous lap. }
  StepIndex := 0;
  Inc(Restarts);
end;

{ A closed lap ends by stopping the engine, and a stopped engine carries no
  history, so without this the tail would vanish for a full second on every lap
  boundary.  The end of a lap and its start are the same point of the track, so
  refilling the window at once keeps the picture continuous instead of flashing an
  empty stage. }
procedure TSpeedRampScene.Prime(const ASpeed, AMod: Single;
  const ASteps: Integer);
var
  K: Integer;
  V: Double;
begin
  for K := 1 to ASteps do
    begin
      V := ASpeed * (1 + AMod * Sin(2 * Pi * StepIndex / PACE_PERIOD));
      CmdRing[StepIndex mod CMD_BUF] := V * STEP_DT;
      Inc(StepIndex);
      FEngine.MoveSpeed := V;
      FEngine.Progress(STEP_DT);
      Inc(FSteps);
    end;
end;

procedure TSpeedRampScene.StepEngine(const Ctx: TDemoContext; const ACap,
  ASpeed, AMod: Single);
var
  DT, V: Double;
  I: Integer;
begin
  FCap := Round(ACap);
  FEngine.MaxStepHistoryNum := FCap;
  FEngine.RollSpeed := ROLL_DPS;

  if not FStarted then
    begin
      { Prime the recorder so the first painted frame already carries a tail
        instead of a single dot. }
      FStarted := True;
      FLastTime := Ctx.Time;
      FAcc := 0;
      for I := 0 to 89 do
        begin
          if not FEngine.Active then
            begin
              Restart;
              Prime(ASpeed, AMod, 12);
            end;
          V := ASpeed * (1 + AMod * Sin(2 * Pi * StepIndex / PACE_PERIOD));
          CmdRing[StepIndex mod CMD_BUF] := V * STEP_DT;
          Inc(StepIndex);
          FEngine.MoveSpeed := V;
          FEngine.Progress(STEP_DT);
      Inc(FSteps);
        end;
      Exit;
    end;

  DT := Ctx.Time - FLastTime;
  if (DT < 0) or (DT > 6) then
      DT := 0;
  FLastTime := Ctx.Time;
  FAcc := FAcc + DT;

  I := 0;
  while (FAcc >= STEP_DT) and (I < 240) do
    begin
      if not FEngine.Active then
        begin
          Restart;
          Prime(ASpeed, AMod, FCap);
        end;
      { The engine reads MoveSpeed on every Progress call, so the pace profile is
        applied step by step and the track is walked at a varying speed. }
      V := ASpeed * (1 + AMod * Sin(2 * Pi * StepIndex / PACE_PERIOD));
      CmdRing[StepIndex mod CMD_BUF] := V * STEP_DT;
      Inc(StepIndex);
      FEngine.MoveSpeed := V;
      FEngine.Progress(STEP_DT);
      Inc(FSteps);
      FAcc := FAcc - STEP_DT;
      Inc(I);
    end;
end;

procedure TSpeedRampScene.ReadChannel;
var
  P: TBulletMovementStepHistory.POrderStruct;
  I, Guard, AbsIdx: Integer;
  D, DX, DY, Total, CmdPx, Err, Ratio: Single;
begin
  N := 0;
  Guard := 0;
  P := FEngine.StepHistory.Current;
  while (P <> nil) and (N < MAX_SAMPLES) and (Guard < 4096) do
    begin
      Samples[N] := P^.Data.Position;
      Angles[N] := P^.Data.Angle;
      Inc(N);
      Inc(Guard);
      P := P^.Next;
    end;

  StepMin := 0;
  StepMean := 0;
  StepMax := 0;
  TrackErr := 0;
  Inside := True;
  if N = 0 then
      Exit;

  Total := 0;
  for I := 1 to N - 1 do
    begin
      DX := Samples[I][0] - Samples[I - 1][0];
      DY := Samples[I][1] - Samples[I - 1][1];
      D := Sqrt(DX * DX + DY * DY);
      { The recorder hands its window back oldest first, so sample I sits at
        StepIndex - N + I and the segment ending on it was produced by that very
        command.  Pairing it backwards reads as a 360 % error, which is how this
        ordering was established. }
      AbsIdx := StepIndex - N + I;
      CmdPx := 0;
      if AbsIdx >= 0 then
          CmdPx := CmdRing[AbsIdx mod CMD_BUF];
      { Pace is reported per step, the unit the chart and the legend both use;
        multiply by 60 for px/s. }
      Pace[I] := D;
      Cmd[I] := CmdPx;
      if CmdPx > 0.05 then
        begin
          Err := Abs(D - CmdPx) / CmdPx * 100;
          if Err > TrackErr then
              TrackErr := Err;
        end;
      Total := Total + D;
      if (StepMin = 0) or (D < StepMin) then
          StepMin := D;
      if D > StepMax then
          StepMax := D;
    end;
  if N >= 2 then
    begin
      Pace[0] := Pace[1];
      Cmd[0] := Cmd[1];
      StepMean := Total / (N - 1);
    end
  else
      StepMean := 0;

  Head := Vec2(Samples[N - 1][0], Samples[N - 1][1]);

  { The containment test needs the stage box, which is only known where the layout
    is, so it runs in DrawStage; here the flag is seeded so an empty recorder
    cannot pass it. }
  Inside := N > 0;

  if N >= FCap then
      SeenFull := True;
  if StepMin > 0.01 then
    begin
      Ratio := StepMax / StepMin;
      if Ratio > SeenRatio then
          SeenRatio := Ratio;
    end;
  if TrackErr > SeenErr then
      SeenErr := TrackErr;
end;

{ Colour is decided by pace, not by age: a segment's place on the ramp is where
  its measured pace sits between the slowest and the fastest pace the current
  modulation can produce.  Using the commanded range, rather than the observed
  minimum and maximum, keeps the colours still while the head moves. }
procedure TSpeedRampScene.ComputeRamp(const ASpeed, AMod: Single);
var
  I: Integer;
begin
  FSlow := ASpeed * (1 - AMod) * STEP_DT;
  FFast := ASpeed * (1 + AMod) * STEP_DT;
  if FFast - FSlow < 0.5 then
    begin
      FSlow := FSlow - 0.25;
      FFast := FFast + 0.25;
    end;
  for I := 0 to N - 1 do
      Ramp[I] := EnsureRange((Pace[I] - FSlow) / (FFast - FSlow), 0, 1);
end;

{ Five stops, cool to hot.  A single lerp between two colours loses the middle of
  the ramp, and the middle is where the eye reads "cruising". }
function TSpeedRampScene.RampColor(const T: Single;
  const Alpha: Single): TDEColor;
const
  STOPS: array [0 .. 4, 0 .. 2] of Single =
    ((0.20, 0.36, 0.98), (0.15, 0.80, 0.95), (0.40, 0.92, 0.45),
     (1.00, 0.84, 0.24), (1.00, 0.32, 0.16));
var
  K, Seg: Single;
  I: Integer;
begin
  K := EnsureRange(T, 0, 1) * 4;
  I := Trunc(K);
  if I > 3 then
      I := 3;
  Seg := K - I;
  Result := C(STOPS[I, 0] + (STOPS[I + 1, 0] - STOPS[I, 0]) * Seg,
    STOPS[I, 1] + (STOPS[I + 1, 1] - STOPS[I, 1]) * Seg,
    STOPS[I, 2] + (STOPS[I + 1, 2] - STOPS[I, 2]) * Seg, Alpha);
end;

{ One quad per recorded segment; neighbouring quads share their edge, so no pixel
  is blended twice.  Width tapers with age, colour comes from the measured pace of
  that very segment. }
procedure TSpeedRampScene.DrawRibbon(D: TDrawEngine);
var
  I: Integer;
  T, W0, W1, DX, DY, Len, NX, NY, X0, Y0, X1, Y1: Single;
  Quad: TArrayVec2;
  Tmp: TVec2;
begin
  if N < 2 then
      Exit;
  SetLength(Quad, 4);
  for I := 1 to N - 1 do
    begin
      T := I / (N - 1);
      W0 := (5.0 + 13.0 * ((I - 1) / (N - 1))) * 0.5;
      W1 := (5.0 + 13.0 * T) * 0.5;

      X0 := Samples[I - 1][0];
      Y0 := Samples[I - 1][1];
      X1 := Samples[I][0];
      Y1 := Samples[I][1];
      DX := X1 - X0;
      DY := Y1 - Y0;
      Len := Sqrt(DX * DX + DY * DY);
      if Len < 0.001 then
          Continue;
      NX := -DY / Len;
      NY := DX / Len;

      Quad[0] := Vec2(X0 + NX * W0, Y0 + NY * W0);
      Quad[1] := Vec2(X1 + NX * W1, Y1 + NY * W1);
      Quad[2] := Vec2(X1 - NX * W1, Y1 - NY * W1);
      Quad[3] := Vec2(X0 - NX * W0, Y0 - NY * W0);

      { A clockwise quad has a negative signed area and a guarded backend would
        drop it without any error, so the winding is normalised here rather than
        relied upon. }
      if SignedArea(Quad) < 0 then
        begin
          Tmp := Quad[1];
          Quad[1] := Quad[3];
          Quad[3] := Tmp;
        end;

      D.FillPolygon(Quad, RampColor(Ramp[I], 0.14 + 0.84 * T));
    end;
  SetLength(Quad, 0);
end;

procedure TSpeedRampScene.DrawHead(D: TDrawEngine);
var
  Half: Single;
  I: Integer;
  Sour: TDERect;
begin
  if (N < 1) or (FOrb.Width < 3) then
      Exit;
  Sour := RectV2(0, 0, FOrb.Width, FOrb.Height);
  { Four nested ellipses at a low alpha stand in for a radial gradient: the engine
    fills flat colour, and one flat disc reads as a painted ring instead of light.
    Largest first, so the centre stacks to about 0.36. }
  for I := 4 downto 1 do
    begin
      Half := FSpritePx * (0.30 + 0.16 * I);
      D.FillEllipse(RectV2(Head[0] - Half, Head[1] - Half, Head[0] + Half,
        Head[1] + Half), WithAlpha(RampColor(Ramp[N - 1], 1), 0.09));
    end;
  { The head carries the colour of the segment it leads, so the pace is read at
    the bright end of the ribbon as well as along it. }
  Half := FSpritePx * 0.5;
  D.DrawPicture(FOrb, Sour, RectV2(Head[0] - Half, Head[1] - Half,
    Head[0] + Half, Head[1] + Half), Angles[N - 1], 0.92);
end;

{ The calibration strip.  Without it the colours are decoration; with it the reader
  can name the pace behind any pixel of the tail. }
procedure TSpeedRampScene.DrawLegend(D: TDrawEngine; const R: TDERect);
var
  X, Y, W, Step, T: Single;
  I: Integer;
begin
  W := R[1, 0] - R[0, 0];
  if W < 30 then
      Exit;
  Y := R[0, 1] + (R[1, 1] - R[0, 1]) * 0.5;
  Step := W / 96;
  X := R[0, 0];
  I := 0;
  while (I < 96) and (X < R[1, 0]) do
    begin
      T := I / 95;
      D.FillBox(RectV2(X, Y - 4, X + Step + 0.6, Y + 4), RampColor(T, 0.95));
      X := X + Step;
      Inc(I);
    end;
  D.DrawBox(RectV2(R[0, 0], Y - 4, R[1, 0], Y + 4), C(0.5, 0.6, 0.75, 0.35), 1);
end;

procedure TSpeedRampScene.DrawStage(D: TDrawEngine; const R: TDERect);
var
  Box, Legend: TDERect;
  W, H, GX, GY, VX, VY, Half, TX, TY, TW: Single;
  I: Integer;
  S: string;
begin
  CellChrome(D, R, VioletColor, '01', 'SPEED RAMP',
    'colour is the measured pace of each segment, never the command',
    'colour is measured pace, not the command');
  Box := CellBoxOf(R);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 80) or (H < 120) then
      Exit;
  BoxL := Box[0, 0];
  BoxT := Box[0, 1];
  BoxR := Box[1, 0];
  BoxB := Box[1, 1];

  { Dot grid, so the eye has a fixed frame of reference while the head moves. }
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

  { The faint guide shows the figure the recorder is walking. }
  if FPathReady and (FPath.Count > 2) then
    begin
      I := 0;
      while I + 2 < FPath.Count do
        begin
          VX := FPath[I]^[0];
          VY := FPath[I]^[1];
          D.DrawLine(Vec2(VX, VY), Vec2(FPath[I + 2]^[0], FPath[I + 2]^[1]),
            C(0.35, 0.50, 0.70, 0.22), 1);
          Inc(I, 3);
        end;
    end;

  DrawRibbon(D);
  DrawHead(D);

  { A pace dial next to the head: the same number the colour encodes.  It is kept
    inside the box, because the head can reach the right hand edge. }
  if N > 1 then
    begin
      S := Format('%.1f px/step', [Pace[N - 1]]);
      TW := D.GetTextSize(S, 10)[0] * 1.20;
      TX := Head[0] + FSpritePx * 0.6;
      TY := Head[1] - FSpritePx * 0.85;
      if TX + TW > Box[1, 0] - 6 then
          TX := Head[0] - FSpritePx * 0.6 - TW;
      if TX < Box[0, 0] + 4 then
          TX := Box[0, 0] + 4;
      if TY < Box[0, 1] + 4 then
          TY := Head[1] + FSpritePx * 0.6;
      if TY > Box[1, 1] - 46 then
          TY := Box[1, 1] - 46;
      TextAt(D, TX, TY, TW + 6, S, 10, RampColor(Ramp[N - 1], 1));
    end;

  { Any sample outside the box would be a geometry bug, so it is checked where the
    box is actually known. }
  if N > 0 then
    begin
      Inside := True;
      Half := FSpritePx * 0.5;
      for I := 0 to N - 1 do
        if (Samples[I][0] - Half < Box[0, 0]) or
          (Samples[I][0] + Half > Box[1, 0]) or
          (Samples[I][1] - Half < Box[0, 1]) or
          (Samples[I][1] + Half > Box[1, 1]) then
          begin
            Inside := False;
            Break;
          end;
    end;

  Legend := RectV2(Box[0, 0], Box[1, 1] - 34, Box[1, 0], Box[1, 1] - 22);
  DrawLegend(D, Legend);
  TextAt(D, Legend[0, 0], Legend[1, 1] + 2, 120,
    Format('slow  %.1f px', [FSlow]), 10, MutedColor);
  TextAt(D, Legend[1, 0] - 130, Legend[1, 1] + 2, 152,
    Format('fast  %.1f px', [FFast]), 10, MutedColor);
end;

procedure TSpeedRampScene.DrawSignal(D: TDrawEngine; const R: TDERect);
var
  Box, Plot: TDERect;
  I, M: Integer;
  T0: Double;
  Diag: string;
begin
  CellChrome(D, R, AccentColor, '02', 'PACE TRACK',
    'the pace commanded into the engine, and the pace the recorder measured back',
    'commanded pace against measured pace');
  Box := CellBoxOf(R);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  if N < 4 then
    begin
      TextCenter(D, Plot, 'collecting a recorder window', 12, MutedColor);
      TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
        'waiting for the engine to fill the window', 10, InkColor);
      Exit;
    end;

  M := N;
  for I := 0 to M - 1 do
    begin
      FChart.Data.SetNumber('i', I, I);
      FChart.Data.SetNumber('cmd', I, Cmd[I]);
      FChart.Data.SetNumber('got', I, Pace[I]);
    end;
  FChart.Data.RowCount := M;
  FChartRows := M;
  FChart.ClearReferences;
  FChart.AddReferenceLine(StepMean, cadHorizontal, 'mean');

  { PerfMs is the only clock fine enough here: Now has a ~15 ms tick, which would
    round a sub millisecond chart render to zero. }
  T0 := PerfMs;
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  FChartMs := PerfMs - T0;
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';
  Diag := FChart.LastDiagnostics;

  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 6, R[1, 0] - R[0, 0] - 36,
    Format('%d steps  /  min %.1f  mean %.1f  max %.1f px', [M, StepMin,
    StepMean, StepMax]), 10, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - CAPTION_H + 26, R[1, 0] - R[0, 0] - 36,
    CaptionFor(D,
    'two sources, one axis: commanded and measured must lie on top of each other',
    'commanded and measured share one axis', R[1, 0] - R[0, 0] - 36), 10,
    MutedColor);
  if CountStr(Diag, 'valid=false') > 0 then
      TextAt(D, R[0, 0] + 18, R[0, 1] + 40, R[1, 0] - R[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

procedure TSpeedRampScene.DrawCards(D: TDrawEngine; const R: TDERect);
var
  CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'PACE';
  Values[0] := Format('%.0f px/s', [StepMean * 60]);
  Notes[0] := Format('mean %.1f px per step, cap %d', [StepMean, FCap]);
  Accents[0] := AccentColor;
  Labels[1] := 'SWING';
  Values[1] := Format('%.1fx', [SeenRatio]);
  Notes[1] := Format('min %.1f  max %.1f px', [StepMin, StepMax]);
  Accents[1] := AmberColor;
  Labels[2] := 'TRACK';
  Values[2] := Format('%.1f %%', [SeenErr]);
  Notes[2] := 'worst gap between commanded and measured';
  Accents[2] := GreenColor;
  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FDrawMs]);
  Notes[3] := Format('chart %.2f ms, %d series', [FChartMs, FChart.SeriesCount]);
  Accents[3] := PinkColor;

  { StatCard needs about 76 px; below that the value is printed outside its own
    card, so the row degrades to one metric per line. }
  CardH := R[1, 1] - R[0, 1];
  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := R[0, 1] + 2 + K * Pitch;
          TextAt(D, R[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, R[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, R[0, 0] + 300, Y + 1, R[1, 0] - R[0, 0] - 310, Notes[K], 8.5,
            Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(R, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

{ ------------------------------ the readings ------------------------------- }

function TSpeedRampScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Lay: TPageLayout;
  Box: TDERect;
  Ok: Boolean;
  Diag, SlowC, FastC: string;
  I, SlowIdx, FastIdx: Integer;
begin
  Ok := True;
  { Steps per lap is the honest measure of the track: the recorder window is fixed,
    so what changes between laps is how many steps a lap of this geometry takes. }
  ALog.Add(Format('ramp:engine n=%d cap=%d full=%s restarts=%d steps=%d per_lap=%.0f',
    [N, FCap, BoolToStr(SeenFull, True), Restarts, FSteps,
    FSteps / MaxF(Restarts, 1)]));
  ALog.Add(Format('ramp:step min=%.3f mean=%.3f max=%.3f ratio=%.2f px',
    [StepMin, StepMean, StepMax, StepMax / MaxF(StepMin, 0.001)]));
  ALog.Add(Format('ramp:track worst=%.2f%% last=%.2f%%', [SeenErr, TrackErr]));
  ALog.Add(Format('ramp:inside=%s', [BoolToStr(Inside, True)]));
  ALog.Add(Format('ramp:mod speed=%.0f mod=%.2f slow=%.2f fast=%.2f px/step',
    [FSpeed, FMod, FSlow, FFast]));

  SlowIdx := 0;
  FastIdx := 0;
  for I := 1 to N - 1 do
    begin
      if Pace[I] < Pace[SlowIdx] then
          SlowIdx := I;
      if Pace[I] > Pace[FastIdx] then
          FastIdx := I;
    end;
  if N > 0 then
    begin
      SlowC := Format('%.2f', [Ramp[SlowIdx]]);
      FastC := Format('%.2f', [Ramp[FastIdx]]);
    end
  else
    begin
      SlowC := 'n/a';
      FastC := 'n/a';
    end;
  ALog.Add(Format('ramp:color slow_idx=%d ramp=%s fast_idx=%d ramp=%s',
    [SlowIdx, SlowC, FastIdx, FastC]));
  ALog.Add(Format('ramp:path pts=%d w=%.0f h=%.0f sprite=%.0f', [FPath.Count,
    FPathW, FPathH, FSpritePx]));

  ALog.Add('chart:rows=' + IntToStr(FChartRows) + ' series=' +
    IntToStr(FChart.SeriesCount));
  Diag := FChart.LastDiagnostics;
  ALog.Add('chart:diag=' + StringReplace(Diag, sLineBreak, ' | ',
    [rfReplaceAll]));
  ALog.Add(Format('chart:render ok=%s ms=%.2f err="%s" renders=%d',
    [BoolToStr(FChartOk, True), FChartMs, FChartError, FChartRenders]));

  Lay := LayoutOf(1600, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('ramp:box 1600x900 stage=%.0fx%.0f signal=%.0fx%.0f cards=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    Lay.CardRow[1, 1] - Lay.CardRow[0, 1]]));
  Lay := LayoutOf(1240, 900);
  Box := CellBoxOf(Lay.StageCell);
  ALog.Add(Format('ramp:box 1240x900 stage=%.0fx%.0f signal=%.0fx%.0f cards=%.0f',
    [Box[1, 0] - Box[0, 0], Box[1, 1] - Box[0, 1],
    CellBoxOf(Lay.SignalCell)[1, 0] - CellBoxOf(Lay.SignalCell)[0, 0],
    CellBoxOf(Lay.SignalCell)[1, 1] - CellBoxOf(Lay.SignalCell)[0, 1],
    Lay.CardRow[1, 1] - Lay.CardRow[0, 1]]));

  if not SeenFull then
    begin
      ALog.Add('ramp:fail the recorder never filled its window');
      Ok := False;
    end;
  if not Inside then
    begin
      ALog.Add('ramp:fail a sample left the stage box');
      Ok := False;
    end;
  { A pace that never varies would make the whole page pointless. }
  if (StepMin <= 0.5) or (StepMax / MaxF(StepMin, 0.001) < 1.6) then
    begin
      ALog.Add('ramp:fail the pace did not swing enough to be visible');
      Ok := False;
    end;
  { Chord and arc differ on the tight turns, so a small gap is expected; a gap this
    small means the ribbon is painted from the same numbers the chart carries. }
  if SeenErr > 3.0 then
    begin
      ALog.Add('ramp:fail measured pace drifted from the commanded pace');
      Ok := False;
    end;
  if FChart.SeriesCount <> 2 then
    begin
      ALog.Add('ramp:fail chart does not hold two series');
      Ok := False;
    end;
  if (CountStr(Diag, 'valid=true') < 2) or (CountStr(Diag, 'valid=false') > 0) then
    begin
      ALog.Add('ramp:fail a chart series is not valid');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('ramp:fail chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('ramp:state=ok')
  else
      ALog.Add('ramp:state=fail');
  Result := Ok;
end;

procedure TSpeedRampScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  W, H, Speed, ModV: Single;
  T0: Double;
begin
  EnsureAssets;
  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { The sprite is sized from the stage box: on a 1240 wide scene the box is about
    380 px tall, so a 36 px sprite still leaves the track readable. }
  FSpritePx := EnsureRange(MinF(W, H) * 0.11, 18, 42);

  if (not FPathReady) or (Abs(W - FPathW) > 0.5) or (Abs(H - FPathH) > 0.5) then
    begin
      BuildPath(Box);
      Restart;
    end;

  FSpeed := Ctx.LiveParam[1];
  FMod := Ctx.LiveParam[2];
  Speed := FSpeed;
  ModV := FMod;

  T0 := PerfMs;
  StepEngine(Ctx, Ctx.LiveParam[0], Speed, ModV);
  ReadChannel;
  ComputeRamp(Speed, ModV);

  DrawHeader(D, Ctx, '294 RAMP', 'SPEED RAMP',
    'one track, one engine, a pace that swells and lulls: the tail carries the measurement');
  DrawStage(D, Lay.StageCell);
  DrawSignal(D, Lay.SignalCell);
  DrawCards(D, Lay.CardRow);

  FDrawMs := PerfMs - T0;
  DrawFooter(D, Ctx,
    'the ribbon is coloured by the measured step; the chart shows command against measurement');
end;

procedure TSpeedRampScene.Report(const ALog: TStrings);
begin
  EnsureAssets;
  CheckReadings(ALog);
end;

function NewSpeedRampScene: TDemoScene;
begin
  Result := TSpeedRampScene.Create;
end;

end.
