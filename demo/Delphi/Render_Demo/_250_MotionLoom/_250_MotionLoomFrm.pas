unit _250_MotionLoomFrm;

{
  V:\ demo 250 - Motion Loom.

  Ported from Render\FMXRenderDemoSuite\LiveProjects\34_motion_loom.

  The port is deliberately self contained.  The former DemoCommon, DemoEffect
  Utils, DemoMotion and DemoScene units of the demo suite are folded into this
  single unit, so the project no longer depends on the demo*.pas library.
  Exactly two files implement the demo: this unit and the FMX form.

  Rendering contract:
    - every paint binds TDrawEngineInterface_FMX to the real TPaintBox canvas;
    - the scene is authored in a fixed 1600 x 900 space and mapped to the paint
      box with one uniform scale, so the frame is never stretched;
    - the three live parameters are owned by the scene descriptor and arrive in
      TDemoContext.LiveParam.

  Automation contract (no human interaction is ever required):
    --auto              render three deterministic frames beside the exe,
                        write <exe>_frame_00..02.png and <exe>_run.log, exit
    --p0=<v> --p1=<v> --p2=<v>  preset live parameters before rendering
    --ui-shot           show the live window, screenshot <exe>_screen.png, exit
}

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  System.Math, System.Math.Vectors, System.IOUtils, System.Diagnostics, Z.MovementEngine,
  FMX.Types, FMX.Controls, FMX.Controls.Presentation, FMX.Forms, FMX.Graphics,
  FMX.Dialogs, FMX.Objects, FMX.StdCtrls,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Json,
  Z.DrawEngine, Z.DrawEngine.FMX;

type
  { One scene descriptor.  It is kept verbatim from the demo suite so the port
    stays comparable with the original. }
  TDemoMeta = record
    FileBase: string;
    Title: string;
    Subtitle: string;
    Description: string;
  end;

  { A live parameter exposed by a scene: display name, range, default, suffix. }
  TDemoLiveParam = record
    Name: string;
    Min: Single;
    Max: Single;
    Default: Single;
    Suffix: string;
  end;

  { Everything a scene needs for one frame.  Output was dropped: the standalone
    demo writes its own files through the host form, never through the scene. }
  TDemoContext = record
    Width: Integer;
    Height: Integer;
    Time: Double;
    SceneIndex: Integer;
    SceneCount: Integer;
    LiveParam: array [0 .. 2] of Single;
    LiveActive: Boolean;
  end;

  { Base class for a portable scene.  Concrete scenes only implement Render. }
  TDemoScene = class
  public
    Meta: TDemoMeta;
    LiveParamCount: Integer;
    LiveParams: array [0 .. 2] of TDemoLiveParam;
    constructor Create(const AMeta: TDemoMeta);
    procedure SetLiveParamSpec(AIndex: Integer; const AName: string;
      AMin, AMax, ADefault: Single; const ASuffix: string = '');
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); virtual; abstract;
  end;

const
  { Authoring resolution shared by every ported scene. }
  DEMO_WIDTH = 1600;
  DEMO_HEIGHT = 900;

{ Optional helper block: helper types open their own type section and their
  routine prototypes follow the types, so neither ends up inside a type section
  where only type declarations are legal. }
type
  { ------------------------- motion helpers -------------------------------- }
  { TMotionActor adapts Z.MovementEngine to a small host record through the
    IMovementEngineInterface callback.  TCadenceDriver feeds exact fixed steps
    to TDrawEngine.CadencerEngine; wall time is only a reference, the
    simulation time is the sum of the requested deltas, which keeps animated
    snapshots repeatable. }
  TMotionState = record
    Position: TVec2;
    RollAngle: TGeoFloat;
    StartCount: Integer;
    LoopCount: Integer;
    StepCount: Integer;
    RollCount: Integer;
    DoneCount: Integer;
  end;

  PMotionState = ^TMotionState;

  TMotionProxy = class(TInterfacedObject, IMovementEngineInterface)
  private
    FState: PMotionState;
  public
    constructor Create(AState: PMotionState);
    function GetPosition: TVec2;
    procedure SetPosition(const Value: TVec2);
    function GetRollAngle: TGeoFloat;
    procedure SetRollAngle(const Value: TGeoFloat);
    procedure DoStartMovement;
    procedure DoMovementDone;
    procedure DoRollMovementStart;
    procedure DoRollMovementOver;
    procedure DoLoop;
    procedure DoStop;
    procedure DoPause;
    procedure DoResume;
    procedure DoMovementStepChange(OldStep, NewStep: TMovementStepData);
  end;

  TMotionActor = class
  private
    FState: TMotionState;
    FProxy: IMovementEngineInterface;
    FEngine: TMovementEngine;
    FName: string;
    FColor: TDEColor;
    function GetPosition: TVec2;
    function GetRollAngle: TGeoFloat;
    function GetLoopCount: Integer;
    function GetStartCount: Integer;
  public
    constructor Create(const AName: string; const AColor: TDEColor);
    destructor Destroy; override;
    procedure StartPath(APath: TV2L; MoveSpeed, RollSpeed, RollThreshold: TGeoFloat);
    procedure Step(const DeltaTime: Double);
    property Engine: TMovementEngine read FEngine;
    property Position: TVec2 read GetPosition;
    property RollAngle: TGeoFloat read GetRollAngle;
    property LoopCount: Integer read GetLoopCount;
    property StartCount: Integer read GetStartCount;
    property Name: string read FName;
    property Color: TDEColor read FColor;
  end;

  TCadenceDriver = class
  private
    FEngine: TDrawEngine;
    FDeltaTime: Double;
    FSimTime: Double;
    FStepCount: Integer;
  public
    constructor Create(AEngine: TDrawEngine; const ADeltaTime: Double);
    destructor Destroy; override;
    procedure Step;
    property SimTime: Double read FSimTime;
    property StepCount: Integer read FStepCount;
    property DeltaTime: Double read FDeltaTime;
  end;

function MakeRosePath(CX, CY, RX, RY: Single; Petals, Samples: Integer;
  Phase: Single): TV2L;
function MakeArcPath(CX, CY, RX, RY, StartAngle, EndAngle: Single;
  Samples: Integer): TV2L;
function MakeSpiralPath(CX, CY: Single; R0, R1, StartAngle, Sweep: Single;
  Samples: Integer; YSquash: Single = 0.62): TV2L;
procedure DrawMotionTrail(D: TDrawEngine; const Points: TArray<TVec2>;
  Count: Integer; const Color: TDEColor; BaseWidth: Single);

{ Palette and chrome helpers, formerly DemoCommon. }
function C(r, g, b, a: Single): TDEColor;
function BgColor: TDEColor;
function PanelColor: TDEColor;
function InkColor: TDEColor;
function MutedColor: TDEColor;
function AccentColor: TDEColor;
function GreenColor: TDEColor;
function AmberColor: TDEColor;
function PinkColor: TDEColor;
function VioletColor: TDEColor;
procedure Panel(D: TDrawEngine; const R: TDERect; Fill, Stroke: TDEColor;
  LineWidth: Single = 1.0);
procedure TextAt(D: TDrawEngine; X, Y, MaxWidth: Single; const S: string;
  Size: Single; Color: TDEColor);
procedure TextCenter(D: TDrawEngine; const R: TDERect; const S: string;
  Size: Single; Color: TDEColor);
procedure Eyebrow(D: TDrawEngine; X, Y: Single; const S: string; Color: TDEColor);
procedure Tag(D: TDrawEngine; X, Y, W: Single; const S: string; Color: TDEColor);
procedure DrawGrid(D: TDrawEngine; const R: TDERect; Step: Single; Color: TDEColor);
procedure DrawHeader(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle: string);
procedure DrawFooter(D: TDrawEngine; const Ctx: TDemoContext; const Note: string);
function ContentRect: TDERect;
procedure StatCard(D: TDrawEngine; const R: TDERect;
  const LabelText, ValueText, NoteText: string; Accent: TDEColor);

{ The optional helper blocks and the scene class open a second type section:
  the declarations above are plain routines, so a new "type" keyword is required
  before any class or record declaration. }
type

  TDemoMotionLoom = class(TDemoScene)
  private
    FActors: array of TMotionActor;
    FPaths: array of TV2L;
    FTrails: array of TArray<TVec2>;
    FTrailCount: Integer;
    FSimulated: Boolean;
    FSimTime: Double;
    FLiveSpeed: Single;
    FLiveOrbit: Single;
    FLiveGlow: Single;
    FBuildOrbit: Single;
    FLastCtxTime: Double;
    procedure BuildActors;
    procedure ResetActors;
    procedure HandleCadence(Sender: TObject; const DeltaTime, NewTime: Double);
    procedure DrawGuides(D: TDrawEngine);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

  { Live host.  The FMX form only provides the surface (TPaintBox) and a timer;
    the parameter deck is built at runtime so every port has identical chrome. }
  T_250_MotionLoomForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure ParamChanged(Sender: TObject);
    procedure BtnResetClick(Sender: TObject);
    procedure BtnSnapshotClick(Sender: TObject);
    procedure BtnExitClick(Sender: TObject);
  private
    FStatusLines: TStringList;
    FClock: TStopwatch;
    FScene: TDemoScene;
    FSidebar: TRectangle;
    FTitle: TLabel;
    FSubtitle: TLabel;
    FSceneID: TLabel;
    FParamNames: array [0 .. 2] of TLabel;
    FParamValues: array [0 .. 2] of TLabel;
    FParamBars: array [0 .. 2] of TTrackBar;
    FSpeedValue: TLabel;
    FSpeedBar: TTrackBar;
    FAnimateCheck: TCheckBox;
    FResetButton: TButton;
    FSnapshotButton: TButton;
    FExitButton: TButton;
    FStatus: TLabel;
    FHint: TLabel;
    FAnimationTime: Double;
    FSpeed: Single;
    FAnimate: Boolean;
    FFrameCount: Integer;
    FLastFpsTime: Double;
    FDisplayedFps: Double;
    FUpdatingUI: Boolean;
    FStarted: Boolean;
    FAutoMode: Boolean;
    FAutoFrames: Integer;
    FUiShotFile: string;
    FExitCode: Integer;
    { Guards the one-shot exit paperwork: data json, run log and screen shot. }
    FExitFilesDone: Boolean;
    { Manual snapshots are numbered so an earlier picture is never overwritten. }
    FShotIndex: Integer;
    FParamValue: array [0 .. 2] of Single;
    FParamDefault: array [0 .. 2] of Single;
    procedure BuildSidebar;
    procedure UpdateLayout;
    function AddLabel(const AText: string; AX, AY, AWidth, AHeight: Single;
      ASize: Integer; AColor: TAlphaColor): TLabel;
    procedure SetScene(AScene: TDemoScene);
    procedure RebuildParamControls;
    procedure UpdateParamLabels;
    procedure SyncUIFromParams;
    procedure RenderSceneNow;
    procedure PaintLive(Canvas: TCanvas; AWidth, AHeight: Single);
    procedure ApplyCommandLineOptions;
    procedure CaptureWindowFrame(const APrefix: string);
    procedure AppendTrace(const AText: string);
    procedure LogStatus(const AText: string);
    function OutputDirectory: string;
    { <exe dir>\<exe base><ASuffix>, the only place this demo ever writes. }
    function DemoFile(const ASuffix: string): string;
    procedure LoadDemoData;
    procedure SaveDemoData;
    procedure WriteExitArtifacts;
    procedure FormCloseHandler(Sender: TObject; var Action: TCloseAction);
  public
    function RunAutomation: Boolean;
    procedure RunAutoCapture(AFrames: Integer);
    procedure RunUiShot(const AFile: string);
    property ExitCode: Integer read FExitCode;
  end;

var
  _250_MotionLoomForm: T_250_MotionLoomForm;

implementation

{$R *.fmx}

const
  { Width of the runtime parameter deck. }
  SidebarWidth = 320.0;

{ ------------------------------- palette ---------------------------------- }

function C(r, g, b, a: Single): TDEColor;
begin
  Result := DEColor(r, g, b, a);
end;

function BgColor: TDEColor;
begin
  Result := C(0.0, 0.0, 0.0, 1.0);
end;

function PanelColor: TDEColor;
begin
  Result := C(0.060, 0.078, 0.105, 1.0);
end;

function InkColor: TDEColor;
begin
  Result := C(0.930, 0.950, 0.980, 1.0);
end;

function MutedColor: TDEColor;
begin
  Result := C(0.520, 0.575, 0.650, 1.0);
end;

function AccentColor: TDEColor;
begin
  Result := C(0.200, 0.800, 0.950, 1.0);
end;

function GreenColor: TDEColor;
begin
  Result := C(0.350, 0.930, 0.610, 1.0);
end;

function AmberColor: TDEColor;
begin
  Result := C(1.000, 0.720, 0.250, 1.0);
end;

function PinkColor: TDEColor;
begin
  Result := C(1.000, 0.360, 0.560, 1.0);
end;

function VioletColor: TDEColor;
begin
  Result := C(0.620, 0.450, 1.000, 1.0);
end;

{ ---------------------------- chrome helpers ------------------------------ }

procedure Panel(D: TDrawEngine; const R: TDERect; Fill, Stroke: TDEColor;
  LineWidth: Single = 1.0);
begin
  D.FillBox(R, Fill);
  D.DrawBox(R, Stroke, LineWidth);
end;

procedure TextAt(D: TDrawEngine; X, Y, MaxWidth: Single; const S: string;
  Size: Single; Color: TDEColor);
begin
  D.DrawText(S, Size, RectV2(X, Y, X + MaxWidth, Y + Size * 1.8), Color, False);
end;

procedure TextCenter(D: TDrawEngine; const R: TDERect; const S: string;
  Size: Single; Color: TDEColor);
begin
  D.DrawText(S, Size, R, Color, True);
end;

procedure Eyebrow(D: TDrawEngine; X, Y: Single; const S: string; Color: TDEColor);
begin
  D.DrawText(S, 12, RectV2(X, Y, X + 1000, Y + 22), Color, False);
  D.DrawLine(Vec2(X, Y + 20), Vec2(X + 34, Y + 20), Color, 2);
end;

procedure Tag(D: TDrawEngine; X, Y, W: Single; const S: string; Color: TDEColor);
begin
  D.FillBox(RectV2(X, Y, X + W, Y + 26), C(Color[0], Color[1], Color[2], 0.16));
  D.DrawBox(RectV2(X, Y, X + W, Y + 26), C(Color[0], Color[1], Color[2], 0.55), 1);
  D.DrawText(S, 11, RectV2(X + 10, Y + 6, X + W - 4, Y + 28),
    C(0.9, 0.95, 1.0, 1.0), False);
end;

procedure DrawGrid(D: TDrawEngine; const R: TDERect; Step: Single; Color: TDEColor);
var
  x, y: Single;
begin
  x := R[0, 0];
  while x <= R[1, 0] do
    begin
      D.DrawLine(Vec2(x, R[0, 1]), Vec2(x, R[1, 1]), Color, 1);
      x := x + Step;
    end;
  y := R[0, 1];
  while y <= R[1, 1] do
    begin
      D.DrawLine(Vec2(R[0, 0], y), Vec2(R[1, 0], y), Color, 1);
      y := y + Step;
    end;
end;

procedure DrawHeader(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle: string);
var
  W: Single;
  sceneText: string;
begin
  W := Ctx.Width;
  D.FillBox(RectV2(0, 0, W, Ctx.Height), BgColor);
  D.FillEllipse(RectV2(-260, -330, 720, 520), C(0.08, 0.32, 0.50, 0.12));
  D.FillEllipse(RectV2(W - 620, -360, W + 220, 390), C(0.42, 0.16, 0.58, 0.10));

  D.FillBox(RectV2(0, 0, W, 3), AccentColor);
  Eyebrow(D, 62, 34, 'Z.DRAWENGINE  /  LIVE FMX CANVAS', AccentColor);
  D.DrawText(Code, 12, RectV2(62, 58, 260, 80), MutedColor, False);
  D.DrawText(Title, 44, RectV2(62, 84, W - 230, 152), InkColor, False);
  D.DrawText(Subtitle, 16, RectV2(64, 158, W - 240, 194), MutedColor, False);

  sceneText := Format('SCENE %s  /  %d OF %d',
    [Code, Ctx.SceneIndex, Ctx.SceneCount]);
  D.DrawText(sceneText, 12, RectV2(W - 330, 48, W - 62, 70), MutedColor, False);
  D.DrawText('LIVE FMX CANVAS', 12, RectV2(W - 330, 70, W - 62, 92), AccentColor, False);
  D.DrawLine(Vec2(62, 205), Vec2(W - 62, 205), C(0.3, 0.42, 0.52, 0.4), 1);
end;

procedure DrawFooter(D: TDrawEngine; const Ctx: TDemoContext; const Note: string);
var
  W, H: Single;
  rightText: string;
begin
  W := Ctx.Width;
  H := Ctx.Height;
  D.DrawLine(Vec2(62, H - 58), Vec2(W - 62, H - 58), C(0.3, 0.42, 0.52, 0.3), 1);
  D.DrawText(Note, 11, RectV2(62, H - 44, W - 380, H - 20), MutedColor, False);
  rightText := Format('LIVE FMX CANVAS  /  FRAME %03d', [Ctx.SceneIndex]);
  D.DrawText(rightText, 11, RectV2(W - 420, H - 44, W - 62, H - 20), MutedColor, False);
end;

function ContentRect: TDERect;
begin
  Result := RectV2(62, 230, DEMO_WIDTH - 62, DEMO_HEIGHT - 92);
end;

procedure StatCard(D: TDrawEngine; const R: TDERect;
  const LabelText, ValueText, NoteText: string; Accent: TDEColor);
begin
  Panel(D, R, C(0.075, 0.095, 0.125, 1.0), C(0.2, 0.3, 0.4, 0.55), 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  D.DrawText(LabelText, 11, RectV2(R[0, 0] + 18, R[0, 1] + 14, R[1, 0] - 12,
    R[0, 1] + 34), MutedColor, False);
  D.DrawText(ValueText, 30, RectV2(R[0, 0] + 18, R[0, 1] + 38, R[1, 0] - 12,
    R[0, 1] + 82), InkColor, False);
  D.DrawText(NoteText, 10, RectV2(R[0, 0] + 18, R[1, 1] - 26, R[1, 0] - 12,
    R[1, 1] - 8), Accent, False);
end;

{ ----------------------------- scene base --------------------------------- }

constructor TDemoScene.Create(const AMeta: TDemoMeta);
begin
  inherited Create;
  Meta := AMeta;
  LiveParamCount := 0;
  FillChar(LiveParams, SizeOf(LiveParams), 0);
end;

procedure TDemoScene.SetLiveParamSpec(AIndex: Integer; const AName: string;
  AMin, AMax, ADefault: Single; const ASuffix: string);
begin
  if (AIndex < 0) or (AIndex > 2) then
      Exit;
  LiveParams[AIndex].Name := AName;
  LiveParams[AIndex].Min := AMin;
  LiveParams[AIndex].Max := AMax;
  LiveParams[AIndex].Default := ADefault;
  LiveParams[AIndex].Suffix := ASuffix;
  if AIndex >= LiveParamCount then
      LiveParamCount := AIndex + 1;
end;
function MakeRosePath(CX, CY, RX, RY: Single; Petals, Samples: Integer;
  Phase: Single): TV2L;
var
  I: Integer;
  A, RR: Single;
begin
  Result := TV2L.Create;
  for I := 0 to Samples - 1 do
    begin
      A := Phase + 2 * Pi * I / Samples;
      RR := 0.56 + 0.44 * Abs(Sin(Petals * A));
      Result.Add(CX + Cos(A) * RX * RR, CY + Sin(A) * RY * RR);
    end;
  if Samples > 0 then
      Result.Add(Result[0]^);
end;

function MakeArcPath(CX, CY, RX, RY, StartAngle, EndAngle: Single;
  Samples: Integer): TV2L;
var
  I: Integer;
  A: Single;
begin
  Result := TV2L.Create;
  for I := 0 to Samples - 1 do
    begin
      A := StartAngle + (EndAngle - StartAngle) * I / (Samples - 1);
      Result.Add(CX + Cos(A) * RX, CY + Sin(A) * RY);
    end;
end;

function MakeSpiralPath(CX, CY: Single; R0, R1, StartAngle, Sweep: Single;
  Samples: Integer; YSquash: Single): TV2L;
var
  I: Integer;
  T, A, R: Single;
begin
  Result := TV2L.Create;
  for I := 0 to Samples - 1 do
    begin
      T := I / (Samples - 1);
      A := StartAngle + Sweep * T;
      R := R0 + (R1 - R0) * T;
      Result.Add(CX + Cos(A) * R, CY + Sin(A) * R * YSquash);
    end;
end;

procedure DrawMotionTrail(D: TDrawEngine; const Points: TArray<TVec2>;
  Count: Integer; const Color: TDEColor; BaseWidth: Single);
var
  I: Integer;
  C: TDEColor;
  T: Single;
begin
  if Count < 2 then
      Exit;

  for I := 1 to Count - 1 do
    begin
      T := I / (Count - 1);
      C := Color;
      C[3] := Color[3] * (0.05 + 0.95 * T * T);
      D.DrawLine(Points[I - 1], Points[I], C, BaseWidth * (0.35 + 0.65 * T));
    end;
end;
{ --------------------------- motion helpers ------------------------------- }

constructor TMotionProxy.Create(AState: PMotionState);
begin
  inherited Create;
  FState := AState;
end;

function TMotionProxy.GetPosition: TVec2;
begin
  Result := FState^.Position;
end;

procedure TMotionProxy.SetPosition(const Value: TVec2);
begin
  FState^.Position := Value;
end;

function TMotionProxy.GetRollAngle: TGeoFloat;
begin
  Result := FState^.RollAngle;
end;

procedure TMotionProxy.SetRollAngle(const Value: TGeoFloat);
begin
  FState^.RollAngle := Value;
end;

procedure TMotionProxy.DoStartMovement;
begin
  Inc(FState^.StartCount);
end;

procedure TMotionProxy.DoMovementDone;
begin
  Inc(FState^.DoneCount);
end;

procedure TMotionProxy.DoRollMovementStart;
begin
  Inc(FState^.RollCount);
end;

procedure TMotionProxy.DoRollMovementOver;
begin
  Inc(FState^.RollCount);
end;

procedure TMotionProxy.DoLoop;
begin
  Inc(FState^.LoopCount);
end;

procedure TMotionProxy.DoStop;
begin
end;

procedure TMotionProxy.DoPause;
begin
end;

procedure TMotionProxy.DoResume;
begin
end;

procedure TMotionProxy.DoMovementStepChange(OldStep, NewStep: TMovementStepData);
begin
  Inc(FState^.StepCount);
end;

constructor TMotionActor.Create(const AName: string; const AColor: TDEColor);
begin
  inherited Create;
  FName := AName;
  FColor := AColor;
  FState.Position := NULLPoint;
  FState.RollAngle := 0;
  FProxy := TMotionProxy.Create(@FState);
  FEngine := TMovementEngine.Create;
  FEngine.OnInterface := FProxy;
end;

destructor TMotionActor.Destroy;
begin
  if FEngine <> nil then
    begin
      FEngine.OnInterface := nil;
      FEngine.Free;
      FEngine := nil;
    end;
  FProxy := nil;
  inherited Destroy;
end;

function TMotionActor.GetPosition: TVec2;
begin
  Result := FState.Position;
end;

function TMotionActor.GetRollAngle: TGeoFloat;
begin
  Result := FState.RollAngle;
end;

function TMotionActor.GetLoopCount: Integer;
begin
  Result := FState.LoopCount;
end;

function TMotionActor.GetStartCount: Integer;
begin
  Result := FState.StartCount;
end;

procedure TMotionActor.StartPath(APath: TV2L; MoveSpeed, RollSpeed,
  RollThreshold: TGeoFloat);
begin
  if (APath = nil) or (APath.Count = 0) then
      Exit;

  FState.Position := APath[0]^;
  FState.RollAngle := 0;
  FEngine.Looped := True;
  FEngine.MoveSpeed := MoveSpeed;
  FEngine.RollSpeed := RollSpeed;
  FEngine.RollMoveThreshold := RollThreshold;
  FEngine.Start(APath);
end;

procedure TMotionActor.Step(const DeltaTime: Double);
begin
  FEngine.Progress(DeltaTime);
end;

constructor TCadenceDriver.Create(AEngine: TDrawEngine; const ADeltaTime: Double);
begin
  inherited Create;
  FEngine := AEngine;
  FDeltaTime := ADeltaTime;
  FSimTime := 0;
  FStepCount := 0;

  FEngine.CadencerEngine.Enabled := True;
  FEngine.CadencerEngine.TimeMultiplier := 1;
  FEngine.CadencerEngine.MinDeltaTime := 0;
  FEngine.CadencerEngine.MaxDeltaTime := ADeltaTime * 1.5;
  FEngine.CadencerEngine.FixedDeltaTime := ADeltaTime;
  FEngine.CadencerEngine.SleepLength := -1;
  FEngine.CadencerEngine.Reset;
end;

destructor TCadenceDriver.Destroy;
begin
  if FEngine <> nil then
    begin
      FEngine.CadencerEngine.FixedDeltaTime := 0;
      FEngine.CadencerEngine.MaxDeltaTime := 0;
      FEngine.CadencerEngine.MinDeltaTime := 0;
    end;
  inherited Destroy;
end;

procedure TCadenceDriver.Step;
var
  RawTime: Double;
begin
  { TCadencer derives delta from wall time.  Position OriginTime so the next
    UpdateCurrentTime is exactly one requested step plus a small guard band.
    FixedDeltaTime then makes the progression event exactly ADeltaTime. }
  RawTime := GetTimeTick * 0.001;
  FEngine.CadencerEngine.OriginTime := RawTime - (FSimTime + FDeltaTime * 1.1);
  FEngine.CadencerEngine.Progress;
  FSimTime := FSimTime + FDeltaTime;
  Inc(FStepCount);
end;
const
  AGENT_COUNT = 9;
  SIM_STEPS = 600;
  FIXED_DT = 1.0 / 60.0;
  TRAIL_CAPACITY = SIM_STEPS + 8;
  PATH_SAMPLES = 96;

function AgentColor(Index: Integer): TDEColor;
begin
  case Index mod 4 of
    0: Result := C(0.20, 0.80, 0.95, 0.95);
    1: Result := C(1.00, 0.72, 0.25, 0.95);
    2: Result := C(1.00, 0.36, 0.56, 0.95);
    else Result := C(0.44, 0.94, 0.62, 0.95);
  end;
end;

constructor TDemoMotionLoom.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '34_motion_loom';
  Meta.Title := 'Motion Loom';
  Meta.Subtitle := 'Waypoint actors driven by TMovementEngine and a fixed-step TCadencer';
  Meta.Description := 'Nine path-following actors leave native movement trails after 336 cadencer steps.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPEED', 0.30, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'ORBIT', 0.70, 1.30, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoMotionLoom.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Free;
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  inherited Destroy;
end;

procedure TDemoMotionLoom.ResetActors;
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Free;
  for I := 0 to High(FPaths) do
      FPaths[I].Free;
  FActors := nil;
  FPaths := nil;
  FTrails := nil;
  FTrailCount := 0;
  FSimTime := 0;
  FSimulated := False;
end;

procedure TDemoMotionLoom.BuildActors;
var
  I: Integer;
  Path: TV2L;
  Phase, RX, RY: Single;
begin
  if Length(FActors) > 0 then
      Exit;

  SetLength(FActors, AGENT_COUNT);
  SetLength(FPaths, AGENT_COUNT);
  SetLength(FTrails, AGENT_COUNT);
  FTrailCount := 0;
  FBuildOrbit := FLiveOrbit;

  for I := 0 to AGENT_COUNT - 1 do
    begin
      Phase := I * 2 * Pi / AGENT_COUNT;
      RX := (248 + (I mod 3) * 34) * FLiveOrbit;
      RY := (168 + (I mod 4) * 18) * FLiveOrbit;
      Path := MakeRosePath(800, 510, RX, RY, 2 + (I mod 3), PATH_SAMPLES, Phase);
      FPaths[I] := Path;
      FActors[I] := TMotionActor.Create(Format('A%d', [I + 1]), AgentColor(I));
      FActors[I].StartPath(Path, 420 + I * 16, 140 + I * 11, 0.34);
      SetLength(FTrails[I], TRAIL_CAPACITY);
    end;
end;

procedure TDemoMotionLoom.HandleCadence(Sender: TObject;
  const DeltaTime, NewTime: Double);
var
  I: Integer;
begin
  for I := 0 to High(FActors) do
      FActors[I].Step(DeltaTime * FLiveSpeed);

  if (FTrailCount < TRAIL_CAPACITY) and (Length(FActors) > 0) then
    begin
      for I := 0 to High(FActors) do
          FTrails[I][FTrailCount] := FActors[I].Position;
      Inc(FTrailCount);
    end;
end;

procedure TDemoMotionLoom.DrawGuides(D: TDrawEngine);
var
  I: Integer;
  Color: TDEColor;
begin
  for I := 0 to High(FPaths) do
    begin
      Color := AgentColor(I);
      Color[3] := 0.075;
      D.DrawPL(False, FPaths[I], True, Color, 1);
    end;
end;

procedure TDemoMotionLoom.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  I, Loops, Steps: Integer;
  Driver: TCadenceDriver;
  Head, Tail: TVec2;
  Color: TDEColor;
  Delta: Double;
begin
  FLiveSpeed := Ctx.LiveParam[0];
  FLiveOrbit := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];

  if (Length(FActors) = 0) or (Abs(FBuildOrbit - FLiveOrbit) > 0.01) then
    begin
      ResetActors;
      BuildActors;
      D.CadencerEngine.OnProgress := HandleCadence;
      Driver := TCadenceDriver.Create(D, FIXED_DT);
      try
        for I := 1 to 120 do
            Driver.Step;
        FSimTime := Driver.SimTime;
      finally
        D.CadencerEngine.OnProgress := nil;
        Driver.Free;
      end;
      FSimulated := True;
      FLastCtxTime := Ctx.Time;
    end;

  DrawHeader(D, Ctx, '34', 'Motion Loom',
    'Waypoint actors driven by TMovementEngine and a fixed-step TCadencer');
  R := RectV2(62, 230, Ctx.Width - 62, Ctx.Height - 92);
  D.FillBox(R, C(0.018, 0.028, 0.046, 1.0));
  D.FillEllipse(RectV2(430, 250, 1170, 770), C(0.05, 0.18, 0.28, 0.16));
  D.FillEllipse(RectV2(590, 360, 1010, 690), C(0.18, 0.12, 0.28, 0.12));
  DrawGrid(D, R, 80, C(0.22, 0.32, 0.42, 0.12));

  DrawGuides(D);

  Delta := Ctx.Time - FLastCtxTime;
  if Delta < 0 then
      Delta := 0;
  FLastCtxTime := Ctx.Time;
  Steps := Round(Delta * 60.0);
  if Steps > 30 then
      Steps := 30;
  if Steps > 0 then
    begin
      D.CadencerEngine.OnProgress := HandleCadence;
      Driver := TCadenceDriver.Create(D, FIXED_DT);
      try
        for I := 1 to Steps do
            Driver.Step;
      finally
        D.CadencerEngine.OnProgress := nil;
        Driver.Free;
      end;
      FSimTime := FSimTime + Steps * FIXED_DT;
    end;

  { Movement trails, oldest to newest. }
  for I := 0 to High(FActors) do
    begin
      Color := AgentColor(I);
      Color[3] := Color[3] * FLiveGlow;
      DrawMotionTrail(D, FTrails[I], FTrailCount, Color, 2.2);
      if FTrailCount > 0 then
        begin
          Tail := FTrails[I][0];
          Head := FTrails[I][FTrailCount - 1];
          D.DrawLine(Tail, Head, C(Color[0], Color[1], Color[2], 0.18), 1);
        end;
    end;

  { Agent heads and heading vectors. }
  for I := 0 to High(FActors) do
    begin
      Color := AgentColor(I);
      Head := FActors[I].Position;
      D.FillEllipse(Head, 19, C(Color[0], Color[1], Color[2], 0.14 * FLiveGlow));
      D.FillEllipse(Head, 9, C(Color[0], Color[1], Color[2], 0.76 * FLiveGlow));
      D.FillEllipse(Head, 3.4, C(0.95, 0.99, 1.0, 1.0));
      D.DrawLine(Head, Vec2Rotation(Head, 25, FActors[I].RollAngle),
        C(Color[0], Color[1], Color[2], 0.92), 2);
      D.DrawText(FActors[I].Name, 9,
        RectV2(Head[0] + 15, Head[1] - 22, Head[0] + 55, Head[1] - 4),
        C(Color[0], Color[1], Color[2], 0.95), False);
    end;

  { Central loom hub, drawn over the trails. }
  D.DrawEllipse(Vec2(800, 510), 54, C(0.20, 0.80, 0.95, 0.35), 1);
  D.DrawEllipse(Vec2(800, 510), 36, C(1.00, 0.72, 0.25, 0.55), 2);
  D.FillEllipse(Vec2(800, 510), 5, C(0.95, 0.99, 1.0, 0.9));
  D.DrawText('LOOM HUB', 9, RectV2(812, 500, 930, 518), MutedColor, False);

  Loops := 0;
  for I := 0 to High(FActors) do
      Inc(Loops, FActors[I].LoopCount);

  D.DrawLine(Vec2(62, 742), Vec2(Ctx.Width - 62, 742), C(0.3, 0.42, 0.52, 0.35), 1);
  D.DrawText(Format('%d AGENTS  /  %d CLOSED WAYPOINT PATHS  /  %.2f s SIMULATED',
    [AGENT_COUNT, AGENT_COUNT, FSimTime]), 12,
    RectV2(62, 752, 800, 774), AccentColor, False);
  D.DrawText(Format('TCADENCER 1/60  /  %d STEPS  /  %d LOOP EVENTS', [SIM_STEPS, Loops]), 11,
    RectV2(62, 776, 800, 796), MutedColor, False);
  D.DrawText('TMovementEngine  /  IMovementEngineInterface  /  RollMoveThreshold 0.34', 10,
    RectV2(820, 756, Ctx.Width - 62, 792), GreenColor, False);
  DrawFooter(D, Ctx, 'LIVE MOTION: speed / orbit / glow  /  OUTPUT: live FMX canvas');
end;
{ ------------------------------- host form -------------------------------- }

procedure T_250_MotionLoomForm.FormCreate(Sender: TObject);
begin
  { The .fmx supplies the paint box and the timer; everything else is data. }
  FStatusLines := TStringList.Create;
  { One log per run: the exit log describes this run only.  The file is
    emptied at the start, not at the exit, so a crash still keeps what was
    written until then. }
  if TFile.Exists(DemoFile('_run.log')) then
      TFile.Delete(DemoFile('_run.log'));
  FClock := TStopwatch.Create;
  FSpeed := 1.0;
  FAnimate := True;
  FUpdatingUI := False;
  FAutoFrames := 3;
  FExitCode := 0;
  FStarted := False;
  FAnimationTime := 0.0;
  AppendTrace('form:create-enter');
  BuildSidebar;
  AppendTrace('form:sidebar-built');
  { The scene owns its own parameter descriptors, so it is created before the
    command line is parsed: --p0/--p1/--p2 need real ranges to clamp against. }
  SetScene(TDemoMotionLoom.Create);
  AppendTrace('form:scene-created');
  { Startup data first, command line last: an explicit switch always wins over
    the parameters of the previous run. }
  LoadDemoData;
  ApplyCommandLineOptions;
  AppendTrace('form:cli-parsed');
  { OnClose is assigned in code so the .fmx stays a pure layout description. }
  OnClose := FormCloseHandler;
  UpdateLayout;
  AppendTrace('form:create-leave');
end;

procedure T_250_MotionLoomForm.FormShow(Sender: TObject);
begin
  if not (FAutoMode or (FUiShotFile <> '')) then
      FStarted := True;
  if FStarted then
    begin
      FClock.Reset;
      FClock.Start;
      Timer1.Enabled := True;
    end;
  RenderSceneNow;
end;

procedure T_250_MotionLoomForm.FormResize(Sender: TObject);
begin
  UpdateLayout;
  RenderSceneNow;
end;

procedure T_250_MotionLoomForm.FormDestroy(Sender: TObject);
begin
  Timer1.Enabled := False;
  { TStopwatch is a value type in current Delphi: it is stopped, not freed. }
  FClock.Stop;
  { Covers a close that did not pass through OnClose (a framework shutdown). }
  WriteExitArtifacts;
  FreeAndNil(FScene);
  FreeAndNil(FStatusLines);
end;

procedure T_250_MotionLoomForm.UpdateLayout;
begin
  if pbScene <> nil then
    begin
      pbScene.Position.X := 0;
      pbScene.Position.Y := 0;
      pbScene.Width := Max(1.0, ClientWidth - SidebarWidth);
      pbScene.Height := Max(1.0, ClientHeight);
    end;
  if FSidebar <> nil then
    begin
      FSidebar.Position.X := Max(0.0, ClientWidth - SidebarWidth);
      FSidebar.Position.Y := 0;
      FSidebar.Width := SidebarWidth;
      FSidebar.Height := Max(1.0, ClientHeight);
      FSidebar.BringToFront;
    end;
end;

function T_250_MotionLoomForm.AddLabel(const AText: string;
  AX, AY, AWidth, AHeight: Single; ASize: Integer;
  AColor: TAlphaColor): TLabel;
begin
  Result := TLabel.Create(Self);
  Result.Parent := FSidebar;
  Result.Position.X := AX;
  Result.Position.Y := AY;
  Result.Width := AWidth;
  Result.Height := AHeight;
  Result.Text := AText;
  Result.StyledSettings := [];
  Result.TextSettings.Font.Size := ASize;
  Result.TextSettings.FontColor := AColor;
  Result.TextSettings.WordWrap := False;
end;

procedure T_250_MotionLoomForm.BuildSidebar;
var
  Y, I: Integer;
begin
  { The deck is a sibling of the paint box so it never overlaps the scene. }
  FSidebar := TRectangle.Create(Self);
  FSidebar.Parent := Self;
  FSidebar.Align := TAlignLayout.None;
  FSidebar.Width := SidebarWidth;
  FSidebar.Height := ClientHeight;
  FSidebar.Position.X := ClientWidth - SidebarWidth;
  FSidebar.Position.Y := 0;
  FSidebar.Fill.Kind := TBrushKind.Solid;
  FSidebar.Fill.Color := $FF05080D;
  FSidebar.Stroke.Kind := TBrushKind.Solid;
  FSidebar.Stroke.Color := $FF243247;

  FTitle := AddLabel('LIVE SCENE DRAW', 18, 14, 284, 24, 17, $FFF7FBFF);
  FTitle.TextSettings.Font.Style := [TFontStyle.fsBold];
  FSubtitle := AddLabel('scene subtitle', 18, 40, 284, 34, 9, $FFC6D5E6);
  FSubtitle.TextSettings.WordWrap := True;
  FSceneID := AddLabel('SCENE', 18, 80, 284, 16, 9, $FF6FE7FF);

  AddLabel('SCENE PARAMETERS', 18, 110, 284, 16, 10, $FFFFFFFF);
  for I := 0 to 2 do
    begin
      FParamNames[I] := AddLabel('PARAM', 18, 132 + I * 64, 200, 16, 9, $FFF2F7FF);
      FParamValues[I] := AddLabel('0.00', 220, 132 + I * 64, 82, 16, 9, $FF6FE7FF);
      FParamValues[I].TextSettings.HorzAlign := TTextAlign.Trailing;
      FParamBars[I] := TTrackBar.Create(Self);
      FParamBars[I].Parent := FSidebar;
      FParamBars[I].Position.X := 18;
      FParamBars[I].Position.Y := 150 + I * 64;
      FParamBars[I].Width := 284;
      FParamBars[I].Height := 22;
      FParamBars[I].Min := 0.0;
      FParamBars[I].Max := 1.0;
      FParamBars[I].Frequency := 0.001;
      FParamBars[I].Value := 0.0;
      FParamBars[I].OnChange := ParamChanged;
    end;

  Y := 342;
  { Named MOTION SPEED so it is never confused with a scene parameter that is
    itself called MOTION. }  AddLabel('MOTION SPEED', 18, Y, 284, 16, 10, $FFFFFFFF);
  FSpeedValue := AddLabel('1.00 x', 220, Y + 4, 82, 16, 9, $FF6FE7FF);
  FSpeedValue.TextSettings.HorzAlign := TTextAlign.Trailing;
  FSpeedBar := TTrackBar.Create(Self);
  FSpeedBar.Parent := FSidebar;
  FSpeedBar.Position.X := 18;
  FSpeedBar.Position.Y := Y + 20;
  FSpeedBar.Width := 284;
  FSpeedBar.Height := 22;
  FSpeedBar.Min := 0.20;
  FSpeedBar.Max := 2.0;
  FSpeedBar.Frequency := 0.001;
  FSpeedBar.Value := 1.0;
  FSpeedBar.OnChange := ParamChanged;

  FAnimateCheck := TCheckBox.Create(Self);
  FAnimateCheck.Parent := FSidebar;
  FAnimateCheck.Position.X := 18;
  FAnimateCheck.Position.Y := Y + 50;
  FAnimateCheck.Width := 284;
  FAnimateCheck.Height := 24;
  FAnimateCheck.Text := 'LIVE ANIMATION';
  FAnimateCheck.StyledSettings := [];
  FAnimateCheck.TextSettings.FontColor := $FFF7FBFF;
  FAnimateCheck.IsChecked := True;
  FAnimateCheck.OnChange := ParamChanged;

  FResetButton := TButton.Create(Self);
  FResetButton.Parent := FSidebar;
  FResetButton.Position.X := 18;
  FResetButton.Position.Y := 424;
  FResetButton.Width := 88;
  FResetButton.Height := 30;
  FResetButton.Text := 'RESET';
  FResetButton.OnClick := BtnResetClick;

  FSnapshotButton := TButton.Create(Self);
  FSnapshotButton.Parent := FSidebar;
  FSnapshotButton.Position.X := 114;
  FSnapshotButton.Position.Y := 424;
  FSnapshotButton.Width := 118;
  FSnapshotButton.Height := 30;
  FSnapshotButton.Text := 'SNAPSHOT';
  FSnapshotButton.OnClick := BtnSnapshotClick;

  FExitButton := TButton.Create(Self);
  FExitButton.Parent := FSidebar;
  FExitButton.Position.X := 240;
  FExitButton.Position.Y := 424;
  FExitButton.Width := 62;
  FExitButton.Height := 30;
  FExitButton.Text := 'EXIT';
  FExitButton.OnClick := BtnExitClick;

  FStatus := AddLabel('FPS: --', 18, 468, 284, 18, 10, $FFF2F7FF);
  FHint := AddLabel('Each paint sends the scene Render directly to this FMX canvas.',
    18, 490, 284, 40, 9, $FFADBED2);
  FHint.TextSettings.WordWrap := True;

  UpdateLayout;
end;

procedure T_250_MotionLoomForm.SetScene(AScene: TDemoScene);
var
  I: Integer;
begin
  FreeAndNil(FScene);
  FScene := AScene;
  if FScene = nil then
      Exit;
  FTitle.Text := FScene.Meta.Title;
  FSubtitle.Text := FScene.Meta.Subtitle;
  FSceneID.Text := 'SCENE ' + FScene.Meta.FileBase;
  Caption := 'Z.DrawEngine / ' + FScene.Meta.Title;
  for I := 0 to 2 do
    begin
      FParamDefault[I] := 0.0;
      FParamValue[I] := 0.0;
    end;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
    begin
      FParamDefault[I] := FScene.LiveParams[I].Default;
      FParamValue[I] := FScene.LiveParams[I].Default;
    end;
  RebuildParamControls;
  SyncUIFromParams;
  RenderSceneNow;
end;

procedure T_250_MotionLoomForm.RebuildParamControls;
var
  I: Integer;
  P: TDemoLiveParam;
begin
  FUpdatingUI := True;
  try
    for I := 0 to 2 do
      begin
        FParamNames[I].Visible := (FScene <> nil) and (I < FScene.LiveParamCount);
        FParamBars[I].Visible := FParamNames[I].Visible;
        FParamValues[I].Visible := FParamNames[I].Visible;
        if FParamNames[I].Visible then
          begin
            P := FScene.LiveParams[I];
            FParamNames[I].Text := P.Name;
            FParamBars[I].Min := P.Min;
            FParamBars[I].Max := P.Max;
            if P.Max > P.Min then
                FParamBars[I].Value := P.Default
            else
                FParamBars[I].Value := 0.0;
          end;
      end;
  finally
    FUpdatingUI := False;
  end;
  UpdateParamLabels;
end;

procedure T_250_MotionLoomForm.UpdateParamLabels;
var
  I: Integer;
  P: TDemoLiveParam;
begin
  if FScene = nil then
      Exit;
  for I := 0 to 2 do
    if (I < FScene.LiveParamCount) and FParamValues[I].Visible then
      begin
        P := FScene.LiveParams[I];
        FParamValues[I].Text := Format('%.2f%s', [FParamBars[I].Value, P.Suffix]);
      end;
  FSpeedValue.Text := Format('%.2f x', [FSpeedBar.Value]);
end;

procedure T_250_MotionLoomForm.SyncUIFromParams;
var
  I: Integer;
begin
  FUpdatingUI := True;
  try
    if FScene <> nil then
      for I := 0 to 2 do
        if (I < FScene.LiveParamCount) and FParamBars[I].Visible then
            FParamBars[I].Value := FParamValue[I];
    FSpeedBar.Value := FSpeed;
    FAnimateCheck.IsChecked := FAnimate;
  finally
    FUpdatingUI := False;
  end;
  UpdateParamLabels;
end;

procedure T_250_MotionLoomForm.ParamChanged(Sender: TObject);
var
  I: Integer;
begin
  if FUpdatingUI or (FScene = nil) then
      Exit;
  FSpeed := FSpeedBar.Value;
  for I := 0 to 2 do
    if (I < FScene.LiveParamCount) and FParamBars[I].Visible then
        FParamValue[I] := FParamBars[I].Value;
  FAnimate := FAnimateCheck.IsChecked;
  UpdateParamLabels;
  RenderSceneNow;
end;

procedure T_250_MotionLoomForm.BtnResetClick(Sender: TObject);
var
  I: Integer;
begin
  FUpdatingUI := True;
  try
    FSpeed := 1.0;
    FSpeedBar.Value := 1.0;
    FAnimate := True;
    FAnimateCheck.IsChecked := True;
    if FScene <> nil then
      for I := 0 to 2 do
        if I < FScene.LiveParamCount then
          begin
            FParamValue[I] := FParamDefault[I];
            FParamBars[I].Value := FParamDefault[I];
          end;
  finally
    FUpdatingUI := False;
  end;
  FAnimationTime := 0.0;
  FClock.Reset;
  FClock.Start;
  UpdateParamLabels;
  RenderSceneNow;
end;

procedure T_250_MotionLoomForm.BtnSnapshotClick(Sender: TObject);
begin
  CaptureWindowFrame('manual');
end;

procedure T_250_MotionLoomForm.CaptureWindowFrame(const APrefix: string);
var
  Shot: TBitmap;
  FileName: string;
begin
  { The whole window is captured, not only the paint box: the parameter deck is
    part of what a reader needs to see.  PaintTo renders the live controls, so
    the picture is the real UI and not a second offscreen scene. }
  if (ClientWidth < 2) or (ClientHeight < 2) then
      Exit;
  Shot := TBitmap.Create;
  try
    Shot.SetSize(Round(ClientWidth), Round(ClientHeight));
    if Shot.Canvas.BeginScene then
      try
        Self.PaintTo(Shot.Canvas);
      finally
        Shot.Canvas.EndScene;
      end;
    if SameText(APrefix, 'screen') then
        FileName := DemoFile('_screen.png')
    else
      begin
        Inc(FShotIndex);
        FileName := DemoFile(Format('_shot_%.2d.png', [FShotIndex]));
      end;
    Shot.SaveToFile(FileName);
    if FileExists(FileName) then
        LogStatus(Format('snapshot=%s bytes=%d',
          [ExtractFileName(FileName), TFile.GetSize(FileName)]))
    else
        LogStatus('snapshot_missing=' + FileName);
  finally
    Shot.Free;
  end;
end;

procedure T_250_MotionLoomForm.BtnExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written here
    while the window still has pixels to capture. }
  WriteExitArtifacts;
  Timer1.Enabled := False;
  Application.Terminate;
end;

procedure T_250_MotionLoomForm.RenderSceneNow;
begin
  if pbScene <> nil then
      pbScene.Repaint;
end;

procedure T_250_MotionLoomForm.Timer1Timer(Sender: TObject);
var
  Elapsed: Double;
begin
  { Keep the pooled engine and its cadence in sync with the UI clock. }
  CheckThread;
  EnginePool.Progress();
  Elapsed := FClock.ElapsedMilliseconds / 1000.0;
  if FAnimate then
      FAnimationTime := Elapsed * FSpeed;
  RenderSceneNow;
  Inc(FFrameCount);
  if (Elapsed - FLastFpsTime) >= 0.35 then
    begin
      if (Elapsed - FLastFpsTime) > 0 then
          FDisplayedFps := FFrameCount / (Elapsed - FLastFpsTime)
      else
          FDisplayedFps := 0.0;
      FLastFpsTime := Elapsed;
      FFrameCount := 0;
    end;
  FStatus.Text := Format('%.1f FPS / T %.2f', [FDisplayedFps, FAnimationTime]);
end;

procedure T_250_MotionLoomForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  PaintLive(Canvas, pbScene.Width, pbScene.Height);
end;

procedure T_250_MotionLoomForm.PaintLive(Canvas: TCanvas;
  AWidth, AHeight: Single);
var
  Ctx: TDemoContext;
  D: TDrawEngine;
  M: System.Math.Vectors.TMatrix;
  S: Single;
begin
  if (Canvas = nil) or (AWidth < 2) or (AHeight < 2) then
      Exit;

  { Clear the real control surface; a resize can never reveal a white gap. }
  Canvas.Fill.Color := $FF000000;
  Canvas.FillRect(RectF(0, 0, AWidth, AHeight), 0.0);
  if FScene = nil then
      Exit;

  { Bind the pooled engine to the live paint box canvas.  No intermediate bitmap
    exists on this path: every command lands on the FMX canvas. }
  D := TDIntf.DrawEngine_Interface.SetSurfaceAndGetDrawPool(Canvas, pbScene);
  D.ViewOptions := [];
  D.SetSize(DEMO_WIDTH, DEMO_HEIGHT);
  D.ResetCamera;

  Ctx.Width := DEMO_WIDTH;
  Ctx.Height := DEMO_HEIGHT;
  Ctx.Time := FAnimationTime;
  Ctx.SceneIndex := 1;
  Ctx.SceneCount := 1;
  Ctx.LiveActive := FAnimate;
  Ctx.LiveParam[0] := FParamValue[0];
  Ctx.LiveParam[1] := FParamValue[1];
  Ctx.LiveParam[2] := FParamValue[2];

  { One uniform scale keeps the authored aspect ratio; the remainder becomes a
    centred black band instead of a distorted picture. }
  S := Min(AWidth / DEMO_WIDTH, AHeight / DEMO_HEIGHT);
  M := System.Math.Vectors.TMatrix.CreateScaling(S, S);
  M.m31 := (AWidth - DEMO_WIDTH * S) * 0.5;
  M.m32 := (AHeight - DEMO_HEIGHT * S) * 0.5;
  Canvas.SetMatrix(M);
  try
    D.FillBox(RectV2(-2, -2, DEMO_WIDTH + 2, DEMO_HEIGHT + 2), BgColor);
    FScene.Render(D, Ctx);
    D.Flush;
  finally
    Canvas.SetMatrix(System.Math.Vectors.TMatrix.Identity);
  end;
end;

{ --------------------------- automation support --------------------------- }

{ --------------------------- file contract ---------------------------------
  Every runtime file lives in the directory of the exe and carries the exe name
  as its prefix, so the exe plus its files can be copied anywhere:

    <exe>_data.json    live parameters, read back on the next start
    <exe>_run.log      append-only trace and status, written at exit
    <exe>_screen.png   the live window at exit
    <exe>_shot_NN.png  manual snapshots
    <exe>_frame_NN.png frames of an unattended --auto run

  No absolute path is ever built and no sub directory is ever created. }

function T_250_MotionLoomForm.OutputDirectory: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function T_250_MotionLoomForm.DemoFile(const ASuffix: string): string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ASuffix;
end;

procedure T_250_MotionLoomForm.AppendTrace(const AText: string);
begin
  { Immediate, append-only diagnostics: a run that dies still leaves a log. }
  TFile.AppendAllText(DemoFile('_run.log'),
    Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
end;

procedure T_250_MotionLoomForm.LogStatus(const AText: string);
begin
  if FStatusLines <> nil then
      FStatusLines.Add(AText);
  AppendTrace('status: ' + AText);
end;

{ Parameters are persisted as JSON so a restart continues where the last run
  stopped.  Loading clamps into the range the scene declares: a hand edited file
  must never drive a control outside its own domain. }
procedure T_250_MotionLoomForm.LoadDemoData;
var
  J: TZ_JsonObject;
  F: string;
  I: Integer;
begin
  F := DemoFile('_data.json');
  if not FileExists(F) then
      Exit;
  J := TZ_JsonObject.Create;
  try
    { LoadFromFile is silent on a broken file, so only keys that exist are
      consumed and the defaults stay in charge of everything else. }
    J.LoadFromFile(F);
    if J.Exists('speed') then
        FSpeed := EnsureRange(J.GetFloat('speed'), 0.2, 2.0);
    if J.Exists('animate') then
        FAnimate := J.GetBool('animate');
    if FScene <> nil then
      for I := 0 to Min(2, FScene.LiveParamCount - 1) do
        if J.Exists('param' + IntToStr(I)) then
            FParamValue[I] := EnsureRange(J.GetFloat('param' + IntToStr(I)),
              FScene.LiveParams[I].Min, FScene.LiveParams[I].Max);
    LogStatus('data=loaded ' + ExtractFileName(F));
  finally
    J.Free;
  end;
  SyncUIFromParams;
end;

procedure T_250_MotionLoomForm.SaveDemoData;
var
  J: TZ_JsonObject;
  I: Integer;
begin
  J := TZ_JsonObject.Create;
  try
    if FScene <> nil then
        J.SetString('scene', FScene.Meta.FileBase)
    else
        J.SetString('scene', '');
    for I := 0 to 2 do
        J.SetFloat('param' + IntToStr(I), FParamValue[I]);
    J.SetFloat('speed', FSpeed);
    J.SetBool('animate', FAnimate);
    J.SaveToFile(DemoFile('_data.json'));
  finally
    J.Free;
  end;
end;

{ The exit paperwork is written exactly once, whichever way the run ends: the
  EXIT button, the window close box, or the end of an unattended run. }
procedure T_250_MotionLoomForm.WriteExitArtifacts;
var
  SceneName: string;
begin
  if FExitFilesDone then
      Exit;
  FExitFilesDone := True;
  try
    SaveDemoData;
  except
    on E: Exception do
        AppendTrace('data:save-failed ' + E.ClassName + ': ' + E.Message);
  end;
  CaptureWindowFrame('screen');
  if FScene <> nil then
      SceneName := FScene.Meta.FileBase
  else
      SceneName := 'none';
  LogStatus(Format('exit scene=%s p0=%.3f p1=%.3f p2=%.3f speed=%.2f animate=%s',
    [SceneName, FParamValue[0], FParamValue[1], FParamValue[2], FSpeed,
     BoolToStr(FAnimate, True)]));
end;

procedure T_250_MotionLoomForm.FormCloseHandler(Sender: TObject; var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

procedure T_250_MotionLoomForm.ApplyCommandLineOptions;
var
  I, ParamIndex: Integer;
  S, Key, Value: string;
  V: Single;
  P: Integer;
begin
  I := 1;
  while I <= ParamCount do
    begin
      S := ParamStr(I);
      P := Pos('=', S);
      if P > 0 then
        begin
          Key := Copy(S, 1, P - 1);
          Value := Copy(S, P + 1, MaxInt);
        end
      else
        begin
          Key := S;
          Value := '';
          if (I < ParamCount) and (Key <> '--auto') then
            begin
              Value := ParamStr(I + 1);
              Inc(I);
            end;
        end;

      if SameText(Key, '--auto') then
          FAutoMode := True
      else if SameText(Key, '--frames') then
          FAutoFrames := Max(1, StrToIntDef(Value, 3))
      else if SameText(Key, '--ui-shot') then
        begin
          { A bare --ui-shot captures <exe>_screen.png; a value is only used
            while testing a different name. }
          if Value = '' then
              FUiShotFile := DemoFile('_screen.png')
          else
              FUiShotFile := Value;
        end
      else if SameText(Key, '--speed') then
        begin
          if TryStrToFloat(Value, V) then
              FSpeed := EnsureRange(V, 0.2, 2.0);
        end
      else if SameText(Key, '--p0') or SameText(Key, '--p1') or
        SameText(Key, '--p2') then
        begin
          if TryStrToFloat(Value, V) then
            begin
              ParamIndex := Ord(Key[4]) - Ord('0');
              if (FScene <> nil) and (ParamIndex >= 0) and
                (ParamIndex < FScene.LiveParamCount) then
                begin
                  FParamValue[ParamIndex] := EnsureRange(V,
                    FScene.LiveParams[ParamIndex].Min,
                    FScene.LiveParams[ParamIndex].Max);
                  FUpdatingUI := True;
                  try
                    FParamBars[ParamIndex].Value := FParamValue[ParamIndex];
                  finally
                    FUpdatingUI := False;
                  end;
                end;
            end;
        end;
      Inc(I);
    end;

  UpdateParamLabels;
end;

function T_250_MotionLoomForm.RunAutomation: Boolean;
begin
  Result := FAutoMode or (FUiShotFile <> '');
  if not Result then
      Exit;
  AppendTrace('automation:enter auto=' + BoolToStr(FAutoMode, True));
  if FAutoMode then
      RunAutoCapture(FAutoFrames)
  else
      RunUiShot(FUiShotFile);
  AppendTrace('automation:leave code=' + IntToStr(FExitCode));
end;

procedure T_250_MotionLoomForm.RunAutoCapture(AFrames: Integer);
var
  I: Integer;
  Bmp: TBitmap;
  Intf: TDrawEngineInterface_FMX;
  Eng: TDrawEngine;
  Scene: TDemoScene;
  Time: Double;
  FileName: string;

  { A single frame.  The bitmap, the interface and the engine are owned by the
    caller: scenes legitimately cache engine-owned helpers (particle fields,
    sequence textures, rasters) and rebuilding the engine per frame would leave
    those caches pointing at a freed engine. }
  procedure AddFrame(const AIndex: Integer; const ATime: Double);
  var
    C: TDemoContext;
  begin
    AppendTrace(Format('auto:frame-begin idx=%d time=%.3f', [AIndex, ATime]));

    C.Width := DEMO_WIDTH;
    C.Height := DEMO_HEIGHT;
    C.Time := ATime;
    C.SceneIndex := AIndex + 1;
    C.SceneCount := AFrames;
    C.LiveActive := FAnimate;
    C.LiveParam[0] := FParamValue[0];
    C.LiveParam[1] := FParamValue[1];
    C.LiveParam[2] := FParamValue[2];

    Eng.FillBox(RectV2(-2, -2, DEMO_WIDTH + 2, DEMO_HEIGHT + 2), BgColor);
    Scene.Render(Eng, C);
    Eng.Flush;

    FileName := DemoFile(Format('_frame_%.2d.png', [AIndex]));
    Bmp.SaveToFile(FileName);
    if not FileExists(FileName) then
      begin
        FExitCode := 1;
        LogStatus(Format('frame_%.2d missing after save: %s', [AIndex, FileName]));
      end
    else
        LogStatus(Format('frame=%.2d time=%.3f file=%s bytes=%d',
          [AIndex, ATime, FileName, TFile.GetSize(FileName)]));
    AppendTrace(Format('auto:frame-saved idx=%d bytes=%d', [AIndex,
      TFile.GetSize(FileName)]));
  end;

begin
  FStatusLines.Clear;
  { The scene descriptor is the single source of truth for identity strings. }
  if FScene <> nil then
    begin
      LogStatus('scene=' + FScene.Meta.FileBase);
      LogStatus('title=' + FScene.Meta.Title);
    end;
  LogStatus(Format('param0=%.3f param1=%.3f param2=%.3f',
    [FParamValue[0], FParamValue[1], FParamValue[2]]));
  AppendTrace('auto:start dir=' + OutputDirectory);

  { One engine lives for the whole automated run, exactly like the live host,
    so engine-owned caches inside the scene stay valid across frames. }
  Bmp := TBitmap.Create;
  Intf := TDrawEngineInterface_FMX.Create;
  Eng := TDrawEngine.Create;
  try
    Bmp.SetSize(DEMO_WIDTH, DEMO_HEIGHT);
    Bmp.Canvas.Font.Family := 'Segoe UI';
    Bmp.Canvas.Font.Size := 14;
    Intf.SetSurface(Bmp.Canvas, Bmp);
    Eng.DrawInterface := Intf;
    Eng.SetSize;
    Eng.ViewOptions := [];

    { A dedicated instance keeps the automated frames independent from whatever
      an interactive session may have already simulated. }
    Scene := TDemoMotionLoom.Create;
    try
      try
        for I := 0 to AFrames - 1 do
          begin
            { Fixed capture times make the frames reproducible: 0.90 s apart,
              exactly the cadence the original live host used. }
            Time := 0.90 * (I + 1);
            AddFrame(I, Time);
          end;
        LogStatus(Format('auto_complete frames=%d exit=%d', [AFrames, FExitCode]));
      except
        on E: Exception do
          begin
            FExitCode := 1;
            LogStatus('exception=' + E.ClassName + ': ' + E.Message);
            { The stack is only informative when the project carries debug info,
              but it costs nothing to record it whenever the RTL can resolve it. }
            if E.StackTrace <> '' then
                LogStatus('stack=' + StringReplace(E.StackTrace, sLineBreak,
                  ' | ', [rfReplaceAll]));
          end;
      end;
    finally
      Scene.Free;
    end;
  finally
    Eng.Free;
    Intf.Free;
    Bmp.Free;
  end;
  { The frames and the log are already on disk; the parameter set that produced
    them is written beside them so the run can be repeated exactly. }
  SaveDemoData;
end;

procedure T_250_MotionLoomForm.RunUiShot(const AFile: string);
var
  I: Integer;
  Shot: TBitmap;
  Target: string;
begin
  { The live path is exercised exactly once: show, pump, screenshot, exit. }
  if AFile = '' then
      Target := DemoFile('_screen.png')
  else
      Target := AFile;
  Show;
  { No animation timer on this path: the page is laid out by the message loop,
    painted once and captured.  HandleMessage is used instead of
    ProcessMessages because the queue of a live scene is never empty: draining
    it in one call can spin forever, one message at a time cannot. }
  AppendTrace('ui:shown');
  FStarted := True;
  FClock.Reset;
  FClock.Start;
  for I := 1 to 60 do
    begin
      Application.HandleMessage;
      Sleep(5);
    end;
  AppendTrace('ui:pumped');
  Shot := TBitmap.Create;
  try
    try
      Shot.SetSize(Round(ClientWidth), Round(ClientHeight));
      if Shot.Canvas.BeginScene then
        try
          AppendTrace('ui:paint-enter');
          Self.PaintTo(Shot.Canvas);
          AppendTrace('ui:paint-leave');
        finally
          Shot.Canvas.EndScene;
        end;
      Shot.SaveToFile(Target);
      AppendTrace('ui:saved');
      if TFile.Exists(Target) then
          LogStatus(Format('ui_shot=%s bytes=%d',
            [ExtractFileName(Target), TFile.GetSize(Target)]))
      else
        begin
          FExitCode := 1;
          LogStatus('ui_shot_missing=' + Target);
        end;
    except
      on E: Exception do
        begin
          FExitCode := 1;
          LogStatus('ui_shot_exception=' + E.ClassName + ': ' + E.Message);
        end;
    end;
  finally
    Shot.Free;
  end;
  { Halt follows immediately, so the exit paperwork is written here. }
  SaveDemoData;
  if FScene <> nil then
      LogStatus(Format('exit scene=%s p0=%.3f p1=%.3f p2=%.3f',
        [FScene.Meta.FileBase, FParamValue[0], FParamValue[1], FParamValue[2]]));
end;

end.
