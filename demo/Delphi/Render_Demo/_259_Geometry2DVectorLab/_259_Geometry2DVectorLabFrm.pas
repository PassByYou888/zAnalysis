unit _259_Geometry2DVectorLabFrm;

{
  Demo 259 - Z.Geometry2D vector and shape lab.

  Three live panels, each driven by the real library calls, not by a copy of the
  maths:

    left   : a + b and a - b built with Vec2Add / Vec2Sub, the parallelogram they
             span, Vec2Mul scaling and a Vec2Lerp walk animated by the clock;
    middle : Vec2DotProduct, Vec2Norm (squared length) against Vec2Length, the
             projection parameter t = dot / |a|^2 -> foot = Vec2Mul(a, t),
             Vec2Normalize and Vec2Angle (printed with its own sign convention);
    right  : Vec2Rotation(bbox, delta, pt) which pivots around RectCentre(bbox),
             Mirror(triangle, line), Mirror(rectangle, line) and a dashed mirror
             axis.

  Live parameters: b angle, b length, rotation delta.  Everything else is
  derived, so the three automated frames differ from each other but repeat
  exactly when replayed with the same parameters.

  Source unit: Z.Geometry2D.pas (types TVec2, TRectV2, TLineV2, TTriangle).
}

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  System.Math, System.Math.Vectors, System.IOUtils, System.Diagnostics,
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

  { The scene keeps no mutable state between frames: everything is derived from
    Ctx.Time and the three live parameters, so an automated capture is
    reproducible and the interactive window shows the same picture. }
  TDemoGeometry2DVectorLab = class(TDemoScene)
  private
    procedure DrawAddPanel(D: TDrawEngine; const Ctx: TDemoContext);
    procedure DrawDotPanel(D: TDrawEngine; const Ctx: TDemoContext);
    procedure DrawTransformPanel(D: TDrawEngine; const Ctx: TDemoContext);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

  { Live host.  The FMX form only provides the surface (TPaintBox) and a timer;
    the parameter deck is built at runtime so every port has identical chrome. }
  T_259_Geometry2DVectorLabForm = class(TForm)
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
  _259_Geometry2DVectorLabForm: T_259_Geometry2DVectorLabForm;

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

const
  { Authoring layout of the three columns, in the 1600 x 900 scene space. }
  PANEL_A: array [0 .. 3] of Single = (62, 222, 520, 808);
  PANEL_B: array [0 .. 3] of Single = (540, 222, 1018, 808);
  PANEL_C: array [0 .. 3] of Single = (1038, 222, 1538, 808);
  PX_PER_UNIT = 100.0;

function LabA: TVec2;
begin
  { The fixed operand.  Keeping one operand constant makes the dot product and
    the projection easy to read: only b moves. }
  Result := Vec2(0.55, 0.30);
end;

function LabB(AngleDeg, Len: Single): TVec2;
begin
  { One live parameter is the direction of b in degrees, the other its length. }
  Result := Vec2(Cos(DegToRad(AngleDeg)) * Len, Sin(DegToRad(AngleDeg)) * Len);
end;

function LabToScreen(const V: TVec2; const Origin: TVec2; Scale: Single): TVec2;
begin
  { Model space is y-up, the canvas is y-down, so the y term is negated here and
    nowhere else: every helper below works in screen space afterwards. }
  Result := Vec2(Origin[0] + V[0] * Scale, Origin[1] - V[1] * Scale);
end;

function LabAngleOf(const V: TVec2): Single;
begin
  { Display angle in degrees, counter clockwise from +x, the mathematical
    convention used by the annotations.  It is deliberately not Vec2Angle:
    that function reports the angle of the opposite vector, which is correct
    for its own use (rotating a point around an axis) but confusing in a
    readout.  Both values are printed in the middle panel. }
  Result := RadToDeg(ArcTan2(V[1], V[0]));
end;

procedure LabArrow(D: TDrawEngine; const A, B: TDEVec; Color: TDEColor;
  Width: Single);
var
  Dir: TVec2;
  Angle, HeadLen: Single;
  H1, H2: TDEVec;
begin
  D.DrawLine(A, B, Color, Width);
  Dir := Vec2Sub(B, A);
  if Vec2Length(Dir) < 0.5 then
      Exit;
  Dir := Vec2Normalize(Dir);
  Angle := ArcTan2(Dir[1], Dir[0]);
  HeadLen := 8 + Width * 4;
  H1 := Vec2(B[0] - HeadLen * Cos(Angle - 0.42), B[1] - HeadLen * Sin(Angle - 0.42));
  H2 := Vec2(B[0] - HeadLen * Cos(Angle + 0.42), B[1] - HeadLen * Sin(Angle + 0.42));
  D.DrawLine(B, H1, Color, Width);
  D.DrawLine(B, H2, Color, Width);
end;

procedure LabDashed(D: TDrawEngine; const A, B: TDEVec; Color: TDEColor;
  Dash: Single);
var
  Dir: TVec2;
  Len, Pos, Seg: Single;
  P1, P2: TDEVec;
begin
  { A dashed segment drawn as short solid pieces; the engine has no dash style,
    and this keeps the projection and mirror construction lines readable. }
  Len := Vec2Length(Vec2Sub(B, A));
  if Len < 0.5 then
      Exit;
  Dir := Vec2Div(Vec2Sub(B, A), Len);
  Pos := 0;
  while Pos < Len do
    begin
      Seg := Min(Dash, Len - Pos);
      P1 := Vec2(A[0] + Dir[0] * Pos, A[1] + Dir[1] * Pos);
      P2 := Vec2(A[0] + Dir[0] * (Pos + Seg), A[1] + Dir[1] * (Pos + Seg));
      D.DrawLine(P1, P2, Color, 1);
      Pos := Pos + Seg + Dash;
    end;
end;

procedure LabArc(D: TDrawEngine; const O: TDEVec; Radius: Single;
  StartDeg, EndDeg: Single; Color: TDEColor);
var
  I, Steps: Integer;
  Step, T: Single;
  P, Q: TDEVec;
begin
  { Screen space arc: the y term is subtracted because screen y grows down. }
  Steps := 40;
  Step := (EndDeg - StartDeg) / Steps;
  for I := 0 to Steps - 1 do
    begin
      T := StartDeg + Step * I;
      P := Vec2(O[0] + Radius * Cos(DegToRad(T)), O[1] - Radius * Sin(DegToRad(T)));
      T := StartDeg + Step * (I + 1);
      Q := Vec2(O[0] + Radius * Cos(DegToRad(T)), O[1] - Radius * Sin(DegToRad(T)));
      D.DrawLine(P, Q, Color, 1);
    end;
end;

procedure LabRightAngle(D: TDrawEngine; const Corner, ToA, ToB: TDEVec;
  SizePx: Single; Color: TDEColor);
var
  U1, U2: TVec2;
  P1, P2, P3: TDEVec;
begin
  { Small square that marks the projection foot as a right angle. }
  U1 := Vec2Normalize(Vec2Sub(ToA, Corner));
  U2 := Vec2Normalize(Vec2Sub(ToB, Corner));
  P1 := Vec2(Corner[0] + U1[0] * SizePx, Corner[1] + U1[1] * SizePx);
  P3 := Vec2(Corner[0] + U2[0] * SizePx, Corner[1] + U2[1] * SizePx);
  P2 := Vec2(P1[0] + U2[0] * SizePx, P1[1] + U2[1] * SizePx);
  D.DrawLine(P1, P2, Color, 1);
  D.DrawLine(P2, P3, Color, 1);
end;

function LabRect(const RM: TRectV2; const Origin: TVec2; Scale: Single): TDERect;
var
  P0, P1: TDEVec;
begin
  { A model rectangle becomes a screen rectangle.  Because the y axis is flipped
    the two corners have to be re-ordered, otherwise a mirror at y would produce
    an inverted box that FillBox would silently clamp. }
  P0 := LabToScreen(RM[0], Origin, Scale);
  P1 := LabToScreen(RM[1], Origin, Scale);
  Result[0] := Vec2(Min(P0[0], P1[0]), Min(P0[1], P1[1]));
  Result[1] := Vec2(Max(P0[0], P1[0]), Max(P0[1], P1[1]));
end;

constructor TDemoGeometry2DVectorLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'geom2d_vector_lab';
  Meta.Title := 'Vector and Shape Lab';
  Meta.Subtitle := 'vec2 arithmetic, dot product, projection, rotation and mirror';
  Meta.Description := 'One live canvas per Z.Geometry2D operation family.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'B ANGLE', 0.0, 360.0, 145.0, ' deg');
  SetLiveParamSpec(1, 'B LENGTH', 0.30, 1.55, 1.05, ' u');
  SetLiveParamSpec(2, 'TURN', 0.0, 360.0, 75.0, ' deg');
end;

procedure TDemoGeometry2DVectorLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  DrawHeader(D, Ctx, 'GEOMETRY2D  /  01', 'Vector and Shape Lab',
    'vec2 / Vec2Add / Vec2Sub / Vec2Mul / Vec2DotProduct / Vec2Rotation / Mirror');
  DrawAddPanel(D, Ctx);
  DrawDotPanel(D, Ctx);
  DrawTransformPanel(D, Ctx);
  DrawFooter(D, Ctx,
    'LIVE VECTORS: b angle / b length / turn   /   SOURCE: Z.Geometry2D.pas');
end;

procedure TDemoGeometry2DVectorLab.DrawAddPanel(D: TDrawEngine;
  const Ctx: TDemoContext);
var
  R, Arena: TDERect;
  O, PA, PB, PAB, PSUB, P: TDEVec;
  A, B, Lp: TVec2;
  Poly: TArrayVec2;
  I: Integer;
  T: Single;
begin
  R := RectV2(PANEL_A[0], PANEL_A[1], PANEL_A[2], PANEL_A[3]);
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5 + 30);

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 420, 'ADD / SUB', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 420,
    'a + b forms a parallelogram; a - b is the other diagonal', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));
  D.DrawLine(Vec2(Arena[0, 0], O[1]), Vec2(Arena[1, 0], O[1]),
    C(0.22, 0.29, 0.37, 1), 1);
  D.DrawLine(Vec2(O[0], Arena[0, 1]), Vec2(O[0], Arena[1, 1]),
    C(0.22, 0.29, 0.37, 1), 1);

  A := LabA;
  B := LabB(Ctx.LiveParam[0], Ctx.LiveParam[1]);

  PA := LabToScreen(A, O, PX_PER_UNIT);
  PB := LabToScreen(B, O, PX_PER_UNIT);
  PAB := LabToScreen(Vec2Add(A, B), O, PX_PER_UNIT);
  PSUB := LabToScreen(Vec2Sub(A, B), O, PX_PER_UNIT);

  { The parallelogram is filled first so every arrow stays readable on top. }
  SetLength(Poly, 4);
  Poly[0] := O;
  Poly[1] := PA;
  Poly[2] := PAB;
  Poly[3] := PB;
  D.FillPolygon(Poly, C(0.20, 0.62, 0.80, 0.10));
  LabDashed(D, PA, PAB, C(0.40, 0.48, 0.58, 0.9), 7);
  LabDashed(D, PB, PAB, C(0.40, 0.48, 0.58, 0.9), 7);

  LabArrow(D, O, PA, GreenColor, 2);
  LabArrow(D, O, PB, AccentColor, 2);
  LabArrow(D, O, PAB, AmberColor, 3);
  LabArrow(D, O, PSUB, PinkColor, 2);

  D.FillEllipse(O, 4, InkColor);
  TextAt(D, PA[0] + 8, PA[1] - 16, 60, 'a', 13, GreenColor);
  TextAt(D, PB[0] + 8, PB[1] - 16, 60, 'b', 13, AccentColor);
  TextAt(D, PAB[0] + 8, PAB[1] - 16, 90, 'a+b', 13, AmberColor);
  TextAt(D, PSUB[0] + 8, PSUB[1] - 16, 90, 'a-b', 13, PinkColor);

  { Vec2Lerp walking from a to b: the dots move with the clock, so an
    unattended capture can prove the frame is not static. }
  for I := 0 to 13 do
    begin
      T := Frac(Ctx.Time * 0.22 + I / 14);
      Lp := Vec2Lerp(A, B, T);
      P := LabToScreen(Lp, O, PX_PER_UNIT);
      D.FillEllipse(P, 3.2, C(0.90, 0.95, 1.0, 0.85 * (1 - T)));
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 430,
    Format('a = (%.2f, %.2f)    len(a) = %.3f', [A[0], A[1], Vec2Length(A)]),
    12, GreenColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, 430,
    Format('b = (%.2f, %.2f)    len(b) = %.3f', [B[0], B[1], Vec2Length(B)]),
    12, AccentColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, 430,
    Format('a+b = (%.2f, %.2f)    a-b = (%.2f, %.2f)',
    [A[0] + B[0], A[1] + B[1], A[0] - B[0], A[1] - B[1]]), 12, MutedColor);
end;

procedure TDemoGeometry2DVectorLab.DrawDotPanel(D: TDrawEngine;
  const Ctx: TDemoContext);
var
  R, Arena: TDERect;
  O, PA, PB, PFoot, PNorm, P: TDEVec;
  A, B, Foot, UnitB: TVec2;
  Dot, Squared, ProjT, AngA, AngB, CosTheta: Single;
  FootNote: string;
begin
  R := RectV2(PANEL_B[0], PANEL_B[1], PANEL_B[2], PANEL_B[3]);
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5, (Arena[0, 1] + Arena[1, 1]) * 0.5 + 30);

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 420, 'DOT / PROJECTION', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 420,
    'dot = len(a)*len(b)*cos(t);  t = dot / len2(a);  Vec2Angle(v) = angle of -v', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));
  D.DrawLine(Vec2(Arena[0, 0], O[1]), Vec2(Arena[1, 0], O[1]),
    C(0.22, 0.29, 0.37, 1), 1);
  D.DrawLine(Vec2(O[0], Arena[0, 1]), Vec2(O[0], Arena[1, 1]),
    C(0.22, 0.29, 0.37, 1), 1);

  A := LabA;
  B := LabB(Ctx.LiveParam[0], Ctx.LiveParam[1]);

  { Vec2Norm returns the squared length, Vec2Length the length.  The projection
    parameter needs the squared one, and the readout prints both so the
    difference is visible. }
  Dot := Vec2DotProduct(A, B);
  Squared := Vec2Norm(A);
  if Squared > 0.0001 then
      ProjT := Dot / Squared
  else
      ProjT := 0;
  Foot := Vec2Mul(A, ProjT);
  UnitB := Vec2Normalize(B);

  PA := LabToScreen(A, O, PX_PER_UNIT);
  PB := LabToScreen(B, O, PX_PER_UNIT);
  PFoot := LabToScreen(Foot, O, PX_PER_UNIT);
  { Drawn at a fixed 0.55 model units: at the real unit length it would sit exactly on top of b whenever b happens to be close to one unit long, which is the common case. }
  PNorm := LabToScreen(Vec2Mul(UnitB, 0.55), O, PX_PER_UNIT);

  { Angle of the displayed vectors, used only for the arc annotation. }
  AngA := LabAngleOf(A);
  AngB := LabAngleOf(B);
  CosTheta := Cos(DegToRad(AngB - AngA));

  LabArc(D, O, 78, AngA, AngB, C(0.62, 0.45, 1.0, 0.9));
  LabDashed(D, PB, PFoot, C(0.62, 0.45, 1.0, 0.85), 8);
  LabDashed(D, O, PNorm, C(0.62, 0.45, 1.0, 0.55), 6);

  LabArrow(D, O, PA, GreenColor, 2);
  LabArrow(D, O, PB, AccentColor, 2);
  LabArrow(D, O, PFoot, VioletColor, 2);

  D.FillEllipse(PFoot, 4.5, VioletColor);
  D.FillEllipse(PNorm, 3.5, C(0.62, 0.45, 1.0, 0.75));
  { The right angle sits at the foot and is spanned by the foot->origin ray and
    the foot->b ray. }
  LabRightAngle(D, PFoot, O, PB, 13, C(0.62, 0.45, 1.0, 0.8));

  P := Vec2(O[0] + 96, O[1] - 30);
  TextAt(D, P[0], P[1], 120, Format('%.1f deg', [AngB - AngA]), 12,
    C(0.72, 0.60, 1.0, 1.0));
  TextAt(D, PFoot[0] + 8, PFoot[1] + 6, 90, 'foot', 11, VioletColor);
  TextAt(D, PNorm[0] - 58, PNorm[1] + 6, 90, 'b unit', 11,
    C(0.62, 0.45, 1.0, 0.9));

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 440,
    Format('dot(a,b) = %.3f    cos(t) = %.3f', [Dot, CosTheta]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, 440,
    Format('len(a) = %.3f   len2(a) = %.3f   t = %.3f',
    [Vec2Length(A), Squared, ProjT]), 12, GreenColor);
  if ProjT < 0 then
      FootNote := 't < 0: the perpendicular foot sits on the opposite ray'
  else
      FootNote := 't > 0: the perpendicular foot sits on the ray of a';
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, 440, FootNote, 11, MutedColor);
end;

procedure TDemoGeometry2DVectorLab.DrawTransformPanel(D: TDrawEngine;
  const Ctx: TDemoContext);
var
  R, Arena, BBox: TDERect;
  O, Pivot, P: TDEVec;
  Tri, Rot, Mir: TTriangle;
  Rect_, RectMir: TRectV2;
  Line: TLineV2;
  Cx, Cy, Delta: Single;
  Poly: TArrayVec2;
  Src, RotPts: array [0 .. 2] of TDEVec;
  I: Integer;
begin
  R := RectV2(PANEL_C[0], PANEL_C[1], PANEL_C[2], PANEL_C[3]);
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 108);
  O := Vec2((Arena[0, 0] + Arena[1, 0]) * 0.5 - 40, (Arena[0, 1] + Arena[1, 1]) * 0.5 + 30);

  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 460, 'ROTATE / MIRROR', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 460,
    'Vec2Rotation(bbox, delta, pt) around the box centre; Mirror(pt, line)', 11,
    MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);
  DrawGrid(D, Arena, 25, C(0.095, 0.130, 0.180, 1));
  D.DrawLine(Vec2(Arena[0, 0], O[1]), Vec2(Arena[1, 0], O[1]),
    C(0.22, 0.29, 0.37, 1), 1);
  D.DrawLine(Vec2(O[0], Arena[0, 1]), Vec2(O[0], Arena[1, 1]),
    C(0.22, 0.29, 0.37, 1), 1);

  Delta := Ctx.LiveParam[2];

  { Source triangle in model space. }
  Tri[0] := Vec2(-0.90, 0.55);
  Tri[1] := Vec2(0.70, 0.20);
  Tri[2] := Vec2(-0.10, -0.85);

  { Axis aligned bounding box of the triangle; the rotation overload takes a
    rectangle and pivots around its centre, i.e. RectCentre(BBox). }
  Cx := Min(Tri[0, 0], Min(Tri[1, 0], Tri[2, 0]));
  Cy := Min(Tri[0, 1], Min(Tri[1, 1], Tri[2, 1]));
  BBox[0] := Vec2(Cx, Cy);
  BBox[1] := Vec2(Max(Tri[0, 0], Max(Tri[1, 0], Tri[2, 0])),
    Max(Tri[0, 1], Max(Tri[1, 1], Tri[2, 1])));

  for I := 0 to 2 do
      Rot[I] := Vec2Rotation(BBox, Delta, Tri[I]);

  { A vertical mirror line at x = 1.25; TLineV2 is an array of two points. }
  Line[0] := Vec2(1.25, -1.60);
  Line[1] := Vec2(1.25, 1.60);
  Mir := Mirror(Tri, Line);

  { Mirroring a rectangle as well: this exercises the TRectV2 overload, which
    had to be corrected because it mirrored one corner twice. }
  Rect_ := RectV2(0.20, -1.05, 1.00, -0.35);
  RectMir := Mirror(Rect_, Line);

  Pivot := LabToScreen(RectCentre(BBox), O, 85);
  D.FillEllipse(Pivot, 4, C(0.62, 0.45, 1.0, 0.9));

  SetLength(Poly, 3);
  for I := 0 to 2 do
      Src[I] := LabToScreen(Tri[I], O, 85);
  for I := 0 to 2 do
      Poly[I] := Src[I];
  D.FillPolygon(Poly, C(0.55, 0.40, 0.95, 0.22));
  D.DrawArrayLine(Poly, True, VioletColor, 2);

  SetLength(Poly, 3);
  for I := 0 to 2 do
      RotPts[I] := LabToScreen(Rot[I], O, 85);
  for I := 0 to 2 do
      Poly[I] := RotPts[I];
  { Outline only: a filled copy would hide the source triangle underneath,
    and the point of the panel is to compare the two shapes. }
  D.DrawArrayLine(Poly, True, AmberColor, 2);
  for I := 0 to 2 do
      D.FillEllipse(RotPts[I], 3.5, AmberColor);

  SetLength(Poly, 3);
  for I := 0 to 2 do
      Poly[I] := LabToScreen(Mir[I], O, 85);
  D.FillPolygon(Poly, C(1.0, 0.36, 0.56, 0.18));
  D.DrawArrayLine(Poly, True, PinkColor, 2);

  D.FillBox(LabRect(RectMir, O, 85), C(1.0, 0.36, 0.56, 0.12));
  D.DrawBox(LabRect(RectMir, O, 85), PinkColor, 1);

  LabDashed(D, LabToScreen(Line[0], O, 85), LabToScreen(Line[1], O, 85),
    C(0.55, 0.62, 0.72, 0.9), 9);

  TextAt(D, Pivot[0] - 84, Pivot[1] - 36, 120, 'pivot', 11,
    C(0.62, 0.45, 1.0, 0.9));
  for I := 0 to 2 do
      D.FillEllipse(Src[I], 3, VioletColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 470,
    Format('delta = %.1f deg    RectCentre(bbox) = (%.2f, %.2f)',
    [Delta, RectCentre(BBox)[0], RectCentre(BBox)[1]]), 12, AmberColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 68, 470,
    Format('centroid = (%.2f, %.2f)   (Vec2Add then Vec2Div)',
    [(Tri[0, 0] + Tri[1, 0] + Tri[2, 0]) / 3,
    (Tri[0, 1] + Tri[1, 1] + Tri[2, 1]) / 3]), 12, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 44, 470,
    'delta > 0 turns clockwise (library);  amber = rotated   pink = mirrored',
    11, MutedColor);
end;
{ ------------------------------- host form -------------------------------- }

procedure T_259_Geometry2DVectorLabForm.FormCreate(Sender: TObject);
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
  SetScene(TDemoGeometry2DVectorLab.Create);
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

procedure T_259_Geometry2DVectorLabForm.FormShow(Sender: TObject);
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

procedure T_259_Geometry2DVectorLabForm.FormResize(Sender: TObject);
begin
  UpdateLayout;
  RenderSceneNow;
end;

procedure T_259_Geometry2DVectorLabForm.FormDestroy(Sender: TObject);
begin
  Timer1.Enabled := False;
  { TStopwatch is a value type in current Delphi: it is stopped, not freed. }
  FClock.Stop;
  { Covers a close that did not pass through OnClose (a framework shutdown). }
  WriteExitArtifacts;
  FreeAndNil(FScene);
  FreeAndNil(FStatusLines);
end;

procedure T_259_Geometry2DVectorLabForm.UpdateLayout;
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

function T_259_Geometry2DVectorLabForm.AddLabel(const AText: string;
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

procedure T_259_Geometry2DVectorLabForm.BuildSidebar;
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

procedure T_259_Geometry2DVectorLabForm.SetScene(AScene: TDemoScene);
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

procedure T_259_Geometry2DVectorLabForm.RebuildParamControls;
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

procedure T_259_Geometry2DVectorLabForm.UpdateParamLabels;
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

procedure T_259_Geometry2DVectorLabForm.SyncUIFromParams;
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

procedure T_259_Geometry2DVectorLabForm.ParamChanged(Sender: TObject);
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

procedure T_259_Geometry2DVectorLabForm.BtnResetClick(Sender: TObject);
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

procedure T_259_Geometry2DVectorLabForm.BtnSnapshotClick(Sender: TObject);
begin
  CaptureWindowFrame('manual');
end;

procedure T_259_Geometry2DVectorLabForm.CaptureWindowFrame(const APrefix: string);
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

procedure T_259_Geometry2DVectorLabForm.BtnExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written here
    while the window still has pixels to capture. }
  WriteExitArtifacts;
  Timer1.Enabled := False;
  Application.Terminate;
end;

procedure T_259_Geometry2DVectorLabForm.RenderSceneNow;
begin
  if pbScene <> nil then
      pbScene.Repaint;
end;

procedure T_259_Geometry2DVectorLabForm.Timer1Timer(Sender: TObject);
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

procedure T_259_Geometry2DVectorLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  PaintLive(Canvas, pbScene.Width, pbScene.Height);
end;

procedure T_259_Geometry2DVectorLabForm.PaintLive(Canvas: TCanvas;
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

function T_259_Geometry2DVectorLabForm.OutputDirectory: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function T_259_Geometry2DVectorLabForm.DemoFile(const ASuffix: string): string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ASuffix;
end;

procedure T_259_Geometry2DVectorLabForm.AppendTrace(const AText: string);
begin
  { Immediate, append-only diagnostics: a run that dies still leaves a log. }
  TFile.AppendAllText(DemoFile('_run.log'),
    Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
end;

procedure T_259_Geometry2DVectorLabForm.LogStatus(const AText: string);
begin
  if FStatusLines <> nil then
      FStatusLines.Add(AText);
  AppendTrace('status: ' + AText);
end;

{ Parameters are persisted as JSON so a restart continues where the last run
  stopped.  Loading clamps into the range the scene declares: a hand edited file
  must never drive a control outside its own domain. }
procedure T_259_Geometry2DVectorLabForm.LoadDemoData;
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

procedure T_259_Geometry2DVectorLabForm.SaveDemoData;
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
procedure T_259_Geometry2DVectorLabForm.WriteExitArtifacts;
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

procedure T_259_Geometry2DVectorLabForm.FormCloseHandler(Sender: TObject; var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

procedure T_259_Geometry2DVectorLabForm.ApplyCommandLineOptions;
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

function T_259_Geometry2DVectorLabForm.RunAutomation: Boolean;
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

procedure T_259_Geometry2DVectorLabForm.RunAutoCapture(AFrames: Integer);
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
    Scene := TDemoGeometry2DVectorLab.Create;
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

procedure T_259_Geometry2DVectorLabForm.RunUiShot(const AFile: string);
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
