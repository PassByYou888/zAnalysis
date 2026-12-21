unit _238_RaymarchTorusFrm;

{
  V:\ demo 238 - Raymarched Torus.

  Ported from Render\FMXRenderDemoSuite\LiveProjects\22_raymarched_torus.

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
  System.Math, System.Math.Vectors, System.IOUtils, System.Diagnostics, Z.Geometry3D,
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
  { ------------------------ effect helpers -------------------------------- }
  { Byte-space colour used by the procedural scenes; TRColor is a packed
    Cardinal, so arithmetic must happen outside the record. }
  TDemoRGB = record
    R, G, B: Byte;
  end;

  { A tiny CPU-side colour grid.  The scene resolves one colour per texel and
    EDrawColorGrid uploads the whole grid as a single texture. }
  TDemoColorGrid = class
  private
    FWidth: Integer;
    FHeight: Integer;
    FColors: TArray<TRColor>;
    function GetPixel(X, Y: Integer): TRColor;
    procedure SetPixel(X, Y: Integer; const Value: TRColor);
  public
    procedure SetSize(AWidth, AHeight: Integer; AFill: TRColor);
    { First texel of one row, for the bulk bitmap upload. }
    function RowPtr(Y: Integer): PRColor;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property Pixel[X, Y: Integer]: TRColor read GetPixel write SetPixel; default;
  end;

function ERGB(R, G, B: Byte): TDemoRGB; inline;
function EMix(const A, B: TDemoRGB; T: Single): TDemoRGB;
function ERamp(T: Single; const Stops: array of TDemoRGB): TDemoRGB;
function ERColor(const C: TDemoRGB; A: Byte = 255): TRColor;
function EClamp(T: Single; Lo: Single = 0.0; Hi: Single = 1.0): Single;
function EHash01(X, Y, Seed: Integer): Single;
function ENoise2D(X, Y: Single; Seed: Integer): Single;
function EFbm2D(X, Y: Single; Octaves, Seed: Integer): Single;
procedure EBlurRaster(R: TMRaster; Radius: Integer);
procedure EDrawFullBitmap(D: TDrawEngine; B: TBitmap);
procedure EDrawColorGrid(D: TDrawEngine; G: TDemoColorGrid);
procedure EEffectChrome(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle, Note: string);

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

  TDemoRaymarch = class(TDemoScene)
  private
    FTexture: TDemoColorGrid;
    procedure BuildTexture(const Ctx: TDemoContext);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

  { Live host.  The FMX form only provides the surface (TPaintBox) and a timer;
    the parameter deck is built at runtime so every port has identical chrome. }
  T_238_RaymarchTorusForm = class(TForm)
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
  _238_RaymarchTorusForm: T_238_RaymarchTorusForm;

implementation

{$R *.fmx}

const
  { Width of the runtime parameter deck. }
  SidebarWidth = 320.0;

var
  { Texture staging bitmap shared by EDrawColorGrid.

    The grid is a plain CPU colour array; uploading it into one bitmap and
    drawing that bitmap as a single textured quad replaces Width * Height
    FillBox commands, which is what makes a high resolution grid affordable. }
  FGridBitmap: TBitmap = nil;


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
{ --------------------------- effect helpers -------------------------------- }

function ERGB(R, G, B: Byte): TDemoRGB;
begin
  Result.R := R;
  Result.G := G;
  Result.B := B;
end;

function EClamp(T: Single; Lo: Single = 0.0; Hi: Single = 1.0): Single;
begin
  if T < Lo then
      Result := Lo
  else if T > Hi then
      Result := Hi
  else
      Result := T;
end;

function EMix(const A, B: TDemoRGB; T: Single): TDemoRGB;
var
  K: Single;
begin
  K := EClamp(T);
  Result.R := Round(A.R + (B.R - A.R) * K);
  Result.G := Round(A.G + (B.G - A.G) * K);
  Result.B := Round(A.B + (B.B - A.B) * K);
end;

function ERamp(T: Single; const Stops: array of TDemoRGB): TDemoRGB;
var
  P: Single;
  I: Integer;
  L: Integer;
begin
  L := Length(Stops);
  if L = 0 then
      Exit(ERGB(0, 0, 0));
  if L = 1 then
      Exit(Stops[0]);

  P := EClamp(T) * (L - 1);
  I := System.Math.Floor(P);
  if I >= L - 1 then
      Exit(Stops[L - 1]);
  Result := EMix(Stops[I], Stops[I + 1], P - I);
end;

function ERColor(const C: TDemoRGB; A: Byte = 255): TRColor;
begin
  Result := RColor(C.R, C.G, C.B, A);
end;

function EHash01(X, Y, Seed: Integer): Single;
var
  H: Cardinal;
begin
  H := Cardinal(X) * $9E3779B9 xor Cardinal(Y) * $85EBCA6B xor
    Cardinal(Seed) * $C2B2AE35;
  H := (H xor (H shr 16)) * $7FEB352D;
  H := (H xor (H shr 15)) * $846CA68B;
  H := H xor (H shr 16);
  Result := Double(H) / 4294967295.0;
end;

function ENoise2D(X, Y: Single; Seed: Integer): Single;
var
  X0, Y0, FX, FY, SX, SY: Single;
  I0, J0: Integer;
  A, B, C, D: Single;
begin
  X0 := System.Math.Floor(X);
  Y0 := System.Math.Floor(Y);
  I0 := Trunc(X0);
  J0 := Trunc(Y0);
  FX := X - X0;
  FY := Y - Y0;
  SX := FX * FX * (3.0 - 2.0 * FX);
  SY := FY * FY * (3.0 - 2.0 * FY);

  A := EHash01(I0, J0, Seed);
  B := EHash01(I0 + 1, J0, Seed);
  C := EHash01(I0, J0 + 1, Seed);
  D := EHash01(I0 + 1, J0 + 1, Seed);

  Result := (A + (B - A) * SX) + ((C + (D - C) * SX) - (A + (B - A) * SX)) * SY;
end;

function EFbm2D(X, Y: Single; Octaves, Seed: Integer): Single;
var
  I: Integer;
  Frequency, Amplitude, Sum, Norm: Single;
begin
  Sum := 0.0;
  Norm := 0.0;
  Frequency := 1.0;
  Amplitude := 0.5;
  for I := 0 to Octaves - 1 do
    begin
      Sum := Sum + ENoise2D(X * Frequency, Y * Frequency, Seed + I * 37) * Amplitude;
      Norm := Norm + Amplitude;
      Frequency := Frequency * 2.03;
      Amplitude := Amplitude * 0.52;
    end;
  if Norm > 0 then
      Result := Sum / Norm
  else
      Result := 0.0;
end;

procedure EBlurRaster(R: TMRaster; Radius: Integer);
var
  Tmp: TMRaster;
  X, Y, K, Count, SumR, SumG, SumB, SumA: Integer;
begin
  if (R = nil) or (Radius <= 0) then
      Exit;

  Tmp := NewRaster;
  try
    Tmp.SetSize(R.Width, R.Height, RColor(0, 0, 0, 0));

    { Horizontal pass. }
    for Y := 0 to R.Height - 1 do
      for X := 0 to R.Width - 1 do
        begin
          SumR := 0;
          SumG := 0;
          SumB := 0;
          SumA := 0;
          Count := 0;
          for K := -Radius to Radius do
            if (X + K >= 0) and (X + K < R.Width) then
              begin
                Inc(SumR, R.PixelRed[X + K, Y]);
                Inc(SumG, R.PixelGreen[X + K, Y]);
                Inc(SumB, R.PixelBlue[X + K, Y]);
                Inc(SumA, R.PixelAlpha[X + K, Y]);
                Inc(Count);
              end;
          if Count > 0 then
              Tmp.Pixel[X, Y] := RColor(SumR div Count, SumG div Count,
                SumB div Count, SumA div Count);
        end;

    { Vertical pass back into R. }
    for Y := 0 to R.Height - 1 do
      for X := 0 to R.Width - 1 do
        begin
          SumR := 0;
          SumG := 0;
          SumB := 0;
          SumA := 0;
          Count := 0;
          for K := -Radius to Radius do
            if (Y + K >= 0) and (Y + K < R.Height) then
              begin
                Inc(SumR, Tmp.PixelRed[X, Y + K]);
                Inc(SumG, Tmp.PixelGreen[X, Y + K]);
                Inc(SumB, Tmp.PixelBlue[X, Y + K]);
                Inc(SumA, Tmp.PixelAlpha[X, Y + K]);
                Inc(Count);
              end;
          if Count > 0 then
              R.Pixel[X, Y] := RColor(SumR div Count, SumG div Count,
                SumB div Count, SumA div Count);
        end;
  finally
    Tmp.Free;
  end;
end;

procedure EDrawFullBitmap(D: TDrawEngine; B: TBitmap);
begin
  if B = nil then
      Exit;
  D.DrawPicture(B, RectV2(0, 0, B.Width, B.Height),
    RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT), 1.0);
end;

procedure TDemoColorGrid.SetSize(AWidth, AHeight: Integer; AFill: TRColor);
var
  I: Integer;
begin
  FWidth := AWidth;
  FHeight := AHeight;
  SetLength(FColors, FWidth * FHeight);
  for I := 0 to High(FColors) do
      FColors[I] := AFill;
end;

function TDemoColorGrid.GetPixel(X, Y: Integer): TRColor;
begin
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then
      Result := 0
  else
      Result := FColors[Y * FWidth + X];
end;

procedure TDemoColorGrid.SetPixel(X, Y: Integer; const Value: TRColor);
begin
  if (X >= 0) and (Y >= 0) and (X < FWidth) and (Y < FHeight) then
      FColors[Y * FWidth + X] := Value;
end;

function TDemoColorGrid.RowPtr(Y: Integer): PRColor;
begin
  if (FWidth < 1) or (Y < 0) or (Y >= FHeight) then
      Result := nil
  else
      Result := @FColors[Y * FWidth];
end;

{ Upload the finished grid into the staging bitmap, then draw that bitmap as a
  single quad over the whole scene.

  Every texel used to cost one FillBox command, so the resolution had to stay
  tiny.  A row-wise memory copy is roughly two orders of magnitude cheaper per
  texel; the budget that frees up goes into texels, not into drawing commands,
  because here each texel is a seventy-eight step march. }
procedure EDrawColorGrid(D: TDrawEngine; G: TDemoColorGrid);
var
  Y: Integer;
  Data: TBitmapData;
  DstRow: PByte;
  SrcRow: PRColor;
begin
  if (D = nil) or (G = nil) or (G.Width < 1) or (G.Height < 1) then
      Exit;

  if FGridBitmap = nil then
      FGridBitmap := TBitmap.Create;
  if (FGridBitmap.Width <> G.Width) or (FGridBitmap.Height <> G.Height) then
      FGridBitmap.SetSize(G.Width, G.Height);

  { TRColor stores its channels in the same order as the bitmap's default
    ABGR_8888 layout, so rows can be copied verbatim: no per texel conversion. }
  if FGridBitmap.Map(TMapAccess.Write, Data) then
    try
      for Y := 0 to G.Height - 1 do
        begin
          SrcRow := G.RowPtr(Y);
          DstRow := PByte(Data.GetScanline(Y));
          if (SrcRow <> nil) and (DstRow <> nil) then
              Move(SrcRow^, DstRow^, G.Width * SizeOf(TRColor));
        end;
    finally
      FGridBitmap.Unmap(Data);
    end;

  D.DrawPicture(FGridBitmap, RectV2(0, 0, G.Width, G.Height),
    RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT), 1.0);
end;

procedure EEffectChrome(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle, Note: string);
var
  W, H: Single;
  SceneText: string;
begin
  W := Ctx.Width;
  H := Ctx.Height;

  D.FillBox(RectV2(0, 0, W, 176), C(0.015, 0.025, 0.040, 0.86));
  D.FillBox(RectV2(0, 0, W, 3), AccentColor);
  Eyebrow(D, 54, 26, 'Z.DRAWENGINE  /  PROCEDURAL EFFECT', AccentColor);
  D.DrawText(Code, 11, RectV2(54, 48, 240, 68), MutedColor, False);
  D.DrawText(Title, 40, RectV2(52, 68, W - 420, 124), InkColor, False);
  D.DrawText(Subtitle, 14, RectV2(54, 130, W - 340, 160), MutedColor, False);
  SceneText := Format('SCENE %s  /  %d OF %d', [Code, Ctx.SceneIndex, Ctx.SceneCount]);
  D.DrawText(SceneText, 11, RectV2(W - 300, 42, W - 54, 62), MutedColor, False);
  D.DrawText('LIVE FMX CANVAS', 11, RectV2(W - 300, 62, W - 54, 82),
    AccentColor, True);

  D.FillBox(RectV2(0, H - 78, W, H), C(0.015, 0.025, 0.040, 0.72));
  D.DrawLine(Vec2(54, H - 78), Vec2(W - 54, H - 78),
    C(0.3, 0.5, 0.6, 0.35), 1);
  D.DrawText(Note, 10, RectV2(54, H - 58, W - 360, H - 22), MutedColor, False);
  D.DrawText(Format('%d x %d  /  %s', [Ctx.Width, Ctx.Height, 'LIVE FRAME']), 10,
    RectV2(W - 330, H - 58, W - 54, H - 22), MutedColor, False);
end;
const
  { Texture resolution of the march grid.  The grid is upscaled to the
    1600 x 900 scene by the engine; every texel here is a full ray march, so
    this is the most expensive grid in the set and stays at 320 x 180 - four
    times finer than the original 80 x 45 in each axis of texels while the
    whole march still fits inside one frame. }
  TEX_W = 480;
  TEX_H = 270;
  MAX_STEPS = 78;
  T_MAX = 9.0;
  EPS = 0.0012;

var
  GTilt: Single = 0.72;
  GMajor: Single = 1.0;
  GTube: Single = 0.36;
  GCamZ: Single = 3.55;
  GLightX: Single = -0.45;
  GLightY: Single = -0.55;
  GLightZ: Single = -0.70;

function V3(X, Y, Z: Single): TVec3;
begin
  Result[0] := X;
  Result[1] := Y;
  Result[2] := Z;
end;

function SdfTorus(const P: TVec3): Single;
var
  QY, QZ, Ring: Single;
begin
  { Tilt the torus around X so the hole stays visible. }
  QY := P[1] * Cos(GTilt) - P[2] * Sin(GTilt);
  QZ := P[1] * Sin(GTilt) + P[2] * Cos(GTilt);
  Ring := Sqrt(P[0] * P[0] + QY * QY) - GMajor;
  Result := Sqrt(Ring * Ring + QZ * QZ) - GTube;
end;

function NormalAt(const P: TVec3): TVec3;
var
  DX, DY, DZ: Single;
begin
  DX := SdfTorus(V3(P[0] + EPS, P[1], P[2])) - SdfTorus(V3(P[0] - EPS, P[1], P[2]));
  DY := SdfTorus(V3(P[0], P[1] + EPS, P[2])) - SdfTorus(V3(P[0], P[1] - EPS, P[2]));
  DZ := SdfTorus(V3(P[0], P[1], P[2] + EPS)) - SdfTorus(V3(P[0], P[1], P[2] - EPS));
  Result := V3(DX, DY, DZ);
  Result := V3(Result[0] / (2 * EPS), Result[1] / (2 * EPS), Result[2] / (2 * EPS));
end;

function Normalize3(const V: TVec3): TVec3;
var
  L: Single;
begin
  L := Sqrt(V[0] * V[0] + V[1] * V[1] + V[2] * V[2]);
  if L < 1E-7 then
      Exit(V3(0, 0, 1));
  Result := V3(V[0] / L, V[1] / L, V[2] / L);
end;

function Dot3(const A, B: TVec3): Single;
begin
  Result := A[0] * B[0] + A[1] * B[1] + A[2] * B[2];
end;

function MarchRay(const RO, RD: TVec3; out Hit: TVec3; out HitT: Single): Boolean;
var
  T, Dist: Single;
begin
  Result := False;
  T := 0.0;
  while T < T_MAX do
    begin
      Hit := V3(RO[0] + RD[0] * T, RO[1] + RD[1] * T, RO[2] + RD[2] * T);
      Dist := SdfTorus(Hit);
      if Dist < EPS then
        begin
          HitT := T;
          Result := True;
          Exit;
        end;
      T := T + Max(Dist, 0.0015);
    end;
  HitT := T;
end;

constructor TDemoRaymarch.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '22_raymarched_torus';
  Meta.Title := 'Raymarched Torus';
  Meta.Subtitle := 'Sphere tracing a tilted torus with gradient normals';
  Meta.Description := 'A solid SDF object with rim light and a procedural star field.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'TILT', 0.10, 1.50, 0.72, ' rad');
  SetLiveParamSpec(1, 'ZOOM', 0.70, 1.40, 1.0, ' x');
  SetLiveParamSpec(2, 'LIGHT', -1.0, 1.0, 0.0, '');
end;

destructor TDemoRaymarch.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoRaymarch.BuildTexture(const Ctx: TDemoContext);
var
  X, Y: Integer;
  U, V, Aspect, H, NdotL, Rim, T, Star, Spec, Bounce: Single;
  RO, RD, P, N, L, ViewDir, HalfV: TVec3;
  Col, Base: TDemoRGB;
begin
  GTilt := Ctx.LiveParam[0];
  GMajor := 1.0;
  GTube := 0.36;
  GCamZ := 3.05 + Ctx.LiveParam[1] * 0.50;
  GLightX := -0.45 + Ctx.LiveParam[2] * 0.70;
  GLightY := -0.55 + Ctx.LiveParam[2] * 0.20;
  GLightZ := -0.70;

  if FTexture = nil then
      FTexture := TDemoColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 3, 9, 255));
  Aspect := TEX_W / TEX_H;
  L := Normalize3(V3(GLightX, GLightY, GLightZ));

  for Y := 0 to TEX_H - 1 do
    for X := 0 to TEX_W - 1 do
      begin
        U := (X / (TEX_W - 1) - 0.5) * 1.45 * Aspect;
        V := (0.5 - Y / (TEX_H - 1)) * 1.45;

        { The object is at the origin; the camera looks along +Z. }
        RO := V3(Sin(Ctx.Time * 0.30) * 0.18, 0.0, -GCamZ);
        RD := Normalize3(V3(U - RO[0], V - RO[1], 1.0));

        if MarchRay(RO, RD, P, T) then
          begin
            N := Normalize3(NormalAt(P));
            ViewDir := Normalize3(V3(-RD[0], -RD[1], -RD[2]));
            H := Dot3(N, L);
            NdotL := Max(0.0, H);
            Rim := Power(1.0 - Min(1.0, Abs(Dot3(N, ViewDir))), 3.0);
            HalfV := Normalize3(V3(L[0] + ViewDir[0], L[1] + ViewDir[1],
              L[2] + ViewDir[2]));
            Spec := Power(Max(0.0, Dot3(N, HalfV)), 22.0);
            Bounce := Max(0.0, Dot3(N, V3(0.35, -0.75, -0.45)));

            { Material hue follows the surface direction; two lights add shape. }
            T := EClamp(N[0] * 0.18 + N[1] * 0.10 + 0.55);
            Base := ERamp(T, [ERGB(18, 44, 72), ERGB(31, 114, 126),
              ERGB(218, 126, 62), ERGB(255, 210, 130)]);
            Col := EMix(Base, ERGB(6, 10, 18), (1.0 - NdotL) * 0.78);
            Col := EMix(Col, ERGB(190, 235, 255), Rim * 0.72);
            Col := EMix(Col, ERGB(255, 246, 218), Spec * 0.34);
            Col := EMix(Col, ERGB(255, 184, 112), Bounce * 0.13);
          end
        else
          begin
            T := EClamp(1.0 - Sqrt(Sqr(U / 1.2) + Sqr(V / 1.2)));
            Col := ERamp(T, [ERGB(2, 4, 12), ERGB(5, 12, 28), ERGB(11, 26, 48)]);
            Star := EHash01(X, Y, 661);
            if Star > 0.9985 then
                Col := EMix(Col, ERGB(180, 220, 255), 0.68);
          end;

        FTexture.Pixel[X, Y] := ERColor(Col, 255);
      end;

end;

procedure TDemoRaymarch.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  EDrawColorGrid(D, FTexture);
  EEffectChrome(D, Ctx, '22', 'Raymarched Torus',
    'Sphere tracing a tilted torus with gradient normals',
    Format('LIVE RAYMARCH: tilt / zoom / light  /  GRID: %d x %d  /  STEPS: %d',
    [TEX_W, TEX_H, MAX_STEPS]));
end;
{ ------------------------------- host form -------------------------------- }

procedure T_238_RaymarchTorusForm.FormCreate(Sender: TObject);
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
  SetScene(TDemoRaymarch.Create);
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

procedure T_238_RaymarchTorusForm.FormShow(Sender: TObject);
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

procedure T_238_RaymarchTorusForm.FormResize(Sender: TObject);
begin
  UpdateLayout;
  RenderSceneNow;
end;

procedure T_238_RaymarchTorusForm.FormDestroy(Sender: TObject);
begin
  Timer1.Enabled := False;
  { TStopwatch is a value type in current Delphi: it is stopped, not freed. }
  FClock.Stop;
  { Covers a close that did not pass through OnClose (a framework shutdown). }
  WriteExitArtifacts;
  FreeAndNil(FScene);
  FreeAndNil(FStatusLines);
end;

procedure T_238_RaymarchTorusForm.UpdateLayout;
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

function T_238_RaymarchTorusForm.AddLabel(const AText: string;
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

procedure T_238_RaymarchTorusForm.BuildSidebar;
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

procedure T_238_RaymarchTorusForm.SetScene(AScene: TDemoScene);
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

procedure T_238_RaymarchTorusForm.RebuildParamControls;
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

procedure T_238_RaymarchTorusForm.UpdateParamLabels;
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

procedure T_238_RaymarchTorusForm.SyncUIFromParams;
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

procedure T_238_RaymarchTorusForm.ParamChanged(Sender: TObject);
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

procedure T_238_RaymarchTorusForm.BtnResetClick(Sender: TObject);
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

procedure T_238_RaymarchTorusForm.BtnSnapshotClick(Sender: TObject);
begin
  CaptureWindowFrame('manual');
end;

procedure T_238_RaymarchTorusForm.CaptureWindowFrame(const APrefix: string);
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

procedure T_238_RaymarchTorusForm.BtnExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written here
    while the window still has pixels to capture. }
  WriteExitArtifacts;
  Timer1.Enabled := False;
  Application.Terminate;
end;

procedure T_238_RaymarchTorusForm.RenderSceneNow;
begin
  if pbScene <> nil then
      pbScene.Repaint;
end;

procedure T_238_RaymarchTorusForm.Timer1Timer(Sender: TObject);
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

procedure T_238_RaymarchTorusForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  PaintLive(Canvas, pbScene.Width, pbScene.Height);
end;

procedure T_238_RaymarchTorusForm.PaintLive(Canvas: TCanvas;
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

function T_238_RaymarchTorusForm.OutputDirectory: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function T_238_RaymarchTorusForm.DemoFile(const ASuffix: string): string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ASuffix;
end;

procedure T_238_RaymarchTorusForm.AppendTrace(const AText: string);
begin
  { Immediate, append-only diagnostics: a run that dies still leaves a log. }
  TFile.AppendAllText(DemoFile('_run.log'),
    Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
end;

procedure T_238_RaymarchTorusForm.LogStatus(const AText: string);
begin
  if FStatusLines <> nil then
      FStatusLines.Add(AText);
  AppendTrace('status: ' + AText);
end;

{ Parameters are persisted as JSON so a restart continues where the last run
  stopped.  Loading clamps into the range the scene declares: a hand edited file
  must never drive a control outside its own domain. }
procedure T_238_RaymarchTorusForm.LoadDemoData;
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

procedure T_238_RaymarchTorusForm.SaveDemoData;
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
procedure T_238_RaymarchTorusForm.WriteExitArtifacts;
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

procedure T_238_RaymarchTorusForm.FormCloseHandler(Sender: TObject; var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

procedure T_238_RaymarchTorusForm.ApplyCommandLineOptions;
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

function T_238_RaymarchTorusForm.RunAutomation: Boolean;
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

procedure T_238_RaymarchTorusForm.RunAutoCapture(AFrames: Integer);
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
    Scene := TDemoRaymarch.Create;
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

procedure T_238_RaymarchTorusForm.RunUiShot(const AFile: string);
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

{ The staging bitmap is unit owned.  Delphi 13 rejects a unit that has only a
  finalization section, so the empty initialization section is required here. }
initialization

finalization
  FGridBitmap.Free;
  FGridBitmap := nil;

end.
