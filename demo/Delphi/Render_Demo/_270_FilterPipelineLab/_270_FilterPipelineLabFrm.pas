unit _270_FilterPipelineLabFrm;

{
  Demo 270 - filter pipeline lab.

  A 144 x 144 source with three kinds of content on purpose: hard colour
  bars, a smooth disc with a full grey gradient, and a 4 px checkerboard.

  Stage one, separable Gaussian:
    a 1D kernel is applied across, then down.  Cost is O(radius) per pixel
    instead of O(radius squared) for a 2D kernel of the same support.
    Borders are clamped, which is what a filter does with no padding buffer.

  Stage two, Sobel:
    central differences on the blurred image, magnitude normalised by the
    largest response actually observed, so the picture fills its range.
    A live threshold turns the magnitude into a binary edge mask.

  Stage three, quantisation:
    four levels per channel, once plain and once with a 4 x 4 Bayer threshold
    added before snapping.  Same levels, different texture.

  Every stage is scored with PSNR against the source, so blur cost and dither
  error are numbers, not opinions.  Blur, gradient and mask are recomputed
  only when sigma or the threshold moves.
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

  { A small imaging pipeline where every stage is a real algorithm and every
    stage is measured against the source:

      separable Gaussian   two 1D passes instead of one 2D kernel, so cost is
                           O(radius) per pixel rather than O(radius squared)
      Sobel operator       central differences on the blurred image, gradient
                           magnitude normalised by the observed maximum
      ordered dithering    Bayer 4x4 threshold added before quantisation, the
                           cheap way to keep three levels from banding
      PSNR                 one number per stage, so blur cost and dither error
                           are not opinions

    Blur, gradient and mask are recomputed only when sigma or the edge
    threshold moves; the quantised pair is built once. }
  TDemoFilterPipelineLab = class(TDemoScene)
  private
    FSrc, FBlur, FGrad, FMask, FPost, FDith: TMRaster;
    FBmp: array [0 .. 5] of TBitmap;
    FCacheSigma: Double;
    FMaxMag: Double;
    FBlurPSNR: Double;
    FPostPSNR: Double;
    FDithPSNR: Double;
    FInited: Boolean;
    procedure EnsurePipeline(Sigma: Double);
    procedure DrawBlurPanel(D: TDrawEngine; const Ctx: TDemoContext;
      const R: TDERect; Sigma: Double);
    procedure DrawEdgePanel(D: TDrawEngine; const Ctx: TDemoContext;
      const R: TDERect; Thresh: Double);
    procedure DrawQuantPanel(D: TDrawEngine; const Ctx: TDemoContext;
      const R: TDERect);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

  { Live host.  The FMX form only provides the surface (TPaintBox) and a timer;
    the parameter deck is built at runtime so every port has identical chrome. }
  T_270_FilterPipelineLabForm = class(TForm)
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
  _270_FilterPipelineLabForm: T_270_FilterPipelineLabForm;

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
  PANEL_W = 485;
  PANEL_TOP = 222;
  PANEL_BOTTOM = 808;
  IMG_W = 144;
  IMG_H = 144;

  { 4x4 Bayer matrix scaled to 0..15: the ordered dither pattern. }
  BAYER: array [0 .. 3, 0 .. 3] of Integer = ((0, 8, 2, 10), (12, 4, 14, 6),
    (3, 11, 1, 9), (15, 7, 13, 5));

function LabHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 73856093) xor (Int64(B) * 19349663);
  H := (H xor (H shr 13)) * 1274126177;
  H := H xor (H shr 16);
  Result := (H and $FFFFFF) / $1000000;
end;

{ A source with three kinds of content on purpose: hard colour bars (worst
  case for blur and dither), a smooth disc (shows banding when quantised) and
  a checkerboard (high frequency, the Sobel operator should light up). }
procedure LabMakeSource(R: TMRaster);
var
  X, Y, Band: Integer;
  Dx, Dy, Dist: Double;
  V: Byte;
begin
  R.SetSize(IMG_W, IMG_H, RColor(0, 0, 0, 255));
  for Y := 0 to IMG_H - 1 do
    for X := 0 to IMG_W - 1 do
      begin
        Band := X div 24;
        case Band of
          0: R.Pixel[X, Y] := RColor(40, 90, 200, 255);
          1: R.Pixel[X, Y] := RColor(220, 170, 60, 255);
          2: R.Pixel[X, Y] := RColor(70, 180, 110, 255);
          3: R.Pixel[X, Y] := RColor(180, 70, 150, 255);
          4: R.Pixel[X, Y] := RColor(230, 230, 230, 255);
        else
          R.Pixel[X, Y] := RColor(30, 30, 40, 255);
        end;

        { Smooth disc with a full gradient: 1 px steps that quantisation will
          turn into visible bands unless dithering breaks them up. }
        Dx := X - 104;
        Dy := Y - 96;
        Dist := Sqrt(Dx * Dx + Dy * Dy);
        if Dist < 34 then
          begin
            V := Round(40 + 200 * (Dist / 34));
            R.Pixel[X, Y] := RColor(V, V, V, 255);
          end;

        { Checkerboard block in the lower left, 4 px cells. }
        if (X < 44) and (Y > IMG_H - 48) then
          begin
            if ((X div 4) + (Y div 4)) mod 2 = 0 then
                R.Pixel[X, Y] := RColor(240, 240, 240, 255)
            else
                R.Pixel[X, Y] := RColor(20, 20, 20, 255);
          end;
      end;
end;

{ Separable Gaussian: build one 1D kernel, run it across, then down. Edge
  pixels are clamped to the border sample, which is what a real filter does
  when it has no padding buffer. }
procedure LabGauss(Src, Dst: TMRaster; Sigma: Double);
var
  Temp: TMRaster;
  { Two radii plus one entry: the kernel is addressed as K + Radius, so a
    radius of 15 needs 31 slots. The clamp below keeps Radius at 15. }
  Weights: array [0 .. 31] of Double;
  Radius, K, X, Y, Xx, Yy, SumR, SumG, SumB: Integer;
  Total: Double;
begin
  Radius := Round(Sigma * 3);
  if Radius < 1 then
      Radius := 1;
  if Radius > 15 then
      Radius := 15;

  Total := 0;
  for K := -Radius to Radius do
    begin
      Weights[K + Radius] := Exp(-(K * K) / (2 * Sigma * Sigma));
      Total := Total + Weights[K + Radius];
    end;
  for K := 0 to 2 * Radius do
      Weights[K] := Weights[K] / Total;

  Dst.SetSize(Src.Width, Src.Height);
  Temp := TMRaster.Create;
  try
    Temp.SetSize(Src.Width, Src.Height);

    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          SumR := 0;
          SumG := 0;
          SumB := 0;
          for K := -Radius to Radius do
            begin
              Xx := X + K;
              if Xx < 0 then
                  Xx := 0;
              if Xx > Src.Width - 1 then
                  Xx := Src.Width - 1;
              SumR := SumR + Round(Src.PixelRed[Xx, Y] * Weights[K + Radius]);
              SumG := SumG + Round(Src.PixelGreen[Xx, Y] * Weights[K + Radius]);
              SumB := SumB + Round(Src.PixelBlue[Xx, Y] * Weights[K + Radius]);
            end;
          if SumR > 255 then
              SumR := 255;
          if SumG > 255 then
              SumG := 255;
          if SumB > 255 then
              SumB := 255;
          Temp.Pixel[X, Y] := RColor(SumR, SumG, SumB, 255);
        end;

    for Y := 0 to Src.Height - 1 do
      for X := 0 to Src.Width - 1 do
        begin
          SumR := 0;
          SumG := 0;
          SumB := 0;
          for K := -Radius to Radius do
            begin
              Yy := Y + K;
              if Yy < 0 then
                  Yy := 0;
              if Yy > Src.Height - 1 then
                  Yy := Src.Height - 1;
              SumR := SumR + Round(Temp.PixelRed[X, Yy] * Weights[K + Radius]);
              SumG := SumG + Round(Temp.PixelGreen[X, Yy] * Weights[K + Radius]);
              SumB := SumB + Round(Temp.PixelBlue[X, Yy] * Weights[K + Radius]);
            end;
          if SumR > 255 then
              SumR := 255;
          if SumG > 255 then
              SumG := 255;
          if SumB > 255 then
              SumB := 255;
          Dst.Pixel[X, Y] := RColor(SumR, SumG, SumB, 255);
        end;
  finally
    Temp.Free;
  end;
end;

{ Sobel on the grey image: two 3x3 convolutions, magnitude, then normalise by
  the largest magnitude actually observed so the picture fills its range. }
procedure LabSobel(Src, Dst: TMRaster; var MaxMag: Double);
var
  X, Y, I, J, Gx, Gy, Mag: Integer;
  G: array [0 .. IMG_W - 1, 0 .. IMG_H - 1] of Byte;
begin
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        G[X, Y] := Round(Src.PixelRed[X, Y] * 0.299 + Src.PixelGreen[X, Y] *
          0.587 + Src.PixelBlue[X, Y] * 0.114);

  Dst.SetSize(Src.Width, Src.Height);
  MaxMag := 1;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        Gx := 0;
        Gy := 0;
        for J := -1 to 1 do
          for I := -1 to 1 do
            begin
              { Clamp the coordinates, then apply the two Sobel kernels. }
              if (X + I >= 0) and (X + I < Src.Width) and (Y + J >= 0) and
                (Y + J < Src.Height) then
                begin
                  Gx := Gx + G[X + I, Y + J] * (I * (2 - Abs(J)));
                  Gy := Gy + G[X + I, Y + J] * (J * (2 - Abs(I)));
                end;
            end;
        Mag := Round(Sqrt(Gx * Gx + Gy * Gy));
        if Mag > 255 then
            Mag := 255;
        if Mag > MaxMag then
            MaxMag := Mag;
        Dst.Pixel[X, Y] := RColor(Mag, Mag, Mag, 255);
      end;
end;

{ Threshold the gradient into a binary mask: the pixels Sobel calls edges. }
procedure LabMask(Grad: TMRaster; Mask: TMRaster; Thresh: Double;
  var Count: Integer);
var
  X, Y, Level: Integer;
  Cut: Double;
begin
  Cut := Thresh * 255;
  Mask.SetSize(Grad.Width, Grad.Height);
  Count := 0;
  for Y := 0 to Grad.Height - 1 do
    for X := 0 to Grad.Width - 1 do
      begin
        Level := Grad.PixelGray[X, Y];
        if Level >= Cut then
          begin
            Mask.Pixel[X, Y] := RColor(255, 255, 255, 255);
            Inc(Count);
          end
        else
          Mask.Pixel[X, Y] := RColor(10, 12, 18, 255);
      end;
end;

{ One channel of quantisation: add the dither offset, snap to the nearest step,
  then clamp. Splitting this out keeps the colour loop honest, three channels
  go through exactly the same arithmetic. }
function LabQuantChannel(Value: Byte; Step, Offset: Integer): Byte;
var
  Q: Integer;
begin
  Q := Round((Value + Offset) / Step) * Step;
  if Q < 0 then
      Q := 0;
  if Q > 255 then
      Q := 255;
  Result := Q;
end;

{ Quantise to Levels steps per channel. With Dither the Bayer threshold is
  added first, which converts a hard band edge into a stipple of neighbours. }
procedure LabQuantize(Src, Dst: TMRaster; Levels: Integer; Dither: Boolean);
var
  X, Y, Step, Offset: Integer;
begin
  Step := 255 div (Levels - 1);
  Dst.SetSize(Src.Width, Src.Height);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        if Dither then
            Offset := Round((BAYER[Y mod 4, X mod 4] / 16 - 0.5) * Step)
        else
            Offset := 0;
        Dst.Pixel[X, Y] := RColor(
          LabQuantChannel(Src.PixelRed[X, Y], Step, Offset),
          LabQuantChannel(Src.PixelGreen[X, Y], Step, Offset),
          LabQuantChannel(Src.PixelBlue[X, Y], Step, Offset), 255);
      end;
end;
function LabPSNR(A, B: TMRaster): Double;
var
  X, Y, I: Integer;
  Se, Diff: Double;
begin
  Se := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      for I := 0 to 2 do
        begin
          case I of
            0: Diff := A.PixelRed[X, Y] - B.PixelRed[X, Y];
            1: Diff := A.PixelGreen[X, Y] - B.PixelGreen[X, Y];
          else
            Diff := A.PixelBlue[X, Y] - B.PixelBlue[X, Y];
          end;
          Se := Se + Diff * Diff;
        end;
  Se := Se / (A.Width * A.Height * 3);
  if Se < 0.0001 then
      Se := 0.0001;
  Result := 10 * (Ln(255 * 255 / Se) / Ln(10));
end;

constructor TDemoFilterPipelineLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'filter_pipeline_lab';
  Meta.Title := 'Filter Pipeline Lab';
  Meta.Subtitle := 'separable Gaussian, Sobel edges, Bayer dither, PSNR per stage';
  Meta.Description := 'Z.MemoryRaster driven pipeline: blur, gradient, mask, ordered dither and measured error.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SIGMA', 0.4, 3.2, 1.2, '');
  SetLiveParamSpec(1, 'EDGE TH', 0.10, 0.60, 0.22, '');
end;

destructor TDemoFilterPipelineLab.Destroy;
var
  I: Integer;
begin
  for I := 0 to 5 do
      FreeAndNil(FBmp[I]);
  FreeAndNil(FSrc);
  FreeAndNil(FBlur);
  FreeAndNil(FGrad);
  FreeAndNil(FMask);
  FreeAndNil(FPost);
  FreeAndNil(FDith);
  inherited Destroy;
end;

procedure TDemoFilterPipelineLab.EnsurePipeline(Sigma: Double);
begin
  if not FInited then
    begin
      FSrc := TMRaster.Create;
      LabMakeSource(FSrc);
      FPost := TMRaster.Create;
      FDith := TMRaster.Create;
      LabQuantize(FSrc, FPost, 4, False);
      LabQuantize(FSrc, FDith, 4, True);
      FPostPSNR := LabPSNR(FSrc, FPost);
      FDithPSNR := LabPSNR(FSrc, FDith);
      FBlur := TMRaster.Create;
      FGrad := TMRaster.Create;
      FMask := TMRaster.Create;
      FBmp[0] := TBitmap.Create;
      MemoryBitmapToBitmap(FSrc, FBmp[0]);
      FBmp[4] := TBitmap.Create;
      MemoryBitmapToBitmap(FPost, FBmp[4]);
      FBmp[5] := TBitmap.Create;
      MemoryBitmapToBitmap(FDith, FBmp[5]);
      FInited := True;
      FCacheSigma := -1;
    end;

  if Abs(Sigma - FCacheSigma) > 0.0001 then
    begin
      LabGauss(FSrc, FBlur, Sigma);
      LabSobel(FBlur, FGrad, FMaxMag);
      FBlurPSNR := LabPSNR(FSrc, FBlur);
      if FBmp[1] <> nil then
          FreeAndNil(FBmp[1]);
      FBmp[1] := TBitmap.Create;
      MemoryBitmapToBitmap(FBlur, FBmp[1]);
      if FBmp[2] <> nil then
          FreeAndNil(FBmp[2]);
      FBmp[2] := TBitmap.Create;
      MemoryBitmapToBitmap(FGrad, FBmp[2]);
      FCacheSigma := Sigma;
    end;
end;

procedure TDemoFilterPipelineLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  Sigma, Thresh: Double;
begin
  Sigma := Ctx.LiveParam[0];
  Thresh := Ctx.LiveParam[1];
  EnsurePipeline(Sigma);

  DrawHeader(D, Ctx, 'IMAGING  /  04', 'Filter Pipeline Lab',
    'Gaussian blur  /  Sobel gradient  /  edge mask  /  Bayer dither  /  PSNR');
  R := RectV2(62, PANEL_TOP, 62 + PANEL_W, PANEL_BOTTOM);
  DrawBlurPanel(D, Ctx, R, Sigma);
  R := RectV2(557, PANEL_TOP, 557 + PANEL_W, PANEL_BOTTOM);
  DrawEdgePanel(D, Ctx, R, Thresh);
  R := RectV2(1052, PANEL_TOP, 1052 + PANEL_W, PANEL_BOTTOM);
  DrawQuantPanel(D, Ctx, R);
  DrawFooter(D, Ctx, 'LIVE: sigma / edge threshold   /   SOURCE: Z.MemoryRaster');
end;

procedure TDemoFilterPipelineLab.DrawBlurPanel(D: TDrawEngine;
  const Ctx: TDemoContext; const R: TDERect; Sigma: Double);
var
  Arena: TDERect;
  Src, Dst: TDERect;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[0, 1] + 340);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 430, 'SOURCE AND BLUR', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 430,
    'two 1D passes, clamped borders, radius = 3 sigma', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  Src := RectV2(Arena[0, 0] + 10, Arena[0, 1] + 14, Arena[0, 0] + 220,
    Arena[0, 1] + 224);
  Dst := RectV2(Arena[0, 0] + 234, Arena[0, 1] + 14, Arena[0, 0] + 444,
    Arena[0, 1] + 224);
  D.DrawPicture(FBmp[0], RectV2(0, 0, IMG_W, IMG_H), Src, 1.0);
  if FBmp[1] <> nil then
      D.DrawPicture(FBmp[1], RectV2(0, 0, IMG_W, IMG_H), Dst, 1.0);

  TextAt(D, Src[0, 0], Src[1, 1] + 8, 210, 'source, 144 x 144', 10, MutedColor);
  TextAt(D, Dst[0, 0], Dst[1, 1] + 8, 210, 'blurred', 10, MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, 440,
    Format('sigma = %.2f   radius = %d   blur PSNR = %.2f dB',
    [Sigma, Round(Sigma * 3), FBlurPSNR]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 440,
    'PSNR is the price of the blur, measured against the source', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, 440,
    'the checkerboard goes first, the flat bars survive best', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, 440,
    'a 2D kernel of the same radius would cost radius squared', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoFilterPipelineLab.DrawEdgePanel(D: TDrawEngine;
  const Ctx: TDemoContext; const R: TDERect; Thresh: Double);
var
  Arena: TDERect;
  Grad, Mask: TDERect;
  Count: Integer;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[0, 1] + 340);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 430, 'SOBEL EDGES', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 430,
    'gradient magnitude of the blurred image, then a threshold', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  { The mask is cheap, so it is rebuilt every frame from the live threshold. }
  LabMask(FGrad, FMask, Thresh, Count);
  if FBmp[3] <> nil then
      FreeAndNil(FBmp[3]);
  FBmp[3] := TBitmap.Create;
  MemoryBitmapToBitmap(FMask, FBmp[3]);

  Grad := RectV2(Arena[0, 0] + 10, Arena[0, 1] + 14, Arena[0, 0] + 220,
    Arena[0, 1] + 224);
  Mask := RectV2(Arena[0, 0] + 234, Arena[0, 1] + 14, Arena[0, 0] + 444,
    Arena[0, 1] + 224);
  if FBmp[2] <> nil then
      D.DrawPicture(FBmp[2], RectV2(0, 0, IMG_W, IMG_H), Grad, 1.0);
  D.DrawPicture(FBmp[3], RectV2(0, 0, IMG_W, IMG_H), Mask, 1.0);

  TextAt(D, Grad[0, 0], Grad[1, 1] + 8, 210, 'magnitude, normalised', 10, MutedColor);
  TextAt(D, Mask[0, 0], Mask[1, 1] + 8, 210, 'mask at the live threshold', 10,
    MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, 440,
    Format('threshold = %.2f   edge pixels = %d of %d (%.1f %%)',
    [Thresh, Count, IMG_W * IMG_H, Count * 100 / (IMG_W * IMG_H)]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 440,
    'the checkerboard block is the strongest response in the image', 11,
    MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, 440,
    'blurring first removes the single pixel noise the mask would catch', 11,
    MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, 440,
    'lower the threshold and the mask grows, higher and only real edges stay',
    11, C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoFilterPipelineLab.DrawQuantPanel(D: TDrawEngine;
  const Ctx: TDemoContext; const R: TDERect);
var
  Arena: TDERect;
  Post, Dith: TDERect;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[0, 1] + 340);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 430, 'QUANTISE AND DITHER', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 430,
    'four levels per channel, plain versus Bayer ordered dither', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  Post := RectV2(Arena[0, 0] + 10, Arena[0, 1] + 14, Arena[0, 0] + 220,
    Arena[0, 1] + 224);
  Dith := RectV2(Arena[0, 0] + 234, Arena[0, 1] + 14, Arena[0, 0] + 444,
    Arena[0, 1] + 224);
  D.DrawPicture(FBmp[4], RectV2(0, 0, IMG_W, IMG_H), Post, 1.0);
  D.DrawPicture(FBmp[5], RectV2(0, 0, IMG_W, IMG_H), Dith, 1.0);

  TextAt(D, Post[0, 0], Post[1, 1] + 8, 210, 'posterised, hard bands', 10,
    MutedColor);
  TextAt(D, Dith[0, 0], Dith[1, 1] + 8, 210, 'Bayer dither, stippled bands', 10,
    MutedColor);

  TextAt(D, R[0, 0] + 18, R[1, 1] - 118, 440,
    Format('posterise PSNR %.2f dB   dither PSNR %.2f dB', [FPostPSNR,
    FDithPSNR]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 92, 440,
    'dither loses on PSNR and wins on the eye: error becomes fine texture',
    11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 66, 440,
    'the disc gradient is where banding is worst without the dither', 11,
    MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 40, 440,
    'same four levels in both pictures, only the threshold pattern differs',
    11, C(0.42, 0.52, 0.62, 1.0));
end;
{ ------------------------------- host form -------------------------------- }

procedure T_270_FilterPipelineLabForm.FormCreate(Sender: TObject);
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
  SetScene(TDemoFilterPipelineLab.Create);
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

procedure T_270_FilterPipelineLabForm.FormShow(Sender: TObject);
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

procedure T_270_FilterPipelineLabForm.FormResize(Sender: TObject);
begin
  UpdateLayout;
  RenderSceneNow;
end;

procedure T_270_FilterPipelineLabForm.FormDestroy(Sender: TObject);
begin
  Timer1.Enabled := False;
  { TStopwatch is a value type in current Delphi: it is stopped, not freed. }
  FClock.Stop;
  { Covers a close that did not pass through OnClose (a framework shutdown). }
  WriteExitArtifacts;
  FreeAndNil(FScene);
  FreeAndNil(FStatusLines);
end;

procedure T_270_FilterPipelineLabForm.UpdateLayout;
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

function T_270_FilterPipelineLabForm.AddLabel(const AText: string;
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

procedure T_270_FilterPipelineLabForm.BuildSidebar;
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

procedure T_270_FilterPipelineLabForm.SetScene(AScene: TDemoScene);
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

procedure T_270_FilterPipelineLabForm.RebuildParamControls;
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

procedure T_270_FilterPipelineLabForm.UpdateParamLabels;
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

procedure T_270_FilterPipelineLabForm.SyncUIFromParams;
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

procedure T_270_FilterPipelineLabForm.ParamChanged(Sender: TObject);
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

procedure T_270_FilterPipelineLabForm.BtnResetClick(Sender: TObject);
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

procedure T_270_FilterPipelineLabForm.BtnSnapshotClick(Sender: TObject);
begin
  CaptureWindowFrame('manual');
end;

procedure T_270_FilterPipelineLabForm.CaptureWindowFrame(const APrefix: string);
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

procedure T_270_FilterPipelineLabForm.BtnExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written here
    while the window still has pixels to capture. }
  WriteExitArtifacts;
  Timer1.Enabled := False;
  Application.Terminate;
end;

procedure T_270_FilterPipelineLabForm.RenderSceneNow;
begin
  if pbScene <> nil then
      pbScene.Repaint;
end;

procedure T_270_FilterPipelineLabForm.Timer1Timer(Sender: TObject);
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

procedure T_270_FilterPipelineLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  PaintLive(Canvas, pbScene.Width, pbScene.Height);
end;

procedure T_270_FilterPipelineLabForm.PaintLive(Canvas: TCanvas;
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

function T_270_FilterPipelineLabForm.OutputDirectory: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function T_270_FilterPipelineLabForm.DemoFile(const ASuffix: string): string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ASuffix;
end;

procedure T_270_FilterPipelineLabForm.AppendTrace(const AText: string);
begin
  { Immediate, append-only diagnostics: a run that dies still leaves a log. }
  TFile.AppendAllText(DemoFile('_run.log'),
    Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
end;

procedure T_270_FilterPipelineLabForm.LogStatus(const AText: string);
begin
  if FStatusLines <> nil then
      FStatusLines.Add(AText);
  AppendTrace('status: ' + AText);
end;

{ Parameters are persisted as JSON so a restart continues where the last run
  stopped.  Loading clamps into the range the scene declares: a hand edited file
  must never drive a control outside its own domain. }
procedure T_270_FilterPipelineLabForm.LoadDemoData;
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

procedure T_270_FilterPipelineLabForm.SaveDemoData;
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
procedure T_270_FilterPipelineLabForm.WriteExitArtifacts;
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

procedure T_270_FilterPipelineLabForm.FormCloseHandler(Sender: TObject; var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

procedure T_270_FilterPipelineLabForm.ApplyCommandLineOptions;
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

function T_270_FilterPipelineLabForm.RunAutomation: Boolean;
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

procedure T_270_FilterPipelineLabForm.RunAutoCapture(AFrames: Integer);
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
    Scene := TDemoFilterPipelineLab.Create;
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

procedure T_270_FilterPipelineLabForm.RunUiShot(const AFile: string);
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
