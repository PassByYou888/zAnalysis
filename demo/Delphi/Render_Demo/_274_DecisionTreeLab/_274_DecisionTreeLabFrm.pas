unit _274_DecisionTreeLabFrm;

{
  DECISION TREE LAB  (demo 274)
  =============================

  WHAT THIS DEMO DOES
  -------------------
  Grows one CART classification tree over 120 training points in the unit
  square and shows three things at once: where the tree cuts the plane, what
  each leaf contains, and the exact threshold path that decides one probe
  point.

  From Z.Learn.DecisionTree:

    DefaultDecisionTreeConfig   depth 4, min leaf 30, min gain 0.005
    Fit                         Gini gain splits on two numeric features
    Predict                     class, posteriors and the visited node path
    Explain                     the same path written as threshold tests
    Nodes / LeafCount / TreeDepth / FeatureImportance
                                the model itself, not a redrawn summary

  DATA
  ----
  Three overlapping blobs, 50 points each, placed by an integer hash:
  ALPHA at (0.28, 0.28), BETA at (0.72, 0.30), GAMMA at (0.50, 0.76).
  Forty points per class are training data, ten are held out. Every ninth
  point is pushed twice as far from its centre, so some leaves really do mix
  classes; a perfect partition would teach nothing about regularisation.

  PANELS
  ------
  DECISION REGIONS AND SAMPLES
    Shading is a real 440 x 440 prediction grid: every pixel is one
    PredictClass call, rendered into a raster and drawn as a single bitmap.
    Bright rims mark cells where neighbouring pixels disagree. Dots are
    training points, the white cross is the probe.

  LEAF MIX
    The eight largest leaves as stacked bars of class counts, with the
    majority share at the right. Below them, FeatureImportance as two bars:
    impurity reduction accumulated per feature.

  WHY THIS POINT
    The probe at (0.56, 0.58) sits between BETA and GAMMA. The three bars are
    the leaf posteriors, the text below is Explain() verbatim: one threshold
    test per line, in the order the tree applied them.

  READINGS
  ---------
    train accuracy      fraction of the 120 training points classified right
    held-out accuracy   same measure on 30 unseen points
    nodes / leaves      size of the grown tree
    depth               actual depth reached, not the cap
    feature importance  normalised impurity reduction per feature

  TRY THIS
  ---------
    * Depth 1 draws three straight half-planes; raise it one step at a time
      and watch the boundary bend around the blobs.
    * Min leaf 4 lets the tree carve tiny cells around the outliers; min leaf
      30 forces those points into larger, mixed leaves and the leaf-mix bars
      show the cost.
    * Watch the held-out accuracy when the tree gets deep: it usually stops
      improving before the training accuracy does.

  SOURCE
  ------
  Z.Learn.DecisionTree: TDecisionTree, DefaultDecisionTreeConfig,
  Predict, Explain, Nodes, FeatureImportance.
}

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  System.Math, System.Math.Vectors, System.IOUtils, System.Diagnostics, Z.Learn.DecisionTree,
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

  { A classification tree that shows its own reasoning.

      Fit            CART growth with Gini gain, depth and minimum-leaf limits
      Predict        per-point class, posteriors and the visited node path
      Explain        the same path rendered as threshold tests in words
      Nodes          every split and leaf, so the picture is the model, not a
                     re-drawn summary
      FeatureImportance  impurity reduction accumulated per feature

    Regions are a real 440x440 prediction grid rendered into a raster and
    blitted as one bitmap: no per-pixel drawing at frame time. }
  TDemoTreeLab = class(TDemoScene)
  private
    FTree: TDecisionTree;
    FBmp: TBitmap;
    FTrainX: TDoubleMatrix;
    FTrainY: TIntArray;
    FTestX: TDoubleMatrix;
    FTestY: TIntArray;
    FAccTrain, FAccTest: Double;
    FProbeX, FProbeY: Double;
    FProbeProbs: TDoubleArray;
    FProbePath: TIntArray;
    FProbeClass: Integer;
    FExplain: string;
    FLeafIdx: array of Integer;
    FLeafCount: array of Integer;
    FCacheDepth, FCacheLeaf: Integer;
    FInited: Boolean;
    procedure EnsureModel(Depth, MinLeaf: Integer);
    procedure BuildData;
    procedure DrawRegionPanel(D: TDrawEngine; const Ctx: TDemoContext;
      const R: TDERect);
    procedure DrawLeafPanel(D: TDrawEngine; const Ctx: TDemoContext;
      const R: TDERect);
    procedure DrawExplainPanel(D: TDrawEngine; const Ctx: TDemoContext;
      const R: TDERect);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

  { Live host.  The FMX form only provides the surface (TPaintBox) and a timer;
    the parameter deck is built at runtime so every port has identical chrome. }
  T_274_DecisionTreeLabForm = class(TForm)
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
  _274_DecisionTreeLabForm: T_274_DecisionTreeLabForm;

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
  TREE_CLASSES = 3;
  TREE_PER_CLASS = 50;
  GRID_SIDE = 440;

function TreeHash(A, B: Integer): Double;
var
  H: Int64;
begin
  H := (Int64(A) * 2654435761) xor (Int64(B) * 40503);
  H := (H xor (H shr 15)) * 2246822519;
  H := H xor (H shr 13);
  Result := (H and $FFFFFF) / $1000000;
end;

function TreeClassColor(AClass: Integer; AAlpha: Single): TDEColor;
begin
  case AClass of
    0: Result := C(0.96, 0.62, 0.30, AAlpha);
    1: Result := C(0.30, 0.72, 0.92, AAlpha);
  else
    Result := C(0.38, 0.84, 0.52, AAlpha);
  end;
end;

function TreeClassName(AIndex: Integer): string;
begin
  case AIndex of
    0: Result := 'ALPHA';
    1: Result := 'BETA';
  else
    Result := 'GAMMA';
  end;
end;

function TreeClassColorBytes(AClass: Integer; out R, G, B: Byte): Boolean;
begin
  Result := True;
  case AClass of
    0: begin R := 245; G := 158; B := 76; end;
    1: begin R := 76; G := 184; B := 235; end;
    2: begin R := 97; G := 214; B := 133; end;
  else
    Result := False;
    R := 128;
    G := 128;
    B := 128;
  end;
end;

{ Layout: three overlapping blobs in the unit square, 50 points per class.
  40 of each class are training data, 10 are held out. Six points per class
  are pushed twice as far from their centre, so the leaves really have to
  mix classes instead of returning a perfect partition. }
procedure TDemoTreeLab.BuildData;
const
  CX: array [0 .. 2] of Double = (0.28, 0.72, 0.50);
  CY: array [0 .. 2] of Double = (0.28, 0.30, 0.76);
var
  Cls, I, TrainN, TestN: Integer;
  Ang, Rad, R1: Double;
  Px, Py: Double;
begin
  SetLength(FTrainX, TREE_CLASSES * 40);
  SetLength(FTrainY, TREE_CLASSES * 40);
  SetLength(FTestX, TREE_CLASSES * 10);
  SetLength(FTestY, TREE_CLASSES * 10);
  TrainN := 0;
  TestN := 0;
  for Cls := 0 to TREE_CLASSES - 1 do
    for I := 0 to TREE_PER_CLASS - 1 do
      begin
        Ang := 2 * Pi * TreeHash(I, 101 + Cls);
        R1 := 0.055 + 0.115 * Sqrt(TreeHash(I, 211 + Cls));
        if I mod 9 = 3 then
            R1 := R1 * 2.1;
        Px := Min(0.985, Max(0.015, CX[Cls] + Cos(Ang) * R1));
        Py := Min(0.985, Max(0.015, CY[Cls] + Sin(Ang) * R1 * 0.92));
        if I < 40 then
          begin
            SetLength(FTrainX[TrainN], 2);
            FTrainX[TrainN][0] := Px;
            FTrainX[TrainN][1] := Py;
            FTrainY[TrainN] := Cls;
            Inc(TrainN);
          end
        else
          begin
            SetLength(FTestX[TestN], 2);
            FTestX[TestN][0] := Px;
            FTestX[TestN][1] := Py;
            FTestY[TestN] := Cls;
            Inc(TestN);
          end;
      end;
  SetLength(FTrainX, TrainN);
  SetLength(FTrainY, TrainN);
  SetLength(FTestX, TestN);
  SetLength(FTestY, TestN);
end;

procedure TDemoTreeLab.EnsureModel(Depth, MinLeaf: Integer);
var
  Cfg: TDecisionTreeConfig;
  Names: array [0 .. 1] of string;
  I, X, Y, Cls, Pred, Hits, Px, Py: Integer;
  R, G, B: Byte;
  CR, CG, CB: Byte;
  W, Delta: Integer;
  Ras: TMRaster;
  OldBmp: TBitmap;
  Row: TDoubleArray;
  Grid: array of Integer;
  N: TDecisionTreeNode;
  NodesArr: TDecisionNodeArray;
  TmpI, TmpC: Integer;
begin
  if FInited and (Depth = FCacheDepth) and (MinLeaf = FCacheLeaf) then
      Exit;

  if Length(FTrainX) = 0 then
      BuildData;

  Names[0] := 'x1';
  Names[1] := 'x2';
  Cfg := DefaultDecisionTreeConfig;
  Cfg.MaxDepth := Depth;
  Cfg.MinSamplesLeaf := MinLeaf;
  Cfg.MinGain := 0.004;

  FreeAndNil(FTree);
  FTree := TDecisionTree.Create(Cfg, Names, TREE_CLASSES);

  { The unit declares its own TDoubleMatrix / TIntArray types, so the training
    arrays below are built with those names on purpose; a TLMatrix from
    Z.Learn is a different nominal type and would not be accepted here. }
  FTree.Fit(FTrainX, FTrainY);

  Hits := 0;
  for I := 0 to High(FTrainX) do
    if FTree.PredictClass(FTrainX[I]) = FTrainY[I] then
        Inc(Hits);
  FAccTrain := Hits / Max(1, Length(FTrainX));

  Hits := 0;
  for I := 0 to High(FTestX) do
    if FTree.PredictClass(FTestX[I]) = FTestY[I] then
        Inc(Hits);
  FAccTest := Hits / Max(1, Length(FTestX));

  { Region raster: every pixel is one PredictClass call, so the shading is the
    model's own partition of the plane, including the cells that mix classes. }
  SetLength(Grid, GRID_SIDE * GRID_SIDE);
  for Py := 0 to GRID_SIDE - 1 do
    for Px := 0 to GRID_SIDE - 1 do
      begin
        Row := nil;
        SetLength(Row, 2);
        Row[0] := (Px + 0.5) / GRID_SIDE;
        Row[1] := 1.0 - (Py + 0.5) / GRID_SIDE;
        Grid[Py * GRID_SIDE + Px] := FTree.PredictClass(Row);
      end;

  Ras := TMRaster.Create;
  try
    Ras.SetSize(GRID_SIDE, GRID_SIDE, RColor(9, 13, 19, 255));
    for Py := 0 to GRID_SIDE - 1 do
      for Px := 0 to GRID_SIDE - 1 do
        begin
          Cls := Grid[Py * GRID_SIDE + Px];
          TreeClassColorBytes(Cls, CR, CG, CB);
          R := Byte(Round(9 * 0.72 + CR * 0.28));
          G := Byte(Round(13 * 0.72 + CG * 0.28));
          B := Byte(Round(19 * 0.72 + CB * 0.28));
          Delta := 0;
          if Px > 0 then
            if Grid[Py * GRID_SIDE + Px - 1] <> Cls then
                Delta := 1;
          if Px < GRID_SIDE - 1 then
            if Grid[Py * GRID_SIDE + Px + 1] <> Cls then
                Delta := 1;
          if Py > 0 then
            if Grid[(Py - 1) * GRID_SIDE + Px] <> Cls then
                Delta := 1;
          if Py < GRID_SIDE - 1 then
            if Grid[(Py + 1) * GRID_SIDE + Px] <> Cls then
                Delta := 1;
          if Delta = 1 then
            begin
              R := Byte(Min(255, CR * 2 div 3 + 80));
              G := Byte(Min(255, CG * 2 div 3 + 80));
              B := Byte(Min(255, CB * 2 div 3 + 80));
            end;
          Ras.Pixel[Px, Py] := RColor(R, G, B, 255);
        end;

    OldBmp := FBmp;
    FBmp := TBitmap.Create;
    FBmp.SetSize(GRID_SIDE, GRID_SIDE);
    MemoryBitmapToBitmap(Ras, FBmp);
    OldBmp.Free;
  finally
    Ras.Free;
  end;

  { Leaves, largest first, for the mix panel. }
  SetLength(FLeafIdx, 0);
  SetLength(FLeafCount, 0);
  NodesArr := FTree.Nodes;
  for I := 0 to High(NodesArr) do
    begin
      N := NodesArr[I];
      if N.Feature < 0 then
        begin
          SetLength(FLeafIdx, Length(FLeafIdx) + 1);
          FLeafIdx[High(FLeafIdx)] := I;
          SetLength(FLeafCount, Length(FLeafCount) + 1);
          FLeafCount[High(FLeafCount)] := N.SampleCount;
        end;
    end;
  for I := 0 to High(FLeafIdx) - 1 do
    for Y := I + 1 to High(FLeafIdx) do
      if FLeafCount[Y] > FLeafCount[I] then
        begin
          TmpI := FLeafIdx[I];
          FLeafIdx[I] := FLeafIdx[Y];
          FLeafIdx[Y] := TmpI;
          TmpC := FLeafCount[I];
          FLeafCount[I] := FLeafCount[Y];
          FLeafCount[Y] := TmpC;
        end;

  { The probe sits in the overlap between class 1 and class 2, so its path is
    interesting even when the tree is shallow. }
  FProbeX := 0.46;
  FProbeY := 0.42;
  SetLength(Row, 2);
  Row[0] := FProbeX;
  Row[1] := FProbeY;
  FProbeClass := FTree.Predict(Row, FProbeProbs, FProbePath);
  FExplain := FTree.Explain(Row, ['ALPHA', 'BETA', 'GAMMA']);

  W := FTree.FeatureCount;
  if W < 1 then
      W := 1;

  FCacheDepth := Depth;
  FCacheLeaf := MinLeaf;
  FInited := True;
end;

constructor TDemoTreeLab.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := 'decision_tree_lab';
  Meta.Title := 'Decision Tree Lab';
  Meta.Subtitle := 'a CART tree that can explain every split it makes';
  Meta.Description := 'Z.Learn.DecisionTree: Fit, Predict with posteriors and path, Explain, Nodes, FeatureImportance.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'MAX DEPTH', 1.0, 8.0, 4.0, '');
  SetLiveParamSpec(1, 'MIN LEAF', 4.0, 40.0, 12.0, '');
end;

procedure TDemoTreeLab.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  R: TDERect;
  Depth, MinLeaf: Integer;
begin
  Depth := Round(Ctx.LiveParam[0]);
  MinLeaf := Round(Ctx.LiveParam[1]);
  EnsureModel(Depth, MinLeaf);

  DrawHeader(D, Ctx, 'LEARNING  /  07', 'Decision Tree Lab',
    'Gini gain splits  /  depth and leaf limits  /  threshold path explanation');
  R := RectV2(62, PANEL_TOP, 62 + PANEL_W, PANEL_BOTTOM);
  DrawRegionPanel(D, Ctx, R);
  R := RectV2(557, PANEL_TOP, 557 + PANEL_W, PANEL_BOTTOM);
  DrawLeafPanel(D, Ctx, R);
  R := RectV2(1052, PANEL_TOP, 1052 + PANEL_W, PANEL_BOTTOM);
  DrawExplainPanel(D, Ctx, R);
  DrawFooter(D, Ctx, 'LIVE: max depth / min samples per leaf   /   SOURCE: Z.Learn.DecisionTree');
end;

procedure TDemoTreeLab.DrawRegionPanel(D: TDrawEngine; const Ctx: TDemoContext;
  const R: TDERect);
var
  Arena: TDERect;
  PicSrc, PicDst: TDERect;
  I: Integer;
  P: TDEVec;
  M, X0, Y0: Single;
  Line: string;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 112);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 430, 'DECISION REGIONS AND SAMPLES', 16,
    InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 430,
    'shading is a 440 x 440 prediction grid, dots are the training points', 11,
    MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  M := Min(Arena[1, 0] - Arena[0, 0] - 40, Arena[1, 1] - Arena[0, 1] - 40);
  X0 := (Arena[0, 0] + Arena[1, 0]) * 0.5 - M * 0.5;
  Y0 := (Arena[0, 1] + Arena[1, 1]) * 0.5 - M * 0.5;

  PicSrc := RectV2(0, 0, GRID_SIDE, GRID_SIDE);
  PicDst := RectV2(X0, Y0, X0 + M, Y0 + M);
  if FBmp <> nil then
      D.DrawPicture(FBmp, PicSrc, PicDst, 1.0);
  D.DrawBox(PicDst, C(0.28, 0.40, 0.54, 0.9), 1);

  for I := 0 to High(FTrainX) do
    begin
      P := Vec2(X0 + FTrainX[I][0] * M, Y0 + (1.0 - FTrainX[I][1]) * M);
      D.FillEllipse(P, 2.6, TreeClassColor(FTrainY[I], 0.95));
    end;

  P := Vec2(X0 + FProbeX * M, Y0 + (1.0 - FProbeY) * M);
  D.DrawEllipse(P, 7, C(1.0, 1.0, 1.0, 0.9), 2);
  D.DrawLine(Vec2(P[0] - 11, P[1]), Vec2(P[0] - 4, P[1]), C(1.0, 1.0, 1.0, 0.9), 1);
  D.DrawLine(Vec2(P[0] + 4, P[1]), Vec2(P[0] + 11, P[1]), C(1.0, 1.0, 1.0, 0.9), 1);
  D.DrawLine(Vec2(P[0], P[1] - 11), Vec2(P[0], P[1] - 4), C(1.0, 1.0, 1.0, 0.9), 1);
  D.DrawLine(Vec2(P[0], P[1] + 4), Vec2(P[0], P[1] + 11), C(1.0, 1.0, 1.0, 0.9), 1);

  Line := Format('train %.1f %%   held out %.1f %%   %d points   %d leaves', [FAccTrain * 100,
    FAccTest * 100, Length(FTrainX) + Length(FTestX), FTree.LeafCount]);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 84, 440, Line, 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, 440,
    'white cross is the probe point explained in the third panel', 11, MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, 440,
    'bright rims mark cells where the neighbours disagree', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTreeLab.DrawLeafPanel(D: TDrawEngine; const Ctx: TDemoContext;
  const R: TDERect);
var
  Arena: TDERect;
  I, J, Cls, Total, SegW: Integer;
  N: TDecisionTreeNode;
  NodesArr: TDecisionNodeArray;
  X, Y, BarW, Acc: Single;
  MaxLeaf: Integer;
  Imp: TDoubleArray;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 112);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 430, 'LEAF MIX', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 430,
    'eight largest leaves, stacked by class count', 11, MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  MaxLeaf := 1;
  for I := 0 to High(FLeafCount) do
    if FLeafCount[I] > MaxLeaf then
        MaxLeaf := FLeafCount[I];

  NodesArr := FTree.Nodes;
  for I := 0 to Min(7, High(FLeafIdx)) do
    begin
      N := NodesArr[FLeafIdx[I]];
      Total := N.SampleCount;
      Y := Arena[0, 1] + 18 + I * 34;
      X := Arena[0, 0] + 22;
      BarW := 250 * (Total / MaxLeaf);
      SegW := 0;
      for Cls := 0 to TREE_CLASSES - 1 do
        begin
          if Total > 0 then
            begin
              SegW := Round(BarW * N.Counts[Cls] / Total);
              if SegW > 0 then
                  D.FillBox(RectV2(X, Y, X + SegW, Y + 20),
                    TreeClassColor(Cls, 0.80));
              X := X + SegW;
            end;
        end;
      TextAt(D, Arena[0, 0] + 284, Y + 3, 70, 'n=' + IntToStr(Total), 11,
        InkColor);
      Acc := 0;
      for Cls := 0 to TREE_CLASSES - 1 do
        if (Total > 0) and (N.Counts[Cls] / Total > Acc) then
            Acc := N.Counts[Cls] / Total;
      TextAt(D, Arena[0, 0] + 352, Y + 3, 70, Format('%.0f%%', [Acc * 100]), 10,
        MutedColor);
    end;

  { Feature importance, straight from the model's impurity accounting. }
  Imp := FTree.FeatureImportance;
  TextAt(D, Arena[0, 0] + 22, Arena[1, 1] - 118, 400, 'FEATURE IMPORTANCE', 12,
    InkColor);
  for J := 0 to Min(1, High(Imp)) do
    begin
      Y := Arena[1, 1] - 90 + J * 30;
      if Imp[J] > 0 then
          D.FillBox(RectV2(Arena[0, 0] + 96, Y, Arena[0, 0] + 96 + 260 * Imp[J],
            Y + 18), C(0.45, 0.62, 0.80, 0.60));
      TextAt(D, Arena[0, 0] + 22, Y + 2, 70, 'x' + IntToStr(J + 1), 11, InkColor);
      TextAt(D, Arena[0, 0] + 362, Y + 2, 70, Format('%.2f', [Imp[J]]), 11,
        InkColor);
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, 440,
    Format('nodes = %d   leaves = %d   depth = %d   classes = %d', [FTree.NodeCount,
    FTree.LeafCount, FTree.TreeDepth, FTree.ClassCount]), 12, InkColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, 440,
    'min-leaf stops a split that would leave a leaf too small to trust', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;

procedure TDemoTreeLab.DrawExplainPanel(D: TDrawEngine; const Ctx: TDemoContext;
  const R: TDERect);
var
  Arena: TDERect;
  I, L: Integer;
  Y: Single;
  S: string;
  Parts: TArray<string>;
  Line: string;
  BarW: Single;
begin
  Arena := RectV2(R[0, 0] + 16, R[0, 1] + 74, R[1, 0] - 16, R[1, 1] - 112);
  Panel(D, R, PanelColor, C(0.18, 0.26, 0.36, 0.7), 1);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 430, 'WHY THIS POINT', 16, InkColor);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 40, 430,
    'posterior bars plus the exact threshold path Explain returns', 11,
    MutedColor);

  Panel(D, Arena, C(0.040, 0.055, 0.080, 1), C(0.14, 0.20, 0.28, 0.6), 1);

  TextAt(D, Arena[0, 0] + 22, Arena[0, 1] + 16, 400,
    Format('probe (%.2f, %.2f) -> %s', [FProbeX, FProbeY,
    TreeClassName(FProbeClass)]), 12, InkColor);

  for I := 0 to TREE_CLASSES - 1 do
    begin
      Y := Arena[0, 1] + 48 + I * 30;
      if I < Length(FProbeProbs) then
          BarW := 280 * FProbeProbs[I]
      else
          BarW := 0;
      if BarW > 0 then
          D.FillBox(RectV2(Arena[0, 0] + 100, Y, Arena[0, 0] + 100 + BarW, Y + 18),
            TreeClassColor(I, 0.80));
      TextAt(D, Arena[0, 0] + 22, Y + 2, 76, TreeClassName(I), 11,
        InkColor);
      TextAt(D, Arena[0, 0] + 390, Y + 2, 60,
        Format('%.2f', [FProbeProbs[I]]), 10, InkColor);
    end;

  D.DrawLine(Vec2(Arena[0, 0] + 22, Arena[0, 1] + 150),
    Vec2(Arena[1, 0] - 22, Arena[0, 1] + 150), C(0.20, 0.28, 0.38, 1), 1);

  Y := Arena[0, 1] + 166;
  Parts := FExplain.Split([#13, #10]);
  L := 0;
  for I := 0 to High(Parts) do
    begin
      Line := Parts[I].Trim;
      if Line = '' then
          Continue;
      while (Length(Line) > 0) and (L < 9) do
        begin
          if Length(Line) > 66 then
            begin
              S := Copy(Line, 1, 66);
              Line := Copy(Line, 67, Length(Line));
            end
          else
            begin
              S := Line;
              Line := '';
            end;
          TextAt(D, Arena[0, 0] + 22, Y, 410, S, 10, C(0.72, 0.82, 0.92, 1.0));
          Y := Y + 22;
          Inc(L);
        end;
      if L >= 9 then
          Break;
    end;

  TextAt(D, R[0, 0] + 18, R[1, 1] - 58, 440,
    'the path is the model: each line is one threshold test that fired', 11,
    MutedColor);
  TextAt(D, R[0, 0] + 18, R[1, 1] - 32, 440,
    'posteriors are the leaf class counts, not a calibrated probability', 11,
    C(0.42, 0.52, 0.62, 1.0));
end;
{ ------------------------------- host form -------------------------------- }

procedure T_274_DecisionTreeLabForm.FormCreate(Sender: TObject);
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
  SetScene(TDemoTreeLab.Create);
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

procedure T_274_DecisionTreeLabForm.FormShow(Sender: TObject);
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

procedure T_274_DecisionTreeLabForm.FormResize(Sender: TObject);
begin
  UpdateLayout;
  RenderSceneNow;
end;

procedure T_274_DecisionTreeLabForm.FormDestroy(Sender: TObject);
begin
  Timer1.Enabled := False;
  { TStopwatch is a value type in current Delphi: it is stopped, not freed. }
  FClock.Stop;
  { Covers a close that did not pass through OnClose (a framework shutdown). }
  WriteExitArtifacts;
  FreeAndNil(FScene);
  FreeAndNil(FStatusLines);
end;

procedure T_274_DecisionTreeLabForm.UpdateLayout;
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

function T_274_DecisionTreeLabForm.AddLabel(const AText: string;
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

procedure T_274_DecisionTreeLabForm.BuildSidebar;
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

procedure T_274_DecisionTreeLabForm.SetScene(AScene: TDemoScene);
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

procedure T_274_DecisionTreeLabForm.RebuildParamControls;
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

procedure T_274_DecisionTreeLabForm.UpdateParamLabels;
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

procedure T_274_DecisionTreeLabForm.SyncUIFromParams;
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

procedure T_274_DecisionTreeLabForm.ParamChanged(Sender: TObject);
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

procedure T_274_DecisionTreeLabForm.BtnResetClick(Sender: TObject);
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

procedure T_274_DecisionTreeLabForm.BtnSnapshotClick(Sender: TObject);
begin
  CaptureWindowFrame('manual');
end;

procedure T_274_DecisionTreeLabForm.CaptureWindowFrame(const APrefix: string);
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

procedure T_274_DecisionTreeLabForm.BtnExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written here
    while the window still has pixels to capture. }
  WriteExitArtifacts;
  Timer1.Enabled := False;
  Application.Terminate;
end;

procedure T_274_DecisionTreeLabForm.RenderSceneNow;
begin
  if pbScene <> nil then
      pbScene.Repaint;
end;

procedure T_274_DecisionTreeLabForm.Timer1Timer(Sender: TObject);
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

procedure T_274_DecisionTreeLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  PaintLive(Canvas, pbScene.Width, pbScene.Height);
end;

procedure T_274_DecisionTreeLabForm.PaintLive(Canvas: TCanvas;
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

function T_274_DecisionTreeLabForm.OutputDirectory: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function T_274_DecisionTreeLabForm.DemoFile(const ASuffix: string): string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ASuffix;
end;

procedure T_274_DecisionTreeLabForm.AppendTrace(const AText: string);
begin
  { Immediate, append-only diagnostics: a run that dies still leaves a log. }
  TFile.AppendAllText(DemoFile('_run.log'),
    Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
end;

procedure T_274_DecisionTreeLabForm.LogStatus(const AText: string);
begin
  if FStatusLines <> nil then
      FStatusLines.Add(AText);
  AppendTrace('status: ' + AText);
end;

{ Parameters are persisted as JSON so a restart continues where the last run
  stopped.  Loading clamps into the range the scene declares: a hand edited file
  must never drive a control outside its own domain. }
procedure T_274_DecisionTreeLabForm.LoadDemoData;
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

procedure T_274_DecisionTreeLabForm.SaveDemoData;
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
procedure T_274_DecisionTreeLabForm.WriteExitArtifacts;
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

procedure T_274_DecisionTreeLabForm.FormCloseHandler(Sender: TObject; var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

procedure T_274_DecisionTreeLabForm.ApplyCommandLineOptions;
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

function T_274_DecisionTreeLabForm.RunAutomation: Boolean;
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

procedure T_274_DecisionTreeLabForm.RunAutoCapture(AFrames: Integer);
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
    Scene := TDemoTreeLab.Create;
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

procedure T_274_DecisionTreeLabForm.RunUiShot(const AFile: string);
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
