unit _319_RaycastLabFrm;

{
  RAYCAST CORRIDOR  (demo 319)
  -----------------------------

  The walk is exact and the projection is one division.
  The left cell is the corridor, the right cell is the depth profile,
  the cards carry the numbers.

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
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Reference,
  MotionDemo.Chrome,
  MotionDemo.Kit,
  MotionDemo.Host;

type
  TRaycastScene = class(TDemoScene)
  private
    Wall: array [0 .. 31, 0 .. 31] of Boolean;
    PathX, PathY: array [0 .. 1023] of Single;
    PathCount: Integer;
    PathPos: Single;
    PathDir: Integer;
    PX, PY, Fx, Fy, FTan, FFov, FSpeed: Single;
    ColDist, ColHitX, ColHitY, ColU: array [0 .. 319] of Single;
    ColSteps, ColSide: array [0 .. 319] of Integer;
    ColHit: array [0 .. 319] of Boolean;
    NCol, WallCount, BadAdj, CamBad, FFrame, LastCol: Integer;
    LastFov: Single;
    CastMs, DrawMs: Double;
    AvgSteps, MinDist, MaxErr: Single;
    procedure BuildMap;
    procedure BuildPath(ASeed: Integer);
    function TraceRay(const APX, APY, ARx, ARy: Single;
      out AWallU: Single; out ASteps, ASide: Integer): Single;
    procedure CastFrame;
    procedure DrawView(D: TDrawEngine; const Box: TDERect);
    procedure DrawMinimap(D: TDrawEngine; const Box: TDERect);
    procedure DrawDepth(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_319_RaycastLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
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
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TRaycastScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _319_RaycastLabForm: T_319_RaycastLabForm;

implementation

{$R *.fmx}

const
  MG = 32;

constructor TRaycastScene.Create;
begin
  Meta.FileBase := '_319_RaycastLab';
  Meta.Title := 'RAYCAST CORRIDOR';
  Meta.Subtitle := 'one DDA walk per column, and the wall distance becomes a height';
  Meta.Description :=
    'hash walls on a 32 grid -> a bfs route of open cells -> the camera walks it -> one dda ray per column -> the column height is one over the perpendicular distance';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'FOV', 50, 110, 76, 'deg');
  SetLiveParamSpec(1, 'COLUMNS', 80, 320, 240, '');
  SetLiveParamSpec(2, 'SPEED', 0.2, 1.4, 0.70, 'x');

  PhaseCount := 1;
  FFov := 76;
  FSpeed := 0.70;
  NCol := 240;
  FFrame := 0;
  PathPos := 0;
  PathDir := 1;
  LastFov := -1;
  LastCol := -1;
  MaxErr := 0;

  BuildMap;
  FTan := Tan(FFov * Pi / 360);
  Fx := 1;
  Fy := 0;
  PX := PathX[0];
  PY := PathY[0];
end;

destructor TRaycastScene.Destroy;
begin
  inherited;
end;

procedure TRaycastScene.BuildMap;
var
  X, Y, D, BestD, Seed: Integer;
begin
  for Y := 0 to MG - 1 do
    for X := 0 to MG - 1 do
        Wall[X, Y] := (X = 0) or (Y = 0) or (X = MG - 1) or (Y = MG - 1);

  for Y := 1 to MG - 2 do
    for X := 1 to MG - 2 do
      if HashF(X * 71 + Y * 13, 3) < 0.24 then
          Wall[X, Y] := True;

  WallCount := 0;
  for Y := 0 to MG - 1 do
    for X := 0 to MG - 1 do
      if Wall[X, Y] then
          Inc(WallCount);

  { The route has to run through open cells that are actually connected, so the
    seed is the open cell nearest the middle and the flood fill decides where
    the camera may go.  Nothing is hard coded about the shape. }
  Seed := -1;
  BestD := MaxInt;
  for Y := 1 to MG - 2 do
    for X := 1 to MG - 2 do
      if not Wall[X, Y] then
        begin
          D := Abs(X - MG div 2) + Abs(Y - MG div 2);
          if D < BestD then
            begin
              BestD := D;
              Seed := Y * MG + X;
            end;
        end;

  PathCount := 0;
  if Seed >= 0 then
      BuildPath(Seed);
end;

procedure TRaycastScene.BuildPath(ASeed: Integer);
var
  Q: array [0 .. 2047] of Integer;
  Dist, Prev: array [0 .. 1023] of Integer;
  Head, Tail, I, Cur, NX, NY, N, Best: Integer;
  TX: Single;
begin
  for I := 0 to MG * MG - 1 do
    begin
      Dist[I] := -1;
      Prev[I] := -1;
    end;

  Head := 0;
  Q[0] := ASeed;
  Dist[ASeed] := 0;
  Tail := 1;
  Best := ASeed;

  while Head < Tail do
    begin
      Cur := Q[Head];
      Inc(Head);
      for I := 0 to 3 do
        begin
          NX := Cur mod MG;
          NY := Cur div MG;
          if I = 0 then
              Inc(NX)
          else if I = 1 then
              Dec(NX)
          else if I = 2 then
              Inc(NY)
          else
              Dec(NY);
          if (NX < 0) or (NY < 0) or (NX >= MG) or (NY >= MG) then
              Continue;
          N := NY * MG + NX;
          if Wall[NX, NY] then
              Continue;
          if Dist[N] >= 0 then
              Continue;
          Dist[N] := Dist[Cur] + 1;
          Prev[N] := Cur;
          if Tail < 2047 then
            begin
              Q[Tail] := N;
              Inc(Tail);
            end;
        end;
    end;

  for I := 0 to MG * MG - 1 do
    if Dist[I] > Dist[Best] then
        Best := I;

  Cur := Best;
  while (Cur >= 0) and (PathCount < 1024) do
    begin
      PathX[PathCount] := (Cur mod MG) + 0.5;
      PathY[PathCount] := (Cur div MG) + 0.5;
      Inc(PathCount);
      Cur := Prev[Cur];
    end;

  for I := 0 to (PathCount div 2) - 1 do
    begin
      TX := PathX[I];
      PathX[I] := PathX[PathCount - 1 - I];
      PathX[PathCount - 1 - I] := TX;
      TX := PathY[I];
      PathY[I] := PathY[PathCount - 1 - I];
      PathY[PathCount - 1 - I] := TX;
    end;
end;

{ One ray, stepped from cell boundary to cell boundary.  Sdx and Sdy are the
  distance at which the ray crosses the next vertical or horizontal grid line,
  so the walk costs one compare and one add per cell and never samples a pixel
  twice.  Result is the distance along the ray, or -1 when it leaves the map. }
function TRaycastScene.TraceRay(const APX, APY, ARx, ARy: Single;
  out AWallU: Single; out ASteps, ASide: Integer): Single;
var
  MapX, MapY, StepX, StepY: Integer;
  Ddx, Ddy, Sdx, Sdy, T: Single;
begin
  Result := -1;
  AWallU := 0;
  ASteps := 0;
  ASide := 0;

  MapX := Trunc(APX);
  MapY := Trunc(APY);
  if Abs(ARx) < 1.0e-9 then
      Ddx := 1.0e9
  else
      Ddx := Abs(1 / ARx);
  if Abs(ARy) < 1.0e-9 then
      Ddy := 1.0e9
  else
      Ddy := Abs(1 / ARy);

  if ARx < 0 then
    begin
      StepX := -1;
      Sdx := (APX - MapX) * Ddx;
    end
  else
    begin
      StepX := 1;
      Sdx := (MapX + 1 - APX) * Ddx;
    end;

  if ARy < 0 then
    begin
      StepY := -1;
      Sdy := (APY - MapY) * Ddy;
    end
  else
    begin
      StepY := 1;
      Sdy := (MapY + 1 - APY) * Ddy;
    end;

  while ASteps < 96 do
    begin
      if Sdx < Sdy then
        begin
          Sdx := Sdx + Ddx;
          MapX := MapX + StepX;
          ASide := 0;
        end
      else
        begin
          Sdy := Sdy + Ddy;
          MapY := MapY + StepY;
          ASide := 1;
        end;
      Inc(ASteps);

      if (MapX < 0) or (MapY < 0) or (MapX >= MG) or (MapY >= MG) then
          Exit;

      if Wall[MapX, MapY] then
        begin
          if ASide = 0 then
            begin
              T := Sdx - Ddx;
              AWallU := Frac(APY + T * ARy);
            end
          else
            begin
              T := Sdy - Ddy;
              AWallU := Frac(APX + T * ARx);
            end;
          Result := T;
          Exit;
        end;
    end;
end;

procedure TRaycastScene.CastFrame;
var
  K: Integer;
  CamX, Tx, Ty, L, Sum: Single;
begin
  Tx := 0;
  Ty := 0;
  Sum := 0;
  MinDist := 1.0e9;

  for K := 0 to NCol - 1 do
    begin
      CamX := (K + 0.5) / NCol * 2 - 1;
      Tx := Fx - Fy * CamX * FTan;
      Ty := Fy + Fx * CamX * FTan;
      L := Sqrt(Tx * Tx + Ty * Ty);
      if L < 1.0e-6 then
          L := 1;
      Tx := Tx / L;
      Ty := Ty / L;

      ColDist[K] := TraceRay(PX, PY, Tx, Ty, ColU[K], ColSteps[K], ColSide[K]);
      ColHit[K] := ColDist[K] > 0;
      if ColHit[K] then
        begin
          ColHitX[K] := PX + Tx * ColDist[K];
          ColHitY[K] := PY + Ty * ColDist[K];
          Sum := Sum + ColSteps[K];
          if ColDist[K] < MinDist then
              MinDist := ColDist[K];
        end
      else
        begin
          ColHitX[K] := PX + Tx * 60;
          ColHitY[K] := PY + Ty * 60;
        end;
    end;

  if NCol > 0 then
      AvgSteps := Sum / NCol;
  if MinDist > 1.0e8 then
      MinDist := 0;
end;

procedure TRaycastScene.DrawView(D: TDrawEngine; const Box: TDERect);
var
  W, H, Horizon, ColW, X0, HH, Top, Bot, V, Fog, Shade, Stripe: Single;
  K, I: Integer;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  if (W < 80) or (H < 80) then
      Exit;

  Horizon := Box[0, 1] + H * 0.52;

  for I := 0 to 7 do
    D.FillBox(RectV2(Box[0, 0], Box[0, 1] + I * H * 0.065,
      Box[1, 0], Box[0, 1] + (I + 1) * H * 0.065 + 1),
      C(0.045 + I * 0.005, 0.055 + I * 0.007, 0.085 + I * 0.009, 1));

  for I := 0 to 7 do
    D.FillBox(RectV2(Box[0, 0], Horizon + I * H * 0.058,
      Box[1, 0], Horizon + (I + 1) * H * 0.058 + 1),
      C(0.10 - I * 0.009, 0.082 - I * 0.007, 0.068 - I * 0.006, 1));

  { A flat floor grid converges on the horizon, so a handful of lines from the
    bottom edge to one point are enough to give the empty floor a ground plane
    without a second pass over the columns.  They are drawn before the walls so
    a wall always covers them. }
  for I := -8 to 8 do
    begin
      D.DrawLine(Vec2(Box[0, 0] + W * 0.5 + I * W * 0.085, Box[1, 1]),
        Vec2(Box[0, 0] + W * 0.5, Horizon), C(0.20, 0.26, 0.34, 0.20), 1);
      D.DrawLine(Vec2(Box[0, 0] + W * 0.5 + I * W * 0.085, Box[0, 1]),
        Vec2(Box[0, 0] + W * 0.5, Horizon), C(0.16, 0.20, 0.28, 0.14), 1);
    end;
  ColW := W / NCol;
  for K := 0 to NCol - 1 do
    if ColHit[K] then
      begin
        Fog := 1 / (1 + 0.10 * ColDist[K] * ColDist[K]);
        if Fog < 0.06 then
            Fog := 0.06;
        Stripe := 0.78;
        if Frac(ColU[K] * 6) < 0.5 then
            Stripe := 1.0;
        Shade := (0.34 + 0.66 * Fog) * Stripe;
        if ColSide[K] = 1 then
            Shade := Shade * 0.74;
        V := Shade;
        Col := C(V * 1.04 + (1 - Fog) * 0.02, V * 0.90 + (1 - Fog) * 0.05,
          V * 0.72 + (1 - Fog) * 0.11, 1);
        HH := H * 1.90 / ColDist[K];
        if HH > H * 6 then
            HH := H * 6;
        Top := Horizon - HH * 0.5;
        Bot := Horizon + HH * 0.5;
        X0 := Box[0, 0] + K * ColW;
        D.FillBox(RectV2(X0, Top, X0 + ColW + 0.6, Bot), Col);
      end;

  D.DrawLine(Vec2(Box[0, 0], Horizon), Vec2(Box[1, 0], Horizon),
    C(0.30, 0.36, 0.44, 0.5), 1);
end;

procedure TRaycastScene.DrawMinimap(D: TDrawEngine; const Box: TDERect);
var
  S, X, Y, K, MX, MY, R: Integer;
  P0, P1: TVec2;
begin
  S := 168;
  if Box[1, 1] - Box[0, 1] < 260 then
      S := 120;
  R := Round(S / MG);
  if R < 2 then
      R := 2;

  D.FillBox(RectV2(Box[1, 0] - S - 14, Box[0, 1] + 10,
    Box[1, 0] - 10, Box[0, 1] + S + 26), C(0.03, 0.04, 0.06, 0.90));
  D.DrawLine(Vec2(Box[1, 0] - S - 14, Box[0, 1] + S + 14),
    Vec2(Box[1, 0] - 10, Box[0, 1] + S + 26), C(0.32, 0.40, 0.50, 0.8), 1);

  for Y := 0 to MG - 1 do
    for X := 0 to MG - 1 do
      if Wall[X, Y] then
          D.FillBox(RectV2(Box[1, 0] - S - 12 + X * R, Box[0, 1] + 26 + Y * R,
            Box[1, 0] - S - 12 + (X + 1) * R - 1, Box[0, 1] + 26 + (Y + 1) * R - 1),
            C(0.34, 0.44, 0.58, 0.95));

  { The route the camera walks, so the motion in the view has a source. }
  for K := 1 to PathCount - 1 do
    begin
      MX := Round(Box[1, 0] - S - 12 + PathX[K - 1] * R);
      MY := Round(Box[0, 1] + 26 + PathY[K - 1] * R);
      P1 := Vec2(Box[1, 0] - S - 12 + PathX[K] * R, Box[0, 1] + 26 + PathY[K] * R);
      D.DrawLine(Vec2(MX, MY), P1, C(1.0, 0.72, 0.30, 0.55), 1);
    end;

  for K := 0 to NCol - 1 do
    if (K mod 9 = 0) and ColHit[K] then
      begin
        MX := Round(Box[1, 0] - S - 12 + PX * R);
        MY := Round(Box[0, 1] + 26 + PY * R);
        D.DrawLine(Vec2(MX, MY),
          Vec2(Box[1, 0] - S - 12 + ColHitX[K] * R, Box[0, 1] + 26 + ColHitY[K] * R),
          C(0.42, 0.86, 0.92, 0.18), 1);
      end;

  MX := Round(Box[1, 0] - S - 12 + PX * R);
  MY := Round(Box[0, 1] + 26 + PY * R);
  P0 := Vec2(MX + Fx * 9, MY + Fy * 9);
  D.DrawLine(Vec2(MX, MY), P0, C(1.0, 0.95, 0.80, 1), 2);
  D.FillBox(RectV2(MX - 2, MY - 2, MX + 2, MY + 2), C(1, 1, 1, 1));

  TextAt(D, Box[1, 0] - S - 10, Box[0, 1] + 12, S, 'MAP AND ROUTE', 9, MutedColor);
end;

procedure TRaycastScene.DrawDepth(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  K, N, Mark: Integer;
  W, H, Xa, Ya, Xb, Yb, DMax, V: Single;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Plot := RectV2(Box[0, 0] + 44, Box[0, 1] + 14, Box[1, 0] - 14, Box[1, 1] - 44);
  W := Plot[1, 0] - Plot[0, 0];
  H := Plot[1, 1] - Plot[0, 1];

  DMax := 1;
  for K := 0 to NCol - 1 do
    if ColDist[K] > DMax then
        DMax := ColDist[K];

  for K := 0 to 2 do
    begin
      Ya := Plot[1, 1] - K * 0.5 * H;
      D.DrawLine(Vec2(Plot[0, 0], Ya), Vec2(Plot[1, 0], Ya),
        C(0.22, 0.30, 0.40, 0.9), 1);
      TextAt(D, Box[0, 0] + 4, Ya - 7, 40,
        Format('%.0f', [K * 0.5 * DMax]), 9, MutedColor);
    end;

  N := NCol;
  Xa := Plot[0, 0];
  Ya := Plot[1, 1] - ColDist[0] / DMax * H;
  for K := 1 to N - 1 do
    begin
      Xb := Plot[0, 0] + K / (N - 1) * W;
      V := ColDist[K];
      if V < 0 then
          V := DMax;
      Yb := Plot[1, 1] - V / DMax * H;
      D.DrawLine(Vec2(Xa, Ya), Vec2(Xb, Yb), C(0.42, 0.86, 0.92, 0.95), 1.6);
      Xa := Xb;
      Ya := Yb;
    end;

  Mark := Round((MinDist) / DMax * W);
  D.DrawLine(Vec2(Plot[0, 0] + Mark, Plot[0, 1]),
    Vec2(Plot[0, 0] + Mark, Plot[1, 1]), C(1.0, 0.72, 0.30, 0.85), 1.4);

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('depth per column  /  nearest wall %.2f cells  /  amber mark', [MinDist]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'a wall run parallel to the view gives a flat step; a corner gives a knee, and that knee is the corner in the picture',
    10, MutedColor);
end;

procedure TRaycastScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Clock: TStopwatch;
  I0, I1, I2, NX: Integer;
  F, L: Single;
begin
  FFov := ClampF(Ctx.LiveParam[0], 50, 110);
  NCol := Round(Ctx.LiveParam[1]);
  if NCol < 80 then
      NCol := 80;
  if NCol > 320 then
      NCol := 320;
  FSpeed := ClampF(Ctx.LiveParam[2], 0.2, 1.4);
  FTan := Tan(FFov * Pi / 360);

  Inc(FFrame);

  { Walk the route, bounce at both ends, and take the heading from a few cells
    ahead and behind so the turn is smooth instead of a ninety degree snap. }
  PathPos := PathPos + 0.055 * FSpeed * PathDir;
  if PathPos >= PathCount - 1 then
    begin
      PathPos := PathCount - 1;
      PathDir := -1;
    end;
  if PathPos <= 0 then
    begin
      PathPos := 0;
      PathDir := 1;
    end;

  I0 := Trunc(PathPos);
  if I0 < 0 then
      I0 := 0;
  if I0 > PathCount - 1 then
      I0 := PathCount - 1;
  I1 := I0 + 1;
  if I1 > PathCount - 1 then
      I1 := PathCount - 1;
  F := PathPos - I0;
  PX := PathX[I0] + (PathX[I1] - PathX[I0]) * F;
  PY := PathY[I0] + (PathY[I1] - PathY[I0]) * F;

  I2 := I0 + 3 * PathDir;
  if I2 < 0 then
      I2 := 0;
  if I2 > PathCount - 1 then
      I2 := PathCount - 1;
  NX := I0 - 3 * PathDir;
  if NX < 0 then
      NX := 0;
  if NX > PathCount - 1 then
      NX := PathCount - 1;
  Fx := PathX[I2] - PathX[NX];
  Fy := PathY[I2] - PathY[NX];
  L := Sqrt(Fx * Fx + Fy * Fy);
  if L < 1.0e-6 then
    begin
      Fx := 1;
      Fy := 0;
    end
  else
    begin
      Fx := Fx / L;
      Fy := Fy / L;
    end;

  Lay := LabLayout(Ctx.Width, Ctx.Height);

  DrawHeader(D, Ctx, '319 RAYCAST', 'RAYCAST CORRIDOR',
    'one DDA walk per column, and the wall distance becomes a height',
    'Z.DRAWENGINE  /  CELL BY CELL RAY MARCHING', 'DDA SWEEP');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CORRIDOR',
    'one ray per column; height is one over the distance, so a near wall fills the column');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'DEPTH PER COLUMN',
    'the same ray distances, plotted straight; the picture is this curve turned sideways');

  D.Flush;

  Clock := TStopwatch.StartNew;
  CastFrame;
  CastMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawView(D, CellBoxOf(Lay.StageCell));
  DrawMinimap(D, CellBoxOf(Lay.StageCell));
  DrawDepth(D, Lay.SignalCell);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'COLUMNS',
    Format('%d', [NCol]),
    Format('rays a frame  /  %.0f deg field of view', [FFov]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'AVG STEPS',
    Format('%.1f', [AvgSteps]),
    'cells crossed per ray, one compare and one add each', GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'NEAR WALL',
    Format('%.2f', [MinDist]),
    'closest hit this frame, in cells', AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [CastMs + DrawMs]),
    Format('%.2f cast  /  %.2f draw+flush', [CastMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the walk is exact: each step lands on the next grid line, so no cell is sampled twice',
    Format('%d rays  /  %d walls  /  %.2f ms a frame',
    [NCol, WallCount, CastMs + DrawMs]));
end;

function TRaycastScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  K, I, MX, MY: Integer;
  CamX, Tx, Ty, L, D, M, T, E: Single;
  U: Single;
  St, Sd, Viol: Integer;
begin
  Ok := True;
  ALog.Add(Format('report: raycast:map=%dx%d walls=%d route=%d cells',
    [MG, MG, WallCount, PathCount]));
  ALog.Add(Format('report: raycast:columns=%d avg steps=%.2f nearest=%.3f',
    [NCol, AvgSteps, MinDist]));

  if PathCount < 12 then
    begin
      ALog.Add('report: raycast:fail the route is too short');
      Ok := False;
    end;

  BadAdj := 0;
  for I := 0 to PathCount - 2 do
    begin
      MX := Round(Abs(PathX[I + 1] - PathX[I]));
      MY := Round(Abs(PathY[I + 1] - PathY[I]));
      if (MX + MY) <> 1 then
          Inc(BadAdj);
      if Wall[Trunc(PathX[I + 1]), Trunc(PathY[I + 1])] then
          Inc(BadAdj);
    end;
  ALog.Add(Format('report: raycast:route breaks=%d', [BadAdj]));
  if BadAdj > 0 then
    begin
      ALog.Add('report: raycast:fail the route leaves the open cells');
      Ok := False;
    end;

  CamBad := 0;
  if Wall[Trunc(PX), Trunc(PY)] then
      Inc(CamBad);
  ALog.Add(Format('report: raycast:cameras in a wall=%d', [CamBad]));
  if CamBad > 0 then
    begin
      ALog.Add('report: raycast:fail the camera is inside a wall');
      Ok := False;
    end;

  { The claim is that the hit is the first boundary the ray meets, so check it
    from both sides: just past the hit is a wall cell, just before it is open,
    and a coarse walk at a third of a cell finds no wall earlier. }
  Viol := 0;
  for K := 0 to 31 do
    begin
      CamX := -0.95 + K * 0.0612;
      Tx := Fx - Fy * CamX * FTan;
      Ty := Fy + Fx * CamX * FTan;
      L := Sqrt(Tx * Tx + Ty * Ty);
      if L < 1.0e-6 then
          L := 1;
      Tx := Tx / L;
      Ty := Ty / L;

      D := TraceRay(PX, PY, Tx, Ty, U, St, Sd);
      if D > 0 then
        begin
          MX := Trunc(PX + Tx * (D + 0.004));
          MY := Trunc(PY + Ty * (D + 0.004));
          if (MX < 0) or (MY < 0) or (MX >= MG) or (MY >= MG) then
              Inc(Viol)
          else if not Wall[MX, MY] then
              Inc(Viol);

          MX := Trunc(PX + Tx * (D - 0.004));
          MY := Trunc(PY + Ty * (D - 0.004));
          if (MX >= 0) and (MY >= 0) and (MX < MG) and (MY < MG) then
            if Wall[MX, MY] then
                Inc(Viol);

          T := 0.05;
          while T < D - 0.06 do
            begin
              MX := Trunc(PX + Tx * T);
              MY := Trunc(PY + Ty * T);
              if (MX >= 0) and (MY >= 0) and (MX < MG) and (MY < MG) then
                if Wall[MX, MY] then
                  begin
                    Inc(Viol);
                    Break;
                  end;
              T := T + 0.35;
            end;
        end;
    end;
  ALog.Add(Format('report: raycast:hit point checks=32 violations=%d', [Viol]));
  if Viol > 2 then
    begin
      ALog.Add('report: raycast:fail a hit point is not on a wall boundary');
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: raycast:state=ok')
  else
      ALog.Add('report: raycast:state=fail');
  Result := Ok;
end;

procedure TRaycastScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_319_RaycastLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TRaycastScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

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

procedure T_319_RaycastLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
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

procedure T_319_RaycastLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_319_RaycastLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_319_RaycastLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_319_RaycastLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_319_RaycastLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_319_RaycastLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_319_RaycastLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_319_RaycastLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_319_RaycastLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_319_RaycastLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_319_RaycastLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_319_RaycastLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
