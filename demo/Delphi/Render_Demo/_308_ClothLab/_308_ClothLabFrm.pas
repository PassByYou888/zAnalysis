unit _308_ClothLabFrm;

{
  VERLET CLOTH  (demo 308)
  -----------------------

  Integration, then constraint relaxation, every frame.
  The page is the algorithm: the left cell is the cloth, the right cell is the
  drape, the cards carry the per link cost.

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
  TClothScene = class(TDemoScene)
  private
    Cols, Rows, N, LinkCount: Integer;
    PX, PY, OX, OY: array [0 .. 32 * 24 - 1] of Single;
    LA, LB: array [0 .. 4095] of Integer;
    LRest: array [0 .. 4095] of Single;
    LShear: array [0 .. 4095] of Boolean;
    Pin: array [0 .. 32 * 24 - 1] of Boolean;
    FIters: Integer;
    FWind: Single;
    StepMs, DrawMs: Double;
    SumStrain, MaxStrain, AvgSag: Double;
    Sag: array [0 .. 31] of Single;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Build;
    procedure StepCloth;
    procedure DrawCloth(D: TDrawEngine; const Box: TDERect);
    procedure DrawSag(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_308_ClothLabForm = class(TForm)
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
    FScene: TClothScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _308_ClothLabForm: T_308_ClothLabForm;

implementation

{$R *.fmx}

constructor TClothScene.Create;
begin
  Meta.FileBase := '_308_ClothLab';
  Meta.Title := 'VERLET CLOTH';
  Meta.Subtitle :=
    'a grid of points, four constraints each, and a pin row it can never escape';
  Meta.Description :=
    'verlet integration -> structural and shear links -> relaxation passes -> strain heat -> sag profile';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'COLS', 12, 32, 24, '');
  SetLiveParamSpec(1, 'RELAX', 1, 8, 4, '');
  SetLiveParamSpec(2, 'WIND', 0, 1, 0.35, '');

  PhaseCount := 1;
  Cols := 24;
  Rows := 15;
  FIters := 4;
  FWind := 0.35;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'SAG ACROSS THE CLOTH';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.4;marker=none').Name := 'sag';

  Build;
end;

destructor TClothScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ The cloth is a lattice: right and down links hold the grid together, the two
  diagonals of every cell stop it folding flat, and the top row is pinned.  The
  rest length is whatever the lattice had at build time, and the solver never
  changes it, so the cloth can only bend, never stretch. }

procedure TClothScene.Build;
var
  X, Y, I, J, K: Integer;
  DX, DY, Rest: Single;

  procedure Link(A, B: Integer; Shear: Boolean);
  var
    D: Single;
  begin
    if LinkCount > 4095 then
        Exit;
    D := Sqrt(Sqr(PX[B] - PX[A]) + Sqr(PY[B] - PY[A]));
    LA[LinkCount] := A;
    LB[LinkCount] := B;
    LRest[LinkCount] := D;
    LShear[LinkCount] := Shear;
    Inc(LinkCount);
  end;

begin
  N := Cols * Rows;
  if N > 32 * 24 then
    begin
      Cols := 24;
      Rows := 15;
      N := Cols * Rows;
    end;

  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        I := Y * Cols + X;
        PX[I] := 0.10 + X * (0.80 / (Cols - 1));
        PY[I] := 0.14 + Y * (0.62 / (Rows - 1));
        OX[I] := PX[I];
        OY[I] := PY[I];
        Pin[I] := Y = 0;
      end;

  LinkCount := 0;
  for Y := 0 to Rows - 1 do
    for X := 0 to Cols - 1 do
      begin
        I := Y * Cols + X;
        if X < Cols - 1 then
            Link(I, I + 1, False);
        if Y < Rows - 1 then
            Link(I, I + Cols, False);
        if (X < Cols - 1) and (Y < Rows - 1) then
          begin
            Link(I, I + Cols + 1, True);
            Link(I + 1, I + Cols, True);
          end;
      end;

  for K := 0 to Cols - 1 do
      Sag[K] := 0;
  SumStrain := 0;
  MaxStrain := 0;
  AvgSag := 0;
end;

procedure TClothScene.StepCloth;
var
  I, X, Y, It, A, B: Integer;
  DX, DY, D, Diff, Corre, Ax, Ay: Single;
begin
  { Verlet: the new position is the old one plus the velocity you already had,
    which is the old minus the older, plus a force.  No velocity variable. }
  for I := 0 to N - 1 do
      if not Pin[I] then
        begin
          DX := (PX[I] - OX[I]) * 0.985;
          DY := (PY[I] - OY[I]) * 0.985;
          Ax := FWind * 0.00110 * (0.5 + 0.5 * Sin(PY[I] * 14));
          Ay := 0.00160;
          OX[I] := PX[I];
          OY[I] := PY[I];
          PX[I] := PX[I] + DX + Ax;
          PY[I] := PY[I] + DY + Ay;
        end;

  SumStrain := 0;
  MaxStrain := 0;
  for It := 1 to FIters do
    for I := 0 to LinkCount - 1 do
      begin
        A := LA[I];
        B := LB[I];
        DX := PX[B] - PX[A];
        DY := PY[B] - PY[A];
        D := Sqrt(DX * DX + DY * DY);
        if D < 0.000001 then
            Continue;
        Diff := (D - LRest[I]) / D;
        if Pin[A] then
          begin
            PX[B] := PX[B] - DX * Diff;
            PY[B] := PY[B] - DY * Diff;
          end
        else if Pin[B] then
          begin
            PX[A] := PX[A] + DX * Diff;
            PY[A] := PY[A] + DY * Diff;
          end
        else
          begin
            Corre := Diff * 0.5;
            PX[A] := PX[A] + DX * Corre;
            PY[A] := PY[A] + DY * Corre;
            PX[B] := PX[B] - DX * Corre;
            PY[B] := PY[B] - DY * Corre;
          end;
        if It = FIters then
          begin
            SumStrain := SumStrain + Abs(D - LRest[I]) / LRest[I];
            if Abs(D - LRest[I]) / LRest[I] > MaxStrain then
                MaxStrain := Abs(D - LRest[I]) / LRest[I];
          end;
      end;

  AvgSag := 0;
  for X := 0 to Cols - 1 do
    begin
      Y := (Rows - 1) * Cols + X;
      Sag[X] := PY[Y];
      AvgSag := AvgSag + PY[Y];
    end;
  AvgSag := AvgSag / Cols;
end;

procedure TClothScene.DrawCloth(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H: Single;
  St: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  for I := 0 to LinkCount - 1 do
    begin
      St := Abs(Sqrt(Sqr(PX[LB[I]] - PX[LA[I]]) + Sqr(PY[LB[I]] - PY[LA[I]]))
        - LRest[I]) / LRest[I] * 40;
      if St > 1 then
          St := 1;
      { Strain is the only interesting number on a cloth: taut links go hot,
        slack ones stay blue, and the weave reads without any fill at all. }
      Col := Hsv(0.58 - 0.48 * St, 0.62 + 0.30 * St, 0.55 + 0.45 * St, 1.0);
      if LShear[I] then
          D.DrawLine(Vec2(Box[0, 0] + PX[LA[I]] * W, Box[0, 1] + PY[LA[I]] * H),
            Vec2(Box[0, 0] + PX[LB[I]] * W, Box[0, 1] + PY[LB[I]] * H),
            C(Col[0], Col[1], Col[2], 0.22), 0.9)
      else
          D.DrawLine(Vec2(Box[0, 0] + PX[LA[I]] * W, Box[0, 1] + PY[LA[I]] * H),
            Vec2(Box[0, 0] + PX[LB[I]] * W, Box[0, 1] + PY[LB[I]] * H),
            Col, 1.7);
    end;

  for I := 0 to Cols - 1 do
      D.FillEllipse(RectV2(Box[0, 0] + PX[I] * W - 2.2, Box[0, 1] + PY[I] * H - 2.2,
        Box[0, 0] + PX[I] * W + 2.2, Box[0, 1] + PY[I] * H + 2.2),
        C(1.0, 0.82, 0.36, 1.0));
end;

procedure TClothScene.DrawSag(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Npts: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Npts := Cols;
  if Npts > 32 then
      Npts := 32;
  for I := 0 to Npts - 1 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Sag[I] * 100);
    end;
  FChart.Data.RowCount := Npts;
  FChartRows := Npts;
  FChart.ClearReferences;

  Plot := RectV2(Box[0, 0] + 6, Box[0, 1] + 6, Box[1, 0] - 6, Box[1, 1] - 6);
  FChartOk := FChart.Render(D, Plot, ccmScreen);
  Inc(FChartRenders);
  if not FChartOk then
      FChartError := FChart.LastError
  else
      FChartError := '';

  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 6,
    Rc[1, 0] - Rc[0, 0] - 36,
    Format('%d links  /  %d relax passes  /  wind %.2f', [LinkCount, FIters, FWind]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the hem hangs lowest at the middle, and the curve moves with the wind instead of with the frame rate',
    10, MutedColor);
end;

procedure TClothScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  Need: Integer;
begin
  Need := Round(Ctx.LiveParam[0]);
  if Need < 12 then
      Need := 12;
  if Need > 32 then
      Need := 32;
  if Need <> Cols then
    begin
      Cols := Need;
      Rows := Round(Cols * 0.62);
      if Rows < 8 then
          Rows := 8;
      Build;
    end;
  FIters := Round(Ctx.LiveParam[1]);
  if FIters < 1 then
      FIters := 1;
  if FIters > 8 then
      FIters := 8;
  FWind := ClampF(Ctx.LiveParam[2], 0, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '308 VERLET', 'VERLET CLOTH',
    'a grid of points, four constraints each, and a pin row it can never escape',
    'Z.DRAWENGINE  /  VERLET + RELAXATION', 'CLOTH');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CLOTH',
    'blue is slack, amber is taut, and the faint diagonals are the shear links');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'SAG ACROSS',
    'how low each column of the hem hangs');

  D.Flush;

  Clock := TStopwatch.StartNew;
  StepCloth;
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawCloth(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawSag(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'LINK COUNT',
    Format('%d', [LinkCount]),
    Format('%dx%d points  /  structural plus shear', [Cols, Rows]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'SOLVE COST',
    Format('%.2f ms', [StepMs]),
    Format('%d passes  /  %.1f us per link pass',
    [FIters, StepMs * 1000 / Max(1, LinkCount * FIters)]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'STRAIN',
    Format('%.3f', [MaxStrain]),
    Format('mean %.4f  /  sag %.1f', [SumStrain / Max(1, LinkCount), AvgSag * 100]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + DrawMs]),
    Format('%.2f solve  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'more relax passes is a stiffer cloth, and the price is linear in links times passes',
    Format('%d links  /  %d passes  /  %.2f ms a frame',
    [LinkCount, FIters, StepMs + DrawMs]));
end;

function TClothScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: cloth:cols=%d rows=%d links=%d passes=%d wind=%.2f',
    [Cols, Rows, LinkCount, FIters, FWind]));
  ALog.Add(Format('report: cloth:strain max=%.4f mean=%.5f sag=%.4f',
    [MaxStrain, SumStrain / Max(1, LinkCount), AvgSag]));
  ALog.Add(Format('report: cloth:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if LinkCount < 8 then
    begin
      ALog.Add('report: cloth:fail the lattice was never built');
      Ok := False;
    end;
  if AvgSag <= 0.14 then
    begin
      ALog.Add('report: cloth:fail the cloth never moved off the pin row');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('report: cloth:fail the solve was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: cloth:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: cloth:state=ok')
  else
      ALog.Add('report: cloth:state=fail');
  Result := Ok;
end;

procedure TClothScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_308_ClothLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TClothScene.Create;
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

procedure T_308_ClothLabForm.FormShow(Sender: TObject);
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

procedure T_308_ClothLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_308_ClothLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_308_ClothLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_308_ClothLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_308_ClothLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_308_ClothLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_308_ClothLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_308_ClothLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_308_ClothLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_308_ClothLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_308_ClothLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_308_ClothLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
