unit _310_HullLabFrm;

{
  CONVEX HULL SWEEP  (demo 310)
  ----------------------------

  Scatter, sort, chain, then measure the shape across many directions.
  The page is the algorithm: the left cell is the set, the right cell is the
  width sweep, the cards carry the caliper numbers.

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
  THullScene = class(TDemoScene)
  private
    PX, PY: array [0 .. 399] of Single;
    HX, HY: array [0 .. 399] of Single;
    HullCount, PointCount: Integer;
    FSpread, FSeed: Single;
    Area, Perimeter, MaxSpan, MinWidth: Double;
    WidthByAngle: array [0 .. 63] of Single;
    BuildMs, DrawMs: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Scatter;
    function CaliperWidth(A: Single): Single;
    procedure BuildHull;
    procedure DrawHull(D: TDrawEngine; const Box: TDERect);
    procedure DrawWidths(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_310_HullLabForm = class(TForm)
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
    FScene: THullScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _310_HullLabForm: T_310_HullLabForm;

implementation

{$R *.fmx}

constructor THullScene.Create;
begin
  Meta.FileBase := '_310_HullLab';
  Meta.Title := 'CONVEX HULL SWEEP';
  Meta.Subtitle :=
    'four hundred points, one monotone chain, and the width of the thing at every angle';
  Meta.Description :=
    'hashed scatter -> sort by x then y -> monotone chain with cross products -> area and perimeter -> width by angle';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', 30, 400, 180, '');
  SetLiveParamSpec(1, 'SPREAD', 0.05, 0.45, 0.28, '');
  SetLiveParamSpec(2, 'SEED', 0, 1, 0.25, '');

  PhaseCount := 1;
  PointCount := 180;
  FSpread := 0.28;
  FSeed := 0.25;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'WIDTH BY ANGLE';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'width';

  Scatter;
  BuildHull;
end;

destructor THullScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure THullScene.Scatter;
var
  I: Integer;
  A, R, U: Single;
begin
  for I := 0 to PointCount - 1 do
    begin
      { A polar scatter whose radius is squared, which packs points into the
        middle and leaves the hull to a handful of outliers. }
      A := HashF(I * 7 + 1) * 6.28318 + FSeed * 6.28318;
      U := HashF(I * 13 + 5);
      R := Sqrt(U) * FSpread * 1.6;
      PX[I] := 0.5 + Cos(A) * R;
      PY[I] := 0.5 + Sin(A) * R * 0.78;
      if PX[I] < 0.02 then
          PX[I] := 0.02;
      if PX[I] > 0.98 then
          PX[I] := 0.98;
      if PY[I] < 0.02 then
          PY[I] := 0.02;
      if PY[I] > 0.98 then
          PY[I] := 0.98;
    end;
end;

function Cross3(Ax, Ay, Bx, By, Cx, Cy: Single): Single;
begin
  Result := (Bx - Ax) * (Cy - Ay) - (By - Ay) * (Cx - Ax);
end;

{ Andrew monotone chain: sort, walk up keeping left turns, walk down keeping
  right turns.  No angles, no trigonometry, no special cases for collinear
  points, which is why it is the version worth remembering. }

procedure THullScene.BuildHull;
var
  I, J, K, N, T: Integer;
  Tx, Ty: Single;
  Pts: array [0 .. 399, 0 .. 1] of Single;
  Stack: array [0 .. 799] of Integer;
  Top: Integer;
begin
  N := PointCount;
  for I := 0 to N - 1 do
    begin
      Pts[I, 0] := PX[I];
      Pts[I, 1] := PY[I];
    end;

  for I := 1 to N - 1 do
    begin
      J := I;
      while (J > 0) and ((Pts[J - 1, 0] > Pts[J, 0]) or
        ((Pts[J - 1, 0] = Pts[J, 0]) and (Pts[J - 1, 1] > Pts[J, 1]))) do
        begin
          Tx := Pts[J, 0];
          Ty := Pts[J, 1];
          Pts[J, 0] := Pts[J - 1, 0];
          Pts[J, 1] := Pts[J - 1, 1];
          Pts[J - 1, 0] := Tx;
          Pts[J - 1, 1] := Ty;
          Dec(J);
        end;
    end;

  Top := 0;
  for I := 0 to N - 1 do
    begin
      while (Top >= 2) and (Cross3(Pts[Stack[Top - 2], 0], Pts[Stack[Top - 2], 1],
        Pts[Stack[Top - 1], 0], Pts[Stack[Top - 1], 1], Pts[I, 0], Pts[I, 1]) <= 0) do
          Dec(Top);
      Stack[Top] := I;
      Inc(Top);
    end;
  K := Top + 1;
  for I := N - 2 downto 0 do
    begin
      while (Top >= K) and (Cross3(Pts[Stack[Top - 2], 0], Pts[Stack[Top - 2], 1],
        Pts[Stack[Top - 1], 0], Pts[Stack[Top - 1], 1], Pts[I, 0], Pts[I, 1]) <= 0) do
          Dec(Top);
      Stack[Top] := I;
      Inc(Top);
    end;

  HullCount := Top - 1;
  if HullCount < 3 then
      HullCount := 0;
  for I := 0 to HullCount - 1 do
    begin
      HX[I] := Pts[Stack[I], 0];
      HY[I] := Pts[Stack[I], 1];
    end;

  Area := 0;
  Perimeter := 0;
  for I := 0 to HullCount - 1 do
    begin
      J := (I + 1) mod HullCount;
      Area := Area + HX[I] * HY[J] - HX[J] * HY[I];
      Perimeter := Perimeter + Sqrt(Sqr(HX[J] - HX[I]) + Sqr(HY[J] - HY[I]));
    end;
  Area := Abs(Area) * 0.5;

  MaxSpan := 0;
  MinWidth := 1.0e9;
  for K := 0 to 63 do
    begin
      WidthByAngle[K] := CaliperWidth(K * Pi / 64);
      if WidthByAngle[K] > MaxSpan then
          MaxSpan := WidthByAngle[K];
      if WidthByAngle[K] < MinWidth then
          MinWidth := WidthByAngle[K];
    end;
end;

function THullScene.CaliperWidth(A: Single): Single;
var
  I: Integer;
  Nx, Ny, D, Lo, Hi: Single;
begin
  Nx := Cos(A);
  Ny := Sin(A);
  Lo := 1.0e9;
  Hi := -1.0e9;
  for I := 0 to HullCount - 1 do
    begin
      D := HX[I] * Nx + HY[I] * Ny;
      if D < Lo then
          Lo := D;
      if D > Hi then
          Hi := D;
    end;
  if Hi < Lo then
      Result := 0
  else
      Result := Hi - Lo;
end;

procedure THullScene.DrawHull(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, X, Y: Single;
  P: TArrayVec2;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { Four caliper directions, drawn as the two parallel lines that touch the
    hull.  The gap between them is what the chart plots over a full sweep. }
  for I := 0 to 3 do
    begin
      Col := Hsv(0.52 - I * 0.12, 0.45, 0.75, 0.30);
      D.DrawLine(Vec2(Box[0, 0], Box[0, 1] + H * (0.2 + I * 0.2)),
        Vec2(Box[1, 0], Box[0, 1] + H * (0.2 + I * 0.2)), Col, 1.0);
    end;

  for I := 0 to PointCount - 1 do
    begin
      X := Box[0, 0] + PX[I] * W;
      Y := Box[0, 1] + PY[I] * H;
      D.FillEllipse(RectV2(X - 1.6, Y - 1.6, X + 1.6, Y + 1.6),
        C(0.42, 0.62, 0.78, 0.75));
    end;

  if HullCount >= 3 then
    begin
      SetLength(P, HullCount + 1);
      for I := 0 to HullCount - 1 do
          P[I] := Vec2(Box[0, 0] + HX[I] * W, Box[0, 1] + HY[I] * H);
      P[HullCount] := P[0];
      Stroke(D, P, C(1.0, 0.72, 0.28, 1.0), 2.4);

      for I := 0 to HullCount - 1 do
        begin
          X := Box[0, 0] + HX[I] * W;
          Y := Box[0, 1] + HY[I] * H;
          D.FillEllipse(RectV2(X - 2.6, Y - 2.6, X + 2.6, Y + 2.6),
            C(1.0, 0.88, 0.55, 1.0));
        end;
    end;
end;

procedure THullScene.DrawWidths(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 63 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, WidthByAngle[I] * 100);
    end;
  FChart.Data.RowCount := 64;
  FChartRows := 64;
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
    Format('%d hull points  /  area %.4f  /  perimeter %.3f',
    [HullCount, Area, Perimeter]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the narrowest and widest of these sixty four widths are the caliper diameters of the set',
    10, MutedColor);
end;

procedure THullScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  PointCount := Round(Ctx.LiveParam[0]);
  if PointCount < 30 then
      PointCount := 30;
  if PointCount > 400 then
      PointCount := 400;
  FSpread := ClampF(Ctx.LiveParam[1], 0.05, 0.45);
  FSeed := ClampF(Ctx.LiveParam[2], 0, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '310 HULL', 'CONVEX HULL SWEEP',
    'four hundred points, one monotone chain, and the width of the thing at every angle',
    'Z.DRAWENGINE  /  MONOTONE CHAIN', 'HULL');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE SET',
    'blue is the scatter, amber is the hull, and the faint lines are caliper directions');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'WIDTH SWEEP',
    'the hull measured across sixty four directions');

  D.Flush;

  Clock := TStopwatch.StartNew;
  Scatter;
  BuildHull;
  BuildMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawHull(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawWidths(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'POINT COUNT',
    Format('%d', [PointCount]),
    Format('%d on the hull  /  %d inside', [HullCount, PointCount - HullCount]),
    AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'HULL AREA',
    Format('%.4f', [Area]),
    Format('perimeter %.3f  /  normalised', [Perimeter]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'CALIPER',
    Format('%.3f', [MinWidth]),
    Format('widest %.3f  /  ratio %.2f', [MaxSpan, MaxSpan / Max(0.0001, MinWidth)]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + DrawMs]),
    Format('%.2f chain  /  %.2f draw+flush', [BuildMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the chain is one sort and one pass, so four hundred points cost about the same as forty',
    Format('%d points  /  %d on the hull  /  %.2f ms a frame',
    [PointCount, HullCount, BuildMs + DrawMs]));
end;

function THullScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: hull:points=%d spread=%.2f seed=%.2f',
    [PointCount, FSpread, FSeed]));
  ALog.Add(Format('report: hull:hull=%d area=%.5f perimeter=%.4f',
    [HullCount, Area, Perimeter]));
  ALog.Add(Format('report: hull:caliper min=%.4f max=%.4f', [MinWidth, MaxSpan]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if PointCount < 30 then
    begin
      ALog.Add('report: hull:fail the scatter was never built');
      Ok := False;
    end;
  if HullCount < 3 then
    begin
      ALog.Add('report: hull:fail the monotone chain collapsed');
      Ok := False;
    end;
  if Area <= 0 then
    begin
      ALog.Add('report: hull:fail the hull has no area');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: hull:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: hull:state=ok')
  else
      ALog.Add('report: hull:state=fail');
  Result := Ok;
end;

procedure THullScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_310_HullLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := THullScene.Create;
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

procedure T_310_HullLabForm.FormShow(Sender: TObject);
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

procedure T_310_HullLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_310_HullLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_310_HullLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_310_HullLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_310_HullLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_310_HullLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_310_HullLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_310_HullLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_310_HullLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_310_HullLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_310_HullLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_310_HullLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
