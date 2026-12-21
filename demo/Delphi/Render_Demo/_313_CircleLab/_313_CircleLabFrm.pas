unit _313_CircleLabFrm;

{
  SMALLEST ENCLOSING CIRCLE  (demo 313)
  ------------------------------------

  Support, rescan, support again.  Three passes and done.
  The page is the algorithm: the left cell is the circle, the right cell is
  its radius over prefixes, the cards carry the test count.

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
  TCircleScene = class(TDemoScene)
  private
    PX, PY: array [0 .. 399] of Single;
    PointCount: Integer;
    FSpread, FSeed: Single;
    CX, CY, CR: Single;
    Support: array [0 .. 2] of Integer;
    SupportCount: Integer;
    Grow: array [0 .. 63] of Single;
    BuildMs, DrawMs: Double;
    Tests: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Scatter;
    function Inside(AX, AY: Single): Boolean;
    procedure From2(A, B: Integer);
    function From3(A, B, C: Integer): Boolean;
    procedure BuildCircle;
    procedure DrawCircle(D: TDrawEngine; const Box: TDERect);
    procedure DrawGrow(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_313_CircleLabForm = class(TForm)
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
    FScene: TCircleScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _313_CircleLabForm: T_313_CircleLabForm;

implementation

{$R *.fmx}

constructor TCircleScene.Create;
begin
  Meta.FileBase := '_313_CircleLab';
  Meta.Title := 'SMALLEST ENCLOSING CIRCLE';
  Meta.Subtitle :=
    'three points at a time, and a circle that can never shrink again';
  Meta.Description :=
    'hashed scatter -> incremental support -> circumcircle of two or three -> radius per prefix -> running growth';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', 20, 400, 220, '');
  SetLiveParamSpec(1, 'SPREAD', 0.05, 0.45, 0.26, '');
  SetLiveParamSpec(2, 'SEED', 0, 1, 0.42, '');

  PhaseCount := 1;
  PointCount := 220;
  FSpread := 0.26;
  FSeed := 0.42;
  SupportCount := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'RADIUS BY PREFIX';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'radius';

  Scatter;
  BuildCircle;
end;

destructor TCircleScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TCircleScene.Scatter;
var
  I: Integer;
  A, R, U: Single;
begin
  for I := 0 to PointCount - 1 do
    begin
      A := HashF(I * 11 + 3) * 6.28318 + FSeed * 6.28318;
      U := HashF(I * 19 + 7);
      R := Sqrt(U) * FSpread * 1.7;
      PX[I] := 0.5 + Cos(A) * R;
      PY[I] := 0.5 + Sin(A) * R * 0.82;
    end;
end;

function TCircleScene.Inside(AX, AY: Single): Boolean;
begin
  Result := Sqr(AX - CX) + Sqr(AY - CY) <= Sqr(CR) + 0.0000005;
end;

procedure TCircleScene.From2(A, B: Integer);
begin
  CX := (PX[A] + PX[B]) * 0.5;
  CY := (PY[A] + PY[B]) * 0.5;
  CR := Sqrt(Sqr(PX[A] - PX[B]) + Sqr(PY[A] - PY[B])) * 0.5;
  Support[0] := A;
  Support[1] := B;
  SupportCount := 2;
end;

function TCircleScene.From3(A, B, C: Integer): Boolean;
var
  AX, AY, BX, BY, DX, DY, E, F, G, D: Single;
begin
  AX := PX[A];
  AY := PY[A];
  BX := PX[B] - AX;
  BY := PY[B] - AY;
  DX := PX[C] - AX;
  DY := PY[C] - AY;
  D := 2 * (BX * DY - BY * DX);
  if Abs(D) < 0.0000001 then
    begin
      { Collinear support: the circle is the widest of the three pairs. }
      From2(A, B);
      if not Inside(PX[C], PY[C]) then
          From2(A, C);
      Result := False;
      Exit;
    end;
  E := Sqr(BX) + Sqr(BY);
  F := Sqr(DX) + Sqr(DY);
  G := BX * F - DX * E;
  CX := AX + (DY * E - BY * F) / D;
  CY := AY + (BX * F - DX * E) / D;
  if Abs(CX) > 1.0e6 then
      CX := AX;
  CR := Sqrt(Sqr(CX - AX) + Sqr(CY - AY));
  Support[0] := A;
  Support[1] := B;
  Support[2] := C;
  SupportCount := 3;
  if (CX <> CX) or (CY <> CY) or (CR <> CR) then
    begin
      From2(A, B);
      Result := False;
    end
  else
      Result := True;
end;

{ Incremental Welzl: take the points in order, and whenever one falls outside
  the circle it becomes part of the support, which forces a second and then a
  third pass over the points before it.  The circle only ever grows, so the
  final radius is the smallest one that holds every point. }

procedure TCircleScene.BuildCircle;
var
  I, J, K, Step, Filled: Integer;
begin
  CX := PX[0];
  CY := PY[0];
  CR := 0;
  SupportCount := 1;
  Support[0] := 0;
  Tests := 0;
  Step := PointCount div 64;
  if Step < 1 then
      Step := 1;
  Filled := 0;

  for I := 1 to PointCount - 1 do
    begin
      Inc(Tests);
      if not Inside(PX[I], PY[I]) then
        begin
          From2(I, 0);
          for J := 0 to I - 1 do
            begin
              Inc(Tests);
              if not Inside(PX[J], PY[J]) then
                begin
                  From2(I, J);
                  for K := 0 to J - 1 do
                    begin
                      Inc(Tests);
                      if not Inside(PX[K], PY[K]) then
                          From3(I, J, K);
                    end;
                end;
            end;
        end;

      { The radius is sampled as the loop runs, which is the only way to plot a
        curve that can only step up: it is the state of the same search. }
      if (I mod Step = 0) and (Filled < 64) then
        begin
          Grow[Filled] := CR;
          Inc(Filled);
        end;
    end;
  while Filled < 64 do
    begin
      Grow[Filled] := CR;
      Inc(Filled);
    end;
end;

procedure TCircleScene.DrawCircle(D: TDrawEngine; const Box: TDERect);
var
  I, J: Integer;
  W, H, Sx, Sy, Ox, Oy, A, X, Y: Single;
  P: TArrayVec2;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { One scale for both axes, or the smallest circle comes out as an ellipse and
    the page lies about its own title.  The field is square, centred. }
  if W < H then
      Sx := W * 0.94
  else
      Sx := H * 0.94;
  Sy := Sx;
  Ox := Box[0, 0] + (W - Sx) * 0.5;
  Oy := Box[0, 1] + (H - Sy) * 0.5;

  for I := 0 to PointCount - 1 do
    begin
      X := Ox + PX[I] * Sx;
      Y := Oy + PY[I] * Sy;
      D.FillEllipse(RectV2(X - 1.7, Y - 1.7, X + 1.7, Y + 1.7),
        C(0.40, 0.58, 0.76, 0.8));
    end;

  { The circle is a stroke of ninety six chords: the engine has no arc, and a
    polygon of chords is exactly what a circle is at this size. }
  SetLength(P, 97);
  for I := 0 to 96 do
    begin
      A := I / 96 * 6.28318;
      P[I] := Vec2(Ox + CX * Sx + Cos(A) * CR * Sx,
        Oy + CY * Sy + Sin(A) * CR * Sy);
    end;
  Stroke(D, P, C(1.0, 0.74, 0.30, 1.0), 2.6);

  for I := 0 to SupportCount - 1 do
    begin
      J := Support[I];
      X := Ox + PX[J] * Sx;
      Y := Oy + PY[J] * Sy;
      D.FillEllipse(RectV2(X - 5, Y - 5, X + 5, Y + 5), C(1.0, 0.95, 0.72, 1.0));
    end;

  X := Ox + CX * Sx;
  Y := Oy + CY * Sy;
  D.FillEllipse(RectV2(X - 2.4, Y - 2.4, X + 2.4, Y + 2.4), C(1.0, 0.35, 0.45, 1.0));
end;

procedure TCircleScene.DrawGrow(D: TDrawEngine; const Rc: TDERect);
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
      FChart.Data.SetNumber('n', I, Grow[I] * 100);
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
    Format('radius %.4f  /  support %d  /  %d point tests', [CR, SupportCount, Tests]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the radius never falls: each prefix of the point order can only push the circle out',
    10, MutedColor);
end;

procedure TCircleScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  PointCount := Round(Ctx.LiveParam[0]);
  if PointCount < 20 then
      PointCount := 20;
  if PointCount > 400 then
      PointCount := 400;
  FSpread := ClampF(Ctx.LiveParam[1], 0.05, 0.45);
  FSeed := ClampF(Ctx.LiveParam[2], 0, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '313 CIRCLE', 'SMALLEST ENCLOSING CIRCLE',
    'three points at a time, and a circle that can never shrink again',
    'Z.DRAWENGINE  /  INCREMENTAL SUPPORT', 'BOUNDS');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE CIRCLE',
    'pale points are the support, and the red dot is the centre it forces');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'RADIUS GROWTH',
    'one radius per prefix of the point order');

  D.Flush;

  Clock := TStopwatch.StartNew;
  Scatter;
  BuildCircle;
  BuildMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawCircle(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawGrow(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'POINT COUNT',
    Format('%d', [PointCount]),
    Format('support %d  /  a circle needs three at most', [SupportCount]),
    AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'RADIUS',
    Format('%.4f', [CR]),
    Format('centre %.3f %.3f  /  normalised', [CX, CY]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'BUILD COST',
    Format('%.2f ms', [BuildMs]),
    Format('%d tests  /  %.2f us per test', [Tests, BuildMs * 1000 / Max(1, Tests)]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [BuildMs + DrawMs]),
    Format('%.2f build  /  %.2f draw+flush', [BuildMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the third pass is the expensive one, which is why a good order keeps the support small',
    Format('%d points  /  %d tests  /  %.2f ms a frame',
    [PointCount, Tests, BuildMs + DrawMs]));
end;

function TCircleScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I: Integer;
begin
  Ok := True;
  ALog.Add(Format('report: circle:points=%d spread=%.2f seed=%.2f',
    [PointCount, FSpread, FSeed]));
  ALog.Add(Format('report: circle:radius=%.5f centre=%.4f,%.4f support=%d',
    [CR, CX, CY, SupportCount]));
  ALog.Add(Format('report: circle:tests=%d time=%.3f draw=%.3f',
    [Tests, BuildMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if PointCount < 20 then
    begin
      ALog.Add('report: circle:fail the scatter was never built');
      Ok := False;
    end;
  if CR <= 0 then
    begin
      ALog.Add('report: circle:fail the circle has no radius');
      Ok := False;
    end;
  for I := 0 to PointCount - 1 do
    if not Inside(PX[I], PY[I]) then
      begin
        ALog.Add(Format('report: circle:fail point %d sits outside the circle', [I]));
        Ok := False;
        Break;
      end;
  if not FChartOk then
    begin
      ALog.Add('report: circle:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: circle:state=ok')
  else
      ALog.Add('report: circle:state=fail');
  Result := Ok;
end;

procedure TCircleScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_313_CircleLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TCircleScene.Create;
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

procedure T_313_CircleLabForm.FormShow(Sender: TObject);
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

procedure T_313_CircleLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_313_CircleLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_313_CircleLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_313_CircleLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_313_CircleLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_313_CircleLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_313_CircleLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_313_CircleLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_313_CircleLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_313_CircleLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_313_CircleLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_313_CircleLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
