unit _314_KMeansLabFrm;

{
  K MEANS CLUSTERS  (demo 314)
  ----------------------------

  Assign, average, repeat.  Convergence is monotone by construction.
  The page is the algorithm: the left cell is the partition, the right cell is
  the inertia, the cards carry the per point cost.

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
  TKMeansScene = class(TDemoScene)
  private
    PX, PY: array [0 .. 399] of Single;
    KX, KY, KCount, KHue: array [0 .. 7] of Single;
    K: Integer;
    N, FSteps: Integer;
    Assign: array [0 .. 399] of Integer;
    Inertia, PrevInertia: Double;
    Iter: Integer;
    Hist: array [0 .. 63] of Single;
    HistPos: Integer;
    StepMs, DrawMs: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Scatter;
    procedure SeedCentres;
    procedure Iterate;
    procedure DrawClusters(D: TDrawEngine; const Box: TDERect);
    procedure DrawInertia(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_314_KMeansLabForm = class(TForm)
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
    FScene: TKMeansScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _314_KMeansLabForm: T_314_KMeansLabForm;

implementation

{$R *.fmx}

constructor TKMeansScene.Create;
begin
  Meta.FileBase := '_314_KMeansLab';
  Meta.Title := 'K MEANS CLUSTERS';
  Meta.Subtitle :=
    'assign, average, repeat, and watch the inertia fall into a staircase';
  Meta.Description :=
    'hashed scatter -> nearest centre per point -> mean of each cluster -> inertia per iteration -> reassign when it stalls';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'POINTS', 60, 400, 260, '');
  SetLiveParamSpec(1, 'CLUSTERS', 2, 8, 5, '');
  SetLiveParamSpec(2, 'STEP', 1, 6, 2, '');

  PhaseCount := 1;
  N := 260;
  K := 5;
  FSteps := 2;
  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'INERTIA';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'inertia';

  Iter := 0;  Scatter;
  SeedCentres;
end;

destructor TKMeansScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TKMeansScene.Scatter;
var
  I: Integer;
  A, R, U: Single;
begin
  for I := 0 to N - 1 do
    begin
      A := HashF(I * 13 + 5) * 6.28318;
      U := HashF(I * 29 + 11);
      R := 0.06 + Sqrt(U) * 0.20;
      PX[I] := 0.5 + Cos(A) * R + (HashF(I * 7 + 3) - 0.5) * 0.09;
      PY[I] := 0.5 + Sin(A) * R * 0.85 + (HashF(I * 17 + 9) - 0.5) * 0.09;
    end;
end;

procedure TKMeansScene.SeedCentres;
var
  I: Integer;
begin
  for I := 0 to K - 1 do
    begin
      KX[I] := 0.18 + HashF(I * 31 + 7 + Iter) * 0.64;
      KY[I] := 0.18 + HashF(I * 43 + 13 + Iter) * 0.64;
      KCount[I] := 0;
      KHue[I] := I / K;
    end;
  Inertia := 0;
  PrevInertia := 0;
end;

{ One Lloyd step: every point takes the nearest centre, then every centre moves
  to the mean of the points that took it.  Nothing else changes, so the inertia
  can only fall, and the chart is that fall. }

procedure TKMeansScene.Iterate;
var
  I, C, J, Best: Integer;
  DX, DY, D2, BD: Single;
  SX, SY: array [0 .. 7] of Single;
begin
  Inertia := 0;
  for I := 0 to N - 1 do
    begin
      Best := 0;
      BD := 1.0e9;
      for J := 0 to K - 1 do
        begin
          DX := PX[I] - KX[J];
          DY := PY[I] - KY[J];
          D2 := DX * DX + DY * DY;
          if D2 < BD then
            begin
              BD := D2;
              Best := J;
            end;
        end;
      Assign[I] := Best;
      Inertia := Inertia + BD;
    end;

  for J := 0 to K - 1 do
    begin
      KCount[J] := 0;
      SX[J] := 0;
      SY[J] := 0;
    end;
  for I := 0 to N - 1 do
    begin
      C := Assign[I];
      KCount[C] := KCount[C] + 1;
      SX[C] := SX[C] + PX[I];
      SY[C] := SY[C] + PY[I];
    end;
  for J := 0 to K - 1 do
      if KCount[J] > 0 then
        begin
          KX[J] := SX[J] / KCount[J];
          KY[J] := SY[J] / KCount[J];
        end;

  Inc(Iter);
end;

procedure TKMeansScene.DrawClusters(D: TDrawEngine; const Box: TDERect);
var
  I, J: Integer;
  W, H, X, Y, CXc, CYc: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { The ties first, one faint line per point: on a page about assignment, the
    assignment itself should be visible and not inferred from colour alone. }
  for I := 0 to N - 1 do
    begin
      J := Assign[I];
      D.DrawLine(Vec2(Box[0, 0] + PX[I] * W, Box[0, 1] + PY[I] * H),
        Vec2(Box[0, 0] + KX[J] * W, Box[0, 1] + KY[J] * H),
        Hsv(KHue[J], 0.55, 0.85, 0.10), 1.0);
    end;

  for I := 0 to N - 1 do
    begin
      X := Box[0, 0] + PX[I] * W;
      Y := Box[0, 1] + PY[I] * H;
      D.FillEllipse(RectV2(X - 2.2, Y - 2.2, X + 2.2, Y + 2.2),
        Hsv(KHue[Assign[I]], 0.62, 0.95, 0.95));
    end;

  for J := 0 to K - 1 do
    begin
      CXc := Box[0, 0] + KX[J] * W;
      CYc := Box[0, 1] + KY[J] * H;
      D.FillEllipse(RectV2(CXc - 9, CYc - 9, CXc + 9, CYc + 9),
        Hsv(KHue[J], 0.35, 1.0, 0.20));
      D.FillEllipse(RectV2(CXc - 5, CYc - 5, CXc + 5, CYc + 5),
        Hsv(KHue[J], 0.25, 1.0, 1.0));
      D.FillEllipse(RectV2(CXc - 1.6, CYc - 1.6, CXc + 1.6, CYc + 1.6),
        C(0.05, 0.06, 0.09, 1.0));
    end;
end;

procedure TKMeansScene.DrawInertia(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, P: Integer;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 63 do
    begin
      P := (HistPos + I) mod 64;
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[P]);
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
    Format('iter %d  /  inertia %.4f  /  change %.5f',
    [Iter, Inertia, PrevInertia - Inertia]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'a flat step means the assignment stopped moving, which is the only stopping rule Lloyd needs',
    10, MutedColor);
end;

procedure TKMeansScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  KWant, S, I: Integer;
begin
  KWant := Round(Ctx.LiveParam[1]);
  if KWant < 2 then
      KWant := 2;
  if KWant > 8 then
      KWant := 8;
  N := Round(Ctx.LiveParam[0]);
  if N < 60 then
      N := 60;
  if N > 400 then
      N := 400;
  S := Round(Ctx.LiveParam[2]);
  if S < 1 then
      S := 1;
  if S > 6 then
      S := 6;

  if KWant <> K then
    begin
      K := KWant;
      Iter := 0;
      SeedCentres;
      for I := 0 to 63 do
          Hist[I] := 0;
      HistPos := 0;
      PrevInertia := 0;
    end;

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '314 K MEANS', 'K MEANS CLUSTERS',
    'assign, average, repeat, and watch the inertia fall into a staircase',
    'Z.DRAWENGINE  /  LLOYD ITERATION', 'CLUSTERS');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE PARTITION',
    'every point is coloured by its cluster and tied to the centre it chose');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'INERTIA',
    'sum of squared distances after each iteration');

  D.Flush;

  Clock := TStopwatch.StartNew;
  PrevInertia := Inertia;
  for I := 1 to S do
      Iterate;
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Hist[HistPos] := Inertia;
  HistPos := (HistPos + 1) mod 64;

  { Lloyd converges and then sits still, so the page nudges the centres once the
    change per step is small enough to be invisible on the chart. }
  if (PrevInertia > 0) and (Abs(PrevInertia - Inertia) < Inertia * 0.00002) then
    begin
      SeedCentres;
      Inc(Iter);
    end;

  Clock := TStopwatch.StartNew;
  DrawClusters(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawInertia(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'POINT COUNT',
    Format('%d', [N]),
    Format('%d clusters  /  no label anywhere', [K]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'SSE',
    Format('%.4f', [Inertia]),
    Format('sum of squares  /  mean %.5f', [Inertia / Max(1, N)]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'STEP COST',
    Format('%.2f ms', [StepMs]),
    Format('%d steps  /  %.2f us per point', [S, StepMs * 1000 / Max(1, N * S)]),
    AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + DrawMs]),
    Format('%.2f assign  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'k means always converges, and what it converges to depends on where the centres started',
    Format('%d points  /  %d clusters  /  iter %d', [N, K, Iter]));
end;

function TKMeansScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
  I, Seen: Integer;
  Used: array [0 .. 7] of Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: kmeans:points=%d clusters=%d iter=%d',
    [N, K, Iter]));
  ALog.Add(Format('report: kmeans:inertia=%.5f mean=%.6f',
    [Inertia, Inertia / Max(1, N)]));
  ALog.Add(Format('report: kmeans:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  for I := 0 to 7 do
      Used[I] := False;
  for I := 0 to N - 1 do
      Used[Assign[I]] := True;
  Seen := 0;
  for I := 0 to K - 1 do
      if Used[I] then
          Inc(Seen);

  if Iter < 1 then
    begin
      ALog.Add('report: kmeans:fail no iteration ever ran');
      Ok := False;
    end;
  if Inertia <= 0 then
    begin
      ALog.Add('report: kmeans:fail the inertia is zero, every point sits on a centre');
      Ok := False;
    end;
  if Seen < 2 then
    begin
      ALog.Add('report: kmeans:fail only one cluster got any points');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: kmeans:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: kmeans:state=ok')
  else
      ALog.Add('report: kmeans:state=fail');
  Result := Ok;
end;

procedure TKMeansScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_314_KMeansLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TKMeansScene.Create;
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

procedure T_314_KMeansLabForm.FormShow(Sender: TObject);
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

procedure T_314_KMeansLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_314_KMeansLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_314_KMeansLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_314_KMeansLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_314_KMeansLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_314_KMeansLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_314_KMeansLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_314_KMeansLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_314_KMeansLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_314_KMeansLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_314_KMeansLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_314_KMeansLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
