unit _299_FlowFieldLabFrm;

{
  CURL FLOW FIELD  (demo 299)
  ---------------------------

  Value noise -> curl -> Euler advection -> trail ring -> heat ramp.
  The page is the algorithm: the left cell is the particles, the right cell is
  the distribution of the field they are coloured by, and the cards carry the
  cost of one step, one queue and one flush.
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
  { One advected particle: where it is, how fast the field is pushing it, and
    the last five positions it passed, so the picture is a set of short trails
    instead of a set of dots. }
  TFlowParticle = record
    X, Y: Single;
    Mag: Single;
    Trail: array [0 .. 4] of TVec2;
    Head: Integer;
  end;

  TFlowFieldScene = class(TDemoScene)
  private
    P: array [0 .. 2999] of TFlowParticle;
    Live: Integer;
    FZoom, FSpeed: Single;
    SampleCount: Integer;
    LastTime: Double;
    Hist: array [0 .. 15] of Single;
    AvgMag, P95Mag, StepMs, SubmitMs, FlushMs: Double;
    TrailSegs: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Spawn;
    procedure Step(const Ctx: TDemoContext);
    procedure DrawField(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_299_FlowFieldLabForm = class(TForm)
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
    FScene: TFlowFieldScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _299_FlowFieldLabForm: T_299_FlowFieldLabForm;

implementation

{$R *.fmx}

constructor TFlowFieldScene.Create;
var
  I: Integer;
begin
  Meta.FileBase := '_299_FlowFieldLab';
  Meta.Title := 'CURL FLOW FIELD';
  Meta.Subtitle :=
    'up to three thousand particles advected through the curl of a value noise field';
  Meta.Description :=
    'fbm value noise -> angle field -> euler advection per frame -> five point trail ring per particle -> heat ramp on field magnitude';
  inherited Create(Meta);

  SetLiveParamSpec(0, 'PARTICLES', 200, 3000, 1200, '');
  SetLiveParamSpec(1, 'FIELD ZOOM', 0.4, 4.0, 1.4, 'x');
  SetLiveParamSpec(2, 'FLOW SPEED', 0.2, 3.0, 1.0, 'x');
  PhaseCount := 1;

  for I := 0 to 2999 do
    begin
      P[I].X := 0;
      P[I].Y := 0;
      P[I].Mag := 0;
      P[I].Head := 0;
    end;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'MAGNITUDE HISTOGRAM';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=false;linewidth=2.2;marker=none').Name := 'particles';

  FZoom := 1.4;
  FSpeed := 1.0;
  Spawn;
end;

destructor TFlowFieldScene.Destroy;
begin
  FChart.Free;
  FChart := nil;
  inherited Destroy;
end;

{ Every particle starts on a hash lattice, so two runs of the same exe show the
  same field at the same clock and a capture is comparable with a live frame. }

procedure TFlowFieldScene.Spawn;
var
  I, J: Integer;
begin
  for I := 0 to 2999 do
    begin
      P[I].X := HashF(I, 11);
      P[I].Y := HashF(I, 23);
      P[I].Mag := 0.5;
      P[I].Head := 4;
      for J := 0 to 4 do
          P[I].Trail[J] := Vec2(P[I].X, P[I].Y);
    end;
  Live := 200;
end;

{ One Euler step per particle.  The field is fbm sampled at a zoomed position
  and stretched to a full turn, then turned again by the clock so the whole
  picture drifts instead of freezing into a still life.  The magnitude of the
  same fbm becomes the speed and, through the heat ramp, the colour. }

procedure TFlowFieldScene.Step(const Ctx: TDemoContext);
var
  I: Integer;
  DT, A, Mag: Single;
begin
  if LastTime <= 0 then
      DT := 1 / 60
  else
      DT := Ctx.Time - LastTime;
  if (DT <= 0) or (DT > 0.1) then
      DT := 1 / 60;

  for I := 0 to Live - 1 do
    begin
      A := Fbm(P[I].X * FZoom * 2.4 + 7.3, P[I].Y * FZoom * 2.4 - 3.1, 3) *
        9.4248 + Ctx.Time * 0.4;
      Mag := 0.15 + 1.15 * Fbm(P[I].X * FZoom * 1.3 - 9.1,
        P[I].Y * FZoom * 1.3 + 4.7, 2);

      P[I].X := P[I].X + Cos(A) * Mag * DT * 0.55 * FSpeed;
      P[I].Y := P[I].Y + Sin(A) * Mag * DT * 0.55 * FSpeed;
      if P[I].X < 0 then
          P[I].X := P[I].X + 1
      else if P[I].X > 1 then
          P[I].X := P[I].X - 1;
      if P[I].Y < 0 then
          P[I].Y := P[I].Y + 1
      else if P[I].Y > 1 then
          P[I].Y := P[I].Y - 1;

      P[I].Mag := Mag;
      P[I].Head := (P[I].Head + 1) mod 5;
      P[I].Trail[P[I].Head] := Vec2(P[I].X, P[I].Y);
    end;

  LastTime := Ctx.Time;
end;

procedure TFlowFieldScene.DrawField(D: TDrawEngine; const Box: TDERect);
var
  I, J, K0, K1: Integer;
  W, H, X, Y, AX, AY, BX, BY: Single;
  Col: TDEColor;
  Segs: Integer;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Segs := 0;

  for I := 0 to Live - 1 do
    begin
      Col := Heat(P[I].Mag / 1.3);

      { The ring is walked from the oldest sample to the head, one segment at a
        time.  A jump wider than a quarter of the field is not a move, it is the
        particle crossing the seam, and joining those two points would paint a
        ruled line across the whole page: the seam segment is dropped instead,
        which is why the picture reads as a field and not as a grid. }
      for J := 0 to 3 do
        begin
          K0 := (P[I].Head + 1 + J) mod 5;
          K1 := (P[I].Head + 2 + J) mod 5;
          AX := P[I].Trail[K0][0];
          AY := P[I].Trail[K0][1];
          BX := P[I].Trail[K1][0];
          BY := P[I].Trail[K1][1];
          if (Abs(BX - AX) > 0.25) or (Abs(BY - AY) > 0.25) then
              Continue;
          D.DrawLine(Vec2(Box[0, 0] + AX * W, Box[0, 1] + AY * H),
            Vec2(Box[0, 0] + BX * W, Box[0, 1] + BY * H), Col, 1.2);
          Inc(Segs);
        end;

      X := Box[0, 0] + P[I].X * W;
      Y := Box[0, 1] + P[I].Y * H;
      D.FillEllipse(RectV2(X - 1.2, Y - 1.2, X + 1.2, Y + 1.2), Col);
    end;
  TrailSegs := Segs;
end;

procedure TFlowFieldScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B, M: Integer;
  Sum, S2, Sd: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 15 do
      Hist[I] := 0;
  M := 0;
  Sum := 0;
  S2 := 0;
  for I := 0 to Live - 1 do
    begin
      B := Trunc(P[I].Mag / 1.3 * 15.99);
      if B < 0 then
          B := 0;
      if B > 15 then
          B := 15;
      Hist[B] := Hist[B] + 1;
      Sum := Sum + P[I].Mag;
      S2 := S2 + P[I].Mag * P[I].Mag;
    end;
  if Live > 0 then
      AvgMag := Sum / Live
  else
      AvgMag := 0;
  if Live > 1 then
      Sd := Sqrt(Max(0, S2 / Live - AvgMag * AvgMag))
  else
      Sd := 0;
  P95Mag := AvgMag + 1.65 * Sd;

  for I := 0 to 15 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[I]);
    end;
  FChart.Data.RowCount := 16;
  FChartRows := 16;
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
    Format('mean %.3f  /  p95 %.3f  /  %d particles in 16 bins',
    [AvgMag, P95Mag, Live]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the ramp on the trails is this histogram: colour and reading are the same number',
    10, MutedColor);
end;

procedure TFlowFieldScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  Live := Round(Ctx.LiveParam[0]);
  if Live < 200 then
      Live := 200;
  if Live > 3000 then
      Live := 3000;
  FZoom := ClampF(Ctx.LiveParam[1], 0.4, 4.0);
  FSpeed := ClampF(Ctx.LiveParam[2], 0.2, 3.0);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '299 FLOW', 'CURL FLOW FIELD',
    'value noise, a curl of it, and a thousand short walks through the result',
    'Z.DRAWENGINE  /  NOISE + EULER ADVECTION', 'ADVECT');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'ADVECTED PARTICLES',
    'each streak is the last five samples of one particle: direction comes from the field, colour from its magnitude');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'FIELD MAGNITUDE',
    'the distribution of the field the trails are coloured by');

  D.Flush;

  Clock := TStopwatch.StartNew;
  Step(Ctx);
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawField(D, Box);
  SubmitMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  D.Flush;
  FlushMs := Clock.Elapsed.TotalMilliseconds;

  DrawHist(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'SWARM SIZE',
    Format('%d', [Live]),
    Format('%.2f ms advect  +  %.2f ms queue', [StepMs, SubmitMs]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'MEAN FIELD',
    Format('%.3f', [AvgMag]),
    Format('p95 %.3f  /  zoom %.1fx  /  speed %.1fx', [P95Mag, FZoom, FSpeed]),
    GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'TRAIL COST',
    Format('%.2f ms', [SubmitMs + FlushMs]),
    Format('%d drawn segments  /  %.2f ms flush',
    [TrailSegs, FlushMs]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + SubmitMs + FlushMs]),
    Format('%d frames  /  advect + queue + flush', [SampleCount + 1]), PinkColor);

  DrawFooter(D, Ctx,
    'the field is sampled, not stored: nothing here is a texture, every streak is four thin lines',
    Format('%d particles  /  %.2f ms frame  /  step %.2f  queue %.2f  flush %.2f',
    [Live, StepMs + SubmitMs + FlushMs, StepMs, SubmitMs, FlushMs]));

  Inc(SampleCount);
end;

function TFlowFieldScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: flow:particles live=%d zoom=%.2f speed=%.2f frames=%d',
    [Live, FZoom, FSpeed, SampleCount]));
  ALog.Add(Format('report: flow:field mean=%.4f p95=%.4f', [AvgMag, P95Mag]));
  ALog.Add(Format('report: flow:time step=%.3f queue=%.3f flush=%.3f',
    [StepMs, SubmitMs, FlushMs]));
  ALog.Add(Format('report: flow:trails segments=%d', [TrailSegs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if Live < 200 then
    begin
      ALog.Add('report: flow:fail fewer than two hundred particles');
      Ok := False;
    end;
  if AvgMag < 0.2 then
    begin
      ALog.Add(Format('report: flow:fail the field is nearly still (mean %.3f)', [AvgMag]));
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('report: flow:fail the advection was never measured');
      Ok := False;
    end;
  if FlushMs <= 0 then
    begin
      ALog.Add('report: flow:fail the flush was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: flow:fail the chart did not render');
      Ok := False;
    end;

  if Ok then
      ALog.Add('report: flow:state=ok')
  else
      ALog.Add('report: flow:state=fail');
  Result := Ok;
end;

procedure TFlowFieldScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_299_FlowFieldLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TFlowFieldScene.Create;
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

procedure T_299_FlowFieldLabForm.FormShow(Sender: TObject);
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

procedure T_299_FlowFieldLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_299_FlowFieldLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_299_FlowFieldLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_299_FlowFieldLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_299_FlowFieldLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_299_FlowFieldLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_299_FlowFieldLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_299_FlowFieldLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_299_FlowFieldLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_299_FlowFieldLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_299_FlowFieldLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_299_FlowFieldLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
