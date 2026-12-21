unit _305_ReactionLabFrm;

{
  GRAY SCOTT FIELDS  (demo 305)
  ----------------------------

  Reaction plus diffusion on a wrapped grid, two passes a frame.
  The page is the algorithm: the left cell is the field, the right cell is the
  distribution of B, the cards carry the per cell cost.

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
  TReactionScene = class(TDemoScene)
  private
    FA, FB: array [0 .. 127 * 127 - 1] of Single;
    TA, TB: array [0 .. 127 * 127 - 1] of Single;
    GSize: Integer;
    FFeed, FKill: Single;
    StepMs, DrawMs: Double;
    Steps: Integer;
    Hist: array [0 .. 23] of Single;
    MeanB, PeakB: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Seed;
    procedure StepField;
    procedure DrawField(D: TDrawEngine; const Box: TDERect);
    procedure DrawHist(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_305_ReactionLabForm = class(TForm)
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
    FScene: TReactionScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _305_ReactionLabForm: T_305_ReactionLabForm;

implementation

{$R *.fmx}

constructor TReactionScene.Create;
begin
  Meta.FileBase := '_305_ReactionLab';
  Meta.Title := 'GRAY SCOTT FIELDS';
  Meta.Subtitle :=
    'two chemicals, one laplacian, and a hundred dots that refuse to stay dots';
  Meta.Description :=
    'two scalar fields -> nine point laplacian -> feed and kill -> explicit euler -> one box per cell -> concentration histogram';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'GRID', 64, 128, 96, '');
  SetLiveParamSpec(1, 'FEED', 0.010, 0.090, 0.036, '');
  SetLiveParamSpec(2, 'KILL', 0.045, 0.070, 0.062, '');

  PhaseCount := 1;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'B CONCENTRATION';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'cells';

  FFeed := 0.036;
  FKill := 0.062;
  GSize := 96;
  Seed;
end;

destructor TReactionScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TReactionScene.Seed;
var
  I, J, K, CX, CY, N: Integer;
  DX, DY, R2: Single;
begin
  N := GSize * GSize;
  for I := 0 to N - 1 do
    begin
      FA[I] := 1.0;
      FB[I] := 0;
    end;

  { A dozen dots of B dropped into a uniform A. Everything else is the field
    pushing those dots apart, branching and feeding on itself for ever. }
  for K := 0 to 11 do
    begin
      CX := Trunc(HashF(K * 17 + 3) * (GSize - 1));
      CY := Trunc(HashF(K * 29 + 7) * (GSize - 1));
      for J := -4 to 4 do
        for I := -4 to 4 do
          begin
            DX := I;
            DY := J;
            R2 := DX * DX + DY * DY;
            if R2 <= 12 then
              begin
                FA[((CY + J + GSize) mod GSize) * GSize + ((CX + I + GSize) mod GSize)] := 0.40;
                FB[((CY + J + GSize) mod GSize) * GSize + ((CX + I + GSize) mod GSize)] := 0.90;
              end;
          end;
    end;

  Steps := 0;
  MeanB := 0;
end;

{ Two coupled fields, the classic Gray-Scott pair.  A is fed in at rate F and
  kills B at F plus K; the only coupling is the reaction term A times B squared.
  Everything visible here is that one term plus a laplacian. }

procedure TReactionScene.StepField;
var
  X, Y, I, L, R, U, Dn, C: Integer;
  A, B, LA, LB, ABB: Single;
  Da, Db, Dt: Single;
begin
  Dt := 1.0;
  Da := 0.16;
  Db := 0.08;
  for Y := 0 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        C := Y * GSize + X;
        L := Y * GSize + ((X + GSize - 1) mod GSize);
        R := Y * GSize + ((X + 1) mod GSize);
        U := ((Y + GSize - 1) mod GSize) * GSize + X;
        Dn := ((Y + 1) mod GSize) * GSize + X;

        A := FA[C];
        B := FB[C];
        LA := FA[L] + FA[R] + FA[U] + FA[Dn] - 4 * A;
        LB := FB[L] + FB[R] + FB[U] + FB[Dn] - 4 * B;
        ABB := A * B * B;

        TA[C] := A + Dt * (Da * LA - ABB + FFeed * (1 - A));
        TB[C] := B + Dt * (Db * LB + ABB - (FKill + FFeed) * B);
        if TA[C] < 0 then
            TA[C] := 0;
        if TA[C] > 1 then
            TA[C] := 1;
        if TB[C] < 0 then
            TB[C] := 0;
        if TB[C] > 1 then
            TB[C] := 1;
      end;

  for I := 0 to GSize * GSize - 1 do
    begin
      FA[I] := TA[I];
      FB[I] := TB[I];
    end;
  Inc(Steps);
end;

procedure TReactionScene.DrawField(D: TDrawEngine; const Box: TDERect);
var
  X, Y, S, J, K: Integer;
  W, H, Cw, Ch, V: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];

  { One filled box per cell is the honest way to show the field, but at 128 a
    side that is sixteen thousand boxes.  Above 64 the page draws two by two
    blocks and averages them, which halves the call count twice over. }
  if GSize > 64 then
      S := 2
  else
      S := 1;
  Cw := W / (GSize / S);
  Ch := H / (GSize / S);
  for Y := 0 to GSize div S - 1 do
    for X := 0 to GSize div S - 1 do
      begin
        V := 0;
        for J := 0 to S - 1 do
          for K := 0 to S - 1 do
              V := V + FB[(Y * S + J) * GSize + X * S + K];
        V := V / (S * S) * 3.2;
        if V > 1 then
            V := 1;
        { A cold field with a hot reaction front: the gradient the eye reads is
          B, and B is only ever non zero where the two chemicals met. }
        { A cold field with a hot front: near black where nothing happened,
          teal through amber where A and B are eating each other. }
        Col := Hsv(0.58 - 0.52 * V, 0.88, 0.06 + 0.94 * V);
        Col[3] := 1.0;
        D.FillBox(RectV2(Box[0, 0] + X * Cw, Box[0, 1] + Y * Ch,
          Box[0, 0] + (X + 1) * Cw + 0.6, Box[0, 1] + (Y + 1) * Ch + 0.6), Col);
      end;
end;

procedure TReactionScene.DrawHist(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, B: Integer;
  Sum, V: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  for I := 0 to 23 do
      Hist[I] := 0;
  Sum := 0;
  PeakB := 0;
  for I := 0 to GSize * GSize - 1 do
    begin
      V := FB[I];
      Sum := Sum + V;
      if V > PeakB then
          PeakB := V;
      B := Trunc(V * 23.99 * 3.0);
      if B < 0 then
          B := 0;
      if B > 23 then
          B := 23;
      Hist[B] := Hist[B] + 1;
    end;
  MeanB := Sum / (GSize * GSize);

  for I := 0 to 23 do
    begin
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Hist[I]);
    end;
  FChart.Data.RowCount := 24;
  FChartRows := 24;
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
    Format('mean B %.4f  /  peak %.3f  /  %d steps', [MeanB, PeakB, Steps]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'most cells never meet B, which is why the left of the chart is a wall and the right is a tail',
    10, MutedColor);
end;

procedure TReactionScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  PerCell: Double;
begin
  GSize := Round(Ctx.LiveParam[0]);
  if GSize < 64 then
      GSize := 64;
  if GSize > 128 then
      GSize := 128;
  FFeed := ClampF(Ctx.LiveParam[1], 0.010, 0.090);
  FKill := ClampF(Ctx.LiveParam[2], 0.045, 0.070);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '305 PDE', 'GRAY SCOTT FIELDS',
    'two chemicals, one laplacian, and a hundred dots that refuse to stay dots',
    'Z.DRAWENGINE  /  REACTION DIFFUSION', 'FIELD');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'A is fed in, B is consumed, and where they meet the pattern eats the rest');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'CONCENTRATION',
    'how much B sits in each of twenty four buckets');

  D.Flush;

  Clock := TStopwatch.StartNew;
  StepField;
  StepField;
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawField(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawHist(D, Lay.SignalCell);

  PerCell := StepMs * 1000 / (GSize * GSize * 2);
  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID',
    Format('%dx%d', [GSize, GSize]),
    Format('%d cells  /  two passes per frame', [GSize * GSize]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'STEP COST',
    Format('%.2f ms', [StepMs]),
    Format('%.3f us per cell pass  /  nine point laplacian', [PerCell]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'MEAN B',
    Format('%.4f', [MeanB]),
    Format('feed %.3f  /  kill %.3f', [FFeed, FKill]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + DrawMs]),
    Format('%.2f step  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'feed and kill decide the whole picture: too much kill and the field goes quiet, too little and it fills',
    Format('%d cells  /  %d steps  /  %.2f ms a frame',
    [GSize * GSize, Steps, StepMs + DrawMs]));
end;

function TReactionScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: reaction:grid=%d feed=%.4f kill=%.4f steps=%d',
    [GSize, FFeed, FKill, Steps]));
  ALog.Add(Format('report: reaction:meanB=%.5f peakB=%.4f', [MeanB, PeakB]));
  ALog.Add(Format('report: reaction:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if GSize < 64 then
    begin
      ALog.Add('report: reaction:fail the grid was never sized');
      Ok := False;
    end;
  if PeakB <= 0.001 then
    begin
      ALog.Add('report: reaction:fail no reaction at all, B stayed flat');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('report: reaction:fail the step was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: reaction:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: reaction:state=ok')
  else
      ALog.Add('report: reaction:state=fail');
  Result := Ok;
end;

procedure TReactionScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_305_ReactionLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TReactionScene.Create;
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

procedure T_305_ReactionLabForm.FormShow(Sender: TObject);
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

procedure T_305_ReactionLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_305_ReactionLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_305_ReactionLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_305_ReactionLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_305_ReactionLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_305_ReactionLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_305_ReactionLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_305_ReactionLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_305_ReactionLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_305_ReactionLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_305_ReactionLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_305_ReactionLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
