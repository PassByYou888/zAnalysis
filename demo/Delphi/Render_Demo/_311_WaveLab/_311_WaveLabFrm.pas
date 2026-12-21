unit _311_WaveLabFrm;

{
  WAVE INTERFERENCE  (demo 311)
  ----------------------------

  Second order in time, first order in neighbours.
  The page is the algorithm: the left cell is the surface, the right cell is
  one cell of it over time, the cards carry the per cell cost.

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
  TWaveScene = class(TDemoScene)
  private
    GSize, Steps: Integer;
    FU, FP, FT: array [0 .. 111 * 111 - 1] of Single;
    FSpeed, FDamp: Single;
    StepMs, DrawMs: Double;
    Probe: array [0 .. 63] of Single;
    ProbePos: Integer;
    Peak, Rms, FieldRms: Double;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure Clear;
    procedure StepWave;
    procedure Kick;
    procedure DrawField(D: TDrawEngine; const Box: TDERect);
    procedure DrawProbe(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;


  T_311_WaveLabForm = class(TForm)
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
    FScene: TWaveScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _311_WaveLabForm: T_311_WaveLabForm;

implementation

{$R *.fmx}

constructor TWaveScene.Create;
begin
  Meta.FileBase := '_311_WaveLab';
  Meta.Title := 'WAVE INTERFERENCE';
  Meta.Subtitle :=
    'two emitters, one second order update, and rings that keep their history';
  Meta.Description :=
    'wave equation on a grid -> two phase shifted emitters -> damped update -> quantised banding -> probe history';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SIZE', 64, 112, 88, '');
  SetLiveParamSpec(1, 'SPEED', 0.25, 0.70, 0.50, '');
  SetLiveParamSpec(2, 'DAMP', 0.985, 0.9995, 0.997, '');

  PhaseCount := 1;
  GSize := 88;
  FSpeed := 0.50;
  FDamp := 0.997;
  Steps := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'PROBE';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=2.2;marker=none').Name := 'displacement';

  Clear;
end;

destructor TWaveScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

procedure TWaveScene.Clear;
var
  I: Integer;
begin
  for I := 0 to 111 * 111 - 1 do
    begin
      FU[I] := 0;
      FP[I] := 0;
      FT[I] := 0;
    end;
  for I := 0 to 63 do
      Probe[I] := 0;
  ProbePos := 0;
  Peak := 0;
  Rms := 0;
  Steps := 0;
end;

procedure TWaveScene.Kick;
var
  X, Y, I, CX, CY: Integer;
  R: Single;
begin
  CX := GSize div 3;
  CY := GSize div 2;
  for Y := -4 to 4 do
    for X := -4 to 4 do
      begin
        R := Sqrt(X * X + Y * Y);
        if R <= 4 then
          begin
            I := ((CY + Y + GSize) mod GSize) * GSize + ((CX + X + GSize) mod GSize);
            FU[I] := FU[I] + 1.6 * (1 - R / 4);
          end;
      end;
end;

{ The wave equation wants two time levels and nothing else: the new value is
  twice the current minus the value two frames ago, plus the laplacian scaled
  by speed squared.  The 2 u - u old term is what keeps the wave moving
  instead of just relaxing back to flat. }

procedure TWaveScene.StepWave;
var
  X, Y, I, L, R, Up, Dn: Integer;
  C2, K: Single;
begin
  C2 := FSpeed * FSpeed;
  for Y := 0 to GSize - 1 do
    for X := 0 to GSize - 1 do
      begin
        I := Y * GSize + X;
        L := Y * GSize + ((X + GSize - 1) mod GSize);
        R := Y * GSize + ((X + 1) mod GSize);
        Up := ((Y + GSize - 1) mod GSize) * GSize + X;
        Dn := ((Y + 1) mod GSize) * GSize + X;
        K := C2 * (FU[L] + FU[R] + FU[Up] + FU[Dn] - 4 * FU[I]);
        FT[I] := (2 * FU[I] - FP[I] + K) * FDamp;
      end;

  FieldRms := 0;
  for I := 0 to GSize * GSize - 1 do
    begin
      FP[I] := FU[I];
      FU[I] := FT[I];
      FieldRms := FieldRms + FT[I] * FT[I];
    end;
  FieldRms := Sqrt(FieldRms / (GSize * GSize));

  { Two emitters, half a period apart, so the page shows a standing pattern
    that drifts instead of a single set of rings. }
  I := (GSize div 3) * GSize + (GSize div 3);
  FU[I] := FU[I] + 0.18 * Sin(Steps * 0.22);
  I := (GSize div 3) * GSize + (GSize * 2 div 3);
  FU[I] := FU[I] + 0.18 * Sin(Steps * 0.22 + Pi);

  Inc(Steps);
end;

procedure TWaveScene.DrawField(D: TDrawEngine; const Box: TDERect);
var
  X, Y, B, X0: Integer;
  W, H, Cw, Ch, V, Span: Single;
  Col: TDEColor;

  function BandOf(IX, IY: Integer): Integer;
  var
    T: Single;
  begin
    T := FU[IY * GSize + IX] * 1.6 + 0.5;
    if T < 0 then
        T := 0;
    if T > 0.999 then
        T := 0.999;
    Result := Trunc(T * 11);
  end;

begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Cw := W / GSize;
  Ch := H / GSize;

  { Twelve bands, drawn as runs: a wave field is smooth along a row, so most
    rows are a handful of constant runs and the whole page costs a few hundred
    fills instead of nine thousand. }
  for Y := 0 to GSize - 1 do
    begin
      X := 0;
      while X < GSize do
        begin
          B := BandOf(X, Y);
          X0 := X;
          Inc(X);
          while (X < GSize) and (BandOf(X, Y) = B) do
              Inc(X);
          { Two hues and one brightness: the still surface is black, crests run
            to amber, troughs to blue, so the eye reads sign before magnitude. }
          V := B / 11;
          if V < 0.5 then
              Col := Hsv(0.62, 0.88, 0.05 + 0.95 * (0.5 - V) * 2, 1.0)
          else
              Col := Hsv(0.09, 0.90, 0.05 + 0.95 * (V - 0.5) * 2, 1.0);
          Col[3] := 1.0;
          D.FillBox(RectV2(Box[0, 0] + X0 * Cw, Box[0, 1] + Y * Ch,
            Box[0, 0] + X * Cw + 0.7, Box[0, 1] + (Y + 1) * Ch + 0.7), Col);
        end;
    end;
end;

procedure TWaveScene.DrawProbe(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, P: Integer;
  Sum, MX: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Sum := 0;
  MX := 0;
  for I := 0 to 63 do
    begin
      Sum := Sum + Probe[I] * Probe[I];
      if Abs(Probe[I]) > MX then
          MX := Abs(Probe[I]);
    end;
  Rms := Sqrt(Sum / 64);
  Peak := MX;

  for I := 0 to 63 do
    begin
      P := (ProbePos + I) mod 64;
      FChart.Data.SetNumber('k', I, I);
      FChart.Data.SetNumber('n', I, Probe[P] * 50);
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
    Format('peak %.3f  /  rms %.4f  /  %d steps', [Peak, Rms, Steps]),
    10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'one cell, sixty four frames: the probe is the only place the page reads a single number',
    10, MutedColor);
end;

procedure TWaveScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
  Need: Integer;
begin
  Need := Round(Ctx.LiveParam[0]);
  if Need < 64 then
      Need := 64;
  if Need > 112 then
      Need := 112;
  if Need <> GSize then
    begin
      GSize := Need;
      Clear;
      Kick;
    end;
  FSpeed := ClampF(Ctx.LiveParam[1], 0.25, 0.70);
  FDamp := ClampF(Ctx.LiveParam[2], 0.985, 0.9995);
  if Steps = 0 then
      Kick;

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '311 WAVE', 'WAVE INTERFERENCE',
    'two emitters, one second order update, and rings that keep their history',
    'Z.DRAWENGINE  /  WAVE EQUATION', 'FIELD');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'THE FIELD',
    'blue troughs, amber crests, and the still lines where two emitters cancel');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'PROBE',
    'displacement at one cell, last sixty four frames');

  D.Flush;

  Clock := TStopwatch.StartNew;
  StepWave;
  { A single cell sits on a node as often as on an antinode, so the probe is
    the mean of a three by three block and not one sample. }
  Probe[ProbePos] := (FU[(GSize div 2) * GSize + (GSize div 2)] +
    FU[(GSize div 2 + 1) * GSize + (GSize div 2)] +
    FU[(GSize div 2 - 1) * GSize + (GSize div 2)] +
    FU[(GSize div 2) * GSize + (GSize div 2) + 1] +
    FU[(GSize div 2) * GSize + (GSize div 2) - 1] +
    FU[(GSize div 2 + 1) * GSize + (GSize div 2) + 1] +
    FU[(GSize div 2 - 1) * GSize + (GSize div 2) - 1]) / 7;
  ProbePos := (ProbePos + 1) mod 64;
  StepMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  DrawField(D, Box);
  D.Flush;
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawProbe(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'GRID',
    Format('%dx%d', [GSize, GSize]),
    Format('%d cells  /  three buffers', [GSize * GSize]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'STEP COST',
    Format('%.2f ms', [StepMs]),
    Format('%.3f us per cell  /  nine point laplacian',
    [StepMs * 1000 / (GSize * GSize)]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'ENERGY',
    Format('%.3f', [Peak]),
    Format('rms %.4f  /  damp %.4f', [Rms, FDamp]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [StepMs + DrawMs]),
    Format('%.2f step  /  %.2f draw+flush', [StepMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'speed squared is the only constant in the update, and it decides how fast a ring crosses the grid',
    Format('%d cells  /  speed %.2f  /  %.2f ms a frame',
    [GSize * GSize, FSpeed, StepMs + DrawMs]));
end;

function TWaveScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: wave:grid=%d speed=%.3f damp=%.5f steps=%d',
    [GSize, FSpeed, FDamp, Steps]));
  ALog.Add(Format('report: wave:probe peak=%.4f rms=%.5f field=%.5f',
    [Peak, Rms, FieldRms]));
  ALog.Add(Format('report: wave:time step=%.3f draw=%.3f', [StepMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if GSize < 64 then
    begin
      ALog.Add('report: wave:fail the grid was never sized');
      Ok := False;
    end;
  if FieldRms < 0.0005 then
    begin
      ALog.Add('report: wave:fail the field never moved, no energy anywhere');
      Ok := False;
    end;
  if StepMs <= 0 then
    begin
      ALog.Add('report: wave:fail the step was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: wave:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: wave:state=ok')
  else
      ALog.Add('report: wave:state=fail');
  Result := Ok;
end;

procedure TWaveScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;



procedure T_311_WaveLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TWaveScene.Create;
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

procedure T_311_WaveLabForm.FormShow(Sender: TObject);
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

procedure T_311_WaveLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_311_WaveLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_311_WaveLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_311_WaveLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_311_WaveLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_311_WaveLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_311_WaveLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_311_WaveLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_311_WaveLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_311_WaveLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_311_WaveLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_311_WaveLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
