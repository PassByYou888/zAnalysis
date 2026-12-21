unit _302_SpectrumLabFrm;

{
  SPECTRUM WATERFALL  (demo 302)
  -----------------------------

  Synthesised signal -> direct DFT -> magnitude ring -> heat waterfall.
  The page is the algorithm: the top half is the signal, the bottom half is
  the history, the right cell is the spectrum.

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
  TSpectrumScene = class(TDemoScene)
  private
    Sig: array [0 .. 1023] of Single;
    Mag: array [0 .. 511] of Single;
    Water: array [0 .. 39, 0 .. 95] of Single;
    WHead: Integer;
    N, Bins, Tones: Integer;
    FNoise: Single;
    SigMs, DftMs, DrawMs: Double;
    PeakBin, PeakMag: Integer;
    SampleCount: Integer;
    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows, FChartRenders: Integer;
    procedure BuildSignal(const Ctx: TDemoContext);
    procedure ComputeSpectrum;
    procedure PushWaterfall;
    procedure DrawWave(D: TDrawEngine; const Box: TDERect);
    procedure DrawWater(D: TDrawEngine; const Box: TDERect);
    procedure DrawSpectrum(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

  T_302_SpectrumLabForm = class(TForm)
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
    FScene: TSpectrumScene;
    FHost: TMotionDemoHost;
    function GetExitCode: Integer;
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _302_SpectrumLabForm: T_302_SpectrumLabForm;

implementation

{$R *.fmx}

constructor TSpectrumScene.Create;
var
  I, J: Integer;
begin
  Meta.FileBase := '_302_SpectrumLab';
  Meta.Title := 'SPECTRUM WATERFALL';
  Meta.Subtitle :=
    'six tones, a naive DFT of five hundred samples, and forty rows of history';
  Meta.Description :=
    'synthesised signal -> direct DFT over half the bins -> magnitude bars -> waterfall ring -> chart of the same bins';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SAMPLES', 128, 1024, 512, '');
  SetLiveParamSpec(1, 'TONES', 3, 12, 6, '');
  SetLiveParamSpec(2, 'NOISE', 0.0, 1.0, 0.15, '');
  PhaseCount := 1;

  for I := 0 to 1023 do
      Sig[I] := 0;
  for I := 0 to 511 do
      Mag[I] := 0;
  for I := 0 to 39 do
    for J := 0 to 95 do
        Water[I, J] := 0;

  FChart := TChart.Create;
  FChart.ApplyTheme('dark');
  FChart.Title := 'MAGNITUDE SPECTRUM';
  FChart.ShowTitle := True;
  FChart.ShowSubTitle := False;
  FChart.ShowAxes := True;
  FChart.Data.AddColumn('k');
  FChart.Data.AddColumn('n');
  FChart.AddSeries('line', 'k', 'n',
    'smooth=true;linewidth=1.9;marker=none').Name := 'bins';

  N := 512;
  Tones := 6;
  FNoise := 0.15;
  WHead := 0;
end;

destructor TSpectrumScene.Destroy;
begin
  FChart.Free;
  inherited;
end;

{ The signal is rebuilt from scratch every frame: a handful of sines whose
  phases drift at different rates, one hash noise floor, nothing sampled from
  an audio file.  That keeps the demo deterministic and keeps the DFT honest,
  because its input is generated in plain sight. }

procedure TSpectrumScene.BuildSignal(const Ctx: TDemoContext);
var
  I, K: Integer;
  T, F, A, S: Single;
begin
  for I := 0 to N - 1 do
    begin
      T := I / N;
      S := 0;
      for K := 0 to Tones - 1 do
        begin
          F := 3 + K * 4 + HashF(K * 17 + 3) * 3;
          A := 0.55 / (1 + 0.22 * K);
          S := S + A * Sin(6.28318 * (F * T + Ctx.Time * (0.11 + 0.03 * K)));
        end;
      S := S + FNoise * 0.9 * (HashF(I * 3 + 11 + Round(Ctx.Time * 60)) - 0.5);
      Sig[I] := S;
    end;
end;

{ Direct DFT, half the bins, no FFT: N times N / 2 cosine and sine evaluations.
  The card that reports it is the reason the sample count is a live parameter. }

procedure TSpectrumScene.ComputeSpectrum;
var
  K, I: Integer;
  Re, Im, W, C, S: Double;
  Best: Single;
begin
  Bins := N div 2;
  Best := 0;
  PeakBin := 1;
  for K := 1 to Bins - 1 do
    begin
      Re := 0;
      Im := 0;
      W := 6.283185307179586 * K / N;
      for I := 0 to N - 1 do
        begin
          C := Cos(W * I);
          S := Sin(W * I);
          Re := Re + Sig[I] * C;
          Im := Im - Sig[I] * S;
        end;
      Mag[K] := Sqrt(Re * Re + Im * Im) / N;
      if Mag[K] > Best then
        begin
          Best := Mag[K];
          PeakBin := K;
        end;
    end;
  PeakMag := PeakBin;
end;

procedure TSpectrumScene.PushWaterfall;
var
  I, B, Src: Integer;
  V: Single;
begin
  for I := 0 to 95 do
    begin
      Src := 1 + Round(I / 95 * (Bins - 2));
      V := Mag[Src];
      Water[WHead, I] := V;
    end;
  WHead := (WHead + 1) mod 40;
end;

procedure TSpectrumScene.DrawWave(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, X0, Y0, X1, Y1: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := (Box[1, 1] - Box[0, 1]) * 0.46;
  Y0 := Box[0, 1] + H * 0.5;
  D.DrawLine(Vec2(Box[0, 0], Y0), Vec2(Box[1, 0], Y0), C(0.3, 0.45, 0.6, 0.35), 1);

  X0 := Box[0, 0];
  Y1 := Y0;
  for I := 0 to N - 1 do
    begin
      X1 := Box[0, 0] + I / (N - 1) * W;
      Y1 := Y0 - Sig[I] * H * 0.42;
      if I > 0 then
          D.DrawLine(Vec2(X0, Y0 - Sig[I - 1] * H * 0.42), Vec2(X1, Y1),
            C(0.45, 0.92, 0.98, 0.95), 1.4);
      X0 := X1;
    end;
end;

procedure TSpectrumScene.DrawWater(D: TDrawEngine; const Box: TDERect);
var
  I, J, Row: Integer;
  X0, Y0, X1, Y1, W, H, Top, V, Peak: Single;
  Col: TDEColor;
begin
  W := Box[1, 0] - Box[0, 0];
  H := Box[1, 1] - Box[0, 1];
  Top := Box[0, 1] + H * 0.50;
  Peak := 0.000001;
  for I := 0 to 39 do
    for J := 0 to 95 do
        if Water[I, J] > Peak then
            Peak := Water[I, J];

  for I := 0 to 39 do
    begin
      Row := (WHead + I) mod 40;
      Y0 := Top + I / 40 * (H * 0.47);
      Y1 := Top + (I + 1) / 40 * (H * 0.47);
      for J := 0 to 95 do
        begin
          V := Sqrt(Water[Row, J] / Peak);
          if V < 0.02 then
              Continue;
          X0 := Box[0, 0] + J / 96 * W;
          X1 := Box[0, 0] + (J + 1) / 96 * W - 1;
          Col := Heat(V);
          Col[3] := 0.18 + 0.82 * V;
          D.FillBox(RectV2(X0, Y0, X1, Y1), Col);
        end;
    end;
end;

procedure TSpectrumScene.DrawSpectrum(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Plotted: Integer;
  Sum: Double;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Sum := 0;
  Plotted := Min(Bins - 1, 64);
  for I := 1 to Plotted do
    begin
      FChart.Data.SetNumber('k', I - 1, I);
      FChart.Data.SetNumber('n', I - 1, Mag[I] * 1000);
      Sum := Sum + Mag[I];
    end;
  FChart.Data.RowCount := Plotted;
  FChartRows := Plotted;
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
    Format('peak bin %d  /  %d tones  /  first 64 of %d bins',
    [PeakBin, Tones, Bins]), 10, InkColor);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - KIT_CAPTION_H + 26,
    Rc[1, 0] - Rc[0, 0] - 36,
    'the same magnitudes the waterfall above is drawn from, in millis, one line per bin',
    10, MutedColor);
end;

procedure TSpectrumScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TLabLayout;
  Box: TDERect;
  Clock: TStopwatch;
begin
  N := Round(Ctx.LiveParam[0]);
  if N < 128 then
      N := 128;
  if N > 1024 then
      N := 1024;
  Tones := Round(Ctx.LiveParam[1]);
  if Tones < 3 then
      Tones := 3;
  if Tones > 12 then
      Tones := 12;
  FNoise := ClampF(Ctx.LiveParam[2], 0, 1);

  Lay := LabLayout(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '302 FFT', 'SPECTRUM WATERFALL',
    'a synthesised signal, a direct DFT and forty rows of memory',
    'Z.DRAWENGINE  /  DFT + SPECTROGRAM', 'BINS');

  CellChrome(D, Lay.StageCell, AmberColor, '01', 'SIGNAL AND WATERFALL',
    'the top half is the waveform, the bottom half is the last forty spectra');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'MAGNITUDE SPECTRUM',
    'one line per bin, the same numbers the waterfall is coloured by');

  D.Flush;

  Clock := TStopwatch.StartNew;
  BuildSignal(Ctx);
  SigMs := Clock.Elapsed.TotalMilliseconds;

  Clock := TStopwatch.StartNew;
  ComputeSpectrum;
  DftMs := Clock.Elapsed.TotalMilliseconds;

  PushWaterfall;

  Clock := TStopwatch.StartNew;
  DrawWave(D, Box);
  DrawWater(D, Box);
  DrawMs := Clock.Elapsed.TotalMilliseconds;

  DrawSpectrum(D, Lay.SignalCell);

  StatCard(D, ColumnRect(Lay.CardRow, 0, 4, KIT_GUTTER), 'SAMPLES',
    Format('%d', [N]),
    Format('%d tones  /  noise %.2f', [Tones, FNoise]), AccentColor);
  StatCard(D, ColumnRect(Lay.CardRow, 1, 4, KIT_GUTTER), 'BIN COUNT',
    Format('%d', [Bins]),
    Format('peak bin %d at %.4f', [PeakBin, Mag[PeakBin]]), GreenColor);
  StatCard(D, ColumnRect(Lay.CardRow, 2, 4, KIT_GUTTER), 'DFT COST',
    Format('%.2f ms', [DftMs]),
    Format('%d multiply pairs  /  no FFT', [N * (Bins - 1)]), AmberColor);
  StatCard(D, ColumnRect(Lay.CardRow, 3, 4, KIT_GUTTER), 'FRAME',
    Format('%.2f ms', [SigMs + DftMs + DrawMs]),
    Format('%.2f signal  /  %.2f draw', [SigMs, DrawMs]), PinkColor);

  DrawFooter(D, Ctx,
    'the transform is deliberately naive: N times N over two, so the sample slider is a cost dial you can feel',
    Format('%d samples  /  %d bins  /  %.2f ms dft', [N, Bins, DftMs]));

  Inc(SampleCount);
end;

function TSpectrumScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('report: spectrum:samples n=%d bins=%d tones=%d noise=%.2f',
    [N, Bins, Tones, FNoise]));
  ALog.Add(Format('report: spectrum:peak bin=%d mag=%.5f', [PeakBin, Mag[PeakBin]]));
  ALog.Add(Format('report: spectrum:time signal=%.3f dft=%.3f draw=%.3f',
    [SigMs, DftMs, DrawMs]));
  ALog.Add(Format('report: chart:render ok=%s err="%s" rows=%d series=%d',
    [BoolToStr(FChartOk, True), FChartError, FChartRows, FChart.SeriesCount]));

  if Bins < 32 then
    begin
      ALog.Add('report: spectrum:fail fewer than thirty two bins');
      Ok := False;
    end;
  if Mag[PeakBin] <= 0.0001 then
    begin
      ALog.Add('report: spectrum:fail the spectrum is silent');
      Ok := False;
    end;
  if DftMs <= 0 then
    begin
      ALog.Add('report: spectrum:fail the transform was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('report: spectrum:fail chart:' + FChartError);
      Ok := False;
    end;
  if Ok then
      ALog.Add('report: spectrum:state=ok')
  else
      ALog.Add('report: spectrum:state=fail');
  Result := Ok;
end;

procedure TSpectrumScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;


procedure T_302_SpectrumLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TSpectrumScene.Create;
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

procedure T_302_SpectrumLabForm.FormShow(Sender: TObject);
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

procedure T_302_SpectrumLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_302_SpectrumLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_302_SpectrumLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_302_SpectrumLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_302_SpectrumLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_302_SpectrumLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_302_SpectrumLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_302_SpectrumLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_302_SpectrumLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_302_SpectrumLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_302_SpectrumLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_302_SpectrumLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
