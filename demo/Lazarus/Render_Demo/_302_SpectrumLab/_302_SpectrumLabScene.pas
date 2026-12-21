unit _302_SpectrumLabScene;

{ Delphi 13 / FMX demo _302_SpectrumLab, ported to Lazarus 4.8 + FPC 3.2.2.

  SPECTRUM WATERFALL
  ------------------
  Synthesised signal -> direct DFT -> magnitude line -> heat waterfall.
  The top of the stage is the waveform, the bottom is the last forty spectra
  scrolling down, the right cell is the same magnitudes as a line.

  PORT NOTE 1 - THE PHASOR IS ROTATED, THE SUM IS UNCHANGED
  ---------------------------------------------------------
  A naive DFT calls Cos and Sin once per (bin, sample) pair: 512 samples over 255
  bins is 261120 trig calls per frame, and on this machine that is most of the frame.
  The same sum is cheaper: for one bin the kernel is a unit phasor turned by a fixed
  angle, so start at (1,0) and rotate it by (cos W, sin W) once per sample instead of
  asking the library for the angle each time.  It stays an O(N^2) direct transform -
  no FFT, no bit reversal, the cost dial still bites - and the phasor is renormalised
  every 128 steps, because a rotation that only multiplies slowly walks off the unit
  circle and the magnitudes would quietly sag.

  PORT NOTE 2 - A WATERFALL COLUMN IS A SPAN, NOT A SAMPLE
  --------------------------------------------------------
  The original maps column j to one bin index, 1 + round(j/95*(bins-2)).  At 512
  samples there are 255 bins for 96 columns, so two bins in three never reach the
  waterfall at all: a narrow tone between two column indices is simply absent, and
  raising the bin count makes it worse rather than better.  Each column takes the
  maximum of the bins it covers here, so every tone leaves a track at every sample
  count, and the number of bins folded per column is reported instead of implied.

  PORT NOTE 3 - PeakMag WAS AN INTEGER
  ------------------------------------
  The original declares `PeakMag: Integer`, never stores a magnitude in it, and then
  writes `PeakMag := PeakBin`, copying the bin index into the variable named peak
  magnitude.  The card happened to read Mag[PeakBin] directly so the defect never
  showed, but the field was a lie.  It is a Single here and holds Best.

  Verification: the loudest tone is the first one, at F = 3 + hash*3 cycles per
  window, with amplitude 0.55 falling by 1/(1+0.22k).  Its peak therefore has to land
  within a bin and a half of F.  That is checked every frame and printed, because a
  spectrum that agrees with the signal it was built from is the only proof that the
  transform is right.

  Live: SAMPLES (1024 max), TONES (sources), NOISE (floor).
}

{$MODE DELPHI}{$H+}{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D,
  Z.DrawEngine, Z.DrawEngine.Chart, Z.DrawEngine.Chart.Base,
  { Naming the series unit is what fills the registry that 'line' is looked up in. }
  Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

const
  SIG_MAX = 1024;
  MAG_MAX = 512;
  TONE_MAX = 12;
  WATER_ROWS = 40;
  WATER_COLS = 96;
  SPECTRUM_PLOT = 64;

  N_MIN = 128;
  N_MAX = 1024;
  N_DEF = 512;
  TONES_MIN = 3;
  TONES_MAX = 12;
  TONES_DEF = 6;
  NOISE_DEF = 0.15;

  GUTTER = 20;
  CARD_GUTTER = 14;
  STAGE_FRACTION = 0.615;
  TITLE_H = 54;
  CAPTION_H = 58;
  CELL_INSET = 48;

type
  TPageLayout = record
    Content: TDERect;
    StageCell: TDERect;
    SignalCell: TDERect;
    CardRow: TDERect;
  end;

  TSpectrumScene = class(TDemoScene)
  private
    Sig: array [0 .. SIG_MAX - 1] of Single;
    Mag: array [0 .. MAG_MAX - 1] of Single;
    Water: array [0 .. WATER_ROWS - 1, 0 .. WATER_COLS - 1] of Single;
    WHead: Integer;

    N, Bins, Tones: Integer;
    FNoise: Single;
    Bashed: Integer;

    PeakBin: Integer;
    PeakMag: Single;
    ToneExpect: Single;
    ToneErr: Single;

    SigMs, DftMs, DrawMs: Double;
    PrefillMs: Double;
    PrefillOnce: Double;
    Primed: Boolean;
    WaveGain: Single;
    StageFlush: Double;
    ChartPaint, ChartFlush: Double;
    PageMs, CardTailMs, FrameMs: Double;
    Frames: Integer;
    BinSpan: Integer;

    FChart: TChart;
    FChartOk: Boolean;
    FChartError: string;
    FChartRows: Integer;
    FChartRenders: Integer;

    procedure BuildSignal(const ATime: Double);
    procedure ComputeSpectrum;
    procedure PushWaterfall;
    procedure DrawWave(D: TDrawEngine; const Box: TDERect);
    procedure DrawWater(D: TDrawEngine; const Box: TDERect);
    procedure DrawSpectrum(D: TDrawEngine; const Rc: TDERect);
    procedure DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
      const Lay: TPageLayout);
    procedure DrawCards(D: TDrawEngine; const Rc: TDERect);
    function CheckReadings(const ALog: TStrings): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSpectrumScene: TDemoScene;

implementation

{ ------------------------------ small helpers ------------------------------ }

function FitsText(D: TDrawEngine; const S: string; const ASize,
  AMaxW: Single): Boolean;
begin
  Result := (S = '') or (D.GetTextSize(S, ASize)[0] * 1.20 <= AMaxW);
end;

function ClampS(const V, AMin, AMax: Single): Single;
begin
  if V < AMin then
      Result := AMin
  else if V > AMax then
      Result := AMax
  else
      Result := V;
end;

function ColumnRect(const R: TDERect; const AIndex, ACount: Integer;
  const AGutter: Single): TDERect;
var
  W: Single;
begin
  W := (R[1, 0] - R[0, 0] - (ACount - 1) * AGutter) / ACount;
  Result := RectV2(R[0, 0] + AIndex * (W + AGutter), R[0, 1],
    R[0, 0] + AIndex * (W + AGutter) + W, R[1, 1]);
end;

function LayoutOf(const AW, AH: Integer): TPageLayout;
var
  Top, StageW_: Single;
begin
  Result.Content := RectV2(62, 218, AW - 62, AH - 74);
  Top := Round((Result.Content[1, 1] - Result.Content[0, 1]) * 0.70);
  StageW_ := (Result.Content[1, 0] - Result.Content[0, 0] - GUTTER) *
    STAGE_FRACTION;
  Result.StageCell := RectV2(Result.Content[0, 0], Result.Content[0, 1],
    Result.Content[0, 0] + StageW_, Result.Content[0, 1] + Top);
  Result.SignalCell := RectV2(Result.StageCell[1, 0] + GUTTER,
    Result.Content[0, 1], Result.Content[1, 0], Result.Content[0, 1] + Top);
  Result.CardRow := RectV2(Result.Content[0, 0], Result.StageCell[1, 1] + GUTTER,
    Result.Content[1, 0], Result.Content[1, 1]);
end;

function CellBoxOf(const R: TDERect): TDERect;
begin
  Result := RectV2(R[0, 0] + CELL_INSET * 0.5, R[0, 1] + TITLE_H,
    R[1, 0] - CELL_INSET * 0.5, R[1, 1] - CAPTION_H);
end;

procedure CellChrome(D: TDrawEngine; const R: TDERect; Accent: TDEColor;
  const ANum, ATitle, ANote, ANoteShort: string);
var
  Box: TDERect;
  Note: string;
begin
  Box := CellBoxOf(R);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[1, 0], R[1, 1]), PanelColor);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 4, R[1, 1]), Accent);
  TextAt(D, R[0, 0] + 18, R[0, 1] + 12, 40, ANum, 10, Accent);
  TextAt(D, R[0, 0] + 46, R[0, 1] + 9, R[1, 0] - R[0, 0] - 60, ATitle, 15,
    InkColor);
  Note := ANote;
  if not FitsText(D, Note, 10, R[1, 0] - R[0, 0] - 36) then
      Note := ANoteShort;
  TextAt(D, R[0, 0] + 18, R[0, 1] + 32, R[1, 0] - R[0, 0] - 36, Note, 10,
    MutedColor);
  D.FillBox(Box, C(0.020, 0.030, 0.048, 1));
  D.DrawBox(Box, C(0.18, 0.26, 0.35, 0.75), 1);
end;

{ Five stop heat ramp: cold blue, cyan, green, amber, white hot.  The waterfall is a
  magnitude, so the ramp is the legend. }
function HeatColor(const T: Single): TDEColor;
var
  V: Single;
begin
  V := ClampS(T, 0, 1);
  if V < 0.25 then
      Result := C(0.05 + 0.25 * V * 4, 0.14 + 0.46 * V * 4, 0.42 + 0.5 * V * 4, 1)
  else if V < 0.5 then
      Result := C(0.30 - 0.12 * (V - 0.25) * 4, 0.60 + 0.15 * (V - 0.25) * 4,
        0.92 - 0.52 * (V - 0.25) * 4, 1)
  else if V < 0.75 then
      Result := C(0.18 + 0.62 * (V - 0.5) * 4, 0.75 - 0.10 * (V - 0.5) * 4,
        0.40 - 0.20 * (V - 0.5) * 4, 1)
  else
      Result := C(0.80 + 0.20 * (V - 0.75) * 4, 0.65 + 0.35 * (V - 0.75) * 4,
        0.20 + 0.80 * (V - 0.75) * 4, 1);
end;

{ -------------------------------- the scene -------------------------------- }

constructor TSpectrumScene.Create;
var
  I, J: Integer;
begin
  Meta.FileBase := '_302_SpectrumLab';
  Meta.Title := 'SPECTRUM WATERFALL';
  Meta.Subtitle :=
    'six tones, a naive DFT over five hundred samples, and forty rows of history';
  Meta.Description :=
    'synthesised signal -> direct DFT over the half spectrum -> magnitude line -> heat waterfall scrolling with the last forty spectra';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SAMPLES', N_MIN, N_MAX, N_DEF, '');
  SetLiveParamSpec(1, 'TONES', TONES_MIN, TONES_MAX, TONES_DEF, '');
  SetLiveParamSpec(2, 'NOISE', 0, 1, NOISE_DEF, '');

  for I := 0 to SIG_MAX - 1 do
      Sig[I] := 0;
  for I := 0 to MAG_MAX - 1 do
      Mag[I] := 0;
  for I := 0 to WATER_ROWS - 1 do
    for J := 0 to WATER_COLS - 1 do
        Water[I, J] := 0;

  { Guarded: a series type that failed to register costs this cell, not the run. }
  try
    FChart := TChart.Create;
    FChart.ApplyTheme('dark');
    FChart.Title := 'MAGNITUDE SPECTRUM';
    FChart.ShowTitle := True;
    FChart.ShowSubTitle := False;
    FChart.ShowAxes := True;
    FChart.Legend.Position := clpTop;
    FChart.Data.AddColumn('k');
    FChart.Data.AddColumn('n');
    FChart.AddSeries('line', 'k', 'n',
      'smooth=true;linewidth=1.9;marker=none').Name := 'bins';
  except
    on E: Exception do
      begin
        FreeAndNil(FChart);
        FChartError := E.Message;
      end;
  end;

  N := N_DEF;
  Tones := TONES_DEF;
  FNoise := NOISE_DEF;
  WHead := 0;
  PeakBin := 1;
end;

destructor TSpectrumScene.Destroy;
begin
  FreeAndNil(FChart);
  inherited Destroy;
end;

{ A handful of sines whose phases drift at different rates plus one hash noise
  floor.  Nothing is read from a file, so the DFT's input is generated in plain
  sight: if the spectrum disagrees with these numbers, the transform is wrong. }
procedure TSpectrumScene.BuildSignal(const ATime: Double);
var
  I, K: Integer;
  T, F, A, S: Single;
  Shift: Single;
begin
  Shift := ATime * 60;
  for I := 0 to N - 1 do
    begin
      T := I / N;
      S := 0;
      for K := 0 to Tones - 1 do
        begin
          F := 3 + K * 4 + Hash01(K * 17 + 3, 7, 11) * 3;
          A := 0.55 / (1 + 0.22 * K);
          S := S + A * Sin(6.283185307 * (F * T + ATime * (0.11 + 0.03 * K)));
        end;
      S := S + FNoise * 0.9 * (Hash01(I * 3 + 11 + Round(Shift), 19, 23) - 0.5);
      Sig[I] := S;
    end;
  { The loudest source, so the frame can check the peak it found against it. }
  ToneExpect := 3 + 0 * 4 + Hash01(3, 7, 11) * 3;
end;

{ Direct DFT over the half spectrum.  The kernel of one bin is a unit phasor turning
  by a constant angle: rotate it instead of calling Cos and Sin N times. }
procedure TSpectrumScene.ComputeSpectrum;
const
  RENORM_EVERY = 128;
var
  K, I: Integer;
  Re, Im, C, S, C1, S1, W: Double;
  CR, SR, Cr_: Double;
begin
  Bins := N div 2;
  PeakMag := 0;
  PeakBin := 1;
  for K := 1 to Bins - 1 do
    begin
      W := 6.283185307179586 * K / N;
      C1 := Cos(W);
      S1 := Sin(W);
      C := 1;
      S := 0;
      Re := 0;
      Im := 0;
      for I := 0 to N - 1 do
        begin
          Re := Re + Sig[I] * C;
          Im := Im - Sig[I] * S;
          { rotate: (C,S) * (C1,S1) }
          CR := C * C1 - S * S1;
          SR := S * C1 + C * S1;
          C := CR;
          S := SR;
          { A pure rotation walks off the circle after a few hundred multiplications,
            and a phasor at 0.999 drops the magnitude of the whole bin.  One
            renormalisation per 128 slides keeps it on the unit circle for free. }
          if (I and (RENORM_EVERY - 1)) = RENORM_EVERY - 1 then
            begin
              Cr_ := 1 / Sqrt(C * C + S * S);
              C := C * Cr_;
              S := S * Cr_;
            end;
        end;
      Mag[K] := Sqrt(Re * Re + Im * Im) / N;
      if Mag[K] > PeakMag then
        begin
          PeakMag := Mag[K];
          PeakBin := K;
        end;
    end;
  { DC is not part of the half spectrum; bin 0 stays at zero so nothing reads a
    stale value when the sample count changes. }
  Mag[0] := 0;
end;

{ --------------------------------- the stage ------------------------------- }

procedure TSpectrumScene.PushWaterfall;
var
  I, Lo, Hi, B: Integer;
  V: Single;
begin
  BinSpan := 0;
  for I := 0 to WATER_COLS - 1 do
    begin
      { Column i owns the bins it covers, and the column keeps the largest of them:
        a tone that falls between two samples of the old mapping still leaves a
        track, and at 1024 samples three bins now share a column instead of being
        dropped. }
      Lo := 1 + Round(I / WATER_COLS * (Bins - 2));
      Hi := 1 + Round((I + 1) / WATER_COLS * (Bins - 2));
      if Hi < Lo then
          Hi := Lo;
      if Hi > Bins - 1 then
          Hi := Bins - 1;
      if Hi - Lo + 1 > BinSpan then
          BinSpan := Hi - Lo + 1;
      V := 0;
      for B := Lo to Hi do
          if Mag[B] > V then
              V := Mag[B];
      Water[WHead, I] := V;
    end;
  WHead := (WHead + 1) mod WATER_ROWS;
end;

procedure TSpectrumScene.DrawWave(D: TDrawEngine; const Box: TDERect);
var
  I: Integer;
  W, H, X0, Y0, X1, Y1: Single;
  PrevY, Peak, Amp: Single;
begin
  W := Box[1, 0] - Box[0, 0];
  H := (Box[1, 1] - Box[0, 1]) * 0.46;
  Y0 := Box[0, 1] + H * 0.5;

  { Six tones, each added, peak near two: a fixed scale factor would push the trace
    straight out of the stage and over its own title.  The window is normalised to the
    peak it actually has instead, and the gain is printed, because a waveform drawn at
    an undisclosed scale is a decoration and not a measurement. }
  Peak := 0;
  for I := 0 to N - 1 do
      if Abs(Sig[I]) > Peak then
          Peak := Abs(Sig[I]);
  if Peak < 0.02 then
      Peak := 0.02;
  WaveGain := 1 / Peak;
  Amp := H * 0.42 * WaveGain;

  D.DrawLine(Vec2(Box[0, 0], Y0), Vec2(Box[1, 0], Y0), C(0.30, 0.45, 0.60, 0.35), 1);
  D.DrawLine(Vec2(Box[0, 0], Y0 - Amp), Vec2(Box[1, 0], Y0 - Amp),
    C(0.30, 0.45, 0.60, 0.16), 1);
  D.DrawLine(Vec2(Box[0, 0], Y0 + Amp), Vec2(Box[1, 0], Y0 + Amp),
    C(0.30, 0.45, 0.60, 0.16), 1);

  PrevY := Y0;
  for I := 0 to N - 1 do
    begin
      X1 := Box[0, 0] + I / (N - 1) * W;
      Y1 := Y0 - Sig[I] * Amp;
      if I > 0 then
          D.DrawLine(Vec2(Box[0, 0] + (I - 1) / (N - 1) * W, PrevY), Vec2(X1, Y1),
            C(0.45, 0.92, 0.98, 0.95), 1.4);
      PrevY := Y1;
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

  { The scale is the whole history's peak, not the current frame's: a fixed scale is
    what makes the waterfall readable as a scroll instead of letting every row
    renormalise itself and flicker. }
  Peak := 0.000001;
  for I := 0 to WATER_ROWS - 1 do
    for J := 0 to WATER_COLS - 1 do
        if Water[I, J] > Peak then
            Peak := Water[I, J];

  for I := 0 to WATER_ROWS - 1 do
    begin
      Row := (WHead + I) mod WATER_ROWS;
      Y0 := Top + I / WATER_ROWS * (H * 0.47);
      Y1 := Top + (I + 1) / WATER_ROWS * (H * 0.47);
      for J := 0 to WATER_COLS - 1 do
        begin
          V := Water[Row, J] / Peak;
          if V < 0.0004 then
              Continue;
          { Colours are the magnitude raised to 0.30: a linear map of a spectrum is
            almost all floor, with one or two bright columns, and the tracks that make
            a waterfall worth looking at disappear into the dark. }
          X0 := Box[0, 0] + J / WATER_COLS * W;
          { Edge to edge.  Stopping one pixel short - what the original does - turns the
            whole plate into a comb: ninety six dark seams eat a quarter of the width
            and the eye reads the seams as structure. }
          X1 := Box[0, 0] + (J + 1) / WATER_COLS * W;
          Col := HeatColor(Power(V, 0.30));
          Col[3] := 0.16 + 0.84 * Power(V, 0.20);
          D.FillBox(RectV2(X0, Y0, X1 + 0.5, Y1), Col);
        end;
    end;

  { A tick at the peak bin, so the strong track can be traced back to the axis of the
    chart on the right instead of guessed. }
  if Bins > 2 then
    begin
      X0 := Box[0, 0] + (PeakBin - 1) / (Bins - 2) * W;
      D.DrawLine(Vec2(X0, Top), Vec2(X0, Top + H * 0.47), C(1.0, 1.0, 1.0, 0.38), 1);
    end;
end;

{ -------------------------------- the chart -------------------------------- }

procedure TSpectrumScene.DrawSpectrum(D: TDrawEngine; const Rc: TDERect);
var
  Box, Plot: TDERect;
  I, Plotted: Integer;
  Sum: Double;
  Cap: string;
  Diag: string;
begin
  Box := CellBoxOf(Rc);
  if (Box[1, 0] - Box[0, 0] < 80) or (Box[1, 1] - Box[0, 1] < 80) then
      Exit;

  Sum := 0;
  Plotted := Min(Bins - 1, SPECTRUM_PLOT);
  if Plotted < 1 then
      Plotted := 1;
  if FChart <> nil then
    begin
      for I := 1 to Plotted do
        begin
          FChart.Data.SetNumber('k', I - 1, I);
          { Times a thousand: the magnitudes are around 0.01 and a chart of 0.01 reads
            as a flat line at this height. }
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
      Diag := FChart.LastDiagnostics;
    end
  else
    begin
      FChartOk := False;
      TextCenter(D, Box, 'chart unavailable, see the run log', 12, AmberColor);
      Diag := '';
    end;

  Cap := Format('peak bin %d (tone at %.2f, err %.2f)  /  %d tones  /  first %d of %d bins',
    [PeakBin, ToneExpect, ToneErr, Tones, Plotted, Bins]);
  if not FitsText(D, Cap, 10, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := Format('peak bin %d  /  tone %.2f  /  %d bins', [PeakBin, ToneExpect,
        Bins]);
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 6, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 10, InkColor);
  Cap := 'the numbers the waterfall is coloured by, times a thousand; the strongest tone sits where the signal says it should';
  if not FitsText(D, Cap, 9.5, Rc[1, 0] - Rc[0, 0] - 36) then
      Cap := 'times a thousand, one line per bin';
  TextAt(D, Rc[0, 0] + 18, Rc[1, 1] - CAPTION_H + 26, Rc[1, 0] - Rc[0, 0] - 36,
    Cap, 9.5, MutedColor);
  if Pos('valid=false', Diag) > 0 then
      TextAt(D, Rc[0, 0] + 18, Rc[0, 1] + 40, Rc[1, 0] - Rc[0, 0] - 36,
        'a series is invalid', 10, AmberColor);
end;

{ --------------------------------- the page ------------------------------- }

procedure TSpectrumScene.DrawPage(D: TDrawEngine; const Ctx: TDemoContext;
  const Lay: TPageLayout);
var
  Box: TDERect;
begin
  Box := CellBoxOf(Lay.StageCell);

  DrawHeader(D, Ctx, '302 DFT', 'SPECTRUM WATERFALL',
    'a synthesised signal, a direct DFT and forty rows of memory');
  CellChrome(D, Lay.StageCell, AmberColor, '01', 'SIGNAL AND WATERFALL',
    'the top half is the waveform, the bottom half is the last forty spectra',
    'waveform above, forty spectra below');
  CellChrome(D, Lay.SignalCell, GreenColor, '02', 'MAGNITUDE SPECTRUM',
    'one line per bin, the same numbers the waterfall is coloured by',
    'one line per bin, times a thousand');

  if (Box[1, 0] - Box[0, 0] < 60) or (Box[1, 1] - Box[0, 1] < 60) then
      Exit;
  D.FillBox(Box, C(0.012, 0.018, 0.030, 1));
end;

procedure TSpectrumScene.DrawCards(D: TDrawEngine; const Rc: TDERect);
var
  CardW, CardH, Pitch, Y: Single;
  K: Integer;
  Labels, Values, Notes: array [0 .. 3] of string;
  Accents: array [0 .. 3] of TDEColor;
begin
  Labels[0] := 'SAMPLES';
  Values[0] := Format('%d', [N]);
  Notes[0] := Format('%d tones  /  noise %.2f', [Tones, FNoise]);
  Accents[0] := AccentColor;

  Labels[1] := 'BIN COUNT';
  Values[1] := Format('%d', [Bins]);
  Notes[1] := Format('peak bin %d at %.4f', [PeakBin, PeakMag]);
  Accents[1] := GreenColor;

  { The cost dial.  The card says what the transform actually did, and how many bins
    each waterfall column folded, so neither number is a claim. }
  Labels[2] := 'DFT COST';
  Values[2] := Format('%.2f ms', [DftMs]);
  Notes[2] := Format('%d pairs  /  no FFT  /  %d bins per column', [N * (Bins - 1),
    BinSpan]);
  Accents[2] := AmberColor;

  Labels[3] := 'FRAME';
  Values[3] := Format('%.1f ms', [FrameMs]);
  Notes[3] := Format('%.2f signal  /  %.2f draw  /  frame %d', [SigMs, DrawMs,
    Frames + 1]);
  Accents[3] := PinkColor;

  CardH := Rc[1, 1] - Rc[0, 1];
  CardW := (Rc[1, 0] - Rc[0, 0] - 3 * CARD_GUTTER) / 4;
  if not FitsText(D, Notes[0], 10, CardW - 30) then
      Notes[0] := Format('%d tones  /  %.2f', [Tones, FNoise]);
  if not FitsText(D, Notes[1], 10, CardW - 30) then
      Notes[1] := Format('peak %d at %.4f', [PeakBin, PeakMag]);
  if not FitsText(D, Notes[2], 10, CardW - 30) then
      Notes[2] := Format('%d pairs, no FFT', [N * (Bins - 1)]);
  if not FitsText(D, Notes[3], 10, CardW - 30) then
      Notes[3] := Format('%.2f sig / %.2f draw', [SigMs, DrawMs]);

  if CardH < 76 then
    begin
      Pitch := (CardH - 4) / 4;
      if Pitch < 20 then
          Exit;
      for K := 0 to 3 do
        begin
          Y := Rc[0, 1] + 2 + K * Pitch;
          TextAt(D, Rc[0, 0] + 44, Y, 200, Labels[K], 9, MutedColor);
          TextAt(D, Rc[0, 0] + 150, Y - 1, 150, Values[K], 10, InkColor);
          TextAt(D, Rc[0, 0] + 300, Y + 1, Rc[1, 0] - Rc[0, 0] - 310, Notes[K],
            8.5, Accents[K]);
        end;
      Exit;
    end;
  for K := 0 to 3 do
      StatCard(D, ColumnRect(Rc, K, 4, CARD_GUTTER), Labels[K], Values[K],
        Notes[K], Accents[K]);
end;

procedure TSpectrumScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Lay: TPageLayout;
  Box: TDERect;
  Hud: string;
  HudW: Single;
  T0: Double;
  I: Integer;
begin
  N := Round(ClampS(Ctx.LiveParam[0], N_MIN, N_MAX));
  Tones := Round(ClampS(Ctx.LiveParam[1], TONES_MIN, TONES_MAX));
  FNoise := ClampS(Ctx.LiveParam[2], 0, 1);

  Lay := LayoutOf(Ctx.Width, Ctx.Height);
  Box := CellBoxOf(Lay.StageCell);

  T0 := PerfMs;
  DrawPage(D, Ctx, Lay);
  D.Flush;
  PageMs := PerfMs - T0;

  { Forty rows of history cannot exist on the first frame, and an empty waterfall reads
    as a broken page rather than as a young one.  The first frame pays for a real
    pre-roll: forty back-dated signals, each transformed, so every row is a spectrum
    that actually happened.  That is forty transforms once, logged as its own number;
    every live frame after it costs one. }
  T0 := PerfMs;
  if not Primed then
    begin
      for I := WATER_ROWS - 1 downto 1 do
        begin
          BuildSignal(Ctx.Time - I / 60);
          ComputeSpectrum;
          PushWaterfall;
        end;
      Primed := True;
      { Kept separately: the host renders a warm-up frame before the first saved one, so
        a per-frame field would be overwritten with zero before anyone could read it. }
      PrefillOnce := PerfMs - T0;
    end;
  { The pre-roll is a one-time bill, and it must not be charged to the frame's signal
    cost: a first frame that reports 37 ms of signal generation would make the cost
    card a lie on precisely the frame a reader looks at first. }
  PrefillMs := PerfMs - T0;

  T0 := PerfMs;
  BuildSignal(Ctx.Time);
  SigMs := PerfMs - T0;

  T0 := PerfMs;
  ComputeSpectrum;
  ToneErr := Abs(PeakBin - ToneExpect);
  DftMs := PerfMs - T0;

  PushWaterfall;

  T0 := PerfMs;
  DrawWave(D, Box);
  DrawWater(D, Box);
  { The watermark that says what this stage is, over the dark floor between the two
    halves: the waterfall is dense and an unlabelled density reads as noise. }
  Hud := Format('%d samples  /  %d bins  /  %d bins per column  /  gain x%.2f',
    [N, Bins, BinSpan, WaveGain]);
  HudW := Min(Box[1, 0] - Box[0, 0] - 16, D.GetTextSize(Hud, 9)[0] * 1.20 + 16);
  D.FillBox(RectV2(Box[0, 0] + 8, Box[0, 1] + 6, Box[0, 0] + 8 + HudW,
    Box[0, 1] + 26), C(0.02, 0.03, 0.05, 0.86));
  TextAt(D, Box[0, 0] + 16, Box[0, 1] + 9, HudW - 16, Hud, 9,
    C(0.62, 0.74, 0.86, 1));
  DrawMs := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  StageFlush := PerfMs - T0;

  T0 := PerfMs;
  DrawSpectrum(D, Lay.SignalCell);
  ChartPaint := PerfMs - T0;
  T0 := PerfMs;
  D.Flush;
  ChartFlush := PerfMs - T0;

  FrameMs := PageMs + SigMs + DftMs + DrawMs + StageFlush + ChartPaint + ChartFlush;

  T0 := PerfMs;
  DrawCards(D, Lay.CardRow);
  DrawFooter(D, Ctx, Format('the transform is deliberately naive: %d samples over '
    + '%d bins, %d phasor rotations, no FFT', [N, Bins, N * (Bins - 1)]));
  D.Flush;
  CardTailMs := PerfMs - T0;

  Inc(Frames);
end;

procedure TSpectrumScene.Report(const ALog: TStrings);
begin
  CheckReadings(ALog);
end;

{ ------------------------------- the verdict ------------------------------ }

function TSpectrumScene.CheckReadings(const ALog: TStrings): Boolean;
var
  Ok: Boolean;
begin
  Ok := True;
  ALog.Add(Format('spectrum:samples n=%d bins=%d tones=%d noise=%.2f', [N, Bins,
    Tones, FNoise]));
  ALog.Add(Format('spectrum:peak bin=%d mag=%.5f expect=%.3f err=%.2f', [PeakBin,
    PeakMag, ToneExpect, ToneErr]));
  ALog.Add(Format('spectrum:water rows=%d cols=%d binspan=%d head=%d primed=%s',
    [WATER_ROWS, WATER_COLS, BinSpan, WHead, BoolToStr(Primed, True)]));
  ALog.Add(Format('spectrum:prefill once=%.1f ms (40 transforms before the first frame)',
    [PrefillOnce]));
  ALog.Add(Format('spectrum:wave peak gain=%.3f (window normalised)', [WaveGain]));
  ALog.Add(Format('spectrum:time signal=%.3f dft=%.3f stage=%.3f frame=%.3f',
    [SigMs, DftMs, DrawMs, FrameMs]));
  ALog.Add(Format('spectrum:stage page=%.2f flush=%.2f chart=%.2f/%.2f cards=%.2f',
    [PageMs, StageFlush, ChartPaint, ChartFlush, CardTailMs]));
  if FChart <> nil then
      ALog.Add(Format('chart:render ok=%s rows=%d series=%d err="%s"',
        [BoolToStr(FChartOk, True), FChartRows, FChart.SeriesCount, FChartError]))
  else
      ALog.Add('chart:render ok=False rows=0 series=0 (no chart object) err="' +
        FChartError + '"');

  if Bins < 32 then
    begin
      ALog.Add('spectrum:fail fewer than thirty two bins');
      Ok := False;
    end;
  if PeakMag <= 0.0001 then
    begin
      ALog.Add('spectrum:fail the spectrum is silent');
      Ok := False;
    end;
  { The transform has to agree with the signal it was handed.  The loudest tone is
    known - 3 + hash*3 cycles per window - so a peak more than a bin and a half away
    means the phasor or the sum is wrong, not the picture. }
  if ToneErr > 1.5 then
    begin
      ALog.Add(Format('spectrum:fail peak bin %d is %.2f bins from the loudest tone '
        + 'at %.2f', [PeakBin, ToneErr, ToneExpect]));
      Ok := False;
    end;
  if DftMs <= 0 then
    begin
      ALog.Add('spectrum:fail the transform was never measured');
      Ok := False;
    end;
  if not FChartOk then
    begin
      ALog.Add('spectrum:fail chart:' + FChartError);
      Ok := False;
    end;

  if Ok then
      ALog.Add('spectrum:state=ok')
  else
      ALog.Add('spectrum:state=fail');
  Result := Ok;
end;

function NewSpectrumScene: TDemoScene;
begin
  Result := TSpectrumScene.Create;
end;

end.
