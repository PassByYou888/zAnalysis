unit _207_Learn_FFTSpectrum_Logic;

{$MODE DELPHI}{$H+}

{ ------------------------------------------------------------------------------
  Demo 207: FFT spectrum lab.

  A synthetic waveform contains three tones plus low-level noise.  The same
  samples are transformed twice: once with a rectangular window and once with
  a Hann window.  The overlay shows why the window choice changes leakage even
  though the FFT itself is unchanged.

  FFTR1D and AbsComplex are taken from Z.Learn; the final figure is a static
  TLearnCanvas raster.
  ------------------------------------------------------------------------------ }

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.Learn.Type_LIB, Z.Learn,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TFFTPeak = record
    BinIndex: Integer;
    Frequency: Double;
    Amplitude: Double;
  end;

  TFFTPeakArray = array of TFFTPeak;

  TFFTResult = record
    N: Integer;
    SampleRate: Double;
    Signal: TLVec;
    RawSpectrum: TLComplexVec;
    HannSpectrum: TLComplexVec;
    Peaks: TFFTPeakArray;
    NoiseDb: Double;
    ModelOK: Boolean;
  end;

function GenerateFFTSignal(const N, Seed: Integer): TLVec;
function AnalyzeFFT(const Signal: TLVec; const N: Integer;
  out Result_: TFFTResult): Boolean;
procedure RenderFFTSpectrum(const Result_: TFFTResult;
  const C: TLearnCanvas; const Width, Height: Integer);
function BuildFFTReport(const Result_: TFFTResult): string;

implementation

const
  TONE1_HZ = 64.6;
  TONE2_HZ = 200.4;
  TONE3_HZ = 347.7;
  SAMPLE_RATE = 1024.0;
  AMP_MAX = 0.82;
  WAVE_X = 24;
  WAVE_Y = 94;
  WAVE_W = 892;
  WAVE_H = 160;
  WAVE_PLOT_X = 44;
  WAVE_PLOT_Y = 140;
  WAVE_PLOT_W = 850;
  WAVE_PLOT_H = 90;
  SPEC_X = 24;
  SPEC_Y = 286;
  SPEC_W = 620;
  SPEC_H = 250;
  SPEC_PLOT_X = 44;
  SPEC_PLOT_Y = 330;
  SPEC_PLOT_W = 570;
  SPEC_PLOT_H = 176;
  INFO_X = 664;
  INFO_Y = 286;
  INFO_W = 252;
  INFO_H = 250;

function GenerateFFTSignal(const N, Seed: Integer): TLVec;
var
  I: Integer;
begin
  RandSeed := Seed;
  Result := LVec(N, 0);
  for I := 0 to N - 1 do
    Result[I] := 0.70 * Sin(2 * Pi * TONE1_HZ * I / SAMPLE_RATE) +
      0.42 * Sin(2 * Pi * TONE2_HZ * I / SAMPLE_RATE) +
      0.28 * Sin(2 * Pi * TONE3_HZ * I / SAMPLE_RATE) +
      0.035 * (Random - 0.5);
end;

function BinAmplitude(const Spectrum: TLComplexVec; const N, Bin: Integer;
  const CorrectGain: Double): Double;
begin
  if (Bin < 0) or (Bin >= Length(Spectrum)) then
      Result := 0
  else
      Result := CorrectGain * 2 * AbsComplex(Spectrum[Bin]) / N;
end;

function PeakFrequency(const Peaks: TFFTPeakArray; const Index: Integer): Double;
begin
  if Index < Length(Peaks) then
      Result := Peaks[Index].Frequency
  else
      Result := 0;
end;

procedure FindTopPeaks(const Spectrum: TLComplexVec; const N, MaxCount: Integer;
  const CorrectGain: Double; out Peaks: TFFTPeakArray);
var
  Used: array of Boolean;
  I, K, Best, Radius: Integer;
  A, BestA: Double;
begin
  SetLength(Peaks, 0);
  SetLength(Used, N div 2);
  for I := 0 to High(Used) do
      Used[I] := False;
  for K := 1 to MaxCount do
    begin
      Best := -1;
      BestA := 0;
      for I := 2 to N div 2 - 1 do
        if not Used[I] then
          begin
            A := BinAmplitude(Spectrum, N, I, CorrectGain);
            if A > BestA then
              begin
                BestA := A;
                Best := I;
              end;
          end;
      if Best < 0 then
          Break;
      SetLength(Peaks, Length(Peaks) + 1);
      Peaks[High(Peaks)].BinIndex := Best;
      Peaks[High(Peaks)].Frequency := Best * SAMPLE_RATE / N;
      Peaks[High(Peaks)].Amplitude := BestA;
      { Suppress the main lobe around a selected peak so the next maximum
        cannot simply be the neighbouring leakage bin of the same tone. }
      Radius := 4;
      for I := Max(2, Best - Radius) to Min(N div 2 - 1, Best + Radius) do
          Used[I] := True;
    end;
end;

function AnalyzeFFT(const Signal: TLVec; const N: Integer;
  out Result_: TFFTResult): Boolean;
var
  I, Bin: Integer;
  Hann: TLVec;
  SumNoise: Double;
begin
  Result := False;
  Result_.N := N;
  Result_.SampleRate := SAMPLE_RATE;
  Result_.Signal := Signal;
  Result_.NoiseDb := 0;
  Result_.ModelOK := False;
  if (N < 64) or (Length(Signal) <> N) then
      Exit;

  FFTR1D(Signal, N, Result_.RawSpectrum);
  Hann := LVec(N, 0);
  for I := 0 to N - 1 do
      Hann[I] := Signal[I] * 0.5 * (1 - Cos(2 * Pi * I / (N - 1)));
  FFTR1D(Hann, N, Result_.HannSpectrum);

  { Hann reduces coherent gain by half; correct it so the two curves can be
    compared without a misleading 6 dB offset. }
  FindTopPeaks(Result_.HannSpectrum, N, 3, 2.0, Result_.Peaks);

  SumNoise := 0;
  Bin := 0;
  if Length(Result_.Peaks) > 0 then
    for I := 8 to N div 2 - 1 do
      begin
        if Abs(I - Result_.Peaks[0].BinIndex) > 6 then
          begin
            SumNoise := SumNoise + BinAmplitude(Result_.HannSpectrum, N, I, 2.0);
            Inc(Bin);
          end;
      end;
  if Bin > 0 then
    begin
      SumNoise := SumNoise / Bin;
      Result_.NoiseDb := 20 * Log10(Max(SumNoise, 1E-9));
    end;

  Result_.ModelOK := (Length(Result_.Peaks) >= 3) and
    (Abs(Result_.Peaks[0].Frequency - TONE1_HZ) <= 4) and
    (Abs(Result_.Peaks[1].Frequency - TONE2_HZ) <= 4) and
    (Abs(Result_.Peaks[2].Frequency - TONE3_HZ) <= 4) and
    (Result_.Peaks[0].Amplitude > 0.2);
  Result := Result_.ModelOK;
end;

function WaveX(const Index, N: Integer): Double;
begin
  Result := WAVE_PLOT_X + Index / Max(1, N - 1) * WAVE_PLOT_W;
end;

function WaveY(const Value: Double): Double;
begin
  Result := WAVE_PLOT_Y + WAVE_PLOT_H div 2 -
    Value / 1.6 * (WAVE_PLOT_H div 2);
end;

function FreqX(const F: Double): Double;
begin
  Result := SPEC_PLOT_X + F / (SAMPLE_RATE / 2) * SPEC_PLOT_W;
end;

function AmpY(const A: Double): Double;
begin
  Result := SPEC_PLOT_Y + SPEC_PLOT_H - Min(A, AMP_MAX) / AMP_MAX * SPEC_PLOT_H;
end;

procedure DrawPanelBox(const C: TLearnCanvas; const X, Y, W, H: Integer;
  const Title, Note: string);
begin
  C.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  C.LineF(X, Y, X + W, Y, VDemoAxis, False);
  C.LineF(X, Y + H, X + W, Y + H, VDemoAxis, False);
  C.LineF(X, Y, X, Y + H, VDemoAxis, False);
  C.LineF(X + W, Y, X + W, Y + H, VDemoAxis, False);
  C.DrawText(Title, X + 14, Y + 10, 13, VDemoText);
  if Note <> '' then
      C.DrawText(Note, X + 14, Y + 30, 10, VDemoMuted);
end;

procedure RenderWaveform(const Result_: TFFTResult; const C: TLearnCanvas);
var
  I, Step: Integer;
  PX, PY, LastX, LastY: Double;
begin
  DrawPanelBox(C, WAVE_X, WAVE_Y, WAVE_W, WAVE_H, 'TIME DOMAIN',
    Format('%d samples, %.0f Hz sampling, three tones plus noise',
    [Result_.N, Result_.SampleRate]));
  DrawVPlotGrid(C, WAVE_PLOT_X, WAVE_PLOT_Y, WAVE_PLOT_W, WAVE_PLOT_H, 4, 6);
  C.LineF(WAVE_PLOT_X, WAVE_PLOT_Y + WAVE_PLOT_H div 2,
    WAVE_PLOT_X + WAVE_PLOT_W, WAVE_PLOT_Y + WAVE_PLOT_H div 2,
    VDemoGrid, False);

  Step := Max(1, Result_.N div 600);
  LastX := 0;
  LastY := 0;
  for I := 0 to Result_.N - 1 do
    begin
      if (I mod Step) <> 0 then
          Continue;
      PX := WaveX(I, Result_.N);
      PY := WaveY(Result_.Signal[I]);
      if I > 0 then
          C.LineF(LastX, LastY, PX, PY, VDemoBlue, False);
      LastX := PX;
      LastY := PY;
    end;
  C.DrawText('+1.6', WAVE_PLOT_X - 30, WAVE_PLOT_Y - 2, 9, VDemoMuted);
  C.DrawText('-1.6', WAVE_PLOT_X - 30, WAVE_PLOT_Y + WAVE_PLOT_H - 8,
    9, VDemoMuted);
end;

procedure RenderSpectrum(const Result_: TFFTResult; const C: TLearnCanvas);
var
  I, K: Integer;
  PX, PY, LastX, LastY, PeakX: Double;
begin
  DrawPanelBox(C, SPEC_X, SPEC_Y, SPEC_W, SPEC_H, 'AMPLITUDE SPECTRUM',
    'blue: rectangular window; amber: Hann window (gain corrected)');
  DrawVPlotGrid(C, SPEC_PLOT_X, SPEC_PLOT_Y, SPEC_PLOT_W, SPEC_PLOT_H, 4, 5);
  C.DrawText('0 Hz', SPEC_PLOT_X, SPEC_PLOT_Y + SPEC_PLOT_H + 6, 9, VDemoMuted);
  C.DrawText('512 Hz', SPEC_PLOT_X + SPEC_PLOT_W - 32,
    SPEC_PLOT_Y + SPEC_PLOT_H + 6, 9, VDemoMuted);
  C.DrawText('0.82', SPEC_PLOT_X - 32, SPEC_PLOT_Y - 2, 9, VDemoMuted);
  C.DrawText('0.00', SPEC_PLOT_X - 32, SPEC_PLOT_Y + SPEC_PLOT_H - 8,
    9, VDemoMuted);

  LastX := 0;
  LastY := 0;
  for I := 2 to Result_.N div 2 - 1 do
    begin
      PX := FreqX(I * Result_.SampleRate / Result_.N);
      PY := AmpY(BinAmplitude(Result_.RawSpectrum, Result_.N, I, 1.0));
      if I > 2 then
          C.LineF(LastX, LastY, PX, PY, VDemoBlue, False);
      LastX := PX;
      LastY := PY;
    end;

  LastX := 0;
  LastY := 0;
  for I := 2 to Result_.N div 2 - 1 do
    begin
      PX := FreqX(I * Result_.SampleRate / Result_.N);
      PY := AmpY(BinAmplitude(Result_.HannSpectrum, Result_.N, I, 2.0));
      if I > 2 then
          C.LineF(LastX, LastY, PX, PY, VDemoAmber, False);
      LastX := PX;
      LastY := PY;
    end;

  for K := 0 to Length(Result_.Peaks) - 1 do
    begin
      PeakX := FreqX(Result_.Peaks[K].Frequency);
      C.LineF(PeakX, SPEC_PLOT_Y + 8, PeakX,
        SPEC_PLOT_Y + SPEC_PLOT_H - 2, RColor(120, 93, 43), False);
    end;
end;

procedure RenderFFTSpectrum(const Result_: TFFTResult;
  const C: TLearnCanvas; const Width, Height: Integer);
var
  I: Integer;
  PeakText: string;
begin
  C.SetSize(Width, Height, VDemoBg);
  DrawVDemoHeader(C, 'FFT spectrum - the time domain hides the recipe',
    Format('N=%d, fs=%.0f Hz; peaks %.0f / %.0f / %.0f Hz',
    [Result_.N, Result_.SampleRate, PeakFrequency(Result_.Peaks, 0),
     PeakFrequency(Result_.Peaks, 1), PeakFrequency(Result_.Peaks, 2)]),
    'Three tones plus noise; compare rectangular and Hann windows.',
    VDemoAmber);

  RenderWaveform(Result_, C);
  RenderSpectrum(Result_, C);

  PeakText := '';
  for I := 0 to Length(Result_.Peaks) - 1 do
    begin
      if I > 0 then
          PeakText := PeakText + ' / ';
      PeakText := PeakText + Format('%.0f', [Result_.Peaks[I].Frequency]);
    end;

  DrawVInfoPanel(C, INFO_X, INFO_Y, INFO_W, INFO_H,
    'An FFT turns a waveform into its frequency recipe.',
    'Audio tuning, vibration monitoring, radio, sensor diagnostics.',
    'FFTR1D -> complex bins -> amplitude 2|X|/N.',
    'Rectangular windows leak; Hann trades resolution for lower sidelobes.',
    VDemoAmber);

  DrawVKpiRow(C, 24, 556, 892, 80,
    ['FFT SIZE', 'SAMPLE RATE', 'PEAKS', 'NOISE FLOOR'],
    [IntToStr(Result_.N), Format('%.0f Hz', [Result_.SampleRate]),
     IntToStr(Length(Result_.Peaks)), Format('%.1f dB', [Result_.NoiseDb])],
    ['power of two', 'Nyquist 512 Hz', PeakText, 'median non-peak bin'],
    VDemoGreen);

  DrawVFooter(C,
    'The FFT is exact; the window controls how much neighbouring bins leak into view.');
end;

function BuildFFTReport(const Result_: TFFTResult): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('FFT_SPECTRUM_SELFTEST');
    Lines.Add(Format('n=%d', [Result_.N]));
    Lines.Add(Format('sample_rate=%.1f', [Result_.SampleRate]));
    for I := 0 to Length(Result_.Peaks) - 1 do
        Lines.Add(Format('peak%d_bin=%d freq=%.2f amp=%.4f',
          [I + 1, Result_.Peaks[I].BinIndex, Result_.Peaks[I].Frequency,
          Result_.Peaks[I].Amplitude]));
    Lines.Add(Format('noise_db=%.2f', [Result_.NoiseDb]));
    if Result_.ModelOK then
        Lines.Add('TOTAL_FAIL=0')
    else
        Lines.Add('TOTAL_FAIL=1');
    Result := Lines.Text;
  finally
      Lines.Free;
  end;
end;

end.
