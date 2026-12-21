program _207_Learn_FFTSpectrum;

{ Learn demo 207 - FFT spectrum and window leakage.  Lazarus/FPC port.

  Chart: time signal, rectangular versus Hann spectrum and the peak table; all
  drawn by Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  The unit exposes GenerateFFTSignal / AnalyzeFFT / RenderFFTSpectrum /
  BuildFFTReport, so the host callbacks below are thin adapters.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _207_Learn_FFTSpectrum_preview.png   chart raster
    _207_Learn_FFTSpectrum_ui.png        whole-window capture
    _207_Learn_FFTSpectrum_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _207_Learn_FFTSpectrum_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  LearnDemo.Kit,
  Z.Learn.Type_LIB,
  _207_Learn_FFTSpectrum_Logic;

const
  SAMPLE_COUNT = 1024;
  SIGNAL_SEED = 20261125;
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedSignal: TLVec;
  CachedResult: TFFTResult;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedSignal := GenerateFFTSignal(SAMPLE_COUNT, SIGNAL_SEED);
  AnalyzeFFT(CachedSignal, SAMPLE_COUNT, CachedResult);
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderFFTSpectrum(CachedResult, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildFFTReport(CachedResult);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.FFTSpectrum';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.FFTSpectrum - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.FFTSpectrum (1024 samples, three off-bin tones plus noise).' + sLineBreak +
    'Chart: the same signal transformed with a rectangular and a Hann window.' + sLineBreak +
    'Algorithm: FFTR1D and AbsComplex from Z.Learn, peak search on both spectra.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
