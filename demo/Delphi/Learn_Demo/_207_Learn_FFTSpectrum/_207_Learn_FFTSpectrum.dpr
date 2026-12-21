program _207_Learn_FFTSpectrum;
{$APPTYPE GUI}
{
  Learn demo 207 - FFT spectrum and window leakage.

  Three off-bin tones plus noise are generated deterministically, FFTR1D from
  Z.Learn produces the complex spectrum, and rectangular and Hann windows are
  overlaid so leakage and peak search can be compared.  Rendering goes through
  Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The signal is synthesised in memory, so no wav
  file has to be shipped next to the executable.

    _207_Learn_FFTSpectrum_preview.png   chart raster
    _207_Learn_FFTSpectrum_ui.png        whole-window capture
    _207_Learn_FFTSpectrum_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _207_Learn_FFTSpectrum_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  Z.Core, Z.Learn.Type_LIB,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _207_Learn_FFTSpectrum_Logic;

var
  Form: TLearnDemoForm;
  Signal: TLVec;
  Result_: TFFTResult;
begin
  Application.Initialize;
  Signal := GenerateFFTSignal(1024, 20261125);
  AnalyzeFFT(Signal, 1024, Result_);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.FFTSpectrum - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.FFTSpectrum (1024 samples, three off-bin tones plus noise).' + sLineBreak +
    'Chart: time-domain waveform with rectangular and Hann amplitude spectra.' + sLineBreak +
    'Algorithm: FFTR1D from Z.Learn, peak search and noise-floor estimate.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderFFTSpectrum(Result_, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildFFTReport(Result_);
    end;
  Form.Execute;
end.
