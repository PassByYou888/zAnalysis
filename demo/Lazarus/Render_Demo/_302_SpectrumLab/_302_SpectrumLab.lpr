program _302_SpectrumLab;

{
  Render_Demo 302 - Spectrum Waterfall.  The original
  S:\Render_Demo\_302_SpectrumLab calls Cos and Sin once per (bin, sample) pair, maps
  each waterfall column to a single bin index, and keeps its peak magnitude in an
  Integer field.  The port rotates one unit phasor per bin instead of asking for the
  angle 261120 times, folds each column over the bins it actually covers, and keeps
  the peak as a magnitude.

    01 SIGNAL AND WATERFALL
       A synthesised signal on top - six sines with drifting phases and a hash noise
       floor, generated in plain sight - and the last forty spectra below, scrolling
       down, each row coloured by the square root of magnitude.
    02 MAGNITUDE SPECTRUM
       The same magnitudes as a line, times a thousand, with the strong tone marked
       where the signal says it has to be.

  Live: SAMPLES (1024 max), TONES (sources), NOISE (floor).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _302_SpectrumLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Spectrum Waterfall';

  Scene := NewSpectrumScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.