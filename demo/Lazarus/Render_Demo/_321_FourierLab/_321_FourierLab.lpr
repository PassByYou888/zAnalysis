program _321_FourierLab;

{
  Render_Demo 321 - Fourier Epicycles.  The original S:\Render_Demo\_321_FourierLab samples a
  heart at 128 points, transforms it into 128 complex coefficients with two sums per frequency,
  and rebuilds it by chaining the strongest few as rotating circles.  The arithmetic is right:
  the forward transform uses a negative exponent, the inverse a positive one, and the inverse
  puts back the selected coefficients only, so the chain is the partial sum it claims to be.

  What it gets wrong is the frame.  The chain reaches the sum of its amplitudes, about 1.56 path
  radii, while the shape itself is 0.94 wide; the source scaled by a flat 0.42 of the height and
  centred on the zero frequency, which for this path is the origin.  The outermost circle then
  reaches 43 pixels above the top of the panel and paints over the cell title, and the heart
  hangs low in its own panel because its centre is not the origin.  This port measures the union
  of the shape and the chain's reach, fits that at one scale, centres on the shape, and prints
  both numbers.  The panel is square because the content is a disc.

  Its "with every coefficient the sum lands on the samples" check walked 64 of the 128 samples,
  every second one.  This walks all of them.

  And the strongest fact about this particular path was never used: a heart made of sin and cos
  up to the fourth harmonic is a trigonometric polynomial, so its spectrum must be exactly empty
  outside frequencies one to four.  The out of band amplitude is printed, which tests the sign
  convention and the 1/N directly - a wrong sign leaks energy into frequencies the path cannot
  contain.

    01 THE CHAIN
       One circle per frequency, largest first; the tip is the pen.
    02 ERROR AGAINST THE PATH
       Worst distance from the analytic heart, one circle up to thirty two.

  Live: HARMONICS, SPEED, TRAIL.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _321_FourierLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Fourier Epicycles';

  Scene := TFourierScene.Create;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.