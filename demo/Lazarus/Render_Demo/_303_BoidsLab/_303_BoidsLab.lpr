program _303_BoidsLab;

{
  Render_Demo 303 - Boids with a Hash.  The original
  S:\Render_Demo\_303_BoidsLab wraps a bird that leaves the square to 1.01 - outside it -
  and then fails its own `> 1.01` test, so the bird is drawn outside the stage for a
  frame and loses the distance it had travelled; it also integrates a hardcoded 16 ms
  per drawn frame, which on a page that draws one frame every 0.9 s leaves the flock
  unformed.  The port wraps once keeping the overshoot, pays substeps from the frame
  clock with a cap, and verifies the spatial hash against a full scan on its first step.

    01 THE FLOCK
       Separation, alignment and cohesion over a nine cell neighbourhood, one triangle
       per bird with its nose along the velocity, colour by speed.
    02 SPEED SPREAD
       The histogram of the same speeds, with hard walls at both ends because both ends
       are clamped.

  Live: BOIDS (population), PERCEPTION (radius), SEPARATION (weight).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _303_BoidsLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Boids with a Hash';

  Scene := NewBoidScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.