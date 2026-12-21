program _299_FlowFieldLab;

{
  Render_Demo 299 - Curl Flow Field.  The original
  S:\Render_Demo\_299_FlowFieldLab repaints up to three thousand particles once
  per timer tick.  The port keeps the field (fbm value noise, turned into an angle,
  integrated with one Euler step) and sub-steps the integration, so a captured
  frame and a live frame show the same 1/60 s of travel instead of a 0.9 s jump
  that the seam test would delete.

    01 ADVECTED PARTICLES
       The swarm, each particle drawn as four segments of the ring of its last five
       positions, coloured by the magnitude of the field under it, over a dim grid
       of field ticks sampled in the same frame.
    02 FIELD MAGNITUDE
       The distribution of that magnitude in sixteen bins, which is the same number
       the colour came from: the ramp is the histogram.

  Live: PARTICLES (swarm size), FIELD ZOOM, FLOW SPEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _299_FlowFieldLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Curl Flow Field';

  Scene := NewFlowFieldScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
