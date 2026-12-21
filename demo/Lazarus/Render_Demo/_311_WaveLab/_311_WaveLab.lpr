program _311_WaveLab;

{
  Render_Demo 311 - Wave Interference.  The original S:\Render_Demo\_311_WaveLab keeps its
  three field buffers at 111 x 111 while the size slider goes to 112, so the top of its own
  range writes 223 floats past the end of each one; it kicks a new grid twice, once from the
  size branch and once from the zero step branch, so a new grid opens at double amplitude; it
  runs the four neighbour laplacian under a card that says nine point; its probe averages
  seven asymmetrically chosen samples under a comment that says three by three; it plots the
  probe times fifty on the chart while the caption prints the probe; and it stretches a
  square field across a stage cell three times wider than it is tall.

  The port sizes and clears the buffers from the grid, kicks once, uses the nine point
  isotropic stencil and proves it, takes a real nine sample mean, plots the displacement in
  its own unit, draws the field square with the colour scale beside it, and reports the frame
  cost of the frame that finished rather than of the one being drawn.

    01 THE FIELD
       Blue troughs, amber crests, black where two emitters cancel, and the scale on the
       right saying what a colour is worth.
    02 PROBE
       Displacement at the centre cell over the last sixty four frames.

  Live: SIZE, SPEED, DAMP.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _311_WaveLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Wave Interference';

  Scene := NewWaveScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
