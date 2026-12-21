program _309_TerrainLab;

{
  Render_Demo 309 - Contour Terrain.  The original S:\Render_Demo\_309_TerrainLab
  declares `FH: array [0 .. 95 * 95 - 1] of Single` and lets SIZE go to 96: at the top of
  its own slider it writes 191 floats past the end of the field, into whatever follows in
  the object.  Its frame card adds the whole field build to every frame although the
  field is rebuilt only when a slider moves, and the constructor's build is not timed at
  all, so the real cost of the field on screen never appears.  Its first comment claims
  nothing is generated twice, and nothing checked that.  Its profile chart multiplies the
  height by 100 and labels no axis, and nothing on the map said which row the chart cuts.

  The port sizes the field from the grid, times every build and keeps "last build" apart
  from "this frame", builds twice and compares a checksum once so the determinism claim
  is measured, plots the height in its own unit, and draws the sampled row across the map
  so the two cells point at each other.

    01 THE MAP
       Run-length banding: eight bands of the height field, one box per constant run.
       The dark lines are the contour steps.  The yellow line is the row below.
    02 ELEVATION
       That row, plotted as it is.

  Live: SIZE, OCTAVES, WARP.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _309_TerrainLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Contour Terrain';

  Scene := NewTerrainScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.