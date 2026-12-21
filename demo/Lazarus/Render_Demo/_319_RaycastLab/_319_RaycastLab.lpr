program _319_RaycastLab;

{
  Render_Demo 319 - Raycast Corridor.  The original S:\Render_Demo\_319_RaycastLab is a correct DDA
  followed by two mistakes this port fixes.

  It divides the column height by the distance ALONG the ray instead of the distance perpendicular
  to the camera plane, although its own note says the height is one over the perpendicular
  distance.  At a 76 degree field the edge column travels 1.27 units along its ray per unit in
  front of the camera, so the edges of the picture are drawn about 21 percent too short - the
  classic fisheye.  The perpendicular distance is one division away, because the ray direction is
  normalised: multiply by 1/L, with L the length of the unnormalised direction, which the source
  already computes per column and then throws away.

  And it projects a wall half a cell away to 3.8 stage heights without clipping, so the nearest
  columns painted up through the cell title and the page header, since the rasteriser does not clip
  for you.  The columns are clipped to the stage here, which changes nothing for columns that fit.

  Two smaller ones: the average step count divided by the column count rather than the hit count,
  and the depth curve read its first sample without the negative test its own loop applies.

  The claim "the walk is exact, so no cell is sampled twice" is measured rather than asserted:
  every hit must land on a lattice line on the side the walk reports, no ray may re-enter a cell,
  and the cell just past each hit must be a wall with an open cell before it.  All three are
  printed, over every column rather than the source's 32 samples.

    01 THE CORRIDOR
       One DDA walk per column; the height is the projection, one division per column.
    02 DEPTH PER COLUMN
       The same distances plotted straight, with the nearest wall marked in amber.

  Live: FOV, COLUMNS, SPEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _319_RaycastLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Raycast Corridor';

  Scene := TRaycastScene.Create;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
