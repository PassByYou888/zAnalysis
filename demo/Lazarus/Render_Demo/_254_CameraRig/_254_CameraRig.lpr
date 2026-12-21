program _254_CameraRig;

{
  Render_Demo 254 - Camera Rig.  Lazarus/FPC port of
  S:\Render_Demo\_254_CameraRig (Delphi 13 / FMX).

  A 2200 x 1500 block city, projected directly onto the canvas by a camera that
  rides a nine-waypoint TMovementEngine path.  No raster viewport.

  Live: SPEED, ZOOM, GLOW.

  Automation: --auto [-frames=N] | --ui-shot[=<file>] | --deck-test |
              --p0= --p1= --p2= | --speed=
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Motion,
  RenderDemo.Host,
  _254_CameraRigScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Camera Rig';

  Scene := NewCameraRigScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr.  This
    one showed the defect worst: three stat cards at 1600 page coordinates overlap
    each other on a 1240 wide 1:1 canvas. }
  RunDemo(Scene, True);
end.
