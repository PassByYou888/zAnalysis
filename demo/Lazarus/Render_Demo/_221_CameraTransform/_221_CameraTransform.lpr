program _221_CameraTransform;

{
  Render_Demo 221 - Camera and Coordinates.  Lazarus/FPC port of
  S:\Render_Demo\_221_CameraTransform (Delphi 13 / FMX).

  The page draws one world grid through the *InScene commands while moving
  TDrawEngine.Scale / .Offset, then returns to screen space for three HUD cards
  that print the very numbers the projection used.

  Live: ZOOM (scale), PAN (offset x), GRID (grid alpha).
  The page authors itself in 1600 x 900, so DesignFixed = True.

  Automation: --auto [-frames=N] | --ui-shot[=<file>] | --deck-test |
              --p0= --p1= --p2= | --speed=
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _221_CameraTransformScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Camera and Coordinates';

  Scene := NewCameraTransformScene;
  RunDemo(Scene, True);
end.
