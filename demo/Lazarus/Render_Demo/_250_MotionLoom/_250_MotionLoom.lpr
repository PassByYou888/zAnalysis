program _250_MotionLoom;

{
  Render_Demo 250 - Motion Loom.  Lazarus/FPC port of
  S:\Render_Demo\_250_MotionLoom (Delphi 13 / FMX).

  Nine actors on closed rose paths, each driven by Z.MovementEngine's
  TMovementEngine through IMovementEngineInterface, at a fixed 1/60 step.

  Live: SPEED, ORBIT, GLOW.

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
  _250_MotionLoomScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Motion Loom';

  Scene := NewMotionLoomScene;
  { True: fixed 1600 x 900 design box.  The page is authored on a 1600 wide grid
    while the canvas beside the deck is 1240 wide, so without the box the right
    hand part of every row is clipped - a stat card's text runs under its
    neighbour and the panel captions overflow the panel border.  With the box the
    backend fits and centres the page, and the host grows the frame to 1536 x 864
    so the fit is 0.96 rather than 0.775. }
  RunDemo(Scene, True);
end.
