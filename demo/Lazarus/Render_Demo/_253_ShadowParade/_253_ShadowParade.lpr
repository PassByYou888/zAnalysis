program _253_ShadowParade;

{
  Render_Demo 253 - Shadow Parade.  Lazarus/FPC port of
  S:\Render_Demo\_253_ShadowParade (Delphi 13 / FMX).

  Seven orbs on sine-offset lanes, each followed by five concentric ellipses of
  shadow.  Motion comes from Z.MovementEngine's TMovementEngine.

  Live: SPEED, WAVE, GLOW.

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
  _253_ShadowParadeScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Shadow Parade';

  Scene := NewShadowParadeScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
