program _252_SequenceClock;

{
  Render_Demo 252 - Sequence Clock.  Lazarus/FPC port of
  S:\Render_Demo\_252_SequenceClock (Delphi 13 / FMX).

  A procedural 16-frame atlas feeding twenty-three TSequenceAnimationBase
  instances at independent phases.

  Live: SPEED, PHASE, GLOW.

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
  _252_SequenceClockScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Sequence Clock';

  Scene := NewSequenceClockScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
