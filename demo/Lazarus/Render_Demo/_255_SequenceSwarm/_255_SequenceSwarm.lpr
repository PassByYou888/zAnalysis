program _255_SequenceSwarm;

{
  Render_Demo 255 - Sequence Swarm.  Lazarus/FPC port of
  S:\Render_Demo\_255_SequenceSwarm (Delphi 13 / FMX).

  Fourteen TBullet_SequenceAnimation objects on spiral paths, all sampling one
  8-frame atlas, replayed from zero every frame.

  Live: SPEED, ORBIT, PHASE.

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
  _255_SequenceSwarmScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Sequence Swarm';

  Scene := NewSequenceSwarmScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
