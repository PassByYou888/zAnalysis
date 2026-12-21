program _222_ParticleField;

{
  Render_Demo 222 - Particle Field.  Lazarus/FPC port of
  S:\Render_Demo\_222_ParticleField (Delphi 13 / FMX).

  A 700 particle fire emitter fed by an 8 frame sequence texture that is built in
  code, advanced by 120 fixed 1/60 s steps with a pinned RandSeed, so every run -
  and every --auto frame - is reproducible.

  Live: COUNT (cap), SPEED (emission/motion), FLOW (lean).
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
  _222_ParticleFieldScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Particle Field';

  Scene := NewParticleFieldScene;
  RunDemo(Scene, True);
end.
