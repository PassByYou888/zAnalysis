program _229_BloomGlow;

{
  Render_Demo 229 - Bloom and Glow.  Lazarus/FPC port of
  S:\Render_Demo\_229_BloomGlow (Delphi 13 / FMX).

  A dark gradient field with five light sources, each composited from five
  concentric ellipses.  No blur, no offscreen pass: the glow is explicit
  alpha compositing, which is the point of the demo.

  Live: GLOW (halo strength), ORBIT (lateral sway), CORE (core size).
  Full-bleed page: DesignFixed = True.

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
  _229_BloomGlowScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Bloom and Glow';

  Scene := NewBloomGlowScene;
  RunDemo(Scene, True);
end.
