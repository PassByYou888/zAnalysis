program _223_AlphaBlend;

{
  Render_Demo 223 - Alpha and Blend.  Lazarus/FPC port of
  S:\Render_Demo\_223_AlphaBlend (Delphi 13 / FMX).

  Source-over on a 16 px checker: four alpha steps, three overlapping discs and
  a glass panel made of 18 gradient slices, with the blend formula printed on
  the page so the picture and the arithmetic cannot disagree.

  Live: ALPHA (multiplier), SHIFT (layer offset), MOTION (phase amplitude).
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
  _223_AlphaBlendScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Alpha and Blend';

  Scene := NewAlphaBlendScene;
  RunDemo(Scene, True);
end.
