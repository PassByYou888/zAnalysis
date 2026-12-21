program _226_PlasmaField;

{
  Render_Demo 226 - Plasma Field.  Lazarus/FPC port of
  S:\Render_Demo\_226_PlasmaField (Delphi 13 / FMX).

  A 1280 x 720 plasma rebuilt every frame: four sine layers, one radial
  vignette, one 2048-entry palette.  The footer prints the measured build cost
  so the trade between texels and frame budget stays visible.

  Live: FREQ (field frequency), FLOW (vertical drift), PALETTE (ramp shift).
  Full-bleed page: the texture is drawn edge to edge and the chrome bands are
  laid over it, so DesignFixed = True.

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
  _226_PlasmaFieldScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Plasma Field';

  Scene := NewPlasmaFieldScene;
  RunDemo(Scene, True);
end.
