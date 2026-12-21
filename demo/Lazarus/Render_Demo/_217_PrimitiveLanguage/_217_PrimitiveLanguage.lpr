program _217_PrimitiveLanguage;

{
  Render_Demo 217 - Primitive Language.  Lazarus/FPC port of
  S:\Render_Demo\_217_PrimitiveLanguage (Delphi 13 / FMX).

  What this program is
  --------------------
  A live page that surveys the core Z.DrawEngine commands: stroke weights,
  rotated boxes, a filled star polygon, and alpha compositing.  Three live
  parameters (STROKE, SPIN, ALPHA) are driven from the deck in the sidebar.

  What changed against the FMX original
  -------------------------------------
    * the scenes are pure Z.DrawEngine calls, so they port unchanged; only the
      host changed: TPaintBox + TDrawEngineInterface_FMX became a GL surface
      (TDrawEngine_OpenGL, X:\render\LCL_Opengl);
    * the design is authored in 1600 x 900 and presented by the backend's design
      space, which scales the viewport instead of resampling a bitmap;
    * this demo is the first one to draw the live page with GL commands straight
      from Z.DrawEngine (DirectLive): no page-sized bitmap is ever rasterized,
      packed or uploaded.  The unattended frames still go through the software
      rasterizer so the signed-off PNGs keep their exact pixels;
    * UI text is at least 12 pt (owner rule), so the deck is 360 px wide instead
      of 320.

  Automation
  ----------
    --auto [-frames=N]     render N deterministic frames at 1600x900 beside the
                           exe as <exe>_frame_NN.png, write <exe>_run.log, exit
    --ui-shot[=<file>]     show the live window, capture it, exit
    --deck-test            drive every deck control and log the result
    --p0=<v> --p1=<v> --p2=<v>   preset live parameters
    --speed=<v>            time scale, 0.2 .. 2.0

  Every file this demo reads or writes sits in the exe folder and starts with the
  exe base name; no absolute path is ever built.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _217_PrimitiveLanguageScene;

var
  Scene: TDemoScene;

begin
  { Tracing starts before the form exists: when an unattended run dies during
    form streaming, this is the only place that can say so. }
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Primitive Language';

  { The scene declares its own live parameters, so it is created before the
    command line is parsed: --p0/--p1/--p2 need real ranges to clamp against. }
  Scene := NewPrimitiveLanguageScene;
  { True, True: fixed 1600x900 design, and the live page is drawn by GL. }
  RunDemo(Scene, True, True);
end.
