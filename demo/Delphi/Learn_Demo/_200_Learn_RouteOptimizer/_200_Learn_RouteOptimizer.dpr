program _200_Learn_RouteOptimizer;
{$APPTYPE GUI}
{
  Learn demo 200 - delivery route optimiser.

  A synthetic depot plus stop set is solved twice: greedy nearest neighbour and
  2-opt local search.  Both tours are validated as permutations, total lengths
  and the improvement ratio are reported, and the improvement history is drawn.
  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _200_Learn_RouteOptimizer_preview.png   chart raster
    _200_Learn_RouteOptimizer_ui.png        whole-window capture
    _200_Learn_RouteOptimizer_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _200_Learn_RouteOptimizer_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _200_Learn_RouteOptimizer_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.RouteOptimizer - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.RouteOptimizer (synthetic depot and stops).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: nearest neighbour construction followed by 2-opt local search.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild :=
    function(const Width, Height: Integer): TLearnCanvas
    begin
      Result := BuildDemoChart(Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := RunSelfTest;
    end;
  Form.Execute;
end.
