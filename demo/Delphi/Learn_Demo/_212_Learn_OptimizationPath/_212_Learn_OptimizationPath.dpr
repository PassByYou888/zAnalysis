program _212_Learn_OptimizationPath;
{$APPTYPE GUI}
{
  Learn demo 212 - Levenberg-Marquardt optimization path.

  Z.Learn MinLM minimizes the Rosenbrock function with an analytic gradient and
  Hessian; every accepted iterate is recorded and drawn over the cost
  landscape, next to the convergence curve.  Output is one static raster.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The problem is defined in code, so no data
  file has to be shipped next to the executable.

    _212_Learn_OptimizationPath_preview.png   chart raster
    _212_Learn_OptimizationPath_ui.png        whole-window capture
    _212_Learn_OptimizationPath_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _212_Learn_OptimizationPath_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _212_Learn_OptimizationPath_Logic;

var
  Form: TLearnDemoForm;
  Model: TOptModel;

begin
  Application.Initialize;
  RunRosenbrockLM(Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.OptimizationPath - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.OptimizationPath (Rosenbrock valley, Levenberg-Marquardt).' + sLineBreak +
    'Chart: cost landscape, accepted LM iterates and the convergence curve.' + sLineBreak +
    'Algorithm: Z.Learn MinLM with analytic gradient and Hessian.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderOptimizationPath(Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildOptimizationReport(Model);
    end;
  Form.Execute;
end.
