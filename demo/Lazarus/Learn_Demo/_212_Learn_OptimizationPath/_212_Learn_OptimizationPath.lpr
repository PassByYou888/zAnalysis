program _212_Learn_OptimizationPath;

{ Learn demo 212 - Levenberg-Marquardt path over the Rosenbrock valley.
  Lazarus/FPC port.

  Chart: log-scaled cost landscape with every accepted iterate, convergence
  cards and the termination reason; all drawn by Z.DrawEngine into one
  TMRaster and presented by the OpenGL control of LearnDemo.Host.

  The unit exposes RunRosenbrockLM / RenderOptimizationPath /
  BuildOptimizationReport (adapter callbacks below).

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _212_Learn_OptimizationPath_preview.png   chart raster
    _212_Learn_OptimizationPath_ui.png        whole-window capture
    _212_Learn_OptimizationPath_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _212_Learn_OptimizationPath_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  LearnDemo.Kit,
  _212_Learn_OptimizationPath_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedModel: TOptModel;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  if not RunRosenbrockLM(CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderOptimizationPath(CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildOptimizationReport(CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.OptimizationPath';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.OptimizationPath - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.OptimizationPath (Levenberg-Marquardt on the Rosenbrock function).' + sLineBreak +
    'Chart: log-scaled cost surface with every accepted iterate of one run.' + sLineBreak +
    'Algorithm: Z.Learn LM solver; path, iteration count and termination are all real.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
