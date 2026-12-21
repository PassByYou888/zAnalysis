program _208_Learn_StatsTestLab;
{$APPTYPE GUI}
{
  Learn demo 208 - four statistical tests on one experiment.

  Two synthetic samples of 120 observations are run through a Student t test, a
  Mann-Whitney U test, an F style variance test and a Jarque-Bera normality test
  from Z.Learn; distributions, ECDF and the normal reference are drawn together
  with the resulting p values.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The samples are generated in memory, so no
  data file has to be shipped next to the executable.

    _208_Learn_StatsTestLab_preview.png   chart raster
    _208_Learn_StatsTestLab_ui.png        whole-window capture
    _208_Learn_StatsTestLab_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _208_Learn_StatsTestLab_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _208_Learn_StatsTestLab_Logic;

var
  Form: TLearnDemoForm;
  Samples: TStatsResult;
  Model: TStatsResult;

begin
  Application.Initialize;
  Samples := GenerateStatsSamples(120, 20261125);
  RunStatsTests(Samples, Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.StatsTestLab - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.StatsTestLab (two synthetic samples, 120 observations each).' + sLineBreak +
    'Chart: distributions, ECDF and p values for four statistical tests.' + sLineBreak +
    'Algorithm: t test, Mann-Whitney U, variance test and Jarque-Bera from Z.Learn.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderStatsTestLab(Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildStatsReport(Model);
    end;
  Form.Execute;
end.
