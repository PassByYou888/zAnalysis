program _215_Learn_ChiSquareIndependence;
{$APPTYPE GUI}
{
  Learn demo 215 - chi-square independence test.

  A 3 x 4 contingency table is tested with the Pearson chi-square statistic; the
  window draws the observed counts, the expected counts, the standardized
  residuals and the per-cell contributions.  The tail probability comes from
  Z.Learn ChiSquareCDistribution.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The table is a compile-time constant, so no
  data file has to be shipped next to the executable.

    _215_Learn_ChiSquareIndependence_preview.png   chart raster
    _215_Learn_ChiSquareIndependence_ui.png        whole-window capture
    _215_Learn_ChiSquareIndependence_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _215_Learn_ChiSquareIndependence_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _215_Learn_ChiSquareIndependence_Logic;

var
  Form: TLearnDemoForm;
  Model: TContingencyModel;

begin
  Application.Initialize;
  AnalyzeContingency(Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.ChiSquareIndependence - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ChiSquareIndependence (3 x 4 contingency table).' + sLineBreak +
    'Chart: observed counts, standardized residuals, cell chi-square contributions.' + sLineBreak +
    'Algorithm: Pearson chi-square, df=(r-1)(c-1), tail from ChiSquareCDistribution.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderChiSquareIndependence(Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildChiSquareReport(Model);
    end;
  Form.Execute;
end.
