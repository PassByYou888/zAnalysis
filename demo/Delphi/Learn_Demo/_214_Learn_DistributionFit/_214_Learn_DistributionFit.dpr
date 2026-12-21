program _214_Learn_DistributionFit;
{$APPTYPE GUI}
{
  Learn demo 214 - distribution fit.

  A contaminated normal sample is fitted with a normal and a Student-t model;
  the KS distance, the empirical CDF and a normal QQ plot expose the tail
  mismatch.  Every CDF and inverse-CDF call comes from Z.Learn.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The sample is generated from a fixed seed in
  memory, so no data file has to be shipped next to the executable.

    _214_Learn_DistributionFit_preview.png   chart raster
    _214_Learn_DistributionFit_ui.png        whole-window capture
    _214_Learn_DistributionFit_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _214_Learn_DistributionFit_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _214_Learn_DistributionFit_Logic;

var
  Form: TLearnDemoForm;
  Model: TDistModel;

begin
  Application.Initialize;
  BuildDistributionFit(Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.DistributionFit - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.DistributionFit (contaminated normal sample, fixed seed).' + sLineBreak +
    'Chart: histogram with two fits, ECDF comparison, normal QQ plot.' + sLineBreak +
    'Algorithm: Z.Learn NormalDistribution / StudentTDistribution; KS grid search.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderDistributionFit(Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildDistributionReport(Model);
    end;
  Form.Execute;
end.
