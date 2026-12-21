program _185_Learn_FormulaLab;
{$APPTYPE GUI}
{
  Learn demo 185 - formula fitting lab.

  A deterministic sample series is parsed from text, fitted with a cubic
  polynomial through the stable solver, cross-checked against the normal
  equation solver and validated on a five-point holdout.  Rendering uses
  Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _185_Learn_FormulaLab_preview.png   chart raster
    _185_Learn_FormulaLab_ui.png        whole-window capture
    _185_Learn_FormulaLab_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _185_Learn_FormulaLab_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _185_Learn_FormulaLab_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.FormulaLab - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.FormulaLab (24-point synthetic series).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn.Formula cubic fit, stable solver vs normal equation.' + sLineBreak +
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
