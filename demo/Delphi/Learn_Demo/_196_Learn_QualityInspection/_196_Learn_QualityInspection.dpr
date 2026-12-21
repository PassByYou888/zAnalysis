program _196_Learn_QualityInspection;
{$APPTYPE GUI}
{
  Learn demo 196 - visual quality inspection.

  Synthetic part images for three defect classes are described with HOG
  features, a multi-class classifier is trained on 36 samples per class and the
  held-out parts are shown on a contact sheet with predicted and true labels;
  a centroid baseline and a 0-based label diagnostic are printed as well.
  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  All part images are generated in memory, so no
  bitmap has to be shipped next to the executable.

    _196_Learn_QualityInspection_preview.png   chart raster
    _196_Learn_QualityInspection_ui.png        whole-window capture
    _196_Learn_QualityInspection_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _196_Learn_QualityInspection_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _196_Learn_QualityInspection_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.QualityInspection - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.QualityInspection (synthetic part images, 3 defect classes).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: HOG features plus multi-class classification, with a centroid baseline.' + sLineBreak +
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
