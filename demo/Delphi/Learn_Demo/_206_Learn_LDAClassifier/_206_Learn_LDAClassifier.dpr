program _206_Learn_LDAClassifier;
{$APPTYPE GUI}
{
  Learn demo 206 - Fisher discriminant projection.

  Three labelled clusters are projected with Z.Learn FisherLDAN; the original
  feature space and the discriminant space are shown side by side together with
  a nearest-centroid decision region so the projection stays interpretable.
  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The sample set is generated in memory, so no
  data file has to be shipped next to the executable.

    _206_Learn_LDAClassifier_preview.png   chart raster
    _206_Learn_LDAClassifier_ui.png        whole-window capture
    _206_Learn_LDAClassifier_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _206_Learn_LDAClassifier_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _206_Learn_LDAClassifier_Logic;

var
  Form: TLearnDemoForm;
  Points: TLdaPoints;
  Model: TLdaResult;

begin
  Application.Initialize;
  Points := GenerateLdaPoints(60, 20261125);
  TrainLdaModel(Points, Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.LDAClassifier - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.LDAClassifier (3 classes, 60 points per class).' + sLineBreak +
    'Chart: original feature space beside the Fisher discriminant projection.' + sLineBreak +
    'Algorithm: multiclass FisherLDAN from Z.Learn, nearest-centroid decision rule.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderLdaClassifier(Points, Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildLdaReport(Points, Model);
    end;
  Form.Execute;
end.
