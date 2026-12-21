program _189_Learn_ImageRetrieval;
{$APPTYPE GUI}
{
  Learn demo 189 - content based image retrieval.

  Six synthetic texture classes are rendered in memory, described with a compact
  binary descriptor, indexed with a Z.Learn KD-tree and matched against query
  images under rotation and scale change; recall@1, recall@3, inlier counts and
  the KD-tree agreement rate are reported.  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  No image file is read from disk - the gallery
  is generated procedurally, so the executable is portable on its own.

    _189_Learn_ImageRetrieval_preview.png   chart raster
    _189_Learn_ImageRetrieval_ui.png        whole-window capture
    _189_Learn_ImageRetrieval_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _189_Learn_ImageRetrieval_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _189_Learn_ImageRetrieval_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.ImageRetrieval - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ImageRetrieval (6 synthetic classes, rotated and rescaled queries).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: binary descriptor + KD-tree index from Z.Learn, then vote scoring.' + sLineBreak +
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
