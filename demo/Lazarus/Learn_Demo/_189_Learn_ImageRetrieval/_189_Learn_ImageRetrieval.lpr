program _189_Learn_ImageRetrieval;

{
  Learn demo 189 - SIFT image retrieval with KD-tree voting.
  Lazarus/FPC port.

  Chart: gallery thumbnails, query cards with predicted class, KD vote counts
  and matcher inliers; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _189_Learn_ImageRetrieval_preview.png   chart raster
    _189_Learn_ImageRetrieval_ui.png        whole-window capture
    _189_Learn_ImageRetrieval_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _189_Learn_ImageRetrieval_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _189_Learn_ImageRetrieval_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.ImageRetrieval';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.ImageRetrieval - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.ImageRetrieval (synthetic cards with six geometric symbols).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.SIFT descriptors, Z.Learn.KDTree voting, one-to-one matcher inliers.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
