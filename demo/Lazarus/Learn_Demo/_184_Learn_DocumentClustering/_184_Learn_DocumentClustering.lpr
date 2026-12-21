program _184_Learn_DocumentClustering;

{
  Learn demo 184 - support-ticket topic clustering.
  Lazarus/FPC port.

  Chart: TF-IDF/PCA projection of the ticket corpus on the left, per-cluster
  keywords and purity/silhouette on the right; all drawn by Z.DrawEngine into
  one TMRaster and presented by the OpenGL control of LearnDemo.Host.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _184_Learn_DocumentClustering_preview.png   chart raster
    _184_Learn_DocumentClustering_ui.png        whole-window capture
    _184_Learn_DocumentClustering_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _184_Learn_DocumentClustering_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _184_Learn_DocumentClustering_Logic;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.DocumentClustering';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.DocumentClustering - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.DocumentClustering (480 synthetic tickets, 6 planted topics).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: TF-IDF + L2 rows, Z.Learn KMeans++ (8 restarts), Z.Learn PCA for the 2-D view.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
