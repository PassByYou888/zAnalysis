program _184_Learn_DocumentClustering;
{$APPTYPE GUI}
{
  Learn demo 184 - support ticket topic clustering.

  480 synthetic tickets are turned into a TF-IDF matrix, clustered with KMeans++
  and projected to two dimensions with PCA.  Purity and silhouette are measured
  against planted topics the clustering never sees.  Rendering uses Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _184_Learn_DocumentClustering_preview.png   chart raster
    _184_Learn_DocumentClustering_ui.png        whole-window capture
    _184_Learn_DocumentClustering_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _184_Learn_DocumentClustering_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _184_Learn_DocumentClustering_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.DocumentClustering - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.DocumentClustering (480 tickets, 6 planted topics).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: TF-IDF -> Z.Learn.KM KMeans++ -> PCA 2-D projection.' + sLineBreak +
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
