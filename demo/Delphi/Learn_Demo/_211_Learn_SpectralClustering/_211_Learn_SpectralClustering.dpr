program _211_Learn_SpectralClustering;
{$APPTYPE GUI}
{
  Learn demo 211 - spectral clustering.

  Two interleaving moons are linked into a symmetric kNN graph, the normalized
  Laplacian is decomposed with Z.Learn SMatrixEVD, and KMeans labels the
  spectral embedding.  The window shows one static Z.DrawEngine raster.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The point cloud is generated in memory, so no
  data file has to be shipped next to the executable.

    _211_Learn_SpectralClustering_preview.png   chart raster
    _211_Learn_SpectralClustering_ui.png        whole-window capture
    _211_Learn_SpectralClustering_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _211_Learn_SpectralClustering_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _211_Learn_SpectralClustering_Logic;

var
  Form: TLearnDemoForm;
  Points: TSpectralPoints;
  Model: TSpectralModel;

begin
  Application.Initialize;
  Points := GenerateTwoMoons(160, 20261126);
  BuildSpectralModel(Points, Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.SpectralClustering - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SpectralClustering (two interleaving moons, 160 points).' + sLineBreak +
    'Chart: raw two-moon graph and the Laplacian eigenvector embedding.' + sLineBreak +
    'Algorithm: symmetric kNN graph, normalized Laplacian, SMatrixEVD, KMeans.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderSpectralClustering(Points, Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildSpectralReport(Points, Model);
    end;
  Form.Execute;
end.
