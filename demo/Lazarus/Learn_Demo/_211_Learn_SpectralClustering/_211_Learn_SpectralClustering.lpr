program _211_Learn_SpectralClustering;

{ Learn demo 211 - spectral clustering on two moons.  Lazarus/FPC port.

  Chart: raw coordinate space beside the eigenvector embedding where the two
  moons become separable, with quality cards; all drawn by Z.DrawEngine into
  one TMRaster and presented by the OpenGL control of LearnDemo.Host.

  The unit exposes GenerateTwoMoons / BuildSpectralModel /
  RenderSpectralClustering / BuildSpectralReport (adapter callbacks below).

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _211_Learn_SpectralClustering_preview.png   chart raster
    _211_Learn_SpectralClustering_ui.png        whole-window capture
    _211_Learn_SpectralClustering_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _211_Learn_SpectralClustering_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  LearnDemo.Kit,
  _211_Learn_SpectralClustering_Logic;

const
  POINT_COUNT = 160;
  POINT_SEED = 20261126;
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedPoints: TSpectralPoints;
  CachedModel: TSpectralModel;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedPoints := GenerateTwoMoons(POINT_COUNT, POINT_SEED);
  if not BuildSpectralModel(CachedPoints, CachedModel) then
      CachedModel.FitOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderSpectralClustering(CachedPoints, CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildSpectralReport(CachedPoints, CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.SpectralClustering';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.SpectralClustering - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.SpectralClustering (160 points, two interleaved moons).' + sLineBreak +
    'Chart: raw coordinates beside the Laplacian eigenvector embedding.' + sLineBreak +
    'Algorithm: kNN graph, symmetric normalised Laplacian, SMatrixEVD, KMeans labelling.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
