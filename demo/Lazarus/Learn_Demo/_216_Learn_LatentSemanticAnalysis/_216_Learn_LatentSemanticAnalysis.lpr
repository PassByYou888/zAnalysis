program _216_Learn_LatentSemanticAnalysis;

{ Learn demo 216 - latent semantic analysis.  Lazarus/FPC port.

  Chart: document map from the first two left singular vectors, cosine
  similarity matrix and the rank-3 reconstruction error; all drawn by
  Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  The unit exposes BuildLSAModel / RenderLatentSemanticAnalysis /
  BuildLSAReport (adapter callbacks below).  TLSAModel only holds dynamic
  arrays, so the original FillChar reset is harmless and was kept.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _216_Learn_LatentSemanticAnalysis_preview.png   chart raster
    _216_Learn_LatentSemanticAnalysis_ui.png        whole-window capture
    _216_Learn_LatentSemanticAnalysis_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _216_Learn_LatentSemanticAnalysis_run.log       one line per run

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
  _216_Learn_LatentSemanticAnalysis_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedModel: TLSAModel;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  if not BuildLSAModel(CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderLatentSemanticAnalysis(CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildLSAReport(CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.LatentSemanticAnalysis';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.LatentSemanticAnalysis - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.LatentSemanticAnalysis (term-document matrix, rank-3 truncation).' + sLineBreak +
    'Chart: document map from the first two left singular vectors, cosine matrix, error.' + sLineBreak +
    'Algorithm: Z.Learn SVD of a weighted term-document matrix; text LSA, not image PCA.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
