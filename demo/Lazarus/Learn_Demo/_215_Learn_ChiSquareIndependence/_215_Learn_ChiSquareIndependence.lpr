program _215_Learn_ChiSquareIndependence;

{ Learn demo 215 - chi-square test of independence.  Lazarus/FPC port.

  Chart: observed counts, expected counts, standardised residuals and each
  cell's contribution to chi-square, plus the decision cards; all drawn by
  Z.DrawEngine into one TMRaster and presented by the OpenGL control.

  The unit exposes AnalyzeContingency / RenderChiSquareIndependence /
  BuildChiSquareReport (adapter callbacks below).  The contingency record holds
  no managed fields, so the original FillChar reset is safe and was kept.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _215_Learn_ChiSquareIndependence_preview.png   chart raster
    _215_Learn_ChiSquareIndependence_ui.png        whole-window capture
    _215_Learn_ChiSquareIndependence_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _215_Learn_ChiSquareIndependence_run.log       one line per run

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
  _215_Learn_ChiSquareIndependence_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedModel: TContingencyModel;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  if not AnalyzeContingency(CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderChiSquareIndependence(CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildChiSquareReport(CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.ChiSquareIndependence';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.ChiSquareIndependence - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.ChiSquareIndependence (3 x 4 contingency table).' + sLineBreak +
    'Chart: observed, expected, standardised residuals and per-cell contributions.' + sLineBreak +
    'Algorithm: Pearson chi-square, Z.Learn ChiSquareCDistribution for the p value, Cramer V.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
