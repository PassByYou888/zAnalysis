program _214_Learn_DistributionFit;

{ Learn demo 214 - normal versus Student-t distribution fit.  Lazarus/FPC port.

  Chart: histogram with both fitted densities, empirical CDF comparison and the
  normal QQ plot; all drawn by Z.DrawEngine into one TMRaster and presented by
  the OpenGL control of LearnDemo.Host.

  The unit exposes BuildDistributionFit / RenderDistributionFit /
  BuildDistributionReport (adapter callbacks below).

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _214_Learn_DistributionFit_preview.png   chart raster
    _214_Learn_DistributionFit_ui.png        whole-window capture
    _214_Learn_DistributionFit_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _214_Learn_DistributionFit_run.log       one line per run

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
  _214_Learn_DistributionFit_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedModel: TDistModel;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  if not BuildDistributionFit(CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderDistributionFit(CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildDistributionReport(CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.DistributionFit';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.DistributionFit - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.DistributionFit (heavy-tailed sample, fixed seed).' + sLineBreak +
    'Chart: histogram with normal and Student-t fits, CDF error and a QQ plot.' + sLineBreak +
    'Algorithm: moment-matched normal versus grid-searched t, Kolmogorov-Smirnov distance.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
