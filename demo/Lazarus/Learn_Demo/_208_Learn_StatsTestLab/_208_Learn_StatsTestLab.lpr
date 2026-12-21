program _208_Learn_StatsTestLab;

{ Learn demo 208 - four statistical tests side by side.  Lazarus/FPC port.

  Chart: sample distributions, rank view, spread and tail shape with the four
  p-values; all drawn by Z.DrawEngine into one TMRaster and presented by the
  OpenGL control of LearnDemo.Host.

  The unit exposes GenerateStatsSamples / RunStatsTests / RenderStatsTestLab /
  BuildStatsReport, so the host callbacks below are thin adapters.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _208_Learn_StatsTestLab_preview.png   chart raster
    _208_Learn_StatsTestLab_ui.png        whole-window capture
    _208_Learn_StatsTestLab_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _208_Learn_StatsTestLab_run.log       one line per run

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
  _208_Learn_StatsTestLab_Logic;

const
  SAMPLE_COUNT = 120;
  SAMPLE_SEED = 20261125;
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedSamples: TStatsResult;
  CachedModel: TStatsResult;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedSamples := GenerateStatsSamples(SAMPLE_COUNT, SAMPLE_SEED);
  { Samples is const and Model is out, so they must not be the same record. }
  RunStatsTests(CachedSamples, CachedModel);
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderStatsTestLab(CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildStatsReport(CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.StatsTestLab';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.StatsTestLab - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.StatsTestLab (two samples of 120 observations).' + sLineBreak +
    'Chart: t test, Mann-Whitney U, variance test and Jarque-Bera on one page.' + sLineBreak +
    'Algorithm: statistics helpers from Z.Learn; p values shown as evidence, not verdicts.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
