program _210_Learn_PCAImageCompression;

{ Learn demo 210 - PCA image compression.  Lazarus/FPC port.

  Chart: source image, reconstruction from K components, eigenvalue spectrum
  and cumulative energy; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  The unit exposes BuildPcaLab / RenderPcaLab / BuildPcaReport, so the host
  callbacks below are thin adapters.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _210_Learn_PCAImageCompression_preview.png   chart raster
    _210_Learn_PCAImageCompression_ui.png        whole-window capture
    _210_Learn_PCAImageCompression_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _210_Learn_PCAImageCompression_run.log       one line per run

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
  _210_Learn_PCAImageCompression_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedLab: TPcaLab;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedLab := BuildPcaLab;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderPcaLab(CachedLab, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildPcaReport(CachedLab);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.PCAImageCompression';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.PCAImageCompression - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.PCAImageCompression (overlapping 8x8 patches, 64-D basis).' + sLineBreak +
    'Chart: source image, reconstruction from the first K components, energy curves.' + sLineBreak +
    'Algorithm: PCABuildBasis from Z.Learn; overlapping patches averaged before RMSE.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
