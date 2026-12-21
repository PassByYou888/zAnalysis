program _209_Learn_DistortionCalibration;

{ Learn demo 209 - lens distortion calibration.  Lazarus/FPC port.

  Chart: ideal target, distorted capture and the corrected image side by side
  with the radial curve; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  The unit exposes BuildDistortionLab / RenderDistortionLab /
  BuildDistortionReport, so the host callbacks below are thin adapters.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _209_Learn_DistortionCalibration_preview.png   chart raster
    _209_Learn_DistortionCalibration_ui.png        whole-window capture
    _209_Learn_DistortionCalibration_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _209_Learn_DistortionCalibration_run.log       one line per run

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
  _209_Learn_DistortionCalibration_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedLab: TDistortionLab;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedLab := BuildDistortionLab;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderDistortionLab(CachedLab, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildDistortionReport(CachedLab);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.DistortionCalibration';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.DistortionCalibration - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.DistortionCalibration (synthetic dot-grid and ring target).' + sLineBreak +
    'Chart: ideal target, distorted capture and the inverse-warped correction.' + sLineBreak +
    'Algorithm: polynomial radial model fitted from calibration pairs, inverse warp applied.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
