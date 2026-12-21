program _205_Learn_SVMKernelLab;

{ Learn demo 205 - linear versus RBF SVM decision surfaces.  Lazarus/FPC port.

  Chart: two decision surfaces on the same concentric-ring data, accuracy and
  support-vector counts; all drawn by Z.DrawEngine into one TMRaster and
  presented by the OpenGL control of LearnDemo.Host.

  This unit differs from most Learn demos: it exposes
  GenerateRingPoints / TrainKernelModels / RenderSVMKernelLab / BuildSVMKernelReport
  instead of the usual BuildDemoChart / RunSelfTest pair, so the two host
  callbacks below are thin adapters around it.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _205_Learn_SVMKernelLab_preview.png   chart raster
    _205_Learn_SVMKernelLab_ui.png        whole-window capture
    _205_Learn_SVMKernelLab_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _205_Learn_SVMKernelLab_run.log       one line per run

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
  _205_Learn_SVMKernelLab_Logic;

const
  POINT_COUNT = 160;
  POINT_SEED = 20261125;
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  { The point cloud and the two trained models are shared by both callbacks so
    the picture and the report always describe the same run. }
  CachedPoints: TSVMPoints;
  CachedModel: TSVMKernelResult;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedPoints := GenerateRingPoints(POINT_COUNT, POINT_SEED);
  if not TrainKernelModels(CachedPoints, CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderSVMKernelLab(CachedPoints, CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildSVMKernelReport(CachedPoints, CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.SVMKernelLab';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.SVMKernelLab - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.SVMKernelLab (160 concentric-ring samples).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.SVM linear kernel versus RBF kernel on one shared budget.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
