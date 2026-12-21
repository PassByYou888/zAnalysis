program _206_Learn_LDAClassifier;

{ Learn demo 206 - Fisher discriminant projection.  Lazarus/FPC port.

  Chart: original feature space beside the Fisher projection with nearest
  centroid regions; all drawn by Z.DrawEngine into one TMRaster and presented
  by the OpenGL control of LearnDemo.Host.

  This unit exposes GenerateLdaPoints / TrainLdaModel / RenderLdaClassifier /
  BuildLdaReport, so the host callbacks below are thin adapters.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _206_Learn_LDAClassifier_preview.png   chart raster
    _206_Learn_LDAClassifier_ui.png        whole-window capture
    _206_Learn_LDAClassifier_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _206_Learn_LDAClassifier_run.log       one line per run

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
  _206_Learn_LDAClassifier_Logic;

const
  PER_CLASS = 60;
  POINT_SEED = 20261125;
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  { Shared between the two callbacks so the picture and the report describe the
    same trained model. }
  CachedPoints: TLdaPoints;
  CachedModel: TLdaResult;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  CachedPoints := GenerateLdaPoints(PER_CLASS, POINT_SEED);
  if not TrainLdaModel(CachedPoints, CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderLdaClassifier(CachedPoints, CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildLdaReport(CachedPoints, CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.LDAClassifier';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.LDAClassifier - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.LDAClassifier (3 classes, 60 points per class).' + sLineBreak +
    'Chart: original feature space beside the Fisher discriminant projection.' + sLineBreak +
    'Algorithm: multiclass FisherLDAN from Z.Learn, nearest-centroid decision rule.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
