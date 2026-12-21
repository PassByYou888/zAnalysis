program _213_Learn_HOGFeatureLab;

{ Learn demo 213 - HOG descriptor laboratory.  Lazarus/FPC port.

  Chart: source image, THOG orientation viewer and the global 18-bin profile;
  all drawn by Z.DrawEngine into one TMRaster and presented by the OpenGL
  control of LearnDemo.Host.

  The unit exposes BuildHOGModel / RenderHOGFeatureLab / BuildHOGReport /
  FreeHOGModel (adapter callbacks below).  The model owns two rasters, so it is
  released explicitly before the program leaves.

  File policy: only the executable folder is touched and every artifact starts
  with the executable base name.

    _213_Learn_HOGFeatureLab_preview.png   chart raster
    _213_Learn_HOGFeatureLab_ui.png        whole-window capture
    _213_Learn_HOGFeatureLab_selftest.txt  check report (TOTAL_FAIL=0 = pass)
    _213_Learn_HOGFeatureLab_run.log       one line per run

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
  _213_Learn_HOGFeatureLab_Logic;

const
  CHART_WIDTH = 940;
  CHART_HEIGHT = 680;

var
  CachedModel: THOGModel;
  CacheReady: Boolean = False;

procedure EnsureCache;
begin
  if CacheReady then
      Exit;
  if not BuildHOGModel(CachedModel) then
      CachedModel.ModelOK := False;
  CacheReady := True;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
begin
  EnsureCache;
  Result := NewLearnCanvas;
  Result.SetSize(Width, Height, VDemoBg);
  RenderHOGFeatureLab(CachedModel, Result, Width, Height);
  Result.Flush;
end;

function RunSelfTest: string;
begin
  EnsureCache;
  Result := BuildHOGReport(CachedModel);
end;

var
  Form: TLearnDemoForm;

begin
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.HOGFeatureLab';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.HOGFeatureLab - Z.DrawEngine port', CHART_WIDTH, CHART_HEIGHT);
  Form.InfoText :=
    'Demo: Learn.HOGFeatureLab (synthetic gradient target, 14x14 cells, 18 bins).' + sLineBreak +
    'Chart: source image, library orientation viewer and the global orientation profile.' + sLineBreak +
    'Algorithm: Z.MemoryRaster.Histogram THOG; no classifier, this is the descriptor itself.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;

  { The model owns two rasters; release them before the process ends. }
  if CacheReady then
      FreeHOGModel(CachedModel);
end.
