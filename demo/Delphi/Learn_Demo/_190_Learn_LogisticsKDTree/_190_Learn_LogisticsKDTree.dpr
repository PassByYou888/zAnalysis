program _190_Learn_LogisticsKDTree;
{$APPTYPE GUI}
{
  Learn demo 190 - KD-tree nearest facility search.

  A synthetic delivery network (facilities plus delivery points placed in a city
  grid) is indexed with Z.Learn.KDTree; every delivery is matched to its nearest
  facility and the result is compared against a brute force reference.  Build
  time, query time, projection error and distance percentiles are reported.
  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _190_Learn_LogisticsKDTree_preview.png   chart raster
    _190_Learn_LogisticsKDTree_ui.png        whole-window capture
    _190_Learn_LogisticsKDTree_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _190_Learn_LogisticsKDTree_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _190_Learn_LogisticsKDTree_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.LogisticsKDTree - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.LogisticsKDTree (synthetic facilities and delivery points).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn KD-tree nearest neighbour, checked against brute force.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnBuild :=
    function(const Width, Height: Integer): TLearnCanvas
    begin
      Result := BuildDemoChart(Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := RunSelfTest;
    end;
  Form.Execute;
end.
