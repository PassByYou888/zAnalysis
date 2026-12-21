program _188_Learn_GeoHotspotDBSCAN;
{$APPTYPE GUI}
{
  Learn demo 188 - DBSCAN geo hotspot detection.

  560 projected points (4 planted hotspots of 120 points plus 80 background
  points) are clustered with eps = 350 m and minPts = 8; purity, hotspot recall,
  noise precision and a silhouette estimate are reported.  Rendering goes
  through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _188_Learn_GeoHotspotDBSCAN_preview.png   chart raster
    _188_Learn_GeoHotspotDBSCAN_ui.png        whole-window capture
    _188_Learn_GeoHotspotDBSCAN_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _188_Learn_GeoHotspotDBSCAN_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _188_Learn_GeoHotspotDBSCAN_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.GeoHotspotDBSCAN - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.GeoHotspotDBSCAN (560 points, 4 hotspots, eps = 350 m, minPts = 8).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn.DBSCAN over WGS84 coordinates projected to local metres.' + sLineBreak +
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
