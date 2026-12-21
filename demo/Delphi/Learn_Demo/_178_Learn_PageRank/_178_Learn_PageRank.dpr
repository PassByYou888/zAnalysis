program _178_Learn_PageRank;
{$APPTYPE GUI}
{
  Learn demo 178 - PageRank.

  The chart keeps the historical Learn page geometry but every primitive now
  goes through Z.DrawEngine (TLearnCanvas -> TMRaster), and the finished raster
  is shown by one FMX TImage.

  File policy: the demo reads and writes only in the folder that contains the
  executable, and every artifact starts with the executable base name, so the
  exe can be copied anywhere on its own.

    _178_Learn_PageRank_preview.png   chart raster
    _178_Learn_PageRank_ui.png        whole-window capture
    _178_Learn_PageRank_selftest.txt  check report (TOTAL_FAIL=0 means pass)
    _178_Learn_PageRank_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _178_Learn_PageRank_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.PageRank - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PageRank (16-node influence graph).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn.PageRank power iteration, damping 0.85, 1e-9 tolerance.' + sLineBreak +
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
