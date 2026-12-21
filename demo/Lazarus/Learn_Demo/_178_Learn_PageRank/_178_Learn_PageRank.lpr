program _178_Learn_PageRank;

{
  Learn demo 178 - PageRank.  Lazarus/FPC port.

  The chart keeps the historical Learn page geometry but every primitive goes
  through Z.DrawEngine (TLearnCanvas -> TMRaster), and the finished raster is
  presented by the Z.DrawEngine OpenGL control in LearnDemo.Host.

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

{$MODE DELPHI}{$H+}

uses
  Interfaces, Forms, SysUtils,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _178_Learn_PageRank_Logic;

var
  Form: TLearnDemoForm;

begin
  { The window layout is declared in LearnDemo.Host.lfm, so the form comes from
    the form loader.  LCL creates it immediately, unlike FMX. }
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Learn.PageRank';

  Application.CreateForm(TLearnDemoForm, Form);
  Form.InitUI('Learn.PageRank - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PageRank (16-node influence graph).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine, presented by the OpenGL control.' + sLineBreak +
    'Algorithm: Z.Learn.PageRank power iteration, damping 0.85, 1e-9 tolerance.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  { Plain function addresses: FPC 3.2 has no anonymous methods, so the host
    takes unit level callbacks instead of the Delphi closures. }
  Form.OnBuild := @BuildDemoChart;
  Form.OnReport := @RunSelfTest;
  Form.Execute;
end.
