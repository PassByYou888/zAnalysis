program _187_Learn_GameDecisionTree;
{$APPTYPE GUI}
{
  Learn demo 187 - RTS squad decision tree.

  1800 tactical observations are used to grow a shallow CART policy tree over
  five actions and eight features; the leaf posterior is blended with a tactical
  utility model and four policies fight 240 deterministic skirmishes.  Rendering
  goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.

    _187_Learn_GameDecisionTree_preview.png   chart raster
    _187_Learn_GameDecisionTree_ui.png        whole-window capture
    _187_Learn_GameDecisionTree_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _187_Learn_GameDecisionTree_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils, System.Classes,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _187_Learn_GameDecisionTree_Logic;
var
  Form: TLearnDemoForm;
begin
  Application.Initialize;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.GameDecisionTree - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.GameDecisionTree (1800 samples, 5 actions, 240 battles).' + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Algorithm: Z.Learn.DecisionTree CART policy blended with tactical utility.' + sLineBreak +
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
