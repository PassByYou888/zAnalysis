program _213_Learn_HOGFeatureLab;
{$APPTYPE GUI}
{
  Learn demo 213 - HOG feature lab.

  A 96 x 96 synthetic image is described by the Z.MemoryRaster.Histogram THOG
  descriptor; the window shows the source shapes, the library orientation viewer
  and the global 18-bin profile.  There is no classifier here: the demo isolates
  the descriptor geometry.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The source image is drawn in memory, so no
  bitmap has to be shipped next to the executable.

    _213_Learn_HOGFeatureLab_preview.png   chart raster
    _213_Learn_HOGFeatureLab_ui.png        whole-window capture
    _213_Learn_HOGFeatureLab_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _213_Learn_HOGFeatureLab_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _213_Learn_HOGFeatureLab_Logic;

var
  Form: TLearnDemoForm;
  Model: THOGModel;

begin
  Application.Initialize;
  BuildHOGModel(Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.HOGFeatureLab - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.HOGFeatureLab (96 x 96 synthetic target, 8 x 8 cells).' + sLineBreak +
    'Chart: source shapes, THOG orientation viewer, global orientation profile.' + sLineBreak +
    'Algorithm: per-cell signed / unsigned gradient histograms from THOGTable.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderHOGFeatureLab(Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildHOGReport(Model);
    end;
  Form.Execute;
  FreeHOGModel(Model);
end.
