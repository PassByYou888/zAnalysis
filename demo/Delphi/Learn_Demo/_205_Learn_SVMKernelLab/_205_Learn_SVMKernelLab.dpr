program _205_Learn_SVMKernelLab;
{$APPTYPE GUI}
{
  Learn demo 205 - linear versus RBF kernel boundary.

  Two concentric rings are trained twice with the same C-SVM: a linear kernel can
  only cut the plane with one line, while an RBF kernel closes a boundary around
  the inner ring.  Both decision surfaces are rendered on the same scale together
  with training accuracy and support-vector counts.  Rendering goes through
  Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The sample set is generated in memory, so no
  data file has to be shipped next to the executable.

    _205_Learn_SVMKernelLab_preview.png   chart raster
    _205_Learn_SVMKernelLab_ui.png        whole-window capture
    _205_Learn_SVMKernelLab_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _205_Learn_SVMKernelLab_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _205_Learn_SVMKernelLab_Logic;

var
  Form: TLearnDemoForm;
  Points: TSVMPoints;
  Model: TSVMKernelResult;

begin
  Application.Initialize;
  Points := GenerateRingPoints(160, 20261125);
  TrainKernelModels(Points, Model);

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.SVMKernelLab - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.SVMKernelLab (160 concentric-ring samples).' + sLineBreak +
    'Chart: linear and RBF decision surfaces rendered as one static raster.' + sLineBreak +
    'Algorithm: C-SVM with linear and RBF kernels from Z.Learn.SVM.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderSVMKernelLab(Points, Model, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildSVMKernelReport(Points, Model);
    end;
  Form.Execute;
end.
