program _209_Learn_DistortionCalibration;
{$APPTYPE GUI}
{
  Learn demo 209 - lens distortion calibration.

  A synthetic dot-grid and ring target is warped with a known barrel model, a
  polynomial forward-radius fit recovers the coefficient, and the radial inverse
  warp is applied so the corrected image can be compared with the ideal target.
  Rendering goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The target is generated in memory, so no bitmap
  has to be shipped next to the executable.

    _209_Learn_DistortionCalibration_preview.png   chart raster
    _209_Learn_DistortionCalibration_ui.png        whole-window capture
    _209_Learn_DistortionCalibration_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _209_Learn_DistortionCalibration_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _209_Learn_DistortionCalibration_Logic;

var
  Form: TLearnDemoForm;
  Lab: TDistortionLab;

begin
  Application.Initialize;
  Lab := BuildDistortionLab;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.DistortionCalibration - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.DistortionCalibration (synthetic dot-grid and ring target).' + sLineBreak +
    'Chart: warped target, fitted radius model and the corrected image.' + sLineBreak +
    'Algorithm: polynomial forward-radius fit followed by a radial inverse warp.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderDistortionLab(Lab, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildDistortionReport(Lab);
    end;
  Form.Execute;
end.
