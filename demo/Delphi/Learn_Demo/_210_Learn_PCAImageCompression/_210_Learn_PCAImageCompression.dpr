program _210_Learn_PCAImageCompression;
{$APPTYPE GUI}
{
  Learn demo 210 - PCA image compression.

  A 96 x 96 target is cut into overlapping 8 x 8 patches, Z.Learn PCABuildBasis
  returns the eigen-spectrum and principal directions, and the image is rebuilt
  with K = 4, 16 and 48 components next to the capture-energy curve.  Rendering
  goes through Z.DrawEngine.

  File policy: only the executable folder is touched, and every artifact starts
  with the executable base name.  The source image is generated in memory, so no
  bitmap has to be shipped next to the executable.

    _210_Learn_PCAImageCompression_preview.png   chart raster
    _210_Learn_PCAImageCompression_ui.png        whole-window capture
    _210_Learn_PCAImageCompression_selftest.txt  check report (TOTAL_FAIL=0 pass)
    _210_Learn_PCAImageCompression_run.log       one line per run

  Command line:
    --selftest        render, write the four artifacts above, then exit 0 or 1
    --shot=<file>     show the window, capture it to <file>, then exit
}
uses
  System.SysUtils,
  FMX.Forms,
  LearnDemo.Host,
  LearnDemo.Canvas,
  _210_Learn_PCAImageCompression_Logic;

var
  Form: TLearnDemoForm;
  Lab: TPcaLab;

begin
  Application.Initialize;
  Lab := BuildPcaLab;

  { The window layout is declared in LearnDemo.Host.fmx, so the form comes from
    the form loader.  FMX defers CreateForm until Application.Run, and this demo
    draws before the message loop, so RealCreateForms forces the instance now. }
  Application.CreateForm(TLearnDemoForm, Form);
  Application.RealCreateForms;
  Form.InitUI('Learn.PCAImageCompression - Z.DrawEngine port', 940, 680);
  Form.InfoText :=
    'Demo: Learn.PCAImageCompression (96 x 96 target, 8 x 8 patches).' + sLineBreak +
    'Chart: source image and the K = 4 / 16 / 48 PCA reconstructions.' + sLineBreak +
    'Algorithm: PCABuildBasis on patches with overlap-averaged reconstruction.' + sLineBreak +
    'Files: <exe>_preview.png, <exe>_ui.png, <exe>_selftest.txt, <exe>_run.log.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  Form.OnRender :=
    procedure(const Canvas: TLearnCanvas; const Width, Height: Integer)
    begin
      RenderPcaLab(Lab, Canvas, Width, Height);
    end;
  Form.OnReport :=
    function: string
    begin
      Result := BuildPcaReport(Lab);
    end;
  Form.Execute;
  Lab.Free;
end.
