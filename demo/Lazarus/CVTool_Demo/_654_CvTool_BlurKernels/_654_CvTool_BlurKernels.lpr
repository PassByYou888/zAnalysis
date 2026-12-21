program _654_CvTool_BlurKernels;

{ CVTool demo - Blur: box, gaussian, median, bilateral.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _654_CvTool_BlurKernels.exe --selftest
        builds the board, writes _654_CvTool_BlurKernels_board.png, _654_CvTool_BlurKernels_screen.png,
        _654_CvTool_BlurKernels_selftest.txt and _654_CvTool_BlurKernels_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _654_CvTool_BlurKernels.exe --snapshot=<file>    board only, plus _snapshot.log
    _654_CvTool_BlurKernels.exe --shot=<file>        one window capture, then exit
    _654_CvTool_BlurKernels.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _654_CvTool_BlurKernelsForm;

{$R *.res}

var
  DemoForm: TCV654Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV654Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.