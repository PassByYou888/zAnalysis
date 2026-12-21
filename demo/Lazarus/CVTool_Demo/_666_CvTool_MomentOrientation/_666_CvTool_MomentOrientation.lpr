program _666_CvTool_MomentOrientation;

{ CVTool demo - Moments: which way the blob points.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _666_CvTool_MomentOrientation.exe --selftest
        builds the board, writes _666_CvTool_MomentOrientation_board.png, _666_CvTool_MomentOrientation_screen.png,
        _666_CvTool_MomentOrientation_selftest.txt and _666_CvTool_MomentOrientation_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _666_CvTool_MomentOrientation.exe --snapshot=<file>    board only, plus _snapshot.log
    _666_CvTool_MomentOrientation.exe --shot=<file>        one window capture, then exit
    _666_CvTool_MomentOrientation.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _666_CvTool_MomentOrientationForm;

{$R *.res}

var
  DemoForm: TCV666Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV666Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.