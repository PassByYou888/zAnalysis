program _629_CvTool_Motion3D;

{ CVTool demo - Phase correlate, optical flow, homography, projection.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _629_CvTool_Motion3D.exe --selftest
        builds the board, writes _629_CvTool_Motion3D_board.png, _629_CvTool_Motion3D_screen.png,
        _629_CvTool_Motion3D_selftest.txt and _629_CvTool_Motion3D_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _629_CvTool_Motion3D.exe --snapshot=<file>    board only, plus _snapshot.log
    _629_CvTool_Motion3D.exe --shot=<file>        one window capture, then exit
    _629_CvTool_Motion3D.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _629_CvTool_Motion3DForm;

{$R *.res}

var
  DemoForm: TCV629Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV629Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.