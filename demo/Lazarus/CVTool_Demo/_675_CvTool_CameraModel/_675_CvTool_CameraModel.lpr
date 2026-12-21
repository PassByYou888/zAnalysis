program _675_CvTool_CameraModel;

{ CVTool demo - Camera model: Rodrigues, project, undistort.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _675_CvTool_CameraModel.exe --selftest
        builds the board, writes _675_CvTool_CameraModel_board.png, _675_CvTool_CameraModel_screen.png,
        _675_CvTool_CameraModel_selftest.txt and _675_CvTool_CameraModel_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _675_CvTool_CameraModel.exe --snapshot=<file>    board only, plus _snapshot.log
    _675_CvTool_CameraModel.exe --shot=<file>        one window capture, then exit
    _675_CvTool_CameraModel.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _675_CvTool_CameraModelForm;

{$R *.res}

var
  DemoForm: TCV675Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV675Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.