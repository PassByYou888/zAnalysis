program _608_CvTool_Corners;

{ CVTool demo - Corner detectors.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _608_CvTool_Corners.exe --selftest
        builds the board, writes _608_CvTool_Corners_board.png, _608_CvTool_Corners_screen.png,
        _608_CvTool_Corners_selftest.txt and _608_CvTool_Corners_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _608_CvTool_Corners.exe --snapshot=<file>    board only, plus _snapshot.log
    _608_CvTool_Corners.exe --shot=<file>        one window capture, then exit
    _608_CvTool_Corners.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _608_CvTool_CornersForm;

{$R *.res}

var
  DemoForm: TCV608Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV608Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.