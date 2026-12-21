program _611_CvTool_Hough;

{ CVTool demo - Hough circles.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _611_CvTool_Hough.exe --selftest
        builds the board, writes _611_CvTool_Hough_board.png, _611_CvTool_Hough_screen.png,
        _611_CvTool_Hough_selftest.txt and _611_CvTool_Hough_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _611_CvTool_Hough.exe --snapshot=<file>    board only, plus _snapshot.log
    _611_CvTool_Hough.exe --shot=<file>        one window capture, then exit
    _611_CvTool_Hough.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _611_CvTool_HoughForm;

{$R *.res}

var
  DemoForm: TCV611Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV611Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.