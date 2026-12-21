program _639_CvTool_CannyParams;

{ CVTool demo - Canny: aperture, hysteresis, L1 or L2.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _639_CvTool_CannyParams.exe --selftest
        builds the board, writes _639_CvTool_CannyParams_board.png, _639_CvTool_CannyParams_screen.png,
        _639_CvTool_CannyParams_selftest.txt and _639_CvTool_CannyParams_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _639_CvTool_CannyParams.exe --snapshot=<file>    board only, plus _snapshot.log
    _639_CvTool_CannyParams.exe --shot=<file>        one window capture, then exit
    _639_CvTool_CannyParams.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _639_CvTool_CannyParamsForm;

{$R *.res}

var
  DemoForm: TCV639Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV639Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.