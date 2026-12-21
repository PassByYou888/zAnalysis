program _660_CvTool_PolarShift;

{ CVTool demo - Polar: rotation becomes a shift.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _660_CvTool_PolarShift.exe --selftest
        builds the board, writes _660_CvTool_PolarShift_board.png, _660_CvTool_PolarShift_screen.png,
        _660_CvTool_PolarShift_selftest.txt and _660_CvTool_PolarShift_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _660_CvTool_PolarShift.exe --snapshot=<file>    board only, plus _snapshot.log
    _660_CvTool_PolarShift.exe --shot=<file>        one window capture, then exit
    _660_CvTool_PolarShift.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _660_CvTool_PolarShiftForm;

{$R *.res}

var
  DemoForm: TCV660Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV660Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.