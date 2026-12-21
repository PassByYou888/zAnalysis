program _602_CvTool_GrayThreshold;

{ CVTool demo - grey, colour and threshold.  Lazarus/FPC port of
  S:\CVTool_Demo\_602_CvTool_GrayThreshold\_602_CvTool_GrayThreshold.dpr.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _602_CvTool_GrayThreshold.exe --selftest
        builds the board, writes _602_CvTool_GrayThreshold_board.png,
        _602_CvTool_GrayThreshold_screen.png,
        _602_CvTool_GrayThreshold_selftest.txt and _run.log next to the exe,
        exits 0 on pass / 1 on fail

    _602_CvTool_GrayThreshold.exe --snapshot=<file>    board only, plus _snapshot.log
    _602_CvTool_GrayThreshold.exe --shot=<file>        one window capture, then exit
    _602_CvTool_GrayThreshold.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _602_CvTool_GrayThresholdForm;

{$R *.res}

var
  DemoForm: TCV602Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV602Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.
