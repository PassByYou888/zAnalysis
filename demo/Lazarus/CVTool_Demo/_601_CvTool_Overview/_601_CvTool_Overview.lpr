program _601_CvTool_Overview;

{ CVTool demo - CVTOOL capability board.  Lazarus/FPC port of
  S:\CVTool_Demo\_601_CvTool_Overview\_601_CvTool_Overview.dpr.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _601_CvTool_Overview.exe --selftest
        builds the board, writes _601_CvTool_Overview_board.png,
        _601_CvTool_Overview_screen.png, _601_CvTool_Overview_selftest.txt and
        _601_CvTool_Overview_run.log next to the exe, exits 0 on pass / 1 on fail

    _601_CvTool_Overview.exe --snapshot=<file>    board only, plus _snapshot.log
    _601_CvTool_Overview.exe --shot=<file>        one window capture, then exit
    _601_CvTool_Overview.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _601_CvTool_OverviewForm;

{$R *.res}

var
  DemoForm: TCV601Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV601Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.
