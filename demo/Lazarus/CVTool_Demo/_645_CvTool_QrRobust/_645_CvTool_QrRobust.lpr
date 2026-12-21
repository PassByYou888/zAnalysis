program _645_CvTool_QrRobust;

{ CVTool demo - QR: blur, scale, quiet zone, noise.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _645_CvTool_QrRobust.exe --selftest
        builds the board, writes _645_CvTool_QrRobust_board.png, _645_CvTool_QrRobust_screen.png,
        _645_CvTool_QrRobust_selftest.txt and _645_CvTool_QrRobust_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _645_CvTool_QrRobust.exe --snapshot=<file>    board only, plus _snapshot.log
    _645_CvTool_QrRobust.exe --shot=<file>        one window capture, then exit
    _645_CvTool_QrRobust.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _645_CvTool_QrRobustForm;

{$R *.res}

var
  DemoForm: TCV645Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV645Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.