program _637_CvTool_Bilateral;

{ CVTool demo - Bilateral, knob by knob.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _637_CvTool_Bilateral.exe --selftest
        builds the board, writes _637_CvTool_Bilateral_board.png, _637_CvTool_Bilateral_screen.png,
        _637_CvTool_Bilateral_selftest.txt and _637_CvTool_Bilateral_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _637_CvTool_Bilateral.exe --snapshot=<file>    board only, plus _snapshot.log
    _637_CvTool_Bilateral.exe --shot=<file>        one window capture, then exit
    _637_CvTool_Bilateral.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _637_CvTool_BilateralForm;

{$R *.res}

var
  DemoForm: TCV637Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV637Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.