program _619_CvTool_BinaryDesc;

{ CVTool demo - BRISK and ORB, bit by bit.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _619_CvTool_BinaryDesc.exe --selftest
        builds the board, writes _619_CvTool_BinaryDesc_board.png, _619_CvTool_BinaryDesc_screen.png,
        _619_CvTool_BinaryDesc_selftest.txt and _619_CvTool_BinaryDesc_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _619_CvTool_BinaryDesc.exe --snapshot=<file>    board only, plus _snapshot.log
    _619_CvTool_BinaryDesc.exe --shot=<file>        one window capture, then exit
    _619_CvTool_BinaryDesc.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _619_CvTool_BinaryDescForm;

{$R *.res}

var
  DemoForm: TCV619Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV619Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.