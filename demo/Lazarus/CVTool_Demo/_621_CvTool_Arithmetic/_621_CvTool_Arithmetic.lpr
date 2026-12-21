program _621_CvTool_Arithmetic;

{ CVTool demo - Arithmetic, bitwise and lookup.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _621_CvTool_Arithmetic.exe --selftest
        builds the board, writes _621_CvTool_Arithmetic_board.png, _621_CvTool_Arithmetic_screen.png,
        _621_CvTool_Arithmetic_selftest.txt and _621_CvTool_Arithmetic_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _621_CvTool_Arithmetic.exe --snapshot=<file>    board only, plus _snapshot.log
    _621_CvTool_Arithmetic.exe --shot=<file>        one window capture, then exit
    _621_CvTool_Arithmetic.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _621_CvTool_ArithmeticForm;

{$R *.res}

var
  DemoForm: TCV621Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV621Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.