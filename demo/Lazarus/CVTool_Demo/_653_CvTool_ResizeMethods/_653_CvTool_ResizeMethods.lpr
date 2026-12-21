program _653_CvTool_ResizeMethods;

{ CVTool demo - Resize: nearest, linear, area, cubic.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _653_CvTool_ResizeMethods.exe --selftest
        builds the board, writes _653_CvTool_ResizeMethods_board.png, _653_CvTool_ResizeMethods_screen.png,
        _653_CvTool_ResizeMethods_selftest.txt and _653_CvTool_ResizeMethods_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _653_CvTool_ResizeMethods.exe --snapshot=<file>    board only, plus _snapshot.log
    _653_CvTool_ResizeMethods.exe --shot=<file>        one window capture, then exit
    _653_CvTool_ResizeMethods.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _653_CvTool_ResizeMethodsForm;

{$R *.res}

var
  DemoForm: TCV653Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV653Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.