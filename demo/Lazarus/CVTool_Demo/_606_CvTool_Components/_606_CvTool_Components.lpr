program _606_CvTool_Components;

{ CVTool demo - Components and moments.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _606_CvTool_Components.exe --selftest
        builds the board, writes _606_CvTool_Components_board.png, _606_CvTool_Components_screen.png,
        _606_CvTool_Components_selftest.txt and _606_CvTool_Components_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _606_CvTool_Components.exe --snapshot=<file>    board only, plus _snapshot.log
    _606_CvTool_Components.exe --shot=<file>        one window capture, then exit
    _606_CvTool_Components.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _606_CvTool_ComponentsForm;

{$R *.res}

var
  DemoForm: TCV606Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV606Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.