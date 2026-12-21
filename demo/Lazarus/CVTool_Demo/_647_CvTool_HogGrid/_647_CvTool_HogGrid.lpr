program _647_CvTool_HogGrid;

{ CVTool demo - HOG: cell, block stride, bins.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _647_CvTool_HogGrid.exe --selftest
        builds the board, writes _647_CvTool_HogGrid_board.png, _647_CvTool_HogGrid_screen.png,
        _647_CvTool_HogGrid_selftest.txt and _647_CvTool_HogGrid_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _647_CvTool_HogGrid.exe --snapshot=<file>    board only, plus _snapshot.log
    _647_CvTool_HogGrid.exe --shot=<file>        one window capture, then exit
    _647_CvTool_HogGrid.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _647_CvTool_HogGridForm;

{$R *.res}

var
  DemoForm: TCV647Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV647Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.