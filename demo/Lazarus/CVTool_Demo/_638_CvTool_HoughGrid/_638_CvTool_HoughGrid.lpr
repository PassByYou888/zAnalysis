program _638_CvTool_HoughGrid;

{ CVTool demo - Hough accumulator resolution.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _638_CvTool_HoughGrid.exe --selftest
        builds the board, writes _638_CvTool_HoughGrid_board.png, _638_CvTool_HoughGrid_screen.png,
        _638_CvTool_HoughGrid_selftest.txt and _638_CvTool_HoughGrid_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _638_CvTool_HoughGrid.exe --snapshot=<file>    board only, plus _snapshot.log
    _638_CvTool_HoughGrid.exe --shot=<file>        one window capture, then exit
    _638_CvTool_HoughGrid.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _638_CvTool_HoughGridForm;

{$R *.res}

var
  DemoForm: TCV638Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV638Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.