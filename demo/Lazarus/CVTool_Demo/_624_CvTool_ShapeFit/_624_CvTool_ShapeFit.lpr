program _624_CvTool_ShapeFit;

{ CVTool demo - Shape fitting.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _624_CvTool_ShapeFit.exe --selftest
        builds the board, writes _624_CvTool_ShapeFit_board.png, _624_CvTool_ShapeFit_screen.png,
        _624_CvTool_ShapeFit_selftest.txt and _624_CvTool_ShapeFit_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _624_CvTool_ShapeFit.exe --snapshot=<file>    board only, plus _snapshot.log
    _624_CvTool_ShapeFit.exe --shot=<file>        one window capture, then exit
    _624_CvTool_ShapeFit.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _624_CvTool_ShapeFitForm;

{$R *.res}

var
  DemoForm: TCV624Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV624Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.