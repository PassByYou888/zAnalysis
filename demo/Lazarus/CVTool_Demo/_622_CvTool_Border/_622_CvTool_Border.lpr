program _622_CvTool_Border;

{ CVTool demo - Borders and polar maps.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _622_CvTool_Border.exe --selftest
        builds the board, writes _622_CvTool_Border_board.png, _622_CvTool_Border_screen.png,
        _622_CvTool_Border_selftest.txt and _622_CvTool_Border_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _622_CvTool_Border.exe --snapshot=<file>    board only, plus _snapshot.log
    _622_CvTool_Border.exe --shot=<file>        one window capture, then exit
    _622_CvTool_Border.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _622_CvTool_BorderForm;

{$R *.res}

var
  DemoForm: TCV622Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV622Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.