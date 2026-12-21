program _659_CvTool_FilterExtra;

{ CVTool demo - Separable, squared box, Gabor.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _659_CvTool_FilterExtra.exe --selftest
        builds the board, writes _659_CvTool_FilterExtra_board.png, _659_CvTool_FilterExtra_screen.png,
        _659_CvTool_FilterExtra_selftest.txt and _659_CvTool_FilterExtra_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _659_CvTool_FilterExtra.exe --snapshot=<file>    board only, plus _snapshot.log
    _659_CvTool_FilterExtra.exe --shot=<file>        one window capture, then exit
    _659_CvTool_FilterExtra.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _659_CvTool_FilterExtraForm;

{$R *.res}

var
  DemoForm: TCV659Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV659Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.