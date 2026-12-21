program _658_CvTool_AffineFit;

{ CVTool demo - Affine and perspective fit.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _658_CvTool_AffineFit.exe --selftest
        builds the board, writes _658_CvTool_AffineFit_board.png, _658_CvTool_AffineFit_screen.png,
        _658_CvTool_AffineFit_selftest.txt and _658_CvTool_AffineFit_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _658_CvTool_AffineFit.exe --snapshot=<file>    board only, plus _snapshot.log
    _658_CvTool_AffineFit.exe --shot=<file>        one window capture, then exit
    _658_CvTool_AffineFit.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _658_CvTool_AffineFitForm;

{$R *.res}

var
  DemoForm: TCV658Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV658Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.