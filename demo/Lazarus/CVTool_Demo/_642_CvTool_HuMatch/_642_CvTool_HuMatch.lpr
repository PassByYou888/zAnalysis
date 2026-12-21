program _642_CvTool_HuMatch;

{ CVTool demo - Hu moments: rotate, scale, match.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _642_CvTool_HuMatch.exe --selftest
        builds the board, writes _642_CvTool_HuMatch_board.png, _642_CvTool_HuMatch_screen.png,
        _642_CvTool_HuMatch_selftest.txt and _642_CvTool_HuMatch_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _642_CvTool_HuMatch.exe --snapshot=<file>    board only, plus _snapshot.log
    _642_CvTool_HuMatch.exe --shot=<file>        one window capture, then exit
    _642_CvTool_HuMatch.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _642_CvTool_HuMatchForm;

{$R *.res}

var
  DemoForm: TCV642Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV642Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.