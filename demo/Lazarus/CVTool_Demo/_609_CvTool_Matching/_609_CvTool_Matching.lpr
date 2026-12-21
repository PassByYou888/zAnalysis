program _609_CvTool_Matching;

{ CVTool demo - ORB and BRISK matching.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _609_CvTool_Matching.exe --selftest
        builds the board, writes _609_CvTool_Matching_board.png, _609_CvTool_Matching_screen.png,
        _609_CvTool_Matching_selftest.txt and _609_CvTool_Matching_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _609_CvTool_Matching.exe --snapshot=<file>    board only, plus _snapshot.log
    _609_CvTool_Matching.exe --shot=<file>        one window capture, then exit
    _609_CvTool_Matching.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _609_CvTool_MatchingForm;

{$R *.res}

var
  DemoForm: TCV609Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV609Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.