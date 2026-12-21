program _612_CvTool_TemplateMatch;

{ CVTool demo - Template matching.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _612_CvTool_TemplateMatch.exe --selftest
        builds the board, writes _612_CvTool_TemplateMatch_board.png, _612_CvTool_TemplateMatch_screen.png,
        _612_CvTool_TemplateMatch_selftest.txt and _612_CvTool_TemplateMatch_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _612_CvTool_TemplateMatch.exe --snapshot=<file>    board only, plus _snapshot.log
    _612_CvTool_TemplateMatch.exe --shot=<file>        one window capture, then exit
    _612_CvTool_TemplateMatch.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _612_CvTool_TemplateMatchForm;

{$R *.res}

var
  DemoForm: TCV612Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV612Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.