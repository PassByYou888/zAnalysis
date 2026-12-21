program _672_CvTool_TemplateAlgebra;

{ CVTool demo - Template match: six methods, one peak.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _672_CvTool_TemplateAlgebra.exe --selftest
        builds the board, writes _672_CvTool_TemplateAlgebra_board.png, _672_CvTool_TemplateAlgebra_screen.png,
        _672_CvTool_TemplateAlgebra_selftest.txt and _672_CvTool_TemplateAlgebra_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _672_CvTool_TemplateAlgebra.exe --snapshot=<file>    board only, plus _snapshot.log
    _672_CvTool_TemplateAlgebra.exe --shot=<file>        one window capture, then exit
    _672_CvTool_TemplateAlgebra.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _672_CvTool_TemplateAlgebraForm;

{$R *.res}

var
  DemoForm: TCV672Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV672Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.