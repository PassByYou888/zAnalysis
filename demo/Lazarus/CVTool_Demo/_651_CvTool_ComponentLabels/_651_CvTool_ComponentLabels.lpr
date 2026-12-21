program _651_CvTool_ComponentLabels;

{ CVTool demo - Components: connectivity, area, stats.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _651_CvTool_ComponentLabels.exe --selftest
        builds the board, writes _651_CvTool_ComponentLabels_board.png, _651_CvTool_ComponentLabels_screen.png,
        _651_CvTool_ComponentLabels_selftest.txt and _651_CvTool_ComponentLabels_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _651_CvTool_ComponentLabels.exe --snapshot=<file>    board only, plus _snapshot.log
    _651_CvTool_ComponentLabels.exe --shot=<file>        one window capture, then exit
    _651_CvTool_ComponentLabels.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _651_CvTool_ComponentLabelsForm;

{$R *.res}

var
  DemoForm: TCV651Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV651Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.