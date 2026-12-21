program _604_CvTool_Edges;

{ CVTool demo - Edge operators.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _604_CvTool_Edges.exe --selftest
        builds the board, writes _604_CvTool_Edges_board.png, _604_CvTool_Edges_screen.png,
        _604_CvTool_Edges_selftest.txt and _604_CvTool_Edges_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _604_CvTool_Edges.exe --snapshot=<file>    board only, plus _snapshot.log
    _604_CvTool_Edges.exe --shot=<file>        one window capture, then exit
    _604_CvTool_Edges.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _604_CvTool_EdgesForm;

{$R *.res}

var
  DemoForm: TCV604Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV604Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.