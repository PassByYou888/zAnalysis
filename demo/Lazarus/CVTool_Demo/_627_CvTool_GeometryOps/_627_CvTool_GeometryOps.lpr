program _627_CvTool_GeometryOps;

{ CVTool demo - Flip, transpose, rotate, concat, subpix.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _627_CvTool_GeometryOps.exe --selftest
        builds the board, writes _627_CvTool_GeometryOps_board.png, _627_CvTool_GeometryOps_screen.png,
        _627_CvTool_GeometryOps_selftest.txt and _627_CvTool_GeometryOps_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _627_CvTool_GeometryOps.exe --snapshot=<file>    board only, plus _snapshot.log
    _627_CvTool_GeometryOps.exe --shot=<file>        one window capture, then exit
    _627_CvTool_GeometryOps.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _627_CvTool_GeometryOpsForm;

{$R *.res}

var
  DemoForm: TCV627Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV627Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.