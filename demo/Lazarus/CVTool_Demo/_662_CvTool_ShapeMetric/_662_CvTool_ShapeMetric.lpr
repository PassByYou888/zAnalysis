program _662_CvTool_ShapeMetric;

{ CVTool demo - MatchShapes: what it ignores.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _662_CvTool_ShapeMetric.exe --selftest
        builds the board, writes _662_CvTool_ShapeMetric_board.png, _662_CvTool_ShapeMetric_screen.png,
        _662_CvTool_ShapeMetric_selftest.txt and _662_CvTool_ShapeMetric_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _662_CvTool_ShapeMetric.exe --snapshot=<file>    board only, plus _snapshot.log
    _662_CvTool_ShapeMetric.exe --shot=<file>        one window capture, then exit
    _662_CvTool_ShapeMetric.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _662_CvTool_ShapeMetricForm;

{$R *.res}

var
  DemoForm: TCV662Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV662Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.