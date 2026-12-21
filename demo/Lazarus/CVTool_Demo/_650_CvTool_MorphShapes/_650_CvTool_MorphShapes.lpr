program _650_CvTool_MorphShapes;

{ CVTool demo - Morphology: shape, size, iteration.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _650_CvTool_MorphShapes.exe --selftest
        builds the board, writes _650_CvTool_MorphShapes_board.png, _650_CvTool_MorphShapes_screen.png,
        _650_CvTool_MorphShapes_selftest.txt and _650_CvTool_MorphShapes_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _650_CvTool_MorphShapes.exe --snapshot=<file>    board only, plus _snapshot.log
    _650_CvTool_MorphShapes.exe --shot=<file>        one window capture, then exit
    _650_CvTool_MorphShapes.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _650_CvTool_MorphShapesForm;

{$R *.res}

var
  DemoForm: TCV650Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV650Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.