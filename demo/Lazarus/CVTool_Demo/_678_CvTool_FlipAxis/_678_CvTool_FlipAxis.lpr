program _678_CvTool_FlipAxis;

{ CVTool demo - Flip and transpose: mirrors, axes, handedness.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _678_CvTool_FlipAxis.exe --selftest
        builds the board, writes _678_CvTool_FlipAxis_board.png, _678_CvTool_FlipAxis_screen.png,
        _678_CvTool_FlipAxis_selftest.txt and _678_CvTool_FlipAxis_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _678_CvTool_FlipAxis.exe --snapshot=<file>    board only, plus _snapshot.log
    _678_CvTool_FlipAxis.exe --shot=<file>        one window capture, then exit
    _678_CvTool_FlipAxis.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _678_CvTool_FlipAxisForm;

{$R *.res}

var
  DemoForm: TCV678Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV678Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.