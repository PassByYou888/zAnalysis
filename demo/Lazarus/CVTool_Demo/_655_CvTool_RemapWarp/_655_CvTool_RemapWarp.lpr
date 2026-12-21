program _655_CvTool_RemapWarp;

{ CVTool demo - Remap vs warpAffine.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _655_CvTool_RemapWarp.exe --selftest
        builds the board, writes _655_CvTool_RemapWarp_board.png, _655_CvTool_RemapWarp_screen.png,
        _655_CvTool_RemapWarp_selftest.txt and _655_CvTool_RemapWarp_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _655_CvTool_RemapWarp.exe --snapshot=<file>    board only, plus _snapshot.log
    _655_CvTool_RemapWarp.exe --shot=<file>        one window capture, then exit
    _655_CvTool_RemapWarp.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _655_CvTool_RemapWarpForm;

{$R *.res}

var
  DemoForm: TCV655Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV655Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.