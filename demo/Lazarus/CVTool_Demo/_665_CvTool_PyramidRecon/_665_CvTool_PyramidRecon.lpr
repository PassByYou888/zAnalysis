program _665_CvTool_PyramidRecon;

{ CVTool demo - Pyramids: what Laplacian puts back.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _665_CvTool_PyramidRecon.exe --selftest
        builds the board, writes _665_CvTool_PyramidRecon_board.png, _665_CvTool_PyramidRecon_screen.png,
        _665_CvTool_PyramidRecon_selftest.txt and _665_CvTool_PyramidRecon_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _665_CvTool_PyramidRecon.exe --snapshot=<file>    board only, plus _snapshot.log
    _665_CvTool_PyramidRecon.exe --shot=<file>        one window capture, then exit
    _665_CvTool_PyramidRecon.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _665_CvTool_PyramidReconForm;

{$R *.res}

var
  DemoForm: TCV665Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV665Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.