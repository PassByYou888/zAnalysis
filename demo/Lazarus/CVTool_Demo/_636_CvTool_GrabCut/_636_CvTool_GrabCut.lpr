program _636_CvTool_GrabCut;

{ CVTool demo - GrabCut convergence.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _636_CvTool_GrabCut.exe --selftest
        builds the board, writes _636_CvTool_GrabCut_board.png, _636_CvTool_GrabCut_screen.png,
        _636_CvTool_GrabCut_selftest.txt and _636_CvTool_GrabCut_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _636_CvTool_GrabCut.exe --snapshot=<file>    board only, plus _snapshot.log
    _636_CvTool_GrabCut.exe --shot=<file>        one window capture, then exit
    _636_CvTool_GrabCut.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _636_CvTool_GrabCutForm;

{$R *.res}

var
  DemoForm: TCV636Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV636Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.