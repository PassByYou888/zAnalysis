program _643_CvTool_Surf;

{ CVTool demo - SURF: threshold, octaves and invariance.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _643_CvTool_Surf.exe --selftest
        builds the board, writes _643_CvTool_Surf_board.png, _643_CvTool_Surf_screen.png,
        _643_CvTool_Surf_selftest.txt and _643_CvTool_Surf_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _643_CvTool_Surf.exe --snapshot=<file>    board only, plus _snapshot.log
    _643_CvTool_Surf.exe --shot=<file>        one window capture, then exit
    _643_CvTool_Surf.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _643_CvTool_SurfForm;

{$R *.res}

var
  DemoForm: TCV643Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV643Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.