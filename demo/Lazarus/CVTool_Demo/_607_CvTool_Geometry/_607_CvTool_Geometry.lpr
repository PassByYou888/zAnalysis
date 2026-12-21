program _607_CvTool_Geometry;

{ CVTool demo - Resample and warp.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _607_CvTool_Geometry.exe --selftest
        builds the board, writes _607_CvTool_Geometry_board.png, _607_CvTool_Geometry_screen.png,
        _607_CvTool_Geometry_selftest.txt and _607_CvTool_Geometry_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _607_CvTool_Geometry.exe --snapshot=<file>    board only, plus _snapshot.log
    _607_CvTool_Geometry.exe --shot=<file>        one window capture, then exit
    _607_CvTool_Geometry.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _607_CvTool_GeometryForm;

{$R *.res}

var
  DemoForm: TCV607Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV607Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.