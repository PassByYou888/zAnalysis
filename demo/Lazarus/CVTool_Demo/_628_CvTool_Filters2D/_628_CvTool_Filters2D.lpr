program _628_CvTool_Filters2D;

{ CVTool demo - Custom kernels, separable, variance, gabor.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _628_CvTool_Filters2D.exe --selftest
        builds the board, writes _628_CvTool_Filters2D_board.png, _628_CvTool_Filters2D_screen.png,
        _628_CvTool_Filters2D_selftest.txt and _628_CvTool_Filters2D_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _628_CvTool_Filters2D.exe --snapshot=<file>    board only, plus _snapshot.log
    _628_CvTool_Filters2D.exe --shot=<file>        one window capture, then exit
    _628_CvTool_Filters2D.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _628_CvTool_Filters2DForm;

{$R *.res}

var
  DemoForm: TCV628Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV628Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.