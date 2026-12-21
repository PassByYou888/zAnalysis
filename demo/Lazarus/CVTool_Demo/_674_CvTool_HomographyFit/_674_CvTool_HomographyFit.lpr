program _674_CvTool_HomographyFit;

{ CVTool demo - Homography: four points, outliers, degenerate sets.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _674_CvTool_HomographyFit.exe --selftest
        builds the board, writes _674_CvTool_HomographyFit_board.png, _674_CvTool_HomographyFit_screen.png,
        _674_CvTool_HomographyFit_selftest.txt and _674_CvTool_HomographyFit_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _674_CvTool_HomographyFit.exe --snapshot=<file>    board only, plus _snapshot.log
    _674_CvTool_HomographyFit.exe --shot=<file>        one window capture, then exit
    _674_CvTool_HomographyFit.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _674_CvTool_HomographyFitForm;

{$R *.res}

var
  DemoForm: TCV674Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV674Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.