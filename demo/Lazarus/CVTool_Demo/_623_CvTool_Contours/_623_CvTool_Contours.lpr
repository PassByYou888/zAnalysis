program _623_CvTool_Contours;

{ CVTool demo - Contours, hulls and polygons.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _623_CvTool_Contours.exe --selftest
        builds the board, writes _623_CvTool_Contours_board.png, _623_CvTool_Contours_screen.png,
        _623_CvTool_Contours_selftest.txt and _623_CvTool_Contours_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _623_CvTool_Contours.exe --snapshot=<file>    board only, plus _snapshot.log
    _623_CvTool_Contours.exe --shot=<file>        one window capture, then exit
    _623_CvTool_Contours.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _623_CvTool_ContoursForm;

{$R *.res}

var
  DemoForm: TCV623Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV623Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.