program _610_CvTool_SiftSurf;

{ CVTool demo - SIFT and SURF.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _610_CvTool_SiftSurf.exe --selftest
        builds the board, writes _610_CvTool_SiftSurf_board.png, _610_CvTool_SiftSurf_screen.png,
        _610_CvTool_SiftSurf_selftest.txt and _610_CvTool_SiftSurf_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _610_CvTool_SiftSurf.exe --snapshot=<file>    board only, plus _snapshot.log
    _610_CvTool_SiftSurf.exe --shot=<file>        one window capture, then exit
    _610_CvTool_SiftSurf.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _610_CvTool_SiftSurfForm;

{$R *.res}

var
  DemoForm: TCV610Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV610Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.