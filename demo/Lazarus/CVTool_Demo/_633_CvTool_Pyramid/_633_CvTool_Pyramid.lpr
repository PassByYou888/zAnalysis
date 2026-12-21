program _633_CvTool_Pyramid;

{ CVTool demo - Gaussian pyramid, exactly.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _633_CvTool_Pyramid.exe --selftest
        builds the board, writes _633_CvTool_Pyramid_board.png, _633_CvTool_Pyramid_screen.png,
        _633_CvTool_Pyramid_selftest.txt and _633_CvTool_Pyramid_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _633_CvTool_Pyramid.exe --snapshot=<file>    board only, plus _snapshot.log
    _633_CvTool_Pyramid.exe --shot=<file>        one window capture, then exit
    _633_CvTool_Pyramid.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _633_CvTool_PyramidForm;

{$R *.res}

var
  DemoForm: TCV633Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV633Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.