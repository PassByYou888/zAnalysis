program _676_CvTool_SiftScale;

{ CVTool demo - SIFT: scale, orientation, descriptor.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _676_CvTool_SiftScale.exe --selftest
        builds the board, writes _676_CvTool_SiftScale_board.png, _676_CvTool_SiftScale_screen.png,
        _676_CvTool_SiftScale_selftest.txt and _676_CvTool_SiftScale_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _676_CvTool_SiftScale.exe --snapshot=<file>    board only, plus _snapshot.log
    _676_CvTool_SiftScale.exe --shot=<file>        one window capture, then exit
    _676_CvTool_SiftScale.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _676_CvTool_SiftScaleForm;

{$R *.res}

var
  DemoForm: TCV676Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV676Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.