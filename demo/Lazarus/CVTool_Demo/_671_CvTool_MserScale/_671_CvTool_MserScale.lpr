program _671_CvTool_MserScale;

{ CVTool demo - MSER: delta, variation, both polarities.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _671_CvTool_MserScale.exe --selftest
        builds the board, writes _671_CvTool_MserScale_board.png, _671_CvTool_MserScale_screen.png,
        _671_CvTool_MserScale_selftest.txt and _671_CvTool_MserScale_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _671_CvTool_MserScale.exe --snapshot=<file>    board only, plus _snapshot.log
    _671_CvTool_MserScale.exe --shot=<file>        one window capture, then exit
    _671_CvTool_MserScale.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _671_CvTool_MserScaleForm;

{$R *.res}

var
  DemoForm: TCV671Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV671Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.