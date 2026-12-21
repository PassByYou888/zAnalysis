program _634_CvTool_Clahe;

{ CVTool demo - CLAHE, tile by tile.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _634_CvTool_Clahe.exe --selftest
        builds the board, writes _634_CvTool_Clahe_board.png, _634_CvTool_Clahe_screen.png,
        _634_CvTool_Clahe_selftest.txt and _634_CvTool_Clahe_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _634_CvTool_Clahe.exe --snapshot=<file>    board only, plus _snapshot.log
    _634_CvTool_Clahe.exe --shot=<file>        one window capture, then exit
    _634_CvTool_Clahe.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _634_CvTool_ClaheForm;

{$R *.res}

var
  DemoForm: TCV634Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV634Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.