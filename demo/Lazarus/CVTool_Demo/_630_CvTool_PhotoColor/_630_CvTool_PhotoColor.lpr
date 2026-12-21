program _630_CvTool_PhotoColor;

{ CVTool demo - Otsu, Hough lines, seamless clone, HLS.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _630_CvTool_PhotoColor.exe --selftest
        builds the board, writes _630_CvTool_PhotoColor_board.png, _630_CvTool_PhotoColor_screen.png,
        _630_CvTool_PhotoColor_selftest.txt and _630_CvTool_PhotoColor_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _630_CvTool_PhotoColor.exe --snapshot=<file>    board only, plus _snapshot.log
    _630_CvTool_PhotoColor.exe --shot=<file>        one window capture, then exit
    _630_CvTool_PhotoColor.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _630_CvTool_PhotoColorForm;

{$R *.res}

var
  DemoForm: TCV630Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV630Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.