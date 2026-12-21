program _620_CvTool_ColorRange;

{ CVTool demo - Colour spaces and range masks.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _620_CvTool_ColorRange.exe --selftest
        builds the board, writes _620_CvTool_ColorRange_board.png, _620_CvTool_ColorRange_screen.png,
        _620_CvTool_ColorRange_selftest.txt and _620_CvTool_ColorRange_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _620_CvTool_ColorRange.exe --snapshot=<file>    board only, plus _snapshot.log
    _620_CvTool_ColorRange.exe --shot=<file>        one window capture, then exit
    _620_CvTool_ColorRange.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _620_CvTool_ColorRangeForm;

{$R *.res}

var
  DemoForm: TCV620Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV620Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.