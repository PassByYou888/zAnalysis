program _635_CvTool_FloodFill;

{ CVTool demo - Flood fill, by the rules.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _635_CvTool_FloodFill.exe --selftest
        builds the board, writes _635_CvTool_FloodFill_board.png, _635_CvTool_FloodFill_screen.png,
        _635_CvTool_FloodFill_selftest.txt and _635_CvTool_FloodFill_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _635_CvTool_FloodFill.exe --snapshot=<file>    board only, plus _snapshot.log
    _635_CvTool_FloodFill.exe --shot=<file>        one window capture, then exit
    _635_CvTool_FloodFill.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _635_CvTool_FloodFillForm;

{$R *.res}

var
  DemoForm: TCV635Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV635Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.