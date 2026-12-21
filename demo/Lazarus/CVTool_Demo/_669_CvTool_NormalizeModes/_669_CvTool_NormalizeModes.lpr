program _669_CvTool_NormalizeModes;

{ CVTool demo - Normalize: Alpha, Beta and four norms.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _669_CvTool_NormalizeModes.exe --selftest
        builds the board, writes _669_CvTool_NormalizeModes_board.png, _669_CvTool_NormalizeModes_screen.png,
        _669_CvTool_NormalizeModes_selftest.txt and _669_CvTool_NormalizeModes_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _669_CvTool_NormalizeModes.exe --snapshot=<file>    board only, plus _snapshot.log
    _669_CvTool_NormalizeModes.exe --shot=<file>        one window capture, then exit
    _669_CvTool_NormalizeModes.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _669_CvTool_NormalizeModesForm;

{$R *.res}

var
  DemoForm: TCV669Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV669Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.