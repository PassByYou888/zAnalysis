program _632_CvTool_DerivModes;

{ CVTool demo - Derivative kernels, threshold modes, undistortion.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _632_CvTool_DerivModes.exe --selftest
        builds the board, writes _632_CvTool_DerivModes_board.png, _632_CvTool_DerivModes_screen.png,
        _632_CvTool_DerivModes_selftest.txt and _632_CvTool_DerivModes_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _632_CvTool_DerivModes.exe --snapshot=<file>    board only, plus _snapshot.log
    _632_CvTool_DerivModes.exe --shot=<file>        one window capture, then exit
    _632_CvTool_DerivModes.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _632_CvTool_DerivModesForm;

{$R *.res}

var
  DemoForm: TCV632Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV632Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.