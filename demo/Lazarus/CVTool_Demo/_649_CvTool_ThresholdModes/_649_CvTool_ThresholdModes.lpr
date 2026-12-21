program _649_CvTool_ThresholdModes;

{ CVTool demo - Threshold: level, auto, polarity.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _649_CvTool_ThresholdModes.exe --selftest
        builds the board, writes _649_CvTool_ThresholdModes_board.png, _649_CvTool_ThresholdModes_screen.png,
        _649_CvTool_ThresholdModes_selftest.txt and _649_CvTool_ThresholdModes_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _649_CvTool_ThresholdModes.exe --snapshot=<file>    board only, plus _snapshot.log
    _649_CvTool_ThresholdModes.exe --shot=<file>        one window capture, then exit
    _649_CvTool_ThresholdModes.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _649_CvTool_ThresholdModesForm;

{$R *.res}

var
  DemoForm: TCV649Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV649Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.