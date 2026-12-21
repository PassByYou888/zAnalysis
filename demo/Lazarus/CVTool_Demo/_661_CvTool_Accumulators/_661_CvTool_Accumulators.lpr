program _661_CvTool_Accumulators;

{ CVTool demo - Accumulate, reduce, sort.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _661_CvTool_Accumulators.exe --selftest
        builds the board, writes _661_CvTool_Accumulators_board.png, _661_CvTool_Accumulators_screen.png,
        _661_CvTool_Accumulators_selftest.txt and _661_CvTool_Accumulators_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _661_CvTool_Accumulators.exe --snapshot=<file>    board only, plus _snapshot.log
    _661_CvTool_Accumulators.exe --shot=<file>        one window capture, then exit
    _661_CvTool_Accumulators.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _661_CvTool_AccumulatorsForm;

{$R *.res}

var
  DemoForm: TCV661Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV661Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.