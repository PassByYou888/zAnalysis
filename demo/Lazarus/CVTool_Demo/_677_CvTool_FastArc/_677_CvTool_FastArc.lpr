program _677_CvTool_FastArc;

{ CVTool demo - FAST: the arc, the gate, the suppression.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _677_CvTool_FastArc.exe --selftest
        builds the board, writes _677_CvTool_FastArc_board.png, _677_CvTool_FastArc_screen.png,
        _677_CvTool_FastArc_selftest.txt and _677_CvTool_FastArc_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _677_CvTool_FastArc.exe --snapshot=<file>    board only, plus _snapshot.log
    _677_CvTool_FastArc.exe --shot=<file>        one window capture, then exit
    _677_CvTool_FastArc.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _677_CvTool_FastArcForm;

{$R *.res}

var
  DemoForm: TCV677Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV677Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.