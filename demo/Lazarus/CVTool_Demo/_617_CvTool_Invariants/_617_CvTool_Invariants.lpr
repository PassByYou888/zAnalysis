program _617_CvTool_Invariants;

{ CVTool demo - Invariants and exactness.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _617_CvTool_Invariants.exe --selftest
        builds the board, writes _617_CvTool_Invariants_board.png, _617_CvTool_Invariants_screen.png,
        _617_CvTool_Invariants_selftest.txt and _617_CvTool_Invariants_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _617_CvTool_Invariants.exe --snapshot=<file>    board only, plus _snapshot.log
    _617_CvTool_Invariants.exe --shot=<file>        one window capture, then exit
    _617_CvTool_Invariants.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _617_CvTool_InvariantsForm;

{$R *.res}

var
  DemoForm: TCV617Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV617Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.