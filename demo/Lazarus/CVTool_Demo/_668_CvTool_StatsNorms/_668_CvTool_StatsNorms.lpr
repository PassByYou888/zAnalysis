program _668_CvTool_StatsNorms;

{ CVTool demo - Statistics: norms, ties, 64 bit sums.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _668_CvTool_StatsNorms.exe --selftest
        builds the board, writes _668_CvTool_StatsNorms_board.png, _668_CvTool_StatsNorms_screen.png,
        _668_CvTool_StatsNorms_selftest.txt and _668_CvTool_StatsNorms_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _668_CvTool_StatsNorms.exe --snapshot=<file>    board only, plus _snapshot.log
    _668_CvTool_StatsNorms.exe --shot=<file>        one window capture, then exit
    _668_CvTool_StatsNorms.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _668_CvTool_StatsNormsForm;

{$R *.res}

var
  DemoForm: TCV668Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV668Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.