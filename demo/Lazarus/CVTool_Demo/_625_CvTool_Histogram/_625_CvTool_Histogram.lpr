program _625_CvTool_Histogram;

{ CVTool demo - Histograms, statistics, reductions.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _625_CvTool_Histogram.exe --selftest
        builds the board, writes _625_CvTool_Histogram_board.png, _625_CvTool_Histogram_screen.png,
        _625_CvTool_Histogram_selftest.txt and _625_CvTool_Histogram_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _625_CvTool_Histogram.exe --snapshot=<file>    board only, plus _snapshot.log
    _625_CvTool_Histogram.exe --shot=<file>        one window capture, then exit
    _625_CvTool_Histogram.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _625_CvTool_HistogramForm;

{$R *.res}

var
  DemoForm: TCV625Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV625Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.