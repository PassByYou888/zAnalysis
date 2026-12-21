program _652_CvTool_HoughBins;

{ CVTool demo - Hough: rho step, theta step, votes.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _652_CvTool_HoughBins.exe --selftest
        builds the board, writes _652_CvTool_HoughBins_board.png, _652_CvTool_HoughBins_screen.png,
        _652_CvTool_HoughBins_selftest.txt and _652_CvTool_HoughBins_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _652_CvTool_HoughBins.exe --snapshot=<file>    board only, plus _snapshot.log
    _652_CvTool_HoughBins.exe --shot=<file>        one window capture, then exit
    _652_CvTool_HoughBins.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _652_CvTool_HoughBinsForm;

{$R *.res}

var
  DemoForm: TCV652Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV652Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.