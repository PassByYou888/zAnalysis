program _640_CvTool_KMeans;

{ CVTool demo - K-means quantization: how many levels?.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _640_CvTool_KMeans.exe --selftest
        builds the board, writes _640_CvTool_KMeans_board.png, _640_CvTool_KMeans_screen.png,
        _640_CvTool_KMeans_selftest.txt and _640_CvTool_KMeans_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _640_CvTool_KMeans.exe --snapshot=<file>    board only, plus _snapshot.log
    _640_CvTool_KMeans.exe --shot=<file>        one window capture, then exit
    _640_CvTool_KMeans.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _640_CvTool_KMeansForm;

{$R *.res}

var
  DemoForm: TCV640Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV640Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.