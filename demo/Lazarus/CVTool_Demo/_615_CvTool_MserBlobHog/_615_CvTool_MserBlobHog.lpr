program _615_CvTool_MserBlobHog;

{ CVTool demo - MSER, blobs and HOG.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _615_CvTool_MserBlobHog.exe --selftest
        builds the board, writes _615_CvTool_MserBlobHog_board.png, _615_CvTool_MserBlobHog_screen.png,
        _615_CvTool_MserBlobHog_selftest.txt and _615_CvTool_MserBlobHog_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _615_CvTool_MserBlobHog.exe --snapshot=<file>    board only, plus _snapshot.log
    _615_CvTool_MserBlobHog.exe --shot=<file>        one window capture, then exit
    _615_CvTool_MserBlobHog.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _615_CvTool_MserBlobHogForm;

{$R *.res}

var
  DemoForm: TCV615Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV615Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.