program _673_CvTool_SvdRank;

{ CVTool demo - PCA and SVD: rank, energy, conditioning.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _673_CvTool_SvdRank.exe --selftest
        builds the board, writes _673_CvTool_SvdRank_board.png, _673_CvTool_SvdRank_screen.png,
        _673_CvTool_SvdRank_selftest.txt and _673_CvTool_SvdRank_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _673_CvTool_SvdRank.exe --snapshot=<file>    board only, plus _snapshot.log
    _673_CvTool_SvdRank.exe --shot=<file>        one window capture, then exit
    _673_CvTool_SvdRank.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _673_CvTool_SvdRankForm;

{$R *.res}

var
  DemoForm: TCV673Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV673Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.