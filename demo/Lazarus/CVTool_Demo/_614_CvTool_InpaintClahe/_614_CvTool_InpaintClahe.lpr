program _614_CvTool_InpaintClahe;

{ CVTool demo - Inpaint and CLAHE.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _614_CvTool_InpaintClahe.exe --selftest
        builds the board, writes _614_CvTool_InpaintClahe_board.png, _614_CvTool_InpaintClahe_screen.png,
        _614_CvTool_InpaintClahe_selftest.txt and _614_CvTool_InpaintClahe_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _614_CvTool_InpaintClahe.exe --snapshot=<file>    board only, plus _snapshot.log
    _614_CvTool_InpaintClahe.exe --shot=<file>        one window capture, then exit
    _614_CvTool_InpaintClahe.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _614_CvTool_InpaintClaheForm;

{$R *.res}

var
  DemoForm: TCV614Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV614Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.