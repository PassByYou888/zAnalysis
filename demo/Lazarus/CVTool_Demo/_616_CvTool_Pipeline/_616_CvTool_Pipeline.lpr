program _616_CvTool_Pipeline;

{ CVTool demo - One pipeline, end to end.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _616_CvTool_Pipeline.exe --selftest
        builds the board, writes _616_CvTool_Pipeline_board.png, _616_CvTool_Pipeline_screen.png,
        _616_CvTool_Pipeline_selftest.txt and _616_CvTool_Pipeline_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _616_CvTool_Pipeline.exe --snapshot=<file>    board only, plus _snapshot.log
    _616_CvTool_Pipeline.exe --shot=<file>        one window capture, then exit
    _616_CvTool_Pipeline.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _616_CvTool_PipelineForm;

{$R *.res}

var
  DemoForm: TCV616Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV616Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.