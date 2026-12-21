program _648_CvTool_FlowParams;

{ CVTool demo - Optical flow: window, levels, threshold.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _648_CvTool_FlowParams.exe --selftest
        builds the board, writes _648_CvTool_FlowParams_board.png, _648_CvTool_FlowParams_screen.png,
        _648_CvTool_FlowParams_selftest.txt and _648_CvTool_FlowParams_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _648_CvTool_FlowParams.exe --snapshot=<file>    board only, plus _snapshot.log
    _648_CvTool_FlowParams.exe --shot=<file>        one window capture, then exit
    _648_CvTool_FlowParams.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _648_CvTool_FlowParamsForm;

{$R *.res}

var
  DemoForm: TCV648Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV648Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.