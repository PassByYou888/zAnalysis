program _631_CvTool_ChannelsAlg;

{ CVTool demo - Channels and linear algebra.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _631_CvTool_ChannelsAlg.exe --selftest
        builds the board, writes _631_CvTool_ChannelsAlg_board.png, _631_CvTool_ChannelsAlg_screen.png,
        _631_CvTool_ChannelsAlg_selftest.txt and _631_CvTool_ChannelsAlg_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _631_CvTool_ChannelsAlg.exe --snapshot=<file>    board only, plus _snapshot.log
    _631_CvTool_ChannelsAlg.exe --shot=<file>        one window capture, then exit
    _631_CvTool_ChannelsAlg.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _631_CvTool_ChannelsAlgForm;

{$R *.res}

var
  DemoForm: TCV631Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV631Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.