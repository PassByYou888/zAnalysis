program _657_CvTool_ChannelPlanes;

{ CVTool demo - Channels: split, merge, alpha.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _657_CvTool_ChannelPlanes.exe --selftest
        builds the board, writes _657_CvTool_ChannelPlanes_board.png, _657_CvTool_ChannelPlanes_screen.png,
        _657_CvTool_ChannelPlanes_selftest.txt and _657_CvTool_ChannelPlanes_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _657_CvTool_ChannelPlanes.exe --snapshot=<file>    board only, plus _snapshot.log
    _657_CvTool_ChannelPlanes.exe --shot=<file>        one window capture, then exit
    _657_CvTool_ChannelPlanes.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _657_CvTool_ChannelPlanesForm;

{$R *.res}

var
  DemoForm: TCV657Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV657Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.