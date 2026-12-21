program _626_CvTool_Segment;

{ CVTool demo - Flood fill, k-means, watershed, grabcut.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _626_CvTool_Segment.exe --selftest
        builds the board, writes _626_CvTool_Segment_board.png, _626_CvTool_Segment_screen.png,
        _626_CvTool_Segment_selftest.txt and _626_CvTool_Segment_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _626_CvTool_Segment.exe --snapshot=<file>    board only, plus _snapshot.log
    _626_CvTool_Segment.exe --shot=<file>        one window capture, then exit
    _626_CvTool_Segment.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _626_CvTool_SegmentForm;

{$R *.res}

var
  DemoForm: TCV626Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV626Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.