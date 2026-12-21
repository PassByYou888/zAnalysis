program _601_CvTool_Overview;

{ CVTOOL demo - CVTOOL capability board.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _601_CvTool_Overview.exe --selftest
        builds the board, writes _601_CvTool_Overview_board.png,
        _601_CvTool_Overview_screen.png, _601_CvTool_Overview_selftest.txt and
        _601_CvTool_Overview_run.log next to the exe, exits 0 on pass / 1 on fail

    _601_CvTool_Overview.exe --snapshot=<file>    board only, plus _snapshot.log
    _601_CvTool_Overview.exe --shot=<file>        one window capture, then exit
    _601_CvTool_Overview.exe --size=WxH           window size for the above

  Why the form is created with CreateNew: streaming a TForm and then showing it
  raises an access violation inside FMX on this toolchain, while streaming a
  TFrame does not.  The designed UI therefore lives in CvToolDemo.Surface.fmx
  (a frame), and this form is only the host window.  The project still opens and
  compiles normally in the IDE. }

uses
  System.SysUtils,
  System.StartUpCopy,
  FMX.Forms,
  CvToolDemo.Kit,
  CV601Form in 'CV601Form.pas' {DemoForm};

{$R *.res}

var
  DemoForm: TCV601Form;

begin
  Application.Initialize;
  try
    DemoForm := TCV601Form.CreateNew(nil, 0);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.
