program _613_CvTool_Codes;

{ CVTool demo - QR and EAN-13.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _613_CvTool_Codes.exe --selftest
        builds the board, writes _613_CvTool_Codes_board.png, _613_CvTool_Codes_screen.png,
        _613_CvTool_Codes_selftest.txt and _613_CvTool_Codes_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _613_CvTool_Codes.exe --snapshot=<file>    board only, plus _snapshot.log
    _613_CvTool_Codes.exe --shot=<file>        one window capture, then exit
    _613_CvTool_Codes.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _613_CvTool_CodesForm;

{$R *.res}

var
  DemoForm: TCV613Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV613Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.