program _664_CvTool_ColorSpaces;

{ CVTool demo - Colour spaces: HSV, HLS, back.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _664_CvTool_ColorSpaces.exe --selftest
        builds the board, writes _664_CvTool_ColorSpaces_board.png, _664_CvTool_ColorSpaces_screen.png,
        _664_CvTool_ColorSpaces_selftest.txt and _664_CvTool_ColorSpaces_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _664_CvTool_ColorSpaces.exe --snapshot=<file>    board only, plus _snapshot.log
    _664_CvTool_ColorSpaces.exe --shot=<file>        one window capture, then exit
    _664_CvTool_ColorSpaces.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _664_CvTool_ColorSpacesForm;

{$R *.res}

var
  DemoForm: TCV664Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV664Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.