program _663_CvTool_GreyMorph;

{ CVTool demo - Grey morphology: the probe wins.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _663_CvTool_GreyMorph.exe --selftest
        builds the board, writes _663_CvTool_GreyMorph_board.png, _663_CvTool_GreyMorph_screen.png,
        _663_CvTool_GreyMorph_selftest.txt and _663_CvTool_GreyMorph_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _663_CvTool_GreyMorph.exe --snapshot=<file>    board only, plus _snapshot.log
    _663_CvTool_GreyMorph.exe --shot=<file>        one window capture, then exit
    _663_CvTool_GreyMorph.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _663_CvTool_GreyMorphForm;

{$R *.res}

var
  DemoForm: TCV663Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV663Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.