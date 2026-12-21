program _605_CvTool_Morphology;

{ CVTool demo - Morphology operators.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _605_CvTool_Morphology.exe --selftest
        builds the board, writes _605_CvTool_Morphology_board.png, _605_CvTool_Morphology_screen.png,
        _605_CvTool_Morphology_selftest.txt and _605_CvTool_Morphology_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _605_CvTool_Morphology.exe --snapshot=<file>    board only, plus _snapshot.log
    _605_CvTool_Morphology.exe --shot=<file>        one window capture, then exit
    _605_CvTool_Morphology.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _605_CvTool_MorphologyForm;

{$R *.res}

var
  DemoForm: TCV605Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV605Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.