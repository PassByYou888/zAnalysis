program _656_CvTool_DistanceFields;

{ CVTool demo - Distance: L1, L2 and chamfer.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _656_CvTool_DistanceFields.exe --selftest
        builds the board, writes _656_CvTool_DistanceFields_board.png, _656_CvTool_DistanceFields_screen.png,
        _656_CvTool_DistanceFields_selftest.txt and _656_CvTool_DistanceFields_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _656_CvTool_DistanceFields.exe --snapshot=<file>    board only, plus _snapshot.log
    _656_CvTool_DistanceFields.exe --shot=<file>        one window capture, then exit
    _656_CvTool_DistanceFields.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _656_CvTool_DistanceFieldsForm;

{$R *.res}

var
  DemoForm: TCV656Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV656Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.