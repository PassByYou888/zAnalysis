program _667_CvTool_TransformAlgebra;

{ CVTool demo - Affine algebra: order, pivot, inverse.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _667_CvTool_TransformAlgebra.exe --selftest
        builds the board, writes _667_CvTool_TransformAlgebra_board.png, _667_CvTool_TransformAlgebra_screen.png,
        _667_CvTool_TransformAlgebra_selftest.txt and _667_CvTool_TransformAlgebra_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _667_CvTool_TransformAlgebra.exe --snapshot=<file>    board only, plus _snapshot.log
    _667_CvTool_TransformAlgebra.exe --shot=<file>        one window capture, then exit
    _667_CvTool_TransformAlgebra.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _667_CvTool_TransformAlgebraForm;

{$R *.res}

var
  DemoForm: TCV667Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV667Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.