program _644_CvTool_Inpaint;

{ CVTool demo - Inpaint: radius, hole width and method.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _644_CvTool_Inpaint.exe --selftest
        builds the board, writes _644_CvTool_Inpaint_board.png, _644_CvTool_Inpaint_screen.png,
        _644_CvTool_Inpaint_selftest.txt and _644_CvTool_Inpaint_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _644_CvTool_Inpaint.exe --snapshot=<file>    board only, plus _snapshot.log
    _644_CvTool_Inpaint.exe --shot=<file>        one window capture, then exit
    _644_CvTool_Inpaint.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _644_CvTool_InpaintForm;

{$R *.res}

var
  DemoForm: TCV644Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV644Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.