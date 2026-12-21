program _618_CvTool_Resample;

{ CVTool demo - Resampling: kernels, aliasing, pyramids.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _618_CvTool_Resample.exe --selftest
        builds the board, writes _618_CvTool_Resample_board.png, _618_CvTool_Resample_screen.png,
        _618_CvTool_Resample_selftest.txt and _618_CvTool_Resample_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _618_CvTool_Resample.exe --snapshot=<file>    board only, plus _snapshot.log
    _618_CvTool_Resample.exe --shot=<file>        one window capture, then exit
    _618_CvTool_Resample.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _618_CvTool_ResampleForm;

{$R *.res}

var
  DemoForm: TCV618Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV618Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.