program _641_CvTool_Watershed;

{ CVTool demo - Watershed: markers decide the basins.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _641_CvTool_Watershed.exe --selftest
        builds the board, writes _641_CvTool_Watershed_board.png, _641_CvTool_Watershed_screen.png,
        _641_CvTool_Watershed_selftest.txt and _641_CvTool_Watershed_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _641_CvTool_Watershed.exe --snapshot=<file>    board only, plus _snapshot.log
    _641_CvTool_Watershed.exe --shot=<file>        one window capture, then exit
    _641_CvTool_Watershed.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _641_CvTool_WatershedForm;

{$R *.res}

var
  DemoForm: TCV641Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV641Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.