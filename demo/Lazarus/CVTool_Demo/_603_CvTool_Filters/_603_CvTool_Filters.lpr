program _603_CvTool_Filters;

{ CVTool demo - Denoise filters.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _603_CvTool_Filters.exe --selftest
        builds the board, writes _603_CvTool_Filters_board.png, _603_CvTool_Filters_screen.png,
        _603_CvTool_Filters_selftest.txt and _603_CvTool_Filters_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _603_CvTool_Filters.exe --snapshot=<file>    board only, plus _snapshot.log
    _603_CvTool_Filters.exe --shot=<file>        one window capture, then exit
    _603_CvTool_Filters.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _603_CvTool_FiltersForm;

{$R *.res}

var
  DemoForm: TCV603Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV603Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.