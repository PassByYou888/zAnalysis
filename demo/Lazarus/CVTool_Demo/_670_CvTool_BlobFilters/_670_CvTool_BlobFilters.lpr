program _670_CvTool_BlobFilters;

{ CVTool demo - Blobs: threshold, area, circularity.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _670_CvTool_BlobFilters.exe --selftest
        builds the board, writes _670_CvTool_BlobFilters_board.png, _670_CvTool_BlobFilters_screen.png,
        _670_CvTool_BlobFilters_selftest.txt and _670_CvTool_BlobFilters_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _670_CvTool_BlobFilters.exe --snapshot=<file>    board only, plus _snapshot.log
    _670_CvTool_BlobFilters.exe --shot=<file>        one window capture, then exit
    _670_CvTool_BlobFilters.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _670_CvTool_BlobFiltersForm;

{$R *.res}

var
  DemoForm: TCV670Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV670Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.