program _646_CvTool_BarcodeWalls;

{ CVTool demo - Barcode: module width, rows, blur, tilt.  Lazarus/FPC port of the Delphi program of the same name.

  Interactive run: opens the shared CVTOOL window (top bar, scrollable board,
  status bar).  Headless runs, used for acceptance:

    _646_CvTool_BarcodeWalls.exe --selftest
        builds the board, writes _646_CvTool_BarcodeWalls_board.png, _646_CvTool_BarcodeWalls_screen.png,
        _646_CvTool_BarcodeWalls_selftest.txt and _646_CvTool_BarcodeWalls_run.log next to the exe,
        exits 0 on pass / 1 on fail

    _646_CvTool_BarcodeWalls.exe --snapshot=<file>    board only, plus _snapshot.log
    _646_CvTool_BarcodeWalls.exe --shot=<file>        one window capture, then exit
    _646_CvTool_BarcodeWalls.exe --size=WxH           window size for the above

  Difference from the Delphi program: no CreateNew workaround, because the reason
  for it (an FMX streaming fault) does not exist under LCL. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Interfaces, Forms,
  CvToolDemo.Kit,
  _646_CvTool_BarcodeWallsForm;

{$R *.res}

var
  DemoForm: TCV646Form;

begin
  Application.Initialize;
  try
    Application.CreateForm(TCV646Form, DemoForm);
    DemoForm.SetupDemo;
  except
    on E: Exception do
      begin
        CvTrace('crash', E.ClassName + ': ' + E.Message);
        Halt(1);
      end;
  end;
end.