program _305_Insurance_Reserve;

{
  Demo 305 - non life reserving desk (VCL).

  Standard layout: .dpr (entry) + .dproj (msbuild settings) +
  _305_ReserveDeskForm.dfm (the window as real controls) + _305_ReserveDeskForm.pas
  (behaviour) + _305_ReserveDeskScene.pas (reserve arithmetic and painting).

  The binary goes to ..\Binary, intermediate .dcu files to ..\Temp\dcu.
  Every file a run produces sits beside the executable and is named
  <exe base>_<description>.<ext>, so the folder can be copied as a whole.

  Switches used by the acceptance pass:
    --selftest        render, write <exe>_preview.png + <exe>_ui.jpg +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
}

{$APPTYPE GUI}
{$H+}

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.Forms,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  LearnDemo.VclHost,
  _305_ReserveDeskForm in '_305_ReserveDeskForm.pas' {_305_ReserveDeskForm};

{$R *.res}

function RunSelfTest(const AForm: TReserveDeskForm): Integer;
var
  Preview, Ui, Report: string;
  FailCount: Integer;
begin
  Preview := DemoOutFile('preview', '.png');
  Ui := DemoOutFile('ui', '.jpg');
  Report := DemoOutFile('selftest', '.txt');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(160);
  Application.ProcessMessages;
  AForm.ForceRender;

  if not AForm.SavePreview(Preview) then
      Exit(2);
  if not AForm.SaveWindow(Ui) then
      Exit(3);

  FailCount := AForm.FaultCount;
  if not DemoWriteSelfTest(Report, AForm.ReportText, Preview, Ui,
    AForm.ClientWidth, AForm.ClientHeight, FailCount) then
      Exit(1);
  AForm.Hide;
  if FailCount > 0 then
      Exit(1);
  Result := 0;
end;

var
  ShotFile: string;
  Form: TReserveDeskForm;

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := '305 财险准备金台';
  Application.CreateForm(TReserveDeskForm, Form);
  DemoApplySize(Form);

  if DemoHasSwitch('--selftest') then
      DemoFinish(RunSelfTest(Form));

  ShotFile := DemoSwitch('--shot=');
  if ShotFile <> '' then
    begin
      Form.Show;
      Application.ProcessMessages;
      Sleep(160);
      Application.ProcessMessages;
      Form.ForceRender;
      if not Form.SaveWindow(ShotFile) then
          DemoFinish(3);
      Form.Hide;
      DemoFinish(0);
    end;

  Application.Run;
end.
