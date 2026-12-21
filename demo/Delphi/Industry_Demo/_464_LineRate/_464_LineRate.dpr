program _464_LineRate;

{

  Demo 464 - one inspection line, measured in pixels per second.

  Five pages: the 7.4 ns budget a 100 m/min 8K line allows, where this machine
  spends its microseconds, what a 128 px halo strip split buys and costs, the
  synthetic 8K band folded into metres per minute, and the industry numbers
  this sits next to.

  The measurement and the five page compositions are the author's code and are
  reused unchanged (_464_LineRateScene.pas, _464_Z.Industry.FabricLine.pas).  What this
  build replaces is the outer layer: an FMX deck shell became a VCL window with
  real controls, matching the rest of the series.

  Switches:
    --selftest            write selftest.txt + page1..5.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..5>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown

}

{$APPTYPE GUI}

{ the cloth photograph travels beside the executable, not inside it:
  _464_LineRate_photos_plain_white.jpg.  Copy the folder with the exe and the
  demo runs from anywhere. }

uses
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.Dialogs,
  LearnDemo.VclHost,
  _464_LineStage,
  _464_LineForm in '_464_LineForm.pas' {_464_LineForm};

{$R *.res}

var
  DemoForm: TLineForm;

begin
  Application.Initialize;
  Application.Title := '464 LineRate';
  Application.CreateForm(TLineForm, DemoForm);
  DemoApplySize(DemoForm);
  DemoForm.Show;
  DemoForm.Boot(DemoSwitch('--page='), DemoDataDir(DemoOutFolder),
    DemoHasSwitch('--selftest'));

  if DemoSwitch('--shot=') <> '' then
    begin
      Application.ProcessMessages;
      DemoForm.Shot(DemoSwitch('--shot='));
      DemoForm.ReleaseHeavy;
      DemoFinish(0);
    end;

  Application.Run;
end.
