program _465_Fast;

{

  Demo 465 - two tier inspection: a cheap full width discovery pass, then the
  464 nine stage measurement only inside the boxes discovery hands over.

  Five pages: the two tier account against a 7.4 ns budget, where tier one
  spends its 8.39 Mpx, the boxes and what came back from inside them, the column
  and row profile channels that catch a line, and the three deep pipeline that
  turns per frame cost into the slower of the two tiers.

  The measurement, the band build and the five page compositions are the
  author's code and are reused unchanged (_465_FastScene.pas,
  Z.Industry.FabricFast.pas).  What this build replaces is the outer layer: an
  FMX deck shell became a VCL window with real controls, matching the rest of
  the series.

  Switches:
    --selftest            write selftest.txt + page1..5.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..5>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown

}

{$APPTYPE GUI}

{ the cloth photograph travels beside the executable, not inside it:
  _465_Fast_photos_plain_white.jpg.  Copy the folder with the exe and the demo
  runs from anywhere. }

uses
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.Dialogs,
  LearnDemo.VclHost,
  _465_FastStage,
  _465_FastForm in '_465_FastForm.pas' {_465_FastForm};

{$R *.res}

var
  DemoForm: TFastForm;

begin
  Application.Initialize;
  Application.Title := '465 Two Tier';
  Application.CreateForm(TFastForm, DemoForm);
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
