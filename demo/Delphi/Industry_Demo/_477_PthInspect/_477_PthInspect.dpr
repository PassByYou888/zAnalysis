program _477_PthInspect;

{

  Demo 477 - PCB plated-through-hole inspection, built the way a real
  metallography station is built: four fields of view give four different
  physical quantities, the software first decides the hole type (PTH / NPTH /
  microvia) because the same dark patch means three different things depending
  on it, then the family (metallisation / geometry / cleanliness / connection),
  then the leaf, and every leaf is graded A/B/C before the board gets a
  disposition.

  Pages: the four fields of view with the region boxes and the verdict card,
  the barrel unwrapped into angle x depth next to the level bars, the shared
  ten cell backlight scale with the six readings on the same columns, the
  association matrix that shows why a skipped observation must not shift the
  sequence, the tree with live counts per leaf, and the per-severity
  disposition with the honest limitations.

  Switches:
    --selftest            write selftest.txt + page1..6.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..6>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown

}

{$APPTYPE GUI}

uses
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.Dialogs,
  LearnDemo.VclHost,
  _477_PthStage,
  _477_PthForm in '_477_PthForm.pas' {PthForm};

{$R *.res}

var
  DemoForm: TPthForm;

begin
  Application.Initialize;
  Application.Title := '477 PthInspect';
  Application.CreateForm(TPthForm, DemoForm);
  DemoApplySize(DemoForm);
  DemoForm.Show;
  DemoForm.Boot(DemoSwitch('--page='), DemoDataDir(DemoOutFolder),
    DemoHasSwitch('--selftest'));

  { --shot is the acceptance pass' single picture; the harness waits for the
    process to leave, so the capture happens here and the exit is explicit }
  if DemoSwitch('--shot=') <> '' then
    begin
      Application.ProcessMessages;
      DemoForm.Shot(DemoSwitch('--shot='));
      DemoForm.ReleaseHeavy;
      DemoFinish(0);
    end;

  Application.Run;
end.
