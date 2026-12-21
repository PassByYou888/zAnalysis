program _476_VialInspect;

{

  Demo 476 - vial light inspection, built the way a real filling line's vision
  station is built: four hardware stations give four optics, the software then
  decides the family (volume / structure / assembly / gauge), each family runs
  its own leaf test, and every leaf is graded A/B/C before the four bottles in
  the frame get a disposition.

  Pages: the four stations boxed by family colour with the disposition card,
  the body station's four leaves, the finish station's ring band unwrapped into
  an angle-brightness curve, the stopper pair and the fill level gauge, the tree
  with live counts per leaf, and the per-severity disposition with the honest
  limitations.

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
  _476_VialStage,
  _476_VialForm in '_476_VialForm.pas' {VialForm};

{$R *.res}

var
  DemoForm: TVialForm;

begin
  Application.Initialize;
  Application.Title := '476 VialInspect';
  Application.CreateForm(TVialForm, DemoForm);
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
