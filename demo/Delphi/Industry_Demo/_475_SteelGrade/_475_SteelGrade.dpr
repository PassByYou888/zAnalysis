program _475_SteelGrade;

{

  Demo 475 - cold-rolled strip surface inspection, built the way a real line
  classifier is built: a first pattern stage decides mechanical / metallurgical
  / attached, then each branch runs its own sub-branch test, and every leaf is
  graded 1..3 before the strip gets a disposition.

  Pages: the strip with every region boxed by first-layer colour and the
  disposition card, the two-scale contrast/texture scatter that does the first
  split, the branch tree with live counts per leaf, the look-alike panel that
  pits the seven leaves against each other, the 7 x 7 confusion matrix, and the
  per-leaf disposition with the honest limitations.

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
  _475_GradeStage,
  _475_GradeForm in '_475_GradeForm.pas' {GradeForm};

{$R *.res}

var
  DemoForm: TGradeForm;

begin
  Application.Initialize;
  Application.Title := '475 SteelGrade';
  Application.CreateForm(TGradeForm, DemoForm);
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
