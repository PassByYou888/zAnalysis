program _479_ScratchDig;

{

  Demo 479 - a coated optic graded against a spec sheet, where the number is not
  a size and one lamp is not enough: a scratch is an equivalent visual strength,
  and a scratch parallel to the light reads a quarter of its number.

  Seven layers, in this order:
    lamps      0 deg and 90 deg dark field; one lamp alone is not evidence
    coverage   which lamp can see this defect at all - missing a lamp means
               "cannot judge / re-shoot", never "accept"
    type       scratch / dig / chip / coating point, from elongation, peak and
               distance to the rim
    number     scratch S = flux per unit length / 2.6 with the direction factor
               divided back out; dig D = diameter in 1/100 mm
    zone       clear aperture 60-40, rim 80-60; the stricter zone decides
    budget     total scratch length per zone against 1/4 diameter, with
               segments of one scratch stitched before they are counted
    exit       pass / downgrade the aperture / polish / scrap / re-shoot

  Pages: the two exposures with the verdict, the two calibration curves (flux
  versus width), the two rulers with their zone-dependent limits, the polar map
  with the length budget, the 2x2 visibility matrix, and the five exits with
  the honest limits.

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
  _479_ScratchStage,
  _479_ScratchForm in '_479_ScratchForm.pas' {ScratchForm};

{$R *.res}

var
  DemoForm: TScratchForm;

begin
  Application.Initialize;
  Application.Title := '479 ScratchDig';
  Application.CreateForm(TScratchForm, DemoForm);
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
