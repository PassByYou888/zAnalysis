program _478_XrayCast;

{

  Demo 478 - casting radiography, built the way a foundry actually argues about
  a film: one sheet, a wall that is three different thicknesses, and a defect
  that is invisible - not because the algorithm is weak, but because the
  contrast is under the noise.

  Six layers, in this order:
    wall zone  6 / 12 / 25 mm - the thickness sets the contrast, nothing else
    gate       d_min(t) from I = I0 exp(-mu t) and 3 sigma; under it the only
               honest answer is "cannot judge", never "accept"
    type       pore / shrinkage / slag / suspected overlap, from fill, elongation
               and the number of connected parts under the raw threshold
    size       equivalent diameter in mm, ASTM style grade 1..8 at 0.4 mm a step
    depth      two exposures, d = dx / (2 tan 12 deg), carried as depth + 2 sigma
    exit       usable / rework / scrap / re-shoot CT - four exits, not two

  Pages: the sheet with the seven regions and the verdict, the contrast-versus
  thickness curve against the 3 sigma line, the shape scatter with the pore
  window, the two oblique exposures with the stock line, the grade scale with
  the density correction, and the four exits with the honest limits.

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
  _478_XrayStage,
  _478_XrayForm in '_478_XrayForm.pas' {XrayForm};

{$R *.res}

var
  DemoForm: TXrayForm;

begin
  Application.Initialize;
  Application.Title := '478 XrayCast';
  Application.CreateForm(TXrayForm, DemoForm);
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