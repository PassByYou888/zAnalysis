program _472_Pinhole;

{

  Demo 472 - aluminium foil pinholes under back light: one 60 x 18 mm strip,
  four pages, and the three rules that turn a bright spot into a verdict.

  The strip is synthesised (eight planted holes, dust, two scratches, one soft
  stain), then measured with the plain trade sequence - threshold, four
  connected labelling, area / peak / fill / elongation - and every detection is
  matched back to the planted truth, so "found" and "false alarm" are different
  numbers.  The four page compositions and the CSV are this build's own code.

  Switches:
    --selftest            write selftest.txt + page1..4.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..4>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown

}

{$APPTYPE GUI}

uses
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.Dialogs,
  LearnDemo.VclHost,
  _472_PinStage,
  _472_PinForm in '_472_PinForm.pas' {PinForm};

{$R *.res}

var
  DemoForm: TPinForm;

begin
  Application.Initialize;
  Application.Title := '472 Pinhole';
  Application.CreateForm(TPinForm, DemoForm);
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
