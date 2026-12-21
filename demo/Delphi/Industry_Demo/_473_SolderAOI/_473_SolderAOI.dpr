program _473_SolderAOI;

{

  Demo 473 - SMT solder joint AOI: 96 pads on one board, ten planted defect
  pads, and the four measurements that turn brightness into a verdict.

  Pages: the board with its boxes, the wet-area / centroid plane, the threshold
  sweep that prices a false call against a miss, and the defect mix with the
  board verdict.  The CSV carries every pad.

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
  _473_AoiStage,
  _473_AoiForm in '_473_AoiForm.pas' {AoiForm};

{$R *.res}

var
  DemoForm: TAoiForm;

begin
  Application.Initialize;
  Application.Title := '473 SolderAOI';
  Application.CreateForm(TAoiForm, DemoForm);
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
