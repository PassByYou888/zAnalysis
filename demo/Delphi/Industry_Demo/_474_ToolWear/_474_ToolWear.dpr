program _474_ToolWear;

{

  Demo 474 - flank wear of a turning insert, measured the way a tool room does
  it: one micrograph, a column-by-column walk down from the edge, and six
  inspections two minutes apart.

  Pages: the edge with the measured band floor and the notch boxed, the VB
  profile along the edge against the 0.30 mm criterion, and the six-point fit
  that turns wear into a tool-change time.  The CSV carries every column of
  every inspection.

  Switches:
    --selftest            write selftest.txt + page1..3.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..3>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown

}

{$APPTYPE GUI}

uses
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.Dialogs,
  LearnDemo.VclHost,
  _474_WearStage,
  _474_WearForm in '_474_WearForm.pas' {WearForm};

{$R *.res}

var
  DemoForm: TWearForm;

begin
  Application.Initialize;
  Application.Title := '474 ToolWear';
  Application.CreateForm(TWearForm, DemoForm);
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
