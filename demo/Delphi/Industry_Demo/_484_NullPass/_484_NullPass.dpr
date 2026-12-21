program _484_NullPass;

{

  Demo 484 - five parts were never measured, and the record says they passed.

  Not "is this part bad" (480), not "is the process drifting" (481), not "do
  two stations agree" (482), not "which number does the archive keep" (483).
  All four assume a number arrived.  This one is about the case where no number
  arrived and the system still answered.

  The rule, in the MES:

      if (Value = 0) or (Value <= Limit) then Pass

  A part that never reached the gauge has no value, the column defaults to 0,
  and 0 <= 3.20.  A missing measurement is not an error, not a warning, not a
  blank - it is a pass, in the same green as a part that was measured and found
  good.

  Six layers, in this order:
    lot         twenty-four parts, true level across the tolerance window, one
                station, one reading per part
    holes       five parts never got a reading: offline, crash, barcode, skip,
                recheck never written back
    rule        the pass/fail line as written, and what 0 does inside it
    impact      two yields for one lot: 92 per cent on paper, 67 per cent real
    per part    every part against both verdicts, blanks called out
    exit        add a third state / count the missing / chase the shipped / never
                default to zero

  Pages: the per-part chart with empty slots stamped green, the five holes and
  what each one cost, the line of code and three rewrites, the two yields, the
  per-part table, and the exits with four honest limits.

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
  _484_NullStage,
  _484_NullForm in '_484_NullForm.pas' {NullForm};

{$R *.res}

var
  DemoForm: TNullForm;

begin
  Application.Initialize;
  Application.Title := '484 NullPass';
  Application.CreateForm(TNullForm, DemoForm);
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
