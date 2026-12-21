program _486_Recheck;

{

  Demo 485 - the operator adjusts on every piece, and the process gets worse.

  A lathe runs to 3.00 mm, tolerance 2.88 .. 3.12.  One piece an hour, and the
  reading moves the tool.  Four shifts, four rules, one error sequence:

      rule 0   leave the tool alone
      rule 1   offset by minus the last error        x_t = e_t - e_(t-1)
      rule 2   offset by minus the last two errors   x_t = e_t - e_(t-1) - e_(t-2)
      rule 3   offset by minus the last deviation    x_t = e_t - x_(t-1)

  The variance is not a matter of opinion:

      Var(rule 0) = sigma^2
      Var(rule 1) = 2 sigma^2
      Var(rule 2) = 3 sigma^2
      Var(rule 3) = t sigma^2          a random walk, unbounded

  and the same algebra leaves a fingerprint: adjacent pieces are negatively
  correlated, rho_1 = -1/2 for rule 1 and -2/3 for rule 2, visible in the data
  as a sawtooth.  Nobody on any shift was lazy.  That is the whole point.

  Six layers:
    hour        one hundred and twenty hours, one machine, one error sequence
    algebra     why each extra compensation adds exactly one sigma^2
    four        the four rules side by side, scrap 2 / 11 / 21 / 80
    evidence    autocorrelation of the four series, and what -0.5 means
    per hour    the first twenty-four hours in four columns
    exit        don't / only on a signal / average instead of one point /
                write it down where the operator can see it

  Pages: the four traces against the tolerance band, the algebra, the four
  rules small, the autocorrelation, the per-hour table, and the exits with
  four honest limits.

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
  _486_RecheckStage,
  _486_RecheckForm in '_486_RecheckForm.pas' {RecheckForm};

{$R *.res}

var
  DemoForm: TRecheckForm;

begin
  Application.Initialize;
  Application.Title := '486 Recheck';
  Application.CreateForm(TRecheckForm, DemoForm);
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
