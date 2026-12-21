program _482_StationAgree;

{

  Demo 482 - one lot of twenty-four parts, read twice on each of two stations.
  Not "is this part bad" (480) and not "is the process drifting" (481) - "are
  the two stations even answering the same question".

  The trap is a correlation coefficient.  Both stations see the same spread of
  parts, so r sits at 0.90 no matter what either station does.  Three numbers
  that are not correlations decide it:

    bias      mean of (B - A).  Calibratable, and therefore the least
              interesting of the three.
    width     the 95 per cent limits of agreement, bias +- 1.96 sigma of the
              difference.  Not calibratable: it is scatter, not offset.
    flips     parts whose pass/fail answer differs between the stations.  Not
              a statistic - a shipment.

  Six layers, in this order:
    lot         twenty-four parts, true level laid out across the tolerance
                window, two repeats on each station
    bias        mean difference, and the fit people look at instead
    width       sd of the difference, the +-1.96 sigma band, against the
                tolerance band the metrology plan allows
    repeats     repeatability of each station from its own two repeats; this
                is where the width comes from
    flips       per part: does the answer change hands; then a second count
                with the bias calibrated out, which does not help
    exit        share / calibrate / model separately / stop one station

  Pages: the paired per-part chart with both verdicts, the scatter with its
  fit, Bland-Altman with the tolerance band, the repeat spreads, the per-part
  verdict table, and the exits with four honest limits.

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
  _482_StationStage,
  _482_StationForm in '_482_StationForm.pas' {StationForm};

{$R *.res}

var
  DemoForm: TStationForm;

begin
  Application.Initialize;
  Application.Title := '482 StationAgree';
  Application.CreateForm(TStationForm, DemoForm);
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
