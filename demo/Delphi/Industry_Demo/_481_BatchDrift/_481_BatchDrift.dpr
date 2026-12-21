program _481_BatchDrift;

{

  Demo 481 - one lot of twenty-four lenses, every one of them good, and a line
  that has been walking up since part fifteen.  Not "is this part bad" - "is
  the process still where it was".

  Six layers, in this order:
    align       no fiducials on a blank lens; column and row profiles, first
                differenced, correlated over +-8 px, parabola to sub-pixel.
                Correlate the raw sums and a smooth dome carries no position
    template    trimmed mean of the aligned lot: drop the largest and the
                smallest of twenty-four, and the first part keeps its two
                scratches to itself
    split       a 41x41 box mean is the slow field, what is left is the fast
                field; the same difference feeds both rulers
    detect      MAD x 1.4826 x 6 sigma, then a 12 px area floor: a measured
                ruler sees the 10 level pit that a fixed 12 level would miss
    trend       the slow field minus the first fourteen parts, regressed on
                the part number; the control band is that baseline +-3 sigma
    exit        release / pick / stop and check the process / re-shoot first

  Pages: the lot grid with both verdicts, first part against whole lot as the
  template, residual against radius with and without the alignment, the
  residual histogram against both rulers, bias against part number, and the
  exits with five honest limits.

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
  _481_BatchStage,
  _481_BatchForm in '_481_BatchForm.pas' {CoatForm};

{$R *.res}

var
  DemoForm: TBatchForm;

begin
  Application.Initialize;
  Application.Title := '481 BatchDrift';
  Application.CreateForm(TBatchForm, DemoForm);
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
