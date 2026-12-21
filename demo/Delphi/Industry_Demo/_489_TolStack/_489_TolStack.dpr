program _489_TolStack;

{

  Demo 488 - the same 2400 pieces, two sampler forms, two capability numbers.

  A lathe runs to 3.00 mm, tolerance 2.88 .. 3.12, one piece every two minutes
  for eighty hours.  Piece to piece the spindle is steady, sd 0.020.  On top of
  that the machine breathes: a four hour thermal cycle, amplitude 0.045.

      x(t) = eps + A sin(2 pi t / T + phi),   eps ~ N(0, 0.020^2)

  There is no drift to a target, no tool offset, no operator, and not one piece
  outside the tolerance.  Cut the same pieces two ways:

      5 per subgroup   (10 minutes)      Cp = 1.99
      100 per subgroup (3h20m)           Cp = 1.07

  Both computed correctly.  The within-subgroup sd is not a property of the
  machine, it is a property of the window:

      sd_w(n)^2 = sd_eps^2 + (A^2/2)[1 - sinc^2(pi f w)],  w = n dt, f = 1/T

  Short windows see the noise, long windows see the breathing, and at one full
  cycle the bracket saturates - no subgroup size can make the number worse than
  tol / (6 sqrt(sd_eps^2 + A^2/2)) = 1.06.  Cp without its window is not a
  number.

  Six layers:
    overview    eighty hours of pieces, and the two windows drawn to scale
    why         the window-average variance, and what sinc does to it
    curve       Cp against window length: it falls, then it stops falling
    two         two certificates, same lot, one signs and one rejects
    per window  twelve windows of one hundred, sd(100) beside sd(5) of the
                same pieces
    exit        write the sampler form / window under a tenth of the cycle /
                use s not R / report the interval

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
  _489_TolStackStage,
  _489_TolStackForm in '_489_TolStackForm.pas' {TolStackForm};

{$R *.res}

var
  DemoForm: TTolStackForm;

begin
  Application.Initialize;
  Application.Title := '489 TolStack';
  Application.CreateForm(TTolStackForm, DemoForm);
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
