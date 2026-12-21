program _487_CpkGap;

{

  Demo 487 - the report says Cpk 1.67, and the customer sends the parts back.

  A lathe runs to 3.00 mm, tolerance 2.88 .. 3.12.  Two hundred and forty
  subgroups of fifty pieces.  Inside a subgroup the machine is steady; between
  subgroups the mean walks - a tool change, a warm-up, a different billet.

      sw  within    0.024      Cp = 0.24 / (6 sw) = 1.67
      sb  between   0.036
      st  total     0.043      Pp = 0.24 / (6 st) = 0.92

      st^2 = sw^2 + sb^2       Pp = Cp / sqrt(1 + (sb/sw)^2)

  Both indices come from the same twelve thousand pieces.  The parts that ship
  are a mixture of all the subgroups, so the defect rate follows st:

      predicted by Cp   0.6 ppm
      predicted by Pp   5600 ppm
      measured          5600 ppm

  Four orders of magnitude apart on one data set, and neither number is wrong.
  Cp answers "is the machine steady"; Pp answers "will the customer accept the
  batch".  The report only ever asked the first question.

  Six layers:
    overview    twenty-four subgroups, narrow inside, walking between
    why         one variance, two sources, and what each index divides by
    curve       Pp falls as the between drift grows; Cp cannot see it
    scale       the three numbers on a log axis, and why the tail amplifies
    per group   the first twenty-four means against the tolerance edge
    exit        report both / I-MR the means / re-baseline per tool change /
                stop paying on single readings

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
  _487_CpkGapStage,
  _487_CpkGapForm in '_487_CpkGapForm.pas' {CpkGapForm};

{$R *.res}

var
  DemoForm: TCpkGapForm;

begin
  Application.Initialize;
  Application.Title := '487 CpkGap';
  Application.CreateForm(TCpkGapForm, DemoForm);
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
