program _480_CoatShift;

{

  Demo 480 - one lens photographed twice, before and after coating, judged on
  whether it is still the same part.  Not "what grade is it" - "is this still
  that defect, and did anything arrive".

  Six layers, in this order:
    fiducials   three dots at 120 deg on the part, the only correspondence the
                two shots offer; fewer than three means "cannot judge"
    register    one rigid fit from those three; a residual over 2 px means the
                fixture moved, so the part is re-shot, never judged
    gain        the ratio on the clean annulus is exposure, not cleanliness;
                a fixed threshold without it reads every defect one grade
                lighter and reports "the coating improved it"
    detect      the same 40 px / 40th percentile background in both frames
    pair        position first, shape second, number last; a defect that is not
                in the first shot is new, whatever its shape says
    exit        pass / re-coat / re-judge the process / scrap / re-shoot

  Pages: the two frames with the verdict, the fiducials and the fit, the gain
  with what it costs to skip it, the eight paired rows, the difference image,
  and the exits with the honest limits.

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
  _480_CoatStage,
  _480_CoatForm in '_480_CoatForm.pas' {CoatForm};

{$R *.res}

var
  DemoForm: TCoatForm;

begin
  Application.Initialize;
  Application.Title := '480 CoatShift';
  Application.CreateForm(TCoatForm, DemoForm);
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
