program _463_FabricDefect;

{

  Demo 463 - cloth surface defects: fifty trade names folded onto eight
  physical quantities, eight general operators, one constant set, one frame.

  The measurement and the six page compositions are the author's code and are
  reused unchanged (_463_FabricScene.pas, _463_Z.Industry.FabricDefect.pas).  What this
  build replaces is the outer layer: an FMX deck shell became a VCL window with
  real controls, so the demo opens in the same family of windows as the rest of
  the series.

  Switches:
    --selftest            write selftest.txt + page1..6.png + ui.jpg, then exit
    --shot=<file>         write one window shot and exit
    --page=<1..6>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown
    --photos=<dir>        photographs from outside the executable

}

{$APPTYPE GUI}

{ The ten photographs travel beside the executable, not inside it:
    _463_FabricDefect_photos_<name>.jpg
  Copy the folder with the exe and the demo runs from anywhere. }

uses
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.Dialogs,
  LearnDemo.VclHost,
  _463_FabStage,
  _463_FabForm in '_463_FabForm.pas' {_463_FabForm};

{$R *.res}

var
  DemoForm: TFabForm;

begin
  Application.Initialize;
  Application.Title := '463 FabricDefect';
  Application.CreateForm(TFabForm, DemoForm);
  DemoApplySize(DemoForm);
  DemoForm.Show;
  DemoForm.Boot(DemoSwitch('--page='), DemoDataDir(DemoOutFolder),
    DemoHasSwitch('--selftest'));

  { --shot is the acceptance pass' single picture; the harness waits for the
    process to leave, so the capture happens here and the exit is explicit. }
  if DemoSwitch('--shot=') <> '' then
    begin
      Application.ProcessMessages;
      DemoForm.Shot(DemoSwitch('--shot='));
      DemoForm.ReleaseHeavy;
      DemoFinish(0);
    end;

  Application.Run;
end.
