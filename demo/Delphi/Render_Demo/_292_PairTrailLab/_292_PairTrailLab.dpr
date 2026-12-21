program _292_PairTrailLab;

{
  PAIR TRAILS  (demo 292)
  =======================

  WHAT THIS DEMO SHOWS
  --------------------
  Two pictures fly the same closed loop, but each one is driven by its own
  Z.BulletMovementEngine instance, at its own speed, over its own path object.
  Nothing about one channel is reused by the other, and the page is built so
  that fact is visible:

    01 PAIR STAGE   each comet draws its afterimages from its own engine step
                    history, with its own palette, its own sprite and its own
                    HUD plate.  A thin tether joins the two heads and carries
                    the live distance between them.
    02 PAIR SIGNAL  one Z.DrawEngine chart, one pair of axes, two line series:
                    the heading rate that recorder A carried and the heading
                    rate that recorder B carried, aligned at the head so both
                    curves describe the same slice of time.

  WHAT IS RECORDED, IN NUMBERS
    pair:engine   cap, filled window and restart count for A and for B
    pair:step     mean, maximum and jitter of the sample spacing, per channel
    pair:inside   every sample of both channels maps inside the stage box
    pair:sep      the minimum and maximum distance between the two heads; a
                  page that drove one engine twice would report a maximum near
                  zero, so this is the check that the two motions are real
    chart:series  the chart must hold two series and neither may be invalid
    pair:state    ok only when every check above passes

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_orb_a.png  <exe>_orb_b.png  <exe>_data.json  <exe>_run.log
    <exe>_screen.png  <exe>_frame_NN.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _292_PairTrailLabFrm in '_292_PairTrailLabFrm.pas' {_292_PairTrailLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_292_PairTrailLabForm, _292_PairTrailLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _292_PairTrailLabForm.RunAutomation then
        begin
          Halt(_292_PairTrailLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_292_PairTrailLabForm.ExitCode);
end.
