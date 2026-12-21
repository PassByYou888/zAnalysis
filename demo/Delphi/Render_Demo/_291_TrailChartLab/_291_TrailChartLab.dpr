program _291_TrailChartLab;

{
  TRAIL & SIGNAL  (demo 291)
  ==========================

  WHAT THIS DEMO SHOWS
  --------------------
  One picture flies a closed loop under Z.BulletMovementEngine.  Every step the
  engine records (position, roll angle) into its step history, and one page
  reads that history twice, for two different purposes:

    01 TRAIL STAGE   the picture is drawn at the recorded head, and every older
                     sample in the history is drawn again as an afterimage with
                     a size and alpha ramp, so the tail is not an animation
                     effect bolted on top: it is literally the engine recorder,
                     replayed backwards.  The same samples also leave ghost
                     plates where a small HUD chip rides the head, so the UI in
                     motion has a trail of its own.
    02 TRAIL SIGNAL  a live Z.DrawEngine chart plots the instantaneous speed of
                     those same history samples.  Tail and curve are two views
                     of one buffer, which is the point of the page: an effect
                     you can measure.

  WHAT IS RECORDED, IN NUMBERS
    trail:engine    how many samples the recorder holds, against the cap
    trail:span      the distance from the oldest sample to the head, in pixels
    trail:step      mean and maximum distance between two consecutive samples
                    (the jitter check: a restart seam shows up as a spike)
    trail:inside    every sample maps into the stage box, not over the page
    chart:render    the chart's own verdict, its error text and its cost
    trail:state     ok only when every check above passes

  WHY THE TAIL IS DRAWN HERE AND NOT BY THE LIBRARY
    Z.DrawEngine ships TBullet_Picture_OverlapShadow, which walks the same
    history but caps its ghost alpha at 1/5 of the picture alpha, because it is
    meant as a subtle motion smear.  For an explicit afterimage demo that cap
    makes the trail nearly invisible, so the ramp lives here where it can be
    tuned, and the library primitive stays untouched.

  FILES
    Reads and writes only beside the exe, every name prefixed with the exe name:
    <exe>_comet.png  <exe>_data.json  <exe>_run.log  <exe>_screen.png
    <exe>_frame_NN.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _291_TrailChartLabFrm in '_291_TrailChartLabFrm.pas' {_291_TrailChartLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_291_TrailChartLabForm, _291_TrailChartLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _291_TrailChartLabForm.RunAutomation then
        begin
          Halt(_291_TrailChartLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_291_TrailChartLabForm.ExitCode);
end.
