program _281_MotionStabilizerLab;

{
  MOTION STABILIZER LAB  (demo 281)
  =================================

  WHAT THIS DEMO DOES
  -------------------
  Takes the same five phase clip the motion series uses, but with a camera
  that shakes instead of panning steadily.  For every phase it estimates the
  global camera offset with a coarse to fine block search, cancels that offset
  by resampling a smaller window, and measures what the cancellation bought:
  the frame to frame error before and after compensation.

  WHY IT IS A SEPARATE PAGE
  -------------------------
  Demo 279 draws a motion field: many local vectors, one per block.  A
  stabilizer needs the opposite quantity - one vector that describes the whole
  camera - and a second question the local labs never ask: what does it cost
  to apply a correction?  A shift always has to crop, and the crop is the
  price.  This page shows the price next to the result.

  THE CHAIN
    1  frames        BuildSceneFrame with the background panned by a scripted
                     shake, and the two objects moved together with that pan,
                     because a camera shake moves everything in the frame
    2  coarse        luma plane averaged 4 x 4 down, then one exhaustive block
                     search over a centred window, padded so the search never
                     reads outside the picture
    3  fine          the coarse vector seeds a +/- 4 px exhaustive search on the
                     full resolution luma planes
    4  sign          the block SAD is |reference(x + mv) - current(x)|, so the
                     returned vector points from the frame back to the
                     reference; the camera offset is its negation
    5  compensate    resample the frame at (window origin + offset), edge
                     clamped, into a (frame - 2 * margin) raster
    6  measure       two residuals over the window: the median absolute luma
                     difference, and the share of pixels over a noise scaled
                     level.  Both are taken on the same crop, so the only
                     difference between the two numbers is the correction.

  PARAMETERS
    SEARCH RANGE   4 .. 24 px   how far the coarse stage may look
    CROP MARGIN    0 .. 40 px   the border the correction is allowed to eat
    SENSOR NOISE   0 .. 8       hash noise amplitude in the synthetic frames

  READINGS (written to <exe>_run.log)
    per phase       truth offset, estimated offset, error, RMSE before / after
    adt:est         maximum and RMS error of the estimator against the truth
    adt:stab        median and hot share before and after the correction
    adt:state       ok only when both checks pass

  PANELS
    RAW SHAKY FRAME, STABILIZED WINDOW, JITTER PATH,
    SAD SURFACE, PHASE TABLE, RESIDUAL METER

  SOURCE
    Z.MemoryRaster.Motion:  TMotionPlane.BuildLuma, TMotion.SearchBlock
    MotionDemo.Chrome:      BuildSceneFrame, the shared palette
    this unit:              the shake script, the coarse plane, the resample
                            and the residual measurement
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _281_MotionStabilizerLabFrm in '_281_MotionStabilizerLabFrm.pas' {_281_MotionStabilizerLabForm};

{ Startup.  The form and the host write every file, and they only ever write
  beside the exe, so the program itself has no file plumbing left. }

begin
  Application.Initialize;
  Application.CreateForm(T_281_MotionStabilizerLabForm, _281_MotionStabilizerLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _281_MotionStabilizerLabForm.RunAutomation then
        begin
          Halt(_281_MotionStabilizerLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_281_MotionStabilizerLabForm.ExitCode);
end.
