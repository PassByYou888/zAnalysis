program _280_MotionTrackLab;

{
  MOTION TRACK LAB  (demo 280)
  ============================

  WHAT THIS DEMO DOES
  ------------------
  Extends the motion series from "where did something change" to "which object
  is that".  Five phases of the same deterministic scene are detected with the
  morphology chain, then linked into tracks by prediction, gating and greedy
  nearest association.

  WHY IT IS A SEPARATE PAGE
  -------------------------
  Demo 277 ends with a mask.  A mask alone cannot answer a question a codec or
  a player actually asks: is the disc in phase 3 the same disc as in phase 2?
  That question needs three more pieces of state - a predicted position, a
  gate that bounds how far a prediction may travel, and an identity carried
  forward.  This page shows all three, and shows what happens when the gate is
  set below the per phase step of the fastest object: the identity breaks.

  THE CHAIN
    1  residual       max channel distance per pixel against the background
                      model of the same phase, kept in 0..1
    2  mask           Binarization -> 5 x 5 closing -> 5 x 5 opening
    3  pools          BuildMorphologySegmentation + RemoveNoise(min area)
    4  detections     the largest pools, reduced to box centre, box size, area
    5  tracks         gated nearest prediction, greedy global minimum first
    6  check          the longest track's displacement against the scene truth
                      (the disc moves (7, 4) per phase, so (28, 16) in total)

  PARAMETERS
    MASK THRESHOLD   0.004 .. 0.20   residual level that becomes foreground
    TRACK GATE       8 .. 80 px      how far a prediction may jump
    MIN SEGMENT      0 .. 400 px     pools smaller than this are dropped

  READINGS (written to <exe>_run.log)
    per phase         pools, detections kept, mask pixels, mean match cost
    per track         hits, misses, path length, last velocity
    check             adt:check_disc=ok|FAIL with moved and expected vectors

  PANELS
    SOURCE + DETECTIONS, FOREGROUND POOLS, TRACK TRAILS,
    ASSOCIATION, TRACK TABLE, DETECTIONS / COST

  SOURCE
    Z.MemoryRaster:  TMorphomatics.Binarization,
                     TMorphologyBinaryzation.Closing / Opening,
                     TMorphologyBinaryzation.BuildMorphologySegmentation,
                     TMorphologySegmentation.RemoveNoise
    this unit:       greedy gated nearest association over the pool boxes
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _280_MotionTrackLabFrm in '_280_MotionTrackLabFrm.pas' {_280_MotionTrackLabForm};

{ Startup.  The form and the host write every file, and they only ever write
  beside the exe, so the program itself has no file plumbing left. }

begin
  Application.Initialize;
  Application.CreateForm(T_280_MotionTrackLabForm, _280_MotionTrackLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _280_MotionTrackLabForm.RunAutomation then
        begin
          Halt(_280_MotionTrackLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_280_MotionTrackLabForm.ExitCode);
end.
