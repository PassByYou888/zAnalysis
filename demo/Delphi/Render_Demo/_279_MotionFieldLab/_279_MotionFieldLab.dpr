program _279_MotionFieldLab;

{
  MOTION FIELD LAB  (demo 279)
  ============================

  WHAT THIS DEMO DOES
  ------------------
  Runs the motion estimator twice on the same pair of demo frames - once with
  msmFast, once with msmExhaustive - draws both vector fields over the frame
  they were measured on, and then scores them against the ground truth the
  scene builder knows exactly.

    background   (3, 2) per phase
    disc         (7, 4) per phase
    square       (-5, 3) per phase

  A block is only credited with a layer's vector when it lies completely
  inside that layer.  Blocks straddling an object edge are credited with the
  background, which is why the match figure can never reach 100 percent: the
  scene genuinely does not have one true vector for those blocks.

  WHY EXHAUSTIVE MATTERS
  ----------------------
  msmFast is the search a codec ships: a coarse scan over the window plus a
  halving point refinement.  It is fast and it is usually right, but "usually"
  is not measurable.  Running the exhaustive search over the same frames gives
  the reference, and the error map shows exactly where the fast search pays
  for its speed - object edges and the frame border.

  THE THREE PLACES A BLOCK CAN FAIL
    object edge     two layers in one 16 x 16 area, no correct answer exists
    frame border    the prediction would come from outside the reference frame
    flat texture    the search window has nothing to lock onto

  PANELS
    FRAME A / B       the pair, one phase apart
    FIELD FAST        vectors drawn over frame B, arrows scaled six times
    FIELD EXHAUSTIVE  the same for the reference search
    ERROR MAP         quarter sample error per block of the fast field
    SCENE CHANGE      SceneChangeScore for eight consecutive phase pairs

  READINGS
    match %           blocks whose vector equals the ground truth +- one quarter
    mean SAD          the matching cost the estimator actually achieved
    invalid           blocks with no acceptable vector at all
    curve             normalized luma difference; a cut would jump to ~1

  TRY THIS
    * Lower SEARCH RANGE to 4: the disc moves 7 pixels, so fast search starts
      failing on it while the background still matches.  The error map turns
      the disc red before anything else.
    * Watch the frame border column: those blocks cannot be predicted from the
      reference and stay invalid at every range.
    * Compare the two mean SAD figures: on this scene the exhaustive search
      barely wins, which is the honest answer - a smooth texture with a pure
      translation is the easy case for any search.

  SOURCE
    Z.MemoryRaster.Motion:  TMotion.EstimateMotion (msmFast / msmExhaustive),
                            DrawMotionField, SceneChangeScore, TMotionVectorField
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _279_MotionFieldLabFrm in '_279_MotionFieldLabFrm.pas' {_279_MotionFieldLabForm};

{ Startup.  The form and the host write every file, and they only ever write
  beside the exe, so the program itself has no file plumbing left. }

begin
  Application.Initialize;
  Application.CreateForm(T_279_MotionFieldLabForm, _279_MotionFieldLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _279_MotionFieldLabForm.RunAutomation then
        begin
          Halt(_279_MotionFieldLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_279_MotionFieldLabForm.ExitCode);
end.
