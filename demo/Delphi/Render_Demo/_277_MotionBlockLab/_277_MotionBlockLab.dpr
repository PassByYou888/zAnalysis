program _277_MotionBlockLab;

{
  MOTION BLOCK MASK LAB  (demo 277)
  =================================

  WHAT THIS DEMO DOES
  ------------------
  Takes two consecutive frames of the demo scene and runs the two change
  detection paths the motion library offers, side by side, on the *same*
  footage:

    block path      TMotion.BuildBlockRaster turns each frame into a 20 x 15
                    grid of mean luma values; ComputeMotionDiff compares the
                    two grids against a per block threshold and grows the
                    result with a 3 x 3 block kernel.  One boolean per block.
    pixel path      a per pixel residual plane, binarized against a threshold
                    chosen by the viewer, then cleaned by a closing followed
                    by an opening, then segmented into connected pools.

  The point of the page is that the coarse path says *where something moved*
  and the fine path says *what shape it is*: the block mask is a rectangle,
  the segmentation is the actual silhouette of the moving disc and square.

  WHY BOTH PATHS
  --------------
  A block mask is what a codec needs (one decision per 16 x 16 area).  A
  pixel mask is what a tracker needs (area, bounds, centroid).  Showing them
  together makes the cost of the block quantisation visible: a 20 x 15 grid
  cannot express a 26 pixel radius disc, it can only surround it.

  THE MORPHOLOGY CHAIN, IN ORDER
  ------------------------------
    1  residual       max channel distance per pixel, kept as 0..1
    2  binarization   value >= threshold  (TMorphomatics.Binarization)
    3  closing        TMorphologyBinaryzation.Closing, 5 x 5  - joins the
                      disc to its motion trail and fills pinholes
    4  opening        TMorphologyBinaryzation.Opening, 3 x 3  - drops specks
                      that are thinner than the kernel
    5  segmentation   BuildMorphologySegmentation -> RemoveNoise(min area)
                      -> one TMorphologyPool per connected region, sorted by
                      pixel count, so Items[0] is always the largest region

  PANELS
    SOURCE PAIR        frame A with the block grid drawn over it, then frame B
    BLOCK CHANGE       the mean luma grid as grey blocks with changed blocks
                       in red, and the same change painted on frame A
    PIXEL CHANGE       the residual plane at 4x gain, and the cleaned mask
                       painted as connected pools with the largest bound box

  READINGS
    grid               20 x 15 at a 16 pixel block edge
    changed blocks     blocks whose mean luma moved by more than 8 levels
    mask pixels        after closing, and after opening
    segments           connected pools above the noise threshold
    largest area       pixels of Items[0], the pool the tracker would pick
    build time         milliseconds for the whole pass, morphology included

  TRY THIS
    * Raise the threshold until the disc core survives but its motion trail
      does not: the pool count drops, the largest area drops further.
    * Set the noise threshold to 0 and count the speck pools the closing
      created - that is what the opening exists to remove.
    * Compare changed blocks with the largest area: the block mask always
      covers strictly more pixels, by design.

  SOURCE
    Z.MemoryRaster.Motion:        TMotion.BuildBlockRaster, ComputeMotionDiff,
                                  ExtractBlock, ExtractMotionDiff
    Z.MemoryRaster:               TMorphomatics.Binarization,
                                  TMorphologyBinaryzation.Closing/Opening,
                                  TMorphologyBinaryzation.BuildMorphologySegmentation,
                                  TMorphologySegmentation.RemoveNoise
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _277_MotionBlockLabFrm in '_277_MotionBlockLabFrm.pas' {_277_MotionBlockLabForm};

{ Startup.  The form and the host write every file, and they only ever write
  beside the exe, so the program itself has no file plumbing left. }

begin
  Application.Initialize;
  Application.CreateForm(T_277_MotionBlockLabForm, _277_MotionBlockLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _277_MotionBlockLabForm.RunAutomation then
        begin
          Halt(_277_MotionBlockLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_277_MotionBlockLabForm.ExitCode);
end.
