program _278_MotionCodecLab;

{
  MOTION CODEC LAB  (demo 278)
  ============================

  WHAT THIS DEMO DOES
  ------------------
  Encodes a six frame chain with TMotionDataPool and the mcmYUV420Z codec,
  writes it into one bitstream, decodes the bitstream with an independent pool,
  and shows on one page what a decoder can actually reproduce.

    frame 0        key frame, intra, every block stored
    frames 1 .. 5  P frames, each searched against the previous
                   *reconstruction* (not the previous source)

  Referencing the reconstruction is the only honest way to run a chain: an
  encoder that references the source cannot drift by construction, so it would
  hide exactly the drift this demo exists to expose.  The consequence is
  visible: the PSNR of frame N depends on the error left in frame N-1.

  WHY THE BYTES ARE SERIALIZED AND PARSED BACK
  --------------------------------------------
  The page never uses the encoder's own planes.  The bytes go
  SaveToStream -> LoadFromStream -> Decode_Frame -> PatchRaster, so every
  number on the page is produced from the bitstream.  That is also what makes
  the block counts comparable between the two pools: they are parsed, not
  assumed.

  THE THREE BLOCK DECISIONS
  -------------------------
    skip    the predictor is already within the skip threshold, so the block
            costs a single bit and keeps the prediction; nothing is coded
    inter   a vector plus a residual
    intra   the residual did not fit (or no vector was found), so the block is
            stored raw: this is the escape hatch that keeps a P frame from
            failing on new content

  PANELS
    SOURCE / RECON    the same frame, before and after the round trip
    RESIDUAL x8       what a decoder lost, amplified eight times
    BLOCK MODE MAP    green blocks were coded, untouched blocks were skipped
    KEY FRAME         the intra anchor and its cost
    BYTES PER FRAME   one bar per frame, key frame in amber

  READINGS
    bytes per frame   key frames are expensive, P frames are not
    skip / inter / intra   how the chain actually paid for itself
    psnr per frame    quality of the reconstruction, frame by frame
    mismatch          0 by construction: every coded block is bit exact

  TRY THIS
    * Raise SKIP SAD/PX and watch skip counts grow while PSNR does not fall:
      the threshold is choosing prediction quality, not guessing it.
    * Turn SUB PEL off: the estimator becomes integer only, vectors sharpen
      into steps and the P frame bytes rise.
    * Watch the residual panel of a late frame: it is not noise, it is the
      accumulated cost of one reference and 4:2:0 chroma.

  KNOWN LIMITS (design choices of this stage, not defects)
    one reference, no B frames, no in-loop deblocking, no entropy coding beyond
    one zlib pass per frame, chroma at 4:2:0, interpolation not bit exact.
    Those are what bound the PSNR you see.

  SOURCE
    Z.MemoryRaster.Motion:  TMotionDataPool.BuildDiffData, SaveToStream,
                            LoadFromStream, PatchRaster, Stats, ReferenceSignature
    Z.MemoryRaster:         TMRaster, RColor, RColorDistanceMax
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _278_MotionCodecLabFrm in '_278_MotionCodecLabFrm.pas' {_278_MotionCodecLabForm};

{ Startup.  The form and the host write every file, and they only ever write
  beside the exe, so the program itself has no file plumbing left. }

begin
  Application.Initialize;
  Application.CreateForm(T_278_MotionCodecLabForm, _278_MotionCodecLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _278_MotionCodecLabForm.RunAutomation then
        begin
          Halt(_278_MotionCodecLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_278_MotionCodecLabForm.ExitCode);
end.
