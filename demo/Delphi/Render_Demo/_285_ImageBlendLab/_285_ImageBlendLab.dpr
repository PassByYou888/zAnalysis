program _285_ImageBlendLab;

{
  IMAGE BLEND LAB  (demo 285)
  ===========================

  WHAT THIS DEMO DOES
  -------------------
  Two 288 x 180 pictures, one photograph and one painted overlay, are combined
  four ways on one page:

    PHOTO A        the base picture, untouched
    OVERLAY B      the layer that is laid on top
    ENGINE ALPHA   DrawPicture(A) then DrawPicture(B, alpha): the engine's own
                   constant alpha blend, the only blend the API offers
    CPU COMPOSITE  the same two pictures combined per channel by NORMAL,
                   SCREEN, MULTIPLY or DIFFERENCE and then weighted by a
                   luminance mask taken from A

  WHY IT IS A SEPARATE PAGE
  -------------------------
  282 placed a picture, 283 resampled one, 284 cut pieces out of one.  This
  page is about two pictures at once: what the engine can mix for you (a
  constant alpha) and what it cannot (every other blend mode), which is the
  point where an application has to own the pixels.

  THE MATH, STATED ONCE
  ---------------------
    normal      out = lerp(a, b, t)
    screen      out = 255 - (255 - a) * (255 - b) / 255
    multiply    out = a * b / 255
    difference  out = |a - b|
    mask        m = smoothstep(luma(a));  final = lerp(a, mixed, m * level)

  READINGS (written to <exe>_run.log)
    blnd:source   sizes and provenance of both pictures
    blnd:mode     the four modes over a 16 x 16 pair sweep, checked against
                  their algebraic identities, not against the code
    blnd:alpha    the alpha ramp: endpoints exact, monotone in between
    blnd:mask     the mask applied to the real rasters: level 0 must return A
    blnd:raster   the composite is the size of its inputs
    blnd:draw     build and composite milliseconds
    blnd:engine   what the engine can and cannot do (informational)
    blnd:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_photo.png, <exe>_overlay.png, <exe>_mask.png, <exe>_blend.png,
    <exe>_data.json, <exe>_run.log, <exe>_screen.png

    The host also keeps <exe>_data.json: the live parameters are restored from
    it on the next start, so a run continues where the last one stopped.  A
    stale file therefore hides a changed default - delete it to see one.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _285_ImageBlendLabFrm in '_285_ImageBlendLabFrm.pas' {_285_ImageBlendLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_285_ImageBlendLabForm, _285_ImageBlendLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _285_ImageBlendLabForm.RunAutomation then
        begin
          Halt(_285_ImageBlendLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_285_ImageBlendLabForm.ExitCode);
end.
