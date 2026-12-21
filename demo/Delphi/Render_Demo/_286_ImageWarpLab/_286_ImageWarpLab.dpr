program _286_ImageWarpLab;

{
  IMAGE WARP LAB  (demo 286)
  ==========================

  WHAT THIS DEMO DOES
  -------------------
  One 288 x 180 photograph, warped three ways with nothing but DrawPicture and
  a vertical strip grid:

    WAVE    columns pushed up and down by a travelling sine
    LENS    columns squeezed vertically towards the middle: a barrel look
    RIPPLE  a radial wave, offset and scale together

  WHY IT IS A SEPARATE PAGE
  -------------------------
  The engine can place a picture in a rectangle and turn it; it has no mesh and
  no per-vertex mapping.  Every curved picture effect in an application is
  therefore either a shader or, as here, a staircase: cut the picture into N
  vertical strips, give each strip its own rectangle, and let N be large enough
  that the steps stop reading as steps.  This page draws that staircase and
  measures how fast the steps shrink.

  THE MATH
  --------
  For strip i of N, u0 = i/N, u1 = (i+1)/N, u = (u0+u1)/2:
    source    [u0*W, 0, u1*W, H]
    scale     s(u)     vertical stretch of the strip (1.0 = untouched)
    offset    o(u)     vertical shift of the strip centre, in pixels
    dest      [bx + u0*DW, cy + o - H*s/2, bx + u1*DW, cy + o + H*s/2]

  The step between neighbours is |o(u1) - o(u0)|, which is proportional to
  1/N: doubling the strips halves the step.  That is the whole quality dial,
  and it is checked here, not asserted.

  READINGS (written to <exe>_run.log)
    warp:coverage   the strips tile the source exactly, for every strip count
    warp:seam       the neighbour step over a strip sweep: halves with N
    warp:preset     bounds and continuity of offset and scale, all three
    warp:draw       milliseconds per frame and per strip
    warp:state      ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_photo.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _286_ImageWarpLabFrm in '_286_ImageWarpLabFrm.pas' {_286_ImageWarpLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_286_ImageWarpLabForm, _286_ImageWarpLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _286_ImageWarpLabForm.RunAutomation then
        begin
          Halt(_286_ImageWarpLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_286_ImageWarpLabForm.ExitCode);
end.
