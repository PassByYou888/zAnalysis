program _287_ImageTileLab;

{
  IMAGE TILE LAB  (demo 287)
  ==========================

  WHAT THIS DEMO DOES
  -------------------
  One 96 x 96 bitmap, four cells, and the four answers every application needs:

    FIT     the whole tile inside the box, background visible on the short axis
    FILL    cover the box and crop the overflow out of the source
    TILE    repeat it at T px with a gap and a phase, cropping both edges
    SOURCE  the bitmap itself, so the crops can be followed by eye

  WHY IT IS A SEPARATE PAGE
  -------------------------
  The engine draws a picture into a rectangle and has no clip rectangle.  A
  repeat is therefore a loop that must never step outside its own cell, and the
  only honest way to do that here is to crop the first and the last column in
  the SOURCE rectangle.  This page draws that and then checks the two edge
  widths for every tile size in the slider's range: a zero-width first column
  or an oversized last column would be a visible blank strip.

  THE ARITHMETIC
  --------------
      step  = T + gap
      phase = phase mod step                    (a whole tile of shift is the
                                                 same pattern)
      cols  = ceil((boxW + phase) / step)
      cover = cols*T + (cols-1)*gap - phase
      first = T - phase   (a whole tile when phase >= T, i.e. gap showing)
      last  = cover - boxW
  A correct loop leaves both edge widths in (0, T] and a cover in
  [boxW, boxW + step).

  READINGS (written to <exe>_run.log)
    tile:source   the raster and where it came from
    tile:fit      the letterbox scale and the rectangle it produced
    tile:fill     the cover scale and the source crop it asked for
    tile:cover    columns, rows, covered pixels, call count, per tile size
    tile:edges    first and last visible column widths, per tile size
    tile:phase    a sweep of every phase inside one step at T = 32
    tile:draw     milliseconds per frame and calls per frame
    tile:state    ok only when every check passes

  FILES
    reads / writes only beside the exe, every name prefixed with the exe name:
    <exe>_tile.png, <exe>_data.json, <exe>_run.log, <exe>_screen.png
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  MotionDemo.Host,
  _287_ImageTileLabFrm in '_287_ImageTileLabFrm.pas' {_287_ImageTileLabForm};

begin
  Application.Initialize;
  Application.CreateForm(T_287_ImageTileLabForm, _287_ImageTileLabForm);
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _287_ImageTileLabForm.RunAutomation then
        begin
          Halt(_287_ImageTileLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_287_ImageTileLabForm.ExitCode);
end.
