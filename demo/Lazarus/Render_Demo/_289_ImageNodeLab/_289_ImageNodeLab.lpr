program _289_ImageNodeLab;

{
  Render_Demo 287 - Image Tile Lab.  Lazarus/FPC port of
  S:\Render_Demo\_289_ImageNodeLab (Delphi 13 / FMX).

  One 96 x 96 bitmap, four destination rectangles.  The page separates the two
  single-call modes from the one mode that needs a loop:

    FIT    whole tile inside a wide banner box, letterboxed
    FILL   banner box covered, the overflow cropped in the source rect
    TILE   repeat at T px, phase shifted, both edge columns cropped

  The engine has no scissor, so the loop cannot clip: every destination rect is
  cut against the box and the source rect is cut by the same fraction.  The
  COLUMN PLAN panel then draws the column staircase flat and colours the two
  cropped edge columns, which is the whole point of the page.

  The tile is an asset beside the exe: _289_ImageNodeLab_tile.png is loaded when
  present, otherwise the built-in 96 x 96 texture is generated and saved there.

  Live: TILE, GAP, PHASE.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _289_ImageNodeLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Tile Lab';

  Scene := NewImageNodeScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
