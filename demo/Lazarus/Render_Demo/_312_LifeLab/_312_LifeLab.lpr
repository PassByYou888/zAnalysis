program _312_LifeLab;

{
  Render_Demo 312 - Life on a Grid.  The original S:\Render_Demo\_312_LifeLab wires its
  third slider, captioned FADE, into a variable nothing reads, so the ghost decay stays a
  literal 0.86; its SOUP slider does nothing until the grid happens to die, because the seed
  only ever runs on the first frame; and when the grid does die it reseeds between recording
  the population and drawing the cards, so the frame that saved it reported a density of
  0.000 and an empty history, while the extinction check below could never fire.  It divides
  a 96 by 54 lattice across a cell three times wider than it is tall, so every square cell
  becomes a wide rectangle.  Nothing it draws is tested beyond "some generation ran".

  The port gives fade the decay it names, reseeds when the soup moves and counts the new
  grid instead of assuming zero, draws square cells, and tests the rule on patterns whose
  behaviour is not a matter of opinion: the block must not move, the blinker must turn and
  turn back, the glider must land one down and one right after four generations, the same
  glider at the corner must wrap, and the population change must equal births minus deaths.

    01 THE FIELD
       Teal newborn, amber old, faint cells the ones that just died, and the rule itself
       written beside the lattice it produced.
    02 POPULATION
       Alive cells per generation over the last sixty four frames.

  Live: SPEED (generations a frame), SOUP, FADE.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _312_LifeLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Life on a Grid';

  Scene := NewLifeScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
