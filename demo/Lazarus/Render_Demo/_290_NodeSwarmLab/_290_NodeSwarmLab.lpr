program _290_NodeSwarmLab;

{
  Render_Demo 290 - Node Swarm.  Lazarus/FPC port of
  S:\Render_Demo\_290_NodeSwarmLab (Delphi 13 / FMX).

  Z.DrawEngine.Node at scale, three cells, one page:

    01 FORMATION  one root angle turns thirty-six parented pictures
    02 SWARM      ninety-six independent roots, z rewritten from y each frame
    03 FOLLOW     a camera that sits where the hero was, LAG seconds ago

  The engine has no clip rectangle, so every cell decides for itself what is
  painted: the swarm retires a picture that leaves its world box, and the follow
  cell retires a landmark whose screen centre leaves the picture box.  Both
  counts are printed back on the page, which is how the readings below can be
  checked against what a human sees.

  Pictures are assets beside the exe: _290_NodeSwarmLab_tile.png, _orb.png and
  _mark.png are loaded when present, otherwise they are painted and saved there.

  Live: SPIN (deg/s), DRIFT (world units/s), LAG (ms of camera delay).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _290_NodeSwarmLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Node Swarm';

  Scene := NewNodeSwarmScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
