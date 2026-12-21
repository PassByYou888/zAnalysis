program _273_PageRankLab;

{
  Render_Demo 273 - PageRank Lab.  Lazarus/FPC port of
  S:\Render_Demo\_273_PageRankLab (Delphi 13 / FMX).

  Z.Learn.PageRank over a fixed 14 node directed graph: score driven node radii,
  a rank table with raw in-degree, and the L1 move per iteration cap.

  Live: DAMPING, MAX ITER.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _273_PageRankLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / PageRank Lab';

  Scene := NewPageRankScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.