program _272_TspRouteLab;

{
  Render_Demo 272 - TSP Route Lab.  Lazarus/FPC port of
  S:\Render_Demo\_272_TspRouteLab (Delphi 13 / FMX).

  Z.Learn.TSP over hash placed cities: nearest neighbour baseline, then
  deterministic 2-opt passes, with the per pass length history and the five
  longest surviving legs.

  Live: CITIES, MAX PASSES.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _272_TspRouteLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / TSP Route Lab';

  Scene := NewTspRouteScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.