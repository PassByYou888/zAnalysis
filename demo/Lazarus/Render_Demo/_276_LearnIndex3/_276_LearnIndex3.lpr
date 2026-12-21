program _276_LearnIndex3;

{
  Render_Demo 276 - Learning Index Three.  Lazarus/FPC port of
  S:\Render_Demo\_276_LearnIndex3 (Delphi 13 / FMX).

  Contact sheet for the third Learn batch (272 TSP, 273 PageRank,
  274 DecisionTree, 275 KM): four tiles with hand drawn glyphs and the run and
  verify legend.

  Live: ACCENT.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _276_LearnIndex3Scene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Learning Index Three';

  Scene := NewLearnIndex3Scene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
