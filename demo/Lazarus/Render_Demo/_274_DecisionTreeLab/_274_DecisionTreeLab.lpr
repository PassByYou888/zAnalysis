program _274_DecisionTreeLab;

{
  Render_Demo 274 - Decision Tree Lab.  Lazarus/FPC port of
  S:\Render_Demo\_274_DecisionTreeLab (Delphi 13 / FMX).

  Z.Learn.DecisionTree: Gini gain splits over two features, depth and leaf
  limits, the model's own partition of the plane, feature importance, and the
  threshold path Explain returns for one probe point.

  Live: MAX DEPTH, MIN LEAF.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _274_DecisionTreeLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Decision Tree Lab';

  Scene := NewDecisionTreeScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
