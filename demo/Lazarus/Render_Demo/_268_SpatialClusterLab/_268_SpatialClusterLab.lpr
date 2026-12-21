program _268_SpatialClusterLab;

{
  Render_Demo 268 - Spatial Cluster Lab.  Lazarus/FPC port of
  S:\Render_Demo\_268_SpatialClusterLab (Delphi 13 / FMX).

  Z.Learn.DBSCAN over a deterministic cloud of three blobs plus a noise ring,
  with a convex hull per cluster, a Delaunay skeleton over the centroids and a
  silhouette sweep across four eps values.

  Live: EPS, MIN PTS.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _268_SpatialClusterLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Spatial Cluster Lab';

  Scene := NewSpatialClusterScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
