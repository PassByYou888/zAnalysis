program _314_KMeansLab;

{
  Render_Demo 314 - K Means Clusters.  The original S:\Render_Demo\_314_KMeansLab reads the
  POINTS slider on every frame while scattering only once in the constructor, so the slider
  changes a number and not a picture; it restarts a stalled run by re-seeding the centres and
  lets that frame draw and chart an inertia of zero; it sums the inertia before the centres
  move, so the curve labelled "after each iteration" is one iteration old; and it draws the
  unit square scatter with different horizontal and vertical scales, which turns a round cloud
  into a lens.  Its verification is four checks, none of which is the monotone descent the
  footer promises.

  The port rescatters when the count moves, steps a fresh seed before recording it, sums the
  inertia after the move, draws the plane square, and proves the algorithm: every point must
  be filed under its nearest centre, every centre must be the mean of its own points, the SSE
  on the card must equal the sum it is defined as, and forty steps on a scratch copy must
  produce a sequence that never rises.

    01 THE PARTITION
       Hashed ring scatter, one faint tie per point to the centre it chose, a ring marker per
       centre, and the cluster table with the point count per cluster beside the plane.
    02 INERTIA
       The SSE of the last sixty-four iterations, in its own unit.

  Live: POINTS, CLUSTERS, STEP.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _314_KMeansLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / K Means Clusters';

  Scene := NewKMeansScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
