program _315_SortLab;

{
  Render_Demo 315 - Sort Race.  The original S:\Render_Demo\_315_SortLab records slot 63 at the
  final comparison, while the last merge window is still being written out of Tmp, so "the end"
  is drawn from a half merged buffer; it sorts both algorithms into one Buf with quick running
  second, so the only correctness check it owns ever looks at the quick result and a merge sort
  that lost an element would have passed; its FRAME card prints the cached one-off build plus the
  draw, which between rebuilds describes work that never happened; and the metric the whole right
  cell is about - breaks in the ramp - was never tested against an array whose answer is known.

  The port takes slot 63 from the finished array, keeps and checks both results, verifies all 128
  stored snapshots are permutations of the input, checks the recorded counters never step back and
  end on the totals, tests the descent counter on a reversed ramp (N-1) and a sorted one (0), and
  holds the merge comparison count against the merge sort bounds.

    01 THE RACE
       Two strips of the same permutation, replayed at the same share of each run, with the
       playhead between them.  Sorted is a ramp, shuffled is confetti.
    02 ORDER GAINED
       Descents in the ramp after every recorded snapshot, both algorithms, in counts.

  Live: SIZE, SEED, SPEED.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _315_SortLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Sort Race';

  Scene := NewSortScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
