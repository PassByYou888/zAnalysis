program _292_PairTrailLab;

{
  Render_Demo 292 - Pair Trails.  Lazarus/FPC port of
  S:\Render_Demo\_292_PairTrailLab (Delphi 13 / FMX).

  Two pictures fly the same closed loop, but each one is driven by its own
  Z.BulletMovementEngine instance, with its own path object, its own step
  recorder and its own cap:

    01 PAIR STAGE   trail A is painted from recorder A only and trail B from
                    recorder B only.  Distinct palettes and distinct plates make
                    the two histories impossible to confuse; a dashed tether
                    joins the two heads and carries the live distance between
                    them, which is the cheapest proof that two motions are
                    running and not one motion drawn twice.
    02 PAIR SIGNAL  one pair of axes, two line series: the heading rate each
                    recorder carried.  Both series are aligned at the head, so
                    they compare the same slice of time even when the two
                    recorders hold a different number of samples.

  Nothing is shared between the channels but the page: the readback lives inside
  each channel object, so the paint code cannot walk the wrong queue.

  Assets, written beside the exe on first run and reusable afterwards:
    _292_PairTrailLab_orb_a.png   channel A sprite (violet rim)
    _292_PairTrailLab_orb_b.png   channel B sprite (blue rim)

  Live: HISTORY (samples kept per recorder), SPEED A, SPEED B (px/s).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _292_PairTrailLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Pair Trails';

  Scene := NewPairTrailScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
