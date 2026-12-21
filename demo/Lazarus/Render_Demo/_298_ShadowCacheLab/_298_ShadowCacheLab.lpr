program _298_ShadowCacheLab;

{
  Render_Demo 298 - Shadow Cache Field.  The original
  S:\Render_Demo\_298_ShadowCacheLab shadows a field of up to ninety six strips
  with D.BeginCaptureShadow and leans on the engine's per texture blur cache.  The
  Lazarus backend has no shadow branch, so the cache is built here: one blurred
  plate per kind, made the first time that kind is drawn and keyed on the sigma.

    01 INSTANCE FIELD
       Six plates tiled as a lattice of strips, each one drawn as a shadow plus the
       picture, so every strip carries the cut corner of its plate into its shadow.
    02 QUEUE TIME
       Microseconds queued per strip, and the running average.  The six spikes are
       the plate builds; the flat tail is a blend of a plate already paid for, which
       is the whole argument for caching the blur per texture instead of per strip.

  Assets, written beside the exe on first run and reused afterwards:
    _298_ShadowCacheLab_tex0.png .. _tex5.png

  Live: STRIPS (instances), OFFSET (shadow offset, px), BLUR (sigma).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _298_ShadowCacheLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Shadow Cache Field';

  Scene := NewShadowCacheScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.