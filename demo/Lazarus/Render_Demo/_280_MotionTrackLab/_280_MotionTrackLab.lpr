program _280_MotionTrackLab;

{
  Render_Demo 280 - Motion Track Lab.  Lazarus/FPC port of
  S:\Render_Demo\_280_MotionTrackLab (Delphi 13 / FMX).

  TMotionDataPool with mcmYUV420Z over a six frame chain: frame 0 is intra, the
  rest are predicted from the encoder's own reconstruction.  Every frame is
  appended to one stream and read back by a second pool, so the page can show
  the reconstruction, the residual, the block mode map and the bytes per frame
  next to the checks that prove the transport is exact.

  Live: SKIP SAD/PX, SUB PEL.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _280_MotionTrackLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Motion Track Lab';

  Scene := NewMotionTrackScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
