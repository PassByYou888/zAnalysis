program _282_ImageFitLab;

{
  Render_Demo 282 - Image Fit Lab.  Lazarus/FPC port of
  S:\Render_Demo\_282_ImageFitLab (Delphi 13 / FMX).

  One 1024 x 640 photograph drawn four times into the same 6 : 5 frame so the
  four placement policies can be compared on identical pixels: CONTAIN, COVER,
  STRETCH and TILE.  The frame is a dark well, so the letterbox bars of CONTAIN
  read as empty space rather than page background.

  Live: CROP FOCUS X, COVER ZOOM, TILE SCALE (all percentages).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _282_ImageFitLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Fit Lab';

  Scene := NewImageFitScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.