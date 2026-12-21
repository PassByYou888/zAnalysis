program _285_ImageBlendLab;

{
  Render_Demo 285 - Image Blend Lab.  Lazarus/FPC port of
  S:\Render_Demo\_285_ImageBlendLab (Delphi 13 / FMX).

  Two 288 x 180 pictures: a muted landscape and a hard overlay of ramp, lobes,
  ring and bar.  The page shows both sources, the engine's whole blend
  vocabulary (two DrawPicture calls with one constant alpha) and a hand written
  compositor that offers four modes and a per pixel luma mask.  A table checks
  the integer compositor against the same algebra in floats, and a nine step
  ramp checks that alpha really is a linear cross fade.

  Sources are assets beside the exe: _285_ImageBlendLab_photo.png and
  _285_ImageBlendLab_overlay.png are loaded when present, otherwise the built-in
  pictures are generated and saved there.

  Live: BLEND MODE, ENGINE ALPHA, MASK LEVEL.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _285_ImageBlendLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Blend Lab';

  Scene := NewBlendScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
