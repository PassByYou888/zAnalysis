program _275_KMeansPaletteLab;

{
  Render_Demo 275 - K-Means Palette Lab.  Lazarus/FPC port of
  S:\Render_Demo\_275_KMeansPaletteLab (Delphi 13 / FMX).

  Z.Learn.KM: k-means++ over the RGB triples of a 160 x 160 test raster, a
  32 x 32 x 32 nearest-centre lattice for the full image pass, then PSNR, MSE
  and bits per pixel, with the measured per pixel channel error histogram.

  Live: COLOURS, RESTARTS.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _275_KMeansPaletteLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / K-Means Palette Lab';

  Scene := NewPaletteScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
