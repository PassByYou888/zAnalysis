program _258_ContactSheet;

{
  Render_Demo 258 - Suite Index.  Lazarus/FPC port of
  S:\Render_Demo\_258_ContactSheet (Delphi 13 / FMX).

  Forty-one procedural tiles in one live index; every tile is drawn by a small
  direct scene, the grid reflows with COLS and the caption font is picked so the
  widest word fits the tile.

  Live: COLS, GLOW, SCAN.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _258_ContactSheetScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Suite Index';

  Scene := NewGalleryScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
