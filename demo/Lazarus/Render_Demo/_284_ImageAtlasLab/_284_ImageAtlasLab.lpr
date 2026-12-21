program _284_ImageAtlasLab;

{
  Render_Demo 284 - Image Atlas Lab.  Lazarus/FPC port of
  S:\Render_Demo\_284_ImageAtlasLab (Delphi 13 / FMX).

  One 512 x 512 sheet of sixteen 128 px cells, cut four ways: the whole sheet, a
  single cell drawn at its own scale, the frame tile stretched as a nine patch
  with fixed corners, and the same cell rotated about its centre.  The sheet is
  an asset beside the exe: _284_ImageAtlasLab_atlas.png is loaded when present,
  otherwise the built-in pattern is generated and saved there.

  Live: ATLAS CELL, SLICE, SPIN.
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _284_ImageAtlasLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Image Atlas Lab';

  Scene := NewAtlasScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
