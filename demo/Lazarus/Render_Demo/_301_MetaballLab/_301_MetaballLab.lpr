program _301_MetaballLab;

{
  Render_Demo 301 - Metaball Isoline.  The original
  S:\Render_Demo\_301_MetaballLab evaluates the field four times per cell, once per
  corner, and resolves a saddle cell by pairing its crossings in reading order.  The
  port samples the lattice once and lets the cells read their corners out of it, and
  it decides the saddle with the centre value the way marching squares is supposed
  to: the reading order pairing draws an X on half the saddles, and the field never
  had one there.

    01 ISO CONTOUR
       Eight wandering inverse quartic potentials, the curve where their sum crosses
       the level, drawn three times - wide and faint, medium, thin and white - so the
       line carries weight without a tessellated ribbon behind it.
    02 FIELD PROFILE
       The field averaged down each column, sixteen rows deep.  Where that line
       crosses the level, the contour above has to pass: two views of one number.

  Live: BLOBS (sources), ISO LEVEL (threshold), GRID (cells per axis).
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _301_MetaballLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / Metaball Isoline';

  Scene := NewMetaballScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.
