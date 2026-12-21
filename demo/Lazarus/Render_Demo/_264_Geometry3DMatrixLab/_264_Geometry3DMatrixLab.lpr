program _264_Geometry3DMatrixLab;

{
  Render_Demo 264 - 3D Matrix Lab.  Lazarus/FPC port of
  S:\Render_Demo\_264_Geometry3DMatrixLab (Delphi 13 / FMX).

  Z.Geometry3D driven: TMatrix4 chain, TMatrix4.Lerp, TAABB.FromSweep with
  Include and PointIn.  Determinants are printed so the shrink under lerp is a
  measured number, not a claim.

  Live: TURN, PITCH, BLEND.

  Automation: --auto [-frames=N] | --ui-shot[=<file>] | --deck-test |
              --p0= --p1= --p2= | --speed=
}

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Forms, SysUtils,
  RenderDemo.Scene,
  RenderDemo.Kit,
  RenderDemo.Host,
  _264_Geometry3DMatrixLabScene;

var
  Scene: TDemoScene;

begin
  TraceStart;
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.Title := 'Z.DrawEngine / 3D Matrix Lab';

  Scene := New3DMatrixScene;
  { True: fixed 1600 x 900 design box, see the note in _250_MotionLoom.lpr. }
  RunDemo(Scene, True);
end.