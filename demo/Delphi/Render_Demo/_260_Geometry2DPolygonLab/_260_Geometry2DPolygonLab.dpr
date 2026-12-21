program _260_Geometry2DPolygonLab;

{
  Demo 260 - Z.Geometry2D polygon and packing lab.

  Three panels, each built from the library on every frame:

    left   : TV2L.ConvexHull on a deterministic point cloud (uniform disc
             sampling via a hash, not the random generator, so the picture is
             reproducible);
    middle : TTriangleList.BuildTriangle(TV2L) on a concave star shaped polygon,
             i.e. constrained Delaunay triangulation that honours the outline
             instead of the convex hull;
    right  : TRectPacking, sixteen fixed size items, the strategy is switchable
             from the live parameters (rsDynamic, rsL2R, rsL2R_Sorted, rsT2B,
             rsT2B_Sorted, rsOptimized), the placed rectangles are drawn scaled
             into the arena.

  Live parameters: point count and packing strategy.

  Source unit: Z.Geometry2D.pas (TV2L, TTriangleList, TRectPacking).
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _260_Geometry2DPolygonLabFrm in '_260_Geometry2DPolygonLabFrm.pas' {_260_Geometry2DPolygonLabForm};

{ True when the caller asked for an unattended run.  FMX defers the real form
  creation until the message loop starts, so automation cannot rely on OnCreate
  having fired: it must force creation first. }
function HasAutomationArg: Boolean;
var
  I: Integer;
  S: string;
begin
  Result := False;
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      if SameText(S, '--auto') or S.StartsWith('--ui-shot') then
          Exit(True);
    end;
end;

begin
  Application.Initialize;
  Application.CreateForm(T_260_Geometry2DPolygonLabForm, _260_Geometry2DPolygonLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _260_Geometry2DPolygonLabForm.RunAutomation then
        begin
          Halt(_260_Geometry2DPolygonLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_260_Geometry2DPolygonLabForm.ExitCode);
end.
