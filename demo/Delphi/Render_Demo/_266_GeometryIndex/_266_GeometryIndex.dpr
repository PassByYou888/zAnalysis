program _266_GeometryIndex;

{
  Demo 266 - geometry suite index page for five labs.

  A static contact sheet for the four geometry labs. Each tile carries the
  demo number, the name, the unit it exercises and the two facts that the lab
  proves; a small glyph drawn with primitives hints at the picture inside.

    259  Vector and Shape Lab        Z.Geometry2D      vec2, dot, mirror
    260  Polygon and Packing Lab     Z.Geometry2D      hull, Delaunay, packing
    262  Affine Vector and Matrix Lab Z.Geometry.Low   matrix, cross, slerp
    263  Pitch Turn Roll Lab         Z.Geometry.Rotation  Set / Compute pairs
    264  Matrix and Box Lab          Z.Geometry3D      chain, lerp, AABB

  The page draws no library geometry itself; it is the map of the suite. The one
  live parameter rotates the glyph accents so the automated captures differ.

  This unit is self contained: it uses only the drawing engine.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _266_GeometryIndexFrm in '_266_GeometryIndexFrm.pas' {_266_GeometryIndexForm};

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
  Application.CreateForm(T_266_GeometryIndexForm, _266_GeometryIndexForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _266_GeometryIndexForm.RunAutomation then
        begin
          Halt(_266_GeometryIndexForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_266_GeometryIndexForm.ExitCode);
end.
