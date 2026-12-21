program _264_Geometry3DMatrixLab;

{
  Demo 264 - Z.Geometry3D matrix and box lab.

  Three panels, three record based features of Z.Geometry3D:

    CHAIN      TMatrix4 is built from the library identity constant, then
               Turn(a).Pitch(b).Translate(v) is chained and the resulting matrix
               is applied to the eight corners of a unit box and to the three
               unit axes. The determinant stays 1, so the box turns without
               changing volume, and the translation column is printed.

    LERP       Two end matrices M0 and M1 are kept as ghosts; M0.Lerp(M1, t)
               blends all sixteen entries, not the rotation angle. The
               determinant drifts away from 1 while t moves, which is the
               limitation of matrix interpolation and is printed as a number.

    AABB       TAABB.FromSweep(start, dest, radius) builds the swept volume,
               Include(p) widens it by two explicit points, PointIn(p) tests the
               centre (TRUE) and a point pushed outside (FALSE).

  This unit is self contained: Z.Geometry3D plus Z.Geometry.Low for the vector
  transform, no drawing dependency beyond the shared engine.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _264_Geometry3DMatrixLabFrm in '_264_Geometry3DMatrixLabFrm.pas' {_264_Geometry3DMatrixLabForm};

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
  Application.CreateForm(T_264_Geometry3DMatrixLabForm, _264_Geometry3DMatrixLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _264_Geometry3DMatrixLabForm.RunAutomation then
        begin
          Halt(_264_Geometry3DMatrixLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_264_Geometry3DMatrixLabForm.ExitCode);
end.
