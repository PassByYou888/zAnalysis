program _262_LowVectorLab;

{
  Demo 262 - Z.Geometry.Low affine vector, matrix and quaternion lab.

    left   : CreateRotationMatrix(axis, angle) + VectorTransform on a cube, all
             twelve edges drawn through an isometric projection, plus
             MatrixDeterminant(M) as a sanity readout (a rotation keeps volume);
    middle : VectorCrossProduct(a, b) drawn with both operands; the two dot
             products print exactly zero, which is the definition of orthogonal;
    right  : QuaternionFromAngleAxis -> QuaternionSlerp(q0, q1, t) ->
             QuaternionToMatrix -> VectorTransform on a three axis triad, with a
             ghost trail of six intermediate orientations.

  Live parameters: spin (matrix angle), slerp end angle, slerp rate.

  Every Z.Geometry.Low identifier is unit qualified: System.Math.Vectors also
  declares TMatrix, and the qualification states which matrix is meant.

  Source unit: Z.Geometry.Low.pas.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _262_LowVectorLabFrm in '_262_LowVectorLabFrm.pas' {_262_LowVectorLabForm};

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
  Application.CreateForm(T_262_LowVectorLabForm, _262_LowVectorLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _262_LowVectorLabForm.RunAutomation then
        begin
          Halt(_262_LowVectorLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_262_LowVectorLabForm.ExitCode);
end.
