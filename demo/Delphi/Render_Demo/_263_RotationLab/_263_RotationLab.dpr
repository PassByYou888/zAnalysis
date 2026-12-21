program _263_RotationLab;

{
  Demo 263 - Z.Geometry.Rotation pitch / turn / roll lab.

  Three panels, each one driving exactly one setter and reading the same angle
  back through the matching getter:

    left   : SetPitch(uvec, dvec, angle)  -> ComputePitch  (+ ComputeRoll)
    middle : SetTurn(uvec, dvec, angle)   -> ComputeTurn   (+ ComputePitch)
    right  : SetRoll(uvec, dvec, angle)   -> ComputeRoll   (+ ComputeTurn)

  Every panel starts from the identity attitude (up = +y, forward = +z), so the
  only difference between the three is the function under test. The aircraft
  silhouette is built from the rotated frame itself (forward, right = dvec x uvec,
  tail), the ring is the horizon plane, and the second readout shows that the
  two untouched axes stay at zero.

  Live parameters: pitch, turn, roll.

  Source unit: Z.Geometry.Rotation.pas (with Z.Geometry.Low for the vector
  arithmetic).
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _263_RotationLabFrm in '_263_RotationLabFrm.pas' {_263_RotationLabForm};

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
  Application.CreateForm(T_263_RotationLabForm, _263_RotationLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _263_RotationLabForm.RunAutomation then
        begin
          Halt(_263_RotationLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_263_RotationLabForm.ExitCode);
end.
