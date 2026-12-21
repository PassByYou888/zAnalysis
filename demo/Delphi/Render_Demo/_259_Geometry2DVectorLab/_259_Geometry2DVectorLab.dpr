program _259_Geometry2DVectorLab;

{
  Demo 259 - Z.Geometry2D vector and shape lab.

  Three live panels, each driven by the real library calls, not by a copy of the
  maths:

    left   : a + b and a - b built with Vec2Add / Vec2Sub, the parallelogram they
             span, Vec2Mul scaling and a Vec2Lerp walk animated by the clock;
    middle : Vec2DotProduct, Vec2Norm (squared length) against Vec2Length, the
             projection parameter t = dot / |a|^2 -> foot = Vec2Mul(a, t),
             Vec2Normalize and Vec2Angle (printed with its own sign convention);
    right  : Vec2Rotation(bbox, delta, pt) which pivots around RectCentre(bbox),
             Mirror(triangle, line), Mirror(rectangle, line) and a dashed mirror
             axis.

  Live parameters: b angle, b length, rotation delta.  Everything else is
  derived, so the three automated frames differ from each other but repeat
  exactly when replayed with the same parameters.

  Source unit: Z.Geometry2D.pas (types TVec2, TRectV2, TLineV2, TTriangle).
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _259_Geometry2DVectorLabFrm in '_259_Geometry2DVectorLabFrm.pas' {_259_Geometry2DVectorLabForm};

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
  Application.CreateForm(T_259_Geometry2DVectorLabForm, _259_Geometry2DVectorLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _259_Geometry2DVectorLabForm.RunAutomation then
        begin
          Halt(_259_Geometry2DVectorLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_259_Geometry2DVectorLabForm.ExitCode);
end.
