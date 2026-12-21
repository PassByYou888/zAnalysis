program _217_PrimitiveLanguage;

{
  V:\ demo 217 - Primitive Language.

  Ported from Render\FMXRenderDemoSuite\LiveProjects\01_primitives.

  The port is deliberately self contained.  The former DemoCommon, DemoEffect
  Utils, DemoMotion and DemoScene units of the demo suite are folded into this
  single unit, so the project no longer depends on the demo*.pas library.
  Exactly two files implement the demo: this unit and the FMX form.

  Rendering contract:
    - every paint binds TDrawEngineInterface_FMX to the real TPaintBox canvas;
    - the scene is authored in a fixed 1600 x 900 space and mapped to the paint
      box with one uniform scale, so the frame is never stretched;
    - the three live parameters are owned by the scene descriptor and arrive in
      TDemoContext.LiveParam.

  Automation contract (no human interaction is ever required):
    --auto [-frames=N]          render deterministic frames beside the exe,
                                write <exe>_frame_00..NN.png and <exe>_run.log,
                                then exit
    --p0=<v> --p1=<v> --p2=<v>  preset live parameters before rendering
    --ui-shot=<file>            show the live window, screenshot it, save, exit
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _217_PrimitiveLanguageFrm in '_217_PrimitiveLanguageFrm.pas' {_217_PrimitiveLanguageForm};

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
  Application.CreateForm(T_217_PrimitiveLanguageForm, _217_PrimitiveLanguageForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _217_PrimitiveLanguageForm.RunAutomation then
        begin
          Halt(_217_PrimitiveLanguageForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_217_PrimitiveLanguageForm.ExitCode);
end.
