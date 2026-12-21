program _322_Coord3DLab;

{
  Demo 322 - Z.DrawEngine.Coord3D: a software 3D coordinate system for the 2D
  render engine.

  The library is a camera plus a viewport plus a depth sorted primitive list.
  Every primitive finally reaches TDrawEngine as a normal 2D command, so the
  page chrome, the readouts and the 3D content share one surface.

  Three panels:
    DEPTH LADDER   five identical plates at growing depth. The pixel height of
                   each plate is printed, and it falls as one over depth: this
                   is the -z is farther, therefore smaller contract.
    ORBIT SORT     one shaded box, a floor grid and the three axes seen through
                   an orbit camera; painted far to near by the painter sort.
    PICTURE PLANE  a real photograph on three receding billboards plus one fixed
                   quad, showing picture output in 3D coordinates.

  Files (beside the exe, prefixed with the exe name, never an absolute path):
    _data.json, _run.log, _screen.png, _shot_NN.png, _frame_NN.png, _photo.jpg
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _322_Coord3DLabFrm in '_322_Coord3DLabFrm.pas' {_322_Coord3DLabForm};

{ True when the caller asked for an unattended run. FMX defers the real form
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
  Application.CreateForm(T_322_Coord3DLabForm, _322_Coord3DLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _322_Coord3DLabForm.RunAutomation then
          Halt(_322_Coord3DLabForm.ExitCode);
    end;
  Application.Run;
  Halt(_322_Coord3DLabForm.ExitCode);
end.
