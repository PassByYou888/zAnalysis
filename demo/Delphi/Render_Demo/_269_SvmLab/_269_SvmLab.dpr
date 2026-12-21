program _269_SvmLab;

{
  Demo 269 - SVM classifier lab.

  One training pass, three ways to judge it:

    TrainMultiClassSVM    120 samples on three concentric rings, RBF kernel,
                          four labels flipped on purpose
    PredictMultiClassSVM  one query per grid cell, 42 x 42 cells per frame
    confusion matrix      rebuilt from predictions, never copied from labels
    gamma sweep           four retrains at fixed C, scored both on the training
                          set and on 60 held out samples

  Training is cached on the pair (C, gamma). A slider change trains once and
  the frames in between only predict, which keeps captures deterministic and
  the interactive path responsive.

  Panels:
    DECISION MAP        grid tinted by predicted class, samples on top
    CONFUSION MATRIX    rows truth, columns prediction, precision and recall
    GAMMA SENSITIVITY   amber is train, green is held out, scale 40 to 100

  The rings make gamma matter: no straight line separates them, so a small
  gamma cannot bend and the held out curve drops before the training curve
  does. C and gamma are both live.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _269_SvmLabFrm in '_269_SvmLabFrm.pas' {_269_SvmLabForm};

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
  Application.CreateForm(T_269_SvmLabForm, _269_SvmLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _269_SvmLabForm.RunAutomation then
        begin
          Halt(_269_SvmLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_269_SvmLabForm.ExitCode);
end.
