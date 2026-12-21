program _270_FilterPipelineLab;

{
  Demo 270 - filter pipeline lab.

  A 144 x 144 source with three kinds of content on purpose: hard colour
  bars, a smooth disc with a full grey gradient, and a 4 px checkerboard.

  Stage one, separable Gaussian:
    a 1D kernel is applied across, then down.  Cost is O(radius) per pixel
    instead of O(radius squared) for a 2D kernel of the same support.
    Borders are clamped, which is what a filter does with no padding buffer.

  Stage two, Sobel:
    central differences on the blurred image, magnitude normalised by the
    largest response actually observed, so the picture fills its range.
    A live threshold turns the magnitude into a binary edge mask.

  Stage three, quantisation:
    four levels per channel, once plain and once with a 4 x 4 Bayer threshold
    added before snapping.  Same levels, different texture.

  Every stage is scored with PSNR against the source, so blur cost and dither
  error are numbers, not opinions.  Blur, gradient and mask are recomputed
  only when sigma or the threshold moves.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _270_FilterPipelineLabFrm in '_270_FilterPipelineLabFrm.pas' {_270_FilterPipelineLabForm};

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
  Application.CreateForm(T_270_FilterPipelineLabForm, _270_FilterPipelineLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _270_FilterPipelineLabForm.RunAutomation then
        begin
          Halt(_270_FilterPipelineLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_270_FilterPipelineLabForm.ExitCode);
end.
