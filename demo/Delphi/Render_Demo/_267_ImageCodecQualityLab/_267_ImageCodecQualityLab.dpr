program _267_ImageCodecQualityLab;

{
  Demo 267 - image codec quality lab.

  The scene builds a 96x96 RGBA image in memory, then pushes it through the two
  codecs shipped with Z.MemoryRaster:

    PNG    SaveRasterToPNG, then TryLoadRasterFromPNG on the same stream.
           The round trip is lossless, so PSNR prints the 99 dB cap and the
           samples come back byte for byte.
    JPEG   SaveToJpegYCbCrStream at four quality steps, then LoadFromStream.
           Every decode is kept: the byte count and the PSNR of each step are
           real measurements of the encoder and decoder pair.

  Panels:
    SOURCE AND PNG        the generated raster, drawn through the engine, plus
                          the PNG byte count, bits per pixel and round trip PSNR
    JPEG QUALITY SWEEP    four decoded results, the selected one highlighted
    BLOCK ERROR MAP       mean absolute channel error per 8x8 block of the
                          selected decode, plus a PSNR curve over the four steps

  The one live parameter selects which quality step feeds the error map.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _267_ImageCodecQualityLabFrm in '_267_ImageCodecQualityLabFrm.pas' {_267_ImageCodecQualityLabForm};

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
  Application.CreateForm(T_267_ImageCodecQualityLabForm, _267_ImageCodecQualityLabForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _267_ImageCodecQualityLabForm.RunAutomation then
        begin
          Halt(_267_ImageCodecQualityLabForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_267_ImageCodecQualityLabForm.ExitCode);
end.
