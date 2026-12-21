program _271_ImagingLearnIndex;

{
  Demo 271 - imaging and learning index.

  A contact sheet for the second batch: four labs, one cell each, plus a
  legend that lists the units and the layout contract.

    267  Image Codec Quality Lab   Z.MemoryRaster, PNG and JPEG
    268  Spatial Cluster Lab       Z.Learn.DBSCAN with Z.Geometry2D
    269  SVM Classifier Lab        Z.Learn.SVM
    270  Filter Pipeline Lab       Z.MemoryRaster filters and PSNR

  Nothing here runs a library algorithm at draw time; the page exists so a
  reader who opens this demo first knows which project to run next and which
  unit it exercises. The glyphs are hand drawn shapes in the same visual
  language as the labs, and the ACCENT live parameter rotates a marker so the
  three automated captures differ from each other.
}

{$R *.res}

uses
  System.SysUtils, System.IOUtils,
  System.StartUpCopy,
  FMX.Forms,
  _271_ImagingLearnIndexFrm in '_271_ImagingLearnIndexFrm.pas' {_271_ImagingLearnIndexForm};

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
  Application.CreateForm(T_271_ImagingLearnIndexForm, _271_ImagingLearnIndexForm);
  { Automation must never depend on a human closing the window. }
  if HasAutomationArg then
    begin
      if not Application.IsRealCreateFormsCalled then
          Application.RealCreateForms;
      if _271_ImagingLearnIndexForm.RunAutomation then
        begin
          Halt(_271_ImagingLearnIndexForm.ExitCode);
        end;
    end;
  Application.Run;
  Halt(_271_ImagingLearnIndexForm.ExitCode);
end.
