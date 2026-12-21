program _297_Industry_SpcControl;

{
  Demo 297 - industry SPC control room (VCL).

  Standard Delphi layout: .dpr (entry) + .dproj (msbuild settings) +
  _297_SpcControlForm.dfm (the whole window as real controls) + _297_SpcControlForm.pas
  (behaviour) + _297_SpcControlScene.pas (the model and the two plots).

  The binary goes to ..\Binary; intermediate .dcu files are redirected to
  ..\Temp\dcu by the .dproj, so nothing lands next to the sources.

  Every file the demo reads or writes sits beside the executable and is named
  <exe base>_<description>.<ext> (IndustryDemo.Files): the folder is copyable
  as a whole and no path is absolute.

  Switches (used by the automated acceptance pass, no human click needed):
    --selftest        render, write <exe>_preview.png + <exe>_ui.jpg +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout
}

{$APPTYPE GUI}
{$H+}

uses
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.Forms,
  Vcl.Imaging.pngimage,
  IndustryDemo.Files,
  _297_SpcControlForm in '_297_SpcControlForm.pas' {_297_SpcControlForm};

{$R *.res}

function HasSwitch(const Value: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), Value) then
        Exit(True);
end;

function SwitchValue(const Prefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if (Pos(Prefix, ParamStr(I)) = 1) and (Length(ParamStr(I)) > Length(Prefix)) then
        Exit(Copy(ParamStr(I), Length(Prefix) + 1, MaxInt));
end;

{ A size switch is honoured before the window is shown, so the first layout
  already happens at the requested size. }
procedure ApplySizeSwitch(const AForm: TForm);
var
  SizeArg: string;
  P, W, H: Integer;
begin
  SizeArg := SwitchValue('--size=');
  if SizeArg = '' then
      Exit;
  P := Pos('x', LowerCase(SizeArg));
  if P = 0 then
      Exit;
  W := StrToIntDef(Copy(SizeArg, 1, P - 1), 0);
  H := StrToIntDef(Copy(SizeArg, P + 1, MaxInt), 0);
  if (W >= 640) and (H >= 480) then
    begin
      AForm.ClientWidth := W;
      AForm.ClientHeight := H;
    end;
end;

procedure RunSelfTest(const AForm: TSpcControlForm);
var
  UiFile, PreviewFile, ReportFile: string;
  Lines: TStringList;
  FailCount: Integer;
begin
  { Every artefact is <exe base>_<description>.<ext> in the executable folder:
    no data\ sub directory, so the binary folder stays one flat, copyable set. }
  PreviewFile := DemoFile('preview', '.png');
  UiFile := DemoFile('ui', '.jpg');
  ReportFile := DemoFile('selftest', '.txt');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(160);
  Application.ProcessMessages;
  { The window is up and has its final client size now, so this render is the
    one the user will see. }
  AForm.ForceRender;

  if not AForm.SaveChartPng(PreviewFile) then
      Halt(2);
  if not AForm.SaveWindowShot(UiFile) then
      Halt(3);

  FailCount := AForm.FaultCount;
  Lines := TStringList.Create;
  try
    Lines.Text := AForm.ReportText;
    Lines.Add('preview=' + PreviewFile);
    Lines.Add('ui=' + UiFile);
    Lines.Add('exe=' + ParamStr(0));
    Lines.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
    if FailCount > 0 then
        Lines.Add('result=FAIL')
    else
        Lines.Add('result=PASS');
    Lines.SaveToFile(ReportFile, TEncoding.UTF8);
  finally
    Lines.Free;
  end;

  AForm.Hide;
  if FailCount > 0 then
      Halt(1);
  Halt(0);
end;

var
  ShotFile: string;

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := '297 工业 SPC 控制室';
  Application.CreateForm(TSpcControlForm, DemoForm);
  ApplySizeSwitch(DemoForm);

  if HasSwitch('--selftest') then
      RunSelfTest(DemoForm);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      DemoForm.Show;
      Application.ProcessMessages;
      Sleep(160);
      Application.ProcessMessages;
      DemoForm.ForceRender;
      if not DemoForm.SaveWindowShot(ShotFile) then
          Halt(3);
      DemoForm.Hide;
      Halt(0);
    end;

  Application.Run;
end.
