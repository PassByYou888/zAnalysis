program _374_Container;

{

  Demo 366 - the coating line, five ways to decide to stop (VCL).

  Standard project shape: .dpr entry, .dproj settings, _374_ContainerForm.dfm for
  the window built from real controls, _374_ContainerForm.pas for behaviour,
  _374_ContainerScene.pas for the arithmetic.  No shared units at all: this one uses
  VCL and the RTL only, because the point is the three routes, not the scaffolding.
  Switches used by the acceptance pass:
    --selftest        render, write <exe>_preview.png + <exe>_ui.jpg +
                      <exe>_selftest.txt, exit
    --shot=<file>     show the window, capture it, exit
    --size=<w>x<h>    force a client size, to prove the re-layout

}

{$APPTYPE GUI}
{$H+}

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.Forms, Vcl.Graphics,
  _374_ContainerForm in '_374_ContainerForm.pas' {_374_ContainerForm},
  _374_ContainerScene in '_374_ContainerScene.pas';

{$R *.res}

const
  DemoFolder = '_374_Container';

function OutDir: string;
begin
  { Every file a run produces sits beside the executable. }
  Result := DemoExeDir;
end;

function SwitchOf(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if Pos(APrefix, ParamStr(I)) = 1 then
      begin
        Result := Copy(ParamStr(I), Length(APrefix) + 1, MaxInt);
        Exit;
      end;
end;

function HasSwitch(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then Exit(True);
end;

procedure ApplySize(const AForm: TForm);
var
  S: string;
  P: Integer;
  W, H: Integer;
begin
  S := SwitchOf('--size=');
  if S = '' then Exit;
  P := Pos('x', S);
  if P < 2 then Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W > 320) and (H > 240) then
    begin
      AForm.ClientWidth := W;
      AForm.ClientHeight := H;
    end;
end;

procedure WriteSelfTest(const AForm: TContainerForm; const AFile: string);
var
  Lines: TStringList;
  Fails: Integer;
begin
  Fails := AForm.FaultCount;
  Lines := TStringList.Create;
  try
    Lines.Text := AForm.ReportText;
    Lines.Add('preview=' + DemoOutFile('preview', '.png'));
    Lines.Add('ui=' + DemoOutFile('ui', '.jpg'));
    Lines.Add('exe=' + ParamStr(0));
    Lines.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
    if Fails = 0 then Lines.Add('result=PASS') else Lines.Add('result=FAIL');
    Lines.SaveToFile(AFile, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

function RunSelfTest(const AForm: TContainerForm): Integer;
var
  Dir, Preview, Ui, Report: string;
  Fails: Integer;
begin
  try
    Dir := OutDir;
    Preview := DemoOutFile('preview', '.png');
    Ui := DemoOutFile('ui', '.jpg');
    Report := DemoOutFile('selftest', '.txt');
  except
    on E: Exception do
      begin
        { A failed run must leave a note, not a modal box nobody can close. }
        TFile.WriteAllText(DemoOutFile('selftest_error', '.txt'), E.ClassName + ': ' + E.Message);
        Exit(4);
      end;
  end;

  AForm.Show;
  Application.ProcessMessages;
  Sleep(180);
  Application.ProcessMessages;
  AForm.ForceRender;

  if not AForm.SavePreview(Preview) then Exit(2);
  if not AForm.SaveWindow(Ui) then Exit(3);

  WriteSelfTest(AForm, Report);
  Fails := AForm.FaultCount;
  AForm.Hide;
  if Fails > 0 then Exit(1);
  Result := 0;
end;

var
  Shot: string;
  Form: TContainerForm;

begin
  SetProcessDPIAware;
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := '374 集装箱堆场';
  Application.CreateForm(TContainerForm, Form);
  Form.Boot;
  ApplySize(Form);

  if HasSwitch('--selftest') then
    begin
      Application.Terminate;
      Halt(RunSelfTest(Form));
    end;

  Shot := SwitchOf('--shot=');
  if Shot <> '' then
    begin
      Form.Show;
      Application.ProcessMessages;
      Sleep(180);
      Application.ProcessMessages;
      Form.ForceRender;
      if not Form.SaveWindow(Shot) then Halt(3);
      Form.Hide;
      Halt(0);
    end;

  Application.Run;
end.
