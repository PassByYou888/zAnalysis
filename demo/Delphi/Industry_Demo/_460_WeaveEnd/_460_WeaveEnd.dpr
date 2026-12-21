program _460_WeaveEnd;

{

  Demo 460 - one broken warp end, and the question that was wrong.

  The window is _460_WeaveForm (layout in _460_WeaveForm.dfm); the weave generator, the
  period reader and the 36 cloth bench are in _460_WeaveBench, standing on
  Z.Industry.WeaveGeom.  This file only wires the window to the shell:

    --selftest          run the bench, save preview + ui.jpg + selftest.txt
    --shot=<file>       render once and save the client area
    --size=<w>x<h>      set the client size before rendering

}

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.Forms, Vcl.Graphics,
  _460_WeaveForm in '_460_WeaveForm.pas',
  _460_WeaveBench in '_460_WeaveBench.pas';

{$R *.res}

const
  DemoFolder = '_460_WeaveEnd';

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

procedure WriteSelfTest(const AForm: TWeaveForm; const AFile: string);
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

function RunSelfTest(const AForm: TWeaveForm): Integer;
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
        { a failed run must leave a note, not a modal box nobody can close }
        TFile.WriteAllText(DemoOutFile('selftest_error', '.txt'), E.ClassName + ': ' + E.Message);
        Exit(4);
      end;
  end;

  AForm.Show;
  Application.ProcessMessages;
  Sleep(200);
  Application.ProcessMessages;
  AForm.ForceRender;

  if not AForm.SavePreview(Preview) then Exit(2);
  if not AForm.SaveWindow(Ui) then Exit(3);

  WriteSelfTest(AForm, Report);
  Fails := AForm.FaultCount;
  AForm.Hide;
  AForm.ReleaseHeavy;
  if Fails > 0 then Exit(1);
  Result := 0;
end;

var
  Shot: string;
  Form: TWeaveForm;

begin
  SetProcessDPIAware;
  Application.Initialize;

  Application.MainFormOnTaskbar := True;
  Application.Title := '460 断经判读';
  Application.CreateForm(TWeaveForm, Form);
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
      Sleep(200);
      Application.ProcessMessages;
      Form.ForceRender;
      if not Form.SaveWindow(Shot) then Halt(3);
      Form.Hide;
      Form.ReleaseHeavy;
      Halt(0);
    end;

  Application.Run;
end.
