program _469_PrintRegister;

{

  Demo 469 - four colour offset register.

  One press run of 24 sheets and four plates; K is the reference, so C M Y are
  read against it.  The point of the demo is that a plate can sit inside the
  +/-0.100 mm tolerance and still be the one that will scrap the next batch,
  because it is walking.

  Four pages: the account (four targets), the four plates as numbers, every
  sheet as a point against the tolerance box, and the closing memo.

  Switches:
    --selftest            write selftest.txt, then exit
    --pages=<dir>         write page1..4.png into that folder, then exit
    --shot=<file>         write one window shot, then exit
    --page=<1..4>         open on that page
    --size=<w>x<h>        client size, applied before the window is shown

}

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils, System.Math,
  Vcl.Forms, Vcl.Graphics, Vcl.Dialogs,
  _469_PrintRegScene,
  _469_PrintRegForm in '_469_PrintRegForm.pas' {RegForm};

{$R *.res}

var
  GForm: TRegForm;
  GFails: Integer;
  GLog: TStringList;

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
    if SameText(ParamStr(I), AName) then
      begin
        Result := True;
        Exit;
      end;
end;

procedure Say(const S: string);
begin
  if GetStdHandle(STD_OUTPUT_HANDLE) <> 0 then
    Writeln(S);
end;

procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then
    GLog.Add(Format('PASS  %-20s %s', [AName, ADetail]))
  else
    begin
      GLog.Add(Format('FAIL  %-20s %s', [AName, ADetail]));
      Inc(GFails);
    end;
end;

procedure ApplySize;
var
  S: string;
  P, W, H: Integer;
begin
  S := SwitchOf('--size=');
  if S = '' then
    Exit;
  P := Pos('x', LowerCase(S));
  if P < 2 then
    Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W >= 640) and (H >= 480) then
    begin
      GForm.ClientWidth := W;
      GForm.ClientHeight := H;
    end;
end;

function RunSelfTest: Integer;
var
  Scene, Scene2: TRegScene;
  C: TRegColour;
  Csv: string;
  Lines: TStringList;
  I: Integer;
begin
  GFails := 0;
  GLog := TStringList.Create;
  try
    GLog.Add('469 PrintRegister selftest');
    GLog.Add('data = ' + DemoExeDir);
    GLog.Add('');

    Scene := TRegScene.Create;
    try
      Scene.Prepare;
      GLog.Add(Scene.Report);
      GLog.Add('');

      Check('colours', Length(Scene.Colour[0].Dx) = 24,
        Format('%d plates x %d sheets', [4, Length(Scene.Colour[0].Dx)]));
      C := Scene.Colour[Scene.WorstIndex];
      Check('worst_plate', Scene.WorstCpk < 1.33,
        Format('worst %s cpk %.2f', [C.Code, Scene.WorstCpk]));
      Check('worst_band', (Scene.WorstCpk > 0.4) and (Scene.WorstCpk < 1.33),
        Format('cpk %.2f inside a plausible band', [Scene.WorstCpk]));
      Check('over_found', (Scene.OverCount >= 1) and (Scene.OverCount <= 8),
        Format('%d of %d samples outside +-%.3f mm',
        [Scene.OverCount, 24 * 3, RegTolMm]));
      Check('creep_seen', Scene.Colour[0].TrendX > 0.0006,
        Format('C slope %.4f mm/sheet', [Scene.Colour[0].TrendX]));
      Check('bump_sheet', Scene.Colour[1].Dy[RegBumpSheet] > 0.05,
        Format('M sheet %d dy %.3f mm', [RegBumpSheet + 1, Scene.Colour[1].Dy[RegBumpSheet]]));
      Check('drift_angle', (Scene.DriftAngle > -60) and (Scene.DriftAngle < 60),
        Format('drift %.1f deg', [Scene.DriftAngle]));
      Check('verdict', Scene.Verdict = 'ADJUST',
        Format('verdict %s', [Scene.Verdict]));

      { the same seed must rebuild the same shelf, or a screenshot and this
        file would tell two stories }
      Scene2 := TRegScene.Create;
      try
        Scene2.Prepare;
        Check('deterministic', Abs(Scene2.WorstCpk - Scene.WorstCpk) < 1E-9,
          Format('two runs %.4f / %.4f', [Scene.WorstCpk, Scene2.WorstCpk]));
      finally
        Scene2.Free;
      end;
    finally
      Scene.Free;
    end;

    Check('controls', GForm.TotalControls > 30,
      Format('%d controls (recursive)', [GForm.TotalControls]));
    Check('size', (GForm.ClientWidth = 1360) and GForm.PageFits,
      Format('%dx%d body %d', [GForm.ClientWidth, GForm.ClientHeight,
        GForm.pnlBody.ClientHeight]));

    Csv := GForm.ExportCsv;
    Lines := TStringList.Create;
    try
      if FileExists(Csv) then
        Lines.LoadFromFile(Csv);
      Check('csv', (Lines.Count >= 97) and (Pos('colour,sheet', Lines[0]) = 1),
        Format('%d lines -> %s', [Lines.Count, ExtractFileName(Csv)]));
      for I := 1 to 3 do
        if I <= Lines.Count - 1 then
          ;
    finally
      Lines.Free;
    end;

    GLog.Add('');
    if GFails = 0 then
      begin
        GLog.Add('RESULT PASS');
        GLog.Add('result=PASS');
      end
    else
      begin
        GLog.Add(Format('RESULT FAIL %d', [GFails]));
        GLog.Add('result=FAIL');
      end;
    GLog.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
    Say(GLog.Text);
    Result := GFails;
  finally
    GLog.Free;
  end;
end;

var
  Shot, PageDir: string;
  PageIdx: Integer;
begin
  Application.Initialize;
  Application.Title := '469 四色套准';
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TRegForm, GForm);

  ApplySize;
  GForm.Show;

  if HasSwitch('--selftest') then
    begin
      Application.Terminate;
      Halt(RunSelfTest);
    end;

  PageIdx := StrToIntDef(SwitchOf('--page='), 1);
  GForm.ShowPage(PageIdx - 1);
  GForm.Boot;

  PageDir := SwitchOf('--pages=');
  if PageDir <> '' then
    begin
      if not TDirectory.Exists(PageDir) then
        TDirectory.CreateDirectory(PageDir);
      Say(Format('pages %d -> %s', [GForm.SavePages(PageDir), PageDir]));
      GForm.Close;
      Halt(0);
    end;

  Shot := SwitchOf('--shot=');
  if Shot <> '' then
    begin
      Application.ProcessMessages;
      Sleep(150);
      Application.ProcessMessages;
      GForm.ForceRender;
      if not GForm.SaveWindow(Shot) then
        Halt(3);
      GForm.Close;
      Halt(0);
    end;

  Application.Run;
end.
