program _471_TorqueAudit;

{

  471 - torque audit of a bolted flange, a desk demo of the suite.

  Seventy two bolts, three criteria (peak torque, angle after snug, residual
  after 24 h).  Three pages: the torque-angle plot, the ten that failed, and
  what to do with the lot.

  Switches:

    --selftest             write selftest.txt, then exit
    --pages=<dir>          write page1..3.png into that folder, then exit
    --shot=<file>          write one window shot, then exit
    --page=<1..3>          open on that page
    --size=<w>x<h>         client size, applied before the window is shown

}

{$APPTYPE GUI}

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.IOUtils, System.Math,
  Vcl.Forms, Vcl.Graphics, Vcl.Dialogs,
  IndustryDemo.Files,
  _471_TorqueAuditScene,
  _471_TorqueAuditForm in '_471_TorqueAuditForm.pas' {AuditForm};

{$R *.res}

var
  GForm: TAuditForm;
  GLog: TStringList;

function SwitchOf(const APrefix: string): string;
var
  I: Integer;
  S: string;
begin
  Result := '';
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      if Pos(APrefix, S) = 1 then
        Exit(Copy(S, Length(APrefix) + 1, MaxInt));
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
    GLog.Add(Format('FAIL  %-20s %s', [AName, ADetail]));
end;

function GridHas(const AText: string): Boolean;
var
  R, C: Integer;
begin
  Result := False;
  for R := 0 to GForm.sgBad.RowCount - 1 do
    for C := 0 to GForm.sgBad.ColCount - 1 do
      if Pos(AText, GForm.sgBad.Cells[C, R]) > 0 then
        Exit(True);
end;

procedure ApplySize;
var
  S: string;
  W, H, P: Integer;
begin
  S := SwitchOf('--size=');
  if S = '' then
    Exit;
  P := Pos('x', S);
  if P < 2 then
    Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W >= 1000) and (H >= 700) then
    begin
      GForm.ClientWidth := W;
      GForm.ClientHeight := H;
    end;
end;

function RunSelfTest: Integer;
var
  S: TAuditScene;
  S2: TAuditScene;
  Lines: TStringList;
  I: Integer;
  Ok: Boolean;
begin
  Result := 1;
  GLog := TStringList.Create;
  try
    GLog.Add('471 TorqueAudit selftest');
    GLog.Add('data = ' + ExtractFilePath(ParamStr(0)));
    GLog.Add('');
    S := TAuditScene.Create;
    try
      S.Prepare;
      for I := 0 to S.Report.Count - 1 do
        GLog.Add(S.Report[I]);
      GLog.Add('');

      Check('bolts', True, Format('%d bolts', [AudBolts]));
      Check('bad_count', (S.BadCount >= 8) and (S.BadCount <= 12),
        Format('%d bolts outside the criteria', [S.BadCount]));
      Check('low_torque', S.CodeCount('LOW-TORQUE') >= 2,
        Format('%d low', [S.CodeCount('LOW-TORQUE')]));
      Check('high_torque', S.CodeCount('HIGH-TORQUE') >= 2,
        Format('%d high', [S.CodeCount('HIGH-TORQUE')]));
      Check('short_angle', S.CodeCount('SHORT-ANGLE') >= 2,
        Format('%d short angle (the fake tight ones)', [S.CodeCount('SHORT-ANGLE')]));
      Check('relaxed', S.CodeCount('RELAXED') >= 2,
        Format('%d relaxed after 24 h', [S.CodeCount('RELAXED')]));
      Check('verdict', S.Verdict = 'REJECT LOT', Format('verdict %s', [S.Verdict]));

      S2 := TAuditScene.Create;
      try
        S2.Prepare;
        Ok := (S2.BadCount = S.BadCount) and (Abs(S2.Bolt[27].Angle - S.Bolt[27].Angle) < 1E-9);
        Check('deterministic', Ok, Format('two runs, %d bad', [S.BadCount]));
      finally
        S2.Free;
      end;
    finally
      S.Free;
    end;

    Application.CreateForm(TAuditForm, GForm);
    try
      GForm.ShowPage(1);
      Application.ProcessMessages;
      Check('controls', GForm.TotalControls > 30,
        Format('%d controls (recursive)', [GForm.TotalControls]));
      Check('size', (GForm.ClientWidth = 1360) and GForm.PageFits,
        Format('%dx%d body %d', [GForm.ClientWidth, GForm.ClientHeight,
          GForm.pnlBody.ClientHeight]));
      Check('grid_rows', GForm.sgBad.RowCount = GForm.Scene.BadCount + 1,
        Format('%d rows for %d bad bolts', [GForm.sgBad.RowCount, GForm.Scene.BadCount]));
      Check('grid_text', GridHas('SHORT-ANGLE') and GridHas('LOW-TORQUE'),
        'the fake tight and the loose ones are both listed');

      GForm.btnCsvClick(nil);
      Lines := TStringList.Create;
      try
        Ok := FileExists(DemoOutFile('rows', '.csv'));
        if Ok then
          Lines.LoadFromFile(DemoOutFile('rows', '.csv'));
        Check('csv', Ok and (Lines.Count >= AudBolts + 2) and (Pos('bolt,torque_nm', Lines[0]) = 1),
          Format('%d lines -> %s', [Lines.Count, ExtractFileName(DemoOutFile('rows', '.csv'))]));
      finally
        Lines.Free;
      end;
      Check('memo', (GForm.memoConc.Lines.Count > 12) and (Pos('471', GForm.memoConc.Lines[0]) = 1),
        Format('%d memo lines', [GForm.memoConc.Lines.Count]));
    finally
      GForm.Free;
      GForm := nil;
    end;

    Ok := True;
    for I := 0 to GLog.Count - 1 do
      if Pos('FAIL', GLog[I]) = 1 then
        Ok := False;
    if Ok then
      begin
        GLog.Add('');
        GLog.Add('RESULT PASS');
        GLog.Add('result=PASS');
        Result := 0;
      end
    else
      begin
        GLog.Add('');
        GLog.Add('RESULT FAIL');
        GLog.Add('result=FAIL');
        Result := 2;
      end;
    GLog.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
    for I := 0 to GLog.Count - 1 do
      Say(GLog[I]);
  finally
    GLog.Free;
    GLog := nil;
  end;
end;

var
  PageDir, Shot: string;
  PageIdx: Integer;
begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := '471 Torque Audit';
  if not HasSwitch('--selftest') then
    begin
      Application.CreateForm(TAuditForm, GForm);
      ApplySize;
      PageIdx := StrToIntDef(SwitchOf('--page='), 1);
      if (PageIdx < 1) or (PageIdx > 3) then
        PageIdx := 1;
      GForm.ShowPage(PageIdx - 1);
      PageDir := SwitchOf('--pages=');
      Shot := SwitchOf('--shot=');
      if (PageDir <> '') or (Shot <> '') then
        begin
          GForm.Show;
          Application.ProcessMessages;
          Sleep(150);
        end;
      if PageDir <> '' then
        begin
          Say(Format('pages %d -> %s', [GForm.SavePages(PageDir), PageDir]));
          Application.Terminate;
        end
      else if Shot <> '' then
        begin
          Application.ProcessMessages;
          Sleep(120);
          if not GForm.SaveWindow(Shot) then
            Say('shot failed ' + Shot);
          Application.Terminate;
        end
      else
        Application.Run;
      Exit;
    end;
  Halt(RunSelfTest);
end.
