program _470_CableSag;

{

  470 - overhead line sag and clearance, a desk demo of the suite.

  Ten spans of a 220 kV line, conductor at 60 C, clearance to ground against
  the 6.50 m limit.  Three pages: the route profile, the ten spans as numbers,
  and what to do about the short one.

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
  _470_CableSagScene,
  _470_CableSagForm in '_470_CableSagForm.pas' {CableForm};

{$R *.res}

var
  GForm: TCableForm;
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
  S: TCableScene;
  S2: TCableScene;
  Lines: TStringList;
  I: Integer;
  Ok: Boolean;
begin
  Result := 1;
  GLog := TStringList.Create;
  try
    GLog.Add('470 CableSag selftest');
    GLog.Add('data = ' + ExtractFilePath(ParamStr(0)));
    GLog.Add('');
    S := TCableScene.Create;
    try
      S.Prepare;
      for I := 0 to S.Report.Count - 1 do
        GLog.Add(S.Report[I]);
      GLog.Add('');

      Check('spans', True, Format('%d spans, %.0f m total', [SagSpans, S.TotalLength]));
      Check('worst_span', (S.WorstSpan >= 0) and (S.WorstSpan < SagSpans),
        Format('span %d', [S.Span[S.WorstSpan].Id]));
      Check('worst_clear', S.Span[S.WorstSpan].Clear60 < SagLimitM,
        Format('clear60 %.2f m < %.2f m', [S.Span[S.WorstSpan].Clear60, SagLimitM]));
      Check('sag_grows', S.Span[S.WorstSpan].Sag60 > S.Span[S.WorstSpan].Sag40,
        Format('sag40 %.2f -> sag60 %.2f', [S.Span[S.WorstSpan].Sag40, S.Span[S.WorstSpan].Sag60]));
      Check('fail_count', (S.FailCount >= 1) and (S.FailCount <= 3),
        Format('%d spans below the limit', [S.FailCount]));
      Check('warn_count', S.WarnCount >= 1, Format('%d spans in the watch band', [S.WarnCount]));
      Check('verdict', S.Verdict = 'RE-TENSION', Format('verdict %s', [S.Verdict]));
      Check('tension_drop', Abs(S.TensionAt(60) - 23712) < 50,
        Format('T at 60 C %.0f N', [S.TensionAt(60)]));

      S2 := TCableScene.Create;
      try
        S2.Prepare;
        Ok := Abs(S2.Span[S2.WorstSpan].Clear60 - S.Span[S.WorstSpan].Clear60) < 1E-9;
        Check('deterministic', Ok, Format('two runs %.4f', [S.Span[S.WorstSpan].Clear60]));
      finally
        S2.Free;
      end;
    finally
      S.Free;
    end;

    Application.CreateForm(TCableForm, GForm);
    try
      GForm.ShowPage(0);
      Application.ProcessMessages;
      Check('controls', GForm.TotalControls > 30,
        Format('%d controls (recursive)', [GForm.TotalControls]));
      Check('size', (GForm.ClientWidth = 1360) and GForm.PageFits,
        Format('%dx%d body %d', [GForm.ClientWidth, GForm.ClientHeight,
          GForm.pnlBody.ClientHeight]));

      GForm.btnCsvClick(nil);
      Lines := TStringList.Create;
      try
        GForm.btnCsvClick(nil);
        Ok := FileExists(DemoOutFile('rows', '.csv'));
        if Ok then
          Lines.LoadFromFile(DemoOutFile('rows', '.csv'));
        Check('csv', Ok and (Lines.Count >= 11) and (Pos('span,length_m', Lines[0]) = 1),
          Format('%d lines -> %s', [Lines.Count, ExtractFileName(DemoOutFile('rows', '.csv'))]));
      finally
        Lines.Free;
      end;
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
  Application.Title := '470 Cable Sag';
  if not HasSwitch('--selftest') then
    begin
      Application.CreateForm(TCableForm, GForm);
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
