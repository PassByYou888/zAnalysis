program _470_CableSag;

{

  Demo 470 - overhead line sag and clearance.

  Ten spans of a 220 kV line at the 60 C worst case, clearance to ground against
  the 6.50 m limit.  The point of the demo is that the span which looks fine in
  winter is the one that limits the line in summer, and that the number a
  linesman acts on is "how many metres short".

  Three pages: the route profile, the ten spans as numbers with the margin as
  bars, and the closing memo plus the per-span CSV.

  Switches:
    --selftest          write selftest.txt + page1..3.png + ui.jpg, then exit
    --pages=<dir>       write page1..3.png into that folder, then exit
    --shot=<file>       write one window shot, then exit
    --page=<1..3>       open on that page
    --size=<w>x<h>      client size, applied before the window is shown
    --dumpui            write <exe>_ui_tree.txt and exit (port only)
    --click=A;B         press named controls in order, then close (port only)
    --step=<ms>         ms between clicks (default 700)
    --hold=<ms>         ms to stay alive after the last click (default 1400)

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_470_CableSag, and
  every artefact a run writes sits beside the executable.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, Buttons,
  IndustryDemo.Files, IndustryDemo.Host,
  _470_CableSagScene, _470_CableSagForm;

type
  { Drives the controls named on the command line, one per timer tick, and
    closes any modal dialog a click may open, so a sweep never stops on one. }
  TClickDriver = class
  private
    FForm: TForm;
    FNames: TStringList;
    FStep: Integer;
    FHold: Integer;
    FIndex: Integer;
    FStarted: QWord;
    FTimer: TTimer;
    FWatch: TTimer;
    procedure Tick(Sender: TObject);
    procedure Watch(Sender: TObject);
  public
    constructor Create(AForm: TForm; const ANames: TStringList;
      const AStep, AHold: Integer);
    destructor Destroy; override;
  end;

constructor TClickDriver.Create(AForm: TForm; const ANames: TStringList;
  const AStep, AHold: Integer);
begin
  inherited Create;
  FForm := AForm;
  FNames := ANames;
  FStep := AStep;
  FHold := AHold;
  FIndex := 0;
  FStarted := GetTickCount64;
  FTimer := TTimer.Create(nil);
  FTimer.Interval := FStep;
  FTimer.OnTimer := @Tick;
  FTimer.Enabled := True;
  FWatch := TTimer.Create(nil);
  FWatch.Interval := 250;
  FWatch.OnTimer := @Watch;
  FWatch.Enabled := True;
end;

destructor TClickDriver.Destroy;
begin
  FTimer.Free;
  FWatch.Free;
  inherited Destroy;
end;

procedure TClickDriver.Tick(Sender: TObject);
var
  Comp: TComponent;
  Target: string;
  Row, P: Integer;
  L: TListBox;
begin
  if FIndex >= FNames.Count then
    begin
      { the list is done; hold, then close the window so Application.Run
        returns even if a modal was left open }
      if GetTickCount64 - FStarted < QWord(FStep * FNames.Count + FHold) then
          Exit;
      FTimer.Enabled := False;
      FForm.Close;
      Exit;
    end;

  { FindComponent hands back a TComponent, not a TControl.  A name may carry a
    row index ("sgSpan@2") for a grid or list, which is what a mouse click on a
    row amounts to. }
  Target := FNames[FIndex];
  Row := -1;
  P := Pos('@', Target);
  if P > 0 then
    begin
      Row := StrToIntDef(Copy(Target, P + 1, MaxInt), -1);
      Target := Copy(Target, 1, P - 1);
    end;
  Comp := FForm.FindComponent(Target);
  if Comp is TButton then
    begin
      EvidenceNote('click ' + Target);
      TButton(Comp).Click;
    end
  else if Comp is TSpeedButton then
    begin
      EvidenceNote('click ' + Target);
      TSpeedButton(Comp).Click;
    end
  else if Comp is TListBox then
    begin
      L := TListBox(Comp);
      if (Row >= 0) and (Row < L.Items.Count) then
        begin
          L.ItemIndex := Row;
          EvidenceNote(Format('click %s row %d', [Target, Row]));
          if Assigned(L.OnClick) then
              L.OnClick(L);
        end
      else
          EvidenceNote(Format('click miss %s row %d', [Target, Row]));
    end
  else
      EvidenceNote('click miss ' + FNames[FIndex]);
  Inc(FIndex);
end;

procedure TClickDriver.Watch(Sender: TObject);
begin
  { Only forms other than the demo window are closed, so the sweep can never
    close the demo itself. }
  if (Screen.ActiveCustomForm <> nil) and (Screen.ActiveCustomForm <> FForm) then
    begin
      EvidenceNote('close modal ' + Screen.ActiveCustomForm.ClassName);
      Screen.ActiveCustomForm.Close;
    end;
end;

procedure RunShot(const AFile: string);
begin
  Application.ProcessMessages;
  Sleep(120);
  Application.ProcessMessages;
  CableForm.Repaint;
  CableForm.Update;
  Application.ProcessMessages;
  if not CableForm.SaveWindow(AFile) then Halt(3);
end;

var
  Fail: Integer;
  Shot, PageDir, ClickList, Page: string;
  Names: TStringList;
  Driver: TClickDriver;
  DumpStr: string;
  Log: TStringList;
  Scene, Scene2: TCableScene;
  Csv, Tmp: string;
  Lines: TStringList;
  I, Fails: Integer;
  Span: TSpan;

  procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
  begin
    if AOk then
        Log.Add('PASS  ' + AName.PadRight(20) + ADetail)
    else
      begin
        Log.Add('FAIL  ' + AName.PadRight(20) + ADetail);
        Inc(Fails);
      end;
  end;

  procedure SelfTest;
  begin
    Fails := 0;
    Log := TStringList.Create;
    try
      Log.Add('470 CableSag selftest');
      Log.Add('data = ' + DemoExeDir);
      Log.Add('');

      Scene := TCableScene.Create;
      try
        Scene.Prepare;
        Log.AddStrings(Scene.Report);
        Log.Add('');

        Check('spans', SagSpans = 10,
          Format('%d spans, %.0f m total', [SagSpans, Scene.TotalLength]));
        Check('worst_span', (Scene.WorstSpan >= 0) and (Scene.WorstSpan < SagSpans),
          Format('span %d', [Scene.Span[Scene.WorstSpan].Id]));
        Check('worst_clear', Scene.Span[Scene.WorstSpan].Clear60 < SagLimitM,
          Format('clear60 %.2f m < %.2f m',
          [Scene.Span[Scene.WorstSpan].Clear60, SagLimitM]));
        Span := Scene.Span[Scene.WorstSpan];
        Check('sag_grows', Span.Sag60 > Span.Sag40,
          Format('sag40 %.2f -> sag60 %.2f', [Span.Sag40, Span.Sag60]));
        Check('fail_count', (Scene.FailCount >= 1) and (Scene.FailCount <= 3),
          Format('%d spans below the limit', [Scene.FailCount]));
        Check('warn_count', Scene.WarnCount >= 1,
          Format('%d spans in the watch band', [Scene.WarnCount]));
        Check('verdict', Scene.Verdict = 'RE-TENSION',
          Format('verdict %s', [Scene.Verdict]));
        Check('tension_drop', Abs(Scene.TensionAt(60) - 23712) < 50,
          Format('T at 60 C %.0f N', [Scene.TensionAt(60)]));

        { the same constants must rebuild the same line, or a screenshot and this
          file would tell two stories }
        Scene2 := TCableScene.Create;
        try
          Scene2.Prepare;
          Check('deterministic',
            Abs(Scene2.Span[Scene2.WorstSpan].Clear60 - Span.Clear60) < 1E-9,
            Format('two runs %.4f', [Span.Clear60]));
        finally
          Scene2.Free;
        end;
      finally
        Scene.Free;
      end;

      Check('controls', CableForm.TotalControls > 30,
        Format('%d controls (recursive)', [CableForm.TotalControls]));
      Check('size', (CableForm.ClientWidth = 1360) and CableForm.PageFits,
        Format('%dx%d body %d', [CableForm.ClientWidth, CableForm.ClientHeight,
          CableForm.pnlBody.ClientHeight]));

      Csv := CableForm.ExportCsv;
      Lines := TStringList.Create;
      try
        if FileExists(Csv) then
            Lines.LoadFromFile(Csv);
        Check('csv', (Lines.Count >= 11) and (Pos('span,length_m', Lines[0]) = 1),
          Format('%d lines -> %s', [Lines.Count, ExtractFileName(Csv)]));
      finally
        Lines.Free;
      end;

      { the three pages are the deliverable a reader looks at, so they are part
        of the test and not a side effect }
      for I := 0 to SagPages - 1 do
        begin
          CableForm.ShowPage(I);
          Application.ProcessMessages;
          Tmp := DemoOutFile(Format('page%d', [I + 1]), '.png');
          Check('page' + IntToStr(I + 1), CableForm.SaveWindow(Tmp) and FileExists(Tmp),
            Format('%s %dx%d', [ExtractFileName(Tmp), CableForm.ClientWidth,
             CableForm.ClientHeight]));
        end;
      CableForm.ShowPage(0);
      Application.ProcessMessages;

      if not CableForm.Visible then
        begin
          CableForm.Show;
          Application.ProcessMessages;
          Sleep(200);
          Application.ProcessMessages;
        end;
      CableForm.Repaint;
      CableForm.Update;
      Check('ui-shot', CableForm.SaveWindow(DemoOutFile('ui', '.jpg')),
        'client area, widgetset capture');

      Log.Add('');
      if Fails = 0 then
        begin
          Log.Add('RESULT PASS');
          Log.Add('result=PASS');
        end
      else
        begin
          Log.Add(Format('RESULT FAIL %d', [Fails]));
          Log.Add('result=FAIL');
        end;
      Log.SaveToFile(DemoOutFile('selftest', '.txt'));
      Fail := Fails;
    finally
      Log.Free;
    end;
  end;

begin
  Application.Initialize;
  Application.Title := '470 架空线弧垂';
  Application.CreateForm(TCableForm, CableForm);

  EvidenceBegin('470 cable sag');

  { Every path below runs without a human at the keyboard, so an exception must
    not reach the LCL handler: a dialog nobody clicks looks exactly like a hang. }
  try
    { --size must be applied before the window is mapped, or the shot shows the
      design size and the 1280x820 pass silently measures the wrong window }
    ApplySizeSwitch(CableForm);
    CableForm.Show;

    Page := SwitchValue('--page=');
    CableForm.ShowPage(StrToIntDef(Page, 1) - 1);
    CableForm.Boot;

    if HasSwitch('--selftest') then
      begin
        Application.ProcessMessages;
        SelfTest;
        if Fail > 0 then Halt(1) else Halt(0);
      end;

    if HasSwitch('--dumpui') then
      begin
        Application.ProcessMessages;
        Sleep(150);
        Application.ProcessMessages;
        DumpStr := CableForm.UiTree;
        with TStringList.Create do
          try
            Text := DumpStr;
            SaveToFile(DemoFile('ui_tree', '.txt'));
          finally
            Free;
          end;
        Halt(0);
      end;

    PageDir := SwitchValue('--pages=');
    if PageDir <> '' then
      begin
        if not DirectoryExists(PageDir) then
            ForceDirectories(PageDir);
        CableForm.SavePages(PageDir);
        Halt(0);
      end;

    Shot := SwitchValue('--shot=');
    if Shot <> '' then
      begin
        Application.ProcessMessages;
        Sleep(150);
        RunShot(Shot);
        Halt(0);
      end;

    ClickList := SwitchValue('--click=');
    if ClickList <> '' then
      begin
        Application.ProcessMessages;
        Names := TStringList.Create;
        SplitNames(ClickList, Names);
        Driver := TClickDriver.Create(CableForm, Names,
          StrToIntDef(SwitchValue('--step='), 700),
          StrToIntDef(SwitchValue('--hold='), 1400));
        Application.Run;
        Driver.Free;
        Names.Free;
        Halt(0);
      end;

    Application.Run;
  except
    on E: Exception do
      begin
        EvidenceNote('unhandled ' + E.ClassName + ': ' + E.Message);
        EvidenceFinish;
        { 9: the run died, and the log above says where }
        Halt(9);
      end;
  end;
end.
