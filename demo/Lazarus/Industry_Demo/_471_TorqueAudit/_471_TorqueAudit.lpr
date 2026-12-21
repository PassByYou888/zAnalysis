program _471_TorqueAudit;

{

  Demo 471 - one bolt, three criteria.

  A flange joint at 120 Nm is judged on peak torque, the angle turned after the
  snug point, and the residual torque 24 h later.  Seventy two bolts, ten of
  them wrong in three different ways, because "re-torque, replace, or redo the
  lot" are three different answers and the wrench reads the same for all of
  them.

  Three pages: the torque-angle plot with the pass window, the failure list
  grouped by criterion, and the closing memo plus the per-bolt CSV.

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

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_471_TorqueAudit, and
  every artefact a run writes sits beside the executable.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, Buttons, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _471_TorqueAuditScene, _471_TorqueAuditForm;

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
    row index ("sgBad@2") for a grid or list, which is what a mouse click on a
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
  AuditForm.Repaint;
  AuditForm.Update;
  Application.ProcessMessages;
  if not AuditForm.SaveWindow(AFile) then Halt(3);
end;

var
  Fail: Integer;
  Shot, PageDir, ClickList, Page: string;
  Names: TStringList;
  Driver: TClickDriver;
  Log: TStringList;
  Scene, Scene2: TAuditScene;
  Csv, Tmp: string;
  Lines: TStringList;

  procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
  begin
    if AOk then
        Log.Add('PASS  ' + AName.PadRight(20) + ADetail)
    else
      begin
        Log.Add('FAIL  ' + AName.PadRight(20) + ADetail);
        Inc(Fail);
      end;
  end;

  function GridHas(const AText: string): Boolean;
  var
    R, C: Integer;
  begin
    Result := False;
    for R := 0 to AuditForm.sgBad.RowCount - 1 do
      for C := 0 to AuditForm.sgBad.ColCount - 1 do
        if Pos(AText, AuditForm.sgBad.Cells[C, R]) > 0 then
            Exit(True);
  end;

  procedure SelfTest;
  var
    I: Integer;
    Ok: Boolean;
  begin
    Fail := 0;
    Log := TStringList.Create;
    try
      Log.Add('471 TorqueAudit selftest');
      Log.Add('data = ' + DemoExeDir);
      Log.Add('');

      Scene := TAuditScene.Create;
      try
        Scene.Prepare;
        Log.AddStrings(Scene.Report);
        Log.Add('');

        Check('bolts', True, Format('%d bolts', [AudBolts]));
        Check('bad_count', (Scene.BadCount >= 8) and (Scene.BadCount <= 12),
          Format('%d bolts outside the criteria', [Scene.BadCount]));
        Check('low_torque', Scene.CodeCount('LOW-TORQUE') >= 2,
          Format('%d low', [Scene.CodeCount('LOW-TORQUE')]));
        Check('high_torque', Scene.CodeCount('HIGH-TORQUE') >= 2,
          Format('%d high', [Scene.CodeCount('HIGH-TORQUE')]));
        Check('short_angle', Scene.CodeCount('SHORT-ANGLE') >= 2,
          Format('%d short angle (the fake tight ones)', [Scene.CodeCount('SHORT-ANGLE')]));
        Check('relaxed', Scene.CodeCount('RELAXED') >= 2,
          Format('%d relaxed after 24 h', [Scene.CodeCount('RELAXED')]));
        Check('verdict', Scene.Verdict = 'REJECT LOT', Format('verdict %s', [Scene.Verdict]));

        Scene2 := TAuditScene.Create;
        try
          Scene2.Prepare;
          Ok := (Scene2.BadCount = Scene.BadCount) and
            (Abs(Scene2.Bolt[27].Angle - Scene.Bolt[27].Angle) < 1E-9);
          Check('deterministic', Ok, Format('two runs, %d bad', [Scene.BadCount]));
        finally
          Scene2.Free;
        end;
      finally
        Scene.Free;
      end;

      AuditForm.ShowPage(1);
      Application.ProcessMessages;
      Check('controls', AuditForm.TotalControls > 30,
        Format('%d controls (recursive)', [AuditForm.TotalControls]));
      Check('size', (AuditForm.ClientWidth = 1360) and AuditForm.PageFits,
        Format('%dx%d body %d', [AuditForm.ClientWidth, AuditForm.ClientHeight,
          AuditForm.pnlBody.ClientHeight]));
      Check('grid_rows', AuditForm.sgBad.RowCount = AuditForm.Scene.BadCount + 1,
        Format('%d rows for %d bad bolts', [AuditForm.sgBad.RowCount,
          AuditForm.Scene.BadCount]));
      Check('grid_text', GridHas('SHORT-ANGLE') and GridHas('LOW-TORQUE'),
        'the fake tight and the loose ones are both listed');

      Csv := AuditForm.ExportCsv;
      Lines := TStringList.Create;
      try
        if FileExists(Csv) then
            Lines.LoadFromFile(Csv);
        Check('csv', (Lines.Count >= AudBolts + 2) and (Pos('bolt,torque_nm', Lines[0]) = 1),
          Format('%d lines -> %s', [Lines.Count, ExtractFileName(Csv)]));
      finally
        Lines.Free;
      end;
      Check('memo', (AuditForm.memoConc.Lines.Count > 12) and
        (Pos('471', AuditForm.memoConc.Lines[0]) = 1),
        Format('%d memo lines', [AuditForm.memoConc.Lines.Count]));

      { the three pages are the deliverable a reader looks at, so they are part
        of the test and not a side effect }
      for I := 0 to AudPages - 1 do
        begin
          AuditForm.ShowPage(I);
          Application.ProcessMessages;
          Tmp := DemoOutFile(Format('page%d', [I + 1]), '.png');
          Check('page' + IntToStr(I + 1), AuditForm.SaveWindow(Tmp) and FileExists(Tmp),
            Format('%s %dx%d', [ExtractFileName(Tmp), AuditForm.ClientWidth,
             AuditForm.ClientHeight]));
        end;
      AuditForm.ShowPage(0);
      Application.ProcessMessages;

      if not AuditForm.Visible then
        begin
          AuditForm.Show;
          Application.ProcessMessages;
          Sleep(200);
          Application.ProcessMessages;
        end;
      AuditForm.Repaint;
      AuditForm.Update;
      Check('ui-shot', AuditForm.SaveWindow(DemoOutFile('ui', '.jpg')),
        'client area, widgetset capture');

      Log.Add('');
      if Fail = 0 then
        begin
          Log.Add('RESULT PASS');
          Log.Add('result=PASS');
        end
      else
        begin
          Log.Add(Format('RESULT FAIL %d', [Fail]));
          Log.Add('result=FAIL');
        end;
      Log.SaveToFile(DemoOutFile('selftest', '.txt'));
    finally
      Log.Free;
    end;
  end;

begin
  Application.Initialize;
  Application.Title := '471 拧紧扭矩审计';
  Application.CreateForm(TAuditForm, AuditForm);

  EvidenceBegin('471 torque audit');

  { Every path below runs without a human at the keyboard, so an exception must
    not reach the LCL handler: a dialog nobody clicks looks exactly like a hang. }
  try
    { --size must be applied before the window is mapped, or the shot shows the
      design size and the 1280x820 pass silently measures the wrong window }
    ApplySizeSwitch(AuditForm);
    AuditForm.Show;

    Page := SwitchValue('--page=');
    AuditForm.ShowPage(StrToIntDef(Page, 1) - 1);
    AuditForm.Boot;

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
        with TStringList.Create do
          try
            Text := AuditForm.UiTree;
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
        AuditForm.SavePages(PageDir);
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
        Driver := TClickDriver.Create(AuditForm, Names,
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
