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
    --selftest          write selftest.txt + page1..4.png + ui.jpg, then exit
    --pages=<dir>       write page1..4.png into that folder, then exit
    --shot=<file>       write one window shot, then exit
    --page=<1..4>       open on that page
    --size=<w>x<h>      client size, applied before the window is shown
    --dumpui            write <exe>_ui_tree.txt and exit (port only)
    --click=A;B         press named controls in order, then close (port only)
    --step=<ms>         ms between clicks (default 700)
    --hold=<ms>         ms to stay alive after the last click (default 1400)

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_469_PrintRegister,
  and every artefact a run writes sits beside the executable.

}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, Buttons,
  IndustryDemo.Files, IndustryDemo.Host,
  _469_PrintRegScene, _469_PrintRegForm;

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
    row index ("sgColour@2") for a grid or list, which is what a mouse click on
    a row amounts to. }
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
  RegForm.Repaint;
  RegForm.Update;
  Application.ProcessMessages;
  if not RegForm.SaveWindow(AFile) then Halt(3);
end;

var
  Fail: Integer;
  Shot, PageDir, ClickList, Page: string;
  Names: TStringList;
  Driver: TClickDriver;
  DumpStr: string;
  Log: TStringList;
  Scene, Scene2: TRegScene;
  C: TRegColour;
  Csv, Tmp: string;
  Lines: TStringList;
  I, Fails: Integer;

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

  function CountControls(const AControl: TWinControl): Integer;
  var
    K: Integer;
  begin
    Result := AControl.ControlCount;
    for K := 0 to AControl.ControlCount - 1 do
      if AControl.Controls[K] is TWinControl then
        Inc(Result, CountControls(AControl.Controls[K] as TWinControl));
  end;

  procedure SelfTest;
  begin
    Fails := 0;
    Log := TStringList.Create;
    try
      Log.Add('469 PrintRegister selftest');
      Log.Add('data = ' + DemoExeDir);
      Log.Add('');

      Scene := TRegScene.Create;
      try
        Scene.Prepare;
        Log.Add(Scene.Report);
        Log.Add('');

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
          Format('M sheet %d dy %.3f mm',
          [RegBumpSheet + 1, Scene.Colour[1].Dy[RegBumpSheet]]));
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

      Check('controls', RegForm.TotalControls > 30,
        Format('%d controls (recursive)', [RegForm.TotalControls]));
      Check('size', (RegForm.ClientWidth = 1360) and RegForm.PageFits,
        Format('%dx%d body %d', [RegForm.ClientWidth, RegForm.ClientHeight,
          RegForm.pnlBody.ClientHeight]));

      Csv := RegForm.ExportCsv;
      Lines := TStringList.Create;
      try
        if FileExists(Csv) then
            Lines.LoadFromFile(Csv);
        Check('csv', (Lines.Count >= 97) and (Pos('colour,sheet', Lines[0]) = 1),
          Format('%d lines -> %s', [Lines.Count, ExtractFileName(Csv)]));
      finally
        Lines.Free;
      end;

      { the four pages are the deliverable a reader looks at, so they are part
        of the test and not a side effect }
      for I := 0 to RegPages - 1 do
        begin
          RegForm.ShowPage(I);
          Application.ProcessMessages;
          Tmp := DemoOutFile(Format('page%d', [I + 1]), '.png');
          Check('page' + IntToStr(I + 1), RegForm.SaveWindow(Tmp) and FileExists(Tmp),
            Format('%s %dx%d', [ExtractFileName(Tmp), RegForm.ClientWidth,
             RegForm.ClientHeight]));
        end;
      RegForm.ShowPage(0);
      Application.ProcessMessages;

      if not RegForm.Visible then
        begin
          RegForm.Show;
          Application.ProcessMessages;
          Sleep(200);
          Application.ProcessMessages;
        end;
      RegForm.Repaint;
      RegForm.Update;
      Check('ui-shot', RegForm.SaveWindow(DemoOutFile('ui', '.jpg')),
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
  Application.Title := '469 四色套准';
  Application.CreateForm(TRegForm, RegForm);

  EvidenceBegin('469 print register');

  { Every path below runs without a human at the keyboard, so an exception must
    not reach the LCL handler: a dialog nobody clicks looks exactly like a hang. }
  try
    { --size must be applied before the window is mapped, or the shot shows the
      design size and the 1280x820 pass silently measures the wrong window }
    ApplySizeSwitch(RegForm);
    RegForm.Show;

    Page := SwitchValue('--page=');
    RegForm.ShowPage(StrToIntDef(Page, 1) - 1);
    RegForm.Boot;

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
        DumpStr := RegForm.UiTree;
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
        RegForm.SavePages(PageDir);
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
        Driver := TClickDriver.Create(RegForm, Names,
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
