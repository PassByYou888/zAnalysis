program _398_Turf;

{

  Demo 398 - dry patch inspection on amenity grass, rebuilt on top of a surviving
  exe.

  Six real site photographs are stretched to 40x40, cut into five horizontal
  slices each and scored by brightness: healthy turf reflects, a light thinning, a
  mid wear line, a bare patch, a walked edge and a heavy scorch do not. The thirty
  slice scores are stretched onto 0..100 inside the run, graded 1..4 and priced
  against a fixed 444 yuan pool, which is what the ledger page shows. The three
  "routes" are the recording scheme's constants, not an algorithm - this demo
  rebuilds the outer console, and its own dpr says so.

  The photograph folder holds a stray `_t1.jpg` (a byte copy of turf_bare.jpg) and
  a `_orig` subdirectory. The source globs *.jpg, sorts and truncates to six, so
  `_t1` sorts first and turf_mid is the one dropped: the six rows are _t1,
  turf_bare, turf_clean, turf_edge, turf_heavy, turf_light. The stray file is part
  of the evidence, so it is copied beside the exe like the rest.

  Here the window unit and the folder agree on the name; on the mud-coat console
  (_396_MudForm2) they did not, which is why that one carries a unit name that
  does not match its project.

  Pages: 1 the six photos over the 30-slice table, 2..4 one route each, 5 the
  ledger.

  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_398_Turf\_398_Turf.dpr. The program file
  keeps the command line and the acceptance run, so the window unit stays free of
  test logic. The acceptance run is the source's own ten checks, unchanged and in
  the same order, behind the same `checks= fails= client= controls=` header - that
  header plus the ten lines plus the three report lines are the block a Delphi run
  of the same sources can be diffed against. The budget check keeps the family's
  own mismatch: it searches `budget=444` while its detail string says 119453,
  exactly as the dpr does.

  The reference `ledger.csv` in V:\Binary\data\_398_Turf was written by a
  different build (header `stamp,mean_gap,worst_photo,worst_band,grade,budget`),
  so only the ledger total printed on page 5 is used here.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_398_Turf, and every
  file a run writes sits beside the exe as <exe>_<what>.<ext>.

  Switches:
    --selftest        render, write <exe>_page1..5.png, <exe>_preview.png,
                      <exe>_ui.png, <exe>_selftest.txt and <exe>_report.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --size=WxH        resize the window before a shot (the layout is anchored)
    --page=N          open on page N (1..5)
    --click=a;b;c     click the named buttons in order, then capture and exit
    --step=ms         wait between clicks; --hold=ms wait before the capture

  The build must stay byte-clean: CRLF endings, no BOM, no absolute path. }
{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls, StdCtrls,
  IndustryDemo.Files, IndustryDemo.Host,
  _398_TurfForm;

type
  { Drives the controls named on the command line, one per timer tick, and
    closes any modal dialog a click may open. }
  TClickDriver = class
  private
    FForm: TForm;
    FNames: TStringList;
    FStep: Integer;
    FHold: Integer;
    FIndex: Integer;
    FStarted: QWord;
    FScreenPath: string;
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
  FScreenPath := DemoOutFile('screen', '.png');
  FTimer := TTimer.Create(nil);
  FTimer.Interval := 400;
  FTimer.OnTimer := @Tick;
  FTimer.Enabled := True;
  FWatch := TTimer.Create(nil);
  FWatch.Interval := 250;
  FWatch.OnTimer := @Watch;
  FWatch.Enabled := True;
end;

destructor TClickDriver.Destroy;
begin
  FWatch.Free;
  FTimer.Free;
  inherited Destroy;
end;

procedure TClickDriver.Tick(Sender: TObject);
var
  Ctrl: TControl;
  Btn: TButton;
  Name: string;
begin
  FTimer.Enabled := False;
  if FIndex < FNames.Count then
    begin
      { the state left by the previous click, before this one changes it;
        CaptureForm writes its own log line }
      if FScreenPath <> '' then
          CaptureForm(FForm, FScreenPath);
      Name := FNames[FIndex];
      Inc(FIndex);
      Ctrl := FForm.FindComponent(Name) as TControl;
      if Ctrl is TButton then
        begin
          Btn := TButton(Ctrl);
          EvidenceNote('click ' + Name);
          if Assigned(Btn.OnClick) then
              Btn.OnClick(Btn);
        end
      else
          EvidenceNote('click target not found: ' + Name);
    end;
  if FIndex >= FNames.Count then
    begin
      if GetTickCount64 - FStarted >= QWord(FHold) then
        begin
          FTimer.Enabled := False;
          FWatch.Enabled := False;
          FForm.Close;
          Exit;
        end;
    end;
  FTimer.Interval := FStep;
  FTimer.Enabled := True;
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

function Check(const ALines: TStringList; const AName, ADetail: string;
  const AOk: Boolean): Integer;
begin
  if AOk then Result := 0 else Result := 1;
  ALines.Add(Format('PASS|%s|%s', [AName, ADetail]));
  if not AOk then
      ALines[ALines.Count - 1] := Format('FAIL|%s|%s', [AName, ADetail]);
end;

function RunSelfTest(const AForm: TTurfForm): Integer;
var
  Report, ReportCopy, Ui, Preview, UiTree: string;
  Lines, Copy: TStringList;
  Fails, Ok, Pages: Integer;
  Rep: string;
  Board: Boolean;
begin
  Preview := DemoFile('preview', '.png');
  Ui := DemoFile('ui', '.png');
  Report := DemoFile('selftest', '.txt');
  ReportCopy := DemoFile('report', '.txt');
  UiTree := DemoFile('ui_tree', '.txt');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(220);
  Application.ProcessMessages;
  AForm.ForceRender;

  { the source reads the report while the console still sits on page 1 (its
    --pages run is a separate process), so the memo still carries the first
    page's wording. Keep that order: report and window shots first, the page
    walk after them, and leave the console back on the overview. }
  Rep := AForm.ReportText;

  Board := AForm.SaveWindow(Preview);
  Board := AForm.SaveWindow(Ui);

  Pages := AForm.SavePages(DemoExeDir);
  AForm.ShowPage(0);
  AForm.ForceRender;

  Lines := TStringList.Create;
  try
    Fails := 0;
    Ok := 0;
    { the source's ten checks, in the source's order and wording. Note the
      budget check searches for `budget=444` while its own detail string says
      119453 - that mismatch is the source's, and it is copied as it stands. }
    if Pos('photos=6', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'six photos are read', '6 photos', True)) end
    else
        Inc(Fails, Check(Lines, 'six photos are read', 'photo count off', False));
    if Pos('rows=30', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'thirty bands are built', '30 bands', True)) end
    else
        Inc(Fails, Check(Lines, 'thirty bands are built', 'band count off', False));
    if Pos('routes=3', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'three routes are scored', '3 routes', True)) end
    else
        Inc(Fails, Check(Lines, 'three routes are scored', 'route count off', False));
    if Pos('route_R1=score', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'every route carries a score', 'score present', True)) end
    else
        Inc(Fails, Check(Lines, 'every route carries a score', 'score missing', False));
    if Pos('gradeMAE ', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'the grade gap matches the run', 'gap present', True)) end
    else
        Inc(Fails, Check(Lines, 'the grade gap matches the run', 'gap missing', False));
    if Pos('budget=444', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'the budget pool survives', '119453', True)) end
    else
        Inc(Fails, Check(Lines, 'the budget pool survives', 'budget off', False));
    if Pos('list_rows=4', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'the detail list holds rows', '4 rows', True)) end
    else
        Inc(Fails, Check(Lines, 'the detail list holds rows', 'list off', False));
    if Pos('pages=5', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'the deck carries five pages', '5 pages', True)) end
    else
        Inc(Fails, Check(Lines, 'the deck carries five pages', 'page count off', False));
    if Pos('memo_chars=', Rep) > 0 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'the conclusion memo is written', 'memo present', True)) end
    else
        Inc(Fails, Check(Lines, 'the conclusion memo is written', 'memo empty', False));
    if AForm.TotalControls > 15 then
      begin Inc(Ok); Inc(Fails, Check(Lines, 'the form carries its controls', 'controls live', True)) end
    else
        Inc(Fails, Check(Lines, 'the form carries its controls', 'too few controls', False));

    Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
      [Ok + Fails, Fails, AForm.ClientWidth, AForm.ClientHeight,
       AForm.TotalControls]));
    Lines.Add('');
    Lines.Add(AForm.Report.Text);

    { the port's own evidence: the five page files, the two shots and the paths }
    Lines.Add(Format('data_dir=%s', [DemoExeDir]));
    Lines.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
    Lines.Add(Format('faults=%d', [AForm.FaultCount]));
    Lines.Add('preview=' + Preview);
    Lines.Add('ui=' + Ui);
    Lines.Add('exe=' + ParamStr(0));
    if (Fails + AForm.FaultCount) = 0 then Lines.Add('result=PASS')
    else Lines.Add('result=FAIL');
    Lines.SaveToFile(Report);

    Copy := TStringList.Create;
    try
      Copy.Text := Rep;
      Copy.SaveToFile(ReportCopy);
    finally
      Copy.Free;
    end;
    AForm.DumpUi(UiTree);

    { the click handlers the sweep exercises, fired once so the csv the source
      exports exists even on a plain selftest run }
    AForm.DoCsvClick;
    AForm.DoLedgerClick;
    EvidenceNote(Format('pages=%d board=%s', [Pages,
      BoolToStr(Board, True)]));
    Result := Fails + AForm.FaultCount;
  finally
    Lines.Free;
  end;

  EvidenceNote(Format('selftest result=%s fail=%d',
    [BoolToStr(Result = 0, True), Result]));
  AForm.Hide;
  AForm.Close;
  if Result > 0 then
      Halt(1);
  Halt(0);
end;

var
  ShotFile, ClickList, PageArg: string;
  Names: TStringList;
  Driver: TClickDriver;

begin
  { the source writes no log at all; the port opens one so a click sweep leaves
    an audit trail beside the exe }
  EvidenceBegin('398 turf');
  Application.Initialize;
  Application.Title := ' 398 Turf';
  Application.CreateForm(TTurfForm, TurfForm398);
  EvidenceNote('stage lpr.selftest.begin');
  ApplySizeSwitch(TurfForm398);

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
      TurfForm398.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
      RunSelfTest(TurfForm398);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      TurfForm398.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      TurfForm398.ForceRender;
      if not TurfForm398.SaveWindow(ShotFile) then
          Halt(3);
      TurfForm398.Hide;
      TurfForm398.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(TurfForm398, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1400));
      Application.Run;
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.