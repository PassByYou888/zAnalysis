program _410_MoldChange;

{

  410 MoldChange, Lazarus/FPC entry point.

  Ported from S:\Industry_Demo\_410_MoldChange\_410_MoldChange.dpr. The program
  file keeps the command line and the acceptance run, so the window unit stays
  free of test logic.

  The acceptance run is the source's own six checks, in the source's order, with
  the source's detail strings and its `PASS|name|detail` grammar. The source
  writes no title line and no `data = ` line, so the file this build writes is
  meant to be **byte identical** to the reference selftest.txt - it starts with
  the `checks=N fails=M client=WxH controls=K` header and then one line per
  check. The reference file also starts with a UTF-8 BOM, which is why the
  selftest is written through SaveTextUtf8Bom below rather than TStringList.

  Worth stating plainly: four of the six checks are substring tests against
  ReportText, so they only prove the formatted totals still read `jobs=8`,
  `urgent=4`, `cost=19728` and `r1=122.3`; the fifth is a real comparison
  (`MakespanOf(3) < MakespanOf(1)`, i.e. grouping the mould changes beats
  chasing the due dates) and the sixth pins R3's changeover total at 7.1 h.
  They are reproduced as they are, because the file is a diff target, not a test
  suite; the report file carries the numbers that actually move (jobs, urgent
  count, cost, the three makespans, R3 changeovers, ledger baseline, controls).

  Switches:
    --selftest        run the six checks, write <exe>_selftest.txt,
                      <exe>_report.txt, <exe>_preview.png, <exe>_ui.png,
                      <exe>_ui_tree.txt and <exe>_page1..5.png, exit
    --shot=<file>     show the real window, capture it, exit
    --size=WxH        resize the client area before a shot
    --page=N          open on page N (1..5)
    --click=a;b;c     click the named controls in order, then capture and exit
    --step=ms         wait between clicks; --hold=ms wait before closing

  Differences from the source, all deliberate:

  * The source writes pages through `--pages=<dir>` into an arbitrary folder. The
    port always writes beside the exe, because that is the suite's file rule and
    what keeps a demo copyable.
  * The source's `--dumpui` output name is kept as `<exe>_ui_tree.txt`, written
    by the acceptance run, so it follows the same `<exe>_<what>.<ext>` convention
    as every other artifact.
  * `--click` is the port's own switch; the source exe had no way to drive a
    control, and without it the five pages cannot be proved to be reachable.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_410_MoldChange, and
  every file a run writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _410_MoldForm;

type
  { Drives the controls named on the command line, one per timer tick, and closes
    any modal dialog a click may open. }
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
  FTimer.Interval := 500;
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
      { the state left by the previous click, before this one changes it }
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
        begin
          { panels and labels are clickable too on this console: the five nav
            buttons in the right rail are TPanels with a Tag, not TButtons, and
            the detail handler hangs off the list box }
          if (Ctrl <> nil) and (Ctrl is TControl) then
            begin
              EvidenceNote('click ' + Name);
              if Ctrl is TPanel then
                begin
                  if Assigned(TPanel(Ctrl).OnClick) then TPanel(Ctrl).OnClick(Ctrl);
                end
              else if Ctrl is TLabel then
                begin
                  if Assigned(TLabel(Ctrl).OnClick) then TLabel(Ctrl).OnClick(Ctrl);
                end
              else if Ctrl is TListBox then
                begin
                  { a real mouse click focuses the list before it reports the new
                    index, and LCL hides the selection band while the control is
                    unfocused - without this the sweep capture would show the
                    rewritten memo but no highlighted row }
                  try
                    TListBox(Ctrl).SetFocus;
                  except
                    { a control that cannot take focus still gets the click }
                  end;
                  TListBox(Ctrl).ItemIndex := 0;
                  if Assigned(TListBox(Ctrl).OnClick) then TListBox(Ctrl).OnClick(Ctrl);
                end;
            end
          else
              EvidenceNote('click target not found: ' + Name);
        end;
    end;
  if FIndex >= FNames.Count then
    begin
      if GetTickCount64 - FStarted >= QWord(FHold) then
        begin
          { the state the last click left behind; without this pass the final
            action of a sweep would never reach screen.png }
          if FScreenPath <> '' then
              CaptureForm(FForm, FScreenPath);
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

{ The source writes its selftest with TEncoding.UTF8, and Delphi's UTF8 encoding
  writes a byte order mark. LCL's SaveToFile writes the bytes without one, which
  shows up as a three byte difference at offset 0 and nothing else. The port
  keeps the BOM so the file stays a byte for byte diff target. }
procedure SaveTextUtf8Bom(const AText, AFile: string);
var
  U: UTF8String;
  Buf: TBytes;
  Stream: TFileStream;
begin
  U := UTF8String(AText);
  SetLength(Buf, Length(U) + 3);
  Buf[0] := $EF;
  Buf[1] := $BB;
  Buf[2] := $BF;
  if Length(U) > 0 then
      Move(U[1], Buf[3], Length(U));
  Stream := TFileStream.Create(AFile, fmCreate);
  try
    Stream.WriteBuffer(Buf[0], Length(Buf));
  finally
    Stream.Free;
  end;
end;

function HasText(const AText, APart: string): Boolean;
begin
  { FPC has no TStringHelper.Contains; the source's checks are substring tests,
    so one helper keeps them readable at the call sites }
  Result := Pos(APart, AText) > 0;
end;

procedure AddCheck(const ALines: TStringList; var AOk, AFails: Integer;
  const AName: string; const AGood: Boolean; const ADetail: string);
begin
  { the source's grammar is `flag|name|detail`, with no padding on the name }
  if AGood then
    begin
      Inc(AOk);
      ALines.Add(Format('PASS|%s|%s', [AName, ADetail]));
    end
  else
    begin
      Inc(AFails);
      ALines.Add(Format('FAIL|%s|%s', [AName, ADetail]));
    end;
end;

function RunSelfTest(const AForm: TMoldForm): Integer;
var
  Selftest, Report, UiTree, Preview, Ui: string;
  Lines, Rep: TStringList;
  DataDir: string;
  Fails, Ok: Integer;
begin
  Preview := DemoFile('preview', '.png');
  Ui := DemoFile('ui', '.png');
  Selftest := DemoFile('selftest', '.txt');
  Report := DemoFile('report', '.txt');
  UiTree := DemoFile('ui_tree', '.txt');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(220);
  Application.ProcessMessages;
  AForm.ForceRender;

  Fails := 0;
  Ok := 0;
  Lines := TStringList.Create;
  try
    DataDir := DemoExeDir;
    AForm.Boot;

    { the source's six checks, in the source's order, with the source's names
      and detail strings. Four are substring tests against ReportText; the fifth
      compares R3 against R1 directly, the sixth pins R3's changeover total. }
    AddCheck(Lines, Ok, Fails, 'eight jobs',
      HasText(AForm.ReportText, 'jobs=8'), 'eight moulding jobs');
    AddCheck(Lines, Ok, Fails, 'four urgent',
      HasText(AForm.ReportText, 'urgent=4'), 'due within four days');
    AddCheck(Lines, Ok, Fails, 'cost total 19728',
      HasText(AForm.ReportText, 'cost=19728'), '109.6h x 180');
    AddCheck(Lines, Ok, Fails, 'r1 makespan 122.3',
      HasText(AForm.ReportText, 'r1=122.3'), 'matches page tail');
    AddCheck(Lines, Ok, Fails, 'grouping beats due date',
      AForm.MakespanOf(3) < AForm.MakespanOf(1), 'R3 shorter');
    AddCheck(Lines, Ok, Fails, 'r3 changeover 7.1',
      HasText(AForm.ReportText, 'chg3=7.1'), 'seven changeovers');

    { the source inserts the header after the checks, which is why it can count
      them; keep that order so the file lines up with the reference byte for byte }
    Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
      [Ok + Fails, Fails, AForm.ClientWidth, AForm.ClientHeight, AForm.TotalControls]));
    SaveTextUtf8Bom(Lines.Text, Selftest);

    { the port's own evidence: the report, the two shots, the tree and the five
      page files. Kept out of selftest.txt so that file stays a clean diff target. }
    Rep := TStringList.Create;
    try
      Rep.Text := AForm.ReportText;
      Rep.Add(Format('data_dir=%s', [DataDir]));
      Rep.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
      Rep.Add(Format('faults=%d', [AForm.FaultCount]));
      Rep.Add('preview=' + Preview);
      Rep.Add('ui=' + Ui);
      Rep.Add('exe=' + ParamStr(0));
      if Fails + AForm.FaultCount = 0 then Rep.Add('result=PASS')
      else Rep.Add('result=FAIL');
      Rep.SaveToFile(Report);
    finally
      Rep.Free;
    end;

    AForm.SaveWindow(Preview);
    AForm.SaveWindow(Ui);
    AForm.DumpUi(UiTree);
    AForm.SavePages(DemoExeDir);

    EvidenceNote(Format('selftest result fails=%d', [Fails]));

    Result := Fails + AForm.FaultCount;
  finally
    Lines.Free;
  end;

  AForm.Hide;
  AForm.Close;
  if Result > 0 then
      Halt(1);
end;

var
  PageArg, ClickList, ShotFile: string;
  Names: TStringList;
  Driver: TClickDriver;

begin
  { the source keeps a boot trace; the port keeps the run log instead, which is
    unbuffered so a hang still leaves a readable tail }
  EvidenceBegin('410 mold change');
  Application.Initialize;
  Application.Title := ' 410 MoldChange';
  Application.CreateForm(TMoldForm, MoldForm410);
  EvidenceNote('stage lpr.boot');
  MoldForm410.Boot;
  ApplySizeSwitch(MoldForm410);
  MoldForm410.ForceRender;

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
      MoldForm410.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
      RunSelfTest(MoldForm410);

  { --click and --shot must be able to travel together: the plain shot path
    exits the process as soon as it has its bitmap, so a click sweep that also
    asked for a file would silently skip every click. Read the click list first
    and let the driver own the capture when a sweep was requested. }
  ClickList := SwitchValue('--click=');

  ShotFile := SwitchValue('--shot=');
  if (ShotFile <> '') and (ClickList = '') then
    begin
      MoldForm410.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      MoldForm410.ForceRender;
      if not MoldForm410.SaveWindow(ShotFile) then
          Halt(3);
      MoldForm410.Hide;
      MoldForm410.Close;
      Halt(0);
    end;

  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(MoldForm410, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1600));
      { the driver already writes <exe>_screen.png; an explicit --shot only
        redirects that file, it never adds a second capture point }
      if ShotFile <> '' then Driver.FScreenPath := ShotFile;
      Application.Run;
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
