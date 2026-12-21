program _423_PlatePit;

{

  423 PlatePit, Lazarus/FPC entry point.

  Twenty-five steel samples, each cut into a 6 x 6 grid, and 900 fields of view
  graded on the five-point scale. The measuring channel is the bright-spot count
  rather than luminance or red rust: a pit that catches the light scores, and so
  does a polished rib, which is exactly the failure the console is about. The
  frame mark is points per hundred fields; the frame verdict is reject, watch or
  pass, and this cue strands most of the batch in the middle band (7 / 16 / 2).

  Ported from S:\Industry_Demo\_423_PlatePit\_423_PlatePit.dpr. The program file
  keeps the command line and the acceptance run, so the window unit stays free of
  test logic.

  The acceptance run is the source's own eight checks, in the source's order,
  with the source's names and detail strings and its `PASS|name|detail` grammar.
  The source writes no title line, so this file is meant to be **byte identical**
  to the reference selftest.txt: a `checks=N fails=M client=WxH controls=K`
  header, then one line per check. The reference starts with a UTF-8 BOM, which
  is why the write goes through SaveTextUtf8Bom instead of TStringList.SaveToFile.

  All eight checks are substring tests against ReportText, so they prove the
  formatted totals still read `frames=25`, `fovs=900`, `full=1`, `failed=0`,
  `above=146`, `bucket=1`, a `worst=` name and a `per100=` roll-up. Only the
  `above=` number moved from 422 to here, in the source's check as well - the
  detail string it prints still says "25 rust samples" because the source never
  rewrote that text, and the file is a diff target, so it stays.

  The source appends `shown` / `rendered` to <exe>_boot_trace.txt on every run
  and nothing else - 421 is the only member of this family whose source also
  writes `hide` / `hidden`, so this port writes the same two words and no more.

  Switches:
    --selftest        run the eight checks, write <exe>_selftest.txt,
                      <exe>_report.txt, <exe>_preview.png, <exe>_ui.png,
                      <exe>_ui_tree.txt and <exe>_page1..5.png, exit
    --shot=<file>     show the real window, capture it, exit
    --size=WxH        resize the client area before a shot
    --page=N          open on page N (1..5)
    --click=a;b;c     click the named controls in order, then capture and exit
    --step=ms         wait between clicks; --hold=ms wait before closing

  Differences from the source, all deliberate:

  * The source writes pages into the exe's own folder through
    `DemoOutFile(pageN)`; the port does the same, which is the suite's file rule
    and what keeps a demo copyable.
  * The source's `--dumpui` output name is kept as `<exe>_ui_tree.txt`, written
    by the acceptance run, so it follows the `<exe>_<what>.<ext>` convention of
    every other artifact.
  * `--click` is the port's own switch; the source exe had no way to drive a
    control, and without it the five pages cannot be proved reachable.
  * The pictures the run reads are the twenty-five photographs renamed with this
    exe's prefix (`<exe>_photos_*.jpg`), because the scan takes a prefix and the
    flat Binary folder holds every demo's pictures side by side.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_423_PlatePit, and
  every file a run reads or writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _423_PitForm;

{ One capture point for the driver. The form's own TakeShot blits the client
  area off the desktop, which is what the source did and what keeps the ledger
  page's memo painted over its grid; CaptureForm renders through the widgetset,
  which puts those two siblings the other way round. }
procedure Shot(AForm: TForm; const AFile: string);
begin
  if AForm is TPitForm then
    TPitForm(AForm).TakeShot(AFile)
  else
    CaptureForm(AForm, AFile);
end;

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
        Shot(FForm, FScreenPath);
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
                  if Assigned(TPanel(Ctrl).OnClick) then
                    TPanel(Ctrl).OnClick(Ctrl);
                end
              else if Ctrl is TLabel then
                begin
                  if Assigned(TLabel(Ctrl).OnClick) then
                    TLabel(Ctrl).OnClick(Ctrl);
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
                  if Assigned(TListBox(Ctrl).OnClick) then
                    TListBox(Ctrl).OnClick(Ctrl);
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
            Shot(FForm, FScreenPath);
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

{ One UTF-8 line appended to the boot trace, no BOM: the reference trace is an
  exact multiple of its line lengths, so it never carried one. }
procedure AppendLineUtf8(const ALine, AFile: string);
var
  U: UTF8String;
  Stream: TFileStream;
begin
  U := UTF8String(ALine + LineEnding);
  if FileExists(AFile) then
    Stream := TFileStream.Create(AFile, fmOpenWrite or fmShareDenyWrite)
  else
    Stream := TFileStream.Create(AFile, fmCreate);
  try
    Stream.Seek(0, soEnd);
    if Length(U) > 0 then
      Stream.WriteBuffer(U[1], Length(U));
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

function RunSelfTest(const AForm: TPitForm): Integer;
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

    { the source's eight checks, in the source's order, with the source's names
      and detail strings. All eight are substring tests against ReportText. }
    AddCheck(Lines, Ok, Fails, 'at least six frames read',
      HasText(AForm.ReportText, 'frames=25'), '25 rust samples');
    AddCheck(Lines, Ok, Fails, 'at least a hundred fields of view',
      HasText(AForm.ReportText, 'fovs=900'), '900 fields');
    AddCheck(Lines, Ok, Fails, 'every frame contributes a full grid',
      HasText(AForm.ReportText, 'full=1'), '36 fields each');
    AddCheck(Lines, Ok, Fails, 'no frame rejected by the loader',
      HasText(AForm.ReportText, 'failed=0'), 'loader clean');
    AddCheck(Lines, Ok, Fails, 'the fixed cut finds something',
      HasText(AForm.ReportText, 'above=146'), '146 fields over');
    AddCheck(Lines, Ok, Fails, 'every field lands in exactly one bucket',
      HasText(AForm.ReportText, 'bucket=1'), 'five buckets sum');
    AddCheck(Lines, Ok, Fails, 'a worst frame is identified',
    HasText(AForm.ReportText, 'worst=') and
    not HasText(AForm.ReportText, 'worst=' + DemoExeBase),
      'worst frame named');
    AddCheck(Lines, Ok, Fails, 'the robust cut produces a roll-up',
      HasText(AForm.ReportText, 'per100='), 'per hundred roll-up');

    { the source inserts the header after the checks, which is why it can count
      them; keep that order so the file lines up with the reference byte for byte }
    Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
      [Ok + Fails, Fails, AForm.ClientWidth, AForm.ClientHeight,
       AForm.TotalControls]));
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
      if Fails + AForm.FaultCount = 0 then
        Rep.Add('result=PASS')
      else
        Rep.Add('result=FAIL');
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

  { no `hide` / `hidden` tail here: the 423 source's .dpr does not write those
    two words, unlike 421, so the trace this build leaves is the same two lines
    per run the reference leaves and nothing more }
  AForm.Close;
  if Result > 0 then
    Halt(1);
end;

var
  PageArg, ClickList, ShotFile: string;
  Names: TStringList;
  Driver: TClickDriver;

begin
  EvidenceBegin('423 plate pit');
  Application.Initialize;
  Application.Title := ' 423 PlatePit';
  Application.CreateForm(TPitForm, PitForm423);
  EvidenceNote('stage lpr.boot');
  PitForm423.Boot;
  ApplySizeSwitch(PitForm423);
  PitForm423.ForceRender;

  { The source appends `shown` / `rendered` to <exe>_boot_trace.txt on *every*
    run, before it looks at the mode, so that file is a run counter and not a
    byte-comparable artifact. Same placement, same two words, once per process. }
  AppendLineUtf8('shown', DemoOutFile('boot_trace', '.txt'));
  AppendLineUtf8('rendered', DemoOutFile('boot_trace', '.txt'));

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
    PitForm423.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
    RunSelfTest(PitForm423);

  { --click and --shot must be able to travel together: the plain shot path
    exits the process as soon as it has its bitmap, so a click sweep that also
    asked for a file would silently skip every click. Read the click list first
    and let the driver own the capture when a sweep was requested. }
  ClickList := SwitchValue('--click=');

  ShotFile := SwitchValue('--shot=');
  if (ShotFile <> '') and (ClickList = '') then
    begin
      PitForm423.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      PitForm423.ForceRender;
      if not PitForm423.SaveWindow(ShotFile) then
        Halt(3);
      PitForm423.Hide;
      PitForm423.Close;
      Halt(0);
    end;

  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(PitForm423, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1600));
      { the driver already writes <exe>_screen.png; an explicit --shot only
        redirects that file, it never adds a second capture point }
      if ShotFile <> '' then
        Driver.FScreenPath := ShotFile;
      Application.Run;
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
