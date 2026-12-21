program _419_NoShowSeat;

{

  419 NoShowSeat, Lazarus/FPC entry point.

  A fully released schedule still leaves empty chairs: eight outpatient clinics,
  three ways to decide how many slots to release, and the no-show rate that
  decides whether a backfill work order is opened.

  Ported from S:\Industry_Demo\_419_NoShowSeat\_419_NoShowSeat.dpr. The program
  file keeps the command line and the acceptance run, so the window unit stays
  free of test logic.

  The acceptance run is the source's own five checks, in the source's order, with
  the source's names and detail strings and its `PASS|name|detail` grammar. The
  source writes no title line, so the file this build writes is meant to be
  **byte identical** to the reference selftest.txt: the `checks=N fails=M
  client=WxH controls=K` header first, then one line per check. The reference
  file starts with a UTF-8 BOM, which is why the selftest goes through
  SaveTextUtf8Bom below instead of TStringList.SaveToFile.

  All five checks are substring tests against ReportText, so they only prove the
  formatted totals still read `clinics=8`, `money=9104`, `rate25=25`, `inside=2`
  and `boost=8`. They are reproduced verbatim because the file is a diff target;
  the report file carries the numbers that actually move.

  The source also appends `shown` / `rendered` to <exe>_boot_trace.txt on every
  run, and the port keeps that, because the two lines are the cheapest proof that
  a run reached the render and not just the window creation.

  Switches:
    --selftest        run the five checks, write <exe>_selftest.txt,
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

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_419_NoShowSeat, and
  every file a run writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _419_SeatForm;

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

{ One UTF-8 line appended to the boot trace, no BOM: the reference trace is an
  exact multiple of its two line lengths, so it never carried one. }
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

function RunSelfTest(const AForm: TSeatForm): Integer;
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

    { the source's five checks, in the source's order, with the source's names
      and detail strings. All five are substring tests against ReportText. }
    AddCheck(Lines, Ok, Fails, 'eight clinics loaded',
      HasText(AForm.ReportText, 'clinics=8'), 'eight clinics');
    AddCheck(Lines, Ok, Fails, 'idle-slot loss is positive',
      HasText(AForm.ReportText, 'money=9104'), '9104 idle loss');
    AddCheck(Lines, Ok, Fails, 'a clinic loses a quarter of its book',
      HasText(AForm.ReportText, 'rate25=25'), 'paediatrics at 25%');
    AddCheck(Lines, Ok, Fails, 'the reliable clinics stay inside',
      HasText(AForm.ReportText, 'inside=2'), 'two clinics at 10% or below');
    AddCheck(Lines, Ok, Fails, 'grossing up adds slots',
      HasText(AForm.ReportText, 'boost=8'), 'all eight gross up');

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
  EvidenceBegin('419 clinic seat and no-show');
  Application.Initialize;
  Application.Title := ' 419 NoShowSeat';
  Application.CreateForm(TSeatForm, SeatForm419);
  EvidenceNote('stage lpr.boot');
  SeatForm419.Boot;
  ApplySizeSwitch(SeatForm419);
  SeatForm419.ForceRender;

  { The source appends `shown` / `rendered` to <exe>_boot_trace.txt on *every*
    run, before it looks at the mode, so that file is a run counter and not a
    byte-comparable artifact. Same placement, same two words, once per process. }
  AppendLineUtf8('shown', DemoOutFile('boot_trace', '.txt'));
  AppendLineUtf8('rendered', DemoOutFile('boot_trace', '.txt'));

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
    SeatForm419.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
    RunSelfTest(SeatForm419);

  { --click and --shot must be able to travel together: the plain shot path
    exits the process as soon as it has its bitmap, so a click sweep that also
    asked for a file would silently skip every click. Read the click list first
    and let the driver own the capture when a sweep was requested. }
  ClickList := SwitchValue('--click=');

  ShotFile := SwitchValue('--shot=');
  if (ShotFile <> '') and (ClickList = '') then
    begin
      SeatForm419.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      SeatForm419.ForceRender;
      if not SeatForm419.SaveWindow(ShotFile) then
        Halt(3);
      SeatForm419.Hide;
      SeatForm419.Close;
      Halt(0);
    end;

  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(SeatForm419, Names,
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
