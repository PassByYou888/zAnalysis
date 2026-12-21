program _433_WipPace;

{

  433 WipPace, Lazarus/FPC entry point.

  Six assembly stations are pulled through a 180 day horizon by three picking rules and
  the console prices whatever expires.  The source program file is short: it
  creates the window, proves ten things and (on a separate switch) captures the
  five pages.  That shape is kept, including the two details that decide whether
  the acceptance file matches byte for byte:

  * the source writes `args_debug.txt` *before* `Application.Initialize`, with
    `count=<n> a1=<first argument>`, so a run with no arguments records an empty
    `a1=` rather than skipping the file;
  * the acceptance file is not only the checks - the source inserts the header,
    appends one blank line and then the whole report body it just built, which
    is why the reference is 1040 bytes.

  The ten checks are substring tests against `ReportText` plus one control count,
  in the source's order and with the source's names and detail strings:
  `checks=10 fails=0 client=WxH controls=K`, one line per check, a blank line,
  then the report.  Every text file is written with a UTF-8 byte order mark,
  because Delphi's TEncoding.UTF8 writes one and the reference files carry it.

  Switches:
    --selftest        run the ten checks, write <exe>_selftest.txt,
                      <exe>_report.txt and <exe>_ui_tree.txt, exit
    --pages           capture <exe>_page1..5.png, exit
    --shot=<file>     show the window, capture it, exit
    --size=WxH        resize the client area before a shot or a sweep
    --dumpui          write <exe>_ui_tree.txt and exit (port only; the source
                      only dumped the tree inside --selftest)
    --click=a;b;c     click the named controls in order, then capture and exit
    --step=ms         wait between clicks; --hold=ms wait before closing

  Differences from the source, all deliberate:

  * `--click` is the port's own switch: the source exe had no way to drive a
    control, and without it the five pages cannot be proved reachable.
  * `--size` is the port's own switch, used to check the anchored geometry at a
    second window size.
  * `steps.txt` is written through the same append-with-BOM helper the unit uses,
    so the trail of a run stays readable next to the reference's.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_433_WipPace, and every
  file a run reads or writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Types, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _433_StockForm;

{ One capture point for the driver, so a sweep frame and a page frame come from
  the same code path. }
procedure Shot(AForm: TForm; const AFile: string);
begin
  if AForm is TStockForm then
    TStockForm(AForm).SaveShot(AFile)
  else
    CaptureForm(AForm, AFile);
end;

{ The source's Step(): one line per stage, appended as the run reaches it, so a
  crash still leaves the tail of the trail on disk. }
procedure Step(const S: string);
var
  Name: string;
  U: UTF8String;
  Buf: TBytes;
  Stream: TFileStream;
  Fresh: Boolean;
  N: Integer;
begin
  Name := DemoOutFile('steps', '.txt');
  U := UTF8String(S + sLineBreak);
  Fresh := not FileExists(Name);
  try
    { fmCreate truncates: an existing trail must be opened for update, or only
      its last line survives }
    if Fresh then
      Stream := TFileStream.Create(Name, fmCreate)
    else
      Stream := TFileStream.Create(Name, fmOpenReadWrite);
    try
      Stream.Seek(0, soEnd);
      if Fresh then
        begin
          SetLength(Buf, Length(U) + 3);
          Buf[0] := $EF;
          Buf[1] := $BB;
          Buf[2] := $BF;
          N := 3;
        end
      else
        begin
          SetLength(Buf, Length(U));
          N := 0;
        end;
      if Length(U) > 0 then
        Move(U[1], Buf[N], Length(U));
      Stream.WriteBuffer(Buf[0], Length(Buf));
    finally
      Stream.Free;
    end;
  except
    { a trail is never a reason for the demo to fail }
  end;
end;

procedure WriteTextBom(const AText, AFile: string);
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

procedure SaveTextUtf8Bom(const AText, AFile: string);
begin
  WriteTextBom(AText, AFile);
end;

type
  { Drives the controls named on the command line, one per timer tick, and closes
    any modal dialog a click may open - the export and ledger buttons both raise
    a ShowMessage. }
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
      { the state the previous click left behind, before this one changes it }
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
      else if Ctrl <> nil then
        begin
          EvidenceNote('click ' + Name);
          if Ctrl is TStringGrid then
            begin
              if TStringGrid(Ctrl).RowCount > 1 then
                TStringGrid(Ctrl).Row := 1;
              if Assigned(TStringGrid(Ctrl).OnClick) then
                TStringGrid(Ctrl).OnClick(Ctrl);
            end
          else if Ctrl is TPanel then
            begin
              if Assigned(TPanel(Ctrl).OnClick) then
                TPanel(Ctrl).OnClick(Ctrl);
            end
          else if Ctrl is TLabel then
            begin
              if Assigned(TLabel(Ctrl).OnClick) then
                TLabel(Ctrl).OnClick(Ctrl);
            end;
        end
      else
        EvidenceNote('click target not found: ' + Name);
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

function HasText(const AText, APart: string): Boolean;
begin
  { FPC has no TStringHelper.Contains; the source's checks are substring tests,
    so one helper keeps them readable at the call sites }
  Result := Pos(APart, AText) > 0;
end;

procedure AddCheck(const ALines: TStringList; var AOk, AFails: Integer;
  const AName: string; const AGood: Boolean; const ADetail: string);
begin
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

function RunSelfTest(const AForm: TStockForm): Integer;
var
  Selftest, Report, UiTree: string;
  Lines: TStringList;
  Rep: string;
  Fails, Ok: Integer;
begin
  Selftest := DemoFile('selftest', '.txt');
  Report := DemoFile('report', '.txt');
  UiTree := DemoFile('ui_tree', '.txt');

  Application.ProcessMessages;
  Fails := 0;
  Ok := 0;
  Lines := TStringList.Create;
  try
    Step('report');
    Rep := AForm.ReportText;
    Step('reported');

    { the source's ten checks, in the source's order, with the source's names
      and detail strings; the last one counts controls and prints the count }
    AddCheck(Lines, Ok, Fails, 'every item is loaded',
      HasText(Rep, 'items=6'), 'items=6');
    AddCheck(Lines, Ok, Fails, 'the ticket count is kept',
      HasText(Rep, 'tickets=3'), 'tickets=3');
    AddCheck(Lines, Ok, Fails, 'the money pool is exact',
      HasText(Rep, 'money=732160'), '732160');
    AddCheck(Lines, Ok, Fails, 'three rules over five pages',
      HasText(Rep, 'routes=3') and HasText(Rep, 'pages=5'), 'routes/pages');
    AddCheck(Lines, Ok, Fails, 'the detail list holds every item',
      HasText(Rep, 'list_rows=6'), '6 rows');
    { note the second half: a rule that wrote nothing off would still carry the
      'off_R1=qty ' prefix with a zero behind it, so the check has to reject it }
    AddCheck(Lines, Ok, Fails, 'the fifo rule does write stock off',
      HasText(Rep, 'off_R1=qty ') and not HasText(Rep, 'off_R1=qty 0 '),
      'off_R1 > 0');
    AddCheck(Lines, Ok, Fails, 'the big bucket rule is scored',
      HasText(Rep, 'off_R2=qty '), 'off_R2');
    AddCheck(Lines, Ok, Fails, 'a worst batch is identified',
      HasText(Rep, 'worst=P'), 'worst');
    AddCheck(Lines, Ok, Fails, 'the conclusion memo is written',
      HasText(Rep, 'memo_chars=') and (Length(UTF8Decode(AForm.memoConc.Text)) > 50),
      'memo');
    AddCheck(Lines, Ok, Fails, 'the form carries its controls',
      AForm.TotalControls > 25,
      Format('%d controls', [AForm.TotalControls]));

    { the header counts the checks, so it is inserted after them }
    Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
      [Ok + Fails, Fails, AForm.ClientWidth, AForm.ClientHeight,
       AForm.TotalControls]));
    { a blank line, then the report body the load built - the source's own shape }
    Lines.Add('');
    Lines.Add(Rep);
    Step('saving');
    SaveTextUtf8Bom(Lines.Text, Selftest);
    Step('saved');

    SaveTextUtf8Bom(Rep, Report);
    AForm.DumpUi(UiTree);
    EvidenceNote(Format('selftest result fails=%d', [Fails]));

    Result := Fails;
  finally
    Lines.Free;
  end;
end;

var
  ClickList, ShotFile: string;
  Names: TStringList;
  Driver: TClickDriver;

begin
  { written before anything else, exactly where the source writes it }
  WriteTextBom(Format('count=%d a1=%s', [ParamCount, ParamStr(1)]),
    DemoOutFile('args_debug', '.txt'));
  Step('start');
  EvidenceBegin('433 wip pace');
  Application.Initialize;
  Application.Title := '433 wip';
  Step('init');
  Application.CreateForm(TStockForm, StockForm433);
  Step('form');
  EvidenceNote('stage lpr.boot');
  ApplySizeSwitch(StockForm433);

  if HasSwitch('--selftest') then
    begin
      Step('branch');
      RunSelfTest(StockForm433);
      StockForm433.Free;
      Halt(0);
    end;

  if HasSwitch('--dumpui') then
    begin
      StockForm433.Show;
      Application.ProcessMessages;
      Sleep(220);
      Application.ProcessMessages;
      StockForm433.DumpUi(DemoFile('ui_tree', '.txt'));
      StockForm433.Close;
      Halt(0);
    end;

  if HasSwitch('--pages') then
    begin
      StockForm433.Show;
      Application.ProcessMessages;
      Sleep(400);
      StockForm433.SavePages(DemoExeDir);
      StockForm433.Close;
      Halt(0);
    end;

  { --click and --shot must be able to travel together: the plain shot path exits
    as soon as it has its bitmap, so a sweep that also asked for a file would
    silently skip every click.  Read the click list first. }
  ClickList := SwitchValue('--click=');

  ShotFile := SwitchValue('--shot=');
  if (ShotFile <> '') and (ClickList = '') then
    begin
      StockForm433.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      if not StockForm433.SaveShot(ShotFile) then
        Halt(3);
      StockForm433.Close;
      Halt(0);
    end;

  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(StockForm433, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1600));
      if ShotFile <> '' then
        Driver.FScreenPath := ShotFile;
      StockForm433.Show;
      Application.Run;
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
