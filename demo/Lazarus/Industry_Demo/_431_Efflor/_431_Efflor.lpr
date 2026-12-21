program _431_Efflor;

{

  431 Efflor, Lazarus/FPC entry point.

  Six photographs of real masonry walls, each sliced into five horizontal bands,
  thirty bands graded into four tiers, three routes over the same bands and a
  ledger that prices every band. The source program file is short: it creates the
  window, runs ten acceptance checks and (on a separate switch) captures the five
  pages. That shape is kept, including the part that is easy to get wrong - the
  acceptance file is not just the checks: the source appends a blank line and
  then the report body it built during load, which is why the reference is 529
  bytes rather than 400.

  The ten checks are substring tests against `ReportText` plus one control count,
  in the source's order, with the source's names and detail strings, and the
  file is meant to be **byte identical** to the reference `selftest.txt`:
  `checks=10 fails=0 client=WxH controls=K`, one line per check, a blank line,
  then `budget=… / mean_gap=… / ms_total=…`. The reference carries a UTF-8 BOM,
  so every text file here is written with one.

  Switches:
    --selftest        run the ten checks, write <exe>_selftest.txt,
                      <exe>_report.txt and <exe>_ui_tree.txt, exit
    --pages           capture <exe>_page1..5.png, exit
    --shot=<file>     show the window, blit it, exit
    --size=WxH        resize the client area before a shot or a sweep
    --dumpui          write <exe>_ui_tree.txt and exit (port only; the source
                      only dumped the tree inside --selftest)
    --click=a;b;c     click the named controls in order, then capture and exit
    --step=ms         wait between clicks; --hold=ms wait before closing

  Differences from the source, all deliberate:

  * `--click` is the port's own switch: the source exe had no way to drive a
    control, and without it the five pages cannot be proved reachable.
  * `--size` is the port's own switch, used to check the anchored geometry at a
    second window height.
  * The photographs the run reads are the six site pictures renamed with this
    exe's prefix (`<exe>_photos_*.jpg`), because the scan takes a prefix and the
    flat Binary folder holds every demo's pictures side by side.
  * The source set the window `HWND_TOPMOST` for its page loop, which leaves a
    demo window over every other application; the port raises it normally.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_431_Efflor, and every
  file a run reads or writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Types, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _431_EfflorForm;

{ One capture point for the driver: the form's own desktop blit, so a sweep
  frame and a page frame come from the same code path. }
procedure Shot(AForm: TForm; const AFile: string);
begin
  if AForm is TEfflorForm then
    TEfflorForm(AForm).SaveShot(AFile)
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
      else
        begin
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
              else if Ctrl is TStringGrid then
                begin
                  { the sweep's row pick: a real click selects row 1 }
                  if TStringGrid(Ctrl).RowCount > 1 then
                    TStringGrid(Ctrl).Row := 1;
                  if Assigned(TStringGrid(Ctrl).OnClick) then
                    TStringGrid(Ctrl).OnClick(Ctrl);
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

{ Delphi's TEncoding.UTF8 writes a byte order mark; LCL's SaveToFile does not.
  The acceptance file is a byte diff target, so the BOM is written by hand. }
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

function RunSelfTest(const AForm: TEfflorForm): Integer;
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
    Rep := AForm.ReportText;

    { the source's ten checks, in the source's order, with the source's names
      and detail strings; nine are substring tests, the tenth counts controls }
    AddCheck(Lines, Ok, Fails, 'six photos are read',
      HasText(Rep, 'photos=6'), '6 photos');
    AddCheck(Lines, Ok, Fails, 'thirty bands are built',
      HasText(Rep, 'rows=30'), '30 bands');
    AddCheck(Lines, Ok, Fails, 'three routes are scored',
      HasText(Rep, 'routes=3'), '3 routes');
    AddCheck(Lines, Ok, Fails, 'every route carries a score',
      HasText(Rep, 'route_R1=score'), 'score present');
    AddCheck(Lines, Ok, Fails, 'the grade gap matches the run',
      HasText(Rep, 'gradeMAE '), 'gap present');
    { the source tests the new budget but still prints the old detail string
      '119453'; the reference file carries that stale literal, so the port does
      too - the check passes, the text matches byte for byte }
    AddCheck(Lines, Ok, Fails, 'the budget pool survives',
      HasText(Rep, 'budget=282806'), '119453');
    AddCheck(Lines, Ok, Fails, 'the detail list holds rows',
      HasText(Rep, 'list_rows=4'), '4 rows');
    AddCheck(Lines, Ok, Fails, 'the deck carries five pages',
      HasText(Rep, 'pages=5'), '5 pages');
    AddCheck(Lines, Ok, Fails, 'the conclusion memo is written',
      HasText(Rep, 'memo_chars='), 'memo present');
    AddCheck(Lines, Ok, Fails, 'the form carries its controls',
      AForm.TotalControls > 15, 'controls live');

    { the header counts the checks, so it is inserted after them }
    Lines.Insert(0, Format('checks=%d fails=%d client=%dx%d controls=%d',
      [Ok + Fails, Fails, AForm.ClientWidth, AForm.ClientHeight,
       AForm.TotalControls]));
    { a blank line, then the report body the load built - the source's own shape }
    Lines.Add('');
    Lines.Add(AForm.Report.Text);
    SaveTextUtf8Bom(Lines.Text, Selftest);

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
  EvidenceBegin('431 efflorescence');
  Application.Initialize;
  Application.Title := '431 Efflor';
  Application.CreateForm(TEfflorForm, EfflorForm431);
  EvidenceNote('stage lpr.boot');
  ApplySizeSwitch(EfflorForm431);

  if HasSwitch('--selftest') then
    begin
      RunSelfTest(EfflorForm431);
      EfflorForm431.Free;
      Halt(0);
    end;

  if HasSwitch('--dumpui') then
    begin
      EfflorForm431.Show;
      Application.ProcessMessages;
      Sleep(220);
      Application.ProcessMessages;
      EfflorForm431.DumpUi(DemoFile('ui_tree', '.txt'));
      EfflorForm431.Close;
      Halt(0);
    end;

  if HasSwitch('--pages') then
    begin
      EfflorForm431.Show;
      Application.ProcessMessages;
      Sleep(400);
      EfflorForm431.SavePages(DemoExeDir);
      EfflorForm431.Close;
      Halt(0);
    end;

  { --click and --shot must be able to travel together: the plain shot path
    exits as soon as it has its bitmap, so a sweep that also asked for a file
    would silently skip every click. Read the click list first. }
  ClickList := SwitchValue('--click=');

  ShotFile := SwitchValue('--shot=');
  if (ShotFile <> '') and (ClickList = '') then
    begin
      EfflorForm431.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      if not EfflorForm431.SaveShot(ShotFile) then
        Halt(3);
      EfflorForm431.Close;
      Halt(0);
    end;

  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(EfflorForm431, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1600));
      if ShotFile <> '' then
        Driver.FScreenPath := ShotFile;
      EfflorForm431.Show;
      Application.Run;
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.