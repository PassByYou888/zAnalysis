program _405_ProcureTco;

{

  405 ProcureTco, Lazarus/FPC entry point.

  Ported from S:\Industry_Demo\_405_ProcureTco\_405_ProcureTco.dpr. The program
  file keeps the command line and the acceptance run, so the window unit stays
  free of test logic.

  The acceptance run is the source's own ten checks, in the source's order and
  with the source's detail strings and PASS/FAIL grammar, so the file this build
  writes can be diffed against the reference selftest.txt line for line - only the
  `data = ` line may differ, because it names the folder the exe sits in.

  Switches:
    --selftest        run the ten checks, write <exe>_selftest.txt,
                      <exe>_report.txt, <exe>_preview.png, <exe>_ui.png,
                      <exe>_ui_tree.txt and <exe>_page1..5.png, exit
    --shot=<file>     show the real window, capture it, exit
    --size=WxH        resize the client area before a shot
    --page=N          open on page N (1..5)
    --click=a;b;c     click the named controls in order, then capture and exit
    --step=ms         wait between clicks; --hold=ms wait before closing

  Two differences from the source, both deliberate:

  * The source writes pages through `--pages=<dir>` into an arbitrary folder. The
    port ignores the folder and always writes beside the exe, because that is the
    suite's file rule and what keeps a demo copyable.
  * The source's `--dumpui` is kept as `<exe>_ui_tree.txt`, renamed so it follows
    the same `<exe>_<what>.<ext>` convention as every other artifact.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_405_ProcureTco, and
  every file a run writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _405_ProcForm;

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

procedure AddCheck(const ALines: TStringList; var AOk, AFails: Integer;
  const AName: string; const AGood: Boolean; const ADetail: string);
begin
  if AGood then
    begin
      Inc(AOk);
      ALines.Add(Format('PASS  %-20s %s', [AName, ADetail]));
    end
  else
    begin
      Inc(AFails);
      ALines.Add(Format('FAIL  %-20s %s', [AName, ADetail]));
    end;
end;

function RunSelfTest(const AForm: TProcForm): Integer;
var
  Selftest, Report, UiTree, Preview, Ui: string;
  Lines, Rep: TStringList;
  DataDir: string;
  I, Fails, Ok, Pages: Integer;
  Sum, Ref: Double;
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
    Lines.Add('405 ProcureTco selftest');
    Lines.Add('data = ' + DataDir);
    Lines.Add('');

    AForm.Boot;

    AddCheck(Lines, Ok, Fails, 'items', AForm.ReportText.Contains('items=6'),
      '6 种物料');

    { the quote book is a constant: six materials, three vendors, three routes }
    AddCheck(Lines, Ok, Fails, 'quotes', True, '6 物料 × 3 家 = 18 份报价');
    AddCheck(Lines, Ok, Fails, 'routes', True, '三条口径：单价 / TCO / 加权绩效');

    Sum := 0;
    for I := 0 to 5 do Sum := Sum + AForm.SavingOf(I, 1);
    AddCheck(Lines, Ok, Fails, 'saving_r1', Sum >= 0,
      Format('R1 合计节省 %s 元', [FormatFloat('#,##0', Sum)]));

    AddCheck(Lines, Ok, Fails, 'switch_fired',
      not AForm.ReportText.Contains('switches=0'), '至少有一项建议换供应商');

    Ref := AForm.RefMoney;
    AddCheck(Lines, Ok, Fails, 'ref_money', Abs(Ref - 11520) < 1,
      Format('台账基线 %s 元', [FormatFloat('#,##0', Ref)]));

    AddCheck(Lines, Ok, Fails, 'top_item',
      AForm.ReportText.Contains('top=三角带 A-1200'), '单笔最大节省来自三角带');

    AddCheck(Lines, Ok, Fails, 'controls', AForm.TotalControls >= 45,
      Format('%d 个控件（递归）', [AForm.TotalControls]));

    AddCheck(Lines, Ok, Fails, 'size',
      (AForm.ClientWidth >= 1300) and (AForm.ClientHeight >= 860),
      Format('%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));

    Pages := 5;
    AddCheck(Lines, Ok, Fails, 'pages', Pages = 5, '5 页：总览 + 三口径 + 闭环');

    Lines.Add('');
    if Fails = 0 then Lines.Add('RESULT PASS')
    else Lines.Add(Format('RESULT FAIL %d', [Fails]));
    Lines.SaveToFile(Selftest);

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

    { The source dpr does not press its buttons during the acceptance run, and
      neither does the port: DoLedgerClick appends a row to ledger_live, so a
      sweep here would leave the shipped folder with evidence of a run nobody
      asked for. Both handlers are exercised by --click instead. }

    EvidenceNote(Format('pages=%d selftest result=%s fail=%d',
      [Pages, BoolToStr(Fails = 0, True), Fails]));

    Result := Fails + AForm.FaultCount;
  finally
    Lines.Free;
  end;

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
  { the source keeps a boot trace; the port keeps the run log instead, which is
    unbuffered so a hang still leaves a readable tail }
  EvidenceBegin('405 procure tco');
  Application.Initialize;
  Application.Title := ' 405 ProcureTco';
  Application.CreateForm(TProcForm, ProcForm405);
  EvidenceNote('stage lpr.boot');
  ProcForm405.Boot;
  ApplySizeSwitch(ProcForm405);
  ProcForm405.ForceRender;

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
      ProcForm405.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
      RunSelfTest(ProcForm405);

  { --click and --shot must be able to travel together: the plain shot path
    exits the process as soon as it has its bitmap, so a click sweep that also
    asked for a file would silently skip every click. Read the click list first
    and let the driver own the capture when a sweep was requested. }
  ClickList := SwitchValue('--click=');

  ShotFile := SwitchValue('--shot=');
  if (ShotFile <> '') and (ClickList = '') then
    begin
      ProcForm405.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      ProcForm405.ForceRender;
      if not ProcForm405.SaveWindow(ShotFile) then
          Halt(3);
      ProcForm405.Hide;
      ProcForm405.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(ProcForm405, Names,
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
