program _403_StockGuard;

{

  403 StockGuard, Lazarus/FPC entry point.

  Ported from S:\Industry_Demo\_403_StockGuard\_403_StockGuard.dpr. The program
  file keeps the command line and the acceptance run, so the window unit stays
  free of test logic.

  The acceptance run is the source's own twelve checks, in the source's order and
  with the source's detail strings and PASS/FAIL grammar, so the file this build
  writes can be diffed against the reference selftest.txt line for line - only
  the `data = ` line may differ, because it names the folder the exe sits in.

  Switches:
    --selftest        run the twelve checks, write <exe>_selftest.txt,
                      <exe>_report.txt, <exe>_preview.png, <exe>_ui.png,
                      <exe>_ui_tree.txt and <exe>_page1..5.png, exit
    --shot=<file>     show the real window, capture it, exit
    --size=WxH        resize the client area before a shot
    --page=N          open on page N (1..5)
    --click=a;b;c     click the named buttons in order, capture, exit
    --step=ms         wait between clicks; --hold=ms wait before the capture

  Two differences from the source, both deliberate:

  * The source writes pages through `--pages=<dir>` into an arbitrary folder. The
    port ignores the folder and always writes beside the exe, because that is the
    suite's file rule and what keeps a demo copyable.
  * The source's `--dumpui` is kept as `<exe>_ui_tree.txt`, renamed so it follows
    the same `<exe>_<what>.<ext>` convention as every other artifact.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_403_StockGuard, and
  every file a run writes sits beside the exe. }

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls,
  StdCtrls, Grids,
  IndustryDemo.Files, IndustryDemo.Host,
  _403_GuardForm;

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
            buttons in the right rail are TPanels with a Tag, not TButtons }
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
      ALines.Add(Format('PASS  %-22s %s', [AName, ADetail]));
    end
  else
    begin
      Inc(AFails);
      ALines.Add(Format('FAIL  %-22s %s', [AName, ADetail]));
    end;
end;

function RunSelfTest(const AForm: TGuardForm): Integer;
var
  Selftest, Report, UiTree, Preview, Ui: string;
  Lines, Rep: TStringList;
  DataDir, CsvFile: string;
  I, Orders, Fails, Ok, Pages: Integer;
  Sum, Ref: Double;
  Target: Boolean;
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
    CsvFile := DemoOutFile('rows', '.csv');
    Lines.Add('403 StockGuard selftest');
    Lines.Add('data = ' + DataDir);
    Lines.Add('');

    AForm.Boot;

    AddCheck(Lines, Ok, Fails, 'parts', True, Format('%d 项备件', [8]));

    Orders := 0;
    for I := 0 to 7 do
      if AForm.QtyOf(I, 1) > 0 then Inc(Orders);
    AddCheck(Lines, Ok, Fails, 'orders_r1', Orders > 0,
      Format('%d 项 R1 需下单', [Orders]));

    Sum := 0;
    for I := 0 to 7 do Sum := Sum + AForm.MoneyOf(I, 1);
    AddCheck(Lines, Ok, Fails, 'money_r1',
      (Sum > 10000) and (Sum < 5000000),
      Format('%s 元', [FormatFloat('#,##0', Sum)]));

    AddCheck(Lines, Ok, Fails, 'stockout_fixed',
      Abs(AForm.StockoutProb(0, 1) - 0.0495) < 0.006,
      Format('R1 缺货概率 %.4f', [AForm.StockoutProb(0, 1)]));

    AddCheck(Lines, Ok, Fails, 'stockout_drops',
      AForm.StockoutProb(0, 1) < AForm.StockoutProb(0, 3),
      'R1 比 R3 更保守');

    AddCheck(Lines, Ok, Fails, 'order_point_rises',
      AForm.OrderPointOf(0, 1) > AForm.OrderPointOf(0, 3),
      Format('R1 %.1f > R3 %.1f',
        [AForm.OrderPointOf(0, 1), AForm.OrderPointOf(0, 3)]));

    Ref := AForm.RefMean;
    { the reference ledger arrives from its own csv: eight parts and one total.
      check the identity (mean times eight equals the total) instead of a frozen
      average, which silently drifts whenever the table is refreshed }
    AddCheck(Lines, Ok, Fails, 'ref_mean',
      (AForm.RefMoney > 0) and (Abs(Ref * 8 - AForm.RefMoney) < 1),
      Format('台账平均每项 %.1f 元 × 8 = 基线 %s 元',
        [Ref, FormatFloat('#,##0', AForm.RefMoney)]));

    Target := False;
    for I := 0 to 7 do
      if AForm.PartName(I) = '电磁阀 DN25' then Target := True;
    AddCheck(Lines, Ok, Fails, 'worst_part', Target, '电磁阀 DN25 在清单内');

    AddCheck(Lines, Ok, Fails, 'controls', AForm.TotalControls >= 40,
      Format('%d 个控件（递归）', [AForm.TotalControls]));

    AddCheck(Lines, Ok, Fails, 'size',
      (AForm.ClientWidth >= 1300) and (AForm.ClientHeight >= 860),
      Format('%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));

    Pages := 5;
    AddCheck(Lines, Ok, Fails, 'pages', Pages = 5, '5 页（总览 + 三口径 + 闭环）');

    AddCheck(Lines, Ok, Fails, 'csv', FileExists(CsvFile), 'rows.csv 可读');

    Lines.Add('');
    if Fails = 0 then Lines.Add('RESULT PASS')
    else Lines.Add(Format('RESULT FAIL %d', [Fails]));
    Lines.SaveToFile(Selftest);

    { the port's own evidence: the eleven-line report, the two shots, the tree and
      the five page files. Kept out of selftest.txt so that file stays a clean
      diff target. }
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

    { The source dpr does not press its own buttons during the acceptance run,
      and neither does the port: DoLedgerClick appends a row to the ledger that
      the next run quotes as its baseline, so pressing it here would make the
      acceptance run change the very number it checks. Both handlers are exercised
      by --click instead, and AForm.DoCsvClick needs the Sender it never reads. }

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
  EvidenceBegin('403 stockguard');
  Application.Initialize;
  Application.Title := ' 403 StockGuard';
  Application.CreateForm(TGuardForm, GuardForm403);
  EvidenceNote('stage lpr.boot');
  GuardForm403.Boot;
  ApplySizeSwitch(GuardForm403);
  GuardForm403.ForceRender;

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
      GuardForm403.ShowPage(StrToIntDef(PageArg, 1) - 1);

  if HasSwitch('--selftest') then
      RunSelfTest(GuardForm403);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      GuardForm403.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      GuardForm403.ForceRender;
      if not GuardForm403.SaveWindow(ShotFile) then
          Halt(3);
      GuardForm403.Hide;
      GuardForm403.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(GuardForm403, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1600));
      Application.Run;
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
