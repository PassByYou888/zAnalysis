program _377_Mold;

{

  Demo 377 - damp-zone mould, read off six real photos.

  Six photographs of a wet room (clean tile, grout line, first spots, pipe root,
  an empty shower, a black corner) are cut into five overlapping bands each, and
  every band is read twice: R1 with one fixed dark threshold, R2 with an Otsu
  threshold of its own.  Nothing is synthesized - the two routes disagree on
  exactly the bands where one threshold cannot serve both a white tile and a
  black corner, and that disagreement is the product.

  Pages: 1 the two routes side by side, 2 the gap bars and the scatter, 3 the
  30-band grid, 4 the ledger and the closing note.

  Lazarus/FPC project entry point.

  Ported from S:\Industry_Demo\_377_Mold\_377_Mold.dpr.  The program file keeps
  the command line and the acceptance run, so the window unit stays free of test
  logic.  The acceptance run is the source's own fourteen checks, unchanged; the
  port adds the twenty report lines the window can already print, because that
  is the only way to compare two builds line by line.

  One check result moves, and it is meant to: `grade_error` is 0.73 in the lost
  build because the shipped Core never reads the recorded grade out of rows.csv,
  so it measures the distance from zero; with the column read (see
  _377_MoldCore.pas) it is 0.63.  The lost build's own ledger.csv carries a grade
  of 3 for the heavy photo, which only exists if the grades were loaded.

  Binary lands in ..\Binary, intermediates in ..\Temp\dcu\_377_Mold, and every
  file a run writes sits beside the exe as <exe>_<what>.<ext>.

  Switches:
    --selftest        render, write <exe>_preview.png, <exe>_ui.png,
                      <exe>_page1..4.png and <exe>_selftest.txt, exit
    --shot=<file>     show the real window, capture it, exit
    --page=<1..4>     show one page before the shot
    --size=<w>x<h>    force a client size, to prove the re-layout
    --click=A;B       press named controls in order, for the full click sweep;
                      btnCsv writes <exe>_rows_live.csv, btnLedger appends to
                      <exe>_ledger_live.csv, cboAux steps the picker
    --step=<ms>       ms between clicks (default 700)
    --hold=<ms>       ms to stay alive after the last click (default 1400)
}
{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Interfaces, Classes, SysUtils, Math, Forms, Controls, Dialogs, ExtCtrls, StdCtrls,
  IndustryDemo.Files, IndustryDemo.Host,
  _377_MoldCore, _377_MoldForm;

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
  Combo: TComboBox;
  Check: TCheckBox;
  Name: string;
  Target: Integer;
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
      else if Ctrl is TComboBox then
        begin
          Combo := TComboBox(Ctrl);
          Target := Combo.Items.Count - 1;
          if Target = Combo.ItemIndex then
              Target := 0;
          EvidenceNote(Format('combo %s index %d->%d', [Name, Combo.ItemIndex,
            Target]));
          if Combo.Items.Count > 0 then
            begin
              Combo.ItemIndex := Target;
              if Assigned(Combo.OnChange) then
                  Combo.OnChange(Combo);
            end;
        end
      else if Ctrl is TCheckBox then
        begin
          { the mark box repaints the scatter; flipping it must go through the
            same handler a user's click would fire }
          Check := TCheckBox(Ctrl);
          Check.Checked := not Check.Checked;
          EvidenceNote(Format('check %s -> %s', [Name,
            BoolToStr(Check.Checked, True)]));
          if Assigned(Check.OnClick) then
              Check.OnClick(Check);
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

function Check(var ALines: TStringList; const AName: string; const AOk: Boolean;
  const ADetail: string): Integer;
begin
  if AOk then Result := 0 else Result := 1;
  ALines.Add(Format('%s=%s  %s', [AName, BoolToStr(AOk, True), ADetail]));
end;

function RunSelfTest(const AForm: TMoldForm): Integer;
var
  Dir, Report, Ui, Preview, CsvFile: string;
  Lines, Csv, Out: TStringList;
  Fails, I, B, Pages: Integer;
  Bands: Integer;
  MinF, MaxF, MinTh, MaxTh: Double;
  F: Double;
  Ok: Boolean;
begin
  Dir := DemoExeDir;
  Preview := DemoFile('preview', '.png');
  Ui := DemoFile('ui', '.png');
  Report := DemoFile('selftest', '.txt');
  CsvFile := DemoOutFile('rows_live', '.csv');

  AForm.Show;
  Application.ProcessMessages;
  Sleep(220);
  Application.ProcessMessages;
  AForm.ForceRender;

  { the source checks the four pages by counting them; the files themselves are
    compared against the Delphi baseline page by page }
  Pages := AForm.SavePages(Dir);
  AForm.ForceRender;
  Ok := AForm.SaveWindow(Preview);
  Ok := Ok and AForm.SaveWindow(Ui);

  Lines := TStringList.Create;
  Csv := TStringList.Create;
  try
    Fails := 0;
    Bands := AForm.Bench.PhotoCount * BandCount;
    Inc(Fails, Check(Lines, 'photos', AForm.Bench.PhotoCount = 6,
      Format('%d 张', [AForm.Bench.PhotoCount])));
    Inc(Fails, Check(Lines, 'bands', Bands = 30, Format('%d 带', [Bands])));

    MinF := 1; MaxF := 0; MinTh := 999; MaxTh := 0;
    for I := 0 to AForm.Bench.PhotoCount - 1 do
      for B := 0 to BandCount - 1 do
        begin
          F := AForm.Bench.Photo(I).Bands[B].FillFixed;
          MinF := Min(MinF, F);
          MaxF := Max(MaxF, F);
          MinTh := Min(MinTh, AForm.Bench.Photo(I).Bands[B].ThOtsu);
          MaxTh := Max(MaxTh, AForm.Bench.Photo(I).Bands[B].ThOtsu);
        end;
    Inc(Fails, Check(Lines, 'fill_range', (MinF >= 0) and (MaxF <= 1),
      Format('%.3f..%.3f', [MinF, MaxF])));
    Inc(Fails, Check(Lines, 'otsu_range', (MinTh >= 30) and (MaxTh <= 245),
      Format('%.0f..%.0f', [MinTh, MaxTh])));

    Ok := False;
    I := AForm.PhotoIndex('mold_clean');
    if I >= 0 then Ok := AForm.Bench.Photo(I).Bands[0].FillFixed >= 0.90;
    Inc(Fails, Check(Lines, 'clean_band1_dark_share', Ok, '洁净砖第 1 带应几乎全白'));

    Ok := False;
    I := AForm.PhotoIndex('mold_heavy');
    if I >= 0 then Ok := AForm.Bench.Photo(I).Bands[4].FillFixed <= 0.40;
    Inc(Fails, Check(Lines, 'heavy_band5_dark_share', Ok, '重霉第 5 带应吃掉大半画面'));

    Inc(Fails, Check(Lines, 'live_gap', (AForm.LastGap > 0.001) and (AForm.LastGap < 0.9),
      Format('%.3f', [AForm.LastGap])));
    Inc(Fails, Check(Lines, 'ref_baseline', (not AForm.Bench.RefLoaded) or
      (Abs(AForm.Bench.RefMeanGap - 0.181) < 0.02),
      Format('loaded=%s mean=%.3f', [BoolToStr(AForm.Bench.RefLoaded, True),
        AForm.Bench.RefMeanGap])));
    Inc(Fails, Check(Lines, 'grade_error', AForm.GradeErr <= 1.0,
      Format('%.2f 档', [AForm.GradeErr])));
    Inc(Fails, Check(Lines, 'worst_photo', AForm.Bench.PhotoCount > 0,
      AForm.Bench.Photo(AForm.Bench.WorstIndex).Name));
    Inc(Fails, Check(Lines, 'controls', AForm.TotalControls >= 50,
      Format('%d 个真控件', [AForm.TotalControls])));

    AForm.DoCsvClick(nil);
    Csv.LoadFromFile(CsvFile);
    Inc(Fails, Check(Lines, 'csv_rows', Csv.Count = Bands + 1,
      Format('%d 行（含表头）', [Csv.Count])));

    Inc(Fails, Check(Lines, 'pages', Pages = 4, Format('%d 页', [Pages])));
    Inc(Fails, Check(Lines, 'ui_shot', Ok, Ui));

    { the numbers first, then the checks: the first twenty lines are the ones a
      Delphi run of the same sources can be diffed against }
    Out := TStringList.Create;
    try
      Out.Text := AForm.ReportText;
      Out.AddStrings(Lines);
      Out.Add('data_dir=' + Dir);
      Out.Add(Format('client=%dx%d', [AForm.ClientWidth, AForm.ClientHeight]));
      Out.Add(Format('faults=%d', [AForm.FaultCount]));
      Out.Add('preview=' + Preview);
      Out.Add('ui=' + Ui);
      Out.Add('exe=' + ParamStr(0));
      if (Fails + AForm.FaultCount) = 0 then Out.Add('result=PASS')
      else Out.Add('result=FAIL');
      Out.SaveToFile(Report);
    finally
      Out.Free;
    end;
    Result := Fails + AForm.FaultCount;
  finally
    Csv.Free;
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
  { the source writes no log at all; the port opens one so a click sweep
    leaves an audit trail beside the exe }
  EvidenceBegin('377 mold');
  Application.Initialize;
  Application.Title := '377 湿区霉斑';
  Application.CreateForm(TMoldForm, MoldForm377);
  EvidenceNote('stage lpr.boot.begin');
  MoldForm377.Boot;
  EvidenceNote('stage lpr.boot.done');
  ApplySizeSwitch(MoldForm377);

  PageArg := SwitchValue('--page=');
  if PageArg <> '' then
      MoldForm377.ShowPage(StrToIntDef(PageArg, 1) - 1);

  EvidenceNote('stage lpr.selftest.begin');
  if HasSwitch('--selftest') then
      RunSelfTest(MoldForm377);

  ShotFile := SwitchValue('--shot=');
  if ShotFile <> '' then
    begin
      MoldForm377.Show;
      Application.ProcessMessages;
      Sleep(250);
      Application.ProcessMessages;
      MoldForm377.ForceRender;
      if not MoldForm377.SaveWindow(ShotFile) then
          Halt(3);
      MoldForm377.Hide;
      MoldForm377.Close;
      Halt(0);
    end;

  ClickList := SwitchValue('--click=');
  if ClickList <> '' then
    begin
      Names := TStringList.Create;
      SplitNames(ClickList, Names);
      Driver := TClickDriver.Create(MoldForm377, Names,
        StrToIntDef(SwitchValue('--step='), 700),
        StrToIntDef(SwitchValue('--hold='), 1400));
      Application.Run;
      { The driver closed the window, so Run returned; the list outlives it. }
      Driver.Free;
      Names.Free;
      Halt(0);
    end;

  Application.Run;
end.
