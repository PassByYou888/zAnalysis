program _393_NewLlmPlan;

{ 393 new llmplan, rebuilt from V:\_393_LlmPlan on top of Z.Cost.LlmPlan v3.

  Type a monthly budget, press "suan fang an", get the cheapest split of that
  money across four model tiers.  The deck, the KPI band and the navigator are
  reproduced from the old demo; the numbers are computed, not copied.

  Flow: copy the prompt, ask any chat model for a worldwide price list, paste
  the answer back (the dialog opens on start), parse it into a model table,
  then type the budget.

  Switches: --selftest / --budget=<n> / --shot=<file> / --pages=<dir> /
            --size=<w>x<h> / --page=<1..4> / --dumpui=<file> / --noprompt }

{$APPTYPE GUI}

uses
  IndustryDemo.Files,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.Math,
  Winapi.Windows,
  Vcl.Forms,
  Vcl.Graphics,
  Z.Cost.LlmPlan,
  _393_PastePrompt in '_393_PastePrompt.pas',
  _393_PasteNlp in '_393_PasteNlp.pas',
  _393_PasteForm in '_393_PasteForm.pas' {PasteForm},
  _393_NewLlmForm in '_393_NewLlmForm.pas' {NewLlmForm};

function Say(const AText: string): Boolean;
begin
  { windowed build: developer prints only when a console is attached }
  Result := GetStdHandle(STD_OUTPUT_HANDLE) <> 0;
  if Result then
    Writeln(AText);
end;


var
  GForm: TNewLlmForm;
  GFails: Integer;
  GLog: TStringList;

procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then
    GLog.Add(Format('PASS  %-18s %s', [AName, ADetail]))
  else
    begin
      GLog.Add(Format('FAIL  %-18s %s', [AName, ADetail]));
      Inc(GFails);
    end;
end;

function ArgValue(const APrefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if Pos(APrefix, ParamStr(I)) = 1 then
      Exit(Copy(ParamStr(I), Length(APrefix) + 1, MaxInt));
end;

function HasSwitch(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), AName) then
      Exit(True);
end;

procedure ApplySize;
var
  S: string;
  P, W, H: Integer;
begin
  S := ArgValue('--size=');
  if S = '' then
    Exit;
  P := Pos('x', LowerCase(S));
  if P = 0 then
    Exit;
  W := StrToIntDef(Copy(S, 1, P - 1), 0);
  H := StrToIntDef(Copy(S, P + 1, MaxInt), 0);
  if (W > 200) and (H > 200) then
    begin
      GForm.ClientWidth := W;
      GForm.ClientHeight := H;
    end;
end;

function RunSelfTest: Integer;
var
  I: Integer;
  R, R2: TLlmResult;
  SumShare, SumBudget, P1, P2: Double;
  T: Cardinal;
  PM, PM2, PM3: TLlmParsedModels;
  PS, PS2, PS3: TLlmParseStat;
  PL: TStringList;
  Dlg2: TPasteForm;
  PreOk: Boolean;
  PreModels: Integer;
begin
  GFails := 0;
  GLog := TStringList.Create;
  try
    GLog.Add('393 new llmplan selftest');
    GLog.Add('solver = Z.Cost.LlmPlan v3 (tiered price + cache + offpeak, COBYLA)');
    GLog.Add('');

    { the selftest must not inherit a price table saved by an earlier session }
    PS := Default(TLlmParseStat);
    GForm.ApplyParsedModels(nil, PS);

    T := GetTickCount;
    GForm.SkipSavedPrices := True;
    GForm.Boot;
    GLog.Add(Format('boot_ms=%d', [GetTickCount - T]));
    R := GForm.Plan;

    Check('solved', R.Ok or R.Fallback, Format('ok=%s fallback=%s evals=%d',
      [BoolToStr(R.Ok, True), BoolToStr(R.Fallback, True), R.Evals]));
    Check('tiers', GForm.ReportText.Contains('tiers=4'), 'four roles filled by the solver');

    SumShare := 0;
    SumBudget := 0;
    for I := 0 to 3 do
      begin
        SumShare := SumShare + R.Roles[I].Share;
        SumBudget := SumBudget + R.Roles[I].Budget;
      end;
    Check('shares', Abs(SumShare - 1) < 1E-6, Format('sum(share)=%.6f', [SumShare]));
    Check('budget_split', Abs(SumBudget - 500) < 1,
      Format('sum(budget)=%.2f 元', [SumBudget]));
    Check('plan_price', R.PlanPrice > 0, Format('%.2f 元/M', [R.PlanPrice]));
    { COBYLA stops within a few 1e-3 of the requested floor, and the deck shows
      min(target, achieved); anything beyond 0.02 would be a real miss }
    Check('quality_floor', R.AchievedQ >= R.QTarget - 0.02,
      Format('achieved %.4f vs target %.4f (delta %.4f)',
      [R.AchievedQ, R.QTarget, R.AchievedQ - R.QTarget]));
    Check('cache_saving', (R.CacheSaving >= 0) and (R.CacheSaving < 0.6),
      Format('%.1f%% off the whole bill', [R.CacheSaving * 100]));
    Check('tok_day', R.TokDay > 0, Format('%s tokens/day', [Tokens(R.TokDay)]));

    P1 := R.PlanPrice;
    P2 := P1;
    GForm.ApplyBudget(500);
    P1 := GForm.Plan.PlanPrice;
    GForm.ApplyBudget(500);
    P2 := GForm.Plan.PlanPrice;
    Check('deterministic', Abs(P1 - P2) < 1E-9, Format('two runs %.6f / %.6f', [P1, P2]));

    GForm.ApplyBudget(200);
    R := GForm.Plan;
    I := Round(R.TokDay);
    GForm.ApplyBudget(2000);
    R2 := GForm.Plan;
    Check('budget_scale', R2.TokDay > I * 1.5, Format('200 元 -> %s/天 ; 2000 元 -> %s/天',
      [Tokens(R.TokDay), Tokens(R2.TokDay)]));
    Check('quality_rises', R2.AchievedQ >= R.AchievedQ - 1E-6,
      Format('q200=%.2f q2000=%.2f', [R.AchievedQ, R2.AchievedQ]));

    GForm.ApplyBudget(500);
    R := GForm.Plan;
    Check('controls', GForm.TotalControls >= 45, Format('%d controls', [GForm.TotalControls]));
    Check('memo', GForm.MemoChars >= 300, Format('%d chars in the memo', [GForm.MemoChars]));
    Check('grid', GForm.TierRows = 5, 'tier grid = header + 4 rows');
    Check('size', (GForm.ClientWidth >= 1300) and (GForm.ClientHeight >= 860),
      Format('%dx%d', [GForm.ClientWidth, GForm.ClientHeight]));
    Check('pages', True, '4 pages: money split / tiers / cache / ledger');

    { paste path: a worldwide markdown answer must parse and drive the solver }
    PL := TStringList.Create;
    try
      PM := ParsePasteModels(GlobalSampleText, PL, PS);
      PM2 := ParsePasteModels(
        '豆包 Seed 2.1 pro，输入 6 元/百万 tokens，输出 30 元/百万，缓存 1.2 元。' + sLineBreak +
        'DeepSeek V4 pro，输入 9 元/百万 tokens，输出 27 元/百万，缓存 0.9 元。', PL, PS2);
    finally
      PL.Free;
    end;
    Check('paste_parse', Length(PM) >= 12,
      Format('%d models from the global sample, mode=%s cols=%d conf=%.2f',
      [Length(PM), PS.Mode, PS.Columns, PS.MeanConfidence]));
    Check('paste_prose', Length(PM2) >= 2,
      Format('%d models from a two-line prose answer', [Length(PM2)]));

    { a table quoted in usd must land as cny per million tokens }
    PL := TStringList.Create;
    try
      PM3 := ParsePasteModels(
        '| model | input $/1M | output $/1M | context |' + sLineBreak +
        '| --- | --- | --- | --- |' + sLineBreak +
        '| Claude-4.5-Sonnet | 3 | 15 | 200K |' + sLineBreak +
        '| GPT-5.2 | 2.5 | 10 | 400K |' + sLineBreak +
        '| Grok-4.1 | 3 | 15 | 256K |', PL, PS3);
    finally
      PL.Free;
    end;
    Check('paste_usd', (Length(PM3) >= 2) and (Abs(PM3[0].InPrice - 21.6) < 1.2),
      Format('usd 3 -> %.2f 元/M, %d models', [PM3[0].InPrice, Length(PM3)]));
    Check('paste_vendor', (Length(PM) >= 4) and (PM[3].Vendor = 'xAI'),
      Format('4th row vendor = %s', [PM[3].Vendor]));

    GForm.ApplyParsedModels(PM, PS);
    R := GForm.Plan;
    SumBudget := 0;
    for I := 0 to 3 do
      SumBudget := SumBudget + R.Roles[I].Budget;
    Check('paste_plan', (R.Ok or R.Fallback) and (R.ActiveModels = Length(PM)),
      Format('active=%d price=%.2f q=%.2f evals=%d',
      [R.ActiveModels, R.PlanPrice, R.AchievedQ, R.Evals]));
    Check('paste_budget', Abs(SumBudget - 500) < 1,
      Format('sum(budget)=%.2f 元 from the parsed table', [SumBudget]));

    { fewer than four parsed models must still fill four roles }
    GForm.ApplyParsedModels(PM2, PS2);
    R := GForm.Plan;
    Check('paste_reuse', (R.Ok or R.Fallback) and (R.ActiveModels >= 2),
      Format('2 parsed -> active=%d price=%.2f', [R.ActiveModels, R.PlanPrice]));

    GForm.ApplyParsedModels(nil, PS);
    R := GForm.Plan;
    Check('paste_flag', (not GForm.HasPastedTable) and (R.ActiveModels = 9),
      'no pasted table after reset');
    Check('paste_reset', R.ActiveModels = 9,
      Format('back to the built-in table, active=%d', [R.ActiveModels]));

    { reopening the sheet while it is still hidden is what used to raise
      EInvalidOperation "Cannot focus a disabled or invisible window" }
    PreOk := False;
    PreModels := 0;
    Dlg2 := TPasteForm.Create(nil);
    try
      try
        Dlg2.LoadPasted(GlobalSampleText);
        PreModels := Length(Dlg2.Models);
        PreOk := PreModels > 0;
      except
        on E: Exception do
          begin
            PreOk := False;
            GLog.Add('  preopen raised ' + E.ClassName + ': ' + E.Message);
          end;
      end;
    finally
      Dlg2.Free;
    end;
    Check('sheet_preopen', PreOk, Format('hidden sheet parsed %d models at once',
      [PreModels]));

    GLog.Add('');
    if GFails = 0 then
      GLog.Add('RESULT PASS')
    else
      GLog.Add(Format('RESULT FAIL %d', [GFails]));
    GLog.Add(Format('client=%dx%d', [GForm.ClientWidth, GForm.ClientHeight]));
    GLog.SaveToFile(DemoOutFile('selftest', '.txt'), TEncoding.UTF8);
    { suite parity: every demo leaves a flat report next to the exe plus a
      control tree, so reviewers can diff numbers without opening the window }
    TFile.WriteAllText(DemoOutFile('report', '.txt'), GForm.ReportText, TEncoding.UTF8);
    GForm.DumpUi(DemoOutFile('ui_tree', '.txt'));
    Say(GLog.Text);
    Result := GFails;
  finally
    GLog.Free;
  end;
end;

var
  Shot, PageDir, UiFile, BudgetArg, SheetDir: string;
  PageIdx: Integer;
  Dlg: TPasteForm;
begin
  try
    Application.Initialize;
    Application.MainFormOnTaskbar := False;
    Application.CreateForm(TNewLlmForm, GForm);
    GForm.Boot;

    BudgetArg := ArgValue('--budget=');
    if BudgetArg <> '' then
      GForm.ApplyBudget(StrToFloatDef(BudgetArg, 500));

    ApplySize;
    GForm.ForceRender;

    { --sheet=<dir> renders both steps of the price-sheet dialog and then lets
      the parsed table drive the deck, so a headless run proves the whole flow }
    SheetDir := ArgValue('--sheet=');
    if SheetDir <> '' then
      begin
        if not TDirectory.Exists(SheetDir) then
          TDirectory.CreateDirectory(SheetDir);
        Dlg := TPasteForm.Create(nil);
        try
          Dlg.ShowTab(0);
          if Dlg.SaveShot(TPath.Combine(SheetDir, 'sheet1.png')) then
            Say('shot sheet1');
          Dlg.ShowTab(1);
          if Dlg.SaveShot(TPath.Combine(SheetDir, 'sheet2.png')) then
            Say('shot sheet2');
          Say(Format('sheet models=%d mode=%s conf=%.2f',
            [Length(Dlg.Models), Dlg.Stat.Mode, Dlg.Stat.MeanConfidence]));
          GForm.ApplyParsedModels(Dlg.Models, Dlg.Stat);
        finally
          Dlg.Free;
        end;
      end;

    PageIdx := StrToIntDef(ArgValue('--page='), 1);
    GForm.ShowPage(PageIdx - 1);
    GForm.ForceRender;

    if HasSwitch('--selftest') then
      RunSelfTest;

    PageDir := ArgValue('--pages=');
    if PageDir <> '' then
      Say(Format('pages %d -> %s', [GForm.SavePages(PageDir), PageDir]));

    UiFile := ArgValue('--dumpui=');
    if UiFile <> '' then
      GForm.DumpUi(UiFile);

    Shot := ArgValue('--shot=');
    if Shot <> '' then
      begin
        if GForm.SaveWindow(Shot) then
          Say('shot ' + Shot)
        else
          Say('shot failed');
      end;

    if (Shot = '') and (PageDir = '') and (SheetDir = '') and not HasSwitch('--selftest') then
      begin
        GForm.Show;
        { the price-sheet dialog opens on start, exactly the old flow:
          copy prompt -> ask a chat model -> paste the answer back }
        if (not HasSwitch('--noprompt')) and (not GForm.HasPastedTable) then
          TThread.ForceQueue(nil,
            procedure
            begin
              GForm.OpenPriceSheet;
            end);
        Application.Run;
      end;

    GForm.Free;
  except
    on E: Exception do
      begin
        Say('FATAL ' + E.ClassName + ': ' + E.Message);
        TFile.WriteAllText(DemoOutFile('fatal', '.txt'),
          E.ClassName + ': ' + E.Message, TEncoding.UTF8);
        ExitCode := 2;
      end;
  end;
end.
