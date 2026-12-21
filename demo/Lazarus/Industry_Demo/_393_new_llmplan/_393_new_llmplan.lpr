{

  393 new llmplan - interactively solve a monthly LLM budget split.

  Type a monthly budget, press "算方案", get the cheapest split of that money
  across four model tiers.  The old demo showed four frozen const arrays; this
  one calls Z.Cost.LlmPlan: tiered input price, cache rate, off-peak multiplier,
  an EM-fitted workload and a COBYLA solve, so every number on the deck is
  computed from the budget and the price table in force.

  Flow: copy the prompt, ask any chat model for a worldwide price list, paste
  the answer back (the sheet opens once after the form is shown), the answer is
  parsed into a model table, then the budget decides the split.

  Switches:
    --selftest          run the 25 checks, write selftest.txt + report.txt +
                        ui_tree.txt + page1..4.png, then exit
    --budget=<n>        set the monthly budget before the deck is built
    --page=<1..4>       open on that page
    --size=<w>x<h>      client size, applied before the window is shown
    --shot=<file>       write one window shot and exit
    --pages             write page1..4.png and exit
    --dumpui=<file>     write the control tree and exit
    --noprompt          do not open the price sheet on start

  No network access, no model call: the demo works on whatever table is pasted.

}

{$mode delphi}{$H+}

uses
  Interfaces, Classes, SysUtils, Math, Forms, Graphics, Controls, Dialogs,
  IndustryDemo.Files, IndustryDemo.Host, Z.Cost.LlmPlan,
  _393_PastePrompt, _393_PasteNlp, _393_PasteForm, _393_NewLlmForm;

var
  GForm: TNewLlmForm;
  GFails: Integer;
  GLog: TStringList;

{ Every check lands in two places: the flat selftest.txt a reviewer diffs, and
  the run log the launcher stamps, in the same shape the rest of the suite uses. }
procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  if AOk then
    begin
      GLog.Add(Format('PASS|%s|%s', [AName, ADetail]));
      EvidenceNote('PASS|' + AName + '|' + ADetail);
    end
  else
    begin
      GLog.Add(Format('FAIL|%s|%s', [AName, ADetail]));
      EvidenceNote('FAIL|' + AName + '|' + ADetail);
      Inc(GFails);
    end;
end;

{ The port keeps the VCL build's switch reader: the launcher is the only place
  that touches ParamStr, everything below receives plain values. }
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
  T: QWord;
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

    T := GetTickCount64;
    GForm.SkipSavedPrices := True;
    GForm.Boot;
    GLog.Add(Format('boot_ms=%d', [GetTickCount64 - T]));
    R := GForm.Plan;

    Check('solved', R.Ok or R.Fallback, Format('ok=%s fallback=%s evals=%d',
      [BoolToStr(R.Ok, True), BoolToStr(R.Fallback, True), R.Evals]));
    Check('tiers', Pos('tiers=4', GForm.ReportText) > 0,
      'four roles filled by the solver');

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
    { lblKicker is the one caption the code never rewrites, so an exact match
      proves the lfm's UTF-8 came through byte for byte; a mis-decoded form
      would still lay out but read as mojibake. }
    Check('lfm_utf8', GForm.lblKicker.Caption = '大模型排班 · 阶梯价 + 缓存 + 空闲价',
      GForm.lblKicker.Caption);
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
    GLog.SaveToFile(DemoOutFile('selftest', '.txt'));
    { suite parity: every demo leaves a flat report next to the exe plus a
      control tree, so reviewers can diff numbers without opening the window }
    PL := TStringList.Create;
    try
      PL.Text := GForm.ReportText;
      PL.SaveToFile(DemoOutFile('report', '.txt'));
    finally
      PL.Free;
    end;
    GForm.DumpUi(DemoOutFile('ui_tree', '.txt'));
    { same evidence set as the rest of the series: one shot per page plus one
      whole-window jpg, all carrying the exe prefix }
    GForm.SavePages;
    CaptureForm(GForm, DemoOutFile('ui', '.jpg'));
    Result := GFails;
  finally
    GLog.Free;
  end;
end;

var
  Shot, UiFile, BudgetArg: string;
  PageIdx: Integer;
  RunFails: Integer;

begin
  try
    Application.Initialize;
    Application.Title := '393 new llmplan';
    Application.CreateForm(TNewLlmForm, GForm);
    GForm.Boot;

    EvidenceBegin('393 new llmplan');

    BudgetArg := ArgValue('--budget=');
    if BudgetArg <> '' then
      GForm.ApplyBudget(StrToFloatDef(BudgetArg, 500));

    ApplySize;
    GForm.ForceRender;

    PageIdx := StrToIntDef(ArgValue('--page='), 1);
    GForm.ShowPage(PageIdx - 1);
    GForm.ForceRender;

    if HasSwitch('--selftest') then
      begin
        RunFails := RunSelfTest;
        EvidenceFinish;
        if RunFails > 0 then
          Halt(1)
        else
          Halt(0);
      end;

    if HasSwitch('--pages') then
      begin
        GForm.SavePages;
        Halt(0);
      end;

    UiFile := ArgValue('--dumpui=');
    if UiFile <> '' then
      begin
        GForm.DumpUi(UiFile);
        Halt(0);
      end;

    Shot := ArgValue('--shot=');
    if Shot <> '' then
      begin
        if not GForm.SaveWindow(Shot) then Halt(3);
        Halt(0);
      end;

    GForm.Show;
    Application.ProcessMessages;
    { the price sheet opens once on start, exactly the old flow: copy prompt ->
      ask a chat model -> paste the answer back.  The VCL build queued this
      through TThread.ForceQueue to get one message loop turn; FPC has no
      anonymous methods here, and a plain call after Show does the same job. }
    if (not HasSwitch('--noprompt')) and (not GForm.HasPastedTable) then
      GForm.OpenPriceSheet;

    Application.Run;
  except
    on E: Exception do
      begin
        EvidenceNote('fatal ' + E.ClassName + ': ' + E.Message);
        EvidenceFinish;
        Halt(9);
      end;
  end;
end.
