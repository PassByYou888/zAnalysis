unit _203_Learn_SpamFilter_Logic;

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  LearnDemo.Canvas,
  System.SysUtils, System.Math, System.StrUtils, System.Classes, Z.Core, Z.Learn.Type_LIB,
  Z.MemoryRaster, LearnDemo.Compat, Z.Learn.TextBayes;

const
  SP_CHART_WIDTH = 940;
  SP_CHART_HEIGHT = 680;
  SP_TRAIN_PER_CLASS = 90;
  SP_TEST_PER_CLASS = 30;
  SP_EXAMPLE_COUNT = 5;

type
  TSpamExample = record
    Text: string;
    Actual: Integer;
    Predicted: Integer;
    SpamProb: Double;
  end;

  TSpamModel = record
    NB: TTextBayesModel;
    TrainCount, TestCount: Integer;
    TP, TN, FP, FN: Integer;
    Accuracy, Precision, Recall, F1: Double;
    SpamTokens, HamTokens: TTokenArray;
    SpamWeights, HamWeights: TWeightArray;
    Examples: array[0..SP_EXAMPLE_COUNT - 1] of TSpamExample;
    OK: Boolean;
    Message: string;
  end;

function BuildSpamModel(out Model: TSpamModel): Boolean;
function BuildSpamChart(const Model: TSpamModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildSpamReport(const Model: TSpamModel): string;
function BuildSpamInput(const Model: TSpamModel): string;
{ Builds the labelled mail set, trains the naive Bayes filter and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;
procedure FreeSpamModel(var Model: TSpamModel);

implementation

const
  HAM_TEMPLATES: array[0..9] of string = (
    'project update meeting notes are attached for review',
    'please review the quarterly report before friday',
    'team lunch moved to noon in the main kitchen',
    'invoice for the server renewal is attached to this mail',
    'schedule a call with the client next week',
    'the design review went well and the prototype is ready',
    'can you send the budget spreadsheet for the planning meeting',
    'reminder about the safety training on monday morning',
    'weekly status report is ready in the shared folder',
    'thanks for joining the planning session yesterday');

  SPAM_TEMPLATES: array[0..9] of string = (
    'win a free cash prize now and claim your reward',
    'limited offer click here to claim your bonus today',
    'guaranteed loan approval with no credit check',
    'buy cheap watches online today with free shipping',
    'congratulations you won the lottery claim your cash',
    'urgent account verification required click the link',
    'lowest mortgage rates act now and save money',
    'free trial bonus expires tonight order now',
    'earn money fast from home with this exclusive deal',
    'exclusive deal order now and get a free gift');

  NOISE_WORDS: array[0..9] of string = (
    'team', 'project', 'update', 'account', 'report',
    'offer', 'meeting', 'review', 'now', 'today');

procedure AddDoc(const Docs: TStringList; var Labels: TBayesCountArray;
  const Text: string; const Label_: Integer);
var
  N: Integer;
begin
  N := Docs.Count;
  Docs.Add(Text);
  SetLength(Labels, N + 1);
  Labels[N] := Label_;
end;

procedure BuildCorpus(const TrainDocs, TestDocs: TStringList;
  var TrainLabels, TestLabels: TBayesCountArray);
var
  I, K: Integer;
  Text: string;
begin
  for I := 1 to 120 do
    begin
      K := (I - 1) mod 10;
      Text := SPAM_TEMPLATES[K] + ' ' + NOISE_WORDS[(I - 1) mod 10];
      if I <= SP_TRAIN_PER_CLASS then AddDoc(TrainDocs, TrainLabels, Text, 1)
      else if I <= SP_TRAIN_PER_CLASS + SP_TEST_PER_CLASS then
        AddDoc(TestDocs, TestLabels, Text, 1);
    end;
  for I := 1 to 120 do
    begin
      K := (I - 1) mod 10;
      Text := HAM_TEMPLATES[K] + ' ' + NOISE_WORDS[(I + 3) mod 10];
      if I <= SP_TRAIN_PER_CLASS then AddDoc(TrainDocs, TrainLabels, Text, 0)
      else if I <= SP_TRAIN_PER_CLASS + SP_TEST_PER_CLASS then
        AddDoc(TestDocs, TestLabels, Text, 0);
    end;
end;

function BuildSpamModel(out Model: TSpamModel): Boolean;
var
  TrainDocs, TestDocs: TStringList;
  TrainLabels, TestLabels: TBayesCountArray;
  I, Pred: Integer;
  Prob: Double;
begin
  Model := Default(TSpamModel);
  InitTextBayes(Model.NB);
  TrainDocs := TStringList.Create;
  TestDocs := TStringList.Create;
  try
    BuildCorpus(TrainDocs, TestDocs, TrainLabels, TestLabels);
    Model.TrainCount := TrainDocs.Count;
    Model.TestCount := TestDocs.Count;
    TrainTextBayes(Model.NB, TrainDocs, TrainLabels);

    Model.TP := 0; Model.TN := 0; Model.FP := 0; Model.FN := 0;
    for I := 0 to TestDocs.Count - 1 do
      begin
        Pred := PredictTextBayes(Model.NB, TestDocs[I], Prob);
        if (TestLabels[I] = 1) and (Pred = 1) then Inc(Model.TP)
        else if (TestLabels[I] = 0) and (Pred = 0) then Inc(Model.TN)
        else if (TestLabels[I] = 0) and (Pred = 1) then Inc(Model.FP)
        else Inc(Model.FN);
        if I < SP_EXAMPLE_COUNT then
          begin
            Model.Examples[I].Text := TestDocs[I];
            Model.Examples[I].Actual := TestLabels[I];
            Model.Examples[I].Predicted := Pred;
            Model.Examples[I].SpamProb := Prob;
          end;
      end;

    Model.Accuracy := (Model.TP + Model.TN) / Max(1, Model.TestCount);
    Model.Precision := Model.TP / Max(1, Model.TP + Model.FP);
    Model.Recall := Model.TP / Max(1, Model.TP + Model.FN);
    if (Model.Precision + Model.Recall) > 0 then
      Model.F1 := 2 * Model.Precision * Model.Recall /
        (Model.Precision + Model.Recall)
    else
      Model.F1 := 0;

    TopDiscriminativeTokens(Model.NB, True, 8,
      Model.SpamTokens, Model.SpamWeights);
    TopDiscriminativeTokens(Model.NB, False, 8,
      Model.HamTokens, Model.HamWeights);
    Model.OK := Model.NB.Trained and (Model.NB.Vocab.Count >= 40);
    Result := Model.OK;
  finally
    TrainDocs.Free;
    TestDocs.Free;
  end;
end;

procedure FreeSpamModel(var Model: TSpamModel);
begin
  FreeTextBayes(Model.NB);
end;

function BuildSpamChart(const Model: TSpamModel;
  const Width, Height: Integer): TLearnCanvas;
const
  CX = 54;
  CY = 150;
  CELL = 78;
var
  I, Y1, BarW, MaxBar: Integer;
  X: Double;
  TextY: Double;
  C: TRColor;
  E: TSpamExample;
  S: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Naive Bayes spam filter - count words, not hand-written rules',
    Format('accuracy = %s  |  spam F1 = %s  |  vocabulary = %d tokens',
      [FmtPct(Model.Accuracy, 1), FmtPct(Model.F1, 2), Model.NB.Vocab.Count]),
    'Multinomial counts + Laplace smoothing -> log posterior -> spam or inbox.',
    DemoAccentAmber);

  Result.FillRect(20, 100, 470, 330, DemoPanel);
  Result.DrawText('CONFUSION MATRIX  /  60 held-out emails', 34, 108, 10, DemoText);
  Result.DrawText('spam', 20, 138, 8, DemoMuted);
  Result.DrawText('ham', 20, 238, 8, DemoMuted);
  Result.DrawText('pred spam', 100, 128, 8, DemoMuted);
  Result.DrawText('pred ham', 190, 128, 8, DemoMuted);

  Result.FillRect(CX, CY, CX + CELL, CY + CELL, DemoAccentGreen);
  Result.DrawText(IntToStr(Model.TP), CX + 18, CY + 18, 22, DemoBg);
  Result.DrawText('TP', CX + 20, CY + 50, 9, DemoBg);
  Result.FillRect(CX + CELL, CY, CX + 2 * CELL, CY + CELL, DemoAccentRed);
  Result.DrawText(IntToStr(Model.FN), CX + CELL + 18, CY + 18, 22, DemoBg);
  Result.DrawText('FN', CX + CELL + 20, CY + 50, 9, DemoBg);
  Result.FillRect(CX, CY + CELL, CX + CELL, CY + 2 * CELL, DemoAccentRed);
  Result.DrawText(IntToStr(Model.FP), CX + 18, CY + CELL + 18, 22, DemoBg);
  Result.DrawText('FP', CX + 20, CY + CELL + 50, 9, DemoBg);
  Result.FillRect(CX + CELL, CY + CELL, CX + 2 * CELL, CY + 2 * CELL, DemoAccentGreen);
  Result.DrawText(IntToStr(Model.TN), CX + CELL + 18, CY + CELL + 18, 22, DemoBg);
  Result.DrawText('TN', CX + CELL + 20, CY + CELL + 50, 9, DemoBg);

  Result.DrawText(Format('accuracy %s', [FmtPct(Model.Accuracy, 1)]), 240, 160, 10, DemoAccentGreen);
  Result.DrawText(Format('precision %s', [FmtPct(Model.Precision, 1)]), 240, 180, 9, DemoText);
  Result.DrawText(Format('recall %s', [FmtPct(Model.Recall, 1)]), 240, 200, 9, DemoText);
  Result.DrawText(Format('F1 %s', [FmtPct(Model.F1, 2)]), 240, 220, 9, DemoText);
  Result.DrawText(Format('train %d  test %d', [Model.TrainCount, Model.TestCount]),
    240, 248, 8, DemoMuted);
  Result.DrawText('FP = real mail flagged.', 240, 276, 8, DemoMuted);

  Result.FillRect(490, 100, 920, 330, DemoPanel);
  Result.DrawText('TOP SPAM TOKENS  /  log odds vs ham', 504, 108, 10, DemoText);
  Result.DrawText('longer bar = word pushes the message toward spam', 504, 126, 8, DemoMuted);
  MaxBar := 1;
  for I := 0 to High(Model.SpamWeights) do
    MaxBar := Max(MaxBar, Round(Abs(Model.SpamWeights[I]) * 1000));
  for I := 0 to High(Model.SpamTokens) do
    begin
      Y1 := 150 + I * 21;
      Result.DrawText(Model.SpamTokens[I], 504, Y1, 9, DemoText);
      BarW := Round(180 * Abs(Model.SpamWeights[I]) * 1000 / MaxBar);
      Result.FillRect(620, Y1 + 2, 620 + BarW, Y1 + 11, DemoAccentAmber);
      Result.DrawText(FmtNum(Model.SpamWeights[I], 2), 810, Y1, 8, DemoMuted);
    end;

  Result.FillRect(20, 350, 600, 566, DemoPanel);
  Result.DrawText('HELD-OUT EMAILS  /  probability and decision', 34, 358, 10, DemoText);
  for I := 0 to SP_EXAMPLE_COUNT - 1 do
    begin
      E := Model.Examples[I];
      Y1 := 382 + I * 35;
      S := Copy(E.Text, 1, 70);
      Result.DrawText(S, 34, Y1, 8, DemoText);
      if E.Predicted = 1 then C := DemoAccentRed else C := DemoAccentGreen;
      Result.DrawText(Format('actual %s  pred %s  p=%s',
        [IfThen(E.Actual = 1, 'spam', 'ham'),
         IfThen(E.Predicted = 1, 'spam', 'ham'), FmtPct(E.SpamProb, 1)]),
        34, Y1 + 13, 8, C);
    end;

  DrawInfoPanel(Result, 620, 350, 300, 216,
    'A word-count model with smoothing beats a long blocklist, and it can explain every flag.',
    'Inbox triage, ticket routing, log severity, sentiment.',
    'Tokenize -> counts -> Laplace smoothing -> log posterior -> argmax.',
    'Negation and rare words are invisible. Keep a review queue.', DemoAccentAmber);

  DrawKpiRow(Result, 20, 580, 880, 62,
    ['ACCURACY', 'SPAM F1', 'FALSE POSITIVES', 'VOCAB'],
    [FmtPct(Model.Accuracy, 1), FmtPct(Model.F1, 2), IntToStr(Model.FP),
     IntToStr(Model.NB.Vocab.Count)],
    ['held-out 60', 'precision/recall balance', 'real mail flagged', 'learned tokens'],
    DemoAccentAmber);
  DrawDemoFooter(Result,
    'SpamFilter  |  multinomial NB, Laplace smoothing, deterministic synthetic corpus.');
end;

function BuildSpamReport(const Model: TSpamModel): string;
var
  I: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('SPAM FILTER REPORT');
    Lines.Add('------------------');
    Lines.Add(Format('train=%d test=%d vocab=%d', [Model.TrainCount, Model.TestCount, Model.NB.Vocab.Count]));
    Lines.Add(Format('TP=%d TN=%d FP=%d FN=%d', [Model.TP, Model.TN, Model.FP, Model.FN]));
    Lines.Add(Format('accuracy=%.4f precision=%.4f recall=%.4f f1=%.4f',
      [Model.Accuracy, Model.Precision, Model.Recall, Model.F1]));
    Lines.Add('top spam tokens:');
    for I := 0 to High(Model.SpamTokens) do
      Lines.Add(Format('  %s %.3f', [Model.SpamTokens[I], Model.SpamWeights[I]]));
    Lines.Add('top ham tokens:');
    for I := 0 to High(Model.HamTokens) do
      Lines.Add(Format('  %s %.3f', [Model.HamTokens[I], Model.HamWeights[I]]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildSpamInput(const Model: TSpamModel): string;
begin
  Result := Format('train=%d test=%d labels=spam|ham',
    [Model.TrainCount, Model.TestCount]);
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TSpamModel;
begin
  Result := nil;
  Model := Default(TSpamModel);
  try
    if not BuildSpamModel(Model) then
        Exit;
    Result := BuildSpamChart(Model, Width, Height);
  finally
    FreeSpamModel(Model);
  end;
end;

function RunSelfTest: string;
var
  Model: TSpamModel;
  Lines: TStringList;
  Pass: Boolean;
  I: Integer;
  FoundFree: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  Model := Default(TSpamModel);
  try
    BuildSpamModel(Model);
    Lines.Add('SPAM FILTER SELFTEST');
    Lines.Add('--------------------');
    Lines.Add(Format('train=%d test=%d vocab=%d', [Model.TrainCount, Model.TestCount, Model.NB.Vocab.Count]));
    Lines.Add(Format('tp=%d tn=%d fp=%d fn=%d', [Model.TP, Model.TN, Model.FP, Model.FN]));
    Lines.Add(Format('accuracy=%.4f', [Model.Accuracy]));
    Lines.Add(Format('precision=%.4f', [Model.Precision]));
    Lines.Add(Format('recall=%.4f', [Model.Recall]));
    Lines.Add(Format('f1=%.4f', [Model.F1]));
    Lines.Add(Format('top_spam=%s', [Model.SpamTokens[0]]));

    if Model.TrainCount <> 180 then Pass := False;
    if Model.TestCount <> 60 then Pass := False;
    if Model.NB.Vocab.Count < 40 then Pass := False;
    if Model.Accuracy < 0.90 then Pass := False;
    if Model.Recall < 0.85 then Pass := False;
    if Model.F1 < 0.90 then Pass := False;
    FoundFree := False;
    for I := 0 to High(Model.SpamTokens) do
      if Model.SpamTokens[I] = 'free' then FoundFree := True;
    if not FoundFree then Pass := False;

    Lines.Add(Format('free_in_top_spam=%s', [BoolToStr(FoundFree, True)]));
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    FreeSpamModel(Model);
    Lines.Free;
  end;
end;

end.
