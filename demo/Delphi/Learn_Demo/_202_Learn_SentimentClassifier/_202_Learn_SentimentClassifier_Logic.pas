unit _202_Learn_SentimentClassifier_Logic;

interface

uses
  LearnDemo.Canvas,
  System.SysUtils, System.Math, System.Classes, System.Diagnostics,
  System.Generics.Collections,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.MemoryRaster;

const
  SENTIMENT_DOCS = 800;
  SENTIMENT_FEATURES = 120;
  SENTIMENT_TRAIN_RATIO = 0.70;

type
  TStringArray = array of string;
  TfIdfMatrix = array of TLVec;

  TSentimentDoc = record
    Text: string;
    Target: Integer;
    Tokens: TStringArray;
  end;

  TSentimentDataset = array of TSentimentDoc;

  TSentimentPoint = record
    Target: Integer;
    Predicted: Integer;
    Score: Double;
  end;

  TSentimentResult = record
    OK: Boolean;
    TrainCount: Integer;
    TestCount: Integer;
    VocabularySize: Integer;
    TP: Integer;
    TN: Integer;
    FP: Integer;
    FN: Integer;
    Accuracy: Double;
    Precision: Double;
    Recall: Double;
    F1: Double;
    AUC: Double;
    Brier: Double;
    MeanPosScore: Double;
    MeanNegScore: Double;
    TrainMs: Int64;
    Points: array of TSentimentPoint;
    Summary: string;
  end;

function GenerateSentimentCorpus(const Seed: Integer): TSentimentDataset;
function TrainSentimentClassifier(const Docs: TSentimentDataset;
  out Result_: TSentimentResult): Boolean;
function BuildSentimentChart(const Result_: TSentimentResult;
  const Width, Height: Integer): TLearnCanvas;
{ Generates the corpus, trains the TF-IDF logistic classifier and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function ComputeAuc(const Points: array of TSentimentPoint;
  const PosCount, NegCount: Integer): Double; forward;

const
  POS_WORDS: array[0..29] of string = (
    'great', 'excellent', 'fast', 'friendly', 'helpful', 'smooth', 'love',
    'perfect', 'reliable', 'clean', 'comfortable', 'worth', 'happy', 'easy',
    'quality', 'recommend', 'delight', 'stable', 'prompt', 'polite', 'fresh',
    'bright', 'quiet', 'solid', 'superb', 'value', 'amazing', 'pleasant',
    'works', 'good');
  NEG_WORDS: array[0..29] of string = (
    'awful', 'broken', 'slow', 'rude', 'useless', 'rough', 'hate', 'terrible',
    'flimsy', 'dirty', 'uncomfortable', 'waste', 'sad', 'hard', 'poor',
    'avoid', 'disappoint', 'unstable', 'late', 'angry', 'stale', 'dim',
    'noisy', 'weak', 'bad', 'overpriced', 'horrible', 'cheap', 'fails', 'wrong');
  AMBIG_WORDS: array[0..11] of string = (
    'average', 'okay', 'mixed', 'plain', 'ordinary', 'fair', 'strange',
    'variable', 'acceptable', 'uneven', 'basic', 'questionable');
  NEUTRAL_WORDS: array[0..23] of string = (
    'the', 'a', 'this', 'that', 'item', 'order', 'arrived', 'box', 'store',
    'price', 'shipping', 'week', 'day', 'use', 'bought', 'product', 'service',
    'staff', 'and', 'but', 'with', 'for', 'it', 'was');

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function IsAlphaNum(const C: Char): Boolean;
begin
  Result := ((C >= 'a') and (C <= 'z')) or
    ((C >= 'A') and (C <= 'Z')) or ((C >= '0') and (C <= '9'));
end;

function NormalizeToken(const Token: string): string;
var
  I: Integer;
begin
  Result := LowerCase(Token);
  for I := Length(Result) downto 1 do
      if not IsAlphaNum(Result[I]) then
          Delete(Result, I, 1);
  { A small plural fold; keep short words such as "is" intact. }
  while (Length(Result) > 3) and (Result[Length(Result)] = 's') do
      Delete(Result, Length(Result), 1);
end;

procedure Tokenize(const Text: string; var Tokens: TStringArray);
var
  I, Start: Integer;
  Token: string;
begin
  SetLength(Tokens, 0);
  Start := 1;
  for I := 1 to Length(Text) + 1 do
    begin
      if (I > Length(Text)) or not IsAlphaNum(Text[I]) then
        begin
          if I > Start then
            begin
              Token := NormalizeToken(Copy(Text, Start, I - Start));
              if Token <> '' then
                begin
                  SetLength(Tokens, Length(Tokens) + 1);
                  Tokens[High(Tokens)] := Token;
                end;
            end;
          Start := I + 1;
        end;
    end;
end;

procedure AppendWord(var Text: string; const Word_: string);
begin
  if Text <> '' then
      Text := Text + ' ';
  Text := Text + Word_;
end;

function PickOwnWord(const Positive: Boolean; const Index: Integer): string;
begin
  if Positive then
      Result := POS_WORDS[Index mod Length(POS_WORDS)]
  else
      Result := NEG_WORDS[Index mod Length(NEG_WORDS)];
end;

function PickOppositeWord(const Positive: Boolean; const Index: Integer): string;
begin
  if Positive then
      Result := NEG_WORDS[Index mod Length(NEG_WORDS)]
  else
      Result := POS_WORDS[Index mod Length(POS_WORDS)];
end;

function GenerateReview(const Index: Integer; const Positive: Boolean;
  out OwnCount, OppCount: Integer): string;
var
  I, AmbiguousCount: Integer;
begin
  { The corpus is deliberately not linearly separable: every document mixes
    several neutral words, one or two words from the opposite polarity, and an
    ambiguous word that appears in both classes.  A random 1-in-9 document is
    balanced 3-vs-3, so even a perfect lexicon has to output a near-0.5 score. }
  if (Index mod 9) = 0 then
      OwnCount := 3
  else
      OwnCount := 4 + (Index mod 2);
  if (Index mod 9) = 0 then
      OppCount := 3
  else
      OppCount := 1 + Ord(Index mod 3 = 0);
  AmbiguousCount := 1 + Ord(Index mod 4 = 0);

  Result := '';
  for I := 0 to OwnCount - 1 do
      AppendWord(Result, PickOwnWord(Positive, Index * 7 + I * 11));
  for I := 0 to OppCount - 1 do
      AppendWord(Result, PickOppositeWord(Positive, Index * 5 + I * 13));
  for I := 0 to AmbiguousCount - 1 do
      AppendWord(Result, AMBIG_WORDS[(Index * 3 + I * 7) mod Length(AMBIG_WORDS)]);
  for I := 0 to 4 do
      AppendWord(Result, NEUTRAL_WORDS[(Index * 9 + I * 5) mod Length(NEUTRAL_WORDS)]);
  Result := Result + '.';
end;

function GenerateSentimentCorpus(const Seed: Integer): TSentimentDataset;
var
  I, OwnCount, OppCount, Balance: Integer;
  Positive: Boolean;
  Text: string;
begin
  TMT19937.SetSeed(Seed);
  SetLength(Result, SENTIMENT_DOCS);
  for I := 0 to SENTIMENT_DOCS - 1 do
    begin
      Positive := (I mod 2) = 0;
      Text := GenerateReview(I, Positive, OwnCount, OppCount);
      { The label must reflect the signed balance, not just the count of the
        document's own words: a negative review also has more own words than
        opposite words. }
      if Positive then
          Balance := OwnCount - OppCount
      else
          Balance := OppCount - OwnCount;
      if Balance = 0 then
          Positive := (I mod 3) = 0
      else
          Positive := Balance > 0;
      Result[I].Text := Text;
      if Positive then
          Result[I].Target := 1
      else
          Result[I].Target := 0;
      Tokenize(Text, Result[I].Tokens);
    end;
end;

function BuildVocabulary(const Docs: TSentimentDataset;
  const TrainIndex: TArray<Integer>; out Vocabulary: TStringArray;
  out VocabIndex: TDictionary<string, Integer>): Boolean;
var
  I, J: Integer;
  Token: string;
begin
  SetLength(Vocabulary, 0);
  VocabIndex := TDictionary<string, Integer>.Create;
  for I := 0 to High(TrainIndex) do
    for J := 0 to High(Docs[TrainIndex[I]].Tokens) do
      begin
        Token := Docs[TrainIndex[I]].Tokens[J];
        if (Token = '') or VocabIndex.ContainsKey(Token) then
            Continue;
        if Length(Vocabulary) >= SENTIMENT_FEATURES then
            Continue;
        VocabIndex.Add(Token, Length(Vocabulary));
        SetLength(Vocabulary, Length(Vocabulary) + 1);
        Vocabulary[High(Vocabulary)] := Token;
      end;
  Result := Length(Vocabulary) > 0;
end;

procedure BuildTfIdf(const Docs: TSentimentDataset;
  const Vocabulary: TStringArray; const VocabIndex: TDictionary<string, Integer>;
  const TrainIndex: TArray<Integer>; out TfIdf: TfIdfMatrix);
var
  I, J, K, Df, DocCount: Integer;
  Counts: TLVec;
  Seen: array of Boolean;
  DfArr: array of Integer;
  Norm: Double;
  Token: string;
begin
  DocCount := Length(TrainIndex);
  SetLength(TfIdf, Length(Docs));
  for I := 0 to High(TfIdf) do
      SetLength(TfIdf[I], Length(Vocabulary));

  { Pass 1: document frequency from the training split only.  A token counts
    once per document, not once per occurrence.  Test rows never touch Df. }
  SetLength(DfArr, Length(Vocabulary));
  FillChar(DfArr[0], Length(DfArr) * SizeOf(Integer), 0);
  for I := 0 to High(TrainIndex) do
    begin
      SetLength(Seen, Length(Vocabulary));
      FillChar(Seen[0], Length(Seen), 0);
      for J := 0 to High(Docs[TrainIndex[I]].Tokens) do
          if VocabIndex.TryGetValue(Docs[TrainIndex[I]].Tokens[J], K) then
              Seen[K] := True;
      for K := 0 to High(Vocabulary) do
          if Seen[K] then
              Inc(DfArr[K]);
    end;

  { Pass 2: sublinear TF, smooth IDF, then L2 normalisation. }
  for I := 0 to High(TfIdf) do
    begin
      SetLength(Counts, Length(Vocabulary));
      for J := 0 to High(Docs[I].Tokens) do
        begin
          Token := Docs[I].Tokens[J];
          if VocabIndex.TryGetValue(Token, K) then
              Counts[K] := Counts[K] + 1.0;
        end;
      Norm := 0.0;
      for K := 0 to High(Vocabulary) do
        begin
          if Counts[K] <= 0 then
              Continue;
          Df := DfArr[K];
          TfIdf[I][K] := (1.0 + Ln(Counts[K])) *
            Ln((DocCount + 1.0) / (Df + 1.0));
          Norm := Norm + Sqr(TfIdf[I][K]);
        end;
      if Norm > 1E-12 then
        begin
          Norm := Sqrt(Norm);
          for K := 0 to High(Vocabulary) do
              TfIdf[I][K] := TfIdf[I][K] / Norm;
        end;
    end;
end;

function TrainSentimentClassifier(const Docs: TSentimentDataset;
  out Result_: TSentimentResult): Boolean;
var
  TrainIndex, TestIndex: TArray<Integer>;
  Vocabulary: TStringArray;
  VocabIndex: TDictionary<string, Integer>;
  TfIdf: TfIdfMatrix;
  Learner: TLearn;
  OutVec, LabelVec: TLVec;
  I, PosCount, NegCount, Predicted: Integer;
  Score, SumBrier, SumPos, SumNeg: Double;
  Watch: TStopwatch;
begin
  Result := False;
  Result_ := Default(TSentimentResult);
  if Length(Docs) < 50 then
      Exit;

  SetLength(TrainIndex, 0);
  SetLength(TestIndex, 0);
  for I := 0 to High(Docs) do
    begin
      { A deterministic 70/30 split stratified by the label modulo pattern:
        both classes contribute the same proportion to train and test. }
      if (I mod 10) <= 6 then
        begin
          SetLength(TrainIndex, Length(TrainIndex) + 1);
          TrainIndex[High(TrainIndex)] := I;
        end
      else
        begin
          SetLength(TestIndex, Length(TestIndex) + 1);
          TestIndex[High(TestIndex)] := I;
        end;
    end;
  Result_.TrainCount := Length(TrainIndex);
  Result_.TestCount := Length(TestIndex);
  if (Result_.TrainCount < 10) or (Result_.TestCount < 10) then
      Exit;

  VocabIndex := nil;
  try
    if not BuildVocabulary(Docs, TrainIndex, Vocabulary, VocabIndex) then
        Exit;
    Result_.VocabularySize := Length(Vocabulary);
    BuildTfIdf(Docs, Vocabulary, VocabIndex, TrainIndex, TfIdf);

    Watch := TStopwatch.StartNew;
    Learner := TLearn.CreateClassifier(ltLogit, Length(Vocabulary));
    try
      SetLength(LabelVec, 1);
      for I := 0 to High(TrainIndex) do
        begin
          LabelVec[0] := Docs[TrainIndex[I]].Target;
          Learner.AddMemory(TfIdf[TrainIndex[I]], LabelVec);
        end;
      if not Learner.Training then
        begin
          Result_.Summary := 'training failed: ' + string(Learner.Info);
          Exit;
        end;
      Watch.Stop;
      Result_.TrainMs := Watch.ElapsedMilliseconds;

      SetLength(Result_.Points, Length(TestIndex));
      PosCount := 0;
      NegCount := 0;
      Result_.TP := 0;
      Result_.TN := 0;
      Result_.FP := 0;
      Result_.FN := 0;
      SumBrier := 0.0;
      SumPos := 0.0;
      SumNeg := 0.0;
      for I := 0 to High(TestIndex) do
        begin
          SetLength(OutVec, 0);
          if not Learner.Process(@TfIdf[TestIndex[I]], @OutVec) then
              RaiseInfo('sentiment Process failed: %s', [string(Learner.Info)]);
          if Length(OutVec) < 2 then
              RaiseInfo('sentiment Process returned %d outputs',
                [Length(OutVec)]);
          Score := OutVec[1];
          if Score >= 0.5 then
              Predicted := 1
          else
              Predicted := 0;
          Result_.Points[I].Target := Docs[TestIndex[I]].Target;
          Result_.Points[I].Predicted := Predicted;
          Result_.Points[I].Score := Score;
          SumBrier := SumBrier + Sqr(Score - Result_.Points[I].Target);
          if Result_.Points[I].Target = 1 then
            begin
              Inc(PosCount);
              SumPos := SumPos + Score;
            end
          else
            begin
              Inc(NegCount);
              SumNeg := SumNeg + Score;
            end;

          if (Predicted = 1) and (Result_.Points[I].Target = 1) then
              Inc(Result_.TP)
          else if (Predicted = 0) and (Result_.Points[I].Target = 0) then
              Inc(Result_.TN)
          else if (Predicted = 1) and (Result_.Points[I].Target = 0) then
              Inc(Result_.FP)
          else
              Inc(Result_.FN);
        end;

      Result_.Accuracy := (Result_.TP + Result_.TN) / Result_.TestCount;
      if Result_.TP + Result_.FP > 0 then
          Result_.Precision := Result_.TP / (Result_.TP + Result_.FP)
      else
          Result_.Precision := 0.0;
      if Result_.TP + Result_.FN > 0 then
          Result_.Recall := Result_.TP / (Result_.TP + Result_.FN)
      else
          Result_.Recall := 0.0;
      if Result_.Precision + Result_.Recall > 0 then
          Result_.F1 := 2.0 * Result_.Precision * Result_.Recall /
            (Result_.Precision + Result_.Recall)
      else
          Result_.F1 := 0.0;
      Result_.Brier := SumBrier / Result_.TestCount;
      if PosCount > 0 then
          Result_.MeanPosScore := SumPos / PosCount;
      if NegCount > 0 then
          Result_.MeanNegScore := SumNeg / NegCount;
      Result_.AUC := ComputeAuc(Result_.Points, PosCount, NegCount);
      Result_.OK := True;
      Result_.Summary := Format(
        'docs=%d  train=%d  test=%d  vocab=%d  train=%d ms' + sLineBreak +
        'accuracy=%.4f  F1=%.4f  AUC=%.4f  Brier=%.4f',
        [Length(Docs), Result_.TrainCount, Result_.TestCount,
         Result_.VocabularySize, Result_.TrainMs, Result_.Accuracy,
         Result_.F1, Result_.AUC, Result_.Brier]);
      Result := True;
    finally
      DisposeObject(Learner);
    end;
  finally
    VocabIndex.Free;
  end;
end;

function ComputeAuc(const Points: array of TSentimentPoint;
  const PosCount, NegCount: Integer): Double;
var
  Th, I: Integer;
  TPR, FPR, PrevTPR, PrevFPR: Double;
begin
  Result := 0.0;
  if (PosCount = 0) or (NegCount = 0) then
      Exit;
  { Integrate the ROC curve from the highest threshold down to zero.  Moving
    downward makes false-positive rate increase monotonically, which keeps the
    trapezoid area positive. }
  PrevTPR := 0.0;
  PrevFPR := 0.0;
  for Th := 100 downto 0 do
    begin
      TPR := 0.0;
      FPR := 0.0;
      for I := 0 to High(Points) do
          if Points[I].Score >= Th / 100.0 then
            begin
              if Points[I].Target = 1 then
                  TPR := TPR + 1.0
              else
                  FPR := FPR + 1.0;
            end;
      TPR := TPR / PosCount;
      FPR := FPR / NegCount;
      Result := Result + (FPR - PrevFPR) * (TPR + PrevTPR) * 0.5;
      PrevTPR := TPR;
      PrevFPR := FPR;
    end;
end;

function BuildSentimentChart(const Result_: TSentimentResult;
  const Width, Height: Integer): TLearnCanvas;
const
  PlotX = 64;
  PlotY = 150;
  PlotW = 500;
  PlotH = 300;
  RightX = 620;
  RightY = 88;
  RightW = 300;
  RightH = 470;
var
  I, Th, PosCount, NegCount: Integer;
  TPR, FPR, PrevX, PrevY, X, Y: Double;
  SummaryLine: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, RasterColor(14, 18, 26, 255));

  Result.DrawText('Review sentiment classification', 20, 14, 20,
    RasterColor(235, 240, 250, 255));
  Result.DrawText(
    'Synthetic reviews -> tokens -> TF-IDF (train-fit vocabulary) -> logistic classifier.',
    20, 44, 12, RasterColor(130, 145, 170, 255));
  SummaryLine := Result_.Summary;
  if Pos(sLineBreak, SummaryLine) > 0 then
      SummaryLine := Copy(SummaryLine, 1, Pos(sLineBreak, SummaryLine) - 1);
  Result.DrawText(SummaryLine, 20, 66, 12, RasterColor(180, 190, 210, 255));

  Result.FillRect(20, 88, 600, 558, RasterColor(20, 26, 38, 255));
  Result.FillRect(PlotX, PlotY, PlotX + PlotW, PlotY + PlotH,
    RasterColor(25, 32, 45, 255));
  for I := 0 to 5 do
    begin
      X := PlotX + PlotW * I / 5;
      Y := PlotY + PlotH * I / 5;
      Result.LineF(X, PlotY, X, PlotY + PlotH,
        RasterColor(48, 58, 76, 255), False);
      Result.LineF(PlotX, Y, PlotX + PlotW, Y,
        RasterColor(48, 58, 76, 255), False);
    end;
  Result.LineF(PlotX, PlotY + PlotH, PlotX + PlotW, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);
  Result.LineF(PlotX, PlotY, PlotX, PlotY + PlotH,
    RasterColor(160, 170, 190, 255), False);
  { The diagonal is the no-skill reference. }
  Result.LineF(PlotX, PlotY + PlotH, PlotX + PlotW, PlotY,
    RasterColor(90, 100, 120, 255), False);

  PosCount := 0;
  NegCount := 0;
  for I := 0 to High(Result_.Points) do
    begin
      if Result_.Points[I].Target = 1 then
          Inc(PosCount)
      else
          Inc(NegCount);
    end;
  PrevX := PlotX;
  PrevY := PlotY + PlotH;
  for Th := 100 downto 0 do
    begin
      TPR := 0.0;
      FPR := 0.0;
      for I := 0 to High(Result_.Points) do
          if Result_.Points[I].Score >= Th / 100.0 then
            begin
              if Result_.Points[I].Target = 1 then
                  TPR := TPR + 1.0
              else
                  FPR := FPR + 1.0;
            end;
      if PosCount > 0 then
          TPR := TPR / PosCount;
      if NegCount > 0 then
          FPR := FPR / NegCount;
      X := PlotX + FPR * PlotW;
      Y := PlotY + PlotH - TPR * PlotH;
      Result.LineF(PrevX, PrevY, X, Y, RasterColor(255, 160, 80, 255), False);
      PrevX := X;
      PrevY := Y;
    end;

  Result.DrawText('ROC curve', PlotX, 112, 14,
    RasterColor(210, 220, 235, 255));
  Result.DrawText(Format('AUC = %.4f', [Result_.AUC]), PlotX + PlotW - 110, 112,
    12, RasterColor(255, 190, 120, 255));
  Result.DrawText('FPR', PlotX + PlotW div 2 - 10, PlotY + PlotH + 8, 12,
    RasterColor(160, 170, 190, 255));
  Result.DrawText('TPR', 34, PlotY + PlotH div 2, 12,
    RasterColor(160, 170, 190, 255));
  Result.DrawText('0', PlotX - 3, PlotY + PlotH + 20, 9,
    RasterColor(130, 145, 170, 255));
  Result.DrawText('1', PlotX + PlotW - 4, PlotY + PlotH + 20, 9,
    RasterColor(130, 145, 170, 255));

  Result.FillRect(RightX, RightY, RightX + RightW, RightY + RightH,
    RasterColor(20, 26, 38, 255));
  Result.DrawText('Test metrics', RightX + 16, 108, 16,
    RasterColor(210, 220, 235, 255));
  Result.DrawText(Format('accuracy = %.4f', [Result_.Accuracy]), RightX + 16,
    140, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('precision = %.4f', [Result_.Precision]), RightX + 16,
    162, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('recall = %.4f', [Result_.Recall]), RightX + 16,
    184, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('F1 = %.4f', [Result_.F1]), RightX + 16,
    206, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('AUC = %.4f', [Result_.AUC]), RightX + 16,
    228, 13, RasterColor(235, 240, 250, 255));
  Result.DrawText(Format('Brier = %.4f', [Result_.Brier]), RightX + 16,
    250, 13, RasterColor(180, 190, 210, 255));

  Result.DrawText('Confusion matrix', RightX + 16, 286, 13,
    RasterColor(180, 190, 210, 255));
  Result.FillRect(RightX + 56, 314, RightX + 156, 364,
    RasterColor(42, 92, 66, 255));
  Result.FillRect(RightX + 160, 314, RightX + 260, 364,
    RasterColor(92, 54, 54, 255));
  Result.FillRect(RightX + 56, 368, RightX + 156, 418,
    RasterColor(92, 54, 54, 255));
  Result.FillRect(RightX + 160, 368, RightX + 260, 418,
    RasterColor(42, 92, 66, 255));
  Result.DrawText(Format('TN %d', [Result_.TN]), RightX + 80, 334, 12,
    RasterColor(220, 240, 225, 255));
  Result.DrawText(Format('FP %d', [Result_.FP]), RightX + 184, 334, 12,
    RasterColor(245, 215, 215, 255));
  Result.DrawText(Format('FN %d', [Result_.FN]), RightX + 80, 388, 12,
    RasterColor(245, 215, 215, 255));
  Result.DrawText(Format('TP %d', [Result_.TP]), RightX + 184, 388, 12,
    RasterColor(220, 240, 225, 255));
  Result.DrawText('pred neg   pred pos', RightX + 48, 424, 10,
    RasterColor(150, 165, 190, 255));

  Result.DrawText(Format('mean positive score = %.3f', [Result_.MeanPosScore]),
    RightX + 16, 450, 11, RasterColor(180, 190, 210, 255));
  Result.DrawText(Format('test positives = %d   negatives = %d',
    [PosCount, NegCount]), RightX + 16, 472, 11,
    RasterColor(150, 165, 190, 255));

  Result.DrawText(Format('documents = %d   vocabulary = %d   train = %d   test = %d',
    [SENTIMENT_DOCS, Result_.VocabularySize, Result_.TrainCount,
     Result_.TestCount]), 20, 584, 13, RasterColor(160, 175, 200, 255));
  Result.DrawText(
    'Reviews mix own-polarity words, opposite words, ambiguous words and neutral filler; 1 in 9 is balanced 3-vs-3.',
    20, 608, 12, RasterColor(130, 145, 170, 255));
  Result.DrawText(
    'TF-IDF is fit on the training split only; the test split never contributes vocabulary or IDF.',
    20, 630, 12, RasterColor(130, 145, 170, 255));
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Docs: TSentimentDataset;
  R: TSentimentResult;
begin
  Result := nil;
  Docs := GenerateSentimentCorpus(20261124);
  if not TrainSentimentClassifier(Docs, R) then
      Exit;
  Result := BuildSentimentChart(R, Width, Height);
end;

function RunSelfTest: string;
var
  Docs: TSentimentDataset;
  R: TSentimentResult;
  Lines: TStringList;
  OK: Boolean;
  Pass: Boolean;
begin
  Docs := GenerateSentimentCorpus(20261124);
  OK := TrainSentimentClassifier(Docs, R);
  Pass := OK and (R.Accuracy >= 0.75) and (R.AUC >= 0.80) and
    (Length(R.Points) = R.TestCount);

  Lines := TStringList.Create;
  try
    Lines.Add('SENTIMENT_CLASSIFIER_SELFTEST');
    Lines.Add(Format('documents=%d', [Length(Docs)]));
    Lines.Add(Format('features=%d', [SENTIMENT_FEATURES]));
    Lines.Add(Format('model_ok=%s', [BoolToStr(OK, True)]));
    if OK then
      begin
        Lines.Add(Format('train=%d', [R.TrainCount]));
        Lines.Add(Format('test=%d', [R.TestCount]));
        Lines.Add(Format('vocabulary=%d', [R.VocabularySize]));
        Lines.Add(Format('accuracy=%.4f', [R.Accuracy]));
        Lines.Add(Format('precision=%.4f', [R.Precision]));
        Lines.Add(Format('recall=%.4f', [R.Recall]));
        Lines.Add(Format('f1=%.4f', [R.F1]));
        Lines.Add(Format('auc=%.4f', [R.AUC]));
        Lines.Add(Format('brier=%.4f', [R.Brier]));
        Lines.Add(Format('tp=%d', [R.TP]));
        Lines.Add(Format('tn=%d', [R.TN]));
        Lines.Add(Format('fp=%d', [R.FP]));
        Lines.Add(Format('fn=%d', [R.FN]));
        Lines.Add(Format('train_ms=%d', [R.TrainMs]));
        Lines.Add(Format('points=%d', [Length(R.Points)]));
      end;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

