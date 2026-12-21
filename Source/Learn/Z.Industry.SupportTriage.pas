{ ****************************************************************************** }
{ * Z.Industry.SupportTriage                                                  * }
{ *                                                                            * }
{ * Support ticket triage: CJK-aware tokenisation, multinomial naive Bayes    * }
{ * classification into service queues, confidence calibration and the labour  * }
{ * economics of deflecting tickets before an agent touches them.              * }
{ *                                                                            * }
{ * Why this unit exists: routing and deflection are the two levers that cut   * }
{ * contact-centre cost without touching head count, and both are usually      * }
{ * claimed with a percentage nobody can reproduce. The claim decomposes into  * }
{ * three measurable things: how many tickets the model can label with enough  * }
{ * margin, how accurate it is when it does label them, and what a wrong      * }
{ * label costs in rework minutes. This unit computes all three.               * }
{ *                                                                            * }
{ * Contracts that matter:                                                     * }
{ *   - Chinese cannot be split on spaces, and the byte-level tokeniser that   * }
{ *     comes with ASCII Bayes filters throws every CJK character away. Here   * }
{ *     tokens are CJK unigrams plus adjacent bigrams, which is the cheapest   * }
{ *     segmentation that still keeps two-character words ("退款", "物流")      * }
{ *     distinguishable from their parts.                                      * }
{ *   - Probabilities are compared in log space with Laplace smoothing; a      * }
{ *     missing token must not zero out a whole class.                         * }
{ *   - The decision uses the margin between the best and the second queue,    * }
{ *     not the raw probability: a two-way split at 0.5 is not the same        * }
{ *     confidence as a four-way split at 0.5.                                 * }
{ *   - A wrong auto-label is not free. It costs rework minutes and it is       * }
{ *     charged against the deflection saving before the net is quoted.        * }
{ ****************************************************************************** }

unit Z.Industry.SupportTriage;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Generics.Collections,
  Z.Core, Z.Industry.Common;

type
  TTrTokens = TArray<string>;

  { One labelled ticket: the text and the queue it truly belongs to. }
  TTrDoc = record
    Text: string;
    Queue: string;
  end;
  TTrDocs = array of TTrDoc;

  { Evaluation of one model on a labelled set. }
  TTrEval = record
    Docs: Integer;
    Correct: Integer;
    Accuracy: Double;
    Coverage: Double;        { share of docs whose margin clears the threshold }
    CoverageAccuracy: Double;{ accuracy inside the covered share }
    Threshold: Double;
  end;

  { Labour economics of triage. All minutes, converted at one stated rate. }
  TTrEcon = record
    Tickets: Integer;
    AutoRate: Double;        { share of tickets labelled with enough margin }
    AutoAccuracy: Double;    { accuracy inside that share }
    DeflectMin: Double;      { agent minutes avoided per correctly auto ticket }
    ReworkMin: Double;       { extra minutes charged per wrongly auto ticket }
    Deflectable: Double;     { share of correctly routed tickets that self-service can close }
    AutoCorrect: Double;     { tickets per day, correctly auto-labelled }
    AutoWrong: Double;       { tickets per day, wrongly auto-labelled }
    Deflected: Double;       { tickets per day actually closed without an agent }
    SavingMin: Double;       { net agent minutes per day }
    SavingPct: Double;       { net saving as a share of the current load }
    SavingFTE: Double;
    SavingMoney: Double;
    Verdict: TIndVerdict;
  end;

  TTrModel = class
  private
    FClasses: TArray<string>;
    FVocab: TArray<string>;
    FCounts: TArray<TArray<Integer>>;
    FPriors: TArray<Integer>;
    FTotals: TArray<Integer>;
    FDocCount: Integer;
    function IndexOfClass(const Name: string): Integer;
    function IndexOfToken(const Token: string): Integer;
    procedure AddToken(const Token: string);
    function ClassLogProb(const ClassIdx: Integer; const Idxs: TArray<Integer>): Double;
  public
    constructor Create;
    { Trains from scratch: clears whatever was there. }
    procedure Train(const Docs: TTrDocs);
    { Best queue plus the log-probability margin to the runner up. }
    function Predict(const Text: string; out Queue: string;
      out Margin: Double): Boolean; overload;
    function PredictTokens(const Tokens: TTrTokens; out Queue: string;
      out Margin: Double): Boolean;
    { Evaluation on a labelled set, with a confidence gate. }
    function Evaluate(const Docs: TTrDocs; const Threshold: Double): TTrEval;
    { Confusion matrix, rows = true queue, cols = predicted queue, order as in
      Classes. Row sums equal the true counts. }
    procedure Confusion(const Docs: TTrDocs; out Matrix: TArray<TArray<Integer>>);
    { The tokens that push a queue hardest (count weighted, bigrams kept). }
    function TopTokens(const Queue: string; const Count: Integer): TArray<string>;
    { Sweep of the margin gate: coverage and accuracy at each step. }
    procedure Calibration(const Docs: TTrDocs; const Thresholds: TArray<Double>;
      out Coverage, Accuracy: TArray<Double>);
    function ClassNames: TArray<string>;
    function ClassCount: Integer;
    function VocabSize: Integer;
    function TicketCount: Integer;
  end;

{ CJK-aware tokeniser: single characters, adjacent bigrams, ASCII words.
  Punctuation and whitespace are dropped; digits collapse to '#'. }
function TrTokenize(const Text: string): TTrTokens;
{ True when the character is a CJK ideograph (the block we actually see). }
function TrIsCjk(const C: WideChar): Boolean;
{ Logistic helper for the "does this text carry enough evidence" question. }
function TrMarginToConfidence(const Margin: Double): Double;
{ Turns a covered share, its accuracy, the share of traffic that self-service
  can actually close and the handling minutes into money. Routing a ticket
  correctly does not close it: only the deflectable share of the traffic is
  answered without an agent, and the rest still costs full handling time. }
function TrTriageEconomics(const TicketsPerDay, AutoRate, AutoAccuracy,
  DeflectableShare, AHTMin, DeflectMin, ReworkMin,
  LaborCostPerHour: Double): TTrEcon;
{ Share of the current agent minutes the deflection removes, before rework. }
function TrGrossSavingPct(const AutoRate, AutoAccuracy, AHTMin,
  DeflectMin: Double): Double;

implementation

const
  { Function characters and politeness fillers: they appear in every queue and
    would otherwise dominate the token counts of all classes equally. }
  TrStopChars: array[0..41] of WideChar = (
    '的', '了', '是', '我', '你', '在', '有', '吗', '呢', '啊', '吧', '这',
    '那', '和', '就', '要', '会', '能', '个', '不', '也', '还', '都', '给',
    '把', '被', '让', '对', '从', '到', '上', '下', '里', '请', '帮', '谢',
    '您', '好', '亲', '很', '再', '又');

function TrIsCjk(const C: WideChar): Boolean;
begin
  Result := (Ord(C) >= $4E00) and (Ord(C) <= $9FFF);
end;

function TrIsStopChar(const C: WideChar): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(TrStopChars) do
    if TrStopChars[I] = C then Exit(True);
end;

{ A word character is ASCII, so the test is spelled with explicit ranges:
  CharInSet needs an AnsiChar set, which cannot carry a WideChar from a
  Unicode string. }
function TrIsAsciiWord(const C: WideChar): Boolean;
begin
  Result := ((C >= 'a') and (C <= 'z')) or ((C >= 'A') and (C <= 'Z')) or
    ((C >= '0') and (C <= '9'));
end;

{$IFDEF FPC}
{ fpc keeps `string` as UTF-8 bytes in {$H+} mode, so Text[I] is one byte of a
  three byte sequence and TrIsCjk never sees a character: the whole Chinese
  corpus tokenises to nothing and every class gets the same empty evidence.
  These helpers decode one code point at a byte index; the token is then
  Copy(Text, Index, Len), which is still a valid UTF-8 string on this compiler.
  TrUtf8Decode returns False for a stray continuation byte, and the caller then
  steps one byte so a damaged sequence cannot loop forever. }
function TrUtf8Decode(const S: string; const Index: Integer;
  out CP: UCS4Char; out Len: Integer): Boolean;
var
  B0: Byte;
begin
  Result := False;
  CP := 0;
  Len := 1;
  if (Index < 1) or (Index > System.Length(S)) then Exit;
  B0 := Byte(S[Index]);
  if B0 < $80 then
    begin
      CP := B0;
      Result := True;
      Exit;
    end;
  if (B0 and $E0) = $C0 then
    begin
      if Index + 1 > System.Length(S) then Exit;
      CP := ((B0 and $1F) shl 6) or (Byte(S[Index + 1]) and $3F);
      Len := 2;
    end
  else if (B0 and $F0) = $E0 then
    begin
      if Index + 2 > System.Length(S) then Exit;
      CP := ((B0 and $0F) shl 12) or ((Byte(S[Index + 1]) and $3F) shl 6)
        or (Byte(S[Index + 2]) and $3F);
      Len := 3;
    end
  else if (B0 and $F8) = $F0 then
    begin
      if Index + 3 > System.Length(S) then Exit;
      CP := ((B0 and $07) shl 18) or ((Byte(S[Index + 1]) and $3F) shl 12)
        or ((Byte(S[Index + 2]) and $3F) shl 6)
        or (Byte(S[Index + 3]) and $3F);
      Len := 4;
    end
  else
      Exit;
  Result := True;
end;

{ ASCII lower case by hand: LowerCase goes through the locale on fpc and would
  also fold bytes that are part of a CJK sequence if it were ever handed one. }
function TrAsciiLower(const C: AnsiChar): AnsiChar;
begin
  if (C >= 'A') and (C <= 'Z') then
      Result := Chr(Ord(C) + 32)
  else
      Result := C;
end;
{$ENDIF}

function TrTokenize(const Text: string): TTrTokens;
var
  I, N, Count: Integer;
  S: string;
  PrevCjk: WideChar;
  HasPrev: Boolean;
  Word: string;
{$IFDEF FPC}
  CP: UCS4Char;
  Len: Integer;
  PrevStart, PrevLen: Integer;
{$ENDIF}

  procedure Push(const T: string);
  begin
    if T = '' then Exit;
    SetLength(Result, Count + 1);
    Result[Count] := T;
    Inc(Count);
  end;

{$IFDEF FPC}
begin
  SetLength(Result, 0);
  Count := 0;
  N := Length(Text);
  HasPrev := False;
  PrevCjk := #0;
  PrevStart := 0;
  PrevLen := 0;
  Word := '';
  S := '';
  I := 1;
  while I <= N do
    begin
      if Byte(Text[I]) < $80 then
        begin
          S := Chr(Byte(Text[I]));
          if TrIsAsciiWord(WideChar(Byte(Text[I]))) then
            begin
              if (S >= '0') and (S <= '9') then
                  Word := Word + '#'
              else
                  Word := Word + TrAsciiLower(AnsiChar(Byte(Text[I])));
              Inc(I);
              Continue;
            end;
          { A word ends at the first non-word character. }
          if Word <> '' then
            begin
              Push(Word);
              Word := '';
            end;
          HasPrev := False;
          Inc(I);
          Continue;
        end;

      if not TrUtf8Decode(Text, I, CP, Len) then
        begin
          { A continuation byte with no lead: drop it, keep going. }
          if Word <> '' then
            begin
              Push(Word);
              Word := '';
            end;
          HasPrev := False;
          Inc(I);
          Continue;
        end;

      if Word <> '' then
        begin
          Push(Word);
          Word := '';
        end;
      if (CP >= $4E00) and (CP <= $9FFF) then
        begin
          if not TrIsStopChar(WideChar(CP)) then
            begin
              Push(Copy(Text, I, Len));
              { The bigram is built from the two stored substrings, not from the
                bytes in between, so an ASCII word between two ideographs cannot
                leak into the token. }
              if HasPrev then
                  Push(Copy(Text, PrevStart, PrevLen) + Copy(Text, I, Len));
            end;
          if TrIsStopChar(WideChar(CP)) then
              HasPrev := False
          else
            begin
              PrevCjk := WideChar(CP);
              PrevStart := I;
              PrevLen := Len;
              HasPrev := True;
            end;
        end
      else
          HasPrev := False;
      Inc(I, Len);
    end;
  if Word <> '' then Push(Word);
end;
{$ELSE}
begin
  SetLength(Result, 0);
  Count := 0;
  N := Length(Text);
  HasPrev := False;
  PrevCjk := #0;
  Word := '';
  I := 1;
  while I <= N do
    begin
      S := Text[I];
      if TrIsAsciiWord(Text[I]) then
        begin
          if (Text[I] >= '0') and (Text[I] <= '9') then
              Word := Word + '#'
          else
              Word := Word + LowerCase(Text[I]);
          Inc(I);
          Continue;
        end;
      { A word ends at the first non-word character. }
      if Word <> '' then
        begin
          Push(Word);
          Word := '';
        end;
      if TrIsCjk(Text[I]) then
        begin
          if not TrIsStopChar(Text[I]) then
            begin
              Push(Text[I]);
              if HasPrev then
                  Push(PrevCjk + Text[I]);
            end;
          if TrIsStopChar(Text[I]) then
              HasPrev := False
          else
            begin
              PrevCjk := Text[I];
              HasPrev := True;
            end;
        end
      else
          HasPrev := False;
      Inc(I);
    end;
  if Word <> '' then Push(Word);
end;
{$ENDIF}

function TrMarginToConfidence(const Margin: Double): Double;
begin
  { Margin is a difference of log probabilities, so it is already the log
    likelihood ratio between the two best queues. exp(-margin) is the odds
    that the runner up is right. }
  Result := 1.0 - Exp(-Abs(Margin));
end;

constructor TTrModel.Create;
begin
  inherited Create;
  SetLength(FClasses, 0);
  SetLength(FVocab, 0);
  SetLength(FCounts, 0);
  SetLength(FPriors, 0);
  SetLength(FTotals, 0);
  FDocCount := 0;
end;

function TTrModel.IndexOfClass(const Name: string): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FClasses) do
    if FClasses[I] = Name then Exit(I);
  Result := -1;
end;

function TTrModel.IndexOfToken(const Token: string): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FVocab) do
    if FVocab[I] = Token then Exit(I);
  Result := -1;
end;

procedure TTrModel.AddToken(const Token: string);
var
  N, C: Integer;
begin
  if IndexOfToken(Token) >= 0 then Exit;
  N := Length(FVocab);
  SetLength(FVocab, N + 1);
  FVocab[N] := Token;
  for C := 0 to High(FCounts) do
    begin
      SetLength(FCounts[C], N + 1);
      FCounts[C][N] := 0;
    end;
end;

procedure TTrModel.Train(const Docs: TTrDocs);
var
  I, C, K: Integer;
  Tokens: TTrTokens;
  Idx: Integer;
  Tok: Integer;
begin
  SetLength(FClasses, 0);
  SetLength(FVocab, 0);
  SetLength(FCounts, 0);
  SetLength(FPriors, 0);
  SetLength(FTotals, 0);
  FDocCount := Length(Docs);

  { Pass one: the class list, in first-appearance order so the matrix and the
    legend agree with each other. }
  for I := 0 to High(Docs) do
    if IndexOfClass(Docs[I].Queue) < 0 then
      begin
        C := Length(FClasses);
        SetLength(FClasses, C + 1);
        FClasses[C] := Docs[I].Queue;
        SetLength(FCounts, C + 1);
        SetLength(FCounts[C], 0);
        SetLength(FPriors, C + 1);
        FPriors[C] := 0;
        SetLength(FTotals, C + 1);
        FTotals[C] := 0;
      end;

  { Pass two: counts. }
  for I := 0 to High(Docs) do
    begin
      C := IndexOfClass(Docs[I].Queue);
      Inc(FPriors[C]);
      Tokens := TrTokenize(Docs[I].Text);
      for K := 0 to High(Tokens) do
        begin
          AddToken(Tokens[K]);
          Tok := IndexOfToken(Tokens[K]);
          Inc(FCounts[C][Tok]);
          Inc(FTotals[C]);
        end;
    end;
end;

function TTrModel.ClassLogProb(const ClassIdx: Integer;
  const Idxs: TArray<Integer>): Double;
var
  K, D: Integer;
  Vocab: Integer;
  Denom: Double;
begin
  Vocab := Length(FVocab);
  { Laplace smoothing: one phantom count per vocabulary item. }
  Denom := FTotals[ClassIdx] + Vocab;
  Result := Ln((FPriors[ClassIdx] + 1.0) / (FDocCount + Length(FClasses)));
  for K := 0 to High(Idxs) do
    begin
      D := Idxs[K];
      Result := Result + Ln((FCounts[ClassIdx][D] + 1.0) / Denom);
    end;
end;

function TTrModel.PredictTokens(const Tokens: TTrTokens;
  out Queue: string; out Margin: Double): Boolean;
var
  I, K, Best, Second, Idx: Integer;
  Idxs: TArray<Integer>;
  Scores: TArray<Double>;
begin
  Queue := '';
  Margin := 0;
  Result := (Length(FClasses) > 0) and (Length(Tokens) > 0);
  if not Result then Exit;

  SetLength(Idxs, 0);
  for K := 0 to High(Tokens) do
    begin
      Idx := IndexOfToken(Tokens[K]);
      if Idx >= 0 then
        begin
          I := Length(Idxs);
          SetLength(Idxs, I + 1);
          Idxs[I] := Idx;
        end;
    end;

  SetLength(Scores, Length(FClasses));
  Best := 0;
  Second := 0;
  for I := 0 to High(FClasses) do
    begin
      Scores[I] := ClassLogProb(I, Idxs);
      if Scores[I] > Scores[Best] then Best := I;
    end;
  for I := 0 to High(FClasses) do
    if (I <> Best) and ((Second = Best) or (Scores[I] > Scores[Second])) then
        Second := I;
  Queue := FClasses[Best];
  if Second <> Best then
      Margin := Scores[Best] - Scores[Second]
  else
      Margin := 0;
end;

function TTrModel.Predict(const Text: string; out Queue: string;
  out Margin: Double): Boolean;
begin
  Result := PredictTokens(TrTokenize(Text), Queue, Margin);
end;

function TTrModel.Evaluate(const Docs: TTrDocs; const Threshold: Double): TTrEval;
var
  I, Correct, Covered, CoveredCorrect: Integer;
  Q: string;
  M: Double;
begin
  Result := Default(TTrEval);
  Correct := 0;
  Covered := 0;
  CoveredCorrect := 0;
  for I := 0 to High(Docs) do
    begin
      if not Predict(Docs[I].Text, Q, M) then Continue;
      Inc(Result.Docs);
      if Q = Docs[I].Queue then Inc(Correct);
      if M >= Threshold then
        begin
          Inc(Covered);
          if Q = Docs[I].Queue then Inc(CoveredCorrect);
        end;
    end;
  Result.Correct := Correct;
  Result.Threshold := Threshold;
  if Result.Docs > 0 then
    begin
      Result.Accuracy := Correct / Result.Docs;
      Result.Coverage := Covered / Result.Docs;
      if Covered > 0 then
          Result.CoverageAccuracy := CoveredCorrect / Covered
      else
          Result.CoverageAccuracy := 0;
    end;
end;

procedure TTrModel.Confusion(const Docs: TTrDocs;
  out Matrix: TArray<TArray<Integer>>);
var
  I, R, C, N: Integer;
  Q: string;
  M: Double;
begin
  N := Length(FClasses);
  SetLength(Matrix, N);
  for R := 0 to N - 1 do
    begin
      SetLength(Matrix[R], N);
      for C := 0 to N - 1 do Matrix[R][C] := 0;
    end;
  for I := 0 to High(Docs) do
    begin
      R := IndexOfClass(Docs[I].Queue);
      if R < 0 then Continue;
      if not Predict(Docs[I].Text, Q, M) then Continue;
      C := IndexOfClass(Q);
      if C < 0 then Continue;
      Inc(Matrix[R][C]);
    end;
end;

function TTrModel.TopTokens(const Queue: string;
  const Count: Integer): TArray<string>;
var
  C, I, K, N, J, Best: Integer;
  Score: TArray<Double>;
  Idx: TArray<Integer>;
  Used: TArray<Boolean>;
  S: string;
begin
  SetLength(Result, 0);
  C := IndexOfClass(Queue);
  if C < 0 then Exit;
  N := Length(FVocab);
  SetLength(Score, N);
  SetLength(Idx, N);
  SetLength(Used, N);
  { Lift over the other classes: a token that is everywhere is not a cue. }
  for I := 0 to N - 1 do
    begin
      Score[I] := FCounts[C][I] / Max(1.0, FTotals[C] + 1.0);
      for K := 0 to High(FClasses) do
        if K <> C then
            Score[I] := Score[I] - FCounts[K][I] / Max(1.0, FTotals[K] + 1.0);
      Idx[I] := I;
      Used[I] := False;
    end;
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Score[Idx[J]] > Score[Idx[I]] then
        begin
          K := Idx[I];
          Idx[I] := Idx[J];
          Idx[J] := K;
        end;
  K := 0;
  I := 0;
  while (I < N) and (K < Count) do
    begin
      Best := Idx[I];
      S := FVocab[Best];
      { Prefer two-character cues for display, but never return duplicates. }
      if not Used[Best] then
        begin
          Used[Best] := True;
          SetLength(Result, K + 1);
          Result[K] := S;
          Inc(K);
        end;
      Inc(I);
    end;
end;

procedure TTrModel.Calibration(const Docs: TTrDocs;
  const Thresholds: TArray<Double>; out Coverage,
  Accuracy: TArray<Double>);
var
  I: Integer;
  E: TTrEval;
begin
  SetLength(Coverage, Length(Thresholds));
  SetLength(Accuracy, Length(Thresholds));
  for I := 0 to High(Thresholds) do
    begin
      E := Evaluate(Docs, Thresholds[I]);
      Coverage[I] := E.Coverage;
      Accuracy[I] := E.CoverageAccuracy;
    end;
end;

function TTrModel.ClassNames: TArray<string>;
begin
  Result := Copy(FClasses, 0, Length(FClasses));
end;

function TTrModel.ClassCount: Integer;
begin
  Result := Length(FClasses);
end;

function TTrModel.VocabSize: Integer;
begin
  Result := Length(FVocab);
end;

function TTrModel.TicketCount: Integer;
begin
  Result := FDocCount;
end;

function TrGrossSavingPct(const AutoRate, AutoAccuracy, AHTMin,
  DeflectMin: Double): Double;
begin
  Result := 0;
  if AHTMin < IndEps then Exit;
  Result := AutoRate * AutoAccuracy * DeflectMin / AHTMin;
end;

function TrTriageEconomics(const TicketsPerDay, AutoRate, AutoAccuracy,
  DeflectableShare, AHTMin, DeflectMin, ReworkMin,
  LaborCostPerHour: Double): TTrEcon;
var
  BaseMin, GrossMin, ReworkTotal: Double;
begin
  Result := Default(TTrEcon);
  Result.Tickets := Round(TicketsPerDay);
  Result.AutoRate := AutoRate;
  Result.AutoAccuracy := AutoAccuracy;
  Result.Deflectable := DeflectableShare;
  Result.DeflectMin := DeflectMin;
  Result.ReworkMin := ReworkMin;
  BaseMin := TicketsPerDay * AHTMin;
  Result.AutoCorrect := TicketsPerDay * AutoRate * AutoAccuracy;
  Result.AutoWrong := TicketsPerDay * AutoRate * (1.0 - AutoAccuracy);
  Result.Deflected := Result.AutoCorrect * DeflectableShare;
  GrossMin := Result.Deflected * DeflectMin;
  ReworkTotal := Result.AutoWrong * ReworkMin;
  Result.SavingMin := GrossMin - ReworkTotal;
  if BaseMin < IndEps then Exit;
  Result.SavingPct := Result.SavingMin / BaseMin;
  { One FTE is 7.5 productive hours; the figure is a capacity statement. }
  Result.SavingFTE := Result.SavingMin / (7.5 * 60.0);
  { Annualised at 250 working days, the demo prints that assumption. }
  Result.SavingMoney := Result.SavingMin / 60.0 * LaborCostPerHour * 250.0;
  if Result.SavingPct >= 0.10 then
      Result.Verdict := ivPass
  else if Result.SavingPct >= 0.04 then
      Result.Verdict := ivWarn
  else
      Result.Verdict := ivFail;
end;

end.
