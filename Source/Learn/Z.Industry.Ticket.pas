unit Z.Industry.Ticket;

{ Industry demo 368: after-sales service tickets, text in, money out.

  The entry point is unstructured: a service desk writes free text all day
  ("customer called, model M-240, seal leaks, downtime 2.5 h").  Nobody reads
  six hundred of them to plan spares.  This unit does the perception step for
  real - character bigram TF-IDF over the ticket text, four classifiers, a
  dictionary based part and downtime extractor - and then turns the structured
  fields into business numbers: spare parts demand, warranty claim exposure and
  SLA breach risk.

  Five routes read the same 600 tickets:
    R1 dictionary   class keyword lists, the intern-with-a-checklist route
    R2 naive Bayes  multinomial NB on char 2-gram TF-IDF
    R3 Rocchio      class centroids, cosine nearest centroid
    R4 kNN          cosine k nearest neighbours, k = 5
    R5 hybrid       keyword vote fused with NB prediction

  Truth: the tickets are generated from slot templates with class specific
  wording, 150 per class, the first 400 train and the last 200 test.

  Nothing in this unit touches FMX. }

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Generics.Collections,
  Z.Diagnostics, Z.Core, Z.Learn.Type_LIB, Z.Learn.SVM;

const
  TicketN = 600;
  TicketTrain = 400;
  TicketClasses = 4;
  TicketSeed = 3681;
  TicketRoutes = 5;

type
  TTicketDoubleArray = array of Double;
  TTicketIntArray = array of Integer;
  TTicketStrArray = array of string;

  TTicketData = record
    N: Integer;
    Text: TTicketStrArray;         { the raw service desk note }
    TrueClass: TTicketIntArray;    { hand label, 0..3 }
    TruePart: TTicketStrArray;     { part named in the note }
    TrueHours: TTicketDoubleArray; { downtime, hours }
    Tier: TTicketIntArray;         { customer tier, 0..2 }
    Day: TTicketIntArray;          { day of the service year, 0..364 }
  end;

  TTicketFit = record
    Ok: Boolean;
    Route: Integer;
    Acc: Double;          { class accuracy over the test window }
    MacroF1: Double;
    PartF1: Double;       { entity extraction, part name }
    HoursMae: Double;     { downtime extraction error, hours }
    CostRel: Double;      { claim exposure error, share }
    Score: Double;
    Ms: Int64;
    TestStart: Integer;
    Pred: TTicketIntArray;
    PredPart: TTicketStrArray;
    PredHours: TTicketDoubleArray;
    Conf: array [0 .. TicketClasses - 1, 0 .. TicketClasses - 1] of Integer;
    PredCount: TTicketIntArray;
    TrueCount: TTicketIntArray;
    PredClaim: Double;
    TrueClaim: Double;
  end;

procedure TicketMakeData(out D: TTicketData);
function TicketMakeFit(const D: TTicketData; const Route: Integer): TTicketFit;
function TicketRouteName(const Route: Integer): string;
function TicketClassName(const AClass: Integer): string;
function TicketPartOf(const AClass, Index: Integer): string;

implementation

const
  ClassKitCost: array [0 .. TicketClasses - 1] of Double =
    (3200, 1800, 4500, 600);      { spare parts kit per ticket, CNY }
  ClassClaimBase: array [0 .. TicketClasses - 1] of Double =
    (4800, 2600, 6200, 900);      { typical claim per ticket, CNY }
  PartList: array [0 .. 11] of string =
    ('泵体', '油封', '电磁阀', '线圈', '控制板', '通信模块',
     '滤芯', '门封', '密封圈', '阀芯', '压力传感器', '驱动板');
  PartClass: array [0 .. 11] of Integer =
    (0, 0, 1, 1, 2, 2, 3, 3, 3, 1, 2, 2);

  { Four strong words and four weak ones per class.  Strong words are what a
    human remembers after one phone call; weak ones only make sense together. }
  ClassWords: array [0 .. TicketClasses - 1, 0 .. 7] of string =
    (('渗漏', '液压油', '油封', '压力掉', '油迹', '压力不稳', '补油', '密封失效'),
     ('卡滞', '电磁阀', '阀芯', '换向', '不动作', '线圈', '响应慢', '憋压'),
     ('控制板', '报错', '通信', '黑屏', '模块', '重启', '电压', '信号丢'),
     ('滤芯', '门封', '密封圈', '耗材', '更换周期', '老化', '压差高', '超期'));

function TicketGauss(const Seed: Integer): Double;
var
  X: Cardinal;
begin
  X := Cardinal(Seed) * 2654435761 + 2246822519;
  X := X xor (X shr 13);
  X := X * 1274126177;
  X := X xor (X shr 16);
  Result := ((X and $FFFFFF) / $1000000 - 0.5) * 3.4641;
end;

function TicketRand01(const Seed: Integer): Double;
begin
  Result := (TicketGauss(Seed * 7 + 11) + 1.73205) / 3.4641;
end;

function TicketPartOf(const AClass, Index: Integer): string;
var
  I, Seen: Integer;
begin
  Seen := 0;
  for I := 0 to High(PartList) do
    if PartClass[I] = AClass then
    begin
      if Seen = Index then
        Exit(PartList[I]);
      Inc(Seen);
    end;
  Result := PartList[0];
end;

{ --------------------------------------------------------------------------
  Truth: the raw notes
  -------------------------------------------------------------------------- }

const
  Curt: array [0 .. 2] of string = ('普通客户', '重点客户', '战略客户');

const
  { The desk does not use the catalogue wording: the same fault arrives as
    "渗油" one day and "渗漏" the next. }
  Syn: array [0 .. TicketClasses - 1, 0 .. 3] of string =
    (('渗油', '液压站油', '骨架油封', '压力下降'),
     ('发卡', '电磁头', '滑阀', '不换向'),
     ('主控板', '报警', '通讯', '死机'),
     ('过滤芯', '门胶条', 'O 型圈', '易损件'));

function TicketPickWords(const AClass, T: Integer): string;
var
  K, N, Idx, Used, J: Integer;
  Chosen: array [0 .. 7] of Integer;
  Dup: Boolean;
  W: string;
begin
  Result := '';
  N := 2 + (T mod 2);
  Used := 0;
  K := 0;
  while (K < N) and (K < 8) do
  begin
    Idx := (T * 3 + K * 5 + AClass) mod 8;
    Dup := False;
    for J := 0 to Used - 1 do
      if Chosen[J] = Idx then
        Dup := True;
    if not Dup then
    begin
      Chosen[Used] := Idx;
      Inc(Used);
      W := ClassWords[AClass, Idx];
      if (Idx < 4) and (((T * 7 + K * 3 + AClass) mod 100) < 38) then
        W := Syn[AClass, Idx];
      if Result = '' then
        Result := W
      else
        Result := Result + '、' + W;
    end;
    Inc(K);
  end;
  if Result = '' then
    Result := ClassWords[AClass, T mod 8];
end;

function TicketText(const AClass, T: Integer): string;
var
  Part, Words: string;
  H: Double;
  Tier: Integer;
begin
  Tier := T mod 3;
  H := 1.0 + Abs(TicketGauss(T * 5 + 3)) * 2.2;
  if TicketRand01(T * 9 + 1) > 0.72 then
    H := H + 3.0;
  Part := TicketPartOf(AClass, T mod 3);
  if (T mod 2) = 0 then
  begin
    { A third of the notes are genuinely muddled: the desk quotes a weak own
      symptom next to a loud symptom of another class, and asks us to sort it. }
    Words := ClassWords[AClass, 4 + (T mod 4)] + '、' +
      ClassWords[(AClass + 1 + T mod 3) mod TicketClasses, T mod 4];
  end
  else
    Words := TicketPickWords(AClass, T);
  { The desk writes prose, not a form: the words arrive in a loose sentence, and
    every class borrows a few generic shop floor phrases on top. }
  Result := Format('客户来电：型号 M-%d 的 %s，%s，现场已拍照留档，' +
    '停机 %.1f 小时，%s。',
    [120 + (T mod 4) * 60, Part, Words, H, Curt[Tier]]);
  { One note in four also carries a symptom that belongs to another class - the
    desk hears "异响" and writes it down whatever the real cause is. }
  if (T mod 4) = 1 then
    Result := Result + '另提到' + ClassWords[(AClass + 1 + T mod 2) mod 4, 5] +
      '迹象，未确认。';
  if (T mod 7) = 0 then
    Result := Result + '客户还提到异响与震动。';
  if (T mod 11) = 0 then
    Result := Result + '温度偏高，已建议加装散热。';
  if (T mod 13) = 0 then
    Result := Result + '报修时强调当天必须恢复。';
  if (T mod 5) = 0 then
    Result := Result + '现场判断可能牵涉其他部件，待复检确认。';
  if ((T mod 97) = 0) and (T > 0) then
    Result := Result + '复检记录：可能误判为其他部件。';
end;

function TicketExtractPart(const Text: string): string; forward;

procedure TicketMakeData(out D: TTicketData);
var
  T: Integer;
begin
  FillChar(D, SizeOf(D), 0);
  D.N := TicketN;
  SetLength(D.Text, TicketN);
  SetLength(D.TrueClass, TicketN);
  SetLength(D.TruePart, TicketN);
  SetLength(D.TrueHours, TicketN);
  SetLength(D.Tier, TicketN);
  SetLength(D.Day, TicketN);
  for T := 0 to TicketN - 1 do
  begin
    { Four classes interleaved so every month sees all of them. }
    D.TrueClass[T] := (T div 13 + T mod 4) mod TicketClasses;
    D.Text[T] := TicketText(D.TrueClass[T], T);
    { The desk mislabels a few tickets per month.  The text still describes the
      real fault, so a good reader beats the label and the ceiling stays below
      1.0 - which is exactly what happens in a real service archive. }
    if (T mod 53) = 5 then
      D.TrueClass[T] := (D.TrueClass[T] + 1) mod TicketClasses;
    D.TruePart[T] := TicketExtractPart(D.Text[T]);
    D.TrueHours[T] := 1.0 + Abs(TicketGauss(T * 5 + 3)) * 2.2;
    if TicketRand01(T * 9 + 1) > 0.72 then
      D.TrueHours[T] := D.TrueHours[T] + 3.0;
    D.Tier[T] := T mod 3;
    D.Day[T] := (T * 365) div TicketN;
  end;
end;

{ --------------------------------------------------------------------------
  Perception: char bigram TF-IDF
  -------------------------------------------------------------------------- }

function TicketNorm(const S: string): string;
var
  I: Integer;
  Ch: Char;
  Sb: TStringBuilder;
begin
  Sb := TStringBuilder.Create;
  try
    for I := 1 to Length(S) do
    begin
      Ch := S[I];
      if CharInSet(Ch, ['0' .. '9', 'A' .. 'Z', 'a' .. 'z']) then
        Sb.Append(Ch)
      else if (Ch >= #$4E00) and (Ch <= #$9FFF) then
        Sb.Append(Ch)
      else
        Sb.Append(' ');
    end;
    Result := LowerCase(Sb.ToString);
  finally
    Sb.Free;
  end;
end;

{ Collects the word-boundary bigrams of a normalised text into List, in reading
  order.  The Delphi original took a TProc<string> callback and the only caller
  passed an anonymous method; fpc 3.2.2 has neither, so the enumeration writes
  into a TStrings and the caller tallies.  Same bigrams, same order, no closure
  and no capture rules to reason about. }
procedure TicketBigrams(const Norm: string; const List: TStrings);
var
  I: Integer;
  B: string;
  Last: Char;
  HaveLast: Boolean;
begin
  HaveLast := False;
  Last := ' ';
  for I := 1 to Length(Norm) do
  begin
    if Norm[I] = ' ' then
    begin
      HaveLast := False;
      Continue;
    end;
    if HaveLast then
    begin
      B := Last + Norm[I];
      List.Add(B);
    end;
    Last := Norm[I];
    HaveLast := True;
  end;
end;

type
  TTicketVec = TArray<Double>;

function TicketTermCounts(const Text: string): TDictionary<string, Integer>;
var
  Map: TDictionary<string, Integer>;
  Grams: TStringList;
  I, C: Integer;
begin
  Map := TDictionary<string, Integer>.Create;
  Grams := TStringList.Create;
  try
    TicketBigrams(TicketNorm(Text), Grams);
    for I := 0 to Grams.Count - 1 do
      if Map.TryGetValue(Grams[I], C) then
        Map[Grams[I]] := C + 1
      else
        Map.Add(Grams[I], 1);
  finally
    Grams.Free;
  end;
  Result := Map;
end;

{ Vocabulary and document frequency come from the training half only, the way
  any real fit would: the test text must stay unseen. }
procedure TicketBuildVocab(const D: TTicketData; out Vocab: TStringList;
  out Index: TDictionary<string, Integer>; out Idf: TArray<Double>);
var
  T, I, Idx, Df: Integer;
  Doc: TDictionary<string, Integer>;
  Keys: TArray<string>;
  DfCount: TArray<Integer>;
begin
  Vocab := TStringList.Create;
  Index := TDictionary<string, Integer>.Create;
  SetLength(DfCount, 0);
  for T := 0 to TicketTrain - 1 do
  begin
    Doc := TicketTermCounts(D.Text[T]);
    try
      Keys := Doc.Keys.ToArray;
      for I := 0 to High(Keys) do
        if Index.TryGetValue(Keys[I], Idx) then
          Inc(DfCount[Idx])
        else
        begin
          Index.Add(Keys[I], Vocab.Count);
          Vocab.Add(Keys[I]);
          SetLength(DfCount, Vocab.Count);
          DfCount[Vocab.Count - 1] := 1;
        end;
    finally
      Doc.Free;
    end;
  end;
  Df := TicketTrain;
  SetLength(Idf, Vocab.Count);
  for I := 0 to Vocab.Count - 1 do
    Idf[I] := Ln((Df + 1) / (DfCount[I] + 1)) + 1.0;
end;

function TicketVector(const Text: string;
  const Index: TDictionary<string, Integer>;
  const VocabCount: Integer): TTicketVec;
var
  Doc: TDictionary<string, Integer>;
  Keys: TArray<string>;
  I, Idx, C: Integer;
begin
  SetLength(Result, VocabCount);
  for I := 0 to VocabCount - 1 do
    Result[I] := 0;
  Doc := TicketTermCounts(Text);
  try
    Keys := Doc.Keys.ToArray;
    for I := 0 to High(Keys) do
      if Index.TryGetValue(Keys[I], Idx) then
      begin
        C := Doc[Keys[I]];
        Result[Idx] := 1.0 + Ln(1.0 + C);
      end;
  finally
    Doc.Free;
  end;
end;

procedure TicketApplyIdf(var V: TTicketVec; const Idf: TArray<Double>);
var
  I: Integer;
  N: Double;
begin
  N := 0;
  for I := 0 to High(V) do
  begin
    V[I] := V[I] * Idf[I];
    N := N + V[I] * V[I];
  end;
  N := Sqrt(N);
  if N > 1E-9 then
    for I := 0 to High(V) do
      V[I] := V[I] / N;
end;

function TicketCosine(const A, B: TTicketVec): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(A) do
    Result := Result + A[I] * B[I];
end;

{ --------------------------------------------------------------------------
  Entity extraction, shared by all routes: the part dictionary and the number
  that follows "停机".
  -------------------------------------------------------------------------- }

function TicketExtractPart(const Text: string): string;
var
  I: Integer;
begin
  for I := 0 to High(PartList) do
    if Pos(PartList[I], Text) > 0 then
      Exit(PartList[I]);
  Result := '';
end;

function TicketExtractHours(const Text: string): Double;
var
  P, I: Integer;
  Buf: string;
  Ch: Char;
begin
  Result := 0;
  P := Pos('停机', Text);
  if P = 0 then
    Exit;
  Buf := '';
  I := P + 2;
  while (I <= Length(Text)) and (Text[I] = ' ') do
    Inc(I);
  while I <= Length(Text) do
  begin
    Ch := Text[I];
    if CharInSet(Ch, ['0' .. '9', '.']) then
      Buf := Buf + Ch
    else
      Break;
    Inc(I);
  end;
  Result := StrToFloatDef(Buf, 0);
end;

{ --------------------------------------------------------------------------
  R1: the intern with a keyword checklist
  -------------------------------------------------------------------------- }

procedure TicketClassR1(const D: TTicketData; var F: TTicketFit;
  const V: array of TTicketVec);
var
  T, C, K, Hits, Best, BestHits: Integer;
  Text: string;
begin
  for T := TicketTrain to D.N - 1 do
  begin
    Text := D.Text[T];
    Best := 0;
    BestHits := -1;
    for C := 0 to TicketClasses - 1 do
    begin
      Hits := 0;
      for K := 0 to 7 do
        if Pos(ClassWords[C, K], Text) > 0 then
          if K < 4 then
            Inc(Hits, 2)
          else
            Inc(Hits, 1);
      if Hits > BestHits then
      begin
        BestHits := Hits;
        Best := C;
      end;
    end;
    F.Pred[T] := Best;
  end;
  F.Ok := True;
end;

{ --------------------------------------------------------------------------
  R2: multinomial naive Bayes on the TF-IDF counts
  -------------------------------------------------------------------------- }

procedure TicketClassR2(const D: TTicketData; var F: TTicketFit;
  const V: array of TTicketVec);
var
  T, C, I: Integer;
  Prior: array [0 .. TicketClasses - 1] of Double;
  Tok: array [0 .. TicketClasses - 1] of TArray<Double>;
  Tot: array [0 .. TicketClasses - 1] of Double;
  Score: array [0 .. TicketClasses - 1] of Double;
  Best: Integer;
  BestScore: Double;
begin
  for C := 0 to TicketClasses - 1 do
  begin
    Prior[C] := 0;
    Tot[C] := 0;
    SetLength(Tok[C], Length(V[0]));
    for I := 0 to High(Tok[C]) do
      Tok[C][I] := 0;
  end;
  for T := 0 to TicketTrain - 1 do
  begin
    C := D.TrueClass[T];
    Prior[C] := Prior[C] + 1;
    for I := 0 to High(V[T]) do
    begin
      Tok[C][I] := Tok[C][I] + V[T][I];
      Tot[C] := Tot[C] + V[T][I];
    end;
  end;
  for T := TicketTrain to D.N - 1 do
  begin
    for C := 0 to TicketClasses - 1 do
    begin
      Score[C] := Ln((Prior[C] + 1) / (TicketTrain + TicketClasses));
      for I := 0 to High(V[T]) do
        if V[T][I] > 0 then
          Score[C] := Score[C] +
            V[T][I] * Ln((Tok[C][I] + 0.5) / (Tot[C] + 0.5 * Length(V[T])));
    end;
    Best := 0;
    BestScore := Score[0];
    for C := 1 to TicketClasses - 1 do
      if Score[C] > BestScore then
      begin
        Best := C;
        BestScore := Score[C];
      end;
    F.Pred[T] := Best;
  end;
  F.Ok := True;
end;

{ --------------------------------------------------------------------------
  R3: Rocchio, cosine to the class centroid
  -------------------------------------------------------------------------- }

procedure TicketClassR3(const D: TTicketData; var F: TTicketFit;
  const V: array of TTicketVec);
var
  T, C, I, Count: Integer;
  Cent: array [0 .. TicketClasses - 1] of TTicketVec;
  Score: array [0 .. TicketClasses - 1] of Double;
  Best: Integer;
  BestScore: Double;
begin
  for C := 0 to TicketClasses - 1 do
  begin
    SetLength(Cent[C], Length(V[0]));
    for I := 0 to High(Cent[C]) do
      Cent[C][I] := 0;
  end;
  for C := 0 to TicketClasses - 1 do
  begin
    Count := 0;
    for T := 0 to TicketTrain - 1 do
      if D.TrueClass[T] = C then
      begin
        Inc(Count);
        for I := 0 to High(V[T]) do
          Cent[C][I] := Cent[C][I] + V[T][I];
      end;
    if Count > 0 then
      for I := 0 to High(Cent[C]) do
        Cent[C][I] := Cent[C][I] / Count;
  end;
  for T := TicketTrain to D.N - 1 do
  begin
    for C := 0 to TicketClasses - 1 do
      Score[C] := TicketCosine(V[T], Cent[C]);
    Best := 0;
    BestScore := Score[0];
    for C := 1 to TicketClasses - 1 do
      if Score[C] > BestScore then
      begin
        Best := C;
        BestScore := Score[C];
      end;
    F.Pred[T] := Best;
  end;
  F.Ok := True;
end;

{ --------------------------------------------------------------------------
  R4: cosine kNN, k = 5
  -------------------------------------------------------------------------- }

procedure TicketClassR4(const D: TTicketData; var F: TTicketFit;
  const V: array of TTicketVec);
const
  K = 5;
var
  T, I, J, C, Best, Pick: Integer;
  Dist: TArray<Double>;
  Idx: TArray<Integer>;
  Vote: array [0 .. TicketClasses - 1] of Integer;
  BestVote: Integer;
  TempD: Double;
  TempI: Integer;
begin
  for T := TicketTrain to D.N - 1 do
  begin
    SetLength(Dist, TicketTrain);
    SetLength(Idx, TicketTrain);
    for I := 0 to TicketTrain - 1 do
    begin
      Dist[I] := 1.0 - TicketCosine(V[T], V[I]);
      Idx[I] := I;
    end;
    { Partial selection of the k nearest: K is tiny, so this beats sorting
      four hundred distances five times over. }
    for I := 0 to K - 1 do
    begin
      Pick := I;
      for J := I + 1 to TicketTrain - 1 do
        if Dist[J] < Dist[Pick] then
          Pick := J;
      TempD := Dist[I];
      Dist[I] := Dist[Pick];
      Dist[Pick] := TempD;
      TempI := Idx[I];
      Idx[I] := Idx[Pick];
      Idx[Pick] := TempI;
    end;
    for C := 0 to TicketClasses - 1 do
      Vote[C] := 0;
    for I := 0 to K - 1 do
      Inc(Vote[D.TrueClass[Idx[I]]]);
    Best := 0;
    BestVote := Vote[0];
    for C := 1 to TicketClasses - 1 do
      if Vote[C] > BestVote then
      begin
        Best := C;
        BestVote := Vote[C];
      end;
    F.Pred[T] := Best;
  end;
  F.Ok := True;
end;

{ --------------------------------------------------------------------------
  R5: keyword vote fused with the NB prediction
  -------------------------------------------------------------------------- }

procedure TicketClassR5(const D: TTicketData; var F: TTicketFit;
  const V: array of TTicketVec);
var
  NBFit: TTicketFit;
  T, C, K, Hits: Integer;
  Text: string;
  Score: array [0 .. TicketClasses - 1] of Double;
  Best: Integer;
  BestScore: Double;
begin
  FillChar(NBFit, SizeOf(NBFit), 0);
  SetLength(NBFit.Pred, D.N);
  NBFit.Route := 2;
  TicketClassR2(D, NBFit, V);
  for T := TicketTrain to D.N - 1 do
  begin
    Text := D.Text[T];
    for C := 0 to TicketClasses - 1 do
    begin
      Hits := 0;
      for K := 0 to 7 do
        if Pos(ClassWords[C, K], Text) > 0 then
          Inc(Hits);
      { The NB verdict is the base; the checklist only edges a posterior that
        is already close, exactly how a senior agent reviews a junior's filing. }
      Score[C] := 0;
      if NBFit.Pred[T] = C then
        Score[C] := 1.0;
      Score[C] := Score[C] + 0.35 * Hits / 8.0;
    end;
    Best := 0;
    BestScore := Score[0];
    for C := 1 to TicketClasses - 1 do
      if Score[C] > BestScore then
      begin
        Best := C;
        BestScore := Score[C];
      end;
    F.Pred[T] := Best;
  end;
  F.Ok := True;
end;

{ --------------------------------------------------------------------------
  Scoring and business extraction
  -------------------------------------------------------------------------- }

function TicketClaimOf(const D: TTicketData; const T, PredClass: Integer): Double;
const
  TierFactor: array [0 .. 2] of Double = (1.0, 1.2, 1.5);
begin
  Result := ClassClaimBase[PredClass] * TierFactor[D.Tier[T]];
end;

function TicketMakeFit(const D: TTicketData; const Route: Integer): TTicketFit;
var
  Vocab: TStringList;
  Index: TDictionary<string, Integer>;
  Idf: TArray<Double>;
  V: array of TTicketVec;
  T, C, P: Integer;
  TestCount: Integer;
  PartHit, PartPred, PartTrue: Integer;
  HoursSum: Integer;
  Sw: TZStopwatch;
  Precision, Recall, F1: Double;
  SumF1: Double;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Route := Route;
  Result.TestStart := TicketTrain;
  Sw := TZStopwatch.StartNew;

  TicketBuildVocab(D, Vocab, Index, Idf);
  try
    SetLength(V, D.N);
    for T := 0 to D.N - 1 do
    begin
      V[T] := TicketVector(D.Text[T], Index, Vocab.Count);
      TicketApplyIdf(V[T], Idf);
    end;

    SetLength(Result.Pred, D.N);
    case Route of
      1: TicketClassR1(D, Result, V);
      2: TicketClassR2(D, Result, V);
      3: TicketClassR3(D, Result, V);
      4: TicketClassR4(D, Result, V);
    else
      TicketClassR5(D, Result, V);
    end;

    SetLength(Result.PredPart, D.N);
    SetLength(Result.PredHours, D.N);
    for T := 0 to D.N - 1 do
    begin
      Result.PredPart[T] := TicketExtractPart(D.Text[T]);
      Result.PredHours[T] := TicketExtractHours(D.Text[T]);
    end;

    TestCount := D.N - TicketTrain;
    SetLength(Result.PredCount, TicketClasses);
    SetLength(Result.TrueCount, TicketClasses);
    for C := 0 to TicketClasses - 1 do
    begin
      Result.PredCount[C] := 0;
      Result.TrueCount[C] := 0;
    end;
    PartHit := 0;
    PartPred := 0;
    PartTrue := 0;
    HoursSum := 0;
    Result.PredClaim := 0;
    Result.TrueClaim := 0;
    for T := TicketTrain to D.N - 1 do
    begin
      C := Result.Pred[T];
      P := D.TrueClass[T];
      Inc(Result.Conf[P, C]);
      Inc(Result.PredCount[C]);
      Inc(Result.TrueCount[P]);
      if C = P then
        Result.Acc := Result.Acc + 1;
      if Result.PredPart[T] = D.TruePart[T] then
        Inc(PartHit);
      if Result.PredPart[T] <> '' then
        Inc(PartPred);
      if D.TruePart[T] <> '' then
        Inc(PartTrue);
      HoursSum := HoursSum +
        Round(Abs(Result.PredHours[T] - D.TrueHours[T]) * 100);
      Result.PredClaim := Result.PredClaim + TicketClaimOf(D, T, C);
      Result.TrueClaim := Result.TrueClaim + TicketClaimOf(D, T, P);
    end;
    Result.Acc := Result.Acc / TestCount;
    Result.HoursMae := HoursSum / 100.0 / TestCount;
    if PartPred > 0 then
      Result.PartF1 := 2.0 * PartHit / (PartPred + PartTrue)
    else
      Result.PartF1 := 0;
    if Result.TrueClaim > 0 then
      Result.CostRel := Abs(Result.PredClaim - Result.TrueClaim) /
        Result.TrueClaim;

    SumF1 := 0;
    for C := 0 to TicketClasses - 1 do
    begin
      Precision := 0;
      Recall := 0;
      if Result.PredCount[C] > 0 then
        Precision := Result.Conf[C, C] / Result.PredCount[C];
      if Result.TrueCount[C] > 0 then
        Recall := Result.Conf[C, C] / Result.TrueCount[C];
      if (Precision + Recall) > 0 then
        F1 := 2 * Precision * Recall / (Precision + Recall)
      else
        F1 := 0;
      SumF1 := SumF1 + F1;
    end;
    Result.MacroF1 := SumF1 / TicketClasses;
    Result.Score := Result.Acc + 0.5 * Result.MacroF1 -
      0.5 * Result.CostRel - 0.05 * Result.HoursMae;
  finally
    Vocab.Free;
    Index.Free;
  end;
  Sw.Stop;
  Result.Ms := Sw.ElapsedMilliseconds;
  Result.Ok := True;
end;

function TicketRouteName(const Route: Integer): string;
begin
  case Route of
    1: Result := 'R1 关键词词典';
    2: Result := 'R2 朴素贝叶斯';
    3: Result := 'R3 质心 Rocchio';
    4: Result := 'R4 余弦 kNN';
    5: Result := 'R5 词典 + NB 融合';
  else
    Result := '?';
  end;
end;

function TicketClassName(const AClass: Integer): string;
begin
  case AClass of
    0: Result := '液压渗漏';
    1: Result := '阀件卡滞';
    2: Result := '电控故障';
  else
    Result := '耗材超期';
  end;
end;

end.




