{ Z.Industry.PartPick - a small natural-language front end for spare-part picking.

  The plant problem: at 3 a.m. a fitter writes one sentence into the group chat
  ("3号泵轴封漏油，轴径45，耐油耐温120度，今天就要，别太贵") and somebody has to
  answer with a part number that is on the shelf, fits the shaft, survives the oil
  and the heat, and arrives today. That answer is a recommendation problem with a
  hard filter and a soft ranking, and the query is free text.

  What this unit does:
    1. tokenize Chinese technical text by longest-match against a small domain
       lexicon, with digit runs kept whole ("45mm" stays one token)
    2. lift slots (part kind, shaft diameter, medium, temperature, lead time,
       price sensitivity) out of the tokens
    3. build tf-idf vectors over the catalog and the query, cosine rank
    4. hard filter on the slots that cannot be traded away
    5. score = semantic + constraint + availability + supplier
    6. six-axis capability assessment per candidate (fit, life, price, stock,
       lead time, supplier) and a "hexagon warrior" verdict: a part that is good
       on all six, not just good on average

  The bidirectional entity alignment uses Z.Matched.Templet, the string pools and
  list types come from Z.Core. The whole catalog below is a declared sample
  ledger, not a real plant's stock: every number is stated on screen so the
  reader can check the arithmetic instead of trusting it. }

unit Z.Industry.PartPick;

{ TEMP DEBUG }


{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core;

type
  TPpStrArray = array of string;

  TPpSeed = record
    Name: string;          { catalogue text, also the document that gets indexed }
    Dia: Double;           { shaft diameter the seal is made for, mm }
    TempMax: Double;       { continuous temperature ceiling, deg C }
    PressMax: Double;      { pressure ceiling, MPa }
    Medium: string;        { oil / water / chem / dry }
    Price: Double;         { yuan }
    Stock: Integer;        { pieces on the shelf }
    LeadDays: Double;      { days to get one when the shelf is empty }
    LifeMonths: Double;    { stated service life }
    Supplier: Double;      { 0..5 supplier rating }
  end;

  TPpSlot = record
    Key: string;           { slot name, for the screen }
    Raw: string;           { what the words said }
    Value: Double;         { numeric value where it applies }
    HasValue: Boolean;
    Hit: Boolean;          { did the sentence carry it at all }
  end;

  TPpItem = record
    Name: string;
    Dia, TempMax, PressMax, Price, LeadDays, LifeMonths, Supplier: Double;
    Stock: Integer;
    Cos, CosN, Constraint, Align: Double;
    Score: Double;
    HardPass: Boolean;
    Dims: array [0 .. 5] of Double;   { fit, life, price, stock, lead, supplier }
    AreaPct: Double;                  { hexagon area against a full one }
    MinDim: Double;
    Verdict: string;
  end;

  TPpResult = record
    Query: string;
    Tokens: TPpStrArray;
    Slots: array [0 .. 5] of TPpSlot;
    Items: array of TPpItem;          { every catalog row, ranked }
    PickIdx: Integer;                 { best score }
    BalanceIdx: Integer;              { best balanced hexagon }
    PassCount: Integer;
    DownYuan: Double;                 { money burned while waiting }
    Valid: Boolean;
    Message: string;
  end;

const
  { six axes, in drawing order starting at the top and going clockwise }
  PpAxisName: array [0 .. 5] of string =
    ('适配', '寿命', '价格', '库存', '交期', '供应');

  PpHexFull = 2.5980762;       { area of a regular hexagon with radius 1 }
  PpWarriorMin = 80.0;         { every axis at or above this = hexagon warrior }
  PpGoodMin = 60.0;            { below this an axis is called the short board }
  PpStopYuanPerHour = 2400.0;  { stated: what one hour of this line being down costs }
  PpQueryLeadDays = 0.0;       { the sentence says "today" }
  PpQueryTempC = 120.0;
  PpQueryDia = 45.0;
  PpPriceFloor = 16.0;         { cheapest thing in the catalogue, the zero of the price axis }

function PpSeedOf(const Index: Integer): TPpSeed;
function PpCatalogCount: Integer;

{ longest-match tokenizer; letters, digits and one CJK block per token }
function PpTokenize(const S: string): TPpStrArray;
function PpTokenText(const Tokens: TPpStrArray): string;

{ slots lifted out of one sentence }
procedure PpSlotsOf(const Query: string; const Tokens: TPpStrArray;
  out Slots: array of TPpSlot);

{ tf-idf cosine between two token bags, idf taken over the catalog + query }
function PpCosine(const A, B: TPpStrArray; const Corpus: array of TPpStrArray): Double;

{ the whole pipeline on the built-in sample catalog }
function PpAnalyze(const Query: string): TPpResult;

{ six-axis assessment of one row against the query slots }
procedure PpHexpOf(const Seed: TPpSeed; const Slots: array of TPpSlot;
  out Dims: array of Double; out AreaPct, MinDim: Double; out Verdict: string);

function PpRankOf(const R: TPpResult): string;

implementation

uses
  Z.Matched.Templet;

const
  { the domain lexicon. Longest match wins, so put the longer words first where
    one is a prefix of the other ("耐温" before "温"). Keep it small enough that a
    reader can audit it in one screen }
  Lexicon: array [0 .. 48] of string = (
    '机械密封', '骨架油封', '填料密封', '唇形密封', '轴封', '盘根',
    '双端面', '单端面', '集装式', '碳化硅', '氟橡胶', '聚氨酯', '硅胶',
    '耐温', '耐压', '耐油', '耐水', '耐酸碱', '耐高温',
    '轴径', '直径', '孔径', '温度', '压力', '介质', '转速', '批量',
    '漏油', '渗漏', '漏气', '异响', '振动', '过热', '磨损',
    '今天', '明天', '后天', '尽快', '急', '库存', '现货', '交期',
    '别太贵', '便宜', '贵', '泵', '阀', '减速机', '风机');

  Catalog: array [0 .. 11] of TPpSeed = (
    (Name: '骨架油封 NBR 45x65x10 丁腈橡胶 耐油 常温泵轴通用';
     Dia: 45; TempMax: 100; PressMax: 0.05; Medium: 'oil'; Price: 18; Stock: 120;
     LeadDays: 0; LifeMonths: 12; Supplier: 4.2),
    (Name: '骨架油封 FKM 45x65x10 氟橡胶 耐高温 耐油 泵轴密封件';
     Dia: 45; TempMax: 200; PressMax: 0.05; Medium: 'oil'; Price: 95; Stock: 8;
     LeadDays: 0; LifeMonths: 30; Supplier: 4.6),
    (Name: '骨架油封 PU 45x65x10 聚氨酯 耐磨 耐油耐水 液压轴用';
     Dia: 45; TempMax: 90; PressMax: 0.05; Medium: 'oil'; Price: 26; Stock: 60;
     LeadDays: 0; LifeMonths: 18; Supplier: 3.8),
    (Name: '机械密封 单端面 45mm 碳化硅对石墨 耐油 泵用';
     Dia: 45; TempMax: 150; PressMax: 1.0; Medium: 'oil'; Price: 420; Stock: 2;
     LeadDays: 0; LifeMonths: 36; Supplier: 4.5),
    (Name: '机械密封 双端面 45mm 集装式 耐压1.6 耐温180 化工泵';
     Dia: 45; TempMax: 180; PressMax: 1.6; Medium: 'chem'; Price: 980; Stock: 0;
     LeadDays: 3; LifeMonths: 48; Supplier: 4.8),
    (Name: '填料密封 盘根 12x12 芳纶 耐温260 耐压2.0 泵阀通用';
     Dia: 45; TempMax: 260; PressMax: 2.0; Medium: 'oil'; Price: 60; Stock: 30;
     LeadDays: 0; LifeMonths: 6; Supplier: 3.5),
    (Name: '骨架油封 HNBR 45x65x10 氢化丁腈 耐温150 耐油 长寿命';
     Dia: 45; TempMax: 150; PressMax: 0.05; Medium: 'oil'; Price: 48; Stock: 25;
     LeadDays: 0; LifeMonths: 24; Supplier: 4.3),
    (Name: '骨架油封 FKM 45x62x8 氟橡胶 耐高温 薄型 老款泵体';
     Dia: 45; TempMax: 200; PressMax: 0.05; Medium: 'oil'; Price: 88; Stock: 0;
     LeadDays: 2; LifeMonths: 28; Supplier: 3.9),
    (Name: '骨架油封 VMQ 45x65x10 硅橡胶 耐高温 低压 干运转';
     Dia: 45; TempMax: 220; PressMax: 0.03; Medium: 'dry'; Price: 52; Stock: 40;
     LeadDays: 0; LifeMonths: 14; Supplier: 3.6),
    (Name: '唇形密封 PTFE 45x65x8 聚四氟 耐温260 耐化学 低摩擦';
     Dia: 45; TempMax: 260; PressMax: 0.05; Medium: 'chem'; Price: 130; Stock: 6;
     LeadDays: 1; LifeMonths: 40; Supplier: 4.4),
    (Name: '骨架油封 NBR 44x65x10 丁腈 库存尾货 尺寸偏小';
     Dia: 44; TempMax: 100; PressMax: 0.05; Medium: 'oil'; Price: 16; Stock: 200;
     LeadDays: 0; LifeMonths: 12; Supplier: 4.0),
    (Name: '机械密封 集装式 45mm 双端面 耐压1.2 耐温180 长交期';
     Dia: 45; TempMax: 180; PressMax: 1.2; Medium: 'chem'; Price: 1250; Stock: 1;
     LeadDays: 5; LifeMonths: 60; Supplier: 4.9));

{ the bidirectional matcher: mutual best with a Lowe style ratio test. The
  accept rule is the library's own; this class only supplies the distance }
type
  TTokenMatcher = class(TBidirectional_Matched<string>)
  public
    function Diff(const A, B: string): Single; override;
    function Accept_Match(const A, B: string; const Min_D, Next_Min_D: Single): Boolean; override;
  end;

function CharEditDist(const A, B: string): Single;
var
  I, J, N, M: Integer;
  D: array of array of Integer;
begin
  N := Length(A);
  M := Length(B);
  if (N = 0) and (M = 0) then
    Exit(0);
  SetLength(D, N + 1, M + 1);
  for I := 0 to N do
    D[I, 0] := I;
  for J := 0 to M do
    D[0, J] := J;
  for I := 1 to N do
    for J := 1 to M do
      if A[I] = B[J] then
        D[I, J] := D[I - 1, J - 1]
      else
        D[I, J] := Min(D[I - 1, J - 1], Min(D[I - 1, J], D[I, J - 1])) + 1;
  Result := D[N, M] / Max(N, M);
end;

function TTokenMatcher.Diff(const A, B: string): Single;
begin
  Result := CharEditDist(A, B);
end;

function TTokenMatcher.Accept_Match(const A, B: string; const Min_D,
  Next_Min_D: Single): Boolean;
begin
  { both directions have to agree on the winner, and the winner has to beat the
    runner up by a clear margin, otherwise the pair is a coincidence of shape }
  Result := (Min_D <= 0.40) and (Min_D / Max(Next_Min_D, 0.000001) <= 0.90);
end;

function PpCatalogCount: Integer;
begin
  Result := Length(Catalog);
end;

function PpSeedOf(const Index: Integer): TPpSeed;
begin
  if (Index >= 0) and (Index <= High(Catalog)) then
    Result := Catalog[Index]
  else
    Result := Default(TPpSeed);
end;

{ ---------- tokenizer ---------- }

function IsAsciiDigit(const C: Char): Boolean;
begin
  Result := (C >= '0') and (C <= '9');
end;

function IsAsciiAlpha(const C: Char): Boolean;
begin
  Result := ((C >= 'a') and (C <= 'z')) or ((C >= 'A') and (C <= 'Z'));
end;

function IsCJK(const C: Char): Boolean;
begin
  Result := Ord(C) > 127;
end;

procedure PushToken(var Arr: TPpStrArray; const S: string);
begin
  if S = '' then
    Exit;
  SetLength(Arr, Length(Arr) + 1);
  Arr[High(Arr)] := S;
end;

{ longest match over the lexicon; digits and latin runs stay glued together so
  "45mm" and "45" and "1.6" are one token each }
function PpTokenize(const S: string): TPpStrArray;
var
  I, J, Best, BestLen: Integer;
  Run: string;
begin
  SetLength(Result, 0);
  I := 1;
  while I <= Length(S) do
    begin
      { white space and punctuation are separators, not tokens }
      if S[I] = ' ' then
        begin
          Inc(I);
          Continue;
        end;
      if IsAsciiDigit(S[I]) then
        begin
          Run := '';
          while (I <= Length(S)) and (IsAsciiDigit(S[I]) or (S[I] = '.')) do
            begin
              Run := Run + S[I];
              Inc(I);
            end;
          { a unit letter right after the number belongs to it }
          while (I <= Length(S)) and IsAsciiAlpha(S[I]) do
            begin
              Run := Run + S[I];
              Inc(I);
            end;
          PushToken(Result, Run);
          Continue;
        end;
      if IsAsciiAlpha(S[I]) then
        begin
          Run := '';
          while (I <= Length(S)) and IsAsciiAlpha(S[I]) do
            begin
              Run := Run + S[I];
              Inc(I);
            end;
          PushToken(Result, Run);
          Continue;
        end;
      { Chinese: take the longest lexicon word that starts here }
      BestLen := 0;
      for J := 0 to High(Lexicon) do
        if (Length(Lexicon[J]) > BestLen) and (Length(Lexicon[J]) <= Length(S) - I + 1)
          and (Copy(S, I, Length(Lexicon[J])) = Lexicon[J]) then
          BestLen := Length(Lexicon[J]);
      if BestLen > 0 then
        begin
          PushToken(Result, Copy(S, I, BestLen));
          Inc(I, BestLen);
        end
      else
        begin
          { unknown single character: kept, so nothing silently disappears }
          PushToken(Result, Copy(S, I, 1));
          Inc(I);
        end;
    end;
  { drop pure punctuation and single separators }
  J := 0;
  for I := 0 to High(Result) do
    if (Result[I] <> '') and (Result[I] <> '，') and (Result[I] <> '。') then
      begin
        Result[J] := Result[I];
        Inc(J);
      end;
  SetLength(Result, J);
end;

function PpTokenText(const Tokens: TPpStrArray): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(Tokens) do
    if I = 0 then
      Result := Tokens[I]
    else
      Result := Result + ' / ' + Tokens[I];
end;

{ ---------- slots ---------- }

function FindTokenValue(const Tokens: TPpStrArray; const Keys: array of string;
  out Value: Double): Boolean;
var
  I, K: Integer;
  N: Double;
  Code: Integer;
begin
  Result := False;
  Value := 0;
  for I := 0 to High(Tokens) do
    for K := 0 to High(Keys) do
      if Tokens[I] = Keys[K] then
        begin
          Result := True;
          { the number may sit on either side of the keyword }
          if I + 1 <= High(Tokens) then
            begin
              Val(Tokens[I + 1], N, Code);
              if (Code = 0) and (N > 0) then
                begin
                  Value := N;
                  Exit;
                end;
              { "45mm" style: strip the unit letters and take the digits }
              begin
                N := 0;
                Code := 1;
                if Tokens[I + 1] <> '' then
                  Val(Copy(Tokens[I + 1], 1, 6), N, Code);
                if (Code = 0) and (N > 0) then
                  begin
                    Value := N;
                    Exit;
                  end;
              end;
            end;
          if I > 0 then
            begin
              Val(Tokens[I - 1], N, Code);
              if (Code = 0) and (N > 0) then
                begin
                  Value := N;
                  Exit;
                end;
            end;
        end;
end;

function TokenPresent(const Tokens: TPpStrArray; const Words: array of string): Boolean;
var
  I, K: Integer;
begin
  Result := False;
  for I := 0 to High(Tokens) do
    for K := 0 to High(Words) do
      if Tokens[I] = Words[K] then
        Exit(True);
end;

procedure PpSlotsOf(const Query: string; const Tokens: TPpStrArray;
  out Slots: array of TPpSlot);
var
  V: Double;
  K: Integer;
begin
  for K := 0 to High(Slots) do
    Slots[K] := Default(TPpSlot);

  { 0 - part kind }
  Slots[0].Key := '部件';
  Slots[0].Hit := TokenPresent(Tokens, ['轴封', '骨架油封', '机械密封', '填料密封',
    '唇形密封', '盘根']);
  if TokenPresent(Tokens, ['机械密封']) then
    Slots[0].Raw := '机械密封'
  else if TokenPresent(Tokens, ['骨架油封']) then
    Slots[0].Raw := '骨架油封'
  else if TokenPresent(Tokens, ['填料密封', '盘根']) then
    Slots[0].Raw := '填料密封'
  else if TokenPresent(Tokens, ['唇形密封']) then
    Slots[0].Raw := '唇形密封'
  else if TokenPresent(Tokens, ['轴封']) then
    Slots[0].Raw := '轴封'
  else
    Slots[0].Raw := '未提';

  { 1 - shaft diameter }
  Slots[1].Key := '轴径';
  Slots[1].Hit := FindTokenValue(Tokens, ['轴径', '直径', '孔径'], V);
  Slots[1].HasValue := Slots[1].Hit;
  Slots[1].Value := V;
  if Slots[1].HasValue then
    Slots[1].Raw := IntToStr(Round(V)) + ' mm'
  else
    Slots[1].Raw := '未提';

  { 2 - temperature }
  Slots[2].Key := '温度';
  Slots[2].Hit := FindTokenValue(Tokens, ['耐温', '温度', '耐高温'], V);
  Slots[2].HasValue := Slots[2].Hit;
  Slots[2].Value := V;
  if Slots[2].HasValue then
    Slots[2].Raw := IntToStr(Round(V)) + ' ℃'
  else
    Slots[2].Raw := '未提';

  { 3 - medium }
  Slots[3].Key := '介质';
  Slots[3].Hit := TokenPresent(Tokens, ['耐油', '耐水', '耐酸碱', '介质', '漏油']);
  if TokenPresent(Tokens, ['耐油', '漏油']) then
    Slots[3].Raw := '油'
  else if TokenPresent(Tokens, ['耐水']) then
    Slots[3].Raw := '水'
  else if TokenPresent(Tokens, ['耐酸碱']) then
    Slots[3].Raw := '酸碱'
  else if TokenPresent(Tokens, ['介质']) then
    Slots[3].Raw := '未注明'
  else
    Slots[3].Raw := '未提';

  { 4 - lead time, days }
  Slots[4].Key := '时效';
  Slots[4].Hit := TokenPresent(Tokens, ['今天', '尽快', '急', '现货', '明天', '后天']);
  Slots[4].Value := 0;
  Slots[4].HasValue := Slots[4].Hit;
  if TokenPresent(Tokens, ['今天', '尽快', '急', '现货']) then
    begin
      Slots[4].Raw := '当天';
      Slots[4].Value := 0;
    end
  else if TokenPresent(Tokens, ['明天']) then
    begin
      Slots[4].Raw := '明天';
      Slots[4].Value := 1;
    end
  else if TokenPresent(Tokens, ['后天']) then
    begin
      Slots[4].Raw := '2 天';
      Slots[4].Value := 2;
    end
  else
    Slots[4].Raw := '未提';

  { 5 - price sensitivity }
  Slots[5].Key := '价格';
  Slots[5].Hit := TokenPresent(Tokens, ['别太贵', '便宜', '贵']);
  if TokenPresent(Tokens, ['别太贵', '便宜']) then
    Slots[5].Raw := '敏感'
  else if TokenPresent(Tokens, ['贵']) then
    Slots[5].Raw := '不敏感'
  else
    Slots[5].Raw := '未提';
end;

{ ---------- tf-idf cosine ---------- }

function TfIdfWeight(const Token: string; const Corpus: array of TPpStrArray): Double;
var
  I, J, Df, N: Integer;
begin
  N := Length(Corpus);
  Df := 0;
  for I := 0 to High(Corpus) do
    for J := 0 to High(Corpus[I]) do
      if Corpus[I][J] = Token then
        begin
          Inc(Df);
          Break;
        end;
  Result := Ln((N + 1) / (Df + 1)) + 1;
end;

function BagWeight(const Token: string; const Bag: TPpStrArray): Double;
var
  I, Cnt: Integer;
begin
  Cnt := 0;
  for I := 0 to High(Bag) do
    if Bag[I] = Token then
      Inc(Cnt);
  { sublinear term frequency: the tenth mention of a word is not ten times the
    first one. A word the bag does not carry weighs zero: Ln(0) would be minus
    infinity and one absent word would poison the whole cosine }
  if Cnt <= 0 then
    Result := 0
  else
    Result := 1 + Ln(Cnt);
end;

function PpCosine(const A, B: TPpStrArray; const Corpus: array of TPpStrArray): Double;
var
  I: Integer;
  Wa, Wb, NormA, NormB, Dot: Double;
  Token: string;
  Seen: array of string;
  IsNew: Boolean;
  J: Integer;
begin
  Result := 0;
  if (Length(A) = 0) or (Length(B) = 0) then
    Exit;
  Dot := 0;
  SetLength(Seen, 0);
  for I := 0 to High(A) do
    begin
      Token := A[I];
      IsNew := True;
      for J := 0 to High(Seen) do
        if Seen[J] = Token then
          begin
            IsNew := False;
            Break;
          end;
      if not IsNew then
        Continue;
      SetLength(Seen, Length(Seen) + 1);
      Seen[High(Seen)] := Token;
      Wa := BagWeight(Token, A) * TfIdfWeight(Token, Corpus);
      Wb := BagWeight(Token, B) * TfIdfWeight(Token, Corpus);
      Dot := Dot + Wa * Wb;
    end;
  NormA := 0;
  for I := 0 to High(A) do
    NormA := NormA + Sqr(BagWeight(A[I], A) * TfIdfWeight(A[I], Corpus));
  NormB := 0;
  for I := 0 to High(B) do
    NormB := NormB + Sqr(BagWeight(B[I], B) * TfIdfWeight(B[I], Corpus));
  if (NormA > 0) and (NormB > 0) then
    Result := Dot / Sqrt(NormA * NormB);
end;

{ ---------- hard filter and hexagon ---------- }

function MediumFits(const Part, Query: string): Boolean;
begin
  { oil service tolerates a seal rated for oil; a dry rated seal is not oil }
  if Query = 'oil' then
    Result := (Part = 'oil') or (Part = 'chem')
  else if Query = 'chem' then
    Result := Part = 'chem'
  else if Query = 'water' then
    Result := (Part = 'water') or (Part = 'chem')
  else
    Result := True;
end;

procedure PpHardPassOf(const Seed: TPpSeed; const Slots: array of TPpSlot;
  out Pass: Boolean; out Constraint: Double);
var
  DiaOk, TempOk, MedOk, LeadOk, PriceOk: Boolean;
  DiaScore, TempScore, MedScore, LeadScore, PriceScore: Double;
begin
  DiaOk := True;
  DiaScore := 100;
  if Slots[1].HasValue and (Slots[1].Value > 0) then
    begin
      DiaOk := Abs(Seed.Dia - Slots[1].Value) <= 0.5;
      if DiaOk then
        DiaScore := 100
      else
        DiaScore := Max(0.0, 100.0 - Abs(Seed.Dia - Slots[1].Value) * 30);
    end;

  TempOk := True;
  TempScore := 100;
  if Slots[2].HasValue and (Slots[2].Value > 0) then
    begin
      TempOk := Seed.TempMax >= Slots[2].Value;
      { margin counts: a ceiling exactly at the working point has no room }
      TempScore := Max(0.0, Min(100.0, 60.0 + (Seed.TempMax - Slots[2].Value) * 0.8));
    end;

  MedOk := True;
  MedScore := 100;
  if Slots[3].Hit and (Slots[3].Raw <> '未注明') then
    begin
      if Slots[3].Raw = '油' then
        MedOk := MediumFits(Seed.Medium, 'oil')
      else if Slots[3].Raw = '水' then
        MedOk := MediumFits(Seed.Medium, 'water')
      else
        MedOk := MediumFits(Seed.Medium, 'chem');
      if MedOk then
        MedScore := 100
      else
        MedScore := 25;
    end;

  LeadOk := True;
  LeadScore := 100;
  if Slots[4].Hit then
    begin
      LeadOk := Seed.LeadDays <= Slots[4].Value + 0.01;
      if LeadOk then
        LeadScore := 100
      else
        LeadScore := Max(0.0, 100.0 - (Seed.LeadDays - Slots[4].Value) * 25);
    end;

  PriceOk := True;
  PriceScore := 100;
  if Slots[5].Hit and (Slots[5].Raw = '敏感') then
    begin
      PriceOk := Seed.Price <= 120;
      PriceScore := Max(0.0, 100.0 - Max(0.0, Seed.Price - 60) * 0.5);
    end;

  Pass := DiaOk and TempOk and MedOk and LeadOk and PriceOk;
  Constraint := (DiaScore + TempScore + MedScore + LeadScore + PriceScore) / 5;
end;

procedure PpHexpOf(const Seed: TPpSeed; const Slots: array of TPpSlot;
  out Dims: array of Double; out AreaPct, MinDim: Double; out Verdict: string);
var
  I, Weak: Integer;
  Sum, Worst: Double;
  Edge: array [0 .. 5] of Double;
  Area: Double;
begin
  { 0 fit: how much room the part has against what was asked }
  Dims[0] := 100;
  if Slots[1].HasValue and (Slots[1].Value > 0) then
    Dims[0] := Min(Dims[0], Max(0.0, 100.0 - Abs(Seed.Dia - Slots[1].Value) * 40));
  if Slots[2].HasValue and (Slots[2].Value > 0) then
    Dims[0] := Min(Dims[0], Max(0.0, Min(100.0, 55.0 + (Seed.TempMax - Slots[2].Value) * 0.9)));

  { 1 life: 36 months is a full mark for this duty }
  Dims[1] := Min(100.0, Seed.LifeMonths / 36 * 100);
  { 2 price: money is judged on a log scale against the cheapest seal in the
    catalogue, because 18 to 48 yuan is a small step and 420 to 1250 is a
    different world. 22 points per decade keeps a 95 yuan seal at 83 and a 1250
    yuan cartridge at 41 }
  Dims[2] := 100.0 - 22.0 * Log10(Max(Seed.Price, 1.0) / PpPriceFloor);
  { 3 stock: for a single-piece emergency repair, five on the shelf is already a
    full mark. Depth matters for a planned overhaul, not for tonight }
  Dims[3] := Min(100.0, Seed.Stock * 20);
  { 4 lead: today is full, one day loses 30, three days is nearly nothing }
  if Seed.LeadDays <= 0 then
    Dims[4] := 100
  else if Seed.LeadDays <= 1 then
    Dims[4] := 70
  else if Seed.LeadDays <= 2 then
    Dims[4] := 45
  else if Seed.LeadDays <= 3 then
    Dims[4] := 30
  else if Seed.LeadDays <= 5 then
    Dims[4] := 15
  else
    Dims[4] := 5;
  { 5 supplier: rating out of five }
  Dims[5] := Seed.Supplier / 5 * 100;

  for I := 0 to 5 do
    begin
      if Dims[I] < 0 then
        Dims[I] := 0;
      if Dims[I] > 100 then
        Dims[I] := 100;
      Edge[I] := Dims[I];
    end;

  { a radar hexagon is two triangles per adjacent pair: area = 0.5 sin60 sum }
  Area := 0;
  for I := 0 to 5 do
    Area := Area + Edge[I] * Edge[(I + 1) mod 6];
  Area := 0.5 * Sin(Pi / 3) * Area;
  AreaPct := Area / (PpHexFull * Sqr(100)) * 100;

  Sum := 0;
  Worst := 101;
  Weak := 0;
  for I := 0 to 5 do
    begin
      Sum := Sum + Edge[I];
      if Edge[I] < Worst then
        begin
          Worst := Edge[I];
          Weak := I;
        end;
    end;
  MinDim := Worst;
  if Worst >= PpWarriorMin then
    Verdict := '六边形战士（六维全 ≥ 80）'
  else if Worst >= PpGoodMin then
    Verdict := '五边形战士（短板：' + PpAxisName[Weak] + ' ' + FormatFloat('0', Worst) + '）'
  else
    Verdict := '偏科（短板：' + PpAxisName[Weak] + ' ' + FormatFloat('0', Worst) + '）';
end;

{ ---------- pipeline ---------- }

function DocsOf(const Corpus: array of TPpStrArray; const Index: Integer): TPpStrArray;
begin
  Result := Corpus[Index];
end;

function PpAnalyze(const Query: string): TPpResult;
var
  I, J, K: Integer;
  Tokens: TPpStrArray;
  Corpus: array of TPpStrArray;
  Cos, Con, Scr, AlignPct: Double;
  Seed: TPpSeed;
  Pass: Boolean;
  Dims: array [0 .. 5] of Double;
  AreaP, MinD: Double;
  Verd: string;
  { how many query slots the chosen part's own text aligns to: the entity
    alignment runs in Z.Matched.Templet }
  Aligner: TTokenMatcher;
  TmpItem: TPpItem;
  MaxCos, BestArea: Double;
begin
  Result := Default(TPpResult);
  Result.Query := Query;
  Result.Valid := False;
  Result.PickIdx := -1;
  Result.BalanceIdx := -1;

  Tokens := PpTokenize(Query);
  Result.Tokens := Tokens;
  if Length(Tokens) < 2 then
    begin
      Result.Message := 'too short to read';
      Exit;
    end;

  PpSlotsOf(Query, Tokens, Result.Slots);

  SetLength(Corpus, PpCatalogCount + 1);
  Corpus[0] := Tokens;
  for I := 0 to PpCatalogCount - 1 do
    Corpus[I + 1] := PpTokenize(PpSeedOf(I).Name);

  SetLength(Result.Items, PpCatalogCount);
  Result.PassCount := 0;
  for I := 0 to PpCatalogCount - 1 do
    begin
      Seed := PpSeedOf(I);
      Cos := PpCosine(Tokens, Corpus[I + 1], Corpus);
      PpHardPassOf(Seed, Result.Slots, Pass, Con);

      { entity alignment: query words vs this row's own words, mutual best }
      AlignPct := 0;
      Aligner := TTokenMatcher.Create(0.4);
      try
        for K := 0 to High(Tokens) do
          Aligner.Primary_Pool.Add(Tokens[K]);
        for K := 0 to High(Corpus[I + 1]) do
          Aligner.Second_Pool.Add(Corpus[I + 1][K]);
        if Length(Tokens) > 0 then
          AlignPct := Aligner.Compute_Matched / Length(Tokens) * 100;
      finally
        Aligner.Free;
      end;

      { availability: shelf first, then days. The semantic term is filled in
        after the first pass, once the handsomest cosine is known: raw cosine on
        four-word bags sits around 0.05 and would hand out at most two points }
      Scr := 0.30 * Con + 0.15 * Min(100.0, 40.0 + Seed.Stock * 3)
        + 0.10 * Seed.Supplier / 5 * 100;
      if not Pass then
        Scr := Scr * 0.55;

      Result.Items[I] := Default(TPpItem);
      Result.Items[I].Name := Seed.Name;
      Result.Items[I].Dia := Seed.Dia;
      Result.Items[I].TempMax := Seed.TempMax;
      Result.Items[I].PressMax := Seed.PressMax;
      Result.Items[I].Price := Seed.Price;
      Result.Items[I].LeadDays := Seed.LeadDays;
      Result.Items[I].LifeMonths := Seed.LifeMonths;
      Result.Items[I].Supplier := Seed.Supplier;
      Result.Items[I].Stock := Seed.Stock;
      Result.Items[I].Cos := Cos;
      Result.Items[I].CosN := Cos;
      Result.Items[I].Constraint := Con;
      Result.Items[I].Align := AlignPct;
      Result.Items[I].Score := Scr;
      Result.Items[I].HardPass := Pass;
      PpHexpOf(Seed, Result.Slots, Dims, AreaP, MinD, Verd);
      for K := 0 to 5 do
        Result.Items[I].Dims[K] := Dims[K];
      Result.Items[I].AreaPct := AreaP;
      Result.Items[I].MinDim := MinD;
      Result.Items[I].Verdict := Verd;
      if Pass then
        Inc(Result.PassCount);
    end;

  { second pass: make the semantic term relative. The best cosine in this question
    is the yardstick, everyone else is measured against it, so "closest wording"
    means closest among the twelve rather than closest to a perfect 1.0 that no
    four-word catalogue row can ever reach }
  MaxCos := 0;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].Cos > MaxCos then
      MaxCos := Result.Items[I].Cos;
  for I := 0 to High(Result.Items) do
    begin
      if MaxCos > 0 then
        Result.Items[I].CosN := Result.Items[I].Cos / MaxCos
      else
        Result.Items[I].CosN := 0;
      Result.Items[I].Score := Result.Items[I].Score + 0.45 * Result.Items[I].CosN * 100;
      if not Result.Items[I].HardPass then
        Result.Items[I].Score := Result.Items[I].Score * 0.55;
    end;

  { rank by score, descending; ties keep catalogue order. A whole record swap,
    no field-by-field shuffling: a half swapped row is the kind of bug that only
    shows up on the screen }
  for I := 0 to High(Result.Items) - 1 do
    for J := I + 1 to High(Result.Items) do
      if Result.Items[J].Score > Result.Items[I].Score then
        begin
          TmpItem := Result.Items[I];
          Result.Items[I] := Result.Items[J];
          Result.Items[J] := TmpItem;
        end;
  { the pick is the best scoring row that also survives the hard filter; the
    balanced pick is the roundest hexagon among the survivors, which is a
    different question and sometimes a different part }
  Result.PickIdx := 0;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass then
      begin
        Result.PickIdx := I;
        Break;
      end;
  Result.BalanceIdx := -1;
  BestArea := -1;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass and (Result.Items[I].AreaPct > BestArea) then
      begin
        BestArea := Result.Items[I].AreaPct;
        Result.BalanceIdx := I;
      end;
  if Result.PickIdx >= 0 then
    Result.DownYuan := Result.Items[Result.PickIdx].LeadDays * 24 * PpStopYuanPerHour;

  Result.Valid := True;
  Result.Message := 'ok';
end;

function PpRankOf(const R: TPpResult): string;
begin
  if not R.Valid then
    Exit(R.Message);
  Result := IntToStr(R.PassCount) + '/' + IntToStr(Length(R.Items));
end;

end.











