unit _393_PasteNlp;

{
  Paste-list parser for the 393 LLM budget planner.

  The user asks any chat model "what do the Chinese LLM APIs cost right now,
  ranked", copies the answer, and pastes it into the planner.  That answer is
  free prose: a markdown table, a pipe table, a tab dump, or one sentence per
  model.  Turning it into a price model is the real work of this demo, so this
  unit runs a small, explicit pipeline instead of a per-vendor hard-coded
  parser:

    1. normalise      full width -> ASCII, drop markdown emphasis, unify lines
    2. tabulate       infer the grid (pipe / tab / 2+ spaces / comma) from
                      column-count agreement and column-type purity
    3. label columns  header keywords first; for headerless tables the numeric
                      columns are ranked by median and assigned input/output
    4. read values    number + unit + currency, folded into CNY per million
                      tokens (per-1K, per-token and USD all collapse)
    5. name entities  model name column, vendor family from token match plus
                      Jaro-Winkler similarity against a family lexicon
    6. score          per-row confidence = sigmoid of weighted evidence
    7. merge          repeated rows of one model collapse into tiers

  Every decision is written to a log so the UI shows the evidence, not a black
  box.  No third party library is used.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils,
  Generics.Collections, Z.Cost.LlmPlan;

type
  TLlmParsedModel = record
    Name: string;
    Vendor: string;
    InPrice: Double;      { CNY per million input tokens, first tier }
    OutPrice: Double;     { CNY per million output tokens, first tier }
    CachePrice: Double;   { CNY per million cached input tokens, 0 = none }
    OffPeak: Double;      { idle-window multiplier, 1 = none }
    ContextK: Double;     { context window in thousands of tokens, 0 = unknown }
    Score: Double;        { 0..10 quality estimate }
    TierMode: Integer;    { 0 = cumulative segments, 1 = whole request at its tier }
    Confidence: Double;   { 0..1 parser confidence }
    LineNo: Integer;
    Note: string;
  end;

  TLlmParsedModels = array of TLlmParsedModel;

  TLlmParseStat = record
    TotalLines: Integer;
    CandidateLines: Integer;
    AcceptedLines: Integer;
    RejectedLines: Integer;
    Mode: string;          { pipe / tab / spaces / comma / inline }
    Columns: Integer;
    HeaderFound: Boolean;
    UnitText: string;
    CurrencyText: string;
    ColumnMap: string;
    MeanConfidence: Double;
    ModelCount: Integer;
  end;

function ParsePasteModels(const Text: string; const Log: TStrings;
  out Stat: TLlmParseStat): TLlmParsedModels;

function ParsedToInput(const Models: TLlmParsedModels;
  const Budget, WorkHours, Days, CacheHit, NightShare: Double;
  out Inp: TLlmInput): Integer;

function SamplePasteText: string;

function NormalizePaste(const Text: string): string;

var
  { debug trace for the paste parser, cleared by ParsePasteModels }
  LlmParseDiag: string;
  { <1 shrinks the name-based quality prior when the paste has no score column }
  GPriorShrink: Double;

function JaroWinkler(const A, B: string): Double;

implementation

const
  UsdRate = 7.20;

  FamilyNames: array [0 .. 14] of string = (
    '豆包', 'DeepSeek', '通义', '智谱', 'Kimi', 'MiniMax',
    '混元', '文心', '星火', 'Claude', 'GPT', 'Gemini', 'Grok', 'Llama', 'Mistral');

  FamilyVendor: array [0 .. 14] of string = (
    '字节豆包', '深度求索', '阿里通义', '智谱AI', '月之暗面', '稀宇科技',
    '腾讯混元', '百度文心', '讯飞星火', 'Anthropic', 'OpenAI', 'Google', 'xAI',
    'Meta', 'Mistral');

  FamilyKeys: array [0 .. 14] of string = (
    'doubao|豆包|seed|volcano',
    'deepseek|深度求索',
    'qwen|通义|千问|tongyi',
    'glm|智谱|zhipu|chatglm',
    'kimi|月之暗面|moonshot',
    'minimax|abab|稀宇',
    'hunyuan|混元|tencent',
    'ernie|文心|baidu|百度',
    'spark|星火|讯飞|iflytek',
    'claude|anthropic',
    'gpt|openai',
    'gemini|google|palm',
    'grok|xai',
    'llama|meta',
    'mistral|mixtral');

  InputKeys = 'input|prompt|输入|入价|提示';
  OutputKeys = 'output|completion|输出|出价|生成';
  CacheKeys = 'cache|cached|缓存|命中|写入';
  ContextKeys = 'context|window|上下文|窗口|长度|max';
  RankKeys = 'rank|排名|名次|序';
  ScoreKeys = 'score|评分|得分|分数|能力|指数|分';

type
  TPriceItem = record
    Value: Double;
    Scale: Double;      { 1 = per million, 1000 = per 1K, 1e6 = per token,
                          -1 = not a price (a context size) }
    IsUsd: Boolean;
    Pos: Integer;
  end;

  TColKind = (ckText, ckNumber);

{ ------------------------------------------------------------- text folding }

{ One UTF-8 character, folded to the ASCII character a price list is expected
  to use.  The Delphi original ran two tables over WideChar code units; here
  the unit is UTF-8, so one function folds a whole character and returns a
  string.  Quotes, dashes and the fullwidth block share the table on purpose:
  two tables used to drift apart. }
{ The demo may not pull LazUtils in: lazbuild would need one more package and
  every other demo in the series builds with LCL alone.  Two small decoders do
  the job, and a malformed byte degrades to one byte instead of stalling. }
procedure Utf8DecodeAt(const S: string; const P: Integer;
  out ALen: Integer; out ACode: Cardinal);
var
  B: Byte;
  I: Integer;
begin
  B := Ord(S[P]);
  if B < $80 then
    begin ALen := 1; ACode := B; Exit; end
  else if (B and $E0) = $C0 then
    begin ALen := 2; ACode := B and $1F; end
  else if (B and $F0) = $E0 then
    begin ALen := 3; ACode := B and $0F; end
  else if (B and $F8) = $F0 then
    begin ALen := 4; ACode := B and $07; end
  else
    begin ALen := 1; ACode := B; Exit; end;
  if P + ALen - 1 > Length(S) then
    begin ALen := 1; ACode := B; Exit; end;
  for I := 1 to ALen - 1 do
    ACode := (ACode shl 6) or (Ord(S[P + I]) and $3F);
end;

function Utf8Encode(const ACode: Cardinal): string;
begin
  if ACode < $80 then
    Result := AnsiChar(ACode)
  else if ACode < $800 then
    Result := AnsiChar($C0 or (ACode shr 6)) +
      AnsiChar($80 or (ACode and $3F))
  else if ACode < $10000 then
    Result := AnsiChar($E0 or (ACode shr 12)) +
      AnsiChar($80 or ((ACode shr 6) and $3F)) +
      AnsiChar($80 or (ACode and $3F))
  else
    Result := AnsiChar($F0 or (ACode shr 18)) +
      AnsiChar($80 or ((ACode shr 12) and $3F)) +
      AnsiChar($80 or ((ACode shr 6) and $3F)) +
      AnsiChar($80 or (ACode and $3F));
end;

function FoldChar(const Ch: string): string;
var
  cp: Cardinal;
  L: Integer;
begin
  Utf8DecodeAt(Ch, 1, L, cp);
  case cp of
    $00A0, $3000: Result := ' ';
    $2018, $2019: Result := '''';
    $201C, $201D: Result := '"';
    $2013, $2014, $2212: Result := '-';
    $00D7: Result := 'x';
    $FEFF: Result := '';
    $FF01: Result := '!';
    $FF05: Result := '%';
    $FF08: Result := '(';
    $FF09: Result := ')';
    $FF0B: Result := '+';
    $FF0C: Result := ',';
    $FF0D: Result := '-';
    $FF0E: Result := '.';
    $FF1A: Result := ':';
    $FF1B: Result := ';';
    $FF1C, $FF3C: Result := '<';
    $FF1D: Result := '=';
    $FF1E, $FF3E: Result := '>';
    $FF1F: Result := '?';
    $FF5C: Result := '\';
    $FF5E: Result := '~';
    $FFE5: Result := '¥';
  else
    if (cp >= $FF10) and (cp <= $FF19) then
      Result := Utf8Encode(Ord('0') + (cp - $FF10))
    else if (cp >= $FF21) and (cp <= $FF3A) then
      Result := Utf8Encode(Ord('A') + (cp - $FF21))
    else if (cp >= $FF41) and (cp <= $FF5A) then
      Result := Utf8Encode(Ord('a') + (cp - $FF41))
    else
      Result := Ch;
  end;
end;

{ A folded character is never longer than the character it came from, so the
  buffer is sized once and filled by index: no quadratic concatenation on a
  pasted table of a few thousand characters. }
function NormalizePaste(const Text: string): string;
var
  P, L, K, OutLen: Integer;
  cp: Cardinal;
  Folded: string;
begin
  SetLength(Result, Length(Text));
  OutLen := 0;
  P := 1;
  while P <= Length(Text) do
    begin
      Utf8DecodeAt(Text, P, L, cp);
      Folded := FoldChar(Copy(Text, P, L));
      for K := 1 to Length(Folded) do
        begin
          Inc(OutLen);
          Result[OutLen] := Folded[K];
        end;
      Inc(P, L);
    end;
  SetLength(Result, OutLen);
  Result := StringReplace(Result, '**', '', [rfReplaceAll]);
  Result := StringReplace(Result, '__', '', [rfReplaceAll]);
  Result := StringReplace(Result, '`', '', [rfReplaceAll]);
  Result := StringReplace(Result, #13#10, #10, [rfReplaceAll]);
  Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
end;
function CountChar(const S: string; const C: Char): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to Length(S) do
    if S[I] = C then
      Inc(Result);
end;

function HasAnyKey(const AlreadyLower: string; const PipeKeys: string): Boolean;
var
  Parts: TArray<string>;
  I: Integer;
begin
  Result := False;
  Parts := PipeKeys.Split(['|']);
  for I := 0 to High(Parts) do
    if (Parts[I] <> '') and (Pos(Parts[I], AlreadyLower) > 0) then
      Exit(True);
end;

function IsDigitChar(const C: Char): Boolean;
begin
  Result := (C >= '0') and (C <= '9');
end;

function IsAsciiAlpha(const C: Char): Boolean;
begin
  Result := ((C >= 'a') and (C <= 'z')) or ((C >= 'A') and (C <= 'Z'));
end;

{ ------------------------------------------------------------ string metric }

function JaroWinkler(const A, B: string): Double;
var
  LA, LB, I, J, K, MatchDist, Matches, Transpos, PrefixLen: Integer;
  MA, MB: array of Boolean;
  Jaro: Double;
begin
  LA := Length(A);
  LB := Length(B);
  if (LA = 0) or (LB = 0) then
    Exit(0);
  if A = B then
    Exit(1);

  MatchDist := Max(0, Max(LA, LB) div 2 - 1);
  SetLength(MA, LA);
  SetLength(MB, LB);
  Matches := 0;
  for I := 1 to LA do
    begin
      K := Min(I + MatchDist, LB);
      for J := Max(1, I - MatchDist) to K do
        if (not MB[J - 1]) and (A[I] = B[J]) then
          begin
            MA[I - 1] := True;
            MB[J - 1] := True;
            Inc(Matches);
            Break;
          end;
    end;
  if Matches = 0 then
    Exit(0);

  Transpos := 0;
  K := 0;
  for I := 1 to LA do
    if MA[I - 1] then
      begin
        while (K < LB) and (not MB[K]) do
          Inc(K);
        if (K < LB) and (A[I] <> B[K + 1]) then
          Inc(Transpos);
        Inc(K);
      end;

  Jaro := (Matches / LA + Matches / LB + (Matches - Transpos / 2) / Matches) / 3;

  PrefixLen := 0;
  for I := 1 to Min(Min(LA, LB), 4) do
    if A[I] = B[I] then
      Inc(PrefixLen)
    else
      Break;
  Result := Jaro + PrefixLen * 0.1 * (1 - Jaro);
end;

{ ---------------------------------------------------------- number scanning }

function ScaleFromUnit(const Tail: string): Double;
var
  T: string;
begin
  T := LowerCase(Tail);
  if (Pos('/1k', T) > 0) or (Pos('/ 1k', T) > 0) or (Pos('每千', T) > 0)
    or (Pos('/千', T) > 0) or (Pos('per 1k', T) > 0) or (Pos('per thousand', T) > 0)
    or (Pos('千 token', T) > 0) or (Pos('千token', T) > 0) then
    Result := 1000
  else if (Pos('/万', T) > 0) or (Pos('每万', T) > 0) or (Pos('per 10k', T) > 0) then
    Result := 100
  else if (Pos('/1m', T) > 0) or (Pos('/ 1m', T) > 0) or (Pos('/m', T) > 0)
    or (Pos('百万', T) > 0) or (Pos('per 1m', T) > 0) or (Pos('per million', T) > 0)
    or (Pos('million', T) > 0) then
    Result := 1
  else if (Pos('per token', T) > 0) or (Pos('/token', T) > 0) then
    Result := 1000000
  else
    Result := 0;
end;

procedure ScanPrices(const Line: string; const Items: TList<TPriceItem>);
var
  I, J: Integer;
  V: Double;
  Buf: string;
  Tail, Head: string;
  Item: TPriceItem;
  IsCtx: Boolean;
begin
  I := 1;
  while I <= Length(Line) do
    begin
      if IsDigitChar(Line[I]) and ((I = 1) or (not IsAsciiAlpha(Line[I - 1]))) then
        begin
          { read a plain decimal number, tolerating thousands separators }
          J := I;
          Buf := '';
          while (J <= Length(Line)) and (IsDigitChar(Line[J]) or (Line[J] = '.')
            or ((Line[J] = ',') and (J < Length(Line)) and IsDigitChar(Line[J + 1]))) do
            begin
              if Line[J] <> ',' then
                Buf := Buf + Line[J];
              Inc(J);
            end;
          if (Buf <> '') and TryStrToFloat(Buf, V) then
            begin
              Tail := Copy(Line, J, 20);
              Head := Copy(Line, Max(1, I - 8), Min(8, I - 1));
              Item.Value := V;
              Item.Scale := ScaleFromUnit(Tail);
              Item.IsUsd := (Pos('$', Head) > 0) or (Pos('$', Tail) > 0)
                or (Pos('usd', LowerCase(Head)) > 0) or (Pos('usd', LowerCase(Tail)) > 0)
                or (Pos('美元', Head) > 0) or (Pos('美元', Tail) > 0);
              Item.Pos := I;
              { "128K" / "256K" / "1M" with no currency or slash is a context
                size, stored in thousands of tokens }
              IsCtx := (J <= Length(Line)) and CharInSet(Line[J], ['K', 'k', 'M', 'm'])
                and (Pos('/', Tail) = 0) and (Pos('$', Head) = 0)
                and (Pos('¥', Head) = 0) and (Pos('元', Head) = 0);
              if IsCtx then
                begin
                  Item.Scale := -1;
                  if CharInSet(Line[J], ['M', 'm']) then
                    Item.Value := Item.Value * 1000;
                end;
              Items.Add(Item);
              I := J;
              Continue;
            end;
        end;
      Inc(I);
    end;
end;

{ ------------------------------------------------------------ line scoring }

function LineIsCandidate(const Line: string;
  out NumCount, AlphaCount: Integer): Boolean;
var
  I: Integer;
  C: Char;
  T: string;
begin
  NumCount := 0;
  AlphaCount := 0;
  for I := 1 to Length(Line) do
    begin
      C := Line[I];
      if IsDigitChar(C) then
        Inc(NumCount)
      else if IsAsciiAlpha(C) then
        Inc(AlphaCount);
    end;
  Result := (NumCount >= 2) and (AlphaCount >= 2) and (Length(Line) <= 300);
  if not Result then
    Exit;
  T := Trim(Line);
  if (T = '') or T.StartsWith('---') or T.StartsWith('===') then
    Exit(False);
  if CountChar(Line, '-') > Length(Line) div 2 then
    Exit(False);
  { a prose sentence is a valid inline entry, but only when it talks money }
  if (Pos('。', Line) > 0) and (CountChar(Line, '|') = 0) and (CountChar(Line, #9) = 0) then
    begin
      T := LowerCase(Line);
      if (Pos('元', Line) = 0) and (Pos('$', Line) = 0) and (Pos('¥', Line) = 0)
        and (Pos('token', T) = 0) and (Pos('输入', Line) = 0)
        and (Pos('输出', Line) = 0) and (Pos('缓存', Line) = 0)
        and (Pos('价格', Line) = 0) and (Pos('price', T) = 0) then
        Exit(False);
    end;
end;

{ ------------------------------------------------------- delimiter inference }

type
  TTableShape = record
    Mode: string;
    Delim: string;       { '' = split on 2+ spaces, #9 = tab }
    Columns: Integer;
    Score: Double;
  end;

function SplitCells(const Line, Delim: string): TArray<string>;
var
  Parts: TArray<string>;
  I, J, K: Integer;
begin
  if Delim = '' then
    begin
      Result := Line.Split(['  '], TStringSplitOptions.ExcludeEmpty);
      for I := 0 to High(Result) do
        Result[I] := Trim(Result[I]);
      Exit;
    end;
  Parts := Line.Split([Delim], TStringSplitOptions.None);
  I := 0;
  J := High(Parts);
  { markdown rows start and end with the pipe: drop the synthetic empty cells }
  while (I <= J) and (Trim(Parts[I]) = '') do
    Inc(I);
  while (J >= I) and (Trim(Parts[J]) = '') do
    Dec(J);
  SetLength(Result, Max(0, J - I + 1));
  for K := I to J do
    Result[K - I] := Trim(Parts[K]);
end;

function ShapeScore(const Rows: TArray<string>; const Delim: string;
  out Columns: Integer): Double;
var
  I, K, N, Best, Agree, Hits, NumericInCol: Integer;
  Counts: TArray<Integer>;
  Purity, TypedCols: Double;
  Cells: TArray<string>;
  First: Char;
begin
  Result := 0;
  Columns := 0;
  N := Length(Rows);
  if N = 0 then
    Exit;
  SetLength(Counts, N);
  for I := 0 to N - 1 do
    Counts[I] := Length(SplitCells(Rows[I], Delim));

  Best := 0;
  Agree := 0;
  for K := 2 to 12 do
    begin
      Hits := 0;
      for I := 0 to N - 1 do
        if Counts[I] = K then
          Inc(Hits);
      if Hits > Agree then
        begin
          Agree := Hits;
          Best := K;
        end;
    end;
  if Best < 2 then
    Exit;
  Columns := Best;

  TypedCols := 0;
  for K := 0 to Best - 1 do
    begin
      NumericInCol := 0;
      Hits := 0;
      for I := 0 to N - 1 do
        begin
          Cells := SplitCells(Rows[I], Delim);
          if K > High(Cells) then
            Continue;
          if Trim(Cells[K]) = '' then
            Continue;
          Inc(Hits);
          First := Trim(Cells[K])[1];
          if IsDigitChar(First) or (First = '¥') or (First = '$') or (First = '<')
            or (First = '>') then
            Inc(NumericInCol);
        end;
      if Hits > 0 then
        begin
          Purity := NumericInCol / Hits;
          if (Purity > 0.6) or (Purity < 0.25) then
            TypedCols := TypedCols + 1;
        end;
    end;

  Result := (Agree / N) * 0.55 + (TypedCols / Max(1, Best)) * 0.30
    + Min(1.0, Best / 5) * 0.15;
end;

function TableHasPriceColumns(const Rows: TArray<string>; const Delim: string): Boolean;
var
  I, K, Cols, Hits, NumCells: Integer;
  Cells: TArray<string>;
begin
  Result := False;
  if Length(Rows) = 0 then
    Exit;
  { leading prose lines may have no delimiter at all, so the column count has
    to be the widest row, not the first row }
  Cols := 0;
  for I := 0 to High(Rows) do
    Cols := Max(Cols, Length(SplitCells(Rows[I], Delim)));
  NumCells := 0;
  for K := 0 to Cols - 1 do
    begin
      Hits := 0;
      for I := 0 to High(Rows) do
        begin
          Cells := SplitCells(Rows[I], Delim);
          if K > High(Cells) then
            Continue;
          if (Trim(Cells[K]) <> '') and (Cells[K][1] >= '0') and (Cells[K][1] <= '9') then
            Inc(Hits);
        end;
      if Hits >= Max(1, Length(Rows) div 2) then
        Inc(NumCells);
    end;
  Result := NumCells >= 2;
end;
function InferTable(const Lines: TArray<string>; out Shape: TTableShape;
  out Rows: TArray<string>): Boolean;
var
  Shapes: array [0 .. 3] of TTableShape;
  Delims: array [0 .. 3] of string;
  Names: array [0 .. 3] of string;
  K, I, BestIdx, Cols, Num, Alpha: Integer;
  Score: Double;
begin
  Delims[0] := '|';
  Names[0] := 'pipe';
  Delims[1] := #9;
  Names[1] := 'tab';
  Delims[2] := '';
  Names[2] := 'spaces';
  Delims[3] := ',';
  Names[3] := 'comma';

  for K := 0 to 3 do
    begin
      Shapes[K].Mode := Names[K];
      Shapes[K].Delim := Delims[K];
      Shapes[K].Score := ShapeScore(Lines, Delims[K], Cols);
      Shapes[K].Columns := Cols;
    end;

  BestIdx := 0;
  Score := -1;
  for K := 0 to 3 do
    if Shapes[K].Score > Score then
      begin
        Score := Shapes[K].Score;
        BestIdx := K;
      end;

  Shape := Shapes[BestIdx];
  Result := (Shape.Columns >= 3) and (Score >= 0.45) and
    TableHasPriceColumns(Lines, Shape.Delim);

  if Result then
    Rows := Lines
  else
    begin
      Shape.Mode := 'inline';
      Shape.Delim := '';
      Shape.Columns := 0;
      SetLength(Rows, 0);
      for I := 0 to High(Lines) do
        if LineIsCandidate(Lines[I], Num, Alpha) then
          begin
            SetLength(Rows, Length(Rows) + 1);
            Rows[High(Rows)] := Lines[I];
          end;
    end;
end;

{ ------------------------------------------------------- column role mapping }

function RoleFromHeader(const Cell: string): Integer;
var
  L: string;
begin
  L := LowerCase(Cell);
  if HasAnyKey(L, CacheKeys) then
    Exit(1);
  if HasAnyKey(L, OutputKeys) then
    Exit(2);
  if HasAnyKey(L, InputKeys) then
    Exit(3);
  if HasAnyKey(L, ContextKeys) then
    Exit(4);
  if HasAnyKey(L, RankKeys) then
    Exit(5);
  if HasAnyKey(L, ScoreKeys) then
    Exit(6);
  Result := 0;
end;

function LooksLikeHeader(const Row, Delim: string): Boolean;
var
  Cells: TArray<string>;
  I, KeyHits, Numbers: Integer;
  L: string;
begin
  Cells := SplitCells(Row, Delim);
  KeyHits := 0;
  Numbers := 0;
  for I := 0 to High(Cells) do
    begin
      L := LowerCase(Cells[I]);
      if (RoleFromHeader(Cells[I]) > 0) or (Pos('model', L) > 0) or (Pos('模型', L) > 0)
        or (Pos('price', L) > 0) or (Pos('价格', L) > 0) or (Pos('厂商', L) > 0)
        or (Pos('vendor', L) > 0) then
        Inc(KeyHits);
      if (L <> '') and IsDigitChar(L[1]) then
        Inc(Numbers);
    end;
  Result := (KeyHits >= 2) and (Numbers = 0);
end;

function DetectFamily(const Name: string; out Vendor: string): Double;
var
  I, J, P, BestPos: Integer;
  L, Keys: string;
  Parts: TArray<string>;
  Sim, Best: Double;
begin
  L := LowerCase(StringReplace(Name, ' ', '', [rfReplaceAll]));
  Best := 0;
  Vendor := '其他';
  BestPos := MaxInt;
  for I := 0 to High(FamilyNames) do
    begin
      Sim := 0;
      P := MaxInt;
      Keys := FamilyKeys[I];
      Parts := Keys.Split(['|']);
      for J := 0 to High(Parts) do
        if (Parts[J] <> '') and (Pos(Parts[J], L) > 0) then
          begin
            Sim := 0.92;
            if Pos(Parts[J], L) < P then
              P := Pos(Parts[J], L);
          end;
      Sim := Max(Sim, JaroWinkler(L, LowerCase(FamilyNames[I])));
      { a sentence may name two vendors; the one mentioned first owns the
        clause, so position breaks the tie }
      if (Sim > Best) or ((Sim = Best) and (P < BestPos)) then
        begin
          Best := Sim;
          BestPos := P;
          Vendor := FamilyVendor[I];
        end;
    end;
  if Best < 0.84 then
    Vendor := '其他';
  Result := Best;
end;

function QualityPrior(const Name: string; const InPrice: Double): Double;
var
  L: string;
  S: Double;
begin
  L := LowerCase(Name);
  if (Pos('pro', L) > 0) or (Pos('max', L) > 0) or (Pos('ultra', L) > 0)
    or (Pos('opus', L) > 0) or (Pos('o3', L) > 0) or (Pos('o1', L) > 0) then
    S := 8.8
  else if (Pos('thinking', L) > 0) or (Pos('reason', L) > 0) or (Pos('r1', L) > 0) then
    S := 8.4
  else if (Pos('turbo', L) > 0) or (Pos('plus', L) > 0) or (Pos('chat', L) > 0) then
    S := 7.6
  else if (Pos('flash', L) > 0) or (Pos('mini', L) > 0) or (Pos('lite', L) > 0)
    or (Pos('air', L) > 0) or (Pos('small', L) > 0) then
    S := 6.2
  else
    S := 7.4;
  if InPrice > 0 then
    S := S + EnsureRange(0.55 * Ln(Max(InPrice, 0.05) / 4), -1.2, 1.2);
  { without a score column the prior is only a hint: pull it toward the middle }
  if GPriorShrink < 1.0 then
    S := 4.0 + (S - 4.0) * GPriorShrink;
  Result := EnsureRange(S, 4.0, 9.6);
end;

function Sigmoid(const Z: Double): Double;
begin
  Result := 1 / (1 + Exp(-Z));
end;

function MedianOf(const Values: TArray<Double>): Double;
var
  S: TArray<Double>;
  I, J: Integer;
  T: Double;
begin
  Result := 0;
  if Length(Values) = 0 then
    Exit;
  S := Copy(Values, 0, Length(Values));
  for I := 0 to High(S) - 1 do
    for J := I + 1 to High(S) do
      if S[J] < S[I] then
        begin
          T := S[I]; S[I] := S[J]; S[J] := T;
        end;
  Result := S[Length(S) div 2];
end;

{ Walks back over UTF-8 continuation bytes and returns the character that ends
  at ATail: "五折" must hand back the whole 五, not its last byte. }
function CharBefore(const S: string; const ATail: Integer): string;
var
  P: Integer;
begin
  Result := '';
  if (ATail < 1) or (ATail > Length(S)) then
    Exit;
  P := ATail;
  while (P > 1) and ((Ord(S[P]) and $C0) = $80) do
    Dec(P);
  Result := Copy(S, P, ATail - P + 1);
end;

{ The digit a Chinese or ASCII numeral spells.  The Delphi original took a
  WideChar; a UTF-8 Char is a single byte, so the whole character arrives as a
  string and is compared as one. }
function ChineseDigit(const C: string): Integer;
begin
  if (C = '0') or (C = '零') then
    Result := 0
  else if (C = '1') or (C = '一') then
    Result := 1
  else if (C = '2') or (C = '二') then
    Result := 2
  else if (C = '3') or (C = '三') then
    Result := 3
  else if (C = '4') or (C = '四') then
    Result := 4
  else if (C = '5') or (C = '五') then
    Result := 5
  else if (C = '6') or (C = '六') then
    Result := 6
  else if (C = '7') or (C = '七') then
    Result := 7
  else if (C = '8') or (C = '八') then
    Result := 8
  else if (C = '9') or (C = '九') then
    Result := 9
  else
    Result := -1;
end;
{ A pasted answer often ends with a note like "DeepSeek 夜间 00:30-08:30 五折".
  That sentence is the only place the idle-window discount appears, so it is
  read here and folded into the vendor's models instead of being dropped. }
procedure ApplyDiscounts(const Source: string; var Models: TLlmParsedModels);
var
  Lines: TArray<string>;
  I, J, K, D, Hits: Integer;
  L, Vendor: string;
  Mult: Double;
  FamilySim: Double;
  Found: Boolean;
begin
  Lines := Source.Split([#10]);
  for I := 0 to High(Lines) do
    begin
      L := Lines[I];
      if (Pos('折', L) = 0) or (Length(L) > 200) then
        Continue;
      { only a discount bound to the idle window may change the night price }
      if (Pos('夜间', L) = 0) and (Pos('晚', L) = 0) and (Pos('闲', L) = 0)
        and (Pos('off-peak', LowerCase(L)) = 0) and (Pos('offpeak', LowerCase(L)) = 0) then
        Continue;
      D := Pos('折', L);
      if (D <= 1) then
        Continue;
      K := ChineseDigit(CharBefore(L, D - 1));
      if K < 0 then
        Continue;
      Mult := K / 10;
      if (Mult < 0.05) or (Mult > 1) then
        Continue;
      FamilySim := DetectFamily(L, Vendor);
      Found := (Vendor <> '其他') and (FamilySim >= 0.84);
      if not Found then
        Continue;
      Hits := 0;
      for J := 0 to High(Models) do
        if Models[J].Vendor = Vendor then
          begin
            if (Models[J].OffPeak >= 1) or (Mult < Models[J].OffPeak) then
              Models[J].OffPeak := Mult;
            Inc(Hits);
          end;
    end;
end;

{ --------------------------------------------------------------- core parse }

function ParsePasteModels(const Text: string; const Log: TStrings;
  out Stat: TLlmParseStat): TLlmParsedModels;
var
  Norm: string;
  RawLines, Lines, Rows: TArray<string>;
  I, J, K, Row, Cols, Num, Alpha, HeaderRow, ScaleKnown: Integer;
  Shape: TTableShape;
  Table: Boolean;
  Headers: TArray<string>;
  Roles: TArray<Integer>;       { 0 text, 1 cache, 2 output, 3 input, 4 ctx, 5 rank, 6 score }
  Cells, HeaderCells: TArray<string>;
  Items: TList<TPriceItem>;
  Merged: TList<TLlmParsedModel>;
  Model: TLlmParsedModel;
  Name, NumColsList, MapText, HeaderLine: string;
  HeaderFromRaw: Boolean;
  NumColIdx: TArray<Integer>;
  ColMedian: TArray<Double>;
  NameIdx, InIdx, OutIdx, CacheIdx, CtxIdx, RankIdx, ScoreIdx: Integer;
  InVal, OutVal, CacheVal, InScale, OutScale: Double;
  TableScale: Double;
  TableIsUsd: Boolean;
  HasUnit, HasYuan, HasDollar: Boolean;
  InvariantOk, NameMatched: Boolean;
  Z, Conf, FamilySim, RankValue, ScoreValue: Double;
  DupIdx: Integer;
  A, B: TPriceItem;
  DupKey: string;
  Kind: TColKind;
  NumericHits: Integer;
  TmpD: Double;
  Rank, ScoreCell: string;

  function CellAt(const Idx: Integer): string;
  begin
    if (Idx >= 0) and (Idx <= High(Cells)) then
      Result := Trim(Cells[Idx])
    else
      Result := '';
  end;

  { inline: everything before the first separator or price word is the name }
  function InlineName(const S: string): string;
  const
    CutWords: array [0 .. 11] of string = ('，', ',', '；', ';', '：', ':',
      '输入', '输出', '缓存', 'input', 'output', 'cache');
  var
    M, P: Integer;
    L: string;
  begin
    L := LowerCase(S);
    M := MaxInt;
    for P := 0 to High(CutWords) do
      if Pos(CutWords[P], L) > 0 then
        M := Min(M, Pos(CutWords[P], L));
    if M < MaxInt then
      Result := Copy(S, 1, M - 1)
    else
      Result := S;
    Result := Trim(Result);
    while (Result <> '') and ((Result[1] = '-') or (Result[1] = '*')
      or (Result[1] = '#') or IsDigitChar(Result[1]) or (Result[1] = '.')
      or (Result[1] = '、')) do
      Delete(Result, 1, 1);
    Result := Trim(Result);
  end;

  { the first number standing within 16 characters after an anchor word,
    e.g. "输入 6 元/百万 tokens" -> 6 }
  function PriceAfterAnchor(const S, Anchor: string;
    out UsedScale: Double): Double;
  var
    Local: TList<TPriceItem>;
    M, P: Integer;
    It: TPriceItem;
  begin
    Result := 0;
    UsedScale := 0;
    P := Pos(LowerCase(Anchor), LowerCase(S));
    if P = 0 then
      Exit;
    Local := TList<TPriceItem>.Create;
    try
      ScanPrices(S, Local);
      for M := 0 to Local.Count - 1 do
        begin
          It := Local[M];
          if It.Scale < 0 then
            Continue;
          if (It.Pos > P) and (It.Pos - P <= 16) then
            begin
              Result := It.Value;
              UsedScale := It.Scale;
              if It.IsUsd then
                Result := Result * UsdRate;
              Exit;
            end;
        end;
    finally
      Local.Free;
    end;
  end;

  { first priced number in a cell; UsedScale = 0 means "no unit of its own,
    inherit the table unit", which keeps per-1K tables working }
  function CellPrice(const Idx: Integer; out UsedScale: Double): Double;
  var
    Local: TList<TPriceItem>;
    M: Integer;
    It: TPriceItem;
  begin
    Result := 0;
    UsedScale := 0;
    if (Idx < 0) or (Idx > High(Cells)) then
      Exit;
    Local := TList<TPriceItem>.Create;
    try
      ScanPrices(Cells[Idx], Local);
      for M := 0 to Local.Count - 1 do
        begin
          It := Local[M];
          if It.Scale < 0 then
            Continue;
          if It.Scale = 0 then
            begin
              Result := It.Value;
              UsedScale := 0;
            end
          else
            begin
              Result := It.Value * It.Scale;
              UsedScale := It.Scale;
            end;
          { a $ in this cell is unusual; the table level flag is applied by
            the caller so a USD table is not converted twice }
          Exit;
        end;
    finally
      Local.Free;
    end;
  end;

begin
  Result := nil;
  LlmParseDiag := '';
  GPriorShrink := 1.0;
  Stat.TotalLines := 0;
  Stat.CandidateLines := 0;
  Stat.AcceptedLines := 0;
  Stat.RejectedLines := 0;
  Stat.Mode := '';
  Stat.Columns := 0;
  Stat.HeaderFound := False;
  Stat.UnitText := '';
  Stat.CurrencyText := 'CNY';
  Stat.ColumnMap := '';
  Stat.MeanConfidence := 0;
  Stat.ModelCount := 0;

  Norm := NormalizePaste(Text);
  if Trim(Norm) = '' then
    Exit;

  RawLines := Norm.Split([#10], TStringSplitOptions.None);
  Stat.TotalLines := Length(RawLines);
  SetLength(Lines, 0);
  for I := 0 to High(RawLines) do
    begin
      if Trim(RawLines[I]) = '' then
        Continue;
      SetLength(Lines, Length(Lines) + 1);
      Lines[High(Lines)] := RawLines[I];
    end;
  Stat.CandidateLines := Length(Lines);

  if Assigned(Log) then
    Log.Add(Format('[1] 规范化：%d 行输入，%d 行非空', [Stat.TotalLines, Stat.CandidateLines]));

  Table := InferTable(Lines, Shape, Rows);
  Stat.Mode := Shape.Mode;
  Stat.Columns := Shape.Columns;

  { unit and currency are table level facts, decided once }
  TableScale := 0;
  TableIsUsd := False;
  HasDollar := False;
  HasYuan := False;
  for I := 0 to High(Rows) do
    begin
      if TableScale = 0 then
        begin
          if (Pos('/1K', Rows[I]) > 0) or (Pos('/1k', Rows[I]) > 0)
            or (Pos('每千', Rows[I]) > 0) or (Pos('千token', LowerCase(Rows[I])) > 0) then
            TableScale := 1000
          else if (Pos('/1M', Rows[I]) > 0) or (Pos('/1m', Rows[I]) > 0)
            or (Pos('百万', Rows[I]) > 0) or (Pos('/M', Rows[I]) > 0)
            or (Pos('per 1m', LowerCase(Rows[I])) > 0) then
            TableScale := 1;
        end;
    end;
  { currency is a property of the whole paste, not of the price cells: text that
    already quotes 元 wins over a title line that merely mentions the exchange
    rate, and an explicit $ always means USD }
  for I := 0 to High(Lines) do
    begin
      if Pos('$', Lines[I]) > 0 then
        HasDollar := True;
      if (Pos('USD', UpperCase(Lines[I])) > 0) or (Pos('美元', Lines[I]) > 0) then
        TableIsUsd := True;
      if (Pos('元', Lines[I]) > 0) or (Pos('人民币', Lines[I]) > 0)
        or (Pos('CNY', UpperCase(Lines[I])) > 0) then
        HasYuan := True;
    end;
  if HasDollar then
    TableIsUsd := True
  else if HasYuan and (TableIsUsd) then
    TableIsUsd := False;
  HasUnit := TableScale > 0;
  if TableScale <= 0 then
    TableScale := 1;
  ScaleKnown := IfThen(HasUnit, 1, 0);

  if TableIsUsd then
    Stat.CurrencyText := 'USD x 7.20';
  Stat.UnitText := IfThen(TableScale = 1, '元 / 百万 tokens',
    Format('x%.0f（原表按千 tokens 计价）', [TableScale]));

  if Assigned(Log) then
    begin
      if Table then
        Log.Add(Format('[2] 表格：%s 分隔，%d 列，一致度 %.2f',
          [Shape.Mode, Shape.Columns, Shape.Score]))
      else
        Log.Add('[2] 无稳定表格，改为逐行抽取（inline）');
    end;

  if Length(Rows) = 0 then
    Exit;

  HeaderRow := -1;
  HeaderLine := '';
  HeaderFromRaw := False;
  if Table then
    begin
      for I := 0 to Min(2, High(Rows)) do
        if LooksLikeHeader(Rows[I], Shape.Delim) then
          begin
            HeaderRow := I;
            HeaderLine := Rows[I];
            Break;
          end;
      if HeaderRow < 0 then
        begin
          { a header row carries no digits, so the candidate filter throws it
            away; look for it in the raw lines instead }
          RawLines := Norm.Split([#10]);
          for I := 0 to High(RawLines) do
            begin
              if I > 6 then
                Break;
              if Trim(RawLines[I]) = '' then
                Continue;
              if Length(SplitCells(RawLines[I], Shape.Delim)) < 3 then
                Continue;
              if LooksLikeHeader(RawLines[I], Shape.Delim) then
                begin
                  HeaderLine := RawLines[I];
                  HeaderFromRaw := True;
                  Break;
                end;
            end;
        end;
    end;
  Stat.HeaderFound := (HeaderRow >= 0) or HeaderFromRaw;

  NameIdx := -1;
  InIdx := -1;
  OutIdx := -1;
  CacheIdx := -1;
  CtxIdx := -1;
  RankIdx := -1;
  ScoreIdx := -1;

  if Stat.HeaderFound then
    begin
      HeaderCells := SplitCells(HeaderLine, Shape.Delim);
      Cols := Length(HeaderCells);
      SetLength(Roles, Cols);
      for K := 0 to Cols - 1 do
        begin
          Roles[K] := RoleFromHeader(HeaderCells[K]);
          case Roles[K] of
            1: if CacheIdx < 0 then CacheIdx := K;
            2: if OutIdx < 0 then OutIdx := K;
            3: if InIdx < 0 then InIdx := K;
            4: if CtxIdx < 0 then CtxIdx := K;
            5: if RankIdx < 0 then RankIdx := K;
            6: if ScoreIdx < 0 then ScoreIdx := K;
          end;
        end;
      { the name column: the widest text column without a role }
      for K := 0 to Cols - 1 do
        if Roles[K] = 0 then
          if (NameIdx < 0) or (Length(HeaderCells[K]) > 0) then
            if (NameIdx < 0) then
              NameIdx := K;
      if (NameIdx < 0) and (Cols > 0) then
        NameIdx := 0;
      if Assigned(Log) then
        Log.Add(Format('[3] 表头%s → 名=%d 入=%d 出=%d 缓存=%d 上下文=%d 排名=%d 分=%d',
          [IfThen(HeaderFromRaw, '（原始行）', '第 ' + IntToStr(HeaderRow + 1) + ' 行'),
           NameIdx, InIdx, OutIdx, CacheIdx, CtxIdx, RankIdx, ScoreIdx]));
    end
  else if Table then
    begin
      { headerless grid: classify columns by type, then assign the two price
        columns by median, because output is dearer than input in practice }
      Cols := Shape.Columns;
      SetLength(ColMedian, Cols);
      SetLength(NumColIdx, 0);
      NameIdx := -1;
      for K := 0 to Cols - 1 do
        begin
          NumericHits := 0;
          Num := 0;
          SetLength(ColMedian, Max(Length(ColMedian), Cols));
          for Row := 0 to High(Rows) do
            begin
              if Row = HeaderRow then
                Continue;
              Cells := SplitCells(Rows[Row], Shape.Delim);
              if K > High(Cells) then
                Continue;
              if Trim(Cells[K]) = '' then
                Continue;
              Inc(Num);
              if IsDigitChar(Trim(Cells[K])[1]) then
                Inc(NumericHits);
            end;
          Kind := ckText;
          if (Num > 0) and (NumericHits / Num > 0.6) then
            Kind := ckNumber;
          if Kind = ckNumber then
            begin
              { median of that column, used only to order input vs output }
              SetLength(NumColIdx, Length(NumColIdx) + 1);
              NumColIdx[High(NumColIdx)] := K;
            end
          else if NameIdx < 0 then
            NameIdx := K;
        end;
      if NameIdx < 0 then
        NameIdx := 0;
      if Length(NumColIdx) >= 2 then
        begin
          { compare the medians of the two candidate price columns }
          TmpD := 0;
          for K := 0 to 1 do
            begin
              SetLength(ColMedian, 0);
              for Row := 0 to High(Rows) do
                begin
                  Cells := SplitCells(Rows[Row], Shape.Delim);
                  if NumColIdx[K] > High(Cells) then
                    Continue;
                  if TryStrToFloat(StringReplace(Trim(Cells[NumColIdx[K]]), ',', '', [rfReplaceAll]), TmpD) then
                    begin
                      SetLength(ColMedian, Length(ColMedian) + 1);
                      ColMedian[High(ColMedian)] := TmpD;
                    end;
                end;
              if K = 0 then
                InVal := MedianOf(ColMedian)
              else
                OutVal := MedianOf(ColMedian);
            end;
          if InVal <= OutVal then
            begin
              InIdx := NumColIdx[0];
              OutIdx := NumColIdx[1];
            end
          else
            begin
              InIdx := NumColIdx[1];
              OutIdx := NumColIdx[0];
            end;
          if Length(NumColIdx) >= 3 then
            CacheIdx := NumColIdx[2];
          if Length(NumColIdx) >= 4 then
            CtxIdx := NumColIdx[3];
          if Assigned(Log) then
            Log.Add(Format('[3] 无表头，按列中位数判定：入=%d 出=%d 缓存=%d', [InIdx, OutIdx, CacheIdx]));
        end;
    end;

  MapText := Format('name=%d in=%d out=%d cache=%d ctx=%d',
    [NameIdx, InIdx, OutIdx, CacheIdx, CtxIdx]);
  Stat.ColumnMap := MapText;

  Merged := TList<TLlmParsedModel>.Create;
  Items := TList<TPriceItem>.Create;
  try
    for Row := 0 to High(Rows) do
      begin
        if Row = HeaderRow then
          Continue;
        if Table and LooksLikeHeader(Rows[Row], Shape.Delim) then
          Continue;
        if not LineIsCandidate(Rows[Row], Num, Alpha) then
          begin
            Inc(Stat.RejectedLines);
            Continue;
          end;

        Cells := SplitCells(Rows[Row], Shape.Delim);
        if Table and (Length(Cells) < 2) then
          begin
            Inc(Stat.RejectedLines);
            Continue;
          end;

        { ---- model name }
        if Table then
          Name := CellAt(NameIdx)
        else
          Name := InlineName(Rows[Row]);
        if (Name = '') or IsDigitChar(Name[1]) or (Length(Name) < 2) then
          begin
            Name := '';
            for K := 0 to High(Cells) do
              if (Length(Cells[K]) > Length(Name)) and (Cells[K] <> '')
                and (not IsDigitChar(Cells[K][1]))
                and (RoleFromHeader(Cells[K]) = 0) then
                Name := Trim(Cells[K]);
          end;
        if Name = '' then
          begin
            Inc(Stat.RejectedLines);
            Continue;
          end;

        { ---- prices }
        InVal := 0; OutVal := 0; CacheVal := 0;
        InScale := 0; OutScale := 0;
        if (InIdx >= 0) and (OutIdx >= 0) then
          begin
            InVal := CellPrice(InIdx, InScale);
            OutVal := CellPrice(OutIdx, OutScale);
            if CacheIdx >= 0 then
              CacheVal := CellPrice(CacheIdx, TmpD);
          end
        else
          begin
            { prose: the number that follows 输入 / 输出 / 缓存 is the price,
              which is far more reliable than picking the two smallest numbers }
            InVal := PriceAfterAnchor(Rows[Row], '输入', InScale);
            if InVal <= 0 then
              InVal := PriceAfterAnchor(Rows[Row], 'input', InScale);
            if InVal <= 0 then
              InVal := PriceAfterAnchor(Rows[Row], 'prompt', InScale);
            OutVal := PriceAfterAnchor(Rows[Row], '输出', OutScale);
            if OutVal <= 0 then
              OutVal := PriceAfterAnchor(Rows[Row], 'output', OutScale);
            if OutVal <= 0 then
              OutVal := PriceAfterAnchor(Rows[Row], 'completion', OutScale);
            CacheVal := PriceAfterAnchor(Rows[Row], '缓存', TmpD);
            if CacheVal <= 0 then
              CacheVal := PriceAfterAnchor(Rows[Row], 'cache', TmpD);

            if InVal <= 0 then
              begin
                Items.Clear;
                ScanPrices(Rows[Row], Items);
                K := 0;
                while K < Items.Count do
                  if Items[K].Scale < 0 then
                    Items.Delete(K)
                  else
                    Inc(K);
                for K := 0 to Items.Count - 2 do
                  for J := K + 1 to Items.Count - 1 do
                    if Items[J].Value < Items[K].Value then
                      begin
                        A := Items[K];
                        B := Items[J];
                        Items[K] := A;
                        Items[J] := B;
                      end;
                if Items.Count >= 1 then
                  begin
                    InVal := Items[0].Value;
                    InScale := Items[0].Scale;
                    if Items[0].IsUsd then
                      InVal := InVal * UsdRate;
                  end;
                if Items.Count >= 2 then
                  begin
                    OutVal := Items[1].Value;
                    OutScale := Items[1].Scale;
                    if Items[1].IsUsd then
                      OutVal := OutVal * UsdRate;
                  end;
                if Items.Count >= 3 then
                  CacheVal := Items[2].Value * Items[2].Scale;
              end;
          end;

        if TableIsUsd then
          begin
            InVal := InVal * UsdRate;
            OutVal := OutVal * UsdRate;
            CacheVal := CacheVal * UsdRate;
          end;

        if InVal <= 0 then
          begin
            Inc(Stat.RejectedLines);
            Continue;
          end;

        if InScale <= 0 then
          InScale := TableScale;
        if OutScale <= 0 then
          OutScale := InScale;
        if OutVal <= 0 then
          OutVal := InVal * 3;

        InVal := InVal * InScale;
        OutVal := OutVal * OutScale;
        if CacheVal > 0 then
          CacheVal := CacheVal * InScale;

        InvariantOk := True;
        if OutVal < InVal * 0.5 then
          begin
            TmpD := InVal; InVal := OutVal; OutVal := TmpD;
            InvariantOk := False;
          end;
        if (InVal < 0.01) or (InVal > 5000) or (OutVal > 20000) then
          begin
            Inc(Stat.RejectedLines);
            Continue;
          end;

        { ---- context window }
        Model.ContextK := 0;
        if CtxIdx >= 0 then
          begin
            Items.Clear;
            ScanPrices(CellAt(CtxIdx), Items);
            if Items.Count > 0 then
              Model.ContextK := Items[0].Value;
          end
        else
          begin
            Items.Clear;
            ScanPrices(Rows[Row], Items);
            for K := 0 to Items.Count - 1 do
              if Items[K].Scale = -1 then
                Model.ContextK := Items[K].Value;
          end;

        { ---- vendor, quality, rank }
        FamilySim := DetectFamily(Name, Model.Vendor);
        NameMatched := FamilySim >= 0.84;
        { DeepSeek / Kimi / GLM bill the whole request at the tier its length
          falls into; the rest add up segment by segment }
        Model.TierMode := IfThen((Model.Vendor = '深度求索') or (Model.Vendor = '月之暗面')
          or (Model.Vendor = '智谱AI'), 1, 0);

        RankValue := 0;
        Rank := CellAt(RankIdx);
        ScoreCell := CellAt(ScoreIdx);
        if Rank <> '' then
          TryStrToFloat(StringReplace(Rank, ',', '', [rfReplaceAll]), RankValue);
        ScoreValue := 0;
        if ScoreCell <> '' then
          TryStrToFloat(StringReplace(ScoreCell, ',', '', [rfReplaceAll]), ScoreValue);

        Model.Name := Name;
        Model.InPrice := InVal;
        Model.OutPrice := OutVal;
        Model.CachePrice := CacheVal;
        Model.OffPeak := 1;
        Model.LineNo := Row + 1;
        Model.Note := '';

        if (ScoreValue > 0) and (ScoreValue <= 10) then
          begin
            { the pasted score is the primary estimate; the rank only nudges it
              by 15%, so a coarse 1..9 ordering cannot flatten a real gap }
            Model.Score := ScoreValue;
            if RankValue > 0 then
              Model.Score := EnsureRange(
                0.85 * ScoreValue + 0.15 * (10 - 6 * (RankValue - 1) / Max(1, Length(Rows) - 2)),
                4, 9.6);
          end
        else
          begin
            GPriorShrink := IfThen(ScoreIdx >= 0, 1.0, 0.85);
            Model.Score := QualityPrior(Name, InVal);
          end;

        if (RankValue > 0) or (ScoreValue > 0) then
          Model.Note := Format('rank=%d score=%.1f', [Round(RankValue), Model.Score]);

        Z := -1.10
          + IfThen(HasUnit, 1.55)
          + IfThen(NameMatched, 1.20)
          + IfThen(Length(Cells) >= 3, 0.70)
          + IfThen(InvariantOk, 0.75)
          + IfThen(Stat.HeaderFound, 0.80)
          + IfThen(OutVal > InVal, 0.55)
          - IfThen(InVal < 0.05, 1.10);
        Conf := Sigmoid(Z);
        Model.Confidence := Conf;

        DupIdx := -1;
        DupKey := LowerCase(StringReplace(Name, ' ', '', [rfReplaceAll]));
        for J := 0 to Merged.Count - 1 do
          if LowerCase(StringReplace(Merged[J].Name, ' ', '', [rfReplaceAll])) = DupKey then
            begin
              DupIdx := J;
              Break;
            end;
        if DupIdx >= 0 then
          begin
            Model := Merged[DupIdx];
            if InVal > Model.InPrice then
              Model.Note := Trim(Model.Note + ' 更高档=' + FormatFloat('0.##', InVal));
            Model.Confidence := Max(Model.Confidence, Conf);
            Model.InPrice := Min(Model.InPrice, InVal);
            Merged[DupIdx] := Model;
          end
        else
          Merged.Add(Model);

        Inc(Stat.AcceptedLines);
      end;

    SetLength(Result, Merged.Count);
    for I := 0 to Merged.Count - 1 do
      Result[I] := Merged[I];

    { picking the idle-window multiplier after the merge keeps the family map
      in one place: the note sentence is matched once, then applied to every
      model of that vendor }
    ApplyDiscounts(Norm, Result);

    Stat.ModelCount := Merged.Count;
    if Merged.Count > 0 then
      begin
        Conf := 0;
        for I := 0 to Merged.Count - 1 do
          Conf := Conf + Result[I].Confidence;
        Stat.MeanConfidence := Conf / Merged.Count;
      end;

    if Assigned(Log) then
      begin
        Log.Add(Format('[4] 单位 %s · 货币 %s · 表头 %s · 列映射 %s',
          [Stat.UnitText, Stat.CurrencyText, IfThen(Stat.HeaderFound, '有', '无'), Stat.ColumnMap]));
        Log.Add(Format('[5] 候选 %d 行 / 接受 %d / 丢弃 %d → %d 款模型，平均置信 %.2f',
          [Stat.CandidateLines, Stat.AcceptedLines, Stat.RejectedLines,
           Merged.Count, Stat.MeanConfidence]));
        for I := 0 to Merged.Count - 1 do
          Log.Add(Format('    %-26s %-8s 入%8.2f 出%8.2f 缓存%6.2f 分%.1f 置信%.2f %s',
            [Result[I].Name, Result[I].Vendor, Result[I].InPrice, Result[I].OutPrice,
             Result[I].CachePrice, Result[I].Score, Result[I].Confidence, Result[I].Note]));
      end;
  finally
    Merged.Free;
    Items.Free;
  end;
end;

function ParsedToInput(const Models: TLlmParsedModels;
  const Budget, WorkHours, Days, CacheHit, NightShare: Double;
  out Inp: TLlmInput): Integer;
var
  I, N: Integer;
  M: TLlmModel;
begin
  Inp := DefaultInput;
  Inp.Budget := Budget;
  Inp.WorkHours := Round(WorkHours);
  Inp.Days := Round(Days);
  Inp.CacheHit := CacheHit;
  Inp.NightShare := NightShare;

  for I := 0 to LlmMaxModels - 1 do
    begin
      Inp.Models[I].Active := False;
      Inp.Models[I].Name := '';
      Inp.Models[I].Vendor := '';
      Inp.Scores[I] := 0;
    end;

  N := Min(Length(Models), LlmMaxModels);
  for I := 0 to N - 1 do
    begin
      M := Inp.Models[I];
      M.Name := Models[I].Name;
      M.Vendor := Models[I].Vendor;
      M.Strategy := '按量阶梯';
      if Models[I].CachePrice > 0 then
        M.Strategy := '阶梯 + 缓存';
      M.TierMode := Models[I].TierMode;
      M.InTier[0].BoundK := 32;
      M.InTier[0].Price := Models[I].InPrice;
      M.InTier[1].BoundK := 128;
      M.InTier[1].Price := Models[I].InPrice * 2;
      M.InTier[2].BoundK := 0;
      M.InTier[2].Price := Models[I].InPrice * 4;
      M.OutTier[0].BoundK := 8;
      M.OutTier[0].Price := Models[I].OutPrice;
      M.OutTier[1].BoundK := 0;
      M.OutTier[1].Price := Models[I].OutPrice;
      M.CachePrice := Models[I].CachePrice;
      M.OffPeak := Models[I].OffPeak;
      M.FreeM := 0;
      M.DefaultScore := Models[I].Score;
      M.Active := True;
      Inp.Models[I] := M;
      Inp.Scores[I] := Models[I].Score;
    end;

  { the solver always names four roles; with fewer models the cheapest strong
    one is reused under a small quality penalty so the plan stays meaningful }
  if (N > 0) and (N < LlmRoles) then
    for I := N to LlmRoles - 1 do
      begin
        Inp.Models[I] := Inp.Models[I mod N];
        Inp.Scores[I] := Inp.Scores[I mod N] * 0.98;
        Inp.Models[I].Name := Inp.Models[I].Name + ' (复用)';
        Inp.Models[I].Active := True;
      end;

  Result := N;
end;

function SamplePasteText: string;
begin
  Result :=
    '以下为 2026 年 11 月国内主流大模型 API 价格与能力（元 / 百万 tokens）' + sLineBreak +
    sLineBreak +
    '| 排名 | 模型 | 厂商 | 输入价 | 输出价 | 缓存命中价 | 上下文 | 能力分 |' + sLineBreak +
    '| --- | --- | --- | --- | --- | --- | --- | --- |' + sLineBreak +
    '| 1 | Doubao-Seed-2.1-pro | 字节豆包 | 6 | 30 | 1.2 | 256K | 8.5 |' + sLineBreak +
    '| 2 | DeepSeek-V4-pro | 深度求索 | 9 | 27 | 0.9 | 128K | 8.0 |' + sLineBreak +
    '| 3 | Kimi-K3 | 月之暗面 | 6.5 | 20 | 2.0 | 256K | 8.0 |' + sLineBreak +
    '| 4 | GLM-5.3 | 智谱AI | 8 | 28 | 1.6 | 128K | 8.0 |' + sLineBreak +
    '| 5 | Qwen3.8-Max | 阿里通义 | 2.7 | 12 | 1.0 | 128K | 7.5 |' + sLineBreak +
    '| 6 | Doubao-Seed-2.1-turbo | 字节豆包 | 3 | 15 | 0.6 | 128K | 7.5 |' + sLineBreak +
    '| 7 | MiniMax-M3 | 稀宇科技 | 2.1 | 8.4 | 0.8 | 200K | 7.0 |' + sLineBreak +
    '| 8 | Hunyuan-Hy3 | 腾讯混元 | 1 | 4 | 0.25 | 128K | 6.5 |' + sLineBreak +
    '| 9 | DeepSeek-V4.1-flash | 深度求索 | 1 | 2 | 0.2 | 64K | 6.0 |' + sLineBreak +
    sLineBreak +
    '注：DeepSeek 夜间 00:30-08:30 五折；豆包缓存命中按 0.2 倍计价。';
end;

end.
