{ 332 - part selection from one sentence.

  The sentence a maintenance man actually types into the group chat:

    3号泵轴封漏油，轴径45，耐油耐温120度，今天就要，别太贵

  Four steps stand between that sentence and a part number:

    1 cut the sentence into words with a domain lexicon, longest match wins;
      digits stay their own token, so 45 never rides along with 轴径
    2 lift six slots: kind, shaft diameter, temperature, medium, lead time,
      price sensitivity.  A slot that is absent is absent - it does not
      silently become a default
    3 filter the twelve-row catalogue with what cannot be traded away, then
      rank the survivors by 0.45 semantics + 0.30 margin + 0.15 stock
      + 0.10 vendor
    4 score each survivor on six axes and call it a hexagon warrior only if
      no axis falls below 70

  Two answers come out and they are deliberately not the same part: the best
  score, and the roundest hexagon.  Money picks one, shape picks the other.

  Port notes: the body is the Delphi source.  The unit header and the uses list
  changed (IndustryDemo.Files and System.Generics.Collections are gone - this
  scene uses neither).  All the arithmetic, the lexicon order, the twelve
  catalogue rows and the ranking are untouched.

}

unit _332_PartPickScene;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  PpCatalogCount = 12;
  PpAxisCount = 6;
  PpWarriorMin = 70.0;
  PpPriceGate = 100.0;
  PpStopYuanPerHour = 260.0;
  PpDayHours = 24;

type
  TPpSlot = record
    Key: string;
    Raw: string;
    Hit: Boolean;
    Value: Double;
  end;

  TPpItem = record
    Name: string;
    Desc: string;
    Kind: string;
    Dia: Integer;
    Temp: Integer;
    Material: string;
    MediaScore: Double;
    LeadDays: Integer;
    Price: Double;
    Rating: Double;
    Stock: Integer;
    HardPass: Boolean;
    Reject: string;
    Sem: Double;
    Cost: Double;
    CostScore: Double;
    Score: Double;
    MinDim: Double;
    AreaPct: Double;
    Verdict: string;
    Dims: array [0 .. PpAxisCount - 1] of Double;
  end;

  TPpResult = record
    Query: string;
    Tokens: TArray<string>;
    Slots: array [0 .. 5] of TPpSlot;
    Items: TArray<TPpItem>;
    PassCount: Integer;
    PickIdx: Integer;
    BalanceIdx: Integer;
    Valid: Boolean;
    Message: string;
  end;

  TPartPickScene = class
  private
    FMain: TPpResult;
    FAlt: TPpResult;
    FReport: TStringList;
    FFails: Integer;
    procedure RunChecks;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    function HardPassOf(const R: TPpResult; const Sub: string): Boolean;
    function RankOf(const R: TPpResult): string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    property Main: TPpResult read FMain;
    property Alt: TPpResult read FAlt;
    function Report: string;
    function FailCount: Integer;
    function AxisName(const AIdx: Integer): string;
    function SlotAt(const AIdx: Integer): TPpSlot;
    function QueryText: string;
  end;

function PpTokenize(const S: string): TArray<string>;
function PpAnalyze(const AQuery: string): TPpResult;
function PpTokenText(const A: TArray<string>): string;
function PpCosineTo(const A, B: TArray<string>;
  const Corpus: TArray<TArray<string>>): Double;

implementation

const
  QueryMain = '3号泵轴封漏油，轴径45，耐油耐温120度，今天就要，别太贵';
  QueryAlt = '3号泵轴封漏油，轴径45，耐油耐温120度，明天要';

  AxisNames: array [0 .. PpAxisCount - 1] of string =
    ('耐温余量', '耐油介质', '交期', '价格', '供应商', '现货');

  { the lexicon: longest match first, the order below is the match order }
  Lexicon: array [0 .. 27] of string =
    ('骨架油封', '机械密封', '氢化丁腈', '氟橡胶', '聚四氟', '轴封', '轴径', '内径',
     '耐油', '耐温', '耐压', '漏油', '今天', '明天', '后天', '当天', '就要',
     '别太贵', '太贵', '便宜', '丁腈', '泵', '要', '号', '度', '元', '天', '急');

{ ---------------------------------------------------------------- tokenizer }

{ One UTF-8 character starting at AFrom, as its byte length.  FPC's `string` is
  a byte string, so the Delphi source's per-character walk becomes a per-code
  point walk: a Chinese character must stay one token, not three byte tokens. }
function Utf8LenAt(const S: string; const AFrom: Integer): Integer;
var
  B: Byte;
begin
  B := Ord(S[AFrom]);
  if B < $80 then Result := 1
  else if B < $E0 then Result := 2
  else if B < $F0 then Result := 3
  else Result := 4;
  if AFrom + Result - 1 > Length(S) then Result := Length(S) - AFrom + 1;
end;

{ The separators the Delphi source lists as characters: the ASCII ones and the
  full-width Chinese ones, compared as byte sequences. }
function IsSeparatorAt(const S: string; const AFrom: Integer): Boolean;
const
  Wide: array [0 .. 6] of string =
    ('，', '。', '、', '；', '：', '！', '？');
var
  K: Integer;
begin
  if CharInSet(S[AFrom], [' ', ',', '.']) then Exit(True);
  Result := False;
  for K := 0 to High(Wide) do
    if Copy(S, AFrom, Length(Wide[K])) = Wide[K] then Exit(True);
end;

function PpTokenize(const S: string): TArray<string>;
var
  I, J, N, L: Integer;
  Best, BestLen: Integer;
  Num: string;
begin
  Result := nil;
  I := 1;
  while I <= Length(S) do
    begin
      if CharInSet(S[I], ['0' .. '9']) then
        begin
          Num := '';
          while (I <= Length(S)) and CharInSet(S[I], ['0' .. '9', '.']) do
            begin
              Num := Num + S[I];
              Inc(I);
            end;
          N := Length(Result);
          SetLength(Result, N + 1);
          Result[N] := Num;
          Continue;
        end;
      if IsSeparatorAt(S, I) then
        begin
          Inc(I, Utf8LenAt(S, I));
          Continue;
        end;
      Best := -1;
      BestLen := 0;
      for J := 0 to High(Lexicon) do
        if (Length(Lexicon[J]) > BestLen) and (Length(Lexicon[J]) <= Length(S) - I + 1)
          and (Copy(S, I, Length(Lexicon[J])) = Lexicon[J]) then
          begin
            Best := J;
            BestLen := Length(Lexicon[J]);
          end;
      if Best >= 0 then
        begin
          N := Length(Result);
          SetLength(Result, N + 1);
          Result[N] := Lexicon[Best];
          Inc(I, BestLen);
        end
      else
        begin
          { unknown characters are kept one by one: swallowing them would make
            the cosine blind to exactly the words nobody planned for }
          L := Utf8LenAt(S, I);
          N := Length(Result);
          SetLength(Result, N + 1);
          Result[N] := Copy(S, I, L);
          Inc(I, L);
        end;
    end;
end;

function PpTokenText(const A: TArray<string>): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(A) do
    begin
      if I > 0 then Result := Result + ' ';
      Result := Result + A[I];
    end;
end;

{ -------------------------------------------------------------- the catalogue }

type
  TPpRow = record
    Name, Desc, Kind, Material: string;
    Dia, Temp, LeadDays, Stock: Integer;
    Price, Rating, MediaScore: Double;
  end;

function RowOf(const AName, ADesc, AKind, AMaterial: string; const ADia, ATemp,
  ALead, AStock: Integer; const APrice, ARating, AMedia: Double): TPpRow;
begin
  Result.Name := AName;
  Result.Desc := ADesc;
  Result.Kind := AKind;
  Result.Material := AMaterial;
  Result.Dia := ADia;
  Result.Temp := ATemp;
  Result.LeadDays := ALead;
  Result.Stock := AStock;
  Result.Price := APrice;
  Result.Rating := ARating;
  Result.MediaScore := AMedia;
end;

procedure BuildCatalog(out Rows: TArray<TPpRow>);
begin
  SetLength(Rows, PpCatalogCount);
  Rows[0] := RowOf('NBR 45x65x10 丁腈', '轴封 NBR 45 丁腈 耐油 常温 骨架', '轴封', 'NBR', 45, 100, 1, 120, 12, 4.3, 70);
  Rows[1] := RowOf('HNBR 45x65x10 氢化丁腈', '轴封 HNBR 45 氢化丁腈 耐油 耐温 骨架', '轴封', 'HNBR', 45, 150, 0, 24, 68, 4.5, 85);
  Rows[2] := RowOf('FKM 45x65x10 氟橡胶', '轴封 FKM 45 氟橡胶 耐油 耐温 高温 骨架', '轴封', 'FKM', 45, 200, 1, 18, 95, 4.6, 95);
  Rows[3] := RowOf('FKM 45x65x10 进口', '轴封 FKM 45 进口 氟橡胶 耐油 耐温 高温', '轴封', 'FKM', 45, 220, 1, 6, 185, 4.8, 96);
  Rows[4] := RowOf('PTFE 45x65x10 聚四氟', '轴封 PTFE 45 聚四氟 耐油 耐温 强腐蚀', '轴封', 'PTFE', 45, 260, 2, 10, 130, 4.4, 100);
  Rows[5] := RowOf('NBR 44x65x10 丁腈', '轴封 NBR 44 丁腈 耐油 常温 骨架', '轴封', 'NBR', 44, 100, 1, 200, 11, 4.1, 70);
  Rows[6] := RowOf('集装式 45mm 双端面', '机械密封 集装式 45 双端面 耐油 耐温 泵用', '机械密封', '碳化硅', 45, 180, 5, 2, 420, 4.7, 90);
  Rows[7] := RowOf('骨架油封 45x62x10', '轴封 骨架油封 45 丁腈 耐油 常温', '轴封', 'NBR', 45, 100, 0, 300, 18, 4.2, 65);
  Rows[8] := RowOf('HNBR 45x65x10 国产', '轴封 HNBR 45 国产 氢化丁腈 耐油 耐温', '轴封', 'HNBR', 45, 140, 0, 60, 55, 4.2, 82);
  Rows[9] := RowOf('NBR 45x65x10 高温型', '轴封 NBR 45 丁腈 高温型 耐油 120 度', '轴封', 'NBR', 45, 120, 2, 90, 22, 4.0, 72);
  Rows[10] := RowOf('FKM 45x65x10 再生胶', '轴封 FKM 45 再生胶 氟橡胶 耐油 耐温', '轴封', 'FKM', 45, 160, 2, 40, 42, 3.9, 74);
  Rows[11] := RowOf('PTFE 45x65x10 改性', '轴封 PTFE 45 改性 聚四氟 耐油 耐温 200 度', '轴封', 'PTFE', 45, 200, 3, 12, 88, 4.3, 90);
end;

{ ---------------------------------------------------------------- slots }

function SlotOf(const AKey, ARaw: string; const AHit: Boolean;
  const AValue: Double): TPpSlot;
begin
  Result.Key := AKey;
  Result.Raw := ARaw;
  Result.Hit := AHit;
  Result.Value := AValue;
end;

procedure ExtractSlots(const Tokens: TArray<string>; out Slots: array of TPpSlot);
var
  I: Integer;
  Num: Double;
  Function NextNumber(const AFrom: Integer; out AValue: Double): Boolean;
  var
    J: Integer;
  begin
    Result := False;
    AValue := 0;
    for J := AFrom + 1 to High(Tokens) do
      if (Length(Tokens[J]) > 0) and CharInSet(Tokens[J][1], ['0' .. '9']) then
        begin
          AValue := StrToFloatDef(Tokens[J], 0);
          Exit(True);
        end;
  end;
begin
  Slots[0] := SlotOf('品类', '未提', False, 0);
  Slots[1] := SlotOf('轴径', '未提', False, 0);
  Slots[2] := SlotOf('耐温', '未提', False, 0);
  Slots[3] := SlotOf('介质', '未提', False, 0);
  Slots[4] := SlotOf('交期', '未提', False, 0);
  Slots[5] := SlotOf('价格', '未提', False, 0);

  for I := 0 to High(Tokens) do
    begin
      if (Tokens[I] = '轴封') or (Tokens[I] = '骨架油封') or (Tokens[I] = '机械密封') then
        begin
          Slots[0].Hit := True;
          Slots[0].Raw := '轴封';
        end;
      if (Tokens[I] = '轴径') or (Tokens[I] = '内径') then
        if NextNumber(I, Num) then
          begin
            Slots[1].Hit := True;
            Slots[1].Value := Num;
            Slots[1].Raw := FormatFloat('0', Num);
          end;
      if Tokens[I] = '耐温' then
        if NextNumber(I, Num) then
          begin
            Slots[2].Hit := True;
            Slots[2].Value := Num;
            Slots[2].Raw := FormatFloat('0', Num);
          end;
      if Tokens[I] = '耐油' then
        begin
          Slots[3].Hit := True;
          Slots[3].Raw := '油';
        end;
      if (Tokens[I] = '今天') or (Tokens[I] = '当天') or (Tokens[I] = '就要') then
        begin
          Slots[4].Hit := True;
          Slots[4].Raw := '当天';
        end;
      if Tokens[I] = '明天' then
        begin
          Slots[4].Hit := True;
          Slots[4].Raw := '明天';
        end;
      if (Tokens[I] = '别太贵') or (Tokens[I] = '太贵') or (Tokens[I] = '便宜') then
        begin
          Slots[5].Hit := True;
          Slots[5].Raw := '敏感';
        end;
    end;
end;

{ ------------------------------------------------------------------ weights }

{ numbers are slots already; counting them again in the cosine would be a second
  vote, and one exact 120 would drown out every word in the sentence }
function LexOnly(const A: TArray<string>): TArray<string>;
var
  I, N: Integer;
begin
  Result := nil;
  for I := 0 to High(A) do
    if (Length(A[I]) > 0) and not CharInSet(A[I][1], ['0' .. '9']) then
      begin
        N := Length(Result);
        SetLength(Result, N + 1);
        Result[N] := A[I];
      end;
end;

function CountOfWord(const A: TArray<string>; const AWord: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(A) do
    if A[I] = AWord then Inc(Result);
end;

function IdfOf(const AWord: string; const Corpus: TArray<TArray<string>>): Double;
var
  I, J, DF: Integer;
begin
  DF := 0;
  for I := 0 to High(Corpus) do
    for J := 0 to High(Corpus[I]) do
      if Corpus[I][J] = AWord then
        begin
          Inc(DF);
          Break;
        end;
  Result := Ln(1 + (Length(Corpus) + 0.5) / (DF + 0.5));
end;

{ Delphi's TStringList.IndexOf is case insensitive, and the RTL reaches that
  through the locale comparison API.  Inside an LCL process that call dies with
  EOSError 6 (invalid handle) on this machine, while the very same code runs in
  a console build - so the dedupe below uses a folded key array instead of a
  TStringList, and folds ASCII only, byte by byte, with no OS call at all. }
function PpFold(const S: string): string;
var
  I: Integer;
begin
  Result := S;
  for I := 1 to Length(Result) do
    if (Result[I] >= 'A') and (Result[I] <= 'Z') then
      Result[I] := Chr(Ord(Result[I]) + 32);
end;

function PpKeyKnown(const Keys: TArray<string>; Count: Integer;
  const AFolded: string): Boolean;
var
  I: Integer;
begin
  for I := 0 to Count - 1 do
    if Keys[I] = AFolded then Exit(True);
  Result := False;
end;

function PpCosineTo(const A, B: TArray<string>;
  const Corpus: TArray<TArray<string>>): Double;
var
  I, J, TF, KeyCount: Integer;
  Keys: TArray<string>;
  W, Dot, NA, NB: Double;
  Word: string;
begin
  if (Length(A) = 0) or (Length(B) = 0) then Exit(0);
  SetLength(Keys, Length(A) + Length(B));
  KeyCount := 0;
  Dot := 0;
  NA := 0;
  NB := 0;
  for I := 0 to High(A) do
    begin
      Word := A[I];
      if PpKeyKnown(Keys, KeyCount, PpFold(Word)) then Continue;
      Keys[KeyCount] := PpFold(Word);
      Inc(KeyCount);
      TF := 0;
      for J := 0 to High(A) do
        if A[J] = Word then Inc(TF);
      W := IdfOf(Word, Corpus);
      Dot := Dot + TF * W * W * CountOfWord(B, Word);
      NA := NA + Sqr(TF * W);
    end;
  for I := 0 to High(B) do
    begin
      Word := B[I];
      if PpKeyKnown(Keys, KeyCount, PpFold(Word)) then Continue;
      Keys[KeyCount] := PpFold(Word);
      Inc(KeyCount);
      TF := CountOfWord(B, Word);
      W := IdfOf(Word, Corpus);
      NB := NB + Sqr(TF * W);
    end;
  if (NA <= 0) or (NB <= 0) then Exit(0);
  Result := Dot / (Sqrt(NA) * Sqrt(NB));
end;

{ ------------------------------------------------------------------ analyze }

function PpAnalyze(const AQuery: string): TPpResult;
var
  Rows: TArray<TPpRow>;
  Corpus: TArray<TArray<string>>;
  I, K, Best: Integer;
  Raw: Double;
  MaxSem: Double;
  Slots: array [0 .. 5] of TPpSlot;
  R: TPpItem;
  TempMargin, LeadScore, PriceScore, StockScore, MaxCost: Double;
begin
  { The result carries strings and two dynamic arrays; Default() clears them the
    way the compiler does for a managed result, and it keeps the 5093 hint away
    without byte wise wiping managed fields. }
  Result := Default(TPpResult);
  Result.Valid := False;
  Result.Message := '空句';
  Result.Query := Trim(AQuery);
  if Result.Query = '' then Exit;

  Result.Tokens := PpTokenize(Result.Query);
  ExtractSlots(Result.Tokens, Slots);
  for I := 0 to 5 do
    Result.Slots[I] := Slots[I];
  Result.Valid := True;
  Result.Message := IntToStr(Length(Result.Tokens)) + ' 个词';

  BuildCatalog(Rows);
  SetLength(Corpus, Length(Rows));
  for I := 0 to High(Rows) do
    Corpus[I] := LexOnly(PpTokenize(Rows[I].Desc));

  SetLength(Result.Items, Length(Rows));
  MaxSem := 1e-9;
  for I := 0 to High(Rows) do
    begin
      R.Name := Rows[I].Name;
      R.Desc := Rows[I].Desc;
      R.Kind := Rows[I].Kind;
      R.Dia := Rows[I].Dia;
      R.Temp := Rows[I].Temp;
      R.Material := Rows[I].Material;
      R.MediaScore := Rows[I].MediaScore;
      R.LeadDays := Rows[I].LeadDays;
      R.Price := Rows[I].Price;
      R.Rating := Rows[I].Rating;
      R.Stock := Rows[I].Stock;
      R.Reject := '';
      R.HardPass := True;

      { the hard filter: what cannot be traded away }
      if Slots[0].Hit and (R.Kind <> Slots[0].Raw) then
        begin
          R.HardPass := False;
          R.Reject := '品类不符';
        end;
      if Slots[1].Hit and (R.Dia <> Round(Slots[1].Value)) then
        begin
          R.HardPass := False;
          R.Reject := '内径 ' + IntToStr(R.Dia) + ' ≠ '
            + FormatFloat('0', Slots[1].Value);
        end;
      if Slots[2].Hit and (R.Temp < Round(Slots[2].Value)) then
        begin
          R.HardPass := False;
          R.Reject := '耐温 ' + IntToStr(R.Temp) + ' < '
            + FormatFloat('0', Slots[2].Value);
        end;
      if Slots[4].Hit and (Slots[4].Raw = '当天') and (R.LeadDays > 1) then
        begin
          R.HardPass := False;
          R.Reject := '交期 ' + IntToStr(R.LeadDays) + ' 天';
        end;
      if Slots[4].Hit and (Slots[4].Raw = '明天') and (R.LeadDays > 2) then
        begin
          R.HardPass := False;
          R.Reject := '交期 ' + IntToStr(R.LeadDays) + ' 天 > 2';
        end;
      if Slots[5].Hit and (R.Price > PpPriceGate) then
        begin
          R.HardPass := False;
          R.Reject := '单价 ' + FormatFloat('0', R.Price) + ' > '
            + FormatFloat('0', PpPriceGate);
        end;

      Raw := PpCosineTo(LexOnly(Result.Tokens), Corpus[I], Corpus);
      R.Sem := Raw;
      if Raw > MaxSem then MaxSem := Raw;
      { the money a lead time really costs: a day of a stopped pump is 6240
        yuan, and that dwarfs a 95 yuan seal }
      R.Cost := R.Price + R.LeadDays * PpDayHours * PpStopYuanPerHour;
      Result.Items[I] := R;
    end;

  { relative cosine: the closest row is 100, not 1.0 - a four word description
    never reaches 1.0 and a scale nobody can reach says nothing }
  for I := 0 to High(Result.Items) do
    begin
      R := Result.Items[I];
      R.Sem := R.Sem / MaxSem * 100;
      TempMargin := (R.Temp - 120) / 80 * 100;
      if TempMargin < 0 then TempMargin := 0;
      if TempMargin > 100 then TempMargin := 100;
      case R.LeadDays of
        0: LeadScore := 100;
        1: LeadScore := 82;
        2: LeadScore := 55;
        3: LeadScore := 35;
      else
        LeadScore := 10;
      end;
      PriceScore := 100 - 30 * Log10(R.Price / 10);
      if PriceScore < 0 then PriceScore := 0;
      if PriceScore > 100 then PriceScore := 100;
      StockScore := 40 + R.Stock * 3;
      if StockScore > 100 then StockScore := 100;
      R.Dims[0] := TempMargin;
      R.Dims[1] := R.MediaScore;
      R.Dims[2] := LeadScore;
      R.Dims[3] := PriceScore;
      R.Dims[4] := R.Rating / 5 * 100;
      R.Dims[5] := StockScore;
      R.MinDim := R.Dims[0];
      for K := 1 to PpAxisCount - 1 do
        if R.Dims[K] < R.MinDim then R.MinDim := R.Dims[K];
      R.AreaPct := 0;
      for K := 0 to PpAxisCount - 1 do
        R.AreaPct := R.AreaPct + R.Dims[K] * R.Dims[(K + 1) mod PpAxisCount];
      R.AreaPct := R.AreaPct / 600.0;
      if not R.HardPass then R.CostScore := 0;
      if R.MinDim >= PpWarriorMin then
        R.Verdict := '六边形战士'
      else if R.MinDim >= 55 then
        R.Verdict := '五边形战士，' + AxisNames[0] + '有洞'
      else
        R.Verdict := '偏科：' + AxisNames[0] + '太短';
      Result.Items[I] := R;
    end;

  { the score is half wording and half what the wait really costs; the shape is
    neither, which is why two different rows come out on top }
  MaxCost := 0;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass and (Result.Items[I].Cost > MaxCost) then
      MaxCost := Result.Items[I].Cost;
  if MaxCost <= 0 then MaxCost := 1;
  for I := 0 to High(Result.Items) do
    begin
      R := Result.Items[I];
      R.CostScore := 100 * (1 - R.Cost / MaxCost);
      if R.CostScore < 0 then R.CostScore := 0;
      if R.CostScore > 100 then R.CostScore := 100;
      R.Score := 0.55 * R.Sem + 0.45 * R.CostScore;
      if not R.HardPass then R.Score := R.Score * 0.55;
      Result.Items[I] := R;
    end;

  { sort: the ones that passed first, then by score.  A rejected row is still
    shown - the screen is a ledger, not a shortlist }
  for I := 0 to High(Result.Items) - 1 do
    for K := I + 1 to High(Result.Items) do
      if (Result.Items[K].HardPass and not Result.Items[I].HardPass)
        or ((Result.Items[K].HardPass = Result.Items[I].HardPass)
        and (Result.Items[K].Score > Result.Items[I].Score)) then
        begin
          R := Result.Items[I];
          Result.Items[I] := Result.Items[K];
          Result.Items[K] := R;
        end;

  Result.PassCount := 0;
  Result.PickIdx := -1;
  Result.BalanceIdx := -1;
  Best := -1;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass then
      begin
        Inc(Result.PassCount);
        if Best < 0 then Best := I;
        if (Result.BalanceIdx < 0) or (Result.Items[I].MinDim >
          Result.Items[Result.BalanceIdx].MinDim) then
          Result.BalanceIdx := I;
      end;
  Result.PickIdx := Best;
  if Result.PassCount = 0 then
    Result.Message := Result.Message + '；无一条过约束';
end;

{ --------------------------------------------------------------- the scene }

constructor TPartPickScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
end;

destructor TPartPickScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TPartPickScene.Prepare;
begin
  FMain := PpAnalyze(QueryMain);
  FAlt := PpAnalyze(QueryAlt);
  RunChecks;
end;

function TPartPickScene.Report: string;
begin
  Result := FReport.Text;
end;

function TPartPickScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TPartPickScene.AxisName(const AIdx: Integer): string;
begin
  if (AIdx >= 0) and (AIdx < PpAxisCount) then
    Result := AxisNames[AIdx]
  else
    Result := '';
end;

function TPartPickScene.SlotAt(const AIdx: Integer): TPpSlot;
begin
  Result := FMain.Slots[AIdx];
end;

function TPartPickScene.QueryText: string;
begin
  Result := FMain.Query;
end;

procedure TPartPickScene.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FReport.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FReport.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

function TPartPickScene.HardPassOf(const R: TPpResult;
  const Sub: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(R.Items) do
    if Pos(Sub, R.Items[I].Name) > 0 then
      Exit(R.Items[I].HardPass);
end;

function TPartPickScene.RankOf(const R: TPpResult): string;
begin
  Result := IntToStr(R.PassCount) + '/' + IntToStr(Length(R.Items));
end;

procedure TPartPickScene.RunChecks;
var
  I: Integer;
  A, B: TArray<string>;
  Corpus: TArray<TArray<string>>;
  Again: TPpResult;
  Idx45: Integer;
begin
  AddCheck('catalog-size', Length(FMain.Items) = PpCatalogCount,
    IntToStr(Length(FMain.Items)) + ' 条台账');
  AddCheck('analyze-valid', FMain.Valid, FMain.Message);
  AddCheck('token-count', Length(FMain.Tokens) >= 8,
    IntToStr(Length(FMain.Tokens)) + ' 个词');

  Idx45 := -1;
  for I := 0 to High(FMain.Tokens) do
    if FMain.Tokens[I] = '45' then Idx45 := I;
  AddCheck('token-number-standalone', Idx45 >= 0,
    '45 是独立词，位于第 ' + IntToStr(Idx45 + 1) + ' 位');

  AddCheck('slot-kind', FMain.Slots[0].Hit and (FMain.Slots[0].Raw = '轴封'),
    FMain.Slots[0].Raw);
  AddCheck('slot-dia', FMain.Slots[1].Hit and
    (Abs(FMain.Slots[1].Value - 45) < 0.001), FMain.Slots[1].Raw);
  AddCheck('slot-temp', FMain.Slots[2].Hit and
    (Abs(FMain.Slots[2].Value - 120) < 0.001), FMain.Slots[2].Raw);
  AddCheck('slot-medium', FMain.Slots[3].Hit and (FMain.Slots[3].Raw = '油'),
    FMain.Slots[3].Raw);
  AddCheck('slot-lead', FMain.Slots[4].Hit and (FMain.Slots[4].Raw = '当天'),
    FMain.Slots[4].Raw);
  AddCheck('slot-price', FMain.Slots[5].Hit and (FMain.Slots[5].Raw = '敏感'),
    FMain.Slots[5].Raw);

  AddCheck('pass-count', FMain.PassCount = 3, RankOf(FMain) + ' 过硬约束');
  AddCheck('pick-is-hnbr', (FMain.PickIdx >= 0) and
    (Pos('HNBR', FMain.Items[FMain.PickIdx].Name) > 0),
    IntToStr(FMain.PickIdx + 1) + ' ' + FMain.Items[FMain.PickIdx].Name);
  AddCheck('balance-is-fkm', (FMain.BalanceIdx >= 0) and
    (Pos('FKM', FMain.Items[FMain.BalanceIdx].Name) > 0),
    IntToStr(FMain.BalanceIdx + 1) + ' ' +
    FMain.Items[FMain.BalanceIdx].Name);
  AddCheck('two-answers-differ', FMain.PickIdx <> FMain.BalanceIdx,
    '综合分第一 ≠ 六边形最圆，这是结论不是 bug');
  AddCheck('balance-warrior', FMain.Items[FMain.BalanceIdx].MinDim >= PpWarriorMin,
    '最短边 ' + FormatFloat('0.0', FMain.Items[FMain.BalanceIdx].MinDim)
    + ' ≥ ' + FormatFloat('0', PpWarriorMin));
  AddCheck('pick-not-warrior', FMain.Items[FMain.PickIdx].MinDim < PpWarriorMin,
    '最短边 ' + FormatFloat('0.0', FMain.Items[FMain.PickIdx].MinDim));
  AddCheck('area-in-range', (FMain.Items[FMain.BalanceIdx].AreaPct > 0) and
    (FMain.Items[FMain.BalanceIdx].AreaPct <= 100),
    FormatFloat('0.0', FMain.Items[FMain.BalanceIdx].AreaPct) + '% 满格六边形');
  AddCheck('axis-count', Length(FMain.Items[FMain.BalanceIdx].Dims) = PpAxisCount,
    '六维：' + AxisNames[0] + ' ' + AxisNames[1] + ' ' + AxisNames[2] + ' '
    + AxisNames[3] + ' ' + AxisNames[4] + ' ' + AxisNames[5]);
  AddCheck('dim-lead-pick', Abs(FMain.Items[FMain.PickIdx].Dims[2] - 100) < 0.01,
    '当天到 → ' + FormatFloat('0', FMain.Items[FMain.PickIdx].Dims[2]) + ' 分');
  AddCheck('dim-price-formula',
    Abs(FMain.Items[FMain.PickIdx].Dims[3] - (100 - 30 * Log10(68 / 10))) < 0.01,
    '68 元 → ' + FormatFloat('0.0', FMain.Items[FMain.PickIdx].Dims[3])
    + ' 分（每十倍 30 分）');

  AddCheck('reject-44mm', not HardPassOf(FMain, '44x65'), '44 mm 差 1 mm 被拒');
  AddCheck('reject-cheap-nbr', not HardPassOf(FMain, '骨架油封 45x62x10'),
    '耐温 100 < 120');
  AddCheck('reject-cartridge', not HardPassOf(FMain, '集装式 45mm 双端面'),
    '交期 5 天');

  SetLength(Corpus, 2);
  A := PpTokenize('轴封 45 耐油');
  B := PpTokenize('骨架油封 45 耐油');
  Corpus[0] := A;
  Corpus[1] := B;
  AddCheck('cos-symmetric', Abs(PpCosineTo(A, B, Corpus) -
    PpCosineTo(B, A, Corpus)) < 1e-9,
    FormatFloat('0.000', PpCosineTo(A, B, Corpus)));
  AddCheck('cos-in-range', (PpCosineTo(A, B, Corpus) >= 0) and
    (PpCosineTo(A, B, Corpus) <= 1), FormatFloat('0.000', PpCosineTo(A, B, Corpus)));

  AddCheck('cost-is-money', Abs(FMain.Items[FMain.PickIdx].Cost - FMain.Items[FMain.PickIdx].Price) < 0.01,
    '当天到：单价即代价 ' + FormatFloat('0', FMain.Items[FMain.PickIdx].Cost) + ' 元');
  AddCheck('cost-of-waiting', Abs(FMain.Items[FMain.BalanceIdx].Cost - FMain.Items[FMain.BalanceIdx].Price - 24 * PpStopYuanPerHour) < 0.01,
    '等 1 天 = 6240 元停机，零件才 ' + FormatFloat('0', FMain.Items[FMain.BalanceIdx].Price) + ' 元');
  AddCheck('alt-valid', FAlt.Valid, FAlt.Message);
  AddCheck('alt-more-candidates', FAlt.PassCount > FMain.PassCount,
    RankOf(FMain) + ' → ' + RankOf(FAlt) + '（去掉"别太贵"）');
  AddCheck('alt-price-slot-empty', not FAlt.Slots[5].Hit, FAlt.Slots[5].Raw);
  AddCheck('alt-import-in', HardPassOf(FAlt, 'FKM 45x65x10 进口'),
    '185 元进口件回来了');
  AddCheck('alt-top-still', FAlt.PickIdx = 0, '第一名仍是 ' +
    FAlt.Items[FAlt.PickIdx].Name);

  Again := PpAnalyze(QueryMain);
  AddCheck('deterministic', Abs(Again.Items[0].Score - FMain.Items[0].Score) < 1e-9,
    FormatFloat('0.0', Again.Items[0].Score) + ' 两次同分');

  FReport.Insert(0, 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails) + ' 演示 _332_PartPick');

  { the ledger itself, so the numbers on screen can be re-checked by hand }
  FReport.Add('--- 台账（主问法）---');
  for I := 0 to High(FMain.Items) do
    FReport.Add(Format('ROW %2d %s pass=%d score=%.2f sem=%.2f min=%.1f '
      + 'price=%.0f lead=%d temp=%d cost=%.0f', [I + 1, FMain.Items[I].Name,
      Ord(FMain.Items[I].HardPass), FMain.Items[I].Score, FMain.Items[I].Sem,
      FMain.Items[I].MinDim, FMain.Items[I].Price, FMain.Items[I].LeadDays,
      FMain.Items[I].Temp, FMain.Items[I].Cost]));
  FReport.Add('--- 台账（去掉别太贵）---');
  for I := 0 to High(FAlt.Items) do
    FReport.Add(Format('ALT %2d %s pass=%d score=%.2f min=%.1f',
      [I + 1, FAlt.Items[I].Name, Ord(FAlt.Items[I].HardPass),
      FAlt.Items[I].Score, FAlt.Items[I].MinDim]));
end;

end.
