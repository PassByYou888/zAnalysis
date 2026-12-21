{ Z.Industry.CustomsDoc - four trade documents, one consistency board.

  The export problem: before a container is released the declaration, the
  commercial invoice, the packing list and the bill of lading have to agree on
  six fields. A single transposed digit in the value, or a net weight copied
  from the gross weight, buys a customs query, a re-filing fee, a storage bill
  and a missed sailing.

  What this unit does:
    1. read four key-value documents into six normalised fields. Chinese and
       English keys, units and thousand separators all arrive as free text:
       'Total Value: USD 41,820.00' has to become 41820
    2. compare them field by field into a 6 x 4 board: not applicable, agree,
       note, block
    3. apply the rule that no single document can answer: gross minus net must
       equal the packaging weight, which is the carton count times a per-carton
       allowance
    4. price the failure: re-filing, storage and the customer penalty for a
       missed sailing
    5. a six axis quality read of the paper set (value, count, weight, code,
       description, clock), because a shipment is released on its weakest field,
       not on its average

  The four documents below are one declared sample shipment, every value at the
  source of the screen. Nothing here is a live customs feed. }

unit Z.Industry.CustomsDoc;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core;

type
  TCDStrArray = array of string;

  { not applicable / agree / note / block }
  TCDState = (csNA, csOK, csNote, csBlock);

  TCDDoc = record
    Title: string;
    Body: string;
    Has: array [0 .. 5] of Boolean;     { does this document carry the field }
    Raw: array [0 .. 5] of string;      { the value as printed }
    Norm: array [0 .. 5] of string;     { the comparable form }
    Num: array [0 .. 5] of Double;      { numeric form where it applies }
  end;

  TCDCell = record
    State: TCDState;
    Raw: string;
  end;

  TCDFinding = record
    FieldIdx: Integer;
    State: TCDState;
    Text: string;
  end;

  TCDResult = record
    Docs: array [0 .. 3] of TCDDoc;
    Cells: array [0 .. 5] of array [0 .. 3] of TCDCell;
    Findings: array of TCDFinding;
    BlockCount, NoteCount, OkCount, NaCount: Integer;
    CellChecked, CellTotal: Integer;
    Dims: array [0 .. 5] of Double;
    AreaPct: Double;
    MinDim: Double;
    Verdict: string;
    FixYuan, StorageYuan, PenaltyYuan, MoneyYuan: Double;
    HoursLeft, HoursNeed, MissDays: Double;
    Valid: Boolean;
    Message: string;
  end;

const
  CdFieldName: array [0 .. 5] of string =
    ('品名', '金额', '件数', '毛重', '净重', 'HS编码');

  CdDocName: array [0 .. 3] of string =
    ('报关单', '发票', '装箱单', '提单');

  { six axes in drawing order, clockwise from the top }
  CdAxisName: array [0 .. 5] of string =
    ('金额', '数量', '重量', '编码', '品名', '时效');

  CdHexFull = 2.5980762;
  CdWarriorMin = 80.0;
  CdGoodMin = 60.0;

  { the money, all of it stated: re-filing, five days of storage on two
    containers, and seven days late on the contract }
  CdFixYuan = 200.0;
  CdStoragePerDay = 85.0;
  CdDemurragePerDay = 130.0;
  CdContainers = 2;
  CdDelayDays = 5.0;
  CdMissDays = 7.0;
  CdPenaltyPctDay = 0.5;
  CdRateCny = 7.2;
  CdContractUsd = 41820.0;

  { clock: six hours to cut-off, the agent needs three to send a corrected
    declaration back }
  CdHoursLeft = 6.0;
  CdHoursNeed = 3.0;

  { packaging allowance per carton, used by the gross-minus-net rule }
  CdPackKgPerCarton = 2.5;

function CdDocBody(const Index: Integer): string;
function CdDocTitle(const Index: Integer): string;
function CdParseDoc(const ATitle, ABody: string): TCDDoc;
function CdFieldCount(const D: TCDDoc): Integer;
function CdStateText(const S: TCDState): string;
function CdAnalyze: TCDResult;

implementation

function CdDocTitle(const Index: Integer): string;
begin
  if (Index >= 0) and (Index <= 3) then
    Result := CdDocName[Index]
  else
    Result := '';
end;

{ four documents for one shipment of 128 cartons of stainless flanges. The
  defects are the two that actually cost money: a transposed digit in the value
  and a net weight copied from the gross weight, plus one that only matters for
  classification: the packing list drops the material. }
function CdDocBody(const Index: Integer): string;
begin
  case Index of
    0:
      Result :=
        '报关单 5301202600118' + sLineBreak +
        '品名：不锈钢法兰 DN50 PN16' + sLineBreak +
        'HS编码：7307211000' + sLineBreak +
        '件数：128箱' + sLineBreak +
        '毛重：2860 KG' + sLineBreak +
        '净重：2540 KG' + sLineBreak +
        '总价：USD 42180.00' + sLineBreak +
        '成交方式：FOB 上海';
    1:
      Result :=
        'COMMERCIAL INVOICE CI-2601-17' + sLineBreak +
        'Description: Stainless Steel Flange DN50 PN16' + sLineBreak +
        'HS Code: 7307211000' + sLineBreak +
        'Quantity: 128 CTNS' + sLineBreak +
        'N.W.: 2540 KGS' + sLineBreak +
        'G.W.: 2860 KGS' + sLineBreak +
        'Total Value: USD 41,820.00' + sLineBreak +
        'Terms: FOB SHANGHAI';
    2:
      Result :=
        'PACKING LIST PL-2601-17' + sLineBreak +
        'Description: Flange DN50 PN16' + sLineBreak +
        'Cartons: 128' + sLineBreak +
        'G.W.: 2860 KGS' + sLineBreak +
        'N.W.: 2860 KGS' + sLineBreak +
        'Meas.: 12.6 CBM';
    3:
      Result :=
        'BILL OF LADING SH26010345' + sLineBreak +
        'Description: STAINLESS STEEL FLANGE DN50 PN16' + sLineBreak +
        'Packages: 128 CTNS' + sLineBreak +
        'G.W.: 2860 KGS' + sLineBreak +
        'Vessel: XIN SHANGHAI V.2601E' + sLineBreak +
        'ETD: 2026-11-30';
  else
    Result := '';
  end;
end;

{ ---------- text normalisation ---------- }

{ key form: lower case, no spaces, dots, colons or dashes, so 'G.W.' and 'gw'
  and 'Gross Weight' can be one alias table }
function CdKeyNorm(const S: string): string;
var
  I: Integer;
  C: Char;
begin
  Result := '';
  for I := 1 to Length(S) do
    begin
      C := S[I];
      if (C = ' ') or (C = '.') or (C = ':') or (C = '，') or (C = '-') then
        Continue;
      if (C >= 'A') and (C <= 'Z') then
        C := Chr(Ord(C) + 32);
      Result := Result + C;
    end;
end;

function CdFieldOfKey(const Key: string): Integer;
var
  N: string;
begin
  N := CdKeyNorm(Key);
  Result := -1;
  if (N = '品名') or (N = 'description') or (N = 'goods') or (N = 'commodity') then
    Result := 0
  else if (N = '总价') or (N = '金额') or (N = 'totalvalue') or (N = 'amount')
    or (N = 'total') then
    Result := 1
  else if (N = '件数') or (N = '数量') or (N = 'quantity') or (N = 'packages')
    or (N = 'cartons') then
    Result := 2
  else if (N = '毛重') or (N = 'gw') or (N = 'grossweight') then
    Result := 3
  else if (N = '净重') or (N = 'nw') or (N = 'netweight') then
    Result := 4
  else if (N = 'hs编码') or (N = 'hscode') or (N = 'hs') then
    Result := 5;
end;

{ every digit, the first dot, nothing else: 'USD 41,820.00' becomes 41820.00 and
  '2860 KG' becomes 2860. A thousands separator is a printing habit, not a value }
function CdNumOf(const S: string): Double;
var
  I, Dot: Integer;
  C: Char;
  Buf: string;
  Code: Integer;
begin
  Buf := '';
  Dot := 0;
  for I := 1 to Length(S) do
    begin
      C := S[I];
      if (C >= '0') and (C <= '9') then
        Buf := Buf + C
      else if (C = '.') and (Dot = 0) then
        begin
          Buf := Buf + C;
          Dot := 1;
        end;
    end;
  Result := 0;
  if Buf <> '' then
    Val(Buf, Result, Code);
end;

function CdDigitsOf(const S: string): string;
var
  I: Integer;
  C: Char;
begin
  Result := '';
  for I := 1 to Length(S) do
    begin
      C := S[I];
      if (C >= '0') and (C <= '9') then
        Result := Result + C;
    end;
end;

{ one comparable form for the description: material and noun are mapped to a
  single token so '不锈钢法兰' and 'Stainless Steel Flange' are the same thing.
  A missing material word then shows up as a missing token, not as a foreign
  value, which is the difference between a note and a block }
function CdDescNorm(const S: string): string;
var
  T: string;
  I: Integer;
  Out1: string;
  LastSpace: Boolean;
begin
  T := LowerCase(S);
  T := StringReplace(T, '不锈钢', ' ss ', [rfReplaceAll]);
  T := StringReplace(T, '法兰', ' flange ', [rfReplaceAll]);
  T := StringReplace(T, 'stainless steel', 'ss', [rfReplaceAll]);
  T := StringReplace(T, 'stainlesssteel', 'ss', [rfReplaceAll]);
  T := StringReplace(T, #9, ' ', [rfReplaceAll]);
  Out1 := '';
  LastSpace := True;
  for I := 1 to Length(T) do
    if T[I] = ' ' then
      begin
        if not LastSpace then
          Out1 := Out1 + ' ';
        LastSpace := True;
      end
    else
      begin
        Out1 := Out1 + T[I];
        LastSpace := False;
      end;
  Result := Trim(Out1);
end;

{ ---------- parse ---------- }

function CdParseDoc(const ATitle, ABody: string): TCDDoc;
var
  Lines: TStringList;
  I, F, P: Integer;
  L, K, V: string;
begin
  Result := Default(TCDDoc);
  Result.Title := ATitle;
  Result.Body := ABody;
  Lines := TStringList.Create;
  try
    Lines.Text := ABody;
    for I := 0 to Lines.Count - 1 do
      begin
        L := Trim(Lines[I]);
        if L = '' then
          Continue;
        { the first colon wins; a Chinese colon and an ASCII one are the same
          separator }
        P := Pos('：', L);
        if P <= 0 then
          P := Pos(':', L);
        if P <= 0 then
          Continue;
        K := Trim(Copy(L, 1, P - 1));
        V := Trim(Copy(L, P + 1, MaxInt));
        F := CdFieldOfKey(K);
        if F < 0 then
          Continue;
        if V = '' then
          Continue;
        Result.Has[F] := True;
        Result.Raw[F] := V;
        if F = 0 then
          Result.Norm[F] := CdDescNorm(V)
        else if F = 5 then
          Result.Norm[F] := CdDigitsOf(V)
        else
          begin
            Result.Num[F] := CdNumOf(V);
            if F = 1 then
              Result.Norm[F] := FormatFloat('0.00', Result.Num[F])
            else
              Result.Norm[F] := FormatFloat('0', Result.Num[F]);
          end;
      end;
  finally
    Lines.Free;
  end;
end;

function CdFieldCount(const D: TCDDoc): Integer;
var
  F: Integer;
begin
  Result := 0;
  for F := 0 to 5 do
    if D.Has[F] then
      Inc(Result);
end;

function CdStateText(const S: TCDState): string;
begin
  case S of
    csNA: Result := '不适用';
    csOK: Result := '一致';
    csNote: Result := '提示';
    csBlock: Result := '阻断';
  else
    Result := '';
  end;
end;

{ ---------- compare ---------- }

function CdCompare(const F: Integer; const A, B: TCDDoc): TCDState;
var
  S1, S2: string;
begin
  if F = 0 then
    begin
      S1 := A.Norm[0];
      S2 := B.Norm[0];
      if S1 = S2 then
        Exit(csOK);
      if (S1 = '') or (S2 = '') then
        Exit(csNote);
      { one description contains the other: a word is missing, not a value }
      if (Pos(S1, S2) > 0) or (Pos(S2, S1) > 0) then
        Exit(csNote);
      Exit(csBlock);
    end;
  if F = 5 then
    begin
      if A.Norm[5] = B.Norm[5] then
        Exit(csOK)
      else
        Exit(csBlock);
    end;
  if F = 1 then
    begin
      if Abs(A.Num[F] - B.Num[F]) <= 0.011 then
        Exit(csOK)
      else
        Exit(csBlock);
    end;
  if Abs(A.Num[F] - B.Num[F]) <= 0.5 then
    Exit(csOK)
  else
    Exit(csBlock);
end;

{ the worst state in one field's row: not applicable cells are skipped, agree is
  the floor, note outranks agree, block outranks everything. One blocked cell
  sinks the whole axis, which is exactly how the customs officer reads it }
function CdRowWorst(const R: TCDResult; const F: Integer): TCDState;
var
  J: Integer;
  S: TCDState;
  Rank, Worst: Integer;
begin
  Worst := 0;
  S := csNA;
  for J := 0 to 3 do
    begin
      case R.Cells[F][J].State of
        csOK: Rank := 1;
        csNote: Rank := 2;
        csBlock: Rank := 3;
      else
        Rank := 0;
      end;
      if Rank > Worst then
        begin
          Worst := Rank;
          S := R.Cells[F][J].State;
        end;
    end;
  Result := S;
end;

{ ---------- whole board ---------- }

function CdAnalyze: TCDResult;
var
  I, J, F, B: Integer;
  PackKg, Gross, Net: Double;
  RowIdx: Integer;
  Blocks, Notes: Integer;
  Worst: Double;
  Sum, Area: Double;
  Edge: array [0 .. 5] of Double;
  WeakIdx: Integer;
  RowTxt: string;
begin
  Result := Default(TCDResult);
  Result.Valid := False;
  Result.CellTotal := 24;

  for I := 0 to 3 do
    Result.Docs[I] := CdParseDoc(CdDocName[I], CdDocBody(I));

  { the base document is the declaration, but a field the declaration does not
    carry falls back to the first document that does }
  for F := 0 to 5 do
    begin
      B := -1;
      for J := 0 to 3 do
        if Result.Docs[J].Has[F] then
          begin
            B := J;
            Break;
          end;
      for J := 0 to 3 do
        begin
          Result.Cells[F][J] := Default(TCDCell);
          Result.Cells[F][J].Raw := Result.Docs[J].Raw[F];
          if not Result.Docs[J].Has[F] then
            Result.Cells[F][J].State := csNA
          else if B < 0 then
            Result.Cells[F][J].State := csOK
          else
            Result.Cells[F][J].State := CdCompare(F, Result.Docs[B], Result.Docs[J]);
        end;
    end;

  { the rule no single document can answer: gross minus net has to be the
    packaging weight. A packing list that copies the gross weight into the net
    weight column claims zero packaging for 128 cartons }
  for J := 0 to 3 do
    if Result.Docs[J].Has[3] and Result.Docs[J].Has[4] and Result.Docs[J].Has[2] then
      begin
        Gross := Result.Docs[J].Num[3];
        Net := Result.Docs[J].Num[4];
        PackKg := Result.Docs[J].Num[2] * CdPackKgPerCarton;
        if Abs((Gross - Net) - PackKg) > 5 then
          Result.Cells[4][J].State := csBlock;
      end;

  Result.OkCount := 0;
  Result.NoteCount := 0;
  Result.BlockCount := 0;
  Result.NaCount := 0;
  for F := 0 to 5 do
    for J := 0 to 3 do
      case Result.Cells[F][J].State of
        csOK: Inc(Result.OkCount);
        csNote: Inc(Result.NoteCount);
        csBlock: Inc(Result.BlockCount);
        csNA: Inc(Result.NaCount);
      end;
  Result.CellChecked := Result.CellTotal - Result.NaCount;

  { findings: one per field that has anything to say, blocks first }
  SetLength(Result.Findings, 0);
  for F := 0 to 5 do
    begin
      Blocks := 0;
      Notes := 0;
      for J := 0 to 3 do
        if Result.Cells[F][J].State = csBlock then
          Inc(Blocks)
        else if Result.Cells[F][J].State = csNote then
          Inc(Notes);
      if (Blocks = 0) and (Notes = 0) then
        Continue;
      SetLength(Result.Findings, Length(Result.Findings) + 1);
      Result.Findings[High(Result.Findings)].FieldIdx := F;
      if Blocks > 0 then
        Result.Findings[High(Result.Findings)].State := csBlock
      else
        Result.Findings[High(Result.Findings)].State := csNote;

      { the sentence names the offending document and carries the numbers }
      RowTxt := '';
      for J := 0 to 3 do
        if (Result.Cells[F][J].State = csBlock) or (Result.Cells[F][J].State = csNote) then
          begin
            if RowTxt <> '' then
              RowTxt := RowTxt + ' / ';
            RowTxt := RowTxt + CdDocName[J] + ' ' + Result.Cells[F][J].Raw;
          end;

      case F of
        0:
          RowTxt := RowTxt + '：缺材质词，HS 7307.21 只对"不锈钢制"成立，归类无依据';
        1:
          RowTxt := RowTxt + '：两位数字颠倒，差 '
            + FormatFloat('0.00', Abs(Result.Docs[0].Num[1] - Result.Docs[1].Num[1]))
            + ' 美元，低报嫌疑，海关必查';
        4:
          RowTxt := RowTxt + '：净重与毛重相同，'
            + FormatFloat('0', Result.Docs[2].Num[2]) + ' 箱包装重量为 0（应 '
            + FormatFloat('0', Result.Docs[2].Num[2] * CdPackKgPerCarton) + ' kg），物理不成立';
        5:
          RowTxt := RowTxt + '：10 位编码不一致，归类冲突';
      else
        RowTxt := RowTxt + '：与基准单据不一致';
      end;
      Result.Findings[High(Result.Findings)].Text := RowTxt;
    end;

  { six axis read: each axis is the worst state of the field it stands for, so
    one blocked cell is a deep notch in the shape rather than one point lost in
    an average. The clock is the only axis no document can carry }
  for F := 0 to 5 do
    begin
      RowIdx := 0;
      case F of
        0: RowIdx := 1;   { value    -> 金额 row }
        1: RowIdx := 2;   { count    -> 件数 row }
        2: RowIdx := 4;   { weight   -> 净重 row: the net weight is the defect }
        3: RowIdx := 5;   { code     -> HS row }
        4: RowIdx := 0;   { description -> 品名 row }
      else
        RowIdx := -1;     { clock }
      end;
      if RowIdx < 0 then
        begin
          if CdHoursNeed > 0 then
            Result.Dims[F] := Min(100.0, 100.0 * CdHoursLeft / (2.0 * CdHoursNeed))
          else
            Result.Dims[F] := 100;
        end
      else
        case CdRowWorst(Result, RowIdx) of
          csBlock: Result.Dims[F] := 20;
          csNote: Result.Dims[F] := 60;
        else
          Result.Dims[F] := 100;
        end;
      if Result.Dims[F] < 0 then
        Result.Dims[F] := 0;
    end;

  for I := 0 to 5 do
    Edge[I] := Result.Dims[I];
  Area := 0;
  for I := 0 to 5 do
    Area := Area + Edge[I] * Edge[(I + 1) mod 6];
  Area := 0.5 * Sin(Pi / 3) * Area;
  Result.AreaPct := Area / (CdHexFull * Sqr(100)) * 100;

  Sum := 0;
  Worst := 101;
  WeakIdx := 0;
  for I := 0 to 5 do
    begin
      Sum := Sum + Edge[I];
      if Edge[I] < Worst then
        begin
          Worst := Edge[I];
          WeakIdx := I;
        end;
    end;
  Result.MinDim := Worst;

  if Result.BlockCount = 0 then
    begin
      if Result.NoteCount = 0 then
        Result.Verdict := '一次放行（单据六边形全绿）'
      else
        Result.Verdict := '可放行，须补注（' + IntToStr(Result.NoteCount) + ' 处提示）';
    end
  else
    Result.Verdict := '卡单（' + IntToStr(Result.BlockCount) + ' 处阻断，短板：'
      + CdAxisName[WeakIdx] + ' ' + FormatFloat('0', Worst) + '）';

  Result.FixYuan := CdFixYuan;
  Result.StorageYuan := CdContainers * (CdStoragePerDay + CdDemurragePerDay) * CdDelayDays;
  Result.PenaltyYuan := CdContractUsd * (CdPenaltyPctDay / 100) * CdMissDays * CdRateCny;
  Result.MoneyYuan := Result.FixYuan + Result.StorageYuan + Result.PenaltyYuan;

  Result.HoursLeft := CdHoursLeft;
  Result.HoursNeed := CdHoursNeed;
  Result.MissDays := CdMissDays;

  Result.Valid := True;
  Result.Message := 'ok';
end;

end.
