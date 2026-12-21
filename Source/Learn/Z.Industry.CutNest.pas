unit Z.Industry.CutNest;

{
  343 - one dimensional strip nesting.

  A roll is CnRollWidthCm wide and as long as it needs to be. Garment panels
  come in twelve types; a layout packs them into shelves (rows) whose height
  is fixed by the tallest panel in that row. Two greedy orders are compared:
  widest first and longest first. The area account says the roll could be
  used perfectly; the shelf rule never reaches it.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math;

const
  CnLayCount = 12;
  CnRollWidthCm = 150.0;
  CnClothPricePerM2 = 28.0;
  CnSetupCostYuan = 45.0;
  CnOrderWidth = 0;
  CnOrderLength = 1;

type
  TCnItem = record
    Name: string;
    WidthCm: Double;
    LengthCm: Double;
    Qty: Integer;
    AreaCm2: Double;
  end;

  TCnPiece = record
    ItemIdx: Integer;
    W: Double;
    L: Double;
  end;

  TCnRow = record
    Height: Double;
    UsedW: Double;
    Pieces: TArray<TCnPiece>;
  end;

  TCnPlan = record
    Name: string;
    UsedLengthCm: Double;
    UtilPct: Double;
    WasteAreaCm2: Double;
    WasteYuan: Double;
    RowList: TArray<TCnRow>;
    Valid: Boolean;
    Message: string;
  end;

  TCnResult = record
    Items: TArray<TCnItem>;
    TotalAreaCm2: Double;
    TotalPieces: Integer;
    IdealLengthCm: Double;
    IdealPullMeters: Double;
    PlanWidth: TCnPlan;
    PlanLength: TCnPlan;
    BestName: string;
    SaveLengthCm: Double;
    SaveAreaCm2: Double;
    SaveYuan: Double;
    Valid: Boolean;
    Message: string;
  end;

function CnItemName(I: Integer): string;
function CnItems: TArray<TCnItem>;
function CnPack(const Items: TArray<TCnItem>; Order: Integer): TCnPlan;
function CnAnalyze: TCnResult;

implementation

var
  CnNames: array[0..CnLayCount - 1] of string;
  CnWidths: array[0..CnLayCount - 1] of Double;
  CnLengths: array[0..CnLayCount - 1] of Double;
  CnQtys: array[0..CnLayCount - 1] of Integer;
  CnInited: Boolean = False;

procedure InitTables;
begin
  if CnInited then
    Exit;
  CnNames[0] := '大身';   CnWidths[0] := 140; CnLengths[0] := 70;  CnQtys[0] := 3;
  CnNames[1] := '袖子';   CnWidths[1] := 120; CnLengths[1] := 55;  CnQtys[1] := 4;
  CnNames[2] := '下摆';   CnWidths[2] := 110; CnLengths[2] := 45;  CnQtys[2] := 5;
  CnNames[3] := '裙片';   CnWidths[3] := 100; CnLengths[3] := 60;  CnQtys[3] := 4;
  CnNames[4] := '衬里';   CnWidths[4] := 90;  CnLengths[4] := 80;  CnQtys[4] := 3;
  CnNames[5] := '内袋';   CnWidths[5] := 80;  CnLengths[5] := 50;  CnQtys[5] := 5;
  CnNames[6] := '腰带';   CnWidths[6] := 70;  CnLengths[6] := 100; CnQtys[6] := 4;
  CnNames[7] := '口袋';   CnWidths[7] := 60;  CnLengths[7] := 40;  CnQtys[7] := 6;
  CnNames[8] := '领片';   CnWidths[8] := 50;  CnLengths[8] := 30;  CnQtys[8] := 8;
  CnNames[9] := '袖口';   CnWidths[9] := 45;  CnLengths[9] := 90;  CnQtys[9] := 3;
  CnNames[10] := '包边';  CnWidths[10] := 35; CnLengths[10] := 60; CnQtys[10] := 6;
  CnNames[11] := '样板';  CnWidths[11] := 30; CnLengths[11] := 25; CnQtys[11] := 10;
  CnInited := True;
end;

function CnItemName(I: Integer): string;
begin
  InitTables;
  if (I >= 0) and (I < CnLayCount) then
    Result := CnNames[I]
  else
    Result := '';
end;

function CnItems: TArray<TCnItem>;
var
  I: Integer;
begin
  InitTables;
  SetLength(Result, CnLayCount);
  for I := 0 to CnLayCount - 1 do
    begin
      Result[I].Name := CnNames[I];
      Result[I].WidthCm := CnWidths[I];
      Result[I].LengthCm := CnLengths[I];
      Result[I].Qty := CnQtys[I];
      Result[I].AreaCm2 := CnWidths[I] * CnLengths[I];
    end;
end;

function PieceKey(const P: TCnPiece; const Items: TArray<TCnItem>;
  Order: Integer): Double;
begin
  if Order = CnOrderLength then
    Result := P.L
  else
    Result := P.W;
end;

function CnPack(const Items: TArray<TCnItem>; Order: Integer): TCnPlan;
var
  Pieces: TArray<TCnPiece>;
  I, J, N, K, R, Count: Integer;
  TotalArea, UsedLength: Double;
  Tmp: TCnPiece;
  Placed: Boolean;
begin
  Result.Name := '';
  Result.UsedLengthCm := 0;
  Result.UtilPct := 0;
  Result.WasteAreaCm2 := 0;
  Result.WasteYuan := 0;
  Result.Valid := False;
  Result.Message := '';
  SetLength(Result.RowList, 0);

  N := 0;
  for I := 0 to High(Items) do
    Inc(N, Items[I].Qty);
  SetLength(Pieces, N);
  K := 0;
  for I := 0 to High(Items) do
    for J := 1 to Items[I].Qty do
      begin
        Pieces[K].ItemIdx := I;
        Pieces[K].W := Items[I].WidthCm;
        Pieces[K].L := Items[I].LengthCm;
        Inc(K);
      end;

  { stable insertion sort, descending by the chosen key }
  for I := 1 to N - 1 do
    begin
      Tmp := Pieces[I];
      J := I;
      while J > 0 do
        begin
          if PieceKey(Pieces[J - 1], Items, Order) + 1e-9 < PieceKey(Tmp, Items, Order) then
            begin
              Pieces[J] := Pieces[J - 1];
              Dec(J);
            end
          else
            Break;
        end;
      Pieces[J] := Tmp;
    end;

  SetLength(Result.RowList, 0);
  Count := 0;
  for I := 0 to N - 1 do
    begin
      Placed := False;
      for R := 0 to Count - 1 do
        if (Result.RowList[R].UsedW + Pieces[I].W <= CnRollWidthCm + 1e-9) and
           (Result.RowList[R].Height + 1e-9 >= Pieces[I].L) then
          begin
            Result.RowList[R].UsedW := Result.RowList[R].UsedW + Pieces[I].W;
            K := Length(Result.RowList[R].Pieces);
            SetLength(Result.RowList[R].Pieces, K + 1);
            Result.RowList[R].Pieces[K] := Pieces[I];
            Placed := True;
            Break;
          end;
      if not Placed then
        begin
          SetLength(Result.RowList, Count + 1);
          Result.RowList[Count].Height := Pieces[I].L;
          Result.RowList[Count].UsedW := Pieces[I].W;
          SetLength(Result.RowList[Count].Pieces, 1);
          Result.RowList[Count].Pieces[0] := Pieces[I];
          Inc(Count);
        end;
    end;

  UsedLength := 0;
  TotalArea := 0;
  for I := 0 to High(Items) do
    TotalArea := TotalArea + Items[I].AreaCm2 * Items[I].Qty;
  for R := 0 to Count - 1 do
    UsedLength := UsedLength + Result.RowList[R].Height;

  if Order = CnOrderLength then
    Result.Name := '按长度降序（先放最长的）'
  else
    Result.Name := '按宽度降序（先放最宽的）';
  Result.UsedLengthCm := UsedLength;
  if UsedLength <= 0 then
    begin
      Result.Message := 'empty layout';
      Exit;
    end;
  Result.UtilPct := TotalArea / (CnRollWidthCm * UsedLength) * 100.0;
  Result.WasteAreaCm2 := CnRollWidthCm * UsedLength - TotalArea;
  if Result.WasteAreaCm2 < 0 then
    Result.WasteAreaCm2 := 0;
  Result.WasteYuan := Result.WasteAreaCm2 / 10000.0 * CnClothPricePerM2;
  Result.Valid := True;
  Result.Message := IntToStr(Count) + ' 行';
end;

function CnAnalyze: TCnResult;
var
  I: Integer;
begin
  Result.Valid := False;
  SetLength(Result.Items, CnLayCount);
  Result.Items := CnItems;
  Result.TotalAreaCm2 := 0;
  Result.TotalPieces := 0;
  for I := 0 to CnLayCount - 1 do
    begin
      Result.TotalAreaCm2 := Result.TotalAreaCm2 + Result.Items[I].AreaCm2 * Result.Items[I].Qty;
      Inc(Result.TotalPieces, Result.Items[I].Qty);
    end;
  Result.IdealLengthCm := Result.TotalAreaCm2 / CnRollWidthCm;
  Result.IdealPullMeters := Result.TotalAreaCm2 / 10000.0;

  Result.PlanWidth := CnPack(Result.Items, CnOrderWidth);
  Result.PlanLength := CnPack(Result.Items, CnOrderLength);

  if Result.PlanLength.UsedLengthCm <= Result.PlanWidth.UsedLengthCm then
    Result.BestName := Result.PlanLength.Name
  else
    Result.BestName := Result.PlanWidth.Name;

  Result.SaveLengthCm := Abs(Result.PlanWidth.UsedLengthCm - Result.PlanLength.UsedLengthCm);
  Result.SaveAreaCm2 := Result.SaveLengthCm * CnRollWidthCm;
  Result.SaveYuan := Result.SaveAreaCm2 / 10000.0 * CnClothPricePerM2;

  Result.Valid := Result.PlanWidth.Valid and Result.PlanLength.Valid;
  if Result.Valid then
    Result.Message := 'ok'
  else
    Result.Message := Result.PlanWidth.Message + ' / ' + Result.PlanLength.Message;
end;

initialization
  InitTables;

end.
