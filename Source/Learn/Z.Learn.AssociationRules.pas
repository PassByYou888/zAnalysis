{
  Association rule mining for small retail baskets.
  Apriori-style support counting with deterministic enumeration for itemsets
  up to size 3.  The demo uses integer item ids so the unit stays independent
  of any particular catalogue or text encoding.
}
unit Z.Learn.AssociationRules;
{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes, Z.Core;

type
  TARMItemArray = array of Integer;
  TARMDoubleArray = array of Double;
  TARMTransactions = array of TARMItemArray;

  TARMRule = record
    Antecedent: TARMItemArray;
    Consequent: TARMItemArray;
    Support: Double;
    Confidence: Double;
    Lift: Double;
  end;

  TARMRules = array of TARMRule;

  TAprioriConfig = record
    MinSupport: Double;
    MaxItemsetSize: Integer;
    MinConfidence: Double;
    MinLift: Double;
    MaxRules: Integer;
  end;

function DefaultAprioriConfig: TAprioriConfig;
function MineAssociationRules(const Transactions: TARMTransactions;
  const ItemCount: Integer; const Config: TAprioriConfig;
  out Rules: TARMRules): Integer;
function RecommendItems(const Transactions: TARMTransactions;
  const ItemCount: Integer; const Basket: TARMItemArray;
  const Rules: TARMRules; const MaxSuggestions: Integer;
  out Items: TARMItemArray; out Scores: TARMDoubleArray): Integer;
function RuleText(const Rule: TARMRule; const ItemNames: array of string): string;

implementation

type
  TItemsetRec = record
    Items: TARMItemArray;
    Count: Integer;
  end;

  TItemsetRecs = array of TItemsetRec;

function DefaultAprioriConfig: TAprioriConfig;
begin
  Result.MinSupport := 0.035;
  Result.MaxItemsetSize := 3;
  Result.MinConfidence := 0.55;
  Result.MinLift := 1.15;
  Result.MaxRules := 80;
end;

function SortedUnique(const A: TARMItemArray): TARMItemArray;
var
  I, J, T, N: Integer;
begin
  Result := Copy(A);
  N := Length(Result);
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Result[J] < Result[I] then
        begin
          T := Result[I];
          Result[I] := Result[J];
          Result[J] := T;
        end;
  J := 0;
  for I := 0 to N - 1 do
    if (J = 0) or (Result[I] <> Result[J - 1]) then
      begin
        Result[J] := Result[I];
        Inc(J);
      end;
  SetLength(Result, J);
end;

function SameItems(const A, B: TARMItemArray): Boolean;
var
  I: Integer;
begin
  Result := Length(A) = Length(B);
  if not Result then Exit;
  for I := 0 to High(A) do
    if A[I] <> B[I] then Exit(False);
end;

function ContainsAll(const T, Sub: TARMItemArray): Boolean;
var
  I, J: Integer;
  Found: Boolean;
begin
  for I := 0 to High(Sub) do
    begin
      Found := False;
      for J := 0 to High(T) do
        if T[J] = Sub[I] then
          begin
            Found := True;
            Break;
          end;
      if not Found then Exit(False);
    end;
  Result := True;
end;

function CountSupport(const Transactions: TARMTransactions;
  const Items: TARMItemArray): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(Transactions) do
    if ContainsAll(Transactions[I], Items) then Inc(Result);
end;

function AddItemset(var List: TItemsetRecs; const Items: TARMItemArray;
  const Count: Integer): Integer;
begin
  Result := Length(List);
  SetLength(List, Result + 1);
  List[Result].Items := Copy(Items);
  List[Result].Count := Count;
end;

function FindItemsetSupport(const List: TItemsetRecs;
  const Items: TARMItemArray): Integer;
var
  I: Integer;
begin
  for I := 0 to High(List) do
    if SameItems(List[I].Items, Items) then Exit(List[I].Count);
  Result := 0;
end;

function RuleText(const Rule: TARMRule; const ItemNames: array of string): string;
var
  I: Integer;
  function ItemLabel(const Idx: Integer): string;
  begin
    if (Idx >= 0) and (Idx < Length(ItemNames)) then
        Result := ItemNames[Idx]
    else
        Result := 'item' + IntToStr(Idx);
  end;

begin
  Result := '';
  for I := 0 to High(Rule.Antecedent) do
    begin
      if Result <> '' then Result := Result + ' + ';
      Result := Result + ItemLabel(Rule.Antecedent[I]);
    end;
  Result := Result + ' -> ';
  for I := 0 to High(Rule.Consequent) do
    begin
      if I > 0 then Result := Result + ' + ';
      Result := Result + ItemLabel(Rule.Consequent[I]);
    end;
end;

function MineAssociationRules(const Transactions: TARMTransactions;
  const ItemCount: Integer; const Config: TAprioriConfig;
  out Rules: TARMRules): Integer;
var
  Norm: TARMTransactions;
  Singletons: TItemsetRecs;
  Freq: TItemsetRecs;
  Counts: TARMItemArray;
  N, MinCount, I, J, K, S, Idx, ConSupport, SetSupport, AntSupport: Integer;
  Cand: TARMItemArray;
  Conf, Lift, Support: Double;
  Added: Integer;
  Rule: TARMRule;
  function RuleStrength(const X: TARMRule): Double;
  begin
    Result := X.Lift * X.Support * X.Confidence;
  end;
  procedure InsertRule(const R: TARMRule);
  var
    P: Integer;
    Tmp: TARMRule;
  begin
    if Config.MaxRules <= 0 then Exit;
    if Length(Rules) < Config.MaxRules then
      begin
        SetLength(Rules, Length(Rules) + 1);
        P := High(Rules);
        Rules[P] := R;
      end
    else
      begin
        P := High(Rules);
        if RuleStrength(R) <= RuleStrength(Rules[P]) then Exit;
        Rules[P] := R;
      end;
    while P > 0 do
      begin
        if RuleStrength(Rules[P - 1]) >= RuleStrength(Rules[P]) then Break;
        Tmp := Rules[P];
        Rules[P] := Rules[P - 1];
        Rules[P - 1] := Tmp;
        Dec(P);
      end;
  end;

begin
  SetLength(Rules, 0);
  N := Length(Transactions);
  if (N = 0) or (ItemCount <= 0) then Exit(0);
  SetLength(Norm, N);
  for I := 0 to N - 1 do
      Norm[I] := SortedUnique(Transactions[I]);
  MinCount := Ceil(Config.MinSupport * N);
  if MinCount < 1 then MinCount := 1;
  SetLength(Counts, ItemCount);
  for I := 0 to ItemCount - 1 do Counts[I] := 0;
  for I := 0 to N - 1 do
    for J := 0 to High(Norm[I]) do
      begin
        Idx := Norm[I][J];
        if (Idx >= 0) and (Idx < ItemCount) then Inc(Counts[Idx]);
      end;
  SetLength(Singletons, 0);
  SetLength(Freq, 0);
  for I := 0 to ItemCount - 1 do
    if Counts[I] >= MinCount then
      begin
        SetLength(Cand, 1);
        Cand[0] := I;
        AddItemset(Singletons, Cand, Counts[I]);
        AddItemset(Freq, Cand, Counts[I]);
      end;
  for I := 0 to High(Singletons) - 1 do
    for J := I + 1 to High(Singletons) do
      begin
        Cand := [Singletons[I].Items[0], Singletons[J].Items[0]];
        SetSupport := CountSupport(Norm, Cand);
        if SetSupport >= MinCount then AddItemset(Freq, Cand, SetSupport);
      end;
  if Config.MaxItemsetSize >= 3 then
    for I := 0 to High(Singletons) - 2 do
      for J := I + 1 to High(Singletons) - 1 do
        for K := J + 1 to High(Singletons) do
          begin
            Cand := [Singletons[I].Items[0], Singletons[J].Items[0],
              Singletons[K].Items[0]];
            SetSupport := CountSupport(Norm, Cand);
            if SetSupport >= MinCount then AddItemset(Freq, Cand, SetSupport);
          end;
  for S := 0 to High(Freq) do
    begin
      if Length(Freq[S].Items) < 2 then Continue;
      SetSupport := Freq[S].Count;
      Support := SetSupport / N;
      for K := 0 to High(Freq[S].Items) do
        begin
          SetLength(Cand, Length(Freq[S].Items) - 1);
          Added := 0;
          for I := 0 to High(Freq[S].Items) do
            if I <> K then
              begin
                Cand[Added] := Freq[S].Items[I];
                Inc(Added);
              end;
          AntSupport := FindItemsetSupport(Freq, Cand);
          if AntSupport <= 0 then Continue;
          ConSupport := Counts[Freq[S].Items[K]];
          if ConSupport <= 0 then Continue;
          Conf := SetSupport / AntSupport;
          Lift := Conf / (ConSupport / N);
          if (Conf + 1.0E-12 < Config.MinConfidence) or
            (Lift + 1.0E-12 < Config.MinLift) then Continue;
          Rule.Antecedent := Cand;
          SetLength(Rule.Consequent, 1);
          Rule.Consequent[0] := Freq[S].Items[K];
          Rule.Support := Support;
          Rule.Confidence := Conf;
          Rule.Lift := Lift;
          InsertRule(Rule);
        end;
    end;
  Result := Length(Rules);
end;

function RecommendItems(const Transactions: TARMTransactions;
  const ItemCount: Integer; const Basket: TARMItemArray;
  const Rules: TARMRules; const MaxSuggestions: Integer;
  out Items: TARMItemArray; out Scores: TARMDoubleArray): Integer;
var
  I, J, K: Integer;
  InBasket: Boolean;
  Order: TARMItemArray;
  ScoreById: TARMDoubleArray;
  TmpItem: Integer;
begin
  SetLength(Items, 0);
  SetLength(Scores, 0);
  if (Length(Rules) = 0) or (Length(Basket) = 0) then Exit(0);
  SetLength(ScoreById, ItemCount);
  for I := 0 to ItemCount - 1 do ScoreById[I] := 0;
  for I := 0 to High(Rules) do
    begin
      if not ContainsAll(Basket, Rules[I].Antecedent) then Continue;
      if Length(Rules[I].Consequent) <> 1 then Continue;
      K := Rules[I].Consequent[0];
      if (K < 0) or (K >= ItemCount) then Continue;
      InBasket := False;
      for J := 0 to High(Basket) do
        if Basket[J] = K then
          begin
            InBasket := True;
            Break;
          end;
      if InBasket then Continue;
      ScoreById[K] := ScoreById[K] + Rules[I].Confidence * Rules[I].Lift *
        Rules[I].Support;
    end;
  SetLength(Order, ItemCount);
  for I := 0 to ItemCount - 1 do Order[I] := I;
  for I := 0 to ItemCount - 2 do
    for J := I + 1 to ItemCount - 1 do
      if ScoreById[Order[J]] > ScoreById[Order[I]] then
        begin
          TmpItem := Order[I];
          Order[I] := Order[J];
          Order[J] := TmpItem;
        end;
  for I := 0 to ItemCount - 1 do
    if (ScoreById[Order[I]] > 0) and (Length(Items) < MaxSuggestions) then
      begin
        SetLength(Items, Length(Items) + 1);
        Items[High(Items)] := Order[I];
        SetLength(Scores, Length(Scores) + 1);
        Scores[High(Scores)] := ScoreById[Order[I]];
      end;
  Result := Length(Items);
end;

end.
