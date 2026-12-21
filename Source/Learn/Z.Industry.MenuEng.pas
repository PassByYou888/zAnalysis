{ Z.Industry.MenuEng - menu engineering on twelve dishes, and the two readings that
  disagree.

  The restaurant problem: the standard menu engineering grid plots units sold
  against gross margin percent and labels four quadrants - star, plowhorse,
  puzzle, dog. It is taught everywhere and it is read wrong almost everywhere,
  because a percentage is not money. Steamed rice sells nine thousand bowls at an
  eighty percent margin, so the grid calls it a star; it contributes 2.16 wan a
  month. The boiled fish is called a dog - it sells 2600 at 58.6 percent - and it
  is the single largest margin line in the menu at 8.84 wan.

  What this unit does:
    1. build the twelve row menu with cost, price and monthly units
    2. compute margin percent and margin money, and the two medians that split
       the grid
    3. classify the four quadrants, then measure how much money each quadrant
       actually carries
    4. rank by percent and by money, because the two rankings disagree
    5. price test one plowhorse two ways - two yuan on the price against two
       yuan off the cost - and show that the same two yuan is worth 4.3 times
       more when it comes off the cost

  The menu is a declared sample: twelve dishes, every number printed on screen. }

unit Z.Industry.MenuEng;

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Core;

type
  TMnQuad = (mqStar, mqPlow, mqPuzzle, mqDog);

  TMnDish = record
    No: Integer;
    Name: string;
    Cost, Price, Units: Double;
    MarginPct: Double;     { (price - cost) / price * 100 }
    MarginYuan: Double;    { (price - cost) * units }
    ShareUnitsPct: Double;
    ShareMarginPct: Double;
    Quad: TMnQuad;
    RankPct: Integer;      { 1 = highest margin percent }
    RankYuan: Integer;     { 1 = highest margin money }
  end;

  TMnResult = record
    Dishes: array [0 .. 11] of TMnDish;
    UnitsAll, RevenueAll, MarginAll, PctAll: Double;
    UnitsMedian, PctMedian: Double;
    CountStar, CountPlow, CountPuzzle, CountDog: Integer;
    QuadYuan: array [TMnQuad] of Double;
    QuadSharePct: array [TMnQuad] of Double;
    ByYuan: array [0 .. 11] of Integer;
    ByPct: array [0 .. 11] of Integer;
    RiceIdx, FishIdx, PlowIdx: Integer;
    { the price test on one plowhorse }
    PlowPriceUp, PlowCostDown, PlowUnitsCut: Double;
    MarginAfterPriceUp, MarginAfterCostDown: Double;
    GainPriceUp, GainCostDown, GainRatio: Double;
    Valid: Boolean;
    Message: string;
  end;

const
  MnDishCount = 12;
  MnQuadName: array [TMnQuad] of string = ('明星', '耕马', '谜题', '瘦狗');
  MnPriceUpYuan = 2.0;
  MnCostDownYuan = 2.0;
  MnPriceElasticity = 0.06;   { six percent of the volume walks away per two yuan }

function MnQuadText(const Q: TMnQuad): string;
function MnAnalyze: TMnResult;

implementation

function MnQuadText(const Q: TMnQuad): string;
begin
  Result := MnQuadName[Q];
end;

function MedianOf(const Values: array of Double): Double;
var
  Tmp: array of Double;
  I, J, N: Integer;
  T: Double;
begin
  N := Length(Values);
  SetLength(Tmp, N);
  for I := 0 to N - 1 do
    Tmp[I] := Values[I];
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Tmp[J] < Tmp[I] then
        begin
          T := Tmp[I];
          Tmp[I] := Tmp[J];
          Tmp[J] := T;
        end;
  if N = 0 then
    Result := 0
  else if Odd(N) then
    Result := Tmp[N div 2]
  else
    Result := (Tmp[N div 2 - 1] + Tmp[N div 2]) / 2;
end;

{ twelve dishes, one month. Cost is food cost only; the rent and the labour sit
  outside the menu on purpose, because menu engineering asks which dish earns
  its place, not whether the restaurant is profitable }
function MnAnalyze: TMnResult;
var
  I, J, T, K: Integer;
  Names: array [0 .. 11] of string;
  Costs, Prices, Units, Pcts: array [0 .. 11] of Double;
  Q: TMnQuad;
begin
  Result := Default(TMnResult);
  Result.Valid := False;

  Names[0] := '毛血旺';
  Names[1] := '水煮鱼';
  Names[2] := '宫保鸡丁';
  Names[3] := '麻婆豆腐';
  Names[4] := '干锅花菜';
  Names[5] := '土豆丝';
  Names[6] := '番茄炒蛋';
  Names[7] := '回锅肉';
  Names[8] := '蒜香排骨';
  Names[9] := '干煸豆角';
  Names[10] := '米饭';
  Names[11] := '可乐';

  Costs[0] := 18.5; Prices[0] := 42; Units[0] := 3200;
  Costs[1] := 24.0; Prices[1] := 58; Units[1] := 2600;
  Costs[2] := 9.8; Prices[2] := 26; Units[2] := 4100;
  Costs[3] := 4.2; Prices[3] := 18; Units[3] := 4800;
  Costs[4] := 7.5; Prices[4] := 28; Units[4] := 2900;
  Costs[5] := 2.6; Prices[5] := 12; Units[5] := 3600;
  Costs[6] := 4.4; Prices[6] := 16; Units[6] := 2200;
  Costs[7] := 11.2; Prices[7] := 32; Units[7] := 2400;
  Costs[8] := 22.0; Prices[8] := 46; Units[8] := 900;
  Costs[9] := 6.8; Prices[9] := 24; Units[9] := 1500;
  Costs[10] := 0.6; Prices[10] := 3; Units[10] := 9000;
  Costs[11] := 1.2; Prices[11] := 6; Units[11] := 2700;

  Result.UnitsAll := 0;
  Result.RevenueAll := 0;
  Result.MarginAll := 0;
  for I := 0 to 11 do
    begin
      Result.Dishes[I] := Default(TMnDish);
      Result.Dishes[I].No := I + 1;
      Result.Dishes[I].Name := Names[I];
      Result.Dishes[I].Cost := Costs[I];
      Result.Dishes[I].Price := Prices[I];
      Result.Dishes[I].Units := Units[I];
      if Prices[I] > 0 then
        Result.Dishes[I].MarginPct := (Prices[I] - Costs[I]) / Prices[I] * 100
      else
        Result.Dishes[I].MarginPct := 0;
      Result.Dishes[I].MarginYuan := (Prices[I] - Costs[I]) * Units[I];
      Pcts[I] := Result.Dishes[I].MarginPct;
      Result.UnitsAll := Result.UnitsAll + Units[I];
      Result.RevenueAll := Result.RevenueAll + Prices[I] * Units[I];
      Result.MarginAll := Result.MarginAll + Result.Dishes[I].MarginYuan;
    end;
  if Result.RevenueAll > 0 then
    Result.PctAll := Result.MarginAll / Result.RevenueAll * 100
  else
    Result.PctAll := 0;

  for I := 0 to 11 do
    begin
      Result.Dishes[I].ShareUnitsPct := Result.Dishes[I].Units / Result.UnitsAll * 100;
      Result.Dishes[I].ShareMarginPct := Result.Dishes[I].MarginYuan / Result.MarginAll * 100;
    end;

  { the two medians: everything above both is a star, and so on }
  Result.UnitsMedian := MedianOf(Units);
  Result.PctMedian := MedianOf(Pcts);

  for I := 0 to 11 do
    if (Result.Dishes[I].Units >= Result.UnitsMedian)
      and (Result.Dishes[I].MarginPct >= Result.PctMedian) then
      Result.Dishes[I].Quad := mqStar
    else if Result.Dishes[I].Units >= Result.UnitsMedian then
      Result.Dishes[I].Quad := mqPlow
    else if Result.Dishes[I].MarginPct >= Result.PctMedian then
      Result.Dishes[I].Quad := mqPuzzle
    else
      Result.Dishes[I].Quad := mqDog;

  Result.CountStar := 0;
  Result.CountPlow := 0;
  Result.CountPuzzle := 0;
  Result.CountDog := 0;
  for Q := Low(TMnQuad) to High(TMnQuad) do
    begin
      Result.QuadYuan[Q] := 0;
      Result.QuadSharePct[Q] := 0;
    end;
  for I := 0 to 11 do
    begin
      Result.QuadYuan[Result.Dishes[I].Quad] := Result.QuadYuan[Result.Dishes[I].Quad]
        + Result.Dishes[I].MarginYuan;
      case Result.Dishes[I].Quad of
        mqStar: Inc(Result.CountStar);
        mqPlow: Inc(Result.CountPlow);
        mqPuzzle: Inc(Result.CountPuzzle);
        mqDog: Inc(Result.CountDog);
      end;
    end;
  for Q := Low(TMnQuad) to High(TMnQuad) do
    if Result.MarginAll > 0 then
      Result.QuadSharePct[Q] := Result.QuadYuan[Q] / Result.MarginAll * 100;

  { two rankings, same twelve rows }
  for I := 0 to 11 do
    begin
      Result.ByYuan[I] := I;
      Result.ByPct[I] := I;
    end;
  for I := 0 to 10 do
    for J := I + 1 to 11 do
      begin
        if Result.Dishes[Result.ByYuan[J]].MarginYuan
          > Result.Dishes[Result.ByYuan[I]].MarginYuan then
          begin
            T := Result.ByYuan[I];
            Result.ByYuan[I] := Result.ByYuan[J];
            Result.ByYuan[J] := T;
          end;
        { strict compare keeps the tie in menu order: rice and cola are both at
          eighty percent, and rice is the one a reader will look for }
        if Result.Dishes[Result.ByPct[J]].MarginPct
          > Result.Dishes[Result.ByPct[I]].MarginPct then
          begin
            T := Result.ByPct[I];
            Result.ByPct[I] := Result.ByPct[J];
            Result.ByPct[J] := T;
          end;
      end;
  for I := 0 to 11 do
    begin
      Result.Dishes[Result.ByYuan[I]].RankYuan := I + 1;
      Result.Dishes[Result.ByPct[I]].RankPct := I + 1;
    end;

  { the two rows that make the point: the percentage star that earns little and
    the money leader that the grid calls a dog }
  Result.RiceIdx := 10;
  Result.FishIdx := 1;
  Result.PlowIdx := 0;

  { the price test: two yuan on the price, which costs six percent of the units,
    against two yuan off the cost, which costs nothing }
  K := Result.PlowIdx;
  Result.PlowPriceUp := Result.Dishes[K].Price + MnPriceUpYuan;
  Result.PlowUnitsCut := Result.Dishes[K].Units * (1 - MnPriceElasticity);
  Result.PlowCostDown := Result.Dishes[K].Cost - MnCostDownYuan;
  Result.MarginAfterPriceUp := (Result.PlowPriceUp - Result.Dishes[K].Cost)
    * Result.PlowUnitsCut;
  Result.MarginAfterCostDown := (Result.Dishes[K].Price - Result.PlowCostDown)
    * Result.Dishes[K].Units;
  Result.GainPriceUp := Result.MarginAfterPriceUp - Result.Dishes[K].MarginYuan;
  Result.GainCostDown := Result.MarginAfterCostDown - Result.Dishes[K].MarginYuan;
  if Result.GainPriceUp <> 0 then
    Result.GainRatio := Result.GainCostDown / Result.GainPriceUp
  else
    Result.GainRatio := 0;

  Result.Valid := True;
  Result.Message := 'ok';
end;

end.
