{

  336 - menu engineering on twelve dishes (own implementation, no shared UI unit).

  Ported from S:\Industry_Demo\_336_MenuEng\_336_MenuScene.pas.

  The standard grid plots units against margin percent and names four quadrants.
  It is read wrong almost everywhere, because a percentage is not money: rice
  sells nine thousand bowls at eighty percent and earns 2.16 wan, while the
  boiled fish at 58.6 percent earns 8.84 wan and is filed under "dog".  The
  quadrant that carries the most money is the one the textbook says to drop.

  Then the two yuan test on one plowhorse: two yuan on the price loses six
  percent of the volume and gains 1,504; two yuan off the cost gains 6,400.

  Port notes:
    * console safe - no LCL unit, so the numbers can be re-derived headless;
    * the medians and both rankings are hand written sorts: `TStringList.Sort`
      and anything locale aware is forbidden inside an LCL process;
    * `TDish` carries a string, so `Dish()` returns a copy;
    * `Array [TQuad] of ...` needs the enum to be dense, which it is. }

unit _336_MenuScene;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TQuad = (qStar, qPlow, qPuzzle, qDog);

  TDish = record
    No: Integer;
    Name: string;
    Cost, Price, Units: Double;
    Pct: Double;
    Yuan: Double;
    Quad: TQuad;
    RankPct: Integer;
    RankYuan: Integer;
  end;

  TMenuScene = class
  private
    FDishes: array [0 .. 11] of TDish;
    FUnitsAll, FRevenueAll, FMarginAll, FPctAll: Double;
    FUnitsMedian, FPctMedian: Double;
    FCount: array [TQuad] of Integer;
    FQuadYuan, FQuadShare: array [TQuad] of Double;
    FByYuan: array [0 .. 11] of Integer;
    FByPct: array [0 .. 11] of Integer;
    FRice, FFish, FPlow: Integer;
    FGainPrice, FGainCost, FRatio, FUnitsCut: Double;
    FValid: Boolean;
    FMessage: string;
    FLog: TStringList;
    FFail: Integer;
    procedure Build;
    procedure Rank;
    procedure PriceTest;
    procedure Check(const AName: string; const AOk: Boolean; const ADetail: string);
    procedure Near(const AName: string; const AValue, AExpect, ATol: Double;
      const ADetail: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Dish(const AIndex: Integer): TDish;
    function ByYuan(const ARank: Integer): Integer;
    function ByPct(const ARank: Integer): Integer;
    function QuadYuan(const AQuad: TQuad): Double;
    function QuadShare(const AQuad: TQuad): Double;
    function CountOf(const AQuad: TQuad): Integer;
    function QuadName(const AQuad: TQuad): string;
    function BiggestQuad: TQuad;
    function Report: string;
    property UnitsAll: Double read FUnitsAll;
    property RevenueAll: Double read FRevenueAll;
    property MarginAll: Double read FMarginAll;
    property PctAll: Double read FPctAll;
    property UnitsMedian: Double read FUnitsMedian;
    property PctMedian: Double read FPctMedian;
    property RiceIdx: Integer read FRice;
    property FishIdx: Integer read FFish;
    property PlowIdx: Integer read FPlow;
    property GainPrice: Double read FGainPrice;
    property GainCost: Double read FGainCost;
    property GainRatio: Double read FRatio;
    property UnitsCut: Double read FUnitsCut;
    property FailCount: Integer read FFail;
  end;

implementation

const
  DishNames: array [0 .. 11] of string = ('毛血旺', '水煮鱼', '宫保鸡丁', '麻婆豆腐',
    '干锅花菜', '土豆丝', '番茄炒蛋', '回锅肉', '蒜香排骨', '干煸豆角', '米饭', '可乐');
  DishCost: array [0 .. 11] of Double = (18.5, 24.0, 9.8, 4.2, 7.5, 2.6, 4.4, 11.2,
    22.0, 6.8, 0.6, 1.2);
  DishPrice: array [0 .. 11] of Double = (42, 58, 26, 18, 28, 12, 16, 32, 46, 24,
    3, 6);
  DishUnits: array [0 .. 11] of Double = (3200, 2600, 4100, 4800, 2900, 3600, 2200,
    2400, 900, 1500, 9000, 2700);

function MedianOf(const A: array of Double): Double;
var
  Tmp: array of Double;
  I, J, N: Integer;
  T: Double;
begin
  N := Length(A);
  SetLength(Tmp, N);
  for I := 0 to N - 1 do Tmp[I] := A[I];
  { an exchange sort on a copy: the caller's array keeps its order, and no
    library sort is involved }
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Tmp[J] < Tmp[I] then
        begin
          T := Tmp[I]; Tmp[I] := Tmp[J]; Tmp[J] := T;
        end;
  if N = 0 then Result := 0
  else if Odd(N) then Result := Tmp[N div 2]
  else Result := (Tmp[N div 2 - 1] + Tmp[N div 2]) / 2;
end;

constructor TMenuScene.Create;
begin
  inherited Create;
  FLog := TStringList.Create;
end;

destructor TMenuScene.Destroy;
begin
  FLog.Free;
  inherited Destroy;
end;

function TMenuScene.QuadName(const AQuad: TQuad): string;
const
  N: array [TQuad] of string = ('明星', '耕马', '谜题', '瘦狗');
begin
  Result := N[AQuad];
end;

procedure TMenuScene.Build;
var
  I: Integer;
  Units, Pcts: array [0 .. 11] of Double;
begin
  FUnitsAll := 0; FRevenueAll := 0; FMarginAll := 0;
  for I := 0 to 11 do
    begin
      FDishes[I].No := I + 1;
      FDishes[I].Name := DishNames[I];
      FDishes[I].Cost := DishCost[I];
      FDishes[I].Price := DishPrice[I];
      FDishes[I].Units := DishUnits[I];
      if FDishes[I].Price > 0 then
        FDishes[I].Pct := (FDishes[I].Price - FDishes[I].Cost) / FDishes[I].Price * 100
      else
        FDishes[I].Pct := 0;
      FDishes[I].Yuan := (FDishes[I].Price - FDishes[I].Cost) * FDishes[I].Units;
      Units[I] := FDishes[I].Units;
      Pcts[I] := FDishes[I].Pct;
      FUnitsAll := FUnitsAll + FDishes[I].Units;
      FRevenueAll := FRevenueAll + FDishes[I].Price * FDishes[I].Units;
      FMarginAll := FMarginAll + FDishes[I].Yuan;
    end;
  if FRevenueAll > 0 then FPctAll := FMarginAll / FRevenueAll * 100 else FPctAll := 0;
  FUnitsMedian := MedianOf(Units);
  FPctMedian := MedianOf(Pcts);

  for I := 0 to 3 do
    begin
      FCount[TQuad(I)] := 0;
      FQuadYuan[TQuad(I)] := 0;
      FQuadShare[TQuad(I)] := 0;
    end;
  { the split is by the two medians, and a dish sitting exactly on a median
    counts as above it - that is what makes 4+2+2+4 }
  for I := 0 to 11 do
    begin
      if (FDishes[I].Units >= FUnitsMedian) and (FDishes[I].Pct >= FPctMedian) then
        FDishes[I].Quad := qStar
      else if FDishes[I].Units >= FUnitsMedian then
        FDishes[I].Quad := qPlow
      else if FDishes[I].Pct >= FPctMedian then
        FDishes[I].Quad := qPuzzle
      else
        FDishes[I].Quad := qDog;
      Inc(FCount[FDishes[I].Quad]);
      FQuadYuan[FDishes[I].Quad] := FQuadYuan[FDishes[I].Quad] + FDishes[I].Yuan;
    end;
  for I := 0 to 3 do
    if FMarginAll > 0 then
      FQuadShare[TQuad(I)] := FQuadYuan[TQuad(I)] / FMarginAll * 100;

  FRice := 10;
  FFish := 1;
  FPlow := 0;   { 毛血旺, the plowhorse the price test rides on }
end;

procedure TMenuScene.Rank;
var
  I, J, R, Best, T: Integer;
  Used: array [0 .. 11] of Boolean;
begin
  for I := 0 to 11 do Used[I] := False;
  for R := 1 to 12 do
    begin
      Best := -1;
      for I := 0 to 11 do
        if not Used[I] and ((Best < 0) or (FDishes[I].Yuan > FDishes[Best].Yuan)) then
          Best := I;
      Used[Best] := True;
      FByYuan[R - 1] := Best;
      FDishes[Best].RankYuan := R;
    end;
  for I := 0 to 11 do Used[I] := False;
  for R := 1 to 12 do
    begin
      Best := -1;
      for I := 0 to 11 do
        if not Used[I] and ((Best < 0) or (FDishes[I].Pct > FDishes[Best].Pct)) then
          Best := I;
      Used[Best] := True;
      FByPct[R - 1] := Best;
      FDishes[Best].RankPct := R;
    end;
  { stable tie-break: keep the printed numbers stable across runs }
  for I := 0 to 10 do
    for J := I + 1 to 11 do
      if (Abs(FDishes[FByYuan[J]].Yuan - FDishes[FByYuan[I]].Yuan) < 0.001)
        and (FByYuan[J] < FByYuan[I]) then
        begin
          T := FByYuan[I]; FByYuan[I] := FByYuan[J]; FByYuan[J] := T;
        end;
  for R := 0 to 11 do FDishes[FByYuan[R]].RankYuan := R + 1;
end;

procedure TMenuScene.PriceTest;
var
  D: TDish;
  Base: Double;
begin
  { the whole test is on one dish, and both sides start from the same base }
  D := FDishes[FPlow];
  Base := D.Yuan;
  FUnitsCut := D.Units * (1 - 0.06);
  FGainPrice := (D.Price + 2 - D.Cost) * FUnitsCut - Base;
  FGainCost := (D.Price - (D.Cost - 2)) * D.Units - Base;
  if FGainPrice <> 0 then FRatio := FGainCost / FGainPrice else FRatio := 0;
end;

procedure TMenuScene.Check(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FLog.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FLog.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFail);
    end;
end;

procedure TMenuScene.Near(const AName: string; const AValue, AExpect, ATol: Double;
  const ADetail: string);
begin
  Check(AName, Abs(AValue - AExpect) <= ATol,
    Format('%s = %.2f (expect %.2f)', [ADetail, AValue, AExpect]));
end;

procedure TMenuScene.Prepare;
var
  QuadSum: Double;
  Q: TQuad;
  Second: TMenuScene;
begin
  Build;
  Rank;
  PriceTest;
  FValid := (FUnitsAll > 0) and (FMarginAll > 0) and (FCount[qStar] = 4)
    and (FCount[qPlow] = 2) and (FCount[qPuzzle] = 2) and (FCount[qDog] = 4);
  if FValid then FMessage := '12 道菜，4+2+2+4，毛利 54.70 万' else FMessage := '数据不完整';

  Check('dish-count', Length(FDishes) = 12, '12 道菜');
  Near('units-all', FUnitsAll, 39900, 0.5, '月销合计');
  Near('revenue-all', FRevenueAll, 835200, 1, '营收');
  Near('margin-all', FMarginAll, 546950, 1, '毛利额');
  Near('pct-all', FPctAll, 65.49, 0.02, '综合毛利率');
  Near('units-median', FUnitsMedian, 2800, 0.5, '销量中位数');
  Near('pct-median', FPctMedian, 72.083, 0.01, '毛利率中位数');

  Check('count-star', FCount[qStar] = 4, IntToStr(FCount[qStar]) + ' 道明星');
  Check('count-plow', FCount[qPlow] = 2, IntToStr(FCount[qPlow]) + ' 道耕马');
  Check('count-puzzle', FCount[qPuzzle] = 2, IntToStr(FCount[qPuzzle]) + ' 道谜题');
  Check('count-dog', FCount[qDog] = 4, IntToStr(FCount[qDog]) + ' 道瘦狗');
  Check('quads-add-up', FCount[qStar] + FCount[qPlow] + FCount[qPuzzle]
    + FCount[qDog] = 12, '4+2+2+4 = 12');

  QuadSum := 0;
  for Q := Low(TQuad) to High(TQuad) do QuadSum := QuadSum + FQuadYuan[Q];
  Near('quad-yuan-sum', QuadSum, FMarginAll, 0.5, '四象限加总');

  Near('star-yuan', FQuadYuan[qStar], 181130, 1, '明星');
  Near('plow-yuan', FQuadYuan[qPlow], 141620, 1, '耕马');
  Near('puzzle-yuan', FQuadYuan[qPuzzle], 38480, 1, '谜题');
  Near('dog-yuan', FQuadYuan[qDog], 185720, 1, '瘦狗');
  Near('dog-share', FQuadShare[qDog], 33.95, 0.02, '瘦狗占比');
  Check('dog-beats-star', FQuadYuan[qDog] > FQuadYuan[qStar],
    Format('瘦狗比明星多 %.0f 元', [FQuadYuan[qDog] - FQuadYuan[qStar]]));

  Near('rice-pct', FDishes[FRice].Pct, 80.0, 0.01, '米饭毛利率');
  Near('rice-yuan', FDishes[FRice].Yuan, 21600, 0.5, '米饭毛利额');
  Check('rice-rank-pct', FDishes[FRice].RankPct = 1, '米饭毛利率排第 1');
  Check('rice-rank-yuan', FDishes[FRice].RankYuan = 11,
    '米饭毛利额排第 ' + IntToStr(FDishes[FRice].RankYuan));

  Near('fish-yuan', FDishes[FFish].Yuan, 88400, 0.5, '水煮鱼毛利额');
  Check('fish-is-dog', FDishes[FFish].Quad = qDog, '水煮鱼判为瘦狗');
  Check('fish-rank-yuan', FDishes[FFish].RankYuan = 1, '水煮鱼毛利额排第 1');
  Near('fish-pct', FDishes[FFish].Pct, 58.62, 0.01, '水煮鱼毛利率');
  Check('fish-rank-pct-late', FDishes[FFish].RankPct >= 10,
    '水煮鱼毛利率排第 ' + IntToStr(FDishes[FFish].RankPct));

  Near('gain-price-up', FGainPrice, 1504, 1, '涨价 2 元的增量');
  Near('gain-cost-down', FGainCost, 6400, 1, '降本 2 元的增量');
  Near('gain-ratio', FRatio, 4.255, 0.02, '同样 2 元的倍差');
  Near('units-cut', FUnitsCut, 3008, 0.5, '涨价后剩多少份');

  { a second instance has to produce the same order: the ranking has a tie-break
    and it must not depend on instance state }
  Second := TMenuScene.Create;
  try
    Second.Build;
    Second.Rank;
    Check('deterministic', (Second.ByYuan(0) = FByYuan[0])
      and (Abs(Second.MarginAll - FMarginAll) < 1e-9),
      Format('%.0f 元两次同值', [Second.MarginAll]));
  finally
    Second.Free;
  end;
  Check('valid', FValid, FMessage);
end;

function TMenuScene.Dish(const AIndex: Integer): TDish;
begin
  Result := FDishes[AIndex];
end;

function TMenuScene.ByYuan(const ARank: Integer): Integer;
begin
  if (ARank >= 0) and (ARank <= 11) then Result := FByYuan[ARank] else Result := 0;
end;

function TMenuScene.ByPct(const ARank: Integer): Integer;
begin
  if (ARank >= 0) and (ARank <= 11) then Result := FByPct[ARank] else Result := 0;
end;

function TMenuScene.QuadYuan(const AQuad: TQuad): Double;
begin
  Result := FQuadYuan[AQuad];
end;

function TMenuScene.QuadShare(const AQuad: TQuad): Double;
begin
  Result := FQuadShare[AQuad];
end;

function TMenuScene.CountOf(const AQuad: TQuad): Integer;
begin
  Result := FCount[AQuad];
end;

function TMenuScene.BiggestQuad: TQuad;
begin
  Result := qStar;
  if FQuadYuan[qDog] > FQuadYuan[Result] then Result := qDog;
  if FQuadYuan[qPlow] > FQuadYuan[Result] then Result := qPlow;
  if FQuadYuan[qPuzzle] > FQuadYuan[Result] then Result := qPuzzle;
end;

function TMenuScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLog.Count, FLog.Count - FFail, FFail])
    + ' 演示 _336_MenuEng' + sLineBreak + FLog.Text;
end;

end.
