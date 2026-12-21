unit _191_Learn_MarketBasket_Logic;

{ Retail basket demo: Apriori association rules, planted cross-sell bundles,
  a concrete basket recommendation, and a chart that is written by selftest.

  The data is synthetic but deliberately contains four stable bundles; the
  point is to make support / confidence / lift readable, not to claim a real
  store's lift. }

interface

uses
  LearnDemo.Canvas,
  System.SysUtils, System.Types, System.Math, System.Classes,
  Z.Core, Z.Learn.AssociationRules, Z.MemoryRaster, LearnDemo.Compat;

const
  MB_ITEM_COUNT = 14;
  MB_TX_COUNT = 650;
  MB_CHART_WIDTH = 940;
  MB_CHART_HEIGHT = 680;

type
  TMarketBasketModel = record
    OK: Boolean;
    Message: string;
    Transactions: TARMTransactions;
    Rules: TARMRules;
    ItemSupport: TARMDoubleArray;
    TopSupportIndex: TARMItemArray;
    Basket: TARMItemArray;
    Suggestions: TARMItemArray;
    SuggestionScores: TARMDoubleArray;
    RuleCount: Integer;
    BestLift: Double;
    BestRule: string;
    PlantedHits: Integer;
    PlantedCount: Integer;
  end;

const
  MB_ITEM_NAMES: array[0..MB_ITEM_COUNT - 1] of string =
    ('Milk', 'Bread', 'Butter', 'Eggs', 'Beer', 'Chips', 'Salsa',
     'Coffee', 'Cream', 'Sugar', 'Diapers', 'Wipes', 'Lotion', 'Apples');

function BuildMarketBasketModel(out Model: TMarketBasketModel): Boolean;
function BuildMarketBasketChart(const Model: TMarketBasketModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildMarketBasketReport(const Model: TMarketBasketModel): string;
function BuildMarketBasketInput(const Model: TMarketBasketModel): string;
{ Builds the baskets, mines the rules and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;
procedure FreeMarketBasketModel(var Model: TMarketBasketModel);

implementation

function Rand01: Double;
begin
  Result := TMT19937.Random;
  if Result <= 0 then Result := 0.000001;
  if Result >= 1 then Result := 0.999999;
end;

function Clamp01(const V: Double): Double;
begin
  if V < 0 then Result := 0
  else if V > 1 then Result := 1
  else Result := V;
end;

function ItemLabel(const Idx: Integer): string;
begin
  if (Idx >= 0) and (Idx < MB_ITEM_COUNT) then
    Result := MB_ITEM_NAMES[Idx]
  else
    Result := 'item' + IntToStr(Idx);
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

function HasPlantedRule(const Rules: TARMRules;
  const A, B, Consequent: Integer): Boolean;
var
  I, J: Integer;
  HasA, HasB: Boolean;
begin
  for I := 0 to High(Rules) do
    if (Length(Rules[I].Consequent) = 1) and
       (Rules[I].Consequent[0] = Consequent) then
      begin
        HasA := False;
        HasB := False;
        for J := 0 to High(Rules[I].Antecedent) do
          begin
            if Rules[I].Antecedent[J] = A then HasA := True;
            if Rules[I].Antecedent[J] = B then HasB := True;
          end;
        if HasA and HasB then Exit(True);
      end;
  Result := False;
end;

procedure AddItem(var T: TARMItemArray; const Item: Integer);
var
  I: Integer;
begin
  for I := 0 to High(T) do
    if T[I] = Item then Exit;
  SetLength(T, Length(T) + 1);
  T[High(T)] := Item;
end;

procedure GenerateBaskets(var Transactions: TARMTransactions);
var
  I, J, Mission, Extra: Integer;
  T: TARMItemArray;

  procedure AddMission(const A, B, C: Integer);
  begin
    if Rand01 < 0.92 then AddItem(T, A);
    if Rand01 < 0.92 then AddItem(T, B);
    if Rand01 < 0.92 then AddItem(T, C);
  end;

begin
  TMT19937.SetSeed(20261129);
  SetLength(Transactions, MB_TX_COUNT);
  for I := 0 to MB_TX_COUNT - 1 do
    begin
      SetLength(T, 0);
      if Rand01 < 0.54 then AddItem(T, 3);
      if Rand01 < 0.42 then AddItem(T, 13);

      Mission := I mod 4;
      if Rand01 < 0.82 then
        case Mission of
          0: AddMission(0, 1, 2);
          1: AddMission(4, 5, 6);
          2: AddMission(7, 8, 9);
        else
          AddMission(10, 11, 12);
        end;

      Extra := 1 + TMT19937.RandomRange(0, 3);
      if Extra > 4 then Extra := 4;
      for J := 1 to Extra do
        AddItem(T, TMT19937.RandomRange(0, MB_ITEM_COUNT - 1));
      Transactions[I] := T;
    end;
end;

procedure ComputeItemSupport(const Transactions: TARMTransactions;
  out Support: TARMDoubleArray; out Ordered: TARMItemArray);
var
  I, J, K, N: Integer;
  Seen: array[0..MB_ITEM_COUNT - 1] of Boolean;
begin
  SetLength(Support, MB_ITEM_COUNT);
  SetLength(Ordered, MB_ITEM_COUNT);
  N := Length(Transactions);
  for J := 0 to MB_ITEM_COUNT - 1 do
    begin
      Support[J] := 0;
      Ordered[J] := J;
    end;
  for I := 0 to N - 1 do
    begin
      for J := 0 to MB_ITEM_COUNT - 1 do Seen[J] := False;
      for K := 0 to High(Transactions[I]) do
        if (Transactions[I][K] >= 0) and (Transactions[I][K] < MB_ITEM_COUNT) then
          Seen[Transactions[I][K]] := True;
      for J := 0 to MB_ITEM_COUNT - 1 do
        if Seen[J] then Support[J] := Support[J] + 1.0;
    end;
  for I := 0 to MB_ITEM_COUNT - 2 do
    for J := I + 1 to MB_ITEM_COUNT - 1 do
      if Support[Ordered[J]] > Support[Ordered[I]] then
        begin
          K := Ordered[I];
          Ordered[I] := Ordered[J];
          Ordered[J] := K;
        end;
  for I := 0 to MB_ITEM_COUNT - 1 do
    Support[I] := Support[I] / Max(1, N);
end;

function BuildMarketBasketModel(out Model: TMarketBasketModel): Boolean;
var
  Config: TAprioriConfig;
  I: Integer;
  PlantedHits: Integer;
begin
  Model := Default(TMarketBasketModel);
  Result := False;
  GenerateBaskets(Model.Transactions);
  ComputeItemSupport(Model.Transactions, Model.ItemSupport, Model.TopSupportIndex);
  Config := DefaultAprioriConfig;
  Config.MinSupport := 0.025;
  Config.MaxItemsetSize := 3;
  Config.MinConfidence := 0.45;
  Config.MinLift := 1.10;
  Config.MaxRules := 200;
  Model.RuleCount := MineAssociationRules(Model.Transactions, MB_ITEM_COUNT,
    Config, Model.Rules);
  if Model.RuleCount <= 0 then
    begin
      Model.Message := 'no rules mined';
      Exit;
    end;

  Model.BestLift := 0;
  Model.BestRule := '';
  for I := 0 to High(Model.Rules) do
    if Model.Rules[I].Lift > Model.BestLift then
      begin
        Model.BestLift := Model.Rules[I].Lift;
        Model.BestRule := RuleText(Model.Rules[I], MB_ITEM_NAMES);
      end;

  SetLength(Model.Basket, 4);
  Model.Basket[0] := 0;
  Model.Basket[1] := 1;
  Model.Basket[2] := 4;
  Model.Basket[3] := 5;
  RecommendItems(Model.Transactions, MB_ITEM_COUNT, Model.Basket,
    Model.Rules, 4, Model.Suggestions, Model.SuggestionScores);

  Model.PlantedCount := 4;
  PlantedHits := 0;
  if HasPlantedRule(Model.Rules, 0, 1, 2) then Inc(PlantedHits);
  if HasPlantedRule(Model.Rules, 4, 5, 6) then Inc(PlantedHits);
  if HasPlantedRule(Model.Rules, 7, 8, 9) then Inc(PlantedHits);
  if HasPlantedRule(Model.Rules, 10, 11, 12) then Inc(PlantedHits);
  Model.PlantedHits := PlantedHits;

  Model.OK := True;
  Model.Message := Format('transactions=%d items=%d rules=%d best_lift=%.2f planted=%d/%d',
    [MB_TX_COUNT, MB_ITEM_COUNT, Model.RuleCount, Model.BestLift,
     PlantedHits, Model.PlantedCount]);
  Result := True;
end;

procedure FreeMarketBasketModel(var Model: TMarketBasketModel);
begin
  SetLength(Model.Transactions, 0);
  SetLength(Model.Rules, 0);
  SetLength(Model.Basket, 0);
  SetLength(Model.Suggestions, 0);
  Model := Default(TMarketBasketModel);
end;

function BuildMarketBasketInput(const Model: TMarketBasketModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('MARKET BASKET');
    Lines.Add('-------------');
    Lines.Add(Format('transactions : %d', [MB_TX_COUNT]));
    Lines.Add(Format('items        : %d', [MB_ITEM_COUNT]));
    Lines.Add(Format('rules        : %d', [Model.RuleCount]));
    Lines.Add(Format('best lift    : %.2f', [Model.BestLift]));
    Lines.Add('');
    Lines.Add('EXAMPLE BASKET');
    for I := 0 to High(Model.Basket) do
      Lines.Add('  ' + ItemLabel(Model.Basket[I]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildMarketBasketReport(const Model: TMarketBasketModel): string;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('MARKET BASKET ASSOCIATION RULES');
    Lines.Add('--------------------------------');
    Lines.Add(Format('transactions      : %d', [MB_TX_COUNT]));
    Lines.Add(Format('items             : %d', [MB_ITEM_COUNT]));
    Lines.Add(Format('rules mined       : %d', [Model.RuleCount]));
    Lines.Add(Format('planted bundles   : %d / %d found',
      [Model.PlantedHits, Model.PlantedCount]));
    Lines.Add(Format('best lift         : %.3f', [Model.BestLift]));
    Lines.Add(Format('best rule         : %s', [Model.BestRule]));
    Lines.Add('');
    Lines.Add('TOP RULES (support / confidence / lift)');
    for I := 0 to Min(9, High(Model.Rules)) do
      Lines.Add(Format('%-34s  sup=%5.1f%%  conf=%5.1f%%  lift=%.2f',
        [RuleText(Model.Rules[I], MB_ITEM_NAMES),
         Model.Rules[I].Support * 100,
         Model.Rules[I].Confidence * 100,
         Model.Rules[I].Lift]));
    Lines.Add('');
    Lines.Add('BASKET -> SUGGESTION');
    for I := 0 to High(Model.Basket) do
      Lines.Add('  in basket: ' + ItemLabel(Model.Basket[I]));
    for I := 0 to High(Model.Suggestions) do
      Lines.Add(Format('  suggest : %-12s score=%.4f',
        [ItemLabel(Model.Suggestions[I]), Model.SuggestionScores[I]]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildMarketBasketChart(const Model: TMarketBasketModel;
  const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 38;
  LEFT_W = 548;
  TOP_Y = 118;
  TOP_H = 150;
  BOT_Y = 348;
  BOT_H = 206;
var
  I, J, X1, Y1, BarW, Count, RuleN: Integer;
  PX, PY, MaxSup, MaxConf: Double;
  TextColor: TRColor;
  TextY: Double;
  S: string;
begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Market basket - find the bundle, not just the best seller',
    'Apriori turns co-occurrence into support, confidence and lift; the shelf plan follows the lift.',
    'Transactions -> frequent itemsets -> association rules -> basket recommendation.',
    DemoAccentAmber);

  Result.FillRect(24, 104, 600, 314, DemoPanel);
  Result.DrawText('ITEM SUPPORT  /  top 10 sellers are not enough', LEFT_X, 114, 10, DemoText);
  Result.DrawText('support = share of baskets containing the item', LEFT_X, 130, 8, DemoMuted);
  for I := 0 to 9 do
    begin
      J := Model.TopSupportIndex[I];
      Y1 := 148 + I * 16;
      Result.DrawText(ItemLabel(J), LEFT_X, Y1, 8, DemoText);
      Result.FillRect(LEFT_X + 92, Y1 + 1, LEFT_X + 492, Y1 + 10, DemoPanelAlt);
      BarW := Round(400 * Model.ItemSupport[J]);
      if BarW > 0 then
        Result.FillRect(LEFT_X + 92, Y1 + 1, LEFT_X + 92 + BarW, Y1 + 10,
          DemoAccentBlue);
      Result.DrawText(FmtPct(Model.ItemSupport[J], 1), LEFT_X + 500, Y1, 8, DemoMuted);
    end;

  Result.FillRect(24, 326, 600, 566, DemoPanel);
  Result.DrawText('RULE MAP  /  support vs confidence, color = lift', LEFT_X, 334, 10, DemoText);
  Result.DrawText('high support is common; high confidence + high lift is actionable',
    LEFT_X, 350, 8, DemoMuted);
  DrawPlotGrid(Result, 72, 384, 470, 132, 4, 4);
  { Axis captions share one line so they can never collide with the legend and
    with the footnote inside the panel; both ranges are spelled out because the
    grid is drawn without numeric ticks. }
  Result.DrawText('x = support 0.00 - 0.30     y = confidence 0.40 - 1.00',
    72, 520, 8, DemoMuted);
  MaxSup := 0.30;
  MaxConf := 1.0;
  for I := 0 to High(Model.Rules) do
    begin
      if I >= 70 then Break;
      PX := 72 + 470 * Clamp01(Model.Rules[I].Support / MaxSup) / 1.0;
      PY := 384 + 132 * (1 - Clamp01((Model.Rules[I].Confidence - 0.40) / 0.60));
      if Model.Rules[I].Lift >= 1.8 then TextColor := DemoAccentAmber
      else if Model.Rules[I].Lift >= 1.4 then TextColor := DemoAccentGreen
      else TextColor := DemoAccentBlue;
      Result.FillRect(Round(PX) - 3, Round(PY) - 3, Round(PX) + 3, Round(PY) + 3, TextColor);
    end;
  Result.DrawText('amber lift >= 1.8    green >= 1.4    blue < 1.4',
    LEFT_X, 536, 8, DemoMuted);
  Result.DrawText('Gini is not used here: support/confidence/lift are the decision statistics.',
    LEFT_X, 552, 8, DemoMuted);

  Result.FillRect(620, 104, 920, 566, DemoPanel);
  Result.FillRect(620, 104, 920, 107, DemoAccentAmber);
  Result.DrawText('TOP RULES  /  what co-occurs', 636, 116, 9, DemoAccentAmber);
  RuleN := Min(4, High(Model.Rules));
  for I := 0 to RuleN do
    begin
      Y1 := 138 + I * 48;
      Result.DrawText(RuleText(Model.Rules[I], MB_ITEM_NAMES), 636, Y1, 9, DemoText);
      Result.DrawText(Format('sup %s  conf %s  lift %.2f',
        [FmtPct(Model.Rules[I].Support, 1), FmtPct(Model.Rules[I].Confidence, 1),
         Model.Rules[I].Lift]), 636, Y1 + 18, 8, DemoMuted);
    end;

  Result.FillRect(630, 348, 910, 448, DemoPanelAlt);
  Result.DrawText('EXAMPLE BASKET', 636, 356, 8, DemoAccentAmber);
  S := '';
  for I := 0 to High(Model.Basket) do
    begin
      if S <> '' then S := S + ' + ';
      S := S + ItemLabel(Model.Basket[I]);
    end;
  TextY := 372;
  DrawWrappedText(Result, S, 636, TextY, 8, 36, DemoText);
  Result.DrawText('RECOMMENDED ADD-ONS', 636, 400, 8, DemoAccentGreen);
  for I := 0 to Min(2, High(Model.Suggestions)) do
    begin
      Y1 := 416 + I * 18;
      Result.DrawText(ItemLabel(Model.Suggestions[I]), 636, Y1, 9, DemoText);
      Result.DrawText(Format('score %.3f', [Model.SuggestionScores[I]]),
        780, Y1, 8, DemoMuted);
    end;

  Result.DrawText('WHY IT MATTERS', 636, 468, 8, DemoAccentAmber);
  TextY := 484;
  DrawWrappedText(Result,
    'Support says how often a bundle appears; confidence says how often the ' +
    'consequent follows; lift says how much more often than chance. Shelf ' +
    'placement should use lift, not raw sales rank.',
    636, TextY, 8, 38, DemoMuted);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['RULES', 'BEST LIFT', 'PLANTED', 'EXAMPLE ADD-ON'],
    [IntToStr(Model.RuleCount), FormatFloat('0.00', Model.BestLift),
     IntToStr(Model.PlantedHits) + '/' + IntToStr(Model.PlantedCount),
     ItemLabel(Model.Suggestions[0])],
    ['support >= 2.5%', 'confidence + lift filter', 'synthetic bundles',
     'basket recommendation'],
    DemoAccentAmber);
  DrawDemoFooter(Result,
    'Synthetic grocery baskets; support/confidence/lift are teaching values, not store KPIs.');
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TMarketBasketModel;
begin
  Result := nil;
  Model := Default(TMarketBasketModel);
  try
    if not BuildMarketBasketModel(Model) then
        Exit;
    Result := BuildMarketBasketChart(Model, Width, Height);
  finally
    FreeMarketBasketModel(Model);
  end;
end;

function RunSelfTest: string;
var
  Model: TMarketBasketModel;
  Lines: TStringList;
  Pass: Boolean;
  I: Integer;
  FoundButter, FoundSalsa: Boolean;
begin
  Pass := True;
  Model := Default(TMarketBasketModel);
  Lines := TStringList.Create;
  try
    Pass := BuildMarketBasketModel(Model) and Pass;
    Lines.Add('MARKET BASKET SELFTEST');
    Lines.Add('----------------------');
    Lines.Add(Format('transactions=%d items=%d', [MB_TX_COUNT, MB_ITEM_COUNT]));
    Lines.Add(Format('rules=%d planted=%d/%d', [Model.RuleCount,
      Model.PlantedHits, Model.PlantedCount]));
    Lines.Add(Format('best_lift=%.4f', [Model.BestLift]));
    Lines.Add(Format('best_rule=%s', [Model.BestRule]));
    Lines.Add(Format('example_basket_items=%d suggestions=%d',
      [Length(Model.Basket), Length(Model.Suggestions)]));
    for I := 0 to Min(3, High(Model.Suggestions)) do
      Lines.Add(Format('suggestion_%d=%s score=%.4f',
        [I, ItemLabel(Model.Suggestions[I]), Model.SuggestionScores[I]]));

    if not Model.OK then Pass := False;
    if Model.RuleCount < 20 then Pass := False;
    if Model.BestLift < 1.60 then Pass := False;
    if Model.PlantedHits < 4 then Pass := False;

    FoundButter := False;
    FoundSalsa := False;
    for I := 0 to High(Model.Suggestions) do
      begin
        if Model.Suggestions[I] = 2 then FoundButter := True;
        if Model.Suggestions[I] = 6 then FoundSalsa := True;
      end;
    if not FoundButter then Pass := False;
    if not FoundSalsa then Pass := False;
    Lines.Add(Format('suggest_butter=%s suggest_salsa=%s',
      [BoolToStr(FoundButter, True), BoolToStr(FoundSalsa, True)]));
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    FreeMarketBasketModel(Model);
    Lines.Free;
  end;
end;

end.

