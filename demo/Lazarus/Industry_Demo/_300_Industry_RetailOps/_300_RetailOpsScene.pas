unit _300_RetailOpsScene;

{
  Demo _300 - Retail operations: assortment control, intermittent demand,
  pricing, basket affinity.

  FPC/LCL port of S:\Industry_Demo\_300_Industry_RetailOps\_300_RetailOpsScene.pas.
  The four generators and every formula are unchanged; only the platform
  spellings differ:

    * System.SysUtils / System.Math / System.StrUtils became the plain unit
      names (fpc 3.2.2 has no System.* namespace, and StrUtils was unused);
    * nothing else - this scene writes no file of its own, the window owns the
      csv, so there is no DemoPath/DemoDataDir call to translate.

  Story: a category manager has 60 SKUs, one slow mover that sells on a fifth
  of the days, a price ladder that has to hit a margin target, and a basket
  study that decides which pair deserves shelf adjacency.  Four different
  questions, one afternoon, and every one of them is a numeric argument with a
  supplier.

  What is drawn:
    * ABC / Pareto curve with the 70 / 90 per cent cut points;
    * the intermittent SKU against the naive mean, because a mean-based
      replenishment on a slow mover overstocks by the inverse of its hit rate;
    * the profit curve in price with the constant-elasticity optimum marked.

  Everything numeric comes from Z.Industry.RetailOps / Z.Industry.Common; this
  unit generates a deterministic synthetic book and lays out pixels.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Industry.RetailOps;

type
  TRetailOpsScene = class
  private
    FSeed: Int64;
    { Assortment: annual value per SKU, descending order and ABC classes. }
    FValues, FSortedValues: TIndFloatArray;
    { SKU indexes in descending value order: the window lists the book ranked,
      while FValues/FClasses stay in catalogue order for the checks. }
    FSortedIdx: TIndIntArray;
    FClasses: TIndCharArray;
    FACount, FBCount, FCCount: Integer;
    FTop20Share: Double;
    { Intermittent demand series. }
    FDemand: TIndFloatArray;
    FForecast: TIndForecast;
    FNaiveMean: Double;
    FHitRate: Double;
    { Pricing study. }
    FPrices, FUnits: TIndFloatArray;
    FElasticity, FElasticityR2, FOptimalPrice, FBasePrice, FCost: Double;
    { Basket study. }
    FLift: Double;
    FChecks: TDemoChecks;
    FTraceFile: string;
    function NextUniform: Double;
    procedure ST(const Stage: string);
    procedure GenerateAssortment;
    procedure GenerateDemand;
    procedure GeneratePricing;
    procedure ComputeBasket;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { Re-draws the same book with a new seed; the window's button uses it. }
    procedure Resample(const ASeed: Int64);
    function Report: string;
    property TraceFile: string read FTraceFile write FTraceFile;

    { The three plots fill the rectangle they are given and paint nothing else:
      titles and the one-line summaries are real controls in the window. }
    procedure DrawABC(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawDemand(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawPrice(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);

    { --- numbers the window shows as controls.  The forecast lives in a record
      field, so those three come through getters instead of read-links. }
    function SkusCount: Integer;
    function RateSBA: Double;
    function IntervalAverage: Double;
    function SizeAverage: Double;
    function Occurrences: Integer;
    function Periods: Integer;
    property Top20Share: Double read FTop20Share;
    property ACount: Integer read FACount;
    property BCount: Integer read FBCount;
    property CCount: Integer read FCCount;
    property HitRate: Double read FHitRate;
    property NaiveMean: Double read FNaiveMean;
    property Elasticity: Double read FElasticity;
    property ElasticityR2: Double read FElasticityR2;
    property OptimalPrice: Double read FOptimalPrice;
    property ShelfPrice: Double read FBasePrice;
    property UnitCost: Double read FCost;
    { Not named BasketLift: that is the library function this scene calls. }
    property LiftValue: Double read FLift;
    { --- the ranked book, for the SKU list in the window }
    function SkuValue(const AIndex: Integer): Double;
    function SkuClass(const AIndex: Integer): Char;
    function SkuShare(const AIndex: Integer): Double;
    function SkuCumShare(const AIndex: Integer): Double;
  end;

implementation

const
  SkuCount = 60;
  DemandPeriods = 120;
  PriceObservations = 24;
  { Category management thresholds.  Both are parameters in the library; these
    are the retail defaults and the demo states them rather than hiding them. }
  ABCShareA = 0.70;
  ABCShareB = 0.90;
  { SBA smoothing constant, the 0.1..0.2 band used in practice. }
  CrostonAlpha = 0.15;

constructor TRetailOpsScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261127;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TRetailOpsScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TRetailOpsScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TRetailOpsScene.NextUniform: Double;
begin
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

procedure TRetailOpsScene.GenerateAssortment;
var
  I, J, K: Integer;
  U, Tmp: Double;
begin
  { Rank-based power law with a small multiplicative noise: the catalogue
    replicates the 20/80 shape a category actually shows (the first fifth of
    the SKUs carries roughly seventy per cent of the value), and the noise
    keeps the order from being trivially predictable.  A pure 1/U draw gave a
    flatter curve than reality on a 60 SKU book. }
  SetLength(FValues, SkuCount);
  for I := 0 to SkuCount - 1 do
    begin
      U := NextUniform;
      FValues[I] := 60000.0 * Power(I + 1, -1.2) * (0.85 + 0.30 * U) + 500.0;
    end;

  FSortedValues := IndSortedCopy(FValues);
  for I := 0 to SkuCount - 2 do
    for J := 0 to SkuCount - 2 - I do
      if FSortedValues[J] < FSortedValues[J + 1] then
        begin
          Tmp := FSortedValues[J];
          FSortedValues[J] := FSortedValues[J + 1];
          FSortedValues[J + 1] := Tmp;
        end;

  { Rank index, built after the values exist so the window can list the book in
    the order a category review reads it. }
  SetLength(FSortedIdx, SkuCount);
  for I := 0 to SkuCount - 1 do
      FSortedIdx[I] := I;
  for I := 0 to SkuCount - 2 do
    for J := 0 to SkuCount - 2 - I do
      if FValues[FSortedIdx[J]] < FValues[FSortedIdx[J + 1]] then
        begin
          K := FSortedIdx[J];
          FSortedIdx[J] := FSortedIdx[J + 1];
          FSortedIdx[J + 1] := K;
        end;

  ABCClassify(FValues, ABCShareA, ABCShareB, FClasses);
  FACount := 0;
  FBCount := 0;
  FCCount := 0;
  for I := 0 to SkuCount - 1 do
      case FClasses[I] of
        'A': Inc(FACount);
        'B': Inc(FBCount);
      else
        Inc(FCCount);
      end;

  { Share of revenue carried by the first fifth of the catalogue: the number a
    Pareto review is actually about. }
  Tmp := 0;
  for I := 0 to (SkuCount div 5) - 1 do
      Tmp := Tmp + FSortedValues[I];
  FTop20Share := Tmp / IndSum(FSortedValues);
end;

procedure TRetailOpsScene.GenerateDemand;
var
  I, Hits: Integer;
  U, Size: Double;
  Total: Double;
begin
  { Intermittent series: a hit on roughly one period in five, sizes between 4
    and 30 units.  This is the shape Croston was published for. }
  SetLength(FDemand, DemandPeriods);
  Hits := 0;
  Total := 0;
  for I := 0 to DemandPeriods - 1 do
    begin
      U := NextUniform;
      if U < 0.20 then
        begin
          Size := 4.0 + 26.0 * NextUniform;
          if Size > 30.0 then
              Size := 30.0;
          FDemand[I] := Round(Size);
          Inc(Hits);
          Total := Total + FDemand[I];
        end
      else
          FDemand[I] := 0;
    end;
  FHitRate := Hits / DemandPeriods;
  FNaiveMean := Total / DemandPeriods;

  { Croston is called with the library constant; the demo never re-implements
    the recursion, because two implementations of the same recursion is how
    forecast drift gets into a supply chain. }
  CrostonForecast(FDemand, CrostonAlpha, FForecast);
end;

procedure TRetailOpsScene.GeneratePricing;
var
  I: Integer;
  Price, Units: Double;
  K: Double;
begin
  { Log-log study: units = K * price^e.  A known elasticity (-2.2) lets the
    fitted slope be judged, and the noise is multiplicative so the log-log fit
    stays unbiased. }
  SetLength(FPrices, PriceObservations);
  SetLength(FUnits, PriceObservations);
  K := 900000.0;
  for I := 0 to PriceObservations - 1 do
    begin
      Price := 15.0 + 12.0 * NextUniform;
      Units := K * Power(Price, -2.2) * (0.9 + 0.2 * NextUniform);
      FPrices[I] := Round(Price * 100) / 100;
      FUnits[I] := Round(Units);
    end;

  FElasticity := PriceElasticity(FPrices, FUnits);
  FElasticityR2 := PriceElasticityR2(FPrices, FUnits);
  FCost := 8.0;
  FBasePrice := 20.0;
  if not ProfitOptimalPrice(FCost, FElasticity, FOptimalPrice) then
      FOptimalPrice := 0;
end;

procedure TRetailOpsScene.ComputeBasket;
var
  Transactions: TIndIntArray;
  Ofs: TIndIntArray;
  I, J, T: Integer;
  HasA: Boolean;
  P3: Double;
begin
  { 400 baskets over 8 items.  Item 3 is drawn conditionally on item 0 (70 per
    cent when item 0 is in the basket, 15 per cent otherwise), so the pair has
    a known lift of about 1.5.  Drawing both independently - the mistake this
    generator made first - produces lift 1.0 and proves nothing. }
  SetLength(Transactions, 400 * 4);
  SetLength(Ofs, 401);
  T := 0;
  for I := 0 to 399 do
    begin
      Ofs[I] := T;
      HasA := NextUniform < 0.55;
      if HasA then
        begin
          Transactions[T] := 0;
          Inc(T);
        end;
      if HasA then
          P3 := 0.70
      else
          P3 := 0.15;
      if NextUniform < P3 then
        begin
          Transactions[T] := 3;
          Inc(T);
        end;
      for J := 1 to 7 do
          if (J <> 3) and (NextUniform < 0.10) then
            begin
              Transactions[T] := J;
              Inc(T);
            end;
    end;
  Ofs[400] := T;
  SetLength(Transactions, T);

  FLift := BasketLift(Transactions, Ofs, 0, 3);
end;

procedure TRetailOpsScene.RunChecks;
var
  SS, ROP, EOQ, Naive, Ratio: Double;
  ClassValue: Double;

  function MeanClassValue(const C: Char): Double;
  var
    K, Hit: Integer;
    Sum: Double;
  begin
    Sum := 0;
    Hit := 0;
    for K := 0 to SkuCount - 1 do
        if FClasses[K] = C then
          begin
            Sum := Sum + FValues[K];
            Inc(Hit);
          end;
    if Hit > 0 then
        Result := Sum / Hit
    else
        Result := 0;
  end;

begin
  FChecks.Check('sku-count', Length(FValues) = SkuCount,
    Format('%d SKUs in the book', [SkuCount]));
  FChecks.Check('abc-a-count', (FACount >= 3) and (FACount <= SkuCount div 2),
    Format('A=%d B=%d C=%d', [FACount, FBCount, FCCount]));
  FChecks.Check('pareto-concentration', FTop20Share >= 0.50,
    Format('top 20%% of SKUs carry %s of revenue',
      [DemoNum(FTop20Share * 100, 1) + '%']));

  ClassValue := MeanClassValue('A');
  FChecks.Check('abc-order', (ClassValue > MeanClassValue('B'))
    and (MeanClassValue('B') > MeanClassValue('C')),
    Format('mean value A %s > B %s > C %s', [DemoNum(ClassValue, 0),
      DemoNum(MeanClassValue('B'), 0), DemoNum(MeanClassValue('C'), 0)]));

  FChecks.Check('croston-valid', FForecast.Valid,
    Format('%d hits in %d periods', [FForecast.Occurrences,
      FForecast.Periods]));
  FChecks.Check('sba-below-croston', FForecast.RateSBA < FForecast.Rate,
    Format('SBA %s < Croston %s by the (1-a/2) correction',
      [DemoNum(FForecast.RateSBA, 3), DemoNum(FForecast.Rate, 3)]));
  { Both estimators target demand per period, so they must land near each
    other; a large gap means one of the two recursions is wrong. }
  Naive := FNaiveMean;
  if Naive > IndEps then
      Ratio := FForecast.RateSBA / Naive
  else
      Ratio := 0;
  FChecks.Check('croston-matches-mean', (Ratio > 0.75) and (Ratio < 1.30),
    Format('SBA/mean %s (naive mean %s)', [DemoNum(Ratio, 3),
      DemoNum(Naive, 3)]));

  { Safety stock is z * sigma * sqrt(lead).  For 95% service, sigma 3/day and
    9 days lead the answer is 1.6449 * 3 * 3 = 14.80; asserting this catches a
    dropped square root, which inflates inventory threefold. }
  SS := SafetyStock(10, 3, 9, 0.95);
  FChecks.CheckClose('safety-stock-sqrt', SS, 14.80, 0.05);
  ROP := ReorderPoint(10, 3, 9, 0.95);
  FChecks.CheckClose('reorder-point', ROP, 90 + SS, 0.02);
  EOQ := EconomicOrderQuantity(12000, 50, 2.5);
  FChecks.CheckClose('eoq-formula', EOQ, Sqrt(2 * 12000 * 50 / 2.5), 1E-6);

  FChecks.Check('elasticity-negative', FElasticity < -0.5,
    Format('fitted slope %s, R2 %s', [DemoNum(FElasticity, 3),
      DemoNum(FElasticityR2, 3)]));
  FChecks.Check('elasticity-recovers-truth',
    Abs(FElasticity - (-2.2)) < 0.35,
    Format('%s against the generating -2.2', [DemoNum(FElasticity, 3)]));
  FChecks.CheckClose('optimal-price-formula', FOptimalPrice,
    FCost * FElasticity / (1 + FElasticity), 0.02);
  FChecks.Check('optimal-price-below-base', FOptimalPrice < FBasePrice,
    Format('optimum %s vs shelf price %s', [DemoNum(FOptimalPrice, 2),
      DemoNum(FBasePrice, 2)]));

  FChecks.Check('basket-lift', FLift > 1.2,
    Format('lift %s for the engineered pair', [DemoNum(FLift, 3)]));
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TRetailOpsScene.Prepare;
begin
  ST('prepare.assortment.begin');
  GenerateAssortment;
  ST('prepare.assortment.done');
  GenerateDemand;
  ST('prepare.demand.done');
  GeneratePricing;
  ST('prepare.pricing.done');
  ComputeBasket;
  ST('prepare.basket.done');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------- data access }

function TRetailOpsScene.SkusCount: Integer;
begin
  Result := SkuCount;
end;

function TRetailOpsScene.RateSBA: Double;
begin
  Result := FForecast.RateSBA;
end;

function TRetailOpsScene.IntervalAverage: Double;
begin
  Result := FForecast.IntervalAverage;
end;

function TRetailOpsScene.SizeAverage: Double;
begin
  Result := FForecast.SizeAverage;
end;

function TRetailOpsScene.Occurrences: Integer;
begin
  Result := FForecast.Occurrences;
end;

function TRetailOpsScene.Periods: Integer;
begin
  Result := FForecast.Periods;
end;

function TRetailOpsScene.SkuValue(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FSortedIdx)) then
      Result := FValues[FSortedIdx[AIndex]]
  else
      Result := 0;
end;

function TRetailOpsScene.SkuClass(const AIndex: Integer): Char;
begin
  if (AIndex >= 0) and (AIndex < Length(FSortedIdx)) then
      Result := FClasses[FSortedIdx[AIndex]]
  else
      Result := 'C';
end;

function TRetailOpsScene.SkuShare(const AIndex: Integer): Double;
var
  Total: Double;
begin
  Total := IndSum(FSortedValues);
  if Total < IndEps then
      Exit(0);
  Result := SkuValue(AIndex) / Total;
end;

function TRetailOpsScene.SkuCumShare(const AIndex: Integer): Double;
var
  I: Integer;
  Total, Cum: Double;
begin
  Total := IndSum(FSortedValues);
  if Total < IndEps then
      Exit(0);
  Cum := 0;
  for I := 0 to AIndex do
    begin
      if I > SkuCount - 1 then
          Break;
      Cum := Cum + SkuValue(I);
    end;
  Result := Cum / Total;
end;

{ ------------------------------------------------------------------- charts }

procedure TRetailOpsScene.DrawABC(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, PX, PY, PW, PH: Integer;
  Total, Cum, PrevX, PrevY, X1, Y1: Double;
  Share, CutX: Double;
begin
  { The card is painted here; its title, the A/B/C counts and the Pareto note
    are real labels in the window, so they survive a resize and can be copied. }
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 34;
  PY := Y + 16;
  PW := W - 52;
  PH := H - 40;
  if (PW < 60) or (PH < 60) then
      Exit;
  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 4);

  Total := IndSum(FSortedValues);
  if Total < IndEps then
      Exit;

  { Cumulative revenue against cumulative SKU share.  The curve is a step
    function, so it is drawn from the previous point to the new one. }
  Cum := 0;
  PrevX := PX;
  PrevY := PY + PH;
  for I := 0 to SkuCount - 1 do
    begin
      Cum := Cum + FSortedValues[I];
      Share := Cum / Total;
      X1 := PX + PW * (I + 1) / SkuCount;
      Y1 := PY + PH - PH * Share;
      if I mod 3 = 0 then
          Canvas.LineF(PrevX, PrevY, X1, PrevY, VDemoBlue, False);
      Canvas.LineF(X1, PrevY, X1, Y1, VDemoBlue, False);
      PrevX := X1;
      PrevY := Y1;
    end;
  Canvas.LineF(PrevX, PrevY, PX + PW, PrevY, VDemoBlue, False);

  { The 70 per cent revenue line is the A/B boundary the class list came from. }
  Y1 := PY + PH - PH * ABCShareA;
  Canvas.LineF(PX, Y1, PX + PW, Y1, VDemoAmber, False);
  Canvas.DrawText(DemoNum(ABCShareA * 100, 0) + '%', PX + 4, Round(Y1) - 14, 10,
    VDemoAmber);

  CutX := PX + PW * (FACount / SkuCount);
  Canvas.LineF(CutX, PY, CutX, PY + PH, VDemoGrid, False);

  Canvas.DrawText('SKU 占比', PX + PW - 52, PY + PH + 6, 10, VDemoMuted);
  Canvas.DrawText('营收占比', PX - 30, PY - 2, 10, VDemoMuted);
end;

procedure TRetailOpsScene.DrawDemand(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, PX, PY, PW, PH, BarW, Left: Integer;
  MaxDemand, Y0, YRate: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 26;
  PY := Y + 16;
  PW := W - 44;
  PH := H - 54;
  if (PW < 60) or (PH < 60) then
      Exit;

  { Bars, not a cumulative line: the whole point of a slow mover is that most
    periods are zero.  The forecast line is the SBA rate per period. }
  MaxDemand := IndMaxValue(FDemand);
  if MaxDemand < 1 then
      MaxDemand := 1;

  BarW := PW div DemandPeriods;
  if BarW < 1 then
      BarW := 1;
  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 3);
  for I := 0 to DemandPeriods - 1 do
    begin
      if FDemand[I] <= 0 then
          Continue;
      Left := PX + BarW * I;
      Y0 := PY + PH - PH * FDemand[I] / MaxDemand;
      Canvas.FillRect(Left, Round(Y0), Left + BarW - 1, PY + PH, VDemoBlue);
    end;
  Canvas.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoGrid, False);

  YRate := PY + PH - PH * FForecast.RateSBA / MaxDemand;
  Canvas.LineF(PX, YRate, PX + PW, YRate, VDemoGreen, False);
  { Legend chip: the line sits inside the bars, so the label needs a background. }
  Canvas.FillRect(PX + 2, Round(YRate) - 15, PX + 96, Round(YRate) - 1,
    VDemoPanel);
  Canvas.DrawText('SBA ' + DemoNum(FForecast.RateSBA, 2) + ' 件/期', PX + 4,
    Round(YRate) - 14, 10, VDemoGreen);

  Canvas.DrawText('0', PX - 12, PY + PH - 6, 10, VDemoMuted);
  Canvas.DrawText(IntToStr(DemandPeriods) + ' 期', PX + PW - 34, PY + PH + 6,
    10, VDemoMuted);
  Canvas.DrawText(IntToStr(Round(MaxDemand)) + ' 件', PX - 20, PY - 4, 10,
    VDemoMuted);
end;

procedure TRetailOpsScene.DrawPrice(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH: Integer;
  P, PMin, PMax: Double;
  Profit, MaxProfit, X1, Y1, PrevX, PrevY: Double;
  K: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 26;
  PY := Y + 18;
  PW := W - 44;
  PH := H - 56;
  if (PW < 60) or (PH < 60) then
      Exit;

  { Units at the shelf price anchor the curve; the shape comes from the fitted
    elasticity, so the picture and the number cannot disagree. }
  K := Power(FBasePrice, -FElasticity);
  PMin := FCost + 1;
  PMax := FCost + 22;

  MaxProfit := 0;
  P := PMin;
  while P <= PMax do
    begin
      Profit := (P - FCost) * K * Power(P, FElasticity);
      if Profit > MaxProfit then
          MaxProfit := Profit;
      P := P + 0.25;
    end;
  if MaxProfit < IndEps then
      Exit;

  DrawVPlotGrid(Canvas, PX, PY, PW, PH, 4, 3);
  P := PMin;
  PrevX := PX;
  PrevY := PY + PH;
  while P <= PMax do
    begin
      Profit := (P - FCost) * K * Power(P, FElasticity);
      X1 := PX + PW * (P - PMin) / (PMax - PMin);
      Y1 := PY + PH - PH * Profit / MaxProfit;
      Canvas.LineF(PrevX, PrevY, X1, Y1, VDemoBlue, False);
      PrevX := X1;
      PrevY := Y1;
      P := P + 0.25;
    end;

  { Optimum from the library, not from the drawn curve: p* = c*e/(1+e). }
  X1 := PX + PW * (FOptimalPrice - PMin) / (PMax - PMin);
  Canvas.LineF(X1, PY, X1, PY + PH, VDemoAmber, False);
  { The label sits low and to the right of the line: the curve peaks exactly at
    this x, so a label above it would be drawn over the peak. }
  Canvas.DrawText('最优 ' + DemoNum(FOptimalPrice, 2), X1 + 5, PY + PH - 16, 10,
    VDemoAmber);
  X1 := PX + PW * (FBasePrice - PMin) / (PMax - PMin);
  Canvas.LineF(X1, PY, X1, PY + PH, VDemoGreen, False);
  Canvas.DrawText('挂牌 ' + DemoNum(FBasePrice, 2), X1 - 24, PY + PH + 6, 10,
    VDemoGreen);

  Canvas.DrawText('价格', PX + PW - 34, PY + PH + 6, 10, VDemoMuted);
  Canvas.DrawText('毛利', PX - 26, PY - 2, 10, VDemoMuted);
end;

procedure TRetailOpsScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed;
  Prepare;
end;

function TRetailOpsScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
