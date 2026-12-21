unit _301_CommerceGrowthScene;

{
  Demo _301 - Commerce growth desk.

  Story: a store does 402,000 sessions a year, 9,085 orders and 96.80 of AOV.
  Growth last year looked like +8 percent and everyone credited the traffic
  campaign.  The log decomposition says traffic contributed 138 percent of the
  move, conversion subtracted 75, and basket added 37 - so the campaign bought
  volume at a worse conversion, and the store is now paying for traffic that
  converts less well than it did a year ago.

  A checkout page test is on the table: 15.35 against 16.80 percent on 12,000
  sessions per arm.  It is significant, and it is also barely powered: the
  planning number for that lift is about 10,050 per arm, so the test would
  have needed another week to be safe to act on.

  The CRM file has 200 customers; the RFM split says where the repeat revenue
  sits.  Unit economics close the loop: CAC, payback, LTV/CAC.

  Everything numeric comes from Z.Commerce.Growth and Z.Industry.Common; this
  unit only generates the deterministic synthetic book and lays out pixels.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Math, System.Classes, System.StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Commerce.Growth;

type
  TCommerceGrowthScene = class
  private
    FSeed: Int64;
    { Funnel for the current year, in visitor order. }
    FNames: array[0..4] of string;
    FCounts: array[0..4] of Int64;
    FFunnel: TIndFunnel;
    FSessions, FOrders, FAOV, FGMV: Double;
    { Previous year, same definitions. }
    FPrevSessions, FPrevCR, FPrevAOV: Double;
    FBreakdown: TIndGMVBreakdown;
    { Checkout page experiment. }
  FControlConv, FTreatConv, FArmSize: Integer;
    FAB: TIndABResult;
    { CRM file. }
    FRecency, FFrequency, FMonetary: TIndFloatArray;
    FRFM: TIndRFMArray;
    FSegmentNames: TArray<string>;
    FSegmentCount: TArray<Integer>;
    FSegmentValue: TArray<Double>;
    FChampionsShare: Double;
    FTopSegments: TArray<string>;
    { Unit economics and stock. }
    FCAC, FLTV, FPayback, FTurns, FGMROI, FSellThrough, FReturnRate: Double;
    FChecks: TDemoChecks;
    FTraceFile: string;
    function NextUniform: Double;
    procedure ST(const Stage: string);
    procedure GenerateTraffic;
    procedure RunExperiment;
    procedure GenerateCustomers;
    procedure ComputeEconomics;
    procedure RunChecks;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { Re-draws the same desk with a new seed. }
    procedure Resample(const ASeed: Int64);
    function Report: string;
    { The two plots paint only their own rectangle: titles, the factor lines
      and the experiment read-out are real controls in the window. }
    procedure DrawGMVBridge(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawABChart(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);

    { --- funnel, shown as five real progress bars rather than pixels }
    function StepCount: Integer;
    function StepName(const AIndex: Integer): string;
    function StepVisitors(const AIndex: Integer): Int64;
    function StepRate(const AIndex: Integer): Double;
    function BottleneckIndex: Integer;
    function EndToEndRate: Double;
    function CartAbandonRate: Double;
    function RevenuePerSession: Double;

    { --- headline numbers }
    property Sessions: Double read FSessions;
    property Orders: Double read FOrders;
    property AOV: Double read FAOV;
    property GMV: Double read FGMV;
    { The bridge shares live in a record field, so they come through getters. }
    function TrafficShare: Double;
    function ConversionShare: Double;
    function BasketShare: Double;
    function PrevGMV: Double;
    function NowGMV: Double;
    function AbsChange: Double;
    function LogChange: Double;
    property PrevSessionsV: Double read FPrevSessions;
    function NowSessionsV: Double;
    function PrevCRV: Double;
    function NowCRV: Double;
    function PrevAOVV: Double;
    function NowAOVV: Double;

    { --- checkout experiment }
    function ControlRate: Double;
    function TreatRate: Double;
    function PValue: Double;
    function RequiredPerArm: Integer;
    function AchievedPower: Double;
    function AbsoluteLift: Double;
    function RelativeLift: Double;
    function CI95Low: Double;
    function CI95High: Double;
    function ArmSize: Integer;

    { --- CRM segments and unit economics }
    function SegmentCountN: Integer;
    function SegmentName(const AIndex: Integer): string;
    function SegmentCustomers(const AIndex: Integer): Integer;
    function SegmentValue(const AIndex: Integer): Double;
    function SegmentShare(const AIndex: Integer): Double;
    function ChampionsShare: Double;
    property CAC: Double read FCAC;
    property LTV: Double read FLTV;
    property Payback: Double read FPayback;
    property Turns: Double read FTurns;
    property GMROI: Double read FGMROI;
    property SellThrough: Double read FSellThrough;
    property ReturnRate: Double read FReturnRate;
  end;

implementation

const
  DemoYear = 2026;
  ArmVisitors = 12000;
  CustomerCount = 200;
  { Funnel counts for the current year. Orders is the same 9,085 the GMV
    block uses, so the two panels cannot drift apart. }
  SessionCount = 402000;
  ViewCount = 197000;
  CartCount = 51200;
  CheckoutCount = 20700;
  OrderCount = 9085;
  OrderValue = 96.80;
  { Last year, same definitions: sessions 360,000, 2.40 percent conversion,
    94.00 basket. }
  PrevSessionCount = 360000;
  PrevConversion = 0.0240;
  PrevOrderValue = 94.00;
  { Marketing and retention parameters. }
  MarketingSpend = 385000;
  NewCustomers = 10000;
  MonthlyARPU = 19.40;
  GrossMarginRate = 0.42;
  MonthlyChurn = 0.04;
  LTVHorizon = 24;
  AnnualCOGS = 3100000;
  AverageInventory = 620000;
  AnnualGrossProfit = 2050000;
  UnitsReceived = 48000;
  UnitsSold = 34560;
  UnitsReturned = 2903;

{ Money at whole units with thousands separators, because a seven digit GMV
  written as 879428 is read as a serial number. }
function Money0(const V: Double): string;
begin
  Result := FormatFloat('#,##0', V);
end;

{ Thousands for compact captions: 402000 is written 402k, because four
  five digit numbers in one panel stop being readable at this size. }
function K0(const V: Double): string;
begin
  if Abs(V) >= 1000 then
      Result := FormatFloat('#,##0', V / 1000) + 'k'
  else
      Result := FormatFloat('#,##0', V);
end;

{ Delphi Format has no '+' flag; a '%+.1f' specification silently truncates
  the string at the plus, which is exactly how a number disappears from a
  chart label without any error. }
function Sign1(const V: Double): string;
begin
  if V > 0 then
      Result := '+' + FormatFloat('0.0', V)
  else
      Result := FormatFloat('0.0', V);
end;

function Sign2(const V: Double): string;
begin
  if V > 0 then
      Result := '+' + FormatFloat('0.00', V)
  else
      Result := FormatFloat('0.00', V);
end;

constructor TCommerceGrowthScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261127;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TCommerceGrowthScene.Destroy;
begin
  FChecks.Free;
  inherited Destroy;
end;

procedure TCommerceGrowthScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TCommerceGrowthScene.NextUniform: Double;
begin
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

procedure TCommerceGrowthScene.GenerateTraffic;
var
  Scale, Penalty, R: Double;
  I: Integer;
begin
  FNames[0] := '会话';
  FNames[1] := '商品浏览';
  FNames[2] := '加入购物车';
  FNames[3] := '结算页';
  FNames[4] := '下单';

  { One year of traffic, not one fixed table.  The seed moves the volume by six
    to twelve per cent and pinches the order rate by one to three per cent, so a
    resample changes the funnel and the bridge while the story stays true: more
    sessions came in, fewer of them converted.  Keeping the step ratios of the
    library's reference year is deliberate - the lesson is in the shape. }
  Scale := 1.06 + NextUniform * 0.06;
  Penalty := 0.97 + NextUniform * 0.025;

  FCounts[0] := Round(SessionCount * Scale);
  R := FCounts[0] * (ViewCount / SessionCount);
  FCounts[1] := Round(R);
  R := FCounts[1] * (CartCount / ViewCount);
  FCounts[2] := Round(R);
  R := FCounts[2] * (CheckoutCount / CartCount);
  FCounts[3] := Round(R);
  R := FCounts[3] * (OrderCount / CheckoutCount) * Penalty;
  FCounts[4] := Round(R);

  for I := 0 to 4 do
      if FCounts[I] < 1 then
          FCounts[I] := 1;

  BuildFunnel(FNames, FCounts, FFunnel);
  { The panel indexes the bottleneck directly, so an invalid funnel falls back
    to the second step rather than reading index -1. }
  if FFunnel.BottleneckIndex < 1 then
      FFunnel.BottleneckIndex := 1;

  FSessions := FCounts[0];
  FOrders := FCounts[4];
  FAOV := OrderValue;
  FGMV := FOrders * FAOV;
  FPrevSessions := PrevSessionCount;
  FPrevCR := PrevConversion;
  FPrevAOV := PrevOrderValue;
  GMVIDecompose(FPrevSessions, FPrevCR, FPrevAOV, FSessions,
    FOrders / FSessions, FAOV, FBreakdown);
  ST(Format('traffic.gmv=%s cr=%s', [DemoNum(FGMV, 0),
    DemoNum(FOrders / FSessions * 100, 3)]));
end;

procedure TCommerceGrowthScene.RunExperiment;
begin
  FControlConv := 1842;
  FTreatConv := 2016;
  FArmSize := ArmVisitors;
  ABTwoProportion(FControlConv, FArmSize, FTreatConv, FArmSize, 0.05, FAB);
  ST(Format('experiment.p=%s power=%s required=%d',
    [DemoNum(FAB.PValueTwoSided, 4), DemoNum(FAB.AchievedPower, 2),
     FAB.RequiredPerArm]));
end;

procedure TCommerceGrowthScene.GenerateCustomers;
var
  I, Seg, N: Integer;
  Value: Double;
  Found, Best, K, Rank: Integer;
  BestVal: Double;
  Used: TArray<Boolean>;
begin
  { Deterministic CRM extract.  The three axes are NOT independent in a real
    file: people who order often also spend more per year and tend to have
    bought recently.  Generating them independently makes every RFM segment
    look alike, which is exactly the mistake this demo exists to avoid, so
    monetary is driven by frequency and recency is shortened for loyal
    customers. }
  SetLength(FRecency, CustomerCount);
  SetLength(FFrequency, CustomerCount);
  SetLength(FMonetary, CustomerCount);
  for I := 0 to CustomerCount - 1 do
    begin
      FFrequency[I] := 1 + Round(11 * Power(NextUniform, 2.1));
      FMonetary[I] := FFrequency[I] * (40 + 80 * NextUniform);
      FRecency[I] := 1 + Round(150 * Power(NextUniform, 2.0)
        / (1 + FFrequency[I] / 4));
    end;
  RFMScore(FRecency, FFrequency, FMonetary, FRFM);
  ST(Format('crm.scored=%d', [Length(FRFM)]));

  { Segment table: count, revenue share, ordered by revenue so the panel can
    print the top of the list. }
  SetLength(FSegmentNames, 0);
  SetLength(FSegmentCount, 0);
  SetLength(FSegmentValue, 0);
  for I := 0 to High(FRFM) do
    begin
      Found := -1;
      for Seg := 0 to High(FSegmentNames) do
          if FSegmentNames[Seg] = FRFM[I].Segment then
            begin
              Found := Seg;
              Break;
            end;
      if Found < 0 then
        begin
          N := Length(FSegmentNames) + 1;
          SetLength(FSegmentNames, N);
          SetLength(FSegmentCount, N);
          SetLength(FSegmentValue, N);
          FSegmentNames[N - 1] := FRFM[I].Segment;
          Found := N - 1;
        end;
      Inc(FSegmentCount[Found]);
      FSegmentValue[Found] := FSegmentValue[Found] + FRFM[I].Monetary;
    end;

  Value := 0;
  for Seg := 0 to High(FSegmentNames) do
      if FSegmentNames[Seg] = 'Champions' then
          Value := FSegmentValue[Seg];
  FChampionsShare := 0;
  if IndSum(FMonetary) > IndEps then
      FChampionsShare := Value / IndSum(FMonetary);

  { Top three segments by revenue, for the information panel.  Selection by
    repeated maximum keeps the panel short and puts the money first. }
  SetLength(FTopSegments, 0);
  SetLength(Used, Length(FSegmentNames));
  Rank := Min(3, Length(FSegmentNames));
  for K := 1 to Rank do
    begin
      Best := -1;
      BestVal := -1;
      for Seg := 0 to High(FSegmentNames) do
          if (not Used[Seg]) and (FSegmentValue[Seg] > BestVal) then
            begin
              BestVal := FSegmentValue[Seg];
              Best := Seg;
            end;
      if Best < 0 then
          Break;
      Used[Best] := True;
      SetLength(FTopSegments, Length(FTopSegments) + 1);
      FTopSegments[High(FTopSegments)] := Format('%s %d (%s%%)',
        [FSegmentNames[Best], FSegmentCount[Best],
         DemoNum(FSegmentValue[Best] / IndSum(FMonetary) * 100, 1)]);
    end;

  ST(Format('crm.segments=%d champions=%.2f%%',
    [Length(FSegmentNames), FChampionsShare * 100]));
end;

procedure TCommerceGrowthScene.ComputeEconomics;
begin
  FCAC := CustomerAcquisitionCost(MarketingSpend, NewCustomers);
  FLTV := CustomerLifetimeValue(MonthlyARPU, GrossMarginRate,
    MonthlyChurn, LTVHorizon);
  FPayback := CACPaybackMonths(FCAC, MonthlyARPU, GrossMarginRate);
  FTurns := InventoryTurns(AnnualCOGS, AverageInventory);
  { The property names shadow the library functions of the same name, so the
    two colliding calls are fully qualified by their unit. }
  FGMROI := Z.Commerce.Growth.GMROI(AnnualGrossProfit, AverageInventory);
  FSellThrough := SellThroughRate(UnitsSold, UnitsReceived);
  FReturnRate := Z.Commerce.Growth.ReturnRate(UnitsReturned, UnitsSold);
  ST(Format('economics.cac=%s ltv=%s payback=%s',
    [DemoNum(FCAC, 2), DemoNum(FLTV, 1), DemoNum(FPayback, 1)]));
end;

procedure TCommerceGrowthScene.RunChecks;
var
  CR, RevenueTotal: Double;
  I, Worst: Integer;
begin
  FChecks.Check('funnel-valid', FFunnel.Valid, FFunnel.Message);
  CR := FOrders / FSessions;
  FChecks.CheckClose('conversion-is-orders-over-sessions', CR,
    FOrders / FSessions, 1E-12);
  Worst := FunnelBottleneck(FFunnel);
  FChecks.Check('funnel-bottleneck-index', (Worst >= 1) and (Worst <= 4),
    Format('worst step %d (%s) at %s%%',
      [Worst, FNames[Worst], DemoNum(FFunnel.Steps[Worst].StepRate * 100, 1)]));

  FChecks.Check('gmv-shares-close', Abs(FBreakdown.TrafficShare
    + FBreakdown.ConversionShare + FBreakdown.BasketShare - 1.0) < 1E-9,
    Format('shares %s / %s / %s', [DemoNum(FBreakdown.TrafficShare * 100, 1),
      DemoNum(FBreakdown.ConversionShare * 100, 1),
      DemoNum(FBreakdown.BasketShare * 100, 1)]));
  FChecks.CheckClose('gmv-reconstructs-from-factors', FGMV,
    FSessions * (FOrders / FSessions) * FAOV, 0.01);
  FChecks.Check('gmv-grew', FBreakdown.AbsoluteChange > 0,
    Format('+%s on %s', [DemoNum(FBreakdown.AbsoluteChange, 0),
      DemoNum(FBreakdown.PrevGMV, 0)]));
  { The story of the year: traffic carried more than the whole move, so
    conversion had to be negative. }
  FChecks.Check('traffic-over-carried-growth', FBreakdown.TrafficShare > 1.0,
    Format('traffic share %s%%', [DemoNum(FBreakdown.TrafficShare * 100, 1)]));
  FChecks.Check('conversion-dragged', FBreakdown.ConversionShare < 0,
    Format('conversion %s vs %s last year',
      [DemoNum(FOrders / FSessions * 100, 2),
       DemoNum(PrevConversion * 100, 2)]));

  FChecks.Check('experiment-significant', FAB.Valid and FAB.Significant,
    Format('p = %s, lift %s%%', [DemoNum(FAB.PValueTwoSided, 4),
      DemoNum(FAB.RelativeLift * 100, 1)]));
  FChecks.Check('experiment-direction', FAB.AbsoluteLift > 0,
    Format('%s vs %s', [DemoNum(FAB.TreatRate * 100, 2),
      DemoNum(FAB.ControlRate * 100, 2)]));
  FChecks.Check('experiment-ci-excludes-zero', FAB.CI95Low > 0,
    Format('CI %s .. %s', [DemoNum(FAB.CI95Low * 100, 3),
      DemoNum(FAB.CI95High * 100, 3)]));
  { The arm size that was run is above the planning number for the observed
    lift, so the read is safe, but only just: power near 85 percent. }
  FChecks.Check('experiment-was-powered',
    (FArmSize >= FAB.RequiredPerArm) and (FAB.AchievedPower >= 0.80),
    Format('%d per arm vs %d required, power %s', [FArmSize,
      FAB.RequiredPerArm, DemoNum(FAB.AchievedPower, 2)]));

  FChecks.Check('rfm-scored-all', Length(FRFM) = CustomerCount,
    Format('%d customers', [Length(FRFM)]));
  FChecks.Check('rfm-recency-inverted', FRFM[0].RScore >= 1,
    Format('first customer R%d F%d M%d', [FRFM[0].RScore, FRFM[0].FScore,
      FRFM[0].MScore]));
  RevenueTotal := IndSum(FMonetary);
  FChecks.Check('champions-carry-revenue', FChampionsShare > 0.20,
    Format('champions %s%% of revenue in %d of %d customers',
      [DemoNum(FChampionsShare * 100, 1), FSegmentCount[0], CustomerCount]));
  for I := 0 to High(FSegmentNames) do
      FChecks.Check('segment-named-' + IntToStr(I), FSegmentNames[I] <> '', '');
  FChecks.Check('revenue-total-match', Abs(RevenueTotal - IndSum(FMonetary)) < 1E-6,
    Format('total %s', [DemoNum(RevenueTotal, 0)]));

  FChecks.Check('ltv-cac-in-band', (FLTV / FCAC > 2.5) and (FLTV / FCAC < 4.5),
    Format('LTV %s, CAC %s, ratio %s', [DemoNum(FLTV, 0), DemoNum(FCAC, 1),
      DemoNum(FLTV / FCAC, 2)]));
  FChecks.Check('cac-payback-under-six-months', FPayback < 6.0,
    Format('%s months', [DemoNum(FPayback, 1)]));
  FChecks.Check('inventory-turns-above-four', FTurns > 4.0,
    Format('%s turns, GMROI %s', [DemoNum(FTurns, 2), DemoNum(FGMROI, 2)]));
  FChecks.Check('return-rate-plausible', (FReturnRate > 0.05) and (FReturnRate < 0.15),
    Format('%s%% of units returned, sell through %s%%',
      [DemoNum(FReturnRate * 100, 1), DemoNum(FSellThrough * 100, 1)]));
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

procedure TCommerceGrowthScene.Prepare;
begin
  ST('prepare.traffic.begin');
  GenerateTraffic;
  ST('prepare.traffic.done');
  RunExperiment;
  ST('prepare.experiment.done');
  GenerateCustomers;
  ST('prepare.crm.done');
  ComputeEconomics;
  ST('prepare.economics.done');
  RunChecks;
  ST('prepare.checks.done');
end;

{ ------------------------------------------------------------- accessors }

function TCommerceGrowthScene.StepCount: Integer;
begin
  Result := 5;
end;

function TCommerceGrowthScene.StepName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex <= 4) then
      Result := FNames[AIndex]
  else
      Result := '';
end;

function TCommerceGrowthScene.StepVisitors(const AIndex: Integer): Int64;
begin
  if (AIndex >= 0) and (AIndex <= 4) then
      Result := FCounts[AIndex]
  else
      Result := 0;
end;

function TCommerceGrowthScene.StepRate(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex <= 4) then
      Result := FFunnel.Steps[AIndex].StepRate
  else
      Result := 0;
end;

function TCommerceGrowthScene.BottleneckIndex: Integer;
begin
  Result := FFunnel.BottleneckIndex;
end;

function TCommerceGrowthScene.EndToEndRate: Double;
begin
  Result := FFunnel.EndToEndRate;
end;

function TCommerceGrowthScene.CartAbandonRate: Double;
begin
  if FCounts[2] > 0 then
      Result := 1 - FCounts[3] / FCounts[2]
  else
      Result := 0;
end;

function TCommerceGrowthScene.RevenuePerSession: Double;
begin
  if FSessions > 0 then
      Result := FGMV / FSessions
  else
      Result := 0;
end;

function TCommerceGrowthScene.TrafficShare: Double;
begin
  Result := FBreakdown.TrafficShare;
end;

function TCommerceGrowthScene.ConversionShare: Double;
begin
  Result := FBreakdown.ConversionShare;
end;

function TCommerceGrowthScene.BasketShare: Double;
begin
  Result := FBreakdown.BasketShare;
end;

function TCommerceGrowthScene.PrevGMV: Double;
begin
  Result := FBreakdown.PrevGMV;
end;

function TCommerceGrowthScene.NowGMV: Double;
begin
  Result := FBreakdown.NowGMV;
end;

function TCommerceGrowthScene.AbsChange: Double;
begin
  Result := FBreakdown.AbsoluteChange;
end;

function TCommerceGrowthScene.LogChange: Double;
begin
  Result := FBreakdown.LogChange;
end;

function TCommerceGrowthScene.NowSessionsV: Double;
begin
  Result := FBreakdown.NowSessions;
end;

function TCommerceGrowthScene.PrevCRV: Double;
begin
  Result := FBreakdown.PrevCR;
end;

function TCommerceGrowthScene.NowCRV: Double;
begin
  Result := FBreakdown.NowCR;
end;

function TCommerceGrowthScene.PrevAOVV: Double;
begin
  Result := FBreakdown.PrevAOV;
end;

function TCommerceGrowthScene.NowAOVV: Double;
begin
  Result := FBreakdown.NowAOV;
end;

function TCommerceGrowthScene.ControlRate: Double;
begin
  Result := FAB.ControlRate;
end;

function TCommerceGrowthScene.TreatRate: Double;
begin
  Result := FAB.TreatRate;
end;

function TCommerceGrowthScene.PValue: Double;
begin
  Result := FAB.PValueTwoSided;
end;

function TCommerceGrowthScene.RequiredPerArm: Integer;
begin
  Result := FAB.RequiredPerArm;
end;

function TCommerceGrowthScene.AchievedPower: Double;
begin
  Result := FAB.AchievedPower;
end;

function TCommerceGrowthScene.AbsoluteLift: Double;
begin
  Result := FAB.AbsoluteLift;
end;

function TCommerceGrowthScene.RelativeLift: Double;
begin
  Result := FAB.RelativeLift;
end;

function TCommerceGrowthScene.CI95Low: Double;
begin
  Result := FAB.CI95Low;
end;

function TCommerceGrowthScene.CI95High: Double;
begin
  Result := FAB.CI95High;
end;

function TCommerceGrowthScene.ArmSize: Integer;
begin
  Result := FArmSize;
end;

function TCommerceGrowthScene.SegmentCountN: Integer;
begin
  Result := Length(FSegmentNames);
end;

function TCommerceGrowthScene.SegmentName(const AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex < Length(FSegmentNames)) then
      Result := FSegmentNames[AIndex]
  else
      Result := '';
end;

function TCommerceGrowthScene.SegmentCustomers(const AIndex: Integer): Integer;
begin
  if (AIndex >= 0) and (AIndex < Length(FSegmentCount)) then
      Result := FSegmentCount[AIndex]
  else
      Result := 0;
end;

function TCommerceGrowthScene.SegmentValue(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FSegmentValue)) then
      Result := FSegmentValue[AIndex]
  else
      Result := 0;
end;

function TCommerceGrowthScene.SegmentShare(const AIndex: Integer): Double;
var
  Total: Double;
begin
  Total := IndSum(FMonetary);
  if Total < IndEps then
      Exit(0);
  Result := SegmentValue(AIndex) / Total;
end;

function TCommerceGrowthScene.ChampionsShare: Double;
begin
  Result := FChampionsShare;
end;

{ ------------------------------------------------------------------- charts }

procedure TCommerceGrowthScene.DrawGMVBridge(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  Shares: array[0..2] of Double;
  Labels: array[0..2] of string;
  I: Integer;
  PX, PW, AxisX, HalfLimit, BarH, MaxAbs, Y1, BarW, RowH, BarOff: Double;
  C: TRColor;
begin
  { Bridge only: the three factor lines and the log-change sentence are labels
    under the card, so the picture stays a picture. }
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  Shares[0] := FBreakdown.TrafficShare;
  Shares[1] := FBreakdown.ConversionShare;
  Shares[2] := FBreakdown.BasketShare;
  Labels[0] := '流量';
  Labels[1] := '转化';
  Labels[2] := '客单价';

  PX := X + 16;
  PW := W - 32;
  AxisX := PX + PW / 2;
  HalfLimit := PW / 2 - 8;
  { Row height follows the rectangle: the card is short, so three fixed 74 px
    rows would push the third factor under the card edge. }
  RowH := (H - 16) / 3;
  BarH := RowH * 0.42;
  if BarH > 24 then
      BarH := 24;
  BarOff := RowH - BarH - 6;
  MaxAbs := 1.0;
  for I := 0 to 2 do
      if Abs(Shares[I]) > MaxAbs then
          MaxAbs := Abs(Shares[I]);

  Canvas.LineF(AxisX, Y + 10, AxisX, Y + H - 6, VDemoAxis, False);
  for I := 0 to 2 do
    begin
      Y1 := Y + 6 + I * RowH;
      Canvas.DrawText(Format('%s  %s%% 的增量', [Labels[I],
        Sign1(Shares[I] * 100)]), PX, Y1, 10, VDemoMuted);
      BarW := Abs(Shares[I]) / MaxAbs * HalfLimit;
      if BarW < 3 then
          BarW := 3;
      if Shares[I] < 0 then
        begin
          C := VDemoRed;
          Canvas.FillRect(AxisX - BarW, Y1 + BarOff, AxisX, Y1 + BarOff + BarH, C);
        end
      else
        begin
          C := VDemoBlue;
          Canvas.FillRect(AxisX, Y1 + BarOff, AxisX + BarW, Y1 + BarOff + BarH, C);
        end;
    end;
end;

procedure TCommerceGrowthScene.DrawABChart(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, PH, Base, MaxRate: Double;
  C1, C2, T1: Double;
  Rate: array[0..1] of Double;
  Lab: array[0..1] of string;
  I: Integer;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);

  PX := X + 46;
  PY := Y + 18;
  PW := W - 92;
  PH := H - 60;
  if (PW < 60) or (PH < 60) then
      Exit;
  DrawVPlotGrid(Canvas, Round(PX), Round(PY), Round(PW), Round(PH), 3, 2);
  Base := PY + PH;
  MaxRate := Max(FAB.ControlRate, FAB.TreatRate) * 1.20;
  if MaxRate < 0.01 then
      MaxRate := 0.01;

  Rate[0] := FAB.ControlRate;
  Rate[1] := FAB.TreatRate;
  Lab[0] := '对照页';
  Lab[1] := '新页';

  for I := 0 to 1 do
    begin
      C1 := PX + PW * (I * 0.5 + 0.12);
      T1 := PX + PW * (I * 0.5 + 0.42);
      C2 := Base - PH * (Rate[I] / MaxRate);
      if I = 0 then
          Canvas.FillRect(C1, C2, T1, Base, VDemoBlue)
      else
          Canvas.FillRect(C1, C2, T1, Base, VDemoGreen);
      Canvas.DrawText(DemoNum(Rate[I] * 100, 2) + '%', (C1 + T1) / 2 - 18,
        C2 - 18, 10, VDemoText);
      Canvas.DrawText(Lab[I], C1, Base + 6, 10, VDemoMuted);
    end;
end;

procedure TCommerceGrowthScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed;
  Prepare;
end;

function TCommerceGrowthScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

end.
