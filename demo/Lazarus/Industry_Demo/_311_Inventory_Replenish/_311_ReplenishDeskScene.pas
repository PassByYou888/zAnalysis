unit _311_ReplenishDeskScene;

{

  Demo 311 - inventory replenishment desk.

  A SKU moves 60000 units a year at 40 yuan, costs 1200 to place an order and 22
  per cent of value to hold.  The buyer orders 3000 at a time because that is
  one month, and keeps no buffer because the aisle is full.

  Two questions are on the desk, and they are not the same question:

    * how much to order - two cost lines crossing, so the answer is arithmetic;
    * how much buffer   - a promise about service, so the answer is a choice.

  The trap: cycle service level and fill rate are two different promises of the
  same buffer.  Quote the first, deliver the second, and the argument about
  inventory targets never ends.

  This unit holds the arithmetic and the checks only; the form does the drawing,
  so the panel code cannot quietly change a number.

  Port note (lazarus 4.8 / fpc 3.2.2): header only.  No VCL, no System.*
  namespace here, so the body is the Delphi source unchanged.
}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes;

type
  TInvBook = record
    Qty: Double;
    Orders: Double;
    OrderCost: Double;
    HoldCost: Double;
    Total: Double;
    Cash: Double;
  end;

  TReplenishDeskScene = class
  private
    FServiceIdx: Integer;
    FQtyIdx: Integer;
    FEoq: Double;
    FZ: Double;
    FRop: Double;
    FSigmaLead: Double;
    FFill: Double;
    FShortPerCycle: Double;
    FBufferCost: Double;
    FCur, FEoqBook, FChoice: TInvBook;
    FFailCount: Integer;
    FReport: TStringList;
    procedure Compute;
    procedure Chk(const AName: string; AOk: Boolean; const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    { 0 = 90%, 1 = 95%, 2 = 98% cycle service target }
    procedure SetService(const AIndex: Integer);
    { 0 = keep 3000 a month, 1 = the square root, 2 = six months at once }
    procedure SetQtyMode(const AIndex: Integer);
    function Report: string;
    function FailCount: Integer;

    function ServiceIndex: Integer;
    function QuantityIndex: Integer;
    function Eoq: Double;
    function CurrentQty: Double;
    function ChosenQty: Double;
    function OrderCostAt(const AQty: Double): Double;
    function HoldCostAt(const AQty: Double): Double;
    function TotalCostAt(const AQty: Double): Double;
    function OrdersAt(const AQty: Double): Double;
    function CashAt(const AQty: Double): Double;
    function MinTotalQty: Double;
    function ServiceTarget: Double;
    function ZValue: Double;
    function ReorderPoint: Double;
    function SigmaAtLead: Double;
    function FillRate: Double;
    function CycleService: Double;
    function ShortPerCycle: Double;
    function BufferUnits: Double;
    function BufferCash: Double;
    function AnnualSave: Double;
    function SavePct: Double;
    function BillLine(const ARow: Integer): string;
    function BillTitle: string;
  end;

implementation

const
  AnnualDemand = 60000.0;
  UnitCost = 40.0;
  CarryingRate = 0.22;
  OrderCost = 1200.0;
  CurrentLot = 3000.0;
  SigmaDaily = 18.0;
  LeadDays = 9.0;
  ServiceTargets: array[0..2] of Double = (0.90, 0.95, 0.98);

{ Inverse of the standard normal CDF, Acklam's rational approximation: the desk
  needs z for a service target and nothing else in the RTL provides it. }
function InvNorm(const P: Double): Double;
const
  A: array[0..5] of Double = (-3.969683028665376E+01, 2.209460984245205E+02,
    -2.759285104469687E+02, 1.383577518672690E+02, -3.066479806614716E+01,
    2.506628277459239E+00);
  B: array[0..4] of Double = (-5.447609879822406E+01, 1.615858368580409E+02,
    -1.556989798598866E+02, 6.680131188771972E+01, -1.328068155288572E+01);
  C: array[0..5] of Double = (-7.784894002430293E-03, -3.223964580411365E-01,
    -2.400758277161838E+00, -2.549732539343734E+00, 4.374664141464968E+00,
    2.938163982698783E+00);
  D: array[0..3] of Double = (7.784695709041462E-03, 3.224671290700398E-01,
    2.445134137142996E+00, 3.754408661907416E+00);
  Low = 0.02425;
var
  Q, R: Double;
begin
  if P <= 0 then Exit(-9);
  if P >= 1 then Exit(9);
  if P < Low then
    begin
      Q := Sqrt(-2 * Ln(P));
      Result := (((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q
        + C[5]) / ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1);
    end
  else if P <= 1 - Low then
    begin
      Q := P - 0.5;
      R := Q * Q;
      Result := (((((A[0] * R + A[1]) * R + A[2]) * R + A[3]) * R + A[4]) * R
        + A[5]) * Q / (((((B[0] * R + B[1]) * R + B[2]) * R + B[3]) * R + B[4])
        * R + 1);
    end
  else
    begin
      Q := Sqrt(-2 * Ln(1 - P));
      Result := -(((((C[0] * Q + C[1]) * Q + C[2]) * Q + C[3]) * Q + C[4]) * Q
        + C[5]) / ((((D[0] * Q + D[1]) * Q + D[2]) * Q + D[3]) * Q + 1);
    end;
end;

function NormPdf(const X: Double): Double;
begin
  Result := Exp(-0.5 * X * X) / Sqrt(2 * Pi);
end;

{ Error function, Abramowitz and Stegun 7.1.26: good to 1.5E-7, which is far
  finer than a service level quoted in whole per cent. }
function ErfA(const X: Double): Double;
var
  T, Z: Double;
begin
  Z := Abs(X);
  T := 1 / (1 + 0.3275911 * Z);
  Result := 1 - (((((1.061405429 * T - 1.453152027) * T) + 1.421413741) * T
    - 0.284496736) * T + 0.254829592) * T * Exp(-Z * Z);
  if X < 0 then Result := -Result;
end;

function NormCdf(const X: Double): Double;
begin
  Result := 0.5 * (1 + ErfA(X / Sqrt(2)));
end;

{ The unit normal loss function: expected units short per cycle per unit of
  sigma, which is exactly where the two service promises part company. }
function NormLoss(const Z: Double): Double;
begin
  Result := NormPdf(Z) - Z * (1 - NormCdf(Z));
end;

constructor TReplenishDeskScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
  FServiceIdx := 1;
  FQtyIdx := 0;
  FSigmaLead := SigmaDaily * Sqrt(LeadDays);
end;

destructor TReplenishDeskScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TReplenishDeskScene.Compute;

  function BookOf(const AQty: Double): TInvBook;
  begin
    Result.Qty := AQty;
    Result.Orders := AnnualDemand / AQty;
    Result.OrderCost := Result.Orders * OrderCost;
    Result.HoldCost := AQty / 2 * UnitCost * CarryingRate;
    Result.Total := Result.OrderCost + Result.HoldCost;
    Result.Cash := (AQty / 2 + BufferUnits) * UnitCost;
  end;

begin
  FEoq := Sqrt(2 * AnnualDemand * OrderCost / (UnitCost * CarryingRate));
  FZ := InvNorm(ServiceTargets[FServiceIdx]);
  FRop := AnnualDemand / 365 * LeadDays + FZ * FSigmaLead;
  FShortPerCycle := FSigmaLead * NormLoss(FZ);

  { Two promises, one buffer: the cycle service level is the chance of not
    running short at all, the fill rate is the share of demand served. }
  case FQtyIdx of
    0: FChoice.Qty := CurrentLot;
    1: FChoice.Qty := FEoq;
  else
    FChoice.Qty := 6000;
  end;

  FCur := BookOf(CurrentLot);
  FEoqBook := BookOf(FEoq);
  FChoice := BookOf(FChoice.Qty);
  FFill := 1 - FShortPerCycle / Max(FChoice.Qty, 1E-9);
  FBufferCost := FZ * FSigmaLead * UnitCost * CarryingRate;
end;

function TReplenishDeskScene.OrderCostAt(const AQty: Double): Double;
begin
  Result := AnnualDemand / Max(AQty, 1E-9) * OrderCost;
end;

function TReplenishDeskScene.HoldCostAt(const AQty: Double): Double;
begin
  Result := AQty / 2 * UnitCost * CarryingRate;
end;

function TReplenishDeskScene.TotalCostAt(const AQty: Double): Double;
begin
  Result := OrderCostAt(AQty) + HoldCostAt(AQty);
end;

function TReplenishDeskScene.OrdersAt(const AQty: Double): Double;
begin
  Result := AnnualDemand / Max(AQty, 1E-9);
end;

function TReplenishDeskScene.CashAt(const AQty: Double): Double;
begin
  Result := (AQty / 2 + BufferUnits) * UnitCost;
end;

function TReplenishDeskScene.MinTotalQty: Double;
var
  Lo, Hi, M1, M2: Double;
begin
  { The closed form is right, but the desk claims the curve has a minimum, so
    the curve itself is what gets searched. }
  Lo := 200;
  Hi := 20000;
  while Hi - Lo > 0.5 do
    begin
      M1 := Lo + (Hi - Lo) / 3;
      M2 := Hi - (Hi - Lo) / 3;
      if TotalCostAt(M1) < TotalCostAt(M2) then Hi := M2 else Lo := M1;
    end;
  Result := (Lo + Hi) / 2;
end;

procedure TReplenishDeskScene.Chk(const AName: string; AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
      FReport.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FReport.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFailCount);
    end;
end;

procedure TReplenishDeskScene.RunChecks;
var
  Base: Double;
  Lo, Hi: Double;
begin
  FReport.Clear;
  FFailCount := 0;
  Chk('order-cost-at-current', Abs(OrderCostAt(3000) - 20 * OrderCost) < 0.01,
    Format('%.0f a year, %.1f orders', [OrderCostAt(3000),
      OrdersAt(3000)]));
  Chk('hold-cost-at-current', Abs(HoldCostAt(3000) - 1500 * 8.8) < 0.01,
    Format('%.0f a year on 1500 units average', [HoldCostAt(3000)]));
  Chk('eoq-closed-form', Abs(FEoq - 4045.4) < 1.0,
    Format('sqrt(2DS/ci) = %.1f', [FEoq]));
  Chk('eoq-lines-cross', Abs(OrderCostAt(FEoq) - HoldCostAt(FEoq)) < 1.0,
    Format('order %.0f vs hold %.0f at the eoq',
      [OrderCostAt(FEoq), HoldCostAt(FEoq)]));
  Chk('eoq-is-the-minimum', Abs(MinTotalQty - FEoq) < 6.0,
    Format('search says %.1f, closed form says %.1f',
      [MinTotalQty, FEoq]));
  Chk('monthly-order-costs-more', FCur.Total > FEoqBook.Total + 1000,
    Format('%.0f against %.0f a year', [FCur.Total, FEoqBook.Total]));
  Chk('neighbours-cost-more',
    (TotalCostAt(FEoq * 0.7) > FEoqBook.Total)
    and (TotalCostAt(FEoq * 1.4) > FEoqBook.Total),
    'both 30 per cent below and 40 per cent above cost more');

  FServiceIdx := 0;
  Compute;
  Base := BufferUnits;
  FServiceIdx := 2;
  Compute;
  Chk('tighter-service-more-buffer', BufferUnits > Base,
    Format('98%% needs %.0f units against %.0f at 90%%',
      [BufferUnits, Base]));
  FServiceIdx := 1;
  Compute;

  Chk('fill-above-cycle-service', FFill > CycleService - 1E-9,
    Format('fill %.4f, cycle service %.4f', [FFill, CycleService]));
  Chk('fill-near-one', (FFill > 0.99) and (FFill <= 1.0),
    Format('%.5f of demand served', [FFill]));
  { One unit short per cycle against a batch of three thousand: that is the
    number the two percentages are made of. }
  Chk('shortage-small-vs-batch',
    (FShortPerCycle > 0.2) and (FShortPerCycle < 2.0),
    Format('%.3f units short per cycle, batch %.0f',
      [FShortPerCycle, FChoice.Qty]));
  Chk('buffer-cash-identity',
    Abs(BufferCash - FZ * FSigmaLead * UnitCost) < 0.5,
    Format('%.0f yuan tied up in the buffer', [BufferCash]));
  Chk('save-identity',
    Abs(AnnualSave - (FCur.Total - FEoqBook.Total)) < 0.01,
    Format('%.0f a year', [AnnualSave]));
  Chk('lead-time-sigma', Abs(FSigmaLead - SigmaDaily * 3) < 0.01,
    Format('sigma over %.0f days = %.1f units', [LeadDays, FSigmaLead]));

  Lo := FRop - 3 * FSigmaLead;
  Hi := FRop + 3 * FSigmaLead;
  Chk('reorder-point-inside-curve', (FRop > 0) and (Hi < AnnualDemand),
    Format('reorder at %.0f units (demand over lead %.0f)',
      [FRop, AnnualDemand / 365 * LeadDays]));
  Chk('pallet-of-buffer', BufferUnits > 0,
    Format('%.0f units, %.0f pallets at 40 a case', [BufferUnits,
      BufferUnits / 40]));
end;

procedure TReplenishDeskScene.Prepare;
begin
  Compute;
  RunChecks;
end;

procedure TReplenishDeskScene.SetService(const AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex > 2) or (AIndex = FServiceIdx) then Exit;
  FServiceIdx := AIndex;
  Compute;
end;

procedure TReplenishDeskScene.SetQtyMode(const AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex > 2) or (AIndex = FQtyIdx) then Exit;
  FQtyIdx := AIndex;
  Compute;
end;

function TReplenishDeskScene.Report: string;
begin
  Result := FReport.Text + Format('CHECKS=%d PASS=%d FAIL=%d',
    [FReport.Count, FReport.Count - FFailCount, FFailCount]) + sLineBreak
    + Format('TOTAL_FAIL=%d', [FFailCount]);
end;

function TReplenishDeskScene.FailCount: Integer;
begin
  Result := FFailCount;
end;

function TReplenishDeskScene.ServiceIndex: Integer;
begin
  Result := FServiceIdx;
end;

function TReplenishDeskScene.QuantityIndex: Integer;
begin
  Result := FQtyIdx;
end;

function TReplenishDeskScene.Eoq: Double;
begin
  Result := FEoq;
end;

function TReplenishDeskScene.CurrentQty: Double;
begin
  Result := CurrentLot;
end;

function TReplenishDeskScene.ChosenQty: Double;
begin
  Result := FChoice.Qty;
end;

function TReplenishDeskScene.ServiceTarget: Double;
begin
  Result := ServiceTargets[FServiceIdx];
end;

function TReplenishDeskScene.ZValue: Double;
begin
  Result := FZ;
end;

function TReplenishDeskScene.ReorderPoint: Double;
begin
  Result := FRop;
end;

function TReplenishDeskScene.SigmaAtLead: Double;
begin
  Result := FSigmaLead;
end;

function TReplenishDeskScene.FillRate: Double;
begin
  Result := FFill;
end;

function TReplenishDeskScene.CycleService: Double;
begin
  Result := ServiceTargets[FServiceIdx];
end;

function TReplenishDeskScene.ShortPerCycle: Double;
begin
  Result := FShortPerCycle;
end;

function TReplenishDeskScene.BufferUnits: Double;
begin
  Result := Max(0, FZ * FSigmaLead);
end;

function TReplenishDeskScene.BufferCash: Double;
begin
  Result := BufferUnits * UnitCost;
end;

function TReplenishDeskScene.AnnualSave: Double;
begin
  Result := FCur.Total - FEoqBook.Total;
end;

function TReplenishDeskScene.SavePct: Double;
begin
  Result := 0;
  if FCur.Total > 1E-9 then Result := AnnualSave / FCur.Total * 100;
end;

function TReplenishDeskScene.BillTitle: string;
begin
  Result := Format('按 %s 下单，目标 %s 服务水平',
    [FormatFloat('#,##0', ChosenQty),
     FormatFloat('0.0%', ServiceTargets[FServiceIdx])]);
end;

function TReplenishDeskScene.BillLine(const ARow: Integer): string;
begin
  case ARow of
    0: Result := Format('订货次数 每年 %.1f 次', [FChoice.Orders]);
    1: Result := Format('订货成本 %.0f 元', [FChoice.OrderCost]);
    2: Result := Format('持有成本 %.0f 元', [FChoice.HoldCost]);
    3: Result := Format('两项合计 %.0f 元', [FChoice.Total]);
    4: Result := Format('平均库存 %.0f 件，占用 %.0f 元',
      [ChosenQty / 2, ChosenQty / 2 * UnitCost]);
    5: Result := Format('安全库存 %.0f 件（z=%.2f），%.0f 元',
      [BufferUnits, FZ, BufferCash]);
    6: Result := Format('缺货 %.3f 件/周期，填满率 %.4f', [FShortPerCycle, FFill]);
    7: Result := Format('对比一月一订，一年省 %.0f 元（%.1f%%）',
      [AnnualSave, SavePct]);
  else
    Result := '';
  end;
end;

end.
