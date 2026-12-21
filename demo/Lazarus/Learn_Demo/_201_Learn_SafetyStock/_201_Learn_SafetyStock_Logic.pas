unit _201_Learn_SafetyStock_Logic;

{$MODE DELPHI}{$H+}

{ Supply-chain inventory demo.

  Business question: how much safety stock actually buys the promised service
  level, and what does the last 1% of availability cost?
  Method: empirical demand distribution -> normal z -> safety stock, EOQ and
  reorder point.  This is the standard planning stack used by retail and
  spare-parts planners; the chart deliberately shows the trade-off rather than
  a single "optimal" number. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.MemoryRaster, LearnDemo.Compat;

const
  SAFETY_DAYS = 365;
  SAFETY_CHART_WIDTH = 940;
  SAFETY_CHART_HEIGHT = 680;

type
  TSafetyStockModel = record
    OK: Boolean;
    Message: string;
    Demand: TLVec;
    Count: Integer;
    MeanDemand: Double;
    DemandSigma: Double;
    LeadTimeDays: Double;
    ServiceLevel: Double;
    ZValue: Double;
    Eoq: Double;
    SafetyStock: Double;
    ReorderPoint: Double;
    AverageInventory: Double;
    AnnualDemand: Double;
    HoldingCost: Double;
    OrderingCost: Double;
    TotalCost: Double;
    ExpectedShortage: Double;
    FillRate: Double;
    StockoutRisk: Double;
  end;

function GenerateDemandSeries(const Days, Seed: Integer; out Demand: TLVec): Boolean;
function PlanSafetyStock(const Demand: TLVec; const LeadTimeDays,
  ServiceLevel: Double; out Model: TSafetyStockModel): Boolean;
function BuildSafetyStockChart(const Model: TSafetyStockModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildDemandText(const Demand: TLVec): string;
function BuildSafetyStockReport(const Model: TSafetyStockModel): string;
function ExportSafetyStockCSV(const Model: TSafetyStockModel;
  const FileName: string): Boolean;
{ Generates the demand series, plans the safety stock and renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function NumText(const V: Double; const Digits: Integer = 4): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 12) then
      D := 4;
  Result := FormatFloat('0.' + StringOfChar('#', D), V);
  Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
end;

function GaussNoise: Double;
var
  U1, U2: Double;
begin
  U1 := 0.0001 + TMT19937.Random * 0.9998;
  U2 := TMT19937.Random;
  Result := Sqrt(-2.0 * Ln(U1)) * Cos(2.0 * Pi * U2);
end;

function NormalPdf(const Z: Double): Double;
begin
  Result := Exp(-0.5 * Z * Z) / Sqrt(2.0 * Pi);
end;

function GenerateDemandSeries(const Days, Seed: Integer; out Demand: TLVec): Boolean;
var
  I: Integer;
  D: Double;
begin
  Result := False;
  SetLength(Demand, 0);
  if Days < 30 then
      Exit;
  TMT19937.SetSeed(Seed);
  SetLength(Demand, Days);
  for I := 0 to Days - 1 do
    begin
      { Annual seasonality + a monthly campaign pulse + execution noise.
        The planner sees only the resulting daily demand, not the decomposition. }
      D := 118.0 + 16.0 * Sin(2.0 * Pi * I / 365.0) +
        9.0 * Sin(2.0 * Pi * I / 30.0) + 14.0 * GaussNoise;
      Demand[I] := Max(25.0, D);
    end;
  Result := True;
end;

function ComputeMean(const V: TLVec): Double;
var
  I: Integer;
begin
  Result := 0;
  if Length(V) = 0 then
      Exit;
  for I := 0 to High(V) do
      Result := Result + V[I];
  Result := Result / Length(V);
end;

function ComputeSampleStd(const V: TLVec; const MeanValue: Double): Double;
var
  I: Integer;
  S: Double;
begin
  Result := 0;
  if Length(V) < 2 then
      Exit;
  S := 0;
  for I := 0 to High(V) do
      S := S + Sqr(V[I] - MeanValue);
  Result := Sqrt(S / (Length(V) - 1));
end;

function PlanSafetyStock(const Demand: TLVec; const LeadTimeDays,
  ServiceLevel: Double; out Model: TSafetyStockModel): Boolean;
var
  SigmaLT, Shortage, PhiZ, CdfZ, G: Double;
begin
  Result := False;
  Model := Default(TSafetyStockModel);
  Model.Message := '';
  if Length(Demand) < 30 then
    begin
      Model.Message := 'need at least 30 demand observations';
      Exit;
    end;
  if (LeadTimeDays <= 0) or (ServiceLevel <= 0) or (ServiceLevel >= 1) then
    begin
      Model.Message := 'lead time and service level must be positive / below 100%';
      Exit;
    end;

  Model.Demand := Demand;
  Model.Count := Length(Demand);
  Model.MeanDemand := ComputeMean(Demand);
  Model.DemandSigma := ComputeSampleStd(Demand, Model.MeanDemand);
  Model.LeadTimeDays := LeadTimeDays;
  Model.ServiceLevel := ServiceLevel;
  Model.ZValue := InvNormalDistribution(ServiceLevel);
  Model.AnnualDemand := Model.MeanDemand * 365.0;

  { EOQ uses annual demand, order cost and annual holding cost per unit.
    Safety stock uses the demand standard deviation over the lead-time window,
    assuming independent daily demand. }
  Model.Eoq := Sqrt(2.0 * Model.AnnualDemand * 250.0 / 2.4);
  Model.SafetyStock := Model.ZValue * Model.DemandSigma * Sqrt(LeadTimeDays);
  Model.ReorderPoint := Model.MeanDemand * LeadTimeDays + Model.SafetyStock;
  Model.AverageInventory := Model.Eoq / 2.0 + Model.SafetyStock;
  Model.HoldingCost := Model.AverageInventory * 2.4;
  Model.OrderingCost := Model.AnnualDemand / Model.Eoq * 250.0;
  Model.TotalCost := Model.HoldingCost + Model.OrderingCost;

  { Cycle service level is the probability of no stock-out in a replenishment
    cycle.  Fill rate is different: it is the fraction of demand met from stock. }
  SigmaLT := Model.DemandSigma * Sqrt(LeadTimeDays);
  PhiZ := NormalPdf(Model.ZValue);
  CdfZ := NormalDistribution(Model.ZValue);
  G := PhiZ - Model.ZValue * (1.0 - CdfZ);
  Shortage := SigmaLT * Max(G, 0.0);
  Model.ExpectedShortage := Shortage;
  if Model.Eoq > 1.0E-9 then
      Model.FillRate := Min(1.0, Max(0.0, 1.0 - Shortage / Model.Eoq))
  else
      Model.FillRate := 0;
  Model.StockoutRisk := 1.0 - ServiceLevel;
  Model.OK := True;
  Model.Message := Format('mean=%.1f  sigma=%.1f  z=%.3f',
    [Model.MeanDemand, Model.DemandSigma, Model.ZValue]);
  Result := True;
end;

function BuildDemandText(const Demand: TLVec): string;
var
  I: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('day,daily_demand');
    for I := 0 to High(Demand) do
        Lines.Add(IntToStr(I + 1) + ',' + NumText(Demand[I], 2));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildSafetyStockReport(const Model: TSafetyStockModel): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('SAFETY STOCK / SERVICE-LEVEL TRADE-OFF');
    Lines.Add('----------------------------------------');
    Lines.Add(Format('observations       : %d days', [Model.Count]));
    Lines.Add(Format('mean daily demand  : %.1f units', [Model.MeanDemand]));
    Lines.Add(Format('daily sigma        : %.1f units', [Model.DemandSigma]));
    Lines.Add(Format('lead time          : %.0f days', [Model.LeadTimeDays]));
    Lines.Add(Format('cycle service      : %.1f%%  (z=%.3f)', [Model.ServiceLevel * 100, Model.ZValue]));
    Lines.Add('');
    Lines.Add(Format('EOQ                : %.0f units', [Model.Eoq]));
    Lines.Add(Format('safety stock       : %.0f units', [Model.SafetyStock]));
    Lines.Add(Format('reorder point      : %.0f units', [Model.ReorderPoint]));
    Lines.Add(Format('average inventory  : %.0f units', [Model.AverageInventory]));
    Lines.Add(Format('annual holding     : $%.0f', [Model.HoldingCost]));
    Lines.Add(Format('annual ordering    : $%.0f', [Model.OrderingCost]));
    Lines.Add(Format('relevant cost      : $%.0f', [Model.TotalCost]));
    Lines.Add('');
    Lines.Add(Format('cycle stock-out risk: %.1f%%', [Model.StockoutRisk * 100]));
    Lines.Add(Format('expected shortage  : %.2f units / cycle', [Model.ExpectedShortage]));
    Lines.Add(Format('fill rate          : %.2f%%', [Model.FillRate * 100]));
    Lines.Add('');
    Lines.Add('Read the knee: from 95% to 99.5% the safety stock rises faster than');
    Lines.Add('the fill-rate benefit.  Do not sell a service-level target without the');
    Lines.Add('inventory and stock-out cost behind it.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildSafetyStockChart(const Model: TSafetyStockModel;
  const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 56;
  TOP_Y = 118;
  TOP_W = 540;
  TOP_H = 214;
  BOT_Y = 378;
  BOT_H = 150;
  PANEL_X = 620;
  PANEL_Y = 104;
  PANEL_W = 300;
  PANEL_H = 462;
  BINS = 20;
var
  I, B, MaxCount: Integer;
  MinD, MaxD, BinW, D, X1, Y1, X2: Double;
  Hist: array [0 .. BINS - 1] of Integer;
  Service, Stock, SX, SY, Z, MaxStock: Double;
  PrevX, PrevY: Double;

  function MapDemand(const D: Double): Double;
  begin
    Result := LEFT_X + (D - MinD) / (MaxD - MinD) * TOP_W;
  end;

  function MapCount(const C: Integer): Double;
  begin
    Result := TOP_Y + TOP_H - C / MaxCount * TOP_H;
  end;

  function MapService(const S: Double): Double;
  begin
    Result := LEFT_X + (S - 0.80) / 0.195 * TOP_W;
  end;

  function MapStock(const V: Double): Double;
  begin
    Result := BOT_Y + BOT_H - V / MaxStock * BOT_H;
    if Result < BOT_Y then Result := BOT_Y
    else if Result > BOT_Y + BOT_H then Result := BOT_Y + BOT_H;
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Safety stock - the price of a service-level promise',
    'More availability is not free. Find the knee before you promise 99.5%.',
    'Daily demand -> sigma -> normal z -> safety stock, EOQ and reorder point.',
    DemoAccentAmber);

  MinD := Model.Demand[0];
  MaxD := Model.Demand[0];
  for I := 1 to High(Model.Demand) do
    begin
      MinD := Min(MinD, Model.Demand[I]);
      MaxD := Max(MaxD, Model.Demand[I]);
    end;
  MinD := Floor(MinD / 10.0) * 10.0;
  MaxD := Ceil(MaxD / 10.0) * 10.0;
  if MaxD <= MinD then
      MaxD := MinD + 10.0;

  for B := 0 to BINS - 1 do
      Hist[B] := 0;
  BinW := (MaxD - MinD) / BINS;
  for I := 0 to High(Model.Demand) do
    begin
      B := Trunc((Model.Demand[I] - MinD) / BinW);
      if B < 0 then B := 0;
      if B >= BINS then B := BINS - 1;
      Inc(Hist[B]);
    end;
  MaxCount := 1;
  for B := 0 to BINS - 1 do
      MaxCount := Max(MaxCount, Hist[B]);

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 30,
    DemoPanel);
  Result.DrawText('Daily demand distribution', LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, 4, 5);
  DrawAxisLabels(Result, LEFT_X, TOP_Y, TOP_W, TOP_H,
    NumText(MinD, 0), NumText(MaxD, 0), '0', IntToStr(MaxCount));
  for B := 0 to BINS - 1 do
    begin
      X1 := LEFT_X + B * TOP_W / BINS + 2;
      X2 := LEFT_X + (B + 1) * TOP_W / BINS - 2;
      Y1 := MapCount(Hist[B]);
      Result.FillRect(Round(X1), Round(Y1), Round(X2), TOP_Y + TOP_H,
        RasterColor(68, 126, 188, 220));
    end;

  { Normal overlay: the visual check that the normal-z formula is not being
    applied to a distribution with a wildly different shape. }
  PrevX := LEFT_X;
  PrevY := TOP_Y + TOP_H;
  for I := 0 to 120 do
    begin
      D := MinD + (MaxD - MinD) * I / 120.0;
      Z := (D - Model.MeanDemand) / Max(Model.DemandSigma, 1.0E-9);
      X1 := MapDemand(D);
      Y1 := TOP_Y + TOP_H - (NormalPdf(Z) / Max(Model.DemandSigma, 1.0E-9)) *
        Model.Count * BinW * TOP_H / MaxCount;
      if I = 0 then
          Result.LineF(X1, Y1, X1, Y1, DemoAccentAmber, False)
      else
          Result.LineF(PrevX, PrevY, X1, Y1, DemoAccentAmber, False);
      PrevX := X1;
      PrevY := Y1;
    end;
  Result.DrawText('mean ' + NumText(Model.MeanDemand, 1) + '  sigma ' +
    NumText(Model.DemandSigma, 1), LEFT_X + 8, TOP_Y + 8, 9, DemoAccentAmber);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 30,
    DemoPanel);
  Result.DrawText('Safety stock vs cycle service level', LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, BOT_Y, TOP_W, BOT_H, 3, 5);
  { The vertical scale is derived from the very same inverse-normal call that
    the curve uses at its 99.5% right edge; a hard-coded 2.8 z factor let the
    curve run out of the plot box.  The clamp is a second guard. }
  MaxStock := InvNormalDistribution(0.995) * Model.DemandSigma *
    Sqrt(Model.LeadTimeDays) * 1.06;
  if MaxStock < 1.0 then MaxStock := 1.0;
  PrevX := MapService(0.80);
  PrevY := MapStock(InvNormalDistribution(0.80) * Model.DemandSigma * Sqrt(Model.LeadTimeDays));
  for I := 0 to 160 do
    begin
      Service := 0.80 + 0.195 * I / 160.0;
      Stock := InvNormalDistribution(Service) * Model.DemandSigma * Sqrt(Model.LeadTimeDays);
      SX := MapService(Service);
      SY := MapStock(Stock);
      if I = 0 then
          Result.LineF(SX, SY, SX, SY, DemoAccentAmber, False)
      else
          Result.LineF(PrevX, PrevY, SX, SY, DemoAccentAmber, False);
      PrevX := SX;
      PrevY := SY;
    end;
  SX := MapService(Model.ServiceLevel);
  SY := MapStock(Model.SafetyStock);
  Result.FillRect(Round(SX) - 4, Round(SY) - 4, Round(SX) + 5, Round(SY) + 5,
    DemoAccentGreen);
  Result.DrawText('95%', Round(SX) + 7, Round(SY) - 10, 9, DemoAccentGreen);
  Result.DrawText('service level', LEFT_X + TOP_W - 74, BOT_Y + BOT_H + 8, 9, DemoMuted);
  Result.DrawText('units', LEFT_X - 28, BOT_Y + 4, 9, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'Service level is a promise with a working-capital price. The knee shows ' +
    'where another nine of availability stops paying for itself.',
    'Retail replenishment, spare parts, pharma safety stock, e-commerce DCs.',
    'Demand history -> empirical sigma -> normal z -> safety stock -> EOQ / ROP.',
    'Lead-time variability is ignored here. Demand sigma is backward-looking. ' +
    'Cycle service differs from fill rate; holding cost excludes stock-out loss.',
    DemoAccentAmber);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['EOQ', 'SAFETY STOCK', 'REORDER POINT', 'FILL RATE'],
    [FmtNum(Model.Eoq, 0) + ' u', FmtNum(Model.SafetyStock, 0) + ' u',
     FmtNum(Model.ReorderPoint, 0) + ' u', FmtPct(Model.FillRate, 2)],
    ['order quantity', 'buffer at 95%', 'trigger point', 'demand met from stock'],
    DemoAccentAmber);

  DrawDemoFooter(Result,
    'Synthetic daily demand. Lead time is fixed; a real planner must stress it.');
end;

function ExportSafetyStockCSV(const Model: TSafetyStockModel;
  const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('day,daily_demand');
    for I := 0 to High(Model.Demand) do
        Lines.Add(IntToStr(I + 1) + ',' + NumText(Model.Demand[I], 2));
    Lines.Add('');
    Lines.Add('metric,value');
    Lines.Add('eoq,' + NumText(Model.Eoq, 0));
    Lines.Add('safety_stock,' + NumText(Model.SafetyStock, 0));
    Lines.Add('reorder_point,' + NumText(Model.ReorderPoint, 0));
    Lines.Add('fill_rate,' + NumText(Model.FillRate, 4));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Demand: TLVec;
  Model: TSafetyStockModel;
begin
  Result := nil;
  if not GenerateDemandSeries(SAFETY_DAYS, 20261124, Demand) then
      Exit;
  if not PlanSafetyStock(Demand, 7.0, 0.95, Model) then
      Exit;
  Result := BuildSafetyStockChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Demand: TLVec;
  Model: TSafetyStockModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  try
    Pass := GenerateDemandSeries(SAFETY_DAYS, 20261124, Demand) and Pass;
    Pass := PlanSafetyStock(Demand, 7.0, 0.95, Model) and Pass;
    Lines.Add('SAFETY STOCK SELFTEST');
    Lines.Add('---------------------');
    Lines.Add(Format('days=%d', [Model.Count]));
    Lines.Add(Format('mean=%.4f', [Model.MeanDemand]));
    Lines.Add(Format('sigma=%.4f', [Model.DemandSigma]));
    Lines.Add(Format('z=%.4f', [Model.ZValue]));
    Lines.Add(Format('eoq=%.4f', [Model.Eoq]));
    Lines.Add(Format('safety_stock=%.4f', [Model.SafetyStock]));
    Lines.Add(Format('reorder_point=%.4f', [Model.ReorderPoint]));
    Lines.Add(Format('fill_rate=%.6f', [Model.FillRate]));
    Lines.Add(Format('total_cost=%.2f', [Model.TotalCost]));
    if not Model.OK then Pass := False;
    if (Model.MeanDemand < 90.0) or (Model.MeanDemand > 150.0) then Pass := False;
    if (Model.DemandSigma < 12.0) or (Model.DemandSigma > 35.0) then Pass := False;
    if Model.Eoq < 2000.0 then Pass := False;
    if Model.SafetyStock <= 0.0 then Pass := False;
    if Model.ReorderPoint <= Model.SafetyStock then Pass := False;
    if Model.FillRate < 0.98 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

