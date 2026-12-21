unit _194_Learn_PricingElasticity_Logic;

{$MODE DELPHI}{$H+}

{ Commercial pricing demo.

  Business question: at which price does unit demand and revenue peak?
  Method: fit a linear price-demand curve (the same formula engine used by
  FormulaLab), then use the closed-form vertex of the resulting revenue
  parabola.  The demo deliberately keeps the model simple enough that a
  category manager can read the formula and challenge the assumptions. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn.Formula, Z.MemoryRaster,
  LearnDemo.Compat;

const
  PRICING_SAMPLE_COUNT = 56;
  PRICING_CHART_WIDTH = 940;
  PRICING_CHART_HEIGHT = 680;

type
  TPricingPoint = record
    Price: Double;
    Units: Double;
  end;

  TPricingPoints = array of TPricingPoint;

  TPricingModel = record
    OK: Boolean;
    Message: string;
    Points: TPricingPoints;
    Fit: TFormulaFit;
    Slope: Double;
    Intercept: Double;
    CurrentPrice: Double;
    CurrentUnits: Double;
    CurrentRevenue: Double;
    CurrentElasticity: Double;
    OptimalPrice: Double;
    OptimalUnits: Double;
    OptimalRevenue: Double;
    RevenueUplift: Double;
    MinPrice: Double;
    MaxPrice: Double;
    MaxUnits: Double;
  end;

function GeneratePricingData(const Count, Seed: Integer;
  out Points: TPricingPoints): Boolean;
function TrainPricingModel(const Points: TPricingPoints;
  out Model: TPricingModel): Boolean;
function BuildPricingChart(const Model: TPricingModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildPricingText(const Points: TPricingPoints): string;
function BuildPricingReport(const Model: TPricingModel): string;
function ExportPricingCSV(const Model: TPricingModel; const FileName: string): Boolean;
{ Generates the price/units sample, fits the demand curve and renders the page. }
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

function GeneratePricingData(const Count, Seed: Integer;
  out Points: TPricingPoints): Boolean;
var
  I: Integer;
  P, Q: Double;
begin
  Result := False;
  SetLength(Points, 0);
  if Count < 12 then
      Exit;

  TMT19937.SetSeed(Seed);
  SetLength(Points, Count);
  for I := 0 to Count - 1 do
    begin
      { Observed weekly price points across a realistic SKU corridor.  The
        price is not monotonic: promotions and competitor moves create
        overlap, which is exactly why a regression is needed. }
      P := 32.0 + 54.0 * TMT19937.Random;
      Q := 171.0 - 1.62 * P + 7.0 * GaussNoise;
      if Q < 12.0 then Q := 12.0;
      Points[I].Price := P;
      Points[I].Units := Q;
    end;
  Result := True;
end;

function TrainPricingModel(const Points: TPricingPoints;
  out Model: TPricingModel): Boolean;
var
  X, Y: TLVec;
  I: Integer;
  A, B, P, Q, OptP, OptQ, Revenue, MaxRevenue: Double;
begin
  Result := False;
  Model := Default(TPricingModel);
  Model.Message := '';
  if Length(Points) < 12 then
    begin
      Model.Message := 'need at least 12 price observations';
      Exit;
    end;

  SetLength(X, Length(Points));
  SetLength(Y, Length(Points));
  Model.MinPrice := Points[0].Price;
  Model.MaxPrice := Points[0].Price;
  Model.MaxUnits := Points[0].Units;
  for I := 0 to High(Points) do
    begin
      X[I] := Points[I].Price;
      Y[I] := Points[I].Units;
      Model.MinPrice := Min(Model.MinPrice, X[I]);
      Model.MaxPrice := Max(Model.MaxPrice, X[I]);
      Model.MaxUnits := Max(Model.MaxUnits, Y[I]);
    end;
  Model.Points := Points;

  { A linear demand curve is the smallest model that still has an interior
    revenue optimum.  The formula engine returns y = a*x + b; [0] is the slope
    and [1] is the intercept. }
  Model.Fit := FitFormula(X, Y, fmLinear);
  if not Model.Fit.OK then
    begin
      Model.Message := 'formula fit failed: ' + Model.Fit.Message;
      Exit;
    end;
  if Length(Model.Fit.EvalCoefficients) < 2 then
    begin
      Model.Message := 'linear fit returned fewer than two coefficients';
      Exit;
    end;

  A := Model.Fit.EvalCoefficients[0];
  B := Model.Fit.EvalCoefficients[1];
  Model.Slope := A;
  Model.Intercept := B;
  if A >= -1.0E-9 then
    begin
      Model.Message := 'slope is not negative; no finite revenue maximum';
      Exit;
    end;

  { Current operating point: $64 is inside the observed corridor and close to
    the sample median, so the elasticity is not evaluated at a wild extrapolation. }
  P := 64.0;
  Q := A * P + B;
  if Q <= 0 then
    begin
      Model.Message := 'current price gives non-positive demand';
      Exit;
    end;
  Revenue := P * Q;

  OptP := -B / (2.0 * A);
  if OptP < Model.MinPrice then OptP := Model.MinPrice;
  if OptP > Model.MaxPrice then OptP := Model.MaxPrice;
  OptQ := A * OptP + B;
  if OptQ < 0 then OptQ := 0;
  MaxRevenue := OptP * OptQ;

  Model.CurrentPrice := P;
  Model.CurrentUnits := Q;
  Model.CurrentRevenue := Revenue;
  Model.CurrentElasticity := A * P / Q;
  Model.OptimalPrice := OptP;
  Model.OptimalUnits := OptQ;
  Model.OptimalRevenue := MaxRevenue;
  if Revenue > 1.0E-9 then
      Model.RevenueUplift := MaxRevenue / Revenue - 1.0
  else
      Model.RevenueUplift := 0;
  Model.OK := True;
  Model.Message := Format('linear demand fit: R2=%.4f, optimum inside observed range',
    [Model.Fit.R2]);
  Result := True;
end;

function BuildPricingText(const Points: TPricingPoints): string;
var
  I: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('price,units');
    for I := 0 to High(Points) do
        Lines.Add(NumText(Points[I].Price, 2) + ',' + NumText(Points[I].Units, 2));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildPricingReport(const Model: TPricingModel): string;
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('PRICING / REVENUE OPTIMIZATION');
    Lines.Add('--------------------------------');
    Lines.Add(Format('observations      : %d', [Length(Model.Points)]));
    Lines.Add(Format('formula           : %s', [Model.Fit.Formula]));
    Lines.Add(Format('R2 / RMSE         : %.4f / %.2f', [Model.Fit.R2, Model.Fit.RMSE]));
    Lines.Add(Format('slope / intercept : %.4f / %.4f', [Model.Slope, Model.Intercept]));
    Lines.Add(Format('current price     : $%.2f', [Model.CurrentPrice]));
    Lines.Add(Format('current units     : %.1f', [Model.CurrentUnits]));
    Lines.Add(Format('current revenue   : $%.2f', [Model.CurrentRevenue]));
    Lines.Add(Format('elasticity @current: %.3f', [Model.CurrentElasticity]));
    Lines.Add(Format('optimal price     : $%.2f', [Model.OptimalPrice]));
    Lines.Add(Format('optimal units     : %.1f', [Model.OptimalUnits]));
    Lines.Add(Format('optimal revenue   : $%.2f', [Model.OptimalRevenue]));
    Lines.Add(Format('revenue uplift    : %.2f%%', [Model.RevenueUplift * 100.0]));
    Lines.Add('');
    Lines.Add('Interpretation: elasticity below -1 means the current price is above');
    Lines.Add('the revenue-maximizing point for this demand curve.  The recommendation');
    Lines.Add('is a price test, not an automatic repricing: competitor response and');
    Lines.Add('cost pass-through are outside this single-SKU model.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildPricingChart(const Model: TPricingModel;
  const Width, Height: Integer): TLearnCanvas;
const
  LEFT_X = 56;
  TOP_Y = 118;
  TOP_W = 540;
  TOP_H = 228;
  BOT_Y = 382;
  BOT_H = 146;
  PANEL_X = 620;
  PANEL_Y = 104;
  PANEL_W = 300;
  PANEL_H = 462;
var
  I: Integer;
  XMin, XMax, YMax, RMax: Double;
  PX, PY, PX2, PY2, LX, LY: Double;
  P, X1, Y1, PrevX, PrevY: Double;
  CurrentX, CurrentY, OptX, OptY: Double;

  function MapPrice(const P: Double): Double;
  begin
    Result := LEFT_X + (P - XMin) / (XMax - XMin) * TOP_W;
  end;

  function MapUnits(const Q: Double): Double;
  begin
    Result := TOP_Y + TOP_H - Q / YMax * TOP_H;
  end;

  function MapRevenue(const P: Double; const R: Double): Double;
  begin
    Result := BOT_Y + BOT_H - R / RMax * BOT_H;
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Pricing elasticity - where demand and revenue meet',
    'Find the price that maximises revenue, not the price that maximises volume.',
    'One SKU, observed weekly prices, linear demand, formula-readable result.',
    DemoAccentBlue);

  XMin := Model.MinPrice - 2.0;
  XMax := Model.MaxPrice + 2.0;
  if XMax <= XMin then XMax := XMin + 1.0;
  YMax := Max(Model.MaxUnits * 1.15, 10.0);
  RMax := Max(Model.OptimalRevenue, Model.CurrentRevenue) * 1.15;
  if RMax < 1.0 then RMax := 1.0;

  { Top plot: observed price-demand points and the fitted line. }
  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 30,
    DemoPanel);
  Result.DrawText('Observed demand vs fitted price curve', LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, 4, 5);
  DrawAxisLabels(Result, LEFT_X, TOP_Y, TOP_W, TOP_H,
    '$' + NumText(XMin, 0), '$' + NumText(XMax, 0), '0', NumText(YMax, 0));
  for I := 0 to High(Model.Points) do
    begin
      PX := MapPrice(Model.Points[I].Price);
      PY := MapUnits(Model.Points[I].Units);
      Result.FillRect(Round(PX) - 2, Round(PY) - 2, Round(PX) + 3, Round(PY) + 3,
        RasterColor(120, 190, 255, 210));
    end;
  LX := MapPrice(XMin);
  LY := MapUnits(Model.Slope * XMin + Model.Intercept);
  PX2 := MapPrice(XMax);
  PY2 := MapUnits(Model.Slope * XMax + Model.Intercept);
  Result.LineF(LX, LY, PX2, PY2, DemoAccentAmber, False);
  Result.DrawText('fit: ' + Model.Fit.Formula, LEFT_X + 8, TOP_Y + 8, 9, DemoAccentAmber);
  Result.DrawText('R2 ' + NumText(Model.Fit.R2, 3), LEFT_X + TOP_W - 58,
    TOP_Y + 8, 9, DemoMuted);

  { Bottom plot: revenue as a function of price, with current and optimum. }
  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 30,
    DemoPanel);
  Result.DrawText('Revenue = price x fitted demand', LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, BOT_Y, TOP_W, BOT_H, 3, 5);
  PrevX := MapPrice(XMin);
  PrevY := MapRevenue(XMin, XMin * (Model.Slope * XMin + Model.Intercept));
  for I := 0 to 160 do
    begin
      P := XMin + (XMax - XMin) * I / 160.0;
      X1 := MapPrice(P);
      Y1 := MapRevenue(P, P * (Model.Slope * P + Model.Intercept));
      if I = 0 then
          Result.LineF(X1, Y1, X1, Y1, DemoAccentGreen, False)
      else
          Result.LineF(PrevX, PrevY, X1, Y1, DemoAccentGreen, False);
      PrevX := X1;
      PrevY := Y1;
    end;
  CurrentX := MapPrice(Model.CurrentPrice);
  CurrentY := MapRevenue(Model.CurrentPrice, Model.CurrentRevenue);
  OptX := MapPrice(Model.OptimalPrice);
  OptY := MapRevenue(Model.OptimalPrice, Model.OptimalRevenue);
  Result.FillRect(Round(CurrentX) - 4, Round(CurrentY) - 4, Round(CurrentX) + 5,
    Round(CurrentY) + 5, DemoAccentRed);
  Result.FillRect(Round(OptX) - 4, Round(OptY) - 4, Round(OptX) + 5,
    Round(OptY) + 5, DemoAccentGreen);
  { The two captions sit below their markers and carry a panel coloured plate:
    the revenue curve passes exactly through the marker height, so plain text
    there would be struck through by the curve and become unreadable. }
  Result.FillRect(Round(CurrentX) + 5, Round(CurrentY) + 6,
    Round(CurrentX) + 5 + 8 * 6 + 6, Round(CurrentY) + 22, DemoPanel);
  Result.DrawText('now', Round(CurrentX) + 8, Round(CurrentY) + 8, 9, DemoAccentRed);
  Result.FillRect(Round(OptX) + 5, Round(OptY) + 6,
    Round(OptX) + 5 + 8 * 6 + 6, Round(OptY) + 22, DemoPanel);
  Result.DrawText('optimal', Round(OptX) + 8, Round(OptY) + 8, 9, DemoAccentGreen);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'A 10% price change can move revenue more than a 10% volume change. ' +
    'This model separates the two effects and gives a defensible test price.',
    'Retail markdowns, subscription plan design, promo depth, SAAS seat pricing.',
    'Observed pairs -> linear OLS -> revenue parabola -> optimum.',
    'Endogeneity: price and demand respond to each other.  Linear demand extrapolates badly. ' +
    'Competitor reaction and cost pass-through are not in the model.',
    DemoAccentBlue);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['ELASTICITY', 'OPTIMAL PRICE', 'REVENUE UPLIFT', 'FIT R2'],
    [NumText(Model.CurrentElasticity, 2), '$' + NumText(Model.OptimalPrice, 2),
     FmtPct(Model.RevenueUplift, 1), NumText(Model.Fit.R2, 3)],
    ['now, elastic', 'observed range', 'vs current $' + NumText(Model.CurrentPrice, 2),
     'demand curve'],
    DemoAccentBlue);

  DrawDemoFooter(Result,
    'Synthetic SKU. A price recommendation is a hypothesis to test, not a promise of revenue.');
end;

function ExportPricingCSV(const Model: TPricingModel; const FileName: string): Boolean;
var
  Lines: TStringList;
  I: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('price,units,predicted_units,revenue');
    for I := 0 to High(Model.Points) do
        Lines.Add(Format('%s,%s,%s,%s', [
          NumText(Model.Points[I].Price, 2),
          NumText(Model.Points[I].Units, 2),
          NumText(EvaluateFormula(Model.Fit, Model.Points[I].Price), 2),
          NumText(Model.Points[I].Price * Model.Points[I].Units, 2)]));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Points: TPricingPoints;
  Model: TPricingModel;
begin
  Result := nil;
  if not GeneratePricingData(PRICING_SAMPLE_COUNT, 20261124, Points) then
      Exit;
  if not TrainPricingModel(Points, Model) then
      Exit;
  Result := BuildPricingChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Points: TPricingPoints;
  Model: TPricingModel;
  Lines: TStringList;
  Pass: Boolean;
begin
  Pass := True;
  Lines := TStringList.Create;
  try
    Pass := GeneratePricingData(PRICING_SAMPLE_COUNT, 20261124, Points) and Pass;
    Pass := TrainPricingModel(Points, Model) and Pass;
    Lines.Add('PRICING ELASTICITY SELFTEST');
    Lines.Add('--------------------------');
    Lines.Add(Format('points=%d', [Length(Points)]));
    Lines.Add(Format('fit_ok=%s', [BoolToStr(Model.OK, True)]));
    Lines.Add(Format('formula=%s', [Model.Fit.Formula]));
    Lines.Add(Format('r2=%.4f', [Model.Fit.R2]));
    Lines.Add(Format('elasticity_current=%.4f', [Model.CurrentElasticity]));
    Lines.Add(Format('optimal_price=%.4f', [Model.OptimalPrice]));
    Lines.Add(Format('optimal_units=%.4f', [Model.OptimalUnits]));
    Lines.Add(Format('current_revenue=%.4f', [Model.CurrentRevenue]));
    Lines.Add(Format('optimal_revenue=%.4f', [Model.OptimalRevenue]));
    Lines.Add(Format('revenue_uplift=%.4f', [Model.RevenueUplift]));
    if not Model.OK then
        Pass := False;
    if Model.CurrentElasticity >= 0 then
        Pass := False;
    if Model.OptimalPrice <= Model.MinPrice then
        Pass := False;
    if Model.OptimalPrice >= Model.MaxPrice then
        Pass := False;
    if Model.Fit.R2 < 0.75 then
        Pass := False;
    if Model.RevenueUplift <= 0 then
        Pass := False;

    { A small consistency check: formula evaluation at the optimum must agree
      with the closed-form calculation used by the recommendation. }
    if Abs(EvaluateFormula(Model.Fit, Model.OptimalPrice) - Model.OptimalUnits) > 1.0E-6 then
      begin
        Pass := False;
        Lines.Add('formula_check=FAILED');
      end
    else
        Lines.Add('formula_check=ok');

    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

