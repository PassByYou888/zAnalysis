unit _192_Learn_PortfolioVaR_Logic;

{$MODE DELPHI}{$H+}

{ Historical portfolio VaR/CVaR with covariance risk contributions.

  Four synthetic assets share market, rates and commodity factors.  VaR is the
  empirical 5% loss quantile; CVaR is the average loss beyond it.  Component
  risk contributions use w_i * Cov(r_i, r_p) / Var(r_p), so they sum to one. }

interface

uses
  LearnDemo.Canvas,
  SysUtils, Math, Classes,
  Z.Core, Z.Learn.Type_LIB, Z.Learn, Z.MemoryRaster, LearnDemo.Compat;

const
  VAR_DAYS = 500;
  VAR_ASSETS = 4;
  VAR_VALUE = 1000000.0;
  VAR_CHART_WIDTH = 940;
  VAR_CHART_HEIGHT = 680;

type
  TDoubleArray = array of Double;

  TAssetSeries = record
    Name: string;
    Weight: Double;
    Returns_: TDoubleArray;
  end;

  TPortfolioModel = record
    OK: Boolean;
    Message: string;
    Assets: array[0..VAR_ASSETS - 1] of TAssetSeries;
    PortfolioReturns: TDoubleArray;
    MeanDaily: Double;
    SigmaDaily: Double;
    VaR95: Double;
    CVaR95: Double;
    VaRDollar: Double;
    CVaRDollar: Double;
    WeightedVaR: Double;
    Diversification: Double;
    DiversificationPct: Double;
    RiskContrib: array[0..VAR_ASSETS - 1] of Double;
    TopRiskIndex: Integer;
    MinReturn, MaxReturn: Double;
  end;

function GeneratePortfolio(const Days, Seed: Integer;
  out Model: TPortfolioModel): Boolean;
function AnalyzePortfolio(var Model: TPortfolioModel): Boolean;
function BuildPortfolioChart(const Model: TPortfolioModel;
  const Width, Height: Integer): TLearnCanvas;
function BuildPortfolioText(const Model: TPortfolioModel): string;
function BuildPortfolioReport(const Model: TPortfolioModel): string;
function ExportPortfolioCSV(const Model: TPortfolioModel;
  const FileName: string): Boolean;
{ Generates the return matrix, computes VaR/CVaR and risk contributions, and
  renders the page. }
function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
{ Performs the checks and returns the report text; writes no file. }
function RunSelfTest: string;

implementation

function NumText(const V: Double; const Digits: Integer = 4): string;
var
  D: Integer;
begin
  D := Digits;
  if (D < 0) or (D > 12) then D := 4;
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

function GeneratePortfolio(const Days, Seed: Integer;
  out Model: TPortfolioModel): Boolean;
var
  I, A: Integer;
  Market, Rates, Commodity, Idio: Double;
  R: array[0..VAR_ASSETS - 1] of Double;
  W: array[0..VAR_ASSETS - 1] of Double;
  Names: array[0..VAR_ASSETS - 1] of string;
begin
  Result := False;
  Model := Default(TPortfolioModel);
  if Days < 100 then
    begin
      Model.Message := 'need at least 100 days';
      Exit;
    end;
  Names[0] := 'EQ'; Names[1] := 'BD'; Names[2] := 'RE'; Names[3] := 'CM';
  W[0] := 0.45; W[1] := 0.30; W[2] := 0.15; W[3] := 0.10;
  TMT19937.SetSeed(Seed);
  for A := 0 to VAR_ASSETS - 1 do
    begin
      Model.Assets[A].Name := Names[A];
      Model.Assets[A].Weight := W[A];
      SetLength(Model.Assets[A].Returns_, Days);
    end;
  SetLength(Model.PortfolioReturns, Days);

  for I := 0 to Days - 1 do
    begin
      Market := GaussNoise;
      Rates := 0.55 * Market + 0.83 * GaussNoise;
      Commodity := -0.25 * Market + 0.97 * GaussNoise;
      Idio := GaussNoise;
      R[0] := 0.00035 + 0.0100 * Market + 0.0040 * Idio;
      R[1] := 0.00015 - 0.0025 * Market + 0.0030 * Rates + 0.0015 * Idio;
      R[2] := 0.00030 + 0.0070 * Market + 0.0060 * GaussNoise;
      R[3] := 0.00010 - 0.0015 * Market + 0.0090 * Commodity + 0.0040 * Idio;
      for A := 0 to VAR_ASSETS - 1 do
        Model.Assets[A].Returns_[I] := R[A];
      Model.PortfolioReturns[I] :=
        W[0] * R[0] + W[1] * R[1] + W[2] * R[2] + W[3] * R[3];
    end;
  Model.OK := True;
  Result := True;
end;

function Quantile(const Data: TDoubleArray; const Q: Double): Double;
var
  Sorted: TDoubleArray;
  I, J, N, K: Integer;
  T: Double;
begin
  N := Length(Data);
  if N = 0 then Exit(0);
  SetLength(Sorted, N);
  for I := 0 to N - 1 do Sorted[I] := Data[I];
  for I := 0 to N - 2 do
    for J := I + 1 to N - 1 do
      if Sorted[J] < Sorted[I] then
        begin
          T := Sorted[I]; Sorted[I] := Sorted[J]; Sorted[J] := T;
        end;
  K := Trunc(Q * (N - 1));
  if K < 0 then K := 0;
  if K > N - 1 then K := N - 1;
  Result := Sorted[K];
end;

function AnalyzePortfolio(var Model: TPortfolioModel): Boolean;
var
  I, J, A, N, TailCount: Integer;
  Sum, SumSq, VarP, Cov, TailSum: Double;
  CovMat: array[0..VAR_ASSETS - 1, 0..VAR_ASSETS - 1] of Double;
  Means: array[0..VAR_ASSETS - 1] of Double;
  RCMax: Double;
begin
  Result := False;
  N := Length(Model.PortfolioReturns);
  if N < 100 then
    begin
      Model.Message := 'need at least 100 returns';
      Exit;
    end;

  Sum := 0;
  SumSq := 0;
  for I := 0 to N - 1 do
    begin
      Sum := Sum + Model.PortfolioReturns[I];
      SumSq := SumSq + Model.PortfolioReturns[I] * Model.PortfolioReturns[I];
    end;
  Model.MeanDaily := Sum / N;
  Model.SigmaDaily := Sqrt(Max(0.0, (SumSq - N * Model.MeanDaily * Model.MeanDaily) / (N - 1)));

  Model.MinReturn := Model.PortfolioReturns[0];
  Model.MaxReturn := Model.PortfolioReturns[0];
  for I := 0 to N - 1 do
    begin
      if Model.PortfolioReturns[I] < Model.MinReturn then Model.MinReturn := Model.PortfolioReturns[I];
      if Model.PortfolioReturns[I] > Model.MaxReturn then Model.MaxReturn := Model.PortfolioReturns[I];
    end;

  { Historical VaR: positive number describing a loss. }
  Model.VaR95 := -Quantile(Model.PortfolioReturns, 0.05);
  TailCount := 0;
  TailSum := 0;
  for I := 0 to N - 1 do
    if Model.PortfolioReturns[I] <= -Model.VaR95 then
      begin
        TailSum := TailSum + Model.PortfolioReturns[I];
        Inc(TailCount);
      end;
  if TailCount > 0 then Model.CVaR95 := -TailSum / TailCount
  else Model.CVaR95 := Model.VaR95;
  Model.VaRDollar := Model.VaR95 * VAR_VALUE;
  Model.CVaRDollar := Model.CVaR95 * VAR_VALUE;

  { Covariance matrix and component risk contributions. }
  for A := 0 to VAR_ASSETS - 1 do
    begin
      Sum := 0;
      for I := 0 to N - 1 do Sum := Sum + Model.Assets[A].Returns_[I];
      Means[A] := Sum / N;
    end;
  for A := 0 to VAR_ASSETS - 1 do
    for J := 0 to VAR_ASSETS - 1 do
      begin
        Cov := 0;
        for I := 0 to N - 1 do
          Cov := Cov + (Model.Assets[A].Returns_[I] - Means[A]) *
            (Model.Assets[J].Returns_[I] - Means[J]);
        CovMat[A, J] := Cov / (N - 1);
      end;
  VarP := 0;
  for A := 0 to VAR_ASSETS - 1 do
    for J := 0 to VAR_ASSETS - 1 do
      VarP := VarP + Model.Assets[A].Weight * Model.Assets[J].Weight * CovMat[A, J];
  if VarP < 1.0E-12 then
    begin
      Model.Message := 'portfolio variance is zero';
      Exit;
    end;

  for A := 0 to VAR_ASSETS - 1 do
    begin
      Cov := 0;
      for J := 0 to VAR_ASSETS - 1 do
        Cov := Cov + Model.Assets[J].Weight * CovMat[A, J];
      Model.RiskContrib[A] := Model.Assets[A].Weight * Cov / VarP;
    end;

  { Standalone weighted VaR and the diversification benefit. }
  Model.WeightedVaR := 0;
  for A := 0 to VAR_ASSETS - 1 do
    Model.WeightedVaR := Model.WeightedVaR +
      Model.Assets[A].Weight * (-Quantile(Model.Assets[A].Returns_, 0.05));
  Model.Diversification := Model.WeightedVaR - Model.VaR95;
  if Model.WeightedVaR > 0 then
    Model.DiversificationPct := Model.Diversification / Model.WeightedVaR
  else Model.DiversificationPct := 0;

  Model.TopRiskIndex := 0;
  RCMax := Model.RiskContrib[0];
  for A := 1 to VAR_ASSETS - 1 do
    if Model.RiskContrib[A] > RCMax then
      begin
        RCMax := Model.RiskContrib[A];
        Model.TopRiskIndex := A;
      end;
  Model.OK := True;
  Model.Message := Format('VaR95=%.3f%% CVaR95=%.3f%%', [
    Model.VaR95 * 100, Model.CVaR95 * 100]);
  Result := True;
end;

function BuildPortfolioText(const Model: TPortfolioModel): string;
var
  I, N: Integer;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('day,eq,bd,re,cm,portfolio');
    N := Min(Length(Model.PortfolioReturns), 100);
    for I := 0 to N - 1 do
      Lines.Add(Format('%d,%s,%s,%s,%s,%s', [I,
        NumText(Model.Assets[0].Returns_[I], 5),
        NumText(Model.Assets[1].Returns_[I], 5),
        NumText(Model.Assets[2].Returns_[I], 5),
        NumText(Model.Assets[3].Returns_[I], 5),
        NumText(Model.PortfolioReturns[I], 5)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildPortfolioReport(const Model: TPortfolioModel): string;
var
  Lines: TStringList;
  A: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('PORTFOLIO VaR / CVaR');
    Lines.Add('-------------------');
    Lines.Add('assets         : EQ 45% / BD 30% / RE 15% / CM 10%');
    Lines.Add(Format('days           : %d', [Length(Model.PortfolioReturns)]));
    Lines.Add(Format('portfolio value: $%.0f', [VAR_VALUE]));
    Lines.Add(Format('daily mean     : %.4f%%', [Model.MeanDaily * 100]));
    Lines.Add(Format('daily sigma    : %.4f%%', [Model.SigmaDaily * 100]));
    Lines.Add(Format('VaR 95%%        : %.4f%% / $%.0f', [Model.VaR95 * 100, Model.VaRDollar]));
    Lines.Add(Format('CVaR 95%%       : %.4f%% / $%.0f', [Model.CVaR95 * 100, Model.CVaRDollar]));
    Lines.Add(Format('weighted VaR   : %.4f%%', [Model.WeightedVaR * 100]));
    Lines.Add(Format('diversification: %.4f%% of sum', [Model.DiversificationPct * 100]));
    Lines.Add('');
    Lines.Add('risk contribution (% of portfolio variance):');
    for A := 0 to VAR_ASSETS - 1 do
      Lines.Add(Format('  %s  weight %.0f%%  contribution %.2f%%', [
        Model.Assets[A].Name, Model.Assets[A].Weight * 100,
        Model.RiskContrib[A] * 100]));
    Lines.Add('');
    Lines.Add('VaR is a loss quantile, not a worst-case bound.  Historical simulation');
    Lines.Add('assumes the past window covers the next stress; illiquid marks and');
    Lines.Add('correlation regime shifts are the usual failure modes.');
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

function BuildPortfolioChart(const Model: TPortfolioModel;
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
const
  BINS = 34;
var
  I, B, A, MaxCount: Integer;
  X0, YBase, YTop, BinW, MaxRC, BarW, LabelY: Double;
  BinCounts: array[0..BINS - 1] of Integer;
  XMin, XMax: Double;

  function MapReturnX(const R: Double): Double;
  begin
    Result := LEFT_X + (R - XMin) / (XMax - XMin) * TOP_W;
  end;

  function MapReturnY(const C: Integer): Double;
  begin
    if MaxCount < 1 then Result := TOP_Y + TOP_H
    else Result := TOP_Y + TOP_H - C / MaxCount * TOP_H;
  end;

  function MapRCY(const RC: Double): Double;
  begin
    if MaxRC < 1.0E-9 then Result := BOT_Y + BOT_H
    else Result := BOT_Y + BOT_H - RC / MaxRC * BOT_H;
  end;

begin
  Result := NewLearnCanvas();
  Result.SetSize(Width, Height, DemoBg);
  DrawDemoHeader(Result,
    'Portfolio VaR - one loss number is not the risk budget',
    'VaR tells you the threshold; risk contribution tells you who is using it.',
    'Historical simulation -> 5% quantile -> CVaR tail -> covariance contributions.',
    DemoAccentBlue);

  XMin := Model.MinReturn;
  XMax := Model.MaxReturn;
  if XMax - XMin < 1.0E-9 then
    begin
      XMin := XMin - 0.001;
      XMax := XMax + 0.001;
    end;
  for I := 0 to BINS - 1 do BinCounts[I] := 0;
  for I := 0 to High(Model.PortfolioReturns) do
    begin
      B := Trunc((Model.PortfolioReturns[I] - XMin) / (XMax - XMin) * BINS);
      if B < 0 then B := 0;
      if B > BINS - 1 then B := BINS - 1;
      Inc(BinCounts[B]);
    end;
  MaxCount := 1;
  for I := 0 to BINS - 1 do
    if BinCounts[I] > MaxCount then MaxCount := BinCounts[I];

  Result.FillRect(LEFT_X - 34, TOP_Y - 24, LEFT_X + TOP_W + 8, TOP_Y + TOP_H + 30,
    DemoPanel);
  Result.DrawText('Daily portfolio return distribution', LEFT_X - 26, TOP_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, TOP_Y, TOP_W, TOP_H, 4, 5);
  YBase := TOP_Y + TOP_H;
  BinW := (TOP_W / BINS) - 1;
  for I := 0 to BINS - 1 do
    begin
      X0 := LEFT_X + I * (TOP_W / BINS) + 1;
      YTop := MapReturnY(BinCounts[I]);
      Result.FillRect(Round(X0), Round(YTop), Round(X0 + BinW), Round(YBase),
        DemoAccentBlue);
    end;
  Result.LineF(MapReturnX(-Model.VaR95), TOP_Y, MapReturnX(-Model.VaR95), YBase,
    DemoAccentAmber, False);
  Result.LineF(MapReturnX(-Model.CVaR95), TOP_Y, MapReturnX(-Model.CVaR95), YBase,
    DemoAccentRed, False);
  Result.DrawText('VaR', Round(MapReturnX(-Model.VaR95)) - 12, TOP_Y + 4, 9, DemoAccentAmber);
  Result.DrawText('CVaR', Round(MapReturnX(-Model.CVaR95)) - 16, TOP_Y + 18, 9, DemoAccentRed);
  Result.DrawText('loss tail', LEFT_X - 38, TOP_Y + 4, 9, DemoMuted);

  Result.FillRect(LEFT_X - 34, BOT_Y - 24, LEFT_X + TOP_W + 8, BOT_Y + BOT_H + 30,
    DemoPanel);
  Result.DrawText('Risk contribution: who owns the variance', LEFT_X - 26, BOT_Y - 19, 11, DemoText);
  DrawPlotGrid(Result, LEFT_X, BOT_Y, TOP_W, BOT_H, 0, 4);
  MaxRC := 0;
  for A := 0 to VAR_ASSETS - 1 do
    if Model.RiskContrib[A] > MaxRC then MaxRC := Model.RiskContrib[A];
  if MaxRC < 1.0E-9 then MaxRC := 1
  else MaxRC := MaxRC * 1.15;
  BarW := 56;
  for A := 0 to VAR_ASSETS - 1 do
    begin
      X0 := LEFT_X + 70 + A * 118;
      YTop := MapRCY(Model.RiskContrib[A]);
      Result.FillRect(Round(X0), Round(YTop), Round(X0 + BarW), Round(BOT_Y + BOT_H),
        DemoAccentGreen);
      Result.DrawText(Model.Assets[A].Name, Round(X0) + 16, Round(BOT_Y + BOT_H) + 8, 10,
        DemoText);
      if YTop < BOT_Y + 45 then LabelY := YTop + 5 else LabelY := YTop - 18;
      Result.DrawText(FmtPct(Model.RiskContrib[A], 1), Round(X0) + 4, Round(LabelY), 9,
        DemoText);
    end;
  Result.DrawText('share of portfolio variance', LEFT_X - 38, BOT_Y + 4, 9, DemoMuted);

  DrawInfoPanel(Result, PANEL_X, PANEL_Y, PANEL_W, PANEL_H,
    'VaR is a threshold, not a worst case. CVaR averages the tail. Component ' +
    'VaR explains which sleeve consumes the risk budget.',
    'Bank treasury, multi-asset funds, pension risk, commodity desks, ALM.',
    'Historical simulation -> 5% quantile -> CVaR tail average -> covariance RC.',
    'Fat tails break normal VaR. Correlations jump in stress. Illiquid marks ' +
    'stale. A 95% VaR is exceeded roughly one day in twenty, by design.',
    DemoAccentBlue);

  DrawKpiRow(Result, 20, 580, 580, 62,
    ['1-DAY VaR 95', 'CVaR 95', 'DIVERSIFICATION', 'TOP RISK'],
    [FmtMoney(Model.VaRDollar), FmtMoney(Model.CVaRDollar),
     FmtPct(Model.DiversificationPct, 1), Model.Assets[Model.TopRiskIndex].Name],
    ['threshold', 'tail average', 'vs standalone sum', 'variance share'],
    DemoAccentBlue);

  DrawDemoFooter(Result,
    'Synthetic 500-day history. Historical simulation; no Monte Carlo or stress overlay.');
end;

function ExportPortfolioCSV(const Model: TPortfolioModel;
  const FileName: string): Boolean;
var
  Lines: TStringList;
  I, A: Integer;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('day,eq,bd,re,cm,portfolio');
    for I := 0 to High(Model.PortfolioReturns) do
      Lines.Add(Format('%d,%s,%s,%s,%s,%s', [I,
        NumText(Model.Assets[0].Returns_[I], 6),
        NumText(Model.Assets[1].Returns_[I], 6),
        NumText(Model.Assets[2].Returns_[I], 6),
        NumText(Model.Assets[3].Returns_[I], 6),
        NumText(Model.PortfolioReturns[I], 6)]));
    Lines.Add('');
    for A := 0 to VAR_ASSETS - 1 do
      Lines.Add(Format('rc_%s,%s', [Model.Assets[A].Name,
        NumText(Model.RiskContrib[A], 6)]));
    Lines.Add('var95,' + NumText(Model.VaR95, 6));
    Lines.Add('cvar95,' + NumText(Model.CVaR95, 6));
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
  end;
end;

function BuildDemoChart(const Width, Height: Integer): TLearnCanvas;
var
  Model: TPortfolioModel;
begin
  Result := nil;
  Model := Default(TPortfolioModel);
  if not GeneratePortfolio(VAR_DAYS, 20261124, Model) then
      Exit;
  if not AnalyzePortfolio(Model) then
      Exit;
  Result := BuildPortfolioChart(Model, Width, Height);
end;

function RunSelfTest: string;
var
  Model: TPortfolioModel;
  Lines: TStringList;
  Pass: Boolean;
  A: Integer;
  RCSum: Double;
begin
  Pass := True;
  Lines := TStringList.Create;
  Model := Default(TPortfolioModel);
  try
    Pass := GeneratePortfolio(VAR_DAYS, 20261124, Model) and Pass;
    Pass := AnalyzePortfolio(Model) and Pass;
    Lines.Add('PORTFOLIO VAR SELFTEST');
    Lines.Add('----------------------');
    Lines.Add(Format('days=%d', [Length(Model.PortfolioReturns)]));
    Lines.Add(Format('mean=%.6f sigma=%.6f', [Model.MeanDaily, Model.SigmaDaily]));
    Lines.Add(Format('var95=%.6f cvar95=%.6f', [Model.VaR95, Model.CVaR95]));
    Lines.Add(Format('var_dollar=%.0f cvar_dollar=%.0f', [Model.VaRDollar, Model.CVaRDollar]));
    Lines.Add(Format('weighted_var=%.6f diversification=%.6f', [Model.WeightedVaR, Model.Diversification]));
    RCSum := 0;
    for A := 0 to VAR_ASSETS - 1 do
      begin
        Lines.Add(Format('rc_%s=%.4f', [Model.Assets[A].Name, Model.RiskContrib[A]]));
        RCSum := RCSum + Model.RiskContrib[A];
      end;
    Lines.Add(Format('rc_sum=%.4f', [RCSum]));
    if not Model.OK then Pass := False;
    if Model.VaR95 < 0.005 then Pass := False;
    if Model.CVaR95 <= Model.VaR95 then Pass := False;
    if Model.Diversification <= 0 then Pass := False;
    if Abs(RCSum - 1.0) > 0.03 then Pass := False;
    Lines.Add(Format('thresholds_ok=%s', [BoolToStr(Pass, True)]));
    Lines.Add(Format('TOTAL_FAIL=%d', [IfThen(Pass, 0, 1)]));
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.

