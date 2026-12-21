unit _284_Chart_FinancialPage;

{ Demo 284: market-style charts.
  Ported from S:\Chart_Demo\_284_Chart_Financial\ChartDemo.Page.Financial.pas.

  Card 1  candle + moving-average line + support reference + breakout note.
  Card 2  stacked volume bars with an average reference.
  Card 3  equity area with an explicit base and an event reference.
  Card 4  drawdown area below zero with a risk threshold.

  The OHLC numbers are deterministic, so the raster and hardware screenshots
  can be compared without a data generator dependency.

  Port notes: FPC needs the array bounds fixed at compile time, so the local
  Closes buffer is declared with the same 0..SessionCount range the Delphi
  source used and filled inside the loop. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TFinancialPage = class(TDemoPage)
  private
    FCandleChart: TChart;
    FVolumeChart: TChart;
    FEquityChart: TChart;
    FDrawdownChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildCandles;
    procedure BuildVolume;
    procedure BuildEquity;
    procedure BuildDrawdown;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateFinancialPage: TDemoPage;

implementation

function CreateFinancialPage: TDemoPage;
begin
  Result := TFinancialPage.Create;
end;

constructor TFinancialPage.Create;
begin
  inherited Create;
  Id := 'financial';
  Title := 'Market and Portfolio Views';
  SubTitle := 'OHLC candles, volume, equity and drawdown';
  Description := 'Financial series on category axes with references and notes.';
  ReadmeLine := 'Candles read OHLC columns; volume is stacked; area charts honour an explicit base; T cycles themes.';
  TypeList := 'TYPES ON THIS PAGE   candle / line / bar / area';
  BuildCandles;
  BuildVolume;
  BuildEquity;
  BuildDrawdown;
end;

procedure TFinancialPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.8;
  C.Theme.AxisTitleFontSize := 10.0;
end;

procedure TFinancialPage.BuildCandles;
const
  SessionCount = 19;
var
  I: Integer;
  Close_, Open_, High_, Low_, MA: Double;
  Closes: array [0 .. SessionCount] of Double;
  A: TChartAnnotation;
begin
  FCandleChart := CreateChart('', '', '');
  PrepareCardChart(FCandleChart);
  FCandleChart.YAxis.Title := 'Price';
  FCandleChart.XAxis.TickCount := 6;
  FCandleChart.YAxis.TickCount := 4;
  FCandleChart.Legend.Position := clpTop;

  for I := 0 to SessionCount do
    Closes[I] := 100 + 2.8 * Sin(I * 0.63) + I * 0.55;

  FCandleChart.Data.AddColumn('session');
  FCandleChart.Data.AddColumn('open');
  FCandleChart.Data.AddColumn('high');
  FCandleChart.Data.AddColumn('low');
  FCandleChart.Data.AddColumn('close');
  FCandleChart.Data.AddColumn('ma5');
  for I := 0 to SessionCount do
  begin
    Close_ := Closes[I];
    { Bodies must stay readable inside a ~12 point price window: the open/close
      gap carries the up/down direction, the wick only marks the session
      extremes, so the gaps are wider than the wicks on purpose. }
    if (I mod 3) = 0 then
      Open_ := Close_ + 2.4 + (I mod 2) * 0.4
    else
      Open_ := Close_ - 2.6 - (I mod 2) * 0.3;
    High_ := Max(Open_, Close_) + 0.9 + (I mod 3) * 0.25;
    Low_ := Min(Open_, Close_) - 0.8 - (I mod 2) * 0.3;
    if I >= 4 then
      MA := (Closes[I] + Closes[I - 1] + Closes[I - 2] + Closes[I - 3] + Closes[I - 4]) / 5
    else
      MA := Close_;
    FCandleChart.Data.AddRow;
    FCandleChart.Data.SetText('session', I, Format('D%.2d', [I + 1]));
    FCandleChart.Data.SetNumber('open', I, Open_);
    FCandleChart.Data.SetNumber('high', I, High_);
    FCandleChart.Data.SetNumber('low', I, Low_);
    FCandleChart.Data.SetNumber('close', I, Close_);
    FCandleChart.Data.SetNumber('ma5', I, MA);
  end;

  { The candle renderer colours the body by close >= open. Up/down colours are
    semantic (bull/bear), so they stay fixed while the theme repaints only the
    chart surface, the grid and the text. }
  FCandleChart.AddSeries('candle', 'session', 'close',
    'name=Price;open=open;high=high;low=low;upcolor=#56D7A0;downcolor=#FF7080;bodywidth=0.64;wickwidth=1.0');
  FCandleChart.AddSeries('line', 'session', 'ma5',
    'name=MA5;color=#5FB4FF;marker=none;linewidth=1.2');
  { The support line sits where candles 01-03 live, so the default left end
    would put the plate on top of their wicks. Below the line at the right end
    the plot is empty - the last candles all trade above 100 - which is also
    where a reader looks for the current support level. }
  FCandleChart.AddReferenceLine(100, cadHorizontal, 'SUPPORT %v',
    'labelpos=rightbelow').Style := cssDash;
  A := FCandleChart.AddAnnotation(14, Closes[14], 'BREAKOUT', DemoAmber);
  A.FontSize := 8.4;
  A.OffsetY := -14;
end;

procedure TFinancialPage.BuildVolume;
var
  I: Integer;
  Buy, Sell: Double;
begin
  FVolumeChart := CreateChart('', '', '');
  PrepareCardChart(FVolumeChart);
  FVolumeChart.YAxis.Title := 'Shares k';
  FVolumeChart.XAxis.TickCount := 6;
  FVolumeChart.YAxis.TickCount := 4;

  FVolumeChart.Data.AddColumn('session');
  FVolumeChart.Data.AddColumn('buy');
  FVolumeChart.Data.AddColumn('sell');
  for I := 0 to 19 do
  begin
    Buy := 36 + 9 * Sin(I * 0.4) + (I mod 3) * 3;
    Sell := 27 + 7 * Cos(I * 0.33) + (I mod 2) * 4;
    FVolumeChart.Data.AddRow;
    FVolumeChart.Data.SetText('session', I, Format('D%.2d', [I + 1]));
    FVolumeChart.Data.SetNumber('buy', I, Buy);
    FVolumeChart.Data.SetNumber('sell', I, Sell);
  end;

  FVolumeChart.AddSeries('bar', 'session', 'buy',
    'name=Buy;color=#56D7A0;stacked=true;barwidth=0.72;barborder=true');
  FVolumeChart.AddSeries('bar', 'session', 'sell',
    'name=Sell;color=#FF7080;stacked=true;barwidth=0.72;barborder=true');
  FVolumeChart.Legend.Position := clpTop;
  FVolumeChart.AddReferenceLine(72, cadHorizontal, 'AVG %v').Style := cssDash;
end;

procedure TFinancialPage.BuildEquity;
var
  I: Integer;
  Value: Double;
begin
  FEquityChart := CreateChart('', '', '');
  PrepareCardChart(FEquityChart);
  FEquityChart.YAxis.Title := 'Equity';
  FEquityChart.XAxis.TickCount := 6;
  FEquityChart.YAxis.TickCount := 4;
  { No explicit SetRange here: the area series now feeds its own base into the
    Y range (Z.DrawEngine.Chart.Area), so the axis fits the 94..peak band
    exactly instead of clamping the curve at a hand picked maximum. }

  FEquityChart.Data.AddColumn('session');
  FEquityChart.Data.AddColumn('equity');
  Value := 100;
  for I := 0 to 19 do
  begin
    Value := Value + 1.8 * Sin(I * 0.55) + 0.55;
    FEquityChart.Data.AddRow;
    FEquityChart.Data.SetText('session', I, Format('D%.2d', [I + 1]));
    FEquityChart.Data.SetNumber('equity', I, Value);
  end;

  { base=94 makes the area a band around the opening balance instead of a
    full block from zero; the range still includes both the base and the data. }
  FEquityChart.AddSeries('area', 'session', 'equity',
    'name=Equity;color=#5FB4FF;base=94;fillalpha=0.34;outline=true');
  FEquityChart.Legend.Position := clpTop;
  FEquityChart.AddReferenceLine(100, cadHorizontal, 'OPEN %v').Style := cssDot;
  FEquityChart.AddReferenceLine(12, cadVertical, 'EVENT').Style := cssDash;
end;

procedure TFinancialPage.BuildDrawdown;
var
  I: Integer;
  Value: Double;
begin
  FDrawdownChart := CreateChart('', '', '');
  PrepareCardChart(FDrawdownChart);
  FDrawdownChart.YAxis.Title := 'Drawdown %';
  FDrawdownChart.XAxis.TickCount := 6;
  FDrawdownChart.YAxis.TickCount := 4;

  FDrawdownChart.Data.AddColumn('session');
  FDrawdownChart.Data.AddColumn('drawdown');
  for I := 0 to 19 do
  begin
    Value := -1.2 - 3.2 * (1 - Cos(I * 0.5)) - (I mod 4) * 1.3;
    if I > 14 then
      Value := Value + (I - 14) * 1.1;
    FDrawdownChart.Data.AddRow;
    FDrawdownChart.Data.SetText('session', I, Format('D%.2d', [I + 1]));
    FDrawdownChart.Data.SetNumber('drawdown', I, Value);
  end;

  FDrawdownChart.AddSeries('area', 'session', 'drawdown',
    'name=Drawdown;color=#FF7080;base=0;fillalpha=0.30;outline=true');
  FDrawdownChart.Legend.Position := clpTop;
  FDrawdownChart.AddReferenceLine(-8, cadHorizontal, 'RISK LIMIT %v').Style := cssDash;
end;

procedure TFinancialPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'OHLC and moving average',
    'candle / open-high-low columns / MA5 line / support reference / note',
    DemoGreen, ChartBody);
  RenderChart(FCandleChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Traded volume',
    'bar / stacked buy and sell / category axis / average reference',
    DemoAccent, ChartBody);
  RenderChart(FVolumeChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Equity curve',
    'area / explicit base / opening-balance reference / event reference',
    DemoAmber, ChartBody);
  RenderChart(FEquityChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Drawdown and risk',
    'area / negative values / zero base / risk-limit reference',
    DemoPink, ChartBody);
  RenderChart(FDrawdownChart, AEngine, ChartBody);
end;

end.
