unit _282_Chart_DistributionPage;

{ Demo 282: statistical chart types on a common card grid.
  Ported from S:\Chart_Demo\_282_Chart_Distribution\
  ChartDemo.Page.Distribution.pas.

  Card 1  histogram : automatic bins, integer count axis, mean marker line.
  Card 2  box       : four groups, quartiles, Tukey whiskers, outliers and
                      mean diamonds on one category axis.
  Card 3  errorbar  : y and x error columns, line, caps and a target reference.
  Card 4  scatter   : two numeric clusters with different marker shapes.

  Port notes: every series is a typed constant in the Delphi source, so the
  numbers were copied verbatim; only the unit name and the uses clause changed. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TDistributionPage = class(TDemoPage)
  private
    FHistogram: TChart;
    FBoxChart: TChart;
    FErrorChart: TChart;
    FScatterChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildHistogram;
    procedure BuildBox;
    procedure BuildErrorBar;
    procedure BuildScatter;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateDistributionPage: TDemoPage;

implementation

function CreateDistributionPage: TDemoPage;
begin
  Result := TDistributionPage.Create;
end;

constructor TDistributionPage.Create;
begin
  inherited Create;
  Id := 'distribution';
  Title := 'Distribution and Uncertainty';
  SubTitle := 'Histogram, box, error bars and numeric scatter';
  Description := 'Statistical summaries rendered from the same column table.';
  ReadmeLine := 'Columns are read by name; missing cells are skipped, never treated as zero; T cycles themes.';
  TypeList := 'TYPES ON THIS PAGE   histogram / box / errorbar / scatter';
  BuildHistogram;
  BuildBox;
  BuildErrorBar;
  BuildScatter;
end;

procedure TDistributionPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.5;
  C.Theme.LegendFontSize := 8.8;
  C.Theme.AxisTitleFontSize := 10.0;
end;

procedure TDistributionPage.BuildHistogram;
const
  Latency: array [0 .. 47] of Double =
    (18, 19, 20, 21, 21, 22, 22, 23, 23, 24, 24, 24,
     25, 25, 25, 26, 26, 26, 27, 27, 28, 28, 28, 29,
     30, 30, 31, 31, 32, 32, 33, 34, 34, 35, 36, 37,
     38, 39, 40, 42, 43, 45, 47, 49, 52, 55, 59, 64);
var
  I: Integer;
  Sum: Double;
begin
  FHistogram := CreateChart('', '', '');
  PrepareCardChart(FHistogram);
  FHistogram.YAxis.Title := 'Samples';
  FHistogram.XAxis.Title := 'Latency ms';
  FHistogram.YAxis.TickCount := 4;
  FHistogram.Legend.Position := clpNone;

  FHistogram.Data.AddColumn('sample');
  FHistogram.Data.AddColumn('latency');
  Sum := 0;
  for I := 0 to High(Latency) do
  begin
    FHistogram.Data.AddRow;
    FHistogram.Data.SetNumber('sample', I, I);
    FHistogram.Data.SetNumber('latency', I, Latency[I]);
    Sum := Sum + Latency[I];
  end;

  { 'sample' is only a row key; the histogram bins the numeric 'latency'
    column. Sturges' rule chooses the bin count because bins=auto. }
  FHistogram.AddSeries('histogram', 'sample', 'latency',
    'name=Latency;bins=auto;barwidth=0.92;barborder=true;borderwidth=0.7');
  FHistogram.AddReferenceLine(Sum / Length(Latency), cadVertical, 'MEAN %v').Style := cssDot;
end;

procedure TDistributionPage.BuildBox;
const
  Groups: array [0 .. 3] of SystemString = ('Alpha', 'Beta', 'Gamma', 'Delta');
  Samples: array [0 .. 3, 0 .. 7] of Double =
    ((11, 13, 14, 15, 16, 17, 19, 24),
     (7, 9, 10, 11, 12, 13, 14, 18),
     (15, 17, 18, 19, 20, 22, 24, 31),
     (4, 6, 8, 9, 10, 11, 12, 13));
var
  G, I: Integer;
begin
  FBoxChart := CreateChart('', '', '');
  PrepareCardChart(FBoxChart);
  FBoxChart.YAxis.Title := 'Value';
  FBoxChart.YAxis.TickCount := 4;
  { Category labels already name each group; per-group legend items would
    repeat them and cover the plot. }
  FBoxChart.Legend.Position := clpNone;

  FBoxChart.Data.AddColumn('group');
  FBoxChart.Data.AddColumn('value');
  for G := 0 to 3 do
    for I := 0 to 7 do
    begin
      FBoxChart.Data.AddRow;
      FBoxChart.Data.SetText('group', G * 8 + I, Groups[G]);
      FBoxChart.Data.SetNumber('value', G * 8 + I, Samples[G, I]);
    end;

  { whisker=1.5 selects the Tukey fence; minmax would draw full-range whiskers.
    showmean adds the diamond, showoutliers the isolated dots. }
  FBoxChart.AddSeries('box', 'group', 'value',
    'name=Distribution;whisker=1.5;boxwidth=0.54;capwidth=0.42;showoutliers=true;showmean=true;fillalpha=0.26');
end;

procedure TDistributionPage.BuildErrorBar;
const
  Estimate: array [0 .. 9] of Double =
    (24, 27, 29, 33, 34, 38, 41, 45, 47, 52);
  YErr: array [0 .. 9] of Double =
    (2.4, 2.8, 2.2, 3.1, 2.6, 3.4, 3.0, 3.8, 3.2, 4.1);
  XErr: array [0 .. 9] of Double =
    (0.25, 0.25, 0.30, 0.30, 0.35, 0.35, 0.40, 0.40, 0.45, 0.45);
var
  I: Integer;
begin
  FErrorChart := CreateChart('', '', '');
  PrepareCardChart(FErrorChart);
  FErrorChart.YAxis.Title := 'Throughput';
  FErrorChart.XAxis.Title := 'Trial';
  FErrorChart.YAxis.TickCount := 4;

  FErrorChart.Data.AddColumn('trial');
  FErrorChart.Data.AddColumn('estimate');
  FErrorChart.Data.AddColumn('yerr');
  FErrorChart.Data.AddColumn('xerr');
  for I := 0 to 9 do
  begin
    FErrorChart.Data.AddRow;
    FErrorChart.Data.SetNumber('trial', I, I);
    FErrorChart.Data.SetNumber('estimate', I, Estimate[I]);
    FErrorChart.Data.SetNumber('yerr', I, YErr[I]);
    FErrorChart.Data.SetNumber('xerr', I, XErr[I]);
  end;

  { Both error columns are present, so the estimator draws vertical and
    horizontal whiskers with caps. Without xerr only y bars are painted. }
  FErrorChart.AddSeries('errorbar', 'trial', 'estimate',
    'name=Estimate;yerr=yerr;xerr=xerr;capsize=4;showline=true;marker=square;markersize=3.2;linewidth=1.4');
  FErrorChart.Legend.Position := clpTop;
  FErrorChart.AddReferenceLine(45, cadHorizontal, 'TARGET %v').Style := cssDash;
end;

procedure TDistributionPage.BuildScatter;
const
  ClusterA_X: array [0 .. 7] of Double = (18, 22, 26, 31, 36, 40, 44, 48);
  ClusterA_Y: array [0 .. 7] of Double = (31, 34, 38, 41, 43, 47, 48, 52);
  ClusterB_X: array [0 .. 7] of Double = (52, 56, 60, 64, 68, 72, 76, 80);
  ClusterB_Y: array [0 .. 7] of Double = (61, 66, 63, 71, 74, 78, 82, 88);
var
  I: Integer;
begin
  FScatterChart := CreateChart('', '', '');
  PrepareCardChart(FScatterChart);
  FScatterChart.XAxis.Title := 'CPU load %';
  FScatterChart.YAxis.Title := 'Latency ms';
  FScatterChart.XAxis.TickCount := 4;
  FScatterChart.YAxis.TickCount := 4;

  FScatterChart.Data.AddColumn('load_a');
  FScatterChart.Data.AddColumn('latency_a');
  FScatterChart.Data.AddColumn('load_b');
  FScatterChart.Data.AddColumn('latency_b');
  for I := 0 to 7 do
  begin
    FScatterChart.Data.AddRow;
    FScatterChart.Data.SetNumber('load_a', I, ClusterA_X[I]);
    FScatterChart.Data.SetNumber('latency_a', I, ClusterA_Y[I]);
  end;
  for I := 0 to 7 do
  begin
    FScatterChart.Data.AddRow;
    FScatterChart.Data.SetNumber('load_b', 8 + I, ClusterB_X[I]);
    FScatterChart.Data.SetNumber('latency_b', 8 + I, ClusterB_Y[I]);
  end;

  { Each series reads its own pair of columns. Rows belonging to the other
    cluster are missing, and the scatter renderer skips them. }
  FScatterChart.AddSeries('scatter', 'load_a', 'latency_a',
    'name=Cluster A;color=#5FB4FF;marker=diamond;markersize=4;outline=true;outlinewidth=0.7');
  FScatterChart.AddSeries('scatter', 'load_b', 'latency_b',
    'name=Cluster B;color=#56D7A0;marker=circle;markersize=4;outline=true;outlinewidth=0.7');
  FScatterChart.Legend.Position := clpTop;
  FScatterChart.AddReferenceLine(55, cadVertical, 'KNEE').Style := cssDot;
  FScatterChart.AddReferenceLine(70, cadHorizontal, 'SLA').Style := cssDash;
end;

procedure TDistributionPage.Render(const AEngine: TDrawEngine;
  const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Latency histogram',
    'histogram / auto bins / integer count axis / mean reference',
    DemoAccent, ChartBody);
  RenderChart(FHistogram, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Four-group box plot',
    'box / quartiles / Tukey whiskers / outliers / mean diamond',
    DemoGreen, ChartBody);
  RenderChart(FBoxChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Estimator with uncertainty',
    'errorbar / yerr / xerr / caps / line / target reference',
    DemoAmber, ChartBody);
  RenderChart(FErrorChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Load versus latency',
    'scatter / numeric axes / two clusters / vertical and horizontal references',
    DemoPink, ChartBody);
  RenderChart(FScatterChart, AEngine, ChartBody);
end;

end.
