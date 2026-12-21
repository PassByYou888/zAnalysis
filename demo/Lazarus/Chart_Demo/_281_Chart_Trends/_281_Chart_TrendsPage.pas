unit _281_Chart_TrendsPage;

{ Demo 281: trend-oriented series and the features that change their shape.
  Ported from S:\Chart_Demo\_281_Chart_Trends\ChartDemo.Page.Trends.pas.

  Card 1  line: missing sample, gap, smoothed series, step series, vertical
          reference and an annotation.
  Card 2  area: three stacked bands plus a total line on top, top legend.
  Card 3  bar : stacked columns on a category axis with a dashed quota.
  Card 4  pie : a dense donut whose labels must survive collision testing.

  All charts are card-sized; the card caption supplies the title, so the chart
  facade itself does not paint a second title.

  Port notes: the Delphi source already used typed constants for every series,
  so nothing had to be reshaped for FPC. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TTrendsPage = class(TDemoPage)
  private
    FLineChart: TChart;
    FAreaChart: TChart;
    FBarChart: TChart;
    FPieChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildLineChart;
    procedure BuildAreaChart;
    procedure BuildBarChart;
    procedure BuildPieChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateTrendsPage: TDemoPage;

implementation

function CreateTrendsPage: TDemoPage;
begin
  Result := TTrendsPage.Create;
end;

constructor TTrendsPage.Create;
begin
  inherited Create;
  Id := 'trends';
  Title := 'Trends, Gaps and Stacking';
  SubTitle := 'Line, area, bar and pie behaviour under real chart conditions';
  Description := 'Missing samples, step/smooth curves, stacked bands, references and annotations.';
  ReadmeLine := 'Footer buttons cycle 30 themes and both backends; S saves PNG.';
  TypeList := 'TYPES ON THIS PAGE   line / area / bar / pie';
  BuildLineChart;
  BuildAreaChart;
  BuildBarChart;
  BuildPieChart;
end;

procedure TTrendsPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.5;
  C.Theme.LegendFontSize := 8.8;
  C.Theme.AxisTitleFontSize := 10.0;
end;

procedure TTrendsPage.BuildLineChart;
const
  ActualValues: array [0 .. 11] of Double =
    (41, 47, 54, 60, 66, 0, 59, 64, 70, 76, 82, 88);
  StepValues: array [0 .. 11] of Double =
    (39, 45, 51, 57, 62, 66, 67, 68, 71, 75, 79, 83);
var
  I: Integer;
  A: TChartAnnotation;
begin
  FLineChart := CreateChart('', '', '');
  PrepareCardChart(FLineChart);
  FLineChart.YAxis.Title := 'Index';
  FLineChart.YAxis.TickCount := 4;

  FLineChart.Data.AddColumn('week');
  FLineChart.Data.AddColumn('actual');
  FLineChart.Data.AddColumn('stepbase');
  for I := 0 to 11 do
  begin
    FLineChart.Data.AddRow;
    FLineChart.Data.SetText('week', I, Format('W%.2d', [I + 1]));
    { W06 is deliberately absent: the line must break, not read a zero. }
    if ActualValues[I] <> 0 then
      FLineChart.Data.SetNumber('actual', I, ActualValues[I]);
    FLineChart.Data.SetNumber('stepbase', I, StepValues[I]);
  end;

  FLineChart.AddSeries('line', 'week', 'actual',
    'name=Actual;color=#5FB4FF;marker=circle;markersize=3.2;smooth=true;linewidth=1.8');
  FLineChart.AddSeries('line', 'week', 'stepbase',
    'name=Step base;color=#8997AD;marker=none;step=true;linewidth=1.1');
  FLineChart.Legend.Position := clpInsideTopLeft;

  FLineChart.AddReferenceLine(4, cadVertical, 'SPRINT').Style := cssDot;
  A := FLineChart.AddAnnotation(10, 84, 'Q4 PEAK', DemoAmber);
  A.OffsetX := 4;
  A.OffsetY := -13;
  A.FontSize := 8.0;
end;

procedure TTrendsPage.BuildAreaChart;
var
  I: Integer;
  Direct, Partner, Organic: Double;
begin
  FAreaChart := CreateChart('', '', '');
  PrepareCardChart(FAreaChart);
  FAreaChart.YAxis.Title := 'Sessions k';
  FAreaChart.YAxis.TickCount := 4;

  FAreaChart.Data.AddColumn('week');
  FAreaChart.Data.AddColumn('direct');
  FAreaChart.Data.AddColumn('partner');
  FAreaChart.Data.AddColumn('organic');
  FAreaChart.Data.AddColumn('total');
  for I := 0 to 11 do
  begin
    Direct := 14 + 4 * Sin(I * 0.42) + I * 0.9;
    Partner := 9 + 3 * Cos(I * 0.31) + I * 0.6;
    Organic := 6 + 2 * Sin(I * 0.57 + 1) + I * 0.35;
    FAreaChart.Data.AddRow;
    FAreaChart.Data.SetText('week', I, Format('W%.2d', [I + 1]));
    FAreaChart.Data.SetNumber('direct', I, Direct);
    FAreaChart.Data.SetNumber('partner', I, Partner);
    FAreaChart.Data.SetNumber('organic', I, Organic);
    FAreaChart.Data.SetNumber('total', I, Direct + Partner + Organic);
  end;

  FAreaChart.AddSeries('area', 'week', 'direct',
    'name=Direct;color=#5FB4FF;stacked=true;fillalpha=0.34;outline=true');
  FAreaChart.AddSeries('area', 'week', 'partner',
    'name=Partner;color=#56D7A0;stacked=true;fillalpha=0.30;outline=true');
  FAreaChart.AddSeries('area', 'week', 'organic',
    'name=Organic;color=#FFB04C;stacked=true;fillalpha=0.28;outline=true');
  FAreaChart.AddSeries('line', 'week', 'total',
    'name=Total;color=#EBF0FA;marker=none;linewidth=1.2');
  FAreaChart.Legend.Position := clpTop;
  FAreaChart.AddReferenceLine(42, cadHorizontal, 'CAPACITY %v').Style := cssDash;
end;

procedure TTrendsPage.BuildBarChart;
const
  Cloud: array [0 .. 3] of Double = (42, 48, 53, 58);
  Services: array [0 .. 3] of Double = (24, 27, 30, 33);
  Support: array [0 .. 3] of Double = (16, 18, 18, 21);
var
  I: Integer;
begin
  FBarChart := CreateChart('', '', '');
  PrepareCardChart(FBarChart);
  FBarChart.YAxis.Title := 'Revenue k';
  FBarChart.YAxis.TickCount := 4;

  FBarChart.Data.AddColumn('quarter');
  FBarChart.Data.AddColumn('cloud');
  FBarChart.Data.AddColumn('services');
  FBarChart.Data.AddColumn('support');
  for I := 0 to 3 do
  begin
    FBarChart.Data.AddRow;
    FBarChart.Data.SetText('quarter', I, 'Q' + IntToStr(I + 1));
    FBarChart.Data.SetNumber('cloud', I, Cloud[I]);
    FBarChart.Data.SetNumber('services', I, Services[I]);
    FBarChart.Data.SetNumber('support', I, Support[I]);
  end;

  FBarChart.AddSeries('bar', 'quarter', 'cloud',
    'name=Cloud;color=#5FB4FF;stacked=true;barwidth=0.62;barborder=true');
  FBarChart.AddSeries('bar', 'quarter', 'services',
    'name=Services;color=#56D7A0;stacked=true;barwidth=0.62;barborder=true');
  FBarChart.AddSeries('bar', 'quarter', 'support',
    'name=Support;color=#FFB04C;stacked=true;barwidth=0.62;barborder=true');
  FBarChart.Legend.Position := clpTop;
  FBarChart.AddReferenceLine(100, cadHorizontal, 'PLAN %v').Style := cssDash;
end;

procedure TTrendsPage.BuildPieChart;
const
  Names: array [0 .. 9] of SystemString =
    ('North', 'South', 'East', 'West', 'Central',
     'Nordic', 'Iberia', 'Alpine', 'Benelux', 'Islands');
  Values: array [0 .. 9] of Double =
    (21, 17, 14, 12, 10, 8, 7, 5, 4, 2);
var
  I: Integer;
begin
  FPieChart := CreateChart('', '', '');
  PrepareCardChart(FPieChart);
  FPieChart.Legend.Position := clpOutsideRight;

  FPieChart.Data.AddColumn('region');
  FPieChart.Data.AddColumn('share');
  for I := 0 to 9 do
  begin
    FPieChart.Data.AddRow;
    FPieChart.Data.SetText('region', I, Names[I]);
    FPieChart.Data.SetNumber('share', I, Values[I]);
  end;

  { Ten slices, percentage-only text: a full region name would be wider than
    the 2%-8% slice bands and collide with the ring. The outside legend keeps
    every name visible while the ring stays readable. }
  FPieChart.AddSeries('pie', 'region', 'share',
    'name=Regions;donut=0.36;startangle=-90;showlabels=false;showpercent=true;minalabelangle=14');
end;

procedure TTrendsPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Gaps, smooth and step',
    'line / missing sample / smooth / step / vertical reference / annotation',
    DemoAccent, ChartBody);
  RenderChart(FLineChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Stacked sessions',
    'area / three stacked bands / total line / top legend / capacity reference',
    DemoGreen, ChartBody);
  RenderChart(FAreaChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Revenue mix by quarter',
    'bar / stacked / category axis / dashed plan reference',
    DemoAmber, ChartBody);
  RenderChart(FBarChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Ten-region donut',
    'pie / donut / percent labels / outside legend',
    DemoPink, ChartBody);
  RenderChart(FPieChart, AEngine, ChartBody);
end;

end.
