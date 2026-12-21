unit ChartDemo.Page.Overview;

{ Demo 00: a four-card tour of the chart facade plus the registered type
  inventory. The page deliberately keeps one card per visual family so the
  README line can name all twenty-nine types without turning into a legend. }

interface

uses
  System.SysUtils, System.Math,
  FMX.Types,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Common;

type
  TOverviewPage = class(TDemoPage)
  private
    FLineChart: TChart;
    FAreaChart: TChart;
    FBarChart: TChart;
    FPieChart: TChart;
    procedure BuildLineChart;
    procedure BuildAreaChart;
    procedure BuildBarChart;
    procedure BuildPieChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateOverviewPage: TDemoPage;

implementation

function CreateOverviewPage: TDemoPage;
begin
  Result := TOverviewPage.Create;
end;

constructor TOverviewPage.Create;
begin
  inherited Create;
  Id := 'overview';
  Title := 'Chart Capability Overview';
  SubTitle := 'One TChart facade, forty-one registered types, two render paths';
  Description := 'Four representative cards introduce the visual language.';
  ReadmeLine := 'Footer buttons switch theme and renderer; S still saves a PNG.';
  { Five balanced lines: the inventory sits in a fixed column on the right, so
    every line has to stay under roughly eighty characters. }
  TypeList := '41 TYPES  flat: line/area/bar/scatter/pie/histogram/candle' + #10 +
    'errorbar/roc/box/heatmap/waterfall/dumbbell/bullet/radar/streamgraph' + #10 +
    'treemap/violin/sankey/sunburst/funnel/bump/beeswarm/hexbin/parallel' + #10 +
    '3d: bar3d/pie3d/area3d/scatter3d/surface3d/bars3d/ribbon3d/cloud3d' + #10 +
    'mesh3d/contour3d/ridge3d/gauge3d/voxel3d/waterfall3d/donut3d/funnel3d';
  BuildLineChart;
  BuildAreaChart;
  BuildBarChart;
  BuildPieChart;
end;

procedure TOverviewPage.BuildLineChart;
var
  I: Integer;
  Actual, Forecast: TArray<Double>;
  A: TChartAnnotation;
begin
  FLineChart := CreateChart('', '', '');
  FLineChart.ShowTitle := False;
  FLineChart.ShowSubTitle := False;
  FLineChart.Padding := 8;
  FLineChart.Theme.TickFontSize := 9.5;
  FLineChart.Theme.LegendFontSize := 9.0;
  FLineChart.YAxis.Title := 'ARR kUSD';
  FLineChart.YAxis.TickCount := 4;

  FLineChart.Data.AddColumn('month');
  FLineChart.Data.AddColumn('actual');
  FLineChart.Data.AddColumn('forecast');
  Actual := TArray<Double>.Create(42, 48, 55, 61, 67, 71, 0, 58, 64, 70, 76, 84);
  Forecast := TArray<Double>.Create(40, 47, 54, 60, 66, 70, 73, 56, 63, 69, 75, 82);
  for I := 0 to 11 do
  begin
    FLineChart.Data.AddRow;
    FLineChart.Data.SetText('month', I, Format('M%.2d', [I + 1]));
    if (I <> 6) and (Actual[I] <> 0) then
      FLineChart.Data.SetNumber('actual', I, Actual[I]);
    FLineChart.Data.SetNumber('forecast', I, Forecast[I]);
  end;

  FLineChart.AddSeries('line', 'month', 'actual',
    'name=Actual;color=#5FB4FF;marker=circle;markersize=3.6;smooth=true;linewidth=1.8');
  FLineChart.AddSeries('line', 'month', 'forecast',
    'name=Forecast;color=#FFB04C;marker=none;smooth=true;linewidth=1.2');
  FLineChart.Legend.Position := clpInsideTopRight;
  FLineChart.AddReferenceLine(65, cadHorizontal, 'TARGET %v').Style := cssDash;
  { The marker has to land on the curve: M08 is the quarter end and its value is
    58, so an annotation pinned to a round number like 78 would float above the
    plot as a stray dot. }
  A := FLineChart.AddAnnotation(7, 58, 'Q4 LAUNCH', DemoAmber);
  A.OffsetX := 6;
  A.OffsetY := -16;
  A.FontSize := 8.0;
end;

procedure TOverviewPage.BuildAreaChart;
var
  I: Integer;
begin
  FAreaChart := CreateChart('', '', '');
  FAreaChart.ShowTitle := False;
  FAreaChart.ShowSubTitle := False;
  FAreaChart.Padding := 8;
  FAreaChart.Theme.TickFontSize := 9.5;
  FAreaChart.Theme.LegendFontSize := 9.0;
  FAreaChart.YAxis.Title := 'Users k';
  FAreaChart.YAxis.TickCount := 4;

  FAreaChart.Data.AddColumn('month');
  FAreaChart.Data.AddColumn('direct');
  FAreaChart.Data.AddColumn('partner');
  FAreaChart.Data.AddColumn('organic');
  for I := 0 to 11 do
  begin
    FAreaChart.Data.AddRow;
    FAreaChart.Data.SetText('month', I, Format('M%.2d', [I + 1]));
    FAreaChart.Data.SetNumber('direct', I, 18 + 8 * Sin(I * 0.45) + I * 1.2);
    FAreaChart.Data.SetNumber('partner', I, 12 + 4 * Cos(I * 0.38) + I * 0.8);
    FAreaChart.Data.SetNumber('organic', I, 9 + 3 * Sin(I * 0.61 + 1) + I * 0.4);
  end;

  FAreaChart.AddSeries('area', 'month', 'direct',
    'name=Direct;color=#5FB4FF;stacked=true;fillalpha=0.34;outline=true');
  FAreaChart.AddSeries('area', 'month', 'partner',
    'name=Partner;color=#56D7A0;stacked=true;fillalpha=0.30;outline=true');
  FAreaChart.AddSeries('area', 'month', 'organic',
    'name=Organic;color=#FFB04C;stacked=true;fillalpha=0.28;outline=true');
  FAreaChart.Legend.Position := clpTop;
end;

procedure TOverviewPage.BuildBarChart;
var
  I: Integer;
begin
  FBarChart := CreateChart('', '', '');
  FBarChart.ShowTitle := False;
  FBarChart.ShowSubTitle := False;
  FBarChart.Padding := 8;
  FBarChart.Theme.TickFontSize := 9.5;
  FBarChart.Theme.LegendFontSize := 9.0;
  FBarChart.YAxis.Title := 'Units k';
  FBarChart.YAxis.TickCount := 4;

  FBarChart.Data.AddColumn('quarter');
  FBarChart.Data.AddColumn('plan');
  FBarChart.Data.AddColumn('actual');
  for I := 0 to 3 do
  begin
    FBarChart.Data.AddRow;
    FBarChart.Data.SetText('quarter', I, 'Q' + IntToStr(I + 1));
    FBarChart.Data.SetNumber('plan', I, 72 + I * 6);
    FBarChart.Data.SetNumber('actual', I, 68 + I * 11);
  end;

  FBarChart.AddSeries('bar', 'quarter', 'plan',
    'name=Plan;color=#56657A;barwidth=0.58');
  FBarChart.AddSeries('bar', 'quarter', 'actual',
    'name=Actual;color=#5FB4FF;barwidth=0.58;barborder=true');
  FBarChart.Legend.Position := clpTop;
  FBarChart.AddReferenceLine(85, cadHorizontal, 'QUOTA %v').Style := cssDash;
end;

procedure TOverviewPage.BuildPieChart;
var
  Labels: array[0..5] of SystemString;
  Values: array[0..5] of Double;
  I: Integer;
begin
  FPieChart := CreateChart('', '', '');
  FPieChart.ShowTitle := False;
  FPieChart.ShowSubTitle := False;
  FPieChart.Padding := 8;
  FPieChart.Theme.TickFontSize := 9.5;
  FPieChart.Theme.LegendFontSize := 9.0;
  { Percent-only labels are short enough to stay inside the ring band; the
    slice names live in the legend so no glyph has to straddle a colour edge. }
  FPieChart.Legend.Position := clpOutsideRight;

  FPieChart.Data.AddColumn('segment');
  FPieChart.Data.AddColumn('value');
  Labels[0] := 'Core'; Values[0] := 34;
  Labels[1] := 'Edge'; Values[1] := 22;
  Labels[2] := 'Cloud'; Values[2] := 18;
  Labels[3] := 'Mobile'; Values[3] := 12;
  Labels[4] := 'Lab'; Values[4] := 8;
  Labels[5] := 'Other'; Values[5] := 6;
  for I := 0 to 5 do
  begin
    FPieChart.Data.AddRow;
    FPieChart.Data.SetText('segment', I, Labels[I]);
    FPieChart.Data.SetNumber('value', I, Values[I]);
  end;

  FPieChart.AddSeries('pie', 'segment', 'value',
    'name=Portfolio;donut=0.48;showpercent=true;showlabels=false;minalabelangle=10;startangle=-90');
end;

procedure TOverviewPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Revenue trajectory',
    'line / smooth / dashed target / annotation', DemoAccent, ChartBody);
  RenderChart(FLineChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Channel contribution',
    'area / stacked / semi-transparent bands', DemoGreen, ChartBody);
  RenderChart(FAreaChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Quarterly delivery',
    'bar / grouped / category axis / quota reference', DemoAmber, ChartBody);
  RenderChart(FBarChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Portfolio mix',
    'pie / donut / collision-aware labels', DemoPink, ChartBody);
  RenderChart(FPieChart, AEngine, ChartBody);
end;

end.
