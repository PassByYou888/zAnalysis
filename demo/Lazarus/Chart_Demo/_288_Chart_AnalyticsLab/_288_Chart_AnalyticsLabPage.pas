unit _288_Chart_AnalyticsLabPage;

{ Demo 288: an analytics workbench rather than a type gallery.
  Ported from S:\Chart_Demo\_288_Chart_AnalyticsLab\
  ChartDemo.Page.AnalyticsLab.pas.

  Four cards combine the chart vocabulary in the way an operator would read it:
    * monthly revenue: bars for actual, line for plan, target reference
    * cohort retention: heatmap with two category axes and cell values
    * channel mix: donut whose slice colours come from the theme palette
    * latency percentiles: layered area bands with an SLA reference

  The data is synthetic but internally consistent; each card can be read on its
  own. The theme switch is still global: the same T key repaints every surface.

  Port notes: EnsureRange comes from FPC's Math unit, same semantics as the
  Delphi System.Math helper, so the retention clamp is unchanged. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TAnalyticsLabPage = class(TDemoPage)
  private
    FRevenueChart: TChart;
    FRetentionChart: TChart;
    FChannelChart: TChart;
    FLatencyChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildRevenueChart;
    procedure BuildRetentionChart;
    procedure BuildChannelChart;
    procedure BuildLatencyChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateAnalyticsLabPage: TDemoPage;

implementation

function CreateAnalyticsLabPage: TDemoPage;
begin
  Result := TAnalyticsLabPage.Create;
end;

constructor TAnalyticsLabPage.Create;
begin
  inherited Create;
  Id := 'analyticslab';
  Title := 'Analytics Workbench';
  SubTitle := 'Plan, retention, channel mix and percentile bands';
  Description := 'A four-card slice of an operational dashboard with references.';
  ReadmeLine := 'T cycles 30 themes; references, heatmap cells and area bands all follow the palette.';
  TypeList := 'TYPES ON THIS PAGE   bar / line / heatmap / pie / area';
  BuildRevenueChart;
  BuildRetentionChart;
  BuildChannelChart;
  BuildLatencyChart;
end;

procedure TAnalyticsLabPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.2;
  C.Theme.AxisTitleFontSize := 9.5;
end;

procedure TAnalyticsLabPage.BuildRevenueChart;
const
  Actual: array [0 .. 11] of Double =
    (62, 66, 71, 69, 76, 82, 80, 88, 91, 94, 99, 104);
  Plan: array [0 .. 11] of Double =
    (60, 64, 68, 72, 76, 80, 84, 88, 92, 96, 100, 104);
var
  I: Integer;
begin
  { The bar and line share one axis on purpose. A plan line floating above
    unrelated bars is a common dashboard mistake; this card keeps the two
    quantities comparable. }
  FRevenueChart := CreateChart('', '', '');
  PrepareCardChart(FRevenueChart);
  FRevenueChart.YAxis.Title := 'Revenue k';
  FRevenueChart.YAxis.TickCount := 4;
  FRevenueChart.Legend.Position := clpTop;

  FRevenueChart.Data.AddColumn('month');
  FRevenueChart.Data.AddColumn('actual');
  FRevenueChart.Data.AddColumn('plan');
  for I := 0 to 11 do
  begin
    FRevenueChart.Data.AddRow;
    FRevenueChart.Data.SetText('month', I, Format('M%.2d', [I + 1]));
    FRevenueChart.Data.SetNumber('actual', I, Actual[I]);
    FRevenueChart.Data.SetNumber('plan', I, Plan[I]);
  end;

  FRevenueChart.AddSeries('bar', 'month', 'actual',
    'name=Actual;color=#5FB4FF;barwidth=0.58;barborder=true');
  FRevenueChart.AddSeries('line', 'month', 'plan',
    'name=Plan;color=#FFB04C;marker=circle;markersize=3.2;linewidth=1.5');
  FRevenueChart.AddReferenceLine(100, cadHorizontal, 'TARGET %v').Style := cssDash;
end;

procedure TAnalyticsLabPage.BuildRetentionChart;
const
  CohortCount = 8;
  PeriodCount = 6;
var
  Cohort, Period, RowIndex: Integer;
  Value: Double;
  CohortYear, CohortQuarter: Integer;
begin
  FRetentionChart := CreateChart('', '', '');
  PrepareCardChart(FRetentionChart);
  FRetentionChart.XAxis.Title := 'Period';
  FRetentionChart.YAxis.Title := 'Cohort';
  FRetentionChart.XAxis.TickCount := 6;
  FRetentionChart.YAxis.TickCount := 8;

  FRetentionChart.Data.AddColumn('cohort');
  FRetentionChart.Data.AddColumn('period');
  FRetentionChart.Data.AddColumn('retention');
  RowIndex := 0;
  for Cohort := 0 to CohortCount - 1 do
    for Period := 0 to PeriodCount - 1 do
    begin
      { Retention decays with period and improves for newer cohorts; the
        small cohort offset keeps the grid from looking like one repeated row. }
      Value := 100 - Period * 12 - (CohortCount - Cohort) * 1.2 +
        2.5 * Sin(Period * 0.8 + Cohort * 0.4);
      Value := EnsureRange(Value, 8, 100);
      FRetentionChart.Data.AddRow;
      CohortYear := 2024 + Cohort div 4;
      CohortQuarter := Cohort mod 4 + 1;
      FRetentionChart.Data.SetText('cohort', RowIndex,
        Format('%dQ%d', [CohortYear, CohortQuarter]));
      FRetentionChart.Data.SetText('period', RowIndex,
        Format('P%d', [Period + 1]));
      FRetentionChart.Data.SetNumber('retention', RowIndex, Value);
      Inc(RowIndex);
    end;

  { The heatmap's first column is the horizontal category and ycolumn is the
    vertical category. Periods across, cohorts down: this is a retention table,
    not a transposed matrix. valueformat is a Delphi FormatFloat pattern, so
    '0.0' prints one decimal while '%.0f' would be printed literally. }
  FRetentionChart.AddSeries('heatmap', 'period', 'retention',
    'name=Retention;ycolumn=cohort;showvalues=true;valueformat=0.0;cellborder=true;gap=1;fontsize=8.0');
  FRetentionChart.Legend.Position := clpOutsideRight;
end;

procedure TAnalyticsLabPage.BuildChannelChart;
const
  Names: array [0 .. 5] of SystemString =
    ('Direct', 'Search', 'Social', 'Email', 'Partner', 'Affiliate');
  Values: array [0 .. 5] of Double = (34, 26, 18, 10, 8, 4);
var
  I: Integer;
begin
  FChannelChart := CreateChart('', '', '');
  PrepareCardChart(FChannelChart);
  FChannelChart.Legend.Position := clpOutsideRight;

  FChannelChart.Data.AddColumn('channel');
  FChannelChart.Data.AddColumn('share');
  for I := 0 to 5 do
  begin
    FChannelChart.Data.AddRow;
    FChannelChart.Data.SetText('channel', I, Names[I]);
    FChannelChart.Data.SetNumber('share', I, Values[I]);
  end;

  { No explicit colours: the donut must follow Theme.Colors, which is what
    makes the six chart types agree on a palette instead of each card inventing
    its own. }
  FChannelChart.AddSeries('pie', 'channel', 'share',
    'name=Channels;donut=0.42;startangle=-90;showlabels=false;showpercent=true');
end;

procedure TAnalyticsLabPage.BuildLatencyChart;
const
  DayCount = 21;
var
  I: Integer;
  P50, P90, P99: Double;
begin
  FLatencyChart := CreateChart('', '', '');
  PrepareCardChart(FLatencyChart);
  FLatencyChart.XAxis.Title := 'Day';
  FLatencyChart.YAxis.Title := 'Latency ms';
  FLatencyChart.XAxis.TickCount := 6;
  FLatencyChart.YAxis.TickCount := 4;
  FLatencyChart.Legend.Position := clpTop;

  FLatencyChart.Data.AddColumn('day');
  FLatencyChart.Data.AddColumn('p99');
  FLatencyChart.Data.AddColumn('p90');
  FLatencyChart.Data.AddColumn('p50');
  for I := 0 to DayCount - 1 do
  begin
    P50 := 140 + 18 * Sin(I * 0.24) + I * 1.2;
    P90 := 205 + 24 * Sin(I * 0.18 + 1) + I * 1.8;
    P99 := 280 + 30 * Cos(I * 0.15 + 0.4) + I * 2.5;
    FLatencyChart.Data.AddRow;
    FLatencyChart.Data.SetNumber('day', I, I);
    FLatencyChart.Data.SetNumber('p50', I, P50);
    FLatencyChart.Data.SetNumber('p90', I, P90);
    FLatencyChart.Data.SetNumber('p99', I, P99);
  end;

  { One filled envelope plus two inner strokes. Three stacked translucent fills
    would all start at zero and smear into a single grey block, so only the P99
    envelope carries a fill and P90/P50 stay as lines inside it: the fan shape
    is still readable and the bands do not cancel each other out. }
  FLatencyChart.AddSeries('area', 'day', 'p99',
    'name=P99;color=#FF7080;fillalpha=0.16;outline=true;linewidth=1.0');
  FLatencyChart.AddSeries('line', 'day', 'p90',
    'name=P90;color=#FFB04C;marker=none;linewidth=1.1');
  FLatencyChart.AddSeries('line', 'day', 'p50',
    'name=P50;color=#5FB4FF;marker=none;linewidth=1.3');
  FLatencyChart.AddReferenceLine(250, cadHorizontal, 'SLA %v').Style := cssDash;
end;

procedure TAnalyticsLabPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Revenue versus plan',
    'bar + line / one shared axis / target reference',
    DemoAccent, ChartBody);
  RenderChart(FRevenueChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Cohort retention',
    'heatmap / eight cohorts / six periods / value labels',
    DemoGreen, ChartBody);
  RenderChart(FRetentionChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Channel mix',
    'pie / donut / six palette slices / outside legend',
    DemoPink, ChartBody);
  RenderChart(FChannelChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Latency percentiles',
    'area envelope / P90 and P50 lines / SLA reference',
    DemoAmber, ChartBody);
  RenderChart(FLatencyChart, AEngine, ChartBody);
end;

end.
