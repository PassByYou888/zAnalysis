unit ChartDemo.Page.Effects2D;

{ Demo 291: six flat effects that are not variations of a plain bar/line.

  The emphasis is on readable geometry, not decoration:
    waterfall  - running totals and positive/negative steps
    dumbbell   - low/high range with two endpoints
    bullet     - qualitative bands, actual value and target
    radar      - several columns around one radial scale
    streamgraph- symmetric stacked bands
    treemap    - area proportional to value }

interface

uses
  System.SysUtils, System.Math,
  FMX.Types,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Common;

type
  TEffects2DPage = class(TDemoPage)
  private
    FWaterfallChart: TChart;
    FDumbbellChart: TChart;
    FBulletChart: TChart;
    FRadarChart: TChart;
    FStreamChart: TChart;
    FTreemapChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildWaterfall;
    procedure BuildDumbbell;
    procedure BuildBullet;
    procedure BuildRadar;
    procedure BuildStream;
    procedure BuildTreemap;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateEffects2DPage: TDemoPage;

implementation

function CreateEffects2DPage: TDemoPage;
begin
  Result := TEffects2DPage.Create;
end;

constructor TEffects2DPage.Create;
begin
  inherited Create;
  Id := 'effects2d';
  Title := '2D Effect Gallery';
  SubTitle := 'Waterfall, ranges, bullets, radar, streams and proportional tiles';
  Description := 'Six distinct flat-chart geometries that add explanatory power without a 3D camera.';
  ReadmeLine := 'T cycles 30 themes; every card is a registered series type.';
  TypeList := 'TYPES ON THIS PAGE   waterfall / dumbbell / bullet / radar / streamgraph / treemap';
  BuildWaterfall;
  BuildDumbbell;
  BuildBullet;
  BuildRadar;
  BuildStream;
  BuildTreemap;
end;

procedure TEffects2DPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 6;
  C.Theme.TickFontSize := 8.6;
  C.Theme.LegendFontSize := 7.8;
  C.Theme.AxisTitleFontSize := 9.0;
  C.XAxis.ShowGrid := False;
  C.YAxis.ShowGrid := False;
  C.YAxis.ShowZeroLine := False;
end;

procedure TEffects2DPage.BuildWaterfall;
const
  StageNames: array[0..4] of SystemString =
    ('PIPELINE', 'NEW', 'CHURN', 'EXPANSION', 'CONTRACTION');
  Deltas: array[0..4] of Double = (42, 18, -12, 9, -7);
var
  i: Integer;
begin
  FWaterfallChart := CreateChart('', '', '');
  PrepareCardChart(FWaterfallChart);
  FWaterfallChart.XAxis.Title := '';
  FWaterfallChart.YAxis.Title := 'ARR k';
  FWaterfallChart.XAxis.TickCount := 5;
  FWaterfallChart.YAxis.TickCount := 4;
  FWaterfallChart.Legend.Position := clpNone;

  FWaterfallChart.Data.AddColumn('stage');
  FWaterfallChart.Data.AddColumn('delta');
  for i := 0 to High(StageNames) do
  begin
    FWaterfallChart.Data.AddRow;
    FWaterfallChart.Data.SetText('stage', i, StageNames[i]);
    FWaterfallChart.Data.SetNumber('delta', i, Deltas[i]);
  end;

  FWaterfallChart.AddSeries('waterfall', 'stage', 'delta',
    'name=ARR bridge;color=#4DA3FF;downcolor=#F26D78;showvalues=true;' +
    'barwidth=0.58;valuefontsize=8.2;connectorcolor=#7D8796');
end;

procedure TEffects2DPage.BuildDumbbell;
const
  Services: array[0..4] of SystemString = ('API', 'AUTH', 'SEARCH', 'BILLING', 'MEDIA');
  Lows: array[0..4] of Double = (38, 42, 51, 35, 58);
  Highs: array[0..4] of Double = (74, 81, 96, 68, 88);
var
  i: Integer;
begin
  FDumbbellChart := CreateChart('', '', '');
  PrepareCardChart(FDumbbellChart);
  FDumbbellChart.XAxis.Title := '';
  FDumbbellChart.YAxis.Title := 'ms';
  FDumbbellChart.XAxis.TickCount := 5;
  FDumbbellChart.YAxis.TickCount := 4;
  FDumbbellChart.Legend.Position := clpNone;

  FDumbbellChart.Data.AddColumn('service');
  FDumbbellChart.Data.AddColumn('low');
  FDumbbellChart.Data.AddColumn('high');
  for i := 0 to High(Services) do
  begin
    FDumbbellChart.Data.AddRow;
    FDumbbellChart.Data.SetText('service', i, Services[i]);
    FDumbbellChart.Data.SetNumber('low', i, Lows[i]);
    FDumbbellChart.Data.SetNumber('high', i, Highs[i]);
  end;

  FDumbbellChart.AddSeries('dumbbell', 'service', 'low',
    'name=Latency;high=high;color=#55D6A1;startcolor=#55D6A1;endcolor=#FFB04C;' +
    'connectcolor=#6B7788;connectwidth=2.4;markersize=5.0;showvalues=true');
end;

procedure TEffects2DPage.BuildBullet;
const
  Teams: array[0..3] of SystemString = ('CORE', 'EDGE', 'SEARCH', 'MEDIA');
  Actual: array[0..3] of Double = (78, 62, 88, 54);
  Targets: array[0..3] of Double = (85, 70, 90, 65);
var
  i: Integer;
begin
  FBulletChart := CreateChart('', '', '');
  PrepareCardChart(FBulletChart);
  FBulletChart.XAxis.Title := '';
  FBulletChart.YAxis.Title := 'SLA %';
  FBulletChart.XAxis.TickCount := 4;
  FBulletChart.YAxis.TickCount := 4;
  FBulletChart.Legend.Position := clpNone;

  FBulletChart.Data.AddColumn('team');
  FBulletChart.Data.AddColumn('actual');
  FBulletChart.Data.AddColumn('target');
  for i := 0 to High(Teams) do
  begin
    FBulletChart.Data.AddRow;
    FBulletChart.Data.SetText('team', i, Teams[i]);
    FBulletChart.Data.SetNumber('actual', i, Actual[i]);
    FBulletChart.Data.SetNumber('target', i, Targets[i]);
  end;

  FBulletChart.AddSeries('bullet', 'team', 'actual',
    'name=Actual;target=target;color=#5FB4FF;targetcolor=#FFB04C;max=100;' +
    'band1=50;band2=75;barwidth=0.42;showvalues=true');
end;

procedure TEffects2DPage.BuildRadar;
const
  Dimensions: array[0..5] of SystemString =
    ('SPEED', 'QUALITY', 'COVERAGE', 'COST', 'NPS', 'RETENTION');
  Current: array[0..5] of Double = (82, 74, 68, 55, 77, 63);
  Target: array[0..5] of Double = (90, 86, 80, 72, 88, 78);
var
  i: Integer;
begin
  FRadarChart := CreateChart('', '', '');
  PrepareCardChart(FRadarChart);
  FRadarChart.Legend.Position := clpTop;

  FRadarChart.Data.AddColumn('dimension');
  FRadarChart.Data.AddColumn('current');
  FRadarChart.Data.AddColumn('target');
  for i := 0 to High(Dimensions) do
  begin
    FRadarChart.Data.AddRow;
    FRadarChart.Data.SetText('dimension', i, Dimensions[i]);
    FRadarChart.Data.SetNumber('current', i, Current[i]);
    FRadarChart.Data.SetNumber('target', i, Target[i]);
  end;

  FRadarChart.AddSeries('radar', 'dimension', 'current',
    'name=Current;columns=current|target;max=100;fillalpha=0.22;rings=4;' +
    'showlabels=true;linewidth=1.8;markersize=2.8;color=#5FB4FF');
end;

procedure TEffects2DPage.BuildStream;
const
  Months: array[0..9] of SystemString =
    ('JAN', 'FEB', 'MAR', 'APR', 'MAY', 'JUN', 'JUL', 'AUG', 'SEP', 'OCT');
  Organic: array[0..9] of Double = (22, 24, 26, 31, 35, 38, 42, 46, 49, 54);
  Paid: array[0..9] of Double = (18, 20, 19, 22, 25, 24, 27, 29, 31, 33);
  Referral: array[0..9] of Double = (8, 9, 11, 10, 13, 14, 13, 16, 18, 19);
  Direct: array[0..9] of Double = (15, 14, 16, 18, 17, 20, 22, 23, 25, 27);
var
  i: Integer;
begin
  FStreamChart := CreateChart('', '', '');
  PrepareCardChart(FStreamChart);
  FStreamChart.Legend.Position := clpTop;

  FStreamChart.Data.AddColumn('month');
  FStreamChart.Data.AddColumn('organic');
  FStreamChart.Data.AddColumn('paid');
  FStreamChart.Data.AddColumn('referral');
  FStreamChart.Data.AddColumn('direct');
  for i := 0 to High(Months) do
  begin
    FStreamChart.Data.AddRow;
    FStreamChart.Data.SetText('month', i, Months[i]);
    FStreamChart.Data.SetNumber('organic', i, Organic[i]);
    FStreamChart.Data.SetNumber('paid', i, Paid[i]);
    FStreamChart.Data.SetNumber('referral', i, Referral[i]);
    FStreamChart.Data.SetNumber('direct', i, Direct[i]);
  end;

  { The four channels already have a legend, so the in-plot series captions are
    switched off: with four nearly parallel bands those captions stack on the
    right edge and print over each other. }
  FStreamChart.AddSeries('streamgraph', 'month', 'organic',
    'name=Traffic;columns=organic|paid|referral|direct;fillalpha=0.58;' +
    'showlabels=false;color=#5FB4FF');
end;

procedure TEffects2DPage.BuildTreemap;
const
  Teams: array[0..7] of SystemString =
    ('COMPUTE', 'STORAGE', 'NETWORK', 'AI', 'EDGE', 'SECURITY', 'DATA', 'OTHER');
  Spend: array[0..7] of Double = (34, 23, 18, 38, 14, 11, 26, 9);
var
  i: Integer;
begin
  FTreemapChart := CreateChart('', '', '');
  PrepareCardChart(FTreemapChart);
  FTreemapChart.Legend.Position := clpNone;

  FTreemapChart.Data.AddColumn('team');
  FTreemapChart.Data.AddColumn('spend');
  for i := 0 to High(Teams) do
  begin
    FTreemapChart.Data.AddRow;
    FTreemapChart.Data.SetText('team', i, Teams[i]);
    FTreemapChart.Data.SetNumber('spend', i, Spend[i]);
  end;

  FTreemapChart.AddSeries('treemap', 'team', 'spend',
    'name=Spend;gap=2;showlabels=true;color=#5FB4FF');
end;

procedure TEffects2DPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 3, 16, 14);
  DemoCard(AEngine, Cell, '01', 'Revenue bridge',
    'waterfall / running total / positive and negative steps',
    DemoAccent, ChartBody);
  RenderChart(FWaterfallChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 3, 16, 14);
  DemoCard(AEngine, Cell, '02', 'Latency range',
    'dumbbell / low and high endpoints / one category row each',
    DemoGreen, ChartBody);
  RenderChart(FDumbbellChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 3, 16, 14);
  DemoCard(AEngine, Cell, '03', 'SLA by team',
    'bullet / qualitative bands / actual bar / target tick',
    DemoAmber, ChartBody);
  RenderChart(FBulletChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 3, 16, 14);
  DemoCard(AEngine, Cell, '04', 'Product scorecard',
    'radar / six dimensions / current versus target',
    DemoViolet, ChartBody);
  RenderChart(FRadarChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 2, 2, 3, 16, 14);
  DemoCard(AEngine, Cell, '05', 'Channel stream',
    'streamgraph / four channels / symmetric stacked bands',
    DemoPink, ChartBody);
  RenderChart(FStreamChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 2, 2, 3, 16, 14);
  DemoCard(AEngine, Cell, '06', 'Cloud spend tiles',
    'treemap / proportional rectangles / direct labels',
    DemoCyan, ChartBody);
  RenderChart(FTreemapChart, AEngine, ChartBody);
end;

end.
