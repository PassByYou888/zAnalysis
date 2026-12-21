unit _291_Chart_Effects2DPage;

{ Demo 291: six flat effects that are not variations of a plain bar or line.

  Ported from S:\Chart_Demo\_291_Chart_Effects2D\ChartDemo.Page.Effects2D.pas.

  The emphasis is on readable geometry, not decoration:
    waterfall   - running totals and positive/negative steps
    dumbbell    - low/high range with two endpoints
    bullet      - qualitative bands, actual value and target
    radar       - several columns around one radial scale
    streamgraph - symmetric stacked bands
    treemap     - area proportional to value

  This page uses 2 columns x 3 rows and tighter padding because six cards need
  every pixel they can get; the axis grid is switched off so the shapes carry
  the reading. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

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
  StageNames: array [0 .. 4] of SystemString =
    ('PIPELINE', 'NEW', 'CHURN', 'EXPANSION', 'CONTRACTION');
  Deltas: array [0 .. 4] of Double = (42, 18, -12, 9, -7);
var
  I: Integer;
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
  for I := 0 to High(StageNames) do
  begin
    FWaterfallChart.Data.AddRow;
    FWaterfallChart.Data.SetText('stage', I, StageNames[I]);
    FWaterfallChart.Data.SetNumber('delta', I, Deltas[I]);
  end;

  { downcolor paints the negative steps; the connector line is the running
    total path between columns, which is what makes a waterfall readable. }
  FWaterfallChart.AddSeries('waterfall', 'stage', 'delta',
    'name=ARR bridge;color=#4DA3FF;downcolor=#F26D78;showvalues=true;' +
    'barwidth=0.58;valuefontsize=8.2;connectorcolor=#7D8796');
end;

procedure TEffects2DPage.BuildDumbbell;
const
  Services: array [0 .. 4] of SystemString = ('API', 'AUTH', 'SEARCH', 'BILLING', 'MEDIA');
  Lows: array [0 .. 4] of Double = (38, 42, 51, 35, 58);
  Highs: array [0 .. 4] of Double = (74, 81, 96, 68, 88);
var
  I: Integer;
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
  for I := 0 to High(Services) do
  begin
    FDumbbellChart.Data.AddRow;
    FDumbbellChart.Data.SetText('service', I, Services[I]);
    FDumbbellChart.Data.SetNumber('low', I, Lows[I]);
    FDumbbellChart.Data.SetNumber('high', I, Highs[I]);
  end;

  { The series y column is the low end; high names the second endpoint column.
    Two endpoint colours plus one connector colour keep the range legible. }
  FDumbbellChart.AddSeries('dumbbell', 'service', 'low',
    'name=Latency;high=high;color=#55D6A1;startcolor=#55D6A1;endcolor=#FFB04C;' +
    'connectcolor=#6B7788;connectwidth=2.4;markersize=5.0;showvalues=true');
end;

procedure TEffects2DPage.BuildBullet;
const
  Teams: array [0 .. 3] of SystemString = ('CORE', 'EDGE', 'SEARCH', 'MEDIA');
  Actual: array [0 .. 3] of Double = (78, 62, 88, 54);
  Targets: array [0 .. 3] of Double = (85, 70, 90, 65);
var
  I: Integer;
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
  for I := 0 to High(Teams) do
  begin
    FBulletChart.Data.AddRow;
    FBulletChart.Data.SetText('team', I, Teams[I]);
    FBulletChart.Data.SetNumber('actual', I, Actual[I]);
    FBulletChart.Data.SetNumber('target', I, Targets[I]);
  end;

  { band1/band2 split the qualitative background into poor/fair/good; max is
    the band width, not the data range, so a fixed 100 keeps every row
    comparable across teams. }
  FBulletChart.AddSeries('bullet', 'team', 'actual',
    'name=Actual;target=target;color=#5FB4FF;targetcolor=#FFB04C;max=100;' +
    'band1=50;band2=75;barwidth=0.42;showvalues=true');
end;

procedure TEffects2DPage.BuildRadar;
const
  Dimensions: array [0 .. 5] of SystemString =
    ('SPEED', 'QUALITY', 'COVERAGE', 'COST', 'NPS', 'RETENTION');
  Current: array [0 .. 5] of Double = (82, 74, 68, 55, 77, 63);
  Target: array [0 .. 5] of Double = (90, 86, 80, 72, 88, 78);
var
  I: Integer;
begin
  FRadarChart := CreateChart('', '', '');
  PrepareCardChart(FRadarChart);
  FRadarChart.Legend.Position := clpTop;

  FRadarChart.Data.AddColumn('dimension');
  FRadarChart.Data.AddColumn('current');
  FRadarChart.Data.AddColumn('target');
  for I := 0 to High(Dimensions) do
  begin
    FRadarChart.Data.AddRow;
    FRadarChart.Data.SetText('dimension', I, Dimensions[I]);
    FRadarChart.Data.SetNumber('current', I, Current[I]);
    FRadarChart.Data.SetNumber('target', I, Target[I]);
  end;

  { columns names both polygon columns; max=100 fixes the outer ring so the two
    profiles stay comparable, and rings=4 gives four reference polygons. }
  FRadarChart.AddSeries('radar', 'dimension', 'current',
    'name=Current;columns=current|target;max=100;fillalpha=0.22;rings=4;' +
    'showlabels=true;linewidth=1.8;markersize=2.8;color=#5FB4FF');
end;

procedure TEffects2DPage.BuildStream;
const
  Months: array [0 .. 9] of SystemString =
    ('JAN', 'FEB', 'MAR', 'APR', 'MAY', 'JUN', 'JUL', 'AUG', 'SEP', 'OCT');
  Organic: array [0 .. 9] of Double = (22, 24, 26, 31, 35, 38, 42, 46, 49, 54);
  Paid: array [0 .. 9] of Double = (18, 20, 19, 22, 25, 24, 27, 29, 31, 33);
  Referral: array [0 .. 9] of Double = (8, 9, 11, 10, 13, 14, 13, 16, 18, 19);
  Direct: array [0 .. 9] of Double = (15, 14, 16, 18, 17, 20, 22, 23, 25, 27);
var
  I: Integer;
begin
  FStreamChart := CreateChart('', '', '');
  PrepareCardChart(FStreamChart);
  FStreamChart.Legend.Position := clpTop;

  FStreamChart.Data.AddColumn('month');
  FStreamChart.Data.AddColumn('organic');
  FStreamChart.Data.AddColumn('paid');
  FStreamChart.Data.AddColumn('referral');
  FStreamChart.Data.AddColumn('direct');
  for I := 0 to High(Months) do
  begin
    FStreamChart.Data.AddRow;
    FStreamChart.Data.SetText('month', I, Months[I]);
    FStreamChart.Data.SetNumber('organic', I, Organic[I]);
    FStreamChart.Data.SetNumber('paid', I, Paid[I]);
    FStreamChart.Data.SetNumber('referral', I, Referral[I]);
    FStreamChart.Data.SetNumber('direct', I, Direct[I]);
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
  Teams: array [0 .. 7] of SystemString =
    ('COMPUTE', 'STORAGE', 'NETWORK', 'AI', 'EDGE', 'SECURITY', 'DATA', 'OTHER');
  Spend: array [0 .. 7] of Double = (34, 23, 18, 38, 14, 11, 26, 9);
var
  I: Integer;
begin
  FTreemapChart := CreateChart('', '', '');
  PrepareCardChart(FTreemapChart);
  FTreemapChart.Legend.Position := clpNone;

  FTreemapChart.Data.AddColumn('team');
  FTreemapChart.Data.AddColumn('spend');
  for I := 0 to High(Teams) do
  begin
    FTreemapChart.Data.AddRow;
    FTreemapChart.Data.SetText('team', I, Teams[I]);
    FTreemapChart.Data.SetNumber('spend', I, Spend[I]);
  end;

  { No axes at all: a treemap is a pure area encoding, so the tiles carry their
    own labels and the gap keeps neighbouring rectangles separable. }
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
