unit _294_Chart_Effects2D_FlowPage;

{ Demo 294: rank, sample and density views.

  Ported from S:\Chart_Demo\_294_Chart_Effects2D_Flow\
  ChartDemo.Page.Effects2D.Flow.pas.

  Cards:
    * bump: five product ranks over five years
    * beeswarm: per-channel latency samples with collision offsets
    * hexbin: density bins over numeric throughput/latency
    * parallel: five normalised axes for ten models

  Note the rank encoding: a bump chart works on 1..N ranks, so the table stores
  inverted scores (100 - rank*10) and gets a normal upward axis for free. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TEffects2DFlowPage = class(TDemoPage)
  private
    FBumpChart: TChart;
    FBeeswarmChart: TChart;
    FHexbinChart: TChart;
    FParallelChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildBumpChart;
    procedure BuildBeeswarmChart;
    procedure BuildHexbinChart;
    procedure BuildParallelChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateEffects2DFlowPage: TDemoPage;

implementation

function CreateEffects2DFlowPage: TDemoPage;
begin
  Result := TEffects2DFlowPage.Create;
end;

constructor TEffects2DFlowPage.Create;
begin
  inherited Create;
  Id := 'effects2d_flow';
  Title := '2D Effect Gallery III';
  SubTitle := 'Ranks, swarms, density bins and parallel profiles';
  Description := 'Four analytic flat forms with custom layout and collision logic.';
  ReadmeLine := 'T cycles 30 themes; bump, beeswarm, hexbin and parallel.';
  TypeList := 'TYPES ON THIS PAGE   bump / beeswarm / hexbin / parallel';
  BuildBumpChart;
  BuildBeeswarmChart;
  BuildHexbinChart;
  BuildParallelChart;
end;

procedure TEffects2DFlowPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 10;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.0;
  C.Theme.AxisTitleFontSize := 9.6;
  C.XAxis.ShowGrid := False;
  C.YAxis.ShowGrid := False;
  C.YAxis.ShowZeroLine := False;
  C.Legend.Position := clpNone;
end;

procedure TEffects2DFlowPage.BuildBumpChart;
const
  Products: array [0 .. 4] of SystemString = ('ALPHA', 'BRAVO', 'CHARLIE', 'DELTA', 'ECHO');
  Years: array [0 .. 4] of SystemString = ('2021', '2022', '2023', '2024', '2025');
  Ranks: array [0 .. 4, 0 .. 4] of Double = (
    (1, 3, 4, 2, 1),
    (4, 2, 1, 3, 2),
    (2, 1, 2, 1, 3),
    (5, 5, 3, 4, 4),
    (3, 4, 5, 5, 5));
var
  I, J: Integer;
begin
  FBumpChart := CreateChart('', '', '');
  PrepareCardChart(FBumpChart);
  { The board expands columns= into one series per year, so the legend would list
    five year swatches that do not map to the five rank paths. The year titles on
    the top line and the product names on the right carry that job instead. }
  FBumpChart.Legend.Position := clpNone;
  FBumpChart.XAxis.ShowLabels := False;
  FBumpChart.YAxis.ShowLabels := False;
  FBumpChart.XAxis.ShowGrid := False;
  FBumpChart.YAxis.ShowGrid := False;

  FBumpChart.Data.AddColumn('product', cckText);
  for J := 0 to High(Years) do
    FBumpChart.Data.AddColumn(Years[J]);
  for I := 0 to High(Products) do
  begin
    FBumpChart.Data.AddRow;
    FBumpChart.Data.SetText('product', FBumpChart.Data.RowCount - 1, Products[I]);
    for J := 0 to High(Years) do
      FBumpChart.Data.SetNumber(Years[J], FBumpChart.Data.RowCount - 1,
        100 - Ranks[I, J] * 10);
  end;

  { The bump renderer expands 'columns=' into one series per year and only the
    instance whose Y column is the first entry of that list paints the chart, so
    the y column here must be 2021, not 2025: with 2025 every instance bailed out
    early and the card stayed empty. showlabels is what puts the year titles on
    the top line and the product names at the right end of each path. }
  FBumpChart.AddSeries('bump', 'product', '2021',
    'name=Rank;columns=2021|2022|2023|2024|2025;smooth=true;' +
    'showlabels=true;linewidth=2.2;markersize=3.4');
end;

procedure TEffects2DFlowPage.BuildBeeswarmChart;
const
  Channels: array [0 .. 5] of SystemString = ('API', 'AUTH', 'SEARCH', 'BILLING', 'MEDIA', 'EDGE');
  SamplesPerChannel = 22;
var
  C, S: Integer;
  Value: Double;
begin
  FBeeswarmChart := CreateChart('', '', '');
  PrepareCardChart(FBeeswarmChart);
  FBeeswarmChart.XAxis.Title := 'Channel';
  FBeeswarmChart.YAxis.Title := 'Latency ms';
  FBeeswarmChart.XAxis.TickCount := 6;
  FBeeswarmChart.YAxis.TickCount := 4;

  FBeeswarmChart.Data.AddColumn('channel', cckText);
  FBeeswarmChart.Data.AddColumn('latency');
  for C := 0 to High(Channels) do
    for S := 0 to SamplesPerChannel - 1 do
    begin
      { A slow upward drift plus two fast waves: every channel gets the same
        shape family, so only the vertical shift separates the six columns. }
      Value := 28 + C * 5.5 +
        7.5 * Sin((S * 1.7 + C * 2.1) * 0.42) +
        3.2 * Cos((S * 2.3 - C) * 0.27) +
        S * 0.22;
      FBeeswarmChart.Data.AddRow;
      FBeeswarmChart.Data.SetText('channel', FBeeswarmChart.Data.RowCount - 1, Channels[C]);
      FBeeswarmChart.Data.SetNumber('latency', FBeeswarmChart.Data.RowCount - 1,
        Max(8.0, Value));
    end;

  { The swarm spreads colliding dots sideways inside the category band; the
    median tick is what still lets a reader compare the six columns. }
  FBeeswarmChart.AddSeries('beeswarm', 'channel', 'latency',
    'name=Latency;color=#F58A5B;markersize=3.0;fillalpha=0.58;' +
    'showmedian=true;showlabels=false');
end;

procedure TEffects2DFlowPage.BuildHexbinChart;
const
  PointCount = 190;
var
  I: Integer;
  X, Y, A: Double;
begin
  FHexbinChart := CreateChart('', '', '');
  PrepareCardChart(FHexbinChart);
  FHexbinChart.XAxis.Title := 'Throughput';
  FHexbinChart.YAxis.Title := 'Latency';
  FHexbinChart.XAxis.TickCount := 5;
  FHexbinChart.YAxis.TickCount := 4;

  FHexbinChart.Data.AddColumn('x');
  FHexbinChart.Data.AddColumn('y');
  for I := 0 to PointCount - 1 do
  begin
    { Two circles of different period plus a small per-sample jitter: the cloud
      has an interior structure, which is the point of binning it into hexagons
      instead of plotting 190 dots. }
    A := I * 0.37;
    X := 42 + 26 * Sin(A * 0.7) + 11 * Cos(A * 1.3) + (I mod 9) * 0.8;
    Y := 58 - 18 * Cos(A * 0.9) + 9 * Sin(A * 1.7) + (I mod 7) * 0.6;
    FHexbinChart.Data.AddRow;
    FHexbinChart.Data.SetNumber('x', FHexbinChart.Data.RowCount - 1, X);
    FHexbinChart.Data.SetNumber('y', FHexbinChart.Data.RowCount - 1, Y);
  end;

  { lowcolor/highcolor define the density ramp; showcount stays off so the
    reading is the ramp itself and not 130 numbers. }
  FHexbinChart.AddSeries('hexbin', 'x', 'y',
    'name=Density;binsx=13;binsy=10;fillalpha=0.88;showcount=false;' +
    'lowcolor=#214A7A;highcolor=#FFB03A');
end;

procedure TEffects2DFlowPage.BuildParallelChart;
const
  Dims: array [0 .. 4] of SystemString = ('SPEED', 'QUALITY', 'COVERAGE', 'COST', 'NPS');
  Models: array [0 .. 9] of SystemString = (
    'M-A', 'M-B', 'M-C', 'M-D', 'M-E', 'M-F', 'M-G', 'M-H', 'M-I', 'M-J');
  Scores: array [0 .. 9, 0 .. 4] of Double = (
    (88, 72, 64, 55, 70), (72, 88, 76, 42, 78),
    (64, 80, 90, 68, 62), (94, 62, 54, 35, 58),
    (58, 92, 82, 74, 84), (80, 76, 70, 60, 66),
    (68, 84, 96, 80, 72), (90, 68, 60, 48, 54),
    (76, 90, 88, 70, 88), (84, 74, 78, 52, 76));
var
  I, J: Integer;
begin
  FParallelChart := CreateChart('', '', '');
  PrepareCardChart(FParallelChart);
  FParallelChart.XAxis.ShowLabels := False;
  FParallelChart.YAxis.ShowLabels := False;
  FParallelChart.XAxis.ShowGrid := False;
  FParallelChart.YAxis.ShowGrid := False;

  FParallelChart.Data.AddColumn('model', cckText);
  for J := 0 to High(Dims) do
    FParallelChart.Data.AddColumn(Dims[J]);
  for I := 0 to High(Models) do
  begin
    FParallelChart.Data.AddRow;
    FParallelChart.Data.SetText('model', FParallelChart.Data.RowCount - 1, Models[I]);
    for J := 0 to High(Dims) do
      FParallelChart.Data.SetNumber(Dims[J], FParallelChart.Data.RowCount - 1, Scores[I, J]);
  end;

  { linealpha keeps ten overlapping profiles readable: the bundle shows the
    shape of the population, and a single dark line still stands out. }
  FParallelChart.AddSeries('parallel', 'model', 'SPEED',
    'name=Models;columns=SPEED|QUALITY|COVERAGE|COST|NPS;' +
    'showlabels=true;linealpha=0.34;linewidth=1.5');
end;

procedure TEffects2DFlowPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Product rank bump',
    'bump / five years / five products / crossing rank paths',
    DemoGreen, ChartBody);
  RenderChart(FBumpChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Latency beeswarm',
    'beeswarm / six channels / 22 samples / collision-free dots',
    DemoAmber, ChartBody);
  RenderChart(FBeeswarmChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Throughput hexbins',
    'hexbin / 13 x 10 bins / heat ramp / 190 observations',
    DemoViolet, ChartBody);
  RenderChart(FHexbinChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Model parallel axes',
    'parallel / five normalised dimensions / ten model profiles',
    DemoAccent, ChartBody);
  RenderChart(FParallelChart, AEngine, ChartBody);
end;

end.
