unit _290_Chart_Depth3DPage;

{ Demo 290: charts that use a real Z axis, not only a pixel-extruded front face.

  Ported from S:\Chart_Demo\_290_Chart_Depth3D\ChartDemo.Page.Depth3D.pas.

  Four cards:
    * demand surface: surface3d height field over month x region
    * quarterly matrix: bars3d columns on a region x quarter floor
    * plan depth stack: four ribbon3d runs placed at four Z planes
    * latency cloud: cloud3d X-Y-Z points with floor stems

  X and Y are still the normal chart axes. Z is an explicit depth column
  projected up-right; the front plane is compressed by depthx/depthy so the
  whole object stays inside the plot clip.

  Port note: this page sets DataRevision 2 because the cloud card buckets its
  load column into 5 percent slots; the shared data dumper uses that number in
  the file signature, so old cached files are ignored instead of mixing two
  data shapings. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TDepth3DPage = class(TDemoPage)
  private
    FSurfaceChart: TChart;
    FMatrixChart: TChart;
    FRibbonChart: TChart;
    FCloudChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildSurfaceChart;
    procedure BuildMatrixChart;
    procedure BuildRibbonChart;
    procedure BuildCloudChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateDepth3DPage: TDemoPage;

implementation

function CreateDepth3DPage: TDemoPage;
begin
  Result := TDepth3DPage.Create;
end;

constructor TDepth3DPage.Create;
begin
  inherited Create;
  Id := 'depth3d';
  Title := 'Depth 3D Chart Gallery';
  SubTitle := 'A real Z axis: surfaces, matrices, ribbons and clouds recede into depth';
  Description := 'Four depth-aware registered series sharing one oblique projection.';
  ReadmeLine := 'T cycles 30 themes; X/Y stay measurable, Z is an explicit depth axis.';
  TypeList := 'TYPES ON THIS PAGE   surface3d / bars3d / ribbon3d / cloud3d';
  DataRevision := 2;
  BuildSurfaceChart;
  BuildMatrixChart;
  BuildRibbonChart;
  BuildCloudChart;
end;

procedure TDepth3DPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.2;
  C.Theme.AxisTitleFontSize := 9.5;
  { A depth card already spends ink on the floor grid and the back frame, so the
    normal grid and the zero line would only add noise under the solids. }
  C.XAxis.ShowGrid := False;
  C.YAxis.ShowGrid := False;
  C.YAxis.ShowZeroLine := False;
end;

procedure TDepth3DPage.BuildSurfaceChart;
const
  MonthCount = 12;
  RegionCount = 4;
var
  X, Z: Integer;
  Demand: Double;
begin
  FSurfaceChart := CreateChart('', '', '');
  PrepareCardChart(FSurfaceChart);
  FSurfaceChart.XAxis.Title := 'Month';
  FSurfaceChart.YAxis.Title := 'Demand k';
  FSurfaceChart.XAxis.TickCount := 5;
  FSurfaceChart.XAxis.TickInteger := True;
  FSurfaceChart.XAxis.TickFormat := '0';
  FSurfaceChart.YAxis.TickCount := 4;
  FSurfaceChart.Legend.Position := clpNone;

  FSurfaceChart.Data.AddColumn('month');
  FSurfaceChart.Data.AddColumn('region');
  FSurfaceChart.Data.AddColumn('demand');
  for Z := 0 to RegionCount - 1 do
    for X := 1 to MonthCount do
    begin
      Demand := 48 + X * 2.2 + 10 * Sin(X * 0.55 + Z * 0.9) +
        6 * Cos(Z * 0.75) + 3 * Sin(X * 0.20);
      FSurfaceChart.Data.AddRow;
      FSurfaceChart.Data.SetNumber('month', FSurfaceChart.Data.RowCount - 1, X);
      FSurfaceChart.Data.SetNumber('region', FSurfaceChart.Data.RowCount - 1, Z);
      FSurfaceChart.Data.SetNumber('demand', FSurfaceChart.Data.RowCount - 1, Demand);
    end;

  { One continuous surface, with the Z labels naming the four regions. The
    front X/Y plane is compressed by depthx/depthy so the back ridge stays
    inside the plot. }
  FSurfaceChart.AddSeries('surface3d', 'month', 'demand',
    'name=Demand;color=#5FB4FF;zcolumn=region;depthx=44;depthy=52;' +
    'showframe=true;showlabels=true;showcurtains=true;fillalpha=0.88;zlabels=N|S|E|W;legend=false');
end;

procedure TDepth3DPage.BuildMatrixChart;
const
  Regions: array [0 .. 5] of SystemString =
    ('NORTH', 'SOUTH', 'EAST', 'WEST', 'CENTRAL', 'OVERSEAS');
  RegionBase: array [0 .. 5] of Double = (46, 39, 55, 34, 44, 37);
  QuarterAdd: array [0 .. 3] of Double = (0, 9, 18, 27);
  RegionCount = 6;
  QuarterCount = 4;
var
  R, Q: Integer;
  V: Double;
begin
  FMatrixChart := CreateChart('', '', '');
  PrepareCardChart(FMatrixChart);
  FMatrixChart.XAxis.Title := '';
  FMatrixChart.YAxis.Title := 'Units k';
  { The grid owns its region captions: xlabels carries the six names and the
    facade prints them under the plot, which is where a reader looks, so the
    numeric axis labels stay switched on as well. }
  FMatrixChart.XAxis.TickCount := 5;
  FMatrixChart.YAxis.TickCount := 4;
  FMatrixChart.Legend.Position := clpNone;

  FMatrixChart.Data.AddColumn('region');
  FMatrixChart.Data.AddColumn('quarter');
  FMatrixChart.Data.AddColumn('units');
  for Q := 0 to QuarterCount - 1 do
    for R := 0 to RegionCount - 1 do
    begin
      V := RegionBase[R] + QuarterAdd[Q] + 3 * Sin((R + 1) * 1.4 + Q * 0.8);
      FMatrixChart.Data.AddRow;
      FMatrixChart.Data.SetNumber('region', FMatrixChart.Data.RowCount - 1, R + 1);
      FMatrixChart.Data.SetNumber('quarter', FMatrixChart.Data.RowCount - 1, Q);
      FMatrixChart.Data.SetNumber('units', FMatrixChart.Data.RowCount - 1, V);
    end;

  { A region x quarter floor with one column per cell. The custom X labels sit
    on the front floor edge; quarter names label the depth axis. }
  FMatrixChart.AddSeries('bars3d', 'region', 'units',
    'name=Units;color=#FFB04C;zcolumn=quarter;depthx=46;depthy=54;' +
    'showframe=true;showlabels=true;barwidth=0.60;zbarwidth=0.38;' +
    'barborder=true;linewidth=0.7;xlabels=NORTH|SOUTH|EAST|WEST|CENTRAL|OVERSEAS;' +
    'zlabels=Q1|Q2|Q3|Q4;legend=false');
end;

procedure TDepth3DPage.BuildRibbonChart;
const
  MonthCount = 12;
var
  I: Integer;
  Plan, Actual, Forecast, Stretch: Double;
begin
  FRibbonChart := CreateChart('', '', '');
  PrepareCardChart(FRibbonChart);
  FRibbonChart.XAxis.Title := 'Month';
  FRibbonChart.YAxis.Title := 'Active k';
  FRibbonChart.XAxis.TickCount := 6;
  FRibbonChart.XAxis.TickInteger := True;
  FRibbonChart.XAxis.TickFormat := '0';
  FRibbonChart.YAxis.TickCount := 4;
  FRibbonChart.Legend.Position := clpTop;

  FRibbonChart.Data.AddColumn('month');
  FRibbonChart.Data.AddColumn('plan');
  FRibbonChart.Data.AddColumn('actual');
  FRibbonChart.Data.AddColumn('forecast');
  FRibbonChart.Data.AddColumn('stretch');
  for I := 1 to MonthCount do
  begin
    Plan := 46 + I * 3.2;
    Actual := Plan - 4.5 + 4.8 * Sin(I * 0.55) + 2.2 * Cos(I * 0.21);
    Forecast := Plan + 1.8 + 2.6 * Sin(I * 0.38 + 0.8);
    Stretch := Plan + 7.5 + 3.4 * Cos(I * 0.30);
    FRibbonChart.Data.AddRow;
    FRibbonChart.Data.SetNumber('month', I - 1, I);
    FRibbonChart.Data.SetNumber('plan', I - 1, Plan);
    FRibbonChart.Data.SetNumber('actual', I - 1, Actual);
    FRibbonChart.Data.SetNumber('forecast', I - 1, Forecast);
    FRibbonChart.Data.SetNumber('stretch', I - 1, Stretch);
  end;

  { Only the back ribbon paints the floor frame. The in-plot depth ruler is
    switched off here: the ribbons run to the right plot edge, so a ruler drawn
    outside that edge would be clipped, and the legend already names the four
    depth planes. Card 2 shows the depth ruler on a floor that has room for it. }
  FRibbonChart.YAxis.SetRange(0, 95);
  FRibbonChart.AddSeries('ribbon3d', 'month', 'stretch',
    'name=Stretch;color=#A78BFA;z=3;zmin=0;zmax=3;depthx=52;depthy=58;' +
    'showframe=true;showlabels=false;fillalpha=0.22;smooth=true;linewidth=1.8;base=40;' +
    'marker=circle;markersize=2.6');
  FRibbonChart.AddSeries('ribbon3d', 'month', 'forecast',
    'name=Forecast;color=#FFB04C;z=2;zmin=0;zmax=3;fillalpha=0.26;smooth=true;' +
    'linewidth=2.0;marker=circle;markersize=2.7;showframe=false;base=40');
  FRibbonChart.AddSeries('ribbon3d', 'month', 'actual',
    'name=Actual;color=#56D7A0;z=1;zmin=0;zmax=3;fillalpha=0.30;smooth=true;' +
    'linewidth=2.2;marker=circle;markersize=3.0;showframe=false;base=40');
  FRibbonChart.AddSeries('ribbon3d', 'month', 'plan',
    'name=Plan;color=#5FB4FF;z=0;zmin=0;zmax=3;fillalpha=0.32;smooth=true;' +
    'linewidth=2.4;marker=circle;markersize=3.0;showframe=false;base=40');
end;

procedure TDepth3DPage.BuildCloudChart;
const
  PointCount = 64;
var
  I: Integer;
  Load, Node, Latency: Double;
begin
  FCloudChart := CreateChart('', '', '');
  PrepareCardChart(FCloudChart);
  FCloudChart.XAxis.Title := 'Load %';
  FCloudChart.YAxis.Title := 'Latency ms';
  FCloudChart.XAxis.TickCount := 5;
  FCloudChart.YAxis.TickCount := 4;
  FCloudChart.Legend.Position := clpNone;

  { cloud3d is a matrix type: its x column is a category domain, not a dense
    numeric axis. Feeding 64 distinct float loads would create 64 categories
    whose captions are six-decimal numbers printed on top of each other, so the
    load is bucketed to 5 % steps and the captions are supplied explicitly.
    The latency itself still uses the exact load, only the x slot is snapped. }
  FCloudChart.Data.AddColumn('load');
  FCloudChart.Data.AddColumn('tier');
  FCloudChart.Data.AddColumn('latency');
  for I := 0 to PointCount - 1 do
  begin
    Load := 9 + I * 1.37 + 5.0 * Sin(I * 0.91);
    if Load > 95 then
      Load := 95;
    Node := I mod 4;
    Latency := 42 + Load * 1.8 + 14 * Sin(I * 1.7) + 7 * Cos(I * 0.43) + Node * 11;
    Load := 5 * Round(Load / 5);
    if Load < 5 then
      Load := 5;
    FCloudChart.Data.AddRow;
    FCloudChart.Data.SetNumber('load', I, Load);
    FCloudChart.Data.SetNumber('tier', I, Node);
    FCloudChart.Data.SetNumber('latency', I, Latency);
  end;

  { Back-to-front point cloud with a floor stem under every sample. Marker size
    shrinks slightly with depth, which supplies perspective without a camera.
    xlabels names the 19 load buckets from 5 to 95 in ascending order, which is
    the order the grid axis sorts numbers into. }
  FCloudChart.AddSeries('cloud3d', 'load', 'latency',
    'name=Samples;color=#A78BFA;zcolumn=tier;depthx=56;depthy=64;' +
    'showframe=true;showlabels=true;markersize=5.4;zlabels=T1|T2|T3|T4;legend=false;' +
    'xlabels=5|10|15|20|25|30|35|40|45|50|55|60|65|70|75|80|85|90|95');
end;

procedure TDepth3DPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Demand surface',
    'surface3d / month x region / continuous X-Z mesh / depth 44 px',
    DemoAccent, ChartBody);
  RenderChart(FSurfaceChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Quarterly matrix',
    'bars3d / 6 regions x 4 quarters / columns on a depth floor',
    DemoAmber, ChartBody);
  RenderChart(FMatrixChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Plan depth stack',
    'ribbon3d / four plans on four Z planes / shared projection',
    DemoGreen, ChartBody);
  RenderChart(FRibbonChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Latency cloud',
    'cloud3d / X-Y-Z samples / floor stems / back-to-front markers',
    DemoViolet, ChartBody);
  RenderChart(FCloudChart, AEngine, ChartBody);
end;

end.
