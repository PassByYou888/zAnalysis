unit ChartDemo.Page.Effects3D.More;

{ Demo 295: four extruded depth effects.

  Cards:
    * voxel3d: matrix of solid cubes on an X/Z grid
    * waterfall3d: filled curtains at each Z plane
    * donut3d: extruded radial donut with a visible thickness wall
    * funnel3d: stacked elliptical conversion stages }

interface

uses
  System.SysUtils, System.Math,
  FMX.Types,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Common;

type
  TEffects3DMorePage = class(TDemoPage)
  private
    FVoxelChart: TChart;
    FWaterfallChart: TChart;
    FDonutChart: TChart;
    FFunnelChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildVoxelChart;
    procedure BuildWaterfallChart;
    procedure BuildDonutChart;
    procedure BuildFunnelChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateEffects3DMorePage: TDemoPage;

implementation

function CreateEffects3DMorePage: TDemoPage;
begin
  Result := TEffects3DMorePage.Create;
end;

constructor TEffects3DMorePage.Create;
begin
  inherited Create;
  Id := 'effects3d_more';
  Title := '3D Effect Gallery II';
  SubTitle := 'Voxels, waterfall curtains, extruded donut and funnel';
  Description := 'Four additional depth effects with real projected Z geometry.';
  ReadmeLine := 'T cycles 30 themes; voxel3d, waterfall3d, donut3d and funnel3d.';
  TypeList := 'TYPES ON THIS PAGE   voxel3d / waterfall3d / donut3d / funnel3d';
  BuildVoxelChart;
  BuildWaterfallChart;
  BuildDonutChart;
  BuildFunnelChart;
end;

procedure TEffects3DMorePage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 10;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.2;
  C.Theme.AxisTitleFontSize := 9.6;
  C.XAxis.ShowGrid := False;
  C.YAxis.ShowGrid := False;
  C.YAxis.ShowZeroLine := False;
  C.Legend.Position := clpNone;
end;

procedure TEffects3DMorePage.BuildVoxelChart;
const
  QuarterNames: array[0..3] of SystemString = ('Q1', 'Q2', 'Q3', 'Q4');
  MonthCount = 6;
  QuarterCount = 4;
var
  X, Z: Integer;
  Load: Double;
  ZLabels: SystemString;
begin
  FVoxelChart := CreateChart('', '', '');
  PrepareCardChart(FVoxelChart);
  FVoxelChart.XAxis.Title := 'Month';
  FVoxelChart.YAxis.Title := 'Load';
  FVoxelChart.XAxis.TickCount := 6;
  FVoxelChart.XAxis.TickInteger := True;
  FVoxelChart.XAxis.TickFormat := '0';
  FVoxelChart.YAxis.TickCount := 4;

  FVoxelChart.Data.AddColumn('month');
  FVoxelChart.Data.AddColumn('quarter');
  FVoxelChart.Data.AddColumn('load');
  for Z := 0 to QuarterCount - 1 do
    for X := 1 to MonthCount do
    begin
      Load := 34 + X * 4.2 + Z * 6.5 + 7.5 * Sin(X * 0.62 + Z * 0.9) +
        3.5 * Cos(X * 0.25 + Z * 1.3);
      FVoxelChart.Data.AddRow;
      FVoxelChart.Data.SetNumber('month', FVoxelChart.Data.RowCount - 1, X);
      FVoxelChart.Data.SetNumber('quarter', FVoxelChart.Data.RowCount - 1, Z);
      FVoxelChart.Data.SetNumber('load', FVoxelChart.Data.RowCount - 1, Load);
    end;

  { The z captions come from the same array that names the quarters, so a
    renamed quarter cannot leave the depth scale stale. }
  ZLabels := '';
  for Z := 0 to High(QuarterNames) do
  begin
    if ZLabels <> '' then
      ZLabels := ZLabels + '|';
    ZLabels := ZLabels + QuarterNames[Z];
  end;

  { A modest depth: at 56/64 pixels per row the far quarter lifted a whole
    cube height above its value and left the plot rectangle. }
  FVoxelChart.AddSeries('voxel3d', 'month', 'load',
    'name=Load;color=#7FD8B8;zcolumn=quarter;depthx=34;depthy=28;' +
    'cube=0.58;showframe=true;showlabels=true;fillalpha=0.92;zlabels=' + ZLabels);
end;

procedure TEffects3DMorePage.BuildWaterfallChart;
const
  QuarterNames: array[0..3] of SystemString = ('Q1', 'Q2', 'Q3', 'Q4');
  MonthCount = 12;
  QuarterCount = 4;
var
  X, Z: Integer;
  Value: Double;
begin
  FWaterfallChart := CreateChart('', '', '');
  PrepareCardChart(FWaterfallChart);
  FWaterfallChart.XAxis.Title := 'Month';
  FWaterfallChart.YAxis.Title := 'Revenue';
  FWaterfallChart.XAxis.TickCount := 5;
  FWaterfallChart.XAxis.TickInteger := True;
  FWaterfallChart.XAxis.TickFormat := '0';
  FWaterfallChart.YAxis.TickCount := 4;

  FWaterfallChart.Data.AddColumn('month');
  FWaterfallChart.Data.AddColumn('quarter');
  FWaterfallChart.Data.AddColumn('revenue');
  for Z := 0 to QuarterCount - 1 do
    for X := 1 to MonthCount do
    begin
      Value := 40 + X * 2.9 + Z * 5.6 + 8 * Sin(X * 0.48 + Z * 0.82) +
        3 * Cos(X * 0.21 + Z * 1.5);
      FWaterfallChart.Data.AddRow;
      FWaterfallChart.Data.SetNumber('month', FWaterfallChart.Data.RowCount - 1, X);
      FWaterfallChart.Data.SetNumber('quarter', FWaterfallChart.Data.RowCount - 1, Z);
      FWaterfallChart.Data.SetNumber('revenue', FWaterfallChart.Data.RowCount - 1, Value);
    end;

  FWaterfallChart.AddSeries('waterfall3d', 'month', 'revenue',
    'name=Revenue;color=#63B3ED;zcolumn=quarter;depthx=54;depthy=64;' +
    'showframe=true;showlabels=true;fillalpha=0.52;zlabels=Q1|Q2|Q3|Q4');
end;

procedure TEffects3DMorePage.BuildDonutChart;
const
  Labels: array[0..4] of SystemString = ('COMPUTE', 'STORAGE', 'NETWORK', 'DATA', 'SECURITY');
  Values: array[0..4] of Double = (36, 24, 18, 13, 9);
var
  I: Integer;
begin
  FDonutChart := CreateChart('', '', '');
  PrepareCardChart(FDonutChart);
  FDonutChart.XAxis.ShowLabels := False;
  FDonutChart.YAxis.ShowLabels := False;
  FDonutChart.XAxis.ShowGrid := False;
  FDonutChart.YAxis.ShowGrid := False;

  FDonutChart.Data.AddColumn('label', cckText);
  FDonutChart.Data.AddColumn('value');
  for I := 0 to High(Labels) do
  begin
    FDonutChart.Data.AddRow;
    FDonutChart.Data.SetText('label', FDonutChart.Data.RowCount - 1, Labels[I]);
    FDonutChart.Data.SetNumber('value', FDonutChart.Data.RowCount - 1, Values[I]);
  end;

  FDonutChart.AddSeries('donut3d', 'label', 'value',
    'name=Spend;depth=20;inner=0.46;startangle=-90;sweep=360;' +
    'centertext=SPEND;showlabels=true;labelsize=7.6;fillalpha=0.94');
end;

procedure TEffects3DMorePage.BuildFunnelChart;
const
  Stages: array[0..4] of SystemString = ('VISIT', 'SIGNUP', 'TRIAL', 'USAGE', 'PAID');
  Values: array[0..4] of Double = (100, 66, 43, 27, 16);
var
  I: Integer;
begin
  FFunnelChart := CreateChart('', '', '');
  PrepareCardChart(FFunnelChart);
  FFunnelChart.XAxis.ShowLabels := False;
  FFunnelChart.YAxis.ShowLabels := False;
  FFunnelChart.XAxis.ShowGrid := False;
  FFunnelChart.YAxis.ShowGrid := False;

  FFunnelChart.Data.AddColumn('stage', cckText);
  FFunnelChart.Data.AddColumn('users');
  for I := 0 to High(Stages) do
  begin
    FFunnelChart.Data.AddRow;
    FFunnelChart.Data.SetText('stage', FFunnelChart.Data.RowCount - 1, Stages[I]);
    FFunnelChart.Data.SetNumber('users', FFunnelChart.Data.RowCount - 1, Values[I]);
  end;

  FFunnelChart.AddSeries('funnel3d', 'stage', 'users',
    'name=Conversion;gap=4;tilt=0.26;showlabels=true;showvalues=true;' +
    'labelsize=7.6');
end;

procedure TEffects3DMorePage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Load voxels',
    'voxel3d / 6 months x 4 quarters / extruded cubes',
    DemoGreen, ChartBody);
  RenderChart(FVoxelChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Revenue curtains',
    'waterfall3d / 12 months x 4 planes / filled value curtains',
    DemoAmber, ChartBody);
  RenderChart(FWaterfallChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Extruded donut',
    'donut3d / five shares / back face + thickness wall',
    DemoViolet, ChartBody);
  RenderChart(FDonutChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Conversion funnel 3D',
    'funnel3d / five stages / trapezoid stages with side walls',
    DemoAccent, ChartBody);
  RenderChart(FFunnelChart, AEngine, ChartBody);
end;

end.
