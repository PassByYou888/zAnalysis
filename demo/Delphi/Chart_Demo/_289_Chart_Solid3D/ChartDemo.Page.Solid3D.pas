unit ChartDemo.Page.Solid3D;

{ Demo 289: a gallery of axonometric solid chart types.

  Four cards exercise the four registered decorators:
    * regional volume: grouped bar3d solids with a shared category axis
    * share of wallet: pie3d with an elliptical top, wall and donut hole
    * adoption curve: area3d ribbons with a target reference
    * latency cloud: scatter3d spheres with contact shadows

  The series are genuine registered types, not per-page drawing code, so the
  same chart can be created from a parameter string by any caller. The theme
  switch remains global and every card follows the 30-entry registry. }

interface

uses
  System.SysUtils, System.Math,
  FMX.Types,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Common;

type
  TSolid3DPage = class(TDemoPage)
  private
    FBarChart: TChart;
    FPieChart: TChart;
    FAreaChart: TChart;
    FScatterChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildBarChart;
    procedure BuildPieChart;
    procedure BuildAreaChart;
    procedure BuildScatterChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateSolid3DPage: TDemoPage;

implementation

function CreateSolid3DPage: TDemoPage;
begin
  Result := TSolid3DPage.Create;
end;

constructor TSolid3DPage.Create;
begin
  inherited Create;
  Id := 'solid3d';
  Title := 'Solid 3D Chart Gallery';
  SubTitle := 'Axonometric solids without a 3D camera: top faces, walls and shadows';
  Description := 'Four registered 3D series rendered through the same chart facade.';
  ReadmeLine := 'T cycles 30 themes; depth, wall shading and palette all follow the registry.';
  TypeList := 'TYPES ON THIS PAGE   bar3d / pie3d / area3d / scatter3d';
  BuildBarChart;
  BuildPieChart;
  BuildAreaChart;
  BuildScatterChart;
end;

procedure TSolid3DPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.2;
  C.Theme.AxisTitleFontSize := 9.5;
end;

procedure TSolid3DPage.BuildBarChart;
const
  Regions: array[0..5] of SystemString =
    ('North', 'South', 'East', 'West', 'Central', 'Overseas');
  Direct: array[0..5] of Double = (72, 58, 66, 49, 61, 44);
  Partner: array[0..5] of Double = (38, 46, 31, 42, 35, 52);
var
  I: Integer;
begin
  FBarChart := CreateChart('', '', '');
  PrepareCardChart(FBarChart);
  FBarChart.YAxis.Title := 'Units k';
  FBarChart.YAxis.TickCount := 4;
  FBarChart.Legend.Position := clpTop;

  FBarChart.Data.AddColumn('region');
  FBarChart.Data.AddColumn('direct');
  FBarChart.Data.AddColumn('partner');
  for I := 0 to 5 do
  begin
    FBarChart.Data.AddRow;
    FBarChart.Data.SetText('region', I, Regions[I]);
    FBarChart.Data.SetNumber('direct', I, Direct[I]);
    FBarChart.Data.SetNumber('partner', I, Partner[I]);
  end;

  { Two bar3d series share one categorical axis; the facade assigns distinct
    slots so the extruded bodies do not overlap. }
  FBarChart.AddSeries('bar3d', 'region', 'direct',
    'name=Direct;color=#5FB4FF;barwidth=0.54;barborder=true;depth=14');
  FBarChart.AddSeries('bar3d', 'region', 'partner',
    'name=Partner;color=#FFB04C;barwidth=0.54;barborder=true;depth=14');
end;

procedure TSolid3DPage.BuildPieChart;
const
  Names: array[0..5] of SystemString =
    ('Core', 'Edge', 'Cloud', 'Mobile', 'Lab', 'Other');
  Values: array[0..5] of Double = (34, 22, 18, 12, 8, 6);
var
  I: Integer;
begin
  FPieChart := CreateChart('', '', '');
  PrepareCardChart(FPieChart);
  FPieChart.Legend.Position := clpOutsideRight;

  FPieChart.Data.AddColumn('segment');
  FPieChart.Data.AddColumn('share');
  for I := 0 to 5 do
  begin
    FPieChart.Data.AddRow;
    FPieChart.Data.SetText('segment', I, Names[I]);
    FPieChart.Data.SetNumber('share', I, Values[I]);
  end;

  { The slice palette comes from the active theme, so pie3d introduces no
    colours of its own. Depth is the wall height in chart pixels; the outside
    legend carries values because six 3D labels would collide in the ring. }
  FPieChart.AddSeries('pie3d', 'segment', 'share',
    'name=Segments;donut=0.42;startangle=-90;showlabels=false;showpercent=false;' +
    'depth=18;tilt=0.55;fontsize=8.8');
end;

procedure TSolid3DPage.BuildAreaChart;
const
  MonthCount = 14;
var
  I: Integer;
  Plan, Actual: Double;
begin
  FAreaChart := CreateChart('', '', '');
  PrepareCardChart(FAreaChart);
  FAreaChart.XAxis.Title := 'Month';
  FAreaChart.YAxis.Title := 'Active k';
  FAreaChart.XAxis.TickCount := 7;
  FAreaChart.YAxis.TickCount := 4;
  FAreaChart.Legend.Position := clpTop;

  FAreaChart.Data.AddColumn('month');
  FAreaChart.Data.AddColumn('plan');
  FAreaChart.Data.AddColumn('actual');
  for I := 0 to MonthCount - 1 do
  begin
    Plan := 48 + I * 3.4;
    Actual := Plan - 4 + 5.5 * Sin(I * 0.55) + 2.2 * Cos(I * 0.21);
    FAreaChart.Data.AddRow;
    FAreaChart.Data.SetText('month', I, Format('M%.2d', [I + 1]));
    FAreaChart.Data.SetNumber('plan', I, Plan);
    FAreaChart.Data.SetNumber('actual', I, Actual);
  end;

  { Plan sits behind with a shallower extrusion; the actual ribbon is drawn
    second with more depth, so both top surfaces remain readable. }
  { Both ribbons share an explicit base of 40 so they read as two bands instead
    of two nearly identical blocks that start at zero. With base=40 the Y range
    no longer has to include zero, so the 40..95 window fills the card and the
    gap between plan and actual becomes visible. }
  FAreaChart.YAxis.SetRange(40, 95);
  FAreaChart.AddSeries('area3d', 'month', 'plan',
    'name=Plan;color=#FFB04C;fillalpha=0.20;outline=true;linewidth=1.0;depth=8;base=40');
  FAreaChart.AddSeries('area3d', 'month', 'actual',
    'name=Actual;color=#56D7A0;fillalpha=0.34;outline=true;linewidth=1.2;depth=11;base=40');
  FAreaChart.AddReferenceLine(86, cadHorizontal, 'TARGET %v').Style := cssDash;
end;

procedure TSolid3DPage.BuildScatterChart;
const
  PointCount = 36;
var
  I: Integer;
  Load, Latency: Double;
begin
  FScatterChart := CreateChart('', '', '');
  PrepareCardChart(FScatterChart);
  FScatterChart.XAxis.Title := 'Load %';
  FScatterChart.YAxis.Title := 'Latency ms';
  FScatterChart.XAxis.TickCount := 5;
  FScatterChart.YAxis.TickCount := 4;
  FScatterChart.Legend.Position := clpTop;

  FScatterChart.Data.AddColumn('load');
  FScatterChart.Data.AddColumn('latency');
  for I := 0 to PointCount - 1 do
  begin
    Load := 8 + I * 2.45 + 4.0 * Sin(I * 0.9);
    Latency := 42 + Load * 1.9 + 12 * Sin(I * 1.7) + 6 * Cos(I * 0.43);
    if (I mod 11 = 5) then
      Latency := Latency + 46;
    FScatterChart.Data.AddRow;
    FScatterChart.Data.SetNumber('load', I, Load);
    FScatterChart.Data.SetNumber('latency', I, Latency);
  end;

  { The sphere radius is MarkerSize; depth only moves the contact shadow, so
    the value position stays exactly on the axis mapping. }
  FScatterChart.AddSeries('scatter3d', 'load', 'latency',
    'name=Samples;color=#A78BFA;markersize=8.2;depth=9');
end;

procedure TSolid3DPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Regional volume',
    'bar3d / grouped solids / depth 14 / shared category axis',
    DemoAccent, ChartBody);
  RenderChart(FBarChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Share of wallet',
    'pie3d / elliptical top / 18 px wall / donut hole',
    DemoAmber, ChartBody);
  RenderChart(FPieChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Adoption curve',
    'area3d / displaced top ribbon / two plans / target reference',
    DemoGreen, ChartBody);
  RenderChart(FAreaChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Latency cloud',
    'scatter3d / sphere highlight / contact shadow / 36 samples',
    DemoViolet, ChartBody);
  RenderChart(FScatterChart, AEngine, ChartBody);
end;

end.
