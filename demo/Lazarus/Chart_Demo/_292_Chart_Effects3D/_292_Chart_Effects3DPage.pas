unit _292_Chart_Effects3DPage;

{ Demo 292: a second family of true depth charts.

  Ported from S:\Chart_Demo\_292_Chart_Effects3D\ChartDemo.Page.Effects3D.pas.

  Four cards:
    * wireframe terrain: mesh3d, month x region, no opaque fill
    * contour terraces: contour3d, quantized height bands with side walls
    * density ridges: ridge3d, five time slices piled on five Z planes
    * extruded gauge: gauge3d, annular segments with a visible back face

  All four share the oblique projection of demo 290, so depthx/depthy mean the
  same thing on every card and the numbers are comparable across demos. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TEffects3DPage = class(TDemoPage)
  private
    FMeshChart: TChart;
    FContourChart: TChart;
    FRidgeChart: TChart;
    FGaugeChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildMeshChart;
    procedure BuildContourChart;
    procedure BuildRidgeChart;
    procedure BuildGaugeChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateEffects3DPage: TDemoPage;

implementation

function CreateEffects3DPage: TDemoPage;
begin
  Result := TEffects3DPage.Create;
end;

constructor TEffects3DPage.Create;
begin
  inherited Create;
  Id := 'effects3d';
  Title := '3D Effect Gallery';
  SubTitle := 'Wireframes, contour terraces, density ridges and an extruded gauge';
  Description := 'Four additional depth series built on the shared oblique Z projection.';
  ReadmeLine := 'T cycles 30 themes; every card is a registered 3D series type.';
  TypeList := 'TYPES ON THIS PAGE   mesh3d / contour3d / ridge3d / gauge3d';
  BuildMeshChart;
  BuildContourChart;
  BuildRidgeChart;
  BuildGaugeChart;
end;

procedure TEffects3DPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 10;
  C.Theme.TickFontSize := 9.2;
  C.Theme.LegendFontSize := 8.4;
  C.Theme.AxisTitleFontSize := 9.8;
  { The floor frame and the stems already draw the depth grid; the flat axis
    grid would cross the solids and hide the back rows. }
  C.XAxis.ShowGrid := False;
  C.YAxis.ShowGrid := False;
  C.YAxis.ShowZeroLine := False;
end;

procedure TEffects3DPage.BuildMeshChart;
const
  MonthCount = 12;
  RegionCount = 4;
var
  X, Z: Integer;
  Demand: Double;
begin
  FMeshChart := CreateChart('', '', '');
  PrepareCardChart(FMeshChart);
  FMeshChart.XAxis.Title := 'Month';
  FMeshChart.YAxis.Title := 'Demand k';
  FMeshChart.XAxis.TickCount := 5;
  FMeshChart.XAxis.TickInteger := True;
  FMeshChart.XAxis.TickFormat := '0';
  FMeshChart.YAxis.TickCount := 4;
  FMeshChart.Legend.Position := clpNone;

  FMeshChart.Data.AddColumn('month');
  FMeshChart.Data.AddColumn('region');
  FMeshChart.Data.AddColumn('demand');
  for Z := 0 to RegionCount - 1 do
    for X := 1 to MonthCount do
    begin
      Demand := 44 + X * 2.4 + 9 * Sin(X * 0.50 + Z * 0.95) +
        5 * Cos(Z * 0.72) + 2.6 * Cos(X * 0.17);
      FMeshChart.Data.AddRow;
      FMeshChart.Data.SetNumber('month', FMeshChart.Data.RowCount - 1, X);
      FMeshChart.Data.SetNumber('region', FMeshChart.Data.RowCount - 1, Z);
      FMeshChart.Data.SetNumber('demand', FMeshChart.Data.RowCount - 1, Demand);
    end;

  { A wire-only terrain: both contour and rib families are visible, and the
    sparse stems pin each node to the floor. The depth offset stays shallow
    (26 x 20 px per region); a deeper fan lets the rib lattice dominate the
    data and pushes the far row toward the top right corner. }
  FMeshChart.AddSeries('mesh3d', 'month', 'demand',
    'name=Wire;color=#56D7A0;zcolumn=region;depthx=26;depthy=20;' +
    'showframe=true;showlabels=true;showstems=true;linealpha=0.90;' +
    'stemalpha=0.40;linewidth=1.15;zlabels=N|S|E|W;legend=false');
end;

procedure TEffects3DPage.BuildContourChart;
const
  MonthCount = 12;
  QuarterCount = 4;
var
  X, Z: Integer;
  Demand: Double;
begin
  FContourChart := CreateChart('', '', '');
  PrepareCardChart(FContourChart);
  FContourChart.XAxis.Title := 'Month';
  FContourChart.YAxis.Title := 'Demand k';
  FContourChart.XAxis.TickCount := 5;
  FContourChart.XAxis.TickInteger := True;
  FContourChart.XAxis.TickFormat := '0';
  FContourChart.YAxis.TickCount := 4;
  FContourChart.Legend.Position := clpNone;

  FContourChart.Data.AddColumn('month');
  FContourChart.Data.AddColumn('quarter');
  FContourChart.Data.AddColumn('demand');
  for Z := 0 to QuarterCount - 1 do
    for X := 1 to MonthCount do
    begin
      Demand := 41 + X * 2.7 + Z * 4.2 + 8 * Sin(X * 0.45 + Z * 0.75) +
        3.5 * Cos(X * 0.22) + 2 * Sin(Z * 1.7);
      FContourChart.Data.AddRow;
      FContourChart.Data.SetNumber('month', FContourChart.Data.RowCount - 1, X);
      FContourChart.Data.SetNumber('quarter', FContourChart.Data.RowCount - 1, Z);
      FContourChart.Data.SetNumber('demand', FContourChart.Data.RowCount - 1, Demand);
    end;

  { Six quantized height bands plus rear and side curtains turn the matrix into
    a solid topographic block rather than a floating sheet. }
  FContourChart.AddSeries('contour3d', 'month', 'demand',
    'name=Terrain;color=#FFB04C;zcolumn=quarter;depthx=64;depthy=72;' +
    'showframe=true;showlabels=true;showcurtains=true;levels=6;' +
    'fillalpha=0.92;zlabels=Q1|Q2|Q3|Q4;legend=false');
end;

procedure TEffects3DPage.BuildRidgeChart;
const
  BinCount = 31;
  SlotCount = 5;
var
  Slot, B: Integer;
  Center, Spread, Density: Double;
begin
  FRidgeChart := CreateChart('', '', '');
  PrepareCardChart(FRidgeChart);
  FRidgeChart.XAxis.Title := 'Latency bin';
  FRidgeChart.YAxis.Title := 'Density';
  FRidgeChart.XAxis.TickCount := 6;
  FRidgeChart.XAxis.TickInteger := True;
  FRidgeChart.XAxis.TickFormat := '0';
  FRidgeChart.YAxis.TickCount := 4;
  FRidgeChart.Legend.Position := clpNone;

  FRidgeChart.Data.AddColumn('bin');
  FRidgeChart.Data.AddColumn('slot');
  FRidgeChart.Data.AddColumn('density');
  for Slot := 0 to SlotCount - 1 do
  begin
    Center := 5 + Slot * 5.0;
    Spread := 2.3 + Slot * 0.95;
    for B := 1 to BinCount do
    begin
      { Two gaussians per slice: one main mode plus a smaller shoulder seven
        bins to the right, which is what makes the ridges look like measured
        latency and not like five copies of one curve. }
      Density := Exp(-0.5 * Sqr((B - Center) / Spread));
      Density := Density + 0.14 * Exp(-0.5 * Sqr((B - Center - 7) / (Spread * 0.7)));
      FRidgeChart.Data.AddRow;
      FRidgeChart.Data.SetNumber('bin', FRidgeChart.Data.RowCount - 1, B);
      FRidgeChart.Data.SetNumber('slot', FRidgeChart.Data.RowCount - 1, Slot);
      FRidgeChart.Data.SetNumber('density', FRidgeChart.Data.RowCount - 1, Density);
    end;
  end;

  { Five filled density curves, back to front, each on its own Z plane. The
    floor line under every ridge keeps the depth separable. }
  FRidgeChart.AddSeries('ridge3d', 'bin', 'density',
    'name=Latency;color=#A78BFA;zcolumn=slot;zmin=0;zmax=4;depthx=78;depthy=88;' +
    'showframe=true;showlabels=true;smooth=true;fillalpha=0.48;' +
    'linewidth=1.8;zlabels=AM|MID|DAY|EVE|NIGHT;legend=false');
end;

procedure TEffects3DPage.BuildGaugeChart;
const
  Labels: array [0 .. 3] of SystemString = ('COMPUTE', 'STORAGE', 'NETWORK', 'OTHER');
  Values: array [0 .. 3] of Double = (34, 28, 22, 16);
var
  I: Integer;
begin
  FGaugeChart := CreateChart('', '', '');
  PrepareCardChart(FGaugeChart);
  FGaugeChart.Legend.Position := clpNone;
  { A gauge has no axes at all: both label runs and both grids are switched off
    so the dials get the whole cell. }
  FGaugeChart.XAxis.ShowLabels := False;
  FGaugeChart.YAxis.ShowLabels := False;
  FGaugeChart.XAxis.ShowGrid := False;
  FGaugeChart.YAxis.ShowGrid := False;

  FGaugeChart.Data.AddColumn('label');
  FGaugeChart.Data.AddColumn('value');
  for I := 0 to 3 do
  begin
    FGaugeChart.Data.AddRow;
    FGaugeChart.Data.SetText('label', FGaugeChart.Data.RowCount - 1, Labels[I]);
    FGaugeChart.Data.SetNumber('value', FGaugeChart.Data.RowCount - 1, Values[I]);
  end;

  { Angles follow the renderer convention: 0 points straight up and grows
    clockwise, so a 240 degree dial runs from -120 (lower left) over the top to
    +120 (lower right). No centertext: the hub then prints each row's own value
    instead of one hard coded caption shared by all four dials. }
  FGaugeChart.AddSeries('gauge3d', 'label', 'value',
    'name=Capacity;depth=15;inner=0.58;startangle=-120;sweep=240;' +
    'showlabels=true;labelsize=8.4');
end;

procedure TEffects3DPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Demand wireframe',
    'mesh3d / month x region / contour + rib lattice / sparse floor stems',
    DemoGreen, ChartBody);
  RenderChart(FMeshChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Contour terraces',
    'contour3d / six quantized bands / rear and side curtains',
    DemoAmber, ChartBody);
  RenderChart(FContourChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Density ridges',
    'ridge3d / five time slices / filled curves on five Z planes',
    DemoViolet, ChartBody);
  RenderChart(FRidgeChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Capacity gauge',
    'gauge3d / annular sectors / extruded back face / center callout',
    DemoAccent, ChartBody);
  RenderChart(FGaugeChart, AEngine, ChartBody);
end;

end.
