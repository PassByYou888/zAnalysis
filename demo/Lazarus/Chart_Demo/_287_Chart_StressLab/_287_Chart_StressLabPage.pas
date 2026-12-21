unit _287_Chart_StressLabPage;

{ Demo 287: dense data without hiding the cost.
  Ported from S:\Chart_Demo\_287_Chart_StressLab\ChartDemo.Page.StressLab.pas.

  Four deliberately large datasets exercise the same TChart facade:
    * 2000-sample numeric line
    * 1200-point two-cluster scatter with missing values
    * 240-session OHLC candle series
    * 20 x 12 heatmap (240 cells) with dual category axes

  The footer reports the actual render time. The page is a stress test, not a
  benchmark: a regression should be visible as geometry mistakes or a failed
  snapshot, not as a hand-wavy claim.

  Port notes: the LCG keeps Cardinal arithmetic; FPC wraps on overflow exactly
  like Delphi because range checks stay off in the release build, so both ports
  produce the same 2000/1200/240/240 samples. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TStressLabPage = class(TDemoPage)
  private
    FDenseLine: TChart;
    FScatter: TChart;
    FCandle: TChart;
    FHeatmap: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildDenseLine;
    procedure BuildScatter;
    procedure BuildCandle;
    procedure BuildHeatmap;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateStressLabPage: TDemoPage;

implementation

function NextLCG(var ASeed: Cardinal): Double;
begin
  { Numerical Recipes LCG. A private seed makes the stress page deterministic
    across runs and avoids touching a global RandSeed used by other demos. }
  ASeed := ASeed * 1664525 + 1013904223;
  Result := ASeed / 4294967296.0;
end;

function CreateStressLabPage: TDemoPage;
begin
  Result := TStressLabPage.Create;
end;

constructor TStressLabPage.Create;
begin
  inherited Create;
  Id := 'stresslab';
  Title := 'Dense Data Stress Lab';
  SubTitle := 'Large series, missing points, OHLC and heatmap cells';
  Description := 'Performance and geometry under 2000/1200/240/240 samples.';
  ReadmeLine := 'Dense series stress the same facade; T cycles themes; watch RENDER_MS in the footer.';
  TypeList := 'TYPES ON THIS PAGE   line / scatter / candle / heatmap';
  BuildDenseLine;
  BuildScatter;
  BuildCandle;
  BuildHeatmap;
end;

procedure TStressLabPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 8.6;
  C.Theme.LegendFontSize := 8.0;
  C.Theme.AxisTitleFontSize := 9.0;
end;

procedure TStressLabPage.BuildDenseLine;
const
  SampleCount = 2000;
var
  I: Integer;
begin
  FDenseLine := CreateChart('', '', '');
  PrepareCardChart(FDenseLine);
  FDenseLine.XAxis.Title := 'Sample';
  FDenseLine.YAxis.Title := 'Signal';
  FDenseLine.XAxis.TickCount := 6;
  FDenseLine.YAxis.TickCount := 4;

  FDenseLine.Data.AddColumn('sample');
  FDenseLine.Data.AddColumn('signal');
  for I := 0 to SampleCount - 1 do
  begin
    FDenseLine.Data.AddRow;
    FDenseLine.Data.SetNumber('sample', I, I);
    { The 5 Hz term forces many local extrema while the slow term keeps the
      vertical range useful; no marker is drawn at this density. }
    FDenseLine.Data.SetNumber('signal', I,
      52 + 18 * Sin(I * 0.017) + 7 * Sin(I * 0.31) +
        4 * Cos(I * 0.73) + 2 * Sin(I * 1.21));
  end;
  FDenseLine.AddSeries('line', 'sample', 'signal',
    'name=2000 samples;color=#5FB4FF;marker=none;linewidth=1.0;smooth=false');
  FDenseLine.Legend.Position := clpInsideTopLeft;
end;

procedure TStressLabPage.BuildScatter;
const
  PointCount = 1200;
var
  I: Integer;
  Seed: Cardinal;
  LoadValue, Noise: Double;
begin
  FScatter := CreateChart('', '', '');
  PrepareCardChart(FScatter);
  FScatter.XAxis.Title := 'CPU load %';
  FScatter.YAxis.Title := 'Latency ms';
  FScatter.XAxis.TickCount := 5;
  FScatter.YAxis.TickCount := 4;

  FScatter.Data.AddColumn('load');
  FScatter.Data.AddColumn('cluster_a');
  FScatter.Data.AddColumn('cluster_b');
  Seed := 20261126;
  for I := 0 to PointCount - 1 do
  begin
    LoadValue := 8 + 82 * NextLCG(Seed);
    Noise := 3 * (NextLCG(Seed) - 0.5);
    FScatter.Data.AddRow;
    FScatter.Data.SetNumber('load', I, LoadValue);
    { Only one of the two columns is populated per row. The series renderer
      skips a missing value rather than drawing it at zero, which is also the
      behaviour the scatter card documents. }
    if Odd(I) then
      FScatter.Data.SetNumber('cluster_a', I, 22 + 0.36 * LoadValue + Noise)
    else
      FScatter.Data.SetNumber('cluster_b', I, 18 + 0.68 * LoadValue + Noise);
  end;

  FScatter.AddSeries('scatter', 'load', 'cluster_a',
    'name=Cluster A;color=#5FB4FF;marker=circle;markersize=2.2');
  FScatter.AddSeries('scatter', 'load', 'cluster_b',
    'name=Cluster B;color=#56D7A0;marker=circle;markersize=2.2');
  FScatter.Legend.Position := clpInsideTopLeft;
end;

procedure TStressLabPage.BuildCandle;
const
  SessionCount = 240;
var
  I: Integer;
  Seed: Cardinal;
  OpenPrice, ClosePrice, HighPrice, LowPrice: Double;
  Delta: Double;
begin
  FCandle := CreateChart('', '', '');
  PrepareCardChart(FCandle);
  FCandle.XAxis.Title := 'Session';
  FCandle.YAxis.Title := 'Price';
  FCandle.XAxis.TickCount := 6;
  FCandle.YAxis.TickCount := 4;

  FCandle.Data.AddColumn('session');
  FCandle.Data.AddColumn('open');
  FCandle.Data.AddColumn('high');
  FCandle.Data.AddColumn('low');
  FCandle.Data.AddColumn('close');
  Seed := 871223;
  OpenPrice := 100;
  for I := 0 to SessionCount - 1 do
  begin
    Delta := (NextLCG(Seed) - 0.48) * 2.4;
    ClosePrice := Max(12, OpenPrice + Delta);
    HighPrice := Max(OpenPrice, ClosePrice) + 0.4 + 1.6 * NextLCG(Seed);
    LowPrice := Min(OpenPrice, ClosePrice) - 0.4 - 1.6 * NextLCG(Seed);
    FCandle.Data.AddRow;
    FCandle.Data.SetNumber('session', I, I);
    FCandle.Data.SetNumber('open', I, OpenPrice);
    FCandle.Data.SetNumber('high', I, HighPrice);
    FCandle.Data.SetNumber('low', I, LowPrice);
    FCandle.Data.SetNumber('close', I, ClosePrice);
    OpenPrice := ClosePrice;
  end;

  FCandle.AddSeries('candle', 'session', 'close',
    'name=240 bars;open=open;high=high;low=low;upcolor=#56D7A0;downcolor=#FF7080;bodywidth=0.70;wickwidth=0.8');
  FCandle.Legend.Position := clpInsideTopLeft;
end;

procedure TStressLabPage.BuildHeatmap;
const
  ColCount = 20;
  RowCount = 12;
var
  Col, Row: Integer;
  Value: Double;
begin
  FHeatmap := CreateChart('', '', '');
  PrepareCardChart(FHeatmap);
  FHeatmap.XAxis.Title := 'Column';
  FHeatmap.YAxis.Title := 'Row';
  FHeatmap.XAxis.TickCount := 6;
  FHeatmap.YAxis.TickCount := 6;

  FHeatmap.Data.AddColumn('column');
  FHeatmap.Data.AddColumn('row');
  FHeatmap.Data.AddColumn('density');
  for Row := 0 to RowCount - 1 do
    for Col := 0 to ColCount - 1 do
    begin
      Value := 0.5 + 0.5 * Sin(Col * 0.38 + Row * 0.21) *
        Cos(Col * 0.13 - Row * 0.47);
      FHeatmap.Data.AddRow;
      FHeatmap.Data.SetText('column', FHeatmap.Data.RowCount - 1,
        Format('C%.2d', [Col + 1]));
      FHeatmap.Data.SetText('row', FHeatmap.Data.RowCount - 1,
        Format('R%.2d', [Row + 1]));
      FHeatmap.Data.SetNumber('density', FHeatmap.Data.RowCount - 1, Value);
    end;

  FHeatmap.AddSeries('heatmap', 'column', 'density',
    'name=240 cells;ycolumn=row;showvalues=false;cellborder=true;gap=1');
  FHeatmap.Legend.Position := clpOutsideRight;
end;

procedure TStressLabPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', '2000-sample line',
    'line / dense numeric x / no markers / six x ticks',
    DemoAccent, ChartBody);
  RenderChart(FDenseLine, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', '1200-point scatter',
    'scatter / two clusters / missing half of each pair',
    DemoGreen, ChartBody);
  RenderChart(FScatter, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', '240-session candles',
    'candle / open-high-low-close / numeric session axis',
    DemoPink, ChartBody);
  RenderChart(FCandle, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', '20 x 12 heatmap',
    'heatmap / 240 cells / dual category axes / cell border',
    DemoAmber, ChartBody);
  RenderChart(FHeatmap, AEngine, ChartBody);
end;

end.
