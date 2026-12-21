unit _285_Chart_DashboardPage;

{ Demo 285: a compact gallery of the flat chart vocabulary.
  Ported from S:\Chart_Demo\_285_Chart_Dashboard\ChartDemo.Page.Dashboard.pas.

  Eleven small multiples cover the flat registered types. Every chart is a
  real TChart with its own TChartDataTable; nothing is drawn as a static icon.
  The twelfth cell is a short README plate instead of an empty hole. Compact
  cards suppress the detail line so each mini chart gets maximum plot height.

  Port notes: the twelfth cell names the renderer the reader is looking at.
  The Delphi text said "Hardware: FMX canvas path"; on this port the hardware
  path is the OpenGL presenter, so the plate says so instead of describing a
  backend that does not exist here. That is the only text change on the page. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TDashboardPage = class(TDemoPage)
  private
    FMini: array [0 .. 10] of TChart;
    procedure PrepareMini(const C: TChart);
    function NewMini: TChart;
    procedure BuildLine;
    procedure BuildArea;
    procedure BuildBar;
    procedure BuildScatter;
    procedure BuildPie;
    procedure BuildHistogram;
    procedure BuildCandle;
    procedure BuildErrorBar;
    procedure BuildRoc;
    procedure BuildBox;
    procedure BuildHeatmap;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateDashboardPage: TDemoPage;

implementation

function CreateDashboardPage: TDemoPage;
begin
  Result := TDashboardPage.Create;
end;

constructor TDashboardPage.Create;
begin
  inherited Create;
  Id := 'dashboard';
  Title := 'Eleven Small Multiples';
  SubTitle := 'One facade, one data model, two render paths';
  Description := 'Small multiples prove the flat chart types can share a page.';
  ReadmeLine := 'Mini charts share the full-card pipeline; the footer THEME button cycles 30 palettes.';
  TypeList := 'FLAT TYPE SAMPLER   line / area / bar / scatter / pie / histogram / candle / errorbar / roc / box / heatmap';
  BuildLine;
  BuildArea;
  BuildBar;
  BuildScatter;
  BuildPie;
  BuildHistogram;
  BuildCandle;
  BuildErrorBar;
  BuildRoc;
  BuildBox;
  BuildHeatmap;
end;

procedure TDashboardPage.PrepareMini(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 4;
  C.Theme.TickFontSize := 7.2;
  C.Theme.LegendFontSize := 7.0;
  C.Theme.AxisTitleFontSize := 7.5;
  C.Legend.Position := clpNone;
  C.XAxis.TickCount := 4;
  C.YAxis.TickCount := 3;
end;

function TDashboardPage.NewMini: TChart;
begin
  Result := CreateChart('', '', '');
  PrepareMini(Result);
end;

procedure TDashboardPage.BuildLine;
const
  Values: array [0 .. 7] of Double = (12, 18, 15, 22, 26, 24, 31, 35);
var
  I: Integer;
begin
  FMini[0] := NewMini;
  FMini[0].Data.AddColumn('step');
  FMini[0].Data.AddColumn('value');
  for I := 0 to 7 do
  begin
    FMini[0].Data.AddRow;
    FMini[0].Data.SetText('step', I, 'S' + IntToStr(I + 1));
    FMini[0].Data.SetNumber('value', I, Values[I]);
  end;
  FMini[0].AddSeries('line', 'step', 'value',
    'name=Line;color=#5FB4FF;marker=circle;markersize=2.0;linewidth=1.1');
end;

procedure TDashboardPage.BuildArea;
const
  Values: array [0 .. 7] of Double = (8, 12, 11, 16, 19, 17, 22, 25);
var
  I: Integer;
begin
  FMini[1] := NewMini;
  FMini[1].Data.AddColumn('step');
  FMini[1].Data.AddColumn('value');
  for I := 0 to 7 do
  begin
    FMini[1].Data.AddRow;
    FMini[1].Data.SetText('step', I, 'S' + IntToStr(I + 1));
    FMini[1].Data.SetNumber('value', I, Values[I]);
  end;
  FMini[1].AddSeries('area', 'step', 'value',
    'name=Area;color=#56D7A0;fillalpha=0.46;outline=true');
end;

procedure TDashboardPage.BuildBar;
const
  Values: array [0 .. 4] of Double = (42, 35, 48, 44, 57);
var
  I: Integer;
begin
  FMini[2] := NewMini;
  FMini[2].Data.AddColumn('bucket');
  FMini[2].Data.AddColumn('value');
  for I := 0 to 4 do
  begin
    FMini[2].Data.AddRow;
    FMini[2].Data.SetText('bucket', I, 'Q' + IntToStr(I + 1));
    FMini[2].Data.SetNumber('value', I, Values[I]);
  end;
  FMini[2].AddSeries('bar', 'bucket', 'value',
    'name=Bar;color=#FFB04C;barwidth=0.66;barborder=true');
end;

procedure TDashboardPage.BuildScatter;
const
  Xs: array [0 .. 7] of Double = (2, 4, 6, 8, 10, 12, 14, 16);
  Ys: array [0 .. 7] of Double = (12, 18, 16, 25, 24, 33, 31, 40);
var
  I: Integer;
begin
  FMini[3] := NewMini;
  FMini[3].Data.AddColumn('x');
  FMini[3].Data.AddColumn('y');
  for I := 0 to 7 do
  begin
    FMini[3].Data.AddRow;
    FMini[3].Data.SetNumber('x', I, Xs[I]);
    FMini[3].Data.SetNumber('y', I, Ys[I]);
  end;
  FMini[3].AddSeries('scatter', 'x', 'y',
    'name=Scatter;color=#FF7080;marker=diamond;markersize=3.0;outline=true');
end;

procedure TDashboardPage.BuildPie;
const
  Names: array [0 .. 4] of SystemString = ('A', 'B', 'C', 'D', 'E');
  Values: array [0 .. 4] of Double = (34, 26, 18, 14, 8);
var
  I: Integer;
begin
  FMini[4] := NewMini;
  FMini[4].Data.AddColumn('part');
  FMini[4].Data.AddColumn('value');
  for I := 0 to 4 do
  begin
    FMini[4].Data.AddRow;
    FMini[4].Data.SetText('part', I, Names[I]);
    FMini[4].Data.SetNumber('value', I, Values[I]);
  end;
  { minalabelangle stays at 18, so every one of the five slices carries its
    share. At the 1024x700 floor this tile is about 245x145: the ring is 52
    pixels in radius with a 28 pixel band, and three of the captions sit inside it
    at a reduced font while the two that cannot (26.0 at three o'clock, 8.0 at
    nine o'clock) are placed outside with a leader line. That works because the
    library shrinks a caption to fit its band and only leaves the ring when even
    the smallest size will not fit - see Z.DrawEngine.Chart.Pie.pas. }
  FMini[4].AddSeries('pie', 'part', 'value',
    'name=Pie;donut=0.45;showlabels=false;showpercent=true;minalabelangle=18;startangle=-90');
end;

procedure TDashboardPage.BuildHistogram;
const
  Values: array [0 .. 19] of Double =
    (3, 4, 4, 5, 6, 6, 7, 7, 8, 9, 10, 11, 12, 13, 14, 16, 18, 20, 23, 27);
var
  I: Integer;
begin
  FMini[5] := NewMini;
  FMini[5].Data.AddColumn('sample');
  FMini[5].Data.AddColumn('value');
  for I := 0 to 19 do
  begin
    FMini[5].Data.AddRow;
    FMini[5].Data.SetNumber('sample', I, I);
    FMini[5].Data.SetNumber('value', I, Values[I]);
  end;
  FMini[5].AddSeries('histogram', 'sample', 'value',
    'name=Histogram;bins=auto;barwidth=0.92;barborder=true');
end;

procedure TDashboardPage.BuildCandle;
const
  CloseValues: array [0 .. 9] of Double =
    (20, 22, 21, 24, 26, 25, 28, 30, 29, 32);
var
  I: Integer;
  OpenV, HighV, LowV: Double;
begin
  FMini[6] := NewMini;
  FMini[6].Data.AddColumn('session');
  FMini[6].Data.AddColumn('open');
  FMini[6].Data.AddColumn('high');
  FMini[6].Data.AddColumn('low');
  FMini[6].Data.AddColumn('close');
  for I := 0 to 9 do
  begin
    if (I mod 2) = 0 then
      OpenV := CloseValues[I] + 1.0
    else
      OpenV := CloseValues[I] - 0.8;
    HighV := Max(OpenV, CloseValues[I]) + 1.2;
    LowV := Min(OpenV, CloseValues[I]) - 1.0;
    FMini[6].Data.AddRow;
    FMini[6].Data.SetText('session', I, 'D' + IntToStr(I + 1));
    FMini[6].Data.SetNumber('open', I, OpenV);
    FMini[6].Data.SetNumber('high', I, HighV);
    FMini[6].Data.SetNumber('low', I, LowV);
    FMini[6].Data.SetNumber('close', I, CloseValues[I]);
  end;
  FMini[6].AddSeries('candle', 'session', 'close',
    'name=Candle;open=open;high=high;low=low;upcolor=#56D7A0;downcolor=#FF7080;bodywidth=0.58;wickwidth=0.9');
end;

procedure TDashboardPage.BuildErrorBar;
const
  Ys: array [0 .. 5] of Double = (18, 24, 27, 33, 36, 42);
  Errs: array [0 .. 5] of Double = (2, 2.5, 2.2, 3, 2.8, 3.4);
var
  I: Integer;
begin
  FMini[7] := NewMini;
  FMini[7].Data.AddColumn('trial');
  FMini[7].Data.AddColumn('value');
  FMini[7].Data.AddColumn('yerr');
  for I := 0 to 5 do
  begin
    FMini[7].Data.AddRow;
    FMini[7].Data.SetNumber('trial', I, I);
    FMini[7].Data.SetNumber('value', I, Ys[I]);
    FMini[7].Data.SetNumber('yerr', I, Errs[I]);
  end;
  FMini[7].AddSeries('errorbar', 'trial', 'value',
    'name=Error;yerr=yerr;capsize=3;showline=true;marker=circle;markersize=2.4;linewidth=1.0');
end;

procedure TDashboardPage.BuildRoc;
const
  Fpr: array [0 .. 6] of Double = (0, 0.08, 0.18, 0.34, 0.55, 0.8, 1.0);
  Tpr: array [0 .. 6] of Double = (0, 0.38, 0.62, 0.78, 0.87, 0.94, 1.0);
var
  I: Integer;
begin
  FMini[8] := NewMini;
  FMini[8].Data.AddColumn('fpr');
  FMini[8].Data.AddColumn('tpr');
  for I := 0 to 6 do
  begin
    FMini[8].Data.AddRow;
    FMini[8].Data.SetNumber('fpr', I, Fpr[I]);
    FMini[8].Data.SetNumber('tpr', I, Tpr[I]);
  end;
  { The dashboard legend is off; the AUC annotation would be the only text
    inside the tiny plot, so it is disabled here. Demo 03 shows the AUC. }
  FMini[8].AddSeries('roc', 'fpr', 'tpr',
    'name=ROC;color=#5FB4FF;diagonal=true;showauc=false;fill=1;fillalpha=0.20;marker=none;linewidth=1.1');
end;

procedure TDashboardPage.BuildBox;
const
  Groups: array [0 .. 2] of SystemString = ('A', 'B', 'C');
  Values: array [0 .. 2, 0 .. 4] of Double =
    ((8, 10, 12, 14, 22),
     (5, 7, 9, 11, 13),
     (12, 14, 15, 17, 26));
var
  G, I: Integer;
begin
  FMini[9] := NewMini;
  FMini[9].Data.AddColumn('group');
  FMini[9].Data.AddColumn('value');
  for G := 0 to 2 do
    for I := 0 to 4 do
    begin
      FMini[9].Data.AddRow;
      FMini[9].Data.SetText('group', G * 5 + I, Groups[G]);
      FMini[9].Data.SetNumber('value', G * 5 + I, Values[G, I]);
    end;
  FMini[9].AddSeries('box', 'group', 'value',
    'name=Box;boxwidth=0.48;capwidth=0.36;whisker=1.5;showoutliers=true;showmean=true;fillalpha=0.24');
end;

procedure TDashboardPage.BuildHeatmap;
const
  Predicted: array [0 .. 8] of SystemString = ('A', 'B', 'C', 'A', 'B', 'C', 'A', 'B', 'C');
  Actual: array [0 .. 8] of SystemString = ('A', 'A', 'A', 'B', 'B', 'B', 'C', 'C', 'C');
  Values: array [0 .. 8] of Double = (9, 2, 1, 2, 8, 3, 1, 3, 10);
var
  I: Integer;
begin
  FMini[10] := NewMini;
  FMini[10].Data.AddColumn('predicted');
  FMini[10].Data.AddColumn('actual');
  FMini[10].Data.AddColumn('value');
  for I := 0 to 8 do
  begin
    FMini[10].Data.AddRow;
    FMini[10].Data.SetText('predicted', I, Predicted[I]);
    FMini[10].Data.SetText('actual', I, Actual[I]);
    FMini[10].Data.SetNumber('value', I, Values[I]);
  end;
  FMini[10].AddSeries('heatmap', 'predicted', 'value',
    'ycolumn=actual;name=Heatmap;showvalues=true;cellborder=true;fontsize=8;valueformat=0;' +
    'lowcolor=#1D2B3D;midcolor=#2D5D7A;highcolor=#5FB4FF');
end;

procedure TDashboardPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
const
  Captions: array [0 .. 10] of SystemString =
    ('line', 'area', 'bar', 'scatter', 'pie', 'histogram',
     'candle', 'errorbar', 'roc', 'box', 'heatmap');
var
  Body, Cell, ChartBody: TRectV2;
  I, Col, Row: Integer;
  Accent: TDEColor;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  for I := 0 to 10 do
  begin
    Col := I mod 4;
    Row := I div 4;
    case I mod 5 of
      0: Accent := DemoAccent;
      1: Accent := DemoGreen;
      2: Accent := DemoAmber;
      3: Accent := DemoPink;
    else
      Accent := DemoViolet;
    end;
    Cell := DemoGridCell(Body, Col, Row, 4, 3, 10, 10);
    DemoCard(AEngine, Cell, Format('%.2d', [I + 1]), Captions[I], '', Accent,
      ChartBody, True);
    RenderChart(FMini[I], AEngine, ChartBody);
  end;

  Cell := DemoGridCell(Body, 3, 2, 4, 3, 10, 10);
  DemoCard(AEngine, Cell, '12', 'two paths', '', DemoViolet, ChartBody, True);
  DemoText(AEngine, ChartBody[0, 0] + 10, ChartBody[0, 1] + 10,
    ChartRectWidth(ChartBody) - 20, 18, 'ONE TDemoPage', 10.5, DemoInk);
  DemoText(AEngine, ChartBody[0, 0] + 10, ChartBody[0, 1] + 30,
    ChartRectWidth(ChartBody) - 20, 16, 'Raster: TDrawEngine_Raster', 8.2, DemoMuted);
  DemoText(AEngine, ChartBody[0, 0] + 10, ChartBody[0, 1] + 46,
    ChartRectWidth(ChartBody) - 20, 16, 'Hardware: OpenGL presenter', 8.2, DemoMuted);
  DemoText(AEngine, ChartBody[0, 0] + 10, ChartBody[0, 1] + 62,
    ChartRectWidth(ChartBody) - 20, 16, 'Footer buttons switch mode', 8.2, DemoAccent);
end;

end.
