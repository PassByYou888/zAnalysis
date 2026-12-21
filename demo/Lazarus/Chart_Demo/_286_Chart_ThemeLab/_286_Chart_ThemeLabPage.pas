unit _286_Chart_ThemeLabPage;

{ Demo 286: the theme laboratory.
  Ported from S:\Chart_Demo\_286_Chart_ThemeLab\ChartDemo.Page.ThemeLab.pas.

  This page answers a question the ordinary chart cards cannot answer at a
  glance: does the whole visual system change coherently, or only the chart
  frame? It paints three live charts plus a surface/contrast audit. Every
  colour is read through ChartDemo.Base at paint time, so pressing T updates
  the page chrome, chart surfaces, series, pie slices and the audit together.

  The registered chart types are deliberately simple. The point of the page is
  the palette contract, not another shape.

  Port notes: the only mechanical change is that the nested Channel function of
  Luminance stays nested - FPC supports it - so the WCAG maths is untouched. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TThemeLabPage = class(TDemoPage)
  private
    FLineChart: TChart;
    FBarChart: TChart;
    FPieChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildLineChart;
    procedure BuildBarChart;
    procedure BuildPieChart;
    procedure RenderSurfaceAudit(const D: TDrawEngine; const R: TRectV2);
    function ContrastRatio(const A, B: TDEColor): Double;
    procedure ApplyRoleColors;
  public
    constructor Create; override;
    procedure RefreshTheme; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateThemeLabPage: TDemoPage;

implementation

function CreateThemeLabPage: TDemoPage;
begin
  Result := TThemeLabPage.Create;
end;

function Luminance(const C: TDEColor): Double;
var
  R, G, B: Double;

  function Channel(const V: Double): Double;
  begin
    if V <= 0.03928 then
      Result := V / 12.92
    else
      Result := Power((V + 0.055) / 1.055, 2.4);
  end;

begin
  R := Channel(C[0]);
  G := Channel(C[1]);
  B := Channel(C[2]);
  Result := 0.2126 * R + 0.7152 * G + 0.0722 * B;
end;

constructor TThemeLabPage.Create;
begin
  inherited Create;
  Id := 'themelab';
  Title := 'Theme Laboratory';
  SubTitle := 'Thirty palettes, one semantic chart language';
  Description := 'Live palette roles, surface audit and contrast readings.';
  ReadmeLine := 'The footer THEME button cycles 30 themes; charts and audit repaint together.';
  TypeList := 'TYPES ON THIS PAGE   line / bar / pie / surface audit';
  BuildLineChart;
  BuildBarChart;
  BuildPieChart;
  ApplyRoleColors;
end;

procedure TThemeLabPage.ApplyRoleColors;
var
  Colours: array [0 .. 5] of TDEColor;
  i: Integer;

  procedure Tint(const C: TChart);
  var
    k, n: Integer;
  begin
    if C = nil then
      Exit;
    n := C.SeriesCount;
    if n > 6 then
      n := 6;
    for k := 0 to n - 1 do
      C.Series[k].Color := Colours[k];
  end;

begin
  { The role order must match the order the series were added in: accent,
    amber, green, pink, violet, cyan. }
  Colours[0] := DemoAccent;
  Colours[1] := DemoAmber;
  Colours[2] := DemoGreen;
  Colours[3] := DemoPink;
  Colours[4] := DemoViolet;
  Colours[5] := DemoCyan;
  Tint(FLineChart);
  Tint(FBarChart);
end;

procedure TThemeLabPage.RefreshTheme;
begin
  inherited;
  { CreateChart calls RefreshTheme while the charts are still being built, so
    this override has to survive nil charts and a partially filled series list.
    ApplyRoleColors guards both. }
  ApplyRoleColors;
end;

procedure TThemeLabPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.0;
  C.Theme.LegendFontSize := 8.2;
  C.Theme.AxisTitleFontSize := 9.5;
end;

procedure TThemeLabPage.BuildLineChart;
const
  Roles: array [0 .. 5] of SystemString =
    ('Accent', 'Amber', 'Green', 'Pink', 'Violet', 'Cyan');
var
  I: Integer;
  Colors: array [0 .. 5] of TDEColor;
  Series_, Params: SystemString;
begin
  FLineChart := CreateChart('', '', '');
  PrepareCardChart(FLineChart);
  FLineChart.YAxis.Title := 'Relative weight';
  FLineChart.YAxis.TickCount := 4;
  FLineChart.Legend.Position := clpOutsideRight;

  Colors[0] := DemoAccent;
  Colors[1] := DemoAmber;
  Colors[2] := DemoGreen;
  Colors[3] := DemoPink;
  Colors[4] := DemoViolet;
  Colors[5] := DemoCyan;

  FLineChart.Data.AddColumn('step');
  for I := 0 to 5 do
    FLineChart.Data.AddColumn('role' + IntToStr(I));
  for I := 0 to 11 do
  begin
    FLineChart.Data.AddRow;
    FLineChart.Data.SetText('step', I, Format('S%.2d', [I + 1]));
    FLineChart.Data.SetNumber('role0', I, 64 + 8 * Sin(I * 0.42));
    FLineChart.Data.SetNumber('role1', I, 55 + 7 * Cos(I * 0.35));
    FLineChart.Data.SetNumber('role2', I, 48 + 6 * Sin(I * 0.57 + 1));
    FLineChart.Data.SetNumber('role3', I, 42 + 5 * Cos(I * 0.48));
    FLineChart.Data.SetNumber('role4', I, 36 + 5 * Sin(I * 0.66 + 2));
    FLineChart.Data.SetNumber('role5', I, 30 + 4 * Cos(I * 0.72 + 0.5));
  end;

  for I := 0 to 5 do
  begin
    { The colour string is only the initial Learn value. This page overrides
      RefreshTheme and re-tints the series from the live chrome roles, so the
      line and bar cards always show the palette of the active theme. }
    Series_ := 'role' + IntToStr(I);
    Params := Format('name=%s;color=%s;marker=circle;markersize=2.8;linewidth=1.4',
      [Roles[I], ChartColorToHex(Colors[I])]);
    FLineChart.AddSeries('line', 'step', Series_, Params);
  end;
  FLineChart.AddReferenceLine(50, cadHorizontal, 'MIDLINE %v').Style := cssDash;
end;

procedure TThemeLabPage.BuildBarChart;
const
  Roles: array [0 .. 5] of SystemString =
    ('Accent', 'Amber', 'Green', 'Pink', 'Violet', 'Cyan');
  Values: array [0 .. 5] of Double = (78, 66, 72, 58, 49, 43);
var
  I: Integer;
  Colors: array [0 .. 5] of TDEColor;
  Params: SystemString;
begin
  FBarChart := CreateChart('', '', '');
  PrepareCardChart(FBarChart);
  FBarChart.YAxis.Title := 'Weight';
  FBarChart.YAxis.TickCount := 4;
  FBarChart.Legend.Position := clpOutsideRight;

  Colors[0] := DemoAccent;
  Colors[1] := DemoAmber;
  Colors[2] := DemoGreen;
  Colors[3] := DemoPink;
  Colors[4] := DemoViolet;
  Colors[5] := DemoCyan;

  FBarChart.Data.AddColumn('role');
  for I := 0 to 5 do
    FBarChart.Data.AddColumn('bar' + IntToStr(I));
  FBarChart.Data.AddRow;
  FBarChart.Data.SetText('role', 0, 'Roles');
  for I := 0 to 5 do
    FBarChart.Data.SetNumber('bar' + IntToStr(I), 0, Values[I]);

  for I := 0 to 5 do
  begin
    Params := Format('name=%s;color=%s;barwidth=0.58;barborder=true',
      [Roles[I], ChartColorToHex(Colors[I])]);
    FBarChart.AddSeries('bar', 'role', 'bar' + IntToStr(I), Params);
  end;
end;

procedure TThemeLabPage.BuildPieChart;
const
  Roles: array [0 .. 5] of SystemString =
    ('Slice 1', 'Slice 2', 'Slice 3', 'Slice 4', 'Slice 5', 'Slice 6');
  Values: array [0 .. 5] of Double = (28, 22, 18, 14, 10, 8);
var
  I: Integer;
begin
  FPieChart := CreateChart('', '', '');
  PrepareCardChart(FPieChart);
  FPieChart.Legend.Position := clpOutsideRight;

  FPieChart.Data.AddColumn('role');
  FPieChart.Data.AddColumn('share');
  for I := 0 to 5 do
  begin
    FPieChart.Data.AddRow;
    FPieChart.Data.SetText('role', I, Roles[I]);
    FPieChart.Data.SetNumber('share', I, Values[I]);
  end;

  { No explicit slice colours: the pie reads Theme.Colors directly. Labels are
    ordinal because classic palettes keep their own categorical order rather
    than the semantic accent/amber/green slots used by the line and bar cards. }
  FPieChart.AddSeries('pie', 'role', 'share',
    'name=Palette;donut=0.42;startangle=-90;showlabels=false;showpercent=true');
end;

function TThemeLabPage.ContrastRatio(const A, B: TDEColor): Double;
var
  LA, LB, Hi, Lo: Double;
begin
  LA := Luminance(A);
  LB := Luminance(B);
  if LA > LB then
  begin
    Hi := LA;
    Lo := LB;
  end
  else
  begin
    Hi := LB;
    Lo := LA;
  end;
  Result := (Hi + 0.05) / (Lo + 0.05);
end;

procedure TThemeLabPage.RenderSurfaceAudit(const D: TDrawEngine; const R: TRectV2);
const
  Labels: array [0 .. 5] of SystemString =
    ('PAGE', 'HEADER', 'PANEL', 'RAISED', 'BORDER', 'INK');
var
  I: Integer;
  Colors: array [0 .. 5] of TDEColor;
  Row, Swatch: TRectV2;
  Y: Double;
  Ratio: Double;
begin
  Colors[0] := DemoBg;
  Colors[1] := DemoHeader;
  Colors[2] := DemoPanel;
  Colors[3] := DemoPanelRaised;
  Colors[4] := DemoBorder;
  Colors[5] := DemoInk;

  Y := R[0, 1] + 8;
  for I := 0 to 5 do
  begin
    Row := DemoRect(R[0, 0], Y, R[1, 0], Y + 28);
    Swatch := DemoRect(R[0, 0], Y + 3, R[0, 0] + 70, Y + 23);
    DemoFill(D, Swatch, Colors[I]);
    D.DrawBox(Swatch, DemoBorder, 1.0);

    Ratio := ContrastRatio(DemoInk, Colors[I]);
    DemoText(D, R[0, 0] + 82, Y + 4, 120, 18, Labels[I], 9.0, DemoInk, False);
    DemoText(D, R[0, 0] + 200, Y + 4, R[1, 0] - R[0, 0] - 204, 18,
      Format('INK / SURFACE  %.1f:1', [Ratio]), 8.4, DemoMuted, False);
    Y := Y + 31;
  end;

  DemoPill(D, R[0, 0], Y + 4, 146, 22,
    'THEME ' + UpperCase(DemoThemeName), DemoViolet, 9.0);
  DemoText(D, R[0, 0] + 158, Y + 8, R[1, 0] - R[0, 0] - 158, 18,
    'PRESS THE FOOTER THEME BUTTON OR T TO CYCLE', 8.0, DemoMuted, False);
end;

procedure TThemeLabPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody, AuditBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Six semantic series',
    'line / palette roles / six live colours / midline reference',
    DemoAccent, ChartBody);
  RenderChart(FLineChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Role bars',
    'bar / one category / six series / grouped colour proof',
    DemoAmber, ChartBody);
  RenderChart(FBarChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Palette slices',
    'pie / no explicit colours / theme palette drives every slice',
    DemoGreen, ChartBody);
  RenderChart(FPieChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Surface and contrast',
    'chrome ladder / ink ratio / current registry name',
    DemoViolet, AuditBody);
  RenderSurfaceAudit(AEngine, AuditBody);
end;

end.
