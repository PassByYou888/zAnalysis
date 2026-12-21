unit _297_Chart_CameraLabPage;

{ Demo 297: put the camera itself on a chart.

  Ported from S:\Chart_Demo\ - no single Delphi page owns this set; it collects
  what the projected radial family can do now that the chart space delegates its
  perspective path to Z.DrawEngine.Coord3D.

  Cards:
    * pie3dproj at fov 30 - a full disc seen through the engine camera, no hole
    * pie3dproj at fov 78 - the same disc under a wide lens. The old fit formula
      (a parallel projection scaled by the target plane depth) let this ring run
      a third of a card past the plot edge; the measured fit keeps it inside.
    * donut3dproj cutaway - the near plane raised until it cuts the front arc.
      A fitted ring never crosses the default near plane (radius scales with
      camera distance, so radius * cos(pitch) / distance is an invariant), which
      is why this card pins radius and near: the only place in the whole demo set
      where near-plane clipping is visible on screen.
    * gauge3dproj - one partial ring per row, track plus value arc; the first
      demo of this type.

  All four travel through TChartSpace, so the camera record, the near-plane cut
  and the painter sort are the engine's, not a local copy. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TCameraLabPage = class(TDemoPage)
  private
    FPieNarrowChart: TChart;
    FPieWideChart: TChart;
    FCutawayChart: TChart;
    FGaugeChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildPieChart(const C: TChart; const AFov, APitch: Double;
      const ACenterText: SystemString; const AExtra: SystemString);
    procedure BuildCutawayChart;
    procedure BuildGaugeChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateCameraLabPage: TDemoPage;

implementation

function CreateCameraLabPage: TDemoPage;
begin
  Result := TCameraLabPage.Create;
end;

constructor TCameraLabPage.Create;
begin
  inherited Create;
  Id := 'camera_lab';
  Title := 'Chart Camera Lab';
  SubTitle := 'One camera record, two lenses, one cutaway and a gauge row';
  Description := 'The engine camera driving radial charts: lens width, near ' +
    'plane and the projected fit.';
  ReadmeLine := 'T cycles 30 themes; pie3dproj at 30 and 78 degrees, a ' +
    'donut3dproj cutaway and a gauge3dproj row.';
  TypeList := 'TYPES ON THIS PAGE   pie3dproj / donut3dproj / gauge3dproj';
  { The pies went from five slices to four while the card was being tuned. The
    startup file carries the page signature Id:Revision, so bumping the revision
    is what makes the old export regenerate instead of quietly restoring five
    labels into a four row table. }
  DataRevision := 2;
  FPieNarrowChart := CreateChart('', '', '');
  BuildPieChart(FPieNarrowChart, 30, 44, '', '');
  FPieWideChart := CreateChart('', '', '');
  BuildPieChart(FPieWideChart, 78, 30, '', 'centersilhouette=true;');
  BuildCutawayChart;
  BuildGaugeChart;
end;

procedure TCameraLabPage.PrepareCardChart(const C: TChart);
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

procedure TCameraLabPage.BuildPieChart(const C: TChart; const AFov,
  APitch: Double; const ACenterText: SystemString; const AExtra: SystemString);
const
  Labels: array [0 .. 3] of SystemString = ('EDGE', 'CORE', 'WAFER', 'MEM');
  Values: array [0 .. 3] of Double = (45, 27, 17, 11);
var
  I: Integer;
begin
  PrepareCardChart(C);
  C.XAxis.ShowLabels := False;
  C.YAxis.ShowLabels := False;

  C.Data.AddColumn('label', cckText);
  C.Data.AddColumn('value');
  for I := 0 to High(Labels) do
  begin
    C.Data.AddRow;
    C.Data.SetText('label', C.Data.RowCount - 1, Labels[I]);
    C.Data.SetNumber('value', C.Data.RowCount - 1, Values[I]);
  end;

  { pitch 52 for the narrow lens keeps the top cap round; the wide card drops to
    30 because that is the angle at which the old fit overflowed, so the card
    reads as the regression it is guarding. startangle -90 puts the first slice
    at twelve o'clock in both cards, which makes the two lenses comparable. }
  C.AddSeries('pie3dproj', 'label', 'value',
    'name=Wafer mix;thickness=0.34;startangle=-90;sweep=360;' +
    Format('pitch=%.1f;yaw=-24;distance=4.2;fov=%.1f;', [APitch, AFov]) +
    'showlabels=true;showpercent=false;labelsize=7.0;fillalpha=0.96;' +
    'centertext=' + ACenterText + ';' + AExtra);
end;

procedure TCameraLabPage.BuildCutawayChart;
const
  CutLabels: array [0 .. 4] of SystemString = ('COMPUTE', 'STORAGE', 'NETWORK', 'DATA', 'SECURITY');
  CutValues: array [0 .. 4] of Double = (36, 24, 18, 13, 9);
var
  I: Integer;
begin
  FCutawayChart := CreateChart('', '', '');
  PrepareCardChart(FCutawayChart);
  FCutawayChart.XAxis.ShowLabels := False;
  FCutawayChart.YAxis.ShowLabels := False;

  { Five slices, not one: a single 360 degree slice fills its own hole with the
    inner wall colour and the ring reads as a plain disc. The palette comes from
    the theme, so a cut through the ring shows several colours and the eye can
    tell that material is missing rather than shaded. }
  FCutawayChart.Data.AddColumn('label', cckText);
  FCutawayChart.Data.AddColumn('value');
  for I := 0 to High(CutLabels) do
  begin
    FCutawayChart.Data.AddRow;
    FCutawayChart.Data.SetText('label', FCutawayChart.Data.RowCount - 1, CutLabels[I]);
    FCutawayChart.Data.SetNumber('value', FCutawayChart.Data.RowCount - 1, CutValues[I]);
  end;

  { radius is pinned, not fitted, for one reason: the near plane has to be placed
    relative to geometry that does not move when the card is resized. With
    distance 4.2, pitch 46 and radius 0.85 the front of the ring sits at
    4.2 - 0.85 * cos(44) = 3.59 world units; a near plane at 3.85 therefore cuts
    a wedge out of the front arc and leaves the back intact.

    A fitted radius would never do this: the fit scales the ring with the camera
    distance, so the front of a fitted ring stays a fixed fraction of the way
    down the frustum no matter what. A pinned radius is the knob that lets a
    caller decide, and 0.85 is inside the fitted 0.97 at both window sizes, so
    the ring still fills the card instead of shrinking to a dot.

    labels are off: the slices under the cut project behind the near plane and
    would vanish one by one, which reads as a bug rather than as a cutaway.

    The fill is opaque on purpose. A translucent fill makes every tessellation
    seam composite twice - the anti aliased halves of two neighbouring wall
    quads both blend with what is behind - so a 0.95 disc shows a fine radial
    comb wherever the surface is not flat. Alpha belongs on overlay geometry,
    not on a curved solid whose surface is cut into segments. }
  FCutawayChart.AddSeries('donut3dproj', 'label', 'value',
    'name=Spend;thickness=0.34;inner=0.46;startangle=-90;sweep=360;' +
    'pitch=44;yaw=0;distance=4.2;fov=30;radius=0.85;near=4.00;' +
    'showlabels=false;centertext=CUTAWAY;' +
    'fillalpha=1');
end;

procedure TCameraLabPage.BuildGaugeChart;
const
  Names: array [0 .. 2] of SystemString = ('CORE', 'MEM', 'IO');
  Loads: array [0 .. 2] of Double = (74, 61, 38);
var
  I: Integer;
begin
  FGaugeChart := CreateChart('', '', '');
  PrepareCardChart(FGaugeChart);
  FGaugeChart.XAxis.ShowLabels := False;
  FGaugeChart.YAxis.ShowLabels := False;

  FGaugeChart.Data.AddColumn('asset', cckText);
  FGaugeChart.Data.AddColumn('load');
  for I := 0 to High(Names) do
  begin
    FGaugeChart.Data.AddRow;
    FGaugeChart.Data.SetText('asset', FGaugeChart.Data.RowCount - 1, Names[I]);
    FGaugeChart.Data.SetNumber('load', FGaugeChart.Data.RowCount - 1, Loads[I]);
  end;

  { The gauge row keeps its own defaults (start 200, sweep 140, fov 14): a long
    lens is what keeps three dials the same size across the row, and the type
    hides its own axes, so the only thing the page sets is the colour. }
  FGaugeChart.AddSeries('gauge3dproj', 'asset', 'load',
    'name=Load;color=#7FD8B8;showlabels=true');
end;

procedure TCameraLabPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Pie, 30 deg lens',
    'pie3dproj / fov 30, pitch 44 / a full disc through the real camera, 0.34 deep',
    DemoAccent, ChartBody);
  RenderChart(FPieNarrowChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Pie, 78 deg lens',
    'pie3dproj / fov 78, pitch 30 / wide lens, the measured fit keeps it inside',
    DemoGreen, ChartBody);
  RenderChart(FPieWideChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Cutaway at the near plane',
    'donut3dproj / radius 0.85 pinned, near 4.00 / front cut away, back intact',
    DemoAmber, ChartBody);
  RenderChart(FCutawayChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Gauge row',
    'gauge3dproj / three dials, 140 deg sweep / track plus value arc',
    DemoViolet, ChartBody);
  RenderChart(FGaugeChart, AEngine, ChartBody);
end;

end.