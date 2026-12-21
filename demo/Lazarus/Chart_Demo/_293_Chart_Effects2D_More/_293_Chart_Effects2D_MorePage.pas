unit _293_Chart_Effects2D_MorePage;

{ Demo 293: four additional flat effects.

  Ported from S:\Chart_Demo\_293_Chart_Effects2D_More\
  ChartDemo.Page.Effects2D.More.pas.

  Cards:
    * violin: sample distribution silhouettes per team
    * sankey: weighted flow ribbons between source and target nodes
    * sunburst: radial hierarchy from slash-delimited product paths
    * funnel: conversion stages with proportional widths

  Every card turns its axes off: these four forms own their whole cell, so an
  axis would only be a frame around nothing. Text columns are declared with
  cckText, which is what lets sankey and sunburst treat the values as node
  names instead of numbers. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Data, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TEffects2DMorePage = class(TDemoPage)
  private
    FViolinChart: TChart;
    FSankeyChart: TChart;
    FSunburstChart: TChart;
    FFunnelChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildViolinChart;
    procedure BuildSankeyChart;
    procedure BuildSunburstChart;
    procedure BuildFunnelChart;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateEffects2DMorePage: TDemoPage;

implementation

function CreateEffects2DMorePage: TDemoPage;
begin
  Result := TEffects2DMorePage.Create;
end;

constructor TEffects2DMorePage.Create;
begin
  inherited Create;
  Id := 'effects2d_more';
  Title := '2D Effect Gallery II';
  SubTitle := 'Distributions, flows, hierarchies and conversion stages';
  Description := 'Four dense flat chart forms: violin, sankey, sunburst and funnel.';
  ReadmeLine := 'T cycles 30 themes; all four renderers use the shared chart facade.';
  TypeList := 'TYPES ON THIS PAGE   violin / sankey / sunburst / funnel';
  BuildViolinChart;
  BuildSankeyChart;
  BuildSunburstChart;
  BuildFunnelChart;
end;

procedure TEffects2DMorePage.PrepareCardChart(const C: TChart);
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

procedure TEffects2DMorePage.BuildViolinChart;
const
  Teams: array [0 .. 4] of SystemString = ('CORE', 'EDGE', 'SEARCH', 'MEDIA', 'DATA');
  SamplesPerTeam = 18;
var
  T, S: Integer;
  Score: Double;
begin
  FViolinChart := CreateChart('', '', '');
  PrepareCardChart(FViolinChart);
  FViolinChart.XAxis.Title := 'Team';
  FViolinChart.YAxis.Title := 'Latency score';
  FViolinChart.XAxis.TickCount := 5;
  FViolinChart.YAxis.TickCount := 4;

  FViolinChart.Data.AddColumn('team', cckText);
  FViolinChart.Data.AddColumn('score');
  for T := 0 to High(Teams) do
    for S := 0 to SamplesPerTeam - 1 do
    begin
      { Three superimposed waves with incommensurate periods: the sample set is
        deterministic but has no visible period, which is what a violin needs to
        show a believable silhouette. }
      Score := 52 + T * 6.2 +
        9.5 * Sin((S + T * 2) * 0.55) +
        5.2 * Cos((S * 1.7 + T) * 0.31) +
        2.4 * Sin(S * 2.1 + T * 0.8);
      FViolinChart.Data.AddRow;
      FViolinChart.Data.SetText('team', FViolinChart.Data.RowCount - 1, Teams[T]);
      FViolinChart.Data.SetNumber('score', FViolinChart.Data.RowCount - 1,
        Max(20.0, Score));
    end;

  { bandwidth=0 lets the renderer pick a kernel width from the sample count;
    showmedian draws the inner quartile marks. }
  FViolinChart.AddSeries('violin', 'team', 'score',
    'name=Latency;color=#5EC8E8;width=0.76;bandwidth=0;' +
    'fillalpha=0.26;showmedian=true;linewidth=1.1');
end;

procedure TEffects2DMorePage.BuildSankeyChart;
const
  Src: array [0 .. 4] of SystemString = ('ORGANIC', 'PAID', 'REFERRAL', 'DIRECT', 'SOCIAL');
  Dst: array [0 .. 5] of SystemString = ('WEB', 'APP', 'TRIAL', 'PAID', 'RENEW', 'CHURN');
  Flows: array [0 .. 14, 0 .. 2] of Double = (
    (0, 0, 42), (0, 1, 28), (0, 2, 18), (0, 4, 11),
    (1, 0, 34), (1, 1, 24), (1, 2, 20), (1, 3, 14),
    (2, 0, 17), (2, 2, 13), (2, 3, 9),
    (3, 1, 28), (3, 3, 22), (3, 4, 16),
    (4, 0, 19));
var
  I, S, D: Integer;
begin
  FSankeyChart := CreateChart('', '', '');
  PrepareCardChart(FSankeyChart);
  FSankeyChart.XAxis.ShowLabels := False;
  FSankeyChart.YAxis.ShowLabels := False;
  FSankeyChart.XAxis.ShowGrid := False;
  FSankeyChart.YAxis.ShowGrid := False;

  FSankeyChart.Data.AddColumn('source', cckText);
  FSankeyChart.Data.AddColumn('target', cckText);
  FSankeyChart.Data.AddColumn('value');
  for I := 0 to High(Flows) do
  begin
    S := Round(Flows[I, 0]);
    D := Round(Flows[I, 1]);
    FSankeyChart.Data.AddRow;
    FSankeyChart.Data.SetText('source', FSankeyChart.Data.RowCount - 1, Src[S]);
    FSankeyChart.Data.SetText('target', FSankeyChart.Data.RowCount - 1, Dst[D]);
    FSankeyChart.Data.SetNumber('value', FSankeyChart.Data.RowCount - 1, Flows[I, 2]);
  end;

  { The series y column is the flow weight and targetcolumn names the second
    node column; node order follows first appearance, so the ribbons stay in
    the order the table lists them. }
  FSankeyChart.AddSeries('sankey', 'source', 'value',
    'name=Acquisition;targetcolumn=target;nodewidth=70;gap=7;' +
    'fillalpha=0.34;showlabels=true;showvalues=false');
end;

procedure TEffects2DMorePage.BuildSunburstChart;
const
  Paths: array [0 .. 11] of SystemString = (
    'PLATFORM/COMPUTE/GPU', 'PLATFORM/COMPUTE/CPU',
    'PLATFORM/COMPUTE/EDGE', 'PLATFORM/STORAGE/HOT',
    'PLATFORM/STORAGE/COLD', 'PLATFORM/NETWORK/INGRESS',
    'PLATFORM/NETWORK/EGRESS', 'PLATFORM/DATA/STREAM',
    'PLATFORM/DATA/BATCH', 'PLATFORM/SECURITY/IAM',
    'PLATFORM/SECURITY/AUDIT', 'PLATFORM/EDGE/GATEWAY');
  Values: array [0 .. 11] of Double = (34, 28, 16, 24, 12, 14, 10, 18, 13, 9, 7, 11);
var
  I: Integer;
begin
  FSunburstChart := CreateChart('', '', '');
  PrepareCardChart(FSunburstChart);
  FSunburstChart.XAxis.ShowLabels := False;
  FSunburstChart.YAxis.ShowLabels := False;
  FSunburstChart.XAxis.ShowGrid := False;
  FSunburstChart.YAxis.ShowGrid := False;

  FSunburstChart.Data.AddColumn('path', cckText);
  FSunburstChart.Data.AddColumn('spend');
  for I := 0 to High(Paths) do
  begin
    FSunburstChart.Data.AddRow;
    FSunburstChart.Data.SetText('path', FSunburstChart.Data.RowCount - 1, Paths[I]);
    FSunburstChart.Data.SetNumber('spend', FSunburstChart.Data.RowCount - 1, Values[I]);
  end;

  { The slash-delimited path is the hierarchy itself: one level per segment.
    inner=0.24 leaves room for the centertext total, and labelsize is small
    because the ring labels rotate along their own arc. }
  FSunburstChart.AddSeries('sunburst', 'path', 'spend',
    'name=Spend;inner=0.24;showlabels=true;centertext=SPEND;labelsize=7.0');
end;

procedure TEffects2DMorePage.BuildFunnelChart;
const
  Stages: array [0 .. 4] of SystemString = ('VISIT', 'SIGNUP', 'TRIAL', 'USAGE', 'PAID');
  Values: array [0 .. 4] of Double = (100, 68, 44, 29, 18);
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

  { showpercent divides each stage by the sum of all stages, so the callout is a
    share of the whole funnel and not a stage-to-stage conversion; the raw value
    is printed next to it because this card draws no axis to read it from. }
  FFunnelChart.AddSeries('funnel', 'stage', 'users',
    'name=Conversion;gap=5;showvalues=true;showpercent=true;fillalpha=0.90');
end;

procedure TEffects2DMorePage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, Cell, ChartBody: TRectV2;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  Cell := DemoGridCell(Body, 0, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '01', 'Latency violins',
    'violin / 5 teams / 18 samples / KDE silhouette + median',
    DemoGreen, ChartBody);
  RenderChart(FViolinChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 0, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '02', 'Acquisition flows',
    'sankey / 5 sources / 6 targets / weighted ribbons',
    DemoAmber, ChartBody);
  RenderChart(FSankeyChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 0, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '03', 'Cloud spend hierarchy',
    'sunburst / 2-level paths / rotated labels / center total',
    DemoViolet, ChartBody);
  RenderChart(FSunburstChart, AEngine, ChartBody);

  Cell := DemoGridCell(Body, 1, 1, 2, 2, 16, 16);
  DemoCard(AEngine, Cell, '04', 'Conversion funnel',
    'funnel / 5 stages / proportional trapezoids / percent callouts',
    DemoAccent, ChartBody);
  RenderChart(FFunnelChart, AEngine, ChartBody);
end;

end.
