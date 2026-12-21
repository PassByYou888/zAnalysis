unit _283_Chart_ClassifierPage;

{ Demo 283: classifier diagnostics.
  Ported from S:\Chart_Demo\_283_Chart_Classifier\ChartDemo.Page.Classifier.pas.

  One large ROC card proves the unit-box and AUC path, while a confusion
  heatmap and a grouped metric bar show the two companion views a model report
  normally needs. The asymmetric layout is intentional: ROC needs horizontal
  room for its diagonal and legend, the other two fit the right column.

  Port notes: the heatmap series is the only place where a series option names
  a second text column (ycolumn=actual); it is passed through untouched. }

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.All, ChartDemo.Base;

type
  TClassifierPage = class(TDemoPage)
  private
    FROCChart: TChart;
    FMatrixChart: TChart;
    FMetricChart: TChart;
    procedure PrepareCardChart(const C: TChart);
    procedure BuildROC;
    procedure BuildMatrix;
    procedure BuildMetrics;
  public
    constructor Create; override;
    procedure Render(const AEngine: TDrawEngine; const ARect: TRectV2); override;
  end;

function CreateClassifierPage: TDemoPage;

implementation

function CreateClassifierPage: TDemoPage;
begin
  Result := TClassifierPage.Create;
end;

constructor TClassifierPage.Create;
begin
  inherited Create;
  Id := 'classifier';
  Title := 'Classifier Evidence';
  SubTitle := 'ROC, AUC, confusion matrix and per-class metrics';
  Description := 'The same predictions seen as ranking quality and as a confusion matrix.';
  ReadmeLine := 'ROC uses unitbox/showauc; heatmap supplies both category axes; T cycles 30 themes.';
  TypeList := 'TYPES ON THIS PAGE   roc / heatmap / bar';
  BuildROC;
  BuildMatrix;
  BuildMetrics;
end;

procedure TClassifierPage.PrepareCardChart(const C: TChart);
begin
  C.ShowTitle := False;
  C.ShowSubTitle := False;
  C.Padding := 8;
  C.Theme.TickFontSize := 9.5;
  C.Theme.LegendFontSize := 8.8;
  C.Theme.AxisTitleFontSize := 10.0;
end;

procedure TClassifierPage.BuildROC;
const
  Fpr: array [0 .. 10] of Double =
    (0.00, 0.05, 0.10, 0.20, 0.30, 0.45, 0.60, 0.75, 0.90, 0.97, 1.00);
  TprA: array [0 .. 10] of Double =
    (0.00, 0.35, 0.62, 0.75, 0.82, 0.87, 0.91, 0.95, 0.98, 0.99, 1.00);
  TprB: array [0 .. 10] of Double =
    (0.00, 0.25, 0.45, 0.58, 0.68, 0.75, 0.81, 0.87, 0.92, 0.97, 1.00);
var
  I: Integer;
begin
  FROCChart := CreateChart('', '', '');
  PrepareCardChart(FROCChart);
  FROCChart.XAxis.Title := 'False positive rate';
  FROCChart.YAxis.Title := 'True positive rate';
  FROCChart.XAxis.TickCount := 5;
  FROCChart.YAxis.TickCount := 5;
  FROCChart.Legend.Position := clpTop;

  FROCChart.Data.AddColumn('fpr');
  FROCChart.Data.AddColumn('tpr_a');
  FROCChart.Data.AddColumn('tpr_b');
  for I := 0 to 10 do
  begin
    FROCChart.Data.AddRow;
    FROCChart.Data.SetNumber('fpr', I, Fpr[I]);
    FROCChart.Data.SetNumber('tpr_a', I, TprA[I]);
    FROCChart.Data.SetNumber('tpr_b', I, TprB[I]);
  end;

  { unitbox pins both axes to 0..1 and showauc appends the integrated area to
    the legend text, so no extra annotation is needed for the score.
    The in-plot AUC plate sits in the bottom-right corner and is painted per
    series, so only the first series keeps it: a second plate would land on the
    same pixels and the last series would silently hide the first score. }
  FROCChart.AddSeries('roc', 'fpr', 'tpr_a',
    'name=Model A;color=#5FB4FF;fill=1;fillalpha=0.16;marker=none;linewidth=1.8;showauc=true');
  FROCChart.AddSeries('roc', 'fpr', 'tpr_b',
    'name=Model B (0.718);color=#FFB04C;fill=0;marker=circle;markersize=2.8;linewidth=1.4;showauc=false');
  FROCChart.AddReferenceLine(0.10, cadVertical, 'FPR 10%').Style := cssDot;
  FROCChart.AddAnnotation(0.10, 0.72, 'OPERATING POINT', DemoGreen).FontSize := 8.4;
end;

procedure TClassifierPage.BuildMatrix;
const
  Predicted: array [0 .. 8] of SystemString =
    ('A', 'B', 'C', 'A', 'B', 'C', 'A', 'B', 'C');
  Actual: array [0 .. 8] of SystemString =
    ('A', 'A', 'A', 'B', 'B', 'B', 'C', 'C', 'C');
  Cell: array [0 .. 8] of Double =
    (40, 7, 3,
     6, 35, 9,
     2, 8, 45);
var
  I: Integer;
begin
  FMatrixChart := CreateChart('', '', '');
  PrepareCardChart(FMatrixChart);
  FMatrixChart.Legend.Position := clpOutsideRight;

  FMatrixChart.Data.AddColumn('predicted');
  FMatrixChart.Data.AddColumn('actual');
  FMatrixChart.Data.AddColumn('value');
  for I := 0 to 8 do
  begin
    FMatrixChart.Data.AddRow;
    FMatrixChart.Data.SetText('predicted', I, Predicted[I]);
    FMatrixChart.Data.SetText('actual', I, Actual[I]);
    FMatrixChart.Data.SetNumber('value', I, Cell[I]);
  end;

  { X is the predicted class, ycolumn names the actual class, and the numeric
    value is the cell count. Missing cells would stay transparent. }
  FMatrixChart.AddSeries('heatmap', 'predicted', 'value',
    'ycolumn=actual;name=Confusion;showvalues=true;cellborder=true;fontsize=12;valueformat=0;' +
    'lowcolor=#1D2B3D;midcolor=#2D5D7A;highcolor=#5FB4FF');
end;

procedure TClassifierPage.BuildMetrics;
const
  Classes: array [0 .. 2] of SystemString = ('Class A', 'Class B', 'Class C');
  Precision: array [0 .. 2] of Double = (0.88, 0.80, 0.92);
  Recall: array [0 .. 2] of Double = (0.82, 0.76, 0.88);
  F1: array [0 .. 2] of Double = (0.85, 0.78, 0.90);
var
  I: Integer;
begin
  FMetricChart := CreateChart('', '', '');
  PrepareCardChart(FMetricChart);
  FMetricChart.YAxis.Title := 'Score %';
  FMetricChart.YAxis.TickCount := 4;
  FMetricChart.YAxis.SetRange(0, 100);

  FMetricChart.Data.AddColumn('class');
  FMetricChart.Data.AddColumn('precision');
  FMetricChart.Data.AddColumn('recall');
  FMetricChart.Data.AddColumn('f1');
  for I := 0 to 2 do
  begin
    FMetricChart.Data.AddRow;
    FMetricChart.Data.SetText('class', I, Classes[I]);
    FMetricChart.Data.SetNumber('precision', I, Precision[I] * 100);
    FMetricChart.Data.SetNumber('recall', I, Recall[I] * 100);
    FMetricChart.Data.SetNumber('f1', I, F1[I] * 100);
  end;

  FMetricChart.AddSeries('bar', 'class', 'precision',
    'name=Precision;color=#5FB4FF;barwidth=0.52');
  FMetricChart.AddSeries('bar', 'class', 'recall',
    'name=Recall;color=#56D7A0;barwidth=0.52');
  FMetricChart.AddSeries('bar', 'class', 'f1',
    'name=F1;color=#FFB04C;barwidth=0.52');
  FMetricChart.Legend.Position := clpTop;
  FMetricChart.AddReferenceLine(80, cadHorizontal, 'GOAL %v').Style := cssDash;
end;

procedure TClassifierPage.Render(const AEngine: TDrawEngine; const ARect: TRectV2);
var
  Body, LeftCard, RightTop, RightBottom, ChartBody: TRectV2;
  SplitX, MidY: Double;
begin
  Body := DemoIntro(AEngine, ARect, ReadmeLine, TypeList);

  SplitX := Body[0, 0] + ChartRectWidth(Body) * 0.56;
  MidY := Body[0, 1] + (ChartRectHeight(Body) - 16) * 0.5;

  LeftCard := DemoRect(Body[0, 0], Body[0, 1], SplitX - 8, Body[1, 1]);
  RightTop := DemoRect(SplitX + 8, Body[0, 1], Body[1, 0], MidY);
  RightBottom := DemoRect(SplitX + 8, MidY + 16, Body[1, 0], Body[1, 1]);

  DemoCard(AEngine, LeftCard, '01', 'Ranking quality',
    'roc / unit box / AUC in legend / fill / operating-point reference',
    DemoAccent, ChartBody);
  RenderChart(FROCChart, AEngine, ChartBody);

  DemoCard(AEngine, RightTop, '02', 'Confusion matrix',
    'heatmap / dual category axes / cell values / colour scale',
    DemoGreen, ChartBody);
  RenderChart(FMatrixChart, AEngine, ChartBody);

  DemoCard(AEngine, RightBottom, '03', 'Per-class scorecard',
    'bar / grouped / category axis / goal reference',
    DemoAmber, ChartBody);
  RenderChart(FMetricChart, AEngine, ChartBody);
end;

end.
