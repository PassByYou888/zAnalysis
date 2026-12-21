{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Roc                                                  * }
{ * Receiver operating characteristic curve with AUC annotation.             * }
{ *                                                                           * }
{ * Registered as 'roc'. X column = false positive rate, Y column = true      * }
{ * positive rate. Rows are sorted by FPR before drawing and before the AUC    * }
{ * trapezoid integration, so unsorted evaluation output is accepted.         * }
{ *                                                                           * }
{ * Parameters:                                                               * }
{ *   diagonal=true|false  draw the chance line from (0,0) to (1,1)            * }
{ *   step=true|false      staircase curve instead of a direct polyline        * }
{ *   fill=true|false      translucent area under the curve                   * }
{ *   fillalpha=<0..1>     fill opacity                                        * }
{ *   showauc=true|false   append AUC to the legend and draw it in-plot        * }
{ *   unitbox=true|false   force both axes to include 0 and 1 (default true)   * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Roc;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartRocPoint = record
    X: Double;
    Y: Double;
  end;
  TChartRocPoints = array of TChartRocPoint;

  TChartRocSeries = class(TChartSeries)
  private
    FPoints: TChartRocPoints;
    FAUC: Double;
    FDiagonal: Boolean;
    FStep: Boolean;
    FFill: Boolean;
    FFillAlpha: Double;
    FShowAUC: Boolean;
    FUnitBox: Boolean;
    procedure SortPoints;
    function BuildCurve(const Ctx: TChartDrawContext): TArrayVec2;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure Draw(const Ctx: TChartDrawContext); override;
    function LegendText(const Index: Integer): SystemString; override;

    property AUC: Double read FAUC;
  end;

implementation

constructor TChartRocSeries.Create;
begin
  inherited Create;
  FDiagonal := True;
  FStep := False;
  FFill := False;
  FFillAlpha := 0.18;
  FShowAUC := True;
  FUnitBox := True;
  Marker := cmsNone;
  LineWidth := 2.0;
end;

function TChartRocSeries.SeriesTypeName: SystemString;
begin
  Result := 'roc';
end;

procedure TChartRocSeries.SortPoints;
var
  i, j: Integer;
  T: TChartRocPoint;
begin
  { Evaluation output is often ordered by threshold, not by FPR. Insertion
    sort keeps the implementation dependency-free and handles the small point
    counts a ROC curve normally has. }
  for i := 1 to High(FPoints) do
  begin
    T := FPoints[i];
    j := i - 1;
    while (j >= 0) and (FPoints[j].X > T.X) do
    begin
      FPoints[j + 1] := FPoints[j];
      Dec(j);
    end;
    FPoints[j + 1] := T;
  end;
end;

procedure TChartRocSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
var
  i, Count, N: Integer;
  X, Y: Double;
begin
  inherited Prepare(AData, ARowCount);
  SetLength(FPoints, 0);
  FAUC := 0;
  if not Valid then
    Exit;

  Count := AData.RowCount;
  N := 0;
  SetLength(FPoints, Count);
  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    X := XValue(i);
    Y := YValue(i);
    if Math.IsNan(X) or Math.IsInfinite(X) or Math.IsNan(Y) or Math.IsInfinite(Y) then
      Continue;
    FPoints[N].X := X;
    FPoints[N].Y := Y;
    Inc(N);
  end;
  SetLength(FPoints, N);
  if N = 0 then
  begin
    MarkInvalid;
    Exit;
  end;

  SortPoints;

  { Trapezoidal integration in FPR space. }
  for i := 1 to High(FPoints) do
    FAUC := FAUC + (FPoints[i].X - FPoints[i - 1].X) *
      (FPoints[i].Y + FPoints[i - 1].Y) * 0.5;
  FAUC := Math.Max(0, Math.Min(1, FAUC));
end;

procedure TChartRocSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'diagonal') then
    FDiagonal := ChartStrToBoolDef(Value, FDiagonal)
  else if SameText(ParamName, 'step') then
    FStep := ChartStrToBoolDef(Value, FStep)
  else if SameText(ParamName, 'fill') then
    FFill := ChartStrToBoolDef(Value, FFill)
  else if SameText(ParamName, 'fillalpha') then
    FFillAlpha := Math.Max(0, Math.Min(1, ChartStrToFloatDef(Value, FFillAlpha)))
  else if SameText(ParamName, 'showauc') then
    FShowAUC := ChartStrToBoolDef(Value, FShowAUC)
  else if SameText(ParamName, 'unitbox') then
    FUnitBox := ChartStrToBoolDef(Value, FUnitBox);
end;

function TChartRocSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'diagonal') then
    Result := ChartBoolText(FDiagonal)
  else if SameText(ParamName, 'step') then
    Result := ChartBoolText(FStep)
  else if SameText(ParamName, 'fill') then
    Result := ChartBoolText(FFill)
  else if SameText(ParamName, 'fillalpha') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'showauc') then
    Result := ChartBoolText(FShowAUC)
  else if SameText(ParamName, 'unitbox') then
    Result := ChartBoolText(FUnitBox)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRocSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if FUnitBox then
  begin
    XRange.Include(0);
    XRange.Include(1);
    YRange.Include(0);
    YRange.Include(1);
  end;
end;

function TChartRocSeries.BuildCurve(const Ctx: TChartDrawContext): TArrayVec2;
var
  i, N: Integer;
  P: TVec2;
begin
  SetLength(Result, 0);
  N := 0;
  for i := 0 to High(FPoints) do
  begin
    if FStep and (i > 0) then
    begin
      SetLength(Result, N + 2);
      Result[N] := ChartVec(Ctx.XAxis.ValueToPixel(FPoints[i].X),
        Ctx.YAxis.ValueToPixel(FPoints[i - 1].Y));
      Result[N + 1] := ChartVec(Ctx.XAxis.ValueToPixel(FPoints[i].X),
        Ctx.YAxis.ValueToPixel(FPoints[i].Y));
      Inc(N, 2);
    end
    else
    begin
      SetLength(Result, N + 1);
      P := ChartVec(Ctx.XAxis.ValueToPixel(FPoints[i].X),
        Ctx.YAxis.ValueToPixel(FPoints[i].Y));
      Result[N] := P;
      Inc(N);
    end;
  end;
end;

procedure TChartRocSeries.Draw(const Ctx: TChartDrawContext);
var
  Curve: TArrayVec2;
  FillPts: TArrayVec2;
  DiagColor, FillColor: TDEColor;
  S: SystemString;
  Size: TVec2;
  R: TRectV2;
  i, N: Integer;
begin
  if FDiagonal and FUnitBox then
  begin
    DiagColor := ChartColorAlpha(Ctx.Theme.AxisColor, 0.85);
    Ctx.Canvas.DashedLine(
      ChartVec(Ctx.XAxis.ValueToPixel(0), Ctx.YAxis.ValueToPixel(0)),
      ChartVec(Ctx.XAxis.ValueToPixel(1), Ctx.YAxis.ValueToPixel(1)),
      DiagColor, 1.2, 7, 5);
  end;

  Curve := BuildCurve(Ctx);

  if FFill and (Length(Curve) > 1) then
  begin
    N := Length(Curve);
    SetLength(FillPts, N + 2);
    for i := 0 to N - 1 do
      FillPts[i] := Curve[i];
    FillPts[N] := ChartVec(Ctx.XAxis.ValueToPixel(FPoints[High(FPoints)].X),
      Ctx.YAxis.ValueToPixel(0));
    FillPts[N + 1] := ChartVec(Ctx.XAxis.ValueToPixel(FPoints[0].X),
      Ctx.YAxis.ValueToPixel(0));
    FillColor := ChartColorAlpha(Color, FFillAlpha);
    Ctx.Canvas.FillPolygon(FillPts, FillColor);
  end;

  if Length(Curve) > 1 then
    Ctx.Canvas.Polyline(Curve, Color, LineWidth, False);

  for i := 0 to High(Curve) do
    if Marker <> cmsNone then
      Ctx.Canvas.Marker(Curve[i], Marker, MarkerSize, Color, Color, 0);

  if FShowAUC then
  begin
    S := Format('AUC %.3f', [FAUC]);
    Size := Ctx.Canvas.TextSize(S, Ctx.Theme.TickFontSize);
    R := ChartRect(Ctx.PlotRect[1, 0] - Size[0] - 8,
      Ctx.PlotRect[1, 1] - Size[1] - 6,
      Ctx.PlotRect[1, 0] - 4, Ctx.PlotRect[1, 1] - 2);
    Ctx.Canvas.FillRectangle(ChartRect(R[0, 0] - 2, R[0, 1] - 1,
      R[1, 0] + 2, R[1, 1] + 1), ChartColorAlpha(Ctx.Theme.PlotBackground, 0.85));
    Ctx.Canvas.Text(R, S, Ctx.Theme.TickFontSize, Color, False);
  end;
end;

function TChartRocSeries.LegendText(const Index: Integer): SystemString;
begin
  Result := inherited LegendText(Index);
  if FShowAUC then
    Result := Result + Format(' (AUC %.3f)', [FAUC]);
end;

initialization
  RegisterChartSeries('roc', TChartRocSeries);

end.
