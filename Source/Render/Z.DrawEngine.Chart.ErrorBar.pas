{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.ErrorBar                                             * }
{ * Line / marker series with symmetric error bars on X and/or Y.            * }
{ *                                                                           * }
{ * Registered as 'errorbar'.                                                 * }
{ * Parameters:                                                               * }
{ *   yerr=<column>      numeric error column for the value axis (default     * }
{ *                      'yerr'); a missing column invalidates the series     * }
{ *   xerr=<column>      optional numeric error column for the X axis         * }
{ *   capsize=<value>    half width of the end caps, in chart units           * }
{ *   showline=true|false connect samples with a polyline                     * }
{ *   errorwidth=<value> stroke width of the whiskers                         * }
{ *                                                                           * }
{ * Typical input is x / mean / stddev rows produced by a statistics pass;    * }
{ * missing or negative errors are treated as "no bar" instead of clamping to  * }
{ * zero, because a silently truncated error bar misreads the uncertainty.     * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.ErrorBar;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Line;

type
  TChartErrorBarSeries = class(TChartLineSeries)
  private
    FYErrName: SystemString;
    FXErrName: SystemString;
    FYErrCol: TChartColumn;
    FXErrCol: TChartColumn;
    FCapSize: Double;
    FShowLine: Boolean;
    FErrorWidth: Double;
    function RowYError(const Row: Integer): Double;
    function RowXError(const Row: Integer): Double;
    function HasYError(const Row: Integer): Boolean;
    function HasXError(const Row: Integer): Boolean;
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
  end;

implementation

constructor TChartErrorBarSeries.Create;
begin
  inherited Create;
  FYErrName := 'yerr';
  FXErrName := '';
  FYErrCol := nil;
  FXErrCol := nil;
  FCapSize := 5.0;
  FShowLine := True;
  FErrorWidth := 1.2;
  Marker := cmsCircle;
  MarkerSize := 4.5;
end;

function TChartErrorBarSeries.SeriesTypeName: SystemString;
begin
  Result := 'errorbar';
end;

procedure TChartErrorBarSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  FYErrCol := nil;
  FXErrCol := nil;
  if not Valid then
    Exit;

  if Trim(FYErrName) <> '' then
  begin
    FYErrCol := AData.FindColumn(FYErrName);
    if FYErrCol = nil then
    begin
      MarkInvalid;
      Exit;
    end;
  end;

  if Trim(FXErrName) <> '' then
  begin
    FXErrCol := AData.FindColumn(FXErrName);
    if FXErrCol = nil then
    begin
      MarkInvalid;
      Exit;
    end;
  end;
end;

function TChartErrorBarSeries.RowYError(const Row: Integer): Double;
begin
  if (FYErrCol <> nil) and FYErrCol.HasValue(Row) then
    Result := Abs(FYErrCol.Numbers[Row])
  else
    Result := 0;
end;

function TChartErrorBarSeries.RowXError(const Row: Integer): Double;
begin
  if (FXErrCol <> nil) and FXErrCol.HasValue(Row) then
    Result := Abs(FXErrCol.Numbers[Row])
  else
    Result := 0;
end;

function TChartErrorBarSeries.HasYError(const Row: Integer): Boolean;
begin
  Result := (FYErrCol <> nil) and FYErrCol.HasValue(Row) and
    (Abs(FYErrCol.Numbers[Row]) > ChartEpsilon);
end;

function TChartErrorBarSeries.HasXError(const Row: Integer): Boolean;
begin
  Result := (FXErrCol <> nil) and FXErrCol.HasValue(Row) and
    (Abs(FXErrCol.Numbers[Row]) > ChartEpsilon);
end;

procedure TChartErrorBarSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'yerr') then
    FYErrName := Value
  else if SameText(ParamName, 'xerr') then
    FXErrName := Value
  else if SameText(ParamName, 'capsize') then
    FCapSize := Math.Max(0, ChartStrToFloatDef(Value, FCapSize))
  else if SameText(ParamName, 'showline') then
    FShowLine := ChartStrToBoolDef(Value, FShowLine)
  else if SameText(ParamName, 'errorwidth') then
    FErrorWidth := Math.Max(0.1, ChartStrToFloatDef(Value, FErrorWidth));
end;

function TChartErrorBarSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'yerr') then
    Result := FYErrName
  else if SameText(ParamName, 'xerr') then
    Result := FXErrName
  else if SameText(ParamName, 'capsize') then
    Result := ChartFormatNumber(FCapSize, 3)
  else if SameText(ParamName, 'showline') then
    Result := ChartBoolText(FShowLine)
  else if SameText(ParamName, 'errorwidth') then
    Result := ChartFormatNumber(FErrorWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartErrorBarSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  X, Y, Base: Double;
begin
  if not Valid then
    Exit;

  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
    begin
      if Stacked and (Stack <> nil) then
        Stack.Add(EffectiveStackGroup, i, 0);
      Continue;
    end;

    X := XValue(i);
    Y := YValue(i);
    Base := 0;
    XRange.Include(X);
    if Stacked and (Stack <> nil) then
    begin
      Base := Stack.BaseOf(EffectiveStackGroup, i, Y);
      YRange.Include(Base);
      YRange.Include(Base + Y);
      Stack.Add(EffectiveStackGroup, i, Y);
    end
    else
      YRange.Include(Y);

    if HasYError(i) then
    begin
      YRange.Include(Base + Y - RowYError(i));
      YRange.Include(Base + Y + RowYError(i));
    end;
    if HasXError(i) then
    begin
      XRange.Include(X - RowXError(i));
      XRange.Include(X + RowXError(i));
    end;
  end;
end;

procedure TChartErrorBarSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Y, Base, YErr, XErr: Double;
  P, P0, P1, C0, C1: TVec2;
  Pts: TArrayVec2;

  procedure FlushRun;
  begin
    if FShowLine and (Length(Pts) > 1) then
      Ctx.Canvas.Polyline(Pts, Color, LineWidth, False);
    SetLength(Pts, 0);
  end;

  procedure AddPoint(const P: TVec2);
  begin
    SetLength(Pts, Length(Pts) + 1);
    Pts[High(Pts)] := P;
  end;

  { Vertical whisker with horizontal caps at both ends. }
  procedure DrawYBar(const XPix, YLo, YHi: Double);
  begin
    Ctx.Canvas.Line(ChartVec(XPix, YLo), ChartVec(XPix, YHi), Color, FErrorWidth);
    if FCapSize > 0 then
    begin
      Ctx.Canvas.Line(ChartVec(XPix - FCapSize, YLo),
        ChartVec(XPix + FCapSize, YLo), Color, FErrorWidth);
      Ctx.Canvas.Line(ChartVec(XPix - FCapSize, YHi),
        ChartVec(XPix + FCapSize, YHi), Color, FErrorWidth);
    end;
  end;

  { Horizontal whisker with vertical caps at both ends. }
  procedure DrawXBar(const YPix, XLo, XHi: Double);
  begin
    Ctx.Canvas.Line(ChartVec(XLo, YPix), ChartVec(XHi, YPix), Color, FErrorWidth);
    if FCapSize > 0 then
    begin
      Ctx.Canvas.Line(ChartVec(XLo, YPix - FCapSize),
        ChartVec(XLo, YPix + FCapSize), Color, FErrorWidth);
      Ctx.Canvas.Line(ChartVec(XHi, YPix - FCapSize),
        ChartVec(XHi, YPix + FCapSize), Color, FErrorWidth);
    end;
  end;

begin
  Count := Ctx.Data.RowCount;
  SetLength(Pts, 0);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
    begin
      FlushRun;
      if Stacked then
        Ctx.Stack.Add(EffectiveStackGroup, i, 0);
      Continue;
    end;

    Base := 0;
    Y := YValue(i);
    if Stacked then
    begin
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Y);
      Ctx.Stack.Add(EffectiveStackGroup, i, Y);
      Y := Base + Y;
    end;

    P := SamplePoint(Ctx, i, Y);

    { Whiskers are painted before the marker so the marker stays crisp. }
    YErr := RowYError(i);
    XErr := RowXError(i);
    if HasYError(i) then
    begin
      P0 := ChartVec(P[0], Ctx.YAxis.ValueToPixel(Y - YErr));
      P1 := ChartVec(P[0], Ctx.YAxis.ValueToPixel(Y + YErr));
      DrawYBar(P[0], P0[1], P1[1]);
    end;
    if HasXError(i) then
    begin
      C0 := ChartVec(Ctx.XAxis.ValueToPixel(XValue(i) - XErr), P[1]);
      C1 := ChartVec(Ctx.XAxis.ValueToPixel(XValue(i) + XErr), P[1]);
      DrawXBar(P[1], C0[0], C1[0]);
    end;

    AddPoint(P);
    if Marker <> cmsNone then
      Ctx.Canvas.Marker(P, Marker, MarkerSize, Color, Color, 0);
  end;

  FlushRun;
end;

initialization
  RegisterChartSeries('errorbar', TChartErrorBarSeries);

end.
