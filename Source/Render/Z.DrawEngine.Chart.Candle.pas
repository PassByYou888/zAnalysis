{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Candle                                               * }
{ * OHLC candlestick series.                                                  * }
{ *                                                                           * }
{ * Registered as 'candle'.                                                   * }
{ * Parameters:                                                               * }
{ *   open=<column>       open price column (default 'open')                  * }
{ *   high=<column>       high price column (default 'high')                  * }
{ *   low=<column>        low price column (default 'low')                    * }
{ *   upcolor=#rrggbb      colour for close >= open                           * }
{ *   downcolor=#rrggbb    colour for close < open                            * }
{ *   bodywidth=<0..1>    body width as a fraction of the slot (default 0.7)   * }
{ *   wickwidth=<value>   wick stroke width                                   * }
{ *                                                                           * }
{ * The Y column of the series is the close price. A row is drawn only when    * }
{ * open, high, low and close all exist in that row.                           * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Candle;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartCandleSeries = class(TChartSeries)
  private
    FOpenColumnName: SystemString;
    FHighColumnName: SystemString;
    FLowColumnName: SystemString;
    FOpenCol: TChartColumn;
    FHighCol: TChartColumn;
    FLowCol: TChartColumn;
    FUpColor: TDEColor;
    FDownColor: TDEColor;
    FBodyWidth: Double;
    FWickWidth: Double;
    function BandHalfWidth(const Ctx: TChartDrawContext; const Row: Integer): Double;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    function LegendColor(const Index: Integer): TDEColor; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'ohlc': the tick form of the same four numbers. A vertical wick spans high
    to low and the open and close are two horizontal ticks, left and right of
    it. Traders read it as the older, denser sibling of the candle: the same
    data, no filled body, so a dense month still separates. }
  TChartOhlcSeries = class(TChartCandleSeries)
  private
    FTickLength: Double;
    FTickWidth: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

constructor TChartCandleSeries.Create;
begin
  inherited Create;
  FOpenColumnName := 'open';
  FHighColumnName := 'high';
  FLowColumnName := 'low';
  FOpenCol := nil;
  FHighCol := nil;
  FLowCol := nil;
  FUpColor := ChartColor(0.16, 0.62, 0.36, 1.0);
  FDownColor := ChartColor(0.86, 0.24, 0.28, 1.0);
  FBodyWidth := 0.7;
  FWickWidth := 1.0;
  Marker := cmsNone;
  LineWidth := 1.0;
end;

function TChartCandleSeries.SeriesTypeName: SystemString;
begin
  Result := 'candle';
end;

procedure TChartCandleSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  FOpenCol := nil;
  FHighCol := nil;
  FLowCol := nil;
  if (AData = nil) or (not Valid) then
    Exit;

  FOpenCol := AData.FindColumn(FOpenColumnName);
  FHighCol := AData.FindColumn(FHighColumnName);
  FLowCol := AData.FindColumn(FLowColumnName);
  { All four prices are needed for a candle; a missing column is an explicit
    data error instead of a silently flattened bar. }
  if (FOpenCol = nil) or (FHighCol = nil) or (FLowCol = nil) then
    MarkInvalid;
end;

function TChartCandleSeries.LegendColor(const Index: Integer): TDEColor;
begin
  { The legend swatch shows the rising colour so a candle chart is recognisable
    next to line or bar series. }
  Result := FUpColor;
end;

procedure TChartCandleSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
begin
  if not Valid then
    Exit;
  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    XRange.Include(XValue(i));
    if FHighCol.HasValue(i) then
      YRange.Include(FHighCol.Numbers[i]);
    if FLowCol.HasValue(i) then
      YRange.Include(FLowCol.Numbers[i]);
  end;
end;

procedure TChartCandleSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'open') then
    FOpenColumnName := Value
  else if SameText(ParamName, 'high') then
    FHighColumnName := Value
  else if SameText(ParamName, 'low') then
    FLowColumnName := Value
  else if SameText(ParamName, 'upcolor') then
    FUpColor := ChartStrToColorDef(Value, FUpColor)
  else if SameText(ParamName, 'downcolor') then
    FDownColor := ChartStrToColorDef(Value, FDownColor)
  else if SameText(ParamName, 'bodywidth') then
  begin
    V := ChartStrToFloatDef(Value, FBodyWidth);
    FBodyWidth := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'wickwidth') then
  begin
    V := ChartStrToFloatDef(Value, FWickWidth);
    if V > 0 then
      FWickWidth := V;
  end;
end;

function TChartCandleSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'open') then
    Result := FOpenColumnName
  else if SameText(ParamName, 'high') then
    Result := FHighColumnName
  else if SameText(ParamName, 'low') then
    Result := FLowColumnName
  else if SameText(ParamName, 'upcolor') then
    Result := ChartColorToHex(FUpColor)
  else if SameText(ParamName, 'downcolor') then
    Result := ChartColorToHex(FDownColor)
  else if SameText(ParamName, 'bodywidth') then
    Result := ChartFormatNumber(FBodyWidth, 3)
  else if SameText(ParamName, 'wickwidth') then
    Result := ChartFormatNumber(FWickWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartCandleSeries.BandHalfWidth(const Ctx: TChartDrawContext;
  const Row: Integer): Double;
var
  i, Count: Integer;
  X, Best, D: Double;
begin
  if Ctx.XAxis.Scale = casCategory then
    Exit(0.5);

  Count := Ctx.Data.RowCount;
  X := XValue(Row);
  Best := 0;
  for i := 0 to Count - 1 do
  begin
    if (i = Row) or (not HasSample(i)) then
      Continue;
    D := Abs(XValue(i) - X);
    if D > ChartEpsilon then
      if (Best = 0) or (D < Best) then
        Best := D;
  end;

  if Best > 0 then
    Result := Best * 0.5
  else
    Result := 0.5;
end;

constructor TChartOhlcSeries.Create;
begin
  inherited Create;
  FTickLength := 0.88;
  FTickWidth := 1.2;
end;

function TChartOhlcSeries.SeriesTypeName: SystemString;
begin
  Result := 'ohlc';
end;

procedure TChartOhlcSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'ticklength') then
  begin
    V := ChartStrToFloatDef(Value, FTickLength);
    FTickLength := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'tickwidth') then
    FTickWidth := Math.Max(0.4, ChartStrToFloatDef(Value, FTickWidth));
end;

function TChartOhlcSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'ticklength') then
    Result := ChartFormatNumber(FTickLength, 2)
  else if SameText(ParamName, 'tickwidth') then
    Result := ChartFormatNumber(FTickWidth, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartOhlcSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  O, H, L, C: Double;
  X, Half, X0, X1, YOpen, YClose, YHigh, YLow, T: Double;
  Tick, Fill: TDEColor;
  Mid: Double;
begin
  Count := Ctx.Data.RowCount;
  Fill := Color;

  for i := 0 to Count - 1 do
  begin
    if (not HasSample(i)) or (not FOpenCol.HasValue(i)) or
      (not FHighCol.HasValue(i)) or (not FLowCol.HasValue(i)) then
      Continue;

    O := FOpenCol.Numbers[i];
    H := FHighCol.Numbers[i];
    L := FLowCol.Numbers[i];
    C := YValue(i);

    if C >= O then
      Tick := FUpColor
    else
      Tick := FDownColor;
    if Tick[3] < 0.5 then
      Tick := Fill;

    X := XValue(i);
    { The tick form owns the whole slot: a tick on a candle-width body reads as
      a stray dash, so the half width is the band and ticklength scales how far
      the open and close ticks reach out from the wick. }
    Half := BandHalfWidth(Ctx, i);
    X0 := Ctx.XAxis.ValueToPixel(X - Half);
    X1 := Ctx.XAxis.ValueToPixel(X + Half);
    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    if X1 - X0 < 2 then
      X1 := X0 + 2;
    Mid := (X0 + X1) * 0.5;

    YOpen := Ctx.YAxis.ValueToPixel(O);
    YClose := Ctx.YAxis.ValueToPixel(C);
    YHigh := Ctx.YAxis.ValueToPixel(H);
    YLow := Ctx.YAxis.ValueToPixel(L);
    if YHigh > YLow then
    begin
      T := YHigh;
      YHigh := YLow;
      YLow := T;
    end;

    Ctx.Canvas.Line(ChartVec(Mid, YHigh), ChartVec(Mid, YLow), Tick, FWickWidth);

    { Open tick to the left, close tick to the right: the pair is what
      distinguishes the open from the close at a glance, which the filled body
      of the candle cannot show. }
    Ctx.Canvas.Line(ChartVec(Mid - (Mid - X0) * FTickLength, YOpen),
      ChartVec(Mid, YOpen), Tick, FTickWidth);
    Ctx.Canvas.Line(ChartVec(Mid, YClose),
      ChartVec(Mid + (X1 - Mid) * FTickLength, YClose), Tick, FTickWidth);
  end;
end;

procedure TChartCandleSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  O, H, L, C: Double;
  X, Half, X0, X1, YOpen, YClose, YHigh, YLow, T: Double;
  Body: TRectV2;
  Fill, Border: TDEColor;
begin
  Count := Ctx.Data.RowCount;

  for i := 0 to Count - 1 do
  begin
    if (not HasSample(i)) or (not FOpenCol.HasValue(i)) or
      (not FHighCol.HasValue(i)) or (not FLowCol.HasValue(i)) then
      Continue;

    O := FOpenCol.Numbers[i];
    H := FHighCol.Numbers[i];
    L := FLowCol.Numbers[i];
    C := YValue(i);

    if C >= O then
      Fill := FUpColor
    else
      Fill := FDownColor;
    Border := ChartColorDarken(Fill, 0.35);

    X := XValue(i);
    Half := BandHalfWidth(Ctx, i) * FBodyWidth;
    X0 := Ctx.XAxis.ValueToPixel(X - Half);
    X1 := Ctx.XAxis.ValueToPixel(X + Half);
    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    if X1 - X0 < 2 then
      X1 := X0 + 2;

    YOpen := Ctx.YAxis.ValueToPixel(O);
    YClose := Ctx.YAxis.ValueToPixel(C);
    YHigh := Ctx.YAxis.ValueToPixel(H);
    YLow := Ctx.YAxis.ValueToPixel(L);
    if YHigh > YLow then
    begin
      T := YHigh;
      YHigh := YLow;
      YLow := T;
    end;

    { Wick first so the body covers the part it crosses. }
    Ctx.Canvas.Line(ChartVec((X0 + X1) * 0.5, YHigh),
      ChartVec((X0 + X1) * 0.5, YLow), Border, FWickWidth);

    Body := ChartRect(X0, Math.Min(YOpen, YClose), X1, Math.Max(YOpen, YClose));
    if ChartRectHeight(Body) < 2 then
      Body[1, 1] := Body[0, 1] + 2;
    Ctx.Canvas.FillRectangle(Body, Fill);
    Ctx.Canvas.Rectangle(Body, Border, 1);
  end;
end;

initialization
  RegisterChartSeries('candle', TChartCandleSeries);
  RegisterChartSeries('ohlc', TChartOhlcSeries);

end.

