{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Histogram                                             * }
{ * Histogram of a single numeric column with automatic or fixed binning.     * }
{ *                                                                           * }
{ * Registered as 'histogram'.                                                * }
{ * Parameters:                                                               * }
{ *   bins=auto|N         bin count; auto uses Sturges' rule (default auto)    * }
{ *   barwidth=<0..1>     fraction of each bin covered by the bar             * }
{ *   barborder=true|false stroke each bar                                    * }
{ *                                                                           * }
{ * X is the value axis, Y is the count axis. Bin edges become the axis       * }
{ * extents, so the histogram aligns with a value axis rather than categories. * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Histogram;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartHistogramSeries = class(TChartSeries)
  private
    FBinCount: Integer;
    FBarWidth: Double;
    FBarBorder: Boolean;
    FEdges: array of Double;
    FCounts: array of Integer;
    FSampleCount: Integer;
    function GetEdge(const Index: Integer): Double;
    function GetCountValue(const Index: Integer): Integer;
    procedure ComputeBins;
    function BinCountActual: Integer;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    function UsesCategoryAxis: Boolean; override;
    function RequiresZeroBase: Boolean; override;
    function RequiresIntegerAxis: Boolean; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;

    property Edges[const Index: Integer]: Double read GetEdge;
    property Counts[const Index: Integer]: Integer read GetCountValue;
    property BinCount: Integer read BinCountActual;
  end;

implementation

constructor TChartHistogramSeries.Create;
begin
  inherited Create;
  FBinCount := 0;
  FBarWidth := 0.96;
  FBarBorder := True;
  Marker := cmsNone;
  LineWidth := 1.0;
end;

function TChartHistogramSeries.SeriesTypeName: SystemString;
begin
  Result := 'histogram';
end;

function TChartHistogramSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartHistogramSeries.RequiresIntegerAxis: Boolean;
begin
  { A histogram's Y axis counts samples, so fractional ticks are misleading. }
  Result := True;
end;

function TChartHistogramSeries.UsesCategoryAxis: Boolean;
begin
  Result := False;
end;

function TChartHistogramSeries.BinCountActual: Integer;
begin
  Result := Length(FCounts);
end;

function TChartHistogramSeries.GetEdge(const Index: Integer): Double;
begin
  if (Index >= 0) and (Index < Length(FEdges)) then
    Result := FEdges[Index]
  else
    Result := 0;
end;

function TChartHistogramSeries.GetCountValue(const Index: Integer): Integer;
begin
  if (Index >= 0) and (Index < Length(FCounts)) then
    Result := FCounts[Index]
  else
    Result := 0;
end;

procedure TChartHistogramSeries.ComputeBins;
var
  i, K, Bin: Integer;
  MinV, MaxV, Span, V: Double;
begin
  SetLength(FEdges, 0);
  SetLength(FCounts, 0);
  FSampleCount := 0;

  if YColumnRef = nil then
    Exit;

  MinV := 0;
  MaxV := 0;
  for i := 0 to YColumnRef.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    V := YValue(i);
    if FSampleCount = 0 then
    begin
      MinV := V;
      MaxV := V;
    end
    else
    begin
      if V < MinV then
        MinV := V;
      if V > MaxV then
        MaxV := V;
    end;
    Inc(FSampleCount);
  end;

  if FSampleCount = 0 then
    Exit;

  if FBinCount > 0 then
    K := FBinCount
  else
  begin
    { Sturges' rule, clamped to a sensible range for chart rendering. }
    K := Ceil(Ln(FSampleCount) / Ln(2) + 1);
    K := EnsureRange(K, 5, 60);
  end;

  Span := MaxV - MinV;
  if Span < ChartEpsilon then
  begin
    { A constant column still deserves a visible bar. }
    Span := Math.Max(1.0, Abs(MaxV) * 0.1);
    MinV := MinV - Span * 0.5;
    MaxV := MaxV + Span * 0.5;
    Span := MaxV - MinV;
  end;

  SetLength(FEdges, K + 1);
  SetLength(FCounts, K);
  for i := 0 to K do
    FEdges[i] := MinV + Span * i / K;
  for i := 0 to K - 1 do
    FCounts[i] := 0;

  for i := 0 to YColumnRef.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    V := YValue(i);
    Bin := Trunc((V - MinV) / Span * K);
    if Bin < 0 then
      Bin := 0
    else if Bin >= K then
      Bin := K - 1;
    Inc(FCounts[Bin]);
  end;
end;

procedure TChartHistogramSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if Valid then
    ComputeBins;
end;

procedure TChartHistogramSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i, MaxCount: Integer;
begin
  if not Valid then
    Exit;
  if Length(FCounts) = 0 then
    Exit;

  XRange.Include(FEdges[0]);
  XRange.Include(FEdges[High(FEdges)]);

  MaxCount := 0;
  for i := 0 to High(FCounts) do
    if FCounts[i] > MaxCount then
      MaxCount := FCounts[i];
  YRange.Include(0);
  YRange.Include(MaxCount);
end;

procedure TChartHistogramSeries.SetParam(const ParamName, Value: SystemString);
var
  I: Integer;
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'bins') then
  begin
    if SameText(Trim(Value), 'auto') or (Trim(Value) = '') then
      FBinCount := 0
    else
    begin
      I := StrToIntDef(Trim(Value), 0);
      if I > 0 then
        FBinCount := EnsureRange(I, 1, 200)
      else
        FBinCount := 0;
    end;
  end
  else if SameText(ParamName, 'barwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'barborder') then
    FBarBorder := ChartStrToBoolDef(Value, FBarBorder);
end;

function TChartHistogramSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'bins') then
  begin
    if FBinCount > 0 then
      Result := IntToStr(FBinCount)
    else
      Result := 'auto';
  end
  else if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartHistogramSeries.Draw(const Ctx: TChartDrawContext);
var
  i, K: Integer;
  Left, Right, Gap, X0, X1, Y0, Y1, T: Double;
  R: TRectV2;
begin
  K := Length(FCounts);
  if K = 0 then
    Exit;

  Y0 := Ctx.YAxis.ValueToPixel(0);
  for i := 0 to K - 1 do
  begin
    Left := FEdges[i];
    Right := FEdges[i + 1];
    Gap := (Right - Left) * (1.0 - FBarWidth) * 0.5;
    Left := Left + Gap;
    Right := Right - Gap;

    X0 := Ctx.XAxis.ValueToPixel(Left);
    X1 := Ctx.XAxis.ValueToPixel(Right);
    Y1 := Ctx.YAxis.ValueToPixel(FCounts[i]);
    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    R := ChartRect(X0, Math.Min(Y0, Y1), X1, Math.Max(Y0, Y1));
    { In a short card the bins are a handful of pixels wide, and a 0.96 bar
      fraction leaves a gap thinner than one pixel, so twelve bars read as one
      block of colour. A pixel of air on each side keeps the bin edges visible
      down to three pixels per bar, which is what a 100px card gets. }
    if X1 - X0 >= 3 then
    begin
      R[0, 0] := R[0, 0] + 1;
      R[1, 0] := R[1, 0] - 1;
      if R[1, 0] <= R[0, 0] then
        R[1, 0] := R[0, 0] + 1;
    end;
    if ChartRectHeight(R) < 1 then
      R[1, 1] := R[0, 1] + 1;

    Ctx.Canvas.FillRectangle(R, Color);
    if FBarBorder then
      Ctx.Canvas.Rectangle(R, ChartColorDarken(Color, 0.35), 1);
  end;
end;

initialization
  RegisterChartSeries('histogram', TChartHistogramSeries);

end.
