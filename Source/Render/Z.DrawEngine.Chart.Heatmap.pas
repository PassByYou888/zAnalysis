{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Heatmap                                              * }
{ * Matrix heatmap from long-form rows: x category, y category, value.       * }
{ *                                                                           * }
{ * Registered as 'heatmap'. XColumn = x category, YColumn = cell value and   * }
{ * ycolumn=<name> names the y category column (default 'y'). Both axes are   * }
{ * published as category axes, so a 10x10 matrix does not produce 100 ticks. * }
{ *                                                                           * }
{ * Parameters:                                                               * }
{ *   ycolumn=<name>        category column for the vertical axis             * }
{ *   lowcolor / midcolor / highcolor   three gradient stops                  * }
{ *   diverging=true|false  centre the mid colour on zero                     * }
{ *   showvalues=true|false print each cell value (contrast aware)            * }
{ *   valueformat=<fmt>     FormatFloat pattern for cell text                 * }
{ *   gap=<value>           gap between cells, in chart units                 * }
{ *   cellborder=true|false outline each cell                                 * }
{ *   fontsize=<value>      cell label size                                   * }
{ *                                                                           * }
{ * Missing cells stay transparent: a hole in the matrix is information, not  * }
{ * a zero, and painting it with the low colour would invent data.            * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Heatmap;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartHeatmapSeries = class(TChartSeries)
  private
    FYCatName: SystemString;
    FYCatCol: TChartColumn;
    FXKeys: TChartStringArray;
    FYKeys: TChartStringArray;
    FCells: array of Double;
    FMinValue: Double;
    FMaxValue: Double;
    FLowColor: TDEColor;
    FMidColor: TDEColor;
    FHighColor: TDEColor;
    FDiverging: Boolean;
    FShowValues: Boolean;
    FValueFormat: SystemString;
    FGap: Double;
    FCellBorder: Boolean;
    FFontSize: Double;
    function FindOrAddKey(var Keys: TChartStringArray; const Key: SystemString): Integer;
    function RowKey(const Col: TChartColumn; const Row: Integer): SystemString;
    function HeatColor(const V: Double): TDEColor;
    function ValueText(const V: Double): SystemString;
    function GetColumnCount: Integer;
    function GetRowCount: Integer;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    function UsesCategoryAxis: Boolean; override;
    function ProvidesCategories(const ADirection: TChartAxisDirection): Boolean; override;
    function ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer; override;
    function ProvidedCategoryText(const ADirection: TChartAxisDirection;
      const Index: Integer): SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure Draw(const Ctx: TChartDrawContext); override;
    function LegendItemCount: Integer; override;
    function LegendText(const Index: Integer): SystemString; override;
    function LegendColor(const Index: Integer): TDEColor; override;

    property MinValue: Double read FMinValue;
    property MaxValue: Double read FMaxValue;
    property ColumnCount: Integer read GetColumnCount;
    property RowCount: Integer read GetRowCount;
  end;

implementation

function TChartHeatmapSeries.GetColumnCount: Integer;
begin
  Result := Length(FXKeys);
end;

function TChartHeatmapSeries.GetRowCount: Integer;
begin
  Result := Length(FYKeys);
end;

constructor TChartHeatmapSeries.Create;
begin
  inherited Create;
  FYCatName := 'y';
  FLowColor := ChartColorHex('#440154');
  FMidColor := ChartColorHex('#1F9E89');
  FHighColor := ChartColorHex('#FDE725');
  FDiverging := False;
  FShowValues := False;
  FValueFormat := '';
  FGap := 1.0;
  FCellBorder := False;
  FFontSize := 9.0;
  LineWidth := 1.0;
end;

function TChartHeatmapSeries.SeriesTypeName: SystemString;
begin
  Result := 'heatmap';
end;

function TChartHeatmapSeries.FindOrAddKey(var Keys: TChartStringArray;
  const Key: SystemString): Integer;
var
  i: Integer;
begin
  for i := 0 to High(Keys) do
    if SameText(Keys[i], Key) then
      Exit(i);
  Result := Length(Keys);
  SetLength(Keys, Result + 1);
  Keys[Result] := Key;
end;

function TChartHeatmapSeries.RowKey(const Col: TChartColumn; const Row: Integer): SystemString;
begin
  { A cell without a usable label cannot be positioned on a category axis, so
    blank text and non-finite numbers both yield an empty key. }
  if Col = nil then
    Exit('');
  if Col.Kind = cckText then
    Result := Trim(Col.Texts[Row])
  else if (not Col.HasValue(Row)) or Math.IsNan(Col.Numbers[Row]) or
    Math.IsInfinite(Col.Numbers[Row]) then
    Result := ''
  else
    Result := ChartFormatNumber(Col.Numbers[Row], 3);
end;

procedure TChartHeatmapSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
var
  i, N, Count: Integer;
  XKey, YKey: SystemString;
  RowX, RowY: array of Integer;
  RowV: array of Double;
  HasRow: array of Boolean;
  CellCount: Integer;
  First: Boolean;
begin
  inherited Prepare(AData, ARowCount);
  SetLength(FXKeys, 0);
  SetLength(FYKeys, 0);
  SetLength(FCells, 0);
  FMinValue := 0;
  FMaxValue := 0;
  FYCatCol := nil;
  if not Valid then
    Exit;

  { Both axes of a matrix are category axes; a heatmap without a y category
    column cannot be positioned and is reported instead of guessing. }
  if Trim(FYCatName) = '' then
  begin
    MarkInvalid;
    Exit;
  end;
  FYCatCol := AData.FindColumn(FYCatName);
  if FYCatCol = nil then
  begin
    MarkInvalid;
    Exit;
  end;

  Count := AData.RowCount;
  SetLength(RowX, Count);
  SetLength(RowY, Count);
  SetLength(RowV, Count);
  SetLength(HasRow, Count);
  N := 0;
  for i := 0 to Count - 1 do
  begin
    HasRow[i] := False;
    XKey := RowKey(XColumnRef, i);
    YKey := RowKey(FYCatCol, i);
    if (XKey = '') or (YKey = '') then
      Continue;
    { Register the axes first so a row whose value is missing still keeps its
      categories: an empty cell must stay empty rather than reorder the matrix. }
    RowX[i] := FindOrAddKey(FXKeys, XKey);
    RowY[i] := FindOrAddKey(FYKeys, YKey);
    if not HasSample(i) then
      Continue;
    RowV[i] := YValue(i);
    HasRow[i] := True;
    Inc(N);
  end;

  if (N = 0) or (Length(FXKeys) = 0) or (Length(FYKeys) = 0) then
  begin
    MarkInvalid;
    Exit;
  end;

  CellCount := Length(FXKeys) * Length(FYKeys);
  SetLength(FCells, CellCount);
  for i := 0 to CellCount - 1 do
    FCells[i] := NaN;

  FMinValue := 0;
  FMaxValue := 0;
  First := True;
  for i := 0 to Count - 1 do
    if HasRow[i] then
    begin
      FCells[RowY[i] * Length(FXKeys) + RowX[i]] := RowV[i];
      if First then
      begin
        FMinValue := RowV[i];
        FMaxValue := RowV[i];
        First := False;
      end
      else
      begin
        if RowV[i] < FMinValue then
          FMinValue := RowV[i];
        if RowV[i] > FMaxValue then
          FMaxValue := RowV[i];
      end;
    end;
end;

function TChartHeatmapSeries.UsesCategoryAxis: Boolean;
begin
  Result := False;
end;

function TChartHeatmapSeries.ProvidesCategories(const ADirection: TChartAxisDirection): Boolean;
begin
  case ADirection of
    cadHorizontal: Result := Length(FXKeys) > 0;
    cadVertical: Result := Length(FYKeys) > 0;
  else
    Result := False;
  end;
end;

function TChartHeatmapSeries.ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer;
begin
  case ADirection of
    cadHorizontal: Result := Length(FXKeys);
    cadVertical: Result := Length(FYKeys);
  else
    Result := 0;
  end;
end;

function TChartHeatmapSeries.ProvidedCategoryText(const ADirection: TChartAxisDirection;
  const Index: Integer): SystemString;
begin
  if ADirection = cadHorizontal then
  begin
    if (Index >= 0) and (Index < Length(FXKeys)) then
      Result := FXKeys[Index]
    else
      Result := '';
  end
  else if (Index >= 0) and (Index < Length(FYKeys)) then
    Result := FYKeys[Index]
  else
    Result := '';
end;

procedure TChartHeatmapSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'ycolumn') or SameText(ParamName, 'ycat') then
    FYCatName := Value
  else if SameText(ParamName, 'lowcolor') then
    FLowColor := ChartStrToColorDef(Value, FLowColor)
  else if SameText(ParamName, 'midcolor') then
    FMidColor := ChartStrToColorDef(Value, FMidColor)
  else if SameText(ParamName, 'highcolor') then
    FHighColor := ChartStrToColorDef(Value, FHighColor)
  else if SameText(ParamName, 'diverging') then
    FDiverging := ChartStrToBoolDef(Value, FDiverging)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'valueformat') then
    FValueFormat := Value
  else if SameText(ParamName, 'gap') then
    FGap := Math.Max(0, ChartStrToFloatDef(Value, FGap))
  else if SameText(ParamName, 'cellborder') then
    FCellBorder := ChartStrToBoolDef(Value, FCellBorder)
  else if SameText(ParamName, 'fontsize') then
    FFontSize := Math.Max(4, ChartStrToFloatDef(Value, FFontSize));
end;

function TChartHeatmapSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'ycolumn') or SameText(ParamName, 'ycat') then
    Result := FYCatName
  else if SameText(ParamName, 'lowcolor') then
    Result := ChartColorToHex(FLowColor)
  else if SameText(ParamName, 'midcolor') then
    Result := ChartColorToHex(FMidColor)
  else if SameText(ParamName, 'highcolor') then
    Result := ChartColorToHex(FHighColor)
  else if SameText(ParamName, 'diverging') then
    Result := ChartBoolText(FDiverging)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'valueformat') then
    Result := FValueFormat
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 3)
  else if SameText(ParamName, 'cellborder') then
    Result := ChartBoolText(FCellBorder)
  else if SameText(ParamName, 'fontsize') then
    Result := ChartFormatNumber(FFontSize, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartHeatmapSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
begin
  if not Valid then
    Exit;
  if Length(FXKeys) > 0 then
  begin
    XRange.Include(0);
    XRange.Include(Length(FXKeys) - 1);
  end;
  if Length(FYKeys) > 0 then
  begin
    YRange.Include(0);
    YRange.Include(Length(FYKeys) - 1);
  end;
end;

function TChartHeatmapSeries.HeatColor(const V: Double): TDEColor;
var
  T, Denom: Double;
begin
  Denom := FMaxValue - FMinValue;
  if Denom < ChartEpsilon then
    T := 0.5
  else if FDiverging and (FMinValue < 0) and (FMaxValue > 0) then
  begin
    if V >= 0 then
      T := 0.5 + V / FMaxValue * 0.5
    else
      T := 0.5 - (-V) / (-FMinValue) * 0.5;
  end
  else
    T := (V - FMinValue) / Denom;
  T := Math.Max(0, Math.Min(1, T));
  if T <= 0.5 then
    Result := ChartColorMix(FLowColor, FMidColor, T * 2)
  else
    Result := ChartColorMix(FMidColor, FHighColor, (T - 0.5) * 2);
end;

function TChartHeatmapSeries.ValueText(const V: Double): SystemString;
begin
  if FValueFormat <> '' then
    Result := FormatFloat(FValueFormat, V)
  else
    Result := ChartFormatNumber(V, 3);
end;

procedure TChartHeatmapSeries.Draw(const Ctx: TChartDrawContext);
var
  Nx, Ny, ix, iy, idx, Count: Integer;
  V: Double;
  R: TRectV2;
  Col, TextCol, BorderCol: TDEColor;
  CellW, CellH: Double;
  S: SystemString;
  SSize: TVec2;
  X0, X1, Y0, Y1: Double;
  XC, YC: Double;
  HalfGap: Double;
begin
  Nx := Length(FXKeys);
  Ny := Length(FYKeys);
  if (Nx = 0) or (Ny = 0) then
    Exit;

  { Cell edges sit at category boundaries, not centres, so the matrix fills
    the plot exactly like matplotlib's imshow. }
  X0 := Ctx.XAxis.ValueToPixel(-0.5);
  X1 := Ctx.XAxis.ValueToPixel(Nx - 0.5);
  Y0 := Ctx.YAxis.ValueToPixel(-0.5);
  Y1 := Ctx.YAxis.ValueToPixel(Ny - 0.5);
  CellW := (X1 - X0) / Nx;
  CellH := (Y1 - Y0) / Ny;
  HalfGap := Math.Min(FGap, Math.Min(Abs(CellW), Abs(CellH)) * 0.4) * 0.5;
  BorderCol := ChartColorAlpha(Ctx.Theme.AxisColor, 0.55);

  Count := Nx * Ny;
  for iy := 0 to Ny - 1 do
    for ix := 0 to Nx - 1 do
    begin
      idx := iy * Nx + ix;
      V := FCells[idx];
      if Math.IsNan(V) then
        Continue;

      Col := HeatColor(V);
      XC := X0 + (ix + 0.5) * CellW;
      YC := Y0 + (iy + 0.5) * CellH;
      R := ChartRect(XC - Abs(CellW) * 0.5 + HalfGap,
        YC - Abs(CellH) * 0.5 + HalfGap,
        XC + Abs(CellW) * 0.5 - HalfGap,
        YC + Abs(CellH) * 0.5 - HalfGap);
      Ctx.Canvas.FillRectangle(R, Col);
      if FCellBorder then
        Ctx.Canvas.Rectangle(R, BorderCol, 1.0);

      if FShowValues and (Abs(CellW) > FFontSize * 1.4) and
        (Abs(CellH) > FFontSize * 1.1) then
      begin
        S := ValueText(V);
        SSize := Ctx.Canvas.TextSize(S, FFontSize);
        if (SSize[0] <= Abs(CellW) - 4) and (SSize[1] <= Abs(CellH) - 2) then
        begin
          TextCol := ChartContrastColor(Col, Ctx.Theme.TextColor);
          Ctx.Canvas.Text(R, S, FFontSize, TextCol, True);
        end;
      end;
    end;
end;

function TChartHeatmapSeries.LegendItemCount: Integer;
begin
  Result := 2;
end;

function TChartHeatmapSeries.LegendText(const Index: Integer): SystemString;
begin
  if Index = 0 then
    Result := 'low ' + ValueText(FMinValue)
  else
    Result := 'high ' + ValueText(FMaxValue);
end;

function TChartHeatmapSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if Index = 0 then
    Result := FLowColor
  else
    Result := FHighColor;
end;

initialization
  RegisterChartSeries('heatmap', TChartHeatmapSeries);

end.
