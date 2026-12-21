{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Scatter                                              * }
{ * Marker-only scatter series.                                              * }
{ *                                                                           * }
{ * Registered as 'scatter'.                                                  * }
{ * Parameters:                                                               * }
{ *   marker=<style>     none, circle, square, diamond, triangle, cross        * }
{ *   markersize=<value> marker radius in chart units                         * }
{ *   outline=true|false draw a darker border around each marker (default on)  * }
{ *                                                                           * }
{ * Scatter plots use the numeric X column directly; a textual X column        * }
{ * degrades to row indexes exactly like the other series types.               * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Scatter;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Depth3D;

type
  TChartScatterSeries = class(TChartSeries)
  private
    FOutline: Boolean;
    FOutlineWidth: Double;
    { group=<column> tints each marker by the value of a category column, so a
      cluster result can be drawn as one scatter instead of N series. }
    FGroupColumn: SystemString;
    FGroupNames: TChartStringArray;
    FGroupRow: array of Integer;
    FGroupColors: array of TDEColor;
    FGroupsReady: Boolean;
    procedure RefineGroups(const AData: TChartDataTable);
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    { The groups are read from the data, the colours from the theme, so the
      legend can be measured before anything is drawn. }
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    function LegendItemCount: Integer; override;
    function LegendText(const Index: Integer): SystemString; override;
    function LegendColor(const Index: Integer): TDEColor; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartBubbleSeries = class(TChartSeries)
  private
    FSizeColumn: SystemString;
    FMaxRadius: Double;
    FMinRadius: Double;
    FFillAlpha: Double;
    FScaleRoot: Boolean;
    FShowSizeLabels: Boolean;
    FSizeCol: TChartColumn;
    FMaxSize: Double;
    FAutoSize: Boolean;
    FAutoSizeAllowed: Boolean;
    function RadiusFor(const Size: Double): Double;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

constructor TChartScatterSeries.Create;
begin
  inherited Create;
  Marker := cmsCircle;
  MarkerSize := 4.5;
  FOutline := True;
  FOutlineWidth := 1.0;
  FGroupColumn := '';
  FGroupsReady := False;
end;

procedure TChartScatterSeries.RefineGroups(const AData: TChartDataTable);
var
  I, J, G: Integer;
  S: SystemString;
  Col: TChartColumn;
begin
  SetLength(FGroupNames, 0);
  SetLength(FGroupRow, 0);
  FGroupsReady := False;
  if (FGroupColumn = '') or (AData = nil) or (AData.RowCount = 0) then
    Exit;
  Col := AData.FindColumn(FGroupColumn);
  if Col = nil then
    Exit;

  SetLength(FGroupRow, AData.RowCount);
  for I := 0 to AData.RowCount - 1 do
  begin
    S := ChartColumnText(Col, I);
    if S = '' then
      S := '(none)';
    G := -1;
    for J := 0 to High(FGroupNames) do
      if FGroupNames[J] = S then
      begin
        G := J;
        Break;
      end;
    if G < 0 then
    begin
      G := Length(FGroupNames);
      SetLength(FGroupNames, G + 1);
      FGroupNames[G] := S;
    end;
    FGroupRow[I] := G;
  end;
  FGroupsReady := True;
end;

function TChartScatterSeries.SeriesTypeName: SystemString;
begin
  Result := 'scatter';
end;

procedure TChartScatterSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'outline') then
    FOutline := ChartStrToBoolDef(Value, FOutline)
  else if SameText(ParamName, 'outlinewidth') then
  begin
    V := ChartStrToFloatDef(Value, FOutlineWidth);
    if V >= 0 then
      FOutlineWidth := V;
  end
  else if SameText(ParamName, 'group') or SameText(ParamName, 'colorby') then
  begin
    if not SameText(Value, FGroupColumn) then
    begin
      FGroupColumn := Value;
      FGroupsReady := False;
    end;
  end;
end;

function TChartScatterSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'outline') then
    Result := ChartBoolText(FOutline)
  else if SameText(ParamName, 'outlinewidth') then
    Result := ChartFormatNumber(FOutlineWidth, 3)
  else if SameText(ParamName, 'group') or SameText(ParamName, 'colorby') then
    Result := FGroupColumn
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartScatterSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if not FGroupsReady then
    RefineGroups(AData);
end;

procedure TChartScatterSeries.PrepareTheme(const Theme: TChartTheme);
var
  I: Integer;
begin
  inherited PrepareTheme(Theme);
  SetLength(FGroupColors, Length(FGroupNames));
  for I := 0 to High(FGroupNames) do
    if Theme.PaletteCount > 0 then
      FGroupColors[I] := Theme.Colors[I mod Theme.PaletteCount]
    else
      FGroupColors[I] := Color;
end;

function TChartScatterSeries.LegendItemCount: Integer;
begin
  if FGroupsReady and (Length(FGroupNames) > 0) then
    Result := Length(FGroupNames)
  else
    Result := inherited LegendItemCount;
end;

function TChartScatterSeries.LegendText(const Index: Integer): SystemString;
begin
  if FGroupsReady and (Index >= 0) and (Index < Length(FGroupNames)) then
    Result := FGroupNames[Index]
  else
    Result := inherited LegendText(Index);
end;

function TChartScatterSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if FGroupsReady and (Index >= 0) and (Index < Length(FGroupColors)) then
    Result := FGroupColors[Index]
  else
    Result := inherited LegendColor(Index);
end;

procedure TChartScatterSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Value, Base: Double;
  P: TVec2;
  Border, PointFill: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  if not FGroupsReady then
  begin
    RefineGroups(Ctx.Data);
    { The theme pass normally fills the group colours; a caller that draws
      without one still gets the series colour instead of a black marker. }
    if Length(FGroupColors) <> Length(FGroupNames) then
    begin
      SetLength(FGroupColors, Length(FGroupNames));
      for i := 0 to High(FGroupColors) do
        FGroupColors[i] := Color;
    end;
  end;

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
    begin
      if Stacked then
        Ctx.Stack.Add(EffectiveStackGroup, i, 0);
      Continue;
    end;

    Value := YValue(i);
    Base := 0;
    if Stacked then
    begin
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Value);
      Ctx.Stack.Add(EffectiveStackGroup, i, Value);
      Value := Base + Value;
    end;

    P[0] := Ctx.XAxis.ValueToPixel(XValue(i));
    P[1] := Ctx.YAxis.ValueToPixel(Value);

    if FGroupsReady and (i < Length(FGroupRow)) and (FGroupRow[i] >= 0) and
      (FGroupRow[i] < Length(FGroupColors)) then
      PointFill := FGroupColors[FGroupRow[i]]
    else
      PointFill := Color;
    Border := ChartColorDarken(PointFill, 0.35);

    if FOutline then
      Ctx.Canvas.Marker(P, Marker, MarkerSize, PointFill, Border, FOutlineWidth)
    else
      Ctx.Canvas.Marker(P, Marker, MarkerSize, PointFill, PointFill, 0);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ bubble                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartBubbleSeries.Create;
begin
  inherited Create;
  FSizeColumn := '';
  FMaxRadius := 18.0;
  FMinRadius := 4.0;
  FFillAlpha := 0.55;
  FScaleRoot := True;
  FShowSizeLabels := False;
  FSizeCol := nil;
  FMaxSize := 0;
  FAutoSize := False;
  FAutoSizeAllowed := True;
  Marker := cmsCircle;
end;

function TChartBubbleSeries.SeriesTypeName: SystemString;
begin
  Result := 'bubble';
end;

procedure TChartBubbleSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
var
  R, C: Integer;
  Col: TChartColumn;
  { A column whose name says what it measures is a better default radius than
    the first spare number: a table with revenue, units and a weight column
    should bubble on weight, and a name that mentions size, volume, weight, area
    or a count is the closest thing the header gives us. }
  function NameHintsSize(const AName: SystemString): Boolean;
  const
    Hints: array[0..6] of SystemString =
      ('size', 'vol', 'weight', 'area', 'count', 'qty', 'amount');
  var
    H: Integer;
  begin
    for H := 0 to High(Hints) do
      if Pos(Hints[H], LowerCase(AName)) > 0 then
        Exit(True);
    Result := False;
  end;

  function Acceptable(const ACol: TChartColumn): Boolean;
  begin
    Result := (ACol <> nil) and (ACol.Kind = cckNumber) and
      (not SameText(ACol.Name, XColumn)) and (not SameText(ACol.Name, YColumn));
  end;

begin
  inherited Prepare(AData, ARowCount);
  FSizeCol := nil;
  FMaxSize := 0;
  FAutoSize := False;
  if AData = nil then
    Exit;
  if FSizeColumn = '' then
  begin
    if not FAutoSizeAllowed then
      Exit;
    { No size= was written, so a numeric column that is neither x nor y becomes
      the radius: a three column table then draws as bubbles without the page
      having to name anything. A hinted name wins over column order, because
      "the third column" is an accident of the export while "weight" is a
      promise. autosize=0 turns the whole inference off, which is how a page
      asks for plain dots. }
    for C := 0 to AData.ColumnCount - 1 do
    begin
      Col := AData.Columns[C];
      if Acceptable(Col) and NameHintsSize(Col.Name) then
      begin
        FSizeCol := Col;
        FAutoSize := True;
        Break;
      end;
    end;
    if FSizeCol = nil then
      for C := 0 to AData.ColumnCount - 1 do
      begin
        Col := AData.Columns[C];
        if Acceptable(Col) then
        begin
          FSizeCol := Col;
          FAutoSize := True;
          Break;
        end;
      end;
  end
  else
    FSizeCol := AData.FindColumn(FSizeColumn);
  if FSizeCol <> nil then
    for R := 0 to AData.RowCount - 1 do
      if FSizeCol.HasValue(R) then
        FMaxSize := Math.Max(FMaxSize, Abs(FSizeCol.Numbers[R]));
end;

procedure TChartBubbleSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'size') or SameText(ParamName, 'sizecolumn') then
  begin
    FSizeColumn := Value;
    { 'none' is the explicit way to ask for dots: without it an empty column
      would be read as "infer one", which is the opposite of what a page that
      wants a plain scatter means. }
    if SameText(Value, 'none') or SameText(Value, 'off') or
      SameText(Value, '0') then
    begin
      FSizeColumn := '';
      FAutoSizeAllowed := False;
    end
    else
      FAutoSizeAllowed := True;
    MarkInvalid;
  end
  else if SameText(ParamName, 'autosize') then
  begin
    FAutoSizeAllowed := ChartStrToBoolDef(Value, FAutoSizeAllowed);
    MarkInvalid;
  end
  else if SameText(ParamName, 'maxradius') then
  begin
    V := ChartStrToFloatDef(Value, FMaxRadius);
    if V > 0 then
      FMaxRadius := V;
  end
  else if SameText(ParamName, 'minradius') then
  begin
    V := ChartStrToFloatDef(Value, FMinRadius);
    if V >= 0 then
      FMinRadius := Math.Min(V, FMaxRadius);
  end
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'scale') then
    FScaleRoot := (Value <> '') and (Value[1] in ['s', 'S'])
  else if SameText(ParamName, 'showvalues') or SameText(ParamName, 'showsize') then
    FShowSizeLabels := ChartStrToBoolDef(Value, FShowSizeLabels);
end;

function TChartBubbleSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'size') or SameText(ParamName, 'sizecolumn') then
  begin
    if FAutoSize and (FSizeCol <> nil) then
      Result := FSizeCol.Name
    else
      Result := FSizeColumn;
  end
  else if SameText(ParamName, 'autosize') then
    Result := ChartBoolText(FAutoSize)
  else if SameText(ParamName, 'maxradius') then
    Result := ChartFormatNumber(FMaxRadius, 2)
  else if SameText(ParamName, 'minradius') then
    Result := ChartFormatNumber(FMinRadius, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'scale') then
  begin
    if FScaleRoot then
      Result := 'sqrt'
    else
      Result := 'linear';
  end
  else if SameText(ParamName, 'showvalues') or SameText(ParamName, 'showsize') then
    Result := ChartBoolText(FShowSizeLabels)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartBubbleSeries.RadiusFor(const Size: Double): Double;
var
  T: Double;
begin
  Result := FMinRadius;
  if FMaxSize <= ChartEpsilon then
    Exit;
  T := Abs(Size) / FMaxSize;
  if FScaleRoot then
    { Area, not radius, is what the eye compares: a bubble twice the value has
      to be four times the area and sqrt(2) the radius, otherwise the biggest
      value dominates a slide. }
    T := Sqrt(T);
  T := EnsureRange(T, 0.0, 1.0);
  Result := FMinRadius + (FMaxRadius - FMinRadius) * T;
end;

procedure TChartBubbleSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Value, Sz, R: Double;
  P: TVec2;
  Fill, Border: TDEColor;
  SizeText: SystemString;
begin
  Count := Ctx.Data.RowCount;
  { The size column is re-read here so a table edited between two renders moves
    the bubbles without a second Prepare. }
  if FSizeCol = nil then
    FSizeCol := Ctx.Data.FindColumn(FSizeColumn);
  if (FSizeCol <> nil) and (FMaxSize <= ChartEpsilon) then
    for i := 0 to Count - 1 do
      if FSizeCol.HasValue(i) then
        FMaxSize := Math.Max(FMaxSize, Abs(FSizeCol.Numbers[i]));
  if FMaxSize <= ChartEpsilon then
    FMaxSize := 1;

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Value := YValue(i);
    P[0] := Ctx.XAxis.ValueToPixel(XValue(i));
    P[1] := Ctx.YAxis.ValueToPixel(Value);

    Sz := 0;
    if (FSizeCol <> nil) and FSizeCol.HasValue(i) then
      Sz := FSizeCol.Numbers[i];
    R := RadiusFor(Sz);

    Fill := ChartColorAlpha(Color, FFillAlpha);
    Border := ChartColorDarken(Color, 0.30);
    Ctx.Canvas.Circle(P, R, R, Fill, 0, True, 24);
    Ctx.Canvas.Circle(P, R, R, Border, 1.0, False, 24);

    if FShowSizeLabels and (R >= 10) then
    begin
      SizeText := ChartFormatNumber(Sz, 0);
      Ctx.Canvas.Text(ChartVec(P[0], P[1]), SizeText, Ctx.Theme.TickFontSize,
        ChartContrastColor(Color, Ctx.Theme.TextColor), ctaCenter, ctbMiddle);
    end;
  end;
end;

initialization
  RegisterChartSeries('scatter', TChartScatterSeries);
  RegisterChartSeries('bubble', TChartBubbleSeries);

end.
