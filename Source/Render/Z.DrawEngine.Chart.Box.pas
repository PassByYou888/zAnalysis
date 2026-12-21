{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Box                                                  * }
{ * Box-and-whisker plot for one numeric column grouped by a category column. * }
{ *                                                                           * }
{ * Registered as 'box'. X column = group label (text or numeric), Y column = * }
{ * samples. Every row contributes one sample; quartiles use linear            * }
{ * interpolation (the same definition as numpy's default percentile), and    * }
{ * whiskers use the Tukey 1.5*IQR rule unless whisker=minmax is requested.    * }
{ *                                                                           * }
{ * Parameters:                                                               * }
{ *   boxwidth=<0..1>       box width as a fraction of the category band       * }
{ *   capwidth=<0..1>       whisker cap width, fraction of the box width       * }
{ *   whisker=1.5|minmax    whisker rule                                      * }
{ *   showoutliers=true     draw points outside the whiskers                   * }
{ *   showmean=true         draw a diamond at the arithmetic mean              * }
{ *   fillalpha=<0..1>      box fill opacity                                   * }
{ *                                                                           * }
{ * The series publishes its category labels through ProvidesCategories, so a  * }
{ * chart does not turn every raw sample row into an axis tick.                * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Box;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartBoxGroup = record
    Key: SystemString;
    Values: array of Double;
    Q1: Double;
    Median: Double;
    Q3: Double;
    WhiskLow: Double;
    WhiskHigh: Double;
    Mean: Double;
    Outliers: array of Double;
  end;
  TChartBoxGroups = array of TChartBoxGroup;

  TChartBoxSeries = class(TChartSeries)
  private
    FGroups: TChartBoxGroups;
    FPalette: TArrayTDEColor;
    FBoxWidth: Double;
    FCapWidth: Double;
    FWhiskerFactor: Double;
    FWhiskerMinMax: Boolean;
    FShowOutliers: Boolean;
    FShowMean: Boolean;
    FFillAlpha: Double;
    function FindGroup(const Key: SystemString): Integer;
    function GetGroupCount: Integer;
    procedure SortValues(var Values: array of Double);
    procedure ComputeStats;
    function GroupColor(const Index: Integer): TDEColor;
    function BoxRectPixels(const Ctx: TChartDrawContext; const Index: Integer;
      out CenterX, HalfPix, CapPix: Double): Boolean;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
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

    property GroupCount: Integer read GetGroupCount;
  end;

implementation

function TChartBoxSeries.GetGroupCount: Integer;
begin
  Result := Length(FGroups);
end;

constructor TChartBoxSeries.Create;
begin
  inherited Create;
  FBoxWidth := 0.62;
  FCapWidth := 0.5;
  FWhiskerFactor := 1.5;
  FWhiskerMinMax := False;
  FShowOutliers := True;
  FShowMean := True;
  FFillAlpha := 0.22;
  SetLength(FGroups, 0);
  SetLength(FPalette, 0);
end;

function TChartBoxSeries.SeriesTypeName: SystemString;
begin
  Result := 'box';
end;

function TChartBoxSeries.FindGroup(const Key: SystemString): Integer;
var
  i: Integer;
begin
  for i := 0 to High(FGroups) do
    if SameText(FGroups[i].Key, Key) then
      Exit(i);
  Result := -1;
end;

procedure TChartBoxSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
var
  i, G: Integer;
  Key: SystemString;
begin
  inherited Prepare(AData, ARowCount);
  SetLength(FGroups, 0);
  if not Valid then
    Exit;

  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if XColumnRef = nil then
      Key := Name
    else if XColumnRef.Kind = cckText then
    begin
      Key := Trim(XColumnRef.Texts[i]);
      if Key = '' then
        Key := '(blank)';
    end
    else
    begin
      { A missing numeric label cannot identify a group; dropping the sample
        is honest, whereas formatting NaN as 'n/a' would create a fake box. }
      if (not XColumnRef.HasValue(i)) or Math.IsNan(XColumnRef.Numbers[i]) or
        Math.IsInfinite(XColumnRef.Numbers[i]) then
        Continue;
      Key := ChartFormatNumber(XColumnRef.Numbers[i], 3);
    end;

    G := FindGroup(Key);
    if G < 0 then
    begin
      G := Length(FGroups);
      SetLength(FGroups, G + 1);
      FGroups[G].Key := Key;
      SetLength(FGroups[G].Values, 0);
      SetLength(FGroups[G].Outliers, 0);
    end;
    SetLength(FGroups[G].Values, Length(FGroups[G].Values) + 1);
    FGroups[G].Values[High(FGroups[G].Values)] := YValue(i);
  end;

  if Length(FGroups) = 0 then
  begin
    MarkInvalid;
    Exit;
  end;
  ComputeStats;
end;

procedure TChartBoxSeries.SortValues(var Values: array of Double);
var
  i, j: Integer;
  T: Double;
begin
  for i := 1 to High(Values) do
  begin
    T := Values[i];
    j := i - 1;
    while (j >= 0) and (Values[j] > T) do
    begin
      Values[j + 1] := Values[j];
      Dec(j);
    end;
    Values[j + 1] := T;
  end;
end;

{ Linear-interpolated percentile, p in [0,1]. }
function BoxPercentile(const Sorted: array of Double; const P: Double): Double;
var
  Pos, Frac: Double;
  Lo, Hi: Integer;
begin
  if Length(Sorted) = 0 then
    Exit(0);
  if Length(Sorted) = 1 then
    Exit(Sorted[0]);
  Pos := Math.Max(0, Math.Min(1, P)) * (Length(Sorted) - 1);
  Lo := Floor(Pos);
  Hi := Ceil(Pos);
  Frac := Pos - Lo;
  Result := Sorted[Lo] * (1 - Frac) + Sorted[Hi] * Frac;
end;

procedure TChartBoxSeries.ComputeStats;
var
  i, j, N: Integer;
  LowFence, HighFence, IQR, Sum, V: Double;
begin
  for i := 0 to High(FGroups) do
  begin
    SortValues(FGroups[i].Values);
    N := Length(FGroups[i].Values);
    FGroups[i].Q1 := BoxPercentile(FGroups[i].Values, 0.25);
    FGroups[i].Median := BoxPercentile(FGroups[i].Values, 0.50);
    FGroups[i].Q3 := BoxPercentile(FGroups[i].Values, 0.75);
    Sum := 0;
    for j := 0 to N - 1 do
      Sum := Sum + FGroups[i].Values[j];
    if N > 0 then
      FGroups[i].Mean := Sum / N
    else
      FGroups[i].Mean := 0;

    SetLength(FGroups[i].Outliers, 0);
    if FWhiskerMinMax then
    begin
      FGroups[i].WhiskLow := FGroups[i].Values[0];
      FGroups[i].WhiskHigh := FGroups[i].Values[N - 1];
      Continue;
    end;

    IQR := FGroups[i].Q3 - FGroups[i].Q1;
    LowFence := FGroups[i].Q1 - FWhiskerFactor * IQR;
    HighFence := FGroups[i].Q3 + FWhiskerFactor * IQR;
    FGroups[i].WhiskLow := FGroups[i].Values[0];
    FGroups[i].WhiskHigh := FGroups[i].Values[N - 1];
    for j := 0 to N - 1 do
    begin
      V := FGroups[i].Values[j];
      if V >= LowFence then
      begin
        FGroups[i].WhiskLow := V;
        Break;
      end;
    end;
    for j := N - 1 downto 0 do
    begin
      V := FGroups[i].Values[j];
      if V <= HighFence then
      begin
        FGroups[i].WhiskHigh := V;
        Break;
      end;
    end;
    for j := 0 to N - 1 do
    begin
      V := FGroups[i].Values[j];
      if (V < LowFence) or (V > HighFence) then
      begin
        SetLength(FGroups[i].Outliers, Length(FGroups[i].Outliers) + 1);
        FGroups[i].Outliers[High(FGroups[i].Outliers)] := V;
      end;
    end;
  end;
end;

procedure TChartBoxSeries.PrepareTheme(const Theme: TChartTheme);
begin
  FPalette := Copy(Theme.Palette, 0, Length(Theme.Palette));
end;

function TChartBoxSeries.UsesCategoryAxis: Boolean;
begin
  Result := False;
end;

function TChartBoxSeries.ProvidesCategories(const ADirection: TChartAxisDirection): Boolean;
begin
  Result := (ADirection = cadHorizontal) and (Length(FGroups) > 0);
end;

function TChartBoxSeries.ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer;
begin
  if ADirection = cadHorizontal then
    Result := Length(FGroups)
  else
    Result := 0;
end;

function TChartBoxSeries.ProvidedCategoryText(const ADirection: TChartAxisDirection;
  const Index: Integer): SystemString;
begin
  if (ADirection = cadHorizontal) and (Index >= 0) and (Index < Length(FGroups)) then
    Result := FGroups[Index].Key
  else
    Result := '';
end;

procedure TChartBoxSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'boxwidth') then
    FBoxWidth := Math.Max(0.05, Math.Min(1.0, ChartStrToFloatDef(Value, FBoxWidth)))
  else if SameText(ParamName, 'capwidth') then
    FCapWidth := Math.Max(0, Math.Min(1.0, ChartStrToFloatDef(Value, FCapWidth)))
  else if SameText(ParamName, 'whisker') then
  begin
    if SameText(Trim(Value), 'minmax') then
      FWhiskerMinMax := True
    else
    begin
      FWhiskerMinMax := False;
      FWhiskerFactor := Math.Max(0, ChartStrToFloatDef(Value, FWhiskerFactor));
    end;
  end
  else if SameText(ParamName, 'showoutliers') then
    FShowOutliers := ChartStrToBoolDef(Value, FShowOutliers)
  else if SameText(ParamName, 'showmean') then
    FShowMean := ChartStrToBoolDef(Value, FShowMean)
  else if SameText(ParamName, 'fillalpha') then
    FFillAlpha := Math.Max(0, Math.Min(1, ChartStrToFloatDef(Value, FFillAlpha)));
end;

function TChartBoxSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'boxwidth') then
    Result := ChartFormatNumber(FBoxWidth, 3)
  else if SameText(ParamName, 'capwidth') then
    Result := ChartFormatNumber(FCapWidth, 3)
  else if SameText(ParamName, 'whisker') then
  begin
    if FWhiskerMinMax then
      Result := 'minmax'
    else
      Result := ChartFormatNumber(FWhiskerFactor, 3);
  end
  else if SameText(ParamName, 'showoutliers') then
    Result := ChartBoolText(FShowOutliers)
  else if SameText(ParamName, 'showmean') then
    Result := ChartBoolText(FShowMean)
  else if SameText(ParamName, 'fillalpha') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartBoxSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i, j: Integer;
begin
  if not Valid then
    Exit;
  for i := 0 to High(FGroups) do
  begin
    XRange.Include(i);
    YRange.Include(FGroups[i].WhiskLow);
    YRange.Include(FGroups[i].WhiskHigh);
    for j := 0 to High(FGroups[i].Outliers) do
      YRange.Include(FGroups[i].Outliers[j]);
  end;
end;

function TChartBoxSeries.GroupColor(const Index: Integer): TDEColor;
begin
  if (Length(FGroups) = 1) or ColorExplicit or (Length(FPalette) = 0) then
    Result := Color
  else
    Result := FPalette[Index mod Length(FPalette)];
end;

function TChartBoxSeries.BoxRectPixels(const Ctx: TChartDrawContext;
  const Index: Integer; out CenterX, HalfPix, CapPix: Double): Boolean;
var
  L, R: Double;
begin
  CenterX := Ctx.XAxis.ValueToPixel(Index);
  L := Ctx.XAxis.ValueToPixel(Index - FBoxWidth * 0.5);
  R := Ctx.XAxis.ValueToPixel(Index + FBoxWidth * 0.5);
  HalfPix := Abs(R - L) * 0.5;
  CapPix := HalfPix * FCapWidth;
  Result := HalfPix > 0.5;
end;

procedure TChartBoxSeries.Draw(const Ctx: TChartDrawContext);
var
  i, j: Integer;
  CenterX, HalfPix, CapPix: Double;
  Col, LineCol: TDEColor;
  Top, Bottom, MedianPix, LowPix, HighPix, MeanPix: Double;
  BoxR: TRectV2;
  Pt: TVec2;
begin
  for i := 0 to High(FGroups) do
  begin
    if not BoxRectPixels(Ctx, i, CenterX, HalfPix, CapPix) then
      Continue;
    Col := GroupColor(i);
    LineCol := Col;
    Top := Ctx.YAxis.ValueToPixel(FGroups[i].Q3);
    Bottom := Ctx.YAxis.ValueToPixel(FGroups[i].Q1);
    LowPix := Ctx.YAxis.ValueToPixel(FGroups[i].WhiskLow);
    HighPix := Ctx.YAxis.ValueToPixel(FGroups[i].WhiskHigh);
    MedianPix := Ctx.YAxis.ValueToPixel(FGroups[i].Median);

    { Whiskers first so the box covers their junction. }
    Ctx.Canvas.Line(ChartVec(CenterX, Bottom), ChartVec(CenterX, LowPix), LineCol, 1.2);
    Ctx.Canvas.Line(ChartVec(CenterX, Top), ChartVec(CenterX, HighPix), LineCol, 1.2);
    if CapPix > 0.5 then
    begin
      Ctx.Canvas.Line(ChartVec(CenterX - CapPix, LowPix),
        ChartVec(CenterX + CapPix, LowPix), LineCol, 1.2);
      Ctx.Canvas.Line(ChartVec(CenterX - CapPix, HighPix),
        ChartVec(CenterX + CapPix, HighPix), LineCol, 1.2);
    end;

    BoxR := ChartRect(CenterX - HalfPix, Top, CenterX + HalfPix, Bottom);
    Ctx.Canvas.FillRectangle(BoxR, ChartColorAlpha(Col, FFillAlpha));
    Ctx.Canvas.Rectangle(BoxR, LineCol, 1.4);

    Ctx.Canvas.Line(ChartVec(BoxR[0, 0], MedianPix),
      ChartVec(BoxR[1, 0], MedianPix), ChartContrastColor(Col, Ctx.Theme.TextColor), 2.0);

    if FShowOutliers then
      for j := 0 to High(FGroups[i].Outliers) do
      begin
        Pt := ChartVec(CenterX, Ctx.YAxis.ValueToPixel(FGroups[i].Outliers[j]));
        Ctx.Canvas.Marker(Pt, cmsCircle, 3.2, Col, Col, 0);
      end;

    if FShowMean then
    begin
      MeanPix := Ctx.YAxis.ValueToPixel(FGroups[i].Mean);
      Pt := ChartVec(CenterX, MeanPix);
      Ctx.Canvas.Marker(Pt, cmsDiamond, 4.0,
        ChartContrastColor(Col, Ctx.Theme.PlotBackground), LineCol, 1.0);
    end;
  end;
end;

function TChartBoxSeries.LegendItemCount: Integer;
begin
  if Length(FGroups) > 1 then
    Result := Length(FGroups)
  else
    Result := 1;
end;

function TChartBoxSeries.LegendText(const Index: Integer): SystemString;
begin
  if Length(FGroups) > 1 then
  begin
    if (Index >= 0) and (Index < Length(FGroups)) then
      Result := FGroups[Index].Key
    else
      Result := '';
  end
  else
    Result := inherited LegendText(Index);
end;

function TChartBoxSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if Length(FGroups) > 1 then
    Result := GroupColor(Index)
  else
    Result := inherited LegendColor(Index);
end;

initialization
  RegisterChartSeries('box', TChartBoxSeries);

end.
