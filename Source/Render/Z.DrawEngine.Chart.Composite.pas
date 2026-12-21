{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Composite                                              * }
{ * Composite flat chart types driven by the value axes.                      * }
{ *                                                                           * }
{ * waterfall   a cumulative bridge with connectors and value labels            * }
{ * dumbbell    two markers per category (low/high columns) joined by a line    * }
{ * bullet      a value bar with a target marker and qualitative bands          * }
{ * violin      a kernel density shape per category                             * }
{ * beeswarm    per-category samples spread on a deterministic swarm            * }
{ * hexbin      a hexagonal density map of two numeric columns                  * }
{ * rangearea   a band between a low and a high column, with the y line inside    * }
{ * slope       two columns of one measure, joined item by item                   * }
{ *                                                                           * }
{ * These types keep the normal axis machinery: the X column is the category,   * }
{ * the Y column the primary value; extra columns are named by parameters.      * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Composite;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Depth3D;

type
  TChartCompositeGroup = record
    Name: SystemString;
    Values: array of Double;
  end;
  TChartCompositeGroupArray = array of TChartCompositeGroup;

  TChartWaterfallSeries = class(TChartSeries)
  private
    FDownColor: TDEColor;
    FShowValues: Boolean;
    FBarWidth: Double;
    FValueFontSize: Double;
    FMinLabelHeight: Double;
    FConnectorColor: TDEColor;
    function BandHalfWidth(const Ctx: TChartDrawContext; const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    function IsBarLike: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartDumbbellSeries = class(TChartSeries)
  private
    FHighColumn: SystemString;
    FStartColor: TDEColor;
    FEndColor: TDEColor;
    FConnectColor: TDEColor;
    FConnectWidth: Double;
    FShowValues: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartBulletSeries = class(TChartSeries)
  private
    FTargetColumn: SystemString;
    FTargetColor: TDEColor;
    FMaxValue: Double;
    FBand1: Double;
    FBand2: Double;
    FBarWidth: Double;
    FShowValues: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    function IsBarLike: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { Base for per-category sample charts: several rows share one category, so the
    axis must show the distinct category names instead of one label per row. }
  TChartGroupedSeries = class(TChartSeries)
  protected
    FGroupNames: TChartStringArray;
    procedure BuildGroupNames(const AData: TChartDataTable; const ARowCount: Integer);
  public
    function UsesCategoryAxis: Boolean; override;
    function ProvidesCategories(const ADirection: TChartAxisDirection): Boolean; override;
    function ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer; override;
    function ProvidedCategoryText(const ADirection: TChartAxisDirection;
      const Index: Integer): SystemString; override;
  end;

  TChartViolinSeries = class(TChartGroupedSeries)
  private
    FWidth: Double;
    FBandwidth: Double;
    FFillAlpha: Double;
    FShowMedian: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartBeeswarmSeries = class(TChartGroupedSeries)
  private
    FFillAlpha: Double;
    FShowMedian: Boolean;
    FShowLabels: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartHexbinSeries = class(TChartSeries)
  private
    FBinsX: Integer;
    FBinsY: Integer;
    FFillAlpha: Double;
    FShowCount: Boolean;
    FLowColor: TDEColor;
    FHighColor: TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'rangearea' is the band a forecast slide always wants: two columns hold the
    low and the high edge of a range and the series fills the space between them.
    The y column, when the script names one, is drawn as a line inside the band,
    so a median with a range is one window instead of three. }
  TChartRangeAreaSeries = class(TChartSeries)
  private
    FLowColumn: SystemString;
    FHighColumn: SystemString;
    FLowCol: TChartColumn;
    FHighCol: TChartColumn;
    FFillAlpha: Double;
    FShowEdge: Boolean;
    FEdgeWidth: Double;
    FShowMid: Boolean;
    function LowOf(const Row: Integer): Double;
    function HighOf(const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'slope' is the two-column before/after chart every review slide uses: the
    x column names the item, y is the start value and to= the end value, and one
    line per item shows the move. The axes are drawn by the series itself, so a
    slope needs no tick labels and stays readable in a short card. }
  TChartSlopeSeries = class(TChartSeries)
  private
    FToColumn: SystemString;
    FToCol: TChartColumn;
    FRiseColor: TDEColor;
    FFallColor: TDEColor;
    FShowValues: Boolean;
    FShowGrid: Boolean;
    FValueFontSize: Double;
    function ToOf(const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

{ Groups rows by the text of GroupCol; a numeric or missing group column yields
  one group per row, which keeps the chart honest instead of inventing bins. }
procedure ChartCompositeGroups(const GroupCol, ValueCol: TChartColumn;
  const Rows: Integer; out Groups: TChartCompositeGroupArray);
function ChartCompositeMedian(const Values: array of Double): Double;

implementation

procedure ChartCompositeGroups(const GroupCol, ValueCol: TChartColumn;
  const Rows: Integer; out Groups: TChartCompositeGroupArray);
var
  i, j, N, Sel: Integer;
  Key: SystemString;
  Found: Boolean;
begin
  SetLength(Groups, 0);
  if (ValueCol = nil) or (Rows <= 0) then
    Exit;

  for i := 0 to Rows - 1 do
  begin
    if not ValueCol.HasValue(i) then
      Continue;
    if (GroupCol <> nil) and (GroupCol.Kind = cckText) and
      (ChartColumnText(GroupCol, i) <> '') then
      Key := ChartColumnText(GroupCol, i)
    else
      Key := '#' + IntToStr(i);
    Sel := -1;
    for j := 0 to High(Groups) do
      if Groups[j].Name = Key then
      begin
        Sel := j;
        Break;
      end;
    if Sel < 0 then
    begin
      N := Length(Groups);
      SetLength(Groups, N + 1);
      Groups[N].Name := Key;
      Sel := N;
    end;
    N := Length(Groups[Sel].Values);
    SetLength(Groups[Sel].Values, N + 1);
    Groups[Sel].Values[N] := ValueCol.Numbers[i];
  end;
end;

function ChartCompositeMedian(const Values: array of Double): Double;
var
  Tmp: array of Double;
  i, j: Integer;
  V: Double;
begin
  Result := 0;
  if Length(Values) = 0 then
    Exit;
  SetLength(Tmp, Length(Values));
  for i := 0 to High(Values) do
    Tmp[i] := Values[i];
  for i := 1 to High(Tmp) do
  begin
    V := Tmp[i];
    j := i - 1;
    while (j >= 0) and (Tmp[j] > V) do
    begin
      Tmp[j + 1] := Tmp[j];
      Dec(j);
    end;
    Tmp[j + 1] := V;
  end;
  if Length(Tmp) mod 2 = 1 then
    Result := Tmp[Length(Tmp) div 2]
  else
    Result := (Tmp[Length(Tmp) div 2 - 1] + Tmp[Length(Tmp) div 2]) * 0.5;
end;

{ ---------------------------------------------------------------------------- }
{ waterfall                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartWaterfallSeries.Create;
begin
  inherited Create;
  FDownColor := ChartColorHex('#F26D78');
  FShowValues := True;
  FBarWidth := 0.62;
  FValueFontSize := 0;
  FMinLabelHeight := 16;
  FConnectorColor := ChartColorHex('#7D8796');
  Marker := cmsNone;
end;

function TChartWaterfallSeries.SeriesTypeName: SystemString;
begin
  Result := 'waterfall';
end;

function TChartWaterfallSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartWaterfallSeries.IsBarLike: Boolean;
begin
  Result := True;
end;

procedure TChartWaterfallSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  Run: Double;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if (AData = nil) or (YColumnRef = nil) then
    Exit;
  { A bridge is measured from the running total, so every intermediate stop
    belongs to the axis range, not only the raw step values. }
  Run := 0;
  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Run := Run + YValue(i);
    YRange.Include(Run);
  end;
end;

procedure TChartWaterfallSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'downcolor') then
    FDownColor := ChartStrToColorDef(Value, FDownColor)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'barwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'valuefontsize') then
    FValueFontSize := ChartStrToFloatDef(Value, FValueFontSize)
  else if SameText(ParamName, 'minlabelheight') then
    FMinLabelHeight := Math.Max(0, ChartStrToFloatDef(Value, FMinLabelHeight))
  else if SameText(ParamName, 'connectorcolor') then
    FConnectorColor := ChartStrToColorDef(Value, FConnectorColor);
end;

function TChartWaterfallSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'downcolor') then
    Result := ChartColorToHex(FDownColor)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'valuefontsize') then
    Result := ChartFormatNumber(FValueFontSize, 2)
  else if SameText(ParamName, 'minlabelheight') then
    Result := ChartFormatNumber(FMinLabelHeight, 2)
  else if SameText(ParamName, 'connectorcolor') then
    Result := ChartColorToHex(FConnectorColor)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartWaterfallSeries.BandHalfWidth(const Ctx: TChartDrawContext;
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

procedure TChartWaterfallSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Delta, Running, X, Half, X0, X1, Y0, Y1, T: Double;
  PrevRight: TVec2;
  HasPrev: Boolean;
  R: TRectV2;
  Fill, Border: TDEColor;
  Size: Double;
  Txt: SystemString;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  Running := 0;
  HasPrev := False;
  PrevRight := ChartVec(0, 0);
  if FValueFontSize > 0 then
    Size := FValueFontSize
  else
    Size := Ctx.Theme.TickFontSize * 0.95;

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Delta := YValue(i);
    X := XValue(i);
    Half := BandHalfWidth(Ctx, i);
    X0 := Ctx.XAxis.ValueToPixel(X - Half + (Half * 2) / Slots * Slot);
    X1 := Ctx.XAxis.ValueToPixel(X - Half + (Half * 2) / Slots * (Slot + 1));
    X := (X0 + X1) * 0.5;
    Half := (X1 - X0) * FBarWidth * 0.5;
    X0 := X - Half;
    X1 := X + Half;

    Y0 := Ctx.YAxis.ValueToPixel(Running);
    Y1 := Ctx.YAxis.ValueToPixel(Running + Delta);
    if Y0 > Y1 then
    begin
      T := Y0; Y0 := Y1; Y1 := T;
    end;
    if Y1 - Y0 < 1 then
      Y1 := Y0 + 1;

    if Delta >= 0 then
      Fill := Color
    else
      Fill := FDownColor;
    Border := ChartColorDarken(Fill, 0.28);

    R := ChartRect(X0, Y0, X1, Y1);
    Ctx.Canvas.FillRectangle(R, Fill);
    Ctx.Canvas.Rectangle(R, Border, 0.9);

    if HasPrev then
    begin
      { The connector runs from the previous end level to the next start level,
        which is what makes a bridge chart readable without labels. }
      Ctx.Canvas.DashedLine(PrevRight, ChartVec(X0, Ctx.YAxis.ValueToPixel(Running)),
        FConnectorColor, 1.0, 5, 4);
    end;
    PrevRight := ChartVec(X1, Ctx.YAxis.ValueToPixel(Running + Delta));
    HasPrev := True;

    if FShowValues then
    begin
      { A label needs room: on an eighteen-pixel card the numbers of twelve
        steps overlap into one grey smear, which reads as damage rather than
        data. minlabelheight=0 turns the rule off. }
      if (FMinLabelHeight <= 0) or ((X1 - X0) >= FMinLabelHeight) then
      begin
        Txt := ChartFormatNumber(Delta, 1);
        Ctx.Canvas.Text(ChartVec((X0 + X1) * 0.5, Y0 - 2), Txt, Size,
          Ctx.Theme.TickLabelColor, ctaCenter, ctbBottom);
      end;
    end;

    Running := Running + Delta;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ dumbbell                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartDumbbellSeries.Create;
begin
  inherited Create;
  FHighColumn := '';
  FStartColor := ChartColorHex('#55D6A1');
  FEndColor := ChartColorHex('#FFB04C');
  FConnectColor := ChartColorHex('#6B7788');
  FConnectWidth := 2.4;
  FShowValues := True;
  MarkerSize := 5.0;
  Marker := cmsNone;
end;

function TChartDumbbellSeries.SeriesTypeName: SystemString;
begin
  Result := 'dumbbell';
end;

function TChartDumbbellSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartDumbbellSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if not Valid then
    Exit;
  { The high column carries the second end of every pair; without it the
    series has nothing to draw and must report the data error. }
  if ChartFindColumn(AData, FHighColumn) = nil then
    MarkInvalid;
end;

procedure TChartDumbbellSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  HighCol: TChartColumn;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if (AData = nil) or (Trim(FHighColumn) = '') then
    Exit;
  { Both ends of every pair must fit the axis, otherwise the high endpoint is
    clipped away and the chart silently loses half of its data. }
  HighCol := ChartFindColumn(AData, FHighColumn);
  if HighCol = nil then
    Exit;
  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    YRange.Include(ChartColumnNumber(HighCol, i, 0));
  end;
end;

procedure TChartDumbbellSeries.SetParam(const ParamName, Value: SystemString);begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'high') or SameText(ParamName, 'highcolumn') then
    FHighColumn := Value
  else if SameText(ParamName, 'startcolor') then
    FStartColor := ChartStrToColorDef(Value, FStartColor)
  else if SameText(ParamName, 'endcolor') then
    FEndColor := ChartStrToColorDef(Value, FEndColor)
  else if SameText(ParamName, 'connectcolor') then
    FConnectColor := ChartStrToColorDef(Value, FConnectColor)
  else if SameText(ParamName, 'connectwidth') then
    FConnectWidth := ChartStrToFloatDef(Value, FConnectWidth)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues);
end;

function TChartDumbbellSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'high') then
    Result := FHighColumn
  else if SameText(ParamName, 'startcolor') then
    Result := ChartColorToHex(FStartColor)
  else if SameText(ParamName, 'endcolor') then
    Result := ChartColorToHex(FEndColor)
  else if SameText(ParamName, 'connectcolor') then
    Result := ChartColorToHex(FConnectColor)
  else if SameText(ParamName, 'connectwidth') then
    Result := ChartFormatNumber(FConnectWidth, 3)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartDumbbellSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  LowV, HighV: Double;
  X, YLow, YHigh: Double;
  HighCol: TChartColumn;
  Size: Double;
begin
  HighCol := ChartFindColumn(Ctx.Data, FHighColumn);
  if HighCol = nil then
    Exit;
  Count := Ctx.Data.RowCount;
  Size := Ctx.Theme.TickFontSize * 0.95;

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    LowV := YValue(i);
    HighV := ChartColumnNumber(HighCol, i, 0);
    X := Ctx.XAxis.ValueToPixel(XValue(i));

    { Each endpoint keeps its own pixel: YLow is the pixel of the low value and
      YHigh the pixel of the high value, whatever the axis direction. Swapping
      them by pixel order used to invert the whole row on a normal upward axis,
      which put the low-value marker above the high-value one and printed the
      two value captions against the wrong dots. }
    YLow := Ctx.YAxis.ValueToPixel(LowV);
    YHigh := Ctx.YAxis.ValueToPixel(HighV);

    Ctx.Canvas.Line(ChartVec(X, YLow), ChartVec(X, YHigh),
      ChartColorAlpha(FConnectColor, 0.95), FConnectWidth);
    Ctx.Canvas.Marker(ChartVec(X, YLow), cmsCircle, MarkerSize,
      FStartColor, ChartColorDarken(FStartColor, 0.35), 1.0);
    Ctx.Canvas.Marker(ChartVec(X, YHigh), cmsCircle, MarkerSize,
      FEndColor, ChartColorDarken(FEndColor, 0.35), 1.0);

    if FShowValues then
    begin
      Ctx.Canvas.Text(ChartVec(X + MarkerSize + 3, YHigh),
        ChartFormatNumber(HighV, 1), Size, Ctx.Theme.TickLabelColor, ctaLeft, ctbMiddle);
      Ctx.Canvas.Text(ChartVec(X + MarkerSize + 3, YLow),
        ChartFormatNumber(LowV, 1), Size, Ctx.Theme.SubtitleColor, ctaLeft, ctbMiddle);
    end;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ bullet                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartBulletSeries.Create;
begin
  inherited Create;
  FTargetColumn := '';
  FTargetColor := ChartColorHex('#FFB04C');
  FMaxValue := 0;
  FBand1 := 0;
  FBand2 := 0;
  FBarWidth := 0.42;
  FShowValues := True;
  Marker := cmsNone;
end;

function TChartBulletSeries.SeriesTypeName: SystemString;
begin
  Result := 'bullet';
end;

function TChartBulletSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartBulletSeries.IsBarLike: Boolean;
begin
  Result := True;
end;

procedure TChartBulletSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  TargetCol: TChartColumn;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if AData = nil then
    Exit;
  { The target tick and the upper band are references, not data points, but
    they still have to fit inside the axis before they can be drawn. }
  if FBand2 > 0 then
    YRange.Include(FBand2);
  TargetCol := ChartFindColumn(AData, FTargetColumn);
  if TargetCol <> nil then
    for i := 0 to AData.RowCount - 1 do
      if HasSample(i) then
        YRange.Include(ChartColumnNumber(TargetCol, i, 0));
end;

procedure TChartBulletSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'target') then
    FTargetColumn := Value
  else if SameText(ParamName, 'targetcolor') then
    FTargetColor := ChartStrToColorDef(Value, FTargetColor)
  else if SameText(ParamName, 'max') then
    FMaxValue := ChartStrToFloatDef(Value, FMaxValue)
  else if SameText(ParamName, 'band1') then
    FBand1 := ChartStrToFloatDef(Value, FBand1)
  else if SameText(ParamName, 'band2') then
    FBand2 := ChartStrToFloatDef(Value, FBand2)
  else if SameText(ParamName, 'barwidth') then
    FBarWidth := EnsureRange(ChartStrToFloatDef(Value, FBarWidth), 0.05, 1.0)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues);
end;

function TChartBulletSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'target') then
    Result := FTargetColumn
  else if SameText(ParamName, 'targetcolor') then
    Result := ChartColorToHex(FTargetColor)
  else if SameText(ParamName, 'max') then
    Result := ChartFormatNumber(FMaxValue, 3)
  else if SameText(ParamName, 'band1') then
    Result := ChartFormatNumber(FBand1, 3)
  else if SameText(ParamName, 'band2') then
    Result := ChartFormatNumber(FBand2, 3)
  else if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartBulletSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  V, Target, MaxV, X, Half, X0, X1, YTop, YZero, T: Double;
  TargetCol: TChartColumn;
  Track, Band1Fill, Band2Fill: TDEColor;
  Size: Double;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  TargetCol := ChartFindColumn(Ctx.Data, FTargetColumn);

  { No explicit maximum: use the largest of the bars, the target and the upper
    band so the bullet keeps its reference frame. }
  MaxV := FMaxValue;
  if MaxV <= 0 then
  begin
    MaxV := FBand2;
    for i := 0 to Count - 1 do
    begin
      if HasSample(i) and (YValue(i) > MaxV) then
        MaxV := YValue(i);
      if (TargetCol <> nil) and (ChartColumnNumber(TargetCol, i, 0) > MaxV) then
        MaxV := ChartColumnNumber(TargetCol, i, 0);
    end;
  end;
  if MaxV <= ChartEpsilon then
    MaxV := 1;

  { The three qualitative steps are the whole point of a bullet chart. Grid
    colour is too close to the plot surface to read at any alpha, so the steps
    are tinted from the text ink instead: they lighten a dark surface and shade
    a light one, and the three stacked levels stay distinguishable. }
  Track := ChartColorAlpha(Ctx.Theme.TextColor, 0.06);
  Band1Fill := ChartColorAlpha(Ctx.Theme.TextColor, 0.05);
  Band2Fill := ChartColorAlpha(Ctx.Theme.TextColor, 0.11);
  Size := Ctx.Theme.TickFontSize * 0.95;
  YZero := Ctx.YAxis.ValueToPixel(0);
  YTop := Ctx.YAxis.ValueToPixel(MaxV);

  { Band edges are measured from the baseline; Y coordinates grow downwards,
    so every rectangle must be normalised before it is filled. }
  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    V := YValue(i);
    X := Ctx.XAxis.ValueToPixel(XValue(i));
    Half := ChartRectWidth(Ctx.PlotRect) / Math.Max(1, Ctx.Data.RowCount) * 0.34;
    if Half <= 0 then
      Half := 26;
    X0 := X - Half + Half * 2 / Slots * Slot;
    X1 := X0 + Half * 2 / Slots;

    Ctx.Canvas.FillRectangle(ChartRect(X0, Math.Min(YTop, YZero), X1, Math.Max(YTop, YZero)),
      Band1Fill);
    if FBand2 > 0 then
    begin
      T := Ctx.YAxis.ValueToPixel(FBand2);
      Ctx.Canvas.FillRectangle(ChartRect(X0, Math.Min(T, YZero), X1, Math.Max(T, YZero)),
        Band2Fill);
    end;
    if FBand1 > 0 then
    begin
      T := Ctx.YAxis.ValueToPixel(FBand1);
      Ctx.Canvas.FillRectangle(ChartRect(X0, Math.Min(T, YZero), X1, Math.Max(T, YZero)),
        Band1Fill);
    end;

    { The bar is narrower than the track, which is the defining bullet look. }
    X := (X0 + X1) * 0.5;
    Half := (X1 - X0) * FBarWidth * 0.5;
    T := Ctx.YAxis.ValueToPixel(V);
    Ctx.Canvas.FillRectangle(ChartRect(X - Half, Math.Min(T, YZero),
      X + Half, Math.Max(T, YZero)), Color);

    if TargetCol <> nil then
    begin
      Target := ChartColumnNumber(TargetCol, i, 0);
      Ctx.Canvas.Line(ChartVec(X0, Ctx.YAxis.ValueToPixel(Target)),
        ChartVec(X1, Ctx.YAxis.ValueToPixel(Target)), FTargetColor, 2.2);
    end;

    if FShowValues then
      Ctx.Canvas.Text(ChartVec(X1 + 3, Ctx.YAxis.ValueToPixel(V)),
        ChartFormatNumber(V, 1), Size, Ctx.Theme.TickLabelColor, ctaLeft, ctbMiddle);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Grouped base                                                                 }
{ ---------------------------------------------------------------------------- }

procedure TChartGroupedSeries.BuildGroupNames(const AData: TChartDataTable;
  const ARowCount: Integer);
var
  G: TChartCompositeGroupArray;
  i: Integer;
begin
  SetLength(FGroupNames, 0);
  ChartCompositeGroups(XColumnRef, YColumnRef, ARowCount, G);
  SetLength(FGroupNames, Length(G));
  for i := 0 to High(G) do
    FGroupNames[i] := G[i].Name;
end;

function TChartGroupedSeries.UsesCategoryAxis: Boolean;
begin
  { The rows are samples, not categories: the axis must not take one slot per
    row or a 90 sample violin turns into 90 tick labels. }
  Result := False;
end;

function TChartGroupedSeries.ProvidesCategories(const ADirection: TChartAxisDirection): Boolean;
begin
  Result := (ADirection = cadHorizontal) and (Length(FGroupNames) > 0);
end;

function TChartGroupedSeries.ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer;
begin
  Result := Length(FGroupNames);
end;

function TChartGroupedSeries.ProvidedCategoryText(const ADirection: TChartAxisDirection;
  const Index: Integer): SystemString;
begin
  if (Index >= 0) and (Index < Length(FGroupNames)) then
    Result := FGroupNames[Index]
  else
    Result := '';
end;

{ ---------------------------------------------------------------------------- }
{ violin                                                                       }
{ ---------------------------------------------------------------------------- }

procedure TChartViolinSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if Valid then
    BuildGroupNames(AData, ARowCount);
end;

constructor TChartViolinSeries.Create;
begin
  inherited Create;
  FWidth := 0.76;
  FBandwidth := 0;
  FFillAlpha := 0.26;
  FShowMedian := True;
  Marker := cmsNone;
end;

function TChartViolinSeries.SeriesTypeName: SystemString;
begin
  Result := 'violin';
end;

function TChartViolinSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartViolinSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'width') then
  begin
    V := ChartStrToFloatDef(Value, FWidth);
    FWidth := EnsureRange(V, 0.1, 1.0);
  end
  else if SameText(ParamName, 'bandwidth') then
    FBandwidth := ChartStrToFloatDef(Value, FBandwidth)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'showmedian') then
    FShowMedian := ChartStrToBoolDef(Value, FShowMedian);
end;

function TChartViolinSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'width') then
    Result := ChartFormatNumber(FWidth, 3)
  else if SameText(ParamName, 'bandwidth') then
    Result := ChartFormatNumber(FBandwidth, 3)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'showmedian') then
    Result := ChartBoolText(FShowMedian)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartViolinSeries.Draw(const Ctx: TChartDrawContext);
const
  GridCount = 48;
var
  Groups: TChartCompositeGroupArray;
  i, j, K, Count: Integer;
  V, MinV, MaxV, Mean, SdVar, Sd, Bw, Step, X, Xc, Half, Dens, MaxDens: Double;
  L, R: TArrayVec2;
  Poly: TArrayVec2;
  Fill: TDEColor;
  Median: Double;
  BandPx: Double;
begin
  ChartCompositeGroups(XColumnRef, YColumnRef, Ctx.Data.RowCount, Groups);
  if Length(Groups) = 0 then
    Exit;

  BandPx := ChartRectWidth(Ctx.PlotRect) / Math.Max(1, Length(Groups));
  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  SetLength(L, GridCount);
  SetLength(R, GridCount);

  for i := 0 to High(Groups) do
  begin
    Count := Length(Groups[i].Values);
    if Count = 0 then
      Continue;
    MinV := Groups[i].Values[0];
    MaxV := MinV;
    Mean := 0;
    for j := 0 to Count - 1 do
    begin
      V := Groups[i].Values[j];
      if V < MinV then MinV := V;
      if V > MaxV then MaxV := V;
      Mean := Mean + V;
    end;
    Mean := Mean / Count;
    SdVar := 0;
    for j := 0 to Count - 1 do
      SdVar := SdVar + Sqr(Groups[i].Values[j] - Mean);
    Sd := Sqrt(SdVar / Math.Max(1, Count - 1));

    if FBandwidth > 0 then
      Bw := FBandwidth
    else
    begin
      Bw := 1.06 * Sd * Power(Math.Max(1, Count), -0.2);
      if Bw <= ChartEpsilon then
        Bw := Math.Max(1.0, (MaxV - MinV) * 0.1);
    end;

    if MaxV - MinV < ChartEpsilon then
    begin
      MaxV := MaxV + 1;
      MinV := MinV - 1;
    end;

    Step := (MaxV - MinV) / (GridCount - 1);
    MaxDens := 0;
    for K := 0 to GridCount - 1 do
    begin
      V := MinV + Step * K;
      Dens := 0;
      for j := 0 to Count - 1 do
        Dens := Dens + Exp(-0.5 * Sqr((V - Groups[i].Values[j]) / Bw));
      Dens := Dens / (Count * Bw * Sqrt(2 * Pi));
      if Dens > MaxDens then
        MaxDens := Dens;
    end;
    if MaxDens <= ChartEpsilon then
      MaxDens := 1;

    Xc := Ctx.PlotRect[0, 0] + BandPx * (i + 0.5);
    Half := BandPx * 0.5 * FWidth;
    for K := 0 to GridCount - 1 do
    begin
      V := MinV + Step * K;
      Dens := 0;
      for j := 0 to Count - 1 do
        Dens := Dens + Exp(-0.5 * Sqr((V - Groups[i].Values[j]) / Bw));
      Dens := Dens / (Count * Bw * Sqrt(2 * Pi));
      X := Half * Dens / MaxDens;
      L[K] := ChartVec(Xc - X, Ctx.YAxis.ValueToPixel(V));
      R[K] := ChartVec(Xc + X, Ctx.YAxis.ValueToPixel(V));
    end;

    SetLength(Poly, GridCount * 2);
    for K := 0 to GridCount - 1 do
      Poly[K] := R[K];
    for K := 0 to GridCount - 1 do
      Poly[GridCount + K] := L[GridCount - 1 - K];
    Ctx.Canvas.FillPolygon(Poly, Fill);
    Ctx.Canvas.Polyline(Poly, ChartColorAlpha(Color, 0.75), LineWidth, True);

    if FShowMedian then
    begin
      Median := ChartCompositeMedian(Groups[i].Values);
      Ctx.Canvas.Line(ChartVec(Xc - Half * 0.5, Ctx.YAxis.ValueToPixel(Median)),
        ChartVec(Xc + Half * 0.5, Ctx.YAxis.ValueToPixel(Median)),
        ChartColorLighten(Color, 0.35), 1.6);
    end;

    { The category axis already prints the team name under each violin; adding
      the same text inside the plot only doubled the label. }
  end;
  SetLength(L, 0);
  SetLength(R, 0);
end;

{ ---------------------------------------------------------------------------- }
{ beeswarm                                                                     }
{ ---------------------------------------------------------------------------- }

procedure TChartBeeswarmSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if Valid then
    BuildGroupNames(AData, ARowCount);
end;

constructor TChartBeeswarmSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.58;
  FShowMedian := True;
  FShowLabels := False;
  MarkerSize := 3.0;
  Marker := cmsCircle;
end;

function TChartBeeswarmSeries.SeriesTypeName: SystemString;
begin
  Result := 'beeswarm';
end;

function TChartBeeswarmSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartBeeswarmSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'showmedian') then
    FShowMedian := ChartStrToBoolDef(Value, FShowMedian)
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'markersize') then
    MarkerSize := ChartStrToFloatDef(Value, MarkerSize);
end;

function TChartBeeswarmSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'showmedian') then
    Result := ChartBoolText(FShowMedian)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'markersize') then
    Result := ChartFormatNumber(MarkerSize, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartBeeswarmSeries.Draw(const Ctx: TChartDrawContext);
var
  Groups: TChartCompositeGroupArray;
  i, j, Count: Integer;
  BandPx, Xc, Offset, Median: Double;
  P: TVec2;
  Fill: TDEColor;
begin
  ChartCompositeGroups(XColumnRef, YColumnRef, Ctx.Data.RowCount, Groups);
  if Length(Groups) = 0 then
    Exit;
  BandPx := ChartRectWidth(Ctx.PlotRect) / Math.Max(1, Length(Groups));
  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);

  for i := 0 to High(Groups) do
  begin
    Count := Length(Groups[i].Values);
    Xc := Ctx.PlotRect[0, 0] + BandPx * (i + 0.5);
    for j := 0 to Count - 1 do
    begin
      { Deterministic spread: two incommensurate sine waves fill the band evenly
        without a random generator, so every render is identical. }
      Offset := (Sin(j * 2.3999632) * 0.55 + Sin(j * 5.1) * 0.25) * BandPx * 0.32;
      P := ChartVec(Xc + Offset, Ctx.YAxis.ValueToPixel(Groups[i].Values[j]));
      Ctx.Canvas.Marker(P, cmsCircle, MarkerSize, Fill,
        ChartColorAlpha(ChartColorDarken(Color, 0.3), 0.9), 0.7);
    end;

    if FShowMedian and (Count > 0) then
    begin
      Median := ChartCompositeMedian(Groups[i].Values);
      Ctx.Canvas.Line(
        ChartVec(Xc - BandPx * 0.34, Ctx.YAxis.ValueToPixel(Median)),
        ChartVec(Xc + BandPx * 0.34, Ctx.YAxis.ValueToPixel(Median)),
        ChartColorLighten(Color, 0.4), 1.6);
    end;

    if FShowLabels then
      Ctx.Canvas.Text(ChartVec(Xc, Ctx.PlotRect[1, 1] - 2), Groups[i].Name,
        Ctx.Theme.TickFontSize, Ctx.Theme.TickLabelColor, ctaCenter, ctbBottom);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ hexbin                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartHexbinSeries.Create;
begin
  inherited Create;
  FBinsX := 13;
  FBinsY := 10;
  FFillAlpha := 0.88;
  FShowCount := False;
  FLowColor := ChartColorHex('#214A7A');
  FHighColor := ChartColorHex('#FFB03A');
  Marker := cmsNone;
end;

function TChartHexbinSeries.SeriesTypeName: SystemString;
begin
  Result := 'hexbin';
end;

function TChartHexbinSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartHexbinSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'binsx') then
    FBinsX := Math.Max(2, ChartStrToIntDef(Value, FBinsX))
  else if SameText(ParamName, 'binsy') then
    FBinsY := Math.Max(2, ChartStrToIntDef(Value, FBinsY))
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'showcount') then
    FShowCount := ChartStrToBoolDef(Value, FShowCount)
  else if SameText(ParamName, 'lowcolor') then
    FLowColor := ChartStrToColorDef(Value, FLowColor)
  else if SameText(ParamName, 'highcolor') then
    FHighColor := ChartStrToColorDef(Value, FHighColor);
end;

function TChartHexbinSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'binsx') then
    Result := IntToStr(FBinsX)
  else if SameText(ParamName, 'binsy') then
    Result := IntToStr(FBinsY)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'showcount') then
    Result := ChartBoolText(FShowCount)
  else if SameText(ParamName, 'lowcolor') then
    Result := ChartColorToHex(FLowColor)
  else if SameText(ParamName, 'highcolor') then
    Result := ChartColorToHex(FHighColor)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartHexbinSeries.Draw(const Ctx: TChartDrawContext);
var
  i, BX, BY, Idx, MaxCount: Integer;
  CellW, CellH, X, Y, HexRX, HexRY, Ratio, NX, NY: Double;
  XMin, XMax, YMin, YMax: Double;
  CountArr: array of Integer;
  Pts: TArrayVec2;
  A: Double;
  Fill: TDEColor;
begin
  if Ctx.Data.RowCount < 2 then
    Exit;

  XMin := Ctx.XAxis.MinValue;
  XMax := Ctx.XAxis.MaxValue;
  YMin := Ctx.YAxis.MinValue;
  YMax := Ctx.YAxis.MaxValue;
  if (XMax - XMin < ChartEpsilon) or (YMax - YMin < ChartEpsilon) then
    Exit;

  SetLength(CountArr, FBinsX * FBinsY);
  for i := 0 to High(CountArr) do
    CountArr[i] := 0;

  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    NX := (XValue(i) - XMin) / (XMax - XMin);
    NY := (YValue(i) - YMin) / (YMax - YMin);
    BY := EnsureRange(Trunc(NY * FBinsY), 0, FBinsY - 1);
    { Odd rows are shifted by half a cell so neighbouring hexagons interlock
      instead of stacking into vertical columns. }
    NX := NX - 0.5 * (BY mod 2) / FBinsX;
    BX := EnsureRange(Trunc(NX * FBinsX), 0, FBinsX - 1);
    Inc(CountArr[BY * FBinsX + BX]);
  end;

  MaxCount := 0;
  for i := 0 to High(CountArr) do
    if CountArr[i] > MaxCount then
      MaxCount := CountArr[i];
  if MaxCount = 0 then
    Exit;

  CellW := ChartRectWidth(Ctx.PlotRect) / FBinsX;
  CellH := ChartRectHeight(Ctx.PlotRect) / FBinsY;
  { The two radii follow their own axis: a single radius taken from the shorter
    side leaves a wide, flat plot (the usual board card) covered in specks
    instead of hexagons that tile the cells. }
  HexRX := CellW * 0.56;
  HexRY := CellH * 0.52;

  for BY := 0 to FBinsY - 1 do
    for BX := 0 to FBinsX - 1 do
    begin
      Idx := BY * FBinsX + BX;
      if CountArr[Idx] = 0 then
        Continue;
      Ratio := CountArr[Idx] / MaxCount;
      X := Ctx.PlotRect[0, 0] + CellW * (BX + 0.5) + CellW * 0.5 * (BY mod 2);
      Y := Ctx.PlotRect[0, 1] + CellH * (BY + 0.5);
      Fill := ChartColorRamp(FLowColor, FHighColor, Ratio);
      Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);
      SetLength(Pts, 6);
      for i := 0 to 5 do
      begin
        A := DegToRad(60 * i + 30);
        Pts[i] := ChartVec(X + HexRX * Cos(A), Y + HexRY * Sin(A));
      end;
      Ctx.Canvas.FillPolygon(Pts, Fill);
      Ctx.Canvas.Polyline(Pts, ChartColorAlpha(Ctx.Theme.AxisColor, 0.18), 0.6, True);
      if FShowCount and (CountArr[Idx] > 1) then
        Ctx.Canvas.Text(ChartVec(X, Y), IntToStr(CountArr[Idx]),
          Ctx.Theme.TickFontSize * 0.85, Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
    end;
  SetLength(Pts, 0);
end;

{ ---------------------------------------------------------------------------- }
{ rangearea                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartRangeAreaSeries.Create;
begin
  inherited Create;
  FLowColumn := 'low';
  FHighColumn := 'high';
  FFillAlpha := 0.30;
  FShowEdge := True;
  FEdgeWidth := 1.4;
  FShowMid := True;
  Marker := cmsNone;
end;

function TChartRangeAreaSeries.SeriesTypeName: SystemString;
begin
  Result := 'rangearea';
end;

function TChartRangeAreaSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartRangeAreaSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if not Valid then
    Exit;
  { Both edges have to exist, otherwise there is no band to fill and the series
    must report the data error instead of drawing a zero-height line. }
  FLowCol := ChartFindColumn(AData, FLowColumn);
  FHighCol := ChartFindColumn(AData, FHighColumn);
  if (FLowCol = nil) or (FHighCol = nil) then
    MarkInvalid;
end;

function TChartRangeAreaSeries.LowOf(const Row: Integer): Double;
begin
  if FLowCol = nil then
    Result := 0
  else
    Result := ChartColumnNumber(FLowCol, Row, 0);
end;

function TChartRangeAreaSeries.HighOf(const Row: Integer): Double;
begin
  if FHighCol = nil then
    Result := 0
  else
    Result := ChartColumnNumber(FHighCol, Row, 0);
end;

procedure TChartRangeAreaSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if (AData = nil) or (FLowCol = nil) or (FHighCol = nil) then
    Exit;
  { The band is the axis: a range whose top edge is clipped away reads as a flat
    area and hides the whole point of the chart. }
  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    YRange.Include(LowOf(i));
    YRange.Include(HighOf(i));
  end;
end;

procedure TChartRangeAreaSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'low') or SameText(ParamName, 'lowcolumn') then
    FLowColumn := Value
  else if SameText(ParamName, 'high') or SameText(ParamName, 'highcolumn') then
    FHighColumn := Value
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'showedge') then
    FShowEdge := ChartStrToBoolDef(Value, FShowEdge)
  else if SameText(ParamName, 'edgewidth') then
    FEdgeWidth := Math.Max(0.4, ChartStrToFloatDef(Value, FEdgeWidth))
  else if SameText(ParamName, 'showmid') or SameText(ParamName, 'showline') then
    FShowMid := ChartStrToBoolDef(Value, FShowMid);
end;

function TChartRangeAreaSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'low') or SameText(ParamName, 'lowcolumn') then
    Result := FLowColumn
  else if SameText(ParamName, 'high') or SameText(ParamName, 'highcolumn') then
    Result := FHighColumn
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'showedge') then
    Result := ChartBoolText(FShowEdge)
  else if SameText(ParamName, 'edgewidth') then
    Result := ChartFormatNumber(FEdgeWidth, 2)
  else if SameText(ParamName, 'showmid') or SameText(ParamName, 'showline') then
    Result := ChartBoolText(FShowMid)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRangeAreaSeries.Draw(const Ctx: TChartDrawContext);
var
  i, J, Rows, N: Integer;
  Poly: TArrayVec2;
  Hi, Lo, MidPath: TArrayVec2;
  Fill, Edge: TDEColor;
begin
  Rows := Ctx.Data.RowCount;
  if Rows < 1 then
    Exit;

  SetLength(Poly, Rows * 2);
  SetLength(Hi, Rows);
  SetLength(Lo, Rows);
  SetLength(MidPath, Rows);
  N := 0;
  for i := 0 to Rows - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Hi[N] := ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(HighOf(i)));
    Lo[N] := ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(LowOf(i)));
    MidPath[N] := ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(YValue(i)));
    Inc(N);
  end;
  if N = 0 then
  begin
    SetLength(Poly, 0);
    SetLength(Hi, 0);
    SetLength(Lo, 0);
    SetLength(MidPath, 0);
    Exit;
  end;

  { High edge left to right, low edge right to left: one closed ring, so the
    raster filler sees a single polygon and the hardware backend can ink it with
    one pass. }
  for i := 0 to N - 1 do
    Poly[i] := Hi[i];
  for i := 0 to N - 1 do
    Poly[N + i] := Lo[N - 1 - i];

  if N >= 3 then
  begin
    Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);
    Ctx.Canvas.FillPolygon(Poly, Fill);
  end;

  Edge := ChartColorDarken(Color, 0.16);
  if FShowEdge then
  begin
    SetLength(Poly, N);
    for J := 0 to N - 1 do
      Poly[J] := Hi[J];
    Ctx.Canvas.Polyline(Poly, Edge, FEdgeWidth, False);
    for J := 0 to N - 1 do
      Poly[J] := Lo[J];
    Ctx.Canvas.Polyline(Poly, Edge, FEdgeWidth, False);
  end;

  if FShowMid and (YColumnRef <> nil) then
  begin
    SetLength(Poly, N);
    for J := 0 to N - 1 do
      Poly[J] := MidPath[J];
    { Light, not dark: the band is filled with the same hue, so a darkened line
      disappears into it on a dark theme. }
    Ctx.Canvas.Polyline(Poly, ChartColorLighten(Color, 0.55), FEdgeWidth, False);
  end;

  SetLength(Poly, 0);
  SetLength(Hi, 0);
  SetLength(Lo, 0);
  SetLength(MidPath, 0);
end;

{ ---------------------------------------------------------------------------- }
{ slope                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TChartSlopeSeries.Create;
begin
  inherited Create;
  FToColumn := 'to';
  FRiseColor := ChartColorHex('#55D6A1');
  FFallColor := ChartColorHex('#FF7080');
  FShowValues := True;
  FShowGrid := True;
  FValueFontSize := 0;
  Marker := cmsNone;
end;

function TChartSlopeSeries.SeriesTypeName: SystemString;
begin
  Result := 'slope';
end;

function TChartSlopeSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartSlopeSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if not Valid then
    Exit;
  { Without the second column a slope has only one point per item and nothing
    to connect, which is a data error rather than a flat line. }
  FToCol := ChartFindColumn(AData, FToColumn);
  if FToCol = nil then
    MarkInvalid;
end;

function TChartSlopeSeries.ToOf(const Row: Integer): Double;
begin
  if FToCol = nil then
    Result := 0
  else
    Result := ChartColumnNumber(FToCol, Row, 0);
end;

procedure TChartSlopeSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'to') or SameText(ParamName, 'toend') or
    SameText(ParamName, 'endcolumn') then
    FToColumn := Value
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'showgrid') then
    FShowGrid := ChartStrToBoolDef(Value, FShowGrid)
  else if SameText(ParamName, 'valuefontsize') then
    FValueFontSize := Math.Max(0, ChartStrToFloatDef(Value, FValueFontSize));
end;

function TChartSlopeSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'to') or SameText(ParamName, 'toend') or
    SameText(ParamName, 'endcolumn') then
    Result := FToColumn
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'showgrid') then
    Result := ChartBoolText(FShowGrid)
  else if SameText(ParamName, 'valuefontsize') then
    Result := ChartFormatNumber(FValueFontSize, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartSlopeSeries.Draw(const Ctx: TChartDrawContext);
var
  Row, Rows, I, J, N, Tmp: Integer;
  MinV, MaxV, Span, Left, Right, Bottom, Top, X0, X1, YS, YE, Step: Double;
  Size, Pad, GapPx, LastY: Double;
  Fill: TDEColor;
  Txt: SystemString;
  Gray: TDEColor;
  YStart, YEnd: array of Double;
  Order: array of Integer;
begin
  Rows := Ctx.Data.RowCount;
  if (Rows < 1) or (FToCol = nil) then
    Exit;

  MinV := 0;
  MaxV := 0;
  N := 0;
  for Row := 0 to Rows - 1 do
  begin
    if not HasSample(Row) then
      Continue;
    if N = 0 then
    begin
      MinV := Math.Min(YValue(Row), ToOf(Row));
      MaxV := Math.Max(YValue(Row), ToOf(Row));
    end;
    MinV := Math.Min(MinV, Math.Min(YValue(Row), ToOf(Row)));
    MaxV := Math.Max(MaxV, Math.Max(YValue(Row), ToOf(Row)));
    Inc(N);
  end;
  if N = 0 then
    Exit;
  Span := MaxV - MinV;
  if Span <= ChartEpsilon then
    Span := 1;

  Left := Ctx.PlotRect[0, 0];
  Right := Ctx.PlotRect[1, 0];
  Top := Ctx.PlotRect[0, 1];
  Bottom := Ctx.PlotRect[1, 1];
  Size := FValueFontSize;
  if Size <= 0 then
    Size := Ctx.Theme.TickFontSize * 0.95;
  Pad := Size * 1.6;
  MinV := MinV - Span * 0.08;
  MaxV := MaxV + Span * 0.08;
  Span := MaxV - MinV;

  { Label gutters: wide enough for the item names, capped so a narrow card
    keeps a usable plot between the two columns. }
  X0 := Left + Math.Min(90, (Right - Left) * 0.22);
  X1 := Right - Math.Min(90, (Right - Left) * 0.22);

  Gray := ChartColorAlpha(Ctx.Theme.AxisColor, 0.35);
  if FShowGrid then
  begin
    Step := (Bottom - Top - Pad * 2) / 4;
    YS := Top + Pad;
    while YS <= Bottom - Pad - 0.5 do
    begin
      Ctx.Canvas.Line(ChartVec(X0, YS), ChartVec(X1, YS), Gray, 0.6);
      YS := YS + Step;
    end;
  end;

  SetLength(YStart, Rows);
  SetLength(YEnd, Rows);
  SetLength(Order, Rows);
  N := 0;
  for Row := 0 to Rows - 1 do
  begin
    if not HasSample(Row) then
      Continue;
    YS := Bottom - Pad - (YValue(Row) - MinV) / Span * (Bottom - Top - Pad * 2);
    YE := Bottom - Pad - (ToOf(Row) - MinV) / Span * (Bottom - Top - Pad * 2);
    YStart[Row] := YS;
    YEnd[Row] := YE;
    Order[N] := Row;
    Inc(N);
  end;

  for I := 0 to N - 1 do
  begin
    Row := Order[I];
    if ToOf(Row) >= YValue(Row) then
      Fill := FRiseColor
    else
      Fill := FFallColor;
    Ctx.Canvas.Line(ChartVec(X0, YStart[Row]), ChartVec(X1, YEnd[Row]), Fill, 2.2);
    Ctx.Canvas.Line(ChartVec(X0 - 3, YStart[Row]), ChartVec(X0 + 3, YStart[Row]), Fill, 2.2);
    Ctx.Canvas.Line(ChartVec(X1 - 3, YEnd[Row]), ChartVec(X1 + 3, YEnd[Row]), Fill, 2.2);
  end;

  { The names and the end values are printed last, from the top down, and each is
    pushed clear of the label above it: several measures often land within a few
    pixels of one another, and two names drawn on top of each other read as a
    smudge rather than as a label. }
  GapPx := Size * 1.02;

  for I := 0 to N - 2 do
    for J := 0 to N - 2 - I do
      if YStart[Order[J]] > YStart[Order[J + 1]] then
      begin
        Tmp := Order[J];
        Order[J] := Order[J + 1];
        Order[J + 1] := Tmp;
      end;

  LastY := Top + Size * 0.5;
  for I := 0 to N - 1 do
  begin
    Row := Order[I];
    if XColumnRef <> nil then
      Txt := XColumnRef.Texts[Row]
    else
      Txt := '';
    YS := YStart[Row];
    if YS < LastY then
      YS := LastY;
    if YS > Bottom - Size * 0.5 then
      YS := Bottom - Size * 0.5;
    Ctx.Canvas.Text(ChartVec(X0 - 8, YS), Txt, Size, Ctx.Theme.TextColor,
      ctaRight, ctbMiddle);
    LastY := YS + GapPx;
  end;

  if FShowValues then
  begin
    for I := 0 to N - 2 do
      for J := 0 to N - 2 - I do
        if YEnd[Order[J]] > YEnd[Order[J + 1]] then
        begin
          Tmp := Order[J];
          Order[J] := Order[J + 1];
          Order[J + 1] := Tmp;
        end;

    LastY := Top + Size * 0.5;
    for I := 0 to N - 1 do
    begin
      Row := Order[I];
      if ToOf(Row) >= YValue(Row) then
        Fill := FRiseColor
      else
        Fill := FFallColor;
      YE := YEnd[Row];
      if YE < LastY then
        YE := LastY;
      if YE > Bottom - Size * 0.5 then
        YE := Bottom - Size * 0.5;
      Ctx.Canvas.Text(ChartVec(X1 + 8, YE),
        ChartFormatNumber(ToOf(Row), 0), Size, Fill, ctaLeft, ctbMiddle);
      LastY := YE + GapPx;
    end;
  end;

  SetLength(YStart, 0);
  SetLength(YEnd, 0);
  SetLength(Order, 0);
end;

initialization
  RegisterChartSeries('waterfall', TChartWaterfallSeries);
  RegisterChartSeries('dumbbell', TChartDumbbellSeries);
  RegisterChartSeries('bullet', TChartBulletSeries);
  RegisterChartSeries('violin', TChartViolinSeries);
  RegisterChartSeries('beeswarm', TChartBeeswarmSeries);
  RegisterChartSeries('hexbin', TChartHexbinSeries);
  RegisterChartSeries('rangearea', TChartRangeAreaSeries);
  RegisterChartSeries('slope', TChartSlopeSeries);

end.
