{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Series                                               * }
{ * Base series, parameter contract and chart type registry.                  * }
{ *                                                                           * }
{ * A series binds to two data columns (X and Y). Sub-classes implement the    * }
{ * actual geometry; the base class owns the shared behaviour: column         * }
{ * resolution, category detection, range contribution, stacking and legend    * }
{ * metadata.                                                                 * }
{ *                                                                           * }
{ * Series types register themselves by name ("line", "bar", "pie", ...) so a  * }
{ * caller can create a chart from strings, e.g.                                * }
{ *   Chart.AddSeries('bar', 'Region', 'Revenue', 'barwidth=0.7');             * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Series;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Space, Z.DrawEngine.Chart.Scene;

type
  TChartSeries = class;
  TChartSeriesClass = class of TChartSeries;
  TChartSeriesArray = array of TChartSeries;

  { Everything a series needs while painting. Axes are already prepared for
    this pass; the canvas clip is the plot rectangle. }
  TChartDrawContext = record
    Canvas: TChartCanvas;
    { Shared painter for this render pass. Legacy 3D types queue their solids
      here so ordering and clipping go through the same path as world-space
      primitives; the chart borrows it, it never owns it. }
    Scene: TChartScene;
    XAxis: TChartAxis;
    YAxis: TChartAxis;
    PlotRect: TRectV2;
    ChartRect: TRectV2;
    Theme: TChartTheme;
    Data: TChartDataTable;
    Stack: TChartStackAccumulator;
    RowCount: Integer;
    RenderPass: Integer;
  end;

  TChartSeries = class(TCore_Object_Intermediate)
  private
    FColor: TDEColor;
    FColorExplicit: Boolean;
    FXColumn: SystemString;
    FYColumn: SystemString;
    FXCol: TChartColumn;
    FYCol: TChartColumn;
    FCategoryX: Boolean;
    FValid: Boolean;
    FBarSlot: Integer;
    FBarSlotCount: Integer;
    FLineWidth: Double;
    FMarker: TChartMarkerStyle;
    FMarkerSize: Double;
    FAxisRight: Boolean;
    function GetCategoryX: Boolean;
    procedure SetXColumn(const Value: SystemString);
    procedure SetYColumn(const Value: SystemString);
    procedure SetColor(const Value: TDEColor);
  protected
    procedure ClearResolution;
    { Descendants that need extra columns may invalidate the series after
      resolving their own references. }
    procedure MarkInvalid;
  public
    Name: SystemString;
    Visible: Boolean;
    Stacked: Boolean;
    StackGroup: SystemString;
    LegendHidden: Boolean;
    Tag: Integer;

    constructor Create; virtual;

    { Registry identity, e.g. 'line'. Also used in diagnostics. }
    function SeriesTypeName: SystemString; virtual; abstract;

    { Column binding }
    property XColumn: SystemString read FXColumn write SetXColumn;
    property YColumn: SystemString read FYColumn write SetYColumn;
    property Color: TDEColor read FColor write SetColor;
    property ColorExplicit: Boolean read FColorExplicit;
    property LineWidth: Double read FLineWidth write FLineWidth;
    property Marker: TChartMarkerStyle read FMarker write FMarker;
    property MarkerSize: Double read FMarkerSize write FMarkerSize;
    { Value axis this series measures against. False (default) is the left
      value axis; True moves the series onto the chart's right axis, which is
      how a percentage series shares a plot with absolute bars. }
    property AxisRight: Boolean read FAxisRight write FAxisRight;

    { True when the X column is textual, i.e. the X axis is categorical. }
    property CategoryX: Boolean read GetCategoryX;
    property Valid: Boolean read FValid;
    property BarSlot: Integer read FBarSlot;
    property BarSlotCount: Integer read FBarSlotCount;

    { Resolves column references for the current data table. }
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); virtual;

    { Gives a series access to the active theme before layout and drawing.
      Series that need several palette colours (pie slices, candles) build their
      derived colours here, because the legend is measured before drawing. }
    procedure PrepareTheme(const Theme: TChartTheme); virtual;

    { Contributes to the automatic axis ranges. Stacked series must also
      register their values in the accumulator. }
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); virtual;

    procedure Draw(const Ctx: TChartDrawContext); virtual; abstract;

    { Generic parameter contract. Names are case insensitive. }
    procedure SetParam(const ParamName, Value: SystemString); virtual;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; virtual;

    { Chart types that need axes can override UsesAxes to False (pie). }
    function UsesAxes: Boolean; virtual;
    { Chart types that derive their own X values (histogram bins) must not let
      a textual X column turn the shared X axis into a category axis. }
    function UsesCategoryAxis: Boolean; virtual;
    { Statistical types with an implied discrete domain (box groups, heatmap
      cells) publish their category labels instead of letting every data row
      become one axis category. The facade asks the first visible provider. }
    function ProvidesCategories(const ADirection: TChartAxisDirection): Boolean; virtual;
    function ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer; virtual;
    function ProvidedCategoryText(const ADirection: TChartAxisDirection;
      const Index: Integer): SystemString; virtual;
    { Count-like values should not be labelled 2.5, 1.5, ... on the value axis. }
    function RequiresIntegerAxis: Boolean; virtual;
    { Series whose fill reaches a baseline must keep zero inside the automatic
      Y range; otherwise a truncated axis makes the visual area misleading. }
    function RequiresZeroBase: Boolean; virtual;
    { Bar-like series receive a slot index so grouped bars do not overlap. }
    function IsBarLike: Boolean; virtual;
    procedure SetBarLayout(const ASlot, ACount: Integer); virtual;
    { Pixels this series needs to the right of the plot for its own chrome:
      a projected grid paints depth labels beside the far plane, so the plot
      must end before that lane instead of under it. Zero for flat types. }
    function PlotInsetRight: Double; virtual;

    { Legend }
    function LegendItemCount: Integer; virtual;
    function LegendText(const Index: Integer): SystemString; virtual;
    function LegendColor(const Index: Integer): TDEColor; virtual;

    { Assigns a palette colour without marking it as user specified, so a later
      theme switch can still recolour the series. }
    procedure SetDefaultColor(const C: TDEColor);

    { Data access helpers used by sub-classes. }
    property XColumnRef: TChartColumn read FXCol;
    property YColumnRef: TChartColumn read FYCol;
    function XValue(const Row: Integer): Double; virtual;
    function YValue(const Row: Integer): Double; virtual;
    function HasSample(const Row: Integer): Boolean; virtual;
    function RowCountOf(const AData: TChartDataTable): Integer;
    function EffectiveStackGroup: SystemString;
    function SampleXRange(const AData: TChartDataTable): TChartRange;
  end;

{ ---------------------------------------------------------------------------- }
{ Registry                                                                     }
{ ---------------------------------------------------------------------------- }

procedure RegisterChartSeries(const AName: SystemString; const AClass: TChartSeriesClass);
function FindChartSeriesClass(const AName: SystemString): TChartSeriesClass;
function CreateChartSeries(const AName: SystemString): TChartSeries;
function ChartSeriesTypeNames: TChartStringArray;
function IsChartSeriesRegistered(const AName: SystemString): Boolean;
{ Returns a default series type for a pair of column kinds, used when the
  caller does not name one explicitly. }
function SuggestChartSeriesType(const XColumn, YColumn: TChartColumn): SystemString;

implementation

type
  TChartSeriesRegistration = record
    TypeName: SystemString;
    SeriesClass: TChartSeriesClass;
  end;

var
  Registrations: array of TChartSeriesRegistration;

procedure RegisterChartSeries(const AName: SystemString; const AClass: TChartSeriesClass);
var
  i, N: Integer;
begin
  if (AClass = nil) or (Trim(AName) = '') then
    Exit;
  for i := 0 to High(Registrations) do
    if SameText(Registrations[i].TypeName, AName) then
    begin
      Registrations[i].SeriesClass := AClass;
      Exit;
    end;
  N := Length(Registrations);
  SetLength(Registrations, N + 1);
  Registrations[N].TypeName := LowerCase(Trim(AName));
  Registrations[N].SeriesClass := AClass;
end;

function FindChartSeriesClass(const AName: SystemString): TChartSeriesClass;
var
  i: Integer;
begin
  for i := 0 to High(Registrations) do
    if SameText(Registrations[i].TypeName, AName) then
      Exit(Registrations[i].SeriesClass);
  Result := nil;
end;

function CreateChartSeries(const AName: SystemString): TChartSeries;
var
  C: TChartSeriesClass;
begin
  C := FindChartSeriesClass(AName);
  if C = nil then
    Exit(nil);
  Result := C.Create;
end;

function ChartSeriesTypeNames: TChartStringArray;
var
  i: Integer;
begin
  SetLength(Result, Length(Registrations));
  for i := 0 to High(Registrations) do
    Result[i] := Registrations[i].TypeName;
end;

function IsChartSeriesRegistered(const AName: SystemString): Boolean;
begin
  Result := FindChartSeriesClass(AName) <> nil;
end;

function SuggestChartSeriesType(const XColumn, YColumn: TChartColumn): SystemString;
begin
  if (XColumn <> nil) and (XColumn.Kind = cckText) then
    Exit('bar');
  Result := 'line';
end;

{ ---------------------------------------------------------------------------- }
{ TChartSeries                                                                 }
{ ---------------------------------------------------------------------------- }

constructor TChartSeries.Create;
begin
  inherited Create;
  Name := '';
  Visible := True;
  Stacked := False;
  StackGroup := '';
  LegendHidden := False;
  Tag := 0;
  FXColumn := '';
  FYColumn := '';
  FXCol := nil;
  FYCol := nil;
  FCategoryX := False;
  FValid := False;
  FBarSlot := 0;
  FBarSlotCount := 1;
  FColorExplicit := False;
  FColor := ChartColor(0.25, 0.45, 0.75, 1.0);
  FLineWidth := 1.8;
  FMarker := cmsNone;
  FMarkerSize := 4.0;
end;

procedure TChartSeries.ClearResolution;
begin
  FXCol := nil;
  FYCol := nil;
  FCategoryX := False;
  FValid := False;
end;

procedure TChartSeries.MarkInvalid;
begin
  FValid := False;
end;

procedure TChartSeries.SetXColumn(const Value: SystemString);
begin
  FXColumn := Value;
  ClearResolution;
end;

procedure TChartSeries.SetYColumn(const Value: SystemString);
begin
  FYColumn := Value;
  ClearResolution;
end;

procedure TChartSeries.SetColor(const Value: TDEColor);
begin
  FColor := Value;
  FColorExplicit := True;
end;

function TChartSeries.GetCategoryX: Boolean;
begin
  Result := FCategoryX;
end;

procedure TChartSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
begin
  ClearResolution;
  if (AData = nil) or (Trim(FYColumn) = '') then
    Exit;

  FYCol := AData.FindColumn(FYColumn);
  if FYCol = nil then
    Exit;

  if Trim(FXColumn) <> '' then
  begin
    FXCol := AData.FindColumn(FXColumn);
    { A named but missing X column is a data error; do not silently fall back
      to row indexes because that produces misleading charts. }
    if FXCol = nil then
      Exit;
  end;

  FCategoryX := (FXCol <> nil) and (FXCol.Kind = cckText);
  FValid := (ARowCount > 0) and (FYCol.RowCount > 0);
  if Name = '' then
    Name := FYColumn;
end;

procedure TChartSeries.PrepareTheme(const Theme: TChartTheme);
begin
  { Base series paint with a single colour and need no theme-derived colours. }
end;

function TChartSeries.RowCountOf(const AData: TChartDataTable): Integer;begin
  if AData <> nil then
    Result := AData.RowCount
  else
    Result := 0;
end;

function TChartSeries.XValue(const Row: Integer): Double;
begin
  if FXCol = nil then
    Exit(Row);
  if FCategoryX then
    Exit(Row);
  if FXCol.HasValue(Row) then
    Result := FXCol.Numbers[Row]
  else
    Result := Row;
end;

function TChartSeries.YValue(const Row: Integer): Double;
begin
  if (FYCol <> nil) and FYCol.HasValue(Row) then
    Result := FYCol.Numbers[Row]
  else
    Result := 0;
end;

function TChartSeries.HasSample(const Row: Integer): Boolean;
begin
  if FYCol = nil then
    Exit(False);
  Result := FYCol.HasValue(Row);
end;

function TChartSeries.EffectiveStackGroup: SystemString;
begin
  if Trim(StackGroup) = '' then
    Result := 'default'
  else
    Result := StackGroup;
end;

function TChartSeries.SampleXRange(const AData: TChartDataTable): TChartRange;
var
  i: Integer;
begin
  Result.Reset;
  if AData = nil then
    Exit;
  for i := 0 to AData.RowCount - 1 do
    if HasSample(i) then
      Result.Include(XValue(i));
end;

procedure TChartSeries.UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
  const Stack: TChartStackAccumulator);
var
  i: Integer;
  X, Y, Base: Double;
begin
  if not Valid then
    Exit;

  if RequiresZeroBase then
    YRange.Include(0);

  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    X := XValue(i);
    Y := YValue(i);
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
  end;
end;

procedure TChartSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  if SameText(ParamName, 'name') then
    Name := Value
  else if SameText(ParamName, 'color') or SameText(ParamName, 'colour') then
    Color := ChartStrToColorDef(Value, FColor)
  else if SameText(ParamName, 'visible') then
    Visible := ChartStrToBoolDef(Value, Visible)
  else if SameText(ParamName, 'stacked') then
    Stacked := ChartStrToBoolDef(Value, Stacked)
  else if SameText(ParamName, 'stackgroup') then
    StackGroup := Value
  else if SameText(ParamName, 'legend') then
    LegendHidden := not ChartStrToBoolDef(Value, True)
  else if SameText(ParamName, 'linewidth') then
  begin
    V := ChartStrToFloatDef(Value, FLineWidth);
    if V > 0 then
      FLineWidth := V;
  end
  else if SameText(ParamName, 'marker') then
    FMarker := ChartStrToMarkerDef(Value, FMarker)
  else if SameText(ParamName, 'markersize') then
  begin
    V := ChartStrToFloatDef(Value, FMarkerSize);
    if V > 0 then
      FMarkerSize := V;
  end
  else if SameText(ParamName, 'tag') then
    Tag := ChartStrToIntDef(Value, Tag)
  else if SameText(ParamName, 'axis') then
    FAxisRight := SameText(Trim(Value), 'right');
end;

function TChartSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'name') then
    Result := Name
  else if SameText(ParamName, 'color') then
    Result := ChartColorToHex(FColor)
  else if SameText(ParamName, 'visible') then
    Result := ChartBoolText(Visible)
  else if SameText(ParamName, 'stacked') then
    Result := ChartBoolText(Stacked)
  else if SameText(ParamName, 'stackgroup') then
    Result := StackGroup
  else if SameText(ParamName, 'linewidth') then
    Result := ChartFormatNumber(FLineWidth, 3)
  else if SameText(ParamName, 'marker') then
    Result := IntToStr(Ord(FMarker))
  else if SameText(ParamName, 'markersize') then
    Result := ChartFormatNumber(FMarkerSize, 3)
  else if SameText(ParamName, 'axis') then
  begin
    if FAxisRight then
      Result := 'right'
    else
      Result := 'left';
  end
  else
    Result := Default;
end;

function TChartSeries.UsesAxes: Boolean;
begin
  Result := True;
end;

function TChartSeries.UsesCategoryAxis: Boolean;
begin
  Result := True;
end;

function TChartSeries.ProvidesCategories(const ADirection: TChartAxisDirection): Boolean;
begin
  Result := False;
end;

function TChartSeries.ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer;
begin
  Result := 0;
end;

function TChartSeries.ProvidedCategoryText(const ADirection: TChartAxisDirection;
  const Index: Integer): SystemString;
begin
  Result := '';
end;

function TChartSeries.RequiresIntegerAxis: Boolean;
begin
  Result := False;
end;

function TChartSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

function TChartSeries.IsBarLike: Boolean;
begin
  Result := False;
end;

procedure TChartSeries.SetBarLayout(const ASlot, ACount: Integer);
begin
  FBarSlot := ASlot;
  FBarSlotCount := Math.Max(1, ACount);
end;

function TChartSeries.PlotInsetRight: Double;
begin
  Result := 0;
end;

function TChartSeries.LegendItemCount: Integer;
begin
  Result := 1;
end;

function TChartSeries.LegendText(const Index: Integer): SystemString;
begin
  if Name <> '' then
    Result := Name
  else
    Result := FYColumn;
end;

function TChartSeries.LegendColor(const Index: Integer): TDEColor;
begin
  Result := FColor;
end;

procedure TChartSeries.SetDefaultColor(const C: TDEColor);
begin
  if not FColorExplicit then
    FColor := C;
end;

end.



