{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Hierarchy                                              * }
{ * Composite chart types that need their own geometry rather than axes.      * }
{ *                                                                           * }
{ * radar       shared polar frame with one ring per data column               * }
{ * streamgraph  symmetric stacked bands around a centre line                  * }
{ * treemap     slice-and-dice tiles sized by value                            * }
{ * funnel      flat tapered stages                                            * }
{ * sankey      two node columns joined by flow ribbons                        * }
{ * chord       the same links on a closed ring                                 * }
{ * sunburst    two ring levels from 'a/b' paths                               * }
{ * bump        rank lines across several columns                              * }
{ * parallel    normalised axes with one polyline per row                      * }
{ * area100     100% stacked area, one band per column                          * }
{ * mekko       marimekko: column width by total, height by share                 * }
{ * radialbar   one ring of bars with equal angular slots                       * }
{ * rose        nightingale rose: equal angles, radius follows the value        * }
{ *                                                                           * }
{ * Columns are named with the 'columns' parameter ('a|b|c'); legend entries,  * }
{ * colours and labels follow the column order.                                * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Hierarchy;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Depth3D;

type
  TChartColumnArray = array of TChartColumn;
  TChartDoubleArray = array of Double;
  TChartIntArray = array of Integer;

  { Base for series that paint several data columns at once. The columns are
    resolved in Prepare so the legend can be built before the first Draw. }
  TChartMultiColumnSeries = class(TChartSeries)
  private
    FColumnNames: SystemString;
    FPalette: array of TDEColor;
  protected
    FCols: TChartColumnArray;
    function ColCount: Integer;
    function ColAt(const Index: Integer): TChartColumn;
    function ColColor(const Index: Integer): TDEColor;
    function ColValue(const Index, Row: Integer): Double;
    function ColTitle(const Index: Integer): SystemString;
  public
    constructor Create; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    function LegendItemCount: Integer; override;
    function LegendText(const Index: Integer): SystemString; override;
    function LegendColor(const Index: Integer): TDEColor; override;
    property ColumnNames: SystemString read FColumnNames write FColumnNames;
  end;

  TChartRadarSeries = class(TChartMultiColumnSeries)
  private
    FMaxValue: Double;
    FRings: Integer;
    FShowLabels: Boolean;
    FFillAlpha: Double;
    FMarkerSize: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartStreamGraphSeries = class(TChartMultiColumnSeries)
  private
    FFillAlpha: Double;
    FShowLabels: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'area100' is the percentage stacked area that office reports lean on: every
    row is normalised to 100 so the share mix is readable even when the absolute
    totals move a lot between months. }
  TChartArea100Series = class(TChartMultiColumnSeries)
  private
    FFillAlpha: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'mekko' is the marimekko: the column width carries the category total and
    the column height is the mix inside it, so both the size and the split of
    every group read at once. It takes a column list like the other
    multi-column types and needs no axes of its own. }
  TChartMekkoSeries = class(TChartMultiColumnSeries)
  private
    FShowLabels: Boolean;
    FShowTotals: Boolean;
    FSameWidth: Boolean;
    FGap: Double;
    function RowTotal(const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'cluster' is the grouped column: the columns= list is drawn side by side
    inside every category instead of stacked. It is the shape a deck uses to
    compare two or three measures across the same categories, and it was missing
    while stacked forms already existed. }
  TChartClusterSeries = class(TChartMultiColumnSeries)
  private
    FGap: Double;
    FBarBorder: Boolean;
    FShowValues: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'chord' is the circular flow diagram: nodes sit on a ring and every link is
    a ribbon whose width is its share of the endpoints. It reads the same
    source/target table as sankey and answers the same question on a closed
    circle, which is the shape a deck uses when the flows go both ways. }
  TChartChordSeries = class(TChartSeries)
  private
    FTargetColumn: SystemString;
    FTargetCol: TChartColumn;
    FAmtCol: TChartColumn;
    FInner: Double;
    FGapDeg: Double;
    FStartAngle: Double;
    FShowLabels: Boolean;
    FShowNodes: Boolean;
    FNodeFontSize: Double;
    FFillAlpha: Double;
    FPalette: array of TDEColor;
    procedure Collect(const AData: TChartDataTable; out Names: TChartStringArray;
      out Totals: TChartDoubleArray; out LinkSrc, LinkDst: TChartIntArray;
      out LinkAmt: TChartDoubleArray; out LinkCount: Integer);
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'radialbar' draws one ring of bars instead of a rectangle of columns: each
    row is an equal angular slot and the bar length carries the value. It is the
    shape a progress slide wants, and it survives very wide or very short cards
    where a column chart runs out of usable width. }
  TChartRadialBarSeries = class(TChartSeries)
  private
    FInner: Double;
    FGapDeg: Double;
    FStartAngle: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FMaxValue: Double;
    FValueFontSize: Double;
    FPalette: array of TDEColor;
    function RowColor(const Row, Rows: Integer): TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'rose' is the nightingale rose: equal angles, radius by value. The radius
    follows the square root by default so the area stays proportional to the
    number; linear=true exaggerates the top of the ranking instead. Compared
    with a pie it keeps the ranking visible without losing the small stages. }
  TChartRoseSeries = class(TChartSeries)
  private
    FInner: Double;
    FGapDeg: Double;
    FStartAngle: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FMaxValue: Double;
    FValueFontSize: Double;
    { False: radius follows the square root of the value, which keeps the area
      proportional to the number. True: the radius itself is proportional, which
      exaggerates the top of the ranking and hides the tail. }
    FRadiusLinear: Boolean;
    FPalette: array of TDEColor;
    function RowColor(const Row, Rows: Integer): TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;


  TChartTreemapSeries = class(TChartSeries)
  private
    FGap: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FPalette: array of TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartFunnelSeries = class(TChartSeries)
  private
    FGap: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FShowPercent: Boolean;
    FLabelSize: Double;
    FFillAlpha: Double;
    FPalette: array of TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'pyramid': the funnel flipped and cut into levels. A hierarchy slide wants
    a base that is widest, a top that is narrow and one band per level, so the
    widths come from the level rank by default (a hierarchy is about order, not
    magnitude) and `widthby=value` switches them to the measured values the way
    a sales pyramid does. }
  TChartPyramidSeries = class(TChartSeries)
  private
    FGap: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FLabelSize: Double;
    FFillAlpha: Double;
    FApex: Double;
    FWidthByValue: Boolean;
    FPalette: array of TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartSankeySeries = class(TChartSeries)
  private
    FTargetColumn: SystemString;
    FNodeWidth: Double;
    FGap: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FFillAlpha: Double;
    FPalette: array of TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartSunburstSeries = class(TChartSeries)
  private
    FInner: Double;
    FGap: Double;
    FShowLabels: Boolean;
    FLabelSize: Double;
    FCenterText: SystemString;
    FPalette: array of TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartBumpSeries = class(TChartMultiColumnSeries)
  private
    FShowLabels: Boolean;
    FMarkerSize: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartParallelSeries = class(TChartMultiColumnSeries)
  private
    FLineAlpha: Double;
    FShowLabels: Boolean;
    FSmooth: Boolean;
    { Set on every Draw, so a caller can tell a chart that was skipped because
      its column list resolved to one name from one that simply drew small. }
    FLastCols: Integer;
    FLastRows: Integer;
    FLastTop: Double;
    FLastBottom: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
    property LastCols: Integer read FLastCols;
    property LastRows: Integer read FLastRows;
    property LastTop: Double read FLastTop;
    property LastBottom: Double read FLastBottom;
  end;

procedure ChartResolveColumns(const Data: TChartDataTable; const Names: SystemString;
  out Cols: TChartColumnArray);

implementation

procedure ChartResolveColumns(const Data: TChartDataTable; const Names: SystemString;
  out Cols: TChartColumnArray);
var
  Items: TChartStringArray;
  i, N: Integer;
  Col: TChartColumn;
  List: SystemString;
begin
  SetLength(Cols, 0);
  if Data = nil then
    Exit;
  { The bars splitter only knows '|', while every script writes column lists
    with commas the way the y list is written. Both separators mean the same
    thing here, so a comma is folded into a bar before the split. }
  List := StringReplace(Names, ',', '|', [rfReplaceAll]);
  ChartSplitBars(List, Items);
  if Length(Items) = 0 then
    Exit;
  for i := 0 to High(Items) do
  begin
    if Items[i] = '' then
      Continue;
    Col := Data.FindColumn(Items[i]);
    if Col = nil then
      Continue;
    N := Length(Cols);
    SetLength(Cols, N + 1);
    Cols[N] := Col;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Multi-column base                                                            }
{ ---------------------------------------------------------------------------- }

constructor TChartMultiColumnSeries.Create;
begin
  inherited Create;
  FColumnNames := '';
  Marker := cmsNone;
end;

procedure TChartMultiColumnSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
var
  i: Integer;
begin
  inherited Prepare(AData, ARowCount);
  if not Valid then
    Exit;
  ChartResolveColumns(AData, FColumnNames, FCols);
  if Length(FCols) = 0 then
  begin
    { No columns parameter: fall back to the single Y column so the series is
      still usable with the plain AddSeries signature. }
    if YColumnRef <> nil then
    begin
      SetLength(FCols, 1);
      FCols[0] := YColumnRef;
    end;
  end;
  if Length(FCols) = 0 then
  begin
    MarkInvalid;
    Exit;
  end;
  for i := 0 to High(FCols) do
    if FCols[i] = nil then
      MarkInvalid;
end;

procedure TChartMultiColumnSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

function TChartMultiColumnSeries.ColCount: Integer;
begin
  Result := Length(FCols);
end;

function TChartMultiColumnSeries.ColAt(const Index: Integer): TChartColumn;
begin
  if (Index >= 0) and (Index < Length(FCols)) then
    Result := FCols[Index]
  else
    Result := nil;
end;

function TChartMultiColumnSeries.ColColor(const Index: Integer): TDEColor;
begin
  if Length(FPalette) = 0 then
    Exit(Color);
  Result := FPalette[Index mod Length(FPalette)];
end;

function TChartMultiColumnSeries.ColValue(const Index, Row: Integer): Double;
begin
  Result := ChartColumnNumber(ColAt(Index), Row, 0);
end;

function TChartMultiColumnSeries.ColTitle(const Index: Integer): SystemString;
begin
  if ColAt(Index) <> nil then
    Result := ColAt(Index).Name
  else
    Result := '';
end;

procedure TChartMultiColumnSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'columns') or SameText(ParamName, 'series') then
  begin
    FColumnNames := Value;
    MarkInvalid;
  end;
end;

function TChartMultiColumnSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'columns') or SameText(ParamName, 'series') then
    Result := FColumnNames
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartMultiColumnSeries.LegendItemCount: Integer;
begin
  { The board turns a columns= list into one series per column, and every one of
    them carries the whole list, which is why a grouped chart used to show the
    same key two or three times. Only the series anchored on the first column
    contributes legend entries. }
  if (YColumnRef <> nil) and (not SameText(YColumnRef.Name, ColTitle(0))) then
    Result := 0
  else if Length(FCols) > 1 then
    Result := Length(FCols)
  else
    Result := inherited LegendItemCount;
end;

function TChartMultiColumnSeries.LegendText(const Index: Integer): SystemString;
begin
  if Length(FCols) > 1 then
    Result := ColTitle(Index)
  else
    Result := inherited LegendText(Index);
end;

function TChartMultiColumnSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if Length(FCols) > 1 then
    Result := ColColor(Index)
  else
    Result := inherited LegendColor(Index);
end;

{ ---------------------------------------------------------------------------- }
{ radar                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TChartRadarSeries.Create;
begin
  inherited Create;
  FMaxValue := 0;
  FRings := 4;
  FShowLabels := True;
  FFillAlpha := 0.18;
  FMarkerSize := 3.0;
  LineWidth := 1.6;
end;

function TChartRadarSeries.SeriesTypeName: SystemString;
begin
  Result := 'radar';
end;

function TChartRadarSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartRadarSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'max') then
    FMaxValue := ChartStrToFloatDef(Value, FMaxValue)
  else if SameText(ParamName, 'rings') then
    FRings := Math.Max(1, ChartStrToIntDef(Value, FRings))
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'markersize') then
    FMarkerSize := ChartStrToFloatDef(Value, FMarkerSize);
end;

function TChartRadarSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'max') then
    Result := ChartFormatNumber(FMaxValue, 3)
  else if SameText(ParamName, 'rings') then
    Result := IntToStr(FRings)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'markersize') then
    Result := ChartFormatNumber(FMarkerSize, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRadarSeries.Draw(const Ctx: TChartDrawContext);
var
  i, C, N, R: Integer;
  DimLabels: TChartStringArray;
  Centre: TVec2;
  Radius, MaxV, Ang, V, Ratio: Double;
  Pts: TArrayVec2;
  RingColor, Fill, Stroke: TDEColor;
  Size: Double;
begin
  N := Ctx.Data.RowCount;
  if (N < 3) or (ColCount = 0) then
    Exit;

  Centre := ChartRectCentrePoint(Ctx.PlotRect);
  Radius := Math.Min(ChartRectWidth(Ctx.PlotRect), ChartRectHeight(Ctx.PlotRect)) * 0.40;

  MaxV := FMaxValue;
  if MaxV <= 0 then
  begin
    for i := 0 to N - 1 do
      for C := 0 to ColCount - 1 do
        if ColValue(C, i) > MaxV then
          MaxV := ColValue(C, i);
  end;
  if MaxV <= ChartEpsilon then
    MaxV := 1;

  SetLength(DimLabels, N);
  for i := 0 to N - 1 do
    DimLabels[i] := ChartColumnText(XColumnRef, i);

  { Rings and spokes. }
  RingColor := Ctx.Theme.GridColor;
  RingColor[3] := RingColor[3] * 0.65;
  for R := 1 to FRings do
  begin
    SetLength(Pts, N + 1);
    for i := 0 to N - 1 do
    begin
      Ang := -Pi / 2 + 2 * Pi * i / N;
      Pts[i] := ChartVec(Centre[0] + Radius * R / FRings * Cos(Ang),
        Centre[1] + Radius * R / FRings * Sin(Ang));
    end;
    Pts[N] := Pts[0];
    Ctx.Canvas.Polyline(Pts, RingColor, 0.8, False);
    SetLength(Pts, 0);
  end;

  for i := 0 to N - 1 do
  begin
    Ang := -Pi / 2 + 2 * Pi * i / N;
    Ctx.Canvas.Line(Centre, ChartVec(Centre[0] + Radius * Cos(Ang),
      Centre[1] + Radius * Sin(Ang)), RingColor, 0.8);
  end;

  Size := Ctx.Theme.TickFontSize;

  { One polygon per data column. }
  for C := 0 to ColCount - 1 do
  begin
    SetLength(Pts, N + 1);
    for i := 0 to N - 1 do
    begin
      Ang := -Pi / 2 + 2 * Pi * i / N;
      V := ColValue(C, i);
      Ratio := EnsureRange(V / MaxV, 0.0, 1.0);
      Pts[i] := ChartVec(Centre[0] + Radius * Ratio * Cos(Ang),
        Centre[1] + Radius * Ratio * Sin(Ang));
    end;
    Pts[N] := Pts[0];

    Fill := ColColor(C);
    Fill[3] := Fill[3] * FFillAlpha;
    if ColCount = 1 then
      Fill := ChartColor(Color[0], Color[1], Color[2], FFillAlpha)
    else
      Fill[3] := FFillAlpha;

    Ctx.Canvas.FillPolygon(Pts, Fill);
    Stroke := ColColor(C);
    if ColCount = 1 then
      Stroke := Color;
    Ctx.Canvas.Polyline(Pts, Stroke, LineWidth, False);

    if FMarkerSize > 0 then
      for i := 0 to N - 1 do
        Ctx.Canvas.Marker(Pts[i], cmsCircle, FMarkerSize, Stroke, Stroke, 0.6);
    SetLength(Pts, 0);
  end;

  if FShowLabels then
    for i := 0 to N - 1 do
    begin
      if DimLabels[i] = '' then
        Continue;
      Ang := -Pi / 2 + 2 * Pi * i / N;
      Ctx.Canvas.Text(ChartVec(Centre[0] + (Radius + 12) * Cos(Ang),
        Centre[1] + (Radius + 12) * Sin(Ang)), DimLabels[i], Size,
        Ctx.Theme.TickLabelColor,
        ctaCenter, ctbMiddle);
    end;
  SetLength(DimLabels, 0);
end;

{ ---------------------------------------------------------------------------- }
{ streamgraph                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartStreamGraphSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.82;
  FShowLabels := False;
  Marker := cmsNone;
end;

function TChartStreamGraphSeries.SeriesTypeName: SystemString;
begin
  Result := 'streamgraph';
end;

function TChartStreamGraphSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartStreamGraphSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i, C: Integer;
  Total, Lo, Hi: Double;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if (AData = nil) or (ColCount = 0) then
    Exit;
  { The bands are centred on zero, so the value range must cover both halves
    of the thickest slice. }
  for i := 0 to AData.RowCount - 1 do
  begin
    Total := 0;
    for C := 0 to ColCount - 1 do
      Total := Total + Abs(ColValue(C, i));
    Lo := -Total * 0.5;
    Hi := Total * 0.5;
    YRange.Include(Lo);
    YRange.Include(Hi);
  end;
end;

procedure TChartStreamGraphSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels);
end;

function TChartStreamGraphSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartStreamGraphSeries.Draw(const Ctx: TChartDrawContext);
var
  i, C, Rows: Integer;
  Top, Bottom: array of TArrayVec2;
  Total, Running, V: Double;
  Poly: TArrayVec2;
  Fill: TDEColor;
  Mid: Double;
begin
  Rows := Ctx.Data.RowCount;
  if (Rows < 2) or (ColCount = 0) then
    Exit;

  SetLength(Top, ColCount);
  SetLength(Bottom, ColCount);
  for C := 0 to ColCount - 1 do
  begin
    SetLength(Top[C], Rows);
    SetLength(Bottom[C], Rows);
  end;

  for i := 0 to Rows - 1 do
  begin
    Total := 0;
    for C := 0 to ColCount - 1 do
      Total := Total + Abs(ColValue(C, i));
    Running := -Total * 0.5;
    for C := 0 to ColCount - 1 do
    begin
      V := Abs(ColValue(C, i));
      Mid := Ctx.XAxis.ValueToPixel(XValue(i));
      Top[C][i] := ChartVec(Mid, Ctx.YAxis.ValueToPixel(Running + V));
      Bottom[C][i] := ChartVec(Mid, Ctx.YAxis.ValueToPixel(Running));
      Running := Running + V;
    end;
  end;

  for C := 0 to ColCount - 1 do
  begin
    SetLength(Poly, Rows * 2);
    for i := 0 to Rows - 1 do
      Poly[i] := Top[C][i];
    for i := 0 to Rows - 1 do
      Poly[Rows + i] := Bottom[C][Rows - 1 - i];
    Fill := ColColor(C);
    if ColCount = 1 then
      Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);
    Ctx.Canvas.FillPolygon(Poly, Fill);
    Ctx.Canvas.Polyline(Poly, ChartColorAlpha(ChartColorDarken(Fill, 0.3), 0.55), 0.8, True);
  end;

  if FShowLabels then
    for C := 0 to ColCount - 1 do
      Ctx.Canvas.Text(ChartVec(Ctx.PlotRect[1, 0] - 4, Ctx.PlotRect[0, 1] + 10 + C * 14),
        ColTitle(C), Ctx.Theme.TickFontSize, ColColor(C), ctaRight, ctbTop);

  SetLength(Top, 0);
  SetLength(Bottom, 0);
  SetLength(Poly, 0);
end;

{ ---------------------------------------------------------------------------- }
{ area100                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartArea100Series.Create;
begin
  inherited Create;
  FFillAlpha := 0.92;
  Marker := cmsNone;
end;

function TChartArea100Series.SeriesTypeName: SystemString;
begin
  Result := 'area100';
end;

function TChartArea100Series.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartArea100Series.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  X: Double;
begin
  if not Valid then
    Exit;
  { The axis is the percentage band, never the raw totals: inheriting the base
    range would let a 264 revenue column stretch the axis past 100 and squash
    every band into the bottom fifth of the plot. }
  YRange.Include(0);
  YRange.Include(100);
  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    X := XValue(i);
    XRange.Include(X);
  end;
end;

procedure TChartArea100Series.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartArea100Series.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartArea100Series.Draw(const Ctx: TChartDrawContext);
var
  i, C, Rows, N: Integer;
  Top, Bottom: array of TArrayVec2;
  Total, Running, V, Share: Double;
  Poly: TArrayVec2;
  Fill: TDEColor;
  X: Double;
begin
  Rows := Ctx.Data.RowCount;
  if (Rows < 2) or (ColCount = 0) then
    Exit;

  SetLength(Top, ColCount);
  SetLength(Bottom, ColCount);
  for C := 0 to ColCount - 1 do
  begin
    SetLength(Top[C], Rows);
    SetLength(Bottom[C], Rows);
  end;

  for i := 0 to Rows - 1 do
  begin
    Total := 0;
    for C := 0 to ColCount - 1 do
      Total := Total + Abs(ColValue(C, i));
    Running := 0;
    X := Ctx.XAxis.ValueToPixel(XValue(i));
    for C := 0 to ColCount - 1 do
    begin
      V := Abs(ColValue(C, i));
      if Total > ChartEpsilon then
        Share := V / Total * 100
      else
        Share := 0;
      Top[C][i] := ChartVec(X, Ctx.YAxis.ValueToPixel(Running + Share));
      Bottom[C][i] := ChartVec(X, Ctx.YAxis.ValueToPixel(Running));
      Running := Running + Share;
    end;
  end;

  for C := 0 to ColCount - 1 do
  begin
    SetLength(Poly, Rows * 2);
    N := 0;
    for i := 0 to Rows - 1 do
      if HasSample(i) then
      begin
        Poly[N] := Top[C][i];
        Inc(N);
      end;
    for i := 0 to Rows - 1 do
      if HasSample(Rows - 1 - i) then
      begin
        Poly[N] := Bottom[C][Rows - 1 - i];
        Inc(N);
      end;
    if N >= 3 then
    begin
      Fill := ColColor(C);
      if ColCount = 1 then
        Fill := Color;
      Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);
      Ctx.Canvas.FillPolygon(Poly, Fill);
      Ctx.Canvas.Polyline(Poly, ChartColorAlpha(ChartColorDarken(Fill, 0.34), 0.75), 0.9, True);
    end;
  end;
  SetLength(Poly, 0);
end;

{ ---------------------------------------------------------------------------- }
{ mekko                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartMekkoSeries.Create;
begin
  inherited Create;
  FShowLabels := True;
  FShowTotals := False;
  FSameWidth := False;
  FGap := 2;
  Marker := cmsNone;
end;

function TChartMekkoSeries.SeriesTypeName: SystemString;
begin
  Result := 'mekko';
end;

function TChartMekkoSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartMekkoSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showtotals') then
    FShowTotals := ChartStrToBoolDef(Value, FShowTotals)
  else if SameText(ParamName, 'samewidth') then
    FSameWidth := ChartStrToBoolDef(Value, FSameWidth)
  else if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 12.0);
  end;
end;

function TChartMekkoSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showtotals') then
    Result := ChartBoolText(FShowTotals)
  else if SameText(ParamName, 'samewidth') then
    Result := ChartBoolText(FSameWidth)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartMekkoSeries.RowTotal(const Row: Integer): Double;
var
  C: Integer;
begin
  Result := 0;
  for C := 0 to ColCount - 1 do
    Result := Result + Abs(ColValue(C, Row));
end;

procedure TChartMekkoSeries.Draw(const Ctx: TChartDrawContext);
var
  Row, Rows, C, Cols: Integer;
  All, Width, X, Y, H, SegH, Top, Bottom, Left, Right: Double;
  Rect: TRectV2;
  Fill, Edge, BottomFill: TDEColor;
  Size, EstW, BottomH, CX: Double;
  Txt: SystemString;
begin
  Rows := Ctx.Data.RowCount;
  Cols := ColCount;
  if (Rows < 1) or (Cols < 1) then
    Exit;

  { One series per columns= entry: only the one anchored on the first column
    draws, or the whole marimekko is painted once per column. }
  if (YColumnRef <> nil) and (not SameText(YColumnRef.Name, ColTitle(0))) then
    Exit;

  Left := Ctx.PlotRect[0, 0];
  Right := Ctx.PlotRect[1, 0];
  Top := Ctx.PlotRect[0, 1];
  Bottom := Ctx.PlotRect[1, 1];

  { The category strip at the foot of the card owns 22 px, capped so a short
    card keeps a plot. }
  Size := Ctx.Theme.TickFontSize;
  Bottom := Bottom - Math.Min(22, (Bottom - Top) * 0.22);
  Top := Top + 6;

  All := 0;
  for Row := 0 to Rows - 1 do
    if HasSample(Row) then
      All := All + RowTotal(Row);
  if All <= ChartEpsilon then
    Exit;

  X := Left;
  for Row := 0 to Rows - 1 do
  begin
    if not HasSample(Row) then
      Continue;
    if FSameWidth then
      Width := (Right - Left) / Rows
    else
      Width := (Right - Left) * RowTotal(Row) / All;
    if Width < 1 then
      Width := 1;

    Y := Bottom;
    for C := 0 to Cols - 1 do
    begin
      if RowTotal(Row) > ChartEpsilon then
        SegH := (Bottom - Top) * Abs(ColValue(C, Row)) / RowTotal(Row)
      else
        SegH := 0;
      if SegH <= 0 then
        Continue;
      H := SegH;
      if H > Y - Top then
        H := Y - Top;
      Rect := ChartRect(X + FGap * 0.5, Y - H, X + Width - FGap * 0.5, Y);
      Fill := ColColor(C);
      if Cols = 1 then
        Fill := Color;
      Edge := ChartColorDarken(Fill, 0.30);
      Ctx.Canvas.FillRectangle(Rect, Fill);
      Ctx.Canvas.Rectangle(Rect, Edge, 0.8);
      Y := Y - SegH;
    end;

    if FShowLabels then
    begin
      if XColumnRef <> nil then
        Txt := XColumnRef.Texts[Row]
      else
        Txt := '';
      if FShowTotals then
        Txt := Txt + ' ' + ChartFormatNumber(RowTotal(Row), 0);
      { Below the baseline the name sits on the plot background, which is fine on
        a light skin and muddy on a dark one. When the column is wide enough and
        its bottom band is tall enough, the name goes inside that band in the
        contrast colour instead; otherwise it stays below, where nothing clips
        it. }
      BottomFill := ColColor(0);
      if Cols = 1 then
        BottomFill := Color;
      EstW := Length(Txt) * Size * 0.72;
      if RowTotal(Row) > ChartEpsilon then
        BottomH := (Bottom - Top) * Abs(ColValue(0, Row)) / RowTotal(Row)
      else
        BottomH := 0;
      if (Width >= EstW + 10) and (BottomH >= Size * 1.6) then
        Ctx.Canvas.Text(ChartVec(X + Width * 0.5, Bottom - BottomH * 0.5), Txt,
          Size * 0.95, ChartContrastColor(BottomFill, Ctx.Theme.TextColor),
          ctaCenter, ctbMiddle)
      else
      begin
        { The last column ends at the plot edge, and a label centred on it runs
          past the card. With no text metric to ask, the estimate is used: the
          text right-aligns to that column's own edge when it would overflow. }
        CX := X + Width * 0.5;
        if CX + EstW * 0.5 > Ctx.PlotRect[1, 0] - 6 then
        begin
          CX := Math.Min(X + Width - 6, Ctx.PlotRect[1, 0] - 6);
          Ctx.Canvas.Text(ChartVec(CX, Bottom + 3), Txt, Size * 0.95,
            Ctx.Theme.TextColor, ctaRight, ctbTop);
        end
        else
        begin
          if CX - EstW * 0.5 < Ctx.PlotRect[0, 0] + 2 then
            CX := Ctx.PlotRect[0, 0] + 2 + EstW * 0.5;
          Ctx.Canvas.Text(ChartVec(CX, Bottom + 3), Txt, Size * 0.95,
            Ctx.Theme.TextColor, ctaCenter, ctbTop);
        end;
      end;
    end;
    X := X + Width;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ chord                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartClusterSeries.Create;
begin
  inherited Create;
  FGap := 0.10;
  FShowValues := False;
  FBarBorder := True;
  Marker := cmsNone;
end;

function TChartClusterSeries.SeriesTypeName: SystemString;
begin
  Result := 'cluster';
end;

procedure TChartClusterSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'gap') then
    FGap := EnsureRange(ChartStrToFloatDef(Value, FGap), 0.0, 0.6)
  else if SameText(ParamName, 'barborder') then
    FBarBorder := ChartStrToBoolDef(Value, FBarBorder)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues);
end;

function TChartClusterSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString = ''): SystemString;
begin
  if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartClusterSeries.Draw(const Ctx: TChartDrawContext);
var
  Row, Rows, C, Cols, i: Integer;
  X, Half, L, R, Slice, V, Y0, Y1, Base, T, Best, D: Double;
  Rect: TRectV2;
  Fill, Edge: TDEColor;
begin
  Rows := Ctx.Data.RowCount;
  Cols := ColCount;
  if (Rows < 1) or (Cols < 1) then
    Exit;

  { The board splits a columns= list into one series per column and every one of
    them carries the whole list, so only the series anchored on the first column
    paints; otherwise each cluster is drawn once per measure. }
  if (YColumnRef <> nil) and (not SameText(YColumnRef.Name, ColTitle(0))) then
    Exit;

  for Row := 0 to Rows - 1 do
  begin
    if not HasSample(Row) then
      Continue;

    X := XValue(Row);
    if Ctx.XAxis.Scale = casCategory then
      Half := 0.5
    else
    begin
      Best := 0;
      for i := 0 to Rows - 1 do
      begin
        if (i = Row) or (not HasSample(i)) then
          Continue;
        D := Abs(XValue(i) - X);
        if (D > ChartEpsilon) and ((Best = 0) or (D < Best)) then
          Best := D;
      end;
      if Best > 0 then
        Half := Best * 0.5
      else
        Half := 0.5;
    end;

    L := Ctx.XAxis.ValueToPixel(X - Half);
    R := Ctx.XAxis.ValueToPixel(X + Half);
    if L > R then
    begin
      T := L;
      L := R;
      R := T;
    end;
    Slice := (R - L) / Cols;
    if Slice < 1 then
      Continue;

    Y0 := Ctx.YAxis.ValueToPixel(0);
    for C := 0 to Cols - 1 do
    begin
      V := ColValue(C, Row);
      Base := 0;
      if Stacked then
      begin
        Base := Ctx.Stack.BaseOf(EffectiveStackGroup, Row, V);
        Ctx.Stack.Add(EffectiveStackGroup, Row, V);
      end;
      Y1 := Ctx.YAxis.ValueToPixel(V + Base);
      Fill := ColColor(C);
      if Cols = 1 then
        Fill := Color;
      Edge := ChartColorDarken(Fill, 0.30);
      Rect := ChartRect(L + Slice * C + Slice * FGap * 0.5,
        Math.Min(Y0, Y1), L + Slice * (C + 1) - Slice * FGap * 0.5,
        Math.Max(Y0, Y1));
      if ChartRectWidth(Rect) < 1 then
        Rect[1, 0] := Rect[0, 0] + 1;
      if ChartRectHeight(Rect) < 1 then
        Rect[1, 1] := Rect[0, 1] + 1;
      Ctx.Canvas.FillRectangle(Rect, Fill);
      if FBarBorder then
        Ctx.Canvas.Rectangle(Rect, Edge, 0.8);
      { A value label only where the bar can hold it: four grouped measures in
        a short card leave slabs three pixels wide, and text there would be noise. }
      if FShowValues and (Slice >= 22) and
        (ChartRectHeight(Rect) >= Ctx.Theme.TickFontSize * 2.0) then
        Ctx.Canvas.Text(ChartVec((Rect[0, 0] + Rect[1, 0]) * 0.5,
          Rect[0, 1] + Ctx.Theme.TickFontSize * 0.75),
          ChartFormatNumber(V, 0), Ctx.Theme.TickFontSize * 0.8,
          ChartContrastColor(Fill, Ctx.Theme.TextColor), ctaCenter, ctbTop);
    end;
  end;
end;

constructor TChartChordSeries.Create;
begin
  inherited Create;
  FTargetColumn := 'target';
  FInner := 0.74;
  FGapDeg := 2.0;
  FStartAngle := 90.0;
  FShowLabels := True;
  FShowNodes := True;
  FNodeFontSize := 0;
  FFillAlpha := 0.55;
  Marker := cmsNone;
end;

function TChartChordSeries.SeriesTypeName: SystemString;
begin
  Result := 'chord';
end;

function TChartChordSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartChordSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartChordSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  if not Valid then
    Exit;
  FTargetCol := ChartFindColumn(AData, FTargetColumn);
  FAmtCol := YColumnRef;
  if (FTargetCol = nil) or (FAmtCol = nil) or (XColumnRef = nil) then
    MarkInvalid;
end;

procedure TChartChordSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'target') or SameText(ParamName, 'targetcolumn') then
    FTargetColumn := Value
  else if SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FInner);
    FInner := EnsureRange(V, 0.0, 0.95);
  end
  else if SameText(ParamName, 'gap') then
    FGapDeg := EnsureRange(ChartStrToFloatDef(Value, FGapDeg), 0.0, 20.0)
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'fillalpha') then
    FFillAlpha := EnsureRange(ChartStrToFloatDef(Value, FFillAlpha), 0.05, 1.0)
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'shownodes') then
    FShowNodes := ChartStrToBoolDef(Value, FShowNodes)
  else if SameText(ParamName, 'valuefontsize') then
    FNodeFontSize := Math.Max(0, ChartStrToFloatDef(Value, FNodeFontSize));
end;

function TChartChordSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'target') or SameText(ParamName, 'targetcolumn') then
    Result := FTargetColumn
  else if SameText(ParamName, 'fillalpha') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FInner, 3)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGapDeg, 2)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'shownodes') then
    Result := ChartBoolText(FShowNodes)
  else if SameText(ParamName, 'valuefontsize') then
    Result := ChartFormatNumber(FNodeFontSize, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartChordSeries.Collect(const AData: TChartDataTable;
  out Names: TChartStringArray; out Totals: TChartDoubleArray;
  out LinkSrc, LinkDst: TChartIntArray; out LinkAmt: TChartDoubleArray;
  out LinkCount: Integer);
var
  i, J, N: Integer;
  S, T: SystemString;
  A: Double;

  function NodeIndex(const AN: SystemString): Integer;
  var
    K: Integer;
  begin
    Result := -1;
    for K := 0 to N - 1 do
      if SameText(Names[K], AN) then
        Exit(K);
    SetLength(Names, N + 1);
    Names[N] := AN;
    SetLength(Totals, N + 1);
    Totals[N] := 0;
    Result := N;
    Inc(N);
  end;

begin
  Names := nil;
  Totals := nil;
  LinkSrc := nil;
  LinkDst := nil;
  LinkAmt := nil;
  LinkCount := 0;
  if (XColumnRef = nil) or (FTargetCol = nil) or (FAmtCol = nil) then
    Exit;

  N := 0;
  for i := 0 to AData.RowCount - 1 do
  begin
    if (XColumnRef.Texts[i] = '') or (FTargetCol.Texts[i] = '') then
      Continue;
    if not FAmtCol.HasValue(i) then
      Continue;
    S := XColumnRef.Texts[i];
    T := FTargetCol.Texts[i];
    A := ChartColumnNumber(FAmtCol, i, 0);
    if Abs(A) <= ChartEpsilon then
      Continue;
    J := NodeIndex(S);
    Totals[J] := Totals[J] + Abs(A);
    J := NodeIndex(T);
    Totals[J] := Totals[J] + Abs(A);
    SetLength(LinkSrc, LinkCount + 1);
    SetLength(LinkDst, LinkCount + 1);
    SetLength(LinkAmt, LinkCount + 1);
    LinkSrc[LinkCount] := NodeIndex(S);
    LinkDst[LinkCount] := NodeIndex(T);
    LinkAmt[LinkCount] := Abs(A);
    Inc(LinkCount);
  end;

  { A self link would allocate the same angle twice on one node; drop it, the
    ring has no way to draw a loop back onto itself. }
  J := 0;
  for i := 0 to LinkCount - 1 do
    if LinkSrc[i] <> LinkDst[i] then
    begin
      LinkSrc[J] := LinkSrc[i];
      LinkDst[J] := LinkDst[i];
      LinkAmt[J] := LinkAmt[i];
      Inc(J);
    end;
  LinkCount := J;
end;

procedure TChartChordSeries.Draw(const Ctx: TChartDrawContext);
var
  Names: TChartStringArray;
  Totals: TChartDoubleArray;
  LinkSrc, LinkDst: TChartIntArray;
  LinkAmt: TChartDoubleArray;
  LinkCount, Nodes, Li, Src, Dst, K, Steps: Integer;
  All, CX, CY, ROut, RIn, RMid, Span, Gap, T: Double;
  Angles, Spans, Used: TChartDoubleArray;
  A0, A1, B0, B1, Deg, Rad: Double;
  Pts, Ribbon: TArrayVec2;
  Fill, C2: TDEColor;
  Size: Double;
  Txt: SystemString;
begin
  Collect(Ctx.Data, Names, Totals, LinkSrc, LinkDst, LinkAmt, LinkCount);
  Nodes := Length(Names);
  if (Nodes < 2) or (LinkCount = 0) then
    Exit;

  CX := (Ctx.PlotRect[0, 0] + Ctx.PlotRect[1, 0]) * 0.5;
  CY := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  ROut := Math.Min(Ctx.PlotRect[1, 0] - Ctx.PlotRect[0, 0],
    Ctx.PlotRect[1, 1] - Ctx.PlotRect[0, 1]) * 0.42;
  if ROut < 8 then
    Exit;
  RIn := ROut * FInner;
  RMid := (ROut + RIn) * 0.5;

  All := 0;
  for K := 0 to Nodes - 1 do
    All := All + Totals[K];
  if All <= ChartEpsilon then
    Exit;

  Gap := FGapDeg;
  Span := 360 - Gap * Nodes;
  if Span < 90 then
  begin
    Gap := 1;
    Span := 360 - Gap * Nodes;
  end;
  if Span < 60 then
  begin
    Gap := 0;
    Span := 360;
  end;

  SetLength(Angles, Nodes);
  SetLength(Spans, Nodes);
  SetLength(Used, Nodes);
  T := FStartAngle;
  for K := 0 to Nodes - 1 do
  begin
    Angles[K] := T;
    Spans[K] := Span * Totals[K] / All;
    if Spans[K] < 0.5 then
      Spans[K] := 0.5;
    T := T - Spans[K] - Gap;
    Used[K] := 0;
  end;

  { The ring: one sector per node, inner radius out to the outer one. }
  Steps := 24;
  for K := 0 to Nodes - 1 do
  begin
    SetLength(Pts, (Steps + 1) * 2);
    A0 := Angles[K];
    A1 := A0 - Spans[K];
    for Li := 0 to Steps do
    begin
      Deg := A0 + (A1 - A0) * Li / Steps;
      Rad := DegToRad(Deg);
      Pts[Li] := ChartVec(CX + ROut * Cos(Rad), CY + ROut * Sin(Rad));
      Pts[Steps + 1 + Li] := ChartVec(CX + RIn * Cos(Rad), CY + RIn * Sin(Rad));
    end;
    if Length(FPalette) > 0 then
      Fill := FPalette[K mod Length(FPalette)]
    else
      Fill := Color;
    Ctx.Canvas.FillPolygon(Pts, Fill);
    if FShowNodes then
      Ctx.Canvas.Polyline(Pts, ChartColorDarken(Fill, 0.30), 0.8, True);
  end;

  { Ribbons: each link owns a sub-arc on both ends, allocated sequentially so
    two links never overdraw the same angle. The band itself is two quadratic
    curves through the centre, which is the bow a chord diagram draws. }
  for Li := 0 to LinkCount - 1 do
  begin
    Src := LinkSrc[Li];
    Dst := LinkDst[Li];
    if (Totals[Src] <= ChartEpsilon) or (Totals[Dst] <= ChartEpsilon) then
      Continue;

    A0 := Angles[Src] - Spans[Src] * Used[Src] / Totals[Src];
    A1 := A0 - Spans[Src] * LinkAmt[Li] / Totals[Src];
    Used[Src] := Used[Src] + LinkAmt[Li];

    B0 := Angles[Dst] - Spans[Dst] * Used[Dst] / Totals[Dst];
    B1 := B0 - Spans[Dst] * LinkAmt[Li] / Totals[Dst];
    Used[Dst] := Used[Dst] + LinkAmt[Li];

    SetLength(Ribbon, (Steps + 1) * 2);
    for K := 0 to Steps do
    begin
      T := K / Steps;
      Deg := DegToRad(A0);
      Rad := DegToRad(B0);
      Ribbon[K] := ChartVec(
        (1 - T) * (1 - T) * (CX + RMid * Cos(Deg)) + 2 * (1 - T) * T * CX +
        T * T * (CX + RMid * Cos(Rad)),
        (1 - T) * (1 - T) * (CY + RMid * Sin(Deg)) + 2 * (1 - T) * T * CY +
        T * T * (CY + RMid * Sin(Rad)));
    end;
    for K := 0 to Steps do
    begin
      T := 1 - K / Steps;
      Deg := DegToRad(A1);
      Rad := DegToRad(B1);
      Ribbon[Steps + 1 + K] := ChartVec(
        (1 - T) * (1 - T) * (CX + RMid * Cos(Deg)) + 2 * (1 - T) * T * CX +
        T * T * (CX + RMid * Cos(Rad)),
        (1 - T) * (1 - T) * (CY + RMid * Sin(Deg)) + 2 * (1 - T) * T * CY +
        T * T * (CY + RMid * Sin(Rad)));
    end;

    if Length(FPalette) > 0 then
      C2 := FPalette[Src mod Length(FPalette)]
    else
      C2 := Color;
    { The canvas ignores an alpha channel on a fill, so the ribbon is mixed with
      the plot background instead: an opaque band still lets the links behind it
      read through. }
    Fill := ChartColorMix(Ctx.Theme.PlotBackground, C2,
      EnsureRange(FFillAlpha, 0.05, 1.0));
    Fill[3] := 1.0;
    Ctx.Canvas.FillPolygon(Ribbon, Fill);
  end;

  if FShowLabels then
  begin
    Size := FNodeFontSize;
    if Size <= 0 then
      Size := Ctx.Theme.TickFontSize * 0.92;
    for K := 0 to Nodes - 1 do
    begin
      Deg := Angles[K] - Spans[K] * 0.5;
      Rad := DegToRad(Deg);
      Txt := Names[K];
      { Anchor the label at the ring edge and let it grow outward, on the side
        it belongs to: centred text on a narrow sector hangs back over the ring
        and collides with the arc it is naming. }
      if Cos(Rad) >= 0 then
        Ctx.Canvas.Text(ChartVec(CX + (ROut + 4) * Cos(Rad),
          CY + (ROut + 4) * Sin(Rad)), Txt, Size,
          Ctx.Theme.TextColor, ctaLeft, ctbMiddle)
      else
        Ctx.Canvas.Text(ChartVec(CX + (ROut + 4) * Cos(Rad),
          CY + (ROut + 4) * Sin(Rad)), Txt, Size,
          Ctx.Theme.TextColor, ctaRight, ctbMiddle);
    end;
  end;

  SetLength(Pts, 0);
  SetLength(Ribbon, 0);
end;
{ radialbar / rose                                                             }
{ ---------------------------------------------------------------------------- }

constructor TChartRadialBarSeries.Create;
begin
  inherited Create;
  FInner := 0.34;
  FGapDeg := 2.0;
  FStartAngle := 90.0;
  FShowLabels := True;
  FShowValues := False;
  FMaxValue := 0;
  FValueFontSize := 0;
  Marker := cmsNone;
end;

function TChartRadialBarSeries.SeriesTypeName: SystemString;
begin
  Result := 'radialbar';
end;

function TChartRadialBarSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartRadialBarSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

function TChartRadialBarSeries.RowColor(const Row, Rows: Integer): TDEColor;
begin
  if Length(FPalette) > 0 then
    Result := FPalette[Row mod Length(FPalette)]
  else if Rows > 0 then
    Result := ChartColorRamp(Color, ChartColorDarken(Color, 0.55), Row / Rows)
  else
    Result := Color;
end;

procedure TChartRadialBarSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FInner);
    FInner := EnsureRange(V, 0.0, 0.85);
  end
  else if SameText(ParamName, 'gap') then
    FGapDeg := EnsureRange(ChartStrToFloatDef(Value, FGapDeg), 0.0, 20.0)
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)

  else if SameText(ParamName, 'max') then
    FMaxValue := Math.Max(0, ChartStrToFloatDef(Value, FMaxValue))
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'valuefontsize') then
    FValueFontSize := Math.Max(0, ChartStrToFloatDef(Value, FValueFontSize));
end;

function TChartRadialBarSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FInner, 3)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGapDeg, 2)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'max') then
    Result := ChartFormatNumber(FMaxValue, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'valuefontsize') then
    Result := ChartFormatNumber(FValueFontSize, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRadialBarSeries.Draw(const Ctx: TChartDrawContext);
var
  Row, Rows, S, Steps: Integer;
  CX, CY, RMax, RIn, Span, A0, A1, A, V, MaxV, Len, R0, R1: Double;
  Pts: TArrayVec2;
  Fill, Edge: TDEColor;
  Size: Double;
  Rad, Deg, MidR: Double;
  Txt: SystemString;
begin
  Rows := Ctx.Data.RowCount;
  if Rows < 1 then
    Exit;

  CX := (Ctx.PlotRect[0, 0] + Ctx.PlotRect[1, 0]) * 0.5;
  CY := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  RMax := Math.Min(Ctx.PlotRect[1, 0] - Ctx.PlotRect[0, 0],
    Ctx.PlotRect[1, 1] - Ctx.PlotRect[0, 1]) * 0.46;
  if RMax < 4 then
    Exit;
  RIn := RMax * FInner;

  MaxV := FMaxValue;
  if MaxV <= 0 then
    for Row := 0 to Rows - 1 do
      if HasSample(Row) then
        MaxV := Math.Max(MaxV, Abs(YValue(Row)));
  if MaxV <= ChartEpsilon then
    MaxV := 1;

  Span := 360 / Rows;
  Steps := Math.Max(4, Trunc(Span * 0.9));
  Size := FValueFontSize;
  if Size <= 0 then
    Size := Ctx.Theme.TickFontSize * 0.92;

  for Row := 0 to Rows - 1 do
  begin
    if not HasSample(Row) then
      Continue;
    V := Abs(YValue(Row));
    A0 := FStartAngle - Row * Span + FGapDeg * 0.5;
    A1 := A0 - (Span - FGapDeg);
    Len := (RMax - RIn) * EnsureRange(V / MaxV, 0.0, 1.0);
    R0 := RIn;
    R1 := RIn + Len;
    if R1 - R0 < 1.5 then
      R1 := R0 + 1.5;

    SetLength(Pts, (Steps + 1) * 2);
    for S := 0 to Steps do
    begin
      Deg := A0 + (A1 - A0) * S / Steps;
      Rad := DegToRad(Deg);
      Pts[S] := ChartVec(CX + R1 * Cos(Rad), CY + R1 * Sin(Rad));
      Pts[Steps + 1 + S] := ChartVec(CX + R0 * Cos(Rad), CY + R0 * Sin(Rad));
    end;
    for S := 0 to Steps do
    begin
      Deg := A0 + (A1 - A0) * S / Steps;
      Rad := DegToRad(Deg);
      Pts[S] := ChartVec(CX + R1 * Cos(Rad), CY + R1 * Sin(Rad));
    end;

    Fill := RowColor(Row, Rows);
    Edge := ChartColorDarken(Fill, 0.30);
    Ctx.Canvas.FillPolygon(Pts, Fill);
    Ctx.Canvas.Polyline(Pts, Edge, 0.9, True);

    MidR := (R0 + R1) * 0.5;
    Deg := (A0 + A1) * 0.5;
    Rad := DegToRad(Deg);
    if FShowValues then
      Ctx.Canvas.Text(ChartVec(CX + (R1 + Size * 0.9) * Cos(Rad),
        CY + (R1 + Size * 0.9) * Sin(Rad)), IntToStr(Round(V)),
        Size, Ctx.Theme.TextColor, ctaCenter, ctbMiddle)
    else if FShowLabels then
    begin
      Txt := '';
      if XColumnRef <> nil then
        Txt := XColumnRef.Texts[Row];
      { A label at mid-radius has to fit inside its own slice, and a slice for a
        low share is narrow enough that "ERRORS" spills over its neighbours. The
        names go on one circle outside the ring instead, where the angular room
        belongs to the gap between slots and not to the share. }
      Ctx.Canvas.Text(ChartVec(CX + (RMax + Size * 1.1) * Cos(Rad),
        CY + (RMax + Size * 1.1) * Sin(Rad)), Txt, Size,
        Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
    end;
  end;
  SetLength(Pts, 0);
end;

constructor TChartRoseSeries.Create;
begin
  inherited Create;
  FInner := 0.0;
  FGapDeg := 1.5;
  FStartAngle := 90.0;
  FShowLabels := True;
  FShowValues := False;
  FMaxValue := 0;
  FValueFontSize := 0;
  FRadiusLinear := False;
  Marker := cmsNone;
end;

function TChartRoseSeries.SeriesTypeName: SystemString;
begin
  Result := 'rose';
end;

function TChartRoseSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartRoseSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

function TChartRoseSeries.RowColor(const Row, Rows: Integer): TDEColor;
begin
  if Length(FPalette) > 0 then
    Result := FPalette[Row mod Length(FPalette)]
  else if Rows > 0 then
    Result := ChartColorRamp(Color, ChartColorDarken(Color, 0.55), Row / Rows)
  else
    Result := Color;
end;

procedure TChartRoseSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FInner);
    FInner := EnsureRange(V, 0.0, 0.85);
  end
  else if SameText(ParamName, 'gap') then
    FGapDeg := EnsureRange(ChartStrToFloatDef(Value, FGapDeg), 0.0, 20.0)
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'max') then
    FMaxValue := Math.Max(0, ChartStrToFloatDef(Value, FMaxValue))
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'valuefontsize') then
    FValueFontSize := Math.Max(0, ChartStrToFloatDef(Value, FValueFontSize))
  else if SameText(ParamName, 'linear') or SameText(ParamName, 'linearmode') then
    FRadiusLinear := ChartStrToBoolDef(Value, FRadiusLinear);
end;

function TChartRoseSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FInner, 3)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGapDeg, 2)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'max') then
    Result := ChartFormatNumber(FMaxValue, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'valuefontsize') then
    Result := ChartFormatNumber(FValueFontSize, 2)
  else if SameText(ParamName, 'linear') or SameText(ParamName, 'linearmode') then
    Result := ChartBoolText(FRadiusLinear)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRoseSeries.Draw(const Ctx: TChartDrawContext);
var
  Row, Rows, S, Steps: Integer;
  CX, CY, RMax, A0, A1, Deg, Rad, V, MaxV, R, RIn: Double;
  Pts: TArrayVec2;
  Poly: TArrayVec2;
  Fill, Edge: TDEColor;
  Size: Double;
  Txt: SystemString;
begin
  Rows := Ctx.Data.RowCount;
  if Rows < 1 then
    Exit;

  CX := (Ctx.PlotRect[0, 0] + Ctx.PlotRect[1, 0]) * 0.5;
  CY := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  RMax := Math.Min(Ctx.PlotRect[1, 0] - Ctx.PlotRect[0, 0],
    Ctx.PlotRect[1, 1] - Ctx.PlotRect[0, 1]) * 0.46;
  if RMax < 4 then
    Exit;
  RIn := RMax * FInner;

  MaxV := FMaxValue;
  if MaxV <= 0 then
    for Row := 0 to Rows - 1 do
      if HasSample(Row) then
        MaxV := Math.Max(MaxV, Abs(YValue(Row)));
  if MaxV <= ChartEpsilon then
    MaxV := 1;

  Steps := Math.Max(4, Trunc(360 / Rows * 0.9));
  Size := FValueFontSize;
  if Size <= 0 then
    Size := Ctx.Theme.TickFontSize * 0.92;

  for Row := 0 to Rows - 1 do
  begin
    if not HasSample(Row) then
      Continue;
    V := Abs(YValue(Row));
    A0 := FStartAngle - Row * (360 / Rows) + FGapDeg * 0.5;
    A1 := A0 - (360 / Rows - FGapDeg);
    { Area proportional by default: the radius takes the square root of the
      share, so a stage that is a ninth of the top still keeps a visible wedge. }
    if FRadiusLinear then
      R := RIn + (RMax - RIn) * EnsureRange(V / MaxV, 0.0, 1.0)
    else
      R := RIn + (RMax - RIn) * Sqrt(EnsureRange(V / MaxV, 0.0, 1.0));
    if R - RIn < 1.5 then
      R := RIn + 1.5;

    { The slice is a closed wedge: centre, outer arc, centre again. Keeping the
      inner radius at zero for the classic rose is just the degenerate case. }
    SetLength(Poly, Steps + 3);
    Poly[0] := ChartVec(CX + RIn * Cos(DegToRad(A0)), CY + RIn * Sin(DegToRad(A0)));
    for S := 0 to Steps do
    begin
      Deg := A0 + (A1 - A0) * S / Steps;
      Rad := DegToRad(Deg);
      Poly[1 + S] := ChartVec(CX + R * Cos(Rad), CY + R * Sin(Rad));
    end;
    Poly[Steps + 2] := ChartVec(CX + RIn * Cos(DegToRad(A1)), CY + RIn * Sin(DegToRad(A1)));

    Fill := RowColor(Row, Rows);
    Edge := ChartColorDarken(Fill, 0.30);
    Ctx.Canvas.FillPolygon(Poly, Fill);
    Ctx.Canvas.Polyline(Poly, Edge, 0.9, True);

    Deg := (A0 + A1) * 0.5;
    Rad := DegToRad(Deg);
    if FShowValues then
      Ctx.Canvas.Text(ChartVec(CX + (R + Size * 0.9) * Cos(Rad),
        CY + (R + Size * 0.9) * Sin(Rad)), IntToStr(Round(V)),
        Size, Ctx.Theme.TextColor, ctaCenter, ctbMiddle)
    else if FShowLabels then
    begin
      Txt := '';
      if XColumnRef <> nil then
        Txt := XColumnRef.Texts[Row];
      Ctx.Canvas.Text(ChartVec(CX + (R + Size * 0.8) * Cos(Rad),
        CY + (R + Size * 0.8) * Sin(Rad)), Txt,
        Size, Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
    end;
  end;
  SetLength(Pts, 0);
  SetLength(Poly, 0);
end;

{ ---------------------------------------------------------------------------- }
{ treemap                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TChartTreemapSeries.Create;
begin
  inherited Create;
  FGap := 3;
  FShowLabels := True;
  FShowValues := True;
  Marker := cmsNone;
end;

function TChartTreemapSeries.SeriesTypeName: SystemString;
begin
  Result := 'treemap';
end;

function TChartTreemapSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartTreemapSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartTreemapSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 20.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues);
end;

function TChartTreemapSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartTreemapSeries.Draw(const Ctx: TChartDrawContext);
var
  Values: array of Double;
  Labels_: TChartStringArray;
  i, j, N: Integer;
  TmpV: Double;
  TmpS: SystemString;
  Remaining, Frac, W, H: Double;
  R, Tile: TRectV2;
  Horizontal: Boolean;
  Size: Double;
  Fill: TDEColor;
  FillRect: TRectV2;
begin
  N := 0;
  SetLength(Values, 0);
  SetLength(Labels_, 0);
  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if YValue(i) <= 0 then
      Continue;
    SetLength(Values, N + 1);
    SetLength(Labels_, N + 1);
    Values[N] := YValue(i);
    Labels_[N] := ChartColumnText(XColumnRef, i);
    Inc(N);
  end;
  if N = 0 then
    Exit;

  { Descending order keeps the largest tile at the top-left corner, which is
    what makes a treemap readable. }
  for i := 1 to N - 1 do
  begin
    TmpV := Values[i];
    TmpS := Labels_[i];
    j := i - 1;
    while (j >= 0) and (Values[j] < TmpV) do
    begin
      Values[j + 1] := Values[j];
      Labels_[j + 1] := Labels_[j];
      Dec(j);
    end;
    Values[j + 1] := TmpV;
    Labels_[j + 1] := TmpS;
  end;

  Remaining := 0;
  for i := 0 to N - 1 do
    Remaining := Remaining + Values[i];

  R := Ctx.PlotRect;
  W := ChartRectWidth(R);
  H := ChartRectHeight(R);
  Horizontal := W >= H;
  Size := Ctx.Theme.TickFontSize;

  for i := 0 to N - 1 do
  begin
    if Remaining <= ChartEpsilon then
      Break;
    Frac := Values[i] / Remaining;
    if Horizontal then
    begin
      Tile := ChartRect(R[0, 0], R[0, 1], R[0, 0] + W * Frac, R[1, 1]);
      R[0, 0] := Tile[1, 0];
      W := R[1, 0] - R[0, 0];
    end
    else
    begin
      Tile := ChartRect(R[0, 0], R[0, 1], R[1, 0], R[0, 1] + H * Frac);
      R[0, 1] := Tile[1, 1];
      H := R[1, 1] - R[0, 1];
    end;

    FillRect := ChartRect(Tile[0, 0] + FGap, Tile[0, 1] + FGap,
      Tile[1, 0] - FGap, Tile[1, 1] - FGap);
    if (ChartRectWidth(FillRect) < 3) or (ChartRectHeight(FillRect) < 3) then
      Continue;

    if Length(FPalette) > 0 then
      Fill := FPalette[i mod Length(FPalette)]
    else
      Fill := Color;
    Ctx.Canvas.FillRectangle(FillRect, Fill);
    Ctx.Canvas.Rectangle(FillRect, ChartColorAlpha(Ctx.Theme.PlotBackground, 0.55), 1.2);

    if FShowLabels then
    begin
      if FShowValues then
        Ctx.Canvas.Text(FillRect, Format('%s%s', [Labels_[i],
          #13#10 + ChartFormatNumber(Values[i], 0)]), Size * 1.05,
          ChartContrastColor(Fill, Ctx.Theme.TextColor), True)
      else
        Ctx.Canvas.Text(FillRect, Labels_[i], Size * 1.05,
          ChartContrastColor(Fill, Ctx.Theme.TextColor), True);
    end;

    Remaining := Remaining - Values[i];
    Horizontal := not Horizontal;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ funnel                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartFunnelSeries.Create;
begin
  inherited Create;
  FGap := 5;
  FShowLabels := True;
  FShowValues := True;
  FShowPercent := True;
  FLabelSize := 0;
  FFillAlpha := 1.0;
  Marker := cmsNone;
end;

function TChartFunnelSeries.SeriesTypeName: SystemString;
begin
  Result := 'funnel';
end;

function TChartFunnelSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartFunnelSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartFunnelSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 30.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'showpercent') then
    FShowPercent := ChartStrToBoolDef(Value, FShowPercent)
  else if SameText(ParamName, 'labelsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartFunnelSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'showpercent') then
    Result := ChartBoolText(FShowPercent)
  else if SameText(ParamName, 'labelsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartFunnelSeries.Draw(const Ctx: TChartDrawContext);
var
  Values: array of Double;
  Labels_: TChartStringArray;
  N, i: Integer;
  MaxV, Total, StageH, W0, W1, CenterX, Y0, Y1, Size, MaxW, MaxH: Double;
  Pts: TArrayVec2;
  Fill, Side: TDEColor;
  MidText: SystemString;
begin
  N := 0;
  SetLength(Values, 0);
  SetLength(Labels_, 0);
  MaxV := 0;
  Total := 0;
  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if YValue(i) <= 0 then
      Continue;
    SetLength(Values, N + 1);
    SetLength(Labels_, N + 1);
    Values[N] := YValue(i);
    Labels_[N] := ChartColumnText(XColumnRef, i);
    if Values[N] > MaxV then
      MaxV := Values[N];
    Total := Total + Values[N];
    Inc(N);
  end;
  if (N = 0) or (MaxV <= ChartEpsilon) then
    Exit;

  if FLabelSize > 0 then
    Size := FLabelSize
  else
    Size := Ctx.Theme.FontSize;
  MaxW := ChartRectWidth(Ctx.PlotRect) * 0.86;
  MaxH := ChartRectHeight(Ctx.PlotRect) * 0.86;
  StageH := (MaxH - FGap * (N - 1)) / N;
  if StageH < 6 then
    StageH := MaxH / N;
  CenterX := ChartRectCentrePoint(Ctx.PlotRect)[0];
  Y0 := ChartRectCentrePoint(Ctx.PlotRect)[1] - MaxH * 0.5;

  for i := 0 to N - 1 do
  begin
    W0 := MaxW * Values[i] / MaxV;
    if i < N - 1 then
      W1 := MaxW * Values[i + 1] / MaxV
    else
      W1 := W0 * 0.9;
    Y1 := Y0 + StageH;

    if Length(FPalette) > 0 then
      Fill := FPalette[i mod Length(FPalette)]
    else
      Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);
    Side := ChartColorDarken(Fill, 0.28);

    { A thin side face gives the flat funnel the same solid read as funnel3d. }
    SetLength(Pts, 4);
    Pts[0] := ChartVec(CenterX + W0 * 0.5, Y0);
    Pts[1] := ChartVec(CenterX + W1 * 0.5, Y1);
    Pts[2] := ChartVec(CenterX + W1 * 0.5 + 6, Y1 - 4);
    Pts[3] := ChartVec(CenterX + W0 * 0.5 + 6, Y0 - 4);
    Ctx.Canvas.FillPolygon(Pts, Side);

    SetLength(Pts, 4);
    Pts[0] := ChartVec(CenterX - W0 * 0.5, Y0);
    Pts[1] := ChartVec(CenterX + W0 * 0.5, Y0);
    Pts[2] := ChartVec(CenterX + W1 * 0.5, Y1);
    Pts[3] := ChartVec(CenterX - W1 * 0.5, Y1);
    Ctx.Canvas.FillPolygon(Pts, Fill);
    Ctx.Canvas.Polyline(Pts, ChartColorDarken(Fill, 0.22), 0.8, True);

    MidText := '';
    if FShowLabels then
      MidText := Labels_[i];
    if FShowValues then
    begin
      if FShowPercent and (Total > 0) then
        MidText := Trim(MidText + ' ' + Format('%s (%.1f%%)',
          [ChartFormatNumber(Values[i], 0), Values[i] / Total * 100]))
      else
        MidText := Trim(MidText + ' ' + ChartFormatNumber(Values[i], 0));
    end;
    if MidText <> '' then
      Ctx.Canvas.Text(ChartVec(CenterX, (Y0 + Y1) * 0.5), MidText, Size,
        ChartContrastColor(Fill, Ctx.Theme.TextColor), ctaCenter, ctbMiddle);

    Y0 := Y1 + FGap;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ pyramid                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TChartPyramidSeries.Create;
begin
  inherited Create;
  FGap := 3;
  FShowLabels := True;
  FShowValues := True;
  FLabelSize := 0;
  FFillAlpha := 1.0;
  FApex := 0.16;
  FWidthByValue := False;
  Marker := cmsNone;
end;

function TChartPyramidSeries.SeriesTypeName: SystemString;
begin
  Result := 'pyramid';
end;

function TChartPyramidSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartPyramidSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartPyramidSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 30.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'labelsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'apex') then
  begin
    V := ChartStrToFloatDef(Value, FApex);
    FApex := EnsureRange(V, 0.0, 0.9);
  end
  else if SameText(ParamName, 'widthby') then
    FWidthByValue := (Value <> '') and (Value[1] in ['v', 'V']);
end;

function TChartPyramidSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'labelsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'apex') then
    Result := ChartFormatNumber(FApex, 3)
  else if SameText(ParamName, 'widthby') then
  begin
    if FWidthByValue then
      Result := 'value'
    else
      Result := 'rank';
  end
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartPyramidSeries.Draw(const Ctx: TChartDrawContext);
var
  Values: array of Double;
  Labels_: TChartStringArray;
  N, i: Integer;
  MaxV, StageH, W0, W1, CenterX, Y0, Y1, Size, MaxW, MaxH, T: Double;
  Pts: TArrayVec2;
  Fill, Side: TDEColor;
  MidText: SystemString;
begin
  N := 0;
  SetLength(Values, 0);
  SetLength(Labels_, 0);
  MaxV := 0;
  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    SetLength(Values, N + 1);
    SetLength(Labels_, N + 1);
    Values[N] := YValue(i);
    Labels_[N] := ChartColumnText(XColumnRef, i);
    if Values[N] > MaxV then
      MaxV := Values[N];
    Inc(N);
  end;
  if N = 0 then
    Exit;
  if MaxV <= ChartEpsilon then
    MaxV := 1;

  if FLabelSize > 0 then
    Size := FLabelSize
  else
    Size := Ctx.Theme.FontSize;
  MaxW := ChartRectWidth(Ctx.PlotRect) * 0.86;
  MaxH := ChartRectHeight(Ctx.PlotRect) * 0.86;
  StageH := (MaxH - FGap * (N - 1)) / N;
  if StageH < 6 then
    StageH := MaxH / N;
  CenterX := ChartRectCentrePoint(Ctx.PlotRect)[0];
  Y0 := ChartRectCentrePoint(Ctx.PlotRect)[1] - MaxH * 0.5;

  for i := 0 to N - 1 do
  begin
    { Row zero is the apex, so a hierarchy is written top-down the way it is
      spoken: the level that sits on top of everything comes first. }
    if FWidthByValue then
    begin
      W0 := MaxW * Values[i] / MaxV;
      W1 := W0;
    end
    else
    begin
      if N > 1 then
        T := i / (N - 1)
      else
        T := 1;
      W0 := MaxW * (FApex + (1 - FApex) * T);
      if N > 1 then
        W1 := MaxW * (FApex + (1 - FApex) * ((i + 1) / (N - 1)))
      else
        W1 := W0;
    end;
    Y1 := Y0 + StageH;

    if Length(FPalette) > 0 then
      Fill := FPalette[i mod Length(FPalette)]
    else
      Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);
    Side := ChartColorDarken(Fill, 0.28);

    SetLength(Pts, 4);
    Pts[0] := ChartVec(CenterX + W0 * 0.5, Y0);
    Pts[1] := ChartVec(CenterX + W1 * 0.5, Y1);
    { The side face has to reach the next band's side face, not stop at its own
      bottom edge: leaving the gap empty left a dark notch at every step, which
      read as separate blocks instead of one pyramid. }
    if i < N - 1 then
      Pts[2] := ChartVec(CenterX + W1 * 0.5 + 6, Y1 + FGap - 4)
    else
      Pts[2] := ChartVec(CenterX + W1 * 0.5 + 6, Y1 - 4);
    Pts[3] := ChartVec(CenterX + W0 * 0.5 + 6, Y0 - 4);
    Ctx.Canvas.FillPolygon(Pts, Side);

    SetLength(Pts, 4);
    Pts[0] := ChartVec(CenterX - W0 * 0.5, Y0);
    Pts[1] := ChartVec(CenterX + W0 * 0.5, Y0);
    Pts[2] := ChartVec(CenterX + W1 * 0.5, Y1);
    Pts[3] := ChartVec(CenterX - W1 * 0.5, Y1);
    Ctx.Canvas.FillPolygon(Pts, Fill);
    Ctx.Canvas.Polyline(Pts, ChartColorDarken(Fill, 0.22), 0.8, True);

    MidText := '';
    if FShowLabels then
      MidText := Labels_[i];
    if FShowValues then
      MidText := Trim(MidText + ' ' + ChartFormatNumber(Values[i], 0));
    if MidText <> '' then
      Ctx.Canvas.Text(ChartVec(CenterX, (Y0 + Y1) * 0.5), MidText, Size,
        ChartContrastColor(Fill, Ctx.Theme.TextColor), ctaCenter, ctbMiddle);

    Y0 := Y1 + FGap;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ sankey                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartSankeySeries.Create;
begin
  inherited Create;
  FTargetColumn := '';
  FNodeWidth := 14;
  FGap := 6;
  FShowLabels := True;
  FShowValues := True;
  FFillAlpha := 0.42;
  Marker := cmsNone;
end;

function TChartSankeySeries.SeriesTypeName: SystemString;
begin
  Result := 'sankey';
end;

function TChartSankeySeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartSankeySeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartSankeySeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'target') or SameText(ParamName, 'targetcolumn') then
    FTargetColumn := Value
  else if SameText(ParamName, 'nodewidth') then
  begin
    V := ChartStrToFloatDef(Value, FNodeWidth);
    if V > 0 then
      FNodeWidth := V;
  end
  else if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 40.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartSankeySeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'target') or SameText(ParamName, 'targetcolumn') then
    Result := FTargetColumn
  else if SameText(ParamName, 'nodewidth') then
    Result := ChartFormatNumber(FNodeWidth, 2)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartSankeySeries.Draw(const Ctx: TChartDrawContext);
var
  SrcNames, DstNames: TChartStringArray;
  SrcVals, DstVals: array of Double;
  SrcOut, DstIn: array of Double;
  FlowSrc, FlowDst, FlowVal: array of Integer;
  TargetCol: TChartColumn;
  i, j, N, S, D, M, K2: Integer;
  TotalV, Scale, LeftX, RightX, Top, YS, YD, T, H, LabelPad: Double;
  Key: SystemString;
  Poly: TArrayVec2;
  Nodes: array of TRectV2;
  Fill: TDEColor;
  Size: Double;
begin
  TargetCol := ChartFindColumn(Ctx.Data, FTargetColumn);
  if (TargetCol = nil) or (XColumnRef = nil) then
    Exit;

  N := 0;
  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if YValue(i) <= 0 then
      Continue;
    Inc(N);
  end;
  if N = 0 then
    Exit;

  SetLength(SrcNames, 0);
  SetLength(DstNames, 0);
  SetLength(SrcVals, 0);
  SetLength(DstVals, 0);
  SetLength(FlowSrc, N);
  SetLength(FlowDst, N);
  SetLength(FlowVal, N);
  j := 0;
  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if YValue(i) <= 0 then
      Continue;

    Key := ChartColumnText(XColumnRef, i);
    S := -1;
    for K2 := 0 to High(SrcNames) do
      if SrcNames[K2] = Key then
      begin
        S := K2;
        Break;
      end;
    if S < 0 then
    begin
      S := Length(SrcNames);
      SetLength(SrcNames, S + 1);
      SetLength(SrcVals, S + 1);
      SrcNames[S] := Key;
      SrcVals[S] := 0;
    end;

    Key := ChartColumnText(TargetCol, i);
    D := -1;
    for K2 := 0 to High(DstNames) do
      if DstNames[K2] = Key then
      begin
        D := K2;
        Break;
      end;
    if D < 0 then
    begin
      D := Length(DstNames);
      SetLength(DstNames, D + 1);
      SetLength(DstVals, D + 1);
      DstNames[D] := Key;
      DstVals[D] := 0;
    end;

    SrcVals[S] := SrcVals[S] + YValue(i);
    DstVals[D] := DstVals[D] + YValue(i);
    FlowSrc[j] := S;
    FlowDst[j] := D;
    FlowVal[j] := Round(YValue(i));
    Inc(j);
  end;

  TotalV := 0;
  for i := 0 to High(SrcVals) do
    TotalV := TotalV + SrcVals[i];
  if TotalV <= ChartEpsilon then
    Exit;

  H := ChartRectHeight(Ctx.PlotRect) - FGap * Math.Max(High(SrcNames), High(DstNames));
  Scale := H / TotalV;
  { Node labels live inside the plot, so the diagram must reserve their width
    on both sides; otherwise the text is clipped away by the plot region. }
  Size := Ctx.Theme.TickFontSize;
  LabelPad := 0;
  for i := 0 to High(SrcNames) do
    LabelPad := Math.Max(LabelPad, Ctx.Canvas.TextSize(SrcNames[i], Size)[0]);
  for i := 0 to High(DstNames) do
    LabelPad := Math.Max(LabelPad, Ctx.Canvas.TextSize(DstNames[i], Size)[0]);
  LeftX := Ctx.PlotRect[0, 0] + LabelPad + 10;
  RightX := Ctx.PlotRect[1, 0] - LabelPad - FNodeWidth - 10;

  SetLength(SrcOut, Length(SrcNames));
  SetLength(DstIn, Length(DstNames));
  for i := 0 to High(SrcOut) do
    SrcOut[i] := 0;
  for i := 0 to High(DstIn) do
    DstIn[i] := 0;

  { Node stacks. }
  SetLength(Nodes, Length(SrcNames) + Length(DstNames));
  Top := Ctx.PlotRect[0, 1];
  for i := 0 to High(SrcNames) do
  begin
    Nodes[i] := ChartRect(LeftX, Top, LeftX + FNodeWidth, Top + SrcVals[i] * Scale);
    if FShowLabels then
      Ctx.Canvas.Text(ChartVec(LeftX - 4, Top + SrcVals[i] * Scale * 0.5),
        SrcNames[i], Size, Ctx.Theme.TickLabelColor, ctaRight, ctbMiddle);
    Top := Top + SrcVals[i] * Scale + FGap;
  end;

  Top := Ctx.PlotRect[0, 1];
  for i := 0 to High(DstNames) do
  begin
    Nodes[Length(SrcNames) + i] := ChartRect(RightX, Top, RightX + FNodeWidth,
      Top + DstVals[i] * Scale);
    if FShowLabels then
      Ctx.Canvas.Text(ChartVec(RightX + FNodeWidth + 4, Top + DstVals[i] * Scale * 0.5),
        DstNames[i], Size, Ctx.Theme.TickLabelColor, ctaLeft, ctbMiddle);
    Top := Top + DstVals[i] * Scale + FGap;
  end;

  { Flow ribbons. Both ends consume their node stack in row order, which keeps
    the bands from crossing more than the data requires. }
  for i := 0 to N - 1 do
  begin
    S := FlowSrc[i];
    D := FlowDst[i];
    YS := Nodes[S][0, 1] + SrcOut[S];
    YD := Nodes[Length(SrcNames) + D][0, 1] + DstIn[D];
    T := FlowVal[i] * Scale;
    SrcOut[S] := SrcOut[S] + T;
    DstIn[D] := DstIn[D] + T;

    if Length(FPalette) > 0 then
      Fill := FPalette[S mod Length(FPalette)]
    else
      Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha);

    SetLength(Poly, 4);
    Poly[0] := ChartVec(LeftX + FNodeWidth, YS);
    Poly[1] := ChartVec(RightX, YD);
    Poly[2] := ChartVec(RightX, YD + T);
    Poly[3] := ChartVec(LeftX + FNodeWidth, YS + T);
    Ctx.Canvas.FillPolygon(Poly, Fill);
    SetLength(Poly, 0);

    if FShowValues and (T > Size * 1.2) then
      Ctx.Canvas.Text(ChartVec((LeftX + FNodeWidth + RightX) * 0.5, YD + T * 0.5),
        ChartFormatNumber(FlowVal[i], 0), Size * 0.9,
        Ctx.Theme.TickLabelColor, ctaCenter, ctbMiddle);
  end;

  for i := 0 to High(SrcNames) do
  begin
    if Length(FPalette) > 0 then
      Fill := FPalette[i mod Length(FPalette)]
    else
      Fill := Color;
    Ctx.Canvas.FillRectangle(Nodes[i], Fill);
  end;
  for i := 0 to High(DstNames) do
  begin
    if Length(FPalette) > 0 then
      Fill := FPalette[(Length(SrcNames) + i) mod Length(FPalette)]
    else
      Fill := Color;
    Ctx.Canvas.FillRectangle(Nodes[Length(SrcNames) + i], Fill);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ sunburst                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartSunburstSeries.Create;
begin
  inherited Create;
  FInner := 0.30;
  FGap := 1.5;
  FShowLabels := True;
  FLabelSize := 0;
  FCenterText := '';
  Marker := cmsNone;
end;

function TChartSunburstSeries.SeriesTypeName: SystemString;
begin
  Result := 'sunburst';
end;

function TChartSunburstSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartSunburstSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartSunburstSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FInner);
    FInner := EnsureRange(V, 0.0, 0.8);
  end
  else if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 8.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'labelsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize)
  else if SameText(ParamName, 'centertext') then
    FCenterText := Value;
end;

function TChartSunburstSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FInner, 3)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'labelsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else if SameText(ParamName, 'centertext') then
    Result := FCenterText
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartSunburstSeries.Draw(const Ctx: TChartDrawContext);
type
  TSunNode = record
    Name: SystemString;
    Parent: Integer;
    Level: Integer;
    Value: Double;
  end;
var
  Nodes: array of TSunNode;
  Parts: TChartStringArray;
  i, Q, MaxLevel, RootChild: Integer;
  Total, R, InnerR, OuterR, Size: Double;
  Centre: TVec2;

  function RootChildOf(AIndex: Integer): Integer;
  var
    P: Integer;
  begin
    P := AIndex;
    while (P >= 0) and (Nodes[P].Parent >= 0) do
      P := Nodes[P].Parent;
    Result := P;
  end;

  { Paths are written as 'platform/compute/gpu'; the shared bar splitter uses
    '|', so the hierarchy needs its own separator. }
  procedure SplitPath(const S: SystemString; var OutParts: TChartStringArray);
  var
    p, StartAt, K2: Integer;
  begin
    SetLength(OutParts, 0);
    StartAt := 1;
    for p := 1 to Length(S) do
      if S[p] = '/' then
      begin
        K2 := Length(OutParts);
        SetLength(OutParts, K2 + 1);
        OutParts[K2] := Trim(Copy(S, StartAt, p - StartAt));
        StartAt := p + 1;
      end;
    K2 := Length(OutParts);
    SetLength(OutParts, K2 + 1);
    OutParts[K2] := Trim(Copy(S, StartAt, Length(S) - StartAt + 1));
  end;

  function AddNode(const AName: SystemString; AParent, ALevel: Integer): Integer;
  var
    Scan: Integer;
  begin
    Result := -1;
    for Scan := 0 to High(Nodes) do
      if (Nodes[Scan].Parent = AParent) and (Nodes[Scan].Level = ALevel) and
        SameText(Nodes[Scan].Name, AName) then
      begin
        Result := Scan;
        Exit;
      end;
    Result := Length(Nodes);
    SetLength(Nodes, Result + 1);
    Nodes[Result].Name := AName;
    Nodes[Result].Parent := AParent;
    Nodes[Result].Level := ALevel;
    Nodes[Result].Value := 0;
  end;

  procedure RingSlice(const ALevel: Integer; const FromDeg, ToDeg: Double;
    const FillColor: TDEColor; out P: TArrayVec2);
  var
    Steps, k: Integer;
    A, R0, R1: Double;
  begin
    R0 := InnerR + (OuterR - InnerR) * (ALevel - 1) / MaxLevel + FGap;
    R1 := InnerR + (OuterR - InnerR) * ALevel / MaxLevel - FGap;
    Steps := Math.Max(2, Round(Abs(ToDeg - FromDeg) / 3));
    SetLength(P, (Steps + 1) * 2);
    for k := 0 to Steps do
    begin
      A := DegToRad(FromDeg + (ToDeg - FromDeg) * k / Steps);
      P[k] := ChartVec(Centre[0] + R1 * Cos(A), Centre[1] + R1 * Sin(A));
    end;
    for k := 0 to Steps do
    begin
      A := DegToRad(ToDeg - (ToDeg - FromDeg) * k / Steps);
      P[Steps + 1 + k] := ChartVec(Centre[0] + R0 * Cos(A), Centre[1] + R0 * Sin(A));
    end;
  end;

  procedure DrawLevel(const AParent, ALevel: Integer; const FromDeg, ToDeg: Double);
  var
    idx, RC: Integer;
    Ang, Sw, Base, Thickness, LabelSize, ArcLen, TextW: Double;
    FillNow: TDEColor;
    Poly: TArrayVec2;
  begin
    Ang := FromDeg;
    for idx := 0 to High(Nodes) do
      if (Nodes[idx].Parent = AParent) and (Nodes[idx].Level = ALevel) then
      begin
        if AParent < 0 then
          Base := Total
        else
          Base := Math.Max(ChartEpsilon, Nodes[AParent].Value);
        Sw := Nodes[idx].Value / Base * (ToDeg - FromDeg);
        if Sw <= 0 then
          Continue;
        RC := RootChildOf(idx);
        { Each slice picks its own palette entry; inheriting the root colour
          would turn a single-root hierarchy into a monochrome disc. }
        if Length(FPalette) > 0 then
          FillNow := ChartColorLighten(FPalette[idx mod Length(FPalette)],
            0.06 * (ALevel - 1))
        else
          FillNow := ChartColorLighten(Color, 0.10 * (ALevel - 1));
        RingSlice(ALevel, Ang, Ang + Sw, FillNow, Poly);
        Ctx.Canvas.FillPolygon(Poly, FillNow);
        Ctx.Canvas.Polyline(Poly, ChartColorAlpha(Ctx.Theme.PlotBackground, 0.55), 0.9, True);

        { A label has to fit the arc it sits on: shrink it to the available
          chord first and only drop it when it would become unreadable. }
        Thickness := (OuterR - InnerR) / MaxLevel;
        R := InnerR + (OuterR - InnerR) * (ALevel - 0.5) / MaxLevel;
        ArcLen := DegToRad(Sw) * R - 6;
        LabelSize := Math.Min(Size, Thickness * 0.95);
        TextW := 0;
        if LabelSize > 0 then
          TextW := Ctx.Canvas.TextSize(Nodes[idx].Name, LabelSize)[0];
        if (FShowLabels) and (ArcLen > 8) and (TextW > 0) then
        begin
          if TextW > ArcLen then
            LabelSize := LabelSize * ArcLen / TextW;
          if LabelSize >= 6 then
            Ctx.Canvas.Text(ChartVec(Centre[0] + R * Cos(DegToRad(Ang + Sw * 0.5)),
              Centre[1] + R * Sin(DegToRad(Ang + Sw * 0.5))), Nodes[idx].Name,
              LabelSize, ChartContrastColor(FillNow, Ctx.Theme.TextColor),
              ctaCenter, ctbMiddle);
        end;

        DrawLevel(idx, ALevel + 1, Ang, Ang + Sw);
        Ang := Ang + Sw;
      end;
  end;

begin
  if (XColumnRef = nil) or (YColumnRef = nil) then
    Exit;

  SetLength(Nodes, 0);
  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if YValue(i) <= 0 then
      Continue;
    Parts := nil;
    SplitPath(ChartColumnText(XColumnRef, i), Parts);
    if Length(Parts) = 0 then
      Continue;
    Q := AddNode(Parts[0], -1, 1);
    Nodes[Q].Value := Nodes[Q].Value + YValue(i);
    if (Length(Parts) > 1) and (Trim(Parts[1]) <> '') then
    begin
      Q := AddNode(Parts[1], Q, 2);
      Nodes[Q].Value := Nodes[Q].Value + YValue(i);
      if (Length(Parts) > 2) and (Trim(Parts[2]) <> '') then
      begin
        Q := AddNode(Parts[2], Q, 3);
        Nodes[Q].Value := Nodes[Q].Value + YValue(i);
      end;
    end;
  end;

  if Length(Nodes) = 0 then
    Exit;

  Total := 0;
  MaxLevel := 1;
  for i := 0 to High(Nodes) do
  begin
    if Nodes[i].Level = 1 then
      Total := Total + Nodes[i].Value;
    if Nodes[i].Level > MaxLevel then
      MaxLevel := Nodes[i].Level;
  end;
  if Total <= ChartEpsilon then
    Exit;

  Centre := ChartRectCentrePoint(Ctx.PlotRect);
  R := Math.Min(ChartRectWidth(Ctx.PlotRect), ChartRectHeight(Ctx.PlotRect)) * 0.44;
  InnerR := R * FInner;
  OuterR := R;
  if FLabelSize > 0 then
    Size := FLabelSize
  else
    Size := Ctx.Theme.TickFontSize * 0.9;

  { Three levels collapse the rings, so shrink the text with the ring height. }
  if MaxLevel > 2 then
    Size := Math.Min(Size, (R - InnerR) / MaxLevel * 0.62);

  DrawLevel(-1, 1, -90, 270);

  if FCenterText <> '' then
    Ctx.Canvas.Text(Centre, FCenterText, Size * 1.35, Ctx.Theme.TextColor,
      ctaCenter, ctbMiddle);
end;

{ ---------------------------------------------------------------------------- }
{ bump                                                                         }
{ ---------------------------------------------------------------------------- }

constructor TChartBumpSeries.Create;
begin
  inherited Create;
  FShowLabels := True;
  FMarkerSize := 3.0;
  LineWidth := 1.8;
  Marker := cmsNone;
end;

function TChartBumpSeries.SeriesTypeName: SystemString;
begin
  Result := 'bump';
end;

function TChartBumpSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartBumpSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'markersize') then
    FMarkerSize := ChartStrToFloatDef(Value, FMarkerSize);
end;

function TChartBumpSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'markersize') then
    Result := ChartFormatNumber(FMarkerSize, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartBumpSeries.Draw(const Ctx: TChartDrawContext);
var
  Ranks: array of array of Integer;
  Rows, Cols, i, C, K, R, N: Integer;
  Lo, Top, Bottom, Step, X, Y, Size: Double;
  Path: TArrayVec2;
  Fill: TDEColor;
begin
  Rows := Ctx.Data.RowCount;
  Cols := ColCount;
  if (Rows < 2) or (Cols < 2) then
    Exit;

  { The board turns a columns= list into one series per column, and every one of
    them carries the whole list: only the series whose y is the first column draws
    the chart, otherwise the paths and the markers are painted n times. }
  if (YColumnRef <> nil) and (not SameText(YColumnRef.Name, ColTitle(0))) then
    Exit;

  SetLength(Ranks, Rows);
  for i := 0 to Rows - 1 do
    SetLength(Ranks[i], Cols);

  { Rank per column: rank 0 is the highest value. }
  for C := 0 to Cols - 1 do
    for i := 0 to Rows - 1 do
    begin
      N := 1;
      for K := 0 to Rows - 1 do
        if (K <> i) and (ColValue(C, K) > ColValue(C, i)) then
          Inc(N);
      Ranks[i][C] := N - 1;
    end;

  { The column titles sit on the first line of the plot, so the rank paths start
    below them instead of crossing the text. }
  Top := Ctx.PlotRect[0, 1] + Ctx.Theme.TickFontSize * 1.9 + 4;
  Bottom := Ctx.PlotRect[1, 1] - 14;
  Step := (Bottom - Top) / Math.Max(1, Rows - 1);
  Size := Ctx.Theme.TickFontSize;

  for C := 0 to Cols - 1 do
  begin
    X := Ctx.PlotRect[0, 0] + ChartRectWidth(Ctx.PlotRect) * 0.84 * C / Math.Max(1, Cols - 1);
    if FShowLabels then
      Ctx.Canvas.Text(ChartVec(X, Ctx.PlotRect[0, 1] + Size * 0.95), ColTitle(C), Size,
        Ctx.Theme.TickLabelColor, ctaCenter, ctbMiddle);
  end;

  for i := 0 to Rows - 1 do
  begin
    SetLength(Path, Cols);
    for C := 0 to Cols - 1 do
    begin
      X := Ctx.PlotRect[0, 0] + ChartRectWidth(Ctx.PlotRect) * 0.84 * C / Math.Max(1, Cols - 1);
      Y := Top + Step * Ranks[i][C];
      Path[C] := ChartVec(X, Y);
    end;

    Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], 0.92);
    Ctx.Canvas.SmoothPolyline(Path, Fill, LineWidth, False);
    if FMarkerSize > 0 then
      for C := 0 to Cols - 1 do
        Ctx.Canvas.Marker(Path[C], cmsCircle, FMarkerSize, Fill,
          ChartColorLighten(Fill, 0.4), 0.8);

    { The product name is attached to the right end of its rank path; the plot
      keeps a margin there so the label never sits on a line. }
    if FShowLabels and (Ctx.Data.RowCount > 1) then
      Ctx.Canvas.Text(ChartVec(Ctx.PlotRect[1, 0] - 2, Path[Cols - 1][1]),
        ChartColumnText(XColumnRef, i), Size, Ctx.Theme.TickLabelColor, ctaRight, ctbMiddle);
    SetLength(Path, 0);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ parallel                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartParallelSeries.Create;
begin
  inherited Create;
  FLineAlpha := 0.30;
  FShowLabels := True;
  FSmooth := True;
  Marker := cmsNone;
end;

function TChartParallelSeries.SeriesTypeName: SystemString;
begin
  Result := 'parallel';
end;

function TChartParallelSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartParallelSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'linealpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FLineAlpha);
    FLineAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'smooth') then
    FSmooth := ChartStrToBoolDef(Value, FSmooth);
end;

function TChartParallelSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'linealpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FLineAlpha, 3)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'smooth') then
    Result := ChartBoolText(FSmooth)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartParallelSeries.Draw(const Ctx: TChartDrawContext);
var
  Cols, Rows, i, C, K: Integer;
  MinV, MaxV, X, Size, Y: Double;
  Top, Bottom, PlotH: Double;
  Path: TArrayVec2;
  LineColor: TDEColor;
  V: Double;
  ColMin, ColMax: array of Double;
  AxisColor: TDEColor;
begin
  Cols := ColCount;
  Rows := Ctx.Data.RowCount;
  FLastCols := Cols;
  FLastRows := Rows;
  if (Cols < 2) or (Rows < 1) then
    Exit;

  SetLength(ColMin, Cols);
  SetLength(ColMax, Cols);
  for C := 0 to Cols - 1 do
  begin
    ColMin[C] := 0;
    ColMax[C] := 0;
    for i := 0 to Rows - 1 do
    begin
      V := ColValue(C, i);
      if (i = 0) or (V < ColMin[C]) then
        ColMin[C] := V;
      if (i = 0) or (V > ColMax[C]) then
        ColMax[C] := V;
    end;
  end;

  { The column titles sit above the axes but still inside the plot area, so a
    tall header keeps them clear of the card legend. A short card cannot spare
    thirty pixels, so the header and the foot shrink with the plot height: at
    forty pixels tall a fixed header leaves no axis at all. }
  PlotH := ChartRectHeight(Ctx.PlotRect);
  Top := Ctx.PlotRect[0, 1] + Math.Min(30, PlotH * 0.22);
  Bottom := Ctx.PlotRect[1, 1] - Math.Min(10, PlotH * 0.06);
  FLastTop := Top;
  FLastBottom := Bottom;
  AxisColor := ChartColorAlpha(Ctx.Theme.AxisColor, 0.55);
  Size := Ctx.Theme.TickFontSize;

  for C := 0 to Cols - 1 do
  begin
    X := Ctx.PlotRect[0, 0] + ChartRectWidth(Ctx.PlotRect) * C / Math.Max(1, Cols - 1);
    Ctx.Canvas.Line(ChartVec(X, Top), ChartVec(X, Bottom), AxisColor, 1.0);
    Ctx.Canvas.Text(ChartVec(X, Top - 14), ColTitle(C), Size,
      Ctx.Theme.TickLabelColor, ctaCenter, ctbBottom);
    Ctx.Canvas.Text(ChartVec(X, Top - 2), ChartFormatNumber(ColMax[C], 1), Size * 0.85,
      Ctx.Theme.SubtitleColor, ctaCenter, ctbBottom);
    Ctx.Canvas.Text(ChartVec(X, Bottom + 2), ChartFormatNumber(ColMin[C], 1), Size * 0.85,
      Ctx.Theme.SubtitleColor, ctaCenter, ctbTop);
  end;

  LineColor := Color;
  LineColor[3] := LineColor[3] * FLineAlpha;

  for i := 0 to Rows - 1 do
  begin
    SetLength(Path, Cols);
    for C := 0 to Cols - 1 do
    begin
      X := Ctx.PlotRect[0, 0] + ChartRectWidth(Ctx.PlotRect) * C / Math.Max(1, Cols - 1);
      V := ColValue(C, i);
      if ColMax[C] - ColMin[C] < ChartEpsilon then
        Y := (Top + Bottom) * 0.5
      else
        Y := Bottom - (Bottom - Top) * EnsureRange((V - ColMin[C]) / (ColMax[C] - ColMin[C]), 0, 1);
      Path[C] := ChartVec(X, Y);
    end;
    if FSmooth then
      Ctx.Canvas.SmoothPolyline(Path, LineColor, LineWidth, False)
    else
      Ctx.Canvas.Polyline(Path, LineColor, LineWidth, False);
    SetLength(Path, 0);
  end;
end;

initialization
  RegisterChartSeries('radar', TChartRadarSeries);
  RegisterChartSeries('streamgraph', TChartStreamGraphSeries);
  RegisterChartSeries('treemap', TChartTreemapSeries);
  RegisterChartSeries('funnel', TChartFunnelSeries);
  RegisterChartSeries('pyramid', TChartPyramidSeries);
  RegisterChartSeries('sankey', TChartSankeySeries);
  RegisterChartSeries('chord', TChartChordSeries);
  RegisterChartSeries('sunburst', TChartSunburstSeries);
  RegisterChartSeries('bump', TChartBumpSeries);
  RegisterChartSeries('parallel', TChartParallelSeries);
  RegisterChartSeries('area100', TChartArea100Series);
  RegisterChartSeries('mekko', TChartMekkoSeries);
  RegisterChartSeries('cluster', TChartClusterSeries);
  RegisterChartSeries('radialbar', TChartRadialBarSeries);
  RegisterChartSeries('rose', TChartRoseSeries);

end.
