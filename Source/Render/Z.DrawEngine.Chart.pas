{ ****************************************************************************** }
{ * Z.DrawEngine.Chart                                                         * }
{ * Chart facade: data + series + axes + legend + layout + rendering.          * }
{ *                                                                            * }
{ * Usage:                                                                     * }
{ *   Chart := TChart.Create;                                                  * }
{ *   Chart.Data.LoadCSVFile('sales.csv');                                     * }
{ *   Chart.Title := 'Revenue by region';                                      * }
{ *   Chart.XAxis.Title := 'Region';                                           * }
{ *   Chart.YAxis.Title := 'Revenue';                                          * }
{ *   Chart.AddSeries('bar', 'Region', 'Revenue', 'barwidth=0.7');             * }
{ *   Chart.Render(DrawEngine, RectV2(0, 0, 900, 600), ccmScreen);             * }
{ *                                                                            * }
{ * The same call with ccmScene renders the chart in scene (world) units; the  * }
{ * whole chart then pans and zooms with the camera.                           * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Legend,
  Z.DrawEngine.Chart.Reference, Z.DrawEngine.Chart.Space, Z.DrawEngine.Chart.Scene;

type
  TChart = class(TCore_Object_Intermediate)
  private
    FData: TChartDataTable;
    FXAxis: TChartAxis;
    FYAxis: TChartAxis;
    { Secondary value axis. It exists for charts that mix units: bars read
      the left axis, a percentage line reads 0..100 here. It stays hidden until
      a series asks for it with the 'axis=right' parameter. }
    FRightAxis: TChartAxis;
    FHasRightAxis: Boolean;
    FRightRange: TChartRange;
    { Widest PlotInsetRight among the visible series of the last pass. A
      projected grid reserves this lane for its depth captions. }
    FSeriesInsetRight: Double;
    FTheme: TChartTheme;
    FLegend: TChartLegend;
    FStack: TChartStackAccumulator;
    FSeries: TChartSeriesArray;
    FReferences: array of TChartReferenceLine;
    FAnnotations: array of TChartAnnotation;
    FTitle: SystemString;
    FSubTitle: SystemString;
    FFooter: SystemString;
    FShowTitle: Boolean;
    FShowSubTitle: Boolean;
    { False draws no axis frame, no ticks and no labels, and gives the freed
      space back to the plot. A sparkline card wants a bare trend, not a
      measured chart. }
    FShowAxes: Boolean;
    FPadding: Double;
    FRangePadding: Double;
    FMinPlotWidth: Double;
    FMinPlotHeight: Double;
    FLastLayout: TChartLayoutInfo;
    FLastDiagnostics: SystemString;
    FLastError: SystemString;
    FLastMode: TChartCoordMode;
    FRenderCount: Integer;
    FCategoriesAuto: Boolean;
    FYCategoriesAuto: Boolean;
    function GetSeries(const Index: Integer): TChartSeries;
    function GetSeriesCount: Integer;
    function GetSeriesByName(const AName: SystemString): TChartSeries;
    function GetReference(const Index: Integer): TChartReferenceLine;
    function GetReferenceCount: Integer;
    function GetAnnotation(const Index: Integer): TChartAnnotation;
    function GetAnnotationCount: Integer;
  protected
    procedure ClearSeries;
    procedure BuildCategories;
    procedure ArrangeBars;
    procedure ComputeRanges(var XRange, YRange: TChartRange; out HasAxes, HasZeroBase: Boolean);
    procedure ApplyRanges(const XRange, YRange: TChartRange; const HasAxes, HasZeroBase: Boolean);
    { Gives the secondary axis its own padded range. It never borrows the
      primary range and never clamps to zero: a right-axis series is usually a
      rate or a share, where zero padding is the caller's decision. }
    procedure ApplyRightRange;
    function ComputePlotRect(const Canvas: TChartCanvas; const Frame: TRectV2; const HasAxes: Boolean;
      out TitleBottom: Double; out LegendRect: TRectV2; out LegendVisible: Boolean): TRectV2;
    procedure DrawTitles(const Canvas: TChartCanvas; const Frame: TRectV2);
    procedure DrawFooter(const Canvas: TChartCanvas; const Frame: TRectV2);
    function BuildDiagnostics(const Frame: TRectV2; const HasAxes: Boolean): SystemString;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    property Data: TChartDataTable read FData;
    property XAxis: TChartAxis read FXAxis;
    property YAxis: TChartAxis read FYAxis;
    property RightAxis: TChartAxis read FRightAxis;
    { True when the last render had at least one right-axis series, i.e. when
      the right axis was measured and painted. Read-only. }
    property HasRightAxis: Boolean read FHasRightAxis;
    property Theme: TChartTheme read FTheme;
    property Legend: TChartLegend read FLegend;

    property Title: SystemString read FTitle write FTitle;
    property SubTitle: SystemString read FSubTitle write FSubTitle;
    { Small muted line under the plot, matching the Learn demo footer. }
    property Footer: SystemString read FFooter write FFooter;
    property ShowTitle: Boolean read FShowTitle write FShowTitle;
    property ShowSubTitle: Boolean read FShowSubTitle write FShowSubTitle;
    { Axis chrome on or off. The scales and the ranges still work, so a series
      keeps its own mapping; only the frame, ticks and tick labels disappear. }
    property ShowAxes: Boolean read FShowAxes write FShowAxes;
    { Space between the chart border and the plot area. }
    property Padding: Double read FPadding write FPadding;
    { Extra space added to automatic axis ranges, as a fraction of the span. }
    property RangePadding: Double read FRangePadding write FRangePadding;
    property MinPlotWidth: Double read FMinPlotWidth write FMinPlotWidth;
    property MinPlotHeight: Double read FMinPlotHeight write FMinPlotHeight;

    property SeriesCount: Integer read GetSeriesCount;
    property Series[const Index: Integer]: TChartSeries read GetSeries;
    property SeriesByName[const AName: SystemString]: TChartSeries read GetSeriesByName;

    { Creates a series by registered type name and binds the columns. Params is
      a ';' separated list of name=value pairs applied through SetParam. Raises
      an exception for an unknown type because that is a programming error. }
    function AddSeries(const ATypeName, XColumn, YColumn: SystemString): TChartSeries; overload;
    function AddSeries(const ATypeName, XColumn, YColumn, Params: SystemString): TChartSeries; overload;
    { Chooses a registered type from the column kinds: a textual X column maps
      to 'bar', a numeric X column to 'line'. Both columns must exist in Data;
      unlike AddSeries this reports missing columns immediately because the
      choice depends on them. }
    function AddSeriesAuto(const XColumn, YColumn: SystemString): TChartSeries; overload;
    function AddSeriesAuto(const XColumn, YColumn, Params: SystemString): TChartSeries; overload;
    function AddSeriesObject(const S: TChartSeries): TChartSeries;
    procedure RemoveSeries(const S: TChartSeries);
    procedure Clear;

    { Reference lines and annotations live above the series but below the axis
      frame. Values are in data space; direction selects which axis is read. }
    function AddReferenceLine(const AValue: Double; const ADirection: TChartAxisDirection;
      const ALabel: SystemString = ''): TChartReferenceLine; overload;
    function AddReferenceLine(const AValue: Double; const ADirection: TChartAxisDirection;
      const ALabel: SystemString; const AColor: TDEColor): TChartReferenceLine; overload;
    { Same, with an option string: labelpos=leftabove|rightabove|leftbelow|
      rightbelow (default leftabove for a horizontal line, top for a vertical
      one), width=<px>, color=#rrggbb. An unknown key is ignored, so a chart
      written for an older build still renders. }
    function AddReferenceLine(const AValue: Double; const ADirection: TChartAxisDirection;
      const ALabel, AParams: SystemString): TChartReferenceLine; overload;
    procedure RemoveReferenceLine(const R: TChartReferenceLine);
    procedure ClearReferences;
    function AddAnnotation(const AX, AY: Double; const AText: SystemString): TChartAnnotation; overload;
    function AddAnnotation(const AX, AY: Double; const AText: SystemString;
      const AColor: TDEColor): TChartAnnotation; overload;
    procedure RemoveAnnotation(const A: TChartAnnotation);
    procedure ClearAnnotations;
    property ReferenceCount: Integer read GetReferenceCount;
    property References[const Index: Integer]: TChartReferenceLine read GetReference;
    property AnnotationCount: Integer read GetAnnotationCount;
    property Annotations[const Index: Integer]: TChartAnnotation read GetAnnotation;

    procedure ApplyTheme(const AName: SystemString);

    { Applies a theme that was already built (and possibly adapted) by the
      caller. ApplyTheme can only reach the presets compiled into the library;
      a host that keeps its own palette registry needs this entry point so a
      series colour still follows the new theme. }
    procedure ApplyThemeObject(const ATheme: TChartTheme);

    { Renders into ADrawEngine. ARect is in the units of AMode (pixels for
      ccmScreen, scene units for ccmScene). Returns False when nothing can be
      drawn; details are in LastError/Diagnostics. }
    function Render(const AEngine: TDrawEngine; const ARect: TRectV2;
      const AMode: TChartCoordMode = ccmScreen): Boolean;

    property LastLayout: TChartLayoutInfo read FLastLayout;
    property LastDiagnostics: SystemString read FLastDiagnostics;
    property LastError: SystemString read FLastError;
    property LastMode: TChartCoordMode read FLastMode;
    property RenderCount: Integer read FRenderCount;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ Construction                                                                 }
{ ---------------------------------------------------------------------------- }

constructor TChart.Create;
begin
  inherited Create;
  FData := TChartDataTable.Create;
  FXAxis := TChartAxis.Create;
  FYAxis := TChartAxis.Create;
  FRightAxis := TChartAxis.Create;
  FHasRightAxis := False;
  FSeriesInsetRight := 0;
  FTheme := TChartTheme.Light;
  FLegend := TChartLegend.Create;
  FStack := TChartStackAccumulator.Create;
  SetLength(FSeries, 0);

  FTitle := '';
  FSubTitle := '';
  FFooter := '';
  FShowTitle := True;
  FShowSubTitle := True;
  FShowAxes := True;
  FCategoriesAuto := False;
  FYCategoriesAuto := False;
  FPadding := 12.0;
  FRangePadding := 0.04;
  FMinPlotWidth := 40;
  FMinPlotHeight := 40;

  FXAxis.TickCount := 8;
  FYAxis.TickCount := 6;
  FYAxis.ShowZeroLine := True;

  { The secondary axis never draws a grid or a zero line: it shares the plot
    with the primary axis, and duplicate rails would read as noise. }
  FRightAxis.TickCount := 6;
  FRightAxis.ShowGrid := False;
  FRightAxis.ShowZeroLine := False;
  FRightAxis.Edge := caeHigh;
end;

destructor TChart.Destroy;
begin
  ClearSeries;
  ClearReferences;
  ClearAnnotations;
  FData.Free;
  FXAxis.Free;
  FYAxis.Free;
  FRightAxis.Free;
  FTheme.Free;
  FLegend.Free;
  FStack.Free;
  inherited Destroy;
end;

procedure TChart.ClearSeries;
var
  i: Integer;
begin
  for i := 0 to High(FSeries) do
    FSeries[i].Free;
  SetLength(FSeries, 0);
end;

procedure TChart.Clear;
begin
  ClearSeries;
  ClearReferences;
  ClearAnnotations;
  FData.Clear;
  FXAxis.ClearCategories;
  FXAxis.ResetRange;
  FYAxis.ClearCategories;
  FYAxis.ResetRange;
  FRightAxis.ClearCategories;
  FRightAxis.ResetRange;
  FHasRightAxis := False;
  FTitle := '';
  FSubTitle := '';
  FFooter := '';
  FCategoriesAuto := False;
  FYCategoriesAuto := False;
end;

procedure TChart.ApplyTheme(const AName: SystemString);
var
  T: TChartTheme;
begin
  T := TChartTheme.Preset(AName);
  try
    ApplyThemeObject(T);
  finally
    T.Free;
  end;
end;

procedure TChart.ApplyThemeObject(const ATheme: TChartTheme);
var
  i: Integer;
begin
  if ATheme = nil then
    Exit;
  FTheme.Assign(ATheme);
  { Series that never had an explicit colour follow the new palette; explicit
    colours are the caller's decision and stay untouched. }
  for i := 0 to High(FSeries) do
    if (FSeries[i] <> nil) and (not FSeries[i].ColorExplicit) then
      FSeries[i].SetDefaultColor(FTheme.Colors[i]);
end;

function TChart.GetSeriesCount: Integer;
begin
  Result := Length(FSeries);
end;

function TChart.GetSeries(const Index: Integer): TChartSeries;
begin
  if (Index >= 0) and (Index < Length(FSeries)) then
    Result := FSeries[Index]
  else
    Result := nil;
end;

function TChart.GetSeriesByName(const AName: SystemString): TChartSeries;
var
  i: Integer;
begin
  for i := 0 to High(FSeries) do
    if SameText(FSeries[i].Name, AName) then
      Exit(FSeries[i]);
  Result := nil;
end;

function TChart.GetReferenceCount: Integer;
begin
  Result := Length(FReferences);
end;

function TChart.GetReference(const Index: Integer): TChartReferenceLine;
begin
  if (Index >= 0) and (Index < Length(FReferences)) then
    Result := FReferences[Index]
  else
    Result := nil;
end;

function TChart.GetAnnotationCount: Integer;
begin
  Result := Length(FAnnotations);
end;

function TChart.GetAnnotation(const Index: Integer): TChartAnnotation;
begin
  if (Index >= 0) and (Index < Length(FAnnotations)) then
    Result := FAnnotations[Index]
  else
    Result := nil;
end;

function TChart.AddReferenceLine(const AValue: Double; const ADirection: TChartAxisDirection;
  const ALabel: SystemString): TChartReferenceLine;
var
  N: Integer;
begin
  Result := TChartReferenceLine.Create;
  Result.Value := AValue;
  Result.Direction := ADirection;
  Result.LabelText := ALabel;
  N := Length(FReferences);
  SetLength(FReferences, N + 1);
  FReferences[N] := Result;
end;

function TChart.AddReferenceLine(const AValue: Double; const ADirection: TChartAxisDirection;
  const ALabel: SystemString; const AColor: TDEColor): TChartReferenceLine;
begin
  Result := AddReferenceLine(AValue, ADirection, ALabel);
  Result.Color := AColor;
end;

function TChart.AddReferenceLine(const AValue: Double; const ADirection: TChartAxisDirection;
  const ALabel, AParams: SystemString): TChartReferenceLine;
var
  Names, Values: TChartStringArray;
  i: Integer;
  Key, V: SystemString;
  Num: Double;
  Pos_: TChartRefLabelPos;
begin
  Result := AddReferenceLine(AValue, ADirection, ALabel);
  if AParams = '' then
    Exit;

  ChartSplitParams(AParams, Names, Values);
  for i := 0 to High(Names) do
  begin
    Key := LowerCase(Trim(Names[i]));
    V := Trim(Values[i]);
    if Key = 'labelpos' then
    begin
      { Both spellings are accepted: "above/below" reads better for a
        horizontal line, "top/bottom" for a vertical one. }
      Pos_ := crlpAuto;
      if SameText(V, 'leftabove') or SameText(V, 'lefttop') then
        Pos_ := crlpLeftAbove
      else if SameText(V, 'rightabove') or SameText(V, 'righttop') then
        Pos_ := crlpRightAbove
      else if SameText(V, 'leftbelow') or SameText(V, 'leftbottom') then
        Pos_ := crlpLeftBelow
      else if SameText(V, 'rightbelow') or SameText(V, 'rightbottom') then
        Pos_ := crlpRightBelow;
      Result.LabelPos := Pos_;
    end
    else if Key = 'width' then
    begin
      Num := ChartStrToFloatDef(V, Result.Width);
      if Num > 0 then
        Result.Width := Num;
    end
    else if Key = 'color' then
      Result.Color := ChartColorHex(V);
  end;
end;

procedure TChart.RemoveReferenceLine(const R: TChartReferenceLine);
var
  i, j, N: Integer;
begin
  if R = nil then
    Exit;
  for i := 0 to High(FReferences) do
    if FReferences[i] = R then
    begin
      N := Length(FReferences);
      for j := i to N - 2 do
        FReferences[j] := FReferences[j + 1];
      SetLength(FReferences, N - 1);
      R.Free;
      Exit;
    end;
end;

procedure TChart.ClearReferences;
var
  i: Integer;
begin
  for i := 0 to High(FReferences) do
    FReferences[i].Free;
  SetLength(FReferences, 0);
end;

function TChart.AddAnnotation(const AX, AY: Double; const AText: SystemString): TChartAnnotation;
var
  N: Integer;
begin
  Result := TChartAnnotation.Create;
  Result.X := AX;
  Result.Y := AY;
  Result.Text := AText;
  { Transparent colour means "follow the active theme" for text and marker. }
  Result.Color := ChartColor(0, 0, 0, 0);
  N := Length(FAnnotations);
  SetLength(FAnnotations, N + 1);
  FAnnotations[N] := Result;
end;

function TChart.AddAnnotation(const AX, AY: Double; const AText: SystemString;
  const AColor: TDEColor): TChartAnnotation;
begin
  Result := AddAnnotation(AX, AY, AText);
  Result.Color := AColor;
end;

procedure TChart.RemoveAnnotation(const A: TChartAnnotation);
var
  i, j, N: Integer;
begin
  if A = nil then
    Exit;
  for i := 0 to High(FAnnotations) do
    if FAnnotations[i] = A then
    begin
      N := Length(FAnnotations);
      for j := i to N - 2 do
        FAnnotations[j] := FAnnotations[j + 1];
      SetLength(FAnnotations, N - 1);
      A.Free;
      Exit;
    end;
end;

procedure TChart.ClearAnnotations;
var
  i: Integer;
begin
  for i := 0 to High(FAnnotations) do
    FAnnotations[i].Free;
  SetLength(FAnnotations, 0);
end;

function TChart.AddSeries(const ATypeName, XColumn, YColumn: SystemString): TChartSeries;
begin
  Result := AddSeries(ATypeName, XColumn, YColumn, '');
end;

function TChart.AddSeriesAuto(const XColumn, YColumn: SystemString): TChartSeries;
begin
  Result := AddSeriesAuto(XColumn, YColumn, '');
end;

function TChart.AddSeriesAuto(const XColumn, YColumn, Params: SystemString): TChartSeries;
var
  XC, YC: TChartColumn;
begin
  YC := FData.FindColumn(YColumn);
  if YC = nil then
    raise Exception.CreateFmt('Unknown Y column "%s"; add the column to Data first.',
      [YColumn]);
  XC := nil;
  if Trim(XColumn) <> '' then
  begin
    XC := FData.FindColumn(XColumn);
    if XC = nil then
      raise Exception.CreateFmt('Unknown X column "%s"; add the column to Data first.',
        [XColumn]);
  end;
  Result := AddSeries(SuggestChartSeriesType(XC, YC), XColumn, YColumn, Params);
end;

function TChart.AddSeries(const ATypeName, XColumn, YColumn, Params: SystemString): TChartSeries;
var
  S: TChartSeries;
  Names, Values: TChartStringArray;
  i: Integer;
begin
  S := CreateChartSeries(ATypeName);
  if S = nil then
    raise Exception.CreateFmt('Unknown chart series type "%s". Register it first with RegisterChartSeries.',
      [ATypeName]);
  S.XColumn := XColumn;
  S.YColumn := YColumn;
  S.Name := YColumn;
  S.SetDefaultColor(FTheme.Colors[Length(FSeries)]);
  ChartSplitParams(Params, Names, Values);
  for i := 0 to High(Names) do
    S.SetParam(Names[i], Values[i]);
  Result := AddSeriesObject(S);
end;

function TChart.AddSeriesObject(const S: TChartSeries): TChartSeries;
var
  N: Integer;
begin
  if S = nil then
    Exit(nil);
  N := Length(FSeries);
  SetLength(FSeries, N + 1);
  FSeries[N] := S;
  if not S.ColorExplicit then
    S.SetDefaultColor(FTheme.Colors[N]);
  Result := S;
end;

procedure TChart.RemoveSeries(const S: TChartSeries);
var
  i, j, N: Integer;
begin
  if S = nil then
    Exit;
  for i := 0 to High(FSeries) do
    if FSeries[i] = S then
    begin
      N := Length(FSeries);
      for j := i to N - 2 do
        FSeries[j] := FSeries[j + 1];
      SetLength(FSeries, N - 1);
      S.Free;
      Exit;
    end;
end;

{ ---------------------------------------------------------------------------- }
{ Preparation                                                                  }
{ ---------------------------------------------------------------------------- }

procedure TChart.BuildCategories;
var
  i, R, N, Cnt: Integer;
  Cats, YCats: TChartStringArray;
  S: TChartSeries;
  FoundX, FoundY: Boolean;
begin
  FoundX := False;
  FoundY := False;
  N := FData.RowCount;
  SetLength(Cats, 0);
  SetLength(YCats, 0);

  if N > 0 then
  begin
    SetLength(Cats, N);
    for R := 0 to N - 1 do
      Cats[R] := '';

    { Text X columns define one category per data row, as before. }
    for i := 0 to High(FSeries) do
    begin
      S := FSeries[i];
      if (S = nil) or (not S.Visible) or (not S.Valid) or (not S.CategoryX) then
        Continue;
      if not S.UsesCategoryAxis then
        Continue;
      if S.XColumnRef = nil then
        Continue;
      FoundX := True;
      for R := 0 to N - 1 do
        if Cats[R] = '' then
          Cats[R] := S.XColumnRef.Texts[R];
    end;
  end;

  { Derived domains (box groups, heatmap cells) publish their own labels when
    no raw text column supplies them. First visible provider wins; mixing two
    different derived domains on one axis is ambiguous by definition. }
  if not FoundX then
    for i := 0 to High(FSeries) do
    begin
      S := FSeries[i];
      if (S = nil) or (not S.Visible) or (not S.Valid) then
        Continue;
      if not S.ProvidesCategories(cadHorizontal) then
        Continue;
      Cnt := S.ProvidedCategoryCount(cadHorizontal);
      if Cnt <= 0 then
        Continue;
      SetLength(Cats, Cnt);
      for R := 0 to Cnt - 1 do
        Cats[R] := S.ProvidedCategoryText(cadHorizontal, R);
      FoundX := True;
      Break;
    end;

  if FoundX then
  begin
    if FXAxis.Scale <> casCategory then
      FXAxis.Scale := casCategory;
    FXAxis.Categories := Cats;
    FCategoriesAuto := True;
  end
  else if FCategoriesAuto then
  begin
    FXAxis.ClearCategories;
    if FXAxis.Scale = casCategory then
      FXAxis.Scale := casLinear;
    FCategoriesAuto := False;
  end;

  { A vertical category axis is published by the series that cannot live on a
    numeric y axis: the heatmap grid and the gantt schedule. }
  for i := 0 to High(FSeries) do
  begin
    S := FSeries[i];
    if (S = nil) or (not S.Visible) or (not S.Valid) then
      Continue;
    if not S.ProvidesCategories(cadVertical) then
      Continue;
    Cnt := S.ProvidedCategoryCount(cadVertical);
    if Cnt <= 0 then
      Continue;
    SetLength(YCats, Cnt);
    for R := 0 to Cnt - 1 do
      YCats[R] := S.ProvidedCategoryText(cadVertical, R);
    FoundY := True;
    Break;
  end;

  if FoundY then
  begin
    FYAxis.Scale := casCategory;
    FYAxis.Categories := YCats;
    FYCategoriesAuto := True;
  end
  else if FYCategoriesAuto then
  begin
    FYAxis.ClearCategories;
    if FYAxis.Scale = casCategory then
      FYAxis.Scale := casLinear;
    FYCategoriesAuto := False;
  end;
end;

procedure TChart.ArrangeBars;
var
  i, Slot, Count: Integer;
begin
  Count := 0;
  for i := 0 to High(FSeries) do
    if (FSeries[i] <> nil) and FSeries[i].Visible and FSeries[i].Valid and
      FSeries[i].IsBarLike and (not FSeries[i].Stacked) then
      Inc(Count);

  Slot := 0;
  for i := 0 to High(FSeries) do
  begin
    if (FSeries[i] = nil) or (not FSeries[i].Visible) or (not FSeries[i].Valid) or
      (not FSeries[i].IsBarLike) then
      Continue;
    if FSeries[i].Stacked then
      FSeries[i].SetBarLayout(0, 1)
    else
    begin
      FSeries[i].SetBarLayout(Slot, Math.Max(1, Count));
      Inc(Slot);
    end;
  end;
end;

procedure TChart.ComputeRanges(var XRange, YRange: TChartRange; out HasAxes, HasZeroBase: Boolean);
var
  i: Integer;
  S: TChartSeries;
begin
  XRange.Reset;
  YRange.Reset;
  FRightRange.Reset;
  FHasRightAxis := False;
  HasAxes := False;
  HasZeroBase := False;
  FStack.Reset(FData.RowCount);

  for i := 0 to High(FSeries) do
  begin
    S := FSeries[i];
    if (S = nil) or (not S.Visible) then
      Continue;
    if not S.Valid then
      Continue;
    if S.UsesAxes then
      HasAxes := True;
    if S.RequiresZeroBase then
      HasZeroBase := True;
    { A right-axis series feeds its own accumulator: sharing the primary range
      would make the bars rescale whenever a percentage line grows. The X range
      stays shared, the two series groups still align on categories. }
    if S.AxisRight then
    begin
      FHasRightAxis := True;
      S.UpdateRange(FData, XRange, FRightRange, FStack);
    end
    else
      S.UpdateRange(FData, XRange, YRange, FStack);
  end;
end;

procedure TChart.ApplyRanges(const XRange, YRange: TChartRange; const HasAxes, HasZeroBase: Boolean);

  { Pads an automatic range in the space the axis actually maps values in.
    A log axis padded in value space would add a huge linear offset and squash
    every decade into a thin band, so log axes are padded in decades. }
  procedure PadLinearAxis(const Axis: TChartAxis; const R: TChartRange);
  var
    S, P: Double;
  begin
    if not R.Valid then
    begin
      Axis.MinValue := 0;
      Axis.MaxValue := 1;
      Exit;
    end;
    S := R.Span;
    if S < ChartEpsilon then
      S := Math.Max(1.0, Abs(R.MinValue) * 0.02);
    P := S * FRangePadding;
    Axis.MinValue := R.MinValue - P;
    Axis.MaxValue := R.MaxValue + P;
  end;

  procedure PadLogAxis(const Axis: TChartAxis; const R: TChartRange);
  var
    Lo, Hi, P: Double;
  begin
    if (not R.Valid) or (R.MinValue <= 0) then
    begin
      { Fall back to a usable decade when the data cannot support log. }
      Axis.MinValue := 0.1;
      Axis.MaxValue := 10;
      Exit;
    end;
    Lo := Log10(R.MinValue);
    Hi := Log10(R.MaxValue);
    if Hi - Lo < ChartEpsilon then
      Hi := Lo + 0.5;
    P := (Hi - Lo) * FRangePadding;
    Axis.MinValue := Power(10, Lo - P);
    Axis.MaxValue := Power(10, Hi + P);
  end;

begin
  if not HasAxes then
    Exit;

  if FXAxis.AutoRange then
  begin
    if FXAxis.Scale = casCategory then
    begin
      if Length(FXAxis.Categories) > 0 then
      begin
        FXAxis.MinValue := -0.5;
        FXAxis.MaxValue := Length(FXAxis.Categories) - 0.5;
      end
      else if XRange.Valid then
      begin
        FXAxis.MinValue := XRange.MinValue - 0.5;
        FXAxis.MaxValue := XRange.MaxValue + 0.5;
      end
      else
      begin
        FXAxis.MinValue := -0.5;
        FXAxis.MaxValue := 0.5;
      end;
    end
    else if FXAxis.Scale = casLog10 then
      PadLogAxis(FXAxis, XRange)
    else
      PadLinearAxis(FXAxis, XRange);
  end;

  if FYAxis.AutoRange then
  begin
    if FYAxis.Scale = casCategory then
    begin
      if Length(FYAxis.Categories) > 0 then
      begin
        FYAxis.MinValue := -0.5;
        FYAxis.MaxValue := Length(FYAxis.Categories) - 0.5;
      end
      else
      begin
        FYAxis.MinValue := -0.5;
        FYAxis.MaxValue := 0.5;
      end;
    end
    else if FYAxis.Scale = casLog10 then
      PadLogAxis(FYAxis, YRange)
    else
    begin
      PadLinearAxis(FYAxis, YRange);
      { Bars, areas and histograms measure themselves from zero. Clamp the
        padded range back to the zero edge on whichever side the data occupies;
        otherwise a negative-only area would put its baseline above the plot.
        Positive data keeps zero at the bottom, negative data keeps it at the top. }
      if HasZeroBase and YRange.Valid then
      begin
        if YRange.MinValue >= 0 then
          FYAxis.MinValue := 0
        else if YRange.MaxValue <= 0 then
          FYAxis.MaxValue := 0;
      end;
    end;
  end;
end;

procedure TChart.ApplyRightRange;
var
  S, P: Double;
begin
  if (not FHasRightAxis) or (not FRightAxis.AutoRange) then
    Exit;
  if not FRightRange.Valid then
  begin
    FRightAxis.MinValue := 0;
    FRightAxis.MaxValue := 1;
    Exit;
  end;
  S := FRightRange.Span;
  if S < ChartEpsilon then
    S := Math.Max(1.0, Abs(FRightRange.MinValue) * 0.02);
  P := S * FRangePadding;
  FRightAxis.MinValue := FRightRange.MinValue - P;
  FRightAxis.MaxValue := FRightRange.MaxValue + P;
end;

{ ---------------------------------------------------------------------------- }
{ Layout                                                                       }
{ ---------------------------------------------------------------------------- }

function TChart.ComputePlotRect(const Canvas: TChartCanvas; const Frame: TRectV2; const HasAxes: Boolean;
  out TitleBottom: Double; out LegendRect: TRectV2; out LegendVisible: Boolean): TRectV2;
var
  Top, LeftSpace, BottomSpace, RightSpace: Double;
  Prov: TRectV2;
  LegendSize, TitleSize, SubSize, FooterSize: TVec2;
  LegendH, LegendW: Double;
begin
  Result[0, 0] := Frame[0, 0] + FPadding;
  Result[0, 1] := Frame[0, 1] + FPadding;
  Result[1, 0] := Frame[1, 0] - FPadding;
  Result[1, 1] := Frame[1, 1] - FPadding;

  Top := Frame[0, 1] + FPadding;

  if FShowTitle and (Trim(FTitle) <> '') then
  begin
    TitleSize := Canvas.TextSize(FTitle, FTheme.TitleFontSize);
    FLastLayout.TitleRect := ChartRect(Frame[0, 0],
      Top, Frame[1, 0], Top + TitleSize[1]);
    Top := Top + TitleSize[1] + 4;
  end
  else
    FLastLayout.TitleRect := ChartRect(Frame[0, 0], Top, Frame[1, 0], Top);

  if FShowSubTitle and (Trim(FSubTitle) <> '') then
  begin
    SubSize := Canvas.TextSize(FSubTitle, FTheme.SubtitleFontSize);
    FLastLayout.SubtitleRect := ChartRect(Frame[0, 0], Top, Frame[1, 0],
      Top + SubSize[1]);
    Top := Top + SubSize[1] + 4;
  end
  else
    FLastLayout.SubtitleRect := ChartRect(Frame[0, 0], Top, Frame[1, 0], Top);

  TitleBottom := Top;

  if Trim(FFooter) <> '' then
  begin
    FooterSize := Canvas.TextSize(FFooter, FTheme.TickFontSize);
    FLastLayout.FooterRect := ChartRect(Frame[0, 0] + FPadding,
      Frame[1, 1] - FPadding - FooterSize[1], Frame[1, 0] - FPadding,
      Frame[1, 1] - FPadding);
  end
  else
    FLastLayout.FooterRect := ChartRect(0, 0, 0, 0);

    FLegend.BuildItems(FSeries);
    LegendVisible := FLegend.Visible and (FLegend.Position <> clpNone) and
      (FLegend.ItemCount > 0);
    LegendRect := ChartRect(0, 0, 0, 0);
    LegendH := 0;
    LegendW := 0;

    if LegendVisible and (FLegend.Position = clpTop) then
    begin
      LegendSize := FLegend.MeasureHorizontal(Canvas, FTheme);
      LegendW := LegendSize[0];
      LegendH := LegendSize[1];
      TitleBottom := TitleBottom + LegendH + 6;
    end
    else if LegendVisible then
    begin
      LegendSize := FLegend.MeasureVertical(Canvas, FTheme);
      LegendW := LegendSize[0];
      LegendH := LegendSize[1];
    end;

    LeftSpace := FPadding + 8;
    BottomSpace := FPadding + 8;
    RightSpace := FPadding + 8;

    if HasAxes and FShowAxes then
    begin
      { Provisional plot used only to generate ticks and measure their labels. }
      Prov := ChartRect(Frame[0, 0] + FPadding + 64, TitleBottom + 10,
        Frame[1, 0] - FPadding - 20, Frame[1, 1] - FPadding - 44);
      if ChartRectIsEmpty(Prov) then
        Prov := ChartRectDeflate(Frame, FPadding);
      FXAxis.Prepare(Prov, Frame, cadHorizontal);
      FYAxis.Prepare(Prov, Frame, cadVertical);
      if FHasRightAxis then
        FRightAxis.Prepare(Prov, Frame, cadVertical);

      LeftSpace := FPadding + FYAxis.MeasureFull(Canvas, FTheme) + 10;
      BottomSpace := FPadding + FXAxis.MeasureFull(Canvas, FTheme) + 10;
      RightSpace := FPadding + 10;
      if FHasRightAxis then
        RightSpace := RightSpace + FRightAxis.MeasureFull(Canvas, FTheme) + 6;
      Top := TitleBottom + 8;
    end
    else
    begin
      Top := TitleBottom + 8;
      LeftSpace := FPadding + 6;
      RightSpace := FPadding + 6;
    end;

    if LegendVisible and (FLegend.Position = clpOutsideRight) then
      RightSpace := RightSpace + LegendW + 10;

    { A series lane (depth captions) adds on top of the legend inset, so a
      legend parked outside right and a caption lane never claim one space. }
    RightSpace := RightSpace + FSeriesInsetRight;

    if Trim(FFooter) <> '' then
      BottomSpace := BottomSpace + FooterSize[1] + 6;

    Result := ChartRect(Frame[0, 0] + LeftSpace, Top,
      Frame[1, 0] - RightSpace, Frame[1, 1] - BottomSpace);

    { Keep the plot usable on small canvases. }
    if ChartRectWidth(Result) < FMinPlotWidth then
      Result[1, 0] := Result[0, 0] + FMinPlotWidth;
    if ChartRectHeight(Result) < FMinPlotHeight then
      Result[1, 1] := Result[0, 1] + FMinPlotHeight;
    if Result[1, 0] > Frame[1, 0] then
      Result[1, 0] := Frame[1, 0];
    if Result[1, 1] > Frame[1, 1] then
      Result[1, 1] := Frame[1, 1];

    if HasAxes and FShowAxes then
    begin
      FXAxis.Prepare(Result, Frame, cadHorizontal);
      FYAxis.Prepare(Result, Frame, cadVertical);
      if FHasRightAxis then
        FRightAxis.Prepare(Result, Frame, cadVertical);
      FLastLayout.XAxisRect := ChartRect(Result[0, 0], Result[1, 1], Result[1, 0],
        Frame[1, 1]);
      FLastLayout.YAxisRect := ChartRect(Frame[0, 0], Result[0, 1], Result[0, 0],
        Result[1, 1]);
    end
    else
    begin
      { A chart with hidden axes still maps values through the same axes, so
        the geometry has to be bound even when nothing is painted; otherwise
        every sample lands on a stale rectangle and the series disappears. }
      if HasAxes then
      begin
        FXAxis.Prepare(Result, Frame, cadHorizontal);
        FYAxis.Prepare(Result, Frame, cadVertical);
        if FHasRightAxis then
          FRightAxis.Prepare(Result, Frame, cadVertical);
      end;
      FLastLayout.XAxisRect := ChartRect(0, 0, 0, 0);
      FLastLayout.YAxisRect := ChartRect(0, 0, 0, 0);
    end;

    { Legend placement after the final plot is known. }
    if LegendVisible then
    begin
      case FLegend.Position of
        clpInsideTopRight:
          LegendRect := ChartRect(Result[1, 0] - LegendW - 8, Result[0, 1] + 8,
            Result[1, 0] - 8, Result[0, 1] + 8 + LegendH);
        clpInsideTopLeft:
          LegendRect := ChartRect(Result[0, 0] + 8, Result[0, 1] + 8,
            Result[0, 0] + 8 + LegendW, Result[0, 1] + 8 + LegendH);
        clpOutsideRight:
          LegendRect := ChartRect(Frame[1, 0] - FPadding - LegendW, Result[0, 1],
            Frame[1, 0] - FPadding, Result[0, 1] + LegendH);
        clpTop:
          LegendRect := ChartRect((Frame[0, 0] + Frame[1, 0]) * 0.5 - LegendW * 0.5,
            TitleBottom - LegendH - 6,
            (Frame[0, 0] + Frame[1, 0]) * 0.5 + LegendW * 0.5,
            TitleBottom - 6);
      else
        LegendRect := ChartRect(0, 0, 0, 0);
      end;
      { The box above is measured from the legend's own text, not from the room
        the chart actually has, so on a short card it can reach past the frame.
        The canvas clip only rejects text that is wholly invisible, which means
        a row hanging below the frame was still painted - the legend visibly ran
        out of its card. Clamping the box keeps every row inside the card; the
        legend itself then summarises the items that no longer fit. }
      LegendRect := ChartRectIntersect(LegendRect, Frame);
      FLastLayout.LegendRect := LegendRect;
    end
    else
      FLastLayout.LegendRect := ChartRect(0, 0, 0, 0);
end;

{ ---------------------------------------------------------------------------- }
{ Rendering                                                                    }
{ ---------------------------------------------------------------------------- }

procedure TChart.DrawTitles(const Canvas: TChartCanvas; const Frame: TRectV2);
var
  R: TRectV2;
  S: TVec2;
begin
  Canvas.PushClip(Frame);
  if FShowTitle and (Trim(FTitle) <> '') then
  begin
    S := Canvas.TextSize(FTitle, FTheme.TitleFontSize);
    if S[0] <= ChartRectWidth(Frame) then
    begin
      R := ChartRect(FLastLayout.TitleRect[0, 0], FLastLayout.TitleRect[0, 1],
        FLastLayout.TitleRect[1, 0], FLastLayout.TitleRect[0, 1] + S[1]);
      Canvas.Text(R, FTitle, FTheme.TitleFontSize, FTheme.TitleColor, True);
    end;
  end;
  if FShowSubTitle and (Trim(FSubTitle) <> '') then
  begin
    S := Canvas.TextSize(FSubTitle, FTheme.SubtitleFontSize);
    if S[0] <= ChartRectWidth(Frame) then
    begin
      R := ChartRect(FLastLayout.SubtitleRect[0, 0], FLastLayout.SubtitleRect[0, 1],
        FLastLayout.SubtitleRect[1, 0], FLastLayout.SubtitleRect[0, 1] + S[1]);
      Canvas.Text(R, FSubTitle, FTheme.SubtitleFontSize, FTheme.SubtitleColor, True);
    end;
  end;
  Canvas.PopClip;
end;

procedure TChart.DrawFooter(const Canvas: TChartCanvas; const Frame: TRectV2);
begin
  if Trim(FFooter) = '' then
    Exit;
  Canvas.PushClip(Frame);
  Canvas.Text(FLastLayout.FooterRect, FFooter, FTheme.TickFontSize,
    FTheme.TickLabelColor, False);
  Canvas.PopClip;
end;

function TChart.Render(const AEngine: TDrawEngine; const ARect: TRectV2;
  const AMode: TChartCoordMode): Boolean;
var
  Canvas: TChartCanvas;
  Scene: TChartScene;
  Frame, PlotRect, LegendRect: TRectV2;
  Context: TChartDrawContext;
  Space: TChartSpace;
  XRange, YRange: TChartRange;
  HasAxes, HasZeroBase: Boolean;
  i, Drawn, R2: Integer;
  TitleBottom: Double;
  LegendVisible: Boolean;
  S: TChartSeries;
begin
  Result := False;
  FLastError := '';
  FLastDiagnostics := '';
  FLastMode := AMode;
  Inc(FRenderCount);
  { Clear the layout so a failed render never leaves the previous geometry
    behind for hit testing. The record contains only rectangles. }
  FillChar(FLastLayout, SizeOf(FLastLayout), 0);

  if AEngine = nil then
  begin
    FLastError := 'Render called with a nil draw engine.';
    Exit;
  end;

  Frame := ARect;
  if ChartRectIsEmpty(Frame) then
  begin
    FLastError := 'Render rectangle is empty.';
    Exit;
  end;

  FLastLayout.ChartRect := Frame;

  { Prepare series and axis categories before measuring anything. }
  for i := 0 to High(FSeries) do
    FSeries[i].Prepare(FData, FData.RowCount);
  { Theme-derived colours must exist before the legend is measured. }
  for i := 0 to High(FSeries) do
    FSeries[i].PrepareTheme(FTheme);
  { Count-like series mark their value axis as integer after the user's own
    settings have been applied, so histogram bins never read 2.5 points. }
  for i := 0 to High(FSeries) do
    if (FSeries[i] <> nil) and FSeries[i].Visible and FSeries[i].Valid and
      FSeries[i].RequiresIntegerAxis then
      FYAxis.TickInteger := True;
  { Right lane request: a projected grid paints depth captions beside the far
    plane, so the plot must end before that lane. Widest request wins. }
  FSeriesInsetRight := 0;
  for i := 0 to High(FSeries) do
    if (FSeries[i] <> nil) and FSeries[i].Visible and FSeries[i].Valid then
      FSeriesInsetRight := Math.Max(FSeriesInsetRight, FSeries[i].PlotInsetRight);
  BuildCategories;
  ComputeRanges(XRange, YRange, HasAxes, HasZeroBase);
  ApplyRanges(XRange, YRange, HasAxes, HasZeroBase);
  ApplyRightRange;
  ArrangeBars;

  Canvas := TChartCanvas.Create(AEngine, AMode);
  { The scene is created below, once the plot rect is known. A local object
    reference holds whatever was on the stack, so it must be cleared before
    the protected block: every early exit in between would otherwise free a
    garbage pointer in the finally. }
  Scene := nil;
  try
    Canvas.SetClip(Frame);
    Canvas.FillRectangle(Frame, FTheme.ChartBackground);

    PlotRect := ComputePlotRect(Canvas, Frame, HasAxes, TitleBottom, LegendRect, LegendVisible);
    FLastLayout.PlotRect := PlotRect;
    if ChartRectIsEmpty(PlotRect) then
    begin
      FLastError := 'Plot area collapsed; increase the render rectangle.';
      Exit;
    end;

    { Plot surface }
    Canvas.SetClip(Frame);
    Canvas.FillRectangle(PlotRect, FTheme.PlotBackground);

    { Grid }
    if HasAxes and FShowAxes then
    begin
      Canvas.SetClip(PlotRect);
      FXAxis.DrawGrid(Canvas, FTheme);
      FYAxis.DrawGrid(Canvas, FTheme);
    end;

    { Series, drawn in insertion order; the stack is cleared so every series
      starts from zero again after the range pass. }
    Drawn := 0;
    FStack.Reset(FData.RowCount);
    { Row totals come from every stacked sibling, so they are summed here, once,
      before any series draws. A percentage family divides by this and would
      otherwise depend on the draw order that the script happened to write. }
    FStack.ResetTotals;
    for i := 0 to High(FSeries) do
    begin
      S := FSeries[i];
      if (S = nil) or (not S.Visible) or (not S.Valid) or (not S.Stacked) then
        Continue;
      for R2 := 0 to FData.RowCount - 1 do
        if S.HasSample(R2) then
          FStack.AddTotal(S.EffectiveStackGroup, R2, S.YValue(R2));
    end;
    { One painter for the pass. Its space is flat because the screen-space
      primitives are already projected; world-space series replace it with
      their own space. The engine flush stays with the caller, exactly as
      before, so the command buffer keeps growing across the whole frame. }
    Space.SetupFlat(PlotRect, 0, 1, 0, 1);
    Scene := TChartScene.Create(Canvas, Space);
    Scene.AutoEngineFlush := False;
    Context.Canvas := Canvas;
    Context.Scene := Scene;
    Context.XAxis := FXAxis;
    Context.YAxis := FYAxis;
    Context.PlotRect := PlotRect;
    Context.ChartRect := Frame;
    Context.Theme := FTheme;
    Context.Data := FData;
    Context.Stack := FStack;
    Context.RowCount := FData.RowCount;
    Context.RenderPass := 1;

    for i := 0 to High(FSeries) do
    begin
      S := FSeries[i];
      if (S = nil) or (not S.Visible) or (not S.Valid) then
        Continue;
      Canvas.SetClip(PlotRect);
      { Right-axis series read the secondary axis for their value mapping. The
        context is a local record, so this is a per-series switch, not shared
        state. }
      if S.AxisRight then
        Context.YAxis := FRightAxis
      else
        Context.YAxis := FYAxis;
      S.Draw(Context);
      Inc(Drawn);
    end;

    { Anything a world-space series left in the queue is painted now, before the
      overlays: the painter sorts the whole queue as one picture, which is the
      contract a series relies on when it replaces the pass space. The older
      screen-space families flush per primitive inside their helpers, so their
      queue is empty here and their output is unchanged. }
    Canvas.SetClip(PlotRect);
    Scene.Flush;

    { Reference lines and annotations sit above the data but below the axis
      frame, so a threshold remains visible over dense series. }
    Canvas.SetClip(PlotRect);
    for i := 0 to High(FReferences) do
      FReferences[i].Draw(Canvas, PlotRect, Frame, FXAxis, FYAxis, FTheme);
    for i := 0 to High(FAnnotations) do
      FAnnotations[i].Draw(Canvas, PlotRect, Frame, FXAxis, FYAxis, FTheme);

    { Axes on top of the series so ticks and labels stay readable. }
    if HasAxes and FShowAxes then
    begin
      Canvas.SetClip(Frame);
      FXAxis.DrawAxis(Canvas, FTheme);
      FYAxis.DrawAxis(Canvas, FTheme);
      if FHasRightAxis then
        FRightAxis.DrawAxis(Canvas, FTheme);
    end;

    { Legend and titles }
    Canvas.SetClip(Frame);
    if LegendVisible then
    begin
      if FLegend.Position = clpTop then
        FLegend.DrawHorizontal(Canvas, FTheme, LegendRect)
      else
        FLegend.DrawVertical(Canvas, FTheme, LegendRect);
    end;

    DrawTitles(Canvas, Frame);
    DrawFooter(Canvas, Frame);

    { Frame }
    Canvas.SetClip(Frame);
    Canvas.Rectangle(Frame, FTheme.FrameColor, FTheme.FrameWidth);

    Result := Drawn > 0;
    if not Result then
      FLastError := 'No valid series to draw; check column names and visible flags.';

    FLastDiagnostics := BuildDiagnostics(Frame, HasAxes);
  finally
    Scene.Free;
    Canvas.Free;
  end;
end;

function TChart.BuildDiagnostics(const Frame: TRectV2; const HasAxes: Boolean): SystemString;

  function RectText(const R: TRectV2): SystemString;
  begin
    Result := Format('(%.1f,%.1f,%.1f,%.1f)', [R[0, 0], R[0, 1], R[1, 0], R[1, 1]]);
  end;

var
  i: Integer;
  Lines: TCore_StringList;
  S: TChartSeries;
begin
  Lines := TCore_StringList.Create;
  try
    if FLastMode = ccmScene then
      Lines.Add('chart mode=scene')
    else
      Lines.Add('chart mode=screen');
    Lines.Add('  rect=' + RectText(Frame));
    Lines.Add(Format('  size=%.0fx%.0f', [ChartRectWidth(Frame), ChartRectHeight(Frame)]));
    Lines.Add('  plot=' + RectText(FLastLayout.PlotRect));
    Lines.Add('  title=' + RectText(FLastLayout.TitleRect));
    Lines.Add('  legend=' + RectText(FLastLayout.LegendRect));
    Lines.Add('  has axes=' + ChartBoolText(HasAxes));
    Lines.Add('  axes drawn=' + ChartBoolText(FShowAxes));
    if HasAxes then
    begin
      Lines.Add(Format('  x: [%s..%s] ticks=%d step=%s',
        [ChartFormatNumber(FXAxis.MinValue, 4), ChartFormatNumber(FXAxis.MaxValue, 4),
         FXAxis.TickCountActual, ChartFormatNumber(FXAxis.ComputedStep, 4)]));
      Lines.Add(Format('  y: [%s..%s] ticks=%d step=%s',
        [ChartFormatNumber(FYAxis.MinValue, 4), ChartFormatNumber(FYAxis.MaxValue, 4),
         FYAxis.TickCountActual, ChartFormatNumber(FYAxis.ComputedStep, 4)]));
      if FHasRightAxis then
        Lines.Add(Format('  right: [%s..%s] ticks=%d step=%s',
          [ChartFormatNumber(FRightAxis.MinValue, 4), ChartFormatNumber(FRightAxis.MaxValue, 4),
           FRightAxis.TickCountActual, ChartFormatNumber(FRightAxis.ComputedStep, 4)]));
    end;
    Lines.Add('  series=' + IntToStr(Length(FSeries)));
    for i := 0 to High(FSeries) do
    begin
      S := FSeries[i];
      if S = nil then
        Continue;
      Lines.Add(Format('    #%d %s name=%s x=%s y=%s valid=%s visible=%s',
        [i, S.SeriesTypeName, S.Name, S.XColumn, S.YColumn,
         ChartBoolText(S.Valid), ChartBoolText(S.Visible)]));
    end;
    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

end.



