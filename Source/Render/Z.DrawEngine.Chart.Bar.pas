{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Bar                                                  * }
{ * Vertical bar series with grouped slots and stacking support.              * }
{ *                                                                           * }
{ * Registered as 'bar'.                                                      * }
{ * Parameters:                                                               * }
{ *   barwidth=<0..1>      fraction of the category band filled by the bar     * }
{ *   barborder=true|false stroke around each bar (default true)               * }
{ *   borderwidth=<value>  stroke width for the bar border                    * }
{ *                                                                           * }
{ * A category band is the interval [X-0.5, X+0.5]; the facade assigns a slot  * }
{ * to every non-stacked bar series so several bars can share one category.    * }
{ * For numeric X axes the band is derived from the smallest distance between  * }
{ * neighbouring samples.                                                     * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Bar;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartBarSeries = class(TChartSeries)
  private
    FBarWidth: Double;
    FBarBorder: Boolean;
    FBorderWidth: Double;
    { Half width of the data band around a sample, in X axis units. }
    function BandHalfWidth(const Ctx: TChartDrawContext; const Row: Integer): Double;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    function IsBarLike: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'pareto': the classic ranked bar plus a cumulative share line. The bars keep
    the bar slots and baseline; the line runs from the first row to the last on a
    fixed 0..100% band that is drawn against the plot height, not the value axis,
    so a short tail still reaches the top right corner where the eye expects it.
    A dashed guideline marks the configured share (default 80). }
  TChartParetoSeries = class(TChartBarSeries)
  private
    FThreshold: Double;
    FCumColor: TDEColor;
    FShowCum: Boolean;
    FShowThreshold: Boolean;
    FShowValues: Boolean;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'lollipop': the bar reduced to its outline -- a thin stem from the zero base
    up to the value and a dot at the top. It reads as a bar (same slots, same
    baseline, same category bands) but leaves the space between stems empty,
    which is what makes a ranked list of many categories legible. }
  TChartLollipopSeries = class(TChartBarSeries)
  private
    FStemWidth: Double;
  public
    constructor Create; override;

    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'diverging': bars that grow from a reference and are coloured by the side
    they land on. With the default base of zero it is a signed bar -- a gain
    above the line, a loss below -- which is what a variance page needs. A
    non-zero base turns it into a deviation chart around a plan line. }
  TChartDivergingSeries = class(TChartBarSeries)
  private
    FBaseValue: Double;
    FPosColor: TDEColor;
    FNegColor: TDEColor;
    FPosSet: Boolean;
    FNegSet: Boolean;
    FPosText: SystemString;
    FNegText: SystemString;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'stack100': the stacked bar normalised to a full column per category. The
    row total is what the chart summed from every stacked sibling before the
    pass, so the segments of one row always add up to 100 no matter what order
    the script wrote them in. It is the shape a share-of-total slide needs. }
  TChartStack100Series = class(TChartBarSeries)
  private
    FShowSegmentLabels: Boolean;
    FMinLabelShare: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    { The bars are drawn in percent, so the value axis has to read 0..100 even
      though the rows hold absolute numbers. Keeping the raw values in the stack
      accumulator is what lets each segment start where its sibling ended. }
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'gantt' is the one horizontal chart a project slide always has: rows are
    tasks, the x axis is time, and a row is a bar from its start to its end. The
    task names are published as y categories, so the reader gets the usual
    task-list-along-the-side layout without any table chrome. }
  TChartGanttSeries = class(TChartSeries)
  private
    FStartColumn: SystemString;
    FDurationColumn: SystemString;
    FTaskColumn: SystemString;
    FStartCol: TChartColumn;
    FTaskCol: TChartColumn;
    FDurCol: TChartColumn;
    FRowTotal: Integer;
    FBarHeight: Double;
    FShowDuration: Boolean;
    FFlipRows: Boolean;
    FToday: Double;
    FTodaySet: Boolean;
    FTodayColor: TDEColor;
    FPalette: array of TDEColor;
    function TextOf(const Row: Integer): SystemString;
    function LengthOf(const Row: Integer): Double;
    function EndOf(const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    function ProvidesCategories(const ADirection: TChartAxisDirection): Boolean; override;
    function ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer; override;
    function ProvidedCategoryText(const ADirection: TChartAxisDirection;
      const Index: Integer): SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

constructor TChartBarSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.72;
  FBarBorder := True;
  FBorderWidth := 1.0;
  Marker := cmsNone;
  LineWidth := 1.0;
end;

function TChartBarSeries.SeriesTypeName: SystemString;
begin
  Result := 'bar';
end;

function TChartBarSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartBarSeries.IsBarLike: Boolean;
begin
  Result := True;
end;

procedure TChartBarSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'barwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'barborder') then
    FBarBorder := ChartStrToBoolDef(Value, FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBorderWidth);
    if V >= 0 then
      FBorderWidth := V;
  end;
end;

function TChartBarSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartBarSeries.BandHalfWidth(const Ctx: TChartDrawContext;
  const Row: Integer): Double;
var
  i, Count: Integer;
  X, Best, D: Double;
begin
  if Ctx.XAxis.Scale = casCategory then
    Exit(0.5);

  { Numeric X: use half of the smallest distance to a neighbour. }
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
  else if Ctx.XAxis.MaxValue > Ctx.XAxis.MinValue then
    Result := (Ctx.XAxis.MaxValue - Ctx.XAxis.MinValue) * 0.1
  else
    Result := 0.5;
end;

procedure TChartBarSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, Base, X, Half, BandLeft, BandRight, SlotWidth: Double;
  X0, X1, Y0, Y1, T: Double;
  R: TRectV2;
  BorderColor: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  BorderColor := ChartColorDarken(Color, 0.35);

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
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Value);
    if Stacked then
      Ctx.Stack.Add(EffectiveStackGroup, i, Value);

    X := XValue(i);
    Half := BandHalfWidth(Ctx, i);
    BandLeft := X - Half;
    BandRight := X + Half;
    SlotWidth := (BandRight - BandLeft) / Slots;
    BandLeft := BandLeft + Slot * SlotWidth;
    BandRight := BandLeft + SlotWidth;

    { Keep the configured fraction of the slot and centre the bar inside it. }
    X := (BandLeft + BandRight) * 0.5;
    Half := (BandRight - BandLeft) * FBarWidth * 0.5;
    BandLeft := X - Half;
    BandRight := X + Half;

    X0 := Ctx.XAxis.ValueToPixel(BandLeft);
    X1 := Ctx.XAxis.ValueToPixel(BandRight);
    Y0 := Ctx.YAxis.ValueToPixel(Base);
    Y1 := Ctx.YAxis.ValueToPixel(Base + Value);

    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    if Y0 > Y1 then
    begin
      T := Y0;
      Y0 := Y1;
      Y1 := T;
    end;

    R := ChartRect(X0, Y0, X1, Y1);
    { Zero-height bars should still show a hairline instead of disappearing. }
    if ChartRectHeight(R) < 1 then
      R[1, 1] := R[0, 1] + 1;

    Ctx.Canvas.FillRectangle(R, Color);
    if FBarBorder and (FBorderWidth > 0) then
      Ctx.Canvas.Rectangle(R, BorderColor, FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ lollipop                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartLollipopSeries.Create;
begin
  inherited Create;
  FStemWidth := 3.0;
  FBarWidth := 0.72;
  FBarBorder := False;
  Marker := cmsCircle;
  MarkerSize := 5.0;
end;

function TChartLollipopSeries.SeriesTypeName: SystemString;
begin
  Result := 'lollipop';
end;

procedure TChartLollipopSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'stemwidth') then
  begin
    V := ChartStrToFloatDef(Value, FStemWidth);
    if V > 0 then
      FStemWidth := V;
  end;
end;

function TChartLollipopSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'stemwidth') then
    Result := ChartFormatNumber(FStemWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

constructor TChartParetoSeries.Create;
begin
  inherited Create;
  FThreshold := 80;
  FShowCum := True;
  FShowThreshold := True;
  FShowValues := True;
end;

function TChartParetoSeries.SeriesTypeName: SystemString;
begin
  Result := 'pareto';
end;

procedure TChartParetoSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'threshold') or SameText(ParamName, 'target') then
    FThreshold := EnsureRange(ChartStrToFloatDef(Value, FThreshold), 1.0, 100.0)
  else if SameText(ParamName, 'showcum') then
    FShowCum := ChartStrToBoolDef(Value, FShowCum)
  else if SameText(ParamName, 'showthreshold') then
    FShowThreshold := ChartStrToBoolDef(Value, FShowThreshold)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'cumcolor') then
    FCumColor := ChartColorHex(Value);
end;

function TChartParetoSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString = ''): SystemString;
begin
  if SameText(ParamName, 'threshold') or SameText(ParamName, 'target') then
    Result := ChartFormatNumber(FThreshold, 0)
  else if SameText(ParamName, 'showcum') then
    Result := ChartBoolText(FShowCum)
  else if SameText(ParamName, 'showthreshold') then
    Result := ChartBoolText(FShowThreshold)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartParetoSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, N: Integer;
  Value, Base, X, Half, BandLeft, BandRight, SlotWidth, Slot: Double;
  X0, X1, Y0, Y1, T, Total, Cum, Frac, PlotTop, PlotBottom: Double;
  R: TRectV2;
  Fill, Edge, CumColor: TDEColor;
  Pts: TArrayVec2;
  Fracs: TArray<Double>;
  Fills: TArray<TDEColor>;
  Tops: TArray<Double>;
  LabelColor: TDEColor;
  LastX: Double;
begin
  Count := Ctx.Data.RowCount;
  if Count < 1 then
    Exit;

  Edge := ChartColorDarken(Color, 0.35);
  PlotTop := Ctx.PlotRect[0, 1];
  PlotBottom := Ctx.PlotRect[1, 1];
  if PlotBottom - PlotTop < 4 then
    Exit;

  Total := 0;
  for i := 0 to Count - 1 do
    if HasSample(i) then
      Total := Total + Abs(YValue(i));
  if Total <= ChartEpsilon then
    Exit;

  Slot := BarSlot;
  SetLength(Pts, Count);
  SetLength(Fracs, Count);
  SetLength(Fills, Count);
  SetLength(Tops, Count);
  N := 0;
  Cum := 0;

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;

    Value := YValue(i);
    Base := 0;
    if Stacked then
    begin
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Value);
      Ctx.Stack.Add(EffectiveStackGroup, i, Value);
    end;

    X := XValue(i);
    Half := BandHalfWidth(Ctx, i);
    BandLeft := X - Half;
    BandRight := X + Half;
    SlotWidth := (BandRight - BandLeft) / Math.Max(1, BarSlotCount);
    BandLeft := BandLeft + Slot * SlotWidth;
    BandRight := BandLeft + SlotWidth;
    X := (BandLeft + BandRight) * 0.5;
    Half := (BandRight - BandLeft) * FBarWidth * 0.5;
    BandLeft := X - Half;
    BandRight := X + Half;

    X0 := Ctx.XAxis.ValueToPixel(BandLeft);
    X1 := Ctx.XAxis.ValueToPixel(BandRight);
    Y0 := Ctx.YAxis.ValueToPixel(Base);
    Y1 := Ctx.YAxis.ValueToPixel(Value);
    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    R := ChartRect(X0, Math.Min(Y0, Y1), X1, Math.Max(Y0, Y1));
    if ChartRectWidth(R) < 1.5 then
      R[1, 0] := R[0, 0] + 1.5;
    Fill := Color;
    Ctx.Canvas.FillRectangle(R, Fill);
    Ctx.Canvas.Rectangle(R, Edge, 0.9);

    { The cumulative share rides the plot height rather than the value axis: a
      total far larger than any single bar would otherwise flatten the line. }
    Cum := Cum + Abs(Value);
    Frac := EnsureRange(Cum / Total, 0.0, 1.0);
    Pts[N] := ChartVec(Ctx.XAxis.ValueToPixel(X),
      PlotBottom - Frac * (PlotBottom - PlotTop));
    Fracs[N] := Frac;
    Fills[N] := Fill;
    Tops[N] := Math.Min(Y0, Y1);
    Inc(N);
  end;

  if FShowThreshold then
  begin
    Y1 := PlotBottom - (FThreshold / 100.0) * (PlotBottom - PlotTop);
    if Y1 > PlotTop then
      Ctx.Canvas.DashedLine(ChartVec(Ctx.PlotRect[0, 0], Y1),
        ChartVec(Ctx.PlotRect[1, 0], Y1),
        ChartColorMix(Ctx.Theme.PlotBackground, Ctx.Theme.TextColor, 0.55),
        1.0, 5.0, 4.0);
  end;

  if FCumColor[3] > 0 then
    CumColor := FCumColor
  else
    CumColor := ChartColorLighten(Color, 0.30);
  CumColor[3] := 1;

  if FShowCum and (N > 0) then
  begin
    SetLength(Pts, N);
    Ctx.Canvas.Polyline(Pts, CumColor, 2.0, False);
    for i := 0 to N - 1 do
      Ctx.Canvas.Circle(Pts[i], 2.4, 2.4, CumColor, 1.0, True);
  end;

  { The running share is worth printing only where two labels cannot collide;
    the first point starts a band and every later one has to clear 34 px from
    the last label. }
  if FShowValues and (N > 0) then
  begin
    LastX := -1.0E9;
    for i := 0 to N - 1 do
    begin
      if (i > 0) and (Pts[i][0] - LastX < 34) then
        Continue;
      LastX := Pts[i][0];
      { Over the bar body the light cumulative colour disappears, so the label
        switches to the bar-folded contrast; above the bar it keeps the line colour. }
      if Pts[i][1] > Tops[i] then
        LabelColor := ChartContrastColor(Fills[i], CumColor)
      else
        LabelColor := CumColor;
      Ctx.Canvas.Text(ChartVec(Pts[i][0], Pts[i][1] - 4),
        ChartFormatNumber(Fracs[i] * 100, 0) + '%',
        Ctx.Theme.TickFontSize * 0.85, LabelColor, ctaCenter, ctbBottom);
    end;
  end;

  SetLength(Pts, 0);
  SetLength(Fracs, 0);
  SetLength(Fills, 0);
  SetLength(Tops, 0);
end;

procedure TChartLollipopSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, X, Half, BandLeft, BandRight, SlotWidth: Double;
  BasePix, TopPix, CX, HeadRadius: Double;
  BorderColor: TDEColor;
  P, Q: TVec2;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  BorderColor := ChartColorDarken(Color, 0.35);
  HeadRadius := Math.Max(2.0, MarkerSize);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Value := YValue(i);

    X := XValue(i);
    Half := BandHalfWidth(Ctx, i);
    BandLeft := X - Half;
    BandRight := X + Half;
    SlotWidth := (BandRight - BandLeft) / Slots;
    BandLeft := BandLeft + Slot * SlotWidth;
    BandRight := BandLeft + SlotWidth;
    CX := (BandLeft + BandRight) * 0.5;

    { The stem always starts at the axis baseline, not at the previous value:
      a lollipop reads as "this much above zero", so the baseline is part of the
      mark. Stems use the bar width only through the slot, not through barwidth. }
    BasePix := Ctx.YAxis.ValueToPixel(0);
    TopPix := Ctx.YAxis.ValueToPixel(Value);
    P := ChartVec(Ctx.XAxis.ValueToPixel(CX), BasePix);
    Q := ChartVec(Ctx.XAxis.ValueToPixel(CX), TopPix);
    Ctx.Canvas.Line(P, Q, Color, FStemWidth);

    Ctx.Canvas.Marker(Q, Marker, HeadRadius, Color, BorderColor, 1.0);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ diverging                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartDivergingSeries.Create;
begin
  inherited Create;
  FBaseValue := 0;
  FPosColor := ChartColorHex('#5BC78EFF');
  FNegColor := ChartColorHex('#E0736FFF');
  FPosSet := False;
  FNegSet := False;
  FBarWidth := 0.68;
end;

function TChartDivergingSeries.SeriesTypeName: SystemString;
begin
  Result := 'diverging';
end;

function TChartDivergingSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartDivergingSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'base') then
    FBaseValue := ChartStrToFloatDef(Value, FBaseValue)
  else if SameText(ParamName, 'poscolor') then
  begin
    FPosColor := ChartColorHex(Value);
    FPosText := Value;
    FPosSet := True;
  end
  else if SameText(ParamName, 'negcolor') then
  begin
    FNegColor := ChartColorHex(Value);
    FNegText := Value;
    FNegSet := True;
  end
  else if SameText(ParamName, 'barwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.05, 1.0);
  end;
end;

function TChartDivergingSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'base') then
    Result := ChartFormatNumber(FBaseValue, 3)
  else if SameText(ParamName, 'poscolor') then
    Result := FPosText
  else if SameText(ParamName, 'negcolor') then
    Result := FNegText
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartDivergingSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, X, Half, BandLeft, BandRight, SlotWidth: Double;
  BasePix, ValuePix, X0, X1, Y0, Y1, T: Double;
  R: TRectV2;
  FillColor, BorderColor: TDEColor;
begin  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Value := YValue(i);

    X := XValue(i);
    Half := BandHalfWidth(Ctx, i);
    BandLeft := X - Half;
    BandRight := X + Half;
    SlotWidth := (BandRight - BandLeft) / Slots;
    BandLeft := BandLeft + Slot * SlotWidth;
    BandRight := BandLeft + SlotWidth;

    X := (BandLeft + BandRight) * 0.5;
    Half := (BandRight - BandLeft) * FBarWidth * 0.5;

    X0 := Ctx.XAxis.ValueToPixel(X - Half);
    X1 := Ctx.XAxis.ValueToPixel(X + Half);
    { The bar starts at the reference, not at zero: a deviation chart has to
      show which side of the plan a month landed on. }
    BasePix := Ctx.YAxis.ValueToPixel(FBaseValue);
    ValuePix := Ctx.YAxis.ValueToPixel(Value);

    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    Y0 := BasePix;
    Y1 := ValuePix;
    if Y0 > Y1 then
    begin
      T := Y0;
      Y0 := Y1;
      Y1 := T;
    end;

    R := ChartRect(X0, Y0, X1, Y1);
    if ChartRectHeight(R) < 1 then
      R[1, 1] := R[0, 1] + 1;

    { Gains keep the series colour; losses fall back to the loss red unless the
      page asked for its own negative tone. }
    if Value >= FBaseValue then
    begin
      if FPosSet then
        FillColor := FPosColor
      else
        FillColor := Color;
    end
    else
      FillColor := FNegColor;
    BorderColor := ChartColorDarken(FillColor, 0.35);

    Ctx.Canvas.FillRectangle(R, FillColor);
    if FBarBorder and (FBorderWidth > 0) then
      Ctx.Canvas.Rectangle(R, BorderColor, FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ stack100                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartStack100Series.Create;
begin
  inherited Create;
  { A percentage column must fill its slot edge to edge, otherwise the reader
    sees gaps between segments of one row. }
  FBarWidth := 0.74;
  FBarBorder := True;
  FShowSegmentLabels := False;
  FMinLabelShare := 6.0;
  Stacked := True;
end;

function TChartStack100Series.SeriesTypeName: SystemString;
begin
  Result := 'stack100';
end;

function TChartStack100Series.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartStack100Series.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  X, Y: Double;
begin
  if not Valid then
    Exit;
  { The cap is a hundred, not the row total: a share plot whose axis runs to
    380 tells the reader nothing about where the top of a column is. Each row
    still enters the accumulator unscaled, because a segment has to start where
    the previous one stopped. }
  YRange.Include(0);
  YRange.Include(100);
  for i := 0 to AData.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    X := XValue(i);
    Y := YValue(i);
    XRange.Include(X);
    if (Stack <> nil) and Stacked then
      Stack.Add(EffectiveStackGroup, i, Y)
    else
      YRange.Include(Y);
  end;
end;

procedure TChartStack100Series.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'showsegmentlabels') then
    FShowSegmentLabels := ChartStrToBoolDef(Value, FShowSegmentLabels)
  else if SameText(ParamName, 'minlabel') then
  begin
    V := ChartStrToFloatDef(Value, FMinLabelShare);
    FMinLabelShare := EnsureRange(V, 0.0, 100.0);
  end;
end;

function TChartStack100Series.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'showsegmentlabels') then
    Result := ChartBoolText(FShowSegmentLabels)
  else if SameText(ParamName, 'minlabel') then
    Result := ChartFormatNumber(FMinLabelShare, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartStack100Series.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, Total, Share, BaseShare, X, Half, BandLeft, BandRight, SlotWidth: Double;
  X0, X1, Y0, Y1, T: Double;
  R: TRectV2;
  BorderColor: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  BorderColor := ChartColorDarken(Color, 0.35);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;

    { The chart summed every stacked sibling of this row, so dividing by it is
      what turns absolute values into a share. A row with no total (all zeros)
      simply draws nothing. }
    Total := Ctx.Stack.TotalOf(EffectiveStackGroup, i);
    Value := YValue(i);
    if Total > ChartEpsilon then
      Share := Abs(Value) / Total * 100
    else
      Share := 0;
    if Share <= 0 then
      Continue;
    { Negative contributions hang under the zero line, the way a signed stack
      does; the base is tracked in percentage space so the segments abut. }
    if Value < 0 then
      Share := -Share;
    BaseShare := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Share);
    Ctx.Stack.Add(EffectiveStackGroup, i, Share);

    X := XValue(i);
    Half := BandHalfWidth(Ctx, i);
    BandLeft := X - Half;
    BandRight := X + Half;
    SlotWidth := (BandRight - BandLeft) / Slots;
    BandLeft := BandLeft + Slot * SlotWidth;
    BandRight := BandLeft + SlotWidth;

    X := (BandLeft + BandRight) * 0.5;
    Half := (BandRight - BandLeft) * FBarWidth * 0.5;

    X0 := Ctx.XAxis.ValueToPixel(X - Half);
    X1 := Ctx.XAxis.ValueToPixel(X + Half);
    Y0 := Ctx.YAxis.ValueToPixel(BaseShare);
    Y1 := Ctx.YAxis.ValueToPixel(BaseShare + Share);

    if X0 > X1 then
    begin
      T := X0;
      X0 := X1;
      X1 := T;
    end;
    if Y0 > Y1 then
    begin
      T := Y0;
      Y0 := Y1;
      Y1 := T;
    end;

    R := ChartRect(X0, Y0, X1, Y1);
    if ChartRectHeight(R) < 1 then
      R[1, 1] := R[0, 1] + 1;

    Ctx.Canvas.FillRectangle(R, Color);
    if FBarBorder and (FBorderWidth > 0) then
      Ctx.Canvas.Rectangle(R, BorderColor, FBorderWidth);

    { A share written inside the segment, but only when the segment is tall
      enough to hold it: a 3% sliver with a label is worse than no label. }
    if FShowSegmentLabels and (Abs(Share) >= FMinLabelShare) then
      Ctx.Canvas.Text(ChartVec((X0 + X1) * 0.5, (Y0 + Y1) * 0.5),
        ChartFormatNumber(Abs(Share), 0) + '%', Ctx.Theme.TickFontSize,
        ChartContrastColor(Color, Ctx.Theme.TextColor), ctaCenter, ctbMiddle);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ gantt                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartGanttSeries.Create;
begin
  inherited Create;
  { `y` carries the length of each task, `x` the start of it; a page that wants
    different column names says start=<start column>, duration=<length column>
    and task=<name column>. }
  FStartColumn := '';
  FDurationColumn := '';
  FTaskColumn := 'task';
  FRowTotal := 0;
  FBarHeight := 0.56;
  FShowDuration := True;
  FFlipRows := True;
  FTodaySet := False;
  FToday := 0;
  { ChartColor takes normalised components (0..1), not a byte triple: 230,120,
    110 would clamp to white and the status line would vanish into the grid. }
  FTodayColor := ChartColor(0.93, 0.42, 0.36, 1.0);
  Marker := cmsNone;
end;

function TChartGanttSeries.SeriesTypeName: SystemString;
begin
  Result := 'gantt';
end;

function TChartGanttSeries.TextOf(const Row: Integer): SystemString;
begin
  if (FTaskCol <> nil) and FTaskCol.HasValue(Row) then
    Result := FTaskCol.Texts[Row]
  else
    Result := '';
  if Result = '' then
    Result := Format('Row %d', [Row + 1]);
end;

procedure TChartGanttSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
begin
  inherited Prepare(AData, ARowCount);
  FRowTotal := ARowCount;
  FStartCol := nil;
  FTaskCol := nil;
  FDurCol := nil;
  if AData = nil then
    Exit;
  if Trim(FStartColumn) <> '' then
    FStartCol := AData.FindColumn(FStartColumn)
  else
    { Without an explicit start column the x column is the start, which is the
      shortest form a page can write. }
    FStartCol := XColumnRef;
  if Trim(FTaskColumn) <> '' then
    FTaskCol := AData.FindColumn(FTaskColumn);
  FDurationColumn := Trim(FDurationColumn);
  if FDurationColumn <> '' then
    FDurCol := AData.FindColumn(FDurationColumn);
  if (FStartCol = nil) or (FStartCol.Kind <> cckNumber) then
    FStartCol := nil;
end;

function TChartGanttSeries.LengthOf(const Row: Integer): Double;
begin
  if (FDurCol <> nil) and FDurCol.HasValue(Row) then
    Result := FDurCol.Numbers[Row]
  else if HasSample(Row) then
    Result := YValue(Row)
  else
    Result := 0;
  if Result < 0 then
    Result := 0;
end;

function TChartGanttSeries.EndOf(const Row: Integer): Double;
begin
  Result := FStartCol.Numbers[Row] + LengthOf(Row);
end;

procedure TChartGanttSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

function TChartGanttSeries.RequiresZeroBase: Boolean;
begin
  { A schedule axis starts at the first start date, not at zero: a project that
    begins in week 20 would otherwise waste 20 empty weeks of the slide. }
  Result := False;
end;

procedure TChartGanttSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  S, E: Double;
begin
  if not Valid then
    Exit;
  if FStartCol = nil then
    Exit;
  for i := 0 to AData.RowCount - 1 do
  begin
    if not FStartCol.HasValue(i) then
      Continue;
    S := FStartCol.Numbers[i];
    E := EndOf(i);
    XRange.Include(S);
    XRange.Include(E);
  end;
  if FTodaySet then
    XRange.Include(FToday);
end;

function TChartGanttSeries.ProvidesCategories(const ADirection: TChartAxisDirection): Boolean;
begin
  Result := (ADirection = cadVertical) and (FTaskCol <> nil) and (FRowTotal > 0);
end;

function TChartGanttSeries.ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer;
begin
  if ProvidesCategories(ADirection) then
    Result := FRowTotal
  else
    Result := 0;
end;

function TChartGanttSeries.ProvidedCategoryText(const ADirection: TChartAxisDirection;
  const Index: Integer): SystemString;
var
  N: Integer;
begin
  if not ProvidesCategories(ADirection) then
    Exit('');
  { Row zero is the first task, and the first task belongs at the top. A screen
    y axis counts upward, so the labels have to be handed over reversed as well,
    otherwise the list would read upward against the bars. }
  N := FRowTotal;
  if FFlipRows then
    Result := TextOf(N - 1 - Index)
  else
    Result := TextOf(Index);
end;

procedure TChartGanttSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'start') then
    FStartColumn := Value
  else if SameText(ParamName, 'task') or SameText(ParamName, 'label') then
    FTaskColumn := Value
  else if SameText(ParamName, 'duration') or SameText(ParamName, 'length') then
    FDurationColumn := Value
  else if SameText(ParamName, 'barheight') then
  begin
    V := ChartStrToFloatDef(Value, FBarHeight);
    FBarHeight := EnsureRange(V, 0.1, 1.0);
  end
  else if SameText(ParamName, 'showduration') then
    FShowDuration := ChartStrToBoolDef(Value, FShowDuration)
  else if SameText(ParamName, 'fliprows') then
    FFlipRows := ChartStrToBoolDef(Value, FFlipRows)
  else if SameText(ParamName, 'today') then
  begin
    FToday := ChartStrToFloatDef(Value, FToday);
    FTodaySet := Value <> '';
  end
  else if SameText(ParamName, 'todaycolor') then
    FTodayColor := ChartStrToColorDef(Value, FTodayColor);
end;

function TChartGanttSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'start') then
    Result := FStartColumn
  else if SameText(ParamName, 'task') or SameText(ParamName, 'label') then
    Result := FTaskColumn
  else if SameText(ParamName, 'duration') or SameText(ParamName, 'length') then
    Result := FDurationColumn
  else if SameText(ParamName, 'barheight') then
    Result := ChartFormatNumber(FBarHeight, 3)
  else if SameText(ParamName, 'showduration') then
    Result := ChartBoolText(FShowDuration)
  else if SameText(ParamName, 'fliprows') then
    Result := ChartBoolText(FFlipRows)
  else if SameText(ParamName, 'today') then
  begin
    if FTodaySet then
      Result := ChartFormatNumber(FToday, 2)
    else
      Result := '';
  end
  else if SameText(ParamName, 'todaycolor') then
    Result := ChartColorToHex(FTodayColor)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartGanttSeries.Draw(const Ctx: TChartDrawContext);
var
  Rows, i, Idx: Integer;
  YTop, YBot, BandH, YC, Half, X0, X1, S, E, Mark: Double;
  R: TRectV2;
  Fill, BorderColor: TDEColor;
  Txt: SystemString;
  Size: TVec2;
  Pts: TArrayVec2;
begin
  Rows := Ctx.Data.RowCount;
  if (Rows = 0) or (FStartCol = nil) then
    Exit;
  YTop := Ctx.YAxis.ValueToPixel(Rows - 1 + 0.5);
  YBot := Ctx.YAxis.ValueToPixel(-0.5);
  BandH := Abs(YBot - YTop) / Rows;
  Half := BandH * FBarHeight * 0.5;
  if Half < 1.5 then
    Half := 1.5;

  { The status line goes down first so the bars keep it behind them, the way a
    printed plan is read: the schedule covers the marker, not the other way. }
  if FTodaySet then
  begin
    X0 := Ctx.XAxis.ValueToPixel(FToday);
    Ctx.Canvas.Line(ChartVec(X0, Ctx.PlotRect[0, 1]),
      ChartVec(X0, Ctx.PlotRect[1, 1]), FTodayColor, 1.4);
  end;

  for i := 0 to Rows - 1 do
  begin
    if not FStartCol.HasValue(i) then
      Continue;
    if FFlipRows then
      Idx := Rows - 1 - i
    else
      Idx := i;
    YC := Ctx.YAxis.ValueToPixel(Idx);
    S := FStartCol.Numbers[i];
    E := EndOf(i);

    if Length(FPalette) > 0 then
      Fill := FPalette[i mod Length(FPalette)]
    else
      Fill := Color;
    BorderColor := ChartColorDarken(Fill, 0.30);

    if E - S <= ChartEpsilon then
    begin
      { A zero-length task is a milestone, so it is drawn as the diamond every
        project slide uses instead of a hairline no one can see. }
      Mark := Half * 1.05;
      SetLength(Pts, 4);
      Pts[0] := ChartVec(Ctx.XAxis.ValueToPixel(S), YC - Mark);
      Pts[1] := ChartVec(Ctx.XAxis.ValueToPixel(S) + Mark, YC);
      Pts[2] := ChartVec(Ctx.XAxis.ValueToPixel(S), YC + Mark);
      Pts[3] := ChartVec(Ctx.XAxis.ValueToPixel(S) - Mark, YC);
      Ctx.Canvas.FillPolygon(Pts, Fill);
      Ctx.Canvas.Polyline(Pts, BorderColor, 0.9, True);
      Continue;
    end;

    X0 := Ctx.XAxis.ValueToPixel(S);
    X1 := Ctx.XAxis.ValueToPixel(E);
    if X1 < X0 then
    begin
      Mark := X0; X0 := X1; X1 := Mark;
    end;
    R := ChartRect(X0, YC - Half, X1, YC + Half);
    if ChartRectWidth(R) < 2 then
      R[1, 0] := R[0, 0] + 2;

    Ctx.Canvas.FillRectangle(R, Fill);
    Ctx.Canvas.Rectangle(R, BorderColor, 0.8);

    Txt := '';
    if FShowDuration and (E - S > ChartEpsilon) then
      Txt := ChartFormatNumber(E - S, 0);
    if Txt <> '' then
    begin
      Size := Ctx.Canvas.TextSize(Txt, Ctx.Theme.TickFontSize);
      if Size[0] <= ChartRectWidth(R) - 6 then
        Ctx.Canvas.Text(ChartVec((R[0, 0] + R[1, 0]) * 0.5, YC), Txt,
          Ctx.Theme.TickFontSize, ChartContrastColor(Fill, Ctx.Theme.TextColor),
          ctaCenter, ctbMiddle);
    end;
  end;
end;

initialization
  RegisterChartSeries('bar', TChartBarSeries);
  RegisterChartSeries('pareto', TChartParetoSeries);
  RegisterChartSeries('lollipop', TChartLollipopSeries);
  RegisterChartSeries('diverging', TChartDivergingSeries);
  RegisterChartSeries('stack100', TChartStack100Series);
  RegisterChartSeries('gantt', TChartGanttSeries);

end.
