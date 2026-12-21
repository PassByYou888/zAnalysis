{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Axis                                                 * }
{ * Value <-> pixel mapping, tick generation and axis painting.               * }
{ *                                                                           * }
{ * Supported scales: linear, logarithmic (base 10), categorical bands and     * }
{ * time (values are Unix seconds, formatted as UTC).                          * }
{ *                                                                           * }
{ * The axis keeps the data range untouched and generates "nice" ticks that    * }
{ * may extend slightly outside it; ticks outside the plot are simply clipped, * }
{ * which is what matplotlib/origin-style axes do.                             * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Axis;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas;

type
  TChartAxisScale = (casLinear, casLog10, casCategory, casTime);
  TChartAxisDirection = (cadHorizontal, cadVertical);
  { Which plot edge the axis labels live on. caeLow is the historic placement:
    the left edge for a vertical axis and the bottom edge for a horizontal one.
    caeHigh mirrors it onto the right (vertical) or top (horizontal) edge, which
    is what a secondary percentage axis uses. }
  TChartAxisEdge = (caeLow, caeHigh);

  TChartTick = record
    Value: Double;
    Text: SystemString;
  end;
  TChartTicks = array of TChartTick;

  TChartAxis = class(TCore_Object_Intermediate)
  private
    FDirection: TChartAxisDirection;
    FPlotRect: TRectV2;
    FChartRect: TRectV2;
    FTicks: TChartTicks;
    FComputedStep: Double;
    FCategories: TChartStringArray;
    FLabelsDrawn: Integer;
    FLabelsSlots: Integer;
    function GetTickCountActual: Integer;
    function GetTick(const Index: Integer): TChartTick;
    function CategoryLabel(const Index: Integer): SystemString;
    procedure SetCategories(const Value: TChartStringArray);
  protected
    procedure BuildLinearTicks;
    procedure BuildLogTicks;
    procedure BuildCategoryTicks;
    procedure BuildTimeTicks;
  public
    Title: SystemString;
    Scale: TChartAxisScale;
    AutoRange: Boolean;
    MinValue: Double;
    MaxValue: Double;
    Reversed: Boolean;
    TickCount: Integer;
    TickFormat: SystemString;
    { Count axes (histogram bins, record counts) only make sense with whole
      numbers; the linear generator then refuses steps below 1. }
    TickInteger: Boolean;
    ShowAxis: Boolean;
    ShowLabels: Boolean;
    ShowTicks: Boolean;
    ShowGrid: Boolean;
    ShowZeroLine: Boolean;
    LabelGap: Double;
    { Plot edge the baseline, ticks and labels sit on. }
    Edge: TChartAxisEdge;

    constructor Create; virtual;

    procedure SetRange(const AMin, AMax: Double);
    procedure ResetRange;

    { Prepares pixel mapping and regenerates ticks. ChartRect is used for
      labels and titles that live outside the plot area. }
    procedure Prepare(const APlotRect, AChartRect: TRectV2;
      const ADirection: TChartAxisDirection);

    function ValueToPixel(const V: Double): Double;
    function PixelToValue(const PX: Double): Double;

    procedure BuildTicks;

    { Space required outside the plot rectangle. }
    function MeasureLabels(const Canvas: TChartCanvas; const Theme: TChartTheme): Double;
    function MeasureFull(const Canvas: TChartCanvas; const Theme: TChartTheme): Double;

    procedure DrawGrid(const Canvas: TChartCanvas; const Theme: TChartTheme);
    procedure DrawAxis(const Canvas: TChartCanvas; const Theme: TChartTheme);

    function FormatValue(const V, Step: Double): SystemString;

    { Category support. AddCategory ignores duplicates (case insensitive). }
    procedure AddCategory(const S: SystemString);
    procedure ClearCategories;

    property Categories: TChartStringArray read FCategories write SetCategories;
    property Ticks: TChartTicks read FTicks;
    property TickCountActual: Integer read GetTickCountActual;
    { How many tick captions the last DrawAxis could place, and how many tick
      slots it considered. A crowded category axis drops some captions (see
      the slot test in DrawAxis), so drawn < slots is the normal reading there
      and the pair is what the gate asserts against. }
    property LabelsDrawn: Integer read FLabelsDrawn;
    property LabelsSlots: Integer read FLabelsSlots;
    property ComputedStep: Double read FComputedStep;
    property PlotRect: TRectV2 read FPlotRect;
    property Direction: TChartAxisDirection read FDirection;
  end;

{ "Nice" number rounding used by the linear tick generator. }
function ChartNiceNumber(const X: Double; const RoundToNice: Boolean): Double;

implementation

{ ---------------------------------------------------------------------------- }
{ Helpers                                                                       }
{ ---------------------------------------------------------------------------- }

function ChartNiceNumber(const X: Double; const RoundToNice: Boolean): Double;
var
  Exp: Double;
  F: Double;
begin
  if (X <= 0) or Math.IsNan(X) or Math.IsInfinite(X) then
    Exit(1.0);

  Exp := Floor(Math.Log10(X));
  F := X / Power(10, Exp);
  if RoundToNice then
  begin
    if F < 1.5 then
      F := 1
    else if F < 3 then
      F := 2
    else if F < 7 then
      F := 5
    else
      F := 10;
  end
  else
  begin
    if F < 1 then
      F := 1
    else if F < 2 then
      F := 2
    else if F < 5 then
      F := 5
    else
      F := 10;
  end;
  Result := F * Power(10, Exp);
end;

function ChartUnixToDateTime(const Seconds: Double): TDateTime;
begin
  { Unix epoch (1970-01-01) expressed in Delphi TDateTime days. }
  Result := Seconds / 86400.0 + 25569.0;
end;

{ ---------------------------------------------------------------------------- }
{ Construction                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartAxis.Create;
begin
  inherited Create;
  Title := '';
  Scale := casLinear;
  AutoRange := True;
  MinValue := 0;
  MaxValue := 1;
  Reversed := False;
  TickCount := 6;
  TickFormat := '';
  TickInteger := False;
  ShowAxis := True;
  ShowLabels := True;
  ShowTicks := True;
  ShowGrid := True;
  ShowZeroLine := True;
  LabelGap := 2.0;
  FDirection := cadHorizontal;
  Edge := caeLow;
  FPlotRect := ChartRect(0, 0, 1, 1);
  FChartRect := ChartRect(0, 0, 1, 1);
  FComputedStep := 1;
  SetLength(FTicks, 0);
  SetLength(FCategories, 0);
end;

procedure TChartAxis.SetRange(const AMin, AMax: Double);
begin
  AutoRange := False;
  MinValue := AMin;
  MaxValue := AMax;
end;

procedure TChartAxis.ResetRange;
begin
  AutoRange := True;
end;

procedure TChartAxis.SetCategories(const Value: TChartStringArray);
begin
  FCategories := Copy(Value, 0, Length(Value));
end;

procedure TChartAxis.ClearCategories;
begin
  SetLength(FCategories, 0);
end;

procedure TChartAxis.AddCategory(const S: SystemString);
var
  i, N: Integer;
begin
  for i := 0 to High(FCategories) do
    if SameText(FCategories[i], S) then
      Exit;
  N := Length(FCategories);
  SetLength(FCategories, N + 1);
  FCategories[N] := S;
end;

function TChartAxis.CategoryLabel(const Index: Integer): SystemString;
begin
  if (Index >= 0) and (Index < Length(FCategories)) then
    Result := FCategories[Index]
  else
    Result := IntToStr(Index);
end;

function TChartAxis.GetTickCountActual: Integer;
begin
  Result := Length(FTicks);
end;

function TChartAxis.GetTick(const Index: Integer): TChartTick;
begin
  Result := FTicks[Index];
end;

{ ---------------------------------------------------------------------------- }
{ Mapping                                                                       }
{ ---------------------------------------------------------------------------- }

procedure TChartAxis.Prepare(const APlotRect, AChartRect: TRectV2;
  const ADirection: TChartAxisDirection);
begin
  FPlotRect := APlotRect;
  FChartRect := AChartRect;
  FDirection := ADirection;

  if not (Scale in [casCategory]) then
  begin
    if (not AutoRange) and (Abs(MaxValue - MinValue) < ChartEpsilon) then
    begin
      MinValue := MinValue - 1;
      MaxValue := MaxValue + 1;
    end;
  end;

  if Scale = casLog10 then
  begin
    if MinValue <= 0 then
      MinValue := 1.0E-6;
    if MaxValue <= MinValue then
      MaxValue := MinValue * 10;
  end;

  BuildTicks;
end;

function TChartAxis.ValueToPixel(const V: Double): Double;
var
  T, LMin, LMax, LV: Double;
  W, H: Double;
begin
  if Scale = casLog10 then
  begin
    LMin := Math.Log10(Math.Max(MinValue, ChartEpsilon));
    LMax := Math.Log10(Math.Max(MaxValue, ChartEpsilon));
    LV := Math.Log10(Math.Max(V, ChartEpsilon));
  end
  else
  begin
    LMin := MinValue;
    LMax := MaxValue;
    LV := V;
  end;

  if Abs(LMax - LMin) < ChartEpsilon then
    T := 0.5
  else
    T := (LV - LMin) / (LMax - LMin);

  if Reversed then
    T := 1 - T;

  W := ChartRectWidth(FPlotRect);
  H := ChartRectHeight(FPlotRect);
  if FDirection = cadHorizontal then
    Result := FPlotRect[0, 0] + T * W
  else
    Result := FPlotRect[1, 1] - T * H;
end;

function TChartAxis.PixelToValue(const PX: Double): Double;
var
  T, LMin, LMax: Double;
  W, H: Double;
begin
  W := ChartRectWidth(FPlotRect);
  H := ChartRectHeight(FPlotRect);
  if FDirection = cadHorizontal then
  begin
    if Abs(W) < ChartEpsilon then
      T := 0
    else
      T := (PX - FPlotRect[0, 0]) / W;
  end
  else
  begin
    if Abs(H) < ChartEpsilon then
      T := 0
    else
      T := (FPlotRect[1, 1] - PX) / H;
  end;

  if Reversed then
    T := 1 - T;

  if Scale = casLog10 then
  begin
    LMin := Math.Log10(Math.Max(MinValue, ChartEpsilon));
    LMax := Math.Log10(Math.Max(MaxValue, ChartEpsilon));
    Result := Power(10, LMin + T * (LMax - LMin));
  end
  else
    Result := MinValue + T * (MaxValue - MinValue);
end;

{ ---------------------------------------------------------------------------- }
{ Tick generation                                                               }
{ ---------------------------------------------------------------------------- }

procedure TChartAxis.BuildTicks;
begin
  case Scale of
    casLog10: BuildLogTicks;
    casCategory: BuildCategoryTicks;
    casTime: BuildTimeTicks;
  else
    BuildLinearTicks;
  end;
end;

procedure TChartAxis.BuildLinearTicks;
var
  Span, RawStep, Step, First, V: Double;
  N, i: Integer;
begin
  SetLength(FTicks, 0);
  Span := MaxValue - MinValue;
  if (Span <= ChartEpsilon) or Math.IsNan(Span) or Math.IsInfinite(Span) then
  begin
    FComputedStep := 1;
    SetLength(FTicks, 1);
    FTicks[0].Value := MinValue;
    FTicks[0].Text := FormatValue(MinValue, 1);
    Exit;
  end;

  RawStep := Span / Math.max(1, TickCount);
  Step := ChartNiceNumber(RawStep, True);
  if TickInteger then
  begin
    { Nice steps are 1/2/5 times a power of ten; anything below one would
      produce fractional counts, so promote it to a single unit. }
    if Step < 1 then
      Step := 1;
  end;
  FComputedStep := Step;

  { Hard guard: pathological ranges must not generate thousands of ticks. }
  while (Span / Step) > ChartMaxTicks do
    Step := Step * 2;

  First := Ceil(MinValue / Step - 1.0E-9) * Step;
  N := Round((MaxValue - First) / Step);
  if N < 0 then
    N := 0;
  if N > ChartMaxTicks then
    N := ChartMaxTicks;
  SetLength(FTicks, N + 1);
  for i := 0 to N do
  begin
    V := First + i * Step;
    FTicks[i].Value := V;
    FTicks[i].Text := FormatValue(V, Step);
  end;
end;

procedure TChartAxis.BuildLogTicks;
var
  EMin, EMax, E, M: Integer;
  Base, V: Double;
  R: Integer;
begin
  SetLength(FTicks, 0);
  if (MinValue <= 0) or (MaxValue <= MinValue) then
  begin
    FComputedStep := 1;
    Exit;
  end;

  EMin := Floor(Math.Log10(MinValue));
  EMax := Ceil(Math.Log10(MaxValue));
  FComputedStep := Power(10, EMin);
  R := 0;
  for E := EMin to EMax do
  begin
    Base := Power(10, E);
    for M := 1 to 9 do
    begin
      if (M <> 1) and (M <> 2) and (M <> 5) then
        Continue;
      V := M * Base;
      if (V < MinValue - ChartEpsilon) or (V > MaxValue + ChartEpsilon) then
        Continue;
      if R >= ChartMaxTicks then
        Break;
      SetLength(FTicks, R + 1);
      FTicks[R].Value := V;
      FTicks[R].Text := FormatValue(V, Base);
      Inc(R);
    end;
  end;
  if Length(FTicks) > 1 then
    FComputedStep := FTicks[1].Value - FTicks[0].Value;
end;

procedure TChartAxis.BuildCategoryTicks;
var
  i, First, Last, N: Integer;
begin
  SetLength(FTicks, 0);
  FComputedStep := 1;
  First := Ceil(MinValue + 1.0E-9);
  Last := Floor(MaxValue - 1.0E-9);
  if Last < First then
  begin
    First := Round(MinValue);
    Last := First;
  end;
  N := Last - First + 1;
  if N > ChartMaxTicks then
    N := ChartMaxTicks;
  SetLength(FTicks, N);
  for i := 0 to N - 1 do
  begin
    FTicks[i].Value := First + i;
    FTicks[i].Text := CategoryLabel(First + i);
  end;
end;

procedure TChartAxis.BuildTimeTicks;
const
  { Seconds per step, from one second to one year. }
  Steps: array[0..20] of Double = (1, 2, 5, 10, 15, 30,
    60, 120, 300, 600, 900, 1800,
    3600, 7200, 10800, 21600, 43200, 86400,
    172800, 604800, 2592000);
  Steps2: array[0..1] of Double = (7776000, 31536000);
var
  Span, Target, Step, First: Double;
  i, N: Integer;
  V: Double;
begin
  SetLength(FTicks, 0);
  Span := MaxValue - MinValue;
  if Span <= 0 then
  begin
    FComputedStep := 1;
    Exit;
  end;

  Target := Span / Math.max(2, TickCount);
  Step := Steps[High(Steps)];
  for i := 0 to High(Steps) do
    if Steps[i] >= Target then
    begin
      Step := Steps[i];
      Break;
    end;
  if Step < Target then
    for i := 0 to High(Steps2) do
      if Steps2[i] >= Target then
      begin
        Step := Steps2[i];
        Break;
      end;
  if Step < Target then
    Step := 31536000;

  FComputedStep := Step;
  First := Floor(MinValue / Step) * Step;
  N := Round((MaxValue - First) / Step);
  if N < 0 then
    N := 0;
  if N > ChartMaxTicks then
    N := ChartMaxTicks;
  SetLength(FTicks, N + 1);
  for i := 0 to N do
  begin
    V := First + i * Step;
    FTicks[i].Value := V;
    FTicks[i].Text := FormatValue(V, Step);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Formatting                                                                    }
{ ---------------------------------------------------------------------------- }

function TChartAxis.FormatValue(const V, Step: Double): SystemString;
var
  Pattern: SystemString;
begin
  if Scale = casCategory then
    Exit(CategoryLabel(Round(V)));

  if Scale = casTime then
  begin
    Pattern := 'yyyy-mm-dd hh:nn';
    if Step < 60 then
      Pattern := 'hh:nn:ss'
    else if Step < 86400 then
      Pattern := 'hh:nn'
    else if Step < 2592000 then
      Pattern := 'yyyy-mm-dd'
    else if Step < 31536000 then
      Pattern := 'yyyy-mm'
    else
      Pattern := 'yyyy';
    Exit(FormatDateTime(Pattern, ChartUnixToDateTime(V)));
  end;

  if Scale = casLog10 then
    Exit(ChartFormatNumber(V, 6));

  Result := ChartFormatTick(V, Step, TickFormat);
end;

{ ---------------------------------------------------------------------------- }
{ Measurement                                                                   }
{ ---------------------------------------------------------------------------- }

function TChartAxis.MeasureLabels(const Canvas: TChartCanvas; const Theme: TChartTheme): Double;
var
  i: Integer;
  S: TVec2;
begin
  Result := 0;
  if not ShowLabels then
    Exit;
  for i := 0 to High(FTicks) do
  begin
    if (FTicks[i].Value < MinValue - ChartEpsilon) or (FTicks[i].Value > MaxValue + ChartEpsilon) then
      Continue;
    S := Canvas.TextSize(FTicks[i].Text, Theme.TickFontSize);
    if FDirection = cadHorizontal then
      Result := Math.Max(Result, S[1])
    else
      Result := Math.Max(Result, S[0]);
  end;
  if Length(FTicks) = 0 then
    Result := Theme.TickFontSize;
end;

function TChartAxis.MeasureFull(const Canvas: TChartCanvas; const Theme: TChartTheme): Double;
var
  TitleSize: TVec2;
begin
  Result := 0;
  if ShowAxis or ShowTicks then
    Result := Result + Theme.TickLength + 3;
  if ShowLabels then
    Result := Result + MeasureLabels(Canvas, Theme) + 4;
  if Title <> '' then
  begin
    TitleSize := Canvas.TextSize(Title, Theme.AxisTitleFontSize);
    if FDirection = cadHorizontal then
      Result := Result + TitleSize[1] + 6
    else
      Result := Result + TitleSize[1] + 6;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Painting                                                                      }
{ ---------------------------------------------------------------------------- }

procedure TChartAxis.DrawGrid(const Canvas: TChartCanvas; const Theme: TChartTheme);
var
  i, Loop: Integer;
  P, Q: TVec2;
begin
  if not ShowGrid then
    Exit;
  for i := 0 to High(FTicks) do
  begin
    if (FTicks[i].Value < MinValue - ChartEpsilon) or
      (FTicks[i].Value > MaxValue + ChartEpsilon) then
      Continue;
    case FDirection of
      cadHorizontal:
        begin
          P := ChartVec(ValueToPixel(FTicks[i].Value), FPlotRect[0, 1]);
          Q := ChartVec(P[0], FPlotRect[1, 1]);
        end;
    else
      begin
        P := ChartVec(FPlotRect[0, 0], ValueToPixel(FTicks[i].Value));
        Q := ChartVec(FPlotRect[1, 0], P[1]);
      end;
    end;
    Canvas.Line(P, Q, Theme.GridColor, Theme.GridLineWidth);
  end;

  { The zero line is a reference for numeric axes. A category axis maps its
    labels onto -0.5 .. N-0.5, so it also satisfies the min/max test while zero
    means "the first category" -- which drew a full height line through the
    first bar for no reason. Log axes have no zero either. }
  if ShowZeroLine and Theme.ShowZeroLine and (Scale <> casCategory) and
    (Scale <> casLog10) and (MinValue < 0) and (MaxValue > 0) then
  begin
    case FDirection of
      cadHorizontal:
        begin
          P := ChartVec(ValueToPixel(0), FPlotRect[0, 1]);
          Q := ChartVec(P[0], FPlotRect[1, 1]);
        end;
    else
      begin
        P := ChartVec(FPlotRect[0, 0], ValueToPixel(0));
        Q := ChartVec(FPlotRect[1, 0], P[1]);
      end;
    end;
    Canvas.Line(P, Q, Theme.ZeroLineColor, Math.Max(Theme.GridLineWidth, 1));
  end;
  Loop := 0;
end;

procedure TChartAxis.DrawAxis(const Canvas: TChartCanvas; const Theme: TChartTheme);
var
  i: Integer;
  P, Q, Pos_: TVec2;
  LabelSize: TVec2;
  R: TRectV2;
  LastRight, LastBottom: Double;
  X1, X2, Y1, Y2: Double;
  LabelTop: Double;
  ZeroPix: Double;
  TitleSize: TVec2;
begin
  { The counters describe this pass only; an axis that draws nothing leaves
    zeros behind rather than the previous frame's numbers. }
  FLabelsDrawn := 0;
  FLabelsSlots := 0;
  if (not ShowAxis) and (not ShowLabels) and (not ShowTicks) then
    Exit;

  Canvas.PushClip(FChartRect);

  { Axis baseline sits on the plot edge. }
  if ShowAxis then
  begin
    if FDirection = cadHorizontal then
    begin
      P := ChartVec(FPlotRect[0, 0], FPlotRect[1, 1]);
      Q := ChartVec(FPlotRect[1, 0], FPlotRect[1, 1]);
    end
    else
    begin
      if Edge = caeHigh then
      begin
        P := ChartVec(FPlotRect[1, 0], FPlotRect[0, 1]);
        Q := ChartVec(FPlotRect[1, 0], FPlotRect[1, 1]);
      end
      else
      begin
        P := ChartVec(FPlotRect[0, 0], FPlotRect[0, 1]);
        Q := ChartVec(FPlotRect[0, 0], FPlotRect[1, 1]);
      end;
    end;
    Canvas.Line(P, Q, Theme.AxisColor, Theme.AxisLineWidth);
  end;

  LastRight := -1.0E9;
  LastBottom := 1.0E9;

  for i := 0 to High(FTicks) do
  begin
    if (FTicks[i].Value < MinValue - ChartEpsilon) or
      (FTicks[i].Value > MaxValue + ChartEpsilon) then
      Continue;

    if FDirection = cadHorizontal then
    begin
      X1 := ValueToPixel(FTicks[i].Value);
      if ShowTicks then
        Canvas.Line(ChartVec(X1, FPlotRect[1, 1]),
          ChartVec(X1, FPlotRect[1, 1] + Theme.TickLength), Theme.AxisColor,
          Theme.AxisLineWidth);
      if ShowLabels then
      begin
        Inc(FLabelsSlots);
        LabelSize := Canvas.TextSize(FTicks[i].Text, Theme.TickFontSize);
        { Clamp the label box into the plot span instead of dropping the
          first/last label: axes normally show the range endpoints. }
        X1 := ValueToPixel(FTicks[i].Value) - LabelSize[0] * 0.5;
        if X1 < FPlotRect[0, 0] then
          X1 := FPlotRect[0, 0];
        if X1 + LabelSize[0] > FPlotRect[1, 0] then
          X1 := FPlotRect[1, 0] - LabelSize[0];
        { The slot test is on the label's left edge, not its right edge: two
          neighbouring ticks whose text is wider than the tick step used to
          overlap by a few pixels and print "WESWES" where six region names were
          meant to be read. A label that cannot start clear of the previous one
          is dropped, which thins a crowded category axis down to every second
          or third caption instead of overprinting all of them. }
        if X1 >= LastRight + LabelGap then
        begin
          Y1 := FPlotRect[1, 1] + Theme.TickLength + 3;
          R := ChartRect(X1, Y1, X1 + LabelSize[0], Y1 + LabelSize[1]);
          Canvas.Text(R, FTicks[i].Text, Theme.TickFontSize, Theme.TickLabelColor, False);
          LastRight := R[1, 0];
          Inc(FLabelsDrawn);
        end;
      end;
    end
    else
    begin
      Y1 := ValueToPixel(FTicks[i].Value);
      if Edge = caeHigh then
      begin
        if ShowTicks then
          Canvas.Line(ChartVec(FPlotRect[1, 0], Y1),
            ChartVec(FPlotRect[1, 0] + Theme.TickLength, Y1), Theme.AxisColor,
            Theme.AxisLineWidth);
      end
      else if ShowTicks then
        Canvas.Line(ChartVec(FPlotRect[0, 0], Y1),
          ChartVec(FPlotRect[0, 0] - Theme.TickLength, Y1), Theme.AxisColor,
          Theme.AxisLineWidth);
      if ShowLabels then
      begin
        Inc(FLabelsSlots);
        LabelSize := Canvas.TextSize(FTicks[i].Text, Theme.TickFontSize);
        { The collision test uses the label's natural position, not the clamped
          one. A bottom label that had to be pushed up to stay inside the plot
          would otherwise occupy the slot of the next tick and silently delete
          it -- which is exactly what hid the 20% label on a six-tick axis. }
        LabelTop := ValueToPixel(FTicks[i].Value) - LabelSize[1] * 0.5;
        Y1 := LabelTop;
        if Y1 < FPlotRect[0, 1] then
          Y1 := FPlotRect[0, 1];
        if Y1 + LabelSize[1] > FPlotRect[1, 1] then
          Y1 := FPlotRect[1, 1] - LabelSize[1];
        if LabelTop + LabelSize[1] <= LastBottom - LabelGap then
        begin
          if Edge = caeHigh then
          begin
            X2 := FPlotRect[1, 0] + Theme.TickLength + 3;
            R := ChartRect(X2, Y1, X2 + LabelSize[0], Y1 + LabelSize[1]);
          end
          else
          begin
            X2 := FPlotRect[0, 0] - Theme.TickLength - 3;
            R := ChartRect(X2 - LabelSize[0], Y1, X2, Y1 + LabelSize[1]);
          end;
          Canvas.Text(R, FTicks[i].Text, Theme.TickFontSize, Theme.TickLabelColor, False);
          LastBottom := LabelTop;
          Inc(FLabelsDrawn);
        end;
      end;
    end;
  end;

  if Title <> '' then
  begin
    TitleSize := Canvas.TextSize(Title, Theme.AxisTitleFontSize);
    if FDirection = cadHorizontal then
    begin
      X1 := (FPlotRect[0, 0] + FPlotRect[1, 0]) * 0.5;
      Y2 := FPlotRect[1, 1] + Theme.TickLength + 3;
      if ShowLabels then
        Y2 := Y2 + MeasureLabels(Canvas, Theme) + 4;
      R := ChartRect(X1 - TitleSize[0] * 0.5, Y2, X1 + TitleSize[0] * 0.5,
        Y2 + TitleSize[1]);
      Canvas.Text(R, Title, Theme.AxisTitleFontSize, Theme.AxisTitleColor, True);
    end
    else
    begin
      Y2 := (FPlotRect[0, 1] + FPlotRect[1, 1]) * 0.5;
      if Edge = caeHigh then
      begin
        X1 := FPlotRect[1, 0] + Theme.TickLength + 3;
        if ShowLabels then
          X1 := X1 + MeasureLabels(Canvas, Theme) + 4;
        X1 := X1 + TitleSize[1] * 0.5 + 2;
      end
      else
      begin
        X1 := FPlotRect[0, 0] - Theme.TickLength - 3;
        if ShowLabels then
          X1 := X1 - MeasureLabels(Canvas, Theme) - 4;
        X1 := X1 - TitleSize[1] * 0.5 - 2;
      end;
      Canvas.TextRotated(ChartVec(X1, Y2), Title, Theme.AxisTitleFontSize,
        Theme.AxisTitleColor, -90);
    end;
  end;

  Canvas.PopClip;
end;

end.

