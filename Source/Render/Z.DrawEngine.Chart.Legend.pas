{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Legend                                               * }
{ * Legend item extraction, measurement and painting.                         * }
{ *                                                                           * }
{ * A series may expose more than one legend entry (pie slices do); the legend * }
{ * therefore works on a flat item list, not on the series list.               * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Legend;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas,
  Z.DrawEngine.Chart.Data, Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartLegendItem = record
    Text: SystemString;
    Color: TDEColor;
    SeriesIndex: Integer;
  end;
  TChartLegendItems = array of TChartLegendItem;

  TChartLegend = class(TCore_Object_Intermediate)
  private
    FItems: TChartLegendItems;
    FMeasureVersion: Integer;
  public
    Visible: Boolean;
    Position: TChartLegendPosition;
    ShowFrame: Boolean;
    Padding: Double;
    SwatchWidth: Double;
    SwatchHeight: Double;
    ItemGap: Double;
    TextGap: Double;
    MaxItems: Integer;

    constructor Create; virtual;

    { Rebuilds the flat item list from the visible, non-hidden series. }
    procedure BuildItems(const Series: TChartSeriesArray);
    function ItemCount: Integer;
    function Item(const Index: Integer): TChartLegendItem;

    { Measurements include padding and frame. }
    function MeasureVertical(const Canvas: TChartCanvas; const Theme: TChartTheme): TVec2;
    function MeasureHorizontal(const Canvas: TChartCanvas; const Theme: TChartTheme): TVec2;

    procedure DrawVertical(const Canvas: TChartCanvas; const Theme: TChartTheme;
      const R: TRectV2);
    procedure DrawHorizontal(const Canvas: TChartCanvas; const Theme: TChartTheme;
      const R: TRectV2);
  end;

implementation

constructor TChartLegend.Create;
begin
  inherited Create;
  Visible := True;
  Position := clpInsideTopRight;
  ShowFrame := True;
  Padding := 8.0;
  SwatchWidth := 10.0;
  SwatchHeight := 9.0;
  ItemGap := 4.0;
  TextGap := 6.0;
  MaxItems := 24;
  FMeasureVersion := 0;
  SetLength(FItems, 0);
end;

procedure TChartLegend.BuildItems(const Series: TChartSeriesArray);
var
  i, j, N: Integer;
begin
  SetLength(FItems, 0);
  Inc(FMeasureVersion);
  for i := 0 to High(Series) do
  begin
    if (Series[i] = nil) or (not Series[i].Visible) or Series[i].LegendHidden then
      Continue;
    if not Series[i].Valid then
      Continue;
    for j := 0 to Series[i].LegendItemCount - 1 do
    begin
      if (MaxItems > 0) and (Length(FItems) >= MaxItems) then
        Exit;
      N := Length(FItems);
      SetLength(FItems, N + 1);
      FItems[N].Text := Series[i].LegendText(j);
      FItems[N].Color := Series[i].LegendColor(j);
      FItems[N].SeriesIndex := i;
    end;
  end;
end;

function TChartLegend.ItemCount: Integer;
begin
  Result := Length(FItems);
end;

function TChartLegend.Item(const Index: Integer): TChartLegendItem;
begin
  Result := FItems[Index];
end;

function TChartLegend.MeasureVertical(const Canvas: TChartCanvas; const Theme: TChartTheme): TVec2;
var
  i: Integer;
  S: TVec2;
  MaxW, RowH: Double;
begin
  Result[0] := 0;
  Result[1] := 0;
  MaxW := 0;
  RowH := Theme.LegendFontSize + 4;
  for i := 0 to High(FItems) do
  begin
    S := Canvas.TextSize(FItems[i].Text, Theme.LegendFontSize);
    MaxW := Math.Max(MaxW, S[0]);
    RowH := Math.Max(RowH, S[1] + ItemGap);
  end;
  Result[0] := Padding * 2 + SwatchWidth + TextGap + MaxW;
  Result[1] := Padding * 2 + RowH * Math.Max(1, Length(FItems));
end;

function TChartLegend.MeasureHorizontal(const Canvas: TChartCanvas; const Theme: TChartTheme): TVec2;
var
  i: Integer;
  S: TVec2;
  TotalW, RowH: Double;
begin
  TotalW := Padding * 2;
  RowH := Theme.LegendFontSize + 4;
  for i := 0 to High(FItems) do
  begin
    S := Canvas.TextSize(FItems[i].Text, Theme.LegendFontSize);
    if i > 0 then
      TotalW := TotalW + 14;
    TotalW := TotalW + SwatchWidth + TextGap + S[0];
    RowH := Math.Max(RowH, S[1]);
  end;
  Result[0] := TotalW;
  Result[1] := Padding * 2 + RowH;
end;

procedure TChartLegend.DrawVertical(const Canvas: TChartCanvas; const Theme: TChartTheme;
  const R: TRectV2);
var
  i, Total, DrawCount, Overflow, Slots: Integer;
  RowH, X, Y, TextX, AvailH, MinRow: Double;
  Swatch: TRectV2;
  S: TVec2;
begin
  Total := Length(FItems);
  if Total = 0 then
    Exit;
  AvailH := ChartRectHeight(R) - Padding * 2;
  { A row shorter than the font would print captions on top of each other. When
    the measured legend does not fit the space the chart gave it - which happens
    as soon as a card is small, or a pie has ten slices - the list is truncated
    at a legible row height and the remainder is summarised in the last row. The
    alternative, squeezing every row, produced overlapping text that looked like
    a rendering fault; drawing nothing at all leaves the reader guessing. }
  MinRow := Theme.LegendFontSize + 3;
  Overflow := 0;
  DrawCount := Total;
  if (AvailH < MinRow) then
    Exit;
  if AvailH < Total * MinRow then
  begin
    Slots := Trunc(AvailH / MinRow);
    DrawCount := Slots - 1;
    if DrawCount < 0 then
      DrawCount := 0;
    Overflow := Total - DrawCount;
  end;
  Slots := DrawCount;
  if Overflow > 0 then
    Inc(Slots);
  if Slots <= 0 then
    Exit;

  if ShowFrame then
  begin
    Canvas.FillRectangle(R, Theme.LegendBackground);
    Canvas.Rectangle(R, Theme.LegendFrame, Math.Max(1, Theme.LegendFrameWidth));
  end;

  RowH := AvailH / Slots;
  X := R[0, 0] + Padding;
  TextX := X + SwatchWidth + TextGap;
  for i := 0 to DrawCount - 1 do
  begin
    Y := R[0, 1] + Padding + i * RowH;
    S := Canvas.TextSize(FItems[i].Text, Theme.LegendFontSize);
    Swatch := ChartRect(X, Y + (RowH - SwatchHeight) * 0.5, X + SwatchWidth,
      Y + (RowH - SwatchHeight) * 0.5 + SwatchHeight);
    Canvas.FillRectangle(Swatch, FItems[i].Color);
    Canvas.Text(ChartVec(TextX, Y + (RowH - S[1]) * 0.5), FItems[i].Text,
      Theme.LegendFontSize, Theme.TextColor, ctaLeft, ctbTop);
  end;
  if Overflow > 0 then
  begin
    Y := R[0, 1] + Padding + DrawCount * RowH;
    Canvas.Text(ChartVec(X, Y + (RowH - Theme.LegendFontSize) * 0.5),
      Format('+%d more', [Overflow]), Theme.LegendFontSize, Theme.TextColor,
      ctaLeft, ctbTop);
  end;
end;

procedure TChartLegend.DrawHorizontal(const Canvas: TChartCanvas; const Theme: TChartTheme;
  const R: TRectV2);
var
  i, Total: Integer;
  X, Y, Right: Double;
  S: TVec2;
  Swatch: TRectV2;
begin
  Total := Length(FItems);
  if Total = 0 then
    Exit;
  if ShowFrame then
  begin
    Canvas.FillRectangle(R, Theme.LegendBackground);
    Canvas.Rectangle(R, Theme.LegendFrame, Math.Max(1, Theme.LegendFrameWidth));
  end;

  X := R[0, 0] + Padding;
  Y := (R[0, 1] + R[1, 1]) * 0.5;
  Right := R[1, 0] - Padding;
  for i := 0 to Total - 1 do
  begin
    S := Canvas.TextSize(FItems[i].Text, Theme.LegendFontSize);
    { A horizontal legend has no second line to wrap onto, so an item that does
      not fit the width is not drawn at all - and the reader is told how many
      were dropped instead of silently losing a series. The clip test in the
      canvas only rejects fully invisible text, so this check has to be here.
      One pixel of slack: the measured width sums the same terms in a different
      order than this loop, and the rounding difference alone would otherwise
      turn a legend that fits exactly into "+1 more". }
    if X + SwatchWidth + TextGap + S[0] > Right + 1.0 then
    begin
      Canvas.Text(ChartVec(X, Y - Theme.LegendFontSize * 0.5),
        Format('+%d more', [Total - i]), Theme.LegendFontSize, Theme.TextColor,
        ctaLeft, ctbTop);
      Exit;
    end;
    Swatch := ChartRect(X, Y - SwatchHeight * 0.5, X + SwatchWidth,
      Y + SwatchHeight * 0.5);
    Canvas.FillRectangle(Swatch, FItems[i].Color);
    Canvas.Text(ChartVec(X + SwatchWidth + TextGap, Y - S[1] * 0.5),
      FItems[i].Text, Theme.LegendFontSize, Theme.TextColor, ctaLeft, ctbTop);
    X := X + SwatchWidth + TextGap + S[0] + 14;
  end;
end;

end.
