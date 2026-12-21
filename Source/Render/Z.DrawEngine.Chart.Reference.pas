{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Reference                                            * }
{ * Reference lines and data-space annotations drawn on top of a chart.      * }
{ *                                                                           * }
{ * A reference line is bound to one axis value (threshold, average, target),  * }
{ * spans the whole plot and optionally carries a label; an annotation is a   * }
{ * text callout anchored to a data point. Both are independent of the        * }
{ * series list, so they survive dataset changes and theme switches.           * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Reference;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Axis;

type
  TChartStrokeStyle = (cssSolid, cssDash, cssDot);

  { Where the label plate of a reference line goes. The default reproduces the
    original behaviour - a horizontal line labels itself just above its left
    end, a vertical line labels itself just right of its top end - which is the
    spot least likely to be covered when the plot is sparse. A dense plot has
    no free corner at all: a candle sits exactly on a support line, a filled
    bar covers everything below the average. Callers that know their data can
    name the corner instead of accepting the guess. }
  TChartRefLabelPos = (crlpAuto, crlpLeftAbove, crlpRightAbove,
    crlpLeftBelow, crlpRightBelow);

  { A horizontal reference line means "y = Value" and therefore reads its
    pixel from the Y axis; a vertical line means "x = Value" and reads the X
    axis. The direction enum is shared with the axis code to avoid a second
    near-identical enum. }
  TChartReferenceLine = class(TCore_Object_Intermediate)
  private
    FColor: TDEColor;
    FColorExplicit: Boolean;
    procedure SetColor(const Value: TDEColor);
  public
    Value: Double;
    Direction: TChartAxisDirection;
    Width: Double;
    Style: TChartStrokeStyle;
    LabelText: SystemString;
    LabelPos: TChartRefLabelPos;
    ShowValue: Boolean;
    Visible: Boolean;

    constructor Create; virtual;

    property Color: TDEColor read FColor write SetColor;
    property ColorExplicit: Boolean read FColorExplicit;

    { Label text with %v replaced by the formatted axis value. }
    function ResolvedLabel(const Axis: TChartAxis): SystemString;
    procedure Draw(const Canvas: TChartCanvas; const PlotRect, Frame: TRectV2;
      const XAxis, YAxis: TChartAxis; const Theme: TChartTheme);
  end;

  TChartAnnotation = class(TCore_Object_Intermediate)
  public
    X: Double;
    Y: Double;
    Text: SystemString;
    Color: TDEColor;
    FontSize: Double;
    ShowMarker: Boolean;
    Marker: TChartMarkerStyle;
    MarkerSize: Double;
    OffsetX: Double;
    OffsetY: Double;
    Visible: Boolean;

    constructor Create; virtual;
    procedure Draw(const Canvas: TChartCanvas; const PlotRect, Frame: TRectV2;
      const XAxis, YAxis: TChartAxis; const Theme: TChartTheme);
  end;

function ChartStrokeLengths(const Style: TChartStrokeStyle;
  out DashLength, GapLength: Double): Boolean;

implementation

constructor TChartReferenceLine.Create;
begin
  inherited Create;
  Value := 0;
  Direction := cadHorizontal;
  Width := 1.2;
  Style := cssDash;
  LabelText := '';
  LabelPos := crlpAuto;
  ShowValue := False;
  Visible := True;
  FColor := ChartColor(0.45, 0.50, 0.58, 1.0);
  FColorExplicit := False;
end;

procedure TChartReferenceLine.SetColor(const Value: TDEColor);
begin
  FColor := Value;
  FColorExplicit := True;
end;

function TChartReferenceLine.ResolvedLabel(const Axis: TChartAxis): SystemString;
var
  V: SystemString;
begin
  if Trim(LabelText) = '' then
  begin
    if ShowValue then
      Result := Axis.FormatValue(Value, Axis.ComputedStep)
    else
      Result := '';
    Exit;
  end;
  if Pos('%v', LabelText) > 0 then
  begin
    V := Axis.FormatValue(Value, Axis.ComputedStep);
    Result := StringReplace(LabelText, '%v', V, [rfReplaceAll]);
  end
  else
    Result := LabelText;
end;

function ChartStrokeLengths(const Style: TChartStrokeStyle;
  out DashLength, GapLength: Double): Boolean;
begin
  case Style of
    cssDash:
      begin
        DashLength := 9;
        GapLength := 6;
        Result := True;
      end;
    cssDot:
      begin
        DashLength := 2;
        GapLength := 3;
        Result := True;
      end;
  else
    begin
      DashLength := 0;
      GapLength := 0;
      Result := False;
    end;
  end;
end;

procedure TChartReferenceLine.Draw(const Canvas: TChartCanvas; const PlotRect, Frame: TRectV2;
  const XAxis, YAxis: TChartAxis; const Theme: TChartTheme);
var
  Axis: TChartAxis;
  Pix: Double;
  P, Q: TVec2;
  DrawColor, PlateColor: TDEColor;
  DashLen, GapLen: Double;
  LabelStr: SystemString;
  LabelSize: TVec2;
  LRect: TRectV2;
  Inside: Boolean;
  LX, LY: Double;
begin
  if not Visible then
    Exit;

  if Direction = cadHorizontal then
    Axis := YAxis
  else
    Axis := XAxis;
  Pix := Axis.ValueToPixel(Value);
  if Direction = cadHorizontal then
    Inside := (Pix >= PlotRect[0, 1]) and (Pix <= PlotRect[1, 1])
  else
    Inside := (Pix >= PlotRect[0, 0]) and (Pix <= PlotRect[1, 0]);
  if not Inside then
    Exit;

  if FColorExplicit then
    DrawColor := FColor
  else
    DrawColor := Theme.AxisColor;

  if Direction = cadHorizontal then
  begin
    P := ChartVec(PlotRect[0, 0], Pix);
    Q := ChartVec(PlotRect[1, 0], Pix);
  end
  else
  begin
    P := ChartVec(Pix, PlotRect[0, 1]);
    Q := ChartVec(Pix, PlotRect[1, 1]);
  end;

  if ChartStrokeLengths(Style, DashLen, GapLen) then
    Canvas.DashedLine(P, Q, DrawColor, Width, DashLen, GapLen)
  else
    Canvas.Line(P, Q, DrawColor, Width);

  LabelStr := ResolvedLabel(Axis);
  if LabelStr = '' then
    Exit;

  LabelSize := Canvas.TextSize(LabelStr, Theme.TickFontSize);
  if Direction = cadHorizontal then
  begin
    { The plate never straddles the line: above means the text bottom sits on
      the line, below means the text top does. Only the automatic position
      flips when the line runs too close to the top edge. }
    if LabelPos = crlpRightAbove then
      LX := PlotRect[1, 0] - LabelSize[0] - 4
    else if LabelPos = crlpRightBelow then
      LX := PlotRect[1, 0] - LabelSize[0] - 4
    else
      LX := PlotRect[0, 0] + 4;

    if (LabelPos = crlpLeftBelow) or (LabelPos = crlpRightBelow) then
      LY := Pix + 3
    else
    begin
      LY := Pix - LabelSize[1] - 3;
      if (LabelPos = crlpAuto) and (LY < PlotRect[0, 1] + 2) then
        LY := Pix + 3;
    end;
  end
  else
  begin
    { A vertical line labelled at the top has to clear the plot border, which
      is where the axis captions of a 3D or categorical chart already live;
      crlpLeftAbove/crlpRightAbove keep the original top placement. }
    if (LabelPos = crlpLeftAbove) or (LabelPos = crlpLeftBelow) then
      LX := Pix - LabelSize[0] - 4
    else
      LX := Pix + 4;

    if LabelPos = crlpRightBelow then
      LY := PlotRect[1, 1] - LabelSize[1] - 3
    else
      LY := PlotRect[0, 1] + 3;
  end;
  if LX + LabelSize[0] > PlotRect[1, 0] - 2 then
    LX := PlotRect[1, 0] - LabelSize[0] - 2;
  if LX < PlotRect[0, 0] + 2 then
    LX := PlotRect[0, 0] + 2;
  if LY + LabelSize[1] > PlotRect[1, 1] - 2 then
    LY := PlotRect[1, 1] - LabelSize[1] - 2;
  if LY < PlotRect[0, 1] + 2 then
    LY := PlotRect[0, 1] + 2;

  LRect := ChartRect(LX, LY, LX + LabelSize[0], LY + LabelSize[1]);
  { Opaque, not 86%: a reference caption usually lands on top of the data - an
    average line at 72 on a volume chart crosses bars that are 80 tall - and the
    14% of a bright green bar that showed through the plate was enough to turn
    "AVG 72" into a smudged caption with no contrast of its own. A small chip in
    the plot background, the same treatment the axis captions get, is a break in
    the line the eye reads as a label rather than as a gap. }
  PlateColor := Theme.PlotBackground;
  Canvas.FillRectangle(ChartRect(LRect[0, 0] - 2, LRect[0, 1] - 1,
    LRect[1, 0] + 2, LRect[1, 1] + 1), PlateColor);
  Canvas.Text(LRect, LabelStr, Theme.TickFontSize, DrawColor, False);
end;

constructor TChartAnnotation.Create;
begin
  inherited Create;
  X := 0;
  Y := 0;
  Text := '';
  Color := ChartColor(0.95, 0.95, 0.95, 1.0);
  FontSize := 10;
  ShowMarker := True;
  Marker := cmsCircle;
  MarkerSize := 4;
  OffsetX := 7;
  OffsetY := -7;
  Visible := True;
end;

procedure TChartAnnotation.Draw(const Canvas: TChartCanvas; const PlotRect, Frame: TRectV2;
  const XAxis, YAxis: TChartAxis; const Theme: TChartTheme);
var
  P: TVec2;
  TextPos: TVec2;
  Size: TVec2;
  TextRect: TRectV2;
  Col, PlateColor: TDEColor;
begin
  if (not Visible) or (Trim(Text) = '') then
    Exit;

  P := ChartVec(XAxis.ValueToPixel(X), YAxis.ValueToPixel(Y));
  if (P[0] < PlotRect[0, 0] - 2) or (P[0] > PlotRect[1, 0] + 2) or
    (P[1] < PlotRect[0, 1] - 2) or (P[1] > PlotRect[1, 1] + 2) then
    Exit;

  if Color[3] <= 0.01 then
    Col := Theme.TextColor
  else
    Col := Color;

  if ShowMarker then
    Canvas.Marker(P, Marker, MarkerSize, Col, Col, 0);

  Size := Canvas.TextSize(Text, FontSize);
  TextPos := ChartVec(P[0] + OffsetX, P[1] + OffsetY);
  if TextPos[0] + Size[0] > PlotRect[1, 0] - 2 then
    TextPos[0] := P[0] - OffsetX - Size[0];
  if TextPos[0] < PlotRect[0, 0] + 2 then
    TextPos[0] := PlotRect[0, 0] + 2;
  if TextPos[1] - Size[1] < PlotRect[0, 1] + 2 then
    TextPos[1] := P[1] + 2 + Size[1];
  if TextPos[1] > PlotRect[1, 1] - 2 then
    TextPos[1] := PlotRect[1, 1] - 2;

  TextRect := ChartRect(TextPos[0], TextPos[1] - Size[1],
    TextPos[0] + Size[0], TextPos[1]);
  PlateColor := ChartColorAlpha(Theme.PlotBackground, 0.82);
  Canvas.FillRectangle(ChartRect(TextRect[0, 0] - 2, TextRect[0, 1] - 1,
    TextRect[1, 0] + 2, TextRect[1, 1] + 1), PlateColor);
  Canvas.Text(TextRect, Text, FontSize, Col, False);
end;

end.
