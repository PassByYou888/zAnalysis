{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Disc3D                                               * }
{ * Radial solid chart types: pie3d, donut3d, funnel3d and gauge3d.           * }
{ *                                                                           * }
{ * The disc is drawn as a squashed ellipse (tilt) with a wall extruded        * }
{ * downward, which is the classic presentation-book look: readable at 200 px  * }
{ * without a camera, and identical in the raster and hardware backends.       * }
{ *                                                                           * }
{ * All four types ignore the value axes (UsesAxes = False) and paint inside   * }
{ * the plot rectangle; the x column supplies the labels and the y column the  * }
{ * values. gauge3d reads one gauge per row.                                   * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Disc3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Depth3D;

type
  TChartDisc3DSlice = record
    Row: Integer;
    Value: Double;
    LabelText: SystemString;
    Color: TDEColor;
    StartAngle: Double;
    EndAngle: Double;
  end;

  { 'pie3d' and 'donut3d' share one implementation: a donut is a pie whose
    inner radius ratio and sweep are configurable. }
  TChartPie3DSeries = class(TChartSeries)
  private
    FDonut: Double;
    FStartAngle: Double;
    FSweep: Double;
    FDepth: Double;
    FTilt: Double;
    FShowLabels: Boolean;
    FShowPercent: Boolean;
    FCenterText: SystemString;
    FSubtitle: SystemString;
    FLabelSize: Double;
    FFillAlpha: Double;
    FSlices: array of TChartDisc3DSlice;
    FTotal: Double;
    FPalette: array of TDEColor;
    procedure BuildSlices;
  protected
    function BaseRadius(const R: TRectV2): Double;
    function SliceInnerRatio: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure PrepareTheme(const Theme: TChartTheme); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    function LegendItemCount: Integer; override;
    function LegendText(const Index: Integer): SystemString; override;
    function LegendColor(const Index: Integer): TDEColor; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartDonut3DSeries = class(TChartPie3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
  end;

  { 'funnel3d': one trapezoid per row, narrowing towards the last stage and
    extruded to the right so both the front and the side read as a solid. }
  TChartFunnel3DSeries = class(TChartSeries)
  private
    FGap: Double;
    FTilt: Double;
    FShowLabels: Boolean;
    FShowValues: Boolean;
    FCenterText: SystemString;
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

  { 'gauge3d': one semicircular gauge per row, packed horizontally. Values are
    read against 100 unless a larger value shows up in the same chart. }
  TChartGauge3DSeries = class(TChartSeries)
  private
    FDepth: Double;
    FInner: Double;
    FStartAngle: Double;
    FSweep: Double;
    FCenterText: SystemString;
    FSubtitle: SystemString;
    FShowLabels: Boolean;
    FLabelSize: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ Pie / donut                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartPie3DSeries.Create;
begin
  inherited Create;
  FDonut := 0;
  FStartAngle := 0;
  FSweep := 360;
  FDepth := 16;
  FTilt := 0.55;
  FShowLabels := True;
  FShowPercent := True;
  FCenterText := '';
  FSubtitle := '';
  FLabelSize := 0;
  FFillAlpha := 1.0;
  Marker := cmsNone;
end;

function TChartPie3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'pie3d';
end;

function TChartPie3DSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

function TChartPie3DSeries.BaseRadius(const R: TRectV2): Double;
begin
  Result := Math.Min(ChartRectWidth(R) * 0.46, ChartRectHeight(R) * 0.62 / 1.35);
end;

function TChartPie3DSeries.SliceInnerRatio: Double;
begin
  Result := FDonut;
end;

procedure TChartPie3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'donut') or SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FDonut);
    FDonut := EnsureRange(V, 0.0, 0.85);
  end
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'sweep') then
  begin
    V := ChartStrToFloatDef(Value, FSweep);
    FSweep := EnsureRange(V, 10.0, 360.0);
  end
  else if SameText(ParamName, 'depth') then
  begin
    V := ChartStrToFloatDef(Value, FDepth);
    if V >= 0 then
      FDepth := V;
  end
  else if SameText(ParamName, 'tilt') then
  begin
    V := ChartStrToFloatDef(Value, FTilt);
    FTilt := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showpercent') then
    FShowPercent := ChartStrToBoolDef(Value, FShowPercent)
  else if SameText(ParamName, 'centertext') then
    FCenterText := Value
  else if SameText(ParamName, 'subtitle') then
    FSubtitle := Value
  else if SameText(ParamName, 'labelsize') or SameText(ParamName, 'fontsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartPie3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'donut') or SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FDonut, 3)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'sweep') then
    Result := ChartFormatNumber(FSweep, 2)
  else if SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FDepth, 2)
  else if SameText(ParamName, 'tilt') then
    Result := ChartFormatNumber(FTilt, 3)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showpercent') then
    Result := ChartBoolText(FShowPercent)
  else if SameText(ParamName, 'centertext') then
    Result := FCenterText
  else if SameText(ParamName, 'subtitle') then
    Result := FSubtitle
  else if SameText(ParamName, 'labelsize') or SameText(ParamName, 'fontsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartPie3DSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Theme.PaletteCount);
  for i := 0 to Theme.PaletteCount - 1 do
    FPalette[i] := Theme.Colors[i];
  BuildSlices;
end;

procedure TChartPie3DSeries.BuildSlices;
var
  i, N: Integer;
  V, Angle, Span: Double;
begin
  SetLength(FSlices, 0);
  FTotal := 0;
  if YColumnRef = nil then
    Exit;

  for i := 0 to YColumnRef.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    V := YValue(i);
    if V <= 0 then
      Continue;
    N := Length(FSlices);
    SetLength(FSlices, N + 1);
    FSlices[N].Row := i;
    FSlices[N].Value := V;
    FSlices[N].StartAngle := 0;
    FSlices[N].EndAngle := 0;
    if (XColumnRef <> nil) and (ChartColumnText(XColumnRef, i) <> '') then
      FSlices[N].LabelText := ChartColumnText(XColumnRef, i)
    else
      FSlices[N].LabelText := Format('Item %d', [i + 1]);
    FTotal := FTotal + V;
  end;

  if FTotal <= ChartEpsilon then
    Exit;

  Angle := FStartAngle;
  for i := 0 to High(FSlices) do
  begin
    Span := FSlices[i].Value / FTotal * FSweep;
    FSlices[i].StartAngle := Angle;
    FSlices[i].EndAngle := Angle + Span;
    Angle := Angle + Span;
    if Length(FPalette) > 0 then
      FSlices[i].Color := FPalette[i mod Length(FPalette)]
    else
      FSlices[i].Color := Color;
  end;
end;

function TChartPie3DSeries.LegendItemCount: Integer;
begin
  Result := Length(FSlices);
end;

function TChartPie3DSeries.LegendText(const Index: Integer): SystemString;
var
  Pct: Double;
begin
  if (Index < 0) or (Index >= Length(FSlices)) then
    Exit('');
  if FTotal > 0 then
    Pct := FSlices[Index].Value / FTotal * 100
  else
    Pct := 0;
  Result := Format('%s (%.1f%%)', [FSlices[Index].LabelText, Pct]);
end;

function TChartPie3DSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if (Index >= 0) and (Index < Length(FSlices)) then
    Result := FSlices[Index].Color
  else
    Result := Color;
end;

procedure TChartPie3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, j, Segments: Integer;
  Centre: TVec2;
  R, Inner, Dy, Size: Double;
  A0, A1, Span, A: Double;
  Top: TArrayVec2;
  Wall, InnerWall: TArrayVec2;
  LabelP: TVec2;
  Txt: SystemString;
  TextColor: TDEColor;
  TopFill, WallFill, SideFill: TDEColor;

  function PointAt(const AngleDeg, Radius, YOffset: Double): TVec2;
  var
    Rad: Double;
  begin
    Rad := DegToRad(AngleDeg);
    Result[0] := Centre[0] + Radius * Sin(Rad);
    Result[1] := Centre[1] - Radius * FTilt * Cos(Rad) + YOffset;
  end;

begin
  if Length(FSlices) = 0 then
    Exit;
  if FTotal <= ChartEpsilon then
    Exit;

  Centre := ChartRectCentrePoint(Ctx.PlotRect);
  Centre[1] := Centre[1] - FDepth * 0.35;
  R := BaseRadius(Ctx.PlotRect);
  Inner := R * SliceInnerRatio;
  Dy := FDepth;
  if FLabelSize > 0 then
    Size := FLabelSize
  else
    Size := Ctx.Theme.FontSize;

  { Walls first: every wall belongs behind every top face. }
  for i := 0 to High(FSlices) do
  begin
    A0 := FSlices[i].StartAngle;
    A1 := FSlices[i].EndAngle;
    Span := A1 - A0;
    if Span <= 0 then
      Continue;
    Segments := Math.Max(2, Round(Span / FSweep * 64));

    WallFill := ChartColorDarken(FSlices[i].Color, 0.34);
    WallFill := ChartColor(WallFill[0], WallFill[1], WallFill[2], WallFill[3] * FFillAlpha);
    SetLength(Wall, Segments * 2 + 2);
    for j := 0 to Segments do
    begin
      A := A0 + Span * j / Segments;
      Wall[j] := PointAt(A, R, 0);
    end;
    for j := 0 to Segments do
    begin
      A := A1 - Span * j / Segments;
      Wall[Segments + 1 + j] := PointAt(A, R, Dy);
    end;
    Chart3DFill(Ctx.Scene, Wall, WallFill);

    if Inner > 0 then
    begin
      { The inner wall faces the hole; drawing it darker keeps the hole
        readable against the slice colour behind it. }
      SideFill := ChartColorDarken(FSlices[i].Color, 0.5);
      SideFill := ChartColor(SideFill[0], SideFill[1], SideFill[2], SideFill[3] * FFillAlpha);
      SetLength(InnerWall, Segments * 2 + 2);
      for j := 0 to Segments do
      begin
        A := A0 + Span * j / Segments;
        InnerWall[j] := PointAt(A, Inner, 0);
      end;
      for j := 0 to Segments do
      begin
        A := A1 - Span * j / Segments;
        InnerWall[Segments + 1 + j] := PointAt(A, Inner, Dy);
      end;
      Chart3DFill(Ctx.Scene, InnerWall, SideFill);
    end;
  end;
  SetLength(Wall, 0);
  SetLength(InnerWall, 0);

  { Top faces. }
  for i := 0 to High(FSlices) do
  begin
    A0 := FSlices[i].StartAngle;
    A1 := FSlices[i].EndAngle;
    Span := A1 - A0;
    if Span <= 0 then
      Continue;
    Segments := Math.Max(2, Round(Span / FSweep * 64));

    TopFill := ChartColor(FSlices[i].Color[0], FSlices[i].Color[1],
      FSlices[i].Color[2], FSlices[i].Color[3] * FFillAlpha);

    if Inner > 0 then
    begin
      SetLength(Top, (Segments + 1) * 2);
      for j := 0 to Segments do
      begin
        A := A0 + Span * j / Segments;
        Top[j] := PointAt(A, R, 0);
      end;
      for j := 0 to Segments do
      begin
        A := A1 - Span * j / Segments;
        Top[Segments + 1 + j] := PointAt(A, Inner, 0);
      end;
      SetLength(Top, Segments + 1 + Segments + 1);
    end
    else
    begin
      SetLength(Top, Segments + 2);
      Top[0] := PointAt(0, 0, 0);
      for j := 0 to Segments do
      begin
        A := A0 + Span * j / Segments;
        Top[j + 1] := PointAt(A, R, 0);
      end;
    end;
    Chart3DFill(Ctx.Scene, Top, TopFill);
    Chart3DStroke(Ctx.Scene, Top, ChartColorDarken(FSlices[i].Color, 0.30), 0.8, True);
  end;

  { Labels on the band centre, with a single collision retry. }
  if FShowLabels then
  begin
    TextColor := Ctx.Theme.TextColor;
    for i := 0 to High(FSlices) do
    begin
      A0 := FSlices[i].StartAngle;
      A1 := FSlices[i].EndAngle;
      if (A1 - A0) < 14 then
        Continue;
      A := (A0 + A1) * 0.5;
      Txt := FSlices[i].LabelText;
      if FShowPercent and (FTotal > 0) then
        Txt := Txt + ' ' + Format('%.1f%%', [FSlices[i].Value / FTotal * 100]);
      if Inner > 0 then
        LabelP := PointAt(A, (R + Inner) * 0.5, 0)
      else
        LabelP := PointAt(A, R * 0.62, 0);
      Chart3DText(Ctx.Scene, LabelP, Txt, Size,
        ChartContrastColor(FSlices[i].Color, TextColor), ctaCenter, ctbMiddle);
    end;
  end;

  if (Inner > 0) and (FCenterText <> '') then
  begin
    Chart3DText(Ctx.Scene, PointAt(0, 0, 0), FCenterText, Size * 1.5,
      Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
    if FSubtitle <> '' then
      Chart3DText(Ctx.Scene, PointAt(0, 0, Size * 1.7), FSubtitle, Size * 0.92,
        Ctx.Theme.SubtitleColor, ctaCenter, ctbMiddle);
  end;
end;

constructor TChartDonut3DSeries.Create;
begin
  inherited Create;
  FDonut := 0.46;
  FShowPercent := False;
end;

function TChartDonut3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'donut3d';
end;

procedure TChartDonut3DSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
end;

function TChartDonut3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  Result := inherited GetParam(ParamName, Default);
end;

{ ---------------------------------------------------------------------------- }
{ Funnel                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartFunnel3DSeries.Create;
begin
  inherited Create;
  FGap := 4;
  FTilt := 0.26;
  FShowLabels := True;
  FShowValues := True;
  FLabelSize := 0;
  FFillAlpha := 1.0;
  Marker := cmsNone;
end;

function TChartFunnel3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'funnel3d';
end;

function TChartFunnel3DSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartFunnel3DSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Theme.PaletteCount);
  for i := 0 to Theme.PaletteCount - 1 do
    FPalette[i] := Theme.Colors[i];
end;

procedure TChartFunnel3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 40.0);
  end
  else if SameText(ParamName, 'tilt') then
  begin
    V := ChartStrToFloatDef(Value, FTilt);
    FTilt := EnsureRange(V, 0.0, 0.6);
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'centertext') then
    FCenterText := Value
  else if SameText(ParamName, 'labelsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartFunnel3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 2)
  else if SameText(ParamName, 'tilt') then
    Result := ChartFormatNumber(FTilt, 3)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'centertext') then
    Result := FCenterText
  else if SameText(ParamName, 'labelsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartFunnel3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, N, Count: Integer;
  Values: array of Double;
  Labels_: TChartStringArray;
  MaxV, Total: Double;
  StageH, Gap, W0, W1, CenterX, Y0, Y1, Size, MaxW, MaxH, DX, DY: Double;
  Pts, Side: TArrayVec2;
  MidText: SystemString;
  Fill, SideFill: TDEColor;
begin
  if YColumnRef = nil then
    Exit;
  Count := YColumnRef.RowCount;
  SetLength(Values, 0);
  SetLength(Labels_, 0);
  MaxV := 0;
  Total := 0;
  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    if YValue(i) <= 0 then
      Continue;
    N := Length(Values);
    SetLength(Values, N + 1);
    Values[N] := YValue(i);
    SetLength(Labels_, N + 1);
    Labels_[N] := ChartColumnText(XColumnRef, i);
    if Values[N] > MaxV then
      MaxV := Values[N];
    Total := Total + Values[N];
  end;
  if Length(Values) = 0 then
    Exit;
  if MaxV <= ChartEpsilon then
    Exit;

  N := Length(Values);
  Size := 0;
  if FLabelSize > 0 then
    Size := FLabelSize
  else
    Size := Ctx.Theme.FontSize;
  Gap := FGap;
  { 0.86 left the widest stage touching the frame once the side wall was added;
    0.78 keeps a visible gutter on both sides. }
  MaxW := ChartRectWidth(Ctx.PlotRect) * 0.78;
  { A shallow depth reads as a solid funnel; a deep one turns every stage into
    a triangular sail. The extrusion vector is resolved before the layout
    because both the horizontal and the vertical extent depend on it. }
  DX := MaxW * (1.0 - FTilt) * 0.085;
  { Only a hint of vertical offset: a deep lift turns the wall of the widest
    stage into a sail that runs out of the plot, and the funnel still reads as
    extruded from the shading alone. }
  DY := -DX * 0.12;
  { Centre the extruded body, not the front face: with the front face centred
    the side wall hangs off the right edge and the whole funnel reads shifted. }
  CenterX := ChartRectCentrePoint(Ctx.PlotRect)[0] - DX * 0.5;
  { The back edge of the top stage rises by Abs(DY); reserving that band keeps
    the side wall inside the plot instead of clipping it into a spike. }
  MaxH := ChartRectHeight(Ctx.PlotRect) - Abs(DY) - ChartRectHeight(Ctx.PlotRect) * 0.07;
  Y0 := Ctx.PlotRect[0, 1] + Abs(DY) + MaxH * 0.02;
  StageH := (MaxH - Gap * (N - 1)) / N;
  if StageH < 8 then
  begin
    Gap := 0;
    StageH := MaxH / N;
  end;

  for i := 0 to N - 1 do
  begin
    W0 := MaxW * Values[i] / MaxV;
    if i < N - 1 then
      W1 := MaxW * Values[i + 1] / MaxV
    else
      W1 := W0 * 0.92;
    Y1 := Y0 + StageH;

    Fill := FPalette[i mod Length(FPalette)];
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], Fill[3] * FFillAlpha);
    SideFill := ChartColorDarken(Fill, 0.30);

    { Side face first, then the front trapezoid. }
    SetLength(Side, 4);
    Side[0] := ChartVec(CenterX + W0 * 0.5, Y0);
    Side[1] := ChartVec(CenterX + W1 * 0.5, Y1);
    Side[2] := ChartVec(CenterX + W1 * 0.5 + DX, Y1 + DY);
    Side[3] := ChartVec(CenterX + W0 * 0.5 + DX, Y0 + DY);
    Chart3DFill(Ctx.Scene, Side, SideFill);

    SetLength(Pts, 4);
    Pts[0] := ChartVec(CenterX - W0 * 0.5, Y0);
    Pts[1] := ChartVec(CenterX + W0 * 0.5, Y0);
    Pts[2] := ChartVec(CenterX + W1 * 0.5, Y1);
    Pts[3] := ChartVec(CenterX - W1 * 0.5, Y1);
    Chart3DFill(Ctx.Scene, Pts, Fill);
    Chart3DStroke(Ctx.Scene, Pts, ChartColorDarken(Fill, 0.22), 0.8, True);

    MidText := '';
    if FShowLabels then
      MidText := Labels_[i];
    if FShowValues then
    begin
      if Total > 0 then
        MidText := Trim(MidText + ' ' + Format('%.0f (%.1f%%)',
          [Values[i], Values[i] / Total * 100]))
      else
        MidText := Trim(MidText + ' ' + Format('%.0f', [Values[i]]));
    end;
    if MidText <> '' then
      Chart3DText(Ctx.Scene, ChartVec(CenterX, (Y0 + Y1) * 0.5), MidText, Size,
        ChartContrastColor(Fill, Ctx.Theme.TextColor), ctaCenter, ctbMiddle);

    Y0 := Y1 + Gap;
  end;

  if FCenterText <> '' then
    Chart3DText(Ctx.Scene, ChartVec(CenterX, ChartRectCentrePoint(Ctx.PlotRect)[1]),
      FCenterText, Size * 1.35, Ctx.Theme.SubtitleColor, ctaCenter, ctbMiddle);
end;

{ ---------------------------------------------------------------------------- }
{ Gauge                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TChartGauge3DSeries.Create;
begin
  inherited Create;
  FDepth := 14;
  FInner := 0.58;
  FStartAngle := 200;
  FSweep := 140;
  FShowLabels := True;
  FLabelSize := 0;
  Marker := cmsNone;
end;

function TChartGauge3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'gauge3d';
end;

function TChartGauge3DSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartGauge3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'depth') then
  begin
    V := ChartStrToFloatDef(Value, FDepth);
    if V >= 0 then
      FDepth := V;
  end
  else if SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FInner);
    FInner := EnsureRange(V, 0.1, 0.9);
  end
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'sweep') then
  begin
    V := ChartStrToFloatDef(Value, FSweep);
    FSweep := EnsureRange(V, 20.0, 340.0);
  end
  else if SameText(ParamName, 'centertext') then
    FCenterText := Value
  else if SameText(ParamName, 'subtitle') then
    FSubtitle := Value
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'labelsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize);
end;

function TChartGauge3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FDepth, 2)
  else if SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FInner, 3)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'sweep') then
    Result := ChartFormatNumber(FSweep, 2)
  else if SameText(ParamName, 'centertext') then
    Result := FCenterText
  else if SameText(ParamName, 'subtitle') then
    Result := FSubtitle
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'labelsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartGauge3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, j, Count, GaugeCount, Segments: Integer;
  CellW, R, Inner, Dy, Size: Double;
  Cell: TRectV2;
  Centre: TVec2;
  RangeMax, Value, Frac: Double;
  A0, A1, Span: Double;
  Ring, Wall: TArrayVec2;
  Track, Fill, Side: TDEColor;
  LabelText: SystemString;

  function PointAt(const GCentre: TVec2; const AngleDeg, Radius, YOffset: Double): TVec2;
  var
    Rad: Double;
  begin
    Rad := DegToRad(AngleDeg);
    Result[0] := GCentre[0] + Radius * Sin(Rad);
    Result[1] := GCentre[1] - Radius * Cos(Rad) + YOffset;
  end;

  procedure BuildArc(var Pts: TArrayVec2; const GCentre: TVec2; const Radius: Double;
    const FromDeg, ToDeg: Double; const YOffset: Double; const InnerRadius: Double);
  var
    k, Steps: Integer;
    A: Double;
    Frontier: Integer;
  begin
    Steps := Math.Max(2, Round(Abs(ToDeg - FromDeg) / 4));
    if InnerRadius > 0 then
    begin
      SetLength(Pts, (Steps + 1) * 2);
      for k := 0 to Steps do
      begin
        A := FromDeg + (ToDeg - FromDeg) * k / Steps;
        Pts[k] := PointAt(GCentre, A, Radius, YOffset);
      end;
      for k := 0 to Steps do
      begin
        A := ToDeg - (ToDeg - FromDeg) * k / Steps;
        Pts[Steps + 1 + k] := PointAt(GCentre, A, InnerRadius, YOffset);
      end;
      Frontier := (Steps + 1) * 2;
      SetLength(Pts, Frontier);
    end
    else
    begin
      SetLength(Pts, Steps + 2);
      Pts[0] := PointAt(GCentre, 0, 0, YOffset);
      for k := 0 to Steps do
      begin
        A := FromDeg + (ToDeg - FromDeg) * k / Steps;
        Pts[k + 1] := PointAt(GCentre, A, Radius, YOffset);
      end;
    end;
  end;

begin
  if YColumnRef = nil then
    Exit;
  GaugeCount := 0;
  for i := 0 to YColumnRef.RowCount - 1 do
    if HasSample(i) and (YValue(i) > 0) then
      Inc(GaugeCount);
  if GaugeCount = 0 then
    Exit;

  RangeMax := 100;
  for i := 0 to YColumnRef.RowCount - 1 do
    if HasSample(i) and (YValue(i) > RangeMax) then
      RangeMax := YValue(i);

  CellW := ChartRectWidth(Ctx.PlotRect) / GaugeCount;
  Size := 0;
  if FLabelSize > 0 then
    Size := FLabelSize
  else
    Size := Ctx.Theme.FontSize * 0.86;
  Dy := FDepth;
  { The un-filled part of the dial must read on a dark surface, so the track is
    tinted from the text ink rather than from the (near invisible) grid colour. }
  Track := ChartColorAlpha(Ctx.Theme.TextColor, 0.10);
  Count := 0;

  for i := 0 to YColumnRef.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Value := YValue(i);
    if Value <= 0 then
      Continue;

    Cell := ChartRect(Ctx.PlotRect[0, 0] + CellW * Count, Ctx.PlotRect[0, 1],
      Ctx.PlotRect[0, 0] + CellW * (Count + 1), Ctx.PlotRect[1, 1]);
    Inc(Count);

    R := Math.Min(ChartRectWidth(Cell) * 0.44, ChartRectHeight(Cell) * 0.60);
    Inner := R * FInner;
    Centre := ChartRectCentrePoint(Cell);
    Centre[1] := Centre[1] + R * 0.20;
    A0 := FStartAngle;
    A1 := FStartAngle + FSweep;
    Frac := EnsureRange(Value / RangeMax, 0.0, 1.0);
    Span := FSweep * Frac;

    { Track wall, then value wall, then the two top rings. }
    BuildArc(Wall, Centre, R, A0, A1, Dy, 0);
    Chart3DFill(Ctx.Scene, Wall, ChartColorAlpha(Track, 0.28));
    BuildArc(Wall, Centre, R, A0, A0 + Span, Dy, Inner);
    Chart3DFill(Ctx.Scene, Wall, ChartColorDarken(Color, 0.40));

    BuildArc(Ring, Centre, R, A0, A1, 0, Inner);
    Chart3DFill(Ctx.Scene, Ring, Track);
    BuildArc(Ring, Centre, R, A0, A0 + Span, 0, Inner);
    Chart3DFill(Ctx.Scene, Ring, Color);
    Chart3DStroke(Ctx.Scene, Ring, ChartColorDarken(Color, 0.25), 0.8, True);

    { The needle edge caps the value arc. }
    Chart3DLine(Ctx.Scene, PointAt(Centre, A0 + Span, Inner, 0),
      PointAt(Centre, A0 + Span, R, 0), ChartColorLighten(Color, 0.15), 2.0);

    if FShowLabels then
    begin
      LabelText := ChartColumnText(XColumnRef, i);
      if LabelText <> '' then
        Chart3DText(Ctx.Scene, ChartVec(Centre[0], Cell[1, 1] - Size * 0.8), LabelText, Size,
          Ctx.Theme.TickLabelColor, ctaCenter, ctbBottom);
    end;

    if FCenterText <> '' then
    begin
      Chart3DText(Ctx.Scene, ChartVec(Centre[0], Centre[1] - Size * 0.9), FCenterText,
        Size * 1.45, Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
      if FSubtitle <> '' then
        Chart3DText(Ctx.Scene, ChartVec(Centre[0], Centre[1] + Size * 0.9), FSubtitle,
          Size * 0.9, Ctx.Theme.SubtitleColor, ctaCenter, ctbMiddle);
    end
    else
      Chart3DText(Ctx.Scene, ChartVec(Centre[0], Centre[1] - Size * 0.6),
        ChartFormatNumber(Value, 0), Size * 1.2, Ctx.Theme.TextColor,
        ctaCenter, ctbMiddle);
  end;
end;

initialization
  RegisterChartSeries('pie3d', TChartPie3DSeries);
  RegisterChartSeries('donut3d', TChartDonut3DSeries);
  RegisterChartSeries('funnel3d', TChartFunnel3DSeries);
  RegisterChartSeries('gauge3d', TChartGauge3DSeries);

end.
