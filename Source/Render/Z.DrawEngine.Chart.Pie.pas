{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Pie                                                  * }
{ * Pie, donut, gauge and progress-ring series.                                * }
{ *                                                                           * }
{ * Registered as 'pie', 'gauge' and 'progress'.                               * }
{ * Parameters:                                                               * }
{ *   donut=<0..0.8>        inner radius ratio; 0 draws a full pie             * }
{ *   startangle=<degrees>  angle of the first slice, 0 = twelve o'clock       * }
{ *   showpercent=true|false print the percentage inside slices                * }
{ *   showlabels=true|false  print the slice label inside larger slices        * }
{ *   minalabelangle=<deg>  slices smaller than this keep no text              * }
{ *                                                                           * }
{ * A pie does not use axes (UsesAxes = False) and draws inside the plot rect. * }
{ * Slice labels come from the X column when it is textual, otherwise from a    * }
{ * generated 'Item n'. Non-positive or missing samples are skipped.           * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Pie;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series;

type
  TChartPieSlice = record
    Row: Integer;
    Value: Double;
    LabelText: SystemString;
    Color: TDEColor;
    StartAngle: Double;
    EndAngle: Double;
  end;

  { 'gauge': a semicircular dial for one KPI. The first valid sample is the
    reading, the axis is min..max (both parameters), and the band grows from the
    start angle to the value; the needle marks it exactly. No axes are drawn. }
  TChartGaugeSeries = class(TChartSeries)
  private
    FMinValue: Double;
    FMaxValue: Double;
    FStartAngle: Double;
    FSweep: Double;
    FThickness: Double;
    FShowValue: Boolean;
    FLowColor: TDEColor;
    FHighColor: TDEColor;
    FWarnFrom: Double;
    FWarnSet: Boolean;
    FWarnColor: TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'progress': concentric rings, one per row, each filled to its share of max.
    The innermost ring is the first row; the label of the ring sits on its own
    start angle. No axes are drawn. }
  TChartProgressRingSeries = class(TChartSeries)
  private
    FMaxValue: Double;
    FThickness: Double;
    FGapDeg: Double;
    FShowLabels: Boolean;
    FShowPercent: Boolean;
    FCenterText: SystemString;
    FShowTotal: Boolean;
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


  TChartPieSeries = class(TChartSeries)
  private
    FDonut: Double;
    FStartAngle: Double;
    FShowPercent: Boolean;
    FShowLabels: Boolean;
    FMinLabelAngle: Double;
    FSlices: array of TChartPieSlice;
    FTotal: Double;
    { Snapshot of the theme palette taken in PrepareTheme; the serie does not
      keep a reference to the theme itself. }
    FPalette: array of TDEColor;
    procedure BuildSlices;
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

implementation

const
  { Label placement search: five degrees per sideways step, nine steps, and the
    text may slide at most 35% of its slice's span away from the slice centre.
    Beyond that the caption no longer reads as belonging to that slice. }
  cLabelAngleStep = 5.0;
  cLabelAngleTries = 9;
  { A caption that does not fit its band at the nominal size is retried at 85%
    and then 70% of it before it is moved out of the ring. Six points is the
    floor: below that the glyphs stop resolving at 100% DPI. }
  cLabelFontSteps = 3;
  cLabelFontStepScale = 0.15;
  cMinLabelFont = 6.0;

  { Set to True to log every caption decision of TChartPieSeries.Draw next to the
    executable (pie_label.log): the slice angle, which pass placed the caption,
    the font size it ended up at, and why a caption was refused. Off by default -
    a chart library must not write files behind the application's back. }
  ChartPie_Label_Diagnostic = False;

constructor TChartPieSeries.Create;
begin
  inherited Create;
  FDonut := 0;
  FStartAngle := 0;
  FShowPercent := True;
  FShowLabels := False;
  FMinLabelAngle := 12;
  Marker := cmsNone;
  LineWidth := 1.0;
end;

function TChartPieSeries.SeriesTypeName: SystemString;
begin
  Result := 'pie';
end;

function TChartPieSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartPieSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'donut') then
  begin
    V := ChartStrToFloatDef(Value, FDonut);
    FDonut := EnsureRange(V, 0.0, 0.8);
  end
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'showpercent') then
    FShowPercent := ChartStrToBoolDef(Value, FShowPercent)
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'minalabelangle') then
  begin
    V := ChartStrToFloatDef(Value, FMinLabelAngle);
    if V >= 0 then
      FMinLabelAngle := V;
  end;
end;

function TChartPieSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'donut') then
    Result := ChartFormatNumber(FDonut, 3)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'showpercent') then
    Result := ChartBoolText(FShowPercent)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'minalabelangle') then
    Result := ChartFormatNumber(FMinLabelAngle, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartPieSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Theme.PaletteCount);
  for i := 0 to Theme.PaletteCount - 1 do
    FPalette[i] := Theme.Colors[i];
  BuildSlices;
end;

procedure TChartPieSeries.BuildSlices;
var
  i, N: Integer;
  V: Double;
  Angle, Span: Double;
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
    if XColumnRef <> nil then
      FSlices[N].LabelText := XColumnRef.Texts[i]
    else
      FSlices[N].LabelText := Format('Item %d', [i + 1]);
    if FSlices[N].LabelText = '' then
      FSlices[N].LabelText := Format('Item %d', [i + 1]);
    FTotal := FTotal + V;
  end;

  if FTotal <= ChartEpsilon then
    Exit;

  Angle := FStartAngle;
  for i := 0 to High(FSlices) do
  begin
    Span := FSlices[i].Value / FTotal * 360.0;
    FSlices[i].StartAngle := Angle;
    FSlices[i].EndAngle := Angle + Span;
    Angle := Angle + Span;
    { Palette colours are assigned here because the legend is measured before
      the series is painted for the first time. }
    if Length(FPalette) > 0 then
      FSlices[i].Color := FPalette[i mod Length(FPalette)]
    else
      FSlices[i].Color := Color;
  end;
end;

function TChartPieSeries.LegendItemCount: Integer;
begin
  Result := Length(FSlices);
end;

function TChartPieSeries.LegendText(const Index: Integer): SystemString;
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

function TChartPieSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if (Index >= 0) and (Index < Length(FSlices)) then
    Result := FSlices[Index].Color
  else
    Result := Color;
end;

procedure TChartPieSeries.Draw(const Ctx: TChartDrawContext);
var
  i, j, Segments, InnerSegments: Integer;
  Centre: TVec2;
  Rx, Ry, Inner, Radius, LabelRadius, LabelLimit: Double;
  A0, A1, Span, A, Da: Double;
  Ring: TArrayVec2;
  TextCol: TDEColor;
  S: TVec2;
  LabelText: SystemString;
  SSize: TVec2;
  LabelFont: Double;
  { The size a caption was finally set at. A caption that does not fit its band
    at the nominal size is retried a notch or two smaller before it is moved out
    of the ring, so the drawing code cannot use LabelFont blindly. }
  UsedFont, TryFont: Double;
  FTry: Integer;
  LRect: TRectV2;
  Attempt: Integer;
  K, M, Row: Integer;
  AShift, R: Double;
  PlaceOK: Boolean;
  Shift, ROut: Double;
  { Side column search: the caption's near edge, and the line it is clamped to. }
  NearX, PY: Double;
  Al: TChartTextAlign;
  Side: Integer;
  Out: TVec2;
  OutsideOK: Boolean;
  HAlign: TChartTextAlign;
  Anchor, Edge, Elbow: TVec2;
  Leader: TArrayVec2;
  LabelRects: array of TRectV2;
  LabelCount: Integer;
  { Slices whose label found no room inside the ring, in slice order; they are
    placed after every inside label has taken its slot. }
  Pending: array of Integer;

  { Diagnostic sink, off unless ChartPie_Label_Diagnostic is set. Uses the plain
    TextFile route so the chart unit does not have to pull in Classes just for a
    log. Written next to the executable, like every other file these demos make. }
  procedure Trace(const S: SystemString);
  var
    F: TextFile;
    Name: SystemString;
  begin
    if not ChartPie_Label_Diagnostic then
      Exit;
    Name := ChangeFileExt(ParamStr(0), '') + '_pie_label.log';
    AssignFile(F, Name);
    if FileExists(Name) then
      Append(F)
    else
      Rewrite(F);
    try
      WriteLn(F, S);
    finally
      CloseFile(F);
    end;
  end;

  { The mirror image of BoxOnBand: is the whole box clear of the ring disc? An
    outside caption is drawn in the theme text colour, which was chosen against
    the plot background; letting it drift back over the ring (which the horizontal
    clamp does when the plot is narrow) makes it sit on slice colours it was not
    meant for, and on a ten slice donut it turned four captions into a diagonal
    stack lying across the slices. }
  function BoxClearOfDisc(const CX, CY, W, H: Double): Boolean;
  var
    HX, HY: Double;
    function Far(PX, PY: Double): Boolean;
    var
      DX, DY: Double;
    begin
      DX := PX - Centre[0];
      DY := PY - Centre[1];
      Result := Sqrt(DX * DX + DY * DY) >= Radius - 0.5;
    end;
  begin
    HX := W * 0.5;
    HY := H * 0.5;
    Result := Far(CX - HX, CY - HY) and Far(CX + HX, CY - HY) and
      Far(CX + HX, CY + HY) and Far(CX - HX, CY + HY) and
      Far(CX, CY - HY) and Far(CX + HX, CY) and Far(CX, CY + HY) and
      Far(CX - HX, CY) and Far(CX, CY);
  end;


  { One place that decides what a slice prints, so the inside and the outside
    pass cannot disagree about the text they are placing. }
  function MakeLabel(const Index: Integer): SystemString;
  var
    Pct: Double;
  begin
    Result := '';
    if FShowLabels then
      Result := FSlices[Index].LabelText;
    if FShowPercent then
    begin
      Pct := FSlices[Index].Value / FTotal * 100;
      if Result <> '' then
        Result := Result + ' ' + Format('%.1f%%', [Pct])
      else
        Result := Format('%.1f%%', [Pct]);
    end;
  end;

  function PointAt(const AngleDeg, R: Double): TVec2;
  var
    Rad: Double;
  begin
    Rad := DegToRad(AngleDeg);
    Result[0] := Centre[0] + R * Sin(Rad);
    Result[1] := Centre[1] - R * Cos(Rad);
  end;

  function OverlapsAny(const R: TRectV2): Boolean;
  var
    K: Integer;
    Overlap: TRectV2;
  begin
    for K := 0 to LabelCount - 1 do
    begin
      Overlap := ChartRectIntersect(R, LabelRects[K]);
      if (ChartRectWidth(Overlap) > 0.5) and
        (ChartRectHeight(Overlap) > 0.5) then
        Exit(True);
    end;
    Result := False;
  end;
    { One candidate position for an outside caption: its near edge at NearX, its
      vertical centre at NearY. Accepted only when the whole box is inside the
      plot, clear of the ring disc and clear of captions already placed. Keeping
      the three tests in one place is what makes the two search families below
      interchangeable. }
    function TryAt(const NearX, NearY: Double;
      const Align: TChartTextAlign): Boolean;
    var
      B: TRectV2;
    begin
      Result := False;
      if Align = ctaLeft then
        B := ChartRect(NearX, NearY - SSize[1] * 0.5,
          NearX + SSize[0], NearY + SSize[1] * 0.5)
      else
        B := ChartRect(NearX - SSize[0], NearY - SSize[1] * 0.5,
          NearX, NearY + SSize[1] * 0.5);
      { Walk a caption back in when it reaches the plot edge: refusing it because
        it hangs four pixels over loses the value for good - measured on a 245
        pixel tile, where the 26.0% caption at three o'clock needed 37 pixels and
        the plot offered 34. }
      if B[0, 0] < Ctx.PlotRect[0, 0] + 2 then
        B := ChartRect(Ctx.PlotRect[0, 0] + 2, B[0, 1],
          Ctx.PlotRect[0, 0] + 2 + SSize[0], B[1, 1])
      else if B[1, 0] > Ctx.PlotRect[1, 0] - 2 then
        B := ChartRect(Ctx.PlotRect[1, 0] - 2 - SSize[0], B[0, 1],
          Ctx.PlotRect[1, 0] - 2, B[1, 1]);
      if (B[0, 1] < Ctx.PlotRect[0, 1] + 1) or
        (B[1, 1] > Ctx.PlotRect[1, 1] - 1) then
        Exit;
      if not BoxClearOfDisc((B[0, 0] + B[1, 0]) * 0.5,
        (B[0, 1] + B[1, 1]) * 0.5, SSize[0], SSize[1]) then
        Exit;
      if OverlapsAny(B) then
        Exit;
      LRect := B;
      HAlign := Align;
      if Align = ctaLeft then
        Anchor := ChartVec(B[0, 0], NearY)
      else
        Anchor := ChartVec(B[1, 0], NearY);
      Result := True;
    end;

  { Is this point still on the coloured band? A caption's contrast colour is
    chosen against its slice colour, so a glyph box that reaches into the donut
    hole or past the outer edge is drawn in a colour that was never meant for
    that background - on a small card the leading digit of "26.0%" vanished into
    the hole. The radial test always applies; the sector test only for a ring,
    because a plain wedge is one colour all the way to the centre. }
  function PointOnBand(const PX, PY, AFrom, ASpanDeg: Double): Boolean;
  var
    DX, DY, RR, Rel: Double;
  begin
    DX := PX - Centre[0];
    DY := PY - Centre[1];
    RR := Sqrt(DX * DX + DY * DY);
    Result := RR <= Radius - 1.0;
    if Result and (Inner > 0) then
      Result := RR >= Inner + 1.0;
    if not Result then
      Exit;
    if Inner <= 0 then
      Exit;
    { PointAt measures its angle from twelve o'clock clockwise; ArcTan2 gives the
      mathematical angle from three o'clock. Adding 90 degrees converts one to the
      other - without it the sector test compares two different zero points and
      rejects almost every position, which pushed a whole small donut's labels out
      of the ring while the geometry looked perfectly valid. }
    Rel := RadToDeg(ArcTan2(DY, DX)) + 90 - AFrom;
    while Rel < 0 do
      Rel := Rel + 360;
    while Rel >= 360 do
      Rel := Rel - 360;
    Result := (Rel >= 1.0) and (Rel <= ASpanDeg - 1.0);
  end;

  { Corners alone are not enough: the annulus is not convex, so a box can have
    all four corners on the band while its centre bridges the hole. Nine points
    (four corners, four edge midpoints, the centre) pin it down for text this
    size. }
  function BoxOnBand(const CX, CY, W, H, AFrom, ASpanDeg: Double): Boolean;
  var
    HX, HY: Double;
  begin
    HX := W * 0.5;
    HY := H * 0.5;
    Result := PointOnBand(CX - HX, CY - HY, AFrom, ASpanDeg) and
      PointOnBand(CX + HX, CY - HY, AFrom, ASpanDeg) and
      PointOnBand(CX + HX, CY + HY, AFrom, ASpanDeg) and
      PointOnBand(CX - HX, CY + HY, AFrom, ASpanDeg) and
      PointOnBand(CX, CY - HY, AFrom, ASpanDeg) and
      PointOnBand(CX + HX, CY, AFrom, ASpanDeg) and
      PointOnBand(CX, CY + HY, AFrom, ASpanDeg) and
      PointOnBand(CX - HX, CY, AFrom, ASpanDeg) and
      PointOnBand(CX, CY, AFrom, ASpanDeg);
  end;

begin
  if Length(FSlices) = 0 then
    Exit;
  if FTotal <= ChartEpsilon then
    Exit;

  Centre := ChartRectCentrePoint(Ctx.PlotRect);
  Rx := ChartRectWidth(Ctx.PlotRect) * 0.5 * 0.92;
  Ry := ChartRectHeight(Ctx.PlotRect) * 0.5 * 0.92;
  Radius := Math.Min(Rx, Ry);

  if FDonut > 0 then
    Inner := Radius * FDonut
  else
    Inner := 0;

  TextCol := Ctx.Theme.TextColor;
  { Place labels in the middle of the coloured band. The band centre is the only
    radius with equal room on both sides, so a caption that has to shrink does so
    evenly instead of pressing against the hole or the outer edge. A caption set
    horizontally runs *radially* at three and nine o'clock, which is what makes
    the band centre fail for those slices and why the placement below retries a
    smaller font instead of just moving the text (moving it out of the ring was
    worse: the contrast colour is chosen for the slice, and off the slice half
    the glyphs land on a background they were never meant for). }
  if FDonut > 0 then
  begin
    LabelRadius := (Inner + Radius) * 0.5;
    LabelLimit := Radius * 0.98;
  end
  else
  begin
    LabelRadius := Radius * 0.62;
    LabelLimit := Radius * 0.92;
  end;
  SetLength(LabelRects, 0);
  LabelCount := 0;
  { Label type size follows the ring: a fixed 10 point caption is wider than a
    52 pixel radius donut can hold, which is how a five slice pie ended up
    fighting for the same space. 0.17R keeps the text proportional to the slices
    and leaves the theme size alone on a normal chart. }
  LabelFont := Math.Min(Ctx.Theme.FontSize, Math.Max(6.0, Radius * 0.17));

  for i := 0 to High(FSlices) do
  begin
    A0 := FSlices[i].StartAngle;
    A1 := FSlices[i].EndAngle;
    Span := A1 - A0;
    if Span <= 0 then
      Continue;

    Segments := Math.Max(2, Round(Span / 360.0 * 96));
    if Inner > 0 then
    begin
      { Ring: outer arc forward, inner arc backward, a single polygon. }
      SetLength(Ring, Segments * 2 + 2);
      for j := 0 to Segments do
      begin
        A := A0 + Span * j / Segments;
        Ring[j] := PointAt(A, Radius);
      end;
      InnerSegments := Segments;
      for j := 0 to InnerSegments do
      begin
        A := A1 - Span * j / InnerSegments;
        Ring[Segments + 1 + j] := PointAt(A, Inner);
      end;
      SetLength(Ring, Segments + 1 + InnerSegments + 1);
    end
    else
    begin
      SetLength(Ring, Segments + 2);
      Ring[0] := Centre;
      for j := 0 to Segments do
      begin
        A := A0 + Span * j / Segments;
        Ring[j + 1] := PointAt(A, Radius);
      end;
    end;

    Ctx.Canvas.FillPolygon(Ring, FSlices[i].Color);
    Ctx.Canvas.Polyline(Ring, ChartColorDarken(FSlices[i].Color, 0.25), 1, True);
  end;

  { Captions are a second pass, after every slice has been filled. Drawing a
    caption right behind its own slice let the *next* slice's fill paint over it:
    on a small donut the orange slice lost its "26.0%" completely, and it had not
    been dropped from the layout at all - it was covered. The second pass also
    makes the caption the topmost thing in the plot, which is what a reader
    expects of a number printed on top of a chart. }
  for i := 0 to High(FSlices) do
  begin
    A0 := FSlices[i].StartAngle;
    A1 := FSlices[i].EndAngle;
    Span := A1 - A0;
    if Span <= 0 then
      Continue;

    if Span < FMinLabelAngle then
      Trace(Format('skip i=%d span=%.1f below minalabelangle=%.1f', [i, Span, FMinLabelAngle]));
    if Span >= FMinLabelAngle then
    begin
      A := (A0 + A1) * 0.5;
      LabelText := MakeLabel(i);
      if LabelText <> '' then
      begin
        SSize := Ctx.Canvas.TextSize(LabelText, LabelFont);
        { Dense pies put neighbouring labels on top of each other. The search
          runs over the slice's own band: first straight out along the radius,
          then a few degrees to either side, because a label that collides with a
          neighbour is usually freed by sliding along the arc - moving it outward
          only helps while the ring is small compared to the card, and a small
          card has no room outside the ring at all (measured: a 52 pixel radius
          in a 110 pixel tall plot). Sliding stays inside 35% of the slice span,
          so the text still reads as belonging to that slice.
          Before any of that, the caption has to sit on its band at all (see
          BoxOnBand). When it does not, the text is retried smaller - a caption
          at 85% of the nominal size is still readable, one that is half off the
          ring is not - and only a caption that fails at the smallest size is
          handed to the outside pass. }
        PlaceOK := False;
        UsedFont := LabelFont;
        for FTry := 0 to cLabelFontSteps - 1 do
        begin
          if FTry = 0 then
            TryFont := LabelFont
          else
            TryFont := Math.Max(cMinLabelFont,
              LabelFont * (1.0 - cLabelFontStepScale * FTry));
          if TryFont < cMinLabelFont - 0.01 then
            Break;
          SSize := Ctx.Canvas.TextSize(LabelText, TryFont);
          { The radial slot walks both ways from the nominal radius instead of
            only outward: on a ring the nominal radius is already near the outer
            edge, so an outward-only walk would run into the edge on the first
            step. }
          for M := 0 to 4 do
          begin
            case M of
              0: R := LabelRadius;
              1: R := LabelRadius - (SSize[1] + 3);
              2: R := LabelRadius + (SSize[1] + 3);
              3: R := LabelRadius - 2 * (SSize[1] + 3);
            else
              R := LabelRadius + 2 * (SSize[1] + 3);
            end;
            if (R > LabelLimit) or (R < Inner + SSize[1] * 0.5) then
              Continue;
            for K := 0 to cLabelAngleTries - 1 do
            begin
              if K = 0 then
                AShift := 0
              else
              begin
                Row := (K + 1) div 2;
                if (K and 1) = 1 then
                  AShift := Row * cLabelAngleStep
                else
                  AShift := -Row * cLabelAngleStep;
              end;
              if Abs(AShift) > Span * 0.35 then
                Continue;
              S := PointAt(A + AShift, R);
              if not BoxOnBand(S[0], S[1], SSize[0], SSize[1], A0, Span) then
                Continue;
              LRect := ChartRect(S[0] - SSize[0] * 0.5,
                S[1] - SSize[1] * 0.5,
                S[0] + SSize[0] * 0.5,
                S[1] + SSize[1] * 0.5);
              if not OverlapsAny(LRect) then
              begin
                PlaceOK := True;
                UsedFont := TryFont;
                Break;
              end;
            end;
            if PlaceOK then
              Break;
          end;
          if PlaceOK then
            Break;
        end;
        if PlaceOK then
        begin
          Trace(Format('inside i=%d txt=%s A=%.1f span=%.1f font=%.1f rect=%.0f,%.0f band=%.1f..%.1f plot=%.0f,%.0f..%.0f,%.0f',
            [i, LabelText, A, Span, UsedFont, LRect[0, 0], LRect[0, 1], Inner, Radius,
             Ctx.PlotRect[0, 0], Ctx.PlotRect[0, 1], Ctx.PlotRect[1, 0], Ctx.PlotRect[1, 1]]));
          Ctx.Canvas.Text(S, LabelText, UsedFont,
            ChartContrastColor(FSlices[i].Color, TextCol), ctaCenter, ctbMiddle);
          SetLength(LabelRects, LabelCount + 1);
          LabelRects[LabelCount] := LRect;
          Inc(LabelCount);
        end
        else
        begin
          Trace(Format('pending i=%d txt=%s A=%.1f span=%.1f nominal=%.1f', [i, LabelText, A, Span, LabelFont]));
          SetLength(Pending, Length(Pending) + 1);
          Pending[High(Pending)] := i;
        end;
      end;
    end;
  end;

  { Second pass, outside the ring.
    Order matters: placing everything inside first means an outside label can
    only ever use space that no inside label wanted. Doing it in one pass let a
    slice that was pushed out block a later slice's inside slot - measured on a
    five slice donut, where 14.0% moved out and the 8.0% slice then lost its
    caption although its own slot inside the ring was still free.
    Dropping a caption is the last resort: on a five slice donut that reads as a
    missing value, not as a layout compromise. }
  for i := 0 to High(Pending) do
  begin
    j := Pending[i];
    A := (FSlices[j].StartAngle + FSlices[j].EndAngle) * 0.5;
    LabelText := MakeLabel(j);
    if LabelText = '' then
      Continue;
    SSize := Ctx.Canvas.TextSize(LabelText, LabelFont);

    OutsideOK := False;
    Edge := PointAt(A, Radius);
    ROut := Radius + SSize[1] * 0.75 + 4;
    { Family one: straight out along the slice's own radius, nudged up and down a
      row at a time, which is what a reader expects of a pie chart. }
    for K := 0 to 8 do
    begin
      if (K and 1) = 0 then
        Shift := (K div 2) * (SSize[1] + 3)
      else
        Shift := -((K + 1) div 2) * (SSize[1] + 3);
      Anchor := PointAt(A, ROut);
      if Anchor[0] >= Centre[0] then
        Al := ctaLeft
      else
        Al := ctaRight;
      if TryAt(Anchor[0], Anchor[1] + Shift, Al) then
      begin
        OutsideOK := True;
        Break;
      end;
    end;
    { Family two: the side columns, at the ring's own width. A slice at six
      o'clock has almost no room below itself - on a 314 by 177 plot with a ring
      81 pixels in radius there are seven pixels left under the ring - so the
      caption goes beside the ring instead and the leader carries the eye back to
      the slice. This is the ordinary fan-out every pie library does, and it is
      what keeps 7 and 8 percent slices labelled instead of silently missing on a
      small card. }
    if not OutsideOK then
    begin
      PY := PointAt(A, ROut)[1];
      for K := 0 to 8 do
      begin
        if (K and 1) = 0 then
          Shift := (K div 2) * (SSize[1] + 3)
        else
          Shift := -((K + 1) div 2) * (SSize[1] + 3);
        PY := Math.Max(Ctx.PlotRect[0, 1] + SSize[1] * 0.5 + 2,
          Math.Min(Ctx.PlotRect[1, 1] - SSize[1] * 0.5 - 2,
            PointAt(A, ROut)[1] + Shift));
        for Row := 0 to 1 do
        begin
          { Nearer side first: a slice at seven o'clock belongs in the left
            column. Taking the right column first sent its caption across the
            whole ring, which reads as a leader that points at nothing. }
          if Row = 0 then
            Side := Sign(Anchor[0] - Centre[0])
          else
            Side := -Sign(Anchor[0] - Centre[0]);
          if Side = 0 then
            Side := Row * 2 - 1;
          if Side > 0 then
          begin
            NearX := Centre[0] + Radius + 6;
            Al := ctaLeft;
          end
          else
          begin
            NearX := Centre[0] - Radius - 6;
            Al := ctaRight;
          end;
          if TryAt(NearX, PY, Al) then
          begin
            OutsideOK := True;
            Break;
          end;
        end;
        if OutsideOK then
          Break;
      end;
    end;
    if OutsideOK then
    begin
      { Four points, not two: straight out of the ring by six pixels, then across
        and into the caption's near edge. A plain two point leader from a slice at
        seven o'clock to a caption on the right would be a chord, and every chord
        of a circle runs *inside* it - it looked like a line drawn across the
        donut rather than a pointer. }
      Out := PointAt(A, Radius + 6);
      if Anchor[0] >= Centre[0] then
        Elbow := ChartVec(Anchor[0] + 6, Anchor[1])
      else
        Elbow := ChartVec(Anchor[0] - 6, Anchor[1]);
      SetLength(Leader, 4);
      Leader[0] := Edge;
      Leader[1] := Out;
      Leader[2] := Elbow;
      Leader[3] := Anchor;
      Trace(Format('outside j=%d txt=%s anchor=%.0f,%.0f rect=%.0f,%.0f..%.0f,%.0f font=%.1f',
        [j, LabelText, Anchor[0], Anchor[1], LRect[0, 0], LRect[0, 1], LRect[1, 0], LRect[1, 1], LabelFont]));
      Ctx.Canvas.Polyline(Leader, Ctx.Theme.FrameColor, 1.0, False);
      Ctx.Canvas.Text(Anchor, LabelText, LabelFont, TextCol,
        HAlign, ctbMiddle);
      SetLength(LabelRects, LabelCount + 1);
      LabelRects[LabelCount] := LRect;
      Inc(LabelCount);
    end
    else
      Trace(Format('dropped j=%d txt=%s A=%.1f rout=%.1f', [j, LabelText, A, ROut]));
  end;
end;

{ gauge / progress                                                             }
{ ---------------------------------------------------------------------------- }

function RingBandPoints(const CX, CY, R0, R1, A0, A1: Double;
  const Steps: Integer): TArrayVec2;
var
  i: Integer;
  A, Rad: Double;
begin
  SetLength(Result, (Steps + 1) * 2);
  { Outer edge runs A0 -> A1 and the inner edge must run A1 -> A0, or the
    polygon is a bow tie: the fill then covers the chord between the two arcs
    and the ring comes out as a disc. }
  for i := 0 to Steps do
  begin
    A := A0 + (A1 - A0) * i / Steps;
    Rad := DegToRad(A);
    Result[i] := ChartVec(CX + R1 * Cos(Rad), CY + R1 * Sin(Rad));
    A := A1 + (A0 - A1) * i / Steps;
    Rad := DegToRad(A);
    Result[Steps + 1 + i] := ChartVec(CX + R0 * Cos(Rad),
      CY + R0 * Sin(Rad));
  end;
end;

{ A band wider than roughly a half circle cannot be filled as a single polygon:
  the closing edge runs across the arc and the scanline fill covers the disc
  instead of the ring, which is why the first gauge came out as a circle with a
  wavy cap. Chunks of at most 40 degrees are simple polygons and stitch together
  without a visible seam at this size. }
procedure FillArcBand(const Ctx: TChartDrawContext;
  const CX, CY, R0, R1, A0, A1: Double; const Color: TDEColor;
  const StepsPerChunk: Integer);
var
  i, N, Steps: Integer;
  AA0, AA1: Double;
  Band: TArrayVec2;
begin
  N := Math.Ceil(Abs(A1 - A0) / 40.0);
  if N < 1 then
    N := 1;
  Steps := StepsPerChunk;
  if Steps < 6 then
    Steps := 6;
  for i := 0 to N - 1 do
  begin
    AA0 := A0 + (A1 - A0) * i / N;
    AA1 := A0 + (A1 - A0) * (i + 1) / N;
    Band := RingBandPoints(CX, CY, R0, R1, AA0, AA1, Steps);
    Ctx.Canvas.FillPolygon(Band, Color);
  end;
  SetLength(Band, 0);
end;

constructor TChartGaugeSeries.Create;
begin
  inherited Create;
  FMinValue := 0;
  FMaxValue := 100;
  FStartAngle := 210;
  FSweep := 240;
  FThickness := 0.30;
  FShowValue := True;
  FLowColor := ChartColorHex('#55D6A1');
  FHighColor := ChartColorHex('#FF7080');
  FWarnFrom := 0;
  FWarnSet := False;
  FWarnColor := ChartColorHex('#FF6B5A');
  Marker := cmsNone;
end;

function TChartGaugeSeries.SeriesTypeName: SystemString;
begin
  Result := 'gauge';
end;

function TChartGaugeSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartGaugeSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'min') then
    FMinValue := ChartStrToFloatDef(Value, FMinValue)
  else if SameText(ParamName, 'max') then
    FMaxValue := ChartStrToFloatDef(Value, FMaxValue)
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'sweep') then
    FSweep := EnsureRange(ChartStrToFloatDef(Value, FSweep), 60, 360)
  else if SameText(ParamName, 'thickness') then
    FThickness := EnsureRange(ChartStrToFloatDef(Value, FThickness), 0.05, 0.6)
  else if SameText(ParamName, 'showvalue') then
    FShowValue := ChartStrToBoolDef(Value, FShowValue)
  else if SameText(ParamName, 'warnfrom') or SameText(ParamName, 'warn') then
  begin
    FWarnFrom := ChartStrToFloatDef(Value, FWarnFrom);
    FWarnSet := True;
  end
  else if SameText(ParamName, 'warncolor') then
    FWarnColor := ChartColorHex(Value);
end;

function TChartGaugeSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'min') then
    Result := ChartFormatNumber(FMinValue, 3)
  else if SameText(ParamName, 'max') then
    Result := ChartFormatNumber(FMaxValue, 3)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'sweep') then
    Result := ChartFormatNumber(FSweep, 2)
  else if SameText(ParamName, 'thickness') then
    Result := ChartFormatNumber(FThickness, 3)
  else if SameText(ParamName, 'showvalue') then
    Result := ChartBoolText(FShowValue)
  else if SameText(ParamName, 'warnfrom') or SameText(ParamName, 'warn') then
  begin
    if FWarnSet then
      Result := ChartFormatNumber(FWarnFrom, 3)
    else
      Result := Default;
  end
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartGaugeSeries.Draw(const Ctx: TChartDrawContext);
var
  Row, Steps, i: Integer;
  V, Span, Frac, CX, CY, ROut, RIn, A0, A1, Needle, Rad, WFrac: Double;
  Band, Pts: TArrayVec2;
  Track, Fill, Ink, WarnC, NeedleInk: TDEColor;
  Txt: SystemString;
  Size: Double;
begin
  V := 0;
  Row := -1;
  for i := 0 to Ctx.Data.RowCount - 1 do
    if HasSample(i) then
    begin
      Row := i;
      V := YValue(i);
      Break;
    end;
  if Row < 0 then
    Exit;

  Span := FMaxValue - FMinValue;
  if Span <= ChartEpsilon then
    Span := 1;
  Frac := EnsureRange((V - FMinValue) / Span, 0.0, 1.0);

  CX := (Ctx.PlotRect[0, 0] + Ctx.PlotRect[1, 0]) * 0.5;
  CY := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  ROut := Math.Min(Ctx.PlotRect[1, 0] - Ctx.PlotRect[0, 0],
    Ctx.PlotRect[1, 1] - Ctx.PlotRect[0, 1]) * 0.46;
  if ROut < 10 then
    Exit;
  RIn := ROut * (1 - FThickness);

  A0 := FStartAngle;
  A1 := A0 - FSweep;
  Needle := A0 - FSweep * Frac;

  Steps := 40;
  Track := ChartColorMix(Ctx.Theme.PlotBackground, Ctx.Theme.AxisColor, 0.45);
  Track[3] := 1;
  FillArcBand(Ctx, CX, CY, RIn, ROut, A0, A1, Track, Steps);

  { The filled band stops at the value, so the reading is the arc itself and the
    needle only confirms it. }
  Fill := Color;
  Fill[3] := 1;
  { The warn zone is painted before the reading so the value band sits on top of
    it: a red remainder still reads as 'how far into the danger you are'. }
  if FWarnSet then
  begin
    WFrac := EnsureRange((FWarnFrom - FMinValue) / Span, 0.0, 1.0);
    if WFrac < 1 then
    begin
      WarnC := ChartColorMix(Ctx.Theme.PlotBackground, FWarnColor, 0.45);
      WarnC[3] := 1;
      FillArcBand(Ctx, CX, CY, RIn, ROut, A0 - FSweep * WFrac, A1,
        WarnC, Steps);
    end;
  end;
  FillArcBand(Ctx, CX, CY, RIn, ROut, A0, Needle, Fill, Steps);

  { A reading inside the danger band is reported by the needle too, otherwise
    a dial with one foot in the red still looks perfectly healthy. }
  if FWarnSet and (V >= FWarnFrom) then
    NeedleInk := ChartColorDarken(FWarnColor, 0.10)
  else
    NeedleInk := ChartColorDarken(Fill, 0.45);

  { The needle is a line from the hub to just inside the band: a wedge drawn
    between two radii reads as a speck at this size and says nothing. }
  Rad := DegToRad(Needle);
  Ctx.Canvas.Line(ChartVec(CX, CY),
    ChartVec(CX + ROut * 0.94 * Cos(Rad), CY + ROut * 0.94 * Sin(Rad)),
    NeedleInk, 2.2);
  Ctx.Canvas.Circle(ChartVec(CX, CY), RIn * 0.07, RIn * 0.07,
    NeedleInk, 1.0, True);

  if FShowValue then
  begin
    Size := Ctx.Theme.FontSize * 1.4;
    Txt := ChartFormatNumber(V, 0);
    { The value sits in the hole now that the band is a real ring, so it is read
      against the plot background and not against the band colour. }
    Ink := Ctx.Theme.TextColor;
    Ctx.Canvas.Text(ChartVec(CX, CY + ROut * 0.30), Txt, Size, Ink,
      ctaCenter, ctbMiddle);
    if (XColumnRef <> nil) and (Ctx.Data.RowCount > Row) and
      (XColumnRef.Texts[Row] <> '') then
      Ctx.Canvas.Text(ChartVec(CX, CY + ROut * 0.52),
        XColumnRef.Texts[Row], Ctx.Theme.FontSize * 0.9,
        Ctx.Theme.TickLabelColor, ctaCenter, ctbMiddle);
  end;

  SetLength(Band, 0);
  SetLength(Pts, 0);
end;

constructor TChartProgressRingSeries.Create;
begin
  inherited Create;
  FMaxValue := 100;
  FThickness := 0.62;
  FGapDeg := 0;
  FShowLabels := True;
  FShowPercent := True;
  FCenterText := '';
  FShowTotal := False;
  Marker := cmsNone;
end;

function TChartProgressRingSeries.SeriesTypeName: SystemString;
begin
  Result := 'progress';
end;

function TChartProgressRingSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartProgressRingSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Math.Max(1, Theme.PaletteCount));
  for i := 0 to Math.Max(1, Theme.PaletteCount) - 1 do
    FPalette[i] := Theme.Colors[i mod Theme.PaletteCount];
end;

procedure TChartProgressRingSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'max') then
    FMaxValue := ChartStrToFloatDef(Value, FMaxValue)
  else if SameText(ParamName, 'thickness') then
    FThickness := EnsureRange(ChartStrToFloatDef(Value, FThickness), 0.25, 0.85)
  else if SameText(ParamName, 'gap') then
    FGapDeg := EnsureRange(ChartStrToFloatDef(Value, FGapDeg), 0.0, 40.0)
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showpercent') then
    FShowPercent := ChartStrToBoolDef(Value, FShowPercent)
  else if SameText(ParamName, 'centertext') then
    FCenterText := Value
  else if SameText(ParamName, 'showtotal') then
    FShowTotal := ChartStrToBoolDef(Value, FShowTotal);
end;

function TChartProgressRingSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'max') then
    Result := ChartFormatNumber(FMaxValue, 3)
  else if SameText(ParamName, 'thickness') then
    Result := ChartFormatNumber(FThickness, 3)
  else if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGapDeg, 2)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showpercent') then
    Result := ChartBoolText(FShowPercent)
  else if SameText(ParamName, 'centertext') then
    Result := FCenterText
  else if SameText(ParamName, 'showtotal') then
    Result := ChartBoolText(FShowTotal)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartProgressRingSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Rows, Count, Steps: Integer;
  Span, CX, CY, ROut, Thick, Step, A0, A1, Frac, TotalV, HoleR, TxtSize, HubR: Double;
  Band: TArrayVec2;
  Track, Fill: TDEColor;
  Txt: SystemString;
  Size: Double;
begin
  Rows := Ctx.Data.RowCount;
  Count := 0;
  for i := 0 to Rows - 1 do
    if HasSample(i) then
      Inc(Count);
  if Count = 0 then
    Exit;
  if FMaxValue <= ChartEpsilon then
    Span := 1
  else
    Span := FMaxValue;

  CX := (Ctx.PlotRect[0, 0] + Ctx.PlotRect[1, 0]) * 0.5;
  CY := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  ROut := Math.Min(Ctx.PlotRect[1, 0] - Ctx.PlotRect[0, 0],
    Ctx.PlotRect[1, 1] - Ctx.PlotRect[0, 1]) * 0.46;
  if ROut < 12 then
    Exit;
  { The centre is the only place a total can live, so a hub is reserved before
    the slots are divided; without it the innermost ring reaches the centre and
    any word printed there would sit on top of a fill. }
  HubR := ROut * 0.30;
  if HubR < 9 then
    HubR := 9;
  if HubR > ROut * 0.5 then
    HubR := ROut * 0.5;
  if ROut - HubR < Count * 3 then
    HubR := Math.Max(4, ROut - Count * 3);
  Step := (ROut - HubR) / Count;
  if Step < 4 then
    Step := 4;
  { thickness is the share of one ring slot the band may occupy; the gap between
    two rings is what keeps them legible, so it is capped short of the slot. }
  Thick := Step * FThickness;
  if Thick > Step * 0.85 then
    Thick := Step * 0.85;

  Track := ChartColorMix(Ctx.Theme.PlotBackground, Ctx.Theme.AxisColor, 0.45);
  Track[3] := 1;
  Steps := 48;
  A0 := 90;
  A1 := -270 + FGapDeg;
  Size := Ctx.Theme.FontSize * 0.8;

  for i := 0 to Rows - 1 do
  begin
    if not HasSample(i) then
      Continue;
    { Ring i sits outside ring i+1: the first row is the outermost ring, so the
      labels read downwards from the largest circle and a short table keeps the
      centre free instead of crowding the rim. }
    ROut := HubR + Step * (Count - i);
    if ROut < Thick + 2 then
      Continue;
    Frac := EnsureRange(YValue(i) / Span, 0.0, 1.0);
    FillArcBand(Ctx, CX, CY, ROut - Thick, ROut, A0, A1, Track, Steps);

    if Length(FPalette) > 0 then
      Fill := FPalette[i mod Length(FPalette)]
    else
      Fill := Color;
    Fill[3] := 1;
    FillArcBand(Ctx, CX, CY, ROut - Thick, ROut, A0,
      A0 + (A1 - A0) * Frac, Fill, Steps);

    if FShowLabels then
    begin
      Txt := '';
      if (XColumnRef <> nil) and (XColumnRef.Texts[i] <> '') then
        Txt := XColumnRef.Texts[i];
      if FShowPercent then
      begin
        if Txt <> '' then
          Txt := Txt + ' ' + ChartFormatNumber(Frac * 100, 0) + '%'
        else
          Txt := ChartFormatNumber(Frac * 100, 0) + '%';
      end;
      if Txt <> '' then
        { Rings are concentric, so any label drawn on a ring lands within a few
          pixels of the next one. The labels go in a column at the plot's right
          edge instead, ordered outside-in, with no leader lines needed. }
        Ctx.Canvas.Text(ChartVec(Ctx.PlotRect[1, 0] - 4,
          CY + (i - (Count - 1) * 0.5) * (Size * 1.35)), Txt, Size,
          Ctx.Theme.TextColor, ctaRight, ctbMiddle);
    end;
  end;

  { The hole is the only place on this shape where a total can live: every ring
    shares the same centre, so one number there reads as the sum of the rings. }
  if (FCenterText <> '') or FShowTotal then
  begin
    if FCenterText <> '' then
      Txt := FCenterText
    else
    begin
      TotalV := 0;
      for i := 0 to Rows - 1 do
        if HasSample(i) then
          TotalV := TotalV + YValue(i);
      Txt := ChartFormatNumber(TotalV, 0);
    end;
    { The hole closes on the innermost ring, so a long word has to give way: The size
      is capped by the chord the hole can hold. }
    HoleR := HubR + Step - Thick;
    TxtSize := Math.Min(Ctx.Theme.FontSize * 1.15,
      HoleR * 1.7 / Math.Max(1.0, Length(Txt) * 0.62));
    if TxtSize < 4 then
      TxtSize := 4;
    Ctx.Canvas.Text(ChartVec(CX, CY), Txt, TxtSize,
      Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
  end;

  SetLength(Band, 0);
end;

initialization
  RegisterChartSeries('gauge', TChartGaugeSeries);
  RegisterChartSeries('progress', TChartProgressRingSeries);
  RegisterChartSeries('pie', TChartPieSeries);

end.
