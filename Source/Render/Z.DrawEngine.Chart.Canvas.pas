{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Canvas                                                * }
{ * Coordinate-mode aware drawing adapter with software clipping.             * }
{ *                                                                           * }
{ * All coordinates are expressed in the active mode's units:                 * }
{ *   ccmScreen -> screen pixels                                               * }
{ *   ccmScene  -> scene (world) units, so the chart pans/zooms with the       * }
{ *                camera exactly like any other scene object.                 * }
{ *                                                                           * }
{ * TDrawEngine has no clip stack, therefore every primitive is clipped here   * }
{ * before it is queued. Lines use Liang-Barsky, polygons use                  * }
{ * Sutherland-Hodgman; text and markers are rejected when fully outside.      * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Canvas;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base;

type
  TChartPolylineRuns = array of TArrayVec2;

  TChartCanvas = class(TCore_Object_Intermediate)
  private
    FEngine: TDrawEngine;
    FMode: TChartCoordMode;
    FClipStack: array of TRectV2;
    FHasClip: Boolean;
    FClipRect: TRectV2;
    FLineWidthScale: Double;
    function GetClipRect: TRectV2;
    function GetClipCount: Integer;
  protected
    procedure AppendPoint(var Run: TArrayVec2; const P: TVec2);
    procedure FlushRun(var Run: TArrayVec2; var Runs: TChartPolylineRuns);
  public
    constructor Create(const AEngine: TDrawEngine; const AMode: TChartCoordMode); virtual;

    property Engine: TDrawEngine read FEngine;
    property Mode: TChartCoordMode read FMode;
    property HasClip: Boolean read FHasClip;
    property ClipRect: TRectV2 read GetClipRect;
    property ClipCount: Integer read GetClipCount;

    { Stroke widths are multiplied by this factor before being queued. It lets
      a chart keep readable hairlines when it lives in a zoomed scene. }
    property LineWidthScale: Double read FLineWidthScale write FLineWidthScale;

    procedure SetClip(const R: TRectV2);
    procedure ResetClip;
    procedure PushClip(const R: TRectV2);
    procedure PopClip;

    { Clipping primitives. ClipLine modifies its arguments in place and returns
      False when the segment is entirely outside the clip rectangle. }
    function ClipLine(var P1, P2: TVec2): Boolean;
    function ClipPolygon(const Src: TArrayVec2): TArrayVec2;
    function ClipPolyline(const Src: TArrayVec2): TChartPolylineRuns;
    function IsVisiblePoint(const P: TVec2): Boolean;
    function IsVisibleRect(const R: TRectV2): Boolean;

    { Primitives }
    procedure Line(const P1, P2: TVec2; const Color: TDEColor; const Width: Double);
    { Dashed stroke, clipped as one segment first and then split into dashes.
      Lengths are expressed in the active coordinate mode's units. }
    procedure DashedLine(const P1, P2: TVec2; const Color: TDEColor;
      const Width, DashLength, GapLength: Double);
    procedure Polyline(const Points: TArrayVec2; const Color: TDEColor;
      const Width: Double; const Closed: Boolean);
    procedure SmoothPolyline(const Points: TArrayVec2; const Color: TDEColor;
      const Width: Double; const Closed: Boolean);
    procedure FillPolygon(const Points: TArrayVec2; const Color: TDEColor);
    procedure Rectangle(const R: TRectV2; const Color: TDEColor; const Width: Double);
    procedure FillRectangle(const R: TRectV2; const Color: TDEColor);
    procedure Circle(const Centre: TVec2; const RadiusX, RadiusY: Double;
      const Color: TDEColor; const Width: Double; const Filled: Boolean;
      const Segments: Integer = 32);
    procedure Marker(const P: TVec2; const Style: TChartMarkerStyle;
      const Size: Double; const FillColor, BorderColor: TDEColor;
      const BorderWidth: Double);

    { Text }
    function TextSize(const Text: SystemString; const Size: Double): TVec2;
    function TextRect(const P: TVec2; const Text: SystemString; const Size: Double;
      const HAlign: TChartTextAlign; const VAlign: TChartTextBaseline): TRectV2;
    procedure Text(const P: TVec2; const Text_: SystemString; const Size: Double;
      const Color: TDEColor; const HAlign: TChartTextAlign;
      const VAlign: TChartTextBaseline); overload;
    procedure Text(const R: TRectV2; const Text_: SystemString; const Size: Double;
      const Color: TDEColor; const Center: Boolean); overload;
    procedure TextRotated(const P: TVec2; const Text_: SystemString; const Size: Double;
      const Color: TDEColor; const AngleDegrees: Double);

    { Transforms used by callers that need mode-independent pixel offsets. }
    function PointOffset(const P: TVec2): TVec2;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ Construction and clip stack                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartCanvas.Create(const AEngine: TDrawEngine; const AMode: TChartCoordMode);
begin
  inherited Create;
  FEngine := AEngine;
  FMode := AMode;
  FHasClip := False;
  FClipRect := ChartRect(0, 0, 0, 0);
  FLineWidthScale := 1.0;
end;

function TChartCanvas.GetClipRect: TRectV2;
begin
  Result := FClipRect;
end;

function TChartCanvas.GetClipCount: Integer;
begin
  Result := Length(FClipStack);
end;

procedure TChartCanvas.SetClip(const R: TRectV2);
begin
  FClipRect := R;
  FClipRect := ChartRect(Math.Min(R[0, 0], R[1, 0]), Math.Min(R[0, 1], R[1, 1]),
    Math.Max(R[0, 0], R[1, 0]), Math.Max(R[0, 1], R[1, 1]));
  FHasClip := not ChartRectIsEmpty(FClipRect);
end;

procedure TChartCanvas.ResetClip;
begin
  FHasClip := False;
  FClipRect := ChartRect(0, 0, 0, 0);
end;

procedure TChartCanvas.PushClip(const R: TRectV2);
var
  N: Integer;
begin
  { Absolute clip, not an intersection: callers use this to widen the clip
    from the plot area to the chart area while painting axis labels. }
  SetClip(R);
  N := Length(FClipStack);
  SetLength(FClipStack, N + 1);
  FClipStack[N] := FClipRect;
end;

procedure TChartCanvas.PopClip;
var
  N: Integer;
begin
  N := Length(FClipStack);
  if N = 0 then
    Exit;
  FClipRect := FClipStack[N - 1];
  SetLength(FClipStack, N - 1);
  FHasClip := not ChartRectIsEmpty(FClipRect);
end;

{ ---------------------------------------------------------------------------- }
{ Clipping                                                                     }
{ ---------------------------------------------------------------------------- }

function TChartCanvas.ClipLine(var P1, P2: TVec2): Boolean;
var
  T0, T1, DX, DY, P, Q, R: Double;

  function ClipTest(const Denom, Numer: Double): Boolean;
  var
    T: Double;
  begin
    if Abs(Denom) < ChartEpsilon then
      Exit(Numer >= 0);
    T := Numer / Denom;
    { Liang-Barsky: for a negative denominator the parameter is an upper
      bound, for a positive denominator it is a lower bound. }
    if Denom < 0 then
    begin
      if T > T1 then
        Exit(False);
      if T > T0 then
        T0 := T;
    end
    else
    begin
      if T < T0 then
        Exit(False);
      if T < T1 then
        T1 := T;
    end;
    Result := True;
  end;

var
  X1, Y1, X2, Y2: Double;
begin
  if not FHasClip then
    Exit(True);

  X1 := P1[0];
  Y1 := P1[1];
  X2 := P2[0];
  Y2 := P2[1];
  DX := X2 - X1;
  DY := Y2 - Y1;
  T0 := 0.0;
  T1 := 1.0;

  { left, right, top, bottom }
  P := -DX; Q := X1 - FClipRect[0, 0];
  if not ClipTest(P, Q) then
    Exit(False);
  P := DX; Q := FClipRect[1, 0] - X1;
  if not ClipTest(P, Q) then
    Exit(False);
  P := -DY; Q := Y1 - FClipRect[0, 1];
  if not ClipTest(P, Q) then
    Exit(False);
  P := DY; Q := FClipRect[1, 1] - Y1;
  if not ClipTest(P, Q) then
    Exit(False);

  if T1 < T0 then
    Exit(False);

  if T0 > 0 then
  begin
    P1[0] := X1 + T0 * DX;
    P1[1] := Y1 + T0 * DY;
  end;
  if T1 < 1 then
  begin
    P2[0] := X1 + T1 * DX;
    P2[1] := Y1 + T1 * DY;
  end;
  Result := True;
end;

function TChartCanvas.ClipPolygon(const Src: TArrayVec2): TArrayVec2;
var
  InPts, OutPts: TArrayVec2;
  i, J, N: Integer;
  A, B, P: TVec2;
  Edge: Integer;

  function Inside(const P_: TVec2; const EdgeIndex: Integer): Boolean;
  begin
    case EdgeIndex of
      0: Result := P_[0] >= FClipRect[0, 0];
      1: Result := P_[0] <= FClipRect[1, 0];
      2: Result := P_[1] >= FClipRect[0, 1];
    else
      Result := P_[1] <= FClipRect[1, 1];
    end;
  end;

  function Intersect(const A_, B_: TVec2; const EdgeIndex: Integer): TVec2;
  var
    T, X, Y: Double;
  begin
    case EdgeIndex of
      0, 1:
        begin
          if EdgeIndex = 0 then
            X := FClipRect[0, 0]
          else
            X := FClipRect[1, 0];
          if Abs(B_[0] - A_[0]) < ChartEpsilon then
            T := 0
          else
            T := (X - A_[0]) / (B_[0] - A_[0]);
          Y := A_[1] + T * (B_[1] - A_[1]);
        end;
    else
      begin
        if EdgeIndex = 2 then
          Y := FClipRect[0, 1]
        else
          Y := FClipRect[1, 1];
        if Abs(B_[1] - A_[1]) < ChartEpsilon then
          T := 0
        else
          T := (Y - A_[1]) / (B_[1] - A_[1]);
        X := A_[0] + T * (B_[0] - A_[0]);
      end;
    end;
    Result[0] := X;
    Result[1] := Y;
  end;

begin
  if not FHasClip then
    Exit(Src);
  if Length(Src) < 3 then
    Exit(nil);

  InPts := Copy(Src, 0, Length(Src));
  for Edge := 0 to 3 do
  begin
    if Length(InPts) = 0 then
      Break;
    N := Length(InPts);
    SetLength(OutPts, 0);
    for i := 0 to N - 1 do
    begin
      J := (i + 1) mod N;
      A := InPts[i];
      B := InPts[J];
      if Inside(B, Edge) then
      begin
        if not Inside(A, Edge) then
        begin
          P := Intersect(A, B, Edge);
          SetLength(OutPts, Length(OutPts) + 1);
          OutPts[High(OutPts)] := P;
        end;
        SetLength(OutPts, Length(OutPts) + 1);
        OutPts[High(OutPts)] := B;
      end
      else if Inside(A, Edge) then
      begin
        P := Intersect(A, B, Edge);
        SetLength(OutPts, Length(OutPts) + 1);
        OutPts[High(OutPts)] := P;
      end;
    end;
    InPts := OutPts;
  end;
  Result := InPts;
end;

procedure TChartCanvas.AppendPoint(var Run: TArrayVec2; const P: TVec2);
var
  N: Integer;
begin
  N := Length(Run);
  if (N > 0) and (Abs(Run[N - 1, 0] - P[0]) < 1.0E-4) and
    (Abs(Run[N - 1, 1] - P[1]) < 1.0E-4) then
    Exit;
  SetLength(Run, N + 1);
  Run[N] := P;
end;

procedure TChartCanvas.FlushRun(var Run: TArrayVec2; var Runs: TChartPolylineRuns);
var
  N: Integer;
begin
  N := Length(Run);
  if N >= 2 then
  begin
    SetLength(Runs, Length(Runs) + 1);
    Runs[High(Runs)] := Run;
  end;
  SetLength(Run, 0);
end;

function TChartCanvas.ClipPolyline(const Src: TArrayVec2): TChartPolylineRuns;
var
  i: Integer;
  A, B: TVec2;
  Run: TArrayVec2;
  Visible: Boolean;
begin
  SetLength(Result, 0);
  SetLength(Run, 0);
  if Length(Src) = 0 then
    Exit;

  if not FHasClip then
  begin
    SetLength(Result, 1);
    Result[0] := Copy(Src, 0, Length(Src));
    Exit;
  end;

  if Length(Src) = 1 then
  begin
    if IsVisiblePoint(Src[0]) then
    begin
      SetLength(Result, 1);
      SetLength(Result[0], 1);
      Result[0][0] := Src[0];
    end;
    Exit;
  end;

  for i := 0 to Length(Src) - 2 do
  begin
    A := Src[i];
    B := Src[i + 1];
    Visible := ClipLine(A, B);
    if Visible then
    begin
      AppendPoint(Run, A);
      AppendPoint(Run, B);
    end
    else
      FlushRun(Run, Result);
  end;
  FlushRun(Run, Result);
end;

function TChartCanvas.IsVisiblePoint(const P: TVec2): Boolean;
begin
  if not FHasClip then
    Exit(True);
  Result := ChartPointInRect(P, FClipRect);
end;

function TChartCanvas.IsVisibleRect(const R: TRectV2): Boolean;
begin
  if not FHasClip then
    Exit(True);
  Result := not ChartRectIsEmpty(ChartRectIntersect(R, FClipRect));
end;

{ ---------------------------------------------------------------------------- }
{ Primitives                                                                   }
{ ---------------------------------------------------------------------------- }

procedure TChartCanvas.Line(const P1, P2: TVec2; const Color: TDEColor; const Width: Double);
var
  A, B: TVec2;
begin
  if not FHasClip then
  begin
    if FMode = ccmScene then
      FEngine.DrawLineInScene(P1, P2, Color, Width * FLineWidthScale)
    else
      FEngine.DrawLine(P1, P2, Color, Width * FLineWidthScale);
    Exit;
  end;

  A := P1;
  B := P2;
  if not ClipLine(A, B) then
    Exit;
  if (Abs(A[0] - B[0]) < 1.0E-4) and (Abs(A[1] - B[1]) < 1.0E-4) then
    Exit;

  if FMode = ccmScene then
    FEngine.DrawLineInScene(A, B, Color, Width * FLineWidthScale)
  else
    FEngine.DrawLine(A, B, Color, Width * FLineWidthScale);
end;

procedure TChartCanvas.DashedLine(const P1, P2: TVec2; const Color: TDEColor;
  const Width, DashLength, GapLength: Double);
var
  A, B, Dir, P: TVec2;
  Total, T, D, G, Len: Double;
begin
  if (DashLength <= 0) or (GapLength < 0) then
    Exit;

  A := P1;
  B := P2;
  if FHasClip and (not ClipLine(A, B)) then
    Exit;

  Dir := ChartVec(B[0] - A[0], B[1] - A[1]);
  Total := Sqrt(Dir[0] * Dir[0] + Dir[1] * Dir[1]);
  if Total < 1.0E-4 then
    Exit;
  Dir := ChartVec(Dir[0] / Total, Dir[1] / Total);

  D := DashLength;
  G := GapLength;
  T := 0;
  while T < Total do
  begin
    Len := Math.Min(D, Total - T);
    P := ChartVec(A[0] + Dir[0] * T, A[1] + Dir[1] * T);
    Line(P, ChartVec(A[0] + Dir[0] * (T + Len), A[1] + Dir[1] * (T + Len)),
      Color, Width);
    T := T + Len + G;
  end;
end;

procedure TChartCanvas.Polyline(const Points: TArrayVec2; const Color: TDEColor;
  const Width: Double; const Closed: Boolean);
var
  Runs: TChartPolylineRuns;
  i: Integer;
  Pts: TArrayVec2;
begin
  if Length(Points) < 2 then
    Exit;

  if Closed then
  begin
    SetLength(Pts, Length(Points) + 1);
    for i := 0 to Length(Points) - 1 do
      Pts[i] := Points[i];
    Pts[High(Pts)] := Points[0];
    Runs := ClipPolyline(Pts);
  end
  else
    Runs := ClipPolyline(Points);

  for i := 0 to High(Runs) do
    if Length(Runs[i]) >= 2 then
    begin
      if FMode = ccmScene then
        FEngine.DrawArrayLineInScene(Runs[i], False, Color, Width * FLineWidthScale)
      else
        FEngine.DrawArrayLine(Runs[i], False, Color, Width * FLineWidthScale);
      SetLength(Runs[i], 0);
    end;
  SetLength(Runs, 0);
  SetLength(Pts, 0);
end;

procedure TChartCanvas.SmoothPolyline(const Points: TArrayVec2; const Color: TDEColor;
  const Width: Double; const Closed: Boolean);
var
  Runs: TChartPolylineRuns;
  i: Integer;
  Pts: TArrayVec2;
begin
  if Length(Points) < 3 then
  begin
    Polyline(Points, Color, Width, Closed);
    Exit;
  end;

  if Closed then
  begin
    SetLength(Pts, Length(Points) + 1);
    for i := 0 to Length(Points) - 1 do
      Pts[i] := Points[i];
    Pts[High(Pts)] := Points[0];
    Runs := ClipPolyline(Pts);
  end
  else
    Runs := ClipPolyline(Points);

  for i := 0 to High(Runs) do
    if Length(Runs[i]) >= 2 then
    begin
      if FMode = ccmScene then
        FEngine.DrawOutSideSmoothArrayLineInScene(False, Runs[i], False, Color,
          Width * FLineWidthScale)
      else
        FEngine.DrawOutSideSmoothArrayLine(False, Runs[i], False, Color,
          Width * FLineWidthScale);
      SetLength(Runs[i], 0);
    end;
  SetLength(Runs, 0);
  SetLength(Pts, 0);
end;

procedure TChartCanvas.FillPolygon(const Points: TArrayVec2; const Color: TDEColor);
var
  Pts: TArrayVec2;
  I, N: Integer;
  SignedArea: Double;
  Tmp: TVec2;
begin
  Pts := ClipPolygon(Points);
  N := Length(Pts);
  if N < 3 then
    Exit;

  { The raster polygon filler consumes one winding order only, so a ring built
    from a negative-valued area (baseline above the data) would disappear while
    the same ring fills in the hardware backend. Normalise every ring to the
    clockwise order used by the raster path before handing it to either engine.
    The signed area is positive for clockwise rings in the screen's Y-down
    coordinate system. }
  SignedArea := 0;
  for I := 0 to N - 1 do
    SignedArea := SignedArea + Pts[I, 0] * Pts[(I + 1) mod N, 1] -
      Pts[(I + 1) mod N, 0] * Pts[I, 1];
  if SignedArea < 0 then
    for I := 0 to (N div 2) - 1 do
    begin
      Tmp := Pts[I];
      Pts[I] := Pts[N - 1 - I];
      Pts[N - 1 - I] := Tmp;
    end;

  if FMode = ccmScene then
    FEngine.FillPolygonInScene(Pts, Color)
  else
    FEngine.FillPolygon(Pts, Color);
  SetLength(Pts, 0);
end;

procedure TChartCanvas.Rectangle(const R: TRectV2; const Color: TDEColor; const Width: Double);
var
  P1, P2, P3, P4: TVec2;
begin
  P1 := ChartVec(R[0, 0], R[0, 1]);
  P2 := ChartVec(R[1, 0], R[0, 1]);
  P3 := ChartVec(R[1, 0], R[1, 1]);
  P4 := ChartVec(R[0, 0], R[1, 1]);
  Line(P1, P2, Color, Width);
  Line(P2, P3, Color, Width);
  Line(P3, P4, Color, Width);
  Line(P4, P1, Color, Width);
end;

procedure TChartCanvas.FillRectangle(const R: TRectV2; const Color: TDEColor);
var
  Pts: TArrayVec2;
begin
  if not FHasClip then
  begin
    if FMode = ccmScene then
      FEngine.FillBoxInScene(R, Color)
    else
      FEngine.FillBox(R, Color);
    Exit;
  end;

  SetLength(Pts, 4);
  Pts[0] := ChartVec(R[0, 0], R[0, 1]);
  Pts[1] := ChartVec(R[1, 0], R[0, 1]);
  Pts[2] := ChartVec(R[1, 0], R[1, 1]);
  Pts[3] := ChartVec(R[0, 0], R[1, 1]);
  FillPolygon(Pts, Color);
  SetLength(Pts, 0);
end;

procedure TChartCanvas.Circle(const Centre: TVec2; const RadiusX, RadiusY: Double;
  const Color: TDEColor; const Width: Double; const Filled: Boolean;
  const Segments: Integer);
var
  Pts: TArrayVec2;
  i, N: Integer;
  A: Double;
begin
  if (RadiusX <= 0) or (RadiusY <= 0) then
    Exit;
  N := Math.Max(8, Segments);
  SetLength(Pts, N);
  for i := 0 to N - 1 do
  begin
    A := 2 * Pi * i / N;
    Pts[i][0] := Centre[0] + Cos(A) * RadiusX;
    Pts[i][1] := Centre[1] + Sin(A) * RadiusY;
  end;
  if Filled then
    FillPolygon(Pts, Color)
  else
    Polyline(Pts, Color, Width, True);
  SetLength(Pts, 0);
end;

procedure TChartCanvas.Marker(const P: TVec2; const Style: TChartMarkerStyle;
  const Size: Double; const FillColor, BorderColor: TDEColor;
  const BorderWidth: Double);
var
  Pts: TArrayVec2;
  R: TRectV2;
  i, N: Integer;
  A, R1, R2, Rad: Double;
begin
  if (Style = cmsNone) or (Size <= 0) then
    Exit;
  if not IsVisibleRect(ChartRect(P[0] - Size - BorderWidth, P[1] - Size - BorderWidth,
    P[0] + Size + BorderWidth, P[1] + Size + BorderWidth)) then
    Exit;

  case Style of
    cmsCircle:
      begin
        if BorderWidth > 0 then
          Circle(P, Size + BorderWidth, Size + BorderWidth, BorderColor, BorderWidth, True, 24);
        Circle(P, Size, Size, FillColor, 0, True, 24);
      end;
    cmsSquare:
      begin
        R := ChartRect(P[0] - Size, P[1] - Size, P[0] + Size, P[1] + Size);
        if BorderWidth > 0 then
          FillRectangle(ChartRectInflate(R, BorderWidth), BorderColor);
        FillRectangle(R, FillColor);
      end;
    cmsDiamond:
      begin
        SetLength(Pts, 4);
        Pts[0] := ChartVec(P[0], P[1] - Size);
        Pts[1] := ChartVec(P[0] + Size, P[1]);
        Pts[2] := ChartVec(P[0], P[1] + Size);
        Pts[3] := ChartVec(P[0] - Size, P[1]);
        if BorderWidth > 0 then
        begin
          { Draw the border as four clipped segments; polygon inflation would
            distort the diamond shape for large border widths. }
          Line(Pts[0], Pts[1], BorderColor, BorderWidth);
          Line(Pts[1], Pts[2], BorderColor, BorderWidth);
          Line(Pts[2], Pts[3], BorderColor, BorderWidth);
          Line(Pts[3], Pts[0], BorderColor, BorderWidth);
        end;
        FillPolygon(Pts, FillColor);
        SetLength(Pts, 0);
      end;
    cmsTriangleUp, cmsTriangleDown:
      begin
        SetLength(Pts, 3);
        if Style = cmsTriangleUp then
        begin
          Pts[0] := ChartVec(P[0], P[1] - Size);
          Pts[1] := ChartVec(P[0] + Size * 0.9, P[1] + Size * 0.65);
          Pts[2] := ChartVec(P[0] - Size * 0.9, P[1] + Size * 0.65);
        end
        else
        begin
          Pts[0] := ChartVec(P[0], P[1] + Size);
          Pts[1] := ChartVec(P[0] + Size * 0.9, P[1] - Size * 0.65);
          Pts[2] := ChartVec(P[0] - Size * 0.9, P[1] - Size * 0.65);
        end;
        FillPolygon(Pts, FillColor);
        if BorderWidth > 0 then
          Polyline(Pts, BorderColor, BorderWidth, True);
        SetLength(Pts, 0);
      end;
    cmsCross:
      begin
        Line(ChartVec(P[0] - Size, P[1] - Size), ChartVec(P[0] + Size, P[1] + Size),
          FillColor, BorderWidth);
        Line(ChartVec(P[0] - Size, P[1] + Size), ChartVec(P[0] + Size, P[1] - Size),
          FillColor, BorderWidth);
      end;
    cmsPlus:
      begin
        Line(ChartVec(P[0] - Size, P[1]), ChartVec(P[0] + Size, P[1]), FillColor, BorderWidth);
        Line(ChartVec(P[0], P[1] - Size), ChartVec(P[0], P[1] + Size), FillColor, BorderWidth);
      end;
    cmsStar:
      begin
        N := 10;
        SetLength(Pts, N);
        R1 := Size;
        R2 := Size * 0.45;
        for i := 0 to N - 1 do
        begin
          A := -Pi / 2 + 2 * Pi * i / N;
          if i mod 2 = 0 then
            Rad := R1
          else
            Rad := R2;
          Pts[i][0] := P[0] + Cos(A) * Rad;
          Pts[i][1] := P[1] + Sin(A) * Rad;
        end;
        FillPolygon(Pts, FillColor);
        SetLength(Pts, 0);
      end;
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Text                                                                         }
{ ---------------------------------------------------------------------------- }

function TChartCanvas.TextSize(const Text: SystemString; const Size: Double): TVec2;
begin
  Result := FEngine.GetTextSize(Text, Size);
end;

function TChartCanvas.TextRect(const P: TVec2; const Text: SystemString; const Size: Double;
  const HAlign: TChartTextAlign; const VAlign: TChartTextBaseline): TRectV2;
var
  S: TVec2;
  X, Y: Double;
begin
  S := TextSize(Text, Size);
  case HAlign of
    ctaLeft: X := P[0];
    ctaCenter: X := P[0] - S[0] * 0.5;
  else
    X := P[0] - S[0];
  end;
  case VAlign of
    ctbTop: Y := P[1];
    ctbMiddle: Y := P[1] - S[1] * 0.5;
  else
    Y := P[1] - S[1];
  end;
  Result := ChartRect(X, Y, X + S[0], Y + S[1]);
end;

procedure TChartCanvas.Text(const P: TVec2; const Text_: SystemString; const Size: Double;
  const Color: TDEColor; const HAlign: TChartTextAlign; const VAlign: TChartTextBaseline);
var
  R: TRectV2;
begin
  R := TextRect(P, Text_, Size, HAlign, VAlign);
  if not IsVisibleRect(R) then
    Exit;
  if FMode = ccmScene then
    FEngine.DrawTextInScene(Text_, Size, R, Color, False)
  else
    FEngine.DrawText(Text_, Size, R, Color, False);
end;

procedure TChartCanvas.Text(const R: TRectV2; const Text_: SystemString; const Size: Double;
  const Color: TDEColor; const Center: Boolean);
begin
  if not IsVisibleRect(R) then
    Exit;
  if FMode = ccmScene then
    FEngine.DrawTextInScene(Text_, Size, R, Color, Center)
  else
    FEngine.DrawText(Text_, Size, R, Color, Center);
end;

procedure TChartCanvas.TextRotated(const P: TVec2; const Text_: SystemString; const Size: Double;
  const Color: TDEColor; const AngleDegrees: Double);
var
  S: TVec2;
  R: TRectV2;
begin
  S := TextSize(Text_, Size);
  R := ChartRect(P[0] - S[0] * 0.5, P[1] - S[1] * 0.5, P[0] + S[0] * 0.5, P[1] + S[1] * 0.5);
  if not IsVisibleRect(ChartRectInflate(R, Math.Max(S[0], S[1]) * 0.5)) then
    Exit;
  { TDrawEngine expects the rotation angle in degrees (verified empirically:
    passing Pi/2 keeps the text horizontal, passing 90 rotates it). }
  if FMode = ccmScene then
    FEngine.DrawTextInScene(Text_, Size, R, Color, True, ChartVec(0.5, 0.5), AngleDegrees)
  else
    FEngine.DrawText(Text_, Size, R, Color, True, ChartVec(0.5, 0.5), AngleDegrees);
end;

function TChartCanvas.PointOffset(const P: TVec2): TVec2;
begin
  Result := P;
end;

end.

