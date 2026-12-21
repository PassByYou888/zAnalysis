{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Depth3D                                              * }
{ * Shared helpers for the depth-coded series families.                       * }
{ *                                                                           * }
{ * Every "3D" chart in this library is an axonometric drawing, not a camera   * }
{ * render: a second data dimension is mapped to a fixed screen offset so the  * }
{ * whole chart stays inside the plot rectangle and remains readable at small  * }
{ * sizes. This unit owns the three pieces every such series needs:            * }
{ *                                                                           * }
{ *   TChartDepthFrame  screen offset for one depth step                       * }
{ *   TChartGridAxis    distinct values of a grid column plus their labels     * }
{ *   ChartDrawPrism      front face + top face + side face of a solid         * }
{ *                                                                           * }
{ * The grid axis is shared by bars3d, surface3d, mesh3d, contour3d, ridge3d,  * }
{ * cloud3d, voxel3d and waterfall3d; all of them read rows of the form        * }
{ * (x, z, value) and reshape them into a matrix.                              * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Depth3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Space, Z.DrawEngine.Chart.Scene;

type
  { One depth axis of an axonometric chart. Dx is the screen X travel and Dy
    the screen Y travel (positive = upward) between ZMin and ZMax. }
  TChartDepthFrame = record
    Dx: Double;
    Dy: Double;
    ZMin: Double;
    ZMax: Double;
    procedure Setup(const ADepthX, ADepthY, AZMin, AZMax: Double);
    function Span: Double;
    { Screen offset for a depth value; the distance is clamped to the frame so
      a series cannot paint outside the reserved depth band. }
    function OffsetAt(const Z: Double): TVec2;
    { Screen offset for a grid index; count=1 keeps the offset at zero. }
    function OffsetIndex(const Index, Count: Integer): TVec2;
    function Normalized(const Z: Double): Double;
  end;

  { Distinct column values of a grid axis, in drawing order. Numeric columns
    sort ascending, text columns keep their first appearance. }
  TChartGridAxis = record
    Values: array of Double;
    Texts: TChartStringArray;
    Count: Integer;
  end;

procedure ChartGridAxisClear(var A: TChartGridAxis);
{ Builds the axis from Col. Labels is a '|' separated override list; an empty
  string keeps the column's own text (or the formatted value). }
procedure ChartGridAxisBuild(const Col: TChartColumn; const Rows: Integer;
  const Labels: SystemString; out A: TChartGridAxis);
function ChartGridAxisIndex(const A: TChartGridAxis; const V: Double): Integer;
function ChartGridAxisIndexText(const A: TChartGridAxis; const Txt: SystemString): Integer;
function ChartGridAxisText(const A: TChartGridAxis; const Index: Integer): SystemString;

{ World maxima that keep a projected depth band inside the plot rect. Both
  return 1 when the depth budget does not fit, which is the plain 0..1 world.
  Every projected family calls these instead of carrying its own copy.
  Enabled=False is the opt-out: the caller then gets the plain 0..1 world and
  the depth band eats into the plot the way the first projected builds did. }
function ChartProjDepthFitX(const PL: TRectV2; const DX: Double;
  const Enabled: Boolean = True): Double;
function ChartProjDepthFitY(const PL: TRectV2; const DY: Double;
  const Enabled: Boolean = True): Double;

{ One world-space face on the shared scene painter. The outward direction is a
  hint, not a measurement: the normal of the first three vertices decides the
  current winding and the order is reversed when it disagrees, so callers never
  have to reason about clockwise versus counter-clockwise. Shared by the disc
  family and by the projected cylinders, which build their walls the same way. }
procedure ChartDiscProjFace(const Sc: TChartScene; const Pts: array of TVec3;
  const Outward: TVec3; const Fill, Stroke: TDEColor; const Width: Double);
{ One point on a circle in the XZ plane at height Y. }
function ChartDiscPoint(const Cx, Cz, Radius, AngleRad, Y: Double): TVec3;

type
  { Reshapes (x, z, value) rows into a matrix. Both axis columns may be numeric
    or textual; the matrix index is z * XCount + x. }
  TChartGridData = class(TCore_Object_Intermediate)
  private
    FValues: array of Double;
    FHas: array of Boolean;
    FXCount: Integer;
    FZCount: Integer;
    function GetIndex(const X, Z: Integer): Integer;
  public
    XAxis: TChartGridAxis;
    ZAxis: TChartGridAxis;
    procedure Build(const Data: TChartDataTable; const XCol, ZCol, YCol: TChartColumn;
      const Rows: Integer; const XLabels, ZLabels: SystemString);
    function IsEmpty: Boolean;
    function Value(const X, Z: Integer): Double;
    function HasValue(const X, Z: Integer): Boolean;
    function MaxValue: Double;
    function MinValue: Double;
    property XCount: Integer read FXCount;
    property ZCount: Integer read FZCount;
  end;

  { Base class for series that reshape (x, z, value) rows. It owns the common
    parameters (zcolumn, depthx, depthy, xlabels, zlabels, showframe,
    showlabels) and the pixel mapping, so the concrete solids only differ in
    what they draw per cell or per ridge. }
  TChartGrid3DSeries = class(TChartSeries)
  private
    FZColumn: SystemString;
    FZLabels: SystemString;
    FXLabels: SystemString;
    FShowFrame: Boolean;
    FShowLabels: Boolean;
    FDepthX: Double;
    FDepthY: Double;
    { False keeps the plain 0..1 world of the first projected builds: the depth
      band then eats into the plot instead of being fitted inside it. }
    FDepthFit: Boolean;
    FDepth: TChartDepthFrame;
    procedure SetZColumn(const Value: SystemString);
  protected
    FZCol: TChartColumn;
    FGrid: TChartGridData;
    function GetXCount: Integer;
    function GetZCount: Integer;
    { World maxima for the axonometric frame. Concrete grids call these instead
      of the free helpers so the depthfit opt-out applies to the whole family. }
    function DepthFitX(const R: TRectV2): Double;
    function DepthFitY(const R: TRectV2): Double;
    { One depth label lane lives right of the far plane. It is reserved by the
      chart facade, so the plot never runs under the labels. }
    function LabelLaneWidth: Double;
    function XPixel(const Ctx: TChartDrawContext; const Index: Integer): Double;
    function XBandPixels(const Ctx: TChartDrawContext): Double;
    function ZOffset(const Index: Integer): TVec2;
    function ZOffsetValue(const Z: Double): TVec2;
    { Draws the transparent floor frame: front edge, back edge and the two side
      edges, optionally with axis labels. }
    procedure DrawFloor(const Ctx: TChartDrawContext; const YFloor: Double);
    procedure DrawZLabels(const Ctx: TChartDrawContext; const YFloor: Double);
    procedure DrawXLabels(const Ctx: TChartDrawContext; const YFloor: Double);
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    function PlotInsetRight: Double; override;
    { The x captions of a grid are real axis categories, not decorations baked
      into the floor. Publishing them lets the chart facade reserve the label
      band and draw them below the plot, which is where a reader looks for them
      and where a bar can never cover them. }
    function ProvidesCategories(const ADirection: TChartAxisDirection): Boolean; override;
    function ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer; override;
    function ProvidedCategoryText(const ADirection: TChartAxisDirection;
      const Index: Integer): SystemString; override;
    property ZColumn: SystemString read FZColumn write SetZColumn;
    property Grid: TChartGridData read FGrid;
    property Depth: TChartDepthFrame read FDepth;
  end;

{ Reads one optional column from the table; returns nil when the name is empty
  or unknown so callers can keep their fallback behaviour. }
function ChartFindColumn(const Data: TChartDataTable; const Name: SystemString): TChartColumn;
function ChartColumnNumber(const Col: TChartColumn; const Row: Integer;
  const Default: Double): Double;
function ChartColumnText(const Col: TChartColumn; const Row: Integer): SystemString;
{ Splits 'a|b|c' into items, trimming empties. }
procedure ChartSplitBars(const S: SystemString; out Items: TChartStringArray);
function ChartBarsText(const Items: TChartStringArray; const Index: Integer): SystemString;

function ChartQuad(const A, B, C, D: TVec2): TArrayVec2;
{ Fills a quad and optionally strokes it. The winding order is normalised by
  the canvas filler, so callers do not have to care about orientation. }
procedure ChartFillQuad(const Cv: TChartCanvas; const A, B, C, D: TVec2;
  const Fill: TDEColor; const Border: TDEColor; const BorderWidth: Double); overload;
{ Same quad, queued on the shared scene painter instead of painted straight on
  the canvas. Insertion order is preserved for equal depths, so a 3D type that
  keeps drawing back to front keeps its exact current appearance while its
  geometry travels through the base ordering and clip path. }
procedure ChartFillQuad(const Sc: TChartScene; const A, B, C, D: TVec2;
  const Fill: TDEColor; const Border: TDEColor; const BorderWidth: Double); overload;
{ Front rectangle plus the two visible faces of an extruded solid. Off is the
  depth offset of the top face (Dx to the right, Dy upward). }
procedure ChartDrawPrism(const Cv: TChartCanvas; const Front: TRectV2; const Off: TVec2;
  const FrontColor, TopColor, SideColor, BorderColor: TDEColor; const BorderWidth: Double); overload;
{ Prism on the shared scene painter: the two depth faces are queued behind the
  front rectangle by an explicit depth key, which is what the legacy routine
  did by drawing side, top and front in that order. }
procedure ChartDrawPrism(const Sc: TChartScene; const Front: TRectV2; const Off: TVec2;
  const FrontColor, TopColor, SideColor, BorderColor: TDEColor; const BorderWidth: Double); overload;
{ Mixes Low and High by T in [0..1]; both ends may carry their own alpha. }
function ChartColorRamp(const Low, High: TDEColor; const T: Double): TDEColor;

{ Screen-space face and stroke on the shared scene painter. Same arguments as
  the TChartCanvas methods they replace, so a 3D type can move onto the base
  without touching its geometry; each call flushes immediately, which keeps
  the caller's back-to-front order while the faces travel through the base
  queue and clip path. }
function Chart3DFill(const Sc: TChartScene; const Pts: TArrayVec2;
  const Fill: TDEColor): Boolean; overload;
function Chart3DFill(const Sc: TChartScene; const Pts: TArrayVec2;
  const Fill: TDEColor; const Depth: Double): Boolean; overload;
function Chart3DStroke(const Sc: TChartScene; const Pts: TArrayVec2;
  const Color: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
{ Single segment stroke, replacing TChartCanvas.Line. }
function Chart3DLine(const Sc: TChartScene; const A, B: TVec2;
  const Color: TDEColor; const Width: Double): Boolean;
{ Marker and label on the shared scene painter; same argument order as the
  canvas calls they replace. }
function Chart3DMarker(const Sc: TChartScene; const P: TVec2;
  const Style: TChartMarkerStyle; const Size: Double;
  const Fill, Border: TDEColor; const BorderWidth: Double): Boolean;
function Chart3DText(const Sc: TChartScene; const P: TVec2; const S: SystemString;
  const Size: Double; const Color: TDEColor; const HAlign: TChartTextAlign;
  const VAlign: TChartTextBaseline): Boolean;
{ Curved stroke and ellipse, replacing SmoothPolyline and Circle. }
function Chart3DSmoothStroke(const Sc: TChartScene; const Pts: TArrayVec2;
  const Color: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
function Chart3DCircle(const Sc: TChartScene; const Centre: TVec2;
  const RadiusX, RadiusY: Double; const Color: TDEColor;
  const Width: Double; const Filled: Boolean; const Segments: Integer): Boolean;

implementation

{ ---------------------------------------------------------------------------- }
{ Depth frame                                                                  }
{ ---------------------------------------------------------------------------- }

procedure TChartDepthFrame.Setup(const ADepthX, ADepthY, AZMin, AZMax: Double);
begin
  Dx := ADepthX;
  Dy := ADepthY;
  ZMin := AZMin;
  ZMax := AZMax;
  if ZMax <= ZMin then
    ZMax := ZMin + 1;
end;

function TChartDepthFrame.Span: Double;
begin
  Result := ZMax - ZMin;
end;

function TChartDepthFrame.Normalized(const Z: Double): Double;
begin
  Result := EnsureRange((Z - ZMin) / Span, 0.0, 1.0);
end;

function TChartDepthFrame.OffsetAt(const Z: Double): TVec2;
var
  T: Double;
begin
  T := Normalized(Z);
  Result := ChartVec(Dx * T, -Dy * T);
end;

function TChartDepthFrame.OffsetIndex(const Index, Count: Integer): TVec2;
var
  T: Double;
begin
  if Count <= 1 then
    T := 0
  else
    T := EnsureRange(Index / (Count - 1), 0.0, 1.0);
  Result := ChartVec(Dx * T, -Dy * T);
end;

{ ---------------------------------------------------------------------------- }
{ Grid axis                                                                    }
{ ---------------------------------------------------------------------------- }

procedure ChartGridAxisClear(var A: TChartGridAxis);
begin
  SetLength(A.Values, 0);
  SetLength(A.Texts, 0);
  A.Count := 0;
end;

procedure ChartSplitBars(const S: SystemString; out Items: TChartStringArray);
var
  P, StartPos: Integer;
  Part: SystemString;
begin
  SetLength(Items, 0);
  StartPos := 1;
  P := StartPos;
  while P <= Length(S) + 1 do
  begin
    if (P > Length(S)) or (S[P] = '|') then
    begin
      Part := Trim(Copy(S, StartPos, P - StartPos));
      SetLength(Items, Length(Items) + 1);
      Items[High(Items)] := Part;
      StartPos := P + 1;
    end;
    Inc(P);
  end;
  { A trailing separator produces one empty slot; drop it. }
  if (Length(Items) > 0) and (Items[High(Items)] = '') then
    SetLength(Items, Length(Items) - 1);
end;

function ChartBarsText(const Items: TChartStringArray; const Index: Integer): SystemString;
begin
  if (Index >= 0) and (Index < Length(Items)) then
    Result := Items[Index]
  else
    Result := '';
end;

procedure ChartGridAxisBuild(const Col: TChartColumn; const Rows: Integer;
  const Labels: SystemString; out A: TChartGridAxis);
var
  i, j, N: Integer;
  V: Double;
  Txt: SystemString;
  LabelsList: TChartStringArray;
  Inserted: Boolean;
  TmpV: Double;
  TmpS: SystemString;

  function Has(const Value: Double): Boolean;
  var
    k: Integer;
  begin
    for k := 0 to N - 1 do
      if Abs(A.Values[k] - Value) < 1.0E-6 then
        Exit(True);
    Result := False;
  end;

begin
  ChartGridAxisClear(A);
  if (Col = nil) or (Rows <= 0) then
    Exit;

  ChartSplitBars(Labels, LabelsList);
  N := 0;

  if Col.Kind = cckText then
  begin
    { Text columns have no natural order; first appearance wins. }
    for i := 0 to Rows - 1 do
    begin
      Txt := '';
      if Col.HasValue(i) then
        Txt := Col.Texts[i];
      if Txt = '' then
        Continue;
      Inserted := False;
      for j := 0 to N - 1 do
        if A.Texts[j] = Txt then
        begin
          Inserted := True;
          Break;
        end;
      if Inserted then
        Continue;
      SetLength(A.Values, N + 1);
      SetLength(A.Texts, N + 1);
      A.Values[N] := N;
      if Length(LabelsList) > N then
        A.Texts[N] := LabelsList[N]
      else
        A.Texts[N] := Txt;
      Inc(N);
    end;
  end
  else
  begin
    { Numeric columns sort ascending so the depth axis reads like an axis. }
    for i := 0 to Rows - 1 do
    begin
      if not Col.HasValue(i) then
        Continue;
      V := Col.Numbers[i];
      if Has(V) then
        Continue;
      SetLength(A.Values, N + 1);
      SetLength(A.Texts, N + 1);
      A.Values[N] := V;
      A.Texts[N] := ChartFormatNumber(V, 6);
      Inc(N);
    end;

    for i := 1 to N - 1 do
    begin
      V := A.Values[i];
      TmpS := A.Texts[i];
      j := i - 1;
      while (j >= 0) and (A.Values[j] > V) do
      begin
        TmpV := A.Values[j];
        A.Values[j + 1] := TmpV;
        A.Texts[j + 1] := A.Texts[j];
        Dec(j);
      end;
      A.Values[j + 1] := V;
      A.Texts[j + 1] := TmpS;
    end;

    for i := 0 to N - 1 do
      if Length(LabelsList) > i then
        A.Texts[i] := LabelsList[i];
  end;

  A.Count := N;
end;

function ChartGridAxisIndex(const A: TChartGridAxis; const V: Double): Integer;
var
  i: Integer;
begin
  for i := 0 to A.Count - 1 do
    if Abs(A.Values[i] - V) < 1.0E-6 then
      Exit(i);
  Result := -1;
end;

function ChartGridAxisText(const A: TChartGridAxis; const Index: Integer): SystemString;
begin
  if (Index >= 0) and (Index < A.Count) then
    Result := A.Texts[Index]
  else
    Result := '';
end;

function ChartGridAxisIndexText(const A: TChartGridAxis; const Txt: SystemString): Integer;
var
  i: Integer;
begin
  for i := 0 to A.Count - 1 do
    if A.Texts[i] = Txt then
      Exit(i);
  Result := -1;
end;

{ ---------------------------------------------------------------------------- }
{ Grid matrix                                                                  }
{ ---------------------------------------------------------------------------- }

procedure TChartGridData.Build(const Data: TChartDataTable; const XCol, ZCol, YCol: TChartColumn;
  const Rows: Integer; const XLabels, ZLabels: SystemString);
var
  i, X, Z: Integer;
  Tmp: SystemString;
begin
  SetLength(FValues, 0);
  SetLength(FHas, 0);
  FXCount := 0;
  FZCount := 0;

  if (Data = nil) or (XCol = nil) or (ZCol = nil) or (YCol = nil) or (Rows <= 0) then
    Exit;

  ChartGridAxisBuild(XCol, Rows, XLabels, XAxis);
  ChartGridAxisBuild(ZCol, Rows, ZLabels, ZAxis);
  FXCount := XAxis.Count;
  FZCount := ZAxis.Count;
  if (FXCount = 0) or (FZCount = 0) then
    Exit;

  SetLength(FValues, FXCount * FZCount);
  SetLength(FHas, FXCount * FZCount);
  for i := 0 to (FXCount * FZCount) - 1 do
    FHas[i] := False;

  for i := 0 to Rows - 1 do
  begin
    if XCol.Kind = cckText then
    begin
      Tmp := ChartColumnText(XCol, i);
      X := ChartGridAxisIndexText(XAxis, Tmp);
    end
    else
      X := ChartGridAxisIndex(XAxis, ChartColumnNumber(XCol, i, 0));

    if ZCol.Kind = cckText then
    begin
      Tmp := ChartColumnText(ZCol, i);
      Z := ChartGridAxisIndexText(ZAxis, Tmp);
    end
    else
      Z := ChartGridAxisIndex(ZAxis, ChartColumnNumber(ZCol, i, 0));

    if (X < 0) or (Z < 0) then
      Continue;
    FValues[Z * FXCount + X] := ChartColumnNumber(YCol, i, 0);
    FHas[Z * FXCount + X] := True;
  end;
end;

function TChartGridData.GetIndex(const X, Z: Integer): Integer;
begin
  Result := Z * FXCount + X;
end;

function TChartGridData.IsEmpty: Boolean;
begin
  Result := (FXCount <= 0) or (FZCount <= 0);
end;

function TChartGridData.Value(const X, Z: Integer): Double;
var
  Idx: Integer;
begin
  Idx := GetIndex(X, Z);
  if (Idx >= 0) and (Idx < Length(FValues)) then
    Result := FValues[Idx]
  else
    Result := 0;
end;

function TChartGridData.HasValue(const X, Z: Integer): Boolean;
var
  Idx: Integer;
begin
  Idx := GetIndex(X, Z);
  Result := (Idx >= 0) and (Idx < Length(FHas)) and FHas[Idx];
end;

function TChartGridData.MaxValue: Double;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FValues) do
    if FHas[i] and ((i = 0) or (FValues[i] > Result)) then
      Result := FValues[i];
end;

function TChartGridData.MinValue: Double;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(FValues) do
    if FHas[i] and (FValues[i] < Result) then
      Result := FValues[i];
end;


{ ---------------------------------------------------------------------------- }
{ Column access                                                                }
{ ---------------------------------------------------------------------------- }

function ChartFindColumn(const Data: TChartDataTable; const Name: SystemString): TChartColumn;
begin
  if (Data = nil) or (Trim(Name) = '') then
    Exit(nil);
  Result := Data.FindColumn(Name);
end;

function ChartColumnNumber(const Col: TChartColumn; const Row: Integer;
  const Default: Double): Double;
begin
  if (Col <> nil) and (Row >= 0) and (Row < Col.RowCount) and Col.HasValue(Row) then
    Result := Col.Numbers[Row]
  else
    Result := Default;
end;

function ChartColumnText(const Col: TChartColumn; const Row: Integer): SystemString;
begin
  if (Col <> nil) and (Row >= 0) and (Row < Col.RowCount) then
    Result := Col.Texts[Row]
  else
    Result := '';
end;

{ ---------------------------------------------------------------------------- }
{ Geometry                                                                     }
{ ---------------------------------------------------------------------------- }

function ChartQuad(const A, B, C, D: TVec2): TArrayVec2;
begin
  SetLength(Result, 4);
  Result[0] := A;
  Result[1] := B;
  Result[2] := C;
  Result[3] := D;
end;

procedure ChartFillQuad(const Cv: TChartCanvas; const A, B, C, D: TVec2;
  const Fill: TDEColor; const Border: TDEColor; const BorderWidth: Double);
var
  Pts: TArrayVec2;
begin
  Pts := ChartQuad(A, B, C, D);
  Cv.FillPolygon(Pts, Fill);
  if (BorderWidth > 0) and (Border[3] > 0.01) then
    Cv.Polyline(Pts, Border, BorderWidth, True);
  SetLength(Pts, 0);
end;

procedure ChartDrawPrism(const Cv: TChartCanvas; const Front: TRectV2; const Off: TVec2;
  const FrontColor, TopColor, SideColor, BorderColor: TDEColor; const BorderWidth: Double);
var
  X0, Y0, X1, Y1, OX, OY: Double;
begin
  X0 := Front[0, 0];
  Y0 := Front[0, 1];
  X1 := Front[1, 0];
  Y1 := Front[1, 1];
  OX := Off[0];
  OY := Off[1];

  { Side face first, then the top, then the front: the near faces must win. }
  ChartFillQuad(Cv, ChartVec(X1, Y0), ChartVec(X1, Y1),
    ChartVec(X1 + OX, Y1 + OY), ChartVec(X1 + OX, Y0 + OY),
    SideColor, BorderColor, BorderWidth);
  ChartFillQuad(Cv, ChartVec(X0, Y0), ChartVec(X1, Y0),
    ChartVec(X1 + OX, Y0 + OY), ChartVec(X0 + OX, Y0 + OY),
    TopColor, BorderColor, BorderWidth);
  Cv.FillRectangle(Front, FrontColor);
  if (BorderWidth > 0) and (BorderColor[3] > 0.01) then
    Cv.Rectangle(Front, BorderColor, BorderWidth);
end;

procedure ChartFillQuad(const Sc: TChartScene; const A, B, C, D: TVec2;
  const Fill: TDEColor; const Border: TDEColor; const BorderWidth: Double);
begin
  { Depth 0 for every quad keeps the caller's own back-to-front order, which
    is what the direct-canvas routine did; the scene only adds the ordering
    and clip machinery around it. }
  if not Sc.AddScreenQuad(A, B, C, D, 0, Fill, Border, BorderWidth) then
    Exit;
  Sc.Flush;
end;

procedure ChartDrawPrism(const Sc: TChartScene; const Front: TRectV2; const Off: TVec2;
  const FrontColor, TopColor, SideColor, BorderColor: TDEColor; const BorderWidth: Double);
var
  X0, Y0, X1, Y1, OX, OY: Double;

  procedure Emit(const A, B, C, D: TVec2; const Depth: Double; const Fill: TDEColor);
  begin
    if Sc.AddScreenQuad(A, B, C, D, Depth, Fill, BorderColor, BorderWidth) then
      Sc.Flush;
  end;

begin
  X0 := Front[0, 0];
  Y0 := Front[0, 1];
  X1 := Front[1, 0];
  Y1 := Front[1, 1];
  OX := Off[0];
  OY := Off[1];

  { The two extruded faces sit one step farther than the front rectangle, so
    the painter draws them first and the near face wins, exactly as before. }
  Emit(ChartVec(X1, Y0), ChartVec(X1, Y1), ChartVec(X1 + OX, Y1 + OY),
    ChartVec(X1 + OX, Y0 + OY), 1, SideColor);
  Emit(ChartVec(X0, Y0), ChartVec(X1, Y0), ChartVec(X1 + OX, Y0 + OY),
    ChartVec(X0 + OX, Y0 + OY), 1, TopColor);
  Emit(ChartVec(X0, Y0), ChartVec(X1, Y0), ChartVec(X1, Y1), ChartVec(X0, Y1),
    0, FrontColor);
end;

function ChartColorRamp(const Low, High: TDEColor; const T: Double): TDEColor;
begin
  Result := ChartColorMix(Low, High, EnsureRange(T, 0.0, 1.0));
  Result[3] := Low[3] + (High[3] - Low[3]) * EnsureRange(T, 0.0, 1.0);
end;

function Chart3DFill(const Sc: TChartScene; const Pts: TArrayVec2;
  const Fill: TDEColor): Boolean;
begin
  Result := Chart3DFill(Sc, Pts, Fill, 0);
end;

function Chart3DFill(const Sc: TChartScene; const Pts: TArrayVec2;
  const Fill: TDEColor; const Depth: Double): Boolean;
begin
  Result := Sc.AddScreenPolygon(Pts, Depth, Fill, DEColor(0, 0, 0, 0), 0, True);
  if Result then
    Sc.Flush;
end;

function Chart3DStroke(const Sc: TChartScene; const Pts: TArrayVec2;
  const Color: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
begin
  Result := Sc.AddScreenLine(Pts, 0, Color, Width, Closed);
  if Result then
    Sc.Flush;
end;

function Chart3DLine(const Sc: TChartScene; const A, B: TVec2;
  const Color: TDEColor; const Width: Double): Boolean;
var
  Pts: TArrayVec2;
begin
  SetLength(Pts, 2);
  Pts[0] := A;
  Pts[1] := B;
  Result := Chart3DStroke(Sc, Pts, Color, Width, False);
end;

function Chart3DMarker(const Sc: TChartScene; const P: TVec2;
  const Style: TChartMarkerStyle; const Size: Double;
  const Fill, Border: TDEColor; const BorderWidth: Double): Boolean;
begin
  Result := Sc.AddScreenMarker(P, 0, Style, Size, Fill, Border, BorderWidth);
  if Result then
    Sc.Flush;
end;

function Chart3DText(const Sc: TChartScene; const P: TVec2; const S: SystemString;
  const Size: Double; const Color: TDEColor; const HAlign: TChartTextAlign;
  const VAlign: TChartTextBaseline): Boolean;
begin
  Result := Sc.AddScreenText(P, 0, S, Size, Color, HAlign, VAlign);
  if Result then
    Sc.Flush;
end;

function Chart3DSmoothStroke(const Sc: TChartScene; const Pts: TArrayVec2;
  const Color: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
begin
  Result := Sc.AddScreenSmoothLine(Pts, 0, Color, Width, Closed);
  if Result then
    Sc.Flush;
end;

function Chart3DCircle(const Sc: TChartScene; const Centre: TVec2;
  const RadiusX, RadiusY: Double; const Color: TDEColor;
  const Width: Double; const Filled: Boolean; const Segments: Integer): Boolean;
begin
  { A filled ellipse paints with Color as its fill; an outline uses Color as
    its stroke, which matches how the canvas call was used by the 3D types. }
  Result := Sc.AddScreenEllipse(Centre, RadiusX, RadiusY, 0, Color, Color,
    Width, Filled, Segments);
  if Result then
    Sc.Flush;
end;

{ ---------------------------------------------------------------------------- }
{ TChartGrid3DSeries                                                           }
{ ---------------------------------------------------------------------------- }

constructor TChartGrid3DSeries.Create;
begin
  inherited Create;
  FGrid := TChartGridData.Create;
  FZColumn := '';
  FZLabels := '';
  FXLabels := '';
  FShowFrame := True;
  FShowLabels := False;
  FDepthX := 42;
  FDepthY := 50;
  FDepthFit := True;
  FDepth.Setup(FDepthX, FDepthY, 0, 1);
  LineWidth := 1.0;
end;

destructor TChartGrid3DSeries.Destroy;
begin
  FGrid.Free;
  FGrid := nil;
  inherited Destroy;
end;

procedure TChartGrid3DSeries.SetZColumn(const Value: SystemString);
begin
  FZColumn := Value;
  MarkInvalid;
end;

procedure TChartGrid3DSeries.Prepare(const AData: TChartDataTable; const ARowCount: Integer);
var
  Rows: Integer;
begin
  inherited Prepare(AData, ARowCount);
  if not Valid then
    Exit;

  Rows := RowCountOf(AData);
  FZCol := ChartFindColumn(AData, FZColumn);
  { A z column that is named but missing is a data error: reporting it here
    keeps the failure visible instead of drawing a flat duplicate. }
  if (Trim(FZColumn) <> '') and (FZCol = nil) then
  begin
    MarkInvalid;
    Exit;
  end;

  if FZCol = nil then
    FZCol := AData.Columns[0];
  FGrid.Build(AData, XColumnRef, FZCol, YColumnRef, Rows, FXLabels, FZLabels);
  if FGrid.IsEmpty then
  begin
    MarkInvalid;
    Exit;
  end;
end;

function TChartGrid3DSeries.GetXCount: Integer;
begin
  Result := FGrid.XCount;
end;

function TChartGrid3DSeries.GetZCount: Integer;
begin
  Result := FGrid.ZCount;
end;

{ Only the horizontal axis of a grid is a real category axis. A grid's depth
  axis keeps its own lane, so declaring it as a provider would fight the lane. }
function TChartGrid3DSeries.ProvidesCategories(const ADirection: TChartAxisDirection): Boolean;
begin
  if ADirection <> cadHorizontal then
    Exit(False);
  Result := (FGrid <> nil) and (FGrid.XCount > 0) and (FGrid.ZCount > 0);
end;

function TChartGrid3DSeries.ProvidedCategoryCount(const ADirection: TChartAxisDirection): Integer;
begin
  if not ProvidesCategories(ADirection) then
    Exit(0);
  Result := FGrid.XCount;
end;

function TChartGrid3DSeries.ProvidedCategoryText(const ADirection: TChartAxisDirection;
  const Index: Integer): SystemString;
begin
  if not ProvidesCategories(ADirection) then
    Exit('');
  Result := ChartGridAxisText(FGrid.XAxis, Index);
end;

function TChartGrid3DSeries.XPixel(const Ctx: TChartDrawContext; const Index: Integer): Double;
var
  V: Double;
begin
  if (Index < 0) or (Index >= FGrid.XCount) then
    Exit(0);
  if Ctx.XAxis.Scale = casCategory then
    Exit(Ctx.XAxis.ValueToPixel(Index));
  V := FGrid.XAxis.Values[Index];
  Result := Ctx.XAxis.ValueToPixel(V);
end;

function TChartGrid3DSeries.XBandPixels(const Ctx: TChartDrawContext): Double;
var
  N: Integer;
  A, B: Double;
begin
  N := FGrid.XCount;
  if N <= 0 then
    Exit(0);
  if N = 1 then
    Exit(ChartRectWidth(Ctx.PlotRect));
  A := XPixel(Ctx, 0);
  B := XPixel(Ctx, 1);
  Result := Abs(B - A);
  if Result < 1 then
    Result := ChartRectWidth(Ctx.PlotRect) / N;
end;

function TChartGrid3DSeries.ZOffset(const Index: Integer): TVec2;
begin
  Result := FDepth.OffsetIndex(Index, FGrid.ZCount);
end;

function TChartGrid3DSeries.ZOffsetValue(const Z: Double): TVec2;
begin
  Result := FDepth.OffsetAt(Z);
end;

procedure TChartGrid3DSeries.DrawXLabels(const Ctx: TChartDrawContext; const YFloor: Double);
var
  i, N: Integer;
  X, Band, Y, TextH: Double;
  Txt: SystemString;
  Size: TVec2;
begin
  if not FShowLabels then
    Exit;
  { Once the facade owns the x categories, it also owns the label band under the
    plot. Painting them here as well would print the same caption twice, and the
    copy inside the plot is the one that used to sit on top of a bar. A chart
    whose x-axis labels are switched off still gets the in-plot copy: the facade
    reserves no band for a caption it was told not to draw. }
  if (Ctx.XAxis.Scale = casCategory) and Ctx.XAxis.ShowLabels then
    Exit;
  N := FGrid.XCount;
  Band := XBandPixels(Ctx);
  for i := 0 to N - 1 do
  begin
    Txt := ChartGridAxisText(FGrid.XAxis, i);
    if Txt = '' then
      Continue;
    Size := Ctx.Canvas.TextSize(Txt, Ctx.Theme.TickFontSize);
    { Skip labels that cannot fit in their own band; overlapping text is worse
      than missing text. }
    if (N > 1) and (Size[0] > Band * 0.92) then
      Continue;
    X := XPixel(Ctx, i);
    TextH := Size[1];
    { Labels sit under the floor line when there is room, otherwise they are
      lifted just above it so the plot clip cannot eat them. }
    if YFloor + 3 + TextH <= Ctx.PlotRect[1, 1] then
      Ctx.Canvas.Text(ChartVec(X, YFloor + 3), Txt, Ctx.Theme.TickFontSize,
        Ctx.Theme.TickLabelColor, ctaCenter, ctbTop)
    else
      Ctx.Canvas.Text(ChartVec(X, YFloor - 2), Txt, Ctx.Theme.TickFontSize,
        Ctx.Theme.TickLabelColor, ctaCenter, ctbBottom);
  end;
end;

procedure TChartGrid3DSeries.DrawZLabels(const Ctx: TChartDrawContext; const YFloor: Double);
var
  i, N: Integer;
  Off: TVec2;
  Txt: SystemString;
  X, Y, PrevY, MinStep: Double;
begin
  if not FShowLabels then
    Exit;
  N := FGrid.ZCount;
  if N <= 0 then
    Exit;
  { The depth captions live in their own lane right of the far plane: the chart
    facade reserves LabelLaneWidth, so they can never sit on top of the last
    category the way the old in-plot placement did. Each step keeps the
    diagonal of the depth travel but is lifted to a readable pitch, so a four
    layer stack does not print on itself. }
  X := Ctx.PlotRect[1, 0] + 6;
  PrevY := YFloor + 12;
  MinStep := 13;
  Ctx.Canvas.PushClip(Ctx.ChartRect);
  try
    for i := 0 to N - 1 do
    begin
      Txt := ChartGridAxisText(FGrid.ZAxis, i);
      if Txt = '' then
        Continue;
      Off := ZOffset(i);
      Y := YFloor + Off[1];
      if Y > PrevY - MinStep then
        Y := PrevY - MinStep;
      Ctx.Canvas.Text(ChartVec(X, Y), Txt, Ctx.Theme.TickFontSize,
        Ctx.Theme.TickLabelColor, ctaLeft, ctbMiddle);
      PrevY := Y;
    end;
  finally
    Ctx.Canvas.PopClip;
  end;
end;

procedure TChartGrid3DSeries.DrawFloor(const Ctx: TChartDrawContext; const YFloor: Double);
var
  Front, Back, Left, Right: TVec2;
  Off: TVec2;
  i, N: Integer;
  LineColor: TDEColor;
begin
  if not FShowFrame then
    Exit;
  LineColor := ChartColorAlpha(Ctx.Theme.AxisColor, 0.55);
  N := FGrid.ZCount;
  Off := ZOffset(N - 1);
  Front := ChartVec(Ctx.PlotRect[0, 0], YFloor);
  Right := ChartVec(Ctx.PlotRect[1, 0], YFloor);
  Back := ChartVec(Ctx.PlotRect[1, 0] + Off[0], YFloor + Off[1]);
  Left := ChartVec(Ctx.PlotRect[0, 0] + Off[0], YFloor + Off[1]);

  Ctx.Canvas.Line(Front, Right, LineColor, 1.0);
  Ctx.Canvas.Line(Right, Back, LineColor, 1.0);
  Ctx.Canvas.Line(Back, Left, LineColor, 1.0);
  Ctx.Canvas.Line(Left, Front, LineColor, 1.0);

  { Depth rails on both sides make the grid read as a floor, not as two
    unrelated lines. }
  for i := 1 to N - 2 do
  begin
    Off := ZOffset(i);
    Ctx.Canvas.Line(ChartVec(Ctx.PlotRect[0, 0], YFloor),
      ChartVec(Ctx.PlotRect[0, 0] + Off[0], YFloor + Off[1]), LineColor, 1.0);
    Ctx.Canvas.Line(ChartVec(Ctx.PlotRect[1, 0], YFloor),
      ChartVec(Ctx.PlotRect[1, 0] + Off[0], YFloor + Off[1]), LineColor, 1.0);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ Depth budget                                                                }
{ ---------------------------------------------------------------------------- }

{ A projected space maps world 0..1 onto the plot width, so a point at the
  deepest layer travels DepthX pixels past the right edge and is clipped away.
  These two give the world maximum that keeps the whole depth band inside the
  rect: the axes are stretched so that Width/(Width - DepthX) world units span
  the plot, which leaves exactly DepthX pixels for the back plane. Callers pass
  them as XMax/YMax to SetupAxonometric. Shared by every projected family. }
function ChartProjDepthFitX(const PL: TRectV2; const DX: Double;
  const Enabled: Boolean = True): Double;
var
  W: Double;
begin
  W := PL[1, 0] - PL[0, 0];
  if Enabled and (W > ChartSpaceEpsilon) and (DX > 0) and (DX < W) then
    Result := W / (W - DX)
  else
    Result := 1;
end;

function ChartProjDepthFitY(const PL: TRectV2; const DY: Double;
  const Enabled: Boolean = True): Double;
var
  H: Double;
begin
  H := PL[1, 1] - PL[0, 1];
  if Enabled and (H > ChartSpaceEpsilon) and (DY > 0) and (DY < H) then
    Result := H / (H - DY)
  else
    Result := 1;
end;

{ ---------------------------------------------------------------------------- }
{ World-space faces                                                            }
{ ---------------------------------------------------------------------------- }

procedure ChartDiscProjFace(const Sc: TChartScene; const Pts: array of TVec3;
  const Outward: TVec3; const Fill, Stroke: TDEColor; const Width: Double);
var
  N: Integer;
  P: array of TVec3;
  Normal: TVec3;
begin
  N := Length(Pts);
  if N < 3 then
    Exit;
  Normal := ChartV3Cross(ChartV3Sub(Pts[1], Pts[0]), ChartV3Sub(Pts[2], Pts[0]));
  SetLength(P, N);
  if ChartV3Dot(Normal, Outward) < 0 then
  begin
    { Flip: keep the vertex positions, reverse their order. }
    for N := 0 to High(Pts) do
      P[High(Pts) - N] := Pts[N];
  end
  else
    for N := 0 to High(Pts) do
      P[N] := Pts[N];
  Sc.AddPolygon3D(P, Fill, Stroke, Width);
end;

function ChartDiscPoint(const Cx, Cz, Radius, AngleRad, Y: Double): TVec3;
begin
  Result := ChartV3(Cx + Radius * Cos(AngleRad), Y, Cz + Radius * Sin(AngleRad));
end;

procedure TChartGrid3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'zcolumn') then
    ZColumn := Value
  else if SameText(ParamName, 'zlabels') then
    FZLabels := Value
  else if SameText(ParamName, 'xlabels') then
    FXLabels := Value
  else if SameText(ParamName, 'depthx') then
  begin
    V := ChartStrToFloatDef(Value, FDepthX);
    if V > 0 then
      FDepthX := V;
  end
  else if SameText(ParamName, 'depthy') then
  begin
    V := ChartStrToFloatDef(Value, FDepthY);
    if V >= 0 then
      FDepthY := V;
  end
  else if SameText(ParamName, 'showframe') then
    FShowFrame := ChartStrToBoolDef(Value, FShowFrame)
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'depthfit') then
    FDepthFit := ChartStrToBoolDef(Value, FDepthFit);
  FDepth.Setup(FDepthX, FDepthY, 0, 1);
end;

function TChartGrid3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'zcolumn') then
    Result := FZColumn
  else if SameText(ParamName, 'zlabels') then
    Result := FZLabels
  else if SameText(ParamName, 'xlabels') then
    Result := FXLabels
  else if SameText(ParamName, 'depthx') then
    Result := ChartFormatNumber(FDepthX, 2)
  else if SameText(ParamName, 'depthy') then
    Result := ChartFormatNumber(FDepthY, 2)
  else if SameText(ParamName, 'showframe') then
    Result := ChartBoolText(FShowFrame)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'depthfit') then
    Result := ChartBoolText(FDepthFit)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartGrid3DSeries.DepthFitX(const R: TRectV2): Double;
begin
  Result := ChartProjDepthFitX(R, FDepthX, FDepthFit);
end;

function TChartGrid3DSeries.DepthFitY(const R: TRectV2): Double;
begin
  Result := ChartProjDepthFitY(R, FDepthY, FDepthFit);
end;

function TChartGrid3DSeries.LabelLaneWidth: Double;
var
  i, Len, MaxLen: Integer;
  Txt: SystemString;
begin
  { The lane has to fit whatever the caller actually named, not a hard-coded
    48 pixels that happened to fit "OVERSEAS". A label that is wider than its
    lane gets clipped by the chart frame, which reads as a broken caption. The
    estimate is deliberately cheap - six and a bit pixels per glyph at the
    tick size - because PlotInsetRight is asked for before any canvas exists;
    the clamp keeps an absurd name from eating the plot. }
  if not FShowLabels then
    Exit(0);
  MaxLen := 0;
  if FGrid <> nil then
    for i := 0 to FGrid.ZCount - 1 do
    begin
      Txt := ChartGridAxisText(FGrid.ZAxis, i);
      Len := Length(Txt);
      if Len > MaxLen then
        MaxLen := Len;
    end;
  Result := EnsureRange(6.2 * MaxLen + 14, 40.0, 92.0);
end;

function TChartGrid3DSeries.PlotInsetRight: Double;
begin
  Result := LabelLaneWidth;
end;


initialization

end.
