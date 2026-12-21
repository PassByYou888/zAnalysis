{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Scene                                                 * }
{ * Immediate-mode scene painter shared by the 2D and 3D chart families.      * }
{ *                                                                           * }
{ * A series does not talk to TChartCanvas directly any more: it describes    * }
{ * world-space geometry (points, lines, polygons, boxes, discs, labels) and   * }
{ * hands it to TChartScene. The scene projects through TChartSpace, shades     * }
{ * the faces with TChartLight, sorts them back to front and finally emits the  * }
{ * visible primitives on the canvas.                                          * }
{ *                                                                           * }
{ * Because a flat chart is just a space whose depth offset is zero, the same  * }
{ * series code produces both the 2D and the 3D picture. That is the "2D and   * }
{ * 3D from one source" rule of the chart library: new 2D and new 3D types    * }
{ * share these primitives, and a new 3D shape only has to describe its faces. * }
{ *                                                                           * }
{ * Sorting is a painter's algorithm on the average projected depth. A total   * }
{ * order (depth, insertion index) is used, so the output is deterministic and * }
{ * identical between the raster and the hardware backend.                     * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Scene;
{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Space;

type
  TArrayVec3 = array of TVec3;

  { Primitive kinds the scene can queue. Each kind maps onto one TChartCanvas
    call, so adding a primitive is never more expensive than drawing directly. }
  TChartSceneKind = (skPolygon, skPolyline, skSmooth, skMarker, skText, skEllipse);

  TChartSceneItem = record
    Kind: TChartSceneKind;
    { Already projected screen points; empty for marker and text. }
    Points: TArrayVec2;
    { Depth key used for sorting, and its normalised 0..1 form for fog. }
    Depth: Double;
    Depth01: Double;
    Fill: TDEColor;
    Stroke: TDEColor;
    Width: Double;
    Closed: Boolean;
    { Marker payload. }
    Marker: TChartMarkerStyle;
    MarkerSize: Double;
    { Ellipse payload; Points[0] is the centre. }
    RadiusX: Double;
    RadiusY: Double;
    Segments: Integer;
    Filled: Boolean;
    { Text payload. }
    Text: SystemString;
    FontSize: Double;
    HAlign: TChartTextAlign;
    VAlign: TChartTextBaseline;
    { Insertion order, used to keep equal depths in call order. }
    Serial: Integer;
  end;

  TChartScene = class(TCore_Object_Intermediate)
  private
    FCanvas: TChartCanvas;
    FSpace: TChartSpace;
    FLight: TChartLight;
    FFogColor: TDEColor;
    FFogStrength: Double;
    FBackfaceCull: Boolean;
  { Number of primitives the painter queue received after a near-plane cut.
    Zero on a chart whose geometry never crosses the camera, so it is the honest
    way to tell a cutaway card from a card that merely looks like one. }
  FClipped: Integer;
    FItems: array of TChartSceneItem;
    { Paint order built by SortItems: indices into FItems, farthest first. }
    FOrder: array of Integer;
    FOrderLen: Integer;
    FCount: Integer;
    FSerial: Integer;
    FDepthMin: Double;
    FDepthMax: Double;
    FDepthValid: Boolean;
    FCulled: Integer;
    FAutoEngineFlush: Boolean;
    procedure Grow;
    function NewItem: Integer;
    procedure TrackDepth(const D: Double);
    procedure AppendPolygon(const Src: TArrayVec2; const Depth: Double;
      const Fill, Stroke: TDEColor; const Width: Double; const Closed: Boolean);
    procedure SortItems;
    procedure DrawItem(const Item: TChartSceneItem);
    function Shade(const Base: TDEColor; const Normal: TVec3; const Depth: Double): TDEColor;
    function Fogged(const Base: TDEColor; const Depth01: Double): TDEColor;
  public
    { The canvas and the space are borrowed; the scene never owns them. }
    constructor Create(const ACanvas: TChartCanvas; const ASpace: TChartSpace); virtual;

    property Canvas: TChartCanvas read FCanvas;
    property Space: TChartSpace read FSpace;
    { Lighting is applied to filled polygons only; disable it for flat charts
      that want palette colours untouched. }
    property Light: TChartLight read FLight write FLight;
    { Mixed into far geometry; strength 0 disables the effect. }
    property FogColor: TDEColor read FFogColor write FFogColor;
    property FogStrength: Double read FFogStrength write FFogStrength;
    { Optional: discard faces whose projected winding is clockwise. Off by
      default because the painter order already hides back faces of a solid. }
    property BackfaceCull: Boolean read FBackfaceCull write FBackfaceCull;

    { Diagnostics: how many primitives were queued, how many faces were culled. }
    property QueuedCount: Integer read FCount;
    property CulledCount: Integer read FCulled;
  property ClippedCount: Integer read FClipped;

    procedure Clear;

    { Filled polygon in world space. Returns False only when the face is entirely
      behind the camera; a face that straddles it is cut at the near plane and
      the visible part is queued, so solids stay closed while orbiting. }
    function AddPolygon3D(const World: TArrayVec3; const Fill, Stroke: TDEColor;
      const Width: Double): Boolean; overload;
    function AddPolygon3D(const World: array of TVec3; const Fill, Stroke: TDEColor;
      const Width: Double): Boolean; overload;

    { Already projected geometry. The older 3D families build their solids in
      screen space (a bar is a screen rect plus a depth offset), so they enter
      the queue here instead of drawing straight on the canvas. Depth orders
      them against each other: larger depth is farther and is painted first,
      and equal depths keep the insertion order the caller already used. }
    function AddScreenPolygon(const Pts: TArrayVec2; const Depth: Double;
      const Fill, Stroke: TDEColor; const Width: Double;
      const Closed: Boolean): Boolean;
    function AddScreenQuad(const A, B, C, D: TVec2; const Depth: Double;
      const Fill, Stroke: TDEColor; const Width: Double): Boolean;
    { Screen-space stroke with no fill. Depth behaves as above. }
    function AddScreenLine(const Pts: TArrayVec2; const Depth: Double;
      const Stroke: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
    { Screen-space marker and label, so a 3D type never has to leave the queue
      to annotate its own geometry. }
    function AddScreenMarker(const P: TVec2; const Depth: Double;
      const Style: TChartMarkerStyle; const Size: Double;
      const Fill, Stroke: TDEColor; const BorderWidth: Double): Boolean;
    function AddScreenText(const P: TVec2; const Depth: Double; const S: SystemString;
      const Size: Double; const Color: TDEColor; const HAlign: TChartTextAlign;
      const VAlign: TChartTextBaseline): Boolean;
    { Smoothed screen-space stroke, replacing TChartCanvas.SmoothPolyline. }
    function AddScreenSmoothLine(const Pts: TArrayVec2; const Depth: Double;
      const Stroke: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
    { Axis-aligned ellipse on screen; filled or outline only. }
    function AddScreenEllipse(const Centre: TVec2; const RadiusX, RadiusY: Double;
      const Depth: Double; const Fill, Stroke: TDEColor; const Width: Double;
      const Filled: Boolean; const Segments: Integer): Boolean;

    { Stroke in world space, clipped by the canvas as usual. Near-plane clipped:
      a 3D line or path keeps whatever part is in front of the camera. }
    function AddLine3D(const A, B: TVec3; const Color: TDEColor; const Width: Double): Boolean;
    function AddPolyline3D(const World: TArrayVec3; const Color: TDEColor;
      const Width: Double; const Closed: Boolean): Boolean;
    function AddMarker3D(const P: TVec3; const Style: TChartMarkerStyle;
      const Size: Double; const Fill, Border: TDEColor; const BorderWidth: Double): Boolean;
    { Billboard text: the anchor is projected, the label itself stays upright. }
    function AddText3D(const P: TVec3; const S: SystemString; const Size: Double;
      const Color: TDEColor; const HAlign: TChartTextAlign;
      const VAlign: TChartTextBaseline): Boolean;

    { Axis-aligned box between two world corners, six shaded faces. The base
      primitive behind bar3d, voxel3d, plate3d and any future solid. }
    function AddBox3D(const MinX, MinY, MinZ, MaxX, MaxY, MaxZ: Double;
      const Fill, Stroke: TDEColor; const Width: Double): Boolean;

    { Disc (facing Axis) or short cylinder when Thickness > 0; the primitive
      behind pie3d, donut3d, gauge3d and radial future types. }
    function AddDisc3D(const Centre: TVec3; const Radius: Double; const Axis: TVec3;
      const Segments: Integer; const Fill, Stroke: TDEColor; const Width: Double;
      const Thickness: Double = 0): Boolean;

    { Emits everything queued so far, back to front, then empties the queue.
      TDrawEngine collects draw commands in its own buffer, so the scene also
      flushes the engine unless AutoEngineFlush is cleared by a caller that
      prefers to batch several scenes into one frame. }
    procedure Flush;    property AutoEngineFlush: Boolean read FAutoEngineFlush write FAutoEngineFlush;
  end;

{ Builds a polygon from a rectangle in the world XY plane at depth Z. }
function ChartRectPolygon3D(const R: TRectV2; const Z: Double): TArrayVec3;

implementation

{ ---------------------------------------------------------------------------- }
{ Construction and queue management                                            }
{ ---------------------------------------------------------------------------- }

constructor TChartScene.Create(const ACanvas: TChartCanvas; const ASpace: TChartSpace);
begin
  inherited Create;
  FCanvas := ACanvas;
  FSpace := ASpace;
  FLight.SetupDefault;
  FFogColor := ChartColor(0, 0, 0, 1);
  FFogStrength := 0;
  FBackfaceCull := False;
  FCount := 0;
  FSerial := 0;
  FDepthMin := 0;
  FDepthMax := 0;
  FDepthValid := False;
  FCulled := 0;
  FClipped := 0;
  FAutoEngineFlush := True;
end;

procedure TChartScene.Grow;
var
  Cap: Integer;
begin
  Cap := Length(FItems);
  if Cap = 0 then
    Cap := 64
  else
    Cap := Cap * 2;
  SetLength(FItems, Cap);
end;

function TChartScene.NewItem: Integer;
begin
  if FCount >= Length(FItems) then
    Grow;
  Result := FCount;
  Inc(FCount);
  { Default() finalises the managed fields (Points array, Text string) through
    the compiler helpers, which FillChar would silently skip. }
  FItems[Result] := Default(TChartSceneItem);
  FItems[Result].Serial := FSerial;
  Inc(FSerial);
  FItems[Result].Fill := ChartColor(0, 0, 0, 0);
  FItems[Result].Stroke := ChartColor(0, 0, 0, 1);
end;

procedure TChartScene.TrackDepth(const D: Double);
begin
  if not FDepthValid then
  begin
    FDepthMin := D;
    FDepthMax := D;
    FDepthValid := True;
  end
  else
  begin
    if D < FDepthMin then
      FDepthMin := D;
    if D > FDepthMax then
      FDepthMax := D;
  end;
end;

procedure TChartScene.Clear;
begin
  FCount := 0;
  FOrderLen := 0;
  FSerial := 0;
  FDepthValid := False;
  FCulled := 0;
  FClipped := 0;
end;

{ ---------------------------------------------------------------------------- }
{ Shading                                                                      }
{ ---------------------------------------------------------------------------- }

function TChartScene.Shade(const Base: TDEColor; const Normal: TVec3;
  const Depth: Double): TDEColor;
var
  N: TVec3;
begin
  N := Normal;
  if ChartV3Length(N) <= ChartSpaceEpsilon then
  begin
    { Degenerate or unknown normal: face the viewer, so the colour stays as the
      caller specified instead of turning black. }
    N := ChartV3(0, 0, 1);
  end;
  Result := ChartShadeColor(Base, N, FLight);
end;

function TChartScene.Fogged(const Base: TDEColor; const Depth01: Double): TDEColor;
begin
  Result := ChartFogColor(Base, FFogColor, Depth01, FFogStrength);
end;

{ ---------------------------------------------------------------------------- }
{ Primitive queue                                                              }
{ ---------------------------------------------------------------------------- }

procedure TChartScene.AppendPolygon(const Src: TArrayVec2; const Depth: Double;
  const Fill, Stroke: TDEColor; const Width: Double; const Closed: Boolean);
var
  I: Integer;
begin
  I := NewItem;
  FItems[I].Kind := skPolygon;
  FItems[I].Points := Src;
  FItems[I].Depth := Depth;
  FItems[I].Fill := Fill;
  FItems[I].Stroke := Stroke;
  FItems[I].Width := Width;
  FItems[I].Closed := Closed;
  TrackDepth(Depth);
end;

function TChartScene.AddPolygon3D(const World: TArrayVec3; const Fill, Stroke: TDEColor;
  const Width: Double): Boolean;
var
  I, N, Prev, OutN, VisibleCount: Integer;
  S, SA, SB: TVec2;
  D, DA, DB, DepthSum, AvgDepth, Area: Double;
  Proj, Out: TArrayVec2;
  Vis: array of Boolean;
  AllVisible: Boolean;
  FaceNormal: TVec3;
  ShadedFill, StrokeColor: TDEColor;
begin
  N := Length(World);
  Result := False;
  if N < 3 then
    Exit;

  SetLength(Proj, N);
  SetLength(Vis, N);
  DepthSum := 0;
  VisibleCount := 0;
  AllVisible := True;
  for I := 0 to N - 1 do
  begin
    Vis[I] := FSpace.Project(World[I], S, D);
    if Vis[I] then
    begin
      Proj[I] := S;
      DepthSum := DepthSum + D;
      Inc(VisibleCount);
    end
    else
    begin
      { Keep the array fully defined; the clipped path below replaces these. }
      Proj[I][0] := 0;
      Proj[I][1] := 0;
      AllVisible := False;
    end;
  end;
  if VisibleCount = 0 then
    Exit;

  if AllVisible then
    AvgDepth := DepthSum / N
  else
  begin
    { Clip the face against the near plane instead of dropping it whole. The
      walk is Sutherland-Hodgman against the plane the shared viewport already
      uses: keep every vertex the projection accepted, and for each edge that
      crosses the camera insert the clipped endpoint the viewport reports. A
      face that is half in front of the camera therefore stays half visible -
      exactly the silhouette the eye expects during an orbit - and a face that
      is entirely behind still disappears. }
    SetLength(Out, N * 2);
    OutN := 0;
    for I := 0 to N - 1 do
    begin
      Prev := (I + N - 1) mod N;
      if Vis[I] then
      begin
        if not Vis[Prev] then
          if FSpace.ProjectSegment(World[Prev], World[I], SA, SB, DA, DB) then
          begin
            Out[OutN] := SB;
            Inc(OutN);
          end;
        Out[OutN] := Proj[I];
        Inc(OutN);
      end
      else if Vis[Prev] then
        if FSpace.ProjectSegment(World[Prev], World[I], SA, SB, DA, DB) then
        begin
          Out[OutN] := SB;
          Inc(OutN);
        end;
    end;
    if OutN < 3 then
      Exit;
    Inc(FClipped);
    SetLength(Out, OutN);
    Proj := Out;
    N := OutN;
    { Depth key from the vertices the camera actually saw: the clipped ones all
      sit on the near plane, so averaging them in would pull the whole face to
      the front of the painter's queue and break occlusion. }
    AvgDepth := DepthSum / VisibleCount;
  end;

  FaceNormal := ChartV3Normal(World[0], World[1], World[2]);
  if FBackfaceCull then
  begin
    { Signed area in screen space; positive winding is kept.
      The old test also required FaceNormal[2] to be non-zero, which is the Z
      component of a world normal in a Y-up chart: a wall whose normal happens to
      lie in the horizontal plane was therefore never culled, while a wall that
      faced the camera exactly could be. Screen winding already answers the only
      question that matters, so the gate is the area magnitude: an edge-on face
      has almost none, its sign is numerical noise, and culling on noise erases
      geometry that is still on screen. Half a square pixel cannot be seen. }
    Area := 0;
    for I := 0 to N - 1 do
      Area := Area + Proj[I][0] * Proj[(I + 1) mod N][1] -
        Proj[(I + 1) mod N][0] * Proj[I][1];
    if (Abs(Area) > 0.5) and (Area >= 0) then
    begin
      Inc(FCulled);
      Exit;
    end;
  end;

  { Shade once: the fill and, when the caller asked for a stroke in the same
    colour, the stroke too. A tessellated surface is drawn as neighbouring
    quads that share edges, and each quad is anti aliased on its own, so the
    shared edge is covered twice at about half coverage and what lies behind
    leaks through as a hairline comb. A hairline stroke in the face's own
    colour closes that seam.

    Fogging the stroke was the old behaviour and it is wrong once stroke and
    fill are the same colour: the fill arrives shaded - multiplied by the light
    - while the stroke arrived only fogged, so the outline came out brighter
    than the face and the seam was replaced by a glowing line. Equality is
    compared bytewise because TDEColor is a plain vector record and neither
    compiler accepts = on it. }
  ShadedFill := Shade(Fill, FaceNormal, AvgDepth);
  if CompareMem(@Stroke, @Fill, SizeOf(TDEColor)) then
    StrokeColor := ShadedFill
  else
    StrokeColor := Fogged(Stroke, 0);

  AppendPolygon(Proj, AvgDepth, ShadedFill, StrokeColor, Width, True);
  Result := True;
end;

function TChartScene.AddPolygon3D(const World: array of TVec3; const Fill, Stroke: TDEColor;
  const Width: Double): Boolean;
var
  A: TArrayVec3;
  I: Integer;
begin
  SetLength(A, Length(World));
  for I := 0 to High(World) do
    A[I] := World[I];
  Result := AddPolygon3D(A, Fill, Stroke, Width);
end;

function TChartScene.AddScreenPolygon(const Pts: TArrayVec2; const Depth: Double;
  const Fill, Stroke: TDEColor; const Width: Double;
  const Closed: Boolean): Boolean;
begin
  Result := False;
  if Length(Pts) < 3 then
    Exit;
  AppendPolygon(Pts, Depth, Fill, Stroke, Width, Closed);
  Result := True;
end;

function TChartScene.AddScreenQuad(const A, B, C, D: TVec2; const Depth: Double;
  const Fill, Stroke: TDEColor; const Width: Double): Boolean;
var
  Pts: TArrayVec2;
begin
  SetLength(Pts, 4);
  Pts[0] := A;
  Pts[1] := B;
  Pts[2] := C;
  Pts[3] := D;
  Result := AddScreenPolygon(Pts, Depth, Fill, Stroke, Width, True);
end;

function TChartScene.AddScreenLine(const Pts: TArrayVec2; const Depth: Double;
  const Stroke: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
var
  I, N: Integer;
begin
  Result := False;
  if Length(Pts) < 2 then
    Exit;
  I := NewItem;
  N := Length(Pts);
  SetLength(FItems[I].Points, N);
  for N := 0 to High(Pts) do
    FItems[I].Points[N] := Pts[N];
  FItems[I].Kind := skPolyline;
  FItems[I].Depth := Depth;
  FItems[I].Fill := DEColor(0, 0, 0, 0);
  FItems[I].Stroke := Stroke;
  FItems[I].Width := Width;
  FItems[I].Closed := Closed;
  TrackDepth(Depth);
  Result := True;
end;

function TChartScene.AddScreenMarker(const P: TVec2; const Depth: Double;
  const Style: TChartMarkerStyle; const Size: Double;
  const Fill, Stroke: TDEColor; const BorderWidth: Double): Boolean;
var
  I: Integer;
begin
  I := NewItem;
  SetLength(FItems[I].Points, 1);
  FItems[I].Points[0] := P;
  FItems[I].Kind := skMarker;
  FItems[I].Depth := Depth;
  FItems[I].Fill := Fill;
  FItems[I].Stroke := Stroke;
  FItems[I].Width := BorderWidth;
  FItems[I].Marker := Style;
  FItems[I].MarkerSize := Size;
  TrackDepth(Depth);
  Result := True;
end;

function TChartScene.AddScreenText(const P: TVec2; const Depth: Double;
  const S: SystemString; const Size: Double; const Color: TDEColor;
  const HAlign: TChartTextAlign; const VAlign: TChartTextBaseline): Boolean;
var
  I: Integer;
begin
  Result := False;
  if S = '' then
    Exit;
  I := NewItem;
  SetLength(FItems[I].Points, 1);
  FItems[I].Points[0] := P;
  FItems[I].Kind := skText;
  FItems[I].Depth := Depth;
  FItems[I].Stroke := Color;
  FItems[I].Text := S;
  FItems[I].FontSize := Size;
  FItems[I].HAlign := HAlign;
  FItems[I].VAlign := VAlign;
  TrackDepth(Depth);
  Result := True;
end;

function TChartScene.AddScreenSmoothLine(const Pts: TArrayVec2; const Depth: Double;
  const Stroke: TDEColor; const Width: Double; const Closed: Boolean): Boolean;
var
  I, N: Integer;
begin
  Result := False;
  if Length(Pts) < 2 then
    Exit;
  I := NewItem;
  N := Length(Pts);
  SetLength(FItems[I].Points, N);
  for N := 0 to High(Pts) do
    FItems[I].Points[N] := Pts[N];
  FItems[I].Kind := skSmooth;
  FItems[I].Depth := Depth;
  FItems[I].Fill := DEColor(0, 0, 0, 0);
  FItems[I].Stroke := Stroke;
  FItems[I].Width := Width;
  FItems[I].Closed := Closed;
  TrackDepth(Depth);
  Result := True;
end;

function TChartScene.AddScreenEllipse(const Centre: TVec2; const RadiusX, RadiusY: Double;
  const Depth: Double; const Fill, Stroke: TDEColor; const Width: Double;
  const Filled: Boolean; const Segments: Integer): Boolean;
var
  I: Integer;
begin
  Result := False;
  if (RadiusX <= 0) or (RadiusY <= 0) then
    Exit;
  I := NewItem;
  SetLength(FItems[I].Points, 1);
  FItems[I].Points[0] := Centre;
  FItems[I].Kind := skEllipse;
  FItems[I].Depth := Depth;
  FItems[I].Fill := Fill;
  FItems[I].Stroke := Stroke;
  FItems[I].Width := Width;
  FItems[I].RadiusX := RadiusX;
  FItems[I].RadiusY := RadiusY;
  FItems[I].Segments := Segments;
  FItems[I].Filled := Filled;
  TrackDepth(Depth);
  Result := True;
end;

function TChartScene.AddLine3D(const A, B: TVec3; const Color: TDEColor;
  const Width: Double): Boolean;
var
  SA, SB: TVec2;
  DA, DB: Double;
  I: Integer;
begin
  { ProjectSegment, not two Project calls: a segment with one end behind the
    camera is clipped at the near plane by the shared 3D viewport, so the visible
    half of a 3D axis or a bar edge survives an orbit instead of blinking out as
    a whole. }
  Result := FSpace.ProjectSegment(A, B, SA, SB, DA, DB);
  if not Result then
    Exit;
  I := NewItem;
  FItems[I].Kind := skPolyline;
  SetLength(FItems[I].Points, 2);
  FItems[I].Points[0] := SA;
  FItems[I].Points[1] := SB;
  FItems[I].Depth := (DA + DB) / 2;
  FItems[I].Stroke := Color;
  FItems[I].Width := Width;
  FItems[I].Closed := False;
  TrackDepth(FItems[I].Depth);
end;

function TChartScene.AddPolyline3D(const World: TArrayVec3; const Color: TDEColor;
  const Width: Double; const Closed: Boolean): Boolean;
var
  N, M, I, A, B, J, K, RunN, Emitted: Integer;
  S, SA, SB: TVec2;
  D, DA, DB, DepthSum, RunDepth: Double;
  Proj, Run: TArrayVec2;
  Dep: array of Double;
  Vis: array of Boolean;
  AllVisible: Boolean;

  { One run of consecutive visible points becomes one polyline item, so the
    painter keeps seeing a single stroked path and its joins stay sharp. }
  procedure AppendRunPoint(const P: TVec2; const ADepth: Double);
  begin
    SetLength(Run, RunN + 1);
    Run[RunN] := P;
    RunDepth := RunDepth + ADepth;
    Inc(RunN);
  end;

  procedure FlushRun;
  var
    { A for-loop counter inside a nested routine has to be its own local: the
      compiler rejects an enclosing variable here ("illegal counter variable"). }
    L: Integer;
  begin
    if RunN >= 2 then
    begin
      K := NewItem;
      FItems[K].Kind := skPolyline;
      SetLength(FItems[K].Points, RunN);
      for L := 0 to RunN - 1 do
        FItems[K].Points[L] := Run[L];
      FItems[K].Depth := RunDepth / RunN;
      FItems[K].Stroke := Color;
      FItems[K].Width := Width;
      { A clipped run can never be closed: the camera cut it open. }
      FItems[K].Closed := False;
      TrackDepth(FItems[K].Depth);
      Inc(Emitted);
    end;
    RunN := 0;
    RunDepth := 0;
    SetLength(Run, 0);
  end;

begin
  N := Length(World);
  Result := False;
  if N < 2 then
    Exit;

  SetLength(Proj, N);
  SetLength(Dep, N);
  SetLength(Vis, N);
  DepthSum := 0;
  AllVisible := True;
  for I := 0 to N - 1 do
  begin
    Vis[I] := FSpace.Project(World[I], S, D);
    if Vis[I] then
    begin
      Proj[I] := S;
      Dep[I] := D;
      DepthSum := DepthSum + D;
    end
    else
    begin
      Proj[I][0] := 0;
      Proj[I][1] := 0;
      Dep[I] := 0;
      AllVisible := False;
    end;
  end;

  { Nothing crosses the camera: keep the original single-item result, including
    the Closed flag, so flat and axonometric charts stay pixel-identical. }
  if AllVisible then
  begin
    K := NewItem;
    FItems[K].Kind := skPolyline;
    FItems[K].Points := Proj;
    FItems[K].Depth := DepthSum / N;
    FItems[K].Stroke := Color;
    FItems[K].Width := Width;
    FItems[K].Closed := Closed;
    TrackDepth(FItems[K].Depth);
    Exit(True);
  end;

  { Some vertices are behind the camera: emit one item per visible run, using
    the shared viewport to cut each crossing edge at the near plane. A grid
    line, ribbon edge or contour ring that runs through the camera therefore
    keeps the half in front of the eye instead of vanishing as a whole. }
  M := N;
  if Closed then
    Inc(M);
  RunN := 0;
  RunDepth := 0;
  Emitted := 0;
  for I := 0 to M - 2 do
  begin
    A := I mod N;
    B := (I + 1) mod N;
    if Vis[A] and Vis[B] then
    begin
      if RunN = 0 then
        AppendRunPoint(Proj[A], Dep[A]);
      AppendRunPoint(Proj[B], Dep[B]);
    end
    else if Vis[A] then
    begin
      if RunN = 0 then
        AppendRunPoint(Proj[A], Dep[A]);
      if FSpace.ProjectSegment(World[A], World[B], SA, SB, DA, DB) then
        AppendRunPoint(SB, DB);
      FlushRun;
    end
    else if Vis[B] then
    begin
      FlushRun;
      if FSpace.ProjectSegment(World[A], World[B], SA, SB, DA, DB) then
        AppendRunPoint(SA, DA);
      AppendRunPoint(Proj[B], Dep[B]);
    end
    else if FSpace.ProjectSegment(World[A], World[B], SA, SB, DA, DB) then
    begin
      { Defensive: Project and ProjectSegment test the near plane with slightly
        different epsilon slack, so an edge that sits exactly on it can fail both
        point projections and still be kept by the viewport. Draw that piece on
        its own. A segment whose ends are both genuinely behind the eye returns
        False here and is dropped. }
      FlushRun;
      AppendRunPoint(SA, DA);
      AppendRunPoint(SB, DB);
      FlushRun;
    end
    else
      FlushRun;
  end;
  FlushRun;
  if Emitted > 0 then
    Inc(FClipped);
  Result := Emitted > 0;
end;

function TChartScene.AddMarker3D(const P: TVec3; const Style: TChartMarkerStyle;
  const Size: Double; const Fill, Border: TDEColor; const BorderWidth: Double): Boolean;
var
  S: TVec2;
  D: Double;
  I: Integer;
begin
  Result := FSpace.Project(P, S, D);
  if not Result then
    Exit;
  I := NewItem;
  FItems[I].Kind := skMarker;
  SetLength(FItems[I].Points, 1);
  FItems[I].Points[0] := S;
  FItems[I].Depth := D;
  FItems[I].Fill := Fill;
  FItems[I].Stroke := Border;
  FItems[I].Width := BorderWidth;
  FItems[I].Marker := Style;
  FItems[I].MarkerSize := Size;
  TrackDepth(D);
end;

function TChartScene.AddText3D(const P: TVec3; const S: SystemString; const Size: Double;
  const Color: TDEColor; const HAlign: TChartTextAlign;
  const VAlign: TChartTextBaseline): Boolean;
var
  SP: TVec2;
  D: Double;
  I: Integer;
begin
  Result := FSpace.Project(P, SP, D);
  if not Result then
    Exit;
  I := NewItem;
  FItems[I].Kind := skText;
  SetLength(FItems[I].Points, 1);
  FItems[I].Points[0] := SP;
  FItems[I].Depth := D;
  FItems[I].Stroke := Color;
  FItems[I].Text := S;
  FItems[I].FontSize := Size;
  FItems[I].HAlign := HAlign;
  FItems[I].VAlign := VAlign;
  TrackDepth(D);
end;

{ ---------------------------------------------------------------------------- }
{ Composite primitives                                                         }
{ ---------------------------------------------------------------------------- }

function TChartScene.AddBox3D(const MinX, MinY, MinZ, MaxX, MaxY, MaxZ: Double;
  const Fill, Stroke: TDEColor; const Width: Double): Boolean;
var
  P000, P100, P110, P010, P001, P101, P111, P011: TVec3;
begin
  { World corner names: first digit X, second Y, third Z (0 = min, 1 = max). }
  P000 := ChartV3(MinX, MinY, MinZ);
  P100 := ChartV3(MaxX, MinY, MinZ);
  P110 := ChartV3(MaxX, MaxY, MinZ);
  P010 := ChartV3(MinX, MaxY, MinZ);
  P001 := ChartV3(MinX, MinY, MaxZ);
  P101 := ChartV3(MaxX, MinY, MaxZ);
  P111 := ChartV3(MaxX, MaxY, MaxZ);
  P011 := ChartV3(MinX, MaxY, MaxZ);

  { Counter-clockwise winding seen from outside, so shading and optional
    culling behave for every face without special cases. }
  AddPolygon3D([P000, P100, P110, P010], Fill, Stroke, Width); { front  -Z }
  AddPolygon3D([P001, P011, P111, P101], Fill, Stroke, Width); { back   +Z }
  AddPolygon3D([P000, P001, P101, P100], Fill, Stroke, Width); { bottom -Y }
  AddPolygon3D([P010, P110, P111, P011], Fill, Stroke, Width); { top    +Y }
  AddPolygon3D([P000, P010, P011, P001], Fill, Stroke, Width); { left   -X }
  AddPolygon3D([P100, P101, P111, P110], Fill, Stroke, Width); { right  +X }
  Result := True;
end;

function TChartScene.AddDisc3D(const Centre: TVec3; const Radius: Double;
  const Axis: TVec3; const Segments: Integer; const Fill, Stroke: TDEColor;
  const Width: Double; const Thickness: Double): Boolean;
var
  N, I: Integer;
  U, V, W, Base, P: TVec3;
  Ring: TArrayVec3;
  Top: TArrayVec3;
  Quad2: array [0 .. 3] of TVec3;
  A, B: TVec3;
begin
  N := Segments;
  if N < 3 then
    N := 3;

  { Build an orthonormal basis around Axis; the fallback picks any vector that
    is not parallel to it. }
  W := ChartV3Normalize(Axis);
  if ChartV3Length(W) <= ChartSpaceEpsilon then
    W := ChartV3(0, 0, 1);
  if Abs(W[1]) < 0.9 then
    U := ChartV3Normalize(ChartV3Cross(W, ChartV3(0, 1, 0)))
  else
    U := ChartV3Normalize(ChartV3Cross(W, ChartV3(1, 0, 0)));
  V := ChartV3Cross(W, U);

  Base := ChartV3Sub(Centre, ChartV3Scale(W, Thickness / 2));
  SetLength(Ring, N);
  SetLength(Top, N);
  for I := 0 to N - 1 do
  begin
    A := ChartV3Add(ChartV3Scale(U, Radius * Cos(I * 2 * Pi / N)),
      ChartV3Scale(V, Radius * Sin(I * 2 * Pi / N)));
    Ring[I] := ChartV3Add(Base, A);
    Top[I] := ChartV3Add(Ring[I], ChartV3Scale(W, Thickness));
  end;

  { Front cap. Normal points along +Axis, which is what the shading expects. }
  if Thickness <= ChartSpaceEpsilon then
    AddPolygon3D(Ring, Fill, Stroke, Width)
  else
  begin
    AddPolygon3D(Top, Fill, Stroke, Width);
    { Wall: one quad per segment so the light can differentiate the sides. }
    for I := 0 to N - 1 do
    begin
      Quad2[0] := Ring[I];
      Quad2[1] := Ring[(I + 1) mod N];
      Quad2[2] := Top[(I + 1) mod N];
      Quad2[3] := Top[I];
      AddPolygon3D(Quad2, Fill, Stroke, Width);
    end;
  end;
  Result := True;
end;

{ ---------------------------------------------------------------------------- }
{ Emission                                                                     }
{ ---------------------------------------------------------------------------- }

procedure TChartScene.SortItems;
{ Stable total order: farther items first, insertion order for equal depths.
  A bottom-up merge sort over indices only, so the queued records never move:
  copying a record that owns a dynamic array or a string would otherwise have
  to touch reference counts for every comparison step. }
var
  Tmp: array of Integer;
  Width, I, L, LE, RP, R, K: Integer;
  TakeLeft: Boolean;
begin
  FOrderLen := 0;
  if FCount = 0 then
    Exit;

  if Length(FOrder) < FCount then
    SetLength(FOrder, FCount);
  for I := 0 to FCount - 1 do
    FOrder[I] := I;
  FOrderLen := FCount;
  if FCount < 2 then
    Exit;

  SetLength(Tmp, FCount);
  Width := 1;
  while Width < FCount do
  begin
    I := 0;
    while I < FCount do
    begin
      L := I;
      LE := Min(I + Width, FCount);      { first element after the left run }
      RP := LE;                          { cursor inside the right run }
      R := Min(I + 2 * Width, FCount);   { first element after the right run }
      K := L;
      while (L < LE) and (RP < R) do
      begin
        { 'Take left' means farther away, or the same depth queued earlier. }
        TakeLeft := (FItems[FOrder[L]].Depth > FItems[FOrder[RP]].Depth) or
          ((FItems[FOrder[L]].Depth = FItems[FOrder[RP]].Depth) and
           (FItems[FOrder[L]].Serial <= FItems[FOrder[RP]].Serial));
        if TakeLeft then
        begin
          Tmp[K] := FOrder[L];
          Inc(L);
        end
        else
        begin
          Tmp[K] := FOrder[RP];
          Inc(RP);
        end;
        Inc(K);
      end;
      while L < LE do
      begin
        Tmp[K] := FOrder[L];
        Inc(L);
        Inc(K);
      end;
      while RP < R do
      begin
        Tmp[K] := FOrder[RP];
        Inc(RP);
        Inc(K);
      end;
      I := I + 2 * Width;
    end;
    for I := 0 to FCount - 1 do
      FOrder[I] := Tmp[I];
    Width := Width * 2;
  end;
end;

procedure TChartScene.DrawItem(const Item: TChartSceneItem);
var
  Stroke, Fill: TDEColor;
begin
  Stroke := Item.Stroke;
  Fill := Item.Fill;
  if FFogStrength > 0 then
  begin
    Stroke := Fogged(Stroke, Item.Depth01);
    Fill := Fogged(Fill, Item.Depth01);
  end;
  case Item.Kind of
    skPolygon:
      begin
        if Fill[3] > 0 then
          FCanvas.FillPolygon(Item.Points, Fill);
        if (Item.Width > 0) and (Stroke[3] > 0) then
          FCanvas.Polyline(Item.Points, Stroke, Item.Width, True);
      end;
    skPolyline:
      FCanvas.Polyline(Item.Points, Stroke, Item.Width, Item.Closed);
    skSmooth:
      FCanvas.SmoothPolyline(Item.Points, Stroke, Item.Width, Item.Closed);
    skEllipse:
      if Item.Filled then
        FCanvas.Circle(Item.Points[0], Item.RadiusX, Item.RadiusY, Fill, Item.Width,
          True, Item.Segments)
      else
        FCanvas.Circle(Item.Points[0], Item.RadiusX, Item.RadiusY, Stroke, Item.Width,
          False, Item.Segments);
    skMarker:
      FCanvas.Marker(Item.Points[0], Item.Marker, Item.MarkerSize, Fill, Stroke, Item.Width);
    skText:
      FCanvas.Text(Item.Points[0], Item.Text, Item.FontSize, Stroke, Item.HAlign, Item.VAlign);
  end;
end;

procedure TChartScene.Flush;
var
  I, K: Integer;
  Span: Double;
begin
  if FCount = 0 then
    Exit;
  SortItems;
  Span := FDepthMax - FDepthMin;
  for I := 0 to FCount - 1 do
  begin
    if Span > ChartSpaceEpsilon then
      FItems[I].Depth01 := (FItems[I].Depth - FDepthMin) / Span
    else
      FItems[I].Depth01 := 0;
  end;
  for I := 0 to FOrderLen - 1 do
  begin
    K := FOrder[I];
    DrawItem(FItems[K]);
  end;
  Clear;
  { The engine buffers commands until Flush; painting must reach the pixels. }
  if FAutoEngineFlush then
    FCanvas.Engine.Flush;
end;

function ChartRectPolygon3D(const R: TRectV2; const Z: Double): TArrayVec3;
begin
  SetLength(Result, 4);
  Result[0] := ChartV3(R[0, 0], R[0, 1], Z);
  Result[1] := ChartV3(R[1, 0], R[0, 1], Z);
  Result[2] := ChartV3(R[1, 0], R[1, 1], Z);
  Result[3] := ChartV3(R[0, 0], R[1, 1], Z);
end;

end.
