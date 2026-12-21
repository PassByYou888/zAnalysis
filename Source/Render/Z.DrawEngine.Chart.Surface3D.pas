{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Surface3D                                            * }
{ * Depth-coded line, area and mesh chart types.                              * }
{ *                                                                           * }
{ * area3d      an area band pushed back along the depth axis                   * }
{ * ribbon3d    one ribbon per series at a fixed depth (z / zmin / zmax)        * }
{ * surface3d   filled quad mesh over an x-by-z matrix                          * }
{ * mesh3d      wireframe of the same matrix with stems down to the floor       * }
{ * contour3d   the surface quantised into fill bands                           * }
{ * ridge3d     one density ridge per z slice, drawn back to front              * }
{ * cloud3d     matrix points with contact shadows on the floor                 * }
{ * scatter3d   flat scatter lifted by a fixed depth offset                     * }
{ *                                                                           * }
{ * Matrix types inherit zcolumn, depthx, depthy, xlabels, zlabels, showframe  * }
{ * and showlabels from TChartGrid3DSeries.                                    * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Surface3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib,
  Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Depth3D,
  Z.DrawEngine.Chart.Space, Z.DrawEngine.Chart.Scene;

type
  { 'area3d': an area band drawn on the front plane plus its extruded copy. }
  TChartArea3DSeries = class(TChartSeries)
  private
    FFillAlpha: Double;
    FBaseValue: Double;
    FOutline: Boolean;
    FDepth: Double;
    FSmooth: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'ribbon3d': one ribbon per series, positioned on a shared depth axis. }
  TChartRibbon3DSeries = class(TChartSeries)
  private
    FZ: Double;
    FZMin: Double;
    FZMax: Double;
    FDepthX: Double;
    FDepthY: Double;
    FFillAlpha: Double;
    FSmooth: Boolean;
    FBaseValue: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'area3dproj': the same band, extruded along the depth axis as a closed solid
    and queued in world space, so the top face, the walls and the back face sort
    against each other instead of being painted in one fixed order. }
  TChartArea3DProjSeries = class(TChartArea3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'ribbon3dproj': one band at its own depth slice, drawn as a thin plate: the
    face plus a vertical wall under its top edge. Several ribbons at different
    z read as a stack that the painter orders by depth. }
  TChartRibbon3DProjSeries = class(TChartRibbon3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { Shared geometry for the four matrix painters. }
  TChartMatrix3DSeries = class(TChartGrid3DSeries)
  private
    FFillAlpha: Double;
  protected
    function CellWidth(const Ctx: TChartDrawContext): Double;
    function CellStep(const Ctx: TChartDrawContext): TVec2;
    function CellPoint(const Ctx: TChartDrawContext; const X, Z: Integer;
      const Value: Double): TVec2;
    function CellQuad(const Ctx: TChartDrawContext; const X, Z: Integer): TArrayVec2;
    function ValueRatio(const Ctx: TChartDrawContext; const Value: Double): Double;
    function SurfaceColor(const Ctx: TChartDrawContext; const Value: Double): TDEColor;
  public
    constructor Create; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
  end;

  TChartSurface3DSeries = class(TChartMatrix3DSeries)
  private
    FShowCurtains: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { The projected build of surface3d: the same mesh of node quads, but each quad
    is handed to the scene in world coordinates, so the painter sorts the sheet
    by real depth (the far rows go first and the near rows cover them), the light
    shades by the face normal instead of by a per-cell tint, and the surface
    survives an orbit. }
  TChartSurface3DProjSeries = class(TChartSurface3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartMesh3DSeries = class(TChartMatrix3DSeries)
  private
    FShowStems: Boolean;
    FLineAlpha: Double;
    FStemAlpha: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartContour3DSeries = class(TChartMatrix3DSeries)
  private
    FLevels: Integer;
    FShowCurtains: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartRidge3DSeries = class(TChartMatrix3DSeries)
  private
    FSmooth: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartCloud3DSeries = class(TChartMatrix3DSeries)
  private
    FMarkerSize: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { The four remaining matrix painters, projected. Each keeps the flat build's
    geometry unchanged and changes only where a point goes: a screen position is
    normalised into the 0..1 world the axes live in, every grid row gets its own
    depth layer, and the painter sorts the result instead of the loop order. }
  TChartMesh3DProjSeries = class(TChartMesh3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartContour3DProjSeries = class(TChartContour3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartRidge3DProjSeries = class(TChartRidge3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartCloud3DProjSeries = class(TChartCloud3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'scatter3d': a flat scatter whose markers are lifted by a depth offset. }
  TChartScatter3DSeries = class(TChartSeries)
  private
    FDepth: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'scatter3dproj': the flat scatter with real depth. Each row carries its own
    depth from a third column, so the cloud has a shape in z instead of one fixed
    offset for every marker, and every marker keeps a stem down to the floor so
    its height is readable. }
  TChartScatter3DProjSeries = class(TChartScatter3DSeries)
  private
    FZColumn: SystemString;
    FZCol: TChartColumn;
    FDepthX: Double;
    FDepthY: Double;
    FLevel: Double;
    FDrawStems: Boolean;
    FZMin, FZMax: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure Prepare(const AData: TChartDataTable; const ARowCount: Integer); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ area3d                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartArea3DSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.45;
  FBaseValue := 0;
  FOutline := True;
  FDepth := 8;
  FSmooth := True;
  LineWidth := 1.6;
end;

function TChartArea3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'area3d';
end;

function TChartArea3DSeries.RequiresZeroBase: Boolean;
begin
  { Same rule as the flat area band: only a zero base needs the axis anchored
    at zero, an explicit base is itself a visible edge of the extrusion. }
  Result := FBaseValue = 0;
end;

procedure TChartArea3DSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  { The base is the bottom edge of the extrusion, so it belongs to the range
    exactly like the top edge does. }
  if (not Stacked) and (FBaseValue <> 0) then
    YRange.Include(FBaseValue);
end;

procedure TChartArea3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'base') then
    FBaseValue := ChartStrToFloatDef(Value, FBaseValue)
  else if SameText(ParamName, 'outline') then
    FOutline := ChartStrToBoolDef(Value, FOutline)
  else if SameText(ParamName, 'depth') then
  begin
    V := ChartStrToFloatDef(Value, FDepth);
    if V >= 0 then
      FDepth := V;
  end
  else if SameText(ParamName, 'smooth') then
    FSmooth := ChartStrToBoolDef(Value, FSmooth);
end;

function TChartArea3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'base') then
    Result := ChartFormatNumber(FBaseValue, 4)
  else if SameText(ParamName, 'outline') then
    Result := ChartBoolText(FOutline)
  else if SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FDepth, 2)
  else if SameText(ParamName, 'smooth') then
    Result := ChartBoolText(FSmooth)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartArea3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Value, Base, YTop: Double;
  Off: TVec2;
  Top, Bottom, OffsetTop, OffsetBottom: TArrayVec2;
  Fill, TopFill, WallFill: TDEColor;

  procedure Push(const PTop, PBottom, PTopOff, PBottomOff: TVec2);
  begin
    SetLength(Top, Length(Top) + 1);
    Top[High(Top)] := PTop;
    SetLength(Bottom, Length(Bottom) + 1);
    Bottom[High(Bottom)] := PBottom;
    SetLength(OffsetTop, Length(OffsetTop) + 1);
    OffsetTop[High(OffsetTop)] := PTopOff;
    SetLength(OffsetBottom, Length(OffsetBottom) + 1);
    OffsetBottom[High(OffsetBottom)] := PBottomOff;
  end;

  procedure Flush;
  var
    k, n, m: Integer;
    Poly: TArrayVec2;
  begin
    n := Length(Top);
    if n < 2 then
    begin
      SetLength(Top, 0); SetLength(Bottom, 0);
      SetLength(OffsetTop, 0); SetLength(OffsetBottom, 0);
      Exit;
    end;
    m := Length(Bottom);

    { Back surface: the whole band shifted by the depth offset. }
    SetLength(Poly, n + m);
    for k := 0 to n - 1 do
      Poly[k] := OffsetTop[k];
    for k := 0 to m - 1 do
      Poly[n + k] := OffsetBottom[m - 1 - k];
    Chart3DFill(Ctx.Scene, Poly, TopFill);

    { Side wall between the front and the back top edge. }
    for k := 0 to n - 2 do
    begin
      SetLength(Poly, 4);
      Poly[0] := Top[k];
      Poly[1] := Top[k + 1];
      Poly[2] := OffsetTop[k + 1];
      Poly[3] := OffsetTop[k];
      Chart3DFill(Ctx.Scene, Poly, WallFill);
    end;

    { Front band. }
    SetLength(Poly, n + m);
    for k := 0 to n - 1 do
      Poly[k] := Top[k];
    for k := 0 to m - 1 do
      Poly[n + k] := Bottom[m - 1 - k];
    Chart3DFill(Ctx.Scene, Poly, Fill);

    if FOutline then
    begin
      if FSmooth then
        Chart3DSmoothStroke(Ctx.Scene, Top, Color, LineWidth, False)
      else
        Chart3DStroke(Ctx.Scene, Top, Color, LineWidth, False);
    end;

    SetLength(Top, 0); SetLength(Bottom, 0);
    SetLength(OffsetTop, 0); SetLength(OffsetBottom, 0);
  end;

begin
  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  TopFill := ChartColorLighten(Fill, 0.22);
  TopFill[3] := Fill[3];
  WallFill := ChartColorDarken(Fill, 0.25);
  WallFill[3] := Fill[3] * 1.05;
  Off := ChartVec(FDepth, -FDepth * 0.55);
  Count := Ctx.Data.RowCount;
  SetLength(Top, 0); SetLength(Bottom, 0);
  SetLength(OffsetTop, 0); SetLength(OffsetBottom, 0);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
    begin
      Flush;
      Continue;
    end;
    Value := YValue(i);
    if Stacked then
    begin
      { Stacked ribbons ride on the accumulated level of their group. }
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Value);
      YTop := Base + Value;
      Ctx.Stack.Add(EffectiveStackGroup, i, Value);
    end
    else
    begin
      { A plain ribbon spans from its data value down to the base. Adding the
        base to the value (the old code) shifted the whole ribbon up by one base
        unit and pushed it out of the plot. }
      Base := FBaseValue;
      YTop := Value;
    end;

    Push(
      ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)), Ctx.YAxis.ValueToPixel(YTop)),
      ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)), Ctx.YAxis.ValueToPixel(Base)),
      ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)) + Off[0], Ctx.YAxis.ValueToPixel(YTop) + Off[1]),
      ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)) + Off[0], Ctx.YAxis.ValueToPixel(Base) + Off[1]));
  end;
  Flush;
end;

{ ---------------------------------------------------------------------------- }
{ ribbon3d                                                                     }
{ ---------------------------------------------------------------------------- }

constructor TChartRibbon3DSeries.Create;
begin
  inherited Create;
  FZ := 0;
  FZMin := 0;
  FZMax := 3;
  FDepthX := 52;
  FDepthY := 58;
  FFillAlpha := 0.14;
  FSmooth := True;
  FBaseValue := 0;
  LineWidth := 2.0;
end;

function TChartRibbon3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'ribbon3d';
end;

function TChartRibbon3DSeries.RequiresZeroBase: Boolean;
begin
  { A ribbon band can hang on an explicit base, in which case zero is not part
    of the picture and must not squash the visible window. }
  Result := FBaseValue = 0;
end;

procedure TChartRibbon3DSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if FBaseValue <> 0 then
    YRange.Include(FBaseValue);
end;

procedure TChartRibbon3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'z') then
    FZ := ChartStrToFloatDef(Value, FZ)
  else if SameText(ParamName, 'zmin') then
    FZMin := ChartStrToFloatDef(Value, FZMin)
  else if SameText(ParamName, 'zmax') then
    FZMax := ChartStrToFloatDef(Value, FZMax)
  else if SameText(ParamName, 'depthx') then
  begin
    V := ChartStrToFloatDef(Value, FDepthX);
    if V >= 0 then
      FDepthX := V;
  end
  else if SameText(ParamName, 'depthy') then
  begin
    V := ChartStrToFloatDef(Value, FDepthY);
    if V >= 0 then
      FDepthY := V;
  end
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'smooth') then
    FSmooth := ChartStrToBoolDef(Value, FSmooth)
  else if SameText(ParamName, 'base') then
    FBaseValue := ChartStrToFloatDef(Value, FBaseValue);
end;

function TChartRibbon3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'z') then
    Result := ChartFormatNumber(FZ, 3)
  else if SameText(ParamName, 'zmin') then
    Result := ChartFormatNumber(FZMin, 3)
  else if SameText(ParamName, 'zmax') then
    Result := ChartFormatNumber(FZMax, 3)
  else if SameText(ParamName, 'depthx') then
    Result := ChartFormatNumber(FDepthX, 2)
  else if SameText(ParamName, 'depthy') then
    Result := ChartFormatNumber(FDepthY, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'smooth') then
    Result := ChartBoolText(FSmooth)
  else if SameText(ParamName, 'base') then
    Result := ChartFormatNumber(FBaseValue, 4)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRibbon3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  T, YTop, Base: Double;
  Off: TVec2;
  Top: TArrayVec2;
  Poly: TArrayVec2;
  Fill, WallFill: TDEColor;

  function PointAt(const Row: Integer): TVec2;
  begin
    Result := ChartVec(Ctx.XAxis.ValueToPixel(XValue(Row)) + Off[0],
      Ctx.YAxis.ValueToPixel(YValue(Row)) + Off[1]);
  end;

  function BaseAt(const Row: Integer): TVec2;
  begin
    { The bottom edge of the band: the zero plane for the default ribbon, or
      the explicit base when the caller asked for a floating band. }
    Result := ChartVec(Ctx.XAxis.ValueToPixel(XValue(Row)) + Off[0],
      Ctx.YAxis.ValueToPixel(FBaseValue) + Off[1]);
  end;

begin
  Count := Ctx.Data.RowCount;
  if Count < 1 then
    Exit;

  if FZMax <= FZMin then
    T := 1
  else
    T := EnsureRange((FZ - FZMin) / (FZMax - FZMin), 0.0, 1.0);
  Off := ChartVec(FDepthX * T, -FDepthY * T);

  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  WallFill := ChartColorDarken(Fill, 0.20);
  WallFill[3] := Fill[3] * 1.2;

  SetLength(Top, 0);
  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    SetLength(Top, Length(Top) + 1);
    Top[High(Top)] := PointAt(i);
  end;
  if Length(Top) < 2 then
    Exit;

  { Fill from the top edge down to the zero plane on this depth slice. }
  SetLength(Poly, Length(Top) + Length(Top));
  for i := 0 to High(Top) do
    Poly[i] := Top[i];
  for i := 0 to High(Top) do
    Poly[Length(Top) + i] := ChartVec(Top[High(Top) - i][0], BaseAt(0)[1]);
  Chart3DFill(Ctx.Scene, Poly, Fill);

  { Wall under the top edge. }
  for i := 0 to High(Top) - 1 do
  begin
    SetLength(Poly, 4);
    Poly[0] := Top[i];
    Poly[1] := Top[i + 1];
    Poly[2] := ChartVec(Top[i + 1][0], BaseAt(0)[1]);
    Poly[3] := ChartVec(Top[i][0], BaseAt(0)[1]);
    Chart3DFill(Ctx.Scene, Poly, WallFill);
  end;

  if FSmooth then
    Chart3DSmoothStroke(Ctx.Scene, Top, Color, LineWidth, False)
  else
    Chart3DStroke(Ctx.Scene, Top, Color, LineWidth, False);

  if Marker <> cmsNone then
    for i := 0 to High(Top) do
      Chart3DMarker(Ctx.Scene, Top[i], Marker, MarkerSize, Color, Color, 0);

  SetLength(Top, 0);
end;

{ ---------------------------------------------------------------------------- }
{ Matrix base                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartMatrix3DSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.9;
end;

function TChartMatrix3DSeries.CellWidth(const Ctx: TChartDrawContext): Double;
begin
  Result := XBandPixels(Ctx);
end;

function TChartMatrix3DSeries.CellStep(const Ctx: TChartDrawContext): TVec2;
begin
  if Grid.ZCount > 1 then
    Result := ZOffset(1)
  else
    Result := ChartVec(0, 0);
end;

function TChartMatrix3DSeries.CellPoint(const Ctx: TChartDrawContext; const X, Z: Integer;
  const Value: Double): TVec2;
var
  Off: TVec2;
begin
  Off := ZOffset(Z);
  Result := ChartVec(XPixel(Ctx, X) + Off[0],
    Ctx.YAxis.ValueToPixel(Value) + Off[1]);
end;

function TChartMatrix3DSeries.CellQuad(const Ctx: TChartDrawContext; const X, Z: Integer): TArrayVec2;
var
  X2, Z2: Integer;
begin
  { The quad corners come from the four surrounding nodes, so neighbouring
    cells share edges exactly and the mesh stays water tight. }
  X2 := Math.Min(X + 1, Grid.XCount - 1);
  Z2 := Math.Min(Z + 1, Grid.ZCount - 1);
  SetLength(Result, 4);
  Result[0] := CellPoint(Ctx, X, Z, Grid.Value(X, Z));
  Result[1] := CellPoint(Ctx, X2, Z, Grid.Value(X2, Z));
  Result[2] := CellPoint(Ctx, X2, Z2, Grid.Value(X2, Z2));
  Result[3] := CellPoint(Ctx, X, Z2, Grid.Value(X, Z2));
end;

function TChartMatrix3DSeries.ValueRatio(const Ctx: TChartDrawContext; const Value: Double): Double;
var
  MaxV, MinV: Double;
begin
  MaxV := Ctx.YAxis.MaxValue;
  MinV := Ctx.YAxis.MinValue;
  if MaxV - MinV < ChartEpsilon then
    Exit(0.5);
  Result := EnsureRange((Value - MinV) / (MaxV - MinV), 0.0, 1.0);
end;

function TChartMatrix3DSeries.SurfaceColor(const Ctx: TChartDrawContext;
  const Value: Double): TDEColor;
var
  Dark, Light: TDEColor;
begin
  Light := ChartColorLighten(Color, 0.42);
  Dark := ChartColorDarken(Color, 0.42);
  Result := ChartColorRamp(Dark, Light, ValueRatio(Ctx, Value));
  Result[3] := Color[3] * FFillAlpha;
end;

procedure TChartMatrix3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartMatrix3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

{ ---------------------------------------------------------------------------- }
{ surface3d                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartSurface3DSeries.Create;
begin
  inherited Create;
  FShowCurtains := True;
end;

function TChartSurface3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'surface3d';
end;

function TChartSurface3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartSurface3DSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'showcurtains') or SameText(ParamName, 'curtains') then
    FShowCurtains := ChartStrToBoolDef(Value, FShowCurtains);
end;

function TChartSurface3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'showcurtains') or SameText(ParamName, 'curtains') then
    Result := ChartBoolText(FShowCurtains)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartSurface3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, Zz: Integer;
  Quad: TArrayVec2;
  Value, YZero: Double;
  Border: TDEColor;
  P0, P1, F0, F1: TVec2;
begin
  if Grid.IsEmpty then
    Exit;
  Border := ChartColorAlpha(Ctx.Theme.AxisColor, 0.20);

  for Z := 0 to Grid.ZCount - 1 do
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Value := Grid.Value(X, Z);
      Quad := CellQuad(Ctx, X, Z);
      Chart3DFill(Ctx.Scene, Quad, SurfaceColor(Ctx, Value));
      Chart3DStroke(Ctx.Scene, Quad, Border, 0.6, True);
      SetLength(Quad, 0);
    end;

  if FShowCurtains then
  begin
    { Curtains only on the front and back row: they read as the walls that hold
      the surface up without covering the mesh itself. }
    YZero := Ctx.YAxis.ValueToPixel(0);
    for Zz := 0 to 1 do
    begin
      if Grid.ZCount = 1 then
      begin
        if Zz = 1 then
          Continue;
        Z := 0;
      end
      else if Zz = 0 then
        Z := 0
      else
        Z := Grid.ZCount - 1;
      for X := 0 to Grid.XCount - 2 do
      begin
        P0 := CellPoint(Ctx, X, Z, Grid.Value(X, Z));
        P1 := CellPoint(Ctx, X + 1, Z, Grid.Value(X + 1, Z));
        F0 := ChartVec(P0[0], YZero + ZOffset(Z)[1]);
        F1 := ChartVec(P1[0], YZero + ZOffset(Z)[1]);
        ChartFillQuad(Ctx.Scene, P0, P1, F1, F0,
          ChartColorAlpha(SurfaceColor(Ctx, Grid.MaxValue), 0.35),
          ChartColorAlpha(Ctx.Theme.AxisColor, 0.15), 0.6);
      end;
    end;
  end;

  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ surface3dproj                                                                }
{ ---------------------------------------------------------------------------- }


{ Hands one world-space polygon to the scene with the winding the backface test
  wants. AddPolygon3D culls a face whose projected signed area is on the wrong
  side, so the decision has to be taken in screen space, not on the world normal:
  a quad built from screen points can arrive either way, and a mesh whose faces
  are half culled looks like a torn sheet rather than a surface. The winding is
  corrected here so the scene keeps every face, and the same winding then gives
  the scene the normal it lights the face with. }
function ChartProjFace(const Sc: TChartScene; var Pts: TArrayVec3;
  const Fill, Stroke: TDEColor; const Width: Double): Boolean;
var
  S: TVec2;
  Temp: TVec3;
  P: TArrayVec2;
  i, N: Integer;
  D, Area: Double;
begin
  Result := False;
  N := Length(Pts);
  if (Sc = nil) or (N < 3) then
    Exit;
  SetLength(P, N);
  for i := 0 to N - 1 do
  begin
    { A face with one vertex behind the camera is dropped, exactly as the scene
      would drop it; measuring the area of a point that does not project would
      be meaningless. }
    if not Sc.Space.Project(Pts[i], S, D) then
      Exit;
    P[i] := S;
  end;
  Area := 0;
  for i := 0 to N - 1 do
    Area := Area + P[i][0] * P[(i + 1) mod N][1] - P[(i + 1) mod N][0] * P[i][1];
  if Area >= 0 then
  begin
    { Half the vertices, both ends: for a quad that is two swaps, and stopping
      at (N div 2) - 1 leaves the middle pair in place, which turns the quad
      into a bow tie instead of a reversed quad. }
    for i := 0 to (N div 2) - 1 do
    begin
      Temp := Pts[i];
      Pts[i] := Pts[N - 1 - i];
      Pts[N - 1 - i] := Temp;
    end;
  end;
  Sc.AddPolygon3D(Pts, Fill, Stroke, Width);
  Result := True;
end;

constructor TChartSurface3DProjSeries.Create;
begin
  inherited Create;
  FShowCurtains := True;
  FFillAlpha := 0.94;
end;

function TChartSurface3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'surface3dproj';
end;

procedure TChartSurface3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, X2, Z2, i: Integer;
  PL: TRectV2;
  PW, PH, Zf0, Zf1, Sum: Double;
  Quad: TArrayVec3;
  Fill, Border, CurtainFill: TDEColor;

  function World(const ScreenX, ScreenY, ZF: Double): TVec3;
  begin
    { Screen y grows downwards and world y grows upwards, so the height is
      measured from the bottom edge of the plot; the depth rides on z, where the
      space's own travel puts it back on the pixel offset the flat build used. }
    Result := ChartV3((ScreenX - PL[0, 0]) / PW, (PL[1, 1] - ScreenY) / PH, ZF);
  end;

  function NodeZ(const Index: Integer): Double;
  begin
    if Grid.ZCount <= 1 then
      Result := 0
    else
      Result := Index / (Grid.ZCount - 1);
  end;

begin
  if Grid.IsEmpty then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  { The projected sheet uses the same stretched world as the row painters, so a
    quad that sits at the deepest layer still ends inside the plot frame. }
  Ctx.Scene.Space.SetupAxonometric(PL, 0, DepthFitX(PL), 0,
    DepthFitY(PL), Depth.Dx, Depth.Dy);
  Border := ChartColorAlpha(Ctx.Theme.AxisColor, 0.26);

  { One quad per node cell, exactly the cells CellQuad would have drawn, but
    queued instead of painted so the painter can sort them. A cell whose four
    nodes are not all present is skipped: half a cell would be a hole with a
    straight edge, not a surface. }
  for Z := 0 to Grid.ZCount - 1 do
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      X2 := Min(X + 1, Grid.XCount - 1);
      Z2 := Min(Z + 1, Grid.ZCount - 1);
      if (not Grid.HasValue(X2, Z)) or (not Grid.HasValue(X2, Z2)) then
        Continue;
      if not Grid.HasValue(X, Z2) then
        Continue;

      Zf0 := NodeZ(Z);
      Zf1 := NodeZ(Z2);
      SetLength(Quad, 4);
      Quad[0] := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)), Zf0);
      Quad[1] := World(XPixel(Ctx, X2), Ctx.YAxis.ValueToPixel(Grid.Value(X2, Z)), Zf0);
      Quad[2] := World(XPixel(Ctx, X2), Ctx.YAxis.ValueToPixel(Grid.Value(X2, Z2)), Zf1);
      Quad[3] := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(Grid.Value(X, Z2)), Zf1);

      Sum := Grid.Value(X, Z) + Grid.Value(X2, Z) + Grid.Value(X2, Z2) +
        Grid.Value(X, Z2);
      Fill := SurfaceColor(Ctx, Sum * 0.25);
      ChartProjFace(Ctx.Scene, Quad, Fill, Border, 0.7);
    end;

  if FShowCurtains then
  begin
    { The two end walls: they hold the sheet up and give the viewer the scale,
      and as world faces they sort against the surface instead of being painted
      last. }
    CurtainFill := ChartColorAlpha(SurfaceColor(Ctx, Grid.MaxValue), 0.40);
    for i := 0 to 1 do
    begin
      if Grid.ZCount <= 1 then
      begin
        if i = 1 then
          Continue;
        Z := 0;
      end
      else if i = 0 then
        Z := 0
      else
        Z := Grid.ZCount - 1;
      Zf0 := NodeZ(Z);
      for X := 0 to Grid.XCount - 2 do
        if (Grid.HasValue(X, Z)) and (Grid.HasValue(X + 1, Z)) then
        begin
          SetLength(Quad, 4);
          Quad[0] := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)), Zf0);
          Quad[1] := World(XPixel(Ctx, X + 1), Ctx.YAxis.ValueToPixel(Grid.Value(X + 1, Z)), Zf0);
          { Floor corners at value zero. }
          Quad[2] := World(XPixel(Ctx, X + 1), Ctx.YAxis.ValueToPixel(0), Zf0);
          Quad[3] := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(0), Zf0);
          ChartProjFace(Ctx.Scene, Quad, CurtainFill, Border, 0.6);
        end;
    end;
  end;

  Ctx.Scene.Flush;
  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ mesh3d                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartMesh3DSeries.Create;
begin
  inherited Create;
  FShowStems := True;
  FLineAlpha := 0.9;
  FStemAlpha := 0.4;
  LineWidth := 1.15;
end;

function TChartMesh3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'mesh3d';
end;

function TChartMesh3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartMesh3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'showstems') then
    FShowStems := ChartStrToBoolDef(Value, FShowStems)
  else if SameText(ParamName, 'linealpha') then
  begin
    V := ChartStrToFloatDef(Value, FLineAlpha);
    FLineAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'stemalpha') then
  begin
    V := ChartStrToFloatDef(Value, FStemAlpha);
    FStemAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartMesh3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'showstems') then
    Result := ChartBoolText(FShowStems)
  else if SameText(ParamName, 'linealpha') then
    Result := ChartFormatNumber(FLineAlpha, 3)
  else if SameText(ParamName, 'stemalpha') then
    Result := ChartFormatNumber(FStemAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartMesh3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  Path: TArrayVec2;
  V: Double;
  LineColor, StemColor: TDEColor;
  P, FloorP: TVec2;
begin
  if Grid.IsEmpty then
    Exit;
  LineColor := ChartColor(Color[0], Color[1], Color[2], Color[3] * FLineAlpha);
  StemColor := ChartColor(Color[0], Color[1], Color[2], Color[3] * FStemAlpha);

  { Wireframe along x for every z slice, then a second pass along z so the
    surface reads as a mesh rather than a stack of independent lines. }
  for Z := 0 to Grid.ZCount - 1 do
  begin
    SetLength(Path, 0);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := CellPoint(Ctx, X, Z, Grid.Value(X, Z));
    end;
    Chart3DStroke(Ctx.Scene, Path, LineColor, LineWidth, False);
    SetLength(Path, 0);
  end;

  for X := 0 to Grid.XCount - 1 do
  begin
    SetLength(Path, 0);
    for Z := 0 to Grid.ZCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := CellPoint(Ctx, X, Z, Grid.Value(X, Z));
    end;
    Chart3DStroke(Ctx.Scene, Path, LineColor, Math.Max(0.5, LineWidth * 0.6), False);
    SetLength(Path, 0);
  end;

  if FShowStems then
    for Z := 0 to Grid.ZCount - 1 do
      for X := 0 to Grid.XCount - 1 do
      begin
        if not Grid.HasValue(X, Z) then
          Continue;
        V := Grid.Value(X, Z);
        P := CellPoint(Ctx, X, Z, V);
        FloorP := ChartVec(P[0], Ctx.YAxis.ValueToPixel(0) + ZOffset(Z)[1]);
        Chart3DLine(Ctx.Scene, FloorP, P, StemColor, 0.8);
      end;

  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ contour3d                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartContour3DSeries.Create;
begin
  inherited Create;
  FLevels := 6;
  FShowCurtains := True;
end;

function TChartContour3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'contour3d';
end;

function TChartContour3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartContour3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Integer;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'levels') then
  begin
    V := ChartStrToIntDef(Value, FLevels);
    FLevels := Math.Max(2, Math.Min(24, V));
  end
  else if SameText(ParamName, 'showcurtains') then
    FShowCurtains := ChartStrToBoolDef(Value, FShowCurtains);
end;

function TChartContour3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'levels') then
    Result := IntToStr(FLevels)
  else if SameText(ParamName, 'showcurtains') then
    Result := ChartBoolText(FShowCurtains)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartContour3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, Level: Integer;
  Value, Ratio: Double;
  Quad: TArrayVec2;
  Dark, Light, Fill: TDEColor;
  Curtain: TArrayVec2;
  YZero: Double;
begin
  if Grid.IsEmpty then
    Exit;

  Dark := ChartColorDarken(Color, 0.55);
  Light := ChartColorLighten(Color, 0.55);
  YZero := Ctx.YAxis.ValueToPixel(0);

  for Z := 0 to Grid.ZCount - 1 do
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Value := Grid.Value(X, Z);
      Ratio := ValueRatio(Ctx, Value);
      Level := Trunc(Ratio * FLevels);
      if Level >= FLevels then
        Level := FLevels - 1;
      Fill := ChartColorRamp(Dark, Light, (Level + 0.5) / FLevels);
      Fill[3] := Color[3];
      Quad := CellQuad(Ctx, X, Z);
      Chart3DFill(Ctx.Scene, Quad, Fill);
      { A faint terrace edge per cell makes the quantised steps readable even
        when the data only occupies two or three bands. }
      Chart3DStroke(Ctx.Scene, Quad, ChartColorAlpha(Light, 0.28), 0.7, True);
      SetLength(Quad, 0);
    end;

  if FShowCurtains then
    for Z := 0 to Grid.ZCount - 1 do
    begin
      SetLength(Curtain, Grid.XCount * 2);
      for X := 0 to Grid.XCount - 1 do
        Curtain[X] := CellPoint(Ctx, X, Z, Grid.Value(X, Z));
      for X := 0 to Grid.XCount - 1 do
        Curtain[Grid.XCount + X] := ChartVec(
          CellPoint(Ctx, Grid.XCount - 1 - X, Z, 0)[0], YZero + ZOffset(Z)[1]);
      Chart3DFill(Ctx.Scene, Curtain, ChartColorAlpha(Color, 0.30));
      SetLength(Curtain, 0);
    end;

  DrawFloor(Ctx, YZero);
  DrawXLabels(Ctx, YZero);
  DrawZLabels(Ctx, YZero);
end;

{ ---------------------------------------------------------------------------- }
{ ridge3d                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TChartRidge3DSeries.Create;
begin
  inherited Create;
  FSmooth := True;
  Marker := cmsNone;
end;

function TChartRidge3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'ridge3d';
end;

function TChartRidge3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartRidge3DSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'smooth') then
    FSmooth := ChartStrToBoolDef(Value, FSmooth);
end;

function TChartRidge3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'smooth') then
    Result := ChartBoolText(FSmooth)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRidge3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  Path, Poly: TArrayVec2;
  Off: TVec2;
  YZero: Double;
  Fill: TDEColor;
begin
  if Grid.IsEmpty then
    Exit;

  YZero := Ctx.YAxis.ValueToPixel(0);
  { Back to front: the nearest ridge (z=0) is painted last and stays on top. }
  for Z := Grid.ZCount - 1 downto 0 do
  begin
    Off := ZOffset(Z);
    SetLength(Path, 0);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := CellPoint(Ctx, X, Z, Grid.Value(X, Z));
    end;
    if Length(Path) < 2 then
    begin
      SetLength(Path, 0);
      Continue;
    end;

    Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * 0.45);
    Fill := ChartColorLighten(Fill, 0.10);
    Fill[3] := Color[3] * 0.45;

    SetLength(Poly, Length(Path) * 2);
    for X := 0 to High(Path) do
      Poly[X] := Path[X];
    for X := 0 to High(Path) do
      Poly[Length(Path) + X] := ChartVec(Path[High(Path) - X][0], YZero + Off[1]);
    Chart3DFill(Ctx.Scene, Poly, Fill);

    if FSmooth then
      Chart3DSmoothStroke(Ctx.Scene, Path, Color, LineWidth, False)
    else
      Chart3DStroke(Ctx.Scene, Path, Color, LineWidth, False);
    SetLength(Path, 0);
  end;

  DrawFloor(Ctx, YZero);
  DrawXLabels(Ctx, YZero);
  DrawZLabels(Ctx, YZero);
end;

{ ---------------------------------------------------------------------------- }
{ cloud3d                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TChartCloud3DSeries.Create;
begin
  inherited Create;
  MarkerSize := 5.0;
  Marker := cmsCircle;
end;

function TChartCloud3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'cloud3d';
end;

function TChartCloud3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartCloud3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'markersize') then
  begin
    V := ChartStrToFloatDef(Value, MarkerSize);
    if V > 0 then
      MarkerSize := V;
  end;
end;

function TChartCloud3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'markersize') then
    Result := ChartFormatNumber(MarkerSize, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartCloud3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  V: Double;
  P, FloorP: TVec2;
  Off: TVec2;
  Shadow: TDEColor;
begin
  if Grid.IsEmpty then
    Exit;
  Shadow := ChartColorAlpha(Ctx.Theme.TextColor, 0.16);

  for Z := Grid.ZCount - 1 downto 0 do
  begin
    Off := ZOffset(Z);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      V := Grid.Value(X, Z);
      P := CellPoint(Ctx, X, Z, V);
      FloorP := ChartVec(P[0], Ctx.YAxis.ValueToPixel(0) + Off[1]);
      Chart3DCircle(Ctx.Scene, FloorP, MarkerSize * 0.9, MarkerSize * 0.35, Shadow, 0, True, 16);
      Chart3DMarker(Ctx.Scene, P, cmsCircle, MarkerSize, Color, ChartColorLighten(Color, 0.5), 0.8);
    end;
  end;

  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ mesh3d / contour3d / ridge3d / cloud3d, projected                            }
{ ---------------------------------------------------------------------------- }

constructor TChartMesh3DProjSeries.Create;
begin
  inherited Create;
end;

function TChartMesh3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'mesh3dproj';
end;

procedure TChartMesh3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  PL: TRectV2;
  PW, PH: Double;
  Path: TArrayVec3;
  LineColor, StemColor: TDEColor;
  P, FloorP: TVec3;

  function World(const ScreenX, ScreenY, ZF: Double): TVec3;
  begin
    Result := ChartV3((ScreenX - PL[0, 0]) / PW, (PL[1, 1] - ScreenY) / PH, ZF);
  end;

  function LayerZ(const Index: Integer): Double;
  begin
    if Grid.ZCount <= 1 then
      Result := 0
    else
      Result := Index / (Grid.ZCount - 1);
  end;

begin
  if Grid.IsEmpty then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Ctx.Scene.Space.SetupAxonometric(PL, 0, DepthFitX(PL), 0,
    DepthFitY(PL), Depth.Dx, Depth.Dy);

  LineColor := ChartColor(Color[0], Color[1], Color[2], Color[3] * FLineAlpha);
  StemColor := ChartColor(Color[0], Color[1], Color[2], Color[3] * FStemAlpha);

  { The same two passes as the flat build, but every line becomes a world polyline
    on its own layer, so the crossing lines sort by depth instead of by the
    order the loops happen to run in. }
  for Z := 0 to Grid.ZCount - 1 do
  begin
    SetLength(Path, 0);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := World(XPixel(Ctx, X),
        Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)), LayerZ(Z));
    end;
    if Length(Path) >= 2 then
      Ctx.Scene.AddPolyline3D(Path, LineColor, LineWidth, False);
  end;

  for X := 0 to Grid.XCount - 1 do
  begin
    SetLength(Path, 0);
    for Z := 0 to Grid.ZCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := World(XPixel(Ctx, X),
        Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)), LayerZ(Z));
    end;
    if Length(Path) >= 2 then
      Ctx.Scene.AddPolyline3D(Path, LineColor, Math.Max(0.5, LineWidth * 0.6), False);
  end;

  if FShowStems then
    for Z := 0 to Grid.ZCount - 1 do
      for X := 0 to Grid.XCount - 1 do
      begin
        if not Grid.HasValue(X, Z) then
          Continue;
        P := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)),
          LayerZ(Z));
        FloorP := ChartV3(P[0], (PL[1, 1] - Ctx.YAxis.ValueToPixel(0)) / PH,
          P[2]);
        if P[1] - FloorP[1] > 1 / PH then
          Ctx.Scene.AddLine3D(FloorP, P, StemColor, 0.8);
      end;

  Ctx.Scene.Flush;
  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

constructor TChartContour3DProjSeries.Create;
begin
  inherited Create;
end;

function TChartContour3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'contour3dproj';
end;

procedure TChartContour3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, X2, Z2, Level: Integer;
  PL: TRectV2;
  PW, PH: Double;
  Quad: TArrayVec3;
  Value, Ratio, YZero: Double;
  Dark, Light, Fill, Curtain: TDEColor;

  function World(const ScreenX, ScreenY, ZF: Double): TVec3;
  begin
    Result := ChartV3((ScreenX - PL[0, 0]) / PW, (PL[1, 1] - ScreenY) / PH, ZF);
  end;

  function LayerZ(const Index: Integer): Double;
  begin
    if Grid.ZCount <= 1 then
      Result := 0
    else
      Result := Index / (Grid.ZCount - 1);
  end;

begin
  if Grid.IsEmpty then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Ctx.Scene.Space.SetupAxonometric(PL, 0, DepthFitX(PL), 0,
    DepthFitY(PL), Depth.Dx, Depth.Dy);

  Dark := ChartColorDarken(Color, 0.55);
  Light := ChartColorLighten(Color, 0.55);
  YZero := (PL[1, 1] - Ctx.YAxis.ValueToPixel(0)) / PH;

  { One terraced quad per cell, exactly the cells the flat build fills, with the
    same quantised level colour. Queueing them is what lets a far cell be covered
    by a near one regardless of the loop order. }
  for Z := 0 to Grid.ZCount - 1 do
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      X2 := Math.Min(X + 1, Grid.XCount - 1);
      Z2 := Math.Min(Z + 1, Grid.ZCount - 1);
      if (not Grid.HasValue(X2, Z)) or (not Grid.HasValue(X2, Z2)) then
        Continue;
      if not Grid.HasValue(X, Z2) then
        Continue;

      Ratio := ValueRatio(Ctx, Grid.Value(X, Z));
      Level := Trunc(Ratio * FLevels);
      if Level >= FLevels then
        Level := FLevels - 1;
      Fill := ChartColorRamp(Dark, Light, (Level + 0.5) / FLevels);
      Fill[3] := Color[3];

      SetLength(Quad, 4);
      Quad[0] := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)),
        LayerZ(Z));
      Quad[1] := World(XPixel(Ctx, X2), Ctx.YAxis.ValueToPixel(Grid.Value(X2, Z)),
        LayerZ(Z));
      Quad[2] := World(XPixel(Ctx, X2),
        Ctx.YAxis.ValueToPixel(Grid.Value(X2, Z2)), LayerZ(Z2));
      Quad[3] := World(XPixel(Ctx, X),
        Ctx.YAxis.ValueToPixel(Grid.Value(X, Z2)), LayerZ(Z2));
      ChartProjFace(Ctx.Scene, Quad, Fill, ChartColorAlpha(Light, 0.28), 0.7);
    end;

  if FShowCurtains then
  begin
    { The curtain hangs vertically, so the scene light gives it its darkest
      shading. Lightening the source colour first keeps the projected slab at
      roughly the tone the flat build reaches with one alpha pass. }
    Curtain := ChartColorAlpha(ChartColorLighten(Color, 0.45), 0.34);
    for Z := 0 to Grid.ZCount - 1 do
      for X := 0 to Grid.XCount - 2 do
        if (Grid.HasValue(X, Z)) and (Grid.HasValue(X + 1, Z)) then
        begin
          SetLength(Quad, 4);
          Quad[0] := World(XPixel(Ctx, X),
            Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)), LayerZ(Z));
          Quad[1] := World(XPixel(Ctx, X + 1),
            Ctx.YAxis.ValueToPixel(Grid.Value(X + 1, Z)), LayerZ(Z));
          Quad[2] := ChartV3((XPixel(Ctx, X + 1) - PL[0, 0]) / PW, YZero,
            LayerZ(Z));
          Quad[3] := ChartV3((XPixel(Ctx, X) - PL[0, 0]) / PW, YZero, LayerZ(Z));
          ChartProjFace(Ctx.Scene, Quad, Curtain,
            ChartColorAlpha(Light, 0.18), 0.6);
        end;
  end;

  Ctx.Scene.Flush;
  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

constructor TChartRidge3DProjSeries.Create;
begin
  inherited Create;
end;

function TChartRidge3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'ridge3dproj';
end;

procedure TChartRidge3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  PL: TRectV2;
  PW, PH: Double;
  Path, Poly: TArrayVec3;
  Fill: TDEColor;
  YZero: Double;

  function World(const ScreenX, ScreenY, ZF: Double): TVec3;
  begin
    Result := ChartV3((ScreenX - PL[0, 0]) / PW, (PL[1, 1] - ScreenY) / PH, ZF);
  end;

  function LayerZ(const Index: Integer): Double;
  begin
    if Grid.ZCount <= 1 then
      Result := 0
    else
      Result := Index / (Grid.ZCount - 1);
  end;

begin
  if Grid.IsEmpty then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Ctx.Scene.Space.SetupAxonometric(PL, 0, DepthFitX(PL), 0,
    DepthFitY(PL), Depth.Dx, Depth.Dy);

  YZero := (PL[1, 1] - Ctx.YAxis.ValueToPixel(0)) / PH;
  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * 0.45);
  Fill := ChartColorLighten(Fill, 0.10);
  Fill[3] := Color[3] * 0.45;

  { A ridge is the area under one row of the matrix, so the flat build paints
    the rows back to front and hopes the order holds. Here each row is a world
    polygon on its own layer and the painter decides. }
  for Z := 0 to Grid.ZCount - 1 do
  begin
    SetLength(Path, 0);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      SetLength(Path, Length(Path) + 1);
      Path[High(Path)] := World(XPixel(Ctx, X),
        Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)), LayerZ(Z));
    end;
    if Length(Path) < 2 then
    begin
      SetLength(Path, 0);
      Continue;
    end;

    SetLength(Poly, Length(Path) * 2);
    for X := 0 to High(Path) do
      Poly[X] := Path[X];
    for X := 0 to High(Path) do
      Poly[Length(Path) + X] := ChartV3(Path[High(Path) - X][0], YZero,
        Path[High(Path) - X][2]);
    ChartProjFace(Ctx.Scene, Poly, Fill, ChartColorAlpha(Color, 0.85), 0.8);

    { The ridge line itself stays a polyline: smooth or not only changes how
      many samples the caller supplied, since the painter has no curve to fit. }
    Ctx.Scene.AddPolyline3D(Path, Color, LineWidth, False);
    SetLength(Path, 0);
  end;

  Ctx.Scene.Flush;
  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

constructor TChartCloud3DProjSeries.Create;
begin
  inherited Create;
end;

function TChartCloud3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'cloud3dproj';
end;

procedure TChartCloud3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  PL: TRectV2;
  PW, PH: Double;
  P, FloorP: TVec3;
  Shadow: TDEColor;

  function World(const ScreenX, ScreenY, ZF: Double): TVec3;
  begin
    Result := ChartV3((ScreenX - PL[0, 0]) / PW, (PL[1, 1] - ScreenY) / PH, ZF);
  end;

  function LayerZ(const Index: Integer): Double;
  begin
    if Grid.ZCount <= 1 then
      Result := 0
    else
      Result := Index / (Grid.ZCount - 1);
  end;

begin
  if Grid.IsEmpty then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Ctx.Scene.Space.SetupAxonometric(PL, 0, DepthFitX(PL), 0,
    DepthFitY(PL), Depth.Dx, Depth.Dy);

  Shadow := ChartColorAlpha(Ctx.Theme.TextColor, 0.12);

  { One marker per cell plus the floor spot that anchors it: the spot carries the
    cell's own x and depth, so a far marker and a near one cannot share a spot. }
  for Z := 0 to Grid.ZCount - 1 do
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      P := World(XPixel(Ctx, X), Ctx.YAxis.ValueToPixel(Grid.Value(X, Z)),
        LayerZ(Z));
      FloorP := ChartV3(P[0], (PL[1, 1] - Ctx.YAxis.ValueToPixel(0)) / PH, P[2]);
      Ctx.Scene.AddMarker3D(FloorP, cmsCircle, MarkerSize * 1.15, Shadow,
        ChartColorAlpha(Shadow, 0), 0);
      Ctx.Scene.AddMarker3D(P, cmsCircle, MarkerSize, Color,
        ChartColorLighten(Color, 0.5), 0.8);
    end;

  Ctx.Scene.Flush;
  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ scatter3dproj                                                                 }
{ ---------------------------------------------------------------------------- }

constructor TChartScatter3DProjSeries.Create;
begin
  inherited Create;
  FDepthX := 44;
  FDepthY := 30;
  FLevel := 0;
  FDrawStems := True;
  FZMin := 0;
  FZMax := 1;
end;

function TChartScatter3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'scatter3dproj';
end;

procedure TChartScatter3DProjSeries.Prepare(const AData: TChartDataTable;
  const ARowCount: Integer);
var
  i, Count: Integer;
  V: Double;
begin
  inherited Prepare(AData, ARowCount);
  FZCol := nil;
  if FZColumn = '' then
    Exit;
  FZCol := ChartFindColumn(AData, FZColumn);
  if FZCol = nil then
    Exit;
  { One depth unit for the whole column, so the front-most row sits on the axis
    plane and the last row one depth unit behind it. }
  FZMin := 0;
  FZMax := 0;
  Count := 0;
  for i := 0 to AData.RowCount - 1 do
    if FZCol.HasValue(i) then
    begin
      V := AData.GetNumber(FZColumn, i);
      if Count = 0 then
      begin
        FZMin := V;
        FZMax := V;
      end
      else
      begin
        if V < FZMin then
          FZMin := V;
        if V > FZMax then
          FZMax := V;
      end;
      Inc(Count);
    end;
  if FZMax - FZMin < ChartEpsilon then
  begin
    FZMin := 0;
    FZMax := 1;
  end;
end;

procedure TChartScatter3DProjSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'zcolumn') or SameText(ParamName, 'z') then
    FZColumn := Trim(Value)
  else if SameText(ParamName, 'depthx') then
  begin
    V := ChartStrToFloatDef(Value, FDepthX);
    if V >= 0 then
      FDepthX := V;
  end
  else if SameText(ParamName, 'depthy') then
  begin
    V := ChartStrToFloatDef(Value, FDepthY);
    if V >= 0 then
      FDepthY := V;
  end
  else if SameText(ParamName, 'level') then
    FLevel := EnsureRange(ChartStrToFloatDef(Value, FLevel), 0.0, 1.0)
  else if SameText(ParamName, 'drawstem') then
    FDrawStems := not (SameText(Value, '0') or SameText(Value, 'false') or
      SameText(Value, 'off'));
end;

function TChartScatter3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'zcolumn') or SameText(ParamName, 'z') then
    Result := FZColumn
  else if SameText(ParamName, 'depthx') then
    Result := ChartFormatNumber(FDepthX, 2)
  else if SameText(ParamName, 'depthy') then
    Result := ChartFormatNumber(FDepthY, 2)
  else if SameText(ParamName, 'level') then
    Result := ChartFormatNumber(FLevel, 3)
  else if SameText(ParamName, 'drawstem') then
    Result := ChartBoolText(FDrawStems)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartScatter3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  PL: TRectV2;
  PW, PH, SX, SY, Z: Double;
  W, FloorW: TVec3;
  StemColor: TDEColor;

  function DepthOf(const Row: Integer): Double;
  var
    V: Double;
  begin
    if (FZCol <> nil) and FZCol.HasValue(Row) then
    begin
      V := Ctx.Data.GetNumber(FZColumn, Row);
      Result := EnsureRange((V - FZMin) / (FZMax - FZMin), 0.0, 1.0);
    end
    else
      Result := FLevel;
  end;

begin
  Count := Ctx.Data.RowCount;
  if Count < 1 then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Ctx.Scene.Space.SetupAxonometric(PL, 0, ChartProjDepthFitX(PL, FDepthX), 0,
    ChartProjDepthFitY(PL, FDepthY), FDepthX, FDepthY);
  StemColor := ChartColorAlpha(Color, 0.30);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    SX := Ctx.XAxis.ValueToPixel(XValue(i));
    SY := Ctx.YAxis.ValueToPixel(YValue(i));
    Z := DepthOf(i);
    W := ChartV3((SX - PL[0, 0]) / PW, (PL[1, 1] - SY) / PH, Z);
    if FDrawStems then
    begin
      { The stem is what makes the height readable once the markers are not all
        on one plane: it lands on the floor at the same x and the same depth. }
      FloorW := ChartV3(W[0], (PL[1, 1] - Ctx.YAxis.ValueToPixel(0)) / PH, Z);
      if W[1] - FloorW[1] > 1 / PH then
        Ctx.Scene.AddLine3D(FloorW, W, StemColor, 1.0);
    end;
    Ctx.Scene.AddMarker3D(W, Marker, MarkerSize, Color,
      ChartColorLighten(Color, 0.5), 0.8);
  end;

  Ctx.Scene.Flush;
end;

{ ---------------------------------------------------------------------------- }
{ area3dproj and ribbon3dproj                                                   }
{ ---------------------------------------------------------------------------- }

{ The shared band geometry: a top edge and a bottom edge (at the base value) in
  world space, extruded from depth Z0 to Z1. The front and back faces are the
  whole band; the two walls follow the edges segment by segment, so the result is
  a closed solid the painter can sort against everything else on the chart. }
procedure ChartProjBandFaces(const Sc: TChartScene; const Top, Bottom: TArrayVec3;
  const Z0, Z1: Double; const FaceFill, BackFill, WallFill, Edge: TDEColor;
  const Outline, Smooth: Boolean; const Width: Double);
var
  k, N: Integer;
  Poly, Back: TArrayVec3;
  WallEdge: TDEColor;

  function Lift(const P: TVec3; const Z: Double): TVec3;
  begin
    Result := ChartV3(P[0], P[1], Z);
  end;

begin
  N := Length(Top);
  if N < 2 then
    Exit;
  { The walls are filled but never stroked: each segment would draw its own
    outline and the band would read as a row of slanted slats instead of one
    body. The front and back faces keep the stroke, so the silhouette survives. }
  WallEdge := ChartColorAlpha(WallFill, 0);

  SetLength(Poly, N + Length(Bottom));
  for k := 0 to N - 1 do
    Poly[k] := Lift(Top[k], Z0);
  for k := 0 to Length(Bottom) - 1 do
    Poly[N + k] := Lift(Bottom[Length(Bottom) - 1 - k], Z0);
  ChartProjFace(Sc, Poly, FaceFill, Edge, Width);

  SetLength(Back, N + Length(Bottom));
  for k := 0 to N - 1 do
    Back[k] := Lift(Top[k], Z1);
  for k := 0 to Length(Bottom) - 1 do
    Back[N + k] := Lift(Bottom[Length(Bottom) - 1 - k], Z1);
  ChartProjFace(Sc, Back, BackFill, Edge, Width);

  { Top wall: from the front top edge back to the far one. }
  for k := 0 to N - 2 do
  begin
    SetLength(Poly, 4);
    Poly[0] := Lift(Top[k], Z0);
    Poly[1] := Lift(Top[k + 1], Z0);
    Poly[2] := Lift(Top[k + 1], Z1);
    Poly[3] := Lift(Top[k], Z1);
    ChartProjFace(Sc, Poly, WallFill, WallEdge, 0);
  end;

  { Bottom wall, the same trip along the base edge. }
  for k := 0 to Length(Bottom) - 2 do
  begin
    SetLength(Poly, 4);
    Poly[0] := Lift(Bottom[k], Z0);
    Poly[1] := Lift(Bottom[k + 1], Z0);
    Poly[2] := Lift(Bottom[k + 1], Z1);
    Poly[3] := Lift(Bottom[k], Z1);
    ChartProjFace(Sc, Poly, WallFill, WallEdge, 0);
  end;

  if Outline then
  begin
    SetLength(Poly, N);
    for k := 0 to N - 1 do
      Poly[k] := Lift(Top[k], Z0);
    if Smooth then
      Sc.AddPolyline3D(Poly, Edge, Width, False);
  end;
end;

constructor TChartArea3DProjSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.62;
end;

function TChartArea3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'area3dproj';
end;

procedure TChartArea3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Value, Base, YTop, YBase: Double;
  PL: TRectV2;
  PW, PH: Double;
  Tops, Bottoms: TArrayVec3;
  Fill, BackFill, WallFill, Edge: TDEColor;

  function World(const SX, SY, Z: Double): TVec3;
  begin
    Result := ChartV3((SX - PL[0, 0]) / PW, (PL[1, 1] - SY) / PH, Z);
  end;

  procedure Run;
  var
    k: Integer;
    Poly: TArrayVec3;
  begin
    if Length(Tops) >= 2 then
      ChartProjBandFaces(Ctx.Scene, Tops, Bottoms, 0, 1, Fill, BackFill,
        WallFill, Edge, FOutline, False, 1.0)
    else if Length(Tops) = 1 then
      Ctx.Scene.AddMarker3D(Tops[0], cmsCircle, 3, Fill, Edge, 0.5);
    SetLength(Tops, 0);
    SetLength(Bottoms, 0);
    k := 0;
  end;

begin
  { area3d stacks samples left to right; the projected build takes its depth
    frame from the series parameters so a caller can still tune the extrusion. }
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;
  Ctx.Scene.Space.SetupAxonometric(PL, 0, ChartProjDepthFitX(PL, 52), 0,
    ChartProjDepthFitY(PL, 30), 52, 30);

  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  BackFill := ChartColorLighten(Fill, 0.22);
  BackFill[3] := Fill[3];
  WallFill := ChartColorDarken(Fill, 0.25);
  WallFill[3] := Fill[3];
  Edge := ChartColorAlpha(Color, 0.85);

  Count := Ctx.Data.RowCount;
  SetLength(Tops, 0);
  SetLength(Bottoms, 0);
  YBase := Ctx.YAxis.ValueToPixel(FBaseValue);
  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
    begin
      Run;
      Continue;
    end;
    Value := YValue(i);
    if Stacked then
    begin
      Base := Ctx.Stack.BaseOf(EffectiveStackGroup, i, Value);
      Ctx.Stack.Add(EffectiveStackGroup, i, Value);
      YTop := Base + Value;
    end
    else
    begin
      { The projected band follows the same contract as area3d: the data value
        is the top edge, the base is the bottom edge. }
      Base := FBaseValue;
      YTop := Value;
    end;
    SetLength(Tops, Length(Tops) + 1);
    Tops[High(Tops)] := World(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(YTop), 0);
    SetLength(Bottoms, Length(Bottoms) + 1);
    Bottoms[High(Bottoms)] := World(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(Base), 0);
  end;
  Run;

  Ctx.Scene.Flush;
end;

constructor TChartRibbon3DProjSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.72;
end;

function TChartRibbon3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'ribbon3dproj';
end;

{ `z` is the script's column key, so a band that wants to sit at a depth of its
  own says so with `slice`. Both names land on the same field. }
procedure TChartRibbon3DProjSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'slice') then
    FZ := ChartStrToFloatDef(Value, FZ);
end;

function TChartRibbon3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'slice') then
    Result := ChartFormatNumber(FZ, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartRibbon3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  PL: TRectV2;
  PW, PH, T, Z, Z0, Z1, Plate: Double;
  Tops, Zeros: TArrayVec3;
  Fill, BackFill, WallFill, Edge: TDEColor;

  function WorldAt(const SX, SY: Double): TVec3;
  begin
    Result := ChartV3((SX - PL[0, 0]) / PW, (PL[1, 1] - SY) / PH, Z);
  end;

begin
  Count := Ctx.Data.RowCount;
  if Count < 1 then
    Exit;
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  if FDepthX < 0 then
    FDepthX := 52;
  if FDepthY < 0 then
    FDepthY := 30;
  Ctx.Scene.Space.SetupAxonometric(PL, 0, ChartProjDepthFitX(PL, FDepthX), 0,
    ChartProjDepthFitY(PL, FDepthY), FDepthX, FDepthY);

  { The ribbon's own slice, exactly as ribbon3d computes it, so a ribbon page
    keeps its depth order once the bands become world plates. }
  if FZMax <= FZMin then
    T := 1
  else
    T := EnsureRange((FZ - FZMin) / (FZMax - FZMin), 0.0, 1.0);
  Z := T;

  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  WallFill := ChartColorDarken(Fill, 0.20);
  WallFill[3] := Fill[3];
  Edge := ChartColorAlpha(Color, 0.85);

  SetLength(Tops, 0);
  SetLength(Zeros, 0);
  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    SetLength(Tops, Length(Tops) + 1);
    Tops[High(Tops)] := WorldAt(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(YValue(i)));
    SetLength(Zeros, Length(Zeros) + 1);
    Zeros[High(Zeros)] := WorldAt(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(0));
  end;
  if Length(Tops) < 2 then
    Exit;

  { The plate: the band face at the slice, a back face a little deeper, and the
    two walls between them. A single plane would have no wall at all once the
    painter gets it, because the curtain would be coplanar with the fill; giving
    the ribbon a thickness is what makes its top edge read as an edge. }
  Plate := 0.15;
  Z0 := Z;
  Z1 := Z + Plate;
  if Z1 > 1 then
  begin
    Z1 := 1;
    Z0 := 1 - Plate;
  end;
  BackFill := ChartColorLighten(Fill, 0.24);
  BackFill[3] := Fill[3];
  ChartProjBandFaces(Ctx.Scene, Tops, Zeros, Z0, Z1, Fill, BackFill, WallFill,
    Edge, True, False, 1.0);

  if Marker <> cmsNone then
    for i := 0 to High(Tops) do
      Ctx.Scene.AddMarker3D(Tops[i], Marker, MarkerSize, Color, Color, 0);

  Ctx.Scene.Flush;
end;

{ ---------------------------------------------------------------------------- }
{ scatter3d                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartScatter3DSeries.Create;
begin
  inherited Create;
  FDepth := 9;
  Marker := cmsCircle;
  MarkerSize := 5.0;
end;

function TChartScatter3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'scatter3d';
end;

function TChartScatter3DSeries.RequiresZeroBase: Boolean;
begin
  Result := False;
end;

procedure TChartScatter3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'depth') then
  begin
    V := ChartStrToFloatDef(Value, FDepth);
    if V >= 0 then
      FDepth := V;
  end;
end;

function TChartScatter3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FDepth, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartScatter3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  Off: TVec2;
  P, FloorP: TVec2;
  Shadow: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  Off := ChartVec(FDepth, -FDepth * 0.55);
  Shadow := ChartColorAlpha(Ctx.Theme.TextColor, 0.16);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;
    FloorP := ChartVec(Ctx.XAxis.ValueToPixel(XValue(i)),
      Ctx.YAxis.ValueToPixel(YValue(i)));
    Chart3DCircle(Ctx.Scene, FloorP, MarkerSize * 1.05, MarkerSize * 0.42, Shadow, 0, True, 16);
    P := ChartVec(FloorP[0] + Off[0], FloorP[1] + Off[1]);
    Chart3DMarker(Ctx.Scene, P, cmsCircle, MarkerSize, Color,
      ChartColorLighten(Color, 0.55), 0.9);
  end;
end;

initialization
  RegisterChartSeries('area3d', TChartArea3DSeries);
  RegisterChartSeries('ribbon3d', TChartRibbon3DSeries);
  RegisterChartSeries('surface3d', TChartSurface3DSeries);
  RegisterChartSeries('surface3dproj', TChartSurface3DProjSeries);
  RegisterChartSeries('mesh3d', TChartMesh3DSeries);
  RegisterChartSeries('contour3d', TChartContour3DSeries);
  RegisterChartSeries('ridge3d', TChartRidge3DSeries);
  RegisterChartSeries('cloud3d', TChartCloud3DSeries);
  RegisterChartSeries('scatter3d', TChartScatter3DSeries);
  RegisterChartSeries('area3dproj', TChartArea3DProjSeries);
  RegisterChartSeries('ribbon3dproj', TChartRibbon3DProjSeries);
  RegisterChartSeries('scatter3dproj', TChartScatter3DProjSeries);
  RegisterChartSeries('mesh3dproj', TChartMesh3DProjSeries);
  RegisterChartSeries('contour3dproj', TChartContour3DProjSeries);
  RegisterChartSeries('ridge3dproj', TChartRidge3DProjSeries);
  RegisterChartSeries('cloud3dproj', TChartCloud3DProjSeries);

end.