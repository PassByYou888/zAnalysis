{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Project3D                                             * }
{ * Real-projection build of the extruded bar family.                         * }
{ *                                                                           * }
{ * The older bar3d/bars3d types build their solids in screen space: a bar    * }
{ * front is a screen rectangle and the depth is a fixed pixel offset. That    * }
{ * keeps the axes and the labels untouched, but a solid cannot be lit by      * }
{ * its true normals, cannot be sorted by its true depth and cannot be         * }
{ * orbited.                                                                  * }
{ *                                                                           * }
{ * This unit adds the second build of the same idea: the series places its    * }
{ * box in world coordinates, hands it to TChartScene.AddBox3D and lets the    * }
{ * space project it. Only a series that opts in pays the projection cost, so  * }
{ * the switch from the old build to the new one can happen one type at a       * }
{ * time.                                                                     * }
{ *                                                                           * }
{ * bar3dproj   one projected box per row, grouped slots like bar3d           * }
{ * bars3dproj  one projected box per matrix cell, one depth layer per grid z  * }
{ * waterfall3dproj  the same cells, each based on its layer's running total  * }
{ * voxel3dproj  a cube per cell at the value height, one depth layer per grid z * }
{ * funnel3dproj  one trapezoid prism per stage, stacked top to bottom        * }
{ *                                                                           * }
{ * bar3dproj parameters: barwidth, barborder, borderwidth, depthz (box        * }
{ * thickness in world depth units), depthx and depthy (screen travel per      * }
{ * depth unit).                                                              * }
{ * bars3dproj parameters: the whole grid set (zcolumn, xlabels, zlabels,      * }
{ * showframe, showlabels, depthx, depthy) plus barwidth, zbarwidth (thickness  * }
{ * of one layer as a fraction of the layer step), barborder and borderwidth.  * }
{ * waterfall3dproj parameters: the grid set plus barwidth, fillalpha,          * }
{ * borderwidth. voxel3dproj parameters: the grid set plus cube, fillalpha,     * }
{ * lowcolor, highcolor. funnel3dproj parameters: gap, depthz (alias           * }
{ * thickness), depthx, depthy, showlabels, showvalues, centertext, labelsize, * }
{ * fillalpha.                                                              * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Project3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Space,
  Z.DrawEngine.Chart.Scene, Z.DrawEngine.Chart.Depth3D,
  { The projected cylinder reuses the disc family's face helper and ring
    builder instead of carrying a second copy of the ellipse maths. ProjectDisc
    never uses this unit, so the reference stays one-way. }
  Z.DrawEngine.Chart.ProjectDisc;

type
  { 'bar3dproj': the projected build of bar3d. Same grouping rules, but every
    bar is a world-space box instead of a screen rectangle plus an offset. }
  TChartBar3DProjSeries = class(TChartSeries)
  private
    FBarWidth: Double;
    FBarBorder: Boolean;
    FBorderWidth: Double;
    FDepthZ: Double;
    FDepthX: Double;
    FDepthY: Double;
    { True: the frame is stretched so the depth band stays inside the plot.
      False: the plain 0..1 world of the first projected builds. }
    FDepthFit: Boolean;
    function BandHalfWidth(const Ctx: TChartDrawContext; const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    function IsBarLike: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'stack1003dproj': the percentage stack in world space. The axis spans
    0..100 and every category fills one band; the boxes are queued in the
    projected scene, so they sort by depth like every other projected family. }
  TChartStack1003DProjSeries = class(TChartBar3DProjSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'cylinder3dproj': bar3d's columns as round columns instead of boxes. The
    cross-section is an ellipse in the depth plane, so the body is a prism whose
    side normals curve through the light; the top cap is one fan polygon. Slots,
    stacking and the depth band follow bar3dproj exactly. }
  TChartCylinder3DProjSeries = class(TChartBar3DProjSeries)
  private
    FSides: Integer;
    FCapLighten: Double;
    { Radius ratio of the top face. 1 is a true column; below 1 the body
      narrows as it rises, which is what cone3dproj uses. }
    FTaper: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'cone3dproj': the same column with a narrowed top. The foot keeps the band
    width and the apex keeps some radius (taper 0.42), so it reads as a cone
    that still belongs to its category instead of a spike. }
  TChartCone3DProjSeries = class(TChartCylinder3DProjSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
  end;

  { 'pyramid3dproj': four sides and no top radius, so the cone becomes a square
    pyramid standing on its own foot. A square puts one corner at the camera and
    two on the diagonal, which is what reads as a pyramid from the standard
    orbit angles. }
  TChartPyramid3DProjSeries = class(TChartCone3DProjSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
  end;

  { 'bars3dproj': the projected build of bars3d. The matrix, the floor frame
    and the axis labels stay exactly where the old build puts them; only the
    cells move into world space, so the painter sorts them by true depth
    instead of by the back-to-front loop the screen build needs. }
  TChartBars3DProjSeries = class(TChartGrid3DSeries)
  private
    FBarWidth: Double;
    FZBarWidth: Double;
    FBarBorder: Boolean;
    FBorderWidth: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'waterfall3dproj': the projected build of waterfall3d. Each cell is a box
    from the running total of its layer to the running total plus its own
    value, so the staircase is the same and the painter can sort it. }
  TChartWaterfall3DProjSeries = class(TChartGrid3DSeries)
  private
    FBarWidth: Double;
    FFillAlpha: Double;
    FBorderWidth: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    { The running total per layer is what has to fit the axis, not a single
      cell, so the range is widened the way the screen build does it. }
    procedure UpdateRange(const AData: TChartDataTable;
      var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'voxel3dproj': the projected build of voxel3d. The cube keeps its side from
    the band width and sits at the value height with a stem down to the floor,
    but it now owns a real depth position, so cubes of different layers no
    longer have to be drawn in a fixed order. }
  TChartVoxel3DProjSeries = class(TChartGrid3DSeries)
  private
    FCube: Double;
    FFillAlpha: Double;
    FLowColor: TDEColor;
    FHighColor: TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'funnel3dproj': the projected build of funnel3d. The flat build fakes a
    solid with a side parallelogram; here every stage is a real trapezoid prism
    (front, back, top, bottom and the two slanted sides), so the painter sorts
    the stages by depth and the light shades each face from its own normal.

    The world box is the same 0..1 square the axes family uses: x runs across
    the stage, y up the stack, z from the front plane into the depth. }
  TChartFunnel3DProjSeries = class(TChartSeries)
  private
    FGap: Double;
    FDepthZ: Double;
    FDepthX: Double;
    FDepthY: Double;
    FDepthFit: Boolean;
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
      const Default: SystemString): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

{ World depth span of one layer in a projected grid: ZBase is where the layer
  starts, ZThick how deep it is. The thickness is a fraction of the layer pitch
  and the far layer's back face lands on the frame edge, so no layer paints
  past depth 1 and the floor rails still line up with the layer positions. }
procedure ChartProjLayerSpan(const Layers, Index: Integer; const ThickRatio: Double;
  out ZBase, ZThick: Double);
var
  Pitch, Span: Double;
begin
  if Layers > 1 then
    Pitch := 1 / (Layers - 1)
  else
    Pitch := 0;
  ZThick := Pitch * EnsureRange(ThickRatio, 0.05, 1.0);
  Span := 1 - ZThick;
  if Span < 0 then
    Span := 0;
  if Layers > 1 then
    ZBase := Index * Pitch * Span
  else
    ZBase := 0;
end;

constructor TChartBar3DProjSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.72;
  FBarBorder := True;
  FBorderWidth := 1.0;
  { A tenth of a depth unit is a plate, a fifth reads as a solid bar. }
  FDepthZ := 0.20;
  FDepthX := 26;
  FDepthY := 20;
  FDepthFit := True;
  Marker := cmsNone;
end;

function TChartBar3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'bar3dproj';
end;

function TChartBar3DProjSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartBar3DProjSeries.IsBarLike: Boolean;
begin
  Result := True;
end;

procedure TChartBar3DProjSeries.SetParam(const ParamName, Value: SystemString);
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
  end
  else if SameText(ParamName, 'depthz') then
  begin
    V := ChartStrToFloatDef(Value, FDepthZ);
    if V >= 0 then
      FDepthZ := V;
  end
  else if SameText(ParamName, 'depthx') then
  begin
    V := ChartStrToFloatDef(Value, FDepthX);
    FDepthX := V;
  end
  else if SameText(ParamName, 'depthy') then
  begin
    V := ChartStrToFloatDef(Value, FDepthY);
    FDepthY := V;
  end
  else if SameText(ParamName, 'depthfit') then
    FDepthFit := ChartStrToBoolDef(Value, FDepthFit);
end;

function TChartBar3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 3)
  else if SameText(ParamName, 'depthz') then
    Result := ChartFormatNumber(FDepthZ, 3)
  else if SameText(ParamName, 'depthx') then
    Result := ChartFormatNumber(FDepthX, 2)
  else if SameText(ParamName, 'depthy') then
    Result := ChartFormatNumber(FDepthY, 2)
  else if SameText(ParamName, 'depthfit') then
    Result := ChartBoolText(FDepthFit)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartBar3DProjSeries.BandHalfWidth(const Ctx: TChartDrawContext;
  const Row: Integer): Double;
var
  i, Count: Integer;
  X, Best, D: Double;
begin
  if Ctx.XAxis.Scale = casCategory then
    Exit(0.5);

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

procedure TChartBar3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, Base, X, Half, X0, X1, Y0, Y1, T: Double;
  BandLeft, BandRight, SlotWidth: Double;
  PL: TRectV2;
  PW, PH: Double;
  WX0, WX1, WY0, WY1: Double;
  Fill, Border: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  if Count = 0 then
    Exit;

  { The pass space starts flat for the screen-space families, so a projected
    series installs its own space over the plot rectangle. Depth 0 is the front
    plane where the axes live, depth 1 travels one depth unit up and to the
    right, exactly the direction bar3d fakes with its offset. }
  Ctx.Scene.Space.SetupAxonometric(Ctx.PlotRect, 0, ChartProjDepthFitX(Ctx.PlotRect, FDepthX, FDepthFit), 0, ChartProjDepthFitY(Ctx.PlotRect, FDepthY, FDepthFit), FDepthX, FDepthY);
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Fill := Color;
  Border := ChartColorDarken(Color, 0.40);

  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;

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

    X := (BandLeft + BandRight) * 0.5;
    Half := (BandRight - BandLeft) * FBarWidth * 0.5;

    X0 := Ctx.XAxis.ValueToPixel(X - Half);
    X1 := Ctx.XAxis.ValueToPixel(X + Half);
    Y0 := Ctx.YAxis.ValueToPixel(Base);
    Y1 := Ctx.YAxis.ValueToPixel(Base + Value);

    if X0 > X1 then
    begin
      T := X0; X0 := X1; X1 := T;
    end;
    if Y0 > Y1 then
    begin
      T := Y0; Y0 := Y1; Y1 := T;
    end;
    if Y1 - Y0 < 1 then
      Y1 := Y0 + 1;

    { Screen millimetres in, world fractions out: the axis owns the scale, so
      a projected box lands exactly on the tick the axis drew. }
    WX0 := (X0 - PL[0, 0]) / PW;
    WX1 := (X1 - PL[0, 0]) / PW;
    { Screen y grows downwards, world y grows upwards, so the two corners
      swap roles: the smaller screen y is the taller box. Sorting them keeps
      MinY below MaxY, which the face winding and the light both rely on. }
    WY0 := (PL[1, 1] - Y0) / PH;
    WY1 := (PL[1, 1] - Y1) / PH;
    if WY0 > WY1 then
    begin
      T := WY0; WY0 := WY1; WY1 := T;
    end;

    { The scene sorts on the depth the space reports, so a box queued here is
      ordered against the boxes of the neighbouring rows by its own depth. }
    Ctx.Scene.AddBox3D(WX0, WY0, 0, WX1, WY1, FDepthZ, Fill, Border,
      FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ stack1003dproj                                                              }
{ ---------------------------------------------------------------------------- }

constructor TChartStack1003DProjSeries.Create;
begin
  inherited Create;
  FBarBorder := True;
  { Same contract as stack1003d: the accumulator needs the stacked flag before
    it will total the siblings, otherwise the shares all read as zero. }
  Stacked := True;
end;

function TChartStack1003DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'stack1003dproj';
end;

function TChartStack1003DProjSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartStack1003DProjSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  X, Y: Double;
begin
  if not Valid then
    Exit;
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
      Stack.Add(EffectiveStackGroup, i, Y);
  end;
end;

procedure TChartStack1003DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, Total, Share, BaseShare, X, Half, X0, X1, Y0, Y1, T: Double;
  BandLeft, BandRight, SlotWidth: Double;
  PL: TRectV2;
  PW, PH: Double;
  WX0, WX1, WY0, WY1: Double;
  Fill, Border: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  if Count = 0 then
    Exit;

  Ctx.Scene.Space.SetupAxonometric(Ctx.PlotRect, 0,
    ChartProjDepthFitX(Ctx.PlotRect, FDepthX, FDepthFit), 0,
    ChartProjDepthFitY(Ctx.PlotRect, FDepthY, FDepthFit), FDepthX, FDepthY);
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Fill := Color;
  Border := ChartColorDarken(Color, 0.40);

  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;

    Total := Ctx.Stack.TotalOf(EffectiveStackGroup, i);
    Value := YValue(i);
    if Total > ChartEpsilon then
      Share := Abs(Value) / Total * 100
    else
      Share := 0;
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
      T := X0; X0 := X1; X1 := T;
    end;
    if Y0 > Y1 then
    begin
      T := Y0; Y0 := Y1; Y1 := T;
    end;
    if Y1 - Y0 < 1 then
      Y1 := Y0 + 1;

    WX0 := (X0 - PL[0, 0]) / PW;
    WX1 := (X1 - PL[0, 0]) / PW;
    WY0 := (PL[1, 1] - Y0) / PH;
    WY1 := (PL[1, 1] - Y1) / PH;
    if WY0 > WY1 then
    begin
      T := WY0; WY0 := WY1; WY1 := T;
    end;

    Ctx.Scene.AddBox3D(WX0, WY0, 0, WX1, WY1, FDepthZ, Fill, Border,
      FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ cylinder3dproj                                                              }
{ ---------------------------------------------------------------------------- }

constructor TChartCylinder3DProjSeries.Create;
begin
  inherited Create;
  FSides := 48;
  FCapLighten := 0.18;
  FTaper := 1.0;
  FBarWidth := 0.62;
  { A column needs a deeper band than a plate: the cap is an ellipse whose
    height comes straight from the z radius, so a tenth of a depth unit would
    flatten it into a line. Half a unit reads as a disc seen from above. }
  FDepthZ := 0.55;
  FDepthX := 34;
  FDepthY := 26;
end;

function TChartCylinder3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'cylinder3dproj';
end;

procedure TChartCylinder3DProjSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'sides') then
    FSides := EnsureRange(ChartStrToIntDef(Value, FSides), 6, 96)
  else if SameText(ParamName, 'caplighten') then
  begin
    V := ChartStrToFloatDef(Value, FCapLighten);
    FCapLighten := EnsureRange(V, 0.0, 0.6);
  end
  else if SameText(ParamName, 'taper') then
  begin
    V := ChartStrToFloatDef(Value, FTaper);
    FTaper := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartCylinder3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'sides') then
    Result := IntToStr(FSides)
  else if SameText(ParamName, 'caplighten') then
    Result := ChartFormatNumber(FCapLighten, 3)
  else if SameText(ParamName, 'taper') then
    Result := ChartFormatNumber(FTaper, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartCylinder3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots, N, K, J: Integer;
  Value, Base, X, Half, X0, X1, Y0, Y1, T: Double;
  BandLeft, BandRight, SlotWidth: Double;
  PL: TRectV2;
  PW, PH: Double;
  WX0, WX1, WY0, WY1, CX, RX, RXt, CZ, RZ, RZt, Angle, MidAngle, A0, A1, Gap: Double;
  Fill, Border, CapFill: TDEColor;
  Top, Bottom: array of TVec3;
  Face: TArrayVec3;
begin
  Count := Ctx.Data.RowCount;
  if Count = 0 then
    Exit;

  { Same stretched axonometric frame as the boxes, so a column and its
    neighbours agree on where the back plane is. }
  Ctx.Scene.Space.SetupAxonometric(Ctx.PlotRect, 0, ChartProjDepthFitX(Ctx.PlotRect, FDepthX, FDepthFit),
    0, ChartProjDepthFitY(Ctx.PlotRect, FDepthY, FDepthFit), FDepthX, FDepthY);
  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  Fill := Color;
  Border := ChartColorDarken(Color, 0.40);
  CapFill := ChartColorLighten(Color, FCapLighten);
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  N := Math.Max(8, FSides);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;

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

    X := (BandLeft + BandRight) * 0.5;
    Half := (BandRight - BandLeft) * FBarWidth * 0.5;

    X0 := Ctx.XAxis.ValueToPixel(X - Half);
    X1 := Ctx.XAxis.ValueToPixel(X + Half);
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
    if Y1 - Y0 < 1 then
      Y1 := Y0 + 1;

    WX0 := (X0 - PL[0, 0]) / PW;
    WX1 := (X1 - PL[0, 0]) / PW;
    WY0 := (PL[1, 1] - Y0) / PH;
    WY1 := (PL[1, 1] - Y1) / PH;
    if WY0 > WY1 then
    begin
      T := WY0;
      WY0 := WY1;
      WY1 := T;
    end;

    { A column stands with its front edge on the depth plane zero, so the base
      ellipse touches the floor line the axes drew instead of sinking through
      it. The depth radius is capped at half the band for the same reason: the
      column may not spill past the back plane. }
    CX := (WX0 + WX1) * 0.5;
    RX := (WX1 - WX0) * 0.5;
    RZ := RX;
    if FDepthX > ChartEpsilon then
      RZ := RX * PW / FDepthX;
    RZ := Math.Min(Math.Max(RZ, RX * 0.30), FDepthZ * 0.5);
    CZ := RZ;
    { Taper shrinks the top face only: the foot keeps the band width so a cone
      still reads as the same category as its neighbours. }
    RXt := RX * FTaper;
    RZt := RZ * FTaper;

    SetLength(Top, N);
    SetLength(Bottom, N);
    for K := 0 to N - 1 do
    begin
      Angle := 2 * Pi * K / N;
      Top[K] := ChartV3(CX + RXt * Cos(Angle), WY1, CZ + RZt * Sin(Angle));
      Bottom[K] := ChartV3(CX + RX * Cos(Angle), WY0, CZ + RZ * Sin(Angle));
    end;
    Gap := 0.28 * 2 * Pi / N;

    { The wall is one quad per side so the light can turn around the column;
      the outward hint is the mid angle of the side, not a measured normal.
      Each side is widened by a fraction of a step: two antialiased neighbours
      that merely touch leave a one pixel seam, and forty of those read as a
      striped barrel. The overlap paints the same fill twice, so it is invisible
      while the seams stop showing. }
    SetLength(Face, 4);
    for K := 0 to N - 1 do
    begin
      A0 := 2 * Pi * K / N - Gap;
      A1 := 2 * Pi * (K + 1) / N + Gap;
      MidAngle := 2 * Pi * (K + 0.5) / N;
      Face[0] := ChartV3(CX + RX * Cos(A0), WY0, CZ + RZ * Sin(A0));
      Face[1] := ChartV3(CX + RXt * Cos(A0), WY1, CZ + RZt * Sin(A0));
      Face[2] := ChartV3(CX + RXt * Cos(A1), WY1, CZ + RZt * Sin(A1));
      Face[3] := ChartV3(CX + RX * Cos(A1), WY0, CZ + RZ * Sin(A1));
      ChartDiscProjFace(Ctx.Scene, Face, ChartV3(Cos(MidAngle), 0, Sin(MidAngle)),
        Fill, DEColor(0, 0, 0, 0), 0);
    end;

    { Top cap as one ellipse ring, not a fan from the centre: a fan leaves
      seams radiating out of its apex, and a convex ring fills cleanly. It is
      queued last, and equal depths keep insertion order, so it lands on top of
      its own wall. }
    SetLength(Face, N);
    for K := 0 to N - 1 do
      Face[K] := Top[K];
    ChartDiscProjFace(Ctx.Scene, Face, ChartV3(0, 1, 0), CapFill, Border, FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ cone3dproj                                                                   }
{ ---------------------------------------------------------------------------- }

constructor TChartCone3DProjSeries.Create;
begin
  inherited Create;
  FTaper := 0.42;
  { A cone hides its foot less than a column does, so the band can be wider. }
  FBarWidth := 0.66;
end;

function TChartCone3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'cone3dproj';
end;

constructor TChartPyramid3DProjSeries.Create;
begin
  inherited Create;
  FSides := 4;
  FTaper := 0;
  { A four-sided foot covers less of the band than a round one at the same
    width, so it can be a little wider and still leave the neighbour visible. }
  FBarWidth := 0.72;
end;

function TChartPyramid3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'pyramid3dproj';
end;

{ ---------------------------------------------------------------------------- }
{ bars3dproj                                                                   }
{ ---------------------------------------------------------------------------- }

constructor TChartBars3DProjSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.60;
  { The thickness is a fraction of one layer step, so a layer never swallows
    the layer behind it. }
  FZBarWidth := 0.42;
  FBarBorder := True;
  FBorderWidth := 1.0;
  Marker := cmsNone;
end;

function TChartBars3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'bars3dproj';
end;

function TChartBars3DProjSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartBars3DProjSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'barwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'zbarwidth') then
  begin
    V := ChartStrToFloatDef(Value, FZBarWidth);
    FZBarWidth := EnsureRange(V, 0.05, 1.0);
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

function TChartBars3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'zbarwidth') then
    Result := ChartFormatNumber(FZBarWidth, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartBars3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, Layers: Integer;
  Band, Value, YBase, YTop, T: Double;
  PL: TRectV2;
  PW, PH: Double;
  WX0, WX1, WY0, WY1: Double;
  ZThick, ZBase: Double;
  Fill, Border: TDEColor;
  Centre: Double;
begin
  if Grid.IsEmpty then
    Exit;

  PL := Ctx.PlotRect;
  PW := PL[1, 0] - PL[0, 0];
  PH := PL[1, 1] - PL[0, 1];
  if (PW <= 1) or (PH <= 1) then
    Exit;

  { The grid's depth frame is one world depth unit: layer Z sits at
    Z / (Layers - 1) of it, which is the same pixel travel DrawFloor and
    DrawZLabels already put their rails at. }
  Ctx.Scene.Space.SetupAxonometric(PL, 0, DepthFitX(PL), 0,
    DepthFitY(PL), Depth.Dx, Depth.Dy);

  Layers := Grid.ZCount;
  Band := XBandPixels(Ctx);
  Border := ChartColorDarken(Color, 0.40);

  for Z := 0 to Layers - 1 do
  begin
    ChartProjLayerSpan(Layers, Z, FZBarWidth, ZBase, ZThick);
    { A faint tint per layer keeps the slabs apart even when the light flattens
      two faces to the same brightness. }
    Fill := ChartColorLighten(Color, 0.06 * (Layers - 1 - Z));
    YBase := Ctx.YAxis.ValueToPixel(0);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Value := Grid.Value(X, Z);
      YTop := Ctx.YAxis.ValueToPixel(Value);
      if YTop > YBase then
      begin
        T := YTop;
        YTop := YBase;
        YBase := T;
      end;

      Centre := XPixel(Ctx, X);
      WX0 := (Centre - Band * FBarWidth * 0.5 * 0.55 - PL[0, 0]) / PW;
      WX1 := (Centre + Band * FBarWidth * 0.5 * 0.55 - PL[0, 0]) / PW;
      if WX0 > WX1 then
      begin
        T := WX0; WX0 := WX1; WX1 := T;
      end;
      { Screen y grows downwards, world y grows upwards, so the two corners
        trade roles; the face winding and the light both need MinY < MaxY. }
      WY0 := (PL[1, 1] - YTop) / PH;
      WY1 := (PL[1, 1] - YBase) / PH;
      if WY0 > WY1 then
      begin
        T := WY0; WY0 := WY1; WY1 := T;
      end;
      if (WY1 - WY0) * PH < 1 then
        WY1 := WY0 + 1 / PH;

      Ctx.Scene.AddBox3D(WX0, WY0, ZBase, WX1, WY1, ZBase + ZThick,
        Fill, Border, FBorderWidth);
      YBase := Ctx.YAxis.ValueToPixel(0);
    end;
  end;

  { The floor frame and the labels are screen-space canvas calls, and the old
    build drew them after the cells so they stayed visible. Flushing the boxes
    first keeps that order: solids, then the frame on top. }
  Ctx.Scene.Flush;
  YBase := Ctx.YAxis.ValueToPixel(0);
  DrawFloor(Ctx, YBase);
  DrawXLabels(Ctx, YBase);
  DrawZLabels(Ctx, YBase);
end;

{ ---------------------------------------------------------------------------- }
{ waterfall3dproj                                                              }
{ ---------------------------------------------------------------------------- }

constructor TChartWaterfall3DProjSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.62;
  FFillAlpha := 0.92;
  FBorderWidth := 1.0;
  Marker := cmsNone;
end;

function TChartWaterfall3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'waterfall3dproj';
end;

function TChartWaterfall3DProjSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartWaterfall3DProjSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange;
  const Stack: TChartStackAccumulator);
var
  X, Z: Integer;
  Run: Double;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if Grid.IsEmpty then
    Exit;
  for Z := 0 to Grid.ZCount - 1 do
  begin
    Run := 0;
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Run := Run + Grid.Value(X, Z);
      YRange.Include(Run);
    end;
  end;
end;

procedure TChartWaterfall3DProjSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'barwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.05, 1.0);
  end
  else if SameText(ParamName, 'borderwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBorderWidth);
    if V >= 0 then
      FBorderWidth := V;
  end;
end;

function TChartWaterfall3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartWaterfall3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, Layers: Integer;
  Band, Running, Value, YBase, YTop, T: Double;
  PL: TRectV2;
  PW, PH: Double;
  WX0, WX1, WY0, WY1: Double;
  ZBase, ZThick: Double;
  Fill, Border: TDEColor;
  Centre: Double;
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
  Layers := Grid.ZCount;
  Band := XBandPixels(Ctx);
  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  Border := ChartColorDarken(Color, 0.40);

  for Z := 0 to Layers - 1 do
  begin
    { One step of the staircase: the layer's running total is the base of the
      next box, so the column never restarts at zero. }
    ChartProjLayerSpan(Layers, Z, 0.55, ZBase, ZThick);
    Running := 0;
    YBase := Ctx.YAxis.ValueToPixel(0);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Value := Grid.Value(X, Z);
      YTop := Ctx.YAxis.ValueToPixel(Running);
      YBase := Ctx.YAxis.ValueToPixel(Running + Value);
      Running := Running + Value;
      if YTop > YBase then
      begin
        T := YTop;
        YTop := YBase;
        YBase := T;
      end;

      Centre := XPixel(Ctx, X);
      WX0 := (Centre - Band * FBarWidth * 0.5 - PL[0, 0]) / PW;
      WX1 := (Centre + Band * FBarWidth * 0.5 - PL[0, 0]) / PW;
      if WX0 > WX1 then
      begin
        T := WX0; WX0 := WX1; WX1 := T;
      end;
      WY0 := (PL[1, 1] - YTop) / PH;
      WY1 := (PL[1, 1] - YBase) / PH;
      if WY0 > WY1 then
      begin
        T := WY0; WY0 := WY1; WY1 := T;
      end;
      if (WY1 - WY0) * PH < 1 then
        WY1 := WY0 + 1 / PH;

      Ctx.Scene.AddBox3D(WX0, WY0, ZBase, WX1, WY1, ZBase + ZThick,
        Fill, Border, FBorderWidth);
    end;
  end;

  Ctx.Scene.Flush;
  YBase := Ctx.YAxis.ValueToPixel(0);
  DrawFloor(Ctx, YBase);
  DrawXLabels(Ctx, YBase);
  DrawZLabels(Ctx, YBase);
end;

{ ---------------------------------------------------------------------------- }
{ voxel3dproj                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartVoxel3DProjSeries.Create;
begin
  inherited Create;
  FCube := 0.50;
  FFillAlpha := 0.92;
  FLowColor := ChartColorHex('#214A7A');
  FHighColor := ChartColorHex('#FFB03A');
  Marker := cmsNone;
end;

function TChartVoxel3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'voxel3dproj';
end;

function TChartVoxel3DProjSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartVoxel3DProjSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'cube') or SameText(ParamName, 'cubesize') then
  begin
    V := ChartStrToFloatDef(Value, FCube);
    FCube := EnsureRange(V, 0.1, 1.0);
  end
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end
  else if SameText(ParamName, 'lowcolor') then
    FLowColor := ChartStrToColorDef(Value, FLowColor)
  else if SameText(ParamName, 'highcolor') then
    FHighColor := ChartStrToColorDef(Value, FHighColor);
end;

function TChartVoxel3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'cube') then
    Result := ChartFormatNumber(FCube, 3)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'lowcolor') then
    Result := ChartColorToHex(FLowColor)
  else if SameText(ParamName, 'highcolor') then
    Result := ChartColorToHex(FHighColor)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartVoxel3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z, Layers: Integer;
  Band, V, Ratio, Side, YBase, YTop, MaxV, T: Double;
  PL: TRectV2;
  PW, PH: Double;
  WX0, WX1, WY0, WY1: Double;
  ZBase, ZThick: Double;
  Fill, Border: TDEColor;
  Centre: Double;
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
  Layers := Grid.ZCount;
  Band := XBandPixels(Ctx);
  MaxV := Grid.MaxValue;
  if MaxV <= ChartEpsilon then
    MaxV := 1;
  Side := Band * FCube;
  Border := ChartColorAlpha(Ctx.Theme.AxisColor, 0.35);
  YBase := Ctx.YAxis.ValueToPixel(0);

  for Z := 0 to Layers - 1 do
  begin
    { The cube keeps the screen side it has in the screen build, so a voxel
      grid still reads as a grid of equal cubes; only its depth is new. }
    ChartProjLayerSpan(Layers, Z, FCube, ZBase, ZThick);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      V := Grid.Value(X, Z);
      Ratio := EnsureRange(V / MaxV, 0.0, 1.0);
      Fill := ChartColorRamp(FLowColor, FHighColor, Ratio);
      Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha * Fill[3]);

      YTop := Ctx.YAxis.ValueToPixel(V);
      if YTop > YBase then
        YTop := YBase;
      if (YBase - YTop) < 1 then
        YTop := YBase - 1;

      Centre := XPixel(Ctx, X);
      WX0 := (Centre - Side * 0.5 - PL[0, 0]) / PW;
      WX1 := (Centre + Side * 0.5 - PL[0, 0]) / PW;
      if WX0 > WX1 then
      begin
        T := WX0; WX0 := WX1; WX1 := T;
      end;
      { The cube hangs from the value height down by its own side, and the
        stem runs from its bottom centre to the floor of the same cell. }
      WY0 := (PL[1, 1] - YTop) / PH;
      WY1 := (PL[1, 1] - (YTop + Math.Max(1, Side))) / PH;
      if WY0 > WY1 then
      begin
        T := WY0; WY0 := WY1; WY1 := T;
      end;

      Ctx.Scene.AddBox3D(WX0, WY0, ZBase, WX1, WY1, ZBase + ZThick,
        Fill, Border, 1.0);
      Ctx.Scene.AddLine3D(ChartV3((WX0 + WX1) * 0.5, WY1, ZBase + ZThick * 0.5),
        ChartV3((WX0 + WX1) * 0.5, (PL[1, 1] - YBase) / PH,
        ZBase + ZThick * 0.5), ChartColorAlpha(Ctx.Theme.AxisColor, 0.30), 1.0);
    end;
  end;

  Ctx.Scene.Flush;
  DrawFloor(Ctx, YBase);
  DrawXLabels(Ctx, YBase);
  DrawZLabels(Ctx, YBase);
end;

{ ---------------------------------------------------------------------------- }
{ funnel3dproj                                                                 }
{ ---------------------------------------------------------------------------- }

constructor TChartFunnel3DProjSeries.Create;
begin
  inherited Create;
  { Gap is a fraction of one stage height, not a pixel count: the stack fills
    the plot whatever the height is. }
  FGap := 0.06;
  FDepthZ := 0.42;
  FDepthX := 26;
  FDepthY := 22;
  FDepthFit := True;
  FShowLabels := True;
  FShowValues := True;
  FLabelSize := 0;
  FFillAlpha := 1.0;
  Marker := cmsNone;
end;

function TChartFunnel3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'funnel3dproj';
end;

function TChartFunnel3DProjSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartFunnel3DProjSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Theme.PaletteCount);
  for i := 0 to Theme.PaletteCount - 1 do
    FPalette[i] := Theme.Colors[i];
end;

procedure TChartFunnel3DProjSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'gap') then
  begin
    V := ChartStrToFloatDef(Value, FGap);
    FGap := EnsureRange(V, 0.0, 0.5);
  end
  else if SameText(ParamName, 'depthz') or SameText(ParamName, 'thickness') then
  begin
    V := ChartStrToFloatDef(Value, FDepthZ);
    FDepthZ := EnsureRange(V, 0.0, 0.95);
  end
  else if SameText(ParamName, 'depthx') then
    FDepthX := ChartStrToFloatDef(Value, FDepthX)
  else if SameText(ParamName, 'depthy') then
    FDepthY := ChartStrToFloatDef(Value, FDepthY)
  else if SameText(ParamName, 'depthfit') then
    FDepthFit := ChartStrToBoolDef(Value, FDepthFit)
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    FShowValues := ChartStrToBoolDef(Value, FShowValues)
  else if SameText(ParamName, 'centertext') then
    FCenterText := Value
  else if SameText(ParamName, 'labelsize') or SameText(ParamName, 'fontsize') then
    FLabelSize := ChartStrToFloatDef(Value, FLabelSize)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
  begin
    V := ChartStrToFloatDef(Value, FFillAlpha);
    FFillAlpha := EnsureRange(V, 0.0, 1.0);
  end;
end;

function TChartFunnel3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'gap') then
    Result := ChartFormatNumber(FGap, 3)
  else if SameText(ParamName, 'depthz') or SameText(ParamName, 'thickness') then
    Result := ChartFormatNumber(FDepthZ, 3)
  else if SameText(ParamName, 'depthx') then
    Result := ChartFormatNumber(FDepthX, 2)
  else if SameText(ParamName, 'depthy') then
    Result := ChartFormatNumber(FDepthY, 2)
  else if SameText(ParamName, 'depthfit') then
    Result := ChartBoolText(FDepthFit)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'showvalues') then
    Result := ChartBoolText(FShowValues)
  else if SameText(ParamName, 'centertext') then
    Result := FCenterText
  else if SameText(ParamName, 'labelsize') or SameText(ParamName, 'fontsize') then
    Result := ChartFormatNumber(FLabelSize, 2)
  else if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartFunnel3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, N, Count, Layer: Integer;
  Values: array of Double;
  StageLabels: TChartStringArray;
  MaxV, Total, Gap, StageH, Size, Top, Bottom, W0, W1, HalfW, ZF, ZB: Double;
  Centre, LX0, RX0, LX1, RX1: Double;
  Face: TArrayVec3;
  Fill, Wall, Edge: TDEColor;
  MidText: SystemString;
begin
  if YColumnRef = nil then
    Exit;

  { Stages first: one value and one label per row, in row order, top to bottom
    exactly like the screen build. }
  Count := YColumnRef.RowCount;
  SetLength(Values, 0);
  SetLength(StageLabels, 0);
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
    SetLength(StageLabels, N + 1);
    StageLabels[N] := ChartColumnText(XColumnRef, i);
    if Values[N] > MaxV then
      MaxV := Values[N];
    Total := Total + Values[N];
  end;
  if Length(Values) = 0 then
    Exit;
  if MaxV <= ChartEpsilon then
    Exit;

  N := Length(Values);

  { Same axonometric frame the grid family uses, so the two deaths that matter
    (the depth travel and the light direction) are the ones the other projected
    types already agree on. }
  Ctx.Scene.Space.SetupAxonometric(Ctx.PlotRect, 0, ChartProjDepthFitX(Ctx.PlotRect, FDepthX, FDepthFit), 0, ChartProjDepthFitY(Ctx.PlotRect, FDepthY, FDepthFit), FDepthX, FDepthY);

  Size := FLabelSize;
  if Size <= 0 then
    Size := Ctx.Theme.FontSize;
  { The funnel keeps a margin on both sides of the plot: the widest stage still
    has room for its border and the labels sit inside the trapezoid. }
  Gap := FGap;
  StageH := (0.92 - Gap * (N - 1)) / N;
  { The funnel is centred on x = 0.5, not on x = 0: the world frame maps 0..1
    onto the plot, so an unshifted trapezoid would hang off the left edge and
    lose half of itself to the clip. }
  Centre := 0.5;

  ZF := 0;
  ZB := FDepthZ;

  for Layer := 0 to N - 1 do
  begin
    Top := 0.96 - Layer * (StageH + Gap);
    Bottom := Top - StageH;
    HalfW := 0.78 * Values[Layer] / MaxV * 0.5;
    W0 := HalfW;
    if Layer < N - 1 then
      W1 := 0.78 * Values[Layer + 1] / MaxV * 0.5
    else
      W1 := HalfW * 0.92;

    LX0 := Centre - W0;
    RX0 := Centre + W0;
    LX1 := Centre - W1;
    RX1 := Centre + W1;

    if Layer < Length(FPalette) then
      Fill := FPalette[Layer]
    else
      Fill := Color;
    Fill := ChartColor(Fill[0], Fill[1], Fill[2], Fill[3] * FFillAlpha);
    Wall := ChartColorDarken(Fill, 0.30);
    Edge := ChartColorDarken(Fill, 0.20);

    { Front trapezoid, ordered bottom-left, bottom-right, top-right, top-left:
      the same winding AddBox3D uses for its -Z face, so the backface test and
      the light agree without a second convention. }
    SetLength(Face, 4);
    Face[0] := ChartV3(LX1, Bottom, ZF);
    Face[1] := ChartV3(RX1, Bottom, ZF);
    Face[2] := ChartV3(RX0, Top, ZF);
    Face[3] := ChartV3(LX0, Top, ZF);
    Ctx.Scene.AddPolygon3D(Face, Fill, Edge, 0.9);

    { Back face, reversed. }
    Face[0] := ChartV3(LX0, Top, ZB);
    Face[1] := ChartV3(RX0, Top, ZB);
    Face[2] := ChartV3(RX1, Bottom, ZB);
    Face[3] := ChartV3(LX1, Bottom, ZB);
    Ctx.Scene.AddPolygon3D(Face, Wall, Wall, 0.9);

    { Top face (the wide edge) and bottom face (the narrow edge). }
    Face[0] := ChartV3(LX0, Top, ZF);
    Face[1] := ChartV3(RX0, Top, ZF);
    Face[2] := ChartV3(RX0, Top, ZB);
    Face[3] := ChartV3(LX0, Top, ZB);
    Ctx.Scene.AddPolygon3D(Face, ChartColorLighten(Fill, 0.18), Wall, 0.9);

    Face[0] := ChartV3(LX1, Bottom, ZF);
    Face[1] := ChartV3(LX1, Bottom, ZB);
    Face[2] := ChartV3(RX1, Bottom, ZB);
    Face[3] := ChartV3(RX1, Bottom, ZF);
    Ctx.Scene.AddPolygon3D(Face, ChartColorDarken(Fill, 0.42), Wall, 0.9);

    { The two slanted sides: these are what make the stage read as a solid
      instead of a plate. }
    Face[0] := ChartV3(LX1, Bottom, ZF);
    Face[1] := ChartV3(LX0, Top, ZF);
    Face[2] := ChartV3(LX0, Top, ZB);
    Face[3] := ChartV3(LX1, Bottom, ZB);
    Ctx.Scene.AddPolygon3D(Face, ChartColorDarken(Fill, 0.24), Wall, 0.9);

    Face[0] := ChartV3(RX1, Bottom, ZF);
    Face[1] := ChartV3(RX1, Bottom, ZB);
    Face[2] := ChartV3(RX0, Top, ZB);
    Face[3] := ChartV3(RX0, Top, ZF);
    Ctx.Scene.AddPolygon3D(Face, ChartColorDarken(Fill, 0.16), Wall, 0.9);

    { The label belongs to the front face, so it is queued a hair in front of it
      and the painter keeps it on top of its own stage. }
    MidText := '';
    if FShowLabels then
      MidText := StageLabels[Layer];
    if FShowValues then
    begin
      if Total > 0 then
        MidText := Trim(MidText + ' ' + Format('%.0f (%.1f%%)',
          [Values[Layer], Values[Layer] / Total * 100]))
      else
        MidText := Trim(MidText + ' ' + Format('%.0f', [Values[Layer]]));
    end;
    if MidText <> '' then
      Ctx.Scene.AddText3D(ChartV3(Centre, (Top + Bottom) * 0.5, ZF - 0.02), MidText,
        Size, ChartContrastColor(Fill, Ctx.Theme.TextColor), ctaCenter, ctbMiddle);
  end;

  Ctx.Scene.Flush;

  if FCenterText <> '' then
    Ctx.Scene.AddText3D(ChartV3(Centre, 0.5, ZF - 0.02), FCenterText, Size,
      Ctx.Theme.SubtitleColor, ctaCenter, ctbMiddle);
end;

initialization
  RegisterChartSeries('bar3dproj', TChartBar3DProjSeries);
  RegisterChartSeries('stack1003dproj', TChartStack1003DProjSeries);
  RegisterChartSeries('bars3dproj', TChartBars3DProjSeries);
  RegisterChartSeries('waterfall3dproj', TChartWaterfall3DProjSeries);
  RegisterChartSeries('voxel3dproj', TChartVoxel3DProjSeries);
  RegisterChartSeries('funnel3dproj', TChartFunnel3DProjSeries);
  RegisterChartSeries('cylinder3dproj', TChartCylinder3DProjSeries);
  RegisterChartSeries('cone3dproj', TChartCone3DProjSeries);
  RegisterChartSeries('pyramid3dproj', TChartPyramid3DProjSeries);

end.
