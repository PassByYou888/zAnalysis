{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.Solid3D                                              * }
{ * Extruded solid chart types: bar3d, bars3d, waterfall3d and voxel3d.       * }
{ *                                                                           * }
{ * The shapes are axonometric prisms, not camera projections: a depth offset  * }
{ * is applied to the top face and the side face of every solid, so the        * }
{ * footprint stays anchored on the front plane where the axes live.           * }
{ *                                                                           * }
{ * bar3d       one extruded bar per row, grouped slots like 'bar'             * }
{ * stack1003d  bar3d in percentage space, the axis always spans 0..100        * }
{ * pyramid3d   the square pyramid as trapezoid bands with a depth face         * }
{ * bars3d      an x-by-z matrix of extruded bars (zcolumn names the z axis)    * }
{ * waterfall3d cumulative bridge per z slice, one extruded column per step     * }
{ * voxel3d     one cube per matrix cell, sized by the value                   * }
{ *                                                                           * }
{ * Common parameters for the matrix types come from TChartGrid3DSeries        * }
{ * (zcolumn, depthx, depthy, xlabels, zlabels, showframe, showlabels).        * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.Solid3D;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Depth3D;

type
  { 'bar3d': extruded vertical bars with the same grouping rules as 'bar'. }
  TChartBar3DSeries = class(TChartSeries)
  private
    FBarWidth: Double;
    FBarBorder: Boolean;
    FBorderWidth: Double;
    FDepth: Double;
    function BandHalfWidth(const Ctx: TChartDrawContext; const Row: Integer): Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    function IsBarLike: Boolean; override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'stack1003d': bar3d in percentage space. The axis always spans 0..100 and
    every category fills exactly one band, so several columns that cannot share
    an absolute scale still read as a mix. The prism painter is bar3d's own, so
    the depth offset, the shading and the border match the plain 3D columns. }
  TChartStack1003DSeries = class(TChartBar3DSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'pyramid3d': a pyramid or funnel as extruded bands. Every row is one vertical
    prism - front face, right side face, and a top cap on the first row only - so
    the solid stands up without a camera. Widths follow the values and the rows
    keep equal height, which is the funnel shape an office deck expects; the
    stage names are printed inside their band. }
  TChartPyramid3DSeries = class(TChartSeries)
  private
    FBarWidth: Double;
    FBorderWidth: Double;
    FDepth: Double;
    FShowLabels: Boolean;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    function UsesAxes: Boolean; override;
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  TChartBars3DSeries = class(TChartGrid3DSeries)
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
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

  { 'waterfall3d': cumulative bars along x, one bridge per z slice. }
  TChartWaterfall3DSeries = class(TChartGrid3DSeries)
  private
    FFillAlpha: Double;
    FBarWidth: Double;
    FBarBorder: Boolean;
    FBorderWidth: Double;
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

  { 'voxel3d': one cube per matrix cell; the cube top sits at the value. }
  TChartVoxel3DSeries = class(TChartGrid3DSeries)
  private
    FCube: Double;
    FFillAlpha: Double;
    FLowColor: TDEColor;
    FHighColor: TDEColor;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function RequiresZeroBase: Boolean; override;
    { A voxel column lifts by the depth step of the farthest row plus the depth
      of its own cube, so the axis range has to reserve that headroom or the top
      row of cubes is clipped by the plot edge. }
    procedure UpdateRange(const AData: TChartDataTable; var XRange, YRange: TChartRange;
      const Stack: TChartStackAccumulator); override;
    procedure SetParam(const ParamName, Value: SystemString); override;
    function GetParam(const ParamName: SystemString;
      const Default: SystemString = ''): SystemString; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ bar3d                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TChartBar3DSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.72;
  FBarBorder := True;
  FBorderWidth := 1.0;
  FDepth := 12;
  Marker := cmsNone;
end;

function TChartBar3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'bar3d';
end;

function TChartBar3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartBar3DSeries.IsBarLike: Boolean;
begin
  Result := True;
end;

procedure TChartBar3DSeries.SetParam(const ParamName, Value: SystemString);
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
  else if SameText(ParamName, 'depth') then
  begin
    V := ChartStrToFloatDef(Value, FDepth);
    if V >= 0 then
      FDepth := V;
  end;
end;

function TChartBar3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 3)
  else if SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FDepth, 2)
  else
    Result := inherited GetParam(ParamName, Default);
end;

function TChartBar3DSeries.BandHalfWidth(const Ctx: TChartDrawContext;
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

procedure TChartBar3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, Base, X, Half, X0, X1, Y0, Y1, T: Double;
  BandLeft, BandRight, SlotWidth: Double;
  Front: TRectV2;
  Off: TVec2;
  TopColor, SideColor, BorderColor: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  BorderColor := ChartColorDarken(Color, 0.40);
  TopColor := ChartColorLighten(Color, 0.30);
  SideColor := ChartColorDarken(Color, 0.24);
  Off := ChartVec(FDepth, -FDepth * 0.55);

  { Far to near: the last row owns the leftmost slot of every group, so draw
    slots in creation order and let the depth offset accumulate to the right. }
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

    Front := ChartRect(X0, Y0, X1, Y1);
    ChartDrawPrism(Ctx.Scene, Front, Off, Color, TopColor, SideColor,
      BorderColor, FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ stack1003d                                                                   }
{ ---------------------------------------------------------------------------- }

constructor TChartStack1003DSeries.Create;
begin
  inherited Create;
  { A percentage column is always a full band, so the border has to stay on:
    without it neighbouring segments merge into one featureless block. }
  FBarBorder := True;
  { The stack accumulator only totals the siblings when the series declares
    itself stacked; without this every segment divides by a zero total and
    collapses to a one-pixel slab on the baseline. }
  Stacked := True;
end;

function TChartStack1003DSeries.SeriesTypeName: SystemString;
begin
  Result := 'stack1003d';
end;

function TChartStack1003DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartStack1003DSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  X, Y: Double;
begin
  if not Valid then
    Exit;
  { The cap is a hundred, not the row total. Each row still enters the
    accumulator unscaled, because a segment starts where the previous one
    stopped. }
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

procedure TChartStack1003DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Slot, Slots: Integer;
  Value, Total, Share, BaseShare, X, Half, X0, X1, Y0, Y1, T: Double;
  BandLeft, BandRight, SlotWidth: Double;
  Front: TRectV2;
  Off: TVec2;
  TopColor, SideColor, BorderColor: TDEColor;
begin
  Count := Ctx.Data.RowCount;
  Slot := BarSlot;
  Slots := Math.Max(1, BarSlotCount);
  BorderColor := ChartColorDarken(Color, 0.40);
  TopColor := ChartColorLighten(Color, 0.30);
  SideColor := ChartColorDarken(Color, 0.24);
  Off := ChartVec(FDepth, -FDepth * 0.55);

  for i := 0 to Count - 1 do
  begin
    if not HasSample(i) then
      Continue;

    { Same accumulator contract as the flat stack100: the total of this row's
      siblings turns the raw value into a percentage, and the running base keeps
      the segments glued together. }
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

    Front := ChartRect(X0, Y0, X1, Y1);
    ChartDrawPrism(Ctx.Scene, Front, Off, Color, TopColor, SideColor,
      BorderColor, FBorderWidth);
  end;
end;

{ ---------------------------------------------------------------------------- }
{ pyramid3d                                                                    }
{ ---------------------------------------------------------------------------- }

constructor TChartPyramid3DSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.86;
  FBorderWidth := 1.0;
  FDepth := 0.34;
  FShowLabels := True;
  Marker := cmsNone;
end;

function TChartPyramid3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'pyramid3d';
end;

function TChartPyramid3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

function TChartPyramid3DSeries.UsesAxes: Boolean;
begin
  { The bands are laid out in plot pixels, not in axis units: leaving the axes on
    would print a scale that no point on the shape follows. }
  Result := False;
end;

procedure TChartPyramid3DSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  i: Integer;
  V: Double;
begin
  if not Valid then
    Exit;
  V := 0;
  for i := 0 to AData.RowCount - 1 do
    if HasSample(i) then
      if Abs(YValue(i)) > V then
        V := Abs(YValue(i));
  YRange.Include(0);
  YRange.Include(V);
end;

procedure TChartPyramid3DSeries.SetParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  inherited SetParam(ParamName, Value);
  if SameText(ParamName, 'barwidth') or SameText(ParamName, 'width') then
  begin
    V := ChartStrToFloatDef(Value, FBarWidth);
    FBarWidth := EnsureRange(V, 0.2, 1.0);
  end
  else if SameText(ParamName, 'borderwidth') then
    FBorderWidth := Math.Max(0, ChartStrToFloatDef(Value, FBorderWidth))
  else if SameText(ParamName, 'depth') then
    FDepth := Math.Max(0, ChartStrToFloatDef(Value, FDepth))
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels);
end;

function TChartPyramid3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'barwidth') or SameText(ParamName, 'width') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 2)
  else if SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FDepth, 3)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartPyramid3DSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count: Integer;
  MaxV, CX, MaxHalf, StageH, Left, Right, Top, Bottom: Double;
  Off: TVec2;
  W, YTop, YBot, Shade, Size: Double;
  Front, Side, Cap: TArrayVec2;
  Fill, SideColor, CapColor, Border, Ink: TDEColor;
  Txt: SystemString;
begin
  Count := 0;
  MaxV := 0;
  for i := 0 to Ctx.Data.RowCount - 1 do
    if HasSample(i) then
    begin
      Inc(Count);
      if Abs(YValue(i)) > MaxV then
        MaxV := Abs(YValue(i));
    end;
  if (Count < 1) or (MaxV <= ChartEpsilon) then
    Exit;

  Left := Ctx.PlotRect[0, 0];
  Right := Ctx.PlotRect[1, 0];
  Top := Ctx.PlotRect[0, 1];
  Bottom := Ctx.PlotRect[1, 1];

  { The depth offset eats into the top and right edges, so the solid is inset by
    it before the bands are laid out. }
  Off := ChartVec(FDepth * 26, -FDepth * 15);
  Right := Right - Off[0] - 6;
  Top := Top + 6;

  CX := (Left + Right) * 0.5;
  MaxHalf := (Right - Left) * 0.42 * FBarWidth;
  StageH := (Bottom - Top) / Count;
  Size := Ctx.Theme.TickFontSize * 0.92;

  for i := 0 to Ctx.Data.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    W := MaxHalf * Abs(YValue(i)) / MaxV;
    if W < 2 then
      W := 2;
    YTop := Top + StageH * i;
    YBot := YTop + StageH * 0.96;

    { A ramp down the stack keeps the bands apart: with one colour the solid
      reads as a flat silhouette and the funnel steps disappear. }
    Shade := 0.26 - 0.56 * (i / Math.Max(1, Count - 1));
    if Shade >= 0 then
      Fill := ChartColorLighten(Color, Shade)
    else
      Fill := ChartColorDarken(Color, -Shade);
    SideColor := ChartColorDarken(Fill, 0.30);
    CapColor := ChartColorLighten(Fill, 0.14);
    Border := ChartColorDarken(Fill, 0.44);
    Ink := ChartContrastColor(Fill, Ctx.Theme.TextColor);

    SetLength(Front, 4);
    Front[0] := ChartVec(CX - W, YTop);
    Front[1] := ChartVec(CX + W, YTop);
    Front[2] := ChartVec(CX + W, YBot);
    Front[3] := ChartVec(CX - W, YBot);
    Ctx.Canvas.FillPolygon(Front, Fill);

    SetLength(Side, 4);
    Side[0] := Front[1];
    Side[1] := ChartVec(Front[1, 0] + Off[0], Front[1, 1] + Off[1]);
    Side[2] := ChartVec(Front[2, 0] + Off[0], Front[2, 1] + Off[1]);
    Side[3] := Front[2];
    Ctx.Canvas.FillPolygon(Side, SideColor);

    if i = 0 then
    begin
      SetLength(Cap, 4);
      Cap[0] := Front[0];
      Cap[1] := Front[1];
      Cap[2] := ChartVec(Front[1, 0] + Off[0], Front[1, 1] + Off[1]);
      Cap[3] := ChartVec(Front[0, 0] + Off[0], Front[0, 1] + Off[1]);
      Ctx.Canvas.FillPolygon(Cap, CapColor);
    end;

    if FBorderWidth > 0 then
    begin
      Ctx.Canvas.Polyline(Front, Border, FBorderWidth, True);
      Ctx.Canvas.Polyline(Side, Border, FBorderWidth, True);
      if i = 0 then
        Ctx.Canvas.Polyline(Cap, Border, FBorderWidth, True);
    end;

    if FShowLabels and (StageH >= Size * 1.5) and (W * 2 >= Size * 2.2) then
    begin
      Txt := ChartColumnText(XColumnRef, i);
      if Txt <> '' then
        Ctx.Canvas.Text(ChartVec(CX, (YTop + YBot) * 0.5), Txt, Size, Ink,
          ctaCenter, ctbMiddle);
    end;
  end;

  SetLength(Front, 0);
  SetLength(Side, 0);
  SetLength(Cap, 0);
end;

{ ---------------------------------------------------------------------------- }
{ bars3d                                                                       }
{ ---------------------------------------------------------------------------- }

constructor TChartBars3DSeries.Create;
begin
  inherited Create;
  FBarWidth := 0.60;
  FZBarWidth := 0.40;
  FBarBorder := True;
  FBorderWidth := 1.0;
  Marker := cmsNone;
end;

function TChartBars3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'bars3d';
end;

function TChartBars3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartBars3DSeries.SetParam(const ParamName, Value: SystemString);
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

function TChartBars3DSeries.GetParam(const ParamName: SystemString;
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

procedure TChartBars3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  Value, Band, DepthGain: Double;
  YZero, YTop, T: Double;
  Front: TRectV2;
  Off, Step: TVec2;
  TopColor, SideColor, BorderColor, RampColor: TDEColor;
begin
  if Grid.IsEmpty then
    Exit;

  Band := XBandPixels(Ctx);
  YZero := Ctx.YAxis.ValueToPixel(0);
  BorderColor := ChartColorDarken(Color, 0.40);
  TopColor := ChartColorLighten(Color, 0.30);
  SideColor := ChartColorDarken(Color, 0.24);

  if Grid.ZCount > 1 then
    Step := ZOffset(1)
  else
    Step := ChartVec(0, 0);

  { Matrix columns are narrow, so the default depth step would stack every
    plane on top of the same x position; widen it until the rows read apart. }
  DepthGain := 2.2;

  { Back rows first so a nearer column never hides a farther one by accident. }
  for Z := Grid.ZCount - 1 downto 0 do
  begin
    Off := ChartVec(ZOffset(Z)[0] * DepthGain, ZOffset(Z)[1] * DepthGain);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Value := Grid.Value(X, Z);
      YTop := Ctx.YAxis.ValueToPixel(Value);
      if YTop > YZero then
      begin
        T := YTop;
        YTop := YZero;
        YZero := T;
      end;

      Front := ChartRect(
        XPixel(Ctx, X) - Band * FBarWidth * 0.5 * 0.55, YTop,
        XPixel(Ctx, X) + Band * FBarWidth * 0.5 * 0.55, YZero);
      if ChartRectHeight(Front) < 1 then
        Front[1, 1] := Front[0, 1] + 1;

      { Thin columns keep every depth plane readable; a full-band bar would
        swallow the plane behind it. }
      RampColor := ChartColorLighten(Color, 0.06 * (Grid.ZCount - 1 - Z));
      ChartDrawPrism(Ctx.Scene, Front,
        ChartVec(Step[0] * FZBarWidth * DepthGain, Step[1] * FZBarWidth * DepthGain),
        RampColor, ChartColorLighten(RampColor, 0.30), ChartColorDarken(RampColor, 0.24),
        BorderColor, FBorderWidth);
      YZero := Ctx.YAxis.ValueToPixel(0);
    end;
    YZero := Ctx.YAxis.ValueToPixel(0);
  end;

  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ waterfall3d                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartWaterfall3DSeries.Create;
begin
  inherited Create;
  FFillAlpha := 0.92;
  FBarWidth := 0.62;
  FBarBorder := True;
  FBorderWidth := 1.0;
  Marker := cmsNone;
end;

function TChartWaterfall3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'waterfall3d';
end;

function TChartWaterfall3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartWaterfall3DSeries.SetParam(const ParamName, Value: SystemString);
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
  else if SameText(ParamName, 'barborder') then
    FBarBorder := ChartStrToBoolDef(Value, FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
  begin
    V := ChartStrToFloatDef(Value, FBorderWidth);
    if V >= 0 then
      FBorderWidth := V;
  end;
end;

function TChartWaterfall3DSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
begin
  if SameText(ParamName, 'fillalpha') or SameText(ParamName, 'opacity') then
    Result := ChartFormatNumber(FFillAlpha, 3)
  else if SameText(ParamName, 'barwidth') then
    Result := ChartFormatNumber(FBarWidth, 3)
  else if SameText(ParamName, 'barborder') then
    Result := ChartBoolText(FBarBorder)
  else if SameText(ParamName, 'borderwidth') then
    Result := ChartFormatNumber(FBorderWidth, 3)
  else
    Result := inherited GetParam(ParamName, Default);
end;

procedure TChartWaterfall3DSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  X, Z: Integer;
  Run: Double;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  if Grid.IsEmpty then
    Exit;
  { Each z slice is a bridge, so the running total per slice must fit the axis;
    otherwise only the first steps stay inside the plot and the rest are cut
    off above the top edge. }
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

procedure TChartWaterfall3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  Band, Running, Value: Double;
  Y0, Y1, T: Double;
  Front: TRectV2;
  Off, Step: TVec2;
  Fill, TopColor, SideColor, BorderColor: TDEColor;
begin
  if Grid.IsEmpty then
    Exit;

  Band := XBandPixels(Ctx);
  Fill := ChartColor(Color[0], Color[1], Color[2], Color[3] * FFillAlpha);
  TopColor := ChartColorLighten(Fill, 0.28);
  SideColor := ChartColorDarken(Fill, 0.26);
  BorderColor := ChartColorDarken(Color, 0.40);

  if Grid.ZCount > 1 then
    Step := ZOffset(1)
  else
    Step := ChartVec(0, 0);

  for Z := Grid.ZCount - 1 downto 0 do
  begin
    Off := ZOffset(Z);
    Running := 0;
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      Value := Grid.Value(X, Z);
      Y0 := Ctx.YAxis.ValueToPixel(Running);
      Y1 := Ctx.YAxis.ValueToPixel(Running + Value);
      Running := Running + Value;
      if Y0 > Y1 then
      begin
        T := Y0; Y0 := Y1; Y1 := T;
      end;
      if Y1 - Y0 < 1 then
        Y1 := Y0 + 1;

      Front := ChartRect(XPixel(Ctx, X) - Band * FBarWidth * 0.5, Y0,
        XPixel(Ctx, X) + Band * FBarWidth * 0.5, Y1);
      ChartDrawPrism(Ctx.Scene, Front,
        ChartVec(Step[0] * 0.55, Step[1] * 0.55),
        Fill, TopColor, SideColor, BorderColor, FBorderWidth);
    end;
  end;

  DrawFloor(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawXLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
  DrawZLabels(Ctx, Ctx.YAxis.ValueToPixel(0));
end;

{ ---------------------------------------------------------------------------- }
{ voxel3d                                                                      }
{ ---------------------------------------------------------------------------- }

constructor TChartVoxel3DSeries.Create;
begin
  inherited Create;
  FCube := 0.50;
  FFillAlpha := 0.92;
  FLowColor := ChartColorHex('#214A7A');
  FHighColor := ChartColorHex('#FFB03A');
  Marker := cmsNone;
end;

function TChartVoxel3DSeries.SeriesTypeName: SystemString;
begin
  Result := 'voxel3d';
end;

function TChartVoxel3DSeries.RequiresZeroBase: Boolean;
begin
  Result := True;
end;

procedure TChartVoxel3DSeries.UpdateRange(const AData: TChartDataTable;
  var XRange, YRange: TChartRange; const Stack: TChartStackAccumulator);
var
  Headroom: Double;
begin
  inherited UpdateRange(AData, XRange, YRange, Stack);
  { The tallest column still draws one depth step and one cube face above its
    value. Reserving that space here keeps every cube inside the plot frame
    instead of letting the top row run over the border. }
  Headroom := (YRange.MaxValue - YRange.MinValue) * 0.34;
  if Headroom > ChartEpsilon then
    YRange.Include(YRange.MaxValue + Headroom);
end;

procedure TChartVoxel3DSeries.SetParam(const ParamName, Value: SystemString);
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

function TChartVoxel3DSeries.GetParam(const ParamName: SystemString;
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

procedure TChartVoxel3DSeries.Draw(const Ctx: TChartDrawContext);
var
  X, Z: Integer;
  Band, V, Ratio, SizeX, SizeY, Height, MaxV: Double;
  YBase, YTop: Double;
  Front: TRectV2;
  Step, Off: TVec2;
  Fill, TopColor, SideColor, BorderColor: TDEColor;
begin
  if Grid.IsEmpty then
    Exit;

  Band := XBandPixels(Ctx);
  YBase := Ctx.YAxis.ValueToPixel(0);
  MaxV := Grid.MaxValue;
  if MaxV <= ChartEpsilon then
    MaxV := 1;

  if Grid.ZCount > 1 then
    Step := ZOffset(1)
  else
    Step := ChartVec(Band * 0.5, -Band * 0.28);

  SizeX := Band * FCube;
  { The cube body is a marker, not a length: a wide plot with few categories
    would otherwise give one cube the height of the whole chart. }
  SizeY := Math.Min(Math.Max(1, SizeX), ChartRectHeight(Ctx.PlotRect) * 0.16);
  SizeX := Math.Min(SizeX, Band * 0.92);
  BorderColor := ChartColorAlpha(Ctx.Theme.AxisColor, 0.35);

  for Z := Grid.ZCount - 1 downto 0 do
  begin
    Off := ZOffset(Z);
    for X := 0 to Grid.XCount - 1 do
    begin
      if not Grid.HasValue(X, Z) then
        Continue;
      V := Grid.Value(X, Z);
      Ratio := EnsureRange(V / MaxV, 0.0, 1.0);
      Fill := ChartColorRamp(FLowColor, FHighColor, Ratio);
      Fill := ChartColor(Fill[0], Fill[1], Fill[2], FFillAlpha * Fill[3]);
      TopColor := ChartColorLighten(Fill, 0.35);
      SideColor := ChartColorDarken(Fill, 0.28);

      YTop := Ctx.YAxis.ValueToPixel(V);
      if YTop > YBase then
        YTop := YBase;
      Height := YBase - YTop;
      if Height < 1 then
        Height := 1;

      Front := ChartRect(XPixel(Ctx, X) - SizeX * 0.5 + Off[0],
        YTop + Off[1],
        XPixel(Ctx, X) + SizeX * 0.5 + Off[0], YTop + Off[1] + SizeY);
      { The cube body hangs from the top face down to the floor: draw the top
        face at the value height and let the prism carry the vertical drop. }
      ChartDrawPrism(Ctx.Scene, Front,
        ChartVec(Step[0] * FCube, Step[1] * FCube),
        Fill, TopColor, SideColor, BorderColor, 1.0);

      { A short stem connects the floating cube to its grid cell, which is what
        makes a voxel plot readable as a volume. }
      Chart3DLine(Ctx.Scene, ChartVec(XPixel(Ctx, X) + Off[0], YTop + Off[1] + SizeY),
        ChartVec(XPixel(Ctx, X) + Off[0], YBase),
        ChartColorAlpha(Ctx.Theme.AxisColor, 0.30), 1.0);
    end;
  end;

  DrawFloor(Ctx, YBase);
  DrawXLabels(Ctx, YBase);
  DrawZLabels(Ctx, YBase);
end;

initialization
  RegisterChartSeries('bar3d', TChartBar3DSeries);
  RegisterChartSeries('stack1003d', TChartStack1003DSeries);
  RegisterChartSeries('pyramid3d', TChartPyramid3DSeries);
  RegisterChartSeries('bars3d', TChartBars3DSeries);
  RegisterChartSeries('waterfall3d', TChartWaterfall3DSeries);
  RegisterChartSeries('voxel3d', TChartVoxel3DSeries);

end.
