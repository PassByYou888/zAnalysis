{ ****************************************************************************** }
{ * Z.DrawEngine.Chart.ProjectDisc                                            * }
{ * Real-projection build of the radial solid family.                         * }
{ *                                                                           * }
{ * The screen build (pie3d/donut3d/gauge3d) fakes the tilt: the disc is an    * }
{ * ellipse in screen space, squashed by a factor, with a wall extruded        * }
{ * straight down. That reads at a glance but the solid has no real normal,    * }
{ * so the light cannot reach it, and the wall never meets the top face at     * }
{ * the far side.                                                             * }
{ *                                                                           * }
{ * This unit puts the disc on the horizontal plane and looks at it from a     * }
{ * real camera with a pitch angle. The ellipse is then what a disc actually   * }
{ * looks like from above, every face carries its own normal, and the painter  * }
{ * sorts the faces by the depth the camera reports.                           * }
{ *                                                                           * }
{ * pie3dproj    full disc, one wedge per row                                  * }
{ * donut3dproj  same with an inner hole                                       * }
{ * gauge3dproj  one partial ring per row, track plus value arc                * }
{ *                                                                           * }
{ * Shared parameters: pitch, yaw, distance, fov, near (the camera), radius     * }
{ * (pin the outer radius in world units instead of fitting it), thickness,     * }
{ * startangle, sweep, inner, showlabels, showpercent, labelsize, fillalpha,    * }
{ * centertext, subtitle. The pie family also reads the theme palette.          * }
{ *                                                                           * }
{ * cutface   the near plane can slice through the solid; the cut is then      * }
{ *           filled with a real section, not left as a hollow shell.          * }
{ * centersilhouette  fit the visible silhouette, wall included, instead of the * }
{ *           geometric centre. Default off, so only charts that ask for it     * }
{ *           change: a thick disc is not symmetric around its mid plane, and   * }
{ *           a low pitch pushes the silhouette below the plot centre.          * }
{ ****************************************************************************** }
unit Z.DrawEngine.Chart.ProjectDisc;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.PascalStrings, Z.UnicodeMixedLib, Z.DrawEngine,
  Z.DrawEngine.Chart.Base, Z.DrawEngine.Chart.Canvas, Z.DrawEngine.Chart.Data,
  Z.DrawEngine.Chart.Axis, Z.DrawEngine.Chart.Series, Z.DrawEngine.Chart.Space,
  Z.DrawEngine.Chart.Scene, Z.DrawEngine.Chart.Depth3D;

type
  TChartDisc3DProjSlice = record
    Row: Integer;
    Value: Double;
    LabelText: SystemString;
    Color: TDEColor;
    StartAngle: Double;
    EndAngle: Double;
  end;

  { Shared camera and solid builder for the projected radial family. A disc
    lives on the plane y = 0 around the origin; the camera orbits that origin,
    so every caller only supplies radii and angles. }
  TChartDisc3DProjSeries = class(TChartSeries)
  private
    FInner: Double;
    FStartAngle: Double;
    FSweep: Double;
    FThickness: Double;
    FPitch: Double;
    FYaw: Double;
    FDistance: Double;
    FFov: Double;
    FNear: Double;
    { Zero means "fit the disc to the plot"; a positive value pins the outer
      radius in world units, which is what a caller needs when the camera has to
      be placed relative to the geometry instead of the other way round. }
    FRadiusOverride: Double;
    FShowLabels: Boolean;
    FShowPercent: Boolean;
    FLabelSize: Double;
    FFillAlpha: Double;
    { Near-plane clipping leaves an opening; a section surface closes it. Off is
      only useful for showing what the clipping itself does. }
    FCutFace: Boolean;
    { Opt-in: centre the drawn silhouette vertically in the plot. Off by default
      because it moves the camera, and every chart that already looks right must
      keep its exact pixels. }
    FCenterSilhouette: Boolean;
    FCenterText: SystemString;
    FSubtitle: SystemString;
    FPalette: array of TDEColor;
    FSlices: array of TChartDisc3DProjSlice;
    FTotal: Double;
    procedure BuildSlices;
    procedure ParseDiscParam(const ParamName, Value: SystemString);
    function WriteDiscParam(const ParamName: SystemString;
      const Default: SystemString; out Handled: Boolean): SystemString;
  protected
    { Installs the camera over the plot rectangle and reports how many screen
      pixels one world unit covers at the target plane. }
    function BuildView(const Ctx: TChartDrawContext; const TargetY: Double;
      out Ppu: Double): Boolean;
    function SetupView(const Ctx: TChartDrawContext; out Ppu: Double): Boolean;
    { Middle of the drawn silhouette expressed as a screen offset from the middle
      of the plot, and the pass that cancels it. }
    function SilhouetteOffsetY(const Ctx: TChartDrawContext;
      const Radius, Thickness: Double; out OffsetPx: Double): Boolean;
    function CenterAndFit(const Ctx: TChartDrawContext;
      const SeedRadius: Double): Double;
    { Largest disc radius (world units) that keeps Count discs inside the plot
      with room for the wall and the labels. }
    function FitRadius(const Ctx: TChartDrawContext; const Ppu: Double;
      const Count: Integer): Double;
    { One annulus wedge from A0 to A1 degrees: top cap, outer wall, optional
      inner wall and the two radial cut faces. Everything is queued on the
      scene, so the painter sorts the faces by real depth. LiftY shifts the
      whole wedge along the plane normal, which is how two coplanar rings
      (a gauge track and its value arc) get a stable draw order. }
    procedure DrawAnnulus(const Ctx: TChartDrawContext; const Cx, Cz: Double;
      const InnerRadius, OuterRadius, Thickness: Double;
      const StartDeg, EndDeg: Double;
      const TopFill, WallFill, HoleFill: TDEColor; const CutFaces: Boolean;
      const LiftY: Double);
    { Cross-section of one wedge against the camera near plane, filled so a
      cutaway reads as a solid that has been sliced instead of a hollow shell.
      Called from DrawAnnulus, which owns the wedge's colours. }
    procedure DrawCutSection(const Ctx: TChartDrawContext;
      const Cx, Cz, LayerY, InnerRadius, OuterRadius, Thickness: Double;
      const StartDeg, EndDeg: Double; const Fill: TDEColor);
    function LabelSize(const Ctx: TChartDrawContext): Double;
    { Projects a world point and draws a screen-space label there, which is how
      the radial family keeps its labels readable on top of the solid. }
    procedure TextAt(const Ctx: TChartDrawContext; const P: TVec3;
      const S: SystemString; const Size: Double; const Color: TDEColor;
      const HAlign: TChartTextAlign; const VAlign: TChartTextBaseline);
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

  TChartDonut3DProjSeries = class(TChartDisc3DProjSeries)
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
  end;

  { One partial ring per row: a grey track plus the value arc, with the same
    camera and the same solid builder as the pie. }
  TChartGauge3DProjSeries = class(TChartDisc3DProjSeries)
  private
    FRangeMax: Double;
  public
    constructor Create; override;
    function SeriesTypeName: SystemString; override;
    function UsesAxes: Boolean; override;
    procedure Draw(const Ctx: TChartDrawContext); override;
  end;

implementation

{ ---------------------------------------------------------------------------- }
{ Face helper                                                                  }
{ ---------------------------------------------------------------------------- }

{ ChartDiscProjFace and ChartDiscPoint now live in Z.DrawEngine.Chart.Depth3D,
  which both this unit and Project3D already use: the projected cylinders build
  their walls with the same winding rule, so the copy that used to sit here was
  the one thing keeping the two families apart. }

{ ---------------------------------------------------------------------------- }
{ Pie / donut                                                                  }
{ ---------------------------------------------------------------------------- }

constructor TChartDisc3DProjSeries.Create;
begin
  inherited Create;
  FInner := 0;
  FStartAngle := 0;
  FSweep := 360;
  { One fifth of the radius keeps the wall readable without a skirt. }
  FThickness := 0.22;
  { A chart camera wants a steep pitch; below about 25 degrees the top cap
    collapses and the disc reads as a line. }
  FPitch := 46;
  FYaw := -24;
  FDistance := 4.2;
  FFov := 30;
  { Ten centimetres in world units. Anything nearer than this is dropped by the
    near plane, so it is the knob that decides how much of a solid the camera is
    allowed to cut away. }
  FNear := 0.1;
  FRadiusOverride := 0;
  FShowLabels := True;
  FShowPercent := True;
  FLabelSize := 0;
  FFillAlpha := 1.0;
  FCutFace := True;
  FCenterSilhouette := False;
  FCenterText := '';
  FSubtitle := '';
  Marker := cmsNone;
end;

function TChartDisc3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'pie3dproj';
end;

function TChartDisc3DProjSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartDisc3DProjSeries.BuildSlices;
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
    if Length(FPalette) > 0 then
      FSlices[N].Color := FPalette[N mod Length(FPalette)]
    else
      FSlices[N].Color := Color;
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
  end;
end;

procedure TChartDisc3DProjSeries.PrepareTheme(const Theme: TChartTheme);
var
  i: Integer;
begin
  SetLength(FPalette, Theme.PaletteCount);
  for i := 0 to Theme.PaletteCount - 1 do
    FPalette[i] := Theme.Colors[i];
  BuildSlices;
end;

procedure TChartDisc3DProjSeries.ParseDiscParam(const ParamName, Value: SystemString);
var
  V: Double;
begin
  if SameText(ParamName, 'donut') or SameText(ParamName, 'inner') then
  begin
    V := ChartStrToFloatDef(Value, FInner);
    FInner := EnsureRange(V, 0.0, 0.85);
  end
  else if SameText(ParamName, 'startangle') then
    FStartAngle := ChartStrToFloatDef(Value, FStartAngle)
  else if SameText(ParamName, 'sweep') then
  begin
    V := ChartStrToFloatDef(Value, FSweep);
    FSweep := EnsureRange(V, 10.0, 360.0);
  end
  else if SameText(ParamName, 'thickness') or SameText(ParamName, 'depth') then
  begin
    { Extrusion is a fraction of the fitted radius, not a pixel count: the disc
      lives in world units, so a pixel depth would balloon when the radius
      changes. }
    V := ChartStrToFloatDef(Value, FThickness);
    FThickness := EnsureRange(V, 0.0, 0.60);
  end
  else if SameText(ParamName, 'pitch') then
  begin
    V := ChartStrToFloatDef(Value, FPitch);
    FPitch := EnsureRange(V, 12.0, 88.0);
  end
  else if SameText(ParamName, 'yaw') then
    FYaw := ChartStrToFloatDef(Value, FYaw)
  else if SameText(ParamName, 'distance') then
  begin
    V := ChartStrToFloatDef(Value, FDistance);
    if V > 0.5 then
      FDistance := V;
  end
  else if SameText(ParamName, 'fov') then
  begin
    V := ChartStrToFloatDef(Value, FFov);
    FFov := EnsureRange(V, 10.0, 90.0);
  end
  else if SameText(ParamName, 'near') or SameText(ParamName, 'nearplane') then
  begin
    { Raising the near plane is a real camera setting, not a trick: it is how a
      cutaway view is made, and it is the only way a fitted radial chart ever
      shows what near-plane clipping does, because the fit keeps the ring clear
      of a default near plane by construction. }
    V := ChartStrToFloatDef(Value, FNear);
    FNear := EnsureRange(V, 0.01, 50.0);
  end
  else if SameText(ParamName, 'radius') then
  begin
    V := ChartStrToFloatDef(Value, FRadiusOverride);
    if V >= 0 then
      FRadiusOverride := V;
  end
  else if SameText(ParamName, 'showlabels') then
    FShowLabels := ChartStrToBoolDef(Value, FShowLabels)
  else if SameText(ParamName, 'cutface') or SameText(ParamName, 'cutcap') then
    FCutFace := ChartStrToBoolDef(Value, FCutFace)
  else if SameText(ParamName, 'centersilhouette') or SameText(ParamName, 'centerfit') then
    FCenterSilhouette := ChartStrToBoolDef(Value, FCenterSilhouette)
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

function TChartDisc3DProjSeries.WriteDiscParam(const ParamName: SystemString;
  const Default: SystemString; out Handled: Boolean): SystemString;
begin
  Handled := True;
  if SameText(ParamName, 'donut') or SameText(ParamName, 'inner') then
    Result := ChartFormatNumber(FInner, 3)
  else if SameText(ParamName, 'startangle') then
    Result := ChartFormatNumber(FStartAngle, 2)
  else if SameText(ParamName, 'sweep') then
    Result := ChartFormatNumber(FSweep, 2)
  else if SameText(ParamName, 'thickness') or SameText(ParamName, 'depth') then
    Result := ChartFormatNumber(FThickness, 3)
  else if SameText(ParamName, 'pitch') then
    Result := ChartFormatNumber(FPitch, 2)
  else if SameText(ParamName, 'yaw') then
    Result := ChartFormatNumber(FYaw, 2)
  else if SameText(ParamName, 'distance') then
    Result := ChartFormatNumber(FDistance, 2)
  else if SameText(ParamName, 'fov') then
    Result := ChartFormatNumber(FFov, 2)
  else if SameText(ParamName, 'near') or SameText(ParamName, 'nearplane') then
    Result := ChartFormatNumber(FNear, 3)
  else if SameText(ParamName, 'radius') then
    Result := ChartFormatNumber(FRadiusOverride, 3)
  else if SameText(ParamName, 'showlabels') then
    Result := ChartBoolText(FShowLabels)
  else if SameText(ParamName, 'cutface') or SameText(ParamName, 'cutcap') then
    Result := ChartBoolText(FCutFace)
  else if SameText(ParamName, 'centersilhouette') or SameText(ParamName, 'centerfit') then
    Result := ChartBoolText(FCenterSilhouette)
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
  begin
    Handled := False;
    Result := Default;
  end;
end;

procedure TChartDisc3DProjSeries.SetParam(const ParamName, Value: SystemString);
begin
  inherited SetParam(ParamName, Value);
  ParseDiscParam(ParamName, Value);
end;

function TChartDisc3DProjSeries.GetParam(const ParamName: SystemString;
  const Default: SystemString): SystemString;
var
  Handled: Boolean;
begin
  Result := WriteDiscParam(ParamName, Default, Handled);
  if not Handled then
    Result := inherited GetParam(ParamName, Default);
end;

function TChartDisc3DProjSeries.LegendItemCount: Integer;
begin
  Result := Length(FSlices);
end;

function TChartDisc3DProjSeries.LegendText(const Index: Integer): SystemString;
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

function TChartDisc3DProjSeries.LegendColor(const Index: Integer): TDEColor;
begin
  if (Index >= 0) and (Index < Length(FSlices)) then
    Result := FSlices[Index].Color
  else
    Result := Color;
end;

function TChartDisc3DProjSeries.BuildView(const Ctx: TChartDrawContext;
  const TargetY: Double; out Ppu: Double): Boolean;
var
  Cam: TChartCamera;
  W, H: Double;
begin
  Result := False;
  Ppu := 1;
  W := ChartRectWidth(Ctx.PlotRect);
  H := ChartRectHeight(Ctx.PlotRect);
  if (W <= 2) or (H <= 2) then
    Exit;

  { The view is built from the camera record only, so the plot rectangle acts
    as the viewport and the world stays in world units. TargetY lifts the point
    the camera looks at, which is how the drawn silhouette gets centred in the
    plot without touching the geometry. }
  Cam := ChartDefaultCamera;
  Cam.SetupPerspective(ChartV3(0, TargetY, 0), ChartV3(0, TargetY, 0),
    ChartV3(0, 1, 0), FFov, FNear, 100);
  Cam.Orbit(ChartV3(0, TargetY, 0), FYaw, FPitch, FDistance);
  Ctx.Scene.Space.SetupCamera(Ctx.PlotRect, Cam);

  { Vertical extent of the frustum at the target plane is
    2 * distance * tan(fov / 2), and that extent fills the plot height. }
  Ppu := H / (2 * FDistance * Tan(FFov * Pi / 360));
  Result := Ppu > 0.01;
end;

function TChartDisc3DProjSeries.SetupView(const Ctx: TChartDrawContext;
  out Ppu: Double): Boolean;
begin
  Result := BuildView(Ctx, 0, Ppu);
end;

{ Vertical distance between the middle of the drawn silhouette and the middle of
  the plot, in pixels, for a ring of Radius with the wall Thickness. Both rings
  are sampled: at a low pitch the wall hangs below the top face, so the top face
  alone is not the silhouette. }
function TChartDisc3DProjSeries.SilhouetteOffsetY(const Ctx: TChartDrawContext;
  const Radius, Thickness: Double; out OffsetPx: Double): Boolean;
var
  i, Layer: Integer;
  A, Y, D, YMin, YMax, Cy: Double;
  S: TVec2;
begin
  Result := False;
  OffsetPx := 0;
  YMin := 1e308;
  YMax := -1e308;
  for i := 0 to 71 do
  begin
    A := i * 5 * Pi / 180;
    for Layer := 0 to 1 do
    begin
      if Layer = 0 then
        Y := 0
      else
        Y := -Math.Max(0.02, Thickness);
      if not Ctx.Scene.Space.Project(ChartV3(Radius * Cos(A), Y, Radius * Sin(A)),
        S, D) then
        Exit(False);
      if S[1] < YMin then
        YMin := S[1];
      if S[1] > YMax then
        YMax := S[1];
    end;
  end;
  Cy := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  OffsetPx := (YMin + YMax) * 0.5 - Cy;
  Result := True;
end;

{ Puts the silhouette in the middle of the plot, then re-fits.

  Why this is not part of FitRadius: the fit only guarantees the solid stays
  inside the plot, and a perspective camera magnifies the near half of the ring,
  so the drawn silhouette can sit low in the plot while every vertex is legally
  inside. Centring means moving the point the camera looks at, and moving it
  changes which part of the ring is nearest, so the radius has to be checked
  again with the new view - hence the second fit. The smaller of the two radii
  wins, so a centred chart can never poke out of the plot. }
function TChartDisc3DProjSeries.CenterAndFit(const Ctx: TChartDrawContext;
  const SeedRadius: Double): Double;
var
  Pass: Integer;
  T0, Step, Off0, Off1, Slope, Target, Ppu, R, Th, Limit: Double;
begin
  Result := SeedRadius;
  if Result <= ChartEpsilon then
    Exit;
  Th := FThickness * Result;
  T0 := 0;
  Step := Result * 0.08;
  Limit := Result * 0.6;
  for Pass := 1 to 3 do
  begin
    if not BuildView(Ctx, T0, Ppu) then
      Exit;
    if not SilhouetteOffsetY(Ctx, Result, Th, Off0) then
      Exit;
    if Abs(Off0) < 0.5 then
      Break;
    { Secant step: measure how much the offset moves for a known shift of the
      target, then jump straight to the shift that cancels the offset. No assumed
      sign, no assumed screen direction. }
    if not BuildView(Ctx, T0 + Step, Ppu) then
      Exit;
    if not SilhouetteOffsetY(Ctx, Result, Th, Off1) then
      Exit;
    Slope := (Off1 - Off0) / Step;
    if Abs(Slope) < 1e-9 then
      Break;
    Target := T0 - Off0 / Slope;
    if Target > Limit then
      Target := Limit;
    if Target < -Limit then
      Target := -Limit;
    T0 := Target;
  end;
  if not BuildView(Ctx, T0, Ppu) then
    Exit;

  { The camera moved, so re-measure the radius and keep the smaller one. The
    caller does not re-centre after this: the change is a few percent at most,
    and a second pass would only trade one error for another. }
  if FRadiusOverride <= ChartEpsilon then
  begin
    R := FitRadius(Ctx, Ppu, 1);
    if (R > ChartEpsilon) and (R < Result) then
      Result := R;
  end;
end;

function TChartDisc3DProjSeries.FitRadius(const Ctx: TChartDrawContext;
  const Ppu: Double; const Count: Integer): Double;
const
  FitLimit = 0.98;
var
  W, H, SinPitch, N, Cx, Cy: Double;
  Pass: Integer;
  Lo, Hi, Mid: Double;

  { True when a ring of this radius - top face and the bottom edge of the wall -
    stays inside the plot. The wall is included because at a low pitch it is the
    wall, not the top face, that leaves the rectangle first. }
  function Fits(const R: Double): Boolean;
  var
    KK, JJ: Integer;
    AA, YY, Extent, MaxExtent: Double;
    PP: TVec3;
    SS: TVec2;
    DD: Double;
  begin
    MaxExtent := 0;
    for KK := 0 to 71 do
    begin
      AA := KK * 5 * Pi / 180;
      for JJ := 0 to 1 do
      begin
        if JJ = 0 then
          YY := 0
        else
          YY := -Math.Max(0.02, FThickness) * R;
        PP := ChartV3(R * Cos(AA), YY, R * Sin(AA));
        if not Ctx.Scene.Space.Project(PP, SS, DD) then
          Exit(False);
        Extent := Math.Max(Abs((SS[0] - Cx) / (W * 0.5)),
          Abs((SS[1] - Cy) / (H * 0.5)));
        if Extent > MaxExtent then
          MaxExtent := Extent;
      end;
    end;
    Result := MaxExtent <= FitLimit;
  end;

begin
  W := ChartRectWidth(Ctx.PlotRect);
  H := ChartRectHeight(Ctx.PlotRect);
  { A horizontal disc seen from a pitched camera is an ellipse: full width,
    but only sin(pitch) of it vertically. Both have to fit. }
  SinPitch := Math.Max(0.25, Sin(FPitch * Pi / 180));
  N := Math.Max(1, Count);
  Result := Math.Min(0.84 * W / (2 * Ppu * N), 0.62 * H / (2 * Ppu * SinPitch));

  if (W <= 2) or (H <= 2) or (Result <= 0) then
    Exit;

  { Those two terms assume a parallel projection: they scale by the depth of the
    target plane only. Under a real camera the near side of the ring is much
    closer than the target, so it is magnified, and at a wide field of view the
    fitted ring leaves the plot while both terms still say "fits" - measured at
    fov 72 / pitch 30, where it overflowed a 690x350 plot by about a third of its
    height. Measure instead of trusting the formula: bisect for the largest
    radius that actually stays inside. A radius that already fits is returned
    unchanged, so every chart that looked right before keeps its exact pixels. }
  Cx := (Ctx.PlotRect[0, 0] + Ctx.PlotRect[1, 0]) * 0.5;
  Cy := (Ctx.PlotRect[0, 1] + Ctx.PlotRect[1, 1]) * 0.5;
  if Fits(Result) then
    Exit;

  Lo := 0;
  Hi := Result;
  Mid := Result * 0.5;
  for Pass := 1 to 14 do
  begin
    Mid := (Lo + Hi) * 0.5;
    if Fits(Mid) then
      Lo := Mid
    else
      Hi := Mid;
  end;
  if Lo <= 0 then
    Result := 0
  else
    Result := Lo;
end;

procedure TChartDisc3DProjSeries.DrawAnnulus(const Ctx: TChartDrawContext;
  const Cx, Cz: Double; const InnerRadius, OuterRadius, Thickness: Double;
  const StartDeg, EndDeg: Double;
  const TopFill, WallFill, HoleFill: TDEColor; const CutFaces: Boolean;
  const LiftY: Double);
var
  Segments, i, N: Integer;
  A0, A1, Span, A, BW, BE, RadA, RadB: Double;
  OuterTop, InnerTop: array of TVec3;
  Face: TArrayVec3;
  Outward: TVec3;
  Stroke: TDEColor;
begin
  Span := EndDeg - StartDeg;
  if Span <= 0 then
    Exit;

  Segments := Math.Max(2, Round(Span / 360 * 72));
  Stroke := ChartColorDarken(TopFill, 0.30);
  A0 := DegToRad(StartDeg);
  A1 := DegToRad(EndDeg);
  RadA := A0;
  RadB := A1;
  { One quad lives in Face at a time; the cap and the cut faces resize it, so
    every block that writes four vertices sets the length first. }
  SetLength(Face, 4);

  { Top ring: one entry per segment boundary.  The walls below build their
    corners from the same angles rather than from these points, because they
    widen each quad to overlap its neighbours. }
  N := Segments + 1;
  SetLength(OuterTop, N);
  SetLength(InnerTop, N);
  for i := 0 to Segments do
  begin
    A := RadA + (RadB - RadA) * i / Segments;
    OuterTop[i] := ChartDiscPoint(Cx, Cz, OuterRadius, A, LiftY);
    if InnerRadius > ChartEpsilon then
      InnerTop[i] := ChartDiscPoint(Cx, Cz, InnerRadius, A, LiftY);
  end;

  { Walls are tessellated so the light can curve around the disc, which means
    two neighbours share an edge.  Each quad is anti aliased on its own, so the
    shared edge ends up covered twice at about half coverage: the halves do not
    add up to one and whatever lies behind - the page background seen through
    the hole, a theme panel behind the disc - leaks through as a hairline comb.
    On dark themes the leak is dark on dark and invisible; on light themes it
    reads as a striped surface.

    The cure is a hairline stroke in the face's own colour: AddPolygon3D now
    shades the stroke when it equals the fill, so the outline is exactly the
    face colour instead of the brighter fogged version, and the seam closes. }
  Outward := ChartV3(0, 1, 0);
  for i := 0 to Segments - 1 do
  begin
    A := RadA + (RadB - RadA) * (i + 0.5) / Segments;
    Outward := ChartV3(Cos(A), 0, Sin(A));
    BW := RadA + (RadB - RadA) * i / Segments;
    BE := RadA + (RadB - RadA) * (i + 1) / Segments;
    Face[0] := ChartDiscPoint(Cx, Cz, OuterRadius, BW, LiftY - Thickness);
    Face[1] := ChartDiscPoint(Cx, Cz, OuterRadius, BW, LiftY);
    Face[2] := ChartDiscPoint(Cx, Cz, OuterRadius, BE, LiftY);
    Face[3] := ChartDiscPoint(Cx, Cz, OuterRadius, BE, LiftY - Thickness);
    ChartDiscProjFace(Ctx.Scene, Face, Outward, WallFill, WallFill, 0.9);
  end;

  { Inner wall faces the hole, so its outward direction is reversed. }
  if InnerRadius > ChartEpsilon then
    for i := 0 to Segments - 1 do
    begin
      A := RadA + (RadB - RadA) * (i + 0.5) / Segments;
      Outward := ChartV3(-Cos(A), 0, -Sin(A));
      BW := RadA + (RadB - RadA) * i / Segments;
      BE := RadA + (RadB - RadA) * (i + 1) / Segments;
      Face[0] := ChartDiscPoint(Cx, Cz, InnerRadius, BW, LiftY - Thickness);
      Face[1] := ChartDiscPoint(Cx, Cz, InnerRadius, BW, LiftY);
      Face[2] := ChartDiscPoint(Cx, Cz, InnerRadius, BE, LiftY);
      Face[3] := ChartDiscPoint(Cx, Cz, InnerRadius, BE, LiftY - Thickness);
      ChartDiscProjFace(Ctx.Scene, Face, Outward, HoleFill, HoleFill, 0.9);
    end;

  { Top cap: outer arc out, inner arc back (or the apex for a pie). }
  N := Segments + 1;
  if InnerRadius > ChartEpsilon then
  begin
    SetLength(Face, N * 2);
    for i := 0 to Segments do
      Face[i] := OuterTop[i];
    for i := 0 to Segments do
      Face[Segments + 1 + i] := InnerTop[Segments - i];
    ChartDiscProjFace(Ctx.Scene, Face, ChartV3(0, 1, 0), TopFill, Stroke, 0.8);
  end
  else
  begin
    SetLength(Face, N + 1);
    Face[0] := ChartV3(Cx, LiftY, Cz);
    for i := 0 to Segments do
      Face[i + 1] := OuterTop[i];
    ChartDiscProjFace(Ctx.Scene, Face, ChartV3(0, 1, 0), TopFill, Stroke, 0.8);
  end;

  { The two straight sides are only visible when the ring is open (gauge). }
  if CutFaces then
  begin
    SetLength(Face, 4);
    if InnerRadius > ChartEpsilon then
    begin
      Face[0] := ChartDiscPoint(Cx, Cz, InnerRadius, RadA, LiftY);
      Face[1] := ChartDiscPoint(Cx, Cz, OuterRadius, RadA, LiftY);
      Face[2] := ChartDiscPoint(Cx, Cz, OuterRadius, RadA, LiftY - Thickness);
      Face[3] := ChartDiscPoint(Cx, Cz, InnerRadius, RadA, LiftY - Thickness);
    end
    else
    begin
      Face[0] := ChartV3(Cx, LiftY, Cz);
      Face[1] := ChartDiscPoint(Cx, Cz, OuterRadius, RadA, LiftY);
      Face[2] := ChartDiscPoint(Cx, Cz, OuterRadius, RadA, LiftY - Thickness);
      Face[3] := ChartV3(Cx, LiftY - Thickness, Cz);
    end;
    ChartDiscProjFace(Ctx.Scene, Face, ChartV3(Sin(RadA), 0, -Cos(RadA)),
      WallFill, WallFill, 0);

    if InnerRadius > ChartEpsilon then
    begin
      Face[0] := ChartDiscPoint(Cx, Cz, InnerRadius, RadB, LiftY);
      Face[1] := ChartDiscPoint(Cx, Cz, OuterRadius, RadB, LiftY);
      Face[2] := ChartDiscPoint(Cx, Cz, OuterRadius, RadB, LiftY - Thickness);
      Face[3] := ChartDiscPoint(Cx, Cz, InnerRadius, RadB, LiftY - Thickness);
    end
    else
    begin
      Face[0] := ChartV3(Cx, LiftY, Cz);
      Face[1] := ChartDiscPoint(Cx, Cz, OuterRadius, RadB, LiftY);
      Face[2] := ChartDiscPoint(Cx, Cz, OuterRadius, RadB, LiftY - Thickness);
      Face[3] := ChartV3(Cx, LiftY - Thickness, Cz);
    end;
    ChartDiscProjFace(Ctx.Scene, Face, ChartV3(-Sin(RadB), 0, Cos(RadB)),
      WallFill, WallFill, 0);
  end;

  { Close whatever the near plane opened through this wedge. The section is the
    same material seen end-on, so it takes the top colour darkened: on every
    theme the top face is the lightest part and the walls step down from it, and
    the cut sits between the two, which is where a sawn edge belongs. }
  DrawCutSection(Ctx, Cx, Cz, LiftY, InnerRadius, OuterRadius, Thickness,
    StartDeg, EndDeg, ChartColorDarken(TopFill, 0.55));
end;

{ The near plane does not just hide the front of a solid, it opens it: the
  polygons that were clipped leave a hole, and behind that hole the inside of the
  ring is suddenly visible, so a cutaway reads as a hollow shell. What a sliced
  solid needs is its cross-section filled.

  Because a wedge is a vertical extrusion of a flat annular sector, the section
  is exact and cheap: the near plane N.P = N.Eye + NearPlane solves to

      y(x, z) = (PlaneC - N0*x - N2*z) / N1,

  a linear height field over the sector footprint. Requiring that height to stay
  inside the extrusion slab (LayerY - Thickness .. LayerY) turns into two
  parallel lines in (x, z), so the section polygon is just the sector clipped by
  those two lines, with every surviving vertex lifted to its y. No sampling, no
  marching, and pie / donut / partial ring all take the same path. }
procedure TChartDisc3DProjSeries.DrawCutSection(const Ctx: TChartDrawContext;
  const Cx, Cz, LayerY, InnerRadius, OuterRadius, Thickness: Double;
  const StartDeg, EndDeg: Double; const Fill: TDEColor);
var
  Cam: TChartCamera;
  Nrm: TVec3;
  PlaneC, N1, La, Lb, Lo, Hi, LK, LMin, LMax, A0, A1, A, Ar, Eps: Double;
  Pad, Cx2, Cz2, PX, PZ, DX, DZ, Len: Double;
  Poly, Buf, OuterPts, InnerPts: TArrayVec2;
  World: TArrayVec3;
  Scr: TArrayVec2;
  DepthSum: Double;
  Cnt: Integer;
  i, J, N, Segments: Integer;

  function FootprintL(const X, Z: Double): Double;
  begin
    Result := Nrm[0] * X + Nrm[2] * Z;
  end;

  { Sutherland-Hodgman against one line of the height field. KeepAbove selects
    which half survives, so the same walk serves both slab boundaries. }
  procedure ClipHalf(const K: Double; const KeepAbove: Boolean);
  var
    i, Cnt, OutN, Prev: Integer;
    Cur, Prv: TVec2;
    SideCur, SidePrv, Den: Double;
  begin
    Cnt := Length(Poly);
    if Cnt < 3 then
      Exit;
    OutN := 0;
    SetLength(Buf, Cnt + 2);
    for i := 0 to Cnt - 1 do
    begin
      Cur := Poly[i];
      Prev := (i + Cnt - 1) mod Cnt;
      Prv := Poly[Prev];
      SideCur := FootprintL(Cur[0], Cur[1]) - K;
      SidePrv := FootprintL(Prv[0], Prv[1]) - K;
      if not KeepAbove then
      begin
        SideCur := -SideCur;
        SidePrv := -SidePrv;
      end;
      if SideCur >= 0 then
      begin
        if SidePrv < 0 then
        begin
          Den := SidePrv - SideCur;
          if Abs(Den) > 1e-12 then
          begin
            Buf[OutN][0] := Prv[0] + (Cur[0] - Prv[0]) * (SidePrv / Den);
            Buf[OutN][1] := Prv[1] + (Cur[1] - Prv[1]) * (SidePrv / Den);
            Inc(OutN);
          end
          else
            Continue;
        end;
        Buf[OutN] := Cur;
        Inc(OutN);
      end
      else if SidePrv >= 0 then
      begin
        Den := SidePrv - SideCur;
        if Abs(Den) > 1e-12 then
        begin
          Buf[OutN][0] := Prv[0] + (Cur[0] - Prv[0]) * (SidePrv / Den);
          Buf[OutN][1] := Prv[1] + (Cur[1] - Prv[1]) * (SidePrv / Den);
          Inc(OutN);
        end;
      end;
    end;
    SetLength(Buf, OutN);
    Poly := Buf;
  end;

begin
  if (not FCutFace) or (Thickness <= ChartEpsilon) or
    (OuterRadius <= ChartEpsilon) then
    Exit;
  { Only a real camera has a near plane; the axonometric modes never clip. }
  if Ctx.Scene.Space.Mode <> cpmPerspective then
    Exit;

  Cam := Ctx.Scene.Space.Camera;
  Nrm := ChartV3Normalize(ChartV3Sub(Cam.Target, Cam.Eye));
  N1 := Nrm[1];
  { A plane parallel to the disc either misses the extrusion or swallows it
    whole; neither leaves a section behind. }
  if Abs(N1) < 1e-6 then
    Exit;
  PlaneC := ChartV3Dot(Nrm, Cam.Eye) + Cam.NearPlane;

  { Height of the plane over the footprint must stay within the slab:
    Lo / Hi are the two lines, sorted for the clip walk. }
  La := PlaneC - N1 * LayerY;
  Lb := PlaneC - N1 * (LayerY - Thickness);
  if N1 > 0 then
  begin
    Lo := La;
    Hi := Lb;
  end
  else
  begin
    Lo := Lb;
    Hi := La;
  end;

  A0 := DegToRad(StartDeg);
  A1 := DegToRad(EndDeg);
  Segments := Math.Max(2, Round((EndDeg - StartDeg) / 360 * 72));
  SetLength(OuterPts, Segments + 1);
  SetLength(InnerPts, Segments + 1);
  for i := 0 to Segments do
  begin
    A := A0 + (A1 - A0) * i / Segments;
    OuterPts[i][0] := Cx + OuterRadius * Cos(A);
    OuterPts[i][1] := Cz + OuterRadius * Sin(A);
    if InnerRadius > ChartEpsilon then
    begin
      InnerPts[i][0] := Cx + InnerRadius * Cos(A);
      InnerPts[i][1] := Cz + InnerRadius * Sin(A);
    end
    else
    begin
      InnerPts[i][0] := Cx;
      InnerPts[i][1] := Cz;
    end;
  end;

  { Whole footprint between the two lines: the plane never entered the slab, so
    nothing was clipped and there is nothing to close. This gate is what keeps
    every chart that does not cut a solid at exactly zero extra geometry. }
  LMin := 1e308;
  LMax := -1e308;
  for i := 0 to Segments do
  begin
    LK := FootprintL(OuterPts[i][0], OuterPts[i][1]);
    if LK < LMin then
      LMin := LK;
    if LK > LMax then
      LMax := LK;
    LK := FootprintL(InnerPts[i][0], InnerPts[i][1]);
    if LK < LMin then
      LMin := LK;
    if LK > LMax then
      LMax := LK;
  end;
  if (LMin >= Lo) and (LMax <= Hi) then
    Exit;

  { The footprint is concave - a ring has a hole - and Sutherland-Hodgman on a
    concave polygon bridges straight across that hole, which fills area that is
    not material and reads as a lid over the hole. Clip convex pieces instead:
    one quad per segment, or one triangle per segment when there is no hole. A
    line cannot split a convex piece in two, so both clips stay exact and the
    union of the pieces is exactly the section. }
  Eps := Math.Max(OuterRadius, 1) * 1e-4;
  { One world unit per pixel at the near plane: the section lies on that plane, so
    this is the scale that turns the sub-pixel overlap into world units. }
  if (FNear > 0) and (ChartRectHeight(Ctx.PlotRect) > 2) then
    Pad := 2 * FNear * Tan(FFov * Pi / 360) / ChartRectHeight(Ctx.PlotRect)
  else
    Pad := 0;
  if Pad <= 0 then
    Pad := OuterRadius * 0.002;
  { Push the whole section a pixel behind the near plane, so the sub-pixel growth
    above can never put a vertex in front of it. }
  Eps := Pad + Eps;
  for i := 0 to Segments - 1 do
  begin
    if InnerRadius > ChartEpsilon then
    begin
      SetLength(Poly, 4);
      Poly[0] := OuterPts[i];
      Poly[1] := OuterPts[i + 1];
      Poly[2] := InnerPts[i + 1];
      Poly[3] := InnerPts[i];
    end
    else
    begin
      SetLength(Poly, 3);
      Poly[0][0] := Cx;
      Poly[0][1] := Cz;
      Poly[1] := OuterPts[i];
      Poly[2] := OuterPts[i + 1];
    end;
    ClipHalf(Lo, True);
    ClipHalf(Hi, False);
    if Length(Poly) < 3 then
      Continue;

    Ar := 0;
    for J := 0 to High(Poly) do
    begin
      N := (J + 1) mod Length(Poly);
      Ar := Ar + Poly[J][0] * Poly[N][1] - Poly[N][0] * Poly[J][1];
    end;
    { A piece a ten-millionth of the disc in area is the rounding error of a
      plane grazing an edge, not a surface. }
    if Abs(Ar) * 0.5 < Sqr(OuterRadius) * 1e-7 then
      Continue;

    { Lift the piece onto the plane, then nudge it a hair behind the near plane:
      a vertex exactly on the plane is a coin flip for the projection. }
    SetLength(World, Length(Poly));
    Cx2 := 0;
    Cz2 := 0;
    for J := 0 to High(Poly) do
    begin
      Cx2 := Cx2 + Poly[J][0];
      Cz2 := Cz2 + Poly[J][1];
    end;
    Cx2 := Cx2 / Length(Poly);
    Cz2 := Cz2 / Length(Poly);
    for J := 0 to High(Poly) do
    begin
      { Grow the piece by less than a pixel away from its own centre. Abutting
        antialiased fills leave a hairline of background along their shared edge,
        and a section has dozens of such edges; a sub-pixel overlap hides them
        without any visible growth of the section outline. }
      DX := Poly[J][0] - Cx2;
      DZ := Poly[J][1] - Cz2;
      Len := Sqrt(DX * DX + DZ * DZ);
      if Len > 1e-9 then
      begin
        PX := Poly[J][0] + DX / Len * Pad;
        PZ := Poly[J][1] + DZ / Len * Pad;
      end
      else
      begin
        PX := Poly[J][0];
        PZ := Poly[J][1];
      end;
      { The height comes from the grown point, not the original: taking it from
        the original would leave the grown vertex just in front of the near plane,
        where it would be clipped a second time and punch holes in the section. }
      LK := FootprintL(PX, PZ);
      A := (PlaneC - LK) / N1;
      if A > LayerY then
        A := LayerY;
      if A < LayerY - Thickness then
        A := LayerY - Thickness;
      { N points from the eye towards the target, so +N is deeper: pushing along
        it puts the section safely behind the near plane, where the projection
        cannot reject it. }
      World[J] := ChartV3(PX + Nrm[0] * Eps, A + Nrm[1] * Eps,
        PZ + Nrm[2] * Eps);
    end;

    { Projected here instead of handed to AddPolygon3D: that path shades every
      polygon by its own normal and mean depth, and on a single flat surface those
      two quantities differ from piece to piece by just enough to band the section
      at every segment boundary. A cut is one flat material, so the whole section
      is drawn in one flat colour. }
    SetLength(Scr, Length(World));
    DepthSum := 0;
    Cnt := 0;
    for J := 0 to High(World) do
    begin
      if not Ctx.Scene.Space.Project(World[J], Scr[J], LK) then
      begin
        Cnt := 0;
        Break;
      end;
      DepthSum := DepthSum + LK;
      Inc(Cnt);
    end;
    if Cnt >= 3 then
      Ctx.Scene.AddScreenPolygon(Scr, DepthSum / Cnt, Fill, Fill, 0, True);
  end;
end;

function TChartDisc3DProjSeries.LabelSize(const Ctx: TChartDrawContext): Double;
begin
  if FLabelSize > 0 then
    Result := FLabelSize
  else
    Result := Ctx.Theme.FontSize;
end;

procedure TChartDisc3DProjSeries.TextAt(const Ctx: TChartDrawContext;
  const P: TVec3; const S: SystemString; const Size: Double;
  const Color: TDEColor; const HAlign: TChartTextAlign;
  const VAlign: TChartTextBaseline);
var
  Screen: TVec2;
  Depth: Double;
begin
  if S = '' then
    Exit;
  if not Ctx.Scene.Space.Project(P, Screen, Depth) then
    Exit;
  Ctx.Canvas.Text(Screen, S, Size, Color, HAlign, VAlign);
end;

procedure TChartDisc3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i: Integer;
  Ppu, K, Thick, Inner, A0, A1, Span, A: Double;
  TopFill, WallFill, HoleFill: TDEColor;
  Size: Double;
  Txt: SystemString;
  TextColor: TDEColor;
begin
  if Length(FSlices) = 0 then
    Exit;
  if FTotal <= ChartEpsilon then
    Exit;
  if not SetupView(Ctx, Ppu) then
    Exit;

  if FRadiusOverride > ChartEpsilon then
    K := FRadiusOverride
  else
    K := FitRadius(Ctx, Ppu, 1);
  if FCenterSilhouette then
    K := CenterAndFit(Ctx, K);
  Thick := FThickness * K;
  Inner := FInner * K;
  Size := LabelSize(Ctx);

  for i := 0 to High(FSlices) do
  begin
    A0 := FSlices[i].StartAngle;
    A1 := FSlices[i].EndAngle;
    Span := A1 - A0;
    if Span <= 0 then
      Continue;
    TopFill := ChartColor(FSlices[i].Color[0], FSlices[i].Color[1],
      FSlices[i].Color[2], FSlices[i].Color[3] * FFillAlpha);
    WallFill := ChartColorDarken(TopFill, 0.34);
    HoleFill := ChartColorDarken(TopFill, 0.52);
    { A full pie, or a ring that closes on itself, has no visible radial cut:
      the neighbouring slice owns that wall, so drawing it would stroke a seam
      through the solid.  Only an open ring, a sweep below a full turn, shows
      its two ends; that condition is the flag handed to DrawAnnulus.  Never
      open a brace inside a brace comment: Delphi closes the comment at the
      inner brace, fpc (NESTEDCOMMENTS is on in Z.Define.inc) never closes it
      and stops at 'Unexpected end of file'. }
    DrawAnnulus(Ctx, 0, 0, Inner, K, Thick, A0, A1, TopFill, WallFill,
      HoleFill, FSweep < 359.5, 0);
  end;

  { The labels are screen-space, so the solids have to be on the canvas first. }
  Ctx.Scene.Flush;

  if FShowLabels then
  begin
    TextColor := Ctx.Theme.TextColor;
    for i := 0 to High(FSlices) do
    begin
      A0 := FSlices[i].StartAngle;
      A1 := FSlices[i].EndAngle;
      if (A1 - A0) < 14 then
        Continue;
      A := DegToRad((A0 + A1) * 0.5);
      Txt := FSlices[i].LabelText;
      if FShowPercent and (FTotal > 0) then
        Txt := Txt + ' ' + Format('%.1f%%', [FSlices[i].Value / FTotal * 100]);
      if Inner > ChartEpsilon then
        TextAt(Ctx, ChartDiscPoint(0, 0, (K + Inner) * 0.5, A, 0), Txt, Size,
          ChartContrastColor(FSlices[i].Color, TextColor), ctaCenter, ctbMiddle)
      else
        TextAt(Ctx, ChartDiscPoint(0, 0, K * 0.62, A, 0), Txt, Size,
          ChartContrastColor(FSlices[i].Color, TextColor), ctaCenter, ctbMiddle);
    end;
  end;

  if (Inner > ChartEpsilon) and (FCenterText <> '') then
  begin
    TextAt(Ctx, ChartV3(0, 0, 0), FCenterText, Size * 1.5,
      Ctx.Theme.TextColor, ctaCenter, ctbMiddle);
    if FSubtitle <> '' then
      TextAt(Ctx, ChartV3(0, -Thick, 0), FSubtitle, Size * 0.92,
        Ctx.Theme.SubtitleColor, ctaCenter, ctbMiddle);
  end;
end;

constructor TChartDonut3DProjSeries.Create;
begin
  inherited Create;
  FInner := 0.46;
  FShowPercent := False;
end;

function TChartDonut3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'donut3dproj';
end;

{ ---------------------------------------------------------------------------- }
{ Gauge                                                                        }
{ ---------------------------------------------------------------------------- }

constructor TChartGauge3DProjSeries.Create;
begin
  inherited Create;
  FInner := 0.58;
  FStartAngle := 200;
  FSweep := 140;
  FThickness := 0.18;
  FPitch := 40;
  FYaw := 0;
  { A gauge row is the widest object in this family, so it uses a long lens:
    the camera sits far away and the dials at the ends stay the same size as
    the ones in the middle. }
  FFov := 14;
  FShowPercent := False;
end;

function TChartGauge3DProjSeries.SeriesTypeName: SystemString;
begin
  Result := 'gauge3dproj';
end;

function TChartGauge3DProjSeries.UsesAxes: Boolean;
begin
  Result := False;
end;

procedure TChartGauge3DProjSeries.Draw(const Ctx: TChartDrawContext);
var
  i, Count, Gauges: Integer;
  Ppu, K, Thick, Inner, A0, Span, Frac, Value, Size, Spacing, Cx: Double;
  Track, Fill, Hole, Wall: TDEColor;
  TrackFill, HoleFill: TDEColor;
  Txt: SystemString;
begin
  if YColumnRef = nil then
    Exit;

  Gauges := 0;
  for i := 0 to YColumnRef.RowCount - 1 do
    if HasSample(i) and (YValue(i) > 0) then
      Inc(Gauges);
  if Gauges = 0 then
    Exit;

  FRangeMax := 100;
  for i := 0 to YColumnRef.RowCount - 1 do
    if HasSample(i) and (YValue(i) > FRangeMax) then
      FRangeMax := YValue(i);

  if not SetupView(Ctx, Ppu) then
    Exit;

  K := FitRadius(Ctx, Ppu, Gauges);
  Thick := FThickness * K;
  Inner := FInner * K;
  Size := Ctx.Theme.FontSize * 0.86;
  Spacing := 2 * K * 1.12;
  Track := ChartColorAlpha(Ctx.Theme.GridColor, 0.30);

  Count := 0;
  for i := 0 to YColumnRef.RowCount - 1 do
  begin
    if not HasSample(i) then
      Continue;
    Value := YValue(i);
    if Value <= 0 then
      Continue;

    { Gauges sit on one row in world space, so the camera gives the outer ones
      the same oblique view it gives the middle one. }
    Cx := (Count - (Gauges - 1) / 2) * Spacing;
    Inc(Count);

    A0 := FStartAngle;
    Frac := EnsureRange(Value / FRangeMax, 0.0, 1.0);
    Span := FSweep * Frac;

    TrackFill := ChartColorAlpha(Track, 0.85);
    HoleFill := ChartColorAlpha(Track, 0.30);
    DrawAnnulus(Ctx, Cx, 0, Inner, K, Thick, A0, A0 + FSweep,
      TrackFill, TrackFill, HoleFill, True, -0.03 * K);

    Fill := Color;
    Wall := ChartColorDarken(Fill, 0.40);
    HoleFill := ChartColorDarken(Fill, 0.55);
    DrawAnnulus(Ctx, Cx, 0, Inner, K, Thick, A0, A0 + Span,
      ChartColor(Fill[0], Fill[1], Fill[2], Fill[3] * FFillAlpha), Wall,
      HoleFill, True, 0);

    { The needle edge caps the value arc. }
    Ctx.Scene.AddLine3D(
      ChartDiscPoint(Cx, 0, Inner, DegToRad(A0 + Span), 0),
      ChartDiscPoint(Cx, 0, K, DegToRad(A0 + Span), 0),
      ChartColorLighten(Fill, 0.15), 2.0);

    Ctx.Scene.Flush;

    if FShowLabels then
    begin
      if XColumnRef <> nil then
        Txt := ChartColumnText(XColumnRef, i)
      else
        Txt := '';
      if Txt <> '' then
        TextAt(Ctx, ChartV3(Cx, -Thick, 0), Txt, Size,
          Ctx.Theme.TickLabelColor, ctaCenter, ctbTop);
    end;

    if FCenterText <> '' then
      TextAt(Ctx, ChartV3(Cx, 0, -Inner * 0.1), FCenterText, Size * 1.35,
        Ctx.Theme.TextColor, ctaCenter, ctbMiddle)
    else
      TextAt(Ctx, ChartV3(Cx, 0, -Inner * 0.1),
        ChartFormatNumber(Value, 0), Size * 1.2, Ctx.Theme.TextColor,
        ctaCenter, ctbMiddle);

    if FSubtitle <> '' then
      TextAt(Ctx, ChartV3(Cx, 0, -Inner * 0.1), FSubtitle, Size * 0.9,
        Ctx.Theme.SubtitleColor, ctaCenter, ctbTop);
  end;
end;

initialization
  RegisterChartSeries('pie3dproj', TChartDisc3DProjSeries);
  RegisterChartSeries('donut3dproj', TChartDonut3DProjSeries);
  RegisterChartSeries('gauge3dproj', TChartGauge3DProjSeries);

end.
