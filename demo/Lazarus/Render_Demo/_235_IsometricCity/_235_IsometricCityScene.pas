unit _235_IsometricCityScene;

{
  Render_Demo 235 - Isometric city: the scene.

  Ported from S:\Render_Demo\_235_IsometricCity\_235_IsometricCityFrm.pas
  (TDemoIsometricCity).

  A 15 x 15 grid of lots drawn in isometric projection.  Occlusion is real, not
  faked: the painter order is diagonal (S = IX + IY, far to near), so a block
  is always drawn before the blocks that can stand in front of it.

  Geometry per lot: a roof polygon at height H, the east wall and the south
  wall, two columns of windows on each visible face, then the roof on top.
  Corner line work and an antenna on the tallest towers finish the silhouette.

  Height, footprint and vertical scale are all live.

  Live parameters: HEIGHT, SCALE, DENSITY.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Effects, RenderDemo.Kit;

type
  TDemoIsometricCity = class(TDemoScene)
  private
    procedure DrawGround(D: TDrawEngine);
    procedure DrawCity(D: TDrawEngine);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

function NewIsometricCityScene: TDemoScene;

implementation

const
  GRID_N = 15;
  ISO_SCALE = 45.0;
  ISO_ORIGIN_X = 800.0;
  { The origin sits high on the page so the far corner of the grid lands just
    under the header band instead of behind it. }
  ISO_ORIGIN_Y = 148.0;
  COS30 = 0.8660254;
  SIN30 = 0.5;
  FOOT_SIZE = 0.66;

var
  { Frame constants: set once per Render, read by every helper. }
  GLiveHeight: Single = 1.0;
  GLiveScale: Single = 1.0;
  GLiveDensity: Single = 1.0;

function IsoPoint(X, Y, Z: Single): TVec2;
begin
  Result := Vec2(ISO_ORIGIN_X + (X - Y) * COS30 * ISO_SCALE * GLiveScale,
                 ISO_ORIGIN_Y + (X + Y) * SIN30 * ISO_SCALE * GLiveScale -
                 Z * ISO_SCALE * GLiveHeight);
end;

function Poly4(const A, B, C, D: TVec2): TArrayVec2;
begin
  SetLength(Result, 4);
  Result[0] := A;
  Result[1] := B;
  Result[2] := C;
  Result[3] := D;
end;

{ Bytes to engine colour with an explicit alpha. }
function EDC(const AC: TRGB; Alpha: Single): TDEColor;
begin
  Result := C(AC.R / 255.0, AC.G / 255.0, AC.B / 255.0, Alpha);
end;

procedure TDemoIsometricCity.DrawGround(D: TDrawEngine);
var
  I: Integer;
  P: TArrayVec2;
  A, B: TVec2;
begin
  P := Poly4(IsoPoint(-0.5, -0.5, 0), IsoPoint(GRID_N - 0.5, -0.5, 0),
             IsoPoint(GRID_N - 0.5, GRID_N - 0.5, 0), IsoPoint(-0.5, GRID_N - 0.5, 0));
  D.FillPolygon(P, C(0.025, 0.045, 0.075, 1.0));

  { Lane markings run along the tile boundaries. }
  for I := 0 to GRID_N do
    begin
      A := IsoPoint(I, -0.5, 0);
      B := IsoPoint(I, GRID_N - 0.5, 0);
      D.DrawLine(A, B, C(0.10, 0.16, 0.22, 0.75), 1);
      A := IsoPoint(-0.5, I, 0);
      B := IsoPoint(GRID_N - 0.5, I, 0);
      D.DrawLine(A, B, C(0.10, 0.16, 0.22, 0.75), 1);
    end;

  { A soft central glow sits under the city footprint. }
  for I := 0 to 4 do
      D.FillEllipse(RectV2(800 - (I + 1) * 160, 485 - (I + 1) * 70,
                           800 + (I + 1) * 160, 485 + (I + 1) * 70),
        C(0.02 + I * 0.006, 0.06 + I * 0.012, 0.11 + I * 0.018, 0.045));
end;

procedure TDemoIsometricCity.DrawCity(D: TDrawEngine);
var
  S, IX, IY, C1, C2, FL: Integer;
  H, X0, Y0, Foot: Single;
  Base, Tint, TopCol, FaceS, FaceE, WinCol: TRGB;
  Roof, WallS, WallE, Window, Edge: TArrayVec2;
  Z0, WX, WZ, WH, WW: Single;
  Lit: Single;
begin
  for S := 0 to (GRID_N - 1) * 2 do
    for IX := 0 to GRID_N - 1 do
      begin
        IY := S - IX;
        if (IY < 0) or (IY >= GRID_N) then
            Continue;

        { A few deterministic lots stay low to create parks and plazas. }
        H := Hash01(IX, IY, 991);
        if H < 0.14 then
            H := 0.16
        else
            H := 0.55 + Sqr(Hash01(IX, IY, 1301)) * 2.55;
        H := H * GLiveHeight;

        Foot := FOOT_SIZE * GLiveDensity;
        X0 := IX + (1.0 - Foot) * 0.5;
        Y0 := IY + (1.0 - Foot) * 0.5;
        Z0 := 0.0;

        Base := Ramp(Hash01(IX, IY, 1777),
          [RGB(38, 58, 82), RGB(46, 82, 96), RGB(72, 62, 105), RGB(112, 78, 58)]);
        Tint := MixRGB(RGB(10, 16, 25), Base, 0.78);
        TopCol := MixRGB(Tint, RGB(210, 225, 235), 0.16);
        FaceS := MixRGB(Tint, RGB(3, 6, 12), 0.34);
        FaceE := MixRGB(Tint, RGB(3, 6, 12), 0.62);

        Roof := Poly4(IsoPoint(X0, Y0, H), IsoPoint(X0 + Foot, Y0, H),
                      IsoPoint(X0 + Foot, Y0 + Foot, H), IsoPoint(X0, Y0 + Foot, H));
        WallS := Poly4(IsoPoint(X0, Y0 + Foot, Z0), IsoPoint(X0 + Foot, Y0 + Foot, Z0),
                       IsoPoint(X0 + Foot, Y0 + Foot, H), IsoPoint(X0, Y0 + Foot, H));
        WallE := Poly4(IsoPoint(X0 + Foot, Y0, Z0), IsoPoint(X0 + Foot, Y0 + Foot, Z0),
                       IsoPoint(X0 + Foot, Y0 + Foot, H), IsoPoint(X0 + Foot, Y0, H));

        { East face first, then south: the south wall is the one facing the
          viewer and it has to overwrite the shared edge. }
        D.FillPolygon(WallE, EDC(FaceE, 1.0));
        D.FillPolygon(WallS, EDC(FaceS, 1.0));

        { Lit windows: 2 columns on each visible face, 3 to 7 floors. }
        if H >= 0.82 then
          begin
            FL := 2 + Floor(H * 1.8);
            WW := 0.085;
            WH := 0.055;
            for C1 := 0 to 1 do
              for C2 := 0 to FL - 1 do
                begin
                  WX := X0 + 0.16 + C1 * 0.25;
                  WZ := 0.16 + C2 * (H - 0.20) / Max(1, FL - 1);
                  Lit := Hash01(IX * 7 + C1, IY * 13 + C2, 2003);
                  if Lit > 0.43 then
                      WinCol := RGB(255, 196, 96)
                  else
                      WinCol := RGB(18, 29, 38);
                  Window := Poly4(IsoPoint(WX, Y0 + Foot - 0.001, WZ),
                                  IsoPoint(WX + WW, Y0 + Foot - 0.001, WZ),
                                  IsoPoint(WX + WW, Y0 + Foot - 0.001, WZ + WH),
                                  IsoPoint(WX, Y0 + Foot - 0.001, WZ + WH));
                  D.FillPolygon(Window, EDC(WinCol, 0.75));

                  { The east face is seen edge on, so its window strip is laid
                    out along the same X range as the lot's far side. }
                  Window := Poly4(IsoPoint(X0 + Foot - 0.001, WX - X0 + Y0, WZ),
                                  IsoPoint(X0 + Foot - 0.001, WX - X0 + Y0 + WW, WZ),
                                  IsoPoint(X0 + Foot - 0.001, WX - X0 + Y0 + WW, WZ + WH),
                                  IsoPoint(X0 + Foot - 0.001, WX - X0 + Y0, WZ + WH));
                  D.FillPolygon(Window, EDC(WinCol, 0.55));
                end;
          end;

        D.FillPolygon(Roof, EDC(TopCol, 1.0));
        Edge := Poly4(IsoPoint(X0, Y0, H), IsoPoint(X0 + Foot, Y0, H),
                      IsoPoint(X0 + Foot, Y0 + Foot, H), IsoPoint(X0, Y0 + Foot, H));
        { DrawPolygon does not exist in this engine build; a closed polyline is
          the same thing and is what the rest of the ported set uses. }
        D.DrawArrayLine(Edge, True, C(0.55, 0.82, 0.90, 0.55), 1);
        D.DrawLine(IsoPoint(X0 + Foot, Y0, Z0), IsoPoint(X0 + Foot, Y0, H),
          C(0.20, 0.42, 0.52, 0.32), 1);

        { A single antenna on the tallest blocks adds silhouette variety. }
        if H > 2.55 then
          begin
            D.DrawLine(IsoPoint(X0 + Foot * 0.55, Y0 + Foot * 0.55, H),
              IsoPoint(X0 + Foot * 0.55, Y0 + Foot * 0.55, H + 0.42),
              C(0.60, 0.90, 0.95, 0.60), 1);
            D.FillEllipse(IsoPoint(X0 + Foot * 0.55, Y0 + Foot * 0.55, H + 0.42),
              2.5, C(1.0, 0.45, 0.30, 0.95));
          end;
      end;
end;

constructor TDemoIsometricCity.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '19_isometric_city';
  Meta.Title := 'Isometric City';
  Meta.Subtitle := 'A deterministic block city with real isometric occlusion';
  Meta.Description := 'Fifteen by fifteen lots, painted from far to near.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'HEIGHT', 0.50, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'SCALE', 0.80, 1.20, 1.0, ' x');
  SetLiveParamSpec(2, 'DENSITY', 0.50, 1.50, 1.0, ' x');
end;

procedure TDemoIsometricCity.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Y, I: Integer;
begin
  { A slow breathing height keeps the skyline alive without moving the camera. }
  GLiveHeight := Ctx.LiveParam[0] * (1.0 + Sin(Ctx.Time * 0.55) * 0.10);
  GLiveScale := Ctx.LiveParam[1];
  GLiveDensity := Ctx.LiveParam[2];

  for I := 0 to 11 do
    begin
      Y := I * 76;
      D.FillBox(RectV2(0, Y, DEMO_WIDTH, Y + 76),
        C(0.006 + I * 0.001, 0.012 + I * 0.002, 0.035 + I * 0.004, 1.0));
    end;

  DrawGround(D);
  DrawCity(D);

  EffectChrome(D, Ctx, '19', 'Isometric City',
    'A deterministic block city with real isometric occlusion',
    'LIVE CITY: height / scale / density  /  LOTS: 15 x 15  /  OUTPUT: ' + CanvasLabelLower);
end;

function NewIsometricCityScene: TDemoScene;
begin
  Result := TDemoIsometricCity.Create;
end;

end.
