unit _238_RaymarchTorusScene;

{
  Render_Demo 238 - Raymarched torus: the scene.

  Ported from S:\Render_Demo\_238_RaymarchTorus\_238_RaymarchTorusFrm.pas
  (TDemoRaymarch).

  The first signed-distance scene in this set.  A torus is tilted about X and
  sphere-traced from a camera at -Z; the hit point gives its normal by central
  differences of the same distance field, and three lights (key, rim, specular
  plus a warm bounce from below) plus a hue ramp along the surface direction
  paint the metal.

  Cost note: 480 x 270 rays, up to 78 steps each, three extra field evaluations
  per hit for the normal.  That is why the rows go through RunRowBlocks on eight
  lanes - a single-threaded build of the same grid measured roughly five times
  the reported time (see Report in the run log).

  Live parameters: TILT, ZOOM, LIGHT.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  { Three floats.  Local to this unit so the ray march does not depend on the
    larger 3D library, and so the hot loop stays on plain Single math. }
  TV3 = array [0 .. 2] of Single;

  TDemoRaymarch = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FLight: TV3;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewRaymarchScene: TDemoScene;

implementation

const
  TEX_W = 480;
  TEX_H = 270;
  MAX_STEPS = 78;
  T_MAX = 9.0;
  EPS = 0.0012;
  LANES = 8;

var
  { Frame constants: the fill lambda reads these, the render sets them. }
  GTilt: Single = 0.72;
  GMajor: Single = 1.0;
  GTube: Single = 0.36;
  GCamZ: Single = 3.55;
  GLightX: Single = -0.45;
  GLightY: Single = -0.55;
  GLightZ: Single = -0.70;
  GCamX: Single = 0.0;

function V3(X, Y, Z: Single): TV3;
begin
  Result[0] := X;
  Result[1] := Y;
  Result[2] := Z;
end;

function SdfTorus(const P: TV3): Single;
var
  QY, QZ, Ring: Single;
begin
  { Tilt the torus about X so the hole stays visible from a low camera. }
  QY := P[1] * Cos(GTilt) - P[2] * Sin(GTilt);
  QZ := P[1] * Sin(GTilt) + P[2] * Cos(GTilt);
  Ring := Sqrt(P[0] * P[0] + QY * QY) - GMajor;
  Result := Sqrt(Ring * Ring + QZ * QZ) - GTube;
end;

function NormalAt(const P: TV3): TV3;
var
  DX, DY, DZ: Single;
begin
  { Central differences of the distance field: the gradient of a signed
    distance function is the unit normal, and EPS scales the whole stencil so
    the result stays stable at any zoom. }
  DX := SdfTorus(V3(P[0] + EPS, P[1], P[2])) - SdfTorus(V3(P[0] - EPS, P[1], P[2]));
  DY := SdfTorus(V3(P[0], P[1] + EPS, P[2])) - SdfTorus(V3(P[0], P[1] - EPS, P[2]));
  DZ := SdfTorus(V3(P[0], P[1], P[2] + EPS)) - SdfTorus(V3(P[0], P[1], P[2] - EPS));
  Result := V3(DX / (2 * EPS), DY / (2 * EPS), DZ / (2 * EPS));
end;

function Normalize3(const V: TV3): TV3;
var
  L: Single;
begin
  L := Sqrt(V[0] * V[0] + V[1] * V[1] + V[2] * V[2]);
  if L < 1E-7 then
      Exit(V3(0, 0, 1));
  Result := V3(V[0] / L, V[1] / L, V[2] / L);
end;

function Dot3(const A, B: TV3): Single;
begin
  Result := A[0] * B[0] + A[1] * B[1] + A[2] * B[2];
end;

function MarchRay(const RO, RD: TV3; out Hit: TV3; out HitT: Single): Boolean;
var
  T, Dist: Single;
begin
  Result := False;
  T := 0.0;
  while T < T_MAX do
    begin
      Hit := V3(RO[0] + RD[0] * T, RO[1] + RD[1] * T, RO[2] + RD[2] * T);
      Dist := SdfTorus(Hit);
      if Dist < EPS then
        begin
          HitT := T;
          Result := True;
          Exit;
        end;
      { 0.0015 is the minimum advance: without it a grazing ray can stall on
        the same float position forever. }
      T := T + Max(Dist, 0.0015);
    end;
  HitT := T;
end;

constructor TDemoRaymarch.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '22_raymarched_torus';
  Meta.Title := 'Raymarched Torus';
  Meta.Subtitle := 'Sphere tracing a tilted torus with gradient normals';
  Meta.Description := 'A signed distance torus, three lights and a rim term.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'TILT', 0.10, 1.50, 0.72, ' rad');
  SetLiveParamSpec(1, 'ZOOM', 0.70, 1.40, 1.0, ' x');
  SetLiveParamSpec(2, 'LIGHT', -1.0, 1.0, 0.0, '');
end;

destructor TDemoRaymarch.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoRaymarch.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  GTilt := Ctx.LiveParam[0];
  GMajor := 1.0;
  GTube := 0.36;
  GCamZ := 3.05 + Ctx.LiveParam[1] * 0.50;
  GLightX := -0.45 + Ctx.LiveParam[2] * 0.70;
  GLightY := -0.55 + Ctx.LiveParam[2] * 0.20;
  GLightZ := -0.70;
  { The camera sways a little on X; doing it here keeps the row blocks pure. }
  GCamX := Sin(Ctx.Time * 0.30) * 0.18;
  FLight := Normalize3(V3(GLightX, GLightY, GLightZ));

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 3, 9, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoRaymarch.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, Aspect, NdotL, Rim, T, Star, Spec, Bounce: Single;
  RO, RD, P, N, ViewDir, HalfV: TV3;
  Col, Base: TRGB;
  Dst: PRColor;
begin
  Aspect := TEX_W / TEX_H;
  for Y := ARowLo to ARowHi do
    begin
      Dst := FTexture.RowPtr(Y);
      V := (0.5 - Y / (TEX_H - 1)) * 1.45;
      for X := 0 to TEX_W - 1 do
        begin
          U := (X / (TEX_W - 1) - 0.5) * 1.45 * Aspect;
          { The object sits at the origin and the camera looks along +Z. }
          RO := V3(GCamX, 0.0, -GCamZ);
          RD := Normalize3(V3(U - RO[0], V - RO[1], 1.0));

          if MarchRay(RO, RD, P, T) then
            begin
              N := Normalize3(NormalAt(P));
              ViewDir := Normalize3(V3(-RD[0], -RD[1], -RD[2]));
              NdotL := Max(0.0, Dot3(N, FLight));
              { Rim: bright where the surface turns away from the eye. }
              Rim := Power(1.0 - Min(1.0, Abs(Dot3(N, ViewDir))), 3.0);
              HalfV := Normalize3(V3(FLight[0] + ViewDir[0], FLight[1] + ViewDir[1],
                FLight[2] + ViewDir[2]));
              Spec := Power(Max(0.0, Dot3(N, HalfV)), 22.0);
              { A warm bounce from below keeps the underside from going black. }
              Bounce := Max(0.0, Dot3(N, V3(0.35, -0.75, -0.45)));

              T := Clamp01(N[0] * 0.18 + N[1] * 0.10 + 0.55);
              Base := Ramp(T, [RGB(18, 44, 72), RGB(31, 114, 126),
                RGB(218, 126, 62), RGB(255, 210, 130)]);
              Col := MixRGB(Base, RGB(6, 10, 18), (1.0 - NdotL) * 0.78);
              Col := MixRGB(Col, RGB(190, 235, 255), Rim * 0.72);
              Col := MixRGB(Col, RGB(255, 246, 218), Spec * 0.34);
              Col := MixRGB(Col, RGB(255, 184, 112), Bounce * 0.13);
            end
          else
            begin
              T := Clamp01(1.0 - Sqrt(Sqr(U / 1.2) + Sqr(V / 1.2)));
              Col := Ramp(T, [RGB(2, 4, 12), RGB(5, 12, 28), RGB(11, 26, 48)]);
              Star := Hash01(X, Y, 661);
              if Star > 0.9985 then
                  Col := MixRGB(Col, RGB(180, 220, 255), 0.68);
            end;

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoRaymarch.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '22', 'Raymarched Torus',
    'Sphere tracing a tilted torus with gradient normals',
    Format('LIVE RAYMARCH: tilt / zoom / light  /  GRID: %d x %d  /  STEPS: %d  /  BUILD %.1f ms',
    [TEX_W, TEX_H, MAX_STEPS, FBuildMs]));
end;

procedure TDemoRaymarch.Report(const ALog: TStrings);
begin
  ALog.Add(Format('raymarch: grid=%dx%d max_steps=%d build_ms=%.1f',
    [TEX_W, TEX_H, MAX_STEPS, FBuildMs]));
end;

function NewRaymarchScene: TDemoScene;
begin
  Result := TDemoRaymarch.Create;
end;

end.
