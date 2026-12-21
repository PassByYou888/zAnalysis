unit _237_MandalaScene;

{
  Render_Demo 237 - Radial mandala: the scene.

  Ported from S:\Render_Demo\_237_Mandala\_237_MandalaFrm.pas (TDemoMandala).

  A vector composition on top of a static 480 x 270 backdrop.  Drawing order is
  the design: spokes, five rings, rim ticks, four petal rings (18 / 18 / 12 / 8
  petals, outer first), then an eight-point star and 24 glow points.

  Each petal is a four-point kite - in, mid-left, out, mid-right - and every
  other petal alternates its fill, which is what makes the rings read as woven
  rather than flat.  Polygons are wind-corrected before filling: the engine
  fills whatever the winding says, and a petal built clockwise would otherwise
  punch a hole instead of painting.

  Live parameters: SPIN, SCALE, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoMandala = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    procedure BuildBackground;
    procedure DrawPetalRing(D: TDrawEngine; Count, RIn, RMid, ROut: Integer;
      const FillA, FillB, Edge: TRGB; Alpha: Single);
    procedure DrawMandala(D: TDrawEngine);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMandalaScene: TDemoScene;

implementation

const
  TEX_W = 480;
  TEX_H = 270;
  CX = 800.0;
  CY = 450.0;

var
  { Frame constants: set once per Render, read by Polar and the petal rings. }
  GLiveSpin: Single = 0.0;
  GLiveScale: Single = 1.0;
  GLiveGlow: Single = 1.0;

{ Bytes to engine colour with an explicit alpha. }
function EDC(const AC: TRGB; Alpha: Single): TDEColor;
begin
  Result := C(AC.R / 255.0, AC.G / 255.0, AC.B / 255.0, Alpha);
end;

function Polar(R, A: Single): TVec2;
begin
  Result := Vec2(CX + R * GLiveScale * Cos(A + GLiveSpin),
    CY + R * GLiveScale * Sin(A + GLiveSpin));
end;

{ Fill only works on a positively wound polygon: reverse in place when the
  signed area says the four points were given clockwise. }
procedure MakePositive(var P: TArrayVec2);
var
  I, L: Integer;
  T: TVec2;
begin
  if PolygonArea(P) >= 0 then
      Exit;
  L := Length(P);
  for I := 0 to (L div 2) - 1 do
    begin
      T := P[I];
      P[I] := P[L - 1 - I];
      P[L - 1 - I] := T;
    end;
end;

constructor TDemoMandala.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '21_mandala';
  Meta.Title := 'Radial Mandala';
  Meta.Subtitle := 'Eighteen-fold petals, rings, spokes and glow points';
  Meta.Description := 'A symmetric geometric composition with layered fills.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SPIN', -1.0, 1.0, 1.0, ' x');
  SetLiveParamSpec(1, 'SCALE', 0.80, 1.20, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoMandala.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoMandala.BuildBackground;
var
  Watch: Double;
  X, Y: Integer;
  U, V, D, Glow, N: Single;
  Col: TRGB;
begin
  if FTexture <> nil then
      Exit;

  Watch := PerfMs;
  FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 4, 10, 255));

  for Y := 0 to TEX_H - 1 do
    for X := 0 to TEX_W - 1 do
      begin
        U := X / (TEX_W - 1);
        V := Y / (TEX_H - 1);
        { Elliptical falloff: the glow has to follow the 16:9 page. }
        D := Sqrt(Sqr((U - 0.5) * 1.55) + Sqr(V - 0.5));
        Glow := Clamp01(1.0 - D * 2.05);
        N := Fbm2D(U * 3.0, V * 3.0, 3, 4211) * 0.04;
        Col := Ramp(Glow + N, [RGB(1, 3, 9), RGB(4, 13, 28), RGB(16, 32, 42),
          RGB(18, 45, 40)]);
        FTexture.Pixel[X, Y] := RGBColor(Col, 255);
      end;

  FBuildMs := PerfMs - Watch;
end;

procedure TDemoMandala.DrawPetalRing(D: TDrawEngine; Count, RIn, RMid, ROut: Integer;
  const FillA, FillB, Edge: TRGB; Alpha: Single);
var
  I: Integer;
  A, Half: Single;
  P: TArrayVec2;
  Col: TRGB;
begin
  { 0.82 of a full sector keeps a visible gap between petals. }
  Half := Pi / Count * 0.82;
  SetLength(P, 4);
  for I := 0 to Count - 1 do
    begin
      A := 2 * Pi * I / Count - Pi / 2;
      P[0] := Polar(RIn, A);
      P[1] := Polar(RMid, A - Half);
      P[2] := Polar(ROut, A);
      P[3] := Polar(RMid, A + Half);
      MakePositive(P);

      if (I mod 2) = 0 then
          Col := FillA
      else
          Col := FillB;
      D.FillPolygon(P, EDC(Col, Alpha * GLiveGlow));
      { DrawPolygon is not in this engine build; a closed polyline is the same. }
      D.DrawArrayLine(P, True, EDC(Edge, 0.85), 1.6);
    end;
end;

procedure TDemoMandala.DrawMandala(D: TDrawEngine);
var
  I: Integer;
  A, R: Single;
  P: TArrayVec2;
  Ring: TVec2;
begin
  { Outer radiation: low-alpha spokes behind the petal rings. }
  for I := 0 to 71 do
    begin
      A := 2 * Pi * I / 72;
      D.DrawLine(Polar(250, A), Polar(438, A), C(0.18, 0.42, 0.46, 0.22), 1);
    end;

  { Rings first, so the petals sit above the line work. }
  Ring := Vec2(CX, CY);
  D.DrawEllipse(Ring, 430, C(0.18, 0.55, 0.60, 0.65), 2);
  D.DrawEllipse(Ring, 395, C(0.55, 0.48, 0.24, 0.55), 1);
  D.DrawEllipse(Ring, 320, C(0.24, 0.52, 0.60, 0.40), 1);
  D.DrawEllipse(Ring, 248, C(0.55, 0.36, 0.24, 0.38), 1);
  D.DrawEllipse(Ring, 164, C(0.24, 0.58, 0.65, 0.42), 1);

  { Tick marks on the outer rim; every third one is the long gold tick. }
  for I := 0 to 71 do
    begin
      A := 2 * Pi * I / 72;
      if (I mod 3) = 0 then
          D.DrawLine(Polar(420, A), Polar(442, A), C(0.90, 0.72, 0.32, 0.72), 2)
      else
          D.DrawLine(Polar(424, A), Polar(436, A), C(0.20, 0.62, 0.70, 0.45), 1);
    end;

  DrawPetalRing(D, 18, 268, 330, 392,
    RGB(135, 74, 34), RGB(22, 74, 82), RGB(235, 180, 90), 0.30);
  DrawPetalRing(D, 18, 148, 215, 268,
    RGB(36, 78, 105), RGB(92, 48, 104), RGB(95, 220, 225), 0.42);
  DrawPetalRing(D, 12, 52, 105, 156,
    RGB(120, 42, 92), RGB(126, 92, 36), RGB(255, 168, 190), 0.52);
  DrawPetalRing(D, 8, 12, 48, 88,
    RGB(20, 84, 78), RGB(84, 44, 104), RGB(230, 240, 190), 0.64);

  { A small eight-point star anchors the centre. }
  SetLength(P, 8);
  for I := 0 to 7 do
    begin
      A := 2 * Pi * I / 8 - Pi / 2;
      if (I mod 2) = 0 then
          R := 58
      else
          R := 20;
      P[I] := Polar(R, A);
    end;
  MakePositive(P);
  D.FillPolygon(P, C(1.0, 0.78, 0.34, 0.72));
  D.DrawArrayLine(P, True, C(1.0, 0.94, 0.70, 0.95), 2);

  { Glow points every 15 degrees on the middle ring. }
  for I := 0 to 23 do
    begin
      A := 2 * Pi * I / 24 - Pi / 2;
      if (I mod 3) = 0 then
          D.FillEllipse(Polar(320, A), 4.0, C(0.70, 0.94, 1.0, 0.70))
      else
          D.FillEllipse(Polar(320, A), 2.2, C(0.70, 0.94, 1.0, 0.70));
    end;
end;

procedure TDemoMandala.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  GLiveSpin := Ctx.Time * 0.16 * Ctx.LiveParam[0];
  GLiveScale := Ctx.LiveParam[1];
  GLiveGlow := Ctx.LiveParam[2];

  BuildBackground;
  DrawColorGrid(D, FTexture);
  DrawMandala(D);

  EffectChrome(D, Ctx, '21', 'Radial Mandala',
    'Eighteen-fold petals, rings, spokes and glow points',
    Format('LIVE MANDALA: spin / scale / glow  /  BACKDROP: %d x %d  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H]));
end;

procedure TDemoMandala.Report(const ALog: TStrings);
begin
  ALog.Add(Format('mandala: backdrop=%dx%d build_ms=%.1f petals=56',
    [TEX_W, TEX_H, FBuildMs]));
end;

function NewMandalaScene: TDemoScene;
begin
  Result := TDemoMandala.Create;
end;

end.
