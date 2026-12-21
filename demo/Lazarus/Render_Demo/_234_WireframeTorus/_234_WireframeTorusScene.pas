unit _234_WireframeTorusScene;

{
  Render_Demo 234 - Wireframe torus: the scene.

  Ported from S:\Render_Demo\_234_WireframeTorus\_234_WireframeTorusFrm.pas
  (TDemoWireframeTorus).

  This one has no staging raster at all: it is a vector scene.  A 64 x 22 torus
  mesh is projected through a look-at / perspective pair, then drawn as
  meridians (fixed U, walking V) and parallels (fixed V, walking U).  Depth
  fading and a fixed world light keep the near side bright and the far side
  cold; every third parallel turns warm so the eye can read the twist.

  The projection is the row-vector convention Z.Geometry.Low uses:
  world * view * projection, NDC Y up, screen Y down.

  Live parameters: ORBIT (degrees), HEIGHT (eye Z), FOV (degrees).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.Geometry.Low, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Effects, RenderDemo.Kit;

type
  TDemoWireframeTorus = class(TDemoScene)
  private
    FViewProj: TMatrix;
    FEye: TVector;
    procedure SetupCamera(const Ctx: TDemoContext);
    function ProjectPoint(const P: TVector; out S: TVec2; out Dist: Single): Boolean;
    procedure DrawFloor(D: TDrawEngine);
    procedure DrawTorus(D: TDrawEngine);
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
  end;

function NewWireframeTorusScene: TDemoScene;

implementation

const
  MAJOR_SEG = 64;
  MINOR_SEG = 22;
  MAJOR_R = 1.85;
  MINOR_R = 0.62;

{ Bytes to the engine's 0..1 colour, keeping the alpha the mesh needs. }
function EDC(const AC: TRGB; Alpha: Single): TDEColor;
begin
  Result := C(AC.R / 255.0, AC.G / 255.0, AC.B / 255.0, Alpha);
end;

constructor TDemoWireframeTorus.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '18_wireframe_torus';
  Meta.Title := 'Wireframe Torus';
  Meta.Subtitle := 'Perspective projection with depth-faded meridian and parallel lines';
  Meta.Description := 'A 64 x 22 torus mesh, lit by a fixed world-space direction.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'ORBIT', -180.0, 180.0, 0.0, ' deg');
  SetLiveParamSpec(1, 'HEIGHT', -2.0, 4.0, 3.6, '');
  SetLiveParamSpec(2, 'FOV', 25.0, 75.0, 40.0, ' deg');
end;

procedure TDemoWireframeTorus.SetupCamera(const Ctx: TDemoContext);
var
  View, Proj: TMatrix;
  Up, Center: TVector;
  AHeight, AFov, OrbitRad: Single;
begin
  AHeight := Ctx.LiveParam[1];
  AFov := Ctx.LiveParam[2];
  { The idle six-degree sway keeps the silhouette alive when ORBIT sits at 0. }
  OrbitRad := DegToRad(Ctx.LiveParam[0] + Sin(Ctx.Time * 0.35) * 6.0);
  FEye := VectorMake(Sin(OrbitRad) * 5.6, -Cos(OrbitRad) * 5.6, AHeight, 1.0);
  Center := VectorMake(0.0, 0.0, 0.0, 1.0);
  Up := VectorMake(0.0, 0.0, 1.0, 0.0);
  View := CreateLookAtMatrix(FEye, Center, Up);
  Proj := CreatePerspectiveMatrix(AFov, DEMO_WIDTH / DEMO_HEIGHT, 0.10, 50.0);
  { Row-vector convention: world * view * projection. }
  FViewProj := MatrixMultiply(View, Proj);
end;

function TDemoWireframeTorus.ProjectPoint(const P: TVector; out S: TVec2;
  out Dist: Single): Boolean;
var
  Q: TVector;
  NX, NY: Single;
begin
  Result := False;
  Q := VectorTransform(P, FViewProj);
  { Anything at or behind the eye plane has no meaningful screen position. }
  if Q[3] <= 0.001 then
      Exit;

  NX := Q[0] / Q[3];
  NY := Q[1] / Q[3];
  { Project() maps NDC Y upward; screen Y grows downward, hence 1 - t. }
  S := Vec2((NX * 0.5 + 0.5) * DEMO_WIDTH,
            (1.0 - (NY * 0.5 + 0.5)) * DEMO_HEIGHT);
  Dist := Sqrt(Sqr(P[0] - FEye[0]) + Sqr(P[1] - FEye[1]) + Sqr(P[2] - FEye[2]));
  Result := (S[0] > -40) and (S[0] < DEMO_WIDTH + 40) and
            (S[1] > -40) and (S[1] < DEMO_HEIGHT + 40);
end;

procedure TDemoWireframeTorus.DrawFloor(D: TDrawEngine);
var
  I: Integer;
  A, B: TVector;
  SA, SB: TVec2;
  DA, DB: Single;
  K: Single;
begin
  K := -1.55;
  for I := -3 to 3 do
    begin
      A := VectorMake(I * 1.0, -3.0, K, 1.0);
      B := VectorMake(I * 1.0, 3.0, K, 1.0);
      if ProjectPoint(A, SA, DA) and ProjectPoint(B, SB, DB) then
          D.DrawLine(SA, SB, C(0.10, 0.28, 0.38, 0.28), 1);
      A := VectorMake(-3.0, I * 1.0, K, 1.0);
      B := VectorMake(3.0, I * 1.0, K, 1.0);
      if ProjectPoint(A, SA, DA) and ProjectPoint(B, SB, DB) then
          D.DrawLine(SA, SB, C(0.10, 0.28, 0.38, 0.28), 1);
    end;

  { A single warm axis line marks the world origin below the object. }
  A := VectorMake(-3.0, 0.0, K, 1.0);
  B := VectorMake(3.0, 0.0, K, 1.0);
  if ProjectPoint(A, SA, DA) and ProjectPoint(B, SB, DB) then
      D.DrawLine(SA, SB, C(0.70, 0.45, 0.18, 0.38), 1);
end;

procedure TDemoWireframeTorus.DrawTorus(D: TDrawEngine);
var
  I, J: Integer;
  U, V: Single;
  P1, P2: TVector;
  S1, S2: TVec2;
  D1, D2: Single;
  NX, NY, NZ, Light, Fade, T: Single;
  Col: TRGB;
begin
  { Meridians: fixed U, walk V from pole to pole. }
  for I := 0 to MAJOR_SEG - 1 do
    begin
      U := 2 * Pi * I / MAJOR_SEG;
      P1 := VectorMake((MAJOR_R + MINOR_R) * Cos(U), (MAJOR_R + MINOR_R) * Sin(U), 0, 1.0);
      for J := 0 to MINOR_SEG do
        begin
          V := 2 * Pi * J / MINOR_SEG;
          P2 := VectorMake((MAJOR_R + MINOR_R * Cos(V)) * Cos(U),
                           (MAJOR_R + MINOR_R * Cos(V)) * Sin(U),
                           MINOR_R * Sin(V), 1.0);
          if ProjectPoint(P1, S1, D1) and ProjectPoint(P2, S2, D2) then
            begin
              NX := Cos(U) * Cos(V);
              NY := Sin(U) * Cos(V);
              NZ := Sin(V);
              { Abs() on the dot product lights both faces: a wireframe has no
                inside or outside, so a one-sided term would blink. }
              Light := Clamp01(0.42 + 0.58 * Abs(NX * 0.34 + NY * 0.55 + NZ * 0.76));
              Fade := Clamp01(1.0 - (D2 - 3.6) / 4.0);
              T := Light * (0.35 + 0.65 * Fade);
              Col := Ramp(T, [RGB(16, 58, 88), RGB(40, 190, 225), RGB(170, 245, 255)]);
              D.DrawLine(S1, S2, EDC(Col, 0.31 + 0.69 * T), 1);
            end;
          P1 := P2;
        end;
    end;

  { Parallels: fixed V, walk U around the ring. }
  for J := 0 to MINOR_SEG - 1 do
    begin
      V := 2 * Pi * J / MINOR_SEG;
      P1 := VectorMake((MAJOR_R + MINOR_R * Cos(V)), 0, MINOR_R * Sin(V), 1.0);
      for I := 0 to MAJOR_SEG do
        begin
          U := 2 * Pi * I / MAJOR_SEG;
          P2 := VectorMake((MAJOR_R + MINOR_R * Cos(V)) * Cos(U),
                           (MAJOR_R + MINOR_R * Cos(V)) * Sin(U),
                           MINOR_R * Sin(V), 1.0);
          if ProjectPoint(P1, S1, D1) and ProjectPoint(P2, S2, D2) then
            begin
              NX := Cos(U) * Cos(V);
              NY := Sin(U) * Cos(V);
              NZ := Sin(V);
              Light := Clamp01(0.42 + 0.58 * Abs(NX * 0.34 + NY * 0.55 + NZ * 0.76));
              Fade := Clamp01(1.0 - (D2 - 3.6) / 4.0);
              T := Light * (0.35 + 0.65 * Fade);
              if (J mod 3) = 0 then
                  Col := Ramp(T, [RGB(25, 22, 30), RGB(150, 82, 32), RGB(255, 210, 130)])
              else
                  Col := Ramp(T, [RGB(18, 24, 34), RGB(70, 95, 110), RGB(170, 195, 205)]);
              D.DrawLine(S1, S2, EDC(Col, 0.18 + 0.49 * T), 1);
            end;
          P1 := P2;
        end;
    end;
end;

procedure TDemoWireframeTorus.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  I: Integer;
  Glow: TDERect;
begin
  SetupCamera(Ctx);

  D.FillBox(RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT), C(0.008, 0.016, 0.025, 1.0));
  { A handful of large, very transparent ellipses fake a soft studio falloff. }
  for I := 0 to 5 do
    begin
      Glow := RectV2(800 - (I + 1) * 170, 455 - (I + 1) * 95,
                     800 + (I + 1) * 170, 455 + (I + 1) * 95);
      D.FillEllipse(Glow, C(0.02 + I * 0.006, 0.10 + I * 0.018, 0.14 + I * 0.022, 0.05));
    end;

  DrawFloor(D);
  DrawTorus(D);

  EffectChrome(D, Ctx, '18', 'Wireframe Torus',
    'Perspective projection with depth-faded meridian and parallel lines',
    Format('LIVE CAMERA: orbit / height / fov  /  MESH: %d x %d  /  OUTPUT: ' + CanvasLabelLower,
    [MAJOR_SEG, MINOR_SEG]));
end;

function NewWireframeTorusScene: TDemoScene;
begin
  Result := TDemoWireframeTorus.Create;
end;

end.
