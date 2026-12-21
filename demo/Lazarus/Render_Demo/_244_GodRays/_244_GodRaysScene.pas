unit _244_GodRaysScene;

{
  Render_Demo 244 - Volumetric Light: the scene.

  Ported from S:\Render_Demo\_244_GodRays\_244_GodRaysFrm.pas (TDemoGodRays).

  An angular power falloff (Sin(angle * shafts) ^ 7) modulated by a warped fog
  field, plus a gaussian core at the source.  The dust is sparse by design: the
  source sampled it once per texel of an 80 x 45 grid, so the *count* of specks
  is what matters.  DUST_CUT keeps that count when the grid gets 25x finer; drop
  it and the dust turns into television static.

  Live parameters: SHAFTS, FOG, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoGodRays = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FLiveShafts, FLiveFog, FLiveGlow, FLiveT: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewGodRaysScene: TDemoScene;

implementation

const
  TEX_W = 400;
  TEX_H = 225;
  LANES = 8;

  { Same speck count as the 80 x 45 grid the effect was authored on. }
  DUST_CUT = 1.0 - 0.006 * (80 * 45) / (TEX_W * TEX_H);

constructor TDemoGodRays.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '28_god_rays';
  Meta.Title := 'Volumetric Light';
  Meta.Subtitle := 'Angular shafts through a warped fog density field';
  Meta.Description := 'A warm upper-right source, soft dust and deep teal shadows.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SHAFTS', 8.0, 48.0, 22.0, '');
  SetLiveParamSpec(1, 'FOG', 0.50, 2.00, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.50, 1.50, 1.0, ' x');
end;

destructor TDemoGodRays.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoGodRays.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  { The shaft parameter is a count: a fractional count would make the angular
    frequency and the visual count disagree, so it is rounded once here. }
  FLiveShafts := Round(Ctx.LiveParam[0]);
  FLiveFog := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];
  FLiveT := Ctx.Time;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 5, 10, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoGodRays.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, DX, DY, R, A, Fog, Shaft, Ray, Core, Dust, Vignette, T: Single;
  SrcX, SrcY: Single;
  Col, RayCol: TRGB;
  Dst: PRColor;
begin
  { The source drifts on the clock so the shafts breathe; both offsets are row
    independent, but they are computed once per frame here instead of per texel. }
  SrcX := 0.80 + 0.03 * Sin(FLiveT * 0.35);
  SrcY := 0.17 + 0.02 * Cos(FLiveT * 0.28);

  for Y := ARowLo to ARowHi do
    begin
      V := Y / (TEX_H - 1);
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1);
          DX := U - SrcX;
          DY := V - SrcY;
          { 1.20 / 1.05 weights: the authoring space is 16:9, so an unweighted
            radius would put the source in an ellipse. }
          R := Sqrt(DX * DX * 1.20 + DY * DY * 1.05);
          A := ArcTan2(DY, DX);

          Fog := Fbm2D(U * 5.0 * FLiveFog + 2.0 + FLiveT * 0.05,
            V * 4.0 * FLiveFog - 1.0, 4, 11001);
          { Power 7 is what makes the shafts rays instead of a soft angular
            gradient: it keeps only the crest of each period. }
          Shaft := Sin(A * FLiveShafts + Fog * 1.6 + 0.25 * Sin(R * 7.0) + FLiveT * 0.45);
          Ray := Power(Max(0.0, Shaft), 7.0);

          T := Clamp01(0.10 + Fog * 0.26 + 0.16 * Sin(U * 3.0 + V * 2.0));
          Col := Ramp(T, [RGB(2, 5, 11), RGB(5, 15, 26), RGB(11, 34, 48),
            RGB(30, 62, 72)]);
          Col := MixRGB(Col, RGB(3, 8, 14), Clamp01(0.24 - Fog) * 0.40);

          RayCol := Ramp(Clamp01(R * 1.8),
            [RGB(255, 246, 212), RGB(255, 196, 102), RGB(198, 108, 54)]);
          Col := MixRGB(Col, RayCol, Ray * (0.30 + 0.36 * Exp(-R * 1.2)) * FLiveGlow);
          Col := MixRGB(Col, RGB(255, 214, 154), Exp(-R * 2.8) * 0.14 * FLiveGlow);

          Core := Exp(-(R * R) * 34.0);
          Col := MixRGB(Col, RGB(255, 250, 228), Core * 0.96);
          Col := MixRGB(Col, RGB(255, 214, 154), Core * 0.55);

          { Sparse dust catches the shafts; no continuous star layer. }
          Dust := Hash01(X, Y, 11021);
          if (Dust > DUST_CUT) and (Ray > 0.05) then
              Col := MixRGB(Col, RGB(255, 238, 200), 0.35 * Ray);

          Vignette := Clamp01(Sqrt(Sqr(U - 0.56) * 1.35 + Sqr(V - 0.52) * 1.45) - 0.44);
          Col := MixRGB(Col, RGB(1, 3, 7), Vignette * 0.70);

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoGodRays.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '28', 'Volumetric Light',
    'Angular shafts through a warped fog density field',
    Format('LIVE LIGHT: shafts / fog / glow  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoGodRays.Report(const ALog: TStrings);
begin
  ALog.Add(Format('godrays: grid=%dx%d shafts=%d fog=%.2f build_ms=%.1f',
    [TEX_W, TEX_H, Round(FLiveShafts), FLiveFog, FBuildMs]));
end;

function NewGodRaysScene: TDemoScene;
begin
  Result := TDemoGodRays.Create;
end;

end.
