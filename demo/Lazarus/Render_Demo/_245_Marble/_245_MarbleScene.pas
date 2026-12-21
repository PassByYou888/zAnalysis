unit _245_MarbleScene;

{
  Render_Demo 245 - Marble Strata: the scene.

  Ported from S:\Render_Demo\_245_Marble\_245_MarbleFrm.pas (TDemoMarble).

  Procedural slab: two octave-rich domain warps plus one very low frequency
  warp.  The low frequency field is what keeps the vein network from tiling -
  without it every cell of the lattice comes out the same size and the stone
  reads as a printed grid.  Vein thickness follows the warp rather than being
  constant, so a vein runs wide across one corner and pinches shut in another.

  The gold flecks are a property of the stone, not of the grid: GOLD_CUT keeps
  the count when the grid is 36x finer than the 80 x 45 the effect was authored
  on.

  Live parameters: SCALE, VEINS, FLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoMarble = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FLiveScale, FLiveVeins, FLiveFlow, FLiveT: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMarbleScene: TDemoScene;

implementation

const
  TEX_W = 480;
  TEX_H = 270;
  LANES = 8;

  { 1.5 % of the old 80 x 45 texels carried a fleck; keep that count. }
  GOLD_CUT = 1.0 - 0.015 * (80 * 45) / (TEX_W * TEX_H);

constructor TDemoMarble.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '29_marble';
  Meta.Title := 'Marble Strata';
  Meta.Subtitle := 'Domain-warped calcite veins in dark green stone';
  Meta.Description := 'A polished slab with two scales of vein networks and gold flecks.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SCALE', 0.70, 1.50, 1.0, ' x');
  SetLiveParamSpec(1, 'VEINS', 0.60, 1.40, 1.0, ' x');
  SetLiveParamSpec(2, 'FLOW', 0.0, 2.0, 1.0, ' x');
end;

destructor TDemoMarble.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoMarble.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveScale := Ctx.LiveParam[0];
  FLiveVeins := Ctx.LiveParam[1];
  FLiveFlow := Ctx.LiveParam[2];
  FLiveT := Ctx.Time;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(8, 18, 16, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoMarble.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, W1, W2, W3, Phase, Vein, Vein2, VeinW, Mask: Single;
  Grain, Gold, Vignette, T: Single;
  VDrift: Single;
  Col, Base, VeinCol: TRGB;
  Dst: PRColor;
begin
  { The vertical drift is a sine of the clock, so it is the same for every texel
    of the frame: hoisting it also lets the row loop keep V as a pure index. }
  VDrift := Sin(FLiveT * 0.4) * 0.012 * FLiveFlow;

  for Y := ARowLo to ARowHi do
    begin
      V := Y / (TEX_H - 1) + VDrift;
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1) + FLiveT * 0.010 * FLiveFlow;

          { Four octaves: the finest one still spans about eight texels, so it
            reads as stone grain instead of per-texel speckle. }
          W1 := Fbm2D(U * 1.8 * FLiveScale + 3.2, V * 1.8 * FLiveScale - 1.4,
            4, 12001);
          W2 := Fbm2D(U * 2.9 * FLiveScale - W1 * 0.9 + 1.0,
            V * 2.9 * FLiveScale + W1 * 1.1, 4, 12013);
          W3 := Fbm2D(U * 0.85 + 7.0, V * 0.85 + 5.0, 2, 12027);

          { Wide vein family: phase rates put it near six texels per cycle. }
          Phase := (U * 5.2 + V * 2.6 + W3 * 3.0 + W1 * 1.9 + W2 * 0.6) * Pi;
          VeinW := 2.0 + 5.0 * W2;
          Mask := Clamp01(1.45 - W1 * 1.9);
          Vein := Exp(-Abs(Sin(Phase)) * VeinW * FLiveVeins) * Mask;

          { Fine family: it only survives where the warp is high, so the webbing
            appears in patches instead of tiling the slab. }
          Phase := (U * 11.0 - V * 5.0 + W3 * 2.2 + W2 * 1.2 + W1 * 0.5) * Pi;
          VeinW := 3.0 + 4.0 * W1;
          Mask := Clamp01(W1 * 2.4 - 1.0);
          Vein2 := Exp(-Abs(Sin(Phase)) * VeinW * FLiveVeins) * Mask;

          T := Clamp01(0.24 + W1 * 0.42 + W2 * 0.18);
          Base := Ramp(T, [RGB(4, 12, 11), RGB(9, 24, 21), RGB(17, 36, 30),
            RGB(32, 44, 34)]);
          Col := MixRGB(Base, RGB(2, 7, 7), Clamp01(0.20 - W2) * 0.42);

          { One calcite family per branch: the tone follows the branch, so a vein
            stays the same mineral from end to end. }
          VeinCol := MixRGB(RGB(232, 226, 204), RGB(246, 238, 218),
            Clamp01(W2 * 1.4 + 0.5));
          if Vein2 > 0.55 then
              VeinCol := MixRGB(VeinCol, RGB(208, 174, 108), 0.35);
          Col := MixRGB(Col, VeinCol, Clamp01((Vein * 0.80 + Vein2 * 0.30) * FLiveVeins));

          { Gold flecks only occur inside the wider vein branches. }
          Gold := Hash01(X, Y, 12041);
          if (Gold > GOLD_CUT) and (Vein > 0.35) then
              Col := MixRGB(Col, RGB(246, 196, 96), 0.40);

          { Grain is a signed perturbation, but MixRGB clamps its weight, so only
            the lightening half survives: a darkening grain would need a separate
            path and the source behaved the same way. }
          Grain := (Hash01(X, Y, 12053) - 0.5) * 0.030;
          Col := MixRGB(Col, RGB(255, 255, 244), Grain);

          Vignette := Clamp01(Sqrt(Sqr(U - 0.52) * 1.4 + Sqr(V - 0.50) * 1.3) - 0.45);
          Col := MixRGB(Col, RGB(1, 4, 4), Vignette * 0.55);

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoMarble.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '29', 'Marble Strata',
    'Domain-warped calcite veins in dark green stone',
    Format('LIVE MARBLE: scale / veins / flow  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoMarble.Report(const ALog: TStrings);
begin
  ALog.Add(Format('marble: grid=%dx%d scale=%.2f veins=%.2f build_ms=%.1f',
    [TEX_W, TEX_H, FLiveScale, FLiveVeins, FBuildMs]));
end;

function NewMarbleScene: TDemoScene;
begin
  Result := TDemoMarble.Create;
end;

end.
