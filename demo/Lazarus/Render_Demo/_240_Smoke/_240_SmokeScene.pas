unit _240_SmokeScene;

{
  Render_Demo 240 - Smoke Advection: the scene.

  Ported from S:\Render_Demo\_240_Smoke\_240_SmokeFrm.pas (TDemoSmoke).

  Two domain-warp fields (WX, WY) displace a five octave density field, and a
  fourth, finer field paints the emissive wisps.  That is seventeen noise
  evaluations per texel, which is why the grid stops at 400 x 225: it is five
  times finer than the 80 x 45 the Delphi suite could afford per texel, and the
  eight row blocks keep one frame inside the budget.

  Live parameters: WARP, DENSITY, FLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoSmoke = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FLiveT, FLiveWarp, FLiveDensity, FLiveFlow: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewSmokeScene: TDemoScene;

implementation

const
  TEX_W = 400;
  TEX_H = 225;
  LANES = 8;

constructor TDemoSmoke.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '24_smoke';
  Meta.Title := 'Smoke Advection';
  Meta.Subtitle := 'Two domain-warp fields feeding a turbulent density field';
  Meta.Description := 'Layered fBm smoke with cold body and warm filament highlights.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'WARP', 0.50, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'DENSITY', 0.50, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'FLOW', 0.0, 2.0, 1.0, ' x');
end;

destructor TDemoSmoke.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoSmoke.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveT := Ctx.Time;
  FLiveWarp := Ctx.LiveParam[0];
  FLiveDensity := Ctx.LiveParam[1];
  FLiveFlow := Ctx.LiveParam[2];

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 4, 9, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoSmoke.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, WX, WY, D, D2, T, Wisp, Vignette: Single;
  Col: TRGB;
  Dst: PRColor;
begin
  for Y := ARowLo to ARowHi do
    begin
      Dst := FTexture.RowPtr(Y);
      { The vertical drift is a property of the row, so it leaves the texel
        loop; the horizontal drift still changes per texel. }
      V := Y / (TEX_H - 1) + Sin(FLiveT * 0.35) * 0.015 * FLiveFlow;
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1) + FLiveT * 0.020 * FLiveFlow;

          WX := Fbm2D(U * 2.15 + 3.10 + FLiveT * 0.04, V * 2.15 - 0.80, 4, 7001);
          WY := Fbm2D(U * 2.15 - 1.70, V * 2.15 + 2.40 + FLiveT * 0.03, 4, 7013);
          D := Fbm2D(U * 3.30 + WX * 1.95 * FLiveWarp + 2.0,
            V * 3.30 + WY * 1.70 * FLiveWarp, 5, 7027);
          D2 := Fbm2D(U * 5.20 - WX * 1.30 + 0.5, V * 5.20 + WY * 1.85, 4, 7039);

          T := Clamp01(((D * 0.82 + D2 * 0.18) - 0.5) * FLiveDensity + 0.5);

          { Four bands rather than one long ramp: the transitions were authored
            so that each band ends where the next begins, which keeps the
            density steps invisible while letting the palette change slope. }
          if T < 0.24 then
              Col := Ramp(T / 0.24, [RGB(2, 4, 10), RGB(4, 11, 26), RGB(8, 22, 44)])
          else if T < 0.50 then
              Col := Ramp((T - 0.24) / 0.26,
                [RGB(8, 22, 44), RGB(14, 62, 76), RGB(26, 105, 104)])
          else if T < 0.74 then
              Col := Ramp((T - 0.50) / 0.24,
                [RGB(26, 105, 104), RGB(72, 76, 126), RGB(154, 84, 108)])
          else
              Col := Ramp((T - 0.74) / 0.26,
                [RGB(154, 84, 108), RGB(242, 132, 76), RGB(255, 222, 180)]);

          { Only the crest of the second field gets an emissive rim. }
          Wisp := Power(Clamp01(1.0 - Abs(D2 - 0.52) * 2.4), 5.0);
          Col := MixRGB(Col, RGB(255, 238, 206), Wisp * 0.44);

          { A broad, cool center light separates the volume from the corners. }
          Vignette := Clamp01(1.0 - Sqrt(Sqr(U - 0.48) * 1.4 + Sqr(V - 0.52) * 1.2));
          Col := MixRGB(Col, RGB(30, 74, 92), Vignette * 0.10);
          Col := MixRGB(Col, RGB(2, 4, 10), Clamp01(Sqrt(Sqr(U - 0.5) * 1.8 +
            Sqr(V - 0.5) * 1.5) - 0.62) * 1.35);

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoSmoke.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '24', 'Smoke Advection',
    'Two domain-warp fields feeding a turbulent density field',
    Format('LIVE SMOKE: warp / density / flow  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoSmoke.Report(const ALog: TStrings);
begin
  ALog.Add(Format('smoke: grid=%dx%d warp=%.2f density=%.2f build_ms=%.1f',
    [TEX_W, TEX_H, FLiveWarp, FLiveDensity, FBuildMs]));
end;

function NewSmokeScene: TDemoScene;
begin
  Result := TDemoSmoke.Create;
end;

end.
