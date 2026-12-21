unit _247_PhyllotaxisScene;

{
  Render_Demo 247 - Phyllotaxis: the scene.

  Ported from S:\Render_Demo\_247_Phyllotaxis\_247_PhyllotaxisFrm.pas
  (TDemoPhyllotaxis).

  Two thousand two hundred seeds on a golden-angle spiral: radius grows as
  Sqrt(T) so the seeds keep a constant area per ring, which is what makes the
  Fibonacci packing appear instead of a set of concentric rings.

  Composited in pixels (RenderDemo.Canvas) rather than drawn as 2200 ellipses:
  this engine prices a stroke at ~10 us per vertex (Porting_KB/06, defect D3),
  and a seed field is exactly the case where that price buys nothing - the seeds
  are additive specks on a dark backdrop.

  One consequence of an additive canvas: it can only add light.  The scene's
  dark amber centre is therefore a subtraction (negative alpha); the alpha
  clamp in AddGlow already handles it, and it is the only way to punch a hole in
  a buffer that has no blend modes.

  Live parameters: SEEDS, SCALE, SPIN.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects, RenderDemo.Canvas;

type
  TDemoPhyllotaxis = class(TDemoScene)
  private
    FBackR, FBackG, FBackB: array of Byte;
    FCanvas: TByteCanvas;
    FTexture: TColorGrid;
    FBuildMs, FLiftMs, FSeedMs: Double;
    FLiveCount, FLiveScale, FLiveSpin: Single;
    FSeedTotal: Integer;
    procedure BuildBackdrop;
    procedure DrawSeeds;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPhyllotaxisScene: TDemoScene;

implementation

const
  BG_W = 480;
  BG_H = 270;
  WRK_W = 960;
  WRK_H = 540;
  WRK_SCALE = WRK_W / DEMO_WIDTH;

  SEED_COUNT = 2200;
  { 137.508 degrees in radians: the golden angle.  Any rational approximation
    produces spokes instead of a head. }
  GOLDEN_ANGLE = 2.39996323;
  HEAD_RADIUS = 390.0;

constructor TDemoPhyllotaxis.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '31_phyllotaxis';
  Meta.Title := 'Phyllotaxis';
  Meta.Subtitle := 'Golden-angle seed packing with a radial color ramp';
  Meta.Description := 'Two thousand seeds on a Fibonacci spiral, with warm and cool depth layers.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SEEDS', 0.30, 1.30, 1.0, ' x');
  SetLiveParamSpec(1, 'SCALE', 0.70, 1.30, 1.0, ' x');
  SetLiveParamSpec(2, 'SPIN', -1.0, 1.0, 1.0, ' x');
end;

destructor TDemoPhyllotaxis.Destroy;
begin
  FTexture.Free;
  FCanvas.Free;
  inherited Destroy;
end;

procedure TDemoPhyllotaxis.BuildBackdrop;
var
  X, Y, I: Integer;
  U, V, R, T, Grain: Single;
  Col: TRGB;
begin
  if Length(FBackR) > 0 then
      Exit;

  SetLength(FBackR, BG_W * BG_H);
  SetLength(FBackG, BG_W * BG_H);
  SetLength(FBackB, BG_W * BG_H);

  for Y := 0 to BG_H - 1 do
    for X := 0 to BG_W - 1 do
      begin
        U := X / (BG_W - 1) - 0.5;
        V := Y / (BG_H - 1) - 0.5;
        R := Sqrt(U * U * 1.20 + V * V * 1.10);
        T := Clamp01(1.0 - R * 1.60);
        Col := Ramp(T, [RGB(2, 5, 12), RGB(4, 12, 24), RGB(8, 24, 38),
          RGB(18, 42, 52)]);
        Grain := Fbm2D(U * 5.0 + 3.0, V * 5.0 + 2.0, 3, 14001);
        Col := MixRGB(Col, RGB(14, 28, 36), Grain * 0.16);
        Col := MixRGB(Col, RGB(1, 3, 8), Clamp01(R * 1.7 - 0.5) * 0.55);
        I := Y * BG_W + X;
        FBackR[I] := Col.R;
        FBackG[I] := Col.G;
        FBackB[I] := Col.B;
      end;
end;

procedure TDemoPhyllotaxis.DrawSeeds;
var
  I, Count: Integer;
  A, R, X, Y, T, Size, Halo: Single;
  Col: TRGB;
begin
  Count := Round(SEED_COUNT * FLiveCount);
  if Count < 64 then
      Count := 64
  else if Count > SEED_COUNT then
      Count := SEED_COUNT;
  FSeedTotal := Count;

  for I := 0 to Count - 1 do
    begin
      T := I / (Count - 1);
      { Sqrt(T + 0.004): constant area per seed, and the 0.004 keeps the very
        first seed off the exact centre where it would vanish. }
      R := HEAD_RADIUS * FLiveScale * Sqrt(T + 0.004);
      A := I * GOLDEN_ANGLE + FLiveSpin;
      X := (DEMO_WIDTH * 0.5 + Cos(A) * R) * WRK_SCALE;
      Y := (DEMO_HEIGHT * 0.49 + Sin(A) * R * 0.92) * WRK_SCALE;
      Size := (2.20 + T * 2.7) * WRK_SCALE;

      Col := Ramp(T, [RGB(255, 238, 184), RGB(250, 188, 92),
        RGB(210, 108, 116), RGB(128, 76, 142), RGB(50, 96, 136),
        RGB(26, 132, 142)]);
      { The 0.76 floor keeps the inner seeds from burning out to white, which is
        what an unattenuated warm ramp does on an additive buffer. }
      Col := MixRGB(RGB(10, 14, 22), Col, 0.76 + T * 0.18);

      Halo := Hash01(I, 0, 14021);
      if (Halo > 0.88) and (T > 0.38) then
          FCanvas.AddGlow(X, Y, Size * 3.4, 0.075, Col.R, Col.G, Col.B);

      FCanvas.AddGlow(X, Y, Size, 0.76 + T * 0.18, Col.R, Col.G, Col.B);

      { A short radial filament makes the outer seeds read as a head, not dots. }
      if T > 0.70 then
        begin
          Size := (2.0 + T * 7.0) * WRK_SCALE;
          FCanvas.AddTrail(X - Cos(A) * Size * 0.8, Y - Sin(A) * Size * 0.8,
            X + Cos(A) * Size * 1.6, Y + Sin(A) * Size * 1.6,
            0.7, 0.15, Col.R, Col.G, Col.B);
        end;
    end;

  { The center is a small dark-amber disk, not a white hole.  Negative alpha
    subtracts light: the canvas has no blend mode, and the clamp at zero turns
    the subtraction into exactly the dark cup the scene wants. }
  FCanvas.AddGlow(DEMO_WIDTH * 0.5 * WRK_SCALE, DEMO_HEIGHT * 0.49 * WRK_SCALE,
    10 * WRK_SCALE, -0.75, 210, 190, 160);
  { 0.60 rather than the source's 0.85: the source composited amber over a black
    backdrop, this buffer adds light to it, and 0.85 of (255, 214, 130) clamps to
    white before the page is even drawn. }
  FCanvas.AddGlow(DEMO_WIDTH * 0.5 * WRK_SCALE, DEMO_HEIGHT * 0.49 * WRK_SCALE,
    3 * WRK_SCALE, 0.60, 255, 214, 130);
end;

procedure TDemoPhyllotaxis.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;

  FLiveCount := Ctx.LiveParam[0];
  FLiveScale := Ctx.LiveParam[1];
  FLiveSpin := Ctx.Time * 0.18 * Ctx.LiveParam[2];

  BuildBackdrop;
  if FCanvas = nil then
      FCanvas := TByteCanvas.Create;
  if (FCanvas.Width <> WRK_W) or (FCanvas.Height <> WRK_H) then
    begin
      FCanvas.SetSize(WRK_W, WRK_H, 3, 6, 14);
      FTexture := TColorGrid.Create;
      FTexture.SetSize(WRK_W, WRK_H, RColor(3, 6, 14, 255));
    end;

  FCanvas.LiftPlanes(FBackR, FBackG, FBackB, BG_W, BG_H);
  FLiftMs := PerfMs - Watch;

  DrawSeeds;
  FSeedMs := PerfMs - Watch - FLiftMs;

  FCanvas.BlitTo(FTexture);
  FBuildMs := PerfMs - Watch;

  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '31', 'Phyllotaxis',
    'Golden-angle seed packing with a radial color ramp',
    Format('LIVE PHYLLOTAXIS: seeds / scale / spin  /  %d SEEDS  /  BUILD %.1f ms  /  BUF %d x %d  /  OUTPUT: ' + CanvasLabelLower,
    [FSeedTotal, FBuildMs, WRK_W, WRK_H]));
end;

procedure TDemoPhyllotaxis.Report(const ALog: TStrings);
begin
  ALog.Add(Format('phyllotaxis: seeds=%d angle=%.8f buf=%dx%d backdrop=%dx%d build_ms=%.1f (lift %.1f / seeds %.1f)',
    [FSeedTotal, GOLDEN_ANGLE, WRK_W, WRK_H, BG_W, BG_H, FBuildMs, FLiftMs, FSeedMs]));
end;

function NewPhyllotaxisScene: TDemoScene;
begin
  Result := TDemoPhyllotaxis.Create;
end;

end.
