unit _236_RibbonFlowScene;

{
  Render_Demo 236 - Ribbon flow: the scene.

  Ported from S:\Render_Demo\_236_RibbonFlow\_236_RibbonFlowFrm.pas
  (TDemoRibbonFlow).

  What the picture is: a static fBm background, then three layers of ribbons.
  Each ribbon is the sum of two sines; the original stroked it twice with the
  engine - a 9 px halo at 10% alpha and a 1.8 px core at 92% - which is what
  gives the luminous filament look.

  Why the strokes are splatted here instead of drawn:
    the same 2 x 13,530 strokes cost 372 ms per frame through this engine
    (measured, Temp\probe_line\probe_line_out.txt: ~8 us per stroke segment, and
    a polyline of the same vertices costs the same, so the price is per vertex,
    not per command).  At 60 frames that is 22 seconds.  Instead each ribbon is
    walked once and splatted as a vertical gaussian pair - halo plus core - into
    a single-channel accumulation buffer, which is the same soft stroke but
    costs one pass over its own footprint.

  Frame budget, measured on this machine (1600 x 900 page, GDI Generic GL):
    splat   43 ms   -> now split over column bands, one thread per band
    compose 10 ms   -> interleaved accumulator, one pass, byte output
    six broad ellipse washes 13 ms -> baked into a per-texel overlay table
    full-page texture quad  ~72 ms -> the GL driver, not this scene
  The last item is the floor: a software OpenGL 1.1 implementation fills about
  20 M pixel/s, so a full-page picture costs ~70 ms however it is produced.

  Resolution note: the staging grid is 800 x 450 (half the page) because the
  halo is a gaussian and needs enough samples to stay smooth; the splat sigmas
  below are page-space widths halved to match.

  Live parameters: FLOW (phase speed), AMP (amplitude), GLOW (alpha).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  { One ribbon of one layer: the two sine terms plus the colour it adds. }
  TRibbonSpec = record
    C: TRGB;
    Center, Phase, Freq, Freq2, Amp, Amp2, Alpha: Single;
  end;

  TDemoRibbonFlow = class(TDemoScene)
  private
    FBg: TColorGrid;
    FWork: TColorGrid;
    { Interleaved additive accumulator: three singles per texel, so one splat
      sample touches one cache line instead of three. }
    FAcc: array of Single;
    { Baked overlay of the six static ellipse washes: out = in * K + S, which is
      exactly what "draw six 5% ellipses on top" computes, at zero frame cost. }
    FGloK: array of Single;
    FGloS: array of Single;
    FRibbons: array of TRibbonSpec;
    FRibbonCount: Integer;
    FBuildMs: Double;
    FFrameMs: Double;
    { Per-section timings of the last frame.  The frame budget lives in three
      very different places (the splat, the compose and the texture blit), and
      guessing which one dominates is how a "slow demo" stays slow. }
    FSplatMs, FComposeMs, FDrawMs: Double;
    FLivePhase, FLiveAmp, FLiveGlow: Single;
    procedure BuildBackground;
    procedure BuildGlowTable;
    procedure BuildRibbonList;
    { Walks every ribbon over the columns ALo..AHi.  Column bands are disjoint,
      and a splat sample only ever writes its own column, so bands can run on
      separate threads without a lock. }
    procedure SplatBand(ALo, AHi: Integer);
    procedure SplatRibbonColumns(const R: TRibbonSpec; ALo, AHi: Integer);
    procedure Compose;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewRibbonFlowScene: TDemoScene;

implementation

const
  { Half-page staging grid: two screen pixels per texel. }
  TEX_W = 800;
  TEX_H = 450;
  SPLAT_R = 4;
  { Page-space widths of the two strokes, halved into texel space. }
  HALO_SIGMA = 1.35;
  CORE_SIGMA = 0.45;
  { Peak weights chosen so the integrated brightness matches the original
    strokes: 9 px x 0.10 alpha and 1.8 px x 0.92 alpha. }
  HALO_PEAK = 0.110;
  CORE_PEAK = 0.95;
  { Column bands: four cores are the target, one band each. }
  SPLAT_LANES = 4;

constructor TDemoRibbonFlow.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '20_ribbon_flow';
  Meta.Title := 'Ribbon Flow';
  Meta.Subtitle := 'Three sine fields, wide glow strokes and narrow filament cores';
  Meta.Description := 'A full-screen field of layered luminous ribbons.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'FLOW', 0.0, 3.0, 1.0, ' x');
  SetLiveParamSpec(1, 'AMP', 0.50, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.30, 1.50, 1.0, ' x');
end;

destructor TDemoRibbonFlow.Destroy;
begin
  FBg.Free;
  FWork.Free;
  inherited Destroy;
end;

procedure TDemoRibbonFlow.BuildBackground;
var
  Watch: Double;
  X, Y: Integer;
  U, V, D, N, Glow: Single;
  Col: TRGB;
begin
  if FBg <> nil then
      Exit;

  Watch := PerfMs;
  FBg := TColorGrid.Create;
  FBg.SetSize(TEX_W, TEX_H, RColor(2, 4, 12, 255));

  for Y := 0 to TEX_H - 1 do
    for X := 0 to TEX_W - 1 do
      begin
        U := X / (TEX_W - 1);
        V := Y / (TEX_H - 1);
        { Elliptical distance from the page centre: 1.7 fattens it on X so the
          glow matches the 16:9 page instead of being a circle. }
        D := Sqrt(Sqr(U - 0.5) * 1.7 + Sqr(V - 0.52));
        Glow := Clamp01(1.0 - D * 1.45);
        N := Fbm2D(U * 2.8, V * 2.8, 4, 3301) * 0.10;
        Col := Ramp(V + N, [RGB(1, 3, 10), RGB(4, 10, 24), RGB(8, 20, 38), RGB(4, 8, 20)]);
        Col := MixRGB(Col, RGB(15, 30, 48), Glow * 0.22);
        FBg.Pixel[X, Y] := RGBColor(Col, 255);
      end;

  FWork := TColorGrid.Create;
  FWork.SetSize(TEX_W, TEX_H, RColor(2, 4, 12, 255));

  SetLength(FAcc, TEX_W * TEX_H * 3);
  SetLength(FGloK, TEX_W * TEX_H);
  SetLength(FGloS, TEX_W * TEX_H * 3);
  BuildGlowTable;

  FBuildMs := PerfMs - Watch;
end;

{ Bakes the six broad ellipse washes the source drew on top of the picture.

  Each is a solid ellipse at 5% alpha, drawn in page space around (800, 430)
  with radii (I+1) * 190 x (I+1) * 75, colour C(0.02 + 0.004 I, 0.04 + 0.008 I,
  0.07 + 0.012 I) - all six are static, yet as engine commands they cost about
  13 ms of fill per frame.  Their combined effect on a pixel is

      out = in * K + S

  where K is the product of the surviving (1 - alpha) terms and S the
  accumulated colour, so the table turns six rasterisations into one multiply
  and one add inside Compose.  Pixel centres, texel space (half of page space),
  to match what the engine would have covered. }
procedure TDemoRibbonFlow.BuildGlowTable;
var
  X, Y, I, Ofs: Integer;
  PX, PY, A, K, R, G, B, E: Single;

  procedure ApplyRun(const AK, AR, AG, AB: Single); 
  begin
    FGloK[Ofs] := FGloK[Ofs] * AK;
    FGloS[Ofs * 3] := FGloS[Ofs * 3] * AK + AR;
    FGloS[Ofs * 3 + 1] := FGloS[Ofs * 3 + 1] * AK + AG;
    FGloS[Ofs * 3 + 2] := FGloS[Ofs * 3 + 2] * AK + AB;
  end;

begin
  { K starts at 1 (untouched pixel) and S at 0. }
  for I := 0 to TEX_W * TEX_H - 1 do
    begin
      FGloK[I] := 1;
      FGloS[I * 3] := 0;
      FGloS[I * 3 + 1] := 0;
      FGloS[I * 3 + 2] := 0;
    end;

  for Y := 0 to TEX_H - 1 do
    for X := 0 to TEX_W - 1 do
      begin
        Ofs := Y * TEX_W + X;
        { Page centre (800, 430) and radius halves in texel units. }
        PX := X + 0.5 - 400.0;
        PY := Y + 0.5 - 215.0;
        for I := 0 to 5 do
          begin
            { Same ellipse as RectV2(800 - (I+1)*190 .. 800 + (I+1)*190), so the
              normalised radius is (I+1) * 95 texels on X, (I+1) * 37.5 on Y. }
            E := Sqr(PX / ((I + 1) * 95.0)) + Sqr(PY / ((I + 1) * 37.5));
            if E > 1.0 then
                Continue;
            A := 0.05;
            K := 1 - A;
            R := (0.02 + I * 0.004) * A;
            G := (0.04 + I * 0.008) * A;
            B := (0.07 + I * 0.012) * A;
            ApplyRun(K, R, G, B);
          end;
      end;
end;

{ Rebuilds the flat ribbon list for the current live parameters: 26 + 34 + 22
  ribbons over three layers.  Kept out of the splat so the column bands only
  read it. }
procedure TDemoRibbonFlow.BuildRibbonList;
var
  Layer, I, Idx: Integer;
  Count: Integer;
  Amp, Amp2, Freq, Freq2, T, Alpha, Phase, Center: Single;
  Col: TRGB;
begin
  FRibbonCount := 0;
  BuildBackground;
  if Length(FRibbons) < 82 then
      SetLength(FRibbons, 82);

  Idx := 0;
  for Layer := 0 to 2 do
    begin
      if Layer = 0 then
        begin
          Count := 26;
          Amp := 95;
          Amp2 := 35;
          Freq := 1.15;
          Freq2 := 2.70;
          T := 0.18;
          Alpha := 0.32;
        end
      else if Layer = 1 then
        begin
          Count := 34;
          Amp := 62;
          Amp2 := 54;
          Freq := 1.75;
          Freq2 := 3.35;
          T := 0.55;
          Alpha := 0.52;
        end
      else
        begin
          Count := 22;
          Amp := 38;
          Amp2 := 22;
          Freq := 2.35;
          Freq2 := 4.10;
          T := 0.88;
          Alpha := 0.78;
        end;

      { AMP and GLOW act on every layer at once so one slider changes the whole
        field instead of one band of it.  Amplitudes stay in page pixels and are
        halved with the grid. }
      Amp := Amp * FLiveAmp * 0.5;
      Amp2 := Amp2 * FLiveAmp * 0.5;
      Alpha := Alpha * FLiveGlow;
      Col := Ramp(T, [RGB(50, 190, 225), RGB(80, 120, 245), RGB(215, 70, 170),
        RGB(255, 190, 100), RGB(120, 245, 225)]);

      for I := 0 to Count - 1 do
        begin
          Phase := 2 * Pi * (I / Count) + Layer * 1.7 + FLivePhase;
          Center := (380 + (I - Count / 2) * 8.5 + Layer * 34) * 0.5;
          FRibbons[Idx].C := Col;
          FRibbons[Idx].Center := Center;
          FRibbons[Idx].Phase := Phase;
          FRibbons[Idx].Freq := Freq;
          FRibbons[Idx].Freq2 := Freq2;
          FRibbons[Idx].Amp := Amp;
          FRibbons[Idx].Amp2 := Amp2;
          FRibbons[Idx].Alpha := Alpha;
          Inc(Idx);
        end;
    end;
  FRibbonCount := Idx;
end;

procedure TDemoRibbonFlow.SplatRibbonColumns(const R: TRibbonSpec;
  ALo, AHi: Integer);
var
  WT: array [-SPLAT_R .. SPLAT_R] of Single;
  CR, CG, CB: Single;
  X, DY, K, Steps: Integer;
  YF, YN, Seg, Scale, HaloA, CoreA: Single;

  { One sample of the stroke at (AX, AY).  Each sample is split between the two
    texel rows its centre falls between, which is what keeps a sub-pixel core
    from landing on whole rows only and reading as a dotted line. }
  procedure SplatAt(AX: Integer; AY, AScale: Single);
  var
    IY, Ofs, R0, R1: Integer;
    FR, W, W1, W2: Single;
  begin
    R0 := Floor(AY);
    FR := AY - R0;
    for IY := -SPLAT_R to SPLAT_R do
      begin
        W := WT[IY] * AScale;
        { A zero weight is the common case at the tail of the table. }
        if W <= 0.0005 then
            Continue;
        R1 := R0 + IY;
        if (R1 >= 0) and (R1 < TEX_H) then
          begin
            W1 := W * (1 - FR);
            Ofs := (R1 * TEX_W + AX) * 3;
            FAcc[Ofs] := FAcc[Ofs] + CR * W1;
            FAcc[Ofs + 1] := FAcc[Ofs + 1] + CG * W1;
            FAcc[Ofs + 2] := FAcc[Ofs + 2] + CB * W1;
          end;
        Inc(R1);
        if (R1 >= 0) and (R1 < TEX_H) then
          begin
            W2 := W * FR;
            Ofs := (R1 * TEX_W + AX) * 3;
            FAcc[Ofs] := FAcc[Ofs] + CR * W2;
            FAcc[Ofs + 1] := FAcc[Ofs + 1] + CG * W2;
            FAcc[Ofs + 2] := FAcc[Ofs + 2] + CB * W2;
          end;
      end;
  end;

begin
  { One weight table per ribbon: the two gaussians only depend on the offset
    from the centre line, so the per-pixel work is a table lookup. }
  HaloA := R.Alpha * HALO_PEAK;
  CoreA := R.Alpha * CORE_PEAK;
  for DY := -SPLAT_R to SPLAT_R do
      WT[DY] := HaloA * Exp(-0.5 * Sqr(DY / HALO_SIGMA)) +
                CoreA * Exp(-0.5 * Sqr(DY / CORE_SIGMA));

  { Light is additive: colours accumulate, the clamp happens in Compose. }
  CR := R.C.R * (1 / 255.0);
  CG := R.C.G * (1 / 255.0);
  CB := R.C.B * (1 / 255.0);

  for X := ALo to AHi do
    begin
      YF := R.Center + R.Amp * Sin(X * R.Freq / 50 + R.Phase) +
        R.Amp2 * Sin(X * R.Freq2 / 50 - R.Phase * 0.7);
      { Look one texel ahead so a steep segment is sampled along its length
        instead of once per column; otherwise a near-vertical part of the ribbon
        turns into a staircase of gaps. }
      YN := R.Center + R.Amp * Sin((X + 1) * R.Freq / 50 + R.Phase) +
        R.Amp2 * Sin((X + 1) * R.Freq2 / 50 - R.Phase * 0.7);
      Seg := Sqrt(1.0 + Sqr(YN - YF));
      Steps := Ceil(Seg);
      if Steps < 1 then
          Steps := 1;
      { Keeping the per-sample weight proportional to the sample spacing makes
        brightness independent of the local slope. }
      Scale := Seg / Steps;
      for K := 0 to Steps - 1 do
          SplatAt(X, YF + (YN - YF) * (K / Steps), Scale);
    end;
end;

procedure TDemoRibbonFlow.SplatBand(ALo, AHi: Integer);
var
  I: Integer;
begin
  for I := 0 to FRibbonCount - 1 do
      SplatRibbonColumns(FRibbons[I], ALo, AHi);
end;

procedure TDemoRibbonFlow.Compose;
var
  X, Y, Ofs, Ofs3: Integer;
  RR, GG, BB, AA, K: Single;
  BgP, Dst: PRColor;
begin
  for Y := 0 to TEX_H - 1 do
    begin
      Dst := FWork.RowPtr(Y);
      BgP := FBg.RowPtr(Y);
      Ofs := Y * TEX_W;
      for X := 0 to TEX_W - 1 do
        begin
          { Background first, then the accumulated light on top.  The two are
            added in linear 0..1 space and clamped once, which is what makes
            overlapping ribbons brighten instead of flattening out.  The baked
            ellipse overlay is applied after that clamp because the engine drew
            those washes over the finished picture. }
          RColor2F(BgP^, RR, GG, BB, AA);
          RR := Min(1.0, RR + FAcc[Ofs * 3]);
          GG := Min(1.0, GG + FAcc[Ofs * 3 + 1]);
          BB := Min(1.0, BB + FAcc[Ofs * 3 + 2]);
          K := FGloK[Ofs];
          Ofs3 := Ofs * 3;
          Dst^ := RColor(
            Round(Min(1.0, RR * K + FGloS[Ofs3]) * 255),
            Round(Min(1.0, GG * K + FGloS[Ofs3 + 1]) * 255),
            Round(Min(1.0, BB * K + FGloS[Ofs3 + 2]) * 255), 255);
          Inc(Dst);
          Inc(BgP);
          Inc(Ofs);
        end;
    end;
end;

procedure TDemoRibbonFlow.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLivePhase := Ctx.Time * 0.65 * Ctx.LiveParam[0];
  FLiveAmp := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];

  BuildRibbonList;
  FillChar(FAcc[0], Length(FAcc) * SizeOf(Single), 0);

  { Column bands are disjoint and every splat sample stays inside its own
    column, so the bands need no lock and no merge step.  Four lanes take the
    splat from 27 ms to about 9 ms on this machine - it is pure float work over
    a 800 x 450 accumulator, which is what a second core is for. }
  RunRowBlocks(SplatBand, TEX_W, SPLAT_LANES);

  { Splat bucket: background build (first frame only) and every ribbon walk. }
  FSplatMs := PerfMs - Watch;
  Compose;
  FComposeMs := PerfMs - Watch - FSplatMs;
  DrawColorGrid(D, FWork);
  FDrawMs := PerfMs - Watch - FSplatMs - FComposeMs;

  FFrameMs := PerfMs - Watch;

  EffectChrome(D, Ctx, '20', 'Ribbon Flow',
    'Three sine fields, wide glow strokes and narrow filament cores',
    Format('LIVE RIBBONS: flow / amp / glow  /  GRID: %d x %d  /  FRAME %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FFrameMs]));
end;

procedure TDemoRibbonFlow.Report(const ALog: TStrings);
begin
  ALog.Add(Format('ribbon_flow: grid=%dx%d background_ms=%.1f frame_ms=%.1f ' +
    '(splat=%.1f compose=%.1f draw=%.1f)',
    [TEX_W, TEX_H, FBuildMs, FFrameMs, FSplatMs, FComposeMs, FDrawMs]));
end;

function NewRibbonFlowScene: TDemoScene;
begin
  Result := TDemoRibbonFlow.Create;
end;

end.
