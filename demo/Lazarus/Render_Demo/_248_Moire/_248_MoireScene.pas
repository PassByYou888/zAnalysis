unit _248_MoireScene;

{
  Render_Demo 248 - Moire Interference: the scene.

  Ported from S:\Render_Demo\_248_Moire\_248_MoireFrm.pas (TDemoMoire).

  Three gratings: one at +0.28 rad, one at -0.61 rad, and a fine 127-cycle
  grating.  Each of the first two is emitted three times with a 3-cycle
  frequency offset per channel, which is what gives the beat its colour fringing
  instead of a plain grey interference.

  Resolution matters here in a way it does not for the other grids: a moire only
  exists where the underlying gratings are resolved, so the 127-cycle texture
  needs at least five texels per cycle.  560 x 315 is the smallest grid that
  gives it that.

  The bright ridges are gaussian bands around the half level, not a hard
  threshold: a hard |P - 0.5| < eps test covers a fraction of one texel at this
  resolution and stipples the ridge into dots.

  Live parameters: FREQ, ANGLE, FLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoMoire = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FLiveFreq, FLiveAngle, FLiveT: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMoireScene: TDemoScene;

implementation

const
  { 800 x 450 gives the 127-cycle fine grating 6.3 texels per cycle, which is the
    least it needs to survive the 2x upscale to the page; the source's 560 x 315
    left it at 4.4 and the ridge bands smeared into the beat cells. }
  TEX_W = 800;
  TEX_H = 450;
  LANES = 8;

{ ---------------------------------------------------------------- tables ---

  This scene is transcendental bound: six sines, two exponentials, one arctan
  and one square root per texel.  At 800 x 450 that measured 76 ms even after
  the colour ramps were hoisted out of the loop, so the sines and the gaussian
  ridge bands go through two small interpolated tables instead.  Both are built
  once, and both keep far more precision than an 8-bit output can show. }
const
  SIN_LUT_N = 4096;
  EXP_LUT_N = 512;
  EXP_LUT_SCALE = EXP_LUT_N / 4.0;   { table covers u = 0 .. 4 }

var
  GSinLut: array[0..SIN_LUT_N] of Single;
  GExpLut: array[0..EXP_LUT_N - 1] of Single;
  GFineC, GFineS: Single;

procedure InitTables;
var
  I: Integer;
begin
  for I := 0 to SIN_LUT_N do
      GSinLut[I] := Sin(I * 2.0 * Pi / SIN_LUT_N);
  { Entry I sits at u = I / scale, so the last entry is u = 4 and exp(-16) is
    already under the 8-bit floor. }
  for I := 0 to EXP_LUT_N - 1 do
      GExpLut[I] := Exp(-Sqr(I / EXP_LUT_SCALE));
  { The fine grating's tilt never changes, so its cosine and sine are constants. }
  GFineC := Cos(0.28);
  GFineS := Sin(0.28);
end;

function FastSin(X: Single): Single; inline;
var
  F: Single;
  I: Integer;
begin
  { Frac keeps the sign, so the negative half needs one wrap. }
  F := Frac(X / (2.0 * Pi)) * SIN_LUT_N;
  if F < 0 then
      F := F + SIN_LUT_N;
  I := Trunc(F);
  if I >= SIN_LUT_N then
      I := 0;
  Result := GSinLut[I] + (GSinLut[I + 1] - GSinLut[I]) * (F - I);
end;

{ Exp(-Sqr(D * K)) for a deviation D from the half level, clamped at 4 sigma. }
function RidgeBand(D, K: Single): Single; inline;
var
  I: Integer;
begin
  I := Trunc(Abs(D) * K * EXP_LUT_SCALE);
  if I >= EXP_LUT_N then
      I := EXP_LUT_N - 1;
  Result := GExpLut[I];
end;

constructor TDemoMoire.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '32_moire';
  Meta.Title := 'Moire Interference';
  Meta.Subtitle := 'Three rotated gratings with chromatic frequency offsets';
  Meta.Description := 'A full-screen op-art beat pattern built from pure sine gratings.';
  inherited Create(Meta);
  InitTables;
  SetLiveParamSpec(0, 'FREQ', 0.50, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'ANGLE', -1.0, 1.0, 0.0, ' rad');
  SetLiveParamSpec(2, 'FLOW', 0.0, 2.0, 1.0, ' x');
end;

destructor TDemoMoire.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoMoire.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveFreq := Ctx.LiveParam[0];
  FLiveAngle := Ctx.LiveParam[1];
  FLiveT := Ctx.Time * Ctx.LiveParam[2];

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(3, 5, 12, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoMoire.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, R, A, R1, G1, B1, R2, G2, B2, Rad, Vignette, T, Fine, Ridge: Single;
  Col, Deep, Bright: TRGB;
  Dst: PRColor;
  A1, A2: Single;
  C1, S1, C2, S2: Single;
  StopsDeep, StopsBright: array of TRGB;
  Fine2, Fine10: Single;
  VPh1, VPh2, VFine: Single;
begin
  { Both ramps are built once per block.  Written inline in the loop the open
    array literal allocates a dynamic array 360 000 times per frame, which alone
    costs more than everything else in this scene. }
  StopsDeep := [RGB(4, 7, 16), RGB(8, 14, 28), RGB(11, 22, 38)];
  StopsBright := [RGB(8, 18, 30), RGB(24, 96, 108), RGB(96, 220, 198),
    RGB(238, 246, 222), RGB(246, 146, 174), RGB(150, 76, 178)];
  { The two grating angles are constant for the whole frame, and so are their
    cosines; resolving them once removes four trigonometry calls per texel. }
  A1 := 0.28 + FLiveAngle;
  A2 := -0.61 + FLiveAngle;
  C1 := Cos(A1);
  S1 := Sin(A1);
  C2 := Cos(A2);
  S2 := Sin(A2);

  for Y := ARowLo to ARowHi do
    begin
      V := Y / (TEX_H - 1) - 0.5;
      { Per-row phase terms: the row offset of both grating projections, the
        V-driven wobble of the fine grating, and that wobble's own sine. }
      VPh1 := V * S1;
      VPh2 := V * S2;
      VFine := 2.0 * FastSin(V * 7.0);
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1) - 0.5;
          { 1.25 / 1.10: authoring space is 16:9, so an unweighted radius would
            draw a circle as an ellipse. }
          R := Sqrt(U * U * 1.25 + V * V * 1.10);
          A := ArcTan2(V, U);

          { First family: same angle, three slightly different frequencies.  The
            offsets are what make the beat chromatic. }
          R1 := 0.5 + 0.5 * FastSin((U * C1 + VPh1) * (31.0 * FLiveFreq) + 0.7 + FLiveT * 0.7);
          G1 := 0.5 + 0.5 * FastSin((U * C1 + VPh1) * (34.0 * FLiveFreq) + 1.9 + FLiveT * 0.9);
          B1 := 0.5 + 0.5 * FastSin((U * C1 + VPh1) * (37.0 * FLiveFreq) + 3.1 + FLiveT * 1.1);

          { Second family: the other angle, with a radial phase wobble so the
            beat does not stay a perfect cross. }
          R2 := 0.5 + 0.5 * FastSin((U * C2 + VPh2) * (29.0 * FLiveFreq) +
            2.1 * FastSin(R * 6.0) - FLiveT * 0.8);
          G2 := 0.5 + 0.5 * FastSin((U * C2 + VPh2) * (32.0 * FLiveFreq) +
            1.2 + 2.3 * FastSin(R * 5.2) - FLiveT * 0.9);
          B2 := 0.5 + 0.5 * FastSin((U * C2 + VPh2) * (35.0 * FLiveFreq) +
            0.2 + 2.5 * FastSin(R * 4.4) - FLiveT * 1.0);

          { Concentric outlines add a third, radially symmetric beat. }
          Rad := 0.5 + 0.5 * FastSin(R * 78.0 * FLiveFreq + A * 3.0 +
            0.8 * FastSin(A * 11.0) + FLiveT);
          T := Clamp01(0.50 * (R1 * R2) + 0.22 * (G1 * G2) + 0.20 * (B1 * B2) + 0.08 * Rad);

          Deep := Ramp(Clamp01(R * 1.4), StopsDeep);
          Bright := Ramp(T, StopsBright);
          Col := MixRGB(Deep, Bright, 0.46 + 0.54 * T);

          { Thin bright interference ridges: gaussian bands around the half
            level, not thresholds, so they stay continuous between texels. }
          Ridge := RidgeBand((R1 * R2) - 0.5, 22.0);
          Col := MixRGB(Col, RGB(255, 252, 224), Ridge * 0.28);
          Ridge := RidgeBand((G1 * G2) - 0.5, 32.0);
          Col := MixRGB(Col, RGB(110, 255, 226), Ridge * 0.24);

          { A fine 127-cycle grating keeps the op-art line texture visible at 1:1. }
          Fine := 0.5 + 0.5 * FastSin((U * GFineC + V * GFineS) *
            127.0 * FLiveFreq + VFine + FLiveT * 2.0);
          Col := MixRGB(Col, RGB(4, 10, 14), (1.0 - Fine) * 0.20);
          { Power(Fine, 10) as three multiplies: Math.Power goes through the
            generic exp/log path even for an integral exponent. }
          Fine2 := Fine * Fine;
          Fine10 := Fine2 * Fine2;
          Fine10 := Fine10 * Fine10 * Fine2;
          Col := MixRGB(Col, RGB(255, 252, 224), Fine10 * 0.10);

          Vignette := Clamp01(R * 1.45 - 0.40);
          Col := MixRGB(Col, RGB(2, 4, 10), Vignette * 0.62);

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoMoire.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '32', 'Moire Interference',
    'Three rotated gratings with chromatic frequency offsets',
    Format('LIVE MOIRE: frequency / angle / flow  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoMoire.Report(const ALog: TStrings);
begin
  ALog.Add(Format('moire: grid=%dx%d freq=%.2f angle=%.3f build_ms=%.1f',
    [TEX_W, TEX_H, FLiveFreq, FLiveAngle, FBuildMs]));
end;

function NewMoireScene: TDemoScene;
begin
  Result := TDemoMoire.Create;
end;

end.
