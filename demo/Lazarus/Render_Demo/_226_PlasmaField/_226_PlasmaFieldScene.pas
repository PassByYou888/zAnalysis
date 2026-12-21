unit _226_PlasmaFieldScene;

{
  Render_Demo 226 - Plasma Field: the scene.

  Ported from S:\Render_Demo\_226_PlasmaField\_226_PlasmaFieldFrm.pas
  (TDemoPlasma).

  The demo sums four interfering sine layers per texel and resolves the result
  through a 2048-entry palette.  Two structural differences from the Delphi
  original, both forced by the port:

    1. The original rebuilt the field on a thread pool (TCompute +
       ParallelFor with an anonymous method).  Neither route exists here:
         - FPC 3.2 has no anonymous methods;
         - Z.Core's exported ParallelFor declares its callback "is nested", so
           a plain procedure is rejected ("wrong number of parameters") and a
           nested procedure cannot be stored in a callback variable ("can't
           assign local procedure") - defect D1;
         - TCompute.RunC + WaitTask() returns before the posted blocks have
           run (activted=0, results still zero) - defect D2.
       Both probes are kept in Q:\Porting_KB\probes.  The port therefore splits
       the row range over plain TThread blocks, which join deterministically,
       and keeps the original 1280 x 720 field: at eight lanes the measured
       build stays inside the frame budget.

    2. The Delphi code measured itself with TStopwatch; FPC 3.2 does not ship
       that class, so GetTickCount64 provides the same wall clock.

    2. The Delphi code measured itself with TStopwatch; FPC 3.2 does not ship
       that class, so GetTickCount64 provides the same wall clock.

  The sine lookup table and the palette table are kept exactly as they were:
  both are pure functions of the argument and cost one index per texel.

  Nothing here draws a window, so the unit compiles without LCL.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Effects;

type
  { 1280 x 720 as in the Delphi source: the row range is split over eight
    blocks, so the full field still fits the frame budget. }
  TPlasmaConst = class
  const
    TEX_W = 1280;
    TEX_H = 720;
    { Horizontal step that maps texel columns onto -1 .. +1 exactly. }
    TEX_DU = 2.0 / (TEX_W - 1);
    RAMP_N = 2048;
    SIN_N = 4096;
    SIN_STEP = 2.0 * Pi / SIN_N;
    SIN_SCALE = SIN_N / (2.0 * Pi);
  end;

  TDemoPlasma = class(TDemoScene)
  private
    FTexture: TColorGrid;
    { Wall time of the last field build, printed in the footer.  Raising the
      texel count only pays if this number stays inside the frame budget, so
      the cost is measured instead of guessed. }
    FBuildMs: Double;
    { Palette table, filled once per frame and read by every row. }
    FRamp: array [0 .. TPlasmaConst.RAMP_N - 1] of TRColor;
    { Per-frame scalars handed to the row blocks.  Fields instead of parameters
      because the thread body must not depend on a caller stack frame. }
    FAfreq, FAflow, FApaletteK, FTimePhase: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    { Fills rows ARowLo .. ARowHi inclusive.  Public to the unit only. }
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewPlasmaFieldScene: TDemoScene;

implementation

const
  TEX_W = TPlasmaConst.TEX_W;
  TEX_H = TPlasmaConst.TEX_H;
  TEX_DU = TPlasmaConst.TEX_DU;
  RAMP_N = TPlasmaConst.RAMP_N;
  SIN_N = TPlasmaConst.SIN_N;
  SIN_STEP = TPlasmaConst.SIN_STEP;
  SIN_SCALE = TPlasmaConst.SIN_SCALE;

var
  { Shared sine table: filled on first use, read only afterwards.  One extra
    slot holds the wrap value so the lerp never needs a modulo. }
  GSinTable: array [0 .. SIN_N] of Single;
  GSinReady: Boolean = False;

procedure InitSinTable;
var
  I: Integer;
begin
  if GSinReady then
      Exit;
  for I := 0 to SIN_N do
      GSinTable[I] := Sin(I * SIN_STEP);
  GSinReady := True;
end;

function ESin(A: Single): Single;
var
  P, F: Single;
  I: Integer;
begin
  P := A * SIN_SCALE;
  I := Trunc(P);
  F := P - I;
  { Negative arguments wrap through two's complement: -1 and 4095 both land on
    4095, which is the last full period. }
  I := I and (SIN_N - 1);
  Result := GSinTable[I] + (GSinTable[I + 1] - GSinTable[I]) * F;
end;

function ECos(A: Single): Single;
begin
  Result := ESin(A + 1.5707963267948966);
end;

constructor TDemoPlasma.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '10_plasma';
  Meta.Title := 'Plasma Field';
  Meta.Subtitle := 'Four interacting sine layers resolved per pixel';
  Meta.Description := 'A procedural plasma field resolved into a 1280 x 720 texture.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'FREQ', 0.50, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'FLOW', 0.0, 3.0, 0.0, '');
  SetLiveParamSpec(2, 'PALETTE', 0.0, 1.0, 0.50, '');
end;

destructor TDemoPlasma.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoPlasma.BuildTexture(const Ctx: TDemoContext);
const
  { Eight lanes: enough to hide a 1280 x 720 rebuild behind the frame budget on
    this machine, few enough that an idle laptop is not oversubscribed. }
  LANES = 8;
var
  Idx: Integer;
  T: Single;
  AC: TRGB;
  Watch: QWord;
begin
  Watch := GetTickCount64;
  FAfreq := Ctx.LiveParam[0];
  FAflow := Ctx.LiveParam[1];
  { The slider shifts the palette by +-0.125, so the shift is folded into one
    constant instead of being recomputed for every texel. }
  FApaletteK := (Ctx.LiveParam[2] - 0.5) * 0.25;
  FTimePhase := Ctx.Time * 0.75;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(4, 6, 12, 255));

  InitSinTable;

  { Palette table.  Building the open-array ramp inside the texel loop was the
    dominant cost of the first high resolution attempt; the ramp is a pure
    function of T, so it is resolved once per frame and the texel work becomes
    one index.  It is filled before the threads start, never during. }
  for Idx := 0 to RAMP_N - 1 do
    begin
      T := Idx / (RAMP_N - 1);
      if T < 0.34 then
          AC := Ramp(T / 0.34, [RGB(4, 8, 20), RGB(8, 44, 92), RGB(18, 130, 160)])
      else if T < 0.68 then
          AC := Ramp((T - 0.34) / 0.34,
            [RGB(18, 130, 160), RGB(50, 220, 205), RGB(240, 240, 180)])
      else
          AC := Ramp((T - 0.68) / 0.32,
            [RGB(240, 240, 180), RGB(255, 150, 90), RGB(210, 60, 120)]);
      FRamp[Idx] := RGBColor(AC, 255);
    end;

  { Contiguous row blocks from the shared helper: each block writes only its
    own rows, and RunRowBlocks joins every block before the texture is handed
    to the draw engine. }
  RunRowBlocks(FillRows, TEX_H, LANES);

  FBuildMs := (GetTickCount64 - Watch);
end;

procedure TDemoPlasma.FillRows(ARowLo, ARowHi: Integer);
var
  IX, PY, RIdx: Integer;
  U, V, F, TT, R, SV1, SV2: Single;
  Dst: PRColor;
begin
  for PY := ARowLo to ARowHi do
    begin
      V := (PY / (TEX_H - 1)) * 2.0 - 1.0;
      { Row invariant terms of layer 1 and layer 2. }
      SV1 := ESin(V * 5.3 * FAfreq + FTimePhase) * 2.1 + FAflow;
      SV2 := V * 8.6 * FAfreq + FAflow * 0.7;
      Dst := FTexture.RowPtr(PY);
      for IX := 0 to TEX_W - 1 do
        begin
          U := -1.0 + IX * TEX_DU;

          { One radius feeds both the vignette and the radial layer. }
          R := Sqrt(U * U + V * V);
          F := ESin(U * 7.0 * FAfreq + SV1) +
               ESin(SV2 + ECos(U * 4.2 * FAfreq - FTimePhase) * 1.7) +
               ESin((U + V) * 6.4 * FAfreq + 0.8 + FTimePhase * 0.8) +
               ECos(R * 13.0 * FAfreq - 0.4 - FTimePhase);
          { Four unit sines sum into -4 .. +4; normalise before the vignette. }
          TT := (F + 4.0) * 0.125;
          if TT < 0.0 then
              TT := 0.0
          else if TT > 1.0 then
              TT := 1.0;

          { Corner vignette: 1.15 at the centre, 1.15 - 0.28 * sqrt(2) at the
            corner, so the field never blows out to a flat saturated corner. }
          TT := TT * (1.15 - R * 0.28);
          if TT < 0.0 then
              TT := 0.0
          else if TT > 1.0 then
              TT := 1.0;

          TT := TT + FApaletteK;
          if TT < 0.0 then
              TT := 0.0
          else if TT > 1.0 then
              TT := 1.0;

          RIdx := Round(TT * (RAMP_N - 1));
          if RIdx < 0 then
              RIdx := 0
          else if RIdx > RAMP_N - 1 then
              RIdx := RAMP_N - 1;

          Dst^ := FRamp[RIdx];
          Inc(Dst);
        end;
    end;
end;

procedure TDemoPlasma.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '10', 'Plasma Field',
    'Four interacting sine layers resolved per pixel',
    Format('SOURCE: %d x %d texels, built in %.1f ms  /  PLASMA: 4 sine layers  /  PALETTE: cyan-gold-magenta',
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoPlasma.Report(const ALog: TStrings);
begin
  ALog.Add(Format('plasma: texels=%dx%d build_ms=%.1f', [TEX_W, TEX_H, FBuildMs]));
end;

function NewPlasmaFieldScene: TDemoScene;
begin
  Result := TDemoPlasma.Create;
end;

end.
