unit _241_CausticsScene;

{
  Render_Demo 241 - Caustic Web: the scene.

  Ported from S:\Render_Demo\_241_Caustics\_241_CausticsFrm.pas (TDemoCaustics).

  Five interfering wave fields; the two pairs whose sum is near zero become the
  bright filaments (Exp(-|sum| * k)), which is the cheap stand-in for the zero
  set of an interference pattern.  The background is a precomputed 241 x 136
  base field, bilinearly sampled: it only carries three noise cells across the
  frame, so resolving it per texel of the 960 x 540 grid bought nothing and cost
  the whole frame budget.

  The two colour ramps are tabulated once into 2048 entries: a texel then costs
  two table reads instead of building two open arrays.

  Live parameters: SCALE, FLOW, GLOW.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit, RenderDemo.Effects;

type
  TDemoCaustics = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBaseField: array of Single;
    FRampBase: array of TRGB;
    FRampWeb: array of TRGB;
    FBuildMs: Double;
    FLiveScale, FLiveFlow, FLiveGlow, FLiveT: Single;
    { Per-column terms of the two wave sums.  Both depend on U only, so they are
      resolved once per frame: two of the six trigonometric calls per texel go
      away without changing a single value. }
    FColCos1: array of Single;
    FColCos6: array of Single;
    procedure BuildColumnTables;
    procedure BuildTables;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewCausticsScene: TDemoScene;

implementation

const
  TEX_W = 960;
  TEX_H = 540;
  TEX_DU = 1.0 / (TEX_W - 1);
  TEX_DV = 1.0 / (TEX_H - 1);

  BASE_W = 241;
  BASE_H = 136;
  BASE_DU = 1.0 / (BASE_W - 1);
  BASE_DV = 1.0 / (BASE_H - 1);

  RAMP_N = 2048;
  LANES = 8;

  { One texel of the web is a fraction of a contour interval wide, and the six
    trigonometric terms would cost more than the table reads they feed.  These
    are the same weights the source used; they are named so the texel loop reads
    like the effect and not like arithmetic. }
  W1_U = 10.0;
  W1_V = 4.5;
  W2_V = 11.5;
  W2_U = 5.0;
  W3_UV = 8.0;

{ Table index for a 0..1 scalar.  Ramp() would do the same job but rebuilds the
  stop array per call; the tables below are already interpolated. }
function RampIndex01(T: Single): Integer;
begin
  Result := Round(Clamp01(T) * (RAMP_N - 1));
end;

constructor TDemoCaustics.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '25_caustics';
  Meta.Title := 'Caustic Web';
  Meta.Subtitle := 'Three interfering wave fields and their zero-set filaments';
  Meta.Description := 'A deep-water light network built without a texture lookup.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SCALE', 0.50, 2.00, 1.0, ' x');
  SetLiveParamSpec(1, 'FLOW', 0.0, 2.0, 1.0, ' x');
  SetLiveParamSpec(2, 'GLOW', 0.30, 1.50, 1.0, ' x');
end;

destructor TDemoCaustics.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoCaustics.BuildTables;
var
  I, GX, GY: Integer;
  U, V: Single;
begin
  { The base field and both ramps never depend on the clock, so they are built
    once: a texel then costs lookups instead of fBm and two open arrays. }
  SetLength(FBaseField, BASE_W * BASE_H);
  for GY := 0 to BASE_H - 1 do
    begin
      V := GY * BASE_DV;
      for GX := 0 to BASE_W - 1 do
        begin
          U := GX * BASE_DU;
          FBaseField[GY * BASE_W + GX] := Clamp01(0.32 + 0.28 * Sin(U * 4.0 + V * 2.5) +
            0.10 * Fbm2D(U * 3.0, V * 3.0, 3, 8101));
        end;
    end;

  SetLength(FRampBase, RAMP_N);
  SetLength(FRampWeb, RAMP_N);
  for I := 0 to RAMP_N - 1 do
    begin
      U := I / (RAMP_N - 1);
      FRampBase[I] := Ramp(U, [RGB(2, 20, 34), RGB(6, 40, 58),
        RGB(10, 64, 76), RGB(18, 82, 78)]);
      FRampWeb[I] := Ramp(U, [RGB(10, 92, 112), RGB(92, 230, 225), RGB(235, 255, 230)]);
    end;
end;

procedure TDemoCaustics.BuildColumnTables;
var
  IX: Integer;
  U: Single;
begin
  if Length(FColCos1) <> TEX_W then
    begin
      SetLength(FColCos1, TEX_W);
      SetLength(FColCos6, TEX_W);
    end;
  for IX := 0 to TEX_W - 1 do
    begin
      U := IX * TEX_DU;
      FColCos1[IX] := 1.35 * Cos(4.2 * U - 1.1);
      FColCos6[IX] := 1.4 * Cos(6.0 * U);
    end;
end;

procedure TDemoCaustics.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FLiveScale := Ctx.LiveParam[0];
  FLiveFlow := Ctx.LiveParam[1];
  FLiveGlow := Ctx.LiveParam[2];
  FLiveT := Ctx.Time;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 12, 22, 255));

  if Length(FBaseField) = 0 then
      BuildTables;
  BuildColumnTables;

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoCaustics.FillRows(ARowLo, ARowHi: Integer);
var
  IX, PY: Integer;
  GX, GY: Integer;
  U, V, GU, GV, FX, FY: Single;
  S1, S2, S3, Web, Web2, Glow, BaseT, Vignette, Top, Bot: Single;
  RowPhase, WebPhase, PoolPhase: Single;
  Col, WebCol: TRGB;
  Dst: PRColor;
begin
  for PY := ARowLo to ARowHi do
    begin
      V := PY * TEX_DV;
      { Terms that depend on the row only are hoisted out of the texel loop. }
      RowPhase := 1.25 * Sin(4.0 * V + 0.4);
      WebPhase := 2.0 * Sin(5.0 * V);
      PoolPhase := 0.85 * Sin(6.5 * V + 2.0);

      { Vertical base grid position and weight are also per row. }
      GV := V * (BASE_H - 1);
      GY := Trunc(GV);
      FY := GV - GY;
      if GY >= BASE_H - 1 then
        begin
          GY := BASE_H - 2;
          FY := 1.0;
        end;

      Dst := FTexture.RowPtr(PY);
      for IX := 0 to TEX_W - 1 do
        begin
          U := IX * TEX_DU;

          S1 := Sin(W1_U * FLiveScale * U + W1_V * V + RowPhase + FLiveT * FLiveFlow);
          S2 := Sin(W2_V * FLiveScale * V - W2_U * U + FColCos1[IX] -
            FLiveT * FLiveFlow * 0.8);
          S3 := Sin(W3_UV * FLiveScale * (U + V) + PoolPhase + FLiveT * FLiveFlow * 0.6);
          Web := S1 + S2 + S3;

          S2 := Sin(17.0 * FLiveScale * U - 7.0 * V + WebPhase + FLiveT * FLiveFlow * 1.2);
          S3 := Sin(14.0 * FLiveScale * V + 8.0 * U - FColCos6[IX] - FLiveT * FLiveFlow);
          Web2 := S2 + S3;

          { Bilinear read of the precomputed base field. }
          GU := U * (BASE_W - 1);
          GX := Trunc(GU);
          FX := GU - GX;
          if GX >= BASE_W - 1 then
            begin
              GX := BASE_W - 2;
              FX := 1.0;
            end;
          Top := FBaseField[GY * BASE_W + GX] +
            (FBaseField[GY * BASE_W + GX + 1] - FBaseField[GY * BASE_W + GX]) * FX;
          Bot := FBaseField[(GY + 1) * BASE_W + GX] +
            (FBaseField[(GY + 1) * BASE_W + GX + 1] - FBaseField[(GY + 1) * BASE_W + GX]) * FX;
          BaseT := Top + (Bot - Top) * FY;

          Col := FRampBase[RampIndex01(BaseT)];
          Col := MixRGB(Col, RGB(1, 8, 16), Clamp01(Sqrt(Sqr(U - 0.5) * 1.3 +
            Sqr(V - 0.52) * 1.7) - 0.30) * 0.75);

          { A sum of three unit sines peaks at 3; the two widths below set how
            fast the filament falls off, i.e. how thin the bright web is. }
          Web := Exp(-Abs(Web) * 2.35);
          Web2 := Exp(-Abs(Web2) * 5.2);
          WebCol := FRampWeb[RampIndex01(Web * 0.72 + Web2 * 0.28)];
          Col := MixRGB(Col, WebCol, Clamp01((Web * 0.82 + Web2 * 0.38) * FLiveGlow));

          { The surface light is strongest around the upper middle. }
          Glow := Clamp01(1.0 - Sqrt(Sqr(U - 0.48) * 1.8 + Sqr(V - 0.38) * 2.4));
          Col := MixRGB(Col, RGB(150, 230, 220), Glow * 0.12 * FLiveGlow);

          Vignette := Clamp01(Sqrt(Sqr(U - 0.5) * 1.5 + Sqr(V - 0.5) * 1.4) - 0.56);
          Col := MixRGB(Col, RGB(1, 6, 12), Vignette * 1.20);

          Dst^ := RGBColor(Col, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoCaustics.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '25', 'Caustic Web',
    'Three interfering wave fields and their zero-set filaments',
    Format('LIVE CAUSTICS: scale / flow / glow  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoCaustics.Report(const ALog: TStrings);
begin
  ALog.Add(Format('caustics: grid=%dx%d base=%dx%d scale=%.2f build_ms=%.1f',
    [TEX_W, TEX_H, BASE_W, BASE_H, FLiveScale, FBuildMs]));
end;

function NewCausticsScene: TDemoScene;
begin
  Result := TDemoCaustics.Create;
end;

end.
