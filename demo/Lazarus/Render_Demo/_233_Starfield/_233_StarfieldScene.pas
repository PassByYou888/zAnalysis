unit _233_StarfieldScene;

{
  Render_Demo 233 - Nebula starfield: the scene.

  Ported from S:\Render_Demo\_233_Starfield\_233_StarfieldFrm.pas
  (TDemoStarfield).

  Layout, from back to front: two fBm cloud fields with different seeds and
  frequencies, a gaussian galactic band, five colour stops along the resulting
  density, three hash-driven star layers, and a dust lane that darkens the
  brightest part of the cloud.

  The star thresholds are probabilities, so they are NOT resolution free: the
  Delphi source stated them for an 80 x 45 grid.  STAR_LAYER_SCALE restores the
  original star count on the 400 x 225 staging grid - without it the picture
  turns into a noise floor.

  Live parameters: DENSITY, DRIFT, HUE.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Kit, RenderDemo.Scene, RenderDemo.Effects;

type
  TDemoStarfield = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    ADensity, ADrift, AHue, FTimePhase: Single;
    FStarCount: Integer;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
    procedure StampStars;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewStarfieldScene: TDemoScene;

implementation

const
  TEX_W = 400;
  TEX_H = 225;
  LANES = 8;

  { Per-texel star probabilities were authored on an 80 x 45 grid; this factor
    keeps the same number of stars on the finer staging grid. }
  STAR_LAYER_SCALE = (80 * 45) / (TEX_W * TEX_H);
  STAR_BRIGHT_CUT = 1.0 - 0.0045 * STAR_LAYER_SCALE;
  STAR_WARM_CUT = 1.0 - 0.0007 * STAR_LAYER_SCALE;
  STAR_BLUE_CUT = 1.0 - 0.0002 * STAR_LAYER_SCALE;

constructor TDemoStarfield.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '17_starfield';
  Meta.Title := 'Nebula Starfield';
  Meta.Subtitle := 'Two fBm cloud fields and three hash-driven star layers';
  Meta.Description := 'Deep-space colour, dust lanes and deterministic star points.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'DENSITY', 0.5, 2.0, 1.0, ' x');
  SetLiveParamSpec(1, 'DRIFT', 0.0, 3.0, 1.0, ' x');
  SetLiveParamSpec(2, 'HUE', 0.0, 1.0, 0.5, '');
end;

destructor TDemoStarfield.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoStarfield.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  ADensity := Ctx.LiveParam[0];
  ADrift := Ctx.LiveParam[1];
  AHue := Ctx.LiveParam[2];
  FTimePhase := Ctx.Time * 0.12 * ADrift;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 3, 9, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  StampStars;
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoStarfield.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, N1, N2, Band, Density, T: Single;
  AC: TRGB;
  Dst: PRColor;
begin
  for Y := ARowLo to ARowHi do
    begin
      V := Y / (TEX_H - 1);
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1);
          { Two independent fields: N1 is the slow bulk, N2 the fine filaments
            that the dust lane later bites into. }
          N1 := Fbm2D((U + FTimePhase) * 3.2, V * 3.2, 5, 1701);
          N2 := Fbm2D((U - FTimePhase * 0.7) * 7.0 + 4.0, V * 7.0, 4, 2903);
          { Wavy gaussian band: the galactic plane, bent by a slow sine. }
          Band := Exp(-Sqr((V - 0.55) + Sin((U + FTimePhase) * 3.4) * 0.10) / 0.032);
          Density := Clamp01(N1 * 0.50 + N2 * 0.22 + Band * 0.28);
          Density := Clamp01(Density * ADensity);

          T := Clamp01(Density * 0.95);
          { HUE shifts the ramp along its stops rather than rotating colour, so
            the palette stays inside the authored five stops. }
          T := Clamp01(T + (AHue - 0.5) * 0.25);
          if T < 0.25 then
              AC := Ramp(T / 0.25, [RGB(2, 4, 12), RGB(5, 10, 30), RGB(10, 22, 60)])
          else if T < 0.52 then
              AC := Ramp((T - 0.25) / 0.27,
                [RGB(10, 22, 60), RGB(30, 35, 100), RGB(85, 45, 120)])
          else if T < 0.76 then
              AC := Ramp((T - 0.52) / 0.24,
                [RGB(85, 45, 120), RGB(160, 60, 120), RGB(225, 125, 130)])
          else if T < 0.93 then
              AC := Ramp((T - 0.76) / 0.17,
                [RGB(225, 125, 130), RGB(250, 190, 145), RGB(180, 220, 220)])
          else
              AC := Ramp((T - 0.93) / 0.07, [RGB(180, 220, 220), RGB(120, 245, 245)]);

          { Star layers moved to StampStars: a star has to cover more than one
            texel to be visible after the 4x upscale, and painting neighbours
            from inside a row block would race with the lane next door. }

          { Dust lane: continuous mix, so the lane has no hard silhouette. }
          Density := Clamp01((0.40 - N2) / 0.14) * Band;
          if Density > 0.04 then
              AC := MixRGB(AC, RGB(2, 4, 10), Density * 0.40);

          Dst^ := RGBColor(AC, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoStarfield.StampStars;

  { One star: a small disc with a quadratic falloff so the 4x bilinear upscale
    turns it into a point with a halo instead of a single hard texel. }
  procedure Stamp(AX, AY: Single; const AC: TRGB; ARadius, AAlpha: Single);
  var
    IX, IY, X0, X1, Y0, Y1: Integer;
    DX, DY, D, F: Single;
    RR, GG, BB, AA: TGeoFloat;
    P: PRColor;
  begin
    X0 := EnsureRange(Floor(AX - ARadius), 0, TEX_W - 1);
    X1 := EnsureRange(Ceil(AX + ARadius), 0, TEX_W - 1);
    Y0 := EnsureRange(Floor(AY - ARadius), 0, TEX_H - 1);
    Y1 := EnsureRange(Ceil(AY + ARadius), 0, TEX_H - 1);
    for IY := Y0 to Y1 do
      begin
        P := FTexture.RowPtr(IY);
        Inc(P, X0);
        for IX := X0 to X1 do
          begin
            DX := IX - AX;
            DY := IY - AY;
            D := Sqrt(DX * DX + DY * DY);
            if D < ARadius then
              begin
                F := 1.0 - D / ARadius;
                F := AAlpha * F * F;
                { TRColor is a packed Cardinal, so the channels are read
                  through the library accessor instead of field access. }
                RColor2F(P^, RR, GG, BB, AA);
                RR := RR + (AC.R / 255.0 - RR) * F;
                GG := GG + (AC.G / 255.0 - GG) * F;
                BB := BB + (AC.B / 255.0 - BB) * F;
                P^ := RColor(Round(RR * 255), Round(GG * 255), Round(BB * 255), 255);
              end;
            Inc(P);
          end;
      end;
  end;

var
  X, Y: Integer;
  H, S: Single;
begin
  FStarCount := 0;
  for Y := 0 to TEX_H - 1 do
    for X := 0 to TEX_W - 1 do
      begin
        { Each texel is tested against three independent hashes, brightest
          first, so a texel can only feed one layer - same thresholds as the
          Delphi source, so the star count is preserved. }
        H := Hash01(X, Y, 1013);
        if H > STAR_BRIGHT_CUT then
          begin
            S := (H - STAR_BRIGHT_CUT) / (1.0 - STAR_BRIGHT_CUT);
            Stamp(X, Y, RGB(240, 245, 255), 2.4, 0.45 + S * 0.55);
            Inc(FStarCount);
          end
        else if Hash01(X, Y, 1621) > STAR_WARM_CUT then
          begin
            Stamp(X, Y, RGB(255, 220, 170), 1.6, 0.55);
            Inc(FStarCount);
          end
        else if Hash01(X, Y, 1723) > STAR_BLUE_CUT then
          begin
            Stamp(X, Y, RGB(160, 210, 255), 1.4, 0.70);
            Inc(FStarCount);
          end;
      end;
end;

procedure TDemoStarfield.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '17', 'Nebula Starfield',
    'Two fBm cloud fields and three hash-driven star layers',
    Format('LIVE STARFIELD: density / drift / hue  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoStarfield.Report(const ALog: TStrings);
begin
  ALog.Add(Format('starfield: grid=%dx%d star_scale=%.4f stars=%d build_ms=%.1f',
    [TEX_W, TEX_H, STAR_LAYER_SCALE, FStarCount, FBuildMs]));
end;

function NewStarfieldScene: TDemoScene;
begin
  Result := TDemoStarfield.Create;
end;

end.
