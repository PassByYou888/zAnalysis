unit _232_TopographyScene;

{
  Render_Demo 232 - Topographic relief: the scene.

  Ported from S:\Render_Demo\_232_Topography\_232_TopographyFrm.pas
  (TDemoTopography).

  A five-octave fBm height field is coloured by altitude, shaded by its own
  forward gradient, and cut by contour lines.  The contour band width is driven
  by that same gradient, which is why the lines stay continuous instead of
  breaking into dots.

  Two quantities are measured per texel, so they must be rescaled when the grid
  resolution changes: the relief shading and the contour band.  ReliefScale is
  the port of the original calibration (the Delphi source calibrated on a 79 x
  texel-wide grid); dropping it makes the terrain go flat and the contours
  break into dashes.

  Live parameters: FREQ (horizontal scale), CONTOUR (band count), FLOW (drift).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Kit, RenderDemo.Scene, RenderDemo.Effects;

type
  TDemoTopography = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FTimePhase, AFreq, AContour, AFlow, FReliefScale: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewTopographyScene: TDemoScene;

implementation

const
  TEX_W = 400;
  TEX_H = 225;
  OCTAVES = 5;
  HEIGHT_SEED = 7919;
  LANES = 8;

constructor TDemoTopography.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '16_topography';
  Meta.Title := 'Topographic Relief';
  Meta.Subtitle := 'fBm height, contour bands and directional lighting';
  Meta.Description := 'Procedural terrain shaded by gradient with gradient-wide contour lines.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'FREQ', 2.0, 8.0, 4.2, '');
  SetLiveParamSpec(1, 'CONTOUR', 10.0, 50.0, 28.0, '');
  SetLiveParamSpec(2, 'FLOW', 0.0, 3.0, 1.0, ' x');
end;

destructor TDemoTopography.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoTopography.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  AFreq := Ctx.LiveParam[0];
  AContour := Ctx.LiveParam[1];
  AFlow := Ctx.LiveParam[2];
  FTimePhase := Ctx.Time * 0.25 * AFlow;

  { Both the shading and the contour band are per-texel gradients; this factor
    restores the look the original calibrated on a coarser grid. }
  FReliefScale := (TEX_W - 1) / 79.0;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(4, 8, 18, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoTopography.FillRows(ARowLo, ARowHi: Integer);

  { One height sample in normalised space; the drift and the frequency scale
    are applied here so the three samples below differ only by their position. }
  function HeightAt(XU, YV: Single): Single;
  begin
    Result := Fbm2D((XU + FTimePhase) * AFreq, (YV - FTimePhase * 0.7) * AFreq,
      OCTAVES, HEIGHT_SEED);
  end;

var
  X, Y: Integer;
  U, V, H, HX, HY, DX, DY, Light: Single;
  C1, Step, BandW, Fade, LineA, DContour: Single;
  AC: TRGB;
  Dst: PRColor;
begin
  for Y := ARowLo to ARowHi do
    begin
      Dst := FTexture.RowPtr(Y);
      V := Y / (TEX_H - 1);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1);
          H := HeightAt(U, V);
          { Forward difference, one texel to the right and one down. }
          HX := HeightAt((X + 1) / (TEX_W - 1), V);
          HY := HeightAt(U, (Y + 1) / (TEX_H - 1));
          DX := HX - H;
          DY := HY - H;
          Light := Clamp01(0.56 + (DX * 5.5 + DY * 4.0) * FReliefScale);

          if H < 0.38 then
            begin
              AC := Ramp(H / 0.38, [RGB(3, 12, 28), RGB(6, 34, 66), RGB(10, 70, 95)]);
              AC := MixRGB(AC, RGB(40, 120, 140), Clamp01((0.38 - H) * 1.4));
            end
          else
            begin
              if H < 0.63 then
                  AC := Ramp((H - 0.38) / 0.25,
                    [RGB(22, 70, 55), RGB(58, 125, 70), RGB(150, 155, 85)])
              else if H < 0.86 then
                  AC := Ramp((H - 0.63) / 0.23,
                    [RGB(150, 155, 85), RGB(135, 115, 90), RGB(180, 175, 165)])
              else
                  AC := Ramp((H - 0.86) / 0.14,
                    [RGB(180, 175, 165), RGB(245, 245, 240)]);

              AC := MixRGB(RGB(4, 10, 18), AC, Clamp01(0.40 + Light * 0.95));

              { Contour line, ported with one correction.  The Delphi source
                widened the band by the gradient (0.035 + DContour * 0.9), which
                on this grid paints 48% of the surface as line - the terrain
                disappears under its own contours (measured, see
                Temp\probe_topo).  Here the band is one texel wide in band
                space, and it fades out when a texel crosses so many bands that
                the line could not be resolved anyway:
                  c    = H * CONTOUR            band coordinate
                  dc   = distance to the nearest integer band
                  step = bands crossed by one texel
                  w    = half a texel of coverage plus a hairline floor
                The look is the same contour map, but the lines stay lines. }
              C1 := H * AContour;
              DContour := Abs(C1 - Round(C1));
              Step := (Abs(H - HX) + Abs(H - HY)) * AContour;
              BandW := 0.5 * Step + 0.006;
              Fade := Clamp01(1.0 - (Step - 0.45) / 0.45);
              LineA := Clamp01(1.0 - DContour / BandW) * Fade;
              if LineA > 0.01 then
                  AC := MixRGB(AC, RGB(8, 20, 26), 0.55 * LineA);
            end;

          Dst^ := RGBColor(AC, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoTopography.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '16', 'Topographic Relief',
    'fBm height, contour bands and directional lighting',
    Format('LIVE TOPOGRAPHY: freq / contour / flow  /  SOURCE: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoTopography.Report(const ALog: TStrings);
begin
  ALog.Add(Format('topography: grid=%dx%d octaves=%d relief_scale=%.2f build_ms=%.1f',
    [TEX_W, TEX_H, OCTAVES, FReliefScale, FBuildMs]));
end;

function NewTopographyScene: TDemoScene;
begin
  Result := TDemoTopography.Create;
end;

end.
