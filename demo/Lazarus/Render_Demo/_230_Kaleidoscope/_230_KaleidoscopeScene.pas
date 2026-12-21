unit _230_KaleidoscopeScene;

{
  Render_Demo 230 - Kaleidoscope: the scene.

  Ported from S:\Render_Demo\_230_Kaleidoscope\_230_KaleidoscopeFrm.pas
  (TDemoKaleidoscope).

  The picture is written in polar coordinates: the angle is folded into one
  half-sector and mirrored, then four sine layers paint rings that cross the
  fold.  Because the fold happens in the angle, the result is exactly
  N-fold symmetric no matter where SPIN leaves it.

  Differences from the Delphi original:
    * the grid is staged into a Z raster instead of an FMX bitmap;
    * rows are split over eight lanes through the shared RunRowBlocks helper
      (the Delphi source used the Z pool, which FPC cannot call - README D1);
    * the footer says OpenGL instead of FMX, because that is the backend.

  Live parameters: SECTORS (fold count), SPIN (degrees), ZOOM.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Kit, RenderDemo.Scene, RenderDemo.Effects;

type
  TDemoKaleidoscope = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    { Frame constants published before the row blocks start. }
    FSectors, FSpin, FZoom, FTimePhase: Single;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewKaleidoscopeScene: TDemoScene;

implementation

const
  TEX_W = 480;
  TEX_H = 270;
  LANES = 8;

constructor TDemoKaleidoscope.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '14_kaleidoscope';
  Meta.Title := 'Kaleidoscope';
  Meta.Subtitle := 'A twelve-fold mirrored sector in polar coordinates';
  Meta.Description := 'Radial symmetry generated from folded angle and layered rings.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'SECTORS', 6.0, 18.0, 12.0, '');
  SetLiveParamSpec(1, 'SPIN', -180.0, 180.0, 0.0, ' deg');
  SetLiveParamSpec(2, 'ZOOM', 0.50, 2.00, 1.0, ' x');
end;

destructor TDemoKaleidoscope.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoKaleidoscope.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  { SECTORS is a count, not a fraction: rounding keeps the symmetry exact, and
    the range clamp keeps a slider nudge from collapsing the fold. }
  FSectors := EnsureRange(Round(Ctx.LiveParam[0]), 3, 36);
  FSpin := DegToRad(Ctx.LiveParam[1]);
  FZoom := Ctx.LiveParam[2];
  FTimePhase := Ctx.Time * 0.4;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(2, 4, 10, 255));

  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoKaleidoscope.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y: Integer;
  U, V, Radius, Angle, Folded, F, T: Single;
  AC: TRGB;
  Dst: PRColor;
  SectorStep: Single;
begin
  { One sector spans 2*pi/N; folding inside half of it and mirroring is what
    makes the motif continuous across the seams instead of a repeating wedge. }
  SectorStep := 2.0 * Pi / FSectors;
  for Y := ARowLo to ARowHi do
    begin
      V := Y / (TEX_H - 1) - 0.5;
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          { 1.777 corrects the page aspect so rings stay circular. }
          U := (X / (TEX_W - 1) - 0.5) * 1.777 / FZoom;
          Radius := Sqrt(U * U + V * V);
          Angle := ArcTan2(V, U) + FSpin + FTimePhase;

          { Fold to 0..1 inside one half-sector, then mirror. }
          Folded := Frac(Angle / SectorStep);
          if Folded < 0 then
              Folded := Folded + 1.0;
          if Folded > 0.5 then
              Folded := 1.0 - Folded;
          Folded := Folded * 2.0;

          F := Sin(Radius * 31.0 - Folded * 7.0) +
               Sin(Radius * 13.0 + Folded * 11.0) +
               Cos(Folded * 24.0 + Radius * 6.0) +
               Sin((1.0 - Radius) * 18.0 + Folded * 3.0) * 0.7;
          T := Clamp01((F + 3.2) / 6.4);
          T := Clamp01(T * (1.0 - Radius * 0.18));

          if Radius < 0.055 then
              { Hot white eye at the centre: without it the fold seams all meet
                in four conflicting colours. }
              AC := Ramp(Radius / 0.055, [RGB(255, 255, 240), RGB(255, 210, 120)])
          else if T < 0.32 then
              AC := Ramp(T / 0.32, [RGB(5, 10, 30), RGB(10, 50, 100), RGB(20, 150, 170)])
          else if T < 0.66 then
              AC := Ramp((T - 0.32) / 0.34,
                [RGB(20, 150, 170), RGB(90, 235, 205), RGB(255, 230, 150)])
          else
              AC := Ramp((T - 0.66) / 0.34,
                [RGB(255, 230, 150), RGB(250, 100, 130), RGB(170, 60, 200)]);

          Dst^ := RGBColor(AC, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoKaleidoscope.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '14', 'Kaleidoscope',
    'A twelve-fold mirrored sector in polar coordinates',
    Format('LIVE KALEIDOSCOPE: sectors / spin / zoom  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoKaleidoscope.Report(const ALog: TStrings);
begin
  ALog.Add(Format('kaleidoscope: grid=%dx%d sectors=%.0f build_ms=%.1f',
    [TEX_W, TEX_H, FSectors, FBuildMs]));
end;

function NewKaleidoscopeScene: TDemoScene;
begin
  Result := TDemoKaleidoscope.Create;
end;

end.
