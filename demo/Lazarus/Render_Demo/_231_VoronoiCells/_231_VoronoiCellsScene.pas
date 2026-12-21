unit _231_VoronoiCellsScene;

{
  Render_Demo 231 - Voronoi cells: the scene.

  Ported from S:\Render_Demo\_231_VoronoiCells\_231_VoronoiCellsFrm.pas
  (TDemoVoronoi).

  Forty-eight seeds wander on small lissajous paths.  Every texel takes the
  nearest seed's colour, and the gap between the nearest and second nearest
  distance becomes the cell edge - that difference, not a drawn line, is what
  gives the borders a physical width.

  Differences from the Delphi original:
    * seed positions are computed once per frame into a fixed array instead of
      per texel (48 sin/cos per texel was the whole cost of the Delphi build);
    * grid is staged into a Z raster and rows are split over eight lanes;
    * the footer says OpenGL instead of FMX.

  Live parameters: WARP (domain bend), EDGE (border weight), SPEED (drift).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Kit, RenderDemo.Scene, RenderDemo.Effects;

type
  TDemoVoronoi = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    FTimePhase, FWarp, FEdge, FSpeed: Single;
    FSX, FSY: array [0 .. 47] of Single;
    { Seed colours stay integral so the cell interior never dithers. }
    FCR, FCG, FCB: array [0 .. 47] of Integer;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure SeedPoints;
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewVoronoiScene: TDemoScene;

implementation

const
  TEX_W = 400;
  TEX_H = 225;
  SEED_COUNT = 48;
  LANES = 8;
  ASPECT = 1.777;

constructor TDemoVoronoi.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '15_voronoi';
  Meta.Title := 'Voronoi Cells';
  Meta.Subtitle := 'Forty-eight seeds, one nearest-neighbour partition';
  Meta.Description := 'Animated Voronoi partition with a distance-difference border.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'WARP', 0.0, 2.0, 0.0, '');
  SetLiveParamSpec(1, 'EDGE', 0.5, 1.5, 1.0, '');
  SetLiveParamSpec(2, 'SPEED', 0.0, 2.0, 1.0, ' x');
end;

destructor TDemoVoronoi.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoVoronoi.SeedPoints;
var
  I: Integer;
  T: Single;
begin
  { Small orbits keep the cells recognisable from frame to frame; the hash term
    only decides where each seed starts out. }
  T := FTimePhase;
  for I := 0 to SEED_COUNT - 1 do
    begin
      FSX[I] := Hash01(I, 11, 7) + Sin(T + I * 1.9) * 0.018 * FSpeed;
      FSY[I] := Hash01(I, 23, 19) + Cos(T * 1.3 + I * 2.3) * 0.016 * FSpeed;
      FCR[I] := Round(40 + 190 * Hash01(I, 31, 3));
      FCG[I] := Round(50 + 180 * Hash01(I, 41, 5));
      FCB[I] := Round(70 + 170 * Hash01(I, 51, 7));
    end;
end;

procedure TDemoVoronoi.BuildTexture(const Ctx: TDemoContext);
var
  Watch: Double;
begin
  Watch := PerfMs;
  FTimePhase := Ctx.Time * 0.45;
  FWarp := Ctx.LiveParam[0];
  FEdge := Ctx.LiveParam[1];
  FSpeed := Ctx.LiveParam[2];

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(6, 10, 18, 255));

  SeedPoints;
  RunRowBlocks(FillRows, TEX_H, LANES);
  FBuildMs := PerfMs - Watch;
end;

procedure TDemoVoronoi.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y, I, Best: Integer;
  U, V, DD, Near, Far2, DX, DY, Edge, T: Single;
  AC: TRGB;
  Dst: PRColor;
begin
  for Y := ARowLo to ARowHi do
    begin
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1);
          V := Y / (TEX_H - 1);
          { The warp is applied in the lookup, not to the seeds, so the cells
            bend while the seeds keep their straight orbits. }
          if FWarp > 0 then
            begin
              U := U + Sin(Y * 0.03 + FTimePhase) * 0.012 * FWarp;
              V := V + Cos(X * 0.025 - FTimePhase) * 0.012 * FWarp;
            end;

          Best := 0;
          Near := 1E9;
          Far2 := 1E9;
          for I := 0 to SEED_COUNT - 1 do
            begin
              { Aspect goes on X so a cell stays round on the 16:9 page. }
              DX := (U - FSX[I]) * ASPECT;
              DY := V - FSY[I];
              DD := DX * DX + DY * DY;
              if DD < Near then
                begin
                  Far2 := Near;
                  Near := DD;
                  Best := I;
                end
              else if DD < Far2 then
                  Far2 := DD;
            end;

          { Border strength is the root-distance gap: it thins out naturally
            where cells are far apart, which is what the original produced. }
          Edge := (Sqrt(Far2) - Sqrt(Near)) * FEdge;
          T := Clamp01(Edge / 0.065);
          AC := MixRGB(RGB(6, 10, 18), RGB(FCR[Best], FCG[Best], FCB[Best]),
            Clamp01(0.28 + T * 0.72));
          if Edge < 0.010 then
              AC := MixRGB(AC, RGB(255, 245, 220), (0.010 - Edge) / 0.010);

          Dst^ := RGBColor(AC, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoVoronoi.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '15', 'Voronoi Cells',
    'Forty-eight seeds, one nearest-neighbour partition',
    Format('LIVE VORONOI: warp / edge / speed  /  GRID: %d x %d  /  BUILD %.1f ms  /  OUTPUT: ' + CanvasLabelLower,
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoVoronoi.Report(const ALog: TStrings);
begin
  ALog.Add(Format('voronoi: grid=%dx%d seeds=%d build_ms=%.1f',
    [TEX_W, TEX_H, SEED_COUNT, FBuildMs]));
end;

function NewVoronoiScene: TDemoScene;
begin
  Result := TDemoVoronoi.Create;
end;

end.
