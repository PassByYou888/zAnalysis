unit _228_MetaballsScene;

{
  Render_Demo 228 - Metaballs: the scene.

  Ported from S:\Render_Demo\_228_Metaballs\_228_MetaballsFrm.pas
  (TDemoMetaballs).

  Seven inverse-square fields are summed per texel; the iso level is the
  boundary, and the band just outside it becomes a hard luminous rim while the
  interior runs cyan -> blue -> violet -> pink.  The balls drift on two sine
  phases, so the boundary is always moving.

  Differences from the Delphi original:
    * TStopwatch does not exist in FPC 3.2; GetTickCount64 provides the clock.
    * the original split rows over the Z pool with an anonymous method.  FPC
      3.2 has no anonymous methods and neither Z.Core entry point is usable
      (README defects D1/D2), so the rows go through the shared
      RunRowBlocks helper, which joins deterministically.

  Live parameters: RADIUS (ball scale), SPEED (drift), THRESH (iso level).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Effects;

type
  TDemoMetaballs = class(TDemoScene)
  private
    FTexture: TColorGrid;
    FBuildMs: Double;
    { Per-frame scalars published before the row blocks start. }
    FAradius, FAspeed, FAthresh, FTimePhase: Single;
    { Ball positions resolved once per frame.  The Delphi source evaluated
      Sin and Cos inside the texel loop for every ball - 14 transcendental
      calls per texel - although they do not depend on the texel at all.
      Hoisting them took this demo from 78 ms to a fraction of that with no
      change in the picture. }
    FBallX, FBallY, FBallR: array [0 .. 6] of Single;
    procedure PrepareBalls;
    procedure BuildTexture(const Ctx: TDemoContext);
    procedure FillRows(ARowLo, ARowHi: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewMetaballsScene: TDemoScene;

implementation

const
  { 960 x 540, not the 480 x 270 of the Delphi source: the rim is a one texel
    band, and at 480 x 270 the 3.3x page upscale turned it into visible stair
    steps.  Doubling the grid halves the step; the cost is printed in the
    footer. }
  TEX_W = 960;
  TEX_H = 540;
  BALL_COUNT = 7;
  { Ball centres in page unit space (0..1) and radii in the same space.  The
    seven of them overlap by design: a metaball picture reads as one fluid, not
    as seven circles. }
  BALL_X: array [0 .. BALL_COUNT - 1] of Single =
    (0.23, 0.41, 0.64, 0.78, 0.57, 0.31, 0.16);
  BALL_Y: array [0 .. BALL_COUNT - 1] of Single =
    (0.30, 0.56, 0.34, 0.64, 0.76, 0.73, 0.58);
  BALL_R: array [0 .. BALL_COUNT - 1] of Single =
    (0.130, 0.145, 0.105, 0.095, 0.125, 0.100, 0.085);
  { Eight lanes: the field is small, so thread setup is a real share of the
    cost.  RunRowBlocks falls back to one lane for tiny row counts. }
  LANES = 8;

constructor TDemoMetaballs.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '12_metaballs';
  Meta.Title := 'Metaballs';
  Meta.Subtitle := 'Seven inverse-square fields summed into one fluid boundary';
  Meta.Description := 'A scalar-field image with a hard luminous rim and a soft interior.';
  inherited Create(Meta);
  SetLiveParamSpec(0, 'RADIUS', 0.50, 1.60, 1.0, ' x');
  SetLiveParamSpec(1, 'SPEED', 0.0, 2.0, 1.0, ' x');
  SetLiveParamSpec(2, 'THRESH', 0.60, 1.40, 0.92, '');
end;

destructor TDemoMetaballs.Destroy;
begin
  FTexture.Free;
  inherited Destroy;
end;

procedure TDemoMetaballs.PrepareBalls;
var
  I: Integer;
begin
  for I := 0 to BALL_COUNT - 1 do
    begin
      { Each ball walks its own small orbit; the phase offsets (1.7 and 2.1)
        keep them from moving in lock step. }
      FBallX[I] := BALL_X[I] + Sin(FTimePhase + I * 1.7) * 0.055 * FAspeed;
      FBallY[I] := BALL_Y[I] + Cos(FTimePhase * 1.2 + I * 2.1) * 0.050 * FAspeed;
      FBallR[I] := BALL_R[I] * FAradius;
    end;
end;

procedure TDemoMetaballs.BuildTexture(const Ctx: TDemoContext);
var
  Watch: QWord;
begin
  Watch := GetTickCount64;
  FAradius := Ctx.LiveParam[0];
  FAspeed := Ctx.LiveParam[1];
  FAthresh := Ctx.LiveParam[2];
  { 0.65 slows the drift so the fluid reads as heavy, not jittery. }
  FTimePhase := Ctx.Time * 0.65;

  if FTexture = nil then
      FTexture := TColorGrid.Create;
  FTexture.SetSize(TEX_W, TEX_H, RColor(4, 8, 14, 255));

  { Ball centres and radii are frame constants: resolve them once, then let the
    row blocks read arrays. }
  PrepareBalls;

  RunRowBlocks(FillRows, TEX_H, LANES);

  FBuildMs := (GetTickCount64 - Watch);
end;

procedure TDemoMetaballs.FillRows(ARowLo, ARowHi: Integer);
var
  X, Y, I: Integer;
  U, V, DX, DY, R2, D2, Field, Rim, T: Single;
  AC: TRGB;
  BX, BY, BR: Single;
  Dst: PRColor;
begin
  for Y := ARowLo to ARowHi do
    begin
      V := Y / (TEX_H - 1);
      Dst := FTexture.RowPtr(Y);
      for X := 0 to TEX_W - 1 do
        begin
          U := X / (TEX_W - 1);
          Field := 0.0;
          for I := 0 to BALL_COUNT - 1 do
            begin
              { 1.777 stretches the x distance so the field is round on a 16:9
                page instead of squeezed. }
              DX := (U - FBallX[I]) * 1.777;
              DY := V - FBallY[I];
              { 0.0006 keeps the centre finite when a texel lands on a ball. }
              D2 := DX * DX + DY * DY + 0.0006;
              R2 := FBallR[I] * FBallR[I];
              Field := Field + R2 / D2;
            end;

          if Field < FAthresh then
            begin
              { Outside: the field rises towards the boundary as a dim blue
                gradient, so the rim has something to sit on. }
              AC := Ramp(Clamp01(Field / FAthresh),
                [RGB(3, 7, 14), RGB(5, 18, 34), RGB(8, 34, 58)]);
            end
          else
            begin
              Rim := Abs(Field - FAthresh);
              T := Clamp01((Field - FAthresh) / 2.6);
              if Rim < 0.045 then
                  { The hard rim: white-gold on one side of the iso level,
                    cyan-green on the other. }
                  AC := Ramp(Rim / 0.045,
                    [RGB(255, 250, 210), RGB(80, 240, 220)])
              else if T < 0.24 then
                  AC := Ramp(T / 0.24,
                    [RGB(24, 220, 210), RGB(40, 150, 220)])
              else if T < 0.55 then
                  AC := Ramp((T - 0.24) / 0.31,
                    [RGB(40, 150, 220), RGB(70, 85, 190)])
              else if T < 0.82 then
                  AC := Ramp((T - 0.55) / 0.27,
                    [RGB(70, 85, 190), RGB(150, 60, 190)])
              else
                  AC := Ramp((T - 0.82) / 0.18,
                    [RGB(150, 60, 190), RGB(255, 105, 160)]);
            end;

          Dst^ := RGBColor(AC, 255);
          Inc(Dst);
        end;
    end;
end;

procedure TDemoMetaballs.Render(D: TDrawEngine; const Ctx: TDemoContext);
begin
  BuildTexture(Ctx);
  DrawColorGrid(D, FTexture);
  EffectChrome(D, Ctx, '12', 'Metaballs',
    'Seven inverse-square fields summed into one fluid boundary',
    Format('FIELD: sum(r^2 / d^2)  /  BALLS: 7  /  RIM: Field - 1.0  /  GRID: %d x %d  /  BUILD %.1f ms',
    [TEX_W, TEX_H, FBuildMs]));
end;

procedure TDemoMetaballs.Report(const ALog: TStrings);
begin
  ALog.Add(Format('metaballs: texels=%dx%d balls=%d build_ms=%.1f',
    [TEX_W, TEX_H, BALL_COUNT, FBuildMs]));
end;

function NewMetaballsScene: TDemoScene;
begin
  Result := TDemoMetaballs.Create;
end;

end.
