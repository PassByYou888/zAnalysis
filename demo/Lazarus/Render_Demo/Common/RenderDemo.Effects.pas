unit RenderDemo.Effects;

{
  Procedural-effect helpers for the Render_Demo port (S:\Render_Demo -> Lazarus/FPC).

  Why this unit exists
  --------------------
  The Delphi effect demos (_226 .. _229 and the rest of the family) each carry
  the same private block: colour ramps, value noise, a CPU texel grid and the
  "full bleed" chrome that prints a header and footer band over a texture.
  In Delphi that block talks to FMX.TBitmap (TBitmapData.Map + GetScanline).
  FMX does not exist here, so the grid is staged into a Z.MemoryRaster instead.

  What is identical to the Delphi source
  --------------------------------------
    * ERGB / EClamp / EMix / ERamp stop lists and interpolation
    * EHash01 weigh-in constants, ENoise2D smoothstep, EFbm2D octave drift
    * the texel loops of every scene (they stay in the scene units)
    * EffectChrome geometry and type sizes (band heights, margins, captions)

  What changed
  ------------
    * TColorGrid stores TRColor directly and DrawColorGrid copies whole rows
      into a TMRaster; the raster is then drawn as one quad.  TRColor is the
      raster's native 32-bit layout, so no per-texel conversion is needed.
    * the caption that used to read "LIVE FMX CANVAS" reads "LIVE OPENGL
      CANVAS": this port presents through Z.DrawEngine.LCL.OpenGL.
    * no TStopwatch (FPC 3.2 does not ship it); scenes time themselves through
      the host clock and publish the number through Report.

  Nothing here draws a window, so the unit compiles without LCL.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  { One 8-bit RGB triple.  Kept as a record so the ramp stop lists read exactly
    like the Delphi ones. }
  TRGB = record
    R, G, B: Byte;
  end;

  { A CPU-side colour grid: one TRColor per texel, row major.  The scene writes
    texels, DrawColorGrid uploads the whole grid as a single picture. }
  TColorGrid = class
  private
    FWidth, FHeight: Integer;
    FColors: array of TRColor;
  public
    procedure SetSize(AWidth, AHeight: Integer; AFill: TRColor);
    function GetPixel(X, Y: Integer): TRColor;
    procedure SetPixel(X, Y: Integer; const Value: TRColor);
    { Row start, or nil when the row is out of range: the upload loop copies
      whole rows and must be able to skip a bad index instead of faulting. }
    function RowPtr(Y: Integer): PRColor;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property Pixel[X, Y: Integer]: TRColor read GetPixel write SetPixel; default;
  end;

{ ------------------------------- colour ----------------------------------- }

function RGB(R, G, B: Byte): TRGB;
function Clamp01(T: Single): Single; overload;
function Clamp01(T, Lo, Hi: Single): Single; overload;
function MixRGB(const A, B: TRGB; T: Single): TRGB;
function Ramp(T: Single; const Stops: array of TRGB): TRGB;
function RGBColor(const C: TRGB; A: Byte = 255): TRColor;

{ -------------------------------- noise ----------------------------------- }

function Hash01(X, Y, Seed: Integer): Single;
function Noise2D(X, Y: Single; Seed: Integer): Single;
function Fbm2D(X, Y: Single; Octaves, Seed: Integer): Single;

{ -------------------------------- drawing --------------------------------- }

{ Uploads G into a cached staging raster and draws it over the whole authoring
  page.  The raster is created lazily and resized only when the grid changes,
  so a steady-state frame performs no allocation. }
procedure DrawColorGrid(D: TDrawEngine; G: TColorGrid);
procedure DrawFullRaster(D: TDrawEngine; R: TMRaster);

{ Full-bleed page chrome: translucent header band with code, title and subtitle,
  translucent footer band with a note and the live frame size.  The texture is
  expected to be drawn first, edge to edge. }
procedure EffectChrome(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle, Note: string);

{ Releases the staging raster.  Call from the host's finalization path; the
  process exit would reclaim it anyway, but an explicit free keeps leak
  checkers quiet. }
procedure ReleaseEffectCaches;

{ -------------------------------- row split -------------------------------- }

{ Fills rows ARowLo .. ARowHi inclusive on the calling thread. }
type
  TRowFillMethod = procedure(ARowLo, ARowHi: Integer) of object;

  { One contiguous block of rows on its own thread.  A block writes only rows
    it owns, so no lock is needed; the join is WaitFor. }
  TRowBlockThread = class(TThread)
  private
    FFill: TRowFillMethod;
    FRowLo, FRowHi: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(const AFill: TRowFillMethod; ARowLo, ARowHi: Integer);
  end;

{ Splits ARowCount rows over ALanes threads and returns when every block has
  finished.  The caller must have published every scalar the fill method reads
  before calling this: a thread must never depend on a caller stack frame.

  Why plain TThread and not the Z.Core pool: under FPC 3.2 the exported
  ParallelFor rejects ordinary callbacks (its parameter type is "is nested"),
  and TCompute.RunC + WaitTask() does not join (see README defects D1/D2 and
  the probes in Q:\Porting_KB\probes).  TThread.WaitFor is deterministic. }
procedure RunRowBlocks(const AFill: TRowFillMethod; ARowCount, ALanes: Integer);

implementation

var
  { Staging raster shared by every effect scene.  One process draws one scene,
    so a unit-level cache cannot collide. }
  FGridRaster: TMRaster = nil;

{ ------------------------------- colour ----------------------------------- }

function RGB(R, G, B: Byte): TRGB;
begin
  Result.R := R;
  Result.G := G;
  Result.B := B;
end;

function Clamp01(T: Single): Single;
begin
  if T < 0 then
      Result := 0
  else if T > 1 then
      Result := 1
  else
      Result := T;
end;

function Clamp01(T, Lo, Hi: Single): Single;
begin
  if T < Lo then
      Result := Lo
  else if T > Hi then
      Result := Hi
  else
      Result := T;
end;

function MixRGB(const A, B: TRGB; T: Single): TRGB;
var
  K: Single;
begin
  K := Clamp01(T);
  Result.R := Round(A.R + (B.R - A.R) * K);
  Result.G := Round(A.G + (B.G - A.G) * K);
  Result.B := Round(A.B + (B.B - A.B) * K);
end;

function Ramp(T: Single; const Stops: array of TRGB): TRGB;
var
  P: Single;
  I, L: Integer;
begin
  L := Length(Stops);
  if L = 0 then
      Exit(RGB(0, 0, 0));
  if L = 1 then
      Exit(Stops[0]);

  P := Clamp01(T) * (L - 1);
  I := Floor(P);
  if I >= L - 1 then
      Exit(Stops[L - 1]);
  Result := MixRGB(Stops[I], Stops[I + 1], P - I);
end;

function RGBColor(const C: TRGB; A: Byte): TRColor;
begin
  Result := RColor(C.R, C.G, C.B, A);
end;

{ -------------------------------- noise ----------------------------------- }

{ Integer hash with the same avalanche constants as the Delphi source.  The
  result is normalised to 0..1 so callers can treat it as a scalar field. }
function Hash01(X, Y, Seed: Integer): Single;
var
  H: Cardinal;
begin
  H := Cardinal(X) * $9E3779B9 xor Cardinal(Y) * $85EBCA6B xor
    Cardinal(Seed) * $C2B2AE35;
  H := (H xor (H shr 16)) * $7FEB352D;
  H := (H xor (H shr 15)) * $846CA68B;
  H := H xor (H shr 16);
  { Cardinal / real promotes to Extended; an explicit Double() cast of an
    unsigned 32-bit value is rejected by FPC 3.2, the division is not. }
  Result := H / 4294967295.0;
end;

function Noise2D(X, Y: Single; Seed: Integer): Single;
var
  X0, Y0, FX, FY, SX, SY: Single;
  I0, J0: Integer;
  A, B, Cc, Dd, Top, Bottom: Single;
begin
  X0 := Floor(X);
  Y0 := Floor(Y);
  I0 := Trunc(X0);
  J0 := Trunc(Y0);
  FX := X - X0;
  FY := Y - Y0;
  { Smoothstep the cell coordinate: plain lerp leaves visible diagonal ridges. }
  SX := FX * FX * (3.0 - 2.0 * FX);
  SY := FY * FY * (3.0 - 2.0 * FY);

  A := Hash01(I0, J0, Seed);
  B := Hash01(I0 + 1, J0, Seed);
  Cc := Hash01(I0, J0 + 1, Seed);
  Dd := Hash01(I0 + 1, J0 + 1, Seed);

  Top := A + (B - A) * SX;
  Bottom := Cc + (Dd - Cc) * SX;
  Result := Top + (Bottom - Top) * SY;
end;

function Fbm2D(X, Y: Single; Octaves, Seed: Integer): Single;
var
  I: Integer;
  Frequency, Amplitude, Sum, Norm: Single;
begin
  Sum := 0.0;
  Norm := 0.0;
  Frequency := 1.0;
  Amplitude := 0.5;
  for I := 0 to Octaves - 1 do
    begin
      Sum := Sum + Noise2D(X * Frequency, Y * Frequency, Seed + I * 37) * Amplitude;
      Norm := Norm + Amplitude;
      { 2.03 instead of 2 keeps octaves from sharing lattice lines. }
      Frequency := Frequency * 2.03;
      Amplitude := Amplitude * 0.52;
    end;
  if Norm > 0 then
      Result := Sum / Norm
  else
      Result := 0.0;
end;

{ ------------------------------ TColorGrid -------------------------------- }

procedure TColorGrid.SetSize(AWidth, AHeight: Integer; AFill: TRColor);
var
  I: Integer;
begin
  FWidth := AWidth;
  FHeight := AHeight;
  SetLength(FColors, FWidth * FHeight);
  for I := 0 to High(FColors) do
      FColors[I] := AFill;
end;

function TColorGrid.GetPixel(X, Y: Integer): TRColor;
begin
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then
      Result := 0
  else
      Result := FColors[Y * FWidth + X];
end;

procedure TColorGrid.SetPixel(X, Y: Integer; const Value: TRColor);
begin
  if (X >= 0) and (Y >= 0) and (X < FWidth) and (Y < FHeight) then
      FColors[Y * FWidth + X] := Value;
end;

function TColorGrid.RowPtr(Y: Integer): PRColor;
begin
  if (FWidth < 1) or (Y < 0) or (Y >= FHeight) then
      Result := nil
  else
      Result := @FColors[Y * FWidth];
end;

{ ------------------------------- drawing ---------------------------------- }

procedure DrawFullRaster(D: TDrawEngine; R: TMRaster);
begin
  if (D = nil) or (R = nil) or (R.Width < 1) or (R.Height < 1) then
      Exit;
  D.DrawPicture(R, RectV2(0, 0, R.Width, R.Height),
    RectV2(0, 0, DEMO_WIDTH, DEMO_HEIGHT), 1.0);
end;

{ Upload the finished grid into the staging raster, then draw that raster as a
  single quad over the whole page.

  Every texel used to cost one FillBox command, so the resolution had to stay
  tiny.  A row-wise memory copy is roughly two orders of magnitude cheaper per
  texel, which is what keeps a 1280 x 720 plasma inside the frame budget. }
procedure DrawColorGrid(D: TDrawEngine; G: TColorGrid);
var
  Y: Integer;
  Src: PRColor;
  Dst: PRColorArray;
begin
  if (D = nil) or (G = nil) or (G.Width < 1) or (G.Height < 1) then
      Exit;

  if FGridRaster = nil then
    begin
      FGridRaster := NewRaster;
      FGridRaster.SetSize(G.Width, G.Height, RColor(0, 0, 0, 255));
    end
  else if (FGridRaster.Width <> G.Width) or (FGridRaster.Height <> G.Height) then
      FGridRaster.SetSize(G.Width, G.Height, RColor(0, 0, 0, 255));

  { TRColor is the raster's native 32-bit layout, so rows copy verbatim: no
    per-texel conversion, no format negotiation. }
  for Y := 0 to G.Height - 1 do
    begin
      Src := G.RowPtr(Y);
      Dst := FGridRaster.ScanLine[Y];
      if (Src <> nil) and (Dst <> nil) then
          Move(Src^, Dst^, G.Width * SizeOf(TRColor));
    end;

  DrawFullRaster(D, FGridRaster);
end;

procedure EffectChrome(D: TDrawEngine; const Ctx: TDemoContext;
  const Code, Title, Subtitle, Note: string);
var
  W, H: Single;
  SceneText: string;
begin
  W := Ctx.Width;
  H := Ctx.Height;

  { Header band: the texture stays visible underneath, the band only darkens
    the top so 10 pt captions keep contrast against an arbitrary field.  0.86
    was not enough once the fractal demo put a saturated cyan under the
    subtitle: the band edge read as a teal wash and the 14 pt line dropped to
    grey-on-teal.  0.92 holds the caption without hiding the field. }
  D.FillBox(RectV2(0, 0, W, 176), C(0.015, 0.025, 0.040, 0.92));
  D.FillBox(RectV2(0, 0, W, 3), AccentColor);
  Eyebrow(D, 54, 26, 'Z.DRAWENGINE  /  PROCEDURAL EFFECT', AccentColor);
  D.DrawText(Code, 11, RectV2(54, 48, 240, 68), MutedColor, False);
  D.DrawText(Title, 40, RectV2(52, 68, W - 420, 124), InkColor, False);
  { 130 was the Delphi offset; the GL glyph box is about 4 % taller than the
    raster one, so the 40 pt descender reached into the 14 pt line.  140 keeps
    a visible gap and still sits inside the 176 px band. }
  D.DrawText(Subtitle, 14, RectV2(54, 140, W - 340, 170),
    C(0.70, 0.78, 0.86, 1.0), False);
  SceneText := Format('SCENE %s', [Code]);
  D.DrawText(SceneText, 11, RectV2(W - 300, 42, W - 54, 62), MutedColor, False);
  { The Delphi original printed "LIVE FMX CANVAS" here; this port presents the
    page through Z.DrawEngine.LCL.OpenGL, so the caption has to say OpenGL. }
  D.DrawText(CanvasLabel, 11, RectV2(W - 300, 62, W - 54, 82),
    AccentColor, True);

  D.FillBox(RectV2(0, H - 78, W, H), C(0.015, 0.025, 0.040, 0.72));
  D.DrawLine(Vec2(54, H - 78), Vec2(W - 54, H - 78),
    C(0.3, 0.5, 0.6, 0.35), 1);
  D.DrawText(Note, 10, RectV2(54, H - 58, W - 360, H - 22), MutedColor, False);
  D.DrawText(Format('%d x %d  /  %s', [Ctx.Width, Ctx.Height, 'LIVE FRAME']), 10,
    RectV2(W - 330, H - 58, W - 54, H - 22), MutedColor, False);
end;

procedure ReleaseEffectCaches;
begin
  FreeAndNil(FGridRaster);
end;

{ -------------------------------- row split -------------------------------- }

constructor TRowBlockThread.Create(const AFill: TRowFillMethod;
  ARowLo, ARowHi: Integer);
begin
  { CreateSuspended=True then Start: the fields must be set before the thread
    body can read them. }
  inherited Create(True);
  FreeOnTerminate := False;
  FFill := AFill;
  FRowLo := ARowLo;
  FRowHi := ARowHi;
  Start;
end;

procedure TRowBlockThread.Execute;
begin
  FFill(FRowLo, FRowHi);
end;

procedure RunRowBlocks(const AFill: TRowFillMethod; ARowCount, ALanes: Integer);
var
  Blocks: array of TRowBlockThread;
  Lane, Lanes, PerLane, RowLo: Integer;
begin
  if (ARowCount <= 0) or not Assigned(AFill) then
      Exit;

  Lanes := ALanes;
  if Lanes < 1 then
      Lanes := 1;
  { Never create more blocks than rows: a 20 row field on 32 lanes would post
    empty jobs and pay thread creation for nothing. }
  if Lanes > ARowCount then
      Lanes := ARowCount;

  if Lanes = 1 then
    begin
      AFill(0, ARowCount - 1);
      Exit;
    end;

  PerLane := ARowCount div Lanes;
  SetLength(Blocks, Lanes);
  for Lane := 0 to Lanes - 1 do
    begin
      RowLo := Lane * PerLane;
      if Lane = Lanes - 1 then
          Blocks[Lane] := TRowBlockThread.Create(AFill, RowLo, ARowCount - 1)
      else
          Blocks[Lane] := TRowBlockThread.Create(AFill, RowLo, RowLo + PerLane - 1);
    end;
  { Join before returning: the caller hands the result to the draw engine. }
  for Lane := 0 to Lanes - 1 do
      Blocks[Lane].WaitFor;
  for Lane := 0 to Lanes - 1 do
      Blocks[Lane].Free;
end;

finalization
  ReleaseEffectCaches;

end.
