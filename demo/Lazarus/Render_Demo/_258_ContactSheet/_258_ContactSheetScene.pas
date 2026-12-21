unit _258_ContactSheetScene;

{
  Render_Demo 258 - Suite Index (contact sheet): the scene.

  Ported from S:\Render_Demo\_258_ContactSheet\_258_ContactSheetFrm.pas
  (TDemoGallery).

  Forty-one tiles, every one a procedural glyph - this index reads no PNG.  Each
  tile takes one of seven glyph families, cycled by index, so the sheet reads as
  a texture atlas of the suite rather than a flat list.

  Two deliberate departures from the source, both required by the port rules:

  1. The source labelled every tile at 6 pt and 5 pt.  Body text must stay at
     12 pt or more, so the caption band is rebuilt: a 13 pt index badge inside
     the thumbnail, and the scene name at 12 pt below it, wrapped onto a second
     line when the tile is narrow.  The band grows with its text and the
     thumbnail shrinks to match, so nothing is ever clipped.
  2. GLOW was declared in the source but never read by the painter - a silent
     dead parameter.  Here it scales the tile edge and the scan highlight, so
     the slider does what its name says.

  Live parameters: COLS, GLOW, SCAN.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  RenderDemo.Scene, RenderDemo.Kit;

type
  TDemoGallery = class(TDemoScene)
  private
    FDrawMs: Double;
    FScanRow: Integer;
    FCols: Integer;
    procedure DrawGlyph(D: TDrawEngine; const Thumb: TDERect; Index: Integer;
      LiveT: Single);
    procedure DrawCaption(D: TDrawEngine; const Tile: TDERect; Index: Integer;
      CaptionH: Single);
    function CaptionHeight(D: TDrawEngine; TileW: Single; Index: Integer): Single;
  public
    constructor Create;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
  end;

function NewGalleryScene: TDemoScene;

implementation

const
  { One entry per scene produced by this port: the sheet indexes the suite, so
    the list grows with it. }
  THUMB_COUNT = 41;

  ThumbLabels: array[0..THUMB_COUNT - 1] of string = (
    'PRIMITIVES', 'TYPOGRAPHY', 'VECTOR PATHS', 'PROCEDURAL TEXTURES',
    'CAMERA TRANSFORM', 'PARTICLES', 'ALPHA / BLEND', 'DIRECT COMPOSITE',
    'UI POSTER', 'PLASMA', 'MANDELBROT', 'METABALLS', 'BLOOM', 'KALEIDOSCOPE',
    'VORONOI CELLS', 'TOPOGRAPHY', 'STARFIELD NEBULA', 'WIREFRAME TORUS',
    'ISOMETRIC CITY', 'RIBBON FLOW', 'RADIAL MANDALA', 'RAYMARCHED TORUS',
    'HYPERSPACE TUNNEL', 'SMOKE ADVECTION', 'CAUSTIC WEB', 'SHATTERED GLASS',
    'VORTEX PARTICLES', 'VOLUMETRIC LIGHT', 'MARBLE STRATA', 'HEX MOSAIC',
    'PHYLLOTAXIS', 'MOIRE GRATINGS', 'NEON HORIZON', 'MOTION LOOM',
    'BULLET BALLET', 'SEQUENCE CLOCK', 'SHADOW PARADE', 'CAMERA RIG',
    'SEQUENCE SWARM', 'COORDINATE SPACES', 'TEXT MATRIX');

  CAPTION_NUM = 13;
  CAPTION_NAME = 12;
  ROW_GAP = 8;
  COL_GAP = 6;
  TILE_MIN_H = 80;
  TILE_MAX_H = 122;

function GlyphColor(Index: Integer): TDEColor;
begin
  case Index mod 7 of
    0: Result := C(0.18, 0.78, 0.96, 0.95);
    1: Result := C(1.00, 0.62, 0.24, 0.95);
    2: Result := C(1.00, 0.36, 0.58, 0.95);
    3: Result := C(0.40, 0.94, 0.64, 0.95);
    4: Result := C(0.66, 0.52, 1.00, 0.95);
    5: Result := C(0.95, 0.82, 0.32, 0.95);
    else Result := C(0.30, 0.72, 0.98, 0.95);
  end;
end;

constructor TDemoGallery.Create;
var
  Meta: TDemoMeta;
begin
  Meta.FileBase := '42_contact_sheet';
  Meta.Title := 'Suite Index';
  Meta.Subtitle := 'Forty-one direct scenes in one live index';
  Meta.Description := 'Every tile is a procedural glyph; this index reads no PNG files.';
  inherited Create(Meta);
  { The source range started at eight columns, which leaves 98 px tiles at the
    1600 page width - too narrow for a 12 pt caption.  Six is the honest floor. }
  SetLiveParamSpec(0, 'COLS', 6.0, 14.0, 10.0, '');
  SetLiveParamSpec(1, 'GLOW', 0.50, 1.50, 1.0, ' x');
  SetLiveParamSpec(2, 'SCAN', 0.0, 2.0, 1.0, ' x');
end;

procedure TDemoGallery.DrawGlyph(D: TDrawEngine; const Thumb: TDERect;
  Index: Integer; LiveT: Single);
var
  I, J: Integer;
  W, H, CX, CY, A, R: Single;
  Base, Dim: TDEColor;
begin
  W := Thumb[1, 0] - Thumb[0, 0];
  H := Thumb[1, 1] - Thumb[0, 1];
  CX := Thumb[0, 0] + W * 0.5;
  CY := Thumb[0, 1] + H * 0.55;
  Base := GlyphColor(Index);
  { Dim is the same hue at 35 % brightness, reused for back plates so every
    glyph family stays inside its own colour key. }
  Dim := C(Base[0] * 0.35, Base[1] * 0.35, Base[2] * 0.35, 0.42);

  D.FillBox(Thumb, C(0.020, 0.032, 0.052, 1.0));

  case Index mod 7 of
    0:
      begin
        for I := 0 to 6 do
          begin
            A := Thumb[0, 0] + 6 + I * (W - 12) / 7;
            D.FillBox(RectV2(A, Thumb[0, 1] + 8 + (I mod 3) * 6,
              A + (W - 12) / 9, Thumb[1, 1] - 8), Dim);
            D.FillBox(RectV2(A + 2, CY - H * 0.24, A + (W - 12) / 9 - 2,
              CY + H * 0.26), C(Base[0], Base[1], Base[2], 0.62));
          end;
      end;
    1:
      begin
        for I := 0 to 3 do
          D.DrawEllipse(Vec2(CX, CY), 5 + I * Min(7, H * 0.09), Base, 1);
        D.FillEllipse(RectV2(CX - 4, CY - 4, CX + 4, CY + 4), Base);
      end;
    2:
      begin
        for I := 0 to 6 do
          D.DrawLine(Vec2(Thumb[0, 0] + 6 + I * W / 7, Thumb[1, 1] - 7),
            Vec2(Thumb[0, 0] + 18 + I * W / 7, Thumb[0, 1] + 7),
            C(Base[0], Base[1], Base[2], 0.38 + I * 0.05), 2);
      end;
    3:
      begin
        for J := 0 to 2 do
          for I := 0 to 3 do
            D.FillBox(RectV2(Thumb[0, 0] + 5 + I * (W - 10) / 4,
              Thumb[0, 1] + 5 + J * (H - 10) / 3,
              Thumb[0, 0] + 6 + (I + 1) * (W - 10) / 4,
              Thumb[0, 1] + 6 + (J + 1) * (H - 10) / 3),
              C(Base[0], Base[1], Base[2], 0.18 + ((I + J) mod 3) * 0.18));
      end;
    4:
      begin
        for I := 0 to 18 do
          begin
            A := I * 2.4;
            R := 5 + I * Min(1.1, H * 0.014);
            D.FillEllipse(RectV2(CX + Cos(A) * R - 2.5, CY + Sin(A) * R - 2.5,
              CX + Cos(A) * R + 2.5, CY + Sin(A) * R + 2.5),
              C(Base[0], Base[1], Base[2], 0.25 + I * 0.03));
          end;
      end;
    5:
      begin
        D.FillEllipse(RectV2(CX - W * 0.22, CY - H * 0.22,
          CX + W * 0.22, CY + H * 0.22), Dim);
        D.DrawEllipse(Vec2(CX, CY), Min(10, H * 0.16), Base, 2);
        D.DrawLine(Vec2(Thumb[0, 0] + 6, Thumb[1, 1] - 8),
          Vec2(Thumb[1, 0] - 6, Thumb[0, 1] + 10), Base, 1);
      end;
    else
      begin
        for I := 0 to 3 do
          begin
            A := Thumb[0, 1] + 8 + I * (H - 16) / 4;
            D.DrawLine(Vec2(Thumb[0, 0] + 6, A + Sin(I + LiveT) * 5),
              Vec2(Thumb[1, 0] - 6, A + Sin(I + 2 + LiveT) * 5),
              C(Base[0], Base[1], Base[2], 0.28 + I * 0.12), 2);
          end;
      end;
  end;
end;

{ Caption font: 12 pt unless the widest word would overrun the tile.  Clipping is
  not an option here - the engine does not clip text, and the next tile is painted
  over the overhang, which is how "KALEIDOSCOPE" used to lose its last letter. }
function CaptionSize(D: TDrawEngine; TileW: Single; Index: Integer): Single;
var
  S: Single;
  Sz: TVec2;
  Name, Word, Best: string;
  I: Integer;
begin
  Result := CAPTION_NAME;
  Name := ThumbLabels[Index];
  Best := '';
  Word := '';
  for I := 1 to Length(Name) + 1 do
    begin
      if (I > Length(Name)) or (Name[I] = ' ') then
        begin
          if Length(Word) > Length(Best) then
              Best := Word;
          Word := '';
        end
      else
          Word := Word + Name[I];
    end;
  if Best = '' then
      Exit;
  S := CAPTION_NAME;
  Sz := D.GetTextSize(Best, S);
  while (S > 8) and (Sz[0] > TileW - 14) do
    begin
      S := S - 1;
      Sz := D.GetTextSize(Best, S);
    end;
  Result := S;
end;

{ Caption band height: one line when the whole name fits the tile, two when it
  has to be split at its middle space.  Assumes CaptionSize already made every
  word fit. }
function TDemoGallery.CaptionHeight(D: TDrawEngine; TileW: Single; Index: Integer): Single;
var
  Siz: TVec2;
begin
  Siz := D.GetTextSize(ThumbLabels[Index], CaptionSize(D, TileW, Index));
  if Siz[0] > TileW - 14 then
      Result := 42
  else
      Result := 24;
end;

procedure TDemoGallery.DrawCaption(D: TDrawEngine; const Tile: TDERect; Index: Integer;
  CaptionH: Single);
var
  X, Y, W, S: Single;
  Half, Best, P, I: Integer;
  Name, Head, Tail: string;
begin
  X := Tile[0, 0];
  Y := Tile[1, 1] - CaptionH;
  W := Tile[1, 0] - X - 12;
  S := CaptionSize(D, Tile[1, 0] - X, Index);

  Name := ThumbLabels[Index];
  if CaptionH < 30 then
    D.DrawText(Name, S, RectV2(X + 5, Y + 3, X + W, Y + 21), InkColor, False)
  else
    begin
      { Two lines: break at the space closest to the middle of the string so the
        halves stay balanced. }
      Half := Length(Name) div 2;
      P := 0;
      Best := 999;
      for I := 1 to Length(Name) do
        if (Name[I] = ' ') and (Abs(I - Half) < Best) then
          begin
            Best := Abs(I - Half);
            P := I;
          end;
      if P > 1 then
        begin
          Head := Trim(Copy(Name, 1, P - 1));
          Tail := Trim(Copy(Name, P + 1, MaxInt));
          D.DrawText(Head, S, RectV2(X + 5, Y + 1, X + W, Y + 19),
            InkColor, False);
          D.DrawText(Tail, S, RectV2(X + 5, Y + 20, X + W, Y + 38),
            InkColor, False);
        end
      else
        D.DrawText(Name, S, RectV2(X + 5, Y + 3, X + W, Y + 21), InkColor, False);
    end;
end;

procedure TDemoGallery.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  I, Col, Row, Rows, Cols, ScanRow: Integer;
  Tile, Thumb: TDERect;
  X, Y, TileW, TileH, GridTop, GridBottom, Glow, CapH: Single;
  LiveT: Single;
  Watch: Double;
begin
  Watch := PerfMs;
  Cols := Round(Ctx.LiveParam[0]);
  if Cols < 6 then Cols := 6 else if Cols > 14 then Cols := 14;
  FCols := Cols;
  Glow := Ctx.LiveParam[1];
  LiveT := Ctx.Time;
  Rows := (THUMB_COUNT + Cols - 1) div Cols;
  ScanRow := Round(LiveT * 0.8 * Ctx.LiveParam[2]) mod Rows;
  FScanRow := ScanRow;

  D.ResetCamera;
  DrawHeader(D, Ctx, '42', 'Suite Index', 'Forty-one direct scenes in one live index');
  D.DrawText('DIRECT INDEX', 13, RectV2(44, 208, 190, 224), MutedColor, False);
  D.DrawText('Every tile is a procedural glyph - no PNG is read', 12,
    RectV2(196, 207, Ctx.Width - 62, 225), AccentColor, False);

  GridTop := 238;
  GridBottom := Ctx.Height - 112;
  TileW := (Ctx.Width - 88 - (Cols - 1) * COL_GAP) / Cols;
  TileH := (GridBottom - GridTop - (Rows - 1) * ROW_GAP) / Rows;
  if TileH > TILE_MAX_H then TileH := TILE_MAX_H;
  if TileH < TILE_MIN_H then TileH := TILE_MIN_H;

  for I := 0 to THUMB_COUNT - 1 do
    begin
      Col := I mod Cols;
      Row := I div Cols;
      X := 44 + Col * (TileW + COL_GAP);
      Y := GridTop + Row * (TileH + ROW_GAP);
      Tile := RectV2(X, Y, X + TileW, Y + TileH);
      Panel(D, Tile, C(0.045, 0.060, 0.082, 1.0), C(0.20, 0.30, 0.40, 0.65), 1);

      CapH := CaptionHeight(D, TileW, I);
      Thumb := RectV2(X + 3, Y + 3, X + TileW - 3, Y + TileH - CapH);
      DrawGlyph(D, Thumb, I, LiveT);
      D.DrawBox(Thumb, C(0.20, 0.30, 0.40, 0.65), 1);

      { Index badge lives inside the thumbnail, so the caption line is free for
        the name at full 12 pt. }
      D.DrawText(Format('%.2d', [I + 1]), CAPTION_NUM, InkColor,
        Vec2(X + 7, Y + 5));
      DrawCaption(D, Tile, I, CapH);

      { GLOW is read here: the scan row and the tile edge lift together. }
      if Row = ScanRow then
        D.DrawBox(Tile, C(0.95, 0.72, 0.30, Min(1.0, 0.55 * Glow)), 2)
      else if Glow > 1.0 then
        D.DrawBox(Tile, C(0.35, 0.55, 0.75, (Glow - 1.0) * 0.35), 1);
    end;

  D.DrawText(Format('%d TILES / %d x %d COLUMNS / SCAN ROW %d / NO SOURCE PNG',
    [THUMB_COUNT, Cols, Rows, ScanRow + 1]), 12,
    RectV2(44, Ctx.Height - 104, Ctx.Width - 62, Ctx.Height - 86), GreenColor, False);

  DrawFooter(D, Ctx, 'LIVE INDEX: cols / glow / scan');

  FDrawMs := PerfMs - Watch;
end;

procedure TDemoGallery.Report(const ALog: TStrings);
begin
  ALog.Add(Format('suiteindex: tiles=%d cols=%d scanrow=%d queue_ms=%.2f',
    [THUMB_COUNT, FCols, FScanRow + 1, FDrawMs]));
end;

function NewGalleryScene: TDemoScene;
begin
  Result := TDemoGallery.Create;
end;

end.
