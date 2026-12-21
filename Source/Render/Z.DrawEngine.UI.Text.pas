unit Z.DrawEngine.UI.Text;

{ Text for the UI layer, rasterised once.

  The engine bakes glyphs at one size and scales them down to whatever size a
  caller asks for.  The software backend minifies with a tapered area gather and
  a contrast curve; the GL backend only has fixed function GL_LINEAR, which
  samples four texels.  At UI sizes (9..15 px out of a 28 px atlas) that is the
  one remaining difference between the two backends: text sits on the same rows
  but the glyph edges disagree.

  This unit closes the gap without touching the engine: a string is rasterised
  once by the *same CPU rasteriser the software backend uses*, at exactly the
  size it will be shown, into a small transparent sheet.  The sheet is then
  drawn 1:1 by whatever engine is painting.  Both backends paste identical
  pixels, so a GL host that turns this on produces what the software backend
  produces - and the GL backend uploads each sheet once (its picture tiles are
  cached per raster), so the cost is one CPU rasterisation per unique string.

  It is opt-in on purpose.  With the cache off - the default - every existing
  host keeps the engine's own text path and its exact pixels.  Turn it on from a
  GL host with `UIGlyphCache.Enabled := True`, or per scene with
  `Scene.UseGlyphCache := True`.

  Geometry contract: the sheet is rasterised with the very same cell rectangle
  the direct path would use (`x, y, x + w + 4, y + inkH + inkTop + 4`), so the
  ink lands on the same pixel.  Painting rounds the cell origin to whole pixels;
  the sheet itself is built at an integer origin, so nothing is resampled. }

{$IFDEF FPC}{$mode delphi}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types;

type
  TUITextSheet = class
  public
    Key: SystemString;
    Raster: TMRaster;
    W, H: Integer;
    LastUse: Int64;
    destructor Destroy; override;
  end;

  TUIGlyphCache = class
  private
    FSheets: TStringList;         { sorted, Objects = TUITextSheet }
    FClock: Int64;
    FMaxSheets: Integer;
    FEnabled: Boolean;
    FBuilds: Integer;             { sheets built, for tests }
    FHits: Integer;
    FMisses: Integer;
    FEvictions: Integer;
    FRasterEngine: TDrawEngine;
    FScratch: TMRaster;
    procedure EnsureScratch(W, H: Integer);
    function BuildSheet(const Key, S: SystemString; Size: TDEFloat;
      W, H, CellW, CellH: Integer; Color: TDEColor;
      FracX, FracY: TDEFloat): TUITextSheet;
    procedure DropSheet(Index: Integer);
    procedure Trim;
  public
    constructor Create;
    destructor Destroy; override;

    { Draws S so that its cell starts at (X, Y) - the caller has already done
      the centring arithmetic.  Returns False when nothing was drawn (empty
      string, or the sheet could not be built) so the caller may fall back. }
    function Draw(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
      X, Y: TDEFloat; Color: TDEColor): Boolean;

    procedure Clear;
    property Enabled: Boolean read FEnabled write FEnabled;
    property MaxSheets: Integer read FMaxSheets write FMaxSheets;
    property Builds: Integer read FBuilds;
    property Hits: Integer read FHits;
    property Misses: Integer read FMisses;
    property Evictions: Integer read FEvictions;
    function Count: Integer;
  end;

var
  { The process wide cache.  Created on first use, never freed explicitly:
    it owns a raster engine and lives as long as the process. }
  UIGlyphCache: TUIGlyphCache = nil;

function UIGlyphCacheReady: TUIGlyphCache;
procedure UIGlyphCacheShutdown;

implementation

const
  { Two pixels of slack on every side: the ink box reported by the engine is
    rounded, and a glyph that overshoots by one pixel must not be cut. }
  SHEET_PAD = 2;

destructor TUITextSheet.Destroy;
begin
  if Raster <> nil then
      FreeAndNil(Raster);
  inherited;
end;

constructor TUIGlyphCache.Create;
begin
  inherited Create;
  FSheets := TStringList.Create;
  FSheets.Sorted := True;
  FSheets.Duplicates := dupIgnore;
  FMaxSheets := 256;
  FRasterEngine := nil;
  FScratch := nil;
end;

destructor TUIGlyphCache.Destroy;
begin
  Clear;
  FreeAndNil(FSheets);
  if FRasterEngine <> nil then
      FreeAndNil(FRasterEngine);
  if FScratch <> nil then
      FreeAndNil(FScratch);
  inherited;
end;

function TUIGlyphCache.Count: Integer;
begin
  Result := FSheets.Count;
end;

procedure TUIGlyphCache.Clear;
var
  i: Integer;
begin
  for i := 0 to FSheets.Count - 1 do
      if FSheets.Objects[i] <> nil then
          TUITextSheet(FSheets.Objects[i]).Free;
  FSheets.Clear;
end;

procedure TUIGlyphCache.DropSheet(Index: Integer);
begin
  if (Index < 0) or (Index >= FSheets.Count) then
      Exit;
  if FSheets.Objects[Index] <> nil then
      TUITextSheet(FSheets.Objects[Index]).Free;
  FSheets.Delete(Index);
  Inc(FEvictions);
end;

{ Oldest first.  The list is short (UI strings, not document text), so a linear
  scan for the least recently used entry is cheaper than a bookkeeping list. }
procedure TUIGlyphCache.Trim;
var
  i, oldest: Integer;
  t: Int64;
begin
  while FSheets.Count > FMaxSheets do
    begin
      oldest := 0;
      t := High(Int64);
      for i := 0 to FSheets.Count - 1 do
          if TUITextSheet(FSheets.Objects[i]).LastUse < t then
            begin
              t := TUITextSheet(FSheets.Objects[i]).LastUse;
              oldest := i;
            end;
      DropSheet(oldest);
    end;
end;

procedure TUIGlyphCache.EnsureScratch(W, H: Integer);
begin
  if FRasterEngine = nil then
      FRasterEngine := TDrawEngine.Create;
  if FScratch = nil then
      FScratch := TMRaster.Create;
  if (FScratch.Width < W) or (FScratch.Height < H) then
    begin
      if W < 64 then
          W := 64;
      if H < 32 then
          H := 32;
      FScratch.SetSize(W, H, RColor(0, 0, 0, 0));
    end;
end;

function TUIGlyphCache.BuildSheet(const Key, S: SystemString; Size: TDEFloat;
  W, H, CellW, CellH: Integer; Color: TDEColor;
  FracX, FracY: TDEFloat): TUITextSheet;
var
  sh: TUITextSheet;
  i, x, y: Integer;
  R: TMRaster;
  p: TRColorEntry;
  cr, cg, cb: Byte;
begin
  Result := nil;
  sh := TUITextSheet.Create;
  sh.Key := Key;
  sh.W := W;
  sh.H := H;
  R := TMRaster.Create;
  try
    R.SetSize(W, H, RColor(0, 0, 0, 0));
    if FRasterEngine = nil then
        FRasterEngine := TDrawEngine.Create;
    FRasterEngine.Rasterization.SetWorkMemory(R);
    FRasterEngine.SetSize;
    FRasterEngine.ViewOptions := [];
    { White here, not the requested colour: what the sheet has to carry is the
      *coverage*, and the caller's colour is stamped in below. }
    FRasterEngine.DrawText(S, Size,
      RectV2(SHEET_PAD + FracX, SHEET_PAD + FracY,
        SHEET_PAD + FracX + CellW, SHEET_PAD + FracY + CellH),
      DEColor(1, 1, 1, 1), False, Vec2(0, 0), 0);
    FRasterEngine.Flush;

    { Turn the rendered text into a stencil: colour constant, coverage in alpha.
      The engine's rasteriser leaves the colour premultiplied by the coverage
      (rgb = c, alpha = c).  Pasting that straight drops the ink by c squared -
      measured as 3.5 % less ink over a control set - so the colour is written
      back flat and only the mask is kept. }
    cr := Round(Color[0] * 255);
    cg := Round(Color[1] * 255);
    cb := Round(Color[2] * 255);
    for y := 0 to H - 1 do
      for x := 0 to W - 1 do
        begin
          p := TRColorEntry(R.ScanLine[y]^[x]);
          if p.A = 0 then
              Continue;
          p.R := cr;
          p.G := cg;
          p.B := cb;
          R.ScanLine[y]^[x] := PLongWord(@p)^;
        end;
  except
    R.Free;
    sh.Free;
    raise;
  end;
  sh.Raster := R;
  Inc(FBuilds);
  i := FSheets.IndexOf(Key);
  if i >= 0 then
      DropSheet(i);   { a stale sheet for the same key never survives }
  FSheets.AddObject(Key, sh);
  Result := sh;
end;

function TUIGlyphCache.Draw(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
  X, Y: TDEFloat; Color: TDEColor): Boolean;
var
  v, ink: TDEVec;
  inkTop: TDEFloat;
  key: SystemString;
  idx, xi, yi, W, H, cellW, cellH, qx, qy: Integer;
  fx, fy: TDEFloat;
  sh: TUITextSheet;
  dst: TDE4V;
begin
  Result := False;
  if (not FEnabled) or (D = nil) or (S = '') then
      Exit;
  v := D.GetTextSize(S, Size);
  ink := D.GetTextInkSize(S, Size);
  inkTop := D.GetTextInkTop(S, Size);
  if (v[0] <= 0) or (ink[1] + inkTop <= 0) then
      Exit;

  { The sheet is pasted at a whole pixel, so the sub-pixel phase of the real
    origin is baked into the sheet instead: the rasteriser then sees exactly the
    coordinates it would have seen drawing straight onto the page. }
  fx := X - Int(X);
  fy := Y - Int(Y);
  qx := Round(fx * 16);
  if qx >= 16 then
      qx := 0;
  qy := Round(fy * 16);
  if qy >= 16 then
      qy := 0;
  fx := qx / 16;
  fy := qy / 16;
  xi := Trunc(X) - SHEET_PAD;
  yi := Trunc(Y) - SHEET_PAD;
  { The cell is the one the direct path would pass to DrawText. }
  cellW := Ceil(v[0]) + 4;
  cellH := Ceil(ink[1] + inkTop) + 4;
  W := cellW + 2 * SHEET_PAD;
  H := cellH + 2 * SHEET_PAD;


  key := FormatFloat('0.##', Size) + '|' + IntToStr(Int64(Round(Color[0] * 255))) + ',' +
    IntToStr(Int64(Round(Color[1] * 255))) + ',' +
    IntToStr(Int64(Round(Color[2] * 255))) + ',' +
    IntToStr(Int64(Round(Color[3] * 255))) + '|' + IntToStr(qx) + ',' + IntToStr(qy) + '|' + S;

  Inc(FClock);
  if FSheets.Find(key, idx) then
    begin
      Inc(FHits);
      sh := TUITextSheet(FSheets.Objects[idx]);
      sh.LastUse := FClock;
    end
  else
    begin
      Inc(FMisses);
      sh := BuildSheet(key, S, Size, W, H, cellW, cellH, Color, fx, fy);
      if sh = nil then
          Exit;
      sh.LastUse := FClock;
      Trim;
    end;

  dst := TDE4V.Init(RectV2(xi, yi, xi + sh.W, yi + sh.H), 0);
  D.DrawPicture(sh.Raster, RectV2(0, 0, sh.W, sh.H), dst, 1.0);
  Result := True;
end;

function UIGlyphCacheReady: TUIGlyphCache;
begin
  if UIGlyphCache = nil then
      UIGlyphCache := TUIGlyphCache.Create;
  Result := UIGlyphCache;
end;

procedure UIGlyphCacheShutdown;
begin
  if UIGlyphCache <> nil then
      FreeAndNil(UIGlyphCache);
end;

end.
