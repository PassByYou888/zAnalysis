unit ZUIDemo.GDIText;

{
  A GDI text backend for the Z UI layer, for Windows hosts.

  Why it exists
  -------------
  The engine draws text from a baked glyph atlas (LittleFont) keyed by code
  unit.  Two consequences bit the demo pages:

    1. No CJK.  Chinese cannot be drawn at all - the atlas has no glyph and no
       font fallback, so an edit field that accepts Chinese shows nothing.
    2. Edges that answer to the backend.  The atlas is baked at one size and
       sampled differently by GL_LINEAR and by the CPU rasteriser, so the same
       label is one pixel wider on GL.

  This unit hands the layer a real Windows text rasteriser instead: GDI with
  ClearType off (grayscale AA), the system UI font with full fallback, one
  raster per unique (string, size, colour), pasted as a picture.  Both backends
  then paste identical pixels, and Chinese works because the font has it.

  Contract (see IUITextRenderer in Z.DrawEngine.UI.Types)
  ------------------------------------------------------
  Measure returns advance width, ink height and the distance from the drawing
  origin down to the ink top.  Draw paints so that the ink top lands on (X, Y).
  Both use font metrics, not per-string ink, so vertical centring does not jump
  when a row's text changes.

  Install it from a host:

      UITextRenderer := TGDITextRenderer.Create('Microsoft YaHei UI');
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Windows, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types;

type
  { A string keyed table with byte exact keys, used for the glyph sheets.

    Why not TStringList.Find: it compares through the locale collation of the
    OS, and on this machine a collation call that involves a non-ASCII string
    fails with ERROR_INVALID_HANDLE.  That turned a cache lookup into an
    EOSError in the middle of a layout pass: 330 died on the first lookup that
    compared "16|FILE" against a cached "16|Hgjpq中1".  A text cache must not
    consult collation at all - identical keys are identical bytes - and open
    addressing makes the lookup one hash instead of a binary search over
    strings. }

  TUITextTable = class
  private
    type
      TSlot = record
        Key: string;      { '' marks a free slot; no real key is empty }
        Hash: Cardinal;
        Value: TObject;
      end;
  private
    FSlots: array of TSlot;
    FCount: Integer;
    procedure Rehash(ACapacity: Integer);
  public
    constructor Create(ACapacity: Integer = 64);
    function Find(const Key: string; out Value: TObject): Boolean;
    function Add(const Key: string; Value: TObject): Boolean;
    { Removes the entry in a slot the caller reached by iterating slots.  The
      value is not freed: the owner knows its type. }
    function RemoveSlot(Index: Integer): Boolean;
    function SlotCount: Integer;
    function SlotKey(Index: Integer): string;
    function SlotValue(Index: Integer): TObject;
    procedure Clear;
    property Count: Integer read FCount;
  end;

  { A measured box: what one face makes of one string.  Three integers, and a
    class only because TUITextTable stores TObject. }
  TMeasureBox = class
    W, H, T: Integer;
  end;

  TGDITextRenderer = class(TInterfacedObject, IUITextRenderer)
  private
    type
      TSheet = class
        Raster: TMRaster;
        W, H, Pad: Integer;
        { How far the ink starts below the cell top.  The sheet carries it
          because Draw needs it for every paste, and a cache hit has no other
          source: reading a local that only the miss path filled put every
          repeated caption a few pixels high, by whatever the stack still held. }
        InkTop: Integer;
        LastUse: Int64;
        destructor Destroy; override;
      end;
  private
    FFontName: string;
    FClock: Int64;
    FMaxSheets: Integer;
    { Keyed 'px|r,g,b,a|text' -> TSheet. }
    FSheets: TUITextTable;
    { Keyed 'px|text' -> TMeasureBox.  Every caption in every window asks for
      the same measurement on every frame (fit to box, then draw), and a GDI
      GetTextExtentPoint32 round trip per ask is the single most repeated call
      in a frame.  Measuring is a pure function of face and string, so one
      table is correct for the life of the renderer. }
    FMeasures: TUITextTable;
    FMeasureCount: Integer;
    type
      TFace = record
        Px: Integer;
        H: HFONT;
      end;
    var
    FFaces: array of TFace;        { one GDI face per pixel size, linear scan }
    FBuilds, FHits, FMisses, FEvictions: Integer;
    FDC: HDC;
    FBitmap: HBITMAP;
    FOldBitmap: HGDIOBJ;
    procedure EnsureDC;
    procedure ResetDC;
    function FontFor(Size: TDEFloat): HFONT;
    procedure TextMetrics(const S: string; Size: TDEFloat;
      out W, InkH, InkTop: Integer);
    function Build(const Key, S: string; Size: TDEFloat; W, InkH, InkTop: Integer;
      Color: TDEColor): TSheet;
    procedure DropSheet(Index: Integer);
    procedure Trim;
    { Cached width/ink for (Size, S); fills the outs and returns False only when
      the string cannot be measured at all. }
    function MeasureCached(const S: string; Size: TDEFloat;
      out W, InkH, InkTop: Integer): Boolean;
  public
    constructor Create(const AFontName: string = '');
    destructor Destroy; override;

    { IUITextRenderer }
    function Measure(const S: string; Size: TDEFloat;
      out W, InkH, InkTop: TDEFloat): Boolean;
    function Draw(D: TDrawEngine; const S: string; Size: TDEFloat;
      X, Y: TDEFloat; Color: TDEColor): Boolean;

    { Diagnostics: what the cache did, and how many faces are open. }
    property Builds: Integer read FBuilds;
    property Hits: Integer read FHits;
    property Misses: Integer read FMisses;
    property Evictions: Integer read FEvictions;
    property FontName: string read FFontName;
    function SheetCount: Integer;
    procedure Clear;
  end;

{ The system UI face that has both Latin and CJK, in order of preference.
  Returns the first one installed, or 'Tahoma' - always present. }
function DefaultUIFont: string;

implementation

const
  { Slack around the glyph box; kept in the sheet, never in the layout. }
  SHEET_PAD = 2;

var
  { Set the environment variable GDI_TEXT_LOG to a file path to trace failures.
    Silent by default: a text backend must not write into a demo's output. }
  GDI_TEXT_LOG: string = '';

procedure LogGDI(const Where, S: string; Size: TDEFloat; const Msg: string);
var
  f: TextFile;
begin
  if GDI_TEXT_LOG = '' then
      Exit;
  try
    AssignFile(f, GDI_TEXT_LOG);
    if FileExists(GDI_TEXT_LOG) then
        Append(f)
    else
        Rewrite(f);
    WriteLn(f, Format('%s size=%.1f "%s" -> %s', [Where, Size, S, Msg]));
    CloseFile(f);
  except
    { logging must never be the thing that fails }
  end;
end;

destructor TGDITextRenderer.TSheet.Destroy;
begin
  if Raster <> nil then
      FreeAndNil(Raster);
  inherited;
end;

function DefaultUIFont: string;
var
  i: Integer;
  cand: array[0..4] of string;
  lf: TLogFontW;
  f: HFONT;
  dc: HDC;
  old: HGDIOBJ;
begin
  cand[0] := 'Microsoft YaHei UI';
  cand[1] := 'Microsoft YaHei';
  cand[2] := 'Segoe UI';
  cand[3] := 'Microsoft Sans Serif';
  cand[4] := 'Tahoma';
  dc := CreateCompatibleDC(0);
  try
    for i := Low(cand) to High(cand) do
      begin
        FillChar(lf, SizeOf(lf), 0);
        lf.lfHeight := -14;
        lf.lfCharSet := DEFAULT_CHARSET;
        lstrcpynW(lf.lfFaceName, PWideChar(WideString(cand[i])), LF_FACESIZE);
        f := CreateFontIndirectW(lf);
        if f = 0 then
            Continue;
        { CreateFontIndirectW substitutes silently for a missing face, so the
          face that comes back is the test: ask the DC which face it selected.
          GetTextFace takes a DC, not a font handle - passing the handle is what
          made this always answer 'Tahoma' the first time. }
        old := SelectObject(dc, f);
        try
          FillChar(lf.lfFaceName, SizeOf(lf.lfFaceName), 0);
          if GetTextFaceW(dc, LF_FACESIZE, PWideChar(@lf.lfFaceName[0])) > 0 then
              if LowerCase(string(WideString(PWideChar(@lf.lfFaceName[0])))) =
                 LowerCase(cand[i]) then
                begin
                  SelectObject(dc, old);
                  DeleteObject(f);
                  Exit(cand[i]);
                end;
        finally
          SelectObject(dc, old);
        end;
        DeleteObject(f);
      end;
  finally
    DeleteDC(dc);
  end;
  Result := 'Tahoma';
end;

constructor TGDITextRenderer.Create(const AFontName: string);
begin
  inherited Create;
  if AFontName = '' then
      FFontName := DefaultUIFont
  else
      FFontName := AFontName;
  FSheets := TUITextTable.Create(256);
  FMeasures := TUITextTable.Create(512);
  FMeasureCount := 0;
  SetLength(FFaces, 0);
  FMaxSheets := 320;
  FDC := 0;
  FBitmap := 0;
  FOldBitmap := 0;
end;

destructor TGDITextRenderer.Destroy;
var
  i: Integer;
begin
  Clear;
  FreeAndNil(FSheets);
  FreeAndNil(FMeasures);
  if FDC <> 0 then
    begin
      if FOldBitmap <> 0 then
          SelectObject(FDC, FOldBitmap);
      if FBitmap <> 0 then
          DeleteObject(FBitmap);
      DeleteDC(FDC);
    end;
  for i := 0 to Length(FFaces) - 1 do
      if FFaces[i].H <> 0 then
          DeleteObject(FFaces[i].H);
  SetLength(FFaces, 0);
  inherited;
end;

procedure TGDITextRenderer.Clear;
var
  i: Integer;
begin
  for i := 0 to FSheets.SlotCount - 1 do
      if FSheets.SlotValue(i) <> nil then
          TSheet(FSheets.SlotValue(i)).Free;
  FSheets.Clear;
end;

function TGDITextRenderer.SheetCount: Integer;
begin
  Result := FSheets.Count;
end;

procedure TGDITextRenderer.EnsureDC;
var
  bmi: TBitmapInfo;
  bits: Pointer;
begin
  if FDC <> 0 then
      Exit;
  FDC := CreateCompatibleDC(0);
  FillChar(bmi, SizeOf(bmi), 0);
  bmi.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
  bmi.bmiHeader.biWidth := 8;
  bmi.bmiHeader.biHeight := -8;         { top down }
  bmi.bmiHeader.biPlanes := 1;
  bmi.bmiHeader.biBitCount := 32;
  bmi.bmiHeader.biCompression := BI_RGB;
  FBitmap := CreateDIBSection(FDC, bmi, DIB_RGB_COLORS, bits, 0, 0);
  if FBitmap <> 0 then
      FOldBitmap := SelectObject(FDC, FBitmap);
  SetBkMode(FDC, TRANSPARENT);
  SetTextColor(FDC, RGB(255, 255, 255));
end;

{ Throws the shared measuring DC away so the next call builds a fresh one.  Only
  used by the retry in TextMetrics: a DC whose bitmap was deleted somewhere else
  answers every call with a stale handle error. }
procedure TGDITextRenderer.ResetDC;
begin
  if FDC <> 0 then
    begin
      if FOldBitmap <> 0 then
          SelectObject(FDC, FOldBitmap);
      if FBitmap <> 0 then
          DeleteObject(FBitmap);
      DeleteDC(FDC);
    end;
  FDC := 0;
  FBitmap := 0;
  FOldBitmap := 0;
end;

function TGDITextRenderer.FontFor(Size: TDEFloat): HFONT;
var
  px, idx: Integer;
  lf: TLogFontW;
  f: HFONT;
begin
  px := Round(Size);
  if px < 6 then
      px := 6;
  for idx := 0 to Length(FFaces) - 1 do
      if FFaces[idx].Px = px then
          Exit(FFaces[idx].H);
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -px;                   { negative = character height }
  lf.lfWeight := FW_NORMAL;
  lf.lfCharSet := DEFAULT_CHARSET;
  lf.lfOutPrecision := OUT_TT_PRECIS;
  lf.lfQuality := ANTIALIASED_QUALITY;
  lf.lfPitchAndFamily := DEFAULT_PITCH or FF_DONTCARE;
  lstrcpynW(lf.lfFaceName, PWideChar(WideString(FFontName)), LF_FACESIZE);
  f := CreateFontIndirectW(lf);
  { A handful of sizes at most, so a linear append is cheaper than any index. }
  SetLength(FFaces, Length(FFaces) + 1);
  FFaces[High(FFaces)].Px := px;
  FFaces[High(FFaces)].H := f;
  Result := f;
end;

procedure TGDITextRenderer.TextMetrics(const S: string; Size: TDEFloat;
  out W, InkH, InkTop: Integer);
var
  f: HFONT;
  old: HGDIOBJ;
  sz: TSize;
  tm: TTextMetricW;
  u: UnicodeString;
  ok: Boolean;
  i, n, top, bottom: Integer;
  gm: TGlyphMetrics;
  mat: array[0..3] of LongInt;
begin
  W := 0;
  InkH := 0;
  InkTop := 0;
  u := UTF8Decode(S);
  if u = '' then
      Exit;
  EnsureDC;
  f := FontFor(Size);
  old := SelectObject(FDC, f);
  ok := GetTextExtentPoint32W(FDC, PWideChar(u), Length(u), sz) and
    GetTextMetricsW(FDC, @tm);
  if not ok then
    begin
      { A DC that lost its objects (the first measure of a fresh process can land
        before the shared bitmap exists) reports a stale handle; rebuild once and
        ask again before giving up. }
      LogGDI('metrics-retry', S, Size, 'GDI said no, rebuilding the DC');
      SelectObject(FDC, old);
      ResetDC;
      f := FontFor(Size);
      old := SelectObject(FDC, f);
      ok := GetTextExtentPoint32W(FDC, PWideChar(u), Length(u), sz) and
        GetTextMetricsW(FDC, @tm);
    end;
  if not ok then
    begin
      SelectObject(FDC, old);
      Exit;
    end;
  W := sz.cx;
  { Cell metrics first: they are always there, and a string of spaces has no
    ink at all.  Drawing is then aimed with the *ink* box below. }
  InkH := tm.tmAscent + tm.tmDescent;
  InkTop := tm.tmAscent;

  { The renderer contract (see IUITextRenderer) is the ink box, not the cell:
    InkTop is the distance from the cell top down to the first painted row and
    InkH is the painted height.  The old code reported ascent/descent, which
    put every label 10-15 px above its rectangle - invisible until this pass
    started clipping windows, and then it looked like broken clipping.
    GetGlyphOutline returns the black box of each glyph in baseline
    coordinates, so the union over the string is the exact ink box. }
  mat[0] := $10000;
  mat[1] := 0;
  mat[2] := 0;
  mat[3] := $10000;
  top := MaxInt;
  bottom := -MaxInt;
  for i := 0 to Length(u) - 1 do
    begin
      { One UTF-16 unit at a time: every CJK and Latin glyph is in the BMP, so
        this is exact for the text this layer draws.  A surrogate pair (an emoji)
        is measured as two halves, which unions to a slightly tall box - still
        inside the cell, so it never clips. }
      n := GetGlyphOutlineW(FDC, Word(u[i + 1]), GGO_METRICS, @gm, 0, nil, @mat);
      if n = Cardinal(GDI_ERROR) then
          Continue;
      if (gm.gmBlackBoxX = 0) and (gm.gmBlackBoxY = 0) then
          Continue;
      if tm.tmAscent - gm.gmptGlyphOrigin.Y < top then
          top := tm.tmAscent - gm.gmptGlyphOrigin.Y;
      if tm.tmAscent + gm.gmBlackBoxY - gm.gmptGlyphOrigin.Y > bottom then
          bottom := tm.tmAscent + gm.gmBlackBoxY - gm.gmptGlyphOrigin.Y;
    end;
  SelectObject(FDC, old);
  if (bottom > top) and (top >= 0) and (bottom <= tm.tmAscent + tm.tmDescent) then
    begin
      InkTop := top;
      InkH := bottom - top;
    end;
end;

function TGDITextRenderer.MeasureCached(const S: string; Size: TDEFloat;
  out W, InkH, InkTop: Integer): Boolean;
var
  key: string;
  o: TObject;
  box: TMeasureBox;
begin
  W := 0;
  InkH := 0;
  InkTop := 0;
  if S = '' then
      Exit(False);
  key := IntToStr(Round(Size)) + '|' + S;
  if FMeasures.Find(key, o) then
    begin
      box := TMeasureBox(o);
      W := box.W;
      InkH := box.H;
      InkTop := box.T;
      Exit((W > 0) and (InkH > 0));
    end;

  TextMetrics(S, Size, W, InkH, InkTop);
  if (W <= 0) or (InkH <= 0) then
      Exit(False);

  { The table is a cache, not a ledger: a page that streams new text (a log, a
    ticker) must not grow it without end. }
  if FMeasureCount > 4096 then
    begin
      FMeasures.Clear;
      FMeasureCount := 0;
    end;
  box := TMeasureBox.Create;
  box.W := W;
  box.H := InkH;
  box.T := InkTop;
  FMeasures.Add(key, box);
  Inc(FMeasureCount);
  Result := True;
end;

function TGDITextRenderer.Measure(const S: string; Size: TDEFloat;
  out W, InkH, InkTop: TDEFloat): Boolean;
var
  w0, h0, t0: Integer;
begin
  Result := False;
  W := 0;
  InkH := 0;
  InkTop := 0;
  if not MeasureCached(S, Size, w0, h0, t0) then
      Exit;
  Result := True;
  W := w0;
  InkH := h0;
  InkTop := t0;
end;

function TGDITextRenderer.Build(const Key, S: string; Size: TDEFloat;
  W, InkH, InkTop: Integer; Color: TDEColor): TSheet;
var
  sh: TSheet;
  R: TMRaster;
  f: HFONT;
  old: HGDIOBJ;
  u: UnicodeString;
  x, y, sw, shh: Integer;
  p: TRColorEntry;
  cr, cg, cb: Byte;
  bits: Pointer;
  bmi: TBitmapInfo;
  memDC: HDC;
  bmp, oldBmp: HBITMAP;
  row: PRGBQuad;
  cov: Integer;
begin
  sh := TSheet.Create;
  sh.W := W + 2 * SHEET_PAD;
  sh.H := InkH + 2 * SHEET_PAD;
  sh.Pad := SHEET_PAD;
  sh.InkTop := InkTop;
  R := TMRaster.Create;
  try
    R.SetSize(sh.W, sh.H, RColor(0, 0, 0, 0));
    EnsureDC;

    { Draw into a private DIB: a shared 8x8 section cannot be resized, and
      recreating it per string would serialise every frame. }
    memDC := CreateCompatibleDC(FDC);
    FillChar(bmi, SizeOf(bmi), 0);
    bmi.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
    bmi.bmiHeader.biWidth := sh.W;
    bmi.bmiHeader.biHeight := -sh.H;
    bmi.bmiHeader.biPlanes := 1;
    bmi.bmiHeader.biBitCount := 32;
    bmi.bmiHeader.biCompression := BI_RGB;
    bmp := CreateDIBSection(memDC, bmi, DIB_RGB_COLORS, bits, 0, 0);
    if (bmp = 0) or (bits = nil) then
      begin
        LogGDI('build', S, Size, 'CreateDIBSection failed');
        if bmp <> 0 then
            DeleteObject(bmp);
        DeleteDC(memDC);
        FreeAndNil(R);
        sh.Free;
        Exit(nil);
      end;
    oldBmp := SelectObject(memDC, bmp);
    FillChar(bits^, sh.W * sh.H * 4, 0);
    SetBkMode(memDC, TRANSPARENT);
    SetTextColor(memDC, RGB(255, 255, 255));

    f := FontFor(Size);
    old := SelectObject(memDC, f);
    u := UTF8Decode(S);
    { Place the cell so that the first *painted* row lands on SHEET_PAD: the
      sheet holds the ink box, and InkTop is exactly how far the ink starts
      below the cell top (TextOut takes the cell top, not the ink top). }
    TextOutW(memDC, SHEET_PAD, SHEET_PAD - InkTop, PWideChar(u), Length(u));
    SelectObject(memDC, old);
    GdiFlush;

    cr := Round(Color[0] * 255);
    cg := Round(Color[1] * 255);
    cb := Round(Color[2] * 255);
    for y := 0 to sh.H - 1 do
      begin
        row := PRGBQuad(PByte(bits) + PtrUInt(y * sh.W * 4));
        for x := 0 to sh.W - 1 do
          begin
            cov := row[x].rgbRed;
            if cov = 0 then
                Continue;
            { Flat colour, coverage in alpha: the engine's picture path expects
              straight (not premultiplied) colour, the same convention the glyph
              cache uses. }
            p := TRColorEntry(R.ScanLine[y]^[x]);
            p.R := cr;
            p.G := cg;
            p.B := cb;
            p.A := cov;
            R.ScanLine[y]^[x] := PLongWord(@p)^;
          end;
      end;

    SelectObject(memDC, oldBmp);
    DeleteObject(bmp);
    DeleteDC(memDC);
  except
    R.Free;
    sh.Free;
    raise;
  end;
  sh.Raster := R;
  Inc(FBuilds);
  { Build only runs on a miss, so a duplicate cannot happen; if it ever does,
    keep the sheet already in the table and drop this one rather than leak it. }
  if not FSheets.Add(Key, sh) then
    begin
      sh.Free;
      Result := nil;
      Exit;
    end;
  Result := sh;
end;

procedure TGDITextRenderer.DropSheet(Index: Integer);
begin
  if (Index < 0) or (Index >= FSheets.SlotCount) then
      Exit;
  if FSheets.SlotValue(Index) <> nil then
      TSheet(FSheets.SlotValue(Index)).Free;
  if FSheets.RemoveSlot(Index) then
      Inc(FEvictions);
end;

procedure TGDITextRenderer.Trim;
var
  i, oldest: Integer;
  t: Int64;
begin
  while FSheets.Count > FMaxSheets do
    begin
      oldest := -1;
      t := High(Int64);
      for i := 0 to FSheets.SlotCount - 1 do
          if FSheets.SlotValue(i) <> nil then
            if TSheet(FSheets.SlotValue(i)).LastUse < t then
              begin
                t := TSheet(FSheets.SlotValue(i)).LastUse;
                oldest := i;
              end;
      { Refusing to spin beats hanging a frame. }
      if oldest < 0 then
          Exit;
      DropSheet(oldest);
    end;
end;

function TGDITextRenderer.Draw(D: TDrawEngine; const S: string; Size: TDEFloat;
  X, Y: TDEFloat; Color: TDEColor): Boolean;
var
  w0, h0, t0, xi, yi: Integer;
  key: string;
  sh: TSheet;
  o: TObject;
  dst: TDE4V;
begin
  Result := False;
  if (D = nil) or (S = '') then
      Exit;
  key := IntToStr(Round(Size)) + '|' +
    IntToStr(Round(Color[0] * 255)) + ',' + IntToStr(Round(Color[1] * 255)) + ',' +
    IntToStr(Round(Color[2] * 255)) + ',' + IntToStr(Round(Color[3] * 255)) + '|' + S;

  Inc(FClock);
  if FSheets.Find(key, o) then
    begin
      { The cell already carries its own width and ink offset: measuring again
        on a cache hit was one GDI round trip per caption per frame. }
      Inc(FHits);
      sh := TSheet(o);
      sh.LastUse := FClock;
    end
  else
    begin
      Inc(FMisses);
      { The sheet needs the same three numbers the layout used: width, painted
        height and the ink offset inside the cell. }
      if not MeasureCached(S, Size, w0, h0, t0) then
          Exit;
      sh := Build(key, S, Size, w0, h0, t0, Color);
      if sh = nil then
          Exit;
      sh.LastUse := FClock;
      Trim;
    end;

  { Whole pixel paste: a sheet sampled at a fractional origin would blur, and
    the layer's own layout is integral anyway.

    Y is the *cell* top, the same origin TextOut takes: the layer computes it as
    "centre the ink box, then step up by InkTop".  The sheet, however, starts at
    the ink, so the ink offset has to be added back here - without it every
    caption sat exactly InkTop pixels too high (5 px on a 16 px face, which on a
    34 px button reads as text hugging the top edge). }
  { Round() is banker's rounding: 494.5 becomes 494, so a caption anchored on a
    half pixel landed half a pixel high every time.  Half up keeps the paste
    where the layout asked for it. }
  if X >= 0 then
      xi := Trunc(X + 0.5) - sh.Pad
  else
      xi := Round(X) - sh.Pad;
  if Y >= 0 then
      yi := Trunc(Y + 0.5) + sh.InkTop - sh.Pad
  else
      yi := Round(Y) + sh.InkTop - sh.Pad;
  dst := TDE4V.Init(RectV2(xi, yi, xi + sh.W, yi + sh.H), 0);
  D.DrawPicture(sh.Raster, RectV2(0, 0, sh.W, sh.H), dst, 1.0);
  Result := True;
end;

{ ------------------------------- TUITextTable ------------------------------ }

{ FNV-1a over the bytes of the key.  Any stable hash would do: keys are compared
  byte for byte, the hash only picks the slot. }
function UIHashKey(const S: string): Cardinal;
var
  i: Integer;
begin
  Result := 2166136261;
  for i := 1 to Length(S) do
    begin
      Result := Result xor Cardinal(Byte(S[i]));
      Result := Result * 16777619;
    end;
end;

{ Byte exact: no locale, no collation, no code page. }
function UISameKey(const A, B: string): Boolean;
begin
  Result := (Length(A) = Length(B)) and
    ((Length(A) = 0) or (CompareByte(A[1], B[1], Length(A)) = 0));
end;

constructor TUITextTable.Create(ACapacity: Integer);
var
  cap: Integer;
begin
  inherited Create;
  cap := 16;
  while cap < ACapacity do
      cap := cap * 2;
  SetLength(FSlots, cap);
  FCount := 0;
end;

{ Rebuilds the table at a new capacity.

  It builds a separate array and swaps it in.  The obvious version - keep a
  reference to the old array, SetLength the field, then copy - is not safe
  with a reference counted dynamic array: the two names can end up on the same
  buffer, and then the copy walks the array it is writing.  That is exactly
  what happened here: after one growth the table held 128 keys while the count
  said 81, every probe ran off the end and a lookup hung in a loop. }
procedure TUITextTable.Rehash(ACapacity: Integer);
var
  fresh: array of TSlot;
  i, k, n: Integer;
begin
  SetLength(fresh, ACapacity);
  n := 0;
  for i := 0 to Length(FSlots) - 1 do
      if FSlots[i].Key <> '' then
        begin
          k := Integer(FSlots[i].Hash) and (ACapacity - 1);
          while fresh[k].Key <> '' do
              k := (k + 1) and (ACapacity - 1);
          fresh[k] := FSlots[i];
          Inc(n);
        end;
  FSlots := fresh;
  FCount := n;
end;

function TUITextTable.Find(const Key: string; out Value: TObject): Boolean;
var
  h: Cardinal;
  i, guard: Integer;
begin
  Result := False;
  Value := nil;
  if (Key = '') or (FCount = 0) then
      Exit;
  h := UIHashKey(Key);
  i := Integer(h) and (Length(FSlots) - 1);
  guard := 0;
  while FSlots[i].Key <> '' do
    begin
      if (FSlots[i].Hash = h) and UISameKey(FSlots[i].Key, Key) then
        begin
          Value := FSlots[i].Value;
          Exit(True);
        end;
      i := (i + 1) and (Length(FSlots) - 1);
      Inc(guard);
      if guard > Length(FSlots) then
          Exit;
    end;
end;

function TUITextTable.Add(const Key: string; Value: TObject): Boolean;
var
  h: Cardinal;
  i, guard: Integer;
begin
  Result := False;
  if Key = '' then
      Exit;
  { At most three quarters full: linear probing degrades quickly past that. }
  if (FCount + 1) * 4 >= Length(FSlots) * 3 then
      Rehash(Length(FSlots) * 2);
  h := UIHashKey(Key);
  i := Integer(h) and (Length(FSlots) - 1);
  guard := 0;
  while FSlots[i].Key <> '' do
    begin
      if (FSlots[i].Hash = h) and UISameKey(FSlots[i].Key, Key) then
          Exit;
      i := (i + 1) and (Length(FSlots) - 1);
      Inc(guard);
      { Every slot holds a key although the load factor says otherwise: the
        table has lost sync.  Report it and refuse, because spinning here hangs
        a layout pass with no way to see why. }
      if guard > Length(FSlots) then
        begin
          LogGDI('table', Key, 0, 'no free slot cap=' + IntToStr(Length(FSlots)) +
            ' count=' + IntToStr(FCount) + ' i=' + IntToStr(i));
          Exit;
        end;
    end;
  FSlots[i].Key := Key;
  FSlots[i].Hash := h;
  FSlots[i].Value := Value;
  Inc(FCount);
  Result := True;
end;

function TUITextTable.RemoveSlot(Index: Integer): Boolean;
var
  j, k, cap: Integer;
  kk: string;
  hh: Cardinal;
  vv: TObject;
begin
  Result := False;
  if (Index < 0) or (Index >= Length(FSlots)) then
      Exit;
  if FSlots[Index].Key = '' then
      Exit;
  cap := Length(FSlots);
  FSlots[Index].Key := '';
  FSlots[Index].Value := nil;
  Dec(FCount);
  { A probe runs until a free slot, so a removal has to refill the following
    cluster or a later lookup would stop early and miss a live key. }
  j := (Index + 1) and (cap - 1);
  while FSlots[j].Key <> '' do
    begin
      kk := FSlots[j].Key;
      hh := FSlots[j].Hash;
      vv := FSlots[j].Value;
      FSlots[j].Key := '';
      FSlots[j].Value := nil;
      Dec(FCount);
      k := Integer(hh) and (cap - 1);
      while FSlots[k].Key <> '' do
          k := (k + 1) and (cap - 1);
      FSlots[k].Key := kk;
      FSlots[k].Hash := hh;
      FSlots[k].Value := vv;
      Inc(FCount);
      j := (j + 1) and (cap - 1);
    end;
  Result := True;
end;

{ Occupied slots, counted by walking them.  FCount is the bookkeeping number;
  when the two disagree the table has lost sync and a probe can run off the
  end, so a caller that has to explain a hang reports both. }
function TUITextTable.SlotCount: Integer;
begin
  Result := Length(FSlots);
end;

function TUITextTable.SlotKey(Index: Integer): string;
begin
  if (Index >= 0) and (Index < Length(FSlots)) then
      Result := FSlots[Index].Key
  else
      Result := '';
end;

function TUITextTable.SlotValue(Index: Integer): TObject;
begin
  if (Index >= 0) and (Index < Length(FSlots)) then
      Result := FSlots[Index].Value
  else
      Result := nil;
end;

procedure TUITextTable.Clear;
var
  i: Integer;
begin
  for i := 0 to Length(FSlots) - 1 do
    begin
      FSlots[i].Key := '';
      FSlots[i].Value := nil;
      FSlots[i].Hash := 0;
    end;
  FCount := 0;
end;

initialization
  GDI_TEXT_LOG := SysUtils.GetEnvironmentVariable('GDI_TEXT_LOG');

end.
