unit LearnDemo.Canvas;

{
  A thin drawing surface backed by Z.DrawEngine's software rasterizer.
  FPC/LCL port of S:\Industry_Demo\Common\LearnDemo.Canvas.pas.

  The design is unchanged: one surface owns exactly one TMRaster work buffer,
  every primitive goes through TDrawEngine instead of writing pixels directly,
  and the finished raster is handed to the window by the caller.

  What changed, and why:

    * NativeText / FontFace switch a real Windows GDI text path when the caller
      asks for it (the VCL build had the same bridge).  The DrawEngine font does
      rasterise CJK, but it quantises the requested size to its glyph atlas and
      grows the glyph box by about 12 percent, so a 10 px chart caption came out
      larger than the VCL build's and thin punctuation (U+3001, U+FF1A) was
      dropped.  With NativeText a label is measured and drawn by GDI at the
      exact pixel size, which is what the migrated scenes were laid out against.
      The engine path stays the default and the only path off Windows.

    * The FMX presenter was already dropped upstream; nothing here pulls a
      widgetset in, which is what lets this unit be shared by LCL forms and
      console probes alike.  The GDI bridge talks to the Win32 API directly for
      the same reason - no LCL Graphics unit, so a console probe that never sets
      NativeText still links and runs.

    * Direct Pixel writes are still supported as a compatibility bridge for
      thumbnail generation: any queued vector command is flushed first, so later
      flushes cannot paint over the already-written pixels in the wrong order.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Math, Classes,
  {$IFDEF MSWINDOWS} Windows, {$ENDIF}
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine;

type
  TLearnCanvas = class
  private
    FEngine: TDrawEngine;
    FRaster: TMRaster;
    FWidth, FHeight: Integer;
    FBackground: TRColor;
    FQueuedSinceFlush: Boolean;
    FDesignW, FDesignH: Integer;
    FScale: Double;
    FTextScale: Double;
    FOffX, FOffY: Double;
    FNativeText: Boolean;
    FFontFace: string;
    {$IFDEF MSWINDOWS}
    FGdiDC: HDC;
    FGdiBitmap: HBITMAP;
    FGdiOldBitmap: HBITMAP;
    FGdiBits: Pointer;
    FGdiW, FGdiH: Integer;
    FFontSize: array[0..15] of Integer;
    FFontHandle: array[0..15] of HFONT;
    FFontCount: Integer;
    function GdiFontFor(const PixelSize: Integer): HFONT;
    procedure GdiMeasure(const Text: string; const PixelSize: Integer;
      out W, H: Integer);
    procedure GdiDraw(const Text: string; const X, Y, PixelSize: Integer;
      const C: TRColor);
    procedure GdiRelease;
    {$ENDIF}
    function GetPixel(const X, Y: Integer): TRasterColor;
    procedure SetPixel(const X, Y: Integer; const Value: TRasterColor);
    function GetBoundsRectV2: TRectV2;
    function GetWidth: Integer;
    function GetHeight: Integer;
    procedure RecomputeViewport;
    function SX(const X: Double): Double;
    function SY(const Y: Double): Double;
    procedure CommitQueue;
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetSize(const W, H: Integer); overload;
    procedure SetSize(const W, H: Integer; const Bg: TRColor); overload;
    procedure FillRect(const X1, Y1, X2, Y2: Double; const C: TRColor);
    procedure LineF(const X1, Y1, X2, Y2: Double; const C: TRColor;
      const AntiAlias: Boolean = False);
    procedure DrawText(const Text: string; const X, Y: Double;
      const Size: Integer; const C: TRColor);
    { Same as DrawText but never crosses RightEdge: the size steps down first,
      then the tail is cut with an ellipsis.  Page headers use this so a long
      demo title cannot run into the "PAGE n / 5" tag on the right. }
    procedure DrawTextFit(const Text: string; const X, Y: Double;
      const Size: Integer; const RightEdge: Double; const C: TRColor);
    procedure DrawRaster(const Source: TMRaster; const SrcRect, DestRect: TRectV2;
      const Bilinear: Boolean = True; const Alpha: Single = 1.0);
    function TextSize(const Text: string; const Size: Integer): TVec2;
    procedure FillCircle(const Center: TVec2; const Radius: Double;
      const C: TRColor);
    procedure DrawCircle(const Center: TVec2; const Radius: Double;
      const C: TRColor);
    procedure Flush;
    procedure SaveToFile(const FileName: string);
    property Engine: TDrawEngine read FEngine;
    property Raster: TMRaster read FRaster;
    property BoundsRectV2: TRectV2 read GetBoundsRectV2;
    property Width: Integer read GetWidth;
    property Height: Integer read GetHeight;
    { Layout space. 0 means "same as the raster", i.e. no scaling. }
    property DesignWidth: Integer read FDesignW write FDesignW;
    property DesignHeight: Integer read FDesignH write FDesignH;
    property ScaleFactor: Double read FScale;
    { Extra multiplier for glyph sizes only.  Geometry keeps its design units,
      so a caller can enlarge the small technical labels without redoing the
      layout of the card they sit in.  Default 1 = unchanged. }
    property TextScale: Double read FTextScale write FTextScale;
    { Kept for source compatibility with the Delphi units; see the header. }
    property NativeText: Boolean read FNativeText write FNativeText;
    property FontFace: string read FFontFace write FFontFace;
    property Pixel[const X, Y: Integer]: TRasterColor read GetPixel write SetPixel;
  end;

function NewLearnCanvas: TLearnCanvas;

{ Spells a label in characters the bitmap font really has; see the body. }
function FontSafeText(const S: string): string;

implementation

{ The bitmap font the OpenGL engine draws with carries no cell for the arrows
  and arithmetic signs the migrated labels use, and a missing cell is measured
  as zero width and skipped - a lot label such as "changeover 90 min -> lot size"
  would lose its arrow and read as two numbers in a row.  The VCL build of these
  demos drew text through GDI, which had every glyph, so the same source printed
  fine there.  Here the missing symbols are spelled out in ASCII: same meaning,
  the measure and the draw both see the substituted text, and nothing is
  silently dropped. }
function FontSafeText(const S: string): string;
const
  From: array[0..9] of WideChar = (#$2192, #$00F7, #$00D7, #$00B7, #$00B0,
    #$00B1, #$2264, #$2265, #$2260, #$2022);
  To_: array[0..9] of string = ('->', '/', 'x', '.', 'o', '+/-', '<=', '>=',
    '!=', '*');
var
  I: Integer;
  Sym: string;
begin
  Result := S;
  for I := Low(From) to High(From) do
    begin
      { The needle has to be the UTF-8 encoding of the wide character, not the
        wide character cast to a one byte string: that cast drops every symbol
        above $7F to '?', Pos then never matches and the substitution silently
        does nothing.  Only ASCII comes out in To_, so the result stays pure
        ASCII and the bitmap font can measure it. }
      Sym := UTF8Encode(WideString(From[I]));
      if Pos(Sym, Result) > 0 then
          Result := StringReplace(Result, Sym, To_[I], [rfReplaceAll]);
    end;
end;

constructor TLearnCanvas.Create;
begin
  inherited Create;
  FEngine := TDrawEngine.Create;
  FEngine.ViewOptions := [];
  { fpc needs the empty argument list: NewRaster is a function, and a bare
    reference would assign the function pointer instead of calling it. }
  FRaster := NewRaster();
  FWidth := 0;
  FHeight := 0;
  FBackground := RColor(14, 18, 26);
  FQueuedSinceFlush := False;
  FDesignW := 0;
  FDesignH := 0;
  FScale := 1;
  FTextScale := 1;
  FOffX := 0;
  FOffY := 0;
  FNativeText := False;
  FFontFace := 'Microsoft YaHei UI';
  {$IFDEF MSWINDOWS}
  FGdiDC := 0;
  FGdiBitmap := 0;
  FGdiOldBitmap := 0;
  FGdiBits := nil;
  FGdiW := 0;
  FGdiH := 0;
  FFontCount := 0;
  {$ENDIF}
end;

destructor TLearnCanvas.Destroy;
begin
  {$IFDEF MSWINDOWS}
  GdiRelease;
  {$ENDIF}
  DisposeObject(FRaster);
  DisposeObject(FEngine);
  inherited;
end;

function NewLearnCanvas: TLearnCanvas;
begin
  Result := TLearnCanvas.Create;
end;

procedure TLearnCanvas.RecomputeViewport;
begin
  if (FDesignW > 0) and (FDesignH > 0) then
    begin
      FScale := Math.Min(FWidth / FDesignW, FHeight / FDesignH);
      if FScale <= 0 then
          FScale := 1;
      FOffX := (FWidth - FDesignW * FScale) * 0.5;
      FOffY := (FHeight - FDesignH * FScale) * 0.5;
    end
  else
    begin
      FScale := 1;
      FOffX := 0;
      FOffY := 0;
    end;
end;

function TLearnCanvas.SX(const X: Double): Double;
begin
  Result := FOffX + X * FScale;
end;

function TLearnCanvas.SY(const Y: Double): Double;
begin
  Result := FOffY + Y * FScale;
end;

procedure TLearnCanvas.CommitQueue;
begin
  if FQueuedSinceFlush then
    begin
      FEngine.Flush;
      FQueuedSinceFlush := False;
    end;
end;

procedure TLearnCanvas.SetSize(const W, H: Integer);
begin
  SetSize(W, H, FBackground);
end;

procedure TLearnCanvas.SetSize(const W, H: Integer; const Bg: TRColor);
begin
  { Scenes still call SetSize with their design size at the top of Build.  When
    the design space is active that call must not shrink the raster back:
    the real pixel buffer and the mapping are owned by the surface. }
  if (FDesignW > 0) and (FDesignH > 0) and (W = FDesignW) and (H = FDesignH)
    and (FWidth > 0) then
      Exit;
  FWidth := Max(1, W);
  FHeight := Max(1, H);
  FBackground := Bg;
  RecomputeViewport;
  FRaster.SetSize(FWidth, FHeight, Bg);
  FEngine.Rasterization.SetWorkMemory(FRaster);
  FEngine.SetSize;
  FEngine.ViewOptions := [];
  FEngine.FillBox(FEngine.ScreenRect, DEColor(Bg));
  FQueuedSinceFlush := True;
end;

function TLearnCanvas.GetWidth: Integer;
begin
  Result := FWidth;
end;

function TLearnCanvas.GetHeight: Integer;
begin
  Result := FHeight;
end;

function TLearnCanvas.GetBoundsRectV2: TRectV2;
begin
  Result := FRaster.BoundsRectV2;
end;

procedure TLearnCanvas.FillRect(const X1, Y1, X2, Y2: Double;
  const C: TRColor);
begin
  FEngine.FillBox(RectV2(SX(X1), SY(Y1), SX(X2), SY(Y2)), DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.LineF(const X1, Y1, X2, Y2: Double; const C: TRColor;
  const AntiAlias: Boolean);
begin
  FEngine.DrawLine(Vec2(SX(X1), SY(Y1)), Vec2(SX(X2), SY(Y2)), DEColor(C),
    Math.Max(1.0, FScale));
  FQueuedSinceFlush := True;
end;

{$IFDEF MSWINDOWS}
{ The GDI bridge.  It exists because the DrawEngine text path is not a text
  rasteriser at the requested size: it picks the closest cell of a fixed glyph
  atlas and scales it, which makes a 10 px caption about 12 percent taller than
  the VCL build's (that build drew through GDI) and drops glyphs the atlas has
  no cell for, such as U+3001 and U+FF1A.  Everything below is sizes in whole
  pixels, measured and painted by the same font handle, so the measure and the
  draw cannot disagree.

  The 1.12 factor on the font height is deliberate: the atlas glyph box is that
  much taller than its nominal size, and the migrated scenes were laid out
  against the atlas baseline, so the native font has to match the box, not the
  nominal size, or every caption would jump up by two pixels. }
function TLearnCanvas.GdiFontFor(const PixelSize: Integer): HFONT;
var
  LF: TLogFontW;
  Face: UnicodeString;
  I, Size: Integer;
begin
  Size := Max(6, PixelSize);
  for I := 0 to FFontCount - 1 do
    if FFontSize[I] = Size then
        Exit(FFontHandle[I]);
  FillChar(LF, SizeOf(LF), 0);
  LF.lfHeight := -Round(Size * 1.12);
  LF.lfWeight := FW_NORMAL;
  LF.lfCharSet := DEFAULT_CHARSET;
  LF.lfOutPrecision := OUT_TT_PRECIS;
  LF.lfClipPrecision := CLIP_DEFAULT_PRECIS;
  LF.lfQuality := ANTIALIASED_QUALITY;
  LF.lfPitchAndFamily := DEFAULT_PITCH or FF_DONTCARE;
  Face := UTF8Decode(FFontFace);
  if Face <> '' then
      Move(PWideChar(Face)^, LF.lfFaceName[0],
        Math.Min(Length(Face), LF_FACESIZE - 1) * SizeOf(WideChar));
  Result := CreateFontIndirectW(LF);
  if (Result <> 0) and (FFontCount <= High(FFontSize)) then
    begin
      FFontSize[FFontCount] := Size;
      FFontHandle[FFontCount] := Result;
      Inc(FFontCount);
    end;
end;

procedure TLearnCanvas.GdiRelease;
var
  I: Integer;
begin
  for I := 0 to FFontCount - 1 do
    if FFontHandle[I] <> 0 then
        DeleteObject(FFontHandle[I]);
  FFontCount := 0;
  if FGdiBitmap <> 0 then
    begin
      SelectObject(FGdiDC, FGdiOldBitmap);
      DeleteObject(FGdiBitmap);
      FGdiBitmap := 0;
    end;
  FGdiBits := nil;
  if FGdiDC <> 0 then
      DeleteDC(FGdiDC);
  FGdiDC := 0;
end;

procedure TLearnCanvas.GdiMeasure(const Text: string; const PixelSize: Integer;
  out W, H: Integer);
var
  U: UnicodeString;
  Sz: SIZE;
  OldFont: HGDIOBJ;
begin
  W := 0;
  H := 0;
  if Text = '' then
      Exit;
  if FGdiDC = 0 then
    begin
      FGdiDC := CreateCompatibleDC(0);
      if FGdiDC = 0 then
          Exit;
    end;
  U := UTF8Decode(Text);
  if U = '' then
      Exit;
  OldFont := SelectObject(FGdiDC, GdiFontFor(PixelSize));
  try
    if GetTextExtentPoint32W(FGdiDC, PWideChar(U), Length(U), Sz) then
      begin
        W := Sz.cx;
        H := Sz.cy;
      end;
  finally
    SelectObject(FGdiDC, OldFont);
  end;
end;

procedure TLearnCanvas.GdiDraw(const Text: string; const X, Y, PixelSize: Integer;
  const C: TRColor);
var
  U: UnicodeString;
  Sz: SIZE;
  NeedW, NeedH, XX, YY, A, I: Integer;
  OldFont: HGDIOBJ;
  P: PByteArray;
  BI: TBITMAPINFO;
  SrcB, SrcG, SrcR, DstB, DstG, DstR, Dst: Integer;
  OutColor: TRasterColor;
begin
  if Text = '' then
      Exit;
  if FGdiDC = 0 then
    begin
      FGdiDC := CreateCompatibleDC(0);
      if FGdiDC = 0 then
          Exit;
    end;
  U := UTF8Decode(Text);
  if U = '' then
      Exit;

  OldFont := SelectObject(FGdiDC, GdiFontFor(PixelSize));
  try
    if not GetTextExtentPoint32W(FGdiDC, PWideChar(U), Length(U), Sz) then
        Exit;
    NeedW := Sz.cx + 4;
    NeedH := Sz.cy + 4;
    if (FGdiBits = nil) or (NeedW > FGdiW) or (NeedH > FGdiH) then
      begin
        if FGdiBitmap <> 0 then
          begin
            SelectObject(FGdiDC, FGdiOldBitmap);
            DeleteObject(FGdiBitmap);
            FGdiBitmap := 0;
            FGdiOldBitmap := 0;
            FGdiBits := nil;
          end;
        FGdiW := Max(NeedW, 64);
        FGdiH := Max(NeedH, 32);
        ZeroMemory(@BI, SizeOf(BI));
        BI.bmiHeader.biSize := SizeOf(TBITMAPINFOHEADER);
        BI.bmiHeader.biWidth := FGdiW;
        { A negative height requests a top-down DIB, so bit row 0 is the first
          scanline and no coordinate flip is needed when compositing. }
        BI.bmiHeader.biHeight := -FGdiH;
        BI.bmiHeader.biPlanes := 1;
        BI.bmiHeader.biBitCount := 32;
        BI.bmiHeader.biCompression := BI_RGB;
        FGdiBitmap := CreateDIBSection(FGdiDC, BI, DIB_RGB_COLORS, FGdiBits,
          0, 0);
        if FGdiBitmap = 0 then
            Exit;
        FGdiOldBitmap := SelectObject(FGdiDC, FGdiBitmap);
      end;
    ZeroMemory(FGdiBits, FGdiW * FGdiH * 4);
    SetBkMode(FGdiDC, TRANSPARENT);
    SetTextColor(FGdiDC, RGB(255, 255, 255));
    SetTextAlign(FGdiDC, TA_LEFT or TA_TOP);
    TextOutW(FGdiDC, 2, 2, PWideChar(U), Length(U));

    { The DIB holds a white on black coverage mask: the brightest channel is the
      coverage, and blending it over the raster keeps the anti-aliased edges that
      a 1 bit mask would throw away. }
    P := PByteArray(FGdiBits);
    SrcB := C and $FF;
    SrcG := (C shr 8) and $FF;
    SrcR := (C shr 16) and $FF;
    for YY := 0 to Integer(Sz.cy) + 1 do
      begin
        if (Y + YY < 0) or (Y + YY >= FHeight) then
            Continue;
        for XX := 0 to Integer(Sz.cx) + 1 do
          begin
            if (X + XX < 0) or (X + XX >= FWidth) then
                Continue;
            I := ((YY + 2) * FGdiW + (XX + 2)) * 4;
            A := P^[I];
            if A = 0 then
              begin
                A := P^[I + 1];
                if A = 0 then
                    A := P^[I + 2];
              end;
            if A = 0 then
                Continue;
            Dst := FRaster.Pixel[X + XX, Y + YY];
            DstB := Dst and $FF;
            DstG := (Dst shr 8) and $FF;
            DstR := (Dst shr 16) and $FF;
            DstB := (SrcB * A + DstB * (255 - A)) div 255;
            DstG := (SrcG * A + DstG * (255 - A)) div 255;
            DstR := (SrcR * A + DstR * (255 - A)) div 255;
            OutColor := TRasterColor(Cardinal(DstB) or (Cardinal(DstG) shl 8)
              or (Cardinal(DstR) shl 16) or $FF000000);
            FRaster.Pixel[X + XX, Y + YY] := OutColor;
          end;
      end;
  finally
    SelectObject(FGdiDC, OldFont);
  end;
end;
{$ENDIF}

procedure TLearnCanvas.DrawText(const Text: string; const X, Y: Double;
  const Size: Integer; const C: TRColor);
var
  R: TRectV2;
  S: string;
  PSize: Integer;
begin
  { DrawEngine treats |...| as inline style markup.  The migrated Learn text
    uses | only as a human separator, so normalize it before queuing. }
  S := StringReplace(Text, '|', ' / ', [rfReplaceAll]);
  if S = '' then
      Exit;
  PSize := Max(6, Round(Size * FScale * FTextScale));
{$IFDEF MSWINDOWS}
  if FNativeText then
    begin
      { Native glyphs are painted straight into the raster, so every queued
        vector command has to be committed first or the text would end up
        underneath a panel that was drawn before it in source order.  No
        FontSafeText here: GDI has the arrow and the fullwidth punctuation, and
        the VCL build printed them. }
      CommitQueue;
      GdiDraw(S, Round(SX(X)), Round(SY(Y)), PSize, C);
      Exit;
    end;
{$ENDIF}
  S := FontSafeText(S);
  R := RectV2(SX(X), SY(Y), SX(X) + Math.Max(64.0, FWidth - SX(X)),
    SY(Y) + Math.Max(12.0, PSize * 2));
  FEngine.DrawText(S, PSize, R, DEColor(C), False, Vec2(0, 0), 0);
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.DrawTextFit(const Text: string; const X, Y: Double;
  const Size: Integer; const RightEdge: Double; const C: TRColor);
var
  S: string;
  P: Integer;
  TW: Double;
begin
  if Text = '' then
      Exit;
  P := Size;
  while P > 12 do
    begin
      TW := TextSize(Text, P)[0];
      if X + TW <= RightEdge then
          Break;
      Dec(P);
    end;
  S := Text;
  TW := TextSize(S, P)[0];
  if X + TW > RightEdge then
    begin
      { Still too wide at the floor size: cut characters, keep the ellipsis
        inside the same budget. }
      while (Length(S) > 1) and (X + TextSize(S + '…', P)[0] > RightEdge) do
          Delete(S, Length(S), 1);
      S := S + '…';
    end;
  DrawText(S, X, Y, P, C);
end;

procedure TLearnCanvas.DrawRaster(const Source: TMRaster;
  const SrcRect, DestRect: TRectV2; const Bilinear: Boolean;
  const Alpha: Single);
var
  Dst: TRectV2;
begin
  { A direct raster blit must happen after all previously queued vector
    commands.  Otherwise a later Flush would repaint the card backgrounds over
    the image.  Commands issued after this blit still queue normally and paint
    on top, which is the intended ordering. }
  CommitQueue;
  Dst := RectV2(SX(DestRect[0, 0]), SY(DestRect[0, 1]), SX(DestRect[1, 0]),
    SY(DestRect[1, 1]));
  Source.ProjectionTo(FRaster, SrcRect, Dst, Bilinear, Alpha);
end;

function TLearnCanvas.TextSize(const Text: string; const Size: Integer): TVec2;
var
  V: TDEVec;
  W, H: Integer;
begin
  if Text = '' then
    begin
      Result := Vec2(0, 0);
      Exit;
    end;
{$IFDEF MSWINDOWS}
  if FNativeText then
    begin
      { Same font handle and same pixel size as DrawText, so a layout that asks
        for the width gets the width that will actually be painted. }
      GdiMeasure(Text, Max(6, Round(Size * FScale * FTextScale)), W, H);
      Result := Vec2(W / FScale, H / FScale);
      Exit;
    end;
{$ENDIF}
  V := FEngine.GetTextSize(FontSafeText(Text),
    Max(6, Round(Size * FScale * FTextScale)));
  Result := Vec2(V[0] / FScale, V[1] / FScale);
end;

procedure TLearnCanvas.FillCircle(const Center: TVec2; const Radius: Double;
  const C: TRColor);
begin
  FEngine.FillEllipse(Vec2(SX(Center[0]), SY(Center[1])), Radius * FScale,
    DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.DrawCircle(const Center: TVec2; const Radius: Double;
  const C: TRColor);
begin
  FEngine.DrawEllipse(Vec2(SX(Center[0]), SY(Center[1])), Radius * FScale,
    DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.Flush;
begin
  FEngine.Flush;
  FQueuedSinceFlush := False;
end;

procedure TLearnCanvas.SaveToFile(const FileName: string);
begin
  Flush;
  { TMRaster picks the encoder from the extension (.png/.bmp/.jpg), which is
    what SaveMemoryBitmap did - without dragging a widgetset in. }
  FRaster.SaveToFile(FileName);
end;

function TLearnCanvas.GetPixel(const X, Y: Integer): TRasterColor;
begin
  { A migrated chart may read pixels after queuing vector commands, for example
    to build a thumbnail from the just-drawn plot.  Commit the queue first so
    the read sees the same image the user sees. }
  CommitQueue;
  Result := FRaster.Pixel[X, Y];
end;

procedure TLearnCanvas.SetPixel(const X, Y: Integer; const Value: TRasterColor);
begin
  { Old chart code writes pixels directly for tiny thumbnails.  If vector
    commands are still queued, commit them first; otherwise the next flush
    would paint those commands after the pixels and erase the thumbnails.
    Consecutive pixel writes do not flush again, so a 104x104 thumbnail costs
    one flush, not ten thousand. }
  CommitQueue;
  FRaster.Pixel[X, Y] := Value;
end;

end.
