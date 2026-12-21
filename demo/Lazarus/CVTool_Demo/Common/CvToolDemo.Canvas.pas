unit CvToolDemo.Canvas;

{
  Drawing surface for the CVTOOL demo suite.

  Ported from S:\CVTool_Demo\Common\CvToolDemo.Canvas.pas (Delphi) to
  Lazarus/FPC.  What changed and why:
    * System.* RTL prefixes -> plain FPC unit names, and Winapi.Windows -> the
      FPC unit Windows;
    * the GDI text path is selected by {$IFDEF MSWINDOWS} instead of
      {$IFNDEF FPC}.  Delphi always took that path (CvToolDemo.Page and
      CvToolDemo.Surface both set Canvas.NativeText), and the page layouts were
      designed against its glyph metrics, so the port has to take it too:
      measured against the Delphi baseline board, the title band is now
      bit-identical, where the DrawEngine raster font could not match it.
      Non-Windows builds still fall back to that raster font, which is why the
      bitmap-font branch and its calibration constants below are kept;
    * four FPC adaptations inside the GDI block: ZeroMemory -> FillChar, a
      PByteArray dereference -> a plain PByte index (FPC rejects P^[i]), the
      UTF-8 face name and text are decoded to UnicodeString before being handed
      to the W entry points, and Math.Min/Math.Max are qualified because the
      Windows unit shadows the float overloads with its LongInt ones.

  One surface owns exactly one TMRaster work buffer.  Every vector primitive is
  queued through Z.DrawEngine (TDrawEngine), so the finished image can be saved
  straight from the raster without any desktop capture API.

  Ordering rules that the rest of the suite relies on:
    * a direct raster blit (ProjectionTo) flushes queued vector commands first,
      so a card background queued earlier can never paint over an image;
    * GDI text also flushes first, for the same reason;
    * a pixel read or write flushes first, so callers that inspect the raster
      see what the user sees.

  Design space: when DesignWidth/DesignHeight are set, layout coordinates are
  mapped into the real raster with one uniform scale plus centring, which is how
  the same page layout is reused at any window size.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine
{$IFDEF MSWINDOWS}
  , Windows
{$ENDIF};

type
  TCVCanvas = class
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
    FGdiOldBitmap: HGDIOBJ;
    FGdiBits: Pointer;
    FGdiW, FGdiH: Integer;
    FFontCache: array of record
      Size: Integer;
      Handle: HFONT;
    end;
    FCurrentFontSize: Integer;
    procedure GdiRelease;
    function GdiFontFor(const PixelSize: Integer): HFONT;
    procedure GdiMeasure(const Text: string; const PixelSize: Integer;
      out W, H: Integer);
    procedure GdiDraw(const Text: string; const X, Y, PSize: Integer;
      const C: TRColor);
{$ENDIF}
    function GetPixel(const X, Y: Integer): TRasterColor;
    procedure SetPixel(const X, Y: Integer; const Value: TRasterColor);
    function GetBoundsRectV2: TRectV2;
    function GetWidth: Integer;
    function GetHeight: Integer;
    procedure RecomputeViewport;
    function SX(const X: Double): Double;
    function SY(const Y: Double): Double;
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
      then the tail is cut with an ellipsis. }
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
    property DesignWidth: Integer read FDesignW write FDesignW;
    property DesignHeight: Integer read FDesignH write FDesignH;
    property ScaleFactor: Double read FScale;
    property TextScale: Double read FTextScale write FTextScale;
    property NativeText: Boolean read FNativeText write FNativeText;
    property FontFace: string read FFontFace write FFontFace;
    property Pixel[const X, Y: Integer]: TRasterColor read GetPixel write SetPixel;
  end;

function NewCvCanvas: TCVCanvas;

implementation

const
  { ---- text metric calibration (non-Windows fallback only) ----------------

    The pages were authored against GDI text: "Size" is a pixel-ish number fed to
    CreateFontIndirect with lfHeight = -round(Size * 1.12), and every layout
    constant in CvToolDemo.Page (15 px description pitch, 18 px subtitle pitch, a
    34 px title band, 20 px chips) was tuned to that.

    On Windows the port now uses that same GDI path, so these constants are not
    used there.  A build without GDI (or a caller that switches NativeText off)
    falls back to the built in 28 px raster font of Z.DrawEngine, which has
    different metrics.  Measured on 2026-12-10 with Temp\probe\textmetrics.lpr
    (GDI vs TDrawEngine.GetTextSize) and by profiling the title band of the
    rendered board:

      * ink height      ~ 1.45 * Size   (GDI: ~0.94 * Size)
      * ink top offset  ~ 0.66 * Size   (GDI: ~0.27 * Size)
      * advance width   ~ 1.08 * GDI at the same Size

    Two constants therefore convert a GDI size to raster pixels:

      CV_RASTER_SIZE_SCALE = 0.75  -> ink is ~1.09 * Size, so every pitch above
                                      still has leading and nothing collides;
      CV_RASTER_INK_TOP    = 0.23  -> lifting the text rectangle by this fraction
                                      puts the ink where GDI put it (0.27 * Size
                                      below the requested Y), which is what the
                                      page layout assumes.

    They are one place on purpose: if the font atlas ever changes, the metrics
    probe is re-run and only these two numbers move. }
  CV_RASTER_SIZE_SCALE = 0.75;
  CV_RASTER_INK_TOP = 0.23;

constructor TCVCanvas.Create;
begin
  inherited Create;
  FEngine := TDrawEngine.Create;
  FEngine.ViewOptions := [];
  FRaster := NewRaster;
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
  { Reset of a GDI-only field; it does not exist on the bitmap-font builds. }
  FCurrentFontSize := -1;
{$ENDIF}
end;

destructor TCVCanvas.Destroy;
begin
{$IFDEF MSWINDOWS}
  GdiRelease;
{$ENDIF}
  DisposeObject(FRaster);
  DisposeObject(FEngine);
  inherited;
end;

function NewCvCanvas: TCVCanvas;
begin
  Result := TCVCanvas.Create;
end;

procedure TCVCanvas.RecomputeViewport;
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

function TCVCanvas.SX(const X: Double): Double;
begin
  Result := FOffX + X * FScale;
end;

function TCVCanvas.SY(const Y: Double): Double;
begin
  Result := FOffY + Y * FScale;
end;

procedure TCVCanvas.SetSize(const W, H: Integer);
begin
  SetSize(W, H, FBackground);
end;

procedure TCVCanvas.SetSize(const W, H: Integer; const Bg: TRColor);
begin
  { A page may call SetSize with its design size while the viewport is active;
    that must not shrink the real buffer back to the design size. }
  if (FDesignW > 0) and (FDesignH > 0) and (W = FDesignW) and (H = FDesignH)
    and (FWidth > 0) then
      Exit;
  FWidth := Math.Max(1, W);
  FHeight := Math.Max(1, H);
  FBackground := Bg;
  RecomputeViewport;
  FRaster.SetSize(FWidth, FHeight, Bg);
  FEngine.Rasterization.SetWorkMemory(FRaster);
  FEngine.SetSize;
  FEngine.ViewOptions := [];
  FEngine.FillBox(FEngine.ScreenRect, DEColor(Bg));
  FQueuedSinceFlush := True;
end;

function TCVCanvas.GetWidth: Integer;
begin
  Result := FWidth;
end;

function TCVCanvas.GetHeight: Integer;
begin
  Result := FHeight;
end;

function TCVCanvas.GetBoundsRectV2: TRectV2;
begin
  Result := FRaster.BoundsRectV2;
end;

procedure TCVCanvas.FillRect(const X1, Y1, X2, Y2: Double;
  const C: TRColor);
begin
  FEngine.FillBox(RectV2(SX(X1), SY(Y1), SX(X2), SY(Y2)), DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TCVCanvas.LineF(const X1, Y1, X2, Y2: Double;
  const C: TRColor; const AntiAlias: Boolean);
begin
  FEngine.DrawLine(Vec2(SX(X1), SY(Y1)), Vec2(SX(X2), SY(Y2)), DEColor(C),
    Math.Max(1.0, FScale));
  FQueuedSinceFlush := True;
end;

{$IFDEF MSWINDOWS}
{ GDI text.  Delphi always reached this path (CvToolDemo.Page sets NativeText), so
  the FPC build must reach it too: the raster the pages were laid out against was
  produced by GDI glyphs, and only GDI reproduces them.  The few FPC specific
  details are marked below. }
procedure TCVCanvas.GdiRelease;
var
  I: Integer;
begin
  if FGdiDC <> 0 then
    begin
      if FGdiOldBitmap <> 0 then
          SelectObject(FGdiDC, FGdiOldBitmap);
      if FGdiBitmap <> 0 then
          DeleteObject(FGdiBitmap);
      DeleteDC(FGdiDC);
    end;
  FGdiDC := 0;
  FGdiBitmap := 0;
  FGdiOldBitmap := 0;
  FGdiBits := nil;
  FGdiW := 0;
  FGdiH := 0;
  for I := 0 to High(FFontCache) do
    if FFontCache[I].Handle <> 0 then
        DeleteObject(FFontCache[I].Handle);
  SetLength(FFontCache, 0);
  FCurrentFontSize := -1;
end;

function TCVCanvas.GdiFontFor(const PixelSize: Integer): HFONT;
var
  LF: TLogFontW;
  Face: UnicodeString;
  I: Integer;
begin
  for I := 0 to High(FFontCache) do
    if FFontCache[I].Size = PixelSize then
        Exit(FFontCache[I].Handle);
  FillChar(LF, SizeOf(LF), 0);
  { Negative height means em height in pixels, which is what a layout designed
    against Size numbers wants. }
  LF.lfHeight := -Round(PixelSize * 1.12);
  LF.lfWeight := FW_NORMAL;
  LF.lfCharSet := DEFAULT_CHARSET;
  LF.lfOutPrecision := OUT_TT_PRECIS;
  LF.lfClipPrecision := CLIP_DEFAULT_PRECIS;
  LF.lfQuality := ANTIALIASED_QUALITY;
  LF.lfPitchAndFamily := DEFAULT_PITCH or FF_DONTCARE;
  if FFontFace <> '' then
    begin
      { The demo strings are UTF-8 in an AnsiString, and GDI wants UTF-16, so the
        face name is converted the same way the text is. }
      Face := UTF8Decode(FFontFace);
      Move(PWideChar(Face)^, LF.lfFaceName[0],
        Math.Min(Length(Face), LF_FACESIZE - 1) * SizeOf(WideChar));
    end;
  Result := CreateFontIndirectW(LF);
  I := Length(FFontCache);
  SetLength(FFontCache, I + 1);
  FFontCache[I].Size := PixelSize;
  FFontCache[I].Handle := Result;
end;

procedure TCVCanvas.GdiMeasure(const Text: string; const PixelSize: Integer;
  out W, H: Integer);
var
  S: TSize;
  WS: UnicodeString;
begin
  W := 0;
  H := 0;
  if (Text = '') or (FGdiDC = 0) then
      Exit;
  WS := UTF8Decode(Text);
  SelectObject(FGdiDC, GdiFontFor(PixelSize));
  if GetTextExtentPoint32W(FGdiDC, PWideChar(WS), Length(WS), S) then
    begin
      W := S.cx;
      H := S.cy;
    end;
end;

procedure TCVCanvas.GdiDraw(const Text: string; const X, Y, PSize: Integer;
  const C: TRColor);
var
  S: TSize;
  WS: UnicodeString;
  NeedW, NeedH, XX, YY, A, I: Integer;
  OldFont: HGDIOBJ;
  P: PByte;
  BI: TBitmapInfo;
  Dst, SrcB, SrcG, SrcR, DstB, DstG, DstR: Integer;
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

  WS := UTF8Decode(Text);
  OldFont := SelectObject(FGdiDC, GdiFontFor(PSize));
  try
    if not GetTextExtentPoint32W(FGdiDC, PWideChar(WS), Length(WS), S) then
        Exit;
    NeedW := S.cx + 4;
    NeedH := S.cy + 4;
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
        FGdiW := Math.Max(NeedW, 64);
        FGdiH := Math.Max(NeedH, 32);
        FillChar(BI, SizeOf(BI), 0);
        BI.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
        BI.bmiHeader.biWidth := FGdiW;
        { Negative height requests a top-down DIB, so row 0 is the first
          scanline and compositing needs no vertical flip. }
        BI.bmiHeader.biHeight := -FGdiH;
        BI.bmiHeader.biPlanes := 1;
        BI.bmiHeader.biBitCount := 32;
        BI.bmiHeader.biCompression := BI_RGB;
        FGdiBitmap := CreateDIBSection(FGdiDC, BI, DIB_RGB_COLORS,
          FGdiBits, 0, 0);
        if FGdiBitmap = 0 then
            Exit;
        FGdiOldBitmap := SelectObject(FGdiDC, FGdiBitmap);
      end;
    FillChar(FGdiBits^, FGdiW * FGdiH * 4, 0);
    SetBkMode(FGdiDC, TRANSPARENT);
    SetTextColor(FGdiDC, RGB(255, 255, 255));
    SetTextAlign(FGdiDC, TA_LEFT or TA_TOP);
    TextOutW(FGdiDC, 2, 2, PWideChar(WS), Length(WS));

    P := PByte(FGdiBits);
    SrcB := C and $FF;
    SrcG := (C shr 8) and $FF;
    SrcR := (C shr 16) and $FF;
    for YY := 0 to Integer(S.cy) + 1 do
      begin
        if (Y + YY < 0) or (Y + YY >= FHeight) then
            Continue;
        for XX := 0 to Integer(S.cx) + 1 do
          begin
            if (X + XX < 0) or (X + XX >= FWidth) then
                Continue;
            I := ((YY + 2) * FGdiW + (XX + 2)) * 4;
            A := P[I];
            if A = 0 then
              begin
                A := P[I + 1];
                if A = 0 then
                    A := P[I + 2];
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

procedure TCVCanvas.DrawText(const Text: string; const X, Y: Double;
  const Size: Integer; const C: TRColor);
var
  R: TRectV2;
  S: string;
  PSize: Integer;
begin
  { DrawEngine treats |...| as inline style markup.  Demo captions use | only
    as a human separator, so normalize before queuing. }
  S := StringReplace(Text, '|', ' / ', [rfReplaceAll]);
  if S = '' then
      Exit;

{$IFDEF MSWINDOWS}
  if FNativeText then
    begin
      { Native glyphs are painted straight into the raster, so every queued
        vector command has to be committed first, otherwise text would end up
        underneath a panel drawn after it. }
      if FQueuedSinceFlush then
        begin
          FEngine.Flush;
          FQueuedSinceFlush := False;
        end;
      PSize := Math.Max(6, Round(Size * FScale * FTextScale));
      GdiDraw(S, Round(SX(X)), Round(SY(Y)), PSize, C);
      Exit;
    end;
{$ENDIF}

  { Raster-font fallback: non-Windows builds, or a caller that turned NativeText
    off.  The size scaling and the ink lift only exist to imitate GDI metrics. }
  PSize := Math.Max(6, Round(Size * CV_RASTER_SIZE_SCALE * FScale * FTextScale));
  R := RectV2(SX(X), SY(Y) - CV_RASTER_INK_TOP * Size * FScale * FTextScale,
    SX(X) + Math.Max(64.0, FWidth - SX(X)),
    SY(Y) + Math.Max(12.0, PSize * 2));
  FEngine.DrawText(S, PSize, R, DEColor(C), False, Vec2(0, 0), 0);
  FQueuedSinceFlush := True;
end;

procedure TCVCanvas.DrawTextFit(const Text: string; const X, Y: Double;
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
      { Still too wide at the floor size: cut characters and keep the ellipsis
        inside the same budget. }
      while (Length(S) > 1) and (X + TextSize(S + '...', P)[0] > RightEdge) do
          Delete(S, Length(S), 1);
      S := S + '...';
    end;
  DrawText(S, X, Y, P, C);
end;

procedure TCVCanvas.DrawRaster(const Source: TMRaster;
  const SrcRect, DestRect: TRectV2; const Bilinear: Boolean;
  const Alpha: Single);
var
  Dst: TRectV2;
begin
  { A direct raster blit must happen after every queued vector command, or a
    later Flush would repaint card backgrounds over the image.  Commands issued
    after this blit queue normally and therefore paint on top. }
  if FQueuedSinceFlush then
    begin
      FEngine.Flush;
      FQueuedSinceFlush := False;
    end;
  Dst := RectV2(SX(DestRect[0, 0]), SY(DestRect[0, 1]), SX(DestRect[1, 0]),
    SY(DestRect[1, 1]));
  Source.ProjectionTo(FRaster, SrcRect, Dst, Bilinear, Alpha);
end;

function TCVCanvas.TextSize(const Text: string; const Size: Integer): TVec2;
var
  V: TDEVec;
  W, H: Integer;
begin
{$IFDEF MSWINDOWS}
  if FNativeText then
    begin
      if FGdiDC = 0 then
        begin
          FGdiDC := CreateCompatibleDC(0);
          if FGdiDC = 0 then
              Exit(Vec2(0, 0));
        end;
      GdiMeasure(Text, Math.Max(6, Round(Size * FScale * FTextScale)), W, H);
      Result := Vec2(W / FScale, H / FScale);
      Exit;
    end;
{$ENDIF}
{$IFDEF FPC}
  { Bitmap-font fallback: same size conversion as DrawText, otherwise wrapping
    and drawn text would disagree about how wide a string is. }
  V := FEngine.GetTextSize(Text,
    Math.Max(6, Round(Size * CV_RASTER_SIZE_SCALE * FScale * FTextScale)));
{$ELSE}
  V := FEngine.GetTextSize(Text, Math.Max(6, Round(Size * FScale * FTextScale)));
{$ENDIF}
  Result := Vec2(V[0] / FScale, V[1] / FScale);
end;

procedure TCVCanvas.FillCircle(const Center: TVec2; const Radius: Double;
  const C: TRColor);
begin
  FEngine.FillEllipse(Vec2(SX(Center[0]), SY(Center[1])), Radius * FScale,
    DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TCVCanvas.DrawCircle(const Center: TVec2; const Radius: Double;
  const C: TRColor);
begin
  FEngine.DrawEllipse(Vec2(SX(Center[0]), SY(Center[1])), Radius * FScale,
    DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TCVCanvas.Flush;
begin
  FEngine.Flush;
  FQueuedSinceFlush := False;
end;

procedure TCVCanvas.SaveToFile(const FileName: string);
begin
  Flush;
  { TMRaster picks the encoder from the extension (.png/.bmp/.jpg). }
  FRaster.SaveToFile(FileName);
end;

function TCVCanvas.GetPixel(const X, Y: Integer): TRasterColor;
begin
  if FQueuedSinceFlush then
    begin
      FEngine.Flush;
      FQueuedSinceFlush := False;
    end;
  Result := FRaster.Pixel[X, Y];
end;

procedure TCVCanvas.SetPixel(const X, Y: Integer; const Value: TRasterColor);
begin
  if FQueuedSinceFlush then
    begin
      FEngine.Flush;
      FQueuedSinceFlush := False;
    end;
  FRaster.Pixel[X, Y] := Value;
end;

end.
