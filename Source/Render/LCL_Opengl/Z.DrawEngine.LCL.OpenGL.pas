{ ****************************************************************************** }
{ * Z.DrawEngine.LCL.OpenGL                                                 * }
{ *                                                                          * }
{ * OpenGL presenter for Z.DrawEngine on Lazarus/LCL.                        * }
{ *                                                                          * }
{ * Design notes (read before changing anything):                            * }
{ *  - Target is OpenGL 1.1 compatibility.  On machines without a GPU driver  * }
{ *    Windows exposes "GDI Generic", which is plain 1.1: no NPOT textures,   * }
{ *    GL_MAX_TEXTURE_SIZE is often only 1024 and GL_BGRA uploads must not be * }
{ *    trusted.  Every real driver also supports 1.1, therefore the          * }
{ *    fixed-function path below is the lowest common denominator and needs   * }
{ *    no extension loader.                                                   * }
{ *  - Text is rendered from Z.MemoryRaster's bitmap font.  The built-in      * }
{ *    atlas is 5811x8704 and cannot become a GL texture, so the coverage of  * }
{ *    each used glyph is copied into a dynamic pool of 256x256 RGBA          * }
{ *    textures.  A page is allocated only when the shelf allocator runs out  * }
{ *    of room; pages are never resized.  Page texels are                      * }
{ *    (R,G,B,A) = (255,255,255,coverage), therefore GL_MODULATE with glColor * }
{ *    yields correctly tinted and correctly blended text.  A luminance-alpha  * }
{ *    texture would square the coverage during blending.                     * }
{ *  - Picture textures are tiled lazily into POT textures with a one pixel    * }
{ *    replicated border.  Tiling keeps large images working when             * }
{ *    GL_MAX_TEXTURE_SIZE is small.                                          * }
{ *  - GL errors are recorded, not raised: TDrawEngine.Flush wraps execution  * }
{ *    in a bare "try..except end" and would silently swallow exceptions.     * }
{ ****************************************************************************** }
unit Z.DrawEngine.LCL.OpenGL;

{$mode objfpc}{$H+}

interface

uses
  { First, so that every LCL and RTL unit below still wins for the handful of
    names they share with it.  In particular Windows also declares Max and Min
    as LongInt functions; listed last it silently replaced Math.Max and made
    every floating point call in this unit a type error.  The GDI calls it is
    actually needed for are qualified as Windows.X where that is ambiguous. }
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  Types, Classes, SysUtils, Math,
  Controls, Graphics, Forms, LCLType,
  OpenGLContext, GL, GLext, GLu,
  Z.Core, Z.PascalStrings, Z.UPascalStrings, Z.Status,
  Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine;

const
  { Side length of every texture in the font pool.  The pool always allocates
    textures of exactly this size and never enlarges an existing page; a glyph
    that does not fit is treated as an error instead of silently growing the
    texture.  256 is the size requested by the draw-engine contract. }
  GL_FONT_PAGE_SIZE = 256;
  { Upper bound for one picture tile; clamped by GL_MAX_TEXTURE_SIZE. }
  GL_PICTURE_TILE_LIMIT = 1024;
  { Transparent padding around glyphs and picture tiles so GL_LINEAR never
    bleeds neighbouring texels. }
  GL_TEX_BORDER = 1;

{ One line naming the OpenGL implementation that is answering right now.
  Without a registered ICD, opengl32.dll falls back to "GDI Generic": plain
  software 1.1, rasterised on the CPU, and SwapBuffers becomes a full window
  BitBlt.  That is the difference between 20 and 200 fps on one scene, so a
  host should print which one it actually got.  Call with the context current. }
function GLInfoText: string;

type
  { Nested font types are easier to use through local aliases. }
  TGLFontChar = TFontRaster.TFontRasterChar;
  PGLFontBits = TFontRaster.PFontBitRaster;

  { One cached glyph inside a font atlas page, in normalized page space. }
  TGLGlyphSlot = record
    Page: Integer;                 // index into FFontPages, -1 = blank glyph
    U0, V0, U1, V1: Single;
    PixW, PixH: Integer;           // glyph size in pixels (includes +1 border)
    Ready: Boolean;
  end;
  PGLGlyphSlot = ^TGLGlyphSlot;

  { Vertex payload handed to the GLU tessellator.  The tessellator copies the
    coordinate triple but keeps this pointer, so the array must stay alive until
    gluTessEndPolygon returns. }
  TGLTessPoint = record
    X, Y, Z: Double;
  end;
  PGLTessPoint = ^TGLTessPoint;

  { One texture in the dynamic font pool: a GL_FONT_PAGE_SIZE x
    GL_FONT_PAGE_SIZE RGBA texture, densely packed by a shelf allocator.
    Size is kept as a field for diagnostics and for the UV divisor. }
  TGLFontPage = record
    TextureID: GLuint;
    Size: Integer;
    NextX: Integer;                // cursor inside the current shelf
    ShelfY: Integer;               // top of the current shelf
    RowHeight: Integer;
  end;
  PGLFontPage = ^TGLFontPage;

  { One POT texture covering a rectangular part of a picture. }
  TGLPictureTile = record
    TextureID: GLuint;
    TexWidth, TexHeight: Integer;
    U0, V0, U1, V1: Single;        // normalized content rectangle
    SrcX0, SrcY0, SrcX1, SrcY1: Integer;
    { Scratch upload buffer, kept per tile.  A live source re-uploads every
      frame, and allocating and zeroing one POT buffer per tile per frame was
      pure overhead: the size only changes when the tile geometry does. }
    Buf: PByte;
    BufCapacity: PtrUInt;
    Valid: Boolean;
  end;
  PGLPictureTile = ^TGLPictureTile;

  TDrawEngineInterface_OpenGL = class;
  TDETexture_OpenGL = class;

  { Lazily uploaded picture tiles for one raster.  Individual tiles are
    uploaded on first use so a very large image does not allocate its whole
    GPU footprint up front. }
  TGLPictureTiles = class(TCore_Object_Intermediate)
  private
    FSource: TMRaster;             // weak reference, never owned
    FSourceWidth, FSourceHeight: Integer;
    FHostToken: Pointer;
    FMaxTexture: Integer;
    FTileContent: Integer;
    FGridX, FGridY: Integer;
    FTiles: array of TGLPictureTile;
    function GetTileIndex(ix, iy: Integer): Integer; inline;
    { Frees the per tile scratch buffers.  They are CPU memory, so they are not
      tied to the GL context and must be released before the tile array goes
      away, not only when a context happens to be current. }
    procedure FreeTileBuffers;
    { Drops the texels but keeps the texture objects, storage and grid. }
    procedure InvalidateTexels;
    function UploadTile(Host: TDrawEngineInterface_OpenGL; ix, iy: Integer): Boolean;
  public
    constructor Create;
    destructor Destroy; override;

    function Prepare(Host: TDrawEngineInterface_OpenGL; Source: TMRaster): Boolean;
    function EnsureRegion(Host: TDrawEngineInterface_OpenGL;
      X0, Y0, X1, Y1: Integer): Boolean;
    procedure ReleaseTextures(ContextIsCurrent: Boolean);

    property Source: TMRaster read FSource;
    property HostToken: Pointer read FHostToken;
    property TileContent: Integer read FTileContent;
    property GridX: Integer read FGridX;
    property GridY: Integer read FGridY;
    function TilePtr(Index: Integer): Pointer;
  end;

  { TDETexture that owns its picture tiles, which ties GPU lifetime to the
    texture lifetime.  A global pointer->texture map could not be made safe
    because TCore_Object offers no free notification. }
  TDETexture_OpenGL = class(TDETexture)
  private
    FTiles: TGLPictureTiles;
    FUploadedContextToken: Pointer;
  public
    destructor Destroy; override;
    procedure Sync_Memory_To_GPU; override;
    procedure ReleaseGPUMemory; override;
    function TilesFor(Host: TDrawEngineInterface_OpenGL): TGLPictureTiles;
  end;

  { Renders through the GL context that is current; it never creates one. }
  TDrawEngineInterface_OpenGL = class(TDrawEngineInterface)
  private
    FSurfaceWidth, FSurfaceHeight: Integer;
    { Design space.  When both are non-zero the surface is presented as a
      centred, uniformly scaled box of DesignWidth x DesignHeight logical
      units, and every drawing command is interpreted in those units.  Zero
      means "one unit is one pixel", which is the historical behaviour. }
    FDesignWidth, FDesignHeight: Integer;
    FViewX, FViewY, FViewW, FViewH: Integer;
    FClipWidth, FClipHeight: Integer;
    FLastScale: TDEFloat;
    FLineWidth: TDEFloat;
    FReady: Boolean;
    FFont: TFontRaster;
    FGlyphs: array of TGLGlyphSlot;
    FFontPages: array of TGLFontPage;
    FFontPageCount: Integer;
    FGlyphCount: Integer;
    FExternalTiles: TCore_ObjectList;
    FTextCoordinates: TSoftRaster_TextCoordinate_List;
    FMaxTextureSize: Integer;
    FDrawCallCount: Int64;
    FLastGLError: GLenum;
    FGLErrorCount: Integer;
    FLastErrorText: SystemString;
    FHostToken: Pointer;
    FLastPrimitive: SystemString;
    FLastPolygonTessellator: SystemString;
    procedure InitFont;
    function MaxTextureSize: Integer;
    function GetFontPageSize: Integer;
    function AllocGlyph(GlyphW, GlyphH: Integer; out PageIndex, X, Y: Integer): Boolean;
    function EnsureGlyph(Code: Word): Integer;
    procedure BindFontPage(PageIndex: Integer);
    function TilesForRaster(t: TMRaster): TGLPictureTiles;
    function GetHostToken: Pointer;
    procedure DrawTexturedQuad(const Corners: TV2Rect4; U0, V0, U1, V1: Single);
    procedure DrawTexturedQuadUV(const P0, P1, P2, P3: TVec2;
      U0, V0, U1, V1: Single);
    procedure StrokePolyline(const Pts: array of TVec2; Closed: Boolean;
      const C: TDEColor);
    function TessellatePolygon(const Poly: TArrayVec2): Boolean;
    procedure EmitTriangle(const A, B, C: TVec2);
    procedure EmitFilledPolygon(const Poly: TArrayVec2);
    procedure SetColor(const C: TDEColor);
    procedure ReleaseFontPages(ContextIsCurrent: Boolean);
    { clip: the base class keeps the stack, this backend turns the effective
      box into glScissor calls so every primitive is cut pixel exact }
    procedure ApplyClipScissor;
  public
    constructor Create;
    destructor Destroy; override;

    procedure SetSurfaceSize(AWidth, AHeight: Integer);
    { Present the surface as a centred, uniformly scaled box of AW x AH
      logical units.  Pass 0,0 to go back to one-unit-per-pixel.  The scale
      is recomputed on every BeginDraw, so resizing the window is free. }
    procedure SetDesignSize(AW, AH: Integer);
    property DesignWidth: Integer read FDesignWidth;
    property DesignHeight: Integer read FDesignHeight;
    { What the last BeginDraw actually used, in surface pixels.  -1 means no
      BeginDraw has run yet; the four values are the letterbox rectangle. }
    property SurfaceWidth: Integer read FSurfaceWidth;
    property SurfaceHeight: Integer read FSurfaceHeight;
    property ViewX: Integer read FViewX;
    property ViewY: Integer read FViewY;
    property ViewW: Integer read FViewW;
    property ViewH: Integer read FViewH;
    function CaptureToRaster(Dst: TMRaster; FlipVertical: Boolean): Boolean;
    procedure Release_All_GPU_Objects;
    procedure Invalidate_Texture(t: TCore_Object);
    procedure Check(const StageName: SystemString);

    procedure PushClip(const r: TDERect); override;
    procedure PopClip; override;
    procedure ResetClip; override;

    property TextCoordinate: TSoftRaster_TextCoordinate_List read FTextCoordinates;
    property Font: TFontRaster read FFont;
    property HostToken: Pointer read GetHostToken;
    { Read through the query, not the cache field: the cache is cleared whenever
      the context is recreated, so a plain field read reports 0 to any caller
      that asks before the first tile upload has queried the driver limit. }
    property MaxTexture: Integer read MaxTextureSize;
    property DrawCallCount: Int64 read FDrawCallCount;
    property FontPageCount: Integer read FFontPageCount;
    { Actual side length of the last allocated pool texture.  It is 256 on any
      driver whose GL_MAX_TEXTURE_SIZE is at least 256; the property lets the
      test verify the pool contract instead of trusting the constant. }
    property FontPageSize: Integer read GetFontPageSize;
    property GlyphCount: Integer read FGlyphCount;
    property LastGLError: GLenum read FLastGLError;
    property GLErrorCount: Integer read FGLErrorCount;
    property LastErrorText: SystemString read FLastErrorText;
    property LastPrimitive: SystemString read FLastPrimitive;
    { Diagnostic: "GLU" when the mature tessellator produced the last polygon,
      "ear-clip-fallback" when the built-in simple-polygon fallback ran. }
    property LastPolygonTessellator: SystemString read FLastPolygonTessellator;

    procedure SetSize(r: TDERect); override;
    procedure SetLineWidth(w: TDEFloat); override;
    procedure DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor); override;
    procedure DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor); override;
    procedure DrawRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); override;
    procedure FillRect(r: TDERect; Angle: TDEFloat; COLOR: TDEColor); override;
    procedure DrawEllipse(r: TDERect; COLOR: TDEColor); override;
    procedure FillEllipse(r: TDERect; COLOR: TDEColor); override;
    procedure FillPolygon(PolygonBuff: TArrayVec2; COLOR: TDEColor); override;
    procedure DrawText(Shadow: Boolean; Text: SystemString; Size: TDEFloat;
      r: TDERect; COLOR: TDEColor; center: Boolean; RotateVec: TDEVec;
      Angle: TDEFloat); override;
    procedure DrawPicture(Shadow: Boolean; t: TCore_Object; Sour, Dest: TDE4V;
      Alpha: TDEFloat); override;
    procedure Flush; override;
    procedure ResetState; override;
    procedure BeginDraw; override;
    procedure EndDraw; override;
    function CurrentScreenSize: TDEVec; override;
    function GetTextSize(const Text: SystemString; Size: TDEFloat): TDEVec; override;
    function GetTextInkSize(const Text: SystemString; Size: TDEFloat): TDEVec; override;
    function GetTextInkTop(const Text: SystemString; Size: TDEFloat): TDEFloat; override;
    function ReadyOK: Boolean; override;
  end;

  { TOpenGLControl presenter.  Queue commands in OnRender; the control clears
    the framebuffer, flushes the engine and swaps the buffers.

    The control can also present a finished raster through GDI instead of
    running the GL pipeline at all (SetSoftPage).  That is not a fallback: on a
    machine without a vendor ICD every frame of the GL path costs a full page of
    texel uploads plus a full-window quad through Microsoft's software
    rasterizer, which is several times the cost of drawing the page on the CPU
    in the first place.  A caller that renders its page itself should present it
    with GDI and skip GL entirely. }
  TDrawEngine_OpenGL = class(TOpenGLControl)
  private
    FEngine: TDrawEngine;
    FInterface: TDrawEngineInterface_OpenGL;
    FClearColor: TDEColor;
    FRenderEvent: TNotifyEvent;
    FAfterRenderEvent: TNotifyEvent;
    FAutoClear: Boolean;
    { Software presentation.  FSoftPage is borrowed, never owned: the caller
      keeps its raster and may resize it between frames. }
    FSoftPage: TMRaster;
    FSoftDest: TRectV2;
    FSoftActive: Boolean;
    { Set while the software paint runs.  The render callback almost always
      calls SetSoftPage, which would otherwise invalidate from inside its own
      paint and turn the timer-paced frame loop into an unthrottled one. }
    FPaintingSoft: Boolean;
    { Fired once per software paint, right before the blit.  This is the software
      counterpart of OnRender: it is where the caller redraws its page. }
    FSoftRenderEvent: TNotifyEvent;
    procedure DoPaint(Sender: TObject);
    { Parameterless on purpose: the device context type differs per platform,
      so the method takes it from the widgetset itself rather than exposing a
      Windows handle in the class declaration.  The local brush inside is called
      MatteBrush because the plain name Brush collides with a parameter of a
      routine declared in the Windows unit and FPC rejects the shadowing. }
    procedure PaintSoftPage;
  protected
    procedure Resize; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { Public because the widgetset declares it public; narrowing the visibility
      of an override is a defect even though it compiles.  The software
      presentation takes over the whole paint cycle instead of rendering into
      the GL context: the widgetset calls Paint right after WM_PAINT, which is
      the same point where SwapBuffers would otherwise put the frame on screen. }
    procedure Paint; override;

    procedure Render;                  // draw into the current context
    procedure RenderAndPresent;        // draw and swap buffers
    function CaptureToRaster(Dst: TMRaster; FlipVertical: Boolean = True): Boolean;
    procedure InvalidateGL;
    { Present the client area as a centred, uniformly scaled AW x AH design
      box.  Pass 0,0 to go back to one-unit-per-pixel.  Handy for ported
      fixed-layout demos: the scene keeps drawing in its own units while the
      backend does the scaling, so no bitmap ever has to be resampled. }
    procedure SetDesignSize(AW, AH: Integer);

    { Present APage at ADest (client pixels) through GDI on the next paint and
      stop touching GL until ClearSoftPage.  The raster must stay alive, and
      its pixels are read directly - TRaster is BGRA in memory, which is
      exactly a 32-bit BI_RGB DIB, so nothing is copied or converted. }
    procedure SetSoftPage(APage: TMRaster; const ADest: TRectV2);
    procedure ClearSoftPage;
    property SoftPresent: Boolean read FSoftActive;

    property Engine: TDrawEngine read FEngine;
    property GLInterface: TDrawEngineInterface_OpenGL read FInterface;
    property ClearColor: TDEColor read FClearColor write FClearColor;
    property AutoClear: Boolean read FAutoClear write FAutoClear;
    property OnRender: TNotifyEvent read FRenderEvent write FRenderEvent;
    property OnAfterRender: TNotifyEvent read FAfterRenderEvent write FAfterRenderEvent;
    { Software counterpart of OnRender.  Paint this here (see SetSoftPage for how
      the finished page is handed back); the control blits it when the handler
      returns.  Nothing touches GL for the frame. }
    property OnSoftRender: TNotifyEvent read FSoftRenderEvent write FSoftRenderEvent;
  end;

var
  { Interface whose GL context is current.  TDETexture_OpenGL uses it to
    perform deferred uploads. }
  GL_Current_Interface: TDrawEngineInterface_OpenGL = nil;

  { Frame accounting for the presentation half of the pipeline.

    The engine's own work is measured by its callers; what happens *after* the
    draw commands are queued is invisible to them: Flush submits the deferred
    tile uploads and the textured quads, and SwapBuffers pushes the back buffer
    to the window.  On a machine without a vendor ICD those two are the whole
    frame budget (several megabytes of texel traffic per frame through a
    software GL), so a caller that asks "why is this slow" needs them separated.
    They are plain globals rather than properties on purpose: the numbers belong
    to the last completed frame and are read from a UI thread that must not
    touch the control during a paint. }
  GLStat_FlushMs: Double = 0;
  GLStat_SwapMs: Double = 0;
  GLStat_FlushCalls: Int64 = 0;
  GLStat_SwapCalls: Int64 = 0;

  { Split of the texel traffic itself, which is what "gl flush" turns out to be
    for a video frame: the CPU side BGRA->RGBA stage and the driver side upload.
    Sums since the caller last reset them, so a per-second average is one
    subtraction.  A live picture re-uploads its whole surface every frame, and
    without this split the only thing a caller can say is "flush is expensive". }
  GLStat_UploadConvertMs: Double = 0;
  GLStat_UploadTexMs: Double = 0;
  GLStat_UploadBytes: Int64 = 0;
  GLStat_UploadTiles: Int64 = 0;

  procedure GLStat_Reset_Uploads;

{ TDrawEngine creates textures through the global DefaultTextureClass.  The
  unit installs its own texture class on load and removes it on unload so that
  two render backends in one process do not permanently steal it from each
  other.  Call these explicitly when the application switches backends. }
procedure Install_GL_Default_Texture_Class;
procedure Uninstall_GL_Default_Texture_Class;

{ Puts TDrawEngine_OpenGL on the IDE component palette.  Declared in the
  interface section on purpose: a design-time package (Lazarus .lpk or Delphi
  package) can only reference a Register procedure that the unit exports, and
  the form designer only knows the class once this has run inside the IDE.
  Without it a .lfm/.dfm that contains the control fails to stream in the
  designer ("unknown class TDrawEngine_OpenGL") while the same form loads fine
  at run time, because the form unit registers the class itself. }
procedure Register;

implementation

function Clamp01(const V: TDEFloat): Single; inline;
begin
  if V < 0 then
      Result := 0
  else if V > 1 then
      Result := 1
  else
      Result := V;
end;

function GLVecSub(const A, B: TVec2): TVec2; inline;
begin
  Result[0] := A[0] - B[0];
  Result[1] := A[1] - B[1];
end;

function GLVecAdd(const A, B: TVec2): TVec2; inline;
begin
  Result[0] := A[0] + B[0];
  Result[1] := A[1] + B[1];
end;

function GLVecMul(const A: TVec2; K: Double): TVec2; inline;
begin
  Result[0] := A[0] * K;
  Result[1] := A[1] * K;
end;

function GLDot(const A, B: TVec2): Double; inline;
begin
  Result := A[0] * B[0] + A[1] * B[1];
end;

function GLLen(const A: TVec2): Double; inline;
begin
  Result := Sqrt(A[0] * A[0] + A[1] * A[1]);
end;

function GLNormalize(const A: TVec2): TVec2;
var
  L: Double;
begin
  L := GLLen(A);
  if L < 1E-9 then
    begin
      Result[0] := 0;
      Result[1] := 1;
    end
  else
    begin
      Result[0] := A[0] / L;
      Result[1] := A[1] / L;
    end;
end;

var
  GLTessFailed: Boolean = False;
  GLTessErrorCode: GLenum = 0;
  GLTessCombined: array of PGLTessPoint;

{ GLU begin callback: GLU decides the primitive type (triangles, fan or strip)
  and this callback opens the matching GL block. }
procedure GLTessBeginCB(Which: GLenum); stdcall;
begin
  glBegin(Which);
end;

procedure GLTessEndCB; stdcall;
begin
  glEnd;
end;

{ GLU combine callback for self-intersecting contours.  A fresh heap vertex is
  required because GLU keeps the pointer until it finishes the polygon. }
procedure GLTessCombineCB(Coords: PGLdouble; VertexData: PPointer;
  Weight: PGLfloat; OutData: PPointer); stdcall;
var
  P: PGLTessPoint;
begin
  New(P);
  P^.X := Coords[0];
  P^.Y := Coords[1];
  P^.Z := Coords[2];
  SetLength(GLTessCombined, Length(GLTessCombined) + 1);
  GLTessCombined[High(GLTessCombined)] := P;
  OutData^ := P;
end;

{ GLU vertex callback.  GLU owns the coordinate triple passed to
  gluTessVertex; the data pointer is our persistent TGLTessPoint. }
procedure GLTessVertexCB(Data: Pointer); stdcall;
var
  P: PGLTessPoint;
begin
  P := PGLTessPoint(Data);
  if P <> nil then
      glVertex2f(P^.X, P^.Y);
end;

procedure GLTessErrorCB(ErrNo: GLenum); stdcall;
begin
  { The tessellator has already emitted a partial triangle list; log the
    failure and keep those triangles rather than drawing the polygon twice. }
  GLTessFailed := True;
  GLTessErrorCode := ErrNo;
end;

function NextPowerOfTwo(V: Integer): Integer;
begin
  Result := 1;
  while Result < V do
      Result := Result shl 1;
end;

{ glScissor uses a bottom-left origin while Z uses top-left. }
procedure SetGLScissor(SurfaceH, X, Y, W, H: Integer);
var
  yy: Integer;
begin
  yy := SurfaceH - (Y + H);
  if yy < 0 then
      yy := 0;
  glScissor(X, yy, W, H);
end;

{ ---------------------------------------------------------------------------- }
{ TGLPictureTiles                                                              }
{ ---------------------------------------------------------------------------- }

constructor TGLPictureTiles.Create;
begin
  inherited Create;
  FSource := nil;
  FHostToken := nil;
  FMaxTexture := GL_PICTURE_TILE_LIMIT;
  SetLength(FTiles, 0);
end;

destructor TGLPictureTiles.Destroy;
begin
  { GL deletion is only legal with a current context; owners call
    ReleaseTextures(True) beforehand. }
  FreeTileBuffers;
  SetLength(FTiles, 0);
  inherited Destroy;
end;

procedure TGLPictureTiles.FreeTileBuffers;
var
  I: Integer;
begin
  for I := 0 to Length(FTiles) - 1 do
    if FTiles[I].Buf <> nil then
      begin
        FreeMem(FTiles[I].Buf);
        FTiles[I].Buf := nil;
        FTiles[I].BufCapacity := 0;
      end;
end;

function TGLPictureTiles.GetTileIndex(ix, iy: Integer): Integer;
begin
  Result := iy * FGridX + ix;
end;

function TGLPictureTiles.TilePtr(Index: Integer): Pointer;
begin
  if (Index < 0) or (Index >= Length(FTiles)) then
      Result := nil
  else
      Result := @FTiles[Index];
end;

function TGLPictureTiles.Prepare(Host: TDrawEngineInterface_OpenGL;
  Source: TMRaster): Boolean;
var
  MaxT, Content: Integer;
begin
  Result := False;
  if (Host = nil) or (Source = nil) then
      exit;
  if (Source.Width <= 0) or (Source.Height <= 0) then
      exit;

  MaxT := Host.MaxTextureSize;
  { GL_MAX_TEXTURE_SIZE can be 16384 on modern drivers.  Allowing a tile that
    large would waste hundreds of megabytes for one picture, so the documented
    GL_PICTURE_TILE_LIMIT is the hard upper bound and MaxTextureSize is the
    device-specific one. }
  if MaxT > GL_PICTURE_TILE_LIMIT then
      MaxT := GL_PICTURE_TILE_LIMIT;
  if MaxT < 64 then
    begin
      Host.Check('GL_MAX_TEXTURE_SIZE is too small');
      exit;
    end;
  Content := MaxT - 2 * GL_TEX_BORDER;
  if Content < 32 then
      Content := MaxT div 2;

  if (FSource = Source) and (FSourceWidth = Source.Width) and
     (FSourceHeight = Source.Height) and (FMaxTexture = MaxT) and
     (FHostToken = Host.HostToken) and (Length(FTiles) > 0) then
      exit(True);

  { Geometry or context changed: rebuild the grid. }
  if FHostToken = Host.HostToken then
      ReleaseTextures(True)
  else
      ReleaseTextures(False);
  FreeTileBuffers;
  SetLength(FTiles, 0);

  FSource := Source;
  FSourceWidth := Source.Width;
  FSourceHeight := Source.Height;
  FHostToken := Host.HostToken;
  FMaxTexture := MaxT;
  FTileContent := Content;
  FGridX := (Source.Width + Content - 1) div Content;
  FGridY := (Source.Height + Content - 1) div Content;
  if (FGridX < 1) or (FGridY < 1) then
      exit;
  SetLength(FTiles, FGridX * FGridY);
  Result := True;
end;

function TGLPictureTiles.UploadTile(Host: TDrawEngineInterface_OpenGL;
  ix, iy: Integer): Boolean;
var
  Tile: PGLPictureTile;
  sx0, sy0, sx1, sy1: Integer;
  cw, ch: Integer;
  texW, texH: Integer;
  buf: PByte;
  need: PtrUInt;
  rowBytes: PtrUInt;
  x, y, yy: Integer;
  srcRow: PRColorArray;
  srcC: PRColor;
  dst: PByte;
  T0: TTimeTick;
begin
  Result := False;
  if (Host = nil) or (FSource = nil) then
      exit;
  if (ix < 0) or (ix >= FGridX) or (iy < 0) or (iy >= FGridY) then
      exit;
  Tile := @FTiles[GetTileIndex(ix, iy)];
  if Tile^.Valid then
      exit(True);

  sx0 := ix * FTileContent;
  sy0 := iy * FTileContent;
  sx1 := Min(sx0 + FTileContent, FSourceWidth);
  sy1 := Min(sy0 + FTileContent, FSourceHeight);
  if (sx1 <= sx0) or (sy1 <= sy0) then
      exit;

  cw := sx1 - sx0;
  ch := sy1 - sy0;
  texW := NextPowerOfTwo(cw + 2 * GL_TEX_BORDER);
  texH := NextPowerOfTwo(ch + 2 * GL_TEX_BORDER);
  if texW > FMaxTexture then
    begin
      texW := FMaxTexture;
      if texW < cw + 2 * GL_TEX_BORDER then
          exit;
    end;
  if texH > FMaxTexture then
    begin
      texH := FMaxTexture;
      if texH < ch + 2 * GL_TEX_BORDER then
          exit;
    end;

  { Build the POT upload buffer with replicated border pixels.  The source is
    BGRA and GL_RGBA needs a channel swap, done once per tile here.

    Two things in this loop are not decoration.  The buffer is kept per tile and
    only reallocated when the tile geometry changes, because a live source
    re-uploads every frame.  And the clamp is applied to the four edges only:
    the interior runs from a known in-range column to another, so the old
    per-pixel "if xx < 0 ... else if xx >= W" cost three extra branches on every
    one of 921600 pixels of a 720p frame. }
  rowBytes := PtrUInt(texW) * 4;
  need := rowBytes * PtrUInt(texH);
  if Tile^.BufCapacity < need then
    begin
      if Tile^.Buf <> nil then
          FreeMem(Tile^.Buf);
      GetMem(Tile^.Buf, need);
      Tile^.BufCapacity := need;
      FillChar(Tile^.Buf^, need, 0);
    end;
  buf := Tile^.Buf;
  T0 := GetTimeTick;
  FSource.ReadyBits;
  for y := 0 to ch - 1 do
    begin
      yy := sy0 + y;
      if yy >= FSourceHeight then
          yy := FSourceHeight - 1;
      srcRow := FSource.ScanLine[yy];
      { Row y+1: row 0 of the buffer is the top replicated border row. }
      dst := buf + PtrUInt(y + GL_TEX_BORDER) * rowBytes;
      { Left border: column 0 repeats the first column of the tile. }
      srcC := @srcRow^[sx0];
      dst[0] := TRColorEntry(srcC^).R;
      dst[1] := TRColorEntry(srcC^).G;
      dst[2] := TRColorEntry(srcC^).B;
      dst[3] := TRColorEntry(srcC^).A;
      inc(dst, 4);
      { Interior: no clamping, every source column is inside the raster. }
      for x := 0 to cw - 1 do
        begin
          srcC := @srcRow^[sx0 + x];
          { TRColor is a packed 32 bit value; TRColorEntry is the overlay
            record the raster library itself uses to reach the channels. }
          dst[0] := TRColorEntry(srcC^).R;
          dst[1] := TRColorEntry(srcC^).G;
          dst[2] := TRColorEntry(srcC^).B;
          dst[3] := TRColorEntry(srcC^).A;
          inc(dst, 4);
        end;
      { Right border: repeats the last column of the tile. }
      srcC := @srcRow^[sx1 - 1];
      dst[0] := TRColorEntry(srcC^).R;
      dst[1] := TRColorEntry(srcC^).G;
      dst[2] := TRColorEntry(srcC^).B;
      dst[3] := TRColorEntry(srcC^).A;
    end;
  { Top and bottom border rows copy the first and last built row.  Doing it as a
    row copy keeps the loop above free of the y clamp as well. }
  if GL_TEX_BORDER > 0 then
    begin
      Move(buf[PtrUInt(GL_TEX_BORDER) * rowBytes],
        buf[0], rowBytes);
      Move(buf[PtrUInt(GL_TEX_BORDER + ch - 1) * rowBytes],
        buf[PtrUInt(GL_TEX_BORDER + ch) * rowBytes], rowBytes);
    end;
  GLStat_UploadConvertMs := GLStat_UploadConvertMs + (GetTimeTick - T0);

  T0 := GetTimeTick;
  if Tile^.TextureID = 0 then
    begin
      glGenTextures(1, @Tile^.TextureID);
      glBindTexture(GL_TEXTURE_2D, Tile^.TextureID);
      glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
      glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
      glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP);
      glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP);
    end
  else
      glBindTexture(GL_TEXTURE_2D, Tile^.TextureID);

  glPixelStorei(GL_UNPACK_ALIGNMENT, 1);
  { Defining the texture again (glTexImage2D) reallocates its storage, and on a
    software rasterizer that reallocation is the single largest cost of showing
    a video frame.  The storage only depends on the tile size, so it is created
    once and afterwards only the texels are sent. }
  if (Tile^.TexWidth = texW) and (Tile^.TexHeight = texH) then
      glTexSubImage2D(GL_TEXTURE_2D, 0, 0, 0, texW, texH,
        GL_RGBA, GL_UNSIGNED_BYTE, buf)
  else
      glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, texW, texH, 0,
        GL_RGBA, GL_UNSIGNED_BYTE, buf);
  GLStat_UploadTexMs := GLStat_UploadTexMs + (GetTimeTick - T0);
  GLStat_UploadBytes := GLStat_UploadBytes + Int64(need);
  Inc(GLStat_UploadTiles);
  Host.Check('upload picture tile');

    Tile^.TexWidth := texW;
    Tile^.TexHeight := texH;
    Tile^.U0 := GL_TEX_BORDER / texW;
    Tile^.V0 := GL_TEX_BORDER / texH;
    Tile^.U1 := (GL_TEX_BORDER + cw) / texW;
    Tile^.V1 := (GL_TEX_BORDER + ch) / texH;
    Tile^.SrcX0 := sx0;
    Tile^.SrcY0 := sy0;
    Tile^.SrcX1 := sx1;
    Tile^.SrcY1 := sy1;
    Tile^.Valid := True;
    Result := True;
end;

{ Zeroes the upload counters so a caller can report a per-second average.
  Separate procedure rather than a property so it is obvious that it touches
  process globals and not one control. }
procedure GLStat_Reset_Uploads;
begin
  GLStat_UploadConvertMs := 0;
  GLStat_UploadTexMs := 0;
  GLStat_UploadBytes := 0;
  GLStat_UploadTiles := 0;
end;

function TGLPictureTiles.EnsureRegion(Host: TDrawEngineInterface_OpenGL;
  X0, Y0, X1, Y1: Integer): Boolean;
var
  ix0, iy0, ix1, iy1, ix, iy: Integer;
begin
  Result := False;
  if (FSource = nil) or (FGridX < 1) or (FGridY < 1) then
      exit;
  if X0 < 0 then
      X0 := 0;
  if Y0 < 0 then
      Y0 := 0;
  if X1 > FSourceWidth then
      X1 := FSourceWidth;
  if Y1 > FSourceHeight then
      Y1 := FSourceHeight;
  if (X1 <= X0) or (Y1 <= Y0) then
      exit;

  ix0 := X0 div FTileContent;
  iy0 := Y0 div FTileContent;
  ix1 := (X1 - 1) div FTileContent;
  iy1 := (Y1 - 1) div FTileContent;
  Result := True;
  for iy := iy0 to iy1 do
    for ix := ix0 to ix1 do
      if not UploadTile(Host, ix, iy) then
          Result := False;
end;

procedure TGLPictureTiles.ReleaseTextures(ContextIsCurrent: Boolean);
var
  i: Integer;
begin
  for i := 0 to Length(FTiles) - 1 do
    begin
      if FTiles[i].TextureID <> 0 then
        begin
          if ContextIsCurrent then
              glDeleteTextures(1, @FTiles[i].TextureID);
          FTiles[i].TextureID := 0;
        end;
      FTiles[i].Valid := False;
    end;
  SetLength(FTiles, 0);
  FSource := nil;
  FHostToken := nil;
end;

{ Marks every tile as out of date while keeping the GL texture objects, their
  storage and the grid.  This is what a source whose pixels changed needs - and
  a live video frame changes every single frame.  Releasing the textures instead
  made the renderer delete and re-create two texture objects plus their storage
  per frame; on a software rasterizer that reallocation costs more than the
  upload itself, and it was the difference between 10 and 25 pictures a second in
  the 907 demo.  Only a size or context change has to go through
  ReleaseTextures. }
procedure TGLPictureTiles.InvalidateTexels;
var
  i: Integer;
begin
  for i := 0 to Length(FTiles) - 1 do
      FTiles[i].Valid := False;
end;

{ ---------------------------------------------------------------------------- }
{ TDETexture_OpenGL                                                            }
{ ---------------------------------------------------------------------------- }

destructor TDETexture_OpenGL.Destroy;
begin
  if FTiles <> nil then
    begin
      if (GL_Current_Interface <> nil) and
         (GL_Current_Interface.HostToken = FUploadedContextToken) then
          FTiles.ReleaseTextures(True)
      else
          FTiles.ReleaseTextures(False);
      DisposeObject(FTiles);
      FTiles := nil;
    end;
  inherited Destroy;
end;

function TDETexture_OpenGL.TilesFor(Host: TDrawEngineInterface_OpenGL): TGLPictureTiles;
begin
  if FTiles = nil then
      FTiles := TGLPictureTiles.Create
  else if IsChanged or (FTiles.HostToken <> Host.HostToken) then
    begin
      { Texture content or context changed: drop the cached tiles.  This runs
        while DrawPicture executes, so the context is current. }
      FTiles.ReleaseTextures(FTiles.HostToken = Host.HostToken);
      IsChanged := False;
    end;
  if not FTiles.Prepare(Host, Self) then
      exit(nil);
  IsChanged := False;
  FUploadedContextToken := Host.HostToken;
  Result := FTiles;
end;

procedure TDETexture_OpenGL.Sync_Memory_To_GPU;
begin
  if GL_Current_Interface = nil then
      exit;
  if IsChanged then
      TilesFor(GL_Current_Interface);
end;

procedure TDETexture_OpenGL.ReleaseGPUMemory;
begin
  if FTiles <> nil then
    begin
      if (GL_Current_Interface <> nil) and
         (GL_Current_Interface.HostToken = FUploadedContextToken) then
          FTiles.ReleaseTextures(True)
      else
          FTiles.ReleaseTextures(False);
    end;
  IsChanged := True;
end;

{ ---------------------------------------------------------------------------- }
{ TDrawEngineInterface_OpenGL                                                  }
{ ---------------------------------------------------------------------------- }

constructor TDrawEngineInterface_OpenGL.Create;
begin
  inherited Create;
  FLineWidth := 1;
  FReady := False;
  FFont := nil;
  FHostToken := Pointer(Self);
  SetLength(FGlyphs, 65536);
  FillChar(FGlyphs[0], Length(FGlyphs) * SizeOf(TGLGlyphSlot), 0);
  FExternalTiles := TCore_ObjectList.Create(True);
  FTextCoordinates := TSoftRaster_TextCoordinate_List.Create;
  FMaxTextureSize := 0;
  InitFont;
end;

destructor TDrawEngineInterface_OpenGL.Destroy;
begin
  { A destructor cannot assume a current context; the presenter calls
    Release_All_GPU_Objects explicitly while it is current. }
  ReleaseFontPages(False);
  SetLength(FGlyphs, 0);
  DisposeObject(FExternalTiles);
  DisposeObject(FTextCoordinates);
  if FFont <> nil then
      DisposeObject(FFont);
  inherited Destroy;
end;

procedure TDrawEngineInterface_OpenGL.InitFont;
begin
  try
    FFont := TFontRaster.Create(Wait_SystemFont_Init);
    FReady := (FFont <> nil) and (FFont.Width > 0) and (FFont.Height > 0);
    if not FReady then
      begin
        FLastErrorText := 'system font is empty';
        DoStatus('Z.DrawEngine.LCL.OpenGL: system font is empty');
      end;
  except
    on E: Exception do
      begin
        FReady := False;
        FFont := nil;
        FLastErrorText := 'font init failed: ' + E.ClassName + ': ' + E.Message;
        DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
      end;
  end;
end;

procedure TDrawEngineInterface_OpenGL.Check(const StageName: SystemString);
var
  e: GLenum;
begin
  e := glGetError();
  if e <> GL_NO_ERROR then
    begin
      FLastGLError := e;
      inc(FGLErrorCount);
      FLastErrorText := 'GL error $' + IntToHex(e, 4) + ' at ' + StageName;
      DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
    end;
end;

function TDrawEngineInterface_OpenGL.MaxTextureSize: Integer;
var
  v: GLint;
begin
  if FMaxTextureSize < 1 then
    begin
      v := 0;
      glGetIntegerv(GL_MAX_TEXTURE_SIZE, @v);
      if v < 1 then
          v := 64;
      FMaxTextureSize := v;
    end;
  Result := FMaxTextureSize;
end;

function TDrawEngineInterface_OpenGL.GetFontPageSize: Integer;
begin
  { Every page shares the same size, so the last page is representative.  If
    nothing has been drawn yet, report the configured pool size. }
  if Length(FFontPages) > 0 then
      Result := FFontPages[High(FFontPages)].Size
  else
      Result := GL_FONT_PAGE_SIZE;
end;

function TDrawEngineInterface_OpenGL.GetHostToken: Pointer;
begin
  Result := FHostToken;
end;

procedure TDrawEngineInterface_OpenGL.SetSurfaceSize(AWidth, AHeight: Integer);
begin
  if AWidth < 1 then
      AWidth := 1;
  if AHeight < 1 then
      AHeight := 1;
  FSurfaceWidth := AWidth;
  FSurfaceHeight := AHeight;
  if FClipWidth < 1 then
      FClipWidth := AWidth;
  if FClipHeight < 1 then
      FClipHeight := AHeight;
end;

procedure TDrawEngineInterface_OpenGL.SetDesignSize(AW, AH: Integer);
begin
  if (AW < 1) or (AH < 1) then
    begin
      FDesignWidth := 0;
      FDesignHeight := 0;
    end
  else
    begin
      FDesignWidth := AW;
      FDesignHeight := AH;
    end;
end;

procedure TDrawEngineInterface_OpenGL.SetSize(r: TDERect);
begin
  FClipWidth := Round(RectWidth(r));
  FClipHeight := Round(RectHeight(r));
  if FClipWidth < 0 then
      FClipWidth := 0;
  if FClipHeight < 0 then
      FClipHeight := 0;
end;

procedure TDrawEngineInterface_OpenGL.SetLineWidth(w: TDEFloat);
begin
  FLineWidth := w;
end;

procedure TDrawEngineInterface_OpenGL.SetColor(const C: TDEColor);
begin
  glColor4f(Clamp01(C[0]), Clamp01(C[1]), Clamp01(C[2]), Clamp01(C[3]));
end;

procedure TDrawEngineInterface_OpenGL.ResetState;
begin
  glDisable(GL_DEPTH_TEST);
  glDisable(GL_CULL_FACE);
  glDisable(GL_LIGHTING);
  glDisable(GL_ALPHA_TEST);
  glDisable(GL_STENCIL_TEST);
  glDisable(GL_TEXTURE_2D);
  glDisable(GL_LINE_STIPPLE);
  glEnable(GL_BLEND);
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glEnable(GL_LINE_SMOOTH);
  glHint(GL_LINE_SMOOTH_HINT, GL_NICEST);
  glLineWidth(1);
  glColor4f(1, 1, 1, 1);
  glTexEnvi(GL_TEXTURE_ENV, GL_TEXTURE_ENV_MODE, GL_MODULATE);
  FLineWidth := 1;
end;

procedure TDrawEngineInterface_OpenGL.BeginDraw;
var
  ScaleX, ScaleY, Scale: Double;
  cw, ch, cx, cy: Integer;
begin
  if (FSurfaceWidth < 1) or (FSurfaceHeight < 1) then
      exit;

  { a frame never inherits a clip from the previous one }
  SetLength(FClipStack, 0);
  FClipNeed := False;

  Scale := 1;
  if (FDesignWidth > 0) and (FDesignHeight > 0) then
    begin
      { Design space: fit the whole design box into the surface, keep the
        aspect ratio, centre it, and let the letterbox bands stay black.
        Everything the engine draws is expressed in design units. }
      ScaleX := FSurfaceWidth / FDesignWidth;
      ScaleY := FSurfaceHeight / FDesignHeight;
      if ScaleX < ScaleY then
          Scale := ScaleX
      else
          Scale := ScaleY;
      FViewW := Round(FDesignWidth * Scale);
      FViewH := Round(FDesignHeight * Scale);
      if FViewW < 1 then
          FViewW := 1;
      if FViewH < 1 then
          FViewH := 1;
      FViewX := (FSurfaceWidth - FViewW) div 2;
      FViewY := (FSurfaceHeight - FViewH) div 2;
      FLastScale := Scale;

      { glViewport has a bottom-left origin, the design box a top-left one. }
      glViewport(FViewX, FSurfaceHeight - FViewY - FViewH, FViewW, FViewH);
      glMatrixMode(GL_PROJECTION);
      glLoadIdentity;
      glOrtho(0, FDesignWidth, FDesignHeight, 0, -1, 1);
      glMatrixMode(GL_MODELVIEW);
      glLoadIdentity;
    end
  else
    begin
      FViewX := 0;
      FViewY := 0;
      FViewW := FSurfaceWidth;
      FViewH := FSurfaceHeight;
      FLastScale := 1;
      glViewport(0, 0, FSurfaceWidth, FSurfaceHeight);
      glMatrixMode(GL_PROJECTION);
      glLoadIdentity;
      { Pixel exact 1:1 mapping, top-left origin, y grows downwards. }
      glOrtho(0, FSurfaceWidth, FSurfaceHeight, 0, -1, 1);
      glMatrixMode(GL_MODELVIEW);
      glLoadIdentity;
    end;

  { ResetState normally runs right before BeginDraw; setting the essential
    blend state here keeps BeginDraw usable on its own. }
  glEnable(GL_BLEND);
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glDisable(GL_TEXTURE_2D);
  glColor4f(1, 1, 1, 1);

  { Clip to the presented box first, then to the engine clip rect if that one
    is smaller.  FClip* uses the same units as the drawing commands, so the
    two cases only differ in how they are mapped to surface pixels. }
  cx := FViewX;
  cy := FViewY;
  cw := FViewW;
  ch := FViewH;
  if (FClipWidth > 0) and (FClipHeight > 0) then
    begin
      if FDesignWidth > 0 then
        begin
          if (FClipWidth < FDesignWidth) or (FClipHeight < FDesignHeight) then
            begin
              cw := Min(cw, Round(Min(FClipWidth, FDesignWidth) * Scale));
              ch := Min(ch, Round(Min(FClipHeight, FDesignHeight) * Scale));
            end;
        end
      else
        begin
          if (FClipWidth < FSurfaceWidth) or (FClipHeight < FSurfaceHeight) then
            begin
              cw := Min(cw, Min(FClipWidth, FSurfaceWidth));
              ch := Min(ch, Min(FClipHeight, FSurfaceHeight));
            end;
        end;
    end;
  if (FDesignWidth > 0) or (cx > 0) or (cy > 0) or
     (cw < FSurfaceWidth) or (ch < FSurfaceHeight) then
    begin
      glEnable(GL_SCISSOR_TEST);
      SetGLScissor(FSurfaceHeight, cx, cy, cw, ch);
    end
  else
      glDisable(GL_SCISSOR_TEST);

  FTextCoordinates.Clear;
end;

{ The scissor BeginDraw sets is the letterbox (plus the engine clip width and
  height, in drawing units).  A clip push has to stay inside all of that, so
  the base box is rebuilt here and then narrowed by the effective clip box.
  Nothing calls this until somebody actually pushes a clip, which is why the
  frames of projects that never push are untouched. }
procedure TDrawEngineInterface_OpenGL.ApplyClipScissor;
var
  cx, cy, cw, ch, x0, y0, x1, y1: Integer;
  cb: TDERect;
  s: TDEFloat;
begin
  if (FSurfaceWidth < 1) or (FSurfaceHeight < 1) then
      Exit;
  s := FLastScale;
  if s <= 0 then
      s := 1;

  cx := FViewX;
  cy := FViewY;
  cw := FViewW;
  ch := FViewH;
  if (FClipWidth > 0) and (FClipHeight > 0) then
    begin
      if FDesignWidth > 0 then
        begin
          if (FClipWidth < FDesignWidth) or (FClipHeight < FDesignHeight) then
            begin
              cw := Min(cw, Round(Min(FClipWidth, FDesignWidth) * s));
              ch := Min(ch, Round(Min(FClipHeight, FDesignHeight) * s));
            end;
        end
      else
        begin
          if (FClipWidth < FSurfaceWidth) or (FClipHeight < FSurfaceHeight) then
            begin
              cw := Min(cw, Min(FClipWidth, FSurfaceWidth));
              ch := Min(ch, Min(FClipHeight, FSurfaceHeight));
            end;
        end;
    end;

  if FClipNeed then
    begin
      cb := ClipBox;
      x0 := cx + Round(cb[0, 0] * s);
      y0 := cy + Round(cb[0, 1] * s);
      x1 := cx + Round(cb[1, 0] * s);
      y1 := cy + Round(cb[1, 1] * s);
      if x0 < cx then
          x0 := cx;
      if y0 < cy then
          y0 := cy;
      if x1 > cx + cw then
          x1 := cx + cw;
      if y1 > cy + ch then
          y1 := cy + ch;
      if (x1 <= x0) or (y1 <= y0) then
        begin
          { fully clipped: a zero sized scissor blocks every fragment }
          glEnable(GL_SCISSOR_TEST);
          glScissor(0, 0, 0, 0);
          Exit;
        end;
      cx := x0;
      cy := y0;
      cw := x1 - x0;
      ch := y1 - y0;
    end;

  if (FDesignWidth > 0) or (cx > 0) or (cy > 0) or
    (cw < FSurfaceWidth) or (ch < FSurfaceHeight) then
    begin
      glEnable(GL_SCISSOR_TEST);
      SetGLScissor(FSurfaceHeight, cx, cy, cw, ch);
    end
  else
      glDisable(GL_SCISSOR_TEST);
end;

procedure TDrawEngineInterface_OpenGL.PushClip(const r: TDERect);
begin
  inherited PushClip(r);
  ApplyClipScissor;
end;

procedure TDrawEngineInterface_OpenGL.PopClip;
begin
  inherited PopClip;
  ApplyClipScissor;
end;

procedure TDrawEngineInterface_OpenGL.ResetClip;
begin
  inherited ResetClip;
  ApplyClipScissor;
end;

procedure TDrawEngineInterface_OpenGL.EndDraw;
begin
  glDisable(GL_TEXTURE_2D);
  glDisable(GL_LINE_STIPPLE);
  glDisable(GL_SCISSOR_TEST);
  glColor4f(1, 1, 1, 1);
  glFlush;
end;

procedure TDrawEngineInterface_OpenGL.Flush;
begin
  glFlush;
end;

function TDrawEngineInterface_OpenGL.CurrentScreenSize: TDEVec;
begin
  Result[0] := FClipWidth;
  Result[1] := FClipHeight;
end;

function TDrawEngineInterface_OpenGL.ReadyOK: Boolean;
begin
  Result := FReady;
end;

function TDrawEngineInterface_OpenGL.GetTextSize(const Text: SystemString;
  Size: TDEFloat): TDEVec;
var
  v: TVec2;
begin
  Result[0] := 0;
  Result[1] := 0;
  if (not FReady) or (FFont = nil) or (Size <= 0) then
      exit;
  { Identical to TMRaster.TextSize: fixed height bitmap font scaled by
    Size / FontSize. }
  v := FFont.TextSize(Text);
  v := Vec2Mul(v, Size / FFont.FontSize);
  Result[0] := v[0];
  Result[1] := v[1];
end;

{ Same glyph atlas, same scaling as GetTextSize; only the cell box is replaced
  by the ink box, so the raster and GL backends report identical ink numbers. }
function TDrawEngineInterface_OpenGL.GetTextInkSize(const Text: SystemString;
  Size: TDEFloat): TDEVec;
var
  v: TVec2;
  t: TGeoFloat;
begin
  Result[0] := 0;
  Result[1] := 0;
  if (not FReady) or (FFont = nil) or (Size <= 0) then
      exit;
  v := FFont.TextInkSize(Text, t);
  v := Vec2Mul(v, Size / FFont.FontSize);
  Result[0] := v[0];
  Result[1] := v[1];
end;

function TDrawEngineInterface_OpenGL.GetTextInkTop(const Text: SystemString;
  Size: TDEFloat): TDEFloat;
var
  v: TVec2;
begin
  Result := 0;
  if (not FReady) or (FFont = nil) or (Size <= 0) then
      exit;
  v := FFont.TextInkSize(Text, Result);
  Result := Result * (Size / FFont.FontSize);
end;

procedure TDrawEngineInterface_OpenGL.StrokePolyline(const Pts: array of TVec2;
  Closed: Boolean; const C: TDEColor);
var
  n, i, j, prev, nxt, segments: Integer;
  width, half, denom, k: Double;
  d0, d1, n0, n1, bis, m: TVec2;
  leftPts, rightPts: array of TVec2;

  procedure SetOffset(AIndex: Integer; const AOffset: TVec2);
  begin
    leftPts[AIndex] := GLVecAdd(Pts[AIndex], AOffset);
    rightPts[AIndex] := GLVecSub(Pts[AIndex], AOffset);
  end;

begin
  n := Length(Pts);
  if n < 2 then
      exit;

  { Agg strokes a centreline; the GL driver line width is only a hint and is
    clamped on many 1.1 implementations.  Emit an explicit triangle band with
    miter joints instead, so the requested width is always the painted width
    and joins are filled without gaps. }
  width := FLineWidth;
  if width < 1 then
      width := 1;
  half := width * 0.5;

  SetLength(leftPts, n);
  SetLength(rightPts, n);

  for i := 0 to n - 1 do
    begin
      if Closed then
        begin
          prev := (i + n - 1) mod n;
          nxt := (i + 1) mod n;
        end
      else
        begin
          prev := i - 1;
          nxt := i + 1;
        end;

      if (not Closed) and (i = 0) then
        begin
          d0 := GLNormalize(GLVecSub(Pts[1], Pts[0]));
          n0[0] := -d0[1];
          n0[1] := d0[0];
          m := GLVecMul(n0, half);
        end
      else if (not Closed) and (i = n - 1) then
        begin
          d0 := GLNormalize(GLVecSub(Pts[n - 1], Pts[n - 2]));
          n0[0] := -d0[1];
          n0[1] := d0[0];
          m := GLVecMul(n0, half);
        end
      else
        begin
          d0 := GLNormalize(GLVecSub(Pts[i], Pts[prev]));
          d1 := GLNormalize(GLVecSub(Pts[nxt], Pts[i]));
          n0[0] := -d0[1];
          n0[1] := d0[0];
          n1[0] := -d1[1];
          n1[1] := d1[0];
          bis := GLVecAdd(n0, n1);
          if GLLen(bis) < 0.05 then
            begin
              { A 180 degree reversal has no miter; keep the incoming normal. }
              m := GLVecMul(n0, half);
            end
          else
            begin
              bis := GLNormalize(bis);
              denom := GLDot(bis, n0);
              if denom < 0.05 then
                  denom := 0.05;
              k := half / denom;
              { Agg's default miter limit is four times the line width. }
              if k > half * 4 then
                  k := half * 4;
              m := GLVecMul(bis, k);
            end;
        end;
      SetOffset(i, m);
    end;

  if Closed then
      segments := n
  else
      segments := n - 1;

  SetColor(C);
  glDisable(GL_TEXTURE_2D);
  glBegin(GL_QUADS);
  for i := 0 to segments - 1 do
    begin
      j := (i + 1) mod n;
      glVertex2f(leftPts[i][0], leftPts[i][1]);
      glVertex2f(leftPts[j][0], leftPts[j][1]);
      glVertex2f(rightPts[j][0], rightPts[j][1]);
      glVertex2f(rightPts[i][0], rightPts[i][1]);
    end;
  glEnd;
end;

procedure TDrawEngineInterface_OpenGL.DrawDotLine(pt1, pt2: TDEVec; COLOR: TDEColor);
var
  delta, dashP0, dashP1: TVec2;
  length_, pos, dashLen, gapLen, tail: Double;
  seg: array[0..1] of TVec2;
begin
  Inc(FDrawCallCount);
  delta := GLVecSub(pt2, pt1);
  length_ := GLLen(delta);
  if length_ < 1E-9 then
    begin
      FLastPrimitive := 'dotline';
      exit;
    end;

  { Real dashes instead of GL_LINE_STIPPLE: stipple is driver dependent, gets
    ignored by some 1.1 implementations and does not scale with line width. }
  dashLen := Max(2.0, FLineWidth * 2);
  gapLen := Max(2.0, FLineWidth * 1.5);
  delta := GLNormalize(delta);
  pos := 0;
  while pos < length_ do
    begin
      tail := Min(pos + dashLen, length_);
      dashP0 := GLVecAdd(pt1, GLVecMul(delta, pos));
      dashP1 := GLVecAdd(pt1, GLVecMul(delta, tail));
      seg[0] := dashP0;
      seg[1] := dashP1;
      StrokePolyline(seg, False, COLOR);
      pos := tail + gapLen;
    end;
  FLastPrimitive := 'dotline';
end;

procedure TDrawEngineInterface_OpenGL.DrawLine(pt1, pt2: TDEVec; COLOR: TDEColor);
var
  pts: array[0..1] of TVec2;
begin
  Inc(FDrawCallCount);
  pts[0] := pt1;
  pts[1] := pt2;
  StrokePolyline(pts, False, COLOR);
  FLastPrimitive := 'line';
end;

procedure TDrawEngineInterface_OpenGL.DrawRect(r: TDERect; Angle: TDEFloat;
  COLOR: TDEColor);
var
  q: TV2Rect4;
  pts: array[0..3] of TVec2;
begin
  Inc(FDrawCallCount);
  q := TV2Rect4.Init(r, Angle);
  pts[0] := q.LeftTop;
  pts[1] := q.RightTop;
  pts[2] := q.RightBottom;
  pts[3] := q.LeftBottom;
  StrokePolyline(pts, True, COLOR);
  FLastPrimitive := 'rect';
end;

procedure TDrawEngineInterface_OpenGL.FillRect(r: TDERect; Angle: TDEFloat;
  COLOR: TDEColor);
var
  q: TV2Rect4;
begin
  Inc(FDrawCallCount);
  q := TV2Rect4.Init(r, Angle);
  glDisable(GL_TEXTURE_2D);
  SetColor(COLOR);
  glBegin(GL_QUADS);
  glVertex2f(q.LeftTop[0], q.LeftTop[1]);
  glVertex2f(q.RightTop[0], q.RightTop[1]);
  glVertex2f(q.RightBottom[0], q.RightBottom[1]);
  glVertex2f(q.LeftBottom[0], q.LeftBottom[1]);
  glEnd;
  FLastPrimitive := 'fillrect';
end;

procedure TDrawEngineInterface_OpenGL.DrawEllipse(r: TDERect; COLOR: TDEColor);
var
  cx, cy, rx, ry: Double;
  i, n: Integer;
  a: Double;
  pts: TArrayVec2;
begin
  Inc(FDrawCallCount);
  cx := (r[0, 0] + r[1, 0]) * 0.5;
  cy := (r[0, 1] + r[1, 1]) * 0.5;
  rx := Abs(r[1, 0] - r[0, 0]) * 0.5;
  ry := Abs(r[1, 1] - r[0, 1]) * 0.5;
  if (rx <= 0) or (ry <= 0) then
      exit;
  { Segment count follows the radius so small ellipses stay cheap and large
    ones stay smooth; the outline is then stroked as a closed band. }
  n := Round(Max(rx, ry) * 1.2);
  if n < 32 then
      n := 32
  else if n > 256 then
      n := 256;
  SetLength(pts, n);
  for i := 0 to n - 1 do
    begin
      a := 2 * Pi * i / n;
      pts[i][0] := cx + rx * Cos(a);
      pts[i][1] := cy + ry * Sin(a);
    end;
  StrokePolyline(pts, True, COLOR);
  SetLength(pts, 0);
  FLastPrimitive := 'ellipse';
end;

procedure TDrawEngineInterface_OpenGL.FillEllipse(r: TDERect; COLOR: TDEColor);
var
  cx, cy, rx, ry: Double;
  i, n: Integer;
  a0, a1: Double;
begin
  Inc(FDrawCallCount);
  cx := (r[0, 0] + r[1, 0]) * 0.5;
  cy := (r[0, 1] + r[1, 1]) * 0.5;
  rx := Abs(r[1, 0] - r[0, 0]) * 0.5;
  ry := Abs(r[1, 1] - r[0, 1]) * 0.5;
  if (rx <= 0) or (ry <= 0) then
      exit;
  n := Round(Max(rx, ry) * 1.2);
  if n < 32 then
      n := 32
  else if n > 256 then
      n := 256;
  glDisable(GL_TEXTURE_2D);
  SetColor(COLOR);
  { Explicit triangles instead of GL_TRIANGLE_FAN.  The GDI Generic 1.1
    driver produced a stray colour wedge for one fan configuration; an
    indexed triangle list has no implicit first-vertex state and is equally
    cheap for the 32..256 segments used here. }
  glBegin(GL_TRIANGLES);
  for i := 0 to n - 1 do
    begin
      a0 := 2 * Pi * i / n;
      a1 := 2 * Pi * (i + 1) / n;
      glVertex2f(cx, cy);
      glVertex2f(cx + rx * Cos(a0), cy + ry * Sin(a0));
      glVertex2f(cx + rx * Cos(a1), cy + ry * Sin(a1));
    end;
  glEnd;
  FLastPrimitive := 'fillellipse';
end;

function PolygonArea2(const Poly: TArrayVec2): Double;
var
  i, n, j: Integer;
begin
  Result := 0;
  n := Length(Poly);
  if n < 3 then
      exit;
  j := n - 1;
  for i := 0 to n - 1 do
    begin
      Result := Result + (Poly[j][0] * Poly[i][1] - Poly[i][0] * Poly[j][1]);
      j := i;
    end;
end;

function PointInTriangle(const P, A, B, C: TVec2): Boolean;
var
  d1, d2, d3: Double;
  neg, pos: Boolean;
begin
  d1 := (P[0] - B[0]) * (A[1] - B[1]) - (A[0] - B[0]) * (P[1] - B[1]);
  d2 := (P[0] - C[0]) * (B[1] - C[1]) - (B[0] - C[0]) * (P[1] - C[1]);
  d3 := (P[0] - A[0]) * (C[1] - A[1]) - (C[0] - A[0]) * (P[1] - A[1]);
  neg := (d1 < -1E-9) or (d2 < -1E-9) or (d3 < -1E-9);
  pos := (d1 > 1E-9) or (d2 > 1E-9) or (d3 > 1E-9);
  Result := not (neg and pos);
end;

procedure TDrawEngineInterface_OpenGL.EmitTriangle(const A, B, C: TVec2);
begin
  glVertex2f(A[0], A[1]);
  glVertex2f(B[0], B[1]);
  glVertex2f(C[0], C[1]);
end;

{ Ear clipping for simple polygons.  Z's raster engine fills concave polygons
  correctly through Agg, so a naive fan would not be equivalent. }
procedure TDrawEngineInterface_OpenGL.EmitFilledPolygon(const Poly: TArrayVec2);
var
  idx: array of Integer;
  n, cnt, i, prev, cur, nxt, k, tmp: Integer;
  guard: Integer;
  ax, ay, bx, by, cross: Double;
  ok: Boolean;
begin
  n := Length(Poly);
  if n < 3 then
      exit;
  SetLength(idx, n);
  for i := 0 to n - 1 do
      idx[i] := i;
  if PolygonArea2(Poly) <= 0 then
    begin
      for i := 0 to (n div 2) - 1 do
        begin
          tmp := idx[i];
          idx[i] := idx[n - 1 - i];
          idx[n - 1 - i] := tmp;
        end;
    end;

  cnt := n;
  guard := 0;
  while cnt > 3 do
    begin
      ok := False;
      for i := 0 to cnt - 1 do
        begin
          prev := idx[(i + cnt - 1) mod cnt];
          cur := idx[i];
          nxt := idx[(i + 1) mod cnt];
          ax := Poly[cur][0] - Poly[prev][0];
          ay := Poly[cur][1] - Poly[prev][1];
          bx := Poly[nxt][0] - Poly[cur][0];
          by := Poly[nxt][1] - Poly[cur][1];
          cross := ax * by - ay * bx;
          if cross <= 1E-9 then
              continue;   // reflex or collinear
          ok := True;
          for k := 0 to cnt - 1 do
            begin
              if (idx[k] = prev) or (idx[k] = cur) or (idx[k] = nxt) then
                  continue;
              if PointInTriangle(Poly[idx[k]], Poly[prev], Poly[cur], Poly[nxt]) then
                begin
                  ok := False;
                  break;
                end;
            end;
          if ok then
            begin
              EmitTriangle(Poly[prev], Poly[cur], Poly[nxt]);
              for k := i to cnt - 2 do
                  idx[k] := idx[k + 1];
              dec(cnt);
              break;
            end;
        end;
      if not ok then
        begin
          { Degenerate or self intersecting: fall back to a fan so at least
            the shape is visible, and keep the fact visible in diagnostics. }
          for i := 1 to cnt - 2 do
              EmitTriangle(Poly[idx[0]], Poly[idx[i]], Poly[idx[i + 1]]);
          exit;
        end;
      inc(guard);
      if guard > n * 4 then
          exit;
    end;
  if cnt = 3 then
      EmitTriangle(Poly[idx[0]], Poly[idx[1]], Poly[idx[2]]);
end;

function TDrawEngineInterface_OpenGL.TessellatePolygon(const Poly: TArrayVec2): Boolean;
var
  tess: PGLUtesselator;
  pts: array of TGLTessPoint;
  i, n: Integer;
begin
  Result := False;
  n := Length(Poly);
  if n < 3 then
      exit;

  { GLU is the mature polygon tessellator that ships with every Windows
    OpenGL installation.  Its NONZERO winding rule matches Agg's default fill
    rule and handles concave and self-intersecting outlines; hand written ear
    clipping only covers simple polygons. }
  tess := gluNewTess();
  if tess = nil then
      exit;

  try
    gluTessProperty(tess, GLU_TESS_WINDING_RULE, GLU_TESS_WINDING_NONZERO);
    gluTessCallback(tess, GLU_TESS_BEGIN, TCallback(@GLTessBeginCB));
    gluTessCallback(tess, GLU_TESS_END, TCallback(@GLTessEndCB));
    gluTessCallback(tess, GLU_TESS_VERTEX, TCallback(@GLTessVertexCB));
    gluTessCallback(tess, GLU_TESS_COMBINE, TCallback(@GLTessCombineCB));
    gluTessCallback(tess, GLU_TESS_ERROR, TCallback(@GLTessErrorCB));
    GLTessFailed := False;
    GLTessErrorCode := 0;
    GLTessCombined := nil;

    SetLength(pts, n);
    for i := 0 to n - 1 do
      begin
        pts[i].X := Poly[i][0];
        pts[i].Y := Poly[i][1];
        pts[i].Z := 0;
      end;

    gluTessBeginPolygon(tess, nil);
    gluTessBeginContour(tess);
    for i := 0 to n - 1 do
        { The coordinate triple lives in the same persistent record as the
          vertex payload, so no temporary coordinate buffer can be reused under
          the tessellator's feet. }
        gluTessVertex(tess, PGLdouble(@pts[i].X), @pts[i]);
    gluTessEndContour(tess);

    { The GLU begin/end callbacks own the glBegin/glEnd pair.  Wrapping this
      call in another glBegin would be a nested begin and corrupt output. }
    gluTessEndPolygon(tess);

    for i := 0 to High(GLTessCombined) do
        Dispose(GLTessCombined[i]);
    GLTessCombined := nil;

    if GLTessFailed then
      begin
        FLastErrorText := 'polygon tessellation failed: $' + IntToHex(GLTessErrorCode, 4);
        DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
      end;
    Result := True;
  finally
    gluDeleteTess(tess);
  end;
end;

procedure TDrawEngineInterface_OpenGL.FillPolygon(PolygonBuff: TArrayVec2;
  COLOR: TDEColor);
begin
  Inc(FDrawCallCount);
  if Length(PolygonBuff) < 3 then
      exit;
  glDisable(GL_TEXTURE_2D);
  SetColor(COLOR);
  if not TessellatePolygon(PolygonBuff) then
    begin
      { GLU is part of Windows, but keep a deterministic fallback for a minimal
        runtime that lacks glu32.dll.  It only fills simple polygons correctly. }
      FLastPolygonTessellator := 'ear-clip-fallback';
      glBegin(GL_TRIANGLES);
      EmitFilledPolygon(PolygonBuff);
      glEnd;
    end
  else
    FLastPolygonTessellator := 'GLU';
  FLastPrimitive := 'fillpolygon';
end;

{ ---------------------------------------------------------------------------- }
{ font atlas                                                                   }
{ ---------------------------------------------------------------------------- }

procedure TDrawEngineInterface_OpenGL.ReleaseFontPages(ContextIsCurrent: Boolean);
var
  i: Integer;
begin
  for i := 0 to Length(FFontPages) - 1 do
    begin
      if FFontPages[i].TextureID <> 0 then
        begin
          if ContextIsCurrent then
              glDeleteTextures(1, @FFontPages[i].TextureID);
          FFontPages[i].TextureID := 0;
        end;
    end;
  SetLength(FFontPages, 0);
  FFontPageCount := 0;
  if Length(FGlyphs) > 0 then
      FillChar(FGlyphs[0], Length(FGlyphs) * SizeOf(TGLGlyphSlot), 0);
  FGlyphCount := 0;
end;

{ Shelf allocator.  Returns the page and the content position of a
  GlyphW x GlyphH patch plus its transparent border. }
function TDrawEngineInterface_OpenGL.AllocGlyph(GlyphW, GlyphH: Integer;
  out PageIndex, X, Y: Integer): Boolean;
var
  size, needW, needH, i: Integer;
  buf: PByte;
  bytes: PtrUInt;
begin
  Result := False;
  PageIndex := -1;
  X := 0;
  Y := 0;
  needW := GlyphW + 2 * GL_TEX_BORDER;
  needH := GlyphH + 2 * GL_TEX_BORDER;
  { The pool contract is fixed size pages.  Never double the texture: that
    would silently turn a 256x256 pool into a different atlas and break the
    documented memory budget.  GL_MAX_TEXTURE_SIZE below 256 is the only case
    where the page has to be smaller, and such a driver cannot honour the
    contract at all. }
  size := GL_FONT_PAGE_SIZE;
  if size > MaxTextureSize then
      size := MaxTextureSize;
  if (needW > size) or (needH > size) then
    begin
      FLastErrorText := Format('glyph %dx%d does not fit a %dx%d font pool page',
        [GlyphW, GlyphH, size, size]);
      DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
      exit;
    end;

  if Length(FFontPages) > 0 then
    begin
      i := Length(FFontPages) - 1;
      if FFontPages[i].Size = size then
        begin
          X := FFontPages[i].NextX;
          Y := FFontPages[i].ShelfY;
          if X + needW > size - GL_TEX_BORDER then
            begin
              { start a new shelf }
              X := GL_TEX_BORDER;
              Y := FFontPages[i].ShelfY + FFontPages[i].RowHeight + GL_TEX_BORDER;
              if Y + needH <= size - GL_TEX_BORDER then
                begin
                  FFontPages[i].ShelfY := Y;
                  FFontPages[i].RowHeight := 0;
                end
              else
                  i := -1;   // page full, fall through to a new page
            end;
          if i >= 0 then
            begin
              FFontPages[i].NextX := X + needW;
              if needH - 2 * GL_TEX_BORDER > FFontPages[i].RowHeight then
                  FFontPages[i].RowHeight := needH - 2 * GL_TEX_BORDER;
              PageIndex := i;
              Result := True;
              exit;
            end;
        end;
    end;

  { create a fresh page }
  i := Length(FFontPages);
  SetLength(FFontPages, i + 1);
  FFontPages[i].TextureID := 0;
  FFontPages[i].Size := size;
  FFontPages[i].ShelfY := GL_TEX_BORDER;
  FFontPages[i].NextX := GL_TEX_BORDER;
  FFontPages[i].RowHeight := 0;

  glGenTextures(1, @FFontPages[i].TextureID);
  glBindTexture(GL_TEXTURE_2D, FFontPages[i].TextureID);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP);
  { Zero filled init keeps untouched texels fully transparent. }
  bytes := PtrUInt(size) * PtrUInt(size) * 4;
  GetMem(buf, bytes);
  try
    FillChar(buf^, bytes, 0);
    glPixelStorei(GL_UNPACK_ALIGNMENT, 1);
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, size, size, 0,
      GL_RGBA, GL_UNSIGNED_BYTE, buf);
    Check('create font page');
  finally
    FreeMem(buf);
  end;
  inc(FFontPageCount);

  X := GL_TEX_BORDER;
  Y := GL_TEX_BORDER;
  FFontPages[i].NextX := X + needW;
  FFontPages[i].RowHeight := needH - 2 * GL_TEX_BORDER;
  PageIndex := i;
  Result := True;
end;

function TDrawEngineInterface_OpenGL.EnsureGlyph(Code: Word): Integer;
var
  slot: PGLGlyphSlot;
  box: TRect;
  gw, gh, x, y, dx, dy, sx, sy: Integer;
  page: Integer;
  buf: PByte;
  dst: PByte;
  bits: PGLFontBits;
  atlasW, atlasH: Integer;
  cov: Byte;
begin
  Result := -1;
  if (not FReady) or (FFont = nil) then
      exit;
  slot := @FGlyphs[Code];
  if slot^.Ready then
    begin
      if slot^.Page < 0 then
          exit(-1);
      exit(slot^.Page);
    end;

  if not FFont.ValidChar(TGLFontChar(Code)) then
    begin
      slot^.Ready := True;
      slot^.Page := -1;
      exit(-1);
    end;
  box := FFont.GetBox(TGLFontChar(Code));
  if (box.Right - box.Left <= 0) or (box.Bottom - box.Top <= 0) then
    begin
      { blank glyph such as a space }
      slot^.Ready := True;
      slot^.Page := -1;
      exit(-1);
    end;

  gw := (box.Right - box.Left) + 1;
  gh := (box.Bottom - box.Top) + 1;
  if not AllocGlyph(gw, gh, page, x, y) then
    begin
      { Remember the failure so a long text run does not retry (and log) the
        same oversized glyph for every frame. }
      slot^.Ready := True;
      slot^.Page := -1;
      exit;
    end;

  { Build an RGBA patch: white RGB, coverage in alpha. }
  GetMem(buf, PtrUInt(gw) * PtrUInt(gh) * 4);
  try
    bits := FFont.BitRaster;
    atlasW := FFont.Width;
    atlasH := FFont.Height;
    dst := buf;
    for dy := 0 to gh - 1 do
      begin
        sy := box.Top + dy;
        if sy < 0 then
            sy := 0
        else if sy >= atlasH then
            sy := atlasH - 1;
        for dx := 0 to gw - 1 do
          begin
            sx := box.Left + dx;
            if sx < 0 then
                sx := 0
            else if sx >= atlasW then
                sx := atlasW - 1;
            cov := bits^[sy * atlasW + sx];
            dst[0] := 255;
            dst[1] := 255;
            dst[2] := 255;
            dst[3] := cov;
            inc(dst, 4);
          end;
      end;

    glBindTexture(GL_TEXTURE_2D, FFontPages[page].TextureID);
    glPixelStorei(GL_UNPACK_ALIGNMENT, 1);
    glTexSubImage2D(GL_TEXTURE_2D, 0, x, y, gw, gh,
      GL_RGBA, GL_UNSIGNED_BYTE, buf);
    Check('upload glyph');
  finally
    FreeMem(buf);
  end;

  slot^.Page := page;
  slot^.U0 := x / FFontPages[page].Size;
  slot^.V0 := y / FFontPages[page].Size;
  slot^.U1 := (x + gw) / FFontPages[page].Size;
  slot^.V1 := (y + gh) / FFontPages[page].Size;
  slot^.PixW := gw;
  slot^.PixH := gh;
  slot^.Ready := True;
  inc(FGlyphCount);
  Result := page;
end;

procedure TDrawEngineInterface_OpenGL.BindFontPage(PageIndex: Integer);
begin
  if (PageIndex < 0) or (PageIndex >= Length(FFontPages)) then
      exit;
  glEnable(GL_TEXTURE_2D);
  glBindTexture(GL_TEXTURE_2D, FFontPages[PageIndex].TextureID);
  glTexEnvi(GL_TEXTURE_ENV, GL_TEXTURE_ENV_MODE, GL_MODULATE);
end;

procedure TDrawEngineInterface_OpenGL.DrawTexturedQuad(const Corners: TV2Rect4;
  U0, V0, U1, V1: Single);
begin
  glBegin(GL_QUADS);
  glTexCoord2f(U0, V0); glVertex2f(Corners.LeftTop[0], Corners.LeftTop[1]);
  glTexCoord2f(U1, V0); glVertex2f(Corners.RightTop[0], Corners.RightTop[1]);
  glTexCoord2f(U1, V1); glVertex2f(Corners.RightBottom[0], Corners.RightBottom[1]);
  glTexCoord2f(U0, V1); glVertex2f(Corners.LeftBottom[0], Corners.LeftBottom[1]);
  glEnd;
end;

procedure TDrawEngineInterface_OpenGL.DrawTexturedQuadUV(const P0, P1, P2, P3: TVec2;
  U0, V0, U1, V1: Single);
begin
  glBegin(GL_QUADS);
  glTexCoord2f(U0, V0); glVertex2f(P0[0], P0[1]);
  glTexCoord2f(U1, V0); glVertex2f(P1[0], P1[1]);
  glTexCoord2f(U1, V1); glVertex2f(P2[0], P2[1]);
  glTexCoord2f(U0, V1); glVertex2f(P3[0], P3[1]);
  glEnd;
end;

procedure TDrawEngineInterface_OpenGL.DrawText(Shadow: Boolean; Text: SystemString;
  Size: TDEFloat; r: TDERect; COLOR: TDEColor; center: Boolean;
  RotateVec: TDEVec; Angle: TDEFloat);
var
  UText: TUPascalString;
  vSiz: TVec2;
  x, y: TDEFloat;
  DrawCoordinate, BoundBoxCoordinate: TArrayV2R4;
  i, n, lastPage: Integer;
  c: TGLFontChar;
  code: Word;
  slot: PGLGlyphSlot;
  info: TSoftRaster_TextCoordinate;
  sc: Single;
begin
  Inc(FDrawCallCount);
  if (not FReady) or (FFont = nil) then
      exit;
  if Size <= 0 then
      exit;
  UText := Text;
  n := UText.L;
  if n < 1 then
      exit;

  sc := Size / FFont.FontSize;
  vSiz := FFont.TextSize(UText);
  vSiz := Vec2Mul(vSiz, sc);
  if center then
    begin
      x := r[0, 0] + (RectWidth(r) - vSiz[0]) * 0.5;
      y := r[0, 1] + (RectHeight(r) - vSiz[1]) * 0.5;
    end
  else
    begin
      x := r[0, 0];
      y := r[0, 1];
    end;

  { Integer snapping matches TDrawEngine_Raster so both renderers place
    glyphs on identical pixels. }
  FFont.ComputeDrawCoordinate(UText, Round(x), Round(y), RotateVec,
    Angle, Size, DrawCoordinate, BoundBoxCoordinate);

  SetColor(COLOR);
  lastPage := -1;
  for i := 1 to n do
    begin
      c := UText[i];
      code := Word(c);
      if (code = 10) or (code = 9) or (code = 13) then
          continue;
      slot := @FGlyphs[code];
      if not slot^.Ready then
        begin
          if EnsureGlyph(code) < 0 then
              continue;
        end;
      if (slot^.Page < 0) or (slot^.PixW <= 1) or (slot^.PixH <= 1) then
          continue;
      if slot^.Page <> lastPage then
        begin
          BindFontPage(slot^.Page);
          lastPage := slot^.Page;
        end;
      DrawTexturedQuad(DrawCoordinate[i - 1], slot^.U0, slot^.V0, slot^.U1, slot^.V1);
    end;
  if lastPage >= 0 then
      glDisable(GL_TEXTURE_2D);
  FLastPrimitive := 'text';

  { Record per character boxes exactly like TDrawEngine_Raster, but index the
    characters through TUPascalString so multi byte UTF-8 is handled correctly
    (the raster implementation indexes the AnsiString by byte here). }
  if not Shadow then
    begin
      for i := 0 to n - 1 do
        begin
          { TSoftRaster_TextCoordinate.C is a single byte; wide characters
            are truncated exactly like the raster engine does. }
          info.C := SystemChar(Ord(UText[i + 1]) and $FF);
          info.DrawBox := DrawCoordinate[i];
          info.BoundBox := BoundBoxCoordinate[i];
          FTextCoordinates.Add(info);
        end;
    end;
end;

{ ---------------------------------------------------------------------------- }
{ picture rendering                                                            }
{ ---------------------------------------------------------------------------- }

function TDrawEngineInterface_OpenGL.TilesForRaster(t: TMRaster): TGLPictureTiles;
var
  i: Integer;
  item: TGLPictureTiles;
begin
  Result := nil;
  if t = nil then
      exit;
  if t is TDETexture_OpenGL then
      exit(TDETexture_OpenGL(t).TilesFor(Self));

  { External raster: one tile container per instance.  Rasters offer no free
    notification, so a caller that frees one must call Invalidate_Texture. }
  for i := 0 to FExternalTiles.Count - 1 do
    begin
      item := TGLPictureTiles(FExternalTiles[i]);
      if item.Source = t then
        begin
          if t.IsChanged or (item.HostToken <> HostToken) then
            begin
              { Context changed: the old texture names are void, so everything
                goes.  Pixels changed: keep the objects, re-send the texels. }
              if item.HostToken <> HostToken then
                  item.ReleaseTextures(False)
              else
                  item.InvalidateTexels;
              t.IsChanged := False;
            end;
          if item.Prepare(Self, t) then
              exit(item);
          exit(nil);
        end;
    end;

  item := TGLPictureTiles.Create;
  if item.Prepare(Self, t) then
    begin
      FExternalTiles.Add(item);
      t.IsChanged := False;
      Result := item;
    end
  else
      DisposeObject(item);
end;

procedure TDrawEngineInterface_OpenGL.Invalidate_Texture(t: TCore_Object);
var
  i: Integer;
begin
  if (t = nil) or (FExternalTiles = nil) then
      exit;
  for i := FExternalTiles.Count - 1 downto 0 do
    if TGLPictureTiles(FExternalTiles[i]).Source = t then
      begin
        TGLPictureTiles(FExternalTiles[i]).ReleaseTextures(True);
        FExternalTiles.Delete(i);
      end;
  if t is TMRaster then
      TMRaster(t).IsChanged := True;
end;

procedure TDrawEngineInterface_OpenGL.DrawPicture(Shadow: Boolean;
  t: TCore_Object; Sour, Dest: TDE4V; Alpha: TDEFloat);
var
  ras: TMRaster;
  tiles: TGLPictureTiles;
  src, dst: TDE4V;
  dstQ, srcQ: TV2Rect4;
  sx0, sy0, sx1, sy1: Integer;
  ix0, iy0, ix1, iy1, ix, iy: Integer;
  tile: PGLPictureTile;
  fw, fh: Double;
  srcLeft0, srcTop0: Double;
  outP: array[0..3] of TVec2;
  u0, v0, u1, v1: Single;
  px0, py0, px1, py1: Integer;
  mapU0, mapV0, mapU1, mapV1: Double;
  bboxL, bboxT, bboxR, bboxB: Double;
  tu, tv: Single;

  function UOf(PixelX: Double): Single;
  begin
    tu := tile^.U0 + (PixelX - tile^.SrcX0) / (tile^.SrcX1 - tile^.SrcX0) *
      (tile^.U1 - tile^.U0);
    if tu < tile^.U0 then
        tu := tile^.U0
    else if tu > tile^.U1 then
        tu := tile^.U1;
    Result := tu;
  end;

  function VOf(PixelY: Double): Single;
  begin
    tv := tile^.V0 + (PixelY - tile^.SrcY0) / (tile^.SrcY1 - tile^.SrcY0) *
      (tile^.V1 - tile^.V0);
    if tv < tile^.V0 then
        tv := tile^.V0
    else if tv > tile^.V1 then
        tv := tile^.V1;
    Result := tv;
  end;

begin
  Inc(FDrawCallCount);
  if Alpha <= 0 then
      exit;
  if t = nil then
    begin
      FLastErrorText := 'DrawPicture: nil object';
      DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
      exit;
    end;
  if not (t is TMRaster) then
    begin
      FLastErrorText := 'DrawPicture: unsupported object ' + t.ClassName;
      DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
      exit;
    end;

  ras := TMRaster(t);
  if (ras.Width <= 0) or (ras.Height <= 0) then
      exit;
  if t is TDETexture then
      TDETexture(t).DrawUsage;

  src := Sour;
  dst := Dest;
  if src.IsZero then
      src := TDE4V.Init(RectV2(0, 0, ras.Width, ras.Height), 0);
  if dst.IsZero then
      dst := src;
  if (src.Right <= src.Left) or (src.Bottom <= src.Top) then
      exit;

  { Preserve the requested source extent before clipping.  The destination
    mapping must use this original extent, otherwise a crop that starts
    outside the raster would be stretched over the full destination. }
  fw := src.Right - src.Left;
  fh := src.Bottom - src.Top;
  srcLeft0 := src.Left;
  srcTop0 := src.Top;

  { Agg clips a source rectangle against the raster and only draws the
    intersection.  Without the same clamp a crop that starts before 0 or ends
    after Width would either sample outside the texture or stretch the visible
    part across the whole destination.  A rotated source cannot be axis-aligned
    clipped without changing its shape, so it is validated below instead. }
  if src.Angle = 0 then
    begin
      if src.Left < 0 then
          src.Left := 0;
      if src.Top < 0 then
          src.Top := 0;
      if src.Right > ras.Width then
          src.Right := ras.Width;
      if src.Bottom > ras.Height then
          src.Bottom := ras.Height;
      if (src.Right <= src.Left) or (src.Bottom <= src.Top) then
          exit;
    end;

  tiles := TilesForRaster(ras);
  if tiles = nil then
      exit;

  glEnable(GL_BLEND);
  glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
  glEnable(GL_TEXTURE_2D);
  glTexEnvi(GL_TEXTURE_ENV, GL_TEXTURE_ENV_MODE, GL_MODULATE);
  glColor4f(1, 1, 1, Clamp01(Alpha));

  if src.Angle <> 0 then
    begin
      { A rotated source rectangle can only be served from one tile, because
        tile borders cannot represent a rotated sub image. }
      srcQ := TV2Rect4.Init(src.MakeRectV2, src.Angle);
      bboxL := Min(Min(srcQ.LeftTop[0], srcQ.RightTop[0]), Min(srcQ.LeftBottom[0], srcQ.RightBottom[0]));
      bboxT := Min(Min(srcQ.LeftTop[1], srcQ.RightTop[1]), Min(srcQ.LeftBottom[1], srcQ.RightBottom[1]));
      bboxR := Max(Max(srcQ.LeftTop[0], srcQ.RightTop[0]), Max(srcQ.LeftBottom[0], srcQ.RightBottom[0]));
      bboxB := Max(Max(srcQ.LeftTop[1], srcQ.RightTop[1]), Max(srcQ.LeftBottom[1], srcQ.RightBottom[1]));
      if (bboxB <= bboxT) or (bboxR <= bboxL) then
          exit;
      { A rotated source is sampled as a parallelogram; clamping its UVs would
        repeat the edge texels instead of showing transparency.  Reject the
        draw explicitly rather than producing corrupted pixels. }
      if (Floor(bboxL) < 0) or (Floor(bboxT) < 0) or
         (Ceil(bboxR) > ras.Width) or (Ceil(bboxB) > ras.Height) then
        begin
          FLastErrorText := 'rotated source outside image bounds';
          DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
          exit;
        end;
      ix0 := Floor(bboxL) div tiles.TileContent;
      iy0 := Floor(bboxT) div tiles.TileContent;
      ix1 := (Ceil(bboxR) - 1) div tiles.TileContent;
      iy1 := (Ceil(bboxB) - 1) div tiles.TileContent;
      if (ix0 <> ix1) or (iy0 <> iy1) then
        begin
          FLastErrorText := 'rotated source spans multiple texture tiles';
          DoStatus('Z.DrawEngine.LCL.OpenGL: ' + FLastErrorText);
          exit;
        end;
      tiles.EnsureRegion(Self, Floor(bboxL), Floor(bboxT), Ceil(bboxR), Ceil(bboxB));
      tile := tiles.TilePtr(iy0 * tiles.GridX + ix0);
      if (tile = nil) or (not tile^.Valid) then
          exit;
      dstQ := TV2Rect4.Init(dst.MakeRectV2, dst.Angle);
      glBindTexture(GL_TEXTURE_2D, tile^.TextureID);
      glBegin(GL_QUADS);
      glTexCoord2f(UOf(srcQ.LeftTop[0]), VOf(srcQ.LeftTop[1]));
      glVertex2f(dstQ.LeftTop[0], dstQ.LeftTop[1]);
      glTexCoord2f(UOf(srcQ.RightTop[0]), VOf(srcQ.RightTop[1]));
      glVertex2f(dstQ.RightTop[0], dstQ.RightTop[1]);
      glTexCoord2f(UOf(srcQ.RightBottom[0]), VOf(srcQ.RightBottom[1]));
      glVertex2f(dstQ.RightBottom[0], dstQ.RightBottom[1]);
      glTexCoord2f(UOf(srcQ.LeftBottom[0]), VOf(srcQ.LeftBottom[1]));
      glVertex2f(dstQ.LeftBottom[0], dstQ.LeftBottom[1]);
      glEnd;
      glDisable(GL_TEXTURE_2D);
      FLastPrimitive := 'picture-rotated';
      exit;
    end;

  sx0 := Floor(Min(src.Left, src.Right));
  sy0 := Floor(Min(src.Top, src.Bottom));
  sx1 := Ceil(Max(src.Left, src.Right));
  sy1 := Ceil(Max(src.Top, src.Bottom));
  if (sx1 <= sx0) or (sy1 <= sy0) then
      exit;
  tiles.EnsureRegion(Self, sx0, sy0, sx1, sy1);

  dstQ := TV2Rect4.Init(dst.MakeRectV2, dst.Angle);
  ix0 := sx0 div tiles.TileContent;
  iy0 := sy0 div tiles.TileContent;
  ix1 := (sx1 - 1) div tiles.TileContent;
  iy1 := (sy1 - 1) div tiles.TileContent;

  for iy := iy0 to iy1 do
    for ix := ix0 to ix1 do
      begin
        tile := tiles.TilePtr(iy * tiles.GridX + ix);
        if (tile = nil) or (not tile^.Valid) or (tile^.TextureID = 0) then
            continue;
        px0 := Max(sx0, tile^.SrcX0);
        py0 := Max(sy0, tile^.SrcY0);
        px1 := Min(sx1, tile^.SrcX1);
        py1 := Min(sy1, tile^.SrcY1);
        if (px1 <= px0) or (py1 <= py0) then
            continue;

        mapU0 := (px0 - srcLeft0) / fw;
        mapV0 := (py0 - srcTop0) / fh;
        mapU1 := (px1 - srcLeft0) / fw;
        mapV1 := (py1 - srcTop0) / fh;

        { Affine mapping of the source rect onto the destination
          parallelogram; exact for rotated destination rectangles. }
        outP[0][0] := dstQ.LeftTop[0] + mapU0 * (dstQ.RightTop[0] - dstQ.LeftTop[0]) + mapV0 * (dstQ.LeftBottom[0] - dstQ.LeftTop[0]);
        outP[0][1] := dstQ.LeftTop[1] + mapU0 * (dstQ.RightTop[1] - dstQ.LeftTop[1]) + mapV0 * (dstQ.LeftBottom[1] - dstQ.LeftTop[1]);
        outP[1][0] := dstQ.LeftTop[0] + mapU1 * (dstQ.RightTop[0] - dstQ.LeftTop[0]) + mapV0 * (dstQ.LeftBottom[0] - dstQ.LeftTop[0]);
        outP[1][1] := dstQ.LeftTop[1] + mapU1 * (dstQ.RightTop[1] - dstQ.LeftTop[1]) + mapV0 * (dstQ.LeftBottom[1] - dstQ.LeftTop[1]);
        outP[2][0] := dstQ.LeftTop[0] + mapU1 * (dstQ.RightTop[0] - dstQ.LeftTop[0]) + mapV1 * (dstQ.LeftBottom[0] - dstQ.LeftTop[0]);
        outP[2][1] := dstQ.LeftTop[1] + mapU1 * (dstQ.RightTop[1] - dstQ.LeftTop[1]) + mapV1 * (dstQ.LeftBottom[1] - dstQ.LeftTop[1]);
        outP[3][0] := dstQ.LeftTop[0] + mapU0 * (dstQ.RightTop[0] - dstQ.LeftTop[0]) + mapV1 * (dstQ.LeftBottom[0] - dstQ.LeftTop[0]);
        outP[3][1] := dstQ.LeftTop[1] + mapU0 * (dstQ.RightTop[1] - dstQ.LeftTop[1]) + mapV1 * (dstQ.LeftBottom[1] - dstQ.LeftTop[1]);

        u0 := tile^.U0 + (px0 - tile^.SrcX0) / (tile^.SrcX1 - tile^.SrcX0) * (tile^.U1 - tile^.U0);
        u1 := tile^.U0 + (px1 - tile^.SrcX0) / (tile^.SrcX1 - tile^.SrcX0) * (tile^.U1 - tile^.U0);
        v0 := tile^.V0 + (py0 - tile^.SrcY0) / (tile^.SrcY1 - tile^.SrcY0) * (tile^.V1 - tile^.V0);
        v1 := tile^.V0 + (py1 - tile^.SrcY0) / (tile^.SrcY1 - tile^.SrcY0) * (tile^.V1 - tile^.V0);

        glBindTexture(GL_TEXTURE_2D, tile^.TextureID);
        DrawTexturedQuadUV(outP[0], outP[1], outP[2], outP[3], u0, v0, u1, v1);
      end;

  glDisable(GL_TEXTURE_2D);
  FLastPrimitive := 'picture';
end;

{ ---------------------------------------------------------------------------- }
{ framebuffer access                                                           }
{ ---------------------------------------------------------------------------- }

function TDrawEngineInterface_OpenGL.CaptureToRaster(Dst: TMRaster;
  FlipVertical: Boolean): Boolean;
var
  x, y, W, H: Integer;
  rgba: PByte;
  rgbaRow: PByte;
  dstRow: PRColorArray;
  dstC: PRColor;
  srcC: PByte;
  errBefore: Integer;
  RowBytes: PtrUInt;
begin
  Result := False;
  if Dst = nil then
      exit;
  W := FSurfaceWidth;
  H := FSurfaceHeight;
  if (W < 1) or (H < 1) then
      exit;

  Dst.SetSize(W, H);
  Dst.ReadyBits;
  if Dst.Bits = nil then
      exit;

  { Read into a temporary RGBA buffer: Dst is BGRA and reading directly into
    it would mix channel order and row order in one step. }
  RowBytes := PtrUInt(W) * 4;
  GetMem(rgba, RowBytes * PtrUInt(H));
  try
    errBefore := FGLErrorCount;
    glPixelStorei(GL_PACK_ALIGNMENT, 1);
    glReadPixels(0, 0, W, H, GL_RGBA, GL_UNSIGNED_BYTE, rgba);
    Check('read pixels');
    if FGLErrorCount <> errBefore then
        exit;

    for y := 0 to H - 1 do
      begin
        if FlipVertical then
            rgbaRow := rgba + RowBytes * PtrUInt(H - 1 - y)
        else
            rgbaRow := rgba + RowBytes * PtrUInt(y);
        dstRow := Dst.ScanLine[y];
        srcC := rgbaRow;
        for x := 0 to W - 1 do
          begin
            dstC := @dstRow^[x];
            TRColorEntry(dstC^).B := srcC[2];
            TRColorEntry(dstC^).G := srcC[1];
            TRColorEntry(dstC^).R := srcC[0];
            TRColorEntry(dstC^).A := srcC[3];
            inc(srcC, 4);
          end;
      end;
  finally
    FreeMem(rgba);
  end;

  Result := True;
end;

procedure TDrawEngineInterface_OpenGL.Release_All_GPU_Objects;
var
  i: Integer;
begin
  ReleaseFontPages(True);
  if FExternalTiles <> nil then
    begin
      for i := 0 to FExternalTiles.Count - 1 do
          TGLPictureTiles(FExternalTiles[i]).ReleaseTextures(True);
      FExternalTiles.Clear;
    end;
  FMaxTextureSize := 0;
  FLastErrorText := '';
  FLastGLError := GL_NO_ERROR;
  FGLErrorCount := 0;
end;

{ ---------------------------------------------------------------------------- }
{ TDrawEngine_OpenGL                                                           }
{ ---------------------------------------------------------------------------- }

constructor TDrawEngine_OpenGL.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  AutoResizeViewport := True;
  FClearColor := DEColor(0.06, 0.07, 0.09, 1);
  FAutoClear := True;
  FInterface := TDrawEngineInterface_OpenGL.Create;
  FEngine := TDrawEngine.Create;
  FEngine.DrawInterface := FInterface;
  FEngine.ViewOptions := [];
  OnPaint := @DoPaint;
end;

destructor TDrawEngine_OpenGL.Destroy;
begin
  if FEngine <> nil then
      FEngine.DrawInterface := nil;

  { Textures owned by FEngine are released while this control's context is
    current.  Clearing GL_Current_Interface first would make TDETexture_OpenGL
    skip glDeleteTextures and leave the GPU objects behind. }
  if (FInterface <> nil) and HandleAllocated and MakeCurrent then
    begin
      GL_Current_Interface := FInterface;
      if FEngine <> nil then
        begin
          DisposeObject(FEngine);
          FEngine := nil;
        end;
      FInterface.Release_All_GPU_Objects;
      GL_Current_Interface := nil;
      DisposeObject(FInterface);
      FInterface := nil;
    end
  else
    begin
      DisposeObject(FEngine);
      FEngine := nil;
      DisposeObject(FInterface);
      FInterface := nil;
    end;
  inherited Destroy;
end;

procedure TDrawEngine_OpenGL.DoPaint(Sender: TObject);
var
  T0: TTimeTick;
begin
  { No software branch here: Paint intercepts that case before the GL path is
    entered at all, so this procedure only ever runs for GL frames. }
  Render;
  { SwapBuffers is a GDI BitBlt of the whole back buffer when GL is the Microsoft
    software implementation, so it is measured separately from the draw calls:
    the two have completely different fixes (fewer pixels vs a real driver). }
  T0 := GetTimeTick();
  SwapBuffers;
  GLStat_SwapMs := GetTimeTick() - T0;
  Inc(GLStat_SwapCalls);
end;

procedure TDrawEngine_OpenGL.Paint;
begin
  if FSoftActive and IsVisible and HandleAllocated then
    begin
      FPaintingSoft := True;
      try
        { The caller redraws the page first; a run that never changes its page
          simply returns and the blit repeats the last one. }
        if Assigned(FSoftRenderEvent) then
            FSoftRenderEvent(Self);
        PaintSoftPage;
      finally
        FPaintingSoft := False;
      end;
      Exit;
    end;
  inherited Paint;
end;

{$IFDEF MSWINDOWS}
procedure TDrawEngine_OpenGL.PaintSoftPage;
var
  W, H, L, T, R, B: Integer;
  MatteBrush: HBRUSH;
  BI: Windows.TBitmapInfo;
  Rc: TRect;
  DC: HDC;
begin
  W := ClientWidth;
  H := ClientHeight;
  if (W < 2) or (H < 2) or (FSoftPage = nil) then
      exit;

  { Raw device context, not the LCL canvas: this control is not a TCustomControl
    and has no canvas outside design time.  SwapBuffers paints this same window
    surface from this same point in the paint cycle, so drawing here is
    equivalent to what the GL path does. }
  DC := GetDC(Handle);
  if DC = 0 then
      exit;
  try
    { TRectV2 is two corner points: [0] = top-left, [1] = bottom-right. }
    L := Round(FSoftDest[0][0]);
    T := Round(FSoftDest[0][1]);
    R := Round(FSoftDest[1][0]);
    B := Round(FSoftDest[1][1]);

    { The page does not fill the client when the aspect ratios differ, and
      nothing else paints these pixels any more, so the matte is filled here.
      It uses the colour the GL path clears to, otherwise switching
      presentation would change the border colour. }
    MatteBrush := CreateSolidBrush(RGB(Round(Clamp01(FClearColor[0]) * 255),
      Round(Clamp01(FClearColor[1]) * 255), Round(Clamp01(FClearColor[2]) * 255)));
    try
      if T > 0 then
        begin
          Rc := Rect(0, 0, W, T);
          FillRect(DC, Rc, MatteBrush);
        end;
      if B < H then
        begin
          Rc := Rect(0, B, W, H);
          FillRect(DC, Rc, MatteBrush);
        end;
      if L > 0 then
        begin
          Rc := Rect(0, T, L, B);
          FillRect(DC, Rc, MatteBrush);
        end;
      if R < W then
        begin
          Rc := Rect(R, T, W, B);
          FillRect(DC, Rc, MatteBrush);
        end;
    finally
      DeleteObject(MatteBrush);
    end;

    if (R <= L) or (B <= T) then
        exit;
    if (FSoftPage.Width < 1) or (FSoftPage.Height < 1) then
        exit;

    { StretchDIBits straight out of the raster.  TRaster is BGRA in memory and
      top-down, which is exactly a 32-bit BI_RGB DIB with a negative height, so
      the page is neither copied nor converted.

      HALFTONE is required for a downscaled page: the default mode drops pixels,
      which turns 11 px type into broken strokes and fringes the edges of thin
      bars.  HALFTONE needs the brush origin reset right after it, otherwise the
      pattern is offset by the brush origin of whatever painted before.  A page
      shown at exactly 1:1 needs neither - that case is a straight copy, so the
      drop-pixel mode is both exact and cheaper there. }
    if (R - L = FSoftPage.Width) and (B - T = FSoftPage.Height) then
        SetStretchBltMode(DC, COLORONCOLOR)
    else
      begin
        SetStretchBltMode(DC, HALFTONE);
        SetBrushOrgEx(DC, 0, 0, nil);
      end;
    FillChar(BI, SizeOf(BI), 0);
    BI.bmiHeader.biSize := SizeOf(BI.bmiHeader);
    BI.bmiHeader.biWidth := FSoftPage.Width;
    BI.bmiHeader.biHeight := -FSoftPage.Height;
    BI.bmiHeader.biPlanes := 1;
    BI.bmiHeader.biBitCount := 32;
    BI.bmiHeader.biCompression := BI_RGB;
    StretchDIBits(DC, L, T, R - L, B - T, 0, 0, FSoftPage.Width,
      FSoftPage.Height, FSoftPage.Bits, BI, DIB_RGB_COLORS, SRCCOPY);
  finally
    ReleaseDC(Handle, DC);
  end;
end;
{$ELSE}
procedure TDrawEngine_OpenGL.PaintSoftPage;
{ Portable fallback: copy the page into a bitmap and let the widgetset scale it.
  Slower than the Windows path, but there is no portable zero-copy blit. }
var
  Dst: TRect;
  Bmp: TBitmap;
  CC: TControlCanvas;
  Y: Integer;
begin
  if (FSoftPage.Width < 1) or (FSoftPage.Height < 1) then
      exit;
  { TRectV2 is two corner points: [0] = top-left, [1] = bottom-right. }
  Dst := Rect(Round(FSoftDest[0][0]), Round(FSoftDest[0][1]),
    Round(FSoftDest[1][0]), Round(FSoftDest[1][1]));
  Bmp := TBitmap.Create;
  CC := TControlCanvas.Create;
  try
    CC.Control := Self;
    Bmp.PixelFormat := pf32bit;
    Bmp.SetSize(FSoftPage.Width, FSoftPage.Height);
    for Y := 0 to FSoftPage.Height - 1 do
        Move(FSoftPage.PixelPtr[0, Y]^, Bmp.ScanLine[Y]^, FSoftPage.Width * 4);
    CC.Brush.Color := RGB(Round(Clamp01(FClearColor[0]) * 255),
      Round(Clamp01(FClearColor[1]) * 255), Round(Clamp01(FClearColor[2]) * 255));
    CC.FillRect(ClientRect);
    CC.StretchDraw(Dst, Bmp);
  finally
    CC.Free;
    Bmp.Free;
  end;
end;
{$ENDIF}

procedure TDrawEngine_OpenGL.SetSoftPage(APage: TMRaster; const ADest: TRectV2);
begin
  FSoftPage := APage;
  FSoftDest := ADest;
  FSoftActive := APage <> nil;
  { Inside a software paint the blit that follows this call already presents the
    page; invalidating here would post another paint and the loop would spin
    without the caller's timer. }
  if FSoftActive and (not FPaintingSoft) then
      Invalidate;
end;

procedure TDrawEngine_OpenGL.ClearSoftPage;
begin
  if not FSoftActive then
      Exit;
  FSoftActive := False;
  FSoftPage := nil;
  Invalidate;
end;

procedure TDrawEngine_OpenGL.Resize;
begin
  inherited Resize;
  { Keep the backend surface in sync with the client area, which is exactly
    what Render uses for the viewport. }
  if FInterface <> nil then
      FInterface.SetSurfaceSize(Max(ClientWidth, 1), Max(ClientHeight, 1));
end;

procedure TDrawEngine_OpenGL.SetDesignSize(AW, AH: Integer);
begin
  { Deliberately no InvalidateGL here: the host calls this from inside
    OnRender, and repainting from there would re-enter the paint handler.  The
    next paint recomputes the viewport anyway, so the only effect of delaying
    one frame is a single stale frame - which never happens in practice,
    because the design size is set before the first paint. }
  if FInterface <> nil then
      FInterface.SetDesignSize(AW, AH);
end;

{ The renderer string is the only trustworthy answer to "is this a GPU".  A
  driverless Windows box reports "GDI Generic" from Microsoft Corporation and
  version 1.1 - everything after that is the CPU. }
function GLInfoText: string;
var
  v, r, n: PAnsiChar;

  function AsStr(p: PAnsiChar): string;
  begin
    if p = nil then
        Result := '?'
    else
        Result := string(AnsiString(p));
  end;

begin
  v := glGetString(GL_VENDOR);
  r := glGetString(GL_RENDERER);
  n := glGetString(GL_VERSION);
  Result := 'GL: ' + AsStr(r) + ' (' + AsStr(v) + ') v' + AsStr(n);
end;

procedure TDrawEngine_OpenGL.Render;
var
  W, H: Integer;
  oldInterface: TDrawEngineInterface_OpenGL;
  T0: TTimeTick;
begin
  W := ClientWidth;
  H := ClientHeight;
  if (W < 1) or (H < 1) or (FInterface = nil) then
      exit;
  if not MakeCurrent then
      exit;

  oldInterface := GL_Current_Interface;
  GL_Current_Interface := FInterface;
  try
    FInterface.SetSurfaceSize(W, H);
    { With a design space the engine must also *think* in design units,
      otherwise ScreenRect, clipping and textured quads still use pixels. }
    if FInterface.DesignWidth > 0 then
        FEngine.SetDrawBounds(FInterface.DesignWidth, FInterface.DesignHeight)
    else
        FEngine.SetDrawBounds(W, H);

    if FAutoClear then
      begin
        glClearColor(Clamp01(FClearColor[0]), Clamp01(FClearColor[1]),
          Clamp01(FClearColor[2]), Clamp01(FClearColor[3]));
        glClear(GL_COLOR_BUFFER_BIT);
      end;

    if Assigned(FRenderEvent) then
        FRenderEvent(Self);

    { Flush is the submission point: deferred tile uploads turn into
      glTexImage/glTexSubImage here, and every queued quad becomes real draw
      calls.  Measured separately because a page texture that is re-uploaded on
      every frame costs as much as drawing it. }
    T0 := GetTimeTick();
    FEngine.Flush;
    GLStat_FlushMs := GetTimeTick() - T0;
    Inc(GLStat_FlushCalls);
    if Assigned(FAfterRenderEvent) then
        FAfterRenderEvent(Self);
  finally
    GL_Current_Interface := oldInterface;
  end;
end;

procedure TDrawEngine_OpenGL.RenderAndPresent;
begin
  Render;
  SwapBuffers;
end;

function TDrawEngine_OpenGL.CaptureToRaster(Dst: TMRaster;
  FlipVertical: Boolean): Boolean;
begin
  Result := False;
  if FInterface = nil then
      exit;
  { CaptureToRaster reads the current framebuffer.  Make the control's context
    current here so callers do not have to know about the LCL control lifetime;
    calling this during OnAfterRender is already current and is harmless. }
  if HandleAllocated and (not MakeCurrent) then
      exit;
  Result := FInterface.CaptureToRaster(Dst, FlipVertical);
end;

procedure TDrawEngine_OpenGL.InvalidateGL;
begin
  Invalidate;
end;

procedure Register;
begin
  RegisterComponents('Z DrawEngine LCL', [TDrawEngine_OpenGL]);
end;

procedure Install_GL_Default_Texture_Class;
begin
  { Static shadows and TDrawEngine_Raster allocate textures through this
    global class; GL textures need TDETexture_OpenGL to own their tiles. }
  DefaultTextureClass := TDETexture_OpenGL;
end;

procedure Uninstall_GL_Default_Texture_Class;
begin
  if DefaultTextureClass = TDETexture_OpenGL then
      DefaultTextureClass := TDETexture;
end;

initialization

Install_GL_Default_Texture_Class;

finalization

Uninstall_GL_Default_Texture_Class;

end.
