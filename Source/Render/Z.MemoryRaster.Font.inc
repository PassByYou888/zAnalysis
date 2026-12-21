{ ****************************************************************************** }
{ * memory Rasterization Font                                                  * }
{ ****************************************************************************** }

{$IF Defined(LARGE_RASTER_FONT_Build_In)}
{$RESOURCE MemoryRaster_LargeFont.RES}
{$ELSEIF Defined(SMALL_RASTER_FONT_Build_In)}
{$RESOURCE MemoryRaster_DefaultFont.RES}
{$ELSE}
{$I Z.MemoryRaster.Font.Data.inc}
{$ENDIF}

var
  FontFileRootPath: U_String;
  FontInited: Boolean;

procedure InitSystemFont();
var
  stream: TCore_Stream;
  fr: TFontRaster;
begin
{$IF Defined(LARGE_RASTER_FONT_Build_In) or Defined(SMALL_RASTER_FONT_Build_In)}
  stream := TCore_ResourceStream.Create(HInstance, 'MemoryRasterFont', RT_RCDATA);
{$IFDEF initializationStatus}
  DoStatus('Load font from RC: "MemoryRasterFont"');
{$ENDIF initializationStatus}
{$ELSE}
  stream := TMS64.Create;

  if umlFileExists(umlCombineFileName(FontFileRootPath, 'MemoryRasterLargeFont.zFont')) then
    begin
      TMS64(stream).LoadFromFile(umlCombineFileName(FontFileRootPath, 'MemoryRasterLargeFont.zFont'));
{$IFDEF initializationStatus}
      DoStatus('Load font file %s', [umlCombineFileName(FontFileRootPath, 'MemoryRasterLargeFont.zFont').Text]);
{$ENDIF initializationStatus}
    end
  else if umlFileExists(umlCombineFileName(FontFileRootPath, 'MemoryRasterFont.zFont')) then
    begin
      TMS64(stream).LoadFromFile(umlCombineFileName(FontFileRootPath, 'MemoryRasterFont.zFont'));
{$IFDEF initializationStatus}
      DoStatus('Load font file %s', [umlCombineFileName(FontFileRootPath, 'MemoryRasterFont.zFont').Text]);
{$ENDIF initializationStatus}
    end
  else
    begin
      TMS64(stream).SetPointerWithProtectedMode(@C_LittleFontPackageBuffer[0], Length(C_LittleFontPackageBuffer));
{$IFDEF initializationStatus}
      DoStatus('Load font from internal LittleFontPackage.');
{$ENDIF initializationStatus}
    end;
{$ENDIF}
  stream.Position := 0;

  fr := TFontRaster.Create;
  fr.LoadFromStream(stream);
  DisposeObject(stream);

  SystemFont.V := fr;
end;

procedure Init_DefaultFont;
begin
  SystemFont := TAtomFontRaster.Create(nil);
{$IFDEF FPC}
  FontFileRootPath := umlCurrentPath;
{$ELSE FPC}
  FontFileRootPath := TPath.GetLibraryPath;
{$ENDIF FPC}
  FontInited := False;
end;

procedure Free_DefaultFont;
begin
  if FontInited then
    begin
      while SystemFont.V = nil do
          Check_Soft_Thread_Synchronize(1);
      DisposeObject(SystemFont.V);
    end;

  DisposeObjectAndNil(SystemFont);
end;

function Wait_SystemFont_Init: TFontRaster;
begin
  if not FontInited then
    begin
      FontInited := True;
      InitSystemFont();
    end;
  while SystemFont.V = nil do
      TCompute.Sleep(1);
  Result := SystemFont.V;
end;

{ A font atlas is a packed, non-repeating texture.  A pixel centre on the
  left/top edge of a glyph can be projected to a coordinate such as
  -1E-7; TexCoordWrapRepeat would then wrap it to the opposite side of the
  atlas and sample an unrelated glyph.  The old LockSamplerCoord branch
  returned opaque black (A=$FF), which ComputeBlend immediately turned into
  a text-coloured bar.  Clamp at the atlas border instead; all glyph rects
  carry a transparent border, so clamped edge samples stay transparent. }
function font_raster_Clamp01(const V: TGeoFloat): TGeoFloat; inline;
begin
  if V < 0 then
      Result := 0
  else if V > 1 then
      Result := 1
  else
      Result := V;
end;

{$IFDEF FONT_DEBUG}
var
  font_dbg_area: Integer = 0;
  font_dbg_lin: Integer = 0;
  font_dbg_crisp: Integer = 0;
{$ENDIF}

function font_raster_ComputeNearest_(const Sender: TRasterVertex; const Sampler: TMRaster; const X, Y: TGeoFloat): TRColor;
var
  fr: TFontRaster;
  DD: TFontRaster.PFontDrawState;
  src: TMRaster;
  tu0, tv0: Integer;
  x_, y_: TGeoFloat;
begin
  if Sender.LockSamplerCoord then
    begin
      x_ := font_raster_Clamp01(X);
      y_ := font_raster_Clamp01(Y);
    end
  else
    begin
      x_ := TexCoordWrapRepeat(X);
      y_ := TexCoordWrapRepeat(Y);
    end;

  DD := TFontRaster.PFontDrawState(Sender.UserData);
  fr := DD^.Owner;
  { when the glyph was pre-reduced, the sampler is that reduced bitmap and its
    own size has to be used for addressing }
  src := DD^.LodRaster;
  if src = nil then
      src := Sampler;

  tu0 := ClampInt(Trunc(x_ * (src.Width0)), 0, src.Width0i);
  tv0 := ClampInt(Trunc(y_ * (src.Height0)), 0, src.Height0i);

  if DD^.LodRaster <> nil then
      Result := RColor(0, 0, 0, TRColorEntry(src.FastPixel[tu0, tv0]).R)
  else
      Result := RColor(0, 0, 0, fr.FBitRaster^[tu0 + tv0 * src.Width]);
end;

{ Area reconstruction of a minified glyph.

  DD^.LodSigma is the residual glyph footprint in texels of the bitmap that is
  really sampled (the reduced one when set, the atlas otherwise).  Integrating
  a box of exactly that width on top of the reduction gives one area filter of
  the true footprint.  The bilinear kernel used before added a full texel of
  spread on top of the reduction, which is why small projected text turned into
  grey mush: a stem that must stay solid was averaged with its transparent
  neighbours twice. }
function font_raster_ComputeArea_(const Sender: TRasterVertex; const Sampler: TMRaster; const X, Y: TGeoFloat): TRColor;
const
  C_FF: Single = $FF;
var
  fr: TFontRaster;
  DD: TFontRaster.PFontDrawState;
  src: TMRaster;
  wx, wy: TAreaWeights;
  kx, ky: Integer;
  fx, fy, g, w: TGeoFloat;
  x_, y_: TGeoFloat;
begin
  if Sender.LockSamplerCoord then
    begin
      x_ := font_raster_Clamp01(X);
      y_ := font_raster_Clamp01(Y);
    end
  else
    begin
      x_ := TexCoordWrapRepeat(X);
      y_ := TexCoordWrapRepeat(Y);
    end;

  DD := TFontRaster.PFontDrawState(Sender.UserData);
  fr := DD^.Owner;
  src := DD^.LodRaster;
  if src = nil then
      src := Sampler;

  fx := x_ * src.Width0;
  fy := y_ * src.Height0;
  Area_Filter_Weights(fx, DD^.LodSigma, src.Width0i, wx);
  Area_Filter_Weights(fy, DD^.LodSigma, src.Height0i, wy);

  g := 0;
  for kx := 0 to wx.Count - 1 do
    for ky := 0 to wy.Count - 1 do
      begin
        w := wx.Weight[kx] * wy.Weight[ky];
        if DD^.LodRaster <> nil then
            g := g + (TRColorEntry(src.FastPixel[wx.Index[kx], wy.Index[ky]]).R / C_FF) * w
        else
            g := g + (fr.FBitRaster^[wx.Index[kx] + wy.Index[ky] * src.Width] / C_FF) * w;
      end;

  if g < 0 then
      g := 0
  else if g > 1.0 then
      g := 1.0;

  {$IFDEF FONT_DEBUG}
  if font_dbg_area < 3 then
    begin
      Inc(font_dbg_area);
      WriteLn('[area] fx=', fx:0:2, ' fy=', fy:0:2, ' sigma=', DD^.LodSigma:0:2,
        ' taps=', wx.Count, 'x', wy.Count, ' g=', g:0:3, ' src=', src.Width, 'x', src.Height);
    end;
  {$ENDIF}

  Result := RColor(0, 0, 0, Round(g * C_FF));
end;

{ ---------------------------------------------------------------------------
  fsCrisp glyph reconstruction (see TFontSampling in Z.MemoryRaster.pas)

  One gather, full resolution, no pre reduction.  fsSmooth halves the atlas
  first (that is what its LOD is for - it keeps the tap count small) and then
  integrates a box on top of the halves: two low pass stages, which is exactly
  the foggy 28 -> 11 look.  fsCrisp integrates the true footprint in ONE
  tapered gather over the original atlas, so the only low pass is the one the
  footprint itself requires.

  The gather is followed by a fixed per level curve.  Any kernel moves part of
  a thin stem into its neighbours, which lowers the peak coverage of that stem;
  a symmetric S curve around 0.5 (C_Crisp_Contrast) pushes near empty texels
  back to empty and near full texels back to full, i.e. it steepens the edge
  and leaves 0, 0.5 and 1 where they are.  That is the part that makes 11 px
  text read as text instead of grey.

  Both steps are pure sampling math on the existing alpha atlas - nothing is
  re-rasterized from a system font at run time, so the output is identical on
  Windows, macOS, Linux, FreeBSD, ARM and LoongArch.  The baked atlas from
  X:\zAI\FontBuild stays the only glyph source.
--------------------------------------------------------------------------- }

const
  { Edge steepening of the coverage curve, 0 = off.  A value of 0.55 raises
    the slope at mid coverage to 1.55x. }
  C_Crisp_Contrast = 0.55;

var
  font_crisp_lut: array [0 .. 255] of Byte;
  font_crisp_lut_ready: Boolean = False;

procedure font_crisp_build_lut;
var
  i, v: Integer;
  c: TGeoFloat;
begin
  for i := 0 to 255 do
    begin
      c := i / 255;
      // c + k*c*(1-c)*(2c-1): fixed points at 0, 0.5, 1
      c := c + C_Crisp_Contrast * c * (1 - c) * (2 * c - 1);
      v := Round(c * 255);
      if v < 0 then
          v := 0
      else if v > 255 then
          v := 255;
      font_crisp_lut[i] := v;
    end;
  font_crisp_lut_ready := True;
end;

{ fsCrisp: whole pixel cell for one glyph (see TFontRaster.Draw).

  Rendered cells and reported cells must go through this same function:
  ComputeDrawBoundBox fills the DrawCoordinate array that the caller uses for
  hit testing and selection, so snapping only the rendered one would put the
  reported box half a pixel away from what the reader sees. }
function font_crisp_snap_cell(const centre: TVec2; const srcW, srcH: Integer; const Scale: TGeoFloat): TRectV2;
var
  gw, gh, gx, gy: Integer;
begin
  gw := Round(srcW * Scale);
  gh := Round(srcH * Scale);
  if gw < 1 then
      gw := 1;
  if gh < 1 then
      gh := 1;
  gx := Round(centre[0] - gw * 0.5);
  gy := Round(centre[1] - gh * 0.5);
  Result := RectV2(gx * 1.0, gy * 1.0, (gx + gw) * 1.0, (gy + gh) * 1.0);
end;

function font_raster_ComputeCrisp_(const Sender: TRasterVertex; const Sampler: TMRaster; const X, Y: TGeoFloat): TRColor;
const
  C_FF: Single = $FF;
var
  fr: TFontRaster;
  DD: TFontRaster.PFontDrawState;
  src: TMRaster;
  wx, wy: TAreaWeights;
  kx, ky, i_a: Integer;
  fx, fy, g, w: TGeoFloat;
  x_, y_: TGeoFloat;
begin
  if Sender.LockSamplerCoord then
    begin
      x_ := font_raster_Clamp01(X);
      y_ := font_raster_Clamp01(Y);
    end
  else
    begin
      x_ := TexCoordWrapRepeat(X);
      y_ := TexCoordWrapRepeat(Y);
    end;

  DD := TFontRaster.PFontDrawState(Sender.UserData);
  fr := DD^.Owner;
  src := DD^.LodRaster;
  if src = nil then
      src := Sampler;

  fx := x_ * src.Width0;
  fy := y_ * src.Height0;
  Tent_Filter_Weights(fx, DD^.LodSigma, src.Width0i, wx);
  Tent_Filter_Weights(fy, DD^.LodSigma, src.Height0i, wy);

  g := 0;
  for kx := 0 to wx.Count - 1 do
    for ky := 0 to wy.Count - 1 do
      begin
        w := wx.Weight[kx] * wy.Weight[ky];
        if DD^.LodRaster <> nil then
            g := g + (TRColorEntry(src.FastPixel[wx.Index[kx], wy.Index[ky]]).R / C_FF) * w
        else
            g := g + (fr.FBitRaster^[wx.Index[kx] + wy.Index[ky] * src.Width] / C_FF) * w;
      end;

  if g < 0 then
      g := 0
  else if g > 1.0 then
      g := 1.0;

  i_a := Round(g * C_FF);
  if i_a < 0 then
      i_a := 0
  else if i_a > 255 then
      i_a := 255;

  Result := RColor(0, 0, 0, font_crisp_lut[i_a]);
end;

function font_raster_ComputeLinear_(const Sender: TRasterVertex; const Sampler: TMRaster; const X, Y: TGeoFloat): TRColor;
const
  C_FF: Single = $FF;
var
  fr: TFontRaster;
  DD: TFontRaster.PFontDrawState;
  src: TMRaster;
  fx, fy: TGeoFloat;
  x_, y_: TGeoFloat;
  i_x, i_y: Integer;
  i_x2, i_y2: Integer;
  delta_x, delta_y: TGeoFloat;
  k1, k2, k3, K4: TGeoFloat;
  c1, c2, c3, c4: byte;
  g: TGeoFloat;
begin
  DD := TFontRaster.PFontDrawState(Sender.UserData);

  { fsCrisp always takes the tapered single pass gather, whatever the caller
    asked for: nearest would step over glyph texels and linear alone has no
    footprint.  DD has to be resolved first - it is a pointer read out of the
    vertex state, not a local. }
  if DD^.Crisp then
    begin
      Result := font_raster_ComputeCrisp_(Sender, Sampler, X, Y);
      exit;
    end;

  if Sender.LockSamplerCoord then
    begin
      x_ := font_raster_Clamp01(X);
      y_ := font_raster_Clamp01(Y);
    end
  else
    begin
      x_ := TexCoordWrapRepeat(X);
      y_ := TexCoordWrapRepeat(Y);
    end;

  fr := DD^.Owner;
  src := DD^.LodRaster;
  if src = nil then
      src := Sampler;

  if DD^.LodSigma > 1 then
    begin
      { minified glyph: the footprint is wider than one glyph texel, gather it
        instead of blurring it with a bilinear kernel of the same width again }
      Result := font_raster_ComputeArea_(Sender, Sampler, X, Y);
      exit;
    end;

  fx := x_ * (src.Width0);
  fy := y_ * (src.Height0);

  i_x := ClampInt(Trunc(fx), 0, src.Width0i);
  i_y := ClampInt(Trunc(fy), 0, src.Height0i);

  i_x2 := i_x + 1;
  i_y2 := i_y + 1;
  if (i_x2 > src.Width0) or (i_y2 > src.Height0) then
    begin
      if DD^.LodRaster <> nil then
          Result := RColor(0, 0, 0, TRColorEntry(src.FastPixel[i_x, i_y]).R)
      else
          Result := RColor(0, 0, 0, fr.FBitRaster^[i_x + i_y * src.Width]);
      exit;
    end;

  delta_x := Frac(fx);
  delta_y := Frac(fy);

  k1 := (1 - delta_x) * (1 - delta_y);
  k2 := delta_x * (1 - delta_y);
  k3 := delta_x * delta_y;
  K4 := (1 - delta_x) * delta_y;

  if DD^.LodRaster <> nil then
    begin
      { reduced glyph: the alpha sits in the red channel of a grey raster so
        that the same bilinear weights below apply to it }
      c1 := TRColorEntry(src.FastPixel[i_x, i_y]).R;
      c2 := TRColorEntry(src.FastPixel[i_x2, i_y]).R;
      c3 := TRColorEntry(src.FastPixel[i_x2, i_y2]).R;
      c4 := TRColorEntry(src.FastPixel[i_x, i_y2]).R;
    end
  else
    begin
      c1 := fr.FBitRaster^[i_x + i_y * src.Width];
      c2 := fr.FBitRaster^[i_x2 + i_y * src.Width];
      c3 := fr.FBitRaster^[i_x2 + i_y2 * src.Width];
      c4 := fr.FBitRaster^[i_x + i_y2 * src.Width];
    end;

  g := ((c1 / C_FF) * k1) + ((c2 / C_FF) * k2) + ((c3 / C_FF) * k3) + ((c4 / C_FF) * K4);

  if g < 0 then
      g := 0
  else if g > 1.0 then
      g := 1.0;

  Result := RColor(0, 0, 0, Round(g * C_FF));
end;

procedure font_raster_ComputeBlend_(const Sender: TRasterVertex; const f, M: TRColor; var b: TRColor);
var
  c: TRColorEntry;
begin
  c.BGRA := TFontRaster.PFontDrawState(Sender.UserData)^.DestColor;
  c.A := TRColorEntry(f).A;
  Vertex_ComputeBlend(Sender, c.BGRA, M, b);
end;

constructor TFontRaster.Create;
var
  I: Integer;
begin
  inherited Create;
  FOnlyInstance := True;
  FFontTable := GetMemory((C_MAXWORD + 1) * SizeOf(TFontCharDefine));
  FCritical := TCritical.Create('TFontRaster.FCritical');
  FCharacterBoundBoxCache := GetMemory((C_MAXWORD + 1) * SizeOf(TCharacterBoundBox));
  SetLength(FFragRaster, C_MAXWORD + 1);
  for I := 0 to C_MAXWORD do
    begin
      FFontTable^[I] := C_WordDefine;
      FFragRaster[I] := nil;
      FCharacterBoundBoxCache^[I].Cache := False;
      FCharacterBoundBoxCache^[I].Box := Rect(0, 0, 0, 0);
    end;
  FBitRaster := nil;
  FFontSize := 0;
  FActivtedWord := 0;
  FWidth := 0;
  FHeight := 0;
  X_Spacing := 0;
  Y_Spacing := 0;
  FFontInfo := '';
  FGlyphMasks := nil;
  FGlyphMaskNum := 0;
  FGlyphSampler := nil;
  FGlyphCell := nil;
  FGlyphLock := TCritical.Create('TFontRaster.FGlyphLock');
end;

constructor TFontRaster.Create(ShareFont: TFontRaster);
begin
  inherited Create;
  FOnlyInstance := False;
  FFontTable := ShareFont.FFontTable;
  FCritical := ShareFont.FCritical;
  FCharacterBoundBoxCache := ShareFont.FCharacterBoundBoxCache;
  SetLength(FFragRaster, 0);
  FBitRaster := ShareFont.FBitRaster;
  FFontSize := ShareFont.FFontSize;
  FActivtedWord := ShareFont.FActivtedWord;
  FWidth := ShareFont.FWidth;
  FHeight := ShareFont.FHeight;
  X_Spacing := 0;
  Y_Spacing := 0;
  FFontInfo := ShareFont.FFontInfo;
  { a shared view reads the same atlas but keeps its own cell cache }
  FGlyphMasks := nil;
  FGlyphMaskNum := 0;
  FGlyphSampler := nil;
  FGlyphCell := nil;
  FGlyphLock := TCritical.Create('TFontRaster.FGlyphLock');
end;

destructor TFontRaster.Destroy;
begin
  GlyphMaskClear;
  Clear;
  DisposeObjectAndNil(FGlyphLock);
  if FOnlyInstance then
    begin
      DisposeObject(FCritical);
      FreeMemory(FFontTable);
      FreeMemory(FCharacterBoundBoxCache);
      SetLength(FFragRaster, 0);
    end;
  inherited Destroy;
end;

function TFontRaster.FragRasterIsNull(c: TFontRasterChar): Boolean;
begin
  Result := FFragRaster[Word(c)] = nil;
end;

procedure TFontRaster.Add(c: TFontRasterChar; raster: TMRaster);
begin
  Remove(c);
  FFragRaster[Word(c)] := raster;
end;

procedure TFontRaster.Remove(c: TFontRasterChar);
var
  I: Word;
begin
  I := Word(c);
  if FOnlyInstance then
    begin
      FFontTable^[I] := C_WordDefine;
      FCritical.Acquire;
      FCharacterBoundBoxCache^[I].Cache := False;
      FCharacterBoundBoxCache^[I].Box := Rect(0, 0, 0, 0);
      FCritical.Release;
    end;
  if FFragRaster[I] <> nil then
    begin
      DisposeObject(FFragRaster[I]);
      FFragRaster[I] := nil;
    end;
end;

procedure TFontRaster.Clear;
var
  I: Integer;
begin
  if FOnlyInstance then
    begin
      FCritical.Acquire;
      for I := 0 to C_MAXWORD do
        begin
          FFontTable^[I] := C_WordDefine;
          if FFragRaster[I] <> nil then
            begin
              DisposeObject(FFragRaster[I]);
              FFragRaster[I] := nil;
            end;
          FCharacterBoundBoxCache^[I].Cache := False;
          FCharacterBoundBoxCache^[I].Box := Rect(0, 0, 0, 0);
        end;
      FCritical.Release;

      FreeMemory(FBitRaster);
      FBitRaster := nil;
      { the baked masks were captured from the atlas that just went away }
      GlyphMaskClear;

      FActivtedWord := 0;
      FWidth := 0;
      FHeight := 0;
      FFontInfo := '';
    end;
end;

procedure TFontRaster.ClearFragRaster;
var
  I: Integer;
begin
  for I := 0 to C_MAXWORD do
    begin
      if FFragRaster[I] <> nil then
        begin
          DisposeObject(FFragRaster[I]);
          FFragRaster[I] := nil;
        end;
    end;
end;

procedure TFontRaster.Build(fontInfo_: TFontRasterString; fontSiz: Integer; Status_: Boolean);
var
  rHash: THashList;
  HashMapTable: array [0 .. C_MAXWORD] of PFontCharDefine;
  RP: TRectPacking;
  M5: TFontRasterString;
  HP: Pointer;
  I, X, Y: Integer;
  Rect_p: PRectPackData;
  fontchar_p: PFontCharDefine;
  raster: TMRaster;
  r: TRect;
  fr, Fg, fb, FA: TGeoFloat;
begin
  if not FOnlyInstance then
      exit;

  if Status_ then
      DoStatus('build %s Hash...', [fontInfo_.Text]);

  rHash := THashList.CustomCreate(8192);
  rHash.AutoFreeData := False;

  RP := TRectPacking.Create;
  FCritical.Acquire;
  for I := 0 to C_MAXWORD do
    begin
      FCharacterBoundBoxCache^[I].Cache := False;
      FCharacterBoundBoxCache^[I].Box := Rect(0, 0, 0, 0);
      fontchar_p := @(FFontTable^[I]);
      fontchar_p^ := C_WordDefine;
      HashMapTable[I] := fontchar_p;
      raster := FFragRaster[I];
      if raster <> nil then
        begin
          M5 := umlMD5String(@raster.Bits^[0], raster.Width * raster.Height * SizeOf(TRColor));
          HP := rHash[M5];
          if HP = nil then
            begin
              rHash.Add(M5, fontchar_p, True);
              RP.Add(fontchar_p, raster, raster.BoundsRectV2);
            end
          else
              HashMapTable[I] := PFontCharDefine(HP);
        end;
    end;
  FCritical.Release;
  DisposeObject(rHash);

  if RP.Count > 0 then
    begin
      if Status_ then
          DoStatus('build %s space...', [fontInfo_.Text]);
      RP.Margins := 4;
      RP.Build_Dynamic(C_MAXWORD * 1024, C_MAXWORD * 1024);

      FActivtedWord := 0;
      FWidth := Round(RP.MaxWidth);
      FHeight := Round(RP.MaxHeight);

      FBitRaster := GetMemory(FWidth * FHeight);
      FillPtrByte(FBitRaster, FWidth * FHeight, 0);

      if Status_ then
          DoStatus('compress %s raster...', [fontInfo_.Text]);
      for I := 0 to RP.Count - 1 do
        begin
          Rect_p := RP[I];
          if Rect_p^.error then
            begin
              if Status_ then
                  DoStatus('wordRaster Build Error');
              Continue;
            end;
          fontchar_p := PFontCharDefine(Rect_p^.Data1);
          raster := TMRaster(Rect_p^.Data2);

          r := Rect2Rect(Rect_p^.Rect);

          // set word info
          fontchar_p^.Activted := True;
          fontchar_p^.X := r.Left;
          fontchar_p^.Y := r.Top;
          fontchar_p^.w := r.Right - r.Left;
          fontchar_p^.h := r.Bottom - r.Top;

          // fill raster
          for Y := 0 to raster.Height - 1 do
            for X := 0 to raster.Width - 1 do
                FBitRaster^[(Y + r.Top) * FWidth + (X + r.Left)] := RColor2Gray(raster[X, Y]);

          inc(FActivtedWord);
        end;

      if Status_ then
          DoStatus('merge %s space...', [fontInfo_.Text]);
      for I := 0 to C_MAXWORD do
        if HashMapTable[I] <> @(FFontTable^[I]) then
            FFontTable^[I] := HashMapTable[I]^;
    end;

  DisposeObject(RP);
  FFontSize := fontSiz;
  FFontInfo := fontInfo_;
  if Status_ then
      DoStatus('build %s done.', [fontInfo_.Text]);
end;

function TFontRaster.ValidChar(c: TFontRasterChar): Boolean;
begin
  Result := FFontTable^[Word(c)].Activted;
end;

function TFontRaster.GetBox(c: TFontRasterChar): TRect;
begin
  with FFontTable^[Word(c)] do
    if Activted then
        Result := Rect(X, Y, X + w, Y + h)
    else
        Result := Rect(0, 0, 0, 0);
end;

function TFontRaster.ComputeBoundBox(c: TFontRasterChar): TRect;
var
  r, Box: TRect;
  MorphBin: TMorphBin;
  I, J: Integer;
begin
  FCritical.Acquire;
  if FCharacterBoundBoxCache^[Word(c)].Cache then
    begin
      Result := FCharacterBoundBoxCache^[Word(c)].Box;
    end
  else
    begin
      Result := Rect(0, 0, 0, 0);
      if ValidChar(c) then
        begin
          with FFontTable^[Word(c)] do
              r := Rect(X, Y, X + w, Y + h);

          MorphBin := TMorphBin.Create;
          MorphBin.SetSize(r.Right - r.Left + 1, r.Bottom - r.Top + 1);
          for J := 0 to MorphBin.Height - 1 do
            for I := 0 to MorphBin.Width - 1 do
                MorphBin[I, J] := FBitRaster^[(J + r.Top) * FWidth + (I + r.Left)] >= 50;
          Box := MorphBin.BoundsRect(True);
          DisposeObject(MorphBin);
          if (Box.Left < Box.Right) and (Box.Top < Box.Bottom) then
              Result := CalibrationRectInRect(Rect(r.Left + Box.Left - 1, r.Top + Box.Top - 1, r.Left + Box.Right + 2, r.Top + Box.Bottom + 2), Rect(0, 0, Width, Height));
        end;
      FCharacterBoundBoxCache^[Word(c)].Cache := True;
      FCharacterBoundBoxCache^[Word(c)].Box := Result;
    end;
  FCritical.Release;
end;

function TFontRaster.IsVisibled(c: TFontRasterChar): Boolean;
begin
  Result := RectArea(ComputeBoundBox(c)) > 0;
end;

procedure TFontRaster.Assign(source: TFontRaster);
begin
  Clear;
  FFontSize := source.FFontSize;
  FActivtedWord := source.FActivtedWord;
  FWidth := source.FWidth;
  FHeight := source.FHeight;
  FFontInfo := source.FFontInfo;
  FBitRaster := GetMemory(FWidth * FHeight);
  CopyPtr(@source.FBitRaster^[0], @FBitRaster^[0], FWidth * FHeight);
  CopyPtr(@source.FFontTable^[0], @FFontTable^[0], (C_MAXWORD + 1) * SizeOf(TFontCharDefine));
end;

procedure TFontRaster.LoadFromStream(stream: TCore_Stream);
var
  m64: TMS64;
begin
  if not FOnlyInstance then
      exit;

  Clear;
  m64 := TMS64.Create;
  DecompressStream(stream, m64);
  m64.Position := 0;

  m64.read(FFontSize, 4);
  m64.read(FActivtedWord, 4);
  m64.read(FWidth, 4);
  m64.read(FHeight, 4);
  FBitRaster := GetMemory(FWidth * FHeight);
  m64.read(FBitRaster^[0], FWidth * FHeight);
  m64.read(FFontTable^[0], (C_MAXWORD + 1) * SizeOf(TFontCharDefine));
  FFontInfo := m64.ReadString;

  DisposeObject(m64);
end;

procedure TFontRaster.SaveToStream(stream: TCore_Stream);
var
  m64: TMS64;
begin
  m64 := TMS64.CustomCreate(1024 * 1024);
  m64.write(FFontSize, 4);
  m64.write(FActivtedWord, 4);
  m64.write(FWidth, 4);
  m64.write(FHeight, 4);
  m64.write(FBitRaster^[0], FWidth * FHeight);
  m64.write(FFontTable^[0], (C_MAXWORD + 1) * SizeOf(TFontCharDefine));
  m64.WriteString(FFontInfo);

  MaxCompressStream(m64, stream);
  DisposeObject(m64);

  stream.Position := 0;
end;

procedure TFontRaster.LoadFromFile(filename: TPascalString);
var
  stream: TCore_Stream;
begin
  stream := TCore_FileStream.Create(filename, fmOpenRead);
  try
      LoadFromStream(stream);
  except
  end;
  DisposeObject(stream);
end;

procedure TFontRaster.SaveToFile(filename: TPascalString);
var
  stream: TCore_Stream;
begin
  stream := TCore_FileStream.Create(filename, fmCreate);
  try
      SaveToStream(stream);
  except
  end;
  DisposeObject(stream);
end;

function TFontRaster.BuildRaster(partitionLine: Boolean): TMRaster;
var
  raster: TMRaster;
  Y, X: Integer;
  FD: PFontCharDefine;
  r: TRect;
begin
  raster := NewRaster();
  raster.SetSize(FWidth, FHeight, RColor(0, 0, 0));
  for Y := 0 to FHeight - 1 do
    for X := 0 to FWidth - 1 do
        raster.PixelGray[X, Y] := FBitRaster^[Y * FWidth + X];

  if partitionLine then
    for X := 0 to C_MAXWORD do
      begin
        FD := @(FFontTable^[X]);
        r := Rect(FD^.X, FD^.Y, FD^.X + FD^.w, FD^.Y + FD^.h);
        raster.DrawRect(r, RColor($FF, 0, 0, 200));
      end;

  Result := raster;
end;

function TFontRaster.BuildMorphomatics(): TMorphomatics;
var
  I: Integer;
begin
  Result := TMorphomatics.Create;
  Result.SetSize(FWidth, FHeight);
  for I := 0 to FWidth * FHeight - 1 do
    if FBitRaster^[I] > 0 then
        Result.Bits^[I] := $FF / FBitRaster^[I]
    else
        Result.Bits^[I] := 0;
end;

procedure TFontRaster.ExportRaster(stream: TCore_Stream; partitionLine: Boolean);
var
  raster: TMRaster;
begin
  raster := BuildRaster(partitionLine);
  raster.SaveToStream(stream);
  DisposeObject(raster);
end;

procedure TFontRaster.ExportRaster(filename: TPascalString; partitionLine: Boolean);
var
  raster: TMRaster;
begin
  raster := BuildRaster(partitionLine);
  raster.SaveToFile(filename);
  DisposeObject(raster);
end;

function TFontRaster.CharSize(const c: TFontRasterChar): TPoint;
begin
  with FFontTable^[Word(c)] do
      Result := Point(w, h);
end;

{ A character the font table has no cell for cannot be measured or drawn, so a
  full width space used to collapse to nothing and glue two runs together.
  Substituting the ASCII space cell keeps the line breakable and keeps every
  layout that used U+3000 as a separator readable. }
function TFontRaster.EffectiveCellChar(C: TFontRasterChar): TFontRasterChar;

  { A character the atlas has no cell for is skipped by every loop below, i.e.
    it occupies no space and shows no ink: a separator silently vanishes and two
    words run together.  These substitutions keep the advance and the look of
    the few characters the demos write but the atlas lacks.  Measured against
    Wait_SystemFont_Init (probe Q:\Industry_Demo\Temp\probe304\fontendash.lpr):
    U+2013 box=0x0, U+2212 box=0x0, U+00A0 box=0x0, U+2002 box=0x0,
    U+FF0F box=0x0, U+2014 box=35x56, U+002D box=14x56, U+002F box=18x56,
    U+0020 box=10x56. }
  function Fallback(const Ch: TFontRasterChar): TFontRasterChar;
  begin
    case Word(Ch) of
      $3000: Result := #32;        { ideographic space -> space }
      $2002: Result := #32;        { en space -> space }
      $00A0: Result := #32;        { no break space -> space }
      $2013: Result := #$2014;     { en dash -> em dash (same mark, wider) }
      $2212: Result := #$002D;     { minus sign -> hyphen minus }
      $FF0F: Result := #$002F;     { fullwidth solidus -> solidus }
    else
      Result := Ch;
    end;
  end;

begin
  if FFontTable^[Word(C)].Activted then
      Result := C
  else
      Result := Fallback(C);
end;
function TFontRaster.TextSize(const s: TFontRasterString; charVec2List: TV2L): TVec2;
var
  I: Integer;
  c: TFontRasterChar;
  FD: PFontCharDefine;
  RP: TVec2;
  MH: byte;
begin
  Result := vec2(0, 0);
  RP := vec2(0, 0);
  MH := 0;
  for I := 1 to s.L do
    begin
      c := EffectiveCellChar(s[I]);
      FD := @(FFontTable^[Word(c)]);
      if FD^.h > MH then
          MH := FD^.h;

      if c = #10 then
        begin
          RP[0] := 0;
          RP[1] := RP[1] + MH + 1 + Y_Spacing;
          MH := 0;
          Continue;
        end;

      if c = #9 then
        begin
          RP[0] := RP[0] + (FFontTable^[32].w + 1 + X_Spacing) * 2;
          Continue;
        end;

      if c = #13 then
          Continue;

      if not FD^.Activted then
          Continue;

      if charVec2List <> nil then
          charVec2List.Add(RP[0] + (FD^.w + 1) * 0.5, RP[1] + (FD^.h + 1) * 0.5);
      RP[0] := RP[0] + FD^.w + X_Spacing;
      Result[0] := Max(Result[0], RP[0]);
    end;
  Result[1] := RP[1] + MH + 1 + Y_Spacing;
end;

function TFontRaster.TextSize(const s: TFontRasterString): TVec2;
begin
  Result := TextSize(s, nil);
end;

function TFontRaster.TextWidth(const s: TFontRasterString): Word;
var
  V: TVec2;
begin
  V := TextSize(s);
  Result := Round(V[0]);
end;

function TFontRaster.TextHeight(const s: TFontRasterString): Word;
var
  V: TVec2;
begin
  V := TextSize(s);
  Result := Round(V[1]);
end;

{ Ink extents.  The walk is the one TextSize performs (same advance, same
  tab and line break handling), but every glyph contributes its ink box from
  ComputeBoundBox instead of its cell, so the numbers describe what a viewer
  sees rather than the leading the atlas carries.  Results stay in atlas
  pixels; callers scale by Size / FontSize exactly as they do for TextSize. }
function TFontRaster.TextInkSize(const s: TFontRasterString; var InkTop: TGeoFloat): TVec2;
var
  I: Integer;
  c: TFontRasterChar;
  FD: PFontCharDefine;
  b: TRect;
  RP: TVec2;
  MH: byte;
  MinX, MinY, MaxX, MaxY: TGeoFloat;
begin
  Result := vec2(0, 0);
  InkTop := 0;
  RP := vec2(0, 0);
  MH := 0;
  MinX := 1E9;
  MinY := 1E9;
  MaxX := -1E9;
  MaxY := -1E9;
  for I := 1 to s.L do
    begin
      c := EffectiveCellChar(s[I]);
      FD := @(FFontTable^[Word(c)]);
      if FD^.h > MH then
          MH := FD^.h;

      if c = #10 then
        begin
          RP[0] := 0;
          RP[1] := RP[1] + MH + 1 + Y_Spacing;
          MH := 0;
          Continue;
        end;

      if c = #9 then
        begin
          RP[0] := RP[0] + (FFontTable^[32].w + 1 + X_Spacing) * 2;
          Continue;
        end;

      if c = #13 then
          Continue;

      if not FD^.Activted then
          Continue;

      b := ComputeBoundBox(c);
      if (b.Right > b.Left) and (b.Bottom > b.Top) then
        begin
          if RP[0] + (b.Left - FD^.X) < MinX then
              MinX := RP[0] + (b.Left - FD^.X);
          if RP[0] + (b.Right - FD^.X) > MaxX then
              MaxX := RP[0] + (b.Right - FD^.X);
          if RP[1] + (b.Top - FD^.Y) < MinY then
              MinY := RP[1] + (b.Top - FD^.Y);
          if RP[1] + (b.Bottom - FD^.Y) > MaxY then
              MaxY := RP[1] + (b.Bottom - FD^.Y);
        end;

      RP[0] := RP[0] + FD^.w + X_Spacing;
    end;
  if MaxX > MinX then
    begin
      Result[0] := MaxX - MinX;
      Result[1] := MaxY - MinY;
      InkTop := MinY;
    end;
end;

function TFontRaster.TextInkSize(const s: TFontRasterString): TVec2;
var
  t: TGeoFloat;
begin
  Result := TextInkSize(s, t);
end;

function TFontRaster.ComputeDrawBoundBox(Text: TFontRasterString; dstVec, Axis: TVec2; Angle, Scale: TGeoFloat; var DrawCoordinate, BoundBoxCoordinate: TArrayV2R4): TVec2;
var
  I: Integer;
  c: TFontRasterChar;
  FD: PFontCharDefine;
  centVec: TVec2;
  s, d: TRectV2;
  r: TRect;
  vSiz: TVec2;
  wp: TDeflectionPolygon;
  vl: TV2L;
  WI: Integer;
begin
  // compute rotate: also matrix transform
  vl := TV2L.Create;
  vSiz := TextSize(Text, vl);
  wp := TDeflectionPolygon.Create;
  wp.Position := Vec2Mul(vSiz, Axis);
  for WI := 0 to vl.Count - 1 do
      wp.AddPoint(vl[WI]^);
  DisposeObject(vl);
  wp.Position := Vec2Add(dstVec, Vec2Mul(vSiz, Axis));
  wp.Angle := Angle;
  wp.Scale := Scale;
  WI := 0;

  try
    SetLength(DrawCoordinate, Text.L);
    SetLength(BoundBoxCoordinate, Text.L);
    for I := 1 to Text.L do
      begin
        c := EffectiveCellChar(Text[I]);
        FD := @(FFontTable^[Word(c)]);

        if not FD^.Activted then
            Continue;
        if CharIn(c, [#10, #9, #13]) then
            Continue;

        // projection source
        s := RectV2(FD^.X, FD^.Y, FD^.X + FD^.w + 1, FD^.Y + FD^.h + 1);
        // projection target
        centVec := wp.Points[WI];
        d := RectV2(centVec, (FD^.w + 1) * Scale, (FD^.h + 1) * Scale);
        { whole pixel cell per glyph, only meaningful for axis aligned text }
        if (FontSampling = fsCrisp) and (Angle = 0) then
            d := font_crisp_snap_cell(centVec, FD^.w + 1, FD^.h + 1, Scale);

        // save target box
        DrawCoordinate[I - 1] := TV2Rect4.Init(d, Angle);
        // save bounds
        r := ComputeBoundBox(c);
        if (r.Left < r.Right) and (r.Top < r.Bottom) then
            BoundBoxCoordinate[I - 1] := TV2R4.Init(r).Projection(s, d, 0, Angle)
        else
            BoundBoxCoordinate[I - 1] := TV2R4.Init();

        inc(WI);
      end;
  finally
      DisposeObject(wp);
  end;
  Result := vSiz;
end;

function TFontRaster.ComputeDrawBoundBox(Text: TFontRasterString; dstVec, Axis: TVec2; Angle, Scale: TGeoFloat; var DrawCoordinate: TArrayV2R4): TVec2;
var
  I: Integer;
  c: TFontRasterChar;
  FD: PFontCharDefine;
  centVec: TVec2;
  s, d: TRectV2;
  r: TRect;
  vSiz: TVec2;
  wp: TDeflectionPolygon;
  vl: TV2L;
  WI: Integer;
begin
  // compute rotate: also matrix transform
  vl := TV2L.Create;
  vSiz := TextSize(Text, vl);
  wp := TDeflectionPolygon.Create;
  wp.Position := Vec2Mul(vSiz, Axis);
  for WI := 0 to vl.Count - 1 do
      wp.AddPoint(vl[WI]^);
  DisposeObject(vl);
  wp.Position := Vec2Add(dstVec, Vec2Mul(vSiz, Axis));
  wp.Angle := Angle;
  wp.Scale := Scale;
  WI := 0;

  try
    SetLength(DrawCoordinate, Text.L);
    for I := 1 to Text.L do
      begin
        c := EffectiveCellChar(Text[I]);
        FD := @(FFontTable^[Word(c)]);

        if not FD^.Activted then
            Continue;
        if CharIn(c, [#10, #9, #13]) then
            Continue;

        // projection source
        s := RectV2(FD^.X, FD^.Y, FD^.X + FD^.w + 1, FD^.Y + FD^.h + 1);
        // projection target
        centVec := wp.Points[WI];
        d := RectV2(centVec, (FD^.w + 1) * Scale, (FD^.h + 1) * Scale);
        { whole pixel cell per glyph, only meaningful for axis aligned text }
        if (FontSampling = fsCrisp) and (Angle = 0) then
            d := font_crisp_snap_cell(centVec, FD^.w + 1, FD^.h + 1, Scale);

        // save target box
        DrawCoordinate[I - 1] := TV2Rect4.Init(d, Angle);

        inc(WI);
      end;
  finally
      DisposeObject(wp);
  end;
  Result := vSiz;
end;

function TFontRaster.ComputeDrawCoordinate(Text: TFontRasterString; X, Y: TGeoFloat; RotateVec: TVec2; Angle, siz: TGeoFloat; var DrawCoordinate, BoundBoxCoordinate: TArrayV2R4): TVec2;
var
  fSiz: TVec2;
  sc: TGeoFloat;
  fPt: TVec2;
begin
  fSiz := TextSize(Text);
  sc := siz / FontSize;
  fPt := Vec2Mul(Vec2Sub(fSiz, Vec2Mul(fSiz, sc)), RotateVec);
  Result := ComputeDrawBoundBox(Text, vec2(X - fPt[0], Y - fPt[1]), RotateVec, Angle, sc, DrawCoordinate, BoundBoxCoordinate);
end;

function TFontRaster.ComputeDrawCoordinate(Text: TFontRasterString; X, Y: TGeoFloat; RotateVec: TVec2; Angle, siz: TGeoFloat; var DrawCoordinate: TArrayV2R4): TVec2;
var
  fSiz: TVec2;
  sc: TGeoFloat;
  fPt: TVec2;
begin
  fSiz := TextSize(Text);
  sc := siz / FontSize;
  fPt := Vec2Mul(Vec2Sub(fSiz, Vec2Mul(fSiz, sc)), RotateVec);
  Result := ComputeDrawBoundBox(Text, vec2(X - fPt[0], Y - fPt[1]), RotateVec, Angle, sc, DrawCoordinate);
end;

procedure TFontRaster.BuildRegionLOD(const Left, Top, W, H, Level: Integer; const Dest: TMRaster);
var
  cw, ch, nw, nh, l, x, y, i0, i1, j0, j1, ax, ay: Integer;
  buf_a, buf_b, tmpbuf: PByte;
  v: Integer;
  o: TRColorEntry;
begin
  if (Dest = nil) or (W <= 0) or (H <= 0) or (FBitRaster = nil) then
      exit;

  cw := W;
  ch := H;
  buf_a := GetMemory(cw * ch);
  buf_b := GetMemory(cw * ch);
  try
    // copy the atlas region out of the packed font bitmap
    for y := 0 to ch - 1 do
      begin
        ay := ClampInt(Top + y, 0, FHeight - 1);
        for x := 0 to cw - 1 do
          begin
            ax := ClampInt(Left + x, 0, FWidth - 1);
            buf_a[y * cw + x] := FBitRaster^[ay * FWidth + ax];
          end;
      end;

    { Recursive halving: every pass averages 2x2 of the previous pass, so after
      `Level` passes one output texel is the area average of the whole
      2^Level x 2^Level block and no atlas row/column is skipped.  The halving
      is ceil based and the second sample of an odd trailing row/column repeats
      the last one, so a one texel stem on the glyph edge cannot disappear. }
    for l := 1 to Level do
      begin
        nw := umlMax(1, (cw + 1) shr 1);
        nh := umlMax(1, (ch + 1) shr 1);
        for y := 0 to nh - 1 do
          begin
            i0 := umlMin(y shl 1, ch - 1);
            i1 := umlMin(i0 + 1, ch - 1);
            for x := 0 to nw - 1 do
              begin
                j0 := umlMin(x shl 1, cw - 1);
                j1 := umlMin(j0 + 1, cw - 1);
                v := Integer(buf_a[i0 * cw + j0]) + Integer(buf_a[i0 * cw + j1]) +
                  Integer(buf_a[i1 * cw + j0]) + Integer(buf_a[i1 * cw + j1]);
                buf_b[y * nw + x] := (v + 2) shr 2;
              end;
          end;
        tmpbuf := buf_a;
        buf_a := buf_b;
        buf_b := tmpbuf;
        cw := nw;
        ch := nh;
        if (cw <= 1) and (ch <= 1) then
            break;
      end;

    Dest.SetSize(cw, ch);
    for y := 0 to ch - 1 do
      for x := 0 to cw - 1 do
        begin
          v := buf_a[y * cw + x];
          o.R := v;
          o.G := v;
          o.B := v;
          o.A := $FF;
          Dest.FastPixel[x, y] := o.BGRA;
        end;
  finally
    FreeMemory(buf_a);
    FreeMemory(buf_b);
  end;
  Dest.DoChange;
end;

procedure TFontRaster.DrawBit(fontRect: TRect; Dst: TMRaster; DstRect: TV2Rect4; dstColor: TRColor; bilinear_sampling: Boolean; alpha: TGeoFloat);
var
  bak_userData: Pointer;
  bak_samplerLOD: Boolean;
  DD: TFontDrawState;
  tmp, lod: TMRaster;
  VM: TRasterVertex;
  srcW, srcH, ld: Integer;
  dstW, dstH: TGeoFloat;
begin
  { Glyph policy: see TFontSampling.  fsCrisp never pre reduces and always
    goes through the tapered gather, so the bilinear flag is forced on. }
  DD.Crisp := FontSampling = fsCrisp;
  if DD.Crisp then
    begin
      if not font_crisp_lut_ready then
          font_crisp_build_lut;
      bilinear_sampling := True;
    end;

  // init raster
  DD.Owner := Self;
  DD.DestColor := dstColor;
  DD.LodRaster := nil;
  { see the same block in Draw: the sampler proxy is cached, not allocated }
  if (FGlyphSampler = nil) or (FGlyphSampler.Width <> FWidth) or (FGlyphSampler.Height <> FHeight) then
    begin
      if FGlyphSampler = nil then
          FGlyphSampler := TMRaster.Create;
      FGlyphSampler.SetWorkMemory(nil, FWidth, FHeight);
    end;
  tmp := FGlyphSampler;

  // reset blend parameter
  VM := Dst.Vertex;
  bak_userData := VM.UserData;
  bak_samplerLOD := VM.SamplerLOD;
  VM.ComputeNearest := font_raster_ComputeNearest_;
  VM.ComputeLinear := font_raster_ComputeLinear_;
  VM.ComputeBlend := font_raster_ComputeBlend_;
  VM.UserData := @DD;
  { The glyph coverage comes out of UserData, not out of the sampler, so the
    generic texture LOD must stay out of this path; the glyph reduction below
    replaces it. }
  VM.SamplerLOD := False;

  srcW := fontRect.Right - fontRect.Left;
  srcH := fontRect.Bottom - fontRect.Top;
  dstW := RectWidth(DstRect.BoundRect);
  dstH := RectHeight(DstRect.BoundRect);

  ld := 0;
  if (not DD.Crisp) and (srcW > 0) and (srcH > 0) and (dstW > 0) and (dstH > 0) then
      ld := Downsample_SelectLevel(umlMax(srcW / dstW, srcH / dstH));

  { residual glyph footprint in texels of the sampled bitmap: the source side
    of the draw divided by the reduction, so 1 means one texel per pixel and
    (1, 2) means the linear sampler has to integrate that width }
  DD.LodSigma := 1.0;
  if (dstW > 0) and (dstH > 0) then
    begin
      DD.LodSigma := umlMax(srcW / dstW, srcH / dstH);
      if ld > 0 then
          DD.LodSigma := DD.LodSigma / (Int64(1) shl ld);
      if DD.LodSigma < 1 then DD.LodSigma := 1;
      if DD.LodSigma > 4 then DD.LodSigma := 4;
    end;

  lod := nil;
  try
    if ld > 0 then
      begin
        lod := TMRaster.Create;
        BuildRegionLOD(fontRect.Left, fontRect.Top, srcW, srcH, ld, lod);
        DD.LodRaster := lod;
        VM.DrawRect(TV2Rect4.Init(RectV2(0, 0, lod.Width, lod.Height), 0), DstRect, lod, bilinear_sampling, alpha);
      end
    else
        // vertex draw
        VM.DrawRect(TV2Rect4.Init(fontRect, 0), DstRect, tmp, bilinear_sampling, alpha);
  finally
    if lod <> nil then
        DisposeObject(lod);

    // restore blend parameter
    VM.ComputeBlend := Vertex_ComputeBlend;
    VM.ComputeNearest := Vertex_ComputeNearest;
    VM.ComputeLinear := Vertex_ComputeLinear;
    VM.UserData := bak_userData;
    VM.SamplerLOD := bak_samplerLOD;

    // tmp is the shared glyph sampler proxy now, not a per call raster
  end;
end;

{ ---------------------------------------------------------------------------
  fsCrisp glyph mask cache

  fsCrisp snaps every glyph cell to whole pixels (font_crisp_snap_cell), so the
  cell -> atlas mapping of an axis aligned draw is a pure translation: a pixel
  of the cell is sampled at the same place wherever the glyph lands, as long as
  the snapped cell size and the footprint sigma agree.  That makes the coverage
  a property of (character, cell size, sigma) alone.

  The per pixel gather that produces that coverage is the most expensive thing
  on the software path (measured 88 us for one 11 px glyph, i.e. ~1.3 us per
  destination pixel, versus 2.7 ns for a solid fill pixel), and a page of static
  text pays it every frame.  So the cell is rendered ONCE through the very same
  vertex path into a tiny raster and the alpha it produced is kept as one byte
  per pixel; drawing a glyph afterwards is a mask blit.

  Capturing on the real path is deliberate.  The mask is literally what the
  sampler wrote, so a cached draw and an uncached draw cannot drift apart by a
  rounding step, and any future change to the crisp kernel is picked up
  automatically.  Vertex_ComputeBlend is reused for the blit for the same
  reason: alpha max against the destination, BlendMem / BlendMemEx, unchanged.
--------------------------------------------------------------------------- }

const
  { a page of text uses a few hundred distinct cells; the cap only bounds
    memory when a caller draws an ever changing size ramp }
  C_GlyphMaskMax = 8192;

procedure TFontRaster.GlyphMaskClear;
var
  i: Integer;
begin
  if FGlyphLock = nil then
      exit;
  FGlyphLock.Acquire;
  try
    for i := 0 to Length(FGlyphMasks) - 1 do
      if FGlyphMasks[i].Bits <> nil then
          FreeMemory(FGlyphMasks[i].Bits);
    SetLength(FGlyphMasks, 0);
    FGlyphMaskNum := 0;
    if FGlyphCell <> nil then
        DisposeObjectAndNil(FGlyphCell);
    if FGlyphSampler <> nil then
        DisposeObjectAndNil(FGlyphSampler);
  finally
    FGlyphLock.Release;
  end;
end;

function TFontRaster.GlyphMaskFind(const Key: Int64): PGlyphMask;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to FGlyphMaskNum - 1 do
    if FGlyphMasks[i].Key = Key then
      begin
        Result := @FGlyphMasks[i];
        exit;
      end;
end;

{ Renders one snapped cell through the vertex path and keeps its coverage.

  Called with FGlyphLock held.  DD is the draw state of the string being drawn
  and supplies LodSigma / Crisp; only the character changes between calls, so
  the capture reproduces exactly the state the direct path would have used. }
function TFontRaster.GlyphMaskBake(DD: PFontDrawState; const Key: Int64; const Code: Word;
  SrcX, SrcY, SrcW, SrcH, CellW, CellH: Integer): PGlyphMask;
var
  capVM: TRasterVertex;
  bits: PByte;
  i, n: Integer;
begin
  Result := nil;
  if (CellW <= 0) or (CellH <= 0) or (CellW * CellH > 65536) then
      exit;

  if (FGlyphSampler = nil) or (FGlyphSampler.Width <> FWidth) or (FGlyphSampler.Height <> FHeight) then
    begin
      if FGlyphSampler = nil then
          FGlyphSampler := TMRaster.Create;
      FGlyphSampler.SetWorkMemory(nil, FWidth, FHeight);
    end;

  if (FGlyphCell = nil) or (FGlyphCell.Width <> CellW) or (FGlyphCell.Height <> CellH) then
    begin
      if FGlyphCell = nil then
          FGlyphCell := TMRaster.Create;
      { a fresh allocation also clears it: the capture blends onto transparent
        black and reads the resulting alpha, so a dirty cell would accumulate }
      FGlyphCell.SetSize(CellW, CellH, RColor(0, 0, 0, 0));
    end
  else
      FGlyphCell.SetSize(CellW, CellH, RColor(0, 0, 0, 0));

  capVM := FGlyphCell.Vertex;
  capVM.UserData := DD;
  capVM.ComputeNearest := font_raster_ComputeNearest_;
  capVM.ComputeLinear := font_raster_ComputeLinear_;
  capVM.ComputeBlend := font_raster_ComputeBlend_;
  capVM.SamplerLOD := False;
  capVM.BeginUpdate;
  try
    capVM.DrawRect(TV2Rect4.Init(RectV2(SrcX, SrcY, SrcX + SrcW, SrcY + SrcH), 0),
      TV2Rect4.Init(RectV2(0, 0, CellW, CellH), 0), FGlyphSampler, True, 1.0);
  finally
    capVM.EndUpdate;
    capVM.UserData := nil;
  end;

  n := CellW * CellH;
  bits := GetMemory(n);
  for i := 0 to n - 1 do
      bits[i] := TRColorEntry(FGlyphCell.FBits^[i]).A;

  if FGlyphMaskNum >= Length(FGlyphMasks) then
    begin
      if FGlyphMaskNum >= C_GlyphMaskMax then
        begin
          { drop everything rather than grow without bound; the next frames
            rebuild the cells they actually use }
          for i := 0 to FGlyphMaskNum - 1 do
            if FGlyphMasks[i].Bits <> nil then
                FreeMemory(FGlyphMasks[i].Bits);
          SetLength(FGlyphMasks, 0);
          FGlyphMaskNum := 0;
        end;
      SetLength(FGlyphMasks, umlMax(64, FGlyphMaskNum * 2));
    end;

  { no "with" here on purpose: the field names Key and Bits would shadow the
    parameter and the local of the same name, turning the store into field :=
    field, which silently kept every mask empty }
  i := FGlyphMaskNum;
  FGlyphMasks[i].Key := Key;
  FGlyphMasks[i].W := CellW;
  FGlyphMasks[i].H := CellH;
  FGlyphMasks[i].Bits := bits;
  Result := @FGlyphMasks[i];
  inc(FGlyphMaskNum);
end;

{ Draws one snapped cell from the cache, baking it on first use.

  Returns False when the cell cannot be served this way, and the caller then
  falls back to the vertex path.  Blending mirrors FillFragment: the same
  bounds test, the same per update writer id (so two glyphs of one string that
  overlap do not blend twice), then Vertex_ComputeBlend with the same master
  alpha the rasterizer would have used. }
function TFontRaster.GlyphMaskDraw(Dst: TMRaster; VM: TRasterVertex; DD: PFontDrawState;
  const Code: Word; SrcX, SrcY, SrcW, SrcH, CellX, CellY, CellW, CellH: Integer;
  const Alpha: TGeoFloat): Boolean;
var
  mask: PGlyphMask;
  bits: PByte;
  tex_alpha: Cardinal;
  wb: PByte;
  id: Byte;
  px, py, xx, yy, bitX, rowBits: Integer;
  cov: Byte;
  ce: TRColorEntry;
  b: TRColor;
  sigmaBits: Cardinal;
  key: Int64;
begin
  Result := False;
  if (FGlyphLock = nil) or (Dst = nil) or (VM = nil) or (DD = nil) then
      exit;

  if Alpha > 1.0 then
      tex_alpha := ClampByte(Trunc(Alpha))
  else
      tex_alpha := ClampByte(Trunc(Alpha * $FF));

  { the cell size and sigma are part of the key, so the bake cannot collide with
    a mask captured under different settings }
  sigmaBits := PCardinal(@DD^.LodSigma)^;
  key := Int64(Code) or (Int64(CellW and $FF) shl 16) or (Int64(CellH and $FF) shl 24)
    or (Int64(sigmaBits) shl 32);

  FGlyphLock.Acquire;
  try
    mask := GlyphMaskFind(key);
    if mask = nil then
      begin
        mask := GlyphMaskBake(DD, key, Code, SrcX, SrcY, SrcW, SrcH, CellW, CellH);
        inc(FontGlyphMaskBakes);
      end
    else
        inc(FontGlyphMaskHits);
    if (mask = nil) or (mask^.Bits = nil) then
        exit;

    bits := mask^.Bits;
    Dst.ReadyBits;
    wb := @VM.FNearestWriteBuffer[0];
    id := VM.FNearestWriterID;
    for py := 0 to CellH - 1 do
      begin
        yy := CellY + py;
        if (yy < 0) or (yy >= Dst.Height) then
            Continue;
        rowBits := py * CellW;
        bitX := yy * Dst.Width + CellX;
        for px := 0 to CellW - 1 do
          begin
            cov := bits[rowBits + px];
            if cov <> 0 then
              begin
                xx := CellX + px;
                if (xx >= 0) and (xx < Dst.Width) and (bitX >= 0) and (bitX < VM.WindowSize)
                  and (wb[bitX] <> id) then
                  begin
                    wb[bitX] := id;
                    b := Dst.FBits^[bitX];
                    ce.BGRA := DD^.DestColor;
                    ce.A := cov;
                    Vertex_ComputeBlend(VM, ce.BGRA, tex_alpha, b);
                    Dst.FBits^[bitX] := b;
                  end;
              end;
            inc(bitX);
          end;
      end;
    inc(FontGlyphMaskBlitPixels, Int64(CellW) * CellH);
    Result := True;
  finally
    FGlyphLock.Release;
  end;
end;

function TFontRaster.Draw(Text: TFontRasterString; Dst: TMRaster; dstVec: TVec2; dstColor: TRColor; bilinear_sampling: Boolean; alpha: TGeoFloat; Axis: TVec2; Angle, Scale: TGeoFloat; var DrawCoordinate: TArrayV2R4): TVec2;
var
  bak_userData: Pointer;
  bak_samplerLOD: Boolean;
  DD: TFontDrawState;
  tmp, lod: TMRaster;
  VM: TRasterVertex;
  I: Integer;
  c: TFontRasterChar;
  FD: PFontCharDefine;
  centVec: TVec2;
  s, d: TRectV2;
  vSiz: TVec2;
  wp: TDeflectionPolygon;
  vl: TV2L;
  WI: Integer;
  glyph_lod: Integer;
  crisp: Boolean;
begin
  // init raster
  DD.Owner := Self;
  DD.DestColor := dstColor;
  DD.LodRaster := nil;
  { see the same block in Draw: the sampler proxy is cached, not allocated }
  if (FGlyphSampler = nil) or (FGlyphSampler.Width <> FWidth) or (FGlyphSampler.Height <> FHeight) then
    begin
      if FGlyphSampler = nil then
          FGlyphSampler := TMRaster.Create;
      FGlyphSampler.SetWorkMemory(nil, FWidth, FHeight);
    end;
  tmp := FGlyphSampler;

  // reset blend parameter
  VM := Dst.Vertex;
  bak_userData := VM.UserData;
  bak_samplerLOD := VM.SamplerLOD;
  VM.ComputeNearest := font_raster_ComputeNearest_;
  VM.ComputeLinear := font_raster_ComputeLinear_;
  VM.ComputeBlend := font_raster_ComputeBlend_;
  VM.UserData := @DD;
  { See DrawBit: the glyph is fetched through UserData, so generic texture LOD
    is disabled here and replaced by the per-glyph reduction below. }
  VM.SamplerLOD := False;

  { Glyph policy for this whole string (see TFontSampling). }
  crisp := FontSampling = fsCrisp;
  DD.Crisp := crisp;
  if crisp then
    begin
      if not font_crisp_lut_ready then
          font_crisp_build_lut;
      bilinear_sampling := True;
    end;

  { Number of halvings for the glyphs of this draw.  Scale is uniform, and one
    glyph texel maps to Scale destination pixels, so the texel footprint is
    1/Scale and every glyph of the string needs the same level. }
  glyph_lod := 0;
  if (not crisp) and (Scale > 0) and (Scale < 1.0) then
      glyph_lod := Downsample_SelectLevel(1.0 / Scale);

  {$IFDEF FONT_DEBUG}
  WriteLn('[fontdraw] len=', Text.L, ' scale=', Scale, ' lod=', glyph_lod,
    ' crisp=', Ord(crisp), ' dst=', Dst.Width, 'x', Dst.Height);
  {$ENDIF}

  { residual glyph footprint in texels of the sampled bitmap: atlas texels per
    destination pixel divided by the reduction }
  DD.LodSigma := 1.0;
  if Scale > 0 then
    begin
      DD.LodSigma := 1.0 / Scale;
      if glyph_lod > 0 then
          DD.LodSigma := DD.LodSigma / (Int64(1) shl glyph_lod);
      if DD.LodSigma < 1 then DD.LodSigma := 1;
      if DD.LodSigma > 4 then DD.LodSigma := 4;
    end;

  // compute rotate: also matrix transform
  vl := TV2L.Create;
  vSiz := TextSize(Text, vl);
  wp := TDeflectionPolygon.Create;
  wp.Position := Vec2Mul(vSiz, Axis);
  for WI := 0 to vl.Count - 1 do
      wp.AddPoint(vl[WI]^);
  DisposeObject(vl);
  wp.Position := Vec2Add(dstVec, Vec2Mul(vSiz, Axis));
  wp.Angle := Angle;
  wp.Scale := Scale;
  WI := 0;

  lod := nil;
  // process vertex
  VM.BeginUpdate;
  try
    SetLength(DrawCoordinate, Text.L);
    for I := 1 to Text.L do
      begin
        c := EffectiveCellChar(Text[I]);
        FD := @(FFontTable^[Word(c)]);

        if not FD^.Activted then
            Continue;
        if CharIn(c, [#10, #9, #13]) then
            Continue;

        // projection source
        s := RectV2(FD^.X, FD^.Y, FD^.X + FD^.w + 1, FD^.Y + FD^.h + 1);
        // projection target
        centVec := wp.Points[WI];
        d := RectV2(centVec, (FD^.w + 1) * Scale, (FD^.h + 1) * Scale);
        { whole pixel cell per glyph, only meaningful for axis aligned text }
        if (FontSampling = fsCrisp) and (Angle = 0) then
            d := font_crisp_snap_cell(centVec, FD^.w + 1, FD^.h + 1, Scale);

        // save target box
        DrawCoordinate[I - 1] := TV2Rect4.Init(d, Angle);

        { fsCrisp + axis aligned: the snapped cell is a pure translation of a
          cell whose coverage depends only on (character, cell size, sigma), so
          the mask cache can serve it.  Returns False for a cell too large to
          cache, and the vertex path below then draws it as before. }
        if crisp and (Angle = 0) and FontGlyphMaskCache and
           GlyphMaskDraw(Dst, VM, @DD, Word(c),
             FD^.X, FD^.Y, FD^.w + 1, FD^.h + 1,
             Round(d[0, 0]), Round(d[0, 1]),
             Round(d[1, 0]) - Round(d[0, 0]), Round(d[1, 1]) - Round(d[0, 1]),
             alpha) then
          begin
            inc(WI);
            Continue;
          end;

        {$IFDEF FONT_DEBUG}
        if I <= 2 then
            WriteLn('[fontglyph] w=', FD^.w, ' h=', FD^.h, ' act=', FD^.Activted,
              ' cell=', d[0, 0], ',', d[0, 1], ' .. ', d[1, 0], ',', d[1, 1],
              ' lodraster=', NativeUInt(DD.LodRaster));
        {$ENDIF}

        if glyph_lod > 0 then
          begin
            { The glyph is smaller on screen than in the atlas: reduce its alpha
              bitmap first, then stretch the small one.  Sampling the atlas
              directly would step over whole rows/columns of the glyph and drop
              the strokes of small text. }
            if lod = nil then
                lod := TMRaster.Create;
            BuildRegionLOD(FD^.X, FD^.Y, FD^.w + 1, FD^.h + 1, glyph_lod, lod);
            DD.LodRaster := lod;
            VM.DrawRect(TV2Rect4.Init(RectV2(0, 0, lod.Width, lod.Height), 0), DrawCoordinate[I - 1], lod, bilinear_sampling, alpha);
          end
        else
          begin
            DD.LodRaster := nil;
            // vertex draw
            VM.DrawRect(TV2Rect4.Init(s, 0), DrawCoordinate[I - 1], tmp, bilinear_sampling, alpha);
          end;

        // next transform
        inc(WI);
      end;
  finally
    VM.EndUpdate;

    if lod <> nil then
        DisposeObject(lod);

    DisposeObject(wp);
    { tmp is the shared glyph sampler proxy now, not a per call raster }

    // restore blend parameter
    VM.ComputeBlend := Vertex_ComputeBlend;
    VM.ComputeNearest := Vertex_ComputeNearest;
    VM.ComputeLinear := Vertex_ComputeLinear;
    VM.UserData := bak_userData;
    VM.SamplerLOD := bak_samplerLOD;
  end;
  Result := vSiz;
end;

function TFontRaster.Draw(Text: TFontRasterString; Dst: TMRaster; dstVec: TVec2; dstColor: TRColor; bilinear_sampling: Boolean; alpha: TGeoFloat; Axis: TVec2; Angle, Scale: TGeoFloat): TVec2;
var
  DrawCoordinate: TArrayV2R4;
begin
  Result := Draw(Text, Dst, dstVec, dstColor, bilinear_sampling, alpha, Axis, Angle, Scale, DrawCoordinate);
end;

procedure TFontRaster.Draw(Text: TFontRasterString; Dst: TMRaster; dstVec: TVec2; dstColor: TRColor);
begin
  Draw(Text, Dst, dstVec, dstColor, True, 1.0, vec2(0.5, 0.5), 0, 1);
end;

function TFontRaster.BuildText(Text: TFontRasterString; RotateVec: TVec2; Angle, alpha, siz: TGeoFloat; TextColor: TRColor;
  var DrawCoordinate, BoundBoxCoordinate: TArrayV2R4): TMRaster;
var
  s: TVec2;
  r2: TRectV2;
  X, Y, w, h: Integer;
begin
  s := TextSize(Text);
  r2 := TV2R4.Init(RectV2(0, 0, s), Vec2Mul(s, RotateVec), Angle).Mul(siz / FontSize).BoundRect();
  X := Round(abs(r2[0, 0]));
  Y := Round(abs(r2[0, 1]));
  w := Round(RectWidth(r2));
  h := Round(RectHeight(r2));
  Result := NewRaster();
  Result.SetSize(w, h, 0);
  DrawText(Text, Result, X, Y, RotateVec, Angle, alpha, siz, TextColor);
  ComputeDrawCoordinate(Text, X, Y, RotateVec, Angle, siz, DrawCoordinate, BoundBoxCoordinate);
end;

function TFontRaster.BuildText(Edge: Integer; Text: TFontRasterString; RotateVec: TVec2; Angle, alpha, siz: TGeoFloat; TextColor: TRColor; var DrawCoordinate, BoundBoxCoordinate: TArrayV2R4): TMRaster;
var
  s: TVec2;
  r2: TRectV2;
  X, Y, w, h: Integer;
begin
  s := TextSize(Text);
  r2 := TV2R4.Init(RectV2(0, 0, s), Vec2Mul(s, RotateVec), Angle).Mul(siz / FontSize).BoundRect();
  X := Round(abs(r2[0, 0])) + Edge;
  Y := Round(abs(r2[0, 1])) + Edge;
  w := Round(RectWidth(r2)) + Edge * 2;
  h := Round(RectHeight(r2)) + Edge * 2;
  Result := NewRaster();
  Result.SetSize(w, h, 0);
  DrawText(Text, Result, X, Y, RotateVec, Angle, alpha, siz, TextColor);
  ComputeDrawCoordinate(Text, X, Y, RotateVec, Angle, siz, DrawCoordinate, BoundBoxCoordinate);
end;

function TFontRaster.BuildEffectText(Edge: Integer; Text: TFontRasterString; RotateVec: TVec2; Angle, alpha, siz: TGeoFloat; TextColor: TRColor): TMRaster;
var
  s: TVec2;
  r2: TRectV2;
  X, Y, w, h: Integer;
begin
  s := TextSize(Text);
  r2 := TV2R4.Init(RectV2(0, 0, s), Vec2Mul(s, RotateVec), Angle).Mul(siz / FontSize).BoundRect();
  X := Round(abs(r2[0, 0])) + Edge;
  Y := Round(abs(r2[0, 1])) + Edge;
  w := Round(RectWidth(r2)) + Edge * 2;
  h := Round(RectHeight(r2)) + Edge * 2;
  Result := NewRaster();
  Result.SetSize(w, h, 0);
  DrawText(Text, Result, X, Y, RotateVec, Angle, alpha, siz, TextColor);
end;

function TFontRaster.BuildEffectText_Edge(Text: TFontRasterString; RotateVec: TVec2; Angle, alpha, siz: TGeoFloat; TextColor, EdgeColor: TRColor): TMRaster;
begin
  Result := BuildEffectText(Round(siz * 0.15), Text, RotateVec, Angle, alpha, siz, TextColor);
  Result.FillNoneBGColorAlphaBorder(0, EdgeColor, Round(siz * 0.1));
end;

class function TFontRaster.BuildTextRaster(Random_: TRandom; PhysicsBox_: Boolean; X_Spacing_, Y_Spacing_: Integer; Margin_: TGeoFloat;
  Fonts: TFontRasterList; FontSize_, Angle_: TGeoFloat; Text_: TFontRasterArrayString; var OutputInfo: TFontTextInfos): TMRaster;
type
  TInternal_ = record
    Font: TFontRaster;
    Text: TFontRasterString;
    Box, PhyBox: TArrayV2R4;
    raster: TRaster;
  end;

  PInternal_ = ^TInternal_;

  function rand(min_, max_: TGeoFloat): TGeoFloat;
  begin
    Result := umlRandomRangeS(Random_, min_, max_)
  end;

var
  RP: TRectPacking;
  I, J: Integer;
  p: PInternal_;
  tmpFont: TFontRaster;
  arry: array of TInternal_;
begin
  RP := TRectPacking.Create;
  SetLength(arry, Length(Text_));

  for I := 0 to Length(Text_) - 1 do
    begin
      p := @arry[I];
      p^.Font := Fonts[umlRandomRange(Random_, 0, Fonts.Count - 1)];
      p^.Text := Text_[I];

      tmpFont := TFontRaster.Create(p^.Font);
      tmpFont.X_Spacing := X_Spacing_;
      tmpFont.Y_Spacing := Y_Spacing_;

      p^.raster := tmpFont.BuildText(p^.Text, vec2(0.5, 0.5), rand(-Angle_, Angle_), 1, rand(FontSize_ - 10, FontSize_ + 10), RandomRColor, p^.Box, p^.PhyBox);
      DisposeObject(tmpFont);
      if PhysicsBox_ then
          p^.Box := p^.PhyBox;
      RP.Add(p, nil, p^.raster.BoundsRectV2);
    end;

  RP.Margins := Margin_;
  RP.Build();

  Result := NewRaster();
  Result.SetSizeF(RP.MaxWidth, RP.MaxHeight, RColor(0, 0, 0, 0));
  SetLength(OutputInfo, RP.Count);

  for I := 0 to RP.Count - 1 do
    begin
      p := RP[I]^.Data1;
      p^.raster.ProjectionTo(Result, p^.raster.BoundsRectV20, RP[I]^.Rect, False, 1.0);
      OutputInfo[I].Font := p^.Font;
      OutputInfo[I].Text := p^.Text;
      SetLength(OutputInfo[I].Box, Length(p^.Box));
      for J := 0 to Length(p^.Box) - 1 do
          OutputInfo[I].Box[J] := p^.Box[J].Projection(p^.raster.BoundsRectV20, RP[I]^.Rect);
      SetLength(OutputInfo[I].PhysicsBox, Length(p^.PhyBox));
      for J := 0 to Length(p^.PhyBox) - 1 do
          OutputInfo[I].PhysicsBox[J] := p^.PhyBox[J].Projection(p^.raster.BoundsRectV20, RP[I]^.Rect);
      DisposeObject(p^.raster);
    end;
  DisposeObject(RP);
  SetLength(arry, 0);
end;

class function TFontRaster.BuildTextRaster(Random_: TRandom; PhysicsBox_: Boolean; X_Spacing_, Y_Spacing_: Integer; Margin_: TGeoFloat;
  Fonts: TFontRasterList; FontSize_, Angle_: TGeoFloat; Text_: TFontRasterString; var OutputInfo: TFontTextInfos): TMRaster;
type
  TInternal_ = record
    Font: TFontRaster;
    Text: TFontRasterString;
    Box, PhyBox: TArrayV2R4;
    raster: TRaster;
  end;

  PInternal_ = ^TInternal_;

  function rand(min_, max_: TGeoFloat): TGeoFloat;
  begin
    Result := umlRandomRangeS(Random_, min_, max_)
  end;

var
  RP: TRectPacking;
  I, J: Integer;
  p: PInternal_;
  tmpFont: TFontRaster;
  arry: array of TInternal_;
begin
  RP := TRectPacking.Create;
  SetLength(arry, Fonts.Count);

  for I := 0 to Fonts.Count - 1 do
    begin
      p := @arry[I];
      p^.Font := Fonts[I];
      p^.Text := Text_;

      tmpFont := TFontRaster.Create(p^.Font);
      tmpFont.X_Spacing := X_Spacing_;
      tmpFont.Y_Spacing := Y_Spacing_;

      p^.raster := tmpFont.BuildText(p^.Text, vec2(0.5, 0.5), rand(-Angle_, Angle_), 1, rand(FontSize_ - 10, FontSize_ + 10), RandomRColor, p^.Box, p^.PhyBox);
      DisposeObject(tmpFont);
      if PhysicsBox_ then
          p^.Box := p^.PhyBox;
      RP.Add(p, nil, p^.raster.BoundsRectV2);
    end;

  RP.Margins := Margin_;
  RP.Build();

  Result := NewRaster();
  Result.SetSizeF(RP.MaxWidth, RP.MaxHeight, RColor(0, 0, 0, 0));
  SetLength(OutputInfo, RP.Count);

  for I := 0 to RP.Count - 1 do
    begin
      p := RP[I]^.Data1;
      p^.raster.ProjectionTo(Result, p^.raster.BoundsRectV20, RP[I]^.Rect, False, 1.0);
      OutputInfo[I].Font := p^.Font;
      OutputInfo[I].Text := p^.Text;
      SetLength(OutputInfo[I].Box, Length(p^.Box));
      for J := 0 to Length(p^.Box) - 1 do
          OutputInfo[I].Box[J] := p^.Box[J].Projection(p^.raster.BoundsRectV20, RP[I]^.Rect);
      SetLength(OutputInfo[I].PhysicsBox, Length(p^.PhyBox));
      for J := 0 to Length(p^.PhyBox) - 1 do
          OutputInfo[I].PhysicsBox[J] := p^.PhyBox[J].Projection(p^.raster.BoundsRectV20, RP[I]^.Rect);
      DisposeObject(p^.raster);
    end;
  DisposeObject(RP);
  SetLength(arry, 0);
end;

class function TFontRaster.BuildTextRaster(PhysicsBox_: Boolean; X_Spacing_, Y_Spacing_: Integer; Margin_: TGeoFloat;
  Fonts: TFontRasterList; FontSize_, Angle_: TGeoFloat; Text_: TFontRasterString; color_: TRColor; var OutputInfo: TFontTextInfos): TMRaster;
type
  TInternal_ = record
    Font: TFontRaster;
    Text: TFontRasterString;
    Box, PhyBox: TArrayV2R4;
    raster: TRaster;
  end;

  PInternal_ = ^TInternal_;

var
  RP: TRectPacking;
  I, J: Integer;
  p: PInternal_;
  tmpFont: TFontRaster;
  arry: array of TInternal_;
begin
  RP := TRectPacking.Create;
  SetLength(arry, Fonts.Count);

  for I := 0 to Fonts.Count - 1 do
    begin
      p := @arry[I];
      p^.Font := Fonts[I];
      p^.Text := Text_;

      tmpFont := TFontRaster.Create(p^.Font);
      tmpFont.X_Spacing := X_Spacing_;
      tmpFont.Y_Spacing := Y_Spacing_;
      p^.raster := tmpFont.BuildText(p^.Text, vec2(0.5, 0.5), Angle_, 1, FontSize_, color_, p^.Box, p^.PhyBox);
      DisposeObject(tmpFont);
      if PhysicsBox_ then
          p^.Box := p^.PhyBox;
      RP.Add(p, nil, p^.raster.BoundsRectV2);
    end;

  RP.Margins := Margin_;
  RP.Build();

  Result := NewRaster();
  Result.SetSizeF(RP.MaxWidth, RP.MaxHeight, RColor(0, 0, 0, 0));
  SetLength(OutputInfo, RP.Count);

  for I := 0 to RP.Count - 1 do
    begin
      p := RP[I]^.Data1;
      p^.raster.ProjectionTo(Result, p^.raster.BoundsRectV20, RP[I]^.Rect, False, 1.0);
      OutputInfo[I].Font := p^.Font;
      OutputInfo[I].Text := p^.Text;
      SetLength(OutputInfo[I].Box, Length(p^.Box));
      for J := 0 to Length(p^.Box) - 1 do
          OutputInfo[I].Box[J] := p^.Box[J].Projection(p^.raster.BoundsRectV20, RP[I]^.Rect);
      SetLength(OutputInfo[I].PhysicsBox, Length(p^.PhyBox));
      for J := 0 to Length(p^.PhyBox) - 1 do
          OutputInfo[I].PhysicsBox[J] := p^.PhyBox[J].Projection(p^.raster.BoundsRectV20, RP[I]^.Rect);
      DisposeObject(p^.raster);
    end;
  DisposeObject(RP);
  SetLength(arry, 0);
end;

function TFontRaster.ComputeTextSize(Text: TFontRasterString; RotateVec: TVec2; Angle, siz: TGeoFloat): TVec2;
var
  s: TVec2;
  r2: TRectV2;
begin
  s := TextSize(Text);
  r2 := TV2R4.Init(RectV2(0, 0, s), Vec2Mul(s, RotateVec), Angle).Mul(siz / FontSize).BoundRect();
  Result := RectSize(r2);
end;

function TFontRaster.ComputeTextConvexHull(Text: TFontRasterString; X, Y: TGeoFloat; RotateVec: TVec2; Angle, siz: TGeoFloat): TArrayVec2;
var
  DrawCoordinate, BoundBoxCoordinate: TArrayV2R4;
  L: TV2L;
  I: Integer;
begin
  ComputeDrawCoordinate(Text, X, Y, RotateVec, Angle, siz, DrawCoordinate, BoundBoxCoordinate);
  L := TV2L.Create;
  for I := 0 to Length(BoundBoxCoordinate) - 1 do
    if BoundBoxCoordinate[I].Area > 0 then
        L.Add(BoundBoxCoordinate[I]);
  L.ConvexHull;
  Result := L.BuildArray();
  DisposeObject(L);
end;

procedure TFontRaster.DrawText(Text: TFontRasterString; Dst: TMRaster; X, Y: TGeoFloat; RotateVec: TVec2; Angle, alpha, siz: TGeoFloat; TextColor: TRColor);
var
  fSiz: TVec2;
  sc: TGeoFloat;
  fPt: TVec2;
begin
  fSiz := TextSize(Text);
  sc := siz / FontSize;
  fPt := Vec2Mul(Vec2Sub(fSiz, Vec2Mul(fSiz, sc)), RotateVec);
  Draw(Text, Dst, vec2(X - fPt[0], Y - fPt[1]), TextColor, True, alpha, RotateVec, Angle, sc);
end;

procedure TFontRaster.DrawText(Text: TFontRasterString; Dst: TMRaster; X, Y: TGeoFloat; siz: TGeoFloat; TextColor: TRColor);
begin
  DrawText(Text, Dst, X, Y, vec2(0.5, 0.5), 0, 1, siz, TextColor);
end;

procedure TFontRaster.DrawText(Text: TFontRasterString; Dst: TMRaster; X, Y: TGeoFloat; RotateVec: TVec2; Angle, alpha, siz: TGeoFloat; TextColor: TRColor; var DrawCoordinate: TArrayV2R4);
var
  fSiz: TVec2;
  sc: TGeoFloat;
  fPt: TVec2;
begin
  fSiz := TextSize(Text);
  sc := siz / FontSize;
  fPt := Vec2Mul(Vec2Sub(fSiz, Vec2Mul(fSiz, sc)), RotateVec);
  Draw(Text, Dst, vec2(X - fPt[0], Y - fPt[1]), TextColor, True, alpha, RotateVec, Angle, sc, DrawCoordinate);
end;

procedure TFontRaster.DrawText(Text: TFontRasterString; Dst: TMRaster; X, Y: TGeoFloat; siz: TGeoFloat; TextColor: TRColor; var DrawCoordinate: TArrayV2R4);
begin
  DrawText(Text, Dst, X, Y, vec2(0.5, 0.5), 0, 1, siz, TextColor, DrawCoordinate);
end;

constructor TFontRasterPool.Create(AutoFree_: Boolean);
begin
  inherited Create($FF);
  AutoFree := AutoFree_;
end;

procedure TFontRasterPool.DoFree(var Key: SystemString; var Value: TFontRaster);
begin
  if AutoFree then
      DisposeObjectAndNil(Value);
  inherited DoFree(Key, Value);
end;

function TFontRasterPool.Get_Font_List(Key_Filter: SystemString): TFontRasterList;
begin
  Result := TFontRasterList.Create;
  if num > 0 then
    with repeat_ do
      repeat
        if umlMultipleMatch(Key_Filter, queue^.Data^.Data.Primary) then
            Result.Add(queue^.Data^.Data.Second);
      until not Next;
end;
