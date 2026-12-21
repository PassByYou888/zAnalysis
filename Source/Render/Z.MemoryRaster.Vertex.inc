{ ****************************************************************************** }
{ * memory Rasterization Vertex                                                * }
{ ****************************************************************************** }

function EnsureCCWinding(var t: TTriangle): Boolean; inline;
begin
  Result := (t[1, 0] - t[0, 0]) * (t[2, 1] - t[0, 1]) > (t[2, 0] - t[0, 0]) * (t[1, 1] - t[0, 1]);
end;

function TexCoordWrapRepeat(F: TGeoFloat): TGeoFloat;
begin
  if F < 0 then
      Result := 1.0 - Trunc(F) + F
  else if F > 1.0 then
      Result := F - Trunc(F)
  else
      Result := F;
end;

procedure Vertex_ComputeBlend(const Sender: TRasterVertex; const F, M: TRColor; var B: TRColor);
begin
  // overlap alpha
  TRColorEntry(B).A := umlMax(TRColorEntry(B).A, TRColorEntry(F).A);
  if M >= $FF then
      BlendMem(F, B)
  else
      BlendMemEx(F, B, M);
end;

function Vertex_ComputeNearest(const Sender: TRasterVertex; const Sampler: TMRaster; const X, Y: TGeoFloat): TRColor;
var
  tu0, tv0: Integer;
  cX, cY: TGeoFloat;
begin
  if Sender.LockSamplerCoord and ((X < 0) or (X > 1) or (Y < 0) or (Y > 1)) then
    begin
      { Out-of-range interpolation fringe (rotation / affine projection): clamp the
        coordinate to the source edge texel.  The old fallback returned opaque black,
        which painted a dark fringe along every rotated raster. }
      cX := X;
      cY := Y;
      if cX < 0 then cX := 0 else if cX > 1 then cX := 1;
      if cY < 0 then cY := 0 else if cY > 1 then cY := 1;
      tu0 := ClampInt(Trunc(cX * Sampler.Width0), 0, Sampler.Width0i);
      tv0 := ClampInt(Trunc(cY * Sampler.Height0), 0, Sampler.Height0i);
      Result := Sampler.FastPixel[tu0, tv0];
      exit;
    end;
  tu0 := ClampInt(Trunc(TexCoordWrapRepeat(X) * (Sampler.Width0)), 0, Sampler.Width0i);
  tv0 := ClampInt(Trunc(TexCoordWrapRepeat(Y) * (Sampler.Height0)), 0, Sampler.Height0i);
  Result := Sampler.FastPixel[tu0, tv0];
end;

{ Area reconstruction of a minified fragment.

  Sender.FilterSigmaX/Y is the residual footprint in texels of Sampler: the
  projection is already reduced by 2^level, and this many level texels are
  left per destination pixel.  Integrating a box of exactly that width over
  the level gives one area filter of the whole footprint, instead of the
  bilinear kernel used before, which added a full level texel of blur on top
  of the reduction (1.7 to 3 times too wide, the foggy look).
  Sigma is 1 whenever no reduction happened, and the caller then uses plain
  bilinear, which is the same set of weights - the two paths are continuous.
  Colour is accumulated premultiplied: a transparent neighbour must not pull
  the mean towards black. }
function Vertex_ComputeArea(const Sender: TRasterVertex; const Sampler: TMRaster; const cX, cY: TGeoFloat): TRColor;
const
  C_FF: Single = $FF;
var
  wx, wy: TAreaWeights;
  kx, ky: Integer;
  ce: TRColorEntry;
  w: TGeoFloat;
  aR, aG, aB, aA: TGeoFloat;
begin
  Area_Filter_Weights(TexCoordWrapRepeat(cX) * Sampler.Width0, Sender.FilterSigmaX, Sampler.Width0i, wx);
  Area_Filter_Weights(TexCoordWrapRepeat(cY) * Sampler.Height0, Sender.FilterSigmaY, Sampler.Height0i, wy);

  aR := 0;
  aG := 0;
  aB := 0;
  aA := 0;
  for kx := 0 to wx.Count - 1 do
    for ky := 0 to wy.Count - 1 do
      begin
        ce.BGRA := Sampler.FastPixel[wx.Index[kx], wy.Index[ky]];
        w := wx.Weight[kx] * wy.Weight[ky];
        aR := aR + (ce.R / C_FF) * (ce.A / C_FF) * w;
        aG := aG + (ce.G / C_FF) * (ce.A / C_FF) * w;
        aB := aB + (ce.B / C_FF) * (ce.A / C_FF) * w;
        aA := aA + (ce.A / C_FF) * w;
      end;

  if aA > 0 then
      Result := RColorF(aR / aA, aG / aA, aB / aA, aA)
  else
      Result := RColor(0, 0, 0, 0);
end;

function Vertex_ComputeLinear(const Sender: TRasterVertex; const Sampler: TMRaster; const X, Y: TGeoFloat): TRColor;
const
  C_FF: Single = $FF;
var
  fx, fy: TGeoFloat;
  cX, cY: TGeoFloat;
  i_x, i_y: Integer;
  i_x2, i_y2: Integer;
  delta_x, delta_y: TGeoFloat;
  k1, k2, k3, K4: TGeoFloat;
  c1, c2, c3, c4: TRColorEntry;
  R, G, B, A: TGeoFloat;
begin
  cX := X;
  cY := Y;
  if Sender.LockSamplerCoord and ((cX < 0) or (cX > 1) or (cY < 0) or (cY > 1)) then
    begin
      { clamp-to-edge instead of the old opaque-black fringe; see the nearest variant }
      if cX < 0 then cX := 0 else if cX > 1 then cX := 1;
      if cY < 0 then cY := 0 else if cY > 1 then cY := 1;
    end;
  if (Sender.FilterSigmaX > 1) or (Sender.FilterSigmaY > 1) then
    begin
      { minified: the footprint is wider than one texel, gather it }
      Result := Vertex_ComputeArea(Sender, Sampler, cX, cY);
      exit;
    end;

  fx := TexCoordWrapRepeat(cX) * Sampler.Width0;
  fy := TexCoordWrapRepeat(cY) * Sampler.Height0;

  i_x := ClampInt(Trunc(fx), 0, Sampler.Width0i);
  i_y := ClampInt(Trunc(fy), 0, Sampler.Height0i);

  i_x2 := i_x + 1;
  i_y2 := i_y + 1;
  if (i_x2 > Sampler.Width0) or (i_y2 > Sampler.Height0) then
    begin
      Result := Sampler.FastPixel[i_x, i_y];
      exit;
    end;

  delta_x := Frac(fx);
  delta_y := Frac(fy);

  k1 := (1 - delta_x) * (1 - delta_y);
  k2 := delta_x * (1 - delta_y);
  k3 := delta_x * delta_y;
  K4 := (1 - delta_x) * delta_y;

  c1.BGRA := Sampler.FastPixel[i_x, i_y];
  c2.BGRA := Sampler.FastPixel[i_x2, i_y];
  c3.BGRA := Sampler.FastPixel[i_x2, i_y2];
  c4.BGRA := Sampler.FastPixel[i_x, i_y2];

  R := ((c1.R / C_FF) * k1) + ((c2.R / C_FF) * k2) + ((c3.R / C_FF) * k3) + ((c4.R / C_FF) * K4);
  G := ((c1.G / C_FF) * k1) + ((c2.G / C_FF) * k2) + ((c3.G / C_FF) * k3) + ((c4.G / C_FF) * K4);
  B := ((c1.B / C_FF) * k1) + ((c2.B / C_FF) * k2) + ((c3.B / C_FF) * k3) + ((c4.B / C_FF) * K4);
  A := ((c1.A / C_FF) * k1) + ((c2.A / C_FF) * k2) + ((c3.A / C_FF) * k3) + ((c4.A / C_FF) * K4);

  Result := RColorF(R, G, B, A);
end;

procedure TRasterVertex.RasterizeTriangle(const FS: TFragmentSampling; const sc: TRColor; const tex: TMRaster; const SamplerTri, RenderTri: TTriangle);

{$IFDEF Parallel}
type
  { fragment parameter }
  TFragmentParam = record
    bitDst, j, start_x, frag_count: Int64;
  end;

  PFragmentParam = ^TFragmentParam;
{$ENDIF Parallel}
  function ComputeDeterminant: TGeoFloat;
  var
    x1, x2, x3, y1, y2, y3: TGeoFloat;
  begin
    x1 := RenderTri[0, 0];
    y1 := RenderTri[0, 1];
    x2 := RenderTri[1, 0];
    y2 := RenderTri[1, 1];
    x3 := RenderTri[2, 0];
    y3 := RenderTri[2, 1];
    Result := (x1 * y2 - x2 * y1) + (x2 * y3 - x3 * y2) + (x3 * y1 - x1 * y3);
  end;

  function ComputeInterpolationConsts(const Determinant, W1, W2, W3: TGeoFloat): TBilerpConsts;
  var
    x1, x2, x3, y1, y2, y3: TGeoFloat;
  begin
    x1 := RenderTri[0, 0];
    y1 := RenderTri[0, 1];
    x2 := RenderTri[1, 0];
    y2 := RenderTri[1, 1];
    x3 := RenderTri[2, 0];
    y3 := RenderTri[2, 1];
    Result.A := ((y2 - y3) * W1 + (y3 - y1) * W2 + (y1 - y2) * W3) / Determinant;
    Result.B := ((x3 - x2) * W1 + (x1 - x3) * W2 + (x2 - x1) * W3) / Determinant;
    Result.c := ((x2 * y3 - x3 * y2) * W1 + (x3 * y1 - x1 * y3) * W2 + (x1 * y2 - x2 * y1) * W3) / Determinant;
  end;

var
  DX12, DX23, DX31: Int64; // delta X
  DY12, DY23, DY31: Int64; // delta Y
  CY1, CY2, CY3: Int64; // Correct Y
  CX1, CX2, CX3: Int64; // Correct X
  minX, maxX, minY, maxY: Int64;
  i, j, row_last_x, row_frag_count, bitDst: Int64;
  Determinant: TGeoFloat;
  attr_u, attr_v: TBilerpConsts;
  // progressive downsampling state
  ld_tex: TMRaster;
  ld_level_x, ld_level_y: Integer;
  footprint_x, footprint_y: TGeoFloat;
  offset_tri: TTriangle;
  tex_alpha: Cardinal;

  // parallel
{$IFDEF Parallel}
  FragmentParamNum: Integer;
  FragmentParamArry: array of TFragmentParam;
{$ENDIF Parallel}
  function min3(const A, B, c: Int64): Int64;
  begin
    Result := umlMin(A, umlMin(B, c));
    if Result > 0 then
        Result := (Result + 15) div 16
    else
        Result := (Result - 15) div 16;
  end;

  function max3(const A, B, c: Int64): Int64;
  begin
    Result := umlMax(A, umlMax(B, c));
    if Result > 0 then
        Result := (Result + 15) div 16
    else
        Result := (Result - 15) div 16;
  end;

  procedure RasterizationSetup;
  var
    x1, x2, x3, y1, y2, y3, c1, c2, c3: Int64;
  begin
    // fixed-point coordinates
    x1 := Round(RenderTri[0, 0] * 16);
    y1 := Round(RenderTri[0, 1] * 16);
    x2 := Round(RenderTri[1, 0] * 16);
    y2 := Round(RenderTri[1, 1] * 16);
    x3 := Round(RenderTri[2, 0] * 16);
    y3 := Round(RenderTri[2, 1] * 16);

    // Deltas
    DX12 := x1 - x2;
    DX23 := x2 - x3;
    DX31 := x3 - x1;
    DY12 := y1 - y2;
    DY23 := y2 - y3;
    DY31 := y3 - y1;

    // Half-edge constants
    c1 := (DY12 * x1 - DX12 * y1) div 16;
    c2 := (DY23 * x2 - DX23 * y2) div 16;
    c3 := (DY31 * x3 - DX31 * y3) div 16;

    // Correct for fill convention
    if (DY12 < 0) or ((DY12 = 0) and (DX12 > 0)) then
        inc(c1);
    if (DY23 < 0) or ((DY23 = 0) and (DX23 > 0)) then
        inc(c2);
    if (DY31 < 0) or ((DY31 = 0) and (DX31 > 0)) then
        inc(c3);

    // Bounding rectangle
    minX := min3(x1, x2, x3);
    maxX := max3(x1, x2, x3);
    minY := min3(y1, y2, y3);
    maxY := max3(y1, y2, y3);

    minX := umlMax(-Window.Width, minX);
    minX := umlMin(Window.Width, minX);
    maxX := umlMin(Window.Width, maxX);
    maxX := umlMax(-Window.Width, maxX);

    minY := umlMax(-Window.Height, minY);
    minY := umlMin(Window.Height, minY);
    maxY := umlMin(Window.Height, maxY);
    maxY := umlMax(-Window.Height, maxY);

    if minX > maxX then
        TSwap<Int64>.Do_(minX, maxX);
    if minY > maxY then
        TSwap<Int64>.Do_(minY, maxY);

    CY1 := c1 + (DX12 * minY - DY12 * minX);
    CY2 := c2 + (DX23 * minY - DY23 * minX);
    CY3 := c3 + (DX31 * minY - DY31 * minX);
  end;

{$IFDEF Parallel}
{$IFDEF FPC}
  procedure Nested_ParallelFor(pass: Integer);
  begin
    FillFragment(FS, sc, ld_tex, tex_alpha,
      FragmentParamArry[pass].bitDst,
      FragmentParamArry[pass].j,
      FragmentParamArry[pass].start_x,
      FragmentParamArry[pass].frag_count,
      attr_v, attr_u);
  end;
{$ENDIF FPC}
{$ENDIF Parallel}


begin
  // prepare pixel rasterization
  Window.ReadyBits();
  RasterizationSetup;

  // init triangle interpolation
  Determinant := ComputeDeterminant;
  if Determinant = 0 then
      exit;

  { Progressive downsampling (mip selection).
    When one destination pixel covers more than one source texel, a single
    bilinear footprint walks over the source in jumps and silently drops whole
    texel rows/columns, which is exactly the aliasing this pass fixes.  The
    per-axis texel footprint is measured from the UV Jacobian rows and, once an
    axis exceeds one texel, the sampler is replaced by a pre-reduced level of
    the same image (repeated 2x2 box averaging, built on demand and cached on
    the sampler, one halving count per axis).
    The level keeps the full image extent, so the normalized triangle
    coordinates stay valid; only the half-texel centre shift follows the
    resolution that is really sampled. }
  attr_u := ComputeInterpolationConsts(Determinant, SamplerTri[0, 0], SamplerTri[1, 0], SamplerTri[2, 0]);
  attr_v := ComputeInterpolationConsts(Determinant, SamplerTri[0, 1], SamplerTri[1, 1], SamplerTri[2, 1]);

  ld_tex := tex;
  ld_level_x := 0;
  ld_level_y := 0;
  FilterSigmaX := 1.0;
  FilterSigmaY := 1.0;
  { LOD is skipped when the sampler is the destination itself: the reduced
    level would be built from a raster that is being written at this moment,
    so it could only capture a half drawn image.  Self projection (or any
    effect that samples its own window) keeps the plain single tap, which
    cannot be wrong here because source and destination share a texel grid. }
  if (tex <> nil) and (tex <> Window) and SamplerLOD and (FS <> fsSolid) then
    begin
      Texture_Footprint_Axis(attr_u.A, attr_u.B, attr_v.A, attr_v.B, tex.Width0, tex.Height0, footprint_x, footprint_y);
      ld_level_x := Downsample_SelectLevel(footprint_x);
      ld_level_y := Downsample_SelectLevel(footprint_y);
      if (ld_level_x > 0) or (ld_level_y > 0) then
          ld_tex := tex.Downsample_Level(ld_level_x, ld_level_y);

      { residual footprint in texels of the level that will be sampled; by
        construction of Downsample_SelectLevel it lies in [1, 2).  The linear
        sampler integrates a box of exactly this width, so the level reduction
        and the reconstruction add up to one area filter of the true footprint
        instead of two filters in series. }
      FilterSigmaX := footprint_x;
      FilterSigmaY := footprint_y;
      if ld_level_x > 0 then
          FilterSigmaX := footprint_x / (Int64(1) shl ld_level_x);
      if ld_level_y > 0 then
          FilterSigmaY := footprint_y / (Int64(1) shl ld_level_y);
      if FilterSigmaX < 1 then FilterSigmaX := 1;
      if FilterSigmaY < 1 then FilterSigmaY := 1;
      // five taps per axis cover a residual below four texels; a larger value
      // can only come from a degenerate level request, clamp it
      if FilterSigmaX > 4 then FilterSigmaX := 4;
      if FilterSigmaY > 4 then FilterSigmaY := 4;
    end;

  tex_alpha := $FF;
  if tex <> nil then
      tex_alpha := tex.MasterAlpha;

  // texel centre offset, expressed at the resolution that is actually sampled
  offset_tri := SamplerTri;
  if (tex <> nil) and (ld_tex <> nil) then
    begin
      offset_tri := TriSub(SamplerTri, Vec2(0.5 / umlMax(1.0, ld_tex.Width0), 0.5 / umlMax(1.0, ld_tex.Height0)));
      attr_u := ComputeInterpolationConsts(Determinant, offset_tri[0, 0], offset_tri[1, 0], offset_tri[2, 0]);
      attr_v := ComputeInterpolationConsts(Determinant, offset_tri[0, 1], offset_tri[1, 1], offset_tri[2, 1]);
    end;

  // prepare parallel
{$IFDEF Parallel}
  FragmentParamNum := 0;
  SetLength(FragmentParamArry, 0);
  if LocalParallel and Parallel and WorkInParallelCore.V and (maxY - minY >= TRasterVertex.ParallelHeightTrigger) then
      SetLength(FragmentParamArry, maxY - minY);
{$ENDIF Parallel}
  // fill through bounding rectangle
  bitDst := minY * Window.Width;
  j := minY;
  while j < maxY do
    begin
      CX1 := CY1;
      CX2 := CY2;
      CX3 := CY3;
      row_frag_count := 0;
      row_last_x := 0;
      if (j >= 0) and (j < Window.Height) then // if empty line
        begin
          // prepare row_frag_count
          i := minX;
          while i < maxX do
            begin
              // When all half-space functions positive, pixel is in triangle
              // fast test only sign bits
              if (CX1 or CX2 or CX3 > 0) then
                begin
                  inc(row_frag_count);
                  row_last_x := i;
                end;
              dec(CX1, DY12);
              dec(CX2, DY23);
              dec(CX3, DY31);
              inc(i);
            end;
          if (row_frag_count > 0) then
            begin
{$IFDEF Parallel}
              if (FragmentParamNum < length(FragmentParamArry)) and (row_frag_count >= TRasterVertex.ParallelWidthTrigger) then
                begin
                  FragmentParamArry[FragmentParamNum].bitDst := bitDst;
                  FragmentParamArry[FragmentParamNum].j := j;
                  FragmentParamArry[FragmentParamNum].start_x := row_last_x + 1 - row_frag_count;
                  FragmentParamArry[FragmentParamNum].frag_count := row_frag_count;
                  inc(FragmentParamNum);
                end
              else
{$ENDIF Parallel}
                  FillFragment(FS, sc, ld_tex, tex_alpha, bitDst, j, row_last_x + 1 - row_frag_count, row_frag_count, attr_v, attr_u);
            end;
        end;
      inc(CY1, DX12);
      inc(CY2, DX23);
      inc(CY3, DX31);
      inc(bitDst, Window.Width);
      inc(j);
    end;

{$IFDEF Parallel}
  if FragmentParamNum > 0 then
    begin
{$IFDEF FPC}
      FPCParallelFor(Nested_ParallelFor, 0, FragmentParamNum - 1);
{$ELSE FPC}
      DelphiParallelFor(0, FragmentParamNum - 1, procedure(pass: Integer)
        begin
          FillFragment(FS, sc, ld_tex, tex_alpha,
            FragmentParamArry[pass].bitDst,
            FragmentParamArry[pass].j,
            FragmentParamArry[pass].start_x,
            FragmentParamArry[pass].frag_count,
            attr_v, attr_u);
        end);
{$ENDIF FPC}
      SetLength(FragmentParamArry, 0);
    end;
{$ENDIF Parallel}
end;

procedure TRasterVertex.FillFragment(const FS: TFragmentSampling; const sc: TRColor; const tex: TMRaster; const texAlpha: Cardinal;
const bitDst, j, start_x, frag_count: Int64; var attr_v, attr_u: TBilerpConsts);
var
  i, bitX: Int64;
  X, Y: TGeoFloat;
begin
  X := attr_u.A * start_x + attr_u.B * j + attr_u.c;
  Y := attr_v.A * start_x + attr_v.B * j + attr_v.c;

  bitX := bitDst + start_x;
  i := 0;
  while i < frag_count do
    begin
      if (start_x + i >= 0) and (start_x + i < Window.Width) and (bitX >= 0) and (bitX < WindowSize) and (FNearestWriteBuffer[bitX] <> FNearestWriterID) then
        begin
          FNearestWriteBuffer[bitX] := FNearestWriterID;
          case FS of
            fsSolid:
              begin
                with TRColorEntry(Window.FBits^[bitX]) do
                    A := umlMax(A, TRColorEntry(sc).A);
                BlendMem(sc, Window.FBits^[bitX]);
              end;
            { texAlpha is the master alpha of the original sampler: when the
              fragment is read from a downsampled level, tex is that level and
              must not decide the blend weight }
            fsNearest: ComputeBlend(Self, ComputeNearest(Self, tex, X, Y), texAlpha, Window.FBits^[bitX]);
            fsLinear: ComputeBlend(Self, ComputeLinear(Self, tex, X, Y), texAlpha, Window.FBits^[bitX]);
          end;
        end;

      X := X + attr_u.A;
      Y := Y + attr_v.A;
      inc(bitX);
      inc(i);
    end;
end;

{ The per pixel writer id map must be as big as the destination raster, and the
  destination can be resized long after this vertex was built - the glyph
  capture raster changes size with every font size it meets, and the host
  re-sizes its page when the window changes.  A stale map is not cosmetic:
  FillFragment and the axis aligned blit both write one byte per destination
  pixel, so a short map is a heap overwrite.  Called by every draw path,
  including the ones that run inside a BeginUpdate batch, because the batch
  guard in NewWriterBuffer would otherwise skip the check. }
procedure TRasterVertex.EnsureWriterBuffer;
var
  n: Int64;
begin
  n := Int64(Window.Width) * Window.Height;
  if (n <= 0) or (length(FNearestWriteBuffer) = n) then
      exit;
  SetLength(FNearestWriteBuffer, n);
  FillPtrByte(@FNearestWriteBuffer[0], n, 0);
  { a fresh map means the ids of the previous geometry are meaningless }
  FNearestWriterID := 0;
  WindowSize := n;
end;

procedure TRasterVertex.NewWriterBuffer;
var
  old: Byte;
begin
  EnsureWriterBuffer;
  if FCurrentUpdate > 0 then
      exit;
  old := FNearestWriterID;
  inc(FNearestWriterID);
  if FNearestWriterID < old then
    begin
      if length(FNearestWriteBuffer) > 0 then
          FillPtrByte(@FNearestWriteBuffer[0], length(FNearestWriteBuffer), FNearestWriterID);
      inc(FNearestWriterID);
    end;
end;

procedure TRasterVertex.internal_Draw(const RenderTri: TTriangle; const Sampler: TRColor);
var
  nRenderTri: TTriangle;
begin
  nRenderTri := RenderTri;
  {
    Make sure the triangle has counter-clockwise winding
    For a triangle A B C, you can find the winding by computing the cross product (B - A) rx (C - A).
    For 2d tri's, with z=0, it will only have a z component.
    To give all the same winding, swap vertices C and B if this z component is negative.
  }
  if EnsureCCWinding(nRenderTri) then
      SwapVec2(nRenderTri[1], nRenderTri[2]);

  try
    RasterizeTriangle(TFragmentSampling.fsSolid, Sampler, nil, ZeroTriangle, TriRound(TriMul(nRenderTri, Window.Size0)));
    if TRasterVertex.DebugTriangle then
        Window.DrawTriangle(RenderTri, True, TRasterVertex.DebugTriangleColor, False);
  except
  end;
end;

procedure TRasterVertex.internal_Draw(const SamplerTri, RenderTri: TTriangle; const Sampler: TMRaster; const bilinear_sampling: Boolean);
var
  nSamplerTri, nRenderTri: TTriangle;
  F: TFragmentSampling;
begin
  nSamplerTri := SamplerTri;
  nRenderTri := RenderTri;
  {
    Make sure the triangle has counter-clockwise winding
    For a triangle A B C, you can find the winding by computing the cross product (B - A) rx (C - A).
    For 2d tri's, with z=0, it will only have a z component.
    To give all the same winding, swap vertices C and B if this z component is negative.
  }
  if EnsureCCWinding(nRenderTri) then
    begin
      SwapVec2(nRenderTri[1], nRenderTri[2]);
      SwapVec2(nSamplerTri[1], nSamplerTri[2]);
    end;

  { No texel-centre offset here: RasterizeTriangle applies it after the
    downsampling level is known, because the shift is one half texel of the
    level that is actually sampled, not of the source. }

  // scale vertices to pixel grid
  nRenderTri := TriRound(TriMul(nRenderTri, Window.Size0));

  if bilinear_sampling then
      F := TFragmentSampling.fsLinear
  else
      F := TFragmentSampling.fsNearest;

  try
    Sampler.ReadyBits();
    RasterizeTriangle(F, RColor(0, 0, 0), Sampler, nSamplerTri, nRenderTri);
    if TRasterVertex.DebugTriangle then
        Window.DrawTriangle(RenderTri, True, TRasterVertex.DebugTriangleColor, False);
  except
  end;
end;

procedure TRasterVertex.internal_Draw(const SamplerTri, RenderTri: TTriangle; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
var
  MA: Cardinal;
begin
  MA := Sampler.MasterAlpha;
  if alpha > 1.0 then
      Sampler.MasterAlpha := ClampByte(Trunc(alpha))
  else
      Sampler.MasterAlpha := ClampByte(Trunc(alpha * $FF));

  try
      internal_Draw(SamplerTri, RenderTri, Sampler, bilinear_sampling);
  except
  end;

  Sampler.MasterAlpha := MA;
end;

constructor TRasterVertex.Create(raster: TMRaster);
begin
  inherited Create;
  SetLength(FNearestWriteBuffer, raster.Width * raster.Height);
  FNearestWriterID := 0;
  FCurrentUpdate := 0;
  ComputeBlend := Vertex_ComputeBlend;
  ComputeNearest := Vertex_ComputeNearest;
  ComputeLinear := Vertex_ComputeLinear;
  LockSamplerCoord := True;
  SamplerLOD := True;
  FilterSigmaX := 1.0;
  FilterSigmaY := 1.0;
  LocalParallel := True;
  Window := raster;
  WindowSize := Window.Width * Window.Height;
  UserData := nil;
end;

destructor TRasterVertex.Destroy;
begin
  SetLength(FNearestWriteBuffer, 0);
  inherited Destroy;
end;

function TRasterVertex.BeginUpdate: Byte;
begin
  if FCurrentUpdate = 0 then
      NewWriterBuffer;
  inc(FCurrentUpdate);
  Result := FNearestWriterID;
end;

procedure TRasterVertex.EndUpdate;
begin
  dec(FCurrentUpdate);
end;

procedure TRasterVertex.DrawTriangle(const v1, v2, v3: TVec2; const Sampler: TRColor);
begin
  NewWriterBuffer;
  internal_Draw(TriDiv(Tri(v1, v2, v3), Window.Size0), Sampler);
end;

procedure TRasterVertex.DrawTriangle(const RenderTri: TTriangle; const Sampler: TRColor);
begin
  NewWriterBuffer;
  internal_Draw(TriDiv(RenderTri, Window.Size0), Sampler);
end;

procedure TRasterVertex.DrawTriangle(const SamplerTri, RenderTri: TTriangle; const Sampler: TMRaster; const bilinear_sampling: Boolean);
begin
  NewWriterBuffer;
  internal_Draw(TriDiv(SamplerTri, Sampler.Size0), TriDiv(RenderTri, Window.Size0), Sampler, bilinear_sampling);
end;

procedure TRasterVertex.DrawTriangle(const SamplerTri, RenderTri: TTriangle; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
begin
  NewWriterBuffer;
  internal_Draw(TriDiv(SamplerTri, Sampler.Size0), TriDiv(RenderTri, Window.Size0), Sampler, bilinear_sampling, alpha);
end;

procedure TRasterVertex.DrawRect(const RenVec: TV2Rect4; const Sampler: TRColor);
var
  RV: TV2Rect4;
  RenderTri: TTriangle;
begin
  NewWriterBuffer;
  RV := RenVec.Div_(Window.Size0);
  RenderTri[0] := RV.LeftTop;
  RenderTri[1] := RV.RightTop;
  RenderTri[2] := RV.LeftBottom;
  internal_Draw(RenderTri, Sampler);
  RenderTri[0] := RV.LeftBottom;
  RenderTri[1] := RV.RightTop;
  RenderTri[2] := RV.RightBottom;
  internal_Draw(RenderTri, Sampler);
end;

{ Axis aligned projection of a bitmap, the common case in these pages.

  The general path splits the quad into two triangles and runs the half space
  rasterizer: a barycentric setup per triangle and, for every pixel, a 2x2
  bilinear gather.  Measured on the ported pages that is 69 ns per pixel, six
  times the price of a plain blend.  It also samples half a texel early, so a
  1:1 projection does not even come back as the source it was given - the
  oracle in Temp/bench shows a barcode returned one texel shifted and half a
  texel blurred.  Both branches below sample at the pixel centre, which is
  where the half texel belongs:

  - identical sizes: the operation is a row copy wrapped in the ordinary
    blend, and it reproduces the source pixel for pixel;
  - a small uniform scale (0.75 to 1.25): one fixed point bilinear tap, which
    is what the fitted page needs when the client is a little smaller than the
    design box.  Outside that range the call falls through to the triangles,
    which is where the downsampling pyramid lives and what keeps heavy
    minification free of aliasing.  Rotation always falls through. }
function TRasterVertex.TryDrawRectAxis(const SamVec, RenVec: TV2Rect4;
  const Sampler: TMRaster; const alpha: TGeoFloat): Boolean;
const
  CEps = 1E-4;
  CScaleMin = 0.75;
  CScaleMax = 1.25;
var
  sx0, sy0, sx1, sy1: Integer;
  dx0, dy0, dx1, dy1: Integer;
  sw, sh, dw, dh: Integer;
  x, y, ix, iy, ix2, iy2, wx, wy, w0x, w0y: Integer;
  sIdx, sIdx2, dIdx: Int64;
  srcBits, dstBits: PRColorArray;
  wb: PByte;
  ma: Cardinal;
  exact: Boolean;
  stepX, stepY, remX, remY, accX, accY: Int64;
  fbX, fbY: Int64;
  c00, c10, c01, c11, out: TRColorEntry;
  rowA, rowB: PRColorArray;

  { the four corners must form an axis aligned box, in the order the record
    stores them LT, RT, RB, LB; TVec2 is a plain [0..1] array, 0 is x }
  function AxisBox(const R: TV2Rect4; out x0, y0, x1, y1: TGeoFloat): Boolean;
  begin
    Result := False;
    if Abs(R.LeftTop[1] - R.RightTop[1]) > CEps then
        exit;
    if Abs(R.LeftBottom[1] - R.RightBottom[1]) > CEps then
        exit;
    if Abs(R.LeftTop[0] - R.LeftBottom[0]) > CEps then
        exit;
    if Abs(R.RightTop[0] - R.RightBottom[0]) > CEps then
        exit;
    x0 := R.LeftTop[0];
    y0 := R.LeftTop[1];
    x1 := R.RightBottom[0];
    y1 := R.RightBottom[1];
    Result := (x1 > x0) and (y1 > y0);
  end;

  { the sampling coordinate in 16.16 texel units, one texel centre-relative
    value per destination pixel: subtract half a texel to reach index space,
    which is what makes the tap land on the texel centre }
  procedure TapCoord(const acc: Int64; const span: Integer; out i, frac: Integer);
  var
    t: Int64;
  begin
    t := acc - 32768;
    if t <= 0 then
      begin
        i := 0;
        frac := 0;
        exit;
      end;
    i := t shr 16;
    frac := Integer(t and $FFFF);
    if i >= span - 1 then
      begin
        i := span - 1;
        frac := 0;
      end;
  end;

var
  fx0, fy0, fx1, fy1: TGeoFloat;
  gx0, gy0, gx1, gy1: TGeoFloat;
  qx, qy: Int64;

begin
  Result := False;
  if not VertexAxisBlitFastPath then
      exit;
  if (Sampler = nil) or (Sampler.Width < 1) or (Sampler.Height < 1) then
      exit;
  if not AxisBox(SamVec, fx0, fy0, fx1, fy1) then
      exit;
  if not AxisBox(RenVec, gx0, gy0, gx1, gy1) then
      exit;

  { the source rectangle indexes texels, so it has to be integral; the
    destination is a position on screen and gets rounded, which is what the
    rasterizer does to its triangle corners as well }
  sx0 := Round(fx0);
  sy0 := Round(fy0);
  sx1 := Round(fx1);
  sy1 := Round(fy1);
  if (Abs(fx0 - sx0) > CEps) or (Abs(fy0 - sy0) > CEps) or
     (Abs(fx1 - sx1) > CEps) or (Abs(fy1 - sy1) > CEps) then
      exit;

  dx0 := Round(gx0);
  dy0 := Round(gy0);
  dx1 := Round(gx1);
  dy1 := Round(gy1);

  sw := sx1 - sx0;
  sh := sy1 - sy0;
  dw := dx1 - dx0;
  dh := dy1 - dy0;
  if (sw <= 0) or (sh <= 0) or (dw <= 0) or (dh <= 0) then
      exit;

  exact := (sw = dw) and (sh = dh);
  if not exact then
    begin
      { only a mild resample: heavier minification belongs to the pyramid }
      if (dw < sw * CScaleMin) or (dw > sw * CScaleMax) then
          exit;
      if (dh < sh * CScaleMin) or (dh > sh * CScaleMax) then
          exit;
    end;

  { the triangle path clips to the window and to the source; reproducing those
    edge rules here would cost more than the two triangles it saves }
  if (dx0 < 0) or (dy0 < 0) or (dx1 > Window.Width) or (dy1 > Window.Height) then
      exit;
  if (sx0 < 0) or (sy0 < 0) or (sx1 > Sampler.Width) or (sy1 > Sampler.Height) then
      exit;
  if length(FNearestWriteBuffer) <= 0 then
      exit;

  Sampler.ReadyBits();
  srcBits := Sampler.FBits;
  { A sampler with no pixels of its own must keep using the triangle path: the
    font rasterizer projects into exactly such a sampler (SetWorkMemory(nil, w,
    h) sets the coordinate space and leaves the bits nil) and does the real
    sampling in its own hooks.  Reading texels here would walk a nil buffer. }
  if srcBits = nil then
      exit;
  dstBits := Window.FBits;
  wb := @FNearestWriteBuffer[0];

  { same master alpha arithmetic as internal_Draw, so a per call alpha means
    exactly what it meant on the triangle path }
  ma := Sampler.MasterAlpha;
  if alpha > 1.0 then
      Sampler.MasterAlpha := ClampByte(Trunc(alpha))
  else
      Sampler.MasterAlpha := ClampByte(Trunc(alpha * $FF));
  try
    if exact then
      begin
        for y := 0 to dh - 1 do
          begin
            sIdx := Int64(sy0 + y) * Sampler.Width + sx0;
            dIdx := Int64(dy0 + y) * Window.Width + dx0;
            for x := 0 to dw - 1 do
              begin
                { one writer id per quadr, so two overlapping projections in
                  the same batch do not blend twice; the rule FillFragment
                  applies }
                if wb[dIdx] <> FNearestWriterID then
                  begin
                    wb[dIdx] := FNearestWriterID;
                    ComputeBlend(Self, srcBits^[sIdx], Sampler.MasterAlpha, dstBits^[dIdx]);
                  end;
                inc(sIdx);
                inc(dIdx);
              end;
          end;
      end
    else
      begin
        { exact fixed point stepping: stepX is the texels per destination pixel
          in 16.16 and remX carries the division remainder, so 1500 pixels do
          not drift by a fraction of a texel }
        stepX := (Int64(sw) shl 16) div dw;
        remX := (Int64(sw) shl 16) mod dw;
        stepY := (Int64(sh) shl 16) div dh;
        remY := (Int64(sh) shl 16) mod dh;
        accY := (Int64(sy0) shl 16) + ((Int64(sh) shl 15) div dh);
        qy := 0;
        for y := 0 to dh - 1 do
          begin
            TapCoord(accY, sh, iy, wy);
            iy2 := iy + 1;
            if iy2 > sh - 1 then
                iy2 := sh - 1;
            w0y := 256 - (wy shr 8);
            wy := wy shr 8;
            { the two source rows are resolved once per row: recomputing
              sy0 + iy times the stride four times per pixel was the single
              most expensive thing in this loop }
            { NativeUInt is the portable spelling: Delphi 13 removed PtrUInt
              from System, while NativeUInt exists in every Delphi and FPC. }
            rowA := PRColorArray(NativeUInt(srcBits) + NativeUInt(sy0 + iy) * NativeUInt(Sampler.Width) * SizeOf(TRColor));
            rowB := PRColorArray(NativeUInt(srcBits) + NativeUInt(sy0 + iy2) * NativeUInt(Sampler.Width) * SizeOf(TRColor));

            accX := (Int64(sx0) shl 16) + ((Int64(sw) shl 15) div dw);
            qx := 0;
            dIdx := Int64(dy0 + y) * Window.Width + dx0;
            for x := 0 to dw - 1 do
              begin
                TapCoord(accX, sw, ix, wx);
                ix2 := ix + 1;
                if ix2 > sw - 1 then
                    ix2 := sw - 1;
                w0x := 256 - (wx shr 8);
                wx := wx shr 8;

                c00.BGRA := rowA^[ix];
                c10.BGRA := rowA^[ix2];
                c01.BGRA := rowB^[ix];
                c11.BGRA := rowB^[ix2];

                out.R := ((c00.R * w0x + c10.R * wx) * w0y + (c01.R * w0x + c11.R * wx) * wy) shr 16;
                out.G := ((c00.G * w0x + c10.G * wx) * w0y + (c01.G * w0x + c11.G * wx) * wy) shr 16;
                out.B := ((c00.B * w0x + c10.B * wx) * w0y + (c01.B * w0x + c11.B * wx) * wy) shr 16;
                out.A := ((c00.A * w0x + c10.A * wx) * w0y + (c01.A * w0x + c11.A * wx) * wy) shr 16;

                if wb[dIdx] <> FNearestWriterID then
                  begin
                    wb[dIdx] := FNearestWriterID;
                    ComputeBlend(Self, out.BGRA, Sampler.MasterAlpha, dstBits^[dIdx]);
                  end;

                inc(accX, stepX);
                inc(qx, remX);
                while qx >= dw do
                  begin
                    dec(qx, dw);
                    inc(accX);
                  end;
                inc(dIdx);
              end;

            inc(accY, stepY);
            inc(qy, remY);
            while qy >= dh do
              begin
                dec(qy, dh);
                inc(accY);
              end;
          end;
      end;
  finally
      Sampler.MasterAlpha := ma;
  end;
  Result := True;
end;

procedure TRasterVertex.DrawRect(const SamVec, RenVec: TV2Rect4; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
var
  SV, RV: TV2Rect4;
  SamplerTri, RenderTri: TTriangle;
begin
  NewWriterBuffer;
  if TryDrawRectAxis(SamVec, RenVec, Sampler, alpha) then
      exit;

  SV := SamVec.Div_(Sampler.Size0);
  RV := RenVec.Div_(Window.Size0);

  SamplerTri[0] := SV.LeftTop;
  SamplerTri[1] := SV.RightTop;
  SamplerTri[2] := SV.LeftBottom;
  RenderTri[0] := RV.LeftTop;
  RenderTri[1] := RV.RightTop;
  RenderTri[2] := RV.LeftBottom;
  internal_Draw(SamplerTri, RenderTri, Sampler, bilinear_sampling, alpha);

  SamplerTri[0] := SV.LeftBottom;
  SamplerTri[1] := SV.RightTop;
  SamplerTri[2] := SV.RightBottom;
  RenderTri[0] := RV.LeftBottom;
  RenderTri[1] := RV.RightTop;
  RenderTri[2] := RV.RightBottom;
  internal_Draw(SamplerTri, RenderTri, Sampler, bilinear_sampling, alpha);
end;

procedure TRasterVertex.DrawRect(const RenVec: TRectV2; const Sampler: TRColor);
begin
  DrawRect(TV2Rect4.Init(RenVec, 0), Sampler);
end;

procedure TRasterVertex.DrawRect(const SamVec, RenVec: TRectV2; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
begin
  DrawRect(TV2Rect4.Init(SamVec, 0), TV2Rect4.Init(RenVec, 0), Sampler, bilinear_sampling, alpha);
end;

procedure TRasterVertex.DrawRect(const RenVec: TRectV2; const RenAngle: TGeoFloat; const Sampler: TRColor);
begin
  DrawRect(TV2Rect4.Init(RenVec, RenAngle), Sampler);
end;

procedure TRasterVertex.DrawRect(const SamVec, RenVec: TRectV2; const RenAngle: TGeoFloat; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
begin
  DrawRect(TV2Rect4.Init(SamVec, 0), TV2Rect4.Init(RenVec, RenAngle), Sampler, bilinear_sampling, alpha);
end;

procedure TRasterVertex.DrawRect(const SamVec: TV2Rect4; const RenVec: TRectV2; const RenAngle: TGeoFloat; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
begin
  DrawRect(SamVec, TV2Rect4.Init(RenVec, RenAngle), Sampler, bilinear_sampling, alpha);
end;

procedure TRasterVertex.FillPoly(const RenVec: TV2L; const cen: TVec2; const Sampler: TRColor);
var
  RV: TV2L;
  rCen: TVec2;
  i: Integer;
  RenderTri: TTriangle;
begin
  NewWriterBuffer;

  RV := TV2L.Create;
  RV.Assign(RenVec);
  RV.FDiv(Window.Width0, Window.Height0);
  rCen := Vec2Div(cen, Window.Size0);

  for i := 1 to RV.Count - 1 do
    begin
      RenderTri[0] := rCen;
      RenderTri[1] := RV[i]^;
      RenderTri[2] := RV[i - 1]^;
      internal_Draw(RenderTri, Sampler);
    end;

  RenderTri[0] := rCen;
  RenderTri[1] := RV.First^;
  RenderTri[2] := RV.Last^;
  internal_Draw(RenderTri, Sampler);
  DisposeObject(RV);
end;

procedure TRasterVertex.FillPoly(const RenVec: TV2L; const Sampler: TRColor);
begin
  FillPoly(RenVec, RenVec.Centroid, Sampler);
end;

procedure TRasterVertex.FillPoly(const SamVec, RenVec: TV2L; const SamCen, RenCen: TVec2; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
var
  SV, RV: TV2L;
  sCen, rCen: TVec2;
  i: Integer;
  SamplerTri, RenderTri: TTriangle;
begin
  if SamVec.Count <> RenVec.Count then
      RaiseInfo('vertex error');

  NewWriterBuffer;

  SV := TV2L.Create;
  SV.Assign(SamVec);
  SV.FDiv(Sampler.Width0, Sampler.Height0);
  sCen := Vec2Div(SamCen, Sampler.Size0);

  RV := TV2L.Create;
  RV.Assign(RenVec);
  RV.FDiv(Window.Width0, Window.Height0);
  rCen := Vec2Div(RenCen, Window.Size0);

  for i := 1 to SV.Count - 1 do
    begin
      SamplerTri[0] := sCen;
      SamplerTri[1] := SV[i]^;
      SamplerTri[2] := SV[i - 1]^;

      RenderTri[0] := rCen;
      RenderTri[1] := RV[i]^;
      RenderTri[2] := RV[i - 1]^;
      internal_Draw(SamplerTri, RenderTri, Sampler, bilinear_sampling, alpha);
    end;

  SamplerTri[0] := sCen;
  SamplerTri[1] := SV.First^;
  SamplerTri[2] := SV.Last^;

  RenderTri[0] := rCen;
  RenderTri[1] := RV.First^;
  RenderTri[2] := RV.Last^;
  internal_Draw(SamplerTri, RenderTri, Sampler, bilinear_sampling, alpha);

  DisposeObject(SV);
  DisposeObject(RV);
end;

procedure TRasterVertex.FillPoly(const SamVec, RenVec: TV2L; const Sampler: TMRaster; const bilinear_sampling: Boolean; const alpha: TGeoFloat);
begin
  FillPoly(SamVec, RenVec, SamVec.Centroid, RenVec.Centroid, Sampler, bilinear_sampling, alpha);
end;
