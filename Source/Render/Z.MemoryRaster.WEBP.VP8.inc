{ VP8 (lossy WebP) key frame decoder.

  The implementation follows the reference reconstruction pipeline of libwebp
  (src/dec/vp8_dec.c, tree_dec.c, frame_dec.c, quant_dec.c and src/dsp/dec.c)
  step by step.  Where the reference keeps state in a heap struct the same
  fields live in the TWebP_VP8 record below, and where the reference uses a
  16 pixel wide "yuv_b_" macroblock cache the same cache with the same 32 byte
  stride layout is reproduced, because every intra prediction reads the top,
  left and top-right neighbours out of it.  Keeping that layout identical is
  what makes the reconstructed samples identical instead of merely similar. }

{ ------------------------------------------------------------------------- }
var
  { Trace sessions make the diagnostic output of several decodes tellable apart;
    only used while the decoder is being brought up. }
  WebP_VP8_Trace_Session: Integer = 0;
  { Lazily evaluated "WEBPNOLOOP=1" switch (see WebP_VP8_Filter_Row). }
  WebP_VP8_No_Loop_State: Integer = -1;
  WebP_VP8_Trace_State: Integer = -1;

{ Diagnostic output is off unless WEBPTRACE=1 because a single decode would
  otherwise flood the test log with per macroblock lines. }
function WebP_VP8_Trace_On: Boolean;
var
  state: Integer;
begin
  state := WebP_VP8_Trace_State;
  if state < 0 then
    begin
      if GetEnvironmentVariable('WEBPTRACE') = '1' then
          state := 1
      else
          state := 0;
      WebP_VP8_Trace_State := state;
    end;
  Result := state <> 0;
end;

function WebP_VP8_No_Loop_Filter: Boolean;
begin
  if WebP_VP8_No_Loop_State < 0 then
      WebP_VP8_No_Loop_State := Ord(GetEnvironmentVariable('WEBPNOLOOP') = '1');
  Result := WebP_VP8_No_Loop_State <> 0;
end;

{ Cache geometry of the macroblock work buffer (BPS = one cache line).       }
const
  { Probability / quantizer tables, generated from the libwebp sources. }
{$I Z.MemoryRaster.WEBP.VP8Tables.inc}

  VP8_BPS       = 32;
  VP8_YUV_SIZE  = VP8_BPS * 17 + VP8_BPS * 9;
  VP8_Y_OFF     = VP8_BPS * 1 + 8;
  VP8_U_OFF     = VP8_Y_OFF + VP8_BPS * 16 + VP8_BPS;
  VP8_V_OFF     = VP8_U_OFF + 16;

  { Number of lines that must be kept between two macroblock rows so that the
    in-loop filter of the next row can still reach them. }
  VP8_Filter_Extra_Rows: array[0..2] of Integer = (0, 2, 8);

  { Scan order of the 16 luma blocks inside a macroblock, relative to the
    macroblock origin. }
  VP8_Scan: array[0..15] of Integer = (
    0 * VP8_BPS + 0, 0 * VP8_BPS + 4, 0 * VP8_BPS + 8, 0 * VP8_BPS + 12,
    4 * VP8_BPS + 0, 4 * VP8_BPS + 4, 4 * VP8_BPS + 8, 4 * VP8_BPS + 12,
    8 * VP8_BPS + 0, 8 * VP8_BPS + 4, 8 * VP8_BPS + 8, 8 * VP8_BPS + 12,
   12 * VP8_BPS + 0, 12 * VP8_BPS + 4, 12 * VP8_BPS + 8, 12 * VP8_BPS + 12);

  { Zig-zag order of the DCT coefficients. }
  VP8_Zigzag: array[0..15] of Byte = (
    0, 1, 4, 8, 5, 2, 3, 6, 9, 12, 13, 10, 7, 11, 14, 15);

  { Extra probability tables of the coefficient categories 3..6. }
  VP8_Cat3: array[0..3] of Byte = (173, 148, 140, 0);
  VP8_Cat4: array[0..4] of Byte = (176, 155, 140, 135, 0);
  VP8_Cat5: array[0..5] of Byte = (180, 157, 141, 134, 130, 0);
  VP8_Cat6: array[0..11] of Byte = (254, 254, 243, 230, 196, 177, 153, 140,
    133, 130, 129, 0);

  { Generic tree walk for the intra 4x4 mode. Negative entries are the leaf
    (mode = -value), positive entries are the index of the next node.  The
    order mirrors libwebp's kYModesIntra4 table one to one:
      ( -DC, 1, -TM, 2, -VE, 3, 4, 6, -HE, 5, -RD, -VR, -LD, 7, -VL, 8, -HD, -HU ) }
  VP8_YModesIntra4: array[0..17] of ShortInt = (
     0,  1,
    -1,  2,
    -2,  3,
     4,  6,
    -3,  5,
    -4, -5,
    -6,  7,
    -7,  8,
    -8, -9);

type
  { The four dequantization factors of one segment. }
  TWebP_VP8_Quant = record
    Y1, Y2, UV: array[0..1] of Integer;
    UVQuant: Integer;
  end;

  { Per macroblock syntax contexts. }
  TWebP_VP8_MB = record
    nz_: Byte;        { 4 bits luma + 4 bits chroma, non zero AC/DC flags }
    nz_dc_: Byte;     { non zero DC flag of the 16x16 luma block }
  end;

  PMb = ^TWebP_VP8_MB;

  { Precomputed filter strength of one segment / block type. }
  TWebP_VP8_FInfo = record
    f_limit_: Byte;      { 3..189, or 0 when the block must not be filtered }
    f_ilevel_: Byte;
    f_inner_: Byte;
    hev_thresh_: Byte;
  end;

  PFInfo = ^TWebP_VP8_FInfo;

  { Everything that is needed to reconstruct one macroblock. }
  TWebP_VP8_MBData = record
    coeffs: array[0..383] of SmallInt;   { 16 luma + 4 U + 4 V blocks }
    is_i4x4: Byte;
    imodes: array[0..15] of Byte;
    uvmode: Byte;
    non_zero_y: LongWord;      { two bits per luma block, see NzCodeBits }
    non_zero_uv: LongWord;
    dither: Byte;
    skip: Byte;
    segment: Byte;
  end;

  PQuant = ^TWebP_VP8_Quant;

{ ------------------------------------------------------------------------- }
{ Small arithmetic helpers.                                                  }
{ ------------------------------------------------------------------------- }

function WebP_VP8_Asr(const v, n: Integer): Integer;
begin
  { Arithmetic shift right = floor division by 2^n.  Pascal's "shr" on a
    signed value is a logical shift, hence the explicit form. }
  if v >= 0 then
      Result := v shr n
  else
      Result := -(((-v) + (1 shl n) - 1) shr n);
end;

function WebP_VP8_Clip8b(const v: Integer): Byte;
begin
  if v < 0 then
      Result := 0
  else if v > 255 then
      Result := 255
  else
      Result := Byte(v);
end;

function WebP_VP8_SClip1(const v: Integer): Integer;
begin
  { VP8ksclip1: clip to [-128, 127]. }
  if v < -128 then
      Result := -128
  else if v > 127 then
      Result := 127
  else
      Result := v;
end;

function WebP_VP8_SClip2(const v: Integer): Integer;
begin
  { VP8ksclip2: clip to [-16, 15]. }
  if v < -16 then
      Result := -16
  else if v > 15 then
      Result := 15
  else
      Result := v;
end;

function WebP_VP8_Mul1(const a: Integer): Integer;
begin
  { WEBP_TRANSFORM_AC3_MUL1: (a * 20091 >> 16) + a }
  Result := WebP_VP8_Asr(a * 20091, 16) + a;
end;

function WebP_VP8_Mul2(const a: Integer): Integer;
begin
  { WEBP_TRANSFORM_AC3_MUL2: (a * 35468) >> 16 }
  Result := WebP_VP8_Asr(a * 35468, 16);
end;

function WebP_VP8_NzCodeBits(const nz_coeffs: LongWord; const nz, dc_nz: Integer): LongWord;
begin
  { Two bits per block: 0 = empty, 1 = DC only, 2 = <=3 coeffs, 3 = more. }
  Result := nz_coeffs shl 2;
  if nz > 3 then
      Result := Result or 3
  else if nz > 1 then
      Result := Result or 2
  else
      Result := Result or LongWord(dc_nz);
end;

{ ------------------------------------------------------------------------- }
{ Inverse transforms (paragraph 14.4).                                       }
{ ------------------------------------------------------------------------- }

procedure WebP_VP8_Store(var dst: Byte; const v: Integer);
begin
  dst := WebP_VP8_Clip8b(Integer(dst) + WebP_VP8_Asr(v, 3));
end;

procedure WebP_VP8_Transform_WHT(const inp: PSmallInt; dst: PSmallInt);
var
  tmp: array[0..15] of Integer;
  i, a0, a1, a2, a3, dc: Integer;
begin
  { 4x4 Walsh-Hadamard transform of the DC coefficients of a 16x16 block. }
  for i := 0 to 3 do
    begin
      a0 := Integer(inp[0 + i]) + Integer(inp[12 + i]);
      a1 := Integer(inp[4 + i]) + Integer(inp[8 + i]);
      a2 := Integer(inp[4 + i]) - Integer(inp[8 + i]);
      a3 := Integer(inp[0 + i]) - Integer(inp[12 + i]);
      tmp[0 + i] := a0 + a1;
      tmp[8 + i] := a0 - a1;
      tmp[4 + i] := a3 + a2;
      tmp[12 + i] := a3 - a2;
    end;
  for i := 0 to 3 do
    begin
      dc := tmp[0 + i * 4] + 3;      { with rounder }
      a0 := dc + tmp[3 + i * 4];
      a1 := tmp[1 + i * 4] + tmp[2 + i * 4];
      a2 := tmp[1 + i * 4] - tmp[2 + i * 4];
      a3 := dc - tmp[3 + i * 4];
      dst[0] := SmallInt(WebP_VP8_Asr(a0 + a1, 3));
      dst[16] := SmallInt(WebP_VP8_Asr(a3 + a2, 3));
      dst[32] := SmallInt(WebP_VP8_Asr(a0 - a1, 3));
      dst[48] := SmallInt(WebP_VP8_Asr(a3 - a2, 3));
      Inc(dst, 64);      { next column of 4x4 blocks }
    end;
end;

procedure WebP_VP8_Transform_One(const inp: PSmallInt; dst: PByte);
var
  c: array[0..15] of Integer;
  i, a, b, cc, d, dc: Integer;
  row: PByte;
  t0, t4, t8, t12: Integer;
begin
  for i := 0 to 3 do
    begin
      a := Integer(inp[i]) + Integer(inp[i + 8]);
      b := Integer(inp[i]) - Integer(inp[i + 8]);
      cc := WebP_VP8_Mul2(Integer(inp[i + 4])) - WebP_VP8_Mul1(Integer(inp[i + 12]));
      d := WebP_VP8_Mul1(Integer(inp[i + 4])) + WebP_VP8_Mul2(Integer(inp[i + 12]));
      { Column major layout, exactly like the reference: column i occupies
        c[4*i .. 4*i+3]. Getting this transposed produces a "sort of" image
        where flat blocks look right and every textured block is subtly wrong,
        which is much harder to spot than a plain crash. }
      c[4 * i + 0] := a + d;
      c[4 * i + 1] := b + cc;
      c[4 * i + 2] := b - cc;
      c[4 * i + 3] := a - d;
    end;
  row := dst;
  for i := 0 to 3 do
    begin
      t0 := c[i];
      t4 := c[i + 4];
      t8 := c[i + 8];
      t12 := c[i + 12];
      dc := t0 + 4;
      a := dc + t8;
      b := dc - t8;
      cc := WebP_VP8_Mul2(t4) - WebP_VP8_Mul1(t12);
      d := WebP_VP8_Mul1(t4) + WebP_VP8_Mul2(t12);
      WebP_VP8_Store(row[0], a + d);
      WebP_VP8_Store(row[1], b + cc);
      WebP_VP8_Store(row[2], b - cc);
      WebP_VP8_Store(row[3], a - d);
      Inc(row, VP8_BPS);
    end;
end;

procedure WebP_VP8_Transform_Two(const inp: PSmallInt; dst: PByte;
  const do_two: Boolean);
begin
  WebP_VP8_Transform_One(inp, dst);
  if do_two then
      WebP_VP8_Transform_One(inp + 16, dst + 4);
end;

procedure WebP_VP8_Transform_UV(const inp: PSmallInt; dst: PByte);
begin
  { One 8x8 chroma block = four 4x4 blocks, no AC3 shortcut. }
  WebP_VP8_Transform_Two(inp + 0 * 16, dst, True);
  WebP_VP8_Transform_Two(inp + 2 * 16, dst + 4 * VP8_BPS, True);
end;

procedure WebP_VP8_Transform_DC(const inp: PSmallInt; dst: PByte);
var
  dc: Integer;
  i, j: Integer;
  row: PByte;
begin
  dc := Integer(inp[0]) + 4;
  row := dst;
  for j := 0 to 3 do
    begin
      for i := 0 to 3 do
          WebP_VP8_Store(row[i], dc);
      Inc(row, VP8_BPS);
    end;
end;

procedure WebP_VP8_Transform_AC3(const inp: PSmallInt; dst: PByte);
var
  a, c4, d4, c1, d1, dc: Integer;
  i, j: Integer;
  row: PByte;
begin
  { Only in[0], in[1] and in[4] are non zero. }
  a := Integer(inp[0]) + 4;
  c4 := WebP_VP8_Mul2(Integer(inp[4]));
  d4 := WebP_VP8_Mul1(Integer(inp[4]));
  c1 := WebP_VP8_Mul2(Integer(inp[1]));
  d1 := WebP_VP8_Mul1(Integer(inp[1]));
  row := dst;
  for j := 0 to 3 do
    begin
      if j = 0 then
          dc := a + d4
      else if j = 1 then
          dc := a + c4
      else if j = 2 then
          dc := a - c4
      else
          dc := a - d4;
      for i := 0 to 3 do
        begin
          if i = 0 then
              WebP_VP8_Store(row[0], dc + d1)
          else if i = 1 then
              WebP_VP8_Store(row[1], dc + c1)
          else if i = 2 then
              WebP_VP8_Store(row[2], dc - c1)
          else
              WebP_VP8_Store(row[3], dc - d1);
        end;
      Inc(row, VP8_BPS);
    end;
end;

procedure WebP_VP8_Transform_DCUV(const inp: PSmallInt; dst: PByte);
begin
  if inp[0 * 16] <> 0 then WebP_VP8_Transform_DC(inp + 0 * 16, dst);
  if inp[1 * 16] <> 0 then WebP_VP8_Transform_DC(inp + 1 * 16, dst + 4);
  if inp[2 * 16] <> 0 then WebP_VP8_Transform_DC(inp + 2 * 16, dst + 4 * VP8_BPS);
  if inp[3 * 16] <> 0 then WebP_VP8_Transform_DC(inp + 3 * 16, dst + 4 * VP8_BPS + 4);
end;

procedure WebP_VP8_DoTransform(const bits: LongWord; const src: PSmallInt;
  dst: PByte);
begin
  case bits shr 30 of
    3: WebP_VP8_Transform_One(src, dst);
    2: WebP_VP8_Transform_AC3(src, dst);
    1: WebP_VP8_Transform_DC(src, dst);
  end;
end;

procedure WebP_VP8_DoUVTransform(const bits: LongWord; const src: PSmallInt;
  dst: PByte);
begin
  if (bits and $ff) <> 0 then
    begin
      if (bits and $aa) <> 0 then
          WebP_VP8_Transform_UV(src, dst)      { any AC coefficient }
      else
          WebP_VP8_Transform_DCUV(src, dst);
    end;
end;

{ ------------------------------------------------------------------------- }
{ Intra predictors (paragraphs 12.2 and 12.3).                               }
{ ------------------------------------------------------------------------- }

function WebP_VP8_Avg3(const a, b, c: Integer): Byte;
begin
  Result := Byte((a + 2 * b + c + 2) shr 2);
end;

function WebP_VP8_Avg2(const a, b: Integer): Byte;
begin
  Result := Byte((a + b + 1) shr 1);
end;

procedure WebP_VP8_Pred_TM(dst: PByte; const size: Integer);
var
  x, y: Integer;
  row, top: PByte;
  left: Integer;
  topleft: Integer;
begin
  { TrueMotion: pred[x][y] = top[x] + left[y] - top_left.  top_left is shared
    by every row, but left must be re-read for each row: taking the first row's
    left sample makes the block flat and only shows up on vertical gradients,
    where it then spreads through the neighbouring predictions. }
  top := dst - VP8_BPS;
  topleft := top[-1];
  row := dst;
  for y := 0 to size - 1 do
    begin
      left := row[-1];
      for x := 0 to size - 1 do
          row[x] := WebP_VP8_Clip8b(Integer(top[x]) + left - topleft);
      Inc(row, VP8_BPS);
    end;
end;

procedure WebP_VP8_Pred_VE16(dst: PByte);
var
  j: Integer;
begin
  for j := 0 to 15 do
      Move((dst - VP8_BPS)^, (dst + j * VP8_BPS)^, 16);
end;

procedure WebP_VP8_Pred_HE16(dst: PByte);
var
  j: Integer;
  row: PByte;
begin
  row := dst;
  for j := 0 to 15 do
    begin
      FillChar(row^, 16, row[-1]);
      Inc(row, VP8_BPS);
    end;
end;

procedure WebP_VP8_Put16(const v: Integer; dst: PByte);
var
  j: Integer;
begin
  for j := 0 to 15 do
      FillChar((dst + j * VP8_BPS)^, 16, Byte(v));
end;

procedure WebP_VP8_Pred_DC16(dst: PByte);
var
  dc, j: Integer;
begin
  dc := 16;
  for j := 0 to 15 do
      Inc(dc, Integer(dst[-1 + j * VP8_BPS]) + Integer(dst[j - VP8_BPS]));
  WebP_VP8_Put16(dc shr 5, dst);
end;

procedure WebP_VP8_Pred_DC16_NoTop(dst: PByte);
var
  dc, j: Integer;
begin
  dc := 8;
  for j := 0 to 15 do
      Inc(dc, Integer(dst[-1 + j * VP8_BPS]));
  WebP_VP8_Put16(dc shr 4, dst);
end;

procedure WebP_VP8_Pred_DC16_NoLeft(dst: PByte);
var
  dc, i: Integer;
begin
  dc := 8;
  for i := 0 to 15 do
      Inc(dc, Integer(dst[i - VP8_BPS]));
  WebP_VP8_Put16(dc shr 4, dst);
end;

procedure WebP_VP8_Pred_DC16_NoTopLeft(dst: PByte);
begin
  WebP_VP8_Put16($80, dst);
end;

procedure WebP_VP8_Pred_VE4(dst: PByte);
var
  top: PByte;
  vals: array[0..3] of Byte;
  i: Integer;
begin
  top := dst - VP8_BPS;
  vals[0] := WebP_VP8_Avg3(top[-1], top[0], top[1]);
  vals[1] := WebP_VP8_Avg3(top[0], top[1], top[2]);
  vals[2] := WebP_VP8_Avg3(top[1], top[2], top[3]);
  vals[3] := WebP_VP8_Avg3(top[2], top[3], top[4]);
  for i := 0 to 3 do
      Move(vals[0], (dst + i * VP8_BPS)^, 4);
end;

procedure WebP_VP8_Pred_HE4(dst: PByte);
var
  a, b, cc, d, e: Integer;
  v: Byte;
  i: Integer;
begin
  a := dst[-1 - VP8_BPS];
  b := dst[-1];
  cc := dst[-1 + VP8_BPS];
  d := dst[-1 + 2 * VP8_BPS];
  e := dst[-1 + 3 * VP8_BPS];
  v := WebP_VP8_Avg3(a, b, cc); FillChar((dst + 0 * VP8_BPS)^, 4, v);
  v := WebP_VP8_Avg3(b, cc, d); FillChar((dst + 1 * VP8_BPS)^, 4, v);
  v := WebP_VP8_Avg3(cc, d, e); FillChar((dst + 2 * VP8_BPS)^, 4, v);
  v := WebP_VP8_Avg3(d, e, e); FillChar((dst + 3 * VP8_BPS)^, 4, v);
end;

procedure WebP_VP8_Pred_DC4(dst: PByte);
var
  dc, i: Integer;
begin
  dc := 4;
  for i := 0 to 3 do
      Inc(dc, Integer(dst[i - VP8_BPS]) + Integer(dst[-1 + i * VP8_BPS]));
  dc := dc shr 3;
  for i := 0 to 3 do
      FillChar((dst + i * VP8_BPS)^, 4, Byte(dc));
end;

procedure WebP_VP8_Pred_RD4(dst: PByte);
var
  ii, jj, kk, l, x, a, b, cc, d: Integer;
begin
  ii := dst[-1 + 0 * VP8_BPS];
  jj := dst[-1 + 1 * VP8_BPS];
  kk := dst[-1 + 2 * VP8_BPS];
  l := dst[-1 + 3 * VP8_BPS];
  x := dst[-1 - VP8_BPS];
  a := dst[0 - VP8_BPS];
  b := dst[1 - VP8_BPS];
  cc := dst[2 - VP8_BPS];
  d := dst[3 - VP8_BPS];
  dst[0 + 3 * VP8_BPS] := WebP_VP8_Avg3(jj, kk, l);
  dst[1 + 3 * VP8_BPS] := WebP_VP8_Avg3(ii, jj, kk);
  dst[0 + 2 * VP8_BPS] := dst[1 + 3 * VP8_BPS];
  dst[2 + 3 * VP8_BPS] := WebP_VP8_Avg3(x, ii, jj);
  dst[1 + 2 * VP8_BPS] := dst[2 + 3 * VP8_BPS];
  dst[0 + 1 * VP8_BPS] := dst[2 + 3 * VP8_BPS];
  dst[3 + 3 * VP8_BPS] := WebP_VP8_Avg3(a, x, ii);
  dst[2 + 2 * VP8_BPS] := dst[3 + 3 * VP8_BPS];
  dst[1 + 1 * VP8_BPS] := dst[3 + 3 * VP8_BPS];
  dst[0 + 0 * VP8_BPS] := dst[3 + 3 * VP8_BPS];
  dst[3 + 2 * VP8_BPS] := WebP_VP8_Avg3(b, a, x);
  dst[2 + 1 * VP8_BPS] := dst[3 + 2 * VP8_BPS];
  dst[1 + 0 * VP8_BPS] := dst[3 + 2 * VP8_BPS];
  dst[3 + 1 * VP8_BPS] := WebP_VP8_Avg3(cc, b, a);
  dst[2 + 0 * VP8_BPS] := dst[3 + 1 * VP8_BPS];
  dst[3 + 0 * VP8_BPS] := WebP_VP8_Avg3(d, cc, b);
end;

procedure WebP_VP8_Pred_LD4(dst: PByte);
var
  a, b, cc, d, e, f, g, h: Integer;
begin
  a := dst[0 - VP8_BPS];
  b := dst[1 - VP8_BPS];
  cc := dst[2 - VP8_BPS];
  d := dst[3 - VP8_BPS];
  e := dst[4 - VP8_BPS];
  f := dst[5 - VP8_BPS];
  g := dst[6 - VP8_BPS];
  h := dst[7 - VP8_BPS];
  dst[0 + 0 * VP8_BPS] := WebP_VP8_Avg3(a, b, cc);
  dst[1 + 0 * VP8_BPS] := WebP_VP8_Avg3(b, cc, d);
  dst[0 + 1 * VP8_BPS] := dst[1 + 0 * VP8_BPS];
  dst[2 + 0 * VP8_BPS] := WebP_VP8_Avg3(cc, d, e);
  dst[1 + 1 * VP8_BPS] := dst[2 + 0 * VP8_BPS];
  dst[0 + 2 * VP8_BPS] := dst[2 + 0 * VP8_BPS];
  dst[3 + 0 * VP8_BPS] := WebP_VP8_Avg3(d, e, f);
  dst[2 + 1 * VP8_BPS] := dst[3 + 0 * VP8_BPS];
  dst[1 + 2 * VP8_BPS] := dst[3 + 0 * VP8_BPS];
  dst[0 + 3 * VP8_BPS] := dst[3 + 0 * VP8_BPS];
  dst[3 + 1 * VP8_BPS] := WebP_VP8_Avg3(e, f, g);
  dst[2 + 2 * VP8_BPS] := dst[3 + 1 * VP8_BPS];
  dst[1 + 3 * VP8_BPS] := dst[3 + 1 * VP8_BPS];
  dst[3 + 2 * VP8_BPS] := WebP_VP8_Avg3(f, g, h);
  dst[2 + 3 * VP8_BPS] := dst[3 + 2 * VP8_BPS];
  dst[3 + 3 * VP8_BPS] := WebP_VP8_Avg3(g, h, h);
end;

procedure WebP_VP8_Pred_VR4(dst: PByte);
var
  ii, jj, kk, x, a, b, cc, d: Integer;
begin
  ii := dst[-1 + 0 * VP8_BPS];
  jj := dst[-1 + 1 * VP8_BPS];
  kk := dst[-1 + 2 * VP8_BPS];
  x := dst[-1 - VP8_BPS];
  a := dst[0 - VP8_BPS];
  b := dst[1 - VP8_BPS];
  cc := dst[2 - VP8_BPS];
  d := dst[3 - VP8_BPS];

  dst[0 + 0 * VP8_BPS] := WebP_VP8_Avg2(x, a);
  dst[1 + 2 * VP8_BPS] := dst[0 + 0 * VP8_BPS];
  dst[1 + 0 * VP8_BPS] := WebP_VP8_Avg2(a, b);
  dst[2 + 2 * VP8_BPS] := dst[1 + 0 * VP8_BPS];
  dst[2 + 0 * VP8_BPS] := WebP_VP8_Avg2(b, cc);
  dst[3 + 2 * VP8_BPS] := dst[2 + 0 * VP8_BPS];
  dst[3 + 0 * VP8_BPS] := WebP_VP8_Avg2(cc, d);

  dst[0 + 3 * VP8_BPS] := WebP_VP8_Avg3(kk, jj, ii);
  dst[0 + 2 * VP8_BPS] := WebP_VP8_Avg3(jj, ii, x);
  dst[0 + 1 * VP8_BPS] := WebP_VP8_Avg3(ii, x, a);
  dst[1 + 3 * VP8_BPS] := dst[0 + 1 * VP8_BPS];
  dst[1 + 1 * VP8_BPS] := WebP_VP8_Avg3(x, a, b);
  dst[2 + 3 * VP8_BPS] := dst[1 + 1 * VP8_BPS];
  dst[2 + 1 * VP8_BPS] := WebP_VP8_Avg3(a, b, cc);
  dst[3 + 3 * VP8_BPS] := dst[2 + 1 * VP8_BPS];
  dst[3 + 1 * VP8_BPS] := WebP_VP8_Avg3(b, cc, d);
end;

procedure WebP_VP8_Pred_VL4(dst: PByte);
var
  a, b, cc, d, e, f, g, h: Integer;
begin
  a := dst[0 - VP8_BPS];
  b := dst[1 - VP8_BPS];
  cc := dst[2 - VP8_BPS];
  d := dst[3 - VP8_BPS];
  e := dst[4 - VP8_BPS];
  f := dst[5 - VP8_BPS];
  g := dst[6 - VP8_BPS];
  h := dst[7 - VP8_BPS];
  dst[0 + 0 * VP8_BPS] := WebP_VP8_Avg2(a, b);
  dst[1 + 0 * VP8_BPS] := WebP_VP8_Avg2(b, cc);
  dst[0 + 2 * VP8_BPS] := dst[1 + 0 * VP8_BPS];
  dst[2 + 0 * VP8_BPS] := WebP_VP8_Avg2(cc, d);
  dst[1 + 2 * VP8_BPS] := dst[2 + 0 * VP8_BPS];
  dst[3 + 0 * VP8_BPS] := WebP_VP8_Avg2(d, e);
  dst[2 + 2 * VP8_BPS] := dst[3 + 0 * VP8_BPS];

  dst[0 + 1 * VP8_BPS] := WebP_VP8_Avg3(a, b, cc);
  dst[1 + 1 * VP8_BPS] := WebP_VP8_Avg3(b, cc, d);
  dst[0 + 3 * VP8_BPS] := dst[1 + 1 * VP8_BPS];
  dst[2 + 1 * VP8_BPS] := WebP_VP8_Avg3(cc, d, e);
  dst[1 + 3 * VP8_BPS] := dst[2 + 1 * VP8_BPS];
  dst[3 + 1 * VP8_BPS] := WebP_VP8_Avg3(d, e, f);
  dst[2 + 3 * VP8_BPS] := dst[3 + 1 * VP8_BPS];
  dst[3 + 2 * VP8_BPS] := WebP_VP8_Avg3(e, f, g);
  dst[3 + 3 * VP8_BPS] := WebP_VP8_Avg3(f, g, h);
end;

procedure WebP_VP8_Pred_HU4(dst: PByte);
var
  ii, jj, kk, l: Integer;
begin
  ii := dst[-1 + 0 * VP8_BPS];
  jj := dst[-1 + 1 * VP8_BPS];
  kk := dst[-1 + 2 * VP8_BPS];
  l := dst[-1 + 3 * VP8_BPS];
  dst[0 + 0 * VP8_BPS] := WebP_VP8_Avg2(ii, jj);
  dst[2 + 0 * VP8_BPS] := WebP_VP8_Avg2(jj, kk);
  dst[0 + 1 * VP8_BPS] := dst[2 + 0 * VP8_BPS];
  dst[2 + 1 * VP8_BPS] := WebP_VP8_Avg2(kk, l);
  dst[0 + 2 * VP8_BPS] := dst[2 + 1 * VP8_BPS];
  dst[1 + 0 * VP8_BPS] := WebP_VP8_Avg3(ii, jj, kk);
  dst[3 + 0 * VP8_BPS] := WebP_VP8_Avg3(jj, kk, l);
  dst[1 + 1 * VP8_BPS] := dst[3 + 0 * VP8_BPS];
  dst[3 + 1 * VP8_BPS] := WebP_VP8_Avg3(kk, l, l);
  dst[1 + 2 * VP8_BPS] := dst[3 + 1 * VP8_BPS];
  dst[3 + 2 * VP8_BPS] := Byte(l);
  dst[2 + 2 * VP8_BPS] := Byte(l);
  dst[0 + 3 * VP8_BPS] := Byte(l);
  dst[1 + 3 * VP8_BPS] := Byte(l);
  dst[2 + 3 * VP8_BPS] := Byte(l);
  dst[3 + 3 * VP8_BPS] := Byte(l);
end;

procedure WebP_VP8_Pred_HD4(dst: PByte);
var
  ii, jj, kk, l, x, a, b, cc: Integer;
begin
  ii := dst[-1 + 0 * VP8_BPS];
  jj := dst[-1 + 1 * VP8_BPS];
  kk := dst[-1 + 2 * VP8_BPS];
  l := dst[-1 + 3 * VP8_BPS];
  x := dst[-1 - VP8_BPS];
  a := dst[0 - VP8_BPS];
  b := dst[1 - VP8_BPS];
  cc := dst[2 - VP8_BPS];

  dst[0 + 0 * VP8_BPS] := WebP_VP8_Avg2(ii, x);
  dst[2 + 1 * VP8_BPS] := dst[0 + 0 * VP8_BPS];
  dst[0 + 1 * VP8_BPS] := WebP_VP8_Avg2(jj, ii);
  dst[2 + 2 * VP8_BPS] := dst[0 + 1 * VP8_BPS];
  dst[0 + 2 * VP8_BPS] := WebP_VP8_Avg2(kk, jj);
  dst[2 + 3 * VP8_BPS] := dst[0 + 2 * VP8_BPS];
  dst[0 + 3 * VP8_BPS] := WebP_VP8_Avg2(l, kk);

  dst[3 + 0 * VP8_BPS] := WebP_VP8_Avg3(a, b, cc);
  dst[2 + 0 * VP8_BPS] := WebP_VP8_Avg3(x, a, b);
  dst[1 + 0 * VP8_BPS] := WebP_VP8_Avg3(ii, x, a);
  dst[3 + 1 * VP8_BPS] := dst[1 + 0 * VP8_BPS];
  dst[1 + 1 * VP8_BPS] := WebP_VP8_Avg3(jj, ii, x);
  dst[3 + 2 * VP8_BPS] := dst[1 + 1 * VP8_BPS];
  dst[1 + 2 * VP8_BPS] := WebP_VP8_Avg3(kk, jj, ii);
  dst[3 + 3 * VP8_BPS] := dst[1 + 2 * VP8_BPS];
  dst[1 + 3 * VP8_BPS] := WebP_VP8_Avg3(l, kk, jj);
end;

procedure WebP_VP8_Pred_Luma4(const mode: Integer; dst: PByte);
begin
  case mode of
    0: WebP_VP8_Pred_DC4(dst);
    1: WebP_VP8_Pred_TM(dst, 4);
    2: WebP_VP8_Pred_VE4(dst);
    3: WebP_VP8_Pred_HE4(dst);
    4: WebP_VP8_Pred_RD4(dst);
    5: WebP_VP8_Pred_VR4(dst);
    6: WebP_VP8_Pred_LD4(dst);
    7: WebP_VP8_Pred_VL4(dst);
    8: WebP_VP8_Pred_HD4(dst);
    9: WebP_VP8_Pred_HU4(dst);
  end;
end;

procedure WebP_VP8_Pred_Luma16(const mode: Integer; dst: PByte);
begin
  case mode of
    0: WebP_VP8_Pred_DC16(dst);
    1: WebP_VP8_Pred_TM(dst, 16);
    2: WebP_VP8_Pred_VE16(dst);
    3: WebP_VP8_Pred_HE16(dst);
    4: WebP_VP8_Pred_DC16_NoTop(dst);
    5: WebP_VP8_Pred_DC16_NoLeft(dst);
    6: WebP_VP8_Pred_DC16_NoTopLeft(dst);
  end;
end;

procedure WebP_VP8_Pred_VE8uv(dst: PByte);
var
  j: Integer;
begin
  for j := 0 to 7 do
      Move((dst - VP8_BPS)^, (dst + j * VP8_BPS)^, 8);
end;

procedure WebP_VP8_Pred_HE8uv(dst: PByte);
var
  j: Integer;
  row: PByte;
begin
  row := dst;
  for j := 0 to 7 do
    begin
      FillChar(row^, 8, row[-1]);
      Inc(row, VP8_BPS);
    end;
end;

procedure WebP_VP8_Put8uv(const v: Integer; dst: PByte);
var
  j: Integer;
begin
  for j := 0 to 7 do
      FillChar((dst + j * VP8_BPS)^, 8, Byte(v));
end;

procedure WebP_VP8_Pred_DC8uv(dst: PByte);
var
  dc, i: Integer;
begin
  dc := 8;
  for i := 0 to 7 do
      Inc(dc, Integer(dst[i - VP8_BPS]) + Integer(dst[-1 + i * VP8_BPS]));
  WebP_VP8_Put8uv(dc shr 4, dst);
end;

procedure WebP_VP8_Pred_DC8uv_NoLeft(dst: PByte);
var
  dc, i: Integer;
begin
  dc := 4;
  for i := 0 to 7 do
      Inc(dc, Integer(dst[i - VP8_BPS]));
  WebP_VP8_Put8uv(dc shr 3, dst);
end;

procedure WebP_VP8_Pred_DC8uv_NoTop(dst: PByte);
var
  dc, i: Integer;
begin
  dc := 4;
  for i := 0 to 7 do
      Inc(dc, Integer(dst[-1 + i * VP8_BPS]));
  WebP_VP8_Put8uv(dc shr 3, dst);
end;

procedure WebP_VP8_Pred_DC8uv_NoTopLeft(dst: PByte);
begin
  WebP_VP8_Put8uv($80, dst);
end;

procedure WebP_VP8_Pred_Chroma8(const mode: Integer; dst: PByte);
begin
  case mode of
    0: WebP_VP8_Pred_DC8uv(dst);
    1: WebP_VP8_Pred_TM(dst, 8);
    2: WebP_VP8_Pred_VE8uv(dst);
    3: WebP_VP8_Pred_HE8uv(dst);
    4: WebP_VP8_Pred_DC8uv_NoTop(dst);
    5: WebP_VP8_Pred_DC8uv_NoLeft(dst);
    6: WebP_VP8_Pred_DC8uv_NoTopLeft(dst);
  end;
end;

{ ------------------------------------------------------------------------- }
{ In-loop deblocking filter (paragraphs 15.2 and 15.3).                      }
{ ------------------------------------------------------------------------- }

procedure WebP_VP8_DoFilter2(p: PByte; const step: Integer);
var
  p1, p0, q0, q1, a, a1, a2: Integer;
begin
  p1 := p[-2 * step]; p0 := p[-step]; q0 := p[0]; q1 := p[step];
  a := 3 * (q0 - p0) + WebP_VP8_SClip1(p1 - q1);
  a1 := WebP_VP8_SClip2(WebP_VP8_Asr(a + 4, 3));
  a2 := WebP_VP8_SClip2(WebP_VP8_Asr(a + 3, 3));
  p[-step] := WebP_VP8_Clip8b(p0 + a2);
  p[0] := WebP_VP8_Clip8b(q0 - a1);
end;

procedure WebP_VP8_DoFilter4(p: PByte; const step: Integer);
var
  p1, p0, q0, q1, a, a1, a2, a3: Integer;
begin
  p1 := p[-2 * step]; p0 := p[-step]; q0 := p[0]; q1 := p[step];
  a := 3 * (q0 - p0);
  a1 := WebP_VP8_SClip2(WebP_VP8_Asr(a + 4, 3));
  a2 := WebP_VP8_SClip2(WebP_VP8_Asr(a + 3, 3));
  a3 := WebP_VP8_Asr(a1 + 1, 1);
  p[-2 * step] := WebP_VP8_Clip8b(p1 + a3);
  p[-step] := WebP_VP8_Clip8b(p0 + a2);
  p[0] := WebP_VP8_Clip8b(q0 - a1);
  p[step] := WebP_VP8_Clip8b(q1 - a3);
end;

procedure WebP_VP8_DoFilter6(p: PByte; const step: Integer);
var
  p2, p1, p0, q0, q1, q2, a, a1, a2, a3: Integer;
begin
  p2 := p[-3 * step]; p1 := p[-2 * step]; p0 := p[-step];
  q0 := p[0]; q1 := p[step]; q2 := p[2 * step];
  a := WebP_VP8_SClip1(3 * (q0 - p0) + WebP_VP8_SClip1(p1 - q1));
  a1 := WebP_VP8_Asr(27 * a + 63, 7);
  a2 := WebP_VP8_Asr(18 * a + 63, 7);
  a3 := WebP_VP8_Asr(9 * a + 63, 7);
  p[-3 * step] := WebP_VP8_Clip8b(p2 + a3);
  p[-2 * step] := WebP_VP8_Clip8b(p1 + a2);
  p[-step] := WebP_VP8_Clip8b(p0 + a1);
  p[0] := WebP_VP8_Clip8b(q0 - a1);
  p[step] := WebP_VP8_Clip8b(q1 - a2);
  p[2 * step] := WebP_VP8_Clip8b(q2 - a3);
end;

function WebP_VP8_AbsDiff(const a, b: Integer): Integer;
begin
  Result := a - b;
  if Result < 0 then
      Result := -Result;
end;

function WebP_VP8_Hev(p: PByte; const step, thresh: Integer): Boolean;
begin
  Result := (WebP_VP8_AbsDiff(p[-2 * step], p[-step]) > thresh) or
            (WebP_VP8_AbsDiff(p[step], p[0]) > thresh);
end;

function WebP_VP8_NeedsFilter(p: PByte; const step, t: Integer): Boolean;
begin
  Result := (4 * WebP_VP8_AbsDiff(p[-step], p[0]) +
             WebP_VP8_AbsDiff(p[-2 * step], p[step])) <= t;
end;

function WebP_VP8_NeedsFilter2(p: PByte; const step, t, it: Integer): Boolean;
begin
  Result := False;
  if (4 * WebP_VP8_AbsDiff(p[-step], p[0]) +
      WebP_VP8_AbsDiff(p[-2 * step], p[step])) > t then
      Exit;
  Result := (WebP_VP8_AbsDiff(p[-4 * step], p[-3 * step]) <= it) and
            (WebP_VP8_AbsDiff(p[-3 * step], p[-2 * step]) <= it) and
            (WebP_VP8_AbsDiff(p[-2 * step], p[-step]) <= it) and
            (WebP_VP8_AbsDiff(p[3 * step], p[2 * step]) <= it) and
            (WebP_VP8_AbsDiff(p[2 * step], p[step]) <= it) and
            (WebP_VP8_AbsDiff(p[step], p[0]) <= it);
end;

procedure WebP_VP8_FilterLoop26(p: PByte; const hstride, vstride, size,
  thresh, ithresh, hev_thresh: Integer);
var
  i: Integer;
  thresh2: Integer;
begin
  thresh2 := 2 * thresh + 1;
  for i := 0 to size - 1 do
    begin
      if WebP_VP8_NeedsFilter2(p, hstride, thresh2, ithresh) then
        begin
          if WebP_VP8_Hev(p, hstride, hev_thresh) then
              WebP_VP8_DoFilter2(p, hstride)
          else
              WebP_VP8_DoFilter6(p, hstride);
        end;
      Inc(p, vstride);
    end;
end;

procedure WebP_VP8_FilterLoop24(p: PByte; const hstride, vstride, size,
  thresh, ithresh, hev_thresh: Integer);
var
  i: Integer;
  thresh2: Integer;
begin
  thresh2 := 2 * thresh + 1;
  for i := 0 to size - 1 do
    begin
      if WebP_VP8_NeedsFilter2(p, hstride, thresh2, ithresh) then
        begin
          if WebP_VP8_Hev(p, hstride, hev_thresh) then
              WebP_VP8_DoFilter2(p, hstride)
          else
              WebP_VP8_DoFilter4(p, hstride);
        end;
      Inc(p, vstride);
    end;
end;

procedure WebP_VP8_SimpleVFilter16(p: PByte; const stride, thresh: Integer);
var
  i, thresh2: Integer;
begin
  thresh2 := 2 * thresh + 1;
  for i := 0 to 15 do
      if WebP_VP8_NeedsFilter(p + i, stride, thresh2) then
          WebP_VP8_DoFilter2(p + i, stride);
end;

procedure WebP_VP8_SimpleHFilter16(p: PByte; const stride, thresh: Integer);
var
  i, thresh2: Integer;
begin
  thresh2 := 2 * thresh + 1;
  for i := 0 to 15 do
      if WebP_VP8_NeedsFilter(p + i * stride, 1, thresh2) then
          WebP_VP8_DoFilter2(p + i * stride, 1);
end;

procedure WebP_VP8_SimpleVFilter16i(p: PByte; const stride, thresh: Integer);
var
  k: Integer;
begin
  for k := 3 downto 1 do
    begin
      Inc(p, 4 * stride);
      WebP_VP8_SimpleVFilter16(p, stride, thresh);
    end;
end;

procedure WebP_VP8_SimpleHFilter16i(p: PByte; const stride, thresh: Integer);
var
  k: Integer;
begin
  for k := 3 downto 1 do
    begin
      Inc(p, 4);
      WebP_VP8_SimpleHFilter16(p, stride, thresh);
    end;
end;

procedure WebP_VP8_VFilter16(p: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
begin
  WebP_VP8_FilterLoop26(p, stride, 1, 16, thresh, ithresh, hev_thresh);
end;

procedure WebP_VP8_HFilter16(p: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
begin
  WebP_VP8_FilterLoop26(p, 1, stride, 16, thresh, ithresh, hev_thresh);
end;

procedure WebP_VP8_VFilter16i(p: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
var
  k: Integer;
begin
  for k := 3 downto 1 do
    begin
      Inc(p, 4 * stride);
      WebP_VP8_FilterLoop24(p, stride, 1, 16, thresh, ithresh, hev_thresh);
    end;
end;

procedure WebP_VP8_HFilter16i(p: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
var
  k: Integer;
begin
  for k := 3 downto 1 do
    begin
      Inc(p, 4);
      WebP_VP8_FilterLoop24(p, 1, stride, 16, thresh, ithresh, hev_thresh);
    end;
end;

procedure WebP_VP8_VFilter8(u, v: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
begin
  WebP_VP8_FilterLoop26(u, stride, 1, 8, thresh, ithresh, hev_thresh);
  WebP_VP8_FilterLoop26(v, stride, 1, 8, thresh, ithresh, hev_thresh);
end;

procedure WebP_VP8_HFilter8(u, v: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
begin
  WebP_VP8_FilterLoop26(u, 1, stride, 8, thresh, ithresh, hev_thresh);
  WebP_VP8_FilterLoop26(v, 1, stride, 8, thresh, ithresh, hev_thresh);
end;

procedure WebP_VP8_VFilter8i(u, v: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
begin
  WebP_VP8_FilterLoop24(u + 4 * stride, stride, 1, 8, thresh, ithresh, hev_thresh);
  WebP_VP8_FilterLoop24(v + 4 * stride, stride, 1, 8, thresh, ithresh, hev_thresh);
end;

procedure WebP_VP8_HFilter8i(u, v: PByte; const stride, thresh, ithresh,
  hev_thresh: Integer);
begin
  WebP_VP8_FilterLoop24(u + 4, 1, stride, 8, thresh, ithresh, hev_thresh);
  WebP_VP8_FilterLoop24(v + 4, 1, stride, 8, thresh, ithresh, hev_thresh);
end;
{ ------------------------------------------------------------------------- }
{ Decoder state.                                                             }
{ ------------------------------------------------------------------------- }

type
  TWebP_VP8 = record
    Error: string;

    { partition 0 and the token partitions }
    Br: TWebP_BoolDecoder;
    Parts: array[0..VP8_Max_Parts - 1] of TWebP_BoolDecoder;
    NumPartsMinusOne: Integer;

    { frame header }
    KeyFrame, Profile, Show: Integer;
    PartitionLength: Integer;
    PicW, PicH: Integer;
    MbW, MbH: Integer;

    { segment header }
    UseSegment, UpdateMap, AbsoluteDelta: Integer;
    SegQuant, SegFilter: array[0..3] of Integer;
    SegProba: array[0..2] of Byte;

    { filter header }
    Simple, Level, Sharpness, UseLfDelta: Integer;
    RefLfDelta, ModeLfDelta: array[0..3] of Integer;
    FilterType: Integer;

    { dequantization, one entry per segment }
    Dqm: array[0..3] of TWebP_VP8_Quant;

    { current coefficient probabilities, indexed [type, band, ctx, slot] }
    Bands: array[0..3, 0..7, 0..2, 0..10] of Byte;
    UseSkipProba: Integer;
    SkipP: Byte;

    { per macroblock row state }
    MbData: array of TWebP_VP8_MBData;
    MbInfo: array of TWebP_VP8_MB;       { [0] is the left dummy of the row }
    FInfo: array of TWebP_VP8_FInfo;
    FStrengths: array[0..3, 0..1] of TWebP_VP8_FInfo;
    IntraT: array of Byte;               { 4 modes per macroblock }
    IntraL: array[0..3] of Byte;
    YuvT: PByte;                         { mb_w entries of 32 bytes: y16,u8,v8 }
    YuvB: array[0..VP8_YUV_SIZE - 1] of Byte;

    { macroblock row cache }
    CacheYBuf, CacheUBuf, CacheVBuf: PByte;
    CacheY, CacheU, CacheV: PByte;       { point at the 16 line block of this row }
    CacheYStride, CacheUVStride: Integer;

    { decoded YUV planes, padded to whole macroblocks }
    PY, PU, PV: PByte;
    YStrideOut, UVStrideOut: Integer;
    PlaneH, PlaneUVH: Integer;

    MbX, MbY: Integer;
  end;

procedure WebP_VP8_Release(var D: TWebP_VP8);
begin
  WebP_Release_Byte(D.CacheYBuf);
  WebP_Release_Byte(D.CacheUBuf);
  WebP_Release_Byte(D.CacheVBuf);
  WebP_Release_Byte(D.YuvT);
  WebP_Release_Byte(D.PY);
  WebP_Release_Byte(D.PU);
  WebP_Release_Byte(D.PV);
  D.CacheY := nil;
  D.CacheU := nil;
  D.CacheV := nil;
  SetLength(D.MbData, 0);
  SetLength(D.MbInfo, 0);
  SetLength(D.FInfo, 0);
  SetLength(D.IntraT, 0);
end;

function WebP_VP8_Prob_Row(var D: TWebP_VP8; const type_idx, band,
  ctx: Integer): PByte;
begin
  { Address of the 11 probability slots of one (type, band, ctx) triple.  The
    band indirection goes through VP8_Bands exactly like bands_ptr_ does. }
  Result := @D.Bands[type_idx, Integer(VP8_Bands[band]), ctx, 0];
end;

{ ------------------------------------------------------------------------- }
{ Coefficient decoding (paragraphs 13.2 / 13.3).                             }
{ ------------------------------------------------------------------------- }

function WebP_VP8_Get_Large_Value(var br: TWebP_BoolDecoder; var D: TWebP_VP8;
  const type_idx, band, ctx: Integer): Integer;
var
  p: PByte;
  v, bit0, bit1, cat: Integer;
  tab: PByte;
begin
  p := WebP_VP8_Prob_Row(D, type_idx, band, ctx);
  if WebP_BD_GetBit(br, p[3]) = 0 then
    begin
      if WebP_BD_GetBit(br, p[4]) = 0 then
          v := 2
      else
          v := 3 + WebP_BD_GetBit(br, p[5]);
    end
  else
    begin
      if WebP_BD_GetBit(br, p[6]) = 0 then
        begin
          if WebP_BD_GetBit(br, p[7]) = 0 then
              v := 5 + WebP_BD_GetBit(br, 159)
          else
            begin
              v := 7 + 2 * WebP_BD_GetBit(br, 165);
              Inc(v, WebP_BD_GetBit(br, 145));
            end;
        end
      else
        begin
          bit1 := WebP_BD_GetBit(br, p[8]);
          bit0 := WebP_BD_GetBit(br, p[9 + bit1]);
          cat := 2 * bit1 + bit0;
          v := 0;
          case cat of
            0: tab := @VP8_Cat3[0];
            1: tab := @VP8_Cat4[0];
            2: tab := @VP8_Cat5[0];
          else
            tab := @VP8_Cat6[0];
          end;
          while tab^ <> 0 do
            begin
              v := v + v + WebP_BD_GetBit(br, tab^);
              Inc(tab);
            end;
          Inc(v, 3 + (8 shl cat));
        end;
    end;
  Result := v;
end;

function WebP_VP8_Get_Coeffs(var br: TWebP_BoolDecoder; var D: TWebP_VP8;
  const type_idx, ctx, dq0, dq1: Integer; n: Integer;
  dst: PSmallInt): Integer;
var
  pctx, v: Integer;
  probs: PByte;
  sign: Integer;
begin
  { `probs` stands in for the reference's `p` pointer: it must always address
    the row of the coefficient index we are about to test.  It is therefore
    re-selected both when the zero run advances n and after a coefficient has
    been consumed (with ctx 1 or 2).  Keeping a stale row here silently feeds
    the large-value ladder the previous band's probabilities, which desynchronises
    the whole token partition a few coefficients later. }
  pctx := ctx;
  probs := WebP_VP8_Prob_Row(D, type_idx, n, pctx);
  while n < 16 do
    begin
      if WebP_BD_GetBit(br, probs[0]) = 0 then
        begin
          Result := n;      { previous coefficient was the last one }
          Exit;
        end;
      while WebP_BD_GetBit(br, probs[1]) = 0 do
        begin
          Inc(n);
          if n = 16 then
            begin
              Result := 16;
              Exit;
            end;
          pctx := 0;
          probs := WebP_VP8_Prob_Row(D, type_idx, n, 0);
        end;
      if WebP_BD_GetBit(br, probs[2]) = 0 then
        begin
          v := 1;
          pctx := 1;
        end
      else
        begin
          { The large-value ladder continues with the very probability row that
            just decided "large": ctx 0 after a zero run, ctx 1/2 after a
            coefficient. }
          v := WebP_VP8_Get_Large_Value(br, D, type_idx, n, pctx);
          pctx := 2;
        end;
      sign := WebP_BD_GetSignedBit(br, v);
      if n > 0 then
          dst[Integer(VP8_Zigzag[n])] := SmallInt(sign * dq1)
      else
          dst[0] := SmallInt(sign * dq0);
      Inc(n);
      if n < 16 then
          probs := WebP_VP8_Prob_Row(D, type_idx, n, pctx);
    end;
  Result := 16;
end;

function WebP_VP8_Parse_Residuals(var D: TWebP_VP8; const mb_x: Integer;
  var token_br: TWebP_BoolDecoder): Boolean;
var
  mb, left_mb: PMb;
  block: ^TWebP_VP8_MBData;
  q: PQuant;
  dst: PSmallInt;
  dc: array[0..15] of SmallInt;
  tnz, lnz, l, nz, ctx, first, ac_type, off: Integer;
  tsum, tcnt, tpos: Integer;
  nz_coeffs, non_zero_y, non_zero_uv, out_t_nz, out_l_nz: LongWord;
  dc0: Integer;
  pfirst: PByte;
  x, y, ch: Integer;
begin
  mb := @D.MbInfo[mb_x + 1];
  { The reference keeps one rolling "left" cell (mb_info_[-1]) and writes the
    decoded macroblock's left column nibbles into it, so that the next
    macroblock in the same row reads exactly those. MbInfo[0] is that cell and
    is cleared at the start of every row; reading MbInfo[mb_x] instead would
    return the *top* nibbles of the previous macroblock and silently shift the
    context of the coefficient decoder. }
  left_mb := @D.MbInfo[0];
  block := @D.MbData[mb_x];
  q := @D.Dqm[block^.segment];
  dst := @block^.coeffs[0];
  FillChar(block^.coeffs[0], 384 * SizeOf(SmallInt), 0);

  non_zero_y := 0;
  non_zero_uv := 0;
  out_t_nz := 0;
  out_l_nz := 0;

  if block^.is_i4x4 = 0 then
    begin
      { 16x16: first the DC coefficients of all 16 luma blocks, coded as one
        additional 4x4 block of type 1 (Y2). }
      FillChar(dc[0], SizeOf(dc), 0);
      ctx := Integer(mb^.nz_dc_) + Integer(left_mb^.nz_dc_);
      nz := WebP_VP8_Get_Coeffs(token_br, D, 1, ctx, q^.Y2[0], q^.Y2[1], 0,
        @dc[0]);
      mb^.nz_dc_ := Byte(Ord(nz > 0));
      left_mb^.nz_dc_ := mb^.nz_dc_;
      if nz > 1 then
          WebP_VP8_Transform_WHT(@dc[0], dst)
      else
        begin
          dc0 := WebP_VP8_Asr(Integer(dc[0]) + 3, 3);
          for y := 0 to 15 do
              dst[y * 16] := SmallInt(dc0);
        end;
      if (D.MbY = 0) and (mb_x <= 4) then
          if WebP_VP8_Trace_On then
              Writeln(Format('TRACE s%d Y2 mb%d nz=%d dc=%d,%d,%d,%d dqY2=%d.%d ctx=%d',
            [WebP_VP8_Trace_Session, mb_x, nz,
            dc[0], dc[1], dc[2], dc[3], q^.Y2[0], q^.Y2[1],
            Integer(mb^.nz_dc_) + Integer(left_mb^.nz_dc_)]));
      first := 1;
      ac_type := 0;
    end
  else
    begin
      first := 0;
      ac_type := 3;
    end;

  tnz := mb^.nz_ and $0f;
  lnz := left_mb^.nz_ and $0f;
  off := 0;
  for y := 0 to 3 do
    begin
      l := lnz and 1;
      nz_coeffs := 0;
      for x := 0 to 3 do
        begin
          ctx := l + (tnz and 1);
          if (D.MbY = 0) and (mb_x <= 8) and (y = 0) and (x = 0) then
            begin
              pfirst := WebP_VP8_Prob_Row(D, ac_type, first, ctx);
              if WebP_VP8_Trace_On then
                  Writeln(Format('TRACE s%d probs mb%d type=%d band=%d ctx=%d ' +
                'p=%d,%d,%d,%d', [WebP_VP8_Trace_Session, mb_x, ac_type, first,
                ctx, pfirst[0], pfirst[1], pfirst[2], pfirst[3]]));
            end;
          nz := WebP_VP8_Get_Coeffs(token_br, D, ac_type, ctx, q^.Y1[0],
            q^.Y1[1], first, PSmallInt(@block^.coeffs[off]));
          if (D.MbY = 0) and (mb_x = 0) then
            begin
              tsum := 0;
              tcnt := 0;
              for tpos := 1 to 15 do
                  if block^.coeffs[off + Integer(VP8_Zigzag[tpos])] <> 0 then
                    begin
                      Inc(tcnt);
                      Inc(tsum, Abs(Integer(block^.coeffs[off + Integer(VP8_Zigzag[tpos])])));
                    end;
              if WebP_VP8_Trace_On then
                  Writeln(Format('TRACE s%d decblk L%d nz=%d cnt=%d sum=%d',
                [WebP_VP8_Trace_Session, y * 4 + x, nz, tcnt, tsum]));
            end;
          if nz > first then
              l := 1
          else
              l := 0;
          tnz := (tnz shr 1) or (l shl 7);
          if block^.coeffs[off] <> 0 then
              nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 1)
          else
              nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 0);
          Inc(off, 16);
        end;
      tnz := tnz shr 4;
      lnz := (lnz shr 1) or (l shl 7);
      non_zero_y := (non_zero_y shl 8) or nz_coeffs;
    end;
  out_t_nz := LongWord(tnz);
  out_l_nz := LongWord(lnz shr 4);

  for ch := 0 to 1 do
    begin
      nz_coeffs := 0;
      tnz := (mb^.nz_ shr (4 + 2 * ch)) and $ff;
      lnz := (left_mb^.nz_ shr (4 + 2 * ch)) and $ff;
      for y := 0 to 1 do
        begin
          l := lnz and 1;
          for x := 0 to 1 do
            begin
              ctx := l + (tnz and 1);
              nz := WebP_VP8_Get_Coeffs(token_br, D, 2, ctx, q^.UV[0],
                q^.UV[1], 0, PSmallInt(@block^.coeffs[off]));
              if (D.MbY = 0) and (mb_x = 0) then
                begin
                  tcnt := 0;
                  for tpos := 0 to 15 do
                      if block^.coeffs[off + tpos] <> 0 then
                          Inc(tcnt);
                  if WebP_VP8_Trace_On then
                      Writeln(Format('TRACE s%d decblk %s%d nz=%d cnt=%d ctx=%d',
                    [WebP_VP8_Trace_Session, Chr(Ord('U') + ch), y * 2 + x, nz,
                     tcnt, ctx]));
                end;
              if nz > 0 then
                  l := 1
              else
                  l := 0;
              tnz := (tnz shr 1) or (l shl 3);
              if block^.coeffs[off] <> 0 then
                  nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 1)
              else
                  nz_coeffs := WebP_VP8_NzCodeBits(nz_coeffs, nz, 0);
              Inc(off, 16);
            end;
          tnz := tnz shr 2;
          lnz := (lnz shr 1) or (l shl 5);
        end;
      non_zero_uv := non_zero_uv or (nz_coeffs shl (4 * 2 * ch));
      out_t_nz := out_t_nz or (LongWord(tnz shl 4) shl (2 * ch));
      out_l_nz := out_l_nz or (LongWord(lnz and $f0) shl (2 * ch));
    end;

  mb^.nz_ := Byte(out_t_nz);
  left_mb^.nz_ := Byte(out_l_nz);

  block^.non_zero_y := non_zero_y;
  block^.non_zero_uv := non_zero_uv;
  { Dithering is never enabled here (it is an optional post process), so the
    per block dither amplitude stays 0 like in the reference default setup. }
  block^.dither := 0;
  Result := (non_zero_y or non_zero_uv) = 0;
end;
{ ------------------------------------------------------------------------- }
{ Header parsing.                                                            }
{ ------------------------------------------------------------------------- }

function WebP_VP8_Parse_Segment_Header(var D: TWebP_VP8): Boolean;
var
  s: Integer;
begin
  D.UseSegment := WebP_BD_GetBit(D.Br, 128);
  if D.UseSegment <> 0 then
    begin
      D.UpdateMap := WebP_BD_GetBit(D.Br, 128);
      if WebP_BD_GetBit(D.Br, 128) <> 0 then
        begin
          D.AbsoluteDelta := WebP_BD_GetBit(D.Br, 128);
          for s := 0 to 3 do
            begin
              if WebP_BD_GetBit(D.Br, 128) <> 0 then
                  D.SegQuant[s] := WebP_BD_GetSignedValue(D.Br, 7)
              else
                  D.SegQuant[s] := 0;
            end;
          for s := 0 to 3 do
            begin
              if WebP_BD_GetBit(D.Br, 128) <> 0 then
                  D.SegFilter[s] := WebP_BD_GetSignedValue(D.Br, 6)
              else
                  D.SegFilter[s] := 0;
            end;
        end;
      if D.UpdateMap <> 0 then
        for s := 0 to 2 do
          begin
            if WebP_BD_GetBit(D.Br, 128) <> 0 then
                D.SegProba[s] := Byte(WebP_BD_GetValue(D.Br, 8))
            else
                D.SegProba[s] := 255;
          end;
    end
  else
      D.UpdateMap := 0;
  Result := True;
end;

function WebP_VP8_Parse_Filter_Header(var D: TWebP_VP8): Boolean;
var
  i: Integer;
begin
  D.Simple := WebP_BD_GetBit(D.Br, 128);
  D.Level := Integer(WebP_BD_GetValue(D.Br, 6));
  D.Sharpness := Integer(WebP_BD_GetValue(D.Br, 3));
  D.UseLfDelta := WebP_BD_GetBit(D.Br, 128);
  if D.UseLfDelta <> 0 then
      if WebP_BD_GetBit(D.Br, 128) <> 0 then
        begin
          for i := 0 to 3 do
              if WebP_BD_GetBit(D.Br, 128) <> 0 then
                  D.RefLfDelta[i] := WebP_BD_GetSignedValue(D.Br, 6);
          for i := 0 to 3 do
              if WebP_BD_GetBit(D.Br, 128) <> 0 then
                  D.ModeLfDelta[i] := WebP_BD_GetSignedValue(D.Br, 6);
        end;
  if D.Level = 0 then
      D.FilterType := 0
  else if D.Simple <> 0 then
      D.FilterType := 1
  else
      D.FilterType := 2;
  Result := True;
end;

function WebP_VP8_Parse_Partitions(var D: TWebP_VP8; buf: PByte;
  const remaining: Integer): Boolean;
var
  last_part, p, psize, size_left: Integer;
  part_start: PByte;
begin
  Result := False;
  D.NumPartsMinusOne := (1 shl WebP_BD_GetValue(D.Br, 2)) - 1;
  last_part := D.NumPartsMinusOne;
  if remaining < 3 * last_part then
    begin
      D.Error := 'VP8 partition table truncated';
      Exit;
    end;
  part_start := buf + last_part * 3;
  size_left := remaining - last_part * 3;
  for p := 0 to last_part - 1 do
    begin
      psize := WebP_Read_U24(buf);
      if psize > size_left then
          psize := size_left;
      WebP_BD_Init(D.Parts[p], part_start, psize);
      Inc(part_start, psize);
      Dec(size_left, psize);
      Inc(buf, 3);
    end;
  WebP_BD_Init(D.Parts[last_part], part_start, size_left);
  Result := True;
end;

procedure WebP_VP8_Parse_Quant(var D: TWebP_VP8);
var
  base_q0, dqy1_dc, dqy2_dc, dqy2_ac, dquv_dc, dquv_ac: Integer;
  i, q, qi: Integer;
  m: PQuant;
begin
  base_q0 := Integer(WebP_BD_GetValue(D.Br, 7));
  if WebP_BD_GetBit(D.Br, 128) <> 0 then
      dqy1_dc := WebP_BD_GetSignedValue(D.Br, 4)
  else
      dqy1_dc := 0;
  if WebP_BD_GetBit(D.Br, 128) <> 0 then
      dqy2_dc := WebP_BD_GetSignedValue(D.Br, 4)
  else
      dqy2_dc := 0;
  if WebP_BD_GetBit(D.Br, 128) <> 0 then
      dqy2_ac := WebP_BD_GetSignedValue(D.Br, 4)
  else
      dqy2_ac := 0;
  if WebP_BD_GetBit(D.Br, 128) <> 0 then
      dquv_dc := WebP_BD_GetSignedValue(D.Br, 4)
  else
      dquv_dc := 0;
  if WebP_BD_GetBit(D.Br, 128) <> 0 then
      dquv_ac := WebP_BD_GetSignedValue(D.Br, 4)
  else
      dquv_ac := 0;

  for i := 0 to 3 do
    begin
      if D.UseSegment <> 0 then
        begin
          q := D.SegQuant[i];
          if D.AbsoluteDelta = 0 then
              Inc(q, base_q0);
        end
      else
        begin
          if i > 0 then
            begin
              D.Dqm[i] := D.Dqm[0];
              Continue;
            end;
          q := base_q0;
        end;
      m := @D.Dqm[i];
      qi := WebP_ClipRange(q + dqy1_dc, 0, 127);
      m^.Y1[0] := Integer(VP8_DcTable[qi]);
      qi := WebP_ClipRange(q, 0, 127);
      m^.Y1[1] := Integer(VP8_AcTable[qi]);

      qi := WebP_ClipRange(q + dqy2_dc, 0, 127);
      m^.Y2[0] := Integer(VP8_DcTable[qi]) * 2;
      qi := WebP_ClipRange(q + dqy2_ac, 0, 127);
      m^.Y2[1] := (Integer(VP8_AcTable[qi]) * 101581) shr 16;
      if m^.Y2[1] < 8 then
          m^.Y2[1] := 8;

      qi := WebP_ClipRange(q + dquv_dc, 0, 117);
      m^.UV[0] := Integer(VP8_DcTable[qi]);
      qi := WebP_ClipRange(q + dquv_ac, 0, 127);
      m^.UV[1] := Integer(VP8_AcTable[qi]);
      m^.UVQuant := q + dquv_ac;
    end;
end;

var
  WebP_Prob_Updates: Integer = 0;

procedure WebP_VP8_Parse_Proba(var D: TWebP_VP8);
var
  t, b, c, p, v: Integer;
begin
  for t := 0 to 3 do
    begin
      for b := 0 to 7 do
        for c := 0 to 2 do
          for p := 0 to 10 do
            begin
              if (((t * 8 + b) * 3 + c) * 11 + p) < 1056 then
                  if WebP_VP8_Trace_On then
                      Writeln(Format('TRACE s%d flag %d pos=%d bits=%d range=%d value=%d',
                    [WebP_VP8_Trace_Session, ((t * 8 + b) * 3 + c) * 11 + p,
                     D.Br.Pos, D.Br.Bits, D.Br.Range, D.Br.Value]));
              if WebP_BD_GetBit(D.Br, Integer(VP8_CoeffsUpdateProba[t, b, c, p])) <> 0 then
                begin
                  Inc(WebP_Prob_Updates);
                  v := Integer(WebP_BD_GetValue(D.Br, 8));
                end
              else
                  v := Integer(VP8_CoeffsProba0[t, b, c, p]);
              D.Bands[t, b, c, p] := Byte(v);
            end;
    end;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE s%d final slot792=%d,%d,%d,%d upd=%d',
    [WebP_VP8_Trace_Session, D.Bands[3, 0, 0, 0], D.Bands[3, 0, 0, 1],
     D.Bands[3, 0, 0, 2], D.Bands[3, 0, 0, 3], WebP_Prob_Updates]));
  D.UseSkipProba := WebP_BD_GetBit(D.Br, 128);
  if D.UseSkipProba <> 0 then
      D.SkipP := Byte(WebP_BD_GetValue(D.Br, 8))
  else
      D.SkipP := 0;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE header: skip_proba=%d skip_p=%d seg=%d,%d,%d level=%d ' +
    'simple=%d sharp=%d filter=%d', [D.UseSkipProba, D.SkipP,
    D.SegProba[0], D.SegProba[1], D.SegProba[2], D.Level, D.Simple,
    D.Sharpness, D.FilterType]));
end;

function WebP_VP8_Parse_Header(var D: TWebP_VP8; const Data: PByte;
  const Size: Integer): Boolean;
var
  bits: LongWord;
  buf: PByte;
  remaining: Integer;
begin
  Result := False;
  if (Data = nil) or (Size < 10) then
    begin
      D.Error := 'VP8 frame header is truncated';
      Exit;
    end;

  { Paragraph 9.1: 3 byte frame tag. }
  bits := WebP_Read_U24(Data);
  D.KeyFrame := Ord((bits and 1) = 0);
  D.Profile := Integer((bits shr 1) and 7);
  D.Show := Integer((bits shr 4) and 1);
  D.PartitionLength := Integer(bits shr 5);
  if D.Profile > 3 then
    begin
      D.Error := 'VP8 key frame has an invalid profile';
      Exit;
    end;
  if D.Show = 0 then
    begin
      D.Error := 'VP8 frame is not displayable';
      Exit;
    end;

  buf := Data + 3;
  remaining := Size - 3;

  { Paragraph 9.2: signature and picture size. }
  if (buf[0] <> $9d) or (buf[1] <> $01) or (buf[2] <> $2a) then
    begin
      D.Error := 'VP8 key frame has a bad start code';
      Exit;
    end;
  if remaining < 7 then
    begin
      D.Error := 'VP8 picture header is truncated';
      Exit;
    end;
  D.PicW := (Integer(buf[4]) shl 8 or Integer(buf[3])) and $3fff;
  D.PicH := (Integer(buf[6]) shl 8 or Integer(buf[5])) and $3fff;
  if (D.PicW = 0) or (D.PicH = 0) then
    begin
      D.Error := 'VP8 picture has a zero dimension';
      Exit;
    end;
  if (D.PicW > WebP_Max_Frame_Side) or (D.PicH > WebP_Max_Frame_Side) then
    begin
      D.Error := Format('VP8 frame %dx%d exceeds the supported limit',
        [D.PicW, D.PicH]);
      Exit;
    end;
  Inc(buf, 7);
  Dec(remaining, 7);
  D.MbW := (D.PicW + 15) shr 4;
  D.MbH := (D.PicH + 15) shr 4;

  if D.PartitionLength > remaining then
    begin
      D.Error := 'VP8 partition length exceeds the frame payload';
      Exit;
    end;

  WebP_BD_Init(D.Br, buf, D.PartitionLength);
  Inc(buf, D.PartitionLength);
  Dec(remaining, D.PartitionLength);

  { colorspace and clamp type are read but carry no meaning for the output. }
  WebP_BD_GetBit(D.Br, 128);
  WebP_BD_GetBit(D.Br, 128);

  if not WebP_VP8_Parse_Segment_Header(D) then
      Exit;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE stage segment pos=%d bits=%d', [D.Br.Pos, D.Br.Bits]));
  if not WebP_VP8_Parse_Filter_Header(D) then
      Exit;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE stage filter pos=%d bits=%d', [D.Br.Pos, D.Br.Bits]));
  if not WebP_VP8_Parse_Partitions(D, buf, remaining) then
      Exit;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE stage parts pos=%d bits=%d', [D.Br.Pos, D.Br.Bits]));

  WebP_VP8_Parse_Quant(D);
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE stage quant pos=%d bits=%d', [D.Br.Pos, D.Br.Bits]));
  WebP_BD_GetBit(D.Br, 128);     { update_proba_, value ignored }
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE stage update pos=%d bits=%d', [D.Br.Pos, D.Br.Bits]));
  WebP_VP8_Parse_Proba(D);
  Result := True;
end;

{ ------------------------------------------------------------------------- }
{ Macroblock syntax parsing.                                                 }
{ ------------------------------------------------------------------------- }

procedure WebP_VP8_Parse_Intra_Mode(var D: TWebP_VP8; const mb_x: Integer);
var
  top: PByte;
  block: ^TWebP_VP8_MBData;
  probs: PByte;
  ymode, i, x, y: Integer;
begin
  top := @D.IntraT[4 * mb_x];
  block := @D.MbData[mb_x];

  if D.UpdateMap <> 0 then
    begin
      { Hard coded segment tree: 0 -> tree bit 0, 1 -> bit 1, 2/3 -> bit 2 + 2. }
      if WebP_BD_GetBit(D.Br, Integer(D.SegProba[0])) = 0 then
          block^.segment := Byte(WebP_BD_GetBit(D.Br, Integer(D.SegProba[1])))
      else
          block^.segment := Byte(2 + WebP_BD_GetBit(D.Br, Integer(D.SegProba[2])));
    end
  else
      block^.segment := 0;
  if D.UseSkipProba <> 0 then
      block^.skip := Byte(WebP_BD_GetBit(D.Br, Integer(D.SkipP)))
  else
      block^.skip := 0;

  block^.is_i4x4 := Byte(Ord(WebP_BD_GetBit(D.Br, 145) = 0));
  if block^.is_i4x4 = 0 then
    begin
      if WebP_BD_GetBit(D.Br, 156) <> 0 then
        begin
          if WebP_BD_GetBit(D.Br, 128) <> 0 then
              ymode := B_TM_PRED
          else
              ymode := B_HE_PRED;
        end
      else
        begin
          if WebP_BD_GetBit(D.Br, 163) <> 0 then
              ymode := B_VE_PRED
          else
              ymode := B_DC_PRED;
        end;
      block^.imodes[0] := Byte(ymode);
      FillChar(top^, 4, ymode);
      FillChar(D.IntraL[0], 4, ymode);
    end
  else
    begin
      for y := 0 to 3 do
        begin
          ymode := D.IntraL[y];
          for x := 0 to 3 do
            begin
              probs := @VP8_BModesProba[Integer(top[x]), ymode, 0];
              i := VP8_YModesIntra4[WebP_BD_GetBit(D.Br, Integer(probs[0]))];
              while i > 0 do
                  i := VP8_YModesIntra4[2 * i + WebP_BD_GetBit(D.Br,
                    Integer(probs[i]))];
              ymode := -i;
              top[x] := Byte(ymode);
            end;
          Move(top^, block^.imodes[4 * y], 4);
          D.IntraL[y] := Byte(ymode);
        end;
    end;

  if (D.MbY = 0) and (mb_x <= 7) then
      if WebP_VP8_Trace_On then
          Writeln(Format('TRACE s%d modes mb%d i4x4=%d: %d %d %d %d | %d %d %d %d | ' +
        '%d %d %d %d | %d %d %d %d  uv=%d y=%d',
        [WebP_VP8_Trace_Session, mb_x, block^.is_i4x4,
         block^.imodes[0], block^.imodes[1], block^.imodes[2], block^.imodes[3],
         block^.imodes[4], block^.imodes[5], block^.imodes[6], block^.imodes[7],
         block^.imodes[8], block^.imodes[9], block^.imodes[10], block^.imodes[11],
         block^.imodes[12], block^.imodes[13], block^.imodes[14], block^.imodes[15],
         block^.uvmode, block^.segment]));

  { Chroma mode, hard coded tree. }
  if WebP_BD_GetBit(D.Br, 142) = 0 then
      block^.uvmode := B_DC_PRED
  else if WebP_BD_GetBit(D.Br, 114) = 0 then
      block^.uvmode := B_VE_PRED
  else if WebP_BD_GetBit(D.Br, 183) <> 0 then
      block^.uvmode := B_TM_PRED
  else
      block^.uvmode := B_HE_PRED;
end;

function WebP_VP8_Parse_Intra_Mode_Row(var D: TWebP_VP8): Boolean;
var
  mb_x: Integer;
begin
  for mb_x := 0 to D.MbW - 1 do
      WebP_VP8_Parse_Intra_Mode(D, mb_x);
  Result := True;
end;

function WebP_VP8_Decode_MB(var D: TWebP_VP8;
  var token_br: TWebP_BoolDecoder): Boolean;
var
  mb, left: PMb;
  block: ^TWebP_VP8_MBData;
  skip: Integer;
  finfo: PFInfo;
begin
  { Same rolling left cell as Parse_Residuals: the skip path must clear it so
    that the following macroblock does not inherit stale coefficients. }
  left := @D.MbInfo[0];
  mb := @D.MbInfo[D.MbX + 1];
  block := @D.MbData[D.MbX];
  skip := 0;
  if D.UseSkipProba <> 0 then
      skip := Integer(block^.skip);

  if skip = 0 then
    begin
      if WebP_VP8_Parse_Residuals(D, D.MbX, token_br) then
          skip := 1
      else
          skip := 0;
    end
  else
    begin
      left^.nz_ := 0;
      mb^.nz_ := 0;
      if block^.is_i4x4 = 0 then
        begin
          left^.nz_dc_ := 0;
          mb^.nz_dc_ := 0;
        end;
      block^.non_zero_y := 0;
      block^.non_zero_uv := 0;
      block^.dither := 0;
    end;

  if ((D.MbY = 0) and (D.MbX <= 10)) or (D.MbY >= D.MbH - 3) then
      if WebP_VP8_Trace_On then
          Writeln(Format('TRACE s%d tok r%d mb%d pos=%d eof=%d nzy=%x nzuv=%x', [
        WebP_VP8_Trace_Session, D.MbY, D.MbX, token_br.Pos, Ord(token_br.Eof),
        block^.non_zero_y, block^.non_zero_uv]));

  if D.FilterType > 0 then
    begin
      finfo := @D.FInfo[D.MbX];
      finfo^ := D.FStrengths[block^.segment, block^.is_i4x4];
      if skip = 0 then
          finfo^.f_inner_ := Byte(Integer(finfo^.f_inner_) or 1);
    end;

  if (D.MbY = 0) and (D.MbX <= 6) then
      if WebP_VP8_Trace_On then
          Writeln(Format('TRACE MB(%d,%d) i4x4=%d seg=%d skip=%d nzy=%x nzuv=%x ' +
        'modes=%d,%d,0/%d y1=%d.%d y2=%d.%d uv=%d.%d c0=%d c1=%d c4=%d',
        [D.MbX, D.MbY, block^.is_i4x4, block^.segment, skip,
         block^.non_zero_y, block^.non_zero_uv, block^.imodes[0],
         block^.imodes[1], block^.uvmode,
         D.Dqm[block^.segment].Y1[0], D.Dqm[block^.segment].Y1[1],
         D.Dqm[block^.segment].Y2[0], D.Dqm[block^.segment].Y2[1],
         D.Dqm[block^.segment].UV[0], D.Dqm[block^.segment].UV[1],
         block^.coeffs[0], block^.coeffs[1], block^.coeffs[4]]));
  Result := True;
end;

procedure WebP_VP8_Init_Scanline(var D: TWebP_VP8);
begin
  D.MbInfo[0].nz_ := 0;
  D.MbInfo[0].nz_dc_ := 0;
  FillChar(D.IntraL[0], SizeOf(D.IntraL), B_DC_PRED);
  D.MbX := 0;
end;

{ ------------------------------------------------------------------------- }
{ Reconstruction (paragraphs 12 and 14).                                      }
{ ------------------------------------------------------------------------- }

{ Diagnostic probe: WEBPMB="mb_x,mb_y" makes the reconstruction print the
  prediction, the residual and the result of every 4x4 block of one macroblock.
  Used to tell a prediction bug from a coefficient bug without guessing. }
var
  WebP_VP8_Probe_State: Integer = -1;
  WebP_VP8_Probe_X, WebP_VP8_Probe_Y: Integer;

function WebP_VP8_Probe_Target(out x, y: Integer): Boolean;
var
  spec: string;
  comma: Integer;
begin
  if WebP_VP8_Probe_State < 0 then
    begin
      spec := GetEnvironmentVariable('WEBPMB');
      WebP_VP8_Probe_X := -1;
      WebP_VP8_Probe_Y := -1;
      if spec <> '' then
        begin
          comma := Pos(',', spec);
          if comma > 1 then
            begin
              WebP_VP8_Probe_X := StrToIntDef(Copy(spec, 1, comma - 1), -1);
              WebP_VP8_Probe_Y := StrToIntDef(Copy(spec, comma + 1, Length(spec)), -1);
            end;
        end;
      WebP_VP8_Probe_State := 1;
    end;
  x := WebP_VP8_Probe_X;
  y := WebP_VP8_Probe_Y;
  Result := (x >= 0) and (y >= 0);
end;

procedure WebP_VP8_Probe_Block(const tag: string; const src: PByte;
  const stride: Integer);
var
  j, k: Integer;
  line: string;
begin
  for j := 0 to 3 do
    begin
      line := '';
      for k := 0 to 3 do
          line := line + Format('%5d', [Integer((src + j * stride + k)^)]);
      Writeln(Format('PROBE %s r%d:%s', [tag, j, line]));
    end;
end;

function WebP_VP8_Check_Mode(const mb_x, mb_y, mode: Integer): Integer;
begin
  Result := mode;
  if mode = B_DC_PRED then
    begin
      if mb_x = 0 then
        begin
          if mb_y = 0 then
              Result := B_DC_PRED_NOTOPLEFT
          else
              Result := B_DC_PRED_NOLEFT;
        end
      else
        begin
          if mb_y = 0 then
              Result := B_DC_PRED_NOTOP
          else
              Result := B_DC_PRED;
        end;
    end;
end;

procedure WebP_VP8_Reconstruct_Row(var D: TWebP_VP8; const mb_y: Integer);
var
  y_dst, u_dst, v_dst: PByte;
  top_yuv, top_yuv_next: PByte;
  block: ^TWebP_VP8_MBData;
  coeffs: PSmallInt;
  bits: LongWord;
  mb_x, j, n, pred: Integer;
  top_right: PByte;
  probe: Boolean;
  probe_x, probe_y: Integer;
begin
  y_dst := @D.YuvB[VP8_Y_OFF];
  u_dst := @D.YuvB[VP8_U_OFF];
  v_dst := @D.YuvB[VP8_V_OFF];

  { Left border of the row: reference value 129 for an unavailable neighbour. }
  for j := 0 to 15 do
      y_dst[j * VP8_BPS - 1] := 129;
  for j := 0 to 7 do
    begin
      u_dst[j * VP8_BPS - 1] := 129;
      v_dst[j * VP8_BPS - 1] := 129;
    end;

  if mb_y > 0 then
    begin
      y_dst[-1 - VP8_BPS] := 129;
      u_dst[-1 - VP8_BPS] := 129;
      v_dst[-1 - VP8_BPS] := 129;
    end
  else
    begin
      { First row: 127 for every unavailable top sample, including the four
        top-right samples used by the 4x4 predictors. }
      FillChar((y_dst - VP8_BPS - 1)^, 16 + 4 + 1, 127);
      FillChar((u_dst - VP8_BPS - 1)^, 8 + 1, 127);
      FillChar((v_dst - VP8_BPS - 1)^, 8 + 1, 127);
    end;

  for mb_x := 0 to D.MbW - 1 do
    begin
      block := @D.MbData[mb_x];

      if mb_x > 0 then
        begin
          { Rotate the rightmost four pixels of the previous block into the
            left sample column. }
          for j := -1 to 15 do
              Move((y_dst + j * VP8_BPS + 12)^, (y_dst + j * VP8_BPS - 4)^, 4);
          for j := -1 to 7 do
            begin
              Move((u_dst + j * VP8_BPS + 4)^, (u_dst + j * VP8_BPS - 4)^, 4);
              Move((v_dst + j * VP8_BPS + 4)^, (v_dst + j * VP8_BPS - 4)^, 4);
            end;
        end;

      top_yuv := D.YuvT + mb_x * 32;
      top_yuv_next := top_yuv + 32;
      coeffs := @block^.coeffs[0];
      bits := block^.non_zero_y;

      if mb_y > 0 then
        begin
          Move(top_yuv[0], (y_dst - VP8_BPS)^, 16);
          Move(top_yuv[16], (u_dst - VP8_BPS)^, 8);
          Move(top_yuv[24], (v_dst - VP8_BPS)^, 8);
        end;

      probe := WebP_VP8_Probe_Target(probe_x, probe_y) and
        (probe_x = mb_x) and (probe_y = mb_y);

      if block^.is_i4x4 <> 0 then
        begin
          top_right := y_dst - VP8_BPS + 16;
          if mb_y > 0 then
            begin
              if mb_x >= D.MbW - 1 then
                  FillChar(top_right^, 4, top_yuv[15])
              else
                  Move(top_yuv_next^, top_right^, 4);
            end;
          { Replicate the top-right samples for the lower 4x4 block rows.  The
            reference stores them as uint32_t and indexes with BPS, which
            advances four pixel rows per step (BPS bytes per row); using a
            single row step here leaves the references of every following
            block row empty and corrupts all diagonal predictors. }
          for j := 1 to 3 do
              Move(top_right^, (top_right + j * 4 * VP8_BPS)^, 4);

          if probe then
            begin
              Writeln(Format('PROBE mb(%d,%d) is_i4x4=1 nzy=%x', [mb_x, mb_y,
                block^.non_zero_y]));
              Writeln(Format('PROBE top_row:%s', [Format(' %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d ',
                [Integer(y_dst[-1 - VP8_BPS]), Integer(y_dst[0 - VP8_BPS]),
                 Integer(y_dst[1 - VP8_BPS]), Integer(y_dst[2 - VP8_BPS]),
                 Integer(y_dst[3 - VP8_BPS]), Integer(y_dst[4 - VP8_BPS]),
                 Integer(y_dst[5 - VP8_BPS]), Integer(y_dst[6 - VP8_BPS]),
                 Integer(y_dst[7 - VP8_BPS]), Integer(y_dst[8 - VP8_BPS]),
                 Integer(y_dst[9 - VP8_BPS]), Integer(y_dst[10 - VP8_BPS]),
                 Integer(y_dst[11 - VP8_BPS]), Integer(y_dst[12 - VP8_BPS]),
                 Integer(y_dst[13 - VP8_BPS]), Integer(y_dst[14 - VP8_BPS]),
                 Integer(y_dst[15 - VP8_BPS]), Integer(y_dst[16 - VP8_BPS]),
                 Integer(y_dst[17 - VP8_BPS]), Integer(y_dst[18 - VP8_BPS])])]));
            end;

          for n := 0 to 15 do
            begin
              if probe then
                begin
                  Writeln(Format('PROBE n%d mode=%d', [n, block^.imodes[n]]));
                  Writeln(Format('PROBE n%d coeff:%s', [n, Format(' %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d',
                    [Integer(coeffs[n * 16 + 0]), Integer(coeffs[n * 16 + 1]),
                     Integer(coeffs[n * 16 + 2]), Integer(coeffs[n * 16 + 3]),
                     Integer(coeffs[n * 16 + 4]), Integer(coeffs[n * 16 + 5]),
                     Integer(coeffs[n * 16 + 6]), Integer(coeffs[n * 16 + 7]),
                     Integer(coeffs[n * 16 + 8]), Integer(coeffs[n * 16 + 9]),
                     Integer(coeffs[n * 16 + 10]), Integer(coeffs[n * 16 + 11]),
                     Integer(coeffs[n * 16 + 12]), Integer(coeffs[n * 16 + 13]),
                     Integer(coeffs[n * 16 + 14]), Integer(coeffs[n * 16 + 15])])]));
                end;
              WebP_VP8_Pred_Luma4(block^.imodes[n], y_dst + VP8_Scan[n]);
              if probe then
                  WebP_VP8_Probe_Block(Format('n%d pred', [n]),
                    y_dst + VP8_Scan[n], VP8_BPS);
              WebP_VP8_DoTransform(bits, coeffs + n * 16, y_dst + VP8_Scan[n]);
              if probe then
                  WebP_VP8_Probe_Block(Format('n%d post', [n]),
                    y_dst + VP8_Scan[n], VP8_BPS);
              bits := bits shl 2;
            end;
        end
      else
        begin
          pred := WebP_VP8_Check_Mode(mb_x, mb_y, block^.imodes[0]);
          WebP_VP8_Pred_Luma16(pred, y_dst);
          if bits <> 0 then
            for n := 0 to 15 do
              begin
                WebP_VP8_DoTransform(bits, coeffs + n * 16, y_dst + VP8_Scan[n]);
                bits := bits shl 2;
              end;
        end;

      begin
        pred := WebP_VP8_Check_Mode(mb_x, mb_y, block^.uvmode);
        WebP_VP8_Pred_Chroma8(pred, u_dst);
        WebP_VP8_Pred_Chroma8(pred, v_dst);
        WebP_VP8_DoUVTransform(block^.non_zero_uv, coeffs + 16 * 16, u_dst);
        WebP_VP8_DoUVTransform(block^.non_zero_uv shr 8, coeffs + 20 * 16, v_dst);
      end;

      if mb_y < D.MbH - 1 then
        begin
          Move((y_dst + 15 * VP8_BPS)^, top_yuv[0], 16);
          Move((u_dst + 7 * VP8_BPS)^, top_yuv[16], 8);
          Move((v_dst + 7 * VP8_BPS)^, top_yuv[24], 8);
        end;

      { Hand the reconstructed macroblock to the cache row. }
      for j := 0 to 15 do
          Move((y_dst + j * VP8_BPS)^,
            (D.CacheY + mb_x * 16 + j * D.CacheYStride)^, 16);
      for j := 0 to 7 do
        begin
          Move((u_dst + j * VP8_BPS)^,
            (D.CacheU + mb_x * 8 + j * D.CacheUVStride)^, 8);
          Move((v_dst + j * VP8_BPS)^,
            (D.CacheV + mb_x * 8 + j * D.CacheUVStride)^, 8);
        end;
    end;
end;

procedure WebP_VP8_Precompute_Filter_Strengths(var D: TWebP_VP8);
var
  s, i4x4, base_level, level, ilevel: Integer;
  info: PFInfo;
begin
  if D.FilterType <= 0 then
      Exit;
  for s := 0 to 3 do
    begin
      if D.UseSegment <> 0 then
        begin
          base_level := D.SegFilter[s];
          if D.AbsoluteDelta = 0 then
              Inc(base_level, D.Level);
        end
      else
          base_level := D.Level;
      for i4x4 := 0 to 1 do
        begin
          info := @D.FStrengths[s, i4x4];
          level := base_level;
          if D.UseLfDelta <> 0 then
            begin
              Inc(level, D.RefLfDelta[0]);
              if i4x4 <> 0 then
                  Inc(level, D.ModeLfDelta[0]);
            end;
          level := WebP_ClipRange(level, 0, 63);
          if level > 0 then
            begin
              ilevel := level;
              if D.Sharpness > 0 then
                begin
                  if D.Sharpness > 4 then
                      ilevel := ilevel shr 2
                  else
                      ilevel := ilevel shr 1;
                  if ilevel > 9 - D.Sharpness then
                      ilevel := 9 - D.Sharpness;
                end;
              if ilevel < 1 then
                  ilevel := 1;
              info^.f_ilevel_ := Byte(ilevel);
              info^.f_limit_ := Byte(2 * level + ilevel);
              if level >= 40 then
                  info^.hev_thresh_ := 2
              else if level >= 15 then
                  info^.hev_thresh_ := 1
              else
                  info^.hev_thresh_ := 0;
            end
          else
              info^.f_limit_ := 0;
          info^.f_inner_ := Byte(i4x4);
        end;
    end;
end;

procedure WebP_VP8_Do_Filter(var D: TWebP_VP8; const mb_x, mb_y: Integer);
var
  finfo: PFInfo;
  y, u, v: PByte;
  limit, ilevel, hev: Integer;
  uv_bps: Integer;
begin
  finfo := @D.FInfo[mb_x];
  limit := finfo^.f_limit_;
  if limit = 0 then
      Exit;
  ilevel := finfo^.f_ilevel_;
  y := D.CacheY + mb_x * 16;
  uv_bps := D.CacheUVStride;
  if D.FilterType = 1 then
    begin
      if mb_x > 0 then
          WebP_VP8_SimpleHFilter16(y, D.CacheYStride, limit + 4);
      if finfo^.f_inner_ <> 0 then
          WebP_VP8_SimpleHFilter16i(y, D.CacheYStride, limit);
      if mb_y > 0 then
          WebP_VP8_SimpleVFilter16(y, D.CacheYStride, limit + 4);
      if finfo^.f_inner_ <> 0 then
          WebP_VP8_SimpleVFilter16i(y, D.CacheYStride, limit);
    end
  else
    begin
      u := D.CacheU + mb_x * 8;
      v := D.CacheV + mb_x * 8;
      hev := finfo^.hev_thresh_;
      if mb_x > 0 then
        begin
          WebP_VP8_HFilter16(y, D.CacheYStride, limit + 4, ilevel, hev);
          WebP_VP8_HFilter8(u, v, uv_bps, limit + 4, ilevel, hev);
        end;
      if finfo^.f_inner_ <> 0 then
        begin
          WebP_VP8_HFilter16i(y, D.CacheYStride, limit, ilevel, hev);
          WebP_VP8_HFilter8i(u, v, uv_bps, limit, ilevel, hev);
        end;
      if mb_y > 0 then
        begin
          WebP_VP8_VFilter16(y, D.CacheYStride, limit + 4, ilevel, hev);
          WebP_VP8_VFilter8(u, v, uv_bps, limit + 4, ilevel, hev);
        end;
      if finfo^.f_inner_ <> 0 then
        begin
          WebP_VP8_VFilter16i(y, D.CacheYStride, limit, ilevel, hev);
          WebP_VP8_VFilter8i(u, v, uv_bps, limit, ilevel, hev);
        end;
    end;
end;

procedure WebP_VP8_Filter_Row(var D: TWebP_VP8; const mb_y: Integer);
var
  mb_x: Integer;
begin
  { WEBPNOLOOP=1 disables the in-loop filter.  Bit-exact comparison against
    ffmpeg's "-skip_loop_filter all" output then separates reconstruction
    errors from filtering errors; it is a diagnostic switch only. }
  if WebP_VP8_No_Loop_Filter then
      Exit;
  for mb_x := 0 to D.MbW - 1 do
      WebP_VP8_Do_Filter(D, mb_x, mb_y);
end;

procedure WebP_VP8_Put_Row(var D: TWebP_VP8; const mb_y, extra, extra_uv: Integer);
var
  y_start, y_end, row, cstart, cend: Integer;
  sy, su, sv: PByte;
begin
  { The bottom 'extra' lines must stay in the cache until the next row has
    been filtered, exactly like the reference decoder does it. }
  if mb_y > 0 then
    begin
      y_start := mb_y * 16 - extra;
      sy := D.CacheY - extra * D.CacheYStride;
      su := D.CacheU - extra_uv * D.CacheUVStride;
      sv := D.CacheV - extra_uv * D.CacheUVStride;
    end
  else
    begin
      y_start := 0;
      sy := D.CacheY;
      su := D.CacheU;
      sv := D.CacheV;
    end;
  y_end := (mb_y + 1) * 16;
  if mb_y < D.MbH - 1 then
      Dec(y_end, extra);
  if y_end > D.PlaneH then
      y_end := D.PlaneH;

  if y_start < y_end then
    begin
      for row := y_start to y_end - 1 do
          Move((sy + (row - y_start) * D.CacheYStride)^,
            (D.PY + row * D.YStrideOut)^, D.CacheYStride);
      cstart := y_start shr 1;
      cend := (y_end - 1) shr 1;
      for row := cstart to cend do
        begin
          Move((su + (row - cstart) * D.CacheUVStride)^,
            (D.PU + row * D.UVStrideOut)^, D.CacheUVStride);
          Move((sv + (row - cstart) * D.CacheUVStride)^,
            (D.PV + row * D.UVStrideOut)^, D.CacheUVStride);
        end;
    end;

  if mb_y < D.MbH - 1 then
    begin
      { Keep the filtered tail of this row as the top context of the next one. }
      if extra > 0 then
          Move((D.CacheY - extra * D.CacheYStride + 16 * D.CacheYStride)^,
            (D.CacheY - extra * D.CacheYStride)^, extra * D.CacheYStride);
      if extra_uv > 0 then
        begin
          Move((D.CacheU - extra_uv * D.CacheUVStride + 8 * D.CacheUVStride)^,
            (D.CacheU - extra_uv * D.CacheUVStride)^, extra_uv * D.CacheUVStride);
          Move((D.CacheV - extra_uv * D.CacheUVStride + 8 * D.CacheUVStride)^,
            (D.CacheV - extra_uv * D.CacheUVStride)^, extra_uv * D.CacheUVStride);
        end;
    end;
end;

function WebP_VP8_Decode_Frame(var D: TWebP_VP8; const Data: PByte;
  const Size: Integer): Boolean;
var
  mb_x, mb_y, tid, extra, extra_uv: Integer;
begin
  Result := False;
  Inc(WebP_VP8_Trace_Session);
  if not WebP_VP8_Parse_Header(D, Data, Size) then
      Exit;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE session %d: %dx%d filter=%d mb=%dx%d', [
    WebP_VP8_Trace_Session, D.PicW, D.PicH, D.FilterType, D.MbW, D.MbH]));

  D.YStrideOut := D.MbW * 16;
  D.UVStrideOut := D.MbW * 8;
  D.PlaneH := D.MbH * 16;
  D.PlaneUVH := D.MbH * 8;
  extra := VP8_Filter_Extra_Rows[D.FilterType];
  extra_uv := extra shr 1;

  D.CacheYStride := D.YStrideOut;
  D.CacheUVStride := D.UVStrideOut;
  D.CacheYBuf := WebP_Alloc((16 + extra) * D.CacheYStride);
  D.CacheUBuf := WebP_Alloc((8 + extra_uv) * D.CacheUVStride);
  D.CacheVBuf := WebP_Alloc((8 + extra_uv) * D.CacheUVStride);
  D.PY := WebP_Alloc(D.PlaneH * D.YStrideOut);
  D.PU := WebP_Alloc(D.PlaneUVH * D.UVStrideOut);
  D.PV := WebP_Alloc(D.PlaneUVH * D.UVStrideOut);
  D.YuvT := WebP_Alloc(D.MbW * 32);
  if (D.CacheYBuf = nil) or (D.CacheUBuf = nil) or (D.CacheVBuf = nil) or
     (D.PY = nil) or (D.PU = nil) or (D.PV = nil) or (D.YuvT = nil) then
    begin
      D.Error := 'Out of memory while allocating the VP8 frame buffers';
      Exit;
    end;
  D.CacheY := D.CacheYBuf + extra * D.CacheYStride;
  D.CacheU := D.CacheUBuf + extra_uv * D.CacheUVStride;
  D.CacheV := D.CacheVBuf + extra_uv * D.CacheUVStride;

  SetLength(D.MbData, D.MbW);
  SetLength(D.MbInfo, D.MbW + 1);
  SetLength(D.FInfo, D.MbW);
  SetLength(D.IntraT, 4 * D.MbW);
  FillChar(D.MbInfo[0], (D.MbW + 1) * SizeOf(TWebP_VP8_MB), 0);
  FillChar(D.FInfo[0], D.MbW * SizeOf(TWebP_VP8_FInfo), 0);
  FillChar(D.IntraT[0], 4 * D.MbW, B_DC_PRED);
  FillChar(D.YuvT^, D.MbW * 32, 0);

  WebP_VP8_Init_Scanline(D);
  WebP_VP8_Precompute_Filter_Strengths(D);

  for mb_y := 0 to D.MbH - 1 do
    begin
      D.MbY := mb_y;
      tid := mb_y and D.NumPartsMinusOne;
      if not WebP_VP8_Parse_Intra_Mode_Row(D) then
        begin
          D.Error := 'VP8 intra mode partition is truncated';
          Exit;
        end;
      for mb_x := 0 to D.MbW - 1 do
        begin
          D.MbX := mb_x;
          if not WebP_VP8_Decode_MB(D, D.Parts[tid]) then
            begin
              D.Error := 'VP8 coefficient partition is truncated';
              Exit;
            end;
        end;
      WebP_VP8_Init_Scanline(D);
      WebP_VP8_Reconstruct_Row(D, mb_y);
      WebP_VP8_Filter_Row(D, mb_y);
      WebP_VP8_Put_Row(D, mb_y, extra, extra_uv);
    end;
  if WebP_VP8_Trace_On then
      Writeln(Format('TRACE partitions: header used %d of %d bytes eof=%d, parts=%d',
    [D.Br.Pos, D.PartitionLength, Ord(D.Br.Eof), D.NumPartsMinusOne + 1]));
  for mb_y := 0 to D.NumPartsMinusOne do
      if WebP_VP8_Trace_On then
          Writeln(Format('TRACE part %d used %d of %d bytes eof=%d', [mb_y,
        D.Parts[mb_y].Pos, D.Parts[mb_y].Size, Ord(D.Parts[mb_y].Eof)]));
  Result := True;
end;

{ ------------------------------------------------------------------------- }
{ YUV 4:2:0 to BGRA conversion.                                              }
{ ------------------------------------------------------------------------- }

function WebP_VP8_MultHi(const v, coeff: Integer): Integer;
begin
  Result := (v * coeff) shr 8;
end;

function WebP_VP8_ClipRgb(const v: Integer): Byte;
begin
  { VP8Clip8: a value inside [0, 255 << 6] still carries six bits of fraction
    and only needs descaling; anything outside saturates.  Clipping at 255
    before the descale saturates every colour of the frame. }
  if v < 0 then
      Result := 0
  else if v > 255 shl 6 then
      Result := 255
  else
      Result := Byte(v shr 6);
end;

procedure WebP_VP8_Emit_Pixel(const y, u, v: Integer; dst: PWebPColor);
var
  r, g, b: Integer;
begin
  { libwebp's fixed point BT.601 matrix: the constants already contain the
    -16 / -128 offsets, so the raw sample values are used directly. }
  r := WebP_VP8_ClipRgb(WebP_VP8_MultHi(y, 19077) + WebP_VP8_MultHi(v, 26149) - 14234);
  g := WebP_VP8_ClipRgb(WebP_VP8_MultHi(y, 19077) - WebP_VP8_MultHi(u, 6419) -
    WebP_VP8_MultHi(v, 13320) + 8708);
  b := WebP_VP8_ClipRgb(WebP_VP8_MultHi(y, 19077) + WebP_VP8_MultHi(u, 33050) - 17685);
  dst^ := TRColor(LongWord(b) or (LongWord(g) shl 8) or (LongWord(r) shl 16) or
    $ff000000);
end;

procedure WebP_VP8_Upsample_Row_Pair(const top_y, bottom_y: PByte;
  const top_u, top_v, cur_u, cur_v: PByte; const len: Integer;
  top_dst: PWebPColor; bottom_dst: PWebPColor);
var
  x, last_pair: Integer;
  tl_u, tl_v, l_u, l_v, t_u, t_v, c_u, c_v: Integer;
  avg, diag12, diag03, uv0, uv1: Integer;
  uv0v, uv1v: Integer;
begin
  { 2x2 bilinear chroma upsampling with the 9/3/3/1 weights of the reference
    "fancy" upsampler:
        [9 3; 3 1] / 16 for the top-left quadrant and its mirrors. }
  last_pair := (len - 1) shr 1;
  tl_u := top_u[0]; tl_v := top_v[0];
  l_u := cur_u[0]; l_v := cur_v[0];

  uv0 := (3 * tl_u + l_u + 2) shr 2;
  uv0v := (3 * tl_v + l_v + 2) shr 2;
  WebP_VP8_Emit_Pixel(top_y[0], uv0, uv0v, top_dst + 0);
  if bottom_dst <> nil then
    begin
      uv0 := (3 * l_u + tl_u + 2) shr 2;
      uv0v := (3 * l_v + tl_v + 2) shr 2;
      WebP_VP8_Emit_Pixel(bottom_y[0], uv0, uv0v, bottom_dst + 0);
    end;

  for x := 1 to last_pair do
    begin
      t_u := top_u[x]; t_v := top_v[x];
      c_u := cur_u[x]; c_v := cur_v[x];

      avg := tl_u + t_u + l_u + c_u + 8;
      diag12 := (avg + 2 * (t_u + l_u)) shr 3;
      diag03 := (avg + 2 * (tl_u + c_u)) shr 3;
      uv0 := (diag12 + tl_u) shr 1;
      uv1 := (diag03 + t_u) shr 1;
      avg := tl_v + t_v + l_v + c_v + 8;
      diag12 := (avg + 2 * (t_v + l_v)) shr 3;
      diag03 := (avg + 2 * (tl_v + c_v)) shr 3;
      uv0v := (diag12 + tl_v) shr 1;
      uv1v := (diag03 + t_v) shr 1;
      WebP_VP8_Emit_Pixel(top_y[2 * x - 1], uv0, uv0v, top_dst + (2 * x - 1));
      WebP_VP8_Emit_Pixel(top_y[2 * x], uv1, uv1v, top_dst + (2 * x));

      if bottom_dst <> nil then
        begin
          avg := tl_u + t_u + l_u + c_u + 8;
          diag12 := (avg + 2 * (t_u + l_u)) shr 3;
          diag03 := (avg + 2 * (tl_u + c_u)) shr 3;
          uv0 := (diag03 + l_u) shr 1;
          uv1 := (diag12 + c_u) shr 1;
          avg := tl_v + t_v + l_v + c_v + 8;
          diag12 := (avg + 2 * (t_v + l_v)) shr 3;
          diag03 := (avg + 2 * (tl_v + c_v)) shr 3;
          uv0v := (diag03 + l_v) shr 1;
          uv1v := (diag12 + c_v) shr 1;
          WebP_VP8_Emit_Pixel(bottom_y[2 * x - 1], uv0, uv0v,
            bottom_dst + (2 * x - 1));
          WebP_VP8_Emit_Pixel(bottom_y[2 * x], uv1, uv1v, bottom_dst + (2 * x));
        end;

      tl_u := t_u; tl_v := t_v;
      l_u := c_u; l_v := c_v;
    end;

  if (len and 1) = 0 then
    begin
      uv0 := (3 * tl_u + l_u + 2) shr 2;
      uv0v := (3 * tl_v + l_v + 2) shr 2;
      WebP_VP8_Emit_Pixel(top_y[len - 1], uv0, uv0v, top_dst + (len - 1));
      if bottom_dst <> nil then
        begin
          uv0 := (3 * l_u + tl_u + 2) shr 2;
          uv0v := (3 * l_v + tl_v + 2) shr 2;
          WebP_VP8_Emit_Pixel(bottom_y[len - 1], uv0, uv0v, bottom_dst + (len - 1));
        end;
    end;
end;

function WebP_VP8_YUV_To_BGRA(var D: TWebP_VP8;
  out Img: TWebP_Image): Boolean;
var
  pixel_count: Int64;
  k, top_row, bottom_row, chroma_h, cur: Integer;
  top_y, bottom_y, top_u, top_v, cur_u, cur_v: PByte;
  top_dst, bottom_dst: PWebPColor;
begin
  Result := False;
  Img.Width := 0;
  Img.Height := 0;
  Img.HasAlpha := False;
  Img.Pixels := nil;

  pixel_count := Int64(D.PicW) * D.PicH;
  Img.Pixels := WebP_Alloc(Integer(pixel_count * SizeOf(TRColor)));
  if Img.Pixels = nil then
    begin
      D.Error := 'Out of memory while allocating the ARGB buffer';
      Exit;
    end;

  chroma_h := D.PlaneUVH;
  bottom_dst := nil;
  for k := 0 to (D.PicH - 1) div 2 do
    begin
      top_row := 2 * k;
      bottom_row := top_row + 1;
      top_y := D.PY + top_row * D.YStrideOut;
      if bottom_row < D.PicH then
          bottom_y := D.PY + bottom_row * D.YStrideOut
      else
          bottom_y := nil;
      cur := k + 1;
      if cur > chroma_h - 1 then
          cur := chroma_h - 1;
      top_u := D.PU + k * D.UVStrideOut;
      top_v := D.PV + k * D.UVStrideOut;
      cur_u := D.PU + cur * D.UVStrideOut;
      cur_v := D.PV + cur * D.UVStrideOut;
      top_dst := Img.Pixels + Int64(top_row) * D.PicW;
      if bottom_y <> nil then
          bottom_dst := Img.Pixels + Int64(bottom_row) * D.PicW
      else
          bottom_dst := nil;
      WebP_VP8_Upsample_Row_Pair(top_y, bottom_y, top_u, top_v, cur_u, cur_v,
        D.PicW, top_dst, bottom_dst);
    end;

  Img.Width := D.PicW;
  Img.Height := D.PicH;
  Result := True;
end;

{ ------------------------------------------------------------------------- }
{ Public entry points.                                                       }
{ ------------------------------------------------------------------------- }

function WebP_Decode_VP8(const Data: PByte; const Size: Integer;
  const AlphaData: PByte; const AlphaSize: Integer;
  out Img: TWebP_Image; out ErrorMessage: string): Boolean;
var
  D: TWebP_VP8;
  plane: PByte;
  alpha_error: string;
  i, count: Integer;
  p: PWebPColor;
  a: LongWord;
begin
  Result := False;
  ErrorMessage := '';
  Img.Width := 0;
  Img.Height := 0;
  Img.HasAlpha := False;
  Img.Pixels := nil;
  plane := nil;
  FillChar(D, SizeOf(D), 0);

  try
    if not WebP_VP8_Decode_Frame(D, Data, Size) then
      begin
        ErrorMessage := D.Error;
        Exit;
      end;
    if not WebP_VP8_YUV_To_BGRA(D, Img) then
      begin
        ErrorMessage := D.Error;
        Exit;
      end;

    if (AlphaData <> nil) and (AlphaSize > 0) then
      begin
        if not WebP_Decode_Alpha_Plane(AlphaData, AlphaSize, D.PicW, D.PicH,
          plane, alpha_error) then
          begin
            WebP_Release_Color(Img.Pixels);
            ErrorMessage := 'VP8 alpha plane: ' + alpha_error;
            Exit;
          end;
        count := D.PicW * D.PicH;
        p := Img.Pixels;
        for i := 0 to count - 1 do
          begin
            a := LongWord(plane[i]) shl 24;
            p^ := TRColor((LongWord(p^) and $00ffffff) or a);
            Inc(p);
          end;
        WebP_Release_Byte(plane);
        Img.HasAlpha := True;
      end;
    Result := True;
  finally
    WebP_VP8_Release(D);
  end;
end;

function WebP_Decode_VP8_YUV(const Data: PByte; const Size: Integer;
  out W, H, YStride, UVStride: Integer; out PY, PU, PV: PByte;
  out ErrorMessage: string): Boolean;
var
  D: TWebP_VP8;
begin
  Result := False;
  ErrorMessage := '';
  W := 0; H := 0; YStride := 0; UVStride := 0;
  PY := nil; PU := nil; PV := nil;
  FillChar(D, SizeOf(D), 0);
  try
    if not WebP_VP8_Decode_Frame(D, Data, Size) then
      begin
        ErrorMessage := D.Error;
        Exit;
      end;
    W := D.PicW;
    H := D.PicH;
    YStride := D.YStrideOut;
    UVStride := D.UVStrideOut;
    PY := D.PY;
    PU := D.PU;
    PV := D.PV;
    D.PY := nil;
    D.PU := nil;
    D.PV := nil;
    Result := True;
  finally
    WebP_VP8_Release(D);
  end;
end;
